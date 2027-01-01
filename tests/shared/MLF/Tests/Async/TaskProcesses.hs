-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module MLF.Tests.Async.TaskProcesses where

import qualified Async.Process as P
import qualified Async.Task as T
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

bad message =
  do
    putErr ("TASK PROCESS FAILURE: " ++ (message ++ "\n"))
    exitWith 1

assert condition message = if condition then ioReturn () else bad message

success :: forall a. T.Outcome a -> IO a
success outcome =
  case outcome of
    T.Succeeded value -> ioReturn value
    T.Failed error ->
      do
        bad (P.errorMessage error)
        panic "unreachable"
    T.Cancelled _ ->
      do
        bad "unexpected cancellation"
        panic "unreachable"

run task =
  do
    outcome <- T.run T.defaultOptions task
    success outcome

args2 a b = [a, b]

args3 a b c = [a, b, c]

args4 a b c d = [a, b, c, d]

spec helper work name arguments =
  P.command
    helper
    arguments
    (work ++ ("/" ++ (name ++ ".out")))
    (work ++ ("/" ++ (name ++ ".err")))

exited code outcome =
  case outcome of
    P.Exited actual cleanup -> ((actual == code) && (cleanup == 0))
    _ -> False

assertFile path wanted =
  do
    value <- readFile path
    assert (eqString value wanted) ("artifact differs: " ++ path)

absent path =
  do
    found <- fileExists path
    assert (L.not found) ("unexpected execution: " ++ path)

-- Seven retained cells suffice for the root, even after a rejected submit.
-- The second valid submission reaches the supervisor's own retention bound.
minimal helper work = do
  let options = T.Options 7 4 1 (P.ScopeOptions 1 0 1)
  let invalid = P.command helper [] "" ""
  let valid = spec helper work "minimal" (args2 "exit" "0")
  result <-
    T.run
      options
      ( T.bind
          (T.capture (T.runProcess invalid))
          ( \badSpec ->
              T.bind
                (T.checkedProcess valid)
                ( \_ ->
                    T.map (\full -> (badSpec, full)) (T.capture (T.runProcess valid))
                )
          )
      )
  pair <- success result
  case pair of
    (T.Failed first, T.Failed second) -> assert ((P.errorCode first == 1) && (P.errorCode second == 7)) "submission or retention status"
    _ -> bad "minimum callback/cell budget"

-- The same nested scope stays open throughout. A single live waiter must
-- survive the cancellation of every subsequent reservation on its cell.
rejectMany :: Int -> P.ProcessSpec -> T.Task ()
rejectMany n invalid =
  if n == 0
    then T.pure ()
    else
      T.bind
        (T.capture (T.runProcess invalid))
        ( \outcome -> case outcome of
            T.Failed (P.AsyncError 1 _) -> rejectMany (n - 1) invalid
            _ -> T.fail (P.AsyncError 992 "expected invalid process submission")
        )

nestedAdmissions helper work = do
  let options = T.Options 15 5 2 (P.ScopeOptions 1 0 1)
  let invalid = P.command helper [] "" ""
  let valid = spec helper work "after-rejections" (args2 "exit" "0")
  let task = T.bind (rejectMany 50000 invalid) (\_ -> T.checkedProcess valid)
  result <- T.run options (T.withScope task)
  outcome <- success result
  assert (exited 0 outcome) "nested scope did not join after rejected submissions"

-- The spinner has no timer and never voluntarily stops. Its sibling can
-- complete only if the dispatcher probes the supervisor despite a ready queue.
spin :: Int -> T.Task ()
spin n = T.bind T.yield (\_ -> spin n)

fair helper work = do
  let options = T.Options 256 32 8 (P.ScopeOptions 1 2 8)
  let first = T.checkedProcess (spec helper work "permit-first" (args2 "once" (work ++ "/permit.marker")))
  let next = T.runProcess (spec helper work "permit-next" (args2 "after-start" (work ++ "/permit.marker")))
  result <-
    T.run
      options
      ( T.bind
          (T.spawn (spin 0))
          ( \busy ->
              T.bind
                (T.spawn first)
                ( \_ ->
                    T.bind
                      (T.bind yieldTwice (\_ -> next))
                      ( \second ->
                          T.bind
                            (T.sleep 0)
                            ( \_ ->
                                T.bind
                                  (T.cancel busy (T.CancelReason 720 "finished"))
                                  ( \_ ->
                                      T.map (\stopped -> (second, stopped)) (T.awaitOutcome busy)
                                  )
                            )
                      )
                )
          )
      )
  pair <- success result
  case pair of
    (second, T.Cancelled (T.CancelReason code _)) -> assert ((exited 23 second) && (code == 720)) "ready stream starved process or timer"
    _ -> bad "failed to stop the yielding sibling"

-- No permit can become available until the tail expires and the parent
-- explicitly cancels both the older nested waiter and the active child.
tailExpiry helper work = do
  let options = T.Options 512 64 8 (P.ScopeOptions 1 2 8)
  let held = T.runProcess (spec helper work "tail-held" (args3 "hold" (work ++ "/tail.ready") (work ++ "/tail.never")))
  let headTask = T.withScope (T.runProcess (spec helper work "head" (args2 "mark" (work ++ "/head.forbidden"))))
  let tailSpec = P.ProcessSpec helper (args2 "mark" (work ++ "/tail.forbidden")) "" "" (work ++ "/tail.out") (work ++ "/tail.err") P.InheritEnvironment 0 25
  result <-
    T.run
      options
      ( T.bind
          (T.spawn held)
          ( \a ->
              T.bind
                yieldTwice
                ( \_ ->
                    T.bind
                      (T.spawn headTask)
                      ( \b ->
                          T.bind
                            yieldTwice
                            ( \_ ->
                                T.bind
                                  yieldTwice
                                  ( \_ ->
                                      T.bind
                                        (T.runProcess tailSpec)
                                        ( \expired ->
                                            T.bind
                                              (T.cancel b (T.CancelReason 721 "cancel nested"))
                                              ( \_ ->
                                                  T.bind
                                                    (T.cancel b (T.CancelReason 722 "late"))
                                                    ( \_ ->
                                                        T.bind
                                                          (T.awaitOutcome b)
                                                          ( \stopped ->
                                                              T.map (\_ -> (expired, stopped)) (T.cancel a (T.CancelReason 723 "release"))
                                                          )
                                                    )
                                              )
                                        )
                                  )
                            )
                      )
                )
          )
      )
  pair <- success result
  case pair of
    (P.TimedOut 0, T.Cancelled (T.CancelReason 721 _)) -> ioReturn ()
    _ -> bad "lost deadline or repeated nested cancellation"
  absent (work ++ "/head.forbidden")
  absent (work ++ "/tail.forbidden")

noPending helper work = do
  let options = T.Options 128 32 4 (P.ScopeOptions 1 0 4)
  let held = T.runProcess (spec helper work "zero-held" (args3 "hold" (work ++ "/zero.ready") (work ++ "/zero.never")))
  let next = T.runProcess (spec helper work "zero-other" (args2 "mark" (work ++ "/zero.forbidden")))
  result <-
    T.run
      options
      ( T.bind
          (T.spawn held)
          ( \child ->
              T.bind
                yieldTwice
                ( \_ ->
                    T.bind
                      (T.capture next)
                      ( \value ->
                          T.map (\_ -> value) (T.cancel child (T.CancelReason 724 "done"))
                      )
                )
          )
      )
  value <- success result
  case value of
    T.Failed error -> assert (P.errorCode error == 6) "pending=0 status"
    _ -> bad "pending=0 admitted a second process"
  absent (work ++ "/zero.forbidden")

cold helper work =
  do
    let task = T.checkedProcess (spec helper work "once" (args2 "once" (work ++ "/once.marker")))
    absent (work ++ "/once.marker")
    pair <-
      run
        ( T.bind
            (T.spawn task)
            ( \fiber ->
                T.bind
                  (T.await fiber)
                  (\first -> T.map (\second -> (first, second)) (T.await fiber))
            )
        )
    case pair of
      (first, second) ->
        assert (exited 0 first && exited 0 second) "repeated await reran cold task"
    assertFile (work ++ "/once.marker") "once\n"
    let unstarted =
          T.checkedProcess (spec helper work "cold" (args2 "mark" (work ++ "/cold.marker")))
    ignored <- run (T.pure unstarted)
    absent (work ++ "/cold.marker")
    putStrLn "PASS cold-construction-spawn-once"

join helper work =
  do
    value <-
      run
        ( T.withScope
            ( T.bind
                ( T.spawn
                    ( T.bind
                        (T.sleep 1)
                        ( \_ ->
                            T.checkedProcess
                              (spec helper work "joined" (args2 "mark" (work ++ "/joined.marker")))
                        )
                    )
                )
                (\_ -> T.pure 9)
            )
        )
    assert (value == 9) "scope result"
    assertFile (work ++ "/joined.marker") "launched\n"
    putStrLn "PASS scope-exit-joins-child"

dynamic helper work =
  do
    pair <-
      run
        ( T.bind
            ( T.spawn
                ( T.checkedProcess
                    ( spec
                        helper
                        work
                        "dynamic-c"
                        (args3 "hold" (work ++ "/c.ready") (work ++ "/c.release"))
                    )
                )
            )
            ( \c ->
                T.bind
                  ( T.spawn
                      ( T.runProcess
                          (spec helper work "dynamic-a" (args2 "after-start" (work ++ "/c.ready")))
                      )
                  )
                  ( \a ->
                      T.bind
                        (T.await a)
                        ( \aResult ->
                            case aResult of
                              P.Exited value _ ->
                                T.bind
                                  ( T.checkedProcess
                                      ( spec
                                          helper
                                          work
                                          "dynamic-b"
                                          ( args4
                                              "dependent"
                                              (showInt value)
                                              (work ++ "/c.ready")
                                              (work ++ "/c.release")
                                          )
                                      )
                                  )
                                  (\b -> T.map (\cResult -> (b, cResult)) (T.await c))
                              _ -> T.fail (P.AsyncError 990 "dynamic A did not exit")
                        )
                  )
            )
        )
    case pair of
      (b, c) -> assert (exited 0 b && exited 0 c) "dynamic child result"
    assertFile (work ++ "/dynamic-b.out") "B saw A=23 while C was waiting\n"
    fair helper work
    putStrLn "PASS dynamic-submission-while-independent-process-runs"

cancelRunning helper work =
  do
    outcome <-
      run
        ( T.bind
            ( T.spawn
                ( T.runProcess
                    ( spec
                        helper
                        work
                        "cancel-live"
                        (args3 "hold" (work ++ "/cancel.ready") (work ++ "/cancel.never"))
                    )
                )
            )
            ( \fiber ->
                T.bind
                  ( T.runProcess
                      ( spec
                          helper
                          work
                          "cancel-ready"
                          (args2 "after-start" (work ++ "/cancel.ready"))
                      )
                  )
                  ( \_ ->
                      T.bind
                        (T.cancel fiber (T.CancelReason 44 "running"))
                        (\_ -> T.awaitOutcome fiber)
                  )
            )
        )
    assert
      ( case outcome of
          T.Cancelled (T.CancelReason code _) -> (code == 44)
          _ -> False
      )
      "running cancellation outcome"
    gone <-
      run
        ( T.checkedProcess
            (spec helper work "cancel-gone" (args2 "assert-gone" (work ++ "/cancel.ready")))
        )
    assert (exited 0 gone) "cancel returned before reaping"
    putStrLn "PASS running-process-cancellation-joins"

failFast helper work =
  do
    outcome <-
      T.run
        T.defaultOptions
        ( T.bind
            ( T.spawn
                ( T.runProcess
                    ( spec
                        helper
                        work
                        "failure-live"
                        (args3 "hold" (work ++ "/failure.ready") (work ++ "/failure.never"))
                    )
                )
            )
            ( \_ ->
                T.bind
                  ( T.runProcess
                      ( spec
                          helper
                          work
                          "failure-ready"
                          (args2 "after-start" (work ++ "/failure.ready"))
                      )
                  )
                  (\_ -> T.fail (P.AsyncError 991 "fail fast"))
            )
        )
    assert
      ( case outcome of
          T.Failed error -> (P.errorCode error == 991)
          _ -> False
      )
      "fail-fast primary error changed"
    gone <-
      run
        ( T.checkedProcess
            (spec helper work "failure-gone" (args2 "assert-gone" (work ++ "/failure.ready")))
        )
    assert (exited 0 gone) "failure returned before sibling reaping"
    putStrLn "PASS failure-cancels-and-joins-process-sibling"

processOutcomes helper work =
  do
    nonzero <- run (T.runProcess (spec helper work "nonzero" (args2 "exit" "7")))
    assert (exited 7 nonzero) "nonzero process exit stopped being outcome data"
    checked <-
      run (T.capture (T.checkedProcess (spec helper work "checked-nonzero" (args2 "exit" "7"))))
    assert
      ( case checked of
          T.Failed error -> (P.errorCode error == 120)
          _ -> False
      )
      "checked nonzero exit was not failure"
    launch <- run (T.runProcess (spec (work ++ "/missing-executable") work "launch-failed" []))
    assert
      ( case launch of
          P.LaunchFailed error cleanup -> ((error /= 0) && (cleanup == 0))
          _ -> False
      )
      "launch failure was not outcome data"
    let timed =
          P.ProcessSpec
            helper
            (args3 "hold" (work ++ "/running-timeout.ready") (work ++ "/running-timeout.never"))
            ""
            ""
            (work ++ "/running-timeout.out")
            (work ++ "/running-timeout.err")
            P.InheritEnvironment
            1
            0
    timeout <- run (T.runProcess timed)
    assert
      ( case timeout of
          P.TimedOut cleanup -> (cleanup == 0)
          _ -> False
      )
      "running timeout was not outcome data"
    minimal helper work
    nestedAdmissions helper work
    putStrLn "PASS process-outcomes-and-checked-failure"

yieldTwice = T.bind T.yield (\_ -> T.yield)

oneJob = T.Options 8192 256 128 (P.ScopeOptions 1 1 64)

queuedCancellation helper work =
  do
    outcome <-
      T.run
        oneJob
        ( T.bind
            ( T.spawn
                ( T.runProcess
                    ( spec
                        helper
                        work
                        "queue-held"
                        (args3 "hold" (work ++ "/queue.ready") (work ++ "/queue.never"))
                    )
                )
            )
            ( \held ->
                T.bind
                  yieldTwice
                  ( \_ ->
                      T.bind
                        ( T.spawn
                            ( T.runProcess
                                ( spec
                                    helper
                                    work
                                    "queue-cancelled"
                                    (args2 "mark" (work ++ "/queue.forbidden"))
                                )
                            )
                        )
                        ( \queued ->
                            T.bind
                              yieldTwice
                              ( \_ ->
                                  T.bind
                                    (T.cancel queued (T.CancelReason 701 "queued process"))
                                    ( \_ ->
                                        T.bind
                                          (T.cancel held (T.CancelReason 702 "release permit"))
                                          ( \_ ->
                                              T.bind
                                                (T.awaitOutcome queued)
                                                ( \stopped ->
                                                    T.bind
                                                      (T.awaitOutcome held)
                                                      ( \_ ->
                                                          T.map
                                                            (\_ -> stopped)
                                                            ( T.checkedProcess
                                                                ( spec
                                                                    helper
                                                                    work
                                                                    "queue-next"
                                                                    ( args2
                                                                        "mark"
                                                                        (work ++ "/queue.next")
                                                                    )
                                                                )
                                                            )
                                                      )
                                                )
                                          )
                                    )
                              )
                        )
                  )
            )
        )
    stopped <- success outcome
    assert
      ( case stopped of
          T.Cancelled (T.CancelReason code _) -> (code == 701)
          _ -> False
      )
      "queued process cancel lost"
    absent (work ++ "/queue.forbidden")
    assertFile (work ++ "/queue.next") "launched\n"
    putStrLn "PASS cancelled-pending-process-never-admitted"

ancestorCancellation helper work =
  do
    stopped <-
      run
        ( T.bind
            ( T.spawn
                ( T.withScope
                    ( T.runProcess
                        ( spec
                            helper
                            work
                            "ancestor-cancelled"
                            (args2 "mark" (work ++ "/ancestor.forbidden"))
                        )
                    )
                )
            )
            ( \fiber ->
                T.bind
                  yieldTwice
                  ( \_ ->
                      T.bind
                        (T.cancel fiber (T.CancelReason 712 "nested owner"))
                        (\_ -> T.awaitOutcome fiber)
                  )
            )
        )
    assert
      ( case stopped of
          T.Cancelled (T.CancelReason code _) -> (code == 712)
          _ -> False
      )
      "ancestor cancellation lost"
    absent (work ++ "/ancestor.forbidden")
    putStrLn "PASS ancestor-cancellation-before-nested-admission"

queuedDeadline helper work =
  do
    let timed =
          P.ProcessSpec
            helper
            (args2 "mark" (work ++ "/timeout.forbidden"))
            ""
            ""
            (work ++ "/timeout.out")
            (work ++ "/timeout.err")
            P.InheritEnvironment
            0
            5
    outcome <-
      T.run
        oneJob
        ( T.bind
            ( T.spawn
                ( T.runProcess
                    ( spec
                        helper
                        work
                        "timeout-held"
                        (args3 "hold" (work ++ "/timeout.ready") (work ++ "/timeout.never"))
                    )
                )
            )
            ( \held ->
                T.bind
                  yieldTwice
                  ( \_ ->
                      T.bind
                        (T.withScope (T.runProcess timed))
                        ( \expired ->
                            T.bind
                              (T.cancel held (T.CancelReason 703 "done"))
                              (\_ -> T.pure expired)
                        )
                  )
            )
        )
    expired <- success outcome
    assert
      ( case expired of
          P.TimedOut cleanup -> (cleanup == 0)
          _ -> False
      )
      "Task queue time reset process total deadline"
    absent (work ++ "/timeout.forbidden")
    tailExpiry helper work
    putStrLn "PASS pending-process-total-deadline-includes-task-queue"

pendingBound helper work =
  do
    outcome <-
      T.run
        oneJob
        ( T.bind
            ( T.spawn
                ( T.runProcess
                    ( spec
                        helper
                        work
                        "bound-held"
                        (args3 "hold" (work ++ "/bound.ready") (work ++ "/bound.never"))
                    )
                )
            )
            ( \held ->
                T.bind
                  yieldTwice
                  ( \_ ->
                      T.bind
                        ( T.spawn
                            ( T.runProcess
                                ( spec
                                    helper
                                    work
                                    "bound-pending"
                                    (args2 "mark" (work ++ "/bound.forbidden"))
                                )
                            )
                        )
                        ( \pending ->
                            T.bind
                              yieldTwice
                              ( \_ ->
                                  T.bind
                                    ( T.capture
                                        ( T.runProcess
                                            ( spec
                                                helper
                                                work
                                                "bound-overflow"
                                                (args2 "mark" (work ++ "/bound.overflow"))
                                            )
                                        )
                                    )
                                    ( \overflow ->
                                        T.bind
                                          (T.cancel pending (T.CancelReason 704 "pending"))
                                          ( \_ ->
                                              T.bind
                                                (T.cancel held (T.CancelReason 705 "held"))
                                                (\_ -> T.pure overflow)
                                          )
                                    )
                              )
                        )
                  )
            )
        )
    overflow <- success outcome
    assert
      ( case overflow of
          T.Failed error -> (P.errorCode error == 6)
          _ -> False
      )
      "pending queue bound was bypassed"
    absent (work ++ "/bound.forbidden")
    absent (work ++ "/bound.overflow")
    noPending helper work
    putStrLn "PASS task-owned-process-pending-limit"

valueTask helper work name value =
  T.map
    (\_ -> value)
    ( T.checkedProcess
        ( spec
            helper
            work
            name
            (args3 "value" (showInt value) (work ++ ("/" ++ (name ++ ".artifact"))))
        )
    )

-- A synthetic dynamic build diamond: one owned prerequisite is awaited twice;
-- B and C are discovered from its value, then D is discovered from both.
-- Query keys, cache validity and artifact publication belong to a later engine.
diamond helper work jobs =
  do
    let tag = ("diamond-" ++ (showInt jobs ++ "-"))
    let options = T.Options 8192 256 128 (P.ScopeOptions jobs 8 64)
    outcome <-
      T.run
        options
        ( T.bind
            (T.spawn (valueTask helper work (tag ++ "a") 41))
            ( \a ->
                T.bind
                  ( T.spawn
                      ( T.bind
                          (T.await a)
                          (\value -> valueTask helper work (tag ++ "b") (value + 1))
                      )
                  )
                  ( \b ->
                      T.bind
                        ( T.spawn
                            ( T.bind
                                (T.await a)
                                (\value -> valueTask helper work (tag ++ "c") (value + 2))
                            )
                        )
                        ( \c ->
                            T.bind
                              (T.await b)
                              ( \bValue ->
                                  T.bind
                                    (T.await c)
                                    ( \cValue ->
                                        valueTask helper work (tag ++ "d") (bValue + cValue)
                                    )
                              )
                        )
                  )
            )
        )
    result <- success outcome
    assert (result == 85) "diamond result"
    assertFile (work ++ ("/" ++ (tag ++ "a.artifact"))) "41"
    assertFile (work ++ ("/" ++ (tag ++ "b.artifact"))) "42"
    assertFile (work ++ ("/" ++ (tag ++ "c.artifact"))) "43"
    assertFile (work ++ ("/" ++ (tag ++ "d.artifact"))) "85"
    ioReturn result

-- The winning process cannot exit before the losing grandchild publishes
-- its PID. Check disappearance in this same scope, before run's teardown.
choiceProcess helper work = do
  let ready = work ++ "/choice.ready"
  let held = T.checkedProcess (spec helper work "choice-live" (args3 "hold" ready (work ++ "/choice.never")))
  let loser = T.bind (T.spawn held) (\_ -> T.pure 1)
  let winner = T.runProcess (spec helper work "choice-ready" (args2 "after-start" ready))
  let verify = T.checkedProcess (spec helper work "choice-gone" (args2 "assert-gone" ready))
  result <- run (T.bind (T.race loser winner) (\selected -> T.map (\gone -> (selected, gone)) verify))
  case result of
    (Right value, gone) -> assert (exited 23 value && exited 0 gone) "race returned before process reap"
    _ -> bad "unjoined process arm won"
  let cleanup = P.CleanupFailed (P.AsyncError 232 "failed process") (P.AsyncError 233 "cleanup")
  failed <- run (T.capture (T.race (T.fail cleanup) (T.sleep 60000)))
  case failed of
    T.Failed (P.CleanupFailed primary diagnostic) ->
      assert (P.errorCode primary == 232 && P.errorCode diagnostic == 233) "lost process cleanup"
    _ -> bad "cleanup failure did not win"
  putStrLn "PASS race-losing-process-reaped"

main =
  do
    helper <- getEnv "MLF_ASYNC_FIXTURE"
    work <- getEnv "MLF_ASYNC_WORK"
    assert ((stringLength helper > 0) && (stringLength work > 0)) "missing harness paths"
    cold helper work
    join helper work
    dynamic helper work
    cancelRunning helper work
    failFast helper work
    processOutcomes helper work
    queuedCancellation helper work
    ancestorCancellation helper work
    queuedDeadline helper work
    pendingBound helper work
    one <- diamond helper work 1
    many <- diamond helper work 4
    assert (one == many) "jobs changed successful artifact values"
    putStrLn "PASS synthetic-dynamic-diamond-jobs-one-and-four"
    choiceProcess helper work
