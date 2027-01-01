-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module MLF.Tests.Async.TaskMain where

import qualified Async.Process as P
import qualified Async.Task as T
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

bad :: forall a. String -> IO a
bad message =
  do
    putErr ("TASK TEST FAILURE: " ++ (message ++ "\n"))
    exitWith 1

assert :: Bool -> String -> IO ()
assert condition message = if condition then ioReturn () else bad message

success :: forall a. T.Outcome a -> IO a
success outcome =
  case outcome of
    T.Succeeded value -> ioReturn value
    T.Failed error -> bad (P.errorMessage error)
    T.Cancelled (T.CancelReason _ message) -> bad message

failed :: forall a. Int -> T.Outcome a -> Bool
failed code outcome =
  case outcome of
    T.Failed error -> (P.errorCode error == code)
    _ -> False

cancelled :: forall a. Int -> T.Outcome a -> Bool
cancelled code outcome =
  case outcome of
    T.Cancelled (T.CancelReason actual _) -> (actual == code)
    _ -> False

integers :: [Int] -> [Int] -> Bool
integers xs ys =
  case xs of
    [] ->
      case ys of
        [] -> True
        _ -> False
    x : rest ->
      case ys of
        y : more -> ((x == y) && integers rest more)
        _ -> False

run :: forall a. T.Task a -> IO a
run task =
  do
    outcome <- T.run T.defaultOptions task
    success outcome

after :: forall a. Int -> a -> T.Task a
after delay value = T.bind (T.sleep delay) (\_ -> T.pure value)

list3 a b c = [a, b, c]

mixed =
  do
    result <-
      run
        ( T.bind
            (T.spawn (after 1 41))
            ( \number ->
                T.bind
                  (T.spawn (after 0 "typed"))
                  ( \text ->
                      T.bind
                        (T.spawn (after 2 (\n -> (n + 1))))
                        ( \function ->
                            T.bind
                              (T.await number)
                              ( \n ->
                                  T.bind
                                    (T.await text)
                                    ( \s ->
                                        T.bind
                                          (T.await function)
                                          ( \f ->
                                              T.bind
                                                (T.await number)
                                                (\again -> T.pure (f n, s, again))
                                          )
                                    )
                              )
                        )
                  )
            )
        )
    case result of
      (n, s, again) ->
        assert
          ((n == 42) && (eqString s "typed" && (again == 41)))
          "heterogeneous retained results"
    putStrLn "PASS mixed-values-functions-repeat-await"

queuedCancel =
  do
    result <-
      run
        ( T.bind
            (T.spawn (T.fail (P.AsyncError 201 "must never start")))
            ( \fiber ->
                T.bind (T.cancel fiber (T.CancelReason 7 "queued")) (\_ -> T.awaitOutcome fiber)
            )
        )
    assert (cancelled 7 result) "cancelled queued child ran"
    putStrLn "PASS queued-cancellation"

sleepCancel =
  do
    result <-
      run
        ( T.bind
            (T.spawn (after 60000 8))
            ( \fiber ->
                T.bind
                  T.yield
                  ( \_ ->
                      T.bind
                        (T.cancel fiber (T.CancelReason 8 "sleeping"))
                        (\_ -> T.awaitOutcome fiber)
                  )
            )
        )
    assert (cancelled 8 result) "sleep cancellation did not win"
    putStrLn "PASS sleeping-cancellation"

completedCancel =
  do
    value <-
      run
        ( T.bind
            (T.spawn (T.pure 9))
            ( \fiber ->
                T.bind
                  (T.await fiber)
                  (\_ -> T.bind (T.cancel fiber (T.CancelReason 9 "late")) (\_ -> T.await fiber))
            )
        )
    assert (value == 9) "late cancellation changed committed success"
    putStrLn "PASS completed-cancellation"

waitingCancel =
  do
    value <-
      run
        ( T.bind
            (T.spawn (after 2 17))
            ( \shared ->
                T.bind
                  (T.spawn (T.await shared))
                  ( \consumer ->
                      T.bind
                        T.yield
                        ( \_ ->
                            T.bind
                              (T.cancel consumer (T.CancelReason 10 "consumer"))
                              ( \_ ->
                                  T.bind
                                    (T.awaitOutcome consumer)
                                    ( \cancelledConsumer ->
                                        T.bind
                                          (T.await shared)
                                          (\answer -> T.pure (cancelledConsumer, answer))
                                    )
                              )
                        )
                  )
            )
        )
    case value of
      (stopped, answer) ->
        assert (cancelled 10 stopped && (answer == 17)) "consumer cancelled shared prerequisite"
    putStrLn "PASS waiting-cancellation-shared-prerequisite"

captureErrors =
  do
    outcome <- run (T.bind (T.spawn (T.capture (T.fail (P.AsyncError 202 "expected")))) T.await)
    assert (failed 202 outcome) "capture inside child did not recover"
    escaped <-
      T.run
        T.defaultOptions
        (T.bind (T.spawn (T.fail (P.AsyncError 203 "unhandled"))) T.awaitOutcome)
    assert (failed 203 escaped) "awaitOutcome undid fail-fast supervision"
    putStrLn "PASS capture-and-fail-fast"

nested =
  do
    result <-
      run
        ( T.capture
            ( T.withScope
                (T.bind (T.spawn (T.fail (P.AsyncError 204 "nested"))) (\_ -> after 60000 1))
            )
        )
    assert (failed 204 result) "nested failure escaped capture or join hung"
    values <- run (T.withScope (T.all 2 (list3 (after 2 1) (T.pure 2) (after 0 3))))
    assert (integers values (list3 1 2 3)) "nested result order"
    putStrLn "PASS nested-failure-isolation"

ordered =
  do
    values <- run (T.all 2 (list3 (after 3 10) (after 0 20) (after 1 30)))
    assert (integers values (list3 10 20 30)) "all result order"
    collected <-
      run (T.collect 2 (list3 (T.pure 1) (T.fail (P.AsyncError 205 "collected")) (T.pure 3)))
    assert
      ( case collected of
          [T.Succeeded 1, failure, T.Succeeded 3] -> failed 205 failure
          _ -> False
      )
      "collect did not preserve failure data and order"
    let limited = T.Options 4096 64 3 (P.ScopeOptions 1 4 100)
    bounded <- T.run limited (T.mapConcurrentlyN 2 (\n -> after 0 (n + 1)) (L.replicate 40 4))
    boundedValues <- success bounded
    assert
      ((L.length boundedValues == 40) && L.all (\n -> (n == 5)) boundedValues)
      "bounded fan-out exceeded live fiber limit"
    putStrLn "PASS bounded-ordered-combinators"

invalid =
  do
    width <- T.run T.defaultOptions (T.all 0 [T.pure 1])
    assert (failed 101 width) "zero width was accepted"
    duration <- T.run T.defaultOptions (T.sleep (0 - 1))
    assert (failed 101 duration) "negative sleep was accepted"
    limit <- T.run (T.Options 7 4 1 P.defaultOptions) (T.spawn (T.pure 1))
    assert (failed 104 limit) "live limit did not reject"
    callback <-
      T.run
        (T.Options 128 4 8 P.defaultOptions)
        (T.all 2 [after 1 1, after 1 2])
    assert (failed 104 callback) "callback bound did not reject"
    nestedLimit <-
      T.run (T.Options 1024 64 2 P.defaultOptions) (T.withScope (T.spawn (T.pure 1)))
    assert (failed 104 nestedLimit) "nested group bypassed invocation live limit"
    putStrLn "PASS explicit-admission-errors"

deadlines =
  do
    expired <- T.run T.defaultOptions (T.withTimeout 0 (after 60000 1))
    assert (failed 124 expired) "deadline did not expire"
    value <- run (T.withTimeout 60000 (T.pure 24))
    assert (value == 24) "completed deadline task changed outcome"
    joins <-
      T.run
        T.defaultOptions
        (T.withTimeout 1 (T.bind (T.spawn (after 60000 1)) (\_ -> T.pure 2)))
    assert (failed 124 joins) "deadline failed to include child joins"
    putStrLn "PASS monotonic-deadline-and-join"

scopeCancel =
  do
    outcome <-
      T.run
        T.defaultOptions
        (T.bind (T.spawn (after 60000 1)) (\_ -> T.cancelScope (T.CancelReason 25 "scope")))
    assert (cancelled 25 outcome) "scope cancellation did not join"
    negative <- T.run T.defaultOptions (T.cancelScope (T.CancelReason (0 - 1) "negative reason"))
    assert (cancelled (0 - 1) negative) "task reason leaked into bounded process protocol"
    root <-
      T.run
        T.defaultOptions
        ( T.bind
            (T.spawn (after 60000 1))
            ( \_ ->
                T.bind
                  (T.spawn (after 60000 2))
                  ( \victim ->
                      T.bind
                        T.yield
                        ( \_ ->
                            T.bind
                              (T.cancel victim (T.CancelReason 26 "root await"))
                              (\_ -> T.await victim)
                        )
                  )
            )
        )
    assert (cancelled 26 root) "cancelled root did not cancel-and-join sibling"
    putStrLn "PASS scope-cancellation"

jobsOne =
  do
    let options = T.Options 8192 256 100 (P.ScopeOptions 1 8 100)
    outcome <-
      T.run
        options
        ( T.bind
            ( T.spawn
                (T.bind (T.spawn (after 1 40)) (\child -> T.map (\n -> (n + 2)) (T.await child)))
            )
            T.await
        )
    value <- success outcome
    assert (value == 42) "jobs=1 logical dependency deadlocked"
    putStrLn "PASS jobs-one-dynamic-dependencies"

escaped =
  do
    fiber <- run (T.withScope (T.spawn (T.pure 1)))
    outcome <- T.run T.defaultOptions (T.await fiber)
    assert (failed 105 outcome) "escaped fiber was usable in a new scope"
    cross <-
      run (T.capture (T.bind (T.spawn (T.pure 2)) (\fiber -> T.withScope (T.await fiber))))
    assert (failed 105 cross) "cross-scope fiber was accepted"
    putStrLn "PASS escaped-and-cross-scope-rejection"

choiceOrder = do
  first <- run (T.race (T.bind T.yield (\_ -> T.pure 21)) (T.bind T.yield (\_ -> T.pure (showInt 22))))
  assert (case first of Left 21 -> True; _ -> False) "FIFO race"
  let unjoined = T.bind (T.spawn (after 60000 1)) (\_ -> T.pure 7)
  second <- run (T.race unjoined (T.pure "joined"))
  assert (case second of Right text -> eqString text "joined"; _ -> False) "root beat an already joined group"
  single <- run (T.select (T.pure 17) [])
  assert (case single of (0, 17) -> True; _ -> False) "singleton select"
  picked <- run (T.select unjoined [after 60000 2, T.pure 42, T.pure 43])
  assert (case picked of (2, 42) -> True; _ -> False) "select index or FIFO"
  captured <- run (T.select (T.capture (T.fail (P.AsyncError 230 "data"))) [T.capture (T.pure 1)])
  assert (case captured of (0, value) -> failed 230 value; _ -> False) "captured failure as data"
  putStrLn "PASS race-select-joined-fifo"

-- The first arm is fully reserved, but cannot start its body before the
-- second arm's admission fails. Its root and all reservations must be
-- returned before the recovery continuation can start another group.
choiceLimit cells callbacks live = do
  let options = T.Options cells callbacks live P.defaultOptions
  let arms = T.pure 2 : panic "select forced tail past failed admission"
  let rejected = T.select (after 60000 1) arms
  result <-
    T.run
      options
      ( T.bind
          (T.capture rejected)
          ( \outcome ->
              T.map (\ok -> (outcome, ok)) (T.withScope (T.pure 31))
          )
      )
  pair <- success result
  case pair of
    (failure, ok) -> assert (failed 104 failure && ok == 31) "partial admission did not roll back"

failUnit :: P.AsyncError -> T.Task ()
failUnit error = T.fail error

-- The right yield drains before the nested left arm can publish its result.
-- A handled failure is data. An unhandled cleanup must survive the lost race.
nestedDiagnostic :: forall a. T.Task a -> T.Task () -> IO ()
nestedDiagnostic inner other = do
  direct <- T.run T.defaultOptions (T.race inner other)
  case direct of
    T.Failed (P.AsyncError 233 _) -> ioReturn ()
    _ -> bad "uncaptured losing cleanup disappeared or was duplicated"
  handled <- run (T.capture inner)
  assert (failed 233 handled) "inner capture lost cleanup"
  isolated <- run (T.race (T.capture inner) other)
  assert (case isolated of Right () -> True; _ -> False) "captured cleanup escaped"
  outer <- run (T.capture (T.race inner other))
  assert (failed 233 outer) "outer capture lost cleanup"

choiceCleanup = do
  let cleanup = P.CleanupFailed (P.AsyncError 232 "p") (P.AsyncError 233 "c")
  let inner = T.race (T.pure ()) (failUnit cleanup)
  nestedDiagnostic inner T.yield
  -- Allow the extra root and drain to run before the other arm stops
  -- the group. With just one yield, cancellation precedes recovery.
  let scoped = T.withScope inner
  nestedDiagnostic scoped (T.bind T.yield (\_ -> T.bind T.yield (\_ -> T.yield)))
  interrupted <- T.run T.defaultOptions (T.race (T.capture scoped) T.yield)
  assert (failed 233 interrupted) "stop before capture erased cleanup"
  ordinary <- run (T.race (T.pure ()) (failUnit (P.AsyncError 233 "c")))
  assert (case ordinary of Left () -> True; _ -> False) "ordinary loser changed winner"
  primary <- run (T.capture (T.race inner (T.bind T.yield (\_ -> failUnit (P.AsyncError 234 "winner")))))
  case primary of
    T.Failed (P.CleanupFailed (P.AsyncError 234 _) (P.AsyncError 233 _)) -> ioReturn ()
    _ -> bad "primary lost nested cleanup"

choiceFailure = do
  choiceCleanup
  let child = T.bind (T.spawn (T.fail (P.AsyncError 231 "descendant"))) (\_ -> T.pure 1)
  failure <- run (T.capture (T.race (after 60000 7) child))
  assert (failed 231 failure) "failure could not win after join"
  stopped <- T.run T.defaultOptions (T.capture (T.select (T.cancelScope (T.CancelReason 32 "arm")) [T.sleep 60000]))
  assert (cancelled 32 stopped) "capture swallowed arm cancellation"
  choiceLimit 256 8 4
  choiceLimit 256 9 4
  choiceLimit 256 32 2
  retained <- T.run (T.Options 16 32 8 P.defaultOptions) (T.select (after 60000 1) [T.pure 2])
  assert (failed 104 retained) "second arm bypassed retained cell bound"
  putStrLn "PASS race-select-failure-and-admission-rollback"

main =
  do
    mixed
    queuedCancel
    sleepCancel
    completedCancel
    waitingCancel
    captureErrors
    nested
    ordered
    invalid
    deadlines
    scopeCancel
    jobsOne
    escaped
    choiceOrder
    choiceFailure
