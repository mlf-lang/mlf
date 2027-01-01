-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module MLF.Tests.Async.TaskWaitGraph where

import qualified Async.Process as P
import qualified Async.Task.Core as I
import Bootstrap.Types
import MLF.Primitive

-- Both hosts use the committed production Core module directly. The public
-- and Internal facades keep scheduler constructors private; no overlay exists.
self :: I.Task Int
self =
  I.Task
    ( \context complete ->
        case context of
          I.Context (I.Scope queue _ _ _ _ _ _ _) identity _ ->
            asyncNewCompletion
              queue
              (\cell -> I.waitPending context identity cell complete)
              (complete (I.Failed (P.AsyncError 999 "test allocation")))
    )

mutual :: I.Task Int
mutual =
  I.Task
    ( \context complete ->
        case context of
          I.Context scope _ _ ->
            case scope of
              I.Scope queue _ _ _ _ _ _ _ ->
                asyncNewCompletion
                  queue
                  ( \other ->
                      I.launch
                        scope
                        ( I.Task
                            ( \child done ->
                                asyncReadCompletion
                                  other
                                  (\fiber -> I.start (I.await fiber) child done)
                                  (done (I.Failed (P.AsyncError 999 "handshake not initialized")))
                            )
                        )
                        ( \first ->
                            case first of
                              Left error -> complete (I.Failed error)
                              Right a ->
                                I.launch
                                  scope
                                  (I.await a)
                                  ( \second ->
                                      case second of
                                        Left error -> complete (I.Failed error)
                                        Right b ->
                                          do
                                            asyncResolveCompletion other b
                                            I.start (I.await a) context complete
                                  )
                        )
                  )
                  (complete (I.Failed (P.AsyncError 999 "test allocation")))
    )

check task label =
  do
    outcome <- I.run I.defaultOptions task
    case outcome of
      I.Failed error ->
        if (P.errorCode error == 109)
          then putStrLn label
          else do
            putErr (P.errorMessage error ++ "\n")
            exitWith 1
      _ -> exitWith 1

lateCleanup :: I.Task ()
lateCleanup =
  I.Task
    ( \context complete ->
        case context of
          I.Context scope _ _ ->
            case scope of
              I.Scope queue _ _ _ _ _ _ _ ->
                do
                  I.launch
                    scope
                    ( I.Task
                        ( \_ done ->
                            do
                              asyncEnqueue
                                queue
                                ( done
                                    ( I.Failed
                                        ( P.CleanupFailed
                                            (P.AsyncError 610 "primary")
                                            (P.AsyncError 611 "late cleanup")
                                        )
                                    )
                                )
                              ioReturn ()
                        )
                    )
                    (\_ -> ioReturn ())
                  asyncEnqueue queue (complete (I.Failed (P.AsyncError 610 "primary")))
                  ioReturn ()
    )

lateParentCleanup :: I.Task ()
lateParentCleanup =
  I.Task
    ( \parent complete ->
        case parent of
          I.Context (I.Scope queue _ _ _ _ _ _ _) _ stop ->
            do
              I.start
                ( I.withScope
                    ( I.Task
                        ( \context done ->
                            case context of
                              I.Context scope _ _ ->
                                do
                                  I.launch
                                    scope
                                    ( I.Task
                                        ( \_ childDone ->
                                            do
                                              asyncEnqueue
                                                queue
                                                ( childDone
                                                    ( I.Failed
                                                        ( P.CleanupFailed
                                                            (P.AsyncError 612 "child")
                                                            (P.AsyncError 613 "parent-stop cleanup")
                                                        )
                                                    )
                                                )
                                              ioReturn ()
                                        )
                                    )
                                    (\_ -> done (I.Succeeded ()))
                        )
                    )
                )
                parent
                complete
              asyncEnqueue
                queue
                ( do
                    asyncEnqueue
                      queue
                      ( do
                          asyncResolveCompletion stop (I.CancelReason 614 "parent stop")
                          ioReturn ()
                      )
                    ioReturn ()
                )
              ioReturn ()
    )

nestedCleanup =
  do
    result <- I.run I.defaultOptions (I.capture (I.withScope lateCleanup))
    case result of
      I.Succeeded (I.Failed (P.CleanupFailed primary cleanup)) ->
        if ((P.errorCode primary == 610) && (P.errorCode cleanup == 611))
          then ioReturn ()
          else exitWith 1
      _ -> exitWith 1
    stopped <- I.run I.defaultOptions (I.capture lateParentCleanup)
    case stopped of
      I.Failed (P.CleanupFailed primary cleanup) ->
        if ((P.errorCode primary == 122) && (P.errorCode cleanup == 613))
          then ioReturn ()
          else exitWith 1
      _ -> exitWith 1
    putStrLn "PASS nested-late-cleanup-after-primary-and-parent-stop"

probeAncestor :: IntArray -> I.Task ()
probeAncestor observed =
  I.Task
    ( \context complete ->
        case context of
          I.Context (I.Scope queue _ _ _ _ _ _ _) _ _ ->
            do
              asyncEnqueue
                queue
                ( do
                    stop <- I.stopped context
                    writeIntArray
                      observed
                      0
                      ( case stop of
                          Just (I.Cancelled (I.CancelReason code _)) ->
                            if (code == 715) then 1 else 2
                          _ -> 2
                      )
                    complete (I.Succeeded ())
                )
              ioReturn ()
    )

ancestorStop =
  do
    observed <- newIntArray 1 0
    outcome <-
      I.run
        I.defaultOptions
        ( I.taskBind
            (I.spawn (I.withScope (probeAncestor observed)))
            ( \fiber ->
                I.taskBind
                  I.yield
                  ( \_ ->
                      I.taskBind
                        I.yield
                        ( \_ ->
                            I.taskBind
                              (I.cancel fiber (I.CancelReason 715 "ancestor"))
                              (\_ -> I.awaitOutcome fiber)
                        )
                  )
            )
        )
    value <- readIntArray observed 0
    case outcome of
      I.Succeeded (I.Cancelled (I.CancelReason code _)) ->
        if ((value == 1) && (code == 715)) then ioReturn () else exitWith 1
      _ -> exitWith 1
    putStrLn "PASS synchronous-ancestor-stop-before-notification"

rootCancellation =
  do
    observed <- newIntArray 1 0
    let sibling =
          I.Task
            ( \context complete ->
                case context of
                  I.Context (I.Scope _ _ _ _ stop _ _ _) _ _ ->
                    do
                      asyncSubscribeCompletion
                        stop
                        ( \reason ->
                            do
                              writeIntArray observed 0 1
                              complete (I.Cancelled reason)
                        )
                      ioReturn ()
            )
    outcome <-
      I.run
        I.defaultOptions
        ( I.taskBind
            (I.spawn sibling)
            ( \_ ->
                I.taskBind
                  I.yield
                  ( \_ ->
                      I.Task (\_ complete -> complete (I.Cancelled (I.CancelReason 716 "root")))
                  )
            )
        )
    joined <- readIntArray observed 0
    case outcome of
      I.Cancelled (I.CancelReason code _) ->
        if ((code == 716) && (joined == 1)) then ioReturn () else exitWith 1
      _ -> exitWith 1
    putStrLn "PASS cancelled-root-signals-and-joins-sibling"

-- Force both sides of the snapshot boundary. A specific await preserves
-- the event for waitNext. The file gate makes the other exit strictly later.
eventBoundary scope helper work late = do
  let tag = if late then "/later" else "/early"
  let gate = work ++ "/open"
  let arguments = if late then ["hold", work ++ "/ready", gate] else ["exit", "0"]
  let name = work ++ tag
  submitted <- P.submit scope (P.command helper arguments (name ++ ".out") (name ++ ".err"))
  case submitted of
    Left error -> ioReturn (Left error)
    Right handle -> do
      queue <- asyncScopeNew 7 4
      if late
        then ioReturn ()
        else do
          result <- P.awaitProcess scope handle
          case result of
            Right (P.Exited 0 0) -> ioReturn ()
            _ -> exitWith 1
      delay <- asyncNextDelay queue
      asyncScopeClose queue
      if late then writeFile gate "open" else ioReturn ()
      event <- P.waitNext scope P.Forever
      case event of
        Right (P.ProcessEvent actual (P.Exited 0 0)) ->
          if ((delay == (0 - 1)) && P.sameHandle handle actual) then ioReturn (Right actual) else exitWith 1
        _ -> exitWith 1

-- Real handles share slot zero, but their scope and generation differ.
-- Removing one must reject both a foreign event and a replay.
identityProbe first second =
  I.Task
    ( \context complete -> case context of
        I.Context (I.Scope _ _ _ _ _ drained _ _) _ _ -> do
          ticket <- asyncSubscribeCompletion drained (\_ -> ioReturn ())
          let client = I.Client context ticket complete
          let entries = [I.Active first client False]
          case I.takeActive second [] entries of
            Just _ -> exitWith 1
            Nothing -> case I.takeActive first [] entries of
              Nothing -> exitWith 1
              Just (_, rest) -> case I.takeActive first [] rest of
                Just _ -> exitWith 1
                Nothing -> do
                  asyncCancelSubscription ticket
                  complete (I.Succeeded (P.Exited 0 0))
    )

-- A stale handle paired with an empty supervisor or a foreign event
-- breaks the private stream. Both must fail and retain invalid-handle cleanup.
brokenStream stale helper work foreignEvent =
  I.Task
    ( \context complete -> case context of
        I.Context scope _ _ -> case scope of
          I.Scope _ _ _ _ _ drained processes _ -> do
            ticket <- asyncSubscribeCompletion drained (\_ -> ioReturn ())
            let client = I.Client context ticket complete
            let book = I.Book 1 [I.Active stale client False] I.emptyQueue
            let spec = P.command helper ["exit", "0"] (work ++ "/other.out") (work ++ "/other.err")
            if foreignEvent then ioBind (P.submit processes spec) (\_ -> ioReturn ()) else ioReturn ()
            after <- I.events scope book 1 P.Forever
            case after of
              I.Book 0 [] (I.Queue 0 Nothing [] []) -> ioReturn ()
              _ -> exitWith 1
    )

checkBroken stale helper work foreignEvent = do
  outcome <- I.run I.defaultOptions (brokenStream stale helper work foreignEvent)
  case outcome of
    I.Failed (P.CleanupFailed (P.AsyncError 112 _) (P.AsyncError 4 _)) -> ioReturn ()
    _ -> exitWith 1

-- The terminal event has already returned its reservation to the ready
-- queue when stop is published. The callback must see stop and cleanup.
terminalStop broken calls =
  I.Task
    ( \context complete -> case context of
        I.Context scope _ stop -> case scope of
          I.Scope _ _ _ _ _ drained _ _ -> do
            ticket <- asyncSubscribeCompletion drained (\_ -> ioReturn ())
            if broken then ioBind (asyncCancelSubscription ticket) (\_ -> ioReturn ()) else ioReturn ()
            let client =
                  I.Client
                    context
                    ticket
                    ( \value -> do
                        count <- readIntArray calls 0
                        writeIntArray calls 0 (count + 1)
                        complete value
                    )
            I.wake scope client Nothing (I.Succeeded (P.Exited 0 55))
            asyncResolveCompletion stop (I.CancelReason 725 "same turn")
            ioReturn ()
    )

-- Occupy all four callback slots, with no extra completion cells. Rejection
-- must precede submit; even a quick child must leave no output file.
reservationFull specification =
  I.Task
    ( \context complete -> case context of
        I.Context (I.Scope _ _ _ _ _ drained _ _) _ _ -> do
          let reserve = asyncSubscribeCompletion drained (\_ -> ioReturn ())
          a <- reserve
          b <- reserve
          c <- reserve
          d <- reserve
          I.admitProcess
            context
            specification
            Nothing
            ( \value -> do
                I.dropSubscriptions [a, b, c, d]
                complete value
            )
    )

coordinatorChecks = do
  helper <- getEnv "MLF_ASYNC_FIXTURE"
  work <- getEnv "MLF_ASYNC_WORK"
  early <- P.withProcessScope P.defaultOptions (\scope -> eventBoundary scope helper work False)
  late <- P.withProcessScope P.defaultOptions (\scope -> eventBoundary scope helper work True)
  case (early, late) of
    (Right first, Right second) -> do
      checkBroken first helper work False
      checkBroken first helper work True
      exact <- I.run I.defaultOptions (identityProbe first second)
      case exact of
        I.Succeeded (P.Exited 0 0) -> ioReturn ()
        _ -> exitWith 1
    _ -> exitWith 1
  let options = I.Options 7 4 1 (P.ScopeOptions 1 0 1)
  let forbidden = work ++ "/forbidden.out"
  full <- I.run options (reservationFull (P.command helper ["exit", "0"] forbidden (work ++ "/forbidden.err")))
  launched <- fileExists forbidden
  case full of
    I.Failed (P.AsyncError 104 _) -> if launched then exitWith 1 else ioReturn ()
    _ -> exitWith 1
  calls <- newIntArray 1 0
  race <- I.run options (terminalStop False calls)
  once <- readIntArray calls 0
  case race of
    I.Failed (P.CleanupFailed (P.AsyncError 122 _) (P.AsyncError 55 _)) -> if (once == 1) then ioReturn () else exitWith 1
    _ -> exitWith 1
  lost <- I.run options (terminalStop True calls)
  twice <- readIntArray calls 0
  case lost of
    I.Failed (P.AsyncError 106 _) -> if (twice == 2) then ioReturn () else exitWith 1
    _ -> exitWith 1

cleanupErrors =
  do
    let failed = I.processStopped (I.Failed (P.AsyncError 600 "primary")) (P.Exited 0 5)
    let cancelled = I.processStopped (I.Cancelled (I.CancelReason 601 "stop")) (P.Cancelled 601 6)
    case failed of
      I.Failed (P.CleanupFailed primary cleanup) ->
        if ((P.errorCode primary == 600) && (P.errorCode cleanup == 5))
          then ioReturn ()
          else exitWith 1
      _ -> exitWith 1
    case cancelled of
      I.Failed (P.CleanupFailed primary cleanup) ->
        if ((P.errorCode primary == 122) && (P.errorCode cleanup == 6))
          then ioReturn ()
          else exitWith 1
      _ -> exitWith 1
    coordinatorChecks
    putStrLn "PASS primary-and-cleanup-errors-retained"

-- Reserve the entire callback budget at delivery, before closing the
-- coordinator. A leaked losing wait, timer or scope subscription fails here.
checkSlots drained count registered =
  if count == 0
    then I.dropSubscriptions registered
    else do
      slot <- asyncSubscribeCompletion drained (\_ -> ioReturn ())
      status <- asyncSubscriptionStatus slot
      if status == 0 then checkSlots drained (count - 1) (slot : registered) else exitWith 1

-- A terminal process event is ready after the winner has joined. Inject
-- the parent stop before delivery and verify that cleanup still reaches it.
losingEvent :: I.Context -> Int -> I.Task P.ProcessOutcome
losingEvent parent mode =
  I.Task
    ( \context done -> case context of
        I.Context scope _ _ -> case scope of
          I.Scope _ _ _ _ stop drained _ (I.Limits _ _ _ shared _ _ _) -> case parent of
            I.Context (I.Scope _ _ edges failure _ _ _ _) identity parentStop -> do
              edge <- readIntTable edges identity
              if edge == 0 then ioReturn () else exitWith 1
              ticket <- asyncSubscribeCompletion drained (\_ -> ioReturn ())
              listener <-
                asyncSubscribeCompletion
                  stop
                  ( \_ -> do
                      I.wake scope (I.Client context ticket done) Nothing (I.Succeeded (P.Exited 0 57))
                      case mode of
                        1 -> I.signalStop shared parentStop (I.CancelReason 735 "late stop")
                        2 -> I.signalStop shared failure (P.AsyncError 736 "late failure")
                        _ -> ioReturn ()
                  )
              status <- asyncSubscriptionStatus listener
              if status == 0 then ioReturn () else exitWith 1
    )

observeChoice mode calls =
  I.Task
    ( \parent done -> case parent of
        I.Context (I.Scope _ _ edges _ _ drained _ (I.Limits _ _ _ shared _ _ _)) identity _ -> do
          let winner = I.taskPure (P.Exited 0 0)
          let task = I.select winner [losingEvent parent mode, I.taskBind (I.sleep 60000) (\_ -> winner)]
          I.start
            (I.capture task)
            parent
            ( \result -> do
                count <- readIntArray calls 0
                writeIntArray calls 0 (count + 1)
                edge <- readIntTable edges identity
                live <- readIntArray shared 0
                if edge == 0 && live == 1 then ioReturn () else exitWith 1
                checkSlots drained 20 []
                done result
            )
    )

checkChoice mode = do
  calls <- newIntArray 1 0
  result <- I.run (I.Options 128 20 5 P.defaultOptions) (observeChoice mode calls)
  once <- readIntArray calls 0
  if once == 1 then ioReturn () else exitWith 1
  case result of
    I.Succeeded (I.Failed (P.AsyncError 57 _)) -> if mode == 0 then ioReturn () else exitWith 1
    I.Failed (P.CleanupFailed primary (P.AsyncError 57 _)) ->
      if (mode == 1 && P.errorCode primary == 122) || (mode == 2 && P.errorCode primary == 736)
        then ioReturn ()
        else exitWith 1
    _ -> exitWith 1

-- Both ready roots enqueue their terminal deliveries before either can
-- enqueue a drain. The second deliver must still see a running arm.
readyEvent :: P.ProcessOutcome -> I.Task P.ProcessOutcome
readyEvent outcome =
  I.Task
    ( \context done -> case context of
        I.Context scope _ _ -> case scope of
          I.Scope _ _ _ _ _ drained _ _ -> do
            ticket <- asyncSubscribeCompletion drained (\_ -> ioReturn ())
            let observed = \value -> do
                  stop <- I.stopped context
                  case stop of
                    Nothing -> done value
                    Just _ -> exitWith 1
            I.wake scope (I.Client context ticket observed) Nothing (I.Succeeded outcome)
    )

checkedEvent :: P.ProcessOutcome -> I.Task P.ProcessOutcome
checkedEvent outcome = I.taskBind (readyEvent outcome) I.checkedOutcome

checkTerminal :: Int -> P.ProcessOutcome -> IO ()
checkTerminal code outcome = do
  result <- I.run I.defaultOptions (I.capture (checkedEvent outcome))
  case result of
    I.Succeeded (I.Failed (P.CleanupFailed primary (P.AsyncError 58 _))) ->
      if P.errorCode primary == code then ioReturn () else exitWith 1
    _ -> exitWith 1

batchCleanup = do
  checkTerminal 120 (P.Exited 0 58)
  checkTerminal 121 (P.LaunchFailed 3 58)
  checkTerminal 122 (P.Cancelled 4 58)
  checkTerminal 123 (P.TimedOut 58)
  let left = checkedEvent (P.Exited 0 0)
  let right = checkedEvent (P.Exited 0 58)
  lost <- I.run I.defaultOptions (I.race left right)
  case lost of
    I.Failed (P.AsyncError 58 _) -> ioReturn ()
    _ -> exitWith 1
  isolated <- I.run I.defaultOptions (I.race left (I.capture right))
  case isolated of
    I.Succeeded (Left (P.Exited 0 0)) -> ioReturn ()
    _ -> exitWith 1
  ordinary <- I.run I.defaultOptions (I.race left (checkedEvent (P.Exited 7 0)))
  case ordinary of
    I.Succeeded (Left (P.Exited 0 0)) -> ioReturn ()
    _ -> exitWith 1

choiceChecks = do
  batchCleanup
  checkChoice 0
  checkChoice 1
  checkChoice 2
  putStrLn "PASS select-parent-stop-cleanup-and-reservations"

main =
  do
    check self "PASS self-await-rejected"
    check mutual "PASS mutual-wait-cycle-rejected"
    cleanupErrors
    nestedCleanup
    ancestorStop
    rootCancellation
    choiceChecks
