-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Async.Task.Core where

import Async.Process (AsyncError (..))
import qualified Async.Process as P
import qualified Async.Process.Internal as PI
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive hiding (runProcess)

-- Internal scheduler implementation and explicit white-box test interface.
-- Public Task and Internal facades keep constructors private.
-- Only uniform IO Unit resumptions enter the runtime queue. Generic outcomes
-- never pass through an IntTable or an ID-to-value lookup. Constructors stay
-- private, including the resolver endpoint inside Fiber.
data Task a
  = Task (Context -> (Outcome a -> IO ()) -> IO ())
  | Composed (Context -> (Result a -> IO ()) -> IO ())

-- A successful join can fail solely because of cleanup. Keep that origin
-- through bind and nested groups until capture handles it or a fiber commits
-- it. An ordinary failure with the same code and message is still ordinary.
data Result a = Finished (Outcome a) | CleanupOnly AsyncError

asOutcome :: forall a. Result a -> Outcome a
asOutcome result = case result of
  Finished outcome -> outcome
  CleanupOnly error -> Failed error

data Fiber a = Fiber Scope Int (Completion (Outcome a)) (Completion CancelReason)

data Outcome a = Succeeded a | Failed AsyncError | Cancelled CancelReason

data CancelReason = CancelReason Int String

-- Retained cells, callback reservations, maximum live fibers, process options.
-- A waiting fiber consumes retained memory, but no process/runnable permit.
data Options = Options Int Int Int P.ScopeOptions

data Scope
  = Scope
      AsyncScope
      IntArray
      IntTable
      (Completion AsyncError)
      (Completion CancelReason)
      ( Completion
          ()
      )
      P.ProcessScope
      Limits

-- Counts and process ownership are shared by all groups of one run.
-- IntArray: 0 live fibers, 1 a stop was published since the last sweep.
-- Cleanup, on the other hand, belongs to the particular group.
data Limits = Limits Int Int Int IntArray (Completion AsyncError) (Maybe Context) (STArray IOWorld Book)

data Context = Context Scope Int (Completion CancelReason)

-- Only process continuations have a common type. No lookup of fiber values.
data Client = Client Context AsyncSubscription (Outcome P.ProcessOutcome -> IO ())

data Active = Active P.ProcessHandle Client Bool

data Pending = Pending Client P.ProcessSpec (Maybe Int)

data Book = Book Int [Active] Queue

-- Count, earliest rear deadline, front with per-suffix minima, rear in
-- reverse order. Even equal deadlines take amortized constant time to pop.
data Queue = Queue Int (Maybe Int) [(Pending, Maybe Int)] [Pending]

emptyQueue :: Queue
emptyQueue = Queue 0 Nothing [] []

emptyBook :: Book
emptyBook = Book 0 [] emptyQueue

signalStop :: forall a. IntArray -> Completion a -> a -> IO ()
signalStop shared cell value = do
  accepted <- asyncResolveCompletion cell value
  if (accepted == 0) then writeIntArray shared 1 1 else unit

defaultOptions :: Options
defaultOptions = Options 65536 8192 4096 P.defaultOptions

unit :: IO ()
unit = ioReturn ()

runtimeError :: Int -> String -> AsyncError
runtimeError code operation =
  AsyncError (100 + code) (operation ++ (" (async status " ++ (showInt code ++ ")")))

limitError :: AsyncError
limitError = runtimeError 4 "retained completion or live fiber limit reached"

-- Metadata: 0 next fiber ID, 1 live fibers, 2 closed, 3 identity probe,
-- 4 first accepted failure came solely from cleanup.
-- Identity is tested through a private mutable bit, without requiring pointer
-- equality or manufacturing any typed handle. No callback runs between writes.
sameScope :: Scope -> Scope -> IO Bool
sameScope (Scope _ first _ _ _ _ _ _) (Scope _ second _ _ _ _ _ _) =
  do
    writeIntArray first 3 0
    writeIntArray second 3 1
    value <- readIntArray first 3
    ioReturn (value == 1)

stopped :: Context -> IO (Maybe (Outcome ()))
stopped (Context (Scope _ metadata _ failure stoppedScope _ _ (Limits _ _ _ _ _ parent _)) _ stoppedFiber) =
  do
    closed <- readIntArray metadata 2
    if (closed == 1)
      then ioReturn (Just (Failed (runtimeError 3 "scope is closed")))
      else do
        inherited <-
          case parent of
            Nothing -> ioReturn Nothing
            Just context -> stopped context
        case inherited of
          Just outcome -> ioReturn (Just outcome)
          Nothing ->
            asyncReadCompletion
              failure
              (\error -> ioReturn (Just (Failed error)))
              ( asyncReadCompletion
                  stoppedScope
                  (\reason -> ioReturn (Just (Cancelled reason)))
                  ( asyncReadCompletion
                      stoppedFiber
                      (\reason -> ioReturn (Just (Cancelled reason)))
                      (ioReturn Nothing)
                  )
              )

stopAs :: forall a. Outcome () -> Outcome a
stopAs outcome =
  case outcome of
    Failed error -> Failed error
    Cancelled reason -> Cancelled reason
    Succeeded _ -> Failed (runtimeError 12 "invalid stop outcome")

start :: forall a. Task a -> Context -> (Outcome a -> IO ()) -> IO ()
start task context complete =
  startResult task context (\result -> complete (asOutcome result))

startResult :: forall a. Task a -> Context -> (Result a -> IO ()) -> IO ()
startResult task context complete =
  do
    stop <- stopped context
    let done = \outcome -> complete (Finished outcome)
    case stop of
      Just outcome -> done (stopAs outcome)
      Nothing -> case task of
        Task action -> action context done
        Composed action -> action context complete

taskPure :: forall a. a -> Task a
taskPure value = Task (\_ complete -> complete (Succeeded value))

taskMap :: forall a b. (a -> b) -> Task a -> Task b
taskMap function task = taskBind task (\value -> taskPure (function value))

taskBind :: forall a b. Task a -> (a -> Task b) -> Task b
taskBind task next =
  Composed
    ( \context complete ->
        startResult
          task
          context
          ( \result ->
              case result of
                Finished (Succeeded value) -> startResult (next value) context complete
                Finished (Failed error) -> complete (Finished (Failed error))
                Finished (Cancelled reason) -> complete (Finished (Cancelled reason))
                CleanupOnly error -> complete (CleanupOnly error)
          )
    )

taskFail :: forall a. AsyncError -> Task a
taskFail error = Task (\_ complete -> complete (Failed error))

-- Recovery happens inside the child's task before its fiber reports failure.
-- External cancellation remains cancellation and is never converted to success.
capture :: forall a. Task a -> Task (Outcome a)
capture task =
  Task
    ( \context complete ->
        startResult
          task
          context
          ( \result ->
              case asOutcome result of
                Succeeded value -> complete (Succeeded (Succeeded value))
                Failed error ->
                  do
                    stop <- stopped context
                    case stop of
                      Nothing -> complete (Succeeded (Failed error))
                      Just external -> case result of
                        CleanupOnly diagnostic -> complete (attachCleanup external diagnostic)
                        Finished _ -> complete (preserveCleanup external error)
                Cancelled reason -> complete (Cancelled reason)
          )
    )

-- Cancellation still propagates through capture, but cleanup failure is never
-- turned back into an ordinary cancellation or overwritten primary failure.
preserveCleanup :: forall a. Outcome () -> AsyncError -> Outcome a
preserveCleanup external original =
  case original of
    CleanupFailed _ cleanup -> attachCleanup external cleanup
    _ -> stopAs external

attachCleanup :: forall a. Outcome () -> AsyncError -> Outcome a
attachCleanup external cleanup =
  Failed
    ( CleanupFailed
        ( case external of
            Failed primary -> primary
            Cancelled (CancelReason code message) ->
              AsyncError 122 ("task cancelled (" ++ (showInt code ++ ("): " ++ message)))
            Succeeded _ -> runtimeError 12 "invalid external stop"
        )
        cleanup
    )

finish :: forall a. Context -> Completion (Outcome a) -> Result a -> IO ()
finish (Context (Scope _ metadata edges failure scopeStop drained _ (Limits _ _ _ shared cleanup _ _)) identity _) cell result =
  do
    let outcome = asOutcome result
    accepted <- asyncResolveCompletion cell outcome
    if (accepted == 0)
      then do
        writeIntTable edges identity 0
        total <- readIntArray shared 0
        writeIntArray shared 0 (total - 1)
        let record = \error -> ioBind (asyncResolveCompletion cleanup error) (\_ -> unit)
        case result of
          CleanupOnly error -> record error
          Finished (Failed (CleanupFailed _ error)) -> record error
          _ -> unit
        active <- readIntArray metadata 1
        writeIntArray metadata 1 (active - 1)
        if (active == 1)
          then ioBind (asyncResolveCompletion drained ()) (\_ -> unit)
          else unit
        case outcome of
          Failed error -> do
            first <- asyncResolveCompletion failure error
            if first == 0
              then do
                case result of
                  CleanupOnly _ -> writeIntArray metadata 4 1
                  Finished _ -> unit
                writeIntArray shared 1 1
              else unit
          Cancelled reason ->
            if (identity == 0)
              then signalStop shared scopeStop reason
              else unit
          _ -> unit
      else unit

launch :: forall a b. Scope -> Task a -> (Either AsyncError (Fiber a) -> IO b) -> IO b
launch scope task complete =
  case scope of
    Scope queue metadata _ _ _ _ _ (Limits maximum _ _ shared _ _ _) ->
      do
        closed <- readIntArray metadata 2
        active <- readIntArray metadata 1
        total <- readIntArray shared 0
        if (closed == 1)
          then complete (Left (runtimeError 3 "scope is closed"))
          else
            if (total >= maximum)
              then complete (Left limitError)
              else
                asyncNewCompletion
                  queue
                  ( \cell ->
                      asyncNewCompletion
                        queue
                        ( \stop ->
                            do
                              identity <- readIntArray metadata 0
                              writeIntArray metadata 0 (identity + 1)
                              writeIntArray metadata 1 (active + 1)
                              writeIntArray shared 0 (total + 1)
                              let context = Context scope identity stop
                              queued <-
                                asyncEnqueue queue (startResult task context (finish context cell))
                              status <- asyncSubscriptionStatus queued
                              if (status == 0)
                                then complete (Right (Fiber scope identity cell stop))
                                else do
                                  finish
                                    context
                                    cell
                                    (Finished (Failed (runtimeError status "cannot enqueue fiber")))
                                  complete (Left (runtimeError status "cannot enqueue fiber"))
                        )
                        (complete (Left limitError))
                  )
                  (complete (Left limitError))

spawn :: forall a. Task a -> Task (Fiber a)
spawn task =
  Task
    ( \context complete ->
        case context of
          Context scope _ _ ->
            launch
              scope
              task
              ( \result ->
                  case result of
                    Left error -> complete (Failed error)
                    Right fiber -> complete (Succeeded fiber)
              )
    )

dropSubscriptions :: [AsyncSubscription] -> IO ()
dropSubscriptions subscriptions =
  case subscriptions of
    [] -> unit
    subscription : rest ->
      do
        asyncCancelSubscription subscription
        dropSubscriptions rest

subscriptionsOK :: [AsyncSubscription] -> IO Int
subscriptionsOK subscriptions =
  case subscriptions of
    [] -> ioReturn 0
    subscription : rest ->
      do
        status <- asyncSubscriptionStatus subscription
        if (status == 0) then subscriptionsOK rest else ioReturn status

-- Each fiber has at most one dynamic wait edge. IDs identify graph metadata
-- only; the typed cell always arrives directly through the opaque Fiber.
reaches :: IntTable -> Int -> Int -> IO Bool
reaches edges current wanted =
  if (current == wanted)
    then ioReturn True
    else do
      target <- readIntTable edges current
      if (target == 0) then ioReturn False else reaches edges (target - 1) wanted

resumeWait ::
  forall a.
  Context ->
  IntArray ->
  Completion [AsyncSubscription] ->
  (Outcome a -> IO ()) ->
  Outcome a ->
  IO ()
resumeWait context won subscriptions complete outcome =
  do
    already <- readIntArray won 0
    if (already == 1)
      then unit
      else do
        writeIntArray won 0 1
        asyncReadCompletion subscriptions dropSubscriptions unit
        case context of
          Context (Scope _ _ edges _ _ _ _ _) identity _ -> writeIntTable edges identity 0
        stop <- stopped context
        case stop of
          Just external -> complete (stopAs external)
          Nothing -> complete outcome

waitPending ::
  forall a.
  Context ->
  Int ->
  Completion (Outcome a) ->
  (Outcome a -> IO ()) ->
  IO ()
waitPending context target cell complete =
  case context of
    Context (Scope queue _ edges failure scopeStop _ _ _) identity fiberStop ->
      do
        cyclic <- reaches edges target identity
        if cyclic
          then complete (Failed (runtimeError 9 "self-await or dynamic wait cycle"))
          else
            asyncNewCompletion
              queue
              ( \subscriptions ->
                  do
                    won <- newIntArray 1 0
                    let resume = resumeWait context won subscriptions complete
                    valueSubscription <- asyncSubscribeCompletion cell resume
                    failureSubscription <-
                      asyncSubscribeCompletion failure (\error -> resume (Failed error))
                    scopeSubscription <-
                      asyncSubscribeCompletion scopeStop (\reason -> resume (Cancelled reason))
                    fiberSubscription <-
                      asyncSubscribeCompletion fiberStop (\reason -> resume (Cancelled reason))
                    let registered =
                          [valueSubscription, failureSubscription, scopeSubscription, fiberSubscription]
                    asyncResolveCompletion subscriptions registered
                    status <- subscriptionsOK registered
                    if (status == 0)
                      then writeIntTable edges identity (target + 1)
                      else do
                        writeIntArray won 0 1
                        dropSubscriptions registered
                        complete
                          (Failed (runtimeError status "cannot reserve await callbacks"))
              )
              (complete (Failed limitError))

awaitOutcome :: forall a. Fiber a -> Task (Outcome a)
awaitOutcome (Fiber owner target cell _) =
  Task
    ( \context complete ->
        case context of
          Context scope _ _ ->
            do
              same <- sameScope scope owner
              if L.not same
                then complete (Failed (runtimeError 5 "fiber belongs to another scope"))
                else do
                  let observe =
                        \outcome ->
                          do
                            stop <- stopped context
                            case stop of
                              Nothing -> complete (Succeeded outcome)
                              Just external -> complete (stopAs external)
                  asyncReadCompletion cell observe (waitPending context target cell observe)
    )

await :: forall a. Fiber a -> Task a
await fiber =
  taskBind
    (awaitOutcome fiber)
    ( \outcome ->
        case outcome of
          Succeeded value -> taskPure value
          Failed error -> taskFail error
          Cancelled reason -> Task (\_ complete -> complete (Cancelled reason))
    )

yield :: Task ()
yield =
  Task
    ( \context complete ->
        case context of
          Context (Scope queue _ _ _ _ _ _ _) _ _ ->
            do
              queued <- asyncEnqueue queue (start (taskPure ()) context complete)
              status <- asyncSubscriptionStatus queued
              if (status == 0)
                then unit
                else complete (Failed (runtimeError status "cannot enqueue yield"))
    )

-- Timers are monotonic native reservations. Cancellation/failure removes the
-- sleeping timer immediately; it never waits for the original duration.
sleep :: Int -> Task ()
sleep milliseconds =
  if ((milliseconds < 0) || (milliseconds > 4294967295))
    then taskFail (runtimeError 1 "invalid sleep duration")
    else
      Task
        ( \context complete ->
            case context of
              Context (Scope queue _ _ failure scopeStop _ _ _) _ fiberStop ->
                asyncNewCompletion
                  queue
                  ( \subscriptions ->
                      do
                        won <- newIntArray 1 0
                        let resume = resumeWait context won subscriptions complete
                        timer <- asyncDelay queue milliseconds (resume (Succeeded ()))
                        failed <-
                          asyncSubscribeCompletion failure (\error -> resume (Failed error))
                        scopeCancelled <-
                          asyncSubscribeCompletion
                            scopeStop
                            (\reason -> resume (Cancelled reason))
                        fiberCancelled <-
                          asyncSubscribeCompletion
                            fiberStop
                            (\reason -> resume (Cancelled reason))
                        let registered =
                              [timer, failed, scopeCancelled, fiberCancelled]
                        asyncResolveCompletion subscriptions registered
                        status <- subscriptionsOK registered
                        if (status == 0)
                          then unit
                          else do
                            writeIntArray won 0 1
                            dropSubscriptions registered
                            complete
                              (Failed (runtimeError status "cannot reserve sleep callbacks"))
                  )
                  (complete (Failed limitError))
        )

cancel :: forall a. Fiber a -> CancelReason -> Task ()
cancel (Fiber owner _ result stoppedFiber) reason =
  Task
    ( \context complete ->
        case context of
          Context scope _ _ ->
            do
              same <- sameScope scope owner
              if L.not same
                then complete (Failed (runtimeError 5 "fiber belongs to another scope"))
                else
                  asyncReadCompletion
                    result
                    (\_ -> complete (Succeeded ()))
                    ( do
                        case scope of
                          Scope _ _ _ _ _ _ _ (Limits _ _ _ shared _ _ _) -> signalStop shared stoppedFiber reason
                        complete (Succeeded ())
                    )
    )

cancelScope :: CancelReason -> Task ()
cancelScope reason =
  Task
    ( \context complete ->
        case context of
          Context (Scope _ _ _ _ stoppedScope _ _ (Limits _ _ _ shared _ _ _)) _ _ ->
            do
              signalStop shared stoppedScope reason
              complete (Cancelled reason)
    )

spawnWindow :: forall a. Int -> [Task a] -> Task ([Fiber a], [Task a])
spawnWindow count tasks =
  if (count <= 0)
    then taskPure ([], tasks)
    else case tasks of
      [] -> taskPure ([], [])
      task : rest ->
        taskBind
          (spawn task)
          ( \fiber ->
              taskBind
                (spawnWindow (count - 1) rest)
                ( \remaining ->
                    case remaining of
                      (fibers, pending) -> taskPure (fiber : fibers, pending)
                )
          )

awaitWindow :: forall a. [Fiber a] -> Task [a]
awaitWindow fibers =
  case fibers of
    [] -> taskPure []
    fiber : rest ->
      taskBind (await fiber) (\value -> taskMap (\values -> value : values) (awaitWindow rest))

-- Bounded, input-ordered windows deliberately avoid allocating an unbounded
-- list of fibers or callbacks. A slow first window can leave unused capacity.
all :: forall a. Int -> [Task a] -> Task [a]
all width tasks =
  if (width <= 0)
    then taskFail (runtimeError 1 "concurrency width must be positive")
    else case tasks of
      [] -> taskPure []
      _ ->
        taskBind
          (spawnWindow width tasks)
          ( \window ->
              case window of
                (fibers, pending) ->
                  taskBind
                    (awaitWindow fibers)
                    (\values -> taskMap (L.append values) (all width pending))
          )

collect :: forall a. Int -> [Task a] -> Task [Outcome a]
collect width tasks = all width (L.map capture tasks)

mapConcurrentlyN :: forall a b. Int -> (a -> Task b) -> [a] -> Task [b]
mapConcurrentlyN width function values = all width (L.map function values)

-- On a scheduler/protocol failure there may be no callback slot left. The
-- error path joins this specific process synchronously before releasing its
-- fiber; a nested scope cannot report completion with an abandoned child.
failProcess ::
  P.ProcessScope ->
  P.ProcessHandle ->
  AsyncError ->
  (Outcome P.ProcessOutcome -> IO ()) ->
  IO ()
failProcess processes handle primary complete =
  do
    cleanup <- P.cancel processes handle 0
    complete
      ( Failed
          ( case cleanup of
              Right _ -> primary
              Left error -> P.CleanupFailed primary error
          )
      )

-- A stopped task still owns cleanup diagnostics. Nested task scopes share
-- their process supervisor, so do not postpone these errors to outer teardown.
processStopped :: Outcome () -> P.ProcessOutcome -> Outcome P.ProcessOutcome
processStopped stoppedOutcome processOutcome =
  if (P.cleanupError processOutcome == 0)
    then stopAs stoppedOutcome
    else
      attachCleanup stoppedOutcome (processDiagnostic processOutcome)

processDiagnostic :: P.ProcessOutcome -> AsyncError
processDiagnostic outcome = AsyncError (P.cleanupError outcome) "process cleanup failed"

clockMilliseconds :: IO (Either AsyncError Int)
clockMilliseconds =
  do
    result <- PI.request ["clock"]
    ioReturn
      ( case result of
          Right [value] -> Right (readInt value)
          Left (code, message) -> Left (AsyncError code message)
          _ -> Left (runtimeError 12 "invalid monotonic clock response")
      )

remainingSpec :: P.ProcessSpec -> Maybe Int -> Int -> P.ProcessSpec
remainingSpec specification deadline now =
  case specification of
    P.ProcessSpec executable arguments cwd input output errors environment running total ->
      P.ProcessSpec
        executable
        arguments
        cwd
        input
        output
        errors
        environment
        running
        ( case deadline of
            Nothing -> total
            Just at -> (at - now)
        )

sooner :: Maybe Int -> Maybe Int -> Maybe Int
sooner left right =
  case left of
    Nothing -> right
    Just a -> case right of
      Nothing -> left
      Just b -> if (a < b) then left else right

pushPending :: Queue -> Pending -> Queue
pushPending (Queue count first front rear) item =
  case item of
    Pending _ _ deadline ->
      let size = count + 1
          next = sooner first deadline
       in seq size (seq next (Queue size next front (item : rear)))

frontDeadline :: [(Pending, Maybe Int)] -> Maybe Int
frontDeadline front =
  case front of
    [] -> Nothing
    (_, first) : _ -> first

prependPending :: [(Pending, Maybe Int)] -> Pending -> [(Pending, Maybe Int)]
prependPending front item =
  case item of
    Pending _ _ deadline ->
      let first = sooner deadline (frontDeadline front)
       in seq first ((item, first) : front)

popPending :: Queue -> Maybe (Pending, Queue)
popPending (Queue count earliestRear front rear) =
  case front of
    [] -> case rear of
      [] -> Nothing
      _ -> popPending (Queue count Nothing (L.foldlStrict prependPending [] rear) [])
    (item, _) : rest ->
      let size = count - 1
       in seq size (Just (item, Queue size earliestRear rest rear))

-- Read the clock again at actual admission. A total budget includes both
-- queues; the running budget starts only when the supervisor launches.
prepareProcess :: Context -> Maybe Int -> IO (Either (Outcome P.ProcessOutcome) Int)
prepareProcess context deadline = do
  stop <- stopped context
  case stop of
    Just external -> ioReturn (Left (stopAs external))
    Nothing -> case deadline of
      Nothing -> ioReturn (Right 0)
      Just at -> do
        clock <- clockMilliseconds
        ioReturn
          ( case clock of
              Left error -> Left (Failed error)
              Right now -> if (now >= at) then Left (Succeeded (P.TimedOut 0)) else Right now
          )

-- The owning fiber is still live, so its group's drained cell cannot fire.
-- Reserve one callback before submitting, even when the process exits inline.
admitProcess :: Context -> P.ProcessSpec -> Maybe Int -> (Outcome P.ProcessOutcome -> IO ()) -> IO ()
admitProcess context specification deadline complete =
  case context of
    Context (Scope _ _ _ _ _ drained processes (Limits _ jobs limit _ _ _ state)) _ _ -> do
      ready <- prepareProcess context deadline
      case ready of
        Left outcome -> complete outcome
        Right now -> do
          book <- stToIO (readSTArray state 0)
          case book of
            Book count active waiting -> case waiting of
              Queue pending _ _ _ ->
                if ((count >= jobs) && (pending >= limit))
                  then complete (Failed (AsyncError 6 "pending process queue is full"))
                  else do
                    reserved <- asyncSubscribeCompletion drained (\_ -> unit)
                    status <- asyncSubscriptionStatus reserved
                    if (status /= 0)
                      then complete (Failed (runtimeError status "cannot reserve process admission"))
                      else do
                        let client = Client context reserved complete
                        if (count >= jobs)
                          then do
                            let more = pushPending waiting (Pending client specification deadline)
                            seq more (stToIO (writeSTArray state 0 (Book count active more)))
                          else do
                            submitted <- P.submit processes (remainingSpec specification deadline now)
                            case submitted of
                              Left error -> do
                                asyncCancelSubscription reserved
                                complete (Failed error)
                              Right handle -> stToIO (writeSTArray state 0 (addActive book handle client))

addActive :: Book -> P.ProcessHandle -> Client -> Book
addActive (Book count active waiting) handle client =
  let size = count + 1
   in seq size (Book size (Active handle client False : active) waiting)

-- A terminal event can race a stop already in the ready queue. Recheck at
-- dispatch, including ancestors, and retain any cleanup error from the event.
deliver :: Client -> Outcome P.ProcessOutcome -> IO ()
deliver (Client context _ complete) outcome = do
  stop <- stopped context
  case stop of
    Nothing -> complete outcome
    Just external -> case outcome of
      Succeeded result -> complete (processStopped external result)
      Failed error -> complete (preserveCleanup external error)
      Cancelled _ -> complete (stopAs external)

-- No user code runs between returning the reservation and acquiring the
-- ready slot. A broken queue is fatal; join the affected child synchronously.
wake :: Scope -> Client -> Maybe P.ProcessHandle -> Outcome P.ProcessOutcome -> IO ()
wake (Scope queue _ _ failure _ _ processes (Limits _ _ _ shared _ _ _)) client handle outcome =
  case client of
    Client _ reserved complete -> do
      released <- asyncCancelSubscription reserved
      status <-
        if (released == 0)
          then ioBind (asyncEnqueue queue (deliver client outcome)) asyncSubscriptionStatus
          else ioReturn released
      if (status == 0)
        then unit
        else do
          let error = runtimeError status "cannot resume process"
          signalStop shared failure error
          case handle of
            Nothing -> complete (Failed error)
            Just child -> failProcess processes child error complete

-- Fill the free slot before returning to user code. Stopped, late and
-- rejected requests never occupy it and cannot block a later FIFO entry.
fillPermit :: Scope -> Book -> IO Book
fillPermit scope book =
  case scope of
    Scope _ _ _ _ _ _ processes _ -> case book of
      Book count active waiting -> case popPending waiting of
        Nothing -> ioReturn book
        Just (Pending client specification deadline, rest) -> case client of
          Client context _ _ -> do
            let next = Book count active rest
            ready <- prepareProcess context deadline
            case ready of
              Left outcome -> do
                wake scope client Nothing outcome
                fillPermit scope next
              Right now -> do
                result <- P.submit processes (remainingSpec specification deadline now)
                case result of
                  Left error -> do
                    wake scope client Nothing (Failed error)
                    fillPermit scope next
                  Right handle -> ioReturn (addActive next handle client)

-- Unlink before returning a permit. Search only live handles, never the
-- supervisor's retained history. Reversing the prefix is harmless here.
takeActive :: P.ProcessHandle -> [Active] -> [Active] -> Maybe (Client, [Active])
takeActive wanted seen active =
  case active of
    [] -> Nothing
    item : rest -> case item of
      Active handle client _ ->
        if P.sameHandle wanted handle
          then
            let kept = L.foldlStrict (\xs x -> x : xs) rest seen
             in seq kept (Just (client, kept))
          else takeActive wanted (item : seen) rest

-- Protocol failure invalidates the event stream. Stop the run, detach all
-- reservations and join each outstanding handle, retaining cleanup errors.
abortProcesses :: Scope -> Book -> AsyncError -> IO Book
abortProcesses scope (Book _ active waiting) error =
  case scope of
    Scope _ _ _ failure _ _ processes (Limits _ _ _ shared _ _ _) -> do
      signalStop shared failure error
      L.mapM_
        ( \(Active handle (Client _ reserved complete) _) -> do
            asyncCancelSubscription reserved
            failProcess processes handle error complete
        )
        active
      failPending waiting error
      ioReturn emptyBook

failPending :: Queue -> AsyncError -> IO ()
failPending waiting error =
  case popPending waiting of
    Nothing -> unit
    Just (Pending (Client _ reserved complete) _ _, rest) -> do
      asyncCancelSubscription reserved
      complete (Failed error)
      failPending rest error

-- requestCancel does not return a permit. Leave the entry in place until
-- its unique terminal event, even when another stop arrives in the meantime.
cancelActive :: P.ProcessScope -> [Active] -> [Active] -> IO (Either AsyncError [Active])
cancelActive processes seen active =
  case active of
    [] -> ioReturn (Right seen)
    item : rest -> case item of
      Active handle client requested -> case client of
        Client context _ _ -> do
          stop <- if requested then ioReturn Nothing else stopped context
          case stop of
            Nothing -> cancelActive processes (item : seen) rest
            Just _ -> do
              result <- P.requestCancel processes handle 0
              case result of
                Left error -> ioReturn (Left error)
                Right _ -> cancelActive processes (Active handle client True : seen) rest

-- Scan the FIFO only on stop or expiry, not on every callback. In particular
-- a short deadline at the tail must wake even if the head has no deadline.
sweepPending :: Scope -> Queue -> Queue -> IO Queue
sweepPending scope kept waiting =
  case popPending waiting of
    Nothing -> ioReturn kept
    Just (item, rest) -> case item of
      Pending client _ deadline -> case client of
        Client context _ _ -> do
          ready <- prepareProcess context deadline
          case ready of
            Left outcome -> do
              wake scope client Nothing outcome
              sweepPending scope kept rest
            Right _ ->
              let next = pushPending kept item
               in seq next (sweepPending scope next rest)

expired :: Maybe Int -> Bool
expired delay = case delay of
  Just 0 -> True
  _ -> False

timeLeft :: Maybe Int -> IO (Either AsyncError (Maybe Int))
timeLeft deadline =
  case deadline of
    Nothing -> ioReturn (Right Nothing)
    Just at -> do
      clock <- clockMilliseconds
      ioReturn
        ( case clock of
            Left error -> Left error
            Right now -> Right (Just (L.max 0 (at - now)))
        )

waitBudget :: Bool -> AsyncScope -> Maybe Int -> IO (Either AsyncError P.Wait)
waitBudget block queue pending =
  if L.not block
    then ioReturn (Right (P.ForMilliseconds 0))
    else do
      delay <- asyncNextDelay queue
      ioReturn
        ( if (delay < (0 - 1))
            then Left (runtimeError (0 - delay) "cannot inspect task deadlines")
            else
              Right
                ( case sooner pending (if (delay < 0) then Nothing else Just delay) of
                    Nothing -> P.Forever
                    Just ms -> P.ForMilliseconds ms
                )
        )

-- Only drain consumes this private scope's events. At most the first wait
-- may block; every following probe in the bounded batch has a zero budget.
events :: Scope -> Book -> Int -> P.Wait -> IO Book
events scope book left wait =
  case scope of
    Scope _ _ _ _ _ _ processes _ -> case book of
      Book count active waiting ->
        if ((left == 0) || (count == 0))
          then ioReturn book
          else do
            result <- P.waitNext processes wait
            case result of
              Left error -> case P.errorCode error of
                8 -> ioReturn book
                10 -> ioReturn book
                9 -> abortProcesses scope book (runtimeError 12 "empty process scope with active handles")
                _ -> abortProcesses scope book error
              Right (P.ProcessEvent handle outcome) ->
                case takeActive handle [] active of
                  Nothing -> abortProcesses scope book (runtimeError 12 "unknown or duplicate process event")
                  Just (client, rest) -> do
                    wake scope client (Just handle) (Succeeded outcome)
                    next <- fillPermit scope (Book (count - 1) rest waiting)
                    events scope next (left - 1) (P.ForMilliseconds 0)

service :: Scope -> Book -> Bool -> IO Book
service scope book block =
  case scope of
    Scope queue _ _ _ _ _ processes (Limits _ _ _ shared _ _ _) -> case book of
      Book count active waiting -> case waiting of
        Queue _ earliestRear front _ -> do
          dirty <- readIntArray shared 1
          remaining <- timeLeft (sooner earliestRear (frontDeadline front))
          case remaining of
            Left error -> abortProcesses scope book error
            Right pending ->
              if ((dirty == 1) || expired pending)
                then do
                  writeIntArray shared 1 0
                  stoppedActive <- if (dirty == 1) then cancelActive processes [] active else ioReturn (Right active)
                  case stoppedActive of
                    Left error -> abortProcesses scope book error
                    Right running -> do
                      kept <- sweepPending scope emptyQueue waiting
                      service scope (Book count running kept) block
                else do
                  budget <- waitBudget block queue pending
                  case budget of
                    Left error -> abortProcesses scope book error
                    Right wait -> events scope book 32 wait

runProcess :: P.ProcessSpec -> Task P.ProcessOutcome
-- Reserve before admission, and account ready-queue time in total.
runProcess specification =
  Task
    ( \context complete ->
        case context of
          Context (Scope queue _ _ _ _ _ _ _) _ _ ->
            case specification of
              P.ProcessSpec _ _ _ _ _ _ _ running total ->
                if ( (running < 0)
                       || ((running > 4294967295) || ((total < 0) || (total > 4294967295)))
                   )
                  then complete (Failed (AsyncError 1 "invalid process timeout"))
                  else do
                    clock <- if (total == 0) then ioReturn (Right 0) else clockMilliseconds
                    case clock of
                      Left error -> complete (Failed error)
                      Right now ->
                        do
                          let deadline = if (total == 0) then Nothing else Just (now + total)
                          reserved <-
                            asyncEnqueue
                              queue
                              (admitProcess context specification deadline complete)
                          status <- asyncSubscriptionStatus reserved
                          if (status == 0)
                            then unit
                            else
                              complete
                                ( Failed
                                    (runtimeError status "cannot reserve process continuation")
                                )
    )

checkedProcess :: P.ProcessSpec -> Task P.ProcessOutcome
checkedProcess specification = taskBind (runProcess specification) checkedOutcome

-- A terminal event may be dispatched before another arm's drain requests a
-- stop. Keep its cleanup structured on this path just as in processStopped.
checkedOutcome :: P.ProcessOutcome -> Task P.ProcessOutcome
checkedOutcome outcome =
  let cleanup = P.cleanupError outcome
      reject = \code message ->
        let primary = AsyncError code (message ++ showInt cleanup)
         in taskFail (if cleanup == 0 then primary else CleanupFailed primary (processDiagnostic outcome))
   in case outcome of
        P.Exited code _ ->
          if ((code == 0) && (cleanup == 0))
            then taskPure outcome
            else reject 120 ("process failed: exit " ++ (showInt code ++ ", cleanup "))
        P.LaunchFailed code _ -> reject 121 ("process launch failed: " ++ (showInt code ++ ", cleanup "))
        P.Cancelled reason _ -> reject 122 ("process cancelled: " ++ (showInt reason ++ ", cleanup "))
        P.TimedOut _ -> reject 123 "process timed out; cleanup "

-- Run drains every started fiber, even after the root returns. Failure and
-- cancellation wake suspended waits through reserved callbacks. The process
-- scope then joins or cancels-and-joins before the result leaves this function.
drain :: Scope -> IO ()
drain scope = dispatch scope 32

-- Bound the run of ordinary callbacks even if a fiber yields forever.
-- With no processes, only the original completion wait knows about timers.
dispatch :: Scope -> Int -> IO ()
dispatch scope left =
  case scope of
    Scope queue metadata _ failure _ _ _ (Limits _ _ _ shared _ _ _) -> do
      live <- readIntArray metadata 1
      if (live == 0)
        then unit
        else do
          status <- asyncStep queue
          case status of
            0 -> if (left > 1) then dispatch scope (left - 1) else serviceTurn scope False
            1 -> serviceTurn scope True
            _ -> signalStop shared failure (runtimeError status "scheduler step failed")

serviceTurn :: Scope -> Bool -> IO ()
serviceTurn scope idle =
  case scope of
    Scope queue _ _ failure _ _ _ (Limits _ _ _ shared _ _ state) -> do
      book <- stToIO (readSTArray state 0)
      case book of
        Book count _ _ ->
          if (count > 0)
            then do
              next <- service scope book idle
              stToIO (writeSTArray state 0 next)
              drain scope
            else
              if idle
                then do
                  waited <- asyncWait queue (0 - 1)
                  if (waited == 0)
                    then drain scope
                    else do
                      signalStop shared failure (runtimeError 9 "scope has unfinished fibers but no runnable work")
                      afterFailure <- asyncStep queue
                      if (afterFailure == 0) then drain scope else unit
                else drain scope

hasCleanup :: AsyncError -> AsyncError -> Bool
hasCleanup error wanted =
  case error of
    CleanupFailed primary cleanup ->
      ( ( (P.errorCode cleanup == P.errorCode wanted)
            && eqString (P.errorMessage cleanup) (P.errorMessage wanted)
        )
          || hasCleanup primary wanted
      )
    _ -> False

-- Only the group that accepted the original failure owns the provenance
-- bit. A parent stop takes its own path and keeps the primary cause.
groupResult :: forall a b. IntArray -> Outcome a -> (Result a -> IO b) -> IO b
groupResult metadata outcome complete =
  case outcome of
    Failed error -> do
      only <- readIntArray metadata 4
      if only == 1 then complete (CleanupOnly error) else complete (Finished outcome)
    _ -> complete (Finished outcome)

withCleanup :: forall a b. Completion AsyncError -> Result a -> (Result a -> IO b) -> IO b
withCleanup cleanup result complete =
  asyncReadCompletion
    cleanup
    ( \error -> case result of
        Finished (Failed primary) ->
          if hasCleanup primary error
            then complete result
            else complete (Finished (Failed (CleanupFailed primary error)))
        Finished (Cancelled reason) ->
          complete (Finished (attachCleanup (Cancelled reason) error))
        _ -> complete (CleanupOnly error)
    )
    (complete result)

closeNested ::
  forall a.
  Context ->
  Scope ->
  Completion (Fiber a) ->
  Completion [AsyncSubscription] ->
  (Result a -> IO ()) ->
  IO ()
closeNested parent scope rootFiber subscriptions joined =
  case scope of
    Scope _ metadata _ failure scopeStop _ _ _ ->
      do
        let complete = \outcome -> joined (Finished outcome)
        asyncReadCompletion subscriptions dropSubscriptions unit
        writeIntArray metadata 2 1
        external <- stopped parent
        case external of
          Just outcome -> complete (stopAs outcome)
          Nothing ->
            asyncReadCompletion
              failure
              (\error -> groupResult metadata (Failed error) joined)
              ( asyncReadCompletion
                  scopeStop
                  (\reason -> complete (Cancelled reason))
                  ( asyncReadCompletion
                      rootFiber
                      ( \fiber ->
                          case fiber of
                            Fiber _ _ result _ ->
                              asyncReadCompletion
                                result
                                complete
                                (complete (Failed (runtimeError 9 "nested root never completed")))
                      )
                      (complete (Failed (runtimeError 9 "nested root was not started")))
                  )
              )

-- A nested group has its own failure, cancellation, live count and wait graph.
-- It shares the coordinator queue, retained-cell budget and process budget.
-- Its caller stays suspended until all group fibers have finished. A failure
-- can therefore be captured around withScope before escaping to the parent.
withScope :: forall a. Task a -> Task a
withScope task = scoped Nothing task

-- A total monotonic deadline covers the body and all its child joins. Expiry
-- fails the group and waits for cancellation/cleanup before returning.
withTimeout :: forall a. Int -> Task a -> Task a
withTimeout milliseconds task =
  if ((milliseconds < 0) || (milliseconds > 4294967295))
    then taskFail (runtimeError 1 "invalid task deadline")
    else scoped (Just milliseconds) task

-- Admission is synchronous. Success promises one queued drain notification,
-- even if cancellation precedes the first turn of the new root. Failure
-- withdraws every reservation, including a drain queued by a failed launch.
openNested ::
  forall a.
  Context ->
  Maybe Int ->
  Completion AsyncError ->
  Task a ->
  (Result a -> IO ()) ->
  IO (Either AsyncError Scope)
openNested parent timeout cleanup task joined =
  case parent of
    Context (Scope queue _ _ _ _ _ processes (Limits maximum jobs pending shared _ _ state)) _ _ ->
      let rejected = ioReturn (Left limitError)
       in asyncNewCompletion
            queue
            ( \failure ->
                asyncNewCompletion
                  queue
                  ( \scopeStop ->
                      asyncNewCompletion
                        queue
                        ( \drained ->
                            asyncNewCompletion
                              queue
                              ( \root ->
                                  asyncNewCompletion
                                    queue
                                    ( \subscriptions -> do
                                        metadata <- newIntArray 5 0
                                        edges <- newIntTable
                                        let limits = Limits maximum jobs pending shared cleanup (Just parent) state
                                        let scope = Scope queue metadata edges failure scopeStop drained processes limits
                                        let finished = closeNested parent scope root subscriptions joined
                                        registered <- watchNested parent scope timeout finished
                                        let reject = \error -> do
                                              dropSubscriptions registered
                                              writeIntArray metadata 2 1
                                              ioReturn (Left error)
                                        asyncResolveCompletion subscriptions registered
                                        status <- subscriptionsOK registered
                                        if status /= 0
                                          then reject (runtimeError status "cannot reserve nested scope callbacks")
                                          else
                                            launch
                                              scope
                                              task
                                              ( \result -> case result of
                                                  Left error -> reject error
                                                  Right fiber -> do
                                                    asyncResolveCompletion root fiber
                                                    ioReturn (Right scope)
                                              )
                                    )
                                    rejected
                              )
                              rejected
                        )
                        rejected
                  )
                  rejected
            )
            rejected

watchNested :: Context -> Scope -> Maybe Int -> IO () -> IO [AsyncSubscription]
watchNested
  (Context (Scope _ _ _ outerFailure outerStop _ _ _) _ parentStop)
  (Scope queue _ _ failure scopeStop drained _ (Limits _ _ _ shared _ _ _))
  timeout
  finished = do
    let stop = \reason -> ioBind (asyncResolveCompletion scopeStop reason) (\_ -> unit)
    failed <- asyncSubscribeCompletion outerFailure (\error -> ioBind (asyncResolveCompletion failure error) (\_ -> unit))
    stoppedScope <- asyncSubscribeCompletion outerStop stop
    stoppedParent <- asyncSubscribeCompletion parentStop stop
    closed <- asyncSubscribeCompletion drained (\_ -> finished)
    timers <- case timeout of
      Nothing -> ioReturn []
      Just milliseconds -> do
        timer <- asyncDelay queue milliseconds (signalStop shared failure (AsyncError 124 "task deadline expired"))
        ioReturn [timer]
    ioReturn (failed : stoppedScope : stoppedParent : closed : timers)

scoped :: forall a. Maybe Int -> Task a -> Task a
scoped timeout task =
  Composed
    ( \parent complete -> case parent of
        Context (Scope queue _ _ _ _ _ _ _) _ _ ->
          asyncNewCompletion
            queue
            ( \cleanup -> do
                result <- openNested parent timeout cleanup task (\outcome -> withCleanup cleanup outcome complete)
                case result of
                  Left error -> complete (Finished (Failed error))
                  Right _ -> unit
            )
            (complete (Finished (Failed limitError)))
    )

-- Each arm owns a real nested group. Only its joined outcome may decide the
-- choice. No fiber waits on a list of fibers or gains another wait edge.
-- Share the first cleanup diagnostic, even if its arm is the last to drain.
data Choice a
  = Choice
      Context
      (Completion (Result a))
      (Completion AsyncError)
      (STArray IOWorld (Int, [(Int, Completion CancelReason)]))
      (Result a -> IO ())

stopOthers :: IntArray -> Int -> [(Int, Completion CancelReason)] -> IO ()
stopOthers shared winner arms =
  case arms of
    [] -> unit
    (index, stop) : rest -> do
      if index == winner
        then unit
        else signalStop shared stop (CancelReason 0 "choice settled")
      stopOthers shared winner rest

joinedArm :: forall a. Choice a -> Int -> Result a -> IO ()
joinedArm (Choice parent winner cleanup state complete) index outcome = do
  first <- asyncResolveCompletion winner outcome
  current <- stToIO (readSTArray state 0)
  case current of
    (count, arms) -> do
      let left = count - 1
      seq left (stToIO (writeSTArray state 0 (left, [])))
      if first == 0
        then case parent of
          Context (Scope _ _ _ _ _ _ _ (Limits _ _ _ shared _ _ _)) _ _ ->
            stopOthers shared index arms
        else unit
      if left == 0
        then do
          external <- stopped parent
          let deliver = \result -> withCleanup cleanup result complete
          case external of
            Just stop -> deliver (Finished (stopAs stop))
            Nothing -> asyncReadCompletion winner deliver (complete (Finished (Failed (runtimeError 9 "choice has no result"))))
        else unit

-- Never walk the whole input up front. Each step consumes a bounded root
-- and callback budget before touching the tail. No scheduler step can run
-- during admission. Count a rejection as one already joined failed arm so
-- rollback uses the same reserved callbacks and needs no additional slot.
admitArms ::
  forall a.
  Choice a ->
  Int ->
  [(Int, Completion CancelReason)] ->
  [Task a] ->
  IO ()
admitArms choice index arms tasks =
  case choice of
    Choice parent _ cleanup state _ ->
      case tasks of
        [] -> stToIO (writeSTArray state 0 (index, arms))
        task : rest -> do
          result <- openNested parent Nothing cleanup task (joinedArm choice index)
          let next = index + 1
          case result of
            Left error -> do
              seq next (stToIO (writeSTArray state 0 (next, arms)))
              joinedArm choice index (Finished (Failed error))
            Right (Scope _ _ _ _ stop _ _ _) ->
              let more = (index, stop) : arms
               in seq next (seq more (admitArms choice next more rest))

choose :: forall a. Task a -> [Task a] -> Task a
choose first rest =
  Composed
    ( \parent complete ->
        case parent of
          Context (Scope queue _ _ _ _ _ _ _) _ _ ->
            let rejected = complete (Finished (Failed limitError))
             in asyncNewCompletion
                  queue
                  ( \winner ->
                      asyncNewCompletion
                        queue
                        ( \cleanup -> do
                            state <- stToIO (newSTArray 1 (0, []))
                            admitArms (Choice parent winner cleanup state complete) 0 [] (first : rest)
                        )
                        rejected
                  )
                  rejected
    )

race :: forall a b. Task a -> Task b -> Task (Either a b)
race first second = choose (taskMap Left first) [taskMap Right second]

indexedArms :: forall a. Int -> [Task a] -> [Task (Int, a)]
indexedArms index tasks =
  case tasks of
    [] -> []
    task : rest ->
      let next = index + 1
       in seq next (taskMap (\value -> (index, value)) task : indexedArms next rest)

select :: forall a. Task a -> [Task a] -> Task (Int, a)
select first rest = choose (taskMap (\value -> (0, value)) first) (indexedArms 1 rest)

runScope :: forall a. Options -> P.ProcessScope -> Task a -> IO (Outcome a)
runScope (Options cells callbacks maximum (P.ScopeOptions jobs pending _)) processes task =
  do
    queue <- asyncScopeNew cells callbacks
    shared <- newIntArray 2 0
    state <- stToIO (newSTArray 1 emptyBook)
    result <-
      asyncNewCompletion
        queue
        ( \cleanup ->
            asyncNewCompletion
              queue
              ( \failure ->
                  asyncNewCompletion
                    queue
                    ( \scopeStop ->
                        asyncNewCompletion
                          queue
                          ( \drained ->
                              do
                                metadata <- newIntArray 5 0
                                edges <- newIntTable
                                let scope =
                                      Scope
                                        queue
                                        metadata
                                        edges
                                        failure
                                        scopeStop
                                        drained
                                        processes
                                        (Limits maximum jobs pending shared cleanup Nothing state)
                                asyncNewCompletion
                                  queue
                                  ( \rootResult ->
                                      do
                                        launch
                                          scope
                                          task
                                          ( \launched ->
                                              case launched of
                                                Left error ->
                                                  ioBind
                                                    (asyncResolveCompletion rootResult (Failed error))
                                                    (\_ -> unit)
                                                Right (Fiber _ _ root _) ->
                                                  do
                                                    drain scope
                                                    asyncReadCompletion
                                                      failure
                                                      ( \error ->
                                                          ioBind
                                                            ( asyncResolveCompletion
                                                                rootResult
                                                                (Failed error)
                                                            )
                                                            (\_ -> unit)
                                                      )
                                                      ( asyncReadCompletion
                                                          scopeStop
                                                          ( \reason ->
                                                              ioBind
                                                                ( asyncResolveCompletion
                                                                    rootResult
                                                                    (Cancelled reason)
                                                                )
                                                                (\_ -> unit)
                                                          )
                                                          ( asyncReadCompletion
                                                              root
                                                              ( \outcome ->
                                                                  ioBind
                                                                    ( asyncResolveCompletion
                                                                        rootResult
                                                                        outcome
                                                                    )
                                                                    (\_ -> unit)
                                                              )
                                                              ( ioBind
                                                                  ( asyncResolveCompletion
                                                                      rootResult
                                                                      ( Failed
                                                                          ( runtimeError
                                                                              9
                                                                              "root never completed"
                                                                          )
                                                                      )
                                                                  )
                                                                  (\_ -> unit)
                                                              )
                                                          )
                                                      )
                                          )
                                        writeIntArray metadata 2 1
                                        asyncReadCompletion
                                          rootResult
                                          (\outcome -> groupResult metadata outcome (\result -> withCleanup cleanup result (\final -> ioReturn (asOutcome final))))
                                          (ioReturn (Failed (runtimeError 9 "root result missing")))
                                  )
                                  (ioReturn (Failed limitError))
                          )
                          (ioReturn (Failed limitError))
                    )
                    (ioReturn (Failed limitError))
              )
              (ioReturn (Failed limitError))
        )
        (ioReturn (Failed limitError))
    asyncScopeClose queue
    ioReturn result

run :: forall a. Options -> Task a -> IO (Outcome a)
run options task =
  case options of
    Options cells callbacks maximum processOptions ->
      if ((cells < 7) || ((callbacks < 4) || (maximum < 1)))
        then ioReturn (Failed (runtimeError 1 "invalid task scope limits"))
        else do
          scoped <-
            P.withProcessScope
              processOptions
              ( \processes ->
                  do
                    outcome <- runScope options processes task
                    case outcome of
                      Succeeded value -> ioReturn (Right (Succeeded value))
                      Failed error -> ioReturn (Left error)
                      Cancelled reason ->
                        do
                          cleanup <- P.cancelScope processes 0
                          ioReturn
                            ( case cleanup of
                                Left error -> Left error
                                Right _ -> Right (Cancelled reason)
                            )
              )
          ioReturn
            ( case scoped of
                Left error -> Failed error
                Right outcome -> outcome
            )
