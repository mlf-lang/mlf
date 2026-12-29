-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Package.CguSchedule (simulate, runJobs) where

import qualified Async.Process as A
import qualified Bootstrap.IntMap as I
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive
import Package.CguPolicy

-- The plan index is independent of execution order and supervisor handles.
numbered :: forall a. [Chunk a] -> [(Int, Chunk a)]
numbered chunks =
  let go i acc rest = case rest of
        [] -> L.reverse acc
        x : xs -> let j = i + 1 in seq j (go j ((i, x) : acc) xs)
   in go 0 [] chunks

-- Strict bottom-up merge passes. Reverse only the consumed prefix onto
-- the remaining run. No splitting, nested appends or suspended passes.
stableSort :: forall a. (a -> a -> Int) -> [a] -> [a]
stableSort cmp values =
  let onto xs ys = L.foldlStrict (\rest x -> x : rest) ys xs
      merge acc left right = case (left, right) of
        ([], _) -> onto acc right
        (_, []) -> onto acc left
        (x : xs, y : ys) ->
          if cmp x y <= 0 then merge (x : acc) xs right else merge (y : acc) left ys
      pairs acc runs = case runs of
        a : b : rest -> let run = merge [] a b in seq run (pairs (run : acc) rest)
        _ -> onto acc runs
      sort runs = case runs of
        [] -> []
        [run] -> run
        _ -> let next = pairs [] runs in seq next (sort next)
      initial = L.foldlStrict (\acc x -> [x] : acc) [] values
   in sort (L.reverse initial)

diagnostic :: Int -> String -> String
diagnostic i reason = "CGU[" ++ showInt i ++ "]: " ++ reason

-- Pure executor for the same LPT waves. Force results at dispatch and
-- read back by plan index, so completion order cannot pick the error.
simulate :: forall a b. Budget -> (a -> Either String b) -> [Chunk a] -> Either String [b]
simulate budget work chunks =
  let readback i acc pending = case pending of
        [] -> Right (L.reverse acc)
        Left message : _ -> Left (diagnostic i message)
        Right value : rest -> let j = i + 1 in seq j (readback j (value : acc) rest)
      execute done (i, Chunk _ _ value) =
        let result = work value
         in seq result (I.insert i result done)
      run done pending = case pending of
        [] -> readback 0 [] (I.elems done)
        _ -> case batch budget pending of
          (selected, later) ->
            let next = L.foldlStrict execute done selected
             in seq next (run next later)
   in case admit budget chunks of
        Left err -> Left err
        Right n -> run I.empty (if n <= 1 then numbered chunks else stableSort compareJob (numbered chunks))

-- A bounded batch is submitted in LPT order, then joined in input order.
-- This allows cancellation of the whole remainder on the first failed join.
-- Earlier *unsubmitted* positions must still run before reporting that error.
data Joined b = Complete (IntMap b) | Failed Int String

submitBatch :: forall a. A.ProcessScope -> (a -> A.ProcessSpec) -> [(Int, Chunk a)] -> IO [(Int, a, Either A.AsyncError A.ProcessHandle)]
submitBatch scope command jobs =
  let submit acc pending = case pending of
        [] -> ioReturn (stableSort (\(i, _, _) (j, _, _) -> L.compareInt i j) acc)
        (i, Chunk _ _ arg) : more -> do
          handle <- A.submit scope (command arg)
          submit ((i, arg, handle) : acc) more
   in submit [] jobs

outcome :: forall a. A.ProcessScope -> Either A.AsyncError A.ProcessHandle -> IO (Either String a) -> IO (Either String a)
outcome scope submitted collect =
  case submitted of
    Left err -> ioReturn (Left (A.errorMessage err))
    Right handle -> do
      result <- A.awaitProcess scope handle
      case result of
        Left err -> ioReturn (Left (A.errorMessage err))
        Right (A.Exited 0 0) -> collect
        Right (A.Exited status cleanup) -> ioReturn (Left ("exit " ++ showInt status ++ ", cleanup " ++ showInt cleanup))
        Right (A.LaunchFailed code _) -> ioReturn (Left ("launch failed " ++ showInt code))
        Right (A.Cancelled _ _) -> ioReturn (Left "cancelled")
        Right (A.TimedOut _) -> ioReturn (Left "timed out")

tryIO :: forall a. IO (Either String a) -> IO (Either String a)
tryIO work = catchIOError work (\err -> ioReturn (Left (textFromChars (ioeGetErrorString err))))

joinBatch :: forall a b. A.ProcessScope -> (a -> IO (Either String b)) -> IntMap b -> [(Int, a, Either A.AsyncError A.ProcessHandle)] -> IO (Either A.AsyncError (Joined b))
joinBatch scope collect =
  let join done pending = case pending of
        [] -> ioReturn (Right (Complete done))
        (i, arg, handle) : rest -> do
          result <- tryIO (outcome scope handle (collect arg))
          case result of
            Right value ->
              let next = I.insert i value done
               in seq next (join next rest)
            Left reason -> do
              stopped <- A.cancelScope scope 1
              case stopped of
                Left err -> ioReturn (Left (A.CleanupFailed (A.AsyncError 12 (diagnostic i reason)) err))
                Right () -> ioReturn (Right (Failed i reason))
   in join

runJobs :: forall a b. Budget -> (a -> IO (Either String b)) -> (a -> A.ProcessSpec) -> (a -> IO (Either String b)) -> [Chunk a] -> IO (Either String [b])
runJobs budget inline command collect chunks =
  let serial i acc pending = case pending of
        [] -> ioReturn (Right (L.reverse acc))
        Chunk _ _ arg : rest -> do
          result <- tryIO (inline arg)
          case result of
            Left err -> ioReturn (Left (diagnostic i err))
            Right value -> let j = i + 1 in seq j (serial j (value : acc) rest)
      -- Each failure strictly lowers the bound. Finish pruning this queue
      -- before the next wave so failures never accumulate filter thunks.
      earlier bound acc pending = case pending of
        [] -> L.reverse acc
        job@(j, _) : rest ->
          if j < bound then earlier bound (job : acc) rest else earlier bound acc rest
      parallel done failBound pending = case pending of
        [] ->
          ioReturn
            ( case failBound of
                Nothing -> Right (I.elems done)
                Just (bound, message) -> Left (diagnostic bound message)
            )
        _ -> case batch budget pending of
          (selected, later) -> do
            let n = L.length selected
            joined <-
              A.withProcessScope
                (A.ScopeOptions n n n)
                ( \scope -> do
                    handles <- submitBatch scope command selected
                    joinBatch scope collect done handles
                )
            case joined of
              Left err -> ioReturn (Left (A.errorMessage err))
              Right (Complete next) -> parallel next failBound later
              Right (Failed i message) ->
                let pending' = earlier i [] later
                 in seq i (seq pending' (parallel I.empty (Just (i, message)) pending'))
   in case admit budget chunks of
        Left err -> ioReturn (Left err)
        Right n ->
          if n <= 1
            then serial 0 [] chunks
            else parallel I.empty Nothing (stableSort compareJob (numbered chunks))
