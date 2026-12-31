module Main where

import Control.Concurrent (forkFinally, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (throwIO)
import Control.Monad (replicateM, replicateM_, unless)
import Data.IORef (atomicModifyIORef', newIORef)
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitSuccess))
import System.IO
import System.Process

child :: String -> Int -> IO ()
child gate i =
  withFile "/dev/null" ReadMode $ \input ->
    withFile ("out-" ++ show i) WriteMode $ \output ->
      withFile "/dev/null" WriteMode $ \errors -> do
        let spec =
              (proc "./child" [show i, gate])
                { env = Just [("LC_ALL", "C")],
                  std_in = UseHandle input,
                  std_out = UseHandle output,
                  std_err = UseHandle errors
                }
        (_, _, _, handle) <- createProcess spec
        status <- waitForProcess handle
        unless (status == ExitSuccess) (fail (show status))

-- Keep permits until waitForProcess returns. Join workers even on error.
batch :: Int -> Int -> String -> IO Int
batch 1 1 gate = child gate 0 >> pure 1
batch jobs count gate = do
  next <- newIORef 0
  let worker n = do
        i <- atomicModifyIORef' next (\j -> (j + 1, j))
        if i < count then child gate i >> worker (n + 1) else pure n
  joins <- replicateM jobs $ do
    done <- newEmptyMVar
    _ <- forkFinally (worker 0) (putMVar done)
    pure done
  results <- mapM takeMVar joins
  either throwIO (pure . sum) (sequence results)

main :: IO ()
main = do
  [jobs, count, gate, repeats] <- getArgs
  hSetBuffering stdout LineBuffering
  putStrLn "ready"
  replicateM_ (read repeats) $ do
    token <- getLine
    unless (token == "go") (fail "expected go")
    completed <- batch (read jobs) (read count) gate
    putStrLn ("done " ++ show completed)
