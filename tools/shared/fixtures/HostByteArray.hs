{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Exception (evaluate, try)
import Control.Monad (forM_, unless)
import qualified Data.ByteString as BS
import Foreign (peekElemOff)
import qualified MLF.Host.Base as B
import qualified MLF.Host.IO as C
import qualified MLF.Primitive as P
import System.Environment (getArgs)
import System.Mem (performGC)

need label ok = unless ok (fail label)

contents array = do
  n <- C.v_lengthByteArray array
  mapM (C.v_readByteArray array) [0..n-1]

expectError label message action = do
  result <- try (action >>= evaluate)
  case result of
    Left (B.HostError actual) -> need label (actual == message)
    Right _ -> fail (label ++ " unexpectedly succeeded")

patternAt :: P.Int -> P.Int
patternAt i = (37 * i + 11) `mod` 256

pointerSurvivesGC :: C.ByteArray -> IO P.Int
pointerSurvivesGC (C.ByteArray size storage) = C.withByteStorage storage $ \pointer -> do
  performGC
  if size == 0 then pure 0 else fromIntegral <$> peekElemOff pointer (size-1)

main :: IO ()
main = do
  [directory] <- getArgs
  forM_ [0,1,7,4095,4096,4097,65537] $ \n -> do
    array <- C.v_newByteArray n 173
    initial <- contents array
    need "initial bytes and length" (initial == replicate (fromIntegral n) 173)
    forM_ [0..n-1] $ \i -> C.v_writeByteArray array i (patternAt i)
    performGC
    actual <- contents array
    let expected = map patternAt [0..n-1]
    need "mutable cells survive GC" (actual == expected)
    digest <- C.v_byteArrayDigest array
    putStrLn (show n ++ " " ++ B.unpack digest)
    forM_ [-1,n,n+1] $ \i -> do
      expectError "read bounds" "array index out of bounds" (C.v_readByteArray array i)
      expectError "index precedes value" "array index out of bounds"
        (C.v_writeByteArray array i (B.failure "later value"))
    let path = directory ++ "-" ++ show n
    err <- C.v_writeByteFileOrError (B.literal path) array
    disk <- BS.readFile path
    need "binary snapshot writes" (B.unpack err == "" && disk == BS.pack (map fromIntegral expected))
    (msg, copy) <- C.v_readByteFileOrError (B.literal path) n
    copied <- contents copy
    need "binary snapshot reads" (B.unpack msg == "" && copied == expected)
  forM_ [-1,0,1] $ \n -> forM_ [-1,256] $ \value ->
    expectError "length precedes initial byte range"
      (if n < 0 then "invalid array length" else "byte value must be between 0 and 255")
      (C.v_newByteArray n value)
  expectError "array precedes index" "first array"
    (C.v_readByteArray (B.failure "first array") (B.failure "later index"))
  array <- C.v_newByteArray 1 9
  expectError "valid write demands value" "value" (C.v_writeByteArray array 0 (B.failure "value"))
  cell <- C.v_readByteArray array 0
  need "failed write preserves cell" (cell == 9)
  _ <- evaluate (C.v_newByteArray (B.failure "unused size") 0)
  _ <- evaluate (C.v_writeByteArray (B.failure "unused array") 0 0)
  forM_ [0,1,4096,65537] $ \n -> do
    result <- C.v_newByteArray n 219 >>= pointerSurvivesGC
    need "pinned owner survives GC in callback" (result == if n == 0 then 0 else 219)
  unicode <- C.v_byteArrayFromString "α😀\NUL"
  actual <- contents unicode
  need "UTF-8 snapshot bytes" (actual == [206,177,240,159,152,128,0])
  err <- C.v_writeByteFileOrError "bad\NULpath" (B.failure "unused array")
  need "NUL path precedes array demand" (B.unpack err == "file path contains NUL")
