-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Main where

import MLF.Primitive

-- Isolate the original Mach-O word, word-pair and UTF-8 byte loops.
-- Keep the bind boundaries visible to measure general IO lowering.
word :: ByteArray -> Int -> Int -> IO ()
word out p x = do
  writeByteArray out p (andInt x 255)
  writeByteArray out (p + 1) (andInt (unsignedShiftRInt x 8) 255)
  writeByteArray out (p + 2) (andInt (unsignedShiftRInt x 16) 255)
  writeByteArray out (p + 3) (andInt (unsignedShiftRInt x 24) 255)

pairs :: ByteArray -> Int -> IO ()
pairs out end =
  if end == 0
    then ioReturn ()
    else do
      word out (end - 4) (xorInt end 4294967295)
      word out (end - 8) end
      pairs out (end - 8)

copy :: ByteArray -> ByteArray -> Int -> IO ()
copy input out n =
  if n == 0
    then ioReturn ()
    else do
      value <- readByteArray input (n - 1)
      writeByteArray out (n - 1) value
      copy input out (n - 1)

main :: IO ()
main = do
  mode <- getArg 0
  size <- getArg 1
  let n = readInt size
  out <- newByteArray n 0
  if eqString mode "pairs"
    then pairs out n
    else do
      input <- newByteArray n 173
      copy input out n
  message <- writeByteFileOrError "result.bin" out
  if eqString message "" then ioReturn () else panic message
