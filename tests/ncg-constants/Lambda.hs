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

data Bundle
  = Bundle
      (Int -> Int -> Int)
      (Int -> Int -> Int -> Int)
      (Int -> Int -> Int -> Int -> Int)
      (Int -> Int -> Int -> Int)

digit :: Int -> Int -> Int
digit n x = addInt (mulInt 10 n) x

choose :: String -> Bundle
choose text =
  let n = readInt text
   in if eqInt (stringLength text) 1
        then
          Bundle
            (\a b -> digit a b)
            (\a b c -> digit (digit a b) c)
            (\a b c d -> digit (digit (digit a b) c) d)
            (\a b -> if ltInt a b then (\c -> subInt a c) else (\c -> addInt b c))
        else
          Bundle
            (\a b -> digit (digit n a) b)
            (\a b c -> digit (digit (digit n a) b) c)
            (\a b c d -> digit (digit (digit (digit n a) b) c) d)
            (\a b -> if ltInt a b then (\c -> subInt n c) else (\c -> addInt b c))

collect :: Int -> [Int] -> Int
collect n xs =
  if eqInt n 0
    then case xs of
      [] -> 0
      x : _ -> x
    else collect (subInt n 1) (n : xs)

-- Keep the closures and partially applied values live over a nursery
-- collection. Demanding a prefix must leave its arguments lazy.
use :: Int -> Bundle -> IO ()
use count item = case item of
  Bundle f g h k ->
    let p = f 1
        q = g 1
        r = h 1 2
        s = r 3
        direct = addInt (f 1 2) (addInt (g 1 2 3) (h 1 2 3 4))
        partial = addInt (p 2) (addInt (q 2 3) (s 4))
        over = addInt (k 1 2 3) (k 4 2 3)
        emit = ioBind (printInt direct) (\_ -> ioBind (printInt partial) (\_ -> printInt over))
     in seq (h (panic "unused argument")) (seq p (seq q (seq r (seq s (seq (collect count []) emit)))))

main :: IO ()
main = ioBind (getArg 0) (\s -> ioBind (getArg 1) (\count -> use (readInt count) (choose s)))
