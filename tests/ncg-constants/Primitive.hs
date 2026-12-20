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

data Ops = Ops (Int -> Int -> Int) (String -> Int -> Int -> String)
data Output = Output (IO Int) (Int -> IO ())

choose :: Int -> (Ops, Int)
choose n =
  if eqInt n 0
    then (Ops addInt stringSlice, n)
    else (Ops subInt stringSlice, n)

-- Applying one prefix must not change another prefix or the shared
-- primitive. Keep independent unary and binary prefixes of stringSlice.
exercise :: Ops -> Output -> IO ()
exercise ops output = case ops of
  Ops f slice -> case output of
    Output count emit ->
      let p = f 30
          q = f 70
          a = slice "abcdefg"
          b = slice "3456789" 2
          first = addInt (p 4) (q 2)
          second = addInt (f 10 5) (p 1)
          text = concatString (a 1 2) (b 3)
          run n = ioBind (emit (addInt n first)) (\_ -> ioBind (emit second) (\_ -> putStrLn text))
       in seq p (seq q (seq a (seq b (ioBind count run))))

main :: IO ()
main =
  ioBind
    (getArg 0)
    ( \s -> case choose (readInt s) of
        (ops, n) -> seq n (exercise ops (Output getArgCount printInt))
    )
