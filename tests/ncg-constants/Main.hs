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

data Pair = Pair Int Int
data Item = Item Pair String (Int -> Int)

select :: Int -> Item
select n =
  if eqInt n 0
    then Item (Pair 40 2) "literal" (\x -> addInt x 1)
    else Item (Pair n 3) "dynamic" (\x -> addInt x n)

use :: Item -> Int
use item = case item of
  Item pair text f -> case pair of
    Pair x y -> addInt (stringLength text) (f (addInt x y))

count :: [Char] -> Int
count xs = case xs of
  [] -> 0
  c : rest -> addInt (charCode c) (count rest)

literal :: Int -> Int
literal n =
  if eqInt n 0
    then count (textToChars "λ🧭")
    else
      if eqInt n 1
        then count (textToChars "123456789012345678901234567890λ🧭")
        else count (textToChars "1234567890123456789012345678901λ🧭")

main :: IO ()
main =
  ioBind
    (getArg 0)
    ( \s ->
        let n = readInt s
         in ioBind (printInt (use (select n))) (\_ -> printInt (literal n))
    )
