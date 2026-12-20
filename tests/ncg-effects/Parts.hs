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

-- Each public entry also escapes through a function argument. Its boxed
-- results must agree with the direct two-register convention.
data Pair = Pair Int Int

data Option = Missing | Present Int

data Branch = East Int | West Int

pair :: Int -> Int -> Pair
pair n x =
  if ltInt n 1
    then Pair (addInt x 1) (panic "unused payload")
    else pair (subInt n 1) x

option :: Int -> Int -> Option
option n x =
  if ltInt n 1
    then if ltInt x 0 then Missing else Present (addInt x 5)
    else option (subInt n 1) x

branch :: Int -> Int -> Branch
branch n x =
  if ltInt n 1
    then if ltInt x 0 then East (subInt x 10) else West (addInt x 10)
    else branch (subInt n 1) x

direct :: Int -> Int -> Int
direct n x =
  case pair n x of
    Pair a _ -> case option n x of
      Present b -> case branch n x of
        West v -> addInt (addInt a b) v
        East v -> v
      Missing -> case branch n x of
        East v -> addInt a v
        West v -> v

indirect :: (Int -> Pair) -> (Int -> Option) -> (Int -> Branch) -> Int -> Int
indirect p o b x =
  case p x of
    Pair a _ -> case b x of
      East v -> addInt a v
      West v -> case o x of
        Missing -> v
        Present y -> addInt (addInt a v) y

main :: IO ()
main =
  ioBind
    (getArg 0)
    ( \arg ->
        let x = readInt arg
            n = if ltInt x 1 then 6 else x
         in ioBind (printInt (direct n x)) (\_ -> printInt (indirect (pair 7) (option 2) (branch 3) x))
    )
