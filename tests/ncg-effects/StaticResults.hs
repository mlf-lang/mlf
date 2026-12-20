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

data Box = Box String

data Answer = Answer Box String

-- These workers are generated consecutively. A static string in the
-- first worker and the dynamic parameter x in the second occupy the
-- same function-local register number. Box x must remain dynamic.
chooseText :: String -> String
chooseText x = if eqString x "old" then x else chooseText "old"

packAnswer :: Int -> String -> Answer
packAnswer n x =
  if ltInt n 1 then Answer (Box x) x else packAnswer (subInt n 1) x

use :: String -> IO ()
use arg = case packAnswer 2 arg of
  Answer box y -> case box of
    Box value -> ioBind (printInt (stringLength value)) (\_ -> printInt (stringLength y))

main :: IO ()
main = ioBind (getArg 0) (\arg -> ioBind (printInt (stringLength (chooseText arg))) (\_ -> use arg))
