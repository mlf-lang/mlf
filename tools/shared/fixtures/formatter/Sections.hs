-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Formatter.Sections where

import MLF.Primitive

leftAdd :: Int -> Int
leftAdd = (1 +)

rightAdd :: Int -> Int
rightAdd = (+ 1)

leftSub :: Int -> Int
leftSub = (1 -)

consLeft :: [Int] -> [Int]
consLeft = (1 :)

consRight :: Int -> [Int]
consRight = (: [])

mulThenAdd :: Int -> Int
mulThenAdd = (1 * 2 +)

consChainRight :: Int -> [Int]
consChainRight = (: 1 : [])

negLitLeft :: Int -> Int
negLitLeft = ((-1) +)

negLitRight :: Int -> Int
negLitRight = (+ (-1))

appendLeft :: String -> String
appendLeft = ("a" ++)

pairLeft :: forall a b. a -> b -> (a, b)
pairLeft a = (a,)

pairRight :: forall a b. b -> a -> (a, b)
pairRight b = (,b)

tripleMiddle :: forall a b c. a -> c -> b -> (a, b, c)
tripleMiddle a c = (a, , c)

tripleEnds :: forall a b c. b -> a -> c -> (a, b, c)
tripleEnds b = (, b, )

tripleFirstTwo :: forall a b c. c -> a -> b -> (a, b, c)
tripleFirstTwo c = (,, c)

tripleLastTwo :: forall a b c. a -> b -> c -> (a, b, c)
tripleLastTwo a = (a,,)

boolPair :: forall b. b -> (Bool, b)
boolPair = (True,)

intPair :: forall b. b -> (Int, b)
intPair = (1,)

nestedPair :: forall a b c. a -> b -> c -> ((a, b), c)
nestedPair a b = ((a, b),)

negLitTuple :: forall b. b -> (Int, b)
negLitTuple = ((-1),)

sectionTupleRight :: forall b. b -> (Int -> Int, b)
sectionTupleRight = ((+ 1),)

sectionTupleLeft :: forall b. b -> (Int -> Int, b)
sectionTupleLeft = ((1 +),)

lambdaTuple :: forall a b. b -> (a -> a, b)
lambdaTuple = (\x -> x,)
