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

data Triple = Triple Int Int Int
data Pair = Pair Int Int
data Choice = Empty | Item Int

project :: Triple -> Pair
project src =
  Pair
    (case src of Triple a _ _ -> a)
    (case src of Triple _ _ c -> c)

-- A multi-constructor family must still inspect the tag.
choose :: Choice -> Pair
choose src =
  Pair
    ( case src of
        Empty -> 7
        Item x -> x
    )
    (panic "unused choice field")

inspect :: Pair -> Int
inspect p = case p of
  Pair a _ -> a

emit :: Pair -> IO ()
emit p = case p of
  Pair a c -> ioBind (printInt a) (\_ -> printInt c)

main :: IO ()
main =
  ioBind
    (getArg 0)
    ( \s ->
        let n = readInt s
            input = Triple n (panic "middle") (addInt n 3)
            skipped = Triple (panic "first") 2 3
            choice = if eqInt n 0 then Empty else Item n
         in seq
              (project (panic "deferred base"))
              ( seq
                  (project skipped)
                  ( ioBind
                      (emit (project input))
                      (\_ -> printInt (inspect (choose choice)))
                  )
              )
    )
