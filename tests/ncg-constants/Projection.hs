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

data Link = Link Int Link

chain :: Int -> Int -> Link
chain depth n =
  if eqInt depth 0
    then Link n (panic "past leaf")
    else Link (panic "sibling") (chain (subInt depth 1) n)

-- Demand the same leaf twice. Only the selected spine may be evaluated.
deep :: Link -> Pair
deep root =
  let leaf = case root of
        Link _ a -> case a of
          Link _ b -> case b of
            Link _ c -> case c of
              Link _ d -> case d of
                Link _ e -> case e of
                  Link _ f -> case f of
                    Link _ g -> case g of
                      Link _ h -> case h of
                        Link _ i -> case i of
                          Link _ j -> case j of
                            Link n _ -> n
   in Pair leaf leaf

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

-- Each projection returns the next one. The thunk update loop must
-- consume these leaves without retaining a callback stack frame.
wrap :: Pair -> Pair
wrap src = Pair (case src of Pair a _ -> a) (panic "unused wrapper")

spine :: Int -> Int -> Pair
spine depth n =
  if eqInt depth 0
    then Pair n (panic "unused leaf")
    else wrap (spine (subInt depth 1) n)

main :: IO ()
main = ioBind (getArg 1) (\arg -> run (readInt arg))

run :: Int -> IO ()
run depth =
  ioBind
    (getArg 0)
    ( \s ->
        let n = inspect (spine depth (readInt s))
            input = Triple n (panic "middle") (addInt n 3)
            leaves = deep (chain 10 (addInt n 1))
            skipped = Triple (panic "first") 2 3
            choice = if eqInt n 0 then Empty else Item n
         in seq
              (seq (deep (panic "deferred chain")) (project (panic "deferred base")))
              ( seq
                  (project skipped)
                  ( ioBind
                      (emit (project input))
                      (\_ -> ioBind (printInt (inspect (choose choice))) (\_ -> emit leaves))
                  )
              )
    )
