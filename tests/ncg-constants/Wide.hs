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

-- The fields carry a suspended call and prefixes of the same worker
-- with one, two or three arguments left. Keep them live across a
-- collection. Reusing a prefix must not overwrite an earlier argument.
data Saved = Saved Int (Int -> Int) (Int -> Int -> Int) (Int -> Int -> Int -> Int)

step :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
step k a b c d e f g h z =
  if ltInt k 1
    then addInt z (addInt (addInt (addInt a b) (addInt c d)) (addInt (addInt e f) (addInt g h)))
    else step (subInt k 1) a b c d e f g h z

save :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Saved
save a b c d e f g h =
  seq
    (step (panic "prefix forced") a b c d e f g h)
    ( seq
        (step (panic "short prefix forced") a b c d e f)
        ( Saved
            (step 2 a b c d e f g h 19)
            (step 3 h g f e d c b a)
            (step 3 a b c d e f g)
            (step 4 a b c d e f)
        )
    )

collect :: Int -> [Int] -> Int
collect k xs =
  if ltInt k 1
    then case xs of
      [] -> 0
      y : _ -> y
    else collect (subInt k 1) (k : xs)

use :: Int -> Saved -> IO ()
use count saved = case saved of
  Saved v f g h ->
    let reportH = ioBind (printInt (h 43 47 29)) (\_ -> printInt (g 13 17))
        reportG = ioBind (printInt (g 41 23)) (\_ -> reportH)
        reportF = ioBind (printInt (f 1)) (\_ -> ioBind (printInt (f 11)) (\_ -> reportG))
        output = ioBind (printInt v) (\_ -> reportF)
     in seq f (seq g (seq h (seq (collect count []) output)))

start :: Int -> Int -> IO ()
start n count =
  use count (save (addInt n 1) (addInt n 2) (addInt n 3) (addInt n 4) (addInt n 5) (addInt n 6) (addInt n 7) (addInt n 8))

main :: IO ()
main = ioBind (getArg 0) (\s -> ioBind (getArg 1) (\count -> start (readInt s) (readInt count)))
