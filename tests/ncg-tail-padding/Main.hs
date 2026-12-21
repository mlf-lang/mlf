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

-- 1. 4 <-> 8 mutual cycle (crosses SysV64 6-GP and Win64 4-slot thresholds).
cycle4 :: Int -> Int -> Int -> Int -> Int
cycle4 n a b c =
  if ltInt 0 n
    then
      let n1 = subInt n 1
          d = addInt a 1
          e = addInt b 2
          f = addInt c 3
          g = addInt a b
       in seq n1 (seq d (seq e (seq f (seq g (cycle8 n1 b c a d e f g)))))
    else addInt a (addInt b c)

cycle8 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
cycle8 n a b c d e f g =
  if ltInt 0 n
    then
      let n1 = subInt n 1
          nextA = addInt (addInt a d) (subInt e f)
          nextB = addInt (addInt b g) 1
          nextC = addInt c 2
       in seq n1 (seq nextA (seq nextB (seq nextC (cycle4 n1 nextA nextB nextC))))
    else addInt a (addInt b (addInt c (addInt d (addInt e (addInt f g)))))

-- 2. 9 <-> 12 / 11 mutual cycle (finalGeometryWalkUsing shape: crosses Arm64 8-GP, SysV64 6-GP, Win64 4-slot).
resume9 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
resume9 n c1 c2 c3 c4 c5 mode x acc =
  if ltInt 0 n
    then
      let n1 = subInt n 1
       in seq
            n1
            ( if eqInt mode 0
                then start9 n1 c1 c2 c3 c4 c5 1 x acc
                else
                  if eqInt mode 1
                    then
                      let d1 = addInt x 1
                          d2 = addInt acc 2
                          d3 = addInt c1 c2
                          d4 = addInt c3 c4
                       in seq d1 (seq d2 (seq d3 (seq d4 (visit12 n1 c1 c2 c3 c4 c5 x acc d1 d2 d3 d4))))
                    else
                      let d1 = addInt x 3
                          d2 = addInt acc 4
                          d3 = addInt c5 mode
                       in seq d1 (seq d2 (seq d3 (visitTerm11 n1 c1 c2 c3 c4 c5 x acc d1 d2 d3)))
            )
    else addInt acc (addInt x (addInt c1 (addInt c2 (addInt c3 (addInt c4 c5)))))

start9 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
start9 n c1 c2 c3 c4 c5 mode x acc =
  let x1 = addInt x 1
      acc1 = addInt acc 1
   in seq x1 (seq acc1 (resume9 n c1 c2 c3 c4 c5 mode x1 acc1))

visit12 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
visit12 n c1 c2 c3 c4 c5 x acc d1 d2 d3 d4 =
  let x1 = addInt x 2
      nextAcc = addInt acc (addInt (subInt d2 d1) (subInt d4 d3))
   in seq x1 (seq nextAcc (resume9 n c1 c2 c3 c4 c5 2 x1 nextAcc))

visitTerm11 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
visitTerm11 n c1 c2 c3 c4 c5 x acc d1 d2 d3 =
  let x1 = addInt x 1
      nextAcc = addInt acc (addInt (subInt d2 d1) d3)
   in seq x1 (seq nextAcc (resume9 n c1 c2 c3 c4 c5 0 x1 nextAcc))

-- 3. 4 <-> 19 wide mutual cycle (15-slot padding delta).
narrow4 :: Int -> Int -> Int -> Int -> Int
narrow4 n a b c =
  if ltInt 0 n
    then
      let n1 = subInt n 1
          acc = addInt a (addInt b c)
       in seq
            n1
            ( seq
                acc
                ( wide19
                    n1
                    a
                    b
                    c
                    1
                    2
                    3
                    4
                    5
                    6
                    7
                    8
                    9
                    10
                    11
                    12
                    13
                    14
                    acc
                )
            )
    else addInt a (addInt b c)

wide19 ::
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int ->
  Int
wide19 n x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 x11 x12 x13 x14 x15 x16 x17 acc =
  let s1 = addInt (addInt x1 x2) (addInt x3 x4)
      s2 = addInt (addInt x5 x6) (addInt x7 x8)
      s3 = addInt (addInt x9 x10) (addInt x11 x12)
      s4 = addInt (addInt x13 x14) (addInt x15 x16)
      s5 = addInt x17 acc
   in if ltInt 0 n
        then
          let n1 = subInt n 1
              nx1 = addInt x1 1
              nx2 = addInt x2 2
              nx3 = addInt (addInt s1 s2) (addInt s3 (subInt s5 s4))
           in seq n1 (seq nx1 (seq nx2 (seq nx3 (narrow4 n1 nx1 nx2 nx3))))
        else addInt (addInt s1 s2) (addInt s3 (addInt s4 s5))

-- 4. Return-alias `let r = f ... in r` cycle (5 <-> 11), exercising Select.hs Call+Ret -> Tail fusion.
alias5 :: Int -> Int -> Int -> Int -> Int -> Int
alias5 n a b c d =
  if ltInt 0 n
    then
      let n1 = subInt n 1
          s = addInt a b
          r = seq n1 (seq s (alias11 n1 a b c d 1 2 3 4 5 s))
       in r
    else addInt a (addInt b (addInt c d))

alias11 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
alias11 n a b c d e f g h i j =
  if ltInt 0 n
    then
      let n1 = subInt n 1
          na = addInt a 1
          nb = addInt b e
          nc = addInt c (subInt g f)
          nd = addInt d (addInt h (subInt j i))
          r = seq n1 (seq na (seq nb (seq nc (seq nd (alias5 n1 na nb nc nd)))))
       in r
    else addInt a (addInt b (addInt c (addInt d (addInt e (addInt f (addInt g (addInt h (addInt i j))))))))

-- 5. Oversaturated call into a padded worker (3 <-> 10 returning a function).
over3 :: Int -> Int -> Int -> (Int -> Int)
over3 n a b =
  if ltInt 0 n
    then
      let n1 = subInt n 1
       in seq n1 (over10 n1 a b 1 2 3 4 5 6 7)
    else \k -> addInt a (addInt b k)

over10 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> (Int -> Int)
over10 n a b c d e f g h i =
  if ltInt 0 n
    then
      let n1 = subInt n 1
          na = addInt a (addInt c d)
          nb = addInt b (addInt (addInt e f) (addInt g (addInt h i)))
       in seq n1 (seq na (seq nb (over3 n1 na nb)))
    else \k -> addInt a (addInt b (addInt c k))

-- Indirect higher-order caller to exercise escaping closure / adapter entry on pad > 0 workers.
apply4 :: (Int -> Int -> Int -> Int -> Int) -> Int -> Int -> Int -> Int -> Int
apply4 fn n a b c = fn n a b c

apply1 :: (Int -> Int) -> Int -> Int
apply1 fn x = fn x

run :: Int -> IO ()
run n =
  let r1 = cycle4 n 1 2 3
      r2 = resume9 n 1 2 3 4 5 0 7 11
      r3 = narrow4 n 1 2 3
      r4 = alias5 n 1 2 3 4
      -- Escaping closure entry (adapter mlf.worker.<id> -> .tail)
      r5 = apply4 cycle4 n 1 2 3
      -- Partial application (remaining == 1: directTerminal -> adapter -> .tail)
      p1 = cycle4 n 1 2
      r6 = apply1 p1 3
      -- Partial application (remaining > 1: compact curry -> sharedTerminal -> adapter -> .tail)
      p2 = resume9 n 1 2 3 4 5
      r7 = p2 0 7 11
      -- Oversaturated call into padded worker
      r8 = over3 n 1 2 99
   in ioBind
        (printInt r1)
        ( \_ ->
            ioBind
              (printInt r2)
              ( \_ ->
                  ioBind
                    (printInt r3)
                    ( \_ ->
                        ioBind
                          (printInt r4)
                          ( \_ ->
                              ioBind
                                (printInt r5)
                                ( \_ ->
                                    ioBind
                                      (printInt r6)
                                      ( \_ ->
                                          ioBind
                                            (printInt r7)
                                            (\_ -> printInt r8)
                                      )
                                )
                          )
                    )
              )
        )

main :: IO ()
main = ioBind (getArg 0) (\s -> run (readInt s))
