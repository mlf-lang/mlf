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

-- Data types exercising P1-1 (closed-world canonical facts vs C-runtime / INDIRECT),
-- P1-2 (FAbs scrutiny, strict wrapper discarded fields, ParamAbsent, wsEvalOrder),
-- P1-3 (let-case CPR fusion, escaping binder, non-exhaustive trap, default arm),
-- and P1-5 (unboxed LF64 ReturnDouble, ParamUnboxedDouble, RepDouble product fields,
-- wide constructors, NaN/-0.0 across GC).
data Wrap = Wrap Int

data Pair2 = Pair2 Int Int

data SPair2 = SPair2 !Int !Int

data Choice2 = LeftC Int | RightC Int

data PairD = PairD !Double !Double

data Wide6 = Wide6 Int Int Int Int Int Int

-- Round 2 P1-1: Outer and Box have lazy fields, Inner has declared strict !Int.
-- `Outer (Inner bad)` must NOT make Outer's field strict or force `bad` when
-- only the returned Box shell is observed.
data Inner = Inner !Int

data Outer = Outer Inner

data Box = Box Inner

-- P1-1a: Unit only explicitly constructs short strict lists via (:),
-- while dynamic >32-char textToChars produces C-runtime deferred/thunk tails.
shortListSum :: [Int] -> Int
shortListSum xs = case xs of
  [] -> 0
  h : t -> addInt h (shortListSum t)

nthCharCode :: Int -> [Char] -> Int
nthCharCode idx xs = case xs of
  [] -> 0 - 1
  c : rest ->
    if eqInt idx 0
      then charCode c
      else nthCharCode (subInt idx 1) rest

testCRuntimeList :: Int -> Int
testCRuntimeList k =
  let eager = 1 : (2 : (3 : []))
      base = "abcdefghijklmnopqrstuvwxyz0123456789"
      dyn = concatString base (if eqInt k 0 then "ABCDEFGHIJKLMN" else "ZYXWVUTSRQPONM")
      chars = textToChars dyn
   in addInt
        (shortListSum eager)
        (addInt (nthCharCode 1 chars) (addInt (nthCharCode 20 chars) (nthCharCode 47 chars)))

-- P1-1b: INDIRECT alias counterexample.
-- `a` is a lazy thunk updated to INDIRECT by `seq a`; `b` holds the alias pointer
-- passed into `Wrap b`. Reading `Wrap` must still force `b` cleanly.
readWrap :: Wrap -> Int
readWrap w = case w of
  Wrap n -> addInt n 1

testIndirectAlias :: Int -> Int
testIndirectAlias x =
  let a = addInt x 10
      b = a
      w = if ltInt 0 x then seq a (Wrap b) else Wrap 0
   in readWrap w

-- P1-2a: Interleaved capture + parameter evaluation order (wsEvalOrder).
-- Forces param a, then capture cap, then param b.
interleavedDriver :: Int -> Int -> Int -> Int
interleavedDriver mode capVal extra =
  let cap = if eqInt mode 2 then panic "cap-panic" else addInt capVal 5
      worker a b =
        seq a (seq cap (seq b (addInt a (addInt cap b))))
      argA = if eqInt mode 1 then panic "argA-panic" else addInt extra 1
      argB = if eqInt mode 3 then panic "argB-panic" else addInt extra 2
   in if eqInt mode 1
        then worker (panic "argA-panic") (panic "argB-panic")
        else
          if eqInt mode 2
            then worker 10 (panic "argB-panic")
            else worker argA argB

-- P1-2b: FAbs scrutiny & strict constructor discarded fields.
-- Recursive countdown prevents Core inlining so actual .ww parameter unboxing runs.
dropLazy :: Int -> Pair2 -> Int
dropLazy n p = case p of
  Pair2 _ _ ->
    if ltInt n 1 then 42 else dropLazy (subInt n 1) (Pair2 n n)

dropStrict :: Int -> SPair2 -> Int
dropStrict n p = case p of
  SPair2 _ _ ->
    if ltInt n 1 then 77 else dropStrict (subInt n 1) (SPair2 n n)

-- P1-2c: Genuine ParamAbsent (unused argument is unreferenced in body and MUST NOT be forced).
useFirst :: Int -> Int -> Int -> Int
useFirst n a unused =
  if ltInt n 1 then addInt a 1 else useFirst (subInt n 1) a 0

-- P1-2d: Product unpacking + partial/oversaturated app + ST slow path + IO reuse + CJoin.
sumPair2 :: Int -> Pair2 -> Int
sumPair2 n p = case p of
  Pair2 a b ->
    if ltInt n 1 then addInt a b else sumPair2 (subInt n 1) (Pair2 a b)

overPair :: Int -> Pair2 -> (Int -> Int)
overPair n p = case p of
  Pair2 a b ->
    if ltInt n 1
      then \k -> addInt (addInt a b) k
      else overPair (subInt n 1) (Pair2 a b)

applyPair :: (Pair2 -> Int) -> Pair2 -> Int
applyPair fn p = fn p

mkPair :: Int -> Int -> Pair2
mkPair n x =
  if ltInt n 1
    then Pair2 (addInt x 1) (addInt x 2)
    else mkPair (subInt n 1) x

mkChoice :: Int -> Int -> Choice2
mkChoice n x =
  if ltInt n 1
    then if ltInt x 0 then LeftC (subInt x 3) else RightC (addInt x 3)
    else mkChoice (subInt n 1) x

useBoxedPair :: Pair2 -> Int
useBoxedPair p = case p of
  Pair2 _ b -> b

-- P1-3: let-case fusion, seq-let-case fusion, escaping binder, default arm, non-exhaustive trap.
testLetCpr :: Int -> Int
testLetCpr x =
  let r1 = mkPair 4 x
      v1 = case r1 of
        Pair2 a b -> addInt a b
      r2 = mkPair 3 (addInt x 1)
      v2 = seq r2 (case r2 of Pair2 a b -> addInt a b)
      r3 = mkChoice 2 x
      v3 = case r3 of
        LeftC a -> a
        _ -> 99
   in addInt v1 (addInt v2 v3)

testEscapingCpr :: Int -> Int
testEscapingCpr x =
  let r = mkPair 4 x
   in case r of
        Pair2 a _ -> addInt a (useBoxedPair r)

testUnmatchedCpr :: Int -> Int
testUnmatchedCpr x =
  case mkChoice 2 x of
    LeftC a -> a
    _ -> panic "default-cpr-arm"

-- P1-2d / R2 P2-2: Varying-width mutual ST loop (2-arg <-> 3-arg, >512 steps)
-- that genuinely decrements ST fuel to 0 and exercises the boxed mlf.worker.* fallback!
stLoopA :: forall s. Int -> Pair2 -> ST s Int
stLoopA n acc =
  if eqInt n 0
    then stReturn (sumPair2 0 acc)
    else
      stBind
        (stReturn (Pair2 (addInt (sumPair2 0 acc) 1) 0))
        (\next -> stLoopB (subInt n 1) next 1)

stLoopB :: forall s. Int -> Pair2 -> Int -> ST s Int
stLoopB n acc step =
  if eqInt n 0
    then stReturn (addInt (sumPair2 0 acc) step)
    else
      stBind
        (stReturn (Pair2 (addInt (sumPair2 0 acc) step) 0))
        (\next -> stLoopA (subInt n 1) next)

-- R2 P1-1: Outer (Inner bad) runtime counterexample (direct + via-heap, shell-only + force-field).
unpackOuter :: Int -> Outer -> Box
unpackOuter n o = case o of
  Outer x ->
    if ltInt n 1
      then Box x
      else unpackOuter (subInt n 1) (Outer x)

observeBoxShell :: Box -> Int
observeBoxShell b = case b of
  Box _ -> 99

forceBoxField :: Box -> Int
forceBoxField b = case b of
  Box inner -> case inner of
    Inner v -> addInt v 1

testOuterInnerDirect :: Bool -> Int
testOuterInnerDirect forceIt =
  let b = unpackOuter 0 (Outer (Inner (addInt 1 (panic "outer-inner-boom"))))
   in if forceIt then forceBoxField b else observeBoxShell b

testOuterInnerHeap :: Bool -> Int
testOuterInnerHeap forceIt =
  let xs = Outer (Inner (addInt 1 (panic "outer-inner-boom"))) : []
      b = case xs of
        [] -> Box (Inner 0)
        o : _ -> unpackOuter 0 o
   in if forceIt then forceBoxField b else observeBoxShell b

-- R2 P1-3 / R3 P2-2: Strict-let Double worker with unknown `other` preserves exact evaluation order.
-- Mode 24 takes the true recursive path (n=2->1->0) where BOTH recursive result ("rd-first")
-- and `other` ("other-second") panic, proving `other` is NOT forced before the recursive call.
rdOrderWorker :: Int -> Bool -> Int -> Double
rdOrderWorker n failBase other =
  if ltInt 0 n
    then
      let r = rdOrderWorker (subInt n 1) failBase other
       in seq r (seq other r)
    else
      if failBase
        then panic "rd-first"
        else 2.5

testRdUnknownOrder :: Int -> Int
testRdUnknownOrder flag =
  if eqInt flag 0
    then doubleToBits (rdOrderWorker 2 True (panic "other-second"))
    else
      if eqInt flag 1
        then doubleToBits (rdOrderWorker 2 False (panic "other-second"))
        else doubleToBits (rdOrderWorker 2 False 9)

-- P1-2d: CJoin-style multi-branch join with unboxed double & product (returns boxed Int -> .ww).
joinWorker :: Int -> Double -> PairD -> Int
joinWorker flag acc pd =
  let step d =
        if eqInt flag 0
          then doubleToBits (addDouble acc d)
          else doubleToBits (mulDouble acc d)
   in case pd of
        PairD x y ->
          if ltInt flag 0
            then joinWorker (addInt flag 1) (addDouble acc 0.5) (PairD x y)
            else
              if ltInt flag 2
                then step (addDouble x y)
                else step (subDouble x y)

-- P1-5: High-pressure GC loop preserving LGc + LF64 across minor/major collections,
-- ReturnDouble, ParamUnboxedDouble, RepDouble PairD unpacking, and wide 6-field constructor.
wideSum :: Wide6 -> Int
wideSum w = case w of
  Wide6 a b c d e f -> addInt a (addInt b (addInt c (addInt d (addInt e f))))

doubleLoop :: Int -> Double -> PairD -> Wide6 -> Double
doubleLoop n acc pd w =
  if ltInt n 1
    then case pd of
      PairD x y -> addDouble acc (addDouble x (addDouble y (intToDouble (wideSum w))))
    else case pd of
      PairD x y ->
        let nextW = Wide6 n (addInt n 1) (addInt n 2) (addInt n 3) (addInt n 4) (addInt n 5)
            nextAcc = addDouble acc 0.25
            nextPd = PairD (addDouble x 0.5) (subDouble y 0.25)
         in seq nextW (doubleLoop (subInt n 1) nextAcc nextPd nextW)

testDoubleBits :: Int -> IO ()
testDoubleBits _ =
  let negZero = divDouble (0.0) (subDouble 0.0 1.0)
      posZero = 0.0
      nanVal = divDouble 0.0 0.0
      nanEq = if eqDouble nanVal nanVal then 1 else 0
      nanLt = if ltDouble nanVal 1.0 then 1 else 0
      sq = doubleToBits (sqrtDouble 9.0)
      i2d = doubleToBits (intToDouble (0 - 7))
   in ioBind
        (printInt (doubleToBits negZero))
        ( \_ ->
            ioBind
              (printInt (doubleToBits posZero))
              ( \_ ->
                  ioBind
                    (printInt nanEq)
                    ( \_ ->
                        ioBind
                          (printInt nanLt)
                          ( \_ ->
                              ioBind
                                (printInt sq)
                                (\_ -> printInt i2d)
                          )
                    )
              )
        )

-- Keep the lazy field shared through two uses and leave the losing
-- branch untouched. Test conversion outside both the exact and tagged ranges.
floatingOrder :: Int -> Double -> Double -> IO ()
floatingOrder mode first second =
  let value = addDouble (sqrtDouble second) (intToDouble 9007199254740993)
   in if eqInt mode 27
        then printInt (doubleToBits (addDouble first value))
        else
          if eqInt mode 28
            then printInt (doubleToBits (addDouble first (mulDouble second second)))
            else
              if ltDouble first 0.0
                then printInt (doubleToBits value)
                else printInt (doubleToBits (addDouble first (intToDouble 4611686018427387905)))

runMode :: Int -> IO ()
runMode mode =
  if eqInt mode 0
    then printInt (testCRuntimeList 0)
    else
      if eqInt mode 1
        then printInt (testIndirectAlias 31)
        else
          if eqInt mode 2
            then printInt (interleavedDriver 1 10 5)
            else
              if eqInt mode 3
                then printInt (interleavedDriver 2 10 5)
                else
                  if eqInt mode 4
                    then printInt (interleavedDriver 3 10 5)
                    else
                      if eqInt mode 5
                        then printInt (interleavedDriver 0 10 5)
                        else
                          if eqInt mode 6
                            then printInt (dropLazy 0 (panic "pair-scrutiny"))
                            else
                              if eqInt mode 7
                                then printInt (dropLazy 0 (Pair2 (panic "unused-f0") (panic "unused-f1")))
                                else
                                  if eqInt mode 8
                                    then printInt (dropStrict 0 (SPair2 (panic "strict-f0") (panic "strict-f1")))
                                    else
                                      if eqInt mode 9
                                        then printInt (dropStrict 0 (SPair2 1 (panic "strict-f1")))
                                        else
                                          if eqInt mode 10
                                            then printInt (useFirst 3 41 (panic "absent-param"))
                                            else
                                              if eqInt mode 11
                                                then
                                                  let a = applyPair (sumPair2 0) (Pair2 10 20)
                                                      b = overPair 0 (Pair2 3 4) 5
                                                   in printInt (addInt a b)
                                                else
                                                  if eqInt mode 12
                                                    then printInt (runST (stLoopA 600 (Pair2 1 2)))
                                                    else
                                                      if eqInt mode 13
                                                        then
                                                          let act = ioBind (ioReturn (sumPair2 0 (Pair2 7 8))) (\v -> printInt v)
                                                           in ioBind act (\_ -> ioBind act (\_ -> act))
                                                        else
                                                          if eqInt mode 14
                                                            then printInt (joinWorker 0 1.5 (PairD 1.25 2.75))
                                                            else
                                                              if eqInt mode 15
                                                                then printInt (testLetCpr 5)
                                                                else
                                                                  if eqInt mode 16
                                                                    then printInt (testEscapingCpr 5)
                                                                    else
                                                                      if eqInt mode 17
                                                                        then printInt (testUnmatchedCpr 5)
                                                                        else
                                                                          if eqInt mode 18
                                                                            then printInt (doubleToBits (doubleLoop 25000 0.0 (PairD 1.0 2.0) (Wide6 0 0 0 0 0 0)))
                                                                            else
                                                                              if eqInt mode 19
                                                                                then testDoubleBits mode
                                                                                else
                                                                                  if eqInt mode 20
                                                                                    then printInt (testOuterInnerDirect False)
                                                                                    else
                                                                                      if eqInt mode 21
                                                                                        then printInt (testOuterInnerDirect True)
                                                                                        else
                                                                                          if eqInt mode 22
                                                                                            then printInt (testOuterInnerHeap False)
                                                                                            else
                                                                                              if eqInt mode 23
                                                                                                then printInt (testOuterInnerHeap True)
                                                                                                else
                                                                                                  if eqInt mode 24
                                                                                                    then printInt (testRdUnknownOrder 0)
                                                                                                    else
                                                                                                      if eqInt mode 25
                                                                                                        then printInt (testRdUnknownOrder 1)
                                                                                                        else printInt (testRdUnknownOrder 2)

main :: IO ()
main = do
  arg <- getArg 0
  let mode = readInt arg
  if ltInt mode 27
    then runMode mode
    else
      if eqInt mode 27
        then floatingOrder mode (panic "fp-first") (panic "fp-second")
        else
          if eqInt mode 28
            then floatingOrder mode 0.0 (sqrtDouble (intToDouble mode))
            else floatingOrder mode 0.0 (panic "unused")
