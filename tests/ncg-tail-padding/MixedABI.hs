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

data Pair2 = Pair2 Int Int

data Choice2 = LeftC Int | RightC Int

data PairD = PairD !Double !Double

-- 1. Interleaved (7 GP, 1 FP) <-> (2 GP, 9 FP) mutual tail SCC returning boxed Double.
-- Crosses Win64 (4), SysV64 (6 GP, 8 FP), and Arm64 (8 GP, 8 FP) register budgets.
-- Both force their Double parameters unconditionally so WW unboxes them to LF64;
-- both must pad to (7 GP, 9 FP) (.ww.tail) and emit bidirectional real tail jumps on all 4 ABIs.
gp7fp1 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Double -> Double
gp7fp1 n g1 g2 g3 g4 g5 g6 f1 =
  let f1a = addDouble f1 0.0
   in seq
        f1a
        ( if ltInt 0 n
            then
              let n1 = subInt n 1
                  s = addInt g1 (addInt g2 (addInt g3 (addInt g4 (addInt g5 g6))))
               in seq n1 (seq s (gp2fp9 n1 s f1a (addDouble f1a 1.0) (addDouble f1a 2.0) (addDouble f1a 3.0) (addDouble f1a 4.0) (addDouble f1a 5.0) (addDouble f1a 6.0) (addDouble f1a 7.0) (addDouble f1a 8.0)))
            else addDouble f1a (intToDouble (addInt g1 (addInt g2 (addInt g3 (addInt g4 (addInt g5 g6))))))
        )

gp2fp9 :: Int -> Int -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double -> Double
gp2fp9 n g1 f1 f2 f3 f4 f5 f6 f7 f8 f9 =
  seq
    f1
    ( seq
        f2
        ( seq
            f3
            ( seq
                f4
                ( seq
                    f5
                    ( seq
                        f6
                        ( seq
                            f7
                            ( seq
                                f8
                                ( seq
                                    f9
                                    ( let fs = addDouble (addDouble (addDouble f1 f2) (addDouble f3 f4)) (addDouble (addDouble f5 f6) (addDouble (addDouble f7 f8) f9))
                                       in seq
                                            fs
                                            ( if ltInt 0 n
                                                then
                                                  let n1 = subInt n 1
                                                      nf = subDouble fs (mulDouble f1 8.0)
                                                   in seq n1 (gp7fp1 n1 g1 (addInt g1 1) (addInt g1 2) (addInt g1 3) (addInt g1 4) (addInt g1 5) nf)
                                                else addDouble (intToDouble g1) fs
                                            )
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )
    )

-- 2. (4 GP, 0 FP) <-> (0 GP, 4 FP) mutual tail SCC: max_i(g_i + f_i) == 4 <= 4,
-- so ZERO .tail padding is emitted on ANY ABI (including Win64), yet bidirectional tail jumps hold.
nopad40 :: Int -> Int -> Int -> Int -> Double
nopad40 n a b c =
  if ltInt 0 n
    then nopad04 (intToDouble (subInt n 1)) (intToDouble a) (intToDouble b) (intToDouble c)
    else intToDouble (addInt a (addInt b c))

nopad04 :: Double -> Double -> Double -> Double -> Double
nopad04 dn d1 d2 d3 =
  seq
    dn
    ( seq
        d1
        ( seq
            d2
            ( seq
                d3
                ( let ds = addDouble d1 (addDouble d2 d3)
                   in seq
                        ds
                        ( if ltDouble 0.5 dn
                            then nopad40 (if ltDouble 1.5 dn then 1 else 0) 1 2 3
                            else ds
                        )
                )
            )
        )
    )

-- 3. Mutual CPR RetProd ([LGc, LGc]) SCC: 5 <-> 11 GP args.
prodA5 :: Int -> Int -> Int -> Int -> Int -> Pair2
prodA5 n a b c d =
  if ltInt 0 n
    then
      let n1 = subInt n 1
          s = addInt a b
       in seq n1 (seq s (prodB11 n1 a b c d 1 2 3 4 5 s))
    else Pair2 (addInt a b) (addInt c d)

prodB11 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Pair2
prodB11 n a b c d e f g h i j =
  if ltInt 0 n
    then
      let n1 = subInt n 1
          na = addInt a 1
          nb = addInt b e
          nc = addInt c (subInt g f)
          nd = addInt d (addInt h (subInt j i))
       in seq n1 (seq na (seq nb (seq nc (seq nd (prodA5 n1 na nb nc nd)))))
    else Pair2 (addInt a (addInt b (addInt c (addInt d e)))) (addInt f (addInt g (addInt h (addInt i j))))

-- 4. Mutual CPR RetSum ([LI64, LGc]) SCC: 5 <-> 11 GP args.
sumA5 :: Int -> Int -> Int -> Int -> Int -> Choice2
sumA5 n a b c d =
  if ltInt 0 n
    then
      let n1 = subInt n 1
          s = addInt a b
       in seq n1 (seq s (sumB11 n1 a b c d 1 2 3 4 5 s))
    else if ltInt a 0 then LeftC (addInt a b) else RightC (addInt c d)

sumB11 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Choice2
sumB11 n a b c d e f g h i j =
  if ltInt 0 n
    then
      let n1 = subInt n 1
          na = addInt a 1
          nb = addInt b e
          nc = addInt c (subInt g f)
          nd = addInt d (addInt h (subInt j i))
       in seq n1 (seq na (seq nb (seq nc (seq nd (sumA5 n1 na nb nc nd)))))
    else if ltInt a 0 then LeftC (addInt a (addInt b e)) else RightC (addInt f (addInt g (addInt h (addInt i j))))

-- 5. Self-recursive WW+CPR worker (unboxed Double + dominating unpacked PairD + ReturnDouble).
selfLoop :: Int -> Double -> PairD -> Double
selfLoop n acc pd =
  case pd of
    PairD x y ->
      let acc0 = addDouble acc 0.0
       in seq
            acc0
            ( if ltInt n 1
                then addDouble acc0 (addDouble x y)
                else
                  let n1 = subInt n 1
                      acc1 = addDouble acc0 0.5
                   in seq n1 (seq acc1 (selfLoop n1 acc1 (PairD (addDouble x 0.25) (subDouble y 0.25))))
            )

-- 6. Two-field product containing Double (RepDouble fields): CPR falls back to [LGc, LGc]
-- so StrictReturns whitelist is never violated across all 4 ABIs.
mkPairD :: Int -> Double -> PairD
mkPairD n x =
  if ltInt n 1
    then PairD x (addDouble x 1.0)
    else mkPairD (subInt n 1) (addDouble x 0.25)

-- 7. Round 2 P1-3 / R4 P2-2: Double-returning workers with strict let `let r = ... in seq r (seq n r)`
-- (self-recursive + mixed-arity mutual 3 <-> 9; boxed Double return in MLF source lowers via .ww/.ww.tail
-- while true LF64 RetDouble strict-let Core is directly verified on mlf.parts.* in NativePrepare Test 9).
-- Object-level machine tail edges are checked across 3 emitted targets per host in run.py (all 4 ABIs
-- combined across Darwin arm64 + Linux x86_64 hosts; single-run 4-ABI machine-edge coverage is in
-- NativePrepare Test 9), and 100k 2 MiB-stack execution runs on the host-linked binary.
rdStrictSelf :: Int -> Double -> Double
rdStrictSelf n acc =
  let acc0 = addDouble acc 0.0
   in seq
        acc0
        ( if ltInt 0 n
            then
              let n1 = subInt n 1
                  acc1 = addDouble acc0 0.25
                  r = rdStrictSelf n1 acc1
               in seq n1 (seq acc1 (seq r (seq n r)))
            else acc0
        )

rdStrictA3 :: Int -> Double -> Int -> Double
rdStrictA3 n acc tag =
  let acc0 = addDouble acc 0.0
   in seq
        acc0
        ( if ltInt 0 n
            then
              let n1 = subInt n 1
                  acc1 = addDouble acc0 0.5
                  r = rdStrictB9 n1 acc1 tag 1 2 3 4 5 6
               in seq n1 (seq acc1 (seq r (seq n r)))
            else addDouble acc0 (intToDouble tag)
        )

rdStrictB9 :: Int -> Double -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Double
rdStrictB9 n acc tag a b c d e f =
  let acc0 = addDouble acc 0.0
   in seq
        acc0
        ( if ltInt 0 n
            then
              let n1 = subInt n 1
                  acc1 = addDouble acc0 0.25
                  t1 = addInt tag (addInt a (subInt b c))
                  r = rdStrictA3 n1 acc1 t1
               in seq n1 (seq acc1 (seq t1 (seq r (seq n r))))
            else addDouble acc0 (intToDouble (addInt tag (addInt a (addInt b (addInt c (addInt d (addInt e f)))))))
        )

main :: IO ()
main =
  ioBind
    (getArg 0)
    ( \arg ->
        let n = readInt arg
            r1 = doubleToBits (gp7fp1 n 1 2 3 4 5 6 0.5)
            r2 = doubleToBits (nopad40 (if ltInt n 4 then n else 4) 1 2 3)
            r3 = case prodA5 n 1 2 3 4 of
              Pair2 x y -> addInt x y
            r4 = case sumA5 n 1 2 3 4 of
              LeftC x -> x
              RightC y -> y
            r5 = doubleToBits (selfLoop n 0.0 (PairD 1.0 2.0))
            r6 = case mkPairD (if ltInt n 10 then n else 10) 1.5 of
              PairD a b -> doubleToBits (addDouble a b)
            r7 = doubleToBits (rdStrictSelf n 0.5)
            r8 = doubleToBits (rdStrictA3 n 1.0 7)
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
    )
