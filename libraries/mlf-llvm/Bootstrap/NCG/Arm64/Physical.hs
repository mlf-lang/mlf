-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Arm64.Physical where

import MLF.Primitive

data A64Reg
  = X Int
  | W Int
  | D Int
  | SP
  | XZR
  | WZR
  | VInt Int
  | VW Int
  | VFloat Int

data Cond
  = CEQ
  | CNE
  | CHS
  | CLO
  | CMI
  | CPL
  | CVS
  | CVC
  | CHI
  | CLS
  | CGE
  | CLT
  | CGT
  | CLE

-- All offsets are in bytes. Labels occupy no space, AAddress is always
-- two words, every other instruction occupies one word. Integer forms
-- use X or W consistently. Bitfield immediates are (lsb, width).
data A64Inst
  = ALabel Int
  | AB Int
  | ACond Cond Int
  | ACBZ A64Reg Int
  | ACBNZ A64Reg Int
  | ATBZ A64Reg Int Int
  | ATBNZ A64Reg Int Int
  | ABL String
  | ABTail String
  | ABLR A64Reg
  | ABR A64Reg
  | ARet
  | ANop
  | ABrk Int
  | AAddress A64Reg String
  | AMov A64Reg A64Reg
  | AMovZ A64Reg Int Int
  | AMovN A64Reg Int Int
  | AMovK A64Reg Int Int
  | AAdd A64Reg A64Reg A64Reg
  | ASub A64Reg A64Reg A64Reg
  | AAddLSL A64Reg A64Reg A64Reg Int
  | AAdds A64Reg A64Reg A64Reg
  | ASubs A64Reg A64Reg A64Reg
  | AAddI A64Reg A64Reg Int
  | ASubI A64Reg A64Reg Int
  | AAddsI A64Reg A64Reg Int
  | ASubsI A64Reg A64Reg Int
  | AAnd A64Reg A64Reg A64Reg
  | AOrr A64Reg A64Reg A64Reg
  | AEor A64Reg A64Reg A64Reg
  | AAnds A64Reg A64Reg A64Reg
  | AAndI A64Reg A64Reg Int
  | AOrrI A64Reg A64Reg Int
  | AEorI A64Reg A64Reg Int
  | AAndsI A64Reg A64Reg Int
  | ACmp A64Reg A64Reg
  | ACmpI A64Reg Int
  | ACCmp A64Reg A64Reg Int Cond
  | ACSet A64Reg Cond
  | ACSel A64Reg A64Reg A64Reg Cond
  | AMul A64Reg A64Reg A64Reg
  | ASMulH A64Reg A64Reg A64Reg
  | AMSub A64Reg A64Reg A64Reg A64Reg
  | ASDiv A64Reg A64Reg A64Reg
  | AUDiv A64Reg A64Reg A64Reg
  | ALSL A64Reg A64Reg A64Reg
  | ALSR A64Reg A64Reg A64Reg
  | AASR A64Reg A64Reg A64Reg
  | ALSLI A64Reg A64Reg Int
  | ALSRI A64Reg A64Reg Int
  | AASRI A64Reg A64Reg Int
  | AUBFX A64Reg A64Reg Int Int
  | ASBFX A64Reg A64Reg Int Int
  | ACLZ A64Reg A64Reg
  | ARBIT A64Reg A64Reg
  | -- Memory width in bits, transfer register, base, byte offset.
    ALoad Int A64Reg A64Reg Int
  | AStore Int A64Reg A64Reg Int
  | -- Physical-only. The final register is an X index scaled by the width.
    ALoadIdx Int A64Reg A64Reg A64Reg
  | AStoreIdx Int A64Reg A64Reg A64Reg
  | ALdp A64Reg A64Reg A64Reg Int
  | AStp A64Reg A64Reg A64Reg Int
  | ALdpPost A64Reg A64Reg A64Reg Int
  | AStpPre A64Reg A64Reg A64Reg Int
  | AFMov A64Reg A64Reg
  | AFMovI A64Reg Int
  | AFAdd A64Reg A64Reg A64Reg
  | AFSub A64Reg A64Reg A64Reg
  | AFMul A64Reg A64Reg A64Reg
  | AFDiv A64Reg A64Reg A64Reg
  | AFNeg A64Reg A64Reg
  | AFCmp A64Reg A64Reg
  | AFSqrt A64Reg A64Reg
  | AFCSel A64Reg A64Reg A64Reg Cond
  | ACnt8 A64Reg A64Reg
  | AAddV8 A64Reg A64Reg
  | AUMov8 A64Reg A64Reg
  | ASCVTF A64Reg A64Reg
  | AFCVTZS A64Reg A64Reg
  | AREV A64Reg A64Reg

-- Invert VFPExpandImm for a binary64 value. The low 48 fraction
-- bits vanish and the inverted exponent bit chooses one of two ranges.
fpImm8 :: Int -> Int
fpImm8 n =
  let e = andInt (unsignedShiftRInt n 52) 2047
   in if andInt n (shiftLInt 1 48 - 1) == 0 && e >= 1020 && e <= 1027
        then unsignedShiftRInt n 63 * 128 + (if e < 1024 then 64 else 0) + andInt (unsignedShiftRInt n 48) 63
        else 0 - 1

instSize :: A64Inst -> Int
instSize i = case i of
  ALabel _ -> 0
  AAddress _ _ -> 8
  _ -> 4

logicalImmediate :: Int -> Int -> Bool
logicalImmediate width value = logicalBits width value >= 0

-- Return packed N:immr:imms, or -1 when no encoding exists. Reduce
-- repetitions to the shortest element and check for one cyclic run.
logicalBits :: Int -> Int -> Int
logicalBits width value =
  if width == 64
    then element 64 value
    else
      if width == 32 && value >= (0 - 2147483648) && value <= 4294967295
        then element 32 (andInt value 4294967295)
        else 0 - 1
  where
    element n word =
      let half = quotInt n 2
          low = andInt word (shiftLInt 1 half - 1)
          ones = popCountInt word
          previous = orInt (shiftLInt word 1) (unsignedShiftRInt word (n - 1))
          starts = andInt word (xorInt previous (0 - 1))
          rotation = andInt (0 - countTrailingZerosInt starts) (n - 1)
       in if ones == 0 || ones == n
            then 0 - 1
            else
              if n > 2 && low == unsignedShiftRInt word half
                then element half low
                else
                  if popCountInt starts /= 1
                    then 0 - 1
                    else (if n == 64 then 4096 else 0) + rotation * 64 + andInt (ones - 1 - 2 * n) 63
