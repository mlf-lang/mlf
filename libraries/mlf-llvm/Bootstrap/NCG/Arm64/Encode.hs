{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Arm64.Encode where

import Bootstrap.NCG.Arm64.Physical
import Bootstrap.Types
import MLF.Primitive

-- SP and ZR have the same encoding, but each instruction class only
-- accepts one of them. No input register is silently masked into range.
validGP :: Int -> Bool
validGP n = n >= 0 && n < 31 && n /= 18

gp :: A64Reg -> Bool
gp r = case r of
  X n -> validGP n
  W n -> validGP n
  XZR -> True
  WZR -> True
  _ -> False

fp :: A64Reg -> Bool
fp r = case r of
  D n -> n >= 0 && n <= 31
  _ -> False

base :: A64Reg -> Bool
base r = case r of
  X n -> validGP n
  SP -> True
  _ -> False

index :: A64Reg -> Int
index r = case r of
  X n -> n
  W n -> n
  D n -> n
  _ -> 31

width :: A64Reg -> Int
width r = case r of
  W _ -> 32
  WZR -> 32
  _ -> 64

sf :: A64Reg -> Int
sf r = if width r == 64 then 0x80000000 else 0

isStack :: A64Reg -> Bool
isStack r = case r of
  SP -> True
  _ -> False

addSource :: A64Reg -> Bool
addSource r = base r || (width r == 32 && gp r && index r /= 31)

condition :: Cond -> Int
condition c = case c of
  CEQ -> 0
  CNE -> 1
  CHS -> 2
  CLO -> 3
  CMI -> 4
  CPL -> 5
  CVS -> 6
  CVC -> 7
  CHI -> 8
  CLS -> 9
  CGE -> 10
  CLT -> 11
  CGT -> 12
  CLE -> 13

checked :: Bool -> String -> Int -> Either String Int
checked ok msg word = if ok then seq word (Right word) else Left msg

fields :: A64Reg -> A64Reg -> Int
fields d a = index d + 32 * index a

two :: Int -> A64Reg -> A64Reg -> Either String Int
two op d a =
  checked
    (gp d && gp a && width d == width a)
    "expected same-width general registers"
    (op + sf d + fields d a)

three :: Int -> A64Reg -> A64Reg -> A64Reg -> Either String Int
three op d a b =
  if gp b && width d == width b
    then two (op + index b * 65536) d a
    else Left "invalid integer operand or mixed register widths"

floatTwo :: Int -> A64Reg -> A64Reg -> Either String Int
floatTwo op d a =
  checked (fp d && fp a) "expected two D registers" (op + fields d a)

floatThree :: Int -> A64Reg -> A64Reg -> A64Reg -> Either String Int
floatThree op d a b =
  if fp b
    then floatTwo (op + index b * 65536) d a
    else Left "invalid floating-point operand"

wide :: Int -> A64Reg -> Int -> Int -> Either String Int
wide op d imm shift =
  checked
    (gp d && imm >= 0 && imm <= 65535 && shift >= 0 && shift < width d && remInt shift 16 == 0)
    "invalid wide move immediate, register or shift"
    (op + sf d + index d + imm * 32 + quotInt shift 16 * 0x200000)

addImm :: Int -> Bool -> A64Reg -> A64Reg -> Int -> Either String Int
addImm op flags d a n =
  let shifted = n >= 4096
      field = if shifted then 0x400000 + quotInt n 4096 * 1024 else n * 1024
      valid = n >= 0 && (n < 4096 || (n < 16777216 && remInt n 4096 == 0))
   in checked
        (valid && width d == width a && addSource a && (if flags then gp d else addSource d))
        "invalid add/sub immediate or SP/ZR operand"
        (op + sf d + fields d a + field)

logical :: Int -> Bool -> A64Reg -> A64Reg -> Int -> Either String Int
logical op flags d a n =
  let bits = logicalBits (width d) n
   in checked
        (bits >= 0 && width d == width a && gp a && (if flags then gp d else addSource d))
        "invalid logical immediate or SP/ZR operand"
        (op + sf d + fields d a + bits * 1024)

bitField :: Bool -> A64Reg -> A64Reg -> Int -> Int -> Either String Int
bitField signed d a rotate lastBit =
  let op = if signed then 0x13000000 else 0x53000000
      top = if width d == 64 then 0x400000 else 0
   in two (op + top + rotate * 65536 + lastBit * 1024) d a

extract :: Bool -> A64Reg -> A64Reg -> Int -> Int -> Either String Int
extract signed d a start len =
  if start < 0 || start >= width d || len <= 0 || len > width d - start
    then Left "invalid bit-field range"
    else bitField signed d a start (start + len - 1)

shiftedLeft :: A64Reg -> A64Reg -> Int -> Either String Int
shiftedLeft d a count =
  if count < 0 || count >= width d
    then Left "invalid left shift"
    else bitField False d a (andInt (0 - count) (width d - 1)) (width d - 1 - count)

-- Signed PC-relative branch fields are measured in instruction words.
branch :: Int -> Int -> Int -> Int -> Either String Int
branch op bits scale delta =
  let limit = shiftLInt 1 (bits + 1)
      mask = shiftLInt 1 bits - 1
   in checked
        (remInt delta 4 == 0 && delta >= (0 - limit) && delta < limit)
        "unaligned or out-of-range branch"
        (op + andInt (quotInt delta 4) mask * scale)

compareBranch :: Int -> A64Reg -> Int -> Either String Int
compareBranch op r delta =
  if gp r
    then branch (op + sf r + index r) 19 32 delta
    else Left "invalid compare-and-branch register"

testBranch :: Int -> A64Reg -> Int -> Int -> Either String Int
testBranch op r bit delta =
  if gp r && bit >= 0 && bit < width r
    then branch (op + index r + andInt bit 31 * 524288 + quotInt bit 32 * 2147483648) 14 32 delta
    else Left "invalid test-and-branch operand"

indirect :: Int -> A64Reg -> Either String Int
indirect op r = checked (gp r && width r == 64 && index r /= 31) "invalid branch target register" (op + index r * 32)

transfer :: Int -> A64Reg -> Bool
transfer bits r =
  if bits == 64
    then fp r || (gp r && width r == 64)
    else (bits == 32 || bits == 16 || bits == 8) && gp r && width r == 32

memoryOp :: Bool -> Int -> A64Reg -> A64Reg -> Int
memoryOp load bits r addr =
  let sizeField =
        if fp r
          then 0xfc000000
          else
            if bits == 64
              then 0xf8000000
              else if bits == 32 then 0xb8000000 else if bits == 16 then 0x78000000 else 0x38000000
   in sizeField + (if load then 0x400000 else 0) + fields r addr

-- Register offset, option=011 (LSL), S=1. Rn=31 names SP, Rm=31
-- names XZR. Keep the two classes distinct even at the encoding boundary.
indexed :: Bool -> Int -> A64Reg -> A64Reg -> A64Reg -> Either String Int
indexed load bits r addr ix =
  checked
    (transfer bits r && base addr && gp ix && width ix == 64)
    "invalid indexed load/store"
    (memoryOp load bits r addr + 0x207800 + index ix * 65536)

memory :: Bool -> Int -> A64Reg -> A64Reg -> Int -> Either String Int
memory load bits r addr off =
  let good = transfer bits r
      size = quotInt bits 8
      scaled = off >= 0 && off < size * 4096 && remInt off size == 0
      offset = if scaled then 0x1000000 + quotInt off size * 1024 else andInt off 511 * 4096
   in checked
        (good && base addr && (scaled || (off >= (0 - 256) && off <= 255)))
        "invalid load/store width, register or byte offset"
        (memoryOp load bits r addr + offset)

pair :: Int -> Bool -> Bool -> A64Reg -> A64Reg -> A64Reg -> Int -> Either String Int
pair op load writeback first second addr off =
  let valid =
        (fp first && fp second)
          || (gp first && gp second && width first == 64 && width second == 64)
      overlap = writeback && gp first && gp addr && (index first == index addr || index second == index addr)
   in checked
        ( valid
            && base addr
            && notBool overlap
            && (notBool load || index first /= index second)
            && off
            >= (0 - 512)
            && off
            <= 504
            && remInt off 8
            == 0
        )
        "invalid paired memory access"
        ( (if fp first then op - 0x3c000000 else op)
            + fields first addr
            + index second
            * 1024
            + andInt (quotInt off 8) 127
            * 32768
        )

notBool :: Bool -> Bool
notBool b = if b then False else True

zero :: A64Reg -> A64Reg
zero r = if width r == 64 then XZR else WZR

-- The layout pass resolves local labels. External branches and address
-- materialization carry zero immediates for Mach-O relocation.
encode :: A64Inst -> Int -> Either String Int
encode instruction delta = case instruction of
  ALabel _ -> Left "label is not an instruction"
  AB _ -> branch 0x14000000 26 1 delta
  ACond c _ -> branch (0x54000000 + condition c) 19 32 delta
  ACBZ r _ -> compareBranch 0x34000000 r delta
  ACBNZ r _ -> compareBranch 0x35000000 r delta
  ATBZ r bit _ -> testBranch 0x36000000 r bit delta
  ATBNZ r bit _ -> testBranch 0x37000000 r bit delta
  ABL _ -> Right 0x94000000
  ABTail _ -> Right 0x14000000
  ABLR r -> indirect 0xd63f0000 r
  ABR r -> indirect 0xd61f0000 r
  ARet -> Right 0xd65f03c0
  ANop -> Right 0xd503201f
  ABrk n -> checked (n >= 0 && n < 65536) "BRK immediate out of range" (0xd4200000 + n * 32)
  AAddress d _ -> checked (gp d && width d == 64 && index d /= 31) "invalid address register" (0x90000000 + index d)
  AMov d a ->
    if isStack d || isStack a
      then addImm 0x11000000 False d a 0
      else three 0x2a000000 d (zero d) a
  AMovZ d imm bits -> wide 0x52800000 d imm bits
  AMovN d imm bits -> wide 0x12800000 d imm bits
  AMovK d imm bits -> wide 0x72800000 d imm bits
  AAdd d a b -> three 0x0b000000 d a b
  AAddLSL d a b n ->
    if n >= 0 && n < width d
      then three (0x0b000000 + 1024 * n) d a b
      else Left "invalid shifted add amount"
  ASub d a b -> three 0x4b000000 d a b
  AAdds d a b -> three 0x2b000000 d a b
  ASubs d a b -> three 0x6b000000 d a b
  AAddI d a n -> addImm 0x11000000 False d a n
  ASubI d a n -> addImm 0x51000000 False d a n
  AAddsI d a n -> addImm 0x31000000 True d a n
  ASubsI d a n -> addImm 0x71000000 True d a n
  AAnd d a b -> three 0x0a000000 d a b
  AOrr d a b -> three 0x2a000000 d a b
  AEor d a b -> three 0x4a000000 d a b
  AAnds d a b -> three 0x6a000000 d a b
  AAndI d a n -> logical 0x12000000 False d a n
  AOrrI d a n -> logical 0x32000000 False d a n
  AEorI d a n -> logical 0x52000000 False d a n
  AAndsI d a n -> logical 0x72000000 True d a n
  ACmp a b -> three 0x6b000000 (zero a) a b
  ACCmp a b nzcv c ->
    checked
      (gp a && gp b && width a == width b && nzcv >= 0 && nzcv < 16)
      "invalid conditional compare"
      (0x7a400000 + sf a + index b * 65536 + condition c * 4096 + index a * 32 + nzcv)
  ACmpI a n -> addImm 0x71000000 True (zero a) a n
  ACSet d c -> three (0x1a800400 + xorInt (condition c) 1 * 4096) d (zero d) (zero d)
  ACSel d a b c -> three (0x1a800000 + condition c * 4096) d a b
  AMul d a b -> three 0x1b007c00 d a b
  ASMulH d a b -> if width d == 64 then three 0x1b407c00 d a b else Left "SMULH requires X registers"
  AMSub d a b c -> if gp c && width d == width c then three (0x1b008000 + index c * 1024) d a b else Left "invalid MSUB accumulator"
  ASDiv d a b -> three 0x1ac00c00 d a b
  AUDiv d a b -> three 0x1ac00800 d a b
  ALSL d a b -> three 0x1ac02000 d a b
  ALSR d a b -> three 0x1ac02400 d a b
  AASR d a b -> three 0x1ac02800 d a b
  ALSLI d a n -> shiftedLeft d a n
  ALSRI d a n -> extract False d a n (width d - n)
  AASRI d a n -> extract True d a n (width d - n)
  AUBFX d a start bits -> extract False d a start bits
  ASBFX d a start bits -> extract True d a start bits
  ACLZ d a -> two 0x5ac01000 d a
  ARBIT d a -> two 0x5ac00000 d a
  AREV d a -> two (if width d == 64 then 0x5ac00c00 else 0x5ac00800) d a
  ALoadIdx bits r addr ix -> indexed True bits r addr ix
  AStoreIdx bits r addr ix -> indexed False bits r addr ix
  ALoad bits r addr off -> memory True bits r addr off
  AStore bits r addr off -> memory False bits r addr off
  ALdp a b addr off -> pair 0xa9400000 True False a b addr off
  AStp a b addr off -> pair 0xa9000000 False False a b addr off
  ALdpPost a b addr off -> pair 0xa8c00000 True True a b addr off
  AStpPre a b addr off -> pair 0xa9800000 False True a b addr off
  AFMovI d n -> checked (fp d && n >= 0 && n < 256) "invalid FMOV immediate" (0x1e601000 + n * 8192 + index d)
  AFMov d a ->
    if fp d && gp a && width a == 64
      then Right (0x9e670000 + fields d a)
      else
        if gp d && width d == 64 && fp a
          then Right (0x9e660000 + fields d a)
          else floatTwo 0x1e604000 d a
  AFAdd d a b -> floatThree 0x1e602800 d a b
  AFSub d a b -> floatThree 0x1e603800 d a b
  AFMul d a b -> floatThree 0x1e600800 d a b
  AFDiv d a b -> floatThree 0x1e601800 d a b
  AFNeg d a -> floatTwo 0x1e614000 d a
  AFSqrt d a -> floatTwo 0x1e61c000 d a
  AFCmp a b -> checked (fp a && fp b) "FCMP requires D registers" (0x1e602000 + index a * 32 + index b * 65536)
  AFCSel d a b c -> floatThree (0x1e600c00 + condition c * 4096) d a b
  ASCVTF d a -> checked (fp d && gp a) "invalid SCVTF registers" (0x1e620000 + sf a + fields d a)
  AFCVTZS d a -> checked (gp d && fp a) "invalid FCVTZS registers" (0x1e780000 + sf d + fields d a)
  ACnt8 d a -> floatTwo 0x0e205800 d a
  AAddV8 d a -> floatTwo 0x0e31b800 d a
  AUMov8 d a -> checked (gp d && width d == 32 && fp a) "UMOV.B requires W and D" (0x0e013c00 + fields d a)
