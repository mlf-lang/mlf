-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.Encode where

import Bootstrap.NCG.X86_64.Physical
import Bootstrap.Types
import MLF.Primitive

-- Encoded instruction bytes packed into two 48-bit nonnegative tagged
-- integers (lo holds bytes 0..5, hi holds bytes 6..11). Every valid
-- X64Inst is 1..12 bytes, so no heap list cell is allocated per byte.
data Encoded = Encoded !Int !Int !Int

emptyEncoded :: Encoded
emptyEncoded = Encoded 0 0 0

pushByte :: Encoded -> Int -> Encoded
pushByte (Encoded len lo hi) b =
  let byte = andInt b 255
   in if len < 6
        then
          let nextLo = orInt lo (shiftLInt byte (len * 8))
           in seq nextLo (Encoded (len + 1) nextLo hi)
        else
          let nextHi = orInt hi (shiftLInt byte ((len - 6) * 8))
           in seq nextHi (Encoded (len + 1) lo nextHi)

push2 :: Encoded -> Int -> Int -> Encoded
push2 (Encoded len lo hi) a b =
  let b0 = andInt a 255
      b1 = andInt b 255
      pair = orInt b0 (shiftLInt b1 8)
   in if len <= 4
        then
          let nextLo = orInt lo (shiftLInt pair (len * 8))
           in seq nextLo (Encoded (len + 2) nextLo hi)
        else
          if len == 5
            then
              let nextLo = orInt lo (shiftLInt b0 40)
               in seq nextLo (Encoded 7 nextLo b1)
            else
              let nextHi = orInt hi (shiftLInt pair ((len - 6) * 8))
               in seq nextHi (Encoded (len + 2) lo nextHi)

push3 :: Encoded -> Int -> Int -> Int -> Encoded
push3 (Encoded len lo hi) a b c =
  let b0 = andInt a 255
      b1 = andInt b 255
      b2 = andInt c 255
      tri = orInt b0 (orInt (shiftLInt b1 8) (shiftLInt b2 16))
   in if len <= 3
        then
          let nextLo = orInt lo (shiftLInt tri (len * 8))
           in seq nextLo (Encoded (len + 3) nextLo hi)
        else
          if len == 4
            then
              let nextLo = orInt lo (shiftLInt (orInt b0 (shiftLInt b1 8)) 32)
               in seq nextLo (Encoded 7 nextLo b2)
            else
              if len == 5
                then
                  let nextLo = orInt lo (shiftLInt b0 40)
                      nextHi = orInt b1 (shiftLInt b2 8)
                   in seq nextLo (seq nextHi (Encoded 8 nextLo nextHi))
                else
                  let nextHi = orInt hi (shiftLInt tri ((len - 6) * 8))
                   in seq nextHi (Encoded (len + 3) lo nextHi)

pushLE16 :: Encoded -> Int -> Encoded
pushLE16 acc v =
  push2 acc (andInt v 255) (andInt (unsignedShiftRInt v 8) 255)

pushLE32 :: Encoded -> Int -> Encoded
pushLE32 (Encoded len lo hi) v =
  let v32 = andInt v 4294967295
   in if len <= 2
        then
          let nextLo = orInt lo (shiftLInt v32 (len * 8))
           in seq nextLo (Encoded (len + 4) nextLo hi)
        else
          if len >= 6
            then
              let nextHi = orInt hi (shiftLInt v32 ((len - 6) * 8))
               in seq nextHi (Encoded (len + 4) lo nextHi)
            else
              if len == 3
                then
                  let nextLo = orInt lo (shiftLInt (andInt v32 16777215) 24)
                      nextHi = unsignedShiftRInt v32 24
                   in seq nextLo (seq nextHi (Encoded 7 nextLo nextHi))
                else
                  if len == 4
                    then
                      let nextLo = orInt lo (shiftLInt (andInt v32 65535) 32)
                          nextHi = unsignedShiftRInt v32 16
                       in seq nextLo (seq nextHi (Encoded 8 nextLo nextHi))
                    else
                      let nextLo = orInt lo (shiftLInt (andInt v32 255) 40)
                          nextHi = unsignedShiftRInt v32 8
                       in seq nextLo (seq nextHi (Encoded 9 nextLo nextHi))

pushLE64 :: Encoded -> Int -> Encoded
pushLE64 acc v =
  pushLE32 (pushLE32 acc v) (unsignedShiftRInt v 32)

encodedLen :: Encoded -> Int
encodedLen (Encoded len _ _) = len

encodedByteAt :: Encoded -> Int -> Int
encodedByteAt (Encoded _ lo hi) idx =
  if idx < 6
    then andInt (unsignedShiftRInt lo (idx * 8)) 255
    else andInt (unsignedShiftRInt hi ((idx - 6) * 8)) 255

encodedToBytes :: Encoded -> [Int]
encodedToBytes enc@(Encoded len _ _) =
  let walk i acc =
        if i < 0
          then acc
          else
            let b = encodedByteAt enc i
             in seq b (walk (i - 1) (b : acc))
   in walk (len - 1) []

validPhys :: Int -> Bool
validPhys n = n >= 0 && n <= 15

isR :: X64Reg -> Bool
isR r = case r of
  R n -> validPhys n
  _ -> False

isE :: X64Reg -> Bool
isE r = case r of
  E n -> validPhys n
  _ -> False

isGP :: X64Reg -> Bool
isGP r = isR r || isE r

isFP :: X64Reg -> Bool
isFP r = case r of
  XMM n -> validPhys n
  _ -> False

sameGP :: X64Reg -> X64Reg -> Bool
sameGP a b = (isR a && isR b) || (isE a && isE b)

widthGP :: X64Reg -> Int
widthGP r = case r of
  R _ -> 64
  _ -> 32

validImmFor :: X64Reg -> Int -> Bool
validImmFor r imm = if isR r then fitsImm32 imm else fitsU32OrI32 imm

condCode :: Cond -> Int
condCode c = case c of
  CO -> 0
  CNO -> 1
  CB -> 2
  CAE -> 3
  CE -> 4
  CNE -> 5
  CBE -> 6
  CA -> 7
  CS -> 8
  CNS -> 9
  CP -> 10
  CNP -> 11
  CL -> 12
  CGE -> 13
  CLE -> 14
  CG -> 15

modRM :: Int -> Int -> Int -> Int
modRM md reg rm = shiftLInt md 6 + shiftLInt (andInt reg 7) 3 + andInt rm 7

rexByte :: Bool -> Int -> Int -> Int -> Bool -> Int
rexByte wide reg idx rm force =
  let w = if wide then 8 else 0
      r = if reg >= 8 then 4 else 0
      x = if idx >= 8 then 2 else 0
      b = if rm >= 8 then 1 else 0
      bits = w + r + x + b
   in if bits /= 0 || force then 0x40 + bits else 0

emitRex :: Bool -> Int -> Int -> Int -> Bool -> Encoded -> Encoded
emitRex wide reg idx rm force acc =
  let rex = rexByte wide reg idx rm force
   in if rex /= 0 then pushByte acc rex else acc

emitMem :: Int -> Int -> Int -> Encoded -> Encoded
emitMem reg base disp acc =
  let bLo = andInt base 7
      sib b = if bLo == 4 then pushByte b 0x24 else b
   in if disp == 0 && bLo /= 5
        then sib (pushByte acc (modRM 0 reg bLo))
        else
          if fitsImm8 disp
            then pushByte (sib (pushByte acc (modRM 1 reg bLo))) disp
            else pushLE32 (sib (pushByte acc (modRM 2 reg bLo))) disp

scaleBits :: Int -> Int
scaleBits s =
  if s == 1
    then 0
    else if s == 2 then 1 else if s == 4 then 2 else if s == 8 then 3 else 0 - 1

emitIdxMem :: Int -> Int -> Int -> Int -> Int -> Encoded -> Encoded
emitIdxMem reg base idx ss disp acc =
  let bLo = andInt base 7
      iLo = andInt idx 7
      sib = shiftLInt ss 6 + shiftLInt iLo 3 + bLo
   in if disp == 0 && bLo /= 5
        then push2 acc (modRM 0 reg 4) sib
        else
          if fitsImm8 disp
            then push3 acc (modRM 1 reg 4) sib disp
            else pushLE32 (push2 acc (modRM 2 reg 4) sib) disp

-- Single-shot bit-packed Encoded builders (0 intermediate Encoded cells).
enc1 :: Int -> Encoded
enc1 a = Encoded 1 (andInt a 255) 0

enc2 :: Int -> Int -> Encoded
enc2 a b =
  let lo = orInt (andInt a 255) (shiftLInt (andInt b 255) 8)
   in seq lo (Encoded 2 lo 0)

enc3 :: Int -> Int -> Int -> Encoded
enc3 a b c =
  let lo = orInt (andInt a 255) (orInt (shiftLInt (andInt b 255) 8) (shiftLInt (andInt c 255) 16))
   in seq lo (Encoded 3 lo 0)

enc4 :: Int -> Int -> Int -> Int -> Encoded
enc4 a b c d =
  let lo =
        orInt
          (andInt a 255)
          (orInt (shiftLInt (andInt b 255) 8) (orInt (shiftLInt (andInt c 255) 16) (shiftLInt (andInt d 255) 24)))
   in seq lo (Encoded 4 lo 0)

enc5 :: Int -> Int -> Int -> Int -> Int -> Encoded
enc5 a b c d e =
  let lo =
        orInt
          (andInt a 255)
          ( orInt
              (shiftLInt (andInt b 255) 8)
              (orInt (shiftLInt (andInt c 255) 16) (orInt (shiftLInt (andInt d 255) 24) (shiftLInt (andInt e 255) 32)))
          )
   in seq lo (Encoded 5 lo 0)

encRex1 :: Int -> Int -> Encoded
encRex1 rex b0 = if rex == 0 then enc1 b0 else enc2 rex b0

encRex2 :: Int -> Int -> Int -> Encoded
encRex2 rex b0 b1 = if rex == 0 then enc2 b0 b1 else enc3 rex b0 b1

encRex3 :: Int -> Int -> Int -> Int -> Encoded
encRex3 rex b0 b1 b2 = if rex == 0 then enc3 b0 b1 b2 else enc4 rex b0 b1 b2

encPreRex3 :: Int -> Int -> Int -> Int -> Int -> Encoded
encPreRex3 pre rex b0 b1 b2 = if rex == 0 then enc4 pre b0 b1 b2 else enc5 pre rex b0 b1 b2

-- Append tailLen (1..6) packed little-endian bytes onto preLen (1..4) bytes.
packTail :: Int -> Int -> Int -> Int -> Encoded
packTail preLen preLo tailLen tailVal =
  let total = preLen + tailLen
   in if total <= 6
        then
          let lo = orInt preLo (shiftLInt tailVal (preLen * 8))
           in seq lo (Encoded total lo 0)
        else
          let loShift = (6 - preLen) * 8
              loMask = shiftLInt 1 loShift - 1
              lo = orInt preLo (shiftLInt (andInt tailVal loMask) (preLen * 8))
              hi = unsignedShiftRInt tailVal loShift
           in seq lo (seq hi (Encoded total lo hi))

encRex1LE32 :: Int -> Int -> Int -> Encoded
encRex1LE32 rex b0 imm =
  let v32 = andInt imm 4294967295
   in if rex == 0
        then
          let lo = orInt (andInt b0 255) (shiftLInt v32 8)
           in seq lo (Encoded 5 lo 0)
        else
          let lo = orInt rex (orInt (shiftLInt (andInt b0 255) 8) (shiftLInt v32 16))
           in seq lo (Encoded 6 lo 0)

encRex2LE32 :: Int -> Int -> Int -> Int -> Encoded
encRex2LE32 rex b0 b1 imm =
  let v32 = andInt imm 4294967295
   in if rex == 0
        then
          let lo = orInt (andInt b0 255) (orInt (shiftLInt (andInt b1 255) 8) (shiftLInt v32 16))
           in seq lo (Encoded 6 lo 0)
        else
          let pre = orInt rex (orInt (shiftLInt (andInt b0 255) 8) (shiftLInt (andInt b1 255) 16))
              lo = orInt pre (shiftLInt (andInt v32 16777215) 24)
              hi = unsignedShiftRInt v32 24
           in seq lo (seq hi (Encoded 7 lo hi))

encMemPacked :: Int -> Int -> Int -> Int -> Int -> Encoded
encMemPacked preLen preLo reg base disp =
  let bLo = andInt base 7
      hasSib = bLo == 4
   in if disp == 0 && bLo /= 5
        then
          let mrm = modRM 0 reg bLo
           in if hasSib
                then packTail preLen preLo 2 (orInt mrm 0x2400)
                else packTail preLen preLo 1 mrm
        else
          if fitsImm8 disp
            then
              let mrm = modRM 1 reg bLo
                  d8 = andInt disp 255
               in if hasSib
                    then packTail preLen preLo 3 (orInt mrm (orInt 0x2400 (shiftLInt d8 16)))
                    else packTail preLen preLo 2 (orInt mrm (shiftLInt d8 8))
            else
              let mrm = modRM 2 reg bLo
                  v32 = andInt disp 4294967295
               in if hasSib
                    then packTail preLen preLo 6 (orInt mrm (orInt 0x2400 (shiftLInt v32 16)))
                    else packTail preLen preLo 5 (orInt mrm (shiftLInt v32 8))

encIdxMemPacked :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Encoded
encIdxMemPacked rex op reg base idx ss disp =
  let preLen = if rex == 0 then 1 else 2
      preLo = if rex == 0 then op else orInt rex (shiftLInt op 8)
   in idxTailPacked preLen preLo reg base idx ss disp

idxTailPacked :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Encoded
idxTailPacked preLen preLo reg base idx ss disp =
  let bLo = andInt base 7
      iLo = andInt idx 7
      sib = shiftLInt ss 6 + shiftLInt iLo 3 + bLo
   in if disp == 0 && bLo /= 5
        then packTail preLen preLo 2 (orInt (modRM 0 reg 4) (shiftLInt sib 8))
        else
          if fitsImm8 disp
            then packTail preLen preLo 3 (orInt (modRM 1 reg 4) (orInt (shiftLInt sib 8) (shiftLInt (andInt disp 255) 16)))
            else packTail preLen preLo 6 (orInt (modRM 2 reg 4) (orInt (shiftLInt sib 8) (shiftLInt (andInt disp 4294967295) 16)))

encRexOpMem :: Int -> Int -> Int -> Int -> Int -> Encoded
encRexOpMem rex op reg base disp =
  if rex == 0
    then encMemPacked 1 op reg base disp
    else encMemPacked 2 (orInt rex (shiftLInt op 8)) reg base disp

encRexOp2Mem :: Int -> Int -> Int -> Int -> Int -> Int -> Encoded
encRexOp2Mem rex op1 op2 reg base disp =
  if rex == 0
    then encMemPacked 2 (orInt op1 (shiftLInt op2 8)) reg base disp
    else encMemPacked 3 (orInt rex (orInt (shiftLInt op1 8) (shiftLInt op2 16))) reg base disp

encPreRexOpMem :: Int -> Int -> Int -> Int -> Int -> Int -> Encoded
encPreRexOpMem pre rex op reg base disp =
  if rex == 0
    then encMemPacked 2 (orInt pre (shiftLInt op 8)) reg base disp
    else encMemPacked 3 (orInt pre (orInt (shiftLInt rex 8) (shiftLInt op 16))) reg base disp

encPreRexOp2Mem :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Encoded
encPreRexOp2Mem pre rex op1 op2 reg base disp =
  if rex == 0
    then encMemPacked 3 (orInt pre (orInt (shiftLInt op1 8) (shiftLInt op2 16))) reg base disp
    else encMemPacked 4 (orInt pre (orInt (shiftLInt rex 8) (orInt (shiftLInt op1 16) (shiftLInt op2 24)))) reg base disp

encRet :: Either String Encoded
encRet = Right (Encoded 1 0xc3 0)

encNop :: Either String Encoded
encNop = Right (Encoded 1 0x90 0)

encUd2 :: Either String Encoded
encUd2 = Right (Encoded 2 0x0b0f 0)

encCqo :: Either String Encoded
encCqo = Right (Encoded 2 0x9948 0)

encCdq :: Either String Encoded
encCdq = Right (Encoded 1 0x99 0)

encCallRel0 :: Either String Encoded
encCallRel0 = Right (Encoded 5 0xe8 0)

encJmpRel0 :: Either String Encoded
encJmpRel0 = Right (Encoded 5 0xe9 0)

checked :: Bool -> String -> Encoded -> Either String Encoded
checked ok msg enc = if ok then seq enc (Right enc) else Left msg

-- ALU r/m, r (dst in rm, src in reg).
aluRR :: Int -> X64Reg -> X64Reg -> Either String Encoded
aluRR op d s =
  let dn = regIndex d
      sn = regIndex s
   in checked
        (sameGP d s)
        "expected same-width general registers"
        (encRex2 (rexByte (isR d) sn 0 dn False) op (modRM 3 sn dn))

-- 64-bit ALU between register `r` (ModRM.reg) and `[base + disp]` (ModRM.rm).
aluRM64 :: Int -> String -> X64Reg -> X64Reg -> Int -> Either String Encoded
aluRM64 op msg r base disp =
  let rn = regIndex r
      bn = regIndex base
   in checked
        (isR r && isR base && fitsImm32 disp)
        msg
        (encRexOpMem (rexByte True rn 0 bn False) op rn bn disp)

-- ALU r/m, imm8/imm32 (dst in rm, opcode extension in reg).
aluRI :: Int -> X64Reg -> Int -> Either String Encoded
aluRI ext d imm =
  let dn = regIndex d
      rex = rexByte (isR d) 0 0 dn False
      body =
        if fitsImm8 imm
          then encRex3 rex 0x83 (modRM 3 ext dn) imm
          else encRex2LE32 rex 0x81 (modRM 3 ext dn) imm
   in checked (isGP d && validImmFor d imm) "invalid ALU register or immediate" body

-- Two-byte 0F xx /r with dst in reg, src in rm.
op0FRR :: Int -> X64Reg -> X64Reg -> Either String Encoded
op0FRR op2 d s =
  let dn = regIndex d
      sn = regIndex s
   in checked
        (sameGP d s)
        "expected same-width general registers"
        (encRex3 (rexByte (isR d) dn 0 sn False) 0x0f op2 (modRM 3 dn sn))

unaryF7 :: Int -> X64Reg -> Either String Encoded
unaryF7 ext r =
  let rn = regIndex r
   in checked
        (isGP r)
        "expected general register"
        (encRex2 (rexByte (isR r) 0 0 rn False) 0xf7 (modRM 3 ext rn))

shiftImm :: Int -> X64Reg -> Int -> Either String Encoded
shiftImm ext r n =
  let rn = regIndex r
      w = widthGP r
   in checked
        (isGP r && n >= 0 && n < w)
        "invalid shift register or count"
        (encRex3 (rexByte (isR r) 0 0 rn False) 0xc1 (modRM 3 ext rn) n)

shiftCL :: Int -> X64Reg -> Either String Encoded
shiftCL ext r =
  let rn = regIndex r
   in checked
        (isGP r)
        "expected general register for CL shift"
        (encRex2 (rexByte (isR r) 0 0 rn False) 0xd3 (modRM 3 ext rn))

sseRR :: Int -> Int -> X64Reg -> X64Reg -> Either String Encoded
sseRR prefix op2 d s =
  let dn = regIndex d
      sn = regIndex s
      rex = rexByte False dn 0 sn False
   in checked (isFP d && isFP s) "expected two XMM registers" (encPreRex3 prefix rex 0x0f op2 (modRM 3 dn sn))

sseRM :: Int -> Int -> X64Reg -> X64Reg -> Int -> Either String Encoded
sseRM prefix op2 d base disp =
  let dn = regIndex d
      bn = regIndex base
      rex = rexByte False dn 0 bn False
   in checked (isFP d && isR base && fitsImm32 disp) "invalid SSE memory operand" (encPreRexOp2Mem prefix rex 0x0f op2 dn bn disp)

ripRel :: Int -> X64Reg -> String -> Either String Encoded
ripRel op d sym =
  let dn = regIndex d
      rex = rexByte True dn 0 0 False
      lo = orInt rex (orInt (shiftLInt op 8) (shiftLInt (modRM 0 dn 5) 16))
   in checked
        (isR d && dn /= 4 && stringLength sym > 0)
        "invalid RIP-relative register or symbol"
        (seq lo (Encoded 7 lo 0))

extendReg :: Int -> Bool -> X64Reg -> X64Reg -> Either String Encoded
extendReg op2 byteSrc d s =
  let dn = regIndex d
      sn = regIndex s
      force = byteSrc && sn >= 4 && sn <= 7
   in checked
        (isGP d && isE s)
        "invalid sign/zero-extend registers"
        (encRex3 (rexByte (isR d) dn 0 sn force) 0x0f op2 (modRM 3 dn sn))

-- Natural-scale GP and MOVSD transfers. REX.X distinguishes R12 from the no-index
-- sentinel. idxTailPacked supplies the required zero disp8 for RBP/R13.
encodeIndexed :: Bool -> Int -> X64Reg -> X64Reg -> X64Reg -> Either String Encoded
encodeIndexed load bits r base idx =
  let rn = regIndex r
      bn = regIndex base
      ix = regIndex idx
      ss = scaleBits (quotInt bits 8)
      valid = if bits == 64 then isR r || isFP r else (bits == 8 || bits == 16 || bits == 32) && isE r
      force = if load then False else bits == 8 && rn >= 4 && rn <= 7
      rex = rexByte (isR r) rn ix bn force
      prefix = if rex == 0 then 0 else 1
      bytes n op = idxTailPacked n op rn bn ix ss 0
      single op = encIdxMemPacked rex op rn bn ix ss 0
      gp =
        if load
          then if bits >= 32 then single 0x8b else bytes (2 + prefix) (orInt rex (shiftLInt (if bits == 8 then 0xb60f else 0xb70f) (prefix * 8)))
          else
            if bits == 16
              then bytes (2 + prefix) (0x66 + rex * 256 + shiftLInt 0x89 ((prefix + 1) * 8))
              else single (if bits == 8 then 0x88 else 0x89)
      -- F2 precedes the optional REX.RXB byte. MOVSD never needs REX.W.
      emit =
        if isFP r
          then bytes (3 + prefix) (0xf2 + rex * 256 + shiftLInt (if load then 0x100f else 0x110f) ((prefix + 1) * 8))
          else gp
   in checked (valid && isR base && isR idx && ix /= 4) "invalid scaled memory operand" emit

encodeLoad :: Int -> X64Reg -> X64Reg -> Int -> Either String Encoded
encodeLoad bits d base disp =
  let dn = regIndex d
      bn = regIndex base
      okBase = isR base && fitsImm32 disp
   in if bits == 64 && isR d
        then checked okBase "invalid 64-bit load base or displacement" (encRexOpMem (rexByte True dn 0 bn False) 0x8b dn bn disp)
        else
          if bits == 64 && isFP d
            then sseRM 0xf2 0x10 d base disp
            else
              if bits == 32 && isE d
                then checked okBase "invalid 32-bit load base or displacement" (encRexOpMem (rexByte False dn 0 bn False) 0x8b dn bn disp)
                else
                  if bits == 16 && isE d
                    then checked okBase "invalid 16-bit load base or displacement" (encRexOp2Mem (rexByte False dn 0 bn False) 0x0f 0xb7 dn bn disp)
                    else
                      if bits == 8 && isE d
                        then checked okBase "invalid 8-bit load base or displacement" (encRexOp2Mem (rexByte False dn 0 bn False) 0x0f 0xb6 dn bn disp)
                        else Left "invalid load width or destination register"

encodeStore :: Int -> X64Reg -> X64Reg -> Int -> Either String Encoded
encodeStore bits s base disp =
  let sn = regIndex s
      bn = regIndex base
      okBase = isR base && fitsImm32 disp
   in if bits == 64 && isR s
        then checked okBase "invalid 64-bit store base or displacement" (encRexOpMem (rexByte True sn 0 bn False) 0x89 sn bn disp)
        else
          if bits == 64 && isFP s
            then sseRM 0xf2 0x11 s base disp
            else
              if bits == 32 && isE s
                then checked okBase "invalid 32-bit store base or displacement" (encRexOpMem (rexByte False sn 0 bn False) 0x89 sn bn disp)
                else
                  if bits == 16 && isE s
                    then
                      checked
                        okBase
                        "invalid 16-bit store base or displacement"
                        (encPreRexOpMem 0x66 (rexByte False sn 0 bn False) 0x89 sn bn disp)
                    else
                      if bits == 8 && isE s
                        then
                          let force = sn >= 4 && sn <= 7
                           in checked
                                okBase
                                "invalid 8-bit store base or displacement"
                                (encRexOpMem (rexByte False sn 0 bn force) 0x88 sn bn disp)
                        else Left "invalid store width or source register"

encodeStoreImm :: Int -> X64Reg -> Int -> Int -> Either String Encoded
encodeStoreImm bits base disp imm =
  let bn = regIndex base
      okBase = isR base && fitsImm32 disp
   in if bits == 64
        then
          checked
            (okBase && fitsImm32 imm)
            "invalid 64-bit immediate store"
            (pushLE32 (encRexOpMem (rexByte True 0 0 bn False) 0xc7 0 bn disp) imm)
        else
          if bits == 32
            then
              checked
                (okBase && fitsU32OrI32 imm)
                "invalid 32-bit immediate store"
                (pushLE32 (encRexOpMem (rexByte False 0 0 bn False) 0xc7 0 bn disp) imm)
            else
              if bits == 16
                then
                  checked
                    (okBase && fitsU16OrI16 imm)
                    "invalid 16-bit immediate store"
                    (pushLE16 (encPreRexOpMem 0x66 (rexByte False 0 0 bn False) 0xc7 0 bn disp) imm)
                else
                  if bits == 8
                    then
                      checked
                        (okBase && fitsU8OrI8 imm)
                        "invalid 8-bit immediate store"
                        (pushByte (encRexOpMem (rexByte False 0 0 bn False) 0xc6 0 bn disp) imm)
                    else Left "invalid immediate store width"

-- A short branch always measures its displacement from the end of its
-- two-byte encoding. Check the final distance even after layout.
encodeShort :: X64Inst -> Int -> Either String Encoded
encodeShort instruction delta =
  let emit opcode = checked (fitsImm8 delta) "short jump displacement out of range" (enc2 opcode delta)
   in case instruction of
        XJmp _ -> emit 0xeb
        XJcc c _ -> emit (0x70 + condCode c)
        _ -> Left "expected a local branch"

-- Encode a single physical x86-64-v2 instruction. For local branches,
-- delta is targetPC - (instPC + instSize). External calls/jumps/RIP
-- materializations emit zero displacements for object relocations.
encode :: X64Inst -> Int -> Either String Encoded
encode instruction delta = case instruction of
  XLabel _ -> Left "label is not an instruction"
  XJmp _ ->
    let lo = orInt 0xe9 (shiftLInt (andInt delta 4294967295) 8)
     in checked (fitsImm32 delta) "local jump displacement out of range" (seq lo (Encoded 5 lo 0))
  XJcc c _ ->
    let lo = orInt 0x0f (orInt (shiftLInt (0x80 + condCode c) 8) (shiftLInt (andInt delta 4294967295) 16))
     in checked (fitsImm32 delta) "conditional jump displacement out of range" (seq lo (Encoded 6 lo 0))
  XCallSym sym -> if stringLength sym > 0 then encCallRel0 else Left "empty call target symbol"
  XJmpSym sym -> if stringLength sym > 0 then encJmpRel0 else Left "empty tail jump symbol"
  XCallReg r ->
    let rn = regIndex r
     in checked (isR r && rn /= 4) "invalid indirect call register" (encRex2 (rexByte False 0 0 rn False) 0xff (modRM 3 2 rn))
  XJmpReg r ->
    let rn = regIndex r
     in checked (isR r && rn /= 4) "invalid indirect jump register" (encRex2 (rexByte False 0 0 rn False) 0xff (modRM 3 4 rn))
  XRet -> encRet
  XNop -> encNop
  XUd2 -> encUd2
  XLeaSym d sym -> ripRel 0x8d d sym
  XLoadGotSym d sym -> ripRel 0x8b d sym
  XLea d base disp ->
    let dn = regIndex d
        bn = regIndex base
     in checked
          (isR d && isR base && fitsImm32 disp)
          "invalid LEA operand or displacement"
          (encRexOpMem (rexByte True dn 0 bn False) 0x8d dn bn disp)
  XLeaIdx d base idx scale disp ->
    let dn = regIndex d
        bn = regIndex base
        ix = regIndex idx
        ss = scaleBits scale
     in checked
          (isR d && isR base && isR idx && ix /= 4 && ss >= 0 && fitsImm32 disp)
          "invalid indexed LEA operand, scale or displacement"
          (encIdxMemPacked (rexByte True dn ix bn False) 0x8d dn bn ix ss disp)
  XPush r ->
    let rn = regIndex r
     in checked (isR r) "PUSH requires 64-bit general register" (encRex1 (rexByte False 0 0 rn False) (0x50 + andInt rn 7))
  XPop r ->
    let rn = regIndex r
     in checked (isR r && rn /= 4) "invalid POP register" (encRex1 (rexByte False 0 0 rn False) (0x58 + andInt rn 7))
  XMov d s -> aluRR 0x89 d s
  XMovImm32 d imm ->
    let dn = regIndex d
     in if isR d
          then
            checked
              (fitsImm32 imm)
              "64-bit sign-extended immediate out of range"
              (encRex2LE32 (rexByte True 0 0 dn False) 0xc7 (modRM 3 0 dn) imm)
          else
            checked
              (isE d && fitsU32OrI32 imm)
              "invalid 32-bit move immediate or register"
              (encRex1LE32 (rexByte False 0 0 dn False) (0xb8 + andInt dn 7) imm)
  XMovAbs d imm ->
    let dn = regIndex d
        rex = rexByte True 0 0 dn False
        op = 0xb8 + andInt dn 7
        lo = orInt rex (orInt (shiftLInt op 8) (shiftLInt (andInt imm 4294967295) 16))
        hi = andInt (unsignedShiftRInt imm 32) 4294967295
     in checked (isR d) "MOVABS requires 64-bit general register" (seq lo (seq hi (Encoded 10 lo hi)))
  XLoadIdx bits d base idx -> encodeIndexed True bits d base idx
  XStoreIdx bits s base idx -> encodeIndexed False bits s base idx
  XLoad bits d base disp -> encodeLoad bits d base disp
  XStore bits s base disp -> encodeStore bits s base disp
  XStoreImm bits base disp imm -> encodeStoreImm bits base disp imm
  XAdd d s -> aluRR 0x01 d s
  XSub d s -> aluRR 0x29 d s
  XAnd d s -> aluRR 0x21 d s
  XOr d s -> aluRR 0x09 d s
  XXor d s -> aluRR 0x31 d s
  XCmp a b -> aluRR 0x39 a b
  XCmpRM d base disp -> aluRM64 0x3b "invalid CMP memory operand" d base disp
  XSubRM d base disp -> aluRM64 0x2b "invalid SUB memory operand" d base disp
  XOrMR base disp s -> aluRM64 0x09 "invalid OR memory operand" s base disp
  XOrMRIdx base idx scale disp s ->
    let bn = regIndex base
        ix = regIndex idx
        sn = regIndex s
        ss = scaleBits scale
     in checked
          (isR base && isR idx && isR s && ix /= 4 && ss >= 0 && fitsImm32 disp)
          "invalid indexed OR memory operand"
          (encIdxMemPacked (rexByte True sn ix bn False) 0x09 sn bn ix ss disp)
  XTest a b -> aluRR 0x85 a b
  XTest8 a b ->
    let dn = regIndex a
        sn = regIndex b
        force = (dn >= 4 && dn <= 7) || (sn >= 4 && sn <= 7)
     in checked
          (isE a && isE b)
          "TEST byte requires low-byte registers"
          (encRex2 (rexByte False sn 0 dn force) 0x84 (modRM 3 sn dn))
  XAddI d imm -> aluRI 0 d imm
  XSubI d imm -> aluRI 5 d imm
  XAndI d imm -> aluRI 4 d imm
  XOrI d imm -> aluRI 1 d imm
  XXorI d imm -> aluRI 6 d imm
  XCmpI a imm -> aluRI 7 a imm
  XTestI a imm ->
    let an = regIndex a
        -- A nonnegative r64 mask fits in 31 bits. The dword operation
        -- preserves SF as well as ZF and PF. Keep REX.W for sign extension.
        rex = rexByte (isR a && imm < 0) 0 0 an False
        bytes =
          if byteTestMask imm
            then
              if an == 0
                then enc2 0xa8 imm
                else encRex3 (rexByte False 0 0 an (an >= 4 && an <= 7)) 0xf6 (modRM 3 0 an) imm
            else
              if an == 0
                then encRex1LE32 rex 0xa9 imm
                else encRex2LE32 rex 0xf7 (modRM 3 0 an) imm
     in checked (isGP a && validImmFor a imm) "invalid TEST immediate or register" bytes
  XImul d s -> op0FRR 0xaf d s
  XImulI d s imm ->
    let dn = regIndex d
        sn = regIndex s
        rex = rexByte (isR d) dn 0 sn False
        body =
          if fitsImm8 imm
            then encRex3 rex 0x6b (modRM 3 dn sn) imm
            else encRex2LE32 rex 0x69 (modRM 3 dn sn) imm
     in checked (sameGP d s && validImmFor d imm) "invalid IMUL immediate or registers" body
  XNeg r -> unaryF7 3 r
  XNot r -> unaryF7 2 r
  XCqo -> encCqo
  XCdq -> encCdq
  XIdiv r -> unaryF7 7 r
  XImul1 r -> unaryF7 5 r
  XDiv r -> unaryF7 6 r
  XShlI r n -> shiftImm 4 r n
  XShrI r n -> shiftImm 5 r n
  XSarI r n -> shiftImm 7 r n
  XShlCL r -> shiftCL 4 r
  XShrCL r -> shiftCL 5 r
  XSarCL r -> shiftCL 7 r
  XSetCC c d ->
    let dn = regIndex d
        force = dn >= 4 && dn <= 7
     in checked
          (isE d)
          "SETcc requires 32-bit/byte destination register"
          (encRex3 (rexByte False 0 0 dn force) 0x0f (0x90 + condCode c) (modRM 3 0 dn))
  XCmov c d s -> op0FRR (0x40 + condCode c) d s
  XMovZX8 d s -> extendReg 0xb6 True d s
  XMovZX16 d s -> extendReg 0xb7 False d s
  XMovSX8 d s -> extendReg 0xbe True d s
  XMovSX16 d s -> extendReg 0xbf False d s
  XMovSXD d s ->
    let dn = regIndex d
        sn = regIndex s
     in checked
          (isR d && isE s)
          "MOVSXD requires R destination and E source"
          (encRex2 (rexByte True dn 0 sn False) 0x63 (modRM 3 dn sn))
  XBsr d s -> op0FRR 0xbd d s
  XBsf d s -> op0FRR 0xbc d s
  XPopcnt d s ->
    let dn = regIndex d
        sn = regIndex s
        rex = rexByte (isR d) dn 0 sn False
     in checked (sameGP d s) "POPCNT requires same-width general registers" (encPreRex3 0xf3 rex 0x0f 0xb8 (modRM 3 dn sn))
  XBswap r ->
    let rn = regIndex r
     in checked
          (isGP r)
          "BSWAP requires general register"
          (encRex2 (rexByte (isR r) 0 0 rn False) 0x0f (0xc8 + andInt rn 7))
  XMovSD d s -> sseRR 0xf2 0x10 d s
  XAddSD d s -> sseRR 0xf2 0x58 d s
  XSubSD d s -> sseRR 0xf2 0x5c d s
  XMulSD d s -> sseRR 0xf2 0x59 d s
  XDivSD d s -> sseRR 0xf2 0x5e d s
  XSqrtSD d s -> sseRR 0xf2 0x51 d s
  XUcomisd a b -> sseRR 0x66 0x2e a b
  XXorPD d s -> sseRR 0x66 0x57 d s
  XAddSDM d base disp -> sseRM 0xf2 0x58 d base disp
  XSubSDM d base disp -> sseRM 0xf2 0x5c d base disp
  XMulSDM d base disp -> sseRM 0xf2 0x59 d base disp
  XDivSDM d base disp -> sseRM 0xf2 0x5e d base disp
  XUcomisdM a base disp -> sseRM 0x66 0x2e a base disp
  XCvtsi2sd d s ->
    let dn = regIndex d
        sn = regIndex s
        rex = rexByte (isR s) dn 0 sn False
     in checked (isFP d && isGP s) "CVTSI2SD requires XMM destination and GP source" (encPreRex3 0xf2 rex 0x0f 0x2a (modRM 3 dn sn))
  XCvttsd2si d s ->
    let dn = regIndex d
        sn = regIndex s
        rex = rexByte (isR d) dn 0 sn False
     in checked (isGP d && isFP s) "CVTTSD2SI requires GP destination and XMM source" (encPreRex3 0xf2 rex 0x0f 0x2c (modRM 3 dn sn))
  XMovqToXmm d s ->
    let dn = regIndex d
        sn = regIndex s
        rex = rexByte True dn 0 sn False
     in checked (isFP d && isR s) "MOVQ-to-XMM requires XMM destination and 64-bit GP source" (encPreRex3 0x66 rex 0x0f 0x6e (modRM 3 dn sn))
  XMovqFromXmm d s ->
    let dn = regIndex d
        sn = regIndex s
        rex = rexByte True sn 0 dn False
     in checked (isR d && isFP s) "MOVQ-from-XMM requires 64-bit GP destination and XMM source" (encPreRex3 0x66 rex 0x0f 0x7e (modRM 3 sn dn))

encodeBytes :: X64Inst -> Int -> Either String [Int]
encodeBytes inst delta = case encode inst delta of
  Left err -> Left err
  Right enc -> Right (encodedToBytes enc)
