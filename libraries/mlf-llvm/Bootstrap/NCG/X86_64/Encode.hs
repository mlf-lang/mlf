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
push2 acc a b = pushByte (pushByte acc a) b

push3 :: Encoded -> Int -> Int -> Int -> Encoded
push3 acc a b c = pushByte (push2 acc a b) c

pushLE16 :: Encoded -> Int -> Encoded
pushLE16 acc v =
  push2 acc (andInt v 255) (andInt (unsignedShiftRInt v 8) 255)

pushLE32 :: Encoded -> Int -> Encoded
pushLE32 acc v =
  let a = push2 acc (andInt v 255) (andInt (unsignedShiftRInt v 8) 255)
   in push2 a (andInt (unsignedShiftRInt v 16) 255) (andInt (unsignedShiftRInt v 24) 255)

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

emitRex :: Bool -> Int -> Int -> Int -> Bool -> Encoded -> Encoded
emitRex wide reg idx rm force acc =
  let w = if wide then 8 else 0
      r = if reg >= 8 then 4 else 0
      x = if idx >= 8 then 2 else 0
      b = if rm >= 8 then 1 else 0
      bits = w + r + x + b
   in if bits /= 0 || force then pushByte acc (0x40 + bits) else acc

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
        (push2 (emitRex (isR d) sn 0 dn False emptyEncoded) op (modRM 3 sn dn))

-- 64-bit ALU between register `r` (ModRM.reg) and `[base + disp]` (ModRM.rm).
aluRM64 :: Int -> String -> X64Reg -> X64Reg -> Int -> Either String Encoded
aluRM64 op msg r base disp =
  let rn = regIndex r
      bn = regIndex base
   in checked
        (isR r && isR base && fitsImm32 disp)
        msg
        (emitMem rn bn disp (pushByte (emitRex True rn 0 bn False emptyEncoded) op))

-- ALU r/m, imm8/imm32 (dst in rm, opcode extension in reg).
aluRI :: Int -> X64Reg -> Int -> Either String Encoded
aluRI ext d imm =
  let dn = regIndex d
      pre = emitRex (isR d) 0 0 dn False emptyEncoded
      body =
        if fitsImm8 imm
          then push3 pre 0x83 (modRM 3 ext dn) imm
          else pushLE32 (push2 pre 0x81 (modRM 3 ext dn)) imm
   in checked (isGP d && validImmFor d imm) "invalid ALU register or immediate" body

-- Two-byte 0F xx /r with dst in reg, src in rm.
op0FRR :: Int -> X64Reg -> X64Reg -> Either String Encoded
op0FRR op2 d s =
  let dn = regIndex d
      sn = regIndex s
   in checked
        (sameGP d s)
        "expected same-width general registers"
        (push3 (emitRex (isR d) dn 0 sn False emptyEncoded) 0x0f op2 (modRM 3 dn sn))

unaryF7 :: Int -> X64Reg -> Either String Encoded
unaryF7 ext r =
  let rn = regIndex r
   in checked
        (isGP r)
        "expected general register"
        (push2 (emitRex (isR r) 0 0 rn False emptyEncoded) 0xf7 (modRM 3 ext rn))

shiftImm :: Int -> X64Reg -> Int -> Either String Encoded
shiftImm ext r n =
  let rn = regIndex r
      w = widthGP r
   in checked
        (isGP r && n >= 0 && n < w)
        "invalid shift register or count"
        (push3 (emitRex (isR r) 0 0 rn False emptyEncoded) 0xc1 (modRM 3 ext rn) n)

shiftCL :: Int -> X64Reg -> Either String Encoded
shiftCL ext r =
  let rn = regIndex r
   in checked
        (isGP r)
        "expected general register for CL shift"
        (push2 (emitRex (isR r) 0 0 rn False emptyEncoded) 0xd3 (modRM 3 ext rn))

sseRR :: Int -> Int -> X64Reg -> X64Reg -> Either String Encoded
sseRR prefix op2 d s =
  let dn = regIndex d
      sn = regIndex s
      pre = emitRex False dn 0 sn False (pushByte emptyEncoded prefix)
   in checked (isFP d && isFP s) "expected two XMM registers" (push3 pre 0x0f op2 (modRM 3 dn sn))

sseRM :: Int -> Int -> X64Reg -> X64Reg -> Int -> Either String Encoded
sseRM prefix op2 d base disp =
  let dn = regIndex d
      bn = regIndex base
      pre = push2 (emitRex False dn 0 bn False (pushByte emptyEncoded prefix)) 0x0f op2
   in checked (isFP d && isR base && fitsImm32 disp) "invalid SSE memory operand" (emitMem dn bn disp pre)

ripRel :: Int -> X64Reg -> String -> Either String Encoded
ripRel op d sym =
  let dn = regIndex d
      pre = emitRex True dn 0 0 False emptyEncoded
   in checked
        (isR d && dn /= 4 && stringLength sym > 0)
        "invalid RIP-relative register or symbol"
        (pushLE32 (push2 pre op (modRM 0 dn 5)) 0)

extendReg :: Int -> Bool -> X64Reg -> X64Reg -> Either String Encoded
extendReg op2 byteSrc d s =
  let dn = regIndex d
      sn = regIndex s
      force = byteSrc && sn >= 4 && sn <= 7
   in checked
        (isGP d && isE s)
        "invalid sign/zero-extend registers"
        (push3 (emitRex (isR d) dn 0 sn force emptyEncoded) 0x0f op2 (modRM 3 dn sn))

encodeLoad :: Int -> X64Reg -> X64Reg -> Int -> Either String Encoded
encodeLoad bits d base disp =
  let dn = regIndex d
      bn = regIndex base
      okBase = isR base && fitsImm32 disp
   in if bits == 64 && isR d
        then checked okBase "invalid 64-bit load base or displacement" (emitMem dn bn disp (pushByte (emitRex True dn 0 bn False emptyEncoded) 0x8b))
        else
          if bits == 64 && isFP d
            then sseRM 0xf2 0x10 d base disp
            else
              if bits == 32 && isE d
                then checked okBase "invalid 32-bit load base or displacement" (emitMem dn bn disp (pushByte (emitRex False dn 0 bn False emptyEncoded) 0x8b))
                else
                  if bits == 16 && isE d
                    then checked okBase "invalid 16-bit load base or displacement" (emitMem dn bn disp (push2 (emitRex False dn 0 bn False emptyEncoded) 0x0f 0xb7))
                    else
                      if bits == 8 && isE d
                        then checked okBase "invalid 8-bit load base or displacement" (emitMem dn bn disp (push2 (emitRex False dn 0 bn False emptyEncoded) 0x0f 0xb6))
                        else Left "invalid load width or destination register"

encodeStore :: Int -> X64Reg -> X64Reg -> Int -> Either String Encoded
encodeStore bits s base disp =
  let sn = regIndex s
      bn = regIndex base
      okBase = isR base && fitsImm32 disp
   in if bits == 64 && isR s
        then checked okBase "invalid 64-bit store base or displacement" (emitMem sn bn disp (pushByte (emitRex True sn 0 bn False emptyEncoded) 0x89))
        else
          if bits == 64 && isFP s
            then sseRM 0xf2 0x11 s base disp
            else
              if bits == 32 && isE s
                then checked okBase "invalid 32-bit store base or displacement" (emitMem sn bn disp (pushByte (emitRex False sn 0 bn False emptyEncoded) 0x89))
                else
                  if bits == 16 && isE s
                    then
                      checked
                        okBase
                        "invalid 16-bit store base or displacement"
                        (emitMem sn bn disp (pushByte (emitRex False sn 0 bn False (pushByte emptyEncoded 0x66)) 0x89))
                    else
                      if bits == 8 && isE s
                        then
                          let force = sn >= 4 && sn <= 7
                           in checked
                                okBase
                                "invalid 8-bit store base or displacement"
                                (emitMem sn bn disp (pushByte (emitRex False sn 0 bn force emptyEncoded) 0x88))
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
            (pushLE32 (emitMem 0 bn disp (pushByte (emitRex True 0 0 bn False emptyEncoded) 0xc7)) imm)
        else
          if bits == 32
            then
              checked
                (okBase && fitsU32OrI32 imm)
                "invalid 32-bit immediate store"
                (pushLE32 (emitMem 0 bn disp (pushByte (emitRex False 0 0 bn False emptyEncoded) 0xc7)) imm)
            else
              if bits == 16
                then
                  checked
                    (okBase && fitsU16OrI16 imm)
                    "invalid 16-bit immediate store"
                    (pushLE16 (emitMem 0 bn disp (pushByte (emitRex False 0 0 bn False (pushByte emptyEncoded 0x66)) 0xc7)) imm)
                else
                  if bits == 8
                    then
                      checked
                        (okBase && fitsU8OrI8 imm)
                        "invalid 8-bit immediate store"
                        (pushByte (emitMem 0 bn disp (pushByte (emitRex False 0 0 bn False emptyEncoded) 0xc6)) imm)
                    else Left "invalid immediate store width"

-- A short branch always measures its displacement from the end of its
-- two-byte encoding. Check the final distance even after layout.
encodeShort :: X64Inst -> Int -> Either String Encoded
encodeShort instruction delta =
  let emit opcode = checked (fitsImm8 delta) "short jump displacement out of range" (push2 emptyEncoded opcode delta)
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
  XJmp _ -> checked (fitsImm32 delta) "local jump displacement out of range" (pushLE32 (pushByte emptyEncoded 0xe9) delta)
  XJcc c _ ->
    checked
      (fitsImm32 delta)
      "conditional jump displacement out of range"
      (pushLE32 (push2 emptyEncoded 0x0f (0x80 + condCode c)) delta)
  XCallSym sym -> checked (stringLength sym > 0) "empty call target symbol" (pushLE32 (pushByte emptyEncoded 0xe8) 0)
  XJmpSym sym -> checked (stringLength sym > 0) "empty tail jump symbol" (pushLE32 (pushByte emptyEncoded 0xe9) 0)
  XCallReg r ->
    let rn = regIndex r
     in checked (isR r && rn /= 4) "invalid indirect call register" (push2 (emitRex False 0 0 rn False emptyEncoded) 0xff (modRM 3 2 rn))
  XJmpReg r ->
    let rn = regIndex r
     in checked (isR r && rn /= 4) "invalid indirect jump register" (push2 (emitRex False 0 0 rn False emptyEncoded) 0xff (modRM 3 4 rn))
  XRet -> Right (pushByte emptyEncoded 0xc3)
  XNop -> Right (pushByte emptyEncoded 0x90)
  XUd2 -> Right (push2 emptyEncoded 0x0f 0x0b)
  XLeaSym d sym -> ripRel 0x8d d sym
  XLoadGotSym d sym -> ripRel 0x8b d sym
  XLea d base disp ->
    let dn = regIndex d
        bn = regIndex base
     in checked
          (isR d && isR base && fitsImm32 disp)
          "invalid LEA operand or displacement"
          (emitMem dn bn disp (pushByte (emitRex True dn 0 bn False emptyEncoded) 0x8d))
  XLeaIdx d base idx scale disp ->
    let dn = regIndex d
        bn = regIndex base
        ix = regIndex idx
        ss = scaleBits scale
     in checked
          (isR d && isR base && isR idx && ix /= 4 && ss >= 0 && fitsImm32 disp)
          "invalid indexed LEA operand, scale or displacement"
          (emitIdxMem dn bn ix ss disp (pushByte (emitRex True dn ix bn False emptyEncoded) 0x8d))
  XPush r ->
    let rn = regIndex r
     in checked (isR r) "PUSH requires 64-bit general register" (pushByte (emitRex False 0 0 rn False emptyEncoded) (0x50 + andInt rn 7))
  XPop r ->
    let rn = regIndex r
     in checked (isR r && rn /= 4) "invalid POP register" (pushByte (emitRex False 0 0 rn False emptyEncoded) (0x58 + andInt rn 7))
  XMov d s -> aluRR 0x89 d s
  XMovImm32 d imm ->
    let dn = regIndex d
     in if isR d
          then
            checked
              (fitsImm32 imm)
              "64-bit sign-extended immediate out of range"
              (pushLE32 (push2 (emitRex True 0 0 dn False emptyEncoded) 0xc7 (modRM 3 0 dn)) imm)
          else
            checked
              (isE d && fitsU32OrI32 imm)
              "invalid 32-bit move immediate or register"
              (pushLE32 (pushByte (emitRex False 0 0 dn False emptyEncoded) (0xb8 + andInt dn 7)) imm)
  XMovAbs d imm ->
    let dn = regIndex d
     in checked (isR d) "MOVABS requires 64-bit general register" (pushLE64 (pushByte (emitRex True 0 0 dn False emptyEncoded) (0xb8 + andInt dn 7)) imm)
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
  XTest a b -> aluRR 0x85 a b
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
        pre = emitRex (isR a && imm < 0) 0 0 an False emptyEncoded
        bytes =
          if byteTestMask imm
            then
              if an == 0
                then push2 emptyEncoded 0xa8 imm
                else push3 (emitRex False 0 0 an (an >= 4 && an <= 7) emptyEncoded) 0xf6 (modRM 3 0 an) imm
            else pushLE32 (if an == 0 then pushByte pre 0xa9 else push2 pre 0xf7 (modRM 3 0 an)) imm
     in checked (isGP a && validImmFor a imm) "invalid TEST immediate or register" bytes
  XImul d s -> op0FRR 0xaf d s
  XImulI d s imm ->
    let dn = regIndex d
        sn = regIndex s
        pre = emitRex (isR d) dn 0 sn False emptyEncoded
        body =
          if fitsImm8 imm
            then push3 pre 0x6b (modRM 3 dn sn) imm
            else pushLE32 (push2 pre 0x69 (modRM 3 dn sn)) imm
     in checked (sameGP d s && validImmFor d imm) "invalid IMUL immediate or registers" body
  XNeg r -> unaryF7 3 r
  XNot r -> unaryF7 2 r
  XCqo -> Right (push2 emptyEncoded 0x48 0x99)
  XCdq -> Right (pushByte emptyEncoded 0x99)
  XIdiv r -> unaryF7 7 r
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
          (push3 (emitRex False 0 0 dn force emptyEncoded) 0x0f (0x90 + condCode c) (modRM 3 0 dn))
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
          (push2 (emitRex True dn 0 sn False emptyEncoded) 0x63 (modRM 3 dn sn))
  XBsr d s -> op0FRR 0xbd d s
  XBsf d s -> op0FRR 0xbc d s
  XPopcnt d s ->
    let dn = regIndex d
        sn = regIndex s
        pre = emitRex (isR d) dn 0 sn False (pushByte emptyEncoded 0xf3)
     in checked (sameGP d s) "POPCNT requires same-width general registers" (push3 pre 0x0f 0xb8 (modRM 3 dn sn))
  XBswap r ->
    let rn = regIndex r
     in checked
          (isGP r)
          "BSWAP requires general register"
          (push2 (emitRex (isR r) 0 0 rn False emptyEncoded) 0x0f (0xc8 + andInt rn 7))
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
        pre = emitRex (isR s) dn 0 sn False (pushByte emptyEncoded 0xf2)
     in checked (isFP d && isGP s) "CVTSI2SD requires XMM destination and GP source" (push3 pre 0x0f 0x2a (modRM 3 dn sn))
  XCvttsd2si d s ->
    let dn = regIndex d
        sn = regIndex s
        pre = emitRex (isR d) dn 0 sn False (pushByte emptyEncoded 0xf2)
     in checked (isGP d && isFP s) "CVTTSD2SI requires GP destination and XMM source" (push3 pre 0x0f 0x2c (modRM 3 dn sn))
  XMovqToXmm d s ->
    let dn = regIndex d
        sn = regIndex s
        pre = emitRex True dn 0 sn False (pushByte emptyEncoded 0x66)
     in checked (isFP d && isR s) "MOVQ-to-XMM requires XMM destination and 64-bit GP source" (push3 pre 0x0f 0x6e (modRM 3 dn sn))
  XMovqFromXmm d s ->
    let dn = regIndex d
        sn = regIndex s
        pre = emitRex True sn 0 dn False (pushByte emptyEncoded 0x66)
     in checked (isR d && isFP s) "MOVQ-from-XMM requires 64-bit GP destination and XMM source" (push3 pre 0x0f 0x7e (modRM 3 sn dn))

encodeBytes :: X64Inst -> Int -> Either String [Int]
encodeBytes inst delta = case encode inst delta of
  Left err -> Left err
  Right enc -> Right (encodedToBytes enc)
