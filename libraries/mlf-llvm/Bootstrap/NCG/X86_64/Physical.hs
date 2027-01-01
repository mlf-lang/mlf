-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.Physical where

import MLF.Primitive

-- Calling convention isolates the ~15% ABI delta between Linux SysV64
-- and Windows x64 while keeping the rest of the X86_64 backend shared.
data CallingConv = ABISysV64 | ABIWin64

-- Volatile FP scratch register per ABI:
-- SysV64: XMM15 (all XMM0..15 are volatile; allocator uses XMM0..14).
-- Win64:  XMM5  (XMM0..5 are volatile, XMM0..3 are arg/ret, XMM6..15
--                are non-volatile; allocator uses XMM0..4 so Win64
--                never touches XMM6..15).
scratchFP :: CallingConv -> X64Reg
scratchFP cc = case cc of
  ABISysV64 -> XMM 15
  ABIWin64 -> XMM 5

-- R 0..15 are 64-bit general-purpose registers (RAX..R15), E 0..15 are
-- their 32-bit views (EAX..R15D, also carrying low 8/16-bit subregisters
-- for narrow ops), and XMM 0..15 are scalar SSE2 registers.
-- Virtual registers share the SSA id space across all three views.
data X64Reg
  = R Int
  | E Int
  | XMM Int
  | VInt Int
  | VE Int
  | VFloat Int

rax :: X64Reg
rax = R 0

rcx :: X64Reg
rcx = R 1

rdx :: X64Reg
rdx = R 2

rbx :: X64Reg
rbx = R 3

rsp :: X64Reg
rsp = R 4

rbp :: X64Reg
rbp = R 5

rsi :: X64Reg
rsi = R 6

rdi :: X64Reg
rdi = R 7

r8 :: X64Reg
r8 = R 8

r9 :: X64Reg
r9 = R 9

r10 :: X64Reg
r10 = R 10

r11 :: X64Reg
r11 = R 11

r12 :: X64Reg
r12 = R 12

r13 :: X64Reg
r13 = R 13

r14 :: X64Reg
r14 = R 14

r15 :: X64Reg
r15 = R 15

eax :: X64Reg
eax = E 0

ecx :: X64Reg
ecx = E 1

edx :: X64Reg
edx = E 2

ebx :: X64Reg
ebx = E 3

esp :: X64Reg
esp = E 4

ebp :: X64Reg
ebp = E 5

esi :: X64Reg
esi = E 6

edi :: X64Reg
edi = E 7

r8d :: X64Reg
r8d = E 8

r9d :: X64Reg
r9d = E 9

r10d :: X64Reg
r10d = E 10

r11d :: X64Reg
r11d = E 11

r12d :: X64Reg
r12d = E 12

r13d :: X64Reg
r13d = E 13

r14d :: X64Reg
r14d = E 14

r15d :: X64Reg
r15d = E 15

xmm0 :: X64Reg
xmm0 = XMM 0

xmm1 :: X64Reg
xmm1 = XMM 1

xmm2 :: X64Reg
xmm2 = XMM 2

xmm3 :: X64Reg
xmm3 = XMM 3

xmm4 :: X64Reg
xmm4 = XMM 4

xmm5 :: X64Reg
xmm5 = XMM 5

xmm6 :: X64Reg
xmm6 = XMM 6

xmm7 :: X64Reg
xmm7 = XMM 7

xmm8 :: X64Reg
xmm8 = XMM 8

xmm9 :: X64Reg
xmm9 = XMM 9

xmm10 :: X64Reg
xmm10 = XMM 10

xmm11 :: X64Reg
xmm11 = XMM 11

xmm12 :: X64Reg
xmm12 = XMM 12

xmm13 :: X64Reg
xmm13 = XMM 13

xmm14 :: X64Reg
xmm14 = XMM 14

xmm15 :: X64Reg
xmm15 = XMM 15

-- Zero-allocation static physical register selectors.
physR :: Int -> X64Reg
physR n = case n of
  0 -> rax
  1 -> rcx
  2 -> rdx
  3 -> rbx
  4 -> rsp
  5 -> rbp
  6 -> rsi
  7 -> rdi
  8 -> r8
  9 -> r9
  10 -> r10
  11 -> r11
  12 -> r12
  13 -> r13
  14 -> r14
  15 -> r15
  _ -> R n

physE :: Int -> X64Reg
physE n = case n of
  0 -> eax
  1 -> ecx
  2 -> edx
  3 -> ebx
  4 -> esp
  5 -> ebp
  6 -> esi
  7 -> edi
  8 -> r8d
  9 -> r9d
  10 -> r10d
  11 -> r11d
  12 -> r12d
  13 -> r13d
  14 -> r14d
  15 -> r15d
  _ -> E n

physXMM :: Int -> X64Reg
physXMM n = case n of
  0 -> xmm0
  1 -> xmm1
  2 -> xmm2
  3 -> xmm3
  4 -> xmm4
  5 -> xmm5
  6 -> xmm6
  7 -> xmm7
  8 -> xmm8
  9 -> xmm9
  10 -> xmm10
  11 -> xmm11
  12 -> xmm12
  13 -> xmm13
  14 -> xmm14
  15 -> xmm15
  _ -> XMM n

-- Condition codes match the architectural 4-bit x86_64 cc nibble (0..15).
-- Adjacent pairs (2k, 2k+1) are exact logical inverses.
data Cond
  = CO
  | CNO
  | CB
  | CAE
  | CE
  | CNE
  | CBE
  | CA
  | CS
  | CNS
  | CP
  | CNP
  | CL
  | CGE
  | CLE
  | CG

-- Physical x86-64-v2 instructions. Local branches use rel32 during
-- initial layout. The final positioning pass may select rel8.
-- Memory displacements are signed byte offsets.
data X64Inst
  = XLabel Int
  | XJmp Int
  | XJcc Cond Int
  | XCallSym String
  | XJmpSym String
  | XCallReg X64Reg
  | XJmpReg X64Reg
  | XRet
  | XNop
  | XUd2
  | XLeaSym X64Reg String
  | XLoadGotSym X64Reg String
  | XLea X64Reg X64Reg Int
  | XLeaIdx X64Reg X64Reg X64Reg Int Int
  | XPush X64Reg
  | XPop X64Reg
  | XMov X64Reg X64Reg
  | XMovImm32 X64Reg Int
  | XMovAbs X64Reg Int
  | -- Width in bits (8, 16, 32, 64), transfer register, base, byte offset.
    XLoad Int X64Reg X64Reg Int
  | XStore Int X64Reg X64Reg Int
  | -- Register-only post-allocation forms. Scale is the transfer size in bytes.
    XLoadIdx Int X64Reg X64Reg X64Reg
  | XStoreIdx Int X64Reg X64Reg X64Reg
  | -- Width in bits (8, 16, 32, 64), base, byte offset, immediate.
    XStoreImm Int X64Reg Int Int
  | XAdd X64Reg X64Reg
  | XSub X64Reg X64Reg
  | XAnd X64Reg X64Reg
  | XOr X64Reg X64Reg
  | XXor X64Reg X64Reg
  | XCmp X64Reg X64Reg
  | XCmpRM X64Reg X64Reg Int
  | XSubRM X64Reg X64Reg Int
  | XOrMR X64Reg Int X64Reg
  | XOrMRIdx X64Reg X64Reg Int Int X64Reg
  | XTest X64Reg X64Reg
  | XTest8 X64Reg X64Reg
  | XAddI X64Reg Int
  | XSubI X64Reg Int
  | XAndI X64Reg Int
  | XOrI X64Reg Int
  | XXorI X64Reg Int
  | XCmpI X64Reg Int
  | XTestI X64Reg Int
  | XImul X64Reg X64Reg
  | XImulI X64Reg X64Reg Int
  | XNeg X64Reg
  | XNot X64Reg
  | XCqo
  | XCdq
  | XIdiv X64Reg
  | XImul1 X64Reg
  | XDiv X64Reg
  | XShlI X64Reg Int
  | XShrI X64Reg Int
  | XSarI X64Reg Int
  | XShlCL X64Reg
  | XShrCL X64Reg
  | XSarCL X64Reg
  | XSetCC Cond X64Reg
  | XCmov Cond X64Reg X64Reg
  | XMovZX8 X64Reg X64Reg
  | XMovZX16 X64Reg X64Reg
  | XMovSX8 X64Reg X64Reg
  | XMovSX16 X64Reg X64Reg
  | XMovSXD X64Reg X64Reg
  | XBsr X64Reg X64Reg
  | XBsf X64Reg X64Reg
  | XPopcnt X64Reg X64Reg
  | XBswap X64Reg
  | XMovSD X64Reg X64Reg
  | XAddSD X64Reg X64Reg
  | XSubSD X64Reg X64Reg
  | XMulSD X64Reg X64Reg
  | XDivSD X64Reg X64Reg
  | XSqrtSD X64Reg X64Reg
  | XUcomisd X64Reg X64Reg
  | XXorPD X64Reg X64Reg
  | XAddSDM X64Reg X64Reg Int
  | XSubSDM X64Reg X64Reg Int
  | XMulSDM X64Reg X64Reg Int
  | XDivSDM X64Reg X64Reg Int
  | XUcomisdM X64Reg X64Reg Int
  | XCvtsi2sd X64Reg X64Reg
  | XCvttsd2si X64Reg X64Reg
  | XMovqToXmm X64Reg X64Reg
  | XMovqFromXmm X64Reg X64Reg

regIndex :: X64Reg -> Int
regIndex r = case r of
  R n -> n
  E n -> n
  XMM n -> n
  _ -> 0

isReg64 :: X64Reg -> Bool
isReg64 r = case r of
  R _ -> True
  _ -> False

fitsImm8 :: Int -> Bool
fitsImm8 n = n >= (0 - 128) && n <= 127

-- TEST only sets flags. Narrowing is safe when all discarded result
-- bits and the new sign bit must be zero. In particular an imm8 with
-- bit 7 set would change SF and cannot use the byte form.
byteTestMask :: Int -> Bool
byteTestMask n = n >= 0 && n <= 127

fitsImm32 :: Int -> Bool
fitsImm32 n = n >= (0 - 2147483648) && n <= 2147483647

fitsU32OrI32 :: Int -> Bool
fitsU32OrI32 n = n >= (0 - 2147483648) && n <= 4294967295

fitsU16OrI16 :: Int -> Bool
fitsU16OrI16 n = n >= (0 - 32768) && n <= 65535

fitsU8OrI8 :: Int -> Bool
fitsU8OrI8 n = n >= (0 - 128) && n <= 255

fitsStoreImm :: Int -> Int -> Bool
fitsStoreImm width imm =
  if width == 64
    then fitsImm32 imm
    else
      if width == 32
        then fitsU32OrI32 imm
        else
          if width == 16
            then fitsU16OrI16 imm
            else width == 8 && fitsU8OrI8 imm

rexBytes :: Bool -> Int -> Int -> Int -> Bool -> Int
rexBytes wide r x b force =
  if wide || r >= 8 || x >= 8 || b >= 8 || force then 1 else 0

memTailBytes :: Int -> Int -> Int
memTailBytes base disp =
  let bLo = andInt base 7
      sib = if bLo == 4 then 1 else 0
      dispBytes =
        if disp == 0 && bLo /= 5
          then 0
          else if fitsImm8 disp then 1 else 4
   in 1 + sib + dispBytes

idxTailBytes :: Int -> Int -> Int
idxTailBytes base disp =
  let bLo = andInt base 7
      dispBytes =
        if disp == 0 && bLo /= 5
          then 0
          else if fitsImm8 disp then 1 else 4
   in 2 + dispBytes

-- Exact encoded byte length of any valid physical instruction.
-- Must stay in lockstep with Bootstrap.NCG.X86_64.Encode.
instSize :: X64Inst -> Int
instSize inst =
  let aluRR d s = rexBytes (isReg64 d) (regIndex s) 0 (regIndex d) False + 2
      aluRI d imm =
        rexBytes (isReg64 d) 0 0 (regIndex d) False
          + 2
          + (if fitsImm8 imm then 1 else 4)
      op0F d s = rexBytes (isReg64 d) (regIndex d) 0 (regIndex s) False + 3
      unaryM r = rexBytes (isReg64 r) 0 0 (regIndex r) False + 2
      shiftI r = rexBytes (isReg64 r) 0 0 (regIndex r) False + 3
      sseRR d s = 1 + rexBytes False (regIndex d) 0 (regIndex s) False + 3
      sseRM d base disp =
        1 + rexBytes False (regIndex d) 0 (regIndex base) False + 2 + memTailBytes (regIndex base) disp
      indexed r base idx force opcode =
        let width = case r of
              XMM _ -> 3
              _ -> opcode
         in width + rexBytes (isReg64 r) (regIndex r) (regIndex idx) (regIndex base) force + idxTailBytes (regIndex base) 0
      byteForce r =
        let n = regIndex r
         in n >= 4 && n <= 7
   in case inst of
        XLabel _ -> 0
        XJmp _ -> 5
        XJcc _ _ -> 6
        XCallSym _ -> 5
        XJmpSym _ -> 5
        XCallReg r -> rexBytes False 0 0 (regIndex r) False + 2
        XJmpReg r -> rexBytes False 0 0 (regIndex r) False + 2
        XRet -> 1
        XNop -> 1
        XUd2 -> 2
        XLeaSym _ _ -> 7
        XLoadGotSym _ _ -> 7
        XLea _ base disp -> 2 + memTailBytes (regIndex base) disp
        XLeaIdx _ base _ _ disp -> 2 + idxTailBytes (regIndex base) disp
        XPush r -> rexBytes False 0 0 (regIndex r) False + 1
        XPop r -> rexBytes False 0 0 (regIndex r) False + 1
        XMov d s -> aluRR d s
        XMovImm32 d _ ->
          if isReg64 d
            then 7
            else rexBytes False 0 0 (regIndex d) False + 5
        XMovAbs _ _ -> 10
        XLoadIdx bits d base idx -> indexed d base idx False (if bits < 32 then 2 else 1)
        XStoreIdx bits s base idx -> indexed s base idx (bits == 8 && byteForce s) (if bits == 16 then 2 else 1)
        XLoad bits d base disp ->
          let tail = memTailBytes (regIndex base) disp
              dn = regIndex d
              bn = regIndex base
           in case d of
                XMM _ -> 3 + rexBytes False dn 0 bn False + tail
                R _ -> 2 + tail
                _ ->
                  if bits == 32
                    then 1 + rexBytes False dn 0 bn False + tail
                    else 2 + rexBytes False dn 0 bn False + tail
        XStore bits s base disp ->
          let tail = memTailBytes (regIndex base) disp
              sn = regIndex s
              bn = regIndex base
           in case s of
                XMM _ -> 3 + rexBytes False sn 0 bn False + tail
                R _ -> 2 + tail
                _ ->
                  if bits == 32
                    then 1 + rexBytes False sn 0 bn False + tail
                    else
                      if bits == 16
                        then 2 + rexBytes False sn 0 bn False + tail
                        else 1 + rexBytes False sn 0 bn (byteForce s) + tail
        XStoreImm bits base disp _ ->
          let tail = memTailBytes (regIndex base) disp
              bn = regIndex base
           in if bits == 64
                then 2 + tail + 4
                else
                  if bits == 32
                    then 1 + rexBytes False 0 0 bn False + tail + 4
                    else
                      if bits == 16
                        then 2 + rexBytes False 0 0 bn False + tail + 2
                        else 1 + rexBytes False 0 0 bn False + tail + 1
        XAdd d s -> aluRR d s
        XSub d s -> aluRR d s
        XAnd d s -> aluRR d s
        XOr d s -> aluRR d s
        XXor d s -> aluRR d s
        XCmp a b -> aluRR a b
        XCmpRM _ base disp -> 2 + memTailBytes (regIndex base) disp
        XSubRM _ base disp -> 2 + memTailBytes (regIndex base) disp
        XOrMR base disp _ -> 2 + memTailBytes (regIndex base) disp
        XOrMRIdx base _ _ disp _ -> 2 + idxTailBytes (regIndex base) disp
        XTest a b -> aluRR a b
        XTest8 a b -> rexBytes False (regIndex b) 0 (regIndex a) (byteForce a || byteForce b) + 2
        XAddI d imm -> aluRI d imm
        XSubI d imm -> aluRI d imm
        XAndI d imm -> aluRI d imm
        XOrI d imm -> aluRI d imm
        XXorI d imm -> aluRI d imm
        XCmpI a imm -> aluRI a imm
        XTestI a imm ->
          let n = regIndex a
              wide = isReg64 a && imm < 0
           in if byteTestMask imm
                then if n == 0 then 2 else rexBytes False 0 0 n (byteForce a) + 3
                else rexBytes wide 0 0 n False + (if n == 0 then 5 else 6)
        XImul d s -> op0F d s
        XImulI d s imm ->
          rexBytes (isReg64 d) (regIndex d) 0 (regIndex s) False
            + 2
            + (if fitsImm8 imm then 1 else 4)
        XNeg r -> unaryM r
        XNot r -> unaryM r
        XCqo -> 2
        XCdq -> 1
        XIdiv r -> unaryM r
        XImul1 r -> unaryM r
        XDiv r -> unaryM r
        XShlI r _ -> shiftI r
        XShrI r _ -> shiftI r
        XSarI r _ -> shiftI r
        XShlCL r -> unaryM r
        XShrCL r -> unaryM r
        XSarCL r -> unaryM r
        XSetCC _ d -> rexBytes False 0 0 (regIndex d) (byteForce d) + 3
        XCmov _ d s -> op0F d s
        XMovZX8 d s -> rexBytes (isReg64 d) (regIndex d) 0 (regIndex s) (byteForce s) + 3
        XMovZX16 d s -> op0F d s
        XMovSX8 d s -> rexBytes (isReg64 d) (regIndex d) 0 (regIndex s) (byteForce s) + 3
        XMovSX16 d s -> op0F d s
        XMovSXD _ _ -> 3
        XBsr d s -> op0F d s
        XBsf d s -> op0F d s
        XPopcnt d s -> 1 + op0F d s
        XBswap r -> rexBytes (isReg64 r) 0 0 (regIndex r) False + 2
        XMovSD d s -> sseRR d s
        XAddSD d s -> sseRR d s
        XSubSD d s -> sseRR d s
        XMulSD d s -> sseRR d s
        XDivSD d s -> sseRR d s
        XSqrtSD d s -> sseRR d s
        XUcomisd a b -> sseRR a b
        XXorPD d s -> sseRR d s
        XAddSDM d base disp -> sseRM d base disp
        XSubSDM d base disp -> sseRM d base disp
        XMulSDM d base disp -> sseRM d base disp
        XDivSDM d base disp -> sseRM d base disp
        XUcomisdM a base disp -> sseRM a base disp
        XCvtsi2sd d s -> 1 + rexBytes (isReg64 s) (regIndex d) 0 (regIndex s) False + 3
        XCvttsd2si d s -> 1 + rexBytes (isReg64 d) (regIndex d) 0 (regIndex s) False + 3
        XMovqToXmm _ _ -> 5
        XMovqFromXmm _ _ -> 5
