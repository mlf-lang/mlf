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

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.Map as M
import qualified Bootstrap.NCG.Arm64.Frame as ArmFrame
import qualified Bootstrap.NCG.Arm64.Lower as ArmLower
import qualified Bootstrap.NCG.Arm64.Physical as Arm
import qualified Bootstrap.NCG.COFF as COFF
import qualified Bootstrap.NCG.ELF as ELF
import Bootstrap.NCG.Object
import qualified Bootstrap.NCG.StackMap as SM
import qualified Bootstrap.NCG.X86_64.Encode as E
import qualified Bootstrap.NCG.X86_64.Fixup as F
import qualified Bootstrap.NCG.X86_64.Layout as Layout
import qualified Bootstrap.NCG.X86_64.Lower as Lower
import Bootstrap.NCG.X86_64.Physical
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive
import qualified Pipeline

-- Exhaustive instruction coverage groups for the llvm-objdump oracle.
-- Every X64Inst constructor, register class (R0..7, R8..15, E0..3,
-- E4..7 byte-REX, E8..15, XMM0..7, XMM8..15), addressing edge case
-- (RSP/R12 SIB, RBP/R13 disp8=0, negative disp8/disp32), all 16 Cond
-- values, and all relocation kinds are represented.
cases :: [(String, [X64Inst])]
cases =
  [ ( "control_basic",
      [ XNop,
        XUd2,
        XCallReg rax,
        XCallReg r11,
        XJmpReg rcx,
        XJmpReg r15,
        XPush rax,
        XPush rbp,
        XPush r12,
        XPush r15,
        XPop r15,
        XPop r12,
        XPop rbp,
        XPop rax,
        XRet
      ]
    ),
    ( "mov_imm_abs",
      [ XMov rax rbx,
        XMov r8 r15,
        XMov r12 rsp,
        XMov (E 0) (E 1),
        XMov (E 8) (E 15),
        XMovImm32 (E 0) 0,
        XMovImm32 (E 7) 0x12345678,
        XMovImm32 (E 12) 0xdeadbeef,
        XMovImm32 rax 42,
        XMovImm32 r11 (0 - 1),
        XMovImm32 r15 (0 - 2147483648),
        XMovAbs rax 0x0123456789abcdef,
        XMovAbs r10 (0 - 9223372036854775807 - 1),
        XMovAbs r15 0x1122334455667788,
        XRet
      ]
    ),
    ( "mem_sib_rbp_r13",
      [ -- Base RAX/R8 disp 0, +disp8, -disp8, +disp32, -disp32
        XLoad 64 rax rbx 0,
        XLoad 64 r8 r9 16,
        XLoad 64 r10 r11 (0 - 16),
        XLoad 64 rax rbx 4096,
        XLoad 64 r14 r15 (0 - 4096),
        -- RSP (4) and R12 (12): must emit SIB 0x24
        XLoad 64 rax rsp 0,
        XLoad 64 r8 rsp 24,
        XLoad 64 r9 rsp (0 - 8),
        XLoad 64 r10 rsp 512,
        XLoad 64 r11 r12 0,
        XLoad 64 r12 r12 32,
        XLoad 64 r13 r12 (0 - 128),
        XLoad 64 r14 r12 (0 - 129),
        -- RBP (5) and R13 (13): disp=0 must encode mod=01 disp8=0
        XLoad 64 rax rbp 0,
        XLoad 64 r8 rbp (0 - 8),
        XLoad 64 r9 rbp 256,
        XLoad 64 r10 r13 0,
        XLoad 64 r11 r13 (0 - 128),
        XLoad 64 r15 r13 1024,
        XRet
      ]
    ),
    ( "mem_widths_and_store_imm",
      [ -- Narrow loads (zero-extending)
        XLoad 32 (E 0) rsp 0,
        XLoad 32 (E 9) r12 8,
        XLoad 16 (E 2) rbp 0,
        XLoad 16 (E 10) r13 (0 - 4),
        XLoad 8 (E 4) rsp 3,
        XLoad 8 (E 11) r12 1000,
        -- Stores at 64/32/16/8 including SPL/BPL/SIL/DIL (4..7) byte REX
        XStore 64 rax rsp 0,
        XStore 64 r14 r12 (0 - 24),
        XStore 32 (E 3) rbp 0,
        XStore 32 (E 12) r13 200,
        XStore 16 (E 5) rsp 16,
        XStore 16 (E 13) r12 0,
        XStore 8 (E 0) rax 0,
        XStore 8 (E 4) rax 1,
        XStore 8 (E 5) rbp 0,
        XStore 8 (E 6) rsp 8,
        XStore 8 (E 7) r12 0,
        XStore 8 (E 14) r13 0,
        -- Immediate stores
        XStoreImm 64 rsp 0 0,
        XStoreImm 64 r12 (0 - 16) (0 - 1),
        XStoreImm 64 r13 0 0x12345678,
        XStoreImm 32 rbp 4 0xdeadbeef,
        XStoreImm 16 r8 2 0x1234,
        XStoreImm 8 r12 0 0xff,
        XRet
      ]
    ),
    ( "lea_forms",
      [ XLea rax rsp 0,
        XLea r8 rsp 64,
        XLea r9 rsp 4096,
        XLea r10 r12 0,
        XLea r11 r12 (0 - 16),
        XLea r12 rbp 0,
        XLea r13 r13 0,
        XLea r14 r13 (0 - 200),
        XLeaIdx rax rbx rcx 1 0,
        XLeaIdx r8 rsp r9 2 16,
        XLeaIdx r10 r12 r12 4 (0 - 8),
        XLeaIdx r11 rbp r15 8 0,
        XLeaIdx r14 r13 r12 8 0,
        XLeaIdx r15 r13 r8 8 512,
        XRet
      ]
    ),
    ( "alu_reg_and_imm",
      [ XAdd rax rcx,
        XAdd r8 r15,
        XAdd (E 0) (E 1),
        XAdd (E 9) (E 10),
        XSub rdx rsi,
        XSub r12 r13,
        XSub (E 2) (E 6),
        XAnd rdi rbx,
        XAnd (E 8) (E 11),
        XOr r10 r11,
        XOr (E 3) (E 7),
        XXor rax rax,
        XXor r15 r15,
        XXor (E 0) (E 0),
        XCmp rax rdx,
        XCmp r8 r9,
        XCmp (E 12) (E 13),
        XTest rax rax,
        XTest r10 r11,
        XTest (E 14) (E 15),
        -- Immediate forms (imm8 vs imm32)
        XAddI rsp 16,
        XAddI rsp 4096,
        XSubI rsp 128,
        XSubI rsp (0 - 128),
        XSubI r12 200,
        XAndI rax 1,
        XAndI r8 0x0000ffff,
        XAndI (E 9) 0x80000000,
        XOrI rcx (0 - 1),
        XOrI r10 0x1000,
        XXorI rdx 63,
        XXorI (E 11) 0x12345678,
        XCmpI rax 0,
        XCmpI r13 (0 - 129),
        XCmpI (E 7) 127,
        XTestI rax 7,
        XTestI (E 0) 0,
        XTestI rcx 1,
        XTestI rsp 2,
        XTestI (E 5) 4,
        XTestI rsi 8,
        XTestI (E 7) 16,
        XTestI r8 64,
        XTestI (E 15) 127,
        XTestI rax 128,
        XTestI rdi 255,
        XTestI r13 2147483647,
        XTestI rax (0 - 1),
        XTestI (E 0) 0x80000000,
        XTestI r9 (0 - 2147483648),
        XTestI (E 12) 0xdeadbeef,
        XRet
      ]
    ),
    ( "mul_div_shift_bits",
      [ XImul rax rbx,
        XImul r8 r15,
        XImul (E 0) (E 9),
        XImulI rax rbx 3,
        XImulI r10 r11 (0 - 128),
        XImulI r12 r13 1000,
        XImulI (E 8) (E 14) 0x12345678,
        XNeg rax,
        XNeg r10,
        XNeg (E 11),
        XNot rcx,
        XNot r12,
        XNot (E 13),
        XCqo,
        XIdiv rbx,
        XIdiv r11,
        XCdq,
        XIdiv (E 9),
        XDiv r12,
        XDiv (E 10),
        XShlI rax 1,
        XShlI r8 63,
        XShlI (E 9) 31,
        XShrI rbx 4,
        XShrI r10 10,
        XShrI (E 11) 16,
        XSarI rcx 63,
        XSarI r12 1,
        XSarI (E 13) 31,
        XShlCL rax,
        XShlCL r14,
        XShrCL rbx,
        XShrCL (E 15),
        XSarCL rdx,
        XSarCL r8,
        XBsr rax rbx,
        XBsr r8 r15,
        XBsr (E 0) (E 12),
        XBsf rcx rdx,
        XBsf r9 r14,
        XBsf (E 3) (E 11),
        XPopcnt rax rdi,
        XPopcnt r10 r11,
        XPopcnt (E 8) (E 15),
        XBswap rax,
        XBswap r12,
        XBswap (E 0),
        XBswap (E 15),
        XRet
      ]
    ),
    ( "cond_set_cmov_ext",
      [ -- SETcc across E0..3, E4..7 (SPL/BPL/SIL/DIL REX!), E8..15
        XSetCC CO (E 0),
        XSetCC CNO (E 1),
        XSetCC CB (E 2),
        XSetCC CAE (E 3),
        XSetCC CE (E 4),
        XSetCC CNE (E 5),
        XSetCC CBE (E 6),
        XSetCC CA (E 7),
        XSetCC CS (E 8),
        XSetCC CNS (E 9),
        XSetCC CP (E 10),
        XSetCC CNP (E 11),
        XSetCC CL (E 12),
        XSetCC CGE (E 13),
        XSetCC CLE (E 14),
        XSetCC CG (E 15),
        -- CMOVcc 64-bit & 32-bit
        XCmov CE rax rbx,
        XCmov CNE r8 r15,
        XCmov CL (E 0) (E 9),
        XCmov CGE r12 r13,
        XCmov CA r10 r11,
        XCmov CO rax rdx,
        -- Zero/sign extensions (including byte REX for E4..7)
        XMovZX8 (E 0) (E 0),
        XMovZX8 (E 1) (E 4),
        XMovZX8 (E 2) (E 6),
        XMovZX8 rax (E 7),
        XMovZX8 r8 (E 15),
        XMovZX16 (E 3) (E 5),
        XMovZX16 r9 (E 12),
        XMovSX8 (E 0) (E 4),
        XMovSX8 rax (E 6),
        XMovSX8 r10 (E 14),
        XMovSX16 (E 1) (E 7),
        XMovSX16 r11 (E 13),
        XMovSXD rax (E 0),
        XMovSXD r12 (E 15),
        XRet
      ]
    ),
    ( "sse2_f64",
      [ XMovSD (XMM 0) (XMM 1),
        XMovSD (XMM 8) (XMM 15),
        XAddSD (XMM 0) (XMM 2),
        XAddSD (XMM 9) (XMM 14),
        XSubSD (XMM 1) (XMM 3),
        XSubSD (XMM 10) (XMM 15),
        XMulSD (XMM 2) (XMM 4),
        XMulSD (XMM 11) (XMM 8),
        XDivSD (XMM 3) (XMM 5),
        XDivSD (XMM 12) (XMM 9),
        XSqrtSD (XMM 4) (XMM 6),
        XSqrtSD (XMM 13) (XMM 15),
        XUcomisd (XMM 0) (XMM 1),
        XUcomisd (XMM 14) (XMM 15),
        XXorPD (XMM 0) (XMM 0),
        XXorPD (XMM 15) (XMM 15),
        -- SSE2 load/store/memory-source with RSP, R12, RBP, R13
        XLoad 64 (XMM 0) rsp 0,
        XLoad 64 (XMM 15) r12 (0 - 16),
        XStore 64 (XMM 1) rbp 0,
        XStore 64 (XMM 14) r13 256,
        XAddSDM (XMM 0) rsp 8,
        XSubSDM (XMM 15) r12 0,
        XMulSDM (XMM 7) rbp 0,
        XDivSDM (XMM 8) r13 (0 - 32),
        XUcomisdM (XMM 15) rsp 512,
        -- GP <-> XMM conversions and bitcasts
        XCvtsi2sd (XMM 0) rax,
        XCvtsi2sd (XMM 15) r12,
        XCvtsi2sd (XMM 3) (E 9),
        XCvttsd2si rax (XMM 0),
        XCvttsd2si r13 (XMM 15),
        XCvttsd2si (E 10) (XMM 8),
        XMovqToXmm (XMM 0) rax,
        XMovqToXmm (XMM 15) r11,
        XMovqFromXmm rax (XMM 0),
        XMovqFromXmm r12 (XMM 15),
        XRet
      ]
    ),
    ( "branches_and_relocs",
      [ XLabel 0,
        XCmpI rax 0,
        XJcc CE 2,
        XJcc CL 1,
        XJcc CA 2,
        XLeaSym r10 "mlf_nursery_fast",
        XLoadGotSym r11 "external_global",
        XCallSym "external_callee",
        XJmp 2,
        XLabel 1,
        XSubI rax 1,
        XJcc CNE 0,
        XJmpSym "tail_target",
        XLabel 2,
        XRet
      ]
    ),
    ( "pr_b3d1_rbp_mem_ops",
      [ XLeaIdx rax rbx rbp 8 0,
        XLeaIdx rbp rbp rbp 8 0,
        XLeaIdx r10 r13 rbp 4 (0 - 8),
        XLeaIdx r12 r12 rbp 8 0,
        XLeaIdx r13 r13 rbp 8 16,
        XLeaIdx rax r12 r13 4 0,
        XMovZX8 (E 0) (E 5),
        XMovZX8 (E 5) (E 5),
        XMovZX8 rax (E 5),
        XMovSX8 (E 0) (E 5),
        XMovSX8 rbp (E 5),
        XStore 8 (E 5) rbp 0,
        XSetCC CE (E 5),
        XCallReg rbp,
        XJmpReg rbp,
        XStoreImm 64 rbp 0 (0 - 2147483648),
        XStoreImm 64 rbp 8 2147483647,
        XStoreImm 64 r12 0 42,
        XStoreImm 64 r13 0 (0 - 1),
        XStoreImm 32 rbp 0 0x80000000,
        XStoreImm 32 r12 0 0x80000000,
        XStoreImm 16 rbp 0 0xffff,
        XStoreImm 16 r13 0 0xffff,
        XStoreImm 8 rbp 0 0xff,
        XStoreImm 8 r12 0 0xff,
        XStoreImm 8 r13 0 0xff,
        XCmpRM r11 r10 8,
        XCmpRM rax rbp 0,
        XCmpRM r12 r12 0,
        XCmpRM r13 r13 0,
        XCmpRM rbx rsp 16,
        XCmpRM rbp r12 0,
        XCmpRM r12 r13 8,
        XSubRM rcx r10 16,
        XSubRM rbp rbp 0,
        XSubRM r12 r12 0,
        XSubRM r13 r13 0,
        XSubRM rax rsp 8,
        XSubRM r12 rbp 0,
        XSubRM r13 r12 16,
        XOrMR r10 0 r11,
        XOrMR rbp 0 rax,
        XOrMR r12 0 r12,
        XOrMR r13 0 r13,
        XOrMR rsp 16 rbx,
        XOrMR r12 8 r13,
        XOrMR r13 0 rbp,
        XOrMRIdx r10 rcx 8 0 r11,
        XOrMRIdx rbp rbx 8 0 rax,
        XOrMRIdx r13 r12 8 0 r14,
        XOrMRIdx r12 r13 4 16 r15,
        XOrMRIdx rsp rdx 2 256 rdi,
        XOrMRIdx r8 r9 1 (0 - 8) rbp,
        XRet
      ]
    )
  ]

threadBlocks :: [[X64Inst]] -> [X64Inst]
threadBlocks blocks =
  let append (Layout.Blocks hops rev) block =
        Layout.finishBlock hops (L.foldlStrict (\xs i -> i : xs) rev block)
   in Layout.threadJumps (L.foldlStrict append (Layout.Blocks IM.empty []) blocks)

-- Verify Layout.fallthrough and Layout.threadJumps transformations.
checkLayout :: Bool
checkLayout =
  let raw =
        [ XLabel 0,
          XMov rax rax,
          XMov (E 0) (E 0),
          XMovSD (XMM 3) (XMM 3),
          XMov r8 r9,
          XMov r9 r8,
          XJcc CE 1,
          XJmp 2,
          XLabel 1,
          XAddI rax 1,
          XJmp 2,
          XLabel 2,
          XRet
        ]
      cleaned = Layout.fallthrough raw
      matches = case cleaned of
        [ XLabel 0,
          XMov (E 0) (E 0),
          XMov (R 8) (R 9),
          XJcc CNE 2,
          XLabel 1,
          XAddI (R 0) 1,
          XLabel 2,
          XRet
          ] -> True
        _ -> False
      -- Test jump threading on an empty forwarding block (label 10 -> label 20).
      threaded = threadBlocks [[XLabel 0, XJmp 10], [XLabel 10, XJmp 20], [XLabel 20, XRet]]
      threadOK = case threaded of
        [XLabel 0, XJmp 20, XLabel 20, XRet] -> True
        _ -> False
      wideLimit = case F.layout 2147483642 IM.empty [XJmp 1] of
        Right (size, _) -> size == 2147483647 && isLeft (F.layout 2147483642 IM.empty [XJcc CE 1])
        Left _ -> False
   in matches && threadOK && wideLimit

-- Two full-word loads at distinct offsets followed by the same copy and
-- back edge. The slow comparison falls through to the original arms.
checkFieldChoice :: Bool
checkFieldChoice =
  let choose c a b = [XLabel 0, XCmp rdi rdx, XJcc c a, XJmp b]
      slow = [XLabel 3, XCmp rax rcx, XJcc CB 2, XJmp 1]
      arm label base tmp off k = [XLabel label, XLoad 64 tmp base off, XMov base tmp, XJmp k]
      left = arm 2 rsi rax 16 0
      right = arm 1 rsi rax 24 0
      hot = choose CB 2 1
      result = Layout.fallthrough (threadBlocks [hot, slow, right, left])
      selected = case result of
        [ XLabel 0,
          XCmp (R 7) (R 2),
          XLea (R 0) (R 6) delta,
          XCmov CB (R 6) (R 0),
          XLoad 64 (R 0) (R 6) 24,
          XMov (R 6) (R 0),
          XJmp 0,
          XLabel 3,
          XCmp (R 0) (R 1),
          XJcc CB 2,
          XLabel 1,
          XLoad 64 (R 0) (R 6) 24,
          XMov (R 6) (R 0),
          XJmp 0,
          XLabel 2,
          XLoad 64 (R 0) (R 6) 16,
          XMov (R 6) (R 0),
          XJmp 0
          ] -> delta == (0 - 8)
        _ -> False
      reverseOrder = case threadBlocks [choose CGE 1 2, slow, arm 2 r12 r9 0 0, arm 1 r12 r9 2147483647 0] of
        XLabel 0 : XCmp _ _ : XLea (R 9) (R 12) 2147483647 : XCmov CGE (R 12) (R 9) : XLoad 64 (R 9) (R 12) 0 : _ -> True
        _ -> False
      kept blocks = case threadBlocks blocks of
        XLabel 0 : XCmp _ _ : XJcc CB 2 : XJmp 1 : _ -> True
        _ -> False
      unsafe base tmp = kept [hot, slow, arm 1 base tmp 24 0, arm 2 base tmp 16 0]
      mismatch block = kept [hot, slow, right, block]
      missing = threadBlocks [hot, slow, arm 1 rsi rax 24 9, arm 2 rsi rax 16 9]
      forwarded = case threadBlocks [[XLabel 0, XJmp 4], [XLabel 4, XJmp 1], right] of
        [XLabel 0, XJmp 1, XLabel 1, XLoad 64 _ _ 24, XMov _ _, XJmp 0] -> True
        _ -> False
   in selected
        && reverseOrder
        && forwarded
        && isLeft (Layout.positionBranches missing)
        && kept [hot, right, left]
        && kept [hot, slow, arm 1 rsi rax (0 - 1) 0, arm 2 rsi rax 2147483647 0]
        && unsafe rsp rax
        && unsafe rsi rsp
        && unsafe rsi rsi
        && unsafe rsi (R 16)
        && L.all
          mismatch
          [ arm 2 rsi rax 24 0,
            arm 2 rsi rax 16 3,
            arm 2 rsi rdx 16 0,
            arm 2 rdi rax 16 0,
            arm 2 rsi rax 2147483648 0,
            arm 2 rsi rax (0 - 2147483648) 0,
            [XLabel 2, XLoad 32 eax rsi 16, XMov rsi rax, XJmp 0],
            [XLabel 2, XLoad 64 rax rsi 16, XMov (E 6) eax, XJmp 0],
            [XLabel 2, XLoad 64 rdx rsi 16, XMov rsi rax, XJmp 0],
            [XLabel 2, XLoad 64 rax rsi 16, XMov rsi rax, XStore 64 rax rdi 8, XJmp 0],
            [XLabel 2, XPush rax, XLoad 64 rax rsi 16, XMov rsi rax, XJmp 0],
            [XLabel 2, XLoad 64 rax rsi 16, XTest rax rax, XMov rsi rax, XJmp 0]
          ]

isLeft :: forall a b. Either a b -> Bool
isLeft x = case x of
  Left _ -> True
  Right _ -> False

-- Comprehensive rejection suite for malformed instructions & fixups.
checkRejects :: Bool
checkRejects =
  L.all
    isLeft
    [ E.encode (XLabel 0) 0,
      E.encode (XMov (R 16) rax) 0,
      E.encode (XMov rax (R (0 - 1))) 0,
      E.encode (XMov rax (E 0)) 0,
      E.encode (XMov (VInt 1) rax) 0,
      E.encode (XMov (VE 1) (E 0)) 0,
      E.encode (XMovSD (VFloat 1) (XMM 0)) 0,
      E.encode (XMovSD (XMM 16) (XMM 0)) 0,
      E.encode (XCallReg rsp) 0,
      E.encode (XJmpReg rsp) 0,
      E.encode (XPop rsp) 0,
      E.encode (XLeaSym rsp "sym") 0,
      E.encode (XLeaSym rax "") 0,
      E.encode (XCallSym "") 0,
      E.encode (XJmpSym "") 0,
      E.encode (XLeaIdx rax rbx rsp 8 0) 0,
      E.encode (XLeaIdx rax rbx rcx 3 0) 0,
      E.encode (XLoadIdx 64 rax rbx rsp) 0,
      E.encode (XLoadIdx 64 (XMM 0) r12 rsp) 0,
      E.encode (XStoreIdx 64 (XMM 15) rbp rsp) 0,
      E.encode (XLoadIdx 32 (XMM 0) rax rcx) 0,
      E.encode (XStoreIdx 64 (XMM 16) rax rcx) 0,
      E.encode (XLoadIdx 64 (VFloat 0) rax rcx) 0,
      E.encode (XStoreIdx 64 (XMM 0) (XMM 1) rdx) 0,
      E.encode (XStoreIdx 32 (E 1) r13 rsp) 0,
      E.encode (XLoadIdx 16 (E 1) (E 3) rcx) 0,
      E.encode (XStoreIdx 64 (E 1) r12 r13) 0,
      E.encode (XLoadIdx 24 (E 2) r13 r12) 0,
      E.encode (XTest8 rax (E 3)) 0,
      E.encode (XLea rax rbx 2147483648) 0,
      E.encode (XMovImm32 rax 2147483648) 0,
      E.encode (XMovImm32 rax (0 - 2147483649)) 0,
      E.encode (XAddI rax 2147483648) 0,
      E.encode (XTestI rax 2147483648) 0,
      E.encode (XTestI (R 16) 1) 0,
      E.encode (XTestI (XMM 0) 7) 0,
      E.encode (XTestI (VInt 0) 0) 0,
      E.encode (XShlI (E 0) 32) 0,
      E.encode (XShlI rax 64) 0,
      E.encode (XShrI rax (0 - 1)) 0,
      E.encode (XSetCC CE rax) 0,
      E.encode (XMovSXD (E 0) (E 1)) 0,
      E.encode (XMovSXD rax rbx) 0,
      E.encode (XLoad 64 (E 0) rsp 0) 0,
      E.encode (XLoad 32 rax rsp 0) 0,
      E.encode (XLoad 16 (XMM 0) rsp 0) 0,
      E.encode (XStore 8 rax rsp 0) 0,
      E.encode (XStoreImm 64 rsp 0 2147483648) 0,
      E.encode (XStoreImm 12 rsp 0 0) 0,
      E.encode (XCmpRM (E 0) r10 8) 0,
      E.encode (XSubRM rcx (E 10) 16) 0,
      E.encode (XOrMR (E 10) 0 r11) 0,
      E.encode (XOrMR r10 0 (E 11)) 0,
      E.encode (XOrMRIdx r10 rsp 8 0 r11) 0,
      E.encode (XOrMRIdx r10 rcx 3 0 r11) 0,
      E.encode (XOrMRIdx (E 10) rcx 8 0 r11) 0,
      E.encode (XOrMRIdx r10 (E 1) 8 0 r11) 0,
      E.encode (XOrMRIdx r10 rcx 8 0 (E 11)) 0,
      E.encode (XOrMRIdx r10 rcx 8 2147483648 r11) 0,
      E.encode (XMovqToXmm rax (XMM 0)) 0,
      E.encode (XMovqFromXmm (XMM 0) rax) 0,
      E.encode (XJmp 0) 2147483648,
      E.encode (XJmp 0) (0 - 2147483649),
      E.encode (XJcc CE 0) 2147483648,
      E.encodeShort (XJmp 0) (0 - 129),
      E.encodeShort (XJcc CNE 0) 128,
      E.encodeShort (XJmpSym "outside") 0
    ]
    && L.all
      isLeft
      [ F.encodeFunction F.emptyCode [],
        F.encodeFunction F.emptyCode [XLabel 1, XLabel 1, XRet],
        F.encodeFunction F.emptyCode [XJmp 99, XRet],
        F.encodeFunction F.emptyCode [XJmp 1, XLabel 1]
      ]
    && rejected "duplicate label 1" [XLabel 1, XLabel 1, XRet]
    && rejected "unbound machine label 99" [XJcc CE 99, XRet]
    && rejected "branch beyond function" [XJmp 1, XLabel 1]
    -- Complete wide layout before demanding targets, then report the
    -- first invalid branch even if a later target is itself undefined.
    && rejected "duplicate label 1" [XJmp (panic "premature target"), XLabel 1, XLabel 1, XRet]
    && rejected "unbound machine label 99" [XJcc CE 99, XJmp (panic "later target"), XRet]
    && rejected "branch beyond function" [XJmp 1, XJcc CE 99, XLabel 1]
  where
    rejected message insts = case Layout.positionBranches insts of
      Left err -> eqString message err
      Right _ -> False

hexDigit :: Int -> String
hexDigit d = stringSlice "0123456789abcdef" d 1

hexByte :: Int -> String
hexByte b = hexDigit (andInt (unsignedShiftRInt b 4) 15) ++ hexDigit (andInt b 15)

bytesToHex :: [Int] -> String
bytesToHex bs = concatStringList (L.map hexByte bs)

-- Independent signed-byte limits. Padding is made of single-byte NOPs.
-- A backward branch with 127 NOPs needs a displacement of -132 (JMP)
-- or -133 (Jcc) once it has fallen back to its near encoding.
checkShortBranches :: Bool
checkShortBranches =
  let encode insts = case Layout.positionBranches insts of
        Left err -> panic err
        Right ready -> case F.encodePositioned F.emptyCode ready of
          Left err -> panic err
          Right output -> output
      forward inst n width =
        bytesToHex (L.take width (F.codeToBytes (encode (inst : L.append (L.replicate n XNop) [XLabel 1, XRet]))))
      backward inst n =
        bytesToHex (L.drop n (F.codeToBytes (encode (XLabel 1 : L.append (L.replicate n XNop) [inst]))))
      -- The outer jump spans 128 bytes in the wide layout. Its final
      -- displacement of 124 still uses rel32 after the inner Jcc shrinks.
      nested = encode (XJmp 9 : XJcc CE (0 - 1) : XLabel (0 - 1) : L.append (L.replicate 122 XNop) [XLabel 9, XRet])
      -- The first JP must still skip the true result when JE inverts.
      ordered a b =
        let code = Layout.fallthrough [XJcc CP 2, XJcc CE 1, XJmp 2, XLabel a, XRet, XLabel b, XRet]
         in bytesToHex (F.codeToBytes (encode code))
      mixed = encode [XLabel 0, XJcc CNE 2, XCallSym "via", XJmp 0, XLabel 1, XLabel 2, XJmpSym "end"]
      relocations = case mixed of
        F.Code 14 _ (F.Fixup 10 tailName F.RelPC32 (F.Fixup 3 callName F.RelPC32 F.NoFixups)) -> eqString tailName "end" && eqString callName "via"
        _ -> False
   in eqString (forward (XJmp 1) 127 2) "eb7f"
        && eqString (forward (XJmp 1) 128 5) "e980000000"
        && eqString (forward (XJcc CNE 1) 127 2) "757f"
        && eqString (forward (XJcc CNE 1) 128 6) "0f8580000000"
        && eqString (backward (XJmp 1) 126) "eb80"
        && eqString (backward (XJmp 1) 127) "e97cffffff"
        && eqString (backward (XJcc CE 1) 126) "7480"
        && eqString (backward (XJcc CE 1) 127) "0f847bffffff"
        && eqString (bytesToHex (L.take 7 (F.codeToBytes nested))) "e97c0000007400"
        && eqString (ordered 1 2) "7a037501c3c3"
        && eqString (ordered 2 1) "7a027401c3c3"
        && eqString (forward (XJcc CP 1) 128 6) "0f8a80000000"
        && eqString (backward (XJcc CNP 1) 126) "7b80"
        && isLeft (F.encodeFunction F.emptyCode [XJcc CP 2, XJcc CE 1, XJmp 1, XLabel 1, XRet])
        && eqString (bytesToHex (F.codeToBytes mixed)) "7507e800000000ebf7e900000000"
        && relocations

relocName :: F.Relocation -> String
relocName r = case r of
  F.RelPC32 -> "PLT32"
  F.RipRel32 -> "PC32"
  F.GotRel32 -> "GOTPCRELX"
  F.Absolute64 -> "ABS64"

formatFixups :: F.Fixups -> [String] -> [String]
formatFixups fs acc = case fs of
  F.NoFixups -> acc
  F.Fixup off sym kind rest ->
    formatFixups rest ((showInt off ++ ":" ++ relocName kind ++ ":" ++ sym) : acc)

joinComma :: [String] -> String
joinComma xs = case xs of
  [] -> ""
  [a] -> a
  a : rest -> a ++ "," ++ joinComma rest

emitCodeLine :: String -> F.Code -> Either String String
emitCodeLine name code@(F.Code total _ fixups) =
  let bytes = F.codeToBytes code
   in if L.length bytes /= total
        then Left (name ++ ": codeToBytes length mismatch")
        else Right (name ++ "|" ++ bytesToHex bytes ++ "|" ++ joinComma (formatFixups fixups []))

emitCase :: (String, [X64Inst]) -> Either String String
emitCase (name, insts) = case F.encodeFunction F.emptyCode insts of
  Left err -> Left (name ++ ": " ++ err)
  Right code -> emitCodeLine name code

-- Verify non-zero starting Code offset, consecutive multi-function encoding,
-- exact fixup offsets (4, 16, 31), second function's backward JNE (-17), and
-- writeCodeToByteArray byte-for-byte parity with codeToBytes.
checkByteArrayAndConsecutive :: IO ()
checkByteArrayAndConsecutive =
  let f1 = [XMov rax rdi, XCallSym "first_ext", XAddI rax 1, XRet]
      f2 = [XLabel 0, XLeaSym r10 "second_sym", XCmpI rax 0, XJcc CNE 0, XJmpSym "tail_ext"]
   in case F.encodeFunction F.emptyCode f1 of
        Left err -> panic ("consecutive f1: " ++ err)
        Right c1@(F.Code off1 _ _) -> case F.encodeFunction c1 f2 of
          Left err -> panic ("consecutive f2: " ++ err)
          Right c2@(F.Code total _ fixups) ->
            let expected = F.codeToBytes c2
                fixupOffsets fs acc = case fs of
                  F.NoFixups -> acc
                  F.Fixup off _ _ rest -> fixupOffsets rest (off : acc)
                offsetsOK = case fixupOffsets fixups [] of
                  [4, 16, 31] -> True
                  _ -> False
                -- f2 starts at byte 13: XLeaSym (7B) + XCmpI (4B) + XJcc (6B: 0F 85 rel32).
                -- JNE rel32 sits at bytes 26..29 and must equal -17 (0xef 0xff 0xff 0xff).
                byteAt idx xs = case xs of
                  [] -> 0 - 1
                  b : more -> if idx == 0 then b else byteAt (idx - 1) more
                jneOK =
                  byteAt 24 expected
                    == 0x0f
                    && byteAt 25 expected
                    == 0x85
                    && byteAt 26 expected
                    == 0xef
                    && byteAt 27 expected
                    == 0xff
                    && byteAt 28 expected
                    == 0xff
                    && byteAt 29 expected
                    == 0xff
             in if off1 /= 13 || total /= 35 || L.length expected /= 35 || L.not offsetsOK || L.not jneOK
                  then panic "consecutive Code offset, fixup offset, or JNE displacement check failed"
                  else do
                    let pad = 7
                    buf <- newByteArray (pad + total) 0xaa
                    F.writeCodeToByteArray buf pad c2
                    let check i xs = case xs of
                          [] -> ioReturn ()
                          b : more -> do
                            actual <- readByteArray buf (pad + i)
                            if actual /= b
                              then panic ("writeCodeToByteArray mismatch at " ++ showInt i)
                              else check (i + 1) more
                    check 0 expected
                    pre <- readByteArray buf (pad - 1)
                    if pre /= 0xaa then panic "writeCodeToByteArray clobbered prefix byte" else ioReturn ()

-- Exact raw-byte and instSize verification for PR-B3d-1 RBP, BPL, SIB,
-- StoreImm boundary, and x86-64-v2 memory-operand ALU encodings.
checkPrB3d1Encodings :: Bool
checkPrB3d1Encodings =
  let eqBytes a b = case (a, b) of
        ([], []) -> True
        (x : xs, y : ys) -> x == y && eqBytes xs ys
        _ -> False
      check (inst, want) = case E.encodeBytes inst 0 of
        Right got -> eqBytes got want && L.length got == instSize inst
        Left _ -> False
   in L.all
        check
        [ -- REX.W F7 /5, with REX.B for r8 through r15.
          (XImul1 (R 0), [0x48, 0xf7, 0xe8]),
          (XImul1 (R 1), [0x48, 0xf7, 0xe9]),
          (XImul1 (R 2), [0x48, 0xf7, 0xea]),
          (XImul1 (R 3), [0x48, 0xf7, 0xeb]),
          (XImul1 (R 4), [0x48, 0xf7, 0xec]),
          (XImul1 (R 5), [0x48, 0xf7, 0xed]),
          (XImul1 (R 6), [0x48, 0xf7, 0xee]),
          (XImul1 (R 7), [0x48, 0xf7, 0xef]),
          (XImul1 (R 8), [0x49, 0xf7, 0xe8]),
          (XImul1 (R 9), [0x49, 0xf7, 0xe9]),
          (XImul1 (R 10), [0x49, 0xf7, 0xea]),
          (XImul1 r11, [0x49, 0xf7, 0xeb]),
          (XImul1 (R 12), [0x49, 0xf7, 0xec]),
          (XImul1 (R 13), [0x49, 0xf7, 0xed]),
          (XImul1 (R 14), [0x49, 0xf7, 0xee]),
          (XImul1 (R 15), [0x49, 0xf7, 0xef]),
          (XMovZX8 (E 0) (E 5), [0x40, 0x0f, 0xb6, 0xc5]),
          (XMovSX8 (E 0) (E 5), [0x40, 0x0f, 0xbe, 0xc5]),
          (XStore 8 (E 5) rbp 0, [0x40, 0x88, 0x6d, 0x00]),
          (XSetCC CE (E 5), [0x40, 0x0f, 0x94, 0xc5]),
          -- Mod=01 + disp8=0 for BP/R13. REX.X keeps R12 a real index.
          (XLoadIdx 64 rax rbp r12, [0x4a, 0x8b, 0x44, 0xe5, 0x00]),
          (XStoreIdx 64 r14 r13 r12, [0x4f, 0x89, 0x74, 0xe5, 0x00]),
          (XLoadIdx 64 (XMM 0) rax rcx, [0xf2, 0x0f, 0x10, 0x04, 0xc8]),
          (XStoreIdx 64 (XMM 3) rbp rdx, [0xf2, 0x0f, 0x11, 0x5c, 0xd5, 0x00]),
          (XLoadIdx 64 (XMM 8) rsp rbx, [0xf2, 0x44, 0x0f, 0x10, 0x04, 0xdc]),
          (XStoreIdx 64 (XMM 4) r12 rax, [0xf2, 0x41, 0x0f, 0x11, 0x24, 0xc4]),
          (XLoadIdx 64 (XMM 1) rbp r12, [0xf2, 0x42, 0x0f, 0x10, 0x4c, 0xe5, 0x00]),
          (XStoreIdx 64 (XMM 15) r13 r12, [0xf2, 0x47, 0x0f, 0x11, 0x7c, 0xe5, 0x00]),
          (XLoadIdx 32 (E 1) rsp rbx, [0x8b, 0x0c, 0x9c]),
          (XStoreIdx 32 (E 8) r12 rbp, [0x45, 0x89, 0x04, 0xac]),
          (XLoadIdx 16 (E 9) r12 r13, [0x47, 0x0f, 0xb7, 0x0c, 0x6c]),
          (XStoreIdx 16 (E 1) rbx rdx, [0x66, 0x89, 0x0c, 0x53]),
          (XStoreIdx 16 (E 8) rbp r12, [0x66, 0x46, 0x89, 0x44, 0x65, 0x00]),
          (XLoadIdx 8 (E 7) rbp rcx, [0x0f, 0xb6, 0x7c, 0x0d, 0x00]),
          (XStoreIdx 8 (E 5) rax rbx, [0x40, 0x88, 0x2c, 0x18]),
          (XTest8 (E 0) (E 5), [0x40, 0x84, 0xe8]),
          (XTest8 (E 15) (E 12), [0x45, 0x84, 0xe7]),
          (XLeaIdx rax rbx rbp 8 0, [0x48, 0x8d, 0x04, 0xeb]),
          (XLeaIdx r12 r12 rbp 8 0, [0x4d, 0x8d, 0x24, 0xec]),
          (XLeaIdx r13 r13 rbp 8 16, [0x4d, 0x8d, 0x6c, 0xed, 0x10]),
          (XLeaIdx rax r12 r13 4 0, [0x4b, 0x8d, 0x04, 0xac]),
          (XCallReg rbp, [0xff, 0xd5]),
          (XJmpReg rbp, [0xff, 0xe5]),
          (XCmpRM r11 r10 8, [0x4d, 0x3b, 0x5a, 0x08]),
          (XCmpRM rbp r12 0, [0x49, 0x3b, 0x2c, 0x24]),
          (XCmpRM r12 r13 8, [0x4d, 0x3b, 0x65, 0x08]),
          (XSubRM rcx r10 16, [0x49, 0x2b, 0x4a, 0x10]),
          (XSubRM r12 rbp 0, [0x4c, 0x2b, 0x65, 0x00]),
          (XSubRM r13 r12 16, [0x4d, 0x2b, 0x6c, 0x24, 0x10]),
          (XOrMR r10 0 r11, [0x4d, 0x09, 0x1a]),
          (XOrMR r12 8 r13, [0x4d, 0x09, 0x6c, 0x24, 0x08]),
          (XOrMR r13 0 rbp, [0x49, 0x09, 0x6d, 0x00]),
          (XOrMRIdx r10 rcx 8 0 r11, [0x4d, 0x09, 0x1c, 0xca]),
          (XOrMRIdx rbp rbx 8 0 rax, [0x48, 0x09, 0x44, 0xdd, 0x00]),
          (XOrMRIdx r13 r12 8 0 r14, [0x4f, 0x09, 0x74, 0xe5, 0x00]),
          (XOrMRIdx r12 r13 4 16 r15, [0x4f, 0x09, 0x7c, 0xac, 0x10]),
          (XStoreImm 64 rbp 0 (0 - 2147483648), [0x48, 0xc7, 0x45, 0x00, 0x00, 0x00, 0x00, 0x80]),
          (XStoreImm 32 r12 0 0x80000000, [0x41, 0xc7, 0x04, 0x24, 0x00, 0x00, 0x00, 0x80]),
          (XStoreImm 16 r13 0 0xffff, [0x66, 0x41, 0xc7, 0x45, 0x00, 0xff, 0xff]),
          (XStoreImm 8 r12 0 0xff, [0x41, 0xc6, 0x04, 0x24, 0xff]),
          (XStoreImm 8 r13 0 0xff, [0x41, 0xc6, 0x45, 0x00, 0xff])
        ]

-- The indirect caller links without stubs. Fixed leaf instructions keep
-- the map-free byte oracle independent of register allocation and layout.
emitRetainElf :: IO ()
emitRetainElf =
  let name = "indirect_target_swap"
      build = do
        x <- Lower.lowerPositioned ABISysV64 (\_ -> Nothing) Pipeline.fnIndirectSwap
        a <- ArmLower.lowerPositionedFor ArmFrame.LinuxAAPCS64 Pipeline.fnIndirectSwap
        xm <- ELF.addX86_64Positioned name Exported x ELF.emptyX86_64Object
        am <- ELF.addPositioned name Exported a ELF.emptyObject
        xp <- ELF.addX86_64Function "leaf" Exported [XRet] ELF.emptyX86_64Object
        ap <- ELF.addFunction "leaf" Exported [Arm.ARet] ELF.emptyObject
        Right (xm, am, xp, ap)
      check action = do
        result <- action
        case result of
          Left err -> panic err
          Right () -> ioReturn ()
   in case build of
        Left err -> panic err
        Right (xm, am, xp, ap) -> do
          check (ELF.writeX86_64Object "retain-x86_64.o" xm)
          check (ELF.writeObject "retain-aarch64.o" am)
          check (ELF.writeX86_64Object "plain-x86_64.o" xp)
          check (ELF.writeObject "plain-aarch64.o" ap)

-- Emit a real ELF64 EM_X86_64 object using Bootstrap.NCG.ELF, exercising:
--   * local RipRel32 -> stays LEA (0x8d) + R_X86_64_PC32
--   * external RipRel32 -> rewritten to MOV (0x8b) + R_X86_64_REX_GOTPCRELX
--   * direct call/jmp -> R_X86_64_PLT32
--   * lowered SysV64 functions (private dual-return worker + nursery bump)
--   * .data.rel.ro and .data zeroed pointer slots with signed r_addend
--   * rejection of RelPC32 branch targeting a data symbol
emitRealElf :: IO ()
emitRealElf =
  let privDecl = Pipeline.stage3bPrivateDualTypes
      built = do
        pPriv <- Lower.lowerPositioned ABISysV64 privDecl Pipeline.fnPrivDual
        pCall <- Lower.lowerPositioned ABISysV64 privDecl Pipeline.fnCallPrivDual
        pGcF <- Lower.lowerPositioned ABISysV64 privDecl Pipeline.fnPrivDualGcF
        pCallFF <- Lower.lowerPositioned ABISysV64 privDecl Pipeline.fnCallPrivDualFF
        pBump <- Lower.lowerPositioned ABISysV64 privDecl Pipeline.fnBumpBatch
        o0 <-
          ELF.addX86_64Function
            "local_helper"
            Local
            [ XLeaSym rax "local_ro",
              XLeaSym r10 "ext_data",
              XCallSym "exported_fn",
              XRet
            ]
            ELF.emptyX86_64Object
        o1 <-
          ELF.addX86_64Function
            "exported_fn"
            Exported
            [ XLeaSym rdi "exported_ro",
              XLeaSym r12 "ext_data_hi",
              XJmpSym "ext_tail"
            ]
            o0
        o2 <- ELF.addX86_64Positioned "mlf.parts.pair" Local pPriv o1
        o3 <- ELF.addX86_64Positioned "call_priv_dual" Exported pCall o2
        o3a <- ELF.addX86_64Positioned "mlf.parts.gc_f" Local pGcF o3
        o3b <- ELF.addX86_64Positioned "call_priv_dual_ff" Exported pCallFF o3a
        o4 <- ELF.addX86_64Positioned "bump_batch" Exported pBump o3b
        oRbp <- ELF.addX86_64Function "rbp_got" Exported [XLeaSym rbp "ext_rbp_sym", XRet] o4
        o5 <- ELF.addX86_64Static (Static "local_ro" Local ReadOnly 8 [Pointer "exported_fn" (0 - 16)]) oRbp
        o6 <- ELF.addX86_64Static (Static "exported_ro" Exported ReadOnly 8 [Pointer "local_helper" 8, Pointer "ext_data" 0]) o5
        ELF.addX86_64Static (Static "rw_state" Local Writable 8 [Pointer "local_ro" 0, Word64 0x1122334455667788]) o6
   in case built of
        Left err -> panic ("real ELF build failed: " ++ err)
        Right obj -> do
          -- Branch to data symbol must be rejected by ELF.x86_64ObjectBytes.
          case ELF.addX86_64Function "bad_call_data" Local [XCallSym "local_ro"] obj of
            Left err -> panic err
            Right badObj -> do
              res <- ELF.x86_64ObjectBytes badObj
              case res of
                Left _ -> ioReturn ()
                Right _ -> panic "ELF x86_64 RelPC32 call to data accepted"
          case ELF.addX86_64Function "bad_jmp_data" Local [XJmpSym "local_ro"] obj of
            Left err -> panic err
            Right badObj -> do
              res <- ELF.x86_64ObjectBytes badObj
              case res of
                Left _ -> ioReturn ()
                Right _ -> panic "ELF x86_64 RelPC32 jmp to data accepted"
          -- P2-A: hand-crafted non-LEA bytes (b8 8d 00 00 00 90 c3 = mov eax, 141; nop; ret)
          -- with Fixup 3 "ext" RipRel32 must be rejected rather than patching immediate 0x8d -> 0x8b.
          let forgedLo = 0xb8 + shiftLInt 0x8d 8 + shiftLInt 0x90 40
              forgedCode = F.Code 7 (F.CodeWide 7 forgedLo 0xc3 F.CodeEnd) (F.Fixup 3 "ext" F.RipRel32 F.NoFixups)
              forgedObj = ELF.X86_64Object M.empty forgedCode ELF.emptyBlob ELF.emptyBlob SM.emptyStackMapSection
              oobCode = F.Code 7 (F.CodeWide 7 forgedLo 0xc3 F.CodeEnd) (F.Fixup 5 "ext" F.RipRel32 F.NoFixups)
              oobObj = ELF.X86_64Object M.empty oobCode ELF.emptyBlob ELF.emptyBlob SM.emptyStackMapSection
          forgedRes <- ELF.x86_64ObjectBytes forgedObj
          case forgedRes of
            Left _ -> ioReturn ()
            Right _ -> panic "ELF x86_64 accepted forged non-LEA RipRel32 rewrite"
          oobRes <- ELF.x86_64ObjectBytes oobObj
          case oobRes of
            Left _ -> ioReturn ()
            Right _ -> panic "ELF x86_64 accepted out-of-bounds RipRel32 fixup"
          -- Verify ELF GOT rewrite for `lea rbp, [rip+ext_rbp_sym]` structurally in
          -- .text, .rela.text, .symtab, and .strtab (not via a whole-file byte scan).
          case ELF.addX86_64Function "rbp_got" Exported [XLeaSym rbp "ext_rbp_sym", XRet] ELF.emptyX86_64Object of
            Left err -> panic ("rbp_got build failed: " ++ err)
            Right rbpObj -> do
              rbpRes <- ELF.x86_64ObjectBytes rbpObj
              case rbpRes of
                Left err -> panic ("rbp_got encode failed: " ++ err)
                Right rbpBytes -> do
                  len <- lengthByteArray rbpBytes
                  let readLE off count acc shift =
                        if count == 0
                          then ioReturn acc
                          else do
                            b <- readByteArray rbpBytes off
                            readLE (off + 1) (count - 1) (orInt acc (shiftLInt b shift)) (shift + 8)
                      readU32LE off = readLE off 4 0 0
                      readU64LE off = readLE off 8 0 0
                      checkBytesAt off ps = case ps of
                        [] -> ioReturn True
                        b : rest -> do
                          got <- readByteArray rbpBytes off
                          if got == b then checkBytesAt (off + 1) rest else ioReturn False
                      checkCStr off idx want =
                        if idx >= stringLength want
                          then do
                            nul <- readByteArray rbpBytes (off + idx)
                            ioReturn (nul == 0)
                          else do
                            got <- readByteArray rbpBytes (off + idx)
                            if got == stringCodeAt want idx
                              then checkCStr off (idx + 1) want
                              else ioReturn False
                  shoff <- readU64LE 40
                  if shoff + 11 * 64 > len
                    then panic "rbp_got ELF section headers out of bounds"
                    else ioReturn ()
                  textOff <- readU64LE (shoff + 1 * 64 + 24)
                  textSz <- readU64LE (shoff + 1 * 64 + 32)
                  relaOff <- readU64LE (shoff + 5 * 64 + 24)
                  relaSz <- readU64LE (shoff + 5 * 64 + 32)
                  symOff <- readU64LE (shoff + 8 * 64 + 24)
                  symSz <- readU64LE (shoff + 8 * 64 + 32)
                  strOff <- readU64LE (shoff + 9 * 64 + 24)
                  textOk <-
                    if textSz == 8
                      then checkBytesAt textOff [0x48, 0x8b, 0x2d, 0x00, 0x00, 0x00, 0x00, 0xc3]
                      else ioReturn False
                  rOff <- readU64LE relaOff
                  rInfo <- readU64LE (relaOff + 8)
                  rAdd <- readU64LE (relaOff + 16)
                  let rType = andInt rInfo 0xffffffff
                      rSym = unsignedShiftRInt rInfo 32
                  stName <- if rSym * 24 + 4 <= symSz then readU32LE (symOff + rSym * 24) else ioReturn (0 - 1)
                  symOk <- if stName >= 0 then checkCStr (strOff + stName) 0 "ext_rbp_sym" else ioReturn False
                  if textOk && relaSz == 24 && rOff == 3 && rType == 42 && rAdd == (0 - 4) && symOk
                    then ioReturn ()
                    else panic "ELF x86_64 structural GOT rewrite verification failed for XLeaSym rbp"
          written <- ELF.writeX86_64Object "elf_real.o" obj
          case written of
            Left err -> panic ("writeX86_64Object failed: " ++ err)
            Right () -> ioReturn ()

-- Emit a real COFF64 AMD64 object using Bootstrap.NCG.COFF, exercising:
--   * local & external RipRel32 -> stays LEA (0x8d) + IMAGE_REL_AMD64_REL32 (no GOT rewrite, no -4 addend)
--   * direct call/jmp -> IMAGE_REL_AMD64_REL32
--   * lowered Win64 functions (private dual-return, nursery bump, and 4088/4096/8200/16392 stack probes)
--   * .rdata and .data inline signed pointer addends + IMAGE_REL_AMD64_ADDR64
--   * rejection of ELF GotRel32 and out-of-bounds fixups
emitRealCoff :: IO ()
emitRealCoff =
  let privDecl = Pipeline.stage3bPrivateDualTypes
      built = do
        pPriv <- Lower.lowerPositioned ABIWin64 privDecl Pipeline.fnPrivDual
        pCall <- Lower.lowerPositioned ABIWin64 privDecl Pipeline.fnCallPrivDual
        pGcF <- Lower.lowerPositioned ABIWin64 privDecl Pipeline.fnPrivDualGcF
        pCallFF <- Lower.lowerPositioned ABIWin64 privDecl Pipeline.fnCallPrivDualFF
        pBump <- Lower.lowerPositioned ABIWin64 privDecl Pipeline.fnBumpBatch
        p4088 <- Lower.lowerPositioned ABIWin64 privDecl Pipeline.fnWin64Frame4088
        p4096 <- Lower.lowerPositioned ABIWin64 privDecl Pipeline.fnWin64Frame4096
        p8200 <- Lower.lowerPositioned ABIWin64 privDecl Pipeline.fnWin64Frame8200
        p16392 <- Lower.lowerPositioned ABIWin64 privDecl Pipeline.fnWin64Frame16392
        o0 <-
          COFF.addX86_64Function
            "local_helper"
            Local
            [ XLeaSym rax "local_ro",
              XLeaSym r10 "ext_data",
              XCallSym "exported_fn",
              XRet
            ]
            COFF.emptyX86_64Object
        o1 <-
          COFF.addX86_64Function
            "exported_fn"
            Exported
            [ XLeaSym rcx "exported_ro",
              XLeaSym r12 "ext_data_hi",
              XJmpSym "ext_tail"
            ]
            o0
        o2 <- COFF.addX86_64Positioned "mlf.parts.pair" Local pPriv o1
        o3 <- COFF.addX86_64Positioned "call_priv_dual" Exported pCall o2
        o3a <- COFF.addX86_64Positioned "mlf.parts.gc_f" Local pGcF o3
        o3b <- COFF.addX86_64Positioned "call_priv_dual_ff" Exported pCallFF o3a
        o4 <- COFF.addX86_64Positioned "bump_batch" Exported pBump o3b
        o5 <- COFF.addX86_64Positioned "win64_frame_4088" Exported p4088 o4
        o6 <- COFF.addX86_64Positioned "win64_frame_4096" Exported p4096 o5
        o7 <- COFF.addX86_64Positioned "win64_frame_8200" Exported p8200 o6
        o8 <- COFF.addX86_64Positioned "win64_frame_16392" Exported p16392 o7
        o9 <- COFF.addX86_64Static (Static "local_ro" Local ReadOnly 8 [Pointer "exported_fn" (0 - 16)]) o8
        o10 <- COFF.addX86_64Static (Static "exported_ro" Exported ReadOnly 8 [Pointer "local_helper" 8, Pointer "ext_data" 0]) o9
        COFF.addX86_64Static (Static "rw_state" Local Writable 8 [Pointer "local_ro" 0, Word64 0x1122334455667788]) o10
   in case built of
        Left err -> panic ("real COFF64 build failed: " ++ err)
        Right obj -> do
          let gotCode = F.Code 7 (F.CodeWide 7 0x058b48 0x00 F.CodeEnd) (F.Fixup 3 "ext" F.GotRel32 F.NoFixups)
              gotObj = COFF.X86_64Object M.empty gotCode COFF.emptyBlob COFF.emptyBlob SM.emptyStackMapSection
              oobCode = F.Code 7 (F.CodeWide 7 0x058d48 0x00 F.CodeEnd) (F.Fixup 5 "ext" F.RipRel32 F.NoFixups)
              oobObj = COFF.X86_64Object M.empty oobCode COFF.emptyBlob COFF.emptyBlob SM.emptyStackMapSection
          gotRes <- COFF.x86_64ObjectBytes gotObj
          case gotRes of
            Left _ -> ioReturn ()
            Right _ -> panic "COFF64 accepted ELF GotRel32 relocation"
          oobRes <- COFF.x86_64ObjectBytes oobObj
          case oobRes of
            Left _ -> ioReturn ()
            Right _ -> panic "COFF64 accepted out-of-bounds RipRel32 fixup"
          written <- COFF.writeX86_64Object "coff_real.obj" obj
          case written of
            Left err -> panic ("COFF.writeX86_64Object failed: " ++ err)
            Right () -> ioReturn ()

main :: IO ()
main =
  if L.not (checkLayout && checkFieldChoice && checkShortBranches)
    then panic "Layout self-check failed"
    else
      if L.not checkRejects
        then panic "Rejection self-check failed"
        else
          if L.not checkPrB3d1Encodings
            then panic "PR-B3d-1 raw byte/instSize self-check failed"
            else do
              checkByteArrayAndConsecutive
              emitRealElf
              emitRetainElf
              emitRealCoff
              case L.mapM emitCase cases of
                Left err -> panic err
                Right encLines -> case Pipeline.runAll of
                  Left err -> panic err
                  Right pipeCodes -> case L.mapM (\(n, c) -> emitCodeLine n c) pipeCodes of
                    Left err -> panic err
                    Right pipeLines -> do
                      writeFile "cases.txt" (concatStringList (L.map (\l -> l ++ "\n") encLines))
                      writeFile "pipeline.txt" (concatStringList (L.map (\l -> l ++ "\n") pipeLines))
                      putStrLn ("Encoded " ++ showInt (L.length cases) ++ " oracle groups and " ++ showInt (L.length pipeCodes) ++ " pipeline functions")
