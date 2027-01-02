-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.Machine where

import Bootstrap.NCG.X86_64.Physical
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Values used by a call, return or parallel copy need not be in a
-- register yet. Keeping constants here avoids long live ranges when
-- arguments outnumber hardware registers. Floating constants are bits.
data Operand = Reg X64Reg | Literal Int | Symbol String

data AluOp = MAdd | MSub | MAnd | MOr | MXor | MMul

data ShiftOp = MShl | MShr | MSar

data FAluOp = MFAdd | MFSub | MFMul | MFDiv

data OverflowOp = MOAdd | MOSub | MOMul

-- All three operations read RAX and clobber RAX:RDX. MDivSMulH
-- selects the high half of the signed 128-bit product in RDX.
data DivOp = MDivQuot | MDivRem | MDivSMulH

data UnaryOp
  = MClz
  | MCtz
  | MPopCount
  | MSIToFP
  | MFSqrt
  | MBitcastGPToFP
  | MBitcastFPToGP
  | MZExt8
  | MZExt16
  | MZExt32
  | MSExt8
  | MSExt16
  | MSExt32
  | MTrunc8
  | MTrunc16
  | MTrunc32
  | MByteSwap

-- Virtual x86_64 machine instructions keep 3-address non-destructive
-- operands and self-contained flag-producing/consuming sequences until
-- Lower.hs emits 2-address physical X64Inst. Fixed-register clobbers
-- (RAX:RDX for DivRem, RCX for ShiftVar and Bump) are explicit here.
data MachineInst
  = Native X64Inst
  | Constant X64Reg Int
  | Address X64Reg String
  | Alu AluOp X64Reg X64Reg X64Reg
  | AluImm AluOp X64Reg X64Reg Int
  | ShiftImm ShiftOp X64Reg X64Reg Int
  | ShiftVar ShiftOp X64Reg X64Reg X64Reg
  | DivRem DivOp X64Reg X64Reg X64Reg
  | Overflow OverflowOp X64Reg X64Reg X64Reg X64Reg
  | OverflowImm OverflowOp X64Reg X64Reg X64Reg Int
  | FAlu FAluOp X64Reg X64Reg X64Reg
  | Unary UnaryOp X64Reg X64Reg
  | ICmp Cond X64Reg X64Reg X64Reg
  | ICmpImm Cond X64Reg X64Reg Int
  | -- Bool: True for LFOEq (ordered equal: ZF=1 && PF=0),
    -- False for LFOLt (ordered less-than: ucomisd b, a; seta).
    FCmp Bool X64Reg X64Reg X64Reg
  | SelectVal X64Reg X64Reg X64Reg X64Reg
  | SelectCmp Cond X64Reg X64Reg X64Reg X64Reg X64Reg
  | SelectCmpImm Cond X64Reg X64Reg Int X64Reg X64Reg
  | SelectTestImm Cond X64Reg X64Reg Int X64Reg X64Reg
  | Load Int X64Reg X64Reg Int
  | Store Int X64Reg X64Reg Int
  | StoreImm Int X64Reg Int Int
  | BranchNZ X64Reg Int Int
  | BranchOverflow OverflowOp X64Reg X64Reg X64Reg Int Int
  | BranchOverflowImm OverflowOp X64Reg X64Reg Int Int Int
  | BranchCmp Cond X64Reg X64Reg Int Int
  | BranchFCmp Bool X64Reg X64Reg Int Int
  | BranchCmpImm Cond X64Reg Int Int Int
  | BranchTestImm Cond X64Reg Int Int Int
  | JumpIfEq X64Reg X64Reg Int
  | JumpIfEqImm X64Reg Int Int
  | Bump X64Reg Int Int Int Int
  | FrameIndex X64Reg Int Int
  | Parallel [(X64Reg, Operand)]
  | Call [(Int, LowType)] Operand [(LowType, Operand)]
  | Tail Operand [(LowType, Operand)]
  | Return [(LowType, Operand)]

data MachineBlock = MachineBlock Int [MachineInst] [Int]

-- Carry the visibility flag (True = exported/public) so MachineVerify
-- can enforce ABIWin64's <= 1 return rule for public functions while
-- allowing private dual-return (RAX/RDX and/or XMM0/XMM1) workers and SysV64 tests.
data MachineFunction = MachineFunction String Bool [(Int, LowType)] [LowType] [MachineBlock]

-- Clobber bitmask tags for liveness crossing analysis:
-- bit 0 (1): Call (clobbers all caller-saved registers)
-- bit 1 (2): DivRem (clobbers RAX and RDX)
-- bit 2 (4): ShiftVar / Bump (clobbers RCX)
clobberCall :: Int
clobberCall = 1

clobberDiv :: Int
clobberDiv = 2

clobberRcx :: Int
clobberRcx = 4

clobbers :: MachineInst -> Int
clobbers inst = case inst of
  Call _ _ _ -> clobberCall
  DivRem _ _ _ _ -> clobberDiv
  ShiftVar _ _ _ _ -> clobberRcx
  Bump _ _ _ _ _ -> clobberRcx
  _ -> 0

bitWidth :: LowType -> Int
bitWidth ty = case ty of
  LI1 -> 1
  LI8 -> 8
  LI16 -> 16
  LI32 -> 32
  _ -> 64

isDouble :: LowType -> Bool
isDouble ty = case ty of
  LF64 -> True
  _ -> False

virtual :: LowType -> Int -> X64Reg
virtual ty n =
  if isDouble ty then VFloat n else if bitWidth ty <= 32 then VE n else VInt n

binding :: (Int, LowType) -> X64Reg
binding (n, ty) = virtual ty n

virtualId :: X64Reg -> Maybe Int
virtualId r = case r of
  VInt n -> Just n
  VE n -> Just n
  VFloat n -> Just n
  _ -> Nothing

floating :: X64Reg -> Bool
floating r = case r of
  VFloat _ -> True
  XMM _ -> True
  _ -> False

word32 :: X64Reg -> Bool
word32 r = case r of
  VE _ -> True
  E _ -> True
  _ -> False

registers :: Operand -> [X64Reg]
registers x = case x of
  Reg v -> [v]
  _ -> []

argumentRegisters :: [(LowType, Operand)] -> [X64Reg]
argumentRegisters args = L.concatMap (\(_, x) -> registers x) args

-- Result pair is (uses, defs). Every read precedes every write.
operands :: MachineInst -> ([X64Reg], [X64Reg])
operands inst = case inst of
  Native i -> case i of
    XMov d a -> ([a], [d])
    XMovSD d a -> ([a], [d])
    _ -> ([], [])
  Constant d _ -> ([], [d])
  Address d _ -> ([], [d])
  Alu _ d a b -> ([a, b], [d])
  AluImm _ d a _ -> ([a], [d])
  ShiftImm _ d a _ -> ([a], [d])
  ShiftVar _ d a b -> ([a, b], [d])
  DivRem _ d a b -> ([a, b], [d])
  Overflow _ d f a b -> ([a, b], [d, f])
  OverflowImm _ d f a _ -> ([a], [d, f])
  FAlu _ d a b -> ([a, b], [d])
  Unary _ d a -> ([a], [d])
  ICmp _ d a b -> ([a, b], [d])
  ICmpImm _ d a _ -> ([a], [d])
  FCmp _ d a b -> ([a, b], [d])
  SelectVal d p a b -> ([p, a, b], [d])
  SelectCmp _ d ca cb a b -> ([ca, cb, a, b], [d])
  SelectCmpImm _ d ca _ a b -> ([ca, a, b], [d])
  SelectTestImm _ d ca _ a b -> ([ca, a, b], [d])
  Load _ d base _ -> ([base], [d])
  Store _ val base _ -> ([val, base], [])
  StoreImm _ base _ _ -> ([base], [])
  BranchNZ p _ _ -> ([p], [])
  BranchOverflow _ d a b _ _ -> ([a, b], [d])
  BranchOverflowImm _ d a _ _ _ -> ([a], [d])
  BranchCmp _ a b _ _ -> ([a, b], [])
  BranchFCmp _ a b _ _ -> ([a, b], [])
  BranchCmpImm _ a _ _ _ -> ([a], [])
  BranchTestImm _ a _ _ _ -> ([a], [])
  JumpIfEq a b _ -> ([a, b], [])
  JumpIfEqImm a _ _ -> ([a], [])
  Bump d _ _ _ _ -> ([], [d])
  FrameIndex d _ _ -> ([], [d])
  Parallel copies -> (L.concatMap (\(_, x) -> registers x) copies, L.map L.fst copies)
  Call results fn args -> (L.append (registers fn) (argumentRegisters args), L.map binding results)
  Tail fn args -> (L.append (registers fn) (argumentRegisters args), [])
  Return args -> (argumentRegisters args, [])
