-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Machine where

import Bootstrap.NCG.Arm64.Physical
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Values used by a call, return or parallel copy need not be in a
-- register yet. Keeping constants here avoids long live ranges when
-- arguments outnumber hardware registers. Floating constants are bits.
data Operand = Reg A64Reg | Literal Int | Symbol String

data MachineInst
  = Native A64Inst
  | Constant A64Reg Int
  | -- Conditional nursery reservation. The destination is defined only
    -- on the success edge. The failure edge reaches the ordinary calls.
    Bump A64Reg Int Int Int Int
  | FrameIndex A64Reg Int Int
  | Parallel [(A64Reg, Operand)]
  | Call [(Int, LowType)] Operand [(LowType, Operand)]
  | Tail Operand [(LowType, Operand)]
  | Return [(LowType, Operand)]

-- Successor ids include conditional targets and the default edge.
-- Entry parameters are defined once, before the first label, so a
-- self-tail edge can copy arguments and jump past the prologue.
data MachineBlock = MachineBlock Int [MachineInst] [Int]

data MachineFunction = MachineFunction String [(Int, LowType)] [LowType] [MachineBlock]

-- A shape is the single operand contract used for both liveness and
-- reload insertion. Every destination is written after all its sources
-- have been read. Writeback, MOVK and paired memory accesses are only
-- generated after allocation. This prevents hidden tied operands.
data Shape
  = Fixed A64Inst
  | Define A64Reg (A64Reg -> A64Inst)
  | Use A64Reg (A64Reg -> A64Inst)
  | UseTwo A64Reg A64Reg (A64Reg -> A64Reg -> A64Inst)
  | Unary A64Reg A64Reg (A64Reg -> A64Reg -> A64Inst)
  | Binary A64Reg A64Reg A64Reg (A64Reg -> A64Reg -> A64Reg -> A64Inst)
  | Ternary A64Reg A64Reg A64Reg A64Reg (A64Reg -> A64Reg -> A64Reg -> A64Reg -> A64Inst)
  | PhysicalOnly

shape :: A64Inst -> Shape
shape i = case i of
  AB _ -> Fixed i
  ACond _ _ -> Fixed i
  ACBZ a l -> Use a (\r -> ACBZ r l)
  ACBNZ a l -> Use a (\r -> ACBNZ r l)
  ATBZ a n l -> Use a (\r -> ATBZ r n l)
  ATBNZ a n l -> Use a (\r -> ATBNZ r n l)
  ANop -> Fixed i
  ABrk _ -> Fixed i
  AAddress d s -> Define d (\r -> AAddress r s)
  AMov d a -> Unary d a AMov
  AAdd d a b -> Binary d a b AAdd
  AAddLSL d a b n -> Binary d a b (\r x y -> AAddLSL r x y n)
  ASub d a b -> Binary d a b ASub
  AAdds d a b -> Binary d a b AAdds
  ASubs d a b -> Binary d a b ASubs
  AAddI d a n -> Unary d a (\r x -> AAddI r x n)
  ASubI d a n -> Unary d a (\r x -> ASubI r x n)
  AAddsI d a n -> Unary d a (\r x -> AAddsI r x n)
  ASubsI d a n -> Unary d a (\r x -> ASubsI r x n)
  AAnd d a b -> Binary d a b AAnd
  AOrr d a b -> Binary d a b AOrr
  AEor d a b -> Binary d a b AEor
  AAnds d a b -> Binary d a b AAnds
  AAndI d a n -> Unary d a (\r x -> AAndI r x n)
  AOrrI d a n -> Unary d a (\r x -> AOrrI r x n)
  AEorI d a n -> Unary d a (\r x -> AEorI r x n)
  AAndsI d a n -> Unary d a (\r x -> AAndsI r x n)
  ACmp a b -> UseTwo a b ACmp
  ACmpI a n -> Use a (\x -> ACmpI x n)
  ACSet d c -> Define d (\r -> ACSet r c)
  ACSel d a b c -> Binary d a b (\r x y -> ACSel r x y c)
  AMul d a b -> Binary d a b AMul
  ASMulH d a b -> Binary d a b ASMulH
  AMSub d a b c -> Ternary d a b c AMSub
  ASDiv d a b -> Binary d a b ASDiv
  AUDiv d a b -> Binary d a b AUDiv
  ALSL d a b -> Binary d a b ALSL
  ALSR d a b -> Binary d a b ALSR
  AASR d a b -> Binary d a b AASR
  ALSLI d a n -> Unary d a (\r x -> ALSLI r x n)
  ALSRI d a n -> Unary d a (\r x -> ALSRI r x n)
  AASRI d a n -> Unary d a (\r x -> AASRI r x n)
  AUBFX d a l n -> Unary d a (\r x -> AUBFX r x l n)
  ASBFX d a l n -> Unary d a (\r x -> ASBFX r x l n)
  ACLZ d a -> Unary d a ACLZ
  ARBIT d a -> Unary d a ARBIT
  AREV d a -> Unary d a AREV
  ALoad w d a n -> Unary d a (\r x -> ALoad w r x n)
  AStore w a b n -> UseTwo a b (\x y -> AStore w x y n)
  AFMovI d n -> Define d (\r -> AFMovI r n)
  AFMov d a -> Unary d a AFMov
  AFAdd d a b -> Binary d a b AFAdd
  AFSub d a b -> Binary d a b AFSub
  AFMul d a b -> Binary d a b AFMul
  AFDiv d a b -> Binary d a b AFDiv
  AFNeg d a -> Unary d a AFNeg
  AFCmp a b -> UseTwo a b AFCmp
  ASCVTF d a -> Unary d a ASCVTF
  AFCVTZS d a -> Unary d a AFCVTZS
  AFSqrt d a -> Unary d a AFSqrt
  AFCSel d a b c -> Binary d a b (\r x y -> AFCSel r x y c)
  ACnt8 d a -> Unary d a ACnt8
  AAddV8 d a -> Unary d a AAddV8
  AUMov8 d a -> Unary d a AUMov8
  _ -> PhysicalOnly

data Flags = Preserves | Reads | Writes | Clobbers

flags :: MachineInst -> Flags
flags inst = case inst of
  Native i -> case i of
    AAdds _ _ _ -> Writes
    ASubs _ _ _ -> Writes
    AAddsI _ _ _ -> Writes
    ASubsI _ _ _ -> Writes
    AAnds _ _ _ -> Writes
    AAndsI _ _ _ -> Writes
    ACmp _ _ -> Writes
    ACmpI _ _ -> Writes
    AFCmp _ _ -> Writes
    ACond _ _ -> Reads
    ACSet _ _ -> Reads
    ACSel _ _ _ _ -> Reads
    AFCSel _ _ _ _ -> Reads
    _ -> Preserves
  Bump _ _ _ _ _ -> Clobbers
  Call _ _ _ -> Clobbers
  Tail _ _ -> Clobbers
  _ -> Preserves

data Memory = Pure | ReadMemory | WriteMemory | Invoke

memory :: MachineInst -> Memory
memory inst = case inst of
  Native i -> case i of
    ALoad _ _ _ _ -> ReadMemory
    AStore _ _ _ _ -> WriteMemory
    _ -> Pure
  Bump _ _ _ _ _ -> WriteMemory
  Call _ _ _ -> Invoke
  Tail _ _ -> Invoke
  _ -> Pure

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

virtual :: LowType -> Int -> A64Reg
virtual ty n =
  if isDouble ty then VFloat n else if bitWidth ty <= 32 then VW n else VInt n

binding :: (Int, LowType) -> A64Reg
binding (n, ty) = virtual ty n

virtualId :: A64Reg -> Maybe Int
virtualId r = case r of
  VInt n -> Just n
  VW n -> Just n
  VFloat n -> Just n
  _ -> Nothing

-- W and X views share one interval. Floating values use a different
-- register file but values from both banks share the SSA id space.
floating :: A64Reg -> Bool
floating r = case r of
  VFloat _ -> True
  D _ -> True
  _ -> False

word32 :: A64Reg -> Bool
word32 r = case r of
  VW _ -> True
  W _ -> True
  WZR -> True
  _ -> False

registers :: Operand -> [A64Reg]
registers x = case x of
  Reg v -> [v]
  _ -> []

argumentRegisters :: [(LowType, Operand)] -> [A64Reg]
argumentRegisters args = L.concatMap (\(_, x) -> registers x) args

-- The result pair is (uses, defs). Parallel reads happen before any
-- write, including cycles and same-register copies.
operands :: MachineInst -> ([A64Reg], [A64Reg])
operands inst = case inst of
  Native i -> case shape i of
    Define d _ -> ([], [d])
    Use a _ -> ([a], [])
    UseTwo a b _ -> ([a, b], [])
    Unary d a _ -> ([a], [d])
    Binary d a b _ -> ([a, b], [d])
    Ternary d a b c _ -> ([a, b, c], [d])
    _ -> ([], [])
  Bump d _ _ _ _ -> ([], [d])
  Constant d _ -> ([], [d])
  FrameIndex d _ _ -> ([], [d])
  Parallel copies -> (L.concatMap (\(_, x) -> registers x) copies, L.map L.fst copies)
  Call results fn args -> (L.append (registers fn) (argumentRegisters args), L.map binding results)
  Tail fn args -> (L.append (registers fn) (argumentRegisters args), [])
  Return args -> (argumentRegisters args, [])
