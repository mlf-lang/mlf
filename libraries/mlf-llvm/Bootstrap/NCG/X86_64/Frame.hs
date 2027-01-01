-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.Frame where

import qualified Bootstrap.IntMap as IM
import Bootstrap.NCG.X86_64.Alloc
import Bootstrap.NCG.X86_64.Machine
import Bootstrap.NCG.X86_64.Physical
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Stack offsets are relative to outgoing RSP (for sends) or to the
-- caller's outgoing area above the 8-byte return address (for receives:
-- actual body RSP offset is frameSize frame + 8 + off).
data Place = Register X64Reg | Stack Int

data Arguments = Arguments [Place] !Int

alignUp :: Int -> Int -> Int
alignUp n a = ((n + a - 1) / a) * a

-- Both SysV64 and Win64 assign 8-byte stack slots for excess scalar
-- arguments. SysV64 fills 6 GP + 8 FP registers independently and
-- starts stack args at offset 0. Win64 fills 4 positional slots (each
-- slot consumes both banks) and reserves 32-byte shadow space at 0..31.
-- Strict accumulators keep stack depth O(1) for long argument lists.
abi :: CallingConv -> Int -> Int -> Int -> [Place] -> [LowType] -> Arguments
abi cc gp fp off rev types =
  seq
    gp
    ( seq
        fp
        ( seq
            off
            ( case types of
                [] -> Arguments (L.reverse rev) off
                ty : rest ->
                  let nextOff = off + 8
                      stackedRev = Stack off : rev
                      stacked = seq nextOff (seq stackedRev (abi cc gp fp nextOff stackedRev rest))
                   in case cc of
                        ABISysV64 ->
                          if isDouble ty
                            then
                              if fp < 8
                                then
                                  let nextRev = Register (XMM fp) : rev
                                   in seq nextRev (abi cc gp (fp + 1) off nextRev rest)
                                else stacked
                            else
                              let r = argGPReg ABISysV64 gp
                               in if r >= 0
                                    then
                                      let nextRev = Register (R r) : rev
                                       in seq nextRev (abi cc (gp + 1) fp off nextRev rest)
                                    else stacked
                        ABIWin64 ->
                          if gp < 4
                            then
                              let reg = if isDouble ty then XMM gp else R (argGPReg ABIWin64 gp)
                                  nextRev = Register reg : rev
                               in seq nextRev (abi cc (gp + 1) (fp + 1) off nextRev rest)
                            else stacked
            )
        )
    )

arguments :: CallingConv -> [LowType] -> Arguments
arguments cc types = case cc of
  ABISysV64 -> abi ABISysV64 0 0 0 [] types
  ABIWin64 -> abi ABIWin64 0 0 32 [] types

argumentBytes :: CallingConv -> [(LowType, Operand)] -> Int
argumentBytes cc args = case cc of
  ABISysV64 ->
    if L.length args <= 6
      then 0
      else case arguments ABISysV64 (L.map L.fst args) of
        Arguments _ n -> n
  ABIWin64 ->
    case arguments ABIWin64 (L.map L.fst args) of
      Arguments _ n -> n

-- CallingConv, saved GP registers (excluding fixed frame pointer; SysV64
-- normal saved sets may include RBP), locals (sub rsp, S), first spill
-- offset, stack-object offsets, incoming argument capacity, and whether
-- RBP is pushed as a fixed frame pointer.
data Frame = Frame CallingConv [X64Reg] !Int !Int !(IntMap Int) !Int !Bool !FPSaves

pushCount :: Frame -> Int
pushCount (Frame _ regs _ _ _ _ hasFP _) =
  (if hasFP then 1 else 0) + L.length regs

savedBytes :: Frame -> Int
savedBytes frame = 8 * pushCount frame

-- Total bytes subtracted from RSP_entry by prologue: 8*k + S.
-- When non-leaf or using any stack frame, (8 + frameSize) === 0 (mod 16)
-- because `call` pushed an 8-byte return address on entry.
frameSize :: Frame -> Int
frameSize frame = case frame of
  Frame _ _ locals _ _ _ _ _ -> locals + savedBytes frame

spillOffset :: Frame -> Int -> Int
spillOffset (Frame _ _ _ base _ _ _ _) index = base + index * 8

frameOffset :: Frame -> Int -> Maybe Int
frameOffset (Frame _ _ _ _ indexes _ _ _) v = IM.lookup v indexes

canTail :: Frame -> [(LowType, Operand)] -> Bool
canTail (Frame cc _ _ _ indexes incoming _ _) args =
  IM.null indexes && argumentBytes cc args <= incoming

data Need = Need !Int !Int !(IntMap Int) !Bool

plan :: CallingConv -> Int -> Need -> MachineInst -> Either String Need
plan cc incoming state inst = case state of
  Need out size offsets calls -> case inst of
    FrameIndex r bytes align -> case virtualId r of
      Nothing -> Left "physical register used as a frame index"
      Just v ->
        if align < 1 || align > 16 || andInt align (align - 1) /= 0 || bytes < 0 || bytes > 67108864
          then Left "invalid stack allocation size or alignment"
          else
            let offset = alignUp size align
                next = offset + L.max bytes 1
             in if next > 67108864
                  then Left "stack allocation exceeds 64 MiB"
                  else Right (Need out next (IM.insert v offset offsets) calls)
    Call _ _ args -> Right (Need (L.max out (argumentBytes cc args)) size offsets True)
    Tail _ args ->
      let n = argumentBytes cc args
       in if n > incoming then Right (Need (L.max out n) size offsets True) else Right state
    _ -> Right state

hasStack :: MachineBlock -> Bool
hasStack (MachineBlock _ body _) =
  L.any
    ( \inst -> case inst of
        FrameIndex _ _ _ -> True
        _ -> False
    )
    body

saveRegisters :: Int -> [X64Reg]
saveRegisters mask =
  if mask == 0
    then []
    else R (countTrailingZerosInt mask) : saveRegisters (andInt mask (mask - 1))

data Calls = Leaf | Single !Int | Several | General

callsIn :: CallingConv -> MachineFunction -> Calls
callsIn cc (MachineFunction _ _ _ _ blocks) =
  let regLimit = case cc of
        ABISysV64 -> 6
        ABIWin64 -> 4
      scan acc remaining = case remaining of
        [] -> acc
        MachineBlock label body _ : more -> code label acc body more
      code label acc body more = case body of
        [] -> scan acc more
        inst : rest -> case inst of
          FrameIndex _ _ _ -> General
          Call _ _ args ->
            case cc of
              ABIWin64 -> General
              ABISysV64 ->
                if L.length args > regLimit
                  then General
                  else case acc of
                    Leaf -> code label (Single label) rest more
                    _ -> code label Several rest more
          Tail _ args ->
            if L.length args > regLimit then General else code label acc rest more
          _ -> code label acc rest more
   in scan Leaf blocks

-- Choose S (locals) >= rawLocals so that (8 + 8*k + S) === 0 (mod 16),
-- except for a completely frameless leaf (rawLocals == 0, k == 0, no calls).
alignedLocals :: Int -> Int -> Bool -> Int
alignedLocals rawLocals k calls =
  if rawLocals == 0 && k == 0 && L.not calls
    then 0
    else
      if remInt k 2 == 1
        then alignUp rawLocals 16
        else alignUp (rawLocals + 8) 16 - 8

incomingBytes :: CallingConv -> [(Int, LowType)] -> Int
incomingBytes cc params = case cc of
  ABISysV64 ->
    if L.length params <= 6
      then 0
      else case arguments ABISysV64 (L.map L.snd params) of
        Arguments _ bytes -> bytes
  ABIWin64 ->
    case arguments ABIWin64 (L.map L.snd params) of
      Arguments _ bytes -> bytes

emptyFrame :: CallingConv -> [(Int, LowType)] -> Frame
emptyFrame cc params = Frame cc [] 0 0 IM.empty (incomingBytes cc params) False emptyFP

maxDeferredOutgoingBytes :: Int
maxDeferredOutgoingBytes = 512

sameCallingConv :: CallingConv -> CallingConv -> Bool
sameCallingConv a b = case (a, b) of
  (ABISysV64, ABISysV64) -> True
  (ABIWin64, ABIWin64) -> True
  _ -> False

buildFrame :: CallingConv -> MachineFunction -> Allocation -> Either String Frame
buildFrame cc fn alloc = buildPlanned cc (callsIn cc fn) fn alloc

buildPlanned :: CallingConv -> Calls -> MachineFunction -> Allocation -> Either String Frame
buildPlanned = buildPlannedFP IM.empty

buildPlannedFP :: IntMap [Int] -> CallingConv -> Calls -> MachineFunction -> Allocation -> Either String Frame
buildPlannedFP masks cc info (MachineFunction _ _ params _ blocks) (Allocation _ slots saved savedFP) =
  let incoming = incomingBytes cc params
      capacity = if L.any hasStack blocks then 0 - 1 else incoming
      block state (MachineBlock _ body _) = L.foldEither (plan cc capacity) state body
      needs = case info of
        General -> L.foldEither block (Need 0 0 IM.empty False) blocks
        Leaf -> Right (Need 0 0 IM.empty False)
        _ -> Right (Need 0 0 IM.empty True)
   in case needs of
        Left err -> Left err
        Right (Need outgoing size offsets calls) ->
          let minOut = case cc of
                ABIWin64 -> if calls then L.max outgoing 32 else outgoing
                ABISysV64 -> outgoing
              area = alignUp minOut 16
              base = area + alignUp size 8
              fp = FPSaves (base + slots * 8) savedFP masks
              rawLocals = fpLimit fp
              savedRegs = saveRegisters saved
              hasFP = case cc of
                ABISysV64 -> False
                ABIWin64 -> calls
              k = (if hasFP then 1 else 0) + L.length savedRegs
              locals = alignedLocals rawLocals k calls
              indexes = IM.map (\n -> area + n) offsets
           in if locals > 67108864 || slots < 0 || slots > 8388608
                then Left "stack frame exceeds 64 MiB"
                else Right (Frame cc savedRegs locals base indexes incoming hasFP fp)

-- Transient frame for a deferred call with optional outgoing stack area
-- (capped at 512 bytes so Win64 never emits ___chkstk_ms inside a cold call).
-- Maintains (8 + 8*k + S) === 0 (mod 16) and Win64 32-byte shadow space.
-- SysV64 omits the fixed frame pointer push because #449 captures unmangled
-- caller RBP directly during LP64 GC stack scanning and transient frames
-- only spill live volatile GP registers.
transientFrame :: CallingConv -> Int -> Int -> Frame
transientFrame = transientFrameFP 0

transientFrameFP :: Int -> CallingConv -> Int -> Int -> Frame
transientFrameFP maskFP cc outgoing mask =
  let regs = saveRegisters mask
      hasFP = case cc of
        ABISysV64 -> False
        ABIWin64 -> True
      minOut = case cc of
        ABIWin64 -> L.max outgoing 32
        ABISysV64 -> outgoing
      fp = FPSaves (alignUp minOut 8) maskFP IM.empty
      k = (if hasFP then 1 else 0) + L.length regs
      locals = alignedLocals (callBase fp) k True
   in Frame cc regs locals 0 IM.empty 0 hasFP fp

-- Extract the exact saved GP bitmask directly from a transient Frame's actual
-- saved register list and verify its alignment, outgoing area, and ABI rules.
transientSavedMask :: CallingConv -> [(LowType, Operand)] -> Frame -> Either String Int
transientSavedMask cc args frame@(Frame frameCC regs locals base offsets incoming hasFP (FPSaves off fps sites)) =
  let outBytes = argumentBytes cc args
      minOut = case cc of
        ABIWin64 -> L.max outBytes 32
        ABISysV64 -> outBytes
      expectedHasFP = case cc of
        ABISysV64 -> False
        ABIWin64 -> True
      expectedLocals = alignedLocals (alignUp minOut 8 + 8 * popCountInt fps) ((if expectedHasFP then 1 else 0) + L.length regs) True
      volatileGP = without (general cc) (preserved cc)
      win64Ok = case cc of
        ABIWin64 -> locals >= 32 && locals < win64StackProbeSize
        ABISysV64 -> True
      addGP mask r = case r of
        R n ->
          if n >= 0 && n < 16 && andInt (bit n) volatileGP /= 0
            then
              if andInt mask (bit n) /= 0
                then Left "duplicate saved GP register in transient frame"
                else Right (orInt mask (bit n))
            else Left "invalid saved GP register in transient frame"
        _ -> Left "non-GP register in transient frame"
   in if L.not (sameCallingConv frameCC cc)
        then Left "transient frame calling convention mismatch"
        else
          if outBytes > maxDeferredOutgoingBytes
            then Left "transient frame outgoing area exceeds 512 bytes"
            else
              if off /= alignUp minOut 8 || without fps (simd cc) /= 0 || L.not (IM.null sites) || locals /= expectedLocals || base /= 0 || L.not (IM.null offsets) || incoming /= 0 || hasFP /= expectedHasFP
                then Left "invalid transient frame layout"
                else
                  if remInt (8 + frameSize frame) 16 /= 0 || L.not win64Ok
                    then Left "transient frame violates stack alignment or Win64 shadow/probe limit"
                    else L.foldEither addGP 0 regs

-- Extract and verify the exact callee-saved GP bitmask of a normal entry Frame.
normalSavedMask :: CallingConv -> Frame -> Either String Int
normalSavedMask cc frame@(Frame frameCC regs _ _ _ _ hasFP _) =
  let pres = preserved cc
      fpOk = case cc of
        ABISysV64 -> L.not hasFP
        ABIWin64 -> True
      addSaved mask r = case r of
        R n ->
          if n >= 0 && n < 16 && andInt (bit n) pres /= 0
            then
              if andInt mask (bit n) /= 0
                then Left "duplicate saved GP register in normal frame"
                else Right (orInt mask (bit n))
            else Left "invalid saved GP register in normal frame"
        _ -> Left "non-GP register in normal frame"
   in if L.not (sameCallingConv frameCC cc)
        then Left "normal frame calling convention mismatch"
        else
          if L.not fpOk
            then Left "invalid fixed frame pointer flag for calling convention"
            else
              if (frameSize frame == 0 && L.not hasFP) || remInt (8 + frameSize frame) 16 == 0
                then L.foldEither addSaved 0 regs
                else Left "normal frame violates stack alignment"

stackAccess :: Bool -> Int -> X64Reg -> Int -> [X64Inst]
stackAccess load bits r offset =
  [if load then XLoad bits r rsp offset else XStore bits r rsp offset]

win64StackProbeSize :: Int
win64StackProbeSize = 4096

frameFP :: Frame -> FPSaves
frameFP (Frame _ _ _ _ _ _ _ fp) = fp

fpAccess :: Bool -> Int -> Int -> [X64Inst]
fpAccess load offset mask =
  let go rev off bits =
        if bits == 0
          then L.reverse rev
          else
            let r = XMM (countTrailingZerosInt bits)
                op = if load then XLoad else XStore
             in go (op 64 r rsp off : rev) (off + 8) (andInt bits (bits - 1))
   in go [] offset mask

prologue :: Frame -> [X64Inst]
prologue (Frame cc regs locals _ _ _ hasFP (FPSaves off fps _)) =
  let fp = if hasFP then [XPush rbp, XMov rbp rsp] else []
      pushes = L.map XPush regs
      sub =
        if locals > 0
          then case cc of
            ABIWin64 ->
              if locals >= win64StackProbeSize
                then [XMovImm32 rax locals, XCallSym "___chkstk_ms", XSubI rsp locals]
                else [XSubI rsp locals]
            ABISysV64 -> [XSubI rsp locals]
          else []
   in L.append fp (L.append pushes (L.append sub (fpAccess False off fps)))

epilogue :: Frame -> [X64Inst]
epilogue (Frame _ regs locals _ _ _ hasFP (FPSaves off fps _)) =
  let add = if locals > 0 then [XAddI rsp locals] else []
      pops = L.map XPop (L.reverse regs)
      fp = if hasFP then [XPop rbp] else []
   in L.append (fpAccess True off fps) (L.append add (L.append pops fp))
