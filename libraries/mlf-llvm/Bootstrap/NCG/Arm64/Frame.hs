-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Arm64.Frame where

import qualified Bootstrap.IntMap as IM
import Bootstrap.NCG.Arm64.Alloc
import Bootstrap.NCG.Arm64.Physical
import Bootstrap.NCG.Machine
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- ABI stack offsets below are relative to the incoming or outgoing SP,
-- respectively. Internal spill slots are always whole words.
data Place = Register A64Reg | Stack Int

data Arguments = Arguments [Place] !Int

alignUp :: Int -> Int -> Int
alignUp n a = ((n + a - 1) / a) * a

stackWidth :: LowType -> Int
stackWidth ty = L.max 8 (bitWidth ty)

data Arm64ABI = DarwinArm64ABI | LinuxAAPCS64

-- Darwin places excess arguments at their natural alignment and size,
-- without rounding each one to a word. Linux AAPCS64 gives every excess
-- argument an 8-byte aligned stack slot. The register banks exhaust
-- independently. The final outgoing area is rounded to 16 bytes.
abiFor :: Arm64ABI -> Int -> Int -> Int -> [Place] -> [LowType] -> Arguments
abiFor variant gp fp off rev types =
  seq
    gp
    ( seq
        fp
        ( seq
            off
            ( seq
                rev
                ( case types of
                    [] -> Arguments (L.reverse rev) off
                    ty : rest ->
                      let stacked = case variant of
                            DarwinArm64ABI ->
                              let size = stackWidth ty / 8
                                  slot = alignUp off size
                                  nextOff = slot + size
                               in seq slot (seq nextOff (abiFor variant gp fp nextOff (Stack slot : rev) rest))
                            LinuxAAPCS64 ->
                              let slot = alignUp off 8
                                  nextOff = slot + 8
                               in seq slot (seq nextOff (abiFor variant gp fp nextOff (Stack slot : rev) rest))
                       in if isDouble ty
                            then
                              if fp < 8
                                then
                                  let nextFp = fp + 1
                                   in seq nextFp (abiFor variant gp nextFp off (Register (D fp) : rev) rest)
                                else stacked
                            else
                              if gp < 8
                                then
                                  let nextGp = gp + 1
                                   in seq nextGp (abiFor variant nextGp fp off (Register (X gp) : rev) rest)
                                else stacked
                )
            )
        )
    )

abi :: Int -> Int -> Int -> [Place] -> [LowType] -> Arguments
abi = abiFor DarwinArm64ABI

argumentsFor :: Arm64ABI -> [LowType] -> Arguments
argumentsFor variant = abiFor variant 0 0 0 []

arguments :: [LowType] -> Arguments
arguments = argumentsFor DarwinArm64ABI

argumentBytesFor :: Arm64ABI -> [(LowType, Operand)] -> Int
argumentBytesFor variant args =
  if L.length args <= 8
    then 0
    else case argumentsFor variant (L.map L.fst args) of
      Arguments _ n -> n

argumentBytes :: [(LowType, Operand)] -> Int
argumentBytes = argumentBytesFor DarwinArm64ABI

-- Saved register pairs, local size, first spill offset, stack-object
-- offsets, incoming argument bytes, and presence of a link register save.
data Frame = Frame [(A64Reg, A64Reg)] !Int !Int !(IntMap Int) !Int !Bool !FPSaves

savedBytes :: Frame -> Int
savedBytes (Frame pairs _ _ _ _ _ _) = 16 * L.length pairs

frameSize :: Frame -> Int
frameSize frame = case frame of
  Frame _ locals _ _ _ _ _ -> locals + savedBytes frame

spillOffset :: Frame -> Int -> Int
spillOffset (Frame _ _ base _ _ _ _) index = base + index * 8

frameOffset :: Frame -> Int -> Maybe Int
frameOffset (Frame _ _ _ indexes _ _ _) v = IM.lookup v indexes

canTailFor :: Arm64ABI -> Frame -> [(LowType, Operand)] -> Bool
canTailFor variant (Frame _ _ _ indexes incoming _ _) args =
  IM.null indexes && argumentBytesFor variant args <= incoming

canTail :: Frame -> [(LowType, Operand)] -> Bool
canTail = canTailFor DarwinArm64ABI

data Need = Need !Int !Int !(IntMap Int) !Bool

-- Static stack objects are laid out first, relative to the end of the
-- outgoing area. No wraparound is permitted while computing the frame.
plan :: Arm64ABI -> Int -> Need -> MachineInst -> Either String Need
plan variant incoming state inst = case state of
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
    Call _ _ args -> Right (Need (L.max out (argumentBytesFor variant args)) size offsets True)
    Tail _ args ->
      let n = argumentBytesFor variant args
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

saveRegisters :: Int -> [A64Reg]
saveRegisters mask =
  if mask == 0 then [] else X (countTrailingZerosInt mask) : saveRegisters (andInt mask (mask - 1))

savePairs :: [A64Reg] -> Bool -> [(A64Reg, A64Reg)]
savePairs regs calls = case regs of
  [] -> if calls then [(X 29, X 30)] else []
  [a] -> (a, XZR) : savePairs [] calls
  a : b : more -> (a, b) : savePairs more calls

-- A register-only call cannot need an outgoing argument area. Record
-- the single candidate for a deferred prologue. A static frame address
-- or a potentially stacked argument needs the complete Darwin plan.
data Calls = Leaf | Single !Int | Several | General

callsIn :: MachineFunction -> Calls
callsIn (MachineFunction _ _ _ blocks) =
  let scan acc remaining = case remaining of
        [] -> acc
        MachineBlock label body _ : more -> code label acc body more
      code label acc body more = case body of
        [] -> scan acc more
        inst : rest -> case inst of
          FrameIndex _ _ _ -> General
          Call _ _ args ->
            if L.length args > 8
              then General
              else case acc of
                Leaf -> code label (Single label) rest more
                _ -> code label Several rest more
          Tail _ args -> if L.length args > 8 then General else code label acc rest more
          _ -> code label acc rest more
   in scan Leaf blocks

incomingBytesFor :: Arm64ABI -> [(Int, LowType)] -> Int
incomingBytesFor variant params =
  if L.length params <= 8
    then 0
    else case argumentsFor variant (L.map L.snd params) of
      Arguments _ bytes -> bytes

emptyFrameFor :: Arm64ABI -> [(Int, LowType)] -> Frame
emptyFrameFor variant params = Frame [] 0 0 IM.empty (incomingBytesFor variant params) False emptyFP

maxDeferredOutgoingBytes :: Int
maxDeferredOutgoingBytes = 512

transientFrame :: Int -> Int -> Frame
transientFrame = transientFrameFP 0

transientFrameFP :: Int -> Int -> Int -> Frame
transientFrameFP maskFP outgoing mask =
  let fp = FPSaves (alignUp outgoing 8) maskFP IM.empty
   in Frame (savePairs (saveRegisters mask) True) (alignUp (callBase fp) 16) 0 IM.empty 0 True fp

data PairCheck = PairCheck !Int !Bool

-- Extract the exact saved GP bitmask directly from a transient Frame's actual
-- register pairs and verify its outgoing stack area and (X29, X30) link pair.
transientSavedMask :: Arm64ABI -> [(LowType, Operand)] -> Frame -> Either String Int
transientSavedMask variant args (Frame pairs locals base offsets incoming hasLR (FPSaves off fps sites)) =
  let outBytes = argumentBytesFor variant args
      expectedLocals = alignUp (alignUp outBytes 8 + 8 * popCountInt fps) 16
      addGP mask r = case r of
        X n ->
          if n >= 0 && n < 29 && andInt (bit n) general /= 0
            then
              if andInt mask (bit n) /= 0
                then Left "duplicate saved GP register in transient frame"
                else Right (orInt mask (bit n))
            else Left "invalid saved GP register in transient frame"
        _ -> Left "non-GP register in transient frame"
      step (PairCheck mask sawLink) (a, b) =
        if sawLink
          then Left "transient frame places registers after (X29, X30)"
          else case (a, b) of
            (X 29, X 30) -> Right (PairCheck mask True)
            _ -> case addGP mask a of
              Left err -> Left err
              Right m1 -> case b of
                XZR -> Right (PairCheck m1 False)
                _ -> case addGP m1 b of
                  Left err -> Left err
                  Right m2 -> Right (PairCheck m2 False)
   in if outBytes > maxDeferredOutgoingBytes
        then Left "transient frame outgoing area exceeds 512 bytes"
        else
          if off /= alignUp outBytes 8 || without fps (without simd preservedFP) /= 0 || L.not (IM.null sites) || locals /= expectedLocals || base /= 0 || L.not (IM.null offsets) || incoming /= 0 || L.not hasLR
            then Left "invalid transient frame layout"
            else case L.foldEither step (PairCheck 0 False) pairs of
              Left err -> Left err
              Right (PairCheck mask sawLink) ->
                if sawLink
                  then Right mask
                  else Left "transient frame missing (X29, X30) pair"

buildFrameFor :: Arm64ABI -> MachineFunction -> Allocation -> Either String Frame
buildFrameFor variant fn alloc = buildPlannedFor variant (callsIn fn) fn alloc

buildFrame :: MachineFunction -> Allocation -> Either String Frame
buildFrame = buildFrameFor DarwinArm64ABI

buildPlannedFor :: Arm64ABI -> Calls -> MachineFunction -> Allocation -> Either String Frame
buildPlannedFor = buildPlannedFP IM.empty

buildPlannedFP :: IntMap [Int] -> Arm64ABI -> Calls -> MachineFunction -> Allocation -> Either String Frame
buildPlannedFP masks variant info (MachineFunction _ params _ blocks) (Allocation _ slots saved savedFP) =
  let incoming = incomingBytesFor variant params
      -- A tail callee could have an argument pointing into this frame.
      -- In that case retain the frame until the callee has returned.
      capacity = if L.any hasStack blocks then 0 - 1 else incoming
      block state (MachineBlock _ body _) = L.foldEither (plan variant capacity) state body
      needs = case info of
        General -> L.foldEither block (Need 0 0 IM.empty False) blocks
        Leaf -> Right (Need 0 0 IM.empty False)
        _ -> Right (Need 0 0 IM.empty True)
   in case needs of
        Left err -> Left err
        Right (Need outgoing size offsets calls) ->
          let area = alignUp outgoing 16
              base = area + alignUp size 8
              fp = FPSaves (base + slots * 8) savedFP masks
              locals = alignUp (fpLimit fp) 16
              pairs = savePairs (saveRegisters saved) calls
              indexes = IM.map (\n -> area + n) offsets
           in if locals > 67108864 || slots < 0 || slots > 8388608
                then Left "stack frame exceeds 64 MiB"
                else Right (Frame pairs locals base indexes incoming calls fp)

buildPlanned :: Calls -> MachineFunction -> Allocation -> Either String Frame
buildPlanned = buildPlannedFor DarwinArm64ABI

-- A shift by twelve in ADD/SUB-immediate handles page-sized deltas.
-- Use a chain for very large frames, keeping SP aligned throughout.
adjust :: Bool -> A64Reg -> A64Reg -> Int -> [A64Inst]
adjust plus dst src amount =
  let op = if plus then AAddI else ASubI
   in if amount < 4096
        then [op dst src amount]
        else
          let page = L.min 16773120 ((amount / 4096) * 4096)
              rest = if page == amount then [] else adjust plus dst dst (amount - page)
           in op dst src page : rest

adjustStack :: Bool -> Int -> [A64Inst]
adjustStack plus n = if n == 0 then [] else adjust plus SP SP n

-- Loads used for spilling and copying never alter NZCV. The caller
-- supplies a scratch register that does not overlap a store source.
stackAccess :: Bool -> Int -> A64Reg -> A64Reg -> Int -> [A64Inst]
stackAccess load bits r scratch offset =
  let op = if load then ALoad else AStore
      size = bits / 8
   in if offset < 256 || (offset < 4096 * size && offset % size == 0)
        then [op bits r SP offset]
        else
          let page = (offset / 4096) * 4096
           in L.append (adjust True scratch SP page) [op bits r scratch (offset - page)]

saveMore :: Bool -> Int -> [(A64Reg, A64Reg)] -> [A64Inst]
saveMore load offset pairs = case pairs of
  [] -> []
  (a, b) : more ->
    let op = if load then ALdp else AStp
     in op a b SP offset : saveMore load (offset + 16) more

frameFP :: Frame -> FPSaves
frameFP (Frame _ _ _ _ _ _ fp) = fp

-- No DZR. Beyond signed imm7 * 8, use scalar accesses, reserving X17
-- for large pages. X16 and the outgoing argument registers may be live.
fpAccess :: Bool -> Int -> Int -> [A64Inst]
fpAccess load offset mask =
  let go rev off bits =
        if bits == 0
          then L.reverse rev
          else
            let a = D (countTrailingZerosInt bits)
                rest = andInt bits (bits - 1)
             in if rest /= 0 && off >= 0 && off <= 504 && remInt off 8 == 0
                  then
                    let b = D (countTrailingZerosInt rest)
                        op = if load then ALdp else AStp
                     in go (op a b SP off : rev) (off + 16) (andInt rest (rest - 1))
                  else
                    let next = L.foldlStrict (\xs i -> i : xs) rev (stackAccess load 64 a (X 17) off)
                     in seq next (go next (off + 8) rest)
   in go [] offset mask

prologue :: Frame -> [A64Inst]
prologue frame = case frame of
  Frame pairs locals _ _ _ calls (FPSaves off fps _) ->
    let bytes = savedBytes frame
        setup = if calls then [AAddI (X 29) SP (bytes - 16)] else []
        body = L.append setup (L.append (adjustStack False locals) (fpAccess False off fps))
     in case pairs of
          [] -> body
          (a, b) : more -> AStpPre a b SP (0 - bytes) : L.append (saveMore False 16 more) body

epilogue :: Frame -> [A64Inst]
epilogue frame = case frame of
  Frame pairs locals _ _ _ _ (FPSaves off fps _) ->
    let restore = case pairs of
          [] -> []
          (a, b) : more -> L.append (saveMore True 16 more) [ALdpPost a b SP (savedBytes frame)]
     in L.append (fpAccess True off fps) (L.append (adjustStack True locals) restore)
