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

-- Darwin places excess arguments at their natural alignment and size,
-- without rounding each one to a word. The register banks exhaust
-- independently. The final outgoing area is rounded to 16 bytes.
abi :: Int -> Int -> Int -> [Place] -> [LowType] -> Arguments
abi gp fp off rev types = case types of
  [] -> Arguments (L.reverse rev) off
  ty : rest ->
    let size = stackWidth ty / 8
        start = alignUp off size
        stacked = abi gp fp (start + size) (Stack start : rev) rest
     in if isDouble ty
          then
            if fp < 8
              then abi gp (fp + 1) off (Register (D fp) : rev) rest
              else stacked
          else
            if gp < 8
              then abi (gp + 1) fp off (Register (X gp) : rev) rest
              else stacked

arguments :: [LowType] -> Arguments
arguments = abi 0 0 0 []

argumentBytes :: [(LowType, Operand)] -> Int
argumentBytes args =
  if L.length args <= 8
    then 0
    else case arguments (L.map L.fst args) of
      Arguments _ n -> n

-- Saved register pairs, local size, first spill offset, stack-object
-- offsets, incoming argument bytes, and presence of a link register save.
data Frame = Frame [(A64Reg, A64Reg)] !Int !Int !(IntMap Int) !Int !Bool

savedBytes :: Frame -> Int
savedBytes (Frame pairs _ _ _ _ _) = 16 * L.length pairs

frameSize :: Frame -> Int
frameSize frame = case frame of
  Frame _ locals _ _ _ _ -> locals + savedBytes frame

spillOffset :: Frame -> Int -> Int
spillOffset (Frame _ _ base _ _ _) index = base + index * 8

frameOffset :: Frame -> Int -> Maybe Int
frameOffset (Frame _ _ _ indexes _ _) v = IM.lookup v indexes

canTail :: Frame -> [(LowType, Operand)] -> Bool
canTail (Frame _ _ _ indexes incoming _) args =
  IM.null indexes && argumentBytes args <= incoming

data Need = Need !Int !Int !(IntMap Int) !Bool

-- Static stack objects are laid out first, relative to the end of the
-- outgoing area. No wraparound is permitted while computing the frame.
plan :: Int -> Need -> MachineInst -> Either String Need
plan incoming state inst = case state of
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
    Call _ _ args -> Right (Need (L.max out (argumentBytes args)) size offsets True)
    Tail _ args ->
      let n = argumentBytes args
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

buildFrame :: MachineFunction -> Allocation -> Either String Frame
buildFrame fn alloc = buildPlanned (callsIn fn) fn alloc

buildPlanned :: Calls -> MachineFunction -> Allocation -> Either String Frame
buildPlanned info (MachineFunction _ params _ blocks) (Allocation _ slots saved) =
  let incoming =
        if L.length params <= 8
          then 0
          else case arguments (L.map L.snd params) of
            Arguments _ bytes -> bytes
      -- A tail callee could have an argument pointing into this frame.
      -- In that case retain the frame until the callee has returned.
      capacity = if L.any hasStack blocks then 0 - 1 else incoming
      block state (MachineBlock _ body _) = L.foldEither (plan capacity) state body
      needs = case info of
        General -> L.foldEither block (Need 0 0 IM.empty False) blocks
        Leaf -> Right (Need 0 0 IM.empty False)
        _ -> Right (Need 0 0 IM.empty True)
   in case needs of
        Left err -> Left err
        Right (Need outgoing size offsets calls) ->
          let area = alignUp outgoing 16
              base = area + alignUp size 8
              locals = alignUp (base + slots * 8) 16
              pairs = savePairs (saveRegisters saved) calls
              indexes = IM.map (\n -> area + n) offsets
           in if locals > 67108864 || slots < 0 || slots > 8388608
                then Left "stack frame exceeds 64 MiB"
                else Right (Frame pairs locals base indexes incoming calls)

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

prologue :: Frame -> [A64Inst]
prologue frame = case frame of
  Frame pairs locals _ _ _ calls ->
    let bytes = savedBytes frame
        setup = if calls then [AAddI (X 29) SP (bytes - 16)] else []
        body = L.append setup (adjustStack False locals)
     in case pairs of
          [] -> body
          (a, b) : more -> AStpPre a b SP (0 - bytes) : L.append (saveMore False 16 more) body

epilogue :: Frame -> [A64Inst]
epilogue frame = case frame of
  Frame pairs locals _ _ _ _ ->
    let restore = case pairs of
          [] -> []
          (a, b) : more -> L.append (saveMore True 16 more) [ALdpPost a b SP (savedBytes frame)]
     in L.append (adjustStack True locals) restore
