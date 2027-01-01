-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.Layout where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.NCG.X86_64.Fixup as F
import Bootstrap.NCG.X86_64.Physical
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

inverse :: Cond -> Cond
inverse c = case c of
  CO -> CNO
  CNO -> CO
  CB -> CAE
  CAE -> CB
  CE -> CNE
  CNE -> CE
  CBE -> CA
  CA -> CBE
  CS -> CNS
  CNS -> CS
  CP -> CNP
  CNP -> CP
  CL -> CGE
  CGE -> CL
  CLE -> CG
  CG -> CLE

data LocalBranch = Ordinary | Unconditional Int | Conditional Int (Int -> X64Inst)

branch :: X64Inst -> LocalBranch
branch i = case i of
  XJmp l -> Unconditional l
  XJcc c l -> Conditional l (XJcc (inverse c))
  _ -> Ordinary

-- Compact forward equivalence state for 8-byte aligned [rsp + off] (off >= 0):
--   rspEscaped : whole-function pre-scan flag (True if ANY instruction in the
--                function reads RSP/ESP as a value or address, regardless of
--                text order vs control-flow order after hot/cold reordering);
--                when True, any non-RSP memory write conservatively clears
--                cached stack slots.
--   liveMask   : exact union of all regMasks in slots
--                (bits 0..15 -> R 0..15 excl. RSP, bits 16..31 -> XMM 0..15),
--                giving O(1) zero-allocation skip on non-matching writes.
--   slots      : compact flat list of (offset, regMask), capped at
--                maxTrackedSlots (8) in exact MRU order (head = most recent).
data SlotState = SlotState !Bool !Int [(Int, Int)]

maxTrackedSlots :: Int
maxTrackedSlots = 8

clearAll :: SlotState -> SlotState
clearAll (SlotState esc _ _) = SlotState esc 0 []

regBit :: X64Reg -> Int
regBit r = case r of
  R n -> if n >= 0 && n < 16 && n /= 4 then shiftLInt 1 n else 0
  E n -> if n >= 0 && n < 16 && n /= 4 then shiftLInt 1 n else 0
  XMM n -> if n >= 0 && n < 16 then shiftLInt 1 (16 + n) else 0
  _ -> 0

isRspReg :: X64Reg -> Bool
isRspReg r = case r of
  R 4 -> True
  E 4 -> True
  _ -> False

-- Exhaustive check for whether an instruction can copy or derive an address
-- from RSP/ESP into another register or memory slot.
instEscapesRsp :: X64Inst -> Bool
instEscapesRsp inst = case inst of
  XLabel _ -> False
  XJmp _ -> False
  XJcc _ _ -> False
  XCallSym _ -> False
  XJmpSym _ -> False
  XCallReg _ -> False
  XJmpReg _ -> False
  XRet -> False
  XNop -> False
  XUd2 -> False
  XLeaSym _ _ -> False
  XLoadGotSym _ _ -> False
  XLea _ base _ -> isRspReg base
  XLeaIdx _ base idx _ _ -> isRspReg base || isRspReg idx
  XPush s -> isRspReg s
  XPop _ -> False
  XMov _ s -> isRspReg s
  XMovImm32 _ _ -> False
  XMovAbs _ _ -> False
  XLoadIdx _ _ _ idx -> isRspReg idx
  XStoreIdx _ s _ idx -> isRspReg s || isRspReg idx
  XLoad _ _ _ _ -> False
  XStore _ s _ _ -> isRspReg s
  XStoreImm _ _ _ _ -> False
  XAdd _ s -> isRspReg s
  XSub _ s -> isRspReg s
  XAnd _ s -> isRspReg s
  XOr _ s -> isRspReg s
  XXor _ s -> isRspReg s
  XCmp _ _ -> False
  XCmpRM _ _ _ -> False
  XSubRM _ _ _ -> False
  XOrMR _ _ s -> isRspReg s
  XOrMRIdx _ _ _ _ s -> isRspReg s
  XTest _ _ -> False
  XTest8 _ _ -> False
  XAddI _ _ -> False
  XSubI _ _ -> False
  XAndI _ _ -> False
  XOrI _ _ -> False
  XXorI _ _ -> False
  XCmpI _ _ -> False
  XTestI _ _ -> False
  XImul _ s -> isRspReg s
  XImulI _ s _ -> isRspReg s
  XNeg _ -> False
  XNot _ -> False
  XCqo -> False
  XCdq -> False
  XIdiv s -> isRspReg s
  XImul1 s -> isRspReg s
  XDiv s -> isRspReg s
  XShlI _ _ -> False
  XShrI _ _ -> False
  XSarI _ _ -> False
  XShlCL _ -> False
  XShrCL _ -> False
  XSarCL _ -> False
  XSetCC _ _ -> False
  XCmov _ _ s -> isRspReg s
  XMovZX8 _ s -> isRspReg s
  XMovZX16 _ s -> isRspReg s
  XMovSX8 _ s -> isRspReg s
  XMovSX16 _ s -> isRspReg s
  XMovSXD _ s -> isRspReg s
  XBsr _ s -> isRspReg s
  XBsf _ s -> isRspReg s
  XPopcnt _ s -> isRspReg s
  XBswap _ -> False
  XMovSD _ _ -> False
  XAddSD _ _ -> False
  XSubSD _ _ -> False
  XMulSD _ _ -> False
  XDivSD _ _ -> False
  XSqrtSD _ _ -> False
  XUcomisd _ _ -> False
  XXorPD _ _ -> False
  XAddSDM _ _ _ -> False
  XSubSDM _ _ _ -> False
  XMulSDM _ _ _ -> False
  XDivSDM _ _ _ -> False
  XUcomisdM _ _ _ -> False
  XCvtsi2sd _ s -> isRspReg s
  XCvttsd2si _ _ -> False
  XMovqToXmm _ s -> isRspReg s
  XMovqFromXmm _ _ -> False

-- Zero-allocation scalar pre-scan:
--   0 -> no aligned 64-bit [rsp+off] reload anywhere (skip IntSet + SlotState)
--   1 -> has [rsp+off] reload, RSP never escapes
--   2 -> has [rsp+off] reload, RSP escapes
scanFast :: Bool -> Bool -> [X64Inst] -> Int
scanFast hasLoad esc xs =
  seq
    hasLoad
    ( seq
        esc
        ( case xs of
            [] -> if hasLoad then (if esc then 2 else 1) else 0
            i : rest ->
              let hasLoad1 =
                    if hasLoad
                      then True
                      else case i of
                        XLoad 64 _ (R 4) off -> off >= 0 && andInt off 7 == 0
                        _ -> False
                  esc1 = if esc then True else instEscapesRsp i
               in if hasLoad1 && esc1
                    then 2
                    else scanFast hasLoad1 esc1 rest
        )
    )

-- Exact set of labels targeted by any surviving branch after fallthrough
-- elision. Only invoked on functions that actually have [rsp+off] reloads.
-- Unreferenced XLabels remain in the stream (preserving MachineVerify's
-- entry-prologue latch) while preserving SlotState across fallthrough edges.
scanRefs :: IntSet -> [X64Inst] -> IntSet
scanRefs refs xs =
  seq
    refs
    ( case xs of
        [] -> refs
        XJcc _ a : XJmp b : XLabel next : more ->
          let refs1 =
                if a == next
                  then if b == next then refs else IS.insert b refs
                  else if b == next then IS.insert a refs else IS.insert b (IS.insert a refs)
           in scanRefs refs1 (XLabel next : more)
        XJmp a : XLabel next : more ->
          let refs1 = if a == next then refs else IS.insert a refs
           in scanRefs refs1 (XLabel next : more)
        XJcc _ a : rest -> scanRefs (IS.insert a refs) rest
        XJmp a : rest -> scanRefs (IS.insert a refs) rest
        _ : rest -> scanRefs refs rest
    )

-- Strict 1-argument tail-recursive whole-function RSP escape pre-scan.
anyInstEscapesRsp :: [X64Inst] -> Bool
anyInstEscapesRsp xs = case xs of
  [] -> False
  i : rest -> if instEscapesRsp i then True else anyInstEscapesRsp rest

lookupSlot :: Int -> [(Int, Int)] -> Int
lookupSlot off xs = case xs of
  [] -> 0
  (k, m) : rest -> if k == off then m else lookupSlot off rest

killSlots :: Int -> SlotState -> [(Int, Int)] -> SlotState
killSlots keep acc@(SlotState esc accLive accList) xs = case xs of
  [] -> SlotState esc accLive (L.reverse accList)
  (off, mask) : rest ->
    let m1 = andInt mask keep
     in if m1 == 0
          then killSlots keep acc rest
          else
            let l1 = orInt accLive m1
                next = SlotState esc l1 ((off, m1) : accList)
             in seq l1 (seq next (killSlots keep next rest))

killMask :: Int -> SlotState -> SlotState
killMask killed state@(SlotState esc live slots) =
  if killed == 0 || andInt live killed == 0
    then state
    else killSlots (xorInt killed (0 - 1)) (SlotState esc 0 []) slots

killReg :: X64Reg -> SlotState -> SlotState
killReg r state =
  if isRspReg r then clearAll state else killMask (regBit r) state

dropSlot :: Int -> SlotState -> [(Int, Int)] -> SlotState
dropSlot target acc@(SlotState esc accLive accList) xs = case xs of
  [] -> SlotState esc accLive (L.reverse accList)
  entry@(off, mask) : rest ->
    if off == target
      then dropSlot target acc rest
      else
        let l1 = orInt accLive mask
            next = SlotState esc l1 (entry : accList)
         in seq l1 (seq next (dropSlot target next rest))

clearSlot :: Int -> SlotState -> SlotState
clearSlot off state@(SlotState esc _ slots) =
  if off < 0 || andInt off 7 /= 0
    then clearAll state
    else
      if lookupSlot off slots == 0
        then state
        else dropSlot off (SlotState esc 0 []) slots

takeOtherSlots :: Int -> Int -> SlotState -> [(Int, Int)] -> SlotState
takeOtherSlots target budget acc@(SlotState esc accLive accList) xs =
  if budget <= 0
    then SlotState esc accLive (L.reverse accList)
    else case xs of
      [] -> SlotState esc accLive (L.reverse accList)
      entry@(off, mask) : rest ->
        if off == target
          then takeOtherSlots target budget acc rest
          else
            let l1 = orInt accLive mask
                next = SlotState esc l1 (entry : accList)
             in seq l1 (seq next (takeOtherSlots target (budget - 1) next rest))

setSlot :: Int -> Int -> SlotState -> SlotState
setSlot off mask state@(SlotState esc _ slots) =
  if off < 0 || andInt off 7 /= 0
    then clearAll state
    else
      if mask == 0
        then clearSlot off state
        else case takeOtherSlots off (maxTrackedSlots - 1) (SlotState esc mask []) slots of
          SlotState esc1 live1 kept -> SlotState esc1 live1 ((off, mask) : kept)

addSlotBit :: Int -> Int -> SlotState -> SlotState
addSlotBit off b state =
  if off < 0 || andInt off 7 /= 0 || b == 0
    then state
    else case killMask b state of
      st1@(SlotState _ _ slots1) ->
        let old = lookupSlot off slots1
         in setSlot off (orInt old b) st1

copySlots :: Int -> Int -> SlotState -> [(Int, Int)] -> SlotState
copySlots dstBit srcBit acc@(SlotState esc accLive accList) xs = case xs of
  [] -> SlotState esc accLive (L.reverse accList)
  entry@(off, mask) : rest ->
    if andInt mask srcBit /= 0
      then
        let m1 = orInt mask dstBit
            l1 = orInt accLive m1
            next = SlotState esc l1 ((off, m1) : accList)
         in seq l1 (seq next (copySlots dstBit srcBit next rest))
      else
        let l1 = orInt accLive mask
            next = SlotState esc l1 (entry : accList)
         in seq l1 (seq next (copySlots dstBit srcBit next rest))

copySlotBit :: Int -> Int -> SlotState -> SlotState
copySlotBit dstBit srcBit state =
  let cleared@(SlotState esc live slots) = killMask dstBit state
   in if srcBit == 0 || andInt live srcBit == 0
        then cleared
        else copySlots dstBit srcBit (SlotState esc 0 []) slots

-- Update forward stack-slot equivalence state for any emitted physical
-- instruction (exhaustive over X64Inst so new instructions are never missed).
-- Preserves facts across XJcc fallthrough; clears cached slots (while keeping
-- whole-function rspEscaped) on labels, calls, jumps, returns, any RSP
-- mutation, and any non-RSP store when rspEscaped is True.
stepSlots :: X64Inst -> SlotState -> SlotState
stepSlots inst state = case inst of
  XLabel _ -> clearAll state
  XJmp _ -> clearAll state
  XJcc _ _ -> state
  XCallSym _ -> clearAll state
  XJmpSym _ -> clearAll state
  XCallReg _ -> clearAll state
  XJmpReg _ -> clearAll state
  XRet -> clearAll state
  XNop -> state
  XUd2 -> clearAll state
  XLeaSym d _ -> killReg d state
  XLoadGotSym d _ -> killReg d state
  XLea d _ _ -> killReg d state
  XLeaIdx d _ _ _ _ -> killReg d state
  XPush _ -> clearAll state
  XPop _ -> clearAll state
  XMov d s -> case (d, s) of
    (R a, R b) ->
      if a == 4
        then clearAll state
        else
          if b == 4
            then killReg d state
            else
              if a == b
                then state
                else copySlotBit (shiftLInt 1 a) (shiftLInt 1 b) state
    _ -> killReg d state
  XMovImm32 d _ -> killReg d state
  XMovAbs d _ -> killReg d state
  XLoadIdx _ d _ _ -> killReg d state
  XStoreIdx _ _ base _ -> case base of
    R 4 -> clearAll state
    _ -> case state of
      SlotState True _ _ -> clearAll state
      _ -> state
  XLoad _ d _ _ -> killReg d state
  XStore w s base off -> case base of
    R 4 ->
      if w == 64
        then case s of
          R a -> if a == 4 then clearSlot off state else setSlot off (shiftLInt 1 a) state
          XMM a -> setSlot off (shiftLInt 1 (16 + a)) state
          _ -> clearSlot off state
        else clearAll state
    _ -> case state of
      SlotState True _ _ -> clearAll state
      _ -> state
  XStoreImm w base off _ -> case base of
    R 4 -> if w == 64 then clearSlot off state else clearAll state
    _ -> case state of
      SlotState True _ _ -> clearAll state
      _ -> state
  XAdd d _ -> killReg d state
  XSub d _ -> killReg d state
  XAnd d _ -> killReg d state
  XOr d _ -> killReg d state
  XXor d _ -> killReg d state
  XCmp _ _ -> state
  XCmpRM _ _ _ -> state
  XSubRM d _ _ -> killReg d state
  XOrMR base _ _ -> case base of
    R 4 -> clearAll state
    _ -> case state of
      SlotState True _ _ -> clearAll state
      _ -> state
  XOrMRIdx base _ _ _ _ -> case base of
    R 4 -> clearAll state
    _ -> case state of
      SlotState True _ _ -> clearAll state
      _ -> state
  XTest _ _ -> state
  XTest8 _ _ -> state
  XAddI d _ -> killReg d state
  XSubI d _ -> killReg d state
  XAndI d _ -> killReg d state
  XOrI d _ -> killReg d state
  XXorI d _ -> killReg d state
  XCmpI _ _ -> state
  XTestI _ _ -> state
  XImul d _ -> killReg d state
  XImulI d _ _ -> killReg d state
  XNeg d -> killReg d state
  XNot d -> killReg d state
  XCqo -> killMask (shiftLInt 1 2) state
  XCdq -> killMask (shiftLInt 1 2) state
  XIdiv _ -> killMask (orInt (shiftLInt 1 0) (shiftLInt 1 2)) state
  XImul1 _ -> killMask (orInt (shiftLInt 1 0) (shiftLInt 1 2)) state
  XDiv _ -> killMask (orInt (shiftLInt 1 0) (shiftLInt 1 2)) state
  XShlI d _ -> killReg d state
  XShrI d _ -> killReg d state
  XSarI d _ -> killReg d state
  XShlCL d -> killReg d state
  XShrCL d -> killReg d state
  XSarCL d -> killReg d state
  XSetCC _ d -> killReg d state
  XCmov _ d _ -> killReg d state
  XMovZX8 d _ -> killReg d state
  XMovZX16 d _ -> killReg d state
  XMovSX8 d _ -> killReg d state
  XMovSX16 d _ -> killReg d state
  XMovSXD d _ -> killReg d state
  XBsr d _ -> killReg d state
  XBsf d _ -> killReg d state
  XPopcnt d _ -> killReg d state
  XBswap d -> killReg d state
  XMovSD d s -> case (d, s) of
    (XMM a, XMM b) ->
      if a == b
        then state
        else copySlotBit (shiftLInt 1 (16 + a)) (shiftLInt 1 (16 + b)) state
    _ -> killReg d state
  XAddSD d _ -> killReg d state
  XSubSD d _ -> killReg d state
  XMulSD d _ -> killReg d state
  XDivSD d _ -> killReg d state
  XSqrtSD d _ -> killReg d state
  XUcomisd _ _ -> state
  XXorPD d _ -> killReg d state
  XAddSDM d _ _ -> killReg d state
  XSubSDM d _ _ -> killReg d state
  XMulSDM d _ _ -> killReg d state
  XDivSDM d _ _ -> killReg d state
  XUcomisdM _ _ _ -> state
  XCvtsi2sd d _ -> killReg d state
  XCvttsd2si d _ -> killReg d state
  XMovqToXmm d _ -> killReg d state
  XMovqFromXmm d _ -> killReg d state

samePhysReg :: X64Reg -> X64Reg -> Bool
samePhysReg a b = case (a, b) of
  (R x, R y) -> x == y
  (E x, E y) -> x == y
  _ -> False

-- Bitwise AND/OR/XOR set ZF, SF, PF identically to TEST d, d and clear CF=OF=0.
-- A 32-bit AND with a non-negative 31-bit immediate also zero-extends bits 31..63
-- so its flags match a 64-bit TEST on the same register as well.
setsTestFlagsFor :: X64Reg -> X64Inst -> Bool
setsTestFlagsFor target inst = case inst of
  XAnd d _ -> samePhysReg d target
  XOr d _ -> samePhysReg d target
  XXor d _ -> samePhysReg d target
  XAndI d imm -> case (d, target) of
    (E x, R y) -> x == y && imm >= 0 && imm <= 2147483647
    _ -> samePhysReg d target
  XOrI d _ -> samePhysReg d target
  XXorI d _ -> samePhysReg d target
  _ -> False

-- Fast zero-SlotState fallthrough pass for functions with no aligned 64-bit
-- [rsp+off] reloads (the common case: avoids SlotState and IntSet allocation).
fallthroughNoSpill :: [X64Inst] -> [X64Inst] -> [X64Inst]
fallthroughNoSpill acc stream =
  seq
    acc
    ( case stream of
        [] -> acc
        XTest a b : rest ->
          let redundant =
                samePhysReg a b
                  && ( case acc of
                         prev : _ -> setsTestFlagsFor a prev
                         [] -> False
                     )
           in if redundant then fallthroughNoSpill acc rest else fallthroughNoSpill (XTest a b : acc) rest
        XMov (R a) (R b) : rest ->
          if a == b
            then fallthroughNoSpill acc rest
            else case rest of
              XMov (R c) (R d) : more ->
                if b == c && a == d && a /= 4 && b /= 4
                  then fallthroughNoSpill (XMov (R a) (R b) : acc) more
                  else fallthroughNoSpill (XMov (R a) (R b) : acc) rest
              _ -> fallthroughNoSpill (XMov (R a) (R b) : acc) rest
        XMovSD (XMM a) (XMM b) : rest ->
          if a == b then fallthroughNoSpill acc rest else fallthroughNoSpill (XMovSD (XMM a) (XMM b) : acc) rest
        XJcc c a : XJmp b : XLabel next : more ->
          if a == next
            then
              if b == next
                then fallthroughNoSpill acc (XLabel next : more)
                else fallthroughNoSpill (XJcc (inverse c) b : acc) (XLabel next : more)
            else
              if b == next
                then fallthroughNoSpill (XJcc c a : acc) (XLabel next : more)
                else fallthroughNoSpill (XJcc c a : acc) (XJmp b : XLabel next : more)
        XJmp a : XLabel next : more ->
          if a == next
            then fallthroughNoSpill acc (XLabel next : more)
            else fallthroughNoSpill (XJmp a : acc) (XLabel next : more)
        i : rest -> fallthroughNoSpill (i : acc) rest
    )

-- Remove explicit jumps to the next block, invert conditional jumps
-- whose taken target is the next block, drop redundant 64-bit GP and
-- XMM self-copies, drop redundant XTest after flag-identical bitwise ALU,
-- and eliminate or downgrade redundant 64-bit stack reloads whose slot
-- value is still live in a physical register (without removing original
-- stores, altering RFLAGS, or polluting 32-bit E views).
-- Strict tail-recursive accumulation (<= 4 args) keeps stack usage O(1).
fallthrough :: [X64Inst] -> [X64Inst]
fallthrough instructions =
  let scanCode = scanFast False False instructions
   in if scanCode == 0
        then L.reverse (fallthroughNoSpill [] instructions)
        else
          let refs = scanRefs IS.empty instructions
              initState = SlotState (scanCode == 2) 0 []
              push acc st x rest =
                let next = x : acc
                    st1 = stepSlots x st
                 in seq next (seq st1 (go next st1 rest))
              go acc st@(SlotState _ _ slots) stream = case stream of
                [] -> acc
                XLabel l : rest ->
                  let next = XLabel l : acc
                      st1 = if IS.member l refs then clearAll st else st
                   in seq next (seq st1 (go next st1 rest))
                XTest a b : rest ->
                  let redundant =
                        samePhysReg a b
                          && ( case acc of
                                 prev : _ -> setsTestFlagsFor a prev
                                 [] -> False
                             )
                   in if redundant then go acc st rest else push acc st (XTest a b) rest
                XMov (R a) (R b) : rest ->
                  if a == b
                    then go acc st rest
                    else case rest of
                      XMov (R c) (R d) : more ->
                        if b == c && a == d && a /= 4 && b /= 4
                          then push acc st (XMov (R a) (R b)) more
                          else push acc st (XMov (R a) (R b)) rest
                      _ -> push acc st (XMov (R a) (R b)) rest
                XMovSD (XMM a) (XMM b) : rest ->
                  if a == b then go acc st rest else push acc st (XMovSD (XMM a) (XMM b)) rest
                inst@(XLoad 64 d (R 4) off) : rest ->
                  if off >= 0 && andInt off 7 == 0
                    then case d of
                      R dn ->
                        if dn == 4
                          then push acc st inst rest
                          else
                            let b = shiftLInt 1 dn
                                mask = lookupSlot off slots
                             in if mask /= 0
                                  then
                                    if andInt mask b /= 0
                                      then go acc st rest
                                      else
                                        let gpMask = andInt mask 65535
                                         in if gpMask /= 0
                                              then
                                                let src = countTrailingZerosInt gpMask
                                                    next = XMov (physR dn) (physR src) : acc
                                                    st1 = addSlotBit off b st
                                                 in seq next (seq st1 (go next st1 rest))
                                              else
                                                let next = inst : acc
                                                    st1 = addSlotBit off b st
                                                 in seq next (seq st1 (go next st1 rest))
                                  else
                                    let next = inst : acc
                                        st1 = addSlotBit off b st
                                     in seq next (seq st1 (go next st1 rest))
                      XMM dn ->
                        let b = shiftLInt 1 (16 + dn)
                            mask = lookupSlot off slots
                         in if mask /= 0
                              then
                                if andInt mask b /= 0
                                  then go acc st rest
                                  else
                                    let fpMask = unsignedShiftRInt mask 16
                                     in if fpMask /= 0
                                          then
                                            let src = countTrailingZerosInt fpMask
                                                next = XMovSD (physXMM dn) (physXMM src) : acc
                                                st1 = addSlotBit off b st
                                             in seq next (seq st1 (go next st1 rest))
                                          else
                                            let next = inst : acc
                                                st1 = addSlotBit off b st
                                             in seq next (seq st1 (go next st1 rest))
                              else
                                let next = inst : acc
                                    st1 = addSlotBit off b st
                                 in seq next (seq st1 (go next st1 rest))
                      _ -> push acc st inst rest
                    else push acc st inst rest
                XJcc c a : XJmp b : XLabel next : more ->
                  if a == next
                    then
                      if b == next
                        then go acc st (XLabel next : more)
                        else push acc st (XJcc (inverse c) b) (XLabel next : more)
                    else
                      if b == next
                        then push acc st (XJcc c a) (XLabel next : more)
                        else push acc st (XJcc c a) (XJmp b : XLabel next : more)
                XJmp a : XLabel next : more ->
                  if a == next
                    then go acc st (XLabel next : more)
                    else push acc st (XJmp a) (XLabel next : more)
                i : rest -> push acc st i rest
           in seq refs (seq initState (L.reverse (go [] initState instructions)))

positionBranches :: [X64Inst] -> Either String F.Positioned
positionBranches = F.positionBranches

layout :: [X64Inst] -> Either String [X64Inst]
layout instructions = L.mapEither F.stream (positionBranches (fallthrough instructions))

-- Coalescing can empty a split edge. Record isolated forwarding blocks
-- whose only instruction is an unconditional jump, and redirect incoming
-- branches while restoring forward order.
-- A field edge overwrites two registers with the selected field before
-- jumping to a shared continuation. Keep its label and body intact for
-- incoming fallthroughs and other branches.
data LocalEdge = Forward Int | Field !Int !Int !Int Int | FieldSelf !Int !Int Int

data Blocks = Blocks !(IntMap LocalEdge) [X64Inst]

fieldRegister :: Int -> Bool
fieldRegister n = n >= 0 && n < 16 && n /= 4

finishBlock :: IntMap LocalEdge -> [X64Inst] -> Blocks
finishBlock hops rev = case rev of
  XJmp dest : XLabel label : prior : _ ->
    let forward = Blocks (IM.insert label (Forward dest) hops) rev
     in case prior of
          XJmp _ -> forward
          XRet -> forward
          XJmpSym _ -> forward
          XJmpReg _ -> forward
          XUd2 -> forward
          _ -> Blocks hops rev
  XJmp dest : XMov (R base) (R tmp) : XLoad 64 (R d) (R s) off : XLabel label : _ ->
    if d == tmp && s == base && base /= tmp && fieldRegister base && fieldRegister tmp && fitsImm32 off
      then Blocks (IM.insert label (Field base tmp off dest) hops) rev
      else Blocks hops rev
  XJmp dest : XLoad 64 (R d) (R s) off : XLabel label : _ ->
    if d == s && fieldRegister d && d /= 10 && fitsImm32 off
      then Blocks (IM.insert label (FieldSelf d off dest) hops) rev
      else Blocks hops rev
  _ -> Blocks hops rev

threadJumps :: Blocks -> [X64Inst]
threadJumps (Blocks hops rev) =
  let target l = case IM.lookup l hops of
        Just (Forward n) -> case IM.lookup n hops of
          Just (Forward _) -> l
          _ -> n
        _ -> l
      rewrite i = case i of
        XJmp l -> XJmp (target l)
        XJcc c l -> XJcc c (target l)
        _ -> i
      walk done xs = case xs of
        [] -> done
        XJmp dest : XLabel l : rest ->
          if target l /= l
            then walk done rest
            else
              let next = XLabel l : XJmp (target dest) : done
               in seq next (walk next rest)
        XJmp b : XJcc c a : rest ->
          let keep = XJcc c (target a) : XJmp (target b) : done
              -- Both arms overwrite the same register(s) with a selected field.
              -- Select an adjustment to the base without changing flags, then
              -- issue just one load at the false arm's original displacement.
              select = case IM.lookup a hops of
                Just (Field base tmp yes k) -> case IM.lookup b hops of
                  Just (Field s d no exit) ->
                    let delta = yes - no
                     in if base == s && tmp == d && k == exit && k /= a && k /= b && yes /= no && fitsImm32 delta
                          then
                            XLea (R tmp) (R base) delta
                              : XCmov c (R base) (R tmp)
                              : XLoad 64 (R tmp) (R base) no
                              : XMov (R base) (R tmp)
                              : XJmp (target k)
                              : done
                          else keep
                  _ -> keep
                Just (FieldSelf base yes k) -> case IM.lookup b hops of
                  Just (FieldSelf s no exit) ->
                    let delta = yes - no
                     in if base == s && k == exit && k /= a && k /= b && yes /= no && fitsImm32 delta
                          then
                            XLea (R 10) (R base) delta
                              : XCmov c (R base) (R 10)
                              : XLoad 64 (R base) (R base) no
                              : XJmp (target k)
                              : done
                          else keep
                  _ -> keep
                _ -> keep
              next = case done of
                XLabel l : _ -> if l == a || l == b then keep else select
                _ -> keep
           in seq next (walk next rest)
        i : rest ->
          let item = rewrite i
              next = item : done
           in seq next (walk next rest)
   in if IM.null hops then L.reverse rev else walk [] rev
