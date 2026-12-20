-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Arm64.Alloc where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.NCG.Arm64.Physical
import Bootstrap.NCG.Machine
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- The backend has two disjoint register banks. Wn and Xn name the
-- same home. A spill index numbers an eight-byte frame slot.
data Home = GP Int | FP Int | Spill Int

-- A dense table is immutable after construction. Its bounds are checked
-- on every external lookup just as they are during the mutable scan.
data Registers a = Sparse !(IntMap a) | Indexed !Int !Int !(Int -> Maybe a)

lookupReg :: forall a. Int -> Registers a -> Maybe a
lookupReg v regs = case regs of
  Sparse entries -> IM.lookup v entries
  Indexed low high get ->
    if v < low || v >= high then Nothing else get (v - low)

foldRegs :: forall a b. (b -> Int -> a -> b) -> b -> Registers a -> b
foldRegs step initial regs = case regs of
  Sparse entries -> IM.foldlWithKey step initial entries
  Indexed low high get ->
    let loop v state =
          if v >= high
            then state
            else case get (v - low) of
              Nothing -> loop (v + 1) state
              Just x -> let next = step state v x in seq next (loop (v + 1) next)
     in loop low initial

data Allocation = Allocation !(Registers Home) !Int !Int

-- First and last are closed positions. Uses at position p precede
-- definitions at p+1, so a dying input may share its output register.
-- Remaining fields are floating class, use count and a soft ABI hint.
data Interval = Interval !Int !Int !Bool !Int !Int

data References = References [A64Reg] [A64Reg] Bool

-- A block summary contains the values read before a local definition
-- and all definitions. References are kept in reverse program order.
data Summary = Summary !Int !Int !Int !IntSet !IntSet [References]

-- Check every operand's register class at first touch and each later
-- lookup. W and X views may alias, but crossing into D requires a move.
data Checked = Checked !(IntMap Interval) !Bool

data Scan = Scan !Int !Checked !IntSet !IntSet [References]

data LiveGraph = LiveGraph !Int !Checked !(IntMap Summary) !(IntMap [Int]) [(Int, IntSet)]

bit :: Int -> Int
bit i = shiftLInt 1 i

without :: Int -> Int -> Int
without flags removed = andInt flags (xorInt removed (0 - 1))

-- Each bank has an independent sequence of eight argument registers
-- and two return registers. The mask is a preference, never a fixed
-- allocation. Moves to and from the ABI are parallel operations.
prefer :: Int -> A64Reg -> IntMap Interval -> IntMap Interval
prefer n reg intervals =
  if n >= 8
    then intervals
    else case virtualId reg of
      Nothing -> intervals
      Just v ->
        IM.adjust
          (\(Interval start end fp count hints) -> Interval start end fp count (orInt hints (bit n)))
          v
          intervals

preferInputs :: Int -> Int -> [(LowType, Operand)] -> IntMap Interval -> IntMap Interval
preferInputs g f args intervals = case args of
  [] -> intervals
  (ty, x) : more ->
    let fp = isDouble ty
        next = case x of
          Reg r -> prefer (if fp then f else g) r intervals
          _ -> intervals
     in if fp then preferInputs g (f + 1) more next else preferInputs (g + 1) f more next

preferResults :: Int -> Int -> [(Int, LowType)] -> IntMap Interval -> IntMap Interval
preferResults g f values intervals = case values of
  [] -> intervals
  (v, ty) : more ->
    let fp = isDouble ty
        next = prefer (if fp then f else g) (virtual ty v) intervals
     in if fp then preferResults g (f + 1) more next else preferResults (g + 1) f more next

touch :: Int -> Int -> Checked -> A64Reg -> Checked
touch position uses (Checked intervals valid) reg = case virtualId reg of
  Nothing ->
    let zero = case reg of
          WZR -> True
          XZR -> True
          _ -> False
     in Checked intervals (valid && uses > 0 && zero)
  Just v ->
    let add interval ok = seq interval (Checked (IM.insert v interval intervals) ok)
     in case IM.lookup v intervals of
          Nothing -> add (Interval position position (floating reg) uses 0) valid
          Just (Interval start _ fp count hints) -> add (Interval start position fp (count + uses) hints) (valid && fp == floating reg)

expose :: IntSet -> IntSet -> A64Reg -> IntSet
expose defined live r = case virtualId r of
  Just v -> if IS.member v defined then live else IS.insert v live
  Nothing -> live

define :: IntSet -> A64Reg -> IntSet
define set r = case virtualId r of
  Nothing -> set
  Just v -> IS.insert v set

kill :: IntSet -> A64Reg -> IntSet
kill set r = case virtualId r of
  Nothing -> set
  Just v -> IS.delete v set

scan :: Scan -> MachineInst -> Scan
scan (Scan pos intervals live defined rev) i = case operands i of
  (reads, writes) ->
    let inputs = L.foldlStrict (touch pos 1) intervals reads
        Checked outputs valid = L.foldlStrict (touch (pos + 1) 0) inputs writes
        next = case i of
          Call results _ args -> preferResults 0 0 results (preferInputs 0 0 args outputs)
          Tail _ args -> preferInputs 0 0 args outputs
          Return args -> preferInputs 0 0 args outputs
          _ -> outputs
        call = case i of
          Call _ _ _ -> True
          _ -> False
        exposed = L.foldlStrict (expose defined) live reads
        defs = L.foldlStrict define defined writes
     in Scan (pos + 2) (Checked next valid) exposed defs (References reads writes call : rev)

scanBlock :: LiveGraph -> MachineBlock -> LiveGraph
scanBlock (LiveGraph start initial blocks predecessors work) (MachineBlock label body successors) =
  case L.foldlStrict scan (Scan start initial IS.empty IS.empty []) body of
    Scan end intervals live defs rev ->
      let info = Summary label start end live defs rev
          pred = L.foldlStrict (\m target -> IM.insertWith L.append target [label] m) predecessors successors
          pending = if IS.null live then work else (label, live) : work
       in LiveGraph (end + 1) intervals (IM.insert label info blocks) pred pending

-- Propagate only newly required live-ins, not the full program at each
-- iteration. A block/value pair enters its live-out set at most once.
data Pending = Pending !(IntMap IntSet) [(Int, IntSet)]

propagateTo :: IntMap Summary -> IntSet -> Pending -> Int -> Pending
propagateTo blocks demand state pred = case state of
  Pending outputs work ->
    let prior = IM.findWithDefault IS.empty pred outputs
        delta = IS.difference demand prior
     in if IS.null delta
          then state
          else case IM.lookup pred blocks of
            Nothing -> state
            Just (Summary _ _ _ exposed defs _) ->
              let more = IS.difference (IS.difference delta defs) exposed
                  rest = if IS.null more then work else (pred, more) : work
                  updated = IS.union prior delta
               in seq updated (Pending (IM.insert pred updated outputs) rest)

liveOut :: IntMap Summary -> IntMap [Int] -> Pending -> IntMap IntSet
liveOut blocks predecessors pending = case pending of
  Pending outputs [] -> outputs
  Pending outputs ((label, demand) : work) ->
    let preds = IM.findWithDefault [] label predecessors
        next = L.foldlStrict (propagateTo blocks demand) (Pending outputs work) preds
     in liveOut blocks predecessors next

-- A closed interval may contain holes. A value in a different branch
-- must not count as surviving a call just because that branch is placed
-- later in the text. Traverse each block backwards from its true live-out.
data Back = Back !IntSet !IntSet

backward :: Back -> References -> Back
backward (Back live across) (References reads writes call) =
  let through = L.foldlStrict kill live writes
      before = L.foldlStrict define through reads
   in Back before (if call then IS.union across through else across)

stretch :: Int -> IntMap Interval -> Int -> IntMap Interval
stretch pos intervals v =
  case IM.lookup v intervals of
    Nothing -> intervals
    Just (Interval start end fp count prefs) ->
      let next = Interval (L.min start pos) (L.max end pos) fp count prefs
       in seq next (IM.insert v next intervals)

data Ranges = Ranges !(Registers Interval) !IntSet

data Spans = Spans !(IntMap Interval) !IntSet

-- Uses and definitions already bound every forward-only live path.
-- A path can escape those bounds only at a backward edge. Stretch its
-- live-ins from the destination header through the latest backedge.
-- Iterating *all* live-ins at every sequential block is quadratic for
-- large environment initializers that accumulate values until the end.
extendBlock :: IntMap Summary -> IntMap [Int] -> IntMap IntSet -> Spans -> Summary -> Spans
extendBlock blocks preds outputs (Spans intervals across) (Summary label start _ exposed defs rev) =
  let lastEdge end pred = case IM.lookup pred blocks of
        Nothing -> end
        Just (Summary _ _ until _ _ _) -> L.max end until
      lastPred = L.foldlStrict lastEdge (0 - 1) (IM.findWithDefault [] label preds)
      outgoing = IM.findWithDefault IS.empty label outputs
      call (References _ _ isCall) = isCall
      extend incoming =
        let atStart = IS.foldl (stretch start) intervals incoming
         in IS.foldl (stretch lastPred) atStart incoming
      result incoming next =
        if lastPred >= start then Spans (extend incoming) next else Spans intervals next
   in if L.any call rev
        then case L.foldlStrict backward (Back outgoing across) rev of
          Back incoming next -> result incoming next
        else result (IS.union exposed (IS.difference outgoing defs)) across

data Analysis = Analysis Ranges (IntMap Summary) (IntMap [Int]) (IntMap IntSet) Bool

analyze :: MachineFunction -> Analysis
analyze (MachineFunction _ params _ body) =
  let bindings = L.map binding params
      Checked entries valid = L.foldlStrict (touch 0 0) (Checked IM.empty True) bindings
      graph = LiveGraph 1 (Checked (preferResults 0 0 params entries) valid) IM.empty IM.empty []
   in case L.foldlStrict scanBlock graph body of
        LiveGraph _ (Checked intervals ok) blocks preds work ->
          let outputs = liveOut blocks preds (Pending IM.empty work)
              live = case IM.foldl (extendBlock blocks preds outputs) (Spans intervals IS.empty) blocks of
                Spans spans crossed -> Ranges (Sparse spans) crossed
           in Analysis live blocks preds outputs ok

ranges :: MachineFunction -> Ranges
ranges fn = case analyze fn of
  Analysis live _ _ _ _ -> live

-- Apple reserves x18. x8, x9, x16 and x17 are reloads, call targets
-- or cycle temporaries. Floating point uses d0..7 and d16..27 only.
-- A live pointer at a collection is always in x19..28 or in the frame,
-- never hidden in a SIMD register or lost to a call-clobbered register.
preserved :: Int
preserved = bit 29 - bit 19

general :: Int
general = preserved + 255 + (bit 16 - bit 10)

simd :: Int
simd = 255 + (bit 28 - bit 16)

data Active = Active !Int !Int !Int !Int

-- Active entries are ordered by increasing end point. A bank has at
-- most 24 entries and is usually very small.
data Bank = Bank !Int [Active]

expire :: Int -> Bank -> Bank
expire start bank = case bank of
  Bank free [] -> bank
  Bank free (Active end _ reg _ : more) ->
    if end < start then expire start (Bank (orInt free (bit reg)) more) else bank

activate :: Active -> [Active] -> [Active]
activate item active = case item of
  Active end _ _ _ -> case active of
    [] -> [item]
    current : more -> case current of
      Active until _ _ _ -> if end <= until then item : active else current : activate item more

removeActive :: Int -> [Active] -> [Active]
removeActive v active = case active of
  [] -> []
  item : more -> case item of
    Active _ owner _ _ -> if owner == v then more else item : removeActive v more

evict :: Int -> Active -> Active -> Active
evict allowed current item = case current of
  Active end _ _ count -> case item of
    Active until _ reg uses ->
      if andInt allowed (bit reg) /= 0 && (uses < count || (uses == count && until > end))
        then item
        else current

data Entry = Entry !Int !Interval

data Assignment = Assignment [(Int, Home)] !Int !Int !Bank !Bank

assignHome :: IntSet -> Assignment -> Entry -> Assignment
assignHome across (Assignment homes slots saved gp fp) pair = case pair of
  Entry v (Interval start end floatingPoint count hints) ->
    let cross = IS.member v across
        allowed = if cross then (if floatingPoint then 0 else preserved) else (if floatingPoint then simd else general)
        bank = expire start (if floatingPoint then fp else gp)
        update allocated n mask next =
          if floatingPoint then Assignment allocated n mask gp next else Assignment allocated n mask next fp
        place allocated n free active r =
          let home = if floatingPoint then FP r else GP r
              mask = if floatingPoint || r < 19 then saved else orInt saved (bit r)
              next = Bank (without free (bit r)) (activate (Active end v r count) active)
           in update ((v, home) : allocated) n mask next
     in case bank of
          Bank free active ->
            let available = andInt allowed free
                preferred = andInt available hints
             in if available /= 0
                  then place homes slots free active (countTrailingZerosInt (if preferred == 0 then available else preferred))
                  else case L.foldlStrict (evict allowed) (Active end v 0 count) active of
                    Active _ target reg _ ->
                      let allocated = (target, Spill slots) : homes
                       in if target == v
                            then update allocated (slots + 1) saved bank
                            else place allocated (slots + 1) free (removeActive target active) reg

byStart :: IntMap [Entry] -> Int -> Interval -> IntMap [Entry]
byStart groups v interval = case interval of
  Interval start _ _ _ _ -> IM.insertWith L.append start [Entry v interval] groups

-- Assignment, any deferred-frame retry, and the independent audit all
-- use the same ordered intervals. They keep separate physical state.
data Ordered = Ordered !Int !Int [Entry]

orderIntervals :: Ranges -> Ordered
orderIntervals (Ranges intervals _) = Ordered 0 0 (L.concat (IM.elems (foldRegs byStart IM.empty intervals)))

allocateRanges :: Ranges -> Allocation
allocateRanges live@(Ranges _ across) = allocateOrdered (orderIntervals live) across

allocateOrdered :: Ordered -> IntSet -> Allocation
allocateOrdered (Ordered low high sorted) across =
  let initial = Assignment [] 0 0 (Bank general []) (Bank simd [])
   in case L.foldlStrict (assignHome across) initial sorted of
        Assignment changes slots saved _ _ -> Allocation (homeTable low high changes) slots saved

-- Apply changes in assignment order, including later evictions.
saveHomes :: forall s. STArray s (Maybe Home) -> Int -> [(Int, Home)] -> ST s ()
saveHomes cells low changes = case changes of
  [] -> stReturn ()
  (v, h) : more -> seq h (stBind (writeSTArray cells (v - low) (Just h)) (\_ -> saveHomes cells low more))

homeTable :: Int -> Int -> [(Int, Home)] -> Registers Home
homeTable low high changes =
  let forward = L.reverse changes
   in if low == high
        then Sparse (IM.fromList forward)
        else
          runST
            ( stBind
                (newSTArray (high - low) Nothing)
                ( \cells ->
                    stBind
                      (saveHomes cells low forward)
                      ( \_ ->
                          stBind (freezeSTArray cells) (\get -> stReturn (Indexed low high get))
                      )
                )
            )

allocate :: MachineFunction -> Allocation
allocate fn = allocateRanges (ranges fn)
