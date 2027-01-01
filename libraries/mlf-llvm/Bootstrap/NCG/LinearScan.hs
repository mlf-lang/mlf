-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.LinearScan
  ( SignedDivPlan (..),
    planSignedDiv64,
    shareFPLiterals,
    Home (..),
    Registers (..),
    lookupReg,
    foldRegs,
    Allocation (..),
    FPSaves (..),
    emptyFP,
    callBase,
    fpLimit,
    callMasks,
    fpMask,
    fpCrossings,
    hotCrossings,
    coldFPMasks,
    Interval (..),
    bit,
    without,
    Pending (..),
    stretch,
    Active (..),
    Bank (..),
    expire,
    activate,
    removeActive,
    evict,
    Spills (..),
    spillCount,
    expireSpills,
    acquireSpill,
    Entry (..),
    Assignment (..),
    assignInterval,
    assignIntervalHinted,
    byStart,
    Ordered (..),
    orderIntervalsFrom,
    saveHomes,
    homeTable,
    addPredEdge,
    mergeSuccsLive,
    Table (..),
    Event (..),
    Live (..),
    emptyLive,
    members,
    merge,
    insertLive,
    deleteLive,
    touchTable,
    addEvent,
    collectDense,
    outgoing,
    Backedge (..),
    extend,
    stretchEdges,
  )
where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Both selectors lower signed i64 division and remainder from this plan.
-- DivMagic holds a signed multiplier, a post-shift and the coefficient
-- of the dividend to add to the signed high half before that shift.
data SignedDivPlan = DivOne | DivPow2 !Int !Bool | DivMagic !Int !Int !Int

data DivPair = DivPair !Int !Int

-- Unsigned (u / v, u % v), 0 < v < 2^63. Divide the top 63 bits
-- with signed arithmetic, then bring down the last bit. The doubled
-- remainder fits an unsigned word but need not fit a signed one.
udivrem64 :: Int -> Int -> DivPair
udivrem64 u v =
  let half = unsignedShiftRInt u 1
      q = shiftLInt (quotInt half v) 1
      r = shiftLInt (remInt half v) 1 + andInt u 1
   in if unsignedLtInt r v then DivPair q r else DivPair (q + 1) (r - v)

-- One more zero bit of the numerator, with the same unsigned carry.
doublePair :: Int -> DivPair -> DivPair
doublePair v (DivPair q r) =
  let qq = shiftLInt q 1
      rr = shiftLInt r 1
   in if unsignedLtInt rr v then DivPair qq rr else DivPair (qq + 1) (rr - v)

-- Hacker's Delight, Fig. 10-1, widened to 64 bits. On entry the
-- pairs divide 2^(p-1) by anc and |d|. Strict pairs and four arguments
-- also keep the native Win64 loop tail-callable.
data DivBounds = DivBounds !Int !Int !Int

magicLoop :: DivBounds -> Int -> DivPair -> DivPair -> Maybe SignedDivPlan
magicLoop bounds@(DivBounds d ad anc) p first second =
  case doublePair anc first of
    next1@(DivPair q1 r1) -> case doublePair ad second of
      next2@(DivPair q2 r2) ->
        let delta = ad - r2
            mag = q2 + 1
            m = if d < 0 then 0 - mag else mag
            fix = if d > 0 && m < 0 then 1 else if d < 0 && m > 0 then 0 - 1 else 0
         in if unsignedLtInt q1 delta || (q1 == delta && r1 == 0)
              then if p < 127 then magicLoop bounds (p + 1) next1 next2 else Nothing
              else Just (DivMagic m (p - 64) fix)

planSignedDiv64 :: Int -> Maybe SignedDivPlan
planSignedDiv64 d =
  let two63 = shiftLInt 1 63
      ad = if d < 0 then 0 - d else d
   in if d == 0 || d == 0 - 1 || d == two63
        then Nothing
        else
          if d == 1
            then Just DivOne
            else
              if andInt ad (ad - 1) == 0
                then Just (DivPow2 (countTrailingZerosInt ad) (d < 0))
                else case udivrem64 two63 ad of
                  second@(DivPair _ r) ->
                    -- anc = t - 1 - t % ad for t = 2^63 + (d < 0). Reuse
                    -- the remainder from the second pair. Only a carry in
                    -- r + 1 changes anc, making it 2^63 (e.g. d = -3).
                    let anc = if d < 0 && r == ad - 1 then two63 else two63 - 1 - r
                        first = if anc == two63 then DivPair 1 0 else udivrem64 two63 anc
                     in magicLoop (DivBounds d ad anc) 64 first second

-- Reserve selector temporaries for repeated expensive binary64 literals.
-- The first scan marks their first use by operand number. No temporary
-- is allocated for a singleton, a call argument or an outgoing edge.
-- Clearing both maps at a call keeps every new interval inside one
-- call-free segment. Negative ids stay private to instruction selection.
data LiteralUses = LiteralUses !Int !(IntMap Int) !IntSet

data LiteralScan = LiteralScan !Int !Int !(IntMap Int) ![LowInst]

shareFPLiterals :: (Int -> Bool) -> Int -> [LowInst] -> (Int, [LowInst])
shareFPLiterals expensive tmp body =
  let note st@(LiteralUses i seen starts) v = case v of
        LBits n ->
          if expensive n
            then case IM.lookup n seen of
              Nothing -> LiteralUses (i + 1) (IM.insert n i seen) starts
              Just pos -> LiteralUses (i + 1) seen (IS.insert pos starts)
            else st
        _ -> st
      scan st inst = case inst of
        LBin _ LF64 _ x y -> note (note st x) y
        LCmp _ LF64 _ x y -> note (note st x) y
        LSelect _ LF64 _ x y -> note (note st x) y
        LCopy _ LF64 x -> note st x
        LUnary _ _ _ x -> note st x
        LStore LF64 x _ _ -> note st x
        LCall _ _ _ -> case st of
          LiteralUses i _ starts -> LiteralUses i IM.empty starts
        _ -> st
      LiteralUses _ _ repeated = L.foldlStrict scan (LiteralUses 0 IM.empty IS.empty) body
      use st@(LiteralScan i next regs rev) v = case v of
        LBits n ->
          if expensive n
            then
              if IS.member i repeated
                then (LiteralScan (i + 1) (next - 1) (IM.insert n next regs) (LCopy next LF64 v : rev), LReg next)
                else
                  ( LiteralScan (i + 1) next regs rev,
                    case IM.lookup n regs of
                      Just r -> LReg r
                      Nothing -> v
                  )
            else (st, v)
        _ -> (st, v)
      put (LiteralScan i next regs rev) op = seq op (LiteralScan i next regs (op : rev))
      rewrite st inst =
        let one f x = case use st x of
              (a, v) -> seq a (put a (f v))
            two f x y = case use st x of
              (a, v) -> case use a y of
                (b, w) -> seq b (put b (f v w))
         in case inst of
              LBin d LF64 op x y -> two (LBin d LF64 op) x y
              LCmp d LF64 op x y -> two (LCmp d LF64 op) x y
              LSelect d LF64 p x y -> two (LSelect d LF64 p) x y
              LCopy d LF64 x -> one (LCopy d LF64) x
              LUnary d t op x -> one (LUnary d t op) x
              LStore LF64 x base off -> one (\v -> LStore LF64 v base off) x
              LCall _ _ _ -> case st of
                LiteralScan i next _ rev -> LiteralScan i next IM.empty (inst : rev)
              _ -> put st inst
   in if IS.null repeated
        then (tmp, body)
        else case L.foldlStrict rewrite (LiteralScan 0 tmp IM.empty []) body of
          LiteralScan _ next _ rev -> (next, L.reverse rev)

-- Two disjoint register banks plus eight-byte frame spill slots.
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
  Sparse entries ->
    L.foldlStrict
      (\state (v, x) -> let next = step state v x in seq next next)
      initial
      (IM.toList entries)
  Indexed low high get ->
    let loop v state =
          if v >= high
            then state
            else case get (v - low) of
              Nothing -> loop (v + 1) state
              Just x -> let next = step state v x in seq next (loop (v + 1) next)
     in loop low initial

-- (homes, spillSlots, calleeSavedGPMask, calleeSavedFPMask)
data Allocation = Allocation !(Registers Home) !Int !Int !Int

-- The first mask lives for the whole frame (callee saves, or one
-- transient call). Normal calls reuse the space immediately above it.
-- Store masks in machine call order, independent of final block layout.
data FPSaves = FPSaves !Int !Int !(IntMap [Int])

emptyFP :: FPSaves
emptyFP = FPSaves 0 0 IM.empty

callBase :: FPSaves -> Int
callBase (FPSaves off saved _) = off + 8 * popCountInt saved

callMasks :: FPSaves -> Int -> [Int]
callMasks (FPSaves _ _ sites) label = IM.findWithDefault [] label sites

fpLimit :: FPSaves -> Int
fpLimit fp@(FPSaves _ _ sites) =
  let peak n (_, masks) = L.foldlStrict (\m mask -> L.max m (popCountInt mask)) n masks
   in callBase fp + 8 * L.foldlStrict peak 0 (IM.toList sites)

fpMask :: Registers Home -> Int -> IntSet -> Int
fpMask homes pres live =
  let add mask v = case lookupReg v homes of
        Just (FP r) -> orInt mask (bit r)
        _ -> mask
   in without (L.foldlStrict add 0 (IS.toList live)) pres

-- Preserve full CFG liveness for GC, deferred calls and GP allocation.
-- Project out only FP values that never cross a hot site.
fpCrossings :: Ordered -> IntSet -> IntSet
fpCrossings (Ordered _ _ entries) across =
  let collect acc (Entry v (Interval _ _ fp _ _)) =
        if fp && IS.member v across then IS.insert v acc else acc
   in if IS.null across then IS.empty else L.foldlStrict collect IS.empty entries

hotCrossings :: IntSet -> IntSet -> IntMap [IntSet] -> IntMap [Bool] -> IntSet
hotCrossings across fp sites cold =
  let visit hot (label, lives) =
        let go acc xs flags = case (xs, flags) of
              ([], _) -> acc
              (through : rest, True : more) -> go acc rest more
              (through : rest, False : more) ->
                let next = IS.union through acc
                 in seq next (go next rest more)
              _ -> across
         in go hot lives (IM.findWithDefault [] label cold)
   in L.foldlStrict visit (IS.difference across fp) (IM.toList sites)

-- Omit all-zero blocks. Inside each retained block keep even zero masks
-- to bind the remaining saves to exact Call ordinals.
coldFPMasks :: Int -> Allocation -> IntMap [IntSet] -> IntMap [Int]
coldFPMasks pres (Allocation homes _ _ _) sites =
  let block acc (b, lives) =
        let masks = L.map (fpMask homes pres) lives
         in if L.any (\m -> m /= 0) masks then IM.insert b masks acc else acc
   in L.foldlStrict block IM.empty (IM.toList sites)

-- Closed interval [start, end], floating flag, use count, soft ABI hint mask.
data Interval = Interval !Int !Int !Bool !Int !Int

bit :: Int -> Int
bit i = shiftLInt 1 i

without :: Int -> Int -> Int
without flags removed = andInt flags (xorInt removed (0 - 1))

data Pending = Pending !(IntMap IntSet) [(Int, IntSet)]

stretch :: Int -> IntMap Interval -> Int -> IntMap Interval
stretch pos intervals v =
  case IM.lookup v intervals of
    Nothing -> intervals
    Just (Interval start end fp count prefs) ->
      let next = Interval (L.min start pos) (L.max end pos) fp count prefs
       in seq next (IM.insert v next intervals)

-- Active register entry: (start, end, virtualReg, physicalReg, useCount).
data Active = Active !Int !Int !Int !Int !Int

-- Active entries are ordered by increasing end point. A bank has at most
-- 28 entries and is usually very small.
data Bank = Bank !Int [Active]

expire :: Int -> Bank -> Bank
expire start bank = case bank of
  Bank free [] -> bank
  Bank free (Active _ end _ reg _ : more) ->
    if end < start then expire start (Bank (orInt free (bit reg)) more) else bank

activate :: Active -> [Active] -> [Active]
activate item active = case item of
  Active _ end _ _ _ -> case active of
    [] -> [item]
    current : more -> case current of
      Active _ until _ _ _ -> if end <= until then item : active else current : activate item more

removeActive :: Int -> [Active] -> [Active]
removeActive v active = case active of
  [] -> []
  item : more -> case item of
    Active _ _ owner _ _ -> if owner == v then more else item : removeActive v more

evict :: Int -> Active -> Active -> Active
evict allowed current item = case current of
  Active _ end _ _ count -> case item of
    Active _ until _ reg uses ->
      if andInt allowed (bit reg) /= 0 && (uses < count || (uses == count && until > end))
        then item
        else current

-- Unified 8-byte spill-slot pool shared across GP and FP.
-- NoSpills allocates zero heap objects for the >90% spill-free functions.
-- Spills count activeByEnd freeBySlot:
--   count:       monotonic high-water slot count (total frame spill slots)
--   activeByEnd: endPos -> [slot] currently live through endPos
--   freeBySlot:  slot   -> lastEndPos of the most recent owner of `slot`
data Spills
  = NoSpills
  | Spills !Int !(IntMap [Int]) !(IntMap Int)

spillCount :: Spills -> Int
spillCount spills = case spills of
  NoSpills -> 0
  Spills count _ _ -> count

releaseSlots :: Int -> IntMap Int -> [Int] -> IntMap Int
releaseSlots endPos free slots =
  L.foldlStrict
    (\acc slot -> let next = seq endPos (IM.insert slot endPos acc) in seq next next)
    free
    slots

-- Move every active spill group with minEnd < scanStart into freeBySlot.
-- Uses lookupMin first so non-expiring checks perform zero tree allocation.
expireSpills :: Int -> IntMap [Int] -> IntMap Int -> (IntMap [Int], IntMap Int)
expireSpills scanStart active free =
  seq
    active
    ( seq
        free
        ( case IM.lookupMin active of
            Nothing -> (active, free)
            Just (minEnd, _) ->
              if minEnd >= scanStart
                then (active, free)
                else case IM.minViewWithKey active of
                  Nothing -> (active, free)
                  Just ((endPos, released), active1) ->
                    let free1 = releaseSlots endPos free released
                     in seq active1 (seq free1 (expireSpills scanStart active1 free1))
        )
    )

-- Find the lowest-numbered free slot whose lastEnd < targetStart using
-- IntMap.nextEntry's explicit trie-spine stack (strictly O(1) native C stack).
findEligibleSlot :: Int -> IntMap Int -> Maybe (Int, IntMap Int)
findEligibleSlot targetStart free@(IntMap tree) =
  let walk pending = case IM.nextEntry pending of
        IM.EndEntries -> Nothing
        IM.NextEntry slot lastEnd rest ->
          if lastEnd < targetStart
            then
              let free1 = IM.delete slot free
               in seq free1 (Just (slot, free1))
            else walk rest
   in walk [tree]

recordActiveSpill :: Int -> Int -> IntMap [Int] -> IntMap [Int]
recordActiveSpill targetEnd slot active =
  let prev = IM.findWithDefault [] targetEnd active
      next = seq slot (slot : prev)
   in seq prev (seq next (IM.insert targetEnd next active))

-- Acquire the lowest-numbered legal spill slot for [targetStart, targetEnd]
-- at current scan cursor `scanStart` (where targetStart <= scanStart).
acquireSpill :: Int -> Int -> Int -> Spills -> (Int, Spills)
acquireSpill scanStart targetStart targetEnd spills = case spills of
  NoSpills ->
    let active1 = IM.singleton targetEnd [0]
        spills1 = seq active1 (Spills 1 active1 IM.empty)
     in seq spills1 (0, spills1)
  Spills count active0 free0 ->
    case expireSpills scanStart active0 free0 of
      (active1, free1) ->
        let picked =
              if targetStart >= scanStart
                then case IM.minViewWithKey free1 of
                  Nothing -> Nothing
                  Just ((slot, _), restFree) -> Just (slot, restFree)
                else case IM.lookupMin free1 of
                  Nothing -> Nothing
                  Just (_, firstEnd) ->
                    if firstEnd < targetStart
                      then case IM.minViewWithKey free1 of
                        Nothing -> Nothing
                        Just ((slot, _), restFree) -> Just (slot, restFree)
                      else findEligibleSlot targetStart free1
         in case picked of
              Just (slot, free2) ->
                let active2 = recordActiveSpill targetEnd slot active1
                    spills2 = seq active2 (seq free2 (Spills count active2 free2))
                 in seq spills2 (slot, spills2)
              Nothing ->
                let slot = count
                    count1 = count + 1
                    active2 = recordActiveSpill targetEnd slot active1
                    spills2 = seq count1 (seq active2 (seq free1 (Spills count1 active2 free1)))
                 in seq spills2 (slot, spills2)

data Entry = Entry !Int !Interval

data Assignment = Assignment [(Int, Home)] !Spills !Int !Int !Bank !Bank

-- Monomorphic linear-scan assignment step shared across Arm64 and X86_64.
-- Prefers volatile registers in each bank before callee-saved registers when available.
assignInterval :: Int -> Int -> Int -> Assignment -> Entry -> Assignment
assignInterval presGP presFP allowed (Assignment homes spills savedGP savedFP gp fp) pair = case pair of
  Entry v (Interval start end floatingPoint count hints) ->
    let pres = if floatingPoint then presFP else presGP
        saved = if floatingPoint then savedFP else savedGP
        bank = expire start (if floatingPoint then fp else gp)
        update allocated sp mask next =
          if floatingPoint then Assignment allocated sp savedGP mask gp next else Assignment allocated sp mask savedFP next fp
        place allocated sp free active r =
          let home = if floatingPoint then FP r else GP r
              isSaved = andInt (bit r) pres /= 0
              mask = if isSaved then orInt saved (bit r) else saved
              next = Bank (without free (bit r)) (activate (Active start end v r count) active)
           in update ((v, home) : allocated) sp mask next
     in case bank of
          Bank free active ->
            let available = andInt allowed free
                volatileAvail = without available pres
                pool = if volatileAvail /= 0 then volatileAvail else available
                preferred = andInt pool hints
             in if available /= 0
                  then place homes spills free active (countTrailingZerosInt (if preferred == 0 then pool else preferred))
                  else case L.foldlStrict (evict allowed) (Active start end v 0 count) active of
                    Active targetStart targetEnd target reg _ ->
                      case acquireSpill start targetStart targetEnd spills of
                        (slot, spills1) ->
                          let home = Spill slot
                              allocated = seq home ((target, home) : homes)
                           in if target == v
                                then update allocated spills1 saved bank
                                else place allocated spills1 free (removeActive target active) reg

-- Two-tier ABI hint + dynamic copy/2-address peer allocation shared across
-- Arm64 and X86_64:
--   hints bits 0..15  : primary ABI hints (entry params, call results, DivRem/ShiftVar)
--   hints bits 16..31 : secondary ABI hints (call/tail args, return values)
--   copyHint          : dynamic bitmask of already-assigned copy/2-addr peer registers
-- Prefers volatile matches in `pool` first; when no volatile hint hits and a
-- copy peer sits in an already-saved free callee-saved register, reuses it
-- at zero extra prologue/epilogue cost (and leaves `saved == 0` scans unchanged).
assignIntervalHinted :: Int -> Int -> Int -> Int -> Assignment -> Entry -> Assignment
assignIntervalHinted presGP presFP allowed copyHint (Assignment homes spills savedGP savedFP gp fp) pair = case pair of
  Entry v (Interval start end floatingPoint count hints) ->
    let pres = if floatingPoint then presFP else presGP
        saved = if floatingPoint then savedFP else savedGP
        bank = expire start (if floatingPoint then fp else gp)
        update allocated sp mask next =
          if floatingPoint then Assignment allocated sp savedGP mask gp next else Assignment allocated sp mask savedFP next fp
        place allocated sp free active r =
          let home = if floatingPoint then FP r else GP r
              isSaved = andInt (bit r) pres /= 0
              mask = if isSaved then orInt saved (bit r) else saved
              next = Bank (without free (bit r)) (activate (Active start end v r count) active)
           in update ((v, home) : allocated) sp mask next
     in case bank of
          Bank free active ->
            let available = andInt allowed free
                volatileAvail = without available pres
                pool = if volatileAvail /= 0 then volatileAvail else available
                primary = andInt pool (andInt hints 65535)
                secondary = andInt pool (unsignedShiftRInt hints 16)
                copy = andInt pool copyHint
                both = andInt copy secondary
                savedCopy =
                  if saved /= 0
                    then andInt (andInt available saved) copyHint
                    else 0
                chosen =
                  if primary /= 0
                    then primary
                    else
                      if both /= 0
                        then both
                        else
                          if copy /= 0
                            then copy
                            else
                              if secondary /= 0
                                then secondary
                                else if savedCopy /= 0 then savedCopy else pool
             in if available /= 0
                  then place homes spills free active (countTrailingZerosInt chosen)
                  else case L.foldlStrict (evict allowed) (Active start end v 0 count) active of
                    Active targetStart targetEnd target reg _ ->
                      case acquireSpill start targetStart targetEnd spills of
                        (slot, spills1) ->
                          let home = Spill slot
                              allocated = seq home ((target, home) : homes)
                           in if target == v
                                then update allocated spills1 saved bank
                                else place allocated spills1 free (removeActive target active) reg

byStart :: IntMap [Entry] -> Int -> Interval -> IntMap [Entry]
byStart groups v interval = case interval of
  Interval start _ _ _ _ ->
    let entry = Entry v interval
        prev = IM.findWithDefault [] start groups
        next = entry : prev
     in seq entry (seq prev (seq next (IM.insert start next groups)))

-- Assignment, any deferred-frame retry, and the independent audit all
-- use the same ordered intervals. They keep separate physical state.
data Ordered = Ordered !Int !Int [Entry]

orderIntervalsFrom :: Registers Interval -> Ordered
orderIntervalsFrom intervals =
  let groups = foldRegs byStart IM.empty intervals
      rev =
        L.foldlStrict
          (\acc (_, entries) -> L.foldlStrict (\xs x -> let next = x : xs in seq next next) acc entries)
          []
          (IM.toList groups)
   in Ordered 0 0 (L.reverse rev)

-- Apply changes in assignment order, including later evictions.
saveHomes :: forall s. STArray s (Maybe Home) -> Int -> [(Int, Home)] -> ST s ()
saveHomes cells low changes = case changes of
  [] -> stReturn ()
  (v, h) : more -> seq h (stBind (writeSTArray cells (v - low) (Just h)) (\_ -> saveHomes cells low more))

-- Static Maybe Home CAFs for GP 0..31 and FP 0..31: zero allocation on lookup.
justGP0 :: Maybe Home
justGP0 = Just (GP 0)

justGP1 :: Maybe Home
justGP1 = Just (GP 1)

justGP2 :: Maybe Home
justGP2 = Just (GP 2)

justGP3 :: Maybe Home
justGP3 = Just (GP 3)

justGP4 :: Maybe Home
justGP4 = Just (GP 4)

justGP5 :: Maybe Home
justGP5 = Just (GP 5)

justGP6 :: Maybe Home
justGP6 = Just (GP 6)

justGP7 :: Maybe Home
justGP7 = Just (GP 7)

justGP8 :: Maybe Home
justGP8 = Just (GP 8)

justGP9 :: Maybe Home
justGP9 = Just (GP 9)

justGP10 :: Maybe Home
justGP10 = Just (GP 10)

justGP11 :: Maybe Home
justGP11 = Just (GP 11)

justGP12 :: Maybe Home
justGP12 = Just (GP 12)

justGP13 :: Maybe Home
justGP13 = Just (GP 13)

justGP14 :: Maybe Home
justGP14 = Just (GP 14)

justGP15 :: Maybe Home
justGP15 = Just (GP 15)

justGP16 :: Maybe Home
justGP16 = Just (GP 16)

justGP17 :: Maybe Home
justGP17 = Just (GP 17)

justGP18 :: Maybe Home
justGP18 = Just (GP 18)

justGP19 :: Maybe Home
justGP19 = Just (GP 19)

justGP20 :: Maybe Home
justGP20 = Just (GP 20)

justGP21 :: Maybe Home
justGP21 = Just (GP 21)

justGP22 :: Maybe Home
justGP22 = Just (GP 22)

justGP23 :: Maybe Home
justGP23 = Just (GP 23)

justGP24 :: Maybe Home
justGP24 = Just (GP 24)

justGP25 :: Maybe Home
justGP25 = Just (GP 25)

justGP26 :: Maybe Home
justGP26 = Just (GP 26)

justGP27 :: Maybe Home
justGP27 = Just (GP 27)

justGP28 :: Maybe Home
justGP28 = Just (GP 28)

justGP29 :: Maybe Home
justGP29 = Just (GP 29)

justGP30 :: Maybe Home
justGP30 = Just (GP 30)

justGP31 :: Maybe Home
justGP31 = Just (GP 31)

justFP0 :: Maybe Home
justFP0 = Just (FP 0)

justFP1 :: Maybe Home
justFP1 = Just (FP 1)

justFP2 :: Maybe Home
justFP2 = Just (FP 2)

justFP3 :: Maybe Home
justFP3 = Just (FP 3)

justFP4 :: Maybe Home
justFP4 = Just (FP 4)

justFP5 :: Maybe Home
justFP5 = Just (FP 5)

justFP6 :: Maybe Home
justFP6 = Just (FP 6)

justFP7 :: Maybe Home
justFP7 = Just (FP 7)

justFP8 :: Maybe Home
justFP8 = Just (FP 8)

justFP9 :: Maybe Home
justFP9 = Just (FP 9)

justFP10 :: Maybe Home
justFP10 = Just (FP 10)

justFP11 :: Maybe Home
justFP11 = Just (FP 11)

justFP12 :: Maybe Home
justFP12 = Just (FP 12)

justFP13 :: Maybe Home
justFP13 = Just (FP 13)

justFP14 :: Maybe Home
justFP14 = Just (FP 14)

justFP15 :: Maybe Home
justFP15 = Just (FP 15)

justFP16 :: Maybe Home
justFP16 = Just (FP 16)

justFP17 :: Maybe Home
justFP17 = Just (FP 17)

justFP18 :: Maybe Home
justFP18 = Just (FP 18)

justFP19 :: Maybe Home
justFP19 = Just (FP 19)

justFP20 :: Maybe Home
justFP20 = Just (FP 20)

justFP21 :: Maybe Home
justFP21 = Just (FP 21)

justFP22 :: Maybe Home
justFP22 = Just (FP 22)

justFP23 :: Maybe Home
justFP23 = Just (FP 23)

justFP24 :: Maybe Home
justFP24 = Just (FP 24)

justFP25 :: Maybe Home
justFP25 = Just (FP 25)

justFP26 :: Maybe Home
justFP26 = Just (FP 26)

justFP27 :: Maybe Home
justFP27 = Just (FP 27)

justFP28 :: Maybe Home
justFP28 = Just (FP 28)

justFP29 :: Maybe Home
justFP29 = Just (FP 29)

justFP30 :: Maybe Home
justFP30 = Just (FP 30)

justFP31 :: Maybe Home
justFP31 = Just (FP 31)

decodeHomeCode :: Int -> Maybe Home
decodeHomeCode code =
  if code == 0
    then Nothing
    else
      if code <= 32
        then case code - 1 of
          0 -> justGP0
          1 -> justGP1
          2 -> justGP2
          3 -> justGP3
          4 -> justGP4
          5 -> justGP5
          6 -> justGP6
          7 -> justGP7
          8 -> justGP8
          9 -> justGP9
          10 -> justGP10
          11 -> justGP11
          12 -> justGP12
          13 -> justGP13
          14 -> justGP14
          15 -> justGP15
          16 -> justGP16
          17 -> justGP17
          18 -> justGP18
          19 -> justGP19
          20 -> justGP20
          21 -> justGP21
          22 -> justGP22
          23 -> justGP23
          24 -> justGP24
          25 -> justGP25
          26 -> justGP26
          27 -> justGP27
          28 -> justGP28
          29 -> justGP29
          30 -> justGP30
          31 -> justGP31
          r -> Just (GP r)
        else
          if code <= 64
            then case code - 33 of
              0 -> justFP0
              1 -> justFP1
              2 -> justFP2
              3 -> justFP3
              4 -> justFP4
              5 -> justFP5
              6 -> justFP6
              7 -> justFP7
              8 -> justFP8
              9 -> justFP9
              10 -> justFP10
              11 -> justFP11
              12 -> justFP12
              13 -> justFP13
              14 -> justFP14
              15 -> justFP15
              16 -> justFP16
              17 -> justFP17
              18 -> justFP18
              19 -> justFP19
              20 -> justFP20
              21 -> justFP21
              22 -> justFP22
              23 -> justFP23
              24 -> justFP24
              25 -> justFP25
              26 -> justFP26
              27 -> justFP27
              28 -> justFP28
              29 -> justFP29
              30 -> justFP30
              31 -> justFP31
              r -> Just (FP r)
            else Just (Spill (code - 65))

encodeHomeCode :: Home -> Int
encodeHomeCode h = case h of
  GP r -> 1 + r
  FP r -> 33 + r
  Spill s -> 65 + s

saveHomeCodes :: forall s. STArray s Int -> Int -> [(Int, Home)] -> ST s ()
saveHomeCodes cells low changes = case changes of
  [] -> stReturn ()
  (v, h) : more ->
    let code = encodeHomeCode h
     in seq code (stBind (writeSTArray cells (v - low) code) (\_ -> saveHomeCodes cells low more))

homeTable :: Int -> Int -> [(Int, Home)] -> Registers Home
homeTable low high changes =
  let forward = L.reverse changes
   in if low == high
        then Sparse (IM.fromList forward)
        else
          runST
            ( stBind
                (newSTArray (high - low) 0)
                ( \cells ->
                    stBind
                      (saveHomeCodes cells low forward)
                      ( \_ ->
                          stBind (freezeSTArray cells) (\getCode -> stReturn (Indexed low high (\k -> decodeHomeCode (getCode k))))
                      )
                )
            )

addPredEdge :: Int -> IntMap [Int] -> Int -> IntMap [Int]
addPredEdge label m target =
  let prev = IM.findWithDefault [] target m
      next = label : prev
   in seq prev (seq next (IM.insert target next m))

mergeSuccsLive :: IntMap IntSet -> IntSet -> [Int] -> Maybe IntSet
mergeSuccsLive known acc succs =
  seq
    acc
    ( case succs of
        [] -> Just acc
        s : more -> case IM.lookup s known of
          Nothing -> Nothing
          Just live ->
            let next = if IS.null acc then live else IS.union acc live
             in seq next (mergeSuccsLive known next more)
    )

-- Dense fast-path liveness and interval-ordering primitives shared across
-- Arm64.AllocDense and X86_64.AllocDense.
-- Packed into STArray s Int (2 slots per register id) so touchTable and extend
-- allocate zero Interval heap boxes and skip mlf.wb.slot write barriers:
--   slot = 2 * (v - low)
--   cells[slot]     = 0 (unused) OR start[0..29] | (end+1)[30..59] | isFP[60]
--   cells[slot + 1] = hints[0..31] | count[32..61]
-- Both words remain strictly non-negative on 63-bit MLF tagged Int and 64-bit GHC Int.
data Table s = Table !Int !Int (STArray s Int)

packWord0 :: Int -> Int -> Bool -> Int
packWord0 start end isFP =
  orInt
    start
    (orInt (shiftLInt (end + 1) 30) (if isFP then shiftLInt 1 60 else 0))

packWord1 :: Int -> Int -> Int
packWord1 count hints = orInt hints (shiftLInt count 32)

unpackInterval :: Int -> Int -> Interval
unpackInterval word0 word1 =
  let start = andInt word0 1073741823
      end = andInt (unsignedShiftRInt word0 30) 1073741823 - 1
      isFP = andInt (unsignedShiftRInt word0 60) 1 /= 0
      hints = andInt word1 4294967295
      count = unsignedShiftRInt word1 32
   in Interval start end isFP count hints

data Event = Event !Int !Int [Int]

-- Functions with at most 62 consecutive register ids keep every live set in
-- a single tagged Int until the graph or entry check. Bit 61 is the highest
-- bit available in a nonnegative tagged Int.
data Live = Small !Int | Wide !IntSet

emptyLive :: Int -> Int -> Live
emptyLive low high = if high - low <= 62 then Small 0 else Wide IS.empty

members :: Int -> Live -> IntSet
members low set = case set of
  Wide x -> x
  Small x ->
    let add mask acc =
          if mask == 0
            then acc
            else
              let v = low + countTrailingZerosInt mask
                  next = IS.insert v acc
               in seq next (add (andInt mask (mask - 1)) next)
     in add x IS.empty

merge :: Int -> Live -> Live -> Live
merge low x y = case (x, y) of
  (Small a, Small b) -> Small (orInt a b)
  _ ->
    let u = IS.union (members low x) (members low y)
     in seq u (Wide u)

insertLive :: Int -> Int -> Live -> Live
insertLive low v set = case set of
  Small n -> Small (orInt n (bit (v - low)))
  Wide s ->
    let next = IS.insert v s
     in seq next (Wide next)

deleteLive :: Int -> Int -> Live -> Live
deleteLive low v set = case set of
  Small n -> Small (without n (bit (v - low)))
  Wide s ->
    let next = IS.delete v s
     in seq next (Wide next)

touchTable :: forall s. Table s -> Int -> Int -> Int -> Int -> Bool -> ST s Bool
touchTable (Table low high cells) pos use preferred v isFP =
  if v < low || v >= high || use < 0 || use > 1073741823
    then stReturn False
    else
      let slot = shiftLInt (v - low) 1
       in stBind
            (readSTArray cells slot)
            ( \word0 ->
                if word0 == 0
                  then
                    let w0 = packWord0 pos pos isFP
                     in seq
                          w0
                          ( stBind
                              (writeSTArray cells slot w0)
                              ( \_ ->
                                  if use == 0 && preferred == 0
                                    then stReturn True
                                    else
                                      let w1 = packWord1 use preferred
                                       in seq w1 (stBind (writeSTArray cells (slot + 1) w1) (\_ -> stReturn True))
                              )
                          )
                  else
                    let oldFP = andInt (unsignedShiftRInt word0 60) 1 /= 0
                     in if oldFP /= isFP
                          then stReturn False
                          else
                            let cleared = andInt word0 (xorInt 1073741823 (0 - 1))
                                w0 = orInt cleared pos
                             in seq
                                  w0
                                  ( stBind
                                      (writeSTArray cells slot w0)
                                      ( \_ ->
                                          if use == 0 && preferred == 0
                                            then stReturn True
                                            else
                                              stBind
                                                (readSTArray cells (slot + 1))
                                                ( \word1 ->
                                                    let count = unsignedShiftRInt word1 32
                                                        add = L.min use (1073741823 - count)
                                                        nextW1 = orInt (word1 + shiftLInt add 32) preferred
                                                     in seq nextW1 (stBind (writeSTArray cells (slot + 1) nextW1) (\_ -> stReturn True))
                                                )
                                      )
                                  )
            )

addEvent :: Int -> Int -> [Event] -> [Event]
addEvent pos reg events = case events of
  [] -> [Event pos reg []]
  Event start r rs : more ->
    if start == pos then Event start reg (r : rs) : more else Event pos reg [] : events

-- Collect same-start entries into an IntMap keyed by virtual register id
-- (O(log n <= 64) trie depth, no non-tail sortBy/splitAt) and fold strictly
-- so final order after L.reverse stays descending by id.
groupDense :: forall s. Table s -> Int -> [Int] -> IntMap Entry -> ST s (IntMap Entry)
groupDense table@(Table low _ cells) pos regs acc =
  seq
    acc
    ( case regs of
        [] -> stReturn acc
        v : more ->
          let slot = shiftLInt (v - low) 1
           in stBind
                (readSTArray cells slot)
                ( \word0 ->
                    if word0 /= 0 && pos == andInt word0 1073741823
                      then
                        stBind
                          (readSTArray cells (slot + 1))
                          ( \word1 ->
                              let interval = unpackInterval word0 word1
                                  item = seq interval (Entry v interval)
                                  next = seq item (IM.insert v item acc)
                               in groupDense table pos more next
                          )
                      else groupDense table pos more acc
                )
    )

collectDense :: forall s. Table s -> [Entry] -> [Event] -> ST s (Registers Interval, Ordered)
collectDense table@(Table low high cells) groups events =
  seq
    groups
    ( case events of
        [] ->
          stBind
            (freezeSTArray cells)
            ( \read ->
                let get k =
                      let slot = shiftLInt k 1
                          word0 = read slot
                       in if word0 == 0 then Nothing else Just (unpackInterval word0 (read (slot + 1)))
                 in stReturn (Indexed low high get, Ordered low high (L.reverse groups))
            )
        Event pos v [] : more ->
          let slot = shiftLInt (v - low) 1
           in stBind
                (readSTArray cells slot)
                ( \word0 ->
                    if word0 /= 0 && andInt word0 1073741823 == pos
                      then
                        stBind
                          (readSTArray cells (slot + 1))
                          ( \word1 ->
                              let interval = unpackInterval word0 word1
                                  next = seq interval (Entry v interval : groups)
                               in seq next (collectDense table next more)
                          )
                      else collectDense table groups more
                )
        Event pos r rs : more ->
          stBind
            (groupDense table pos (r : rs) IM.empty)
            ( \byId ->
                let desc = IM.foldl (\acc item -> let next = item : acc in seq next next) [] byId
                    next = L.foldlStrict (\acc item -> item : acc) groups desc
                 in seq next (collectDense table next more)
            )
    )

outgoing :: Int -> IntMap Live -> Live -> [Int] -> Maybe Live
outgoing low known acc succs =
  seq
    acc
    ( case succs of
        [] -> Just acc
        n : more -> case IM.lookup n known of
          Nothing -> Nothing
          Just live ->
            let next = merge low acc live
             in seq next (outgoing low known next more)
    )

data Backedge = Backedge !Int !Int !Int

extend :: forall s. Table s -> Int -> [Int] -> ST s ()
extend table@(Table low _ cells) pos ids = case ids of
  [] -> stReturn ()
  v : more ->
    let slot = shiftLInt (v - low) 1
     in stBind
          (readSTArray cells slot)
          ( \word0 ->
              let end = andInt (unsignedShiftRInt word0 30) 1073741823 - 1
               in if word0 == 0 || end >= pos
                    then extend table pos more
                    else
                      let cleared = andInt word0 (xorInt (shiftLInt 1073741823 30) (0 - 1))
                          w0 = orInt cleared (shiftLInt (pos + 1) 30)
                       in seq w0 (stBind (writeSTArray cells slot w0) (\_ -> extend table pos more))
          )

stretchEdges :: forall s. Table s -> IntMap IntSet -> [(Int, Int)] -> ST s ()
stretchEdges table known edges = case edges of
  [] -> stReturn ()
  (label, pos) : more ->
    let live = IM.findWithDefault IS.empty label known
     in stBind (extend table pos (IS.toList live)) (\_ -> stretchEdges table known more)
