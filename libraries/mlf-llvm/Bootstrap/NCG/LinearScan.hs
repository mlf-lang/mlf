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
  ( Home (..),
    Registers (..),
    lookupReg,
    foldRegs,
    Allocation (..),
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
    Entry (..),
    Assignment (..),
    assignInterval,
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
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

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

-- (homes, spillSlots, calleeSavedGPMask)
data Allocation = Allocation !(Registers Home) !Int !Int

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

data Active = Active !Int !Int !Int !Int

-- Active entries are ordered by increasing end point. A bank has at most
-- 24 entries and is usually very small.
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

-- Monomorphic linear-scan assignment step shared across Arm64 and X86_64.
-- Prefers volatile GP registers before callee-saved registers when available.
assignInterval :: Int -> Int -> Assignment -> Entry -> Assignment
assignInterval pres allowed (Assignment homes slots saved gp fp) pair = case pair of
  Entry v (Interval start end floatingPoint count hints) ->
    let bank = expire start (if floatingPoint then fp else gp)
        update allocated n mask next =
          if floatingPoint then Assignment allocated n mask gp next else Assignment allocated n mask next fp
        place allocated n free active r =
          let home = if floatingPoint then FP r else GP r
              isSaved = L.not floatingPoint && andInt (bit r) pres /= 0
              mask = if isSaved then orInt saved (bit r) else saved
              next = Bank (without free (bit r)) (activate (Active end v r count) active)
           in update ((v, home) : allocated) n mask next
     in case bank of
          Bank free active ->
            let available = andInt allowed free
                volatileAvail = without available pres
                pool = if L.not floatingPoint && volatileAvail /= 0 then volatileAvail else available
                preferred = andInt pool hints
             in if available /= 0
                  then place homes slots free active (countTrailingZerosInt (if preferred == 0 then pool else preferred))
                  else case L.foldlStrict (evict allowed) (Active end v 0 count) active of
                    Active _ target reg _ ->
                      let allocated = (target, Spill slots) : homes
                       in if target == v
                            then update allocated (slots + 1) saved bank
                            else place allocated (slots + 1) free (removeActive target active) reg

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
data Table s = Table !Int !Int (STArray s Interval)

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
  if v < low || v >= high
    then stReturn False
    else
      let index = v - low
          put item = seq item (stBind (writeSTArray cells index item) (\_ -> stReturn True))
       in stBind
            (readSTArray cells index)
            ( \(Interval _ end fp n mask) ->
                if end < 0
                  then put (Interval pos pos isFP use preferred)
                  else
                    if fp /= isFP
                      then stReturn False
                      else put (Interval pos end fp (n + use) (orInt mask preferred))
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
          stBind
            (readSTArray cells (v - low))
            ( \interval@(Interval start _ _ _ _) ->
                if pos == start
                  then
                    let item = Entry v interval
                        next = seq item (IM.insert v item acc)
                     in groupDense table pos more next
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
                let get k = case read k of
                      item@(Interval _ end _ _ _) -> if end < 0 then Nothing else Just item
                 in stReturn (Indexed low high get, Ordered low high (L.reverse groups))
            )
        Event pos v [] : more ->
          stBind
            (readSTArray cells (v - low))
            ( \interval@(Interval start _ _ _ _) ->
                let next = if start == pos then Entry v interval : groups else groups
                 in seq next (collectDense table next more)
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
    stBind
      (readSTArray cells (v - low))
      ( \(Interval start end fp count mask) ->
          if end >= pos
            then extend table pos more
            else
              let next = Interval start pos fp count mask
               in seq next (stBind (writeSTArray cells (v - low) next) (\_ -> extend table pos more))
      )

stretchEdges :: forall s. Table s -> IntMap IntSet -> [(Int, Int)] -> ST s ()
stretchEdges table known edges = case edges of
  [] -> stReturn ()
  (label, pos) : more ->
    let live = IM.findWithDefault IS.empty label known
     in stBind (extend table pos (IS.toList live)) (\_ -> stretchEdges table known more)
