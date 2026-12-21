-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Arm64.AllocDense where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.NCG.Arm64.Alloc
import Bootstrap.NCG.Arm64.Physical
import Bootstrap.NCG.Machine
import qualified Bootstrap.NCG.MachineVerify as V
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Scan blocks in reverse order. Forward edges consume the live-ins
-- of already visited successors. Resolve omitted backedges separately.
-- Definition events give interval order without a sort. An unsupported
-- control flow, sparse id or failed check selects the general verifier
-- and graph analysis instead.
data Dense = Dense Ranges Ordered (IntMap [Int])

-- Check the control flow while reversing the block stream. Measure
-- actual definition ids, rather than reserving maximum-sized tables
-- for every possible frontend or scratch register.
-- Timeline in reverse execution order. Results are killed before
-- taking the live-through snapshot, then all call inputs are read.
data Ops = Done | Read !Int !Int A64Reg !Ops | Write !Int !Int A64Reg !Ops | Crossing !Ops

-- The saved position precedes the label and equals the previous
-- block's end. Operand positions include the label and two instants
-- per instruction even for instructions with no register operands.
data Block = Block !Int !Int Ops [Int]

data Bounds = Bounds !Int !Int !Int

data Outline = Outline !Bounds [Block]

enlarge :: Bounds -> A64Reg -> Bounds
enlarge state@(Bounds pos low high) reg = case virtualId reg of
  Nothing -> state
  Just v -> Bounds pos (L.min low v) (L.max high v)

preferMask :: Int -> Int
preferMask n = if n < 8 then bit n else 0

readsAt :: Int -> Int -> Int -> Ops -> [(LowType, Operand)] -> Ops
readsAt pos g f acc args = case args of
  [] -> acc
  (t, arg) : more ->
    let fp = isDouble t
        next = case arg of
          Reg r -> Read pos (preferMask (if fp then f else g)) r acc
          _ -> acc
     in if fp then readsAt pos g (f + 1) next more else readsAt pos (g + 1) f next more

-- Constants occupy an ABI position but need no register event.
-- An indirect target is a read with no ABI preference.
invokeAt :: Int -> Operand -> [(LowType, Operand)] -> Ops -> Ops
invokeAt pos fn args acc = case fn of
  Reg r -> readsAt pos 0 0 (Read pos 0 r acc) args
  _ -> readsAt pos 0 0 acc args

inspect :: V.ReturnPolicy -> [LowType] -> Bounds -> V.State -> Ops -> [MachineInst] -> Maybe (Bounds, Ops)
inspect policy returns bounds state rev code = case code of
  [] -> case state of
    V.State _ True [] -> Just (bounds, rev)
    _ -> Nothing
  i : more -> case bounds of
    Bounds pos low high ->
      let point = Bounds (pos + 2) low high
          form = case i of
            Native n -> shape n
            _ -> PhysicalOnly
       in case V.checkShapeWith policy returns state i form of
            V.Invalid _ -> Nothing
            next ->
              let go updated ops = seq updated (seq ops (inspect policy returns updated next ops more))
                  consume d before = go (enlarge point d) (Write (pos + 1) 0 d before)
                  read a earlier = Read pos 0 a earlier
               in case form of
                    Fixed _ -> go point rev
                    Define d _ -> consume d rev
                    Use a _ -> go point (read a rev)
                    UseTwo a b _ -> go point (read b (read a rev))
                    Unary d a _ -> consume d (read a rev)
                    Binary d a b _ -> consume d (read b (read a rev))
                    Ternary d a b c _ -> consume d (read c (read b (read a rev)))
                    PhysicalOnly -> case i of
                      Native _ -> Nothing
                      Bump d _ _ _ _ -> consume d rev
                      Constant d _ -> consume d rev
                      FrameIndex d _ _ -> consume d rev
                      Return args -> go point (readsAt pos 0 0 rev args)
                      Tail fn args -> go point (invokeAt pos fn args rev)
                      Call result fn args ->
                        let inputs = Crossing (invokeAt pos fn args rev)
                            out r hint more = Write (pos + 1) hint r more
                         in case result of
                              [] -> go point inputs
                              [a] -> let d = binding a in go (enlarge point d) (out d 1 inputs)
                              [a, b] ->
                                let d = binding a
                                    e = binding b
                                    hint = if floating d == floating e then 2 else 1
                                 in go (enlarge (enlarge point d) e) (out e hint (out d 1 inputs))
                              _ -> Nothing
                      Parallel pairs ->
                        let takeInput before (_, x) = case x of
                              Reg a -> read a before
                              _ -> before
                            seen = L.foldlStrict takeInput rev pairs
                            putOutput before (d, _) = Write (pos + 1) 0 d before
                         in case pairs of
                              [pair@(d, _)] -> consume d (takeInput rev pair)
                              _ -> go (L.foldlStrict (\b (d, _) -> enlarge b d) point pairs) (L.foldlStrict putOutput seen pairs)

outline :: V.ReturnPolicy -> [LowType] -> Outline -> MachineBlock -> Either String Outline
outline policy returns (Outline (Bounds pos low high) rev) (MachineBlock label code succs) =
  case inspect policy returns (Bounds (pos + 1) low high) (V.State False False succs) Done code of
    Just (bounds, ops) -> Right (Outline bounds (Block label pos ops succs : rev))
    Nothing -> Left "unsupported control flow"

data Table s = Table !Int !Int (STArray s Interval)

data Event = Event !Int !Int [Int]

-- Functions with at most 62 consecutive register ids can keep every
-- live set in a single tagged Int until the graph or entry check.
-- Every shift follows a checked touch using the same table bounds.
-- Bit 61 is the highest bit available in a nonnegative tagged Int.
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
  _ -> Wide (IS.union (members low x) (members low y))

data Walk = Walk !Int !Live !Live [Event]

-- Negative selector temporaries and nonnegative frontend ids have
-- separate regions. Compare against both bounds before adding the bias.
touchReg :: forall s. Table s -> Int -> Int -> Int -> Int -> A64Reg -> ST s Bool
touchReg (Table low high cells) pos use preferred v reg =
  if v < low || v >= high
    then stReturn False
    else
      let index = v - low
          put item = seq item (stBind (writeSTArray cells index item) (\_ -> stReturn True))
       in stBind
            (readSTArray cells index)
            ( \(Interval _ end fp n mask) ->
                if end < 0
                  then put (Interval pos pos (floating reg) use preferred)
                  else
                    if fp /= floating reg
                      then stReturn False
                      else put (Interval pos end fp (n + use) (orInt mask preferred))
            )

touchResults :: forall s. Table s -> Int -> Int -> Int -> [(Int, LowType)] -> ST s Bool
touchResults table pos g f values = case values of
  [] -> stReturn True
  value@(v, t) : more ->
    let fp = isDouble t
     in stBind
          (touchReg table pos 0 (preferMask (if fp then f else g)) v (binding value))
          ( \ok ->
              if L.not ok then stReturn False else if fp then touchResults table pos g (f + 1) more else touchResults table pos (g + 1) f more
          )

addEvent :: Int -> Int -> [Event] -> [Event]
addEvent pos reg events = case events of
  [] -> [Event pos reg []]
  Event start r rs : more ->
    if start == pos then Event start reg (r : rs) : more else Event pos reg [] : events

walk :: forall s. Table s -> Walk -> Ops -> ST s (Maybe Walk)
walk table@(Table low _ _) (Walk start inputs crossed prior) ops =
  let go live across events rev = case rev of
        Done -> stReturn (Just (Walk start live across events))
        Crossing more ->
          let next = merge low across live
           in seq next (go live next events more)
        Read pos hint reg more -> case virtualId reg of
          Nothing -> case reg of
            XZR -> go live across events more
            WZR -> go live across events more
            _ -> stReturn Nothing
          Just v ->
            stBind
              (touchReg table pos 1 hint v reg)
              ( \ok ->
                  if ok
                    then
                      let next = case live of
                            Small n -> Small (orInt n (bit (v - low)))
                            Wide set -> Wide (IS.insert v set)
                       in seq next (go next across events more)
                    else stReturn Nothing
              )
        Write pos hint reg more -> case virtualId reg of
          Nothing -> stReturn Nothing
          Just v ->
            stBind
              (touchReg table pos 0 hint v reg)
              ( \ok ->
                  if ok
                    then
                      let next = case live of
                            Small n -> Small (without n (bit (v - low)))
                            Wide set -> Wide (IS.delete v set)
                          earlier = addEvent pos v events
                       in seq next (seq earlier (go next across earlier more))
                    else stReturn Nothing
              )
   in go inputs crossed prior ops

-- For equal starts choose descending ids, matching the general allocator.
group :: forall s. Table s -> Int -> [Int] -> [Entry] -> ST s [Entry]
group table@(Table low _ cells) pos regs acc = case regs of
  [] -> stReturn acc
  v : more ->
    stBind
      (readSTArray cells (v - low))
      ( \interval@(Interval start _ _ _ _) ->
          group table pos more (if pos == start then Entry v interval : acc else acc)
      )

collect :: forall s. IntMap [Int] -> Table s -> IntSet -> [Entry] -> [Event] -> ST s (Maybe Dense)
collect preds table@(Table low high cells) across groups events = case events of
  [] ->
    stBind
      (freezeSTArray cells)
      ( \read ->
          let get k = case read k of
                item@(Interval _ end _ _ _) -> if end < 0 then Nothing else Just item
           in stReturn (Just (Dense (Ranges (Indexed low high get) across) (Ordered low high (L.reverse groups)) preds))
      )
  Event pos v [] : more ->
    stBind
      (readSTArray cells (v - low))
      ( \interval@(Interval start _ _ _ _) ->
          let next = if start == pos then Entry v interval : groups else groups
           in seq next (collect preds table across next more)
      )
  Event pos r rs : more ->
    stBind
      (group table pos (r : rs) [])
      ( \entries ->
          let sorted = L.sortBy (\(Entry a _) (Entry b _) -> if a > b then 0 - 1 else if a == b then 0 else 1) entries
              next = L.foldlStrict (\acc item -> item : acc) groups sorted
           in collect preds table across next more
      )

outgoing :: Int -> IntMap Live -> Live -> [Int] -> Maybe Live
outgoing low known acc succs = case succs of
  [] -> Just acc
  n : more -> case IM.lookup n known of
    Nothing -> Nothing
    Just live -> outgoing low known (merge low acc live) more

-- A backedge can make a value used earlier in the text live through
-- the end of its source block. The forward-only graph must still reach
-- each header, so every live-in has an earlier definition. Only its
-- end needs stretching, through the latest jump back to the header.
data Backedge = Backedge !Int !Int !Int

data Traversal = Traversal MachineFunction !Int [Block]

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

-- The first sweep already accounts for all local uses. Propagate only
-- the extra demand on the omitted edges. A parallel copy on a self
-- tail edge often kills every incoming value in one step. Bound total
-- revisits and use the full graph algorithm for harder cases.
data Delta = Delta !Int !IntSet !IntSet

pass :: Int -> IntSet -> IntSet -> Ops -> Delta
pass left live crossed ops =
  if left <= 0 || IS.null live
    then Delta left live crossed
    else case ops of
      Done -> Delta left live crossed
      Read _ _ _ more -> pass (left - 1) live crossed more
      Write _ _ reg more -> pass (left - 1) (kill live reg) crossed more
      Crossing more -> pass (left - 1) live (IS.union crossed live) more

resolve :: IntMap Ops -> IntMap [Int] -> Int -> IntMap IntSet -> IntSet -> [(Int, IntSet)] -> Maybe (IntMap IntSet, IntSet)
resolve code preds budget known across work = case work of
  [] -> Just (known, across)
  (label, delta) : more ->
    case pass (budget - 1) delta across (IM.findWithDefault Done label code) of
      Delta left live crossed ->
        let previous = IM.findWithDefault IS.empty label known
            fresh = IS.difference live previous
            push todo n = (n, fresh) : todo
            pending = L.foldlStrict push more (IM.findWithDefault [] label preds)
            next = IM.insert label (IS.union previous fresh) known
         in if left <= 0
              then Nothing
              else
                if IS.null fresh
                  then resolve code preds left known crossed more
                  else resolve code preds left next crossed pending

-- Cycles still matter to conditional frame placement. Keep the actual
-- predecessor map for those functions. Leave dynamic frame indices to
-- the graph verifier, which checks their blocks for re-entry.
cyclicPreds :: [MachineBlock] -> IntMap [Int]
cyclicPreds body =
  let add preds (MachineBlock label _ targets) =
        L.foldlStrict (\m t -> IM.insertWith L.append t [label] m) preds targets
   in L.foldlStrict add IM.empty body

frameIndex :: MachineBlock -> Bool
frameIndex (MachineBlock _ code _) =
  L.any
    ( \i -> case i of
        FrameIndex _ _ _ -> True
        _ -> False
    )
    code

finishLoops :: forall s. Table s -> Traversal -> IntMap IntSet -> IntSet -> [Backedge] -> IntSet -> [Event] -> ST s (Maybe Dense)
finishLoops table (Traversal (MachineFunction _ _ _ body) budget rev) known inputs omitted across events = case body of
  [] -> stReturn Nothing
  MachineBlock first _ _ : _ ->
    let preds = cyclicPreds body
        code = IM.fromList (L.map (\(Block label _ ops _) -> (label, ops)) rev)
        work = L.map (\(Backedge source target _) -> (source, IM.findWithDefault IS.empty target known)) omitted
        add m (Backedge _ target pos) = IM.insertWith L.max target pos m
        ends = L.foldlStrict add IM.empty omitted
        missing (Backedge _ target _) = L.not (IM.member target known)
     in if L.any frameIndex body || L.any missing omitted
          then stReturn Nothing
          else case resolve code preds budget known across work of
            Nothing -> stReturn Nothing
            Just (live, crossed) ->
              if L.not (IS.isSubsetOf (IM.findWithDefault IS.empty first live) inputs)
                then stReturn Nothing
                else
                  stBind
                    (stretchEdges table live (IM.toList ends))
                    (\_ -> collect preds table crossed [] events)

blocks :: forall s. Table s -> Traversal -> IntMap Live -> IntSet -> [Backedge] -> Walk -> [Block] -> ST s (Maybe Dense)
blocks table@(Table low high _) fn known reached omitted current pending = case current of
  Walk end entry across events -> case pending of
    [] -> case fn of
      Traversal (MachineFunction _ params _ _) _ _ ->
        let regs = L.map L.fst params
            inputs = IS.fromList regs
            allEvents = case regs of
              [] -> events
              r : more -> Event 0 r more : events
         in if IS.size reached + 1 /= IM.size known || IS.size inputs /= L.length params || L.not (IS.null (IS.difference (members low entry) inputs))
              then stReturn Nothing
              else -- Keep the final ST calls saturated in the continuation.
              -- A lazy action binding here hides the whole collection loop
              -- from the native ST worker pass.

                stBind
                  (touchResults table 0 0 0 params)
                  ( \valid ->
                      if valid
                        then case omitted of
                          [] -> collect IM.empty table (members low across) [] allEvents
                          _ -> finishLoops table fn (IM.map (members low) known) inputs omitted (members low across) allEvents
                        else stReturn Nothing
                  )
    Block label start body successors : more ->
      let scan live labels delayed =
            stBind
              (walk table (Walk start live across events) body)
              ( \result -> case result of
                  Nothing -> stReturn Nothing
                  Just next@(Walk _ before _ _) ->
                    blocks table fn (IM.insert label before known) labels delayed next more
              )
       in if IM.member label known
            then stReturn Nothing
            else case outgoing low known (emptyLive low high) successors of
              Just live -> scan live (L.foldlStrict (\s n -> IS.insert n s) reached successors) omitted
              Nothing -> case successors of
                [target] -> scan (emptyLive low high) reached (Backedge label target end : omitted)
                _ -> stReturn Nothing

-- The bounds are fast-path limits, not limits on valid machine code.
-- Gate both signed extrema separately before subtracting them. A sparse
-- id, even minBound, must never cause a huge allocation or wrap around.
prepareWith :: V.ReturnPolicy -> MachineFunction -> Maybe Dense
prepareWith policy fn@(MachineFunction name params returns body) =
  let start = L.foldlStrict enlarge (Bounds 0 0 (0 - 1)) (L.map binding params)
      empty = Interval 0 (0 - 1) False 0 0
   in if L.length params > 262144 || L.length returns > 2 || L.null body || L.not (V.definitionReturnsOK policy name returns)
        then Nothing
        else case L.foldEither (outline policy returns) (Outline start []) body of
          Left _ -> Nothing
          Right (Outline (Bounds end low high) rev) ->
            if end > 786432 || low < 0 - 2 * end - 8 || high > end + L.length params + 8
              then Nothing
              else
                runST
                  ( stBind
                      (newSTArray (high - low + 1) empty)
                      ( \cells ->
                          blocks (Table low (high + 1) cells) (Traversal fn (4 * end + 16) rev) IM.empty IS.empty [] (Walk end (emptyLive low (high + 1)) (emptyLive low (high + 1)) []) rev
                      )
                  )

prepare :: MachineFunction -> Maybe Dense
prepare = prepareWith V.OptInPublicPair
