-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.AllocDense where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.NCG.X86_64.Alloc
import Bootstrap.NCG.X86_64.Machine
import qualified Bootstrap.NCG.X86_64.MachineVerify as V
import Bootstrap.NCG.X86_64.Physical
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Dense fast-path liveness and interval ordering for functions whose
-- virtual register ids sit in a compact range. Falls back to the general
-- graph verifier/allocator when control flow or id bounds exceed limits.
data Dense = Dense Ranges Ordered (IntMap [Int])

-- Reverse execution timeline within a block.
-- Crossing carries the clobber bitmask (clobberCall | clobberDiv | clobberRcx).
-- MarkRcx forces a register (ShiftVar/Bump destination) out of RCX.
data Ops
  = Done
  | Read !Int !Int X64Reg !Ops
  | Write !Int !Int X64Reg !Ops
  | Crossing !Int !Ops
  | MarkRcx X64Reg !Ops

data Block = Block !Int !Int Ops !IntSet [Int]

data Bounds = Bounds !Int !Int !Int

data Outline = Outline !Bounds [Block]

enlarge :: Bounds -> X64Reg -> Bounds
enlarge state@(Bounds pos low high) reg = case virtualId reg of
  Nothing -> state
  Just v -> Bounds pos (L.min low v) (L.max high v)

preferBit :: Int -> Int
preferBit phys = if phys >= 0 && phys < 16 then bit phys else 0

readsArgsAt :: CallingConv -> Int -> Int -> Int -> Ops -> [(LowType, Operand)] -> Ops
readsArgsAt cc pos g f acc args =
  seq
    g
    ( seq
        f
        ( seq
            acc
            ( case args of
                [] -> acc
                (t, arg) : more ->
                  let fp = isDouble t
                      phys = case cc of
                        ABISysV64 -> if fp then argFPReg cc f else argGPReg cc g
                        ABIWin64 -> if fp then argFPReg cc g else argGPReg cc g
                      next = case arg of
                        Reg r -> Read pos (preferBit phys) r acc
                        _ -> acc
                   in case cc of
                        ABISysV64 ->
                          if fp
                            then readsArgsAt cc pos g (f + 1) next more
                            else readsArgsAt cc pos (g + 1) f next more
                        ABIWin64 -> readsArgsAt cc pos (g + 1) (f + 1) next more
            )
        )
    )

readsReturnsAt :: Int -> Int -> Int -> Ops -> [(LowType, Operand)] -> Ops
readsReturnsAt pos g f acc args =
  seq
    g
    ( seq
        f
        ( seq
            acc
            ( case args of
                [] -> acc
                (t, arg) : more ->
                  let fp = isDouble t
                      phys = if fp then retFPReg f else retGPReg g
                      next = case arg of
                        Reg r -> Read pos (preferBit phys) r acc
                        _ -> acc
                   in if fp
                        then readsReturnsAt pos g (f + 1) next more
                        else readsReturnsAt pos (g + 1) f next more
            )
        )
    )

invokeAt :: CallingConv -> Int -> Operand -> [(LowType, Operand)] -> Ops -> Ops
invokeAt cc pos fn args acc = case fn of
  Reg r -> readsArgsAt cc pos 0 0 (Read pos 0 r acc) args
  _ -> readsArgsAt cc pos 0 0 acc args

inspect :: CallingConv -> V.ReturnPolicy -> [LowType] -> Bounds -> V.State -> Ops -> [MachineInst] -> Maybe (Bounds, Ops, IntSet)
inspect cc policy returns bounds state rev code = case code of
  [] -> case state of
    V.State True _ Nothing switchDefs [] -> Just (bounds, rev, switchDefs)
    _ -> Nothing
  i : more -> case bounds of
    Bounds pos low high ->
      let point = Bounds (pos + 2) low high
       in case V.instruction policy returns state i of
            V.Invalid _ -> Nothing
            next ->
              let go updated ops = seq updated (seq ops (inspect cc policy returns updated next ops more))
                  readR r earlier = Read pos 0 r earlier
                  writeR hint r earlier = Write (pos + 1) hint r earlier
                  consume d before = go (enlarge point d) (writeR 0 d before)
               in case i of
                    Native op -> case op of
                      XMov d a -> consume d (readR a rev)
                      XMovSD d a -> consume d (readR a rev)
                      _ -> go point rev
                    Constant d _ -> consume d rev
                    Address d _ -> consume d rev
                    Alu _ d a b -> consume d (readR b (readR a rev))
                    AluImm _ d a _ -> consume d (readR a rev)
                    ShiftImm _ d a _ -> consume d (readR a rev)
                    ShiftVar _ d a b ->
                      let ops = MarkRcx d (writeR 0 d (Crossing clobberRcx (Read pos (bit 1) b (readR a rev))))
                       in go (enlarge point d) ops
                    DivRem op d a b ->
                      let hint = case op of
                            MDivQuot -> bit 0
                            MDivRem -> bit 2
                          ops = writeR hint d (Crossing clobberDiv (readR b (Read pos (bit 0) a rev)))
                       in go (enlarge point d) ops
                    Overflow _ d f a b ->
                      let ops = writeR 0 f (writeR 0 d (readR b (readR a rev)))
                       in go (enlarge (enlarge point d) f) ops
                    OverflowImm _ d f a _ ->
                      let ops = writeR 0 f (writeR 0 d (readR a rev))
                       in go (enlarge (enlarge point d) f) ops
                    FAlu _ d a b -> consume d (readR b (readR a rev))
                    Unary _ d a -> consume d (readR a rev)
                    ICmp _ d a b -> consume d (readR b (readR a rev))
                    ICmpImm _ d a _ -> consume d (readR a rev)
                    FCmp _ d a b -> consume d (readR b (readR a rev))
                    SelectVal d p a b -> consume d (readR b (readR a (readR p rev)))
                    Load _ d base _ -> consume d (readR base rev)
                    Store _ val base _ -> go point (readR base (readR val rev))
                    StoreImm _ base _ _ -> go point (readR base rev)
                    BranchNZ p _ _ -> go point (readR p rev)
                    BranchOverflow _ d a b _ _ ->
                      let ops = writeR 0 d (readR b (readR a rev))
                       in go (enlarge point d) ops
                    BranchOverflowImm _ d a _ _ _ -> consume d (readR a rev)
                    BranchCmp _ a b _ _ -> go point (readR b (readR a rev))
                    BranchCmpImm _ a _ _ _ -> go point (readR a rev)
                    BranchTestImm _ a _ _ _ -> go point (readR a rev)
                    JumpIfEq a b _ -> go point (readR b (readR a rev))
                    JumpIfEqImm a _ _ -> go point (readR a rev)
                    Bump d _ _ _ _ ->
                      let ops = MarkRcx d (writeR 0 d (Crossing clobberRcx rev))
                       in go (enlarge point d) ops
                    FrameIndex d _ _ -> consume d rev
                    Return args -> go point (readsReturnsAt pos 0 0 rev args)
                    Tail fn args -> go point (invokeAt cc pos fn args rev)
                    Call result fn args ->
                      let inputs = Crossing clobberCall (invokeAt cc pos fn args rev)
                          out r hint ops = Write (pos + 1) hint r ops
                       in case result of
                            [] -> go point inputs
                            [a] ->
                              let d = binding a
                               in go (enlarge point d) (out d (bit 0) inputs)
                            [a, b] ->
                              let d = binding a
                                  e = binding b
                                  h1 = bit 0
                                  h2 =
                                    if floating d == floating e
                                      then if floating e then bit 1 else bit 2
                                      else bit 0
                               in go (enlarge (enlarge point d) e) (out e h2 (out d h1 inputs))
                            _ -> Nothing
                    Parallel pairs ->
                      let takeInput before (_, x) = case x of
                            Reg a -> readR a before
                            _ -> before
                          seen = L.foldlStrict takeInput rev pairs
                          putOutput before (d, _) = Write (pos + 1) 0 d before
                       in case pairs of
                            [pair@(d, _)] -> consume d (takeInput rev pair)
                            _ ->
                              go
                                (L.foldlStrict (\b (d, _) -> enlarge b d) point pairs)
                                (L.foldlStrict putOutput seen pairs)

outline :: CallingConv -> V.ReturnPolicy -> [LowType] -> Outline -> MachineBlock -> Either String Outline
outline cc policy returns (Outline (Bounds pos low high) rev) (MachineBlock label code succs) =
  case inspect cc policy returns (Bounds (pos + 1) low high) (V.State False False Nothing IS.empty succs) Done code of
    Just (bounds, ops, switchDefs) ->
      let nextRev = Block label pos ops switchDefs succs : rev
       in seq nextRev (Right (Outline bounds nextRev))
    Nothing -> Left "unsupported control flow"

data Table s = Table !Int !Int (STArray s Interval)

data Event = Event !Int !Int [Int]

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

data DenseCross = DenseCross !Live !Live !Live

emptyDenseCross :: Int -> Int -> DenseCross
emptyDenseCross low high =
  let e = emptyLive low high
   in DenseCross e e e

toCrossings :: Int -> DenseCross -> Crossings
toCrossings low (DenseCross c d r) = Crossings (members low c) (members low d) (members low r)

data Walk = Walk !Int !Live !DenseCross [Event]

touchReg :: forall s. Table s -> Int -> Int -> Int -> Int -> X64Reg -> ST s Bool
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

touchParams :: forall s. CallingConv -> Table s -> Int -> Int -> Int -> [(Int, LowType)] -> ST s Bool
touchParams cc table pos g f values =
  seq
    g
    ( seq
        f
        ( case values of
            [] -> stReturn True
            value@(v, t) : more ->
              let fp = isDouble t
                  phys = case cc of
                    ABISysV64 -> if fp then argFPReg cc f else argGPReg cc g
                    ABIWin64 -> if fp then argFPReg cc g else argGPReg cc g
               in stBind
                    (touchReg table pos 0 (preferBit phys) v (binding value))
                    ( \ok ->
                        if L.not ok
                          then stReturn False
                          else case cc of
                            ABISysV64 ->
                              if fp
                                then touchParams cc table pos g (f + 1) more
                                else touchParams cc table pos (g + 1) f more
                            ABIWin64 -> touchParams cc table pos (g + 1) (f + 1) more
                    )
        )
    )

addEvent :: Int -> Int -> [Event] -> [Event]
addEvent pos reg events = case events of
  [] -> [Event pos reg []]
  Event start r rs : more ->
    if start == pos then Event start reg (r : rs) : more else Event pos reg [] : events

walk :: forall s. Table s -> Walk -> Ops -> ST s (Maybe Walk)
walk table@(Table low _ _) (Walk start inputs crossed prior) ops =
  let go live dc@(DenseCross cc cd cr) events rev = case rev of
        Done -> stReturn (Just (Walk start live dc events))
        Crossing clob more ->
          let c1 = if andInt clob clobberCall /= 0 then merge low cc live else cc
              d1 = if andInt clob clobberDiv /= 0 then merge low cd live else cd
              r1 = if andInt clob clobberRcx /= 0 then merge low cr live else cr
              next = seq c1 (seq d1 (seq r1 (DenseCross c1 d1 r1)))
           in seq next (go live next events more)
        MarkRcx reg more -> case virtualId reg of
          Nothing -> stReturn Nothing
          Just v ->
            let r1 = insertLive low v cr
                next = seq r1 (DenseCross cc cd r1)
             in seq next (go live next events more)
        Read pos hint reg more -> case virtualId reg of
          Nothing -> stReturn Nothing
          Just v ->
            stBind
              (touchReg table pos 1 hint v reg)
              ( \ok ->
                  if ok
                    then
                      let next = insertLive low v live
                       in seq next (go next dc events more)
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
                      let next = deleteLive low v live
                          earlier = addEvent pos v events
                       in seq next (seq earlier (go next dc earlier more))
                    else stReturn Nothing
              )
   in go inputs crossed prior ops

-- Collect same-start entries into an IntMap keyed by virtual register id
-- (O(log n <= 64) trie depth, no non-tail sortBy/splitAt) and fold strictly
-- so final order after L.reverse stays descending by id.
group :: forall s. Table s -> Int -> [Int] -> IntMap Entry -> ST s (IntMap Entry)
group table@(Table low _ cells) pos regs acc =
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
                     in group table pos more next
                  else group table pos more acc
            )
    )

collect :: forall s. IntMap [Int] -> Table s -> Crossings -> [Entry] -> [Event] -> ST s (Maybe Dense)
collect preds table@(Table low high cells) crossings groups events =
  seq
    groups
    ( case events of
        [] ->
          stBind
            (freezeSTArray cells)
            ( \read ->
                let get k = case read k of
                      item@(Interval _ end _ _ _) -> if end < 0 then Nothing else Just item
                 in stReturn (Just (Dense (Ranges (Indexed low high get) crossings) (Ordered low high (L.reverse groups)) preds))
            )
        Event pos v [] : more ->
          stBind
            (readSTArray cells (v - low))
            ( \interval@(Interval start _ _ _ _) ->
                let next = if start == pos then Entry v interval : groups else groups
                 in seq next (collect preds table crossings next more)
            )
        Event pos r rs : more ->
          stBind
            (group table pos (r : rs) IM.empty)
            ( \byId ->
                let desc = IM.foldl (\acc item -> let next = item : acc in seq next next) [] byId
                    next = L.foldlStrict (\acc item -> item : acc) groups desc
                 in seq next (collect preds table crossings next more)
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

data Traversal = Traversal CallingConv MachineFunction !Int [Block]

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

data Delta = Delta !Int !IntSet !Crossings

pass :: Int -> IntSet -> Crossings -> Ops -> Delta
pass left live crossings@(Crossings cc cd cr) ops =
  if left <= 0 || IS.null live
    then Delta left live crossings
    else case ops of
      Done -> Delta left live crossings
      Read _ _ _ more -> pass (left - 1) live crossings more
      Write _ _ reg more ->
        let nextLive = kill live reg
         in seq nextLive (pass (left - 1) nextLive crossings more)
      MarkRcx _ more -> pass (left - 1) live crossings more
      Crossing clob more ->
        let c1 = if andInt clob clobberCall /= 0 then IS.union cc live else cc
            d1 = if andInt clob clobberDiv /= 0 then IS.union cd live else cd
            r1 = if andInt clob clobberRcx /= 0 then IS.union cr live else cr
            next = seq c1 (seq d1 (seq r1 (Crossings c1 d1 r1)))
         in seq next (pass (left - 1) live next more)

resolve :: IntMap Ops -> IntMap [Int] -> Int -> IntMap IntSet -> Crossings -> [(Int, IntSet)] -> Maybe (IntMap IntSet, Crossings)
resolve code preds budget known crossings work = case work of
  [] -> Just (known, crossings)
  (label, delta) : more ->
    case pass (budget - 1) delta crossings (IM.findWithDefault Done label code) of
      Delta left live nextCross ->
        let previous = IM.findWithDefault IS.empty label known
            fresh = IS.difference live previous
            push todo n = (n, fresh) : todo
            pending = L.foldlStrict push more (IM.findWithDefault [] label preds)
            merged = IS.union previous fresh
            next = seq merged (IM.insert label merged known)
         in if left <= 0
              then Nothing
              else
                if IS.null fresh
                  then seq nextCross (resolve code preds left known nextCross more)
                  else seq next (seq nextCross (seq pending (resolve code preds left next nextCross pending)))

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

switchClean :: IntMap IntSet -> Block -> Bool
switchClean liveIn (Block _ _ _ switchDefs succs) =
  IS.null switchDefs
    || L.all (\t -> IS.null (IS.intersection switchDefs (IM.findWithDefault IS.empty t liveIn))) succs

finishLoops :: forall s. Table s -> Traversal -> IntMap IntSet -> IntSet -> [Backedge] -> Crossings -> [Event] -> ST s (Maybe Dense)
finishLoops table (Traversal _ (MachineFunction _ _ _ _ body) budget rev) known inputs omitted crossings events = case body of
  [] -> stReturn Nothing
  MachineBlock first _ _ : _ ->
    let preds = cyclicPreds body
        code = IM.fromList (L.map (\(Block label _ ops _ _) -> (label, ops)) rev)
        work = L.map (\(Backedge source target _) -> (source, IM.findWithDefault IS.empty target known)) omitted
        add m (Backedge _ target pos) =
          let best = case IM.lookup target m of
                Nothing -> pos
                Just old -> L.max old pos
           in seq best (IM.insert target best m)
        ends = L.foldlStrict add IM.empty omitted
        missing (Backedge _ target _) = L.not (IM.member target known)
     in if L.any frameIndex body || L.any missing omitted
          then stReturn Nothing
          else case resolve code preds budget known crossings work of
            Nothing -> stReturn Nothing
            Just (live, crossed) ->
              if L.not (IS.isSubsetOf (IM.findWithDefault IS.empty first live) inputs)
                || L.not (L.all (switchClean live) rev)
                then stReturn Nothing
                else
                  stBind
                    (stretchEdges table live (IM.toList ends))
                    (\_ -> collect preds table crossed [] events)

blocks :: forall s. Table s -> Traversal -> IntMap Live -> IntSet -> [Backedge] -> Walk -> [Block] -> ST s (Maybe Dense)
blocks table@(Table low high _) fn known reached omitted current pending =
  seq
    known
    ( seq
        reached
        ( case current of
            Walk end entry crossed events -> case pending of
              [] -> case fn of
                Traversal cc (MachineFunction _ _ params _ _) _ _ ->
                  let regs = L.map L.fst params
                      inputs = IS.fromList regs
                      allEvents = case regs of
                        [] -> events
                        r : more -> Event 0 r more : events
                   in if IS.size reached + 1 /= IM.size known || IS.size inputs /= L.length params || L.not (IS.null (IS.difference (members low entry) inputs))
                        then stReturn Nothing
                        else
                          stBind
                            (touchParams cc table 0 0 0 params)
                            ( \valid ->
                                if valid
                                  then case omitted of
                                    [] -> collect IM.empty table (toCrossings low crossed) [] allEvents
                                    _ -> finishLoops table fn (IM.map (members low) known) inputs omitted (toCrossings low crossed) allEvents
                                  else stReturn Nothing
                            )
              Block label start body switchDefs successors : more ->
                let scan live labels delayed =
                      if L.not (IS.null switchDefs) && L.not (IS.null (IS.intersection switchDefs (members low live)))
                        then stReturn Nothing
                        else
                          stBind
                            (walk table (Walk start live crossed events) body)
                            ( \result -> case result of
                                Nothing -> stReturn Nothing
                                Just next@(Walk _ before _ _) ->
                                  let nextKnown = IM.insert label before known
                                   in seq nextKnown (blocks table fn nextKnown labels delayed next more)
                            )
                 in if IM.member label known
                      then stReturn Nothing
                      else case outgoing low known (emptyLive low high) successors of
                        Just live ->
                          let nextReached = L.foldlStrict (\s n -> IS.insert n s) reached successors
                           in seq nextReached (scan live nextReached omitted)
                        Nothing -> case successors of
                          [target] ->
                            let nextOmitted = Backedge label target end : omitted
                             in seq nextOmitted (scan (emptyLive low high) reached nextOmitted)
                          _ -> stReturn Nothing
        )
    )

prepare :: CallingConv -> V.ReturnPolicy -> MachineFunction -> Maybe Dense
prepare cc policy fn@(MachineFunction name isPublic params returns body) =
  let start = L.foldlStrict enlarge (Bounds 0 0 (0 - 1)) (L.map binding params)
      empty = Interval 0 (0 - 1) False 0 0
   in case V.validReturnArity cc policy name isPublic returns of
        Left _ -> Nothing
        Right () ->
          if L.length params > 262144 || L.null body
            then Nothing
            else case L.foldEither (outline cc policy returns) (Outline start []) body of
              Left _ -> Nothing
              Right (Outline (Bounds end low high) rev) ->
                if end > 786432 || low < 0 - 2 * end - 8 || high > end + L.length params + 8
                  then Nothing
                  else
                    runST
                      ( stBind
                          (newSTArray (high - low + 1) empty)
                          ( \cells ->
                              blocks
                                (Table low (high + 1) cells)
                                (Traversal cc fn (4 * end + 16) rev)
                                IM.empty
                                IS.empty
                                []
                                (Walk end (emptyLive low (high + 1)) (emptyDenseCross low (high + 1)) [])
                                rev
                          )
                      )
