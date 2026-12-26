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

data DenseWithPeers = DenseWithPeers !Ranges !Ordered !(IntMap [Int]) !Peers

-- Check the control flow while reversing the block stream. Measure
-- actual definition ids, rather than reserving maximum-sized tables
-- for every possible frontend or scratch register.
-- Timeline in reverse execution order. Results are killed before
-- taking the live-through snapshot, then all call inputs are read.
-- Link records a dynamic copy affinity (dst prefers src).
data Ops
  = Done
  | Read !Int !Int A64Reg !Ops
  | Write !Int !Int A64Reg !Ops
  | Crossing !Ops
  | Link A64Reg A64Reg !Ops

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

preferSoftMask :: Int -> Int
preferSoftMask n = if n < 8 then bit (16 + n) else 0

readsAt :: Int -> Int -> Int -> Ops -> [(LowType, Operand)] -> Ops
readsAt pos g f acc args = case args of
  [] -> acc
  (t, arg) : more ->
    let fp = isDouble t
        next = case arg of
          Reg r -> Read pos (preferSoftMask (if fp then f else g)) r acc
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
                    Unary d a _ -> case i of
                      Native (AMov _ _) -> go (enlarge point d) (Link d a (Write (pos + 1) 0 d (read a rev)))
                      Native (AFMov _ _) -> go (enlarge point d) (Link d a (Write (pos + 1) 0 d (read a rev)))
                      _ -> consume d (read a rev)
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
                            putOutput before (d, x) = case x of
                              Reg a -> Link d a (Link a d (Write (pos + 1) 0 d before))
                              _ -> Write (pos + 1) 0 d before
                         in case pairs of
                              [pair@(d, Reg a)] -> go (enlarge point d) (Link d a (Link a d (Write (pos + 1) 0 d (takeInput rev pair))))
                              [pair@(d, _)] -> consume d (takeInput rev pair)
                              _ -> go (L.foldlStrict (\b (d, _) -> enlarge b d) point pairs) (L.foldlStrict putOutput seen pairs)

outline :: V.ReturnPolicy -> [LowType] -> Outline -> MachineBlock -> Either String Outline
outline policy returns (Outline (Bounds pos low high) rev) (MachineBlock label code succs) =
  case inspect policy returns (Bounds (pos + 1) low high) (V.State False False succs) Done code of
    Just (bounds, ops) ->
      let nextRev = Block label pos ops succs : rev
       in seq nextRev (Right (Outline bounds nextRev))
    Nothing -> Left "unsupported control flow"

data Walk = Walk !Int !Live !Live [Event]

touchResults :: forall s. Table s -> Int -> Int -> Int -> [(Int, LowType)] -> ST s Bool
touchResults table pos g f values = case values of
  [] -> stReturn True
  value@(v, t) : more ->
    let fp = isDouble t
     in stBind
          (touchTable table pos 0 (preferMask (if fp then f else g)) v (floating (binding value)))
          ( \ok ->
              if L.not ok then stReturn False else if fp then touchResults table pos g (f + 1) more else touchResults table pos (g + 1) f more
          )

recordPeer :: forall s. Int -> Int -> STArray s Int -> A64Reg -> A64Reg -> ST s ()
recordPeer low high peerCells d s =
  if floating d /= floating s
    then stReturn ()
    else case (virtualId d, virtualId s) of
      (Just dv, Just sv) ->
        if dv == sv || dv < low || dv >= high || sv < low || sv >= high
          then stReturn ()
          else
            let slot = dv - low
                code = sv - low + 1
             in stBind
                  (readSTArray peerCells slot)
                  ( \old ->
                      if old == 0
                        then writeSTArray peerCells slot code
                        else
                          if old <= 1073741823 && old /= code
                            then
                              let next = orInt old (shiftLInt code 30)
                               in seq next (writeSTArray peerCells slot next)
                            else stReturn ()
                  )
      _ -> stReturn ()

walk :: forall s. Table s -> STArray s Int -> Walk -> Ops -> ST s (Maybe Walk)
walk table@(Table low high _) peerCells (Walk start inputs crossed prior) ops =
  let go live across events rev = case rev of
        Done -> stReturn (Just (Walk start live across events))
        Link d s more ->
          stBind (recordPeer low high peerCells d s) (\_ -> go live across events more)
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
              (touchTable table pos 1 hint v (floating reg))
              ( \ok ->
                  if ok
                    then
                      let next = insertLive low v live
                       in seq next (go next across events more)
                    else stReturn Nothing
              )
        Write pos hint reg more -> case virtualId reg of
          Nothing -> stReturn Nothing
          Just v ->
            stBind
              (touchTable table pos 0 hint v (floating reg))
              ( \ok ->
                  if ok
                    then
                      let next = deleteLive low v live
                          earlier = addEvent pos v events
                       in seq next (seq earlier (go next across earlier more))
                    else stReturn Nothing
              )
   in go inputs crossed prior ops

collect :: forall s. IntMap [Int] -> Table s -> STArray s Int -> IntSet -> [Event] -> ST s (Maybe DenseWithPeers)
collect preds table@(Table low high _) peerCells across events =
  stBind
    (collectDense table [] events)
    ( \(regs, ord) ->
        stBind
          (freezeSTArray peerCells)
          (\readPeer -> stReturn (Just (DenseWithPeers (Ranges regs across) ord preds (DensePeers low high readPeer))))
    )

data Traversal = Traversal MachineFunction !Int [Block]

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
      Link _ _ more -> pass left live crossed more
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

data DenseWalkCtx s = DenseWalkCtx !(Table s) (STArray s Int) !Traversal

finishLoops :: forall s. DenseWalkCtx s -> IntMap IntSet -> IntSet -> [Backedge] -> IntSet -> [Event] -> ST s (Maybe DenseWithPeers)
finishLoops (DenseWalkCtx table peerCells (Traversal (MachineFunction _ _ _ body) budget rev)) known inputs omitted across events = case body of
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
                    (\_ -> collect preds table peerCells crossed events)

blocks :: forall s. DenseWalkCtx s -> IntMap Live -> IntSet -> [Backedge] -> Walk -> [Block] -> ST s (Maybe DenseWithPeers)
blocks ctx@(DenseWalkCtx table@(Table low high _) peerCells fn) known reached omitted current pending =
  seq
    known
    ( seq
        reached
        ( case current of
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
                                    [] -> collect IM.empty table peerCells (members low across) allEvents
                                    _ -> finishLoops ctx (IM.map (members low) known) inputs omitted (members low across) allEvents
                                  else stReturn Nothing
                            )
              Block label start body successors : more ->
                let scan live labels delayed =
                      stBind
                        (walk table peerCells (Walk start live across events) body)
                        ( \result -> case result of
                            Nothing -> stReturn Nothing
                            Just next@(Walk _ before _ _) ->
                              let nextKnown = IM.insert label before known
                               in seq nextKnown (blocks ctx nextKnown labels delayed next more)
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

-- The bounds are fast-path limits, not limits on valid machine code.
-- Gate both signed extrema separately before subtracting them. A sparse
-- id, even minBound, must never cause a huge allocation or wrap around.
prepareWithPeers :: V.ReturnPolicy -> MachineFunction -> Maybe DenseWithPeers
prepareWithPeers policy fn@(MachineFunction name params returns body) =
  let start = L.foldlStrict enlarge (Bounds 0 0 (0 - 1)) (L.map binding params)
   in if L.length params > 262144 || L.length returns > 2 || L.null body || L.not (V.definitionReturnsOK policy name returns)
        then Nothing
        else case L.foldEither (outline policy returns) (Outline start []) body of
          Left _ -> Nothing
          Right (Outline (Bounds end low high) rev) ->
            if end > 786432 || low < 0 - 2 * end - 8 || high > end + L.length params + 8
              then Nothing
              else
                let span = high - low + 1
                 in runST
                      ( stBind
                          (newSTArray (shiftLInt span 1) 0)
                          ( \cells ->
                              stBind
                                (newSTArray span 0)
                                ( \peerCells ->
                                    blocks
                                      (DenseWalkCtx (Table low (high + 1) cells) peerCells (Traversal fn (4 * end + 16) rev))
                                      IM.empty
                                      IS.empty
                                      []
                                      (Walk end (emptyLive low (high + 1)) (emptyLive low (high + 1)) [])
                                      rev
                                )
                          )
                      )

prepareWith :: V.ReturnPolicy -> MachineFunction -> Maybe Dense
prepareWith policy fn = case prepareWithPeers policy fn of
  Nothing -> Nothing
  Just (DenseWithPeers live sorted preds _) -> Just (Dense live sorted preds)

prepare :: MachineFunction -> Maybe Dense
prepare = prepareWith V.OptInPublicPair
