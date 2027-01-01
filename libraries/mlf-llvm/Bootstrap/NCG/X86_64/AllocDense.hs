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

data DenseWithPeers = DenseWithPeers !Ranges !Ordered !(IntMap [Int]) !Peers (Maybe (IntMap [IntSet]))

-- Reverse execution timeline within a block.
-- Crossing carries the clobber bitmask (clobberCall | clobberDiv | clobberRcx).
-- MarkRcx forces a register (ShiftVar/Bump destination) out of RCX.
-- Link records a dynamic 2-address or copy affinity (dst prefers src).
data Ops
  = Done
  | Read !Int !Int X64Reg !Ops
  | Write !Int !Int X64Reg !Ops
  | Crossing !Int !Ops
  | MarkRcx X64Reg !Ops
  | Link X64Reg X64Reg !Ops

data Block = Block !Int !Int Ops !IntSet [Int]

data Bounds = Bounds !Int !Int !Int

data Outline = Outline !Bounds [Block]

enlarge :: Bounds -> X64Reg -> Bounds
enlarge state@(Bounds pos low high) reg = case virtualId reg of
  Nothing -> state
  Just v -> Bounds pos (L.min low v) (L.max high v)

preferBit :: Int -> Int
preferBit phys = if phys >= 0 && phys < 16 then bit phys else 0

preferSoftBit :: Int -> Int
preferSoftBit phys = if phys >= 0 && phys < 16 then bit (16 + phys) else 0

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
                        Reg r -> Read pos (preferSoftBit phys) r acc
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
                        Reg r -> Read pos (preferSoftBit phys) r acc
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

data InspectCtx = InspectCtx !CallingConv !V.ReturnPolicy [LowType]

data InspectState = InspectState !Int !Int !Int !V.State

enlargeState :: Int -> Int -> Int -> V.State -> X64Reg -> InspectState
enlargeState pos low high next reg = case virtualId reg of
  Nothing -> InspectState pos low high next
  Just v -> InspectState pos (L.min low v) (L.max high v) next

enlargeState2 :: Int -> Int -> Int -> V.State -> X64Reg -> X64Reg -> InspectState
enlargeState2 pos low high next r1 r2 =
  let (l1, h1) = case virtualId r1 of
        Nothing -> (low, high)
        Just v -> (L.min low v, L.max high v)
   in case virtualId r2 of
        Nothing -> InspectState pos l1 h1 next
        Just v -> InspectState pos (L.min l1 v) (L.max h1 v) next

inspectLoop :: InspectCtx -> InspectState -> Ops -> [MachineInst] -> Maybe (Bounds, Ops, IntSet)
inspectLoop ctx@(InspectCtx cc policy returns) (InspectState pos low high state) rev code = case code of
  [] -> case state of
    V.State True _ Nothing switchDefs [] -> Just (Bounds pos low high, rev, switchDefs)
    _ -> Nothing
  i : more ->
    case V.instruction policy returns state i of
      V.Invalid _ -> Nothing
      next ->
        let nextPos = pos + 2
            go updated ops = seq updated (seq ops (inspectLoop ctx updated ops more))
            goSame ops = go (InspectState nextPos low high next) ops
            readR r earlier = Read pos 0 r earlier
            writeR hint r earlier = Write (pos + 1) hint r earlier
            consume d before = go (enlargeState nextPos low high next d) (writeR 0 d before)
            consumeLink1 d a before = go (enlargeState nextPos low high next d) (Link d a (writeR 0 d before))
            consumeLink2 d a b before = go (enlargeState nextPos low high next d) (Link d a (Link d b (writeR 0 d before)))
         in case i of
              Native op -> case op of
                XMov d a -> consumeLink1 d a (readR a rev)
                XMovSD d a -> consumeLink1 d a (readR a rev)
                _ -> goSame rev
              Constant d _ -> consume d rev
              Address d _ -> consume d rev
              Alu op d a b -> case op of
                MSub -> consumeLink1 d a (readR b (readR a rev))
                MAdd -> if word32 d then consumeLink2 d a b (readR b (readR a rev)) else consume d (readR b (readR a rev))
                _ -> consumeLink2 d a b (readR b (readR a rev))
              AluImm op d a imm -> case op of
                MMul -> consume d (readR a rev)
                MAdd -> if word32 d then consumeLink1 d a (readR a rev) else consume d (readR a rev)
                MSub -> if word32 d || L.not (fitsImm32 (0 - imm)) then consumeLink1 d a (readR a rev) else consume d (readR a rev)
                _ -> consumeLink1 d a (readR a rev)
              ShiftImm _ d a _ -> consumeLink1 d a (readR a rev)
              ShiftVar _ d a b ->
                let ops = MarkRcx d (Link d a (writeR 0 d (Crossing clobberRcx (Read pos (bit 1) b (readR a rev)))))
                 in go (enlargeState nextPos low high next d) ops
              DivRem op d a b ->
                let hint = case op of
                      MDivQuot -> bit 0
                      MDivRem -> bit 2
                      MDivSMulH -> bit 2
                    ops = writeR hint d (Crossing clobberDiv (readR b (Read pos (bit 0) a rev)))
                 in go (enlargeState nextPos low high next d) ops
              Overflow op d f a b ->
                let baseOps = writeR 0 f (writeR 0 d (readR b (readR a rev)))
                    ops = case op of
                      MOSub -> Link d a baseOps
                      _ -> Link d a (Link d b baseOps)
                 in go (enlargeState2 nextPos low high next d f) ops
              OverflowImm op d f a _ ->
                let baseOps = writeR 0 f (writeR 0 d (readR a rev))
                    ops = case op of
                      MOMul -> baseOps
                      _ -> Link d a baseOps
                 in go (enlargeState2 nextPos low high next d f) ops
              FAlu op d a b -> case op of
                MFAdd -> consumeLink2 d a b (readR b (readR a rev))
                MFMul -> consumeLink2 d a b (readR b (readR a rev))
                _ -> consumeLink1 d a (readR b (readR a rev))
              Unary op d a -> case op of
                MByteSwap -> consumeLink1 d a (readR a rev)
                _ -> consume d (readR a rev)
              ICmp _ d a b -> consume d (readR b (readR a rev))
              ICmpImm _ d a _ -> consume d (readR a rev)
              FCmp _ d a b -> consume d (readR b (readR a rev))
              SelectVal d p a b -> consumeLink2 d a b (readR b (readR a (readR p rev)))
              SelectCmp _ d ca cb a b -> consumeLink2 d a b (readR b (readR a (readR cb (readR ca rev))))
              SelectCmpImm _ d ca _ a b -> consumeLink2 d a b (readR b (readR a (readR ca rev)))
              SelectTestImm _ d ca _ a b -> consumeLink2 d a b (readR b (readR a (readR ca rev)))
              Load _ d base _ -> consume d (readR base rev)
              Store _ val base _ -> goSame (readR base (readR val rev))
              StoreImm _ base _ _ -> goSame (readR base rev)
              BranchNZ p _ _ -> goSame (readR p rev)
              BranchOverflow op d a b _ _ -> case op of
                MOSub -> consumeLink1 d a (readR b (readR a rev))
                _ -> consumeLink2 d a b (readR b (readR a rev))
              BranchOverflowImm op d a _ _ _ -> case op of
                MOMul -> consume d (readR a rev)
                _ -> consumeLink1 d a (readR a rev)
              BranchCmp _ a b _ _ -> goSame (readR b (readR a rev))
              BranchFCmp _ a b _ _ -> goSame (readR b (readR a rev))
              BranchCmpImm _ a _ _ _ -> goSame (readR a rev)
              BranchTestImm _ a _ _ _ -> goSame (readR a rev)
              JumpIfEq a b _ -> goSame (readR b (readR a rev))
              JumpIfEqImm a _ _ -> goSame (readR a rev)
              Bump d _ _ _ _ ->
                let ops = MarkRcx d (writeR 0 d (Crossing clobberRcx rev))
                 in go (enlargeState nextPos low high next d) ops
              FrameIndex d _ _ -> consume d rev
              Return args -> goSame (readsReturnsAt pos 0 0 rev args)
              Tail fn args -> goSame (invokeAt cc pos fn args rev)
              Call result fn args ->
                let inputs = Crossing clobberCall (invokeAt cc pos fn args rev)
                    out r hint ops = Write (pos + 1) hint r ops
                 in case result of
                      [] -> goSame inputs
                      [a] ->
                        let d = binding a
                         in go (enlargeState nextPos low high next d) (out d (bit 0) inputs)
                      [a, b] ->
                        let d = binding a
                            e = binding b
                            h1 = bit 0
                            h2 =
                              if floating d == floating e
                                then if floating e then bit 1 else bit 2
                                else bit 0
                         in go (enlargeState2 nextPos low high next d e) (out e h2 (out d h1 inputs))
                      _ -> Nothing
              Parallel pairs ->
                let takeInput before (_, x) = case x of
                      Reg a -> readR a before
                      _ -> before
                    seen = L.foldlStrict takeInput rev pairs
                    putOutput before (d, x) = case x of
                      Reg a -> Link d a (Link a d (Write (pos + 1) 0 d before))
                      _ -> Write (pos + 1) 0 d before
                 in case pairs of
                      [pair@(d, Reg a)] -> go (enlargeState nextPos low high next d) (Link d a (Link a d (writeR 0 d (takeInput rev pair))))
                      [pair@(d, _)] -> consume d (takeInput rev pair)
                      _ ->
                        let Bounds _ lo hi = L.foldlStrict (\b (d, _) -> enlarge b d) (Bounds nextPos low high) pairs
                         in go (InspectState nextPos lo hi next) (L.foldlStrict putOutput seen pairs)

inspect :: CallingConv -> V.ReturnPolicy -> [LowType] -> Bounds -> V.State -> Ops -> [MachineInst] -> Maybe (Bounds, Ops, IntSet)
inspect cc policy returns (Bounds pos low high) state rev code =
  inspectLoop (InspectCtx cc policy returns) (InspectState pos low high state) rev code

outline :: CallingConv -> V.ReturnPolicy -> [LowType] -> Outline -> MachineBlock -> Either String Outline
outline cc policy returns (Outline (Bounds pos low high) rev) (MachineBlock label code succs) =
  case inspectLoop (InspectCtx cc policy returns) (InspectState (pos + 1) low high (V.State False False Nothing IS.empty succs)) Done code of
    Just (bounds, ops, switchDefs) ->
      let nextRev = Block label pos ops switchDefs succs : rev
       in seq nextRev (Right (Outline bounds nextRev))
    Nothing -> Left "unsupported control flow"

-- Walking backwards, Crossing is after killing call results and before
-- adding argument uses. Keep that exact snapshot for each machine call.
data DenseCross = DenseCross !Live !Live !Live !(IntMap [IntSet])

emptyDenseCross :: Int -> Int -> DenseCross
emptyDenseCross low high =
  let e = emptyLive low high
   in DenseCross e e e IM.empty

toCrossings :: Int -> DenseCross -> Crossings
toCrossings low (DenseCross c d r _) = Crossings (members low c) (members low d) (members low r)

data Walk = Walk !Int !Live !DenseCross [Event]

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
                    (touchTable table pos 0 (preferBit phys) v (floating (binding value)))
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

recordPeer :: forall s. Int -> Int -> STArray s Int -> X64Reg -> X64Reg -> ST s ()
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

walk :: forall s. Table s -> STArray s Int -> Walk -> Block -> ST s (Maybe Walk)
walk table@(Table low high _) peerCells (Walk start inputs crossed prior) (Block label _ ops _ _) =
  let go live dc@(DenseCross cc cd cr sites) events rev = case rev of
        Done -> stReturn (Just (Walk start live dc events))
        Link d s more ->
          stBind (recordPeer low high peerCells d s) (\_ -> go live dc events more)
        Crossing clob more ->
          let c1 = if andInt clob clobberCall /= 0 then merge low cc live else cc
              d1 = if andInt clob clobberDiv /= 0 then merge low cd live else cd
              r1 = if andInt clob clobberRcx /= 0 then merge low cr live else cr
              calls =
                if andInt clob clobberCall == 0
                  then sites
                  else
                    let later = IM.findWithDefault [] label sites
                     in seq later (IM.insert label (members low live : later) sites)
              next = DenseCross c1 d1 r1 calls
           in seq next (go live next events more)
        MarkRcx reg more -> case virtualId reg of
          Nothing -> stReturn Nothing
          Just v ->
            let r1 = insertLive low v cr
                next = DenseCross cc cd r1 sites
             in seq next (go live next events more)
        Read pos hint reg more -> case virtualId reg of
          Nothing -> stReturn Nothing
          Just v ->
            stBind
              (touchTable table pos 1 hint v (floating reg))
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
              (touchTable table pos 0 hint v (floating reg))
              ( \ok ->
                  if ok
                    then
                      let next = deleteLive low v live
                          earlier = addEvent pos v events
                       in seq next (seq earlier (go next dc earlier more))
                    else stReturn Nothing
              )
   in go inputs crossed prior ops

collect :: forall s. (IntMap [Int], Maybe (IntMap [IntSet])) -> Table s -> STArray s Int -> Crossings -> [Event] -> ST s (Maybe DenseWithPeers)
collect (preds, sites) table@(Table low high _) peerCells crossings events =
  stBind
    (collectDense table [] events)
    ( \(regs, ord) ->
        stBind
          (freezeSTArray peerCells)
          (\readPeer -> stReturn (Just (DenseWithPeers (Ranges regs crossings) ord preds (DensePeers low high readPeer) sites)))
    )

data Traversal = Traversal CallingConv MachineFunction !Int [Block]

data Delta = Delta !Int !IntSet !Crossings

pass :: Int -> IntSet -> Crossings -> Ops -> Delta
pass left live crossings@(Crossings cc cd cr) ops =
  if left <= 0 || IS.null live
    then Delta left live crossings
    else case ops of
      Done -> Delta left live crossings
      Link _ _ more -> pass left live crossings more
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

data DenseWalkCtx s = DenseWalkCtx !(Table s) (STArray s Int) !Traversal

finishLoops :: forall s. DenseWalkCtx s -> IntMap IntSet -> IntSet -> [Backedge] -> Crossings -> [Event] -> ST s (Maybe DenseWithPeers)
finishLoops (DenseWalkCtx table peerCells (Traversal _ (MachineFunction _ _ _ _ body) budget rev)) known inputs omitted crossings events = case body of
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
                    (\_ -> collect (preds, Nothing) table peerCells crossed events)

blocks :: forall s. DenseWalkCtx s -> IntMap Live -> IntSet -> [Backedge] -> Walk -> [Block] -> ST s (Maybe DenseWithPeers)
blocks ctx@(DenseWalkCtx table@(Table low high _) peerCells fn) known reached omitted current pending =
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
                                    -- With any omitted edge the snapshots are provisional:
                                    -- use the full CFG site solver after loop resolution.
                                    [] -> case crossed of
                                      DenseCross _ _ _ sites -> collect (IM.empty, Just sites) table peerCells (toCrossings low crossed) allEvents
                                    _ -> finishLoops ctx (IM.map (members low) known) inputs omitted (toCrossings low crossed) allEvents
                                  else stReturn Nothing
                            )
              block@(Block label start _ switchDefs successors) : more ->
                let scan live labels delayed =
                      if L.not (IS.null switchDefs) && L.not (IS.null (IS.intersection switchDefs (members low live)))
                        then stReturn Nothing
                        else
                          stBind
                            (walk table peerCells (Walk start live crossed events) block)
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

prepareWithPeers :: CallingConv -> V.ReturnPolicy -> MachineFunction -> Maybe DenseWithPeers
prepareWithPeers cc policy fn@(MachineFunction name isPublic params returns body) =
  let start = L.foldlStrict enlarge (Bounds 0 0 (0 - 1)) (L.map binding params)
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
                    let span = high - low + 1
                     in runST
                          ( stBind
                              (newSTArray (shiftLInt span 1) 0)
                              ( \cells ->
                                  stBind
                                    (newSTArray span 0)
                                    ( \peerCells ->
                                        blocks
                                          (DenseWalkCtx (Table low (high + 1) cells) peerCells (Traversal cc fn (4 * end + 16) rev))
                                          IM.empty
                                          IS.empty
                                          []
                                          (Walk end (emptyLive low (high + 1)) (emptyDenseCross low (high + 1)) [])
                                          rev
                                    )
                              )
                          )

prepare :: CallingConv -> V.ReturnPolicy -> MachineFunction -> Maybe Dense
prepare cc policy fn = case prepareWithPeers cc policy fn of
  Nothing -> Nothing
  Just (DenseWithPeers live sorted preds _ _) -> Just (Dense live sorted preds)
