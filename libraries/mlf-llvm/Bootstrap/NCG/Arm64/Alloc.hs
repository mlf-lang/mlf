-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Arm64.Alloc
  ( module Bootstrap.NCG.LinearScan,
    References (..),
    Summary (..),
    Checked (..),
    Scan (..),
    LiveGraph (..),
    prefer,
    preferSoft,
    preferInputs,
    preferResults,
    touch,
    expose,
    define,
    kill,
    scan,
    scanBlock,
    propagateTo,
    liveOut,
    Back (..),
    backward,
    Ranges (..),
    Spans (..),
    extendBlock,
    Analysis (..),
    analyze,
    ranges,
    SiteBlock (..),
    SiteScan (..),
    SiteGraph (..),
    SiteBack (..),
    callSiteLiveThrough,
    fpBlock,
    loopBlock,
    preserved,
    preservedFP,
    general,
    simd,
    Peers (..),
    collectSparsePeers,
    assignHome,
    assignHomeHinted,
    orderIntervals,
    allocateRanges,
    allocateOrdered,
    allocateOrderedWithPeers,
    tryVolatile,
    tryVolatileWithPeers,
    tryVolatileUnbiased,
    allocate,
  )
where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.NCG.Arm64.Physical
import Bootstrap.NCG.Defer (FPBlock (..), LoopBlock (..))
import Bootstrap.NCG.LinearScan
import Bootstrap.NCG.Machine
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

data References = References [A64Reg] [A64Reg] Bool

-- A block summary contains the values read before a local definition
-- and all definitions. References are kept in reverse program order.
data Summary = Summary !Int !Int !Int !IntSet !IntSet [References]

-- Check every operand's register class at first touch and each later
-- lookup. W and X views may alias, but crossing into D requires a move.
data Checked = Checked !(IntMap Interval) !Bool

data Scan = Scan !Int !Checked !IntSet !IntSet [References]

data LiveGraph = LiveGraph !Int !Checked !(IntMap Summary) !(IntMap [Int]) [(Int, IntSet)]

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

preferSoft :: Int -> A64Reg -> IntMap Interval -> IntMap Interval
preferSoft n reg intervals =
  if n >= 8
    then intervals
    else case virtualId reg of
      Nothing -> intervals
      Just v ->
        IM.adjust
          (\(Interval start end fp count hints) -> Interval start end fp count (orInt hints (bit (16 + n))))
          v
          intervals

preferInputs :: Int -> Int -> [(LowType, Operand)] -> IntMap Interval -> IntMap Interval
preferInputs g f args intervals = case args of
  [] -> intervals
  (ty, x) : more ->
    let fp = isDouble ty
        next = case x of
          Reg r -> preferSoft (if fp then f else g) r intervals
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
          Just (Interval start _ fp count hints) -> add (Interval start position fp (L.min 1073741823 (count + uses)) hints) (valid && fp == floating reg)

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
          pred = L.foldlStrict (addPredEdge label) predecessors successors
          pending = if IS.null live then work else (label, live) : work
       in seq info (seq pred (seq pending (LiveGraph (end + 1) intervals (IM.insert label info blocks) pred pending)))

-- Propagate only newly required live-ins, not the full program at each
-- iteration. A block/value pair enters its live-out set at most once.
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
        let atStart = L.foldlStrict (stretch start) intervals (IS.toList incoming)
         in L.foldlStrict (stretch lastPred) atStart (IS.toList incoming)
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
              live =
                case L.foldlStrict
                  (\acc (_, blk) -> extendBlock blocks preds outputs acc blk)
                  (Spans intervals IS.empty)
                  (IM.toList blocks) of
                  Spans spans crossed -> Ranges (Sparse spans) crossed
           in Analysis live blocks preds outputs ok

ranges :: MachineFunction -> Ranges
ranges fn = case analyze fn of
  Analysis live _ _ _ _ -> live

fpBlock :: MachineBlock -> FPBlock
fpBlock (MachineBlock b body edges) =
  let exits i = case i of
        Return _ -> True
        Tail _ _ -> True
        _ -> False
      self i = case i of
        Native (AFCmp (VFloat x) (VFloat y)) -> x == y
        _ -> False
      name i = case i of
        Call _ (Symbol sym) _ -> Just sym
        Call _ _ _ -> Just ""
        _ -> Nothing
      reads i = L.mapMaybe virtualId (L.fst (operands i))
   in FPBlock b edges (L.any exits body) (L.any self body) (L.mapMaybe name body) (L.concatMap reads body)

loopBlock :: MachineBlock -> LoopBlock
loopBlock (MachineBlock b body edges) =
  let ids = L.mapMaybe (\r -> if floating r then virtualId r else Nothing)
      refs ins = case operands ins of
        (reads, writes) -> (ids reads, ids writes)
      copies = case (body, edges) of
        ([op@(Parallel _), Native (AB target)], [dest]) ->
          if target == dest then Just (IS.fromList (L.snd (refs op))) else Nothing
        _ -> Nothing
   in LoopBlock b edges copies (L.map refs body)

-- Per-call-site live-through sets derived directly from true CFG live-out.
-- Walks each call-containing block backwards, killing writes before adding
-- reads and prepending each call's live-through set to recover forward order.
data SiteBlock = SiteBlock !Int !IntSet !IntSet [MachineInst]

data SiteScan = SiteScan !IntSet !IntSet !Bool [MachineInst]

data SiteGraph = SiteGraph !(IntMap SiteBlock) !(IntMap [Int]) [(Int, IntSet)]

data SiteBack = SiteBack !IntSet [IntSet]

callSiteLiveThrough :: MachineFunction -> IntMap [IntSet]
callSiteLiveThrough (MachineFunction _ _ _ blocks) =
  let isCallInst inst = case inst of
        Call _ _ _ -> True
        _ -> False
      scanInst (SiteScan exposed defs hasCall rev) inst = case operands inst of
        (reads, writes) ->
          let nextExposed = L.foldlStrict (expose defs) exposed reads
              nextDefs = L.foldlStrict define defs writes
              nextHas = hasCall || isCallInst inst
              nextRev = inst : rev
           in seq nextExposed (seq nextDefs (seq nextRev (SiteScan nextExposed nextDefs nextHas nextRev)))
      scanSiteBlock (SiteGraph infoMap preds work) (MachineBlock label body successors) =
        case L.foldlStrict scanInst (SiteScan IS.empty IS.empty False []) body of
          SiteScan exposed defs hasCall rev ->
            let kept = if hasCall then rev else []
                info = SiteBlock label exposed defs kept
                nextPreds = L.foldlStrict (addPredEdge label) preds successors
                nextWork = if IS.null exposed then work else (label, exposed) : work
             in seq info (seq nextPreds (seq nextWork (SiteGraph (IM.insert label info infoMap) nextPreds nextWork)))
      propagateSite infoMap demand state pred = case state of
        Pending outputs work ->
          let prior = IM.findWithDefault IS.empty pred outputs
              delta = IS.difference demand prior
           in if IS.null delta
                then state
                else case IM.lookup pred infoMap of
                  Nothing -> state
                  Just (SiteBlock _ exposed defs _) ->
                    let more = IS.difference (IS.difference delta defs) exposed
                        rest = if IS.null more then work else (pred, more) : work
                        updated = IS.union prior delta
                     in seq updated (seq rest (Pending (IM.insert pred updated outputs) rest))
      solveLiveOut infoMap preds pending = case pending of
        Pending outputs [] -> outputs
        Pending outputs ((label, demand) : work) ->
          let ps = IM.findWithDefault [] label preds
              next = L.foldlStrict (propagateSite infoMap demand) (Pending outputs work) ps
           in seq next (solveLiveOut infoMap preds next)
      backInst (SiteBack live sites) inst = case operands inst of
        (reads, writes) ->
          let through = L.foldlStrict kill live writes
              before = L.foldlStrict define through reads
              nextSites = if isCallInst inst then through : sites else sites
           in seq through (seq before (seq nextSites (SiteBack before nextSites)))
      fastDag known sitesMap remaining = case remaining of
        [] -> Just sitesMap
        MachineBlock label body succs : rest ->
          if IM.member label known
            then Nothing
            else case mergeSuccsLive known IS.empty succs of
              Nothing -> Nothing
              Just outLive -> case L.foldlStrict backInst (SiteBack outLive []) (L.reverse body) of
                SiteBack liveIn sites ->
                  let nextKnown = seq liveIn (IM.insert label liveIn known)
                      nextSites = if L.null sites then sitesMap else seq sites (IM.insert label sites sitesMap)
                   in seq nextKnown (seq nextSites (fastDag nextKnown nextSites rest))
      collectSites outputs acc (_, SiteBlock label _ _ rev) =
        if L.null rev
          then acc
          else case L.foldlStrict backInst (SiteBack (IM.findWithDefault IS.empty label outputs) []) rev of
            SiteBack _ sites ->
              if L.null sites
                then acc
                else seq sites (IM.insert label sites acc)
   in case fastDag IM.empty IM.empty (L.reverse blocks) of
        Just dagSites -> dagSites
        Nothing -> case L.foldlStrict scanSiteBlock (SiteGraph IM.empty IM.empty []) blocks of
          SiteGraph infoMap preds work ->
            let outputs = solveLiveOut infoMap preds (Pending IM.empty work)
             in L.foldlStrict (collectSites outputs) IM.empty (IM.toList infoMap)

-- Apple reserves x18. x8, x9, x16 and x17 are reloads, call targets
-- or cycle temporaries. d28..31 remain scratch. Only the low 64 bits
-- of d8..15 survive a call, exactly the full width of an LF64 home.
-- A live pointer at a collection is always in x19..28 or in the frame,
-- never hidden in a SIMD register or lost to a call-clobbered register.
preserved :: Int
preserved = bit 29 - bit 19

general :: Int
general = preserved + 255 + (bit 16 - bit 10)

simd :: Int
simd = bit 28 - 1

preservedFP :: Int
preservedFP = bit 16 - bit 8

-- Dynamic copy peer affinities for register coalescing on Arm64.
-- DensePeers low high getPacked packs up to two peer indices p1[0..29] | p2[30..59].
data Peers
  = NoPeers
  | DensePeers !Int !Int !(Int -> Int)
  | SparsePeers !(IntMap [Int])

addSparsePeer :: A64Reg -> A64Reg -> IntMap [Int] -> IntMap [Int]
addSparsePeer d s acc =
  if floating d /= floating s
    then acc
    else case (virtualId d, virtualId s) of
      (Just dv, Just sv) ->
        if dv == sv
          then acc
          else case IM.lookup dv acc of
            Nothing -> IM.insert dv [sv] acc
            Just [p1] -> if p1 == sv then acc else IM.insert dv [p1, sv] acc
            Just _ -> acc
      _ -> acc

collectSparseInstPeers :: IntMap [Int] -> MachineInst -> IntMap [Int]
collectSparseInstPeers acc inst = case inst of
  Native op -> case op of
    AMov d a -> addSparsePeer d a acc
    AFMov d a -> addSparsePeer d a acc
    _ -> acc
  Parallel pairs ->
    L.foldlStrict
      ( \m (d, x) -> case x of
          Reg a -> addSparsePeer a d (addSparsePeer d a m)
          _ -> m
      )
      acc
      pairs
  _ -> acc

collectSparsePeers :: MachineFunction -> Peers
collectSparsePeers (MachineFunction _ _ _ blocks) =
  let step m (MachineBlock _ body _) = L.foldlStrict collectSparseInstPeers m body
      res = L.foldlStrict step IM.empty blocks
   in if IM.null res then NoPeers else SparsePeers res

assignHomeHinted :: IntSet -> Int -> Assignment -> Entry -> Assignment
assignHomeHinted across copyHint state pair = case pair of
  Entry v (Interval _ _ floatingPoint _ _) ->
    let cross = IS.member v across
        allowed = if cross then (if floatingPoint then preservedFP else preserved) else (if floatingPoint then simd else general)
     in assignIntervalHinted preserved preservedFP allowed copyHint state pair

assignHome :: IntSet -> Assignment -> Entry -> Assignment
assignHome across state pair = assignHomeHinted across 0 state pair

orderIntervals :: Ranges -> Ordered
orderIntervals (Ranges intervals _) = orderIntervalsFrom intervals

allocateRanges :: Ranges -> Allocation
allocateRanges live@(Ranges _ across) = allocateOrdered (orderIntervals live) across

initialAssignment :: Assignment
initialAssignment = Assignment [] NoSpills 0 0 (Bank general []) (Bank simd [])

allocateOrdered :: Ordered -> IntSet -> Allocation
allocateOrdered (Ordered low high sorted) across =
  case L.foldlStrict (assignHome across) initialAssignment sorted of
    Assignment changes spills saved savedFP _ _ -> Allocation (homeTable low high changes) (spillCount spills) saved savedFP

data DenseAllocCtx s = DenseAllocCtx !IntSet !Int !Int !(Int -> Int) (STArray s Int)

-- Arm64 GP codes: 1..32 (r + 1); FP codes: 33..64 (r + 33).
readDenseCopyHint :: forall s. STArray s Int -> Int -> Int -> ST s Int
readDenseCopyHint assigned bankOffset packed =
  let p1 = andInt packed 1073741823
      p2 = unsignedShiftRInt packed 30
      maskFor c = if c >= bankOffset && c < bankOffset + 32 then bit (c - bankOffset) else 0
   in stBind
        (if p1 > 0 then readSTArray assigned (p1 - 1) else stReturn 0)
        ( \c1 ->
            let m1 = maskFor c1
             in if p2 <= 0
                  then stReturn m1
                  else
                    stBind
                      (readSTArray assigned (p2 - 1))
                      ( \c2 ->
                          let m = orInt m1 (maskFor c2)
                           in seq m (stReturn m)
                      )
        )

recordDenseHome :: forall s. Int -> Int -> STArray s Int -> Int -> [(Int, Home)] -> ST s ()
recordDenseHome low high assigned v changes = case changes of
  (v1, GP r) : (v2, Spill _) : _ ->
    if v1 == v
      then
        stBind
          (writeSTArray assigned (v - low) (r + 1))
          (\_ -> if v2 >= low && v2 < high then writeSTArray assigned (v2 - low) 0 else stReturn ())
      else stReturn ()
  (v1, FP r) : (v2, Spill _) : _ ->
    if v1 == v
      then
        stBind
          (writeSTArray assigned (v - low) (r + 33))
          (\_ -> if v2 >= low && v2 < high then writeSTArray assigned (v2 - low) 0 else stReturn ())
      else stReturn ()
  (v1, GP r) : _ ->
    if v1 == v then writeSTArray assigned (v - low) (r + 1) else stReturn ()
  (v1, FP r) : _ ->
    if v1 == v then writeSTArray assigned (v - low) (r + 33) else stReturn ()
  _ -> stReturn ()

denseAllocLoop :: forall s. DenseAllocCtx s -> Assignment -> [Entry] -> ST s Assignment
denseAllocLoop ctx@(DenseAllocCtx across low high getPeer assigned) state entries =
  seq
    state
    ( case entries of
        [] -> stReturn state
        entry@(Entry v (Interval _ _ fp _ _)) : more ->
          let packed = if v >= low && v < high then getPeer (v - low) else 0
              bankOffset = if fp then 33 else 1
              step copyHint =
                let next@(Assignment changes _ _ _ _ _) = assignHomeHinted across copyHint state entry
                 in seq
                      next
                      ( if v >= low && v < high
                          then stBind (recordDenseHome low high assigned v changes) (\_ -> denseAllocLoop ctx next more)
                          else denseAllocLoop ctx next more
                      )
           in if packed == 0
                then step 0
                else stBind (readDenseCopyHint assigned bankOffset packed) step
    )

denseVolatileLoop :: forall s. DenseAllocCtx s -> Assignment -> [Entry] -> ST s (Maybe Assignment)
denseVolatileLoop ctx@(DenseAllocCtx across low high getPeer assigned) state entries =
  seq
    state
    ( case state of
        Assignment _ NoSpills 0 0 _ _ -> case entries of
          [] -> stReturn (Just state)
          entry@(Entry v (Interval _ _ fp _ _)) : more ->
            let packed = if v >= low && v < high then getPeer (v - low) else 0
                bankOffset = if fp then 33 else 1
                step copyHint =
                  let next@(Assignment changes _ _ _ _ _) = assignHomeHinted across copyHint state entry
                   in seq
                        next
                        ( if v >= low && v < high
                            then stBind (recordDenseHome low high assigned v changes) (\_ -> denseVolatileLoop ctx next more)
                            else denseVolatileLoop ctx next more
                        )
             in if packed == 0
                  then step 0
                  else stBind (readDenseCopyHint assigned bankOffset packed) step
        _ -> stReturn Nothing
    )

sparseCopyHint :: Int -> IntMap Int -> [Int] -> Int
sparseCopyHint bankOffset assigned = go 0
  where
    go acc ps =
      seq
        acc
        ( case ps of
            [] -> acc
            p : more -> case IM.lookup p assigned of
              Just c ->
                if c >= bankOffset && c < bankOffset + 32
                  then go (orInt acc (bit (c - bankOffset))) more
                  else go acc more
              Nothing -> go acc more
        )

recordSparseHome :: Int -> [(Int, Home)] -> IntMap Int -> IntMap Int
recordSparseHome v changes assigned = case changes of
  (v1, GP r) : (v2, Spill _) : _ ->
    if v1 == v then IM.delete v2 (IM.insert v (r + 1) assigned) else assigned
  (v1, FP r) : (v2, Spill _) : _ ->
    if v1 == v then IM.delete v2 (IM.insert v (r + 33) assigned) else assigned
  (v1, GP r) : _ -> if v1 == v then IM.insert v (r + 1) assigned else assigned
  (v1, FP r) : _ -> if v1 == v then IM.insert v (r + 33) assigned else assigned
  _ -> assigned

allocateOrderedWithPeers :: Ordered -> IntSet -> Peers -> Allocation
allocateOrderedWithPeers ordered@(Ordered low high sorted) across peers = case peers of
  NoPeers -> allocateOrdered ordered across
  DensePeers pLow pHigh getPeer ->
    if low < high && pLow == low && pHigh == high
      then
        runST
          ( stBind
              (newSTArray (high - low) 0)
              ( \assigned ->
                  stBind
                    (denseAllocLoop (DenseAllocCtx across low high getPeer assigned) initialAssignment sorted)
                    (\(Assignment changes spills saved savedFP _ _) -> stReturn (Allocation (homeTable low high changes) (spillCount spills) saved savedFP))
              )
          )
      else allocateOrdered ordered across
  SparsePeers peerMap ->
    let go state assigned entries =
          seq
            state
            ( seq
                assigned
                ( case entries of
                    [] -> case state of
                      Assignment changes spills saved savedFP _ _ -> Allocation (homeTable low high changes) (spillCount spills) saved savedFP
                    entry@(Entry v (Interval _ _ fp _ _)) : more ->
                      let copyHint = case IM.lookup v peerMap of
                            Nothing -> 0
                            Just ps -> sparseCopyHint (if fp then 33 else 1) assigned ps
                          next@(Assignment changes _ _ _ _ _) = assignHomeHinted across copyHint state entry
                          assigned1 = recordSparseHome v changes assigned
                       in seq next (seq assigned1 (go next assigned1 more))
                )
            )
     in go initialAssignment IM.empty sorted

tryVolatile :: Ordered -> Maybe Allocation
tryVolatile (Ordered low high sorted) =
  let go state entries = case state of
        Assignment changes NoSpills 0 0 _ _ -> case entries of
          [] -> Just (Allocation (homeTable low high changes) 0 0 0)
          item : more -> go (assignHome IS.empty state item) more
        _ -> Nothing
   in go initialAssignment sorted

tryVolatileWithPeers :: Ordered -> Peers -> Maybe Allocation
tryVolatileWithPeers ordered@(Ordered low high sorted) peers = case peers of
  NoPeers -> tryVolatile ordered
  DensePeers pLow pHigh getPeer ->
    if low < high && pLow == low && pHigh == high
      then
        runST
          ( stBind
              (newSTArray (high - low) 0)
              ( \assigned ->
                  stBind
                    (denseVolatileLoop (DenseAllocCtx IS.empty low high getPeer assigned) initialAssignment sorted)
                    ( \res -> case res of
                        Nothing -> stReturn Nothing
                        Just (Assignment changes _ _ _ _ _) -> stReturn (Just (Allocation (homeTable low high changes) 0 0 0))
                    )
              )
          )
      else tryVolatile ordered
  SparsePeers peerMap ->
    let go state assigned entries =
          seq
            state
            ( seq
                assigned
                ( case state of
                    Assignment changes NoSpills 0 0 _ _ -> case entries of
                      [] -> Just (Allocation (homeTable low high changes) 0 0 0)
                      entry@(Entry v (Interval _ _ fp _ _)) : more ->
                        let copyHint = case IM.lookup v peerMap of
                              Nothing -> 0
                              Just ps -> sparseCopyHint (if fp then 33 else 1) assigned ps
                            next@(Assignment ch _ _ _ _ _) = assignHomeHinted IS.empty copyHint state entry
                            assigned1 = recordSparseHome v ch assigned
                         in seq next (seq assigned1 (go next assigned1 more))
                    _ -> Nothing
                )
            )
     in go initialAssignment IM.empty sorted

tryVolatileUnbiased :: Ordered -> Maybe Allocation
tryVolatileUnbiased (Ordered low high sorted) =
  let go state entries = case state of
        Assignment changes NoSpills 0 0 _ _ -> case entries of
          [] -> Just (Allocation (homeTable low high changes) 0 0 0)
          Entry v (Interval s e fp c _) : more ->
            go (assignHome IS.empty state (Entry v (Interval s e fp c 0))) more
        _ -> Nothing
   in go initialAssignment sorted

allocate :: MachineFunction -> Allocation
allocate fn = allocateRanges (ranges fn)
