-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.Alloc
  ( module Bootstrap.NCG.LinearScan,
    Crossings (..),
    emptyCrossings,
    References (..),
    Summary (..),
    Checked (..),
    Scan (..),
    LiveGraph (..),
    argGPReg,
    argFPReg,
    retGPReg,
    retFPReg,
    preferPhys,
    preferSoftPhys,
    preferArgs,
    preferParamBindings,
    preferReturns,
    preferCallResults,
    touch,
    expose,
    define,
    kill,
    scan,
    scanBlock,
    propagateTo,
    liveOut,
    Back (..),
    addCross,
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
    general,
    simd,
    divMask,
    rcxMask,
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
import Bootstrap.NCG.Defer (FPBlock (..), LoopBlock (..))
import Bootstrap.NCG.LinearScan
import Bootstrap.NCG.X86_64.Machine
import Bootstrap.NCG.X86_64.Physical
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Live-across sets for fixed-register clobbers:
-- acrossCall: live across a Call (needs callee-saved GP or spill)
-- acrossDiv:  live across DivRem (cannot use RAX=0 or RDX=2)
-- acrossRcx:  live across ShiftVar/Bump (cannot use RCX=1)
data Crossings = Crossings !IntSet !IntSet !IntSet

emptyCrossings :: Crossings
emptyCrossings = Crossings IS.empty IS.empty IS.empty

data References = References [X64Reg] [X64Reg] !Int

data Summary = Summary !Int !Int !Int !IntSet !IntSet [References]

data Checked = Checked !(IntMap Interval) !Bool

data Scan = Scan !Int !Checked !IntSet !IntSet [References]

data LiveGraph = LiveGraph !Int !Checked !(IntMap Summary) !(IntMap [Int]) [(Int, IntSet)]

-- ABI GP argument physical register numbers.
-- SysV64: RDI(7), RSI(6), RDX(2), RCX(1), R8(8), R9(9).
-- Win64:  RCX(1), RDX(2), R8(8), R9(9).
argGPReg :: CallingConv -> Int -> Int
argGPReg cc idx = case cc of
  ABISysV64 ->
    if idx == 0
      then 7
      else
        if idx == 1
          then 6
          else
            if idx == 2
              then 2
              else
                if idx == 3
                  then 1
                  else
                    if idx == 4
                      then 8
                      else if idx == 5 then 9 else 0 - 1
  ABIWin64 ->
    if idx == 0
      then 1
      else
        if idx == 1
          then 2
          else if idx == 2 then 8 else if idx == 3 then 9 else 0 - 1

argFPReg :: CallingConv -> Int -> Int
argFPReg cc idx = case cc of
  ABISysV64 -> if idx >= 0 && idx < 8 then idx else 0 - 1
  ABIWin64 -> if idx >= 0 && idx < 4 then idx else 0 - 1

-- Return physical register numbers: (RAX=0, RDX=2) for GP; (XMM0=0, XMM1=1) for FP.
retGPReg :: Int -> Int
retGPReg idx = if idx == 0 then 0 else if idx == 1 then 2 else 0 - 1

retFPReg :: Int -> Int
retFPReg idx = if idx == 0 then 0 else if idx == 1 then 1 else 0 - 1

preferPhys :: Int -> X64Reg -> IntMap Interval -> IntMap Interval
preferPhys phys reg intervals =
  if phys < 0 || phys >= 16
    then intervals
    else case virtualId reg of
      Nothing -> intervals
      Just v ->
        IM.adjust
          (\(Interval start end fp count hints) -> Interval start end fp count (orInt hints (bit phys)))
          v
          intervals

preferSoftPhys :: Int -> X64Reg -> IntMap Interval -> IntMap Interval
preferSoftPhys phys reg intervals =
  if phys < 0 || phys >= 16
    then intervals
    else case virtualId reg of
      Nothing -> intervals
      Just v ->
        IM.adjust
          (\(Interval start end fp count hints) -> Interval start end fp count (orInt hints (bit (16 + phys))))
          v
          intervals

preferArgs :: CallingConv -> Int -> Int -> [(LowType, Operand)] -> IntMap Interval -> IntMap Interval
preferArgs cc g f args intervals =
  seq
    g
    ( seq
        f
        ( seq
            intervals
            ( case args of
                [] -> intervals
                (ty, x) : more ->
                  let fp = isDouble ty
                      phys = case cc of
                        ABISysV64 -> if fp then argFPReg cc f else argGPReg cc g
                        ABIWin64 -> if fp then argFPReg cc g else argGPReg cc g
                      next = case x of
                        Reg r -> preferSoftPhys phys r intervals
                        _ -> intervals
                   in seq
                        next
                        ( case cc of
                            ABISysV64 ->
                              if fp then preferArgs cc g (f + 1) more next else preferArgs cc (g + 1) f more next
                            ABIWin64 -> preferArgs cc (g + 1) (f + 1) more next
                        )
            )
        )
    )

preferParamBindings :: CallingConv -> Int -> Int -> [(Int, LowType)] -> IntMap Interval -> IntMap Interval
preferParamBindings cc g f params intervals =
  seq
    g
    ( seq
        f
        ( seq
            intervals
            ( case params of
                [] -> intervals
                (v, ty) : more ->
                  let fp = isDouble ty
                      phys = case cc of
                        ABISysV64 -> if fp then argFPReg cc f else argGPReg cc g
                        ABIWin64 -> if fp then argFPReg cc g else argGPReg cc g
                      next = preferPhys phys (virtual ty v) intervals
                   in seq
                        next
                        ( case cc of
                            ABISysV64 ->
                              if fp
                                then preferParamBindings cc g (f + 1) more next
                                else preferParamBindings cc (g + 1) f more next
                            ABIWin64 -> preferParamBindings cc (g + 1) (f + 1) more next
                        )
            )
        )
    )

preferReturns :: Int -> Int -> [(LowType, Operand)] -> IntMap Interval -> IntMap Interval
preferReturns g f args intervals =
  seq
    g
    ( seq
        f
        ( seq
            intervals
            ( case args of
                [] -> intervals
                (ty, x) : more ->
                  let fp = isDouble ty
                      phys = if fp then retFPReg f else retGPReg g
                      next = case x of
                        Reg r -> preferSoftPhys phys r intervals
                        _ -> intervals
                   in seq next (if fp then preferReturns g (f + 1) more next else preferReturns (g + 1) f more next)
            )
        )
    )

preferCallResults :: Int -> Int -> [(Int, LowType)] -> IntMap Interval -> IntMap Interval
preferCallResults g f values intervals =
  seq
    g
    ( seq
        f
        ( seq
            intervals
            ( case values of
                [] -> intervals
                (v, ty) : more ->
                  let fp = isDouble ty
                      phys = if fp then retFPReg f else retGPReg g
                      next = preferPhys phys (virtual ty v) intervals
                   in seq next (if fp then preferCallResults g (f + 1) more next else preferCallResults (g + 1) f more next)
            )
        )
    )

touch :: Int -> Int -> Checked -> X64Reg -> Checked
touch position uses (Checked intervals valid) reg = case virtualId reg of
  Nothing -> Checked intervals False
  Just v ->
    let add interval ok = seq interval (Checked (IM.insert v interval intervals) ok)
     in case IM.lookup v intervals of
          Nothing -> add (Interval position position (floating reg) uses 0) valid
          Just (Interval start _ fp count hints) ->
            add (Interval start position fp (L.min 1073741823 (count + uses)) hints) (valid && fp == floating reg)

expose :: IntSet -> IntSet -> X64Reg -> IntSet
expose defined live r = case virtualId r of
  Just v -> if IS.member v defined then live else IS.insert v live
  Nothing -> live

define :: IntSet -> X64Reg -> IntSet
define set r = case virtualId r of
  Nothing -> set
  Just v -> IS.insert v set

kill :: IntSet -> X64Reg -> IntSet
kill set r = case virtualId r of
  Nothing -> set
  Just v -> IS.delete v set

scan :: CallingConv -> Scan -> MachineInst -> Scan
scan cc (Scan pos intervals live defined rev) i = case operands i of
  (reads, writes) ->
    let inputs = L.foldlStrict (touch pos 1) intervals reads
        Checked outputs valid = L.foldlStrict (touch (pos + 1) 0) inputs writes
        next = case i of
          Call results _ args -> preferCallResults 0 0 results (preferArgs cc 0 0 args outputs)
          Tail _ args -> preferArgs cc 0 0 args outputs
          Return args -> preferReturns 0 0 args outputs
          DivRem MDivQuot d a _ -> preferPhys 0 d (preferPhys 0 a outputs)
          DivRem MDivRem d a _ -> preferPhys 2 d (preferPhys 0 a outputs)
          ShiftVar _ _ _ amt -> preferPhys 1 amt outputs
          _ -> outputs
        clob = clobbers i
        exposed = L.foldlStrict (expose defined) live reads
        defs = L.foldlStrict define defined writes
     in Scan (pos + 2) (Checked next valid) exposed defs (References reads writes clob : rev)

scanBlock :: CallingConv -> LiveGraph -> MachineBlock -> LiveGraph
scanBlock cc (LiveGraph start initial blocks predecessors work) (MachineBlock label body successors) =
  case L.foldlStrict (scan cc) (Scan start initial IS.empty IS.empty []) body of
    Scan end intervals live defs rev ->
      let info = Summary label start end live defs rev
          pred = L.foldlStrict (addPredEdge label) predecessors successors
          pending = if IS.null live then work else (label, live) : work
       in seq info (seq pred (seq pending (LiveGraph (end + 1) intervals (IM.insert label info blocks) pred pending)))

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

data Back = Back !IntSet !Crossings

addCross :: Int -> IntSet -> [X64Reg] -> Crossings -> Crossings
addCross clob through writes (Crossings calls divs rcxs) =
  let c1 = if andInt clob clobberCall /= 0 then IS.union calls through else calls
      d1 = if andInt clob clobberDiv /= 0 then IS.union divs through else divs
      -- For Bump (clobberRcx with no reads and 1 def), also forbid RCX on its
      -- destination so bump never aliases RCX during the bitmap shift.
      r0 = if andInt clob clobberRcx /= 0 then IS.union rcxs through else rcxs
      r1 =
        if andInt clob clobberRcx /= 0
          then case writes of
            [d] -> define r0 d
            _ -> r0
          else r0
   in seq c1 (seq d1 (seq r1 (Crossings c1 d1 r1)))

backward :: Back -> References -> Back
backward (Back live crossings) (References reads writes clob) =
  let through = L.foldlStrict kill live writes
      before = L.foldlStrict define through reads
      nextCross = if clob == 0 then crossings else addCross clob through writes crossings
   in Back before nextCross

data Ranges = Ranges !(Registers Interval) !Crossings

data Spans = Spans !(IntMap Interval) !Crossings

extendBlock :: IntMap Summary -> IntMap [Int] -> IntMap IntSet -> Spans -> Summary -> Spans
extendBlock blocks preds outputs (Spans intervals crossings) (Summary label start _ exposed defs rev) =
  let lastEdge end pred = case IM.lookup pred blocks of
        Nothing -> end
        Just (Summary _ _ until _ _ _) -> L.max end until
      lastPred = L.foldlStrict lastEdge (0 - 1) (IM.findWithDefault [] label preds)
      outgoing = IM.findWithDefault IS.empty label outputs
      hasClob (References _ _ clob) = clob /= 0
      extend incoming =
        let atStart = L.foldlStrict (stretch start) intervals (IS.toList incoming)
         in L.foldlStrict (stretch lastPred) atStart (IS.toList incoming)
      result incoming next =
        if lastPred >= start then Spans (extend incoming) next else Spans intervals next
   in if L.any hasClob rev
        then case L.foldlStrict backward (Back outgoing crossings) rev of
          Back incoming next -> result incoming next
        else result (IS.union exposed (IS.difference outgoing defs)) crossings

data Analysis = Analysis Ranges (IntMap Summary) (IntMap [Int]) (IntMap IntSet) Bool

analyze :: CallingConv -> MachineFunction -> Analysis
analyze cc (MachineFunction _ _ params _ body) =
  let bindings = L.map binding params
      Checked entries valid = L.foldlStrict (touch 0 0) (Checked IM.empty True) bindings
      graph = LiveGraph 1 (Checked (preferParamBindings cc 0 0 params entries) valid) IM.empty IM.empty []
   in case L.foldlStrict (scanBlock cc) graph body of
        LiveGraph _ (Checked intervals ok) blocks preds work ->
          let outputs = liveOut blocks preds (Pending IM.empty work)
              live =
                case L.foldlStrict
                  (\acc (_, blk) -> extendBlock blocks preds outputs acc blk)
                  (Spans intervals emptyCrossings)
                  (IM.toList blocks) of
                  Spans spans crossed -> Ranges (Sparse spans) crossed
           in Analysis live blocks preds outputs ok

ranges :: CallingConv -> MachineFunction -> Ranges
ranges cc fn = case analyze cc fn of
  Analysis live _ _ _ _ -> live

fpBlock :: MachineBlock -> FPBlock
fpBlock (MachineBlock b body edges) =
  let exits i = case i of
        Return _ -> True
        Tail _ _ -> True
        _ -> False
      self i = case i of
        FCmp True _ (VFloat x) (VFloat y) -> x == y
        BranchFCmp True (VFloat x) (VFloat y) _ _ -> x == y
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
        ([op@(Parallel _), Native (XJmp target)], [dest]) ->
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
callSiteLiveThrough (MachineFunction _ _ _ _ blocks) =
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

-- Reserved GP registers: RSP (4), R10 (10, scratch), R11 (11, scratch);
--   RBP (5) is allocatable callee-saved on SysV64 (supported by #449 LP64
--   runtime unmangled RBP root capture) and remains reserved as FP on Win64.
-- Reserved FP register:  XMM15 (15, FP scratch).
-- Callee-saved GP:
--   SysV64: RBX(3), RBP(5), R12(12), R13(13), R14(14), R15(15).
--   Win64:  RBX(3), RSI(6), RDI(7), R12(12), R13(13), R14(14), R15(15).
preserved :: CallingConv -> Int
preserved cc = case cc of
  ABISysV64 -> 0xf028
  ABIWin64 -> 0xf0c8

-- All allocatable GP registers: 13 on SysV64 (includes RBP), 12 on Win64.
general :: CallingConv -> Int
general cc = case cc of
  ABISysV64 -> 0xf3ef
  ABIWin64 -> 0xf3cf

-- Allocatable volatile XMM registers:
--   SysV64: XMM0..XMM14 (XMM15 reserved as FP scratch).
--   Win64:  XMM0..XMM4  (XMM5 reserved as volatile FP scratch;
--                        XMM6..XMM15 are non-volatile and never touched).
simd :: CallingConv -> Int
simd cc = case cc of
  ABISysV64 -> 0x7fff
  ABIWin64 -> 0x001f

divMask :: Int
divMask = bit 0 + bit 2

rcxMask :: Int
rcxMask = bit 1

-- Dynamic copy / 2-address peer affinities for register coalescing.
-- DensePeers low high getPacked:
--   getPacked (v - low) packs up to two peer indices p1[0..29] | p2[30..59],
--   where 0 = absent and k > 0 denotes virtual register (low + k - 1).
data Peers
  = NoPeers
  | DensePeers !Int !Int !(Int -> Int)
  | SparsePeers !(IntMap [Int])

addSparsePeer :: X64Reg -> X64Reg -> IntMap [Int] -> IntMap [Int]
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
    XMov d a -> addSparsePeer d a acc
    XMovSD d a -> addSparsePeer d a acc
    _ -> acc
  Alu op d a b -> case op of
    MSub -> addSparsePeer d a acc
    MAdd -> if word32 d then addSparsePeer d b (addSparsePeer d a acc) else acc
    _ -> addSparsePeer d b (addSparsePeer d a acc)
  AluImm op d a imm -> case op of
    MMul -> acc
    MAdd -> if word32 d then addSparsePeer d a acc else acc
    MSub -> if word32 d || L.not (fitsImm32 (0 - imm)) then addSparsePeer d a acc else acc
    _ -> addSparsePeer d a acc
  ShiftImm _ d a _ -> addSparsePeer d a acc
  ShiftVar _ d a _ -> addSparsePeer d a acc
  Overflow op d _ a b -> case op of
    MOSub -> addSparsePeer d a acc
    _ -> addSparsePeer d b (addSparsePeer d a acc)
  OverflowImm op d _ a _ -> case op of
    MOMul -> acc
    _ -> addSparsePeer d a acc
  BranchOverflow op d a b _ _ -> case op of
    MOSub -> addSparsePeer d a acc
    _ -> addSparsePeer d b (addSparsePeer d a acc)
  BranchOverflowImm op d a _ _ _ -> case op of
    MOMul -> acc
    _ -> addSparsePeer d a acc
  FAlu op d a b -> case op of
    MFAdd -> addSparsePeer d b (addSparsePeer d a acc)
    MFMul -> addSparsePeer d b (addSparsePeer d a acc)
    _ -> addSparsePeer d a acc
  Unary MByteSwap d a -> addSparsePeer d a acc
  SelectVal d _ a b -> addSparsePeer d b (addSparsePeer d a acc)
  SelectCmp _ d _ _ a b -> addSparsePeer d b (addSparsePeer d a acc)
  SelectCmpImm _ d _ _ a b -> addSparsePeer d b (addSparsePeer d a acc)
  SelectTestImm _ d _ _ a b -> addSparsePeer d b (addSparsePeer d a acc)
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
collectSparsePeers (MachineFunction _ _ _ _ blocks) =
  let step m (MachineBlock _ body _) = L.foldlStrict collectSparseInstPeers m body
      res = L.foldlStrict step IM.empty blocks
   in if IM.null res then NoPeers else SparsePeers res

assignHomeHinted :: CallingConv -> Crossings -> Int -> Assignment -> Entry -> Assignment
assignHomeHinted cc (Crossings acrossCall acrossDiv acrossRcx) copyHint state pair = case pair of
  Entry v (Interval _ _ floatingPoint _ _) ->
    let pres = preserved cc
        -- RAX, RDX and RCX are volatile on both ABIs. Only a GP value
        -- that can use volatile registers needs either fixed-register test.
        allowed =
          if IS.member v acrossCall
            then if floatingPoint then 0 else pres
            else
              if floatingPoint
                then simd cc
                else
                  let gp = general cc
                      noDiv = if IS.member v acrossDiv then without gp divMask else gp
                   in if IS.member v acrossRcx then without noDiv rcxMask else noDiv
     in assignIntervalHinted pres 0 allowed copyHint state pair

assignHome :: CallingConv -> Crossings -> Assignment -> Entry -> Assignment
assignHome cc crossings state pair = assignHomeHinted cc crossings 0 state pair

orderIntervals :: Ranges -> Ordered
orderIntervals (Ranges intervals _) = orderIntervalsFrom intervals

allocateRanges :: CallingConv -> Ranges -> Allocation
allocateRanges cc live@(Ranges _ crossings) = allocateOrdered cc (orderIntervals live) crossings

initialAssignment :: CallingConv -> Assignment
initialAssignment cc = Assignment [] NoSpills 0 0 (Bank (general cc) []) (Bank (simd cc) [])

allocateOrdered :: CallingConv -> Ordered -> Crossings -> Allocation
allocateOrdered cc (Ordered low high sorted) crossings =
  case L.foldlStrict (assignHome cc crossings) (initialAssignment cc) sorted of
    Assignment changes spills saved savedFP _ _ -> Allocation (homeTable low high changes) (spillCount spills) saved savedFP

data DenseAllocCtx s = DenseAllocCtx !CallingConv !Crossings !Int !Int !(Int -> Int) (STArray s Int)

readDenseCopyHint :: forall s. STArray s Int -> Int -> Int -> ST s Int
readDenseCopyHint assigned bankOffset packed =
  let p1 = andInt packed 1073741823
      p2 = unsignedShiftRInt packed 30
      maskFor c = if c >= bankOffset && c < bankOffset + 16 then bit (c - bankOffset) else 0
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
          (writeSTArray assigned (v - low) (r + 17))
          (\_ -> if v2 >= low && v2 < high then writeSTArray assigned (v2 - low) 0 else stReturn ())
      else stReturn ()
  (v1, GP r) : _ ->
    if v1 == v then writeSTArray assigned (v - low) (r + 1) else stReturn ()
  (v1, FP r) : _ ->
    if v1 == v then writeSTArray assigned (v - low) (r + 17) else stReturn ()
  _ -> stReturn ()

denseAllocLoop :: forall s. DenseAllocCtx s -> Assignment -> [Entry] -> ST s Assignment
denseAllocLoop ctx@(DenseAllocCtx cc crossings low high getPeer assigned) state entries =
  seq
    state
    ( case entries of
        [] -> stReturn state
        entry@(Entry v (Interval _ _ fp _ _)) : more ->
          let packed = if v >= low && v < high then getPeer (v - low) else 0
              bankOffset = if fp then 17 else 1
              step copyHint =
                let next@(Assignment changes _ _ _ _ _) = assignHomeHinted cc crossings copyHint state entry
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
denseVolatileLoop ctx@(DenseAllocCtx cc crossings low high getPeer assigned) state entries =
  seq
    state
    ( case state of
        Assignment _ NoSpills 0 0 _ _ -> case entries of
          [] -> stReturn (Just state)
          entry@(Entry v (Interval _ _ fp _ _)) : more ->
            let packed = if v >= low && v < high then getPeer (v - low) else 0
                bankOffset = if fp then 17 else 1
                step copyHint =
                  let next@(Assignment changes _ _ _ _ _) = assignHomeHinted cc crossings copyHint state entry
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
                if c >= bankOffset && c < bankOffset + 16
                  then go (orInt acc (bit (c - bankOffset))) more
                  else go acc more
              Nothing -> go acc more
        )

recordSparseHome :: Int -> [(Int, Home)] -> IntMap Int -> IntMap Int
recordSparseHome v changes assigned = case changes of
  (v1, GP r) : (v2, Spill _) : _ ->
    if v1 == v then IM.delete v2 (IM.insert v (r + 1) assigned) else assigned
  (v1, FP r) : (v2, Spill _) : _ ->
    if v1 == v then IM.delete v2 (IM.insert v (r + 17) assigned) else assigned
  (v1, GP r) : _ -> if v1 == v then IM.insert v (r + 1) assigned else assigned
  (v1, FP r) : _ -> if v1 == v then IM.insert v (r + 17) assigned else assigned
  _ -> assigned

allocateOrderedWithPeers :: CallingConv -> Ordered -> Crossings -> Peers -> Allocation
allocateOrderedWithPeers cc ordered@(Ordered low high sorted) crossings peers = case peers of
  NoPeers -> allocateOrdered cc ordered crossings
  DensePeers pLow pHigh getPeer ->
    if low < high && pLow == low && pHigh == high
      then
        runST
          ( stBind
              (newSTArray (high - low) 0)
              ( \assigned ->
                  stBind
                    (denseAllocLoop (DenseAllocCtx cc crossings low high getPeer assigned) (initialAssignment cc) sorted)
                    (\(Assignment changes spills saved savedFP _ _) -> stReturn (Allocation (homeTable low high changes) (spillCount spills) saved savedFP))
              )
          )
      else allocateOrdered cc ordered crossings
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
                            Just ps -> sparseCopyHint (if fp then 17 else 1) assigned ps
                          next@(Assignment changes _ _ _ _ _) = assignHomeHinted cc crossings copyHint state entry
                          assigned1 = recordSparseHome v changes assigned
                       in seq next (seq assigned1 (go next assigned1 more))
                )
            )
     in go (initialAssignment cc) IM.empty sorted

-- A deferred call can save volatile GP registers at the call site, but
-- cannot have spills or entry saves. Both accumulate monotonically, even
-- after eviction, so stop before building a home table for a failed plan.
tryVolatile :: CallingConv -> Ordered -> Crossings -> Maybe Allocation
tryVolatile cc (Ordered low high sorted) (Crossings _ acrossDiv acrossRcx) =
  let relaxed = Crossings IS.empty acrossDiv acrossRcx
      go state entries = case state of
        Assignment changes NoSpills 0 0 _ _ -> case entries of
          [] -> Just (Allocation (homeTable low high changes) 0 0 0)
          item : more -> go (assignHome cc relaxed state item) more
        _ -> Nothing
   in go (initialAssignment cc) sorted

tryVolatileWithPeers :: CallingConv -> Ordered -> Crossings -> Peers -> Maybe Allocation
tryVolatileWithPeers cc ordered@(Ordered low high sorted) crossings@(Crossings _ acrossDiv acrossRcx) peers =
  let relaxed = Crossings IS.empty acrossDiv acrossRcx
   in case peers of
        NoPeers -> tryVolatile cc ordered crossings
        DensePeers pLow pHigh getPeer ->
          if low < high && pLow == low && pHigh == high
            then
              runST
                ( stBind
                    (newSTArray (high - low) 0)
                    ( \assigned ->
                        stBind
                          (denseVolatileLoop (DenseAllocCtx cc relaxed low high getPeer assigned) (initialAssignment cc) sorted)
                          ( \res -> case res of
                              Nothing -> stReturn Nothing
                              Just (Assignment changes _ _ _ _ _) -> stReturn (Just (Allocation (homeTable low high changes) 0 0 0))
                          )
                    )
                )
            else tryVolatile cc ordered crossings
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
                                    Just ps -> sparseCopyHint (if fp then 17 else 1) assigned ps
                                  next@(Assignment ch _ _ _ _ _) = assignHomeHinted cc relaxed copyHint state entry
                                  assigned1 = recordSparseHome v ch assigned
                               in seq next (seq assigned1 (go next assigned1 more))
                          _ -> Nothing
                      )
                  )
           in go (initialAssignment cc) IM.empty sorted

tryVolatileUnbiased :: CallingConv -> Ordered -> Crossings -> Maybe Allocation
tryVolatileUnbiased cc (Ordered low high sorted) (Crossings _ acrossDiv acrossRcx) =
  let relaxed = Crossings IS.empty acrossDiv acrossRcx
      go state entries = case state of
        Assignment changes NoSpills 0 0 _ _ -> case entries of
          [] -> Just (Allocation (homeTable low high changes) 0 0 0)
          Entry v (Interval s e fp c _) : more ->
            go (assignHome cc relaxed state (Entry v (Interval s e fp c 0))) more
        _ -> Nothing
   in go (initialAssignment cc) sorted

allocate :: CallingConv -> MachineFunction -> Allocation
allocate cc fn = allocateRanges cc (ranges cc fn)
