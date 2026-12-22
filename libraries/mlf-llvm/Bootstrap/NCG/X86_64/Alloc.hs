-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.Alloc where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.NCG.X86_64.Machine
import Bootstrap.NCG.X86_64.Physical
import Bootstrap.Native.LowIR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Two disjoint register banks. E n and R n share the same physical GP home.
data Home = GP Int | FP Int | Spill Int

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

bit :: Int -> Int
bit i = shiftLInt 1 i

without :: Int -> Int -> Int
without flags removed = andInt flags (xorInt removed (0 - 1))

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
                        Reg r -> preferPhys phys r intervals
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
                        Reg r -> preferPhys phys r intervals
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
            add (Interval start position fp (count + uses) hints) (valid && fp == floating reg)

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
          addPred m target =
            let prev = IM.findWithDefault [] target m
                next = label : prev
             in seq prev (seq next (IM.insert target next m))
          pred = L.foldlStrict addPred predecessors successors
          pending = if IS.null live then work else (label, live) : work
       in seq info (seq pred (seq pending (LiveGraph (end + 1) intervals (IM.insert label info blocks) pred pending)))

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

stretch :: Int -> IntMap Interval -> Int -> IntMap Interval
stretch pos intervals v =
  case IM.lookup v intervals of
    Nothing -> intervals
    Just (Interval start end fp count prefs) ->
      let next = Interval (L.min start pos) (L.max end pos) fp count prefs
       in seq next (IM.insert v next intervals)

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
                addPred m target =
                  let prev = IM.findWithDefault [] target m
                      next = label : prev
                   in seq prev (seq next (IM.insert target next m))
                nextPreds = L.foldlStrict addPred preds successors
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
      mergeSuccs known acc succs = case succs of
        [] -> Just acc
        s : more -> case IM.lookup s known of
          Nothing -> Nothing
          Just live ->
            let next = if IS.null acc then live else IS.union acc live
             in seq next (mergeSuccs known next more)
      fastDag known sitesMap remaining = case remaining of
        [] -> Just sitesMap
        MachineBlock label body succs : rest ->
          if IM.member label known
            then Nothing
            else case mergeSuccs known IS.empty succs of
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
  ABISysV64 -> bit 3 + bit 5 + bit 12 + bit 13 + bit 14 + bit 15
  ABIWin64 -> bit 3 + bit 6 + bit 7 + bit 12 + bit 13 + bit 14 + bit 15

-- All allocatable GP registers: 13 on SysV64 (includes RBP), 12 on Win64.
general :: CallingConv -> Int
general cc = case cc of
  ABISysV64 -> bit 0 + bit 1 + bit 2 + bit 3 + bit 5 + bit 6 + bit 7 + bit 8 + bit 9 + bit 12 + bit 13 + bit 14 + bit 15
  ABIWin64 -> bit 0 + bit 1 + bit 2 + bit 3 + bit 6 + bit 7 + bit 8 + bit 9 + bit 12 + bit 13 + bit 14 + bit 15

-- Allocatable volatile XMM registers:
--   SysV64: XMM0..XMM14 (XMM15 reserved as FP scratch).
--   Win64:  XMM0..XMM4  (XMM5 reserved as volatile FP scratch;
--                        XMM6..XMM15 are non-volatile and never touched).
simd :: CallingConv -> Int
simd cc = case cc of
  ABISysV64 -> bit 15 - 1
  ABIWin64 -> bit 5 - 1

divMask :: Int
divMask = bit 0 + bit 2

rcxMask :: Int
rcxMask = bit 1

data Active = Active !Int !Int !Int !Int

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

assignHome :: CallingConv -> Crossings -> Assignment -> Entry -> Assignment
assignHome cc (Crossings acrossCall acrossDiv acrossRcx) (Assignment homes slots saved gp fp) pair = case pair of
  Entry v (Interval start end floatingPoint count hints) ->
    let crossCall = IS.member v acrossCall
        crossDiv = IS.member v acrossDiv
        crossRcx = IS.member v acrossRcx
        pres = preserved cc
        baseAllowed =
          if crossCall
            then if floatingPoint then 0 else pres
            else if floatingPoint then simd cc else general cc
        noDiv = if L.not floatingPoint && crossDiv then without baseAllowed divMask else baseAllowed
        allowed = if L.not floatingPoint && crossRcx then without noDiv rcxMask else noDiv
        bank = expire start (if floatingPoint then fp else gp)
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

data Ordered = Ordered !Int !Int [Entry]

orderIntervals :: Ranges -> Ordered
orderIntervals (Ranges intervals _) =
  let groups = foldRegs byStart IM.empty intervals
      rev =
        L.foldlStrict
          (\acc (_, entries) -> L.foldlStrict (\xs x -> let next = x : xs in seq next next) acc entries)
          []
          (IM.toList groups)
   in Ordered 0 0 (L.reverse rev)

allocateRanges :: CallingConv -> Ranges -> Allocation
allocateRanges cc live@(Ranges _ crossings) = allocateOrdered cc (orderIntervals live) crossings

allocateOrdered :: CallingConv -> Ordered -> Crossings -> Allocation
allocateOrdered cc (Ordered low high sorted) crossings =
  let initial = Assignment [] 0 0 (Bank (general cc) []) (Bank (simd cc) [])
   in case L.foldlStrict (assignHome cc crossings) initial sorted of
        Assignment changes slots saved _ _ -> Allocation (homeTable low high changes) slots saved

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

allocate :: CallingConv -> MachineFunction -> Allocation
allocate cc fn = allocateRanges cc (ranges cc fn)
