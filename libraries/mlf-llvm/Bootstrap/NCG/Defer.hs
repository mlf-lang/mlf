-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Defer
  ( coldRuntimeCallees,
    bumpFallbackCallees,
    isColdRuntimeCallee,
    isBumpFallbackCallee,
    FPBlock (..),
    guardedBoxes,
    coldFPSite,
    fpPriorities,
    LoopBlock (..),
    loopFPOrder,
    checkFPSite,
    checkNormalFP,
    DeferKind (..),
    DeferEdge (..),
    DeferBlock (..),
    DedupSuccs (..),
    dedupSuccs,
    TarjanResult (..),
    tarjanCyclic,
    hasHotExit,
    analyzeDeferSingleDag,
    analyzeDeferSlow,
    analyzeDeferMulti,
    analyzeDefer,
    coldKindForce,
    coldKindInt,
    coldKindString,
    coldKindTagField,
    coldKindOther,
    layoutColdCalleeKind,
    layoutBumpCallees,
    isLayoutBumpCallee,
    GuardEdge (..),
    LayoutScan (..),
    LayoutBlock (..),
    orderHotCold,
  )
where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import Bootstrap.NCG.LinearScan (Entry (..), FPSaves (..), Home (..), Interval (..), Ordered (..), Registers, addPredEdge, bit, lookupReg, without)
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Closed sets of cold slow-path runtime helpers eligible for multi-site or
-- cyclic shrink-wrapping. Bump fallback allocation helpers are only admitted
-- inside blocks whose incoming edges are exclusively Bump failure edges.
coldRuntimeCallees :: Set String
coldRuntimeCallees =
  S.fromList
    compareString
    [ "mlf.force.deferred",
      "mlf_force",
      "mlf_add_int",
      "mlf_sub_int",
      "mlf_eq_int",
      "mlf_lt_int",
      "mlf_prim2",
      "mlf_tag",
      "mlf_field",
      "mlf_wb_slot_slow",
      "mlf_match_failure",
      "mlf_bounds_failure",
      "mlf.env.check",
      "mlf_env_set"
    ]

bumpFallbackCallees :: Set String
bumpFallbackCallees =
  S.fromList
    compareString
    [ "mlf.construct.1",
      "mlf.construct.2",
      "mlf.construct.3",
      "mlf.construct.4",
      "mlf.construct.5",
      "mlf.construct.6",
      "mlf.construct.7",
      "mlf.construct.wide",
      "mlf_constructor_new",
      "mlf.thunk.inline",
      "mlf.application.inline",
      "mlf.closure.inline",
      "mlf.closure.multi.inline",
      "mlf.allocate.thunk",
      "mlf.allocate.closure",
      "mlf.allocate.thunk.fill.1",
      "mlf.allocate.thunk.fill.2",
      "mlf.allocate.thunk.fill.3",
      "mlf.allocate.thunk.fill.4",
      "mlf.allocate.thunk.fill.5",
      "mlf.allocate.thunk.fill.6",
      "mlf.allocate.thunk.fill.7",
      "mlf.closure.capture.1",
      "mlf.closure.capture.2",
      "mlf.closure.capture.3",
      "mlf.closure.capture.4",
      "mlf.closure.capture.5",
      "mlf.closure.capture.6",
      "mlf.closure.capture.7"
    ]

isColdRuntimeCallee :: String -> Bool
isColdRuntimeCallee name = S.member compareString name coldRuntimeCallees

isBumpFallbackCallee :: String -> Bool
isBumpFallbackCallee name = S.member compareString name bumpFallbackCallees

-- Label, successors, ordinary exit, FP self-test, direct call names
-- (empty for indirect calls), and virtual reads. Only the priority
-- pass demands the reads, and then only for cold blocks.
data FPBlock = FPBlock !Int [Int] Bool Bool [String] [Int]

coldFPSite :: IntSet -> Int -> String -> Bool
coldFPSite guarded label name =
  isColdRuntimeCallee name || isBumpFallbackCallee name || (eqString name "mlf_double" && IS.member label guarded)

reachable :: IntMap [Int] -> [Int] -> IntSet
reachable edges = go IS.empty
  where
    go seen todo = case todo of
      [] -> seen
      v : more ->
        if IS.member v seen
          then go seen more
          else
            let next = IS.insert v seen
                work = L.foldlStrict (\xs x -> x : xs) more (IM.findWithDefault [] v edges)
             in seq next (seq work (go next work))

-- A bounds trap on the other edge is not a bypass. Delete every boxing
-- block, then mark vertices that can still return, tail-call, or cycle.
-- Each incoming edge must have a distinct, viable sibling at an FP guard.
-- One SCC walk and two worklists, never a reachability query per site.
data Guards = Guards !IntSet !IntSet

guardedBoxes :: [FPBlock] -> IntSet
guardedBoxes blocks = case blocks of
  [] -> IS.empty
  FPBlock first _ _ _ _ _ : _ ->
    let boxes = IS.fromList (L.mapMaybe (\(FPBlock b _ _ _ calls _) -> if L.any (eqString "mlf_double") calls then Just b else Nothing) blocks)
        keep v = L.not (IS.member v boxes)
        fast = IM.fromList (L.map (\(FPBlock b edges _ _ _ _) -> (b, if keep b then L.filter keep edges else [])) blocks)
        exits = L.mapMaybe (\(FPBlock b _ done _ _ _) -> if done && keep b then Just b else Nothing) blocks
        reverseEdge acc (b, edges) = L.foldlStrict (addPredEdge b) acc edges
        preds = L.foldlStrict reverseEdge IM.empty (IM.toList fast)
        reached = reachable fast [first]
        viable = case tarjanCyclic first fast of
          TarjanResult _ loops -> reachable preds (L.append exits (IS.toList loops))
        edge (Guards ok bad) (FPBlock b edges _ test _ _) =
          let deny = Guards ok (insertAllInt bad edges)
           in case edges of
                [l, r] ->
                  if l /= r && test && IS.member b reached && keep b
                    then
                      let mark acc v sibling = case acc of
                            Guards yes no -> if IS.member sibling viable then Guards (IS.insert v yes) no else Guards yes (IS.insert v no)
                       in mark (mark (Guards ok bad) l r) r l
                    else deny
                _ -> deny
     in if IS.null boxes
          then IS.empty
          else case L.foldlStrict edge (Guards IS.empty (IS.singleton first)) blocks of
            (Guards ok bad) -> IS.intersection boxes (IS.difference ok bad)

-- Dense and sparse scans keep exact use counts for single-use rewrites.
-- Only rescore the allocation order. A block reached exclusively through
-- a cold site stays cold, while a hot rejoin is reached without that site.
fpPriorities :: IntSet -> [FPBlock] -> Ordered -> Ordered
fpPriorities guarded blocks order@(Ordered lo hi entries) = case blocks of
  [] -> order
  FPBlock first _ _ _ _ _ : _ ->
    let cold (FPBlock b _ _ _ calls _) = L.any (coldFPSite guarded b) calls
        graph = IM.fromList (L.map (\blk@(FPBlock b edges _ _ _ _) -> (b, if cold blk then [] else edges)) blocks)
        hot = reachable graph [first]
        readOne counts v =
          let next = IM.findWithDefault 0 v counts + 1
           in seq next (IM.insert v next counts)
        tally counts blk@(FPBlock b _ _ _ _ reads) =
          if cold blk || L.not (IS.member b hot) then L.foldlStrict readOne counts reads else counts
        uses = L.foldlStrict tally IM.empty blocks
        weight (Entry v (Interval start end fp count hints)) =
          let warm = L.max 0 (count - IM.findWithDefault 0 v uses)
              score = L.min 1073741823 (count + warm * 7)
           in Entry v (Interval start end fp score hints)
     in if IM.null uses then order else Ordered lo hi (L.map weight entries)

-- A copy summary is present only for [Parallel, unconditional jump].
data LoopBlock = LoopBlock !Int [Int] (Maybe IntSet) [([Int], [Int])]

-- A single backedge ending in a parallel copy writes the *next*
-- iteration's parameters. Do not keep the old FP values live up to
-- that write. All other edges must go forward. Every FP destination
-- is also defined by the entry copy, so they already conflict with
-- one another and with everything live into the header. Copy sources
-- die before the writes (including cycles, resolved by LowerMoves).
-- Keep the original ranges for liveness, stack maps and single uses.
loopFPOrder :: [LoopBlock] -> Ordered -> Ordered
loopFPOrder blocks original@(Ordered lo hi entries) = case blocks of
  LoopBlock entry [dest] (Just inputs) _ : LoopBlock header _ _ _ : _ ->
    let find seen found rest = case rest of
          [] -> found
          LoopBlock b edges copies _ : more ->
            let reached = IS.insert b seen
             in seq
                  reached
                  ( if L.any (\e -> IS.member e reached) edges
                      then case (found, copies, edges) of
                        (Nothing, Just ds, [e]) ->
                          if e == header && L.not (IS.null ds) && IS.isSubsetOf ds inputs
                            then find reached (Just (b, ds)) more
                            else Nothing
                        _ -> Nothing
                      else find reached found more
                  )
        shorten latch ds =
          let mark pos acc v = if IS.member v ds then IM.insert v pos acc else acc
              step skip (LoopEnds pos ends) (reads, writes) =
                let a = L.foldlStrict (mark pos) ends reads
                 in LoopEnds (pos + 2) (if skip then a else L.foldlStrict (mark (pos + 1)) a writes)
              block (LoopEnds pos ends) (LoopBlock b _ _ body) = L.foldlStrict (step (b == latch)) (LoopEnds (pos + 1) ends) body
              LoopEnds _ lastUse = L.foldlStrict block (LoopEnds 0 IM.empty) blocks
              trim e@(Entry v (Interval start end fp count hints)) =
                if fp && start == 2
                  then case IM.lookup v lastUse of
                    Just final -> if final > start && final < end then Entry v (Interval start final fp count hints) else e
                    _ -> e
                  else e
           in Ordered lo hi (L.map trim entries)
     in if entry == header || dest /= header || IS.null inputs
          then original
          else case find IS.empty Nothing blocks of
            Just (b, ds) -> shorten b ds
            _ -> original
  _ -> original

data LoopEnds = LoopEnds !Int !(IntMap Int)

-- Independent verifier shared by the two machine checkers. Consume
-- each saved bit exactly once, and check *all* receive destinations,
-- including dead results and destinations of redirected parallel copies.
checkFPSite :: Registers Home -> Int -> Int -> IntSet -> [Int] -> Either String ()
checkFPSite homes saved mask through outputs =
  let live bits v = case lookupReg v homes of
        Just (FP n) ->
          if andInt saved (bit n) /= 0
            then Right bits
            else
              if andInt bits (bit n) == 0
                then Left "call would destroy live FP value"
                else Right (without bits (bit n))
        _ -> Right bits
      clash v = case lookupReg v homes of
        Just (FP n) -> andInt mask (bit n) /= 0
        _ -> False
   in case L.foldEither live mask (IS.toList through) of
        Left err -> Left err
        Right leftover ->
          if leftover /= 0
            then Left "extra FP register in call save mask"
            else
              if L.any clash outputs
                then Left "FP restore would clobber call result"
                else Right ()

-- The input pairs each original call with its actual receive destinations.
-- A missing block in the sparse mask table means zero for *every* site.
data FPSeen = FPSeen !Int !Int !IntSet

checkNormalFP :: Registers Home -> FPSaves -> IntSet -> IntMap [IntSet] -> IntSet -> [(Int, [(String, [Int])])] -> Either String ()
checkNormalFP homes (FPSaves _ saved masks) across lives guarded blocks =
  let check (FPSeen n k seen) (b, calls) =
        let present = IM.member b masks
            go xs sets ms visited = case (xs, sets) of
              ([], []) -> if L.null ms then Right (FPSeen (if present then n + 1 else n) (if L.null calls then k else k + 1) visited) else Left "extra FP call mask"
              ((name, results) : rest, through : more) ->
                let next m tailMasks =
                      if m /= 0 && L.not (coldFPSite guarded b name)
                        then Left "volatile FP save at hot call"
                        else case checkFPSite homes saved m through results of
                          Left err -> Left err
                          Right () -> let nextSeen = IS.union through visited in seq nextSeen (go rest more tailMasks nextSeen)
                 in case ms of
                      [] -> if present then Left "missing FP call mask" else next 0 []
                      m : rem -> next m rem
              _ -> Left "call-site liveness mismatch"
         in if present && L.null calls
              then Left "FP saves in call-free block"
              else go calls (IM.findWithDefault [] b lives) (IM.findWithDefault [] b masks) seen
   in case L.foldEither check (FPSeen 0 0 IS.empty) blocks of
        Left err -> Left err
        Right (FPSeen n k seen) ->
          if n /= IM.size masks || k /= IM.size lives || L.not (IS.isSubsetOf across seen && IS.isSubsetOf seen across)
            then Left "call-site FP audit disagrees with CFG"
            else Right ()

data DeferKind = NoDefer | DeferSingle !Int | DeferMulti

-- Lightweight CFG-only block header for the single-call forward-DAG fast path
-- so single-call candidates never scan instruction bodies a second time.
data DeferEdge = DeferEdge !Int [Int]

-- Monomorphic per-block summary built by each ISA backend via direct strict
-- scalar recursion (zero per-instruction state allocation) only for multi-call
-- or cyclic/out-of-order fallback candidates.
-- Fields: label, callCount, hasExit, allCold, allColdOrBump, endsWithBump,
--         bumpYes, bumpNo, successors.
data DeferBlock = DeferBlock !Int !Int !Bool !Bool !Bool !Bool !Int !Int [Int]

data DedupSuccs = DedupSuccs [Int] !Int

dedupSuccs :: [Int] -> DedupSuccs
dedupSuccs succs = case succs of
  [] -> DedupSuccs [] 0
  [a] -> DedupSuccs [a] 1
  [a, b] -> if a == b then DedupSuccs [a] 1 else DedupSuccs [a, b] 2
  _ ->
    let step (seen, rev, count) s =
          if IS.member s seen
            then (seen, rev, count)
            else
              let nextSeen = IS.insert s seen
                  nextRev = s : rev
                  nextCount = count + 1
               in seq nextSeen (seq nextRev (seq nextCount (nextSeen, nextRev, nextCount)))
     in case L.foldlStrict step (IS.empty, [], 0) succs of
          (_, rev, count) -> DedupSuccs (L.reverse rev) count

data DeferCfg
  = DeferCfg
      !Int
      !(IntMap [Int])
      !(IntMap Int)
      !(IntMap [Int])
      !IntSet
      !IntSet
      !IntSet
      !IntSet
      !Int
      !Int
      !Bool

data TarjanFrame = TarjanFrame !Int !Int [Int]

data TarjanState = TarjanState !Int !(IntMap Int) !(IntMap Int) !IntSet [Int] !IntSet

data TarjanResult = TarjanResult !Int !IntSet

-- Strictly iterative Tarjan SCC from `first`. Marks every node belonging to a
-- multi-node SCC or possessing a self-loop, and counts reachable nodes.
tarjanCyclic :: Int -> IntMap [Int] -> TarjanResult
tarjanCyclic first succMap =
  let popScc root members count onStack sccStack cyclic =
        seq
          count
          ( case sccStack of
              [] -> (onStack, [], cyclic)
              x : xs ->
                let nextOn = IS.delete x onStack
                    nextMembers = x : members
                    nextCount = count + 1
                 in seq
                      nextOn
                      ( seq
                          nextMembers
                          ( if x == root
                              then
                                let nextCyclic =
                                      if nextCount >= 2
                                        then L.foldlStrict (\s m -> let s' = IS.insert m s in seq s' s') cyclic nextMembers
                                        else cyclic
                                 in seq nextCyclic (nextOn, xs, nextCyclic)
                              else popScc root nextMembers nextCount nextOn xs cyclic
                          )
                      )
          )
      go state@(TarjanState nextIdx idxMap lowMap onStack sccStack cyclic) stack = case stack of
        [] -> TarjanResult (IM.size idxMap) cyclic
        TarjanFrame v idxV rem : above -> case rem of
          [] ->
            let lowV = IM.findWithDefault idxV v lowMap
                (on1, scc1, cyc1) =
                  if lowV == idxV
                    then popScc v [] 0 onStack sccStack cyclic
                    else (onStack, sccStack, cyclic)
                low1 = case above of
                  [] -> lowMap
                  TarjanFrame p idxP _ : _ ->
                    let lowP = IM.findWithDefault idxP p lowMap
                        best = L.min lowP lowV
                     in seq best (IM.insert p best lowMap)
             in seq low1 (seq on1 (seq scc1 (seq cyc1 (go (TarjanState nextIdx idxMap low1 on1 scc1 cyc1) above))))
          w : more ->
            let stay = TarjanFrame v idxV more : above
             in if w == v
                  then
                    let cyc1 = IS.insert v cyclic
                     in seq cyc1 (go (TarjanState nextIdx idxMap lowMap onStack sccStack cyc1) stay)
                  else case IM.lookup w idxMap of
                    Nothing ->
                      let idxW = nextIdx
                          next1 = nextIdx + 1
                          idxMap1 = seq idxW (IM.insert w idxW idxMap)
                          lowMap1 = seq idxW (IM.insert w idxW lowMap)
                          on1 = IS.insert w onStack
                          scc1 = w : sccStack
                          wSuccs = IM.findWithDefault [] w succMap
                          pushed = TarjanFrame w idxW wSuccs : stay
                       in seq
                            idxMap1
                            ( seq
                                lowMap1
                                ( seq
                                    on1
                                    ( seq
                                        scc1
                                        (go (TarjanState next1 idxMap1 lowMap1 on1 scc1 cyclic) pushed)
                                    )
                                )
                            )
                    Just idxW ->
                      if IS.member w onStack
                        then
                          let lowV = IM.findWithDefault idxV v lowMap
                              best = L.min lowV idxW
                              lowMap1 = seq best (IM.insert v best lowMap)
                           in seq lowMap1 (go (TarjanState nextIdx idxMap lowMap1 onStack sccStack cyclic) stay)
                        else go state stay
      initIdx = IM.singleton first 0
      initLow = IM.singleton first 0
      initOn = IS.singleton first
      initStack = [TarjanFrame first 0 (IM.findWithDefault [] first succMap)]
   in go (TarjanState 1 initIdx initLow initOn [first] IS.empty) initStack

hasHotExit :: Int -> IntMap [Int] -> IntSet -> IntSet -> Bool
hasHotExit first succMap callBlocks exitBlocks =
  let go seen todo = case todo of
        [] -> False
        b : rest ->
          if IS.member b seen
            then go seen rest
            else
              let nextSeen = IS.insert b seen
               in seq
                    nextSeen
                    ( if IS.member b callBlocks
                        then go nextSeen rest
                        else
                          if IS.member b exitBlocks
                            then True
                            else
                              let nextTodo = L.foldlStrict (\xs s -> s : xs) rest (IM.findWithDefault [] b succMap)
                               in seq nextTodo (go nextSeen nextTodo)
                    )
   in go IS.empty [first]

addForwardSuccs :: IntSet -> Int -> IntSet -> [Int] -> Maybe IntSet
addForwardSuccs seen1 label reach succs =
  seq
    reach
    ( case succs of
        [] -> Just reach
        s : more ->
          if s == label || IS.member s seen1
            then Nothing
            else
              let reach1 = IS.insert s reach
               in seq reach1 (addForwardSuccs seen1 label reach1 more)
    )

insertAllInt :: IntSet -> [Int] -> IntSet
insertAllInt set xs =
  seq
    set
    ( case xs of
        [] -> set
        x : more ->
          let set1 = IS.insert x set
           in seq set1 (insertAllInt set1 more)
    )

-- Single-call forward-DAG fast path: inspects only block labels and successors.
-- Returns Nothing if the CFG has a backedge, duplicate label, or unreachable
-- block so the caller can build full DeferBlock summaries for analyzeDeferSlow.
analyzeDeferSingleDag :: Int -> Int -> [DeferEdge] -> Maybe DeferKind
analyzeDeferSingleDag first preSingle edges = go IS.empty (IS.singleton first) edges
  where
    go seen reach rem =
      seq
        seen
        ( seq
            reach
            ( case rem of
                [] ->
                  if IS.size seen == IS.size reach
                    then Just (DeferSingle preSingle)
                    else Nothing
                DeferEdge label succs : more ->
                  if IS.member label seen || L.not (IS.member label reach)
                    then Nothing
                    else
                      let seen1 = IS.insert label seen
                       in seq
                            seen1
                            ( case addForwardSuccs seen1 label reach succs of
                                Nothing -> Nothing
                                Just reach1 -> go seen1 reach1 more
                            )
            )
        )

-- Full cyclic / out-of-order CFG fallback with iterative Tarjan SCC.
analyzeDeferSlow :: Int -> [DeferBlock] -> DeferKind
analyzeDeferSlow first blocks =
  let scanBlock
        cfg@(DeferCfg count succMap distMap preds callBlocks exitBlocks bumpNo nonBumpNo totalCalls singleSite invalid)
        (DeferBlock label bCalls hasExit _ _ endsWithBump by bn succs) =
          if invalid
            then cfg
            else
              let nextCalls = totalCalls + bCalls
                  nextInvalid = nextCalls > 24 || IM.member label succMap
               in if nextInvalid
                    then DeferCfg (count + 1) succMap distMap preds callBlocks exitBlocks bumpNo nonBumpNo nextCalls singleSite True
                    else case dedupSuccs succs of
                      DedupSuccs uniqSuccs distCnt ->
                        let succMap1 = seq uniqSuccs (IM.insert label uniqSuccs succMap)
                            distMap1 = seq distCnt (IM.insert label distCnt distMap)
                            addPred m t =
                              let prev = IM.findWithDefault [] t m
                                  ps = label : prev
                               in seq prev (seq ps (IM.insert t ps m))
                            preds1 = L.foldlStrict addPred preds uniqSuccs
                            callBlocks1 = if bCalls > 0 then IS.insert label callBlocks else callBlocks
                            exitBlocks1 = if hasExit then IS.insert label exitBlocks else exitBlocks
                            nextSingle = if bCalls > 0 && totalCalls == 0 then label else singleSite
                            (bumpNo1, nonBumpNo1) = case (endsWithBump, succs) of
                              (True, [a, b]) ->
                                if by == a && bn == b && by /= bn
                                  then (IS.insert bn bumpNo, IS.insert by nonBumpNo)
                                  else (bumpNo, insertAllInt nonBumpNo uniqSuccs)
                              _ -> (bumpNo, insertAllInt nonBumpNo uniqSuccs)
                         in seq
                              succMap1
                              ( seq
                                  distMap1
                                  ( seq
                                      preds1
                                      ( seq
                                          callBlocks1
                                          ( seq
                                              exitBlocks1
                                              ( seq
                                                  bumpNo1
                                                  ( seq
                                                      nonBumpNo1
                                                      (DeferCfg (count + 1) succMap1 distMap1 preds1 callBlocks1 exitBlocks1 bumpNo1 nonBumpNo1 nextCalls nextSingle False)
                                                  )
                                              )
                                          )
                                      )
                                  )
                              )
      initCfg = DeferCfg 0 IM.empty IM.empty IM.empty IS.empty IS.empty IS.empty (IS.singleton first) 0 first False
   in case L.foldlStrict scanBlock initCfg blocks of
        DeferCfg blockCount succMap distMap preds callBlocks exitBlocks bumpNo nonBumpNo totalCalls singleSite invalid ->
          if invalid || totalCalls < 1 || totalCalls > 24 || IS.member first callBlocks
            then NoDefer
            else case tarjanCyclic first succMap of
              TarjanResult reachableCount cyclicBlocks ->
                if reachableCount /= blockCount
                  then NoDefer
                  else
                    if totalCalls == 1 && L.not (IS.member singleSite cyclicBlocks)
                      then DeferSingle singleSite
                      else
                        if L.not (hasHotExit first succMap callBlocks exitBlocks)
                          then NoDefer
                          else
                            let pureBumpNo = IS.difference bumpNo nonBumpNo
                                predBranches p = IM.findWithDefault 0 p distMap >= 2
                                checkCallBlock (DeferBlock label bCalls _ bAllCold bAllColdOrBump _ _ _ _) =
                                  if bCalls == 0
                                    then True
                                    else
                                      label
                                        /= first
                                        && (bAllCold || (IS.member label pureBumpNo && bAllColdOrBump))
                                        && (L.not (IS.member label cyclicBlocks) || L.all predBranches (IM.findWithDefault [] label preds))
                             in if L.all checkCallBlock blocks
                                  then if totalCalls == 1 then DeferSingle singleSite else DeferMulti
                                  else NoDefer

-- Multi-call forward-DAG fast path with automatic fallback to analyzeDeferSlow.
analyzeDeferMulti :: Int -> Bool -> [DeferBlock] -> DeferKind
analyzeDeferMulti first preAllCold blocks =
  let go seen reach hotReach bumpNo nonBumpNo bumpCalls foundExit rem = case rem of
        [] ->
          if IS.size seen /= IS.size reach
            then analyzeDeferSlow first blocks
            else
              if L.not foundExit
                then NoDefer
                else
                  if preAllCold || IS.isSubsetOf bumpCalls (IS.difference bumpNo nonBumpNo)
                    then DeferMulti
                    else NoDefer
        DeferBlock label bCalls hasExit bAllCold _ isBump by bn succs : more ->
          if IS.member label seen || L.not (IS.member label reach)
            then analyzeDeferSlow first blocks
            else
              let seen1 = IS.insert label seen
               in seq
                    seen1
                    ( case addForwardSuccs seen1 label reach succs of
                        Nothing -> analyzeDeferSlow first blocks
                        Just reach1 ->
                          let hasCall = bCalls > 0
                              needBump = hasCall && L.not bAllCold
                              isHot = IS.member label hotReach && L.not hasCall
                              foundExit1 = foundExit || (isHot && hasExit)
                              hotReach1 = if isHot && L.not foundExit1 then insertAllInt hotReach succs else hotReach
                              bumpCalls1 = if needBump then IS.insert label bumpCalls else bumpCalls
                           in seq
                                foundExit1
                                ( seq
                                    hotReach1
                                    ( seq
                                        bumpCalls1
                                        ( if preAllCold
                                            then go seen1 reach1 hotReach1 bumpNo nonBumpNo bumpCalls1 foundExit1 more
                                            else case (isBump, succs) of
                                              (True, [a, b]) ->
                                                if by == a && bn == b && by /= bn
                                                  then
                                                    let b1 = IS.insert bn bumpNo
                                                        nb1 = IS.insert by nonBumpNo
                                                     in seq b1 (seq nb1 (go seen1 reach1 hotReach1 b1 nb1 bumpCalls1 foundExit1 more))
                                                  else
                                                    let nb1 = insertAllInt nonBumpNo succs
                                                     in seq nb1 (go seen1 reach1 hotReach1 bumpNo nb1 bumpCalls1 foundExit1 more)
                                              _ ->
                                                let nb1 = insertAllInt nonBumpNo succs
                                                 in seq nb1 (go seen1 reach1 hotReach1 bumpNo nb1 bumpCalls1 foundExit1 more)
                                        )
                                    )
                                )
                    )
      initSingle = IS.singleton first
   in go IS.empty initSingle initSingle IS.empty initSingle IS.empty False blocks

-- Unified entry point operating on pre-built DeferBlocks (used by unit tests
-- and probes); ISA backends use analyzeDeferSingleDag directly for preCalls==1.
analyzeDefer :: Int -> Int -> Int -> Bool -> [DeferBlock] -> DeferKind
analyzeDefer first preCalls preSingle preAllCold blocks =
  if preCalls == 1
    then
      let goSingle seen reach rem = case rem of
            [] ->
              if IS.size seen == IS.size reach
                then DeferSingle preSingle
                else analyzeDeferSlow first blocks
            DeferBlock label _ _ _ _ _ _ _ succs : more ->
              if IS.member label seen || L.not (IS.member label reach)
                then analyzeDeferSlow first blocks
                else
                  let seen1 = IS.insert label seen
                   in seq
                        seen1
                        ( case addForwardSuccs seen1 label reach succs of
                            Nothing -> analyzeDeferSlow first blocks
                            Just reach1 -> goSingle seen1 reach1 more
                        )
       in goSingle IS.empty (IS.singleton first) blocks
    else analyzeDeferMulti first preAllCold blocks

-- Post-Alloc whole-block hot/cold layout classification. Completely separate
-- from pre-Alloc coldRuntimeCallees / bumpFallbackCallees above so pre-Alloc
-- shrink-wrapping behavior is never altered.
-- Cold runtime fallback families (bitmask) for guard-to-seed matching:
--   1 = Force, 2 = IntOp, 4 = StringOp, 8 = TagField, 16 = Other.
coldKindForce :: Int
coldKindForce = 1

coldKindInt :: Int
coldKindInt = 2

coldKindString :: Int
coldKindString = 4

coldKindTagField :: Int
coldKindTagField = 8

coldKindOther :: Int
coldKindOther = 16

layoutForceCallees :: Set String
layoutForceCallees = S.fromList compareString ["mlf.force.deferred", "mlf_force"]

layoutIntCallees :: Set String
layoutIntCallees =
  S.fromList
    compareString
    [ "mlf_add_int",
      "mlf_sub_int",
      "mlf_mul_int",
      "mlf_quot_int",
      "mlf_rem_int",
      "mlf_eq_int",
      "mlf_lt_int"
    ]

layoutStringCallees :: Set String
layoutStringCallees =
  S.fromList
    compareString
    [ "mlf_string_code_at",
      "mlf_string_length",
      "mlf_string_utf8_length"
    ]

layoutTagFieldCallees :: Set String
layoutTagFieldCallees = S.fromList compareString ["mlf_tag", "mlf_field"]

layoutOtherColdCallees :: Set String
layoutOtherColdCallees =
  S.fromList
    compareString
    [ "mlf_wb_slot_slow",
      "mlf_match_failure",
      "mlf_bounds_failure",
      "mlf.env.check",
      "mlf_env_set"
    ]

-- Only specialized unary/binary primitive opcodes (with inline fast paths in
-- Specialize / Helpers) count as cold guard fallbacks. Non-specialized calls
-- such as mlf_prim2(6, ...) (PConcatString) return 0 and are never sunk.
isColdPrim1Code :: Int -> Bool
isColdPrim1Code code =
  code == 97 || code == 98 || code == 113 || code == 114 || code == 115

coldPrim2Kind :: Int -> Int
coldPrim2Kind code =
  if code
    == 8
    || code
    == 9
    || code
    == 10
    || code
    == 11
    || code
    == 14
    || code
    == 15
    || code
    == 16
    || code
    == 45
    || code
    == 108
    || code
    == 109
    || code
    == 110
    || code
    == 111
    || code
    == 112
    || code
    == 128
    then coldKindInt
    else if code == 12 || code == 50 then coldKindString else 0

layoutColdCalleeKind :: String -> Maybe Int -> Int
layoutColdCalleeKind name firstLit =
  if eqString name "mlf_prim1"
    then case firstLit of
      Just c -> if isColdPrim1Code c then coldKindInt else 0
      Nothing -> 0
    else
      if eqString name "mlf_prim2"
        then case firstLit of
          Just c -> coldPrim2Kind c
          Nothing -> 0
        else
          if S.member compareString name layoutForceCallees
            then coldKindForce
            else
              if S.member compareString name layoutIntCallees
                then coldKindInt
                else
                  if S.member compareString name layoutStringCallees
                    then coldKindString
                    else
                      if S.member compareString name layoutTagFieldCallees
                        then coldKindTagField
                        else if S.member compareString name layoutOtherColdCallees then coldKindOther else 0

layoutBumpCallees :: Set String
layoutBumpCallees =
  S.fromList
    compareString
    [ "mlf.construct.1",
      "mlf.construct.2",
      "mlf.construct.3",
      "mlf.construct.4",
      "mlf.construct.5",
      "mlf.construct.6",
      "mlf.construct.7",
      "mlf.construct.wide",
      "mlf_constructor_new",
      "mlf_constructor1",
      "mlf_constructor2",
      "mlf.thunk.inline",
      "mlf.application.inline",
      "mlf.closure.inline",
      "mlf.closure.multi.inline",
      "mlf.allocate.thunk",
      "mlf.allocate.closure",
      "mlf.allocate.thunk.fill.1",
      "mlf.allocate.thunk.fill.2",
      "mlf.allocate.thunk.fill.3",
      "mlf.allocate.thunk.fill.4",
      "mlf.allocate.thunk.fill.5",
      "mlf.allocate.thunk.fill.6",
      "mlf.allocate.thunk.fill.7",
      "mlf.closure.capture.1",
      "mlf.closure.capture.2",
      "mlf.closure.capture.3",
      "mlf.closure.capture.4",
      "mlf.closure.capture.5",
      "mlf.closure.capture.6",
      "mlf.closure.capture.7"
    ]

isLayoutBumpCallee :: String -> Bool
isLayoutBumpCallee name = S.member compareString name layoutBumpCallees

-- Proven runtime guard-failure edge emitted by Specialize / Helpers:
--   GuardEdge targetLabel allowedColdKinds isOverflow testedRegs
-- When isOverflow is True (compiler-only LOverflow guards), operand provenance
-- is exempted (allowedColdKinds still must match). Otherwise testedRegs must be
-- non-empty and every entry is a non-negative LowIR virtual register ID whose
-- tested value survives unchanged to the block exit; a target cold seed must
-- match allowedColdKinds AND consume at least one surviving testedReg before
-- any local redefinition.
data GuardEdge = GuardEdge !Int !Int !Bool ![Int]

-- The scan forces both counters on entry. Keep the failure edge and
-- argument list lazy until the final summary, including on non-final bumps.
-- Fields: calls, ctrlCount, allCold, allColdOrBump, hasHotExit, isTrap,
--         bumpFail, coldKindMask, coldCallArgs, definedRegs.
data LayoutScan = LayoutScan !Int !Int Bool Bool Bool Bool (Maybe Int) Int [Int] IntSet

-- Per-block post-Alloc layout summary built by each ISA backend.
-- Fields: label, isTrap, callCount, allCold, allColdOrBump, hasHotExit,
--         bumpFail, guardFail, coldKindMask, coldCallArgs, definedRegs,
--         successors.
data LayoutBlock
  = LayoutBlock !Int !Bool !Int !Bool !Bool !Bool !(Maybe Int) !(Maybe GuardEdge) !Int ![Int] !IntSet [Int]

-- Retain raw edges for proving a guard or bump and unique edges for
-- the graph walks. Both views belong to the same block label.
data LayoutVertex = LayoutVertex !LayoutBlock ![Int]

data LayoutCfg = LayoutCfg !(IntMap LayoutVertex) !(IntMap [Int]) !Bool

-- Stable whole-block hot/cold reordering run strictly AFTER Alloc, Frame,
-- Defer and MachineVerify, directly before block emission.
-- Keeps the entry block first, preserves relative order within hot and cold
-- partitions, and only sinks provably cold acyclic seeds (traps, pure Bump.no
-- fallbacks, pure guard-failure cold runtime calls with matching callee kind
-- and surviving operand provenance) plus bounded acyclic strictly-failure-entered
-- cold islands (with surviving-value provenance through the island and full
-- island + reached-seed acyclicity) whose external exits are a subset of the
-- reached seeds' exits.
orderHotCold :: forall a. (a -> LayoutBlock) -> [a] -> [a]
orderHotCold summarize blocks = case blocks of
  [] -> blocks
  [_] -> blocks
  [_, _] -> blocks
  entryItem : restItems ->
    let entryBlk@(LayoutBlock entryLbl _ _ _ _ _ _ _ _ _ _ _) = summarize entryItem
        restSummaries = L.reverse (L.foldlStrict (\acc item -> let b = summarize item in seq b (b : acc)) [] restItems)
        allSummaries = entryBlk : restSummaries
        -- Only a trap can seed a cold region without a failure edge.
        -- These are necessary conditions. Keep the exact edge, provenance
        -- and cycle checks below for every possible candidate.
        maySeed (LayoutBlock _ trap calls cold coldBump hotExit _ _ kinds _ _ _) =
          L.not hotExit && ((trap && cold) || (calls > 0 && (coldBump || (cold && kinds /= 0))))
        hasMember t xs = L.any (\x -> x == t) xs
        hasTwoRawSuccs rs t = case rs of
          [a, b] -> a /= b && (a == t || b == t)
          _ -> False
        addPred m p t =
          let prev = IM.findWithDefault [] t m
              ps = p : prev
           in seq prev (seq ps (IM.insert t ps m))
        scanBlock (LayoutCfg vertices pMap invalid) blk@(LayoutBlock lbl _ _ _ _ _ _ _ _ _ _ rawSuccs) =
          if invalid || IM.member lbl vertices
            then LayoutCfg vertices pMap True
            else case dedupSuccs rawSuccs of
              DedupSuccs uniqSuccs _ ->
                let nodes = IM.insert lbl (LayoutVertex blk uniqSuccs) vertices
                    preds = L.foldlStrict (\m t -> addPred m lbl t) pMap uniqSuccs
                 in LayoutCfg nodes preds False
        hasTrap (LayoutBlock _ trap _ _ _ _ _ _ _ _ _ _) = trap
        hasFail (LayoutBlock _ _ _ _ _ _ bf gf _ _ _ _) = L.isJust bf || L.isJust gf
        graph =
          if L.any maySeed restSummaries && (L.any hasFail allSummaries || L.any hasTrap restSummaries)
            then L.foldlStrict scanBlock (LayoutCfg IM.empty IM.empty False) allSummaries
            else LayoutCfg IM.empty IM.empty True
     in case graph of
          LayoutCfg vertices pMap keepOrder ->
            if keepOrder
              then blocks
              else
                let blockAt label = case IM.lookup label vertices of
                      Just (LayoutVertex blk _) -> Just blk
                      Nothing -> Nothing
                    successors label = case IM.lookup label vertices of
                      Just (LayoutVertex _ out) -> out
                      Nothing -> []
                    seedMatchesKind allowed (LayoutBlock _ _ calls allCold _ _ _ _ sdKinds _ _ _) =
                      calls
                        > 0
                        && allCold
                        && sdKinds
                        /= 0
                        && andInt sdKinds allowed
                        == sdKinds
                    guardMatchesSeed allowed isOverflow testedRegs sd@(LayoutBlock _ _ _ _ _ _ _ _ _ sdArgs _ _) =
                      seedMatchesKind allowed sd
                        && ( isOverflow
                               || L.any (\r -> r >= 0 && hasMember r sdArgs) testedRegs
                           )
                    isBumpEdge p t = case blockAt p of
                      Nothing -> False
                      Just (LayoutBlock _ _ _ _ _ _ bf _ _ _ _ rawSuccs) ->
                        hasTwoRawSuccs rawSuccs t && (case bf of Just x -> x == t; Nothing -> False)
                    isAnyFailEdge p t = case blockAt p of
                      Nothing -> False
                      Just (LayoutBlock _ _ _ _ _ _ bf gf _ _ _ rawSuccs) ->
                        hasTwoRawSuccs rawSuccs t
                          && ( (case bf of Just x -> x == t; Nothing -> False)
                                 || (case gf of Just (GuardEdge gt _ _ _) -> gt == t; Nothing -> False)
                             )
                    isMatchingFailEdgeForSeed p t sd = case blockAt p of
                      Nothing -> False
                      Just (LayoutBlock _ _ _ _ _ _ bf gf _ _ _ rawSuccs) ->
                        hasTwoRawSuccs rawSuccs t
                          && ( (case bf of Just x -> x == t; Nothing -> False)
                                 || ( case gf of
                                        Just (GuardEdge gt allowed isOverflow testedRegs) ->
                                          gt == t && guardMatchesSeed allowed isOverflow testedRegs sd
                                        Nothing -> False
                                    )
                             )
                    -- Each predecessor occurs once. Test its original
                    -- two-way branch instead of counting edges in two
                    -- additional maps for every function.
                    allIncomingBump lbl =
                      let ps = IM.findWithDefault [] lbl pMap
                       in L.not (L.null ps) && L.all (\p -> isBumpEdge p lbl) ps
                    allIncomingMatchingFail blk@(LayoutBlock lbl _ _ _ _ _ _ _ _ _ _ _) =
                      let ps = IM.findWithDefault [] lbl pMap
                       in L.not (L.null ps)
                            && L.all (\p -> p /= lbl && isMatchingFailEdgeForSeed p lbl blk) ps
                    addSeed acc blk@(LayoutBlock lbl isTrap calls allCold allColdBump hasHotExit _ _ coldKinds _ _ _) =
                      let succs = successors lbl
                          trapSeed = isTrap && L.null succs && allCold && L.not hasHotExit
                          bumpSeed = calls > 0 && allColdBump && L.not hasHotExit && allIncomingBump lbl
                          guardSeed = calls > 0 && allCold && coldKinds /= 0 && L.not hasHotExit && allIncomingMatchingFail blk
                       in if trapSeed || bumpSeed || guardSeed
                            then let next = IS.insert lbl acc in seq next next
                            else acc
                    rawSeeds = L.foldlStrict addSeed IS.empty restSummaries
                    -- Reject seed-only cycles (e.g. mutually-guarding cold seeds)
                    -- via Tarjan SCC on the seed-induced subgraph while retaining
                    -- all independent acyclic seeds.
                    seeds =
                      if IS.null rawSeeds
                        then IS.empty
                        else
                          let seedList = IS.toList rawSeeds
                           in case seedList of
                                [sd] ->
                                  if hasMember sd (successors sd)
                                    then IS.empty
                                    else rawSeeds
                                _ ->
                                  let minSeed = L.foldlStrict L.min 0 seedList
                                      superRoot = minSeed - 1
                                      addSeedSucc m sd =
                                        let filtered = L.filter (\t -> IS.member t rawSeeds) (successors sd)
                                         in seq filtered (IM.insert sd filtered m)
                                      seedSuccMap = IM.insert superRoot seedList (L.foldlStrict addSeedSucc IM.empty seedList)
                                   in case tarjanCyclic superRoot seedSuccMap of
                                        TarjanResult _ cyclicSeeds ->
                                          if IS.null cyclicSeeds
                                            then rawSeeds
                                            else
                                              L.foldlStrict
                                                (\acc sd -> if IS.member sd cyclicSeeds then acc else let next = IS.insert sd acc in seq next next)
                                                IS.empty
                                                seedList
                 in if IS.null seeds
                      then blocks
                      else
                        let -- Verify full candidate island (non-seed region U reached seeds)
                            -- has no internal cycle via Kahn in-degree peeling.
                            isAcyclic region =
                              let members = IS.toList region
                                  initDeg m v =
                                    let d = L.foldlStrict (\c p -> if IS.member p region then c + 1 else c) 0 (IM.findWithDefault [] v pMap)
                                     in seq d (IM.insert v d m)
                                  degMap0 = L.foldlStrict initDeg IM.empty members
                                  initQueue = L.foldlStrict (\q v -> if IM.findWithDefault 0 v degMap0 == 0 then v : q else q) [] members
                                  peel degMap popped queue =
                                    seq
                                      popped
                                      ( case queue of
                                          [] -> popped == IS.size region
                                          v : restQ ->
                                            let stepSucc (dm, q) s =
                                                  if IS.member s region
                                                    then
                                                      let d1 = IM.findWithDefault 0 s dm - 1
                                                          dm1 = seq d1 (IM.insert s d1 dm)
                                                          q1 = if d1 == 0 then s : q else q
                                                       in seq dm1 (seq q1 (dm1, q1))
                                                    else (dm, q)
                                             in case L.foldlStrict stepSucc (degMap, restQ) (successors v) of
                                                  (dm1, q1) -> peel dm1 (popped + 1) q1
                                      )
                               in peel degMap0 0 initQueue
                            canJoin region u =
                              if u == entryLbl || IS.member u seeds || IS.member u region || IS.size region >= 12
                                then False
                                else case blockAt u of
                                  Nothing -> False
                                  Just (LayoutBlock _ isTrap calls _ _ hasHotExit _ _ _ _ _ _) ->
                                    if calls /= 0 || hasHotExit || isTrap
                                      then False
                                      else
                                        let ps = IM.findWithDefault [] u pMap
                                         in L.not (L.null ps)
                                              && L.all (\p -> IS.member p region || (L.not (IS.member p seeds) && isAnyFailEdge p u)) ps
                            growRegion rounds region =
                              seq
                                rounds
                                ( if rounds <= 0 || IS.size region >= 12
                                    then region
                                    else
                                      let addFrom acc v =
                                            L.foldlStrict
                                              (\r s -> if canJoin r s then let r1 = IS.insert s r in seq r1 r1 else r)
                                              acc
                                              (successors v)
                                          next = L.foldlStrict addFrom region (IS.toList region)
                                       in if IS.size next == IS.size region
                                            then region
                                            else growRegion (rounds - 1) next
                                )
                            closeSeeds seen queue = case queue of
                              [] -> seen
                              sd : restQ ->
                                let step (sSet, q) t =
                                      if IS.member t seeds && L.not (IS.member t sSet)
                                        then let s1 = IS.insert t sSet in seq s1 (s1, t : q)
                                        else (sSet, q)
                                 in case L.foldlStrict step (seen, restQ) (successors sd) of
                                      (s1, q1) -> closeSeeds s1 q1
                            validRegion region =
                              let members = IS.toList region
                                  collect (rSeeds, eExits) v =
                                    L.foldlStrict
                                      ( \(rs, ee) s ->
                                          if IS.member s region
                                            then (rs, ee)
                                            else
                                              if IS.member s seeds
                                                then let rs1 = IS.insert s rs in seq rs1 (rs1, ee)
                                                else let ee1 = IS.insert s ee in seq ee1 (rs, ee1)
                                      )
                                      (rSeeds, eExits)
                                      (successors v)
                                  (reachedSeeds, extExits) = L.foldlStrict collect (IS.empty, IS.empty) members
                                  fullSeeds = closeSeeds reachedSeeds (IS.toList reachedSeeds)
                                  fullIsland = IS.union region fullSeeds
                                  (seedReenters, seedExits) =
                                    L.foldlStrict
                                      ( \(re, acc) sd ->
                                          L.foldlStrict
                                            ( \(re1, s) t ->
                                                if IS.member t region
                                                  then (True, s)
                                                  else
                                                    if IS.member t fullSeeds
                                                      then (re1, s)
                                                      else let s1 = IS.insert t s in seq s1 (re1, s1)
                                            )
                                            (re, acc)
                                            (successors sd)
                                      )
                                      (False, IS.empty)
                                      (IS.toList fullSeeds)
                                  reachesSeedForReg start allowed reg =
                                    let go seen queue = case queue of
                                          [] -> False
                                          w : restQ ->
                                            if IS.member w seen
                                              then go seen restQ
                                              else
                                                let seen1 = IS.insert w seen
                                                 in seq
                                                      seen1
                                                      ( case blockAt w of
                                                          Nothing -> go seen1 restQ
                                                          Just (LayoutBlock _ _ _ _ _ _ _ _ _ _ wDefs _) ->
                                                            if IS.member reg wDefs
                                                              then go seen1 restQ
                                                              else
                                                                let succs = successors w
                                                                    hitSeed s =
                                                                      IS.member s reachedSeeds
                                                                        && ( case blockAt s of
                                                                               Just sb@(LayoutBlock _ _ _ _ _ _ _ _ _ sdArgs _ _) ->
                                                                                 seedMatchesKind allowed sb && hasMember reg sdArgs
                                                                               Nothing -> False
                                                                           )
                                                                 in if L.any hitSeed succs
                                                                      then True
                                                                      else
                                                                        let nextQ =
                                                                              L.foldlStrict
                                                                                (\q s -> if IS.member s region && L.not (IS.member s seen1) then s : q else q)
                                                                                restQ
                                                                                succs
                                                                         in go seen1 nextQ
                                                      )
                                     in reg >= 0 && go IS.empty [start]
                                  reachesSeedOverflow start allowed =
                                    let go seen queue = case queue of
                                          [] -> False
                                          w : restQ ->
                                            if IS.member w seen
                                              then go seen restQ
                                              else
                                                let seen1 = IS.insert w seen
                                                    succs = successors w
                                                    hitSeed s =
                                                      IS.member s reachedSeeds
                                                        && ( case blockAt s of
                                                               Just sb -> seedMatchesKind allowed sb
                                                               Nothing -> False
                                                           )
                                                 in seq
                                                      seen1
                                                      ( if L.any hitSeed succs
                                                          then True
                                                          else
                                                            let nextQ =
                                                                  L.foldlStrict
                                                                    (\q s -> if IS.member s region && L.not (IS.member s seen1) then s : q else q)
                                                                    restQ
                                                                    succs
                                                             in go seen1 nextQ
                                                      )
                                     in go IS.empty [start]
                                  extGuardProven p u = case blockAt p of
                                    Just (LayoutBlock _ _ _ _ _ _ _ (Just (GuardEdge gt allowed isOverflow testedRegs)) _ _ _ rawSuccs) ->
                                      gt
                                        == u
                                        && hasTwoRawSuccs rawSuccs u
                                        && ( if isOverflow
                                               then reachesSeedOverflow u allowed
                                               else L.any (\r -> reachesSeedForReg u allowed r) testedRegs
                                           )
                                    _ -> False
                                  extPredsProven =
                                    L.all
                                      ( \u ->
                                          L.all
                                            ( \p ->
                                                IS.member p region
                                                  || ( L.not (IS.member p seeds)
                                                         && (isBumpEdge p u || extGuardProven p u)
                                                     )
                                            )
                                            (IM.findWithDefault [] u pMap)
                                      )
                                      members
                               in L.not (IS.null reachedSeeds)
                                    && L.not seedReenters
                                    && extPredsProven
                                    && IS.size extExits
                                    <= 2
                                    && IS.isSubsetOf extExits seedExits
                                    && isAcyclic fullIsland
                            expandRoot coldAcc (LayoutBlock lbl isTrap calls _ _ hasHotExit _ _ _ _ _ _) =
                              if IS.member lbl coldAcc || calls /= 0 || hasHotExit || isTrap
                                then coldAcc
                                else
                                  let ps = IM.findWithDefault [] lbl pMap
                                      entryOk = L.not (L.null ps) && L.all (\p -> L.not (IS.member p seeds) && isAnyFailEdge p lbl) ps
                                   in if L.not entryOk
                                        then coldAcc
                                        else
                                          let region = growRegion 6 (IS.singleton lbl)
                                           in if validRegion region
                                                then let merged = IS.union coldAcc region in seq merged merged
                                                else coldAcc
                            coldSet = L.foldlStrict expandRoot seeds restSummaries
                            partition revHot revCold items sums =
                              seq
                                revHot
                                ( seq
                                    revCold
                                    ( case (items, sums) of
                                        (item : moreItems, LayoutBlock lbl _ _ _ _ _ _ _ _ _ _ _ : moreSums) ->
                                          if IS.member lbl coldSet
                                            then partition revHot (item : revCold) moreItems moreSums
                                            else partition (item : revHot) revCold moreItems moreSums
                                        _ -> entryItem : L.append (L.reverse revHot) (L.reverse revCold)
                                    )
                                )
                         in if IS.null coldSet
                              then blocks
                              else partition [] [] restItems restSummaries
