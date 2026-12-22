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
  )
where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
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
