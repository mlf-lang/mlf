-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Case where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM.Build as ABI
import qualified Bootstrap.Map as M
import Bootstrap.Native.Builder
import Bootstrap.Native.LowIR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- The scrutinee is in WHNF. The checked constructor descriptor and the
-- selected tag fix the arity. A wide object carries the count in its first
-- payload word. No field is forced by this load.
fieldOffset :: Int -> Int -> Int
fieldOffset arity index = 8 * index + (if arity <= 255 then 0 else 8)

heapTag :: forall s. LowValue -> Build s LowValue
heapTag value = do
  header <- load LI64 value (0 - 8)
  binary LI64 LLShr header (LImm 16)

-- Two proven alternatives can be distinguished by any bit on which
-- their tags differ. Include the physical tag displacement in the mask,
-- avoiding both the shift and construction of a large tag constant.
testPair :: forall s. LowValue -> Int -> (Int, Int) -> (Int, Int) -> Build s ()
testPair raw displacement (a, first) (b, second) = do
  let different = xorInt a b
      bit = andInt different (0 - different)
  masked <- binary LI64 LAnd raw (LImm (shiftLInt bit displacement))
  hit <- compareValue LI64 LNe masked (LImm 0)
  if andInt a bit == 0 then branch hit second first else branch hit first second

select :: forall s. LowValue -> Int -> [(Int, Int)] -> Build s ()
select key fallback arms = case arms of
  [] -> jump fallback []
  [(tag, yes)] -> do
    hit <- compareValue LI64 LEq key (LImm tag)
    branch hit yes fallback
  _ -> close (LSwitch LI64 key (L.map (\(n, i) -> (n, edge i)) arms) (edge fallback))

-- AArch64 can compare against a 12-bit immediate. For a closed family a
-- single mask can replace several full-width constant materializations,
-- provided every tag, including the implicit last arm, remains distinct.
selectComplete :: forall s. LowValue -> (Int, Int) -> [(Int, Int)] -> Build s ()
selectComplete key (first, other) rest = case rest of
  _ : _ : _ ->
    let small = L.map (\(n, i) -> (andInt n 4095, i)) rest
        keys = IS.fromList (andInt first 4095 : L.map L.fst small)
     in if L.any (\(n, _) -> n > 4095) rest && IS.size keys == 1 + L.length rest
          then do
            clipped <- binary LI64 LAnd key (LImm 4095)
            select clipped other small
          else select key other rest
  _ -> select key other rest

-- Use a real arm for the last destination only when a single, complete
-- declared family accounts for every tag. Retain explicit defaults (they
-- may be the sole predecessor of an outer join). Unknown and mixed
-- families use the runtime's checked tag operation.
dispatch :: forall s. Map Int (Int, Int, ABI.CaseDispatch) -> LowValue -> Bool -> Int -> [(Int, Int)] -> Build s Bool
dispatch layouts value hasDefault fallback arms =
  let generic = do
        tag <- call LI64 (LSymbol "mlf_tag") [(LGc, value)]
        select tag fallback arms
        result True
      target n = L.fromMaybe fallback (L.lookup eqInt n arms)
      immediate n = n * 8 + 4
      -- In these plans exactly one constructor is immediate (low 100).
      -- Every other member is a WHNF at an aligned heap address plus 8.
      isEmpty = do
        bits <- cast LGc LI64 value
        flag <- binary LI64 LAnd bits (LImm 4)
        compareValue LI64 LNe flag (LImm 0)
   in case arms of
        [] -> failure "empty native case dispatch"
        (tag, _) : rest -> case M.lookup L.compareInt tag layouts of
          Nothing -> generic
          Just (owner, width, plan) ->
            let member (n, _) = case M.lookup L.compareInt n layouts of
                  Just (other, _, _) -> owner == other
                  Nothing -> False
                count = L.length arms
                distinct = S.size (S.fromList L.compareInt (L.map L.fst arms))
                complete = count == width
                heap choices = case choices of
                  [a, b] ->
                    if complete
                      then do
                        raw <- load LI64 value (0 - 8)
                        testPair raw 16 a b
                      else ordinary choices
                  _ -> ordinary choices
                ordinary choices = do
                  key <- heapTag value
                  switch key choices
                switch key choices = case choices of
                  first : more -> if complete then selectComplete key first more else select key fallback choices
                  [] -> failure "empty native case switch"
             in if count /= distinct || count > width || complete == hasDefault || L.not (L.all member rest)
                  then generic
                  else do
                    case plan of
                      ABI.SingleCase -> jump (target tag) []
                      ABI.HeapCases -> heap arms
                      ABI.ImmediateCases -> do
                        bits <- cast LGc LI64 value
                        let other = switch bits (L.map (\(n, dest) -> (immediate n, dest)) arms)
                        case arms of
                          [a, b] -> if complete then testPair bits 3 a b else other
                          _ -> other
                      ABI.BinaryCase zero boxed -> do
                        empty <- isEmpty
                        branch empty (target zero) (target boxed)
                      ABI.NullaryAndHeap zero -> do
                        empty <- isEmpty
                        case L.filter (\(n, _) -> n /= zero) arms of
                          [] -> branch empty (target zero) fallback
                          boxed -> do
                            onHeap <- label
                            branch empty (target zero) onHeap
                            begin onHeap []
                            heap boxed
                    result (L.not complete)

-- Unit-level closed-family dispatch plans built from (tags, families).
-- Proves full family closure, unique unambiguous tag ownership, valid
-- nullary (< 2^60) and heap (< 2^47) ranges, and collision-free 12-bit
-- shift s in [0..36] across ALL members of each side (including omitted
-- arms and implicit last arms).
data KeyShift
  = ShiftFull
  | ShiftMask !Int

data FamilyKind
  = PlanSingle !Int
  | PlanHeap !KeyShift
  | PlanImmediate !KeyShift
  | PlanBinary !Int !Int
  | PlanNullaryAndHeap !Int !KeyShift
  | PlanMixed !KeyShift !KeyShift !IntSet !IntSet

data FamilyPlan = FamilyPlan !Int !Int !FamilyKind

data CasePlans = CasePlans !(IntMap FamilyPlan)

emptyPlans :: CasePlans
emptyPlans = CasePlans IM.empty

data GroupAcc = GroupAcc !Int !Int !Bool [String]

data TreeWork = TreeWork !Bool !Int !Int [(Int, Int)]

mapStrict :: forall a b. (a -> b) -> [a] -> [b]
mapStrict f xs =
  L.reverse (L.foldlStrict (\acc x -> let y = f x in seq y (y : acc)) [] xs)

-- Verify that every tag in the closed side maps to a distinct 12-bit key
-- under (tag >>> s) & 4095. Searches s in [0..36] strictly; returns ShiftFull
-- when all tags already fit rawMax, side size > 4096, or no shift separates.
findKeyShift :: Int -> [Int] -> KeyShift
findKeyShift rawMax tags =
  let checkFits remaining = case remaining of
        [] -> True
        t : more -> if t <= rawMax then checkFits more else False
      distinctAt s seen remaining =
        seq
          seen
          ( case remaining of
              [] -> True
              t : more ->
                let k = andInt (unsignedShiftRInt t s) 4095
                 in if IS.member k seen
                      then False
                      else let next = IS.insert k seen in seq next (distinctAt s next more)
          )
      search s =
        seq
          s
          ( if s > 36
              then ShiftFull
              else if distinctAt s IS.empty tags then ShiftMask s else search (s + 1)
          )
   in if L.null tags || L.length tags > 4096 || checkFits tags
        then ShiftFull
        else search 0

buildCasePlans :: Map String (Int, Int) -> Map String (Int, Int) -> CasePlans
buildCasePlans tags families =
  let tagCounts =
        M.foldlWithKeyStrict
          (\acc _ (tag, _) -> let next = IM.insertWith (\a b -> a + b) tag 1 acc in seq next next)
          IM.empty
          tags
      addFamily acc ctorName (fid, fsize) =
        let next = case IM.lookup fid acc of
              Nothing -> GroupAcc fsize 1 (fsize > 0) [ctorName]
              Just (GroupAcc expSize cnt ok names) ->
                GroupAcc expSize (cnt + 1) (ok && fsize == expSize && fsize > 0) (ctorName : names)
         in seq next (IM.insert fid next acc)
      groups = M.foldlWithKeyStrict addFamily IM.empty families
      collectMembers revNull revHeap seen remaining =
        seq
          seen
          ( case remaining of
              [] -> Just (L.reverse revNull, L.reverse revHeap, IS.size seen)
              ctorName : more -> case M.lookup compareString ctorName tags of
                Nothing -> Nothing
                Just (tag, arity) ->
                  let unique = IM.findWithDefault 0 tag tagCounts == 1
                      inRange =
                        tag
                          >= 0
                          && arity
                          >= 0
                          && (if arity == 0 then tag < 1152921504606846976 else tag < 140737488355328)
                   in if L.not unique || L.not inRange || IS.member tag seen
                        then Nothing
                        else
                          let seen1 = IS.insert tag seen
                           in seq
                                seen1
                                ( if arity == 0
                                    then collectMembers (tag : revNull) revHeap seen1 more
                                    else collectMembers revNull (tag : revHeap) seen1 more
                                )
          )
      addPlan acc fid (GroupAcc fsize cnt ok names) =
        if L.not ok || fsize <= 0 || cnt /= fsize
          then acc
          else case collectMembers [] [] IS.empty names of
            Nothing -> acc
            Just (nullTags, heapTags, totalDistinct) ->
              if totalDistinct /= fsize
                then acc
                else
                  let kind = case (nullTags, heapTags) of
                        ([only], []) -> PlanSingle only
                        ([], [only]) -> PlanSingle only
                        ([], _) -> PlanHeap (findKeyShift 4095 heapTags)
                        (_, []) -> PlanImmediate (findKeyShift 511 nullTags)
                        ([z], [b]) -> PlanBinary z b
                        ([z], _) -> PlanNullaryAndHeap z (findKeyShift 4095 heapTags)
                        _ -> PlanMixed (findKeyShift 511 nullTags) (findKeyShift 4095 heapTags) (IS.fromList nullTags) (IS.fromList heapTags)
                      plan = FamilyPlan fid fsize kind
                      insertTag m t = let m1 = IM.insert t plan m in seq m1 m1
                   in L.foldlStrict insertTag (L.foldlStrict insertTag acc nullTags) heapTags
   in CasePlans (L.foldlStrict (\acc (fid, grp) -> addPlan acc fid grp) IM.empty (IM.toList groups))

-- Bottom-up iterative merge sort ordered by unsigned 64-bit key (O(n log n)
-- time, O(1) native stack).
sortUnsignedArms :: [(Int, Int)] -> [(Int, Int)]
sortUnsignedArms arms =
  let merge rev xs ys =
        seq
          rev
          ( case (xs, ys) of
              ([], _) -> L.foldlStrict (\acc y -> y : acc) ys rev
              (_, []) -> L.foldlStrict (\acc x -> x : acc) xs rev
              (x@(kx, _) : xr, y@(ky, _) : yr) ->
                if unsignedLtInt ky kx
                  then merge (y : rev) xs yr
                  else merge (x : rev) xr ys
          )
      mergePairs rev runs =
        seq
          rev
          ( case runs of
              [] -> L.reverse rev
              [r] -> L.reverse (r : rev)
              a : b : more ->
                let ab = merge [] a b
                 in seq ab (mergePairs (ab : rev) more)
          )
      runAll runs = case runs of
        [] -> []
        [only] -> only
        _ -> runAll (mergePairs [] runs)
   in runAll (mapStrict (\x -> [x]) arms)

splitAtStrict :: Int -> [(Int, Int)] -> ([(Int, Int)], [(Int, Int)])
splitAtStrict count items = go count [] items
  where
    go n rev rem =
      seq
        n
        ( seq
            rev
            ( if n <= 0
                then (L.reverse rev, rem)
                else case rem of
                  [] -> (L.reverse rev, [])
                  x : xs -> go (n - 1) (x : rev) xs
            )
        )

splitInitLast :: [(Int, Int)] -> ([(Int, Int)], (Int, Int))
splitInitLast items = case items of
  [] -> panic "splitInitLast on empty list"
  first : more -> go [] first more
  where
    go rev prev rem =
      seq
        rev
        ( case rem of
            [] -> (L.reverse rev, prev)
            x : xs -> go (prev : rev) x xs
        )

emitLeaf :: forall s. LowValue -> Bool -> Int -> [(Int, Int)] -> Build s ()
emitLeaf key omitLast fallback arms = case arms of
  [] -> jump fallback []
  [(k, dest)] ->
    if omitLast
      then jump dest []
      else do
        hit <- compareValue LI64 LEq key (LImm k)
        branch hit dest fallback
  [(k0, d0), (_, d1)] ->
    if omitLast
      then do
        hit <- compareValue LI64 LEq key (LImm k0)
        branch hit d0 d1
      else close (LSwitch LI64 key (mapStrict (\(n, i) -> (n, edge i)) arms) (edge fallback))
  _ ->
    if omitLast
      then case splitInitLast arms of
        (front, (_, lastDest)) ->
          close (LSwitch LI64 key (mapStrict (\(n, i) -> (n, edge i)) front) (edge lastDest))
      else close (LSwitch LI64 key (mapStrict (\(n, i) -> (n, edge i)) arms) (edge fallback))

-- Emit a sorted switch or balanced unsigned binary tree (>= 6 arms split
-- down to <= 4 leaves) using an explicit strict worklist inside one Build
-- so even huge switches compile in O(1) native stack.
selectTree :: forall s. LowValue -> Bool -> Int -> [(Int, Int)] -> Build s ()
selectTree key omitLast fallback arms =
  let sorted = sortUnsignedArms arms
      total = L.length sorted
   in if total < 6
        then emitLeaf key omitLast fallback sorted
        else
          Build
            ( \buf0 ->
                let stepNode (TreeWork isRoot blkLbl len slice) = do
                      if isRoot then result () else begin blkLbl []
                      if len <= 4
                        then do
                          emitLeaf key omitLast fallback slice
                          result []
                        else do
                          let leftLen = quotInt len 2
                              rightLen = len - leftLen
                              (leftSlice, rightSlice) = splitAtStrict leftLen slice
                              midKey = case rightSlice of
                                (k, _) : _ -> k
                                [] -> 0
                          leftLbl <- label
                          rightLbl <- label
                          lt <- compareValue LI64 LULt key (LImm midKey)
                          branch lt leftLbl rightLbl
                          result [TreeWork False leftLbl leftLen leftSlice, TreeWork False rightLbl rightLen rightSlice]
                    go buf stack =
                      seq
                        buf
                        ( case stack of
                            [] -> Right ((), buf)
                            work : rest -> case run (stepNode work) buf of
                              Left err -> Left err
                              Right (children, buf1) ->
                                let nextStack = L.append children rest
                                 in seq nextStack (go buf1 nextStack)
                        )
                 in go buf0 [TreeWork True 0 total sorted]
            )

dispatchHeapSide :: forall s. KeyShift -> LowValue -> Bool -> Int -> [(Int, Int)] -> Build s ()
dispatchHeapSide shift value exhaustive fallback choices = case choices of
  [] -> jump fallback []
  [(_, dest)] -> if exhaustive then jump dest [] else dispatchHeapKey shift value False fallback choices
  [a, b] ->
    if exhaustive
      then do
        raw <- load LI64 value (0 - 8)
        testPair raw 16 a b
      else dispatchHeapKey shift value False fallback choices
  _ -> dispatchHeapKey shift value exhaustive fallback choices

dispatchHeapKey :: forall s. KeyShift -> LowValue -> Bool -> Int -> [(Int, Int)] -> Build s ()
dispatchHeapKey shift value exhaustive fallback choices = case shift of
  ShiftFull -> do
    key <- heapTag value
    selectTree key exhaustive fallback choices
  ShiftMask s -> do
    header <- load LI64 value (0 - 8)
    shifted <- binary LI64 LLShr header (LImm (16 + s))
    key <- binary LI64 LAnd shifted (LImm 4095)
    let masked = mapStrict (\(t, d) -> (andInt (unsignedShiftRInt t s) 4095, d)) choices
    selectTree key exhaustive fallback masked

dispatchImmSide :: forall s. KeyShift -> LowValue -> Bool -> Int -> [(Int, Int)] -> Build s ()
dispatchImmSide shift bits exhaustive fallback choices = case choices of
  [] -> jump fallback []
  [(_, dest)] -> if exhaustive then jump dest [] else dispatchImmKey shift bits False fallback choices
  [a, b] ->
    if exhaustive
      then testPair bits 3 a b
      else dispatchImmKey shift bits False fallback choices
  _ -> dispatchImmKey shift bits exhaustive fallback choices

dispatchImmKey :: forall s. KeyShift -> LowValue -> Bool -> Int -> [(Int, Int)] -> Build s ()
dispatchImmKey shift bits exhaustive fallback choices = case shift of
  ShiftFull ->
    let rawArms = mapStrict (\(t, d) -> (t * 8 + 4, d)) choices
     in selectTree bits exhaustive fallback rawArms
  ShiftMask s -> do
    shifted <- binary LI64 LLShr bits (LImm (3 + s))
    key <- binary LI64 LAnd shifted (LImm 4095)
    let masked = mapStrict (\(t, d) -> (andInt (unsignedShiftRInt t s) 4095, d)) choices
    selectTree key exhaustive fallback masked

-- Planned native case dispatch: handles proven closed families including
-- Mixed (bit-2 split before reading heap header), collision-free 12-bit
-- shifts (complete and incomplete cases), and balanced binary trees for
-- >= 6 arms. Falls back to `dispatch` whenever closure is not proven.
dispatchPlanned :: forall s. CasePlans -> Map Int (Int, Int, ABI.CaseDispatch) -> LowValue -> Bool -> Int -> [(Int, Int)] -> Build s Bool
dispatchPlanned (CasePlans planMap) layouts value hasDefault fallback arms =
  let fallBack = dispatch layouts value hasDefault fallback arms
      target n = L.fromMaybe fallback (L.lookup eqInt n arms)
   in case arms of
        [] -> failure "empty native case dispatch"
        (firstTag, _) : rest -> case IM.lookup firstTag planMap of
          Nothing -> fallBack
          Just (FamilyPlan owner width kind) ->
            let sameOwner (t, _) = case IM.lookup t planMap of
                  Just (FamilyPlan other _ _) -> other == owner
                  Nothing -> False
                count = L.length arms
                distinct = IS.size (IS.fromList (mapStrict L.fst arms))
                complete = count == width
                exhaustive = complete && L.not hasDefault
             in if count /= distinct || count > width || complete == hasDefault || L.not (L.all sameOwner rest)
                  then fallBack
                  else do
                    case kind of
                      PlanSingle only ->
                        if exhaustive && firstTag == only
                          then jump (target only) []
                          else do
                            _ <- fallBack
                            result ()
                      PlanHeap heapShift ->
                        dispatchHeapSide heapShift value exhaustive fallback arms
                      PlanImmediate immShift -> do
                        bits <- cast LGc LI64 value
                        dispatchImmSide immShift bits exhaustive fallback arms
                      PlanBinary zero boxed -> do
                        bits <- cast LGc LI64 value
                        flag <- binary LI64 LAnd bits (LImm 4)
                        empty <- compareValue LI64 LNe flag (LImm 0)
                        branch empty (target zero) (target boxed)
                      PlanNullaryAndHeap zero heapShift -> do
                        bits <- cast LGc LI64 value
                        flag <- binary LI64 LAnd bits (LImm 4)
                        empty <- compareValue LI64 LNe flag (LImm 0)
                        case L.filter (\(n, _) -> n /= zero) arms of
                          [] -> branch empty (target zero) fallback
                          boxed -> do
                            onHeap <- label
                            branch empty (target zero) onHeap
                            begin onHeap []
                            dispatchHeapSide heapShift value exhaustive fallback boxed
                      PlanMixed nullShift heapShift nullSet _ -> do
                        let part (revN, revH) arm@(t, _) =
                              if IS.member t nullSet then (arm : revN, revH) else (revN, arm : revH)
                            (revNull, revHeap) = L.foldlStrict part ([], []) arms
                            nullArms = L.reverse revNull
                            heapArms = L.reverse revHeap
                        bits <- cast LGc LI64 value
                        flag <- binary LI64 LAnd bits (LImm 4)
                        empty <- compareValue LI64 LNe flag (LImm 0)
                        case (nullArms, heapArms) of
                          ([], []) -> jump fallback []
                          ([], _) -> do
                            onHeap <- label
                            branch empty fallback onHeap
                            begin onHeap []
                            dispatchHeapSide heapShift value exhaustive fallback heapArms
                          (_, []) -> do
                            onNull <- label
                            branch empty onNull fallback
                            begin onNull []
                            dispatchImmSide nullShift bits exhaustive fallback nullArms
                          _ -> do
                            onNull <- label
                            onHeap <- label
                            branch empty onNull onHeap
                            begin onNull []
                            dispatchImmSide nullShift bits exhaustive fallback nullArms
                            begin onHeap []
                            dispatchHeapSide heapShift value exhaustive fallback heapArms
                    result (L.not exhaustive)
