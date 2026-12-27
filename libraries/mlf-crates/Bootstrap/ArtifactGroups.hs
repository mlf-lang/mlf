-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Reconstruct package value groups from individual right hand sides.
-- Caller-supplied definition order is independent of physical block order
-- and of the proposed link schedule. Indices live only in this assembly.
module Bootstrap.ArtifactGroups
  ( Root (..), Body (..), Group (..), rootOwner, compareRoot, groupMembers, plan, verify )
where

import qualified Bootstrap.ArtifactOwners as O
import qualified Bootstrap.Dependency as D
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as I
import qualified Bootstrap.IntSet as S
import qualified Bootstrap.Map as M
import Bootstrap.Std
import Bootstrap.Types
import qualified Bootstrap.X.Traversal as X
import MLF.Primitive

data Root = Bound O.Reference | Program O.Owner
-- Parameters correspond to used free binders in first-occurrence order.
-- The final field records all occurrences, including duplicate uses. No
-- typechecking or claim of checked provenance is made at this boundary.
data Body = Body Root [(XName,O.Reference)] XTerm [XName]
data Group = Single !Int | Recursive [Int]

rootOwner :: Root -> O.Owner
rootOwner root = case root of
  Bound (O.Local who _) -> who
  Bound (O.Link symbol) -> O.origin symbol
  Program who -> who

compareRoot :: Root -> Root -> Int
compareRoot a b = case (a,b) of
  (Program x,Program y) -> O.compareOwner x y
  (Program _,_) -> 1
  (_,Program _) -> 0 - 1
  (Bound (O.Local x i),Bound (O.Local y j)) -> comparePair O.compareOwner compareInt (x,i) (y,j)
  (Bound (O.Link x),Bound (O.Link y)) -> O.compareSymbol x y
  (Bound (O.Local _ _),Bound (O.Link _)) -> 0 - 1
  (Bound (O.Link _),Bound (O.Local _ _)) -> 1

indexRoot :: O.Inventory -> String -> Map Root Int -> Root -> Either String (Map Root Int)
indexRoot inventory package table root = do
  let owner@(O.Owner p _) = rootOwner root
  ensure (p == package) "foreign artifact root"
  case root of
    Bound target -> do
      _ <- O.resolveValue inventory owner target
      Right ()
    Program who -> case O.entry inventory package of
      Just (original,_) -> ensure (O.compareOwner who original == 0) "artifact entry owner"
      Nothing -> Left "missing artifact entry"
  ensure (M.notMember compareRoot root table) "duplicate artifact root"
  let next = M.insert compareRoot root (M.size table) table
  seq next (Right next)

indexBody :: Map Root Int -> IntMap Body -> Body -> Either String (IntMap Body)
indexBody table bodies body@(Body root _ _ _) =
  case M.lookup compareRoot root table of
    Nothing -> Left "unexpected artifact body"
    Just i -> do
      ensure (I.notMember i bodies) "duplicate artifact body"
      let next = I.insert i body bodies
      seq next (Right next)

sameName (XName i a) (XName j b) = i == j && a == b

-- Repeated occurrences refer to the same numeric binder. Their individual
-- hints are retained in the transcript. Only the first hint names the port.
data Uses = Uses !IntSet [(XName,O.Reference)] [Int]

reference :: O.Inventory -> String -> O.Owner -> Map Root Int -> Uses -> XName -> Either String Uses
reference inventory package owner table (Uses seen pending edges) name@(XName i _) =
  if S.member i seen then Right (Uses seen pending edges)
  else case pending of
    [] -> Left "missing artifact parameter"
    (first,ref) : rest -> do
      ensure (sameName first name) "artifact parameter order"
      _ <- O.resolveValue inventory owner ref
      let target = Bound ref
          O.Owner p _ = rootOwner target
      next <- if p /= package then Right edges
        else case M.lookup compareRoot target table of
          Nothing -> Left "missing artifact predecessor"
          Just index -> Right (index : edges)
      Right (Uses (S.insert i seen) rest next)

row :: O.Inventory -> String -> Map Root Int -> Body -> Either String [Int]
row inventory package table (Body root parameters term recorded) = do
  let actual = X.freeNamesDecoded term
  ensure (eqList sameName actual recorded) "artifact occurrence mismatch"
  Uses _ pending edges <- foldEither (reference inventory package (rootOwner root) table)
                                  (Uses S.empty parameters []) actual
  ensure (null pending) "unexpected artifact parameter"
  Right (reverse edges)

-- Collapse genuine recursion first. The minimum definition index is the
-- component's stable key. Repeated edges are counted once per component.
data Partition = Partition !(IntMap Int) !(IntMap Group)

partitionOne :: D.Rows Declaration -> Partition -> [V.Index Declaration] -> Either String Partition
partitionOne rows (Partition assignment groups) members =
  case S.toAscList (S.fromList (map V.toInt members)) of
    [] -> Left "empty artifact component"
    ordered@(key : rest) ->
      let assign acc i = I.insert i key acc
          self = any (\j -> V.toInt j == key) (D.neighbors rows (V.fromInt key))
          group = if null rest && not self then Single key else Recursive ordered
       in Right (Partition (foldlStrict assign assignment ordered) (I.insert key group groups))

groupMembers group = case group of
  Single i -> [i]
  Recursive members -> members

data Queue = Queue !IntSet !(IntMap Int)
data Schedule = Schedule !Queue !(IntMap [Int])

scheduleOne :: D.Rows Declaration -> IntMap Int -> Schedule -> (Int,Group) -> Either String Schedule
scheduleOne rows assignment (Schedule (Queue ready degrees) users) (key,group) = do
  let add deps index = case I.lookup (V.toInt index) assignment of
        Nothing -> Left "missing artifact component"
        Just dependency ->
          let next = if dependency == key then deps else S.insert dependency deps
           in seq next (Right next)
      collect deps i = foldEither add deps (D.neighbors rows (V.fromInt i))
      watch acc dependency = I.insertWith append dependency [key] acc
  needs <- foldEither collect S.empty (groupMembers group)
  let count = S.size needs
      next = if count == 0 then S.insert key ready else ready
  Right (Schedule (Queue next (I.insert key count degrees)) (foldlStrict watch users (S.toList needs)))

release :: Queue -> Int -> Either String Queue
release (Queue ready degrees) key = case I.lookup key degrees of
  Just n ->
    let next = if n == 1 then S.insert key ready else ready
        count = n - 1
     in seq count (Right (Queue next (I.insert key count degrees)))
  Nothing -> Left "missing artifact successor"

-- Kahn's algorithm on the condensed graph. Always choose the earliest
-- definition among *all* ready groups, including newly enabled ones.
drain :: IntMap Group -> IntMap [Int] -> Queue -> [Group] -> Either String [Group]
drain groups users (Queue ready degrees) result =
  case S.minView ready of
    Nothing -> do
      ensure (I.size degrees == 0) "incomplete artifact schedule"
      Right (reverse result)
    Just (key,rest) -> case I.lookup key groups of
      Nothing -> Left "missing artifact group"
      Just group -> do
        next <- foldEither release (Queue rest (I.delete key degrees)) (I.findWithDefault [] key users)
        drain groups users next (group : result)

graph :: [[Int]] -> D.Rows Declaration
graph edges = D.Rows (V.fromList (map (\items -> V.fromList (map V.fromInt items)) edges))

schedule :: [[Int]] -> Either String [Group]
schedule edges = do
  let rows@(D.Rows vector) = graph edges
      components = D.componentsById rows (V.indices vector)
  Partition assignment groups <- foldEither (partitionOne rows) (Partition I.empty I.empty) components
  Schedule queue users <- foldEither (scheduleOne rows assignment)
                            (Schedule (Queue S.empty I.empty) I.empty) (I.toList groups)
  drain groups users queue []

-- The inventory includes the providers of imported contracts. Only roots
-- defined by the requested package are vertices in this schedule. Every
-- root is checked at its defining owner before looking up any incoming arc.
plan :: O.Inventory -> String -> [Root] -> [Body] -> Either String [Group]
plan inventory package definitions bodies = do
  expected <- O.valueCount inventory package
  table <- foldEither (indexRoot inventory package) M.empty definitions
  ensure (M.size table == expected) "artifact root coverage"
  indexed <- foldEither (indexBody table) I.empty bodies
  ensure (I.size indexed == M.size table) "missing artifact body"
  edges <- traverseEither (row inventory package table) (map snd (I.toAscList indexed))
  schedule edges

sameGroup a b = case (a,b) of
  (Single i,Single j) -> i == j
  (Recursive xs,Recursive ys) -> eqList (\i j -> i == j) xs ys
  _ -> False

verify :: O.Inventory -> String -> [Root] -> [Body] -> [Group] -> Either String ()
verify inventory package definitions bodies claimed = do
  actual <- plan inventory package definitions bodies
  ensure (eqList sameGroup actual claimed) "artifact value group mismatch"
