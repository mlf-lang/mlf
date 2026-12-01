{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -O0 #-}
-- Derive a compact graph directly from the prepared graph and ordered equations.
module C4ProjectionOracle where
import Prelude
import Data.List (elemIndex,find,nub,sort,tails)
import qualified MLF.Host.Base as B
import qualified OracleTypes as T
import qualified Bootstrap.IntMap as IM
import qualified GraphModel as FG

data Projection = Projection
  { localGraph :: T.Graph
  , localEquations :: [(B.Int,B.Int)]
  , originalEntries :: [(B.Int,T.Node)]
  , fullSelected :: T.Map B.Int T.Node
  , projectedScopes :: T.IntMap (T.Maybe B.Int)
  , hiddenStubs :: T.IntMap B.Int
  }

bind :: T.Either a b -> (b -> T.Either a c) -> T.Either a c
bind (T.Left e) _ = T.Left e
bind (T.Right a) f = f a

project :: [(B.Int,B.Int)] -> T.Solver -> T.Either B.String Projection
project equations (T.Solver current _ _ _) =
  let canonical = [(FG.resolve current a,FG.resolve current b) | (a,b) <- equations]
      endpoints pairs = concatMap (\(a,b) -> [a,b]) pairs
      pending = filter (uncurry (/=)) canonical
  in bind (FG.mapE_ (FG.require current) (endpoints canonical)) $ \_ ->
     bind (component current (endpoints pending)) $ \(connected,boundaries) ->
     let scopes = scopeParents current boundaries
         selectedIds = sort (nub (connected ++ IM.keys scopes))
         originals = [(n,IM.get n (FG.nodes current)) | n <- selectedIds]
         selected = IM.fromDistinctAscList originals
         count = fromIntegral (length originals)
         compact n = case elemIndex n selectedIds of
           Just position -> fromIntegral position
           Nothing -> errorWithoutStackTrace "missing identity in projection model"
         hidden = [n | (n,v) <- originals, T.GGen root <- [FG.tag v], root `notElem` selectedIds]
         stubs = IM.fromDistinctAscList (zip hidden [count..])
         localNode (n,node) =
           FG.mkNode
             (case IM.lookup n stubs of
                T.Just stub -> T.GGen stub
                T.Nothing -> FG.mapTag compact (FG.tag node))
             (FG.mapMaybeInt compact
               (case FG.tag node of
                  T.GGen _ -> IM.get n scopes
                  _ -> FG.binder node))
             (FG.flag node)
         existing = zip [0..] (map localNode originals)
         placeholders = [(stub,FG.mkNode T.GBot (T.Just (compact original)) T.Flexible)
                        | (original,stub) <- IM.toList stubs]
         local = FG.mkGraph (FG.nodesFromDistinctAscList (existing ++ placeholders)) IM.empty
                   (count + fromIntegral (length hidden))
     in T.Right (Projection local [(compact a,compact b) | (a,b) <- pending]
          originals (case selected of T.IntMap tree -> tree) scopes stubs)
 where
  -- Follow structural and binding edges in both directions, stopping at each Gen.
  component :: T.Graph -> [B.Int] -> T.Either B.String ([B.Int],[B.Int])
  component graph starts = walk [] [] starts
    where
      entries = IM.toList (FG.nodes graph)
      children node = FG.children (FG.tag node)
      binders node = [parent | T.Just parent <- [FG.binder node]]
      parentsOf edges n = [parent | (parent,node) <- entries, n `elem` edges node]
      walk seen boundaries [] = T.Right (seen,boundaries)
      walk seen boundaries (n:rest)
        | n `elem` seen = walk seen boundaries rest
        | otherwise = bind (FG.require graph n) $ \node -> case FG.tag node of
            T.GGen _ -> walk (n:seen) (n:boundaries) rest
            _ -> walk (n:seen) boundaries (children node ++ binders node ++
                   parentsOf children n ++ parentsOf binders n ++ rest)
  -- A single branch keeps its endpoints. A fork also needs its common ancestor.
  scopeParents graph boundaries =
    let ancestors n = n : case FG.binder (IM.get n (FG.nodes graph)) of
          T.Nothing -> []
          T.Just p -> ancestors p
        paths = map ancestors boundaries
        common = [p | path:rest <- tails paths, other <- rest, Just p <- [find (`elem` other) path]]
        retained = nub (boundaries ++ map last paths ++ common)
        nearest n = case find (`elem` retained) (drop 1 (ancestors n)) of
          Nothing -> T.Nothing
          Just p -> T.Just p
    in IM.fromList [(n,nearest n) | n <- retained]

-- Extra, hand-written compact topology for the mutable-bottom base fixture.
-- The global hidden Gen(0) root receives stub 9. The new equation is (5,2).
baseLocalLiteral :: T.Graph
baseLocalLiteral = T.Graph (FG.nodesFromDistinctAscList
  [(0,T.Node (T.GGen 9) T.Nothing T.Flexible)
  ,(1,n (T.GGen 2) 0),(2,n (T.GArr 3 4) 1)
  ,(3,n T.GBot 2),(4,n T.GBot 2)
  ,(5,n (T.GArr 6 7) 1),(6,n (T.GArr 8 8) 5)
  ,(7,n T.GBot 5),(8,n T.GBot 6),(9,n T.GBot 0)]) IM.empty 10
 where n t b = T.Node t (T.Just b) T.Flexible
