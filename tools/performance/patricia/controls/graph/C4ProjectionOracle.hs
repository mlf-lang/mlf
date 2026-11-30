{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -O0 #-}
-- P3 projection oracle. Calls only complete frozen Solver/Graph helpers;
-- never constructs an expected local graph with a candidate projection helper.
module C4ProjectionOracle where
import Prelude
import Data.List (nub,sort)
import qualified MLF.Host.Base as B
import qualified OracleTypes as T
import qualified Bootstrap.IntMap as IM
import qualified GraphModel as FG
import qualified SolverModel as FS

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

-- Small graph-only model of the projection contract. It deliberately does not
-- call SolverModel's component, scope, rank, or node-projection helpers: the
-- transaction controls compare this result with the candidate implementation.
project :: [(B.Int,B.Int)] -> T.Solver -> T.Either B.String Projection
project equations solver =
  let current = FS.graph solver
      canonical = [(FG.resolve current a,FG.resolve current b) | (a,b) <- equations]
      identities = concatMap (\(a,b) -> [a,b]) canonical
      pending = filter (uncurry (/=)) canonical
  in bind (FG.mapE_ (\n -> bind (FG.require current n) (\_ -> T.Right ())) identities) $ \_ ->
     bind (component current (nub (concatMap (\(a,b) -> [a,b]) pending))) $ \(connected,boundaries) ->
     let scopes = scopeParents current boundaries
         selectedIds = sort (nub (map fst (IM.toList connected) ++ map fst (IM.toList scopes)))
         selected = IM.fromList [(n,IM.get n (FG.nodes current)) | n <- selectedIds]
         originals = IM.toList selected
         count = fromIntegral (length originals)
         compact n = rank n selectedIds
         hidden = filter (\(_,v) -> case FG.tag v of
                    T.GGen root -> not (IM.member root selected)
                    _ -> False) originals
         stubs = IM.fromDistinctAscList
           (zip (map fst hidden) [count .. count + fromIntegral (length hidden) - 1])
         localNode (n,node) =
           FG.mkNode
             (case IM.lookup n stubs of
                T.Just stub -> T.GGen stub
                T.Nothing -> FG.mapTag compact (FG.tag node))
             (FG.mapMaybeInt compact
               (case FG.tag node of
                  T.GGen _ -> case IM.lookup n scopes of
                    T.Nothing -> T.Nothing
                    T.Just parent -> parent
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
  lookupNode graph n = IM.lookup n (FG.nodes graph)
  children graph n =
    case lookupNode graph n of
      T.Nothing -> []
      T.Just node -> map (FG.resolve graph) (FG.children (FG.tag node))
  structuralParents graph wanted =
    [n | (n,node) <- IM.toList (FG.nodes graph), wanted `elem` children graph n]
  bindingChildren graph wanted =
    [n | (n,node) <- IM.toList (FG.nodes graph),
         case FG.binder node of
           T.Nothing -> False
           T.Just parent -> FG.resolve graph parent == wanted]
  component :: T.Graph -> [B.Int] -> T.Either B.String (T.IntMap T.Node,[B.Int])
  component graph starts = walk [] [] starts
    where
      walk :: [B.Int] -> [B.Int] -> [B.Int] -> T.Either B.String (T.IntMap T.Node,[B.Int])
      walk seen boundaries [] = T.Right (IM.fromList [(n,IM.get n (FG.nodes graph)) | n <- seen],nub boundaries)
      walk seen boundaries (n:rest)
        | n `elem` seen = walk seen boundaries rest
        | otherwise =
            case lookupNode graph n of
              T.Nothing -> T.Left (B.literal ("missing graph node " ++ show n))
              T.Just node ->
                let boundary = case FG.tag node of T.GGen _ -> True; _ -> False
                    binderParents = case FG.binder node of
                      T.Nothing -> []
                      T.Just p -> [FG.resolve graph p]
                    next = if boundary then rest else
                      children graph n ++ binderParents ++ structuralParents graph n ++
                      bindingChildren graph n ++ rest
                in walk (n:seen) (if boundary then n:boundaries else boundaries) next
  scopeParents graph boundaries =
    let gens = [n | (n,node) <- IM.toList (FG.nodes graph), case FG.tag node of T.GGen _ -> True; _ -> False]
        parent n = case FG.binder (IM.get n (FG.nodes graph)) of
          T.Nothing -> n
          T.Just p -> FG.resolve graph p
        ancestors n = n : if parent n == n then [] else ancestors (parent n)
        root n = last (ancestors n)
        lca a b = head [n | n <- ancestors a, n `elem` ancestors b]
        common = [lca a b | a <- boundaries, b <- boundaries, a < b]
        wanted = sort (nub (boundaries ++ common ++ map root boundaries))
        nearest n = case filter (`elem` wanted) (case ancestors n of
          [] -> []
          (_:rest) -> rest) of
          [] -> T.Nothing
          (p:_) -> if p == n then T.Nothing else T.Just p
    in IM.fromList [(n,nearest n) | n <- wanted, n `elem` gens]
  rank wanted ids = case break (== wanted) ids of
    (_,[]) -> errorWithoutStackTrace "independent projection rank missing identity"
    (before,_:_) -> fromIntegral (length before)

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
