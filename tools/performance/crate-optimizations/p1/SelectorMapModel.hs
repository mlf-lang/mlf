-- Sorted entries specify equality, representative keys and combination order.
-- Only the boundary with Module.Interface needs a Bootstrap.Types tree.
module SelectorMapModel where

import Data.Int (Int64)
import Data.List (foldl', groupBy, sortBy)
import qualified Bootstrap.Types as T

empty = T.MapEmpty
singleton k v = T.MapNode 1 k v empty empty

toList tree = walk tree []
  where
    walk T.MapEmpty rest = rest
    walk (T.MapNode _ k v l r) rest = walk l ((k,v) : walk r rest)

fromAscList pairs = fst (build (length pairs) pairs)
  where
    build 0 xs = (T.MapEmpty, xs)
    build n xs =
      let leftSize = n `div` 2
          (left, afterLeft) = build leftSize xs
      in case afterLeft of
           (k,v):tailPairs ->
             let (right, rest) = build (n-leftSize-1) tailPairs
             in (T.MapNode (fromIntegral n) k v left right, rest)
           [] -> error "missing key in sorted selector fixture"

fromListWith cmp combine pairs = fromAscList (map reduce groups)
  where
    order (a,_) (b,_) = compare (cmp a b) 0
    groups = groupBy (\a b -> order a b == EQ) (sortBy order pairs)
    reduce (x:xs) = foldl' (\(_,old) (k,new) -> (k, combine new old)) x xs
    reduce [] = error "empty selector key group"

fromList cmp = fromListWith cmp const
keys = map fst . toList
elems = map snd . toList

size :: T.Map k v -> Int64
size T.MapEmpty = 0
size (T.MapNode n _ _ _ _) = n

findWithDefault cmp fallback k tree =
  case [v | (key,v) <- toList tree, cmp k key == 0] of
    v:_ -> v
    [] -> fallback

get cmp = findWithDefault cmp (error "missing selector key")

unionWith cmp combine left right = fromAscList (merge (toList left) (toList right))
  where
    merge [] ys = ys
    merge xs [] = xs
    merge xs@(a@(k,v):as) ys@(b@(q,w):bs) = case compare (cmp k q) 0 of
      LT -> a : merge as ys
      EQ -> (k,combine v w) : merge as bs
      GT -> b : merge xs bs

union cmp = unionWith cmp const

valid cmp tree = case audit Nothing Nothing tree of
  Nothing -> False
  Just _ -> True
  where
    audit _ _ T.MapEmpty = Just 0
    audit lo hi (T.MapNode n k _ left right) = do
      a <- audit lo (Just k) left
      b <- audit (Just k) hi right
      if maybe True (\q -> cmp q k < 0) lo && maybe True (\q -> cmp k q < 0) hi
         && n == 1+a+b && (a+b <= 1 || (a <= 3*b && b <= 3*a))
        then Just n else Nothing
