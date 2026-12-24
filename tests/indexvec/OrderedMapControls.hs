module Main where

import Prelude
import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (replicateM, unless)
import Data.Int (Int64)
import qualified Data.Map.Lazy as Oracle
import qualified Bootstrap.Map as M
import qualified Bootstrap.Types as T

cmp :: Int64 -> Int64 -> Int64
cmp a b = case compare a b of LT -> -1; EQ -> 0; GT -> 1

check :: String -> Bool -> IO ()
check label good = unless good (fail label)

-- The bulk builder uses the upper median at every node. Check the exact
-- representative stored there independently of the in-order projection.
medianTree :: Eq k => T.Map k v -> [k] -> Bool
medianTree T.MapEmpty keys = null keys
medianTree (T.MapNode count key _ left right) keys =
  let n = length keys
   in fromIntegral count == n && case splitAt (div n 2) keys of
        (before, current : after) ->
          key == current && medianTree left before && medianTree right after
        _ -> False

caseOf :: [Int64] -> IO ()
caseOf keys = do
  let entries = zip keys (map (:[]) [0..] :: [[Int64]])
      ordinary = M.fromList cmp entries
      combined = M.fromListWith cmp (++) entries
  check ("fromList " ++ show keys)
    (M.toList ordinary == Oracle.toList (Oracle.fromList entries) && M.valid cmp ordinary)
  check ("fromListWith " ++ show keys)
    (M.toList combined == Oracle.toList (Oracle.fromListWith (++) entries) && M.valid cmp combined)
  -- Store the full representative as an oracle value, so the oracle's own
  -- policy for choosing equal keys cannot accidentally decide this check.
  let tagged = zipWith (\key ordinal -> ((key, ordinal), [ordinal])) keys [0..]
      order (a, _) (b, _) = cmp a b
      merge (newKey, newValue) (_, oldValue) = (newKey, newValue ++ oldValue)
      expected = map snd (Oracle.toList (Oracle.fromListWith merge
        [(key, (tag, value)) | (tag@(key, _), value) <- tagged]))
      actual = M.fromListWith order (++) tagged
      overwritten = M.fromList order tagged
      latest = map snd (Oracle.toList (Oracle.fromList
        [(key, (tag, value)) | (tag@(key, _), value) <- tagged]))
      combine new old = new * 131 + old * 17
      nonassociative = zip keys ([0..] :: [Int64])
  check ("representatives " ++ show keys) (M.toList actual == expected && M.valid order actual)
  check ("overwrite representatives " ++ show keys)
    (M.toList overwritten == latest && M.valid order overwritten &&
      medianTree overwritten (map fst latest))
  check ("nonassociative combine " ++ show keys)
    (M.toList (M.fromListWith cmp combine nonassociative) ==
      Oracle.toList (Oracle.fromListWith combine nonassociative))

expectBottom :: String -> Int64 -> IO ()
expectBottom message value = do
  result <- try (evaluate value) :: IO (Either SomeException Int64)
  check ("demand " ++ message) (case result of
    Left exception -> takeWhile (/= '\n') (displayException exception) == message
    Right _ -> False)

-- Generate the suffix on demand. Only the final value should survive.
-- The host runner limits the heap, so retaining a lazy slice of the
-- original input while scanning these duplicates fails the test.
{-# NOINLINE repeated #-}
repeated :: Int64 -> Int64 -> [(Int64, Int64)]
repeated key n
  | n <= 0 = []
  | otherwise = (key, n) : repeated key (n - 1)

{-# NOINLINE afterPrefix #-}
afterPrefix :: Int64 -> [(Int64, Int64)]
afterPrefix key = (0,42) : (1,17) : repeated key 1048576

main :: IO ()
main = do
  let small = concatMap (\n -> replicateM n [-2..2]) [0..6]
      large = [keys | n <- [1,2,3,7,16,31,32,127,256,1024], keys <-
        [[0..n], reverse [0..n], concatMap (replicate 3) [0..n],
         [0..n] ++ [-1] ++ [0..n], [k * 79 `mod` (n + 1) | k <- [0..n]],
         concatMap (\k -> [k+3,k+2,k+1,k]) [0,4..n],
         concatMap (\k -> [k,k+1,k+2,k+3]) (reverse [0,4..n]),
         concatMap (\k -> [k,0,k,1,k,2]) [0..n]]]
  mapM_ caseOf (small ++ large)
  check "unselected value remains lazy"
    (M.get cmp 1 (M.fromList cmp [(-1, error "unselected"), (1, 17 :: Int64)]) == 17)
  check "replaced value remains lazy"
    (M.get cmp 1 (M.fromListWith cmp (\new _ -> new)
      [(1, error "replaced"), (1, 23 :: Int64)]) == 23)
  check "combination remains lazy"
    (M.size (M.fromListWith cmp (\_ _ -> error "deferred-combine")
      [(1, 0 :: Int64), (1, 0)]) == 1)
  expectBottom "first-key" (M.size (M.fromList cmp
    ((error "first-key", 0 :: Int64) : error "list-tail")))
  expectBottom "comparison" (M.size (M.fromList (\_ _ -> error "comparison")
    [(0 :: Int64, 0 :: Int64), (error "second-key", 0)]))
  check "empty comparator remains lazy"
    (M.size (M.fromList (\_ _ -> error "comparison") ([] :: [(Int64,Int64)])) == 0)
  check "singleton comparator and value remain lazy"
    (M.size (M.fromList (\_ _ -> error "comparison") [(0 :: Int64,error "value" :: Int64)]) == 1)
  check "descending duplicate discards old value"
    (M.get cmp 1 (M.fromList cmp [(2,0),(1,error "old"),(1,17 :: Int64),(0,0)]) == 17)
  check "cross-run duplicate discards old value"
    (M.get cmp 0 (M.fromList cmp [(0,error "old"),(2,0),(1,0),(0,17 :: Int64)]) == 17)
  check "cross-run unused value remains lazy"
    (M.get cmp 2 (M.fromList cmp [(0,error "unselected"),(2,17 :: Int64),(1,0)]) == 17)
  check "merged tree does not demand values"
    (M.size (M.fromList cmp [(key,error "value" :: Int64) | key <- [3,1,2,0]]) == 4)
  check "increasing run does not demand values"
    (M.size (M.fromList cmp [(key,error "value" :: Int64) | key <- [1..4096]]) == 4096)
  check "last prefix value is not needed after replacement"
    (M.get cmp 3 (M.fromList cmp [(1,7),(2,8),(3,error "old"),(3,29 :: Int64),(4,10)]) == 29)
  expectBottom "late-comparison" (M.size (M.fromList
    (\a b -> if b == 2 then error "late-comparison" else cmp a b)
    [(1,0 :: Int64),(2,0),(error "later-key",0)]))
  expectBottom "equal-key" (M.size (M.fromList
    (\a b -> if b == 2 then 0 else cmp a b)
    ([(1,0 :: Int64),(2,0),(error "equal-key",0)] ++ error "later-tail")))
  let partial = M.fromList (\(a,_) (b,_) -> cmp a b)
        [((i,error "key payload" :: Int64),if i == 3 then 35 else error "unselected subtree")
        | i <- [1..9]]
  check "an unobserved branch leaves values and key fields lazy"
    (M.get (\(a,_) (b,_) -> cmp a b) (3,0) partial == (35 :: Int64))
  expectBottom "pair-comparison" (M.size (M.fromList
    (\_ _ -> error "pair-comparison")
    ((1 :: Int64,0 :: Int64):(error "second-key",0):error "later-tail")))
  expectBottom "pair-key" (M.size (M.fromList
    (\_ _ -> 1)
    ((1 :: Int64,0 :: Int64):(error "pair-key",0):error "later-tail")))
  expectBottom "node-left" (M.size (M.node 2 (1 :: Int64) (error "value" :: Int64)
    (error "node-left") (error "node-right")))
  check "node keeps the key payload and value lazy"
    (M.size (M.node 1 (1 :: Int64,error "key payload" :: Int64) (error "value" :: Int64)
      M.empty M.empty) == 1)
  check "release suffix after a prefix tie"
    (M.toList (M.fromList cmp (afterPrefix 1)) == [(0,42),(1,1)])
  check "release suffix after a prefix descent"
    (M.toList (M.fromList cmp (afterPrefix (-1))) == [(-1,1),(0,42),(1,17)])
  putStrLn ("PASS ordered maps: " ++ show (length small + length large) ++ " cases and 22 demand checks")
