{-# LANGUAGE OverloadedStrings #-}
module NativeDominance (main, run) where

import Control.Monad (forM_, unless)
import Data.Bits (testBit)
import Data.Int (Int64)
import qualified Bootstrap.IntMap as M
import qualified Bootstrap.IntSet as S
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Verify as V
import qualified Bootstrap.Types as T
import qualified MLF.Host.Base as H

-- A vertex dominates b iff deleting it makes b unreachable. Use a list
-- traversal independent of both the tree construction and the map indices.
check :: [(Int64, [Int64])] -> IO ()
check graph =
  let walk _ done [] = done
      walk banned done (v:stack)
        | maybe False (== v) banned || v `elem` done = walk banned done stack
        | otherwise = walk banned (v:done) (concat [es | (k, es) <- graph, k == v] ++ stack)
      reachable banned = walk banned [] [0]
      names = map fst graph
      edge v = LowEdge v []
      block (v, es) = LowBlock v [] [] $ case es of
        [] -> LRet []
        t:ts -> LSwitch LI64 (LImm 0) (zip [1..] (map edge ts)) (edge t)
      table = M.fromList [(v, block b) | b@(v, _) <- graph]
      rejected = any (`notElem` reachable Nothing) names || any (`notElem` names) (reachable Nothing)
  in case V.dominators 0 table of
       T.Left msg -> unless rejected $ fail ("invalid rejection " ++ show graph ++ " " ++ H.unpack msg)
       T.Right ds -> do
         unless (not rejected) $ fail ("accepted malformed graph " ++ show graph)
         forM_ names $ \owner ->
           forM_ names $ \v ->
             unless (S.member owner (M.findWithDefault S.empty v ds) == (v `notElem` reachable (Just owner))) $
               fail ("incorrect dominance " ++ show (graph, owner, v))

main :: IO ()
main = run

-- Exercise the same code with compact ids and with a sparse argument
-- which forces the map fallback. Check the order of diagnostics too.
checkDefinitions :: Int64 -> IO ()
checkDefinitions arg = do
  let expect result blocks = case V.verifyLow (const T.Nothing) (LowFunction "defs" False [(arg,LI64)] [LI64] blocks) of
        T.Right () -> unless (null result) $ fail ("accepted invalid definition: " ++ result)
        T.Left msg -> unless (H.unpack msg == "defs: " ++ result) $ fail (H.unpack msg)
      copy i = LCopy i LI64 (LReg arg)
      code = map copy [1..16]
      one more r = [LowBlock 0 [] (code ++ more) (LRet [LReg r])]
  expect "" (one [] 16)
  expect "" (one [copy maxBound] maxBound)
  expect "invalid or duplicate definition of %3" (one [copy 3,copy (-1)] 16)
  expect "invalid or duplicate definition of %-1" (one [copy (-1)] 16)
  expect "invalid or duplicate block 0" (one [] 20 ++ [LowBlock 0 [(3,LI64)] [] LTrap])
  expect "block 0: undefined register %20" (one [] 20)
  expect "block 0: undefined register %-1" (one [] (-1))
  expect "block 0: definition does not dominate use of %18" (one [LCopy 17 LI64 (LReg 18),copy 18] 17)
  expect "block 0: representation mismatch for %17 expected 6 actual 2" (one [LCopy 17 LI1 (LImm 1)] 17)
  expect "block 2: definition does not dominate use of %17"
    [LowBlock 0 [] code (LBranch (LImm 1) (LowEdge 1 [LReg 16]) (LowEdge 2 [])),
     LowBlock 1 [(17,LI64)] [] (LRet [LReg 17]),
     LowBlock 2 [] [] (LRet [LReg 17])]

run :: IO ()
run = do
  mapM_ checkDefinitions [0,maxBound - 1]
  -- Every directed graph on four vertices, including self edges, multiple
  -- entries into cycles, exits to the root, and disconnected components.
  forM_ [0 .. 65535 :: Int] $ \bits ->
    check [(i, [j | j <- [0..3], testBit bits (fromIntegral (4*i+j))]) | i <- [0..3]]
  check [(0, [400,22,22]), (22, [12]), (400, [12]), (12, [0,400,22])]
  check [(0, [1])]
  check [(0, [-1])]
  check [(0, [0])]
  check [(0, [])]
  let join k = LowBlock k [] []
      diamond k = let base = 3*k in
        [join base (LBranch (LImm 1) (LowEdge (base+1) []) (LowEdge (base+2) [])),
         join (base+1) (LJump (LowEdge (base+3) [])),
         join (base+2) (LJump (LowEdge (base+3) []))]
      big = LowFunction "diamonds" False [] [] (concatMap diamond [0..3199] ++ [join 9600 (LRet [])])
  case V.verifyLow (const T.Nothing) big of
    T.Right () -> pure ()
    T.Left msg -> fail (H.unpack msg)
