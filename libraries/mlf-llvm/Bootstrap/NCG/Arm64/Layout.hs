-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.Arm64.Layout where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.NCG.Arm64.Fixup as F
import Bootstrap.NCG.Arm64.Physical
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

inverse :: Cond -> Cond
inverse c = case c of
  CEQ -> CNE
  CNE -> CEQ
  CHS -> CLO
  CLO -> CHS
  CMI -> CPL
  CPL -> CMI
  CVS -> CVC
  CVC -> CVS
  CHI -> CLS
  CLS -> CHI
  CGE -> CLT
  CLT -> CGE
  CGT -> CLE
  CLE -> CGT

data LocalBranch = Ordinary | Unconditional Int | Conditional Int Int (Int -> A64Inst)

branch :: A64Inst -> LocalBranch
branch i = case i of
  AB l -> Unconditional l
  ACond c l -> Conditional l 1048576 (ACond (inverse c))
  ACBZ r l -> Conditional l 1048576 (ACBNZ r)
  ACBNZ r l -> Conditional l 1048576 (ACBZ r)
  ATBZ r n l -> Conditional l 32768 (ATBNZ r n)
  ATBNZ r n l -> Conditional l 32768 (ATBZ r n)
  _ -> Ordinary

-- Pair only adjacent, ascending 64-bit accesses to a common general
-- register base. SP-relative slots are accounted separately by the spill
-- profiler. A load must leave the base intact for the second access.
pairOffsets :: Int -> Int -> Bool
pairOffsets first second =
  first >= 0 && first <= 504 && second == first + 8 && andInt first 7 == 0

integerSource :: A64Reg -> Bool
integerSource r = case r of
  X _ -> True
  XZR -> True
  _ -> False

-- A copy into a call argument or saved register can be performed
-- by the preceding computation if the very next instruction discards
-- the original result. Do not look past a label, branch or partial
-- write (MOVK), or across a use of the register being discarded.
replaces :: Int -> A64Inst -> Bool
replaces src i = case i of
  AMovZ (X n) _ _ -> n == src
  AMovN (X n) _ _ -> n == src
  AMov (X n) (X m) -> n == src && m /= src
  AMov (X n) XZR -> n == src
  AAddress (X n) _ -> n == src
  _ -> False

redirectA64 :: Int -> Int -> A64Inst -> A64Inst -> Maybe A64Inst
redirectA64 dst src overwrite i =
  let check n op =
        if n == src && n < 16 && dst /= src && replaces src overwrite
          then Just op
          else Nothing
   in case i of
        AAddI (X d) a k -> check d (AAddI (X dst) a k)
        AAddress (X d) name -> check d (AAddress (X dst) name)
        ALoad 64 (X d) a k -> check d (ALoad 64 (X dst) a k)
        AMovZ (X d) k shift -> check d (AMovZ (X dst) k shift)
        _ -> Nothing

-- Remove explicit jumps to the next block and use either polarity of
-- a conditional transfer. This pass runs once, before distance expansion.
-- Strict tail-recursive accumulation keeps stack usage O(1).
fallthrough :: [A64Inst] -> [A64Inst]
fallthrough instructions = L.reverse (go [] instructions)
  where
    go acc stream =
      seq
        acc
        ( case stream of
            [] -> acc
            AMov (X a) (X b) : rest ->
              if a == b
                then go acc rest
                else case rest of
                  AMov (X c) (X d) : more ->
                    if b == c && a == d
                      then go (AMov (X a) (X b) : acc) more
                      else go (AMov (X a) (X b) : acc) rest
                  _ -> go (AMov (X a) (X b) : acc) rest
            i : rest -> case rest of
              AMov (X dst) (X src) : overwrite : more -> case redirectA64 dst src overwrite i of
                Just op -> go (op : acc) (overwrite : more)
                Nothing -> go (i : acc) rest
              ALoad 64 (X b) (X q) y : more -> case i of
                ALoad 64 (X a) (X p) x ->
                  if p == q && a /= p && a /= b && pairOffsets x y
                    then go (ALdp (X a) (X b) (X p) x : acc) more
                    else go (i : acc) rest
                _ -> go (i : acc) rest
              AStore 64 b (X q) y : more -> case i of
                AStore 64 a (X p) x ->
                  if p == q && pairOffsets x y && integerSource a && integerSource b
                    then go (AStp a b (X p) x : acc) more
                    else go (i : acc) rest
                _ -> go (i : acc) rest
              AB b : ALabel next : more -> case branch i of
                Conditional a _ invert ->
                  if a == next
                    then
                      if b == next
                        then go acc (ALabel next : more)
                        else go (invert b : acc) (ALabel next : more)
                    else go (i : acc) rest
                _ -> go (i : acc) rest
              ALabel next : _ -> case i of
                AB a -> if a == next then go acc rest else go (i : acc) rest
                _ -> go (i : acc) rest
              _ -> go (i : acc) rest
        )

data Positions = Positions !Int !(IntMap Int)

available :: IntMap Int -> Int -> Int
available labels n = if IM.member n labels then available labels (n - 1) else n

data Expansion = Expansion !Int !Int !Bool [A64Inst]

-- Positions refer to the unexpanded instruction stream for this pass.
-- Expanding one branch can invalidate another branch spanning it. Iterate
-- until all conditional jumps fit. Each expansion creates a local skip
-- over exactly one unconditional branch and cannot itself grow again.
expand :: Positions -> Expansion -> A64Inst -> Either String Expansion
expand (Positions size labels) (Expansion pc fresh changed rev) i =
  let next = pc + instSize i
      keep = Right (Expansion next fresh changed (i : rev))
      check label radius far = case IM.lookup label labels of
        Nothing -> Left ("unbound machine label " ++ showInt label)
        Just dest ->
          if dest >= size
            then Left "branch beyond function"
            else
              if dest - pc < 0 - radius || dest - pc >= radius
                then far
                else keep
   in case branch i of
        Ordinary -> keep
        Unconditional target -> check target 134217728 (Left "local branch exceeds 128 MiB")
        Conditional target radius invert ->
          let skip = available labels fresh
              long = ALabel skip : AB target : invert skip : rev
           in check target radius (Right (Expansion next (skip - 1) True long))

-- If the whole body fits the shortest conditional range (signed imm14
-- in units of four bytes), even a branch between opposite ends fits.
-- Check targets without allocating an expansion record per instruction.
checkTargets :: Int -> IntMap Int -> [A64Inst] -> Either String ()
checkTargets size labels code = case code of
  [] -> Right ()
  i : rest ->
    let check label = case IM.lookup label labels of
          Nothing -> Left ("unbound machine label " ++ showInt label)
          Just pc ->
            if pc >= size
              then Left "branch beyond function"
              else checkTargets size labels rest
     in case branch i of
          Unconditional label -> check label
          Conditional label _ _ -> check label
          Ordinary -> checkTargets size labels rest

-- Long-branch expansion can invalidate a previous layout. Only retain
-- the table from the final pass. The machine pipeline checks targets
-- during stack verification; standalone layout checks them here.
positionBranches :: [A64Inst] -> Either String F.Positioned
positionBranches code =
  case F.position code of
    Left msg -> Left msg
    Right ready ->
      let size = F.codeSize ready
          labels = F.labelTable ready
       in if size <= 32768
            then Right ready
            else case L.foldEither (expand (Positions size labels)) (Expansion 0 (0 - 1) False []) code of
              Left msg -> Left msg
              Right (Expansion _ _ changed rev) -> if changed then positionBranches (L.reverse rev) else Right ready

relax :: [A64Inst] -> Either String [A64Inst]
relax code = case positionBranches code of
  Left msg -> Left msg
  Right ready ->
    let final = F.stream ready
     in L.mapEither (\_ -> final) (checkTargets (F.codeSize ready) (F.labelTable ready) final)

layout :: [A64Inst] -> Either String [A64Inst]
layout instructions = relax (fallthrough instructions)

-- Coalescing can empty a split edge. Before fallthrough selection,
-- every emitted block still has an explicit terminator. Only remove
-- isolated jump blocks with no fallthrough predecessor. Retain chains
-- and cycles when the target itself is a possible forwarding block.
-- At a block boundary the head of the accumulated reverse stream
-- is its terminator. This is the only point that needs inspection.
data Blocks = Blocks !(IntMap Int) [A64Inst]

finishBlock :: IntMap Int -> [A64Inst] -> Blocks
finishBlock hops rev = case rev of
  AB dest : ALabel label : prior : _ ->
    let forward = Blocks (IM.insert label dest hops) rev
     in case prior of
          AB _ -> forward
          ARet -> forward
          ABTail _ -> forward
          ABR _ -> forward
          ABrk _ -> forward
          _ -> Blocks hops rev
  _ -> Blocks hops rev

-- Rewrite targets as we restore forward order. A chain or cycle
-- remains explicit if the immediate destination is another candidate.
threadJumps :: Blocks -> [A64Inst]
threadJumps (Blocks hops rev) =
  let target l = case IM.lookup l hops of
        Just n -> if IM.member n hops then l else n
        Nothing -> l
      rewrite i = case i of
        AB l -> AB (target l)
        ACBZ r l -> ACBZ r (target l)
        ACBNZ r l -> ACBNZ r (target l)
        ATBZ r n l -> ATBZ r n (target l)
        ATBNZ r n l -> ATBNZ r n (target l)
        ACond c l -> ACond c (target l)
        _ -> i
      walk done xs = case xs of
        [] -> done
        AB dest : ALabel l : rest ->
          if target l /= l
            then walk done rest
            else
              let next = ALabel l : AB (target dest) : done
               in seq next (walk next rest)
        i : rest ->
          let item = rewrite i
              next = item : done
           in seq next (walk next rest)
   in if IM.null hops then L.reverse rev else walk [] rev
