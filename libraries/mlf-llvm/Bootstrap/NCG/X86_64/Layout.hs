-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.NCG.X86_64.Layout where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.NCG.X86_64.Fixup as F
import Bootstrap.NCG.X86_64.Physical
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

inverse :: Cond -> Cond
inverse c = case c of
  CO -> CNO
  CNO -> CO
  CB -> CAE
  CAE -> CB
  CE -> CNE
  CNE -> CE
  CBE -> CA
  CA -> CBE
  CS -> CNS
  CNS -> CS
  CP -> CNP
  CNP -> CP
  CL -> CGE
  CGE -> CL
  CLE -> CG
  CG -> CLE

data LocalBranch = Ordinary | Unconditional Int | Conditional Int (Int -> X64Inst)

branch :: X64Inst -> LocalBranch
branch i = case i of
  XJmp l -> Unconditional l
  XJcc c l -> Conditional l (XJcc (inverse c))
  _ -> Ordinary

-- Remove explicit jumps to the next block, invert conditional jumps
-- whose taken target is the next block, and drop redundant 64-bit GP
-- and XMM self-copies. Never drop `mov e_a, e_a`: 32-bit moves
-- intentionally zero-extend the upper 32 bits of the 64-bit register.
-- Strict tail-recursive accumulation keeps stack usage O(1).
fallthrough :: [X64Inst] -> [X64Inst]
fallthrough instructions = L.reverse (go [] instructions)
  where
    push acc x rest =
      let next = x : acc
       in seq next (go next rest)
    go acc stream = case stream of
      [] -> acc
      XMov (R a) (R b) : rest ->
        if a == b
          then go acc rest
          else case rest of
            XMov (R c) (R d) : more ->
              if b == c && a == d
                then push acc (XMov (R a) (R b)) more
                else push acc (XMov (R a) (R b)) rest
            _ -> push acc (XMov (R a) (R b)) rest
      XMovSD (XMM a) (XMM b) : rest ->
        if a == b then go acc rest else push acc (XMovSD (XMM a) (XMM b)) rest
      XJcc c a : XJmp b : XLabel next : more ->
        if a == next
          then
            if b == next
              then go acc (XLabel next : more)
              else push acc (XJcc (inverse c) b) (XLabel next : more)
          else
            if b == next
              then push acc (XJcc c a) (XLabel next : more)
              else push acc (XJcc c a) (XJmp b : XLabel next : more)
      XJmp a : XLabel next : more ->
        if a == next
          then go acc (XLabel next : more)
          else push acc (XJmp a) (XLabel next : more)
      i : rest -> push acc i rest

-- Verify that every local branch targets an in-bounds label inside the
-- function. Since v1 emits rel32 (+/- 2 GiB) for all local branches,
-- no iterative relaxation pass is required.
checkTargets :: Int -> IntMap Int -> [X64Inst] -> Either String ()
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
          Conditional label _ -> check label
          Ordinary -> checkTargets size labels rest

positionBranches :: [X64Inst] -> Either String F.Positioned
positionBranches code =
  case F.position code of
    Left msg -> Left msg
    Right ready ->
      L.mapEither (\_ -> ready) (checkTargets (F.codeSize ready) (F.labelTable ready) (F.stream ready))

layout :: [X64Inst] -> Either String [X64Inst]
layout instructions = L.mapEither F.stream (positionBranches (fallthrough instructions))

-- Coalescing can empty a split edge. Record isolated forwarding blocks
-- whose only instruction is an unconditional jump, and redirect incoming
-- branches while restoring forward order.
data Blocks = Blocks !(IntMap Int) [X64Inst]

finishBlock :: IntMap Int -> [X64Inst] -> Blocks
finishBlock hops rev = case rev of
  XJmp dest : XLabel label : prior : _ ->
    let forward = Blocks (IM.insert label dest hops) rev
     in case prior of
          XJmp _ -> forward
          XRet -> forward
          XJmpSym _ -> forward
          XJmpReg _ -> forward
          XUd2 -> forward
          _ -> Blocks hops rev
  _ -> Blocks hops rev

threadJumps :: Blocks -> [X64Inst]
threadJumps (Blocks hops rev) =
  let target l = case IM.lookup l hops of
        Just n -> if IM.member n hops then l else n
        Nothing -> l
      rewrite i = case i of
        XJmp l -> XJmp (target l)
        XJcc c l -> XJcc c (target l)
        _ -> i
      walk done xs = case xs of
        [] -> done
        XJmp dest : XLabel l : rest ->
          if target l /= l
            then walk done rest
            else
              let next = XLabel l : XJmp (target dest) : done
               in seq next (walk next rest)
        i : rest ->
          let item = rewrite i
              next = item : done
           in seq next (walk next rest)
   in if IM.null hops then L.reverse rev else walk [] rev
