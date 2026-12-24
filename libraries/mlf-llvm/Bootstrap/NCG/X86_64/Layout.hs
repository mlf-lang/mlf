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

positionBranches :: [X64Inst] -> Either String F.Positioned
positionBranches = F.positionBranches

layout :: [X64Inst] -> Either String [X64Inst]
layout instructions = L.mapEither F.stream (positionBranches (fallthrough instructions))

-- Coalescing can empty a split edge. Record isolated forwarding blocks
-- whose only instruction is an unconditional jump, and redirect incoming
-- branches while restoring forward order.
-- A field edge overwrites two registers with the selected field before
-- jumping to a shared continuation. Keep its label and body intact for
-- incoming fallthroughs and other branches.
data LocalEdge = Forward Int | Field !Int !Int !Int Int

data Blocks = Blocks !(IntMap LocalEdge) [X64Inst]

fieldRegister :: Int -> Bool
fieldRegister n = n >= 0 && n < 16 && n /= 4

finishBlock :: IntMap LocalEdge -> [X64Inst] -> Blocks
finishBlock hops rev = case rev of
  XJmp dest : XLabel label : prior : _ ->
    let forward = Blocks (IM.insert label (Forward dest) hops) rev
     in case prior of
          XJmp _ -> forward
          XRet -> forward
          XJmpSym _ -> forward
          XJmpReg _ -> forward
          XUd2 -> forward
          _ -> Blocks hops rev
  XJmp dest : XMov (R base) (R tmp) : XLoad 64 (R d) (R s) off : XLabel label : _ ->
    if d == tmp && s == base && base /= tmp && fieldRegister base && fieldRegister tmp && fitsImm32 off
      then Blocks (IM.insert label (Field base tmp off dest) hops) rev
      else Blocks hops rev
  _ -> Blocks hops rev

threadJumps :: Blocks -> [X64Inst]
threadJumps (Blocks hops rev) =
  let target l = case IM.lookup l hops of
        Just (Forward n) -> case IM.lookup n hops of
          Just (Forward _) -> l
          _ -> n
        _ -> l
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
        XJmp b : XJcc c a : rest ->
          let keep = XJcc c (target a) : XJmp (target b) : done
              -- Both arms overwrite the same two registers. Select an
              -- adjustment to the base without changing flags, then issue
              -- just one load at the false arm's original displacement.
              select = case IM.lookup a hops of
                Just (Field base tmp yes k) -> case IM.lookup b hops of
                  Just (Field s d no exit) ->
                    let delta = yes - no
                     in if base == s && tmp == d && k == exit && k /= a && k /= b && yes /= no && fitsImm32 delta
                          then
                            XLea (R tmp) (R base) delta
                              : XCmov c (R base) (R tmp)
                              : XLoad 64 (R tmp) (R base) no
                              : XMov (R base) (R tmp)
                              : XJmp (target k)
                              : done
                          else keep
                  _ -> keep
                _ -> keep
              next = case done of
                XLabel l : _ -> if l == a || l == b then keep else select
                _ -> keep
           in seq next (walk next rest)
        i : rest ->
          let item = rewrite i
              next = item : done
           in seq next (walk next rest)
   in if IM.null hops then L.reverse rev else walk [] rev
