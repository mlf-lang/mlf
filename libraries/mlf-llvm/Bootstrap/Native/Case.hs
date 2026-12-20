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

import qualified Bootstrap.LLVM.Build as ABI
import qualified Bootstrap.IntSet as IS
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
