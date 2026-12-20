-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Main where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import qualified Bootstrap.NCG as NCG
import qualified Bootstrap.NCG.MachO as Mach
import Bootstrap.Native.Builder
import Bootstrap.Native.Closure
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Lower as Lower
import Bootstrap.Native.Prepare
import Bootstrap.Native.Runtime
import qualified Bootstrap.Native.Specialize as Specialize
import qualified Bootstrap.Native.Workers as W
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- (Worker identity, captures, parameters). Include equal total widths
-- with different capture counts, the inline limit and the wide chain.
samples :: [(Int, Int, Int)]
samples =
  [ (1, 0, 1),
    (2, 0, 2),
    (3, 0, 3),
    (4, 0, 4),
    (5, 0, 7),
    (6, 0, 8),
    (7, 1, 2),
    (8, 2, 2),
    (9, 3, 4),
    (10, 6, 2),
    (11, 7, 2),
    (12, 9, 2),
    (13, 3, 59),
    (14, 0, 63),
    (15, 1, 65),
    (16, 9, 60),
    (17, 0, 228),
    (18, 62, 2),
    (19, 1, 1),
    (20, 0, 4)
  ]

workerName i = XName (1000 + i) "worker"

signature (i, width, arity) =
  (W.symbol (workerName i), Signature (L.replicate (width + arity) LGc) [LGc])

-- Exercise workerValue directly, to retain specific capture layouts
-- independent of source inlining or lambda lifting.
one :: (NCG.Assembly, Supply) -> (Int, Int, Int) -> Either String (NCG.Assembly, Supply)
one (assembly, supply) (i, width, arity) = do
  let total = width + arity
      names = L.map (\j -> XName j "field") (L.range 0 (total - 1))
      captures = L.take width names
      params = L.drop width names
      demands = if total == 1 then names else [L.index names (total - 1), L.head names]
      f = A.WorkerFunction params (IR.CInt 0) captures S.empty (A.EntryDemand demands True)
      entry = workerName i
      context = Context M.empty IS.empty IM.empty M.empty emptyBindings (FusedEntry False) WW.emptyCodegenFacts (UnitInfo IM.empty (A.letBodyDemands M.empty) M.empty IM.empty IM.empty)
      produce values = case values of
        [base] -> do
          saved <- L.mapM (\j -> load LGc base (j * 8)) (L.range 0 (width - 1))
          closureValue <- workerValue context (localScope captures saved []) entry f
          close (LRet [closureValue])
        _ -> failure "expected capture vector"
      invoke args = do
        obj <- Lower.construct 17 args
        close (LRet [obj])
  (target, before) <- entryFunction (W.symbol entry) False (L.replicate total LGc) [LGc] invoke supply
  (factory, after) <- entryFunction ("make_" ++ showInt i) True [LPtr] [LGc] produce before
  emitted <- emitOne assembly target
  more <- emitOne emitted factory
  Right (more, after)

emitOne assembly fn = NCG.emitFunction (M.fromList compareString (L.map signature samples)) assembly (Specialize.specialize fn)

finish :: NCG.Assembly -> Supply -> Either String Mach.Object
finish assembly (Supply serial jobs defs pool seen refs) = case jobs of
  [] -> NCG.finishUnit assembly defs
  Job name types make : rest -> do
    (fn, after) <- entryFunction name False types [LGc] make (Supply serial rest defs pool seen refs)
    next <- emitOne assembly fn
    finish next after

plan :: Either String Mach.Object
plan = do
  (assembly, supply) <- L.foldEither one (NCG.Assembly Mach.emptyObject S.empty, initial) samples
  finish assembly supply

main :: IO ()
main = case plan of
  Left message -> panic message
  Right object -> do
    status <- Mach.writeObject "workers.o" object
    case status of
      Left message -> panic message
      Right () -> putStrLn "workers.o"
