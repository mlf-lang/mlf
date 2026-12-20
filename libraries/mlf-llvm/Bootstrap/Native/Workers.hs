-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Workers where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.Build as ABI
import qualified Bootstrap.LLVM.Codegen as Codegen
import qualified Bootstrap.LLVM.Core as Core
import qualified Bootstrap.LLVM.Demand as D
import qualified Bootstrap.LLVM.Kernel as K
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import qualified Bootstrap.Native.Builder as B
import qualified Bootstrap.Native.Entry as Entry
import Bootstrap.Native.LowIR
import Bootstrap.Native.Prepare
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- The body and all private workers share one optimized identity space.
-- Static names and literal contents are tracked separately from captured
-- parameters. The last map assigns private root slots to shared values.
data WorkerPlan
  = WorkerPlan
      IR.CoreExpr
      (Map XName A.WorkerFunction)
      IntSet
      (IntMap String)
      (IntMap Int)
      [Codegen.DirectWorkerExport]
      [LowFunction]

symbol :: XName -> String
symbol name = "mlf.worker." ++ showInt (IR.xNameId name)

-- Captures come first in the private ABI, but strictness follows the
-- observable force prefix, including interleaved parameters and captures.
order :: A.WorkerFunction -> [Int]
order worker = case A.entryOrder worker of
  [] -> []
  demands ->
    let names = L.append (A.captures worker) (A.parameters worker)
        -- Most demand lists have one or two entries. Look up short
        -- prefixes directly, bounding repeated scans on wide workers.
        find target index remaining = case remaining of
          [] -> Nothing
          name : rest ->
            if IR.xNameId name == target
              then Just index
              else find target (index + 1) rest
        resolve = case demands of
          _ : _ : _ : _ : _ ->
            let slots = IM.fromList (L.zip (L.map IR.xNameId names) (L.range 0 (L.length names - 1)))
             in \name -> IM.lookup (IR.xNameId name) slots
          _ -> \name -> find (IR.xNameId name) 0 names
     in case L.mapM resolve demands of
          Nothing -> []
          Just indices -> indices

-- Public workers have only boxed arguments and a boxed result. Re-enter
-- through the private schedule even when a caller has already evaluated
-- the exported prefix: an installed caller can supply an indirection.
exportWrapper :: String -> Int -> XName -> A.WorkerFunction -> Either String LowFunction
exportWrapper prefix slot name worker =
  let arity = L.length (A.parameters worker)
      invoke args = do
        let enter values index = case IM.lookup index values of
              Nothing -> B.failure "invalid native worker demand prefix"
              Just argument -> do
                value <- B.call LGc (LSymbol "mlf_force") [(LGc, argument)]
                B.result (IM.insert index value values)
            ids = L.range 0 (arity - 1)
        prepared <- L.foldM enter (IM.fromList (L.zip ids args)) (order worker)
        B.close (LTail (LSymbol (symbol name)) (L.map (\i -> (LGc, IM.get i prepared)) ids))
   in L.mapEither L.fst (B.function (Entry.workerSymbol prefix slot) True (L.replicate arity LGc) [LGc] invoke ())

-- The direct contract describes external forcing, computed with the
-- worker/wrapper analysis shared by both backends. Split units never
-- infer extra field facts from a closed program. Only a surviving
-- positive-arity worker without captures can be published.
exports ::
  String ->
  [(Int, XName)] ->
  Map XName A.WorkerFunction ->
  (A.WorkerFunction -> [XName]) ->
  Either String ([Codegen.DirectWorkerExport], [LowFunction])
exports prefix slots workers entryPrefix =
  let visit (metadata, functions) (slot, name) =
        case M.lookup IR.compareXName name workers of
          Nothing -> Right (metadata, functions)
          Just f ->
            let arity = L.length (A.parameters f)
             in if arity <= 0 || L.not (L.null (A.captures f))
                  then Right (metadata, functions)
                  else do
                    wrapper <- exportWrapper prefix slot name f
                    let strict = WW.directExportIndices f (entryPrefix f)
                    Right (Codegen.DirectWorkerExport slot arity strict : metadata, wrapper : functions)
   in if eqString prefix "" || L.null slots
        then Right ([], [])
        else do
          (metadata, functions) <- L.foldEither visit ([], []) slots
          Right (L.reverse metadata, L.reverse functions)

-- A binding on the outer let spine is allocated once per unit, before
-- control reaches the user program. No binder below a lambda, join or
-- branch can be put here. Only values passed to a worker need a slot.
-- This avoids keeping all short-lived entry temporaries live forever.
sharedRoots :: IR.CoreExpr -> Map XName A.WorkerFunction -> IntMap Int
sharedRoots term workers =
  let spine found expr = case expr of
        IR.CLet name _ _ body -> spine (IS.insert (IR.xNameId name) found) body
        IR.CLetRec defs body -> spine (L.foldlStrict (\set (n, _, _) -> IS.insert (IR.xNameId n) set) found defs) body
        _ -> found
      add set f = L.foldlStrict (\acc n -> IS.insert (IR.xNameId n) acc) set (A.captures f)
      captured = L.foldlStrict add IS.empty (M.elems workers)
      shared = IS.intersection (spine IS.empty term) captured
   in IM.fromList (L.zip (IS.toList shared) (L.range 0 (IS.size shared - 1)))

-- The original export plan is computed before this private transformation.
-- Crossing a non-WHNF global ends a worker's externally forced prefix.
-- Its own body will force that binding in the original evaluation order.
localWorker :: IntMap Int -> A.WorkerFunction -> A.WorkerFunction
localWorker roots f =
  let local name = L.not (IM.member (IR.xNameId name) roots)
      inputs = L.filter local (A.captures f)
      (prefix, rest) = L.span local (A.entryOrder f)
      entry = A.EntryDemand prefix (L.null rest && A.demandComplete (A.entrySummary f))
   in A.WorkerFunction (A.parameters f) (A.functionBody f) inputs (S.fromList IR.compareXName prefix) entry

plan :: PreparedNativeUnit -> Either String WorkerPlan
plan (PreparedNativeUnit (NativeBody term tags _ families facts bindings@(NativeBindings imports factories direct _)) entry) = do
  Entry.validateFallbacks entry bindings
  let base = IS.union (IM.keysSet imports) (IS.union (IM.keysSet factories) (IM.keysSet direct))
      strings = Codegen.topLevelStaticStrings base term
      whnf = IM.keysSet strings
      excluded = IS.union base whnf
      directDemands = IM.map (\dw -> (ABI.directWorkerArity dw, ABI.directWorkerStrictOrder dw)) direct
      slots = case entry of
        LibraryEntry _ _ _ _ _ candidates -> candidates
        _ -> []
      exportIds = IS.fromList (L.map (\(_, name) -> IR.xNameId name) slots)
      kernelIds kernels = IS.fromList (L.map IR.xNameId (S.toList kernels))
      protected = IS.union excluded (IS.union (kernelIds (K.kernelsExcluding base (A.collect term))) exportIds)
  core <- Core.optimizeProgramCore False protected term
  let workers = A.analyzeWithDirect excluded whnf families directDemands core
      -- Private layout selection and tail-SCC demotion preserve wsDemand.
      -- Analyze the prefix only for actual exports, with the original
      -- captures, static facts and direct-call contracts still in scope.
      entryPrefix =
        D.exportWorkerPrefix whnf tags families directDemands (WW.cgfConstructorFacts facts) (WW.cgfStrictWrappers facts) workers
  (metadata, functions) <- case entry of
    LibraryEntry prefix _ _ _ _ _ -> exports prefix slots workers entryPrefix
    _ -> Right ([], [])
  let roots = sharedRoots core workers
      locals = if IM.size roots == 0 then workers else M.map (localWorker roots) workers
  Right (WorkerPlan core locals excluded strings roots metadata functions)
