-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Native.Prepare where

import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.LLVM.Build as Build
import qualified Bootstrap.LLVM.Codegen as Codegen
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.RuntimeIR as IR
import Bootstrap.Types
import MLF.Primitive

-- Each unit owns one optimized term. The entry plan describes the ABI
-- around it. Neither preparation nor direct code generation needs a
-- generated declaration, local register name or textual address.
data PreparedNativeUnit = PreparedNativeUnit NativeBody NativeEntry

-- The maps describe constructor tag/arity, dispatch by tag and family
-- membership by constructor name, respectively.
data NativeBody
  = NativeBody
      IR.CoreExpr
      (Map String (Int, Int))
      (Map Int (Int, Int, Build.CaseDispatch))
      (Map String (Int, Int))
      WW.CodegenFacts
      NativeBindings

prepareBody ::
  IR.CoreExpr ->
  Map String (Int, Int) ->
  [[String]] ->
  WW.CodegenFacts ->
  NativeBindings ->
  NativeBody
prepareBody term tags groups facts bindings =
  NativeBody term tags (Codegen.familyPlans tags groups) (Codegen.familyExhaustiveness groups) facts bindings

-- Keyed by optimized binder identity: import vector index, factory
-- prefix/arity, direct symbol/arity/demand order and factory fallback
-- pairs. Import indices become addresses only in the target emitter.
data NativeBindings
  = NativeBindings
      (IntMap Int)
      (IntMap (String, Int))
      (IntMap Build.DirectWorker)
      (IntMap [(Int, Int)])

emptyBindings :: NativeBindings
emptyBindings = NativeBindings IM.empty IM.empty IM.empty IM.empty

data NativeEntry
  = FusedEntry Bool
  -- Prefix, physical import/export widths, live import indices,
  -- export projection paths and candidate worker slots.
  | LibraryEntry String Int Int [Int] [(Int, [Int])] [(Int, XName)]
  -- IO result, getter and initializer prefixes, fallback stubs and
  -- the ordered sequence of getter calls supplying the root.
  | RootEntry Bool [String] [String] [(String, Int)] [(String, Int)]

-- Report only workers actually exported and references actually emitted.
-- Reference symbols retain the spelling used by Build.directWorkerSymbol
-- in the producer/consumer contract.
data NativeObject = NativeObject ByteArray [Codegen.DirectWorkerExport] [(String, Int)]

runtimeAbi :: String
runtimeAbi = "mlf_require_runtime_v10_abi"
