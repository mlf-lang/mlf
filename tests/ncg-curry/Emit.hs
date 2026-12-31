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
import qualified Bootstrap.NCG.COFF as COFF
import qualified Bootstrap.NCG.ELF as ELF
import qualified Bootstrap.NCG.MachO as Mach
import qualified Bootstrap.NCG.Object as Obj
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
one :: forall a. (a -> LowFunction -> Either String a) -> (a, Supply) -> (Int, Int, Int) -> Either String (a, Supply)
one emitFn (assembly, supply) (i, width, arity) = do
  let total = width + arity
      names = L.map (\j -> XName j "field") (L.range 0 (total - 1))
      captures = L.take width names
      params = L.drop width names
      demands = if total == 1 then names else [L.index names (total - 1), L.head names]
      f = A.WorkerFunction params (IR.CInt 0) captures S.empty (A.EntryDemand demands True)
      entry = workerName i
      context = Context M.empty IS.empty IM.empty M.empty emptyBindings (FusedEntry False) WW.emptyCodegenFacts (UnitInfo IM.empty (A.letBodyDemands M.empty) M.empty IM.empty IM.empty M.empty IM.empty)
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
  emitted <- emitFn assembly target
  more <- emitFn emitted factory
  Right (more, after)

sampleDecls :: Map String Signature
sampleDecls = M.fromList compareString (L.map signature samples)

emitMach :: NCG.Assembly -> LowFunction -> Either String NCG.Assembly
emitMach assembly fn = NCG.emitFunction sampleDecls assembly (Specialize.specialize fn)

emitArm64Elf :: NCG.ElfAssembly -> LowFunction -> Either String NCG.ElfAssembly
emitArm64Elf assembly fn = NCG.emitElfFunction sampleDecls assembly (Specialize.specialize fn)

emitX86Elf :: NCG.X86ElfAssembly -> LowFunction -> Either String NCG.X86ElfAssembly
emitX86Elf assembly fn = NCG.emitX86ElfFunction sampleDecls assembly (Specialize.specialize fn)

emitX86Coff :: NCG.X86CoffAssembly -> LowFunction -> Either String NCG.X86CoffAssembly
emitX86Coff assembly fn = NCG.emitX86CoffFunction sampleDecls assembly (Specialize.specialize fn)

finish :: forall a o. (a -> LowFunction -> Either String a) -> (a -> [Obj.Static] -> Either String o) -> a -> Supply -> Either String o
finish emitFn doneFn assembly (Supply serial jobs defs pool seen refs) = case jobs of
  [] -> doneFn assembly defs
  Job name types make : rest -> do
    (fn, after) <- entryFunction name False types [LGc] make (Supply serial rest defs pool seen refs)
    next <- emitFn assembly fn
    finish emitFn doneFn next after

runPlan :: forall a o. a -> (a -> LowFunction -> Either String a) -> (a -> [Obj.Static] -> Either String o) -> (String -> o -> IO (Either String ())) -> IO ()
runPlan emptyAsm emitFn doneFn writeFn =
  case do
    (assembly, supply) <- L.foldEither (one emitFn) (emptyAsm, initial) samples
    finish emitFn doneFn assembly supply of
    Left message -> panic message
    Right object -> do
      status <- writeFn "workers.o" object
      case status of
        Left message -> panic message
        Right () -> putStrLn "workers.o"

main :: IO ()
main = do
  argc <- getArgCount
  targetArg <- if argc > 0 then getArg 0 else ioReturn ""
  if eqString targetArg "x86_64-pc-windows-gnu"
    then runPlan NCG.startX86Coff emitX86Coff NCG.finishX86CoffUnit COFF.writeX86_64Object
    else
      if eqString targetArg "x86_64-unknown-linux-gnu"
        then runPlan NCG.startX86Elf emitX86Elf NCG.finishX86ElfUnit ELF.writeX86_64Object
        else
          if eqString targetArg "aarch64-unknown-linux-gnu"
            then runPlan NCG.startElf emitArm64Elf NCG.finishElfUnit ELF.writeObject
            else runPlan NCG.start emitMach NCG.finishUnit Mach.writeObject
