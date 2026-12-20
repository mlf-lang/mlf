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

import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.NCG.Arm64.Frame as ArmFrame
import qualified Bootstrap.NCG.Arm64.Lower as ArmLower
import qualified Bootstrap.NCG.COFF as COFF
import qualified Bootstrap.NCG.ELF as ELF
import qualified Bootstrap.NCG.MachO as Mach
import Bootstrap.NCG.Object
import qualified Bootstrap.NCG.X86_64.Lower as X86Lower
import qualified Bootstrap.NCG.X86_64.Physical as X64
import qualified Bootstrap.Native.Entry as Entry
import Bootstrap.Native.LowIR
import Bootstrap.Native.Prepare
import Bootstrap.Native.Runtime
import qualified Bootstrap.Native.Verify as Verify
import qualified Bootstrap.Native.Workers as Workers
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Each translation unit defines its own private body. A direct worker
-- with two strict parameters must force the second one first.
privateWorker :: XName
privateWorker = XName 19 "worker"

signature :: String -> Maybe Signature
signature name =
  case L.lookup
    eqString
    name
    [ (Entry.bodySymbol, Signature [] [LGc]),
      ("mlf_entry", Signature [] [LGc]),
      ("provider_init", Signature [LPtr] [LGc]),
      ("consumer_init", Signature [LPtr] [LGc]),
      ("provider_get", Signature [LI64] [LGc]),
      (Workers.symbol privateWorker, Signature [LGc, LGc] [LGc])
    ] of
    Just found -> Just found
    Nothing -> runtimeSignature name

data Backend o
  = Backend
      o
      (o -> LowFunction -> Either String o)
      (Static -> o -> Either String o)
      (String -> o -> IO (Either String ()))

addMach :: Mach.Object -> LowFunction -> Either String Mach.Object
addMach object f@(LowFunction name visible _ _ _) = do
  Verify.verifyLow signature f
  code <- ArmLower.lowerFunction f
  Mach.addFunction name (if visible then Exported else Local) code object

addArm64Elf :: ELF.Object -> LowFunction -> Either String ELF.Object
addArm64Elf object f@(LowFunction name visible _ _ _) = do
  Verify.verifyLow signature f
  code <- ArmLower.lowerFunctionFor ArmFrame.LinuxAAPCS64 f
  ELF.addFunction name (if visible then Exported else Local) code object

addX86Elf :: ELF.X86_64Object -> LowFunction -> Either String ELF.X86_64Object
addX86Elf object f@(LowFunction name visible _ _ _) = do
  Verify.verifyLow signature f
  code <- X86Lower.lowerPositioned X64.ABISysV64 (\_ -> Nothing) f
  ELF.addX86_64Positioned name (if visible then Exported else Local) code object

addX86Coff :: COFF.X86_64Object -> LowFunction -> Either String COFF.X86_64Object
addX86Coff object f@(LowFunction name visible _ _ _) = do
  Verify.verifyLow signature f
  code <- X86Lower.lowerPositioned X64.ABIWin64 (\_ -> Nothing) f
  COFF.addX86_64Positioned name (if visible then Exported else Local) code object

unit :: forall o. Backend o -> NativeEntry -> [LowInst] -> LowValue -> [LowFunction] -> Either String o
unit (Backend emptyObj addFn addStat _) entry instructions value extra = do
  let body = LowFunction Entry.bodySymbol False [] [LGc] [LowBlock 0 [] instructions (LRet [value])]
  adapters <- Entry.functions entry
  code <- L.foldEither addFn emptyObj (body : L.append extra adapters)
  L.foldEither (\object item -> addStat item object) code (Entry.statics entry)

provider :: forall o. Backend o -> Either String o
provider backend = do
  let entry = LibraryEntry "provider" 0 2 [] [(0, [1, 0]), (1, [1, 1])] [(0, privateWorker)]
      a = XName 1 "a"
      b = XName 2 "b"
      function = A.WorkerFunction [a, b] (IR.CVar b) [] S.empty (A.EntryDemand [b, a] True)
      worker = LowFunction (Workers.symbol privateWorker) False [(0, LGc), (1, LGc)] [LGc] [LowBlock 0 [] [] (LRet [LReg 1])]
  wrapper <- Workers.exportWrapper "provider" 0 privateWorker function
  unit backend entry [] (LImm 17) [worker, wrapper]

consumer :: forall o. Backend o -> Either String o
consumer backend = do
  let entry = LibraryEntry "consumer" 3 1 [0, 2] [(0, [])] []
  (base, offset) <- Entry.importSlot entry 2
  unit backend entry [LLoad 0 LGc (LSymbol base) offset] (LReg 0) []

root :: forall o. Backend o -> Either String o
root backend = do
  let entry = RootEntry False ["provider"] ["consumer"] [("@fallback", 6)] [("provider", 1), ("provider", 0)]
  (code, value, _) <- Entry.factoryCall "consumer" [(2, 0)] [LImm 37, LImm 39, LImm 47] 0
  unit backend entry code value []

emitAll :: forall o. Backend o -> IO ()
emitAll backend@(Backend _ _ _ writeObj) =
  let write path plan = case plan of
        Left message -> panic message
        Right object -> do
          status <- writeObj path object
          case status of
            Left message -> panic message
            Right () -> putStrLn path
   in do
        write "fused.o" (unit backend (FusedEntry True) [] (LImm 13) [])
        write "provider.o" (provider backend)
        write "consumer.o" (consumer backend)
        write "root.o" (root backend)

main :: IO ()
main = do
  argc <- getArgCount
  targetArg <- if argc > 0 then getArg 0 else ioReturn ""
  if eqString targetArg "x86_64-pc-windows-gnu"
    then emitAll (Backend COFF.emptyX86_64Object addX86Coff COFF.addX86_64Static COFF.writeX86_64Object)
    else
      if eqString targetArg "x86_64-unknown-linux-gnu"
        then emitAll (Backend ELF.emptyX86_64Object addX86Elf ELF.addX86_64Static ELF.writeX86_64Object)
        else
          if eqString targetArg "aarch64-unknown-linux-gnu"
            then emitAll (Backend ELF.emptyObject addArm64Elf ELF.addStatic ELF.writeObject)
            else emitAll (Backend Mach.emptyObject addMach Mach.addStatic Mach.writeObject)
