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
import qualified Bootstrap.NCG.Arm64.Lower as Lower
import qualified Bootstrap.NCG.MachO as Mach
import Bootstrap.NCG.Object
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

addFunction :: Mach.Object -> LowFunction -> Either String Mach.Object
addFunction object f@(LowFunction name visible _ _ _) = do
  Verify.verifyLow signature f
  code <- Lower.lowerFunction f
  Mach.addFunction name (if visible then Exported else Local) code object

unit :: NativeEntry -> [LowInst] -> LowValue -> [LowFunction] -> Either String Mach.Object
unit entry instructions value extra = do
  let body = LowFunction Entry.bodySymbol False [] [LGc] [LowBlock 0 [] instructions (LRet [value])]
  adapters <- Entry.functions entry
  code <- L.foldEither addFunction Mach.emptyObject (body : L.append extra adapters)
  L.foldEither (\object item -> Mach.addStatic item object) code (Entry.statics entry)

provider :: Either String Mach.Object
provider = do
  let entry = LibraryEntry "provider" 0 2 [] [(0, [1, 0]), (1, [1, 1])] [(0, privateWorker)]
      a = XName 1 "a"
      b = XName 2 "b"
      function = A.WorkerFunction [a, b] (IR.CVar b) [] S.empty (A.EntryDemand [b, a] True)
      worker = LowFunction (Workers.symbol privateWorker) False [(0, LGc), (1, LGc)] [LGc] [LowBlock 0 [] [] (LRet [LReg 1])]
  wrapper <- Workers.exportWrapper "provider" 0 privateWorker function
  unit entry [] (LImm 17) [worker, wrapper]

consumer :: Either String Mach.Object
consumer = do
  let entry = LibraryEntry "consumer" 3 1 [0, 2] [(0, [])] []
  (base, offset) <- Entry.importSlot entry 2
  unit entry [LLoad 0 LGc (LSymbol base) offset] (LReg 0) []

root :: Either String Mach.Object
root = do
  let entry = RootEntry False ["provider"] ["consumer"] [("@fallback", 6)] [("provider", 1), ("provider", 0)]
  (code, value, _) <- Entry.factoryCall "consumer" [(2, 0)] [LImm 37, LImm 39, LImm 47] 0
  unit entry code value []

write :: String -> Either String Mach.Object -> IO ()
write path plan = case plan of
  Left message -> panic message
  Right object -> do
    status <- Mach.writeObject path object
    case status of
      Left message -> panic message
      Right () -> putStrLn path

main :: IO ()
main = do
  write "fused.o" (unit (FusedEntry True) [] (LImm 13) [])
  write "provider.o" provider
  write "consumer.o" consumer
  write "root.o" root
