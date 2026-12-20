{-# LANGUAGE OverloadedStrings #-}
module NativeEntry (main, run) where

import Control.Monad (forM_, unless)
import qualified Bootstrap.LLVM.Build as ABI
import qualified Bootstrap.NCG.Arm64.Select as Select
import qualified Bootstrap.NCG.Object as Obj
import qualified Bootstrap.Native.Entry as Entry
import Bootstrap.Native.LowIR
import Bootstrap.Native.Prepare (NativeEntry(..))
import Bootstrap.Native.Runtime (Signature(..), runtimeSignature)
import Bootstrap.Native.Verify (verifyLow)
import qualified Bootstrap.Types as T
import qualified MLF.Host.Base as H

checked :: T.Either H.String a -> IO a
checked (T.Right result) = pure result
checked (T.Left err) = fail (H.unpack err)

rejected :: T.Either H.String a -> IO ()
rejected (T.Left _) = pure ()
rejected (T.Right _) = fail "invalid entry plan accepted"

verify :: LowFunction -> IO ()
verify fn = do
  let signature name = case H.unpack name of
        "mlf.unit.body" -> T.Just (Signature [] [LGc])
        "mlf_entry" -> T.Just (Signature [] [LGc])
        "provider_init" -> T.Just (Signature [LPtr] [LGc])
        "provider_get" -> T.Just (Signature [LI64] [LGc])
        _ -> runtimeSignature name
  checked (verifyLow signature fn)
  _ <- checked (Select.selectFunction fn)
  pure ()

symbols :: [LowFunction] -> [String]
symbols fs = [H.unpack name | LowFunction name True _ _ _ <- fs]

calls :: LowFunction -> [String]
calls (LowFunction _ _ _ _ blocks) =
  [H.unpack name | LowBlock _ _ code _ <- blocks, LCall _ (LSymbol name) _ <- code]

globals :: NativeEntry -> [(String, H.Int, H.Int)]
globals plan = [(H.unpack name, alignment, bytes)
               | Obj.Static name Obj.Local Obj.Writable alignment [Obj.Zeros bytes] <- Entry.statics plan]

run :: IO ()
run = do
  let fusion = FusedEntry True
      provider = LibraryEntry "provider" 0 2 [] [(0, [1, 0]), (1, [1, 1])] []
      factory = LibraryEntry "provider" 3 1 [0, 2] [(0, [])] []
      root = RootEntry False ["provider"] [] [("@missing", 6)] [("provider", 1)]
      make plan = do
        fs <- checked (Entry.functions plan)
        mapM_ verify fs
        pure fs
      check msg ok = unless ok (fail msg)
      abi = "mlf_require_runtime_v10_abi"
  [start, mainFn] <- make fusion
  check "fused ABI, root and runtime order"
    (symbols [start, mainFn] == ["mlf_entry", "main"] &&
     calls start == [abi, "mlf.unit.body"] && calls mainFn == ["mlf_set_args", "mlf_entry", "mlf_run"])
  [initialize, getter] <- make provider
  check "getter initializes a closed library before indexing its exports"
    (symbols [initialize, getter] == ["provider_init", "provider_get"] &&
     calls initialize == [abi, "mlf_register_roots", "mlf.unit.body"] ++ replicate 4 "mlf_field" &&
     calls getter == ["provider_init"])
  [factoryInit, factoryGet] <- make factory
  check "factory getter requires an initialized crate"
    (calls factoryInit == [abi, "mlf_register_roots", "mlf.unit.body"] && null (calls factoryGet))
  check "physical globals have a root, all import slots and all export slots"
    (globals factory == [("provider_globals", 16, 40), ("provider_state", 4, 4)] &&
     globals root == [("mlf_direct_fallback", 8, 8)] && null (globals fusion))
  (symbol, offset) <- checked (Entry.importSlot factory 2)
  check "live import uses the physical slot" (H.unpack symbol == "provider_globals" && offset == 24)
  rejected (Entry.importSlot factory 1)
  rejected (Entry.importSlot fusion 0)
  check "consumer and producer agree on the unprefixed worker name"
    (H.unpack (Entry.workerSymbol "provider" 4) ==
     H.unpack (Entry.directSymbol (ABI.DirectWorker "@provider_w_4" 2 [0])))
  [stub, rootEntry, _] <- make root
  check "root registers fallbacks before the body and forces the applied wrapper"
    (symbols [stub, rootEntry] == ["missing", "mlf_entry"] &&
     calls rootEntry == [abi, "mlf_register_roots", "mlf.unit.body", "provider_get", "mlf_application", "mlf_force"])
  case stub of
    LowFunction _ _ _ _ [LowBlock _ _ _ (LTail (LSymbol target) args)] ->
      check "six arguments use apply4 then a tail apply2"
        (calls stub == ["mlf_apply4"] && H.unpack target == "mlf_apply2" && length args == 3)
    _ -> fail "expected a tail call from a fallback stub"
  (code, value, next) <- checked (Entry.factoryCall "provider" [(1, 0)] [LReg 0, LReg 1] 2)
  verify (LowFunction "caller" False [(0, LGc), (1, LGc)] [LGc] [LowBlock 0 [] code (LRet [value])])
  case code of
    [LAlloca 2 16 8, LStore LGc (LReg 0) (LReg 2) 0, LStore LGc (LReg 1) (LReg 2) 8,
     LStore LGc (LReg 1) (LSymbol target) 0, LCall [(3, LGc)] (LSymbol initName) [(LPtr, LReg 2)]] ->
       check "factory vector and fallback publication precede initialization"
         (next == 4 && H.unpack target == "mlf_direct_fallback" && H.unpack initName == "provider_init")
    _ -> fail "unexpected factory argument order"
  rejected (Entry.factoryCall "provider" [(1, 0)] [LReg 0] 1)
  rejected (Entry.factoryCall "provider" [(0, -1)] [LReg 0] 1)
  rejected (Entry.factoryCall "provider" [] [] 0)
  forM_ [LibraryEntry "bad" 1 1 [1] [] [], LibraryEntry "bad" 0 1 [] [(0, [2])] [],
         RootEntry False [] [] [] [("bad", -1)], RootEntry False [] [] [("@bad", 0)] []] $
    rejected . Entry.functions

main :: IO ()
main = run
