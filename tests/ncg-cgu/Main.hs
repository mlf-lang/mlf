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
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import qualified Bootstrap.NCG as N
import Bootstrap.NCG.Object
import Bootstrap.NCG.Target
import qualified Bootstrap.Native.Helpers as H
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Lower as Lower
import Bootstrap.Native.Prepare
import Bootstrap.Native.Runtime
import qualified Bootstrap.Native.Verify as Verify
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- Exercise the real specialized stream without requiring a new NativeEntry.
stream :: [LowFunction] -> [Static] -> [(String, Signature)] -> Lower.NativeStream
stream fs ds imports =
  let describe (LowFunction name _ args results _) = (name, Signature (L.map L.snd args) results)
      emit fn next = Right (Lower.Emit fn next)
   in Lower.NativeStream (M.fromList compareString (L.append (L.map describe fs) imports)) (L.foldr emit (Right (Lower.Complete ds [] [])) fs)

unit :: Target -> Maybe String -> Lower.NativeStream -> IO (Either String N.CguEmitResult)
unit t entry input = N.writeCgu (N.cguPlanFor t (N.UnitStream entry (\_ -> False) input))

call :: Int -> String -> [LowValue] -> LowInst
call r sym args = LCall [(r, LGc)] (LSymbol sym) (L.map (\arg -> (LGc, arg)) args)

getter :: String -> (String, Signature)
getter name = (name, Signature [] [LGc])

fn :: String -> Bool -> [LowInst] -> LowValue -> LowFunction
fn name public code result = LowFunction name public [] [LGc] [H.block 0 code (LRet [result])]

address :: String -> LowFunction
address name = LowFunction "address" True [] [LPtr] [H.block 0 [] (LRet [LSymbol name])]

key :: Bool -> String
key first = L.intercalate "" (L.replicate 64 (if first then "a" else "b"))

initialize :: Bool -> String
initialize first = "mlf_u_" ++ key first ++ "_init"

get :: Bool -> String
get first = "mlf_g_" ++ key first

cgu :: Bool -> Int -> Lower.NativeStream
cgu first state =
  let prefix = "mlf_u_" ++ key first
      globals = prefix ++ "_globals"
      status = prefix ++ "_state"
      worker = "mlf.worker.0"
      body = "mlf.unit.body"
      src = if first then LCopy 0 LGc (LImm 29) else call 0 (get True) []
      entry = fn (initialize first) True [call 0 body [], LStore LGc (LReg 0) (LSymbol globals) 0, LStore LI32 (LImm state) (LSymbol status) 0] (LReg 0)
      load = fn (get first) True [LLoad 0 LGc (LSymbol globals) 0] (LReg 0)
      work = LowFunction worker False [(0, LGc)] [LGc] [H.block 0 [call 1 "mlf.force" [LReg 0]] (LRet [LReg 1])]
      code = fn body False [src, call 1 worker [LReg 0], LCall [] (LSymbol "mlf_gc_collect") []] (LReg 1)
      apply = LowFunction ("mlf_c_" ++ key first) True [(0, LGc), (1, LGc), (2, LGc)] [LGc] [H.block 0 [] (LTail (LSymbol "mlf.apply.2") [(LGc, LReg 0), (LGc, LReg 1), (LGc, LReg 2)])]
      local name = Static name Local Writable 8 [Zeros 8]
      desc = Static "mlf.desc.0" Local ReadOnly 8 [Pointer "mlf.curry.step0.2" 0, Pointer worker 0, Pointer "mlf_static_empty_env" 0]
   in stream [entry, load, work, code, apply] [local globals, local status, desc] (if first then [] else [getter (get True)])

glue :: Lower.NativeStream
glue =
  let names = [initialize True, initialize False, get False]
      code = [call 0 (initialize True) [], call 1 (initialize False) [], call 2 (get False) []]
      -- Executed by main.c. Only Win64 needs a synthesized stack probe.
      large = fn "mlf_large_frame" True [LAlloca 0 4096 8, LStore LGc (LImm 29) (LReg 0) 4088, LLoad 1 LGc (LReg 0) 4088] (LReg 1)
   in stream [fn "mlf_entry" True code (LReg 2), large] [] (L.map getter names)

factory :: PreparedNativeUnit
factory =
  let term = IR.CApp (IR.CVar (XName 1 "factory")) (IR.CInt 3)
      bindings = NativeBindings IM.empty (IM.singleton 1 ("provider", 1)) IM.empty IM.empty
      body = prepareBody term M.empty [] WW.emptyCodegenFacts bindings
      root = RootEntry False [] ["provider"] [] []
   in PreparedNativeUnit body root

-- As in ncg-machine's import-vector test, reloading a field after the
-- call distinguishes a verified factory from an ordinary external call.
vector :: Lower.NativeStream
vector =
  let code = [LAlloca 1 16 8, LStore LGc (LReg 0) (LReg 1) 0, LCall [(2, LGc)] (LSymbol "provider_init") [(LPtr, LReg 1)], LLoad 3 LGc (LReg 2) 0, LStore LGc (LReg 0) (LReg 3) 8]
      body = LowFunction "vector" False [(0, LGc)] [LGc] [H.block 0 code (LRet [LReg 3])]
   in stream [body] [] [("provider_init", Signature [LPtr] [LGc])]

check :: Bool -> String -> IO ()
check ok msg = if ok then ioReturn () else panic msg

reject :: String -> IO (Either String N.CguEmitResult) -> IO ()
reject label action = do
  result <- action
  case result of
    Left err -> putStrLn ("reject " ++ label ++ " " ++ err)
    Right _ -> panic ("accepted " ++ label)

guards :: Target -> IO ()
guards target = do
  let run fs ds declarations = unit target Nothing (stream fs ds declarations)
      dataCase fields section = run [] [Static "table" Local section 8 fields] [getter (get True)]
      env n = Pointer "mlf_static_empty_env" n
      missing = [getter (get True)]
      use name = fn "caller" False [call 0 name []] (LReg 0)
      load name offset = fn "read" False [LLoad 0 LGc (LSymbol name) offset] (LReg 0)
      both = [address (get True), use (get True)]
      prefix = "mlf_u_" ++ key True
  reject "unknown" (dataCase [Pointer "unknown" 0] ReadOnly)
  reject "globals" (dataCase [Pointer (prefix ++ "_globals") 0] Writable)
  reject "state" (run [load (prefix ++ "_state") 0] [] [])
  reject "runtime-load-offset" (run [load "mlf_nursery_base" 8] [] [])
  reject "runtime-store-offset" (run [fn "write" False [LStore LGc (LImm 1) (LSymbol "mlf_static_empty_env") (-8)] (LImm 1)] [] [])
  reject "code-in-data" (dataCase [Pointer (get True) 0] ReadOnly)
  reject "runtime-in-data" (dataCase [Pointer "mlf_nursery_base" 0] Writable)
  reject "helper-offset" (dataCase [Pointer "mlf.curry.step0.2" 1] ReadOnly)
  reject "valid-first" (dataCase [env 0, env 8] ReadOnly)
  reject "valid-last" (dataCase [env (-8), env 0] Writable)
  reject "call-address" (run both [] missing)
  reject "address-call" (run (L.reverse both) [] missing)
  reject "missing-call" (run [use (get True)] [] [])
  reject "wrong-signature" (run [use (get True)] [] [(get True, Signature [LGc] [LGc])])
  reject "data-call" (run [use "table"] [Static "table" Local Writable 8 [Zeros 8]] [getter "table"])
  reject "reserved" (run [fn "mlf.force" False [] (LImm 1)] [] [])
  reject "probe-definition" (run [] [Static "___chkstk_ms" Local Writable 8 [Zeros 8]] [])
  reject "probe-call" (run [use "___chkstk_ms"] [] [])
  reject "probe-declaration" (run [use "___chkstk_ms"] [] [getter "___chkstk_ms"])
  reject "non-factory" (unit target Nothing vector)
  case N.cguPlanFor target (N.UnitStream Nothing (N.factoryInitializers factory) vector) of
    Left err -> panic err
    Right _ -> ioReturn ()
  reject "export-data" (run [] [Static "external" Exported Writable 8 [Zeros 8]] [])
  reject "entry" (unit target (Just "mlf.unit.body") (cgu True 2))
  reject "unknown-root" (N.emitSharedHelpersObject target ["mlf.apply.2", "unknown"])
  reject "runtime-root" (N.emitSharedHelpersObject target ["mlf_force"])
  reject "private-root" (N.emitSharedHelpersObject target ["mlf.force.enter"])
  reject "private-call" (run [fn "invoke" True [call 0 "mlf.apply.2.multi" [LImm 1, LImm 1, LImm 1]] (LReg 0)] [] [])

names :: [String] -> String
names xs = L.intercalate "," xs

-- Check the public signatures from both sides of the object boundary.
checkSignature :: (String, Signature) -> IO ()
checkSignature (name, Signature args results) =
  let known = case H.helperSignature name of
        Just sig -> Just sig
        Nothing -> case runtimeSignature name of
          Just sig -> Just sig
          Nothing -> L.lookup eqString name (L.append [("provider_init", Signature [LPtr] [LGc]), ("___chkstk_ms", Signature [] [])] (L.map getter [get True, get False, initialize True, initialize False, "mlf_entry"]))
   in case known of
        Nothing -> ioReturn ()
        Just (Signature params returns) ->
          check (Verify.sameTypes args params && Verify.sameTypes results returns) ("wrong signature for " ++ name)

emit :: String -> IO (Either String N.CguEmitResult) -> IO [String]
emit label action = do
  result <- action
  case result of
    Left msg -> panic (label ++ ": " ++ msg)
    Right (N.CguEmitResult bytes defs imports calls addresses funcs size entry) -> do
      status <- writeByteFileOrError (label ++ ".o") bytes
      check (eqString status "") status
      let pubs =
            L.concatMap
              ( \(n, v, _) -> case v of
                  Exported -> [n]
                  Local -> []
              )
              defs
          start = case entry of
            Just sym -> sym
            Nothing -> ""
          ordered xs = eqString (names xs) (names (S.toAscList (S.fromList compareString xs)))
          defined = L.map (\(n, _, _) -> n) defs
          refs = L.map L.fst imports
      check (L.all ordered [calls, addresses, defined, refs]) ("unsorted manifest " ++ label)
      L.mapM_ checkSignature imports
      L.mapM_ (\(n, _, sig) -> checkSignature (n, sig)) defs
      putStrLn (L.intercalate "|" [label, showInt funcs, showInt size, start, names calls, names addresses, names pubs, names defined, names refs])
      ioReturn calls

-- Both branches remain local. The call after the indexed load forces
-- a stack-map return PC after both late folds, on all four targets.
indexedRead :: LowFunction
indexedRead =
  LowFunction
    "read_checked"
    False
    [(0, LPtr), (1, LI64), (2, LI64)]
    [LGc]
    [ LowBlock
        0
        []
        [ LBin 3 LI64 LAShr (LReg 1) (LImm 1),
          LUnary 4 LI1 (LTrunc LI64) (LReg 1),
          LCmp 5 LI64 LULt (LReg 3) (LReg 2),
          LBin 6 LI1 LAnd (LReg 4) (LReg 5)
        ]
        (LBranch (LReg 6) (LowEdge 1 []) (LowEdge 2 [])),
      LowBlock
        1
        []
        [ LBin 7 LI64 LShl (LReg 3) (LImm 3),
          LBin 8 LPtr LAdd (LReg 0) (LReg 7),
          LLoad 9 LGc (LReg 8) 0,
          call 10 "mlf.force.deferred" [LReg 9]
        ]
        (LRet [LReg 9]),
      LowBlock 2 [] [] (LRet [LImm 1])
    ]

-- Both floating accesses precede the call. Its return PC moves when they
-- fold, but the original LGc argument must still be a root at the call.
indexedDouble :: LowFunction
indexedDouble =
  LowFunction
    "copy_double"
    False
    [(0, LPtr), (1, LI64), (2, LI64), (3, LGc)]
    [LGc]
    [ LowBlock
        0
        []
        [ LBin 4 LI64 LShl (LReg 1) (LImm 3),
          LBin 5 LPtr LAdd (LReg 0) (LReg 4),
          LLoad 6 LF64 (LReg 5) 0,
          LBin 7 LI64 LShl (LReg 2) (LImm 3),
          LBin 8 LPtr LAdd (LReg 0) (LReg 7),
          LStore LF64 (LReg 6) (LReg 8) 0,
          call 9 "mlf.force.deferred" [LReg 3]
        ]
        (LRet [LReg 3])
    ]

exercise :: Target -> Bool -> IO ()
exercise target edit =
  let member first state = unit target (Just (initialize first)) (cgu first state)
      save label = emit (targetTriple target ++ "." ++ label)
   in if edit
        then do
          _ <- save "edited" (member True 3)
          ioReturn ()
        else do
          guards target
          let prepared = PreparedNativeUnit (prepareBody (IR.CInt 3) M.empty [] WW.emptyCodegenFacts emptyBindings) (FusedEntry False)
              mixed = stream [indexedRead, indexedDouble, address "mlf.force.deferred", fn "invoke" True [call 0 "mlf.force.deferred" [LImm 1]] (LReg 0)] [Static "rw" Local Writable 8 [Pointer "mlf.curry.step0.env" 0]] []
          _ <- save "prepared" (N.emitUnitExternalHelpers (N.CguEmitOptions target (Just "mlf_entry")) prepared)
          _ <- save "factory" (N.emitUnitExternalHelpers (N.CguEmitOptions target (Just "mlf_entry")) factory)
          _ <- save "mixed" (unit target Nothing mixed)
          _ <- save "leaf" (unit target Nothing (stream [] [] []))
          _ <- save "empty" (N.emitSharedHelpersObject target [])
          a <- save "provider" (member True 2)
          b <- save "consumer" (member False 2)
          c <- save "glue" (unit target (Just "mlf_entry") glue)
          let roots = L.concat [a, b, c]
          _ <- save "mlf_helpers" (N.emitSharedHelpersObject target roots)
          _ <- save "canonical" (N.emitSharedHelpersObject target (S.toAscList (S.fromList compareString roots)))
          ioReturn ()

main :: IO ()
main = do
  count <- getArgCount
  L.mapM_ (\t -> exercise t (count > 0)) supportedTargets
