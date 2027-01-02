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
      -- Force a fresh thunk which runs a major collection. Both FP
      -- operands and the tagged expected value cross the cold call.
      live =
        LowFunction
          "mlf_live_fp"
          True
          [(0, LGc), (1, LF64), (2, LF64), (3, LGc)]
          [LI64]
          [ H.block 0 [LCmp 4 LGc LEq (LReg 0) (LImm 1)] (LBranch (LReg 4) (LowEdge 1 []) (LowEdge 2 [])),
            H.block 1 [] (LRet [LImm 0]),
            H.block
              2
              [ call 5 "mlf.force.deferred" [LReg 0],
                LCmp 6 LGc LEq (LReg 5) (LReg 3),
                LUnary 7 LI64 (LBitcast LF64) (LReg 1),
                LUnary 8 LI64 (LBitcast LF64) (LReg 2),
                LSelect 9 LI64 (LReg 6) (LReg 7) (LReg 8)
              ]
              (LRet [LReg 9])
          ]
      -- #702 Stage 3B: private dual-return workers crossing real GC safepoints
      -- (both inside callee and in caller while holding the returned pair).
      dualWorkerGcF =
        LowFunction
          "mlf.dual.gc_f64"
          False
          [(0, LGc), (1, LF64), (2, LGc)]
          [LGc, LF64]
          [H.block 0 [call 3 "mlf.force.deferred" [LReg 2]] (LRet [LReg 0, LReg 1])]
      dualWorkerFGc =
        LowFunction
          "mlf.dual.f64_gc"
          False
          [(0, LF64), (1, LGc), (2, LGc)]
          [LF64, LGc]
          [H.block 0 [call 3 "mlf.force.deferred" [LReg 2]] (LRet [LReg 0, LReg 1])]
      dualWorkerGcI =
        LowFunction
          "mlf.dual.gc_i64"
          False
          [(0, LGc), (1, LI64), (2, LGc)]
          [LGc, LI64]
          [H.block 0 [call 3 "mlf.force.deferred" [LReg 2]] (LRet [LReg 0, LReg 1])]
      dualWorkerFF =
        LowFunction
          "mlf.dual.f64_f64"
          False
          [(0, LF64), (1, LF64), (2, LGc)]
          [LF64, LF64]
          [H.block 0 [call 3 "mlf.force.deferred" [LReg 2]] (LRet [LReg 1, LReg 0])]
      dualCallerGcF =
        LowFunction
          "mlf_dual_gc_f64"
          True
          [(0, LGc), (1, LF64), (2, LGc), (3, LGc), (4, LPtr)]
          [LGc]
          [ H.block
              0
              [ LCall [(5, LGc), (6, LF64)] (LSymbol "mlf.dual.gc_f64") [(LGc, LReg 0), (LF64, LReg 1), (LGc, LReg 2)],
                call 7 "mlf.force.deferred" [LReg 3],
                LUnary 8 LI64 (LBitcast LF64) (LReg 6),
                LStore LI64 (LReg 8) (LReg 4) 0
              ]
              (LRet [LReg 5])
          ]
      dualCallerFGc =
        LowFunction
          "mlf_dual_f64_gc"
          True
          [(0, LF64), (1, LGc), (2, LGc), (3, LGc), (4, LPtr)]
          [LGc]
          [ H.block
              0
              [ LCall [(5, LF64), (6, LGc)] (LSymbol "mlf.dual.f64_gc") [(LF64, LReg 0), (LGc, LReg 1), (LGc, LReg 2)],
                call 7 "mlf.force.deferred" [LReg 3],
                LUnary 8 LI64 (LBitcast LF64) (LReg 5),
                LStore LI64 (LReg 8) (LReg 4) 0
              ]
              (LRet [LReg 6])
          ]
      dualCallerGcI =
        LowFunction
          "mlf_dual_gc_i64"
          True
          [(0, LGc), (1, LI64), (2, LGc), (3, LGc), (4, LPtr)]
          [LGc]
          [ H.block
              0
              [ LCall [(5, LGc), (6, LI64)] (LSymbol "mlf.dual.gc_i64") [(LGc, LReg 0), (LI64, LReg 1), (LGc, LReg 2)],
                call 7 "mlf.force.deferred" [LReg 3],
                LStore LI64 (LReg 6) (LReg 4) 0
              ]
              (LRet [LReg 5])
          ]
      dualCallerFF =
        LowFunction
          "mlf_dual_f64_f64"
          True
          [(0, LF64), (1, LF64), (2, LGc), (3, LGc), (4, LPtr)]
          [LI64]
          [ H.block
              0
              [ LCall [(5, LF64), (6, LF64)] (LSymbol "mlf.dual.f64_f64") [(LF64, LReg 0), (LF64, LReg 1), (LGc, LReg 2)],
                call 7 "mlf.force.deferred" [LReg 3],
                LUnary 8 LI64 (LBitcast LF64) (LReg 5),
                LUnary 9 LI64 (LBitcast LF64) (LReg 6),
                LStore LI64 (LReg 8) (LReg 4) 0,
                LStore LI64 (LReg 9) (LReg 4) 8
              ]
              (LRet [LImm 1])
          ]
      providerFns =
        [ entry,
          load,
          work,
          code,
          apply,
          live,
          dualWorkerGcF,
          dualWorkerFGc,
          dualWorkerGcI,
          dualWorkerFF,
          dualCallerGcF,
          dualCallerFGc,
          dualCallerGcI,
          dualCallerFF
        ]
   in stream (if first then providerFns else [entry, load, work, code, apply]) [local globals, local status, desc] (if first then [] else [getter (get True)])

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
  L.mapM_ cleanChecks supportedTargets
  count <- getArgCount
  L.mapM_ (\t -> exercise t (count > 0)) supportedTargets

-- No matching on helper names. Feed the same cleaned graphs to all four
-- emitters, including the trap, overflow and collecting paths.
cleanChecks :: Target -> IO ()
cleanChecks target = do
  let edge i = LowEdge i []
      ret = LRet [LImm 12]
      raw v = LUnary v LI64 (LBitcast LGc) (LReg 0)
      index v a =
        [ LLoad v LI64 (LReg a) 0,
          raw (v + 1),
          LBin (v + 2) LI64 LAShr (LReg (v + 1)) (LImm 1),
          LUnary (v + 3) LI1 (LTrunc LI64) (LReg (v + 1)),
          LCmp (v + 4) LI64 LULt (LReg (v + 2)) (LReg v),
          LBin (v + 5) LI1 LAnd (LReg (v + 3)) (LReg (v + 4))
        ]
      array mid =
        LowFunction
          "checked"
          False
          [(0, LGc), (1, LPtr)]
          [LGc]
          [ H.block 5 (index 2 1) (LBranch (LReg 7) (edge 4) (edge 3)),
            H.block 3 [] LTrap,
            H.block 4 (L.append mid (LCopy 8 LPtr (LReg 1) : index 9 8)) (LBranch (LReg 14) (edge 2) (edge 1)),
            H.block 1 [] LTrap,
            H.block 2 [LOverflow 15 16 LAdd (LReg 10) (LImm 2), LUnary 17 LGc (LBitcast LI64) (LReg 15)] (LBranch (LReg 16) (edge 3) (edge 0)),
            H.block 0 [] (LRet [LReg 17])
          ]
      clean f = case N.cleanLow f of
        out@(LowFunction _ _ _ _ bs) -> case N.validate M.empty out of
          Left err -> panic err
          Right () -> bs
      store = LStore LI64 (LImm 1) (LReg 1) 0
      collect = LCall [] (LSymbol "mlf_gc_collect") []
      loads op = case op of
        LLoad _ _ _ _ -> True
        _ -> False
      shifts op = case op of
        LBin _ _ LAShr _ _ -> True
        _ -> False
      barrier mid n = case clean (array mid) of
        [_, _, LowBlock 4 _ body (LBranch (LReg 13) _ _), LowBlock 1 _ _ LTrap, _, _] ->
          L.length (L.filter loads body) == 1 && L.length (L.filter shifts body) == n
        _ -> False
  case clean (array []) of
    [LowBlock 5 _ _ (LBranch (LReg 7) _ (LowEdge 3 [])), LowBlock 3 _ _ LTrap, LowBlock 4 _ body (LJump (LowEdge 2 [])), LowBlock 2 _ (LOverflow _ _ _ _ _ : _) (LBranch (LReg 16) _ _), _] ->
      check (L.null (L.filter loads body) && L.null (L.filter shifts body)) "redundant array access"
    _ -> panic "lost first trap or overflow"
  check (barrier [store] 0 && barrier [LAlloca 18 8 8] 0 && barrier [collect] 1) "invalid knowledge across effects"
  let go = LowEdge 2 [LImm 12, LReg 0]
      args =
        LowFunction
          "arguments"
          False
          [(0, LGc), (1, LI1)]
          [LGc]
          [ H.block 0 [LCopy 4 LGc (LImm 12)] (LBranch (LReg 1) go (edge 1)),
            H.block 1 [] (LSwitch LI1 (LReg 1) [(0, go), (1, edge 3)] go),
            LowBlock 2 [(2, LGc), (3, LGc)] [] (LRet [LReg 3]),
            H.block 3 [] (LJump go)
          ]
  case clean args of
    [LowBlock _ _ [] (LBranch _ (LowEdge _ [LReg 0]) _), LowBlock _ _ _ (LSwitch _ _ [(0, LowEdge 2 [LReg 0]), (1, LowEdge 3 [])] (LowEdge 2 [LReg 0])), LowBlock _ [(3, LGc)] _ _, LowBlock _ _ _ (LJump (LowEdge _ [LReg 0]))] -> ioReturn ()
    _ -> panic "unused block arguments"
  let test d k = [raw d, LBin (d + 1) LI64 LAnd (LReg d) (LImm k), LCmp (d + 2) LI64 LNe (LReg (d + 1)) (LImm 0)]
      diamond mask miss =
        LowFunction
          "diamond"
          False
          [(0, LGc), (1, LI1)]
          [LGc]
          [ H.block 0 (test 2 mask) (LBranch (LReg 4) (edge 1) (edge miss)),
            H.block 1 [] (LBranch (LReg 1) (edge 2) (edge 3)),
            H.block 2 [collect] (LJump (edge 3)),
            H.block 3 (test 5 1) (LBranch (LReg 7) (edge 4) (edge 5)),
            H.block 4 [] ret,
            H.block 5 [] LTrap
          ]
      folded f = case clean f of
        _ : _ : _ : LowBlock 3 _ _ (LJump (LowEdge 4 [])) : _ -> True
        _ -> False
  check (folded (diamond 1 5) && L.not (folded (diamond 15 5)) && L.not (folded (diamond 1 3))) "unsound tag implication"
  let bump body =
        LowFunction
          "cursor"
          False
          []
          [LGc]
          [ H.block 0 [] (LTryBump 16 1 1 2),
            LowBlock 1 [(0, LPtr)] body ret,
            H.block 2 [] LTrap
          ]
      initialized = bump [LStore LI64 (LImm 268) (LReg 0) 0, LStore LGc (LImm 1) (LReg 0) 8]
  -- A literally unused cursor is structurally protected, but the verifier
  -- still requires initialization before a successful reservation can exit.
  case N.cleanLow (bump []) of
    f@(LowFunction _ _ _ _ [_, LowBlock 1 [(0, LPtr)] [] _, _]) -> case N.validate M.empty f of
      Left _ -> ioReturn ()
      Right () -> panic "accepted an uninitialized reservation"
    _ -> panic "lost implicit cursor"
  case clean initialized of
    [_, LowBlock 1 [(0, LPtr)] _ _, _] -> ioReturn ()
    _ -> panic "invalid initialized cursor"
  let shared v =
        if v == 33
          then []
          else LBin v LI1 LAnd (LReg (v - 1)) (LReg (v - 1)) : shared (v + 1)
      dag =
        LowFunction
          "conjunction"
          False
          [(0, LGc)]
          [LGc]
          [ H.block 0 (raw 1 : LUnary 2 LI1 (LTrunc LI64) (LReg 1) : shared 3) (LBranch (LReg 32) (edge 1) (edge 3)),
            H.block 1 (test 33 1) (LBranch (LReg 35) (edge 2) (edge 3)),
            H.block 2 [] ret,
            H.block 3 [] LTrap
          ]
  case clean dag of
    [LowBlock 0 _ _ (LBranch (LReg 32) _ _), LowBlock 1 _ _ (LJump (LowEdge 2 [])), _, _] -> ioReturn ()
    _ -> panic "lost odd fact in shared conjunction"
  let branch v i = LBranch (LReg v) (edge i) (edge 6)
      trap = H.block 6 [] LTrap
      result i v = H.block i [] (LRet [LReg v])
      scalar name ps main = LowFunction name False ps [LI64] (L.append main [trap])
      trunc d x = LUnary d LI1 (LTrunc LI64) (LReg x)
      shift d x = LBin d LI64 LAShr (LReg x) (LImm 1)
      -- Each comparison adds a distinct bound to the same index.
      chain i =
        if i == 64
          then []
          else
            let n = 3 + 3 * i
             in LLoad n LI64 (LReg 1) (8 * i)
                  : LCmp (n + 1) LI64 LULt (LReg 0) (LReg n)
                  : LBin (n + 2) LI1 LAnd (LReg (n - 1)) (LReg (n + 1))
                  : chain (i + 1)
      bounds =
        scalar
          "bounds"
          [(0, LI64), (1, LPtr)]
          [ H.block 0 (trunc 2 0 : chain 0) (branch 194 1),
            H.block 1 [LCmp 195 LI64 LULt (LReg 0) (LReg 3)] (branch 195 2),
            result 2 0
          ]
      early =
        scalar
          "opaque"
          [(0, LGc)]
          [ H.block 0 [raw 1, shift 2 1, trunc 3 1] (branch 3 1),
            H.block 1 [shift 4 1] (LRet [LReg 4])
          ]
  case clean bounds of
    [_, LowBlock 1 _ [] (LJump (LowEdge 2 [])), _, _] -> ioReturn ()
    _ -> panic "lost shared index bounds"
  case clean early of
    [_, LowBlock 1 _ [LBin 4 LI64 LAShr _ _] (LRet [LReg 4]), _] -> ioReturn ()
    _ -> panic "reused opaque shift"
  let inputs = [(0, LGc), (1, LI1), (2, LI64)]
      tag = [raw 3, trunc 4 3]
      checked v = [shift 6 v, trunc 7 v, LCmp 8 LI64 LULt (LReg 6) (LReg 2), LBin 9 LI1 LAnd (LReg 7) (LReg 8)]
      indirect =
        scalar
          "indirect"
          inputs
          [ H.block 0 tag (LJump (edge 1)),
            H.block 1 [] (branch 4 2),
            H.block 2 (raw 5 : checked 5) (branch 9 3),
            result 3 6
          ]
      join name rest =
        scalar
          name
          inputs
          (H.block 0 tag (branch 4 1) : H.block 1 [] (LBranch (LReg 1) (edge 2) (edge 3)) : H.block 2 [] (LJump (edge 3)) : rest)
      old = join "view" [H.block 3 (checked 3) (branch 9 4), result 4 6]
      select = [LSelect 8 LGc (LReg 1) (LReg 0) (LImm 1), LUnary 9 LI64 (LBitcast LGc) (LReg 8), shift 10 9]
      guarded = join "guarded" [H.block 3 [raw 5, trunc 6 5] (branch 6 4), H.block 4 select (LRet [LReg 10])]
      grandchild = join "grandchild" [H.block 3 (test 5 1) (branch 7 4), H.block 4 [] (LJump (edge 5)), H.block 5 select (LRet [LReg 10])]
      intact bs = case L.reverse bs of
        _ : _ : LowBlock _ _ code (LBranch (LReg 9) _ _) : _ -> case L.reverse code of
          LBin 9 LI1 LAnd _ _ : LCmp 8 LI64 LULt _ _ : LUnary 7 LI1 (LTrunc LI64) _ : LBin 6 LI64 LAShr _ _ : _ -> True
          _ -> False
        _ -> False
      kept f = case clean f of
        _ : _ : _ : LowBlock 3 _ _ (LBranch _ _ _) : _ -> True
        _ -> False
  check (intact (clean indirect) && intact (clean old)) "lost checked unbox"
  check (kept guarded && kept grandchild) "lost local guard for select"
  let header d = LLoad d LI8 (LReg 1) (0 - 8)
      box name ps prefix =
        scalar
          name
          ps
          [ H.block 0 (L.append prefix [raw 3, LUnary 4 LI64 (LBitcast LGc) (LReg 1), LBin 5 LI64 LAnd (LReg 4) (LImm 15), LCmp 6 LI64 LEq (LReg 5) (LImm 8), trunc 7 3, LBin 8 LI1 LAnd (LReg 6) (LReg 7)]) (branch 8 1),
            H.block 1 [header 9, LCmp 10 LI8 LEq (LReg 9) (LImm 6)] (branch 10 2),
            H.block 2 [LLoad 11 LI64 (LReg 1) 0, raw 12, LBin 13 LI64 LAdd (LReg 11) (LReg 12)] (LRet [LReg 13])
          ]
      small = box "small" [(0, LGc), (2, LI1)] [LSelect 1 LGc (LReg 2) (LImm 1) (LImm 3)]
      repeated = box "header" [(0, LGc), (1, LGc)] [header 14]
      two f = case clean f of
        [_, LowBlock 1 _ [LLoad 9 LI8 _ _, LCmp 10 LI8 LEq (LReg 9) _] _, _, _] -> True
        _ -> False
      reload name body c =
        scalar
          name
          [(0, LPtr)]
          [ H.block 0 (LLoad 1 LGc (LReg 0) 0 : LUnary 2 LI64 (LBitcast LGc) (LReg 1) : body) (branch c 1),
            H.block 1 [LLoad 5 LGc (LReg 0) 0, LLoad 6 LI64 (LReg 5) 0] (LRet [LReg 6])
          ]
      odd = reload "odd" [trunc 3 2] 3
      even = reload "even" [LBin 3 LI64 LAnd (LReg 2) (LImm 7), LCmp 4 LI64 LEq (LReg 3) (LImm 4)] 4
      fresh f = case clean f of
        [_, LowBlock 1 _ [LLoad 5 LGc _ _, LLoad 6 LI64 (LReg 5) _] _, _] -> True
        _ -> False
  check (two small && two repeated) "changed INTEGER header proof"
  check (fresh odd && fresh even) "reused locally refined handle"
  let aliases name body =
        scalar
          name
          [(0, LPtr)]
          [ H.block 0 [LLoad 1 LGc (LReg 0) 0, LLoad 2 LGc (LReg 0) 0, LUnary 3 LI64 (LBitcast LGc) (LReg 2), trunc 4 3] (branch 4 1),
            H.block 1 body (LRet [LReg 6])
          ]
      preBranchAlias = aliases "preBranch" [LLoad 6 LI64 (LReg 1) 0]
      aliasedReload = aliases "aliases" [LLoad 5 LGc (LReg 0) 0, LLoad 6 LI64 (LReg 5) 0]
      view d v = LUnary d LI64 (LBitcast LGc) (LReg v)
      proof = H.block 5 [view 16 15, trunc 17 16] (branch 17 0)
      foldedAndReload =
        scalar
          "nestedReload"
          [(0, LPtr), (1, LI1), (15, LGc)]
          [ proof,
            H.block 0 [view 18 15, trunc 19 18, LLoad 2 LGc (LReg 0) 0, LUnary 3 LI64 (LBitcast LGc) (LReg 2), trunc 4 3, LBin 5 LI1 LAnd (LReg 19) (LReg 4), LBin 6 LI1 LAnd (LReg 1) (LReg 5)] (branch 6 1),
            H.block 1 [LLoad 7 LGc (LReg 0) 0, LLoad 8 LI64 (LReg 7) 0] (LRet [LReg 8])
          ]
      less d = LCmp d LI64 LULt (LReg 1) (LReg 2)
      foldedAnd =
        scalar
          "nested"
          [(0, LGc), (1, LI64), (2, LI64), (3, LI1), (15, LGc)]
          [ proof,
            H.block 0 [view 18 15, trunc 19 18, raw 4, trunc 5 4, less 6, LBin 7 LI1 LAnd (LReg 5) (LReg 6), LBin 8 LI1 LAnd (LReg 19) (LReg 7), LBin 9 LI1 LAnd (LReg 3) (LReg 8)] (branch 9 1),
            H.block 1 [raw 10, trunc 11 10, less 12, LBin 13 LI1 LAnd (LReg 11) (LReg 12)] (branch 13 2),
            H.block 2 [shift 14 10] (LRet [LReg 14])
          ]
  case clean preBranchAlias of
    [LowBlock 0 _ (LLoad 1 LGc _ _ : LLoad 2 LGc _ _ : _) _, LowBlock 1 _ [LLoad 6 LI64 (LReg 1) _] _, _] -> ioReturn ()
    _ -> panic "merged handles before refinement"
  case clean foldedAndReload of
    [_, LowBlock 0 _ body _, LowBlock 1 _ [LLoad 7 LGc _ _, LLoad 8 LI64 (LReg 7) _] _, _] -> case L.reverse body of
      LBin 6 LI1 LAnd (LReg 1) (LReg 4) : _ -> ioReturn ()
      _ -> panic "lost nested conjunction"
    _ -> panic "merged reload after rewriting conjunction"
  case clean foldedAnd of
    [_, _, LowBlock 1 _ _ (LJump (LowEdge 2 [])), _, _] -> ioReturn ()
    _ -> panic "lost facts after rewriting conjunction"
  let bad ps i qs = LowFunction "arity" False [] [LGc] [LowBlock 0 ps [] (LJump (edge i)), LowBlock i qs [] ret]
      malformed f = case N.cleanLow f of
        out@(LowFunction _ _ _ _ [LowBlock _ ps _ _, LowBlock _ qs _ _]) -> case N.validate M.empty out of
          Left _ -> L.length ps + L.length qs == 1
          Right () -> False
        _ -> False
      unused = [(0, LGc)]
      same =
        LowFunction
          "same"
          False
          [(0, LGc)]
          [LGc]
          [ H.block 0 (test 1 1) (LBranch (LReg 3) (edge 1) (edge 1)),
            H.block 1 (test 4 1) (branch 6 2),
            H.block 2 [] ret,
            trap
          ]
      distinct =
        LowFunction
          "distinct"
          False
          [(0, LPtr)]
          [LI64]
          [ H.block 0 [LLoad 1 LI64 (LReg 0) 0] (LJump (edge 1)),
            H.block 1 [LLoad 2 LPtr (LReg 0) 0, LLoad 3 LF64 (LReg 0) 0] (LRet [LReg 1])
          ]
  check (malformed (bad [] 1 unused) && malformed (bad unused 1 []) && malformed (bad [] 0 unused)) "repaired invalid input"
  case clean same of
    [_, LowBlock 1 _ _ (LBranch (LReg 6) _ _), _, _] -> ioReturn ()
    _ -> panic "refined a shared destination"
  case clean distinct of
    [_, LowBlock 1 _ [LLoad _ LPtr _ _, LLoad _ LF64 _ _] _] -> ioReturn ()
    _ -> panic "reused load of different type"
  let masked v d = [LBin d LI64 LAnd (LReg v) (LImm 7), LCmp (d + 1) LI64 LEq (LReg d) (LImm 4)]
      boxWord d w = LUnary d LGc (LBitcast LI64) (LReg w)
      literalAnd =
        LowFunction
          "literalAnd"
          False
          [(0, LGc), (1, LI64)]
          [LGc]
          [ H.block 0 (view 2 0 : L.append (masked 2 3) [LBin 5 LI1 LAnd (LImm 1) (LReg 4), trunc 6 1, LBin 7 LI1 LAnd (LReg 5) (LReg 6)]) (LBranch (LReg 7) (edge 1) (edge 2)),
            H.block 1 [boxWord 8 2] (LRet [LReg 8]),
            result 2 0
          ]
      joinGuard =
        LowFunction
          "joinGuard"
          False
          [(0, LGc), (1, LGc)]
          [LGc]
          [ H.block 0 [view 2 1, raw 3, trunc 4 3] (LBranch (LReg 4) (edge 1) (edge 4)),
            H.block 1 [raw 5, trunc 6 5] (LBranch (LReg 6) (edge 2) (edge 3)),
            H.block 2 (masked 2 7) (LBranch (LReg 8) (edge 3) (edge 4)),
            H.block 3 [boxWord 9 2] (LRet [LReg 9]),
            result 4 1
          ]
      rawPair =
        scalar
          "rawPair"
          [(0, LGc), (1, LGc), (2, LGc), (3, LI1), (4, LI64)]
          [ H.block 0 (raw 5 : masked 5 6) (branch 7 1),
            H.block 1 [LSelect 8 LGc (LReg 3) (LReg 0) (LReg 1), view 9 8, view 10 2, LBin 11 LI64 LAnd (LReg 9) (LReg 10), trunc 12 11] (branch 12 2),
            H.block 2 [view 13 2, shift 14 13, trunc 15 13, LCmp 16 LI64 LULt (LReg 14) (LReg 4), LBin 17 LI1 LAnd (LReg 15) (LReg 16)] (branch 17 3),
            result 3 14
          ]
      badDeadEdge =
        LowFunction
          "badEdge"
          False
          [(0, LGc), (1, LPtr)]
          [LGc]
          [ H.block 0 [LLoad 2 LI64 (LReg 1) 0, raw 3, trunc 4 3] (branch 4 1),
            H.block 1 [LLoad 5 LI64 (LReg 1) 0, raw 6, trunc 7 6] (LBranch (LReg 7) (edge 2) (LowEdge 6 [LImm 1])),
            H.block 2 [] ret,
            trap
          ]
      literal op = case op of
        LBin _ LI1 LAnd (LImm 1) _ -> True
        _ -> False
  case clean literalAnd of
    LowBlock 0 _ body _ : _ -> check (L.any literal body) "exposed literal conjunction guard"
    _ -> panic "missing literal conjunction"
  -- Removing the second edge into block 3 exposes a new guard on h.
  case N.cleanLowResult joinGuard of
    (True, LowFunction _ _ _ _ (_ : LowBlock 1 _ _ (LJump (LowEdge 2 [])) : _)) -> ioReturn ()
    _ -> panic "expected changed join"
  case N.cleanLowResult badDeadEdge of
    (False, out@(LowFunction _ _ _ _ (_ : LowBlock 1 _ (LLoad 5 _ _ _ : _) (LBranch _ _ (LowEdge 6 [LImm 1])) : _))) -> case N.validate M.empty out of
      Left _ -> ioReturn ()
      Right () -> panic "accepted excess edge argument"
    _ -> panic "hid malformed edge"
  let casts name code = LowFunction name False [] [LGc] [H.block 0 code (LJump (edge 1)), H.block 1 [] ret]
      toGc = LUnary 1 LGc (LBitcast LPtr) (LReg 0)
      staticAddress = casts "staticAddress" [LBin 0 LPtr LAdd (LSymbol "staticAddress") (LImm 8), toGc]
      frameAddress = casts "frameAddress" [LAlloca 0 8 8, toGc]
      integerAddress = casts "integerAddress" [LUnary 0 LPtr (LBitcast LI64) (LImm 0)]
      plan f = N.cguPlanFor target (N.UnitStream Nothing (\_ -> False) (stream [f] [] []))
      rejected f = case plan f of
        Left _ -> True
        Right _ -> False
  case (clean staticAddress, clean frameAddress, clean integerAddress) of
    ([LowBlock 0 _ [LBin _ LPtr _ _ _] _, _], [LowBlock 0 _ [_, LUnary _ LGc (LBitcast LPtr) _] _, _], [LowBlock 0 _ [LUnary _ LPtr (LBitcast LI64) _] _, _]) -> check (rejected frameAddress && rejected integerAddress) "accepted invalid dead cast"
    _ -> panic "wrong dead pointer cast"
  -- The post-call comparison keeps the owner of the derived address live.
  let derivedWitness =
        LowFunction
          "derivedWitness"
          False
          [(0, LGc)]
          [LI64]
          [ H.block 0 [LBin 1 LPtr LAdd (LReg 0) (LImm 8)] (LJump (edge 1)),
            H.block 1 [collect, LCmp 2 LGc LEq (LReg 0) (LImm 1), LLoad 3 LI64 (LReg 1) 0] (LRet [LReg 3])
          ]
      reads = [LLoad 3 LI64 (LReg 0) 0, LLoad 4 LI64 (LReg 0) 0]
      barrierTail =
        LowFunction
          "barrierTail"
          False
          [(0, LPtr), (1, LGc)]
          []
          [ H.block 0 reads (LJump (edge 1)),
            H.block 1 [LBin 2 LPtr LAdd (LReg 0) (LImm 8), LStore LGc (LReg 1) (LReg 2) 0, LCall [] (LSymbol "mlf.wb.slot") [(LPtr, LReg 0), (LPtr, LReg 2), (LGc, LReg 1)], LCmp 5 LGc LEq (LReg 1) (LImm 1)] (LRet [])
          ]
      alignedFrame =
        LowFunction
          "alignedFrame"
          False
          [(0, LPtr)]
          [LGc]
          [ H.block 0 (LAlloca 1 4 4 : reads) (LBranch (LImm 1) (edge 2) (edge 1)),
            H.block 1 [LAlloca 2 4 4] ret,
            H.block 2 [LAlloca 5 8 4, LStore LGc (LImm 1) (LReg 5) 0] ret
          ]
      badGcLiteralCast = casts "badGcLiteralCast" [LUnary 0 LI64 (LBitcast LGc) (LImm 8)]
      direct f = case target of
        TargetDarwinArm64 -> L.mapEither (\_ -> ()) (N.emitFunction M.empty N.start f)
        TargetLinuxArm64 -> L.mapEither (\_ -> ()) (N.emitElfFunction M.empty N.startElf f)
        TargetLinuxX86_64 -> L.mapEither (\_ -> ()) (N.emitX86ElfFunction M.empty N.startX86Elf f)
        TargetWindowsX86_64 -> L.mapEither (\_ -> ()) (N.emitX86CoffFunction M.empty N.startX86Coff f)
      expectRetry f = case direct f of
        Left err -> panic err
        Right () -> ioReturn ()
  let step bin a b =
        LowFunction
          "step"
          False
          [(0, LI64)]
          [LI64]
          [ H.block 0 [LOverflow 1 2 bin a b] (LBranch (LReg 2) (edge 1) (edge 2)),
            H.block 1 [] LTrap,
            H.block 2 [LSelect 3 LI64 (LReg 2) (LImm 42) (LReg 1)] (LRet [LReg 3])
          ]
      identities = [step LAdd (LReg 0) (LImm 0), step LAdd (LImm 0) (LReg 0), step LSub (LReg 0) (LImm 0)]
      identity fn = case clean fn of
        [LowBlock 0 [] [] (LJump (LowEdge 2 [])), LowBlock 2 [] [LSelect 3 LI64 (LImm 0) (LImm 42) (LReg 0)] _] -> True
        _ -> False
      keepOverflow fn = case clean fn of
        LowBlock 0 [] [LOverflow _ _ _ _ _] (LBranch _ _ _) : _ -> True
        _ -> False
      literalEdge n = LowFunction "edge" False [] [LGc] [H.block 0 [] (LBranch (LImm n) (edge 1) (edge 2)), H.block 1 [] ret, H.block 2 [] ret]
      taken n label = case clean (literalEdge n) of
        [LowBlock 0 [] [] (LJump (LowEdge t [])), LowBlock u [] [] _] -> t == label && u == label
        _ -> False
      fp op x y = LowFunction "fp" False [(0, LF64)] [LF64] [H.block 0 [LBin 1 LF64 op x y] (LRet [LReg 1])]
      mul x y = fp LFMul x y
      twice fn = case clean fn of
        [LowBlock _ _ [LBin 1 LF64 LFAdd (LReg 0) (LReg 0)] _] -> True
        _ -> False
      scale n = fp LFDiv (LReg 0) (LBits n)
      power sign e = orInt sign (shiftLInt e 52)
      scaled sign e = case clean (scale (power sign e)) of
        [LowBlock _ _ [LBin 1 LF64 LFMul (LReg 0) (LBits result)] _] -> result == power sign (2046 - e)
        _ -> False
      divide n = case clean (scale n) of
        [LowBlock _ _ [LBin 1 LF64 LFDiv (LReg 0) (LBits result)] _] -> result == n
        _ -> False
      neg = shiftLInt 1 63
      two = LBits (power 0 1024)
      doubles = [mul two (LReg 0), mul (LReg 0) two]
      exact = [1, 2, 1022, 1023, 1024, 2045]
      others = [0, neg, 1, 0x000fffffffffffff, power 0 2046, power neg 2046, power 0 2047, power neg 2047, 0x7ff8000000000001, doubleToBits 3.0]
  check (L.all identity identities && taken 0 2 && taken 1 1) "zero overflow result, flag or dead edge"
  check (L.all keepOverflow [step LSub (LImm 0) (LReg 0), step LMul (LReg 0) (LImm 0), step LAdd (LReg 0) (LImm 1)]) "lost overflow"
  check (L.all twice doubles && L.all (scaled 0) exact && L.all (scaled neg) exact && L.all divide others) "inexact FP scale"
  L.mapM_ expectRetry (L.concat [identities, doubles, L.map (\e -> scale (power neg e)) exact, L.map scale others])
  case N.cleanLowResult derivedWitness of
    (True, LowFunction _ _ _ _ [_, LowBlock 1 _ [LCall _ _ _, LLoad _ _ _ _] _]) -> ioReturn ()
    _ -> panic "missed dead witness"
  case N.cleanLowResult barrierTail of
    (True, LowFunction _ _ _ _ [_, LowBlock 1 _ [_, LStore _ _ _ _, LCall _ _ _] (LRet [])]) -> ioReturn ()
    _ -> panic "missed barrier tail"
  case N.cleanLowResult alignedFrame of
    (True, LowFunction _ _ _ _ [LowBlock 0 _ _ (LJump (LowEdge 2 [])), LowBlock 2 _ _ _]) -> ioReturn ()
    _ -> panic "missed change to frame layout"
  case clean badGcLiteralCast of
    [LowBlock 0 _ [LUnary 0 LI64 (LBitcast LGc) (LImm 8)] _, _] -> check (rejected badGcLiteralCast) "accepted invalid GC literal"
    _ -> panic "removed invalid GC literal"
  L.mapM_ expectRetry [joinGuard, derivedWitness, barrierTail, alignedFrame]
  L.mapM_
    ( \f -> case plan f of
        Left err -> panic err
        Right _ -> ioReturn ()
    )
    [args, array [], array [store], array [LAlloca 18 8 8], array [collect], diamond 1 5, initialized, dag, bounds, early, indirect, old, guarded, grandchild, small, repeated, odd, even, preBranchAlias, aliasedReload, foldedAndReload, foldedAnd, same, distinct, literalAnd, joinGuard, rawPair, staticAddress, derivedWitness, barrierTail, alignedFrame]
