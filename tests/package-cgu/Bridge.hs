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

import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.Map as M
import qualified Bootstrap.NCG as N
import Bootstrap.NCG.Object
import Bootstrap.NCG.Target
import qualified Bootstrap.Native.Entry as Entry
import qualified Bootstrap.Native.Helpers as H
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Lower as Lower
import Bootstrap.Native.Prepare
import qualified Bootstrap.Native.Primitive as Prim
import Bootstrap.Native.Runtime
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive
import qualified Package.CguBridge as B
import qualified Package.CguCache as C
import qualified Package.CguLink as Link
import qualified Package.CguPolicy as P
import qualified Package.OS as O

target :: Target
target = TargetDarwinArm64

right :: forall a. Either String a -> IO a
right result = case result of
  Left err -> O.fatal err
  Right value -> ioReturn value

negative :: forall a. String -> Either String a -> IO ()
negative label result = case result of
  Left _ -> putStrLn ("reject|" ++ label)
  Right _ -> O.fatal ("unexpected acceptance: " ++ label)

-- As in ncg-cgu, stream fixtures enter the real planner just after
-- Lower.streamNative. PreparedNativeUnit has no partition entry variant.
stream :: String -> [LowFunction] -> [Static] -> [(String, Signature)] -> IO (Either String N.CguEmitResult)
stream entry functions statics imports =
  let describe (LowFunction name _ args results _) = (name, Signature (L.map L.snd args) results)
      emit fn rest = Right (Lower.Emit fn rest)
      cursor = L.foldr emit (Right (Lower.Complete statics [] [])) functions
      declarations = M.fromList compareString (L.append (L.map describe functions) imports)
      source = N.UnitStream (Just entry) (\_ -> False) (Lower.NativeStream declarations cursor)
   in N.writeCgu (N.cguPlanFor target source)

boxed :: Signature
boxed = Signature [] [LGc]

unitName :: String -> String
unitName owner = "mlf_u_" ++ owner ++ "_init"

unitBinding :: String -> B.PortBinding
unitBinding owner = B.PortBinding (unitName owner) owner boxed

gluePorts :: [B.PortBinding]
gluePorts = [B.PortBinding "main" "fixture.main" (Signature [LI32, LPtr] [LI32]), B.PortBinding "mlf_entry" "fixture.entry" boxed]

-- A genuine local address root and an unresolved helper call. The
-- worker receives an unknown value so force survives specialization.
getter :: String -> String
getter owner = "mlf_g_" ++ owner

port :: String -> B.PortBinding
port owner = B.PortBinding (getter owner) owner boxed

member :: [String] -> (String, Int) -> IO (Either String N.CguEmitResult)
member providers (owner, value) =
  let init = unitName owner
      work = "mlf.worker.0"
      worker = LowFunction work False [(0, LGc)] [LGc] [H.block 0 [H.helperCall 1 "mlf.force" [LReg 0]] (LRet [LReg 1])]
      ops = [LCall [(0, LGc)] (LSymbol work) [(LGc, LImm (value * 2 + 1))], LCall [] (LSymbol "mlf_gc_collect") []]
      readValue n = LCall [(1, LGc)] (LSymbol (getter n)) []
      get = LowFunction (getter owner) True [] [LGc] [H.block 0 [] (LRet [LImm (value * 2 + 1)])]
      start = LowFunction init True [] [LGc] [H.block 0 (L.append (L.map readValue providers) ops) (LRet [LReg 0])]
      descriptor = Static "mlf.desc.0" Local ReadOnly 8 [Pointer "mlf.curry.step0.2" 0, Pointer work 0, Pointer "mlf_static_empty_env" 0]
   in stream init [start, get, worker] [descriptor] (L.map (\n -> (getter n, boxed)) providers)

glue :: [String] -> IO (Either String N.CguEmitResult)
glue trace = do
  let n = L.length trace
      invoke i name = LCall [(i, LGc)] (LSymbol name) []
  output <- right (Prim.primitiveCall n PPrintInt [LReg (n - 1)])
  mainFn <- right (Entry.mainFunction True)
  let ops = L.append (L.mapIndexed invoke trace) [output]
      entry = LowFunction "mlf_entry" True [] [LGc] [H.block 0 ops (LRet [LReg n])]
  stream "mlf_entry" [entry, mainFn] [] (L.map (\name -> (name, boxed)) trace)

-- Obtain external data independently for this test. Production evidence
-- belongs to the checked plan. No file inspection enters the adapter.
globals :: String -> String -> ByteArray -> IO [String]
globals dir nm bytes = do
  let path = dir ++ "/observe.o"
      output = dir ++ "/undefined"
  C.writeChecked path bytes
  status <- O.exec dir [nm, "-u", "-j", path] "" output "" 60
  O.require (status == 0) "nm failed"
  symbols <- readFile output
  ioReturn (L.filter (\n -> L.elem eqString ("_" ++ n) (O.words symbols)) runtimeGlobals)

data Context = Context String String C.Environment Link.Driver Link.Runtime

-- Only this process's earlier checked emissions authorize reuse. A hit
-- must skip the emitter and read the object through the normal lookup.
obtain :: Context -> [C.Receipt] -> String -> C.Key -> B.Role -> [B.PortBinding] -> [B.PortBinding] -> [String] -> IO (Either String N.CguEmitResult) -> IO C.Receipt
obtain (Context dir nm _ (Link.Driver cc _ _ _) (Link.RuntimeObject runtime _ _)) prior label key role offers uses trace produce = do
  let root = dir ++ "/cache"
      protected = [cc, runtime]
      digest = C.keyDigest key
      matches (C.Receipt k _ _ _ _) = eqString digest (C.keyDigest k)
      get receipt = C.lookupObject root protected receipt >>= right
  (state, receipt) <- case L.find matches prior of
    Just old -> ioReturn ("hit", old)
    Nothing -> do
      result@(N.CguEmitResult payload defs _ _ _ _ _ _) <- produce >>= right
      external <- if L.null defs then ioReturn [] else globals dir nm payload
      let facts = B.Evidence offers uses [] trace external []
      (bytes, emission) <- right (B.adapt target key role facts result)
      -- Deterministic fixture certificate. No claim of upstream admission.
      certificate <- C.frameDigest [C.Text "fixture-check", C.Text digest]
      fresh <- C.describe key certificate emission bytes
      miss <- get fresh
      O.require (L.isNothing miss) "foreign cache entry in fresh fixture"
      C.publishObject root protected fresh bytes >>= right
      ioReturn ("new", fresh)
  cached <- get receipt
  O.require (L.isJust cached) "expected authenticated object"
  let C.Receipt _ _ sha width emission@(C.Emission defs refs calls addrs n size _ _ _ external _) = receipt
  other <- C.frameDigest [C.Text "different-check", C.Text digest]
  stale <- get (C.Receipt key other sha width emission)
  O.require (L.isNothing stale) "object hit with the wrong certificate"
  let public (C.Definition linkage (C.Symbol name _ _ _)) = case linkage of
        C.PublicCode -> Just name
        C.LocalCode -> Nothing
      nameOf (C.Symbol name _ _ _) = name
      names = L.intercalate ","
  putStrLn (L.intercalate "|" ["object", label, state, C.objectPath root key, sha, showInt n, showInt size, names calls, names addrs, names (L.mapMaybe public defs), names (L.map nameOf refs), names external])
  ioReturn receipt
obtain _ _ _ _ _ _ _ _ _ = O.fatal "expected one runtime object"

rootsOf :: C.Receipt -> [String]
rootsOf (C.Receipt _ _ _ _ (C.Emission _ _ calls _ _ _ _ _ _ _ _)) = calls

finish :: Context -> [C.Receipt] -> String -> [C.Receipt] -> C.Receipt -> IO [C.Receipt]
finish ctx@(Context dir _ env driver runtime) prior label units root = do
  let union = L.map rootsOf (root : units)
  roots <- right (C.publicRoots (L.concat union))
  helpers <-
    if L.null roots
      then ioReturn Nothing
      else do
        key <- C.helperKey env union >>= right
        receipt <- obtain ctx prior label key B.Shared [] [] [] (N.emitSharedHelpersObject target roots)
        ioReturn (Just receipt)
  let current = L.append units (root : L.maybeToList helpers)
      file r@(C.Receipt k _ _ _ _) = Link.ObjectFile (C.objectPath (dir ++ "/cache") k) r
      totals (a, b) (C.Receipt _ _ _ _ (C.Emission _ _ _ _ n bytes _ _ _ _ _)) = (a + n, b + bytes)
      (functions, size) = L.foldlStrict totals (0, 0) current
      plan rows helper n = Link.Plan (targetTriple target) (L.map file rows) helper (file root) runtime (Link.StackMaps ["__DATA,__mlf_stackmap"] n size)
      shared = case helpers of
        Nothing -> Nothing
        Just receipt -> Just (file receipt)
      selected = plan units shared functions
      slot = dir ++ "/link"
  right (Link.validate selected)
  if eqString label "add"
    then do
      negative "init-order" (Link.validate (plan (L.reverse units) shared functions))
      case Link.validate (plan units Nothing functions) of
        Left err -> do
          O.require (eqString err "missing shared helpers") ("wrong missing-helpers rejection: " ++ err)
          putStrLn "reject|missing-helpers"
        Right _ -> O.fatal "accepted missing shared helpers"
      negative "function-total" (Link.validate (plan units shared (functions + 1)))
    else ioReturn ()
  linked <- Link.link Link.GnuResponse slot driver selected >>= right
  let (status, program) = case linked of
        Link.Retained p -> ("retained", p)
        Link.Relinked p -> ("relinked", p)
      dest = dir ++ "/" ++ label
  C.readBytes program >>= C.writeChecked (dest ++ ".image")
  C.readBytes (slot ++ "/objects.rsp") >>= C.writeChecked (dest ++ ".rsp")
  result <- O.exec dir [program] "" (dest ++ ".out") (dest ++ ".err") 60
  O.require (result == 0) ("execution failed: " ++ label)
  putStrLn (L.intercalate "|" ["link", label, status, showInt functions, showInt size])
  ioReturn (L.append current prior)

exercise :: Context -> [C.Receipt] -> (String, [(String, Int)]) -> IO [C.Receipt]
exercise ctx@(Context _ _ env _ _) prior (label, members) = do
  let unit item@(owner, value) = do
        let providers = L.takeWhile (\name -> L.not (eqString name owner)) owners
        body <- C.frameDigest [C.Text "fixture.member", C.Word value, C.texts providers]
        key <- C.workProductKey env owner [C.Local owner ["value"] body [] [] []] >>= right
        obtain ctx prior label key (B.Unit (unitName owner)) [unitBinding owner, port owner] (L.map port providers) providers (member providers item)
      owners = L.map L.fst members
      trace = L.map unitName owners
  units <- L.mapM unit members
  identity <- C.frameDigest [C.Text "fixture.glue", C.texts trace]
  key <- C.workProductKey env identity [] >>= right
  root <- obtain ctx prior label key (B.Glue "mlf_entry") gluePorts (L.map unitBinding owners) trace (glue trace)
  finish ctx prior label units root

prepared :: Context -> IO [C.Receipt]
prepared ctx@(Context _ _ env _ _) = do
  let body = prepareBody (IR.CInt 3) M.empty [] WW.emptyCodegenFacts emptyBindings
      unit = PreparedNativeUnit body (FusedEntry False)
      role = B.Glue "mlf_entry"
  identity <- C.frameDigest [C.Text "fixture.fused.3"]
  key <- C.workProductKey env identity [] >>= right
  result@(N.CguEmitResult bytes defs refs calls addresses count size entry) <- N.emitUnitExternalHelpers (N.CguEmitOptions target (Just "mlf_entry")) unit >>= right
  let probe ports = B.adapt target key role (B.Evidence ports [] [] [] [] [])
  negative "missing-port" (probe [] result)
  negative "wrong-signature" (probe [B.PortBinding "main" "fixture.main" boxed, B.PortBinding "mlf_entry" "fixture.entry" boxed] result)
  negative "definitions" (probe gluePorts (N.CguEmitResult bytes (L.reverse defs) refs calls addresses count size entry))
  negative "entry" (probe gluePorts (N.CguEmitResult bytes defs refs calls addresses count size Nothing))
  negative "helper-roots" (probe gluePorts (N.CguEmitResult bytes defs refs ["mlf.force"] addresses count size entry))
  root <- obtain ctx [] "prepared" key role gluePorts [] [] (ioReturn (Right result))
  finish ctx [] "prepared" [] root

main :: IO ()
main = do
  args <- O.allArguments
  case args of
    dir : nm : image : clang : identity : runtime : libs -> do
      sha <- C.readBytes runtime >>= byteArrayDigest
      let env = C.Environment "fixture-v1" image "fixture-check" (targetCodegen target) (targetTriple target) "MachO" (targetLayout target) "le" [targetCPU target] "pic" [] "MSM1" P.SharedHelpers P.M2
          ctx = Context dir nm env (Link.Driver clang identity [] libs) (Link.RuntimeObject runtime sha B.runtimeSymbols)
          -- Deliberately opposite to lexical import order.
          first = (concatStringList (L.replicate 64 "b"), 17)
          second n = (concatStringList (L.replicate 64 "a"), n)
          single = [first]
          both = [first, second 23]
      initial <- prepared ctx
      _ <- L.foldM (exercise ctx) initial [("cold", single), ("warm", single), ("add", both), ("edit", [first, second 41]), ("drop", single)]
      ioReturn ()
    _ -> O.fatal "expected scratch, nm, producer SHA, clang, driver identity, runtime and libs"
