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

import qualified Async.Process as A
import qualified Bootstrap.Native.Prepare as Native
import qualified Bootstrap.NativeCrate as Crate
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive
import qualified Package.CguCache as C
import qualified Package.CguLink as Link
import qualified Package.CguPolicy as P
import qualified Package.CguSchedule as S
import qualified Package.Json as J
import qualified Package.NativeArtifact as Artifact
import qualified Package.OS as O
import qualified Package.RuntimeLibs as R

reject :: forall a. String -> IO a
reject message = do
  putErr (message ++ "\n")
  exitWith 1

right :: forall a. Either String a -> IO a
right result = case result of
  Left err -> reject err
  Right value -> ioReturn value

expect :: Bool -> String -> IO ()
expect ok label = if ok then ioReturn () else reject label

negative :: forall a. String -> Either String a -> IO ()
negative label result = case result of
  Left _ -> putStrLn ("reject " ++ label)
  Right _ -> reject ("unexpected acceptance: " ++ label)

linux :: String
linux = "x86_64-unknown-linux-gnu"

win :: String
win = "x86_64-pc-windows-gnu"

stamp :: String
stamp = concatStringList (L.replicate 64 "a")

environment :: String -> P.Mode -> P.HelperPolicy -> C.Environment
environment triple mode helpers = producer triple mode helpers stamp ["-g"] "MSM1"

producer :: String -> P.Mode -> P.HelperPolicy -> String -> [String] -> String -> C.Environment
producer triple mode helpers image flags gc =
  C.Environment
    "v1"
    image
    "checker1"
    "ncg1"
    triple
    (if P.windows triple then "COFF" else if P.darwin triple then "MachO" else "ELF")
    "layout"
    "le"
    ["sse2"]
    "pic"
    flags
    gc
    helpers
    mode

testKey :: String -> String -> IO C.Key
testKey triple name = do
  identity <- C.frameDigest [C.Text "fixture", C.Text name]
  C.workProductKey (environment triple P.M2 P.SharedHelpers) identity [] >>= right

keyTests :: IO ()
keyTests = do
  let port which = C.Port which ("g." ++ which) "Int" "value" [] "exposed" ["grant"] [] [] "miss" ["getter"]
      local a b = C.Local "demo" ["scc"] stamp ["closed"] [(0, port a), (1, port b)] [(0, port "x", [0, 1])]
      probe triple mode helpers a b = do
        key <- C.workProductKey (environment triple mode helpers) stamp [local a b] >>= right
        putStrLn (C.keyDigest key)
  probe linux P.M1 P.LocalHelpers "a" "b"
  probe linux P.M2 P.LocalHelpers "a" "b"
  probe linux P.M3 P.LocalHelpers "a" "b"
  probe linux P.M2 P.SharedHelpers "a" "b"
  probe linux P.M2 P.SharedHelpers "b" "a"
  probe win P.M2 P.SharedHelpers "a" "b"
  h <- C.helperKey (environment linux P.M2 P.SharedHelpers) [["b", "a"], ["a"]] >>= right
  putStrLn (C.keyDigest h)
  k <- C.helperKey (environment linux P.M2 P.SharedHelpers) [["a", "b"]] >>= right
  expect (eqString (C.keyDigest h) (C.keyDigest k)) "root union order"
  C.frameDigest [C.Text "雪", C.Text "x\0y", C.Flag True, C.Word 300, C.texts ["", "abc"]] >>= putStrLn

noEmission :: C.Emission
noEmission = C.Emission [] [] [] [] 0 0 Nothing [] [] [] []

symbol :: String -> C.Symbol
symbol name = C.Symbol name name [] ["i32"]

exported :: String -> C.Definition
exported name = C.Definition C.PublicCode (symbol name)

initializer :: String -> C.Symbol
initializer name = C.Symbol name name [] ["LGc"]

-- Declare one initializer per unit and an independent, ordered glue trace.
withInit :: String -> C.Emission -> C.Emission
withInit name (C.Emission defs calls roots addr f n entry fallback edges external tags) =
  C.Emission (C.Definition C.PublicCode (initializer name) : defs) calls roots addr f n entry fallback edges external tags

preflight :: String -> Link.StackMaps -> IO ()
preflight triple stack = do
  track <- right (P.choose P.Dev False "1" triple True)
  P.dispatch track (reject "supported target excluded") (ioReturn ())
  k <- testKey triple "fixture"
  kb <- testKey triple "b"
  kg <- testKey triple "glue"
  km <- C.workProductKey (environment triple P.M1 P.LocalHelpers) stamp [] >>= right
  helper <- C.helperKey (environment triple P.M2 P.SharedHelpers) [[]] >>= right
  let ia = "mlf_u_" ++ C.keyDigest k ++ "_init"
      ib = "mlf_u_" ++ C.keyDigest kb ++ "_init"
      keyed key path e = Link.ObjectFile path (C.Receipt key stamp stamp 2048 e)
      first e = keyed k "/a" (withInit ia e)
      second e = keyed kb "/b" (withInit ib e)
      provider funcs bytes external = first (C.Emission [exported "a"] [] [] [] funcs bytes Nothing [] [] external [("7", "a")])
      a = provider 1 64 ["mlf_static_empty_env", "mlf_nursery_span", "mlf_nursery_base", "mlf_nursery_fast", "mlf_ascii_string_indices"]
      consumer edge = second (C.Emission [exported "b"] [symbol edge] [] [] 0 0 Nothing [] [edge] [] [])
      b = consumer "a"
      root edges call = keyed kg "/glue" (C.Emission [exported "main"] (call : L.map initializer edges) [] [] 0 0 (Just "main") [] edges [] [])
      runtime = Link.RuntimeObject "/rt" stamp []
      plan units glue maps = Link.validate (Link.Plan triple units Nothing glue runtime maps)
      check units order call = plan units (root order call) stack
      one call = check [a] [ia] call
      two item = check [a, item] [ia, ib] (symbol "a")
      initTest order = check [a, b] order (symbol "b")
      helperPlan key emission = Link.validate (Link.Plan triple [a] (Just (keyed key "/h" emission)) (root [ia] (symbol "a")) runtime stack)
      wrongProducer label image options gc = do
        key <- C.helperKey (producer triple P.M2 P.SharedHelpers image options gc) [[]] >>= right
        expect (L.not (eqString (C.keyDigest helper) (C.keyDigest key))) label
        negative label (helperPlan key noEmission)
  _ <- right (initTest [ia, ib])
  _ <- right (helperPlan helper noEmission)
  wrongProducer "helper-image" (C.keyDigest k) ["-g"] "MSM1"
  wrongProducer "helper-flags" stamp ["-O2"] "MSM1"
  wrongProducer "helper-gc" stamp ["-g"] "other"
  negative "init-missing" (initTest [ia])
  negative "init-repeat" (initTest [ia, ia, ib])
  negative "init-reverse" (initTest [ib, ia])
  negative "init-absent" (two (keyed kb "/b" noEmission))
  let external edge = Link.validate (Link.Plan triple [a, second (C.Emission [exported "b"] [symbol "rt"] [] [] 0 0 Nothing [] edge [] [])] Nothing (root [ia, ib] (symbol "b")) (Link.RuntimeObject "/rt" stamp [symbol "rt"]) stack)
  _ <- right (external [])
  negative "runtime-init" (external ["rt"])
  negative "environments" (two (keyed km "/m" (withInit ib noEmission)))
  negative "key" (two (keyed k "/b" (withInit ib noEmission)))
  let extra name = two (second (C.Emission [exported name] [] [] [] 0 0 Nothing [] [] [] []))
  negative "private" (extra "mlf.force.enter")
  negative "reserved" (extra "___chkstk_ms")
  negative "order" (check [b, a] [ib, ia] (symbol "b"))
  negative "duplicate" (extra "a")
  negative "missing" (one (symbol "unknown"))
  negative "owner" (one (C.Symbol "a" "elsewhere" [] ["i32"]))
  negative "arity" (one (C.Symbol "a" "a" ["i32"] ["i32"]))
  negative "signature" (one (C.Symbol "a" "a" [] ["LGc"]))
  negative "data" (check [provider 1 64 ["foreign"]] [ia] (symbol "a"))
  negative "tag" (two (second (C.Emission [] [] [] [] 0 0 Nothing [] [] [] [("7", "b")])))
  negative "entry" (plan [a] (keyed kg "/glue" noEmission) stack)
  negative "helper" (helperPlan helper (C.Emission [exported "surplus"] [] [] [] 0 0 Nothing [] [] [] []))
  case stack of
    Link.StackMaps sections n bytes -> do
      let maps f len = plan [provider f len []] (root [ia] (symbol "a")) (Link.StackMaps sections f (bytes - 64 + len))
          withMaps = plan [a] (root [ia] (symbol "a"))
      _ <- right (maps 0 0)
      _ <- right (maps 2 96)
      negative "alignment" (maps 1 65)
      negative "one-short" (maps 1 56)
      negative "empty-header" (maps 0 32)
      negative "site-short" (maps 2 88)
      negative "functions" (withMaps (Link.StackMaps sections (n + 1) bytes))
      negative "section" (withMaps (Link.StackMaps ["wrong"] n bytes))
      negative "sentinels" (withMaps (Link.StackMaps sections n (bytes + 16)))
  let probe = one (C.Symbol "___chkstk_ms" "win64" [] [])
      obtained = second (C.Emission [C.Definition C.LocalCode (symbol "mlf.force.enter")] [] [] ["mlf.force.enter"] 0 0 Nothing [] [] [] [])
      lost = second (C.Emission [] [] [] ["mlf.force.enter"] 0 0 Nothing [] [] [] [])
  _ <- right (two obtained)
  negative "nonlocal-address" (two lost)
  if P.windows triple
    then do
      _ <- right probe
      negative "win64-origin" (one (C.Symbol "___chkstk_ms" "Win64" [] []))
    else negative "nonwin-stack-probe" probe
  putStrLn ("preflight " ++ triple)

-- Exercise the complete receipt separately from the C fixture with no maps.
receiptTest :: IO ()
receiptTest = do
  k <- testKey linux "unit"
  let defs = [exported "test", C.Definition C.LocalCode (symbol "local")]
      calls = [C.Symbol "run" "origin" ["LGc", "i64"] ["LGc"]]
      emission = C.Emission defs calls ["call"] ["local"] 3 168 (Just "test") ["getter"] ["init"] ["mlf_nursery_base"] [("37", "owner")]
      receipt = C.Receipt k stamp stamp 4096 emission
  digest <- C.manifest receipt >>= byteArrayDigest
  putStrLn ("manifest " ++ C.keyDigest k ++ " " ++ digest)
  invalid <- C.helperKey (environment linux P.M2 P.SharedHelpers) [[]] >>= right
  C.attempt (C.manifest (C.Receipt invalid stamp stamp 4096 emission)) >>= negative "helper-receipt"
  let ext name = C.Symbol name name [] ["i32"]
      rows = L.map (\i -> ext ("external" ++ showInt i)) (L.range 0 25999)
      e = C.Emission [exported "main"] rows [] [] 0 0 (Just "main") [] [] [] []
      root = Link.ObjectFile "/glue" (C.Receipt k stamp stamp 2048 e)
  right (Link.validate (Link.Plan linux [] Nothing root (Link.RuntimeObject "/rt" stamp rows) (Link.StackMaps ["mlf_stackmap"] 0 0)))

-- The installed factory and CGU caches have different trust boundaries.
-- Exercise the real receipt path with a fixture payload, without linking it.
installed :: String -> IO ()
installed dir = do
  exists <- directoryExists dir
  expect (O.absolute dir && L.not exists) "expected a fresh factory directory"
  O.mkdir dir
  let abi = Crate.isolatedABI
      owner = "fixture/0.1/library"
      runtime = Native.runtimeAbi
      target = J.object [("runtime_abi", J.str runtime), ("export_abi", J.str abi)]
      inputs = J.object [("target", target), ("crate_id", J.str owner), ("checked_closure", J.empty)]
      check = Artifact.validateContractABI abi runtime owner
      capture = Artifact.artifactReceiptFor abi Artifact.digestFile Artifact.readJson dir
  physical <- Artifact.factoryIdentityFor abi stamp
  legacy <- Artifact.factoryIdentityFor Artifact.exportAbi stamp
  expect (eqString legacy stamp && eqString physical "1b0cf482009fc5482c46524bc0eb2daec1b5e70eee6e7b29e182b921ef0002c6") "factory identity"
  let contract = J.object [("format", J.str Artifact.crateFormat), ("runtime_abi", J.str runtime), ("export_abi", J.str abi), ("crate_id", J.str owner), ("identity", J.str physical), ("status", J.str "eligible"), ("exports", J.Array []), ("imports", J.Array []), ("constructor_tags", J.Array [])]
  _ <- right (check physical contract)
  negative "logical-symbol" (check stamp contract)
  negative "boxed-v2" (Artifact.validateContract runtime owner physical contract)
  negative "direct-workers" (check physical (J.set "direct_workers" (J.Array []) contract))
  negative "direct-imports" (check physical (J.set "direct_imports" (J.Array []) contract))
  J.write (dir ++ "/contract.json") contract
  writeFile (dir ++ "/unit.o") ""
  capture inputs stamp >>= negative "empty-factory"
  writeFile (dir ++ "/unit.o") "fixture"
  capture (J.set "target" (J.set "export_abi" (J.str Artifact.exportAbi) target) inputs) stamp >>= negative "producer-abi"
  capture inputs physical >>= negative "double-hash"
  _ <- Artifact.publishFor abi dir inputs stamp >>= right
  row <- Artifact.admitFor abi Artifact.digestFile Artifact.readJson dir inputs stamp >>= right
  expect (J.equal (J.get "identity" row) (J.str stamp) && J.equal (J.get "contract" row) contract && L.not (J.has "unfoldings_sha256" row)) "installed selection"
  writeFile (dir ++ "/unfoldings.mlfu") ""
  capture inputs stamp >>= negative "stray-unfoldings"
  putStrLn "installed boxed/3"

self :: Bool -> IO ()
self stress = do
  let elf = Link.StackMaps ["mlf_stackmap"] 1 64
      windows = Link.StackMaps [".mlfsm$a", ".mlfsm$m", ".mlfsm$z"] 1 80
  receiptTest
  preflight linux elf
  preflight "aarch64-unknown-linux-gnu" elf
  preflight "arm64-apple-darwin" (Link.StackMaps ["__DATA,__mlf_stackmap"] 1 64)
  preflight win windows
  preflight "arm64-apple-macos" (Link.StackMaps ["__DATA,__mlf_stackmap"] 1 64)
  mac <- testKey "arm64-apple-macos" "unit"
  alias <- testKey "aarch64-apple-macosx13.1" "unit"
  expect (eqString (C.keyTarget alias) "arm64-apple-macos" && eqString (C.keyDigest mac) (C.keyDigest alias)) "Darwin normalization"
  let msvc = "x86_64-pc-windows-msvc"
      unavailable = environment msvc P.M2 P.SharedHelpers
  decision <- right (P.choose P.Dev False "1" msvc True)
  P.dispatch decision (ioReturn ()) (reject "MSVC emission")
  C.workProductKey unavailable stamp [] >>= negative "msvc-wp"
  C.helperKey unavailable [[]] >>= negative "msvc-helper"
  negative "msvc-link" (Link.dialectFor msvc)
  co <- testKey win "win"
  let file = Link.ObjectFile "/root" (C.Receipt co stamp stamp 10 (C.Emission [exported "main"] [] [] [] 0 0 (Just "main") [] [] [] []))
  negative "msvc-plan" (Link.validate (Link.Plan msvc [] Nothing file (Link.RuntimeObject "/rt" stamp []) (Link.StackMaps [".mlfsm$a", ".mlfsm$m", ".mlfsm$z"] 0 16)))
  negative "env-2" (P.choose P.Dev False "2" linux True)
  negative "env-false" (P.choose P.Dev False "false" linux True)
  expect (L.all (P.canonicalArity win) [1, 2, 3] && L.not (P.canonicalArity win 4 || P.canonicalArity win 0) && P.canonicalArity linux 4) "Win64 arity"
  let private name = C.helperKey (environment linux P.M2 P.SharedHelpers) [[name]] >>= negative name
  private "mlf.force.enter"
  private "mlf.force.spine"
  private "mlf.apply.2.multi"
  private "mlf.apply.2.closure"
  negative "name-nul" (Link.response Link.GnuResponse ["a\0b"])
  negative "windows-nul" (Link.response Link.WindowsResponse ["x\0y"])
  let drives = ["C:/tail.a", "z:\\lib\\tail.lib"]
      shares = ["\\\\server\\share\\tail.a", "//server/share/tail.lib"]
      neither = ["", "C:tail.a", "\\tail.a", "@:/x.a", "1:/x.a", "?:/x.a", "\\\\server", "\\\\server\\\\x.a", "\\\\.\\share\\x.a", "\\\\?\\C:\\x.a"]
  expect (L.all (Link.hostAbsolute True) (L.append drives shares)) "Windows link roots"
  expect (L.not (L.any (Link.hostAbsolute True) ("/tail.a" : neither))) "invalid Windows link roots"
  expect (Link.hostAbsolute False "/tmp/a\\b.a" && L.not (L.any (Link.hostAbsolute False) (L.append drives neither))) "POSIX link roots"
  negative "target" (Link.dialectFor "i686")
  let nest n x = if n == 0 then x else nest (n - 1) (C.Frame [x])
      nested = [C.Frame [], nest 63 (C.Text "雪"), C.Word 4294967295, C.Flag False]
  encoded <- C.encodeFrame nested
  size <- lengthByteArray encoded
  digest <- byteArrayDigest encoded
  measured <- right (C.frameWidth size nested)
  expect (measured == size) "nested frame width"
  negative "nested-budget" (C.frameWidth (size - 1) nested)
  putStrLn ("nested " ++ showInt size ++ " " ++ digest)
  C.attempt (C.encodeFrame [nest 64 (C.Flag True)]) >>= negative "frame-depth"
  negative "frame-budget" (C.frameWidth 10 [C.Text "雪"])
  negative "frame-limit" (C.frameWidth 2147483648 [])
  exact <- right (C.frameWidth 11 [C.Text "雪"])
  expect (exact == 11) "frame byte budget"
  negative "memory" (P.admit (P.Budget 4 9) [P.Chunk 1 10 0])
  let pending = [(0, P.Chunk 5 3 0), (1, P.Chunk 4 3 1), (2, P.Chunk 3 2 2)]
  case P.batch (P.Budget 3 5) pending of
    ([(0, _), (2, _)], [(1, _)]) -> ioReturn ()
    _ -> reject "memory fit"
  let indices = L.range 0 25999
      jobs = L.map (\i -> P.Chunk (remInt i 99) 1 i) indices
      bad i = if i == 7 || i == 111 then Left (showInt i) else Right i
  case S.simulate (P.Budget 8 10) bad jobs of
    Left "CGU[7]: 7" -> ioReturn ()
    _ -> reject "pure first failure"
  ordered <- right (S.simulate (P.Budget 8 10) Right jobs)
  expect (L.eqList eqInt ordered indices) "pure plan order"
  let noChild _ = panic "unexpected process"
      inline i = ioReturn (Right i)
  actual <- S.runJobs (P.Budget 1 2) inline noChild inline jobs >>= right
  expect (L.eqList eqInt actual indices) "large inline plan"
  _ <- S.runJobs (P.Budget 8 2) inline noChild inline [P.Chunk 1 2 0] >>= right
  _ <- C.frameDigest [C.texts (L.map showInt indices)]
  let lastFailure i = if i == 25999 then Left "last" else Right i
      lastIO i = ioReturn (lastFailure i)
      checkLast label result = case result of
        Left "CGU[25999]: last" -> putStrLn (label ++ " CGU[25999]: last")
        _ -> reject ("wrong failure " ++ label)
      command _ = A.command "/bin/true" [] "/dev/null" "/dev/null"
  checkLast "simulate" (S.simulate (P.Budget 8 8) lastFailure jobs)
  S.runJobs (P.Budget 1 2) lastIO noChild lastIO jobs >>= checkLast "serial"
  if stress
    then S.runJobs (P.Budget 8 8) (\_ -> reject "unexpected inline") command lastIO jobs >>= checkLast "parallel"
    else ioReturn ()
  putStrLn "self 26000"

cache :: String -> String -> String -> String -> IO ()
cache action root source pool = do
  k <- if eqString pool "helpers" then C.helperKey (environment linux P.M2 P.SharedHelpers) [[]] >>= right else testKey linux pool
  bytes <- C.readBytes source
  let inputs = [source]
      path = C.objectPath root k
      emission = if eqString action "drift" then C.Emission [] [] [] [] 0 32 Nothing [] [] [] [] else noEmission
  receipt <- C.describe k stamp emission bytes
  case action of
    "put" -> do
      _ <- C.publishObject root inputs receipt bytes >>= right
      putStrLn path
    "bad" -> do
      different <- byteArrayFromString "changed after admission"
      C.publishObject root inputs receipt different >>= negative "bad writer"
    "gc" -> C.collect root inputs (ioReturn []) [k] >>= right
    "live" -> C.collect root inputs (ioReturn [k]) [k] >>= right
    _ -> do
      result <- C.lookupObject root inputs receipt >>= right
      case result of
        Nothing -> putStrLn "miss"
        Just cached -> do
          same <- byteArrayEqual bytes cached
          expect same "wrong object"
          putStrLn "hit"

schedule :: String -> String -> Int -> Int -> String -> IO ()
schedule script root width cap failures = do
  let output i = O.join root (showInt i ++ ".out")
      command i = A.command "/usr/bin/python3" [script, root, showInt i, failures] (output i) (output i ++ ".err")
      collect i = do
        s <- readFile (output i)
        ioReturn (Right (readInt s))
      inline i = ioReturn (if L.elem eqString (showInt i) (O.split 44 failures) then Left "inline" else Right i)
      jobs = L.map (\i -> P.Chunk (i + 1) 4 i) (L.range 0 15)
  done <- S.runJobs (P.Budget width cap) inline command collect jobs >>= right
  putStrLn (L.intercalate "," (L.map showInt done))

-- The C fixtures have no MSM1 sections. Their signatures are checked
-- independently of the synthetic four-target stack-map contract above.
fixture :: C.Key -> String -> C.Emission -> IO Link.ObjectFile
fixture key path metadata = do
  bytes <- C.readBytes path
  receipt <- C.describe key stamp metadata bytes
  ioReturn (Link.ObjectFile path receipt)

pathsFrom :: String -> IO [String]
pathsFrom file = do
  rows <- readFile file
  ioReturn (O.nonempty (O.lines rows))

initName :: Int -> String
initName i =
  let s = showInt i
   in "mlf_u_" ++ concatStringList (L.replicate (64 - stringLength s) "0") ++ s ++ "_init"

realLink :: String -> String -> String -> String -> String -> String -> [String] -> IO ()
realLink root inputs clang linker identity placement operands = do
  paths <- pathsFrom inputs
  case paths of
    runtime : glue : helpers : sources -> do
      let name i = "part" ++ showInt i
          step acc i remaining = case remaining of
            [] -> ioReturn (L.reverse acc)
            path : more -> do
              k <- testKey linux (name i)
              obj <- fixture k path (withInit (initName i) (C.Emission [exported (name i)] [] [] [] 0 0 Nothing [] [] [] []))
              step (obj : acc) (i + 1) more
      objects <- step [] 0 sources
      h <- C.helperKey (environment linux P.M2 P.SharedHelpers) [["helper"]] >>= right
      shared <- fixture h helpers (C.Emission [exported "helper"] [] [] [] 0 0 Nothing [] [] [] [])
      g <- testKey linux "glue"
      let indices = L.range 0 (L.length sources - 1)
          edges = L.map initName indices
          calls = L.append (L.map initializer edges) (symbol "helper" : symbol "support" : L.map (\i -> symbol (name i)) indices)
      entry <- fixture g glue (C.Emission [exported "main"] calls ["helper"] [] 0 0 (Just "main") [] edges [] [])
      rt <- C.readBytes runtime >>= byteArrayDigest
      let sys = O.join (O.parent runtime) "sys.a"
          archives = if L.null operands then [O.join (O.parent runtime) "libtail.a"] else operands
          symbols = [symbol "support"]
      provider <-
        if O.ends ".a" runtime
          then do
            digest <- C.readBytes sys >>= byteArrayDigest
            let args = if eqString placement "wrong-order" then [sys, runtime] else R.archiveLinkArgs "Linux" runtime sys
            ioReturn (Link.RuntimeArchives runtime rt sys digest args symbols)
          else ioReturn (Link.RuntimeObject (if eqString placement "bad-runtime" then "\\runtime.o" else runtime) rt symbols)
      -- Substitute names only after reading the fixtures, so the linker's
      -- preflight must reject them without consulting the filesystem.
      let glueInput = case entry of
            Link.ObjectFile _ receipt -> if eqString placement "bad-object" then Link.ObjectFile "C:/glue.o" receipt else entry
          plan = Link.Plan linux objects (Just shared) glueInput provider (Link.StackMaps ["mlf_stackmap"] 0 0)
          -- LLD normally accepts archive back-references. Request the GNU
          -- order diagnostic for both the negative and positive controls.
          options = ("-fuse-ld=" ++ linker) : (if eqString linker "lld" then ["-Wl,--warn-backrefs,--fatal-warnings"] else [])
          early = eqString placement "pre"
          driver = Link.Driver clang identity (if early then L.append options archives else options) (if early then [] else archives)
      outcome <- Link.link Link.GnuResponse root driver plan >>= right
      case outcome of
        Link.Retained _ -> putStrLn "retained"
        Link.Relinked _ -> putStrLn "relinked"
    _ -> reject "bad fixture list"

responseMode :: String -> Link.ResponseDialect
responseMode grammar = if eqString grammar "windows" then Link.WindowsResponse else Link.GnuResponse

main :: IO ()
main = do
  args <- O.allArguments
  case args of
    ["installed", dir] -> installed dir
    ["self"] -> self True
    ["quick"] -> self False
    ["keys"] -> keyTests
    ["track", profile, disabled, target, grant, root] -> do
      env <- getEnv "MLF_INCREMENTAL"
      let mode = if eqString profile "dev" then P.Dev else P.Release
      track <- right (P.choose mode (eqString disabled "1") env target (eqString grant "1"))
      P.dispatch
        track
        (putStrLn "whole")
        ( do
            k <- testKey target "selected"
            O.mkdir (O.parent (C.objectPath root k))
            putStrLn "dev"
        )
    ["cache", action, root, source, pool] -> cache action root source pool
    ["full"] -> do
      bytes <- byteArrayFromString "must fail"
      C.attempt (C.writeChecked "/dev/full" bytes) >>= negative "full"
    ["schedule", script, root, width, cap, failures] -> schedule script root (readInt width) (readInt cap) failures
    ["rsp", grammar, file] -> do
      paths <- pathsFrom file
      right (Link.response (responseMode grammar) paths) >>= putStr
    ["one", grammar, path] -> right (Link.response (responseMode grammar) [path]) >>= putStr
    ["flags", target] -> do
      dialect <- if eqString target "x86_64-pc-windows-msvc" then ioReturn Link.CoffMsvcLldLink else right (Link.dialectFor target)
      putStrLn (L.intercalate " " (Link.linkFlags dialect "objects.rsp"))
    "link" : root : inputs : clang : linker : identity : placement : operands -> realLink root inputs clang linker identity placement operands
    _ -> reject "package-cgu test usage"
