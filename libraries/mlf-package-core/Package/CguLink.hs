-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Package.CguLink
  ( ObjectFile (..),
    Runtime (..),
    StackMaps (..),
    Plan (..),
    Driver (..),
    Result (..),
    LinkDialect (..),
    ResponseDialect (..),
    response,
    dialectFor,
    linkFlags,
    validate,
    hostAbsolute,
    link,
  )
where

import qualified Bootstrap.CguPlan as Plan
import qualified Bootstrap.Crate as Crate
import qualified Bootstrap.Host as Host
import qualified Bootstrap.Map as M
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.Set as Set
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive
import Package.CguCache
import qualified Package.CguPolicy as P
import qualified Package.Json as J
import qualified Package.NativeArtifact as Native
import qualified Package.OS as O
import qualified Package.RuntimeLibs as R

data ObjectFile = ObjectFile String Receipt

-- Runtime paths, trusted SHA-256 digests, ordered archive arguments and
-- authorized functions. Repeated arguments do not imply repeated inputs.
data Runtime
  = RuntimeObject String String [Symbol]
  | RuntimeArchives String String String String [String] [Symbol]

runtimeSymbols :: Runtime -> [Symbol]
runtimeSymbols runtime = case runtime of
  RuntimeObject _ _ symbols -> symbols
  RuntimeArchives _ _ _ _ _ symbols -> symbols

runtimeFiles :: Runtime -> [(String, String)]
runtimeFiles runtime = case runtime of
  RuntimeObject path digest _ -> [(path, digest)]
  RuntimeArchives core a sys b _ _ -> [(core, a), (sys, b)]

runtimeArgs :: Runtime -> [String]
runtimeArgs runtime = case runtime of
  RuntimeObject path _ _ -> [path]
  RuntimeArchives _ _ _ _ args _ -> args

-- Expected linked section names in order, function sum and total bytes.
data StackMaps = StackMaps [String] Int Int

-- Reachable CGUs in dependency-first order, shared helpers, thin root, runtime.
data Plan = Plan String [ObjectFile] (Maybe ObjectFile) ObjectFile Runtime StackMaps

-- Resolved clang path, toolchain identity (including system libraries),
-- flags before the objects, libraries and flags after the runtime.
data Driver = Driver String String [String] [String]

data LinkDialect = ElfLd | MachOLd64 | CoffMinGwLld | CoffMsvcLldLink

-- The caller knows which parser will consume the response (e.g. MinGW
-- lld uses the host grammar even when cross-linking).
data ResponseDialect = GnuResponse | WindowsResponse

data Result = Retained String | Relinked String

-- Always quote every token. In GNU response files a backslash quotes the
-- next character. In the Windows grammar only runs before quotes (including
-- the closing delimiter) need doubling. No shell interpretation is involved.
quoted :: Bool -> String -> String
quoted windows path =
  let n = stringLength path
      slashes count = concatStringList (L.replicate count "\\")
      scan i start acc =
        if i >= n
          then concatStringList (L.reverse ("\"\n" : stringSlice path start (n - start) : acc))
          else
            let c = stringCodeAt path i
                prefix = stringSlice path start (i - start)
             in if c == 34
                  then scan (i + 1) (i + 1) ("\\\"" : prefix : acc)
                  else
                    if c == 92
                      then
                        let end = run i
                            repeatCount = if L.not windows || end == n || stringCodeAt path end == 34 then 2 else 1
                         in scan end end (slashes ((end - i) * repeatCount) : prefix : acc)
                      else scan (i + 1) start acc
      run i = if i < n && stringCodeAt path i == 92 then run (i + 1) else i
   in scan 0 0 ["\""]

response :: ResponseDialect -> [String] -> Either String String
response dialect paths =
  let windows = case dialect of
        WindowsResponse -> True
        GnuResponse -> False
      encode acc pending = case pending of
        [] -> Right (concatStringList (L.reverse acc))
        path : rest ->
          if eqString path "" || Host.hasNul path 0
            then Left "empty path or NUL in CGU response file"
            else
              let line = quoted windows path
               in seq line (encode (line : acc) rest)
   in encode [] paths

dialectFor :: String -> Either String LinkDialect
dialectFor triple = case Target.parseTriple triple of
  Nothing -> Left ("unsupported CGU link target: " ++ triple)
  Just Target.TargetDarwinArm64 -> Right MachOLd64
  Just Target.TargetWindowsX86_64 -> Right CoffMinGwLld
  Just _ -> Right ElfLd

-- The lld-link dialect is available to the encoder only. It grants no
-- emission capability and is deliberately unreachable via dialectFor.
linkFlags :: LinkDialect -> String -> [String]
linkFlags dialect rspArg = case dialect of
  ElfLd -> ["-Wl,--gc-sections", "-Wl,@" ++ rspArg]
  MachOLd64 -> ["-Wl,-dead_strip", "@" ++ rspArg]
  CoffMinGwLld -> ["-fuse-ld=lld", "-Wl,--no-insert-timestamp", "-Wl,@" ++ rspArg]
  CoffMsvcLldLink -> ["-fuse-ld=lld", "-Wl,/timestamp:0", "-Wl,@" ++ rspArg]

nameOf :: Symbol -> String
nameOf (Symbol name _ _ _) = name

sameSymbol :: Symbol -> Symbol -> Bool
sameSymbol (Symbol a b c d) (Symbol w x y z) =
  eqString a w && eqString b x && L.eqList eqString c y && L.eqList eqString d z

validData :: String -> Bool
validData name = L.elem eqString name ["mlf_static_empty_env", "mlf_nursery_base", "mlf_nursery_fast", "mlf_nursery_span", "mlf_ascii_string_indices"]

-- No demands or implementation facts are inferred from canonical ports.
validPort :: String -> Symbol -> Bool
validPort triple (Symbol name origin args results) =
  let k = L.length args
      boxed = L.all (eqString "LGc") args && L.eqList eqString results ["LGc"]
      hash = R.validDigest (stringSlice name 6 64)
   in stringLength name
        > 0
        && stringLength origin
        > 0
        && L.not (Host.hasNul name 0 || Host.hasNul origin 0 || validData name || privateHelper name || eqString name "___chkstk_ms")
        && ( if O.starts "mlf_u_" name
               then stringLength name == 75 && hash && O.ends "_init" name && k == 0 && boxed
               else
                 if O.starts "mlf_g_" name
                   then stringLength name == 70 && hash && k == 0 && boxed
                   else
                     if O.starts "mlf_c_" name
                       then stringLength name == 70 && hash && P.canonicalArity triple k && boxed
                       else
                         if O.starts "mlf_w_" name
                           then stringLength name == 70 && hash && k > 0 && boxed
                           else True
           )

insertSymbol :: Map String Symbol -> Symbol -> Either String (Map String Symbol)
insertSymbol owners symbol =
  let name = nameOf symbol
      updated = M.insert compareString name symbol owners
   in if M.member compareString name owners
        then Left ("duplicate CGU symbol owner: " ++ name)
        else seq updated (Right updated)

checkCall :: Map String Symbol -> Symbol -> Either String ()
checkCall owners call =
  let name = nameOf call
   in case M.lookup compareString name owners of
        Nothing -> Left ("missing CGU symbol: " ++ name)
        Just symbol -> L.ensure (sameSymbol symbol call) ("CGU origin or signature mismatch: " ++ name)

public :: [Definition] -> [Symbol]
public defs =
  L.mapMaybe
    ( \def -> case def of
        Definition PublicCode symbol -> Just symbol
        _ -> Nothing
    )
    defs

privateNames :: [Definition] -> [String]
privateNames defs =
  L.mapMaybe
    ( \def -> case def of
        Definition LocalCode symbol -> Just (nameOf symbol)
        _ -> Nothing
    )
    defs

contents :: ObjectFile -> Emission
contents (ObjectFile _ (Receipt _ _ _ _ emission)) = emission

objectKey :: ObjectFile -> Key
objectKey (ObjectFile _ (Receipt key _ _ _ _)) = key

objectPathOf :: ObjectFile -> String
objectPathOf (ObjectFile path _) = path

recordTag :: Map String String -> (String, String) -> Either String (Map String String)
recordTag tags (tag, owner) = case M.lookup compareString tag tags of
  Nothing -> let updated = M.insert compareString tag owner tags in seq updated (Right updated)
  Just prior -> if eqString prior owner then Right tags else Left ("CGU tag collision: " ++ tag)

data Scan = Scan (Map String Symbol) (Map String String) Int Int

-- Check ordinary calls against the complete visible table in a second pass.
scanObject :: String -> Scan -> ObjectFile -> Either String Scan
scanObject triple (Scan owners tags count size) (ObjectFile path (Receipt key cert sha n (Emission defs calls roots addresses funcs bytes entry fallback _ external rows))) = do
  let exported = public defs
      names = L.map nameOf exported
      locals = privateNames defs
      allNames = L.append names locals
      requested = Set.fromList compareString (L.map nameOf calls)
      used name = Set.member compareString name requested
  L.ensure (eqString triple (keyTarget key) && R.validDigest cert && R.validDigest sha && n > 0) ("invalid CGU receipt: " ++ path)
  L.ensure (L.length allNames == Set.size (Set.fromList compareString allNames)) "duplicate definition in CGU"
  L.ensure (L.not (L.elem eqString "___chkstk_ms" locals) && L.all (validPort triple) exported && L.all validData external) "illegal CGU export or external data"
  L.ensure (L.all used fallback && L.all used roots && L.all (\name -> L.elem eqString name locals) addresses) "unaccounted CGU reference"
  L.ensure (L.all (\name -> L.elem eqString name names) (L.maybeToList entry)) "unverified CGU entry"
  L.ensure
    ( funcs
        >= 0
        && bytes
        >= 0
        && bytes
        <= 2147483647
        && remInt bytes 8
        == 0
        && (if funcs == 0 then bytes == 0 else bytes >= 64 && funcs <= quotInt (bytes - 32) 32)
    )
    "invalid MSM1 unit"
  next <- L.foldEither insertSymbol owners exported
  updated <- L.foldEither recordTag tags rows
  let total = count + funcs
      spanBytes = size + bytes
  seq total (seq spanBytes (Right (Scan next updated total spanBytes)))

stackChecks :: String -> StackMaps -> Int -> Int -> Either String ()
stackChecks triple (StackMaps sections functions bytes) count size =
  let names =
        if P.windows triple
          then [".mlfsm$a", ".mlfsm$m", ".mlfsm$z"]
          else if P.darwin triple then ["__DATA,__mlf_stackmap"] else ["mlf_stackmap"]
      sentinels = if P.windows triple then 16 else 0
   in L.ensure (L.eqList eqString sections names && count == functions && size + sentinels == bytes) "CGU stack-map total or section mismatch"

ordered :: Plan -> [ObjectFile]
ordered (Plan _ units helpers glue _ _) = L.append units (L.append (L.maybeToList helpers) [glue])

-- Resolve business calls by definition, never by an alias spelling or
-- a slot number. These are provider IDs, not calls to the initializers.
-- Only glue calls the initializers. Its actual trace is independently
-- checked against the same canonical traversal used by WorkProduct.
checkInitializers :: [ObjectFile] -> Maybe ObjectFile -> ObjectFile -> [Symbol] -> Either String ()
checkInitializers units helpers glue runtime = do
  let initName = O.starts "mlf_u_"
      special n = initName n || eqString n "main" || eqString n "mlf_entry"
      exports file = case contents file of
        Emission defs _ _ _ _ _ _ _ _ _ _ -> public defs
      describe file = case contents file of
        Emission _ calls _ _ _ _ entry _ deps _ _ -> do
          let names = L.map nameOf (exports file)
          case L.filter special names of
            [n] -> do
              L.ensure (initName n && L.eqMaybe eqString entry (Just n)) "invalid CGU initializer"
              L.ensure (L.all (\s -> L.not (special (nameOf s))) calls) "reserved CGU business call"
              Right (stringSlice n 6 64, names, calls, deps)
            _ -> Left "invalid CGU initializer owners"
      -- validate adds the platform probe only on Win64. The final
      -- checkCall pass verifies origin and signature for these names.
      runtimeNames = Set.fromList compareString (L.map nameOf runtime)
      runtimeCall s = Set.member compareString (nameOf s) runtimeNames
      sorted xs = Set.toAscList (Set.fromList compareString xs)
  case helpers of
    Nothing -> Right ()
    Just file -> case contents file of
      Emission _ calls _ _ _ _ entry _ edges _ _ -> do
        L.ensure (L.isNothing entry && L.null edges && L.all (\s -> L.not (special (nameOf s))) (exports file)) "invalid CGU helper entry"
        L.ensure (L.all runtimeCall calls) "unexpected CGU helper reference"
  rows <- L.traverseEither describe units
  let offers (owner, names, _, _) = L.map (\n -> (n, owner)) names
      owners = M.fromList compareString (L.concatMap offers rows)
      row (owner, _, calls, deps) = do
        let needed = sorted (L.mapMaybe (\s -> M.lookup compareString (nameOf s) owners) calls)
        L.ensure (L.eqList eqString deps needed) "CGU provider mismatch"
        Right (owner, needed)
  graph <- L.traverseEither row rows
  let ids = L.map L.fst graph
  order <- case L.reverse ids of
    [] -> Right []
    root : _ -> Plan.runtimeInitOrder root graph
  L.ensure (L.eqList eqString ids order) "invalid CGU init order"
  case contents glue of
    Emission _ calls roots _ _ _ entry fallback trace _ tags -> do
      let expected = L.map (\i -> "mlf_u_" ++ i ++ "_init") order
          initCalls = L.filter initName (L.map nameOf calls)
          allowed = Set.fromList compareString roots
          legal s = initName (nameOf s) || runtimeCall s || Set.member compareString (nameOf s) allowed
          abi (Symbol n _ args results) =
            if eqString n "main"
              then L.eqList eqString args ["LI32", "LPtr"] && L.eqList eqString results ["LI32"]
              else eqString n "mlf_entry" && L.null args && L.eqList eqString results ["LGc"]
          published = exports glue
      L.ensure (L.eqMaybe eqString entry (Just "mlf_entry") && L.eqList eqString (sorted (L.map nameOf published)) ["main", "mlf_entry"] && L.all abi published) "invalid CGU glue ABI"
      L.ensure (L.null fallback && L.null tags && L.all legal calls) "unexpected CGU glue reference"
      L.ensure (L.eqList eqString expected trace && L.eqList eqString (L.sortBy compareString initCalls) (sorted trace)) "incomplete or unordered CGU initializers"

validate :: Plan -> Either String ()
validate plan@(Plan input units helpers glue runtime stack) = do
  triple <- P.canonical input
  let files = ordered plan
      paths = L.append (L.map L.fst (runtimeFiles runtime)) (L.map objectPathOf files)
      symbols = runtimeSymbols runtime
      callRoots file = case contents file of
        Emission _ _ roots _ _ _ _ _ _ _ _ -> roots
      compatibleUnit file = compatible (objectKey glue) (objectKey file)
      keys = L.map (\file -> keyDigest (objectKey file)) files
  L.ensure (L.all (\(_, digest) -> R.validDigest digest) (runtimeFiles runtime) && L.all O.absolute paths) "invalid CGU link inputs"
  case runtime of
    RuntimeObject _ _ _ -> Right ()
    RuntimeArchives core _ sys _ args _ ->
      L.ensure (L.eqList eqString args (R.archiveLinkArgs (if P.darwin triple then "Darwin" else "") core sys)) "invalid runtime archive order"
  L.ensure (L.length paths == Set.size (Set.fromList compareString paths)) "duplicate CGU object path"
  L.ensure (L.length keys == Set.size (Set.fromList compareString keys)) "duplicate CGU key"
  L.ensure (L.all compatibleUnit (glue : units)) "incompatible CGU environments"
  L.ensure (L.all (validPort triple) symbols) "invalid runtime symbol"
  roots <- publicRoots (L.concatMap callRoots (glue : units))
  case helpers of
    Nothing -> L.ensure (L.null roots) "missing shared helpers"
    Just file -> case (sharedRoots (objectKey file), contents file) of
      (Just expected, Emission defs _ extra _ _ _ _ _ _ _ _) ->
        L.ensure (L.not (L.null roots) && compatibleHelper (objectKey glue) (objectKey file) && L.null extra && L.eqList eqString roots expected && L.eqList eqString roots (L.sortBy compareString (L.map nameOf (public defs)))) "shared helper union mismatch"
      _ -> Left "invalid shared object key"
  -- Runtime symbols may resolve calls, never CGU initialization edges.
  let available = if P.windows triple then Symbol "___chkstk_ms" "win64" [] [] : symbols else symbols
  checkInitializers units helpers glue available
  final <- L.foldEither (scanObject triple) (Scan M.empty M.empty 0 0) files
  case final of
    Scan definitions _ count size -> do
      owners <- L.foldEither insertSymbol definitions available
      stackChecks triple stack count size
      let checkFile () file = case contents file of
            Emission _ calls _ _ _ _ _ _ _ _ _ -> L.foldEither (\_ call -> checkCall owners call) () calls
      L.foldEither checkFile () files

verifyInput :: String -> String -> String -> Int -> IO ()
verifyInput triple path digest size = case Target.parseTriple triple of
  Nothing -> requireIO False ("unsupported CGU object target: " ++ triple)
  Just target -> do
    bytes <- readBytes path
    n <- lengthByteArray bytes
    actual <- byteArrayDigest bytes
    requireIO (n > 0 && (size == 0 || size == n) && eqString digest actual) ("CGU link input changed: " ++ path)
    checked <- Native.checkProviderObject (Just target) bytes n
    case checked of
      Left err -> requireIO False (path ++ ": " ++ err)
      Right () -> ioReturn ()

archiveDigest :: String -> IO String
archiveDigest path = do
  bytes <- readBytes path
  n <- lengthByteArray bytes
  requireIO (n > 8) ("empty CGU archive: " ++ path)
  let magic i =
        if i == 8
          then ioReturn ()
          else do
            byte <- readByteArray bytes i
            requireIO (byte == stringCodeAt "!<arch>\n" i) ("invalid CGU archive: " ++ path)
            magic (i + 1)
  magic 0
  byteArrayDigest bytes

-- Match only the extension. Keep the original path for slot checks, the
-- ordered link key and both reads, including on case-sensitive filesystems.
archiveName :: String -> Bool
archiveName path =
  let matches lower upper =
        let n = stringLength lower
            start = stringLength path - n
            go i =
              if i == n
                then True
                else
                  let c = stringCodeAt path (start + i)
                   in (c == stringCodeAt lower i || c == stringCodeAt upper i) && go (i + 1)
         in start >= 0 && go 0
   in matches ".a" ".A" || matches ".lib" ".LIB"

-- The driver runs in the slot, while the parent hashes the original names.
-- Check the execution host's roots before any normalization. A UNC prefix
-- alone does not identify a share, and device namespaces are not shares.
hostAbsolute :: Bool -> String -> Bool
hostAbsolute windows path =
  let component name =
        let valid i =
              if i == stringLength name
                then True
                else
                  stringCodeAt name i
                    >= 32
                    && L.not (L.elem eqString (O.char name i) ["\"", "*", ":", "<", ">", "?", "|"])
                    && valid (i + 1)
         in stringLength name > 0 && L.not (O.ends "." name || O.ends " " name) && valid 0
      unc = case O.split 47 (O.normalize path) of
        "" : "" : server : share : _ -> component server && component share
        _ -> False
   in L.not (O.starts "@" path || Host.hasNul path 0)
        && (if windows then Host.driveRoot path || (Host.uncRoot path && unc) else O.starts "/" path)

-- The driver supplies self-contained options and absolute archives. Object
-- inputs belong in the plan. Neither stdin nor an option terminator is a flag.
archiveOperands :: Bool -> [String] -> Either String [String]
archiveOperands windows flags =
  let collect acc arg =
        if O.starts "-" arg && L.not (eqString arg "-" || eqString arg "--")
          then Right acc
          else
            if archiveName arg && hostAbsolute windows arg
              then Right (arg : acc)
              else Left ("invalid CGU driver operand: " ++ arg)
   in L.mapEither L.reverse (L.foldEither collect [] flags)

verifyInputs :: Plan -> [String] -> IO [String]
verifyInputs plan@(Plan triple _ _ _ runtime _) archives = do
  let check pending = case pending of
        [] -> ioReturn ()
        ObjectFile path (Receipt _ _ sha n _) : more -> do
          verifyInput triple path sha n
          check more
      archive path expected = do
        actual <- archiveDigest path
        requireIO (eqString actual expected) ("CGU archive changed: " ++ path)
      driverFiles acc paths = case paths of
        [] -> ioReturn (L.reverse acc)
        path : rest -> do
          sha <- archiveDigest path
          driverFiles (sha : acc) rest
  check (ordered plan)
  case runtime of
    RuntimeObject path digest _ -> verifyInput triple path digest 0
    RuntimeArchives core a sys b _ _ -> do
      archive core a
      archive sys b
  driverFiles [] archives

-- A link receipt also commits to the actual executable. Reuse requires an
-- intact response file and program, not just the link key.
linkReceipt :: String -> ByteArray -> IO ByteArray
linkReceipt key executable = do
  digest <- byteArrayDigest executable
  n <- lengthByteArray executable
  requireIO (n > 0) "empty CGU program"
  byteArrayFromString (J.render (J.object [("format", J.str "mlf.link/v1"), ("key", J.str key), ("sha256", J.str digest), ("size", J.num n)]) ++ "\n")

unchanged :: String -> ByteArray -> IO Bool
unchanged path expected = do
  exists <- regular path
  if exists then readBytes path >>= byteArrayEqual expected else ioReturn False

-- The caller retains the input leases. Normalize only the ephemeral
-- staging directory in the ordered command used as the link identity.
link :: ResponseDialect -> String -> Driver -> Plan -> IO (Either String Result)
link quoting slot driver plan = do
  windows <- Crate.hostWindows
  linkOnHost windows quoting slot driver plan

linkOnHost :: Bool -> ResponseDialect -> String -> Driver -> Plan -> IO (Either String Result)
linkOnHost windows quoting slot (Driver clang identity pre post) plan@(Plan input _ _ _ runtime _) =
  let files = ordered plan
      objects = L.map objectPathOf files
      paths = L.append objects (runtimeArgs runtime)
      flags = L.append pre post
      protected archives = clang : L.append objects (L.append (L.map L.fst (runtimeFiles runtime)) archives)
      name = if P.windows input then "program.exe" else "program"
      program = O.join slot name
      record = O.join slot "link.json"
      rsp = O.join slot "objects.rsp"
      args dialect responsePath outputPath = clang : L.append pre (L.append (linkFlags dialect responsePath) (L.append post ["-o", outputPath]))
      objectDigest (ObjectFile _ (Receipt _ _ sha _ _)) = sha
      prepare = do
        validate plan
        triple <- P.canonical input
        dialect <- dialectFor triple
        L.ensure (L.all (hostAbsolute windows) (slot : paths)) "invalid CGU link path for host"
        L.ensure (R.validDigest identity && hostAbsolute windows clang && L.not (L.any (\arg -> Host.hasNul arg 0) flags)) "invalid CGU driver"
        archives <- archiveOperands windows flags
        body <- response quoting paths
        Right (triple, dialect, body, archives)
   in case prepare of
        Left err -> ioReturn (Left err)
        Right (triple, dialect, body, archives) ->
          withSlot
            slot
            [name, "link.json", "objects.rsp"]
            (protected archives)
            ( do
                extra <- verifyInputs plan archives
                bytes <- byteArrayFromString body
                rspHash <- byteArrayDigest bytes
                key <-
                  frameDigest
                    [ Text "mlf.link/v1",
                      Text triple,
                      Text identity,
                      texts (args dialect "objects.rsp" name),
                      Text rspHash,
                      texts paths,
                      texts (L.map objectDigest files),
                      texts (L.map L.snd (runtimeFiles runtime)),
                      texts extra
                    ]
                ready <- regular program
                intact <- unchanged rsp bytes
                ok <-
                  if ready && intact
                    then do
                      exe <- readBytes program
                      n <- lengthByteArray exe
                      if n == 0 then ioReturn False else linkReceipt key exe >>= unchanged record
                    else ioReturn False
                if ok
                  then ioReturn (Retained program)
                  else
                    withStage
                      slot
                      ( \stage -> do
                          let temp = O.join stage name
                              responseFile = O.join stage "objects.rsp"
                              relative = O.join (O.base stage) "objects.rsp"
                              receipt = O.join stage "link.json"
                          writeChecked responseFile bytes
                          status <- O.exec slot (args dialect relative temp) "" "" "" 1800
                          requireIO (status == 0) ("CGU link failed: " ++ showInt status)
                          executable <- readBytes temp
                          expected <- linkReceipt key executable
                          after <- verifyInputs plan archives
                          requireIO (L.eqList eqString extra after) "driver archive changed during link"
                          stable <- unchanged responseFile bytes
                          requireIO stable "CGU response changed during link"
                          writeChecked receipt expected
                          replace responseFile rsp
                          replace temp program
                          replace receipt record
                          ioReturn (Relinked program)
                      )
            )
