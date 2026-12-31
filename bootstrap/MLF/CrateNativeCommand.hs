-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module MLF.CrateNativeCommand
  ( Plan,
    LibraryRequest (..),
    programRequest,
    libraryRequest,
    libraryOutputs,
    installedLibrary,
    installedProgram,
    emitLibrary,
    emitLibraryUsing,
    emitLibraryRetaining,
    emitLibraryObjectRetaining,
    emitLibraryObjectRetainingFor,
    emitCompiledLibraryObjectFor,
    lowerLibraryObject,
    lowerLibraryObjectFor,
    emitObjectFile,
    emitObjectFileFor,
    emitObjectRetained,
    emitObjectRetainedFor,
    emitCompiledObjectFor,
    protectObject,
    protectOutputs,
    writeObject,
    recordedLibraryProof,
    emitFile,
    emitRetained,
    nativeContract,
    nativeContractHeader,
    Program,
    programChunks,
    programObjects,
    programDecisions,
    emitDependencies,
    prepareDependencies,
  )
where

import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.Bitstream as W
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateCodegen as CrateCodegen
import qualified Bootstrap.CrateSession as Session
import qualified Bootstrap.Host as Host
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.LLVM.Codegen as Codegen
import qualified Bootstrap.Map as SourceMap
import qualified Bootstrap.NCG as NCG
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.Native.Prepare as Prepare
import qualified Bootstrap.NativeCrate as NativeCrate
import qualified Bootstrap.Set as Set
import qualified Bootstrap.Std as L
import Bootstrap.Types
import qualified Bootstrap.UnfoldingArtifact as UT
import qualified Bootstrap.X.Pretty as Pretty
import MLF.Primitive
import qualified Package.Build as B
import qualified Package.DependencyMode as DependencyMode
import qualified Package.Json as J
import qualified Package.NativeArtifact as NativeArtifact
import qualified Package.OS as OS

fatal message = do
  catching <- getEnv "MLF_INTERNAL_CATCH_FATAL"
  if eqString catching "1"
    then ioError (userError (textToChars (OS.fatalPrefix ++ message)))
    else ioBind (putErr (message ++ "\n")) (\_ -> exitWith 1)

requireResult :: forall a. Either String a -> IO a
requireResult result = case result of Left message -> fatal message; Right value -> ioReturn value

data Plan = Plan String String String J.Json J.Json

data LibraryRequest = LibraryRequest String String J.Json J.Json (Maybe String) J.Json

readRequest kind path = do
  value <- ioBind (NativeArtifact.readJson path) requireResult
  requireResult
    ( do
        format <- NativeArtifact.pinText "format" value
        actual <- NativeArtifact.pinText "kind" value
        L.ensure (eqString format "mlf-native-request-v1" && eqString actual kind) "invalid native emission request"
        Right value
    )

parseUnfoldingTables :: J.Json -> Either String J.Json
parseUnfoldingTables value = case value of
  J.Null -> Right J.empty
  J.Object entries -> do
    _ <-
      L.traverseEither
        ( \(crate, entry) -> do
            L.ensure (stringLength crate > 0) "empty crate id in unfolding_tables"
            _ <- NativeArtifact.filePin entry
            iface <- NativeArtifact.pinText "interface_sha256" entry
            L.ensure (UT.validDigest iface) ("invalid interface_sha256 in unfolding_tables: " ++ crate)
            Right ()
        )
        entries
    Right (J.Object entries)
  _ -> Left "invalid unfolding_tables object"

parseOptionalUnfoldingsOut :: J.Json -> Either String (Maybe String)
parseOptionalUnfoldingsOut value = case value of
  J.Null -> Right Nothing
  J.String path -> do
    L.ensure (stringLength path > 0 && L.not (Storage.hasNul path 0)) "invalid unfoldings output path"
    Right (Just path)
  _ -> Left "invalid unfoldings output path"

programRequest path = do
  request <- readRequest "program" path
  requireResult
    ( do
        dependencies <- NativeArtifact.pinText "dependencies" request
        digest <- NativeArtifact.pinHash request
        target <- NativeArtifact.pinText "target" request
        report <- NativeArtifact.pinText "report" request
        tables <- parseUnfoldingTables (J.get "unfolding_tables" request)
        Right (Plan dependencies digest target (J.getObject "checked_unfoldings" request) tables, report)
    )

libraryRequest path = do
  request <- readRequest "library" path
  requireResult
    ( do
        identity <- NativeArtifact.pinText "identity" request
        contract <- NativeArtifact.pinText "contract" request
        unfoldingsOut <- parseOptionalUnfoldingsOut (J.get "unfoldings" request)
        tables <- parseUnfoldingTables (J.get "unfolding_tables" request)
        Right
          ( LibraryRequest
              identity
              contract
              (J.getObject "checked_closure" request)
              (J.get "direct_providers" request)
              unfoldingsOut
              tables
          )
    )

-- This same parsed request drives the checked preflight and every later
-- writer, including the unsupported-library contract and closure proof.
libraryOutputs :: LibraryRequest -> Maybe String -> [String]
libraryOutputs (LibraryRequest _ contract _ _ unfoldingsOut _) closure =
  contract : L.mapMaybe L.id [unfoldingsOut, closure]

nativeContractHeader = contractHeaderFor NativeCrate.compatible

contractHeaderFor scope owner identity =
  J.object
    [ ("format", J.str NativeArtifact.crateFormat),
      ("export_abi", J.str (NativeCrate.exportABI scope)),
      ("runtime_abi", J.str LLVM.runtimeAbi),
      ("crate_id", J.str owner),
      ("identity", J.str identity)
    ]

nativeContract = nativeContractFor NativeCrate.compatible

nativeContractFor scope contract =
  let binding slot (key, ty) =
        J.object
          [ ("key", J.str key),
            ("slot", J.num slot),
            ("type", J.str (Pretty.prettyType ty))
          ]
      bindings rows = J.array (L.mapIndexed binding rows)
      tag (name, (index, arity)) =
        J.object
          [ ("arity", J.num arity),
            ("name", J.str name),
            ("tag", J.num index)
          ]
      directWorker dw =
        J.object
          [ ("arity", J.num (Codegen.directExportArity dw)),
            ("slot", J.num (Codegen.directExportSlot dw)),
            ("strict_order", J.array (L.map J.num (Codegen.directExportStrictOrder dw)))
          ]
      directImport (NativeCrate.DirectImportUse crate depId slot impSlot arity order) =
        J.object
          [ ("arity", J.num arity),
            ("crate", J.str crate),
            ("identity", J.str depId),
            ("import_slot", J.num impSlot),
            ("slot", J.num slot),
            ("strict_order", J.array (L.map J.num order))
          ]
      header = contractHeaderFor scope (NativeCrate.contractCrate contract) (NativeCrate.contractIdentity contract)
      base =
        J.set
          "status"
          (J.str "eligible")
          ( J.set
              "constructor_tags"
              (J.array (L.map tag (NativeCrate.contractTags contract)))
              ( J.set
                  "imports"
                  (bindings (NativeCrate.contractImports contract))
                  (J.set "exports" (bindings (NativeCrate.contractExports contract)) header)
              )
          )
      workers = NativeCrate.contractDirectWorkers contract
      directImports = NativeCrate.contractDirectImports contract
      withWorkers = if L.null workers then base else J.set "direct_workers" (J.array (L.map directWorker workers)) base
   in if L.null directImports
        then withWorkers
        else J.set "direct_imports" (J.array (L.map directImport directImports)) withWorkers

parseNatural :: J.Json -> Either String Int
parseNatural value = case value of
  J.Number _ -> case NativeArtifact.naturalValue value of
    Just number -> Right number
    Nothing -> Left "invalid natural number in direct worker metadata"
  _ -> Left "expected natural number in direct worker metadata"

parseStrictOrder :: Int -> J.Json -> Either String [Int]
parseStrictOrder arity value = case value of
  J.Array items -> do
    indices <- L.traverseEither parseNatural items
    L.ensure
      ( L.all (\i -> i < arity) indices
          && L.length indices
          == L.length (L.nubBy (\a b -> a == b) indices)
      )
      "invalid direct worker strict_order"
    Right indices
  _ -> Left "invalid direct worker strict_order"

parseDirectProviders :: J.Json -> Either String (Map String NativeCrate.DirectProviderWorker)
parseDirectProviders value = case value of
  J.Null -> Right SourceMap.empty
  J.Array providers ->
    let parseWorker crate depId row = do
          key <- NativeArtifact.pinText "key" row
          slot <- parseNatural (J.get "slot" row)
          arity <- parseNatural (J.get "arity" row)
          L.ensure (arity >= 1) "invalid direct worker arity"
          order <- parseStrictOrder arity (J.get "strict_order" row)
          Right (key, NativeCrate.DirectProviderWorker crate depId slot arity order)
        parseProvider row = do
          crate <- NativeArtifact.pinText "crate_id" row
          depId <- NativeArtifact.pinText "identity" row
          L.ensure (CrateCodegen.validDigest depId) "invalid direct provider identity"
          case J.get "workers" row of
            J.Array ws -> L.traverseEither (parseWorker crate depId) ws
            _ -> Left "invalid direct provider workers"
     in do
          groups <- L.traverseEither parseProvider providers
          Right (SourceMap.fromList compareString (L.concat groups))
  _ -> Left "invalid direct_providers array"

parseDirectWorkers :: J.Json -> Either String [Codegen.DirectWorkerExport]
parseDirectWorkers saved = case J.get "direct_workers" saved of
  J.Null -> Right []
  J.Array rows ->
    L.traverseEither
      ( \row -> do
          slot <- parseNatural (J.get "slot" row)
          arity <- parseNatural (J.get "arity" row)
          L.ensure (arity >= 1) "invalid direct worker arity"
          order <- parseStrictOrder arity (J.get "strict_order" row)
          Right (Codegen.DirectWorkerExport slot arity order)
      )
      rows
  _ -> Left "invalid direct_workers array"

parseDirectImports :: J.Json -> Either String [NativeCrate.DirectImportUse]
parseDirectImports saved = case J.get "direct_imports" saved of
  J.Null -> Right []
  J.Array rows ->
    L.traverseEither
      ( \row -> do
          crate <- NativeArtifact.pinText "crate" row
          depId <- NativeArtifact.pinText "identity" row
          L.ensure (CrateCodegen.validDigest depId) "invalid direct import identity"
          slot <- parseNatural (J.get "slot" row)
          impSlot <- parseNatural (J.get "import_slot" row)
          arity <- parseNatural (J.get "arity" row)
          L.ensure (arity >= 1) "invalid direct import arity"
          order <- case J.get "strict_order" row of
            J.Null -> Right []
            other -> parseStrictOrder arity other
          Right (NativeCrate.DirectImportUse crate depId slot impSlot arity order)
      )
      rows
  _ -> Left "invalid direct_imports array"

-- A package build already pins these exact implementation bytes in its
-- native cache key. Old requests keep their header-only behavior.
maxNonTailUnfoldingBytes :: Int
maxNonTailUnfoldingBytes = 524288

maxNonTailSymbolBytes :: Int
maxNonTailSymbolBytes = 8192

readU32LE :: ByteArray -> Int -> IO Int
readU32LE bytes offset = do
  b0 <- readByteArray bytes offset
  b1 <- readByteArray bytes (offset + 1)
  b2 <- readByteArray bytes (offset + 2)
  b3 <- readByteArray bytes (offset + 3)
  ioReturn (b0 + shiftLInt b1 8 + shiftLInt b2 16 + shiftLInt b3 24)

readVarint :: ByteArray -> Int -> Int -> Int -> Int -> IO (Maybe (Int, Int))
readVarint bytes pos end shift acc =
  if pos >= end || shift > 28
    then ioReturn Nothing
    else do
      byte <- readByteArray bytes pos
      let next = orInt acc (shiftLInt (andInt byte 127) shift)
      if andInt byte 128 == 0
        then ioReturn (Just (next, pos + 1))
        else readVarint bytes (pos + 1) end (shift + 7) next

-- Pre-decode bound on binary symbol lengths: OpenFragment's canonical stamp
-- escapes each string literal via Pretty.escapeFrom, so a single large
-- unused string literal would dominate consumer compile time even when
-- total .mlfco bytes are small.
symbolsWithinLimit :: Int -> ByteArray -> Int -> IO Bool
symbolsWithinLimit limit bytes size =
  if size < 80
    then ioReturn True
    else do
      isBin <- W.hasMagic bytes
      if L.not isBin
        then ioReturn True
        else do
          symbolCount <- readU32LE bytes 28
          symbolOffset <- readU32LE bytes 32
          symbolLength <- readU32LE bytes 36
          let symbolEnd = symbolOffset + symbolLength
          if symbolOffset /= 80 || symbolLength < 0 || symbolEnd > size
            then ioReturn True
            else
              let scan remaining pos =
                    if remaining <= 0 || pos >= symbolEnd
                      then ioReturn True
                      else do
                        step <- readVarint bytes pos symbolEnd 0 0
                        case step of
                          Nothing -> ioReturn True
                          Just (len, afterLen) ->
                            if len > limit
                              then ioReturn False
                              else
                                if len < 0 || afterLen + len > symbolEnd
                                  then ioReturn True
                                  else scan (remaining - 1) (afterLen + len)
               in scan symbolCount symbolOffset

-- An installed link owns the immutable bodies admitted by its resolver.
-- The ordinary reader may re-open an older object format on a cache miss.
-- An installed request must stay within the admitted pairs, even on fallback.
data Bodies
  = Ordinary (Map String Artifact.CrateObject)
  | Installed NativeCrate.Scope (Map String (String, Artifact.CrateObject))

scopeOf bodies = case bodies of
  Ordinary _ -> NativeCrate.compatible
  Installed scope _ -> scope

snapshot bodies headers file bytes = case bodies of
  Ordinary _ -> Artifact.decodeInterfaceSnapshot headers file bytes
  Installed _ _ -> case SourceMap.lookup compareString file headers of
    Nothing -> ioReturn (Left "missing installed interface")
    Just (Artifact.PublishedMetadata saved result) -> do
      same <- Storage.sameBytes bytes saved
      ioReturn (if same then result else Left ("installed interface changed: " ++ file))

installedBody objects (metadata, iface) file expected = do
  let path = Artifact.objectPath metadata
  L.ensure (eqString path file) ("installed fallback location: " ++ file)
  case SourceMap.lookup compareString path objects of
    Nothing -> Left ("missing installed object: " ++ path)
    Just (digest, object) -> do
      L.ensure
        (eqString (Artifact.crateId iface) (Artifact.crateId (Artifact.objectInterface object)))
        "installed fallback owner"
      case expected of
        Nothing -> Right object
        Just pin -> do
          L.ensure (eqString pin digest) ("installed fallback digest: " ++ file)
          Right object

readBody bodies headers row@(metadata, iface) expected = case bodies of
  Ordinary retained -> case expected of
    Nothing -> Artifact.readClosureObject Nothing retained headers row
    Just (path, digest) -> Artifact.readPinnedObjectWithInterfaces headers path digest iface
  Installed _ objects -> case expected of
    Nothing -> ioReturn (installedBody objects row (Artifact.objectPath metadata) Nothing)
    Just (file, pin) -> ioReturn (installedBody objects row file (Just pin))

verifyAdmittedInterfaceDigest bodies snapshots metadata iface expected proof = do
  _ <-
    if J.has metadata proof
      then do
        proofDigest <- requireResult (NativeArtifact.pinText metadata proof)
        requireResult
          ( L.ensure
              (eqString expected proofDigest)
              ("unfolding table interface SHA-256 differs from checked closure: " ++ Artifact.crateId iface)
          )
      else ioReturn ()
  rawIface <- Storage.readRaw metadata
  ifaceBytes <- requireResult rawIface
  actualIface <- byteArrayDigest ifaceBytes
  decodedIface <- ioBind (snapshot bodies snapshots metadata ifaceBytes) requireResult
  _ <-
    requireResult
      ( L.ensure
          (Artifact.sameAdmittedInterface iface decodedIface)
          ("checked interface changed during unfolding admission: " ++ metadata)
      )
  requireResult
    ( L.ensure
        (eqString actualIface expected)
        ("unfolding table interface SHA-256 mismatch: " ++ Artifact.crateId iface)
    )

canonicalTargetPath :: String -> IO String
canonicalTargetPath = Session.canonicalTargetPath

-- Check both directions before discovering candidates, including the
-- implicit pool derived from checked objects without any table pins.
loadUnfoldings snapshots proof unfoldingTables bodies rows root =
  if NativeCrate.isIsolated (scopeOf bodies)
    then do
      _ <- requireResult (L.ensure (L.null (J.items unfoldingTables)) "isolated native request cannot use unfolding tables")
      ioReturn (SourceMap.empty, SourceMap.empty, Nothing)
    else loadCompatibleUnfoldings snapshots proof unfoldingTables bodies rows root

loadCompatibleUnfoldings snapshots proof unfoldingTables bodies rows root =
  let wanted = NativeCrate.unfoldingRequests root
      tailWanted = NativeCrate.tailUnfoldingRequests root
      selectKeys = Set.union compareString wanted (NativeCrate.crateForeignKeys root)
      headers = L.map L.snd rows
      owner = Artifact.crateId (Artifact.objectInterface root)
      hasAny keys iface = L.any (\b -> Set.member compareString (L.fst b) keys) (Artifact.crateBindings iface)
      decodeVerified bytes iface =
        ioBind
          ( Artifact.decodeObjectWithOpenReader
              Nothing
              ( \input expected ->
                  Artifact.decodeOpenObject
                    input
                    expected
                    (Artifact.openInterfaceDependencies headers expected)
              )
              iface
              bytes
          )
          requireResult
      collectLegacy isBuiltin iface object known poolKnown =
        let ownExports = Set.fromList compareString (L.map L.fst (Artifact.crateBindings iface))
            poolWanted = Set.union compareString wanted ownExports
         in if isBuiltin
              then
                let builtinKnown =
                      SourceMap.map
                        (\(_, u) -> (0 - 1, u))
                        (NativeCrate.collectUnfoldingsWithDepth wanted object SourceMap.empty)
                    builtinPool =
                      SourceMap.map
                        (\(_, u) -> (0 - 1, u))
                        (NativeCrate.collectUnfoldingsWithDepth poolWanted object SourceMap.empty)
                 in (SourceMap.union compareString known builtinKnown, SourceMap.union compareString poolKnown builtinPool)
              else (NativeCrate.collectUnfoldingsWithDepth wanted object known, NativeCrate.collectUnfoldingsWithDepth poolWanted object poolKnown)
      load current@(known, poolKnown, saved) row@(metadata, iface) =
        let cid = Artifact.crateId iface
            path = Artifact.objectPath metadata
            isBuiltin = eqString cid Artifact.builtinCrateIdentity
            hasTablePin = J.has cid unfoldingTables
            pinned = J.has path proof
            needsTail = hasAny tailWanted iface
            needsAny = hasAny wanted iface
         in if eqString owner cid
              then ioReturn current
              else
                if hasTablePin
                  then do
                    let pinEntry = J.get cid unfoldingTables
                        ifaceExports = Set.fromList compareString (L.map L.fst (Artifact.crateBindings iface))
                    (mlfuPath, mlfuSha) <- requireResult (NativeArtifact.filePin pinEntry)
                    pinIfaceSha <- requireResult (NativeArtifact.pinText "interface_sha256" pinEntry)
                    verifyAdmittedInterfaceDigest bodies snapshots metadata iface pinIfaceSha proof
                    rawMlfu <- Storage.readRaw mlfuPath
                    mlfuBytes <- requireResult (L.mapLeft (\err -> mlfuPath ++ ": " ++ err) rawMlfu)
                    table <- ioBind (UT.decodeTableBytesSelective UT.artifactBudget ifaceExports selectKeys cid pinIfaceSha mlfuSha mlfuBytes) requireResult
                    let nextKnown = NativeCrate.unfoldingsFromTable wanted table known
                        nextPool = NativeCrate.allUnfoldingsFromTable table poolKnown
                    seq (SourceMap.size nextKnown) (seq (SourceMap.size nextPool) (ioReturn (nextKnown, nextPool, saved)))
                  else
                    if Set.null wanted || (L.not isBuiltin && (L.not pinned || L.not needsAny))
                      then ioReturn current
                      else
                        if pinned
                          then do
                            digest <- requireResult (NativeArtifact.pinText path proof)
                            raw <- Storage.readRaw path
                            bytes <- requireResult raw
                            actual <- byteArrayDigest bytes
                            _ <- requireResult (L.ensure (eqString actual digest) ("checked object SHA-256 mismatch: " ++ path))
                            allow <-
                              if needsTail || isBuiltin
                                then ioReturn True
                                else do
                                  size <- lengthByteArray bytes
                                  if size > maxNonTailUnfoldingBytes
                                    then ioReturn False
                                    else symbolsWithinLimit maxNonTailSymbolBytes bytes size
                            if L.not allow
                              then ioReturn current
                              else do
                                object <- case bodies of
                                  Ordinary _ -> decodeVerified bytes iface
                                  Installed _ objects -> requireResult (installedBody objects row path (Just digest))
                                case collectLegacy isBuiltin iface object known poolKnown of
                                  (nextKnown, nextPool) ->
                                    seq (SourceMap.size nextKnown) (seq (SourceMap.size nextPool) (ioReturn (nextKnown, nextPool, saved)))
                          else do
                            -- Optional until selection proves a native factory needs it.
                            loaded <- readBody bodies headers row Nothing
                            case loaded of
                              Left _ -> ioReturn current
                              Right object -> case collectLegacy isBuiltin iface object known poolKnown of
                                (nextKnown, nextPool) ->
                                  seq (SourceMap.size nextKnown) (seq (SourceMap.size nextPool) (ioReturn (nextKnown, nextPool, Just object)))
   in case (proof, unfoldingTables) of
        (J.Object [], J.Object []) -> ioReturn (SourceMap.empty, SourceMap.empty, Nothing)
        (J.Object _, J.Object tablePins) -> do
          let depCrates = Set.fromList compareString (L.map (\(_, iface) -> Artifact.crateId iface) rows)
          _ <-
            requireResult
              ( L.traverseEither
                  ( \(cid, _) ->
                      L.ensure
                        (L.not (eqString owner cid) && Set.member compareString cid depCrates)
                        ("unfolding_tables references unknown dependency crate: " ++ cid)
                  )
                  tablePins
              )
          (known, poolKnown, saved) <- L.foldM load (SourceMap.empty, SourceMap.empty, Nothing) rows
          ioReturn (SourceMap.map L.snd known, poolKnown, saved)
        _ -> fatal "invalid checked unfolding pins"

-- Bind a one-use retained emission to the very same checked files used by
-- native admission. Only the newly produced root is relocated on publication.
recordedLibraryProof report metadata rows supplied providers unfoldingTables = do
  inputs <- ioBind (NativeArtifact.producerInputsFor J.empty rows) requireResult
  case L.lookup eqString metadata inputs of
    Nothing -> fatal "missing retained library root"
    Just root -> do
      let closure = J.get "checked_closure" root
      -- Recording a complete snapshot must preserve every caller constraint.
      case supplied of
        J.Object pins ->
          if L.all (\(path, digest) -> J.has path closure && J.equal digest (J.get path closure)) pins
            then ioReturn ()
            else fatal "explicit pin does not match the retained library closure"
        _ -> fatal "invalid retained library pin map"
      let base = J.object [("root", J.str metadata), ("checked_closure", closure)]
      withProviders <- case providers of
        J.Null -> ioReturn base
        _ -> do
          digest <- ioBind (byteArrayFromString (J.render providers)) byteArrayDigest
          ioReturn (J.set "direct_providers_sha256" (J.str digest) base)
      saved <- case unfoldingTables of
        J.Object [] -> ioReturn withProviders
        J.Null -> ioReturn withProviders
        _ -> do
          digest <- ioBind (byteArrayFromString (J.render unfoldingTables)) byteArrayDigest
          ioReturn (J.set "unfolding_tables_sha256" (J.str digest) withProviders)
      J.write report saved
      ioReturn closure

-- The installed closure is already complete. A request can constrain it
-- further, but cannot substitute a different checked interface or body.
checkProof (B.Installation _ headers _ objects _ _) proof =
  let verify (file, value) = do
        expected <- case value of
          J.String text -> ioReturn text
          _ -> fatal ("invalid installed proof digest: " ++ file)
        digest <- case SourceMap.lookup compareString file objects of
          Just (pin, _) -> ioReturn pin
          Nothing -> case SourceMap.lookup compareString file headers of
            Just (Artifact.PublishedMetadata bytes _) -> byteArrayDigest bytes
            Nothing -> fatal ("unknown installed proof path: " ++ file)
        requireResult (L.ensure (eqString digest expected) ("installed proof mismatch: " ++ file))
   in case proof of
        J.Object entries -> L.mapM_ verify entries
        _ -> fatal "expected installed proof object"

protectOutputs outputs inputs = do
  let names path = [path, path ++ ".new"]
      check remaining = case remaining of
        [] -> ioReturn ()
        path : rest -> do
          protectObject path (L.append inputs (L.concatMap names rest))
          check rest
  check outputs
  separate <- Session.separateWriters (L.concatMap names outputs) inputs
  requireResult (L.ensure separate "installed output overlaps another output or input")

installedLibrary closure@(B.Installation scope headers rows objects _ root) plan request output target = do
  parsed@(LibraryRequest key report proof providers unfoldings tables) <- libraryRequest request
  identity <- NativeArtifact.factoryIdentity scope key
  let inputs = L.map (\(_, row) -> J.getText "path" "" row) (J.items tables)
      outputs = if eqString output "" then [] else [output]
      load = ioReturn (Right (headers, (rows, root)))
      bodies = Installed scope objects
  protectOutputs
    (L.append outputs (libraryOutputs parsed Nothing))
    (plan : request : L.append inputs (B.installationFiles closure))
  checkProof closure proof
  case target of
    Nothing -> libraryUsing bodies load identity report proof providers unfoldings tables
    Just selected -> do
      emitLibraryObjectUsing
        bodies
        (NativeCrate.prepareLibraryFor scope)
        selected
        (NCG.emitObjectFor selected)
        output
        load
        identity
        report
        proof
        providers
        unfoldings
        tables
      ioReturn []

installedProgram closure@(B.Installation scope headers rows objects _ root) plan request output target = do
  (native@(Plan path _ targetFile proof _), report) <- programRequest request
  let outputs = if eqString output "" then [report] else [output, report]
      bodies = Installed scope objects
  protectOutputs outputs (plan : request : path : targetFile : B.installationFiles closure)
  checkProof closure proof
  case target of
    Nothing -> do
      generated <- buildPinned (protectOutputs outputs) Nothing (emitDependenciesFor scope) native headers bodies rows root
      saveProgram report generated
    Just selected -> do
      emitObjectPinnedUsing
        (protectOutputs outputs)
        (prepareDependenciesFor scope)
        selected
        (NCG.emitObjectFor selected)
        output
        native
        report
        headers
        bodies
        rows
        root
      ioReturn []

emitLibrary file = emitLibrarySnapshot (CrateCodegen.loadNativeFileSnapshot file)

emitLibraryUsing = emitLibraryRetaining SourceMap.empty

-- Keep the final rename separate from generation. Neither an unsupported
-- lowering nor a rejected direct worker contract may publish an object.
writeObject path bytes = do
  scratch <- fileExists (path ++ ".new")
  _ <- requireResult (L.ensure (L.not scratch) "object scratch path already exists")
  CrateCodegen.nativePhase "write_ms" (\x -> seq x ()) (ioBind (Storage.writeRawAtomic path bytes) requireResult)

protectObject output paths = do
  _ <- requireResult (L.ensure (L.not (eqString output "" || OS.starts "--" output || Storage.hasNul output 0)) "invalid --object path")
  compiler <- getExecutablePath
  let same = Session.sameTargetName (Host.driveRoot compiler || Host.uncRoot compiler)
  destination <- canonicalTargetPath output
  scratch <- canonicalTargetPath (output ++ ".new")
  targets <- L.mapM canonicalTargetPath (compiler : paths)
  _ <-
    requireResult
      ( L.ensure
          ( L.not (same destination scratch)
              && L.not (L.elem same destination targets)
              && L.not (L.elem same scratch targets)
          )
          "native object output would replace a compilation input or report"
      )
  ioReturn ()

emitLibraryRetaining snapshots load =
  emitLibrarySnapshot
    (do loaded <- load; ioReturn (L.mapEither (snapshots,) loaded))

emitLibrarySnapshot = libraryUsing (Ordinary SourceMap.empty)

libraryUsing bodies =
  libraryRetaining
    bodies
    (\templates providers identity headers root -> ioReturn (NativeCrate.emitLibraryFor (scopeOf bodies) templates providers identity headers root))
    (\_ -> ioReturn [])

-- Both package builds and sealed installations lower a checked provider
-- through this gate before publishing any native bytes.
lowerLibraryObjectFor = lowerLibraryFor NativeCrate.compatible

lowerLibraryFor scope target lower symbol prepared = case prepared of
  Left message -> ioReturn (Left message)
  Right (Left reason) -> ioReturn (Right (Left reason))
  Right (Right (unit, confirm)) -> do
    generated <- CrateCodegen.lowerObjectFor target lower unit
    ioReturn
      ( do
          Prepare.NativeObject bytes exported references <- generated
          contract <- confirm exported references
          _ <- NativeArtifact.validateContractFor scope Prepare.runtimeAbi (NativeCrate.contractCrate contract) symbol (nativeContractFor scope contract)
          Right (Right (bytes, contract))
      )

lowerLibraryObject = lowerLibraryObjectFor Target.defaultTarget

emitLibraryObjectRetainingFor = emitLibraryObjectUsing (Ordinary SourceMap.empty) NativeCrate.prepareLibraryWithDirect

-- Derive both the pin inventory and the native contracts from the same
-- compilation. Disk loads still construct fresh contracts from their rows.
emitCompiledLibraryObjectFor target lower output metadata compiled =
  let root = Session.compiledObject compiled
      rows = Session.compiledInterfacesWithRoot compiled metadata
      load = ioReturn (Right (Session.compiledHeaders compiled metadata, (rows, root)))
      prepare templates workers symbol _ _ = NativeCrate.prepareCompiledLibraryWithDirect compiled templates workers symbol
   in emitLibraryObjectUsing (Ordinary SourceMap.empty) prepare target lower output load

emitLibraryObjectUsing bodies prepare target lower output load identity report proof providers unfoldingsOut tables = do
  let generate templates workers symbol headers root = do
        let prepared = prepare templates workers symbol headers root
            demand result = case result of
              Right (Right (unit, _)) -> LLVM.demandNativeUnit unit
              _ -> ()
        ready <- CrateCodegen.nativePhase "prepare_library_ms" demand (ioReturn prepared)
        lowerLibraryFor (scopeOf bodies) target lower symbol ready
  let inputs = L.map (\(_, row) -> J.getText "path" "" row) (J.items tables)
      protected = report : (report ++ ".new") : (case unfoldingsOut of Nothing -> inputs; Just path -> path : (path ++ ".new") : inputs)
      guarded = do
        loaded <- load
        case loaded of
          Left _ -> ioReturn loaded
          Right (_, (rows, _)) -> do
            protectObject output (L.append protected (L.concatMap (\(file, _) -> [file, Artifact.objectPath file]) rows))
            ioReturn loaded
  bytes <- libraryRetaining bodies generate fatal guarded identity report proof providers unfoldingsOut tables
  writeObject output bytes

emitLibraryObjectRetaining = emitLibraryObjectRetainingFor Target.defaultTarget

libraryRetaining bodies generate unsupported load identity report proof providersJson unfoldingsOut unfoldingTablesJson = do
  if CrateCodegen.validDigest identity then ioReturn () else fatal "invalid native crate identity"
  let scope = scopeOf bodies
  _ <-
    requireResult
      ( L.ensure
          (L.not (NativeCrate.isIsolated scope && L.isJust unfoldingsOut))
          "isolated native request cannot publish unfoldings"
      )
  _ <-
    requireResult
      ( L.ensure
          ( L.not (NativeCrate.isIsolated scope)
              || (case providersJson of J.Null -> True; J.Array [] -> True; _ -> False)
          )
          "isolated native request cannot use direct providers"
      )
  providers <- requireResult (parseDirectProviders providersJson)
  (snapshots, (rows, root)) <- ioBind load requireResult
  let owner = Artifact.crateId (Artifact.objectInterface root)
  (templates, poolKnown, _) <- loadUnfoldings snapshots proof unfoldingTablesJson bodies rows root
  result <- ioBind (generate templates providers identity (L.map L.snd rows) root) requireResult
  case result of
    Left reason -> do
      J.write
        report
        ( J.set
            "status"
            (J.str "unsupported")
            (J.set "reason" (J.str reason) (contractHeaderFor scope owner identity))
        )
      unsupported reason
    Right (chunks, contract) -> do
      case unfoldingsOut of
        Nothing -> ioReturn ()
        Just outPath -> do
          rootMetadata <- case L.find (\(_, iface) -> eqString (Artifact.crateId iface) owner) rows of
            Nothing -> fatal ("missing root interface path for unfolding table: " ++ owner)
            Just (path, _) -> ioReturn path
          outTarget <- canonicalTargetPath outPath
          outTempTarget <- canonicalTargetPath (outPath ++ ".new")
          rootTarget <- canonicalTargetPath rootMetadata
          rootObjTarget <- canonicalTargetPath (Artifact.objectPath rootMetadata)
          reportTarget <- canonicalTargetPath report
          reportTempTarget <- canonicalTargetPath (report ++ ".new")
          let protectedTargets = [rootTarget, rootObjTarget, reportTarget, reportTempTarget]
              collides target = L.any (eqString target) protectedTargets
          _ <-
            requireResult
              ( L.ensure
                  ( L.not
                      ( eqString outPath rootMetadata
                          || eqString outPath (Artifact.objectPath rootMetadata)
                          || eqString outPath report
                          || eqString outPath (report ++ ".new")
                          || collides outTarget
                          || collides outTempTarget
                      )
                  )
                  ("unfoldings output path collides with interface, object or contract path: " ++ outPath)
              )
          rawIface <- Storage.readRaw rootMetadata
          ifaceBytes <- requireResult rawIface
          rootIfaceSha <- byteArrayDigest ifaceBytes
          decodedRootIface <- ioBind (snapshot bodies snapshots rootMetadata ifaceBytes) requireResult
          _ <-
            requireResult
              ( L.ensure
                  (Artifact.sameAdmittedInterface (Artifact.objectInterface root) decodedRootIface)
                  ("root checked interface changed while emitting unfolding table: " ++ rootMetadata)
              )
          _ <-
            if J.has rootMetadata proof
              then do
                expected <- requireResult (NativeArtifact.pinText rootMetadata proof)
                requireResult
                  ( L.ensure
                      (eqString rootIfaceSha expected)
                      ("root interface SHA-256 mismatch while emitting unfolding table: " ++ rootMetadata)
                  )
              else ioReturn ()
          table <- requireResult (NativeCrate.extractUnfoldingTable UT.artifactBudget owner rootIfaceSha root poolKnown)
          encodedBytes <- byteArrayFromString (UT.encodeTable table)
          _ <- ioBind (Storage.writeRawAtomic outPath encodedBytes) requireResult
          ioReturn ()
      J.write report (nativeContractFor scope contract)
      ioReturn chunks

data Program output = Program output [J.Json] [DependencyMode.Decision]

programChunks (Program chunks _ _) = chunks

programObjects (Program _ objects _) = objects

programDecisions (Program _ _ rows) = rows

decision :: (String, String, String) -> DependencyMode.Decision
decision (crate, mode, reason) =
  DependencyMode.Decision
    crate
    (case mode of "native" -> DependencyMode.Native; "unused" -> DependencyMode.Unused; _ -> DependencyMode.CheckedIR)
    reason

saveProgram report = saveProgramWith L.id report

saveProgramWith enrich report (Program chunks objects choices) = do
  let selected =
        L.mapMaybe
          ( \row -> case row of
              DependencyMode.Decision crate DependencyMode.Native _ -> Just crate
              _ -> Nothing
          )
          choices
      modes =
        J.object
          [ ("format", J.str NativeArtifact.reportFormat),
            ("selected", J.stringArray selected),
            ("dependency_modes", J.array (L.map DependencyMode.json choices))
          ]
  J.write report (enrich (J.set "objects" (J.array objects) modes))
  ioReturn chunks

emitFile plan report file = do
  (snapshots, (rows, root)) <- ioBind (CrateCodegen.loadNativeFileSnapshot file) requireResult
  emitPinned plan report snapshots SourceMap.empty rows root

emitRetained plan report prefix snapshots retained interfaces root = do
  metadata <- canonicalPath (prefix ++ ".mlfci")
  let iface = Artifact.objectInterface root
  emitPinned plan report (snapshots metadata) retained (L.snoc interfaces (metadata, iface)) root

-- Checking a root initially needs only its own checked object. The linker
-- identifies reachable implementors from declaration references and native
-- factory arguments, and requests checked bodies only when it needs them.
emitPinned plan report snapshots retained rows initial = do
  result <- buildPinned (\_ -> ioReturn ()) Nothing emitDependenciesUsing plan snapshots (Ordinary retained) rows initial
  saveProgram report result

emitObjectFileFor target lower output plan report file = do
  (snapshots, (rows, root)) <- ioBind (CrateCodegen.loadNativeFileSnapshot file) requireResult
  emitObjectPinnedFor target lower output plan report snapshots SourceMap.empty rows root

emitObjectFile = emitObjectFileFor Target.defaultTarget

emitObjectRetainedFor target lower output plan report prefix snapshots retained interfaces root = do
  metadata <- canonicalPath (prefix ++ ".mlfci")
  let iface = Artifact.objectInterface root
  emitObjectPinnedFor target lower output plan report (snapshots metadata) retained (L.snoc interfaces (metadata, iface)) root

emitObjectRetained = emitObjectRetainedFor Target.defaultTarget

emitCompiledObjectFor target lower output plan report prefix retained compiled = do
  metadata <- canonicalPath (prefix ++ ".mlfci")
  let root = Session.compiledObject compiled
      rows = Session.compiledInterfacesWithRoot compiled metadata
      produce templates verify requests _ = NativeCrate.prepareCompiledProgramWithDirect compiled templates verify requests
  emitObjectPinnedUsing (\_ -> ioReturn ()) (buildDependenciesUsing NativeCrate.compatible compatibleKeys produce) target lower output plan report (Session.compiledHeaders compiled metadata) (Ordinary retained) rows root

emitObjectPinnedFor target lower output plan report snapshots retained =
  emitObjectPinnedUsing (\_ -> ioReturn ()) prepareDependenciesUsing target lower output plan report snapshots (Ordinary retained)

emitObjectPinnedUsing guard generate target lower output plan@(Plan path _ targetFile _ _) report snapshots bodies rows initial = do
  let protect files = do guard files; protectObject output files
      prepare = buildPinned protect (Just target) generate plan snapshots bodies rows initial
  program <- CrateCodegen.nativePhase "prepare_pinned_ms" (\p -> LLVM.demandNativeUnit (programChunks p)) prepare
  let metadata = L.concatMap (\(file, _) -> [file, Artifact.objectPath file]) rows
  protectObject output (path : targetFile : report : (report ++ ".new") : metadata)
  Prepare.NativeObject bytes _ references <- ioBind (CrateCodegen.lowerObjectFor target lower (programChunks program)) requireResult
  digest <- byteArrayDigest bytes
  let reference (symbol, arity) = J.object [("symbol", J.str symbol), ("arity", J.num arity)]
      enrich modes =
        J.set
          "object_sha256"
          (J.str digest)
          (J.set "direct_references" (J.array (L.map reference references)) modes)
  _ <- saveProgramWith enrich report program
  writeObject output bytes

-- A malformed native pin can select a checked fallback. Even then the
-- report and output must not overwrite any file named by the provider.
providerFiles bodies fields row = case bodies of
  Ordinary _ -> NativeArtifact.pinnedFiles fields row
  Installed _ _ ->
    let path (name, value) = case value of
          J.String text -> if eqString name "path" && stringLength text > 0 then Just text else Nothing
          _ -> Nothing
        paths (key, value) = case value of
          J.Object entries -> if L.elem eqString key fields then L.mapMaybe path entries else []
          _ -> []
     in L.concatMap paths (J.items row)

buildPinned protect directTarget generate (Plan path digest target proof unfoldingTables) snapshots bodies rows initial = do
  pins <- ioBind (NativeArtifact.readPinnedPlanUsing (scopeOf bodies) protect directTarget (providerFiles bodies) (snapshot bodies snapshots) path digest target rows) requireResult
  let byCrate = SourceMap.fromList compareString (L.map (\pin -> (NativeArtifact.pinnedCrate pin, pin)) pins)
      findPin crate = SourceMap.lookup compareString crate byCrate
      headers = L.map L.snd rows
      locations = SourceMap.fromList compareString (L.map (\row -> (Artifact.crateId (L.snd row), row)) rows)
      load (crate, why) = case SourceMap.lookup compareString crate locations of
        Nothing -> ioReturn (Left ("unknown implementation: " ++ crate))
        Just row -> do
          result <- case findPin crate of
            Nothing -> readBody bodies headers row Nothing
            Just pin -> case NativeArtifact.pinnedChecked pin of
              Nothing -> ioReturn (Left "no checked fallback is pinned")
              Just checked -> readBody bodies headers row (Just checked)
          ioReturn (L.mapLeft (\message -> crate ++ ": " ++ why ++ "; " ++ message) result)
  _ <- case unfoldingTables of
    J.Object entries ->
      requireResult
        ( L.traverseEither
            ( \(cid, entry) -> case findPin cid of
                Nothing -> Left ("unfolding_tables references crate absent from pinned native plan: " ++ cid)
                Just pin -> do
                  (planPath, planSha, planIfaceSha) <- case NativeArtifact.pinnedUnfoldings pin of
                    Nothing -> Left ("pinned native plan has no unfolding table for crate: " ++ cid)
                    Just pinned -> Right pinned
                  (reqPath, reqSha) <- NativeArtifact.filePin entry
                  reqIfaceSha <- NativeArtifact.pinText "interface_sha256" entry
                  L.ensure
                    (eqString reqPath planPath && eqString reqSha planSha && eqString reqIfaceSha planIfaceSha)
                    ("unfolding_tables pin differs from verified native plan: " ++ cid)
            )
            entries
        )
    _ -> ioReturn []
  (templates, _, saved) <- loadUnfoldings snapshots proof unfoldingTables bodies rows initial
  let builtin = case (bodies, findPin Artifact.builtinCrateIdentity) of
        (Ordinary _, Nothing) -> saved
        _ -> Nothing
  ioBind (generate templates builtin pins headers load initial) requireResult

-- Disk package plans and installed compiler registries differ only in how
-- they authenticate providers and obtain a requested checked body. Selection,
-- mixed linking, fallback and final object revalidation are shared here.
emitDependencies ::
  [NativeArtifact.Pinned] ->
  [Artifact.CrateInterface] ->
  ((String, String) -> IO (Either String Artifact.CrateObject)) ->
  Artifact.CrateObject ->
  IO (Either String (Program [String]))
emitDependencies = emitDependenciesUsing SourceMap.empty Nothing

prepareDependencies ::
  [NativeArtifact.Pinned] ->
  [Artifact.CrateInterface] ->
  ((String, String) -> IO (Either String Artifact.CrateObject)) ->
  Artifact.CrateObject ->
  IO (Either String (Program Prepare.PreparedNativeUnit))
prepareDependencies = prepareDependenciesUsing SourceMap.empty Nothing

prepareDependenciesUsing = prepareDependenciesFor NativeCrate.compatible

emitDependenciesUsing = emitDependenciesFor NativeCrate.compatible

compatibleKeys = L.either (\_ -> []) L.id

pinnedKeys scope keys = if NativeCrate.isIsolated scope then keys else Right (compatibleKeys keys)

prepareDependenciesFor scope = buildDependenciesUsing scope (pinnedKeys scope) (NativeCrate.preparePinnedProgram scope)

emitDependenciesFor scope = buildDependenciesUsing scope (pinnedKeys scope) (NativeCrate.emitPinnedProgram scope)

buildDependenciesUsing scope importKeys produce templates builtin pins headers load initial =
  let root = Artifact.crateId (Artifact.objectInterface initial)
      -- A failed pin still participates in selection and checked fallback.
      -- Keep direct metadata errors for verification against the layout.
      prepare pin =
        let contract = NativeArtifact.pinnedContract pin
         in (pin, L.bindEither contract parseDirectWorkers, L.bindEither contract parseDirectImports)
      prepared = L.map prepare pins
      byCrate = SourceMap.fromList compareString (L.map (\row@(pin, _, _) -> (NativeArtifact.pinnedCrate pin, row)) prepared)
      findPin crate = case SourceMap.lookup compareString crate byCrate of
        Nothing -> Nothing
        Just (pin, _, _) -> Just pin
      keys pin = L.mapEither (\saved -> L.map (J.getText "key" "") (J.values (J.get "imports" saved))) (NativeArtifact.pinnedContract pin)
      request (pin, workers, imports) =
        let directWorkers = L.either (\_ -> []) L.id workers
            directImports = L.either (\_ -> []) L.id imports
         in (NativeArtifact.pinnedCrate pin, NativeArtifact.pinnedIdentity pin, importKeys (keys pin), (directWorkers, directImports))
      requests = L.map request prepared
      stripDirect value = case value of
        J.Object rows ->
          J.Object
            ( L.filter
                ( \(k, _) ->
                    L.not (eqString k "direct_workers" || eqString k "direct_imports")
                )
                rows
            )
        other -> other
      comparable contract = if NativeCrate.isIsolated scope then contract else stripDirect contract
      verify expected = case SourceMap.lookup compareString (NativeCrate.contractCrate expected) byCrate of
        Nothing -> Left "missing native provider pin"
        Just (pin, workers, imports) -> do
          contract <- NativeArtifact.pinnedContract pin
          _ <- workers
          _ <- imports
          L.ensure
            (J.equal (comparable contract) (comparable (nativeContractFor scope expected)))
            "native producer contract differs from checked interface layouts"
      -- A combined ABI failure may admit several fallback choices. Load
      -- one available body, then let reachability and compatibility settle
      -- again before requiring another native-only provider to fall back.
      available pending failure = case pending of
        [] -> ioReturn (Left failure)
        row : rest -> do
          result <- load row
          case result of
            Right body -> ioReturn (Right [(row, body)])
            Left message -> available rest (if eqString failure "" then message else failure)
      allBodies pending = case pending of
        [] -> ioReturn (Right [])
        row : rest -> do
          result <- load row
          case result of
            Left message -> ioReturn (Left message)
            Right body -> do
              later <- allBodies rest
              ioReturn (L.mapEither ((row, body) :) later)
      selected decisions = L.mapMaybe (\(crate, mode, _) -> if eqString mode "native" then findPin crate else Nothing) decisions
      attempt bodies = produce templates verify requests headers bodies root
      -- Supplying an opaque body would itself mark it used. Only accept a
      -- complete link when an active factory independently requires a builtin
      -- binding. A dependency-free builtin cannot activate that factory.
      first = case builtin of
        Nothing -> attempt [initial]
        Just object ->
          let iface = Artifact.objectInterface object
              names = Set.fromList compareString (L.map L.fst (Artifact.crateBindings iface))
              needs pin = L.any (\key -> Set.member compareString key names) (compatibleKeys (keys pin))
           in if L.null (Artifact.crateDependencies iface) && L.any needs pins
                then case attempt [object, initial] of
                  ready@(Right (Right (_, decisions))) -> if L.any needs (selected decisions) then ready else attempt [initial]
                  _ -> attempt [initial]
                else attempt [initial]
      run bodies loadedCrates result = do
        case result of
          Left message -> ioReturn (Left message)
          Right step -> case step of
            Right (chunks, decisions) -> do
              files <- L.mapM selectedObject (selected decisions)
              ioReturn
                ( L.mapEither
                    (\objects -> Program chunks objects (L.map decision decisions))
                    (L.traverseEither (\value -> value) files)
                )
            Left [] -> ioReturn (Left "native dependency resolution made no progress")
            Left wanted -> do
              let fresh = L.filter (\row -> L.not (SourceMap.member compareString (L.fst row) loadedCrates)) wanted
                  ordinary = L.filter (L.compose L.isNothing (L.compose findPin L.fst)) fresh
              if L.null fresh
                then ioReturn (Left ("native dependency fallback made no progress: " ++ L.fst (L.head wanted)))
                else do
                  loaded <- if L.null ordinary then available fresh "" else allBodies ordinary
                  case loaded of
                    Left message -> ioReturn (Left message)
                    Right entries ->
                      let next = L.append (L.map L.snd entries) bodies
                          loadedNext = SourceMap.union compareString (SourceMap.fromList compareString (L.map L.fst entries)) loadedCrates
                       in run next loadedNext (attempt next)
   in run [initial] SourceMap.empty first

selectedObject pin = do
  let crate = NativeArtifact.pinnedCrate pin
      object = NativeArtifact.pinnedObject pin
      path = L.fst object
      digest = L.snd object
  current <- NativeArtifact.digestFile path
  ioReturn
    ( do
        actual <- current
        L.ensure (eqString actual digest) (crate ++ ": native object changed during code generation")
        Right (J.object [("dependency", J.str crate), ("path", J.str path), ("sha256", J.str digest)])
    )
