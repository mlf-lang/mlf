-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module MLF.CrateNativeCommand
  ( Plan,
    LibraryRequest (..),
    programRequest,
    libraryRequest,
    emitLibrary,
    emitLibraryUsing,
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
  )
where

import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.Bitstream as W
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateCodegen as CrateCodegen
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.LLVM.Build as Build
import qualified Bootstrap.LLVM.Codegen as Codegen
import qualified Bootstrap.Map as SourceMap
import qualified Bootstrap.NativeCrate as NativeCrate
import qualified Bootstrap.Set as Set
import qualified Bootstrap.Std as L
import Bootstrap.Types
import qualified Bootstrap.UnfoldingArtifact as UT
import qualified Bootstrap.X.Pretty as Pretty
import MLF.Primitive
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

nativeContractHeader owner identity =
  J.object
    [ ("format", J.str NativeArtifact.crateFormat),
      ("export_abi", J.str NativeCrate.nativeABI),
      ("runtime_abi", J.str LLVM.runtimeAbi),
      ("crate_id", J.str owner),
      ("identity", J.str identity)
    ]

nativeContract contract =
  let binding slot (key, ty) =
        J.object
          [ ("slot", J.num slot),
            ("key", J.str key),
            ("type", J.str (Pretty.prettyType ty))
          ]
      bindings rows = J.array (L.mapIndexed binding rows)
      tag (name, (index, arity)) =
        J.object
          [ ("name", J.str name),
            ("tag", J.num index),
            ("arity", J.num arity)
          ]
      encodeCprReturn cpr = case cpr of
        Build.DirectCprProd2 ctor ctorTag ->
          J.object
            [ ("kind", J.str "prod2"),
              ("ctor", J.str ctor),
              ("tag", J.num ctorTag)
            ]
        Build.DirectCprSum1 c1 t1 a1 c2 t2 a2 ->
          J.object
            [ ("kind", J.str "sum1"),
              ( "ctors",
                J.array
                  [ J.object [("name", J.str c1), ("tag", J.num t1), ("arity", J.num a1)],
                    J.object [("name", J.str c2), ("tag", J.num t2), ("arity", J.num a2)]
                  ]
              )
            ]
      withOptionalCpr cprOpt obj = case cprOpt of
        Nothing -> obj
        Just dcpr -> J.set "cpr_return" (encodeCprReturn dcpr) obj
      directWorker dw =
        withOptionalCpr
          (Codegen.directExportCpr dw)
          ( J.object
              [ ("slot", J.num (Codegen.directExportSlot dw)),
                ("arity", J.num (Codegen.directExportArity dw)),
                ("strict_order", J.array (L.map J.num (Codegen.directExportStrictOrder dw)))
              ]
          )
      directImport (NativeCrate.DirectImportUse crate depId slot impSlot arity order cprOpt) =
        withOptionalCpr
          cprOpt
          ( J.object
              [ ("crate", J.str crate),
                ("identity", J.str depId),
                ("slot", J.num slot),
                ("import_slot", J.num impSlot),
                ("arity", J.num arity),
                ("strict_order", J.array (L.map J.num order))
              ]
          )
      header = nativeContractHeader (NativeCrate.contractCrate contract) (NativeCrate.contractIdentity contract)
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
  J.Number text ->
    if stringLength text
      > 0
      && stringLength text
      < 11
      && L.all (\i -> let c = stringCodeAt text i in c >= 48 && c <= 57) (L.range 0 (stringLength text - 1))
      then Right (readInt text)
      else Left "invalid natural number in direct worker metadata"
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

parseTagNatural :: J.Json -> Either String Int
parseTagNatural value = case value of
  J.Number text ->
    if stringLength text
      > 0
      && stringLength text
      < 19
      && L.all (\i -> let c = stringCodeAt text i in c >= 48 && c <= 57) (L.range 0 (stringLength text - 1))
      then Right (readInt text)
      else Left "invalid tag number in direct worker cpr_return"
  _ -> Left "expected tag number in direct worker cpr_return"

parseCprReturn :: J.Json -> Either String (Maybe Build.DirectCprReturn)
parseCprReturn value = case value of
  J.Null -> Right Nothing
  J.Object _ -> case J.get "kind" value of
    J.String "prod2" -> do
      ctor <- NativeArtifact.pinText "ctor" value
      ctorTag <- parseTagNatural (J.get "tag" value)
      Right (Just (Build.DirectCprProd2 ctor ctorTag))
    J.String "sum1" -> case J.get "ctors" value of
      J.Array [row1, row2] -> do
        c1 <- NativeArtifact.pinText "name" row1
        t1 <- parseTagNatural (J.get "tag" row1)
        a1 <- parseNatural (J.get "arity" row1)
        c2 <- NativeArtifact.pinText "name" row2
        t2 <- parseTagNatural (J.get "tag" row2)
        a2 <- parseNatural (J.get "arity" row2)
        L.ensure
          ( compareString c1 c2
              < 0
              && t1
              /= t2
              && (a1 == 0 || a1 == 1)
              && (a2 == 0 || a2 == 1)
              && (a1 + a2 >= 1)
          )
          "invalid sum1 cpr_return metadata"
        Right (Just (Build.DirectCprSum1 c1 t1 a1 c2 t2 a2))
      _ -> Left "invalid sum1 cpr_return ctors"
    _ -> Left "invalid direct worker cpr_return kind"
  _ -> Left "invalid direct worker cpr_return"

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
          cprOpt <- parseCprReturn (J.get "cpr_return" row)
          Right (key, NativeCrate.DirectProviderWorker crate depId slot arity order cprOpt)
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
          cprOpt <- parseCprReturn (J.get "cpr_return" row)
          Right (Codegen.DirectWorkerExport slot arity order cprOpt)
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
          cprOpt <- parseCprReturn (J.get "cpr_return" row)
          Right (NativeCrate.DirectImportUse crate depId slot impSlot arity order cprOpt)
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

verifyAdmittedInterfaceDigest metadata iface expected proof = do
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
  decodedIface <- ioBind (Artifact.decodeInterfaceBytes ifaceBytes) requireResult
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
canonicalTargetPath path = do
  exists <- fileExists path
  if exists
    then canonicalPath path
    else
      let norm = OS.normalize path
          dir = OS.parent norm
          name = OS.base norm
       in do
            dirExists <- directoryExists dir
            if dirExists
              then do
                canonDir <- canonicalPath dir
                ioReturn (canonDir ++ ("/" ++ name))
              else ioReturn norm

loadUnfoldings proof unfoldingTables retained rows root =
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
      load (known, poolKnown) row@(metadata, iface) =
        let cid = Artifact.crateId iface
            path = Artifact.objectPath metadata
            isBuiltin = eqString cid Artifact.builtinCrateIdentity
            hasTablePin = J.has cid unfoldingTables
            pinned = J.has path proof
            needsTail = hasAny tailWanted iface
            needsAny = hasAny wanted iface
         in if eqString owner cid
              then ioReturn (known, poolKnown)
              else
                if hasTablePin
                  then do
                    let pinEntry = J.get cid unfoldingTables
                        ifaceExports = Set.fromList compareString (L.map L.fst (Artifact.crateBindings iface))
                    (mlfuPath, mlfuSha) <- requireResult (NativeArtifact.filePin pinEntry)
                    pinIfaceSha <- requireResult (NativeArtifact.pinText "interface_sha256" pinEntry)
                    verifyAdmittedInterfaceDigest metadata iface pinIfaceSha proof
                    rawMlfu <- Storage.readRaw mlfuPath
                    mlfuBytes <- requireResult (L.mapLeft (\err -> mlfuPath ++ ": " ++ err) rawMlfu)
                    table <- ioBind (UT.decodeTableBytesSelective UT.artifactBudget ifaceExports selectKeys cid pinIfaceSha mlfuSha mlfuBytes) requireResult
                    let nextKnown = NativeCrate.unfoldingsFromTable wanted table known
                        nextPool = NativeCrate.allUnfoldingsFromTable table poolKnown
                    seq (SourceMap.size nextKnown) (seq (SourceMap.size nextPool) (ioReturn (nextKnown, nextPool)))
                  else
                    if Set.null wanted || (L.not isBuiltin && (L.not pinned || L.not needsAny))
                      then ioReturn (known, poolKnown)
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
                              then ioReturn (known, poolKnown)
                              else do
                                object <- decodeVerified bytes iface
                                case collectLegacy isBuiltin iface object known poolKnown of
                                  (nextKnown, nextPool) ->
                                    seq (SourceMap.size nextKnown) (seq (SourceMap.size nextPool) (ioReturn (nextKnown, nextPool)))
                          else do
                            -- Unpinned builtin in emitPinned (IR-linked or unused): optional for
                            -- unfolding. An absent unused builtin must not fail before dependency
                            -- selection; if the checked root actually reaches builtin,
                            -- emitDependenciesUsing still requires and authenticates it.
                            loaded <- Artifact.readClosureObject Nothing retained headers row
                            case loaded of
                              Left _ -> ioReturn (known, poolKnown)
                              Right object -> case collectLegacy isBuiltin iface object known poolKnown of
                                (nextKnown, nextPool) ->
                                  seq (SourceMap.size nextKnown) (seq (SourceMap.size nextPool) (ioReturn (nextKnown, nextPool)))
   in case (proof, unfoldingTables) of
        (J.Object [], J.Object []) -> ioReturn (SourceMap.empty, SourceMap.empty)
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
          (known, poolKnown) <- L.foldM load (SourceMap.empty, SourceMap.empty) rows
          ioReturn (SourceMap.map L.snd known, poolKnown)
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

emitLibrary file = emitLibraryUsing (CrateCodegen.loadNativeFile file)

emitLibraryUsing load identity report proof providersJson unfoldingsOut unfoldingTablesJson = do
  if CrateCodegen.validDigest identity then ioReturn () else fatal "invalid native crate identity"
  providers <- requireResult (parseDirectProviders providersJson)
  (rows, root) <- ioBind load requireResult
  let owner = Artifact.crateId (Artifact.objectInterface root)
  (templates, poolKnown) <- loadUnfoldings proof unfoldingTablesJson SourceMap.empty rows root
  result <- requireResult (NativeCrate.emitLibraryWithDirect templates providers identity (L.map L.snd rows) root)
  case result of
    Left reason -> do
      J.write
        report
        ( J.set
            "status"
            (J.str "unsupported")
            (J.set "reason" (J.str reason) (nativeContractHeader owner identity))
        )
      ioReturn []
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
          decodedRootIface <- ioBind (Artifact.decodeInterfaceBytes ifaceBytes) requireResult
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
      J.write report (nativeContract contract)
      ioReturn chunks

data Program = Program [String] [J.Json] [DependencyMode.Decision]

programChunks (Program chunks _ _) = chunks

programObjects (Program _ objects _) = objects

programDecisions (Program _ _ rows) = rows

decision :: (String, String, String) -> DependencyMode.Decision
decision (crate, mode, reason) =
  DependencyMode.Decision
    crate
    (case mode of "native" -> DependencyMode.Native; "unused" -> DependencyMode.Unused; _ -> DependencyMode.CheckedIR)
    reason

saveProgram report (Program chunks objects choices) = do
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
  J.write report (J.set "objects" (J.array objects) modes)
  ioReturn chunks

emitFile plan report file = do
  (rows, root) <- ioBind (CrateCodegen.loadNativeFile file) requireResult
  emitPinned plan report SourceMap.empty rows root

emitRetained plan report prefix retained interfaces root = do
  metadata <- canonicalPath (prefix ++ ".mlfci")
  let iface = Artifact.objectInterface root
  emitPinned plan report retained (L.snoc interfaces (metadata, iface)) root

-- Checking a root initially needs only its own checked object. The linker
-- identifies reachable implementors from declaration references and native
-- factory arguments, and requests checked bodies only when it needs them.
emitPinned (Plan path digest target proof unfoldingTables) report retained rows initial = do
  pins <- ioBind (NativeArtifact.readPinnedPlan path digest target rows) requireResult
  let byCrate = SourceMap.fromList compareString (L.map (\pin -> (NativeArtifact.pinnedCrate pin, pin)) pins)
      findPin crate = SourceMap.lookup compareString crate byCrate
      headers = L.map L.snd rows
      locations = SourceMap.fromList compareString (L.map (\row -> (Artifact.crateId (L.snd row), row)) rows)
      load (crate, why) = case SourceMap.lookup compareString crate locations of
        Nothing -> ioReturn (Left ("unknown implementation: " ++ crate))
        Just row -> do
          result <- case findPin crate of
            Nothing -> Artifact.readClosureObject Nothing retained headers row
            Just pin -> case NativeArtifact.pinnedChecked pin of
              Nothing -> ioReturn (Left "no checked fallback is pinned")
              Just (file, expected) -> Artifact.readPinnedObjectWithInterfaces headers file expected (L.snd row)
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
  (templates, _) <- loadUnfoldings proof unfoldingTables retained rows initial
  result <- ioBind (emitDependenciesUsing templates pins headers load initial) requireResult
  saveProgram report result

-- Disk package plans and installed compiler registries differ only in how
-- they authenticate providers and obtain a requested checked body. Selection,
-- mixed linking, fallback and final object revalidation are shared here.
emitDependencies ::
  [NativeArtifact.Pinned] ->
  [Artifact.CrateInterface] ->
  ((String, String) -> IO (Either String Artifact.CrateObject)) ->
  Artifact.CrateObject ->
  IO (Either String Program)
emitDependencies = emitDependenciesUsing SourceMap.empty

emitDependenciesUsing templates pins headers load initial =
  let root = Artifact.crateId (Artifact.objectInterface initial)
      byCrate = SourceMap.fromList compareString (L.map (\pin -> (NativeArtifact.pinnedCrate pin, pin)) pins)
      findPin crate = SourceMap.lookup compareString crate byCrate
      request pin =
        let contract = NativeArtifact.pinnedContract pin
            keys =
              L.either
                (\_ -> [])
                ( \saved ->
                    L.map
                      (J.getText "key" "")
                      (J.values (J.get "imports" saved))
                )
                contract
            directWorkers = L.either (\_ -> []) L.id (L.bindEither contract parseDirectWorkers)
            directImports = L.either (\_ -> []) L.id (L.bindEither contract parseDirectImports)
         in (NativeArtifact.pinnedCrate pin, NativeArtifact.pinnedIdentity pin, keys, (directWorkers, directImports))
      requests = L.map request pins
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
      verify expected = case findPin (NativeCrate.contractCrate expected) of
        Nothing -> Left "missing native provider pin"
        Just pin -> do
          contract <- NativeArtifact.pinnedContract pin
          _ <- parseDirectWorkers contract
          _ <- parseDirectImports contract
          L.ensure
            (J.equal (stripDirect contract) (stripDirect (nativeContract expected)))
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
              ioReturn (L.mapEither ((:) (row, body)) later)
      run bodies loadedCrates = do
        case NativeCrate.emitProgramFromInterfacesWithDirect templates verify requests headers bodies root of
          Left message -> ioReturn (Left message)
          Right step -> case step of
            Right (chunks, decisions) -> do
              let used = L.mapMaybe (\(crate, mode, _) -> if eqString mode "native" then findPin crate else Nothing) decisions
              files <- L.mapM selectedObject used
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
                      run
                        (L.append (L.map L.snd entries) bodies)
                        (SourceMap.union compareString (SourceMap.fromList compareString (L.map L.fst entries)) loadedCrates)
   in run [initial] SourceMap.empty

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
