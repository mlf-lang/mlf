-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Package.NativeArtifact where

import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.BinaryCodec as Bytes
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.Host as Host
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.Lexer as Lexer
import qualified Bootstrap.Map as M
import qualified Bootstrap.NCG.COFF as COFF
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.NativeCrate as NativeCrate
import qualified Bootstrap.Set as Set
import qualified Bootstrap.Std as S
import Bootstrap.Types
import MLF.Primitive
import qualified Package.Json as J
import qualified Package.OS as O
import qualified Package.Release as Release

crateFormat :: String
crateFormat = "MLF-NATIVE-CRATE-1"

exportAbi :: String
exportAbi = NativeCrate.nativeABI

reportFormat :: String
reportFormat = "MLF-NATIVE-PROGRAM-1"

pinnedPlanFormat :: String
pinnedPlanFormat = "MLF-PINNED-NATIVE-DEPENDENCIES-1"

-- Interfaces are keyed by logical crate ID in the handoff. Their digests
-- and the optional checked body come from the same admitted producer proof.
pinnedRow :: [(String, Artifact.CrateInterface)] -> String -> J.Json -> J.Json -> J.Json
pinnedRow = pinnedRowBy Artifact.crateId

pinnedRowBy :: forall a. (a -> String) -> [(String, a)] -> String -> J.Json -> J.Json -> J.Json
pinnedRowBy identify graphRows metadata inputs native =
  let checked = J.get "checked_closure" inputs
      member (path, iface) =
        if J.has path checked
          then
            Just
              ( J.object
                  [("crate_id", J.str (identify iface)), ("sha256", J.get path checked)]
              )
          else Nothing
      file path digest = J.object [("path", J.str path), ("sha256", digest)]
      interfaces =
        S.sortBy
          (\a b -> compareString (J.getText "crate_id" "" a) (J.getText "crate_id" "" b))
          (S.mapMaybe member graphRows)
      object = J.getText "path" "" native
      body = Artifact.objectPath metadata
      base =
        J.object
          [ ("crate_id", J.get "crate_id" native),
            ("identity", J.get "identity" native),
            ("interfaces", J.array interfaces),
            ("contract", file (O.parent object ++ "/contract.json") (J.get "contract_sha256" native)),
            ("object", file object (J.get "sha256" native)),
            ("checked", file body (J.get body checked))
          ]
   in if J.has "unfoldings_sha256" native
        then J.set "unfoldings" (file (O.parent object ++ "/unfoldings.mlfu") (J.get "unfoldings_sha256" native)) base
        else base

-- Clang supplies both values for the actual code generation flags. An
-- absent/ambiguous target header makes this target ineligible for reuse.
llvmHeader :: String -> String -> Either String String
llvmHeader key llvm =
  let prefix = key ++ " = \""
      rows = S.filter (O.starts prefix) (S.map O.trim (O.lines llvm))
   in case rows of
        [row] ->
          if O.ends "\"" row && stringLength row > stringLength prefix + 1
            then Right (stringSlice row (stringLength prefix) (stringLength row - stringLength prefix - 1))
            else Left ("invalid Clang " ++ key)
        _ -> Left ("missing or ambiguous Clang " ++ key)

targetConfig :: J.Json -> [String] -> J.Json -> String -> Either String J.Json
targetConfig tools flags profile llvm = do
  triple <- llvmHeader "target triple" llvm
  layout <- llvmHeader "target datalayout" llvm
  let fields = O.words "compiler clang ncg implementation-identity system machine native_environment runtime gmp windows"
  Right
    ( J.Object
        ( S.append
            [ ("target_triple", J.str triple),
              ("data_layout", J.str layout),
              ("runtime_abi", J.str LLVM.runtimeAbi),
              ("primitive_abi", J.str Lexer.primitiveAbi),
              ("builtin_interface", J.str Lexer.builtinInterfaceVersion),
              ("export_abi", J.str exportAbi),
              ("flags", J.stringArray flags),
              ("profile", profile)
            ]
            (S.map (\key -> (key, J.get key tools)) (S.filter (\key -> J.has key tools) fields))
        )
    )

producerInputsFromProof :: J.Json -> String -> J.Json -> J.Json
producerInputsFromProof target identity proof =
  J.object
    [("crate_id", J.str identity), ("target", target), ("checked_closure", proof)]

digestFile :: String -> IO (Either String String)
digestFile path = do
  exists <- fileExists path
  if S.not exists
    then ioReturn (Left ("missing artifact file: " ++ path))
    else do
      digest <- fileDigest path
      ioReturn (if Release.validDigest digest then Right digest else Left ("cannot hash artifact file: " ++ path))

-- The admitted graph is dependency-first. Hash each checked pair once for
-- the whole target and union already computed proofs through diamond imports.
producerInputsForWith ::
  (String -> IO (Either String String)) ->
  J.Json ->
  [(String, Artifact.CrateInterface)] ->
  IO (Either String [(String, J.Json)])
producerInputsForWith digest target interfaces = collectInputsWith digest target M.empty [] interfaces

producerInputsFor :: J.Json -> [(String, Artifact.CrateInterface)] -> IO (Either String [(String, J.Json)])
producerInputsFor target interfaces = producerInputsForWith digestFile target interfaces

collectInputsWith ::
  (String -> IO (Either String String)) ->
  J.Json ->
  Map String (Map String J.Json) ->
  [(String, J.Json)] ->
  [(String, Artifact.CrateInterface)] ->
  IO (Either String [(String, J.Json)])
collectInputsWith digest target done results interfaces = case interfaces of
  [] -> ioReturn (Right (S.reverse results))
  (path, iface) : rest -> do
    let object = Artifact.objectPath path; identity = Artifact.crateId iface
    metadataHash <- digest path
    bodyHash <- digest object
    let checked = do
          metadata <- metadataHash
          body <- bodyHash
          dependencies <-
            S.traverseEither
              ( \dep -> case M.lookup compareString (Artifact.dependencyId dep) done of
                  Nothing -> Left ("missing checked dependency: " ++ Artifact.dependencyId dep)
                  Just proof -> Right proof
              )
              (Artifact.crateDependencies iface)
          let own = M.fromList compareString [(path, J.str metadata), (object, J.str body)]
          Right (M.unions compareString (own : dependencies))
    case checked of
      Left message -> ioReturn (Left message)
      Right proof ->
        collectInputsWith
          digest
          target
          (M.insert compareString identity proof done)
          ((path, producerInputsFromProof target identity (J.Object (M.toList proof))) : results)
          rest

producerInputsWith ::
  ([String] -> IO (Either String [(String, Artifact.CrateInterface)])) ->
  (String -> IO (Either String String)) ->
  J.Json ->
  String ->
  IO (Either String J.Json)
producerInputsWith load digest target metadata = do
  loaded <- load [metadata]
  case loaded of
    Left message -> ioReturn (Left message)
    Right interfaces -> do
      inputs <- producerInputsForWith digest target interfaces
      path <- canonicalPath metadata
      ioReturn
        ( S.bindEither
            inputs
            ( \rows -> case S.lookup eqString path rows of
                Nothing -> Left ("missing native producer root: " ++ metadata)
                Just root -> Right root
            )
        )

producerInputs :: J.Json -> String -> IO (Either String J.Json)
producerInputs target metadata = producerInputsWith Artifact.loadInterfaces digestFile target metadata

nonempty :: J.Json -> Bool
nonempty value = case value of J.String text -> stringLength text > 0; _ -> False

natural :: J.Json -> Bool
natural value = case value of
  J.Number text ->
    let len = stringLength text
     in len > 0 && allDigits text 0 len
  _ -> False

-- Canonical slot keys are nonempty and strictly ascending. Each adjacent
-- pair therefore certifies both ordering and uniqueness, including imports.
validSlots :: J.Json -> Bool
validSlots value = case value of
  J.Array slots ->
    let walk previous index rows = case rows of
          [] -> True
          row : rest -> case row of
            J.Object _ ->
              J.equal (J.get "slot" row) (J.num index)
                && ( case J.get "key" row of
                       J.String key ->
                         compareString previous key
                           < 0
                           && nonempty (J.get "type" row)
                           && walk key (index + 1) rest
                       _ -> False
                   )
            _ -> False
     in walk "" 0 slots
  _ -> False

validTags :: J.Json -> Bool
validTags value = case value of
  J.Array rows ->
    let valid row = case row of
          J.Object _ -> nonempty (J.get "name" row) && natural (J.get "tag" row) && natural (J.get "arity" row)
          _ -> False
        unique keys = Set.size (Set.fromList compareString keys) == S.length rows
     in S.all valid rows
          && unique (S.map (J.getText "name" "") rows)
          && unique (S.map (\row -> case J.get "tag" row of J.Number text -> text; _ -> "") rows)
  _ -> False

allDigits :: String -> Int -> Int -> Bool
allDigits text idx len =
  if idx >= len
    then True
    else
      let c = stringCodeAt text idx
       in c >= 48 && c <= 57 && allDigits text (idx + 1) len

naturalValue :: J.Json -> Maybe Int
naturalValue value = case value of
  J.Number text ->
    let len = stringLength text
     in if len > 0 && len < 11 && allDigits text 0 len then Just (readInt text) else Nothing
  _ -> Nothing

validStrictOrder :: Int -> [Int] -> [J.Json] -> Bool
validStrictOrder arity seen items = case items of
  [] -> True
  item : rest -> case naturalValue item of
    Just idx ->
      idx
        < arity
        && S.not (S.elem (\a b -> a == b) idx seen)
        && validStrictOrder arity (idx : seen) rest
    Nothing -> False

validDirectWorkers :: Int -> J.Json -> Bool
validDirectWorkers exportCount value =
  let walk prev rows = case rows of
        [] -> True
        row : rest -> case row of
          J.Object _ -> case (naturalValue (J.get "slot" row), naturalValue (J.get "arity" row)) of
            (Just slot, Just arity) ->
              slot
                > prev
                && slot
                < exportCount
                && arity
                >= 1
                && ( case J.get "strict_order" row of
                       J.Array items -> validStrictOrder arity [] items
                       _ -> False
                   )
                && walk slot rest
            _ -> False
          _ -> False
   in case value of
        J.Null -> True
        J.Array rows -> walk (-1) rows
        _ -> False

validDirectImports :: Int -> J.Json -> Bool
validDirectImports importCount value =
  let walk prev rows = case rows of
        [] -> True
        row : rest -> case row of
          J.Object _ ->
            nonempty (J.get "crate" row)
              && Release.validDigest (J.getText "identity" "" row)
              && ( case (naturalValue (J.get "slot" row), naturalValue (J.get "import_slot" row), naturalValue (J.get "arity" row)) of
                     (Just _, Just impSlot, Just arity) ->
                       impSlot
                         > prev
                         && impSlot
                         < importCount
                         && arity
                         >= 1
                         && ( case J.get "strict_order" row of
                                J.Null -> True
                                J.Array items -> validStrictOrder arity [] items
                                _ -> False
                            )
                         && walk impSlot rest
                     _ -> False
                 )
          _ -> False
   in case value of
        J.Null -> True
        J.Array rows -> walk (-1) rows
        _ -> False

validateContract :: String -> String -> String -> J.Json -> Either String J.Json
validateContract = validateContractFor NativeCrate.compatible

validateContractFor scope = validateContractABI (NativeCrate.exportABI scope)

validateContractABI abi runtime identity symbol contract = case contract of
  J.Object _ -> do
    let expected =
          [ ("format", crateFormat),
            ("export_abi", abi),
            ("runtime_abi", runtime),
            ("crate_id", identity),
            ("identity", symbol)
          ]
    S.ensure
      ( Release.validDigest symbol
          && S.all
            ( \(key, value) ->
                J.equal (J.get key contract) (J.str value)
            )
            expected
      )
      "native compiler contract identity or ABI mismatch"
    S.ensure (S.not (eqString abi NativeCrate.isolatedABI && (J.has "direct_workers" contract || J.has "direct_imports" contract)))
      "isolated native contract cannot use direct workers"
    case J.get "status" contract of
      J.String "eligible" ->
        S.ensure
          ( validSlots (J.get "exports" contract)
              && validSlots (J.get "imports" contract)
              && validTags (J.get "constructor_tags" contract)
              && validDirectWorkers (S.length (J.values (J.get "exports" contract))) (J.get "direct_workers" contract)
              && validDirectImports (S.length (J.values (J.get "imports" contract))) (J.get "direct_imports" contract)
          )
          "invalid native export, import or constructor layout"
      J.String "unsupported" -> S.ensure (nonempty (J.get "reason" contract)) "missing native eligibility reason"
      _ -> Left "invalid native compiler contract status"
    Right contract
  _ -> Left "expected native compiler contract"

readJson :: String -> IO (Either String J.Json)
readJson path = do
  exists <- fileExists path
  if S.not exists
    then ioReturn (Left ("missing native receipt: " ++ path))
    else do
      text <- readFile path
      ioReturn (S.mapLeft (\message -> path ++ ": " ++ message) (J.parse text))

-- The driver's content-addressed artifact action owns the directory, performs
-- atomic publication and verifies its file stamp. Derive paths from that
-- directory; no serialized receipt can redirect the linker to another file.
artifactReceiptWith ::
  (String -> IO (Either String String)) ->
  (String -> IO (Either String J.Json)) ->
  String ->
  J.Json ->
  String ->
  IO (Either String (J.Json, J.Json))
artifactReceiptWith = artifactReceiptFor exportAbi

-- The resolver supplies the logical key. Only the compiler contract uses
-- the ABI-specific physical symbol. Never choose the ABI from a saved file.
artifactReceiptFor abi digest readManifest directory inputs symbol = do
  let manifest = directory ++ "/contract.json"
      object = directory ++ "/unit.o"
      unfoldings = directory ++ "/unfoldings.mlfu"
      identity = J.getText "crate_id" "" inputs
      target = J.get "target" inputs
      runtime = J.getText "runtime_abi" "" target
      isolated = eqString abi NativeCrate.isolatedABI
      check physical value = do
        S.ensure (S.not isolated || J.equal (J.get "export_abi" target) (J.str abi)) "invalid isolated producer target"
        validateContractABI abi runtime identity physical value
  physical <- factoryIdentityFor abi symbol
  parsed <- readManifest manifest
  case S.bindEither parsed (check physical) of
    Left message -> ioReturn (Left message)
    Right contract -> do
      contractHash <- digest manifest
      let eligible = J.equal (J.get "status" contract) (J.str "eligible")
          withTable = eligible && S.not isolated
      objectHash <- if eligible then digest object else ioReturn (Right "")
      unfoldingsHash <- if withTable then digest unfoldings else ioReturn (Right "")
      strayUnfoldings <- if withTable then ioReturn False else fileExists unfoldings
      ioReturn
        ( do
            digestValue <- contractHash
            machine <- objectHash
            unfoldingsDigest <- unfoldingsHash
            let emptySha = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
            S.ensure
              (S.not strayUnfoldings)
              (if isolated then "isolated native artifact cannot contain unfoldings.mlfu" else "unsupported native cache directory contains unexpected unfoldings.mlfu")
            S.ensure
              (S.not eligible || S.not (eqString machine emptySha))
              "native library object is empty"
            S.ensure
              (S.not withTable || S.not (eqString unfoldingsDigest emptySha))
              "native library unfolding table is empty"
            let common =
                  [ ("status", J.get "status" contract),
                    ("crate_id", J.str identity),
                    ("identity", J.str symbol),
                    ("contract_sha256", J.str digestValue)
                  ]
                evidence =
                  if eligible
                    then ("sha256", J.str machine) : (if withTable then [("unfoldings_sha256", J.str unfoldingsDigest)] else [])
                    else [("reason", J.get "reason" contract)]
                fields = S.append common evidence
                receipt = J.Object (S.append [("format", J.str "MLF-NATIVE-ARTIFACT-1"), ("inputs", inputs)] fields)
                selection = J.set "contract" contract (J.Object (if eligible then ("path", J.str object) : fields else fields))
            Right (receipt, selection)
        )

artifactReceipt :: String -> J.Json -> String -> IO (Either String (J.Json, J.Json))
artifactReceipt directory inputs symbol = artifactReceiptWith digestFile readJson directory inputs symbol

publish :: String -> J.Json -> String -> IO (Either String J.Json)
publish = publishFor exportAbi

publishFor abi directory inputs symbol = do
  result <- artifactReceiptFor abi digestFile readJson directory inputs symbol
  case result of
    Left message -> ioReturn (Left message)
    Right (receipt, row) -> do
      -- Detect changes between capturing the producer identity and compiling.
      matches <-
        S.mapM
          ( \(path, expected) -> do
              actual <- digestFile path
              ioReturn (S.either (\_ -> False) (\digest -> J.equal expected (J.str digest)) actual)
          )
          (J.items (J.get "checked_closure" inputs))
      if S.and matches
        then do J.write (directory ++ "/native.json") receipt; ioReturn (Right row)
        else ioReturn (Left "checked crate inputs changed during native compilation")

admitWith ::
  (String -> IO (Either String String)) ->
  (String -> IO (Either String J.Json)) ->
  String ->
  J.Json ->
  String ->
  IO (Either String J.Json)
admitWith = admitFor exportAbi

admitFor abi digest readManifest directory inputs symbol = do
  saved <- readManifest (directory ++ "/native.json")
  case saved of
    Left message -> ioReturn (Left message)
    Right receipt -> do
      result <- artifactReceiptFor abi digest readManifest directory inputs symbol
      ioReturn
        ( S.bindEither
            result
            ( \(expected, selection) -> do
                S.ensure (J.equal receipt expected) "native receipt differs from checked producer inputs, compiler contract or object digest"
                Right selection
            )
        )

admit :: String -> J.Json -> String -> IO (Either String J.Json)
admit directory inputs symbol = admitWith digestFile readJson directory inputs symbol

data Pinned
  = Pinned String String (Maybe (String, String)) (Either String (J.Json, (String, String)))
  | PinnedWithUnfoldings
      String
      String
      (Maybe (String, String))
      (Maybe (String, String, String))
      (Either String (J.Json, (String, String)))

pinnedCrate :: Pinned -> String
pinnedCrate pin = case pin of
  Pinned owner _ _ _ -> owner
  PinnedWithUnfoldings owner _ _ _ _ -> owner

pinnedIdentity :: Pinned -> String
pinnedIdentity pin = case pin of
  Pinned _ symbol _ _ -> symbol
  PinnedWithUnfoldings _ symbol _ _ _ -> symbol

pinnedChecked :: Pinned -> Maybe (String, String)
pinnedChecked pin = case pin of
  Pinned _ _ checked _ -> checked
  PinnedWithUnfoldings _ _ checked _ _ -> checked

pinnedUnfoldings :: Pinned -> Maybe (String, String, String)
pinnedUnfoldings pin = case pin of
  Pinned _ _ _ _ -> Nothing
  PinnedWithUnfoldings _ _ _ unfoldings _ -> unfoldings

pinnedContract :: Pinned -> Either String J.Json
pinnedContract pin = case pin of
  Pinned _ _ _ result -> S.mapEither S.fst result
  PinnedWithUnfoldings _ _ _ _ result -> S.mapEither S.fst result

pinnedObject :: Pinned -> (String, String)
pinnedObject pin = case pin of
  Pinned _ _ _ result -> S.either (\_ -> panic "unselected native object") S.snd result
  PinnedWithUnfoldings _ _ _ _ result -> S.either (\_ -> panic "unselected native object") S.snd result

-- Hash and decode the same snapshot. Caller-supplied expected hashes are
-- independent of these files, including the initial hash of the plan itself.
pinnedJson :: String -> String -> IO (Either String J.Json)
pinnedJson path expected =
  if S.not (Release.validDigest expected)
    then ioReturn (Left ("invalid expected SHA-256: " ++ path))
    else do
      raw <- Storage.readRaw path
      case raw of
        Left message -> ioReturn (Left (path ++ ": " ++ message))
        Right bytes -> do
          actual <- byteArrayDigest bytes
          if S.not (eqString expected actual)
            then ioReturn (Left ("SHA-256 mismatch: " ++ path))
            else do
              decoded <- Bytes.strictUtf8 Storage.maxBytes bytes
              ioReturn (S.mapLeft (\message -> path ++ ": " ++ message) (S.bindEither decoded J.parse))

pinText :: String -> J.Json -> Either String String
pinText key value = case value of
  J.Object _ -> case J.get key value of
    J.String text -> if stringLength text > 0 then Right text else Left ("empty native pin field: " ++ key)
    _ -> Left ("missing native pin field: " ++ key)
  _ -> Left "expected pinned dependency object"

pinHash :: J.Json -> Either String String
pinHash value = do
  digest <- pinText "sha256" value
  S.ensure (Release.validDigest digest) "invalid SHA-256 in native dependency pin"
  Right digest

filePin :: J.Json -> Either String (String, String)
filePin value = do
  path <- pinText "path" value
  S.ensure (Host.absolutePath path && S.not (Storage.hasNul path 0)) "native dependency pin needs an absolute path"
  hash <- pinHash value
  Right (path, hash)

-- The target file is supplied by the caller for this emission; its digest
-- binds the Clang probe (including cross targets) and producer provenance
-- to the authorized plan. Check the ABI and the compiler actually running.
activeTarget :: String -> String -> IO (Either String ())
activeTarget = activeTargetFor Nothing

activeTargetFor :: Maybe Target.Target -> String -> String -> IO (Either String ())
activeTargetFor = activeTargetUsing NativeCrate.compatible

activeTargetUsing scope directTarget path expected = do
  result <- pinnedJson path expected
  case S.bindEither
    result
    ( \target -> do
        triple <- pinText "target_triple" target
        layout <- pinText "data_layout" target
        S.ensure (O.starts "e-" layout || O.starts "E-" layout) ("invalid LLVM data layout for " ++ triple)
        case directTarget of
          Nothing -> Right ()
          Just required -> do
            S.ensure
              (Target.matchesTargetTriple required triple && O.starts (Target.targetDataLayoutPrefix required) layout)
              (Target.unsupportedTripleForMessage required triple)
            S.ensure
              (S.not (J.has "ncg" target) && J.equal J.empty (J.getObject "profile" target))
              "an external --ncg or LLVM PGO target cannot authorize mlf-ncg"
        let abi =
              [ ("runtime_abi", LLVM.runtimeAbi),
                ("primitive_abi", Lexer.primitiveAbi),
                ("builtin_interface", Lexer.builtinInterfaceVersion),
                ("export_abi", NativeCrate.exportABI scope)
              ]
        S.ensure (S.all (\(key, value) -> J.equal (J.get key target) (J.str value)) abi) "pinned native target ABI mismatch"
        _ <- pinHash (J.get "clang" target)
        pinHash (J.get "compiler" target)
    ) of
    Left reason -> ioReturn (Left reason)
    Right compilerHash -> do
      executable <- getExecutablePath
      actual <- digestFile executable
      ioReturn (S.bindEither actual (\digest -> S.ensure (eqString compilerHash digest) "pinned native compiler digest mismatch"))

headerProof :: (String, Artifact.CrateInterface) -> IO (String, Either String String)
headerProof = headerProofWith M.empty

headerProofWith headers = headerProofUsing (Artifact.decodeInterfaceSnapshot headers)

headerProofUsing decode (path, admitted) = do
  raw <- Storage.readRaw path
  result <- case raw of
    Left message -> ioReturn (Left message)
    Right bytes -> do
      digest <- byteArrayDigest bytes
      decoded <- decode path bytes
      ioReturn
        ( S.bindEither
            decoded
            ( \iface -> do
                S.ensure (Artifact.sameAdmittedInterface admitted iface) ("checked interface changed during native admission: " ++ path)
                Right digest
            )
        )
  ioReturn (Artifact.crateId admitted, result)

interfacePins :: J.Json -> Either String (Map String String)
interfacePins row = case J.get "interfaces" row of
  J.Array interfaces ->
    S.foldEither
      ( \pins entry -> do
          owner <- pinText "crate_id" entry
          hash <- pinHash entry
          S.ensure (S.not (M.member compareString owner pins)) "duplicate checked interface in native pin"
          Right (M.insert compareString owner hash pins)
      )
      M.empty
      interfaces
  _ -> Left "native dependency is missing its checked interface closure"

checkInterfaces ::
  Map String Artifact.CrateInterface ->
  Map String (Either String String) ->
  String ->
  J.Json ->
  Either String ()
checkInterfaces graph hashes owner row = do
  pins <- interfacePins row
  closure <- Artifact.dependencyClosure graph [] [] [owner]
  S.ensure (M.size pins == S.length closure) "native dependency interface inventory differs from checked closure"
  _ <-
    S.traverseEither
      ( \iface ->
          let key = Artifact.crateId iface
           in do
                actual <- S.fromMaybe (Left ("missing checked interface snapshot: " ++ key)) (M.lookup compareString key hashes)
                S.ensure (S.maybe False (eqString actual) (M.lookup compareString key pins)) ("native dependency interface digest mismatch: " ++ key)
      )
      closure
  Right ()

-- Lightweight target header check for pinned native provider objects.
-- Compatible with both mlf-ncg and same-target LLVM objects (no fixed 11-section assumption).
checkProviderObject :: Maybe Target.Target -> ByteArray -> Int -> IO (Either String ())
checkProviderObject expectedTarget bytes size = case expectedTarget of
  Nothing -> ioReturn (Right ())
  Just target ->
    let half offset = do
          a <- readByteArray bytes offset
          b <- readByteArray bytes (offset + 1)
          ioReturn (a + shiftLInt b 8)
        word offset = do
          a <- readByteArray bytes offset
          b <- readByteArray bytes (offset + 1)
          c <- readByteArray bytes (offset + 2)
          d <- readByteArray bytes (offset + 3)
          ioReturn (a + shiftLInt b 8 + shiftLInt c 16 + shiftLInt d 24)
        checkElf64 expectedMachine label =
          if size < 64
            then ioReturn (Left ("native object target mismatch: expected " ++ label ++ " ELF64 object"))
            else do
              magic <- word 0
              eiClass <- readByteArray bytes 4
              eiData <- readByteArray bytes 5
              eiVersion <- readByteArray bytes 6
              eType <- half 16
              eMachine <- half 18
              eVersion <- word 20
              ioReturn
                ( S.ensure
                    (magic == 0x464c457f && eiClass == 2 && eiData == 1 && eiVersion == 1 && eType == 1 && eMachine == expectedMachine && eVersion == 1)
                    ("native object target mismatch: expected " ++ label ++ " ELF64 object")
                )
     in case target of
          Target.TargetDarwinArm64 ->
            if size < 32
              then ioReturn (Left "native object target mismatch: expected Darwin arm64 Mach-O object")
              else do
                magic <- word 0
                cpu <- word 4
                kind <- word 12
                ioReturn
                  ( S.ensure
                      (magic == 4277009103 && cpu == 16777228 && kind == 1)
                      "native object target mismatch: expected Darwin arm64 Mach-O object"
                  )
          Target.TargetLinuxArm64 -> checkElf64 183 "Linux arm64"
          Target.TargetLinuxX86_64 -> checkElf64 62 "Linux x86_64"
          Target.TargetWindowsX86_64 -> do
            checked <- COFF.validateCOFF64 Storage.maxBytes bytes
            case checked of
              Right () -> ioReturn (Right ())
              Left err -> ioReturn (Left ("native object target mismatch: " ++ err))

-- The object is a binary file with no crate syntax. Read failures are local
-- eligibility misses just like digest mismatches, including raced removal.
verifyObject :: Maybe Target.Target -> (String, String) -> IO (Either String ())
verifyObject expectedTarget (path, expected) = do
  (error, bytes) <- readByteFileOrError path 1152921504606846975
  if S.not (eqString error "")
    then ioReturn (Left (path ++ ": " ++ error))
    else do
      size <- lengthByteArray bytes
      actual <- byteArrayDigest bytes
      if S.not (size > 0 && eqString expected actual)
        then ioReturn (Left ("native object SHA-256 mismatch: " ++ path))
        else checkProviderObject expectedTarget bytes size

-- Requests and dependency rows carry the resolver's logical identity.
-- The physical factory symbol is in a separate domain for each layout.
factoryIdentity :: NativeCrate.Scope -> String -> IO String
factoryIdentity scope = factoryIdentityFor (NativeCrate.exportABI scope)

factoryIdentityFor abi key =
  if eqString abi NativeCrate.isolatedABI && Release.validDigest key
    then ioBind (byteArrayFromString (abi ++ "\n" ++ key)) byteArrayDigest
    else ioReturn key

readProvider ::
  NativeCrate.Scope ->
  Maybe Target.Target ->
  Either String () ->
  Map String Artifact.CrateInterface ->
  Map String (Either String String) ->
  (String, J.Json) ->
  IO Pinned
readProvider scope expectedTarget target graph hashes (owner, row) = do
  symbol <- factoryIdentity scope (S.either (\_ -> "") S.id (pinText "identity" row))
  let checked = if J.has "checked" row then S.either (\_ -> Nothing) Just (filePin (J.get "checked" row)) else Nothing
      ownerInterfaceDigest = case S.find
        (\entry -> eqString (J.getText "crate_id" "" entry) owner)
        (J.values (J.get "interfaces" row)) of
        Nothing -> Left ("missing owner interface digest in pinned plan: " ++ owner)
        Just entry -> pinHash entry
      prepare = do
        target
        checkInterfaces graph hashes owner row
        contract <- filePin (J.get "contract" row)
        object <- filePin (J.get "object" row)
        unfoldings <-
          if J.has "unfoldings" row
            then do
              (uPath, uSha) <- filePin (J.get "unfoldings" row)
              ifaceSha <- ownerInterfaceDigest
              Right (Just (uPath, uSha, ifaceSha))
            else Right Nothing
        Right (contract, object, unfoldings)
      unfoldingsPin = S.either (\_ -> Nothing) (\(_, _, u) -> u) prepare
  result <- case prepare of
    Left message -> ioReturn (Left message)
    Right ((path, hash), object, _) -> do
      saved <- pinnedJson path hash
      case S.bindEither saved (validateContractFor scope LLVM.runtimeAbi owner symbol) of
        Left message -> ioReturn (Left message)
        Right contract ->
          if S.not (J.equal (J.get "status" contract) (J.str "eligible"))
            then ioReturn (Left (J.getText "reason" "unsupported native crate" contract))
            else do
              verified <- verifyObject expectedTarget object
              ioReturn (S.mapEither (\_ -> (contract, object)) verified)
  ioReturn (PinnedWithUnfoldings owner symbol checked unfoldingsPin result)

readPinnedPlan ::
  String ->
  String ->
  String ->
  [(String, Artifact.CrateInterface)] ->
  IO (Either String [Pinned])
readPinnedPlan = readPinnedPlanWith M.empty

readPinnedPlanWith = readPinnedPlanFor Nothing

readPinnedPlanFor = readPinnedPlanGuarded (\_ -> ioReturn ())

readPinnedPlanGuarded protect directTarget headers =
  readPinnedPlanUsing NativeCrate.compatible protect directTarget pinnedFiles (Artifact.decodeInterfaceSnapshot headers)

pinnedFiles fields row =
  S.mapMaybe
    (\field -> S.either (\_ -> Nothing) (S.compose Just S.fst) (filePin (J.get field row)))
    fields

readPinnedPlanUsing scope protect directTarget inputs decode path digest target rows = do
  plan <- pinnedJson path digest
  let graph = Artifact.interfaceMap (S.map S.snd rows)
      parse value = do
        format <- pinText "format" value
        S.ensure (eqString format pinnedPlanFormat) "unknown pinned native dependency plan"
        targetHash <- pinText "target_sha256" value
        providers <- case J.get "dependencies" value of
          J.Array entries -> S.traverseEither (\row -> S.mapEither (\owner -> (owner, row)) (pinText "crate_id" row)) entries
          _ -> Left "expected pinned native dependency array"
        S.ensure (M.size (M.fromList compareString providers) == S.length providers) "duplicate pinned native dependency"
        S.ensure (S.not (NativeCrate.isIsolated scope && S.any (S.compose (J.has "unfoldings") S.snd) providers))
          "isolated native plan cannot use unfoldings"
        Right (targetHash, providers)
  case S.bindEither plan parse of
    Left message -> ioReturn (Left message)
    Right (targetHash, providers) -> do
      current <- activeTargetUsing scope directTarget target targetHash
      let admit = do
            let fields :: [String]
                fields = ["contract", "object", "unfoldings", "checked"]
                paths (_, row) = inputs fields row
            protect (S.concatMap paths providers)
            let owners = S.filter (\owner -> M.member compareString owner graph) (S.map S.fst providers)
                required = S.bindEither current (\_ -> Artifact.dependencyClosure graph [] [] owners)
                wanted = Set.fromList compareString (S.either (\_ -> []) (S.map Artifact.crateId) required)
            proofs <- S.mapM (headerProofUsing decode) (S.filter (\(_, iface) -> Set.member compareString (Artifact.crateId iface) wanted) rows)
            admitted <- S.mapM (readProvider scope directTarget current graph (M.fromList compareString proofs)) providers
            ioReturn (Right admitted)
      -- Legacy LLVM requests may fall back to checked dependencies when a
      -- target is unavailable. A direct object is tied to one target and
      -- cannot be emitted against an unauthenticated or incompatible plan.
      case current of
        Left message -> if S.isJust directTarget || NativeCrate.isIsolated scope then ioReturn (Left message) else admit
        Right () -> admit
