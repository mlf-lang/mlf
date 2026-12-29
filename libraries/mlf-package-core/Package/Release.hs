-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Package.Release where

import qualified Bootstrap.ArtifactGraph as Graph
import qualified Bootstrap.ArtifactManifest as AM
import qualified Bootstrap.ArtifactPair as Pair
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactTypes as AT
import qualified Bootstrap.BinaryCodec as Bytes
import qualified Bootstrap.CrateSession as Session
import qualified Bootstrap.OutputTransaction as Transaction
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.Host as Host
import qualified Bootstrap.Std as S
import Bootstrap.Types
import MLF.Primitive
import qualified Package.Json as J
import qualified Package.OS as O
import qualified Package.RuntimeLibs as RuntimeLibs

-- Release objects retain the ordinary checked compiler format. Only dependency
-- locations change: portable locations name pairs of SHA256 digests, and the
-- receiver reconstructs absolute locations in its own immutable store.
virtualPath key = ("/__mlf_release__/" ++ (key ++ "/unit.mlfci"))

pairKey metadata object = (metadata ++ object)

hex text =
  S.all
    ( \i ->
        let c = stringCodeAt text i
         in (((c >= 48) && (c <= 57)) || ((c >= 97) && (c <= 102)))
    )
    (S.range 0 (stringLength text - 1))

validDigest text = ((stringLength text == 64) && hex text)

validKey text = ((stringLength text == 128) && hex text)

checked :: forall a. Either String a -> IO a
checked result =
  case result of
    Left message -> O.fatal message
    Right value -> ioReturn value

fieldText name value =
  case J.get name value of
    J.String text -> ioReturn text
    _ -> O.fatal ("release field must be a string: " ++ name)

fieldStrings name value =
  case J.get name value of
    J.Array values ->
      S.mapM
        ( \item ->
            case item of
              J.String text -> ioReturn text
              _ -> O.fatal ("release field must contain strings: " ++ name)
        )
        values
    _ -> O.fatal ("release field must be an array: " ++ name)

unique values = (S.length values == S.length (S.nubBy eqString values))

rowKey row = J.getText "key" "" row

rowIdentity row = J.getText "identity" "" row

rows manifest = J.values (J.get "crates" manifest)

rootKey manifest = J.getText "root" "" manifest

libraryIdentity manifest =
  (J.getText "name" "" manifest ++ ("/" ++ (J.getText "version" "" manifest ++ "/library")))

bundlePrefix directory key = (directory ++ ("/crates/" ++ (key ++ "/unit")))

rootInterface manifest interfaces =
  S.fromMaybe
    (panic "validated release root is absent")
    (S.lookup eqString (rootKey manifest) interfaces)

validateShape = validateShapeFor 1 []

validateShapeFor format extra manifest =
  do
    J.fields
      manifest
      (O.words "format name version compiler_sha256 no_prelude allow_prelude_module root modules crates")
      "release manifest"
    O.require
      (J.equal (J.get "format" manifest) (J.num format))
      "unsupported checked package release format"
    name <- fieldText "name" manifest
    version <- fieldText "version" manifest
    compiler <- fieldText "compiler_sha256" manifest
    root <- fieldText "root" manifest
    modules <- fieldStrings "modules" manifest
    O.require
      ((stringLength name > 0) && (stringLength version > 0))
      "release package identity is empty"
    case J.get "allow_prelude_module" manifest of
      J.Boolean allowed -> O.require (S.not allowed || Artifact.isAuthorizedBaseLibraryIdentity (libraryIdentity manifest)) "invalid release Prelude permission"
      _ -> O.require (S.not (J.has "allow_prelude_module" manifest)) "release allow_prelude_module must be boolean"
    O.require (validDigest compiler && validKey root) "invalid release compiler or root digest"
    case J.get "no_prelude" manifest of
      J.Boolean _ -> ioReturn ()
      _ -> O.fatal "release no_prelude must be boolean"
    O.require
      ( S.not (S.null modules)
          && ( unique modules
                 && (S.not (S.elem eqString "Prelude" modules) || J.getBool "allow_prelude_module" False manifest)
             )
      )
      "invalid release module inventory"
    entries <-
      case J.get "crates" manifest of
        J.Array entries -> ioReturn entries
        _ -> O.fatal "release crates must be an array"
    O.require (S.not (S.null entries)) "release contains no checked crates"
    S.mapM_
      ( \row ->
          do
            J.fields row (S.append extra (O.words "key identity metadata_sha256 object_sha256")) "release crate"
            key <- fieldText "key" row
            identity <- fieldText "identity" row
            metadata <- fieldText "metadata_sha256" row
            object <- fieldText "object_sha256" row
            O.require
              ( (stringLength identity > 0)
                  && ( validDigest metadata
                         && (validDigest object && eqString key (pairKey metadata object))
                     )
              )
              "invalid release crate identity or digest"
            -- Graph traversal merges visits. Check the declared roles before
            -- that can hide a repeated import or an explicit builtin edge.
            if format == 2
              then do
                direct <- fieldStrings "direct" row
                implicit <- fieldText "builtin" row
                let builtin = rowKey (S.head entries)
                O.require
                  (if eqString key builtin
                    then eqString identity Artifact.builtinCrateIdentity && S.null direct && eqString implicit ""
                    else eqString implicit builtin)
                  "artifact implicit builtin"
                O.require (unique direct && S.not (S.elem eqString builtin direct)) "invalid direct module providers"
              else ioReturn ()
      )
      entries
    O.require
      (unique (S.map rowKey entries) && unique (S.map rowIdentity entries))
      "duplicate release crate identity or digest"
    O.require
      (S.elem eqString root (S.map rowKey entries))
      "release root is absent from crate inventory"

-- Do not follow an artifact symlink outside the selected bundle, even if the
-- external file happens to have the advertised digest.
verifyFile directory path expected =
  do
    present <- fileExists path
    O.require present ("missing release artifact: " ++ path)
    actualPath <- canonicalPath path
    O.require
      (O.starts (O.normalize directory ++ "/") (O.normalize actualPath))
      "release artifact escapes its bundle"
    digest <- fileDigest path
    O.require (eqString digest expected) ("release artifact digest mismatch: " ++ path)

bundleInterfaces directory manifest =
  S.mapM
    ( \row ->
        do
          let prefix = bundlePrefix directory (rowKey row)
          verifyFile directory (prefix ++ ".mlfci") (J.getText "metadata_sha256" "" row)
          verifyFile directory (prefix ++ ".mlfco") (J.getText "object_sha256" "" row)
          decoded <- Artifact.readInterface (prefix ++ ".mlfci")
          iface <- checked decoded
          O.require
            (eqString (Artifact.crateId iface) (rowIdentity row))
            "release crate identity does not match metadata"
          O.require
            (eqString (Artifact.crateEntry iface) "")
            "release contains an executable crate"
          ioReturn (rowKey row, iface)
    )
    (rows manifest)

validateClosure manifest interfaces =
  do
    let byName = Artifact.interfaceMap (S.map S.snd interfaces)
    let names = S.map (\(key, iface) -> (Artifact.crateId iface, key)) interfaces
    S.ensure
      (unique (S.concatMap (\(_, iface) -> Artifact.crateModules iface) interfaces))
      "release module belongs to multiple crates"
    S.ensure
      ( S.all
          ( \(_, iface) ->
              ( S.not (S.elem eqString "Prelude" (Artifact.crateModules iface))
                  || (Artifact.isAuthorizedBaseLibraryIdentity (Artifact.crateId iface) && eqString (Artifact.crateEntry iface) "")
              )
          )
          interfaces
      )
      "release contains a noncanonical Prelude owner"
    S.traverseEither
      ( \(_, iface) ->
          do
            S.traverseEither
              ( \(identity, path, _) ->
                  case S.lookup eqString identity names of
                    Nothing -> Left ("release is missing dependency " ++ identity)
                    Just key ->
                      S.ensure
                        (eqString path (virtualPath key))
                        "release contains a nonportable dependency location"
              )
              (Artifact.crateDependencies iface)
            Artifact.validateDependencies byName iface
            Artifact.validateExportBoundary byName iface
      )
      interfaces
    let root = rootInterface manifest interfaces
    S.ensure
      (eqString (Artifact.crateId root) (libraryIdentity manifest))
      "release root does not match package name and version"
    S.ensure
      ( S.eqList
          eqString
          (S.sortBy compareString (Artifact.crateModules root))
          (S.sortBy compareString (J.getStrings "modules" manifest))
      )
      "release module inventory does not match checked metadata"
    closure <- Artifact.dependencyClosure byName [] [] [Artifact.crateId root]
    S.ensure (S.length closure == S.length interfaces) "release contains unreachable crates"
    Artifact.validateLayouts closure
    Right ()

readManifest :: String -> IO J.Json
readManifest directory =
  do
    canonical <- canonicalPath directory
    manifest <- J.read (canonical ++ "/release.json")
    validateShape manifest
    interfaces <- bundleInterfaces canonical manifest
    checked (validateClosure manifest interfaces)
    ioReturn manifest

verifyManifestDigest directory expected =
  do
    O.require (validDigest expected) "invalid release manifest SHA-256 pin"
    actual <- fileDigest (O.join directory "release.json")
    O.require (eqString actual expected) "release manifest SHA-256 mismatch"

readPinnedManifest :: String -> String -> IO J.Json
readPinnedManifest directory expected =
  do
    verifyManifestDigest directory expected
    manifest <- readManifest directory
    verifyManifestDigest directory expected
    ioReturn manifest

verifyBundle :: String -> J.Json -> IO ()
verifyBundle directory saved =
  do
    current <- readManifest directory
    O.require (J.equal current saved) "release manifest changed during build/test"

relocateInterface locations iface =
  do
    dependencies <-
      S.traverseEither
        ( \(identity, _, semantic) ->
            case S.lookup eqString identity locations of
              Nothing -> Left ("release dependency is missing: " ++ identity)
              Just path -> Right (identity, path, semantic)
        )
        (Artifact.crateDependencies iface)
    case iface of
      Artifact.CrateInterface identity _ modules exports imports datatypes classes instances layouts bindings entry fingerprint protection frontend ->
        Right
          ( Artifact.CrateInterface
              identity
              dependencies
              modules
              exports
              imports
              datatypes
              classes
              instances
              layouts
              bindings
              entry
              fingerprint
              protection
              frontend
          )

relocateObject locations object =
  do
    iface <- relocateInterface locations (Artifact.objectInterface object)
    case object of
      Artifact.OpenCrateObject _ package -> Right (Artifact.OpenCrateObject iface package)
      Artifact.CrateObject _ fragments -> Right (Artifact.CrateObject iface fragments)
      Artifact.EnvelopeCrateObject _ fragments -> Right (Artifact.EnvelopeCrateObject iface fragments)

readObjects ::
  String ->
  J.Json ->
  [(String, Artifact.CrateInterface)] ->
  IO [Artifact.CrateObject]
readObjects directory manifest interfaces =
  let byName = Artifact.interfaceMap (S.map S.snd interfaces)
   in S.mapM
        ( \(key, iface) ->
            do
              dependencies <-
                checked
                  ( Artifact.dependencyClosure
                      byName
                      [Artifact.crateId iface]
                      []
                      (S.map Artifact.dependencyId (Artifact.crateDependencies iface))
                  )
              decoded <-
                Artifact.readObjectWithDependencies
                  (bundlePrefix directory key ++ ".mlfco")
                  iface
                  dependencies
              object <- checked decoded
              ioReturn object
        )
        interfaces

publishRows ::
  String ->
  [(String, String)] ->
  [J.Json] ->
  [Artifact.CrateObject] ->
  IO [J.Json]
publishRows work locations done objects =
  case objects of
    [] -> ioReturn done
    object : rest ->
      do
        portable <- checked (relocateObject locations object)
        let temporary = (work ++ "/crates/pending")
        O.mkdir temporary
        written <- Artifact.writeObjectEither (temporary ++ "/unit") portable
        checked written
        metadata <- fileDigest (temporary ++ "/unit.mlfci")
        body <- fileDigest (temporary ++ "/unit.mlfco")
        let key = pairKey metadata body
        let identity = Artifact.crateId (Artifact.objectInterface portable)
        let row =
              J.Object
                [("key", J.str key), ("identity", J.str identity), ("metadata_sha256", J.str metadata), ("object_sha256", J.str body)]
        O.move temporary (work ++ ("/crates/" ++ key))
        publishRows
          work
          (S.snoc locations (identity, virtualPath key))
          (S.snoc done row)
          rest

publish :: String -> String -> Bool -> String -> String -> String -> IO ()
publish = publishWithPermission False

publishWithPermission allowed metadata compiler noPrelude name version output =
  do
    O.require (validDigest compiler) "invalid release compiler digest"
    loaded <- Artifact.loadInterfaces [metadata]
    interfaces <- checked loaded
    O.require (S.not (S.null interfaces)) "cannot release an empty crate graph"
    let root = S.snd (S.last interfaces)
    O.require
      (eqString (Artifact.crateId root) (name ++ ("/" ++ (version ++ "/library"))))
      "release root does not match package identity"
    O.require
      (S.all (\(_, iface) -> eqString (Artifact.crateEntry iface) "") interfaces)
      "only library crates can be released"
    objects <-
      S.mapM
        ( \(path, iface) ->
            do
              decoded <- Artifact.readObject (Artifact.objectPath path) iface
              checked decoded
        )
        interfaces
    checked (Artifact.linkCheckedObjects objects (Artifact.crateId root))
    O.require
      ( (stringLength output > 0)
          && S.not (S.elem eqString (O.base output) ["", ".", ".."])
      )
      "invalid release output directory"
    O.mkdir (O.parent output)
    parent <- canonicalPath (O.parent output)
    let destination = O.join parent (O.base output)
    let work = (destination ++ ".work")
    lock <- acquireFileLock (destination ++ ".lock")
    occupied <- directoryExists destination
    occupiedFile <- fileExists destination
    workExists <- directoryExists work
    workFile <- fileExists work
    O.require
      (S.not (occupied || (occupiedFile || (workExists || workFile))))
      "release output or staging path already exists"
    O.mkdir (work ++ "/crates")
    entries <- publishRows work [] [] objects
    let standard =
          J.Object
            [ ("format", J.num 1),
              ("name", J.str name),
              ("version", J.str version),
              ("compiler_sha256", J.str compiler),
              ("no_prelude", J.Boolean noPrelude),
              ("root", J.str (rowKey (S.last entries))),
              ( "modules",
                J.stringArray
                  (S.sortBy compareString (Artifact.crateModules root))
              ),
              ("crates", J.Array entries)
            ]
    let manifest = if allowed then J.set "allow_prelude_module" (J.Boolean True) standard else standard
    J.write (work ++ "/release.json") manifest
    readManifest work
    O.move work destination
    releaseFileLock lock

localPrefix cache compiler row =
  if eqString (rowIdentity row) Artifact.builtinCrateIdentity
    then (cache ++ ("/.queries/builtin-prelude/" ++ (compiler ++ "/unit")))
    else (cache ++ ("/.releases/" ++ (compiler ++ ("/" ++ (rowKey row ++ "/unit")))))

localPaths cache compiler manifest =
  S.concatMap
    ( \row ->
        let prefix = localPrefix cache compiler row
         in [prefix ++ ".mlfci", prefix ++ ".mlfco"]
    )
    (rows manifest)

receiptValid path digest validator expected =
  do
    present <- fileExists path
    if S.not present
      then ioReturn False
      else do
        text <- readFile path
        case J.parse text of
          Left _ -> ioReturn False
          Right receipt ->
            case receipt of
              J.Object _ ->
                if S.not
                  ( J.equal (J.get "release" receipt) (J.str digest)
                      && ( J.equal (J.get "validator_sha256" receipt) (J.str validator)
                             && J.equal (J.get "format" receipt) (J.num 1)
                         )
                  )
                  then ioReturn False
                  else case J.get "files" receipt of
                    J.Object files ->
                      if S.not
                        ( S.eqList
                            eqString
                            (S.sortBy compareString (S.map S.fst files))
                            (S.sortBy compareString expected)
                        )
                        then ioReturn False
                        else do
                          checks <-
                            S.mapM
                              ( \(file, hash) ->
                                  do
                                    present <- fileExists file
                                    if S.not present
                                      then ioReturn False
                                      else do
                                        actual <- fileDigest file
                                        ioReturn (J.equal hash (J.str actual))
                              )
                              files
                          ioReturn (S.and checks)
                    _ -> ioReturn False
              _ -> ioReturn False

verifyPrelude object =
  if S.not (eqString (Artifact.crateId (Artifact.objectInterface object)) Artifact.builtinCrateIdentity)
    then ioReturn ()
    -- The marker selects checking, not proof. Compare original full texts
    -- only after fresh admission of both actual objects.
    else
      if Artifact.envelopeMarked object
        then do
          builtin <- checked Artifact.builtinPrelude
          same <- checked (Artifact.equalObjectEncodingsChecked builtin object)
          O.require same "release contains a noncanonical builtin Prelude"
        else do
          builtin <- checked Artifact.builtinPrelude
          O.require
            ( eqString
                (Artifact.encodeInterface (Artifact.objectInterface builtin))
                (Artifact.encodeInterface (Artifact.objectInterface object))
                && eqString (Artifact.encodeObject builtin) (Artifact.encodeObject object)
            )
            "release contains a noncanonical builtin Prelude"

-- Different bundles can install the same dependency. The prefix lock orders
-- writers, but an earlier importer can already be reading the files to link
-- or hash them. In particular a Windows reader can prevent replacement.
-- Compare the relocated bytes under the lock, not the portable bundle hashes.
sameInstalledFile :: String -> String -> IO Bool
sameInstalledFile staged destination = do
  present <- fileExists destination
  if S.not present
    then ioReturn False
    else do
      resolved <- canonicalPath destination
      if S.not (eqString resolved destination)
        then ioReturn False
        else do
          expected <- fileDigest staged
          actual <- fileDigest destination
          ioReturn (eqString expected actual)

installFile :: String -> String -> IO (Either String ())
installFile staged destination = do
  isDirectory <- directoryExists destination
  if isDirectory
    then ioReturn (Left "artifact destination is a directory")
    else do
      same <- sameInstalledFile staged destination
      if same
        then ioReturn (Right ())
        else do
          status <- Host.renameNative staged destination
          ioReturn (if eqString status "" then Right () else Left "cannot publish binary artifact")

installPair :: String -> String -> IO ()
installPair staged prefix = do
  O.mkdir (O.parent prefix)
  lock <- acquireFileLock (prefix ++ ".lock")
  body <- installFile (staged ++ ".mlfco") (prefix ++ ".mlfco")
  written <- case body of
    Left message -> ioReturn (Left message)
    Right _ -> installFile (staged ++ ".mlfci") (prefix ++ ".mlfci")
  releaseFileLock lock
  checked written

-- Decode only this private copy: hashing a producer's file and reopening it
-- must not allow changed bytes to acquire a local validation receipt.
stageBundle bundle destination manifest =
  do
    O.remove destination
    O.mkdir destination
    O.copy (bundle ++ "/release.json") (destination ++ "/release.json")
    S.mapM_
      ( \row ->
          do
            let key = rowKey row
            let source = bundlePrefix bundle key
            let target = bundlePrefix destination key
            O.copy (source ++ ".mlfci") (target ++ ".mlfci")
            O.copy (source ++ ".mlfco") (target ++ ".mlfco")
      )
      (rows manifest)

materialize :: String -> String -> String -> Bool -> IO String
materialize directory cacheDirectory compiler noPrelude =
  do
    digest <- fileDigest (O.join directory "release.json")
    materializePinned directory digest cacheDirectory compiler noPrelude

materializePinned :: String -> String -> String -> String -> Bool -> IO String
materializePinned directory digest cacheDirectory compiler noPrelude =
  do
    bundle <- canonicalPath directory
    manifest <- readPinnedManifest bundle digest
    O.require
      (eqString (J.getText "compiler_sha256" "" manifest) compiler)
      "release compiler digest does not match selected compiler"
    O.require
      ( if noPrelude
          then J.getBool "no_prelude" False manifest
          else S.not (J.getBool "no_prelude" False manifest)
      )
      "release Prelude mode does not match target"
    manager <- getExecutablePath
    validator <- fileDigest manager
    O.mkdir cacheDirectory
    cache <- canonicalPath cacheDirectory
    O.mkdir (cache ++ "/.locks")
    O.mkdir (cache ++ "/.releases/verified")
    lock <- acquireFileLock (cache ++ ("/.locks/release-" ++ digest))
    let receipt = (cache ++ ("/.releases/verified/" ++ (digest ++ ("-" ++ (validator ++ ".json")))))
    let scratch = (cache ++ ("/.releases/staging/" ++ (digest ++ ("-" ++ validator))))
    let expected = localPaths cache compiler manifest
    let rootRow =
          S.fromMaybe
            (panic "validated release root is absent")
            (S.find (\row -> eqString (rowKey row) (rootKey manifest)) (rows manifest))
    let root = localPrefix cache compiler rootRow
    reusable <- receiptValid receipt digest validator expected
    if reusable
      then ioReturn ()
      else do
        O.mkdir scratch
        staging <- O.temporaryDirectory scratch (scratch ++ "/work-")
        stageBundle bundle staging manifest
        stagedManifest <- readPinnedManifest staging digest
        interfaces <- bundleInterfaces staging stagedManifest
        objects <- readObjects staging stagedManifest interfaces
        checked (Artifact.linkCheckedObjects objects (libraryIdentity manifest))
        S.mapM_ verifyPrelude objects
        readPinnedManifest staging digest
        let locations =
              S.map
                (\row -> (rowIdentity row, localPrefix cache compiler row ++ ".mlfci"))
                (rows manifest)
        relocated <- checked (S.traverseEither (relocateObject locations) objects)
        S.mapM_
          ( \object ->
              do
                let identity = Artifact.crateId (Artifact.objectInterface object)
                let path =
                      S.fromMaybe
                        (panic "validated release location is absent")
                        (S.lookup eqString identity locations)
                -- Private to this import. Unmoved files are overwritten by
                -- the next object or removed with the rest of staging.
                let staged = staging ++ "/local"
                written <- Artifact.writeObjectAtomicEither staged object
                checked written
                installPair staged (stringSlice path 0 (stringLength path - 6))
          )
          relocated
        linked <- Artifact.linkCheckedFile (root ++ ".mlfci")
        checked linked
        hashes <-
          S.mapM
            ( \path ->
                do
                  hash <- fileDigest path
                  ioReturn (path, J.str hash)
            )
            expected
        verifyManifestDigest bundle digest
        currentValidator <- fileDigest manager
        O.require
          (eqString validator currentValidator)
          "release validator changed during import"
        O.remove staging
        J.write
          receipt
          ( J.Object
              [("format", J.num 1), ("release", J.str digest), ("validator_sha256", J.str validator), ("files", J.Object hashes)]
          )
    verifyManifestDigest bundle digest
    releaseFileLock lock
    ioReturn (O.parent root)

-- A release can be physically staged away from the logical path in the
-- CI. Keep the mapping explicit. All inputs come from the caller's plan
-- or a pinned manifest, never by chasing addresses found in a CI header.
data ModulePair = ModulePair String Graph.Installed String String

pairPath (ModulePair _ (Graph.Installed _ path _ _ _) _ _) = path
pairIdentity (ModulePair _ (Graph.Installed name _ _ _ _) _ _) = name
pairHeader (ModulePair _ (Graph.Installed _ _ pin _ _) _ _) = pin
pairAddress (ModulePair key _ _ _) = key

requireReleaseFile file = do
  present <- Transaction.plainOrAbsent file >>= checked
  O.require (S.not (S.null present)) "missing checked release file"

-- The installed consumer independently admits the whole graph, including
-- every original binding and the legacy builtin. Complete the checked link
-- before returning the CI snapshots to the release writer.
qualifyModuleGraph witness identity inputs = do
  root <- case S.reverse inputs of
    [] -> O.fatal "empty checked module release"
    row : _ -> ioReturn row
  O.require (eqString identity (pairIdentity root) && S.not (eqString identity Artifact.builtinCrateIdentity))
    "wrong module release root"
  let request (ModulePair _ row ci pin) = do
        let co = Artifact.objectPath ci
        requireReleaseFile ci
        requireReleaseFile co
        ioReturn (row,ci,co,pin)
  pending <- S.mapM request inputs
  (views,checkedRows) <- Session.loadLocatedObjects witness (pairPath root) pending >>= checked
  let library view = eqString (Artifact.crateEntry view) "" &&
        (S.not (S.elem eqString "Prelude" (Artifact.crateModules view)) ||
          Artifact.isAuthorizedBaseLibraryIdentity (Artifact.crateId view))
      bodies = S.map (\(_,_,object) -> object) checkedRows
  O.require (S.length checkedRows == S.length inputs && S.all library views &&
    unique (S.concatMap Artifact.crateModules views)) "invalid module release libraries"
  _ <- checked (Artifact.linkCheckedObjects bodies identity)
  ioReturn (views,checkedRows)

-- Each previous location is translated exactly once. Reseal every
-- physical dependency in the original checked order. The CO (including
-- its object index) and the special builtin pair are copied byte-for-byte.
stageModuleGraph witness identity work destination inputs = do
  (source,originals) <- qualifyModuleGraph witness identity inputs
  let images = S.map (\(_,bytes,_) -> bytes) originals
  limit <- checked (AT.start Bytes.defaultLimits 268435456)
  let move done pending = case pending of
        [] -> ioReturn (S.reverse (S.map S.snd done))
        ((ModulePair oldKey (Graph.Installed name path pin direct implicit) file body),image) : rest -> do
          let lookupPrior old = case S.lookup eqString old done of
                Nothing -> O.fatal "missing earlier release dependency"
                Just row -> ioReturn row
              translated old = ioBind (lookupPrior old) (S.compose ioReturn pairPath)
              edge (AM.Dependency owner _ old _) = do
                row <- lookupPrior old
                O.require (eqString owner (pairIdentity row)) "release provider changed"
                ioReturn (pairPath row,pairHeader row)
          paths <- S.mapM translated direct
          builtin <- case implicit of
            Nothing -> ioReturn Nothing
            Just location -> ioBind (translated location) (\new -> ioReturn (Just new))
          surface <- if eqString name Artifact.builtinCrateIdentity
            then ioReturn image
            else do
              snapshot <- Pair.snapshot limit image pin name >>= checked
              let Pair.Metadata _ providers _ _ _ = Pair.pendingMetadata snapshot
              replacements <- S.mapM edge providers
              Pair.relocate limit snapshot replacements
          digest <- byteArrayDigest surface
          let key = case destination of
                Nothing -> pairKey digest body
                Just _ -> oldKey
              logical = case destination of
                Nothing -> virtualPath key
                Just (directory,reference) ->
                  if eqString name Artifact.builtinCrateIdentity
                    then pairPath reference
                    else bundlePrefix directory key ++ ".mlfci"
              physical = bundlePrefix work key ++ ".mlfci"
              object = Artifact.objectPath file
          O.require (validKey key && S.not (S.any (\(_,row) -> eqString (pairAddress row) key) done))
            "invalid relocated release key"
          case destination of
            Just (_,ModulePair _ (Graph.Installed _ _ refPin _ _) _ refBody) ->
              O.require (S.not (eqString name Artifact.builtinCrateIdentity) ||
                (eqString digest refPin && eqString body refBody)) "different compiler builtin"
            Nothing -> ioReturn ()
          requireReleaseFile object
          raw <- Storage.readRaw object >>= checked
          actual <- byteArrayDigest raw
          O.require (eqString actual body) "release object changed during relocation"
          kind <- Transaction.pathKind (O.parent physical) >>= checked
          O.require (eqString kind "missing") "occupied module release staging path"
          O.mkdir (O.parent physical)
          Storage.writeRaw physical surface >>= checked
          Storage.writeRaw (Artifact.objectPath physical) raw >>= checked
          let row = ModulePair key (Graph.Installed name logical digest paths builtin) physical body
          move ((path,row) : done) rest
  kind <- Transaction.pathKind (work ++ "/crates") >>= checked
  O.require (eqString kind "missing") "occupied module release staging root"
  O.mkdir (work ++ "/crates")
  output <- move [] (S.zip inputs images)
  (relocated,_) <- qualifyModuleGraph witness identity output
  before <- S.mapM Graph.logicalDigest source
  after <- S.mapM Graph.logicalDigest relocated
  O.require (S.eqList eqString before after) "module release changed a public interface"
  ioReturn (output,relocated)

-- Resolve just the advertised dependency keys. This is a separate entry
-- point from format 1. There is no metadata-only fallback to a legacy CI.
requireDirectoryContents path names = do
  kind <- Transaction.pathKind path >>= checked
  O.require (eqString kind "directory") "expected a release directory"
  actual <- canonicalPath path
  O.require (eqString actual path) "noncanonical release directory"
  found <- O.entries path
  O.require (S.eqList eqString found (S.sortBy compareString names))
    "unexpected release directory contents"

releaseModuleRows directory manifest = do
  validateShapeFor 2 ["direct","builtin"] manifest
  let entries = rows manifest
      resolve seen key = case S.lookup eqString key seen of
        Nothing -> O.fatal "missing earlier release key"
        Just path -> ioReturn path
      loop done remaining = case remaining of
        [] -> ioReturn []
        row : rest -> do
          let key = rowKey row
              logical = virtualPath key
              ci = bundlePrefix directory key ++ ".mlfci"
          requireDirectoryContents (O.parent ci) ["unit.mlfci","unit.mlfco"]
          direct <- fieldStrings "direct" row
          implicit <- fieldText "builtin" row
          paths <- S.mapM (resolve done) direct
          builtin <- if eqString implicit ""
            then ioReturn Nothing
            else ioBind (resolve done implicit) (\path -> ioReturn (Just path))
          pin <- fieldText "metadata_sha256" row
          body <- fieldText "object_sha256" row
          let request = Graph.Installed (rowIdentity row) logical pin paths builtin
          more <- loop ((key,logical) : done) rest
          ioReturn (ModulePair key request ci body : more)
  O.require (eqString (rootKey manifest) (rowKey (S.last entries))) "wrong release root order"
  requireDirectoryContents directory ["release.json","crates"]
  requireDirectoryContents (directory ++ "/crates") (S.map rowKey entries)
  loop [] entries

-- Keep the public views separate from the transient implementation
-- inventory. A compiler with a pinned prepared library can use this same
-- admission for linking without reopening the files. Only the views can
-- be supplied as source dependencies. Never persist a transient object.
data ModuleSnapshot = ModuleSnapshot J.Json [ModulePair] [Artifact.CrateInterface]
  [(String,ByteArray,Artifact.CrateObject)]

-- The external digest fixes the entire resolver table. Parse exactly the
-- bytes that were hashed. Recheck the pin after reading the artifacts.
readModuleDocument witness directory digest = do
  let file = O.join directory "release.json"
      cap = 8388608
  O.require (validDigest digest) "invalid module release pin"
  requireReleaseFile file
  (err,raw) <- readByteFileOrError file cap
  O.require (eqString err "") "unreadable module release manifest"
  actual <- byteArrayDigest raw
  O.require (eqString actual digest) "module release manifest digest mismatch"
  text <- Bytes.strictUtf8 cap raw >>= checked
  manifest <- checked (J.parse text)
  inputs <- releaseModuleRows directory manifest
  (views,objects) <- qualifyModuleGraph witness (libraryIdentity manifest) inputs
  modules <- fieldStrings "modules" manifest
  O.require (S.eqList eqString modules (S.sortBy compareString (Artifact.crateModules (S.last views))))
    "module release exports differ from manifest"
  verifyManifestDigest directory digest
  ioReturn (ModuleSnapshot manifest inputs views objects)

-- The resolver has a manifest pin before it selects the compiler. Dispatch
-- on the pinned format, never on a failed legacy or module admission.
readDependencyManifest directory digest = do
  verifyManifestDigest directory digest
  manifest <- J.read (O.join directory "release.json")
  case manifest of
    J.Object _ -> if J.equal (J.get "format" manifest) (J.num 2)
      then do
        ModuleSnapshot verified _ _ _ <- readModuleDocument (\() -> Nothing) directory digest
        ioReturn verified
      else readPinnedManifest directory digest
    _ -> O.fatal "invalid release manifest"

readModuleRelease witness directory digest compiler noPrelude = do
  snapshot@(ModuleSnapshot manifest _ _ _) <- readModuleDocument witness directory digest
  O.require (J.equal (J.get "compiler_sha256" manifest) (J.str compiler) &&
    J.equal (J.get "no_prelude" manifest) (J.Boolean noPrelude)) "module release toolchain mismatch"
  ioReturn snapshot

-- A common prefix for each portable pair makes overlapping releases agree
-- on one physical provider. The compiler's canonical builtin always wins.
installModuleRelease witness directory digest compiler noPrelude cache reference = do
  ModuleSnapshot manifest inputs _ _ <- readModuleRelease witness directory digest compiler noPrelude
  let identity = libraryIdentity manifest
      destination = cache ++ ("/.module-state/releases/" ++ compiler)
      ensureDirectory path = do
        O.mkdir path
        kind <- Transaction.pathKind path >>= checked
        actual <- canonicalPath path
        O.require (eqString kind "directory" && eqString path actual) "invalid installed module directory"
      install work pair@(ModulePair key request _ body) = do
        let prefix = bundlePrefix destination key
            path = pairPath pair
        if eqString (pairIdentity pair) Artifact.builtinCrateIdentity
          then ioReturn reference
          else do
            ensureDirectory (O.parent prefix)
            _ <- Transaction.plainOrAbsent path >>= checked
            _ <- Transaction.plainOrAbsent (Artifact.objectPath path) >>= checked
            _ <- Transaction.plainOrAbsent (prefix ++ ".lock") >>= checked
            installPair (bundlePrefix work key) prefix
            ioReturn (ModulePair key request path body)
  S.mapM_ ensureDirectory [cache ++ "/.module-state",cache ++ "/.module-state/releases",
    destination,destination ++ "/crates"]
  Transaction.scratch (destination ++ "/.stage-") (\work -> do
    (relocated,_) <- stageModuleGraph witness identity work (Just (destination,reference)) inputs
    verifyManifestDigest directory digest
    installed <- S.mapM (install work) relocated
    (views,_) <- qualifyModuleGraph witness identity installed
    verifyManifestDigest directory digest
    ioReturn (S.zip installed views))

-- Only the caller's explicit ordered requests supply edge keys.
-- Do not allow an implicit builtin to be mistaken for a direct edge.
writeModuleRelease witness work compiler noPrelude allowed name version inputs = do
  let identity = name ++ ("/" ++ (version ++ "/library"))
  O.require (validDigest compiler) "invalid module release compiler"
  (portable,views) <- stageModuleGraph witness identity work Nothing inputs
  let locations = S.map (\item -> (pairPath item,pairAddress item)) portable
      resolve path = case S.lookup eqString path locations of
        Nothing -> O.fatal "missing relocated module provider"
        Just key -> ioReturn key
      writeRow (ModulePair key (Graph.Installed pkg _ pin direct implicit) _ body) = do
        paths <- S.mapM resolve direct
        builtin <- case implicit of
          Nothing -> ioReturn ""
          Just path -> resolve path
        ioReturn (J.object [("key",J.str key),("identity",J.str pkg),("metadata_sha256",J.str pin),
          ("object_sha256",J.str body),("direct",J.stringArray paths),("builtin",J.str builtin)])
  entries <- S.mapM writeRow portable
  let modules = S.sortBy compareString (Artifact.crateModules (S.last views))
      manifest = J.object [("format",J.num 2),("name",J.str name),("version",J.str version),
        ("compiler_sha256",J.str compiler),("no_prelude",J.Boolean noPrelude),
        ("allow_prelude_module",J.Boolean allowed),("root",J.str (pairAddress (S.last portable))),
        ("modules",J.stringArray modules),("crates",J.Array entries)]
      path = work ++ "/release.json"
  kind <- Transaction.pathKind path >>= checked
  O.require (eqString kind "missing") "occupied module release manifest"
  J.write path manifest
  digest <- ioBind (byteArrayFromString (J.render manifest ++ "\n")) byteArrayDigest
  _ <- readModuleRelease witness work digest compiler noPrelude
  ioReturn digest

-- Publish only into an absent directory. Both renames stay on the same
-- filesystem. A failed final read retires only the directory we installed.
publishModuleRelease witness compiler name version allowed output inputs verify = do
  O.require (stringLength output > 0 && S.not (Host.hasNul output 0) &&
    S.not (S.elem eqString (O.base output) ["",".",".."])) "invalid module release destination"
  O.mkdir (O.parent output)
  parent <- canonicalPath (O.parent output)
  let destination = O.join parent (O.base output)
      lock = destination ++ ".lock"
      absent :: IO ()
      absent = do
        kind <- Transaction.pathKind destination >>= checked
        O.require (eqString kind "missing") "occupied module release destination"
      publish :: String -> IO String
      publish temp = do
        let work = temp ++ "/bundle"
        O.mkdir work
        digest <- writeModuleRelease witness work compiler False allowed name version inputs
        verify
        absent
        Transaction.replace work destination
        admitted <- O.catchAnyFatal (do
          _ <- readModuleRelease witness destination digest compiler False
          ioReturn ())
        case admitted of
          Right _ -> ioReturn digest
          Left err -> do
            Transaction.replace destination work
            rethrowRelease err
  _ <- Transaction.plainOrAbsent lock >>= checked
  result <- O.catchAnyFatal (RuntimeLibs.withFileLock lock (do
    absent
    Transaction.scratch (destination ++ ".stage-") publish))
  case result of
    Right digest -> ioReturn digest
    Left err -> rethrowRelease err

rethrowRelease :: forall a. O.CaughtError -> IO a
rethrowRelease err = case err of
  O.FatalError message -> O.fatal message
  O.RawIOError cause -> ioError cause
