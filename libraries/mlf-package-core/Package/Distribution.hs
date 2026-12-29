-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Package.Distribution where

import qualified Bootstrap.ArtifactReader as Reader
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.Std as S
import Bootstrap.Types
import MLF.Primitive
import qualified Package.Json as J
import qualified Package.OS as O
import qualified Package.Release as R

-- Distribution is a text envelope, not an archive with producer-selected
-- paths. Only release.json and validated digest-key artifact pairs are written.
alphanumeric c =
  (((c >= 48) && (c <= 57)) || (((c >= 65) && (c <= 90)) || ((c >= 97) && (c <= 122))))

identifier text =
  ( (stringLength text > 0)
      && ( alphanumeric (stringCodeAt text 0)
             && S.all
               ( \i ->
                   let c = stringCodeAt text i
                    in (alphanumeric c || ((c == 45) || ((c == 46) || (c == 95))))
               )
               (S.range 0 (stringLength text - 1))
         )
  )

validRepository text =
  case O.split 47 text of
    [owner, repository] -> (identifier owner && identifier repository)
    _ -> False

validTag text =
  ( (stringLength text > 0)
      && ( alphanumeric (stringCodeAt text 0)
             && ( S.not (eqString text "latest")
                    && S.all
                      ( \i ->
                          let c = stringCodeAt text i
                           in ( alphanumeric c
                                  || ((c == 45) || ((c == 46) || ((c == 95) || ((c == 47) || (c == 43)))))
                              )
                      )
                      (S.range 0 (stringLength text - 1))
                )
         )
  )

validateDependency dependency =
  do
    let source = J.get "github" dependency
    J.fields source (O.words "repository tag asset") "GitHub release source"
    repository <- R.fieldText "repository" source
    tag <- R.fieldText "tag" source
    asset <- R.fieldText "asset" source
    manifest <- R.fieldText "sha256" dependency
    digest <- R.fieldText "asset_sha256" dependency
    O.require (validRepository repository) "GitHub release repository must be OWNER/REPOSITORY"
    O.require (validTag tag) "GitHub release requires an explicit tag without option syntax"
    O.require
      (identifier asset && O.ends ".mlfr" asset)
      "GitHub release asset must be a literal .mlfr filename"
    O.require
      (R.validDigest manifest && R.validDigest digest)
      "GitHub release requires manifest and asset lowercase SHA-256 pins"

-- Keep exactly the bytes read for packing or decoded for staging.
-- A transport marker only rules out retired scalar files. It does not
-- replace the pinned manifest, object admission or checked linking.
binaryPayload manifest key bytes =
  if J.equal (J.get "format" manifest) (J.num 2)
    then case S.find (\entry -> eqString (R.rowKey entry) key) (R.rows manifest) of
      Nothing -> O.fatal "missing module release payload"
      Just entry ->
        if eqString (R.rowIdentity entry) Artifact.builtinCrateIdentity
          then Artifact.hasBinaryObjectMagic bytes
          else Reader.matches Reader.ObjectFile bytes
    else Artifact.hasBinaryObjectMagic bytes

readPayload directory manifest row =
  do
    let key = R.rowKey row
    let prefix = R.bundlePrefix directory key
    encodedMetadata <- Storage.readBase64 (prefix ++ ".mlfci")
    metadata <- R.checked encodedMetadata
    raw <- Storage.readRaw (prefix ++ ".mlfco")
    bytes <- R.checked raw
    binary <- binaryPayload manifest key bytes
    encodedObject <- Storage.encodeBase64 bytes
    object <- R.checked encodedObject
    let payload =
          J.Object
            [("key", J.str key), ("metadata_base64", J.str metadata), ("object_base64", J.str object)]
    ioReturn (payload, binary)

retiredPayload directory payloads =
  case S.find (\row -> S.not (S.snd row)) payloads of
    Nothing -> Nothing
    Just (entry, _) ->
      Just (R.bundlePrefix directory (R.rowKey entry) ++ ".mlfco: binary magic mismatch")

pack :: String -> String -> IO J.Json
pack directory output =
  do
    source <- canonicalPath directory
    digest <- fileDigest (source ++ "/release.json")
    manifest <- R.readDependencyManifest source digest
    O.require
      ( (stringLength output > 0)
          && ( S.not (S.elem eqString (O.base output) (O.words ". .."))
                 && S.not (eqString (O.base output) "")
             )
      )
      "invalid release asset output"
    -- A module bundle has an exact inventory. Check each existing parent
    -- before creating a child, including through a directory alias. The
    -- asset, lock and staging directory all use the final parent.
    let moduleParent path = do
          exists <- directoryExists path
          if exists
            then ioReturn ()
            else do
              let upper = O.parent path
              O.require (S.not (eqString upper path)) "invalid release asset parent"
              _ <- moduleParent upper
              O.mkdir path
          resolved <- canonicalPath path
          O.require
            (S.not (O.starts (O.normalize source ++ "/") (O.normalize resolved ++ "/")))
            "release asset must be outside the module bundle"
          ioReturn resolved
    parent <- if J.equal (J.get "format" manifest) (J.num 2)
      then moduleParent (O.parent output)
      else do
        O.mkdir (O.parent output)
        canonicalPath (O.parent output)
    let destination = O.join parent (O.base output)
    let work = (destination ++ ".work")
    lock <- acquireFileLock (destination ++ ".lock")
    occupied <- fileExists destination
    directoryOccupied <- directoryExists destination
    stagingFile <- fileExists work
    stagingDirectory <- directoryExists work
    O.require
      (S.not (occupied || (directoryOccupied || (stagingFile || stagingDirectory))))
      "release asset output or staging path already exists"
    R.stageBundle source work manifest
    saved <- R.readDependencyManifest work digest
    manifestText <- readFile (work ++ "/release.json")
    payloads <- S.mapM (readPayload work saved) (R.rows saved)
    R.readDependencyManifest work digest
    case retiredPayload source payloads of
      Nothing -> ioReturn ()
      Just message -> do
        O.remove work
        releaseFileLock lock
        O.fatal message
    let crates = S.map S.fst payloads
    let envelope =
          J.Object
            [("format", J.num 2), ("manifest", J.str manifestText), ("crates", J.Array crates)]
    J.write (work ++ "/package.mlfr") envelope
    asset <- fileDigest (work ++ "/package.mlfr")
    O.move (work ++ "/package.mlfr") destination
    O.remove work
    releaseFileLock lock
    ioReturn
      ( J.Object
          [("sha256", J.str digest), ("asset_sha256", J.str asset)]
      )

unpack asset destination expected =
  do
    envelope <- J.read asset
    J.fields envelope (O.words "format manifest crates") "checked release asset"
    O.require
      (J.equal (J.get "format" envelope) (J.num 2))
      "unsupported checked release asset format"
    manifestText <- R.fieldText "manifest" envelope
    manifest <- R.checked (J.parse manifestText)
    case manifest of
      J.Object _ -> if J.equal (J.get "format" manifest) (J.num 2)
        then R.validateShapeFor 2 ["direct","builtin"] manifest
        else R.validateShape manifest
      _ -> O.fatal "invalid release asset manifest"
    crates <-
      case J.get "crates" envelope of
        J.Array entries -> ioReturn entries
        _ -> O.fatal "release asset crates must be an array"
    S.mapM_
      ( \entry ->
          do
            J.fields
              entry
              (O.words "key metadata_base64 object_base64")
              "release asset crate"
            key <- R.fieldText "key" entry
            R.fieldText "metadata_base64" entry
            R.fieldText "object_base64" entry
            O.require (R.validKey key) "invalid release asset crate key"
      )
      crates
    let actualKeys = S.map R.rowKey crates
    O.require
      ( R.unique actualKeys
          && S.eqList
            eqString
            (S.sortBy compareString actualKeys)
            (S.sortBy compareString (S.map R.rowKey (R.rows manifest)))
      )
      "release asset crate inventory mismatch"
    let temporary = (O.parent destination ++ "/manifest.json")
    writeFile temporary manifestText
    digest <- fileDigest temporary
    O.require (eqString digest expected) "release asset manifest SHA-256 mismatch"
    O.mkdir destination
    O.move temporary (destination ++ "/release.json")
    payloads <-
      S.mapM
        ( \entry ->
            do
              let prefix = R.bundlePrefix destination (R.rowKey entry)
              O.mkdir (O.parent prefix)
              metadata <-
                Storage.writeBase64
                  (prefix ++ ".mlfci")
                  (J.getText "metadata_base64" "" entry)
              R.checked metadata
              decoded <- Storage.decodeBase64 (J.getText "object_base64" "" entry)
              bytes <- R.checked decoded
              object <- Storage.writeRaw (prefix ++ ".mlfco") bytes
              R.checked object
              binary <- binaryPayload manifest (R.rowKey entry) bytes
              ioReturn (entry, binary)
        )
        crates
    -- Never let the new transport check mask digest or metadata errors.
    verified <- R.readDependencyManifest destination expected
    case retiredPayload destination payloads of
      Just message -> O.fatal message
      Nothing -> ioReturn verified

validAsset path expected =
  do
    present <- fileExists path
    if S.not present
      then ioReturn False
      else do
        actual <- fileDigest path
        ioReturn (eqString actual expected)

validCachedPath path =
  ( eqString path "bundle/release.json"
      || ( let matchValueShared1 = O.split 47 path
            in case matchValueShared1 of
                 matchValueShared2 : matchValueShared3 ->
                   if MLF.Primitive.eqString matchValueShared2 "bundle"
                     then case matchValueShared3 of
                       matchValueShared4 : matchValueShared5 ->
                         if MLF.Primitive.eqString matchValueShared4 "crates"
                           then case matchValueShared5 of
                             matchValueShared6 : matchValueShared7 ->
                               case matchValueShared7 of
                                 matchValueShared8 : matchValueShared9 ->
                                   case matchValueShared9 of
                                     [] ->
                                       let key = matchValueShared6
                                        in let name = matchValueShared8
                                            in ( R.validKey key
                                                   && S.elem eqString name (O.words "unit.mlfci unit.mlfco")
                                               )
                                     _ -> False
                                 _ -> False
                             _ -> False
                           else False
                       _ -> False
                     else False
                 _ -> False
         )
  )

-- Bind extracted files to the checked current asset as well as the release.
-- Re-extract a retained, digest-checked current asset once if the receipt is
-- stale, without downloading it or touching language/compilation caches.
validBundle destination assetDigest expected =
  do
    present <- fileExists (destination ++ "/files.json")
    if S.not present
      then ioReturn False
      else do
        text <- readFile (destination ++ "/files.json")
        case J.parse text of
          Left _ -> ioReturn False
          Right receipt ->
            case receipt of
              J.Object _ ->
                if S.not
                  ( J.equal (J.get "format" receipt) (J.num 2)
                      && J.equal (J.get "asset_sha256" receipt) (J.str assetDigest)
                      && J.equal (J.get "manifest_sha256" receipt) (J.str expected)
                  )
                  then ioReturn False
                  else case J.get "files" receipt of
                    J.Object files ->
                      if ( S.null files
                             || ( S.not
                                    ( S.any
                                        (\entry -> eqString (S.fst entry) "bundle/release.json")
                                        files
                                    )
                                    || S.not (S.all (\entry -> validCachedPath (S.fst entry)) files)
                                )
                         )
                        then ioReturn False
                        else do
                          checks <-
                            S.mapM
                              ( \(path, digest) ->
                                  case digest of
                                    J.String hash ->
                                      validAsset (destination ++ ("/" ++ path)) hash
                                    _ -> ioReturn False
                              )
                              files
                          ioReturn (S.and checks)
                    _ -> ioReturn False
              _ -> ioReturn False

saveBundleReceipt destination manifest assetDigest expected =
  do
    let paths =
          "bundle/release.json"
            : S.concatMap
              ( \row ->
                  let prefix = ("bundle/crates/" ++ (R.rowKey row ++ "/unit"))
                   in [prefix ++ ".mlfci", prefix ++ ".mlfco"]
              )
              (R.rows manifest)
    hashes <-
      S.mapM
        ( \path ->
            do
              digest <- fileDigest (destination ++ ("/" ++ path))
              ioReturn (path, J.str digest)
        )
        paths
    J.write
      (destination ++ "/files.json")
      ( J.Object
          [ ("format", J.num 2),
            ("asset_sha256", J.str assetDigest),
            ("manifest_sha256", J.str expected),
            ("files", J.Object hashes)
          ]
      )

fetch :: J.Json -> J.Json -> IO String
fetch options dependency =
  do
    validateDependency dependency
    let digest = J.getText "asset_sha256" "" dependency
    let expected = J.getText "sha256" "" dependency
    let requested = J.getText "cache-dir" ".mlf-build/cache" options
    O.mkdir (requested ++ "/.downloads")
    cache <- canonicalPath requested
    O.mkdir (cache ++ "/.locks")
    let destination = (cache ++ ("/.downloads/" ++ digest))
    let scratch = (destination ++ ".staging")
    let asset = (destination ++ "/package.mlfr")
    lock <- acquireFileLock (cache ++ ("/.locks/download-" ++ digest))
    retained <- validAsset asset digest
    complete <- if retained then validBundle destination digest expected else ioReturn False
    if complete
      then do
        R.readDependencyManifest (destination ++ "/bundle") expected
        ioReturn ()
      else do
        O.require
          (retained || S.not (J.getBool "offline" False options))
          "offline cache miss or corrupt GitHub release asset"
        O.mkdir scratch
        work <- O.temporaryDirectory scratch (destination ++ ".work-")
        let downloaded = (work ++ "/package.mlfr")
        if retained
          then O.copy asset downloaded
          else do
            gh <- O.which "gh"
            let source = J.get "github" dependency
            let argv =
                  [gh, "release", "download", J.getText "tag" "" source, "--repo", "github.com/" ++ J.getText "repository" "" source, "--pattern", J.getText "asset" "" source, "--output", downloaded]
            code <- O.exec "" argv "" "" "" (readInt (J.getText "timeout" "1800" options))
            O.require (code == 0) "GitHub release asset download failed"
        verified <- validAsset downloaded digest
        O.require verified "GitHub release asset SHA-256 mismatch"
        manifest <- unpack downloaded (work ++ "/bundle") expected
        verifiedAfter <- validAsset downloaded digest
        O.require verifiedAfter "GitHub release asset changed during extraction"
        saveBundleReceipt work manifest digest expected
        O.remove destination
        O.move work destination
    releaseFileLock lock
    ioReturn (destination ++ "/bundle/release.json")
