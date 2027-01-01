-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Package.Build where

import qualified Bootstrap.ArtifactGraph as Graph
import qualified Bootstrap.ArtifactManifest as AM
import qualified Bootstrap.ArtifactPair as Pair
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactTypes as AT
import qualified Bootstrap.BinaryCodec as Bytes
import qualified Bootstrap.BuiltinPreludeContext as Builtin
import qualified Bootstrap.Crate as Crate
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateCodegen as Codegen
import qualified Bootstrap.CrateSession as Session
import qualified Bootstrap.Host as Host
import qualified Bootstrap.Lexer as Lexer
import qualified Bootstrap.Map as Map
import qualified Bootstrap.ModuleCut as Cut
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.NativeCrate as NativeCrate
import qualified Bootstrap.OutputTransaction as OutputTransaction
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Std as S
import Bootstrap.Types
import MLF.Primitive
import qualified Package.DependencyMode as Mode
import qualified Package.Json as J
import qualified Package.Manifest as M
import qualified Package.NativeArtifact as Native
import qualified Package.OS as O
import qualified Package.Release as R
import qualified Package.RuntimeLibs as RuntimeLibs

data ReportBuffer = ReportBuffer Bool (Maybe J.Json)

data NativeSelection = NativeSelection J.Json (Maybe String)

data CachedNative = CachedNative String J.Json NativeSelection

data ScheduleCache
  = ScheduleCache
      (Map String String)
      (Map String J.Json)
      (Map String ((Artifact.CrateInterface, String), Artifact.DependencyReceipt))
      (Map String Bool)
      (Map String (String, String))
      (Map String CachedNative)
      (Map String (String, String))

emptyScheduleCache :: ScheduleCache
emptyScheduleCache =
  ScheduleCache Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty

-- Optional in-process retained-session compiler hook used by unified-DAG
-- --schedule fused execution inside emlf. Every build still computes
-- identical content-addressed cache keys and publishes identical artifacts.
data CompilerHook
  = CompilerHook (Maybe LinkPlan)
      (String -> [String] -> String -> IO (Either String ()))
      (String -> IO ())

-- Immutable in-memory receipt anchor captured at scheduler completion and
-- independently re-verified against disk after user tests and before bin/
-- publication (P0-1). Never cleared when flushing or closing report buffers.
data JobAnchor
  = JobAnchor
      String
      String
      String
      J.Json
      (Maybe ModuleRuntime)

data ModuleRuntime
  = ModuleRuntime String J.Json String [J.Json] (Maybe (String, RuntimeLibs.VerifiedRuntimeLibs))

data PublicationAnchor
  = PublicationAnchor
      String
      String
      String
      String
      J.Json
      J.Json

pubAnchorRow :: PublicationAnchor -> J.Json
pubAnchorRow (PublicationAnchor _ _ _ _ _ row) = row

data SchedulerAnchor
  = SchedulerAnchor
      String
      String
      String
      String
      String
      String
      J.Json
      J.Json
      [JobAnchor]

data SessionAnchors
  = SessionAnchors [SchedulerAnchor] [PublicationAnchor]

emptySessionAnchors :: SessionAnchors
emptySessionAnchors = SessionAnchors [] []

-- Only an entry point can supply its own checked literal. The thunk stays
-- in this process and carries no admission, file, or installation receipt.
data BuiltinSource = BuiltinSource (() -> Maybe (Builtin.PreparedPrelude,String))

freshSource :: BuiltinSource
freshSource = BuiltinSource (\() -> Nothing)

data Builder
  = Builder M.PackageGraph J.Json String J.Json J.Json
  | ActiveBuilder
      M.PackageGraph
      J.Json
      String
      J.Json
      J.Json
      (STArray IOWorld ReportBuffer)
      (STArray IOWorld (Maybe ScheduleCache))
      (Maybe CompilerHook)
      (STArray IOWorld SessionAnchors)
      Bool
      (Artifact.PlanPrelude,BuiltinSource)
      (STArray IOWorld (Map String M.PreparedSource))

config :: Builder -> J.Json
config b =
  case b of
    Builder _ c _ _ _ -> c
    ActiveBuilder _ c _ _ _ _ _ _ _ _ _ _ -> c

graph :: Builder -> M.PackageGraph
graph b =
  case b of
    Builder g _ _ _ _ -> g
    ActiveBuilder g _ _ _ _ _ _ _ _ _ _ _ -> g

directory :: Builder -> String
directory b =
  case b of
    Builder _ _ d _ _ -> d
    ActiveBuilder _ _ d _ _ _ _ _ _ _ _ _ -> d

cacheDirectory :: Builder -> String
cacheDirectory b = J.getText "cache-dir" (directory b ++ "/cache") (config b)

tools :: Builder -> J.Json
tools b =
  case b of
    Builder _ _ _ t _ -> t
    ActiveBuilder _ _ _ t _ _ _ _ _ _ _ _ -> t

initial :: Builder -> J.Json
initial b =
  case b of
    Builder _ _ _ _ s -> s
    ActiveBuilder _ _ _ _ s _ _ _ _ _ _ _ -> s

reportSlot :: Builder -> Maybe (STArray IOWorld ReportBuffer)
reportSlot b =
  case b of
    Builder _ _ _ _ _ -> Nothing
    ActiveBuilder _ _ _ _ _ slot _ _ _ _ _ _ -> Just slot

cacheSlot :: Builder -> Maybe (STArray IOWorld (Maybe ScheduleCache))
cacheSlot b =
  case b of
    Builder _ _ _ _ _ -> Nothing
    ActiveBuilder _ _ _ _ _ _ slot _ _ _ _ _ -> Just slot

compilerHook :: Builder -> Maybe CompilerHook
compilerHook b =
  case b of
    Builder _ _ _ _ _ -> Nothing
    ActiveBuilder _ _ _ _ _ _ _ hook _ _ _ _ -> hook

anchorSlot :: Builder -> Maybe (STArray IOWorld SessionAnchors)
anchorSlot b =
  case b of
    Builder _ _ _ _ _ -> Nothing
    ActiveBuilder _ _ _ _ _ _ _ _ slot _ _ _ -> Just slot

pinnedSiblingRuntimeLibs :: Builder -> Maybe Bool
pinnedSiblingRuntimeLibs b =
  case b of
    Builder _ _ _ _ _ -> Nothing
    ActiveBuilder _ _ _ _ _ _ _ _ _ pinned _ _ -> Just pinned

builderPreludes :: Builder -> Maybe (Artifact.PlanPrelude,BuiltinSource)
builderPreludes b =
  case b of
    Builder _ _ _ _ _ -> Nothing
    ActiveBuilder _ _ _ _ _ _ _ _ _ _ prelude _ -> Just prelude

preparedSlot :: Builder -> Maybe (STArray IOWorld (Map String M.PreparedSource))
preparedSlot b =
  case b of
    Builder _ _ _ _ _ -> Nothing
    ActiveBuilder _ _ _ _ _ _ _ _ _ _ _ slot -> Just slot

interfacePrelude :: Builder -> Maybe Artifact.PlanPrelude
interfacePrelude b = S.mapOptional S.fst (builderPreludes b)

withBuiltinSource :: BuiltinSource -> Builder -> Builder
withBuiltinSource source b =
  case b of
    ActiveBuilder g c d t s rSlot cSlot hook aSlot pinned (prelude,_) pSlot ->
      ActiveBuilder g c d t s rSlot cSlot hook aSlot pinned (prelude,source) pSlot
    Builder _ _ _ _ _ -> b

ensurePreludes :: Builder -> IO (Artifact.PlanPrelude,BuiltinSource)
ensurePreludes b =
  case builderPreludes b of
    Just preludes -> ioReturn preludes
    Nothing -> do
      prelude <- Artifact.newPlanPrelude
      ioReturn (prelude,freshSource)

recordSchedulerAnchor :: Builder -> SchedulerAnchor -> IO ()
recordSchedulerAnchor b anchor =
  case anchorSlot b of
    Nothing -> ioReturn ()
    Just slot ->
      do
        SessionAnchors scheds pubs <- stToIO (readSTArray slot 0)
        stToIO (writeSTArray slot 0 (SessionAnchors (S.append scheds [anchor]) pubs))

recordPublicationAnchor :: Builder -> PublicationAnchor -> IO ()
recordPublicationAnchor b pub =
  case anchorSlot b of
    Nothing -> ioReturn ()
    Just slot ->
      do
        SessionAnchors scheds pubs <- stToIO (readSTArray slot 0)
        stToIO (writeSTArray slot 0 (SessionAnchors scheds (S.append pubs [pub])))

withCompilerHook :: Builder -> CompilerHook -> IO Builder
withCompilerHook b hook =
  case b of
    ActiveBuilder g c d t s rSlot cSlot _ aSlot pinned prelude pSlot ->
      ioReturn (ActiveBuilder g c d t s rSlot cSlot (Just hook) aSlot pinned prelude pSlot)
    Builder g c d t s -> do
      rSlot <- stToIO (newSTArray 1 (ReportBuffer False Nothing))
      cSlot <- stToIO (newSTArray 1 Nothing)
      aSlot <- stToIO (newSTArray 1 emptySessionAnchors)
      pSlot <- stToIO (newSTArray 1 (M.packagePreparedSources g))
      prelude <- Artifact.newPlanPrelude
      let compPath =
            if J.has "compiler" t
              then J.getText "path" "" (J.get "compiler" t)
              else ""
      pinned <-
        if eqString compPath ""
          then ioReturn False
          else fileExists (O.join (O.join (O.parent (O.parent compPath)) "lib/mlf-runtime") RuntimeLibs.manifestName)
      ioReturn (ActiveBuilder g c d t s rSlot cSlot (Just hook) aSlot pinned (prelude,freshSource) pSlot)

supportsUnifiedDagSession :: Builder -> Bool
supportsUnifiedDagSession b = J.getBool "compiler-unified-dag-session" False (tools b)

compilerMatchesExecutable :: Builder -> String -> IO Bool
compilerMatchesExecutable b probeDir = do
  let outPath = (probeDir ++ "/compiler-image.stdout")
      errPath = (probeDir ++ "/compiler-image.stderr")
  code <- O.exec probeDir [compiler b, "--executable-sha256"] "" outPath errPath 30
  if (code /= 0)
    then ioReturn False
    else do
      reported <- readFile outPath
      ioReturn (eqString (O.trim reported) (J.getText "sha256" "" (J.get "compiler" (tools b))))

root :: Builder -> String
root b = M.packageRoot (M.rootPackage (graph b))

compiler :: Builder -> String
compiler b = J.getText "path" "" (J.get "compiler" (tools b))

clang :: Builder -> String
clang b = J.getText "path" "" (J.getObject "clang" (tools b))

reportPath :: Builder -> String
reportPath b = (directory b ++ "/build-report.json")

readReport :: Builder -> IO J.Json
readReport b =
  case reportSlot b of
    Nothing -> J.read (reportPath b)
    Just slot ->
      do
        state <- stToIO (readSTArray slot 0)
        case state of
          ReportBuffer _ (Just doc) -> ioReturn doc
          ReportBuffer _ Nothing -> J.read (reportPath b)

record :: Builder -> String -> J.Json -> IO ()
record b key value =
  case reportSlot b of
    Nothing ->
      do
        report <- J.read (reportPath b)
        J.write (reportPath b) (J.add key value report)
    Just slot ->
      do
        state <- stToIO (readSTArray slot 0)
        case state of
          ReportBuffer _ (Just doc) ->
            stToIO (writeSTArray slot 0 (ReportBuffer True (Just (J.add key value doc))))
          ReportBuffer _ Nothing ->
            do
              report <- J.read (reportPath b)
              J.write (reportPath b) (J.add key value report)

flushReport :: Builder -> IO ()
flushReport b =
  case reportSlot b of
    Nothing -> ioReturn ()
    Just slot ->
      do
        state <- stToIO (readSTArray slot 0)
        case state of
          ReportBuffer True (Just doc) ->
            do
              J.write (reportPath b) doc
              stToIO (writeSTArray slot 0 (ReportBuffer False (Just doc)))
          _ -> ioReturn ()

flushAndReadReport :: Builder -> IO J.Json
flushAndReadReport b =
  case reportSlot b of
    Nothing -> J.read (reportPath b)
    Just slot ->
      do
        state <- stToIO (readSTArray slot 0)
        case state of
          ReportBuffer True (Just doc) ->
            do
              J.write (reportPath b) doc
              stToIO (writeSTArray slot 0 (ReportBuffer False (Just doc)))
              ioReturn doc
          ReportBuffer False (Just doc) -> ioReturn doc
          ReportBuffer _ Nothing -> J.read (reportPath b)

withBufferedReport :: forall a. Builder -> IO a -> IO a
withBufferedReport b action =
  case reportSlot b of
    Nothing -> action
    Just slot ->
      do
        state <- stToIO (readSTArray slot 0)
        case state of
          ReportBuffer _ (Just _) -> action
          ReportBuffer _ Nothing ->
            do
              doc <- J.read (reportPath b)
              stToIO (writeSTArray slot 0 (ReportBuffer False (Just doc)))
              result <- O.catchAnyFatal action
              after <- stToIO (readSTArray slot 0)
              case after of
                ReportBuffer True (Just updated) -> J.write (reportPath b) updated
                _ -> ioReturn ()
              stToIO (writeSTArray slot 0 (ReportBuffer False Nothing))
              case result of
                Right value -> ioReturn value
                Left (O.FatalError message) -> O.fatal message
                Left (O.RawIOError error) -> ioError error

withScheduleCache :: forall a. Builder -> IO a -> IO a
withScheduleCache b action =
  case cacheSlot b of
    Nothing -> action
    Just slot ->
      do
        existing <- stToIO (readSTArray slot 0)
        case existing of
          Just _ -> action
          Nothing ->
            do
              stToIO (writeSTArray slot 0 (Just emptyScheduleCache))
              result <- O.catchAnyFatal action
              stToIO (writeSTArray slot 0 Nothing)
              case result of
                Right value -> ioReturn value
                Left (O.FatalError message) -> O.fatal message
                Left (O.RawIOError error) -> ioError error

withFreshScheduleCache :: forall a. Builder -> IO a -> IO a
withFreshScheduleCache b action =
  case cacheSlot b of
    Nothing -> action
    Just slot ->
      do
        stToIO (writeSTArray slot 0 (Just emptyScheduleCache))
        result <- O.catchAnyFatal action
        stToIO (writeSTArray slot 0 Nothing)
        case result of
          Right value -> ioReturn value
          Left (O.FatalError message) -> O.fatal message
          Left (O.RawIOError error) -> ioError error

keepNotPrefix :: forall v. String -> Map String v -> Map String v
keepNotPrefix prefix table =
  let slash = (prefix ++ "/")
   in Map.fromList
        compareString
        ( S.filter
            (\(key, _) -> S.not (eqString key prefix || O.starts slash key))
            (Map.toList table)
        )

keepNotPrefixNatives :: String -> Map String CachedNative -> Map String CachedNative
keepNotPrefixNatives prefix table =
  let slash = (prefix ++ "/")
      affected path = eqString path prefix || O.starts slash path
      closureAffected inputs =
        case J.get "checked_closure" inputs of
          J.Object entries -> S.any (\(path, _) -> affected path) entries
          _ -> False
      keepEntry entry =
        case entry of
          (dir, CachedNative _ inputs _) ->
            S.not (affected dir || closureAffected inputs)
   in Map.fromList compareString (S.filter keepEntry (Map.toList table))

evictCachePrefix :: Builder -> String -> IO ()
evictCachePrefix b prefix =
  case cacheSlot b of
    Nothing -> ioReturn ()
    Just slot ->
      do
        active <- stToIO (readSTArray slot 0)
        case active of
          Nothing -> ioReturn ()
          Just (ScheduleCache digests jsons ifaces _ sources natives validObjs) ->
            stToIO
              ( writeSTArray
                  slot
                  0
                  ( Just
                      ( ScheduleCache
                          (keepNotPrefix prefix digests)
                          (keepNotPrefix prefix jsons)
                          (keepNotPrefix prefix ifaces)
                          Map.empty
                          (keepNotPrefix prefix sources)
                          (keepNotPrefixNatives prefix natives)
                          (keepNotPrefix prefix validObjs)
                      )
                  )
              )

seedArtifactCache :: Builder -> String -> J.Json -> IO ()
seedArtifactCache b destination stamp =
  case cacheSlot b of
    Nothing -> ioReturn ()
    Just slot ->
      do
        active <- stToIO (readSTArray slot 0)
        case active of
          Nothing -> ioReturn ()
          Just (ScheduleCache digests jsons ifaces closures sources natives validObjs) ->
            do
              let nextDigests =
                    case J.get "files" stamp of
                      J.Object entries ->
                        S.foldl
                          ( \acc (rel, value) ->
                              case value of
                                J.String h ->
                                  if validDigest value
                                    then Map.insert compareString (destination ++ ("/" ++ rel)) h acc
                                    else acc
                                _ -> acc
                          )
                          digests
                          entries
                      _ -> digests
                  nextJsons = Map.insert compareString (destination ++ "/artifact.json") stamp jsons
              stToIO
                ( writeSTArray
                    slot
                    0
                    (Just (ScheduleCache nextDigests nextJsons ifaces closures sources natives validObjs))
                )

cachedFileDigestMaybe :: Builder -> String -> IO (Maybe String)
cachedFileDigestMaybe b path =
  let direct =
        do
          present <- fileExists path
          if present
            then do
              digest <- fileDigest path
              ioReturn (if validDigest (J.str digest) then Just digest else Nothing)
            else ioReturn Nothing
   in case cacheSlot b of
        Nothing -> direct
        Just slot ->
          do
            active <- stToIO (readSTArray slot 0)
            case active of
              Nothing -> direct
              Just (ScheduleCache digests jsons ifaces closures sources natives validObjs) ->
                case Map.lookup compareString path digests of
                  Just digest -> ioReturn (Just digest)
                  Nothing ->
                    do
                      present <- fileExists path
                      if S.not present
                        then ioReturn Nothing
                        else do
                          digest <- fileDigest path
                          if validDigest (J.str digest)
                            then do
                              stToIO
                                ( writeSTArray
                                    slot
                                    0
                                    ( Just
                                        ( ScheduleCache
                                            (Map.insert compareString path digest digests)
                                            jsons
                                            ifaces
                                            closures
                                            sources
                                            natives
                                            validObjs
                                        )
                                    )
                                )
                              ioReturn (Just digest)
                            else ioReturn Nothing

cachedFileDigest :: Builder -> String -> IO String
cachedFileDigest b path =
  case cacheSlot b of
    Nothing -> fileDigest path
    Just slot ->
      do
        active <- stToIO (readSTArray slot 0)
        case active of
          Nothing -> fileDigest path
          Just (ScheduleCache digests jsons ifaces closures sources natives validObjs) ->
            case Map.lookup compareString path digests of
              Just digest -> ioReturn digest
              Nothing ->
                do
                  digest <- fileDigest path
                  if validDigest (J.str digest)
                    then
                      stToIO
                        ( writeSTArray
                            slot
                            0
                            ( Just
                                ( ScheduleCache
                                    (Map.insert compareString path digest digests)
                                    jsons
                                    ifaces
                                    closures
                                    sources
                                    natives
                                    validObjs
                                )
                            )
                        )
                    else ioReturn ()
                  ioReturn digest

cachedDigestFile :: Builder -> String -> IO (Either String String)
cachedDigestFile b path =
  do
    found <- cachedFileDigestMaybe b path
    case found of
      Just digest -> ioReturn (Right digest)
      Nothing ->
        do
          present <- fileExists path
          ioReturn
            ( Left
                ( if present
                    then ("cannot hash artifact file: " ++ path)
                    else ("missing artifact file: " ++ path)
                )
            )

cachedReadJsonMaybe :: Builder -> String -> IO (Maybe J.Json)
cachedReadJsonMaybe b path =
  case cacheSlot b of
    Nothing -> readProofJson path
    Just slot ->
      do
        active <- stToIO (readSTArray slot 0)
        case active of
          Nothing -> readProofJson path
          Just (ScheduleCache digests jsons ifaces closures sources natives validObjs) ->
            case Map.lookup compareString path jsons of
              Just value -> ioReturn (Just value)
              Nothing ->
                do
                  parsed <- readProofJson path
                  case parsed of
                    Nothing -> ioReturn Nothing
                    Just value ->
                      do
                        stToIO
                          ( writeSTArray
                              slot
                              0
                              ( Just
                                  ( ScheduleCache
                                      digests
                                      (Map.insert compareString path value jsons)
                                      ifaces
                                      closures
                                      sources
                                      natives
                                      validObjs
                                  )
                              )
                          )
                        ioReturn (Just value)

cachedReadJsonEither :: Builder -> String -> IO (Either String J.Json)
cachedReadJsonEither b path =
  case cacheSlot b of
    Nothing -> Native.readJson path
    Just slot ->
      do
        active <- stToIO (readSTArray slot 0)
        case active of
          Nothing -> Native.readJson path
          Just (ScheduleCache digests jsons ifaces closures sources natives validObjs) ->
            case Map.lookup compareString path jsons of
              Just value -> ioReturn (Right value)
              Nothing ->
                do
                  parsed <- Native.readJson path
                  case parsed of
                    Left message -> ioReturn (Left message)
                    Right value ->
                      do
                        stToIO
                          ( writeSTArray
                              slot
                              0
                              ( Just
                                  ( ScheduleCache
                                      digests
                                      (Map.insert compareString path value jsons)
                                      ifaces
                                      closures
                                      sources
                                      natives
                                      validObjs
                                  )
                              )
                          )
                        ioReturn (Right value)

cachedReadJson :: Builder -> String -> IO J.Json
cachedReadJson b path =
  case cacheSlot b of
    Nothing -> J.read path
    Just slot ->
      do
        active <- stToIO (readSTArray slot 0)
        case active of
          Nothing -> J.read path
          Just (ScheduleCache digests jsons ifaces closures sources natives validObjs) ->
            case Map.lookup compareString path jsons of
              Just value -> ioReturn value
              Nothing ->
                do
                  value <- J.read path
                  stToIO
                    ( writeSTArray
                        slot
                        0
                        ( Just
                            ( ScheduleCache
                                digests
                                (Map.insert compareString path value jsons)
                                ifaces
                                closures
                                sources
                                natives
                                validObjs
                            )
                        )
                    )
                  ioReturn value

cachedReadInterface :: Builder -> String -> IO (Either String Artifact.CrateInterface)
cachedReadInterface b path = do
  result <- cachedReadContract b path
  ioReturn (S.mapEither S.fst result)

-- The projection belongs to the same cache entry as its decoded interface.
-- Prefix eviction and schedule boundaries therefore invalidate both together.
cachedReadContract b path =
  case cacheSlot b of
    Nothing -> readContractWith b path
    Just slot ->
      do
        active <- stToIO (readSTArray slot 0)
        case active of
          Nothing -> readContractWith b path
          Just (ScheduleCache digests jsons ifaces closures sources natives validObjs) ->
            case Map.lookup compareString path ifaces of
              Just (contract, _) -> ioReturn (Right contract)
              Nothing ->
                do
                  decoded <- readContractWith b path
                  case decoded of
                    Left message -> ioReturn (Left message)
                    Right contract ->
                      do
                        receipt <- Artifact.newDependencyReceipt
                        stToIO
                          ( writeSTArray
                              slot
                              0
                              ( Just
                                  ( ScheduleCache
                                      digests
                                      jsons
                                      (Map.insert compareString path (contract, receipt) ifaces)
                                      closures
                                      sources
                                      natives
                                      validObjs
                                  )
                              )
                          )
                        ioReturn (Right contract)

readContractWith b path = do
  loaded <- Artifact.readInterfaceWithPrelude Nothing (interfacePrelude b) Map.empty path
  ioReturn (S.mapEither Artifact.dependencyContract loaded)

readContract path = do
  loaded <- Artifact.readInterface path
  ioReturn (S.mapEither Artifact.dependencyContract loaded)

cachedLoadInterfaces :: Builder -> [String] -> IO (Either String [(String, Artifact.CrateInterface)])
cachedLoadInterfaces b paths =
  Artifact.loadGraphReadingContracts Nothing (cachedReadContract b) [] [] paths

cachedSourceMeta :: Builder -> String -> IO (String, String)
cachedSourceMeta b path =
  let compute =
        do
          raw <- Storage.readRaw path
          (hash, text) <-
            case raw of
              Right bytes ->
                do
                  decoded <- Bytes.strictUtf8 Storage.maxBytes bytes
                  case decoded of
                    Right content ->
                      do
                        digest <- byteArrayDigest bytes
                        ioReturn (digest, content)
                    Left _ ->
                      do
                        digest <- fileDigest path
                        content <- readFile path
                        ioReturn (digest, content)
              Left _ ->
                do
                  digest <- fileDigest path
                  content <- readFile path
                  ioReturn (digest, content)
          syntax <-
            case Lexer.sourceSyntax path text of
              Left error -> O.fatal error
              Right value -> ioReturn (Lexer.sourceSyntaxName value)
          ioReturn (hash, syntax)
   in case cacheSlot b of
        Nothing -> compute
        Just slot ->
          do
            active <- stToIO (readSTArray slot 0)
            case active of
              Nothing -> compute
              Just (ScheduleCache _ _ _ _ sources _ _) ->
                case Map.lookup compareString path sources of
                  Just pair -> ioReturn pair
                  Nothing ->
                    do
                      pair@(hash, _) <- compute
                      after <- stToIO (readSTArray slot 0)
                      case after of
                        Just (ScheduleCache d2 j2 i2 c2 s2 n2 v2) ->
                          let d3 =
                                if validDigest (J.str hash)
                                  then Map.insert compareString path hash d2
                                  else d2
                           in stToIO
                                ( writeSTArray
                                    slot
                                    0
                                    ( Just
                                        ( ScheduleCache
                                            d3
                                            j2
                                            i2
                                            c2
                                            (Map.insert compareString path pair s2)
                                            n2
                                            v2
                                        )
                                    )
                                )
                        Nothing -> ioReturn ()
                      ioReturn pair

recordDependencyMode b stage decision = do
  let value = J.set "stage" (J.str stage) (Mode.json decision)
  Mode.emit decision
  record b "dependency_modes" value

savedDecision row =
  Mode.Decision
    (J.getText "dependency" "" row)
    ( case J.getText "mode" "" row of
        "native" -> Mode.Native
        "ir" -> Mode.CheckedIR
        "source" -> Mode.Source
        "unused" -> Mode.Unused
        _ -> panic "invalid dependency mode"
    )
    (J.getText "reason" "" row)

info :: [(String, J.Json)] -> J.Json
info fields = J.Object fields

obj1 :: String -> J.Json -> J.Json
obj1 k v = J.Object [(k, v)]

obj2 :: String -> J.Json -> String -> J.Json -> J.Json
obj2 k v l w = J.Object [(k, v), (l, w)]

hashFilesUsing :: (String -> IO String) -> [String] -> IO J.Json
hashFilesUsing digest paths =
  do
    rows <-
      S.mapM
        ( \path ->
            do
              hash <- digest path
              ioReturn (path, J.str hash)
        )
        (S.sortBy compareString (S.nubBy eqString paths))
    ioReturn (J.Object rows)

hashFilesWith :: Builder -> [String] -> IO J.Json
hashFilesWith b = hashFilesUsing (cachedFileDigest b)

hashFiles :: [String] -> IO J.Json
hashFiles = hashFilesUsing fileDigest

tool :: String -> IO J.Json
tool name =
  do
    path <- O.which name
    hash <- fileDigest path
    ioReturn (obj2 "path" (J.str path) "sha256" (J.str hash))

raw :: String -> [String] -> IO String
raw directory argv =
  do
    let output = (directory ++ "/query.out")
    let errors = (directory ++ "/query.err")
    code <- O.exec "" argv "" output errors 1800
    if (code /= 0)
      then do
        error <- readFile errors
        O.fatal
          ( "command failed ("
              ++ (showInt code ++ ("): " ++ (S.intercalate " " argv ++ ("\n" ++ error))))
          )
      else readFile output

-- Keep temporary directories on the destination filesystem. Each allocation
-- has a new owner identity: a child surviving a killed lock owner cannot write
-- into staging that a later owner publishes. Preserve whitespace in paths.
temporaryDirectory :: String -> String -> IO String
temporaryDirectory scratch prefix = O.temporaryDirectory scratch prefix

-- pkg-config uses shell-style quoting in its output; decode words without
-- executing them. In particular, escaped spaces remain in one argv entry.
flags :: String -> [String]
flags text = flagsAt text 0 0 False "" []

flagsAt :: String -> Int -> Int -> Bool -> String -> [String] -> [String]
flagsAt text i quote escaped word acc =
  if (i >= stringLength text)
    then
      if ((quote /= 0) || escaped)
        then panic "invalid pkg-config quoting"
        else S.reverse (if eqString word "" then acc else word : acc)
    else
      let c = stringCodeAt text i
       in if escaped
            then flagsAt text (i + 1) quote False (word ++ O.char text i) acc
            else
              if ((c == 92) && (quote /= 39))
                then flagsAt text (i + 1) quote True word acc
                else
                  if (quote /= 0)
                    then
                      if (c == quote)
                        then flagsAt text (i + 1) 0 False word acc
                        else flagsAt text (i + 1) quote False (word ++ O.char text i) acc
                    else
                      if ((c == 34) || (c == 39))
                        then flagsAt text (i + 1) c False word acc
                        else
                          if J.space c
                            then
                              flagsAt
                                text
                                (i + 1)
                                0
                                False
                                ""
                                (if eqString word "" then acc else word : acc)
                            else flagsAt text (i + 1) 0 False (word ++ O.char text i) acc

libraryFiles :: [String] -> IO [String]
libraryFiles flags =
  do
    let dirs = S.map (O.drop 2) (S.filter (O.starts "-L") flags)
    selected <-
      S.mapM
        ( \flag ->
            do
              present <- fileExists flag
              if present
                then do
                  path <- canonicalPath flag
                  ioReturn [path]
                else
                  if O.starts "-l" flag
                    then do
                      candidates <-
                        S.mapM
                          ( \dir ->
                              S.mapM
                                ( \suffix ->
                                    do
                                      let path = (dir ++ ("/lib" ++ (O.drop 2 flag ++ suffix)))
                                      yes <- fileExists path
                                      if yes
                                        then do
                                          actual <- canonicalPath path
                                          ioReturn (Just actual)
                                        else ioReturn Nothing
                                )
                                [".dylib", ".so", ".dll.a", ".a"]
                          )
                          dirs
                      ioReturn (S.take 1 (S.mapMaybe S.id (S.concat candidates)))
                    else ioReturn []
        )
        flags
    ioReturn (S.concat selected)

flagIdentity :: [String] -> IO J.Json
flagIdentity flags =
  do
    libraries <- libraryFiles flags
    hashes <- hashFiles libraries
    let includes = S.map (O.drop 2) (S.filter (O.starts "-I") flags)
    trees <- S.mapM O.files includes
    headers <- hashFiles (S.filter (O.ends ".h") (S.concat trees))
    ioReturn
      ( info
          [("flags", J.stringArray flags), ("libraries", hashes), ("headers", headers)]
      )

-- Native PGO is an explicit construction option for one root executable.
-- It never changes the source compiler identity or any other target's flags.
pgoConfiguration :: M.PackageGraph -> J.Json -> IO J.Json
pgoConfiguration graph options =
  do
    let generate = J.has "pgo-generate" options
    let use = J.has "pgo-use" options
    let selected = J.has "pgo-target" options
    O.require
      (S.not (generate && (use || selected)) && (if use then selected else S.not selected))
      "use either --pgo-generate TARGET or --pgo-target TARGET --pgo-use FILE"
    if S.not (generate || use)
      then ioReturn J.empty
      else do
        let name = J.getText (if generate then "pgo-generate" else "pgo-target") "" options
        O.require
          (J.has name (J.getObject "executables" (M.packageData (M.rootPackage graph))))
          "PGO target must name a root executable"
        let entry =
              obj2 "target" (J.str name) "mode" (J.str (if generate then "generate" else "use"))
        if generate
          then ioReturn entry
          else do
            path <- canonicalPath (J.getText "pgo-use" "" options)
            hash <- fileDigest path
            ioReturn
              (J.set "profile" (obj2 "path" (J.str path) "sha256" (J.str hash)) entry)

pgoForTarget :: Builder -> M.Package -> String -> J.Json
pgoForTarget b p name =
  let profile = J.getObject "native-pgo" (config b)
   in if ( eqString (M.packagePath p) (M.packagePath (M.rootPackage (graph b)))
             && eqString name (J.getText "target" "" profile)
         )
        then profile
        else J.empty

pgoFlags :: J.Json -> [String]
pgoFlags profile =
  let matchValueShared1 = J.getText "mode" "" profile
   in if MLF.Primitive.eqString matchValueShared1 ""
        then []
        else
          if MLF.Primitive.eqString matchValueShared1 "generate"
            then ["-fprofile-generate"]
            else
              if MLF.Primitive.eqString matchValueShared1 "use"
                then
                  ("-fprofile-use=" ++ J.getText "path" "" (J.get "profile" profile))
                    : O.words
                      "-Werror=profile-instr-unprofiled -Werror=profile-instr-out-of-date -Werror=backend-plugin"
                else panic "invalid native PGO mode"

pgoInputs :: J.Json -> J.Json -> J.Json
pgoInputs profile inputs =
  if S.null (J.items profile) then inputs else J.set "native-pgo" profile inputs

verifyPgo :: J.Json -> IO ()
verifyPgo profile =
  if eqString (J.getText "mode" "" profile) "use"
    then do
      let input = J.get "profile" profile
      actual <- fileDigest (J.getText "path" "" input)
      O.require
        (eqString actual (J.getText "sha256" "" input))
        "native PGO profile changed during build/test"
    else ioReturn ()

-- A backend override names the identity in the crate specification, not a
-- scheduler job or a transient cache path. Keep it local to the producer.
supportedBackend value = S.elem eqString value ["llvm", Codegen.objectBackend]

chooseBackend options value = do
  O.require (supportedBackend value) ("unknown backend: " ++ value)
  O.require (S.not (J.has "backend" options)) "duplicate --backend"
  ioReturn (J.set "backend" (J.str value) options)

overrideBackend options argument = case O.split 61 argument of
  [identity, value] -> do
    let current = J.getObject "backend-crates" options
    O.require (S.not (eqString identity "") && supportedBackend value) "expected --backend-crate CRATE=llvm|mlf-ncg"
    O.require (S.not (J.has identity current)) ("duplicate backend override: " ++ identity)
    ioReturn (J.set "backend-crates" (J.set identity (J.str value) current) options)
  _ -> O.fatal "expected --backend-crate CRATE=llvm|mlf-ncg"

explicitBackend options = J.has "backend" options || J.has "backend-crates" options

directBackend options =
  J.equal (J.get "backend" options) (J.str Codegen.objectBackend)
    || S.any (\(_, value) -> J.equal value (J.str Codegen.objectBackend)) (J.items (J.getObject "backend-crates" options))

crateBackend b identity =
  let options = config b
   in J.getText identity (J.getText "backend" "llvm" options) (J.getObject "backend-crates" options)

directCrate b identity = eqString (crateBackend b identity) Codegen.objectBackend

validateBackend options = do
  let valid = case J.getObject "backend-crates" options of
        J.Object entries ->
          S.all
            (\(name, value) -> S.not (eqString name "") && (case value of J.String text -> supportedBackend text; _ -> False))
            entries
        _ -> False
  O.require (valid && supportedBackend (J.getText "backend" "llvm" options)) "invalid code generation backend"
  O.require (S.not (explicitBackend options && J.has "ncg" options)) "--backend and --backend-crate conflict with --ncg"
  O.require (S.not (installedMode options) || S.null (J.items (J.getObject "backend-crates" options)))
    "installed linking uses one backend"
  O.require
    (S.not (directBackend options && S.any (\key -> J.has key options) ["pgo-use", "pgo-target", "pgo-generate"]))
    "mlf-ncg does not support LLVM PGO"

backendIdentity options identity =
  if explicitBackend options
    then
      let selected = J.set "backend" (J.getOr "backend" (J.str "llvm") options) identity
       in if J.has "backend-crates" options then J.set "backend-crates" (J.get "backend-crates" options) selected else selected
    else identity

create :: M.PackageGraph -> J.Json -> String -> IO Builder
create = createFor Nothing

-- Selection is independent of the dispatch route. Only a resolved,
-- explicit source build may opt in. Old plans, released providers,
-- implicit choices and profiled targets retain ordinary selection.
selectModuleArtifacts b requested native = case requested of
  Nothing -> ""
  Just (strategy,names) ->
    let g = graph b
        mode = J.getText "link-mode" "" strategy
        accepts name = S.null (J.items (pgoForTarget b (M.rootPackage g) name))
     in if modulePreview && eqString (J.getText "crate-layout" "multi" strategy) "multi" &&
           (eqString mode "ir" || (native && eqString mode "native")) &&
           S.all accepts names && S.not (S.any M.isRelease (M.packages g))
          then mode else ""

scheduledModules b link =
  modulePreview && S.elem eqString link ["ir","native"] &&
    eqString link (J.getText "scheduled-artifacts" "" (tools b)) &&
    (eqString link "ir" || factoryTarget b) && S.not (S.any M.isRelease (M.packages (graph b)))

createFor :: Maybe (J.Json,[String]) -> M.PackageGraph -> J.Json -> String -> IO Builder
createFor requested g options buildDirectory =
  do
    if S.any M.isModuleRelease (M.packages g) then unsetEnv "MLF_CHECKED_STORE" else ioReturn ()
    validateBackend options
    let direct = directBackend options
    profile <- pgoConfiguration g options
    let requestedCache = J.getText "cache-dir" (buildDirectory ++ "/cache") options
    O.mkdir requestedCache
    cache <- canonicalPath requestedCache
    O.mkdir (cache ++ "/.locks")
    O.mkdir (buildDirectory ++ "/commands")
    comp <- tool (J.getText "compiler" "emlf" options)
    help <- raw buildDirectory [J.getText "path" "" comp, "--help"]
    let capabilities = O.words help
        supports option = S.elem eqString option capabilities
        fusedCodegen = supports "--codegen-cache"
        nativeCrates = supports "--link-mode" && supports "--native-request"
    O.require
      (supports "crate-build-v1" && supports "--query-report")
      "package builds require crate-build-v1 with --query-report"
    implementation <- raw buildDirectory [J.getText "path" "" comp, "--implementation-identity"]
    cc <- tool (J.getText "clang" "clang" options)
    pkg <- tool (J.getText "pkg-config" "pkg-config" options)
    manager <- getExecutablePath
    managerHash <- fileDigest manager
    system <- raw buildDirectory ["/usr/bin/uname", "-s"]
    machine <- raw buildDirectory ["/usr/bin/uname", "-m"]
    let directTarget = if direct then Target.hostTarget (O.trim system) (O.trim machine) else Nothing
    if direct
      then case directTarget of
        Nothing -> O.fatal Target.unsupportedHostMessage
        Just selected -> do
          O.require
            (supports (Target.targetCapability selected) && nativeCrates && fusedCodegen)
            ("compiler lacks direct " ++ Target.targetDescription selected ++ " object support")
          O.require (S.null (J.items profile)) "mlf-ncg does not support LLVM PGO"
      else ioReturn ()
    version <- raw buildDirectory [J.getText "path" "" cc, "--version"]
    windows <- O.isWindows
    helper <-
      if windows
        then do
          path <- O.windowsHost
          tool path
        else ioReturn J.empty
    prefix <- if windows then O.nativePrefix else ioReturn ""
    dlls <-
      if windows
        then
          hashFiles
            ( S.map
                (\name -> (prefix ++ ("/bin/" ++ name)))
                (O.words "libgmp-10.dll libwinpthread-1.dll libpkgconf-8.dll")
            )
        else ioReturn J.empty
    gmpText <-
      raw buildDirectory (J.getText "path" "" pkg : O.words "--cflags --libs gmp")
    gmp <- flagIdentity (flags gmpText)
    runtimeText <-
      if J.has "runtime" options
        then ioReturn (J.getText "runtime" "" options)
        else raw buildDirectory [J.getText "path" "" comp, "--llvm-runtime"]
    runtime <- canonicalPath (O.trim runtimeText)
    runtimeFiles <- O.entries (O.parent runtime)
    runtimeHashes <-
      hashFiles
        ( S.map
            (O.join (O.parent runtime))
            (S.filter (\n -> (O.ends ".c" n || O.ends ".h" n)) runtimeFiles)
        )
    env <-
      S.mapM
        ( \key ->
            do
              value <- getEnv key
              ioReturn (key, J.str value)
        )
        (O.words "SDKROOT MACOSX_DEPLOYMENT_TARGET CPATH C_INCLUDE_PATH LIBRARY_PATH")
    snapshot <- M.snapshot g
    -- NCG is an explicit alternative for MLF IR only. The C runtime, layout
    -- probe and final link still use the configured Clang driver.
    ncg <-
      if J.has "ncg" options
        then do
          O.require (S.maybe False (Target.eqTarget Target.TargetDarwinArm64) (Target.hostTarget (O.trim system) (O.trim machine))) "--ncg requires Darwin arm64"
          O.require (S.null (J.items profile)) "--ncg does not support LLVM PGO"
          tool (J.getText "ncg" "" options)
        else ioReturn J.empty
    let baseIdentity = if J.has "ncg" options then J.set "ncg" ncg defaultIdentity else backendIdentity options defaultIdentity
        defaultIdentity =
          info
            [("compiler", comp), ("clang", cc), ("pkg-config", pkg), ("manager", obj2 "path" (J.str manager) "sha256" (J.str managerHash)), ("system", J.str (O.trim system)), ("machine", J.str (O.trim machine)), ("native_environment", J.Object env), ("runtime", runtimeHashes), ("runtime-path", J.str runtime), ("gmp", gmp)]
    let irFlags =
          if (windows && S.any (O.starts "clang version 14.") (O.lines version))
            then O.words "-mllvm -opaque-pointers"
            else
              S.concatMap
                ( \line -> case O.words line of
                    ["Target:", triple] -> O.nativeTargetFlags triple
                    _ -> []
                )
                (O.lines version)
    let identity =
          J.set
            "compiler-unified-build"
            (J.Boolean True)
            ( J.set
                "implementation-identity"
                (J.str (O.trim implementation))
                ( J.set
                    "compiler-unified-dag-session"
                    (J.Boolean (supports "unified-dag-session-v1"))
                    ( J.set
                        "compiler-retained-library"
                        (J.Boolean (supports "retained-native-library-v1"))
                        ( J.set
                            "compiler-fused-codegen"
                            (J.Boolean fusedCodegen)
                            ( J.set
                                "compiler-query-report"
                                (J.Boolean True)
                                ( J.set
                                    "ir-flags"
                                    (J.stringArray irFlags)
                                    ( if windows
                                        then
                                          J.set
                                            "windows"
                                            ( info
                                                [("helper", helper), ("prefix", J.str prefix), ("dlls", dlls)]
                                            )
                                            baseIdentity
                                        else baseIdentity
                                    )
                                )
                            )
                        )
                    )
                )
            )
    let baseBuilder =
          Builder
            g
            ( J.set
                "build-directory"
                (J.str buildDirectory)
                (J.set "cache-dir" (J.str cache) (J.set "native-pgo" profile options))
            )
            buildDirectory
            identity
            snapshot
    let emptyC = buildDirectory ++ "/native-target.c"
        output = buildDirectory ++ (if direct then "/native-target.txt" else "/native-target.ll")
        probeFlags = S.filter (\flag -> S.not (eqString flag "-c")) (llvmObjectFlags baseBuilder J.empty)
        probeCommand =
          J.getText "path" "" cc : S.append probeFlags ["-S", "-emit-llvm", "-x", "c", emptyC, "-o", "-"]
    nativeTarget <-
      if S.not nativeCrates
        then ioReturn (Left "compiler lacks native crate support")
        else do
          writeFile emptyC ""
          code <-
            O.exec
              ""
              probeCommand
              ""
              output
              (buildDirectory ++ "/native-target.err")
              1800
          if code /= 0
            then ioReturn (Left "Clang did not supply a native target layout")
            else do
              probe <- readFile output
              ioReturn (Native.targetConfig identity (irCompilerFlags baseBuilder J.empty) J.empty probe)
    if J.has "ncg" options || direct
      then case nativeTarget of
        Left message -> O.fatal message
        Right target ->
          let triple = J.getText "target_triple" "" target
              layout = J.getText "data_layout" "" target
           in case directTarget of
                Just expected ->
                  O.require
                    (Target.matchesTargetTriple expected triple && O.starts (Target.targetDataLayoutPrefix expected) layout)
                    ("mlf-ncg requires the " ++ Target.targetDescription expected ++ " target")
                Nothing ->
                  O.require
                    (Target.matchesTargetTriple Target.TargetDarwinArm64 triple)
                    "--ncg requires the macOS arm64 target"
      else ioReturn ()
    let available = S.either (\_ -> False) (\_ -> True) nativeTarget
        candidate = selectModuleArtifacts baseBuilder requested (nativeCrates && available)
    -- The short help lists generic DAG and codegen capabilities. Only
    -- the tools listing identifies the module writer and installed reader.
    enabled <- if eqString candidate "" || S.not (supports "tools") then ioReturn False else do
      result <- O.catchAnyFatal (raw buildDirectory [J.getText "path" "" comp,"--help","tools"])
      case result of
        Left _ -> ioReturn False
        Right listing -> ioReturn (S.all (\word -> S.elem eqString word (O.words listing)) ["checked-modules","--installed"])
    let mode = if enabled then candidate else ""
        resolved = if eqString mode "" then identity else J.set "scheduled-artifacts" (J.str mode) identity
        toolchain = case nativeTarget of
          Left reason -> J.set "native-crate-unavailable" (J.str reason) resolved
          Right target ->
            let factories = installedMode options || eqString mode "native"
                selected = if factories then J.set "export_abi" (J.str NativeCrate.isolatedABI) target else target
             in J.set "native-crate-target" selected resolved
    rSlot <- stToIO (newSTArray 1 (ReportBuffer False Nothing))
    cSlot <- stToIO (newSTArray 1 Nothing)
    aSlot <- stToIO (newSTArray 1 emptySessionAnchors)
    pSlot <- stToIO (newSTArray 1 (M.packagePreparedSources g))
    prelude <- Artifact.newPlanPrelude
    let siblingLibs = O.join (O.parent (O.parent (J.getText "path" "" (J.get "compiler" toolchain)))) "lib/mlf-runtime"
    pinned <- fileExists (O.join siblingLibs RuntimeLibs.manifestName)
    let b = ActiveBuilder g (config baseBuilder) buildDirectory toolchain snapshot rSlot cSlot Nothing aSlot pinned (prelude,freshSource) pSlot
    J.write
      (reportPath b)
      ( J.set
          "cache_directory"
          (J.str cache)
          ( info
              [("format", J.num 1), ("complete", J.Boolean False), ("implementation", J.str "MLF"), ("packages", snapshot), ("toolchain", toolchain), ("commands", J.Array []), ("builds", J.Array []), ("tests", J.Array [])]
          )
      )
    if direct
      then do
        cwd <- canonicalPath "."
        record
          b
          "probes"
          ( info
              [("argv", J.stringArray probeCommand), ("cwd", J.str cwd), ("exit_code", J.num 0), ("stdout", J.str output), ("stderr", J.str (buildDirectory ++ "/native-target.err"))]
          )
      else ioReturn ()
    ioReturn b

-- Workers inherit the coordinator's resolved graph and input snapshot. Each
-- action gets its own report, command numbering and fingerprint scratch files.
-- Only the coordinator merges these reports or publishes executable names.
initialWorkerReport :: J.Json
initialWorkerReport =
  info
    [("complete", J.Boolean False), ("commands", J.Array []), ("builds", J.Array [])]

isolate :: Builder -> String -> IO Builder
isolate b path =
  do
    O.mkdir (path ++ "/commands")
    rSlot <- stToIO (newSTArray 1 (ReportBuffer False Nothing))
    cSlot <- stToIO (newSTArray 1 Nothing)
    aSlot <- stToIO (newSTArray 1 emptySessionAnchors)
    pSlot <- stToIO (newSTArray 1 (M.packagePreparedSources (graph b)))
    pinned <- hasSiblingRuntimeLibs b
    prelude <- ensurePreludes b
    let worker = ActiveBuilder (graph b) (config b) path (tools b) (initial b) rSlot cSlot Nothing aSlot pinned prelude pSlot
    J.write (reportPath worker) initialWorkerReport
    ioReturn worker

isolateBuffered :: Builder -> String -> IO Builder
isolateBuffered b path =
  do
    rSlot <- stToIO (newSTArray 1 (ReportBuffer True (Just initialWorkerReport)))
    cSlot <- stToIO (newSTArray 1 (Just emptyScheduleCache))
    aSlot <- stToIO (newSTArray 1 emptySessionAnchors)
    pSlot <- stToIO (newSTArray 1 (M.packagePreparedSources (graph b)))
    pinned <- hasSiblingRuntimeLibs b
    prelude <- ensurePreludes b
    ioReturn (ActiveBuilder (graph b) (config b) path (tools b) (initial b) rSlot cSlot Nothing aSlot pinned prelude pSlot)

isolateWithCache :: Builder -> String -> IO Builder
isolateWithCache b path =
  do
    rSlot <- stToIO (newSTArray 1 (ReportBuffer True (Just initialWorkerReport)))
    cSlot <-
      case cacheSlot b of
        Just shared -> ioReturn shared
        Nothing -> stToIO (newSTArray 1 (Just emptyScheduleCache))
    aSlot <- stToIO (newSTArray 1 emptySessionAnchors)
    pSlot <-
      case preparedSlot b of
        Just shared -> ioReturn shared
        Nothing -> stToIO (newSTArray 1 (M.packagePreparedSources (graph b)))
    pinned <- hasSiblingRuntimeLibs b
    prelude <- ensurePreludes b
    ioReturn (ActiveBuilder (graph b) (config b) path (tools b) (initial b) rSlot cSlot (compilerHook b) aSlot pinned prelude pSlot)

reportKeys :: [String]
reportKeys =
  O.words "commands builds crates module_checks library_reuse releases codegen object_producers native_inputs runtime_header_bindings dependency_modes tests pending-publications"

mergeReport :: Builder -> J.Json -> IO ()
mergeReport b saved =
  S.mapM_
    (\key -> S.mapM_ (record b key) (J.values (J.getOr key (J.Array []) saved)))
    reportKeys

mergeReports :: Builder -> [Builder] -> IO ()
mergeReports b workers =
  withBufferedReport
    b
    ( S.mapM_
        ( \worker ->
            do
              saved <- readReport worker
              mergeReport b saved
        )
        workers
    )

artifactPath :: J.Json -> String
artifactPath result = J.getText "artifact" "" result

-- Released roots keep their canonical installed paths so a directly selected
-- release and another release's bundled copy share one compiler identity.
importPath :: J.Json -> String
importPath result = J.getText "import_artifact" (artifactPath result) result

data CommandSpec
  = CommandSpec String [String] String String String

data CommandOutcome
  = CommandOutcome Int

-- Cooperative trampoline for build actions. Serial execution runs it directly
-- with blocking OS locks and O.exec; the in-process concurrent scheduler runs
-- the exact same action steps with local lock coalescing, non-blocking OS
-- locks, and supervised MLF-PROCESS-1 child processes.
data BuildStep a
  = StepDone a
  | StepIO (IO (BuildStep a))
  | StepLock String String (IO (BuildStep a))
  | StepUnlock String (IO (BuildStep a))
  | StepPushCleanup String (IO (BuildStep a))
  | StepPopCleanup String (IO (BuildStep a))
  | StepCommand CommandSpec (CommandOutcome -> IO (BuildStep a))

bindStep :: forall a b. BuildStep a -> (a -> IO (BuildStep b)) -> BuildStep b
bindStep step cont =
  case step of
    StepDone value -> StepIO (cont value)
    StepIO action ->
      StepIO (ioBind action (\next -> ioReturn (bindStep next cont)))
    StepLock lockPath cacheDest action ->
      StepLock lockPath cacheDest (ioBind action (\next -> ioReturn (bindStep next cont)))
    StepUnlock lockPath action ->
      StepUnlock lockPath (ioBind action (\next -> ioReturn (bindStep next cont)))
    StepPushCleanup dir action ->
      StepPushCleanup dir (ioBind action (\next -> ioReturn (bindStep next cont)))
    StepPopCleanup dir action ->
      StepPopCleanup dir (ioBind action (\next -> ioReturn (bindStep next cont)))
    StepCommand spec onDone ->
      StepCommand spec (\reply -> ioBind (onDone reply) (\next -> ioReturn (bindStep next cont)))

cleanupDirsSerial :: Builder -> [String] -> IO ()
cleanupDirsSerial b dirs =
  case dirs of
    [] -> ioReturn ()
    dir : rest -> do
      evictCachePrefix b dir
      present <- directoryExists dir
      if present then O.remove dir else ioReturn ()
      cleanupDirsSerial b rest

releaseLocksSerial :: [(String, Int)] -> IO ()
releaseLocksSerial locks =
  case locks of
    [] -> ioReturn ()
    (_, fd) : rest -> do
      releaseFileLock fd
      releaseLocksSerial rest

popLockEntry :: String -> [(String, Int)] -> Maybe (Int, [(String, Int)])
popLockEntry wanted locks =
  case locks of
    [] -> Nothing
    entry@(path, fd) : rest ->
      if eqString path wanted
        then Just (fd, rest)
        else case popLockEntry wanted rest of
          Nothing -> Nothing
          Just (found, remaining) -> Just (found, entry : remaining)

failStepCleanup :: forall a. Builder -> [(String, Int)] -> [String] -> O.CaughtError -> IO a
failStepCleanup b locks dirs err = do
  _ <- O.catchAnyFatal (cleanupDirsSerial b dirs)
  _ <- O.catchAnyFatal (releaseLocksSerial locks)
  case err of
    O.FatalError message -> O.fatal message
    O.RawIOError ioErr -> ioError ioErr

runBuildStepSerialLoop :: forall a. Builder -> [(String, Int)] -> [String] -> BuildStep a -> IO a
runBuildStepSerialLoop b locks dirs step =
  case step of
    StepDone value -> ioReturn value
    StepIO action -> do
      outcome <- O.catchAnyFatal action
      case outcome of
        Right next -> runBuildStepSerialLoop b locks dirs next
        Left err -> failStepCleanup b locks dirs err
    StepLock lockPath cacheDest next -> do
      lockOutcome <- O.catchAnyFatal (acquireFileLock lockPath)
      case lockOutcome of
        Left err -> failStepCleanup b locks dirs err
        Right fd -> do
          let held = (lockPath, fd) : locks
          evictOutcome <-
            O.catchAnyFatal
              (if eqString cacheDest "" then ioReturn () else evictCachePrefix b cacheDest)
          case evictOutcome of
            Left err -> failStepCleanup b held dirs err
            Right () -> do
              nextOutcome <- O.catchAnyFatal next
              case nextOutcome of
                Right nextStep -> runBuildStepSerialLoop b held dirs nextStep
                Left err -> failStepCleanup b held dirs err
    StepUnlock lockPath next ->
      case popLockEntry lockPath locks of
        Nothing -> failStepCleanup b locks dirs (O.FatalError ("unbalanced cache lock release: " ++ lockPath))
        Just (fd, restLocks) -> do
          relOutcome <- O.catchAnyFatal (releaseFileLock fd)
          case relOutcome of
            Left err -> failStepCleanup b restLocks dirs err
            Right () -> do
              nextOutcome <- O.catchAnyFatal next
              case nextOutcome of
                Right nextStep -> runBuildStepSerialLoop b restLocks dirs nextStep
                Left err -> failStepCleanup b restLocks dirs err
    StepPushCleanup dir next -> do
      let nextDirs = dir : dirs
      nextOutcome <- O.catchAnyFatal next
      case nextOutcome of
        Right nextStep -> runBuildStepSerialLoop b locks nextDirs nextStep
        Left err -> failStepCleanup b locks nextDirs err
    StepPopCleanup dir next -> do
      let remaining = S.filter (\d -> S.not (eqString d dir)) dirs
      nextOutcome <- O.catchAnyFatal next
      case nextOutcome of
        Right nextStep -> runBuildStepSerialLoop b locks remaining nextStep
        Left err -> failStepCleanup b locks remaining err
    StepCommand (CommandSpec cwd argv input output errors) onDone -> do
      execOutcome <-
        O.catchAnyFatal
          (O.exec cwd argv input output errors (readInt (J.getText "timeout" "1800" (config b))))
      case execOutcome of
        Left err -> failStepCleanup b locks dirs err
        Right code -> do
          nextOutcome <- O.catchAnyFatal (onDone (CommandOutcome code))
          case nextOutcome of
            Right nextStep -> runBuildStepSerialLoop b locks dirs nextStep
            Left err -> failStepCleanup b locks dirs err

runBuildStepSerial :: forall a. Builder -> BuildStep a -> IO a
runBuildStepSerial b step = runBuildStepSerialLoop b [] [] step

hasSiblingRuntimeLibs :: Builder -> IO Bool
hasSiblingRuntimeLibs b =
  case pinnedSiblingRuntimeLibs b of
    Just pinned -> ioReturn pinned
    Nothing ->
      let compPath =
            if J.has "compiler" (tools b)
              then J.getText "path" "" (J.get "compiler" (tools b))
              else ""
       in if eqString compPath ""
            then ioReturn False
            else
              let siblingLibs = O.join (O.parent (O.parent compPath)) "lib/mlf-runtime"
               in fileExists (O.join siblingLibs RuntimeLibs.manifestName)

hasRuntimeLibsActive :: Builder -> IO Bool
hasRuntimeLibsActive b =
  let requestedLibs = J.getText "runtime-libs" "" (config b)
   in if S.not (eqString requestedLibs "")
        then ioReturn True
        else hasSiblingRuntimeLibs b

captureStep :: Builder -> String -> [String] -> String -> String -> BuildStep String
captureStep b cwd argv input output =
  StepIO
    ( do
        O.mkdir (directory b ++ "/commands")
        report <- readReport b
        let stem =
              (directory b ++ ("/commands/" ++ showInt (S.length (J.values (J.get "commands" report)))))
        let result = if eqString output "" then (stem ++ ".stdout") else output
        let errors = (stem ++ ".stderr")
        ioReturn
          ( StepCommand
              (CommandSpec cwd argv input result errors)
              ( \(CommandOutcome code) -> do
                  recordedStdout <-
                    if (code /= 0) && S.not (eqString output "")
                      then do
                        let saved = (stem ++ ".stdout")
                        present <- fileExists result
                        if present then O.copy result saved else writeFile saved ""
                        ioReturn saved
                      else ioReturn result
                  record
                    b
                    "commands"
                    ( info
                        [("argv", J.stringArray argv), ("cwd", J.str cwd), ("exit_code", J.num code), ("stdout", J.str recordedStdout), ("stderr", J.str errors)]
                    )
                  if (code /= 0)
                    then do
                      flushReport b
                      errText <- O.readOptional errors
                      O.fatal
                        ( "command failed ("
                            ++ (showInt code ++ ("): " ++ (S.intercalate " " argv ++ ("\n" ++ errText))))
                        )
                    else do
                      text <- if eqString output "" then readFile result else ioReturn ""
                      ioReturn (StepDone text)
              )
          )
    )

capture :: Builder -> String -> [String] -> String -> String -> IO String
capture b cwd argv input output =
  runBuildStepSerial b (captureStep b cwd argv input output)

runCompilerCommandStep :: Builder -> String -> [String] -> String -> BuildStep ()
runCompilerCommandStep b cwd args output =
  case compilerHook b of
    Nothing ->
      bindStep (captureStep b cwd (compiler b : args) "" output) (\_ -> ioReturn (StepDone ()))
    Just (CompilerHook _ run _) ->
      StepIO
        ( do
            let argv = compiler b : args
            outcome <- run cwd args output
            case outcome of
              Right () -> do
                record
                  b
                  "commands"
                  ( J.set
                      "in_session"
                      (J.Boolean True)
                      ( info
                          [("argv", J.stringArray argv), ("cwd", J.str cwd), ("exit_code", J.num 0), ("stdout", J.str output), ("stderr", J.str "")]
                      )
                  )
                ioReturn (StepDone ())
              Left message -> do
                O.mkdir (directory b ++ "/commands")
                report <- readReport b
                let stem =
                      ( directory b
                          ++ ("/commands/" ++ showInt (S.length (J.values (J.get "commands" report))))
                      )
                    savedStdout = (stem ++ ".stdout")
                    errors = (stem ++ ".stderr")
                writeFile savedStdout ""
                writeFile errors (message ++ "\n")
                record
                  b
                  "commands"
                  ( J.set
                      "in_session"
                      (J.Boolean True)
                      ( info
                          [("argv", J.stringArray argv), ("cwd", J.str cwd), ("exit_code", J.num 1), ("stdout", J.str savedStdout), ("stderr", J.str errors)]
                      )
                  )
                flushReport b
                O.fatal ("command failed (1): " ++ (S.intercalate " " argv ++ ("\n" ++ message)))
        )

runCompilerCommand :: Builder -> String -> [String] -> String -> IO ()
runCompilerCommand b cwd args output =
  runBuildStepSerial b (runCompilerCommandStep b cwd args output)

notifyPublishedCrate :: Builder -> String -> IO ()
notifyPublishedCrate b metadataPath =
  case compilerHook b of
    Nothing -> ioReturn ()
    Just (CompilerHook _ _ register) -> register metadataPath

stackFlags :: Builder -> [String]
stackFlags b =
  if eqString (J.getText "system" "" (tools b)) "Darwin"
    then ["-Wl,-stack_size,0x10000000"]
    else
      if eqString (J.getText "system" "" (tools b)) "Windows"
        then ["-Wl,--stack,268435456"]
        else []

-- COFF timestamps are not semantic inputs. Keep separately rebuilt objects
-- byte-identical so content-addressed linking can reuse their actual bytes.
objectFlags :: Builder -> [String]
objectFlags b =
  if J.has "windows" (tools b) then ["-mno-incremental-linker-compatible"] else []

executable b path =
  if eqString (J.getText "system" "" (tools b)) "Windows" then (path ++ ".exe") else path

windowsFiles b =
  if J.has "windows" (tools b)
    then O.words "libgmp-10.dll libwinpthread-1.dll mlf-host.exe"
    else []

copyWindowsFiles b destination =
  do
    let prefix = J.getText "prefix" "" (J.get "windows" (tools b))
    S.mapM_
      ( \name ->
          do
            source <-
              if eqString name "mlf-host.exe"
                then O.windowsHost
                else ioReturn (prefix ++ ("/bin/" ++ name))
            O.copy source (destination ++ ("/" ++ name))
      )
      (windowsFiles b)

fingerprint :: Builder -> J.Json -> IO String
fingerprint _ value =
  let payload =
        ( J.render
            ( obj2
                "semantic-schema"
                (J.str (Lexer.frontendSemanticVersion ++ ("/" ++ Lexer.builtinInterfaceVersion)))
                "value"
                value
            )
            ++ "\n"
        )
   in ioBind (byteArrayFromString payload) byteArrayDigest

validFilesWith :: (String -> IO (Maybe String)) -> String -> J.Json -> IO Bool
validFilesWith digest destination saved =
  do
    checks <-
      S.mapM
        ( \entry ->
            do
              let path = S.fst entry
              case S.snd entry of
                J.String expected ->
                  if ( S.not (validDigest (J.str expected))
                         || ( O.absolute path
                                || (O.drivePath path || S.elem eqString ".." (O.split 47 (O.normalize path)))
                            )
                     )
                    then ioReturn False
                    else do
                      found <- digest (destination ++ ("/" ++ path))
                      case found of
                        Just actual -> ioReturn (eqString actual expected)
                        Nothing -> ioReturn False
                _ -> ioReturn False
        )
        (J.items saved)
    ioReturn (S.not (S.null checks) && S.and checks)

cacheValidWith ::
  (String -> IO (Maybe J.Json)) ->
  (String -> IO (Maybe String)) ->
  String ->
  String ->
  IO Bool
cacheValidWith readStamp digest destination key =
  do
    parsed <- readStamp (destination ++ "/artifact.json")
    case parsed of
      Nothing -> ioReturn False
      Just value ->
        case value of
          J.Object _ ->
            if J.equal (J.get "key" value) (J.str key)
              then case J.get "files" value of
                J.Object _ -> validFilesWith digest destination (J.get "files" value)
                _ -> ioReturn False
              else ioReturn False
          _ -> ioReturn False

cacheValid :: String -> String -> IO Bool
cacheValid =
  cacheValidWith
    readProofJson
    ( \path ->
        do
          present <- fileExists path
          if present
            then do
              actual <- fileDigest path
              ioReturn (Just actual)
            else ioReturn Nothing
    )

cachedCacheValid :: Builder -> String -> String -> IO Bool
cachedCacheValid b = cacheValidWith (cachedReadJsonMaybe b) (cachedFileDigestMaybe b)

cached :: Builder -> String -> J.Json -> (String -> IO ()) -> IO String
cached b kind inputs action = cachedChecked b kind inputs (\_ -> ioReturn True) action

cachedChecked ::
  Builder ->
  String ->
  J.Json ->
  (String -> IO Bool) ->
  (String -> IO ()) ->
  IO String
cachedChecked b kind inputs validate action =
  do
    result <- cachedCheckedResult b kind inputs validate action
    ioReturn (artifactPath result)

cachedResult :: Builder -> String -> J.Json -> (String -> IO ()) -> IO J.Json
cachedResult b kind inputs action =
  cachedCheckedResult b kind inputs (\_ -> ioReturn True) action

cachedResultStep :: Builder -> String -> J.Json -> (String -> BuildStep ()) -> BuildStep J.Json
cachedResultStep b kind inputs action =
  cachedCheckedResultStep b kind inputs (\_ -> ioReturn True) action

cachedCheckedResultStep ::
  Builder ->
  String ->
  J.Json ->
  (String -> IO Bool) ->
  (String -> BuildStep ()) ->
  BuildStep J.Json
cachedCheckedResultStep b kind inputs validate action =
  cachedCheckedResultUsingStep False (ioReturn ()) (checkActionHit b inputs validate) b kind inputs validate (\_ -> action)

cachedCheckedResultStrictStep ::
  Builder ->
  String ->
  J.Json ->
  IO () ->
  (String -> IO Bool) ->
  (String -> BuildStep ()) ->
  BuildStep J.Json
cachedCheckedResultStrictStep b kind inputs beforeLockCheck validate action =
  cachedCheckedResultUsingStep True beforeLockCheck (checkActionHit b inputs validate) b kind inputs validate (\_ -> action)

cachedCheckedResultUsingStep ::
  Bool ->
  IO () ->
  (String -> String -> IO Bool) ->
  Builder ->
  String ->
  J.Json ->
  (String -> IO Bool) ->
  (String -> String -> BuildStep ()) ->
  BuildStep J.Json
cachedCheckedResultUsingStep reverifyAfterBuild beforeLockCheck checkHit b kind inputs validate action =
  StepIO
    ( do
        key <- fingerprint b (obj2 "kind" (J.str kind) "inputs" inputs)
        let destination = (cacheDirectory b ++ ("/" ++ key))
            lockPath = (cacheDirectory b ++ ("/.locks/" ++ key))
        ioReturn
          ( StepLock
              lockPath
              destination
              (ioReturn (cachedWhileLockedUsingStep reverifyAfterBuild beforeLockCheck checkHit b kind inputs validate (action destination) key destination lockPath))
          )
    )

finishCachedStep :: Builder -> String -> String -> String -> String -> Bool -> BuildStep J.Json
finishCachedStep b kind key destination lockPath reusable =
  StepIO
    ( do
        let row =
              info
                [("kind", J.str kind), ("key", J.str key), ("cached", J.Boolean reusable)]
        stamp <- cachedReadJson b (destination ++ "/artifact.json")
        record b "builds" row
        let doc =
              J.set
                "artifact"
                (J.str destination)
                ( J.set
                    "receipt"
                    (J.str (destination ++ "/artifact.json"))
                    (J.set "files" (J.get "files" stamp) (J.set "builds" (J.Array [row]) row))
                )
        ioReturn (StepUnlock lockPath (ioReturn (StepDone doc)))
    )

cachedWhileLockedStep ::
  Builder ->
  String ->
  J.Json ->
  (String -> IO Bool) ->
  (String -> BuildStep ()) ->
  String ->
  String ->
  String ->
  BuildStep J.Json
cachedWhileLockedStep b kind inputs validate =
  cachedWhileLockedUsingStep False (ioReturn ()) (checkActionHit b inputs validate) b kind inputs validate

checkActionHit b inputs validate key destination = do
  ownValid <- cachedCacheValid b destination key
  matched <-
    if ownValid && directInputsFor b inputs
      then validDirectStamp b inputs destination
      else ioReturn ownValid
  if matched then validate destination else ioReturn False

cachedWhileLockedUsingStep ::
  Bool ->
  IO () ->
  (String -> String -> IO Bool) ->
  Builder ->
  String ->
  J.Json ->
  (String -> IO Bool) ->
  (String -> BuildStep ()) ->
  String ->
  String ->
  String ->
  BuildStep J.Json
cachedWhileLockedUsingStep reverifyAfterBuild beforeLockCheck checkHit b kind inputs validate action key destination lockPath =
  StepIO
    ( do
        if reverifyAfterBuild then evictCachePrefix b destination else ioReturn ()
        beforeLockCheck
        reusable <- checkHit key destination
        if reusable
          then ioReturn (finishCachedStep b kind key destination lockPath True)
          else do
            evictCachePrefix b destination
            putErr ("Building " ++ (kind ++ "\n"))
            work <- temporaryDirectory (directory b) (destination ++ ".work-")
            ioReturn
              ( StepPushCleanup
                  work
                  ( ioReturn
                      ( bindStep
                          (action work)
                          ( \() -> do
                              paths <- O.files work
                              hashes <-
                                S.mapM
                                  ( \path ->
                                      do
                                        hash <- fileDigest path
                                        ioReturn (O.relative work path, J.str hash)
                                  )
                                  paths
                              O.require (S.not (S.null hashes)) (kind ++ " produced no artifacts")
                              let stampDoc =
                                    info
                                      [("key", J.str key), ("inputs", inputs), ("files", J.Object hashes)]
                                  -- Register exactly the stamp we computed, even when a
                                  -- replacement would be internally consistent.
                                  confirm dir = do
                                    stamp <- readProofJson (dir ++ "/artifact.json")
                                    case stamp of
                                      Just value ->
                                        if J.equal stampDoc value then validate dir else ioReturn False
                                      Nothing -> ioReturn False
                              J.write (work ++ "/artifact.json") stampDoc
                              if directInputsFor b inputs
                                then do
                                  confirmed <- validDirectStamp b inputs work
                                  if confirmed
                                    then ioReturn ()
                                    else O.fatal "direct producer report does not match the emitted object"
                                else ioReturn ()
                              if reverifyAfterBuild
                                then do
                                  evictCachePrefix b work
                                  preConfirmed <- confirm work
                                  O.require preConfirmed (kind ++ " failed pre-publication verification")
                                else ioReturn ()
                              let caughtMessage caught =
                                    case caught of
                                      O.FatalError msg -> msg
                                      O.RawIOError err -> textFromChars (ioeGetErrorString err)
                                  rethrowCaught caught =
                                    case caught of
                                      O.FatalError msg -> O.fatal msg
                                      O.RawIOError err -> ioError err
                                  rollbackOrQuarantine maybeTrash failureMsg = do
                                    evictCachePrefix b destination
                                    case maybeTrash of
                                      Just trash -> do
                                        let badPath = trash ++ "/bad"
                                            backupPath = trash ++ "/old"
                                        movedBad <- O.catchAnyFatal (O.move destination badPath)
                                        case movedBad of
                                          Left badErr ->
                                            O.fatal
                                              ( failureMsg
                                                  ++ ( "; failed to quarantine unverified replacement ("
                                                         ++ (caughtMessage badErr ++ ("); previous artifact preserved at " ++ backupPath))
                                                     )
                                              )
                                          Right () -> do
                                            restoredOld <- O.catchAnyFatal (O.move backupPath destination)
                                            case restoredOld of
                                              Right () -> do
                                                _ <- O.catchAnyFatal (O.remove trash)
                                                O.fatal failureMsg
                                              Left restoreErr ->
                                                O.fatal
                                                  ( failureMsg
                                                      ++ ( "; failed to restore previous artifact ("
                                                             ++ (caughtMessage restoreErr ++ ("); previous artifact preserved at " ++ backupPath))
                                                         )
                                                  )
                                      Nothing -> do
                                        quarantineRes <-
                                          O.catchAnyFatal
                                            ( do
                                                qDir <- temporaryDirectory (directory b) (destination ++ ".bad-")
                                                O.move destination (qDir ++ "/bad")
                                                _ <- O.catchAnyFatal (O.remove qDir)
                                                ioReturn ()
                                            )
                                        case quarantineRes of
                                          Right () -> O.fatal failureMsg
                                          Left qErr ->
                                            O.fatal
                                              ( failureMsg
                                                  ++ ("; failed to quarantine unverified replacement (" ++ (caughtMessage qErr ++ ")"))
                                              )
                              -- Under the cache lock, atomically move any existing destination to a
                              -- unique private sibling directory before moving work into place.
                              -- Retain the backup through post-publication verification, restoring
                              -- or quarantining on any failure, and remove the backup only after
                              -- the verification transaction succeeds (P1-A).
                              destDir <- directoryExists destination
                              destFile <- if destDir then ioReturn False else fileExists destination
                              maybeTrash <-
                                if destDir || destFile
                                  then do
                                    trash <- temporaryDirectory (directory b) (destination ++ ".trash-")
                                    movedOld <- O.catchAnyFatal (O.move destination (trash ++ "/old"))
                                    case movedOld of
                                      Left caught -> do
                                        _ <- O.catchAnyFatal (O.remove trash)
                                        rethrowCaught caught
                                      Right () -> do
                                        movedNew <- O.catchAnyFatal (O.move work destination)
                                        case movedNew of
                                          Left caught -> do
                                            restoredOld <- O.catchAnyFatal (O.move (trash ++ "/old") destination)
                                            case restoredOld of
                                              Right () -> do
                                                _ <- O.catchAnyFatal (O.remove trash)
                                                rethrowCaught caught
                                              Left restoreErr ->
                                                let backupPath = trash ++ "/old"
                                                 in O.fatal
                                                      ( "failed to install "
                                                          ++ ( destination
                                                                 ++ ( " ("
                                                                        ++ ( caughtMessage caught
                                                                               ++ ( ") and failed to restore previous artifact ("
                                                                                      ++ ( caughtMessage restoreErr
                                                                                             ++ ("); previous artifact preserved at " ++ backupPath)
                                                                                         )
                                                                                  )
                                                                           )
                                                                    )
                                                             )
                                                      )
                                          Right () -> ioReturn (Just trash)
                                  else do
                                    O.move work destination
                                    ioReturn Nothing
                              evictCachePrefix b work
                              evictCachePrefix b destination
                              if reverifyAfterBuild
                                then do
                                  postOutcome <-
                                    O.catchAnyFatal
                                      ( do
                                          beforeLockCheck
                                          confirm destination
                                      )
                                  case postOutcome of
                                    Right True -> ioReturn ()
                                    Right False ->
                                      rollbackOrQuarantine maybeTrash (kind ++ " failed post-publication verification")
                                    Left caught ->
                                      rollbackOrQuarantine
                                        maybeTrash
                                        (kind ++ (" failed post-publication verification (" ++ (caughtMessage caught ++ ")")))
                                else ioReturn ()
                              case maybeTrash of
                                Just trash -> O.remove trash
                                Nothing -> ioReturn ()
                              seedArtifactCache b destination stampDoc
                              ioReturn
                                ( StepPopCleanup
                                    work
                                    (ioReturn (finishCachedStep b kind key destination lockPath False))
                                )
                          )
                      )
                  )
              )
    )

cachedCheckedResult ::
  Builder ->
  String ->
  J.Json ->
  (String -> IO Bool) ->
  (String -> IO ()) ->
  IO J.Json
cachedCheckedResult b kind inputs validate action =
  runBuildStepSerial
    b
    ( cachedCheckedResultStep
        b
        kind
        inputs
        validate
        (\work -> StepIO (do action work; ioReturn (StepDone ())))
    )

-- The package graph orders crates. Module imports only determine namespaces;
-- declarations inside a crate are resolved and inferred together by the compiler.
pack :: [String] -> String
pack fields =
  S.concatMapString (\value -> (showInt (stringLength value) ++ (":" ++ value))) fields

packPair :: (String, String) -> String
packPair (a, b) = pack [a, b]

directLibraries :: M.Package -> [(String, String)] -> [String]
directLibraries p built =
  S.mapMaybe
    (\name -> S.lookup eqString name built)
    (S.sortBy compareString (M.keys (J.getObject "dependencies" (M.packageData p))))

validCrateClosure :: String -> IO Bool
-- The ordinary artifact stamp already checks our metadata, object and this
-- receipt. Its recursive inputs were independently checked when saved;
-- identical SHA256 bytes can reuse that check without decoding every SCC.
validCrateClosure destination =
  do
    present <- fileExists (destination ++ "/dependency-files.json")
    if S.not present
      then ioReturn False
      else do
        saved <- J.read (destination ++ "/dependency-files.json")
        validDependencyFiles saved

cachedValidCrateClosure :: Builder -> String -> IO Bool
cachedValidCrateClosure b destination =
  case cacheSlot b of
    Nothing -> validCrateClosure destination
    Just slot ->
      do
        active <- stToIO (readSTArray slot 0)
        case active of
          Nothing -> validCrateClosure destination
          Just (ScheduleCache _ _ _ closures _ _ _) ->
            case Map.lookup compareString destination closures of
              Just True -> ioReturn True
              _ ->
                do
                  parsed <- cachedReadJsonMaybe b (destination ++ "/dependency-files.json")
                  case parsed of
                    Nothing -> ioReturn False
                    Just saved ->
                      do
                        ok <- cachedValidDependencyFiles b saved
                        if ok
                          then do
                            after <- stToIO (readSTArray slot 0)
                            case after of
                              Just (ScheduleCache d j i c s n v) ->
                                stToIO
                                  ( writeSTArray
                                      slot
                                      0
                                      ( Just
                                          ( ScheduleCache
                                              d
                                              j
                                              i
                                              (Map.insert compareString destination True c)
                                              s
                                              n
                                              v
                                          )
                                      )
                                  )
                              Nothing -> ioReturn ()
                            ioReturn True
                          else ioReturn False

validDigest value =
  case value of
    J.String digest ->
      ( (stringLength digest == 64)
          && S.all
            ( \i ->
                let c = stringCodeAt digest i
                 in (((c >= 48) && (c <= 57)) || ((c >= 97) && (c <= 102)))
            )
            (S.range 0 63)
      )
    _ -> False

validDependencyShape saved =
  case saved of
    J.Object entries ->
      let paths = S.map S.fst entries
       in ( (S.length paths == S.length (S.nubBy eqString paths))
              && S.all (\(path, digest) -> (Host.absolutePath path && validDigest digest)) entries
          )
    _ -> False

validDependencyFilesWith :: (String -> IO (Maybe String)) -> J.Json -> IO Bool
validDependencyFilesWith digest saved =
  case saved of
    J.Object entries ->
      do
        if S.not (validDependencyShape saved)
          then ioReturn False
          else do
            matches <-
              S.mapM
                ( \(path, expected) ->
                    do
                      found <- digest path
                      case found of
                        Nothing -> ioReturn False
                        Just actual -> ioReturn (J.equal expected (J.str actual))
                )
                entries
            ioReturn (S.and matches)
    _ -> ioReturn False

validDependencyFiles saved =
  validDependencyFilesWith
    ( \path ->
        do
          present <- fileExists path
          if S.not present
            then ioReturn Nothing
            else do
              actual <- fileDigest path
              ioReturn (Just actual)
    )
    saved

cachedValidDependencyFiles :: Builder -> J.Json -> IO Bool
cachedValidDependencyFiles b saved = validDependencyFilesWith (cachedFileDigestMaybe b) saved

-- A diamond may name one verified file repeatedly, but conflicting SHA256
-- claims must never be combined into a proof. Reject malformed receipts too.
mergeDependencyProof left right =
  if S.not (validDependencyShape left && validDependencyShape right)
    then Left "malformed crate dependency proof"
    else do
      entries <-
        S.foldEither
          ( \done (path, digest) ->
              case S.lookup eqString path done of
                Nothing -> Right ((path, digest) : done)
                Just previous ->
                  if J.equal previous digest
                    then Right done
                    else Left ("conflicting crate dependency proof: " ++ path)
          )
          (J.items left)
          (J.items right)
      Right (J.Object entries)

readProofJson path =
  do
    present <- fileExists path
    if S.not present
      then ioReturn Nothing
      else do
        text <- readFile path
        ioReturn (S.either (\_ -> Nothing) Just (J.parse text))

validProofStamp artifact stamp =
  case stamp of
    J.Object _ ->
      case J.get "files" stamp of
        J.Object files ->
          ( validDigest (J.str (O.base artifact))
              && ( J.equal (J.get "key" stamp) (J.str (O.base artifact))
                     && ( S.all
                            (\name -> J.has name (J.get "files" stamp))
                            (O.words "unit.mlfci unit.mlfco dependency-files.json")
                            && S.all (\(_, digest) -> validDigest digest) files
                        )
                 )
          )
        _ -> False
    _ -> False

verifiedDependencyProofUsing ::
  (String -> IO (Maybe J.Json)) ->
  (String -> String -> IO Bool) ->
  (String -> IO Bool) ->
  (String -> IO String) ->
  String ->
  IO J.Json
verifiedDependencyProofUsing readJsonFile checkCache checkClosure digest artifact =
  do
    saved <- readJsonFile (artifact ++ "/artifact.json")
    case saved of
      Nothing -> ioReturn J.empty
      Just stamp ->
        if S.not (Host.absolutePath artifact && validProofStamp artifact stamp)
          then ioReturn J.empty
          else do
            ownValid <- checkCache artifact (O.base artifact)
            if S.not ownValid
              then ioReturn J.empty
              else do
                receipt <- readJsonFile (artifact ++ "/dependency-files.json")
                case receipt of
                  Nothing -> ioReturn J.empty
                  Just transitive ->
                    if S.not (validDependencyShape transitive)
                      then ioReturn J.empty
                      else do
                        closureValid <- checkClosure artifact
                        if S.not closureValid
                          then ioReturn J.empty
                          else do
                            let files = J.get "files" stamp
                            receiptHash <-
                              digest (artifact ++ "/dependency-files.json")
                            if S.not
                              ( J.equal
                                  (J.get "dependency-files.json" files)
                                  (J.str receiptHash)
                              )
                              then ioReturn J.empty
                              else case mergeDependencyProof
                                ( obj2
                                    (artifact ++ "/unit.mlfci")
                                    (J.get "unit.mlfci" files)
                                    (artifact ++ "/unit.mlfco")
                                    (J.get "unit.mlfco" files)
                                )
                                transitive of
                                Left message -> O.fatal message
                                Right proof -> ioReturn proof

verifiedDependencyProofWith :: Builder -> String -> IO J.Json
verifiedDependencyProofWith b =
  verifiedDependencyProofUsing
    (cachedReadJsonMaybe b)
    (cachedCacheValid b)
    (cachedValidCrateClosure b)
    (cachedFileDigest b)

verifiedDependencyProof :: String -> IO J.Json
verifiedDependencyProof =
  verifiedDependencyProofUsing readProofJson cacheValid validCrateClosure fileDigest

-- Check every claimed path, including transitive paths outside the
-- metadata graph we are about to consume. A changed proof falls back to
-- independent decoding rather than authorizing a stale cached check.
dependencyProofsUsing :: (String -> IO J.Json) -> (J.Json -> IO Bool) -> [String] -> IO J.Json
dependencyProofsUsing verifyProof checkFiles artifacts =
  do
    saved <- S.mapM verifyProof artifacts
    case S.foldEither mergeDependencyProof J.empty saved of
      Left message -> O.fatal message
      Right proof ->
        do
          guarded <- checkFiles proof
          ioReturn (if guarded then proof else J.empty)

dependencyProofsWith :: Builder -> [String] -> IO J.Json
dependencyProofsWith b =
  dependencyProofsUsing (verifiedDependencyProofWith b) (cachedValidDependencyFiles b)

dependencyProofs :: [String] -> IO J.Json
dependencyProofs = dependencyProofsUsing verifiedDependencyProof validDependencyFiles

provenCrateFilesUsing :: (J.Json -> IO Bool) -> J.Json -> String -> IO Bool
provenCrateFilesUsing checkFiles proof metadata =
  let object = Artifact.objectPath metadata
   in if S.not (validDependencyShape proof && (J.has metadata proof && J.has object proof))
        then ioReturn False
        else checkFiles (obj2 metadata (J.get metadata proof) object (J.get object proof))

provenCrateFilesWith :: Builder -> J.Json -> String -> IO Bool
provenCrateFilesWith b = provenCrateFilesUsing (cachedValidDependencyFiles b)

provenCrateFiles :: J.Json -> String -> IO Bool
provenCrateFiles = provenCrateFilesUsing validDependencyFiles

checkCrateObjectsUsing ::
  (J.Json -> String -> IO Bool) ->
  String ->
  J.Json ->
  [(String, Artifact.CrateInterface)] ->
  IO (Bool, J.Json)
checkCrateObjectsUsing = checkCrateObjectsRetaining Map.empty

checkCrateObjectsRetaining receipts checkProven ownMetadata proof interfaces =
  do
    let readObject = Artifact.readObjectWithReceipts receipts Nothing (S.map S.snd interfaces)
    checked <-
      S.mapM
        ( \(metadata, iface) ->
            do
              reused <-
                if eqString metadata ownMetadata
                  then ioReturn False
                  else checkProven proof metadata
              if reused
                then ioReturn (True, True)
                else do
                  object <- readObject (Artifact.objectPath metadata) iface
                  ioReturn (S.either (\_ -> False) (\_ -> True) object, False)
        )
        interfaces
    let count = S.length checked
    let reused = S.length (S.filter S.snd checked)
    let report =
          info
            [ ("format", J.num 1),
              ("object_count", J.num count),
              ("checked_objects", J.num (count - reused)),
              ("reused_objects", J.num reused),
              ( "root_checked",
                J.Boolean
                  ( S.any
                      (\(metadata, _) -> eqString metadata ownMetadata)
                      interfaces
                  )
              )
            ]
    ioReturn (S.all S.fst checked, report)

checkCrateObjectsWith ::
  Builder ->
  String ->
  J.Json ->
  [(String, Artifact.CrateInterface)] ->
  IO (Bool, J.Json)
checkCrateObjectsWith b ownMetadata proof interfaces = do
  active <- case cacheSlot b of
    Nothing -> ioReturn Nothing
    Just slot -> stToIO (readSTArray slot 0)
  let receipts = case active of
        Nothing -> Map.empty
        Just (ScheduleCache _ _ ifaces _ _ _ _) ->
          let select (path, iface) = case Map.lookup compareString path ifaces of
                Nothing -> Nothing
                Just (_, receipt) -> Just (Artifact.crateId iface, receipt)
           in Map.fromList compareString (S.mapMaybe select interfaces)
  checkCrateObjectsRetaining receipts (provenCrateFilesWith b) ownMetadata proof interfaces

checkCrateObjects ::
  String ->
  J.Json ->
  [(String, Artifact.CrateInterface)] ->
  IO (Bool, J.Json)
checkCrateObjects = checkCrateObjectsUsing provenCrateFiles

saveCrateClosureUsing ::
  ([String] -> IO (Either String [(String, Artifact.CrateInterface)])) ->
  ([String] -> IO J.Json) ->
  (String -> J.Json -> [(String, Artifact.CrateInterface)] -> IO (Bool, J.Json)) ->
  ([String] -> IO J.Json) ->
  String ->
  [String] ->
  IO ()
saveCrateClosureUsing loadIfaces loadProofs checkObjects hashAll destination directArtifacts =
  do
    loaded <- loadIfaces [destination ++ "/unit.mlfci"]
    case loaded of
      Left message -> O.fatal ("invalid generated crate dependency closure: " ++ message)
      Right interfaces ->
        do
          proof <- loadProofs directArtifacts
          ownMetadata <- canonicalPath (destination ++ "/unit.mlfci")
          boundValueShared2 <- checkObjects ownMetadata proof interfaces
          case boundValueShared2 of
            (checked, validation) ->
              do
                O.require checked "invalid generated crate dependency object"
                O.require
                  (J.getBool "root_checked" False validation)
                  "generated crate object was not independently checked"
                let dependencies =
                      S.filter (\(path, _) -> S.not (eqString path ownMetadata)) interfaces
                hashes <-
                  hashAll
                    ( S.concatMap
                        (\(path, _) -> [path, Artifact.objectPath path])
                        dependencies
                    )
                J.write (destination ++ "/dependency-files.json") hashes
                J.write (destination ++ "/unit.validation.json") validation

saveCrateClosureWith :: Builder -> String -> [String] -> IO ()
saveCrateClosureWith b destination directArtifacts = do
  let rawWorkMeta = destination ++ "/unit.mlfci"
  present <- fileExists rawWorkMeta
  workMeta <- if present then canonicalPath rawWorkMeta else ioReturn rawWorkMeta
  let loadWorkIfaces paths =
        Artifact.loadGraphReadingContracts
          Nothing
          ( \path ->
              if eqString path workMeta
                then readContract path
                else cachedReadContract b path
          )
          []
          []
          paths
  saveCrateClosureUsing
    loadWorkIfaces
    (dependencyProofsWith b)
    (checkCrateObjectsWith b)
    (hashFilesWith b)
    destination
    directArtifacts

saveCrateClosure :: String -> [String] -> IO ()
saveCrateClosure =
  saveCrateClosureUsing Artifact.loadInterfaces dependencyProofs checkCrateObjects hashFiles

-- Keep declaration identities in the immutable compiler query report. Build
-- actions repeatedly read their own report, so embed only the bounded summary.
crateQuerySummary saved =
  J.set
    "group_count"
    (J.num (S.length (J.values (J.get "groups" saved))))
    (J.Object (S.filter (\(key, _) -> S.not (eqString key "groups")) (J.items saved)))

compileCrateResult ::
  Builder ->
  M.Package ->
  String ->
  String ->
  [M.Module] ->
  [String] ->
  Bool ->
  IO J.Json
-- Keep query storage outside content-addressed crate artifacts so source edits
-- can reuse checked declaration groups. Compiler identities isolate schemas.
compileCrateResult = compileCrateResultUsing Nothing

compileCrateResultFor ::
  Maybe J.Json ->
  Builder ->
  M.Package ->
  String ->
  String ->
  [M.Module] ->
  [String] ->
  Bool ->
  IO J.Json
compileCrateResultFor maybeTarget b p kind entry modules dependencies noPrelude =
  runBuildStepSerial
    b
    (compileCrateForTargetStep maybeTarget Nothing Nothing Nothing b p kind entry modules dependencies noPrelude)

-- Executables and tests retain their LLVM inside the checked artifact.
-- A native library transfers its LLVM to a separately admitted provider.
compileTargetCrateResultStepFor maybeTarget b p kind codegenIdentity entry modules dependencies noPrelude =
  compileCrateForTargetStep
    maybeTarget
    Nothing
    Nothing
    ( if J.getBool "compiler-fused-codegen" False (tools b) && S.not (eqString entry "")
        then Just (codegenIdentity, [])
        else Nothing
    )
    b
    p
    kind
    entry
    modules
    dependencies
    noPrelude

compileTargetCrateResultStep b p kind codegenIdentity entry modules dependencies noPrelude =
  compileTargetCrateResultStepFor
    (M.packageTargetForCrate p kind codegenIdentity)
    b
    p
    kind
    codegenIdentity
    entry
    modules
    dependencies
    noPrelude

compilePackageTargetStepFor maybeTarget checkedTarget b p kind codegenIdentity entry modules dependencies noPrelude profile =
  if S.not (supportsNativeCrates b && J.getBool "compiler-fused-codegen" False (tools b))
    || S.null dependencies
    || S.not (S.null (J.items profile))
    then compileTargetCrateResultStepFor maybeTarget b p kind codegenIdentity entry modules dependencies noPrelude
    else
      StepIO
        ( do
            rows <- nativeChoices b profile (S.map (\path -> path ++ "/unit.mlfci") dependencies)
            ioReturn
              ( compileCrateForTargetStep
                  maybeTarget
                  checkedTarget
                  Nothing
                  (Just (codegenIdentity, S.filter eligibleNative rows))
                  b
                  p
                  kind
                  entry
                  modules
                  dependencies
                  noPrelude
              )
        )

compilePackageTargetStep checkedTarget b p kind codegenIdentity entry modules dependencies noPrelude profile =
  compilePackageTargetStepFor
    (M.packageTargetForCrate p kind codegenIdentity)
    checkedTarget
    b
    p
    kind
    codegenIdentity
    entry
    modules
    dependencies
    noPrelude
    profile

compileTargetCrateResultFor maybeTarget b p kind codegenIdentity entry modules dependencies noPrelude =
  runBuildStepSerial b (compileTargetCrateResultStepFor maybeTarget b p kind codegenIdentity entry modules dependencies noPrelude)

compileTargetCrateResult b p kind codegenIdentity entry modules dependencies noPrelude =
  runBuildStepSerial b (compileTargetCrateResultStep b p kind codegenIdentity entry modules dependencies noPrelude)

compilePackageTargetFor maybeTarget b p kind codegenIdentity entry modules dependencies noPrelude profile =
  runBuildStepSerial b (compilePackageTargetStepFor maybeTarget Nothing b p kind codegenIdentity entry modules dependencies noPrelude profile)

compilePackageTarget b p kind codegenIdentity entry modules dependencies noPrelude profile =
  runBuildStepSerial b (compilePackageTargetStep Nothing b p kind codegenIdentity entry modules dependencies noPrelude profile)

compileCrateResultUsing = compileCrateResultWithLibrary Nothing

-- Checked metadata remains portable between backends. An object producer
-- additionally binds code generation, ABI, runtime and the target probe.
builderTargetMaybe :: Builder -> Maybe Target.Target
builderTargetMaybe b =
  case J.get "native-crate-target" (tools b) of
    targetObj@(J.Object _) -> case J.get "target_triple" targetObj of
      J.String triple -> Target.parseTriple triple
      _ -> Nothing
    _ -> Nothing

requireBuilderTarget :: Builder -> IO Target.Target
requireBuilderTarget b = case builderTargetMaybe b of
  Just target -> ioReturn target
  Nothing -> O.fatal Target.unsupportedHostMessage

objectFormatFor :: Target.Target -> J.Json
objectFormatFor target =
  info
    [ ("backend", J.str Target.objectBackend),
      ("codegen_id", J.str (Target.targetCodegen target)),
      ("target", J.str (Target.targetName target)),
      ("cpu", J.str (Target.targetCPU target)),
      ("layout", J.str (Target.targetLayout target))
    ]

objectFormat :: J.Json
objectFormat = objectFormatFor Target.defaultTarget

objectInputs b direct inputs =
  if direct
    then do
      target <- requireBuilderTarget b
      ioReturn (J.set "codegen" (objectFormatFor target) (J.set "object-target" (J.get "native-crate-target" (tools b)) inputs))
    else ioReturn inputs

libraryInputs b inputs =
  if directCrate b (J.getText "crate_id" "" inputs)
    then do
      target <- requireBuilderTarget b
      ioReturn (J.set "codegen" (objectFormatFor target) inputs)
    else ioReturn inputs

hasDirectCodegen :: J.Json -> Bool
hasDirectCodegen inputs = case inputs of
  J.Object _ -> case J.get "codegen" inputs of
    codegen@(J.Object _) -> case J.get "backend" codegen of
      J.String backend -> eqString backend Target.objectBackend
      _ -> False
    _ -> False
  _ -> False

directInputsFor :: Builder -> J.Json -> Bool
directInputsFor b inputs =
  hasDirectCodegen inputs
    && case builderTargetMaybe b of
      Just target -> J.equal (J.get "codegen" inputs) (objectFormatFor target)
      Nothing -> False

directInputs :: J.Json -> Bool
directInputs inputs =
  hasDirectCodegen inputs
    && S.any (\target -> J.equal (J.get "codegen" inputs) (objectFormatFor target)) Target.supportedTargets

recordValidDirectObject :: Builder -> String -> String -> String -> IO ()
recordValidDirectObject b path targetKey actual =
  case cacheSlot b of
    Nothing -> ioReturn ()
    Just slot -> do
      after <- stToIO (readSTArray slot 0)
      case after of
        Just (ScheduleCache d2 j2 i2 c2 s2 n2 v2) ->
          let d3 =
                if validDigest (J.str actual)
                  then Map.insert compareString path actual d2
                  else d2
           in stToIO
                ( writeSTArray
                    slot
                    0
                    ( Just
                        ( ScheduleCache
                            d3
                            j2
                            i2
                            c2
                            s2
                            n2
                            (Map.insert compareString path (targetKey, actual) v2)
                        )
                    )
                )
        Nothing -> ioReturn ()

verifyDirectObjectBytes :: Builder -> Target.Target -> String -> J.Json -> IO Bool
verifyDirectObjectBytes b target path expectedDigest = do
  raw <- Storage.readRaw path
  case raw of
    Left _ -> ioReturn False
    Right bytes -> do
      actual <- byteArrayDigest bytes
      if S.not (J.equal expectedDigest (J.str actual))
        then ioReturn False
        else do
          checked <- Codegen.checkObjectFor target bytes
          if S.isRight checked
            then do
              recordValidDirectObject b path (Target.targetName target) actual
              ioReturn True
            else ioReturn False

-- The ordinary cache check authenticates every listed file. In addition,
-- bind direct inputs to the scheduled producer and require the actual
-- machine code digest recorded by the compiler. A missing output in an
-- otherwise consistent stamp is a miss, including after interrupted writes.
-- Always re-verify live file existence and digest on disk, reusing only the
-- object-format check already certified for that exact (target, digest) pair.
validDirectObjectFile :: Builder -> String -> J.Json -> IO Bool
validDirectObjectFile b path expectedDigest = case builderTargetMaybe b of
  Nothing -> ioReturn False
  Just target -> do
    present <- fileExists path
    if S.not present
      then do
        evictCachePrefix b path
        ioReturn False
      else do
        actual <- fileDigest path
        if S.not (J.equal expectedDigest (J.str actual))
          then do
            evictCachePrefix b path
            ioReturn False
          else
            let targetKey = Target.targetName target
             in case cacheSlot b of
                  Nothing -> verifyDirectObjectBytes b target path expectedDigest
                  Just slot -> do
                    active <- stToIO (readSTArray slot 0)
                    case active of
                      Nothing -> verifyDirectObjectBytes b target path expectedDigest
                      Just (ScheduleCache _ _ _ _ _ _ validObjs) ->
                        case Map.lookup compareString path validObjs of
                          Just (cachedTarget, cachedDigest) ->
                            if eqString cachedTarget targetKey && eqString cachedDigest actual
                              then ioReturn True
                              else verifyDirectObjectBytes b target path expectedDigest
                          Nothing -> verifyDirectObjectBytes b target path expectedDigest

validDirectStamp b inputs dir = do
  stamp <- cachedReadJson b (dir ++ "/artifact.json")
  let files = J.get "files" stamp
      library = J.has "crate_id" inputs
      name = if library then "unit.o" else "program.o"
      digest = J.get name files
      correct =
        J.equal inputs (J.get "inputs" stamp)
          && validDigest digest
          && S.not (S.any (\key -> J.has key files) ["retained.ll", "library.ll", "program.ll"])
  if S.not correct
    then ioReturn False
    else do
      validObj <- validDirectObjectFile b (dir ++ "/" ++ name) digest
      if S.not validObj
        then do
          evictCachePrefix b dir
          ioReturn False
        else
          if library
            then ioReturn True
            else do
              let report =
                    if J.has "emission" inputs
                      then if J.has "native-plan" inputs then "retained-native-report.json" else "retained-codegen-query.json"
                      else "codegen-query.json"
              query <- cachedReadJsonMaybe b (dir ++ "/" ++ report)
              ioReturn (J.has report files && S.maybe False (\value -> J.equal digest (J.get "object_sha256" value)) query)

-- stdout is diagnostic-only for objects. Failure is fatal before the cache
-- stamp, including a compiler which silently emitted text for an object job.
emitUnitStep :: Builder -> String -> Bool -> Bool -> String -> [String] -> BuildStep ()
emitUnitStep b work direct library output arguments =
  if direct
    then
      StepIO
        ( do
            target <- requireBuilderTarget b
            context <-
              if library
                then ioReturn []
                else do
                  contextInputs <- objectInputs b True J.empty
                  digest <- fingerprint b contextInputs
                  ioReturn ["--object-context", digest]
            let stage = if library then "library-object" else "object"
                targetArgs =
                  if Target.eqTarget target Target.defaultTarget
                    then []
                    else ["--target", Target.targetTriple target]
            ioReturn
              ( bindStep
                  ( runCompilerCommandStep
                      b
                      work
                      (S.append ["build", "--emit", stage, "--object", output] (S.append targetArgs (S.append context arguments)))
                      ""
                  )
                  ( \() -> do
                      bytes <- Storage.readRaw output
                      case bytes of
                        Left message -> O.fatal message
                        Right value -> do
                          checked <- Codegen.checkObjectFor target value
                          case checked of
                            Left message -> O.fatal message
                            Right () -> ioReturn (StepDone ())
                  )
              )
        )
    else
      runCompilerCommandStep
        b
        work
        (S.append ["build", "--emit", if library then "library-llvm" else "llvm"] arguments)
        output

emitUnit b work direct library output arguments =
  runBuildStepSerial b (emitUnitStep b work direct library output arguments)

libraryFile :: Bool -> String
libraryFile direct = if direct then "/unit.o" else "/library.ll"

retainedFile :: Bool -> String
retainedFile direct = if direct then "program.o" else "retained.ll"

programFile :: Bool -> String
programFile direct = if direct then "/program.o" else "/program.ll"

emission :: Bool -> Bool -> String
emission direct native =
  if direct
    then if native then "retained-native-object-v1" else "retained-object-v1"
    else if native then "retained-native-root-v1" else "retained-root-v1"

objectEvidence b result owner library emitted contract extra = do
  let direct = directCrate b owner
  let dir = artifactPath result
      basename = if library then "unit.o" else "program.o"
      digest = J.get basename (J.get "files" result)
      object = obj2 "path" (J.str (dir ++ "/" ++ basename)) "sha256" digest
      symbols slots workers =
        obj2 slots (J.getOr slots (J.Array []) contract) workers (J.getOr workers (J.Array []) contract)
  O.require (validDigest digest) "direct object absent from validated cache stamp"
  exports <- fingerprint b (symbols "exports" "direct_workers")
  imports <- fingerprint b (symbols "imports" "direct_imports")
  constructors <- fingerprint b (J.getOr "constructor_tags" (J.Array []) contract)
  let target = J.get "native-crate-target" (tools b)
      backend = if direct then Codegen.objectBackend else "llvm"
      stage = if direct then "object" else "llvm"
  codegen <-
    if direct
      then do
        selected <- requireBuilderTarget b
        ioReturn (objectFormatFor selected)
      else ioReturn (info [("backend", J.str backend), ("compiler", J.get "clang" (tools b))])
  let proof =
        info
          ( S.append
              [ ("backend", J.str backend),
                ("crate_id", J.str owner),
                ("kind", J.str (if library then "library-" ++ stage else stage)),
                ("producer", J.get "compiler" (tools b)),
                ("codegen", codegen),
                ("runtime_abi", J.get "runtime_abi" target),
                ("export_abi", J.get "export_abi" target),
                ("data_layout", J.get "data_layout" target),
                ("constructor_tags_sha256", J.str constructors),
                ("key", J.get "key" result),
                ("object", object),
                ("exports_sha256", J.str exports),
                ("imports_sha256", J.str imports),
                ("cached", J.get "cached" result)
              ]
              (J.items extra)
          )
  ioReturn (if eqString emitted "" || S.not direct then proof else J.set "emitted_path" (J.str emitted) proof)

-- A caller-selected installation, independent of source files, query
-- receipts and build caches. The resolver lists children before parents.
-- The last package must be the independently requested metadata path.
data Installation = Installation
  NativeCrate.Scope
  (Map String Artifact.PublishedMetadata)
  [(String,Artifact.CrateInterface)]
  (Map String (String,Artifact.CrateObject))
  [Artifact.CrateObject]
  Artifact.CrateObject

-- A single-use source handoff, separate from the table of disk admissions.
-- Only the compiled producer can move it past AwaitSource. Both publication
-- checkpoints must bind the same request before native emission may take it.
data LocalRoot = NoRoot
  | AwaitSource String String String
  | WrittenRoot String String String Graph.Fresh
  | StagedRoot String String Graph.Fresh
  | PublishedRoot String Graph.Fresh
  | EmitRoot String String Graph.Fresh

-- Keep disk-admitted originals separate from newly emitted libraries.
-- A cache hit can use the former, but never a decoded interface or the
-- checked implementation supplied by a fresh writer.
data LinkPlan = LinkPlan (STArray IOWorld Graph.Originals)
                         (Maybe (STArray IOWorld Graph.Originals,STArray IOWorld LocalRoot))

-- This hook belongs to one fused installed target. A private store keeps
-- its existing target-receipt path. An explicit audit overrides that path.
newLinkPlan :: Builder -> IO (Maybe LinkPlan)
newLinkPlan b = do
  audit <- getEnv "MLF_DISK_AUDIT"
  store <- getEnv "MLF_CHECKED_STORE"
  if eqString audit "1" || S.not (eqString store "") || S.any M.isRelease (M.packages (graph b))
    then ioReturn Nothing
    else do
      disabled <- nonIncrementalCrateMode b
      disk <- stToIO (newSTArray 1 Graph.emptyOriginals)
      -- Non-incremental builds still qualify every root from disk. Keep
      -- only their existing table of fully admitted link inputs.
      local <- if disabled then ioReturn Nothing else do
        slot <- stToIO (newSTArray 1 Graph.freshOriginals)
        row <- stToIO (newSTArray 1 NoRoot)
        ioReturn (Just (slot,row))
      ioReturn (Just (LinkPlan disk local))

rootCell links = case links of
  Just (LinkPlan _ local) -> S.mapOptional S.snd local
  Nothing -> Nothing

localCell b = case compilerHook b of
  Just (CompilerHook links _ _) -> rootCell links
  Nothing -> Nothing

clearLocal b = case localCell b of
  Nothing -> ioReturn ()
  Just cell -> stToIO (writeSTArray cell 0 NoRoot)

protectLocal :: forall a. Builder -> Bool -> IO a -> IO a
protectLocal b done action = case localCell b of
  Nothing -> action
  Just _ -> catchIOError
    (do
      value <- action
      if done then clearLocal b else ioReturn ()
      ioReturn value)
    (\err -> do
      clearLocal b
      ioError err)

protectTarget :: forall a. Builder -> IO a -> IO a
protectTarget b action = case compilerHook b of
  Just (CompilerHook (Just (LinkPlan disk local)) _ _) ->
    let clear = do
          clearLocal b
          stToIO (writeSTArray disk 0 Graph.emptyOriginals)
          case local of
            Just (slot,_) -> stToIO (writeSTArray slot 0 Graph.emptyOriginals)
            Nothing -> ioReturn ()
     in catchIOError (do
          value <- action
          clear
          ioReturn value)
        (\err -> do
          clear
          ioError err)
  _ -> action

awaitSource b disabled destination request spec prefix work = case localCell b of
  Nothing -> ioReturn ()
  Just cell -> do
    -- An edit, repair or alternate generation stays on the disk path.
    prior <- fileExists spec
    if disabled || prior then clearLocal b else do
      exists <- directoryExists destination
      old <- S.mapM fileExists [prefix ++ ".mlfci",prefix ++ ".mlfco"]
      if exists || S.any S.id old then clearLocal b
        else stToIO (writeSTArray cell 0 (AwaitSource request work destination))

captureSource links = case links of
  Just (LinkPlan _ (Just (slot,cell))) -> do
    current <- stToIO (readSTArray cell 0)
    case current of
      AwaitSource request work destination -> do
        let give digest fresh = do
              O.require (eqString request digest) "different checked source request"
              stToIO (writeSTArray cell 0 (WrittenRoot digest work destination fresh))
        prior <- stToIO (readSTArray slot 0)
        ioReturn (Just (Graph.planReader prior,give))
      _ -> ioReturn Nothing
  _ -> ioReturn Nothing

qualifySource b request dir = case localCell b of
  Nothing -> ioReturn (Nothing,ioReturn ())
  Just cell -> do
    current <- stToIO (readSTArray cell 0)
    let qualify actual target fresh next = do
          O.require (eqString actual request && eqString dir target) "different local publication"
          ioReturn (Just fresh,stToIO (writeSTArray cell 0 next))
    case current of
      WrittenRoot digest work destination fresh -> qualify digest work fresh (StagedRoot digest destination fresh)
      StagedRoot digest destination fresh -> qualify digest destination fresh (PublishedRoot destination fresh)
      NoRoot -> ioReturn (Nothing,ioReturn ())
      AwaitSource _ _ _ -> do
        clearLocal b
        ioReturn (Nothing,ioReturn ())
      _ -> O.fatal "unexpected checked publication"

offerSource b hit dir published = case localCell b of
  Nothing -> ioReturn ()
  Just cell -> do
    current <- stToIO (readSTArray cell 0)
    case current of
      PublishedRoot expected fresh -> do
        O.require (S.not hit && eqString dir expected) "different local installation"
        let raw = moduleLinkPlan published
        seq raw (stToIO (writeSTArray cell 0 (EmitRoot (dir ++ "/unit.mlfci") raw fresh)))
      _ -> clearLocal b

takeSource links root contents = case rootCell links of
  Nothing -> ioReturn Nothing
  Just cell -> do
    current <- stToIO (readSTArray cell 0)
    stToIO (writeSTArray cell 0 NoRoot)
    case current of
      EmitRoot path raw fresh -> do
        Pair.need (if eqString root path && eqString contents raw then Right () else Left "different local link plan")
        ioReturn (Just fresh)
      NoRoot -> ioReturn Nothing
      _ -> Pair.need (Left "incomplete local publication")

installedClosure witness plan root = do
  result <- prepareClosure Nothing witness plan root
  ioReturn (S.mapEither S.fst result)

prepareClosure ::
  Maybe LinkPlan -> (() -> Maybe Builtin.PreparedPrelude) ->
  String -> String -> IO (Either String (Installation,IO ()))
prepareClosure = prepareEmission False

prepareEmission library retained witness plan root = Pair.attempt (do
  let row text = do
        fields <- Separate.unpack text
        case fields of
          [record,file,pin] -> do
            item <- Graph.installed record
            Right (item,file,pin)
          _ -> Left "invalid installed object record"
      decode raw = do
        fields <- Separate.unpack raw
        case fields of
          [version,records] -> do
            scope <- case version of
              "MLF-CRATE-LINK-1" -> Right (\_ _ -> NativeCrate.compatible)
              "MLF-CRATE-LINK-2" -> Right NativeCrate.isolated
              _ -> Left "invalid installed link plan"
            items <- Separate.unpack records
            inputs <- S.traverseEither row items
            let links = if eqString version "MLF-CRATE-LINK-2" then retained else Nothing
            Right (scope,inputs,links)
          _ -> Left "invalid installed link plan"
  contents <- readFile plan
  (scope,inputs,links) <- Pair.need (decode contents)
  fresh <- takeSource links root contents
  let slot = case (links,fresh) of
        (Just (LinkPlan _ (Just (local,_))),Just _) -> Just local
        (Just (LinkPlan disk _),_) -> Just disk
        _ -> Nothing
      transfer = S.mapOptional (\value -> (library,value)) fresh
  ((views,rows),commit) <- Session.prepareFreshObjects transfer slot witness root inputs >>= Pair.need
  let metadata (path,bytes,object) = (path,Artifact.PublishedMetadata bytes (Right (Artifact.objectInterface object)))
      address (path,_,object) = (path,Artifact.objectInterface object)
      body ((_,_,object),(_,path,pin)) = (path,(pin,object))
      objects = S.map (\(_,_,object) -> object) rows
  result <- Pair.need (case S.reverse objects of
    [] -> Left "empty installed closure"
    object : _ -> Right object)
  ioReturn (Installation (scope views objects) (Map.fromList compareString (S.map metadata rows)) (S.map address rows)
    (Map.fromList compareString (S.map body (S.zip rows inputs))) objects result,commit))

installationFiles (Installation _ _ rows _ _ _) =
  S.concatMap (\(path,_) -> [path,Artifact.objectPath path]) rows

-- The interpreter consumes a closed, checked term. No factory, template
-- or native artifact crosses this boundary. Native emission still needs
-- an explicit request for an isolated installation.
installationTerm (Installation _ _ _ _ objects root) =
  Artifact.linkCheckedObjects objects (Artifact.crateId (Artifact.objectInterface root))

linkInstallation closure@(Installation scope _ rows _ _ _) = do
  S.ensure (S.not (NativeCrate.isIsolated scope)) "isolated link requires a native request"
  let ifaces = S.map S.snd rows
  checked <- installationTerm closure
  Right (checked,Codegen.closureStrictRows ifaces,Codegen.closureNewtypeRows ifaces)

-- The producer and receipt verifier must agree on the exact ordering and
-- encoding of the scheduled sources and predecessor artifacts. Neither path
-- takes any input from the artifact being addressed.
prepareCrateSource :: Builder -> M.SourceProfileSpec -> String -> IO M.PreparedSource
prepareCrateSource b profile path =
  if eqString (M.profileExpectedSyntax profile) "shared-haskell-v1"
    then do
      (hash, syntax) <- cachedSourceMeta b path
      ioReturn (M.PreparedSource hash syntax False "" False [] hash "")
    else case preparedSlot b of
      Nothing -> M.prepareSourceForProfile (clang b) profile path
      Just slot -> do
        let isHs = Lexer.sourceHasSuffix path ".hs"
            clangJson = J.getObject "clang" (tools b)
            clangPath = J.getText "path" "" clangJson
            clangSha = J.getText "sha256" "" clangJson
            hasClang = S.not (eqString clangPath "" || eqString clangSha "")
            computeFresh canonPath envPairs = do
              let expectedClang = if hasClang then Just (M.ClangIdentity clangPath clangSha) else Nothing
              prep <- M.prepareSourceForProfileWithExpected expectedClang (clang b) profile path
              let actualRaw = M.preparedRawDigest prep
              after <- stToIO (readSTArray slot 0)
              if M.preparedUsesCpp prep
                then
                  if hasClang
                    then do
                      let key =
                            M.preparedSourceCacheKey
                              canonPath
                              isHs
                              actualRaw
                              profile
                              (M.WithCppKey (M.ClangIdentity clangPath clangSha) envPairs)
                      stToIO (writeSTArray slot 0 (Map.insert compareString key prep after))
                    else ioReturn ()
                else do
                  let key = M.preparedSourceCacheKey canonPath isHs actualRaw profile M.NoCppKey
                  stToIO (writeSTArray slot 0 (Map.insert compareString key prep after))
              ioReturn prep
        canonPath <- M.canonicalSourcePath path
        rawDigest <- fileDigest canonPath
        saved <- stToIO (readSTArray slot 0)
        let noCppKey = M.preparedSourceCacheKey canonPath isHs rawDigest profile M.NoCppKey
        case Map.lookup compareString noCppKey saved of
          Just prep ->
            if S.not (M.preparedUsesCpp prep) && eqString (M.preparedRawDigest prep) rawDigest
              then ioReturn prep
              else do
                envPairs <- M.readCppEnv
                computeFresh canonPath envPairs
          Nothing -> do
            envPairs <- M.readCppEnv
            if hasClang
              then
                let cppKey =
                      M.preparedSourceCacheKey
                        canonPath
                        isHs
                        rawDigest
                        profile
                        (M.WithCppKey (M.ClangIdentity clangPath clangSha) envPairs)
                 in case Map.lookup compareString cppKey saved of
                      Just prep ->
                        if M.preparedUsesCpp prep && eqString (M.preparedRawDigest prep) rawDigest
                          then do
                            M.ClangIdentity liveClangPath liveClangSha <- M.resolveClangIdentity clangPath
                            O.require
                              (eqString liveClangPath clangPath && eqString liveClangSha clangSha)
                              ("clang changed during build/test: " ++ clangPath)
                            ioReturn prep
                          else computeFresh canonPath envPairs
                      Nothing -> computeFresh canonPath envPairs
              else computeFresh canonPath envPairs

preparedSourcePath :: String -> M.Module -> M.PreparedSource -> String
preparedSourcePath work m prep =
  if M.preparedNeedsStaging prep
    then work ++ ("/.guest-sources/" ++ (M.moduleName m ++ ".emlf"))
    else M.moduleSource m

stagePreparedSources :: String -> [(M.Module, M.PreparedSource)] -> IO [(String, String)]
stagePreparedSources work items =
  if S.any (\(_, prep) -> M.preparedNeedsStaging prep) items
    then do
      let guestDir = work ++ "/.guest-sources"
      O.mkdir guestDir
      S.mapM
        ( \(m, prep) ->
            if M.preparedNeedsStaging prep
              then do
                let staged = preparedSourcePath work m prep
                writeFile staged (M.preparedStagedText prep)
                ioReturn (M.moduleName m, staged)
              else ioReturn (M.moduleName m, M.moduleSource m)
        )
        items
    else ioReturn (S.map (\(m, _) -> (M.moduleName m, M.moduleSource m)) items)

stageCrateSources :: Builder -> M.Package -> Maybe J.Json -> String -> [M.Module] -> IO [(String, String)]
stageCrateSources b pkg maybeTarget work modules = do
  let ordered = S.sortBy (\a c -> compareString (M.moduleName a) (M.moduleName c)) modules
      profile = M.crateSourceProfile (graph b) pkg maybeTarget
  prepared <-
    S.mapM
      ( \m -> do
          prep <- prepareCrateSource b profile (M.moduleSource m)
          ioReturn (m, prep)
      )
      ordered
  stagePreparedSources work prepared

checkedCrateInputsFor ::
  Builder ->
  M.Package ->
  Maybe J.Json ->
  String ->
  String ->
  [M.Module] ->
  [String] ->
  Bool ->
  IO ([M.Module], J.Json, [(M.Module, M.PreparedSource)])
checkedCrateInputsFor b pkg maybeTarget identity entry modules dependencies noPrelude =
  checkedCrateInputsForWithPermission b pkg maybeTarget identity entry modules dependencies noPrelude False

checkedCrateInputsForWithPermission ::
  Builder ->
  M.Package ->
  Maybe J.Json ->
  String ->
  String ->
  [M.Module] ->
  [String] ->
  Bool ->
  Bool ->
  IO ([M.Module], J.Json, [(M.Module, M.PreparedSource)])
checkedCrateInputsForWithPermission b pkg maybeTarget identity entry modules dependencies noPrelude allowed = do
  let ordered = S.sortBy (\a c -> compareString (M.moduleName a) (M.moduleName c)) modules
      profile = M.crateSourceProfile (graph b) pkg maybeTarget
  prepared <-
    S.mapM
      ( \m -> do
          prep <- prepareCrateSource b profile (M.moduleSource m)
          ioReturn (m, prep)
      )
      ordered
  let sourceEntry (m, prep) =
        let base =
              J.set
                "syntax"
                (J.str (M.preparedSyntax prep))
                (obj2 "path" (J.str (M.moduleSource m)) "sha256" (J.str (M.preparedRawDigest prep)))
            withGuest =
              if eqString (M.preparedGuestProfile prep) ""
                then base
                else J.set "guest_profile" (J.str (M.preparedGuestProfile prep)) base
            finalEntry =
              if M.preparedUsesCpp prep
                then
                  J.set
                    "cpp"
                    ( info
                        [ ("clang", J.get "clang" (tools b)),
                          ("defines", M.cppDefinesJson (M.preparedCppDefines prep)),
                          ("preprocessed_sha256", J.str (M.preparedStagedDigest prep))
                        ]
                    )
                    withGuest
                else withGuest
         in (M.moduleName m, finalEntry)
      sources = S.map sourceEntry prepared
  imports <-
    S.mapM
      ( \artifact ->
          do
            metadata <- cachedFileDigest b (artifact ++ "/unit.mlfci")
            object <- cachedFileDigest b (artifact ++ "/unit.mlfco")
            ioReturn
              ( info
                  [("path", J.str (artifact ++ "/unit.mlfci")), ("metadata", J.str metadata), ("object", J.str object)]
              )
      )
      dependencies
  noInc <- nonIncrementalCrateMode b
  let baseInputs =
        info
          [("compiler", J.get "compiler" (tools b)), ("manager", J.get "manager" (tools b)), ("crate", J.str identity), ("entry", J.str entry), ("no-prelude", J.Boolean noPrelude), ("sources", J.Object sources), ("dependencies", J.Array imports)]
      authorizedInputs = if allowed then J.set "allow-prelude-module" (J.Boolean True) baseInputs else baseInputs
      checkedInputs =
        if noInc then J.set "incremental" (J.Boolean False) authorizedInputs else authorizedInputs
  ioReturn (ordered, checkedInputs, prepared)

-- Bind the check to this target even when the retained object is a cache hit.
verifyCheckedTarget :: Builder -> M.Package -> String -> J.Json -> J.Json -> IO ()
verifyCheckedTarget b pkg identity inputs receipt = do
  let kind = "crate " ++ identity
  key <- fingerprint b (obj2 "kind" (J.str kind) "inputs" inputs)
  let source = cacheDirectory b ++ "/" ++ key
  O.require
    ( eqString (J.getText "kind" "" receipt) kind
        && eqString (J.getText "key" "" receipt) key
        && eqString (artifactPath receipt) source
        && eqString (importPath receipt) source
        && eqString (J.getText "receipt" "" receipt) (source ++ "/artifact.json")
        && eqString (J.getText "metadata" "" receipt) (source ++ "/unit.mlfci")
        && scheduledSourcesMatch b pkg inputs
    )
    ("checked target does not match scheduled inputs: " ++ identity)
  stamp <- cachedReadJson b (source ++ "/artifact.json")
  O.require (J.equal inputs (J.get "inputs" stamp) && J.equal (J.get "files" stamp) (J.get "files" receipt)) "checked target inputs changed"

-- Hash the actual copies. Source digests may already be cached.
stageCheckedTarget :: Bool -> J.Json -> String -> IO ()
stageCheckedTarget noInc receipt work = do
  let files = J.get "files" receipt
      expectQueries = S.not noInc
  O.require (J.has "unit.queries" files == expectQueries) "checked target query report mode mismatch"
  let names =
        if expectQueries
          then ["unit.mlfci", "unit.mlfco", "unit.queries"]
          else ["unit.mlfci", "unit.mlfco"]
  S.mapM_
    ( \name -> do
        let dest = work ++ "/" ++ name
        O.copy (artifactPath receipt ++ "/" ++ name) dest
        actual <- fileDigest dest
        O.require (J.equal (J.str actual) (J.get name files)) ("checked target changed: " ++ name)
    )
    names

-- A resolution row belongs to the caller. The last member of each ordered
-- closure is the requested crate, with both pins of its admitted publication.
-- Only a successful check of the published directory can supply an
-- admission. Scheduler.checkModules keeps these in its local done list
-- for this invocation. The on-disk request contains only locations and pins.
data ModuleSupply = ModuleSupply Graph.Installed String (Maybe Graph.ModuleAdmission)
data ModuleSurface = ModuleSurface [String] Bool

data ModuleResult = ModuleResult String [ModuleSupply] ModuleSurface

modulePath :: ModuleSupply -> String
modulePath (ModuleSupply (Graph.Installed _ path _ _ _) _ _) = path

moduleRecord :: ModuleSupply -> String
moduleRecord (ModuleSupply (Graph.Installed name path pin direct implicit) _ _) =
  pack [name,path,pin,pack direct,S.fromMaybe "" implicit]

-- Use the same dependency-first inventory as the check. In particular,
-- do not recover edges, identities or digests from a candidate artifact.
moduleLinkPlan :: [ModuleSupply] -> String
moduleLinkPlan = checkedLinkPlan True

-- LINK-2 requires a factory request. Whole-program IR uses the closed
-- LINK-1 inventory with the same ordered interface and object pins.
checkedLinkPlan native supplies =
  let row item@(ModuleSupply _ co _) = pack [moduleRecord item,Artifact.objectPath (modulePath item),co]
   in pack [if native then "MLF-CRATE-LINK-2" else "MLF-CRATE-LINK-1",pack (S.map row supplies)]

moduleCheckedFiles :: [ModuleSupply] -> J.Json
moduleCheckedFiles supplies =
  let pair (ModuleSupply (Graph.Installed _ path ci _ _) co _) =
        [(path,J.str ci),(Artifact.objectPath path,J.str co)]
   in J.object (S.concatMap pair supplies)

moduleCrate :: ModuleSupply -> String
moduleCrate (ModuleSupply (Graph.Installed name _ _ _ _) _ _) = name

installedMode options = eqString (J.getText "link-mode" "" options) "installed"

-- In one plan the same checked pairs enter many library inventories.
-- Reuse byte comparisons within the plan. Before handing the program to
-- the caller we verify the complete inventory again with an empty cache.
requireScheduledFiles b proof = do
  current <- cachedValidDependencyFiles b proof
  O.require current "checked module inputs changed during native compilation"

moduleRoot (ModuleResult dir supplies _) = case S.reverse supplies of
  [] -> O.fatal "empty module publication"
  root : rest -> do
    O.require (eqString (modulePath root) (dir ++ "/unit.mlfci")) "wrong module publication root"
    ioReturn (root,S.reverse rest)

installedArguments scratch plan options = do
  let file = scratch ++ "/installed.plan"
  O.writeAtomic file plan
  ioReturn ("--installed" : file : options)

moduleLibrary b prior result = protectLocal b True (emitLocalLibrary b prior result)

emitLocalLibrary b prior result@(ModuleResult _ supplies (ModuleSurface _ hasValues)) = do
  (root,rows,context) <- moduleBindings prior result
  let owner = moduleCrate root
      proof = moduleCheckedFiles supplies
  if S.not hasValues
    then do
      requireScheduledFiles b proof
      ioReturn (missingNative owner "native crate has no value exports")
    else do
      (plan,inputs) <- factoryInputs b root supplies context
      codegen <- codegenDirectory b owner
      hint <- installedProductHint b codegen rows inputs
      library <- runBuildStepSerial b
        (buildLibraryStep (Just (plan,hint)) True Nothing b (modulePath root) inputs J.Null J.Null J.Null)
      requireScheduledFiles b proof
      rememberInstalledProduct hint library
      ioReturn (pinnedFactory supplies root inputs (J.get "installed" library))

factoryInputs b root supplies context = do
  let plan = moduleLinkPlan supplies
      proof = moduleCheckedFiles supplies
      target = J.get "native-crate-target" (tools b)
      base = Native.producerInputsFromProof target (moduleCrate root) proof
      body = J.get (Artifact.objectPath (modulePath root)) proof
      scoped = J.set "installation" context (J.set "object" body base)
  digest <- fingerprint b (J.str plan)
  inputs <- libraryInputs b (J.set "installed-plan" (J.str digest) scoped)
  ioReturn (plan,inputs)

pinnedFactory supplies root inputs row =
  let address item = (modulePath item,moduleCrate item)
      pinned = Native.pinnedRowBy S.id (S.map address supplies) (modulePath root) inputs row
   in if eligibleNative row then J.set "pinned" pinned row else row

moduleProvider prior item =
        let key = moduleCrate item
         in if eqString key Artifact.builtinCrateIdentity
              then ioReturn (missingNative key "checked builtin")
              else case S.lookup eqString (O.parent (modulePath item)) prior of
                Nothing -> O.fatal ("missing checked provider: " ++ key)
                Just row -> do
                  O.require (J.equal (J.get "crate_id" row) (J.str key)) "different native provider"
                  ioReturn row

-- Preserve the checked order, edges, implicit imports and actual factory
-- contracts. A moved publication alone cannot change this code identity.
moduleBindings prior result@(ModuleResult _ supplies (ModuleSurface surfaces _)) = do
  (root,imports) <- moduleRoot result
  rows <- S.mapM (moduleProvider prior) imports
  let locations = Map.fromList compareString (S.map (\item -> (modulePath item,moduleCrate item)) supplies)
      resolve path = case Map.lookup compareString path locations of
        Nothing -> O.fatal "unknown installed program dependency"
        Just dependencyName -> ioReturn dependencyName
      surface (ModuleSupply (Graph.Installed pkgId _ _ paths builtin) _ _,logical) = do
        direct <- S.mapM resolve paths
        implicit <- case builtin of Nothing -> ioReturn ""; Just path -> resolve path
        ioReturn (J.str (pack [pkgId,logical,pack direct,implicit]))
      choice row = info [("crate",J.get "crate_id" row),("identity",J.get "identity" row),
                         ("contract",J.get "contract_sha256" row)]
  O.require (S.length supplies == S.length surfaces) "missing installed module surface"
  layout <- S.mapM surface (S.zip supplies surfaces)
  let builtins = S.filter (\item -> eqString (moduleCrate item) Artifact.builtinCrateIdentity) supplies
      context = info [("layout",J.Array layout),("builtin",moduleCheckedFiles builtins),
                      ("factories",J.Array (S.map choice rows))]
  ioReturn (root,rows,context)

moduleProgram = moduleProgramUsing False

moduleProgramUsing managed b pkg name target prior result =
  protectLocal b True (emitLocalProgram managed b pkg name target prior result)

emitLocalProgram managed b pkg name target prior result@(ModuleResult dir supplies _) = do
  (root,rows,context) <- moduleBindings prior result
  let owner = moduleCrate root
      proof = moduleCheckedFiles supplies
      metadata = modulePath root
      digest path = J.getText path "" proof
  emission <- runBuildStepSerial b
    (emitProgramStep (Just (moduleLinkPlan supplies,proof,context)) b owner dir
      (digest metadata) (digest (Artifact.objectPath metadata)) (Just rows))
  requireScheduledFiles b proof
  let emitted = artifactPath emission
  object <- runBuildStepSerial b (nativeObjectStep (Just owner) b emitted J.empty)
  runtime <- runtimeObjectUsing managed b J.empty
  linked <- linkPackageResult b (artifactPath object) (artifactPath runtime) emitted J.empty
  runBuildStepSerial b (assembleStep (Just proof) b pkg name target dir emitted (artifactPath linked) J.empty)

-- Keep the compiler's checked Prelude with the installation it supplied.
-- A standalone manager still prepares its own independent reference.
data ModuleBuiltin = ModuleBuiltin ModuleSupply (() -> Maybe Builtin.PreparedPrelude)

moduleBuiltin = moduleBuiltinWith Crate.ensureBuiltin (\() -> Nothing)

moduleBuiltinWith = moduleBuiltinUsing True "/.module-state/builtin/"

moduleBuiltinUsing producer location install witness b = do
  let digest = J.getText "sha256" "" (J.get "compiler" (tools b))
      prefix = cacheDirectory b ++ (location ++ (digest ++ "/unit"))
  if producer then O.mkdir (O.parent prefix) else ioReturn ()
  ci <- ioBind (install prefix) (S.either O.fatal ioReturn)
  meta <- fileDigest ci
  body <- fileDigest (Artifact.objectPath ci)
  let row = Graph.Installed Artifact.builtinCrateIdentity ci meta [] Nothing
  -- Relocated inputs do not carry per-invocation admissions. Keep
  -- the complete resolver for any graph containing a released provider.
  admission <- if installedMode (config b) && S.not (S.any M.isRelease (M.packages (graph b)))
    then do
      budget <- S.either O.fatal ioReturn (AT.start Bytes.defaultLimits 268435456)
      proof <- Graph.admitModulePrelude budget witness row body
      S.either O.fatal (\value -> ioReturn (Just value)) proof
    else ioReturn Nothing
  ioReturn (ModuleBuiltin (ModuleSupply row body admission) witness)

-- A PLAN-2 read checks only interfaces. Reopen the object inventory from
-- the scheduler's locations, including the legacy builtin pair.
moduleObjects fresh witness original names verifyReport remember = do
  audit <- getEnv "MLF_DISK_AUDIT"
  -- Keep the current invocation's qualified upstream proofs on hits and
  -- edits. Only an explicit disk audit requires the entire closure again.
  let forget (ModuleSupply row co _) = ModuleSupply row co Nothing
      supplies = if eqString audit "1" then S.map forget original else original
  let bind (ModuleSupply item@(Graph.Installed pkg path _ _ _) co prior) =
        let file = if eqString pkg Artifact.builtinCrateIdentity then Nothing else Just (Artifact.objectPath path)
         in (item,file,S.mapOptional (\proof -> (proof,co)) prior)
      earlier (ModuleSupply item@(Graph.Installed _ path _ _ _) digest prior) = case prior of
        Just proof -> ioReturn (item,Artifact.objectPath path,digest,proof)
        Nothing -> O.fatal "missing checked module snapshot"
      verify (ModuleSupply (Graph.Installed pkg path _ _ _) co prior,(provider,_)) = do
        let iface = Graph.interface provider
            file = Artifact.objectPath path
        if eqString pkg Artifact.builtinCrateIdentity
          then case prior of
            Just _ -> ioReturn True
            Nothing -> do
              result <- Artifact.readPinnedObjectWithInterfaces [] file co iface
              ioReturn (S.either (\_ -> False) (\_ -> True) result)
          else ioReturn (eqString (Artifact.crateObjectFingerprint iface) co)
  budget <- S.either O.fatal ioReturn (AT.start Bytes.defaultLimits 268435456)
  loaded <- case supplies of
    ModuleSupply _ _ (Just _) : _ -> case S.reverse supplies of
      ModuleSupply root _ Nothing : rest -> do
        rows <- S.mapM earlier (S.reverse rest)
        let Graph.Installed _ path _ _ _ = root
        Graph.loadFreshModuleRoot fresh budget witness rows root (Artifact.objectPath path)
      _ -> O.fatal "expected an unchecked module root"
    _ -> Graph.loadModuleObjects budget witness (S.map bind supplies)
  case loaded of
    Left _ -> ioReturn False
    Right providers -> case S.reverse providers of
      [] -> ioReturn False
      (_,Nothing) : _ -> ioReturn False
      (root,Just (imports,total,proof)) : _ -> do
        ok <- S.mapM verify (S.zip supplies providers)
        let valid = S.length ok == S.length supplies && S.and ok && verifyReport imports total &&
              S.eqList eqString names (S.sortBy compareString (Artifact.crateModules (Graph.interface root)))
        let surface (provider,_) = case Graph.dependency provider of
              AM.Dependency _ logical _ _ -> logical
            exports = Artifact.crateBindings (Graph.interface root)
        if valid
          then remember proof (ModuleSurface (S.map surface providers) (S.not (S.null exports)))
          else ioReturn ()
        ioReturn valid

-- A failed lowering can reject a trial before inference. A discarded run
-- may also end in the middle of one call. Do not count either as a reuse.
moduleWork :: Bool -> J.Json -> Maybe Cut.Count
moduleWork discarded value = case value of
  J.Object fields ->
    let count key = case J.get key value of
          J.Number text ->
            let digit i = let c = stringCodeAt text i in c >= 48 && c <= 57
             in if stringLength text > 0 && stringLength text <= 9 && S.all digit (S.range 0 (stringLength text - 1))
                  then readInt text else 0 - 1
          _ -> 0 - 1
        calls = count "inference_calls"
        accepted = count "accepted"
        reused = count "reused"
        rejected = count "rejected_trials"
        bound = accepted + rejected
     in if S.length fields == 4 && accepted >= 0 && reused >= 0 && rejected >= 0 &&
           accepted <= calls && calls <= (if discarded then bound + 1 else bound)
          then Just (Cut.Count calls accepted reused rejected) else Nothing
  _ -> Nothing

validModuleReport identity imports total value = case value of
  J.Object fields -> case (J.get "modules" value,J.get "reason" value,Cut.topology imports) of
    (J.Array rows,J.String reason,Right (edges,components)) ->
      let same key x row = J.equal (J.get key row) (J.str x)
          whole = S.elem eqString reason ["exact","resealed"]
          part = eqString reason "partial"
          full = S.elem eqString reason ["unmanaged","no-exact-generation","damaged-generation","invalid-interface","full-fallback"]
          status key = if eqString reason "exact" then same key "retained" value || same key "restored" value
                       else same key "written" value
          member group = case group of
            [] -> []
            leader : _ -> S.map (\name -> (name,leader)) group
          heads = Map.fromList compareString (S.concatMap member components)
          decisions = Map.fromList compareString
            (S.map (\(row,(name,_)) -> (name,same "action" "check" row)) (S.zip rows edges))
          valid (row,(name,neighbors)) = case row of
            J.Object pairs -> case Map.lookup compareString name heads of
              Just leader ->
                let check = same "action" "check" row
                    relation = if check then "unknown" else "same"
                 in S.length pairs == 6 && same "module" name row && same "component" leader row &&
                    J.equal (J.get "self_import" row) (J.Boolean (S.elem eqString name neighbors)) &&
                    (if check then S.not whole else S.not full && same "action" "reuse" row) &&
                    S.maybe False (\action -> if action then check else S.not check) (Map.lookup compareString leader decisions) &&
                    same "interface" relation row && same "implementation" relation row
              Nothing -> False
            _ -> False
          object row = case row of J.Object _ -> True; _ -> False
          checked = S.length (S.filter (same "action" "check") rows)
          activity = if whole && S.length fields == 8
            then True
            else case (J.get "repinned" value,moduleWork False (J.get "work" value),moduleWork True (J.get "discarded" value)) of
              (J.Boolean repinned,Just (Cut.Count calls accepted reused rejected),Just discarded) ->
                -- Replay can reject a route before reusing the same group.
                -- Every call on a reseal must be one of those rejections.
                let replay = eqString reason "resealed" && repinned && accepted == 0 && calls == rejected
                    clean = case discarded of
                      Cut.Count 0 0 0 0 -> True
                      _ -> False
                 in S.length fields == 11 && accepted + reused == total &&
                    (replay || part || (full && S.not repinned && reused == 0)) &&
                    (eqString reason "full-fallback" || clean)
              _ -> False
       in same "format" "MLF-MODULE-REPORT-1" value && same "crate" identity value &&
          (whole || part || full) && status "interface_file" && status "object_file" &&
          S.length rows == S.length edges && S.all object rows && S.all valid (S.zip rows edges) &&
          (S.not part || (checked > 0 && checked < S.length rows)) &&
          J.equal (J.get "checked_modules" value) (J.num checked) &&
          J.equal (J.get "reused_modules" value) (J.num (S.length rows - checked)) && activity
    _ -> False
  _ -> False

moduleSourceCheck :: [(M.Module,M.PreparedSource)] -> IO ()
moduleSourceCheck items =
  S.mapM_ (\(m,prep) -> do
    digest <- fileDigest (M.moduleSource m)
    O.require (eqString digest (M.preparedRawDigest prep)) ("changed module input: " ++ M.moduleSource m)) items

-- Verify the handoff on both publication and cache reads. Compute the
-- expected request only from the caller's prepared values. Neither the
-- mutable files nor the compiler output can supply that expectation.
validateModuleCrate ::
  Maybe Graph.Fresh -> (() -> Maybe Builtin.PreparedPrelude) -> String -> [String] -> J.Json -> Bool -> String -> (String -> J.Json -> [ModuleSupply]) ->
  String -> ((String,J.Json,J.Json,Graph.ModuleAdmission,ModuleSurface) -> IO ()) -> String -> J.Json -> IO Bool
validateModuleCrate fresh witness identity names inputs disabled request inventory cache remember dir stamp = do
  let expected = O.words "unit.mlfci unit.mlfco unit.pin"
      base = if disabled then expected else "unit.queries" : expected
      required = if J.has "factory-plan" inputs then S.append factoryFiles base else base
  case stamp of
    value@(J.Object _) -> case J.get "files" value of
      files@(J.Object pairs) ->
        if J.equal inputs (J.get "inputs" value) && S.length pairs == S.length required &&
           S.all (\key -> validDigest (J.get key files)) required
          then do
            let reportPath = dir ++ "/unit.queries"
                -- Never transfer a proof from the temporary publication.
                keep report proof surfaces =
                  if eqString dir (cache ++ ("/" ++ J.getText "key" "" value))
                    then remember (dir,files,report,proof,surfaces)
                    else ioReturn ()
                admit extra report verify = do
                  pin <- readFile (dir ++ "/unit.pin")
                  actual <- ioBind (byteArrayFromString pin) byteArrayDigest
                  let receipt = J.getText "unit.mlfci" "" files ++ ("\n" ++ (request ++ (extra ++ "\n")))
                  if eqString pin receipt && J.equal (J.str actual) (J.get "unit.pin" files)
                    then moduleObjects fresh witness (inventory dir files) names verify (keep report)
                    else ioReturn False
            present <- fileExists reportPath
            if disabled
              then if present then ioReturn False else admit "" J.Null (\_ _ -> True)
              else if S.not present then ioReturn False else do
                text <- readFile reportPath
                digest <- ioBind (byteArrayFromString text) byteArrayDigest
                if S.not (J.equal (J.str digest) (J.get "unit.queries" files)) then ioReturn False else case J.parse text of
                  Right report -> admit ("\n" ++ digest) report
                    (\imports total -> validModuleReport identity imports total report)
                  Left _ -> ioReturn False
          else ioReturn False
      _ -> ioReturn False
    _ -> ioReturn False

checkModuleCrate ::
  Builder -> ModuleBuiltin -> M.Package -> Maybe J.Json -> String -> String ->
  [M.Module] -> [ModuleResult] -> Bool -> IO ModuleResult
checkModuleCrate = checkModuleCrateWithScope False

checkModuleCrateWithScope ::
  Bool -> Builder -> ModuleBuiltin -> M.Package -> Maybe J.Json -> String -> String ->
  [M.Module] -> [ModuleResult] -> Bool -> IO ModuleResult
checkModuleCrateWithScope allowCanonicalLibraryScope b builtin pkg target kind entry modules dependencies noPrelude = do
  clearLocal b
  protectLocal b False (checkLocalCrate allowCanonicalLibraryScope b builtin pkg target kind entry modules dependencies noPrelude)

localLibraryClosure :: M.PackageGraph -> M.Package -> Maybe [String]
localLibraryClosure g start =
  let startName = M.packageName start
      go visited deps queue = case queue of
        [] -> Just (S.sortBy compareString deps)
        p : rest ->
          let name = M.packageName p
           in if Map.member compareString name visited
                then go visited deps rest
                else
                  if M.isRelease p
                    then Nothing
                    else
                      let nextVisited = Map.insert compareString name () visited
                          nextDeps = if eqString name startName then deps else M.packagePath p : deps
                          nextQueue = S.append (M.directPackages g p) rest
                       in seq nextVisited (seq nextDeps (go nextVisited nextDeps nextQueue))
   in go Map.empty [] [start]

checkLocalCrate allowCanonicalLibraryScope b builtin pkg target kind entry modules dependencies noPrelude = do
  step <- localModuleStep Nothing Nothing allowCanonicalLibraryScope b builtin pkg target kind entry modules dependencies noPrelude
  ioBind (runBuildStepSerial b step) (S.compose ioReturn S.fst)

-- Only a producer may take the cache-miss and publication path. Rechecking
-- a worker's receipt reconstructs the request from the current graph and
-- reads its exact publication. It cannot repair or replace the producer.
localModuleStep scheduled prior allowCanonicalLibraryScope b (ModuleBuiltin builtin witness) pkg target kind entry modules dependencies noPrelude = do
  let (handoff,checkedTarget) = case scheduled of
        Just (_,offer,checked) -> (offer,checked)
        Nothing -> (Nothing,Nothing)
      identity = M.crateIdentity pkg kind
      allowed = M.allowPreludeModule pkg kind
      inputsOf (ModuleResult _ rows _) = rows
      locations = S.map (\(ModuleResult dir _ _) -> dir) dependencies
      direct = S.map (\dir -> dir ++ "/unit.mlfci") locations
      supplies = S.nubBy (\x y -> eqString (modulePath x) (modulePath y)) (builtin : S.concatMap inputsOf dependencies)
      builtinPath = modulePath builtin
      eligibleLocalLibrary =
        allowCanonicalLibraryScope
          && S.not (M.isRelease pkg)
          && S.not (installedMode (config b))
          && S.isNothing target
          && eqString kind "library"
          && eqString entry ""
      closureManifests =
        if eligibleLocalLibrary
          then localLibraryClosure (graph b) pkg
          else Nothing
  (useCanonicalLibraryScope, depManifests) <- case closureManifests of
    Nothing -> ioReturn (False, [])
    Just depPaths -> do
      let allPaths = M.packagePath pkg : depPaths
      canonPaths <- S.mapM canonicalPath allPaths
      ioReturn (S.eqList eqString allPaths canonPaths, depPaths)
  -- Plain MLF checks never invoke the C preprocessor. Keep the
  -- configured compiler for every CPP input, including the state lock.
  scopeClang <- if S.isNothing scheduled then ioReturn (J.get "clang" (tools b))
    else do
      let profile = M.crateSourceProfile (graph b) pkg target
      prepared <- S.mapM (\m -> prepareCrateSource b profile (M.moduleSource m)) modules
      ioReturn (if S.any M.preparedUsesCpp prepared then J.get "clang" (tools b) else J.Null)
  let scopeWorkspace =
        if useCanonicalLibraryScope
          then M.packagePath pkg
          else M.packagePath (M.rootPackage (graph b))
      baseConfigKey =
        info
          [ ("compiler", J.get "compiler" (tools b)),
            ("workspace", J.str scopeWorkspace),
            ("package", J.str (M.packagePath pkg)),
            ("identity", J.str identity),
            ("entry", J.str entry),
            ("profile", J.str (M.sourceProfileCacheKey (M.crateSourceProfile (graph b) pkg target))),
            ("clang", scopeClang),
            ("no-prelude", J.Boolean noPrelude)
          ]
      versionedConfigKey =
        if useCanonicalLibraryScope
          then
            J.set
              "scope-version"
              (J.str "local-library-v2")
              (J.set "dependency-manifests" (J.stringArray depManifests) baseConfigKey)
          else baseConfigKey
      configKey =
        if allowed
          then J.set "allow-prelude-module" (J.Boolean True) versionedConfigKey
          else versionedConfigKey
  stable <- fingerprint b configKey
  let path = cacheDirectory b ++ ("/.module-state/" ++ stable)
      keyLock = cacheDirectory b ++ ("/.locks/modules-" ++ stable)
      prefix = path ++ "/unit"
      spec = path ++ "/crate.spec"
      plan = path ++ "/steps"
      -- Only the builtin is provisioned relative to this cache. Bind its
      -- compiler directory and both digests here. The physical path still
      -- enters the PLAN-2 request, disk admission and LINK inventory.
      row item@(ModuleSupply (Graph.Installed name _ pin _ _) co _) =
        if S.isJust scheduled && eqString name Artifact.builtinCrateIdentity
          then pack [name,J.getText "sha256" "" (J.get "compiler" (tools b)),pin,co]
          else pack [moduleRecord item,co]
      run = do
        (ordered,base,prepared) <- checkedCrateInputsForWithPermission b pkg target identity entry modules locations noPrelude allowed
        -- A dependency can run between the initial snapshot and this read.
        -- Check the raw sources before accepting a cache hit or compiling.
        O.require (scheduledSourcesMatch b pkg base) ("changed scheduled module source: " ++ identity)
        disabled <- nonIncrementalCrateMode b
        O.require (S.not (S.null ordered)) "empty module check"
        let names = S.map M.moduleName ordered
            implicit = Just builtinPath
            root dir files proof = ModuleSupply
              (Graph.Installed identity (dir ++ "/unit.mlfci") (J.getText "unit.mlfci" "" files) direct implicit)
              (J.getText "unit.mlfco" "" files) proof
            inventory dir files = S.snoc supplies (root dir files Nothing)
            inputs = case handoff of
              Nothing -> checkInputs
              Just (FactoryPlan _ plan _) -> J.set "factory-plan" plan checkInputs
            checkInputs = J.set "module_request" (obj2 "scope" (J.str stable) "providers" (J.stringArray (S.map row supplies))) base
            source (m,prep) = (M.moduleName m,preparedSourcePath path m prep,M.preparedSyntax prep,M.preparedStagedDigest prep)
            locationsOf (name,file,_,_) = pack [name,file]
            rows = S.map source prepared
            fields = ["MLF-CRATE-1",identity,entry,if noPrelude then "true" else "false",
                         pack (S.map locationsOf rows),pack direct,path ++ "/queries",
                         stringSlice builtinPath 0 (stringLength builtinPath - 6)]
            unit = pack (if allowed then S.snoc fields Crate.basePermission else fields)
            steps = pack ["MLF-CRATE-PLAN-2",pack (S.map moduleRecord supplies),""]
        request <- Session.moduleRequestDigest steps unit rows
        -- Retain the checked snapshot across the cache unlock. The path
        -- alone cannot identify the report of this invocation.
        saved <- stToIO (newSTArray 1 Nothing)
        let qualify fresh dir stamp = do
              same <- validHandoff handoff (cacheDirectory b ++ "/" ++ J.getText "key" "" stamp) "native-report.json" dir stamp
              if same
                then validateModuleCrate fresh witness identity names inputs disabled request inventory (cacheDirectory b)
                  (\validated -> stToIO (writeSTArray saved 0 (Just validated))) dir stamp
                else ioReturn False
            validate dir = do
              stamp <- readProofJson (dir ++ "/artifact.json")
              (fresh,advance) <- qualifySource b request dir
              ok <- S.maybe (ioReturn False) (qualify fresh dir) stamp
              if ok then advance else clearLocal b
              ioReturn ok
            -- Check the raw bytes of the expected text files before decoding
            -- either one. The graph reader checks both binary images during
            -- admission. Only a fully qualified stamp seeds this schedule.
            hit key dir = do
              stamp <- readProofJson (dir ++ "/artifact.json")
              case stamp of
                Just value@(J.Object _) ->
                  if J.equal (J.get "key" value) (J.str key)
                    then case J.get "files" value of
                      files@(J.Object _) -> do
                        let texts = if disabled then ["unit.pin"] else ["unit.pin","unit.queries"]
                            expected name = (dir ++ ("/" ++ name),J.get name files)
                            exists name = fileExists (dir ++ ("/" ++ name))
                        present <- S.mapM exists ["unit.mlfci","unit.mlfco"]
                        matched <- validDependencyFiles (J.Object (S.map expected texts))
                        if S.not (S.and present && matched) then ioReturn False else do
                          ok <- qualify Nothing dir value
                          if ok then seedArtifactCache b dir value else ioReturn ()
                          ioReturn ok
                      _ -> ioReturn False
                    else ioReturn False
                _ -> ioReturn False
            produce destination work = StepIO (do
              writeHandoff handoff destination "native-report.json" work
              case checkedTarget of
                Nothing -> ioReturn (compile destination work)
                Just checked -> do
                  stageCheckedTarget disabled checked work
                  _ <- copyInstalledFile (artifactPath checked) (J.get "files" checked) "unit.pin" (work ++ "/unit.pin")
                  moduleSourceCheck prepared
                  ioReturn (StepDone ()))
            compile destination work = StepIO (do
              awaitSource b disabled destination request spec prefix work
              O.mkdir path
              _ <- stagePreparedSources path prepared
              let switches = if disabled then ["--no-incremental"] else []
                  args = "build" : S.append switches
                    ["--emit","checked-modules","--print-module-pins","--steps",plan,spec,"-o",prefix]
              O.writeAtomic spec unit
              O.writeAtomic plan steps
              let takePair = do
                    let files = if disabled then [".mlfci",".mlfco"] else [".mlfci",".mlfco",".queries"]
                    S.mapM_ (\suffix -> O.copy (prefix ++ suffix) (work ++ ("/unit" ++ suffix))) files
                    moduleSourceCheck prepared
                    ioReturn (StepUnlock (prefix ++ ".lock") (ioReturn (StepDone ())))
              ioReturn (bindStep (runCompilerCommandStep b (M.packageRoot pkg) args (work ++ "/unit.pin"))
                (\() -> ioReturn (StepLock (prefix ++ ".lock") "" takePair))))
            action = cachedCheckedResultUsingStep True (moduleSourceCheck prepared) hit b "checked-modules" inputs validate produce
        next <- case prior of
          Nothing -> ioReturn action
          Just (receipt,rep) -> do
            key <- fingerprint b (obj2 "kind" (J.str "checked-modules") "inputs" inputs)
            let dir = cacheDirectory b ++ ("/" ++ key)
            O.require (eqString (artifactPath receipt) dir && eqString (importPath receipt) dir &&
              eqString (J.getText "kind" "" receipt) "checked-modules" &&
              eqString (J.getText "key" "" receipt) key && verifyCachedProvenance rep receipt)
              ("wrong module prerequisite: " ++ identity)
            O.require (eqString (J.getText "receipt" "" receipt) (dir ++ "/artifact.json") &&
              S.not (J.has "import_artifact" receipt)) ("wrong module receipt: " ++ identity)
            moduleSourceCheck prepared
            ok <- hit key dir
            O.require ok ("changed module prerequisite: " ++ identity)
            O.require (S.not (J.has "factory" receipt) || eqString kind "library") "unexpected target factory"
            ioReturn (StepDone receipt)
        ioReturn (bindStep next (\result -> do
          let dir = J.getText "artifact" "" result
              hit = J.getBool "cached" False result
              current = if hit then "outer-hit" else if disabled then "disabled" else "compiled"
              summary = info [("crate",J.str identity),("artifact",J.str dir),("status",J.str current),
                              ("incremental",J.Boolean (S.not disabled)),("objects_verified",J.Boolean True)]
          validated <- stToIO (readSTArray saved 0)
          case validated of
            Nothing -> O.fatal "missing checked module publication"
            Just (location,files,report,proof,surfaces) -> do
              O.require (eqString dir location && J.equal files (J.get "files" result)) "changed checked module publication"
              let detail = if hit || disabled then summary else J.set "report" report summary
                  published = S.snoc supplies (root location files (Just proof))
                  checked = ModuleResult dir published surfaces
                  ordinary = case scheduled of
                    Nothing -> Nothing
                    Just (label,_,_) -> Just (moduleCrateReport label dir hit disabled detail)
                  reported = case ordinary of
                    Nothing -> result
                    Just line -> J.set "crates" (J.Array [line]) (J.set "module_checks" (J.Array [detail]) result)
              case prior of
                Just (_,rep) -> do
                  O.require (J.equal result reported) ("wrong module work report: " ++ identity)
                  case rep of
                    Just worker -> do
                      let expected = if eqString kind "library"
                            then [J.set "stage" (J.str "check") (Mode.json (libraryCheckDecision identity (M.isRelease pkg) hit))]
                            else []
                      let builds = case J.get "factory" result of
                            J.Object _ -> S.append (J.values (J.get "builds" result)) (J.values (J.get "builds" (J.get "factory" result)))
                            _ -> J.values (J.get "builds" result)
                      O.require (J.equal (J.getOr "dependency_modes" (J.Array []) worker) (J.Array expected) &&
                        J.equal (J.get "builds" worker) (J.Array builds)) ("wrong module check provenance: " ++ identity)
                    _ -> ioReturn ()
                  ioReturn (StepDone (checked,result))
                Nothing -> do
                  offerSource b hit location published
                  record b "module_checks" detail
                  case ordinary of
                    Nothing -> ioReturn ()
                    Just line -> record b "crates" line
                  ioReturn (StepUnlock keyLock (ioReturn (StepDone (checked,reported))))))
  -- The scope lock is independent of the input digest. It covers staging,
  -- execution and receipt validation for edits sharing the same output.
  -- Only the child takes P then Q while it runs. Take P again for transfer.
  case prior of
    Nothing -> ioReturn (StepLock keyLock path run)
    Just _ -> run

-- Only the isolated build selects this path. No request, result or
-- environment setting can activate it in the shipping tools.
modulePreview :: Bool
modulePreview = False

moduleJob job = modulePreview && J.getBool "module-artifacts" False job &&
  S.elem eqString (J.getText "link-mode" "" job) ["ir","native"]

factoryTarget b = modulePreview && J.equal
  (J.get "export_abi" (J.getObject "native-crate-target" (tools b))) (J.str NativeCrate.isolatedABI)

-- A plan is derived from independently admitted factories. The retained
-- request records stable inputs. Only the transient report sink changes
-- while the compiler is writing its atomic publication.
data FactoryPlan = FactoryPlan J.Json J.Json String

factoryFiles :: [String]
factoryFiles = ["native-target.json","native-plan.json","native-request.json"]

jsonDigest value = ioBind (byteArrayFromString (J.render value ++ "\n")) byteArrayDigest

factoryPlan b rows = do
  O.require (factoryTarget b) "missing scheduled factory ABI"
  let target = J.get "native-crate-target" (tools b)
  digest <- jsonDigest target
  let plan = info [("format",J.str Native.pinnedPlanFormat),("target_sha256",J.str digest),
                   ("dependencies",J.Array (S.map (J.get "pinned") (S.filter eligibleNative rows)))]
  pin <- jsonDigest plan
  ioReturn (FactoryPlan target plan pin)

factoryRequest (FactoryPlan _ plan pin) dir report =
  let rows = S.map (\v -> J.object [("pinned",v)]) (J.values (J.get "dependencies" plan))
   in programRequestFor (dir ++ "/native-target.json") (dir ++ "/native-plan.json") pin rows report

factoryDocuments spec@(FactoryPlan target plan _) dir report =
  S.zip factoryFiles [target,plan,factoryRequest spec dir report]

writeHandoff offer dir report work = case offer of
  Nothing -> ioReturn ()
  Just spec -> S.mapM_ (\(name,value) -> J.write (work ++ "/" ++ name) value) (factoryDocuments spec dir report)

validHandoff offer dir report work stamp = case offer of
  Nothing -> ioReturn True
  Just spec -> do
    let verify (name,value) = do
          expected <- jsonDigest value
          actual <- Native.digestFile (work ++ "/" ++ name)
          ioReturn (J.equal (J.str expected) (J.get name (J.getObject "files" stamp)) &&
            S.either (\_ -> False) (eqString expected) actual)
    checked <- S.mapM verify (factoryDocuments spec dir report)
    ioReturn (S.and checked)

moduleCrateReport identity dir hit disabled detail =
  let source = if hit then "crate-artifact" else if disabled then "non-incremental" else "checked-modules"
      queries = info [("outer_cached",J.Boolean hit),("incremental",J.Boolean (S.not disabled)),
                      ("query_tracking",J.str (if disabled then "disabled" else "enabled")),
                      ("cache_source",J.str source)]
   in info [("crate",J.str identity),("metadata",J.str (dir ++ "/unit.mlfci")),
            ("outer_cached",J.Boolean hit),("query_report",J.str (if disabled then "" else dir ++ "/unit.queries")),
            ("queries",queries),("identity",J.get "crate" detail)]

-- Build or reopen exactly the native product of this graph. The inputs,
-- symbol, key and installation context are never derived from its receipt.
moduleFactory b providers result@(ModuleResult _ supplies _) prior reuse = do
  (root,_,context) <- moduleBindings providers result
  let owner = moduleCrate root
      abi = NativeCrate.isolatedABI
      proof = moduleCheckedFiles supplies
  O.require (factoryTarget b) "wrong module factory target"
  requireScheduledFiles b proof
  (plan,inputs) <- factoryInputs b root supplies context
  key <- fingerprint b (obj2 "kind" (J.str nativeLibraryKind) "inputs" inputs)
  symbol <- nativeSymbolFor b abi owner
  let dir = cacheDirectory b ++ "/" ++ key
      produce = buildLibraryStep (Just (plan,Nothing)) True Nothing b (modulePath root) inputs J.Null J.Null J.Null
      readFactory = cachedNativeObjectFor abi dir key inputs symbol
      pin row = pinnedFactory supplies root inputs row
      actual row receipt = do
        requireScheduledFiles b proof
        ioReturn (StepDone (pin row,receipt))
      build = bindStep produce (\receipt -> actual (J.get "installed" receipt) receipt)
      -- A serial LLVM check hit can use an already admitted library
      -- without executing a producer action. A miss still runs the action.
  case prior of
      Just (receipt,rep) -> case receipt of
        J.Null -> do
          O.require (S.isNothing rep && reuse) "missing scheduled factory result"
          admitted <- ioBind readFactory (S.either O.fatal ioReturn)
          actual admitted J.Null
        _ -> do
          O.require (J.equal (J.get "inputs" receipt) inputs && J.equal (J.get "identity" receipt) (J.str symbol) &&
            eqString (artifactPath receipt) dir && eqString (J.getText "key" "" receipt) key &&
            eqString (J.getText "kind" "" receipt) nativeLibraryKind &&
            verifyCachedProvenance rep receipt) "different factory receipt"
          valid <- cachedValidActionResult b receipt
          O.require valid "invalid scheduled factory"
          admitted <- ioBind readFactory (S.either O.fatal ioReturn)
          O.require (J.equal (J.get "installed" receipt) admitted) "changed scheduled factory"
          actual admitted receipt
      Nothing -> if reuse
        then do
          ready <- readFactory
          case ready of
            Left _ -> ioReturn build
            Right admitted -> actual admitted J.Null
        else ioReturn build

moduleReadBuiltin b producer = do
  let fixed = case builderPreludes b of
        Just (_,BuiltinSource source) -> if installedMode (config b) then Nothing else source ()
        Nothing -> Nothing
      witness () = S.mapOptional S.fst fixed
      readBuiltin prefix = do
        let ci = prefix ++ ".mlfci"
        expected <- case witness () of
          Just checked -> ioReturn (Builtin.interface checked)
          Nothing -> ioBind (S.either O.fatal ioReturn Artifact.builtinPrelude)
            (S.compose ioReturn Artifact.objectInterface)
        actual <- ioBind (Artifact.readInterface ci) (S.either O.fatal ioReturn)
        O.require (Artifact.sameAdmittedInterface expected actual) "different module Prelude"
        ioReturn (Right ci)
      install = if producer then Crate.ensureBuiltinWith fixed else readBuiltin
  -- The ordinary cold-split decision precedes this preparation. Keep
  -- this pair under the query root so eviction also restores cold checks,
  -- separate from both legacy queries and the explicit installed store.
  moduleBuiltinUsing producer "/.queries/module-prelude/" install witness b

-- One coordinator owns preparation, including graphs with zero or
-- multiple source roots. No worker may repair a missing publication.
prepareModuleJobs b jobs =
  if S.any moduleJob jobs
    then do
      _ <- moduleReadBuiltin b True
      ioReturn ()
    else ioReturn ()

moduleNativeId library = "native-" ++ O.drop 8 library

moduleSources = S.filter (\p -> S.not (S.null (M.packageModules p)))

moduleDependencies g p target noPrelude =
  S.nubBy eqString (S.map (\q -> libraryJobId q noPrelude) (moduleSources (S.append (M.targetDependencies g p target) [p])))

moduleJson m = info [("name",J.str (M.moduleName m)),("owner",J.str (M.moduleOwner m)),
                     ("source",J.str (M.moduleSource m)),("imports",J.stringArray (M.moduleImports m))]

moduleInputs done ids = S.mapM (\key -> case S.lookup eqString key done of
  Just value -> ioReturn value
  Nothing -> O.fatal ("missing scheduled module input: " ++ key)) ids

moduleLibraryStep b builtin pkg noPrelude deps prior =
  localModuleStep (Just (M.crateIdentity pkg "library",Nothing,Nothing)) prior False b builtin pkg Nothing
    "library" "" (M.packageModules pkg) deps noPrelude

-- Only previously published results enter this traversal. Reuse a diamond
-- within this one action, never a proof from another job or invocation.
moduleParents b builtin lookupReceipt noPrelude native separate sources = do
  let g = graph b
      readNode state@(done,_) pkg =
        let key = libraryJobId pkg noPrelude
         in case S.lookup eqString key done of
              Just _ -> ioReturn state
              Nothing -> do
                (earlier,providers) <- S.foldM readNode state (moduleSources (M.directPackages g pkg))
                deps <- moduleInputs earlier (libraryDependencyIds g pkg noPrelude)
                pair <- lookupReceipt key
                checked <- moduleLibraryStep b builtin pkg noPrelude deps (Just pair)
                (result@(ModuleResult dir _ _),receipt) <- runBuildStepSerial b checked
                next <- if native
                  then do
                    let split = separate key
                    provider <- if split then lookupReceipt (moduleNativeId key)
                      else ioReturn (J.get "factory" receipt,Nothing)
                    let reuse = S.not split && S.not (directBackend (config b)) && J.getBool "cached" False receipt
                    step <- moduleFactory b providers result (Just provider) reuse
                    (row,_) <- runBuildStepSerial b step
                    ioReturn ((dir,row) : providers)
                  else ioReturn providers
                ioReturn ((key,result) : earlier,next)
  S.foldM readNode ([],[]) sources

moduleAction b lookupReceipt row = do
  step <- moduleStep b lookupReceipt row Nothing
  ioReturn (bindStep step (\(receipt,_) -> ioReturn (StepDone receipt)))

verifyModuleJob b lookupReceipt row res rep = do
  check <- moduleStep b lookupReceipt row (Just (res,rep))
  (_,anchor) <- runBuildStepSerial b check
  ioReturn anchor

moduleStep b lookupReceipt row prior = do
  let g = graph b
      root = M.rootPackage g
      kind = J.getText "kind" "" row
      identity = J.getText "id" "" row
      ids = J.getStrings "dependencies" row
      split = J.getBool "split-factories" False row
      native = eqString (J.getText "link-mode" "" row) "native"
      library = eqString kind "library"
      factory = eqString kind "native"
      checking = eqString kind "target-check"
      targetJob = eqString kind "target"
      assembly = eqString kind "assemble"
      emit = eqString kind "emit"
  O.require (moduleJob row && S.isNothing (localCell b) && S.not (installedMode (config b)) &&
    scheduledModules b (J.getText "link-mode" "" row)) "unsupported module job context"
  builtin@(ModuleBuiltin prelude _) <- moduleReadBuiltin b False
  if library || factory
    then do
      let pkg = M.packageAt g (M.packageId g (J.getText "package" "" row))
          noPrelude = J.getBool "no-prelude" False row
          key = libraryJobId pkg noPrelude
          deps = libraryDependencyIds g pkg noPrelude
          separated = J.getBool "native-pipelined" False row
          withFactories = native && S.not separated
          upstream = if J.has "split-providers" row then J.getStrings "split-providers" row else []
          separate dep = split || S.elem eqString dep upstream
          extra = if separated then [] else S.map moduleNativeId (S.filter separate deps)
          checked = if S.null extra then S.not (J.has "checked-dependencies" row)
            else S.eqList eqString (J.getStrings "checked-dependencies" row) deps
      O.require (S.null upstream || (native && library && S.not split)) "unexpected split providers"
      O.require (if factory
          then native && split && eqString identity (moduleNativeId key) &&
            eqString (J.getText "library" "" row) key && S.eqList eqString ids (key : S.map moduleNativeId deps)
          else eqString identity key && separated == split && (S.not split || native) && checked &&
            S.eqList eqString ids (S.append deps extra))
        "wrong module library schedule"
      (done,providers) <- moduleParents b builtin lookupReceipt noPrelude withFactories separate (moduleSources (M.directPackages g pkg))
      dependencies <- moduleInputs done deps
      saved <- if factory then ioBind (lookupReceipt key) (S.compose ioReturn Just) else ioReturn prior
      step <- moduleLibraryStep b builtin pkg noPrelude dependencies saved
      ioReturn (bindStep step (\(result,receipt) -> do
        let hit = J.getBool "cached" False receipt
            reuse = S.not factory && S.not (directBackend (config b)) && hit
            previous = if factory then prior else S.mapOptional (\_ -> (J.get "factory" receipt,Nothing)) prior
        if library && S.isNothing prior
          then recordDependencyMode b "check" (libraryCheckDecision (M.crateIdentity pkg "library") False hit)
          else ioReturn ()
        if S.not withFactories
          then do
            O.require (S.not (J.has "factory" receipt)) "unexpected factory in library check"
            ioReturn (StepDone (receipt,Nothing))
          else do
            next <- moduleFactory b providers result previous reuse
            ioReturn (bindStep next (\(_,product) -> do
              let output = if factory then product else J.set "factory" product receipt
              ioReturn (StepDone (output,Nothing))))))
    else do
      let targetId = if targetJob then identity else if checking then O.drop 6 identity else J.getText "crate" "" row
          label = O.drop 7 targetId
          name = O.drop 2 label
          targetKind = "target-" ++ name
          owner = M.crateIdentity root targetId
          legacy = M.crateIdentity root targetKind
          checkId = "check-" ++ targetId
          join = J.has "checked-target" row && targetJob
          emission = "emit-" ++ label
          link = "link-" ++ label
          expectedProfile = pgoForTarget b root name
      O.require ((O.starts "target-e-" targetId || O.starts "target-t-" targetId) &&
        J.equal (J.get "profile" row) expectedProfile) "wrong module target identity"
      target <- case M.packageTargetForCrate root targetKind owner of
        Nothing -> O.fatal "unknown scheduled module target"
        Just t -> ioReturn t
      (entry,modules) <- M.targetCrateModules g root target
      let noPrelude = J.getBool "no-prelude" False target
          sources = moduleSources (S.append (M.targetDependencies g root target) [root])
          deps = moduleDependencies g root target noPrelude
          full = if split then S.append deps (S.map moduleNativeId deps) else deps
          declared = if checking then deps else if join then checkId : full else full
          downstream = emit || assembly
          validCompile = S.eqList eqString ids declared &&
            eqString (J.getText "name" "" row) name && eqString (J.getText "entry" "" row) entry &&
            J.equal (J.get "modules" row) (J.Array (S.map moduleJson modules)) &&
            eqString (J.getText "codegen-identity" "" row) owner &&
            J.getBool "no-prelude" False row == noPrelude &&
            (S.not (split && S.not (S.null deps)) || S.eqList eqString (J.getStrings "checked-dependencies" row) deps) &&
            (S.not checking || (split && eqString identity checkId)) &&
            (S.not join || (split && eqString (J.getText "checked-target" "" row) checkId))
      O.require (if checking || targetJob then validCompile else
        if emit then eqString identity emission && S.eqList eqString ids [targetId] &&
          eqString (J.getText "identity" "" row) owner
        else assembly && eqString identity ("assemble-" ++ label) && S.eqList eqString ids [targetId,emission,link] &&
          eqString (J.getText "emitted" "" row) emission && eqString (J.getText "linked" "" row) link &&
          J.equal (J.get "target" (J.get "selection" row)) target &&
          eqString (J.getText "name" "" (J.get "selection" row)) name)
        "wrong scheduled module target"
      let wantNative = native && S.not checking
      (done,providers) <- moduleParents b builtin lookupReceipt noPrelude wantNative (\_ -> split) sources
      dependencies <- moduleInputs done deps
      let check offer staged saved = localModuleStep (Just (legacy,offer,staged)) saved False b builtin root
            (Just target) targetId entry modules dependencies noPrelude
      staged <- if join
        then do
          receipt <- lookupReceipt checkId
          again <- check Nothing Nothing (Just receipt)
          (_,unit) <- runBuildStepSerial b again
          ioReturn (Just unit)
        else ioReturn Nothing
      let inputsOf (ModuleResult _ rows _) = rows
          closure = S.nubBy (\x y -> eqString (modulePath x) (modulePath y)) (prelude : S.concatMap inputsOf dependencies)
      offer <- if wantNative
        then do
          rows <- S.mapM (moduleProvider providers) closure
          spec <- factoryPlan b rows
          ioReturn (Just spec)
        else ioReturn Nothing
      previous <- if downstream then ioBind (lookupReceipt targetId) (S.compose ioReturn Just) else ioReturn prior
      step <- check offer staged previous
      ioReturn (bindStep step (\(result@(ModuleResult dir supplies _),receipt) -> do
        let proof = moduleCheckedFiles supplies
        let deliver action = ioReturn (bindStep action (\output -> do
              requireScheduledFiles b proof
              ioReturn (StepDone (output,Nothing))))
        if targetJob && S.isJust prior
          then do
            (installed,meta,body,choices) <- emissionPlan native providers result
            inputs <- programInputs b offer installed (directCrate b legacy) dir meta body choices
            let anchor = ModuleAnchor name target dir proof offer (S.fromMaybe [] choices) inputs
            ioReturn (StepDone (receipt,Just anchor))
          else if S.not downstream
            then ioReturn (StepDone (receipt,Nothing))
            else do
              requireScheduledFiles b proof
              if emit
                then do
                  (installed,meta,body,choices) <- emissionPlan native providers result
                  deliver (emitProgramUsing offer installed b legacy dir meta body choices)
                else do
                  (emitted,_) <- lookupReceipt emission
                  (linked,_) <- lookupReceipt link
                  deliver (assembleStep (Just proof) b root name target dir (importPath emitted) (importPath linked) expectedProfile)))


-- Only the empty-cache publication walk carries this value. It comes
-- from re-admitting the target using the schedule and checked parents,
-- never from decoding the target, worker or emission stamp as a plan.
data ModuleAnchor = ModuleAnchor String J.Json String J.Json (Maybe FactoryPlan) [J.Json] J.Json

programInputs b handoff installed direct crate metadataHash objectHash choices = do
  let basis = info [("compiler",J.get "compiler" (tools b)),("crate-path",J.str crate),
                    ("metadata",J.str metadataHash),("object",J.str objectHash),("abi",J.str "compact-bdwgc-v1")]
      inputs = case choices of
        Nothing -> basis
        Just rows -> J.set "dependency-artifacts" (J.Array (S.map nativeChoiceKey rows)) basis
  configured <- case installed of
    Nothing -> ioReturn inputs
    Just (plan,_,context) -> do
      digest <- fingerprint b (J.str plan)
      -- Whole-program LLVM IR has no factory or object target. Bind
      -- Clang where it is used, at object generation and native link.
      let configured = if S.isNothing choices && S.not direct
            then inputs else J.set "target" (J.get "native-crate-target" (tools b)) inputs
          scoped = J.set "installation" context configured
      ioReturn (J.set "installed-plan" (J.str digest) scoped)
  let keyed = if S.isJust handoff then J.set "scheduled-factory" (J.Boolean True) configured else configured
  objectInputs b direct keyed

emissionPlan native providers result@(ModuleResult dir supplies _) = do
  (unit,choices,context) <- if native
    then moduleBindings providers result
    else do
      (meta,_) <- moduleRoot result
      ioReturn (meta,[],J.str "checked-ir-v1")
  let meta = modulePath unit
      proof = moduleCheckedFiles supplies
      digest f = J.getText f "" proof
      plan = checkedLinkPlan native supplies
  ioReturn (Just (plan,proof,context),digest meta,digest (Artifact.objectPath meta),if native then Just choices else Nothing)

requireProduct b kind inputs receipt = do
  key <- fingerprint b (obj2 "kind" (J.str kind) "inputs" inputs)
  requireProductKey b kind inputs key receipt

requireProductKey b kind inputs key receipt = do
  let dir = cacheDirectory b ++ "/" ++ key
  O.require (eqString (J.getText "kind" "" receipt) kind && J.equal (J.get "key" receipt) (J.str key) &&
    eqString (artifactPath receipt) dir && eqString (importPath receipt) dir &&
    eqString (J.getText "receipt" "" receipt) (dir ++ "/artifact.json") &&
    S.not (J.has "import_artifact" receipt)) ("wrong scheduled artifact: " ++ kind)
  stamp <- cachedReadJson b (dir ++ "/artifact.json")
  O.require (J.equal inputs (J.get "inputs" stamp) && J.equal (J.get "files" receipt) (J.get "files" stamp))
    ("different scheduled inputs: " ++ kind)

-- The same input builders serve production and verification. This
-- continuation can neither acquire a producer lock nor run the action.
scheduledProduct previous b kind inputs produce = case previous of
  Nothing -> cachedResultStep b kind inputs produce
  Just receipt -> StepIO (do
    requireProduct b kind inputs receipt
    ioReturn (StepDone receipt))

-- The producer and coordinator use the same target, flags, input
-- fingerprint and header discovery. Never infer a fallback from a
-- worker file list. Probe once on the coordinator, not once per link.
probeRuntimeArchives b root probeDir runtime =
  let system = J.getText "system" "" (tools b)
      machine = J.getText "machine" "" (tools b)
      gmp = J.get "gmp" (tools b)
      flags = RuntimeLibs.compileFlags system machine (J.getStrings "flags" gmp)
   in RuntimeLibs.verify root probeDir (clang b) runtime flags gmp system machine

moduleRuntime b row = do
  let profile = J.get "profile" row
  O.require (J.equal profile J.empty) "unexpected scheduled runtime profile"
  (inputs,_,runtime,source) <- runtimeInputs b profile
  let pin kind request bindings archives = do
        key <- fingerprint b (obj2 "kind" (J.str kind) "inputs" request)
        ioReturn (ModuleRuntime kind request key bindings archives)
      records deps = [J.Object [("bindings",deps)]]
  active <- hasRuntimeLibsActive b
  if S.not active then pin "runtime object" source [] Nothing
    else do
      let sibling = O.join (O.parent (O.parent (compiler b))) "lib/mlf-runtime"
          explicit = J.getText "runtime-libs" "" (config b)
          root = if eqString explicit "" then sibling else explicit
      selected <- probeRuntimeArchives b root (directory b ++ "/runtime-libs-probe") runtime
      case selected of
        Left _ -> do
          deps <- targetHeaders b
          pin "runtime object" (J.set "runtime-header-bindings" deps source) (records deps) Nothing
        Right libs -> do
          let deps = RuntimeLibs.verifiedHeaderBindings libs
              request = runtimeArchiveInputs inputs (RuntimeLibs.verifiedFingerprint libs) deps
                (RuntimeLibs.verifiedCoreSha libs) (RuntimeLibs.verifiedSysSha libs)
          pin "runtime archives" request (records deps) (Just (root,libs))

verifyModuleRuntime b (ModuleRuntime kind inputs key bindings archives) result report = do
  O.require (verifyCachedProvenance (Just report) result &&
    J.equal (J.getOr "runtime_header_bindings" (J.Array []) report) (J.Array bindings)) "invalid runtime provenance"
  S.mapM_ (verifyDepBindingsWith b) bindings
  requireProductKey b kind inputs key result
  let files = J.get "files" result
  case archives of
    Nothing -> O.require (J.has "runtime.o" files && S.length (J.items files) == 1) "unexpected runtime files"
    Just (root,libs) -> do
      let core = RuntimeLibs.verifiedCoreSha libs
          sys = RuntimeLibs.verifiedSysSha libs
          expected = RuntimeLibs.verifiedManifest libs
      manifest <- J.read (O.join root RuntimeLibs.manifestName)
      digest <- RuntimeLibs.digestString (J.render expected ++ "\n")
      actualCore <- fileDigest (O.join root RuntimeLibs.coreArchiveName)
      actualSys <- fileDigest (O.join root RuntimeLibs.sysArchiveName)
      O.require (J.equal manifest expected && eqString core actualCore && eqString sys actualSys &&
        J.equal files (info [(RuntimeLibs.coreArchiveName,J.str core),(RuntimeLibs.sysArchiveName,J.str sys),
          (RuntimeLibs.manifestName,J.str digest)])) "different runtime archive bindings"

verifyModuleProduct b lookupReceipt targets row receipt rep = do
  let kind = J.getText "kind" "" row
      identity = J.getText "id" "" row
      prefix = kind ++ "-"
      label = O.drop (stringLength prefix) identity
      targetId = "target-" ++ label
      emittedId = "emit-" ++ label
      objectId = "object-" ++ label
      linkId = "link-" ++ label
      root = M.rootPackage (graph b)
      expected ids = S.eqList eqString (J.getStrings "dependencies" row) ids
      readResult key = ioBind (lookupReceipt key) (S.compose ioReturn S.fst)
      path key = ioBind (readResult key) (S.compose ioReturn artifactPath)
      requireRow condition = O.require condition ("wrong scheduled product: " ++ identity)
      field key value = J.equal (J.get key row) (J.str value)
      native = eqString (J.getText "link-mode" "" row) "native"
  ModuleAnchor name target dir proof handoff rows inputs <- case Map.lookup compareString targetId targets of
    Just anchor -> ioReturn anchor
    Nothing -> O.fatal ("missing verified module target: " ++ targetId)
  let profile = pgoForTarget b root name
      direct = directCrate b (M.crateIdentity root ("target-" ++ name))
      product = artifactPath receipt
  requireRow (eqString identity (prefix ++ label) && native == S.isJust handoff &&
    J.equal profile (J.get "profile" row) && verifyCachedProvenance (Just rep) receipt)
  case kind of
    "emit" -> do
      requireRow (expected [targetId] && field "crate" targetId && field "identity" (M.crateIdentity root targetId))
      requireProduct b (if direct then "MLF object emission" else "LLVM emission") inputs receipt
      valid <- if native
        then validFactoryProgram handoff b direct inputs rows proof product
        else validModuleIR b direct inputs proof product
      requireRow valid
      inventory <- cachedReadJson b (product ++ "/native-dependencies.json")
      let modes = S.map (\decision -> J.set "stage" (J.str "link") (Mode.json (savedDecision decision)))
            (J.values (J.get "dependency_modes" inventory))
      requireRow (J.equal (J.Array modes) (J.getOr "dependency_modes" (J.Array []) rep))
    "object" -> do
      requireRow (expected [emittedId] && field "emitted" emittedId)
      emitted <- readResult emittedId
      let files = J.get "files" emitted
      if direct
        then do
          requireRow (eqString (J.getText "kind" "" receipt) "MLF object admission" &&
            eqString product (artifactPath emitted) && eqString product (importPath receipt) &&
            S.all (\k -> J.equal (J.get k receipt) (J.get k emitted)) ["key","receipt","files"])
          valid <- validDirectObjectFile b (product ++ "/program.o") (J.get "program.o" files)
          requireRow valid
        else requireProduct b "LLVM object" (llvmObjectInputs b profile (J.getText "program.ll" "" files)) receipt
    "link" -> do
      digest <- fingerprint b profile
      let runtimeId = "runtime-" ++ digest
      requireRow (expected [objectId,runtimeId,emittedId] && field "runtime" runtimeId &&
        field "emitted" emittedId && field "llvm" objectId)
      object <- path objectId
      runtime <- path runtimeId
      emitted <- path emittedId
      inventory <- cachedReadJson b (emitted ++ "/native-dependencies.json")
      let objects = J.values (J.get "objects" inventory)
      verifyNativeLink b objects
      _ <- runBuildStepSerial b (linkObjectsUsing (Just receipt) b object runtime profile objects)
      ioReturn ()
    "assemble" -> do
      let selection = J.get "selection" row
      requireRow (expected [targetId,emittedId,linkId] && field "emitted" emittedId &&
        field "linked" linkId && field "crate" targetId &&
        J.equal (J.get "name" selection) (J.str name) && J.equal (J.get "target" selection) target &&
        J.equal (J.get "binary" receipt) (J.str (executable b (product ++ "/program"))))
      emitted <- path emittedId
      linked <- path linkId
      _ <- runBuildStepSerial b (assembleUsing (Just receipt) (Just proof) b root name target dir emitted linked profile)
      ioReturn ()
    _ -> O.fatal "unexpected module product"

-- A target receipt is local to the explicitly selected private store. The
-- ordinary action cache contains products, never the authority to skip an
-- admission. A different path (even an alias) is a different request.
data TargetReceipt = TargetReceipt String String

optionalCheck :: forall a. IO a -> IO (Maybe a)
optionalCheck action = do
  result <- O.catchAnyFatal action
  case result of
    Right value -> ioReturn (Just value)
    Left _ -> ioReturn Nothing

targetStore b = do
  audit <- getEnv "MLF_DISK_AUDIT"
  root <- getEnv "MLF_CHECKED_STORE"
  let local = S.not (eqString audit "1") && S.not (eqString root "" || Host.hasNul root 0 || S.any M.isRelease (M.packages (graph b)))
  if S.not local then ioReturn Nothing else optionalCheck (do
    disabled <- nonIncrementalCrateMode b
    profile <- getEnv "MLF_CRATE_PROFILE"
    libs <- getEnv "MLF_RUNTIME_LIBS_DIR"
    active <- hasRuntimeLibsActive b
    O.require (S.not (disabled || active || J.has "windows" (tools b)) &&
      eqString profile "" && eqString libs "" && S.null (J.items (J.getObject "native-pgo" (config b))))
      "ineligible target receipt"
    kind <- OutputTransaction.pathKind root
    case kind of
      Right "directory" -> ioReturn ()
      _ -> O.fatal "no private target store"
    actual <- canonicalPath root
    let apart path = S.not (O.starts (path ++ "/") (root ++ "/") || O.starts (root ++ "/") (path ++ "/"))
    O.require (eqString root actual && O.isPosixAbsolute root && S.not (eqString root "/") &&
      S.all apart [cacheDirectory b,directory b,J.getText "build-directory" (directory b) (config b)])
      "target store overlaps a build directory"
    ioReturn root)

targetReceiptLimit :: Int
targetReceiptLimit = 8388608

targetReceipt b root request = do
  key <- fingerprint b (info [("request",request),("root",J.str root),("schema",J.str "installed-target-v1")])
  ioReturn (TargetReceipt (root ++ ("/target-v1-" ++ key)) key)

-- The only control record is a bounded ASCII digest under the private
-- root. Install the independently named payload before committing its pin.
-- A torn write or interleaved reader can only see the old complete receipt,
-- the new complete receipt or a miss. Never use a path from a public stamp.
readTargetBytes path cap = do
  paths <- OutputTransaction.plainOrAbsent path >>= Pair.need
  O.require (S.not (S.null paths)) "no target receipt"
  (err,bytes) <- readByteFileOrError path cap
  O.require (eqString err "") "cannot read target receipt"
  ioReturn bytes

-- The pin detects a torn update before parsing. Check the structure
-- independently before using the ordinary report accessors, which assume
-- well-typed, compiler-generated rows.
validTargetPayload doc =
  let object value = case value of J.Object _ -> True; _ -> False
      text value = case value of J.String _ -> True; _ -> False
      fields names row = S.all (\k -> text (J.get k row)) names
      hashes value = object value && S.all (S.compose validDigest S.snd) (J.items value)
      inventory = J.get "inventory" doc
      result = J.get "result" doc
      report = J.get "report" doc
      products = J.get "products" inventory
      directory = artifactPath result
      key = J.get "key" result
      build row = validDigest (J.get "key" row) && J.equal (J.get "cached" row) (J.Boolean True)
        && fields ["kind"] row && J.has (J.getText "key" "" row) products
      row name entry = case name of
        "builds" -> build entry
        "module_checks" -> fields ["artifact","crate"] entry &&
          J.equal (J.get "objects_verified" entry) (J.Boolean True)
        "dependency_modes" -> fields ["dependency","mode","reason","stage"] entry &&
          S.elem eqString (J.getText "mode" "" entry) ["native","ir","source","unused"]
        "codegen" -> S.all (\k -> S.not (J.has k entry) || text (J.get k entry))
          ["native_report","emission_path","metadata"] &&
          (S.not (J.has "queries" entry) || (object (J.get "queries" entry) && J.equal (J.get "outer_cached" (J.get "queries" entry)) (J.Boolean True)))
        "object_producers" -> fields ["emission_path"] entry
        "native_inputs" -> hashes (J.get "libraries" entry) && hashes (J.get "headers" entry)
        "runtime_header_bindings" -> True
        _ -> False
      section (name,values) = case values of
        J.Array rows -> S.all (\entry -> object entry && row name entry) rows
        _ -> False
   in object inventory && object products && object result && object report &&
      S.all (S.compose hashes S.snd) (J.items products) &&
      fields ["artifact","binary","receipt","kind"] result && validDigest key &&
      J.equal (J.get "binary" result) (J.str (directory ++ "/program")) &&
      J.equal (J.get "receipt" result) (J.str (directory ++ "/artifact.json")) &&
      hashes (J.get "files" result) && build result &&
      J.equal (J.get "commands" report) (J.Array []) && S.all section (J.items report) &&
      S.all (\k -> S.not (S.null (J.values (J.getOr k (J.Array []) report)))) ["module_checks","builds"] &&
      S.eqList eqString (S.sortBy compareString (M.keys products))
        (S.sortBy compareString (S.map (J.getText "key" "") (J.values (J.get "builds" report))))

readTargetReceipt (TargetReceipt path key) = do
  raw <- readTargetBytes path 64
  pin <- Bytes.strictUtf8 64 raw >>= Pair.need
  O.require (validDigest (J.str pin)) "invalid private target pin"
  bytes <- readTargetBytes (path ++ ("." ++ pin)) targetReceiptLimit
  actual <- byteArrayDigest bytes
  O.require (eqString pin actual) "changed private target record"
  body <- Bytes.strictUtf8 targetReceiptLimit bytes >>= Pair.need
  doc <- Pair.need (J.parse body)
  case doc of
    J.Object _ -> O.require (J.equal (J.get "request" doc) (J.str key)) "different target request"
    _ -> O.fatal "invalid target receipt"
  O.require (validTargetPayload doc) "invalid private target report"
  ioReturn doc

publishTargetReceipt (TargetReceipt path key) doc = do
  let body = J.render (J.set "request" (J.str key) doc) ++ "\n"
  O.require (stringUtf8Length body <= targetReceiptLimit) "target receipt too large"
  bytes <- byteArrayFromString body
  digest <- byteArrayDigest bytes
  pin <- byteArrayFromString digest
  let commit tmp file dataBytes = do
        Storage.writeRaw tmp dataBytes >>= Pair.need
        staged <- readTargetBytes tmp targetReceiptLimit
        same <- Storage.sameBytes dataBytes staged
        O.require same "changed private target staging file"
        _ <- OutputTransaction.plainOrAbsent file >>= Pair.need
        OutputTransaction.replace tmp file
  OutputTransaction.scratch (path ++ ".new-") (\dir -> do
    commit (dir ++ "/payload") (path ++ ("." ++ digest)) bytes
    commit (dir ++ "/pin") path pin)

-- Read only receipt rows already captured by finishCachedStep while the
-- action lock was held. Never promote a stamp read back from the public cache.
targetProducts b (ModuleBuiltin supplied _) report = do
  cache <- case cacheSlot b of
    Nothing -> ioReturn Nothing
    Just slot -> stToIO (readSTArray slot 0)
  let row entry = do
        let key = J.getText "key" "" entry
            path = cacheDirectory b ++ ("/" ++ (key ++ "/artifact.json"))
            saved = case cache of
              Just (ScheduleCache _ stamps _ _ _ _ _) -> Map.lookup compareString path stamps
              Nothing -> Nothing
        case saved of
          Nothing -> O.fatal "missing checked action stamp"
          Just stamp -> do
            O.require (J.equal (J.get "key" stamp) (J.str key)) "different action stamp"
            -- CPP can observe more than the raw source bytes. Always run
            -- its normal preparation and verification on the next build.
            if J.equal (J.get "kind" entry) (J.str "checked-modules")
              then do
                let sources = J.get "sources" (J.get "inputs" stamp)
                O.require (S.all (\(_,src) -> S.not (J.has "cpp" src)) (J.items sources))
                  "preprocessed target requires source preparation"
              else ioReturn ()
            hash <- ioBind (byteArrayFromString (J.render stamp ++ "\n")) byteArrayDigest
            ioReturn (key,J.set "artifact.json" (J.str hash) (J.get "files" stamp))
  products <- S.mapM row (J.values (J.get "builds" report))
  ioReturn (obj2 "builtin" (moduleCheckedFiles [supplied]) "products" (J.Object products))

-- A hit re-hashes every named product, including queries and reports. No
-- path in a public stamp is used to discover this inventory. Reject added
-- entries as well as missing files, nonregular leaves and directory aliases.
verifyTargetProducts b inventory result = do
  -- No digest from the producer's schedule can satisfy this pass.
  -- Reuse reads within the pass for the final action's closure check.
  fresh <- isolateBuffered b (directory b)
  let verify path = do
        paths <- OutputTransaction.plainOrAbsent path >>= Pair.need
        if S.null paths then ioReturn Nothing else cachedFileDigestMaybe fresh path
      check (key,files) = do
        O.require (validDigest (J.str key)) "invalid target product"
        let path = cacheDirectory b ++ ("/" ++ key)
        actual <- canonicalPath path
        O.require (eqString path actual) "different target product path"
        names <- O.entries path
        O.require (S.eqList eqString names (S.sortBy compareString (M.keys files))) "changed product inventory"
        valid <- validFilesWith verify path files
        O.require valid "changed target product"
  valid <- validDependencyFilesWith verify (J.get "builtin" inventory)
  O.require valid "changed target builtin"
  let products = J.get "products" inventory
      key = J.getText "key" "" result
  O.require (validDigest (J.str key) && J.has key products &&
    eqString (artifactPath result) (cacheDirectory b ++ ("/" ++ key))) "different target artifact"
  S.mapM_ check (J.items products)
  accepted <- cachedValidActionResult fresh result
  O.require accepted "changed target artifact"

-- A warm report records work performed by this invocation. Do not replay
-- compiler commands, transient paths or query counts from the producer.
targetHit report result =
  let cached row = J.set "cached" (J.Boolean True) row
      omit names row = J.Object (S.filter (\(k,_) -> S.not (S.elem eqString k names)) (J.items row))
      rows key use doc = if J.has key doc
        then J.set key (J.Array (S.map use (J.values (J.get key doc)))) doc
        else doc
      checked row = J.set "status" (J.str "outer-hit") (omit ["report"] row)
      producer row = cached (omit ["emitted_path"] row)
      generated row =
        if J.has "queries" row
          then
            let queries = S.foldl (\doc key -> J.set key (J.Boolean True) doc)
                  (J.get "queries" row) ["input_reused","optimized_reused","outer_cached"]
             in J.set "queries" (J.set "cache_source" (J.str "emission-artifact") queries) row
          else producer row
      retained = J.Object (S.filter (\(key,_) -> S.elem eqString key
        (O.words "builds module_checks codegen object_producers native_inputs runtime_header_bindings dependency_modes"))
        (J.items report))
      warm = rows "builds" cached (rows "module_checks" checked
        (rows "codegen" generated (rows "object_producers" producer retained)))
   in obj2 "report" (J.set "commands" (J.Array []) warm) "result" (rows "builds" cached (cached result))

nonIncrementalCrateMode :: Builder -> IO Bool
nonIncrementalCrateMode b =
  if J.has "incremental" (config b) && S.not (J.getBool "incremental" True (config b))
    then ioReturn True
    else do
      setting <- getEnv "MLF_INCREMENTAL"
      if eqString setting "0"
        then ioReturn True
        else
          if eqString setting "" || eqString setting "1"
            then ioReturn False
            else O.fatal ("invalid MLF_INCREMENTAL value (expected 0 or 1): " ++ setting)

compileCrateResultWithLibraryStep = compileCrateStep Nothing

compileCrateStep checkedTarget retained codegenIdentity b p kind entry modules dependencies noPrelude =
  compileCrateForTargetStep
    (M.packageTargetForCrate p kind (S.maybe "" S.fst codegenIdentity))
    checkedTarget
    retained
    codegenIdentity
    b
    p
    kind
    entry
    modules
    dependencies
    noPrelude

compileCrateForTargetStep maybeTarget checkedTarget retained codegenIdentity b p kind entry modules dependencies noPrelude =
  StepIO
    ( do
        let identity = M.crateIdentity p kind
            direct = directCrate b identity
            allowed = M.allowPreludeModule p kind
        (_, checkedInputs, preparedSources) <-
          checkedCrateInputsForWithPermission b p maybeTarget identity entry modules dependencies noPrelude allowed
        case checkedTarget of
          Nothing -> ioReturn ()
          Just receipt -> verifyCheckedTarget b p identity checkedInputs receipt
        inputs <- case codegenIdentity of
          Nothing -> ioReturn checkedInputs
          Just (_, rows) -> do
            generated <- objectInputs b direct (J.set "emission" (J.str (emission direct (S.not (S.null rows)))) checkedInputs)
            ioReturn
              ( if S.null rows
                  then generated
                  else J.set "native-plan" (J.Array (S.map nativeChoiceKey rows)) generated
              )
        noInc <- nonIncrementalCrateMode b
        let queries =
              ( cacheDirectory b
                  ++ ( "/.queries/"
                         ++ (identity ++ ("/" ++ J.getText "sha256" "" (J.get "compiler" (tools b))))
                     )
              )
        let builtin =
              ( cacheDirectory b
                  ++ ( "/.queries/builtin-prelude/"
                         ++ (J.getText "sha256" "" (J.get "compiler" (tools b)) ++ "/unit")
                     )
              )
        if noInc then ioReturn () else O.mkdir queries
        O.mkdir (O.parent builtin)
        let buildAction work =
              StepIO
                ( do
                    let extraInc = if noInc && S.not (S.isJust checkedTarget) then ["--no-incremental"] else []
                    rootArgs <- case checkedTarget of
                      Nothing -> do
                        specPairs <- stagePreparedSources work preparedSources
                        let spec =
                              pack
                                ( S.append
                                    [ "MLF-CRATE-1",
                                      identity,
                                      entry,
                                      if noPrelude then "true" else "false",
                                      pack (S.map packPair specPairs),
                                      pack
                                        (S.map (\path -> (path ++ "/unit.mlfci")) dependencies),
                                      queries,
                                      builtin
                                    ]
                                    (if allowed then [Crate.basePermission] else [])
                                )
                        writeFile (work ++ "/crate.spec") spec
                        ioReturn (S.append extraInc [work ++ "/crate.spec", "-o", work ++ "/unit"])
                      Just receipt -> do
                        stageCheckedTarget noInc receipt work
                        ioReturn ["--interface", work ++ "/unit.mlfci"]
                    let compileStep =
                          case codegenIdentity of
                            Nothing ->
                              case retained of
                                Nothing ->
                                  runCompilerCommandStep
                                    b
                                    work
                                    (S.append ["build", "--emit", "checked"] rootArgs)
                                    ""
                                Just slot ->
                                  bindStep
                                    (lazyScratchStep b slot)
                                    ( \scratch -> do
                                        symbol <- nativeSymbol b identity
                                        (providers, unfoldingTables) <- nativeProvidersForMetadata b (S.map (\path -> path ++ "/unit.mlfci") dependencies)
                                        options <- libraryRequestOptions scratch symbol J.empty providers unfoldingTables
                                        ioReturn
                                          ( emitUnitStep
                                              b
                                              work
                                              direct
                                              True
                                              (scratch ++ libraryFile direct)
                                              ( S.concat
                                                  [ rootArgs,
                                                    options,
                                                    ["--closure-report", scratch ++ "/closure.json"]
                                                  ]
                                              )
                                          )
                                    )
                            Just (codeIdentity, rows) ->
                              StepIO
                                ( do
                                    let native = S.not (S.null rows)
                                        report = work ++ (if native then "/retained-native-report.json" else "/retained-codegen-query.json")
                                    args <-
                                      if native
                                        then nativeArguments b work rows report
                                        else do
                                          codegen <- codegenDirectory b codeIdentity
                                          O.mkdir codegen
                                          let flag = if S.isJust checkedTarget then "--cache" else "--codegen-cache"
                                          ioReturn [flag, codegen, "--query-report", report]
                                    ioReturn
                                      ( bindStep
                                          (emitUnitStep b work direct False (work ++ "/" ++ retainedFile direct) (S.append rootArgs args))
                                          ( \() -> do
                                              present <- fileExists report
                                              O.require present (if native then "compiler did not report native-root dependency selections" else if direct then "compiler did not report retained-root object emission" else "compiler did not report retained-root LLVM emission")
                                              ioReturn (StepDone ())
                                          )
                                      )
                                )
                    ioReturn
                      ( bindStep
                          compileStep
                          ( \() -> do
                              S.mapM_
                                ( \extension ->
                                    do
                                      present <- fileExists (work ++ ("/unit" ++ extension))
                                      O.require present ("compiler did not produce crate artifact " ++ extension)
                                )
                                (O.words ".mlfci .mlfco")
                              hasQueries <- fileExists (work ++ "/unit.queries")
                              O.require
                                (hasQueries == S.not noInc)
                                ( if noInc
                                    then "non-incremental compilation unexpectedly produced .queries"
                                    else "compiler did not produce crate artifact .queries"
                                )
                              evictCachePrefix b (O.parent builtin)
                              saveCrateClosureWith b work dependencies
                              if hasQueries
                                then do
                                  detailed <- J.read (work ++ "/unit.queries")
                                  J.write (work ++ "/unit.query-summary.json") (crateQuerySummary detailed)
                                else
                                  J.write
                                    (work ++ "/unit.query-summary.json")
                                    ( info
                                        [ ("format", J.num 1),
                                          ("crate", J.str identity),
                                          ("incremental", J.Boolean False),
                                          ("query_tracking", J.str "disabled"),
                                          ("inferred_groups", J.num 0),
                                          ("reused_groups", J.num 0),
                                          ("group_count", J.num 0)
                                        ]
                                    )
                              -- Only this action owns the unpublished work directory.
                              -- The compiler has returned and released its prefix lock.
                              -- Staging a checked target never opens that prefix.
                              case checkedTarget of
                                Just _ -> ioReturn ()
                                Nothing -> do
                                  O.remove (work ++ "/crate.spec")
                                  let guestDir = work ++ "/.guest-sources"
                                  hasGuest <- directoryExists guestDir
                                  if hasGuest then O.remove guestDir else ioReturn ()
                                  let lock = work ++ "/unit.lock"
                                  present <- fileExists lock
                                  if present then O.remove lock else ioReturn ()
                              ioReturn (StepDone ())
                          )
                      )
                )
        ioReturn
          ( bindStep
              ( cachedCheckedResultStep
                  b
                  ("crate " ++ identity)
                  inputs
                  (cachedValidCrateClosure b)
                  buildAction
              )
              ( \result -> do
                  let artifact = artifactPath result
                      reused = J.getBool "cached" False result
                  if S.not reused then notifyPublishedCrate b (artifact ++ "/unit.mlfci") else ioReturn ()
                  saved <- cachedReadJson b (artifact ++ "/unit.query-summary.json")
                  validation <- cachedReadJson b (artifact ++ "/unit.validation.json")
                  -- Interface emission performs no inference, even on an
                  -- object miss. The check has its own independent receipt.
                  let current =
                        if reused || S.isJust checkedTarget
                          then
                            J.set
                              "inferred_groups"
                              (J.num 0)
                              (J.set "reused_groups" (J.get "group_count" saved) saved)
                          else saved
                  let queriesNow =
                        J.set
                          "outer_cached"
                          (J.Boolean reused)
                          ( J.set
                              "cache_source"
                              ( J.str
                                  ( if reused
                                      then "crate-artifact"
                                      else
                                        if S.isJust checkedTarget
                                          then "checked-target"
                                          else
                                            if S.not (J.getBool "incremental" True saved)
                                              then "non-incremental"
                                              else "inference-queries"
                                  )
                              )
                              current
                          )
                  let validationNow =
                        J.set
                          "outer_cached"
                          (J.Boolean reused)
                          ( J.set
                              "cache_source"
                              (J.str (if reused then "crate-artifact" else "dependency-receipts"))
                              ( if reused
                                  then
                                    J.set
                                      "root_checked"
                                      (J.Boolean False)
                                      ( J.set
                                          "checked_objects"
                                          (J.num 0)
                                          (J.set "reused_objects" (J.get "object_count" validation) validation)
                                      )
                                  else validation
                              )
                          )
                  let queryReportPath =
                        if J.has "unit.queries" (J.get "files" result)
                          then artifact ++ "/unit.queries"
                          else ""
                  let row =
                        info
                          [("crate", J.str identity), ("outer_cached", J.Boolean reused), ("metadata", J.str (artifact ++ "/unit.mlfci")), ("query_report", J.str queryReportPath), ("queries", queriesNow), ("validation_report", J.str (artifact ++ "/unit.validation.json")), ("validation", validationNow)]
                  record b "crates" row
                  ioReturn
                    ( StepDone
                        ( J.set
                            "crates"
                            (J.Array [row])
                            ( J.set
                                "metadata"
                                (J.str (artifact ++ "/unit.mlfci"))
                                (J.set "validation" validationNow result)
                            )
                        )
                    )
              )
          )
    )

compileCrateResultWithLibrary retained codegenIdentity b p kind entry modules dependencies noPrelude =
  runBuildStepSerial b (compileCrateResultWithLibraryStep retained codegenIdentity b p kind entry modules dependencies noPrelude)

libraries :: Builder -> Bool -> IO [(String, String)]
libraries b noPrelude = libraryLoop b noPrelude [] (M.packages (graph b))

-- A checked release is a library action too. Wrap its relocated root in an
-- ordinary artifact receipt so workers and final validation use one contract.
-- Materialization still runs on a cache hit to verify the pinned producer
-- bundle and repair any damaged installed dependency before receipt reuse.
lazyScratchStep :: Builder -> STArray IOWorld (Maybe String) -> BuildStep String
lazyScratchStep b slot =
  StepIO
    ( do
        existing <- stToIO (readSTArray slot 0)
        case existing of
          Just path -> ioReturn (StepDone path)
          Nothing ->
            do
              -- Allocate retained scratch on the cache volume so moving emitted
              -- library products into cache work dirs is an atomic same-volume
              -- rename without EXDEV or unmanaged /bin/mv subprocesses (P1-2).
              let scratchRoot = cacheDirectory b ++ "/.scratch"
              O.mkdir scratchRoot
              path <- temporaryDirectory (directory b) (scratchRoot ++ "/retained-library-")
              stToIO (writeSTArray slot 0 (Just path))
              ioReturn (StepPushCleanup path (ioReturn (StepDone path)))
    )

cleanupLazyScratchStep :: STArray IOWorld (Maybe String) -> BuildStep ()
cleanupLazyScratchStep slot =
  StepIO
    ( do
        existing <- stToIO (readSTArray slot 0)
        case existing of
          Just path -> do
            present <- directoryExists path
            if present then O.remove path else ioReturn ()
            stToIO (writeSTArray slot 0 Nothing)
            ioReturn (StepPopCleanup path (ioReturn (StepDone ())))
          Nothing -> ioReturn (StepDone ())
    )

libraryResult :: Builder -> M.Package -> [String] -> Bool -> IO J.Json
libraryResult = libraryResultIn Nothing True

libraryResultUsingStep prime b p dependencies noPrelude =
  if prime
    && supportsNativeCrates b
    && S.not (M.isRelease p)
    && J.getBool "compiler-retained-library" False (tools b)
    then
      StepIO
        ( do
            slot <- stToIO (newSTArray 1 Nothing)
            ioReturn
              ( bindStep
                  (libraryResultInStep (Just slot) prime b p dependencies noPrelude)
                  ( \result ->
                      ioReturn
                        ( bindStep
                            (cleanupLazyScratchStep slot)
                            (\() -> ioReturn (StepDone result))
                        )
                  )
              )
        )
    else libraryResultInStep Nothing prime b p dependencies noPrelude

libraryResultUsing prime b p dependencies noPrelude =
  runBuildStepSerial b (libraryResultUsingStep prime b p dependencies noPrelude)

libraryCheckDecision identity released cached =
  if released
    then Mode.Decision identity Mode.CheckedIR "admitted pinned checked release"
    else
      if cached
        then Mode.Decision identity Mode.CheckedIR "reused checked crate"
        else Mode.Decision identity Mode.Source "compiled package sources"

libraryResultInStep retained prime b p dependencies noPrelude =
  bindStep
    (checkedLibraryResultUsingStep retained b p dependencies noPrelude)
    ( \result -> do
        let released = M.isRelease p
            cached = J.getBool "cached" False result
            identity = M.crateIdentity p "library"
            metadata = importPath result ++ "/unit.mlfci"
        recordDependencyMode b "check" (libraryCheckDecision identity released cached)
        if prime && supportsNativeCrates b && S.not released
          then do
            scratch <-
              case retained of
                Nothing -> ioReturn Nothing
                Just slot -> stToIO (readSTArray slot 0)
            ioReturn
              ( bindStep
                  (ensureNativeLibraryUsingStep scratch b metadata cached)
                  (\() -> ioReturn (StepDone result))
              )
          else ioReturn (StepDone result)
    )

libraryResultIn retained prime b p dependencies noPrelude =
  runBuildStepSerial b (libraryResultInStep retained prime b p dependencies noPrelude)

checkedLibraryResult = checkedLibraryResultUsing Nothing

checkedLibraryResultUsingStep retained b p dependencies noPrelude =
  if S.not (M.isRelease p)
    then compileCrateResultWithLibraryStep retained Nothing b p "library" "" (M.packageModules p) dependencies noPrelude
    else StepIO (do result <- checkedLibraryResultUsing retained b p dependencies noPrelude; ioReturn (StepDone result))

checkedLibraryResultUsing retained b p dependencies noPrelude =
  if S.not (M.isRelease p)
    then compileCrateResultWithLibrary retained Nothing b p "library" "" (M.packageModules p) dependencies noPrelude
    else do
      let digest = J.getText "release-sha256" "" (M.packageData p)
      let identity = M.crateIdentity p "library"
      path <-
        R.materializePinned
          (M.packageRoot p)
          digest
          (cacheDirectory b)
          (J.getText "sha256" "" (J.get "compiler" (tools b)))
          noPrelude
      evictCachePrefix b (O.parent path)
      evictCachePrefix
        b
        ( cacheDirectory b
            ++ ("/.queries/builtin-prelude/" ++ J.getText "sha256" "" (J.get "compiler" (tools b)))
        )
      current <- fileDigest (M.packagePath p)
      O.require (eqString current digest) "release manifest SHA-256 changed during import"
      metadata <- cachedFileDigest b (path ++ "/unit.mlfci")
      object <- cachedFileDigest b (path ++ "/unit.mlfco")
      let inputs =
            info
              [("compiler", J.get "compiler" (tools b)), ("manager", J.get "manager" (tools b)), ("crate", J.str identity), ("release", J.str digest), ("no-prelude", J.Boolean noPrelude), ("metadata", J.str metadata), ("object", J.str object)]
      result <-
        cachedCheckedResult
          b
          ("release " ++ identity)
          inputs
          (cachedValidCrateClosure b)
          ( \work ->
              do
                O.copy (path ++ "/unit.mlfci") (work ++ "/unit.mlfci")
                O.copy (path ++ "/unit.mlfco") (work ++ "/unit.mlfco")
                copiedMetadata <- fileDigest (work ++ "/unit.mlfci")
                copiedObject <- fileDigest (work ++ "/unit.mlfco")
                O.require
                  (eqString metadata copiedMetadata && eqString object copiedObject)
                  "installed release changed during import"
                saveCrateClosureWith b work []
                closure <- J.read (work ++ "/dependency-files.json")
                let installed =
                      obj2
                        (path ++ "/unit.mlfci")
                        (J.str metadata)
                        (path ++ "/unit.mlfco")
                        (J.str object)
                case mergeDependencyProof closure installed of
                  Left message -> O.fatal message
                  Right proof -> J.write (work ++ "/dependency-files.json") proof
          )
      let row =
            info
              [("crate", J.str identity), ("sha256", J.str digest), ("metadata", J.str (path ++ "/unit.mlfci")), ("artifact", J.str (artifactPath result)), ("outer_cached", J.get "cached" result), ("inferred_groups", J.num 0)]
      record b "releases" row
      ioReturn
        ( J.set
            "import_artifact"
            (J.str path)
            ( J.set
                "releases"
                (J.Array [row])
                (J.set "metadata" (J.str (path ++ "/unit.mlfci")) result)
            )
        )

libraryLoop ::
  Builder ->
  Bool ->
  [(String, String)] ->
  [M.Package] ->
  IO [(String, String)]
libraryLoop b noPrelude done pending =
  case pending of
    [] -> ioReturn done
    p : rest ->
      if S.null (M.packageModules p)
        then libraryLoop b noPrelude done rest
        else do
          result <- libraryResult b p (directLibraries p done) noPrelude
          libraryLoop
            b
            noPrelude
            (S.snoc done (M.packageName p, importPath result))
            rest

-- A single release may supply several library factories. For each one
-- project the explicitly admitted predecessors in the same order as the
-- source scheduler. A sibling is never a direct or implicit provider.
releasedModules b (ModuleBuiltin builtin@(ModuleSupply installed body _) witness) pkg noPrelude = do
  let compilerPin = J.getText "sha256" "" (J.get "compiler" (tools b))
      digest = J.getText "release-sha256" "" (M.packageData pkg)
      identity = M.crateIdentity pkg "library"
      reference = R.ModulePair "" installed (modulePath builtin) body
      resolve earlier path = case S.lookup eqString path earlier of
        Just (closure,_) -> ioReturn closure
        Nothing -> O.fatal "absent relocated provider"
      same (x,_) (y,_) = eqString (modulePath x) (modulePath y)
      visit earlier (R.ModulePair _ item@(Graph.Installed owner path _ direct implicit) _ pin,view) = do
        let isBuiltin = eqString owner Artifact.builtinCrateIdentity
            source = ModuleSupply item pin Nothing
        O.require (if isBuiltin then S.null direct else S.maybe False (eqString (modulePath builtin)) implicit)
          "wrong module release builtin"
        imports <- S.mapM (resolve earlier) direct
        prelude <- case implicit of
          Nothing -> ioReturn []
          Just ci -> resolve earlier ci
        logical <- Graph.logicalDigest view
        let closure = S.snoc (S.nubBy same (S.append prelude (S.concat imports))) (source,logical)
            hasValues = S.not (S.null (Artifact.crateBindings view))
            result = ModuleResult (O.parent path) (S.map S.fst closure)
              (ModuleSurface (S.map S.snd closure) hasValues)
        ioReturn ((path,(closure,if isBuiltin then Nothing else Just result)) : earlier)
  O.require (M.isModuleRelease pkg) "installed linking requires a module release"
  inputs <- R.installModuleRelease witness (M.packageRoot pkg) digest compilerPin noPrelude (cacheDirectory b) reference
  done <- S.foldM visit [] inputs
  let results = S.mapMaybe (\(_,(_,result)) -> result) (S.reverse done)
  case S.reverse results of
    [] -> O.fatal "missing released module library"
    root : _ -> do
      (owner,_) <- moduleRoot root
      O.require (eqString identity (moduleCrate owner)) "wrong installed release package"
      record b "releases" (info [("crate",J.str identity),("release",J.str digest),("format",J.num 2),
        ("artifact",J.str (O.parent (modulePath owner)))])
      ioReturn (root,results)

releaseCheckedModules b (ModuleBuiltin _ witness) destination result@(ModuleResult _ supplies _) = do
  let pkg = M.rootPackage (graph b)
      identity = M.crateIdentity pkg "library"
      compilerPin = J.getText "sha256" "" (J.get "compiler" (tools b))
      entry item@(ModuleSupply row body _) = R.ModulePair "" row (modulePath item) body
  (owner,_) <- moduleRoot result
  O.require (eqString identity (moduleCrate owner)) "wrong module release package"
  digest <- R.publishModuleRelease witness compilerPin (M.packageName pkg)
    (J.getText "version" "" (M.packageData pkg)) (M.allowPreludeModule pkg "library")
    destination (S.map entry supplies) (verifyInputs b)
  record b "releases" (info [("crate",J.str identity),("release",J.str digest),("format",J.num 2)])

releasePackage b destination =
  do
    let p = M.rootPackage (graph b)
    O.require (S.not (S.null (M.packageModules p))) "release requires a package library"
    built <- libraries b False
    let artifact =
          S.fromMaybe (panic "missing release library") (S.lookup eqString (M.packageName p) built)
    verifyInputs b
    R.publishWithPermission
      (M.allowPreludeModule p "library")
      (artifact ++ "/unit.mlfci")
      (J.getText "sha256" "" (J.get "compiler" (tools b)))
      False
      (M.packageName p)
      (J.getText "version" "" (M.packageData p))
      destination

runtimeObjectWithPgo :: Builder -> J.Json -> IO String
runtimeObjectWithPgo b profile =
  do
    result <- runtimeObjectWithPgoResult b profile
    ioReturn (artifactPath result)

runtimeInputs b profile = do
    let cflags = sourceRuntimeFlags b
    let inputs =
          info
            ( S.append
                ( S.map
                    (\key -> (key, J.get key (tools b)))
                    (O.words "clang runtime runtime-path system machine native_environment gmp")
                )
                [("flags", J.stringArray (S.append (O.words "-O2 -std=c11") cflags))]
            )
    let options = S.append (O.words "-O2 -std=c11") (S.append cflags (pgoFlags profile))
    let runtime = J.getText "runtime-path" "" (tools b)
    let profiled = S.not (S.null (J.items profile))
    let nativeInputs =
          if profiled
            then
              J.set
                "runtime-cwd"
                (J.str (O.parent runtime))
                (J.set "flags" (J.stringArray options) (pgoInputs profile inputs))
            else inputs
    ioReturn (inputs,options,runtime,nativeInputs)

runtimeArchiveInputs inputs fp headerBindings coreSha sysSha =
  J.set
    "runtime-libs-core-sha256"
    (J.str coreSha)
    ( J.set
        "runtime-libs-sys-sha256"
        (J.str sysSha)
        ( J.set
            "runtime-libs-header-bindings"
            headerBindings
            ( J.set
                "runtime-libs-fingerprint"
                (J.str fp)
                (J.set "runtime-libs-format" (J.str RuntimeLibs.manifestFormat) inputs)
            )
        )
    )

runtimeObjectWithPgoResultStep :: Builder -> J.Json -> BuildStep J.Json
runtimeObjectWithPgoResultStep b profile =
  StepIO
    ( do
        (_,options,runtime,nativeInputs) <- runtimeInputs b profile
        let profiled = S.not (S.null (J.items profile))
        let compileFreshStep =
              cachedResultStep
                b
                "runtime object"
                nativeInputs
                ( \work ->
                    bindStep
                      ( captureStep
                          b
                          (if profiled then O.parent runtime else work)
                          ( S.append
                              (clang b : options)
                              ["-c", if profiled then O.base runtime else runtime, "-o", work ++ "/runtime.o"]
                          )
                          ""
                          ""
                      )
                      ( \_ -> do
                          present <- fileExists (work ++ "/runtime.o")
                          O.require present "C compiler did not produce runtime object"
                          ioReturn (StepDone ())
                      )
                )
            requestedLibs = J.getText "runtime-libs" "" (config b)
            siblingLibs = O.join (O.parent (O.parent (compiler b))) "lib/mlf-runtime"
        (resolvedLibs, _) <-
          if profiled
            then ioReturn ("", False)
            else
              if S.not (eqString requestedLibs "")
                then ioReturn (requestedLibs, True)
                else do
                  hasSibling <- hasSiblingRuntimeLibs b
                  ioReturn (if hasSibling then (siblingLibs, False) else ("", False))
        if profiled || eqString resolvedLibs ""
          then ioReturn compileFreshStep
          else do
            res <- runtimeObjectWithPgoResult b profile
            ioReturn (StepDone res)
    )

runtimeObjectWithPgoResult :: Builder -> J.Json -> IO J.Json
-- Relative basename makes internal C function profile names independent of
-- the build directory. Ordinary builds retain their original invocation.
runtimeObjectWithPgoResult = runtimeObjectUsing False

sourceRuntimeFlags b =
    let system = J.getText "system" "" (tools b)
        machine = J.getText "machine" "" (tools b)
        allFlags = J.getStrings "flags" (J.get "gmp" (tools b))
     in S.append
            (S.filter (\f -> (O.starts "-I" f || O.starts "-D" f)) allFlags)
            (S.append (objectFlags b) (RuntimeLibs.linuxRuntimeFlags system machine))

targetHeaders b = do
  let flags = S.append (O.words "-O2 -std=c11") (sourceRuntimeFlags b)
  OutputTransaction.scratch (directory b ++ "/target-headers-") (\dir ->
    RuntimeLibs.probeSingleDepBindings dir (clang b) (J.getText "runtime-path" "" (tools b)) flags)

runtimeObjectUsing managed b profile =
  do
    (inputs,options,runtime,nativeInputs) <- runtimeInputs b profile
    let profiled = S.not (S.null (J.items profile))
    let compileFresh =
          cachedResult
            b
            "runtime object"
            nativeInputs
            ( \work ->
                do
                  ignored <-
                    capture
                      b
                      (if profiled then O.parent runtime else work)
                      ( S.append
                          (clang b : options)
                          ["-c", if profiled then O.base runtime else runtime, "-o", work ++ "/runtime.o"]
                      )
                      ""
                      ""
                  present <- fileExists (work ++ "/runtime.o")
                  O.require present "C compiler did not produce runtime object"
            )
        requestedLibs = J.getText "runtime-libs" "" (config b)
        siblingLibs = O.join (O.parent (O.parent (compiler b))) "lib/mlf-runtime"
    (resolvedLibs, explicitLibs) <-
      if profiled
        then ioReturn ("", False)
        else
          if S.not (eqString requestedLibs "")
            then ioReturn (requestedLibs, True)
            else do
              hasSibling <- fileExists (O.join siblingLibs RuntimeLibs.manifestName)
              ioReturn (if hasSibling then (siblingLibs, False) else ("", False))
    if profiled || eqString resolvedLibs ""
      then if managed
        then runtimeWithHeaders b (directory b ++ "/runtime-libs-probe") runtime options nativeInputs
        else compileFresh
      else do
        let probeDir = directory b ++ "/runtime-libs-probe"
        verified <- probeRuntimeArchives b resolvedLibs probeDir runtime
        case verified of
          Right verifiedLibs ->
            let coreArchive = RuntimeLibs.verifiedCorePath verifiedLibs
                sysArchive = RuntimeLibs.verifiedSysPath verifiedLibs
                coreSha = RuntimeLibs.verifiedCoreSha verifiedLibs
                sysSha = RuntimeLibs.verifiedSysSha verifiedLibs
                fp = RuntimeLibs.verifiedFingerprint verifiedLibs
                headerBindings = RuntimeLibs.verifiedHeaderBindings verifiedLibs
                manifest = RuntimeLibs.verifiedManifest verifiedLibs
                manifestText = J.render manifest ++ "\n"
                archiveInputs = runtimeArchiveInputs inputs fp headerBindings coreSha sysSha
                expectedArchiveFiles =
                  S.sortBy
                    compareString
                    [RuntimeLibs.coreArchiveName, RuntimeLibs.sysArchiveName, RuntimeLibs.manifestName]
                validateCached dest =
                  do
                    let cPath = dest ++ ("/" ++ RuntimeLibs.coreArchiveName)
                        sPath = dest ++ ("/" ++ RuntimeLibs.sysArchiveName)
                        mPath = dest ++ ("/" ++ RuntimeLibs.manifestName)
                        objPath = dest ++ "/runtime.o"
                    objPresent <- fileExists objPath
                    cOk <- fileExists cPath
                    sOk <- fileExists sPath
                    mOk <- fileExists mPath
                    stampParsed <- readProofJson (dest ++ "/artifact.json")
                    let stampExact =
                          case stampParsed of
                            Just stamp ->
                              case J.get "files" stamp of
                                J.Object rows ->
                                  S.eqList
                                    eqString
                                    (S.sortBy compareString (S.map S.fst rows))
                                    expectedArchiveFiles
                                _ -> False
                            Nothing -> False
                    if objPresent || S.not (cOk && (sOk && (mOk && stampExact)))
                      then ioReturn False
                      else do
                        cHash <- fileDigest cPath
                        sHash <- fileDigest sPath
                        mWant <- RuntimeLibs.digestString manifestText
                        mHash <- fileDigest mPath
                        ioReturn
                          ( eqString cHash coreSha
                              && (eqString sHash sysSha && eqString mHash mWant)
                          )
             in do
                  record b "runtime_header_bindings" (J.Object [("bindings", headerBindings)])
                  cachedCheckedResult
                    b
                    "runtime archives"
                    archiveInputs
                    validateCached
                    ( \work ->
                        do
                          let destCore = work ++ ("/" ++ RuntimeLibs.coreArchiveName)
                              destSys = work ++ ("/" ++ RuntimeLibs.sysArchiveName)
                          O.copy coreArchive destCore
                          O.copy sysArchive destSys
                          copiedCore <- fileDigest destCore
                          copiedSys <- fileDigest destSys
                          O.require
                            (eqString copiedCore coreSha && eqString copiedSys sysSha)
                            "verified runtime archive changed during staging"
                          writeFile (work ++ ("/" ++ RuntimeLibs.manifestName)) manifestText
                    )
          Left reason ->
            do
              if explicitLibs
                then
                  putErr
                    ( "mlfpkg: runtime-libs verification failed ("
                        ++ (reason ++ "); falling back to source compile\n")
                    )
                else ioReturn ()
              runtimeWithHeaders b probeDir runtime options nativeInputs

-- Managed targets and the source fallback of a runtime archive both
-- require actual header discovery, including changes in search order.
runtimeWithHeaders b probeDir runtime options nativeInputs = do
  O.mkdir probeDir
  resolvedProbe <- canonicalPath probeDir
  preDeps <-
    RuntimeLibs.withExclusiveDir
      (resolvedProbe ++ ".lock")
      (O.join resolvedProbe ".mlf-runtime-fallback-")
      ( \workDir ->
          RuntimeLibs.probeSingleDepBindings workDir (clang b) runtime options
      )
  record b "runtime_header_bindings" (J.Object [("bindings", preDeps)])
  let fallbackInputs = J.set "runtime-header-bindings" preDeps nativeInputs
      validateFallback dest =
        do
          objOk <- fileExists (dest ++ "/runtime.o")
          corePresent <- fileExists (dest ++ ("/" ++ RuntimeLibs.coreArchiveName))
          sysPresent <- fileExists (dest ++ ("/" ++ RuntimeLibs.sysArchiveName))
          stampParsed <- readProofJson (dest ++ "/artifact.json")
          let stampExact =
                case stampParsed of
                  Just stamp ->
                    case J.get "files" stamp of
                      J.Object rows -> S.eqList eqString (S.map S.fst rows) ["runtime.o"]
                      _ -> False
                  Nothing -> False
          ioReturn (objOk && (S.not corePresent && (S.not sysPresent && stampExact)))
  cachedCheckedResult
    b
    "runtime object"
    fallbackInputs
    validateFallback
    ( \work ->
        do
          let depFile = work ++ "/runtime.d"
          ignored <-
            capture
              b
              work
              ( S.append
                  (clang b : options)
                  (S.append ["-MD", "-MT", "runtime.o", "-MF", depFile, "-c", runtime, "-o", work ++ "/runtime.o"] [])
              )
              ""
              ""
          present <- fileExists (work ++ "/runtime.o")
          O.require present "C compiler did not produce runtime object"
          actualDeps <- RuntimeLibs.depBindingsFromFile work depFile
          O.remove depFile
          postDeps <-
            RuntimeLibs.withExclusiveDir
              (resolvedProbe ++ ".lock")
              (O.join resolvedProbe ".mlf-runtime-fallback-post-")
              ( \workDir ->
                  RuntimeLibs.probeSingleDepBindings workDir (clang b) runtime options
              )
          O.require
            (J.equal preDeps actualDeps && J.equal preDeps postDeps)
            "runtime headers changed during fallback compile"
    )

codegenDirectory :: Builder -> String -> IO String
codegenDirectory b targetIdentity = do
  partition <- fingerprint b (J.str targetIdentity)
  ioReturn
    ( cacheDirectory b
        ++ "/.codegen/"
        ++ partition
        ++ "/"
        ++ J.getText "sha256" "" (J.get "compiler" (tools b))
    )

supportsNativeCrates b = case J.get "native-crate-target" (tools b) of
  J.Object _ -> True
  _ -> False

nativeLibraryKind :: String
nativeLibraryKind = "native crate library"

-- A fixed-point compiler must emit the same symbols when rebuilt with its
-- own executable or a different cache directory. The artifact key and
-- admission receipt independently bind the producer, layout and all bodies.
nativeSymbol b = nativeSymbolFor b Native.exportAbi

nativeSymbolFor b abi crate = fingerprint b (obj2 "crate" (J.str crate) "export-abi" (J.str abi))

nativeLibraryInputs b metadata = do
  result <-
    Native.producerInputsWith
      (cachedLoadInterfaces b)
      (cachedDigestFile b)
      (J.get "native-crate-target" (tools b))
      metadata
  case result of { Left message -> O.fatal message; Right inputs -> libraryInputs b inputs }

primeNativeLibrary b metadata = ensureNativeLibrary b metadata False

ensureNativeLibrary = ensureNativeLibraryUsing Nothing

withDirectProvidersDigest :: J.Json -> J.Json -> J.Json
withDirectProvidersDigest digest inputs = case digest of
  J.Null -> inputs
  _ -> J.set "direct_providers_sha256" digest inputs

withUnfoldingTablesDigest :: J.Json -> J.Json -> J.Json
withUnfoldingTablesDigest digest inputs = case digest of
  J.Null -> inputs
  _ -> J.set "unfolding_tables_sha256" digest inputs

ensureNativeLibraryUsingStep retained b metadata cached =
  StepIO
    ( do
        loadedIface <- cachedReadInterface b metadata
        let depPaths = case loadedIface of
              Right iface -> S.map Artifact.dependencyPath (Artifact.crateDependencies iface)
              Left _ -> []
        (providers, unfoldingTables) <- nativeProvidersForMetadata b depPaths
        providersDigest <- directProvidersDigest providers
        unfoldingsDigest <- unfoldingTablesDigest unfoldingTables
        baseInputs <- nativeLibraryInputs b metadata
        let inputs = withUnfoldingTablesDigest unfoldingsDigest (withDirectProvidersDigest providersDigest baseInputs)
        existing <-
          if cached && S.not (directBackend (config b))
            then do
              key <- fingerprint b (obj2 "kind" (J.str nativeLibraryKind) "inputs" inputs)
              directoryExists (cacheDirectory b ++ "/" ++ key)
            else ioReturn False
        if existing
          then ioReturn (StepDone ())
          else ioReturn (buildNativeLibraryWithProvidersStep retained b metadata inputs providers providersDigest unfoldingTables)
    )

ensureNativeLibraryUsing retained b metadata cached =
  runBuildStepSerial b (ensureNativeLibraryUsingStep retained b metadata cached)

directProvidersFromChoices :: [J.Json] -> J.Json
directProvidersFromChoices rows =
  let slotNum value = case value of J.Number text -> readInt text; _ -> 0 - 1
      mergeWorkers exports directRows = case directRows of
        [] -> []
        dw : restDw ->
          let target = slotNum (J.get "slot" dw)
           in case exports of
                [] -> []
                expRow : restExp ->
                  let expSlot = slotNum (J.get "slot" expRow)
                   in if expSlot < target
                        then mergeWorkers restExp directRows
                        else
                          if expSlot == target
                            then
                              J.object
                                [ ("key", J.get "key" expRow),
                                  ("slot", J.get "slot" dw),
                                  ("arity", J.get "arity" dw),
                                  ("strict_order", J.get "strict_order" dw)
                                ]
                                : mergeWorkers restExp restDw
                            else mergeWorkers exports restDw
      provider row =
        if S.not (eligibleNative row)
          then Nothing
          else
            let contract = J.get "contract" row
                directRows = case J.get "direct_workers" contract of J.Array items -> items; _ -> []
                workers =
                  if S.null directRows
                    then []
                    else mergeWorkers (J.values (J.get "exports" contract)) directRows
             in if S.null workers
                  then Nothing
                  else
                    Just
                      ( J.object
                          [ ("crate_id", J.get "crate_id" row),
                            ("identity", J.get "identity" row),
                            ("workers", J.array workers)
                          ]
                      )
      providers = S.mapMaybe provider rows
   in if S.null providers then J.Null else J.array providers

unfoldingTablesFromChoices :: [J.Json] -> J.Json
unfoldingTablesFromChoices rows =
  let tablePin row =
        if S.not (eligibleNative row) || S.not (J.has "unfoldings_sha256" row)
          then Nothing
          else
            let cid = J.getText "crate_id" "" row
                objPath = J.getText "path" "" row
                pinned = J.getObject "pinned" row
                ifaceRow = S.find (\entry -> eqString (J.getText "crate_id" "" entry) cid) (J.values (J.get "interfaces" pinned))
             in case ifaceRow of
                  Nothing -> Nothing
                  Just entry ->
                    Just
                      ( cid,
                        J.object
                          [ ("path", J.str (O.parent objPath ++ "/unfoldings.mlfu")),
                            ("sha256", J.get "unfoldings_sha256" row),
                            ("interface_sha256", J.get "sha256" entry)
                          ]
                      )
      entries = S.sortBy (\a b -> compareString (S.fst a) (S.fst b)) (S.mapMaybe tablePin rows)
   in if S.null entries then J.Null else J.Object entries

nativeProvidersForMetadata :: Builder -> [String] -> IO (J.Json, J.Json)
nativeProvidersForMetadata b paths =
  if S.null paths || S.not (supportsNativeCrates b)
    then ioReturn (J.Null, J.Null)
    else do
      rows <- nativeChoices b J.empty paths
      ioReturn (directProvidersFromChoices rows, unfoldingTablesFromChoices rows)

directProvidersDigest :: J.Json -> IO J.Json
directProvidersDigest = requestPinsDigest

requestPinsDigest :: J.Json -> IO J.Json
requestPinsDigest providers = case providers of
  J.Null -> ioReturn J.Null
  _ -> do
    digest <- ioBind (byteArrayFromString (J.render providers)) byteArrayDigest
    ioReturn (J.str digest)

-- A provider can move between LLVM and direct object cache entries with
-- byte-identical checked unfoldings. Its storage path is needed to admit
-- that exact file, but does not affect code generated for the consumer.
-- Keep the owner, interface, table digest and any other pin fields.
unfoldingTablesDigest :: J.Json -> IO J.Json
unfoldingTablesDigest tables = case tables of
  J.Object [] -> ioReturn J.Null
  J.Object entries ->
    let content (owner, pin) = case pin of
          J.Object fields -> (owner, J.Object (S.filter (\field -> S.not (eqString (S.fst field) "path")) fields))
          _ -> (owner, pin)
     in requestPinsDigest (J.Object (S.map content entries))
  _ -> requestPinsDigest tables

libraryRequestOptionsIn :: String -> String -> String -> J.Json -> J.Json -> J.Json -> IO [String]
libraryRequestOptionsIn requestDir outputDir identity closure providers unfoldingTables =
  let base =
        J.object
          [ ("kind", J.str "library"),
            ("identity", J.str identity),
            ("contract", J.str (outputDir ++ "/contract.json")),
            ("unfoldings", J.str (outputDir ++ "/unfoldings.mlfu")),
            ("checked_closure", closure)
          ]
      withProviders = case providers of J.Null -> base; _ -> J.set "direct_providers" providers base
      full = case unfoldingTables of
        J.Null -> withProviders
        J.Object [] -> withProviders
        _ -> J.set "unfolding_tables" unfoldingTables withProviders
   in nativeRequest requestDir full

libraryRequestOptions work identity closure providers unfoldingTables =
  libraryRequestOptionsIn work work identity closure providers unfoldingTables

-- This proof lives in a fresh worker-private directory. Rebind only the
-- root's two staging paths; every dependency path and digest stays exact.
retainedLibraryMatches b scratch metadata inputs providersDigest unfoldingTables = do
  unfoldingsDigest <- requestPinsDigest unfoldingTables
  report <- readProofJson (scratch ++ "/closure.json")
  let direct = directInputsFor b inputs
      productPath = scratch ++ libraryFile direct
  productExists <- fileExists productPath
  product <-
    if S.not direct || S.not productExists
      then ioReturn productExists
      else case builderTargetMaybe b of
        Nothing -> ioReturn False
        Just target -> do
          raw <- Storage.readRaw productPath
          case raw of
            Left _ -> ioReturn False
            Right bytes -> do
              checked <- Codegen.checkObjectFor target bytes
              ioReturn (S.isRight checked)
  contract <- fileExists (scratch ++ "/contract.json")
  case report of
    Just saved@(J.Object _) ->
      let root = case J.get "root" saved of J.String path -> path; _ -> ""
          relocate path =
            if eqString path metadata
              then root
              else if eqString path (Artifact.objectPath metadata) then Artifact.objectPath root else path
          expected =
            J.Object
              ( S.map
                  (\(path, digest) -> (relocate path, digest))
                  (J.items (J.get "checked_closure" inputs))
              )
       in ioReturn
            ( product
                && contract
                && Host.absolutePath root
                && J.equal expected (J.get "checked_closure" saved)
                && J.equal providersDigest (J.get "direct_providers_sha256" saved)
                && J.equal unfoldingsDigest (J.get "unfolding_tables_sha256" saved)
            )
    _ -> ioReturn False

buildNativeLibrary = buildNativeLibraryUsing Nothing

buildNativeLibraryUsing retained b metadata inputs = do
  loadedIface <- cachedReadInterface b metadata
  let depPaths = case loadedIface of
        Right iface -> S.map Artifact.dependencyPath (Artifact.crateDependencies iface)
        Left _ -> []
  (providers, unfoldingTables) <- nativeProvidersForMetadata b depPaths
  providersDigest <- directProvidersDigest providers
  unfoldingsDigest <- unfoldingTablesDigest unfoldingTables
  buildNativeLibraryWithProviders
    retained
    b
    metadata
    (withUnfoldingTablesDigest unfoldingsDigest (withDirectProvidersDigest providersDigest inputs))
    providers
    providersDigest
    unfoldingTables

uncachedBuilder :: Builder -> Builder
uncachedBuilder b = Builder (graph b) (config b) (directory b) (tools b) (initial b)

freshCheckBuilder :: Builder -> IO Builder
freshCheckBuilder b = do
  rSlot <- stToIO (newSTArray 1 (ReportBuffer False Nothing))
  cSlot <- stToIO (newSTArray 1 (Just emptyScheduleCache))
  aSlot <- stToIO (newSTArray 1 emptySessionAnchors)
  pSlot <- stToIO (newSTArray 1 Map.empty)
  pinned <- hasSiblingRuntimeLibs b
  prelude <- ensurePreludes b
  ioReturn (ActiveBuilder (graph b) (config b) (directory b) (tools b) (initial b) rSlot cSlot Nothing aSlot pinned prelude pSlot)

deriveNativeLibraryInputs :: Builder -> String -> IO (J.Json, J.Json, J.Json, J.Json)
deriveNativeLibraryInputs b metadata = do
  loadedIface <- cachedReadInterface b metadata
  iface <- case loadedIface of
    Left message -> O.fatal message
    Right value -> ioReturn value
  let depPaths = S.map Artifact.dependencyPath (Artifact.crateDependencies iface)
  (providers, unfoldingTables) <- nativeProvidersForMetadata b depPaths
  providersDigest <- directProvidersDigest providers
  unfoldingsDigest <- unfoldingTablesDigest unfoldingTables
  baseInputs <- nativeLibraryInputs b metadata
  let inputs = withUnfoldingTablesDigest unfoldingsDigest (withDirectProvidersDigest providersDigest baseInputs)
  ioReturn (inputs, providers, providersDigest, unfoldingTables)

verifyFreshNativeInputs :: Builder -> String -> J.Json -> IO ()
verifyFreshNativeInputs b metadata expectedInputs = do
  freshBuilder <- freshCheckBuilder b
  (freshInputs, _, _, _) <- deriveNativeLibraryInputs freshBuilder metadata
  O.require
    (J.equal freshInputs expectedInputs)
    "checked crate or native provider inputs changed while acquiring native library cache lock"

expectedNativeStampFiles :: String -> Bool -> Bool -> [String]
expectedNativeStampFiles abi direct eligible =
  let source = if direct then [] else ["library.ll"]
      machine = if eligible then ["unit.o"] else []
      tables = if eligible && eqString abi Native.exportAbi then ["unfoldings.mlfu"] else []
   in if direct && S.not eligible
        then []
        else "contract.json" : S.append source ("native.json" : S.append tables machine)

exactNativeDiskInventory :: String -> [String] -> IO Bool
exactNativeDiskInventory dir expectedStamp = do
  dirPresent <- directoryExists dir
  if S.null expectedStamp || S.not dirPresent
    then ioReturn False
    else do
      diskEntries <- O.entries dir
      if S.eqList eqString diskEntries ("artifact.json" : expectedStamp)
        then ioBind (S.mapM (\name -> fileExists (dir ++ "/" ++ name)) diskEntries) (S.compose ioReturn S.and)
        else ioReturn False

-- Strict single admission predicate for native library artifacts (P0-D).
-- Governs warm reuse, pre-publication verification, post-publication
-- verification under the artifact lock, and subsequent consumer/anchor checks:
-- requires exact artifact.json key, inputs, file digests, valid direct object
-- format when using mlf-ncg, full native.json/contract.json admission, and
-- exact backend/status-specific directory inventory on disk (including LLVM
-- library.ll and rejecting unlisted extra files or subdirectories).
strictValidNativeArtifact :: Builder -> String -> J.Json -> String -> String -> IO Bool
strictValidNativeArtifact b = strictNativeUsing (cachedNativeRow b) b

strictNativeUsing readRow b key inputs identity path = do
  own <- cachedCacheValid b path key
  if S.not own
    then ioReturn False
    else do
      let owner = J.getText "crate_id" "" inputs
          expectedDirect = directCrate b owner
          direct = directInputsFor b inputs
      directOk <-
        if expectedDirect
          then if direct then validDirectStamp b inputs path else ioReturn False
          else ioReturn (S.not (hasDirectCodegen inputs))
      if S.not directOk
        then ioReturn False
        else do
          checked <- readRow path key inputs identity
          case checked of
            Left _ -> ioReturn False
            Right _ -> ioReturn True

nativeLibraryJobStep :: Builder -> String -> BuildStep J.Json
nativeLibraryJobStep b metadata =
  StepIO
    ( do
        (inputs, providers, providersDigest, unfoldingTables) <- deriveNativeLibraryInputs b metadata
        ioReturn (buildNativeLibraryCoreStep True Nothing b metadata inputs providers providersDigest unfoldingTables)
    )

buildNativeLibraryCoreStep = buildLibraryStep Nothing

buildLibraryStep installed strict retained b metadata inputs providers providersDigest unfoldingTables =
  StepIO
    ( do
        let owner = J.getText "crate_id" "" inputs
            direct = directInputsFor b inputs
            source = libraryFile direct
            abi = case installed of Nothing -> Native.exportAbi; Just _ -> NativeCrate.isolatedABI
            closure = J.get "checked_closure" inputs
        identity <- nativeSymbolFor b abi owner
        key <- fingerprint b (obj2 "kind" (J.str nativeLibraryKind) "inputs" inputs)
        emitted <- stToIO (newSTArray 1 "")
        admitted <- stToIO (newSTArray 1 Nothing)
        let capture dir actual basis symbol = do
              checked <- cachedNativeObjectFor abi dir actual basis symbol
              case checked of
                Right row -> if eqString dir (cacheDirectory b ++ ("/" ++ key))
                  then stToIO (writeSTArray admitted 0 (Just row))
                  else ioReturn ()
                Left _ -> ioReturn ()
              ioReturn checked
            validate = case installed of
              Nothing -> strictValidNativeArtifact b key inputs identity
              Just _ -> strictNativeUsing capture b key inputs identity
            beforeLockCheck = case installed of
              Just _ -> requireScheduledFiles b closure
              Nothing -> if strict then verifyFreshNativeInputs b metadata inputs else ioReturn ()
            request scratch work = case installed of
              Nothing -> libraryRequestOptionsIn scratch work identity closure providers unfoldingTables
              Just (plan,_) -> do
                args <- nativeRequest scratch
                  (info [("kind",J.str "library"),("identity",J.str identity),
                         ("contract",J.str (work ++ "/contract.json")),("checked_closure",closure)])
                installedArguments scratch plan args
            publish work = do
              published <- Native.publishFor abi work inputs identity
              case published of
                Left message -> O.fatal message
                Right _ -> ioReturn (StepDone ())
            buildAction work = case installed of
              Just (_,Just path) -> StepIO (do
                reused <- reuseInstalledLibrary b inputs direct identity path work
                if reused then publish work else ioReturn (emitLibrary work))
              _ -> emitLibrary work
            emitLibrary work =
              StepIO
                ( do
                    let product = work ++ source
                        contract = work ++ "/contract.json"
                        unfoldings = work ++ "/unfoldings.mlfu"
                        fromFileStep =
                          StepIO
                            ( do
                                -- Keep native-request.json in a private directory outside work so
                                -- published library artifacts never embed random .work-* request
                                -- paths and stay byte-identical to retained-library publication.
                                reqDir <- temporaryDirectory (directory b) (directory b ++ "/native-req-")
                                ioReturn
                                  ( StepPushCleanup
                                      reqDir
                                      ( do
                                          options <- request reqDir work
                                          ioReturn
                                            ( bindStep
                                                (emitUnitStep b work direct True product (metadata : options))
                                                ( \() -> do
                                                    stToIO (writeSTArray emitted 0 product)
                                                    present <- directoryExists reqDir
                                                    if present then O.remove reqDir else ioReturn ()
                                                    ioReturn (StepPopCleanup reqDir (ioReturn (StepDone ())))
                                                )
                                            )
                                      )
                                  )
                            )
                    emitStep <-
                      case retained of
                        Nothing -> ioReturn fromFileStep
                        Just scratch -> do
                          same <- retainedLibraryMatches b scratch metadata inputs providersDigest unfoldingTables
                          if same
                            then do
                              O.move (scratch ++ source) product
                              stToIO (writeSTArray emitted 0 (scratch ++ source))
                              O.move (scratch ++ "/contract.json") contract
                              hasUnfoldings <- fileExists (scratch ++ "/unfoldings.mlfu")
                              if hasUnfoldings then O.move (scratch ++ "/unfoldings.mlfu") unfoldings else ioReturn ()
                              ioReturn (StepDone ())
                            else ioReturn fromFileStep
                    ioReturn
                      ( bindStep
                          emitStep
                          ( \() -> do
                              status <- J.read contract
                              let objectStep =
                                    if eligibleNative status
                                      then
                                        if direct
                                          then StepDone ()
                                          else
                                            bindStep
                                              ( captureStep
                                                  b
                                                  work
                                                  (S.append (irCompiler b : irCompilerFlags b J.empty) [product, "-o", work ++ "/unit.o"])
                                                  ""
                                                  ""
                                              )
                                              (\_ -> ioReturn (StepDone ()))
                                      else
                                        StepIO
                                          ( do
                                              O.require
                                                (S.not direct && eqString (J.getText "status" "" status) "unsupported")
                                                "invalid native crate producer status"
                                              ioReturn (StepDone ())
                                          )
                              ioReturn
                                ( bindStep
                                    objectStep
                                    (\() -> publish work)
                                )
                          )
                      )
                )
            cacheStep =
              if strict
                then cachedCheckedResultStrictStep b nativeLibraryKind inputs beforeLockCheck validate buildAction
                else cachedCheckedResultStep b nativeLibraryKind inputs validate buildAction
        ioReturn
          ( bindStep
              cacheStep
              ( \result -> do
                  (contract,publication) <- case installed of
                    Nothing -> do
                      value <- cachedReadJson b (artifactPath result ++ "/contract.json")
                      ioReturn (value,result)
                    Just _ -> do
                      chosen <- stToIO (readSTArray admitted 0)
                      case chosen of
                        Nothing -> O.fatal "missing installed library publication"
                        Just row -> do
                          let files = J.get "files" result
                          O.require (J.equal (J.get "contract_sha256" row) (J.get "contract.json" files) &&
                            J.equal (J.get "sha256" row) (J.get "unit.o" files)) "changed installed library publication"
                          produced <- stToIO (readSTArray emitted 0)
                          if eqString produced "" && S.not (J.getBool "cached" False result)
                            then record b "library_reuse" (obj2 "crate" (J.str owner) "key" (J.str key))
                            else ioReturn ()
                          ioReturn (J.get "contract" row,J.set "installed" row result)
                  if directBackend (config b) && J.has "unit.o" (J.get "files" result)
                    then do
                      generated <- stToIO (readSTArray emitted 0)
                      let original = case retained of
                            Just scratch -> if eqString generated "" then scratch ++ source else generated
                            Nothing -> generated
                      proof <- objectEvidence b result owner True original contract (info [("metadata", J.str metadata)])
                      record b "codegen" proof
                    else ioReturn ()
                  let enriched =
                        J.set
                          "crate_id"
                          (J.str owner)
                          ( J.set
                              "identity"
                              (J.str identity)
                              ( J.set
                                  "status"
                                  (J.str (J.getText "status" "" contract))
                                  (J.set "inputs" inputs publication)
                              )
                          )
                  ioReturn (StepDone enriched)
              )
          )
    )

buildNativeLibraryWithProvidersStep retained b metadata inputs providers providersDigest unfoldingTables =
  bindStep
    (buildNativeLibraryCoreStep False retained b metadata inputs providers providersDigest unfoldingTables)
    (\_ -> ioReturn (StepDone ()))

buildNativeLibraryWithProviders retained b metadata inputs providers providersDigest unfoldingTables =
  runBuildStepSerial b (buildNativeLibraryWithProvidersStep retained b metadata inputs providers providersDigest unfoldingTables)

missingNative crate reason =
  info
    [ ("crate_id", J.str crate),
      ("status", J.str "unsupported"),
      ("reason", J.str reason)
    ]

nativeStampFiles key inputs value = case value of
  J.Object _ -> case J.get "files" value of
    files@(J.Object entries) -> do
      S.ensure
        (J.equal (J.get "key" value) (J.str key) && J.equal inputs (J.get "inputs" value))
        "cached native artifact inputs changed"
      S.ensure
        ( J.has "contract.json" files
            && J.has "native.json" files
            && S.all (S.compose validDigest S.snd) entries
        )
        "invalid native producer file inventory"
      Right files
    _ -> Left "invalid native producer file inventory"
  _ -> Left "invalid native producer receipt"

cachedNativeObjectUsing ::
  String ->
  (String -> IO (Either String J.Json)) ->
  (String -> IO (Either String String)) ->
  (String -> IO String) ->
  String ->
  String ->
  J.Json ->
  String ->
  IO (Either String J.Json)
cachedNativeObjectUsing abi readJsonFile digestFileFn fileDigestFn dir key inputs symbol =
  do
    let stamp = dir ++ "/artifact.json"
    parsed <- readJsonFile stamp
    case parsed of
      Left message ->
        do
          present <- fileExists stamp
          if S.not present
            then ioReturn (Left "no cached native object")
            else ioReturn (Left message)
      Right stampValue ->
        case nativeStampFiles key inputs stampValue of
          Left message -> ioReturn (Left message)
          Right files ->
            do
              checked <- Native.admitFor abi digestFileFn readJsonFile dir inputs symbol
              case checked of
                Left message -> ioReturn (Left message)
                Right row ->
                  let direct = hasDirectCodegen inputs
                      eligible = eligibleNative row
                      expectedStamp = expectedNativeStampFiles abi direct eligible
                      actualKeys =
                        case files of
                          J.Object entries -> S.sortBy compareString (S.map S.fst entries)
                          _ -> []
                      emptySha = "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
                   in if S.null expectedStamp
                        then ioReturn (Left "direct native library cannot be unsupported")
                        else
                          if S.not (S.eqList eqString actualKeys expectedStamp)
                            then ioReturn (Left "native artifact file inventory does not match backend and status")
                            else do
                              diskExact <- exactNativeDiskInventory dir expectedStamp
                              if S.not diskExact
                                then ioReturn (Left "native artifact directory inventory does not match expected files")
                                else do
                                  receipt <- fileDigestFn (dir ++ "/native.json")
                                  llCheck <-
                                    if direct
                                      then ioReturn (Right True)
                                      else do
                                        llDigest <- digestFileFn (dir ++ "/library.ll")
                                        case llDigest of
                                          Left err -> ioReturn (Left err)
                                          Right actualLl ->
                                            ioReturn
                                              ( Right
                                                  ( J.equal (J.get "library.ll" files) (J.str actualLl)
                                                      && (S.not eligible || S.not (eqString actualLl emptySha))
                                                  )
                                              )
                                  case llCheck of
                                    Left err -> ioReturn (Left err)
                                    Right llOk ->
                                      ioReturn
                                        ( do
                                            S.ensure
                                              ( llOk
                                                  && J.equal (J.get "native.json" files) (J.str receipt)
                                                  && J.equal (J.get "contract.json" files) (J.get "contract_sha256" row)
                                                  && ( if eligible
                                                         then
                                                           J.equal (J.get "unit.o" files) (J.get "sha256" row)
                                                             && (eqString abi NativeCrate.isolatedABI || J.equal (J.get "unfoldings.mlfu" files) (J.get "unfoldings_sha256" row))
                                                         else
                                                           eqString (J.getText "status" "" row) "unsupported"
                                                             && S.not (eqString (J.getText "reason" "" row) "")
                                                     )
                                              )
                                              "cached native artifact failed validation"
                                            Right row
                                        )

-- The direct worker view depends only on the admitted contract, crate ID
-- and symbol. Project it once for all transitive consumers of this choice.
-- The per-request pins depend on the current graph and stay separate.
nativeSelection :: J.Json -> NativeSelection
nativeSelection row =
  let encoded = case directProvidersFromChoices [row] of
        J.Array [provider] -> Just (J.render provider)
        _ -> Nothing
   in NativeSelection row encoded

selectedNative :: NativeSelection -> J.Json
selectedNative (NativeSelection row _) = row

-- The original digest covers a compact JSON array in dependency order.
-- Reuse the canonical elements without changing the bytes hashed, including
-- the null marker for an empty worker set.
selectionProvidersDigest :: [NativeSelection] -> IO J.Json
selectionProvidersDigest choices =
  let entries = S.mapMaybe (\(NativeSelection _ encoded) -> encoded) choices
   in case entries of
        [] -> ioReturn J.Null
        _ -> do
          let payload = concatStringList ("[" : S.append (S.intersperse "," entries) ["]"])
          digest <- ioBind (byteArrayFromString payload) byteArrayDigest
          ioReturn (J.str digest)

cachedNativeSelectionWith :: Builder -> String -> String -> J.Json -> String -> IO (Either String NativeSelection)
cachedNativeSelectionWith b dir key inputs symbol =
  let project action = do
        result <- action
        ioReturn (S.mapEither nativeSelection result)
      uncached = project (cachedNativeObject dir key inputs symbol)
      read =
        cachedNativeObjectUsing
          Native.exportAbi
          (cachedReadJsonEither b)
          (cachedDigestFile b)
          (cachedFileDigest b)
          dir
          key
          inputs
          symbol
      check = project read
   in case cacheSlot b of
        Nothing -> uncached
        Just slot ->
          do
            active <- stToIO (readSTArray slot 0)
            case active of
              Nothing -> uncached
              Just (ScheduleCache _ _ _ _ _ natives _) ->
                case Map.lookup compareString dir natives of
                  Just (CachedNative cachedKey cachedInputs selection@(NativeSelection row _)) ->
                    if ( eqString cachedKey key
                           && ( J.equal cachedInputs inputs
                                  && eqString (J.getText "identity" "" row) symbol
                              )
                       )
                      then ioReturn (Right selection)
                      else check
                  Nothing ->
                    do
                      result <- check
                      case result of
                        Right row ->
                          do
                            after <- stToIO (readSTArray slot 0)
                            case after of
                              Just (ScheduleCache d j i c s n v) ->
                                stToIO
                                  ( writeSTArray
                                      slot
                                      0
                                      ( Just
                                          ( ScheduleCache
                                              d
                                              j
                                              i
                                              c
                                              s
                                              ( Map.insert
                                                  compareString
                                                  dir
                                                  (CachedNative key inputs row)
                                                  n
                                              )
                                              v
                                          )
                                      )
                                  )
                              Nothing -> ioReturn ()
                            ioReturn (Right row)
                        Left message -> ioReturn (Left message)

cachedNativeRow :: Builder -> String -> String -> J.Json -> String -> IO (Either String J.Json)
cachedNativeRow b dir key inputs symbol = do
  checked <- cachedNativeSelectionWith b dir key inputs symbol
  case checked of
    Left message -> ioReturn (Left message)
    Right selection -> do
      let row = selectedNative selection
      diskExact <- exactNativeDiskInventory dir (expectedNativeStampFiles Native.exportAbi (hasDirectCodegen inputs) (eligibleNative row))
      if diskExact
        then ioReturn (Right row)
        else do
          evictCachePrefix b dir
          ioReturn (Left "native artifact directory inventory does not match expected files")

cachedNativeObject :: String -> String -> J.Json -> String -> IO (Either String J.Json)
cachedNativeObject = cachedNativeObjectFor Native.exportAbi

cachedNativeObjectFor abi = cachedNativeObjectUsing abi Native.readJson Native.digestFile fileDigest

nativeSelectionWithInputs b profile graphRows inputs (metadata, iface) =
  let id = Artifact.crateId iface
      missing reason = ioReturn (NativeSelection (missingNative id reason) Nothing)
   in if S.not (supportsNativeCrates b)
        then
          missing
            (J.getText "native-crate-unavailable" "compiler lacks native crate support" (tools b))
        else
          if eqString id Artifact.builtinCrateIdentity
            then missing "compiler-owned checked Prelude"
            else
              if S.not (S.null (J.items profile))
                then missing "target uses whole-program native PGO"
                else
                  if O.starts (cacheDirectory b ++ "/.releases/") metadata
                    then missing "pinned checked release"
                    else do
                      identity <- nativeSymbol b id
                      key <- fingerprint b (obj2 "kind" (J.str nativeLibraryKind) "inputs" inputs)
                      checked <- cachedNativeSelectionWith b (cacheDirectory b ++ "/" ++ key) key inputs identity
                      case checked of
                        Left message -> missing message
                        Right selection@(NativeSelection row provider) ->
                          ioReturn
                            ( if eligibleNative row
                                then NativeSelection (J.set "pinned" (Native.pinnedRow graphRows metadata inputs row) row) provider
                                else selection
                            )

nativeChoices b profile paths = do
  loaded <- cachedLoadInterfaces b paths
  case loaded of
    Left message -> O.fatal message
    Right rows -> do
      let canNative = supportsNativeCrates b && S.null (J.items profile)
      prepared <-
        if canNative
          then Native.producerInputsForWith (cachedDigestFile b) (J.get "native-crate-target" (tools b)) rows
          else ioReturn (Right [])
      case prepared of
        Left message -> O.fatal message
        Right baseInputsList ->
          let baseInputsMap = Map.fromList compareString baseInputsList
              depMaps =
                S.foldlStrict
                  ( \acc (_, iface) ->
                      let cid = Artifact.crateId iface
                          direct = S.map Artifact.dependencyId (Artifact.crateDependencies iface)
                          trans =
                            S.foldlStrict
                              ( \m d ->
                                  Map.union
                                    compareString
                                    m
                                    (Map.insert compareString d () (Map.findWithDefault compareString Map.empty d acc))
                              )
                              Map.empty
                              direct
                       in seq trans (Map.insert compareString cid trans acc)
                  )
                  Map.empty
                  rows
              step (chosenById, chosenRev) row@(metadata, iface) =
                let cid = Artifact.crateId iface
                 in do
                      inputs <-
                        if S.not canNative
                          || eqString cid Artifact.builtinCrateIdentity
                          || O.starts (cacheDirectory b ++ "/.releases/") metadata
                          then ioReturn J.Null
                          else
                            let baseInputs =
                                  S.fromMaybe
                                    (panic "missing native producer inputs")
                                    (Map.lookup compareString metadata baseInputsMap)
                                trans = Map.findWithDefault compareString Map.empty cid depMaps
                                depChoices = S.mapMaybe (\(d, _) -> Map.lookup compareString d chosenById) (Map.toList trans)
                                unfoldingTables = unfoldingTablesFromChoices (S.map selectedNative depChoices)
                             in do
                                  digest <- selectionProvidersDigest depChoices
                                  unfoldingsDigest <- unfoldingTablesDigest unfoldingTables
                                  libraryInputs b (withUnfoldingTablesDigest unfoldingsDigest (withDirectProvidersDigest digest baseInputs))
                      choice <- nativeSelectionWithInputs b profile rows inputs row
                      let nextMap = Map.insert compareString cid choice chosenById
                          nextRev = (cid, selectedNative choice) : chosenRev
                      seq nextMap (seq nextRev (ioReturn (nextMap, nextRev)))
           in do
                (_, chosenRev) <- S.foldM step (Map.empty, []) rows
                ioReturn (S.map S.snd (S.sortBy (\a c -> compareString (S.fst a) (S.fst c)) chosenRev))

eligibleNative row = eqString (J.getText "status" "" row) "eligible"

nativeRequestPath work = work ++ "/native-request.json"

nativeRequest work request = do
  let path = nativeRequestPath work
  J.write path (J.set "format" (J.str "mlf-native-request-v1") request)
  ioReturn ["--native-request", path]

nativeArguments b = nativeArgumentsFor (J.get "native-crate-target" (tools b))

nativeArgumentsFor targetConfig work rows report = do
  let target = work ++ "/native-target.json"; plan = work ++ "/native-plan.json"
  J.write target targetConfig
  targetHash <- fileDigest target
  J.write
    plan
    ( info
        [ ("format", J.str Native.pinnedPlanFormat),
          ("target_sha256", J.str targetHash),
          ("dependencies", J.Array (S.map (J.get "pinned") rows))
        ]
    )
  digest <- fileDigest plan
  nativeRequest work (programRequestFor target plan digest rows report)

programRequestFor target plan digest rows report =
  let checkedPin row = case J.get "checked" (J.getObject "pinned" row) of
        pinned@(J.Object _) -> Just (J.getText "path" "" pinned, J.get "sha256" pinned)
        _ -> Nothing
      tables = unfoldingTablesFromChoices rows
      reqBase =
        J.object
          [ ("kind", J.str "program"),
            ("dependencies", J.str plan),
            ("checked_unfoldings", J.object (S.mapMaybe checkedPin rows)),
            ("sha256", J.str digest),
            ("target", J.str target),
            ("report", J.str report)
          ]
      reqFull = case tables of
        J.Null -> reqBase
        J.Object [] -> reqBase
        _ -> J.set "unfolding_tables" tables reqBase
   in reqFull

nativeChoiceKey row = J.Object (S.filter (\(key, _) -> S.not (eqString key "contract")) (J.items row))

-- The compile action publishes these outputs in its ordinary immutable
-- artifact receipt. File existence alone is not evidence that LLVM belongs
-- to the current checked root and compiler. Older/checked-only artifacts
-- continue through the independently cached disk emission path.
validRetainedFor b direct crate metadataHash objectHash native = do
  parsed <- cachedReadJsonMaybe b (crate ++ "/artifact.json")
  case parsed of
    Nothing -> ioReturn False
    Just stamp -> do
      let inputs = J.get "inputs" stamp; files = J.get "files" stamp
      let nativeMode = S.not (S.null native)
          basis =
            if nativeMode
              then
                eqString (J.getText "emission" "" inputs) (emission direct True)
                  && J.equal (J.get "native-plan" inputs) (J.Array (S.map nativeChoiceKey native))
              else eqString (J.getText "emission" "" inputs) (emission direct False)
      if S.not
        ( basis
            && (S.not direct || (directInputsFor b inputs && J.equal (J.get "object-target" inputs) (J.get "native-crate-target" (tools b))))
            && J.equal (J.get "compiler" inputs) (J.get "compiler" (tools b))
            && eqString (J.getText "unit.mlfci" "" files) metadataHash
            && eqString (J.getText "unit.mlfco" "" files) objectHash
        )
        then ioReturn False
        else do
          matches <-
            S.mapM
              ( \name -> do
                  let expected = J.get name files; path = crate ++ "/" ++ name
                  if S.not (validDigest expected)
                    then ioReturn False
                    else do
                      actual <- cachedFileDigestMaybe b path
                      case actual of
                        Nothing -> ioReturn False
                        Just digest -> ioReturn (J.equal expected (J.str digest))
              )
              [retainedFile direct, if nativeMode then "retained-native-report.json" else "retained-codegen-query.json"]
          if S.not direct || S.not (S.and matches)
            then ioReturn (S.and matches)
            else validDirectObjectFile b (crate ++ "/" ++ retainedFile True) (J.get (retainedFile True) files)

emitCrateResultStep :: Builder -> String -> String -> String -> String -> BuildStep J.Json
emitCrateResultStep b targetIdentity crate metadataHash objectHash =
  emitCrateResultUsingStep b targetIdentity crate metadataHash objectHash Nothing

emitPackageCrateStep b targetIdentity crate metadataHash objectHash profile =
  StepIO
    ( do
        loaded <- cachedReadInterface b (crate ++ "/unit.mlfci")
        case loaded of
          Left message -> O.fatal message
          Right iface -> do
            rows <- nativeChoices b profile (S.map Artifact.dependencyPath (Artifact.crateDependencies iface))
            ioReturn (emitCrateResultUsingStep b targetIdentity crate metadataHash objectHash (Just rows))
    )

emitCrateResult :: Builder -> String -> String -> String -> String -> IO J.Json
emitCrateResult b targetIdentity crate metadataHash objectHash =
  runBuildStepSerial b (emitCrateResultStep b targetIdentity crate metadataHash objectHash)

emitPackageCrate b targetIdentity crate metadataHash objectHash profile =
  runBuildStepSerial b (emitPackageCrateStep b targetIdentity crate metadataHash objectHash profile)

nativeLinkInventory = nativeLinkInventoryUsing False

nativeLinkInventoryUsing scheduled rows report = do
  let eligible = S.filter eligibleNative rows
      id row = J.getText "crate_id" "" row
      selected = J.getStrings "selected" report
      modes = J.values (J.get "dependency_modes" report)
      availableIds = S.map id rows
      ids = S.map id eligible
      decisionIds = S.map (J.getText "dependency" "") modes
  O.require
    ( eqString (J.getText "format" "" report) Native.reportFormat
        && S.length decisionIds
        == S.length (S.nubBy eqString decisionIds)
        && S.all (\key -> S.elem eqString key availableIds) decisionIds
        && S.all (\key -> S.elem eqString key decisionIds) ids
        && S.length selected
        == S.length (S.nubBy eqString selected)
        && S.all (\key -> S.elem eqString key ids) selected
    )
    "native program report differs from compiler request"
  decisions <-
    S.mapM
      ( \row -> do
          let key = id row
              bound = S.elem eqString key selected
              result = S.find (\decision -> eqString (J.getText "dependency" "" decision) key) modes
              mode =
                if bound
                  then Mode.Native
                  else case result of
                    Just actual -> if eqString (J.getText "mode" "" actual) "unused" then Mode.Unused else Mode.CheckedIR
                    Nothing -> Mode.CheckedIR
              reason = case result of
                Just actual ->
                  if S.not (eligibleNative row)
                    && eqString (J.getText "mode" "" actual) "ir"
                    then J.getText "reason" "" row
                    else J.getText "reason" "" actual
                Nothing -> J.getText "reason" "" row
          O.require
            ( S.not (eqString reason "") && case result of
                Nothing -> S.not (eligibleNative row)
                Just actual -> eqString (J.getText "mode" "" actual) (Mode.name mode)
            )
            "incomplete native dependency decision"
          -- Reachability above belongs to the actual compiler report.
          -- With no eligible object the ordinary manager selects checked
          -- fallback for a rejected factory. Preserve its contract reason.
          let fallback = scheduled && S.null eligible &&
                J.equal (J.get "status" (J.getObject "contract" row)) (J.str "unsupported")
          ioReturn (Mode.json (if fallback
            then Mode.Decision key Mode.CheckedIR (J.getText "reason" "" row)
            else Mode.Decision key mode reason))
      )
      rows
  let objects =
        S.map
          ( \row ->
              info
                [ ("dependency", J.get "crate_id" row),
                  ("identity", J.get "identity" row),
                  ("path", J.get "path" row),
                  ("sha256", J.get "sha256" row),
                  ("contract_sha256", J.get "contract_sha256" row)
                ]
          )
          (S.filter (\row -> S.elem eqString (id row) selected) eligible)
  ioReturn (info [("dependency_modes", J.Array decisions), ("objects", J.Array objects)])

installedInventory = installedInventoryUsing False

installedInventoryUsing scheduled rows report = do
  inventory <- nativeLinkInventoryUsing scheduled rows report
  let selected = S.map (J.get "dependency") (J.values (J.get "objects" inventory))
  O.require (J.equal (J.get "selected" report) (J.Array selected) &&
    S.length (J.values (J.get "dependency_modes" report)) == S.length rows &&
    J.equal (J.getOr "direct_references" (J.Array []) report) (J.Array []))
    "invalid installed program selection"
  ioReturn inventory

programProducts :: Bool -> [String]
programProducts direct = ["codegen-query.json","native-dependencies.json","native-report.json",
                          if direct then "program.o" else "program.ll"]

programObjects inventory =
  let object row = info [("dependency",J.get "dependency" row),("path",J.get "path" row),("sha256",J.get "sha256" row)]
   in J.Array (S.map object (J.values (J.get "objects" inventory)))

-- The hint names a candidate and pins its files. Check the stamp, file
-- hashes, compiler, target, checked root, ordered surfaces and exact factory
-- contracts. No path from a previous dependency list is opened. In particular,
-- a program containing checked fallback code must never cross a private edit.
installedProductHint b codegen rows inputs = do
  let supported row = eqString (J.getText "crate_id" "" row) Artifact.builtinCrateIdentity || eligibleNative row
  disabled <- nonIncrementalCrateMode b
  if disabled || S.not (S.all supported rows && S.any eligibleNative rows)
    then ioReturn Nothing
    else do
      target <- fingerprint b (J.get "target" inputs)
      ioReturn (Just (codegen ++ ("/installed-" ++ target ++ ".json")))

installedCodeInputs inputs =
  let physical = if J.has "crate_id" inputs
        then O.words "checked_closure installed-plan"
        else O.words "crate-path metadata dependency-artifacts installed-plan"
   in J.Object (S.filter (\(key,_) -> S.not (S.elem eqString key physical)) (J.items inputs))

rememberInstalledProduct hint result = case hint of
  Nothing -> ioReturn ()
  Just path -> if J.getBool "cached" False result
    then ioReturn ()
    else do
      _ <- O.catchAnyFatal (do
        O.mkdir (O.parent path)
        J.write path (obj2 "key" (J.get "key" result) "files" (J.get "files" result)))
      ioReturn ()

installedCandidate b kind inputs inventory path = do
  old <- J.read path
  let key = J.getText "key" "" old
      dir = cacheDirectory b ++ ("/" ++ key)
  O.require (validDigest (J.str key)) "invalid installed candidate key"
  stamp <- J.read (dir ++ "/artifact.json")
  let basis = J.get "inputs" stamp
      files = J.get "files" stamp
      keys = S.sortBy compareString (S.map S.fst (J.items files))
  expected <- fingerprint b (obj2 "kind" (J.str kind) "inputs" basis)
  O.require (eqString key expected && J.equal (J.str key) (J.get "key" stamp) &&
    J.equal (installedCodeInputs inputs) (installedCodeInputs basis) &&
    S.not (J.equal inputs basis) && S.eqList eqString keys inventory &&
    J.equal files (J.get "files" old)) "different installed product"
  exact <- exactNativeDiskInventory dir keys
  O.require exact "changed installed product inventory"
  ioReturn (key,dir,basis,files)

copyInstalledFile dir files name dest = do
  O.copy (dir ++ "/" ++ name) dest
  actual <- fileDigest dest
  O.require (J.equal (J.str actual) (J.get name files)) "changed installed code"
  ioReturn actual

-- Keep only the old code and contract. Publication always writes a fresh
-- receipt and checks the actual closure before admitting the directory.
reuseInstalledLibrary b inputs direct symbol path work = do
  let abi = NativeCrate.isolatedABI
      inventory = expectedNativeStampFiles abi direct True
      products = S.filter (\name -> S.not (eqString name "native.json")) inventory
      destination name = work ++ "/" ++ name
      probe = do
        (key,dir,basis,files) <- installedCandidate b nativeLibraryKind inputs inventory path
        checked <- cachedNativeObjectFor abi dir key basis symbol
        row <- S.either O.fatal ioReturn checked
        O.require (eligibleNative row) "unsupported installed candidate"
        S.mapM_ (\name -> do
          _ <- copyInstalledFile dir files name (destination name)
          ioReturn ()) products
  tryInstalledProduct probe (S.map destination products)

tryInstalledProduct probe outputs = do
  found <- O.catchAnyFatal probe
  case found of
    Left _ -> do
      S.mapM_ (\file -> do
        present <- fileExists file
        if present then O.remove file else ioReturn ()) outputs
      ioReturn False
    Right () -> ioReturn True

reuseInstalledProgram b kind direct inputs rows hint product output = do
  let probe path = do
        (_,dir,basis,files) <- installedCandidate b kind inputs (programProducts direct) path
        ok <- validFilesWith (\pathName -> ioBind (fileDigest pathName) (\digest -> ioReturn (Just digest))) dir files
        O.require ok "changed installed program"
        modes <- J.read (dir ++ "/native-report.json")
        saved <- J.read (dir ++ "/native-dependencies.json")
        previous <- installedInventory (J.values (J.get "dependency-artifacts" basis)) modes
        current <- installedInventory rows modes
        let factories inventory = S.map (\row -> info [("dependency",J.get "dependency" row),
              ("identity",J.get "identity" row),("contract",J.get "contract_sha256" row)])
              (J.values (J.get "objects" inventory))
            selected = J.stringArray (S.map (J.getText "crate_id" "") (S.filter eligibleNative rows))
        O.require (J.equal selected (J.get "selected" modes) && J.equal saved previous &&
          J.equal (programObjects previous) (J.get "objects" modes) &&
          S.eqList J.equal (factories previous) (factories current)) "different installed selection"
        copied <- copyInstalledFile dir files (O.base (programFile direct)) product
        O.require (S.not direct || J.equal (J.str copied) (J.get "object_sha256" modes)) "changed installed object"
        J.write output (J.set "objects" (programObjects current) modes)
  case hint of
    Nothing -> ioReturn False
    Just path -> tryInstalledProduct (probe path) [product,output]

-- This publication has no native provider report. Recheck the empty link
-- inventory as well as both scheduled pins, even on an emission cache hit.
validModuleIR b direct inputs proof dir = do
  requireScheduledFiles b proof
  let expected = ["codegen-query.json","native-dependencies.json",O.base (programFile direct)]
  exact <- exactNativeDiskInventory dir expected
  let verify = do
        stamp <- J.read (dir ++ "/artifact.json")
        saved <- J.read (dir ++ "/native-dependencies.json")
        query <- J.read (dir ++ "/codegen-query.json")
        inventory <- nativeLinkInventory [] emptyNativeReport
        let files = J.get "files" stamp
        ioReturn (J.equal inputs (J.get "inputs" stamp) &&
          S.eqList eqString expected (S.sortBy compareString (S.map S.fst (J.items files))) &&
          J.equal saved inventory && J.equal query (moduleIRQuery direct (J.get "program.o" files)))
  if exact then ioBind (O.catchAnyFatal verify) (S.either (\_ -> ioReturn False) ioReturn)
    else ioReturn False

moduleIRQuery direct digest =
  let query = info [("backend",J.str (if direct then Codegen.objectBackend else "llvm")),
                    ("input_reused",J.Boolean False),("optimized_reused",J.Boolean False)]
   in if direct then J.set "object_sha256" digest query else query

validInstalledProgram b direct inputs rows proof = validFactoryProgram Nothing b direct inputs rows proof

validFactoryProgram handoff b direct inputs rows proof dir = do
  let expected = if S.isJust handoff
        then S.sortBy compareString (S.append (programProducts direct) factoryFiles)
        else programProducts direct
      verify = do
        stamp <- J.read (dir ++ "/artifact.json")
        report <- J.read (dir ++ "/native-report.json")
        saved <- J.read (dir ++ "/native-dependencies.json")
        inventory <- installedInventoryUsing (S.isJust handoff) rows report
        same <- validHandoff handoff (J.getText "crate-path" "" inputs)
          (cacheDirectory b ++ "/" ++ J.getText "key" "" stamp ++ "/native-report.json") dir stamp
        let selected = J.values (J.get "objects" inventory)
            keys = S.sortBy compareString (S.map S.fst (J.items (J.get "files" stamp)))
        verifyNativeLink b selected
        ioReturn (same && J.equal inputs (J.get "inputs" stamp)
          && S.eqList eqString expected keys
          && J.equal saved inventory
          && J.equal (J.get "objects" report) (programObjects inventory)
          && (S.not direct || J.equal (J.get "object_sha256" report) (J.get "program.o" (J.get "files" stamp))))
  requireScheduledFiles b proof
  exact <- exactNativeDiskInventory dir expected
  if exact
    then ioBind (O.catchAnyFatal verify) (S.either (\_ -> ioReturn False) ioReturn)
    else ioReturn False

emptyNativeReport =
  info
    [ ("format", J.str Native.reportFormat),
      ("selected", J.Array []),
      ("dependency_modes", J.Array [])
    ]

emitCrateResultUsingStep = emitProgramStep Nothing

emitProgramStep = emitProgramUsing Nothing

emitProgramUsing handoff installed b targetIdentity crate metadataHash objectHash choices =
  StepIO
    ( do
        let isolated = case installed of Nothing -> False; Just _ -> True
        owner <-
          if directBackend (config b) && S.not isolated
            then do
              loaded <- cachedReadInterface b (crate ++ "/unit.mlfci")
              case loaded of { Left message -> O.fatal message; Right iface -> ioReturn (Artifact.crateId iface) }
            else ioReturn targetIdentity
        let direct = directCrate b owner
            rows = S.fromMaybe [] choices
            native = S.filter eligibleNative rows
        codegen <- codegenDirectory b targetIdentity
        retained <- if isolated
          then ioReturn False
          else do
            O.mkdir codegen
            validRetainedFor b direct crate metadataHash objectHash native
        emissionInputs <- programInputs b handoff installed direct crate metadataHash objectHash choices
        hint <- if isolated && S.isJust choices && S.isNothing handoff then installedProductHint b codegen rows emissionInputs else ioReturn Nothing
        rebound <- stToIO (newSTArray 1 False)
        let kind = if direct then "MLF object emission" else "LLVM emission"
            buildAction work =
              StepIO
                ( do
                    let report = work ++ "/codegen-query.json"
                        product = work ++ programFile direct
                        emit arguments =
                          emitUnitStep b work direct False product ("--interface" : (crate ++ "/unit.mlfci") : arguments)
                        copy = O.copy (crate ++ "/" ++ retainedFile direct) product
                    if isolated || S.not (S.null native)
                      then do
                        let output = work ++ "/native-report.json"
                        emitStep <- case installed of
                          Just (plan,_,_) -> do
                            reused <- reuseInstalledProgram b kind direct emissionInputs rows hint product output
                            if reused
                              then do
                                stToIO (writeSTArray rebound 0 True)
                                ioReturn (StepDone ())
                              else do
                                scratch <- temporaryDirectory (directory b) (directory b ++ "/native-req-")
                                ioReturn (StepPushCleanup scratch (do
                                  args <- case handoff of
                                    Nothing -> nativeArguments b scratch native output
                                    Just spec -> do
                                      key <- fingerprint b (obj2 "kind" (J.str kind) "inputs" emissionInputs)
                                      let reportPath = cacheDirectory b ++ "/" ++ key ++ "/native-report.json"
                                      writeHandoff handoff crate reportPath work
                                      -- Only the output is relocated for the atomic publication.
                                      -- Reach the exact target-owned plan that was admitted above.
                                      nativeRequest scratch (factoryRequest spec crate output)
                                  options <- installedArguments scratch plan args
                                  ioReturn (bindStep (emit options) (\() -> do
                                    O.remove scratch
                                    ioReturn (StepPopCleanup scratch (ioReturn (StepDone ())))))))
                          Nothing -> do
                            nativeArgs <- nativeArguments b work native output
                            if retained
                              then do
                                copy
                                O.copy (crate ++ "/retained-native-report.json") output
                                ioReturn (StepDone ())
                              else ioReturn (emit nativeArgs)
                        ioReturn
                          ( bindStep
                              emitStep
                              ( \() -> do
                                  modes <- J.read output
                                  inventory <- nativeLinkInventoryUsing (S.isJust handoff) rows modes
                                  J.write (work ++ "/native-dependencies.json") inventory
                                  let query =
                                        info
                                          [ ("backend", J.str (if direct then Codegen.objectBackend else "native-crate")),
                                            ("input_reused", J.Boolean False),
                                            ("optimized_reused", J.Boolean False)
                                          ]
                                  J.write
                                    report
                                    ( if direct
                                        then
                                          J.set
                                            "object_sha256"
                                            (J.get "object_sha256" modes)
                                            (J.set "direct_references" (J.get "direct_references" modes) query)
                                        else query
                                    )
                                  present <- fileExists report
                                  O.require present (if direct then "compiler did not report the native object query" else "compiler did not report the LLVM cache query")
                                  ioReturn (StepDone ())
                              )
                          )
                      else do
                        case choices of
                          Nothing -> ioReturn ()
                          Just _ -> do
                            inventory <- nativeLinkInventory rows emptyNativeReport
                            J.write (work ++ "/native-dependencies.json") inventory
                        emitStep <-
                          if retained
                            then do
                              copy
                              O.copy (crate ++ "/retained-codegen-query.json") report
                              ioReturn (StepDone ())
                            else ioReturn (emit ["--cache", codegen, "--query-report", report])
                        ioReturn
                          ( bindStep
                              emitStep
                              ( \() -> do
                                  present <- fileExists report
                                  O.require present (if direct then "compiler did not report the native object query" else "compiler did not report the LLVM cache query")
                                  ioReturn (StepDone ())
                              )
                          )
                )
        let emitIR plan work = StepIO (do
              let product = work ++ programFile direct
              scratch <- temporaryDirectory (directory b) (directory b ++ "/checked-ir-")
              ioReturn (StepPushCleanup scratch (do
                options <- installedArguments scratch plan []
                let args = "--interface" : (crate ++ "/unit.mlfci") : options
                ioReturn (bindStep (emitUnitStep b work direct False product args) (\() -> do
                  inventory <- nativeLinkInventory [] emptyNativeReport
                  J.write (work ++ "/native-dependencies.json") inventory
                  digest <- if direct then ioBind (fileDigest product) (S.compose ioReturn J.str) else ioReturn J.Null
                  J.write (work ++ "/codegen-query.json") (moduleIRQuery direct digest)
                  O.remove scratch
                  ioReturn (StepPopCleanup scratch (ioReturn (StepDone ()))))))))
            action = case (installed,choices) of
              (Just (plan,proof,_),Nothing) ->
                cachedCheckedResultStrictStep b kind emissionInputs (requireScheduledFiles b proof)
                  (validModuleIR b direct emissionInputs proof) (emitIR plan)
              (Nothing,_) -> cachedResultStep b kind emissionInputs buildAction
              (Just (_,proof,_),Just _) ->
                cachedCheckedResultStrictStep b kind emissionInputs (requireScheduledFiles b proof)
                  (validFactoryProgram handoff b direct emissionInputs rows proof) buildAction
        ioReturn
          ( bindStep
              action
              ( \result -> do
                  let artifact = artifactPath result
                  saved <- cachedReadJson b (artifact ++ "/codegen-query.json")
                  let reused = J.getBool "cached" False result
                  restored <- stToIO (readSTArray rebound 0)
                  rememberInstalledProduct hint result
                  let current =
                        if reused || restored
                          then
                            J.set
                              "input_reused"
                              (J.Boolean True)
                              (J.set "optimized_reused" (J.Boolean True) saved)
                          else saved
                  let queries =
                        J.set
                          "outer_cached"
                          (J.Boolean reused)
                          ( J.set
                              "cache_source"
                              ( J.str
                                  ( if reused
                                      then "emission-artifact"
                                      else
                                        if retained
                                          then "retained-root"
                                          else if restored then "installed-contracts"
                                          else if S.isJust handoff then "scheduled-factory"
                                          else if isolated && S.isNothing choices then "checked-ir"
                                          else if isolated then "installed" else if S.null native then "codegen-queries" else "native-crates"
                                  )
                              )
                              current
                          )
                  let row =
                        info
                          [("metadata", J.str (crate ++ "/unit.mlfci")), ("query_report", J.str (artifact ++ "/codegen-query.json")), ("queries", queries)]
                  let reported = case choices of
                        Nothing -> row
                        Just _ -> J.set "native_report" (J.str (artifact ++ "/native-dependencies.json")) row
                  if directBackend (config b)
                    then record b "codegen" (J.set "emission_path" (J.str artifact) reported)
                    else record b "codegen" reported
                  case choices of
                    Nothing -> ioReturn ()
                    Just _ -> do
                      inventory <- cachedReadJson b (artifact ++ "/native-dependencies.json")
                      S.mapM_
                        (S.compose (recordDependencyMode b "link") savedDecision)
                        (J.values (J.get "dependency_modes" inventory))
                  ioReturn (StepDone (J.set "codegen" (J.Array [reported]) result))
              )
          )
    )

emitCrateResultUsing b targetIdentity crate metadataHash objectHash choices =
  runBuildStepSerial b (emitCrateResultUsingStep b targetIdentity crate metadataHash objectHash choices)

nativeLLVMObject :: Builder -> String -> IO String
nativeLLVMObject b emitted = nativeLLVMObjectWithPgo b emitted J.empty

nativeLLVMObjectWithPgo :: Builder -> String -> J.Json -> IO String
nativeLLVMObjectWithPgo b emitted profile =
  do
    result <- nativeLLVMObjectWithPgoResult b emitted profile
    ioReturn (artifactPath result)

irCompiler :: Builder -> String
irCompiler b =
  if J.has "ncg" (tools b) then J.getText "path" "" (J.get "ncg" (tools b)) else clang b

irCompilerFlags :: Builder -> J.Json -> [String]
irCompilerFlags b profile = if J.has "ncg" (tools b) then [] else llvmObjectFlags b profile

llvmObjectFlags b profile =
  S.append
    (O.words "-O2 -Wno-override-module -c")
    (S.append (J.getStrings "ir-flags" (tools b)) (S.append (objectFlags b) (pgoFlags profile)))

nativeLLVMObjectWithPgoResultStep :: Builder -> String -> J.Json -> BuildStep J.Json
nativeLLVMObjectWithPgoResultStep = nativeObjectStep Nothing

nativeObjectStep moduleOwner b emitted profile =
  if S.not (directBackend (config b))
    then compileLLVMObjectStep b emitted profile
    else
      StepIO
        ( do
            stamp <- cachedReadJson b (emitted ++ "/artifact.json")
            let inputs = J.get "inputs" stamp
                files = J.get "files" stamp
                metadata = J.getText "crate-path" "" inputs ++ "/unit.mlfci"
            owner <- case moduleOwner of
              Just name -> ioReturn name
              Nothing -> do
                loaded <- cachedReadInterface b metadata
                case loaded of Left message -> O.fatal message; Right iface -> ioReturn (Artifact.crateId iface)
            let objStep =
                  if directCrate b owner
                    then
                      StepIO
                        ( do
                            O.require
                              ( directInputsFor b inputs
                                  && J.equal (J.get "object-target" inputs) (J.get "native-crate-target" (tools b))
                                  && J.equal (J.get "compiler" inputs) (J.get "compiler" (tools b))
                                  && S.null (J.items profile)
                                  && validDigest (J.get "program.o" files)
                                  && S.not (J.has "program.ll" files)
                              )
                              "invalid direct object predecessor"
                            query <- cachedReadJson b (emitted ++ "/codegen-query.json")
                            validObj <- validDirectObjectFile b (emitted ++ "/program.o") (J.get "program.o" files)
                            O.require
                              (validObj && J.equal (J.get "program.o" files) (J.get "object_sha256" query))
                              "direct object changed after emission"
                            ioReturn
                              ( StepDone
                                  ( info
                                      [ ("kind", J.str "MLF object admission"),
                                        ("artifact", J.str emitted),
                                        ("key", J.get "key" stamp),
                                        ("files", files),
                                        ("receipt", J.str (emitted ++ "/artifact.json")),
                                        ("cached", J.Boolean False)
                                      ]
                                  )
                              )
                        )
                    else compileLLVMObjectStep b emitted profile
            ioReturn
              ( bindStep
                  objStep
                  ( \result -> do
                      inventory <-
                        if J.has "native-dependencies.json" files then cachedReadJson b (emitted ++ "/native-dependencies.json") else ioReturn J.empty
                      let providers =
                            S.map
                              (\row -> obj2 "dependency" (J.get "dependency" row) "identity" (J.get "identity" row))
                              (J.values (J.getOr "objects" (J.Array []) inventory))
                          contract = info [("imports", J.Array providers)]
                      proof <- objectEvidence b result owner False "" contract (info [("emission_path", J.str emitted)])
                      record b "object_producers" proof
                      ioReturn (StepDone result)
                  )
              )
        )

nativeLLVMObjectWithPgoResult :: Builder -> String -> J.Json -> IO J.Json
nativeLLVMObjectWithPgoResult b emitted profile =
  runBuildStepSerial b (nativeLLVMObjectWithPgoResultStep b emitted profile)

llvmObjectInputs b profile digest =
  let options = irCompilerFlags b profile
      inputs =
              info
                ( S.append
                    ( S.map
                        (\key -> (key, J.get key (tools b)))
                        (if J.has "ncg" (tools b) then O.words "clang ncg system machine native_environment" else O.words "clang system machine native_environment")
                    )
                    [("llvm", J.str digest), ("flags", J.stringArray options)]
                )
   in pgoInputs profile inputs

compileLLVMObjectStep b emitted profile =
  StepIO
    ( do
        digest <- cachedFileDigest b (emitted ++ "/program.ll")
        let options = irCompilerFlags b profile
        ioReturn
          ( cachedResultStep
              b
              "LLVM object"
              (llvmObjectInputs b profile digest)
              ( \work ->
                  bindStep
                    ( captureStep
                        b
                        work
                        ( S.append
                            (irCompiler b : options)
                            [emitted ++ "/program.ll", "-o", work ++ "/program.o"]
                        )
                        ""
                        ""
                    )
                    ( \_ -> do
                        present <- fileExists (work ++ "/program.o")
                        O.require present "LLVM compiler did not produce native object"
                        ioReturn (StepDone ())
                    )
              )
          )
    )

compileLLVMObject b emitted profile =
  runBuildStepSerial b (compileLLVMObjectStep b emitted profile)

linkNativeWithPgo :: Builder -> String -> String -> J.Json -> IO String
linkNativeWithPgo b llvm runtime profile =
  do
    result <- linkNativeWithPgoResult b llvm runtime profile
    ioReturn (artifactPath result)

linkNativeWithPgoResult :: Builder -> String -> String -> J.Json -> IO J.Json
linkNativeWithPgoResult b llvm runtime profile =
  linkNativeObjects b llvm runtime profile []

verifyNativeLinkWith :: (J.Json -> IO Bool) -> Builder -> [J.Json] -> IO ()
verifyNativeLinkWith checkFiles b objects = do
  let paths = S.map (J.getText "path" "") objects
  O.require (S.length paths == S.length (S.nubBy eqString paths)) "duplicate native library object"
  S.mapM_
    ( \row -> do
        let path = J.getText "path" "" row; dir = O.parent path; key = O.base dir
        O.require
          ( eqString path (cacheDirectory b ++ ("/" ++ (key ++ "/unit.o")))
              && validDigest (J.str key)
              && validDigest (J.get "sha256" row)
              && validDigest (J.get "contract_sha256" row)
          )
          "invalid native link artifact"
        valid <-
          checkFiles
            ( obj2
                path
                (J.get "sha256" row)
                (dir ++ "/contract.json")
                (J.get "contract_sha256" row)
            )
        O.require valid ("native crate library changed before publication: " ++ path)
    )
    objects

verifyNativeLink b objects = verifyNativeLinkWith validDependencyFiles b objects

cachedVerifyNativeLink b objects = verifyNativeLinkWith (cachedValidDependencyFiles b) b objects

linkPackageResultStep b llvm runtime emitted profile =
  StepIO
    ( do
        inventory <- cachedReadJson b (emitted ++ "/native-dependencies.json")
        let objects = J.values (J.get "objects" inventory)
        cachedVerifyNativeLink b objects
        ioReturn
          ( bindStep
              (linkNativeObjectsStep b llvm runtime profile objects)
              ( \result -> do
                  if J.getBool "cached" False result
                    then ioReturn ()
                    else verifyNativeLink b objects
                  ioReturn (StepDone result)
              )
          )
    )

linkPackageResult b llvm runtime emitted profile =
  runBuildStepSerial b (linkPackageResultStep b llvm runtime emitted profile)

verifyRuntimeArchives :: String -> String -> String -> IO ()
verifyRuntimeArchives runtime expectedCore expectedSys = do
  actualCore <- fileDigest (runtime ++ ("/" ++ RuntimeLibs.coreArchiveName))
  actualSys <- fileDigest (runtime ++ ("/" ++ RuntimeLibs.sysArchiveName))
  O.require
    (eqString actualCore expectedCore && eqString actualSys expectedSys)
    "runtime archives changed before or during native link"

linkNativeObjectsStep = linkObjectsUsing Nothing

linkObjectsUsing previous b llvm runtime profile objects =
  StepIO
    ( do
        llvmHash <- cachedFileDigest b (llvm ++ "/program.o")
        direct <-
          if directBackend (config b)
            then do
              producer <- cachedReadJson b (llvm ++ "/artifact.json")
              ioReturn (directInputsFor b (J.get "inputs" producer))
            else ioReturn False
        runtimeStamp <- cachedReadJson b (runtime ++ "/artifact.json")
        let stampInputs = J.get "inputs" runtimeStamp
            stampFiles = J.get "files" runtimeStamp
            coreArchive = runtime ++ ("/" ++ RuntimeLibs.coreArchiveName)
            sysArchive = runtime ++ ("/" ++ RuntimeLibs.sysArchiveName)
            system = J.getText "system" "" (tools b)
            isArchiveArtifact = J.has "runtime-libs-format" stampInputs
        (runtimeInputField, runtimeLinkItems, archiveCheck) <-
          if isArchiveArtifact
            then do
              strayObj <- fileExists (runtime ++ "/runtime.o")
              O.require
                ( S.not strayObj
                    && ( S.not (J.has "runtime.o" stampFiles)
                           && ( J.has RuntimeLibs.coreArchiveName stampFiles
                                  && ( J.has RuntimeLibs.sysArchiveName stampFiles
                                         && J.has RuntimeLibs.manifestName stampFiles
                                     )
                              )
                       )
                )
                "corrupt or mixed runtime archives cache artifact"
              let expectedCore = J.getText RuntimeLibs.coreArchiveName "" stampFiles
                  expectedSys = J.getText RuntimeLibs.sysArchiveName "" stampFiles
                  inputCore = J.getText "runtime-libs-core-sha256" "" stampInputs
                  inputSys = J.getText "runtime-libs-sys-sha256" "" stampInputs
              O.require
                (eqString expectedCore inputCore && eqString expectedSys inputSys)
                "runtime archive stamp does not match verified digests"
              verifyRuntimeArchives runtime expectedCore expectedSys
              ioReturn
                (("runtime-archives", obj2 "core" (J.str expectedCore) "sys" (J.str expectedSys)), RuntimeLibs.archiveLinkArgs system coreArchive sysArchive, Just (expectedCore, expectedSys))
            else do
              O.require
                ( J.has "runtime.o" stampFiles
                    && ( S.not (J.has RuntimeLibs.coreArchiveName stampFiles)
                           && S.not (J.has RuntimeLibs.sysArchiveName stampFiles)
                       )
                )
                "corrupt or mixed runtime object cache artifact"
              runtimeHash <- cachedFileDigest b (runtime ++ "/runtime.o")
              ioReturn
                (("runtime-object", J.str runtimeHash), [runtime ++ "/runtime.o"], Nothing)
        let libraries = J.getStrings "flags" (J.get "gmp" (tools b))
        let options =
              S.append
                (O.words "-O2 -Wno-override-module")
                ( if eqString (J.getText "mode" "" profile) "generate"
                    then ["-fprofile-generate"]
                    else []
                )
        let hostFlags =
              if J.has "windows" (tools b)
                then "-lshell32" : "-Wl,--no-insert-timestamp" : stackFlags b
                else stackFlags b
        let trailing = S.append libraries (S.append ["-lm"] hostFlags)
        let inputs =
              info
                ( S.append
                    ( S.map
                        (\key -> (key, J.get key (tools b)))
                        (O.words "clang system machine native_environment gmp")
                    )
                    [(if direct then "program-object" else "llvm-object", J.str llvmHash), runtimeInputField, ("flags", J.stringArray (S.append options trailing))]
                )
        let withLibraries = if S.null objects then inputs else J.set "native-crates" (J.Array objects) inputs
        ioReturn
          ( scheduledProduct previous
              b
              "native link"
              ( pgoInputs
                  profile
                  ( if J.has "windows" (tools b)
                      then J.set "windows" (J.get "windows" (tools b)) withLibraries
                      else withLibraries
                  )
              )
              ( \work ->
                  StepIO
                    ( do
                        case archiveCheck of
                          Just (expectedCore, expectedSys) -> verifyRuntimeArchives runtime expectedCore expectedSys
                          Nothing -> ioReturn ()
                        ioReturn
                          ( bindStep
                              ( captureStep
                                  b
                                  work
                                  ( S.append
                                      (clang b : options)
                                      ( S.append
                                          ((llvm ++ "/program.o") : S.map (J.getText "path" "") objects)
                                          ( S.append
                                              runtimeLinkItems
                                              (S.append trailing ["-o", executable b (work ++ "/program")])
                                          )
                                      )
                                  )
                                  ""
                                  ""
                              )
                              ( \_ -> do
                                  case archiveCheck of
                                    Just (expectedCore, expectedSys) -> verifyRuntimeArchives runtime expectedCore expectedSys
                                    Nothing -> ioReturn ()
                                  present <- fileExists (executable b (work ++ "/program"))
                                  O.require present "linker did not produce executable"
                                  copyWindowsFiles b work
                                  ioReturn (StepDone ())
                              )
                          )
                    )
              )
          )
    )

linkNativeObjects b llvm runtime profile objects =
  runBuildStepSerial b (linkNativeObjectsStep b llvm runtime profile objects)

assembleTargetResultStep ::
  Builder ->
  M.Package ->
  String ->
  J.Json ->
  String ->
  String ->
  String ->
  J.Json ->
  BuildStep J.Json
assembleTargetResultStep = assembleStep Nothing

assembleStep = assembleUsing Nothing

assembleUsing previous installed b p name target crate emitted linked profile =
  StepIO
    ( do
        metadataHash <- cachedFileDigest b (crate ++ "/unit.mlfci")
        objectHash <- cachedFileDigest b (crate ++ "/unit.mlfco")
        binaryHash <- cachedFileDigest b (executable b (linked ++ "/program"))
        let direct = directCrate b (M.crateIdentity p ("target-" ++ name))
            product = programFile direct
        llvmHash <- cachedFileDigest b (emitted ++ product)
        nativeInventory <- cachedFileDigest b (emitted ++ "/native-dependencies.json")
        let inputs =
              info
                [("toolchain", tools b), ("target", target), ("crate-path", J.str crate), ("metadata", J.str metadataHash), ("object", J.str objectHash), (if direct then "program-object" else "llvm", J.str llvmHash), ("binary", J.str binaryHash)]
            kind = "executable " ++ (M.packageName p ++ (":" ++ name))
            basis = pgoInputs profile (J.set "native-dependencies" (J.str nativeInventory) inputs)
            stamp dir proof = do
              requireScheduledFiles b proof
              let file = dir ++ "/dependency-files.json"
              saved <- readProofJson file
              receipt <- cachedReadJsonMaybe b (dir ++ "/artifact.json")
              let same name digest = do
                    let path = dir ++ "/" ++ name
                    present <- fileExists path
                    if present then ioBind (fileDigest path) (S.compose ioReturn (eqString digest)) else ioReturn False
              valid <- S.mapM (\(key,digest) -> same key digest)
                [("unit.mlfci",metadataHash),("unit.mlfco",objectHash),(O.base product,llvmHash),
                 ("native-dependencies.json",nativeInventory),(O.base (executable b "program"),binaryHash)]
              case receipt of
                Just doc@(J.Object _) -> case J.get "files" doc of
                  files@(J.Object _) -> do
                    bytes <- ioBind (byteArrayFromString (J.render proof ++ "\n")) byteArrayDigest
                    ioReturn (S.and valid && S.maybe False (J.equal proof) saved &&
                      J.equal (J.get "dependency-files.json" files) (J.str bytes) &&
                      J.equal (J.get "unit.mlfci" files) (J.str metadataHash) &&
                      J.equal (J.get "unit.mlfco" files) (J.str objectHash))
                  _ -> ioReturn False
                _ -> ioReturn False
            cache = case installed of
              Nothing -> cachedCheckedResultStep b kind basis (cachedValidCrateClosure b)
              Just proof ->
                let inputs = J.set "installed" proof basis
                 in case previous of
                      Nothing -> cachedCheckedResultStrictStep b kind inputs
                        (requireScheduledFiles b proof) (\dir -> stamp dir proof)
                      Just receipt -> \_ -> StepIO (do
                        requireProduct b kind inputs receipt
                        ok <- stamp (artifactPath receipt) proof
                        O.require ok "assembly differs from its verified predecessors"
                        ioReturn (StepDone receipt))
        ioReturn
          ( bindStep
              ( cache
                  ( \work ->
                      StepIO
                        ( do
                            O.copy (crate ++ "/unit.mlfci") (work ++ "/unit.mlfci")
                            O.copy (crate ++ "/unit.mlfco") (work ++ "/unit.mlfco")
                            case installed of
                              Nothing -> O.copy (crate ++ "/dependency-files.json") (work ++ "/dependency-files.json")
                              Just proof -> J.write (work ++ "/dependency-files.json") proof
                            O.copy (emitted ++ product) (work ++ product)
                            O.copy (emitted ++ "/native-dependencies.json") (work ++ "/native-dependencies.json")
                            O.copy (executable b (linked ++ "/program")) (executable b (work ++ "/program"))
                            copyWindowsFiles b work
                            ioReturn (StepDone ())
                        )
                  )
              )
              (\result -> ioReturn (StepDone (J.set "binary" (J.str (executable b (artifactPath result ++ "/program"))) result)))
          )
    )

assembleTargetResult ::
  Builder ->
  M.Package ->
  String ->
  J.Json ->
  String ->
  String ->
  String ->
  J.Json ->
  IO J.Json
assembleTargetResult b p name target crate emitted linked profile =
  runBuildStepSerial b (assembleTargetResultStep b p name target crate emitted linked profile)

queuePublicationFor :: Builder -> String -> String -> String -> IO ()
queuePublicationFor b name assemblyId artifact =
  do
    stamp <- cachedReadJson b (artifact ++ "/artifact.json")
    let key = O.base artifact
        files = J.get "files" stamp
        row =
          J.set
            "name"
            (J.str name)
            ( J.set
                "binary"
                (J.str (executable b (artifact ++ "/program")))
                ( J.set
                    "files"
                    files
                    (obj2 "artifact" (J.str artifact) "key" (J.str key))
                )
            )
    record b "pending-publications" row
    recordPublicationAnchor b (PublicationAnchor name assemblyId artifact key files row)

queuePublication :: Builder -> String -> String -> IO ()
queuePublication b name artifact = queuePublicationFor b name "" artifact

verifyCachedProvenance :: Maybe J.Json -> J.Json -> Bool
verifyCachedProvenance maybeRep res =
  case J.get "cached" res of
    J.Boolean cachedBool ->
      let kind = J.getText "kind" "" res
          key = J.getText "key" "" res
          isDirectAdmission = eqString kind "MLF object admission"
          expectedBuildRow =
            info
              [("kind", J.str kind), ("key", J.str key), ("cached", J.Boolean cachedBool)]
          buildsMatch =
            if isDirectAdmission
              then S.not cachedBool && S.not (J.has "builds" res)
              else case J.get "builds" res of
                J.Array [row] -> J.equal row expectedBuildRow
                _ -> False
          sameReportRows field =
            case maybeRep of
              Nothing -> True
              Just rep -> J.equal (J.get field res) (J.get field rep)
          matchesCache row = case row of
            J.Object _ -> J.equal (J.get "outer_cached" row) (J.Boolean cachedBool)
            _ -> False
          matchesCrate prefix row =
            matchesCache row
              && eqString kind (prefix ++ J.getText "crate" "" row)
              && J.equal (J.get "metadata" row) (J.get "metadata" res)
          cratesMatch =
            if O.starts "crate " kind
              then case J.get "crates" res of
                J.Array [crateRow] ->
                  matchesCrate "crate " crateRow
                    && matchesCache (J.get "queries" crateRow)
                    && matchesCache (J.get "validation" crateRow)
                    && J.equal (J.get "validation" crateRow) (J.get "validation" res)
                    && sameReportRows "crates"
                _ -> False
              else if modulePreview && eqString kind "checked-modules"
                then case J.get "crates" res of
                  J.Array [line] -> sameReportRows "crates" && matchesCache line && matchesCache (J.get "queries" line)
                  _ -> False
                else S.not (J.has "crates" res)
          releasesMatch =
            if O.starts "release " kind
              then case J.get "releases" res of
                J.Array [relRow] ->
                  matchesCrate "release " relRow
                    && J.equal (J.get "artifact" relRow) (J.get "artifact" res)
                    && sameReportRows "releases"
                _ -> False
              else S.not (J.has "releases" res)
          reportMatches =
            case maybeRep of
              Nothing -> True
              Just rep ->
                if isDirectAdmission
                  then case (J.get "builds" rep, J.get "object_producers" rep) of
                    (J.Array [], J.Array [prod]) ->
                      J.equal (J.get "key" prod) (J.str key)
                        && J.equal (J.get "cached" prod) (J.Boolean False)
                        && J.equal (J.get "emission_path" prod) (J.get "artifact" res)
                    _ -> False
                  else case J.get "builds" rep of
                    J.Array [row] -> J.equal row expectedBuildRow
                    J.Array rows -> S.not (eqString kind nativeLibraryKind) && S.any (\row -> J.equal row expectedBuildRow) rows
                    _ -> False
          modulesMatch = if modulePreview && eqString kind "checked-modules"
            then case J.get "module_checks" res of
              J.Array [detail] ->
                let disabled = J.equal (J.get "incremental" detail) (J.Boolean False)
                    status = if cachedBool then "outer-hit" else if disabled then "disabled" else "compiled"
                 in sameReportRows "module_checks" && J.equal (J.get "artifact" detail) (J.get "artifact" res) &&
                    eqString (J.getText "status" "" detail) status && J.getBool "objects_verified" False detail &&
                    J.has "report" detail == (S.not (cachedBool || disabled))
              _ -> False
            else True
       in buildsMatch && cratesMatch && releasesMatch && reportMatches && modulesMatch
    _ -> False

-- A runner can change the last result after all consumers have exited.
-- Check crate provenance again before accepting or publishing the schedule.
requireCrateProvenance :: J.Json -> J.Json -> J.Json -> IO ()
requireCrateProvenance job rep res =
  let jobKind = J.getText "kind" "" job
      library = eqString jobKind "library"
      kind = J.getText "kind" "" res
   in if library || eqString jobKind "target" || eqString jobKind "target-check"
        then
          O.require
            ( (if moduleJob job then eqString kind "checked-modules"
                else O.starts "crate " kind || (library && O.starts "release " kind))
                && verifyCachedProvenance (Just rep) res
            )
            ("invalid worker cached provenance: " ++ J.getText "id" "" job)
        else ioReturn ()

libraryJobId :: M.Package -> Bool -> String
libraryJobId p noPrelude =
  (if noPrelude then "library-no-prelude-" else "library-prelude-") ++ M.packageName p

libraryDependencyIds :: M.PackageGraph -> M.Package -> Bool -> [String]
libraryDependencyIds packageGraph pkg noPrelude =
  S.map
    (\p -> libraryJobId p noPrelude)
    (S.filter (\p -> S.not (S.null (M.packageModules p))) (M.directPackages packageGraph pkg))

-- Replay can observe a different checkout. Even if the files and receipts
-- agree with one another, their digests must still match this invocation.
scheduledSourcesMatch :: Builder -> M.Package -> J.Json -> Bool
scheduledSourcesMatch b pkg inputs =
  let packages = J.values (J.get "packages" (initial b))
      samePackage row = eqString (J.getText "name" "" row) (M.packageName pkg)
   in case S.find samePackage packages of
        Nothing -> False
        Just row ->
          let sources = J.get "sources" row
              matches (_, source) =
                let path = O.relative (M.packageRoot pkg) (J.getText "path" "" source)
                 in J.equal (J.get path sources) (J.get "sha256" source)
           in S.all matches (J.items (J.get "sources" inputs))

verifyCheckedLibraryReceipt ::
  Builder ->
  (String -> IO (J.Json, Maybe J.Json)) ->
  M.Package ->
  Bool ->
  Maybe J.Json ->
  J.Json ->
  IO String
verifyCheckedLibraryReceipt b lookupReceipt pkg expectedNoPrelude maybeRep libRes = do
  let expectedCrate = M.crateIdentity pkg "library"
      libArtifact = artifactPath libRes
      libImport = importPath libRes
      libKey = J.getText "key" "" libRes
      expectedArtifact = cacheDirectory b ++ ("/" ++ libKey)
      expectedReceipt = expectedArtifact ++ "/artifact.json"
      expectedMetadata = expectedArtifact ++ "/unit.mlfci"
  O.require
    ( S.not (M.isRelease pkg)
        && eqString (J.getText "kind" "" libRes) ("crate " ++ expectedCrate)
        && validDigest (J.str libKey)
        && eqString libArtifact expectedArtifact
        && eqString libImport expectedArtifact
        && eqString (J.getText "receipt" "" libRes) expectedReceipt
        && eqString (J.getText "metadata" "" libRes) expectedMetadata
        && verifyCachedProvenance maybeRep libRes
    )
    ("invalid checked library receipt: " ++ expectedCrate)
  valid <- cachedValidActionResult b libRes
  O.require valid ("checked library artifact failed validation: " ++ expectedCrate)
  libStamp <- cachedReadJson b expectedReceipt
  dependencies <-
    S.mapM
      ( \depId -> do
          (depRes, _) <- lookupReceipt depId
          ioReturn (importPath depRes)
      )
      (libraryDependencyIds (graph b) pkg expectedNoPrelude)
  (_, expectedInputs, _) <-
    checkedCrateInputsForWithPermission
      b
      pkg
      Nothing
      expectedCrate
      ""
      (M.packageModules pkg)
      dependencies
      expectedNoPrelude
      (M.allowPreludeModule pkg "library")
  expectedLibKey <- fingerprint b (obj2 "kind" (J.str ("crate " ++ expectedCrate)) "inputs" expectedInputs)
  O.require
    ( scheduledSourcesMatch b pkg expectedInputs
        && eqString libKey expectedLibKey
        && J.equal (J.get "key" libStamp) (J.str expectedLibKey)
        && J.equal (J.get "inputs" libStamp) expectedInputs
        && J.equal (J.get "files" libStamp) (J.get "files" libRes)
    )
    ("checked library artifact does not match scheduled inputs: " ++ expectedCrate)
  ioReturn expectedMetadata

verifyBoundNativeReceipt ::
  Builder ->
  (String -> IO (J.Json, Maybe J.Json)) ->
  M.Package ->
  Bool ->
  J.Json ->
  Maybe J.Json ->
  J.Json ->
  Maybe J.Json ->
  IO ()
verifyBoundNativeReceipt b lookupReceipt pkg expectedNoPrelude libRes maybeLibRep nativeRes maybeNativeRep = do
  metadata <- verifyCheckedLibraryReceipt b lookupReceipt pkg expectedNoPrelude maybeLibRep libRes
  (expectedInputs, _, _, _) <- deriveNativeLibraryInputs b metadata
  let expectedCrate = M.crateIdentity pkg "library"
  expectedSym <- nativeSymbol b expectedCrate
  expectedKey <- fingerprint b (obj2 "kind" (J.str nativeLibraryKind) "inputs" expectedInputs)
  let expectedArtifact = cacheDirectory b ++ ("/" ++ expectedKey)
      expectedReceipt = expectedArtifact ++ "/artifact.json"
  O.require
    ( eqString (J.getText "kind" "" nativeRes) nativeLibraryKind
        && eqString (J.getText "crate_id" "" nativeRes) expectedCrate
        && eqString (J.getText "identity" "" nativeRes) expectedSym
        && eqString (J.getText "key" "" nativeRes) expectedKey
        && eqString (artifactPath nativeRes) expectedArtifact
        && eqString (J.getText "receipt" "" nativeRes) expectedReceipt
        && J.equal (J.get "inputs" nativeRes) expectedInputs
        && verifyCachedProvenance maybeNativeRep nativeRes
    )
    ("native library receipt does not match scheduled job inputs or variant: " ++ expectedCrate)
  valid <- cachedValidActionResult b nativeRes
  O.require valid ("native library artifact failed validation: " ++ expectedCrate)
  strictOk <- strictValidNativeArtifact b expectedKey expectedInputs expectedSym expectedArtifact
  O.require strictOk ("native library artifact failed strict inventory validation: " ++ expectedCrate)
  stamp <- cachedReadJson b expectedReceipt
  O.require
    (J.equal (J.get "files" nativeRes) (J.get "files" stamp))
    ("native library receipt files differ from artifact stamp: " ++ expectedCrate)
  contract <- cachedReadJson b (expectedArtifact ++ "/contract.json")
  O.require
    (eqString (J.getText "status" "" nativeRes) (J.getText "status" "" contract))
    ("native library receipt status differs from contract: " ++ expectedCrate)

validNativeActionResultUsing ::
  (String -> String -> J.Json -> String -> IO (Either String J.Json)) ->
  (String -> String -> J.Json -> String -> String -> IO Bool) ->
  (J.Json -> String -> IO Bool) ->
  String ->
  String ->
  J.Json ->
  IO Bool
validNativeActionResultUsing checkNativeObject checkIdentity checkDirect artifact key result =
  let inputs = J.get "inputs" result
      owner = J.getText "crate_id" "" result
      symbol = J.getText "identity" "" result
      expectedStatus = J.getText "status" "" result
      receiptPath = J.getText "receipt" "" result
   in case inputs of
        J.Object _ ->
          if S.not
            ( S.not (eqString owner "")
                && eqString owner (J.getText "crate_id" "" inputs)
                && validDigest (J.str symbol)
                && eqString receiptPath (artifact ++ "/artifact.json")
                && verifyCachedProvenance Nothing result
            )
            then ioReturn False
            else do
              idOk <- checkIdentity artifact key inputs owner symbol
              if S.not idOk
                then ioReturn False
                else do
                  directOk <- checkDirect inputs artifact
                  if S.not directOk
                    then ioReturn False
                    else do
                      checked <- checkNativeObject artifact key inputs symbol
                      case checked of
                        Left _ -> ioReturn False
                        Right row ->
                          ioReturn (eqString (J.getText "status" "" row) expectedStatus)
        _ -> ioReturn False

-- A worker receipt fixes the bytes that the invocation consumed. Comparing
-- it with the current artifact stamp also rejects a replacement whose own
-- checksums are internally consistent but differ from the completed action.
validActionResultUsing ::
  (String -> String -> IO Bool) ->
  (String -> IO (Maybe J.Json)) ->
  (String -> IO Bool) ->
  (String -> String -> J.Json -> IO Bool) ->
  J.Json ->
  IO Bool
validActionResultUsing checkCache readJsonFile checkClosure checkNative result =
  do
    let artifact = artifactPath result
    let key = J.getText "key" "" result
    if S.not
      ( Host.absolutePath artifact
          && (validDigest (J.str key) && eqString (O.base artifact) key)
      )
      then ioReturn False
      else do
        own <- checkCache artifact key
        if S.not own
          then ioReturn False
          else do
            savedStamp <- readJsonFile (artifact ++ "/artifact.json")
            case savedStamp of
              Nothing -> ioReturn False
              Just stamp ->
                if S.not (J.equal (J.get "files" result) (J.get "files" stamp))
                  then ioReturn False
                  else do
                    imported <- validImportResultWith readJsonFile result
                    if S.not imported
                      then ioReturn False
                      else
                        if eqString (J.getText "kind" "" result) nativeLibraryKind
                          then checkNative artifact key result
                          else
                            if (J.has "metadata" result || J.has "binary" result)
                              then checkClosure artifact
                              else ioReturn True

validActionResultWith ::
  (String -> String -> IO Bool) ->
  (String -> IO (Maybe J.Json)) ->
  (String -> IO Bool) ->
  J.Json ->
  IO Bool
validActionResultWith checkCache readJsonFile checkClosure =
  validActionResultUsing
    checkCache
    readJsonFile
    checkClosure
    ( validNativeActionResultUsing
        cachedNativeObject
        (\_ _ _ _ symbol -> ioReturn (validDigest (J.str symbol)))
        (\inputs _ -> ioReturn (S.not (hasDirectCodegen inputs) || directInputs inputs))
    )

validActionResult :: J.Json -> IO Bool
validActionResult = validActionResultWith cacheValid readProofJson validCrateClosure

cachedValidActionResult :: Builder -> J.Json -> IO Bool
cachedValidActionResult b =
  validActionResultUsing
    (cachedCacheValid b)
    (cachedReadJsonMaybe b)
    (cachedValidCrateClosure b)
    ( validNativeActionResultUsing
        (if factoryTarget b then cachedNativeObjectFor NativeCrate.isolatedABI else cachedNativeRow b)
        ( \art k inputs owner sym -> do
            expectedKey <- fingerprint b (obj2 "kind" (J.str nativeLibraryKind) "inputs" inputs)
            expectedSym <- if factoryTarget b then nativeSymbolFor b NativeCrate.isolatedABI owner else nativeSymbol b owner
            ioReturn
              ( eqString k expectedKey
                  && eqString art (cacheDirectory b ++ ("/" ++ expectedKey))
                  && eqString sym expectedSym
                  && J.equal (J.get "target" inputs) (J.get "native-crate-target" (tools b))
              )
        )
        ( \inputs dir ->
            let expectedDirect = directCrate b (J.getText "crate_id" "" inputs)
             in if expectedDirect
                  then if directInputsFor b inputs then validDirectStamp b inputs dir else ioReturn False
                  else ioReturn (S.not (hasDirectCodegen inputs))
        )
    )

validImportResultWith :: (String -> IO (Maybe J.Json)) -> J.Json -> IO Bool
validImportResultWith readJsonFile result =
  if S.not (J.has "import_artifact" result)
    then ioReturn True
    else do
      let path = importPath result
      if S.not
        ( Host.absolutePath path
            && eqString (J.getText "metadata" "" result) (path ++ "/unit.mlfci")
        )
        then ioReturn False
        else do
          saved <- readJsonFile (artifactPath result ++ "/dependency-files.json")
          case saved of
            Nothing -> ioReturn False
            Just proof ->
              do
                let files = J.get "files" result
                ioReturn
                  ( validDependencyShape proof
                      && ( J.has (path ++ "/unit.mlfci") proof
                             && ( J.has (path ++ "/unit.mlfco") proof
                                    && ( J.equal
                                           (J.get (path ++ "/unit.mlfci") proof)
                                           (J.get "unit.mlfci" files)
                                           && J.equal
                                             (J.get (path ++ "/unit.mlfco") proof)
                                             (J.get "unit.mlfco" files)
                                       )
                                )
                         )
                  )

validImportResult result = validImportResultWith readProofJson result

validateWorkerResultsUsing :: (String -> IO String) -> (J.Json -> IO Bool) -> J.Json -> IO ()
validateWorkerResultsUsing digest checkAction scheduled =
  do
    let directory = O.parent (J.getText "plan" "" scheduled)
    invocation <- digest (directory ++ "/context.json")
    planDigest <- digest (J.getText "plan" "" scheduled)
    O.require
      ( eqString invocation (J.getText "invocation_id" "" scheduled)
          && eqString planDigest (J.getText "plan_digest" "" scheduled)
      )
      "build invocation changed during build/test"
    S.mapM_
      ( \job ->
          do
            let identity = J.getText "id" "" job
                jobDir = directory ++ ("/jobs/" ++ identity)
            saved <- J.read (jobDir ++ "/result.json")
            O.require
              ( J.getBool "complete" False saved
                  && ( eqString (J.getText "id" "" saved) identity
                         && eqString (J.getText "invocation_id" "" saved) invocation
                     )
              )
              ("worker receipt changed during build/test: " ++ identity)
            let embeddedReport = J.get "report" saved
                embeddedIsObject =
                  case embeddedReport of
                    J.Object _ -> True
                    _ -> False
            O.require
              (J.has "report" saved && embeddedIsObject)
              ("worker report missing during build/test: " ++ identity)
            let diskReportPath = jobDir ++ "/build-report.json"
            diskPresent <- fileExists diskReportPath
            O.require diskPresent ("worker build-report changed during build/test: " ++ identity)
            diskReport <- J.read diskReportPath
            O.require
              (J.equal diskReport embeddedReport)
              ("worker build-report changed during build/test: " ++ identity)
            requireCrateProvenance job embeddedReport (J.get "result" saved)
            valid <- checkAction (J.get "result" saved)
            O.require valid ("worker artifact changed during build/test: " ++ identity)
      )
      (J.values (J.get "jobs" scheduled))

verifyJobAnchorsLoop :: Builder -> String -> Map String (J.Json, J.Json) -> Map String ModuleAnchor -> [JobAnchor] -> [J.Json] -> IO ()
verifyJobAnchorsLoop b invDir verified targets anchors scheduledJobs =
  case (anchors, scheduledJobs) of
    ([], []) -> ioReturn ()
    (JobAnchor jobId resDigest repDigest expectedResult runtime : restA, row : restJ) ->
      do
        O.require
          (eqString (J.getText "id" "" row) jobId)
          ("scheduler job order changed during build/test: " ++ jobId)
        let jobDir = invDir ++ ("/jobs/" ++ jobId)
            resPath = jobDir ++ "/result.json"
            repPath = jobDir ++ "/build-report.json"
        resPresent <- fileExists resPath
        O.require resPresent ("worker receipt missing during build/test: " ++ jobId)
        actualRes <- fileDigest resPath
        O.require
          (eqString actualRes resDigest)
          ("worker receipt changed during build/test: " ++ jobId)
        repPresent <- fileExists repPath
        O.require repPresent ("worker build-report missing during build/test: " ++ jobId)
        actualRep <- fileDigest repPath
        O.require
          (eqString actualRep repDigest)
          ("worker build-report changed during build/test: " ++ jobId)
        saved <- J.read resPath
        diskRep <- J.read repPath
        O.require
          (J.equal (J.get "result" saved) expectedResult && J.equal (J.get "report" saved) diskRep)
          ("worker artifact receipt changed during build/test: " ++ jobId)
        requireCrateProvenance row diskRep expectedResult
        valid <- cachedValidActionResult b expectedResult
        O.require valid ("worker artifact changed during build/test: " ++ jobId)
        case runtime of
          Nothing -> ioReturn ()
          Just expected -> verifyModuleRuntime b expected expectedResult diskRep
        nextTargets <- if moduleJob row
          then do
            let lookup dep = case Map.lookup compareString dep verified of
                  Just (res,rep) -> ioReturn (res,Just rep)
                  Nothing -> O.fatal ("missing verified module predecessor: " ++ dep)
            if S.elem eqString (J.getText "kind" "" row) ["library","native","target-check","target"]
              then do
                anchor <- verifyModuleJob b lookup row expectedResult (Just diskRep)
                case anchor of
                  Nothing -> ioReturn targets
                  Just descriptor -> ioReturn (Map.insert compareString jobId descriptor targets)
              else do
                verifyModuleProduct b lookup targets row expectedResult diskRep
                ioReturn targets
          else if eqString (J.getText "kind" "" row) "native"
          then do
            let pkgName = J.getText "package" "" row
                noPrelude = J.getBool "no-prelude" False row
                libJobId = J.getText "library" "" row
                pkg = M.packageAt (graph b) (M.packageId (graph b) pkgName)
                lookupVerified depId =
                  case Map.lookup compareString depId verified of
                    Nothing -> O.fatal ("native anchor missing verified checked library predecessor: " ++ depId)
                    Just (res, rep) -> ioReturn (res, Just rep)
            (libRes, libRep) <- lookupVerified libJobId
            verifyBoundNativeReceipt b lookupVerified pkg noPrelude libRes libRep expectedResult (Just diskRep)
            ioReturn targets
          else ioReturn targets
        let nextVerified = Map.insert compareString jobId (expectedResult, diskRep) verified
        seq nextVerified (verifyJobAnchorsLoop b invDir nextVerified nextTargets restA restJ)
    _ -> O.fatal "scheduler job count changed during build/test"

verifyJobAnchorsWith :: Builder -> String -> [JobAnchor] -> [J.Json] -> IO ()
verifyJobAnchorsWith b invDir anchors scheduledJobs =
  verifyJobAnchorsLoop b invDir Map.empty Map.empty anchors scheduledJobs

findAnchoredJob :: String -> [SchedulerAnchor] -> Maybe JobAnchor
findAnchoredJob targetId anchors =
  case anchors of
    [] -> Nothing
    SchedulerAnchor _ _ _ _ _ _ _ _ jobs : rest ->
      case S.find (\(JobAnchor jid _ _ _ _) -> eqString jid targetId) jobs of
        Just found -> Just found
        Nothing -> findAnchoredJob targetId rest

verifyPublicationsWith :: Builder -> [SchedulerAnchor] -> [PublicationAnchor] -> [J.Json] -> IO ()
verifyPublicationsWith b schedAnchors pubAnchors diskPubs =
  case (pubAnchors, diskPubs) of
    ([], []) -> ioReturn ()
    (PublicationAnchor name assemblyId artifact key files expectedRow : restP, diskRow : restD) ->
      do
        O.require
          (J.equal diskRow expectedRow)
          ("pending-publications entry changed during build/test: " ++ name)
        O.require
          ( eqString (J.getText "name" "" expectedRow) name
              && eqString (artifactPath expectedRow) artifact
              && eqString (J.getText "key" "" expectedRow) key
              && J.equal (J.get "files" expectedRow) files
          )
          ("invalid anchored publication entry: " ++ name)
        if S.not (eqString assemblyId "")
          then case findAnchoredJob assemblyId schedAnchors of
            Nothing ->
              O.fatal ("publication assembly job missing from anchor: " ++ assemblyId)
            Just (JobAnchor _ _ _ jobResult _) ->
              O.require
                ( eqString assemblyId ("assemble-e-" ++ name)
                    && eqString (artifactPath jobResult) artifact
                    && eqString (J.getText "key" "" jobResult) key
                    && J.equal (J.get "files" jobResult) files
                )
                ("publication does not match anchored assembly job: " ++ name)
          else ioReturn ()
        valid <- cachedValidActionResult b expectedRow
        O.require valid ("queued executable changed during build/test: " ++ name)
        verifyPublicationsWith b schedAnchors restP restD
    _ -> O.fatal "pending-publications count changed during build/test"

verifySchedulerAnchorsWith :: Builder -> [SchedulerAnchor] -> [J.Json] -> [J.Json] -> IO ()
verifySchedulerAnchorsWith b anchors schedRows schedResults =
  case (anchors, (schedRows, schedResults)) of
    ([], ([], [])) -> ioReturn ()
    (SchedulerAnchor invDir invId planPath planDigest runnerResPath runnerResDigest expectedRow expectedOutcome jobs : restA, (row : restR, resRow : restRes)) ->
      do
        O.require
          (J.equal row expectedRow)
          "scheduler entry changed during build/test"
        let expectedHelper = J.get "helper" expectedRow
            ctxPath = invDir ++ "/context.json"
        actualHelper <- cachedFileDigest b (J.getText "path" "" expectedHelper)
        O.require
          (eqString actualHelper (J.getText "sha256" "" expectedHelper))
          "scheduler helper identity changed during build/test"
        ctxPresent <- fileExists ctxPath
        O.require ctxPresent "build invocation context missing during build/test"
        actualInv <- fileDigest ctxPath
        O.require
          (eqString actualInv invId && eqString invId (J.getText "invocation_id" "" expectedRow))
          "build invocation changed during build/test"
        planPresent <- fileExists planPath
        O.require planPresent "build plan missing during build/test"
        actualPlan <- fileDigest planPath
        O.require
          (eqString actualPlan planDigest && eqString planDigest (J.getText "plan_digest" "" expectedRow))
          "build plan changed during build/test"
        O.require
          (J.equal resRow expectedOutcome)
          "scheduler_results changed during build/test"
        O.require
          ( J.getBool "complete" False expectedOutcome
              && J.equal (J.get "exit_code" expectedOutcome) (J.num 0)
              && eqString (J.getText "invocation_id" "" expectedOutcome) invId
              && eqString (J.getText "plan_digest" "" expectedOutcome) planDigest
          )
          "anchored scheduler result is incomplete or failed"
        if S.not (eqString runnerResPath "")
          then do
            rrPresent <- fileExists runnerResPath
            O.require rrPresent "runner result missing during build/test"
            actualRR <- fileDigest runnerResPath
            O.require
              (eqString actualRR runnerResDigest)
              "runner result changed during build/test"
            diskOutcome <- J.read runnerResPath
            O.require
              (J.equal diskOutcome expectedOutcome)
              "runner result content changed during build/test"
          else ioReturn ()
        verifyJobAnchorsWith b invDir jobs (J.values (J.get "jobs" expectedRow))
        verifySchedulerAnchorsWith b restA restR restRes
    _ -> O.fatal "scheduler invocation or scheduler_results list changed during build/test"

validateWorkerResultsWith :: Builder -> J.Json -> IO ()
validateWorkerResultsWith b =
  validateWorkerResultsUsing (cachedFileDigest b) (cachedValidActionResult b)

-- Published names form one transaction, including shared DLLs and the manager's
-- helper. Backups remain until every rename succeeds. Recovery runs under the
-- build-directory lock before a later command overwrites its report.
publicationRoot :: String -> String
publicationRoot buildDirectory = (buildDirectory ++ "/bin/.mlf-publications")

publicationName :: String -> Bool
publicationName name =
  ( (stringLength name > 0)
      && ( S.not (O.starts "." name)
             && S.all
               ( \i ->
                   let c = stringCodeAt name i
                    in ( ((c >= 48) && (c <= 57))
                           || ( ((c >= 65) && (c <= 90))
                                  || (((c >= 97) && (c <= 122)) || ((c == 45) || ((c == 46) || (c == 95))))
                              )
                       )
               )
               (S.range 0 (stringLength name - 1))
         )
  )

publicationFile :: String -> String -> String -> J.Json
publicationFile name source digest =
  J.set "sha256" (J.str digest) (obj2 "name" (J.str name) "source" (J.str source))

publicationFiles :: Builder -> J.Json -> [J.Json] -> IO [J.Json]
publicationFiles b report publications =
  do
    let binaries =
          S.concatMap
            ( \row ->
                let artifact = J.getText "artifact" "" row
                 in let files = J.get "files" row
                     in publicationFile
                          (O.base (executable b (J.getText "name" "" row)))
                          (executable b (artifact ++ "/program"))
                          (J.text (J.get (O.base (executable b "program")) files))
                          : S.map
                            ( \name ->
                                publicationFile name (artifact ++ ("/" ++ name)) (J.text (J.get name files))
                            )
                            (windowsFiles b)
            )
            publications
    let manager =
          ( eqString (M.packageName (M.rootPackage (graph b))) "mlf-compiler"
              && S.any (\row -> eqString (J.getText "name" "" row) "mlfpkg") publications
          )
    helper <-
      if manager
        then do
          let helpers =
                S.map (J.get "helper") (J.values (J.getOr "scheduler" (J.Array []) report))
          O.require (S.not (S.null helpers)) "missing build runner installation identity"
          let identity = S.head helpers
          ioReturn
            [ publicationFile
                (O.base (executable b "mlf-build-runner"))
                (J.getText "path" "" identity)
                (J.getText "sha256" "" identity)
            ]
        else ioReturn []
    S.foldM
      ( \saved row ->
          do
            let name = J.getText "name" "" row
            O.require
              (publicationName name && validDigest (J.get "sha256" row))
              "invalid publication file"
            case S.find (\old -> eqString (J.getText "name" "" old) name) saved of
              Nothing -> ioReturn (S.append saved [row])
              Just old ->
                do
                  O.require
                    (J.equal (J.get "sha256" old) (J.get "sha256" row))
                    ("conflicting publication files: " ++ name)
                  ioReturn saved
      )
      []
      (S.append binaries helper)

publicationMove :: String -> String -> IO Int
publicationMove source destination =
  O.exec "" ["/bin/mv", "-f", source, destination] "" "" "" 1800

publicationRemove :: String -> IO Int
publicationRemove path = O.exec "" ["/bin/rm", "-rf", path] "" "" "" 1800

publicationDigest :: String -> IO String
publicationDigest path =
  do
    present <- fileExists path
    if present then fileDigest path else ioReturn ""

preparePublications :: String -> [J.Json] -> IO String
-- No published destination has changed when this recovery journal is written.
preparePublications buildDirectory = preparePublicationsAt (publicationRoot buildDirectory) (buildDirectory ++ "/bin")

preparePublicationsAt base destinationDir files =
  do
    O.mkdir base
    transaction <- temporaryDirectory base (base ++ "/transaction.")
    O.mkdir (transaction ++ "/new")
    O.mkdir (transaction ++ "/old")
    O.mkdir (transaction ++ "/restore")
    let names = S.map (J.getText "name" "") files
    O.require
      ((S.length names == S.length (S.nubBy eqString names)) && S.all publicationName names)
      "duplicate or invalid publication filename"
    entries <-
      S.mapM
        ( \row ->
            do
              let name = J.getText "name" "" row
              let destination = (O.join destinationDir name)
              let expected = J.getText "sha256" "" row
              O.require (validDigest (J.str expected)) "invalid publication checksum"
              isDirectory <- directoryExists destination
              O.require
                (S.not isDirectory)
                ("publication destination is a directory: " ++ destination)
              destKindResult <- OutputTransaction.pathKind destination
              destKind <-
                case destKindResult of
                  Right k -> do
                    O.require
                      (S.not (eqString k "directory"))
                      ("publication destination is a directory: " ++ destination)
                    ioReturn k
                  Left message -> do
                    O.require False message
                    ioReturn ""
              O.copy (J.getText "source" "" row) (transaction ++ ("/new/" ++ name))
              staged <- fileDigest (transaction ++ ("/new/" ++ name))
              O.require (eqString staged expected) ("publication source changed: " ++ name)
              old <- publicationDigest destination
              O.require
                ( if eqString destKind "missing"
                    then eqString old ""
                    else
                      if eqString destKind "regular"
                        then S.not (eqString old "")
                        else True
                )
                ("published file changed while staging: " ++ name)
              if eqString old ""
                then ioReturn ()
                else do
                  O.copy destination (transaction ++ ("/old/" ++ name))
                  backup <- fileDigest (transaction ++ ("/old/" ++ name))
                  O.require
                    (eqString backup old)
                    ("published file changed while staging: " ++ name)
              ioReturn
                ( J.set
                    "old_kind"
                    (J.str destKind)
                    (J.set "old" (J.str old) (obj2 "name" (J.str name) "new" (J.str expected)))
                )
        )
        files
    J.write
      (transaction ++ "/journal.json")
      (obj2 "format" (J.num 1) "entries" (J.Array entries))
    writeFile (transaction ++ "/committed.new") "complete\n"
    ioReturn transaction

validPublicationOldKind :: J.Json -> Bool
validPublicationOldKind row =
  if S.not (J.has "old_kind" row)
    then True
    else
      let oldKind = J.getText "old_kind" "" row
          old = J.getText "old" "" row
       in J.equal (J.get "old_kind" row) (J.str oldKind)
            && ( (eqString oldKind "missing" && eqString old "")
                   || (eqString oldKind "regular" && validDigest (J.get "old" row))
                   || (eqString oldKind "other" && (eqString old "" || validDigest (J.get "old" row)))
               )

publicationEntries :: String -> IO [J.Json]
publicationEntries transaction =
  do
    journal <- J.read (transaction ++ "/journal.json")
    let entries = J.values (J.get "entries" journal)
    let names = S.map (J.getText "name" "") entries
    O.require
      ( J.equal (J.get "format" journal) (J.num 1)
          && ( (S.length names == S.length (S.nubBy eqString names))
                 && ( S.all publicationName names
                        && S.all
                          ( \row ->
                              ( validDigest (J.get "new" row)
                                  && (eqString (J.getText "old" "" row) "" || validDigest (J.get "old" row))
                                  && validPublicationOldKind row
                              )
                          )
                          entries
                    )
             )
      )
      "invalid publication recovery journal"
    ioReturn entries

stagedPublicationUnconsumed :: String -> J.Json -> IO Bool
stagedPublicationUnconsumed transaction row = do
  let name = J.getText "name" "" row
      staged = transaction ++ ("/new/" ++ name)
  stagedKind <- OutputTransaction.pathKind staged
  case stagedKind of
    Right actualKind ->
      if eqString actualKind "regular"
        then do
          digest <- publicationDigest staged
          ioReturn (eqString digest (J.getText "new" "" row))
        else ioReturn False
    Left _ -> ioReturn False

publicationRollbackRecoverable ::
  String ->
  String ->
  String ->
  Either String String ->
  Bool ->
  Bool
publicationRollbackRecoverable oldKind old current kindResult unconsumed =
  case kindResult of
    Left _ -> False
    Right actualKind ->
      if eqString oldKind "other"
        then eqString current old && eqString actualKind "other" && unconsumed
        else
          if eqString oldKind "missing"
            then
              if eqString current ""
                then eqString actualKind "missing"
                else eqString actualKind "regular"
            else
              if eqString old ""
                then
                  if eqString current ""
                    then eqString actualKind "missing" || (eqString actualKind "other" && unconsumed)
                    else eqString actualKind "regular"
                else
                  if eqString current old
                    then eqString actualKind "regular" || (eqString oldKind "" && eqString actualKind "other" && unconsumed)
                    else eqString actualKind "regular" || eqString actualKind "missing"

-- Validate all backups and destinations before restoring anything. A changed
-- unrelated file or an already-overwritten symlink is never silently dropped
-- by recovery; keep the journal instead.
rollbackPublicationsAt destinationDir transaction entries =
  do
    checks <-
      S.mapM
        ( \row ->
            do
              let name = J.getText "name" "" row
              let old = J.getText "old" "" row
              let oldKind = J.getText "old_kind" "" row
              let destination = (O.join destinationDir name)
              isDirectory <- directoryExists destination
              current <-
                if isDirectory then ioReturn "directory" else publicationDigest destination
              backup <-
                if eqString old ""
                  then ioReturn ""
                  else publicationDigest (transaction ++ ("/old/" ++ name))
              kind <- OutputTransaction.pathKind destination
              unconsumed <- stagedPublicationUnconsumed transaction row
              ioReturn
                ( eqString old backup
                    && ( eqString current ""
                           || (eqString current old || eqString current (J.getText "new" "" row))
                       )
                    && publicationRollbackRecoverable oldKind old current kind unconsumed
                )
        )
        entries
    if S.not (S.and checks)
      then ioReturn False
      else do
        restored <-
          S.mapM
            ( \row ->
                do
                  let name = J.getText "name" "" row
                  let old = J.getText "old" "" row
                  let oldKind = J.getText "old_kind" "" row
                  let destination = (O.join destinationDir name)
                  let restoreFromBackup =
                        do
                          let staged = (transaction ++ ("/restore/" ++ name))
                          copied <-
                            O.exec
                              ""
                              ["/bin/cp", "-p", transaction ++ ("/old/" ++ name), staged]
                              ""
                              ""
                              ""
                              1800
                          if (copied /= 0)
                            then ioReturn False
                            else do
                              code <- publicationMove staged destination
                              ioReturn (code == 0)
                  current <- publicationDigest destination
                  kind <- OutputTransaction.pathKind destination
                  unconsumed <- stagedPublicationUnconsumed transaction row
                  if S.not (publicationRollbackRecoverable oldKind old current kind unconsumed)
                    then ioReturn False
                    else
                      if eqString current old
                        then
                          if eqString old ""
                            then ioReturn True
                            else case kind of
                              Right actualKind ->
                                if eqString actualKind "regular"
                                  then do
                                    execSame <- publicationExecMatches (transaction ++ ("/old/" ++ name)) destination
                                    if execSame then ioReturn True else restoreFromBackup
                                  else
                                    if eqString actualKind "other" && unconsumed
                                      then ioReturn True
                                      else ioReturn False
                              Left _ -> ioReturn False
                        else
                          if eqString old ""
                            then do
                              code <- publicationRemove destination
                              ioReturn (code == 0)
                            else restoreFromBackup
            )
            (S.reverse entries)
        ioReturn (S.and restored)

recoverPublicationAt destinationDir transaction =
  do
    committed <- fileExists (transaction ++ "/committed")
    journal <- fileExists (transaction ++ "/journal.json")
    if (committed || S.not journal)
      then O.remove transaction
      else do
        entries <- publicationEntries transaction
        restored <- rollbackPublicationsAt destinationDir transaction entries
        O.require
          restored
          ("cannot restore interrupted publication; preserved backups in " ++ transaction)
        O.remove transaction

recoverPublications :: String -> IO ()
recoverPublications buildDirectory = recoverPublicationsAt (publicationRoot buildDirectory) (buildDirectory ++ "/bin")

recoverPublicationsAt base destinationDir =
  do
    present <- directoryExists base
    if S.not present
      then ioReturn ()
      else do
        names <- O.entries base
        S.mapM_
          ( \name ->
              if O.starts "transaction." name
                then recoverPublicationAt destinationDir (base ++ ("/" ++ name))
                else ioReturn ()
          )
          (S.sortBy compareString names)

commitPublicationFiles ::
  String ->
  String ->
  (String -> String -> IO Int) ->
  [J.Json] ->
  IO Bool
commitPublicationFiles buildDirectory = commitPublicationFilesAt (buildDirectory ++ "/bin")

-- POSIX `test -x` exits 0 (executable), 1 (not executable), or >1 (error).
-- Only exact (0,0) or (1,1) prove matching executability; any error code
-- conservatively falls back to replacing or restoring the file.
publicationExecStatusMatches :: Int -> Int -> Bool
publicationExecStatusMatches left right =
  (left == 0 && right == 0) || (left == 1 && right == 1)

publicationExecMatches :: String -> String -> IO Bool
publicationExecMatches left right = do
  windows <- O.isWindows
  if windows
    then ioReturn True
    else do
      leftCode <- O.exec "" ["/bin/test", "-x", left] "" "" "" 1800
      rightCode <- O.exec "" ["/bin/test", "-x", right] "" "" "" 1800
      ioReturn (publicationExecStatusMatches leftCode rightCode)

-- Skip replacing an existing plain regular file whose bytes (and POSIX
-- executability) already match the staged replacement. Never skip symlinks or
-- reparse points so publication always owns a plain regular destination file.
publicationUnchanged :: String -> String -> J.Json -> IO Bool
publicationUnchanged destinationDir transaction row =
  let name = J.getText "name" "" row
      old = J.getText "old" "" row
      expected = J.getText "new" "" row
   in if S.not (eqString old "") && eqString old expected
        then do
          let destination = O.join destinationDir name
          kind <- OutputTransaction.pathKind destination
          case kind of
            Right actualKind ->
              if eqString actualKind "regular"
                then do
                  current <- publicationDigest destination
                  if S.not (eqString current expected)
                    then ioReturn False
                    else publicationExecMatches (transaction ++ ("/new/" ++ name)) destination
                else ioReturn False
            Left _ -> ioReturn False
        else ioReturn False

commitPublicationFilesAt :: String -> String -> (String -> String -> IO Int) -> [J.Json] -> IO Bool
commitPublicationFilesAt destinationDir transaction move entries =
  case entries of
    [] ->
      do
        code <- publicationMove (transaction ++ "/committed.new") (transaction ++ "/committed")
        ioReturn (code == 0)
    row : rest ->
      do
        let name = J.getText "name" "" row
        unchanged <- publicationUnchanged destinationDir transaction row
        if unchanged
          then commitPublicationFilesAt destinationDir transaction move rest
          else do
            code <- move (transaction ++ ("/new/" ++ name)) (O.join destinationDir name)
            if (code /= 0)
              then ioReturn False
              else commitPublicationFilesAt destinationDir transaction move rest

publishFilesUsing :: String -> (String -> String -> IO Int) -> [J.Json] -> IO Bool
-- Cleanup failure does not turn a completed commit into a failed command.
-- A committed journal can safely be cleaned by the next locked command.
publishFilesUsing buildDirectory = publishFilesAt (publicationRoot buildDirectory) (buildDirectory ++ "/bin")

publishFilesAt :: String -> String -> (String -> String -> IO Int) -> [J.Json] -> IO Bool
publishFilesAt base destinationDir move files =
  if S.null files
    then ioReturn True
    else do
      recoverPublicationsAt base destinationDir
      transaction <- preparePublicationsAt base destinationDir files
      entries <- publicationEntries transaction
      success <- commitPublicationFilesAt destinationDir transaction move entries
      if success
        then do
          ignored <- publicationRemove transaction
          ioReturn True
        else do
          restored <- rollbackPublicationsAt destinationDir transaction entries
          O.require
            restored
            ( "publication failed and rollback is pending; preserved backups in "
                ++ transaction
            )
          O.remove transaction
          ioReturn False

verifyHashesUsing :: (String -> IO String) -> J.Json -> IO ()
verifyHashesUsing digest values =
  S.mapM_
    ( \entry ->
        do
          actual <- digest (S.fst entry)
          O.require
            (eqString actual (J.text (S.snd entry)))
            ("input changed during build/test: " ++ S.fst entry)
    )
    (J.items values)

verifyHashesWith :: Builder -> J.Json -> IO ()
verifyHashesWith b = verifyHashesUsing (cachedFileDigest b)

verifyHashes :: J.Json -> IO ()
verifyHashes = verifyHashesUsing fileDigest

finish :: Builder -> IO ()
-- Validate the whole set before replacing any published name. Command tests
-- run after scheduling and may have changed an artifact or its closure.
-- Publish strictly from the immutable in-memory anchored publication list
-- after verifying exact parity with disk pending-publications (P0-1).
finish b =
  withFreshScheduleCache
    b
    ( do
        report <- validateInCurrentPass b
        publications <-
          case anchorSlot b of
            Nothing -> ioReturn (J.values (J.getOr "pending-publications" (J.Array []) report))
            Just slot -> do
              SessionAnchors _ pubAnchors <- stToIO (readSTArray slot 0)
              ioReturn (S.map pubAnchorRow pubAnchors)
        S.mapM_
          ( \row ->
              do
                valid <- cachedValidActionResult b row
                O.require
                  valid
                  ("queued executable changed during build/test: " ++ J.getText "name" "" row)
                let files = J.get "files" row
                O.require
                  ( S.all
                      (\name -> J.has name files)
                      (O.base (executable b "program") : windowsFiles b)
                  )
                  "queued executable is missing a publication file"
          )
          publications
        files <- publicationFiles b report publications
        published <- publishFilesUsing (directory b) publicationMove files
        O.require published "publication failed; previous executables restored"
        completeWithReport b report
    )

-- Join scheduler reports only after the immutable object is published.
-- The producer may be a different worker from the codegen or object job.
-- Work paths remain in diagnostics and never enter content-addressed keys.
codegenReport report =
  let commands = J.values (J.get "commands" report)
      producers = J.values (J.getOr "object_producers" (J.Array []) report)
      original metadata product row = case J.getStrings "argv" row of
        _ : "build" : "--emit" : "object" : "--object" : path : _ ->
          if eqString (O.base path) "program.o"
            && (O.starts (O.parent metadata ++ ".work-") path || O.starts (product ++ ".work-") path)
            then Just path
            else Nothing
        _ -> Nothing
      join row =
        if J.has "emission_path" row
          then do
            let product = J.getText "emission_path" "" row
            case S.find (\item -> eqString (J.getText "emission_path" "" item) product) producers of
              Nothing -> ioReturn row
              Just proof -> do
                let fields = S.filter (\(key, _) -> S.not (eqString key "job_id" || eqString key "emission_path")) (J.items proof)
                    combined = J.Object (S.append fields (J.items row))
                    paths = S.mapMaybe (original (J.getText "metadata" "" row) product) commands
                case paths of
                  [] ->
                    if J.equal (J.get "backend" combined) (J.str Codegen.objectBackend)
                      then ioReturn (J.set "cached" (J.Boolean (J.getBool "outer_cached" False (J.get "queries" row))) combined)
                      else ioReturn combined
                  [path] -> ioReturn (J.set "emitted_path" (J.str path) (J.set "cached" (J.Boolean False) combined))
                  _ -> O.fatal "ambiguous direct object producer"
          else ioReturn row
   in do
        rows <- S.mapM join (J.values (J.getOr "codegen" (J.Array []) report))
        let clean = J.Object (S.filter (\(key, _) -> S.not (eqString key "object_producers")) (J.items report))
        ioReturn (J.set "codegen" (J.Array rows) clean)

completeWithReport :: Builder -> J.Json -> IO ()
completeWithReport b report =
  do
    ready <- if directBackend (config b) then codegenReport report else ioReturn report
    let done = J.set "complete" (J.Boolean True) ready
    J.write (reportPath b) done
    case reportSlot b of
      Nothing -> ioReturn ()
      Just slot -> stToIO (writeSTArray slot 0 (ReportBuffer False Nothing))

complete :: Builder -> IO ()
complete b =
  do
    report <- readReport b
    completeWithReport b report

verifyDepBindingsWith :: Builder -> J.Json -> IO ()
verifyDepBindingsWith b entry =
  case entry of
    J.Object _ ->
      case J.get "bindings" entry of
        J.Array rows ->
          do
            O.require (S.not (S.null rows)) "empty runtime header dependency binding record"
            S.mapM_
              ( \row ->
                  case row of
                    J.Array [J.String origPath, J.String expectedReal, J.String expectedSha] ->
                      do
                        present <- fileExists origPath
                        O.require present ("runtime header dependency missing: " ++ origPath)
                        actualReal <- canonicalPath origPath
                        O.require
                          (eqString actualReal expectedReal)
                          ("runtime header dependency target changed: " ++ origPath)
                        actualSha <- cachedFileDigest b actualReal
                        O.require
                          (eqString actualSha expectedSha)
                          ("runtime header dependency changed: " ++ origPath)
                    _ -> O.fatal "invalid runtime header dependency binding row"
              )
              rows
        _ -> O.fatal "missing bindings array in runtime_header_bindings record"
    _ -> O.fatal "invalid runtime_header_bindings record"

verifyInputs :: Builder -> IO ()
verifyInputs b = validate b

validate :: Builder -> IO ()
validate b =
  withFreshScheduleCache
    b
    ( do
        _ <- validateInCurrentPass b
        ioReturn ()
    )

validateInCurrentPass :: Builder -> IO J.Json
validateInCurrentPass b = do
  flushReport b
  validateBufferedInputs b

-- A restored plan has only an in-memory report until the compiler has
-- accepted it. Avoid flushing a candidate over the live build report.
validateBufferedInputs :: Builder -> IO J.Json
validateBufferedInputs b =
  do
    verifyPgo (J.getObject "native-pgo" (config b))
    snapshot <- M.snapshot (graph b)
    O.require
      (J.equal snapshot (initial b))
      "package sources or manifests changed during build/test"
    S.mapM_
      ( \key ->
          do
            let identity = J.get key (tools b)
            actual <- cachedFileDigest b (J.getText "path" "" identity)
            O.require
              (eqString actual (J.getText "sha256" "" identity))
              (key ++ " changed during build/test")
      )
      (if J.has "ncg" (tools b) then O.words "compiler clang pkg-config manager ncg" else O.words "compiler clang pkg-config manager")
    verifyHashesWith b (J.get "runtime" (tools b))
    verifyHashesWith b (J.get "libraries" (J.get "gmp" (tools b)))
    verifyHashesWith b (J.get "headers" (J.get "gmp" (tools b)))
    if J.has "windows" (tools b)
      then do
        verifyHashesWith b (J.get "dlls" (J.get "windows" (tools b)))
        let helper = J.get "helper" (J.get "windows" (tools b))
        actual <- cachedFileDigest b (J.getText "path" "" helper)
        O.require
          (eqString actual (J.getText "sha256" "" helper))
          "Windows host helper changed during build/test"
      else ioReturn ()
    report <- readReport b
    S.mapM_
      ( \row ->
          if J.has "native_report" row
            then do
              saved <- cachedReadJson b (J.getText "native_report" "" row)
              cachedVerifyNativeLink b (J.values (J.get "objects" saved))
            else ioReturn ()
      )
      (J.values (J.getOr "codegen" (J.Array []) report))
    S.mapM_
      ( \value ->
          do
            verifyHashesWith b (J.get "libraries" value)
            verifyHashesWith b (J.get "headers" value)
      )
      (J.values (J.getOr "native_inputs" (J.Array []) report))
    S.mapM_ (verifyDepBindingsWith b) (J.values (J.getOr "runtime_header_bindings" (J.Array []) report))
    S.mapM_
      ( \row ->
          do
            let helper = J.get "helper" row
            actual <- cachedFileDigest b (J.getText "path" "" helper)
            O.require
              (eqString actual (J.getText "sha256" "" helper))
              "build runner changed during build/test"
      )
      (J.values (J.getOr "scheduler" (J.Array []) report))
    S.mapM_ (validateWorkerResultsWith b) (J.values (J.getOr "scheduler" (J.Array []) report))
    case anchorSlot b of
      Nothing -> ioReturn ()
      Just slot ->
        do
          SessionAnchors schedAnchors pubAnchors <- stToIO (readSTArray slot 0)
          verifySchedulerAnchorsWith
            b
            schedAnchors
            (J.values (J.getOr "scheduler" (J.Array []) report))
            (J.values (J.getOr "scheduler_results" (J.Array []) report))
          verifyPublicationsWith
            b
            schedAnchors
            pubAnchors
            (J.values (J.getOr "pending-publications" (J.Array []) report))
    ioReturn report
