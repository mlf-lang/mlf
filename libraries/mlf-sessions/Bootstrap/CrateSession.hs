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

-- Shared source/file compilation owns its solver regions and checked groups.
module Bootstrap.CrateSession
  ( compileSpecFile,
    compileSpecFileWithPrelude,
    compileSpecFileWithVerification,
    compileSpecFileUsingInstaller,
    compileSpecFileUsingMode,
    tryCheckedCommand,
    tryCheckedCommandWithImages,
    runCheckedFile,
    runCheckedPlan,
    runCheckedArtifacts,
    runCheckedModules,
    runCheckedModulesWithPins, runCheckedWithFresh,
    moduleRequestDigest,
    loadInstalledObjects, loadLocatedObjects, prepareInstalledObjects, prepareFreshObjects,
    ReusePolicy (..),
    reusePolicy,
    ObservationRules (..),
    observationRules,
    ruleFields,
    LocalInputs (..),
    localFields,
    observeLocal,
    DependencyInput (..),
    DependencyInputs (..),
    dependencyFields,
    SourceChoice (..),
    sourceChoice,
    BuiltinOrigin (..),
    ExpectedInputs (..),
    expectedFields,
    Admissions,
    emptyAdmissions,
    observeGraph,
    orderedClosure,
    observationSteps,
    ReportBasis,
    reportBasis,
    replayReport,
    packedBasis,
    Work (..),
    RunCosts (..),
    RunFacts (..),
    runFacts,
    assembleReport,
    IncrementalMode (..),
    isNonIncremental,
    resolveIncrementalMode,
    compileSources,
    CompiledCrate,
    compiledObject,
    compiledInterfaces,
    compiledInterfacesWithRoot,
    compiledContracts,
    compiledSourcePaths,
    compiledHeaders,
    compiledMetadata,
    compiledCompilerDigest,
    compiledCompilerDigestIO,
    PlanInputs (..),
    compilerImageDigest,
    CompilationSession,
    freshSession,
    newRetainedSession,
    recordCompiled,
    recordPublishedMetadata,
    loadPlan,
    loadPlanWith,
    loadPlanWithMode,
    compileInSession,
    compileInSessionWithMode,
    compileForEmit,
    canonicalTargetPath,
    separateWriters,
    sameTargetName,
    sessionObjects,
    QueryStorage (..),
    SourceRoot,
    SourceFailure (..),
    sourceFailureError,
    compileSourceRoot,
    compileSourceRootChecked,
    compileExpressionRoot,
    compileExpressionRootWithPath,
    compileExpressionRootWithPathChecked,
    rootObject,
    rootDisplayNames,
    rootDictionaryNames,
    rootNames,
    compileSpecFileRetainedUsingInstaller,
    compileSpecFileRetainedInPlan,
  )
where

import qualified Bootstrap.ArtifactAdmission as AA
import qualified Bootstrap.ArtifactDeclarations as AD
import qualified Bootstrap.ArtifactGraph as ArtifactGraph
import qualified Bootstrap.ArtifactIndex as Index
import qualified Bootstrap.ArtifactManifest as AM
import qualified Bootstrap.ArtifactPair as AP
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactTypes as AT
import qualified Bootstrap.BinaryCodec as Binary
import qualified Bootstrap.Bitstream as W
import qualified Bootstrap.GenerationImage as Image
import qualified Bootstrap.ArtifactFinal as Final
import qualified Bootstrap.ArtifactGroups as AG
import qualified Bootstrap.ArtifactOwners as AO
import qualified Bootstrap.BuiltinPreludeContext as Builtin
import qualified Bootstrap.BuiltinPreludeLiteral as Literal
import qualified Bootstrap.Classes as Classes
import qualified Bootstrap.CompilerCore as Compiler
import qualified Bootstrap.Constraint as C
import Bootstrap.Crate
  ( CrateEntry (..),
    CrateSpec,
    ensureBuiltinWith,
    specCache,
    specDependencies,
    specIdentity,
    withPreludeLoading,
  )
import qualified Bootstrap.Crate as Crate
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateGraph as CrateGraph
import qualified Bootstrap.CrateQuery as Query
import qualified Bootstrap.Data as D
import qualified Bootstrap.Dependency as Dependency
import qualified Bootstrap.Elaborate as E
import qualified Bootstrap.EvidenceBoundary as Boundary
import qualified Bootstrap.Graph as G
import qualified Bootstrap.Graph.IndexStore as K
import qualified Bootstrap.Graph.Solver as S
import qualified Bootstrap.Host as Host
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.InferenceUnit as Inference
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntRank as Rank
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Lexer as Lexer
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.ModuleCut as Cut
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.OutputTransaction as Transaction
import qualified Bootstrap.QueryGraph as QueryGraph
import qualified Bootstrap.Resolved as R
import qualified Bootstrap.ST as ST
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as Set
import qualified Bootstrap.SourceEquality as Equality
import qualified Bootstrap.SourceInference as Source
import Bootstrap.Std
import qualified Bootstrap.Std as L
import Bootstrap.Types
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as T
import MLF.Primitive

-- Only the file-owned compiler can construct this receipt. It survives
-- successful object/query publication and owns the exact checked root plus
-- the dependency metadata snapshot used to infer it.
data CompiledCrate
  = CompiledCrate
      Artifact.CrateObject
      [(String, (Artifact.CrateInterface, String))]
      (Maybe Artifact.PublishedMetadata)
      String
      (Map String Artifact.PublishedMetadata)
      [String]

compiledSourcePaths (CompiledCrate _ _ _ _ _ paths) = paths

compiledObject (CompiledCrate object _ _ _ _ _) = object

compiledInterfaces (CompiledCrate _ rows _ _ _ _) = Artifact.contractInterfaces rows

compiledInterfacesWithRoot compiled path =
  snoc (compiledInterfaces compiled) (path, Artifact.objectInterface (compiledObject compiled))

compiledContracts (CompiledCrate object rows _ _ _ _) =
  snoc (map snd rows) (Artifact.dependencyContract (Artifact.objectInterface object))

compiledMetadata (CompiledCrate _ _ metadata _ _ _) = metadata

compiledCompilerDigest (CompiledCrate _ _ _ digest _ _) = digest

compiledCompilerDigestIO compiled =
  let digest = compiledCompilerDigest compiled
   in if eqString digest "" then compilerImageDigest else ioReturn digest

data IncrementalMode = Incremental | NonIncremental

isNonIncremental :: IncrementalMode -> Bool
isNonIncremental mode = case mode of
  Incremental -> False
  NonIncremental -> True

-- CLI flags take precedence over MLF_INCREMENTAL. Combining --no-incremental
-- with -Zincremental-verify-ich fails closed; explicit -Zincremental-verify-ich
-- overrides MLF_INCREMENTAL=0.
resolveIncrementalMode :: Bool -> Bool -> IO (Either String IncrementalMode)
resolveIncrementalMode cliNoIncremental cliVerifyIch =
  if cliNoIncremental
    then
      if cliVerifyIch
        then ioReturn (Left "--no-incremental cannot be combined with -Zincremental-verify-ich")
        else ioReturn (Right NonIncremental)
    else
      if cliVerifyIch
        then ioReturn (Right Incremental)
        else do
          setting <- getEnv "MLF_INCREMENTAL"
          if eqString setting "0"
            then ioReturn (Right NonIncremental)
            else
              if eqString setting "" || eqString setting "1"
                then ioReturn (Right Incremental)
                else ioReturn (Left ("invalid MLF_INCREMENTAL value (expected 0 or 1): " ++ setting))

-- Only the file-only checked commands may request whole-crate reuse.
-- Neither policy changes the incremental mode of ordinary compilation.
data ReusePolicy = Ordinary | TryGeneration

-- Only checked-only jobs discard the in-memory object. The legacy native
-- and link paths still need their original, pruned package.
data StepPolicy = ForEmit | CheckOnly | CheckedArtifacts ArtifactOutput Bool (() -> Maybe Builtin.PreparedPrelude) (STArray IOWorld Publications) (STArray IOWorld (Map String (ByteArray,String,String)))

-- Only the successful private staging path can supply this value. Keep
-- its dependency pins separate from ordinary retained interface metadata.
-- Version 2 is closed over the resolver catalogue and local outputs.
-- Carry discovery failures to the normal dependency diagnostic position,
-- so a bad source in the first step still wins.
data Publications = Publications Bool (Map String Publication) (Maybe String)

-- Only the module entry protects every spec (including the root) even
-- when incremental checking is disabled. Preserve the legacy command.
data ArtifactOutput = PairsOnly | ModulePairs String (Maybe ModuleRun) (Maybe (STArray IOWorld String))

-- Run-local delivery and persistent generation authority are separate.
-- The latter requires the explicit private store and a plan snapshot.
data ModuleRun = ModuleRun (Maybe (ArtifactGraph.PlanReader,ArtifactGraph.Fresh -> IO ())) (Maybe (GenerationAuthority,ObservationRules,Bool)) (STArray IOWorld PlanSnapshot) (String -> IO ()) (STArray IOWorld (Map String Prior))

data Publication = Publication ByteArray Artifact.CrateInterface [AM.Dependency] !(Maybe ArtifactGraph.Summary)

-- The verified writer and module recovery consume the same observed
-- bytes. Bind that boundary once, including the memo's logical keys.
data ArtifactSnapshot = ArtifactSnapshot Bool (Map String Publication)
    (STArray IOWorld (Map String (ByteArray,String,String)))
    (Map String (String,ByteArray,Maybe (String,String)))

-- A fresh checked-only step publishes metadata. Its caller cannot ask for
-- the transient fragments, or pass a stand-in object to a later emitter.
data StepProduct a = Produced a | HeaderOnly Publication

requireProduct :: forall a. IO (Either String (StepProduct a)) -> IO (Either String a)
requireProduct action = do
  result <- action
  ioReturn (case result of
    Left message -> Left message
    Right (Produced value) -> Right value
    Right (HeaderOnly _) -> Left "crate plan lacks retained object")

stepMetadata :: Bool -> StepProduct CompiledCrate -> Either String (Artifact.PublishedMetadata, Maybe Artifact.CrateObject)
stepMetadata retain product = case product of
  HeaderOnly _ -> Left "unexpected artifact publication"
  Produced compiled -> case compiledMetadata compiled of
    Nothing -> Left "crate plan publication lacks metadata"
    Just header -> Right (header,if retain then Just (compiledObject compiled) else Nothing)

reusePolicy :: IncrementalMode -> Bool -> IO ReusePolicy
reusePolicy mode verifyAll =
  if isNonIncremental mode || verifyAll
    then ioReturn Ordinary
    else do
      audit <- getEnv "MLF_QUERY_SEMANTIC_AUDIT"
      rename <- getEnv "MLF_RENAME_AUDIT"
      profile <- getEnv "MLF_QUERY_PROFILE"
      failpoint <- getEnv "MLF_QUERY_FAILPOINT"
      crateProfile <- getEnv "MLF_CRATE_PROFILE"
      ioReturn
        ( if eqString audit "1" || eqString rename "1" || eqString profile "1" || not (eqString failpoint "" && eqString crateProfile "")
            then Ordinary
            else TryGeneration
        )

data Step = Step String String

finishCheckedPublish :: QueryGraph.Session -> IO (Either String Bool)
finishCheckedPublish = QueryGraph.publish

-- These values describe inputs, not authority to skip a check or publish.
-- The caller supplies the builtin source identity from its compiler literal
-- and the checked configuration (including target and installer policy).
data ObservationRules = ObservationRules String String String String

observationRules :: CompilationSession -> String -> String -> IO (Either String ObservationRules)
observationRules session builtinSource configuration = do
  image <- case session of
    FreshSession -> compilerImageDigest
    RetainedSession _ (PlanInputs digest _ _) _ _ -> ioReturn digest
  compatibility <- Open.compatibilityIdentity
  ioReturn
    ( do
        dictionary <- compatibility
        ensure (Query.validSourceContextDigest image && Query.validSourceContextDigest dictionary) "invalid compiler observation"
        Right (ObservationRules image builtinSource configuration dictionary)
    )

ruleFields (ObservationRules image builtinSource configuration dictionary) =
  Separate.pack
    [ "checked-file/1",
      image,
      Lexer.sourceSyntaxName SharedHaskellV1,
      Lexer.frontendSemanticVersion,
      Lexer.primitiveAbi,
      Lexer.builtinInterfaceVersion,
      builtinSource,
      Artifact.builtinCrateIdentity,
      dictionary,
      Query.sourceQueryFormat,
      "open-fragment-checker-1/finish-receipt-1",
      "queries/1",
      configuration
    ]

-- Raw text and canonical text each retain their own SHA. Paths remain in
-- the input record, outside the logical dependency projection.
data LocalInputs = LocalInputs CrateSpec String String String String String String [Crate.SourceInput]

localFields local@(LocalInputs _ _ _ _ _ _ _ sources) = localWith local sources

localWith (LocalInputs spec file location prefix raw rawHash normalizedHash _) sources =
  let source (Crate.SourceInput (Crate.SourceStamp name spelling path hash) size dialect) =
        Separate.pack [name, spelling, path, dialect, showInt size, hash]
   in Separate.pack
        [ file,
          location,
          prefix,
          raw,
          rawHash,
          Crate.canonicalSpec spec,
          normalizedHash,
          if eqString (Crate.specEntry spec) "" then "library" else "entry",
          "explicit-module-table/1",
          Separate.pack (map source sources)
        ]

observedPath name = do
  present <- if Host.hasNul name 0 then ioReturn False else fileExists name
  if present
    then ioBind (canonicalPath name) (\path -> ioReturn (Right path))
    else ioReturn (Left ("missing crate input: " ++ name))

observationSteps path = do
  raw <- Crate.observedText path
  ioReturn
    ( do
        (text, _) <- raw
        steps <- planEntries text
        Right (map (\(Step file prefix) -> (file, prefix)) steps)
    )

observeLocal :: String -> String -> IO (Either String LocalInputs)
observeLocal = observeLocalGuarded noOutputs

observeLocalGuarded guard file prefix = do
  windows <- guardWindows guard
  case outputParts windows prefix of
    Left message -> ioReturn (Left message)
    Right (parent, leaf) -> do
      exists <- directoryExists parent
      if not exists
        then ioReturn (Left ("missing output parent: " ++ parent))
        else do
          directory <- canonicalPath parent
          location <- observedPath file
          input <- Crate.observedText file
          case do
            path <- location
            (raw, hash) <- input
            spec <- Crate.decodeSpec raw
            Right (spec, path, raw, hash) of
            Left message -> ioReturn (Left message)
            Right (spec, path, raw, hash) -> do
              normalized <- Query.sourceInputHash (Crate.canonicalSpec spec)
              sources <- Crate.observeSources spec
              ioReturn
                ( do
                    ensure (Query.validSourceContextDigest normalized) "invalid spec digest"
                    mapEither (LocalInputs spec file path (childPath directory leaf) raw hash normalized) sources
                )

-- No path, object association, or file checksum is a logical contract.
-- Each closure row carries the full open metadata digest in addition to
-- the public semantic fingerprint required by incoming edges.
data DependencyInput = DependencyInput String String String String Int String [(String, String, String)]

-- An explicit interface has no object prerequisite. An implicit install
-- would additionally require evidence of a trusted pair before any reuse.
data BuiltinOrigin = NoBuiltin | ProvidedBuiltin | InstalledBuiltin String Int String

data DependencyInputs = DependencyInputs BuiltinOrigin [(String, String)] [DependencyInput]

dependencyFields (DependencyInputs origin direct closure) =
  let provider = case origin of
        NoBuiltin -> "unused"
        ProvidedBuiltin -> "provided"
        InstalledBuiltin _ _ _ -> "installed"
      installation = case origin of
        InstalledBuiltin path size hash -> Separate.pack [path, showInt size, hash]
        _ -> ""
      contract (DependencyInput identity semantic full _ _ _ children) =
        Separate.pack
          [ identity,
            semantic,
            full,
            Separate.pack (map (\(name, _, required) -> Separate.pack [name, required]) children)
          ]
      physical (DependencyInput _ _ _ path size digest children) =
        Separate.pack [path, showInt size, digest, Separate.pack (map Artifact.dependencyPath children)]
   in ( Separate.pack [provider, Separate.pack (map fst direct), Separate.pack (map contract closure)],
        Separate.pack [installation, Separate.pack (map snd direct), Separate.pack (map physical closure)]
      )

-- Derived choices only come from the ordinary source preparation, or
-- later, from a separately authenticated exact match of its raw inputs.
data SourceChoice = SourceChoice Bool String String

sourceChoice spec sources = do
  bound <- Crate.bindSourceEntry spec sources
  Right (SourceChoice (Crate.needsBuiltin (Crate.specMode spec) sources) (Crate.specEntry bound) "source")

data ExpectedInputs = ExpectedInputs ObservationRules LocalInputs SourceChoice DependencyInputs

expectedFields (ExpectedInputs rules inputs (SourceChoice needs entry flavor) dependencies) =
  case dependencyFields dependencies of
    (logical, physical) ->
      Separate.pack
        [ "checked-observation/1",
          ruleFields rules,
          localFields inputs,
          if needs then "uses-builtin" else "no-builtin",
          entry,
          flavor,
          logical,
          physical
        ]

-- An exact match can share decoding, semanticFingerprint and openMetadata
-- within the plan. A later graph still reads its own bytes and revalidates
-- every edge. Never store a graph success or retain a failed decode.
data Admission = Admission ByteArray (Artifact.CrateInterface, String) DependencyInput

data Admissions = Admissions (Map String Admission)

emptyAdmissions = Admissions M.empty

readAdmission measure slot path = do
  raw <- Storage.readRaw path
  case raw of
    Left message -> ioReturn (Left (path ++ ": " ++ message))
    Right bytes -> do
      previous <- stToIO (readSTArray slot 0)
      let admit = do
            decoded <- measure (Artifact.decodeInterfaceBytes bytes)
            case decoded of
              Left message -> ioReturn (Left (path ++ ": " ++ message))
              Right iface -> do
                size <- lengthByteArray bytes
                digest <- byteArrayDigest bytes
                full <- Artifact.openMetadata iface
                case full of
                  Left message -> ioReturn (Left message)
                  Right metadata -> do
                    let contract = Artifact.dependencyContract iface
                        row = DependencyInput (Artifact.crateId iface) (snd contract) metadata path size digest (Artifact.crateDependencies iface)
                        next = M.insert compareString path (Admission bytes contract row) previous
                    seq next (stToIO (writeSTArray slot 0 next))
                    ioReturn (Right contract)
      case M.lookup compareString path previous of
        Nothing -> admit
        Just (Admission prior contract _) -> do
          same <- byteArrayEqual bytes prior
          if same then ioReturn (Right contract) else admit

-- Check the actual target of each path as well as the ordinary graph's
-- identity-indexed validation. A different path into the same graph must
-- not silently substitute a sibling provider.
edgeProvider byName (name, _, required) =
  case M.lookup compareString name byName of
    Just (provider, digest) -> do
      ensure (eqString digest required) "crate dependency path or version changed"
      Right provider
    Nothing -> Left "missing observed provider"

checkObservedEdge byName edge@(_, path, _) = do
  resolved <- observedPath path
  ioReturn
    ( do
        actual <- resolved
        provider <- edgeProvider byName edge
        ensure (eqString provider actual) "crate dependency path or version changed"
        Right actual
    )

observeGraph :: Admissions -> CrateSpec -> SourceChoice -> IO (Either String (DependencyInputs, Admissions))
observeGraph = observeGraphUsing id

observeGraphUsing measure (Admissions previous) spec (SourceChoice needs _ _) = do
  slot <- stToIO (newSTArray 1 previous)
  let load done = Artifact.loadGraphContractRows Nothing (readAdmission measure slot) [] done
      collect origin direct rows = do
        current <- stToIO (readSTArray slot 0)
        let byName = M.fromList compareString (map (\(path, (iface, digest)) -> (Artifact.crateId iface, (path, digest))) rows)
            lookupRow (path, _) = case M.lookup compareString path current of
              Nothing -> Left "missing admitted interface"
              Just (Admission _ _ row) -> Right row
            edge path = case M.lookup compareString path current of
              Nothing -> Left "missing direct interface"
              Just (Admission _ (iface, _) _) -> Right (Artifact.crateId iface, path)
        edges <- mapM (checkObservedEdge byName) (concatMap (\(_, (iface, _)) -> Artifact.crateDependencies iface) rows)
        ioReturn
          ( do
              _ <- sequenceEither edges
              entries <- traverseEither edge direct
              closure <- traverseEither lookupRow rows
              Right (DependencyInputs origin entries closure, Admissions current)
          )
  paths <- mapM observedPath (specDependencies spec)
  case sequenceEither paths of
    Left message -> ioReturn (Left message)
    Right direct -> do
      first <- load [] direct
      case first of
        Left message -> ioReturn (Left message)
        Right rows ->
          if not needs
            then collect NoBuiltin direct rows
            else case Crate.builtinProvider fst rows of
              Just (path, _) -> collect ProvidedBuiltin (nubBy eqString (path : direct)) rows
              Nothing -> do
                -- Observe only, never install or confer trust on this pair.
                implicit <- observedPath (Crate.specPrelude spec ++ ".mlfci")
                case implicit of
                  Left message -> ioReturn (Left message)
                  Right path -> do
                    loaded <- load rows [path]
                    case loaded of
                      Left message -> ioReturn (Left message)
                      Right allRows ->
                        if any (\(file, (iface, _)) -> eqString file path && eqString (Artifact.crateId iface) Artifact.builtinCrateIdentity && elem eqString "MLF.Primitive" (Artifact.crateModules iface)) allRows
                          then do
                            object <- observedPath (Crate.specPrelude spec ++ ".mlfco")
                            case object of
                              Left message -> ioReturn (Left message)
                              Right location -> do
                                raw <- Storage.readRaw location
                                case raw of
                                  Left message -> ioReturn (Left message)
                                  Right bytes -> do
                                    size <- lengthByteArray bytes
                                    hash <- byteArrayDigest bytes
                                    collect (InstalledBuiltin location size hash) (nubBy eqString (path : direct)) allRows
                          else ioReturn (Left "missing implicit builtin interface")

-- Report format 1 persists immutable identity, group order and metadata.
-- Take the actual counts and per-group outcomes from this invocation.
-- Every diagnostic is optional, so absent instrumentation is not a zero.
data ReportBasis
  = ReportBasis String String [(String, [String], String, String)]
  | CachedRows String String Int String

data Work = Work Int Int

data RunCosts = RunCosts (Maybe Work) (Maybe Work) (Maybe Work) (Maybe Work) (Maybe Work) (Maybe Work)

data RunFacts = RunFacts String String Int Int Int [Query.GroupResult] RunCosts | ReuseAll Int RunCosts

reportBasis identity semantic (Query.QueryReport _ _ rows) =
  ReportBasis identity semantic (map (\(Query.GroupResult name members _ digest key) -> (name, members, digest, key)) rows)

-- Work is count and elapsed microseconds. The independent slots are Di,
-- P, G, Dq, retained files and restored files, in that order.
runFacts identity semantic costs (Query.QueryReport inferred reused rows) =
  RunFacts identity semantic inferred reused (length rows) rows costs

assembleReport :: ReportBasis -> RunFacts -> Either String (String, RunCosts)
assembleReport (ReportBasis identity semantic groups) (RunFacts owner fingerprint inferred reused total outcomes costs) = do
  let matched ((name, members, digest, key), Query.GroupResult actual names _ hash query) =
        eqString name actual && eqString key query && eqString digest hash && eqList eqString members names
  ensure (eqString identity owner && eqString semantic fingerprint) "query report basis mismatch"
  ensure (total == length groups && total == length outcomes) "query report count mismatch"
  ensure (all matched (zip groups outcomes)) "query report group mismatch"
  ensure (reused == length (filter (\(Query.GroupResult _ _ cached _ _) -> cached) outcomes) && inferred == total - reused) "query report outcome mismatch"
  Right (Query.reportJSON identity semantic (Query.QueryReport inferred reused outcomes), costs)
assembleReport (CachedRows identity semantic count body) (ReuseAll total costs) = do
  ensure (count == total && count >= 0) "whole-crate report count mismatch"
  let empty = Query.reportJSON identity semantic (Query.QueryReport 0 count [])
  Right (stringSlice empty 0 (stringLength empty - 3) ++ body ++ "]}\n", costs)
assembleReport _ _ = Left "query report evidence mismatch"

-- A sealed group vector has exactly one representation for whole-crate
-- replay. Cache only that immutable body, never the old run's counters.
packedBasis basis = case basis of
  CachedRows _ _ _ _ -> basis
  ReportBasis name semantic groups ->
    let encode (key, members, digest, query) = Query.groupJSON (Query.GroupResult key members True digest query)
     in CachedRows name semantic (length groups) (intercalate "," (map encode groups))

replayReport identity semantic basis =
  case packedBasis basis of
    packed@(CachedRows name digest count _) -> do
      ensure (eqString name identity && eqString digest semantic) "query report contract mismatch"
      assembleReport packed (ReuseAll count (RunCosts Nothing Nothing Nothing Nothing Nothing Nothing))
    _ -> Left "unsealed query groups"

-- Scope these admissions to this compilation. Native consumers still read
-- the current file and compare the complete bytes before reusing one.
compiledHeaders (CompiledCrate _ _ metadata _ headers _) rootPath = case metadata of
  Nothing -> headers
  Just receipt -> M.insert compareString rootPath receipt headers

data PlanInputs = PlanInputs String (Map String Artifact.PublishedMetadata) Artifact.PlanPrelude

compilerImageDigest = ioBind getExecutablePath fileDigest

-- A fresh invocation reads dependencies from disk. A plan keeps both
-- indexes of each successfully published dependency under its canonical
-- metadata path. The artifact readers still validate the current bytes.
data CompilationSession
  = FreshSession
  | -- Keep the plan as a protected input, never a lock or an output lease.
    RetainedSession [String] PlanInputs (Map String Artifact.CrateObject) (STArray IOWorld (Map String Artifact.DependencyReceipt))

freshSession = FreshSession

newRetainedSession :: IO CompilationSession
newRetainedSession = newRetainedSessionFor []

newRetainedSessionFor plans = do
  compiler <- compilerImageDigest
  prelude <- Artifact.newPlanPrelude
  receipts <- stToIO (newSTArray 1 M.empty)
  ioReturn (RetainedSession plans (PlanInputs compiler M.empty prelude) M.empty receipts)

recordCompiled :: Bool -> CompilationSession -> String -> CompiledCrate -> IO CompilationSession
recordCompiled retainObject session metadataPath compiled = case session of
  FreshSession -> ioReturn FreshSession
  RetainedSession plans (PlanInputs compiler headers prelude) objects receipts -> do
    present <- fileExists metadataPath
    if not present
      then ioReturn session
      else do
        path <- canonicalPath metadataPath
        case compiled of
          CompiledCrate obj _ maybeMeta _ _ _ ->
            let nextHeaders = case maybeMeta of
                  Nothing -> headers
                  Just header -> M.insert compareString path header headers
                nextObjects =
                  if retainObject
                    then M.insert compareString path obj objects
                    else objects
             in seq
                  nextHeaders
                  ( seq
                      nextObjects
                      (ioReturn (RetainedSession plans (PlanInputs compiler nextHeaders prelude) nextObjects receipts))
                  )

recordPublishedMetadata :: CompilationSession -> String -> Artifact.PublishedMetadata -> IO CompilationSession
recordPublishedMetadata session metadataPath header = case session of
  FreshSession -> ioReturn FreshSession
  RetainedSession plans (PlanInputs compiler headers prelude) objects receipts -> do
    present <- fileExists metadataPath
    if not present
      then ioReturn session
      else do
        path <- canonicalPath metadataPath
        let nextHeaders = M.insert compareString path header headers
        seq nextHeaders (ioReturn (RetainedSession plans (PlanInputs compiler nextHeaders prelude) objects receipts))

sessionObjects FreshSession = M.empty
sessionObjects (RetainedSession _ _ objects _) = objects

-- Keep the last canonical public metadata encoding of each dependency
-- only in this plan. The ID locates a candidate. The artifact writer
-- compares the complete ordered fields against the current interface.
makeRetainedObject slot iface dependencies fragments = do
  let add current dependency =
        let key = Artifact.crateId dependency
         in if M.member compareString key current
              then ioReturn current
              else do
                receipt <- Artifact.newDependencyReceipt
                let next = M.insert compareString key receipt current
                seq next (ioReturn next)
  previous <- stToIO (readSTArray slot 0)
  retained <- foldM add previous dependencies
  stToIO (writeSTArray slot 0 retained)
  Artifact.makeOpenObjectWithReceipts retained iface dependencies fragments

compileInSession ::
  CompilationSession ->
  Bool ->
  (String -> IO (Either String String)) ->
  String ->
  String ->
  IO (Either String CompiledCrate)
compileInSession = compileInSessionWithMode Incremental

compileInSessionWithMode ::
  IncrementalMode ->
  CompilationSession ->
  Bool ->
  (String -> IO (Either String String)) ->
  String ->
  String ->
  IO (Either String CompiledCrate)
compileInSessionWithMode mode session verifyAll install file prefix =
  requireProduct (compileStep noOutputs ForEmit mode session verifyAll install (Step file prefix))

-- Only a compiler-owned checked command can start this driver. In
-- particular an arbitrary install callback cannot be replaced with a hit.
-- A candidate supplies hints; its pin never confers publication authority.
data MissReason = NotSupported | ChangedInputs | ChangedGeneration

data StorageError = Corrupt String | OutputFailure String

data Lookup a = Hit a | Miss MissReason | Damaged StorageError

data GenerationPin = GenerationPin String

data Candidate = Candidate GenerationPin SourceChoice DependencyInputs GenerationInputs

data CheckedPublication = CheckedPublication ExpectedInputs Artifact.CrateObject ReportBasis String QueryGraph.Session

data VerifiedPair = VerifiedPair ByteArray ByteArray DependencyInput ReportBasis Work Work

-- The implementation owns both immutable snapshots and all writes. No
-- store operation, pin, byte buffer or lock escapes to the public API.
data GenerationStore
  = GenerationStore
      (ObservationRules -> LocalInputs -> IO (Lookup Candidate))
      (LockedStore -> ExpectedInputs -> GenerationPin -> IO (Lookup VerifiedPair))
      (LockedStore -> VerifiedPair -> String -> IO (Either StorageError (Work, Work)))
      (LockedStore -> CheckedPublication -> IO (Either StorageError GenerationPin))
      (String -> String -> RunCosts -> IO ())

data LockedStore = LockedStore GenerationStore String String

-- Only the authenticated control record supplies a tentative closure.
-- The caller must independently admit it under the current inputs.
localKey rules local = Separate.pack [ruleFields rules,localFields local]

encodeInputRow (DependencyInput name semantic full path size hash edges) =
  Separate.pack [name,semantic,full,path,showInt size,hash,Separate.pack (map Artifact.encodeDependency edges)]

generationCount value = do
  let n = stringLength value
      decimal i = i == n || (stringCodeAt value i >= 48 && stringCodeAt value i <= 57 && decimal (i+1))
  ensure (n > 0 && n <= 9 && decimal 0) "invalid generation count"
  let count = readInt value
  ensure (count <= Storage.maxBytes && eqString (showInt count) value) "invalid generation count"
  Right count

decodeInputRow raw = do
  fields <- Separate.unpack raw
  case fields of
    [name,semantic,full,path,size,hash,children] -> do
      n <- generationCount size
      edges <- bindEither (Separate.unpack children) (traverseEither Artifact.decodeDependency)
      ensure (n > 0 && Host.absolutePath path && QueryGraph.validHash hash) "invalid generation interface"
      Right (DependencyInput name semantic full path n hash edges)
    _ -> Left "invalid generation dependency"

encodeHint (SourceChoice needs entry flavor) (DependencyInputs origin roots rows) =
  let mode = case origin of
        NoBuiltin -> "unused"
        ProvidedBuiltin -> "provided"
        InstalledBuiltin path n digest -> Separate.pack [path,showInt n,digest]
      pair (name,path) = Separate.pack [name,path]
   in Separate.pack [if needs then "1" else "0",entry,flavor,mode,Separate.pack (map pair roots),Separate.pack (map encodeInputRow rows)]

decodeHint pin raw targets = do
  fields <- Separate.unpack raw
  let bad = "invalid generation hint"
      direct text = do
        values <- Separate.unpack text
        case values of
          [name,path] -> Right (name,path)
          _ -> Left bad
  case fields of
    [use,entry,flavor,mode,roots,rows] -> do
      ensure (eqString use "0" || eqString use "1") bad
      kind <- case mode of
        "unused" -> Right NoBuiltin
        "provided" -> Right ProvidedBuiltin
        _ -> do
          installed <- Separate.unpack mode
          case installed of
            [path,size,hash] -> do
              n <- generationCount size
              ensure (n > 0 && Host.absolutePath path && QueryGraph.validHash hash) bad
              Right (InstalledBuiltin path n hash)
            _ -> Left bad
      directRows <- bindEither (Separate.unpack roots) (traverseEither direct)
      closure <- bindEither (Separate.unpack rows) (traverseEither decodeInputRow)
      Right (Candidate (GenerationPin pin) (SourceChoice (eqString use "1") entry flavor) (DependencyInputs kind directRows closure) targets)
    _ -> Left bad

encodeBasis :: ReportBasis -> Either String String
encodeBasis basis = case packedBasis basis of
  CachedRows name semantic count body -> Right (Separate.pack [name,semantic,showInt count,body])
  _ -> Left "unsealed query groups"

decodePair (ci,co,row,groups) = do
  admitted <- decodeInputRow row
  fields <- Separate.unpack groups
  case fields of
    [name,semantic,n,body] -> do
      count <- generationCount n
      Right (VerifiedPair co ci admitted (CachedRows name semantic count body) (Work 0 0) (Work 0 0))
    _ -> Left "invalid generation report basis"

-- A plan reserves all known specification names without reading later
-- sources. A locked operation captures the full inputs of this step.
data StoreScope = StoreScope GenerationStore ([String] -> GenerationStore)

classifyLookup parse result = case result of
  Left failure -> Damaged (OutputFailure failure)
  Right (Left problem) -> Damaged (Corrupt problem)
  Right (Right Nothing) -> Miss ChangedGeneration
  Right (Right (Just value)) -> case parse value of
    Left message -> Damaged (Corrupt message)
    Right admitted -> Hit admitted

candidateInputs plan spec file =
  append (file : snapshotFiles plan) (append (map snd (Crate.specSources spec)) (specDependencies spec))

makeGenerationStore authority guard plan inputs =
  let lookupCandidate rules local@(LocalInputs spec file _ prefix _ _ _ _) = do
        let directory = Query.cachePath (specCache spec)
            known = candidateInputs plan spec file
        result <- AP.attempt (generationCandidate guard known authority prefix directory (localKey rules local))
        ioReturn (classifyLookup (\(pin,text,targets) -> decodeHint pin text targets) result)
      verify (LockedStore _ prefix q) expected@(ExpectedInputs rules local _ _) (GenerationPin pin) = do
        result <- AP.attempt (verifyGeneration guard inputs authority prefix q (localKey rules local) (expectedFields expected) pin)
        ioReturn (classifyLookup decodePair result)
      restore (LockedStore _ prefix q) (VerifiedPair co ci _ _ _ _) report = do
        result <- AP.attempt (restoreGeneration guard inputs authority prefix q ci co report)
        ioReturn (case result of
          Left e -> Left (OutputFailure e)
          Right ((a,b),(c,d)) -> Right (Work a b,Work c d))
      publish (LockedStore _ prefix q) (CheckedPublication expected@(ExpectedInputs rules local choice deps) object basis report graph) =
        case encodeBasis basis of
          Left message -> ioReturn (Left (OutputFailure message))
          Right groups -> do
            let sealed = SealedGeneration (localKey rules local) (expectedFields expected) (encodeHint choice deps) object groups graph report
            result <- publishCheckedGeneration guard inputs authority prefix q (currentSnapshot guard plan expected) sealed
            ioReturn (case result of Left e -> Left (OutputFailure e); Right pin -> Right (GenerationPin pin))
   in GenerationStore lookupCandidate verify restore publish (\_ _ _ -> ioReturn ())

-- Discovery selects a trusted directory, never a generation. Defer
-- construction until the caller has computed all protected outputs.
withGenerationScope authority guard plan use = do
  let scope = makeGenerationStore authority guard plan
      generationStore :: IO (Lookup GenerationStore)
      generationStore = do
        windows <- guardWindows guard
        ioReturn (case outputParts windows (authorityRoot authority) of
          Left e -> Damaged (OutputFailure e)
          Right _ -> Hit (scope (snapshotFiles plan)))
  selected <- generationStore
  case selected of
    Hit store -> use (StoreScope store scope)
    Damaged (OutputFailure message) -> ioReturn (Left message)
    _ -> ioReturn (Left "invalid checked generation store")

publishGeneration :: LockedStore -> CheckedPublication -> IO (Either StorageError GenerationPin)
publishGeneration locked@(LockedStore (GenerationStore _ _ _ commit _) _ _) = commit locked

-- Finish every fallible operation here. The sole continuation is a total
-- projection to an immutable receipt; even a failed report is never a Hit.
withGeneration :: forall a. LockedStore -> ExpectedInputs -> GenerationPin -> (VerifiedPair -> IO a) -> IO (Lookup a)
withGeneration locked@(LockedStore (GenerationStore _ verify restore _ _) prefix _) expected pin use = do
  checked <- verify locked expected pin
  case checked of
    Miss reason -> ioReturn (Miss reason)
    Damaged err -> ioReturn (Damaged err)
    Hit pair@(VerifiedPair object metadata row@(DependencyInput identity semantic _ path _ _ _) basis _ _) ->
      case replayReport identity semantic basis of
        Left message -> ioReturn (Damaged (Corrupt message))
        Right (text, _) ->
          if not (eqString path (prefix ++ ".mlfci"))
            then ioReturn (Damaged (Corrupt "generation receipt path mismatch"))
            else do
              written <- restore locked pair text
              case written of
                Left err -> ioReturn (Damaged err)
                Right (retained, restored) -> do
                  result <- use (VerifiedPair object metadata row basis retained restored)
                  ioReturn (Hit result)

-- Count actual admissions, including a failed admission. The process
-- supervisor clock is in milliseconds, whereas Work records microseconds.

timedAdmission :: IntArray -> IO (Either String Artifact.CrateInterface) -> IO (Either String Artifact.CrateInterface)
timedAdmission meter action = do
  start <- Host.phaseClock
  result <- action
  stop <- Host.phaseClock
  count <- readIntArray meter 0
  total <- readIntArray meter 1
  writeIntArray meter 0 (count + 1)
  writeIntArray meter 1 (total + (stop - start) * 1000)
  ioReturn result

admissionWork meter = do
  count <- readIntArray meter 0
  total <- readIntArray meter 1
  ioReturn (Work count total)

-- Retain only immutable evidence from *this* successful plan. A body or
-- spec edit can require rebinding even if the public fingerprint survived.
data CheckedPlan = CheckedPlan CompilationSession Admissions (Map String DependencyInput) [String]

data PlanSnapshot = NoPlan | PlanSnapshot String String String [String]

snapshotFiles NoPlan = []
snapshotFiles (PlanSnapshot name _ _ specs) = name : specs

samePlan NoPlan = ioReturn True
samePlan (PlanSnapshot name path digest _) = do
  current <- observedPath name
  input <- Crate.observedText name
  ioReturn
    ( case (current, input) of
        (Right now, Right (_, hash)) -> eqString now path && eqString hash digest
        _ -> False
    )

rowPath (DependencyInput _ _ _ path _ _ _) = path

rowEdges (DependencyInput _ _ _ _ _ _ edges) = edges

sameRow (DependencyInput name semantic full path size digest edges) (DependencyInput n s f p bytes hash children) =
  let equalEdge (a, b, c) (x, y, z) = eqString a x && eqString b y && eqString c z
   in eqString name n && eqString semantic s && eqString full f && eqString path p && size == bytes && eqString digest hash && eqList equalEdge edges children

sameDependencies left right = case (dependencyFields left, dependencyFields right) of
  ((a, b), (x, y)) -> eqString a x && eqString b y

dependencyFiles path = [path, Artifact.objectPath path]

dependencyPaths (DependencyInputs origin _ rows) =
  append (case origin of InstalledBuiltin path _ _ -> [path]; _ -> []) (concatMap (compose dependencyFiles rowPath) rows)

-- Each path resolves again and every file is read, even for a retained
-- predecessor. No timestamp, serialized digest or graph-wide success bit
-- can replace this check.
sameInputFile name expected size digest = do
  current <- observedPath name
  case current of
    Right path ->
      if eqString path expected
        then do
          raw <- Storage.readRaw path
          case raw of
            Right bytes -> do
              n <- lengthByteArray bytes
              hash <- byteArrayDigest bytes
              ioReturn (size == n && eqString digest hash)
            Left _ -> ioReturn False
        else ioReturn False
    Left _ -> ioReturn False

-- Reconstruct loadGraphContractRows' postorder from today's roots and
-- resolved edges. Shared children finish once. Never start a walk at a
-- candidate-only row or let a duplicate disappear into the lookup table.
data ClosureVisit = EnterPath String | FinishPath String

orderedClosure :: [String] -> [String] -> [[String]] -> Bool
orderedClosure roots paths children =
  let graph = M.fromList compareString (zip paths children)
      visit active seen remaining pending = case pending of
        [] -> null remaining
        EnterPath path : rest ->
          if Set.member compareString path active
            then False
            else
              if Set.member compareString path seen
                then visit active seen remaining rest
                else case M.lookup compareString path graph of
                  Nothing -> False
                  Just edges ->
                    let entered = Set.insert compareString path active
                     in seq entered (visit entered seen remaining (append (map EnterPath edges) (FinishPath path : rest)))
        FinishPath path : rest -> case remaining of
          [] -> False
          next : after ->
            let outside = Set.delete compareString path active
                finished = Set.insert compareString path seen
             in eqString path next && seq outside (seq finished (visit outside finished after rest))
   in M.size graph == length paths && visit Set.empty Set.empty paths (map EnterPath roots)

checkGraphSnapshot :: Maybe GenerationInputs -> CrateSpec -> SourceChoice -> DependencyInputs -> IO Bool
checkGraphSnapshot targets spec (SourceChoice needs _ _) (DependencyInputs origin direct rows) = do
  let byName = M.fromList compareString (map (\(DependencyInput name semantic _ path _ _ _) -> (name, (path, semantic))) rows)
      bound (name, path) = case M.lookup compareString name byName of
        Nothing -> False
        Just (actual, _) -> eqString path actual
      paths = map snd direct
      readRow (DependencyInput _ _ _ path size hash _) = sameInputFile path path size hash
      children row = sequenceEither (map (edgeProvider byName) (rowEdges row))
      matches ordered = case (needs, origin, paths) of
        (False, NoBuiltin, _) -> eqList eqString ordered paths
        (True, ProvidedBuiltin, first : _) -> eqList eqString (nubBy eqString (first : ordered)) paths
        (True, InstalledBuiltin _ _ _, first : _) -> eqList eqString (nubBy eqString (first : ordered)) paths
        _ -> False
      -- Implicit installation follows the original roots in the load
      -- order, although it is prepended to the direct dependencies.
      starts ordered = case (origin, paths) of
        (InstalledBuiltin _ _ _, first : _) -> snoc ordered first
        _ -> ordered
      complete ordered resolved =
        matches ordered && all bound direct && M.size byName == length rows
          && orderedClosure (starts ordered) (map rowPath rows) resolved
      protect names = case targets of
        Nothing -> ioReturn ()
        Just inputs -> protectGenerationInputs inputs names
      verifyBuiltin = case (origin, paths) of
        (InstalledBuiltin object size hash, first : _) -> do
          let ci = Crate.specPrelude spec ++ ".mlfci"
              co = Crate.specPrelude spec ++ ".mlfco"
          protect [ci, co]
          valid <- sameInputFile co object size hash
          path <- observedPath ci
          ioReturn (case path of Right file -> valid && eqString file first; Left _ -> False)
        _ -> ioReturn True
      verifyEdges parents = do
        edges <- mapM (checkObservedEdge byName) (concatMap rowEdges parents)
        ioReturn (case sequenceEither edges of Left _ -> False; Right _ -> True)
      -- A hint describes yesterday's edges. Check every parent in this
      -- layer before even probing the names of its unvisited children.
      walk remaining layer = case layer of
        [] -> ioReturn (M.null remaining)
        _ -> do
          let entries = mapMaybe (\path -> M.lookup compareString path remaining) layer
              parents = map fst entries
          present <- mapM readRow parents
          if length entries /= length layer || not (all id present)
            then ioReturn False
            else do
              -- An unchanged parent can name a retargeted symlink.
              -- Check its live spelling before probing any old target.
              let edgePaths = uniquePaths (map Artifact.dependencyPath (concatMap rowEdges parents))
              protect edgePaths
              valid <- verifyEdges parents
              if not valid
                then ioReturn False
                else do
                  let rest = L.foldlStrict (\m path -> M.delete compareString path m) remaining layer
                      next = uniquePaths (filter (\path -> M.member compareString path rest) (concatMap snd entries))
                      extra = filter (\path -> not (elem eqString path edgePaths)) (concatMap dependencyFiles next)
                  protect extra
                  walk rest next
      verifyFiles ordered resolved = do
        builtin <- verifyBuiltin
        if not builtin
          then ioReturn False
          else case targets of
            -- P/Q already cover the complete set. Re-read all files and
            -- edges without retaining any pre-lock observations.
            Nothing -> do
              edges <- verifyEdges rows
              present <- mapM readRow rows
              ioReturn (edges && all id present)
            Just _ -> do
              let roots = uniquePaths (starts ordered)
                  graph = M.fromList compareString (zip (map rowPath rows) (zip rows resolved))
              protect (concatMap dependencyFiles roots)
              walk graph roots
  -- Resolve only the declared roots before checking the complete ordered
  -- closure. Never open spare candidate rows or follow their edges.
  roots <- mapM observedPath (specDependencies spec)
  case (sequenceEither roots, sequenceEither (map children rows)) of
    (Right ordered, Right resolved) -> if complete ordered resolved then verifyFiles ordered resolved else ioReturn False
    _ -> ioReturn False

-- The admitted export boundary is reusable only with the exact same
-- complete predecessor graph. Unknown non-leaves require the ordinary
-- graph reader (including export checks). A separate explicit builtin
-- or other external leaf still needs full interface admission.
resolveGraph targets meter (CheckedPlan _ prior@(Admissions previous) verified red) spec choice saved@(DependencyInputs _ _ rows) = do
  let changed row =
        elem eqString (rowPath row) red
          || case M.lookup compareString (rowPath row) verified of
            Just old -> not (sameRow row old)
            Nothing -> False
      unknown = filter (\row -> not (M.member compareString (rowPath row) verified)) rows
      complete = do
        observed <- observeGraphUsing (timedAdmission meter) prior spec choice
        ioReturn
          ( case observed of
              Right (current, next) -> if sameDependencies current saved then Just next else Nothing
              Left _ -> Nothing
          )
  if any changed rows
    then ioReturn Nothing
    else do
      valid <- checkGraphSnapshot (Just targets) spec choice saved
      if not valid
        then ioReturn Nothing
        else
          if any (\row -> not (null (rowEdges row))) unknown
            then complete
            else do
              slot <- stToIO (newSTArray 1 previous)
              admitted <- Artifact.loadGraphContractRows Nothing (readAdmission (timedAdmission meter) slot) [] [] (map rowPath unknown)
              current <- stToIO (readSTArray slot 0)
              let matches row = case M.lookup compareString (rowPath row) current of
                    Just (Admission _ _ actual) -> sameRow row actual
                    Nothing -> False
              ioReturn
                ( case admitted of
                    Right _ -> if all matches unknown then Just (Admissions current) else Nothing
                    Left _ -> Nothing
                )

-- The physical plan is protected from aliases, not folded into a crate's
-- identity. Independent steps can be reordered without changing any key.
currentSnapshot guard plan (ExpectedInputs _ before@(LocalInputs spec file _ prefix _ _ _ _) choice deps) = do
  stable <- samePlan plan
  observed <- observeLocalGuarded guard file prefix
  case observed of
    Left _ -> ioReturn False
    Right after ->
      if stable && eqString (localFields before) (localFields after)
        then checkGraphSnapshot Nothing spec choice deps
        else ioReturn False

-- Left is always terminal, including release/close and publication errors.
-- Only a successful lock bracket can return a retryable observation.
data StepResult a = StepDone a | StepInputsChanged String | StepOrdinary

-- The installer and both checks under P/Q have to agree on the same
-- pair. If that proof is lost during preparation, never seal this step.
snapshotChanged receipt message = case receipt of
  Nothing -> StepInputsChanged message
  Just _ -> StepOrdinary

withSnapshotLocks ::
  forall a.
  OutputGuard ->
  StoreScope ->
  PlanSnapshot ->
  Step ->
  ExpectedInputs ->
  Maybe Crate.BuiltinInstallReceipt ->
  (LockedStore -> IO (Either String (StepResult a))) ->
  IO (Either String (StepResult a))
withSnapshotLocks guard (StoreScope _ scoped) plan (Step file output) expected@(ExpectedInputs _ (LocalInputs spec _ _ prefix _ _ _ _) _ deps) receipt use = do
  let directory = Query.cachePath (specCache spec)
      inputs = append (file : snapshotFiles plan) (append (map snd (Crate.specSources spec)) (dependencyPaths deps))
  created <- Host.mkdirNative [directory]
  if not created
    then ioReturn (Left "cannot create query graph cache directory")
    else
      withOutputLock
        guard
        output
        inputs
        ( \target ->
            if not (eqString target prefix)
              then ioReturn (Right (snapshotChanged receipt "crate output parent changed"))
              else
                withGraphLock
                  guard
                  directory
                  inputs
                  prefix
                  ( \parent -> do
                      current <- currentSnapshot guard plan expected
                      if current then use (LockedStore (scoped inputs) prefix parent) else ioReturn (Right (snapshotChanged receipt "checked inputs changed while waiting for publication"))
                  )
        )

-- Only this projection survives the bracket. A corrupt or stale generation
-- returns to the caller *after* both locks have been released.
tryCheckedReuse guard store@(StoreScope (GenerationStore resolve _ _ _ notify) _) plan rules meter state@(CheckedPlan session _ verified red) step local@(LocalInputs spec _ _ prefix _ _ _ _) = do
  candidate <- resolve rules local
  let fallback reason = do
        work <- admissionWork meter
        notify prefix reason (RunCosts (Just work) Nothing Nothing Nothing Nothing Nothing)
        ioReturn (Right (StepDone Nothing))
      failed err = case err of
        OutputFailure message -> ioReturn (Left message)
        Corrupt message -> fallback ("Damaged " ++ message)
  case candidate of
    Miss NotSupported -> fallback "NotSupported"
    Miss _ -> fallback "Miss"
    Damaged err -> failed err
    Hit (Candidate pin choice deps targets) -> do
      observed <- AP.attempt (resolveGraph targets meter state spec choice deps)
      case observed of
        Left message -> failed (OutputFailure message)
        Right Nothing -> fallback "ChangedInputs"
        Right (Just admitted) -> do
          let expected = ExpectedInputs rules local choice deps
          decision <-
            withSnapshotLocks
              guard
              store
              plan
              step
              expected
              Nothing
              ( \locked ->
                  ioBind (withGeneration locked expected pin verifiedReceipt) (\result -> ioReturn (Right (StepDone result)))
              )
          case decision of
            Left message -> ioReturn (Left message)
            Right StepOrdinary -> ioReturn (Right StepOrdinary)
            Right (StepInputsChanged message) -> ioReturn (Right (StepInputsChanged message))
            Right (StepDone (Miss _)) -> fallback "Miss"
            Right (StepDone (Damaged err)) -> failed err
            Right (StepDone (Hit (row, retained, restored))) -> do
              work <- admissionWork meter
              let skipped = Just (Work 0 0)
                  receipts = M.insert compareString (rowPath row) row verified
              notify prefix "Hit" (RunCosts (Just work) skipped skipped skipped (Just retained) (Just restored))
              ioReturn (Right (StepDone (Just (CheckedPlan session admitted receipts red))))

verifiedReceipt (VerifiedPair _ _ row _ retained restored) = ioReturn (row, retained, restored)

-- A newly parsed source must be byte-for-byte the source we observed.
-- Reopening a source after checking, without this comparison, can sign
-- the wrong inputs when a writer does A -> B -> A.
sameStamps inputs stamps =
  let stamp (Crate.SourceInput value _ _) = value
      equal (Crate.SourceStamp name path actual hash) (Crate.SourceStamp n p a h) =
        eqString name n && eqString path p && eqString actual a && eqString hash h
   in eqList equal (map stamp inputs) stamps

-- Explicit interfaces are complete inputs by themselves. For an implicit
-- installation, feed the lock holder's canonical metadata path to the
-- graph loader. The original spelling stays in the raw spec observation.
checkedPrelude install slot load spec sources rows =
  let supplied path = do
        loaded <- Crate.loadWithBuiltin load spec path
        ioReturn (mapEither (\pair -> StepDone (pair, Nothing)) loaded)
   in if not (Crate.needsBuiltin (Crate.specMode spec) sources)
        then ioReturn (Right (StepDone ((spec, rows), Nothing)))
        else case Crate.builtinProvider fst rows of
          Just (path, _) -> supplied path
          Nothing -> do
            installed <- install (Crate.specPrelude spec)
            case installed of
              Left message -> ioReturn (Left message)
              Right Nothing -> ioReturn (Right StepOrdinary)
              Right receipt@(Just (Crate.BuiltinInstallReceipt path size digest _ _ _)) -> do
                loaded <- Crate.loadWithBuiltin load spec path
                snapshot <- stToIO (readSTArray slot 0)
                ioReturn
                  ( Right
                      ( case (loaded, M.lookup compareString path snapshot) of
                          (Right pair, Just (Admission _ _ (DependencyInput _ _ _ file n hash _))) ->
                            if eqString path file && size == n && eqString digest hash then StepDone (pair, receipt) else StepOrdinary
                          _ -> StepOrdinary
                      )
                  )

-- Require the row actually admitted for compilation and the subsequent
-- physical observation to match the installer. currentSnapshot repeats
-- the same path, length and digest comparisons under both locks.
acceptedBuiltin receipt (DependencyInputs origin direct closure) =
  case (receipt, origin, direct) of
    (Nothing, NoBuiltin, _) -> True
    (Nothing, ProvidedBuiltin, _) -> True
    (Just (Crate.BuiltinInstallReceipt ci ni hi co no ho), InstalledBuiltin object size digest, (_, first) : _) ->
      eqString object co
        && size
        == no
        && eqString digest ho
        && eqString first ci
        && case find (\row -> eqString ci (rowPath row)) closure of
          Just (DependencyInput _ _ _ _ n hash _) ->
            n == ni && eqString hash hi
          Nothing -> False
    _ -> False

-- This is the sole producer of CheckedPublication. Use the actual checked
-- snapshot (including the provider chosen by the compiler's installer).
-- No install, recursive preparation or dependency load runs inside P/Q.
compileCheckedRed guard store@(StoreScope (GenerationStore _ _ _ _ notify) _) plan rules@(ObservationRules compiler _ _ _) meter (CheckedPlan session (Admissions previous) verified red) install step local@(LocalInputs spec _ _ prefix _ _ _ inputs) = do
  slot <- stToIO (newSTArray 1 previous)
  let load done = Artifact.loadGraphContractRows Nothing (readAdmission (timedAdmission meter) slot) [] done
      maker = case session of
        FreshSession -> Artifact.makeOpenObject
        RetainedSession _ _ _ receipts -> makeRetainedObject receipts
      commit expected receipt locked updated rows prepared =
        checkCrateGroups
          maker
          QueryGraph.beginMemory
          compiler
          False
          updated
          rows
          prepared
          ( \object report graph _ _ -> do
              let identity = specIdentity updated
                  semantic = Artifact.semanticFingerprint (Artifact.objectInterface object)
                  basis = reportBasis identity semantic report
                  publication = CheckedPublication expected object basis (Query.reportJSON identity semantic report) graph
              stable <- currentSnapshot guard plan expected
              if not stable
                then ioReturn (Right (snapshotChanged receipt "checked inputs changed during compilation"))
                else do
                  result <- publishGeneration locked publication
                  ioReturn
                    ( case result of
                        Left (Corrupt message) -> Left message
                        Left (OutputFailure message) -> Left message
                        Right _ -> Right (StepDone ())
                    )
          )
  loaded <- Crate.loadDecodedSpec True (load []) spec
  case loaded of
    Left message -> ioReturn (Left message)
    Right (_, _, _, Nothing) -> ioReturn (Right StepOrdinary)
    Right (parsed, sources, interfaces, Just stamps) ->
      if not (sameStamps inputs stamps)
        then ioReturn (Right (StepInputsChanged "checked sources changed during preparation"))
        else do
          dependencies <- checkedPrelude install slot (load interfaces) parsed sources interfaces
          case dependencies of
            Left message -> ioReturn (Left message)
            Right StepOrdinary -> ioReturn (Right StepOrdinary)
            Right (StepInputsChanged message) -> ioReturn (Right (StepInputsChanged message))
            Right (StepDone ((packageSpec, rows), receipt)) ->
              case do
                choice <- sourceChoice spec sources
                updated <- Crate.bindSourceEntry packageSpec sources
                prepared <- Crate.prepareFileCrate preparedFileCrate updated (Artifact.contractInterfaces rows) sources
                Right (updated, choice, prepared) of
                Left message -> ioReturn (Left message)
                Right (updated, choice, prepared) -> do
                  snapshot <- stToIO (readSTArray slot 0)
                  observed <- observeGraphUsing (timedAdmission meter) (Admissions snapshot) spec choice
                  case observed of
                    Left _ -> ioReturn (Right StepOrdinary)
                    Right (deps@(DependencyInputs _ direct closure), next) -> do
                      let matches row = case M.lookup compareString (rowPath row) snapshot of
                            Just (Admission _ _ original) -> sameRow row original
                            Nothing -> False
                          expected = ExpectedInputs rules local choice deps
                      if not (acceptedBuiltin receipt deps && eqList eqString (map snd direct) (specDependencies updated) && eqList eqString (map rowPath closure) (map fst rows) && all matches closure)
                        then ioReturn (Right (snapshotChanged receipt "checked dependencies changed during preparation"))
                        else do
                          result <- withSnapshotLocks guard store plan step expected receipt (\locked -> commit expected receipt locked updated rows prepared)
                          case result of
                            Left message -> ioReturn (Left (displayCrateError updated rows sources prepared message))
                            Right StepOrdinary -> ioReturn (Right StepOrdinary)
                            Right (StepInputsChanged message) -> ioReturn (Right (StepInputsChanged message))
                            Right (StepDone ()) -> do
                              work <- admissionWork meter
                              notify prefix "NeedRed" (RunCosts (Just work) Nothing Nothing Nothing Nothing Nothing)
                              ioReturn (Right (StepDone (CheckedPlan session next verified ((prefix ++ ".mlfci") : red))))

-- A preflight miss defers just this step to the ordinary reader. It
-- owns source error precedence, directory creation and the same guard.
ordinaryStep guard (StoreScope (GenerationStore _ _ _ _ notify) _) snapshot install (CheckedPlan session prior verified red) step@(Step _ prefix) = do
  stable <- samePlan snapshot
  if not stable
    then ioReturn (Left "crate plan changed during compilation")
    else do
      result <- requireProduct (compileStep guard CheckOnly Incremental session False install step)
      case result of
        Left message -> ioReturn (Left message)
        Right compiled -> do
          path <- canonicalPath (prefix ++ ".mlfci")
          next <- recordCompiled False session path compiled
          notify prefix "NeedRed" (RunCosts Nothing Nothing Nothing Nothing Nothing Nothing)
          ioReturn (Right (CheckedPlan next prior verified (path : red)))

checkedEntries guard store snapshot rules installers state entries =
  checkedAttempt guard store snapshot rules installers state entries True

checkedAttempt guard store snapshot rules installers@(install, checked) state entries retry = case entries of
  [] -> ioReturn (Right ())
  step@(Step file prefix) : rest -> do
    local <- observeLocalGuarded guard file prefix
    next <- case local of
      Left _ -> ioReturn (Right StepOrdinary)
      -- Preserve the ordinary reader's source-error precedence. Never
      -- submit a NUL-bearing cache or Prelude path to a storage probe.
      Right observed@(LocalInputs spec _ _ _ _ _ _ _) ->
        if Host.hasNul (Query.cachePath (specCache spec)) 0 || Host.hasNul (Crate.specPrelude spec) 0
          then ioReturn (Right StepOrdinary)
          else do
            meter <- newIntArray 2 0
            result <- tryCheckedReuse guard store snapshot rules meter state step observed
            case result of
              Left message -> ioReturn (Left message)
              Right StepOrdinary -> ioReturn (Right StepOrdinary)
              Right (StepInputsChanged message) -> ioReturn (Right (StepInputsChanged message))
              Right (StepDone (Just reused)) -> ioReturn (Right (StepDone reused))
              Right (StepDone Nothing) -> compileCheckedRed guard store snapshot rules meter state checked step observed
    let advance current = checkedEntries guard store snapshot rules installers current rest
    case next of
      Left message -> ioReturn (Left message)
      Right (StepDone current) -> advance current
      Right StepOrdinary -> do
        ordinary <- ordinaryStep guard store snapshot install state step
        case ordinary of
          Left message -> ioReturn (Left message)
          Right current -> advance current
      Right (StepInputsChanged message) ->
        if retry
          then checkedAttempt guard store snapshot rules installers state entries False
          else ioReturn (Left message)

checkedSteps plan root = case plan of
  Nothing -> ioReturn (Right (NoPlan, [root]))
  Just name -> do
    contents <- readPlanText name
    case contents of
      Left message -> ioReturn (Left message)
      Right text -> do
        path <- canonicalPath name
        digest <- Query.sourceInputHash text
        ioReturn (mapEither (\entries -> (PlanSnapshot name path digest (map (\(Step f _) -> f) (snoc entries root)), snoc entries root)) (planEntries text))

-- Nothing returns the command to the caller's ordinary installation
-- policy. Once selected, even a one-step fallback uses the internal
-- installer. No arbitrary callback can be bypassed by a cache hit.
tryCheckedCommand ::
  String ->
  IncrementalMode ->
  Bool ->
  Maybe String ->
  String ->
  String ->
  IO (Maybe (Either String ()))
tryCheckedCommand builtin = selectCheckedCommand builtin Nothing

-- No callback, witness, mutable buffer or receipt crosses this boundary.
-- Only the two opened octet sequences and the source identity can affect
-- installation, and all three participate in the observation key.
tryCheckedCommandWithImages ::
  String ->
  (String, String) ->
  (String, String) ->
  IncrementalMode ->
  Bool ->
  Maybe String ->
  String ->
  String ->
  IO (Maybe (Either String ()))
tryCheckedCommandWithImages builtin ci co = selectCheckedCommand builtin (Just (ci, co))

-- Admit both bounded encodings before either can be written. The object
-- decoder requires sameAdmittedInterface and the object fingerprint.
-- prepareObject reconstructs the witness and runs checkCompilerPrelude.
-- No decode or re-encoding is needed for a managed hit.
admitCheckedImages builtin ci co = do
  decoded <- Artifact.decodeInterfaceBytes ci
  case decoded of
    Left message -> ioReturn (Left message)
    Right iface -> do
      body <- Storage.decode 4 co
      ioReturn
        ( do
            graph <- body
            object <- Artifact.decodeBinaryObject iface graph
            _ <- Builtin.prepareObject builtin object
            Right iface
        )

checkedInstallers builtin images = case images of
  Nothing -> ioReturn (Right ("checked/ordinary-prelude-v2", (Crate.ensureBuiltin, Crate.installCheckedPrelude)))
  Just (metadata, object) -> do
    first <- Literal.openCompilerImage metadata
    second <- Literal.openCompilerImage object
    case (first, second) of
      (Right ci, Right co) -> do
        ni <- lengthByteArray ci
        no <- lengthByteArray co
        hi <- byteArrayDigest ci
        ho <- byteArrayDigest co
        -- Cache only the admission of the two private, immutable images
        -- for this command. A partial pair can require both installers.
        -- File observations and lock-protected receipts are never cached.
        slot <- stToIO (newSTArray 1 Nothing)
        let configuration = "checked/compiler-prelude-v2:" ++ showInt ni ++ ":" ++ hi ++ ":" ++ showInt no ++ ":" ++ ho
            admit = do
              saved <- stToIO (readSTArray slot 0)
              case saved of
                Just iface -> ioReturn (Right iface)
                Nothing -> do
                  checked <- admitCheckedImages builtin ci co
                  case checked of
                    Left message -> ioReturn (Left message)
                    Right iface -> do
                      stToIO (writeSTArray slot 0 (Just iface))
                      ioReturn (Right iface)
            repair prefix = do
              checked <- admit
              case checked of
                Left message -> ioReturn (Left message)
                Right iface -> Crate.ensureBuiltinMatching iface prefix (Right (ci, co))
            install prefix = do
              checked <- admit
              case checked of
                Left message -> ioReturn (Left message)
                Right _ -> Crate.installCheckedImages ci co prefix
        ioReturn
          ( do
              ensure (Query.validSourceContextDigest hi && Query.validSourceContextDigest ho) "invalid compiler Prelude digest"
              Right (configuration, (repair, install))
          )
      (Left message, _) -> ioReturn (Left message)
      (_, Left message) -> ioReturn (Left message)

selectCheckedCommand builtin images mode verify plan file prefix =
  if isNonIncremental mode || verify
    then ioReturn Nothing
    else do
      selected <- discoverAuthority
      case selected of
        Nothing -> ioReturn Nothing
        Just authority -> do
          policy <- reusePolicy mode verify
          case policy of
            Ordinary -> ioReturn Nothing
            TryGeneration -> ioBind (selectedSteps authority) (\value -> ioReturn (Just value))
  where
    selectedSteps authority = do
      decoded <- checkedSteps plan (Step file prefix)
      case decoded of
        Left message -> ioReturn (Left message)
        Right (snapshot, steps) ->
          prepareOutputs
            mode
            (map (\(Step _ output) -> output) steps)
            []
            ( \guard -> do
                session <- newRetainedSessionFor (snapshotFiles snapshot)
                selected <- checkedInstallers builtin images
                case selected of
                  Left message -> ioReturn (Left message)
                  Right (configuration, installers) -> do
                    rules <- observationRules session builtin configuration
                    case rules of
                      Left message -> ioReturn (Left message)
                      Right inputs -> withGenerationScope authority guard snapshot (\store -> checkedEntries guard store snapshot inputs installers (CheckedPlan session emptyAdmissions M.empty []) steps)
            )

-- Only paths cross a step boundary. A plan is decoded once before any
-- checked writer runs, including when the root emits native code.
-- All public locks, checked destinations and post-compile writers are
-- known up front. Private lock names become known as specs are loaded.
-- Keep only their names, never a handle or a snapshot of file identity.
data OutputGuard = OutputGuard (Maybe Bool) [String] [String] [String] (Maybe (STArray IOWorld [String]))

noOutputs = OutputGuard Nothing [] [] [] Nothing

-- The executable's platform is constant across a plan. Standalone
-- helpers without a prepared plan retain the original query.
guardWindows (OutputGuard platform _ _ _ _) = case platform of
  Just windows -> ioReturn windows
  Nothing -> outputWindows

resolvedQs :: Maybe (STArray IOWorld [String]) -> IO [String]
resolvedQs Nothing = ioReturn []
resolvedQs (Just slot) = stToIO (readSTArray slot 0)

rememberQ :: Maybe (STArray IOWorld [String]) -> String -> IO ()
rememberQ Nothing _ = ioReturn ()
rememberQ (Just slot) path = do
  paths <- stToIO (readSTArray slot 0)
  if elem eqString path paths then ioReturn () else stToIO (writeSTArray slot 0 (path : paths))

compileForEmit ::
  IncrementalMode ->
  CompilationSession ->
  Bool ->
  (String -> IO (Either String String)) ->
  Maybe String ->
  String ->
  String ->
  [String] ->
  IO (Either String (CompilationSession, CompiledCrate))
compileForEmit mode session verify install plan file prefix outputs = do
  active <- case plan of
    Nothing -> prepareOutputs mode [prefix] outputs (\guard -> ioReturn (Right (session, guard)))
    Just path -> loadPlanWithPolicy ForEmit mode True verify install path [prefix] outputs
  case active of
    Left message -> ioReturn (Left message)
    Right (current, guard) -> do
      result <- requireProduct (compileStep guard ForEmit mode current verify install (Step file prefix))
      case result of
        Left message -> ioReturn (Left message)
        Right compiled -> do
          -- P now exists. Follow aliases again before giving *any* output
          -- writer the checked result, including unsupported/profile paths.
          checked <- checkOutputs guard
          ioReturn (mapEither (\_ -> (current, compiled)) checked)

compileStep ::
  OutputGuard ->
  StepPolicy ->
  IncrementalMode ->
  CompilationSession ->
  Bool ->
  (String -> IO (Either String String)) ->
  Step ->
  IO (Either String (StepProduct CompiledCrate))
compileStep guard policy mode session = case session of
  FreshSession -> compileSpecFileRetainedForWithMode guard policy mode [] Artifact.makeOpenObject Nothing
  RetainedSession plans inputs _ receipts -> compileSpecFileRetainedForWithMode guard policy mode plans (makeRetainedObject receipts) (Just inputs)

runCheckedFile ::
  IncrementalMode ->
  Bool ->
  (String -> IO (Either String String)) ->
  String ->
  String ->
  IO (Either String ())
runCheckedFile mode verifyAll install file prefix = do
  result <- compileStep noOutputs CheckOnly mode freshSession verifyAll install (Step file prefix)
  ioReturn (mapEither (\_ -> ()) result)

runCheckedPlan ::
  IncrementalMode ->
  Bool ->
  (String -> IO (Either String String)) ->
  String ->
  String ->
  String ->
  IO (Either String ())
runCheckedPlan mode verifyAll install plan file prefix = do
  loaded <- loadPlanWithPolicy CheckOnly mode False verifyAll install plan [prefix] []
  case loaded of
    Left message -> ioReturn (Left message)
    Right (session, guard) -> do
      result <- compileStep guard CheckOnly mode session verifyAll install (Step file prefix)
      ioReturn (mapEither (\_ -> ()) result)

-- This opt-in command never imports a caller's retained session or exposes
-- its publication table. Each step keeps the current graph checks and can
-- use only exact images of previous successful steps and the selected
-- plan's installed inputs. Version 1 also accepts legacy imports.
runCheckedArtifacts :: Bool -> (() -> Maybe Builtin.PreparedPrelude) -> (String -> IO (Either String String)) -> Maybe String -> String -> String -> IO (Either String ())
runCheckedArtifacts = runArtifactSteps (\_ -> ioReturn ()) PairsOnly

runCheckedModules = runModuleSteps Nothing Nothing (\_ -> ioReturn ()) (\_ -> ioReturn ())

-- Bind the caller's complete PLAN-2 and the root parser inputs, in order.
-- The paths in the raw spec include the selected staging locations.
moduleRequestDigest :: String -> String -> [(String,String,String,String)] -> IO String
moduleRequestDigest plan spec rows =
  let encode (name,path,syntax,digest) = Separate.pack [name,path,syntax,digest]
   in Query.sourceInputHash (Separate.pack ["MLF-MODULE-REQUEST-1",plan,spec,Separate.pack (map encode rows)])

-- A later exact restore can leave both artifacts unchanged but replace
-- the report. Capture its text inside the transaction. Return the pins
-- only once the final step and both lock releases have succeeded.
runCheckedModulesWithPins = runCheckedWithFresh Nothing

runCheckedWithFresh handoff deliver mode verify witness install plan file prefix = do
  saved <- stToIO (newSTArray 1 "")
  request <- stToIO (newSTArray 1 "")
  let remember text = stToIO (writeSTArray saved 0 text)
      complete bytes = do
        iface <- byteArrayDigest bytes
        digest <- stToIO (readSTArray request 0)
        let pin = iface ++ ("\n" ++ digest)
        if isNonIncremental mode then deliver pin else do
          text <- stToIO (readSTArray saved 0)
          report <- ioBind (byteArrayFromString text) byteArrayDigest
          deliver (pin ++ ("\n" ++ report))
  let capture (reader,give) =
        let save item = do
              digest <- stToIO (readSTArray request 0)
              give digest item
         in (reader,save)
  runModuleSteps (mapOptional capture handoff) (Just request) remember complete mode verify False witness install plan file prefix

runModuleSteps handoff request remember complete mode verify verifyIch witness install plan file prefix =
  if isNonIncremental mode then runArtifactSteps complete (ModulePairs file Nothing request) True witness install plan file prefix
  else do
    policy <- reusePolicy mode verify
    store <- case policy of
      Ordinary -> ioReturn Nothing
      TryGeneration -> discoverAuthority
    managed <- case store of
      Nothing -> ioReturn Nothing
      Just authority -> do
        let builtin = case witness () of
              Just context -> Builtin.inputIdentity (Builtin.preparedRaw context)
              Nothing -> Artifact.builtinCrateIdentity
        rules <- observationRules FreshSession builtin "checked-modules/2"
        ioReturn (either (const Nothing) (\r -> Just (authority,r,verifyIch)) rules)
    snapshot <- stToIO (newSTArray 1 NoPlan)
    history <- stToIO (newSTArray 1 M.empty)
    runArtifactSteps complete (ModulePairs file (Just (ModuleRun handoff managed snapshot remember history)) request) True witness install plan file prefix

runArtifactSteps complete output audit witness install plan file prefix = do
  published <- stToIO (newSTArray 1 (Publications False M.empty Nothing))
  memo <- stToIO (newSTArray 1 M.empty)
  let policy = CheckedArtifacts output audit witness published memo
  loaded <- case plan of
    Nothing -> ioReturn (Right (freshSession,noOutputs))
    Just path -> loadPlanWithPolicy policy NonIncremental False False install path [prefix] []
  case loaded of
    Left message -> ioReturn (Left message)
    Right (session,guard) -> do
      result <- compileStep guard policy NonIncremental session False install (Step file prefix)
      case result of
        Left message -> ioReturn (Left message)
        Right (HeaderOnly (Publication bytes _ _ _)) -> do
          complete bytes
          ioReturn (Right ())
        Right (Produced _) -> ioReturn (Left "missing artifact publication")

loadPlan ::
  (String -> IO (Either String String)) ->
  String ->
  IO (Either String CompilationSession)
loadPlan = loadPlanWith True False

loadPlanWith ::
  Bool ->
  Bool ->
  (String -> IO (Either String String)) ->
  String ->
  IO (Either String CompilationSession)
loadPlanWith = loadPlanWithMode Incremental

loadPlanWithMode ::
  IncrementalMode ->
  Bool ->
  Bool ->
  (String -> IO (Either String String)) ->
  String ->
  IO (Either String CompilationSession)
loadPlanWithMode mode retainObjects verifyAll install path = do
  loaded <- loadPlanWithPolicy ForEmit mode retainObjects verifyAll install path [] []
  ioReturn (mapEither fst loaded)

artifactGuard policy mode = case policy of
  CheckedArtifacts (ModulePairs _ (Just (ModuleRun _ (Just _) _ _ _)) _) _ _ _ _ -> Incremental
  _ -> mode

loadPlanWithPolicy ::
  StepPolicy ->
  IncrementalMode ->
  Bool ->
  Bool ->
  (String -> IO (Either String String)) ->
  String ->
  [String] ->
  [String] ->
  IO (Either String (CompilationSession, OutputGuard))
loadPlanWithPolicy policy mode retainObjects verifyAll install path roots outputs =
  if isNonIncremental mode && verifyAll
    then ioReturn (Left "--no-incremental cannot be combined with -Zincremental-verify-ich")
    else do
      decoded <- readPlanEntries policy path
      case decoded of
        Left message -> ioReturn (Left message)
        Right (inputs,entries) ->
          prepareOutputs
            (artifactGuard policy mode)
            (append roots (map (\(Step _ prefix) -> prefix) entries))
            outputs
            ( \guard -> do
                compiler <-
                  if isNonIncremental mode && not retainObjects
                    then ioReturn ""
                    else compilerImageDigest
                prelude <- Artifact.newPlanPrelude
                receipts <- stToIO (newSTArray 1 M.empty)
                let specs = case policy of
                      CheckedArtifacts (ModulePairs root _ _) _ _ _ _ -> root : map (\(Step file _) -> file) entries
                      _ -> []
                loaded <- loadPlanEntries guard (path : append inputs specs) policy mode retainObjects verifyAll install compiler prelude receipts M.empty M.empty entries
                ioReturn (mapEither (\session -> (session, guard)) loaded)
            )

readPlanEntries policy path = do
  contents <- readPlanText path
  case (policy,contents) of
    (CheckedArtifacts (ModulePairs _ run request) _ _ _ _,Right text) -> do
      case request of
        Just receipt -> stToIO (writeSTArray receipt 0 text)
        Nothing -> ioReturn ()
      case run of
        Just (ModuleRun _ (Just _) slot _ _) -> do
          actual <- canonicalPath path
          digest <- Query.sourceInputHash text
          stToIO (writeSTArray slot 0 (PlanSnapshot path actual digest []))
        _ -> ioReturn ()
    _ -> ioReturn ()
  let decode raw = do
        fields <- Separate.unpack raw
        case (policy,fields) of
          (CheckedArtifacts _ _ _ _ _,["MLF-CRATE-PLAN-2",files,steps]) -> do
            names <- Separate.unpack files
            inputs <- traverseEither ArtifactGraph.installed names
            entries <- planRows steps
            Right (Just inputs,entries)
          (_,["MLF-CRATE-PLAN-1",steps]) -> mapEither (\entries -> (Nothing,entries)) (planRows steps)
          _ -> Left "invalid crate plan"
  case bindEither contents decode of
    Left e -> ioReturn (Left e)
    Right (Nothing,entries) -> ioReturn (Right ([],entries))
    Right (Just inputs,entries) -> case policy of
      CheckedArtifacts output _ witness slot _ -> do
        let readInputs = case output of
              ModulePairs _ (Just (ModuleRun (Just (reader,_)) _ _ _ _)) _ -> ArtifactGraph.loadInputInterfaces reader
              _ -> ArtifactGraph.loadInterfaces
        discovery <- case AT.start W.defaultLimits 268435456 of
          Left e -> ioReturn (Left e)
          Right budget -> readInputs budget witness inputs
        let item (file,bytes,iface,dependencies,summary) = (file,Publication bytes iface dependencies summary)
            resolved = case discovery of
              Left e -> Publications True M.empty (Just e)
              Right rows -> Publications True (M.fromList compareString (map item rows)) Nothing
            location (ArtifactGraph.Installed _ file _ _ _) = file
        stToIO (writeSTArray slot 0 resolved)
        ioReturn (Right (map location inputs,entries))
      _ -> ioReturn (Left "invalid crate plan")

readPlanText path = do
  present <- fileExists path
  if not present
    then ioReturn (Left ("crate plan does not exist: " ++ path))
    else do
      contents <- readFile path
      ioReturn (Right contents)

planEntries contents = do
  fields <- Separate.unpack contents
  case fields of
    ["MLF-CRATE-PLAN-1", entries] -> planRows entries
    _ -> Left "invalid crate plan"

planRows entries = do
  rows <- Separate.unpack entries
  traverseEither
    ( \row -> do
        fields <- Separate.unpack row
        case fields of
          [spec, prefix] ->
            if eqString spec "" || eqString prefix ""
              then Left "empty crate plan specification or output"
              else Right (Step spec prefix)
          _ -> Left "invalid crate plan row"
    )
    rows

loadPlanEntries guard plans policy mode retainObjects verifyAll install compiler prelude receipts headers objects entries =
  let session = RetainedSession plans (PlanInputs compiler headers prelude) objects receipts
   in case entries of
        [] -> ioReturn (Right session)
        step@(Step _ prefix) : rest -> do
          result <- compileStep guard policy mode session verifyAll install step
          case result of
            Left message -> ioReturn (Left message)
            Right (HeaderOnly published) -> case policy of
              CheckedArtifacts _ _ _ slot _ -> do
                path <- canonicalPath (prefix ++ ".mlfci")
                Publications strict table _ <- stToIO (readSTArray slot 0)
                let next = M.insert compareString path published table
                seq next (stToIO (writeSTArray slot 0 (Publications strict next Nothing)))
                loadPlanEntries guard plans policy mode retainObjects verifyAll install compiler prelude receipts headers objects rest
              _ -> ioReturn (Left "unexpected artifact publication")
            Right product -> case stepMetadata retainObjects product of
              Left message -> ioReturn (Left message)
              Right (header,object) -> do
                path <- canonicalPath (prefix ++ ".mlfci")
                let nextHeaders = M.insert compareString path header headers
                    nextObjects = case object of
                      Nothing -> objects
                      Just value -> M.insert compareString path value objects
                seq
                  nextHeaders
                  ( seq
                      nextObjects
                      ( loadPlanEntries
                          guard
                          plans
                          policy
                          mode
                          retainObjects
                          verifyAll
                          install
                          compiler
                          prelude
                          receipts
                          nextHeaders
                          nextObjects
                          rest
                      )
                  )

-- Loaded source producers use the same checked declaration groups and
-- publication lifecycle as compileSpecFile. No closed-object compiler is
-- selected merely because the caller already owns its parsed source.
compileSources ::
  CrateSpec ->
  [SourceModule] ->
  [(String, Artifact.CrateInterface)] ->
  String ->
  IO (Either String ())
compileSources = compileSourcesWithEncoding False Nothing True

compileSourcesWithEncoding ::
  Bool ->
  Maybe (Builtin.PreparedPrelude, String) ->
  Bool ->
  CrateSpec ->
  [SourceModule] ->
  [(String, Artifact.CrateInterface)] ->
  String ->
  IO (Either String ())
compileSourcesWithEncoding verifyAll witness = compileSourcesUsingInstaller verifyAll (ensureBuiltinWith witness)

compileSourcesUsingInstaller = compileSourcesLoading Artifact.loadInterfaces

compileSourcesLoading load verifyAll install shareEncoding spec sources interfaces prefix = do
  result <- compileSourcesRetainedLoading load verifyAll install shareEncoding spec sources interfaces prefix
  ioReturn (mapEither (\_ -> ()) result)

data FileInput = PlannedCrate Source.SourcePlan | LoweredScript Inference.LoweredDeclarations

data FileCrate
  = FileCrate
      Crate.CompilationModules
      [DataDecl]
      [SClassDecl]
      [(String, SInstanceDecl)]
      CrateEntry
      (Map String (Set String))
      FileInput

fileModules (FileCrate modules _ _ _ _ _ _) = modules

fileInput (FileCrate _ _ _ _ _ _ input) = input

preparedFileCrate modules ds cs instances plan entry reach =
  FileCrate modules ds cs instances entry reach (PlannedCrate plan)

fileNames prepared = case fileInput prepared of
  PlannedCrate plan -> Source.planNames plan
  LoweredScript lowered -> Inference.loweredNames lowered

fileLayouts prepared = case fileInput prepared of
  PlannedCrate plan -> Source.planData plan
  LoweredScript lowered -> Inference.loweredData lowered

compileSourcesRetainedLoading load = compileSourcesRetainedWith (withPreludeLoading load)

compileSourcesRetainedWith = compileSourcesRetainedUsingPlan Artifact.makeOpenObject Nothing Artifact.contractRows

compileSourcesRetainedUsingPlan = compileSourcesRetainedUsingPlanWithMode Nothing noOutputs Incremental []

compileSourcesRetainedUsingPlanWithMode readPins guard mode paths makeObject planInputs contractsFor addPrelude verifyAll install shareEncoding spec sources interfaces prefix =
  if isNonIncremental mode && verifyAll
    then ioReturn (Left "--no-incremental cannot be combined with -Zincremental-verify-ich")
    else do
      dependencies <- addPrelude install spec sources interfaces
      case do
        boundValueShared20 <- dependencies
        case boundValueShared20 of
          (packageSpec, loaded) ->
            do
              updated <- Crate.bindSourceEntry packageSpec sources
              let rows = contractsFor loaded
              prepared <- Crate.prepareFileCrate preparedFileCrate updated (Artifact.contractInterfaces rows) sources
              Right (updated, rows, prepared) of
        Left message -> ioReturn (Left message)
        Right (updated, rows, prepared) ->
          do
            let inputs = append paths (append (map snd (Crate.specSources updated)) (concatMap (\(path, _) -> [path, Artifact.objectPath path]) rows))
            result <- compileGraphSourcesWithMode readPins guard mode inputs makeObject planInputs verifyAll updated rows sources prepared prefix
            case result of
              Left message ->
                let names = Crate.sourceCompilationNamesWithInterfaces (Crate.specEntry updated) (Artifact.contractInterfaces rows) sources (fileModules prepared)
                 in let diagnostics =
                          M.union
                            compareString
                            ( M.map
                                (Modules.displayNames names)
                                (fileNames prepared)
                            )
                            names
                     in ioReturn (Left (Modules.displayNames diagnostics message))
              Right (HeaderOnly header) -> ioReturn (Right (HeaderOnly header))
              Right (Produced (object, metadata, compiler)) -> ioReturn (Right (Produced (CompiledCrate object rows metadata compiler M.empty (map snd (Crate.specSources spec)))))

displayCrateError updated rows sources prepared message =
  let names = Crate.sourceCompilationNamesWithInterfaces (Crate.specEntry updated) (Artifact.contractInterfaces rows) sources (fileModules prepared)
      diagnostics = M.union compareString (M.map (Modules.displayNames names) (fileNames prepared)) names
   in Modules.displayNames diagnostics message

data QueryStorage = DirectQueries | MemoryQueries | FileQueries String | DefaultFileQueries String

data SourceRoot = SourceRoot Artifact.CrateObject (Map String String) (Map String String) Modules.Names

data SourceFailure = SourceCompileError CompileError | SourceStorageError CompileError

sourceFailureError :: SourceFailure -> CompileError
sourceFailureError failure = case failure of
  SourceCompileError err -> err
  SourceStorageError err -> err

rootObject (SourceRoot object _ _ _) = object

rootDisplayNames (SourceRoot _ names _ _) = names

rootDictionaryNames (SourceRoot _ _ names _) = names

rootNames (SourceRoot _ _ _ names) = names

compileSourceRoot ::
  QueryStorage ->
  PreludeMode ->
  String ->
  String ->
  [SourceModule] ->
  [(String, Artifact.CrateInterface)] ->
  IO (Either CompileError SourceRoot)
compileSourceRoot storage mode identity entry sources interfaces = do
  result <- compileSourceRootChecked storage mode identity entry sources interfaces
  ioReturn (mapLeft sourceFailureError result)

compileSourceRootChecked ::
  QueryStorage ->
  PreludeMode ->
  String ->
  String ->
  [SourceModule] ->
  [(String, Artifact.CrateInterface)] ->
  IO (Either SourceFailure SourceRoot)
compileSourceRootChecked storage mode identity entry sources interfaces =
  let inventory = map (\source -> (Modules.moduleIdentity source, Modules.sourcePath source)) sources
      spec = Crate.CrateSpec identity entry mode inventory (map fst interfaces) "" ""
   in case Crate.prepareFileCratePhased preparedFileCrate spec interfaces sources of
        Left err -> ioReturn (Left (SourceCompileError err))
        Right prepared ->
          compilePreparedSourceRootChecked
            storage
            spec
            interfaces
            (Crate.sourceCompilationNamesWithInterfaces entry interfaces sources (fileModules prepared))
            prepared

-- Group inference reports can already carry a CompilerCore phase. Recover it
-- at the public source boundary; untagged SCC diagnostics belong to inference.
sourceGroupError display message =
  let locate phases = case phases of
        [] -> CompileError Inference (display message)
        phase : rest ->
          let prefix = Compiler.prettyPhase phase ++ ": "; width = stringLength prefix
           in if width <= stringLength message && eqString prefix (stringSlice message 0 width)
                then
                  CompileError
                    phase
                    (display (stringSlice message width (stringLength message - width)))
                else locate rest
   in locate [Inference, Resolution, Elaboration, Verification]

compilePreparedSourceRootChecked storage spec interfaces names prepared = do
  let dictionaries = M.map (Modules.displayNames names) (fileNames prepared)
      display = Modules.displayNames (M.union compareString dictionaries names)
      root object =
        SourceRoot
          object
          names
          dictionaries
          (case fileModules prepared of Crate.CompilationModules bindings _ _ -> Modules.bindingNames bindings)
      rows = Artifact.contractRows interfaces
      compileFailure message = SourceCompileError (sourceGroupError display message)
      -- The lock owns the outer Either. Keep a rejected compilation in the
      -- inner result so only storage failures can escape as an outer Left.
      checked begin compiler = do
        compiled <-
          checkCrateGroups
            Artifact.makeTransientOpenObject
            begin
            compiler
            False
            spec
            rows
            prepared
            (\object _ session _ _ -> ioReturn (Right (object, session)))
        case compiled of
          Left message -> ioReturn (Right (Left message))
          Right (object, session) -> do
            published <- QueryGraph.publish session
            ioReturn (mapEither (\_ -> Right (root object)) published)
      queries action = do
        result <- action
        ioReturn
          ( case result of
              Left message -> Left (SourceStorageError (CompileError Verification (display message)))
              Right compiled -> mapLeft compileFailure compiled
          )
  case storage of
    DirectQueries -> do
      result <-
        checkCrateGroupsDirect
          Nothing
          ""
          []
          Artifact.makeTransientOpenObject
          spec
          rows
          prepared
          ( \product _ _ -> case product of
              Produced object -> ioReturn (Right (root object))
              HeaderOnly _ -> ioReturn (Left (Compiler.prettyError (CompileError Verification "expected a source root object")))
          )
      ioReturn (mapLeft compileFailure result)
    MemoryQueries -> queries (withMemoryQueries checked)
    FileQueries path -> queries (withSourceQueries checked False path)
    DefaultFileQueries path -> queries (withSourceQueries checked True path)

withMemoryQueries :: forall a. ((String -> IO (Either String QueryGraph.Session)) -> String -> a) -> a
withMemoryQueries use = use QueryGraph.beginMemory "in-memory"

withSourceQueries use =
  let disk optional path = do
        let directory = Query.cachePath path; graph = directory ++ "/query-graph-v3"
        -- Probe the directory and the OS lock before starting any source work.
        -- A read-only working tree can still compile with the default policy.
        created <- QueryGraph.prepareDirectories graph
        let unavailable message =
              if optional
                then withMemoryQueries use
                else ioReturn (Left (message ++ ": " ++ directory))
        if not created
          then unavailable "cannot create source query cache"
          else do
            -- A traversable cache need not be listable. Treat an unknown
            -- kind as unavailable, never as permission to create a file.
            let lockPath = directory ++ "/.lock"
            kind <- pathKind lockPath
            acquired <- case kind of
              Right "missing" -> requestLock lockPath
              Right "regular" -> do
                empty <- emptyLock lockPath
                if empty then requestLock lockPath else ioReturn Nothing
              _ -> ioReturn Nothing
            case acquired of
              Nothing -> unavailable "cannot acquire source query cache lock"
              Just lock ->
                runLockedQueries
                  (QueryGraph.openPrepared graph)
                  lock
                  Nothing
                  id
                  use
   in disk

-- The supervisor reports open/lock failures as data. A failing host
-- primitive is not necessarily an IOError caught by catchIOError.
requestLock :: String -> IO (Maybe Int)
requestLock path =
  if Host.hasNul path 0
    then ioReturn Nothing
    else do
      reply <- processSupervisor (Host.packProcessFields ["MLF-PROCESS-1", "acquire-file-lock", path])
      let size = stringLength reply
          width = size - 3
          field = stringSlice reply 2 width
      if width
        > 0
        && width
        <= 19
        && eqString (stringSlice reply 0 2) "0\0"
        && stringCodeAt reply (size - 1)
        == 0
        && Separate.digitEnd field 0
        == width
        && (width < 19 || compareString field "9223372036854775807" <= 0)
        && eqString (showInt (readInt field)) field
        then ioReturn (Just (readInt field))
        else ioReturn Nothing

-- One owner closes on normal return, Left and catchable IOErrors.
-- Fatal HostError and process termination are outside catchIOError.
-- An inner cleanup error must still return through the outer cleanup.
withHeldLock :: forall a. Int -> (String -> String) -> IO (Either String a) -> IO (Either String a)
withHeldLock lock storageError action = do
  let failed err = storageError (textFromChars (ioeGetErrorString err))
  result <- catchIOError action (\err -> ioReturn (Left (failed err)))
  released <- catchIOError (ioBind (releaseFileLock lock) (\_ -> ioReturn Nothing)) (\err -> ioReturn (Just (failed err)))
  ioReturn
    ( case released of
        Nothing -> result
        Just cleanup -> case result of
          Left message -> Left (message ++ "\n" ++ cleanup)
          Right _ -> Left cleanup
    )

runLockedQueries begin lock planInputs storageError use =
  withHeldLock
    lock
    storageError
    ( do
        compiler <- case planInputs of
          Nothing -> compilerImageDigest
          Just (PlanInputs image _ _) ->
            if eqString image "" then compilerImageDigest else ioReturn image
        if Query.validSourceContextDigest compiler
          then use begin compiler
          else ioReturn (Left (storageError "cannot fingerprint query graph compiler"))
    )

outputParts :: Bool -> String -> Either String (String, String)
outputParts windows path =
  case Crate.hostPathParts windows path of
    (parent, leaf) -> do
      ensure (not (Host.hasNul path 0)) "file path contains NUL"
      ensure (not (elem eqString leaf ["", ".", ".."])) "invalid crate output prefix"
      -- Win32 strips trailing dots/spaces and interprets colons as streams.
      let lastCode = stringCodeAt leaf (stringLength leaf - 1)
      ensure (not windows || (lastCode /= 32 && lastCode /= 46 && not (any (\i -> stringCodeAt leaf i == 58) (range 0 (stringLength leaf - 1))))) "invalid crate output prefix"
      Right (parent, leaf)

childPath :: String -> String -> String
childPath parent leaf =
  if stringCodeAt parent (stringLength parent - 1) == 47 then parent ++ leaf else parent ++ "/" ++ leaf

pathKind :: String -> IO (Either String String)
pathKind = Transaction.pathKind

plainOrAbsent :: String -> IO (Either String [String])
plainOrAbsent = Transaction.plainOrAbsent

-- Inputs may themselves be symlinks. Keep the canonical name check for
-- absent targets, then compare only existing files against the inputs.
overlapsInput :: Bool -> [String] -> [String] -> [String] -> IO Bool
overlapsInput windows names existing paths =
  let visit remaining = case remaining of
        [] -> ioBind (apartFrom existing paths) (\ok -> ioReturn (not ok))
        path : rest ->
          if Host.hasNul path 0
            then ioReturn True
            else do
              present <- fileExists path
              actual <- if present then canonicalPath path else coldTargetPath windows path
              if elem (sameTargetName windows) actual names then ioReturn True else visit rest
   in visit paths

outputWindows :: IO Bool
outputWindows = Crate.hostWindows

-- Realpath the parent of a cold output, without turning a POSIX
-- backslash into a separator. Keep the spelling for the actual write.
canonicalTargetPath :: String -> IO String
canonicalTargetPath path = do
  windows <- outputWindows
  exists <- if Host.hasNul path 0 then ioReturn False else fileExists path
  if exists then canonicalPath path else coldTargetPath windows path

-- Staging files can be renamed by a previous writer between fileExists
-- and canonicalPath. Compare names by parent and identities by stat.
coldTargetPath :: Bool -> String -> IO String
coldTargetPath windows path =
  case outputParts windows path of
    Left _ -> ioReturn path
    Right (parent, leaf) -> do
      present <- directoryExists parent
      if present then ioBind (canonicalPath parent) (\dir -> ioReturn (childPath dir leaf)) else ioReturn path

-- On Windows reject ambiguous cold names. There is no Unicode case-fold
-- primitive, so treat non-ASCII code points as potentially equivalent.
sameTargetName :: Bool -> String -> String -> Bool
sameTargetName windows left right =
  let foldCode c = if c == 92 then 47 else if c >= 65 && c <= 90 then c + 32 else c
      loop :: Int -> Bool
      loop i =
        if i == stringLength left
          then True
          else
            let x = stringCodeAt left i
                y = stringCodeAt right i
             in (x >= 128 || y >= 128 || foldCode x == foldCode y) && loop (i + 1)
   in eqString left right || (windows && stringLength left == stringLength right && loop 0)

-- Compare identities without opening another descriptor on a POSIX lock.
-- An unknown operation, an error or a malformed reply is never a miss.
differentFiles :: String -> String -> IO Bool
differentFiles left right =
  if eqString left right || Host.hasNul left 0 || Host.hasNul right 0
    then ioReturn False
    else do
      reply <- processSupervisor (Host.packProcessFields ["MLF-PROCESS-1", "same-file", left, right])
      ioReturn (eqString reply (Host.packProcessFields ["0", "0"]))

uniquePaths :: [String] -> [String]
uniquePaths paths = Set.toList (Set.fromList compareString paths)

-- Never cache these observations across lock waits. Drop missing operands
-- before the cross product, but propagate real probe errors.
existingPaths :: [String] -> IO (Either String [String])
existingPaths paths = do
  rows <-
    mapM
      ( \path -> do
          kind <- pathKind path
          ioReturn (mapEither (\k -> if eqString k "missing" then [] else [path]) kind)
      )
      (uniquePaths paths)
  ioReturn (mapEither concat (sequenceEither rows))

apartFrom :: [String] -> [String] -> IO Bool
apartFrom [] _ = ioReturn True
apartFrom _ [] = ioReturn True
apartFrom left right = do
  first <- existingPaths left
  case first of
    Left _ -> ioReturn False
    Right [] -> ioReturn True
    Right files -> do
      second <- existingPaths right
      case second of
        Left _ -> ioReturn False
        Right [] -> ioReturn True
        Right paths -> distinctFiles files paths

distinctFiles files paths = case files of
  [] -> ioReturn True
  file : rest -> do
    distinct <- mapM (differentFiles file) paths
    if all id distinct then distinctFiles rest paths else ioReturn False

-- Use canonical parents even for relative destinations whose final
-- component does not exist yet. Check physical aliases independently.
distinctTargets :: Bool -> [String] -> [String] -> IO Bool
distinctTargets _ [] _ = ioReturn True
distinctTargets _ _ [] = ioReturn True
distinctTargets windows left right = do
  let invalid p = case outputParts windows p of Left _ -> True; Right _ -> False
  if any invalid (append left right)
    then ioReturn False
    else do
      reserved <- mapM (coldTargetPath windows) left
      destinations <- mapM (coldTargetPath windows) right
      if any (\p -> elem (sameTargetName windows) p reserved) destinations
        then ioReturn False
        else apartFrom reserved destinations

-- Check each writer (including its staging name) against all other
-- writers and inputs before starting an installed native emission.
separateWriters writers inputs = do
  windows <- outputWindows
  compiler <- getExecutablePath
  let check remaining = case remaining of
        [] -> ioReturn True
        path : rest -> do
          target <- coldTargetPath windows path
          file <- plainOrAbsent target
          case file of
            Left _ -> ioReturn False
            Right _ -> do
              separate <- distinctTargets windows [path] (compiler : append rest inputs)
              if separate then check rest else ioReturn False
  check writers

-- Checked publication only writes suffixed files, never the bare PREFIX.
-- Callers legitimately place a sibling directory (e.g. PREFIX/inference-cache)
-- or an emitted object at bare PREFIX alongside PREFIX.{mlfco,mlfci,lock}.
checkedFiles prefix = map (\suffix -> prefix ++ suffix) (append [".mlfco", ".mlfci", ".mlfco.new", ".mlfci.new", ".queries", ".query-profile"] Transaction.reserved)

reservedOutput :: Either String ()
reservedOutput = Left "native object output would replace a compilation input or report (reserved crate lock)"

checkOutputs :: OutputGuard -> IO (Either String ())
checkOutputs (OutputGuard _ _ _ [] _) = ioReturn (Right ())
checkOutputs guard@(OutputGuard _ locks reservedChecked outputs slot) = do
  windows <- guardWindows guard
  qs <- resolvedQs slot
  distinct <- distinctTargets windows outputs (append qs (append locks reservedChecked))
  ioReturn (if distinct then Right () else reservedOutput)

prepareOutputs :: forall a. IncrementalMode -> [String] -> [String] -> (OutputGuard -> IO (Either String a)) -> IO (Either String a)
prepareOutputs mode prefixes outputs use = do
  windows <- outputWindows
  case sequenceEither (map (outputParts windows) prefixes) of
    Left message -> ioReturn (Left message)
    Right _ -> do
      let allPrefixes = uniquePaths prefixes
          locks = map (\p -> p ++ ".lock") allPrefixes
          reservedChecked = uniquePaths (concatMap checkedFiles allPrefixes)
          paths = uniquePaths (concatMap (\p -> if eqString p "" then [] else [p, p ++ ".new"]) outputs)
      slot <- if isNonIncremental mode then ioReturn Nothing else ioBind (stToIO (newSTArray 1 [])) (\s -> ioReturn (Just s))
      let guard = OutputGuard (Just windows) locks reservedChecked paths slot
      -- Different steps may intentionally recompile the same prefix.
      separate <- case allPrefixes of
        _ : _ : _ -> distinctTargets windows locks reservedChecked
        _ -> ioReturn True
      checked <- if separate then checkOutputs guard else ioReturn reservedOutput
      case checked of
        Left message -> ioReturn (Left message)
        Right () -> use guard

-- A zero bound is checked using the file size, without reading a byte
-- covered by an existing Windows range lock. Always close a live reader.
emptyLock :: String -> IO Bool
emptyLock path = do
  (message, reader) <- openByteReaderOrError path 0
  if not (eqString message "")
    then ioReturn False
    else do
      closed <- closeByteHandleOrError (fst reader)
      ioReturn (snd reader == 0 && eqString closed "")

-- Outer package/release lock -> one stable public prefix P -> private Q.
-- Only the owner of an unpublished, exclusive work directory may retire P.
-- Like the builtin installer this assumes cooperating writers, stable
-- directories and dedicated lock files (no hostile path substitution).
withOutputLock :: forall a. OutputGuard -> String -> [String] -> (String -> IO (Either String a)) -> IO (Either String a)
withOutputLock guard@(OutputGuard _ locks _ outputs slot) prefix inputs use = do
  windows <- guardWindows guard
  case outputParts windows prefix of
    Left message -> ioReturn (Left message)
    Right (parent, leaf) -> do
      exists <- directoryExists parent
      if not exists
        then ioReturn (Left "IO error: byte file write failed")
        else do
          directory <- canonicalPath parent
          qs <- resolvedQs slot
          let target = childPath directory leaf
              lockPath = target ++ ".lock"
              files = checkedFiles target
              unsafe = ioReturn (Left ("unsafe crate output path: " ++ prefix))
              publish previous = do
                current <- canonicalPath parent
                -- Examine staging files only after waiting for the last writer.
                allowed <- mapM plainOrAbsent files
                objectDir <- directoryExists (target ++ ".mlfco")
                interfaceDir <- directoryExists (target ++ ".mlfci")
                reportDir <- directoryExists (target ++ ".queries")
                if objectDir || interfaceDir
                  then ioReturn (Left "artifact destination is a directory")
                  else
                    if reportDir
                      then ioReturn (Left ("stale query report path is a directory: " ++ prefix ++ ".queries"))
                      else case sequenceEither allowed of
                        Left _ -> unsafe
                        Right present -> do
                          -- A freshly created P cannot alias an existing input.
                          -- Recheck existing files by identity under the lock.
                          collision <- overlapsInput windows (lockPath : files) (append previous (concat present)) inputs
                          separate <- distinctTargets windows (uniquePaths (lockPath : locks)) (append files outputs)
                          private <- distinctTargets windows qs (lockPath : files)
                          if eqString current directory && not collision && separate && private
                            then do
                              Transaction.recover target
                              use target
                            else unsafe
          safe <- plainOrAbsent lockPath
          case safe of
            Right previous -> do
              distinct <- distinctTargets windows qs [lockPath]
              if not distinct
                then unsafe
                else do
                  empty <- if null previous then ioReturn True else emptyLock lockPath
                  held <- if empty then requestLock lockPath else ioReturn Nothing
                  case held of
                    Nothing -> ioReturn (Left ("cannot acquire crate output lock: " ++ lockPath))
                    Just lock -> withHeldLock lock id (publish previous)
            _ -> unsafe

staleQueriesPath :: String -> String
staleQueriesPath queriesPath =
  if Host.absolutePath queriesPath then queriesPath else "./" ++ queriesPath

removeStaleQueriesReport :: String -> IO (Either String ())
removeStaleQueriesReport queriesPath =
  if Host.hasNul queriesPath 0
    then ioReturn (Left "file path contains NUL")
    else do
      let target = staleQueriesPath queriesPath
      isDir <- directoryExists target
      if isDir
        then ioReturn (Left ("stale query report path is a directory: " ++ queriesPath))
        else do
          present <- fileExists target
          if not present
            then ioReturn (Right ())
            else do
              code <- Query.cacheCommand ["/bin/rm", "-f", target]
              ioReturn (if code == 0 then Right () else Left ("cannot remove stale query report: " ++ queriesPath))

-- addPrelude has completed (and released its own lock) before either
-- branch. Only v3 may prepare a cache directory, even if that preparation
-- happens to create the output parent. No step carries a lock to the next.
compileGraphSourcesWithMode readPins guard mode inputs makeObject planInputs verify spec interfaces sources prepared output = case mode of
  Incremental -> do
    let directory = Query.cachePath (specCache spec)
    if Host.hasNul directory 0
      then ioReturn (Left "file path contains NUL")
      else do
        created <- Query.cacheCommand ["/bin/mkdir", "-p", directory]
        if created /= 0
          then ioReturn (Left "cannot create query graph cache directory")
          else do
            result <- withOutputLock guard output inputs (compileGraphSources guard directory inputs makeObject planInputs verify spec interfaces prepared)
            ioReturn (mapEither Produced result)
  NonIncremental ->
    if verify
      then ioReturn (Left "--no-incremental cannot be combined with -Zincremental-verify-ich")
      else
        withOutputLock
          guard
          output
          inputs
          ( \prefix ->
              let compiler = case planInputs of
                    Nothing -> ""
                    Just (PlanInputs image _ _) -> image
                  queriesPath = prefix ++ ".queries"
               in checkCrateGroupsDirect readPins prefix sources
                    makeObject
                    spec
                    interfaces
                    prepared
                    ( \product statistics outputStarted -> do
                        written <- case product of
                          HeaderOnly header -> ioReturn (Right (HeaderOnly header))
                          Produced object -> case planInputs of
                            Nothing -> do
                              result <- Artifact.writeObjectEither prefix object
                              ioReturn (mapEither (\_ -> Produced (object,Nothing,compiler)) result)
                            Just _ -> do
                              result <- Artifact.writeOpenObjectRetaining prefix object
                              ioReturn (mapEither (\h -> Produced (object,Just h,compiler)) result)
                        case written of
                          Left message -> ioReturn (Left message)
                          Right outputResult -> do
                            cleaned <- removeStaleQueriesReport queriesPath
                            case cleaned of
                              Left message -> ioReturn (Left message)
                              Right () -> do
                                QueryGraph.elapsed statistics 4 outputStarted
                                QueryGraph.writeProfile (prefix ++ ".query-profile") statistics
                                ioReturn (Right outputResult)
                    )
          )

withGraphLock :: forall a. OutputGuard -> String -> [String] -> String -> (String -> IO (Either String a)) -> IO (Either String a)
withGraphLock guard@(OutputGuard _ locks reservedChecked outputs slot) directory inputs prefix use = do
  parent <- canonicalPath directory
  windows <- guardWindows guard
  let path = childPath parent ".lock"
      allCheckedFiles = if null reservedChecked then checkedFiles prefix else reservedChecked
      writers = append outputs allCheckedFiles
      public = if null locks then [prefix ++ ".lock"] else locks
      unavailable = Left ("cannot acquire query cache lock: " ++ path)
  safe <- plainOrAbsent path
  -- Check P/Q identity BEFORE opening Q even for the size probe. A
  -- close on an alias of P would drop the process's record lock.
  acquired <- case safe of
    Left _ -> ioReturn Nothing
    Right previous -> do
      collision <- overlapsInput windows [path] previous inputs
      distinct <- distinctTargets windows [path] (append public writers)
      if collision || not distinct
        then ioReturn Nothing
        else do
          empty <- if null previous then ioReturn True else emptyLock path
          if empty then requestLock path else ioReturn Nothing
  case acquired of
    Nothing -> ioReturn unavailable
    Just lock ->
      withHeldLock
        lock
        id
        ( do
            distinct <- apartFrom [path] writers
            current <- canonicalPath directory
            if not (distinct && eqString current parent)
              then ioReturn unavailable
              else do
                rememberQ slot path
                use parent
        )

compileGraphSources guard directory inputs makeObject planInputs verify spec interfaces prepared prefix =
  withGraphLock
    guard
    directory
    inputs
    prefix
    ( \_ -> do
        image <- case planInputs of
          Nothing -> compilerImageDigest
          Just (PlanInputs digest _ _) -> if eqString digest "" then compilerImageDigest else ioReturn digest
        if not (Query.validSourceContextDigest image)
          then ioReturn (Left "cannot fingerprint query graph compiler")
          else do
            let begin = CrateGraph.openFileQueries directory
                compiler = image
            checkCrateGroups
              makeObject
              begin
              compiler
              verify
              spec
              interfaces
              prepared
              ( \object report session statistics outputStarted -> do
                  written <- case planInputs of
                    Nothing -> do
                      result <- Artifact.writeObjectEither prefix object
                      ioReturn (mapEither (\_ -> Nothing) result)
                    Just _ -> do
                      result <- Artifact.writeOpenObjectRetaining prefix object
                      ioReturn (mapEither Just result)
                  case written of
                    Left message -> ioReturn (Left message)
                    Right metadata -> do
                      writeFile
                        (prefix ++ ".queries")
                        ( Query.reportJSON
                            (specIdentity spec)
                            (Artifact.semanticFingerprint (Artifact.objectInterface object))
                            report
                        )
                      QueryGraph.elapsed statistics 4 outputStarted
                      publishStarted <- QueryGraph.clock statistics
                      published <- finishCheckedPublish session
                      QueryGraph.elapsed statistics 5 publishStarted
                      QueryGraph.writeProfile (prefix ++ ".query-profile") statistics
                      ioReturn (mapEither (\_ -> (object, metadata, compiler)) published)
              )
    )

auditPlanRoute crate input = case input of
  LoweredScript _ -> ioReturn ()
  PlannedCrate _ -> do
    enabled <- getEnv "MLF_RENAME_AUDIT"
    if eqString enabled "1"
      then putErr ("{\"crate\":" ++ Query.jsonString crate ++ ",\"route\":\"source\",\"reasons\":[]}\n")
      else ioReturn ()

memberFileLookup :: String -> [(String, String)] -> Crate.CompilationModules -> String -> Maybe String
memberFileLookup identity sources (Crate.CompilationModules _ units _) =
  Crate.memberFileLookupFrom
    identity
    sources
    (map (\(Crate.CompilationModule modName renamed _ _ _) -> (modName, renamed)) units)

compileDirectGroups = compileObservedGroups Nothing

compileObservedGroups run indexed spec rows prepared = do
  auditPlanRoute (specIdentity spec) (fileInput prepared)
  let interfaces = Artifact.contractInterfaces rows
      imported =
        map
          ( \(_, iface) ->
              Separate.UnitInterface
                (Artifact.crateId iface)
                []
                []
                []
                []
                []
                (Artifact.crateBindings iface)
                "metadata"
          )
          interfaces
      protected = M.fromList compareString (concatMap (compose Artifact.crateProtection snd) interfaces)
      memberFile = memberFileLookup (specIdentity spec) (Crate.specSources spec) (fileModules prepared)
  case fileInput prepared of
    PlannedCrate source ->
      let compile = if indexed then CrateGraph.compileModuleFile run else CrateGraph.compileFileDirectWithFiles
       in compile memberFile (specIdentity spec) imported protected source
    LoweredScript lowered -> CrateGraph.compileLoweredDirectWithFiles memberFile lowered (specIdentity spec) imported

checkCrateGroupsDirect readPins prefix sources makeObject spec rows prepared complete = do
  let interfaces = Artifact.contractInterfaces rows
  compiled <- compileDirectGroups (maybe False (const True) readPins) spec rows prepared
  case compiled of
    Left message -> ioReturn (Left message)
    Right (CrateGraph.DirectResult observations contracts _ stats) -> do
      case readPins of
        Just read -> do
          started <- QueryGraph.clock stats
          emitted <- withStagedPair prefix (\private -> do
            pins <- read
            plan <- AP.need (projectFinals spec interfaces sources prepared observations contracts)
            writeDirect Nothing pins private spec rows plan >>= AP.need)
          case emitted of
            Left message -> ioReturn (Left message)
            Right (header,_) -> complete (HeaderOnly header) stats started
        Nothing ->
          seq
            stats
            ( let fragments = map fst observations
                  linked = pruneCheckedProjections prepared (simplifyCheckedProjections fragments)
               in case graphInterface spec rows prepared linked contracts of
                    Left message -> ioReturn (Left message)
                    Right iface -> do
                      started <- QueryGraph.clock stats
                      made <- makeObject iface (map snd interfaces) (map (\(n, f, _) -> (n, f)) linked)
                      case made of
                        Left message -> ioReturn (Left message)
                        Right object -> complete (Produced object) stats started
            )

checkCrateGroups makeObject begin compiler verify spec rows prepared complete = do
  auditPlanRoute (specIdentity spec) (fileInput prepared)
  let interfaces = Artifact.contractInterfaces rows
      imported =
        map
          ( \(_, iface) ->
              Separate.UnitInterface
                (Artifact.crateId iface)
                []
                []
                []
                []
                []
                (Artifact.crateBindings iface)
                "metadata"
          )
          interfaces
      protected = M.fromList compareString (concatMap (compose Artifact.crateProtection snd) interfaces)
      memberFile = memberFileLookup (specIdentity spec) (Crate.specSources spec) (fileModules prepared)
  compiled <- case fileInput prepared of
    PlannedCrate source -> CrateGraph.compileFileQueriesWithFiles memberFile begin verify (specIdentity spec) compiler imported protected source
    LoweredScript lowered -> CrateGraph.compileLoweredQueriesWithFiles memberFile begin lowered verify (specIdentity spec) compiler imported
  case compiled of
    Left message -> ioReturn (Left message)
    Right state ->
      let stats = CrateGraph.statistics state
       in seq
            stats
            ( case CrateGraph.checkedResult state of
                (fragments, report, contracts, session) ->
                  let linked = pruneCheckedProjections prepared (simplifyCheckedProjections fragments)
                   in case graphInterface spec rows prepared linked contracts of
                        Left message -> ioReturn (Left message)
                        Right iface -> do
                          started <- QueryGraph.clock stats
                          made <- makeObject iface (map snd interfaces) (map (\(n, f, _) -> (n, f)) linked)
                          case made of
                            Left message -> ioReturn (Left message)
                            Right object -> complete object report session stats started
            )

-- This rewrite runs after query validation. Published code can depend on a
-- local projection's implementation while inference uses only its type.
simplifyCheckedProjections :: forall a. [(String, Open.Fragment, [a])] -> [(String, Open.Fragment, [a])]
simplifyCheckedProjections fragments =
  let projection (_, fragment, _) = case (Open.body fragment, Open.bindings fragment) of
        (XLet binder (XProjection rows selected) _, [(owner, _)]) ->
          if X.equalName binder owner
            then
              let position i pending = case pending of
                    [] -> Nothing
                    (name, _, _) : rest ->
                      if X.equalName name selected
                        then
                          Just (X.nameHint owner, (length rows, i))
                        else position (i + 1) rest
               in position 0 rows
            else Nothing
        _ -> Nothing
      available = M.fromList compareString (mapMaybe projection fragments)
      simplify (key, fragment, ids) =
        let parameters = Open.parameters fragment
            local =
              M.fromList
                X.compareName
                ( mapMaybe
                    ( \(name, _) ->
                        mapOptional (name,) (M.lookup compareString (X.nameHint name) available)
                    )
                    parameters
                )
            rewrite term = case term of
              XLet n rhs body -> case (rewrite rhs, rewrite body) of
                (Nothing, Nothing) -> Nothing
                (left, right) -> Just (XLet n (fromMaybe rhs left) (fromMaybe body right))
              XAbs n ty body -> mapOptional (XAbs n ty) (rewrite body)
              XInstantiationSpine name rows -> case M.lookup X.compareName name local of
                Just (arity, index) ->
                  if eqInt (length rows) arity
                    then case drop index rows of
                      (_, _, value) : _ -> Just value
                      _ -> Nothing
                    else Nothing
                _ -> Nothing
              _ -> Nothing
            replacement = if M.null local then Nothing else rewrite (Open.body fragment)
            agrees (left, lt) (right, rt) = X.equalName left right && T.alphaEq lt rt
            optimize term =
              let used = Set.fromList X.compareName (Boundary.freeNames term)
                  remaining = filter (\(name, _) -> Set.member X.compareName name used) parameters
               in case Open.check (Open.context fragment) remaining term of
                    Right checked -> if eqList agrees (Open.bindings fragment) (Open.bindings checked) then checked else fragment
                    Left _ -> fragment
         in (key, case replacement of Just term -> optimize term; Nothing -> fragment, ids)
   in if M.null available then fragments else map simplify fragments

-- Once an executable's projection calls have been reduced, a private
-- projection with no incoming reference contributes no linkable code.
pruneCheckedProjections
  (FileCrate (Crate.CompilationModules terms modules _) _ _ instances entry _ _)
  fragments =
    case entry of
      CrateEntry _ main ->
        if null instances
          then
            let visible =
                  concatMap
                    ( \part -> case Crate.compilationExports part of
                        Right exports -> Set.toList (Modules.visible exports)
                        Left _ -> []
                    )
                    modules
                root entity = case Modules.termId terms entity of Right i -> Just (V.toInt i); Left _ -> Nothing
                roots = IS.fromList (V.toInt main : mapMaybe root visible)
             in pruneProjections (\i -> IS.member (V.toInt i) roots) fragments
          else fragments
      _ -> fragments

pruneProjections :: forall a. (a -> Bool) -> [(String, Open.Fragment, [a])] -> [(String, Open.Fragment, [a])]
pruneProjections public fragments =
  let candidate (_, fragment, ids) = case (ids, Open.bindings fragment, Open.body fragment) of
        ([i], [(name, ty)], XLet binder (XProjection _ _) _) ->
          X.equalName binder name && null (Artifact.entrySignatures "" [(X.nameHint name, ty)]) &&
          not (public i) && not (Set.member compareString (X.nameHint name) references)
        _ -> False
      references = Set.fromList compareString
        (concatMap (\(_, f, _) -> map (compose X.nameHint fst) (Open.parameters f)) fragments)
   in filter (\f -> not (candidate f)) fragments

-- Installed native links own a fresh, complete inventory. These transient
-- objects must never become downstream source interfaces or disk images.
-- A resolver row binds both locations and both physical digests.
loadInstalledObjects ::
  (() -> Maybe Builtin.PreparedPrelude) -> String ->
  [(ArtifactGraph.Installed, String, String)] ->
  IO (Either String ([Artifact.CrateInterface], [(String, ByteArray, Artifact.CrateObject)]))
loadInstalledObjects witness root inputs = do
  result <- prepareInstalledObjects Nothing witness root inputs
  ioReturn (mapEither fst result)

-- The caller commits the new admissions only after successful emission.
-- Recheck the current domain before any projection or simplification.
prepareInstalledObjects ::
  Maybe (STArray IOWorld ArtifactGraph.Originals) ->
  (() -> Maybe Builtin.PreparedPrelude) -> String ->
  [(ArtifactGraph.Installed,String,String)] ->
  IO (Either String (([Artifact.CrateInterface],[(String,ByteArray,Artifact.CrateObject)]),IO ()))
prepareInstalledObjects = prepareFreshObjects Nothing

prepareFreshObjects fresh slot witness root inputs =
  let same (row@(ArtifactGraph.Installed _ path _ _ _),file,pin) = (row,path,file,pin)
   in prepareLocatedObjects fresh slot witness root (map same inputs)

loadLocatedObjects ::
  (() -> Maybe Builtin.PreparedPrelude) -> String ->
  [(ArtifactGraph.Installed, String, String, String)] ->
  IO (Either String ([Artifact.CrateInterface], [(String, ByteArray, Artifact.CrateObject)]))
loadLocatedObjects witness root inputs = do
  result <- prepareLocatedObjects Nothing Nothing witness root inputs
  ioReturn (mapEither fst result)

-- Relocated releases always read their physical copies without a plan slot.
prepareLocatedObjects ::
  Maybe (Bool,ArtifactGraph.Fresh) -> Maybe (STArray IOWorld ArtifactGraph.Originals) ->
  (() -> Maybe Builtin.PreparedPrelude) -> String ->
  [(ArtifactGraph.Installed, String, String, String)] ->
  IO (Either String (([Artifact.CrateInterface],[(String,ByteArray,Artifact.CrateObject)]),IO ()))
prepareLocatedObjects fresh slot witness root inputs = AP.attempt (do
  let resolve (item@(ArtifactGraph.Installed name logical _ _ _),path,file,pin) = do
        let n = stringLength path
        ensure (n > 6 && eqString (stringSlice path (n - 6) 6) ".mlfci" &&
                eqString file (Artifact.objectPath path) && AM.validDigest pin) "installed object location"
        ensure (endsWithCI logical) "installed logical interface"
        Right (item,path,if eqString name Artifact.builtinCrateIdentity then Nothing else Just file)
      endsWithCI path =
        let n = stringLength path
         in n > 6 && eqString (stringSlice path (n - 6) 6) ".mlfci"
      closure (_,_,iface,_) = iface
      binding (name,ty) = (X.nameHint name,Separate.normalType ty)
      keys (_,_,iface,originals) = case originals of
        Nothing -> map fst (Artifact.crateBindings iface)
        Just (flags,_) -> map fst flags
  locations <- AP.need (traverseEither resolve inputs)
  budget <- AP.need (AT.start W.defaultLimits 268435456)
  (rows,commit) <- case slot of
    Nothing -> do
      current <- ArtifactGraph.loadLocatedOriginals budget witness locations >>= AP.need
      ioReturn (current,ioReturn ())
    Just cell -> do
      previous <- stToIO (readSTArray cell 0)
      let bind (item,_,file) (_,_,_,pin) = (item,file,pin)
      (current,next) <- ArtifactGraph.loadFreshPlanOriginals fresh previous budget witness (zipWith bind locations inputs) >>= AP.need
      ioReturn (current,stToIO (writeSTArray cell 0 next))
  rootName <- AP.need (case reverse rows of
    (path,_,iface,Just _) : _ -> do
      ensure (eqString path root) "installed artifact root"
      Right (Artifact.crateId iface)
    _ -> Left "missing installed artifact root")
  let views = map closure rows
      names = concatMap keys rows
      domain = Set.fromList compareString names
      certify f = do
        let ps = map (compose X.nameHint fst) (Open.parameters f)
        ensure (length ps == Set.size (Set.fromList compareString ps) &&
                all (\key -> Set.member compareString key domain) ps) "installed artifact parameter keys"
      before ((path,_,view,originals),(_,_,file,pin)) = case originals of
        Nothing -> do
          real <- canonicalPath file
          AP.need (ensure (eqString file real) "artifact graph noncanonical path")
          builtin <- Artifact.readPinnedObjectWithInterfaces [] file pin view >>= AP.need
          ioReturn (Left builtin)
        Just (flags,fs) -> do
          AP.need (ensure (eqString (Artifact.crateObjectFingerprint view) pin) "installed object pin")
          AP.need (mapM_ certify fs)
          ioReturn (Right (flags,fs))
  ordered <- AP.need (Artifact.dependencyClosure (Artifact.interfaceMap views) [] [] [rootName])
  AP.need (ensure (length ordered == length rows) "unused installed package")
  AP.need (ensure (Set.size domain == length names) "duplicate installed artifact key")
  -- Complete the entire closure, including the legacy Prelude object,
  -- before allowing a projection to replace a call or disappear.
  let collect f acc x = do
        value <- f x
        let next = value : acc
        seq next (ioReturn next)
  verified <- foldM (collect before) [] (zip rows inputs)
  let materialize ((path,bytes,view,_),result) = do
        object <- case result of
          Left builtin -> ioReturn builtin
          Right (flags,fs) -> do
            let Artifact.CrateInterface pkg deps ms es reach ds cs instances ls _ entry _ _ front = view
                exposed = Set.fromList compareString (map fst (Artifact.crateBindings view))
                tag f =
                  let owned = map (compose X.nameHint fst) (Open.bindings f)
                   in (Separate.compactOpenGroupName pkg owned,f,owned)
                simple = simplifyCheckedProjections (map tag fs)
                -- Keep the projection and interface as shared values. Inferred
                -- dictionaries can otherwise rebuild selected for every flag.
                kept :: [(String, Open.Fragment, [String])]
                kept = if eqString entry "" || not (null instances) then simple
                       else pruneProjections (\key -> Set.member compareString key exposed) simple
                definitions = concatMap (\(_,f,_) -> map binding (Open.bindings f)) kept
                selected = Set.fromList compareString (map fst definitions)
                protection = filter (\row -> Set.member compareString (fst row) selected) flags
                full :: Artifact.CrateInterface
                full = Artifact.CrateInterface pkg deps ms es reach ds cs instances ls definitions entry "pending" protection front
            AP.need (Artifact.validateInterface full)
            AP.need (ensure (eqString (Artifact.semanticFingerprint view) (Artifact.semanticFingerprint full))
                     "installed link changed the public interface")
            Artifact.makeTransientOpenObject full [] (map (\(key,f,_) -> (key,f)) kept) >>= AP.need
        ioReturn (path,bytes,object)
  objects <- foldM (collect materialize) [] (zip rows (reverse verified))
  ioReturn ((views,reverse objects),commit))

graphInterface spec rows prepared@(FileCrate (Crate.CompilationModules termTable resolved _) ownData ownClasses ownInstances ownEntry reachByModule _) fragments contracts = do
  let modules = map Crate.compilationName resolved
      dependencies =
        map
          ( \path -> case find (\p -> eqString (fst p) path) rows of
              Nothing -> panic "missing direct crate metadata"
              Just (_, (iface, digest)) -> (Artifact.crateId iface, path, digest)
          )
          (specDependencies spec)
      external =
        Set.fromList
          compareString
          ( concatMap
              ( \(_, (iface, _)) ->
                  map D.datatypeName (Artifact.crateLoweredData iface)
              )
              rows
          )
      layouts = filter (\d -> not (Set.member compareString (D.datatypeName d) external)) (fileLayouts prepared)
      reach =
        map
          ( \name ->
              ( name,
                Set.toList
                  (M.findWithDefault compareString Set.empty name reachByModule)
              )
          )
          modules
      symbols = Source.contractSymbols contracts
      scope = Source.checkedScope contracts
      owners = IS.fromList (concatMap (\(_, _, ids) -> map V.toInt ids) fragments)
      methods =
        IS.fromList
          ( concatMap
              ( \r ->
                  concatMap
                    ( \(R.Class _ _ _ items) ->
                        map (compose V.toInt fst) items
                    )
                    (Modules.resolvedClasses (Crate.compilationContents r))
              )
              resolved
          )
      validateOwned entity ids = do
        i <- Modules.termId termTable entity
        ensure (IS.member (V.toInt i) ids) ("crate exports an undeclared entity: " ++ Modules.label entity)
      validateExport entity =
        if Artifact.isPrimitiveEntity entity || not (elem eqString (Modules.owner entity) modules)
          then Right ()
          else case Modules.role entity of
            Modules.Value -> validateOwned entity owners
            Modules.Method _ -> validateOwned entity methods
            Modules.FieldSelector _ -> validateOwned entity owners
            _ -> Right ()
      project (i, (name, ty)) = do
        checked <- Source.checkedBinding contracts i
        ensure
          (eqString (Source.declName scope i) (X.nameHint name) && T.alphaEq ty (Source.contractType checked))
          "open final binding differs from its checked declaration"
        let key = Dependency.symbolKey symbols i
        Right ((key, Separate.normalType ty), (key, Source.contractProtected checked))
  rows <-
    traverseEither
      ( \(_, fragment, ids) -> do
          let bound = Open.bindings fragment
          ensure (length ids == length bound) "open final binding ownership mismatch"
          traverseEither project (zip ids bound)
      )
      fragments
  let output = concat rows
  exports <-
    traverseEither
      ( \r ->
          mapEither
            ( \visible ->
                (Crate.compilationName r, Set.toList (Modules.visible visible))
            )
            (Crate.compilationExports r)
      )
      resolved
  mapM_ validateExport (concatMap snd exports)
  entry <- case ownEntry of
    NoEntry -> Right ""
    CrateEntry allocated i -> do
      ensure
        (IS.member (V.toInt i) owners && eqString (Dependency.symbolKey allocated i) (Dependency.symbolKey symbols i))
        "open final crate entry lacks its checked owner"
      Right (Dependency.symbolKey symbols i)
  let iface =
        Artifact.CrateInterface
          (specIdentity spec)
          dependencies
          modules
          exports
          reach
          ownData
          ownClasses
          ownInstances
          layouts
          (map fst output)
          entry
          "pending"
          (map snd output)
          (Modules.mergeFrontendMetadata (map Crate.compilationFrontend resolved))
  Artifact.validateInterface iface
  Right iface

compileSpecFile :: String -> String -> IO (Either String ())
compileSpecFile = compileSpecFileWithPrelude Nothing

compileSpecFileWithPrelude :: Maybe (Builtin.PreparedPrelude, String) -> String -> String -> IO (Either String ())
compileSpecFileWithPrelude = compileSpecFileWithVerification False

compileSpecFileWithVerification :: Bool -> Maybe (Builtin.PreparedPrelude, String) -> String -> String -> IO (Either String ())
compileSpecFileWithVerification verifyAll witness = compileSpecFileUsingInstaller verifyAll (ensureBuiltinWith witness)

compileSpecFileUsingInstaller verifyAll install file prefix =
  compileSpecFileUsingMode Incremental verifyAll install file prefix

compileSpecFileUsingMode ::
  IncrementalMode ->
  Bool ->
  (String -> IO (Either String String)) ->
  String ->
  String ->
  IO (Either String ())
compileSpecFileUsingMode mode verifyAll install file prefix = do
  result <- compileInSessionWithMode mode freshSession verifyAll install file prefix
  ioReturn (mapEither (\_ -> ()) result)

compileSpecFileRetainedUsingInstaller = compileInSession freshSession

compileSpecFileRetainedInPlan inputs verifyAll install file prefix =
  requireProduct (compileSpecFileRetainedForWithMode noOutputs ForEmit Incremental [] Artifact.makeOpenObject (Just inputs) verifyAll install (Step file prefix))

compileSpecFileRetainedForWithMode guard policy mode plans makeObject planInputs verifyAll install (Step file prefix) =
  if isNonIncremental mode && verifyAll
    then ioReturn (Left "--no-incremental cannot be combined with -Zincremental-verify-ich")
    else do
      prelude <- case planInputs of
        Nothing -> Artifact.newPlanPrelude
        Just (PlanInputs _ _ previous) -> ioReturn previous
      snapshot <- case policy of
        CheckedArtifacts _ audit witness slot cache -> do
          previous <- stToIO (readSTArray slot 0)
          pins <- stToIO (newSTArray 1 M.empty)
          ioReturn (Just (audit,witness,previous,cache,pins))
        _ -> ioReturn Nothing
      let retained = case planInputs of
            Nothing -> M.empty
            Just (PlanInputs _ previous _) -> previous
          observe memo pins path bytes = do
            digest <- byteArrayDigest bytes
            seen <- stToIO (readSTArray pins 0)
            previous <- providerHit memo path bytes
            let next = M.insert compareString path (digest,bytes,previous) seen
            seq next (stToIO (writeSTArray pins 0 next))
          capture (audit,_,Publications _ published _,memo,pins) = do
            seen <- stToIO (readSTArray pins 0)
            ioReturn (ArtifactSnapshot audit published memo seen)
          -- In a closed plan the Prelude is an input too. Do not let
          -- the old installer repair an absent object or create a pair.
          resolver spec interfaces = case snapshot of
            Just (_,_,Publications True table _,_,_) ->
              let builtin (_,Publication _ iface _ _) =
                    eqString (Artifact.crateId iface) Artifact.builtinCrateIdentity
               in \_ -> ioReturn (case find builtin (M.toList table) of
                    Just (path,_) -> Right path
                    Nothing -> Left "missing installed builtin")
            _ -> case policy of
              CheckedArtifacts (ModulePairs _ _ _) _ _ _ _ ->
                installModulePrelude guard (file : plans) prefix spec interfaces install
              _ -> install
          load = case snapshot of
            Just (_,_,Publications _ _ (Just e),_,_) -> \_ _ _ -> ioReturn (Left e)
            Just (audit,witness,Publications strict published Nothing,memo,pins) ->
              let readImage path = case M.lookup compareString path published of
                    Just (Publication expected iface _ _) -> do
                      current <- Storage.readRaw path
                      case current of
                        Left e -> ioReturn (Left (path ++ ": " ++ e))
                        Right bytes -> do
                          exact <- Storage.sameBytes bytes expected
                          if exact
                            then do
                              observe memo pins path bytes
                              ioReturn (Right iface)
                            else ioReturn (Left (path ++ ": checked artifact changed"))
                    Nothing -> if strict
                      then ioReturn (Left ("unlisted artifact interface " ++ path))
                      else readLegacyDependency prelude (observe memo pins) path
                  contract path = do
                    result <- readImage path
                    observed <- stToIO (readSTArray pins 0)
                    let use iface = case M.lookup compareString path observed of
                          Just (_,_,Just (_,fingerprint)) -> (iface,fingerprint)
                          _ -> Artifact.dependencyContract iface
                    ioReturn (mapEither use result)
                  -- Check transitive pins before exposing the graph to inference.
                  -- A later step may have rebuilt a provider at the same path
                  -- without changing its public contract.
                  checked trail done paths = do
                    result <- Artifact.loadGraphContractRows Nothing contract trail done paths
                    case result of
                      Left message -> ioReturn (Left message)
                      Right rows -> do
                        seen <- stToIO (readSTArray pins 0)
                        let builtin () (path,(iface,_)) =
                              if eqString (Artifact.crateId iface) Artifact.builtinCrateIdentity
                                then mapLeft (\e -> path ++ ": " ++ e) (ArtifactGraph.verifyBuiltin (witness ()) iface)
                                else Right ()
                        ioReturn (do
                          checkProviderPins published seen
                          if audit then foldEither builtin () rows else Right ()
                          Right rows)
               in checked
            Nothing -> Artifact.loadGraphWithPreludeContracts (Just prelude) retained
      decoded <- Crate.readSpec file
      let modules = case policy of
            CheckedArtifacts (ModulePairs _ run _) _ _ _ _ -> run
            _ -> Nothing
          receipt = case policy of
            CheckedArtifacts (ModulePairs root _ slot) _ _ _ _ -> if eqString root file then slot else Nothing
            _ -> Nothing
          stamp = case modules of
            Just (ModuleRun _ (Just _) _ _ _) -> True
            _ -> maybe False (const True) receipt
      loaded <- case decoded of
        Left e -> ioReturn (Left e)
        Right (Crate.SpecRead spec raw) -> do
          result <- Crate.loadDecodedSpec stamp (load [] []) spec
          case (receipt,result) of
            (Just slot,Right (_,parsed,_,Just stamps)) -> do
              plan <- stToIO (readSTArray slot 0)
              let row (src,Crate.SourceStamp name path _ hash) =
                    (name,path,Lexer.sourceSyntaxName (Modules.sourceSyntax src),hash)
              digest <- moduleRequestDigest plan raw (map row (zip parsed stamps))
              stToIO (writeSTArray slot 0 digest)
              ioReturn result
            (Just _,Right _) -> ioReturn (Left "missing checked module input stamps")
            _ -> ioReturn result
      case loaded of
        Left message -> ioReturn (Left message)
        Right (spec, sources, interfaces, stamps) -> do
          let addPrelude = Crate.withPreludeMetadataUsing fst (compose Right fst) (load [] interfaces)
          result <- case (modules,snapshot,decoded) of
            (Just run,Just current,Right (Crate.SpecRead _ raw)) -> do
              dependencies <- addPrelude (resolver spec interfaces) spec sources interfaces
              case dependencies of
                Left e -> ioReturn (Left e)
                Right (resolved,rows) -> do
                  pins <- capture current
                  let implicit = case current of
                        (_,_,Publications strict _ _,_,_) ->
                          not strict && Crate.needsBuiltin (Crate.specMode spec) sources
                            && maybe True (const False) (Crate.builtinProvider fst interfaces)
                  compileModules run guard (file : plans) prefix raw stamps spec sources resolved rows pins implicit
            _ -> compileSourcesRetainedUsingPlanWithMode
                (mapOptional capture snapshot)
                guard
                mode
                (file : plans)
                makeObject
                planInputs
                id
                addPrelude
                verifyAll
                (resolver spec interfaces)
                True
                spec
                sources
                interfaces
                prefix
          case result of
            Left message -> ioReturn (Left message)
            Right (HeaderOnly header) -> ioReturn (Right (HeaderOnly header))
            Right (Produced (CompiledCrate object rows metadata compiler _ paths)) -> case prelude of
              Artifact.PlanPrelude slot -> do
                admitted <- stToIO (readSTArray slot 0)
                let headers = M.union compareString retained admitted
                ioReturn (Right (Produced (CompiledCrate object rows metadata compiler headers paths)))

-- Named script bindings retain their lexical source spelling. Only the
-- outer declaration spine is split: nested lets and lambdas stay in the RHS.
compileExpressionRoot ::
  QueryStorage ->
  String ->
  String ->
  String ->
  Map String String ->
  [(String, Artifact.CrateInterface)] ->
  ([DataDecl], [SClassDecl]) ->
  Inference.LoweredDeclarations ->
  IO (Either CompileError SourceRoot)
compileExpressionRoot storage = compileExpressionRootWithPath storage ""

compileExpressionRootWithPath ::
  QueryStorage ->
  String ->
  String ->
  String ->
  String ->
  Map String String ->
  [(String, Artifact.CrateInterface)] ->
  ([DataDecl], [SClassDecl]) ->
  Inference.LoweredDeclarations ->
  IO (Either CompileError SourceRoot)
compileExpressionRootWithPath storage path identity owner entry names interfaces headers lowered = do
  result <- compileExpressionRootWithPathChecked storage path identity owner entry names interfaces headers lowered
  ioReturn (mapLeft sourceFailureError result)

compileExpressionRootWithPathChecked ::
  QueryStorage ->
  String ->
  String ->
  String ->
  String ->
  Map String String ->
  [(String, Artifact.CrateInterface)] ->
  ([DataDecl], [SClassDecl]) ->
  Inference.LoweredDeclarations ->
  IO (Either SourceFailure SourceRoot)
compileExpressionRootWithPathChecked storage path identity owner entry names interfaces (ownData, ownClasses) lowered =
  let membersByName = map Source.sourceName (Inference.loweredValues lowered)
      symbols = Dependency.symbols (map (\n -> (n, False)) membersByName)
      ids = V.indices (Dependency.symbolNodes symbols)
      moduleRow slot =
        Crate.CompilationModule
          owner
          (Modules.Renamed symbols [] [] [] [] Nothing)
          (Right (R.Global slot))
          (Right Modules.emptyInterface)
          Modules.emptyFrontendMetadata
      -- Script lowering admits exactly these dependency interfaces. Keep that
      -- scope when the checked entry is instantiated, so its imported class
      -- dictionaries remain visible after the source declarations are split.
      reach =
        M.singleton
          owner
          ( Set.fromList
              compareString
              (concatMap (compose Artifact.crateModules snd) interfaces)
          )
      modules slot = Crate.CompilationModules (Modules.Bindings symbols M.empty) [moduleRow slot] reach
      sourceList = if CrateGraph.isRealSourceFile path then [(owner, path)] else []
      spec = Crate.CrateSpec identity owner NoImplicitPrelude sourceList (map fst interfaces) "" ""
   in case lookup eqString entry (zip membersByName ids) of
        Nothing -> ioReturn (Left (SourceCompileError (CompileError Inference "class lowering lost the script entry declaration")))
        Just slot ->
          compilePreparedSourceRootChecked
            storage
            spec
            interfaces
            names
            (FileCrate (modules slot) ownData ownClasses [] (CrateEntry symbols slot) reach (LoweredScript lowered))

finishCompilation :: (SProgram, Map String String) -> Either CompileError Compiler.Compilation
finishCompilation =
  Compiler.finishSolvedCompilation
    E.prepareValidatedSolvedTypes
    ( \program -> do
        constraints <- C.generateProgramPretty program
        solved <- solveGeneratedPretty constraints
        Right (constraints, solved)
    )

-- Private epoch state: old Graph/ScopeIndex values are immutable, while the
-- Store always denotes the CURRENT epoch. Never use an old Session as history.
data Session s = Session Graph ScopeIndex (K.Store s)

data Visit = VisitNode Int | VisitStructural Int | VisitBinding Int

graph :: forall s. Session s -> Graph
graph (Session current scopes store) = current

scopeIndex :: forall s. Session s -> ScopeIndex
scopeIndex (Session current scopes store) = scopes

mkSession :: forall s. Graph -> ScopeIndex -> K.Store s -> Session s
mkSession current scopes store =
  let strict = G.strictGraph current; strictScopes = S.strictScopes scopes
   in seq strict (seq strictScopes (Session strict strictScopes store))

withGraph :: forall s. Graph -> Session s -> Session s
withGraph current (Session old scopes store) = mkSession current scopes store

openSession :: forall s. Solver -> ST s (Session s)
openSession solver =
  stBind
    (K.importIndices (S.structuralParents solver) (S.bindingChildren solver))
    (\store -> stReturn (mkSession (S.graph solver) (S.scopeIndex solver) store))

-- Only this sealed parsed-file route changes initial reverse-index storage.
-- Keep prepare's checks outside the region and its successful graph lazy.
prepareGraph :: Graph -> Either String Graph
prepareGraph input =
  G.bindE
    (G.validateGraph input)
    (\ignored -> prepareValidatedGraph input)

-- Both callers have already validated this unchanged graph. Identity, alias
-- and index admission still happens before opening a session.
prepareValidatedGraph :: Graph -> Either String Graph
prepareValidatedGraph input =
  if L.any (\n -> IM.member n (G.links input)) (IM.keys (G.nodes input))
    then Left "live graph identities cannot also be aliases"
    else
      if L.any (\n -> (n >= G.nextId input)) (IM.keys (G.nodes input))
        then Left "fresh identity counter overlaps graph nodes"
        else
          if L.any (\n -> (n >= G.nextId input)) (IM.keys (G.links input))
            then Left "fresh identity counter overlaps graph aliases"
            else Right (G.canonicalize input)

openPreparedSession :: forall s. Graph -> ST s (Session s)
openPreparedSession canonical =
  stBind
    (K.importIndices IM.empty IM.empty)
    ( \store ->
        stBind
          ( ST.fold
              addInitialNode
              (mkSession canonical (S.indexScopes canonical) store)
              (IM.toList (G.nodes canonical))
          )
          (\prepared -> seq prepared (stReturn prepared))
    )

-- ST.fold first inspects the same node-list spine as prepare's strict fold.
-- Then force the initial state before the node pair, as S.addNode does. The
-- final force above also admits strict graph/scope roots for an empty graph.
addInitialNode :: forall s. Session s -> (Int, Node) -> ST s (Session s)
addInitialNode state entry = seq state (addNode state entry)

freezeSession :: forall s. Session s -> ST s Solver
freezeSession (Session current scopes store) =
  stBind
    (K.freezeIndices store)
    (\(parents, descendants) -> stReturn (S.mkSolver current parents descendants scopes))

readBucket :: forall s. K.Index -> Int -> Session s -> ST s IntSet
readBucket index key (Session current scopes store) = K.readBucket index key store

commit :: forall s. [K.Edit] -> Session s -> ST s (Session s)
commit edits state@(Session current scopes store) =
  stBind (K.commitEdits edits store) (\ignored -> stReturn state)

finish :: forall s. Session s -> ST s (Either String Graph)
finish state = stBind (freezeSession state) (\snapshot -> stReturn (S.finish snapshot))

finishNormalized :: forall s. Session s -> ST s (Either String Solver)
finishNormalized state = stBind (freezeSession state) (\snapshot -> stReturn (S.finishNormalized snapshot))

audit :: forall s. Session s -> ST s (Either String (Session s))
audit state = ST.bindE (finish state) (\checked -> ST.pureE state)

solvePrepared :: Constraints -> Either String Solver
solvePrepared constraints =
  solvePreparedGraph (prepareGraph (C.initialGraph constraints)) constraints

-- This private route is used only immediately after generateProgram succeeds;
-- it has already validated exactly initialGraph. Arbitrary constraints retain
-- solvePrepared's original validation, and final validation is unchanged.
solveGenerated :: Constraints -> Either String Solver
solveGenerated constraints =
  solvePreparedGraph (prepareValidatedGraph (C.initialGraph constraints)) constraints

solveGeneratedPretty :: Constraints -> Either String Solver
solveGeneratedPretty constraints =
  solvePreparedGraphWith G.unifyPretty (prepareValidatedGraph (C.initialGraph constraints)) constraints

solvePreparedGraph :: Either String Graph -> Constraints -> Either String Solver
solvePreparedGraph = solvePreparedGraphWith G.unify

solvePreparedGraphWith ::
  ([(Int, Int)] -> Graph -> Either String Graph) ->
  Either String Graph ->
  Constraints ->
  Either String Solver
solvePreparedGraphWith unifyGraph prepared constraints =
  G.bindE
    prepared
    ( \canonical ->
        runST
          ( stBind
              (openPreparedSession canonical)
              ( \initial ->
                  ST.bindE
                    (solverUnifyUsing unifyGraph (C.equalities constraints) initial)
                    ( \unified ->
                        ST.bindE
                          (evaluateStepsUsing unifyGraph unified (C.solveSteps constraints))
                          finishNormalized
                    )
              )
          )
    )

evaluateStepUsing ::
  forall s.
  ([(Int, Int)] -> Graph -> Either String Graph) ->
  Session s ->
  SolveStep ->
  ST s (Either String (Session s))
evaluateStepUsing unifyGraph state step = case step of
  Instantiate edge -> instantiateClosedUsing unifyGraph (C.fromGen edge) (C.toNode edge) state
  ProjectCase fields -> projectCaseFields fields state

evaluateStepsUsing ::
  forall s.
  ([(Int, Int)] -> Graph -> Either String Graph) ->
  Session s ->
  [SolveStep] ->
  ST s (Either String (Session s))
evaluateStepsUsing unifyGraph initial steps = ST.foldE (evaluateStepUsing unifyGraph) initial steps

addNode :: forall s. Session s -> (Int, Node) -> ST s (Session s)
addNode state (identity, node) =
  commit
    ( L.append
        (L.map (\child -> K.InsertMember K.Structural child identity) (G.children (G.tag node)))
        ( case G.binder node of
            Nothing -> []
            Just parent -> [K.InsertMember K.Binding parent identity]
        )
    )
    state

removeNode :: forall s. Session s -> (Int, Node) -> ST s (Session s)
removeNode state (identity, node) =
  commit
    ( L.append
        (L.map (\child -> K.RemoveMember K.Structural child identity) (G.children (G.tag node)))
        ( case G.binder node of
            Nothing -> []
            Just parent -> [K.RemoveMember K.Binding parent identity]
        )
    )
    state

patchNodeEdges :: forall s. Int -> Node -> Node -> Session s -> ST s (Session s)
patchNodeEdges identity old next state =
  let before = G.children (G.tag old)
      after = G.children (G.tag next)
      sameChildren = L.eqList eqInt before after
      sameBinder = G.equalMaybeInt (G.binder old) (G.binder next)
   in if sameChildren && sameBinder
        then stReturn state
        else
          let structural =
                if sameChildren
                  then []
                  else
                    L.append
                      (L.map (\child -> K.RemoveMember K.Structural child identity) (S.missingChildren before after))
                      (L.map (\child -> K.InsertMember K.Structural child identity) (S.missingChildren after before))
              binding =
                if sameBinder
                  then []
                  else
                    L.append
                      ( case G.binder old of
                          Nothing -> []
                          Just parent -> [K.RemoveMember K.Binding parent identity]
                      )
                      ( case G.binder next of
                          Nothing -> []
                          Just parent -> [K.InsertMember K.Binding parent identity]
                      )
           in commit (L.append structural binding) state

patchIndexedNodes :: forall s. Session s -> [(Int, Node)] -> [(Int, Node)] -> ST s (Session s)
patchIndexedNodes state before after = case before of
  [] -> ST.fold addNode state after
  (n, old) : rest -> case after of
    [] -> ST.fold removeNode state before
    (m, next) : tail ->
      if n < m
        then
          stBind
            (removeNode state (n, old))
            (\following -> patchIndexedNodes following rest after)
        else
          if n > m
            then
              stBind
                (addNode state (m, next))
                (\following -> patchIndexedNodes following before tail)
            else
              stBind
                (patchNodeEdges n old next state)
                (\following -> patchIndexedNodes following rest tail)

componentCanonicalNodesVisit ::
  forall s.
  Session s ->
  IntMap Node ->
  IntSet ->
  [Int] ->
  ST s (Either String (IntMap Node, IntSet))
componentCanonicalNodesVisit state seen scopes pending =
  componentVisitWork state seen scopes (L.map VisitNode pending)

-- Work items defer each index read until its exact position after the old
-- children/binder traversal. Captured bucket roots, never ST actions, supply
-- the subsequent immutable node-ID list. Gen boundaries schedule no reads.
componentVisitWork ::
  forall s.
  Session s ->
  IntMap Node ->
  IntSet ->
  [Visit] ->
  ST s (Either String (IntMap Node, IntSet))
componentVisitWork state seen scopes pending = case pending of
  [] -> ST.pureE (seen, scopes)
  visit : rest -> case visit of
    VisitStructural identity ->
      stBind
        (readBucket K.Structural identity state)
        ( \bucket ->
            componentVisitWork
              state
              seen
              scopes
              (L.append (L.map VisitNode (IS.toList bucket)) rest)
        )
    VisitBinding identity ->
      stBind
        (readBucket K.Binding identity state)
        ( \bucket ->
            componentVisitWork
              state
              seen
              scopes
              (L.append (L.map VisitNode (IS.toList bucket)) rest)
        )
    VisitNode identity ->
      if IM.member identity seen
        then componentVisitWork state seen scopes rest
        else case IM.lookup identity (G.nodes (graph state)) of
          Nothing -> ST.failE ("missing graph node " ++ showInt identity)
          Just node ->
            let boundary = G.isGen (G.tag node)
                connected =
                  if boundary
                    then rest
                    else
                      L.append
                        (L.map VisitNode (G.children (G.tag node)))
                        ( L.append
                            (L.map VisitNode (L.maybeToList (G.binder node)))
                            (VisitStructural identity : VisitBinding identity : rest)
                        )
             in componentVisitWork
                  state
                  (IM.insert identity node seen)
                  (if boundary then IS.insert identity scopes else scopes)
                  connected

unifyProjectionUsing ::
  ([(Int, Int)] -> Graph -> Either String Graph) ->
  [(Int, Int)] ->
  Graph ->
  ScopeIndex ->
  IntMap Node ->
  IntSet ->
  Either String ([(Int, Node)], Rank.MapIndex Node, Int, Graph)
unifyProjectionUsing unifyGraph equations current scopeValue connected boundaries =
  let old = current
   in let scopes = S.projectScopes scopeValue boundaries
       in let selected =
                L.foldlStrict
                  ( \found n ->
                      if IM.member n found then found else IM.insert n (IM.get n (G.nodes old)) found
                  )
                  connected
                  (IM.keys scopes)
           in let originals = IM.toList selected
               in let count = IM.size selected
                   in let forward =
                            Rank.indexMap selected
                       in let backward = forward
                           in let compact = \n -> S.rankIdentity (G.resolve old n) 0 forward
                               in let hiddenRoots =
                                        L.filter
                                          ( \entry ->
                                              case entry of
                                                (n, v) ->
                                                  case G.tag v of
                                                    GGen root -> L.not (IM.member root selected)
                                                    _ -> False
                                          )
                                          originals
                                   in let stubIds = L.range count ((count + L.length hiddenRoots) - 1)
                                       in let stubs =
                                                IM.fromDistinctAscList
                                                  ( L.zip
                                                      ( L.map
                                                          ( \entry ->
                                                              case entry of
                                                                (n, v) -> n
                                                          )
                                                          hiddenRoots
                                                      )
                                                      stubIds
                                                  )
                                           in let existing = S.projectCanonicalNodes forward scopes stubs 0 originals
                                               in let placeholders =
                                                        L.map
                                                          ( \entry ->
                                                              case entry of
                                                                (original, stub) ->
                                                                  (stub, G.mkNode GBot (Just (S.rankIdentity original 0 forward)) Flexible)
                                                          )
                                                          (IM.toList stubs)
                                                   in let local =
                                                            G.mkGraph
                                                              (G.nodesFromDistinctAscList (L.append existing placeholders))
                                                              IM.empty
                                                              (count + L.length hiddenRoots)
                                                       in G.bindE
                                                            ( unifyGraph
                                                                ( L.map
                                                                    ( \entry ->
                                                                        case entry of
                                                                          (a, b) -> (compact a, compact b)
                                                                    )
                                                                    equations
                                                                )
                                                                local
                                                            )
                                                            ( \solved ->
                                                                G.bindE
                                                                  ( G.mapE_
                                                                      ( \stub ->
                                                                          G.check
                                                                            ( S.matchesNode (G.nodes solved) stub (G.nodeAt local stub)
                                                                                && (G.resolve solved stub == stub)
                                                                            )
                                                                            "local unification changed a hidden scope root"
                                                                      )
                                                                      (IM.elems stubs)
                                                                  )
                                                                  ( \checkedStubs ->
                                                                      G.bindE
                                                                        (G.mapE_ (S.checkPreservedScope old solved forward scopes) originals)
                                                                        ( \checkedScopes ->
                                                                            Right (originals, backward, count, solved)
                                                                        )
                                                                  )
                                                            )

-- This is the same ascending filtered view as toList followed by filter, but
-- constructs its list spine once and leaves unselected Node payloads lazy.
projectedOriginalNodes :: Int -> IntMap Node -> [(Int, Node)]
projectedOriginalNodes count nodes =
  IM.foldrWithKey
    (\n node rest -> if n < count then (n, node) : rest else rest)
    []
    nodes

restoreProjectionPlan ::
  Graph ->
  [(Int, Node)] ->
  Rank.MapIndex Node ->
  Int ->
  Graph ->
  Either String (Graph, [(Int, Node)], [(Int, Node)])
restoreProjectionPlan current originals backward count solved =
  G.bindE
    (G.mapE (S.restoreAliases backward) (IM.toList (G.links solved)))
    ( \aliases ->
        let originalGraph = current
         in let withAliases =
                  G.mkGraph
                    (G.nodes originalGraph)
                    (IM.union (IM.fromDistinctAscList aliases) (G.links originalGraph))
                    (G.nextId originalGraph)
             in G.bindE
                  ( S.restoreProjectedNodes
                      withAliases
                      backward
                      0
                      originals
                      (projectedOriginalNodes count (G.nodes solved))
                  )
                  ( \restored ->
                      case S.projectionChanges originals restored of
                        (removedNodes, changedNodes, deleted) ->
                          let retained =
                                L.foldlStrict (\ns -> \n -> IM.delete n ns) (G.nodes originalGraph) deleted
                           in let updated =
                                    L.foldlStrict
                                      ( \ns ->
                                          \entry ->
                                            case entry of
                                              (n, v) -> G.insertNodeMap n v ns
                                      )
                                      retained
                                      changedNodes
                               in let patched = G.mkGraph updated (G.links withAliases) (G.nextId originalGraph)
                                   in Right (patched, removedNodes, changedNodes)
                  )
    )

restoreProjection ::
  forall s.
  Session s ->
  [(Int, Node)] ->
  Rank.MapIndex Node ->
  Int ->
  Graph ->
  ST s (Either String (Session s))
restoreProjection state originals backward count solved =
  ST.bindE
    (stReturn (restoreProjectionPlan (graph state) originals backward count solved))
    ( \(patched, removed, changed) ->
        stBind
          (patchIndexedNodes state removed changed)
          (\indexed -> ST.pureE (withGraph patched indexed))
    )

unifyDistinctUsing ::
  forall s.
  ([(Int, Int)] -> Graph -> Either String Graph) ->
  [(Int, Int)] ->
  Session s ->
  ST s (Either String (Session s))
unifyDistinctUsing unifyGraph equations state =
  ST.bindE
    ( componentCanonicalNodesVisit
        state
        IM.empty
        IS.empty
        (L.map (G.resolve (graph state)) (L.concatMap G.equationNodes equations))
    )
    ( \(connected, boundaries) ->
        ST.bindE
          (stReturn (unifyProjectionUsing unifyGraph equations (graph state) (scopeIndex state) connected boundaries))
          ( \(originals, backward, count, solved) ->
              restoreProjection state originals backward count solved
          )
    )

solverUnify :: forall s. [(Int, Int)] -> Session s -> ST s (Either String (Session s))
solverUnify = solverUnifyUsing G.unify

solverUnifyUsing ::
  forall s.
  ([(Int, Int)] -> Graph -> Either String Graph) ->
  [(Int, Int)] ->
  Session s ->
  ST s (Either String (Session s))
solverUnifyUsing unifyGraph equations state =
  let old = graph state
      canonical = L.map (\(a, b) -> (G.resolve old a, G.resolve old b)) equations
   in ST.bindE
        ( stReturn
            ( G.mapE_
                (\n -> G.check (IM.member n (G.nodes old)) ("missing graph node " ++ showInt n))
                (L.concatMap G.equationNodes canonical)
            )
        )
        ( \checked ->
            let pending = L.filter (\(a, b) -> L.not (a == b)) canonical
             in case pending of
                  [] -> ST.pureE state
                  first : rest -> unifyDistinctUsing unifyGraph pending state
        )

expanded ::
  forall s.
  Int ->
  Int ->
  Session s ->
  ST s (Either String (Int, IntMap Int, [(Int, Int)], Session s))
expanded source target state =
  ST.bindE
    (expandedGraph source target state)
    ( \(root, copies, frontier, next) ->
        let fresh = S.allocatedNodes (G.nextId (graph state)) (G.nextId next) (G.nodes next)
         in stBind
              (ST.fold addNode (withGraph next state) fresh)
              (\indexed -> ST.pureE (root, copies, frontier, indexed))
    )

-- This result is a Graph, never a Session with incomplete reverse indexes.
expandedGraph ::
  forall s.
  Int ->
  Int ->
  Session s ->
  ST s (Either String (Int, IntMap Int, [(Int, Int)], Graph))
expandedGraph source target state =
  let old = graph state
   in case IM.lookup (G.resolve old source) (G.nodes old) of
        Nothing -> ST.failE "missing instance source"
        Just sourceNode ->
          if L.not (G.isGen (G.tag sourceNode))
            then ST.failE "instance source must be a gen node"
            else case IM.lookup (G.resolve old target) (G.nodes old) of
              Nothing -> ST.failE "missing instance target"
              Just targetNode -> case G.binder targetNode of
                Nothing -> ST.failE "instance target has no binder"
                Just destination ->
                  ST.bindE
                    (stReturn (G.expandWithScopes (S.scopeIntervals (scopeIndex state)) source destination old))
                    ( \((root, copies, frontier), next) ->
                        ST.pureE (root, copies, frontier, next)
                    )

projectFieldUsing ::
  forall s.
  (Int -> Int -> Graph -> Either String (IntMap Int, Graph)) ->
  Int ->
  Int ->
  Session s ->
  ST s (Either String (IntMap Int, Session s))
projectFieldUsing materialize source destination state =
  let old = graph state; target = G.resolve old destination
   in ST.bindE
        (stReturn (materialize source target old))
        ( \(copies, next) ->
            let fresh = S.allocatedNodes (G.nextId old) (G.nextId next) (G.nodes next)
             in stBind
                  (removeNode state (target, G.nodeAt old target))
                  ( \removed ->
                      stBind
                        (ST.fold addNode removed ((target, G.nodeAt next target) : fresh))
                        (\indexed -> ST.pureE (copies, withGraph next indexed))
                  )
        )

projectCaseFields :: forall s. [(Int, Int)] -> Session s -> ST s (Either String (Session s))
projectCaseFields fields state =
  let current = graph state
   in ST.bindE
        ( stReturn
            ( G.mapE
                ( \(source, destination) ->
                    G.bindE
                      (G.require current destination)
                      ( \proxy ->
                          G.bindE
                            ( G.check
                                ( case G.tag proxy of
                                    GGen root ->
                                      G.resolve current root
                                        == G.resolve current source
                                        && L.not (G.underBinder current source destination)
                                    _ -> False
                                )
                                "pattern projection requires its original external-root proxy"
                            )
                            ( \checked ->
                                G.bindE
                                  (G.knownFieldInterface current source)
                                  (\eligible -> Right (if eligible then Just (source, destination) else Nothing))
                            )
                      )
                )
                fields
            )
        )
        ( \classified -> case L.catMaybes classified of
            [] -> ST.pureE state
            selected ->
              ST.bindE
                ( ST.foldE
                    ( \currentState (source, destination) ->
                        ST.bindE
                          (projectFieldUsing G.materializeFieldIn source destination currentState)
                          (\answer -> ST.pureE (L.snd answer))
                    )
                    state
                    selected
                )
                audit
        )

freshBottomGraft :: forall s. Int -> Int -> Int -> [(Int, Int)] -> Session s -> ST s (Maybe (Session s))
freshBottomGraft first originalTarget root frontier solver =
  let current = graph solver; target = G.resolve current originalTarget
   in if L.not (L.null frontier) || target >= first || root < first || root == target
        then stReturn Nothing
        else case IM.lookup target (G.nodes current) of
          Nothing -> stReturn Nothing
          Just old -> case G.tag old of
            GBot -> freshBottomGraftKind first target root old Star solver
            GBotK kind -> freshBottomGraftKind first target root old kind solver
            _ -> stReturn Nothing

freshBottomGraftKind :: forall s. Int -> Int -> Int -> Node -> Kind -> Session s -> ST s (Maybe (Session s))
freshBottomGraftKind first target root old kind solver =
  let current = graph solver
      directGen = case G.binder old of
        Nothing -> False
        Just parent -> case IM.lookup parent (G.nodes current) of
          Just node -> G.isGen (G.tag node) && G.equalFlag (G.flag node) Flexible
          Nothing -> False
   in if L.not (S.green current target) || L.not directGen
        then stReturn Nothing
        else
          stBind
            (readBucket K.Binding target solver)
            ( \targetChildren ->
                if L.not (IS.null targetChildren)
                  then stReturn Nothing
                  else case IM.lookup root (G.nodes current) of
                    Nothing -> stReturn Nothing
                    Just source ->
                      if L.not (G.equalFlag (G.flag source) Flexible)
                        || L.not (G.equalMaybeInt (G.binder source) (G.binder old))
                        then stReturn Nothing
                        else
                          let fresh = S.allocatedNodes first (G.nextId current) (G.nodes current)
                              identities = IS.fromList (L.map L.fst fresh)
                              closed = \(identity, node) ->
                                L.not (G.isGen (G.tag node))
                                  && L.all (\child -> IS.member child identities) (G.children (G.tag node))
                                  && ( if identity == root
                                         then True
                                         else case G.binder node of
                                           Nothing -> False
                                           Just parent -> IS.member parent identities
                                     )
                           in if L.not
                                ( IS.member root identities
                                    && L.all closed fresh
                                    && S.preparedFragmentCheck first root (G.binder old) fresh (G.nextId current)
                                )
                                then stReturn Nothing
                                else case G.kindAt current root of
                                  Left _ -> stReturn Nothing
                                  Right sourceKind ->
                                    if L.not (G.equalKind sourceKind kind)
                                      then stReturn Nothing
                                      else
                                        let image = \identity -> if identity == root then target else identity
                                            mergedTag = if G.isBottom (G.tag source) then G.tag old else G.tag source
                                            replacement =
                                              G.mkNode
                                                (G.mapTag image mergedTag)
                                                (G.binder old)
                                                (G.flag old)
                                            descendants =
                                              L.map
                                                ( \(identity, node) ->
                                                    ( identity,
                                                      G.mkNode
                                                        (G.mapTag image (G.tag node))
                                                        (G.mapMaybeInt image (G.binder node))
                                                        (G.flag node)
                                                    )
                                                )
                                                (L.filter (\(identity, _) -> identity /= root) fresh)
                                            updated =
                                              G.insertNodeMap
                                                target
                                                replacement
                                                ( IM.union
                                                    (G.nodesFromDistinctAscList descendants)
                                                    (IM.delete root (G.nodes current))
                                                )
                                            next =
                                              G.mkGraph
                                                updated
                                                (IM.insert root target (G.links current))
                                                (G.nextId current)
                                            before = ((target, old) : fresh)
                                            after = ((target, replacement) : descendants)
                                         in stBind
                                              (patchIndexedNodes solver before after)
                                              (\indexed -> stReturn (Just (withGraph next indexed)))
            )

groundGraft :: forall s. Int -> Int -> Session s -> ST s (Maybe (Session s))
groundGraft source destination solver =
  let current = graph solver
   in let target = G.resolve current destination
       in case IM.lookup target (G.nodes current) of
            Nothing -> stReturn Nothing
            Just old ->
              case G.tag old of
                GBot -> groundGraftKind source target old Star solver
                GBotK kind -> groundGraftKind source target old kind solver
                _ -> stReturn Nothing

groundGraftKind :: forall s. Int -> Int -> Node -> Kind -> Session s -> ST s (Maybe (Session s))
groundGraftKind source target old kind solver =
  let current = graph solver
   in if L.not (S.green current target)
        then stReturn Nothing
        else case IM.lookup (G.resolve current source) (G.nodes current) of
          Nothing -> stReturn Nothing
          Just sourceNode ->
            case G.tag sourceNode of
              GGen originalRoot ->
                let root = G.resolve current originalRoot
                 in case S.groundNodes current IS.empty [root] of
                      Nothing -> stReturn Nothing
                      Just originals ->
                        case G.kindAt current root of
                          Left message -> stReturn Nothing
                          Right sourceKind ->
                            if L.not (G.equalKind sourceKind kind)
                              then stReturn Nothing
                              else
                                let descendants = IS.toList (IS.delete root originals)
                                 in let count = L.length descendants
                                     in let copies =
                                              IM.insert
                                                root
                                                target
                                                ( IM.fromDistinctAscList
                                                    ( L.zip
                                                        descendants
                                                        ( L.range
                                                            (G.nextId current)
                                                            ((G.nextId current + count) - 1)
                                                        )
                                                    )
                                                )
                                         in let image = \n -> IM.get (G.resolve current n) copies
                                             in let replacement =
                                                      G.mkNode
                                                        (G.mapTag image (G.tag (G.nodeAt current root)))
                                                        (G.binder old)
                                                        (G.flag old)
                                                 in let fresh =
                                                          L.map
                                                            ( \n ->
                                                                ( image n,
                                                                  G.mkNode
                                                                    (G.mapTag image (G.tag (G.nodeAt current n)))
                                                                    (Just target)
                                                                    Rigid
                                                                )
                                                            )
                                                            descendants
                                                     in let next =
                                                              G.mkGraph
                                                                ( G.insertNodeMap
                                                                    target
                                                                    replacement
                                                                    ( IM.union
                                                                        (G.nodesFromDistinctAscList fresh)
                                                                        (G.nodes current)
                                                                    )
                                                                )
                                                                (G.links current)
                                                                (G.nextId current + count)
                                                         in stBind
                                                              (removeNode solver (target, old))
                                                              ( \removed ->
                                                                  stBind
                                                                    (ST.fold addNode removed ((target, replacement) : fresh))
                                                                    (\indexed -> stReturn (Just (withGraph next indexed)))
                                                              )
              _ -> stReturn Nothing

-- Exact seed groundGraft guard: a flexible chain must reach a Gen. Unlike a
-- general permission query, a known bottom needs no inertness index, and a
-- missing binder is not a S.green graft destination.

allST :: forall s a. (a -> ST s Bool) -> [a] -> ST s Bool
allST predicate values = case values of
  [] -> stReturn True
  value : rest ->
    stBind
      (predicate value)
      (\accepted -> if accepted then allST predicate rest else stReturn False)

frontierGraftSource :: forall s. Int -> Int -> Int -> IntSet -> Session s -> (Int, Int) -> ST s Bool
frontierGraftSource first target destination identities state pair =
  stBind
    (frontierGraftSourceShape first target destination identities state pair)
    (\shape -> if shape then stReturn (S.sameGraftKinds (graph state) [pair]) else stReturn False)

frontierGraftSourceShape :: forall s. Int -> Int -> Int -> IntSet -> Session s -> (Int, Int) -> ST s Bool
frontierGraftSourceShape first target destination identities state (original, proxy) =
  let current = graph state
   in if original < first && original /= target && IS.member proxy identities
        then case IM.lookup original (G.nodes current) of
          Nothing -> stReturn False
          Just source -> case IM.lookup proxy (G.nodes current) of
            Nothing -> stReturn False
            Just copy ->
              if L.not
                ( L.not (G.isGen (G.tag source))
                    && G.isBottom (G.tag copy)
                    && (L.not (G.isBottom (G.tag source)) || G.equalTag (G.tag source) (G.tag copy))
                    && G.equalFlag (G.flag copy) Flexible
                    && G.equalMaybeInt (G.binder copy) (Just destination)
                )
                then stReturn False
                else
                  stBind
                    (readBucket K.Binding proxy state)
                    ( \children ->
                        if L.not (IS.null children)
                          then stReturn False
                          else
                            stBind
                              (readBucket K.Structural proxy state)
                              ( \parents ->
                                  stReturn
                                    ( L.all (\parent -> parent >= first) (IS.toList parents)
                                        && IS.notMember target (G.reachableVisit current IS.empty [original])
                                        && ( case G.binder source of
                                               Nothing -> False
                                               Just parent -> case IM.lookup parent (G.nodes current) of
                                                 Nothing -> False
                                                 Just scope ->
                                                   G.isGen (G.tag scope)
                                                     && G.equalFlag (G.flag scope) Flexible
                                                     && S.scopeContains (scopeIndex state) parent destination
                                           )
                                    )
                              )
                    )
        else stReturn False

frontierIdentityGraft :: forall s. Int -> Int -> Int -> [(Int, Int)] -> Session s -> ST s (Maybe (Session s))
frontierIdentityGraft first originalTarget root frontier state =
  let current = graph state; target = G.resolve current originalTarget
   in case frontier of
        [(original, proxy)] ->
          if original /= target || proxy /= root || root < first || target >= first
            then stReturn Nothing
            else case IM.lookup target (G.nodes current) of
              Nothing -> stReturn Nothing
              Just old -> case G.binder old of
                Nothing -> stReturn Nothing
                Just destination -> case IM.lookup destination (G.nodes current) of
                  Nothing -> stReturn Nothing
                  Just scope -> case S.allocatedNodes first (G.nextId current) (G.nodes current) of
                    [(identity, copy)] ->
                      if identity
                        /= root
                        || G.isGen (G.tag old)
                        || L.not
                          ( G.isGen (G.tag scope)
                              && G.equalFlag (G.flag scope) Flexible
                              && G.isBottom (G.tag copy)
                              && G.equalFlag (G.flag copy) Flexible
                              && G.equalMaybeInt (G.binder copy) (Just destination)
                              && (L.not (G.isBottom (G.tag old)) || G.equalTag (G.tag old) (G.tag copy))
                          )
                        then stReturn Nothing
                        else
                          stBind
                            (readBucket K.Structural root state)
                            ( \parents ->
                                if L.not (IS.null parents)
                                  then stReturn Nothing
                                  else
                                    stBind
                                      (readBucket K.Binding root state)
                                      ( \children ->
                                          if L.not
                                            ( IS.null children
                                                && S.preparedFragmentCheck first root (Just destination) [(root, copy)] (G.nextId current)
                                            )
                                            then stReturn Nothing
                                            else case G.kindAt current target of
                                              Left _ -> stReturn Nothing
                                              Right kind -> case G.kindAt current root of
                                                Left _ -> stReturn Nothing
                                                Right proxyKind ->
                                                  if L.not (G.equalKind kind proxyKind)
                                                    then stReturn Nothing
                                                    else
                                                      let next =
                                                            G.mkGraph
                                                              (IM.delete root (G.nodes current))
                                                              (IM.insert root target (G.links current))
                                                              (G.nextId current)
                                                       in stBind
                                                            (patchIndexedNodes state [(root, copy)] [])
                                                            (\indexed -> stReturn (Just (withGraph next indexed)))
                                      )
                            )
                    _ -> stReturn Nothing
        _ -> stReturn Nothing

frontierBottomGraft :: forall s. Int -> Int -> Int -> [(Int, Int)] -> Session s -> ST s (Maybe (Session s))
frontierBottomGraft first originalTarget root frontier state =
  let current = graph state; target = G.resolve current originalTarget
   in case IM.lookup target (G.nodes current) of
        Nothing -> stReturn Nothing
        Just old -> case G.binder old of
          Nothing -> stReturn Nothing
          Just destination -> case IM.lookup destination (G.nodes current) of
            Nothing -> stReturn Nothing
            Just scope ->
              if L.null frontier
                || target
                >= first
                || root
                < first
                || L.not
                  ( G.isBottom (G.tag old)
                      && G.equalFlag (G.flag old) Flexible
                      && G.isGen (G.tag scope)
                      && G.equalFlag (G.flag scope) Flexible
                  )
                then stReturn Nothing
                else
                  stBind
                    (readBucket K.Binding target state)
                    ( \children ->
                        if L.not (IS.null children)
                          then stReturn Nothing
                          else frontierBottomGraftIn first target destination root old frontier state
                    )

frontierBottomGraftIn :: forall s. Int -> Int -> Int -> Int -> Node -> [(Int, Int)] -> Session s -> ST s (Maybe (Session s))
frontierBottomGraftIn first target destination root old frontier solver =
  let current = graph solver
      fresh = S.allocatedNodes first (G.nextId current) (G.nodes current)
      identities = IS.fromList (L.map L.fst fresh)
      proxies = IM.fromList (L.map (\(original, proxy) -> (proxy, original)) frontier)
      closed = \(identity, node) ->
        L.not (G.isGen (G.tag node))
          && L.all (\child -> IS.member child identities) (G.children (G.tag node))
          && ( case G.binder node of
                 Nothing -> False
                 Just parent -> parent == destination || IS.member parent identities
             )
      rootOriginal = IM.lookup root proxies
      rootAllowed = case rootOriginal of
        Nothing -> True
        Just original ->
          original
            < target
            && L.length fresh
            == 1
            && ( case IM.lookup original (G.nodes current) of
                   Nothing -> False
                   Just node -> L.not (G.isBottom (G.tag node)) || G.equalTag (G.tag node) (G.tag old)
               )
   in if L.not
        ( IS.member root identities
            && IM.size proxies
            == L.length frontier
            && rootAllowed
            && L.all closed fresh
            && G.equalMaybeInt (G.binder (G.nodeAt current root)) (Just destination)
            && G.equalFlag (G.flag (G.nodeAt current root)) Flexible
            && S.preparedFragmentCheck first root (Just destination) fresh (G.nextId current)
        )
        then stReturn Nothing
        else
          stBind
            (allST (frontierGraftSource first target destination identities solver) frontier)
            ( \sourcesOkay ->
                if L.not sourcesOkay
                  then stReturn Nothing
                  else case G.kindAt current root of
                    Left _ -> stReturn Nothing
                    Right kind -> case G.kindAt current target of
                      Left _ -> stReturn Nothing
                      Right expected ->
                        if L.not (G.equalKind kind expected)
                          then stReturn Nothing
                          else
                            stBind
                              ( case rootOriginal of
                                  Nothing -> stReturn IS.empty
                                  Just ignored -> readBucket K.Structural target solver
                              )
                              ( \capturedParents ->
                                  let aliases = case rootOriginal of
                                        Nothing -> IM.insert root target proxies
                                        Just original -> IM.insert target original proxies
                                      image = \identity -> IM.findWithDefault identity identity aliases
                                      rewrite = \node ->
                                        G.mkNode
                                          (G.mapTag image (G.tag node))
                                          (G.mapMaybeInt image (G.binder node))
                                          (G.flag node)
                                      descendants =
                                        L.map
                                          (\(identity, node) -> (identity, rewrite node))
                                          (L.filter (\(identity, _) -> IM.notMember identity aliases) fresh)
                                      parents = case rootOriginal of
                                        Nothing -> []
                                        Just _ ->
                                          L.map
                                            (\identity -> (identity, G.nodeAt current identity))
                                            (IS.toList capturedParents)
                                      replacement = case rootOriginal of
                                        Just _ -> []
                                        Nothing ->
                                          [ ( target,
                                              G.mkNode
                                                (G.mapTag image (G.tag (G.nodeAt current root)))
                                                (G.binder old)
                                                (G.flag old)
                                            )
                                          ]
                                      before = IM.fromList (L.append ((target, old) : fresh) parents)
                                      after =
                                        IM.fromList
                                          ( L.append
                                              replacement
                                              (L.append descendants (L.map (\(identity, node) -> (identity, rewrite node)) parents))
                                          )
                                      removed =
                                        L.foldlStrict
                                          (\nodes identity -> IM.delete identity nodes)
                                          (G.nodes current)
                                          (IM.keys aliases)
                                      next =
                                        G.mkGraph
                                          (IM.union after removed)
                                          (IM.union aliases (G.links current))
                                          (G.nextId current)
                                      beforeEntries = IM.toList before
                                      afterEntries = IM.toList after
                                   in stBind
                                        (patchIndexedNodes solver beforeEntries afterEntries)
                                        (\indexed -> stReturn (Just (withGraph next indexed)))
                              )
            )

congruentExpansionGraft :: forall s. Int -> Int -> Int -> [(Int, Int)] -> Session s -> ST s (Maybe (Session s))
congruentExpansionGraft first originalTarget root frontier solver =
  let current = graph solver
      target = G.resolve current originalTarget
      fresh = S.allocatedNodes first (G.nextId current) (G.nodes current)
      identities = IS.fromList (L.map L.fst fresh)
      proxies = IM.fromList (L.map (\(original, proxy) -> (proxy, original)) frontier)
   in case IM.lookup target (G.nodes current) of
        Nothing -> stReturn Nothing
        Just old -> case G.binder old of
          Nothing -> stReturn Nothing
          Just destination -> case IM.lookup destination (G.nodes current) of
            Nothing -> stReturn Nothing
            Just scope ->
              if L.not
                ( G.isGen (G.tag scope)
                    && G.equalFlag (G.flag scope) Flexible
                    && L.all
                      ( \(identity, node) ->
                          L.not (G.isGen (G.tag node))
                            && L.all (\child -> IS.member child identities) (G.children (G.tag node))
                            && (case G.binder node of Nothing -> False; Just parent -> parent == destination || IS.member parent identities)
                      )
                      fresh
                )
                then stReturn Nothing
                else case S.congruentExpansionMap current first proxies [(root, target)] of
                  Nothing -> stReturn Nothing
                  Just images ->
                    if IM.size images
                      /= L.length fresh
                      || L.not (S.preparedFragmentCheck first root (Just destination) fresh (G.nextId current))
                      then stReturn Nothing
                      else
                        stBind
                          (allST (frontierGraftSourceShape first target destination identities solver) frontier)
                          ( \sourcesOkay ->
                              if L.not sourcesOkay
                                then stReturn Nothing
                                else
                                  let image = \identity -> IM.findWithDefault identity identity images
                                      permitted = \identity -> G.equalFlag (G.flag (G.nodeAt current identity)) Rigid || S.green current identity
                                      exact = \(identity, node) ->
                                        if IM.member identity proxies
                                          then True
                                          else
                                            let destination = IM.get identity images; old = G.nodeAt current destination
                                             in G.equalMaybeInt (G.mapMaybeInt image (G.binder node)) (G.binder old)
                                                  && (G.equalFlag (G.flag node) Flexible || G.equalFlag (G.flag old) Rigid)
                                                  && permitted identity
                                                  && permitted destination
                                                  && ( if G.isBottom (G.tag node)
                                                         then S.green current identity
                                                         else G.equalTag (G.mapTag image (G.tag node)) (G.tag old)
                                                     )
                                   in if L.not (L.all exact fresh)
                                        || L.not (S.sameGraftKinds current (IM.toList images))
                                        then stReturn Nothing
                                        else
                                          let remaining = L.foldlStrict (\nodes identity -> IM.delete identity nodes) (G.nodes current) (IM.keys images)
                                              next = G.mkGraph remaining (IM.union images (G.links current)) (G.nextId current)
                                              removed = fresh
                                           in stBind
                                                (patchIndexedNodes solver removed [])
                                                (\indexed -> stReturn (Just (withGraph next indexed)))
                          )

expansionBottomGraft :: forall s. Int -> Int -> Int -> [(Int, Int)] -> Session s -> ST s (Maybe (Session s))
expansionBottomGraft first target root frontier state =
  stBind
    ( if L.null frontier
        then freshBottomGraft first target root frontier state
        else
          stBind
            (frontierIdentityGraft first target root frontier state)
            ( \answer -> case answer of
                Just grafted -> stReturn (Just grafted)
                Nothing -> frontierBottomGraft first target root frontier state
            )
    )
    ( \direct -> case direct of
        Just grafted -> stReturn (Just grafted)
        Nothing -> congruentExpansionGraft first target root frontier state
    )

-- The owned expansion is connected through its copied root and has no Gen
-- boundary. Visit old components using their complete old Store, then add
-- fresh nodes directly to the same ascending projection used by solverUnify.
expandedFallbackPlanUsing ::
  forall s.
  ([(Int, Int)] -> Graph -> Either String Graph) ->
  [(Int, Int)] ->
  Session s ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  ST s (Either String (Graph, [(Int, Node)], [(Int, Node)]))
expandedFallbackPlanUsing unifyGraph equations state current first fresh =
  let canonical = L.map (\(a, b) -> (G.resolve current a, G.resolve current b)) equations
   in ST.bindE
        ( stReturn
            ( G.mapE_
                (\n -> G.check (IM.member n (G.nodes current)) ("missing graph node " ++ showInt n))
                (L.concatMap G.equationNodes canonical)
            )
        )
        ( \checked ->
            let pending = L.filter (\(a, b) -> L.not (a == b)) canonical
             in case pending of
                  [] -> ST.pureE (current, [], [])
                  head : tail ->
                    ST.bindE
                      ( componentCanonicalNodesVisit
                          state
                          IM.empty
                          IS.empty
                          ( L.append
                              (L.filter (\n -> n < first) (L.concatMap G.equationNodes pending))
                              (S.expandedOldSeeds first fresh)
                          )
                      )
                      ( \(connected, boundaries) ->
                          stReturn
                            ( G.bindE
                                ( unifyProjectionUsing
                                    unifyGraph
                                    pending
                                    current
                                    (scopeIndex state)
                                    (IM.union connected (G.nodesFromDistinctAscList fresh))
                                    boundaries
                                )
                                ( \(originals, backward, count, solved) ->
                                    restoreProjectionPlan current originals backward count solved
                                )
                            )
                      )
        )

-- Restoration introduces no new real identities. Its removed list contains
-- every changed or deleted node, and changed contains the replacements.
-- Reuse the exact original payload for unchanged fresh nodes, including
-- descendants absent from changed; never query the patched map again.
survivingFreshFromDelta ::
  [(Int, Node)] ->
  [(Int, Node)] ->
  [(Int, Node)] ->
  [(Int, Node)]
survivingFreshFromDelta fresh removed changed = case fresh of
  [] -> []
  entry@(n, node) : rest -> case removed of
    [] -> fresh
    (m, old) : following ->
      if m < n
        then survivingFreshFromDelta fresh following changed
        else
          if n < m
            then entry : survivingFreshFromDelta rest removed changed
            else changedFreshFromDelta n rest following changed

changedFreshFromDelta ::
  Int ->
  [(Int, Node)] ->
  [(Int, Node)] ->
  [(Int, Node)] ->
  [(Int, Node)]
changedFreshFromDelta identity fresh removed changed = case changed of
  [] -> survivingFreshFromDelta fresh removed []
  entry@(n, node) : rest ->
    if n < identity
      then changedFreshFromDelta identity fresh removed rest
      else
        if n == identity
          then entry : survivingFreshFromDelta fresh removed rest
          else survivingFreshFromDelta fresh removed changed

unifyExpandedFallbackUsing ::
  forall s.
  ([(Int, Int)] -> Graph -> Either String Graph) ->
  [(Int, Int)] ->
  Session s ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  ST s (Either String (Session s))
unifyExpandedFallbackUsing unifyGraph equations state current first fresh =
  stBind
    (expandedFallbackPlanUsing unifyGraph equations state current first fresh)
    ( \answer -> case answer of
        -- Legacy expansion already published fresh edges before a rejection.
        -- Preserve that failure epoch, including callers' old Store handles.
        Left message ->
          stBind
            (ST.fold addNode (withGraph current state) fresh)
            (\indexed -> ST.failE message)
        Right (patched, removed, changed) ->
          stBind
            ( patchIndexedNodes
                state
                (L.filter (\(n, v) -> n < first) removed)
                (L.filter (\(n, v) -> n < first) changed)
            )
            -- The old leading lookup forced mkGraph before any publication,
            -- even when all fresh identities were deleted. Keep that boundary.
            ( \oldIndexed ->
                seq
                  patched
                  ( stBind
                      ( ST.fold
                          addNode
                          oldIndexed
                          (survivingFreshFromDelta fresh removed changed)
                      )
                      (\indexed -> ST.pureE (withGraph patched indexed))
                  )
            )
    )

instantiateWithFreshBottomUsing ::
  forall s.
  ([(Int, Int)] -> Graph -> Either String Graph) ->
  Int ->
  Int ->
  Session s ->
  ST s (Either String (Session s))
instantiateWithFreshBottomUsing unifyGraph source target state =
  ST.bindE
    (expandedGraph source target state)
    ( \(root, copies, frontier, current) ->
        let first = G.nextId (graph state)
            fresh = S.allocatedNodes first (G.nextId current) (G.nodes current)
            oldTarget = G.resolve current target
            equations = L.append frontier [(root, target)]
            ordinary =
              stBind
                (ST.fold addNode (withGraph current state) fresh)
                ( \next ->
                    stBind
                      (expansionBottomGraft first target root frontier next)
                      ( \answer -> case answer of
                          Just grafted -> ST.pureE grafted
                          Nothing -> solverUnifyUsing unifyGraph equations next
                      )
                )
         in case fresh of
              [] -> ordinary
              head : tail ->
                seq
                  (G.strictGraph current)
                  ( seq
                      (S.strictScopes (scopeIndex state))
                      ( seq
                          (S.forceExpansionEdges fresh)
                          ( if root
                              >= first
                              && root
                              < G.nextId current
                              && oldTarget
                              < first
                              && S.fallbackStageEligible first root oldTarget frontier current
                              && L.all (\(n, v) -> L.not (G.isGen (G.tag v))) fresh
                              && S.fallbackPrefixRejected
                                current
                                first
                                (IM.fromList (L.map (\(original, proxy) -> (proxy, original)) frontier))
                                [(root, oldTarget)]
                              then unifyExpandedFallbackUsing unifyGraph equations state current first fresh
                              else ordinary
                          )
                      )
                  )
    )

instantiateClosed :: forall s. Int -> Int -> Session s -> ST s (Either String (Session s))
instantiateClosed = instantiateClosedUsing G.unify

instantiateClosedUsing ::
  forall s.
  ([(Int, Int)] -> Graph -> Either String Graph) ->
  Int ->
  Int ->
  Session s ->
  ST s (Either String (Session s))
instantiateClosedUsing unifyGraph source target state =
  stBind
    (groundGraft source target state)
    ( \answer -> case answer of
        Just grafted -> ST.pureE grafted
        Nothing ->
          if S.groundInstance (graph state) source target
            then ST.pureE state
            else instantiateWithFreshBottomUsing unifyGraph source target state
    )

-- Project the final checked groups with their actual owners and slots.
-- Compare the selected exports before legacy interface normalization.
projectRoots spec interfaces sources file@(FileCrate (Crate.CompilationModules (Modules.Bindings original table) units _) ownData ownClasses instances entry reach input) contracts rows = do
  let package = specIdentity spec
      symbols = Source.contractSymbols contracts
      scope = Source.checkedScope contracts
      owned unit = map (\b -> (V.toInt (Dependency.boundId b),Crate.compilationName unit)) (Crate.compilationBindings unit)
      definitions = IM.fromList (concatMap owned units)
      instanceOwners unit = map (\_ -> Crate.compilationName unit) (Modules.resolvedInstances (Crate.compilationContents unit))
      localOwners = concatMap instanceOwners units
      instanceSlot pkg who (key,inst) = do
        ensure (eqString key (Artifact.instanceName pkg who inst)) "artifact instance key"
        Right (key,AO.Restricted (AO.Dictionary (AO.Owner pkg who) key))
      remote (_,iface) = traverseEither
        (\row -> do
          who <- Artifact.instanceOwner iface (fst row)
          instanceSlot (Artifact.crateId iface) who row)
        (Artifact.crateInstances iface)
      binding (entity,slot) = case slot of
        Modules.TermSlot i -> Just (V.toInt i,entity)
        Modules.OtherName _ -> Nothing
      entities = IM.fromList (mapMaybe binding (M.toList table))
      infos = case input of
        LoweredScript _ -> M.empty
        PlannedCrate plan -> case Source.planInventory plan of
          Classes.ClassInventory _ _ mappings _ _ _ _ _ _ -> mappings
  ensure (length localOwners == length instances) "artifact instance count"
  locals <- traverseEither (\(owner,row) -> instanceSlot package owner row) (zip localOwners instances)
  externs <- traverseEither remote interfaces
  packages <- Crate.moduleOwners package sources interfaces
  localSlots <- traverseEither (compose (ArtifactGraph.auxiliary package) Crate.compilationFrontend) units
  remoteSlots <- traverseEither
    (\(_,iface) -> ArtifactGraph.auxiliary (Artifact.crateId iface) (Artifact.crateFrontend iface)) interfaces
  let pkg e = Artifact.entityPackage package packages e
      key entity = AO.Key (pkg entity) entity
      selectors (e,n) =
        case Modules.role e of
          Modules.Method _ -> case n of
            Modules.OtherName _ -> []
            Modules.TermSlot slot -> case Dependency.methodOwner original slot of
              Nothing -> []
              Just cls -> case M.lookup compareString cls infos of
                Nothing -> []
                Just (Classes.Info _ _ _ methods _) -> case lookup eqString (Dependency.symbolName original slot) methods of
                  Nothing -> []
                  Just selector -> [(selector,ArtifactGraph.methodSymbol (key e))]
          Modules.Class -> case M.lookup compareString (Modules.bindingText original n) infos of
            Nothing -> []
            Just (Classes.Info _ _ _ _ supers) ->
              mapIndexed (\i name -> (name,AO.Restricted (AO.Superclass (key e) i))) supers
          _ -> []
      supports = M.fromList compareString (concat [locals,concat externs,concatMap selectors (M.toList table),concat remoteSlots])
      auxiliary = M.fromList compareString (concat localSlots)
      program i = case entry of
        Crate.NoEntry -> False
        Crate.CrateEntry _ j -> V.toInt i == V.toInt j
      exportSet unit = mapEither (\visible -> Modules.visible visible) (Crate.compilationExports unit)
  exported <- traverseEither exportSet units
  let exposed = Set.fromList Modules.compareEntity (concatMap Set.toList exported)
      generated i =
        let label = Dependency.symbolKey symbols i
         in case M.lookup compareString label supports of
              Nothing -> Left ("unresolved artifact definition " ++ label)
              Just target -> Right target
      pick i = case IM.lookup (V.toInt i) entities of
        Just entity ->
          let ordinary = ArtifactGraph.methodSymbol (key entity)
           in if M.size auxiliary == 0 then Right ordinary
                else Right (M.findWithDefault compareString ordinary (Dependency.symbolKey symbols i) auxiliary)
        Nothing -> generated i
      allocate (counts,roots) (i,name) = do
        ensure (eqString name (Source.declName scope i)) "artifact definition differs from checked slot"
        ensure (not (IM.member (V.toInt i) roots)) "duplicate artifact definition"
        (next,root) <- if program i
          then Right (counts,AG.Program (AO.Owner package (Crate.specEntry spec)))
          else do
            selected <- pick i
            -- Class lowering generates selectors for all declared methods
            -- absent from the imported environment. Supply even the hidden
            -- slots, without putting them in any source namespace.
            let target = case selected of
                  AO.Exposed k@(AO.Key _ e@(Modules.Entity _ _ (Modules.Method _))) ->
                    if Set.member Modules.compareEntity e exposed then selected
                      else AO.Restricted (AO.MethodSelector k)
                  _ -> selected
                owner@(AO.Owner p who) = AO.origin target
                visible = case target of
                  AO.Exposed k -> case k of
                    AO.Key _ e -> Set.member Modules.compareEntity e exposed
                  AO.Restricted _ -> True
            ensure (eqString p package) "nonlocal artifact definition"
            case IM.lookup (V.toInt i) definitions of
              Just actual -> ensure (eqString actual who) "artifact definition scope"
              Nothing -> Right ()
            if visible
              then Right (counts,AG.Bound (AO.Link target))
              else do
                let slot = M.findWithDefault compareString 0 who counts
                Right (M.insert compareString who (slot + 1) counts,AG.Bound (AO.Local owner slot))
        let current = IM.insert (V.toInt i) root roots
        seq current (seq next (Right (next,current)))
  (_,roots) <- foldEither allocate (M.empty,IM.empty) rows
  let locate i = case IM.lookup (V.toInt i) roots of
        Just root -> Right root
        Nothing -> do
          target <- pick i
          let AO.Owner pkgName _ = AO.origin target
          ensure (not (eqString pkgName package)) "absent local artifact target"
          Right (AG.Bound (AO.Link target))
  Right (locate,roots,pick,exposed,exported,key,pkg,infos,localOwners)

projectFinals spec interfaces sources file@(FileCrate (Crate.CompilationModules (Modules.Bindings original table) units _) ownData ownClasses instances entry reach input) observations contracts = do
  let package = specIdentity spec
      symbols = Source.contractSymbols contracts
      scope = Source.checkedScope contracts
      signatureOf i = mapEither Source.contractType (Source.checkedBinding contracts i)
      decompose ((_,fragment,ids),params) =
        Final.split signatureOf
          (Final.Input (Open.dataEnvironment (Open.context fragment))
             (Open.parameters fragment) (Open.body fragment) (Open.bindings fragment) ids params)
  fragments <- traverseEither decompose observations
  let rows = concatMap Final.members fragments
      definition (Final.Row i name _ _ _ _) = (i,X.nameHint name)
  (locate,roots,pick,exposed,exported,key,pkg,infos,localOwners) <- projectRoots spec interfaces sources file contracts (map definition rows)
  originals <- Final.project locate fragments
  let bodies = Final.bodies originals
  providers <- Crate.externalNamespaces (specDependencies spec) interfaces
  namespaces <- Crate.compilationNamespaces (fileModules file) providers
  let imports = Cut.projectedSites spec sources namespaces
  visible <- ArtifactGraph.selected namespaces imports
  let selections who (AO.Key origin e) =
        eqString origin (pkg e) && Set.member Modules.compareEntity e (M.findWithDefault compareString Set.empty who visible)
      definesShow (who,(_,inst)) =
        if eqString (Modules.instanceClass inst) ArtifactGraph.showClassName then Just who else Nothing
      showOwners = Set.fromList compareString (mapMaybe definesShow (zip localOwners instances))
      check who (_,target) = case target of
        AO.Local _ _ -> Right ()
        AO.Link symbol ->
          let origin@(AO.Owner _ owner) = AO.origin symbol
           in if AO.compareOwner origin (AO.Owner package who) == 0 then Right () else case symbol of
                AO.Exposed k@(AO.Key _ e) ->
                  ensure (ArtifactGraph.useVisible (selections who) (Set.member compareString who showOwners) k)
                         ("unauthorized artifact port " ++ who ++ (" -> " ++ Modules.label e))
                AO.Restricted support -> do
                  ArtifactGraph.supportVisible (selections who) (Set.member compareString who showOwners) support
                  ensure (Set.member compareString owner (M.findWithDefault compareString Set.empty who reach))
                         ("unauthorized artifact support " ++ who ++ (" -> " ++ owner))
      verifyBody (AG.Body root ps _ _) =
        let AO.Owner _ who = AG.rootOwner root
         in traverseEither (check who) ps
  _ <- traverseEither verifyBody bodies
  let materialize (Final.Row i name ty _ _ _,body@(AG.Body root _ _ _)) = do
        checked <- Source.checkedBinding contracts i
        let flag = Source.contractProtected checked
            item = case root of
              AG.Program _ -> AO.Entry ty flag
              AG.Bound target -> case target of
                AO.Local _ slot -> AO.Private slot (X.nameHint name) ty flag
                AO.Link symbol -> AO.Shared symbol (AO.Scheme ty flag)
        Right (body,item)
      needed (Final.Row _ _ _ _ ps _) =
        mapMaybe (\(_,i,_) -> if IM.member (V.toInt i) roots then Nothing else Just (V.toInt i,i)) ps
      imported = M.fromList compareString (concatMap (compose Artifact.crateBindings snd) interfaces)
      protected = M.fromList compareString (concatMap (compose Artifact.crateProtection snd) interfaces)
      supplied name = case (M.lookup compareString name imported,M.lookup compareString name protected) of
        (Just ty,Just flag) -> Right (ty,flag)
        _ -> Left ("missing artifact supply " ++ name)
      remoteTarget (_,i) = do
        target <- pick i
        checked <- Source.checkedBinding contracts i
        let keyName = Dependency.symbolKey symbols i
        (ty,flag) <- supplied keyName
        ensure (Final.exact ty (Source.contractType checked)) ("artifact parameter type " ++ keyName)
        ensure (if flag then Source.contractProtected checked else not (Source.contractProtected checked))
               ("artifact parameter protection " ++ keyName)
        Right (target,AO.Scheme ty flag)
      owners = map (\unit -> AO.Owner package (Crate.compilationName unit)) units
  prepared <- traverseEither materialize (zip rows bodies)
  dependencies <- traverseEither remoteTarget (IM.toAscList (IM.fromList (concatMap needed rows)))
  let ownedSymbol (_,AO.Shared sym _) = Just sym
      ownedSymbol _ = Nothing
      presentSymbols = Set.fromList AO.compareSymbol (append (mapMaybe ownedSymbol prepared) (map fst dependencies))
      views = zipWith (\owner view -> (owner,map (compose AO.Exposed key) (Set.toList view))) owners exported
      forwarded (owner,syms) = (owner,filter (\s -> not (AO.compareOwner owner (AO.origin s) == 0)) syms)
      constructorsOf d = map (\c -> (D.constructorName c,(d,c))) (D.datatypeConstructors d)
      constructorTable = M.fromList compareString (concatMap constructorsOf (append (fileLayouts file) D.builtinDeclarations))
      missing entity = not (Set.member AO.compareSymbol (AO.Exposed (key entity)) presentSymbols)
      add entity = do
        let symbol = AO.Exposed (key entity)
            name = Artifact.definitionName (pkg entity) entity
        contract <- if AO.hasBinding symbol
          then do
            let actual = case Modules.role entity of
                  Modules.Method _ -> "select_" ++ name
                  _ -> name
            (ty,flag) <- supplied actual
            Right (AO.Scheme ty flag)
          else Final.signature constructorTable name entity
        Right (symbol,contract)
  additional <- traverseEither add (filter missing (Set.toList exposed))
  let (scopes,external,blocks) = Final.arrangeValues package (map forwarded views) prepared (append dependencies additional)
  let allLayouts = fileLayouts file
      byData = M.fromList compareString (map (\d -> (D.datatypeName d,d)) ownData)
      byClass = M.fromList compareString (map (\cl -> (Classes.className cl,cl)) ownClasses)
      declared t n = case M.lookup compareString n t of
        Nothing -> Left ("unowned declaration " ++ n)
        Just value -> Right value
      heading (keyName,SInstanceDecl vs ctx cls args methods) =
        AD.InstanceHead keyName vs ctx cls args (map fst methods)
      dictionaryNames cs = mapMaybe
        (\cl -> case M.lookup compareString (Classes.className cl) infos of
           Nothing -> Nothing
           Just (Classes.Info _ n _ _ _) -> Just n) cs
      dictionaryConstructor (AD.InstanceHead _ _ _ cls _ _) = case M.lookup compareString cls infos of
        Just (Classes.Info _ _ ctor _ _) -> Right ctor
        Nothing -> Left ("missing artifact dictionary " ++ cls)
      -- These are the resolver's own names. Do not reconstruct the
      -- same qualified constructor for every consumer's authority list.
      resolvedName e = case input of
        PlannedCrate _ -> case M.lookup Modules.compareEntity e table of
          Just (Modules.OtherName name) -> name
          _ -> Artifact.definitionName (pkg e) e
        LoweredScript _ -> Artifact.definitionName (pkg e) e
      fronts = append (map Crate.compilationFrontend units) (map (compose Artifact.crateFrontend snd) interfaces)
      access = ArtifactGraph.authority fronts resolvedName visible
      piece (unit,(block@(AO.Block (AO.Owner _ who) _),_)) = do
        ensure (eqString who (Crate.compilationName unit)) "artifact module order"
        let renamed = Crate.compilationContents unit
            dataNames = map D.datatypeName (Modules.renamedDatatypes renamed)
            classNames = map Classes.className (Modules.renamedClasses renamed)
            heads = map (compose heading snd) (filter (\(name,_) -> eqString who name) (zip localOwners instances))
        ds <- traverseEither (declared byData) dataNames
        cs <- traverseEither (declared byClass) classNames
        instanceConstructors <- traverseEither dictionaryConstructor heads
        let localTypes = Set.fromList compareString (append dataNames (dictionaryNames cs))
            local d = Set.member compareString (D.datatypeName d) localTypes
            layouts = filter local allLayouts
            dc = AD.Declarations ds cs heads layouts (Crate.compilationFrontend unit)
        Right (access block dc instanceConstructors)
      origin (AO.Block o _) = o
      provider (o,present) = if Set.member AO.compareOwner o present then [] else [AO.Block o []]
      present = Set.fromList AO.compareOwner (map origin external)
      extra (_,iface) = concatMap (\name -> provider (AO.Owner (Artifact.crateId iface) name,present)) (Artifact.crateModules iface)
      absent = concatMap extra interfaces
      emptyScope (AO.Block o _) = AO.Scope o [] []
  ensure (length units == length blocks) "artifact module coverage"
  environments <- traverseEither piece (zip units blocks)
  -- Reconstruct the complete owner order directly from the renamed units.
  -- The count alone cannot distinguish a duplicate from an omitted layout.
  let claims unit =
        let renamed = Crate.compilationContents unit
            names = append (map D.datatypeName (Modules.renamedDatatypes renamed))
                      (dictionaryNames (Modules.renamedClasses renamed))
         in map (\name -> (name,Crate.compilationName unit)) names
      unique table (name,value) = do
        ensure (not (M.member compareString name table)) ("duplicate artifact layout " ++ name)
        let updated = M.insert compareString name value table
        seq updated (Right updated)
      supplied (_,iface) =
        let pinned = eqString (Artifact.crateId iface) Artifact.builtinCrateIdentity &&
                       (case builtinLayout of
                          Left _ -> False
                          Right (ds,cs,ls) ->
                            eqList Equality.eqDataDecl ds (Artifact.crateData iface) &&
                            eqList Equality.eqSClassDecl cs (Artifact.crateClasses iface) &&
                            eqList Equality.eqDataDecl ls (Artifact.crateLoweredData iface))
            dictionaries = Set.fromList compareString (dictionaryNames (Artifact.crateClasses iface))
            tagged d =
              let n = D.datatypeName d
                  legacy = pinned && Set.member compareString n dictionaries
               in (n,(legacy,d))
         in map tagged (Artifact.crateLoweredData iface)
      externalRows = concatMap supplied interfaces
      shape decl = case decl of
        DataDecl _ _ _ -> "D"
        DataDeclK _ _ _ -> "K"
      compareExternal provider originalLayout d =
        if Equality.eqDataDecl d originalLayout then True
        else if provider
          then case originalLayout of
            DataDecl n ps cs -> Equality.eqDataDecl d (DataDeclK n (map (\p -> (p,Star)) ps) cs)
            _ -> False
          else False
  let compareFixed (_,iface) =
        if eqString (Artifact.crateId iface) Artifact.builtinCrateIdentity then do
          (ds,cs,ls) <- builtinLayout
          let given = Artifact.crateLoweredData iface
              desc xs = unlines (map (\d -> shape d ++ " " ++ D.prettyDeclaration d) xs)
          ensure (eqList Equality.eqDataDecl ls given) ("layout differs " ++ desc ls ++ "actual " ++ desc given)
          ensure (eqList Equality.eqDataDecl ds (Artifact.crateData iface)) ("data differs " ++ desc ds ++ "actual " ++ desc (Artifact.crateData iface))
          ensure (eqList Equality.eqSClassDecl cs (Artifact.crateClasses iface)) ("classes differ " ++ unlines (map Separate.prettyClass cs) ++ "actual " ++ unlines (map Separate.prettyClass (Artifact.crateClasses iface)))
        else Right ()
  traverseEither compareFixed interfaces
  originByName <- foldEither unique M.empty (concatMap claims units)
  suppliedByName <- foldEither unique M.empty externalRows
  let collect (seen,byOwner) d = do
        let name = D.datatypeName d
        ensure (not (Set.member compareString name seen)) ("duplicate lowered declaration " ++ name)
        more <- case (M.lookup compareString name originByName,M.lookup compareString name suppliedByName) of
          (Just who,Nothing) -> Right (M.insertWith compareString append who [d] byOwner)
          (Nothing,Just (provider,originalLayout)) -> do
            ensure (compareExternal provider originalLayout d) ("external artifact layout " ++ name ++ (" " ++ shape originalLayout ++ shape d))
            Right byOwner
          _ -> Left ("ambiguous artifact layout " ++ name)
        let next = Set.insert compareString name seen
        seq next (seq more (Right (next,more)))
      checkOwner byOwner (AA.Environment (AO.Block (AO.Owner _ who) _) (AD.Declarations _ _ _ own _) _ _ _ _) =
        let expected = reverse (M.findWithDefault compareString [] who byOwner)
         in ensure (eqList Equality.eqDataDecl own expected) ("artifact layout order " ++ who)
  (takenLayouts,layoutBuckets) <- foldEither collect (Set.empty,M.empty) allLayouts
  ensure (all (\(name,_) -> Set.member compareString name takenLayouts) (M.toList originByName)) "missing owned layout"
  _ <- traverseEither (checkOwner layoutBuckets) environments
  let reaches unit =
        let who = Crate.compilationName unit
         in (who,Set.toList (M.findWithDefault compareString Set.empty who reach))
  let offered (Final.Row i _ _ _ _ _,AG.Body root _ _ _) =
        let selected = case root of
              AG.Bound (AO.Local _ _) -> False
              _ -> True
         in if selected then Just i else Nothing
      contract i = do
        info <- Source.checkedBinding contracts i
        Right (Dependency.symbolKey symbols i,(Source.contractType info,Source.contractProtected info))
  offeredRows <- traverseEither contract (mapMaybe offered (zip rows bodies))
  let program (AA.Environment (AO.Block (AO.Owner _ who) ms) _ _ _ _ _) =
        let extract member = case member of
              AO.Entry ty flag -> Just (Artifact.definitionName package (Modules.Entity who "<crate-entry>" Modules.Value),ty,flag)
              _ -> Nothing
         in mapMaybe extract ms
      root = case concatMap program environments of
        [] -> Nothing
        e : _ -> Just e
  index <- Index.capture (ArtifactGraph.widths namespaces) imports allLayouts (Source.declName scope) locate observations
  Right (ArtifactGraph.Inputs allLayouts (map reaches units) root originals
    (append (map emptyScope absent) scopes) (append absent external) environments offeredRows selections,index,
    prepared,map (\((_,fragment,_),_) -> fragment) observations,(locate,fragments))

-- The implicit installer can replace either member before the output
-- lock. Check its three names only when it is actually needed. An
-- installed plan or an explicit Prelude must not probe this location.
installModulePrelude ::
  forall a.
  OutputGuard -> [String] -> String -> CrateSpec -> [(String, a)] ->
  (String -> IO (Either String String)) -> String -> IO (Either String String)
installModulePrelude (OutputGuard _ locks checked outputs slot) files output spec rows install prefix = do
  queries <- resolvedQs slot
  let writers = map (\ext -> prefix ++ ext) [".lock",".mlfci",".mlfco"]
      public = if null locks then (output ++ ".lock") : checkedFiles output else append locks checked
      inputs = moduleInputs files spec rows
  safe <- separateWriters writers (append inputs (append public (append queries outputs)))
  if safe then install prefix else ioReturn (Left "unsafe implicit Prelude path")

moduleInputs files spec rows =
  append files (append (map snd (Crate.specSources spec)) (concatMap (compose dependencyFiles fst) rows))

-- The logical fingerprint sorts instances. Evidence binders depend on
-- their actual positions, including positions across transitive imports.
-- Keep that order in the private key so even a missing old graph cannot
-- authorize a header-only reseal after a permutation.
instanceOrder iface = map fst (Artifact.crateInstances iface)

moduleKey context resolved interfaces dependencies =
  let location (AM.Dependency pkg semantic path digest) = Separate.pack [pkg,semantic,path,digest]
      order iface = Separate.pack (instanceOrder iface)
   in Separate.pack [context,Crate.canonicalSpec resolved,Separate.pack (map location dependencies),
                     Separate.pack (map order interfaces)]

-- We still parse the spec and source and load the entire closure on an
-- exact hit. Bind the actual parser inputs, including their spellings,
-- rather than trusting two independent reads of the same paths.
moduleSnapshot guard plan rules file output raw stamps original resolved rows memo pins implicit = do
  local@(LocalInputs spec _ _ prefix text _ _ inputs) <- observeLocalGuarded guard file output >>= AP.need
  AP.need (ensure (eqString raw text && maybe False (sameStamps inputs) stamps) "checked module inputs changed")
  dependencies <- physicalRows memo pins rows
  let contextWith values = Separate.pack ["MLF-MODULES-3",ruleFields rules,localWith local values]
      context = contextWith inputs
      expected = moduleKey context resolved (map (compose fst snd) rows) dependencies
      providers = M.fromList compareString (map (\(path,(iface,hash)) -> (Artifact.crateId iface,(path,hash))) rows)
      edges = concatMap (\(_,(iface,_)) -> Artifact.crateDependencies iface) rows
      checkBuiltin = if implicit then do
          path <- observedPath (Crate.specPrelude spec ++ ".mlfci")
          ioReturn (case (path,specDependencies resolved) of
            (Right actual,first : _) -> eqString actual first
            _ -> False)
        else ioReturn True
      same (AM.Dependency _ _ path digest) = case M.lookup compareString path pins of
        Nothing -> ioReturn False
        Just (_,bytes,_) -> do
          size <- lengthByteArray bytes
          sameInputFile path path size digest
      current = do
        fresh <- observeLocalGuarded guard file output
        valid <- samePlan plan
        direct <- mapM observedPath (specDependencies spec)
        matches <- mapM same dependencies
        -- Resolve each original spelling again after waiting for P and Q.
        links <- mapM (checkObservedEdge providers) edges
        builtin <- checkBuiltin
        ioReturn (case (fresh,sequenceEither direct,sequenceEither links) of
          (Right after,Right paths,Right _) -> valid && builtin && all id matches && eqList eqString paths (specDependencies original)
            && eqString (localFields after) (localFields local)
          _ -> False)
  ioReturn (prefix,context,expected,dependencies,current,contextWith,inputs)

-- A changed provider is a *different* graph. Keep the old graph in a
-- separate, invocation-local table for decoding consumers of that graph.
-- It is never consulted by source loading, contract lookup or publishing.
-- Every replacement must be a verified publication of this plan, at the
-- same path and package. Failure to recover the old closure is a miss.
data Prior = Prior String String Artifact.CrateInterface ArtifactGraph.Summary

providerInterface ((iface,_),_,_) = iface

previousModule history prefix budget name paths ci co providers matches = AP.attempt (do
  pin <- byteArrayDigest ci
  pending <- AP.snapshot budget ci pin name >>= AP.need
  let AP.Metadata actual saved _ _ _ = AP.pendingMetadata pending
  Transaction.check (eqString actual name && length saved == length providers) Cut.invalid
  known <- stToIO (readSTArray history 0)
  let recover (old@(AM.Dependency pkg logical path digest),now@(_,AM.Dependency p stamp file current,summary)) = do
        ensure (eqString pkg p && eqString path file) Cut.invalid
        if eqString digest current
          then do
            ensure (eqString logical stamp) Cut.invalid
            Right now
          else do
            ensure (isJust summary && not (eqString pkg Artifact.builtinCrateIdentity)) Cut.invalid
            case M.lookup compareString path known of
              Just (Prior previous before iface prior) -> do
                ensure (eqString previous digest && eqString before logical && eqString pkg (Artifact.crateId iface)) Cut.invalid
                Right (Artifact.dependencyContract iface,old,Just prior)
              Nothing -> Left Cut.invalid
      changed (((before,_),AM.Dependency _ logical _ old,_),((after,_),AM.Dependency _ stamp _ new,_)) =
        not (eqString logical stamp) ||
        (not (eqString old new) && not (eqList eqString (instanceOrder before) (instanceOrder after)))
  previous <- AP.need (traverseEither recover (zip saved providers))
  permitted <- matches (map providerInterface previous) saved
  Transaction.check permitted Cut.invalid
  (iface,_,summary) <- ArtifactGraph.restorePending pending co name paths previous
  logical <- ArtifactGraph.logicalDigest iface
  let next = M.insert compareString (prefix ++ ".mlfci") (Prior pin logical iface summary) known
  seq next (stToIO (writeSTArray history 0 next))
  ioReturn (previous,logical,any changed (zip previous providers),pending))

-- Recover class identities from the same resolved bindings as the file
-- checker. A dictionary type is not necessarily a source class spelling.
moduleClasses spec sources interfaces prepared = do
  let package = specIdentity spec
      Crate.CompilationModules (Modules.Bindings original table) _ _ = fileModules prepared
      infos = case fileInput prepared of
        LoweredScript _ -> M.empty
        PlannedCrate plan -> case Source.planInventory plan of
          Classes.ClassInventory _ _ mappings _ _ _ _ _ _ -> mappings
  packages <- Crate.moduleOwners package sources interfaces
  let entry (entity,slot) = case Modules.role entity of
        Modules.Class -> case M.lookup compareString (Modules.bindingText original slot) infos of
          Just (Classes.Info _ dict _ _ _) ->
            Just (dict,AO.Exposed (AO.Key (Artifact.entityPackage package packages entity) entity))
          Nothing -> Nothing
        _ -> Nothing
  Right (M.fromList compareString (mapMaybe entry (M.toList table)))

-- The stream is private to one authenticated generation. Reading a
-- candidate or explicitly auditing it uses the bounded DP reader. A
-- normal cold write has no semantic readback of its own observations.
-- A cold check still produces a valid CI and CO when its optional
-- observations exceed the DP budget. Keep an exact-only generation.
-- I/O and audit failures must still stop the transaction.
stageTrace dir rules iface inputs classes observations = case observations of
  Nothing -> newByteArray 0 0
  Just traces -> do
    epoch <- generationDigest (ruleFields rules)
    logical <- ArtifactGraph.logicalDigest iface
    let path = dir ++ "/observations"
        package = Artifact.crateId iface
        object = Artifact.crateObjectFingerprint iface
    written <- Cut.writeTrace path package epoch logical object inputs traces
    if not written
      then newByteArray 0 0
      else do
        stream <- Storage.readRaw path >>= AP.need
        audit <- getEnv "MLF_DISK_AUDIT"
        if eqString audit "1"
          then do
            actual <- Cut.readTrace stream package epoch logical object inputs classes
            Transaction.check (eqList Cut.sameTrace traces actual) "module trace audit"
          else ioReturn ()
        ioReturn stream

-- The generation reader has already checked the file and its close.
-- Only the in-memory contents of its optional frame can reject a trial.
resumeModules budget name paths historical ci co rules logical sources classes stream imports dirty proofs repinned = do
  size <- lengthByteArray stream
  if size == 0
    then ioReturn (Left Cut.invalid)
    else do
      result <- ArtifactGraph.resumeStep budget ci co name paths historical
      case result of
        Left e -> ioReturn (Left e)
        Right verified -> do
          epoch <- generationDigest (ruleFields rules)
          object <- byteArrayDigest co
          AP.attempt (do
            rows <- Cut.readTrace stream name epoch logical object sources classes
            Cut.align dirty imports proofs verified rows ci co repinned)

-- Include the resolved declarations, layout order, module frontends,
-- owners, exported symbols and complete ordered formals in the receipt.
-- The DP guards bind the search paths and the effective environments.
relayEvidence file@(FileCrate (Crate.CompilationModules _ units _) ds cs instances _ _ _) contracts formals = do
  cap <- AP.need (AT.start W.defaultLimits 268435456)
  let scope = Source.checkedScope contracts
      heading (key,SInstanceDecl vs ctx cls args methods) =
        AD.InstanceHead key vs ctx cls args (map fst methods)
      record first unit =
        let front = Crate.compilationFrontend unit
         in if first then AD.Declarations ds cs (map heading instances) (fileLayouts file) front
              else AD.Declarations [] [] [] [] front
      sign (pins,left) (i,unit) = do
        (bytes,next) <- AD.encode left (record (i == 0) unit) >>= AP.need
        digest <- byteArrayDigest bytes
        seq digest (ioReturn (digest : pins,next))
  (signatures,remaining) <- foldM sign ([],cap) (mapIndexed (,) units)
  exported <- AP.need (traverseEither (compose (mapEither (compose Set.toList Modules.visible)) Crate.compilationExports) units)
  let name i = Source.declStable scope i
      headers = zipWith (\unit es -> (Crate.compilationName unit,es)) units exported
      values = (headers,map (map name) formals)
      codec = AD.pair (AD.list (AD.pair AD.name (AD.list AD.entity))) (AD.list (AD.list AD.name))
  (wire,_) <- AT.writeLinear remaining (AD.put codec values) >>= AP.need
  final <- byteArrayDigest wire
  generationDigest (Separate.pack (final : signatures))

relayReceipt receipt witness costs =
  Separate.pack [receipt,witness,Separate.pack (map showInt costs)]

relayRecord text = do
  items <- Cut.fields 3 text
  case items of
    [receipt,witness,raw] -> do
      ns <- Cut.fields 18 raw
      let number s = do
            ensure (stringLength s > 0 && stringLength s <= 10 && Separate.digitEnd s 0 == stringLength s) Cut.invalid
            let n = readInt s
            ensure (eqString s (showInt n) && n >= 0) Cut.invalid
            Right n
      costs <- traverseEither number ns
      Right (receipt,witness,costs)
    _ -> Left Cut.invalid

-- This path can only return a header publication. A replay can never be
-- used as an Open.Fragment or as an input to ordinary code generation.
data RelayProduct = RelayProduct Publication ByteArray [Cut.Trace] Cut.Count

relayStep :: ModuleRecovery -> AP.Pending -> [((Artifact.CrateInterface,String),AM.Dependency,Maybe ArtifactGraph.Summary)] -> String -> String -> String -> [Int] -> IO (Either (String,Cut.Count) RelayProduct)
relayStep (ModuleRecovery (ModuleContext _ spec sources rows prepared imports classes _) _ _ _ rules _ _ _ _ _ sourceInputs budget providers _ co _ stream) pending historical logical proofs witness charges = do
  let interfaces = Artifact.contractInterfaces rows
      name = specIdentity spec
      paths = specDependencies spec
      layouts = fileLayouts prepared
  (metadata,index,outlines,rebind) <- AP.openRelay budget pending co name charges
  let AP.Metadata _ _ (AM.Edges _ reach _) object views = metadata
      Index.Index _ _ _ remote _ = index
      FileCrate (Crate.CompilationModules _ units _) _ _ _ _ links _ = prepared
      edge unit =
        let who = Crate.compilationName unit
         in (who,Set.toList (M.findWithDefault compareString Set.empty who links))
  Transaction.check (eqList (eqPair eqString (eqList eqString)) reach (map edge units)) "changed module dependencies"
  AP.need (ArtifactGraph.relayFormals historical providers remote)
  names <- AP.need (ArtifactGraph.relayNames (map snd interfaces) remote)
  epoch <- generationDigest (ruleFields rules)
  traces <- Cut.readTrace stream name epoch logical object sourceInputs classes
  tickets <- AP.need (Cut.makeTickets layouts imports proofs traces index outlines names)
  cursor <- stToIO (newSTArray 1 (Cut.ReplayState tickets []))
  run <- Cut.begin (Cut.Relay cursor) classes
  trial <- AP.attempt (do
    CrateGraph.DirectResult observations contracts inferred _ <- compileObservedGroups (Just run) True spec rows prepared >>= AP.need
    Cut.ReplayState waiting rev <- stToIO (readSTArray cursor 0)
    counts@(Cut.Count calls accepted reused rejected) <- Cut.count run
    Transaction.check (null observations && null waiting && inferred == 0 && accepted == 0 &&
                       calls == rejected && length rev == reused && length tickets == reused) "incomplete group replay"
    let played = reverse rev
        portIds (Cut.Played _ _ ps) = map snd ps
        bindings (Cut.Played (Cut.Ticket (Cut.Trace _ ns _ _ _ _ _) _ _ _) ids _) = zip ids ns
    (locate,_,_,_,_,_,pkg,_,_) <- AP.need (projectRoots spec interfaces sources prepared contracts (concatMap bindings played))
    current <- relayEvidence prepared contracts (map portIds played)
    Transaction.check (eqString current witness) "changed declarations, exports or parameter order"
    (types,requests) <- Cut.relayContracts run contracts locate played
    external <- AP.need (Crate.externalNamespaces paths interfaces)
    namespace <- AP.need (Crate.compilationNamespaces (fileModules prepared) external)
    visible <- AP.need (ArtifactGraph.selected namespace imports)
    let selections who (AO.Key home e) =
          eqString home (pkg e) && Set.member Modules.compareEntity e (M.findWithDefault compareString Set.empty who visible)
        dependencies = map (\(_,row,_) -> row) providers
    direct <- ArtifactGraph.relayProviders name paths providers reach selections views requests
    (bytes,objectBytes,bound) <- rebind dependencies direct layouts types (ArtifactGraph.widths namespace)
    (iface,closure,summary) <- ArtifactGraph.restoreRebound bound bytes objectBytes name paths providers
    let next = Publication bytes iface closure (Just summary)
    ioReturn (RelayProduct next objectBytes traces counts))
  case trial of
    Left reason -> do
      spent <- Cut.count run
      ioReturn (Left (reason,spent))
    Right complete -> ioReturn (Right complete)

-- Keep the transaction boundary distinct from group replay.
publishRelay :: ModuleRecovery -> AP.Pending -> ([Crate.SourceInput],Set String,String) -> [((Artifact.CrateInterface,String),AM.Dependency,Maybe ArtifactGraph.Summary)] -> String -> String -> [Int] -> IO (Either (String,Cut.Count) (StepProduct CompiledCrate))
publishRelay state@(ModuleRecovery (ModuleContext (ModuleRun _ _ _ remember _) spec _ _ _ imports classes _) _ _ _ rules prefix _ _ _ _ sourceInputs _ _ _ _ receipt stream) pending saved@(_,dirty,proofs) historical logical witness charges = do
  let isDirty = not (Set.null dirty)
      ordinary = recoverTrial state saved historical logical True
      replay = relayStep state pending historical logical proofs witness charges
      seal = sealRecovery state
  seq seal (ioReturn ())
  audit <- getEnv "MLF_DISK_AUDIT"
  extent <- lengthByteArray stream
  if isDirty || not (QueryGraph.validHash witness) ||
     extent == 0 || eqString audit "1" then ordinary
    else do
      result <- AP.attempt replay
      case result of
        -- Before the first group, use the ordinary decoded recovery path.
        -- Once replay has spent work, account for it on the full pass.
        Left _ -> ordinary
        Right (Left (_,Cut.Count 0 0 0 0)) -> ordinary
        Right (Left (_,spent)) -> ioReturn (Left ("full-fallback",spent))
        Right (Right (RelayProduct value@(Publication bytes iface _ _) newCo traces counts)) ->
          Transaction.scratch (prefix ++ ".seal-") (\dir -> do
            let choice = Cut.Built "resealed" (Just (Set.empty,True)) counts Cut.empty
            graph <- AP.need (Cut.topology imports)
            format <- AP.need (renderDecision remember spec graph value choice)
            text <- format False False
            next <- stageTrace dir rules iface sourceInputs classes (Just traces)
            seal (receipt,next) dir bytes newCo text
            ioReturn (Right (HeaderOnly value)))

-- The preparer, builder and recovery code share exactly one resolved input.
data ModuleContext = ModuleContext ModuleRun CrateSpec [SourceModule]
    [(String,(Artifact.CrateInterface,String))] FileCrate
    [(String,[(String,Selection)])] (Map String AO.Symbol) ArtifactSnapshot

renderModules (ModuleContext (ModuleRun _ _ _ remember _) spec _ _ _ imports _ _) value decision = do
  graph <- Cut.topology imports
  renderDecision remember spec graph value decision

renderDecision remember spec graph (Publication _ iface _ _) decision = do
  format <- Cut.report (specIdentity spec) graph (Artifact.crateModules iface) decision
  Right (\keptObject keptInterface -> do
    let text = format keptObject keptInterface
    remember text
    ioReturn text)

buildModules :: ModuleContext ->
  String ->
  ((String,ByteArray) -> String -> ByteArray -> ByteArray -> String -> IO ()) ->
  [Crate.SourceInput] ->
  Cut.Plan ->
  String ->
  Cut.Count ->
  IO (Either (String,Cut.Count) (StepProduct CompiledCrate))
buildModules (ModuleContext (ModuleRun handoff managed _ remember _) spec sources rows prepared imports classes snapshot@(ArtifactSnapshot _ published memo pins)) prefix publish sourceInputs trial reason wasted = do
  let display = displayCrateError spec rows sources prepared
  run@(Cut.Run plan _ _ _) <- Cut.begin trial classes
  let abandon :: forall a. String -> IO (Either (String,Cut.Count) a)
      abandon e = case plan of
        Cut.Fresh -> AP.need (Left (display e))
        _ -> do
          spent <- Cut.count run
          ioReturn (Left ("full-fallback",spent))
  result <- compileObservedGroups (Just run) True spec rows prepared
  case result of
    Left e -> abandon e
    Right (CrateGraph.DirectResult observations contracts inferred stats) -> do
      started <- QueryGraph.clock stats
      case projectFinals spec (Artifact.contractInterfaces rows) sources prepared observations contracts of
        Left e -> abandon e
        Right finals@(_,_,_,_,members) -> do
          counts@(Cut.Count _ accepted _ _) <- Cut.count run
          Transaction.check (inferred == accepted) "module inference count"
          completed <- case managed of
            Nothing -> ioReturn (Right ("",Nothing,Set.empty))
            Just _ -> do
              result <- AP.attempt (Cut.finish run sourceInputs contracts members)
              ioReturn (case result of
                Right (receipt,events,checked) -> Right (receipt,Just events,checked)
                Left e -> case plan of
                  Cut.Fresh -> Right (Cut.exactReceipt sourceInputs,Nothing,Set.empty)
                  _ -> Left e)
          case completed of
            Left e -> abandon e
            Right (receipt,events,checked) -> do
              signature <- case events of
                Just _ -> AP.attempt (relayEvidence prepared contracts (map snd observations))
                Nothing -> ioReturn (Left Cut.invalid)
              let witness = either (const "") id signature
                  action = Cut.review plan
              graph <- AP.need (Cut.topology imports)
              let row n (name,links) = seq name (foldlStrict (\k who -> seq who (k+1)) n links)
                  width = foldlStrict row 0 (fst graph)
              seq width (seq witness (seq action (ioReturn ())))
              header <- Transaction.scratch (prefix ++ ".seal-") (\dir -> do
                let private = dir ++ "/unit"
                    writer = case action of
                      Cut.New -> snapshot
                      Cut.Compare _ _ _ _ -> ArtifactSnapshot True published memo pins
                    local = case (action,counts,wasted) of
                      (Cut.New,Cut.Count calls checked 0 rejected,Cut.Count 0 0 0 0) ->
                        if eqString reason "unmanaged" && checked <= calls && calls <= checked + rejected then handoff else Nothing
                      _ -> Nothing
                (value@(Publication ci iface _ _),(parts,costs)) <- writeDirect local writer private spec rows finals >>= AP.need
                co <- Storage.readRaw (private ++ ".mlfco") >>= AP.need
                physical <- byteArrayDigest co
                Transaction.check (eqString physical (Artifact.crateObjectFingerprint iface)) "checked object changed"
                budget <- AP.need (AT.start W.defaultLimits 268435456)
                decision <- Cut.decision action graph checked (Artifact.crateModules iface) parts budget ci co reason counts wasted
                case decision of
                  Left e -> case action of
                    Cut.New -> AP.need (Left e)
                    Cut.Compare _ _ _ _ -> ioReturn (Left ("full-fallback",counts))
                  Right choice -> do
                    format <- AP.need (renderDecision remember spec graph value choice)
                    text <- format False False
                    stream <- case managed of
                      Just (_,rules,_) -> stageTrace dir rules iface sourceInputs classes events
                      Nothing -> newByteArray 0 0
                    publish (relayReceipt receipt witness costs,stream) dir ci co text
                    ioReturn (Right (HeaderOnly value)))
              QueryGraph.elapsed stats 4 started
              QueryGraph.writeProfile (prefix ++ ".query-profile") stats
              ioReturn header

data ModuleRecovery = ModuleRecovery ModuleContext OutputGuard [String] GenerationAuthority ObservationRules
    String String String String (IO Bool) [Crate.SourceInput] AT.Budget
    [((Artifact.CrateInterface,String),AM.Dependency,Maybe ArtifactGraph.Summary)]
    ByteArray ByteArray String ByteArray

missingModule :: String -> IO (Either (String,Cut.Count) (StepProduct CompiledCrate))
missingModule reason = ioReturn (Left (reason,Cut.empty))

sealRecovery (ModuleRecovery _ guard inputs store _ prefix q local expected current _ _ _ _ _ _ _) =
  sealModules guard inputs store prefix q current local expected

recoverHeader :: ModuleRecovery -> String -> ByteArray -> Bool -> IO (Either (String,Cut.Count) (StepProduct CompiledCrate))
recoverHeader state@(ModuleRecovery ctx@(ModuleContext _ spec _ _ _ imports classes _) guard inputs store rules prefix q _ _ current sourceInputs budget providers _ co receipt stream) proofs bytes changed = do
  let name = specIdentity spec
      paths = specDependencies spec
  result <- ArtifactGraph.restoreStep budget bytes co name paths providers
  case result of
    Left _ -> missingModule "invalid-interface"
    Right (iface,closure,summary) -> do
      audit <- getEnv "MLF_DISK_AUDIT"
      size <- lengthByteArray stream
      checked <- if size == 0 || not (eqString audit "1")
        then ioReturn (Right Cut.Fresh)
        else do
          logical <- ArtifactGraph.logicalDigest iface
          resumeModules budget name paths providers bytes co rules logical sourceInputs classes stream imports Set.empty proofs changed
      case checked of
        Left _ -> missingModule "damaged-generation"
        Right _ -> do
          let header = Publication bytes iface closure (Just summary)
          format <- AP.need (renderModules ctx header (Cut.Whole changed))
          if changed
            then Transaction.scratch (prefix ++ ".seal-") (\dir -> do
              text <- format False False
              sealRecovery state (receipt,stream) dir bytes co text)
            else do
              _ <- restoreGenerationWith guard inputs store prefix q bytes co format
              ioReturn ()
          stable <- current
          Transaction.check stable "checked module inputs changed during restoration"
          ioReturn (Right (HeaderOnly header))

recoverTrial :: ModuleRecovery -> ([Crate.SourceInput],Set String,String) -> [((Artifact.CrateInterface,String),AM.Dependency,Maybe ArtifactGraph.Summary)] -> String -> Bool -> IO (Either (String,Cut.Count) (StepProduct CompiledCrate))
recoverTrial state@(ModuleRecovery ctx@(ModuleContext _ spec _ _ _ imports classes _) _ _ _ rules prefix _ _ _ _ sourceInputs budget _ ci co _ stream)
    (before,dirty,proofs) historical logical pins = do
  verified <- resumeModules budget (specIdentity spec) (specDependencies spec) historical ci co rules logical before classes stream imports dirty proofs pins
  case verified of
    Left _ -> missingModule "no-exact-generation"
    Right trial -> do
      let seal = sealRecovery state
      seq seal (buildModules ctx prefix seal sourceInputs trial "partial" Cut.empty)

recoverChanged :: ModuleRecovery -> String -> (String,String) -> ([Crate.SourceInput],Set String,String) -> String -> [Int] -> IO (Either (String,Cut.Count) (StepProduct CompiledCrate))
recoverChanged state@(ModuleRecovery (ModuleContext (ModuleRun _ _ _ _ history) spec _ _ _ _ _ _) _ _ _ _ prefix _ _ _ _ sourceInputs budget providers ci co _ _) prior (origin,key) saved@(_,dirty,proofs) witness charges = do
  let name = specIdentity spec
      paths = specDependencies spec
      matches interfaces previous = do
        digest <- generationDigest (moduleKey prior spec interfaces previous)
        context <- generationDigest prior
        ioReturn (eqString digest key && eqString context origin)
  previous <- previousModule history prefix budget name paths ci co providers matches
  case previous of
    Right (historical,logical,True,pending) ->
      publishRelay state pending saved historical logical witness charges
    _ -> do
      candidate <- ArtifactGraph.resealStep budget ci name providers (matches (map providerInterface providers))
      case candidate of
        Left _ -> missingModule "no-exact-generation"
        Right (changed,bytes) ->
          if Set.null dirty then
            if changed then recoverHeader state proofs bytes True else missingModule "no-exact-generation"
          else if Set.size dirty >= length sourceInputs then missingModule "no-exact-generation"
          else case previous of
            Right (historical,logical,_,_) -> recoverTrial state saved historical logical changed
            Left _ -> missingModule "no-exact-generation"

restoreModules verifyIch ctx@(ModuleContext _ _ _ rows _ _ _ (ArtifactSnapshot _ published _ _)) guard inputs store rules prefix q local expected dependencies current contextWith sourceInputs = do
  saved <- readGeneration Image.openModules store prefix q local expected (\_ _ _ -> True)
  case saved of
    Right (Just (old,(ci,co,_,(receipt,stream)))) -> do
      providers <- stepRows published rows dependencies
      budget <- AP.need (AT.start W.defaultLimits 268435456)
      -- Verify the saved pair before selecting any shortcut, including
      -- exact hits without a trace and relays that skip encoded bodies.
      verified <- if verifyIch then AP.verifyResults budget ci co else ioReturn (Right ())
      let readReceipt = do
            verified
            (prior,witness,charges) <- relayRecord receipt
            candidate <- Cut.previous sourceInputs prior
            Right (mapOptional (\x -> (x,witness,charges)) candidate)
          state = ModuleRecovery ctx guard inputs store rules prefix q local expected current sourceInputs budget providers ci co receipt stream
      case readReceipt of
        Left _ -> missingModule "damaged-generation"
        Right Nothing -> case old of
          Nothing -> missingModule "damaged-generation"
          Just _ -> missingModule "no-exact-generation"
        Right (Just (saved@(before,dirty,proofs),witness,charges)) -> case old of
          Nothing -> if Set.null dirty then recoverHeader state proofs ci False else missingModule "damaged-generation"
          Just pins -> recoverChanged state (contextWith before) pins saved witness charges
    Right Nothing -> missingModule "no-exact-generation"
    Left _ -> missingModule "damaged-generation"


-- The hot branch cannot publish a provider until both lock brackets
-- have succeeded. Only cache content failures can select a full rebuild.
compileModules moduleRun@(ModuleRun _ managed slot _ _) guard files output raw stamps original sources resolved rows snapshot@(ArtifactSnapshot _ published memo pins) implicit =
  case do
    spec <- Crate.bindSourceEntry resolved sources
    let interfaces = Artifact.contractInterfaces rows
    prepared <- Crate.prepareFileCrate preparedFileCrate spec interfaces sources
    external <- Crate.externalNamespaces (specDependencies spec) interfaces
    namespaces <- Crate.compilationNamespaces (fileModules prepared) external
    classes <- case managed of
      Just _ -> moduleClasses spec sources interfaces prepared
      Nothing -> Right M.empty
    Right (spec,prepared,Cut.projectedSites spec sources namespaces,classes) of
    Left e -> ioReturn (Left e)
    Right (spec,prepared,imports,classes) -> do
      let directory = Query.cachePath (specCache spec)
          inputs = moduleInputs files spec rows
          ctx = ModuleContext moduleRun spec sources rows prepared imports classes snapshot
          build = buildModules ctx
          full prefix publish sourceInputs reason wasted = AP.attempt (do
            header <- build prefix publish sourceInputs Cut.Fresh reason wasted
            case header of
              Left _ -> AP.need (Left Cut.invalid)
              Right result -> ioReturn result)
          plain prefix = full prefix (\_ _ ci co report -> do
            text <- byteArrayFromString report
            installReported prefix ci co (prefix ++ ".queries") text) [] "unmanaged" Cut.empty
      case (managed,files) of
        (Just (store,rules,verifyIch),file : _) -> do
          plan <- stToIO (readSTArray slot 0)
          snapshotResult <- AP.attempt (do
            Transaction.check (not (Host.hasNul directory 0)) "file path contains NUL"
            created <- Host.mkdirNative [directory]
            Transaction.check created "cannot create query graph cache directory"
            moduleSnapshot guard plan rules file output raw stamps original spec rows memo pins implicit)
          case snapshotResult of
            Left e -> ioReturn (Left e)
            Right (target,local,expected,dependencies,current,contextWith,sourceInputs) -> do
              let validate prefix q = do
                    Transaction.check (eqString target prefix) "crate output parent changed"
                    (_,_,_) <- generationTargets guard inputs prefix q store
                    stable <- current
                    Transaction.check stable "checked module inputs changed"
                  seal prefix q = sealModules guard inputs store prefix q current local expected
                  reuse :: String -> String -> IO (Either String (Either (String,Cut.Count) (StepProduct CompiledCrate)))
                  reuse prefix q = AP.attempt (do
                    validate prefix q
                    restoreModules verifyIch ctx guard inputs store rules prefix q local expected dependencies current contextWith sourceInputs)
                  rebuild (reason,spent) prefix q = do
                    ready <- AP.attempt (validate prefix q)
                    case ready of
                      Left e -> ioReturn (Left e)
                      Right () -> full prefix (seal prefix q) sourceInputs reason spent
              found <- withModuleLocks guard output inputs directory reuse
              case found of
                Left e -> ioReturn (Left e)
                Right (Left reason) -> withModuleLocks guard output inputs directory (rebuild reason)
                Right (Right result) -> ioReturn (Right result)
        _ -> withOutputLock guard output inputs plain

withModuleLocks guard output inputs directory use =
  withOutputLock guard output inputs (\prefix -> withGraphLock guard directory inputs prefix (use prefix))

sealModules guard inputs store prefix q current local expected receipt dir ci co report = do
  (commit,intent,_) <- generationTargets guard inputs prefix q store
  payload <- prepareImage dir store prefix q local expected "" ci co (\key -> Image.packModules key ci co receipt)
  (_,record) <- stageImage store prefix report (replaceSnapshot intent) current payload
  replaceSnapshot commit record

-- The caller holds the canonical output prefix lock. Prepare both files
-- privately. The interface is the commit point. A failed rollback must
-- preserve its backup, even if the caller reports an output error.
-- Cleanup, reporting or unlock can fail after commit. Leave that pair
-- in place and stop the plan without forwarding its publication.
withStagedPair :: forall a. String -> (String -> IO a) -> IO (Either String a)
withStagedPair prefix build = AP.attempt (do
  let stem = prefix ++ ".stage-"
      request args = processSupervisor (Host.packProcessFields ("MLF-PROCESS-1" : args))
      ok test reason = AP.need (ensure test reason)
      size = stringLength stem
  raw <- request ["mkdtemp",stem]
  let dir = stringSlice raw 2 (size + 12)
      hex i = let n = stringCodeAt dir (size + i) in (n >= 48 && n <= 57) || (n >= 97 && n <= 102)
  ok (stringLength raw == size + 15 && eqString (stringSlice raw 0 (size + 2)) ("0\0" ++ stem)
      && stringCodeAt raw (size + 14) == 0 && all hex (range 0 11)) "cannot stage crate output"
  let private = childPath dir "unit"
      ci = prefix ++ ".mlfci"
      co = prefix ++ ".mlfco"
      backup = childPath dir "previous"
      move src dst = do
        moved <- Host.renameNative src dst
        ok (eqString moved "") ("cannot replace " ++ dst)
      finish outcome = do
        removed <- request ["remove-tree",dir]
        ok (eqString removed "0\0") ("cannot retire crate staging directory " ++ dir)
        AP.need outcome
  ready <- AP.attempt (do
    value <- build private
    old <- plainOrAbsent co >>= AP.need
    _ <- plainOrAbsent ci >>= AP.need
    if null old then ioReturn () else do
      copied <- request ["copy-file",co,backup]
      ok (eqString copied "0\0") "cannot back up crate object"
    move (private ++ ".mlfco") co
    ioReturn (value,null old))
  case ready of
    Left err -> finish (Left err)
    Right (value,created) -> do
      written <- AP.attempt (move (private ++ ".mlfci") ci)
      case written of
        Right () -> finish (Right value)
        Left err -> do
          rollback <- AP.attempt (if created then move co (private ++ ".mlfco") else move backup co)
          case rollback of
            Right () -> finish (Left err)
            Left _ -> AP.need (Left (err ++ ". Cannot restore crate object. Staging retained at " ++ dir)))

-- A current interface can still name an earlier image of its child.
-- Inspect the expected pins captured by the producing step independently
-- of this traversal. Ordinary legacy interfaces retain their own checks.
checkProviderPins published seen =
  let check () (AM.Dependency _ _ path expected) = case M.lookup compareString path seen of
        Just (actual,_,_) -> ensure (eqString expected actual) ("changed artifact dependency " ++ path)
        Nothing -> Left ("missing artifact dependency " ++ path)
      visit () (path,_) = case M.lookup compareString path published of
        Nothing -> Right ()
        Just (Publication _ _ dependencies _) -> foldEither check () dependencies
   in foldEither visit () (M.toList seen)

-- Private to one non-incremental plan, after the normal graph checks.
-- The pin remains the observed byte digest even when the logical value is reused.
-- Only reuse derived strings for an identical successful snapshot in
-- this plan. The reader still returns its current interface, and every
-- graph checks identities, version, visibility, paths and cycles again.
providerHit slot path bytes = do
  seen <- stToIO (readSTArray slot 0)
  case M.lookup compareString path seen of
    Nothing -> ioReturn Nothing
    Just (previous,logical,fingerprint) -> do
      exact <- Storage.sameBytes bytes previous
      ioReturn (if exact then Just (logical,fingerprint) else Nothing)

providerLogical _ _ _ _ (Just (logical,_)) _ = ioReturn logical
providerLogical slot path bytes fingerprint Nothing compute = do
  logical <- compute
  seen <- stToIO (readSTArray slot 0)
  let next = M.insert compareString path (bytes,logical,fingerprint) seen
  seq next (stToIO (writeSTArray slot 0 next))
  ioReturn logical

physicalRows memo pins rows = do
  let pin (path,(parsed,fingerprint)) = do
        (actual,bytes,previous) <- case M.lookup compareString path pins of
          Nothing -> AP.need (Left "missing artifact dependency snapshot")
          Just digest -> ioReturn digest
        logical <- providerLogical memo path bytes fingerprint previous (ArtifactGraph.logicalDigest parsed)
        ioReturn (AM.Dependency (Artifact.crateId parsed) logical path actual)
  mapM pin rows

stepRows published rows dependencies = do
  let supply (path,pair) row = case M.lookup compareString path published of
        Nothing -> Right (pair,row,Nothing)
        Just (Publication _ iface _ prior) -> case prior of
          Nothing -> if eqString (Artifact.crateId iface) Artifact.builtinCrateIdentity
            then Right (pair,row,Nothing)
            else Left "unverified artifact provider"
          Just _ -> Right (pair,row,prior)
  AP.need (traverseEither id (zipWith supply rows dependencies))

writeDirect ::
  Maybe (ArtifactGraph.PlanReader,ArtifactGraph.Fresh -> IO ()) ->
  ArtifactSnapshot -> String -> CrateSpec -> [(String,(Artifact.CrateInterface,String))] ->
  (ArtifactGraph.Inputs,Index.Source,[(AG.Body,AO.Member)],[Open.Fragment],
   (V.Index Declaration -> Either String AG.Root,[Final.Group])) ->
  IO (Either String (Publication,([AM.Part],[Int])))
writeDirect local (ArtifactSnapshot audit published memo pins) private spec rows (inputs,index,bindings,fragments,_) = AP.attempt (do
  let ArtifactGraph.Inputs allLayouts reach entry originals _ _ environments offeredRows _ = inputs
      known = specIdentity spec
      paths = specDependencies spec
  let direct path = case find (\p -> eqString (fst p) path) rows of
        Nothing -> Left "missing direct artifact metadata"
        Just (_,(iface,fingerprint)) -> Right (Artifact.crateId iface,fingerprint)
  let ci = private ++ ".mlfci"
      co = private ++ ".mlfco"
  dependencies <- physicalRows memo pins rows
  directRows <- AP.need (traverseEither direct paths)
  let context = ArtifactGraph.inputIdentity known dependencies inputs
      edges = AM.Edges directRows reach entry
  limit <- AP.need (AT.start W.defaultLimits 268435456)
  ((a,b),(count,groupCount),views,remaining) <- AA.writeIndexed index (Just allLayouts) (Just edges) originals limit context environments ci co >>= AP.need
  result <- if audit
    then do
      providers <- stepRows published rows dependencies
      case local of
        Just (_,give) -> do
          -- Compare fragments with the source index in freshStep. Lowering
          -- can split one fragment across several object schedule groups.
          (iface,summary,ready) <- ArtifactGraph.freshStep limit ci co a b known paths providers inputs index bindings fragments count >>= AP.need
          give ready
          ioReturn (Just (iface,summary,([],[])))
        Nothing -> do
          ((iface,summary,(checked,after)),costs) <- ArtifactGraph.verifyStep limit ci co a known paths providers inputs index >>= AP.need
          let total = foldlStrict (\n (_,proofs) -> n + length proofs) 0 (AA.groups (AA.selection checked))
          AP.need (ensure (total == count && length (AA.groups (AA.selection checked)) == groupCount && AT.sameBudget after remaining) "artifact verification mismatch")
          let parts = AP.contents (AA.complete checked)
              paid = foldlStrict (\n i -> seq i (n + 1)) 0 costs
          AP.need (ensure (paid == 18) "incomplete relay costs")
          seq parts (ioReturn (Just (iface,summary,(parts,costs))))
    else ioReturn Nothing
  (message,bytes) <- readByteFileOrError ci 268435456
  if message == "" then ioReturn () else AP.need (Left message)
  pin <- byteArrayDigest bytes
  _ <- AP.need (ensure (eqString pin a) "artifact interface moved")
  (restored,verified,parts) <- case result of
    Just (iface,summary,rows) -> ioReturn (iface,Just summary,rows)
    Nothing -> do
      iface <- AP.need (ArtifactGraph.frontendView offeredRows (AP.Metadata known dependencies edges b views))
      ioReturn (iface,Nothing,([],[]))
  _ <- AP.need (ensure (eqString b (Artifact.crateObjectFingerprint restored)) "wrong object pin")
  ioReturn (Publication bytes restored dependencies verified,parts))

-- A new-format publication never enters this cache. Decode only the
-- legacy representation here, validating the current snapshot each time.
readLegacyDependency (Artifact.PlanPrelude slot) observe path = do
  raw <- Storage.readRaw path
  result <- case raw of
    Left message -> ioReturn (Left message)
    Right bytes -> do
      saved <- stToIO (readSTArray slot 0)
      current <- Artifact.decodeInterfaceSnapshot saved path bytes
      case current of
        Left _ -> ioReturn ()
        Right _ -> do
          let next = M.insert compareString path (Artifact.PublishedMetadata bytes current) saved
          seq next (stToIO (writeSTArray slot 0 next))
          observe path bytes
      ioReturn current
  ioReturn (mapLeft (\e -> path ++ ": " ++ e) result)

-- Reconstruct the three ordered builtin tables independently. The legacy
-- producer erases explicit kinds when every parameter has kind Star.
builtinLayout = do
  resolution <- Modules.resolveCrateDefinitions NoImplicitPrelude M.empty
    (Artifact.definitionName Artifact.builtinCrateIdentity) [Modules.primitiveSource]
  let modules = Modules.resolvedCrateModules resolution
  (ds,cs) <- Classes.canonicalSourceHeaders Set.empty [] []
    (concatMap (compose Modules.renamedDatatypes Modules.resolvedContents) modules)
    (concatMap (compose Modules.renamedClasses Modules.resolvedContents) modules)
  let info cl =
        let name = Classes.className cl
         in (name,Classes.Info cl ("Dict_" ++ name) ("Make_" ++ name) [] [])
      table = M.fromList compareString (map info cs)
      star (_,k) = case k of
        Star -> True
        _ -> False
      old d = case d of
        DataDeclK name args fields ->
          if all star args then DataDecl name (map fst args) fields else d
        _ -> d
  lowered <- traverseEither (Classes.dictionaryDecl table) (M.elems table)
  Right (Artifact.sortData (map old ds),Artifact.sortClasses cs,Artifact.sortData (map old (append ds lowered)))

-- All operations on the authority, and all generation snapshots, are
-- private to the checked compiler. Call the locked operations in P, Q order.
data GenerationAuthority = GenerationAuthority String

-- The driver calls this only for eligible checked commands. The root
-- must already exist. Never create trust from a directory under Q.
discoverAuthority :: IO (Maybe GenerationAuthority)
discoverAuthority = do
  path <- getEnv "MLF_CHECKED_STORE"
  if eqString path "" || Host.hasNul path 0
    then ioReturn Nothing
    else do
      kind <- Transaction.pathKind path
      case kind of
        Right "directory" -> do
          absolute <- canonicalPath path
          ioReturn (if eqString path absolute then Just (GenerationAuthority absolute) else Nothing)
        _ -> ioReturn Nothing

authorityRoot (GenerationAuthority root) = root

generationDigest text = do
  digest <- byteArrayFromString text >>= byteArrayDigest
  Transaction.check (QueryGraph.validHash digest) "generation digest"
  ioReturn digest

controlBase (GenerationAuthority root) prefix = do
  key <- generationDigest prefix
  ioReturn (root ++ "/checked-" ++ key)

imageBase prefix q = do
  key <- generationDigest prefix
  ioReturn (q ++ "/checked-" ++ key)

controlFiles store prefix = do
  base <- controlBase store prefix
  ioReturn [base ++ ".commit",base ++ ".intent"]

imageFiles prefix q = do
  base <- imageBase prefix q
  ioReturn [base ++ ".0.mlfgen",base ++ ".1.mlfgen"]

-- The only selector is one of two literal slots in the *current*
-- locked Q. A control record is never interpreted as a pathname.
generationSlot prefix q slot = do
  Transaction.check (eqString slot "0" || eqString slot "1") "invalid generation slot"
  base <- imageBase prefix q
  ioReturn (base ++ "." ++ slot ++ ".mlfgen")

hasGenerationFile path = do
  paths <- Transaction.plainOrAbsent path >>= AP.need
  ioReturn (not (null paths))

requireSnapshot path expected = do
  raw <- Storage.readRaw path >>= AP.need
  same <- Storage.sameBytes raw expected
  Transaction.check same ("generation file changed: " ++ path)

stageBytes path raw = do
  Storage.writeRaw path raw >>= AP.need
  requireSnapshot path raw

replaceSnapshot target bytes = Transaction.scratch (target ++ ".stage-") (\dir -> do
  let file = dir ++ "/bytes"
  _ <- Transaction.plainOrAbsent target >>= AP.need
  stageBytes file bytes
  Transaction.replace file target)

-- The fence contains the digest of the intended commit. Installing it
-- invalidates the old head before changing the public CO. A failed
-- report or commit cannot reactivate an earlier pin after deletion of
-- either formal output. A previous candidate must still compare its pin
-- after both locks are acquired, even after two rotations of the slot.
data GenerationHead = GenerationHead String String String String String String String

generationVersion :: String
generationVersion = "MLF-CHECKED-1"

generationHeader owner address slot epoch local inputs blob =
  Separate.pack [generationVersion,owner,address,slot,epoch,local,inputs,blob]

controlLimit :: Int
controlLimit = 8388608

-- The fixed, small ASCII header is followed by one opaque text hint.
-- The hint is authenticated by the pin and decoded only by the driver.
controlBytes descriptor hint = do
  Transaction.check (stringUtf8Length descriptor <= 512 && stringUtf8Length hint <= controlLimit - 520) "generation control limit"
  byteArrayFromString (Separate.pack [descriptor] ++ hint)

-- The size probe and byte read use one open file. A malformed regular
-- file can be replaced by a checked rebuild. Open, read and close errors
-- must not get folded into that branch.
readControl path bound = do
  (message,(handle,size)) <- openByteReaderOrError path 9223372036854775807
  Transaction.check (eqString message "") ("cannot open generation record: " ++ path)
  (problem,raw) <- readByteRangeOrError handle 0 (if size > bound then 0 else size)
  closed <- closeByteHandleOrError handle
  Transaction.check (eqString problem "" && eqString closed "") ("cannot read generation record: " ++ path)
  ioReturn (if size > bound then Nothing else Just raw)

scanGenerationHead store prefix = do
  base <- controlBase store prefix
  let committed = base ++ ".commit"
      intent = base ++ ".intent"
  exists <- hasGenerationFile committed
  fenced <- hasGenerationFile intent
  if not exists
    then ioReturn ("",Right Nothing)
    else do
      raw <- readControl committed controlLimit
      case raw of
        Nothing -> ioReturn ("",Left "oversized generation control")
        Just bytes -> do
          -- Track the physical record even after an interrupted handoff.
          -- The new intent must never authorize this record by itself.
          pin <- byteArrayDigest bytes
          Transaction.check (QueryGraph.validHash pin) "cannot identify previous generation"
          if not fenced
            then ioReturn (pin,Right Nothing)
            else do
              ticket <- readControl intent 64
              case ticket of
                Nothing -> ioReturn (pin,Left "oversized generation control")
                Just expected -> do
                  owner <- generationDigest prefix
                  value <- AP.attempt (decodeGenerationHead owner bytes pin expected)
                  ioReturn (pin,value)

decodeGenerationHead expected raw pin ticket = do
  let bad = "damaged generation control"
  actual <- Binary.strictUtf8 64 ticket >>= AP.need
  Transaction.check (QueryGraph.validHash actual && QueryGraph.validHash pin) bad
  if not (eqString actual pin)
    then ioReturn Nothing
    else do
      text <- Binary.strictUtf8 controlLimit raw >>= AP.need
      let colon = Separate.digitEnd text 0
      Transaction.check (colon > 0 && colon <= 3 && colon < stringLength text && stringCodeAt text colon == 58) bad
      let n = readInt (stringSlice text 0 colon)
          start = colon + 1
          end = start + n
      Transaction.check (n > 0 && n <= 512 && end <= stringLength text) bad
      let descriptor = stringSlice text start n
          hint = stringSlice text end (stringLength text - end)
      case Separate.unpack descriptor of
        Right [tag,owner,address,slot,epoch,local,inputs,blob] -> do
          Transaction.check (eqString owner expected && QueryGraph.validHash address && QueryGraph.validHash local && QueryGraph.validHash inputs
            && (eqString slot "0" || eqString slot "1") && QueryGraph.validHash epoch) bad
          if eqString tag generationVersion
            then ioReturn (Just (GenerationHead pin address slot local inputs descriptor hint))
            else ioReturn Nothing
        _ -> AP.need (Left bad)

-- This is an unlocked hint. Neither it nor an old, syntactically valid
-- commit is a receipt for current inputs.
generationCandidate guard inputs store prefix directory local = do
  exists <- directoryExists directory
  if not exists
    then ioReturn (Right Nothing)
    else do
      q <- canonicalPath directory
      (_,_,targets) <- generationTargets guard inputs prefix q store
      (_,scanned) <- scanGenerationHead store prefix
      key <- generationDigest local
      let match result = case result of
            Just (GenerationHead pin _ _ recorded _ _ hint) -> if eqString key recorded then Just (pin,hint,targets) else Nothing
            Nothing -> Nothing
      ioReturn (mapEither match scanned)

-- Reopening is a write-side check. A mismatch here is terminal.
checkMirror path expected = do
  exists <- hasGenerationFile path
  if exists then requireSnapshot path expected else ioReturn ()
  ioReturn exists

-- Only the bounded-content checks here may request a cold rebuild.
-- Preserve open, read and close errors for the owner of the lock.
matchesMirror path expected = do
  exists <- hasGenerationFile path
  if not exists
    then ioReturn True
    else do
      size <- lengthByteArray expected
      found <- readControl path size
      case found of
        Nothing -> ioReturn False
        Just bytes -> Storage.sameBytes bytes expected

verifyGeneration guard paths store prefix q local expected pin = do
  _ <- generationTargets guard paths prefix q store
  result <- readGeneration Image.open store prefix q local expected (\current exact same -> same && exact && eqString pin current)
  ioReturn (mapEither (mapOptional snd) result)

readGeneration decode store prefix q local expected matches = do
  (_,scanned) <- scanGenerationHead store prefix
  case scanned of
    Left message -> ioReturn (Left message)
    Right Nothing -> ioReturn (Right Nothing)
    Right (Just (GenerationHead current owner slot context inputs descriptor _)) -> do
      address <- generationDigest q
      source <- generationDigest local
      key <- generationDigest expected
      let exact = eqString inputs key
          previous = if exact && eqString context source then Nothing else Just (context,inputs)
      if not (matches current exact (eqString context source) && eqString owner address)
        then ioReturn (Right Nothing)
        else do
          file <- generationSlot prefix q slot
          exists <- hasGenerationFile file
          raw <- if exists then readControl file Storage.maxBytes else ioReturn Nothing
          case (raw,Separate.unpack descriptor) of
            (Nothing,_) -> ioReturn (Left "missing or oversized generation image")
            (Just bytes,Right [_,p,_,_,epoch,_,_,blob]) -> do
              let identity = generationHeader p address slot epoch context inputs ""
              decoded <- AP.attempt (decode identity blob bytes)
              case decoded of
                Left message -> ioReturn (Left message)
                Right result@(ci,co,_,_) -> do
                  ciOk <- matchesMirror (prefix ++ ".mlfci") ci
                  coOk <- matchesMirror (prefix ++ ".mlfco") co
                  ioReturn (if ciOk && coOk then Right (Just (previous,result)) else Left "generation mirror changed")
            _ -> ioReturn (Left "damaged generation control")

-- Return the actual work at the two existing mirror paths. A missing
-- file can be filled independently when the other one already matches.
-- Never replace an unexpected pair with a cached one.
restoreGeneration guard inputs store prefix q ci co report =
  restoreGenerationWith guard inputs store prefix q ci co (\_ _ -> ioReturn report)

restoreGenerationWith guard inputs store prefix q ci co render = do
  _ <- generationTargets guard inputs prefix q store
  let object = prefix ++ ".mlfco"
      interface = prefix ++ ".mlfci"
      path = prefix ++ ".queries"
  started <- Host.phaseClock
  first <- checkMirror object co
  second <- checkMirror interface ci
  checked <- Host.phaseClock
  let count = length (filter id [first,second])
  case (first,second) of
    (False,False) -> Transaction.install prefix ci co
    (False,True) -> replaceSnapshot object co
    (True,False) -> replaceSnapshot interface ci
    _ -> ioReturn ()
  bytes <- ioBind (render first second) byteArrayFromString
  replaceSnapshot path bytes
  requireSnapshot object co
  requireSnapshot interface ci
  requireSnapshot path bytes
  finished <- Host.phaseClock
  ioReturn ((count,(checked - started) * 1000),(2 - count,(finished - checked) * 1000))

-- Use the regular checked writer, including its independent admission
-- of the exact serialized interface. No paths supplied by cached data
-- are used when extracting this row.
encodeGenerationPair dir prefix object = do
  let path = dir ++ "/unit"
  result <- Artifact.writeOpenObjectRetaining path object >>= AP.need
  case result of
    Artifact.PublishedMetadata ci admitted -> do
      iface <- AP.need admitted
      Transaction.check (Artifact.sameAdmittedInterface iface (Artifact.objectInterface object)) "generation interface changed"
      co <- case object of
        Artifact.OpenCrateObject _ package -> AP.need (Open.packageBytesChecked package)
        _ -> AP.need (Left "generation requires open object")
      requireSnapshot (path ++ ".mlfci") ci
      requireSnapshot (path ++ ".mlfco") co
      physical <- byteArrayDigest co
      Transaction.check (eqString physical (Artifact.crateObjectFingerprint iface)) "generation object digest"
      metadata <- Artifact.openMetadata iface >>= AP.need
      size <- lengthByteArray ci
      digest <- byteArrayDigest ci
      let edges = Separate.pack (map Artifact.encodeDependency (Artifact.crateDependencies iface))
          row = Separate.pack [Artifact.crateId iface,Artifact.semanticFingerprint iface,metadata,prefix ++ ".mlfci",showInt size,digest,edges]
      ioReturn (ci,co,row)

-- Prepare data only. This function has no authority to write a head,
-- install outputs or mint a checked receipt. Only CrateSession's private
-- checked producer publishes, under P and Q after checking fresh inputs.
prepareGeneration :: GenerationAuthority -> String -> String -> String -> String -> String -> Artifact.CrateObject -> String -> QueryGraph.Session -> IO (String,ByteArray,ByteArray,ByteArray,ByteArray)
prepareGeneration store prefix q local expected hint object groups session =
  Transaction.scratch (prefix ++ ".seal-") (\dir -> do
    (ci,co,row) <- encodeGenerationPair dir prefix object
    prepareImage dir store prefix q local expected hint ci co
      (\key -> Image.pack key ci co row groups session))

prepareImage dir store prefix q local expected hint ci co encode = do
  -- Only invalid content or an absent/mismatched head means neither
  -- slot is active. Unsafe paths and failed reads abort publication.
  (last,scanned) <- scanGenerationHead store prefix
  let prior = either (\_ -> Nothing) id scanned
  let slot = case prior of
        Just (GenerationHead _ _ "0" _ _ _ _) -> "1"
        _ -> "0"
      nonce = stringSlice dir (stringLength dir - 12) 12
  epoch <- generationDigest (Separate.pack [last,nonce])
  file <- generationSlot prefix q slot
  owner <- generationDigest prefix
  address <- generationDigest q
  context <- generationDigest local
  input <- generationDigest expected
  let descriptor = generationHeader owner address slot epoch context input
  bytes <- encode (descriptor "")
  blob <- Transaction.stamp bytes
  record <- controlBytes (descriptor blob) hint
  next <- byteArrayDigest record
  Transaction.check (QueryGraph.validHash next && not (eqString next last)) "repeated generation pin"
  ioReturn (file,bytes,record,ci,co)

-- A public file above the transaction bound cannot be journalled.
-- Report that as an output error before invalidating a usable head.
checkRollbackSize path = do
  exists <- hasGenerationFile path
  if exists
    then do
      (message,(handle,_)) <- openByteReaderOrError path Storage.maxBytes
      Transaction.check (eqString message "") ("cannot snapshot checked output: " ++ path)
      closed <- closeByteHandleOrError handle
      Transaction.check (eqString closed "") ("cannot close checked output: " ++ path)
    else ioReturn ()

-- Invalidate the previous head before the public pair can change.
stageGeneration ::
  GenerationAuthority -> String -> String -> String -> String -> String ->
  Artifact.CrateObject -> String -> QueryGraph.Session -> String ->
  (ByteArray -> IO ()) -> IO Bool -> IO (String,ByteArray)
stageGeneration store prefix q local expected hint object groups session report fence current = do
  payload <- prepareGeneration store prefix q local expected hint object groups session
  stageImage store prefix report fence current payload

stageImage store prefix report fence current (file,image,record,ci,co) = do
  let reportPath = prefix ++ ".queries"
      stable = do
        ok <- current
        Transaction.check ok "checked inputs changed during generation publication"
  text <- byteArrayFromString report
  pin <- byteArrayDigest record
  Transaction.check (QueryGraph.validHash pin) "generation record digest"
  checkRollbackSize (prefix ++ ".mlfci")
  checkRollbackSize (prefix ++ ".mlfco")
  replaceSnapshot file image
  stable
  intent <- byteArrayFromString pin
  fence intent
  base <- controlBase store prefix
  requireSnapshot (base ++ ".intent") intent
  installReported prefix ci co reportPath text
  requireSnapshot file image
  requireSnapshot (base ++ ".intent") intent
  stable
  ioReturn (pin,record)

installReported prefix ci co reportPath text = do
  Transaction.install prefix ci co
  replaceSnapshot reportPath text
  requireSnapshot reportPath text
  requireSnapshot (prefix ++ ".mlfco") co
  requireSnapshot (prefix ++ ".mlfci") ci

-- Only a checked compilation may construct this value. Only this module
-- can name the internal publication state.
data SealedGeneration = SealedGeneration String String String Artifact.CrateObject String QueryGraph.Session String

-- Share only parent observations within a single path check. Never
-- retain a name or a physical observation across calls or lock waits.
generationNames windows private protected inputs = do
  parents <- stToIO (newSTArray 1 M.empty)
  let resolve path = case outputParts windows path of
        Left _ -> ioReturn path
        Right (parent, leaf) -> do
          known <- stToIO (readSTArray parents 0)
          let target directory = case directory of
                Nothing -> path
                Just dir -> childPath dir leaf
          case M.lookup compareString parent known of
            Just directory -> ioReturn (target directory)
            Nothing -> do
              present <- directoryExists parent
              directory <- if present then ioBind (canonicalPath parent) (\dir -> ioReturn (Just dir)) else ioReturn Nothing
              stToIO (writeSTArray parents 0 (M.insert compareString parent directory known))
              ioReturn (target directory)
  names <- mapM resolve private
  public <- mapM resolve protected
  sources <- mapM resolve inputs
  ioReturn (names, public, sources)

-- Compare private pairs and all private-to-public physical aliases.
-- plainOrAbsent already probed every private leaf. Keep original input
-- spellings for same-file, including input symlinks.
generationFiles existing others = case existing of
  [] -> ioReturn True
  _ -> do
    present <- existingPaths others
    let visit files paths = case files of
          [] -> ioReturn True
          file : rest -> do
            ok <- distinctFiles [file] (append rest paths)
            if ok then visit rest paths else ioReturn False
    case present of
      Left _ -> ioReturn False
      Right paths -> visit existing paths

-- A candidate can extend this single unlocked check only until it
-- takes P. It carries no file handles or authority to verify or publish.
data GenerationInputs = GenerationInputs Bool String [String] [String]

withinGeneration windows base path =
  let n = stringLength base
      separator code = code == 47 || (windows && code == 92)
   in n > 0 && stringLength path >= n && sameTargetName windows base (stringSlice path 0 n)
        && (stringLength path == n || separator (stringCodeAt base (n - 1)) || separator (stringCodeAt path n))

generationCollision windows names paths = any (\p -> elem (sameTargetName windows) p names) paths

checkGenerationNames windows root names public sources cold = do
  let inputName (path, target) = do
        present <- fileExists path
        if present then canonicalPath path else ioReturn target
  actual <- mapM inputName (zip sources cold)
  Transaction.check (not (any (withinGeneration windows root) (append cold (append actual public)))) "checked store must be a dedicated directory"
  Transaction.check (not (generationCollision windows names (append public actual))) "unsafe checked generation path"

-- All private pairs and known plan paths were checked at discovery.
-- Add only the new private-to-input comparisons for each live layer.
protectGenerationInputs (GenerationInputs windows root names existing) paths = case paths of
  [] -> ioReturn ()
  _ -> do
    let sources = uniquePaths paths
        unsafe = "unsafe checked generation path"
    Transaction.check (not (any (\p -> Host.hasNul p 0) sources)) unsafe
    (_,_,cold) <- generationNames windows [] [] sources
    checkGenerationNames windows root names [] sources cold
    present <- existingPaths sources
    separate <- case present of
      Left _ -> ioReturn False
      Right files -> distinctFiles existing files
    Transaction.check separate unsafe

-- Discovery starts a fresh check. Each operation under P then Q also
-- checks every leaf afresh, including the final control record.
generationTargets guard@(OutputGuard _ locks reserved outputs slot) inputs prefix q store = do
  controls <- controlFiles store prefix
  images <- imageFiles prefix q
  windows <- guardWindows guard
  known <- resolvedQs slot
  let private = append controls images
      checked = append (checkedFiles prefix) reserved
      held = (prefix ++ ".lock") : childPath q ".lock" : append known locks
      protected = uniquePaths (append held (append checked outputs))
      sources = uniquePaths inputs
      root = authorityRoot store
      invalid path = case outputParts windows path of Left _ -> True; Right _ -> False
      distinct names = case names of
        [] -> True
        path : rest -> not (generationCollision windows [path] rest) && distinct rest
      unsafe = "unsafe checked generation path"
  _ <- AP.need (outputParts windows root)
  _ <- AP.need (outputParts windows q)
  Transaction.check (not (any invalid (append private protected) || any (\p -> Host.hasNul p 0) sources)) unsafe
  (names, public, cold) <- generationNames windows private protected sources
  Transaction.check (not (withinGeneration windows q root)) "checked store must be a dedicated directory"
  checkGenerationNames windows root names public sources cold
  leaves <- mapM plainOrAbsent private
  existing <- AP.need (sequenceEither leaves)
  Transaction.check (distinct names) unsafe
  let files = concat existing
  separate <- generationFiles files (append public sources)
  Transaction.check separate unsafe
  case controls of
    [commit,intent] -> ioReturn (commit,intent,GenerationInputs windows root names files)
    _ -> AP.need (Left "invalid generation control paths")

-- The public CI rename, the trusted commit rename, and the return
-- from the enclosing locks are three different milestones.
publishCheckedGeneration guard inputs store prefix q current (SealedGeneration local expected hint object basis session report) =
  AP.attempt (do
    (commit,intent,_) <- generationTargets guard inputs prefix q store
    (pin,record) <- stageGeneration store prefix q local expected hint object basis session report (replaceSnapshot intent) current
    replaceSnapshot commit record
    ioReturn pin)
