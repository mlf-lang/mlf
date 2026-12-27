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
    runCheckedFile,
    runCheckedPlan,
    ReusePolicy (..),
    reusePolicy,
    warmReport,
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
    sameTargetName,
    sessionObjects,
    QueryStorage (..),
    SourceRoot,
    compileSourceRoot,
    compileExpressionRoot,
    compileExpressionRootWithPath,
    rootObject,
    rootDisplayNames,
    rootDictionaryNames,
    rootNames,
    compileSpecFileRetainedUsingInstaller,
    compileSpecFileRetainedInPlan,
  )
where

import qualified Bootstrap.BuiltinPreludeContext as Builtin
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
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.QueryGraph as QueryGraph
import qualified Bootstrap.Resolved as R
import qualified Bootstrap.ST as ST
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as Set
import qualified Bootstrap.SourceInference as Source
import qualified Bootstrap.SourceUnit as Unit
import Bootstrap.Std
import qualified Bootstrap.Std as L
import qualified Bootstrap.Surface as Surface
import Bootstrap.Types
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Pretty as Pretty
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

reusePolicy :: IncrementalMode -> Bool -> IO ReusePolicy
reusePolicy mode verifyAll =
  if isNonIncremental mode || verifyAll
    then ioReturn Ordinary
    else do
      audit <- getEnv "MLF_QUERY_SEMANTIC_AUDIT"
      rename <- getEnv "MLF_RENAME_AUDIT"
      profile <- getEnv "MLF_QUERY_PROFILE"
      failpoint <- getEnv "MLF_QUERY_FAILPOINT"
      ioReturn
        ( if eqString audit "1" || eqString rename "1" || eqString profile "1" || not (eqString failpoint "")
            then Ordinary
            else TryGeneration
        )

data Step = Step String String

-- v3 cannot attest the complete set of reachable payloads before parsing.
-- Keep the decision private and the ordinary publication as the only commit.
data StepDecision = NeedRed

tryCheckedReuse :: Step -> Crate.SpecRead -> IO (Either String StepDecision)
tryCheckedReuse _ _ = ioReturn (Right NeedRed)

finishCheckedPublish :: QueryGraph.Session -> IO (Either String Bool)
finishCheckedPublish = QueryGraph.publish

warmReport :: Query.QueryReport -> Query.QueryReport
warmReport (Query.QueryReport _ _ groups) =
  let cached row = case row of
        Query.GroupResult name members _ semantic key ->
          Query.GroupResult name members True semantic key
      total = L.length groups
   in seq total (Query.QueryReport 0 total (L.map cached groups))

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
newRetainedSession = do
  compiler <- compilerImageDigest
  prelude <- Artifact.newPlanPrelude
  receipts <- stToIO (newSTArray 1 M.empty)
  ioReturn (RetainedSession [] (PlanInputs compiler M.empty prelude) M.empty receipts)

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
  compileStep noOutputs Ordinary mode session verifyAll install (Step file prefix)

-- Only paths cross a step boundary. A plan is decoded once before any
-- checked writer runs, including when the root emits native code.
-- All public locks, checked destinations and post-compile writers are
-- known up front. Private lock names become known as specs are loaded.
-- Keep only their names, never a handle or a snapshot of file identity.
data OutputGuard = OutputGuard [String] [String] [String] (Maybe (STArray IOWorld [String]))

noOutputs = OutputGuard [] [] [] Nothing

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
    Just path -> loadPlanWithPolicy Ordinary mode True verify install path [prefix] outputs
  case active of
    Left message -> ioReturn (Left message)
    Right (current, guard) -> do
      result <- compileStep guard Ordinary mode current verify install (Step file prefix)
      case result of
        Left message -> ioReturn (Left message)
        Right compiled -> do
          -- P now exists. Follow aliases again before giving *any* output
          -- writer the checked result, including unsupported/profile paths.
          checked <- checkOutputs guard
          ioReturn (mapEither (\_ -> (current, compiled)) checked)

compileStep ::
  OutputGuard ->
  ReusePolicy ->
  IncrementalMode ->
  CompilationSession ->
  Bool ->
  (String -> IO (Either String String)) ->
  Step ->
  IO (Either String CompiledCrate)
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
  policy <- reusePolicy mode verifyAll
  result <- compileStep noOutputs policy mode freshSession verifyAll install (Step file prefix)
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
  policy <- reusePolicy mode verifyAll
  loaded <- loadPlanWithPolicy policy mode False verifyAll install plan [prefix] []
  case loaded of
    Left message -> ioReturn (Left message)
    Right (session, guard) -> do
      result <- compileStep guard policy mode session verifyAll install (Step file prefix)
      ioReturn (mapEither (\_ -> ()) result)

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
  loaded <- loadPlanWithPolicy Ordinary mode retainObjects verifyAll install path [] []
  ioReturn (mapEither fst loaded)

loadPlanWithPolicy ::
  ReusePolicy ->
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
      decoded <- readPlanEntries path
      case decoded of
        Left message -> ioReturn (Left message)
        Right entries ->
          prepareOutputs
            mode
            (append roots (map (\(Step _ prefix) -> prefix) entries))
            outputs
            ( \guard -> do
                compiler <-
                  if isNonIncremental mode && not retainObjects
                    then ioReturn ""
                    else compilerImageDigest
                prelude <- Artifact.newPlanPrelude
                receipts <- stToIO (newSTArray 1 M.empty)
                loaded <- loadPlanEntries guard [path] policy mode retainObjects verifyAll install compiler prelude receipts M.empty M.empty entries
                ioReturn (mapEither (\session -> (session, guard)) loaded)
            )

readPlanEntries :: String -> IO (Either String [Step])
readPlanEntries path = do
  present <- fileExists path
  if not present
    then ioReturn (Left ("crate plan does not exist: " ++ path))
    else do
      contents <- readFile path
      ioReturn (planEntries contents)

planEntries contents = do
  fields <- Separate.unpack contents
  case fields of
    ["MLF-CRATE-PLAN-1", entries] -> do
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
    _ -> Left "invalid crate plan"

loadPlanEntries guard plans policy mode retainObjects verifyAll install compiler prelude receipts headers objects entries =
  let session = RetainedSession plans (PlanInputs compiler headers prelude) objects receipts
   in case entries of
        [] -> ioReturn (Right session)
        step@(Step _ prefix) : rest -> do
          result <- compileStep guard policy mode session verifyAll install step
          case result of
            Left message -> ioReturn (Left message)
            Right compiled -> case compiledMetadata compiled of
              Nothing -> ioReturn (Left "crate plan publication lacks metadata")
              Just header -> do
                path <- canonicalPath (prefix ++ ".mlfci")
                let nextHeaders = M.insert compareString path header headers
                    nextObjects =
                      if retainObjects
                        then M.insert compareString path (compiledObject compiled) objects
                        else objects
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

compileSourcesRetainedUsingPlan = compileSourcesRetainedUsingPlanWithMode noOutputs Incremental []

compileSourcesRetainedUsingPlanWithMode guard mode paths makeObject planInputs contractsFor addPrelude verifyAll install shareEncoding spec sources interfaces prefix =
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
            result <- compileGraphSourcesWithMode guard mode inputs makeObject planInputs verifyAll updated rows prepared prefix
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
              Right (object, metadata, compiler) -> ioReturn (Right (CompiledCrate object rows metadata compiler M.empty (map snd (Crate.specSources spec))))

data QueryStorage = MemoryQueries | FileQueries String | DefaultFileQueries String

data SourceRoot = SourceRoot Artifact.CrateObject (Map String String) (Map String String) Modules.Names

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
compileSourceRoot storage mode identity entry sources interfaces =
  let inventory = map (\source -> (Modules.moduleIdentity source, Modules.sourcePath source)) sources
      spec = Crate.CrateSpec identity entry mode inventory (map fst interfaces) "" ""
   in case Crate.prepareFileCratePhased preparedFileCrate spec interfaces sources of
        Left err -> ioReturn (Left err)
        Right prepared ->
          compilePreparedSourceRoot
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

compilePreparedSourceRoot storage spec interfaces names prepared = do
  let dictionaries = M.map (Modules.displayNames names) (fileNames prepared)
      display = Modules.displayNames (M.union compareString dictionaries names)
  result <-
    withSourceQueries
      storage
      ( \begin compiler ->
          checkCrateGroups
            Artifact.makeTransientOpenObject
            begin
            compiler
            False
            spec
            (Artifact.contractRows interfaces)
            prepared
            ( \object _ session _ _ -> do
                published <- QueryGraph.publish session
                ioReturn
                  ( mapEither
                      ( \_ ->
                          SourceRoot
                            object
                            names
                            dictionaries
                            (case fileModules prepared of Crate.CompilationModules bindings _ _ -> Modules.bindingNames bindings)
                      )
                      (mapLeft sourceStorageError published)
                  )
            )
      )
  ioReturn (mapLeft (sourceGroupError display) result)

sourceStorageError message = Compiler.prettyError (CompileError Verification message)

withSourceQueries storage use =
  let memory = use QueryGraph.beginMemory "in-memory"
      disk optional path = do
        let directory = Query.cachePath path; graph = directory ++ "/query-graph-v3"
        -- Probe the directory and the OS lock before starting any source work.
        -- A read-only working tree can still compile with the default policy.
        created <- QueryGraph.prepareDirectories graph
        let unavailable message =
              if optional
                then memory
                else ioReturn (Left (sourceStorageError (message ++ ": " ++ directory)))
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
                  sourceStorageError
                  use
   in case storage of
        MemoryQueries -> memory
        FileQueries path -> disk False path
        DefaultFileQueries path -> disk True path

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

-- A successful acquisition has one owner. Close once, including on Left.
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

-- Only split at native separators. Keep the trailing separator of the
-- parent, including /, drive roots and UNC shares. Never realpath a
-- not-yet-created PREFIX or replace its last component with a link target.
outputParts :: Bool -> String -> Either String (String, String)
outputParts windows path =
  let size = stringLength path
      start :: Int -> Int
      start i =
        if i == 0
          then 0
          else
            let c = stringCodeAt path (i - 1)
             in if c == 47 || (windows && c == 92) then i else start (i - 1)
      driveRelative = windows && size >= 2 && stringCodeAt path 1 == 58 && start size == 0
      at = if driveRelative then 2 else start size
      leaf = stringSlice path at (size - at)
      parent = if at == 0 then "." else if driveRelative then stringSlice path 0 2 ++ "." else stringSlice path 0 at
   in do
        ensure (not (Host.hasNul path 0)) "file path contains NUL"
        ensure (not (elem eqString leaf ["", ".", ".."])) "invalid crate output prefix"
        -- Win32 strips trailing dots/spaces and interprets colons as streams.
        let lastCode = stringCodeAt leaf (stringLength leaf - 1)
        ensure (not windows || (lastCode /= 32 && lastCode /= 46 && not (any (\i -> stringCodeAt leaf i == 58) (range 0 (stringLength leaf - 1))))) "invalid crate output prefix"
        Right (parent, leaf)

childPath :: String -> String -> String
childPath parent leaf =
  if stringCodeAt parent (stringLength parent - 1) == 47 then parent ++ leaf else parent ++ "/" ++ leaf

-- Probe the leaf itself. fileExists follows links and cannot distinguish
-- dangling links, FIFOs or an inaccessible parent from absence.
pathKind :: String -> IO (Either String String)
pathKind path =
  let failed = Left ("cannot inspect path: " ++ path)
   in if Host.hasNul path 0
        then ioReturn failed
        else do
          reply <- processSupervisor (Host.packProcessFields ["MLF-PROCESS-1", "path-kind", path])
          ioReturn
            ( case reply of
                "0\0regular\0" -> Right "regular"
                "0\0missing\0" -> Right "missing"
                "0\0directory\0" -> Right "directory"
                "0\0other\0" -> Right "other"
                _ -> failed
            )

-- Return the existing regular files for the physical input checks.
plainOrAbsent :: String -> IO (Either String [String])
plainOrAbsent path = do
  kind <- pathKind path
  let unsafe = Left ("unsafe crate output path: " ++ path)
  case kind of
    Right "missing" -> ioReturn (Right [])
    Right "regular" -> do
      actual <- canonicalPath path
      ioReturn (if eqString actual path then Right [path] else unsafe)
    _ -> ioReturn unsafe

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
outputWindows = do
  executable <- getExecutablePath
  ioReturn (Host.driveRoot executable || Host.uncRoot executable)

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
  let visit remaining paths = case remaining of
        [] -> ioReturn True
        lock : rest -> do
          distinct <- mapM (differentFiles lock) paths
          if all id distinct then visit rest paths else ioReturn False
  first <- existingPaths left
  case first of
    Left _ -> ioReturn False
    Right [] -> ioReturn True
    Right files -> do
      second <- existingPaths right
      case second of
        Left _ -> ioReturn False
        Right [] -> ioReturn True
        Right paths -> visit files paths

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

-- Checked publication only writes suffixed files, never the bare PREFIX.
-- Callers legitimately place a sibling directory (e.g. PREFIX/inference-cache)
-- or an emitted object at bare PREFIX alongside PREFIX.{mlfco,mlfci,lock}.
checkedFiles prefix = map (\suffix -> prefix ++ suffix) [".mlfco", ".mlfci", ".mlfco.new", ".mlfci.new", ".queries", ".query-profile"]

reservedOutput :: Either String ()
reservedOutput = Left "native object output would replace a compilation input or report (reserved crate lock)"

checkOutputs :: OutputGuard -> IO (Either String ())
checkOutputs (OutputGuard _ _ [] _) = ioReturn (Right ())
checkOutputs (OutputGuard locks reservedChecked outputs slot) = do
  windows <- outputWindows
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
      let guard = OutputGuard locks reservedChecked paths slot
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
withOutputLock (OutputGuard locks _ outputs slot) prefix inputs use = do
  windows <- outputWindows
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
                          if eqString current directory && not collision && separate && private then use target else unsafe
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
compileGraphSourcesWithMode guard mode inputs makeObject planInputs verify spec interfaces prepared output = case mode of
  Incremental -> do
    let directory = Query.cachePath (specCache spec)
    if Host.hasNul directory 0
      then ioReturn (Left "file path contains NUL")
      else do
        created <- Query.cacheCommand ["/bin/mkdir", "-p", directory]
        if created /= 0
          then ioReturn (Left "cannot create query graph cache directory")
          else withOutputLock guard output inputs (compileGraphSources guard directory inputs makeObject planInputs verify spec interfaces prepared)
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
               in checkCrateGroupsDirect
                    makeObject
                    spec
                    interfaces
                    prepared
                    ( \object statistics outputStarted -> do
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
                            cleaned <- removeStaleQueriesReport queriesPath
                            case cleaned of
                              Left message -> ioReturn (Left message)
                              Right () -> do
                                QueryGraph.elapsed statistics 4 outputStarted
                                QueryGraph.writeProfile (prefix ++ ".query-profile") statistics
                                ioReturn (Right (object, metadata, compiler))
                    )
          )

compileGraphSources (OutputGuard locks reservedChecked outputs slot) directory inputs makeObject planInputs verify spec interfaces prepared prefix = do
  parent <- canonicalPath directory
  windows <- outputWindows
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
      runLockedQueries
        (CrateGraph.openFileQueries directory)
        lock
        planInputs
        id
        ( \begin compiler -> do
            -- A writer alias can appear while waiting for Q. Recheck
            -- inside withHeldLock, before opening the graph or publishing.
            distinct <- apartFrom [path] writers
            if not distinct
              then ioReturn unavailable
              else do
                rememberQ slot path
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

checkCrateGroupsDirect makeObject spec rows prepared complete = do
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
    PlannedCrate source -> CrateGraph.compileFileDirectWithFiles memberFile (specIdentity spec) imported protected source
    LoweredScript lowered -> CrateGraph.compileLoweredDirectWithFiles memberFile lowered (specIdentity spec) imported
  case compiled of
    Left message -> ioReturn (Left message)
    Right (CrateGraph.DirectResult fragments contracts _ stats) ->
      seq
        stats
        ( let linked = pruneCheckedProjections prepared (simplifyCheckedProjections fragments)
           in case graphInterface spec rows prepared linked contracts of
                Left message -> ioReturn (Left message)
                Right iface -> do
                  started <- QueryGraph.clock stats
                  made <- makeObject iface (map snd interfaces) (map (\(n, f, _) -> (n, f)) linked)
                  case made of
                    Left message -> ioReturn (Left message)
                    Right object -> complete object stats started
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
                  if length rows == arity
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
            let candidates (_, fragment, ids) = case (ids, Open.bindings fragment, Open.body fragment) of
                  ([i], [(name, ty)], XLet binder (XProjection _ _) _) ->
                    if X.equalName binder name && null (Artifact.entrySignatures "" [(X.nameHint name, ty)])
                      then Just (V.toInt i, X.nameHint name)
                      else Nothing
                  _ -> Nothing
                projections = mapMaybe candidates fragments
                visible =
                  concatMap
                    ( \part -> case Crate.compilationExports part of
                        Right exports -> Set.toList (Modules.visible exports)
                        Left _ -> []
                    )
                    modules
                root entity = case Modules.termId terms entity of Right i -> Just (V.toInt i); Left _ -> Nothing
                roots = IS.fromList (V.toInt main : mapMaybe root visible)
                references =
                  Set.fromList
                    compareString
                    ( concatMap
                        ( \(_, f, _) ->
                            map (compose X.nameHint fst) (Open.parameters f)
                        )
                        fragments
                    )
                removable =
                  IS.fromList
                    ( map
                        fst
                        ( filter
                            ( \(i, name) ->
                                not (IS.member i roots) && not (Set.member compareString name references)
                            )
                            projections
                        )
                    )
             in if null projections
                  then fragments
                  else
                    filter
                      ( \(_, _, ids) -> case ids of
                          [i] -> not (IS.member (V.toInt i) removable)
                          _ -> True
                      )
                      fragments
          else fragments
      _ -> fragments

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
  compileSpecFileRetainedForWithMode noOutputs Ordinary Incremental [] Artifact.makeOpenObject (Just inputs) verifyAll install (Step file prefix)

loadStepInputs ::
  forall a.
  ReusePolicy ->
  Step ->
  ([String] -> IO (Either String a)) ->
  IO (Either String (CrateSpec, [SourceModule], a, Maybe [Crate.SourceStamp]))
loadStepInputs policy step@(Step file _) load = do
  decoded <- Crate.readSpec file
  case decoded of
    Left message -> ioReturn (Left message)
    Right input@(Crate.SpecRead spec _) -> do
      decision <- case policy of
        Ordinary -> ioReturn (Right NeedRed)
        TryGeneration -> tryCheckedReuse step input
      case decision of
        Left message -> ioReturn (Left message)
        Right NeedRed -> Crate.loadDecodedSpec False load spec

compileSpecFileRetainedForWithMode guard policy mode plans makeObject planInputs verifyAll install step@(Step file prefix) =
  if isNonIncremental mode && verifyAll
    then ioReturn (Left "--no-incremental cannot be combined with -Zincremental-verify-ich")
    else do
      prelude <- case planInputs of
        Nothing -> Artifact.newPlanPrelude
        Just (PlanInputs _ _ previous) -> ioReturn previous
      let retained = case planInputs of
            Nothing -> M.empty
            Just (PlanInputs _ previous _) -> previous
          load = Artifact.loadGraphWithPreludeContracts (Just prelude) retained
      loaded <- loadStepInputs policy step (load [] [])
      case loaded of
        Left message -> ioReturn (Left message)
        Right (spec, sources, interfaces, _) -> do
          result <-
            compileSourcesRetainedUsingPlanWithMode
              guard
              mode
              (file : plans)
              makeObject
              planInputs
              id
              (Crate.withPreludeMetadataUsing fst (compose Right fst) (load [] interfaces))
              verifyAll
              install
              True
              spec
              sources
              interfaces
              prefix
          case result of
            Left message -> ioReturn (Left message)
            Right (CompiledCrate object rows metadata compiler _ paths) -> case prelude of
              Artifact.PlanPrelude slot -> do
                admitted <- stToIO (readSTArray slot 0)
                let headers = M.union compareString retained admitted
                ioReturn (Right (CompiledCrate object rows metadata compiler headers paths))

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
compileExpressionRootWithPath storage path identity owner entry names interfaces (ownData, ownClasses) lowered =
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
        Nothing -> ioReturn (Left (CompileError Inference "class lowering lost the script entry declaration"))
        Just slot ->
          compilePreparedSourceRoot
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

evaluateStep :: forall s. Session s -> SolveStep -> ST s (Either String (Session s))
evaluateStep = evaluateStepUsing G.unify

evaluateStepUsing ::
  forall s.
  ([(Int, Int)] -> Graph -> Either String Graph) ->
  Session s ->
  SolveStep ->
  ST s (Either String (Session s))
evaluateStepUsing unifyGraph state step = case step of
  Instantiate edge -> instantiateClosedUsing unifyGraph (C.fromGen edge) (C.toNode edge) state
  ProjectCase fields -> projectCaseFields fields state

evaluateSteps :: forall s. Session s -> [SolveStep] -> ST s (Either String (Session s))
evaluateSteps = evaluateStepsUsing G.unify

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

unifyProjection ::
  [(Int, Int)] ->
  Graph ->
  ScopeIndex ->
  IntMap Node ->
  IntSet ->
  Either String ([(Int, Node)], Rank.MapIndex Node, Int, Graph)
unifyProjection = unifyProjectionUsing G.unify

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

unifyDistinct :: forall s. [(Int, Int)] -> Session s -> ST s (Either String (Session s))
unifyDistinct = unifyDistinctUsing G.unify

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
expandedFallbackPlan ::
  forall s.
  [(Int, Int)] ->
  Session s ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  ST s (Either String (Graph, [(Int, Node)], [(Int, Node)]))
expandedFallbackPlan = expandedFallbackPlanUsing G.unify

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

unifyExpandedFallback ::
  forall s.
  [(Int, Int)] ->
  Session s ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  ST s (Either String (Session s))
unifyExpandedFallback = unifyExpandedFallbackUsing G.unify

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

instantiateWithFreshBottom :: forall s. Int -> Int -> Session s -> ST s (Either String (Session s))
instantiateWithFreshBottom = instantiateWithFreshBottomUsing G.unify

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
