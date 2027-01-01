-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module MLF.PlanBuild (run, runDag, installedTerm, installedLLVM, installedNative, objectCommand, objectCommandWith, moduleCommand) where

import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateCodegen as CrateCodegen
import qualified Bootstrap.CrateSession as Session
import qualified Bootstrap.Host as Host
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.NCG as NCG
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.Std as S
import Bootstrap.Types
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Type as TargetType
import qualified MLF.CrateNativeCommand as Native
import qualified MLF.NativeBuild as Output
import qualified MLF.PreparedCompiler as Prepared
import MLF.Primitive
import qualified Package.Build as B
import qualified Package.Json as J
import qualified Package.Manifest as M
import qualified Package.OS as O
import qualified Package.RuntimeLibs as RuntimeLibs
import qualified Package.Scheduler as Scheduler

options acc args = case args of
  flag : rest ->
    if eqString flag "--no-incremental"
      then do
        O.require (S.not (J.has "--no-incremental" acc)) "duplicate build option: --no-incremental"
        options (J.set "--no-incremental" (J.Boolean True) acc) rest
      else
        if O.starts "--backend=" flag
          then do
            updated <- B.chooseBackend acc (O.drop 10 flag)
            options updated rest
          else buildOptions acc args
  [] -> ioReturn acc

buildOptions acc args = case args of
  key : value : rest -> do
    O.require
      ( S.elem
          eqString
          key
          [ "--plan",
            "--target",
            "--crate-layout",
            "--schedule",
            "--link-mode",
            "--build-dir",
            "--cache-dir",
            "--build-report",
            "-o"
          ]
      )
      ("unknown build option: " ++ key)
    O.require
      ( S.not (J.has key acc)
          && S.not (eqString value "")
          && S.not (eqString value "--no-incremental")
          && S.not (eqString value "-Zincremental-verify-ich")
      )
      ("duplicate, empty or reserved build option value: " ++ key)
    options (J.set key (J.str value) acc) rest
  _ -> O.fatal "missing value for build option"

choose key allowed value = do
  O.require (S.elem eqString value allowed) ("invalid " ++ key ++ ": " ++ value)
  ioReturn (key, J.str value)

requireResult :: forall a. Either String a -> IO a
requireResult = S.either O.fatal ioReturn

crateSpec noIncremental b pkg maybeTarget path identity entry modules imports noPrelude = do
  let key = J.getText "sha256" "" (J.get "compiler" (B.tools b))
      queries = B.cacheDirectory b ++ "/.queries/" ++ identity ++ "/" ++ key
      builtin = B.cacheDirectory b ++ "/.queries/builtin-prelude/" ++ key ++ "/unit"
  O.mkdir path
  if noIncremental then ioReturn () else O.mkdir queries
  O.mkdir (O.parent builtin)
  staged <- B.stageCrateSources b pkg maybeTarget path modules
  let mapping = S.map B.packPair staged
  writeFile
    (path ++ "/crate.spec")
    ( B.pack
        [ "MLF-CRATE-1",
          identity,
          entry,
          if noPrelude then "true" else "false",
          B.pack mapping,
          B.pack (S.map (\dep -> dep ++ "/unit.mlfci") imports),
          queries,
          builtin
        ]
    )

-- Checked releases retain their admitted on-disk interfaces in either schedule.
prepareLibraries noIncremental b fused noPrelude packages done steps = case packages of
  [] -> ioReturn (done, S.reverse steps)
  pkg : rest -> do
    let deps = B.directLibraries pkg done; name = M.packageName pkg
    if fused && S.not (M.isRelease pkg)
      then do
        let dir = B.directory b ++ "/libraries/" ++ name
        crateSpec noIncremental b pkg Nothing dir (M.crateIdentity pkg "library") "" (M.packageModules pkg) deps noPrelude
        prepareLibraries
          noIncremental
          b
          fused
          noPrelude
          rest
          ((name, dir) : done)
          (B.pack [dir ++ "/crate.spec", dir ++ "/unit"] : steps)
      else do
        result <- B.checkedLibraryResult b pkg deps noPrelude
        prepareLibraries noIncremental b fused noPrelude rest ((name, B.importPath result) : done) steps

timed b name action = do
  start <- Host.phaseClock
  value <- action
  end <- Host.phaseClock
  B.record b "stages" (J.object [("name", J.str name), ("wall_ms", J.num (end - start))])
  ioReturn value

emitFused mode emit b session native root deps = do
  let prefix = root ++ "/unit"
      metadata = prefix ++ ".mlfci"
      spec = root ++ "/crate.spec"
      dir = B.directory b
      report = dir ++ "/native-report.json"
  compiled <- ioBind (Session.compileInSessionWithMode mode session False Prepared.installCompilerPrelude spec prefix) requireResult
  rows <-
    if native
      then do
        iface <- ioBind (Artifact.readInterface metadata) requireResult
        B.nativeChoices b J.empty (S.map Artifact.dependencyPath (Artifact.crateDependencies iface))
      else ioReturn []
  chunks <-
    if native
      then do
        args <- B.nativeArguments b dir (S.filter B.eligibleNative rows) report
        case args of
          ["--native-request", request] -> do
            (plan, path) <- Native.programRequest request
            Native.emitRetained
              plan
              path
              prefix
              (Session.compiledHeaders compiled)
              (Session.sessionObjects session)
              (Session.compiledInterfaces compiled)
              (Session.compiledObject compiled)
          _ -> O.fatal "invalid generated native request"
      else do
        checked <- ioBind (Prepared.linkCompiledCrateRetaining (Session.sessionObjects session) compiled) requireResult
        requireResult (emit (Prepared.compiledStrictFields compiled) (Prepared.compiledNewtypes compiled) checked)
  writeFile (dir ++ "/program.ll") (S.concatStrings chunks)
  choices <- if native then J.read report else ioReturn B.emptyNativeReport
  inventory <- B.nativeLinkInventory rows choices
  J.write (dir ++ "/native-dependencies.json") inventory
  B.saveCrateClosure root deps

emitSplit b pkg name target entry modules deps noPrelude native profile = do
  let kind = "target-" ++ name; identity = M.crateIdentity pkg kind
  compilation <-
    if B.directCrate b identity
      then
        if native
          then B.compilePackageTargetFor (Just target) b pkg kind identity entry modules deps noPrelude profile
          else B.compileTargetCrateResultFor (Just target) b pkg kind identity entry modules deps noPrelude
      else B.compileCrateResultFor (Just target) b pkg kind entry modules deps noPrelude
  let crate = B.artifactPath compilation
  metaHash <- fileDigest (crate ++ "/unit.mlfci")
  objHash <- fileDigest (crate ++ "/unit.mlfco")
  emission <-
    if native
      then B.emitPackageCrate b identity crate metaHash objHash profile
      else B.emitCrateResultUsing b identity crate metaHash objHash (Just [])
  ioReturn (crate, B.artifactPath emission)

data PendingPublication = PendingMeta Artifact.PublishedMetadata | PendingCompiled Session.CompiledCrate

writeOutputChunks :: String -> [String] -> IO ()
writeOutputChunks path chunks =
  if eqString path "" then ioReturn () else writeFile path (S.concatStrings chunks)

savePendingCrate :: Bool -> STArray IOWorld (Maybe PendingPublication) -> Session.CompiledCrate -> IO ()
savePendingCrate retainObjects pendingSlot compiled =
  if retainObjects
    then stToIO (writeSTArray pendingSlot 0 (Just (PendingCompiled compiled)))
    else case Session.compiledMetadata compiled of
      Nothing -> ioReturn ()
      Just meta -> stToIO (writeSTArray pendingSlot 0 (Just (PendingMeta meta)))

emitCachedOutput ::
  (String -> Bool -> Checked.CheckedTerm -> IO (Either String CrateCodegen.CodegenResult)) ->
  String ->
  String ->
  Checked.CheckedTerm ->
  String ->
  IO (Either String ())
emitCachedOutput generate cache report checked output =
  case TargetType.checkExecutableType (Checked.typeOf checked) of
    Left message -> ioReturn (Left message)
    Right () -> do
      generated <- generate cache False checked
      case generated of
        Left message -> ioReturn (Left message)
        Right value -> do
          saved <- CrateCodegen.saveReport report value
          case saved of
            Left message -> ioReturn (Left message)
            Right ok -> do
              writeOutputChunks output (CrateCodegen.codeChunks ok)
              ioReturn (Right ())

runEmitLibraryCompiled ::
  Session.IncrementalMode ->
  Bool ->
  STArray IOWorld (Maybe PendingPublication) ->
  Session.CompilationSession ->
  String ->
  String ->
  String ->
  Maybe String ->
  String ->
  IO (Either String ())
runEmitLibraryCompiled mode retainObjects pendingSlot session spec prefix request report output = do
  parsed@(Native.LibraryRequest identity contract supplied providers unfoldingsOut unfoldingTables) <- Native.libraryRequest request
  compiledRes <- Session.compileForEmit mode session False Prepared.installCompilerPrelude Nothing spec prefix (output : Native.libraryOutputs parsed report)
  case compiledRes of
    Left message -> ioReturn (Left message)
    Right (_, compiled) -> do
      metadata <- canonicalPath (prefix ++ ".mlfci")
      let root = Session.compiledObject compiled
          rows = S.snoc (Session.compiledInterfaces compiled) (metadata, Artifact.objectInterface root)
      proof <- case report of
        Nothing -> ioReturn supplied
        Just path -> Native.recordedLibraryProof path metadata rows supplied providers unfoldingTables
      chunks <- Native.emitLibraryRetaining (Session.compiledHeaders compiled metadata) (ioReturn (Right (rows, root))) identity contract proof providers unfoldingsOut unfoldingTables
      writeOutputChunks output chunks
      savePendingCrate retainObjects pendingSlot compiled
      ioReturn (Right ())

unsupportedCommand :: [String] -> IO (Either String ())
unsupportedCommand args =
  ioReturn (Left ("unsupported in-session compiler command: " ++ S.intercalate " " args))

isPlanValueOption :: String -> Bool
isPlanValueOption option =
  S.elem
    eqString
    option
    [ "-o",
      "--steps",
      "--object",
      "--target",
      "--object-context",
      "--codegen-cache",
      "--query-report",
      "--native-request",
      "--closure-report",
      "--cache",
      "--interface",
      "--installed"
    ]

isReservedPlanIncrementalFlag :: String -> Bool
isReservedPlanIncrementalFlag value =
  eqString value "--no-incremental" || eqString value "-Zincremental-verify-ich"

stripPlanNoIncremental :: Bool -> [String] -> Either String (Bool, [String])
stripPlanNoIncremental seen = go seen []
  where
    go hasFlag acc remaining = case remaining of
      [] -> Right (hasFlag, S.reverse acc)
      "--no-incremental" : rest ->
        if hasFlag
          then Left "duplicate --no-incremental"
          else go True acc rest
      "-Zincremental-verify-ich" : _ ->
        Left "unexpected -Zincremental-verify-ich"
      opt : val : rest ->
        if isPlanValueOption opt
          then
            if isReservedPlanIncrementalFlag val
              then Left ("invalid option value for " ++ opt ++ ": " ++ val)
              else go hasFlag (val : opt : acc) rest
          else go hasFlag (opt : acc) (val : rest)
      single : rest ->
        go hasFlag (single : acc) rest

runEmitChecked ::
  Bool ->
  Bool ->
  Bool ->
  STArray IOWorld (Maybe PendingPublication) ->
  Session.CompilationSession ->
  [String] ->
  [String] ->
  IO (Either String ())
runEmitChecked hookNoInc seenInArgs retainObjects pendingSlot session fullArgs rest =
  case stripPlanNoIncremental seenInArgs rest of
    Left message -> ioReturn (Left message)
    Right (cliNoInc, cleanRest) -> case cleanRest of
      [spec, "-o", prefix] -> do
        modeRes <- Session.resolveIncrementalMode (hookNoInc || cliNoInc) False
        case modeRes of
          Left message -> ioReturn (Left message)
          Right mode -> do
            compiledRes <- Session.compileInSessionWithMode mode session False Prepared.installCompilerPrelude spec prefix
            case compiledRes of
              Left message -> ioReturn (Left message)
              Right compiled -> do
                savePendingCrate retainObjects pendingSlot compiled
                ioReturn (Right ())
      _ -> unsupportedCommand fullArgs

runEmitLibrary ::
  Bool ->
  Bool ->
  Bool ->
  STArray IOWorld (Maybe PendingPublication) ->
  Session.CompilationSession ->
  [String] ->
  [String] ->
  String ->
  IO (Either String ())
runEmitLibrary hookNoInc seenInArgs retainObjects pendingSlot session fullArgs rest output =
  case stripPlanNoIncremental seenInArgs rest of
    Left message -> ioReturn (Left message)
    Right (cliNoInc, cleanRest) -> case cleanRest of
      [metadata, "--installed", plan, "--native-request", request] ->
        if cliNoInc
          then unsupportedCommand fullArgs
          else do
            _ <- ioBind (Session.resolveIncrementalMode hookNoInc False) requireResult
            chunks <- installedNative Native.installedLibrary metadata plan request output Nothing
            writeOutputChunks output chunks
            ioReturn (Right ())
      [metadataFile, "--native-request", request] ->
        if cliNoInc
          then unsupportedCommand fullArgs
          else do
            modeRes <- Session.resolveIncrementalMode hookNoInc False
            case modeRes of
              Left message -> ioReturn (Left message)
              Right _ -> do
                Native.LibraryRequest identity contract proof providers unfoldingsOut unfoldingTables <-
                  Native.libraryRequest request
                chunks <- Native.emitLibrary metadataFile identity contract proof providers unfoldingsOut unfoldingTables
                writeOutputChunks output chunks
                ioReturn (Right ())
      spec : "-o" : prefix : opts -> do
        modeRes <- Session.resolveIncrementalMode (hookNoInc || cliNoInc) False
        case modeRes of
          Left message -> ioReturn (Left message)
          Right mode -> case opts of
            ["--native-request", request] ->
              runEmitLibraryCompiled mode retainObjects pendingSlot session spec prefix request Nothing output
            ["--native-request", request, "--closure-report", report] ->
              runEmitLibraryCompiled mode retainObjects pendingSlot session spec prefix request (Just report) output
            _ -> unsupportedCommand fullArgs
      _ -> unsupportedCommand fullArgs

-- This consumer has no spec, source compiler, or incremental store.
installed plan metadata =
  ioBind (B.installedClosure (\() -> S.mapOptional S.fst Prepared.cratePrelude) plan metadata) requireResult

installedTerm :: String -> String -> IO Checked.CheckedTerm
installedTerm plan metadata = do
  closure <- installed plan metadata
  requireResult (B.installationTerm closure)

installedLLVM plan metadata output = do
  closure <- installed plan metadata
  if eqString output "" then ioReturn () else Native.protectOutputs [output] (plan : B.installationFiles closure)
  (checked, strictRows, newtypeRows) <- requireResult (B.linkInstallation closure)
  _ <- requireResult (TargetType.checkExecutableType (Checked.typeOf checked))
  requireResult (LLVM.emitCheckedChunksWithFacts strictRows newtypeRows False checked)

installedNative emit metadata plan request output target = do
  closure <- installed plan metadata
  emit closure plan request output target

runEmitLLVMInterface :: [String] -> [String] -> String -> IO (Either String ())
runEmitLLVMInterface fullArgs rest output = case rest of
  [metadata, "--installed", plan] -> do
    chunks <- installedLLVM plan metadata output
    writeOutputChunks output chunks
    ioReturn (Right ())
  [metadata, "--installed", plan, "--native-request", request] -> do
    chunks <- installedNative Native.installedProgram metadata plan request output Nothing
    writeOutputChunks output chunks
    ioReturn (Right ())
  [metadataFile, "--native-request", request] -> do
    (plan, report) <- Native.programRequest request
    chunks <- Native.emitFile plan report metadataFile
    writeOutputChunks output chunks
    ioReturn (Right ())
  [metadataFile, "--cache", cache, "--query-report", report] -> do
    linked <- Prepared.linkCrateFileWithFacts metadataFile
    case linked of
      Left message -> ioReturn (Left message)
      Right (checked, strictRows, newtypeRows) ->
        emitCachedOutput (CrateCodegen.emitCrateCheckedWithFacts strictRows newtypeRows) cache report checked output
  _ -> unsupportedCommand fullArgs

runEmitLLVMSpec :: Session.IncrementalMode -> Session.CompilationSession -> [String] -> String -> String -> [String] -> String -> IO (Either String ())
runEmitLLVMSpec mode session fullArgs spec prefix opts output = case opts of
  ["--native-request", request] -> do
    (plan, report) <- Native.programRequest request
    compiledRes <- Session.compileForEmit mode session False Prepared.installCompilerPrelude Nothing spec prefix [output, report]
    case compiledRes of
      Left message -> ioReturn (Left message)
      Right (_, compiled) -> do
        chunks <-
          Native.emitRetained
            plan
            report
            prefix
            (Session.compiledHeaders compiled)
            (Session.sessionObjects session)
            (Session.compiledInterfaces compiled)
            (Session.compiledObject compiled)
        writeOutputChunks output chunks
        ioReturn (Right ())
  ["--codegen-cache", cache, "--query-report", report] -> do
    compiledRes <- Session.compileForEmit mode session False Prepared.installCompilerPrelude Nothing spec prefix [output, report]
    case compiledRes of
      Left message -> ioReturn (Left message)
      Right (_, compiled) -> do
        linked <- Prepared.linkCompiledCrateRetaining (Session.sessionObjects session) compiled
        case linked of
          Left message -> ioReturn (Left message)
          Right checked ->
            emitCachedOutput
              (CrateCodegen.emitCrateCheckedWithFactsUsing (Prepared.compiledStrictFields compiled) (Prepared.compiledNewtypes compiled) (Session.compiledCompilerDigestIO compiled))
              cache
              report
              checked
              output
  _ -> unsupportedCommand fullArgs

runEmitLLVM :: Bool -> Bool -> Session.CompilationSession -> [String] -> [String] -> String -> IO (Either String ())
runEmitLLVM hookNoInc seenInArgs session fullArgs rest output =
  case stripPlanNoIncremental seenInArgs rest of
    Left message -> ioReturn (Left message)
    Right (cliNoInc, cleanRest) -> case cleanRest of
      "--interface" : tailArgs ->
        if cliNoInc
          then unsupportedCommand fullArgs
          else do
            modeRes <- Session.resolveIncrementalMode hookNoInc False
            case modeRes of
              Left message -> ioReturn (Left message)
              Right _ -> runEmitLLVMInterface fullArgs tailArgs output
      spec : "-o" : prefix : opts -> do
        modeRes <- Session.resolveIncrementalMode (hookNoInc || cliNoInc) False
        case modeRes of
          Left message -> ioReturn (Left message)
          Right mode -> runEmitLLVMSpec mode session fullArgs spec prefix opts output
      _ -> unsupportedCommand fullArgs

-- The compiler CLI and the in-process DAG use identical parsing,
-- preparation and publication for object jobs. The command output stream
-- remains diagnostic-only. -o continues to name the metadata prefix.
objectCommand verify kind args = objectCommandWith False verify kind args

objectCommandWith noIncremental verify kind args = do
  pending <- stToIO (newSTArray 1 Nothing)
  runObjectCommand Nothing False noIncremental False pending Session.freshSession verify kind args

runObjectCommand ::
  forall e.
  Maybe B.LinkPlan ->
  Bool ->
  Bool ->
  Bool ->
  STArray IOWorld (Maybe PendingPublication) ->
  Session.CompilationSession ->
  Bool ->
  String ->
  [String] ->
  IO (Either e ())
runObjectCommand links hookNoInc seenInArgs retain pending session verify kind args = do
  let invalid = O.fatal "expected build --emit object|library-object --object PATH followed by the crate arguments"
  (cliNoInc0, stripped) <- case stripPlanNoIncremental seenInArgs args of
    Left message -> O.fatal message
    Right parsed -> ioReturn parsed
  (output, fields) <- case stripped of
    "--object" : path : rest -> ioReturn (path, rest)
    _ -> case S.reverse stripped of
      path : "--object" : rest -> ioReturn (path, S.reverse rest)
      _ -> invalid
  O.require
    (S.not (eqString output "" || O.starts "--" output || S.elem eqString "--object" fields))
    "invalid or duplicate --object"
  let parseOptions cliNoInc mTarget mContext rest = case rest of
        "--no-incremental" : more ->
          if cliNoInc
            then O.fatal "duplicate --no-incremental"
            else parseOptions True mTarget mContext more
        "--object-context" : digest : more -> case mContext of
          Just _ -> O.fatal "duplicate --object-context"
          Nothing -> do
            O.require (CrateCodegen.validDigest digest) "invalid native object context digest"
            parseOptions cliNoInc mTarget (Just digest) more
        "--object-context" : [] -> O.fatal "invalid native object context digest"
        "--target" : triple : more -> case mTarget of
          Just _ -> O.fatal "duplicate --target"
          Nothing -> case Target.parseTriple triple of
            Nothing -> O.fatal (Target.unsupportedTripleMessage triple)
            Just selected -> parseOptions cliNoInc (Just selected) mContext more
        "--target" : [] -> O.fatal "missing --target triple"
        _ -> do
          O.require (S.not (S.elem eqString "--target" rest)) "unexpected --target position"
          O.require (S.not (S.elem eqString "--object-context" rest)) "unexpected --object-context position"
          O.require (S.not (S.elem eqString "--no-incremental" rest)) "unexpected --no-incremental position"
          ioReturn (cliNoInc, case mTarget of Nothing -> Target.defaultTarget; Just selected -> selected, case mContext of Nothing -> ""; Just d -> d, rest)
  (cliNoInc, target, context, arguments) <- parseOptions cliNoInc0 Nothing Nothing fields
  mode <- ioBind (Session.resolveIncrementalMode (hookNoInc || cliNoInc) verify) requireResult
  if eqString kind "object"
    then case arguments of
      "--steps" : plan : rest -> do
        let validStepsTail = case rest of
              [_, "-o", _] -> True
              [_, "-o", _, "--codegen-cache", _, "--query-report", _] -> True
              [_, "-o", _, "--native-request", _] -> True
              _ -> False
        -- Reject undocumented `--steps PLAN --interface FILE` before executing
        -- any plan steps in both default and non-incremental modes, matching
        -- the split `crateUsage` grammar in `MLF.Entry.Emlf`.
        case rest of
          "--interface" : _ ->
            if cliNoInc
              then O.fatal "--no-incremental is only valid when compiling from a crate spec"
              else O.fatal "invalid direct object emission arguments"
          _ ->
            if S.not validStepsTail
              then O.fatal "invalid direct object emission arguments"
              else do
                Native.protectObject output [plan]
                emitObjectStage links cliNoInc mode target retain pending session (Just plan) verify False output context rest
      _ -> emitObjectStage links cliNoInc mode target retain pending session Nothing verify False output context arguments
    else
      if eqString kind "library-object"
        then emitObjectStage links cliNoInc mode target retain pending session Nothing verify True output context arguments
        else O.fatal "unknown native object stage"
  ioReturn (Right ())

emitObjectStage links cliNoInc mode target retain pending session steps verify library output context args =
  let invalid = O.fatal "invalid direct object emission arguments"
      publish checked strictRows newtypeRows compiler cache report = do
        _ <- requireResult (TargetType.checkExecutableType (Checked.typeOf checked))
        bytes <- case cache of
          Nothing -> ioBind (CrateCodegen.emitCheckedObjectWithFactsFor target (NCG.emitObjectFor target) strictRows newtypeRows checked) requireResult
          Just directory -> do
            producer <- compiler
            cached <- ioBind (CrateCodegen.emitCachedObjectWithFactsFor target (NCG.emitObjectFor target) strictRows newtypeRows producer context directory checked) requireResult
            case report of
              Nothing -> ioReturn ()
              Just path -> O.writeAtomic path (CrateCodegen.reportObjectFor target cached)
            ioReturn (CrateCodegen.objectBytes cached)
        Native.writeObject output bytes
      libraryOutput emit (Native.LibraryRequest identity contract supplied providers unfoldingsOut tables) closure = do
        proof <- case closure of
          Nothing -> ioReturn supplied
          Just (report, metadata, rows) -> Native.recordedLibraryProof report metadata rows supplied providers tables
        emit identity contract proof providers unfoldingsOut tables
      native emit metadata plan request = do
        O.require (S.not cliNoInc && S.not verify && S.isNothing steps) "invalid installed object arguments"
        (closure,commit) <- ioBind (B.prepareEmission library links (\() -> S.mapOptional S.fst Prepared.cratePrelude) plan metadata) requireResult
        -- No library becomes available to a consumer until its object
        -- and output contract have both been written successfully.
        _ <- emit closure plan request output (Just target)
        commit
      protectClosure extra rows =
        Native.protectObject output (S.append extra (S.concatMap (\(path, _) -> [path, Artifact.objectPath path]) rows))
      fromDisk metadata cache report = do
        interfaces <- ioBind (Artifact.loadInterfacesProfiled Nothing [metadata]) requireResult
        protectClosure (reportPaths report) interfaces
        (checked, strictRows, newtypeRows) <- ioBind (Prepared.linkInterfacesWithFacts Nothing interfaces) requireResult
        publish checked strictRows newtypeRows Session.compilerImageDigest cache report
      reportPaths report = case report of
        Nothing -> []
        Just path -> [path, path ++ ".new"]
      compile spec prefix extra outputs = do
        Native.protectObject
          output
          (spec : (prefix ++ ".mlfci") : (prefix ++ ".mlfco") : (prefix ++ ".queries") : extra)
        (active, compiled) <- ioBind (Session.compileForEmit mode session verify Prepared.installCompilerPrelude steps spec prefix (output : outputs)) requireResult
        let rows = Session.compiledInterfaces compiled
        protectClosure (Session.compiledSourcePaths compiled) rows
        ioReturn (active, compiled)
      librarySpec spec prefix request report = do
        parsed <- Native.libraryRequest request
        (_, compiled) <- compile spec prefix (request : reportPaths report) (Native.libraryOutputs parsed report)
        metadata <- canonicalPath (prefix ++ ".mlfci")
        let rows = Session.compiledInterfacesWithRoot compiled metadata
            closure = case report of Nothing -> Nothing; Just path -> Just (path, metadata, rows)
        libraryOutput (Native.emitCompiledLibraryObjectFor target (NCG.emitObjectFor target) output metadata compiled) parsed closure
        savePendingCrate retain pending compiled
      fromSpec spec prefix cache report = do
        (active, compiled) <- compile spec prefix (reportPaths report) (S.mapMaybe S.id [report])
        checked <- ioBind (Prepared.linkCompiledCrateRetaining (Session.sessionObjects active) compiled) requireResult
        publish checked (Prepared.compiledStrictFields compiled) (Prepared.compiledNewtypes compiled) (Session.compiledCompilerDigestIO compiled) cache report
        savePendingCrate retain pending compiled
   in if library
        then case args of
          [spec, "-o", prefix, "--native-request", request] -> librarySpec spec prefix request Nothing
          [spec, "-o", prefix, "--native-request", request, "--closure-report", report] -> librarySpec spec prefix request (Just report)
          [metadata, "--installed", plan, "--native-request", request] ->
            native Native.installedLibrary metadata plan request
          [metadata, "--native-request", request] -> do
            O.require (S.not cliNoInc) "--no-incremental is only valid when compiling from a crate spec"
            Native.protectObject output [metadata, request]
            parsed <- Native.libraryRequest request
            libraryOutput (Native.emitLibraryObjectRetainingFor target (NCG.emitObjectFor target) output (CrateCodegen.loadNativeFileSnapshot metadata)) parsed Nothing
          _ -> invalid
        else case args of
          ["--interface", metadata, "--installed", plan, "--native-request", request] ->
            native Native.installedProgram metadata plan request
          ["--interface", metadata, "--installed", plan] -> do
            O.require (S.not cliNoInc && S.not verify && S.isNothing steps) "invalid installed object arguments"
            closure <- installed plan metadata
            Native.protectOutputs [output] (plan : B.installationFiles closure)
            (checked, strictRows, newtypeRows) <- requireResult (B.linkInstallation closure)
            publish checked strictRows newtypeRows Session.compilerImageDigest Nothing Nothing
          ["--interface", metadata] -> do
            O.require (S.not cliNoInc) "--no-incremental is only valid when compiling from a crate spec"
            fromDisk metadata Nothing Nothing
          ["--interface", metadata, "--cache", cache] -> do
            O.require (S.not cliNoInc) "--no-incremental is only valid when compiling from a crate spec"
            fromDisk metadata (Just cache) Nothing
          ["--interface", metadata, "--cache", cache, "--query-report", report] -> do
            O.require (S.not cliNoInc) "--no-incremental is only valid when compiling from a crate spec"
            fromDisk metadata (Just cache) (Just report)
          ["--interface", metadata, "--native-request", request] -> do
            O.require (S.not cliNoInc) "--no-incremental is only valid when compiling from a crate spec"
            Native.protectObject output [metadata, request]
            (plan, report) <- Native.programRequest request
            Native.emitObjectFileFor target (NCG.emitObjectFor target) output plan report metadata
          [spec, "-o", prefix] -> fromSpec spec prefix Nothing Nothing
          [spec, "-o", prefix, "--codegen-cache", cache, "--query-report", report] -> fromSpec spec prefix (Just cache) (Just report)
          [spec, "-o", prefix, "--native-request", request] -> do
            (plan, report) <- Native.programRequest request
            (active, compiled) <- compile spec prefix [request] [report]
            Native.emitCompiledObjectFor
              target
              (NCG.emitObjectFor target)
              output
              plan
              report
              prefix
              (Session.sessionObjects active)
              compiled
            savePendingCrate retain pending compiled
          _ -> invalid

-- The split command emits the interface, request and optional report pins
-- on stdout. The resident compiler writes that same receipt directly.
moduleCommand = moduleCommandFor Nothing

moduleCommandFor links noInc deliver plan spec prefix = do
  mode <- ioBind (Session.resolveIncrementalMode noInc False) requireResult
  give <- B.captureSource links
  Session.runCheckedWithFresh give deliver mode False
    (\() -> S.mapOptional S.fst Prepared.cratePrelude) Prepared.installCompilerPrelude (Just plan) spec prefix

dispatchCompilerCommand ::
  Maybe B.LinkPlan ->
  Bool ->
  Bool ->
  Bool ->
  STArray IOWorld (Maybe PendingPublication) ->
  Session.CompilationSession ->
  [String] ->
  String ->
  IO (Either String ())
dispatchCompilerCommand links hookNoInc seenInArgs retainObjects pendingSlot session args output = case args of
  "build" : "--no-incremental" : more ->
    if seenInArgs
      then ioReturn (Left "duplicate --no-incremental")
      else dispatchCompilerCommand links hookNoInc True retainObjects pendingSlot session ("build" : more) output
  ["build", "--emit", "checked-modules", "--print-module-pins", "--steps", plan, spec, "-o", prefix] ->
    moduleCommandFor links (hookNoInc || seenInArgs) (\pin -> writeFile output (pin ++ "\n")) plan spec prefix
  "build" : "--emit" : kind : rest -> case kind of
    "checked" -> runEmitChecked hookNoInc seenInArgs retainObjects pendingSlot session args rest
    "object" -> runObjectCommand links hookNoInc seenInArgs retainObjects pendingSlot session False kind rest
    "library-object" -> runObjectCommand links hookNoInc seenInArgs retainObjects pendingSlot session False kind rest
    "library-llvm" -> runEmitLibrary hookNoInc seenInArgs retainObjects pendingSlot session args rest output
    "llvm" -> runEmitLLVM hookNoInc seenInArgs session args rest output
    _ -> unsupportedCommand args
  _ -> unsupportedCommand args

makeCompilerHook :: Bool -> Bool -> IO B.CompilerHook
makeCompilerHook = makeCompilerHookWith Nothing

makeCompilerHookWith links noIncremental retainObjects = do
  initial <- Session.newRetainedSession
  sessionSlot <- stToIO (newSTArray 1 initial)
  pendingSlot <- stToIO (newSTArray 1 Nothing)
  let runCommand _ args output = do
        caught <-
          O.catchAnyFatal
            ( do
                stToIO (writeSTArray pendingSlot 0 Nothing)
                session <- stToIO (readSTArray sessionSlot 0)
                dispatchCompilerCommand links noIncremental False retainObjects pendingSlot session args output
            )
        case caught of
          Right res -> ioReturn res
          Left (O.FatalError message) -> ioReturn (Left message)
          Left (O.RawIOError err) -> ioReturn (Left (textFromChars (ioeGetErrorString err)))
      registerPublished publishedMetadata = do
        pending <- stToIO (readSTArray pendingSlot 0)
        stToIO (writeSTArray pendingSlot 0 Nothing)
        case pending of
          Nothing -> ioReturn ()
          Just (PendingMeta meta) -> do
            session <- stToIO (readSTArray sessionSlot 0)
            next <- Session.recordPublishedMetadata session publishedMetadata meta
            stToIO (writeSTArray sessionSlot 0 next)
          Just (PendingCompiled compiled) -> do
            session <- stToIO (readSTArray sessionSlot 0)
            next <- Session.recordCompiled retainObjects session publishedMetadata compiled
            stToIO (writeSTArray sessionSlot 0 next)
  ioReturn (B.CompilerHook links runCommand registerPublished)

buildSource :: B.BuiltinSource
buildSource = B.BuiltinSource (\() -> Prepared.cratePrelude)

runDag :: String -> String -> String -> String -> IO ()
runDag contextPath invocation resultFile reportFile =
  Scheduler.executeDagWithHook buildSource (makeCompilerHook False) contextPath invocation resultFile reportFile

-- The resident hit has a fresh final pass too. Keep the candidate report
-- isolated until its source, tools, headers and every product have passed
-- the same final checks as a newly built target.
data PlanResult
  = RestoredTarget J.Json
  | BuiltTarget J.Json (Maybe (B.TargetReceipt,J.Json))

-- Collect only the report built by this invocation. Its action stamps are
-- still held in the schedule cache here. The caller publishes the receipt
-- only after finishBuild verifies the inputs and the executable.
managedModuleTarget b builtin name target receipt = do
  let verify saved = do
        fresh <- B.isolateBuffered b (B.directory b)
        initial <- B.readReport b
        B.mergeReport fresh initial
        B.mergeReport fresh saved
        _ <- B.validateBufferedInputs fresh
        ioReturn ()
  restored <- Scheduler.restoreModuleTarget b verify (Just receipt)
  case restored of
    Just (result,report) -> do
      B.mergeReport b report
      ioReturn (RestoredTarget result)
    Nothing -> do
      worker <- B.isolateWithCache b (B.directory b)
      prelude <- builtin worker
      outcome <- O.catchAnyFatal (B.withScheduleCache worker (do
        result <- Scheduler.buildModuleTargetUsing True worker (ioReturn prelude) name target
        report <- B.readReport worker
        pending <- B.optionalCheck (do
          inventory <- B.targetProducts worker prelude report
          let doc = J.set "inventory" inventory (B.targetHit report result)
          ioReturn (receipt,doc))
        ioReturn (BuiltTarget result pending)))
      report <- B.readReport worker
      B.mergeReport b report
      case outcome of
        Right value -> ioReturn value
        Left (O.FatalError message) -> O.fatal message
        Left (O.RawIOError err) -> ioError err

saveModuleTarget b pending = case pending of
  Nothing -> ioReturn ()
  Just (receipt,doc) -> do
    _ <- B.optionalCheck (do
      B.verifyTargetProducts b (J.get "inventory" doc) (J.get "result" doc)
      headers <- B.targetHeaders b
      O.require (J.equal (J.get "runtime_header_bindings" (J.get "report" doc))
        (J.Array [J.object [("bindings",headers)]])) "runtime headers changed during build"
      B.publishTargetReceipt receipt doc)
    ioReturn ()

compileTarget emit b plan pkg name target strategy =
  if B.installedMode strategy
    then do
      O.require (eqString (J.getText "crate-layout" "" strategy) "multi") "installed linking requires multi-crate layout"
      O.require (B.supportsNativeCrates b) "native crate target unavailable"
      O.require (S.null (J.items (B.pgoForTarget b pkg name))) "installed linking is incompatible with whole-program PGO"
      let fused = eqString (J.getText "schedule" "" strategy) "fused"
          noInc = S.not (J.getBool "incremental" True (B.config b))
      caller <- if fused
        then do
          self <- Session.compilerImageDigest
          O.require (eqString self (J.getText "sha256" "" (J.get "compiler" (B.tools b)))) "installed fused build requires the configured compiler"
          links <- B.newLinkPlan b
          ioBind (makeCompilerHookWith links noInc False) (B.withCompilerHook b)
        else ioReturn b
      let builtin = B.moduleBuiltinWith Prepared.installCompilerPrelude
            (\() -> S.mapOptional S.fst Prepared.cratePrelude)
          tools = B.tools b
          ordinary = do
            value <- Scheduler.buildModuleTarget caller (builtin caller) name target
            ioReturn (BuiltTarget value Nothing)
      offered <- if J.equal (J.get "compiler" tools) (J.get "manager" tools)
        then Scheduler.moduleReceipt b plan strategy name target
        else ioReturn Nothing
      let build = case offered of
            Nothing -> ordinary
            Just receipt -> managedModuleTarget caller builtin name target receipt
      timed b "installed-build" (B.protectTarget caller build)
    else do
      value <- compileOrdinaryTarget emit b pkg name target strategy
      ioReturn (BuiltTarget value Nothing)

compileOrdinaryTarget emit b pkg name target strategy =
  let noIncremental = J.has "incremental" (B.config b) && S.not (J.getBool "incremental" True (B.config b))
   in if eqString (J.getText "crate-layout" "" strategy) "multi"
        then do
          let native = eqString (J.getText "link-mode" "" strategy) "native"
              fused = eqString (J.getText "schedule" "" strategy) "fused"
              profile = B.pgoForTarget b pkg name
          O.require (S.not native || B.supportsNativeCrates b) "native crate target unavailable"
          O.require (S.not native || S.null (J.items profile)) "native library linking is incompatible with whole-program PGO"
          if fused && (B.supportsUnifiedDagSession b && S.not (J.has "timeout" (B.config b)))
            then do
              selfDigest <- Session.compilerImageDigest
              let configuredDigest = J.getText "sha256" "" (J.get "compiler" (B.tools b))
              if eqString selfDigest configuredDigest
                then
                  timed
                    b
                    "fused-dag-build"
                    ( do
                        hook <- makeCompilerHook noIncremental (S.not native)
                        Scheduler.executeSplitTargetWithHook b hook name target native
                    )
                else timed b "split-build" (Scheduler.executeSplitTarget b name target native)
            else timed b "split-build" (Scheduler.executeSplitTarget b name target native)
        else compileInPlan noIncremental emit b pkg name target strategy

removeGuestStaging :: String -> IO ()
removeGuestStaging crateDir = do
  let guestDir = crateDir ++ "/.guest-sources"
  present <- directoryExists guestDir
  if present then O.remove guestDir else ioReturn ()

compileInPlan ::
  Bool ->
  ([(String, [Bool], String)] -> [(String, String, String)] -> Checked.CheckedTerm -> Either String [String]) ->
  B.Builder ->
  M.Package ->
  String ->
  J.Json ->
  J.Json ->
  IO J.Json
compileInPlan cliNoInc emit b pkg name target strategy = do
  mode <- ioBind (Session.resolveIncrementalMode cliNoInc False) requireResult
  let noInc = Session.isNonIncremental mode
      graph = B.graph b
      dir = B.directory b
      root = dir ++ "/root"
      single = eqString (J.getText "crate-layout" "" strategy) "single"
      fused = eqString (J.getText "schedule" "" strategy) "fused"
      native = eqString (J.getText "link-mode" "" strategy) "native"
      noPrelude = J.getBool "no-prelude" False target
      own = if S.null (M.packageModules pkg) then [] else [M.packageName pkg]
      names = S.nubBy eqString (S.append (M.targetDependencyNames pkg target) own)
      libs = S.filter (\p -> S.not (S.null (M.packageModules p))) (Scheduler.neededPackages graph names)
      profile = B.pgoForTarget b pkg name
      direct = B.directCrate b (M.crateIdentity pkg ("target-" ++ name))
      retainedLLVM = fused && S.not direct
  O.require (S.null (J.items (J.getObject "backend-crates" (B.config b)))) "backend overrides require multi-crate native linking"
  O.require
    (S.not single || S.all (\p -> eqString (M.packageName p) (M.packageName pkg)) libs)
    "single crate layout cannot merge distinct package boundaries"
  O.require
    ( S.not single
        || S.null (M.packageModules pkg)
        || eqString
          (M.sourceProfileCompatibilityKey (M.crateSourceProfile graph pkg Nothing))
          (M.sourceProfileCompatibilityKey (M.crateSourceProfile graph pkg (Just target)))
    )
    "single crate layout cannot merge distinct source profiles"
  O.require (S.not native || B.supportsNativeCrates b) "native crate target unavailable"
  O.require (S.not native || S.null (J.items profile)) "native library linking is incompatible with whole-program PGO"
  (entry, modules) <- M.targetCrateModules graph pkg target
  let stagedDirs =
        root
          : S.map (\p -> dir ++ "/libraries/" ++ M.packageName p) (if single then [] else libs)
      cleanupGuestDirs = S.mapM_ removeGuestStaging stagedDirs
  emittedOutcome <-
    O.catchAnyFatal
      ( do
          (built, steps) <-
            timed
              b
              "dependency-specifications"
              ( prepareLibraries
                  noInc
                  b
                  fused
                  noPrelude
                  (if single then [] else libs)
                  []
                  []
              )
          let deps = S.mapMaybe (\n -> S.lookup eqString n built) names
              rootModules = if single then S.append (M.packageModules pkg) modules else modules
              plan = dir ++ "/build.plan"
          session <-
            if retainedLLVM
              then do
                crateSpec noInc b pkg (Just target) root (M.crateIdentity pkg ("target-" ++ name)) entry rootModules deps noPrelude
                writeFile plan (B.pack ["MLF-CRATE-PLAN-1", B.pack steps])
                timed b "dependency-compilation" (ioBind (Session.loadPlanWithMode mode True False Prepared.installCompilerPrelude plan) requireResult)
              else ioReturn Session.freshSession
          if native
            then
              timed
                b
                "native-libraries"
                ( S.mapM_
                    ( \p -> case S.lookup eqString (M.packageName p) built of
                        Just path -> if M.isRelease p then ioReturn () else B.primeNativeLibrary b (path ++ "/unit.mlfci")
                        Nothing -> ioReturn ()
                    )
                    libs
                )
            else ioReturn ()
          -- Single-crate direct plans use the same object job and receipts as
          -- package DAGs. Run in-process only if this is the designated producer.
          producer <-
            if direct && fused && B.supportsUnifiedDagSession b
              then do
                self <- Session.compilerImageDigest
                if eqString self (J.getText "sha256" "" (J.get "compiler" (B.tools b)))
                  then ioBind (makeCompilerHook cliNoInc (S.not native)) (B.withCompilerHook b)
                  else ioReturn b
              else ioReturn b
          timed
            b
            (if direct then "root-to-object" else "root-to-llvm")
            ( if retainedLLVM
                then do
                  emitFused mode emit b session native root deps
                  ioReturn (root, dir)
                else emitSplit producer pkg name target entry rootModules deps noPrelude native profile
            )
      )
  (crate, emitted) <-
    case emittedOutcome of
      Right result -> do
        cleanupGuestDirs
        ioReturn result
      Left (O.FatalError msg) -> do
        _ <- O.catchAnyFatal cleanupGuestDirs
        O.fatal msg
      Left (O.RawIOError err) -> do
        _ <- O.catchAnyFatal cleanupGuestDirs
        ioError err
  object <- timed b (if direct then "object-admission" else "llvm-to-object") (B.nativeLLVMObjectWithPgo b emitted profile)
  runtime <- timed b "runtime" (B.runtimeObjectWithPgo b profile)
  linked <- timed b "native-link" (B.linkPackageResult b object runtime emitted profile)
  B.assembleTargetResult b pkg name target crate emitted (B.artifactPath linked) profile

publishResult b pkg name output result protected = do
  let dir = O.parent output
      binary = J.getText "binary" "" result
      stamp = J.get "files" result
      artifact = B.artifactPath result
      companions =
        S.map
          ( \file ->
              B.publicationFile
                file
                (artifact ++ "/" ++ file)
                (J.text (J.get file stamp))
          )
          (B.windowsFiles b)
  runner <-
    if eqString (M.packageName pkg) "mlf-compiler" && eqString name "mlfpkg"
      then do
        helper <- Scheduler.runner b
        ioReturn
          [ B.publicationFile
              (O.base (B.executable b "mlf-build-runner"))
              (J.getText "path" "" helper)
              (J.getText "sha256" "" helper)
          ]
      else ioReturn []
  let primary = B.publicationFile (O.base output) binary (J.text (J.get (O.base binary) stamp))
      files = primary : S.append companions runner
  if S.null companions && S.null runner
    then do
      Output.protect output [O.join dir ".emlf-build.lock"]
      Output.withExclusiveDirectory
        (privatePrefix (O.join dir ".emlf-publish-") (output : protected))
        ( \private -> do
            let staged = private ++ "/program"
            O.copy binary staged
            actual <- fileDigest staged
            O.require (eqString actual (J.getText "sha256" "" primary)) "staged binary changed"
            O.move staged output
        )
    else do
      let journal = dir ++ "/.emlf-publications"
      S.mapM_ (\file -> Output.protect (O.join dir (J.getText "name" "" file)) protected) files
      O.mkdir journal
      lock <- acquireFileLock (journal ++ "/.lock")
      published <- B.publishFilesAt journal dir B.publicationMove files
      releaseFileLock lock
      O.require published "executable publication rolled back"

-- User-chosen outputs may themselves have a scratch-like name.
privatePrefix prefix paths =
  if S.any (O.starts prefix) paths
    then privatePrefix (prefix ++ "_") paths
    else prefix

-- External reports can live on a different filesystem from the executable.
-- Publish from a private sibling to avoid sharing a ".new" file with callers.
publishReport path value = do
  let parent = O.parent path
  O.mkdir parent
  Output.protect path [O.join parent ".emlf-build.lock"]
  Output.withExclusiveDirectory
    (privatePrefix (O.join parent ".emlf-report-") [path, J.getText "output" "" value])
    ( \staging -> do
        let file = O.join staging "report.json"
        writeFile file (J.render value ++ "\n")
        O.move file path
    )

-- Joining an empty component normalizes away the separator. A sibling
-- compiler-report.json must remain distinct from the compiler directory.
within dir file =
  let base = O.normalize dir
      path = O.normalize file
   in eqString base path || O.starts (if O.ends "/" base then base else base ++ "/") path

reportClaim plan destination path =
  J.object
    [ ("report_kind", J.str "emlf-build-v1"),
      ("plan", J.str plan),
      ("report", J.str path),
      ("output", J.str destination),
      ("complete", J.Boolean False)
    ]

-- Invalidate an earlier receipt on a failed retry even when validating the
-- new graph fails. Before loading the plan, a report path can still name
-- a binary input. Decode a byte snapshot so invalid UTF-8 is an ordinary
-- non-receipt, not a fatal native readFile error.
invalidatePrior path claim = do
  -- Opening a pipe or a device here could block before plan validation.
  present <- fileExists path
  if S.not present
    then ioReturn ()
    else do
      raw <- RuntimeLibs.readFileStrictUtf8 path
      case S.either Left J.parse raw of
        Right row@(J.Object _) ->
          if J.equal (J.get "report_kind" row) (J.get "report_kind" claim)
            && J.equal (J.get "report" row) (J.get "report" claim)
            && J.equal (J.get "output" row) (J.get "output" claim)
            then publishReport path claim
            else ioReturn ()
        _ -> ioReturn ()

data Request = Request J.Json String String String (Maybe String)

readRequest arguments = do
  args <- options J.empty arguments
  O.require (J.has "-o" args && J.has "--plan" args) "emlf build requires --plan PLAN and -o OUTPUT"
  O.setupWindows
  path <- canonicalPath (J.getText "--plan" "" args)
  destination <- Output.destinationPath (J.getText "-o" "" args)
  compiler <- getExecutablePath
  Output.protect destination [compiler, path]
  isDirectory <- directoryExists destination
  O.require (S.not isDirectory) "output is a directory"
  explicit <-
    if J.has "--build-report" args
      then do
        report <- Output.destinationPath (J.getText "--build-report" "" args)
        Output.protect report [destination, compiler, path]
        O.require
          (S.not (within destination report || within report destination))
          "output and build report paths overlap"
        directory <- directoryExists report
        O.require (S.not directory) "build report is a directory"
        ioReturn (Just report)
      else ioReturn Nothing
  -- Only existing, self-identifying receipts are invalidated before we know
  -- the new inputs. A new external report is written after all alias checks.
  case explicit of
    Just report -> invalidatePrior report (reportClaim path destination report)
    Nothing -> ioReturn ()
  ioReturn (Request args path destination compiler explicit)

loadPlan path = do
  value <- J.read path
  let plan = J.getOr "build_plan" value value
  O.require (eqString (J.getText "format" "" plan) "mlf-build-plan-v1") "unsupported emlf build plan"
  let savedGraph = J.get "graph" plan
      selectedRoot = J.getText "root" "" savedGraph
      owners =
        S.filter
          (\row -> eqString selectedRoot (J.getText "name" "" (J.get "data" row)))
          (J.values (J.get "packages" savedGraph))
      settings = J.getObject "options" plan
  manifest <- case owners of
    [owner] -> ioReturn (J.getText "path" "" owner)
    _ -> O.fatal "invalid package graph root"
  -- A frozen GitHub dependency stays in the resolver's authenticated download
  -- cache even when this invocation selects a different compilation cache.
  let resolver =
        J.getText
          "resolver-cache"
          ( J.getText
              "cache-dir"
              (O.parent manifest ++ "/.mlf-build/cache")
              settings
          )
          plan
  graph <-
    M.loadWithMode
      M.ManifestHeaderOnly
      manifest
      ( J.set
          "offline"
          (J.Boolean True)
          (J.set "cache-dir" (J.str resolver) settings)
      )
  O.require (J.equal savedGraph (Scheduler.graphJson graph)) "build plan package graph differs from manifests"
  ioReturn (plan, graph)

option args settings key fallback = J.getText ("--" ++ key) (J.getText key fallback settings) args

targetFor args graph = do
  let pkg = M.rootPackage graph; targets = J.getObject "executables" (M.packageData pkg)
  name <-
    if J.has "--target" args
      then ioReturn (J.getText "--target" "" args)
      else case M.keys targets of [only] -> ioReturn only; _ -> O.fatal "select an executable with --target"
  O.require (J.has name targets) ("unknown executable target: " ++ name)
  ioReturn (name, J.get name targets)

strategyFor args settings = do
  layout <- choose "crate-layout" ["single", "multi"] (option args settings "crate-layout" "multi")
  schedule <- choose "schedule" ["split", "fused"] (option args settings "schedule" "fused")
  linking <- choose "link-mode" ["ir", "native", "installed"] (option args settings "link-mode" "ir")
  ioReturn (J.object [layout, schedule, linking])

protectInputs (Request _ path destination compiler explicit) graph settings = do
  (configured, compilerChain) <- O.whichWithLaunchers (J.getText "compiler" compiler settings)
  toolPaths <- S.mapM O.which [J.getText "clang" "clang" settings, J.getText "pkg-config" "pkg-config" settings]
  sources <- S.mapM (M.validatedSourceFiles graph) (M.packages graph)
  let pkg = M.rootPackage graph
      specified = S.filter (\v -> S.not (eqString v "")) (S.map (\k -> J.getText k "" settings) ["runtime", "pgo-use"])
      inputs =
        S.concat
          [ [compiler, path, M.packageRoot pkg ++ "/mlf.lock"],
            compilerChain,
            toolPaths,
            specified,
            S.map M.packagePath (M.packages graph),
            S.concat sources
          ]
  Output.protect destination inputs
  case explicit of { Just report -> Output.protect report inputs; Nothing -> ioReturn () }
  ioReturn (configured, inputs)

workingPaths (Request args _ destination _ explicit) settings = do
  O.mkdir (O.parent destination)
  requested <-
    if J.has "--build-dir" args
      then Output.destinationPath (J.getText "--build-dir" "" args)
      else
        Output.allocateDirectory
          ( privatePrefix
              (O.join (O.parent destination) ".emlf-build-")
              [destination, S.fromMaybe "" explicit, option args settings "cache-dir" ""]
          )
          0
  let internal = O.join requested "build-report.json"; report = S.fromMaybe internal explicit
  cache <- Output.destinationPath (option args settings "cache-dir" (O.join requested "cache"))
  O.require (S.not (within requested destination || within destination requested)) "executable output overlaps private work directory"
  O.require (eqString report internal || S.not (within requested report || within report requested)) "build report overlaps private work directory"
  O.require
    ( S.not
        ( within cache requested
            || within cache destination
            || within cache report
            || within destination cache
            || within report cache
        )
    )
    "build work, output or report overlaps artifact cache"
  cacheFile <- fileExists cache
  O.require (S.not cacheFile) "cache path is a file"
  if J.has "--build-dir" args then Output.freshDirectory requested else ioReturn ()
  ioReturn (requested, cache, report)

protectedToolInputs b inputs =
  let tools = B.tools b; gmp = J.get "gmp" tools
   in S.concat
        [ inputs,
          S.map S.fst (J.items (J.get "runtime" tools)),
          S.map S.fst (J.items (J.get "libraries" gmp)),
          S.map S.fst (J.items (J.get "headers" gmp))
        ]

writeReports internal report value = do
  J.write internal value
  if eqString report internal then ioReturn () else publishReport report value

startBuild b name strategy claim inputs = do
  let destination = J.getText "output" "" claim
      report = J.getText "report" "" claim
      internal = O.join (B.directory b) "build-report.json"
      protected = protectedToolInputs b inputs
  Output.protect destination protected
  Output.protect report protected
  before <- J.read internal
  let started =
        J.set
          "strategy"
          strategy
          ( J.set
              "target"
              (J.str name)
              (S.foldl (\v row -> J.set (S.fst row) (S.snd row) v) before (J.items claim))
          )
  writeReports internal report started
  ioReturn protected

finishBuild b name destination report protected outcome = do
  (result,pending) <- case outcome of
    RestoredTarget checked -> ioReturn (checked,Nothing)
    BuiltTarget built receipt -> do
      B.verifyInputs b
      valid <- B.validActionResult built
      O.require valid "compiled target artifact failed validation"
      ioReturn (built,receipt)
  publishResult b (M.rootPackage (B.graph b)) name destination result (report : protected)
  let internal = O.join (B.directory b) "build-report.json"
  saved <- J.read internal
  receipt <- if B.directBackend (B.config b) then B.codegenReport saved else ioReturn saved
  let complete = J.set "complete" (J.Boolean True) (J.set "artifact" (J.str (B.artifactPath result)) (J.set "result" result receipt))
  writeReports internal report complete
  saveModuleTarget b pending
  putStrLn report

-- Check a build plan without producing a native program. The same package
-- jobs drive the resident hook and the separate compiler process.
run _ ("--check-modules" : rest) = do
  args <- options J.empty rest
  O.require
    (J.has "--plan" args && J.has "--build-dir" args &&
      S.all (\name -> S.elem eqString name ["--plan","--target","--build-dir","--cache-dir","--schedule","--no-incremental"]) (M.keys args))
    "module checks require --plan and a fresh --build-dir"
  path <- canonicalPath (J.getText "--plan" "" args)
  (plan,graph) <- loadPlan path
  let settings = J.getObject "options" plan
  let pkg = M.rootPackage graph
      targets = J.getObject "executables" (M.packageData pkg)
  requests <- if J.has "--target" args
    then do
      (name,target) <- targetFor args graph
      ioReturn [Scheduler.request name target True]
    else ioReturn (S.map (\name -> Scheduler.request name (J.get name targets) True) (M.keys targets))
  O.require (S.not (S.null requests && S.null (M.packageModules pkg))) "no targets selected"
  let schedule = option args settings "schedule" "fused"
  _ <- choose "schedule" ["fused","split"] schedule
  work <- Output.destinationPath (J.getText "--build-dir" "" args)
  cache <- Output.destinationPath (option args settings "cache-dir" (O.join work "cache"))
  O.require (S.not (within cache work)) "module check work overlaps artifact cache"
  Output.freshDirectory work
  self <- getExecutablePath
  let base = J.set "cache-dir" (J.str cache) (J.set "compiler" (J.str self) settings)
      noInc = J.getBool "--no-incremental" False args
      config = if noInc then J.set "incremental" (J.Boolean False) base else base
  b <- B.create graph config work
  O.require (J.equal (B.initial b) (J.get "snapshot" plan)) "stale package snapshot in build plan"
  caller <- if eqString schedule "fused"
    then ioBind (makeCompilerHook noInc False) (B.withCompilerHook b)
    else ioReturn b
  Scheduler.checkModules caller requests
  B.finish caller
  putStrLn (B.reportPath caller)
run emit arguments = do
  request@(Request args path destination _ _) <- readRequest arguments
  (plan, graph) <- loadPlan path
  let original = J.getObject "options" plan
      settings = if J.has "backend" args then J.set "backend" (J.get "backend" args) original else original
  (name, target) <- targetFor args graph
  strategy <- strategyFor args settings
  (configured, inputs) <- protectInputs request graph settings
  (work, cache, report) <- workingPaths request settings
  let baseConfig = J.set "cache-dir" (J.str cache) (J.set "compiler" (J.str configured) settings)
      config =
        if J.getBool "--no-incremental" False args
          then J.set "incremental" (J.Boolean False) baseConfig
          else baseConfig
  let effective = if B.installedMode strategy || B.installedMode config
        then J.set "link-mode" (J.get "link-mode" strategy) config
        else config
  let requested = if J.has "--link-mode" args || J.has "link-mode" settings then Just (strategy,[name]) else Nothing
  local <- B.createFor requested graph effective work
  let b = B.withBuiltinSource buildSource local
  protected <- startBuild b name strategy (reportClaim path destination report) inputs
  O.require (J.equal (B.initial b) (J.get "snapshot" plan)) "stale package snapshot in build plan"
  outcome <- compileTarget emit b plan (M.rootPackage graph) name target strategy
  finishBuild b name destination report protected outcome
