-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module MLF.Entry.Emlf where

import qualified Bootstrap.Compiler as C
import qualified Bootstrap.Crate as Crate
import qualified Bootstrap.CrateArtifact as CrateArtifact
import qualified Bootstrap.CrateCodegen as CrateCodegen
import qualified Bootstrap.CrateSession as CrateSession
import qualified Bootstrap.Host as Host
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.Map as SourceMap
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.NCG as NCG
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.Parser as SourceParser
import qualified Bootstrap.Runtime as Runtime
import qualified Bootstrap.Std as L
import Bootstrap.Types
import qualified Bootstrap.Version as Version
import qualified Bootstrap.X.Check as Check
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Parser as Parse
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.X.Type as TargetType
import qualified MLF.CrateNativeCommand as NativeCommand
import qualified MLF.NativeBuild as NativeBuild
import qualified MLF.PlanBuild as PlanBuild
import qualified MLF.PreparedCompiler as Prepared
import MLF.Primitive
import qualified Package.DependencyMode as Mode
import qualified Package.Json as J
import qualified Package.OS as O

data Command
  = PrintSource Bool
  | RunSource
  | EmitSource
  | EmitObject (Maybe Target.Target) String
  | CheckTarget
  | RunTarget
  | RunProgramTarget
  | EmitTarget
  | EmitIOTarget
  | EmitTargetObject Bool (Maybe Target.Target) String

fatal :: forall a. String -> IO a
fatal message = ioBind (putErr (message ++ "\n")) (\ignored -> exitWith 1)

main =
  do
    count <- getArgCount
    arguments <- readArguments 0 count
    case arguments of
      [command, identity] ->
        if eqString command "--verify-builtin-prelude"
          then case Prepared.verifyBuiltin identity of
            Left message -> fatal message
            Right () -> do
              images <- Prepared.verifyBuiltinImages
              case images of { Left message -> fatal message; Right () -> putStrLn "builtin Prelude verified" }
          else options ImplicitPrelude [] arguments
      _ -> options ImplicitPrelude [] arguments

readArguments :: Int -> Int -> IO [String]
readArguments i count =
  if (i >= count)
    then ioReturn []
    else do
      argument <- getArg i
      rest <- readArguments (i + 1) count
      ioReturn (argument : rest)

options :: PreludeMode -> [String] -> [String] -> IO ()
options mode paths arguments =
  let matchValueShared1 = arguments
   in case matchValueShared1 of
        matchValueShared2 : matchValueShared3 ->
          if MLF.Primitive.eqString matchValueShared2 "--no-prelude"
            then
              let rest = matchValueShared3
               in options NoImplicitPrelude paths rest
            else
              if MLF.Primitive.eqString matchValueShared2 "-i"
                then case matchValueShared3 of
                  matchValueShared4 : matchValueShared5 ->
                    let path = matchValueShared4
                     in let rest = matchValueShared5
                         in options mode (L.snoc paths path) rest
                  [] -> fatal "-i requires a module search directory"
                  _ ->
                    let rest = matchValueShared3
                     in let first = matchValueShared2
                         in if ((stringLength first > 2) && eqString (stringSlice first 0 2) "-i")
                              then
                                options
                                  mode
                                  (L.snoc paths (stringSlice first 2 (stringLength first - 2)))
                                  rest
                              else runArgs mode paths arguments
                else
                  let rest = matchValueShared3
                   in let first = matchValueShared2
                       in if ((stringLength first > 2) && eqString (stringSlice first 0 2) "-i")
                            then
                              options
                                mode
                                (L.snoc paths (stringSlice first 2 (stringLength first - 2)))
                                rest
                            else runArgs mode paths arguments
        [] -> runArgs mode paths arguments

isReservedIncrementalFlag :: String -> Bool
isReservedIncrementalFlag value =
  eqString value "--no-incremental" || eqString value "-Zincremental-verify-ich"

isCheckedValueOption :: String -> Bool
isCheckedValueOption option =
  L.elem
    eqString
    option
    [ "-o",
      "--steps",
      "--codegen-cache",
      "--query-report",
      "--native-request",
      "--closure-report",
      "--cache",
      "--object",
      "--interface",
      "--installed",
      "--target",
      "--object-context",
      "--plan"
    ]

stripCheckedFlags :: Bool -> Bool -> [String] -> Either String (Bool, Bool, [String])
stripCheckedFlags noIncremental verifyAll = go noIncremental verifyAll []
  where
    go noInc verify acc remaining = case remaining of
      [] -> Right (noInc, verify, L.reverse acc)
      "--no-incremental" : rest ->
        if noInc
          then Left crateUsage
          else go True verify acc rest
      "-Zincremental-verify-ich" : rest ->
        if verify
          then Left crateUsage
          else go noInc True acc rest
      opt : val : rest ->
        if isCheckedValueOption opt
          then
            if isReservedIncrementalFlag val
              then Left crateUsage
              else go noInc verify (val : opt : acc) rest
          else go noInc verify (opt : acc) (val : rest)
      single : rest ->
        go noInc verify (single : acc) rest

stripNoIncremental :: Bool -> [String] -> Either String (Bool, [String])
stripNoIncremental noIncremental = go noIncremental []
  where
    go noInc acc remaining = case remaining of
      [] -> Right (noInc, L.reverse acc)
      "--no-incremental" : rest ->
        if noInc
          then Left crateUsage
          else go True acc rest
      "-Zincremental-verify-ich" : _ ->
        if noInc
          then Left "--no-incremental cannot be combined with -Zincremental-verify-ich"
          else Left crateUsage
      opt : val : rest ->
        if isCheckedValueOption opt
          then
            if isReservedIncrementalFlag val
              then Left crateUsage
              else go noInc (val : opt : acc) rest
          else go noInc (opt : acc) (val : rest)
      single : rest ->
        go noInc (single : acc) rest

compileCrateCommand noIncremental verifyAll arguments = case stripCheckedFlags noIncremental verifyAll arguments of
  Left message -> fatal message
  Right (cliNoInc, cliVerify, rest) -> case rest of
    ["--steps", plan, file, "-o", prefix] ->
      compileCratePlanCheckedCommand cliNoInc cliVerify plan file prefix
    [file, "-o", prefix] ->
      if invalidCheckedPlanArg file || invalidCheckedPlanArg prefix
        then fatal crateUsage
        else do
          mode <- ioBind (CrateSession.resolveIncrementalMode cliNoInc cliVerify) requireResult
          ioBind (runChecked mode cliVerify Nothing file prefix) requireResult
    _ -> fatal crateUsage

-- Keep legacy consumers on their established format until they can
-- independently check every part of the new interface and object.
emitArtifacts modules noIncremental outerIch arguments = case stripCheckedFlags noIncremental outerIch arguments of
  Left message -> fatal message
  Right (disabled, verifyIch, options) ->
    let invalid arg = invalidCheckedPlanArg arg || isCheckedValueOption arg || eqString arg "--verify-artifacts"
        run verify plan file prefix =
          if invalid file || invalid prefix
            then fatal crateUsage
            else do
              let witness () = L.mapOptional L.fst Prepared.cratePrelude
              mode <- if modules then ioBind (CrateSession.resolveIncrementalMode disabled verifyIch) requireResult
                else ioReturn CrateSession.NonIncremental
              let run = if modules then CrateSession.runCheckedModules mode verify verifyIch
                        else CrateSession.runCheckedArtifacts verify
              ioBind (run witness Prepared.installCompilerPrelude plan file prefix) requireResult
        select verify args = case args of
          ["--steps", path, file, "-o", prefix] ->
            if invalid path then fatal crateUsage else run verify (Just path) file prefix
          [file, "-o", prefix] -> run verify Nothing file prefix
          _ -> fatal crateUsage
     in if L.not modules && (verifyIch || L.not disabled)
          then fatal "checked-artifacts requires --no-incremental and does not support -Zincremental-verify-ich"
          else case options of
            "--verify-artifacts" : rest -> select True rest
            _ -> select False options

invalidCheckedPlanArg :: String -> Bool
invalidCheckedPlanArg value =
  stringLength value
    == 0
    || L.elem
      eqString
      value
      [ "-o",
        "--steps",
        "--no-incremental",
        "-Zincremental-verify-ich",
        "--emit",
        "--codegen-cache",
        "--query-report",
        "--interface",
        "--cache",
        "--object",
        "--native-request",
        "--closure-report",
        "--plan"
      ]

compileCratePlanCheckedCommand cliNoInc cliVerify plan file prefix =
  if invalidCheckedPlanArg plan || invalidCheckedPlanArg file || invalidCheckedPlanArg prefix
    then fatal crateUsage
    else do
      mode <- ioBind (CrateSession.resolveIncrementalMode cliNoInc cliVerify) requireResult
      ioBind (runChecked mode cliVerify (Just plan) file prefix) requireResult

runChecked mode verify plan file prefix = do
  result <- Prepared.tryCheckedCommand mode verify plan file prefix
  case result of
    Just value -> ioReturn value
    Nothing ->
      let install =
            if verify
              then Crate.ensureBuiltinWith Prepared.cratePrelude
              else Prepared.installCompilerPrelude
       in case plan of
            Nothing -> CrateSession.runCheckedFile mode verify install file prefix
            Just path -> CrateSession.runCheckedPlan mode verify install path file prefix

compileCrateLLVMCommand noIncremental verifyAll arguments = case stripCheckedFlags noIncremental verifyAll arguments of
  Left message -> fatal message
  Right (cliNoInc, cliVerify, rest) ->
    crateLLVMArguments (compileCrateLLVMInSession cliNoInc Nothing cliVerify) rest

compileCratePlanCommand noIncremental verifyAll plan rest =
  if invalidCheckedPlanArg plan
    then fatal crateUsage
    else case stripNoIncremental noIncremental rest of
      Left message -> fatal message
      Right (cliNoInc, cleanRest) ->
        crateLLVMArguments (compileCrateLLVMInSession cliNoInc (Just plan) verifyAll) cleanRest

data CrateEmission = DirectLLVM | CachedLLVM String String | NativeLLVM NativeCommand.Plan String

crateLLVMArguments :: (String -> String -> CrateEmission -> IO ()) -> [String] -> IO ()
crateLLVMArguments compile arguments =
  if L.any isReservedIncrementalFlag arguments
    then fatal crateUsage
    else case arguments of
      [file, "-o", prefix] -> compile file prefix DirectLLVM
      [file, "-o", prefix, "--codegen-cache", cache, "--query-report", report] ->
        compile file prefix (CachedLLVM cache report)
      [file, "-o", prefix, "--native-request", request] -> do
        (plan, report) <- NativeCommand.programRequest request
        compile file prefix (NativeLLVM plan report)
      _ -> fatal crateUsage

requireResult :: forall a. Either String a -> IO a
requireResult result = case result of
  Left message -> fatal message
  Right value -> ioReturn value

compileCrateLLVMInSession cliNoInc steps verifyAll file prefix emission = do
  mode <- ioBind (CrateSession.resolveIncrementalMode cliNoInc verifyAll) requireResult
  profilePath <- case emission of
    DirectLLVM -> getEnv "MLF_CRATE_PROFILE"
    _ -> ioReturn ""
  let outputs = case emission of
        DirectLLVM -> [profilePath]
        CachedLLVM _ report -> [report]
        NativeLLVM _ report -> [report]
  (session, compiled) <- ioBind (CrateSession.compileForEmit mode CrateSession.freshSession verifyAll Prepared.installCompilerPrelude steps file prefix outputs) requireResult
  let retained = CrateSession.sessionObjects session
      strictRows = Prepared.compiledStrictFields compiled
      newtypeRows = Prepared.compiledNewtypes compiled
      link = ioBind (Prepared.linkCompiledCrateRetaining retained compiled) requireResult
  case emission of
    DirectLLVM -> do
      -- Both error and success paths use the exact preflighted destination.
      let path = profilePath
      if eqString path ""
        then do checked <- link; printLLVM (emitExecutableWithFacts strictRows newtypeRows checked)
        else do
          -- Query profiles cover compilation of the individual crates.
          -- Start this clock at the same final-link boundary as the disk path.
          profile <- newCrateProfile path
          linked <- Host.phaseIO profile "other_ms" (Prepared.linkCompiledCrateRetainingProfiled profile retained compiled)
          case linked of
            Left message -> do Host.writePhaseProfile path profile; fatal message
            Right checked -> emitProfiledCrate path profile strictRows newtypeRows checked
    CachedLLVM cache report -> do
      checked <- link
      emitCachedCrateUsing
        (CrateCodegen.emitCrateCheckedWithFactsUsing strictRows newtypeRows (CrateSession.compiledCompilerDigestIO compiled))
        cache
        (Just report)
        checked
    NativeLLVM plan report ->
      ioBind
        ( NativeCommand.emitRetained
            plan
            report
            prefix
            (CrateSession.compiledHeaders compiled)
            retained
            (CrateSession.compiledInterfaces compiled)
            (CrateSession.compiledObject compiled)
        )
        printChunks

emitInterfaceStage arguments = case arguments of
  [file, "--installed", plan] -> ioBind (PlanBuild.installedLLVM plan file "") printChunks
  [file, "--installed", plan, "--native-request", request] ->
    ioBind (PlanBuild.installedNative NativeCommand.installedProgram file plan request "" Nothing) printChunks
  [file, "--native-request", request] -> do
    (plan, report) <- NativeCommand.programRequest request
    ioBind (NativeCommand.emitFile plan report file) printChunks
  _ -> emitCheckedCrate arguments

emitLLVMStage noIncremental verifyAll arguments = case stripCheckedFlags noIncremental verifyAll arguments of
  Left message -> fatal message
  Right (cliNoInc, cliVerify, cleanArgs) -> case cleanArgs of
    "--steps" : plan : rest ->
      if cliVerify && L.not verifyAll
        then fatal crateUsage
        else compileCratePlanCommand cliNoInc cliVerify plan rest
    "--interface" : rest ->
      if cliNoInc || cliVerify || L.any isReservedIncrementalFlag rest
        then fatal crateUsage
        else do
          _ <- ioBind (CrateSession.resolveIncrementalMode False False) requireResult
          emitInterfaceStage rest
    _ -> compileCrateLLVMCommand cliNoInc cliVerify cleanArgs

emitCheckedLibrary cliNoInc spec prefix request report = do
  mode <- ioBind (CrateSession.resolveIncrementalMode cliNoInc False) requireResult
  parsed@(NativeCommand.LibraryRequest identity contract supplied providers unfoldingsOut unfoldingTables) <- NativeCommand.libraryRequest request
  (_, compiled) <-
    ioBind
      (CrateSession.compileForEmit mode CrateSession.freshSession False Prepared.installCompilerPrelude Nothing spec prefix (NativeCommand.libraryOutputs parsed report))
      requireResult
  metadata <- canonicalPath (prefix ++ ".mlfci")
  let root = CrateSession.compiledObject compiled
      rows =
        L.snoc
          (CrateSession.compiledInterfaces compiled)
          (metadata, CrateArtifact.objectInterface root)
  proof <- case report of
    Nothing -> ioReturn supplied
    Just path -> NativeCommand.recordedLibraryProof path metadata rows supplied providers unfoldingTables
  ioBind (NativeCommand.emitLibraryRetaining (CrateSession.compiledHeaders compiled metadata) (ioReturn (Right (rows, root))) identity contract proof providers unfoldingsOut unfoldingTables) printChunks

emitLibraryStage noIncremental arguments = case stripNoIncremental noIncremental arguments of
  Left message -> fatal message
  Right (cliNoInc, rest) -> case rest of
    [spec, "-o", prefix, "--native-request", request] ->
      emitCheckedLibrary cliNoInc spec prefix request Nothing
    [spec, "-o", prefix, "--native-request", request, "--closure-report", report] ->
      emitCheckedLibrary cliNoInc spec prefix request (Just report)
    [file, "--installed", plan, "--native-request", request] ->
      if cliNoInc
        then fatal crateUsage
        else do
          _ <- ioBind (CrateSession.resolveIncrementalMode False False) requireResult
          ioBind (PlanBuild.installedNative NativeCommand.installedLibrary file plan request "" Nothing) printChunks
    [file, "--native-request", request] ->
      if cliNoInc
        then fatal crateUsage
        else do
          _ <- ioBind (CrateSession.resolveIncrementalMode False False) requireResult
          NativeCommand.LibraryRequest identity contract proof providers unfoldingsOut unfoldingTables <- NativeCommand.libraryRequest request
          ioBind (NativeCommand.emitLibrary file identity contract proof providers unfoldingsOut unfoldingTables) printChunks
    _ -> fatal crateUsage

emitStage :: Bool -> String -> [String] -> IO ()
emitStage noIncremental kind arguments = case kind of
  "checked" -> compileCrateCommand noIncremental False arguments
  "checked-artifacts" -> emitArtifacts False noIncremental False arguments
  "checked-modules" -> emitArtifacts True noIncremental False arguments
  "llvm" -> emitLLVMStage noIncremental False arguments
  "library-llvm" -> emitLibraryStage noIncremental arguments
  "object" -> ioBind (PlanBuild.objectCommandWith noIncremental False kind arguments) requireResult
  "library-object" -> ioBind (PlanBuild.objectCommandWith noIncremental False kind arguments) requireResult
  _ -> fatal crateUsage

buildCommand :: PreludeMode -> [String] -> [String] -> IO ()
buildCommand mode paths arguments = case arguments of
  "--no-incremental" : rest -> buildCommandWith True mode paths rest
  _ -> buildCommandWith False mode paths arguments

buildCommandWith :: Bool -> PreludeMode -> [String] -> [String] -> IO ()
buildCommandWith noIncremental mode paths arguments = case arguments of
  ["--emit", "checked-modules", "--print-module-pins", "--steps", plan, spec, "-o", prefix] ->
    if L.any invalidCheckedPlanArg [plan,spec,prefix]
      then fatal crateUsage
      else ioBind (PlanBuild.moduleCommand noIncremental putStrLn plan spec prefix) requireResult
  "--emit" : kind : rest -> emitStage noIncremental kind rest
  "--execute-dag" : rest ->
    if noIncremental || L.elem eqString "--no-incremental" rest
      then fatal "--no-incremental is not supported with --execute-dag"
      else
        if L.elem eqString "-Zincremental-verify-ich" rest
          then fatal "-Zincremental-verify-ich is not supported with --execute-dag"
          else case rest of
            [contextPath, invocation, resultFile, reportFile] ->
              PlanBuild.runDag contextPath invocation resultFile reportFile
            _ -> fatal crateUsage
  _ ->
    if L.elem eqString "--plan" arguments
      then case (noIncremental,arguments) of
        (True,"--check-modules" : rest) -> PlanBuild.run emitExecutableWithFacts ("--check-modules" : "--no-incremental" : rest)
        _ -> PlanBuild.run emitExecutableWithFacts (if noIncremental then "--no-incremental" : arguments else arguments)
      else
        if noIncremental
          then fatal crateUsage
          else NativeBuild.run mode paths arguments

verifiedBuild arguments = case arguments of
  "build" : "--no-incremental" : _ -> fatal "--no-incremental cannot be combined with -Zincremental-verify-ich"
  "build" : "--emit" : kind : rest ->
    if eqString kind "checked"
      then compileCrateCommand False True rest
      else case kind of
        "checked-modules" -> emitArtifacts True False True rest
        "llvm" -> emitLLVMStage False True rest
        "object" -> ioBind (PlanBuild.objectCommand True kind rest) requireResult
        "library-object" -> ioBind (PlanBuild.objectCommand True kind rest) requireResult
        _ -> fatal crateUsage
  _ -> fatal crateUsage

runArgs :: PreludeMode -> [String] -> [String] -> IO ()
runArgs mode paths arguments = case arguments of
  "build" : rest -> buildCommand mode paths rest
  "-Zincremental-verify-ich" : rest -> verifiedBuild rest
  _ -> runToolArgs mode paths arguments

runToolArgs mode paths arguments = case arguments of
  ["--test-parity-batch", request] -> testParityBatch request
  "--compile" : rest -> NativeBuild.run mode paths rest
  ["--native-target-flags", triple] -> putStrLn (J.render (J.stringArray (O.nativeTargetFlags triple)))
  ["--native-install-info"] -> do
    result <- Prepared.nativeInstallInfo
    case result of
      Left message -> fatal message
      Right info -> putStrLn info
  ["--emit-native-library-llvm"] -> ioBind Prepared.emitNativeLibraryChunks printLLVM
  ["--native-library-metadata"] -> do
    result <- Prepared.nativeLibraryMetadata
    case result of
      Left message -> fatal message
      Right info -> putStrLn info
  "--emit-native-llvm" : rest -> nativeSourceCommand mode paths rest
  _ ->
    if executableBuildArguments arguments
      then NativeBuild.run mode paths arguments
      else runOrdinaryArgs mode paths arguments

executableBuildArguments :: [String] -> Bool
executableBuildArguments arguments =
  L.elem eqString "-o" arguments && case arguments of
    [] -> False
    first : _ ->
      eqString first "-o"
        || eqString first "--build-dir"
        || O.starts "--backend=" first
        || (stringLength first > 0 && stringCodeAt first 0 /= 45)

emitCheckedCrate rest = case rest of
  [file] -> crateCommand EmitSource [] file
  [file, "--cache", cache] -> cachedCrateUsing cache file Nothing
  [file, "--cache", cache, "--query-report", report] -> cachedCrateUsing cache file (Just report)
  _ -> fatal crateUsage

parseObjectOptions :: String -> Maybe Target.Target -> Maybe String -> [String] -> Either String (Maybe Target.Target, String, [String])
parseObjectOptions usageMessage mTarget mPath args = case args of
  "--object" : path : rest -> case mPath of
    Just _ -> Left "duplicate --object"
    Nothing ->
      if eqString path "" || O.starts "--" path
        then Left usageMessage
        else parseObjectOptions usageMessage mTarget (Just path) rest
  "--object" : [] -> Left usageMessage
  "--target" : triple : rest -> case mTarget of
    Just _ -> Left "duplicate --target"
    Nothing -> case Target.parseTriple triple of
      Nothing -> Left (Target.unsupportedTripleMessage triple)
      Just target -> parseObjectOptions usageMessage (Just target) mPath rest
  "--target" : [] -> Left usageMessage
  _ -> case mPath of
    Nothing -> Left usageMessage
    Just path -> Right (mTarget, path, args)

runOrdinaryArgs :: PreludeMode -> [String] -> [String] -> IO ()
runOrdinaryArgs mode paths arguments =
  let source = sourceCommand mode paths
      runWith action rest = case splitArguments rest of
        (input, args) -> action args input
   in case arguments of
        ["--help"] -> putStr usage
        ["--help", "tools"] -> putStr toolsUsage
        ["--version"] -> putStrLn ("emlf " ++ Version.version)
        ["--implementation-identity"] -> putStrLn ("MLF/shared-haskell-v1 " ++ producerHost)
        ["--executable-sha256"] -> ioBind CrateSession.compilerImageDigest putStrLn
        ["--llvm-runtime"] -> do path <- runtimePath; putStrLn path
        "--check-shared" : files -> checkSharedFiles files
        "--type" : rest -> source (PrintSource True) [] rest
        "--run" : rest -> runWith (source RunSource) rest
        "--emit-llvm" : rest -> source EmitSource [] rest
        "--emit-object" : rest ->
          case parseObjectOptions "expected --emit-object --object PATH [--target TRIPLE] [FILE | --expr SOURCE]" Nothing Nothing rest of
            Left message -> fatal message
            Right (mTarget, path, tailArgs) -> source (EmitObject mTarget path) [] tailArgs
        "--emit-llvm-gc" : rest -> source EmitSource [] rest
        "--check" : rest -> targetCommand CheckTarget [] rest
        "--run-xmlf" : rest -> runWith (targetCommand RunTarget) rest
        "--run-program-xmlf" : rest -> runWith (targetCommand RunProgramTarget) rest
        "--xmlf-to-object" : rest ->
          case parseObjectOptions "expected --xmlf-to-object --object PATH [--target TRIPLE] [XMLF_FILE]" Nothing Nothing rest of
            Left message -> fatal message
            Right (mTarget, path, tailArgs) -> targetCommand (EmitTargetObject False mTarget path) [] tailArgs
        "--xmlf-to-object-io" : rest ->
          case parseObjectOptions "expected --xmlf-to-object-io --object PATH [--target TRIPLE] [XMLF_FILE]" Nothing Nothing rest of
            Left message -> fatal message
            Right (mTarget, path, tailArgs) -> targetCommand (EmitTargetObject True mTarget path) [] tailArgs
        "--xmlf-to-llvm" : rest -> targetCommand EmitTarget [] rest
        "--xmlf-to-llvm-gc" : rest -> targetCommand EmitTarget [] rest
        "--xmlf-to-llvm-io" : rest -> targetCommand EmitIOTarget [] rest
        "--xmlf-to-llvm-io-gc" : rest -> targetCommand EmitIOTarget [] rest
        ["--show-crate", file] -> do
          result <- CrateArtifact.showInterfaceFile file
          case result of { Left message -> fatal message; Right text -> putStr text }
        ["--link-crate", file] -> crateCommand (PrintSource False) [] file
        "--run-crate" : rest -> case splitArguments rest of
          ([file], args) -> crateCommand RunSource args file
          ([file, "--installed", plan], args) ->
            ioBind (PlanBuild.installedTerm plan file) (runExecutable args)
          _ -> fatal usage
        _ -> source (PrintSource False) [] arguments

-- MLF.Primitive supplies the host name reported by --implementation-identity.
producerHost :: String
producerHost = implementationHost

checkSharedFiles :: [String] -> IO ()
checkSharedFiles files =
  do
    if L.null files
      then fatal "--check-shared requires a complete module source list"
      else ioReturn ()
    sources <-
      L.mapM
        ( \file ->
            do
              text <- readFile file
              case SourceParser.parseModuleWithProfile SharedHaskellV1 file text of
                Left message -> fatal message
                Right source -> ioReturn source
        )
        files
    case Modules.resolveCrateWithAllocator
      ImplicitPrelude
      SourceMap.empty
      Modules.freshNames
      sources of
      Left message -> fatal message
      Right _ ->
        putStrLn ("PASS shared syntax/name resolution: " ++ (showInt (L.length sources) ++ " modules"))

-- All CLI crate routes use the same admitted Prelude and closed-program
-- linking path, so retained and disk roots share exact codegen cache keys.
cachedCrateUsing cache file report = do
  linked <- Prepared.linkCrateFileWithFacts file
  case linked of
    Left message -> fatal message
    Right (checked, strictRows, newtypeRows) ->
      emitCachedCrateUsing (CrateCodegen.emitCrateCheckedWithFacts strictRows newtypeRows) cache report checked

emitCachedCrate = emitCachedCrateUsing CrateCodegen.emitCrateChecked

emitCachedCrateUsing generate cache report checked = do
  _ <- requireResult (checkExecutable checked)
  generated <- generate cache False checked
  case generated of
    Left message -> fatal message
    Right value -> case report of
      Nothing -> printLLVM (Right (CrateCodegen.codeChunks value))
      Just path -> do
        saved <- CrateCodegen.saveReport path value
        printLLVM (L.mapEither CrateCodegen.codeChunks saved)

-- This diagnostic file is separate from LLVM and all cache identities.
newCrateProfile profilePath =
  if eqString profilePath ""
    then ioReturn Nothing
    else
      Host.newPhaseProfile
        [ "read_ms",
          "decode_ms",
          "validate_ms",
          "prelude_check_ms",
          "link_ms",
          "final_check_ms",
          "optimize_ms",
          "emit_ms",
          "other_ms",
          "wire_decode_ms",
          "syntax_decode_ms",
          "image_decode_ms",
          "metadata_hash_ms",
          "reference_validate_ms",
          "fragment_validate_ms"
        ]

emitProfiledCrate profilePath profile strictRows newtypeRows checked = do
  prepared <- case checkExecutable checked of
    Left message -> ioReturn (Left message)
    Right () -> LLVM.prepareCheckedWithFactsProfiled strictRows newtypeRows profile False checked
  case prepared of
    Left message -> do Host.writePhaseProfile profilePath profile; fatal message
    Right entry -> do
      Host.phaseIO profile "emit_ms" (printLLVM (LLVM.emitPreparedChunks entry))
      Host.writePhaseProfile profilePath profile

crateCommand command args file = do
  profilePath <- getEnv "MLF_CRATE_PROFILE"
  profile <- newCrateProfile profilePath
  result <- Host.phaseIO profile "other_ms" (Prepared.linkCrateFileWithFactsProfiled profile file)
  case result of
    Left message -> do Host.writePhaseProfile profilePath profile; fatal message
    Right (checked, strictRows, newtypeRows) -> case command of
      PrintSource _ -> do
        putStrLn (Pretty.prettyTerm (Checked.term checked))
        Host.writePhaseProfile profilePath profile
      RunSource -> do Host.writePhaseProfile profilePath profile; runExecutable args checked
      EmitSource -> emitProfiledCrate profilePath profile strictRows newtypeRows checked
      _ -> fatal "invalid crate command"

splitArguments :: [String] -> ([String], [String])
splitArguments arguments = case arguments of
  [] -> ([], [])
  "--" : rest -> ([], rest)
  arg : rest -> case splitArguments rest of
    (input, program) -> (arg : input, program)

parseSource :: Bool -> [String] -> Either String Prepared.Source
parseSource allowExpression arguments = case arguments of
  [] -> Right Prepared.SourceStdin
  ["-"] -> Right Prepared.SourceStdin
  ["--expr", text] -> if allowExpression then Right (Prepared.SourceExpr "<expression>" text) else Left usage
  [file] -> if O.starts "--" file then Left usage else Right (Prepared.SourceFile file)
  _ -> Left usage

sourceCommand :: PreludeMode -> [String] -> Command -> [String] -> [String] -> IO ()
sourceCommand mode paths command args arguments = case parseSource True arguments of
  Left message -> fatal message
  Right source -> do
    let policy = case command of
          EmitSource -> Prepared.DirectUnlessRequested
          EmitObject _ _ -> Prepared.DirectUnlessRequested
          _ -> Prepared.DefaultPersistentCache
    compiled <- Prepared.compileSourceWithDecisionsFor policy Mode.emit mode paths source
    case compiled of
      Left error -> fatal (C.prettyError error)
      Right result -> case command of
        PrintSource True -> putStrLn (Prepared.sourceType result)
        PrintSource False -> do
          putStrLn ("-- type: " ++ Prepared.sourceType result)
          putStrLn (Pretty.prettyTerm (Prepared.compiledTerm result))
        RunSource -> runExecutable args (Prepared.checkedTerm result)
        EmitSource -> printLLVM (emitExecutableWithFacts (Prepared.frontendStrictFields result) (Prepared.frontendNewtypes result) (Prepared.checkedTerm result))
        EmitObject mTarget output -> do
          NativeCommand.protectObject output (L.map L.fst (Prepared.compiledInputs result))
          let checked = Prepared.checkedTerm result
              target = case mTarget of Nothing -> Target.defaultTarget; Just selected -> selected
          _ <- requireResult (checkExecutable checked)
          bytes <- ioBind (CrateCodegen.emitCheckedObjectWithFactsFor target (NCG.emitObjectFor target) (Prepared.frontendStrictFields result) (Prepared.frontendNewtypes result) checked) requireResult
          NativeCommand.writeObject output bytes
        _ -> fatal "invalid source command"

-- Use the normal file compiler, printer and target checker with each row's
-- own import paths. Runtime effects still exercise the actual CLI children.
testParityBatch :: String -> IO ()
testParityBatch request =
  do
    manifest <- J.read request
    L.mapM_ testParityRow (J.values manifest)

testParityRow :: J.Json -> IO ()
testParityRow row =
  do
    let source = J.getText "source" "" row
        stem = J.getText "stem" "" row
        mode = if J.getBool "no_prelude" False row then NoImplicitPrelude else ImplicitPrelude
        paths = J.getStrings "include_dirs" row
    -- Live examples, benchmarks and the stderr control exercise file admission.
    input <-
      if J.getBool "inline_archive" False row && L.not (J.has "original_path" row)
        then do
          text <- readFile source
          ioReturn (Prepared.SourceExpr source text)
        else ioReturn (Prepared.SourceFile source)
    compiled <- Prepared.compileSourceAndDecisions mode paths input
    let -- Only decisions produced by the source compiler can precede program stderr.
        metadata = case compiled of
          Right (_, rows) ->
            if J.has "expected_stdout" row
              then J.set "dependency_stderr" (J.str (L.unlines (L.map Mode.line rows))) J.empty
              else J.empty
          Left _ -> J.empty
        result = case compiled of
          Left error -> (1, C.prettyError error ++ "\n", "", Right "")
          Right (value, _) ->
            let target =
                  "-- type: "
                    ++ Prepared.sourceType value
                    ++ "\n"
                    ++ Pretty.prettyTerm (Prepared.compiledTerm value)
                    ++ "\n"
                checked = case Parse.parseTerm (stem ++ ".xmlf") target of
                  Left error -> Left error
                  Right term -> case Check.checkClosed term of
                    Left error -> Left error
                    Right ty -> Right (Pretty.prettyType ty ++ "\n")
             in (0, "", target, checked)
    case result of
      (status, diagnostic, target, checked) -> do
        writeFile (stem ++ ".xmlf") target
        writeFile (stem ++ ".stderr") diagnostic
        case checked of
          Left error -> do writeFile (stem ++ ".self.err") (error ++ "\n"); writeFile (stem ++ ".self.out") ""
          Right ty -> do writeFile (stem ++ ".self.err") ""; writeFile (stem ++ ".self.out") ty
        putStrLn
          ( J.render
              ( J.set
                  "id"
                  (J.get "id" row)
                  ( J.set
                      "compile_exit"
                      (J.num status)
                      ( J.set
                          "candidate_check_exit"
                          (J.num (case checked of Left _ -> 1; Right _ -> 0))
                          metadata
                      )
                  )
              )
          )

-- Native emission retains the normal source parser and diagnostics. The
-- prepared adapter authenticates its fixed installation before producing
-- IR whose explicit link inputs are returned by --native-install-info.
nativeSourceCommand :: PreludeMode -> [String] -> [String] -> IO ()
nativeSourceCommand mode paths arguments = case parseSource True arguments of
  Left message -> fatal message
  Right source -> do
    result <- Prepared.compileNativeWithDecisions Mode.emit mode paths source
    case result of
      Left error -> fatal (C.prettyError error)
      Right native -> printChunks (Prepared.nativeChunks native)

targetCommand :: Command -> [String] -> [String] -> IO ()
targetCommand command args arguments = case parseSource False arguments of
  Left message -> fatal message
  Right source -> do
    loaded <- Prepared.readSource source
    case loaded of
      Left message -> fatal message
      Right (file, input) -> case Parse.parseTerm file input of
        Left message -> fatal message
        Right term -> case command of
          CheckTarget -> case Check.checkClosed term of
            Left message -> fatal message
            Right ty -> putStrLn (Pretty.prettyType ty)
          RunTarget -> execute args term
          RunProgramTarget -> do
            result <- Runtime.runProgramWithArguments args term
            case result of { Left message -> panic message; Right _ -> ioReturn () }
          EmitTarget -> printLLVM (LLVM.emitLLVMChunks term)
          EmitIOTarget -> printLLVM (LLVM.emitLLVMIOChunks term)
          EmitTargetObject requireIO mTarget output -> do
            checked <- case Checked.check term of
              Left message -> fatal ("target verification failed: " ++ message)
              Right value -> ioReturn value
            prepared <- requireResult (LLVM.prepareChecked requireIO checked)
            let inputs = case source of
                  Prepared.SourceFile path -> [path]
                  _ -> []
            NativeCommand.protectObject output inputs
            let target = case mTarget of Nothing -> Target.defaultTarget; Just selected -> selected
            bytes <- ioBind (CrateCodegen.lowerRootObjectFor target (NCG.emitObjectFor target) (LLVM.preparedNativeUnit prepared)) requireResult
            NativeCommand.writeObject output bytes
          _ -> fatal "invalid target command"

checkExecutable :: Checked.CheckedTerm -> Either String ()
checkExecutable checked = TargetType.checkExecutableType (Checked.typeOf checked)

emitExecutable :: Checked.CheckedTerm -> Either String [String]
emitExecutable = emitExecutableWithFacts [] []

emitExecutableWithNewtypes :: [(String, String, String)] -> Checked.CheckedTerm -> Either String [String]
emitExecutableWithNewtypes = emitExecutableWithFacts []

emitExecutableWithFacts :: [(String, [Bool], String)] -> [(String, String, String)] -> Checked.CheckedTerm -> Either String [String]
emitExecutableWithFacts strictRows newtypeRows checked = do
  checkExecutable checked
  LLVM.emitCheckedChunksWithFacts strictRows newtypeRows False checked

runExecutable :: [String] -> Checked.CheckedTerm -> IO ()
runExecutable args checked = do
  _ <- requireResult (checkExecutable checked)
  execute args (Checked.term checked)

execute :: [String] -> XTerm -> IO ()
execute args term =
  do
    result <- Runtime.runTermWithArguments args term
    case result of
      Left message -> panic message
      Right ignored -> ioReturn ()

printLLVM :: Either String [String] -> IO ()
printLLVM result =
  case result of
    Left message -> fatal message
    Right chunks -> printChunks chunks

printChunkBatchSize :: Int
printChunkBatchSize = 65536

batchChunks :: Int -> [String] -> [String]
batchChunks limit chunks = batchChunksAcc limit [] 0 chunks

batchChunksAcc :: Int -> [String] -> Int -> [String] -> [String]
batchChunksAcc limit buffered bufferedBytes chunks =
  case chunks of
    [] ->
      case buffered of
        [] -> []
        _ -> [concatStringList (L.reverse buffered)]
    chunk : rest ->
      let size = stringLength chunk
       in if size == 0
            then batchChunksAcc limit buffered bufferedBytes rest
            else
              if size >= limit
                then
                  let tailBatches = chunk : batchChunksAcc limit [] 0 rest
                   in case buffered of
                        [] -> tailBatches
                        _ -> concatStringList (L.reverse buffered) : tailBatches
                else
                  if bufferedBytes + size >= limit
                    then concatStringList (L.reverse (chunk : buffered)) : batchChunksAcc limit [] 0 rest
                    else
                      let nextBytes = bufferedBytes + size
                       in seq nextBytes (batchChunksAcc limit (chunk : buffered) nextBytes rest)

printRawChunks :: [String] -> IO ()
printRawChunks chunks =
  case chunks of
    [] -> ioReturn ()
    chunk : rest ->
      do
        putStr chunk
        printRawChunks rest

printChunks :: [String] -> IO ()
printChunks chunks = printRawChunks (batchChunks printChunkBatchSize chunks)

runtimePath :: IO String
runtimePath =
  do
    executable <- getExecutablePath
    cwd <- canonicalPath "."
    chooseRuntime (L.append (ancestors (directory executable)) (ancestors cwd))

directory :: String -> String
directory path =
  let i = lastSlash path (stringLength path - 1)
   in if (i < 0) then "." else if (i == 0) then "/" else stringSlice path 0 i

lastSlash :: String -> Int -> Int
lastSlash path i =
  if (i < 0)
    then i
    else
      if ((stringCodeAt path i == 47) || (stringCodeAt path i == 92))
        then i
        else lastSlash path (i - 1)

ancestors :: String -> [String]
ancestors path =
  path : (if eqString (directory path) path then [] else ancestors (directory path))

chooseRuntime :: [String] -> IO String
chooseRuntime paths =
  case paths of
    [] -> fatal "Cannot find runtime/mlf_runtime.c beside the compiler or current directory."
    path : rest ->
      do
        c <- fileExists (path ++ "/runtime/mlf_runtime.c")
        h <- fileExists (path ++ "/runtime/mlf_runtime.h")
        if (c && h) then canonicalPath (path ++ "/runtime/mlf_runtime.c") else chooseRuntime rest

usage :: String
usage =
  "Usage: emlf [--no-prelude] [-i DIR ...] FILE -o OUTPUT [--build-dir FRESH]\n"
    ++ "       emlf build --plan PLAN --target NAME -o OUTPUT\n       emlf [--no-prelude] [-i DIR ...] [ACTION] [INPUT]\n\n"
    ++ "Compile a file to an executable with -o. Build a package or workspace with mlfpkg build.\n"
    ++ "For the actions below, INPUT is a file, --expr SOURCE, or - for standard input.\n"
    ++ "Omit INPUT to read standard input. Use -i to add a module search directory and --no-prelude to disable the implicit Prelude.\n\n"
    ++ "  emlf [INPUT]                     Write checked xMLF with its inferred source type.\n"
    ++ "  emlf --type [INPUT]              Check the source and print its inferred type.\n"
    ++ "  emlf --run [INPUT] [-- ARG ...]  Run an IO program and pass it arguments.\n"
    ++ "  emlf --emit-llvm [INPUT]         Write LLVM IR.\n\n"
    ++ "With xMLF input\n"
    ++ "  emlf --check [XMLF_FILE]                   Print the checked target type.\n"
    ++ "  emlf --run-xmlf [XMLF_FILE] [-- ARG ...]   Run an IO program.\n"
    ++ "  emlf --xmlf-to-llvm [XMLF_FILE]            Write LLVM IR.\n\n"
    ++ "Use emlf --version for the compiler version or emlf --help tools for stage and package commands.\n\n"
    ++
    -- Package managers and benchmark tools probe these exact words.
    "Tool capabilities: --implementation-identity crate-build-v1 build --codegen-cache --query-report --native-target-flags --link-mode --native-request retained-native-library-v1 unified-dag-session-v1 "
    ++ Target.capabilitiesText
    ++ "\n"

toolsUsage :: String
toolsUsage =
  "Source and xMLF stages\n"
    ++ "  emlf --check-shared FILE...                 Check shared grammar and name resolution.\n"
    ++ "  emlf --run-program-xmlf [XMLF_FILE] [-- ARG ...]\n"
    ++ "  emlf --xmlf-to-llvm-io [XMLF_FILE]          Require an IO entry point.\n"
    ++ "  emlf --llvm-runtime                        Print the path to the C runtime.\n"
    ++ "The --emit-llvm and --xmlf-to-llvm commands, including --xmlf-to-llvm-io, accept a -gc suffix.\n"
    ++ "Link their LLVM output with the C runtime and GMP.\n\n"
    ++ crateUsage
    ++ "\nInstalled native libraries\n"
    ++ "  emlf --native-install-info\n"
    ++ "  emlf [-i DIR ...] --emit-native-llvm [FILE | --expr SOURCE]\n"
    ++ "  emlf --emit-native-library-llvm\n"
    ++ "  emlf --native-library-metadata\n"
    ++ "  emlf --native-target-flags TRIPLE\n"
    ++ "Use the link inputs from --native-install-info with --emit-native-llvm.\n\n"
    ++ "Executable compilation also accepts emlf --compile FILE -o OUTPUT.\n"
    ++ "  emlf build [--backend=llvm|mlf-ncg] FILE -o OUTPUT [--build-dir FRESH]\n"
    ++ "Compiler identity\n  emlf --implementation-identity\n  emlf --executable-sha256\n"

crateUsage :: String
crateUsage =
  "Crate compilation\n"
    ++ "  emlf build --check-modules --plan FILE --build-dir DIR [--cache-dir DIR] [--target NAME] [--schedule split|fused] [--no-incremental]\n"
    ++ "  emlf build --plan FILE [--target NAME] [--crate-layout single|multi] [--schedule split|fused] [--link-mode ir|native|installed] -o OUTPUT\n"
    ++ "  emlf --emit-object --object PATH [--target TRIPLE] [FILE | --expr SOURCE]  Write a native NCG object.\n"
    ++ "  emlf build --emit object --object PATH [--steps PLAN] SPEC -o PREFIX [--codegen-cache DIR --query-report FILE | --native-request FILE]\n"
    ++ "  emlf build --emit object --object PATH --interface FILE.mlfci [--cache DIR --query-report FILE | --native-request FILE]\n"
    ++ "  emlf build --emit library-object --object PATH (FILE.mlfci | SPEC -o PREFIX) --native-request FILE [--closure-report FILE]\n"
    ++ "  emlf build --emit checked|llvm SPEC -o PREFIX [--no-incremental] [--codegen-cache DIR --query-report FILE]\n"
    ++ "  emlf build --emit checked-modules [--no-incremental|-Zincremental-verify-ich] [--verify-artifacts] [--steps PLAN] SPEC -o PREFIX\n"
    ++ "  emlf build --emit checked-artifacts --no-incremental [--verify-artifacts] [--steps PLAN] SPEC -o PREFIX\n"
    ++ "  emlf build --emit llvm|object [--object PATH] --interface FILE.mlfci --installed PLAN [--native-request FILE]\n"
    ++ "  emlf build --emit library-llvm|library-object [--object PATH] FILE.mlfci --installed PLAN --native-request FILE\n"
    ++ "  emlf build --emit checked|llvm --steps PLAN SPEC -o PREFIX [--no-incremental]\n"
    ++ "  (Set MLF_INCREMENTAL=0 or pass --no-incremental to bypass incremental query caches; CLI flags override MLF_INCREMENTAL.)\n"
    ++ "  emlf build --emit llvm --interface FILE.mlfci [--cache DIR --query-report FILE]\n"
    ++ "  emlf build --emit library-llvm FILE.mlfci --native-request FILE\n"
    ++ "  emlf build --emit library-llvm SPEC -o PREFIX --native-request FILE [--closure-report FILE]\n"
    ++ "  emlf --show-crate FILE.mlfci\n"
    ++ "  emlf --link-crate FILE.mlfci\n"
    ++ "  emlf --run-crate FILE.mlfci [--installed PLAN] [-- ARG ...]\n"
