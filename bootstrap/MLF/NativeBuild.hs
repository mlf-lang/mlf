-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module MLF.NativeBuild (run, protect, destinationPath, freshDirectory, allocateDirectory, withExclusiveDirectory) where

import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.CompilerCore as Core
import qualified Bootstrap.CrateCodegen as Codegen
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.NCG as NCG
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.Native.Prepare as Prepare
import qualified Bootstrap.Std as S
import Bootstrap.Types
import qualified MLF.PreparedCompiler as Prepared
import qualified MLF.PreparedNativeData as Native
import MLF.Primitive
import qualified Package.Build as Build
import qualified Package.DependencyMode as Mode
import qualified Package.Json as J
import qualified Package.OS as O
import qualified Package.RuntimeLibs as RuntimeLibs

fatal :: forall a. String -> IO a
fatal message = do putErr ("emlf: " ++ message ++ "\n"); exitWith 1; panic "exitWith returned"

require condition message = if condition then ioReturn () else fatal message

data Options = Options PreludeMode [String] String String String String

parse :: Options -> [String] -> Either String Options
parse options args = case args of
  [] -> case options of
    Options _ _ source output _ _ ->
      if eqString source "" || eqString output ""
        then Left "usage: emlf [-i DIR ...] SOURCE -o OUTPUT [--build-dir FRESH]"
        else Right options
  argument : rest ->
    if O.starts "--backend=" argument
      then case options of
        Options mode paths source output build previous -> do
          let backend = O.drop 10 argument
          S.ensure (eqString previous "") "duplicate --backend"
          S.ensure (Build.supportedBackend backend) ("unknown backend: " ++ backend)
          parse (Options mode paths source output build backend) rest
      else parseArgument options argument rest

parseArgument options argument rest = case options of
  Options mode paths source output build backend ->
    if eqString argument "-o"
      then case rest of
        value : tail ->
          if eqString output ""
            then parse (Options mode paths source value build backend) tail
            else Left "duplicate output option"
        _ -> Left "-o requires an output path"
      else
        if eqString argument "--build-dir"
          then case rest of
            value : tail ->
              if eqString build ""
                then parse (Options mode paths source output value backend) tail
                else Left "duplicate build directory"
            _ -> Left "--build-dir requires a fresh directory"
          else
            if eqString argument "-i"
              then case rest of
                value : tail -> parse (Options mode (S.snoc paths value) source output build backend) tail
                _ -> Left "-i requires a module search directory"
              else
                if O.starts "-i" argument && stringLength argument > 2
                  then parse (Options mode (S.snoc paths (O.drop 2 argument)) source output build backend) rest
                  else
                    if eqString argument "--no-prelude"
                      then parse (Options NoImplicitPrelude paths source output build backend) rest
                      else
                        if O.starts "-" argument
                          then Left ("unknown compilation option: " ++ argument)
                          else
                            if eqString source ""
                              then parse (Options mode paths argument output build backend) rest
                              else Left "executable compilation accepts exactly one source file"

exists path = do file <- fileExists path; dir <- directoryExists path; ioReturn (file || dir)

ensureDirectory path = do
  present <- directoryExists path
  if present then ioReturn () else O.mkdir path

-- canonicalPath requires an existing filesystem object. Resolve the nearest
-- existing parent before checking a destination that will be created later.
destinationPath :: String -> IO String
destinationPath path = do
  present <- exists path
  if present
    then canonicalPath path
    else do
      let parent = O.parent path; name = O.base path
      require (S.not (eqString parent path)) ("cannot resolve destination: " ++ path)
      resolved <- destinationPath parent
      ioReturn
        ( if eqString name "."
            then resolved
            else
              if eqString name ".."
                then O.parent resolved
                else O.join resolved name
        )

stripTrailingSlashes :: String -> String
stripTrailingSlashes path =
  let clean = O.normalize path
   in if stringLength clean
        > 1
        && O.ends "/" clean
        && S.not (O.drivePath clean && stringLength clean == 3)
        then stripTrailingSlashes (stringSlice clean 0 (stringLength clean - 1))
        else clean

freshDirectory :: String -> IO ()
freshDirectory path = do
  let clean = stripTrailingSlashes path
  present0 <- exists clean
  require (S.not present0) ("build directory must be fresh: " ++ path)
  target <- destinationPath clean
  let normalizedTarget = stripTrailingSlashes target
      parent = O.parent normalizedTarget
      name = O.base normalizedTarget
  require
    (S.not (eqString parent normalizedTarget || eqString name ""))
    ("invalid build directory: " ++ path)
  ensureDirectory parent
  canonicalParent <- canonicalPath parent
  let resolvedTarget = O.join canonicalParent name
      lockPath = O.join canonicalParent ".emlf-build.lock"
  require
    (S.not (eqString resolvedTarget lockPath))
    ("build directory conflicts with lock file: " ++ path)
  created <-
    RuntimeLibs.withFileLock
      lockPath
      ( do
          present <- exists resolvedTarget
          if present
            then ioReturn False
            else do
              O.mkdir resolvedTarget
              ioReturn True
      )
  require created ("build directory must be fresh: " ++ path)

allocateDirectory :: String -> Int -> IO String
allocateDirectory prefix _ = do
  let parent = O.parent prefix
  ensureDirectory parent
  canonicalParent <- canonicalPath parent
  let canonicalPrefix = O.join canonicalParent (O.base prefix)
      lockPath = O.join canonicalParent ".emlf-build.lock"
  RuntimeLibs.allocateExclusiveDir lockPath canonicalPrefix

withExclusiveDirectory :: forall a. String -> (String -> IO a) -> IO a
withExclusiveDirectory prefix action = do
  let parent = O.parent prefix
  ensureDirectory parent
  canonicalParent <- canonicalPath parent
  let canonicalPrefix = O.join canonicalParent (O.base prefix)
      lockPath = O.join canonicalParent ".emlf-build.lock"
  RuntimeLibs.withExclusiveDir lockPath canonicalPrefix action

save build receipt = writeFile (build ++ "/receipt.json") (J.render receipt ++ "\n")

failBuild :: forall a. String -> J.Json -> String -> IO a
failBuild build receipt message = do
  save build (J.set "error" (J.str message) receipt)
  fatal message

runPhase build receipt phase command = do
  let output = build ++ "/" ++ phase ++ ".stdout"; errors = build ++ "/" ++ phase ++ ".stderr"
  code <- O.exec "" command "" output errors 1800
  let updated =
        J.add
          "commands"
          ( J.object
              [ ("phase", J.str phase),
                ("command", J.stringArray command),
                ("exit_code", J.num code),
                ("stdout", J.str output),
                ("stderr", J.str errors)
              ]
          )
          receipt
  save build updated
  if code == 0
    then ioReturn updated
    else
      failBuild
        build
        updated
        (phase ++ " failed; see " ++ errors)

validateFile (path, digest) = do
  require (O.absolute path && stringLength digest == 64) "invalid installed file record"
  present <- fileExists path
  require present ("installed file missing: " ++ path)
  actual <- fileDigest path
  require (eqString actual digest) ("installed file changed: " ++ path)
  ioReturn path

validateFiles rows = S.mapM validateFile rows

validateSources inputs =
  S.mapM
    ( \(path, expected) -> do
        actual <- readFile path
        require (eqString actual expected) ("source changed during compilation: " ++ path)
        digest <- fileDigest path
        ioReturn (J.object [("path", J.str path), ("sha256", J.str digest)])
    )
    inputs

protect output paths = do
  resolved <- destinationPath output
  protected <- S.mapM destinationPath paths
  require (S.not (S.elem eqString resolved protected)) "output would replace a compilation input"

ancestors :: String -> [String]
ancestors path =
  path : (if eqString (O.parent path) path then [] else ancestors (O.parent path))

chooseRuntime :: [String] -> IO String
chooseRuntime paths =
  case paths of
    [] -> fatal "cannot find runtime/mlf_runtime.c beside the compiler or current directory"
    path : rest -> do
      c <- fileExists (path ++ "/runtime/mlf_runtime.c")
      h <- fileExists (path ++ "/runtime/mlf_runtime.h")
      if c && h then canonicalPath (path ++ "/runtime/mlf_runtime.c") else chooseRuntime rest

findStandaloneRuntime :: String -> String -> IO String
findStandaloneRuntime compiler cwd = do
  override <- getEnv "MLF_RUNTIME"
  if S.not (eqString override "")
    then canonicalPath override
    else chooseRuntime (S.append (ancestors (O.parent compiler)) (ancestors cwd))

resolveStandaloneLibs :: String -> IO String
resolveStandaloneLibs compiler = do
  override <- getEnv "MLF_RUNTIME_LIBS_DIR"
  if S.not (eqString override "")
    then ioReturn override
    else
      let candidate = O.join (O.parent (O.parent compiler)) "lib/mlf-runtime"
       in do
            present <- directoryExists candidate
            ioReturn (if present then candidate else "")

standaloneStackFlags :: String -> [String]
standaloneStackFlags system =
  if eqString system "Darwin"
    then ["-Wl,-stack_size,0x10000000"]
    else
      if eqString system "Windows"
        then ["-Wl,--stack,268435456", "-lshell32", "-Wl,--no-insert-timestamp"]
        else []

data Product = LLVMSource [String] | ObjectUnit Prepare.PreparedNativeUnit

prepareProduct direct compilation =
  let strictRows = Prepared.frontendStrictFields compilation
      newtypeRows = Prepared.frontendNewtypes compilation
      checked = Prepared.checkedTerm compilation
   in if direct
        then S.mapEither (S.compose ObjectUnit LLVM.preparedNativeUnit) (LLVM.prepareCheckedWithFacts strictRows newtypeRows True checked)
        else S.mapEither LLVMSource (LLVM.emitCheckedChunksWithFacts strictRows newtypeRows True checked)

generateProduct build receipt compiler clang target flags product = case product of
  LLVMSource chunks -> do
    writeFile (build ++ "/program.ll") (S.concatStrings chunks)
    runPhase
      build
      receipt
      "llvm"
      (S.append [clang, "-O2", "-Wno-override-module"] (S.append flags ["-c", build ++ "/program.ll", "-o", build ++ "/program.o"]))
  ObjectUnit unit -> do
    -- The platform probe is independent of MLF code generation. Never hand
    -- the machine code or a serialization of the prepared unit to a compiler.
    probed <- runPhase build receipt "target" [clang, "-dumpmachine"]
    triple <- ioBind (readFile (build ++ "/target.stdout")) (S.compose ioReturn O.trim)
    resolved <- case Target.parseTriple triple of
      Nothing -> failBuild build probed Target.unsupportedHostMessage
      Just probedTarget ->
        if eqString target "" || Target.matchesTargetTriple probedTarget target
          then ioReturn probedTarget
          else failBuild build probed Target.unsupportedHostMessage
    let object = build ++ "/program.o"
    producer <- fileDigest compiler
    result <- Codegen.lowerRootObjectFor resolved (NCG.emitObjectFor resolved) unit
    bytes <- S.either (failBuild build probed) ioReturn result
    written <- Storage.writeRawAtomic object bytes
    _ <- S.either (failBuild build probed) ioReturn written
    digest <- byteArrayDigest bytes
    let updated =
          J.object
            ( S.append
                [ ("backend", J.str Target.objectBackend),
                  ("producer", Build.obj2 "path" (J.str compiler) "sha256" (J.str producer)),
                  ("object", Build.obj2 "path" (J.str object) "sha256" (J.str digest)),
                  ("codegen", Build.objectFormatFor resolved),
                  ("runtime_abi", J.str Prepare.runtimeAbi),
                  ("object_jobs", J.num 1)
                ]
                (J.items probed)
            )
    verifyProduct build updated
    save build updated
    ioReturn updated

verifyProduct build receipt =
  if J.has "object" receipt
    then do
      let verify name = do
            let input = J.get name receipt
            actual <- fileDigest (J.getText "path" "" input)
            if eqString actual (J.getText "sha256" "" input)
              then ioReturn ()
              else failBuild build receipt ("direct " ++ name ++ " changed during compilation")
      verify "producer"
      verify "object"
    else ioReturn ()

finalProduct build receipt = do
  digest <- fileDigest (build ++ "/program.o")
  let updated = J.set "user_object_sha256" (J.str digest) receipt
  if J.has "object" receipt
    then do
      verifyProduct build receipt
      ioReturn updated
    else do
      llvm <- fileDigest (build ++ "/program.ll")
      ioReturn (J.set "llvm_sha256" (J.str llvm) updated)

runStandalone :: Bool -> PreludeMode -> [String] -> String -> String -> String -> IO ()
runStandalone direct selected roots sourceText outputText requestedBuild = do
  source <- canonicalPath sourceText
  present <- fileExists source
  require present ("source file missing: " ++ source)
  cwd <- canonicalPath "."
  let output = O.join cwd outputText
  compiler <- getExecutablePath
  protect output [source, compiler]
  isDirectory <- directoryExists output
  require (S.not isDirectory) "output is a directory"
  sourceHash <- fileDigest source
  compiled <- Prepared.compileSourceWithDecisions Mode.emit selected roots (Prepared.SourceFile source)
  case compiled of
    Left err -> fatal (Core.prettyError err)
    Right value -> do
      let sourceInputs = Prepared.compiledInputs value
      protect output (S.map S.fst sourceInputs)
      _ <- validateSources sourceInputs
      case prepareProduct direct value of
        Left msg -> fatal msg
        Right product -> do
          let selectedBuild =
                if eqString requestedBuild ""
                  then O.join (O.parent output) (".emlf-" ++ O.base output ++ "-")
                  else stripTrailingSlashes (O.join cwd requestedBuild)
          ensureDirectory (O.parent output)
          build <-
            if eqString requestedBuild ""
              then do
                canonicalOutParent <- canonicalPath (O.parent output)
                let lockPath = O.join canonicalOutParent ".emlf-build.lock"
                    canonicalPrefix = O.join canonicalOutParent (".emlf-" ++ O.base output ++ "-")
                protect output [lockPath]
                RuntimeLibs.allocateExclusiveDir lockPath canonicalPrefix
              else do
                targetBuild <- destinationPath selectedBuild
                let cleanTarget = stripTrailingSlashes targetBuild
                    buildLockPath = O.join (O.parent cleanTarget) ".emlf-build.lock"
                protect output [cleanTarget, buildLockPath]
                freshDirectory selectedBuild
                ioReturn selectedBuild
          programPath <- O.executable (build ++ "/program")
          protect
            output
            ( S.map
                (\name -> build ++ "/" ++ name)
                [ "receipt.json",
                  "program.ll",
                  "program.o",
                  "program",
                  O.base programPath,
                  "mlf_runtime_core.o",
                  "mlf_runtime_sys.o",
                  "mlf_process_supervisor.o",
                  "llvm.stdout",
                  "llvm.stderr",
                  "link.stdout",
                  "link.stderr"
                ]
            )
          canonicalOutput <- destinationPath output
          canonicalBuild <- canonicalPath build
          protect output [O.join (O.parent canonicalBuild) ".emlf-build.lock"]
          require
            ( S.not
                ( eqString canonicalOutput canonicalBuild
                    || O.starts (canonicalBuild ++ "/") canonicalOutput
                )
            )
            "output overlaps build directory"
          defaultClang <- O.envDefault "MLF_CLANG" "clang"
          clangName <- O.envDefault "CC" defaultClang
          clang <- O.which clangName
          pkg <- O.which "pkg-config"
          let probeDir = build ++ "/probe"
          O.mkdir probeDir
          systemText <- Build.raw probeDir ["/usr/bin/uname", "-s"]
          machineText <- Build.raw probeDir ["/usr/bin/uname", "-m"]
          let system = O.trim systemText
              machine = O.trim machineText
              hostDirect = Target.hostTarget system machine
              expectedTarget = case hostDirect of
                Just t -> Target.targetTriple t
                Nothing -> ""
          require (S.not direct || S.isJust hostDirect) Target.unsupportedHostMessage
          gmpText <- Build.raw probeDir (S.append [pkg] (O.words "--cflags --libs gmp"))
          let gmpFlags = Build.flags gmpText
          gmp <- Build.flagIdentity gmpFlags
          runtime <- findStandaloneRuntime compiler cwd
          let libraries = gmpFlags
              cflags = RuntimeLibs.compileFlags system machine libraries
              runtimeDir = O.parent runtime
          runtimeEntries <- O.entries runtimeDir
          let runtimeFiles =
                runtime
                  : S.map
                    (O.join runtimeDir)
                    (S.filter (\n -> (O.ends ".c" n || O.ends ".h" n)) runtimeEntries)
          protect
            output
            ( S.concat
                [ [source, compiler, clang, pkg],
                  runtimeFiles,
                  S.map S.fst (J.items (J.get "libraries" gmp)),
                  S.map S.fst (J.items (J.get "headers" gmp))
                ]
            )
          let initial =
                J.object
                  [ ("format", J.str "MLF-STANDALONE-PROGRAM-BUILD-1"),
                    ("complete", J.Boolean False),
                    ("source", J.str source),
                    ("source_sha256", J.str sourceHash),
                    ("output", J.str output),
                    ("compiler", J.str compiler),
                    ("runtime", J.str runtime),
                    ("fresh_user_compilation", J.Boolean True),
                    ("llvm_jobs", J.num (if direct then 0 else 1)),
                    ("commands", J.array [])
                  ]
          save build initial
          generated <- generateProduct build initial compiler clang expectedTarget [] product
          libsDir <- resolveStandaloneLibs compiler
          if S.not (eqString libsDir "")
            then do
              let rawSlots =
                    [ O.join libsDir RuntimeLibs.coreArchiveName,
                      O.join libsDir RuntimeLibs.sysArchiveName,
                      O.join libsDir RuntimeLibs.manifestName
                    ]
              libsExists <- directoryExists libsDir
              resolvedSlots <-
                if libsExists
                  then do
                    resolvedLibs <- canonicalPath libsDir
                    ioReturn
                      [ O.join resolvedLibs RuntimeLibs.coreArchiveName,
                        O.join resolvedLibs RuntimeLibs.sysArchiveName,
                        O.join resolvedLibs RuntimeLibs.manifestName
                      ]
                  else ioReturn []
              protect output (S.append rawSlots resolvedSlots)
            else ioReturn ()
          verified <-
            if eqString libsDir ""
              then ioReturn (Left "")
              else
                RuntimeLibs.verify
                  libsDir
                  (build ++ "/runtime-libs-probe")
                  clang
                  runtime
                  cflags
                  gmp
                  system
                  machine
          (afterRuntime, linkItems, archivePairs) <-
            case verified of
              Right verifiedLibs -> do
                let coreA = RuntimeLibs.verifiedCorePath verifiedLibs
                    sysA = RuntimeLibs.verifiedSysPath verifiedLibs
                    coreSha = RuntimeLibs.verifiedCoreSha verifiedLibs
                    sysSha = RuntimeLibs.verifiedSysSha verifiedLibs
                    fp = RuntimeLibs.verifiedFingerprint verifiedLibs
                    manifestFile = O.join (O.parent coreA) RuntimeLibs.manifestName
                    headerPaths =
                      case RuntimeLibs.verifiedHeaderBindings verifiedLibs of
                        J.Array rows ->
                          S.concatMap
                            ( \row ->
                                case row of
                                  J.Array [J.String origP, J.String realP, _] -> [origP, realP]
                                  _ -> []
                            )
                            rows
                        _ -> []
                    archives =
                      J.array
                        [ J.object [("path", J.str coreA), ("sha256", J.str coreSha)],
                          J.object [("path", J.str sysA), ("sha256", J.str sysSha)]
                        ]
                    updated =
                      J.set
                        "runtime_mode"
                        (J.str "precompiled-archive")
                        ( J.set
                            "runtime_reused"
                            (J.Boolean True)
                            ( J.set
                                "runtime_libs_fingerprint"
                                (J.str fp)
                                ( J.set
                                    "runtime_archives"
                                    archives
                                    (J.set "fallback_reason" (J.str "") generated)
                                )
                            )
                        )
                protect output (S.append [coreA, sysA, manifestFile] headerPaths)
                _ <- validateFiles [(coreA, coreSha), (sysA, sysSha)]
                save build updated
                ioReturn (updated, RuntimeLibs.archiveLinkArgs system coreA sysA, [(coreA, coreSha), (sysA, sysSha)])
              Left reason -> do
                if S.not (eqString reason "")
                  then putErr ("emlf: runtime-libs verification failed (" ++ reason ++ "); falling back to source compile\n")
                  else ioReturn ()
                stdEntry <- RuntimeLibs.isStandardSplitEntry runtime
                let commonFlags = S.append cflags ["-I" ++ runtimeDir]
                (afterCompile, freshObjects, depFiles) <-
                  if stdEntry
                    then do
                      let coreO = build ++ "/mlf_runtime_core.o"
                          sysO = build ++ "/mlf_runtime_sys.o"
                          supO = build ++ "/mlf_process_supervisor.o"
                          coreD = build ++ "/mlf_runtime_core.d"
                          sysD = build ++ "/mlf_runtime_sys.d"
                          supD = build ++ "/mlf_process_supervisor.d"
                      r1 <-
                        runPhase
                          build
                          generated
                          "runtime-core"
                          (S.append [clang] (S.append commonFlags ["-MD", "-MT", "core.o", "-MF", coreD, "-c", O.join runtimeDir "mlf_runtime_core.c", "-o", coreO]))
                      r2 <-
                        runPhase
                          build
                          r1
                          "runtime-sys"
                          (S.append [clang] (S.append commonFlags ["-DMLF_RUNTIME_EXTERNAL_PROCESS_SUPERVISOR=1", "-MD", "-MT", "sys.o", "-MF", sysD, "-c", O.join runtimeDir "mlf_runtime_sys.c", "-o", sysO]))
                      r3 <-
                        runPhase
                          build
                          r2
                          "runtime-supervisor"
                          (S.append [clang] (S.append commonFlags ["-MD", "-MT", "sup.o", "-MF", supD, "-c", O.join runtimeDir "mlf_process_supervisor.c", "-o", supO]))
                      ioReturn (r3, [coreO, sysO, supO], [coreD, sysD, supD])
                    else do
                      let runtimeO = build ++ "/runtime.o"
                          runtimeD = build ++ "/runtime.d"
                      r1 <-
                        runPhase
                          build
                          generated
                          "runtime"
                          (S.append [clang] (S.append commonFlags ["-MD", "-MT", "runtime.o", "-MF", runtimeD, "-c", runtime, "-o", runtimeO]))
                      ioReturn (r1, [runtimeO], [runtimeD])
                depTexts <- S.mapM readFile depFiles
                let freshDepPaths = S.nubBy eqString (S.concatMap (RuntimeLibs.parseDepfile cwd) depTexts)
                protect output freshDepPaths
                let updated =
                      J.set
                        "runtime_mode"
                        (J.str "fresh-source-compile")
                        ( J.set
                            "runtime_reused"
                            (J.Boolean False)
                            ( J.set
                                "runtime_libs_fingerprint"
                                (J.str "")
                                ( J.set
                                    "runtime_archives"
                                    (J.array [])
                                    (J.set "fallback_reason" (J.str reason) afterCompile)
                                )
                            )
                        )
                save build updated
                ioReturn (updated, freshObjects, [])
          verifyProduct build afterRuntime
          runtimeInputs <-
            if direct && S.null archivePairs
              then S.mapM (\path -> do digest <- fileDigest path; ioReturn (path, digest)) linkItems
              else ioReturn archivePairs
          let ready =
                if direct
                  then J.set "runtime_inputs" (J.array (S.map (\(path, digest) -> Build.obj2 "path" (J.str path) "sha256" (J.str digest)) runtimeInputs)) afterRuntime
                  else afterRuntime
          afterLink <-
            runPhase
              build
              ready
              "link"
              ( S.append
                  [clang, "-O2", "-Wno-override-module", build ++ "/program.o"]
                  ( S.append
                      linkItems
                      (S.append libraries (S.append ["-lm"] (S.append (standaloneStackFlags system) ["-o", programPath])))
                  )
              )
          _ <- validateFiles runtimeInputs
          completed <- finalProduct build afterLink
          sourceRows <- validateSources sourceInputs
          sourceAfter <- fileDigest source
          require (eqString sourceHash sourceAfter) "source changed during compilation"
          outIsDirNow <- directoryExists output
          require (S.not outIsDirNow) "output is a directory"
          builtHash <- fileDigest programPath
          let rawPublishPrefix = O.join (O.parent output) ".emlf-publish-"
              publishPrefix =
                if O.starts rawPublishPrefix output
                  then O.join (O.parent output) ".emlf-publish-alt-"
                  else rawPublishPrefix
          RuntimeLibs.withExclusiveDir
            (O.join (O.parent output) ".emlf-publish.lock")
            publishPrefix
            ( \publish -> do
                let staged = O.join publish (O.base programPath)
                O.copy programPath staged
                stagedHash <- fileDigest staged
                require (eqString builtHash stagedHash) "staged binary changed during publication"
                O.move staged output
            )
          outputHash <- fileDigest output
          save
            build
            ( J.set
                "source_inputs"
                (J.array sourceRows)
                ( J.set
                    "complete"
                    (J.Boolean True)
                    ( J.set
                        "output_sha256"
                        (J.str outputHash)
                        completed
                    )
                )
            )
          putStrLn (build ++ "/receipt.json")

run :: PreludeMode -> [String] -> [String] -> IO ()
run mode paths arguments = case parse (Options mode paths "" "" "" "") arguments of
  Left message -> fatal message
  Right (Options selected roots sourceText outputText requestedBuild backend) ->
    let direct = eqString backend Target.objectBackend
        installed compile wrap = runInstalled direct selected roots sourceText outputText requestedBuild compile wrap
     in if S.not Native.enabled
          then runStandalone direct selected roots sourceText outputText requestedBuild
          else
            if direct
              then installed Prepared.prepareNativeWithDecisions ObjectUnit
              else installed Prepared.compileNativeWithDecisions LLVMSource

runInstalled direct selected roots sourceText outputText requestedBuild compile wrap = do
  source <- canonicalPath sourceText
  present <- fileExists source
  require present ("source file missing: " ++ source)
  cwd <- canonicalPath "."
  let output = O.join cwd outputText
  compiler <- getExecutablePath
  protect output [source, compiler, Native.manifestPath]
  isDirectory <- directoryExists output
  require (S.not isDirectory) "output is a directory"
  let initial =
        J.object
          [ ("format", J.str "MLF-NATIVE-PROGRAM-BUILD-3"),
            ("complete", J.Boolean False),
            ("source", J.str source),
            ("output", J.str output),
            ("compiler", J.str compiler),
            ("fresh_user_compilation", J.Boolean True),
            ("llvm_jobs", J.num (if direct then 0 else 1)),
            ("commands", J.array [])
          ]
  sourceHash <- fileDigest source
  result <- compile Mode.emit selected roots (Prepared.SourceFile source)
  case result of
    Left error -> fatal (Core.prettyError error)
    Right compiled -> case Prepared.nativeLink compiled of
      Prepared.NativeLink objectFiles linkFiles flags -> do
        let installation = Prepared.nativeInstallation compiled
            fallback = Prepared.nativeFallback compiled
            providers = Prepared.nativeProviders compiled
            sourceInputs = Prepared.nativeInputs compiled
            runtime = Mode.Decision "runtime" Mode.Native "installed runtime object"
            decisions = S.snoc (Prepared.nativeDecisions compiled) runtime
            linkObjects =
              J.array
                ( S.map
                    ( \(path, digest) ->
                        J.object
                          [("path", J.str path), ("sha256", J.str digest)]
                    )
                    objectFiles
                )
            receipt =
              J.set
                "dependency_modes"
                (J.array (S.map Mode.json decisions))
                ( J.set
                    "link_objects"
                    linkObjects
                    ( J.set
                        "installation"
                        installation
                        ( J.set
                            "source_sha256"
                            (J.str sourceHash)
                            ( J.set
                                "native_providers"
                                (J.array providers)
                                ( J.set
                                    "runtime_reused"
                                    (J.Boolean True)
                                    (J.set "fallback_reason" (J.str fallback) initial)
                                )
                            )
                        )
                    )
                )
        -- The compiler already authenticated this exact manifest
        -- and its files. Keep their paths for destination protection; the
        -- bytes are checked again immediately before and after linking.
        let objects = S.map S.fst objectFiles
            dependencies = S.map S.fst linkFiles
            tool = J.get "clang" installation
        clang <- validateFile (J.getText "path" "" tool, J.getText "sha256" "" tool)
        protect
          output
          ( S.append
              [source, compiler, Native.manifestPath, clang]
              (S.append (S.map S.fst sourceInputs) (S.append (S.map S.fst Native.objectPaths) dependencies))
          )
        canonicalOutput <- destinationPath output
        sourceRoots <- S.mapM canonicalPath (J.getStrings "source_roots" installation)
        require
          (S.not (S.any (\root -> O.starts (root ++ "/") canonicalOutput || eqString root canonicalOutput) sourceRoots))
          "output would modify an installed standard-library source directory"
        let selectedBuild =
              if eqString requestedBuild ""
                then O.join (O.parent output) (".emlf-" ++ O.base output ++ "-")
                else O.join cwd requestedBuild
        canonicalBuild <- destinationPath selectedBuild
        require
          (S.not (S.any (\root -> O.starts (root ++ "/") canonicalBuild || eqString root canonicalBuild) sourceRoots))
          "build directory would modify an installed standard-library source directory"
        validateSources sourceInputs
        ensureDirectory (O.parent output)
        canonicalOutParent <- canonicalPath (O.parent output)
        let outLockPath = O.join canonicalOutParent ".emlf-build.lock"
        protect output [outLockPath]
        build <-
          if eqString requestedBuild ""
            then allocateDirectory selectedBuild 0
            else do
              let cleanBuild = stripTrailingSlashes canonicalBuild
                  buildLockPath = O.join (O.parent cleanBuild) ".emlf-build.lock"
              protect output [cleanBuild, buildLockPath]
              freshDirectory selectedBuild
              ioReturn selectedBuild
        protect
          output
          ( S.map
              (\name -> build ++ "/" ++ name)
              ["receipt.json", "program.ll", "program.o", "program", "llvm.stdout", "llvm.stderr", "link.stdout", "link.stderr"]
          )
        require (S.not (eqString output build)) "output is the build directory"
        save build receipt
        generated <-
          generateProduct
            build
            receipt
            compiler
            clang
            Native.targetTriple
            (O.nativeTargetFlags Native.targetTriple)
            (wrap (Prepared.nativeChunks compiled))
        validateFiles objectFiles
        validateFiles linkFiles
        Mode.emit runtime
        verifyProduct build generated
        afterLink <-
          runPhase
            build
            generated
            "link"
            ( S.append
                [clang, build ++ "/program.o"]
                (S.append objects (S.append flags ["-o", build ++ "/program"]))
            )
        validateFiles objectFiles
        validateFiles linkFiles
        completed <- finalProduct build afterLink
        sourceRows <- validateSources sourceInputs
        sourceAfter <- fileDigest source
        require (eqString sourceHash sourceAfter) "source changed during compilation"
        publish <- allocateDirectory (O.join (O.parent output) ".emlf-publish-") 0
        -- Paths are positional arguments to a fixed script, never shell
        -- source. One supervised process owns publication and cleanup.
        O.run
          ""
          [ "/bin/sh",
            "-c",
            "/bin/cp -p \"$1\" \"$2/program\" && /bin/mv -f \"$2/program\" \"$3\" && /bin/rmdir \"$2\"",
            "emlf-publish",
            build ++ "/program",
            publish,
            output
          ]
        outputHash <- fileDigest output
        save
          build
          ( J.set
              "source_inputs"
              (J.array sourceRows)
              ( J.set
                  "complete"
                  (J.Boolean True)
                  ( J.set
                      "output_sha256"
                      (J.str outputHash)
                      completed
                  )
              )
          )
        putStrLn (build ++ "/receipt.json")
