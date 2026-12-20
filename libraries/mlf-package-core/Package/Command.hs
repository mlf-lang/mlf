-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Package.Command where

import qualified Bootstrap.Std as S
import Bootstrap.Types
import MLF.Primitive
import qualified Package.Build as B
import qualified Package.Distribution as Distribution
import qualified Package.Json as J
import qualified Package.Manifest as M
import qualified Package.OS as O
import qualified Package.RuntimeLibs as RuntimeLibs
import qualified Package.Scheduler as Scheduler

usage :: String
usage =
  "Usage: mlfpkg [--manifest FILE] [--build-dir DIR] [--cache-dir DIR] [--compiler TOOL] [--clang TOOL] [--ncg TOOL | --backend=llvm|mlf-ncg]\n              [--backend-crate CRATE=llvm|mlf-ncg ...]\n              [--pkg-config TOOL] [--runtime FILE] [--runtime-libs DIR] [--timeout SECONDS] [--jobs N] [--locked] [--offline]\n              [--pgo-generate TARGET | --pgo-target TARGET --pgo-use FILE]\n              plan | lock | build [--target NAME ...] [--crate-layout single|multi] [--schedule split|fused] [--link-mode ir|native] | test [--target NAME ...] | run NAME [-- ARGS...]\n              release DIRECTORY | pack RELEASE_DIRECTORY ASSET_FILE | runtime-libs OUTPUT_DIR\nPackage builds default to --schedule "
    ++ Scheduler.buildSchedule J.empty
    ++ ".\nFor multi-crate builds with --jobs 1 and --timeout, the runner limits each action unless --schedule split is explicit. Explicit split limits individual commands.\nPackage manifests: mlf-package.json. Dependencies select local source, checked directories, or pinned GitHub release assets.\n"

-- Plans and build caches keep the full snapshot. Only fetched packages
-- have a resolution identity independent of the working tree.
remoteLock :: J.Json -> J.Json
remoteLock snapshot =
  let rows = S.filter (J.has "source") (J.values (J.get "packages" snapshot))
      byName a b = compareString (J.getText "name" "" a) (J.getText "name" "" b)
   in J.Object [("format", J.num 2), ("packages", J.Array (S.sortBy byName rows))]

checkDependencyLock :: String -> J.Json -> IO ()
checkDependencyLock path snapshot = do
  exists <- fileExists path
  let expected = remoteLock snapshot
  if exists
    then do
      saved <- J.read path
      O.require (J.equal saved expected) "mlf.lock is stale; run mlfpkg lock"
    else
      O.require
        (S.null (J.values (J.get "packages" expected)))
        "missing mlf.lock for remote dependencies; run mlfpkg lock"

writeDependencyLock :: String -> J.Json -> IO ()
writeDependencyLock path snapshot =
  let lock = remoteLock snapshot
   in if S.null (J.values (J.get "packages" lock))
        then do
          exists <- fileExists path
          if exists then O.run "" ["/bin/rm", "-f", path] else ioReturn ()
        else do J.write path lock; putStrLn path

options :: J.Json -> [String] -> IO (J.Json, [String])
options config args = backendOptions options otherOptions config args

backendOptions next other config args = case args of
  "--backend-crate" : value : rest -> do
    updated <- B.overrideBackend config value
    next updated rest
  flag : rest ->
    if O.starts "--backend=" flag
      then do
        updated <- B.chooseBackend config (O.drop 10 flag)
        next updated rest
      else other config args
  [] -> other config args

otherOptions config args = case args of
  "--locked" : rest -> options (J.set "locked" (J.Boolean True) config) rest
  "--offline" : rest -> options (J.set "offline" (J.Boolean True) config) rest
  "build" : rest -> buildOptions config [] rest
  flag : value : rest ->
    if S.elem eqString flag (O.words "--manifest --build-dir --cache-dir --compiler --clang --ncg --pkg-config --runtime --runtime-libs --timeout --jobs --pgo-generate --pgo-target --pgo-use")
      then options (J.set (O.drop 2 flag) (J.str value) config) rest
      else
        if Scheduler.strategyFlag flag
          then do
            updated <- strategyOption config flag value
            options updated rest
          else ioReturn (config, args)
  _ -> ioReturn (config, args)

strategyOption config flag value = do
  let key = O.drop 2 flag
      choices = case flag of
        "--crate-layout" -> ["single", "multi"]
        "--schedule" -> ["split", "fused"]
        _ -> ["ir", "native"]
  O.require (S.elem eqString value choices) ("invalid " ++ flag ++ ": " ++ value)
  O.require (S.not (J.has key config)) ("duplicate " ++ flag)
  ioReturn (J.set key (J.str value) config)

buildOptions config reversed args =
  backendOptions
    (\updated -> buildOptions updated reversed)
    (\updated -> otherBuildOptions updated reversed)
    config
    args

otherBuildOptions config reversed args = case args of
  [] -> ioReturn (config, "build" : S.reverse reversed)
  "--target" : name : rest -> buildOptions config (name : "--target" : reversed) rest
  flag : value : rest ->
    if Scheduler.strategyFlag flag
      then do
        updated <- strategyOption config flag value
        buildOptions updated reversed rest
      else O.fatal usage
  _ -> O.fatal usage

resolveRuntimeLibsPath :: String -> J.Json -> J.Json
resolveRuntimeLibsPath cwd config =
  let value = J.getText "runtime-libs" "" config
   in if eqString value ""
        then config
        else J.set "runtime-libs" (J.str (O.join cwd value)) config

-- A saved plan can be executed from another working directory. Explicit
-- relative input paths retain their meaning; bare tool names stay on PATH.
planPaths cwd config =
  J.object
    ( S.map
        ( \row -> case row of
            (key, J.String value) ->
              let path = S.elem eqString key ["build-dir", "cache-dir", "runtime", "runtime-libs", "pgo-use"]
                  tool =
                    S.elem eqString key ["clang", "ncg", "pkg-config", "compiler"]
                      && S.length (O.split 47 (O.normalize value))
                      > 1
               in if (path || tool) && S.not (eqString value "") then (key, J.str (O.join cwd value)) else row
            _ -> row
        )
        (J.items config)
    )

renderPlan graph snapshot config dir value =
  J.render (J.set "build_plan" (Scheduler.resolvedPlan graph snapshot config (Scheduler.resolverCache dir config)) value)

selections :: [String] -> [String] -> IO [String]
selections acc args =
  let matchValueShared6 = args
   in case matchValueShared6 of
        [] ->
          do
            O.require (S.length acc == S.length (S.nubBy eqString acc)) "duplicate target selection"
            ioReturn acc
        matchValueShared7 : matchValueShared8 ->
          if MLF.Primitive.eqString matchValueShared7 "--target"
            then case matchValueShared8 of
              matchValueShared9 : matchValueShared10 ->
                let name = matchValueShared9
                 in let rest = matchValueShared10
                     in selections (S.snoc acc name) rest
              _ -> O.fatal usage
            else O.fatal usage
        _ -> O.fatal usage

configureCompiler :: M.Package -> String -> J.Json -> IO J.Json
configureCompiler package buildDirectory config =
  do
    let requested = J.getText "compiler" "" config
    if S.not (eqString requested "")
      then ioReturn config
      else do
        let checkout = M.packageRoot package
        let candidates0 =
              if eqString (M.packageName package) "mlf-compiler"
                then [buildDirectory ++ "/bin/emlf", checkout ++ "/.mlf-build/bin/emlf", checkout ++ "/.mlf-build/mlf-native/bin/emlf"]
                else []
        candidates <- S.mapM O.executable candidates0
        available <-
          S.mapM
            ( \path ->
                do
                  present <- fileExists path
                  ioReturn (if present then Just path else Nothing)
            )
            candidates
        let selected = S.fromMaybe "emlf" (S.listToMaybe (S.catMaybes available))
        ioReturn (J.set "compiler" (J.str selected) config)

expand :: [(String, String)] -> String -> String
expand replacements text =
  S.foldl (\acc entry -> O.replace (S.fst entry) (S.snd entry) acc) text replacements

recordTestFailure :: B.Builder -> J.Json -> String -> String -> IO ()
recordTestFailure b row reason diagnostic =
  B.record
    b
    "tests"
    ( J.set
        "passed"
        (J.Boolean False)
        (J.set "reason" (J.str reason) (J.set "diagnostic" (J.str diagnostic) row))
    )

testFailure :: forall a. B.Builder -> J.Json -> String -> String -> IO a
testFailure b row reason diagnostic = do
  recordTestFailure b row reason diagnostic
  O.fatal diagnostic

testCapture :: forall a. B.Builder -> J.Json -> String -> IO a -> IO a
testCapture b row path action =
  catchIOError
    action
    ( \error -> do
        recordTestFailure b row "capture" (path ++ (": " ++ textFromChars (ioeGetErrorString error)))
        ioError error
    )

commandTest ::
  B.Builder ->
  M.Package ->
  [(String, String)] ->
  String ->
  J.Json ->
  IO J.Json
commandTest b p built name target =
  do
    let binaries =
          S.map
            ( \n ->
                ("{bin:" ++ (n ++ "}"), B.executable b (builtArtifact built ("e-" ++ n) ++ "/program"))
            )
            (J.getStrings "requires" target)
    let requested = J.getStrings "command" target
    let replacements =
          S.append
            binaries
            [("{root}", M.packageRoot p), ("{build}", B.directory b), ("{cache}", B.cacheDirectory b)]
    let argv = S.map (expand replacements) requested
    O.require
      ( S.all
          ( \arg ->
              S.all
                (\prefix -> eqString arg (O.replace prefix "" arg))
                (O.words "{root {build {cache {bin:")
          )
          argv
      )
      "unresolved test placeholder"
    let log = (B.directory b ++ ("/tests/" ++ (name ++ ".log")))
    O.mkdir (O.parent log)
    setEnv "MLF_BUILD_REPORT" (B.reportPath b)
    code <-
      O.exec
        (M.packageRoot p)
        argv
        ""
        log
        log
        (readInt (J.getText "timeout" "1800" (B.config b)))
    let test = B.obj2 "name" (J.str name) "log" (J.str log)
        observed = J.set "exit_code" (J.num code) test
    hash <- testCapture b observed log (fileDigest log)
    B.record
      b
      "commands"
      ( B.info
          [("argv", J.stringArray argv), ("cwd", J.str (M.packageRoot p)), ("exit_code", J.num code), ("log", J.str log), ("sha256", J.str hash)]
      )
    let row = B.info (S.snoc (J.items test) ("sha256", J.str hash))
        observation = J.set "exit_code" (J.num code) row
    if code /= 0
      then
        testFailure
          b
          observation
          "exit"
          ("test " ++ (name ++ (" failed (" ++ (showInt code ++ ("); see " ++ log)))))
      else do
        text <- testCapture b observation log (readFile log)
        putStr (O.drop (S.max 0 (stringLength text - 3000)) text)
        ioReturn row

nativeTest ::
  B.Builder ->
  M.Package ->
  [(String, String)] ->
  String ->
  J.Json ->
  IO J.Json
nativeTest b p built name target =
  do
    let artifact = builtArtifact built ("t-test-" ++ name)
    let binary = B.executable b (artifact ++ "/program")
    let command =
          B.compiler b : "--run-crate" : (artifact ++ "/unit.mlfci") : "--" : J.getStrings "arguments" target
    let testDir = (B.directory b ++ ("/tests/" ++ name))
    O.mkdir testDir
    writeFile (testDir ++ "/stdin") (J.getText "stdin" "" target)
    let expected = J.getText "stdout" "" target
        check earlier backend argv = do
          let stdout = testDir ++ ("/" ++ (backend ++ ".stdout"))
              stderr = testDir ++ ("/" ++ (backend ++ ".stderr"))
              description = "test " ++ (name ++ (" (" ++ backend))
          code <-
            O.exec
              artifact
              argv
              (testDir ++ "/stdin")
              stdout
              stderr
              (readInt (J.getText "timeout" "1800" (B.config b)))
          let observation =
                B.info
                  [ ("name", J.str name),
                    ("backend", J.str backend),
                    ("backends", J.stringArray (S.snoc earlier backend)),
                    ("exit_code", J.num code),
                    ("stdout", J.str stdout),
                    ("stderr", J.str stderr)
                  ]
          out <- testCapture b observation stdout (readFile stdout)
          err <- testCapture b observation stderr (readFile stderr)
          if code /= 0
            then
              testFailure
                b
                observation
                "exit"
                (description ++ (") exited " ++ showInt code))
            else
              if S.not (eqString out expected)
                then
                  testFailure
                    b
                    (J.set "expected_stdout" (J.str expected) observation)
                    "stdout"
                    (description ++ ("): unexpected stdout " ++ J.quote out))
                else
                  if S.not (eqString err "")
                    then
                      testFailure
                        b
                        observation
                        "stderr"
                        (description ++ ("): unexpected stderr " ++ J.quote err))
                    else ioReturn observation
    check [] "interpreter" command
    let backend = B.crateBackend b (M.crateIdentity p ("target-test-" ++ name))
    observed <- check ["interpreter"] backend (binary : J.getStrings "arguments" target)
    let output = J.getText "stdout" "" observed
    hash <- testCapture b observed output (fileDigest output)
    ioReturn
      ( B.info
          [("name", J.str name), ("backends", J.stringArray ["interpreter", backend]), ("stdout_sha256", J.str hash)]
      )

runTests :: B.Builder -> M.Package -> [(String, String)] -> [String] -> IO ()
runTests b p built names =
  S.mapM_
    ( \name ->
        do
          putStrLn ("Testing " ++ name)
          let target = J.get name (J.getObject "tests" (M.packageData p))
          row <-
            if J.has "command" target
              then commandTest b p built name target
              else nativeTest b p built name target
          B.record b "tests" (J.set "passed" (J.Boolean True) row)
    )
    names

builtArtifact built name =
  S.fromMaybe (panic ("missing built target " ++ name)) (S.lookup eqString name built)

buildRequests p action names =
  let executables = J.getObject "executables" (M.packageData p)
   in if S.not (eqString action "test")
        then S.map (\name -> Scheduler.request name (J.get name executables) True) names
        else
          let tests = J.getObject "tests" (M.packageData p)
           in let required =
                    S.nubBy
                      eqString
                      (S.concatMap (\name -> J.getStrings "requires" (J.get name tests)) names)
               in S.append
                    (S.map (\name -> Scheduler.request name (J.get name executables) True) required)
                    ( S.map
                        (\name -> Scheduler.request ("test-" ++ name) (J.get name tests) False)
                        (S.filter (\name -> J.has "main" (J.get name tests)) names)
                    )

buildRuntimeLibs :: J.Json -> String -> IO ()
buildRuntimeLibs config outputDir = do
  outputIsFile <- fileExists outputDir
  O.require (S.not outputIsFile) ("runtime-libs output path is a file: " ++ outputDir)
  clangPath <- O.which (J.getText "clang" "clang" config)
  pkgPath <- O.which (J.getText "pkg-config" "pkg-config" config)
  let requestedRuntime = J.getText "runtime" "" config
  explicitRuntime <-
    if S.not (eqString requestedRuntime "")
      then do
        rtPresent <- fileExists requestedRuntime
        O.require rtPresent ("runtime file missing: " ++ requestedRuntime)
        resolved <- canonicalPath requestedRuntime
        ioReturn resolved
      else ioReturn ""
  O.mkdir outputDir
  resolvedOut <- canonicalPath outputDir
  ((runtimePath, cflags), (gmp, system, machine)) <-
    RuntimeLibs.withExclusiveDir
      (resolvedOut ++ ".lock")
      (O.join resolvedOut ".mlf-runtime-libs-probe-")
      ( \probeDir -> do
          systemText <- B.raw probeDir ["/usr/bin/uname", "-s"]
          machineText <- B.raw probeDir ["/usr/bin/uname", "-m"]
          let system = O.trim systemText; machine = O.trim machineText
          gmpText <- B.raw probeDir (S.append [pkgPath] (O.words "--cflags --libs gmp"))
          gmp <- B.flagIdentity (B.flags gmpText)
          runtimePath <-
            if S.not (eqString explicitRuntime "")
              then ioReturn explicitRuntime
              else
                let comp = J.getText "compiler" "" config
                 in if S.not (eqString comp "")
                      then do
                        compPath <- O.which comp
                        rtText <- B.raw probeDir [compPath, "--llvm-runtime"]
                        canonicalPath (O.trim rtText)
                      else do
                        present <- fileExists "runtime/mlf_runtime.c"
                        O.require present "missing --runtime PATH for runtime-libs"
                        canonicalPath "runtime/mlf_runtime.c"
          let cflags = RuntimeLibs.compileFlags system machine (J.getStrings "flags" gmp)
          ioReturn ((runtimePath, cflags), (gmp, system, machine))
      )
  _ <- RuntimeLibs.build resolvedOut clangPath runtimePath cflags gmp system machine
  putStrLn (O.join resolvedOut RuntimeLibs.manifestName)

run :: [String] -> IO ()
run args =
  do
    O.setupWindows
    compiler <- getEnv "MLF_COMPILER"
    defaultClang <- O.envDefault "MLF_CLANG" "clang"
    clang <- O.envDefault "CC" defaultClang
    runtimeLibsEnv <- getEnv "MLF_RUNTIME_LIBS_DIR"
    let baseConfig =
          B.info
            [("compiler", J.str compiler), ("clang", J.str clang)]
        initialConfig =
          if eqString runtimeLibsEnv ""
            then baseConfig
            else J.set "runtime-libs" (J.str runtimeLibsEnv) baseConfig
    boundValueShared27 <- options initialConfig args
    case boundValueShared27 of
      (parsed, command) ->
        do
          B.validateBackend parsed
          unsetEnv "MLF_RUNNER_TASK_SUPERVISED"
          config <-
            if Scheduler.hasStrategy parsed || case command of ["plan"] -> True; _ -> False
              then do cwd <- canonicalPath "."; ioReturn (planPaths cwd parsed)
              else
                if case command of
                  action : _ -> S.elem eqString action ["build", "test", "run"]
                  [] -> False
                  then do cwd <- canonicalPath "."; ioReturn (resolveRuntimeLibsPath cwd parsed)
                  else ioReturn parsed
          O.require
            ( S.not (Scheduler.hasStrategy config) || case command of
                action : _ -> S.elem eqString action ["build", "plan"]
                [] -> False
            )
            "crate strategies apply to build and plan"
          case command of
            ["runtime-libs", outputDir] -> buildRuntimeLibs config outputDir
            "runtime-libs" : _ -> O.fatal usage
            _ ->
              let matchValueShared14 = command
               in case matchValueShared14 of
                    matchValueShared15 : matchValueShared16 ->
                      if MLF.Primitive.eqString matchValueShared15 "__build-worker"
                        then case matchValueShared16 of
                          matchValueShared21 : matchValueShared22 ->
                            case matchValueShared22 of
                              matchValueShared23 : matchValueShared24 ->
                                case matchValueShared24 of
                                  matchValueShared25 : matchValueShared26 ->
                                    case matchValueShared26 of
                                      [] ->
                                        let context = matchValueShared21
                                         in let invocation = matchValueShared23
                                             in let identity = matchValueShared25
                                                 in Scheduler.worker context invocation identity
                                      _ ->
                                        let rest = matchValueShared16
                                         in let action = matchValueShared15
                                             in do
                                                  O.require
                                                    ( S.elem
                                                        eqString
                                                        action
                                                        (O.words "plan lock build test run release")
                                                    )
                                                    usage
                                                  let manifest = J.getText "manifest" "mlf-package.json" config
                                                  path <- canonicalPath manifest
                                                  let packageDir = O.parent path
                                                  let buildDir =
                                                        J.getText
                                                          "build-dir"
                                                          (packageDir ++ "/.mlf-build")
                                                          config
                                                  let building =
                                                        S.elem eqString action (O.words "build test run release")
                                                  if building then O.mkdir buildDir else ioReturn ()
                                                  dir <-
                                                    if building
                                                      then canonicalPath buildDir
                                                      else ioReturn buildDir
                                                  lock <-
                                                    if building
                                                      then acquireFileLock (dir ++ "/.lock")
                                                      else ioReturn (0 - 1)
                                                  if building
                                                    then B.recoverPublications dir
                                                    else ioReturn ()
                                                  if building
                                                    then
                                                      J.write
                                                        (dir ++ "/build-report.json")
                                                        ( B.obj2
                                                            "complete"
                                                            (J.Boolean False)
                                                            "implementation"
                                                            (J.str "MLF")
                                                        )
                                                    else ioReturn ()
                                                  graph <-
                                                    M.loadWith
                                                      path
                                                      ( J.set
                                                          "cache-dir"
                                                          (Scheduler.resolverCache dir config)
                                                          config
                                                      )
                                                  snapshot <- M.snapshot graph
                                                  let p = M.rootPackage graph
                                                  let lockPath = (M.packageRoot p ++ "/mlf.lock")
                                                  if J.getBool "locked" False config
                                                    then checkDependencyLock lockPath snapshot
                                                    else ioReturn ()
                                                  if eqString action "plan"
                                                    then do
                                                      O.require (S.null rest) usage
                                                      crates <- M.cratePlan graph
                                                      putStrLn
                                                        ( renderPlan
                                                            graph
                                                            snapshot
                                                            config
                                                            dir
                                                            ( J.set
                                                                "crates"
                                                                crates
                                                                ( J.set
                                                                    "modules"
                                                                    ( J.stringArray
                                                                        (S.map M.moduleName (M.modules graph))
                                                                    )
                                                                    ( J.set
                                                                        "executables"
                                                                        ( J.stringArray
                                                                            ( M.keys
                                                                                ( J.getObject
                                                                                    "executables"
                                                                                    (M.packageData p)
                                                                                )
                                                                            )
                                                                        )
                                                                        ( J.set
                                                                            "tests"
                                                                            ( J.stringArray
                                                                                ( M.keys
                                                                                    ( J.getObject
                                                                                        "tests"
                                                                                        (M.packageData p)
                                                                                    )
                                                                                )
                                                                            )
                                                                            snapshot
                                                                        )
                                                                    )
                                                                )
                                                            )
                                                        )
                                                    else
                                                      if eqString action "lock"
                                                        then do
                                                          O.require (S.null rest) usage
                                                          writeDependencyLock lockPath snapshot
                                                        else
                                                          if eqString action "release"
                                                            then case rest of
                                                              [destination] ->
                                                                do
                                                                  settings <- configureCompiler p dir config
                                                                  b <- B.create graph settings dir
                                                                  B.releasePackage b destination
                                                                  B.finish b
                                                                  releaseFileLock lock
                                                                  putStrLn
                                                                    ("release passed: " ++ destination)
                                                              _ -> O.fatal usage
                                                            else do
                                                              let targets =
                                                                    J.getObject
                                                                      ( if eqString action "test"
                                                                          then "tests"
                                                                          else "executables"
                                                                      )
                                                                      (M.packageData p)
                                                              selected <-
                                                                if eqString action "run"
                                                                  then case rest of
                                                                    name : _ ->
                                                                      ioReturn [name]
                                                                    [] -> O.fatal usage
                                                                  else selections [] rest
                                                              let names =
                                                                    if S.null selected
                                                                      then M.keys targets
                                                                      else selected
                                                              O.require
                                                                ( S.all
                                                                    (\name -> J.has name targets)
                                                                    names
                                                                )
                                                                ( "unknown target; available: "
                                                                    ++ S.intercalate ", " (M.keys targets)
                                                                )
                                                              O.require
                                                                ( S.not (S.null names)
                                                                    || ( eqString action "build"
                                                                           && S.not (S.null (M.packageModules p))
                                                                       )
                                                                )
                                                                "no targets selected"
                                                              settings <- configureCompiler p dir config
                                                              b <- B.create graph settings dir
                                                              built <-
                                                                Scheduler.execute
                                                                  b
                                                                  (eqString action "build")
                                                                  ( eqString action "build"
                                                                      && S.null names
                                                                  )
                                                                  (buildRequests p action names)
                                                              if eqString action "test"
                                                                then runTests b p built names
                                                                else ioReturn ()
                                                              B.finish b
                                                              if eqString action "build"
                                                                then
                                                                  S.mapM_
                                                                    ( \name ->
                                                                        putStrLn
                                                                          ( B.executable
                                                                              b
                                                                              (dir ++ ("/bin/" ++ name))
                                                                          )
                                                                    )
                                                                    names
                                                                else ioReturn ()
                                                              releaseFileLock lock
                                                              if eqString action "run"
                                                                then case rest of
                                                                  name : arguments ->
                                                                    do
                                                                      let forwarded =
                                                                            let matchValueShared11 =
                                                                                  arguments
                                                                             in case matchValueShared11 of
                                                                                  matchValueShared12 : matchValueShared13 ->
                                                                                    if MLF.Primitive.eqString
                                                                                      matchValueShared12
                                                                                      "--"
                                                                                      then
                                                                                        let tail =
                                                                                              matchValueShared13
                                                                                         in tail
                                                                                      else arguments
                                                                                  _ -> arguments
                                                                      code <-
                                                                        O.exec
                                                                          (M.packageRoot p)
                                                                          ( B.executable
                                                                              b
                                                                              ( dir
                                                                                  ++ ("/bin/" ++ name)
                                                                              )
                                                                              : forwarded
                                                                          )
                                                                          ""
                                                                          ""
                                                                          ""
                                                                          ( readInt
                                                                              ( J.getText
                                                                                  "timeout"
                                                                                  "1800"
                                                                                  config
                                                                              )
                                                                          )
                                                                      exitWith code
                                                                  [] -> O.fatal usage
                                                                else
                                                                  putStrLn
                                                                    ( action
                                                                        ++ ( " passed; report: "
                                                                               ++ (dir ++ "/build-report.json")
                                                                           )
                                                                    )
                                  _ ->
                                    let rest = matchValueShared16
                                     in let action = matchValueShared15
                                         in do
                                              O.require
                                                ( S.elem
                                                    eqString
                                                    action
                                                    (O.words "plan lock build test run release")
                                                )
                                                usage
                                              let manifest = J.getText "manifest" "mlf-package.json" config
                                              path <- canonicalPath manifest
                                              let packageDir = O.parent path
                                              let buildDir =
                                                    J.getText "build-dir" (packageDir ++ "/.mlf-build") config
                                              let building =
                                                    S.elem eqString action (O.words "build test run release")
                                              if building then O.mkdir buildDir else ioReturn ()
                                              dir <-
                                                if building then canonicalPath buildDir else ioReturn buildDir
                                              lock <-
                                                if building
                                                  then acquireFileLock (dir ++ "/.lock")
                                                  else ioReturn (0 - 1)
                                              if building then B.recoverPublications dir else ioReturn ()
                                              if building
                                                then
                                                  J.write
                                                    (dir ++ "/build-report.json")
                                                    ( B.obj2
                                                        "complete"
                                                        (J.Boolean False)
                                                        "implementation"
                                                        (J.str "MLF")
                                                    )
                                                else ioReturn ()
                                              graph <-
                                                M.loadWith
                                                  path
                                                  ( J.set
                                                      "cache-dir"
                                                      (Scheduler.resolverCache dir config)
                                                      config
                                                  )
                                              snapshot <- M.snapshot graph
                                              let p = M.rootPackage graph
                                              let lockPath = (M.packageRoot p ++ "/mlf.lock")
                                              if J.getBool "locked" False config
                                                then checkDependencyLock lockPath snapshot
                                                else ioReturn ()
                                              if eqString action "plan"
                                                then do
                                                  O.require (S.null rest) usage
                                                  crates <- M.cratePlan graph
                                                  putStrLn
                                                    ( renderPlan
                                                        graph
                                                        snapshot
                                                        config
                                                        dir
                                                        ( J.set
                                                            "crates"
                                                            crates
                                                            ( J.set
                                                                "modules"
                                                                ( J.stringArray
                                                                    (S.map M.moduleName (M.modules graph))
                                                                )
                                                                ( J.set
                                                                    "executables"
                                                                    ( J.stringArray
                                                                        ( M.keys
                                                                            ( J.getObject
                                                                                "executables"
                                                                                (M.packageData p)
                                                                            )
                                                                        )
                                                                    )
                                                                    ( J.set
                                                                        "tests"
                                                                        ( J.stringArray
                                                                            ( M.keys
                                                                                ( J.getObject
                                                                                    "tests"
                                                                                    (M.packageData p)
                                                                                )
                                                                            )
                                                                        )
                                                                        snapshot
                                                                    )
                                                                )
                                                            )
                                                        )
                                                    )
                                                else
                                                  if eqString action "lock"
                                                    then do
                                                      O.require (S.null rest) usage
                                                      writeDependencyLock lockPath snapshot
                                                    else
                                                      if eqString action "release"
                                                        then case rest of
                                                          [destination] ->
                                                            do
                                                              settings <- configureCompiler p dir config
                                                              b <- B.create graph settings dir
                                                              B.releasePackage b destination
                                                              B.finish b
                                                              releaseFileLock lock
                                                              putStrLn ("release passed: " ++ destination)
                                                          _ -> O.fatal usage
                                                        else do
                                                          let targets =
                                                                J.getObject
                                                                  ( if eqString action "test"
                                                                      then "tests"
                                                                      else "executables"
                                                                  )
                                                                  (M.packageData p)
                                                          selected <-
                                                            if eqString action "run"
                                                              then case rest of
                                                                name : _ ->
                                                                  ioReturn [name]
                                                                [] -> O.fatal usage
                                                              else selections [] rest
                                                          let names =
                                                                if S.null selected
                                                                  then M.keys targets
                                                                  else selected
                                                          O.require
                                                            (S.all (\name -> J.has name targets) names)
                                                            ( "unknown target; available: "
                                                                ++ S.intercalate ", " (M.keys targets)
                                                            )
                                                          O.require
                                                            ( S.not (S.null names)
                                                                || ( eqString action "build"
                                                                       && S.not (S.null (M.packageModules p))
                                                                   )
                                                            )
                                                            "no targets selected"
                                                          settings <- configureCompiler p dir config
                                                          b <- B.create graph settings dir
                                                          built <-
                                                            Scheduler.execute
                                                              b
                                                              (eqString action "build")
                                                              (eqString action "build" && S.null names)
                                                              (buildRequests p action names)
                                                          if eqString action "test"
                                                            then runTests b p built names
                                                            else ioReturn ()
                                                          B.finish b
                                                          if eqString action "build"
                                                            then
                                                              S.mapM_
                                                                ( \name ->
                                                                    putStrLn
                                                                      ( B.executable
                                                                          b
                                                                          (dir ++ ("/bin/" ++ name))
                                                                      )
                                                                )
                                                                names
                                                            else ioReturn ()
                                                          releaseFileLock lock
                                                          if eqString action "run"
                                                            then case rest of
                                                              name : arguments ->
                                                                do
                                                                  let forwarded =
                                                                        let matchValueShared11 = arguments
                                                                         in case matchValueShared11 of
                                                                              matchValueShared12 : matchValueShared13 ->
                                                                                if MLF.Primitive.eqString
                                                                                  matchValueShared12
                                                                                  "--"
                                                                                  then
                                                                                    let tail =
                                                                                          matchValueShared13
                                                                                     in tail
                                                                                  else arguments
                                                                              _ -> arguments
                                                                  code <-
                                                                    O.exec
                                                                      (M.packageRoot p)
                                                                      ( B.executable
                                                                          b
                                                                          (dir ++ ("/bin/" ++ name))
                                                                          : forwarded
                                                                      )
                                                                      ""
                                                                      ""
                                                                      ""
                                                                      ( readInt
                                                                          ( J.getText
                                                                              "timeout"
                                                                              "1800"
                                                                              config
                                                                          )
                                                                      )
                                                                  exitWith code
                                                              [] -> O.fatal usage
                                                            else
                                                              putStrLn
                                                                ( action
                                                                    ++ ( " passed; report: "
                                                                           ++ (dir ++ "/build-report.json")
                                                                       )
                                                                )
                              _ ->
                                let rest = matchValueShared16
                                 in let action = matchValueShared15
                                     in do
                                          O.require
                                            ( S.elem
                                                eqString
                                                action
                                                (O.words "plan lock build test run release")
                                            )
                                            usage
                                          let manifest = J.getText "manifest" "mlf-package.json" config
                                          path <- canonicalPath manifest
                                          let packageDir = O.parent path
                                          let buildDir =
                                                J.getText "build-dir" (packageDir ++ "/.mlf-build") config
                                          let building =
                                                S.elem eqString action (O.words "build test run release")
                                          if building then O.mkdir buildDir else ioReturn ()
                                          dir <-
                                            if building then canonicalPath buildDir else ioReturn buildDir
                                          lock <-
                                            if building
                                              then acquireFileLock (dir ++ "/.lock")
                                              else ioReturn (0 - 1)
                                          if building then B.recoverPublications dir else ioReturn ()
                                          if building
                                            then
                                              J.write
                                                (dir ++ "/build-report.json")
                                                ( B.obj2
                                                    "complete"
                                                    (J.Boolean False)
                                                    "implementation"
                                                    (J.str "MLF")
                                                )
                                            else ioReturn ()
                                          graph <-
                                            M.loadWith
                                              path
                                              ( J.set
                                                  "cache-dir"
                                                  (Scheduler.resolverCache dir config)
                                                  config
                                              )
                                          snapshot <- M.snapshot graph
                                          let p = M.rootPackage graph
                                          let lockPath = (M.packageRoot p ++ "/mlf.lock")
                                          if J.getBool "locked" False config
                                            then checkDependencyLock lockPath snapshot
                                            else ioReturn ()
                                          if eqString action "plan"
                                            then do
                                              O.require (S.null rest) usage
                                              crates <- M.cratePlan graph
                                              putStrLn
                                                ( renderPlan
                                                    graph
                                                    snapshot
                                                    config
                                                    dir
                                                    ( J.set
                                                        "crates"
                                                        crates
                                                        ( J.set
                                                            "modules"
                                                            ( J.stringArray
                                                                (S.map M.moduleName (M.modules graph))
                                                            )
                                                            ( J.set
                                                                "executables"
                                                                ( J.stringArray
                                                                    ( M.keys
                                                                        ( J.getObject
                                                                            "executables"
                                                                            (M.packageData p)
                                                                        )
                                                                    )
                                                                )
                                                                ( J.set
                                                                    "tests"
                                                                    ( J.stringArray
                                                                        ( M.keys
                                                                            ( J.getObject
                                                                                "tests"
                                                                                (M.packageData p)
                                                                            )
                                                                        )
                                                                    )
                                                                    snapshot
                                                                )
                                                            )
                                                        )
                                                    )
                                                )
                                            else
                                              if eqString action "lock"
                                                then do
                                                  O.require (S.null rest) usage
                                                  writeDependencyLock lockPath snapshot
                                                else
                                                  if eqString action "release"
                                                    then case rest of
                                                      [destination] ->
                                                        do
                                                          settings <- configureCompiler p dir config
                                                          b <- B.create graph settings dir
                                                          B.releasePackage b destination
                                                          B.finish b
                                                          releaseFileLock lock
                                                          putStrLn ("release passed: " ++ destination)
                                                      _ -> O.fatal usage
                                                    else do
                                                      let targets =
                                                            J.getObject
                                                              ( if eqString action "test"
                                                                  then "tests"
                                                                  else "executables"
                                                              )
                                                              (M.packageData p)
                                                      selected <-
                                                        if eqString action "run"
                                                          then case rest of
                                                            name : _ -> ioReturn [name]
                                                            [] -> O.fatal usage
                                                          else selections [] rest
                                                      let names =
                                                            if S.null selected
                                                              then M.keys targets
                                                              else selected
                                                      O.require
                                                        (S.all (\name -> J.has name targets) names)
                                                        ( "unknown target; available: "
                                                            ++ S.intercalate ", " (M.keys targets)
                                                        )
                                                      O.require
                                                        ( S.not (S.null names)
                                                            || ( eqString action "build"
                                                                   && S.not (S.null (M.packageModules p))
                                                               )
                                                        )
                                                        "no targets selected"
                                                      settings <- configureCompiler p dir config
                                                      b <- B.create graph settings dir
                                                      built <-
                                                        Scheduler.execute
                                                          b
                                                          (eqString action "build")
                                                          (eqString action "build" && S.null names)
                                                          (buildRequests p action names)
                                                      if eqString action "test"
                                                        then runTests b p built names
                                                        else ioReturn ()
                                                      B.finish b
                                                      if eqString action "build"
                                                        then
                                                          S.mapM_
                                                            ( \name ->
                                                                putStrLn
                                                                  ( B.executable
                                                                      b
                                                                      (dir ++ ("/bin/" ++ name))
                                                                  )
                                                            )
                                                            names
                                                        else ioReturn ()
                                                      releaseFileLock lock
                                                      if eqString action "run"
                                                        then case rest of
                                                          name : arguments ->
                                                            do
                                                              let forwarded =
                                                                    let matchValueShared11 = arguments
                                                                     in case matchValueShared11 of
                                                                          matchValueShared12 : matchValueShared13 ->
                                                                            if MLF.Primitive.eqString
                                                                              matchValueShared12
                                                                              "--"
                                                                              then
                                                                                let tail = matchValueShared13
                                                                                 in tail
                                                                              else arguments
                                                                          _ -> arguments
                                                              code <-
                                                                O.exec
                                                                  (M.packageRoot p)
                                                                  ( B.executable
                                                                      b
                                                                      (dir ++ ("/bin/" ++ name))
                                                                      : forwarded
                                                                  )
                                                                  ""
                                                                  ""
                                                                  ""
                                                                  ( readInt
                                                                      ( J.getText
                                                                          "timeout"
                                                                          "1800"
                                                                          config
                                                                      )
                                                                  )
                                                              exitWith code
                                                          [] -> O.fatal usage
                                                        else
                                                          putStrLn
                                                            ( action
                                                                ++ ( " passed; report: "
                                                                       ++ (dir ++ "/build-report.json")
                                                                   )
                                                            )
                          _ ->
                            let rest = matchValueShared16
                             in let action = matchValueShared15
                                 in do
                                      O.require
                                        (S.elem eqString action (O.words "plan lock build test run release"))
                                        usage
                                      let manifest = J.getText "manifest" "mlf-package.json" config
                                      path <- canonicalPath manifest
                                      let packageDir = O.parent path
                                      let buildDir = J.getText "build-dir" (packageDir ++ "/.mlf-build") config
                                      let building = S.elem eqString action (O.words "build test run release")
                                      if building then O.mkdir buildDir else ioReturn ()
                                      dir <- if building then canonicalPath buildDir else ioReturn buildDir
                                      lock <-
                                        if building
                                          then acquireFileLock (dir ++ "/.lock")
                                          else ioReturn (0 - 1)
                                      if building then B.recoverPublications dir else ioReturn ()
                                      if building
                                        then
                                          J.write
                                            (dir ++ "/build-report.json")
                                            ( B.obj2
                                                "complete"
                                                (J.Boolean False)
                                                "implementation"
                                                (J.str "MLF")
                                            )
                                        else ioReturn ()
                                      graph <-
                                        M.loadWith
                                          path
                                          ( J.set
                                              "cache-dir"
                                              (Scheduler.resolverCache dir config)
                                              config
                                          )
                                      snapshot <- M.snapshot graph
                                      let p = M.rootPackage graph
                                      let lockPath = (M.packageRoot p ++ "/mlf.lock")
                                      if J.getBool "locked" False config
                                        then checkDependencyLock lockPath snapshot
                                        else ioReturn ()
                                      if eqString action "plan"
                                        then do
                                          O.require (S.null rest) usage
                                          crates <- M.cratePlan graph
                                          putStrLn
                                            ( renderPlan
                                                graph
                                                snapshot
                                                config
                                                dir
                                                ( J.set
                                                    "crates"
                                                    crates
                                                    ( J.set
                                                        "modules"
                                                        (J.stringArray (S.map M.moduleName (M.modules graph)))
                                                        ( J.set
                                                            "executables"
                                                            ( J.stringArray
                                                                ( M.keys
                                                                    ( J.getObject
                                                                        "executables"
                                                                        (M.packageData p)
                                                                    )
                                                                )
                                                            )
                                                            ( J.set
                                                                "tests"
                                                                ( J.stringArray
                                                                    ( M.keys
                                                                        (J.getObject "tests" (M.packageData p))
                                                                    )
                                                                )
                                                                snapshot
                                                            )
                                                        )
                                                    )
                                                )
                                            )
                                        else
                                          if eqString action "lock"
                                            then do
                                              O.require (S.null rest) usage
                                              writeDependencyLock lockPath snapshot
                                            else
                                              if eqString action "release"
                                                then case rest of
                                                  [destination] ->
                                                    do
                                                      settings <- configureCompiler p dir config
                                                      b <- B.create graph settings dir
                                                      B.releasePackage b destination
                                                      B.finish b
                                                      releaseFileLock lock
                                                      putStrLn ("release passed: " ++ destination)
                                                  _ -> O.fatal usage
                                                else do
                                                  let targets =
                                                        J.getObject
                                                          ( if eqString action "test"
                                                              then "tests"
                                                              else "executables"
                                                          )
                                                          (M.packageData p)
                                                  selected <-
                                                    if eqString action "run"
                                                      then case rest of
                                                        name : _ -> ioReturn [name]
                                                        [] -> O.fatal usage
                                                      else selections [] rest
                                                  let names =
                                                        if S.null selected then M.keys targets else selected
                                                  O.require
                                                    (S.all (\name -> J.has name targets) names)
                                                    ( "unknown target; available: "
                                                        ++ S.intercalate ", " (M.keys targets)
                                                    )
                                                  O.require
                                                    ( S.not (S.null names)
                                                        || ( eqString action "build"
                                                               && S.not (S.null (M.packageModules p))
                                                           )
                                                    )
                                                    "no targets selected"
                                                  settings <- configureCompiler p dir config
                                                  b <- B.create graph settings dir
                                                  built <-
                                                    Scheduler.execute
                                                      b
                                                      (eqString action "build")
                                                      (eqString action "build" && S.null names)
                                                      (buildRequests p action names)
                                                  if eqString action "test"
                                                    then runTests b p built names
                                                    else ioReturn ()
                                                  B.finish b
                                                  if eqString action "build"
                                                    then
                                                      S.mapM_
                                                        ( \name ->
                                                            putStrLn
                                                              (B.executable b (dir ++ ("/bin/" ++ name)))
                                                        )
                                                        names
                                                    else ioReturn ()
                                                  releaseFileLock lock
                                                  if eqString action "run"
                                                    then case rest of
                                                      name : arguments ->
                                                        do
                                                          let forwarded =
                                                                let matchValueShared11 = arguments
                                                                 in case matchValueShared11 of
                                                                      matchValueShared12 : matchValueShared13 ->
                                                                        if MLF.Primitive.eqString
                                                                          matchValueShared12
                                                                          "--"
                                                                          then
                                                                            let tail = matchValueShared13
                                                                             in tail
                                                                          else arguments
                                                                      _ -> arguments
                                                          code <-
                                                            O.exec
                                                              (M.packageRoot p)
                                                              ( B.executable
                                                                  b
                                                                  (dir ++ ("/bin/" ++ name))
                                                                  : forwarded
                                                              )
                                                              ""
                                                              ""
                                                              ""
                                                              ( readInt
                                                                  (J.getText "timeout" "1800" config)
                                                              )
                                                          exitWith code
                                                      [] -> O.fatal usage
                                                    else
                                                      putStrLn
                                                        ( action
                                                            ++ ( " passed; report: "
                                                                   ++ (dir ++ "/build-report.json")
                                                               )
                                                        )
                        else
                          if MLF.Primitive.eqString matchValueShared15 "--help"
                            then case matchValueShared16 of
                              [] -> putStr usage
                              _ ->
                                let rest = matchValueShared16
                                 in let action = matchValueShared15
                                     in do
                                          O.require
                                            ( S.elem
                                                eqString
                                                action
                                                (O.words "plan lock build test run release")
                                            )
                                            usage
                                          let manifest = J.getText "manifest" "mlf-package.json" config
                                          path <- canonicalPath manifest
                                          let packageDir = O.parent path
                                          let buildDir =
                                                J.getText "build-dir" (packageDir ++ "/.mlf-build") config
                                          let building =
                                                S.elem eqString action (O.words "build test run release")
                                          if building then O.mkdir buildDir else ioReturn ()
                                          dir <-
                                            if building then canonicalPath buildDir else ioReturn buildDir
                                          lock <-
                                            if building
                                              then acquireFileLock (dir ++ "/.lock")
                                              else ioReturn (0 - 1)
                                          if building then B.recoverPublications dir else ioReturn ()
                                          if building
                                            then
                                              J.write
                                                (dir ++ "/build-report.json")
                                                ( B.obj2
                                                    "complete"
                                                    (J.Boolean False)
                                                    "implementation"
                                                    (J.str "MLF")
                                                )
                                            else ioReturn ()
                                          graph <-
                                            M.loadWith
                                              path
                                              ( J.set
                                                  "cache-dir"
                                                  (Scheduler.resolverCache dir config)
                                                  config
                                              )
                                          snapshot <- M.snapshot graph
                                          let p = M.rootPackage graph
                                          let lockPath = (M.packageRoot p ++ "/mlf.lock")
                                          if J.getBool "locked" False config
                                            then checkDependencyLock lockPath snapshot
                                            else ioReturn ()
                                          if eqString action "plan"
                                            then do
                                              O.require (S.null rest) usage
                                              crates <- M.cratePlan graph
                                              putStrLn
                                                ( renderPlan
                                                    graph
                                                    snapshot
                                                    config
                                                    dir
                                                    ( J.set
                                                        "crates"
                                                        crates
                                                        ( J.set
                                                            "modules"
                                                            ( J.stringArray
                                                                (S.map M.moduleName (M.modules graph))
                                                            )
                                                            ( J.set
                                                                "executables"
                                                                ( J.stringArray
                                                                    ( M.keys
                                                                        ( J.getObject
                                                                            "executables"
                                                                            (M.packageData p)
                                                                        )
                                                                    )
                                                                )
                                                                ( J.set
                                                                    "tests"
                                                                    ( J.stringArray
                                                                        ( M.keys
                                                                            ( J.getObject
                                                                                "tests"
                                                                                (M.packageData p)
                                                                            )
                                                                        )
                                                                    )
                                                                    snapshot
                                                                )
                                                            )
                                                        )
                                                    )
                                                )
                                            else
                                              if eqString action "lock"
                                                then do
                                                  O.require (S.null rest) usage
                                                  writeDependencyLock lockPath snapshot
                                                else
                                                  if eqString action "release"
                                                    then case rest of
                                                      [destination] ->
                                                        do
                                                          settings <- configureCompiler p dir config
                                                          b <- B.create graph settings dir
                                                          B.releasePackage b destination
                                                          B.finish b
                                                          releaseFileLock lock
                                                          putStrLn ("release passed: " ++ destination)
                                                      _ -> O.fatal usage
                                                    else do
                                                      let targets =
                                                            J.getObject
                                                              ( if eqString action "test"
                                                                  then "tests"
                                                                  else "executables"
                                                              )
                                                              (M.packageData p)
                                                      selected <-
                                                        if eqString action "run"
                                                          then case rest of
                                                            name : _ -> ioReturn [name]
                                                            [] -> O.fatal usage
                                                          else selections [] rest
                                                      let names =
                                                            if S.null selected
                                                              then M.keys targets
                                                              else selected
                                                      O.require
                                                        (S.all (\name -> J.has name targets) names)
                                                        ( "unknown target; available: "
                                                            ++ S.intercalate ", " (M.keys targets)
                                                        )
                                                      O.require
                                                        ( S.not (S.null names)
                                                            || ( eqString action "build"
                                                                   && S.not (S.null (M.packageModules p))
                                                               )
                                                        )
                                                        "no targets selected"
                                                      settings <- configureCompiler p dir config
                                                      b <- B.create graph settings dir
                                                      built <-
                                                        Scheduler.execute
                                                          b
                                                          (eqString action "build")
                                                          (eqString action "build" && S.null names)
                                                          (buildRequests p action names)
                                                      if eqString action "test"
                                                        then runTests b p built names
                                                        else ioReturn ()
                                                      B.finish b
                                                      if eqString action "build"
                                                        then
                                                          S.mapM_
                                                            ( \name ->
                                                                putStrLn
                                                                  ( B.executable
                                                                      b
                                                                      (dir ++ ("/bin/" ++ name))
                                                                  )
                                                            )
                                                            names
                                                        else ioReturn ()
                                                      releaseFileLock lock
                                                      if eqString action "run"
                                                        then case rest of
                                                          name : arguments ->
                                                            do
                                                              let forwarded =
                                                                    let matchValueShared11 = arguments
                                                                     in case matchValueShared11 of
                                                                          matchValueShared12 : matchValueShared13 ->
                                                                            if MLF.Primitive.eqString
                                                                              matchValueShared12
                                                                              "--"
                                                                              then
                                                                                let tail = matchValueShared13
                                                                                 in tail
                                                                              else arguments
                                                                          _ -> arguments
                                                              code <-
                                                                O.exec
                                                                  (M.packageRoot p)
                                                                  ( B.executable
                                                                      b
                                                                      (dir ++ ("/bin/" ++ name))
                                                                      : forwarded
                                                                  )
                                                                  ""
                                                                  ""
                                                                  ""
                                                                  ( readInt
                                                                      ( J.getText
                                                                          "timeout"
                                                                          "1800"
                                                                          config
                                                                      )
                                                                  )
                                                              exitWith code
                                                          [] -> O.fatal usage
                                                        else
                                                          putStrLn
                                                            ( action
                                                                ++ ( " passed; report: "
                                                                       ++ (dir ++ "/build-report.json")
                                                                   )
                                                            )
                            else
                              if MLF.Primitive.eqString matchValueShared15 "pack"
                                then case matchValueShared16 of
                                  matchValueShared17 : matchValueShared18 ->
                                    case matchValueShared18 of
                                      matchValueShared19 : matchValueShared20 ->
                                        case matchValueShared20 of
                                          [] ->
                                            let directory = matchValueShared17
                                             in let output = matchValueShared19
                                                 in do
                                                      pins <- Distribution.pack directory output
                                                      putStrLn (J.render pins)
                                          _ ->
                                            let rest = matchValueShared16
                                             in let action = matchValueShared15
                                                 in do
                                                      O.require
                                                        ( S.elem
                                                            eqString
                                                            action
                                                            (O.words "plan lock build test run release")
                                                        )
                                                        usage
                                                      let manifest =
                                                            J.getText "manifest" "mlf-package.json" config
                                                      path <- canonicalPath manifest
                                                      let packageDir = O.parent path
                                                      let buildDir =
                                                            J.getText
                                                              "build-dir"
                                                              (packageDir ++ "/.mlf-build")
                                                              config
                                                      let building =
                                                            S.elem
                                                              eqString
                                                              action
                                                              (O.words "build test run release")
                                                      if building then O.mkdir buildDir else ioReturn ()
                                                      dir <-
                                                        if building
                                                          then canonicalPath buildDir
                                                          else ioReturn buildDir
                                                      lock <-
                                                        if building
                                                          then acquireFileLock (dir ++ "/.lock")
                                                          else ioReturn (0 - 1)
                                                      if building
                                                        then B.recoverPublications dir
                                                        else ioReturn ()
                                                      if building
                                                        then
                                                          J.write
                                                            (dir ++ "/build-report.json")
                                                            ( B.obj2
                                                                "complete"
                                                                (J.Boolean False)
                                                                "implementation"
                                                                (J.str "MLF")
                                                            )
                                                        else ioReturn ()
                                                      graph <-
                                                        M.loadWith
                                                          path
                                                          ( J.set
                                                              "cache-dir"
                                                              (Scheduler.resolverCache dir config)
                                                              config
                                                          )
                                                      snapshot <- M.snapshot graph
                                                      let p = M.rootPackage graph
                                                      let lockPath = (M.packageRoot p ++ "/mlf.lock")
                                                      if J.getBool "locked" False config
                                                        then checkDependencyLock lockPath snapshot
                                                        else ioReturn ()
                                                      if eqString action "plan"
                                                        then do
                                                          O.require (S.null rest) usage
                                                          crates <- M.cratePlan graph
                                                          putStrLn
                                                            ( renderPlan
                                                                graph
                                                                snapshot
                                                                config
                                                                dir
                                                                ( J.set
                                                                    "crates"
                                                                    crates
                                                                    ( J.set
                                                                        "modules"
                                                                        ( J.stringArray
                                                                            ( S.map
                                                                                M.moduleName
                                                                                (M.modules graph)
                                                                            )
                                                                        )
                                                                        ( J.set
                                                                            "executables"
                                                                            ( J.stringArray
                                                                                ( M.keys
                                                                                    ( J.getObject
                                                                                        "executables"
                                                                                        (M.packageData p)
                                                                                    )
                                                                                )
                                                                            )
                                                                            ( J.set
                                                                                "tests"
                                                                                ( J.stringArray
                                                                                    ( M.keys
                                                                                        ( J.getObject
                                                                                            "tests"
                                                                                            (M.packageData p)
                                                                                        )
                                                                                    )
                                                                                )
                                                                                snapshot
                                                                            )
                                                                        )
                                                                    )
                                                                )
                                                            )
                                                        else
                                                          if eqString action "lock"
                                                            then do
                                                              O.require (S.null rest) usage
                                                              writeDependencyLock lockPath snapshot
                                                            else
                                                              if eqString action "release"
                                                                then case rest of
                                                                  [destination] ->
                                                                    do
                                                                      settings <- configureCompiler p dir config
                                                                      b <- B.create graph settings dir
                                                                      B.releasePackage b destination
                                                                      B.finish b
                                                                      releaseFileLock lock
                                                                      putStrLn
                                                                        ( "release passed: "
                                                                            ++ destination
                                                                        )
                                                                  _ -> O.fatal usage
                                                                else do
                                                                  let targets =
                                                                        J.getObject
                                                                          ( if eqString action "test"
                                                                              then "tests"
                                                                              else "executables"
                                                                          )
                                                                          (M.packageData p)
                                                                  selected <-
                                                                    if eqString action "run"
                                                                      then case rest of
                                                                        name : _ ->
                                                                          ioReturn [name]
                                                                        [] -> O.fatal usage
                                                                      else selections [] rest
                                                                  let names =
                                                                        if S.null selected
                                                                          then M.keys targets
                                                                          else selected
                                                                  O.require
                                                                    ( S.all
                                                                        (\name -> J.has name targets)
                                                                        names
                                                                    )
                                                                    ( "unknown target; available: "
                                                                        ++ S.intercalate
                                                                          ", "
                                                                          (M.keys targets)
                                                                    )
                                                                  O.require
                                                                    ( S.not (S.null names)
                                                                        || ( eqString action "build"
                                                                               && S.not
                                                                                 (S.null (M.packageModules p))
                                                                           )
                                                                    )
                                                                    "no targets selected"
                                                                  settings <- configureCompiler p dir config
                                                                  b <- B.create graph settings dir
                                                                  built <-
                                                                    Scheduler.execute
                                                                      b
                                                                      (eqString action "build")
                                                                      ( eqString action "build"
                                                                          && S.null names
                                                                      )
                                                                      (buildRequests p action names)
                                                                  if eqString action "test"
                                                                    then runTests b p built names
                                                                    else ioReturn ()
                                                                  B.finish b
                                                                  if eqString action "build"
                                                                    then
                                                                      S.mapM_
                                                                        ( \name ->
                                                                            putStrLn
                                                                              ( B.executable
                                                                                  b
                                                                                  ( dir
                                                                                      ++ ("/bin/" ++ name)
                                                                                  )
                                                                              )
                                                                        )
                                                                        names
                                                                    else ioReturn ()
                                                                  releaseFileLock lock
                                                                  if eqString action "run"
                                                                    then case rest of
                                                                      name : arguments ->
                                                                        do
                                                                          let forwarded =
                                                                                let matchValueShared11 =
                                                                                      arguments
                                                                                 in case matchValueShared11 of
                                                                                      matchValueShared12 : matchValueShared13 ->
                                                                                        if MLF.Primitive.eqString
                                                                                          matchValueShared12
                                                                                          "--"
                                                                                          then
                                                                                            let tail =
                                                                                                  matchValueShared13
                                                                                             in tail
                                                                                          else arguments
                                                                                      _ -> arguments
                                                                          code <-
                                                                            O.exec
                                                                              (M.packageRoot p)
                                                                              ( B.executable
                                                                                  b
                                                                                  ( dir
                                                                                      ++ ( "/bin/"
                                                                                             ++ name
                                                                                         )
                                                                                  )
                                                                                  : forwarded
                                                                              )
                                                                              ""
                                                                              ""
                                                                              ""
                                                                              ( readInt
                                                                                  ( J.getText
                                                                                      "timeout"
                                                                                      "1800"
                                                                                      config
                                                                                  )
                                                                              )
                                                                          exitWith code
                                                                      [] -> O.fatal usage
                                                                    else
                                                                      putStrLn
                                                                        ( action
                                                                            ++ ( " passed; report: "
                                                                                   ++ ( dir
                                                                                          ++ "/build-report.json"
                                                                                      )
                                                                               )
                                                                        )
                                      _ ->
                                        let rest = matchValueShared16
                                         in let action = matchValueShared15
                                             in do
                                                  O.require
                                                    ( S.elem
                                                        eqString
                                                        action
                                                        (O.words "plan lock build test run release")
                                                    )
                                                    usage
                                                  let manifest = J.getText "manifest" "mlf-package.json" config
                                                  path <- canonicalPath manifest
                                                  let packageDir = O.parent path
                                                  let buildDir =
                                                        J.getText
                                                          "build-dir"
                                                          (packageDir ++ "/.mlf-build")
                                                          config
                                                  let building =
                                                        S.elem
                                                          eqString
                                                          action
                                                          (O.words "build test run release")
                                                  if building then O.mkdir buildDir else ioReturn ()
                                                  dir <-
                                                    if building
                                                      then canonicalPath buildDir
                                                      else ioReturn buildDir
                                                  lock <-
                                                    if building
                                                      then acquireFileLock (dir ++ "/.lock")
                                                      else ioReturn (0 - 1)
                                                  if building
                                                    then B.recoverPublications dir
                                                    else ioReturn ()
                                                  if building
                                                    then
                                                      J.write
                                                        (dir ++ "/build-report.json")
                                                        ( B.obj2
                                                            "complete"
                                                            (J.Boolean False)
                                                            "implementation"
                                                            (J.str "MLF")
                                                        )
                                                    else ioReturn ()
                                                  graph <-
                                                    M.loadWith
                                                      path
                                                      ( J.set
                                                          "cache-dir"
                                                          (Scheduler.resolverCache dir config)
                                                          config
                                                      )
                                                  snapshot <- M.snapshot graph
                                                  let p = M.rootPackage graph
                                                  let lockPath = (M.packageRoot p ++ "/mlf.lock")
                                                  if J.getBool "locked" False config
                                                    then checkDependencyLock lockPath snapshot
                                                    else ioReturn ()
                                                  if eqString action "plan"
                                                    then do
                                                      O.require (S.null rest) usage
                                                      crates <- M.cratePlan graph
                                                      putStrLn
                                                        ( renderPlan
                                                            graph
                                                            snapshot
                                                            config
                                                            dir
                                                            ( J.set
                                                                "crates"
                                                                crates
                                                                ( J.set
                                                                    "modules"
                                                                    ( J.stringArray
                                                                        ( S.map
                                                                            M.moduleName
                                                                            (M.modules graph)
                                                                        )
                                                                    )
                                                                    ( J.set
                                                                        "executables"
                                                                        ( J.stringArray
                                                                            ( M.keys
                                                                                ( J.getObject
                                                                                    "executables"
                                                                                    (M.packageData p)
                                                                                )
                                                                            )
                                                                        )
                                                                        ( J.set
                                                                            "tests"
                                                                            ( J.stringArray
                                                                                ( M.keys
                                                                                    ( J.getObject
                                                                                        "tests"
                                                                                        (M.packageData p)
                                                                                    )
                                                                                )
                                                                            )
                                                                            snapshot
                                                                        )
                                                                    )
                                                                )
                                                            )
                                                        )
                                                    else
                                                      if eqString action "lock"
                                                        then do
                                                          O.require (S.null rest) usage
                                                          writeDependencyLock lockPath snapshot
                                                        else
                                                          if eqString action "release"
                                                            then case rest of
                                                              [destination] ->
                                                                do
                                                                  settings <- configureCompiler p dir config
                                                                  b <- B.create graph settings dir
                                                                  B.releasePackage b destination
                                                                  B.finish b
                                                                  releaseFileLock lock
                                                                  putStrLn
                                                                    ("release passed: " ++ destination)
                                                              _ -> O.fatal usage
                                                            else do
                                                              let targets =
                                                                    J.getObject
                                                                      ( if eqString action "test"
                                                                          then "tests"
                                                                          else "executables"
                                                                      )
                                                                      (M.packageData p)
                                                              selected <-
                                                                if eqString action "run"
                                                                  then case rest of
                                                                    name : _ ->
                                                                      ioReturn [name]
                                                                    [] -> O.fatal usage
                                                                  else selections [] rest
                                                              let names =
                                                                    if S.null selected
                                                                      then M.keys targets
                                                                      else selected
                                                              O.require
                                                                ( S.all
                                                                    (\name -> J.has name targets)
                                                                    names
                                                                )
                                                                ( "unknown target; available: "
                                                                    ++ S.intercalate ", " (M.keys targets)
                                                                )
                                                              O.require
                                                                ( S.not (S.null names)
                                                                    || ( eqString action "build"
                                                                           && S.not (S.null (M.packageModules p))
                                                                       )
                                                                )
                                                                "no targets selected"
                                                              settings <- configureCompiler p dir config
                                                              b <- B.create graph settings dir
                                                              built <-
                                                                Scheduler.execute
                                                                  b
                                                                  (eqString action "build")
                                                                  ( eqString action "build"
                                                                      && S.null names
                                                                  )
                                                                  (buildRequests p action names)
                                                              if eqString action "test"
                                                                then runTests b p built names
                                                                else ioReturn ()
                                                              B.finish b
                                                              if eqString action "build"
                                                                then
                                                                  S.mapM_
                                                                    ( \name ->
                                                                        putStrLn
                                                                          ( B.executable
                                                                              b
                                                                              ( dir
                                                                                  ++ ("/bin/" ++ name)
                                                                              )
                                                                          )
                                                                    )
                                                                    names
                                                                else ioReturn ()
                                                              releaseFileLock lock
                                                              if eqString action "run"
                                                                then case rest of
                                                                  name : arguments ->
                                                                    do
                                                                      let forwarded =
                                                                            let matchValueShared11 =
                                                                                  arguments
                                                                             in case matchValueShared11 of
                                                                                  matchValueShared12 : matchValueShared13 ->
                                                                                    if MLF.Primitive.eqString
                                                                                      matchValueShared12
                                                                                      "--"
                                                                                      then
                                                                                        let tail =
                                                                                              matchValueShared13
                                                                                         in tail
                                                                                      else arguments
                                                                                  _ -> arguments
                                                                      code <-
                                                                        O.exec
                                                                          (M.packageRoot p)
                                                                          ( B.executable
                                                                              b
                                                                              ( dir
                                                                                  ++ ("/bin/" ++ name)
                                                                              )
                                                                              : forwarded
                                                                          )
                                                                          ""
                                                                          ""
                                                                          ""
                                                                          ( readInt
                                                                              ( J.getText
                                                                                  "timeout"
                                                                                  "1800"
                                                                                  config
                                                                              )
                                                                          )
                                                                      exitWith code
                                                                  [] -> O.fatal usage
                                                                else
                                                                  putStrLn
                                                                    ( action
                                                                        ++ ( " passed; report: "
                                                                               ++ (dir ++ "/build-report.json")
                                                                           )
                                                                    )
                                  _ ->
                                    let rest = matchValueShared16
                                     in let action = matchValueShared15
                                         in do
                                              O.require
                                                ( S.elem
                                                    eqString
                                                    action
                                                    (O.words "plan lock build test run release")
                                                )
                                                usage
                                              let manifest = J.getText "manifest" "mlf-package.json" config
                                              path <- canonicalPath manifest
                                              let packageDir = O.parent path
                                              let buildDir =
                                                    J.getText "build-dir" (packageDir ++ "/.mlf-build") config
                                              let building =
                                                    S.elem eqString action (O.words "build test run release")
                                              if building then O.mkdir buildDir else ioReturn ()
                                              dir <-
                                                if building
                                                  then canonicalPath buildDir
                                                  else ioReturn buildDir
                                              lock <-
                                                if building
                                                  then acquireFileLock (dir ++ "/.lock")
                                                  else ioReturn (0 - 1)
                                              if building then B.recoverPublications dir else ioReturn ()
                                              if building
                                                then
                                                  J.write
                                                    (dir ++ "/build-report.json")
                                                    ( B.obj2
                                                        "complete"
                                                        (J.Boolean False)
                                                        "implementation"
                                                        (J.str "MLF")
                                                    )
                                                else ioReturn ()
                                              graph <-
                                                M.loadWith
                                                  path
                                                  ( J.set
                                                      "cache-dir"
                                                      (Scheduler.resolverCache dir config)
                                                      config
                                                  )
                                              snapshot <- M.snapshot graph
                                              let p = M.rootPackage graph
                                              let lockPath = (M.packageRoot p ++ "/mlf.lock")
                                              if J.getBool "locked" False config
                                                then checkDependencyLock lockPath snapshot
                                                else ioReturn ()
                                              if eqString action "plan"
                                                then do
                                                  O.require (S.null rest) usage
                                                  crates <- M.cratePlan graph
                                                  putStrLn
                                                    ( renderPlan
                                                        graph
                                                        snapshot
                                                        config
                                                        dir
                                                        ( J.set
                                                            "crates"
                                                            crates
                                                            ( J.set
                                                                "modules"
                                                                ( J.stringArray
                                                                    (S.map M.moduleName (M.modules graph))
                                                                )
                                                                ( J.set
                                                                    "executables"
                                                                    ( J.stringArray
                                                                        ( M.keys
                                                                            ( J.getObject
                                                                                "executables"
                                                                                (M.packageData p)
                                                                            )
                                                                        )
                                                                    )
                                                                    ( J.set
                                                                        "tests"
                                                                        ( J.stringArray
                                                                            ( M.keys
                                                                                ( J.getObject
                                                                                    "tests"
                                                                                    (M.packageData p)
                                                                                )
                                                                            )
                                                                        )
                                                                        snapshot
                                                                    )
                                                                )
                                                            )
                                                        )
                                                    )
                                                else
                                                  if eqString action "lock"
                                                    then do
                                                      O.require (S.null rest) usage
                                                      writeDependencyLock lockPath snapshot
                                                    else
                                                      if eqString action "release"
                                                        then case rest of
                                                          [destination] ->
                                                            do
                                                              settings <- configureCompiler p dir config
                                                              b <- B.create graph settings dir
                                                              B.releasePackage b destination
                                                              B.finish b
                                                              releaseFileLock lock
                                                              putStrLn
                                                                ("release passed: " ++ destination)
                                                          _ -> O.fatal usage
                                                        else do
                                                          let targets =
                                                                J.getObject
                                                                  ( if eqString action "test"
                                                                      then "tests"
                                                                      else "executables"
                                                                  )
                                                                  (M.packageData p)
                                                          selected <-
                                                            if eqString action "run"
                                                              then case rest of
                                                                name : _ ->
                                                                  ioReturn [name]
                                                                [] -> O.fatal usage
                                                              else selections [] rest
                                                          let names =
                                                                if S.null selected
                                                                  then M.keys targets
                                                                  else selected
                                                          O.require
                                                            (S.all (\name -> J.has name targets) names)
                                                            ( "unknown target; available: "
                                                                ++ S.intercalate ", " (M.keys targets)
                                                            )
                                                          O.require
                                                            ( S.not (S.null names)
                                                                || ( eqString action "build"
                                                                       && S.not (S.null (M.packageModules p))
                                                                   )
                                                            )
                                                            "no targets selected"
                                                          settings <- configureCompiler p dir config
                                                          b <- B.create graph settings dir
                                                          built <-
                                                            Scheduler.execute
                                                              b
                                                              (eqString action "build")
                                                              (eqString action "build" && S.null names)
                                                              (buildRequests p action names)
                                                          if eqString action "test"
                                                            then runTests b p built names
                                                            else ioReturn ()
                                                          B.finish b
                                                          if eqString action "build"
                                                            then
                                                              S.mapM_
                                                                ( \name ->
                                                                    putStrLn
                                                                      ( B.executable
                                                                          b
                                                                          (dir ++ ("/bin/" ++ name))
                                                                      )
                                                                )
                                                                names
                                                            else ioReturn ()
                                                          releaseFileLock lock
                                                          if eqString action "run"
                                                            then case rest of
                                                              name : arguments ->
                                                                do
                                                                  let forwarded =
                                                                        let matchValueShared11 =
                                                                              arguments
                                                                         in case matchValueShared11 of
                                                                              matchValueShared12 : matchValueShared13 ->
                                                                                if MLF.Primitive.eqString
                                                                                  matchValueShared12
                                                                                  "--"
                                                                                  then
                                                                                    let tail =
                                                                                          matchValueShared13
                                                                                     in tail
                                                                                  else arguments
                                                                              _ -> arguments
                                                                  code <-
                                                                    O.exec
                                                                      (M.packageRoot p)
                                                                      ( B.executable
                                                                          b
                                                                          ( dir
                                                                              ++ ("/bin/" ++ name)
                                                                          )
                                                                          : forwarded
                                                                      )
                                                                      ""
                                                                      ""
                                                                      ""
                                                                      ( readInt
                                                                          ( J.getText
                                                                              "timeout"
                                                                              "1800"
                                                                              config
                                                                          )
                                                                      )
                                                                  exitWith code
                                                              [] -> O.fatal usage
                                                            else
                                                              putStrLn
                                                                ( action
                                                                    ++ ( " passed; report: "
                                                                           ++ (dir ++ "/build-report.json")
                                                                       )
                                                                )
                                else
                                  let rest = matchValueShared16
                                   in let action = matchValueShared15
                                       in do
                                            O.require
                                              ( S.elem
                                                  eqString
                                                  action
                                                  (O.words "plan lock build test run release")
                                              )
                                              usage
                                            let manifest = J.getText "manifest" "mlf-package.json" config
                                            path <- canonicalPath manifest
                                            let packageDir = O.parent path
                                            let buildDir =
                                                  J.getText "build-dir" (packageDir ++ "/.mlf-build") config
                                            let building =
                                                  S.elem eqString action (O.words "build test run release")
                                            if building then O.mkdir buildDir else ioReturn ()
                                            dir <-
                                              if building then canonicalPath buildDir else ioReturn buildDir
                                            lock <-
                                              if building
                                                then acquireFileLock (dir ++ "/.lock")
                                                else ioReturn (0 - 1)
                                            if building then B.recoverPublications dir else ioReturn ()
                                            if building
                                              then
                                                J.write
                                                  (dir ++ "/build-report.json")
                                                  ( B.obj2
                                                      "complete"
                                                      (J.Boolean False)
                                                      "implementation"
                                                      (J.str "MLF")
                                                  )
                                              else ioReturn ()
                                            graph <-
                                              M.loadWith
                                                path
                                                ( J.set
                                                    "cache-dir"
                                                    (Scheduler.resolverCache dir config)
                                                    config
                                                )
                                            snapshot <- M.snapshot graph
                                            let p = M.rootPackage graph
                                            let lockPath = (M.packageRoot p ++ "/mlf.lock")
                                            if J.getBool "locked" False config
                                              then checkDependencyLock lockPath snapshot
                                              else ioReturn ()
                                            if eqString action "plan"
                                              then do
                                                O.require (S.null rest) usage
                                                crates <- M.cratePlan graph
                                                putStrLn
                                                  ( renderPlan
                                                      graph
                                                      snapshot
                                                      config
                                                      dir
                                                      ( J.set
                                                          "crates"
                                                          crates
                                                          ( J.set
                                                              "modules"
                                                              ( J.stringArray
                                                                  (S.map M.moduleName (M.modules graph))
                                                              )
                                                              ( J.set
                                                                  "executables"
                                                                  ( J.stringArray
                                                                      ( M.keys
                                                                          ( J.getObject
                                                                              "executables"
                                                                              (M.packageData p)
                                                                          )
                                                                      )
                                                                  )
                                                                  ( J.set
                                                                      "tests"
                                                                      ( J.stringArray
                                                                          ( M.keys
                                                                              ( J.getObject
                                                                                  "tests"
                                                                                  (M.packageData p)
                                                                              )
                                                                          )
                                                                      )
                                                                      snapshot
                                                                  )
                                                              )
                                                          )
                                                      )
                                                  )
                                              else
                                                if eqString action "lock"
                                                  then do
                                                    O.require (S.null rest) usage
                                                    writeDependencyLock lockPath snapshot
                                                  else
                                                    if eqString action "release"
                                                      then case rest of
                                                        [destination] ->
                                                          do
                                                            settings <- configureCompiler p dir config
                                                            b <- B.create graph settings dir
                                                            B.releasePackage b destination
                                                            B.finish b
                                                            releaseFileLock lock
                                                            putStrLn ("release passed: " ++ destination)
                                                        _ -> O.fatal usage
                                                      else do
                                                        let targets =
                                                              J.getObject
                                                                ( if eqString action "test"
                                                                    then "tests"
                                                                    else "executables"
                                                                )
                                                                (M.packageData p)
                                                        selected <-
                                                          if eqString action "run"
                                                            then case rest of
                                                              name : _ -> ioReturn [name]
                                                              [] -> O.fatal usage
                                                            else selections [] rest
                                                        let names =
                                                              if S.null selected
                                                                then M.keys targets
                                                                else selected
                                                        O.require
                                                          (S.all (\name -> J.has name targets) names)
                                                          ( "unknown target; available: "
                                                              ++ S.intercalate ", " (M.keys targets)
                                                          )
                                                        O.require
                                                          ( S.not (S.null names)
                                                              || ( eqString action "build"
                                                                     && S.not (S.null (M.packageModules p))
                                                                 )
                                                          )
                                                          "no targets selected"
                                                        settings <- configureCompiler p dir config
                                                        b <- B.create graph settings dir
                                                        built <-
                                                          Scheduler.execute
                                                            b
                                                            (eqString action "build")
                                                            (eqString action "build" && S.null names)
                                                            (buildRequests p action names)
                                                        if eqString action "test"
                                                          then runTests b p built names
                                                          else ioReturn ()
                                                        B.finish b
                                                        if eqString action "build"
                                                          then
                                                            S.mapM_
                                                              ( \name ->
                                                                  putStrLn
                                                                    ( B.executable
                                                                        b
                                                                        (dir ++ ("/bin/" ++ name))
                                                                    )
                                                              )
                                                              names
                                                          else ioReturn ()
                                                        releaseFileLock lock
                                                        if eqString action "run"
                                                          then case rest of
                                                            name : arguments ->
                                                              do
                                                                let forwarded =
                                                                      let matchValueShared11 = arguments
                                                                       in case matchValueShared11 of
                                                                            matchValueShared12 : matchValueShared13 ->
                                                                              if MLF.Primitive.eqString
                                                                                matchValueShared12
                                                                                "--"
                                                                                then
                                                                                  let tail =
                                                                                        matchValueShared13
                                                                                   in tail
                                                                                else arguments
                                                                            _ -> arguments
                                                                code <-
                                                                  O.exec
                                                                    (M.packageRoot p)
                                                                    ( B.executable
                                                                        b
                                                                        (dir ++ ("/bin/" ++ name))
                                                                        : forwarded
                                                                    )
                                                                    ""
                                                                    ""
                                                                    ""
                                                                    ( readInt
                                                                        ( J.getText
                                                                            "timeout"
                                                                            "1800"
                                                                            config
                                                                        )
                                                                    )
                                                                exitWith code
                                                            [] -> O.fatal usage
                                                          else
                                                            putStrLn
                                                              ( action
                                                                  ++ ( " passed; report: "
                                                                         ++ (dir ++ "/build-report.json")
                                                                     )
                                                              )
                    [] -> O.fatal usage
