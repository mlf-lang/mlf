-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Package.Scheduler where

import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.BinaryCodec as Bytes
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.Dependency as D
import qualified Bootstrap.Host as Host
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as Map
import qualified Bootstrap.Set as Set
import qualified Bootstrap.Std as S
import Bootstrap.Types
import MLF.Primitive
import qualified Package.Build as B
import qualified Package.DependencyMode as Mode
import qualified Package.Json as J
import qualified Package.Manifest as M
import qualified Package.OS as O

-- The coordinator resolves one graph. Workers deserialize it and execute one
-- action; they never acquire the build-directory lock or call ordinary build.
moduleJson = B.moduleJson

moduleFrom value =
  M.Module
    (J.getText "name" "" value)
    (J.getText "owner" "" value)
    (J.getText "source" "" value)
    (J.getStrings "imports" value)

packageJson p =
  B.info
    [("path", J.str (M.packagePath p)), ("data", M.packageData p), ("modules", J.Array (S.map moduleJson (M.packageModules p)))]

packageFrom value =
  M.Package
    (J.getText "path" "" value)
    (J.get "data" value)
    (S.map moduleFrom (J.values (J.get "modules" value)))

graphJson graph =
  B.info
    [("root", J.str (M.packageName (M.rootPackage graph))), ("packages", J.Array (S.map packageJson (M.packages graph))), ("modules", J.Array (S.map moduleJson (M.modules graph)))]

graphFrom value =
  let ps = S.map packageFrom (J.values (J.get "packages" value))
   in M.buildPackageGraph
        (J.getText "root" "" value)
        ps
        (S.map moduleFrom (J.values (J.get "modules" value)))

strategyKeys :: [String]
strategyKeys = ["crate-layout", "schedule", "link-mode"]

strategyFlag flag = S.elem eqString flag ["--crate-layout", "--schedule", "--link-mode"]

hasStrategy config = S.any (\key -> J.has key config) strategyKeys

-- Keep only options which select compilation inputs or strategy. A consumer
-- chooses its own private work directory and publication destination.
resolverCache dir config = J.getOr "cache-dir" (J.str (dir ++ "/cache")) config

resolvedPlan graph snapshot config sourceCache =
  J.object
    [ ("format", J.str "mlf-build-plan-v1"),
      ("resolver-cache", sourceCache),
      ("graph", graphJson graph),
      ("snapshot", snapshot),
      ( "options",
        J.object
          ( S.filter
              ( \row ->
                  S.not (eqString (S.fst row) "compiler" && J.equal (S.snd row) (J.str ""))
                    && S.elem eqString (S.fst row) (S.append strategyKeys (O.words "cache-dir compiler clang ncg backend backend-crates pkg-config runtime runtime-libs timeout pgo-generate pgo-target pgo-use offline locked"))
              )
              (J.items config)
          )
      )
    ]

strategyArguments config =
  S.concatMap
    ( \key ->
        if J.has key config then ["--" ++ key, J.getText key "" config] else []
    )
    strategyKeys

buildSchedule :: J.Json -> String
buildSchedule config = J.getText "schedule" "split" config

effectiveStrategy b selected =
  let config = B.config b
      pkg = M.rootPackage (B.graph b)
      name = J.getText "name" "" selected
      useNative = B.supportsNativeCrates b && S.null (J.items (B.pgoForTarget b pkg name))
      strategy =
        J.object
          [ ("crate-layout", J.getOr "crate-layout" (J.str "multi") config),
            ("schedule", J.str (buildSchedule config)),
            ("link-mode", J.getOr "link-mode" (J.str (if useNative then "native" else "ir")) config)
          ]
   in strategy

planJob b helper selected =
  let strategy = effectiveStrategy b selected
      action = J.set "strategy" strategy
        (J.set "selection" selected (job "build-plan" ("assemble-" ++ requestKey selected) []))
   in if B.installedMode strategy then J.set "helper" helper action else action

-- The caller supplies a plan, never a receipt path. Both entry points
-- derive a key from the current graph, actual tool identities and complete
-- effective request. Only the compiler can originate the in-memory proof.
moduleReceipt b plan strategy name target = do
  let profile = B.pgoForTarget b (M.rootPackage (B.graph b)) name
      eligible = B.installedMode strategy && J.equal (J.get "crate-layout" strategy) (J.str "multi")
        && B.supportsNativeCrates b && S.null (J.items profile)
  location <- if eligible then B.targetStore b else ioReturn Nothing
  case location of
    Nothing -> ioReturn Nothing
    Just root -> do
      let tools = B.tools b
          compilerTools = J.set "manager" (J.get "compiler" tools) tools
          inputs = B.info [("plan",plan),("strategy",strategy),("name",J.str name),("target",target),
            ("cache",J.str (B.cacheDirectory b)),("tools",compilerTools)]
      -- A direct compiler plan can publish the runner alongside mlfpkg.
      -- Manager plans also bind the actual scheduler helper in the job.
      request <- if eqString name "mlfpkg" && eqString (M.packageName (M.rootPackage (B.graph b))) "mlf-compiler"
        then do
          helper <- runner b
          ioReturn (J.set "installed-helper" helper inputs)
        else ioReturn inputs
      receipt <- B.targetReceipt b root request
      ioReturn (Just receipt)

restoreModuleTarget b checkInputs offered = case offered of
  Nothing -> ioReturn Nothing
  Just receipt -> B.optionalCheck (do
    doc <- B.readTargetReceipt receipt
    let report = J.get "report" doc
        result = J.get "result" doc
    headers <- B.targetHeaders b
    O.require (J.equal (J.get "runtime_header_bindings" report)
        (J.Array [J.object [("bindings",headers)]])) "changed runtime headers"
    checkInputs report
    B.verifyTargetProducts b (J.get "inventory" doc) result
    ioReturn (result,report))

runPlanJob b selected = do
  let work = B.directory b
      plan = work ++ "/build-plan.json"
      resultPath = work ++ "/compiler-report.json"
      output = B.executable b (work ++ "/program")
      strategy = J.get "strategy" selected
      name = J.getText "name" "" (J.get "selection" selected)
      config = B.config b
      -- Workers execute from their private directory. Preserve the paths
      -- the parent resolved even when the user selected relative tools.
      path key = J.getText "path" "" (J.get key (B.tools b))
      settings = if J.has "ncg" (B.tools b) then J.set "ncg" (J.str (path "ncg")) baseSettings else baseSettings
      baseSettings =
        J.set
          "compiler"
          (J.str (path "compiler"))
          ( J.set
              "clang"
              (J.str (path "clang"))
              ( J.set
                  "pkg-config"
                  (J.str (path "pkg-config"))
                  (J.set "runtime" (J.get "runtime-path" (B.tools b)) config)
              )
          )
      original = resolvedPlan (B.graph b) (B.initial b) settings (J.str (B.cacheDirectory b))
  prepared <- if B.installedMode strategy
    then do
      -- The outer manager is not the executable running emlf build. Bind
      -- its identity in addition to the tools the compiler verifies itself.
      salt <- B.fingerprint b (B.info [("manager",J.get "manager" (B.tools b)),("job",selected),
        ("jobs",J.get "jobs" config)])
      ioReturn (J.set "installed-caller" (J.str salt) original)
    else ioReturn original
  J.write plan prepared
  receipt <- moduleReceipt b prepared strategy name (J.get "target" (J.get "selection" selected))
  -- The manager also verifies all scheduled jobs together at publication.
  restored <- restoreModuleTarget b (\_ -> ioReturn ()) receipt
  case restored of
    Just (result,saved) -> do
      report <- if B.directBackend config then B.codegenReport saved else ioReturn saved
      mergeReport b (J.set "id" (J.str name) selected) report
      ioReturn result
    Nothing -> do
      ignored <-
        B.capture
          b
          work
          ( S.append
              [ B.compiler b,
                "build",
                "--plan",
                plan,
                "--target",
                name,
                "--build-dir",
                work ++ "/compiler",
                "--cache-dir",
                B.cacheDirectory b,
                "--build-report",
                resultPath,
                "-o",
                output
              ]
              (strategyArguments strategy)
          )
          ""
          ""
      report <- J.read resultPath
      let result = J.get "result" report
      O.require
        ( J.getBool "complete" False report
            && J.equal (J.get "strategy" report) strategy
            && eqString (J.getText "target" "" report) name
            && eqString (J.getText "output" "" report) output
        )
        "compiler build report does not match the requested target and strategy"
      artifact <- checkedArtifact name result
      O.require
        (eqString artifact (B.cacheDirectory b ++ "/" ++ J.getText "key" "" result))
        "compiler plan returned an artifact outside the selected cache"
      actual <- fileDigest output
      O.require
        (J.equal (J.get (O.base output) (J.get "files" result)) (J.str actual))
        "compiler output differs from its target artifact"
      mergeReport b (J.set "id" (J.str name) selected) report
      ioReturn result

request name target publish =
  B.info
    [("name", J.str name), ("target", target), ("publish", J.Boolean publish)]

requestKey selected =
  ((if J.getBool "publish" False selected then "e-" else "t-") ++ J.getText "name" "" selected)

jobId job = J.getText "id" "" job

job kind identity deps =
  B.info
    [("id", J.str identity), ("kind", J.str kind), ("dependencies", J.stringArray deps)]

addJob jobs next =
  case S.find (\row -> eqString (jobId row) (jobId next)) jobs of
    Nothing -> S.snoc jobs next
    Just previous ->
      if J.equal previous next then jobs else panic ("conflicting build variant: " ++ jobId next)

neededPackages :: M.PackageGraph -> [String] -> [M.Package]
neededPackages graph names =
  let pkgs = M.packageGraph graph
      roots = S.map (M.packageId graph) names
      reached = IS.fromList (S.map V.toInt (D.finishOrder (D.graphRows pkgs) roots))
   in S.map
        (M.packageAt graph)
        (S.filter (\i -> IS.member (V.toInt i) reached) (V.indices (D.graphNodes pkgs)))

libraryJobs graph p target =
  let own = if S.null (M.packageModules p) then [] else [M.packageName p]
   in let needed = neededPackages graph (S.append (M.targetDependencyNames p target) own)
       in let noPrelude = J.getBool "no-prelude" False target
           in S.map
                ( \q ->
                    let deps = B.libraryDependencyIds graph q noPrelude
                     in J.set
                          "package"
                          (J.str (M.packageName q))
                          (J.set "no-prelude" (J.Boolean noPrelude) (job "library" (B.libraryJobId q noPrelude) deps))
                )
                (S.filter (\q -> S.not (S.null (M.packageModules q))) needed)

-- Retain each producer's resolved request order and actual publication pins.
-- The compiler never chooses dependencies by inspecting a candidate header.
checkModules :: B.Builder -> [J.Json] -> IO ()
checkModules b = checkModulesUsing b (B.moduleBuiltin b)

checkModulesUsing :: B.Builder -> IO B.ModuleBuiltin -> [J.Json] -> IO ()
checkModulesUsing b install requests = do
  _ <- checkModuleGraph b False True install requests (\_ _ -> ioReturn ()) (\_ _ _ -> ioReturn ())
  ioReturn ()

buildModuleTarget = buildModuleTargetUsing False

buildModuleTargetUsing managed b builtin name target = do
  let root = M.rootPackage (B.graph b)
      finish _ providers = B.moduleProgramUsing managed b root name target providers
  results <- B.withBufferedReport b (B.withScheduleCache b
    (checkModulesWith b builtin [request name target True] (B.moduleLibrary b) finish))
  case results of
    [result] -> ioReturn result
    _ -> O.fatal "expected one installed program"

checkModulesWith :: forall a r. B.Builder -> IO B.ModuleBuiltin -> [J.Json] ->
  ([(String,a)] -> B.ModuleResult -> IO a) -> (J.Json -> [(String,a)] -> B.ModuleResult -> IO r) -> IO [r]
checkModulesWith b install requests library targetDone = do
  (_,results) <- checkModuleGraph b True False install requests library targetDone
  ioReturn results

-- Use exactly the producers selected for a source library check, including
-- the implicit builtin. Do not reconstruct their edges from the product.
releaseModules b destination = do
  let pkg = M.rootPackage (B.graph b)
  O.require (S.not (S.null (M.packageModules pkg))) "release requires a package library"
  builtin <- B.moduleBuiltin b
  (done,_) <- checkModuleGraph b True False (ioReturn builtin) [] (\_ _ -> ioReturn ()) (\_ _ _ -> ioReturn ())
  case S.lookup eqString (B.libraryJobId pkg False) done of
    Nothing -> O.fatal "missing checked release library"
    Just result -> B.releaseCheckedModules b builtin destination result

checkModuleGraph :: forall a r. B.Builder -> Bool -> Bool -> IO B.ModuleBuiltin -> [J.Json] ->
  ([(String,a)] -> B.ModuleResult -> IO a) -> (J.Json -> [(String,a)] -> B.ModuleResult -> IO r) ->
  IO ([(String,B.ModuleResult)],[r])
checkModuleGraph b allowReleases allowCanonicalLibraryScope install requests library targetDone = do
  let graph = B.graph b
      p = M.rootPackage graph
      libraries = case requests of
        [] -> libraryJobs graph p J.empty
        _ -> S.concatMap (\r -> libraryJobs graph p (J.get "target" r)) requests
      jobs = S.foldl addJob [] libraries
      lookupResult done key = case S.lookup eqString key done of
        Nothing -> O.fatal ("missing module prerequisite: " ++ key)
        Just result -> ioReturn result
  -- A source-only check constrains just the selected dependency closure.
  O.require (allowReleases || S.not (S.any (\row -> M.isRelease (jobPackage graph row)) jobs))
    "module checks require source dependencies"
  builtin <- install
  let provide providers result@(B.ModuleResult dir _ _) =
        case S.lookup eqString dir providers of
          Just _ -> ioReturn providers
          Nothing -> do
            provider <- library providers result
            ioReturn ((dir,provider) : providers)
      runLibraries done providers remaining = case remaining of
        [] -> ioReturn (done,providers)
        row : rest -> do
          let q = jobPackage graph row
          deps <- S.mapM (lookupResult done) (J.getStrings "dependencies" row)
          let noPrelude = J.getBool "no-prelude" False row
          (result,units) <- if M.isRelease q
            then B.releasedModules b builtin q noPrelude
            else do
              source <- B.checkModuleCrateWithScope allowCanonicalLibraryScope b builtin q Nothing "library" "" (M.packageModules q) deps noPrelude
              ioReturn (source,[source])
          next <- S.foldM provide providers units
          runLibraries ((jobId row,result) : done) next rest
      runTarget (done,providers) selected = do
        let target = J.get "target" selected
            noPrelude = J.getBool "no-prelude" False target
        deps <- S.mapM (lookupResult done) (targetLibraryIds graph p target noPrelude)
        (entry,modules) <- M.targetCrateModules graph p target
        result <- B.checkModuleCrate b builtin p (Just target) ("target-" ++ requestKey selected) entry modules deps noPrelude
        targetDone selected providers result
  checked <- runLibraries [] [] jobs
  results <- S.mapM (runTarget checked) requests
  ioReturn (S.fst checked,results)

targetLibraryIds = B.moduleDependencies

planTarget b jobs selected =
  do
    let graph = B.graph b
    let p = M.rootPackage graph
    let name = J.getText "name" "" selected
    let label = requestKey selected
    let target = J.get "target" selected
    let noPrelude = J.getBool "no-prelude" False target
    let deps = targetLibraryIds graph p target noPrelude
    boundValueShared1 <- M.targetCrateModules graph p target
    case boundValueShared1 of
      (entry, modules) ->
        do
          let profile = B.pgoForTarget b p name
          profileKey <- B.fingerprint b profile
          let runtimeId = ("runtime-" ++ profileKey)
          let compileId = ("target-" ++ label)
          let emitId = ("emit-" ++ label)
          let objectId = ("object-" ++ label)
          let linkId = ("link-" ++ label)
          let assemblyId = ("assemble-" ++ label)
          let runtime = J.set "profile" profile (job "runtime" runtimeId [])
          let compilation =
                J.set
                  "profile"
                  profile
                  ( J.set
                      "codegen-identity"
                      (J.str (M.crateIdentity p ("target-" ++ label)))
                      ( J.set
                          "name"
                          (J.str name)
                          ( J.set
                              "entry"
                              (J.str entry)
                              ( J.set
                                  "modules"
                                  (J.Array (S.map moduleJson modules))
                                  (J.set "no-prelude" (J.Boolean noPrelude) (job "target" compileId deps))
                              )
                          )
                      )
                  )
          let emission =
                J.set
                  "profile"
                  profile
                  ( J.set
                      "crate"
                      (J.str compileId)
                      ( J.set
                          "identity"
                          (J.str (M.crateIdentity p ("target-" ++ label)))
                          (job "emit" emitId [compileId])
                      )
                  )
          let object =
                J.set
                  "emitted"
                  (J.str emitId)
                  (J.set "profile" profile (job "object" objectId [emitId]))
          let link =
                J.set
                  "emitted"
                  (J.str emitId)
                  ( J.set
                      "llvm"
                      (J.str objectId)
                      ( J.set
                          "runtime"
                          (J.str runtimeId)
                          ( J.set
                              "profile"
                              profile
                              (job "link" linkId [objectId, runtimeId, emitId])
                          )
                      )
                  )
          let assembly =
                J.set
                  "selection"
                  selected
                  ( J.set
                      "crate"
                      (J.str compileId)
                      ( J.set
                          "emitted"
                          (J.str emitId)
                          ( J.set
                              "linked"
                              (J.str linkId)
                              ( J.set
                                  "profile"
                                  profile
                                  ( job
                                      "assemble"
                                      assemblyId
                                      [compileId, emitId, linkId]
                                  )
                              )
                          )
                      )
                  )
          ioReturn
            ( S.foldl
                addJob
                jobs
                ( S.append
                    (libraryJobs graph p target)
                    [runtime, compilation, emission, object, link, assembly]
                )
            )

planTargets :: B.Builder -> [J.Json] -> [J.Json] -> IO [J.Json]
planTargets b jobs selected =
  case selected of
    [] -> ioReturn jobs
    target : rest ->
      do
        next <- planTarget b jobs target
        planTargets b next rest

decimalDigits limit text =
  let size = stringLength text
   in size > 0 && size <= limit && S.all M.digit (M.codes text)

positive text = decimalDigits 10 text && readInt text > 0 && readInt text <= 2147483647

jobDirectory directory identity = (directory ++ ("/jobs/" ++ identity))

resultPath directory identity = (jobDirectory directory identity ++ "/result.json")

readResult directory invocation identity =
  do
    value <- J.read (resultPath directory identity)
    O.require
      ( J.getBool "complete" False value
          && ( eqString (J.getText "invocation_id" "" value) invocation
                 && eqString (J.getText "id" "" value) identity
             )
      )
      ("invalid worker result: " ++ identity)
    ioReturn value

isJsonObject :: J.Json -> Bool
isJsonObject value =
  case value of
    J.Object _ -> True
    _ -> False

readVerifiedContext :: String -> String -> IO J.Json
readVerifiedContext contextPath invocation = do
  raw <- Storage.readRaw contextPath
  bytes <-
    case raw of
      Right bs -> ioReturn bs
      Left message -> O.fatal ("failed to read worker context: " ++ message)
  digest <- byteArrayDigest bytes
  O.require (eqString digest invocation) "worker context does not match invocation"
  decoded <- Bytes.strictUtf8 Storage.maxBytes bytes
  text <-
    case decoded of
      Right content -> ioReturn content
      Left message -> O.fatal ("invalid UTF-8 in worker context: " ++ message)
  case J.parse text of
    Right context -> do
      O.require (J.equal (J.get "format" context) (J.num 1)) "unsupported build context version"
      ioReturn context
    Left message -> O.fatal ("invalid worker context JSON: " ++ message)

readVerifiedJobReceipt :: String -> String -> String -> IO (J.Json, J.Json)
readVerifiedJobReceipt directory invocation identity = do
  value <- readResult directory invocation identity
  O.require
    (J.has "report" value && isJsonObject (J.get "report" value))
    ("missing worker report: " ++ identity)
  ioReturn (J.get "result" value, J.get "report" value)

checkedArtifactWith :: B.Builder -> String -> J.Json -> IO String
checkedArtifactWith b identity result = do
  let artifact = B.artifactPath result
  O.require (O.absolute artifact) "worker returned a relative artifact"
  valid <- B.cachedValidActionResult b result
  O.require valid ("worker artifact failed validation: " ++ identity)
  ioReturn (B.importPath result)

checkedArtifact :: String -> J.Json -> IO String
checkedArtifact identity result = do
  let artifact = B.artifactPath result
  O.require (O.absolute artifact) "worker returned a relative artifact"
  valid <- B.validActionResult result
  O.require valid ("worker artifact failed validation: " ++ identity)
  ioReturn (B.importPath result)

checkedResultWith :: B.Builder -> String -> J.Json -> IO J.Json
checkedResultWith b identity result = do
  _ <- checkedArtifactWith b identity result
  ioReturn result

artifactOfWith :: B.Builder -> String -> String -> String -> IO String
artifactOfWith b directory invocation identity = do
  value <- readResult directory invocation identity
  checkedArtifactWith b identity (J.get "result" value)

resultOfWith :: B.Builder -> String -> String -> String -> IO J.Json
resultOfWith b directory invocation identity = do
  value <- readResult directory invocation identity
  checkedResultWith b identity (J.get "result" value)

receiptOfWith :: B.Builder -> String -> String -> String -> IO (J.Json, Maybe J.Json)
receiptOfWith b directory invocation identity = do
  (res, embeddedRep) <- readVerifiedJobReceipt directory invocation identity
  let diskReportPath = jobDirectory directory identity ++ "/build-report.json"
  diskPresent <- fileExists diskReportPath
  O.require diskPresent ("missing worker build-report: " ++ identity)
  diskRep <- J.read diskReportPath
  O.require (J.equal diskRep embeddedRep) ("worker build-report mismatch: " ++ identity)
  O.require (B.verifyCachedProvenance (Just embeddedRep) res) ("invalid worker cached provenance: " ++ identity)
  _ <- checkedResultWith b identity res
  ioReturn (res, Just embeddedRep)

verifyPipelinedJobRowWith ::
  B.Builder ->
  (String -> IO (J.Json, Maybe J.Json)) ->
  J.Json ->
  J.Json ->
  Maybe J.Json ->
  IO ()
verifyPipelinedJobRowWith b lookupReceipt row res maybeRep =
  if B.moduleJob row
    then if J.getBool "native-pipelined" False row || eqString (J.getText "kind" "" row) "native"
      then ioBind (B.verifyModuleJob b lookupReceipt row res maybeRep) (\_ -> ioReturn ())
      else ioReturn ()
    else if eqString (J.getText "kind" "" row) "native"
    then do
      let pkg = jobPackage (B.graph b) row
          noPrelude = J.getBool "no-prelude" False row
          libJobId = J.getText "library" "" row
      O.require
        (S.not (M.isRelease pkg) && eqString libJobId (B.libraryJobId pkg noPrelude))
        ("native job does not match checked library predecessor: " ++ jobId row)
      (libRes, libRep) <- lookupReceipt libJobId
      B.verifyBoundNativeReceipt b lookupReceipt pkg noPrelude libRes libRep res maybeRep
    else
      if J.getBool "native-pipelined" False row
        then do
          let pkg = jobPackage (B.graph b) row
              noPrelude = J.getBool "no-prelude" False row
          _ <- B.verifyCheckedLibraryReceipt b lookupReceipt pkg noPrelude maybeRep res
          ioReturn ()
        else ioReturn ()

artifactOf directory invocation identity = do
  value <- readResult directory invocation identity
  checkedArtifact identity (J.get "result" value)

isCompileJob :: J.Json -> Bool
isCompileJob selected = S.elem eqString (J.getText "kind" "" selected) ["library", "target", "target-check", "emit"]

jobPackage graph selected = M.packageAt graph (M.packageId graph (J.getText "package" "" selected))

runCompileJobStep :: B.Builder -> J.Json -> [String] -> Maybe J.Json -> B.BuildStep J.Json
runCompileJobStep b selected dependencies checkedTarget =
  let graph = B.graph b
      kind = J.getText "kind" "" selected
      noPrelude = J.getBool "no-prelude" False selected
      closed = J.getBool "closed-llvm" False selected
      ir = eqString (J.getText "link-mode" "" selected) "ir"
      profile = J.getObject "profile" selected
   in if eqString kind "library"
        then
          let pipelined = J.getBool "native-pipelined" False selected
           in B.libraryResultUsingStep (S.not (closed || (ir || pipelined))) b (jobPackage graph selected) dependencies noPrelude
        else
          if eqString kind "target" || eqString kind "target-check"
            then
              let pkg = M.rootPackage graph
                  targetKind = "target-" ++ J.getText "name" "" selected
                  identity = J.getText "codegen-identity" "" selected
                  maybeTarget = M.packageTargetForCrate pkg targetKind identity
                  compile =
                    if eqString kind "target-check"
                      then \builder p tk _ ->
                        B.compileCrateForTargetStep
                          maybeTarget
                          Nothing
                          Nothing
                          Nothing
                          builder
                          p
                          tk
                      else
                        if closed || ir
                          then B.compileTargetCrateResultStepFor maybeTarget
                          else \builder p tk cid entry modules deps mode ->
                            B.compilePackageTargetStepFor maybeTarget checkedTarget builder p tk cid entry modules deps mode profile
               in compile
                    b
                    pkg
                    targetKind
                    identity
                    (J.getText "entry" "" selected)
                    (S.map moduleFrom (J.values (J.get "modules" selected)))
                    dependencies
                    noPrelude
            else case dependencies of
              [crate] ->
                B.StepIO
                  ( do
                      O.require
                        (S.eqList eqString (J.getStrings "dependencies" selected) [J.getText "crate" "" selected])
                        "LLVM emission requires its declared target crate"
                      metadata <- B.cachedFileDigest b (crate ++ "/unit.mlfci")
                      object <- B.cachedFileDigest b (crate ++ "/unit.mlfco")
                      let identity = J.getText "identity" "" selected
                      ioReturn
                        ( if closed
                            then B.emitCrateResultStep b identity crate metadata object
                            else
                              if ir
                                then B.emitCrateResultUsingStep b identity crate metadata object (Just [])
                                else B.emitPackageCrateStep b identity crate metadata object profile
                        )
                  )
              _ -> B.StepIO (O.fatal "LLVM emission requires exactly one target crate")

runCompileJob :: B.Builder -> J.Json -> [String] -> IO J.Json
runCompileJob b selected dependencies =
  B.runBuildStepSerial b (runCompileJobStep b selected dependencies Nothing)

-- A client supplying its own runtime consumes the same target plan through
-- LLVM emission, with library and root results kept in the current session.
llvmPlan :: B.Builder -> String -> J.Json -> IO [J.Json]
llvmPlan b name target = do
  jobs <- planTarget b [] (request name target True)
  ioReturn (S.map (J.set "closed-llvm" (J.Boolean True)) (S.filter isCompileJob jobs))

-- All members of a library are inputs to its checked crate. Pinned releases
-- bind their object inventory through the verified manifest.
llvmPlanFiles :: M.PackageGraph -> [J.Json] -> [String]
llvmPlanFiles graph jobs =
  let files job =
        if eqString (J.getText "kind" "" job) "library"
          then let p = jobPackage graph job in M.packagePath p : (if M.isRelease p then [] else S.map M.moduleSource (M.packageModules p))
          else
            S.map
              (S.compose M.moduleSource moduleFrom)
              (J.values (J.getOr "modules" (J.Array []) job))
   in M.packagePath (M.rootPackage graph) : S.concatMap files jobs

executeLLVMPlan :: B.Builder -> [J.Json] -> IO String
executeLLVMPlan b jobs =
  B.withScheduleCache
    b
    ( do
        let run done job = do
              dependencies <-
                S.mapM
                  ( \identity -> case S.lookup eqString identity done of
                      Nothing -> O.fatal ("missing target prerequisite: " ++ identity)
                      Just result -> checkedArtifactWith b identity result
                  )
                  (J.getStrings "dependencies" job)
              result <- runCompileJob b job dependencies
              ioReturn ((jobId job, result) : done)
        completed <- S.foldM run [] jobs
        case completed of
          (identity, result) : _ -> checkedArtifactWith b identity result
          [] -> O.fatal "empty LLVM target plan"
    )

-- The package supervisor and direct emlf builds run the same actions. They
-- differ only in where their verified predecessor receipts come from.
executeActionStep :: B.Builder -> (String -> IO (J.Json, Maybe J.Json)) -> J.Json -> B.BuildStep J.Json
executeActionStep b dependencyReceipt selected =
  B.StepIO
    ( do
        let p = M.rootPackage (B.graph b)
            profile = J.getObject "profile" selected
            declaredDeps = J.getStrings "dependencies" selected
        depPairs <-
          mapMStrict
            ( \depId -> do
                pair <- dependencyReceipt depId
                ioReturn (depId, pair)
            )
            declaredDeps
        let depResMap = Map.fromList compareString depPairs
            depReceiptFor depId =
              case Map.lookup compareString depId depResMap of
                Just pair -> ioReturn pair
                Nothing -> dependencyReceipt depId
            depResultFor depId = do
              (res, _) <- depReceiptFor depId
              ioReturn res
            depPathFor depId = do
              res <- depResultFor depId
              ioReturn (B.importPath res)
        let kind = J.getText "kind" "" selected
        if B.moduleJob selected && S.not (S.elem eqString kind ["object","link"])
          then B.moduleAction b depReceiptFor selected
          else if eqString kind "build-plan"
          then do
            res <- runPlanJob b selected
            ioReturn (B.StepDone res)
          else
            if eqString kind "native"
              then do
                let pkg = jobPackage (B.graph b) selected
                    expectedNoPrelude = J.getBool "no-prelude" False selected
                    libJobId = J.getText "library" "" selected
                O.require
                  (S.not (M.isRelease pkg) && eqString libJobId (B.libraryJobId pkg expectedNoPrelude))
                  "native library action requires a matching source library predecessor"
                O.require
                  ( case declaredDeps of
                      firstDep : _ -> eqString firstDep libJobId
                      [] -> False
                  )
                  "native library action must declare its checked library as first dependency"
                (libRes, libRep) <- depReceiptFor libJobId
                metadata <- B.verifyCheckedLibraryReceipt b depReceiptFor pkg expectedNoPrelude libRep libRes
                loadedIface <- B.cachedReadInterface b metadata
                iface <- case loadedIface of
                  Left message -> O.fatal message
                  Right value -> ioReturn value
                let ifaceDepPaths =
                      Set.fromList compareString (S.map Artifact.dependencyPath (Artifact.crateDependencies iface))
                let upstreamNativeIds =
                      case declaredDeps of
                        _ : rest -> rest
                        [] -> []
                let directSrcDeps =
                      filterStrict
                        (\upPkg -> S.not (M.isRelease upPkg) && S.not (S.null (M.packageModules upPkg)))
                        (M.directPackages (B.graph b) pkg)
                    expectedUpstreamNativeIds =
                      mapStrict (\upPkg -> nativeId upPkg expectedNoPrelude) directSrcDeps
                O.require
                  (S.eqList eqString upstreamNativeIds expectedUpstreamNativeIds)
                  ("native library upstream dependencies do not match package graph: " ++ jobId selected)
                mapM_Strict
                  ( \upPkg -> do
                      let upLibId = B.libraryJobId upPkg expectedNoPrelude
                          upNatId = nativeId upPkg expectedNoPrelude
                      (upLibRes, upLibRep) <- depReceiptFor upLibId
                      (upNatRes, upNatRep) <- depReceiptFor upNatId
                      B.verifyBoundNativeReceipt b depReceiptFor upPkg expectedNoPrelude upLibRes upLibRep upNatRes upNatRep
                      O.require
                        (Set.member compareString (B.importPath upLibRes ++ "/unit.mlfci") ifaceDepPaths)
                        ("upstream checked library does not match compiled crate dependency: " ++ upLibId)
                  )
                  directSrcDeps
                ioReturn (B.nativeLibraryJobStep b metadata)
              else
                if isCompileJob selected
                  then do
                    let rootId = J.getText "checked-target" "" selected
                    checkedTarget <-
                      if eqString rootId ""
                        then ioReturn Nothing
                        else do
                          O.require
                            ( needsNativeTarget selected
                                && eqString rootId ("check-" ++ jobId selected)
                                && Map.member compareString rootId depResMap
                                && J.has "checked-dependencies" selected
                            )
                            "missing declared checked target"
                          (res, rep) <- depReceiptFor rootId
                          O.require (B.verifyCachedProvenance rep res) "invalid checked target provenance"
                          ioReturn (Just res)
                    compileDeps <-
                      if (eqString kind "target" || eqString kind "library") && J.has "checked-dependencies" selected
                        then do
                          let checkedIds = J.getStrings "checked-dependencies" selected
                              checkedSet = Set.fromList compareString checkedIds
                              expectedNoPrelude = J.getBool "no-prelude" False selected
                              expectedLibPrefix =
                                if expectedNoPrelude then "library-no-prelude-" else "library-prelude-"
                              prefixLen = stringLength expectedLibPrefix
                          O.require
                            (S.not (eqString kind "library" && J.getBool "native-pipelined" False selected))
                            ("pipelined checked library cannot wait on native dependencies: " ++ jobId selected)
                          mapM_Strict
                            ( \cid ->
                                O.require
                                  (Map.member compareString cid depResMap)
                                  ("checked-dependency missing from declared dependencies: " ++ cid)
                            )
                            checkedIds
                          mapM_Strict
                            ( \depId ->
                                if Set.member compareString depId checkedSet
                                  then ioReturn ()
                                  else do
                                    (depNatRes, depNatRep) <- depReceiptFor depId
                                    let siblingLibId =
                                          if O.starts "native-" depId
                                            then "library-" ++ stringSlice depId 7 (stringLength depId - 7)
                                            else ""
                                    O.require
                                      ( eqString (J.getText "kind" "" depNatRes) B.nativeLibraryKind
                                          && Set.member compareString siblingLibId checkedSet
                                          && O.starts expectedLibPrefix siblingLibId
                                      )
                                      ("unexpected non-native auxiliary dependency: " ++ depId)
                                    let sibPkgName =
                                          stringSlice siblingLibId prefixLen (stringLength siblingLibId - prefixLen)
                                    sibPkg <-
                                      case S.find (\q -> eqString (M.packageName q) sibPkgName) (M.packages (B.graph b)) of
                                        Just q -> ioReturn q
                                        Nothing -> O.fatal ("unknown auxiliary native dependency package: " ++ depId)
                                    (sibLibRes, sibLibRep) <- depReceiptFor siblingLibId
                                    B.verifyBoundNativeReceipt b depReceiptFor sibPkg expectedNoPrelude sibLibRes sibLibRep depNatRes depNatRep
                            )
                            (if eqString rootId "" then declaredDeps else filterStrict (\d -> S.not (eqString d rootId)) declaredDeps)
                          ioReturn (mapStrict (\cid -> B.importPath (S.fst (Map.get compareString cid depResMap))) checkedIds)
                        else ioReturn (mapStrict (\(_, (res, _)) -> B.importPath res) depPairs)
                    ioReturn (runCompileJobStep b selected compileDeps checkedTarget)
                  else
                    if eqString kind "runtime"
                      then ioReturn (B.runtimeObjectWithPgoResultStep b profile)
                      else
                        if eqString kind "object"
                          then do
                            emitted <- depPathFor (J.getText "emitted" "" selected)
                            if B.moduleJob selected
                              then do
                                let emission = J.getText "emitted" "" selected
                                    label = O.drop 5 emission
                                O.require ((O.starts "emit-e-" emission || O.starts "emit-t-" emission) && eqString (jobId selected) ("object-" ++ label) &&
                                  S.eqList eqString declaredDeps [emission]) "wrong module emission"
                                ioReturn (B.nativeObjectStep (Just (M.crateIdentity p ("target-" ++ O.drop 2 label))) b emitted profile)
                              else ioReturn (B.nativeLLVMObjectWithPgoResultStep b emitted profile)
                          else
                            if eqString kind "link"
                              then do
                                llvm <- depPathFor (J.getText "llvm" "" selected)
                                runtime <- depPathFor (J.getText "runtime" "" selected)
                                emitted <- depPathFor (J.getText "emitted" "" selected)
                                ioReturn (B.linkPackageResultStep b llvm runtime emitted profile)
                              else
                                if eqString kind "assemble"
                                  then do
                                    crate <- depPathFor (J.getText "crate" "" selected)
                                    emitted <- depPathFor (J.getText "emitted" "" selected)
                                    linked <- depPathFor (J.getText "linked" "" selected)
                                    let req = J.get "selection" selected
                                    ioReturn
                                      ( B.assembleTargetResultStep
                                          b
                                          p
                                          (J.getText "name" "" req)
                                          (J.get "target" req)
                                          crate
                                          emitted
                                          linked
                                          profile
                                      )
                                  else O.fatal "unsupported build action"
    )

executeAction :: B.Builder -> (String -> IO (J.Json, Maybe J.Json)) -> J.Json -> IO J.Json
executeAction b dependencyReceipt selected =
  B.runBuildStepSerial b (executeActionStep b dependencyReceipt selected)

splitJobs b link jobs =
  let modules = B.scheduledModules b link
      configure row =
        let kind = J.getText "kind" "" row
            select = modules && S.elem eqString kind ["library","target","emit","object","link","assemble"]
            job = if select || isCompileJob row then J.set "link-mode" (J.str link) row else row
         in if select then J.set "module-artifacts" (J.Boolean True) job else job
   in S.map configure jobs

executeSplitTarget :: B.Builder -> String -> J.Json -> Bool -> IO J.Json
executeSplitTarget b name target native =
  B.withScheduleCache
    b
    ( do
        jobs <- planTarget b [] (request name target True)
        let run done selected = do
              let identity = jobId selected
                  dependencyReceipt key = case S.lookup eqString key done of
                    Just result -> do
                      checked <- checkedResultWith b key result
                      ioReturn (checked, Nothing)
                    Nothing -> O.fatal ("missing target prerequisite: " ++ key)
              start <- Host.phaseClock
              result <- executeAction b dependencyReceipt selected
              end <- Host.phaseClock
              B.record b "stages" (J.object [("name", J.get "id" selected), ("wall_ms", J.num (end - start))])
              ioReturn ((identity, result) : done)
        let selected = splitJobs b (if native then "native" else "ir") jobs
        B.prepareModuleJobs b selected
        results <- S.foldM run [] selected
        case S.lookup eqString ("assemble-e-" ++ name) results of
          Just result -> ioReturn result
          Nothing -> O.fatal "split plan did not assemble the requested target"
    )

executeSplitTargetWithHook :: B.Builder -> B.CompilerHook -> String -> J.Json -> Bool -> IO J.Json
executeSplitTargetWithHook b hook name target native = do
  wired <- B.withCompilerHook b hook
  executeSplitTarget wired name target native

-- A replay worker has no supervisor-owned map of verified results. Validate
-- the reachable checked jobs once, in plan order, and keep their receipts
-- for the action. Otherwise a substituted subtree could vouch for itself.
executeWorkerAction :: B.Builder -> String -> String -> [J.Json] -> J.Json -> IO J.Json
executeWorkerAction b directory invocation jobs selected = do
  let checkedJobs = filterStrict (J.getBool "native-pipelined" False) jobs
      byId = Map.fromList compareString (mapStrict (\row -> (jobId row, row)) checkedJobs)
      roots = filterStrict (\key -> Map.member compareString key byId) (J.getStrings "dependencies" selected)
      needed = collectNeededNativeLibsBfs byId (qFromList roots) (Set.fromList compareString roots)
      readReceipt = receiptOfWith b directory invocation
      verify done row = do
        let lookupVerified key = case Map.lookup compareString key done of
              Just receipt -> ioReturn receipt
              Nothing -> O.fatal ("missing scheduled checked predecessor: " ++ key)
        (res, rep) <- readReceipt (jobId row)
        verifyPipelinedJobRowWith b lookupVerified row res rep
        let next = Map.insert compareString (jobId row) (res, rep) done
        seq next (ioReturn next)
  checked <- S.foldM verify Map.empty (filterStrict (\row -> Set.member compareString (jobId row) needed) checkedJobs)
  let lookupReceipt key =
        case Map.lookup compareString key checked of
          Just receipt -> ioReturn receipt
          Nothing -> readReceipt key
  executeAction b lookupReceipt selected

-- Reading every predecessor manifest is part of the worker contract even
-- for non-crate actions. No worker infers readiness from file existence.
worker source contextPath invocation identity =
  do
    setEnv "MLF_RUNNER_TASK_SUPERVISED" "1"
    context <- readVerifiedContext contextPath invocation
    let jobs = J.values (J.get "jobs" context)
    let selected =
          S.fromMaybe
            (panic "unknown build job")
            (S.find (\row -> eqString (jobId row) identity) jobs)
    let graph = graphFrom (J.get "graph" context)
    let directory = O.parent contextPath
    let private = jobDirectory directory identity
    let base =
          B.Builder
            graph
            (J.get "config" context)
            directory
            (J.get "tools" context)
            (J.get "initial" context)
    local <- B.isolateBuffered base private
    let b = B.withBuiltinSource source local
    outcome <-
      O.catchAnyFatal
        (executeWorkerAction b directory invocation jobs selected)
    case outcome of
      Left (O.FatalError message) ->
        do
          B.flushReport b
          O.fatal message
      Left (O.RawIOError error) ->
        do
          B.flushReport b
          ioError error
      Right result ->
        do
          report <- B.flushAndReadReport b
          J.write
            (resultPath directory identity)
            ( B.info
                [("complete", J.Boolean True), ("id", J.str identity), ("invocation_id", J.str invocation), ("result", result), ("report", report)]
            )

transportTask manager directory invocation timeout selected =
  let identity = jobId selected
   in let private = jobDirectory directory identity
       in let deps = J.getStrings "dependencies" selected
           in let argv =
                    [manager, "__build-worker", directory ++ "/context.json", invocation, identity]
               in S.append
                    (identity : timeout : showInt (S.length deps) : deps)
                    (directory : "" : (private ++ "/worker.stdout") : (private ++ "/worker.stderr") : showInt (S.length argv) : argv)

runner b =
  do
    configured <- O.envDefault "MLF_BUILD_RUNNER" ""
    manager <- getExecutablePath
    path <-
      O.executable
        ( if eqString configured ""
            then (O.parent manager ++ "/mlf-build-runner")
            else configured
        )
    identity <- B.tool path
    capability <-
      B.raw (B.directory b) [J.getText "path" "" identity, "--protocol-version"]
    O.require
      (eqString (O.trim capability) "1")
      "incompatible mlf-build-runner protocol (expected 1)"
    ioReturn identity

mergeReportWith :: Bool -> B.Builder -> J.Json -> J.Json -> IO ()
mergeReportWith emitModes b selected report =
  S.mapM_
    ( \(key, value) ->
        if S.elem eqString key (O.words "commands builds crates module_checks library_reuse releases codegen object_producers native_inputs runtime_header_bindings dependency_modes")
          then
            S.mapM_
              ( \row -> do
                  if emitModes && eqString key "dependency_modes"
                    then Mode.emit (B.savedDecision row)
                    else ioReturn ()
                  -- Keep the per-action proof without counting the root twice.
                  let field = if eqString key "crates" && eqString (J.getText "kind" "" selected) "target-check" then "target_checks" else key
                  B.record b field (J.set "job_id" (J.str (jobId selected)) row)
              )
              (J.values value)
          else ioReturn ()
    )
    (J.items report)

mergeReport = mergeReportWith True

-- Preserve both worker receipts. In the aggregate, the retained artifact owns
-- validation and the check owns this invocation's query counts and detail.
mergeConcurrentReport b reports selected report =
  let merge = mergeReportWith False b selected
   in case J.get "checked-target" selected of
        J.String checkId -> case J.get "crates" report of
          J.Array [root] -> case J.get "crates" (Map.get compareString checkId reports) of
            J.Array [checked] ->
              let current = J.set "queries" (J.get "queries" checked) (J.set "query_report" (J.get "query_report" checked) root)
               in merge (J.set "crates" (J.Array [current]) report)
            _ -> O.fatal ("missing target check report: " ++ checkId)
          _ -> merge report
        _ -> merge report

secondsJson :: Int -> J.Json
secondsJson ms =
  let clamped = S.max 0 ms
      whole = quotInt clamped 1000
      frac = remInt clamped 1000
      pad = if frac < 10 then "00" else if frac < 100 then "0" else ""
   in J.Number (showInt whole ++ ("." ++ (pad ++ showInt frac)))

microSecondsJson :: Int -> J.Json
microSecondsJson us =
  let clamped = S.max 0 us
      whole = quotInt clamped 1000000
      frac = remInt clamped 1000000
      raw = showInt frac
      pad = padZeros (6 - stringLength raw) ""
   in J.Number (showInt whole ++ ("." ++ (pad ++ raw)))

padZeros :: Int -> String -> String
padZeros n acc =
  if n <= 0 then acc else padZeros (n - 1) ("0" ++ acc)

taskJsonStats :: String -> String -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> J.Json
taskJsonStats identity state exitCode pid startedMs finishedMs cpuUs peakRss aggRss =
  B.info
    [ ("id", J.str identity),
      ("state", J.str state),
      ("exit_code", J.num exitCode),
      ("pid", J.num pid),
      ("started_seconds", secondsJson startedMs),
      ("finished_seconds", secondsJson finishedMs),
      ("wall_seconds", secondsJson (S.max 0 (finishedMs - startedMs))),
      ("cpu_seconds", microSecondsJson cpuUs),
      ("peak_rss_bytes", J.num peakRss),
      ("aggregate_peak_rss_bytes", J.num aggRss)
    ]

taskJson :: String -> String -> Int -> Int -> Int -> J.Json
taskJson identity state exitCode startedMs finishedMs =
  taskJsonStats identity state exitCode 0 startedMs finishedMs 0 0 0

-- Private MLF-PROCESS-1 transport client for the in-process concurrent
-- scheduler. Uses independent stats/memory/lock ops without touching the
-- legacy 5-field Async.Process protocol.
data ProcHandle
  = ProcHandle String String String

procHandleKey :: ProcHandle -> String
procHandleKey (ProcHandle scope gen slot) = scope ++ (":" ++ (gen ++ (":" ++ slot)))

data ProcStats
  = ProcStats Int Int Int Int Int Int Int Int Int

hasNulChar :: String -> Int -> Bool
hasNulChar text i =
  if i >= stringLength text
    then False
    else if stringCodeAt text i == 0 then True else hasNulChar text (i + 1)

unpackFieldsAt :: String -> Int -> Int -> [String] -> [String]
unpackFieldsAt text start at acc =
  if at >= stringLength text
    then S.reverse acc
    else
      if stringCodeAt text at == 0
        then unpackFieldsAt text (at + 1) (at + 1) (stringSlice text start (at - start) : acc)
        else unpackFieldsAt text start (at + 1) acc

unpackFields :: String -> [String]
unpackFields text = unpackFieldsAt text 0 0 []

-- Strict O(1)-stack helpers and amortized O(1) FIFO queue for the concurrent
-- scheduler so graphs up to the admission limit run safely within an 8 MiB stack.
data StrictQueue a
  = StrictQueue [a] [a]

qEmpty :: forall a. StrictQueue a
qEmpty = StrictQueue [] []

qFromList :: forall a. [a] -> StrictQueue a
qFromList xs = StrictQueue xs []

qNull :: forall a. StrictQueue a -> Bool
qNull (StrictQueue f b) = S.null f && S.null b

qPush :: forall a. a -> StrictQueue a -> StrictQueue a
qPush x (StrictQueue f b) = StrictQueue f (x : b)

qPushList :: forall a. [a] -> StrictQueue a -> StrictQueue a
qPushList xs q = S.foldlStrict (\acc x -> qPush x acc) q xs

qPop :: forall a. StrictQueue a -> Maybe (a, StrictQueue a)
qPop (StrictQueue f b) =
  case f of
    x : xs -> Just (x, StrictQueue xs b)
    [] ->
      case S.reverse b of
        [] -> Nothing
        x : xs -> Just (x, StrictQueue xs [])

qToListLoop :: forall a. [a] -> [a] -> [a]
qToListLoop xs acc =
  case xs of
    [] -> acc
    x : rest -> qToListLoop rest (x : acc)

qToList :: forall a. StrictQueue a -> [a]
qToList (StrictQueue f b) = qToListLoop (S.reverse f) (S.reverse b)

mapStrictLoop :: forall a b. (a -> b) -> [a] -> [b] -> [b]
mapStrictLoop f xs acc =
  case xs of
    [] -> S.reverse acc
    x : rest ->
      let y = f x
       in seq y (mapStrictLoop f rest (y : acc))

mapStrict :: forall a b. (a -> b) -> [a] -> [b]
mapStrict f xs = mapStrictLoop f xs []

filterStrictLoop :: forall a. (a -> Bool) -> [a] -> [a] -> [a]
filterStrictLoop p xs acc =
  case xs of
    [] -> S.reverse acc
    x : rest ->
      if p x then filterStrictLoop p rest (x : acc) else filterStrictLoop p rest acc

filterStrict :: forall a. (a -> Bool) -> [a] -> [a]
filterStrict p xs = filterStrictLoop p xs []

mapMaybeStrictLoop :: forall a b. (a -> Maybe b) -> [a] -> [b] -> [b]
mapMaybeStrictLoop f xs acc =
  case xs of
    [] -> S.reverse acc
    x : rest ->
      case f x of
        Nothing -> mapMaybeStrictLoop f rest acc
        Just y -> seq y (mapMaybeStrictLoop f rest (y : acc))

mapMaybeStrict :: forall a b. (a -> Maybe b) -> [a] -> [b]
mapMaybeStrict f xs = mapMaybeStrictLoop f xs []

allStrict :: forall a. (a -> Bool) -> [a] -> Bool
allStrict p xs =
  case xs of
    [] -> True
    x : rest -> if p x then allStrict p rest else False

mapMStrictLoop :: forall a b. (a -> IO b) -> [a] -> [b] -> IO [b]
mapMStrictLoop f xs acc =
  case xs of
    [] -> ioReturn (S.reverse acc)
    x : rest -> do
      y <- f x
      seq y (mapMStrictLoop f rest (y : acc))

mapMStrict :: forall a b. (a -> IO b) -> [a] -> IO [b]
mapMStrict f xs = mapMStrictLoop f xs []

mapM_Strict :: forall a. (a -> IO ()) -> [a] -> IO ()
mapM_Strict f xs =
  case xs of
    [] -> ioReturn ()
    x : rest -> do
      f x
      mapM_Strict f rest

utf8BytesLoop :: String -> Int -> Int -> Int -> Int
utf8BytesLoop text len i acc =
  seq
    acc
    ( if i >= len
        then acc
        else
          let c = stringCodeAt text i
              w =
                if c < 128
                  then 1
                  else if c < 2048 then 2 else if c < 65536 then 3 else 4
           in utf8BytesLoop text len (i + 1) (acc + w)
    )

utf8ByteLength :: String -> Int
utf8ByteLength text = utf8BytesLoop text (stringLength text) 0 0

buildJobAnchorsLoop :: B.Builder -> Bool -> String -> [J.Json] -> [B.JobAnchor] -> IO [B.JobAnchor]
buildJobAnchorsLoop b modules directory remaining acc =
  case remaining of
    [] -> ioReturn (S.reverse acc)
    row : rest -> do
      let identity = jobId row
          jDir = jobDirectory directory identity
          resPath = jDir ++ "/result.json"
          repPath = jDir ++ "/build-report.json"
      resDigest <- fileDigest resPath
      repDigest <- fileDigest repPath
      saved <- J.read resPath
      B.requireCrateProvenance row (J.get "report" saved) (J.get "result" saved)
      runtime <- if modules && eqString (J.getText "kind" "" row) "runtime"
        then ioBind (B.moduleRuntime b row) (S.compose ioReturn Just)
        else ioReturn Nothing
      let anchor = B.JobAnchor identity resDigest repDigest (J.get "result" saved) runtime
      seq anchor (buildJobAnchorsLoop b modules directory rest (anchor : acc))

recordInvocationAnchor :: B.Builder -> J.Json -> String -> String -> String -> String -> String -> J.Json -> [J.Json] -> IO ()
recordInvocationAnchor b schedRow directory invocation planPath digest resultFile outcome jobs = do
  rrDigest <- fileDigest resultFile
  let modules = S.any B.moduleJob jobs
  jobAnchors <- buildJobAnchorsLoop b modules directory jobs []
  if modules
    then B.withFreshScheduleCache b (B.verifyJobAnchorsWith b directory jobAnchors jobs)
    else ioReturn ()
  B.recordSchedulerAnchor
    b
    (B.SchedulerAnchor directory invocation planPath digest resultFile rrDigest schedRow outcome jobAnchors)

supervisorCall :: [String] -> IO (Either (Int, String) [String])
supervisorCall fields =
  let allFields = "MLF-PROCESS-1" : fields
   in if S.length allFields > 4096
        then ioReturn (Left (1, "process supervisor request exceeds field limit"))
        else
          if S.any (\f -> hasNulChar f 0) fields
            then ioReturn (Left (1, "process supervisor field contains NUL"))
            else
              let packed = O.pack allFields
               in if utf8ByteLength packed > 1048576
                    then ioReturn (Left (1, "process supervisor request exceeds 1 MiB limit"))
                    else do
                      reply <- processSupervisor packed
                      case unpackFields reply of
                        code : rest ->
                          if eqString code "0"
                            then ioReturn (Right rest)
                            else case rest of
                              [msg] -> ioReturn (Left (readInt code, msg))
                              _ -> ioReturn (Left (12, "invalid process supervisor response"))
                        [] -> ioReturn (Left (12, "invalid process supervisor response"))

supervisorClockMs :: IO Int
supervisorClockMs = do
  res <- supervisorCall ["clock"]
  case res of
    Right [msText] -> ioReturn (readInt msText)
    _ -> O.fatal "failed to read monotonic supervisor clock"

probeConcurrentCapabilities :: IO Bool
probeConcurrentCapabilities = do
  res <- supervisorCall ["capabilities"]
  case res of
    Right [caps] ->
      let wordsList = O.words caps
       in ioReturn
            ( S.elem eqString "try-file-lock" wordsList
                && ( S.elem eqString "stats-v1" wordsList
                       && ( S.elem eqString "sample-memory-v1" wordsList
                              && ( S.elem eqString "submit-if-clean" wordsList
                                     && ( S.elem eqString "submit-if-clean-until" wordsList
                                            && S.elem eqString "native-fs-v1" wordsList
                                        )
                                 )
                          )
                   )
            )
    _ -> ioReturn False

tryAcquireLockNonBlocking :: String -> IO (Either Int Int)
tryAcquireLockNonBlocking path = do
  res <- supervisorCall ["try-acquire-file-lock", path]
  case res of
    Right [fdText] -> ioReturn (Right (readInt fdText))
    Left (8, _) -> ioReturn (Left 8)
    Left (code, msg) -> O.fatal ("non-blocking cache lock failed (" ++ (showInt code ++ ("): " ++ msg)))
    Right _ -> O.fatal "invalid try-acquire-file-lock response"

parseStatsFields :: [String] -> Either (Int, String) (ProcHandle, ProcStats)
parseStatsFields fields =
  case fields of
    [sc, gen, slot, kind, code, launch, cleanup, reason, pid, rss, aggRss, cpuUs] ->
      Right
        ( ProcHandle sc gen slot,
          ProcStats
            (readInt kind)
            (readInt code)
            (readInt launch)
            (readInt cleanup)
            (readInt reason)
            (readInt pid)
            (readInt rss)
            (readInt aggRss)
            (readInt cpuUs)
        )
    _ -> Left (12, "invalid process supervisor stats response")

pollStats :: String -> IO (Either (Int, String) (Maybe (ProcHandle, ProcStats)))
pollStats scopeId = do
  res <- supervisorCall ["poll-stats", scopeId]
  case res of
    Left (code, msg) ->
      if (code == 8) || ((code == 9) || (code == 10))
        then ioReturn (Right Nothing)
        else ioReturn (Left (code, msg))
    Right fields ->
      case parseStatsFields fields of
        Left err -> ioReturn (Left err)
        Right item -> ioReturn (Right (Just item))

waitStats :: String -> Int -> IO (Either (Int, String) (Maybe (ProcHandle, ProcStats)))
waitStats scopeId waitMs = do
  let clamped = S.max 0 (S.min 4294967295 waitMs)
  res <- supervisorCall ["wait-stats", scopeId, showInt clamped]
  case res of
    Left (code, msg) ->
      if (code == 8) || ((code == 9) || (code == 10))
        then ioReturn (Right Nothing)
        else ioReturn (Left (code, msg))
    Right fields ->
      case parseStatsFields fields of
        Left err -> ioReturn (Left err)
        Right item -> ioReturn (Right (Just item))

sampleScopeMemory :: String -> IO (Either (Int, String) (Int, Int))
sampleScopeMemory scopeId = do
  res <- supervisorCall ["sample-memory", scopeId]
  case res of
    Right [cur, peak] -> ioReturn (Right (readInt cur, readInt peak))
    Left err -> ioReturn (Left err)
    Right _ -> ioReturn (Left (12, "invalid sample-memory response"))

scopeMemoryPeak :: String -> IO (Either (Int, String) Int)
scopeMemoryPeak scopeId = do
  res <- supervisorCall ["scope-memory-peak", scopeId]
  case res of
    Right [peak] -> ioReturn (Right (readInt peak))
    Left err -> ioReturn (Left err)
    Right _ -> ioReturn (Left (12, "invalid scope-memory-peak response"))

cancelSupervisorScope :: String -> Int -> IO (Either (Int, String) ())
cancelSupervisorScope scopeId reason = do
  res <- supervisorCall ["cancelScope", scopeId, showInt reason]
  case res of
    Right [] -> ioReturn (Right ())
    Left err -> ioReturn (Left err)
    Right _ -> ioReturn (Left (12, "invalid cancelScope response"))

closeSupervisorScope :: String -> Bool -> IO (Either (Int, String) ())
closeSupervisorScope scopeId cancelFirst = do
  res <- supervisorCall ["close", scopeId, if cancelFirst then "1" else "0"]
  case res of
    Right [] -> ioReturn (Right ())
    Left err -> ioReturn (Left err)
    Right _ -> ioReturn (Left (12, "invalid close response"))

submitSupervisedUntil ::
  String ->
  String ->
  [String] ->
  String ->
  String ->
  String ->
  Int ->
  IO (Either (Int, String) ProcHandle)
submitSupervisedUntil scopeId cwd argv input output errors deadlineMs =
  if S.null argv
    then ioReturn (Left (1, "empty command argv"))
    else
      if deadlineMs <= 0
        then ioReturn (Left (10, "build action deadline exceeded"))
        else
          if S.any (\arg -> hasNulChar arg 0) argv
            then ioReturn (Left (1, "NUL in process argument"))
            else do
              timed <- O.timedArguments argv
              command <- O.hostArguments timed
              case command of
                [] -> ioReturn (Left (1, "empty host command argv"))
                exe : _ -> do
                  previous <- getEnv "MLF_INTERNAL_CATCH_FATAL"
                  if eqString previous "" then ioReturn () else unsetEnv "MLF_INTERNAL_CATCH_FATAL"
                  supervised <- getEnv "MLF_RUNNER_TASK_SUPERVISED"
                  if eqString supervised "" then ioReturn () else unsetEnv "MLF_RUNNER_TASK_SUPERVISED"
                  let restoreEnv = do
                        O.restoreCatchFatal previous
                        if eqString supervised "" then ioReturn () else setEnv "MLF_RUNNER_TASK_SUPERVISED" supervised
                  let fields =
                        "submit-if-clean-until"
                          : scopeId
                          : exe
                          : cwd
                          : input
                          : output
                          : errors
                          : "0"
                          : showInt deadlineMs
                          : showInt (S.length command)
                          : S.append command ["0"]
                  res <-
                    catchIOError
                      (supervisorCall fields)
                      ( \err -> do
                          restoreEnv
                          ioError err
                      )
                  restoreEnv
                  case res of
                    Left err -> ioReturn (Left err)
                    Right [sc, gen, slot] -> ioReturn (Right (ProcHandle sc gen slot))
                    Right _ -> ioReturn (Left (12, "invalid submit response"))

-- Pre-schedule graph validation (mirroring mlf_build_runner.c:123-181) plus
-- iterative Kahn topological order and static bottom-level CP/LPT priorities.
data GraphPlan
  = GraphPlan
      (Map String J.Json)
      (Map String Int)
      (Map String [String])
      (Map String Int)
      (Map String Int)
      Int

-- The checked root can start before its providers finish. Keep the original
-- target job as the join so all provider checks and retained keys still apply.
pipelineColdTargets :: B.Builder -> [J.Json] -> [J.Json]
pipelineColdTargets b jobs =
  let add acc row =
        if needsNativeTarget row
          && J.has "checked-dependencies" row
          && S.length (J.values (J.get "modules" row))
          > 1
          && B.directCrate b (M.crateIdentity (M.rootPackage (B.graph b)) ("target-" ++ J.getText "name" "" row))
          then
            let checkId = "check-" ++ jobId row
                check = J.set "kind" (J.str "target-check") (J.set "id" (J.str checkId) (J.set "dependencies" (J.get "checked-dependencies" row) row))
                join = J.set "checked-target" (J.str checkId) (J.set "dependencies" (J.stringArray (checkId : J.getStrings "dependencies" row)) row)
             in seq check (seq join (join : check : acc))
          else row : acc
   in S.reverse (S.foldlStrict add [] jobs)

-- Cargo-style pipelined cross-crate graph transform for admitted in-process
-- concurrent builds: splits source library jobs reachable from native-linking
-- targets into checked `library-*` (`native-pipelined: true`) plus `native-*`
-- nodes so downstream crate checking overlaps with upstream native codegen.
nativeId :: M.Package -> Bool -> String
nativeId p noPrelude =
  (if noPrelude then "native-no-prelude-" else "native-prelude-") ++ M.packageName p

nativeIdFromLibraryId :: String -> String
nativeIdFromLibraryId libId =
  if O.starts "library-" libId then B.moduleNativeId libId else panic ("expected library job ID: " ++ libId)

needsNativeTarget :: J.Json -> Bool
needsNativeTarget row =
  eqString (J.getText "kind" "" row) "target"
    && S.null (J.items (J.getObject "profile" row))
    && S.not (J.getBool "closed-llvm" False row)
    && S.not (eqString (J.getText "link-mode" "" row) "ir")

collectNeededNativeLibsBfs ::
  Map String J.Json ->
  StrictQueue String ->
  Set String ->
  Set String
collectNeededNativeLibsBfs libById queue visited =
  seq
    visited
    ( case qPop queue of
        Nothing -> visited
        Just (u, restQueue) ->
          case Map.lookup compareString u libById of
            Nothing -> collectNeededNativeLibsBfs libById restQueue visited
            Just row ->
              let (nextVisited, pushed) =
                    S.foldlStrict
                      ( \(vis, accPush) depId ->
                          if Map.member compareString depId libById && S.not (Set.member compareString depId vis)
                            then
                              let vis2 = Set.insert compareString depId vis
                               in seq vis2 (vis2, depId : accPush)
                            else (vis, accPush)
                      )
                      (visited, [])
                      (J.getStrings "dependencies" row)
                  nextQueue = qPushList (S.reverse pushed) restQueue
               in seq nextQueue (collectNeededNativeLibsBfs libById nextQueue nextVisited)
    )

pipelineNativeJobsLoop :: Map String J.Json -> Set String -> [J.Json] -> [J.Json] -> [J.Json]
pipelineNativeJobsLoop libById neededLibs remaining acc =
  case remaining of
    [] -> S.reverse acc
    row : rest ->
      let kind = J.getText "kind" "" row
          identity = jobId row
       in if eqString kind "library" && Set.member compareString identity neededLibs
            then
              let pipelinedLib = J.set "native-pipelined" (J.Boolean True) row
                  nativeDeps =
                    mapStrict
                      nativeIdFromLibraryId
                      (filterStrict (\d -> Set.member compareString d neededLibs) (J.getStrings "dependencies" row))
                  separate =
                    J.set
                      "package"
                      (J.get "package" row)
                      ( J.set
                          "no-prelude"
                          (J.get "no-prelude" row)
                          ( J.set
                              "library"
                              (J.str identity)
                              (job "native" (nativeIdFromLibraryId identity) (identity : nativeDeps))
                          )
                      )
                  nativeJob =
                    if B.moduleJob row
                      then
                        J.set "split-factories" (J.Boolean True)
                          (J.set "module-artifacts" (J.Boolean True) (J.set "link-mode" (J.str "native") separate))
                      else separate
               in seq
                    pipelinedLib
                    (seq nativeJob (pipelineNativeJobsLoop libById neededLibs rest (nativeJob : pipelinedLib : acc)))
            else
              if needsNativeTarget row || (eqString kind "library" && Map.member compareString identity libById)
                then
                  let checkedDeps = J.getStrings "dependencies" row
                      nativeDeps =
                        mapStrict
                          nativeIdFromLibraryId
                          (filterStrict (\d -> Set.member compareString d neededLibs) checkedDeps)
                      updated =
                        if S.null nativeDeps
                          then row
                          else
                            J.set
                              "checked-dependencies"
                              (J.stringArray checkedDeps)
                              (J.set "dependencies" (J.stringArray (S.append checkedDeps nativeDeps)) row)
                   in seq updated (pipelineNativeJobsLoop libById neededLibs rest (updated : acc))
                else pipelineNativeJobsLoop libById neededLibs rest (row : acc)

pipelineNativeJobs :: B.Builder -> [J.Json] -> Maybe [J.Json]
pipelineNativeJobs b jobs =
  let graph = B.graph b
      libById =
        S.foldlStrict
          ( \m row ->
              if eqString (J.getText "kind" "" row) "library"
                && S.not (M.isRelease (jobPackage graph row))
                && S.not (J.getBool "closed-llvm" False row)
                && S.not (eqString (J.getText "link-mode" "" row) "ir")
                then
                  let m2 = Map.insert compareString (jobId row) row m
                   in seq m2 m2
                else m
          )
          Map.empty
          jobs
      (seedSet, seedListRev) =
        S.foldlStrict
          ( \(vis, acc) row ->
              if needsNativeTarget row
                then
                  S.foldlStrict
                    ( \(v2, a2) depId ->
                        if Map.member compareString depId libById && S.not (Set.member compareString depId v2)
                          then
                            let v3 = Set.insert compareString depId v2
                             in seq v3 (v3, depId : a2)
                          else (v2, a2)
                    )
                    (vis, acc)
                    (J.getStrings "dependencies" row)
                else (vis, acc)
          )
          (Set.empty, [])
          jobs
      neededLibs = collectNeededNativeLibsBfs libById (qFromList (S.reverse seedListRev)) seedSet
   in if Set.null neededLibs
        then Nothing
        else
          -- A package with no library still brings its packages into
          -- the check graph. A library outside the native target closure
          -- keeps its own factory, even if some ancestors were split.
          let split row =
                if S.not (B.moduleJob row) then row
                else if eqString (J.getText "kind" "" row) "library" && S.not (Set.member compareString (jobId row) neededLibs)
                  then
                    let deps = J.getStrings "dependencies" row
                        reachable = collectNeededNativeLibsBfs libById (qFromList deps) (Set.fromList compareString deps)
                        producers = Set.intersection compareString reachable neededLibs
                     in if Set.null producers then row else J.set "split-providers" (J.stringArray (Set.toList producers)) row
                  else J.set "split-factories" (J.Boolean True) row
           in Just (pipelineNativeJobsLoop libById neededLibs (S.map split jobs) [])

packedFieldsByteLength :: [String] -> Int
packedFieldsByteLength fields =
  S.foldlStrict
    ( \acc field ->
        let next = acc + (utf8ByteLength field + 1)
         in seq next next
    )
    0
    fields

transportByteLength :: String -> String -> String -> String -> [J.Json] -> Int
transportByteLength manager directory limit timeout jobs =
  let dummyInvocation = "0000000000000000000000000000000000000000000000000000000000000000"
      headerLen = packedFieldsByteLength ["MLF_BUILD_PLAN", "1", dummyInvocation, limit, showInt (S.length jobs)]
   in S.foldlStrict
        ( \acc row ->
            let next = acc + packedFieldsByteLength (transportTask manager directory dummyInvocation timeout row)
             in seq next next
        )
        headerLen
        jobs

data SelectedRoute
  = RouteSerial
  | RouteExternal
  | RouteConcurrent GraphPlan

jobCommandBudget :: J.Json -> Int
jobCommandBudget row =
  let kind = J.getText "kind" "" row
   in if eqString kind "library"
        then if J.getBool "native-pipelined" False row then 1 else 3
        else
          if eqString kind "native"
            then 2
            else
              if eqString kind "assemble"
                then 0
                else 1

jobBaseWeight :: B.Builder -> J.Json -> Int
jobBaseWeight b row =
  let kind = J.getText "kind" "" row
   in if eqString kind "library"
        then 10 + (S.length (M.packageModules (jobPackage (B.graph b) row)) * 2)
        else
          if eqString kind "native"
            then 5 + S.length (M.packageModules (jobPackage (B.graph b) row))
            else
              if eqString kind "target"
                then 20 + (S.length (J.values (J.getOr "modules" (J.Array []) row)) * 2)
                else
                  if eqString kind "runtime"
                    then 15
                    else
                      if eqString kind "emit"
                        then 10
                        else
                          if eqString kind "object"
                            then 10
                            else if eqString kind "link" then 5 else 1

kahnLoop ::
  Map String [String] ->
  Map String Int ->
  StrictQueue String ->
  [String] ->
  Int ->
  ([String], Int)
kahnLoop depOf inDeg queue revTopo visited =
  seq
    inDeg
    ( seq
        visited
        ( case qPop queue of
            Nothing -> (revTopo, visited)
            Just (u, restQueue) ->
              let children = Map.findWithDefault compareString [] u depOf
                  (nextDeg, pushed) =
                    S.foldlStrict
                      ( \(degMap, accReady) v ->
                          let d = Map.findWithDefault compareString 0 v degMap - 1
                              degMap2 = Map.insert compareString v d degMap
                           in if d == 0
                                then seq degMap2 (degMap2, v : accReady)
                                else seq degMap2 (degMap2, accReady)
                      )
                      (inDeg, [])
                      children
                  nextQueue = qPushList (S.reverse pushed) restQueue
               in seq nextQueue (kahnLoop depOf nextDeg nextQueue (u : revTopo) (visited + 1))
        )
    )

validateAndPlanGraph :: B.Builder -> Int -> [J.Json] -> Either String GraphPlan
validateAndPlanGraph b jobsLimit jobs =
  let count = S.length jobs
   in if (jobsLimit < 1) || ((jobsLimit > 100000) || (count > 100000))
        then Left "build plan exceeds scheduler job or task limits"
        else
          let indexResult =
                S.foldlStrict
                  ( \acc row ->
                      case acc of
                        Left err -> Left err
                        Right (idx, byId, idxMap, budget) ->
                          let identity = jobId row
                           in if eqString identity "" || Map.member compareString identity byId
                                then Left ("empty or duplicate build task ID: " ++ identity)
                                else
                                  let nextById = Map.insert compareString identity row byId
                                      nextIdx = Map.insert compareString identity idx idxMap
                                      nextBudget = budget + jobCommandBudget row
                                   in seq
                                        nextById
                                        ( seq
                                            nextIdx
                                            (seq nextBudget (Right (idx + 1, nextById, nextIdx, nextBudget)))
                                        )
                  )
                  (Right (0, Map.empty, Map.empty, 0))
                  jobs
           in case indexResult of
                Left err -> Left err
                Right (_, byId, idxMap, budget) ->
                  let edgesResult =
                        S.foldlStrict
                          ( \acc row ->
                              case acc of
                                Left err -> Left err
                                Right (depOf, inDeg) ->
                                  let identity = jobId row
                                      deps = J.getStrings "dependencies" row
                                      checked =
                                        S.foldlStrict
                                          ( \dAcc dep ->
                                              case dAcc of
                                                Left err -> Left err
                                                Right (seen, dm) ->
                                                  if S.not (Map.member compareString dep byId)
                                                    || (eqString dep identity || Set.member compareString dep seen)
                                                    then Left ("invalid build dependency " ++ (dep ++ (" for " ++ identity)))
                                                    else
                                                      let prev = Map.findWithDefault compareString [] dep dm
                                                          nextDm = Map.insert compareString dep (identity : prev) dm
                                                          nextSeen = Set.insert compareString dep seen
                                                       in seq nextDm (seq nextSeen (Right (nextSeen, nextDm)))
                                          )
                                          (Right (Set.empty, depOf))
                                          deps
                                   in case checked of
                                        Left err -> Left err
                                        Right (_, nextDepOf) ->
                                          let nextInDeg = Map.insert compareString identity (S.length deps) inDeg
                                           in seq nextInDeg (Right (nextDepOf, nextInDeg))
                          )
                          (Right (Map.empty, Map.empty))
                          jobs
                   in case edgesResult of
                        Left err -> Left err
                        Right (depOfRev, inDeg) ->
                          let depOf =
                                S.foldlStrict
                                  ( \m (k, vs) ->
                                      let ordered = S.reverse vs
                                       in seq ordered (Map.insert compareString k ordered m)
                                  )
                                  Map.empty
                                  (Map.toList depOfRev)
                              initialReady =
                                mapStrict
                                  jobId
                                  (filterStrict (\row -> Map.findWithDefault compareString 0 (jobId row) inDeg == 0) jobs)
                              (revTopo, visited) = kahnLoop depOf inDeg (qFromList initialReady) [] 0
                           in if visited /= count
                                then Left "cyclic build plan dependency"
                                else
                                  let priorities =
                                        S.foldlStrict
                                          ( \pm identity ->
                                              let row = Map.get compareString identity byId
                                                  base = jobBaseWeight b row
                                                  children = Map.findWithDefault compareString [] identity depOf
                                                  maxChild =
                                                    S.foldlStrict
                                                      (\best c -> S.max best (Map.findWithDefault compareString 0 c pm))
                                                      0
                                                      children
                                                  weight = base + maxChild
                                               in seq weight (Map.insert compareString identity weight pm)
                                          )
                                          Map.empty
                                          revTopo
                                      requiredRetained = S.max 1 budget
                                   in if requiredRetained > 100000
                                        then Left "build plan command budget exceeds supervisor slot limit"
                                        else Right (GraphPlan byId idxMap depOf inDeg priorities requiredRetained)

-- Iterative transitive blocked/cancelled propagation: O((V + E) log V) comparisons (8 MiB stack safe).
propagateBlockedBfs ::
  Map String [String] ->
  StrictQueue String ->
  Set String ->
  Map String J.Json ->
  Map String J.Json
propagateBlockedBfs depOf queue blockedSet taskStates =
  seq
    blockedSet
    ( seq
        taskStates
        ( case qPop queue of
            Nothing -> taskStates
            Just (u, restQueue) ->
              let children = Map.findWithDefault compareString [] u depOf
                  (nextBlocked, nextTasks, pushed) =
                    S.foldlStrict
                      ( \(bSet, tMap, accPush) v ->
                          if Map.member compareString v tMap || Set.member compareString v bSet
                            then (bSet, tMap, accPush)
                            else
                              let bSet2 = Set.insert compareString v bSet
                                  tMap2 = Map.insert compareString v (taskJson v "blocked" 125 0 0) tMap
                               in seq bSet2 (seq tMap2 (bSet2, tMap2, v : accPush))
                      )
                      (blockedSet, taskStates, [])
                      children
                  nextQueue = qPushList (S.reverse pushed) restQueue
               in seq nextQueue (propagateBlockedBfs depOf nextQueue nextBlocked nextTasks)
        )
    )

propagateBlockedGraph ::
  [J.Json] ->
  Map String [String] ->
  Map String J.Json ->
  Map String J.Json
propagateBlockedGraph jobs depOf taskStates =
  let seeds =
        mapMaybeStrict
          ( \row ->
              let identity = jobId row
               in case Map.lookup compareString identity taskStates of
                    Just entry ->
                      let st = J.getText "state" "" entry
                       in if eqString st "failed" || (eqString st "cancelled" || eqString st "blocked")
                            then Just identity
                            else Nothing
                    Nothing -> Nothing
          )
          jobs
      seedSet = Set.fromList compareString seeds
      withBlocked = propagateBlockedBfs depOf (qFromList seeds) seedSet taskStates
   in S.foldlStrict
        ( \tMap row ->
            let identity = jobId row
             in if Map.member compareString identity tMap
                  then tMap
                  else Map.insert compareString identity (taskJson identity "cancelled" 125 0 0) tMap
        )
        withBlocked
        jobs

data ActiveJob
  = ActiveJob
      String
      B.Builder
      Int
      Int
      [(String, Int)]
      [String]
      Int
      Int
      Int
      Int
      Int

activeJobId :: ActiveJob -> String
activeJobId (ActiveJob identity _ _ _ _ _ _ _ _ _ _) = identity

data WaitLocalLock
  = WaitLocalLock String String String (IO (B.BuildStep J.Json))

data WaitExtLock
  = WaitExtLock String String String (IO (B.BuildStep J.Json)) Int Int

data RunningCmd
  = RunningCmd String ProcHandle (B.CommandOutcome -> IO (B.BuildStep J.Json))

data ConcEnv
  = ConcEnv
      B.Builder
      String
      String
      String
      Int
      Int
      Int
      Int
      GraphPlan

data ConcState
  = ConcState
      (Map String Int)
      [String]
      (Map String ActiveJob)
      (StrictQueue (String, B.BuildStep J.Json))
      (StrictQueue (String, B.BuildStep J.Json))
      (Map String (String, Int, StrictQueue WaitLocalLock))
      [WaitExtLock]
      (Map String RunningCmd)
      (Map String J.Json)
      (Map String J.Json)
      (Map String J.Json)
      (Map String Int)
      Int
      Int
      Int
      Int
      Int
      Bool
      Bool

forceConcState :: ConcState -> ()
forceConcState (ConcState a b aJobs c c2 d e f g h i j k l m n o p q) =
  seq
    a
    ( seq
        b
        ( seq
            aJobs
            ( seq
                c
                ( seq
                    c2
                    ( seq
                        d
                        ( seq
                            e
                            ( seq
                                f
                                ( seq
                                    g
                                    ( seq
                                        h
                                        ( seq
                                            i
                                            ( seq
                                                j
                                                (seq k (seq l (seq m (seq n (seq o (seq p (seq q ())))))))
                                            )
                                        )
                                    )
                                )
                            )
                        )
                    )
                )
            )
        )
    )

pickBestReady ::
  Map String Int ->
  Map String Int ->
  [String] ->
  Maybe (String, [String])
pickBestReady priorities planIndex ready =
  case ready of
    [] -> Nothing
    first : rest ->
      let better candidate incumbent =
            let cp = Map.findWithDefault compareString 0 candidate priorities
                ip = Map.findWithDefault compareString 0 incumbent priorities
             in if cp /= ip
                  then cp > ip
                  else
                    Map.findWithDefault compareString 0 candidate planIndex
                      < Map.findWithDefault compareString 0 incumbent planIndex
          best = S.foldlStrict (\acc x -> if better x acc then x else acc) first rest
          remaining = filterStrict (\x -> S.not (eqString x best)) ready
       in Just (best, remaining)

cleanupActiveJobResources ::
  ActiveJob ->
  Map String (String, Int, StrictQueue WaitLocalLock) ->
  Bool ->
  IO (Map String (String, Int, StrictQueue WaitLocalLock), [(String, B.BuildStep J.Json)], Bool)
cleanupActiveJobResources (ActiveJob _ w _ _ heldLocks dirs _ _ _ _ _) localLocks wakeWaiters = do
  dirClean <- O.catchAnyFatal (B.cleanupDirsSerial w dirs)
  let dirErr = case dirClean of Left _ -> True; Right () -> False
  (nextLocks, woken, lockErr) <- releaseJobLocks heldLocks localLocks wakeWaiters [] False
  ioReturn (nextLocks, woken, dirErr || lockErr)

releaseJobLocks ::
  [(String, Int)] ->
  Map String (String, Int, StrictQueue WaitLocalLock) ->
  Bool ->
  [(String, B.BuildStep J.Json)] ->
  Bool ->
  IO (Map String (String, Int, StrictQueue WaitLocalLock), [(String, B.BuildStep J.Json)], Bool)
releaseJobLocks held localLocks wakeWaiters accWoken hadErr =
  case held of
    [] -> ioReturn (localLocks, S.reverse accWoken, hadErr)
    (lockPath, fd) : rest -> do
      rel <- O.catchAnyFatal (releaseFileLock fd)
      let errNow = hadErr || case rel of Left _ -> True; Right () -> False
      let (nextMap, pushed) =
            case Map.lookup compareString lockPath localLocks of
              Nothing -> (localLocks, accWoken)
              Just (_, _, waitersQ) ->
                let pruned = Map.delete compareString lockPath localLocks
                    resumed =
                      if wakeWaiters
                        then
                          S.foldlStrict
                            ( \acc (WaitLocalLock wId wLock wDest wCont) ->
                                (wId, B.StepLock wLock wDest wCont) : acc
                            )
                            accWoken
                            (qToList waitersQ)
                        else accWoken
                 in (pruned, resumed)
      releaseJobLocks rest nextMap wakeWaiters pushed errNow

errorMessageText :: O.CaughtError -> String
errorMessageText caught =
  case caught of
    O.FatalError message -> ("mlfpkg: " ++ (message ++ "\n"))
    O.RawIOError err -> (textFromChars (ioeGetErrorString err) ++ "\n")

effectiveStatsExit :: ProcStats -> Int
effectiveStatsExit (ProcStats kind code _ cleanup _ _ _ _ _) =
  if kind == 3
    then 124
    else
      if kind == 2
        then 125
        else
          if kind == 1
            then if code == 127 then 127 else 126
            else if cleanup /= 0 && code == 0 then 126 else code

cancelScopeIfNeeded :: String -> Bool -> Map String RunningCmd -> IO (Bool, Bool)
cancelScopeIfNeeded scopeId alreadyCancelled inFlight =
  if S.not alreadyCancelled && (Map.size inFlight > 0)
    then do
      res <- cancelSupervisorScope scopeId 125
      case res of
        Right () -> ioReturn (True, False)
        Left _ -> ioReturn (True, True)
    else ioReturn (alreadyCancelled, False)

recordFailedActiveJob ::
  ConcEnv ->
  ActiveJob ->
  Int ->
  String ->
  ConcState ->
  IO ConcState
recordFailedActiveJob (ConcEnv _ directory _ scopeId _ t0 _ _ _) job@(ActiveJob identity w startedMs _ _ _ pid cpuUs peakRss aggRss _) exitCode errMsg (ConcState remDeps ready activeJobs resumable deferred localLocks extWaiters inFlight doneRes doneRep tasks finMs maxPar lastSample peakRssScope firstFail lastEnd cleanFail scopeCancelled) = do
  -- P1-1: Cancel sibling subprocesses BEFORE flushing reports, writing stderr,
  -- or cleaning work directories so failure propagation is immediate.
  (nextCancelled, cancelErr) <-
    if firstFail == 0
      then cancelScopeIfNeeded scopeId scopeCancelled inFlight
      else ioReturn (scopeCancelled, False)
  e0 <- supervisorClockMs
  let finishedMs = S.max startedMs (e0 - t0)
  repRes <- O.catchAnyFatal (B.flushAndReadReport w)
  let nextDoneRep =
        case repRes of
          Right rep -> Map.insert compareString identity rep doneRep
          Left _ -> doneRep
  _ <- O.catchAnyFatal (O.writeAtomic (jobDirectory directory identity ++ "/worker.stderr") errMsg)
  (nextLocks, _, cleanErr) <- cleanupActiveJobResources job localLocks False
  let taskRow = taskJsonStats identity "failed" exitCode pid startedMs finishedMs cpuUs peakRss aggRss
      nextTasks = Map.insert compareString identity taskRow tasks
      nextActive = Map.delete compareString identity activeJobs
      nextFail = if firstFail == 0 then exitCode else firstFail
      nextEnd = S.max lastEnd finishedMs
      nextCleanFail = cleanFail || (cleanErr || cancelErr)
  ioReturn
    ( ConcState
        remDeps
        ready
        nextActive
        resumable
        deferred
        nextLocks
        extWaiters
        inFlight
        doneRes
        nextDoneRep
        nextTasks
        finMs
        maxPar
        lastSample
        peakRssScope
        nextFail
        nextEnd
        nextCleanFail
        nextCancelled
    )

applyCompletedCommand ::
  ConcEnv ->
  ProcHandle ->
  ProcStats ->
  ConcState ->
  IO ConcState
applyCompletedCommand env@(ConcEnv _ _ _ scopeId _ _ _ _ _) handle stats@(ProcStats kind _ _ cleanup _ statsPid statsRss statsAggRss statsCpuUs) st@(ConcState remDeps ready activeJobs resumable deferred localLocks extWaiters inFlight doneRes doneRep tasks finMs maxPar lastSample peakRssScope firstFail lastEnd cleanFail scopeCancelled) =
  let key = procHandleKey handle
   in case Map.lookup compareString key inFlight of
        Nothing -> ioReturn st
        Just (RunningCmd identity _ onDone) ->
          case Map.lookup compareString identity activeJobs of
            Nothing ->
              ioReturn
                ( ConcState
                    remDeps
                    ready
                    activeJobs
                    resumable
                    deferred
                    localLocks
                    extWaiters
                    (Map.delete compareString key inFlight)
                    doneRes
                    doneRep
                    tasks
                    finMs
                    maxPar
                    lastSample
                    peakRssScope
                    firstFail
                    lastEnd
                    (cleanFail || cleanup /= 0)
                    scopeCancelled
                )
            Just (ActiveJob _ w startedMs deadlineMs held dirs pid cpuUs peakRss aggRss _) ->
              let nextInFlight = Map.delete compareString key inFlight
                  nextPid = if pid == 0 && statsPid > 0 then statsPid else pid
                  nextCpu = cpuUs + statsCpuUs
                  nextPeakRss = S.max peakRss statsRss
                  nextAggRss = S.max aggRss statsAggRss
                  effExit = effectiveStatsExit stats
                  hadCleanupErr = cleanup /= 0
                  updatedJob =
                    ActiveJob identity w startedMs deadlineMs held dirs nextPid nextCpu nextPeakRss nextAggRss effExit
                  nextActive = Map.insert compareString identity updatedJob activeJobs
                  unblockedResumable = qPushList (qToList deferred) resumable
               in if effExit == 0
                    then
                      ioReturn
                        ( ConcState
                            remDeps
                            ready
                            nextActive
                            (qPush (identity, B.StepIO (onDone (B.CommandOutcome 0))) unblockedResumable)
                            qEmpty
                            localLocks
                            extWaiters
                            nextInFlight
                            doneRes
                            doneRep
                            tasks
                            finMs
                            maxPar
                            lastSample
                            peakRssScope
                            firstFail
                            lastEnd
                            (cleanFail || hadCleanupErr)
                            scopeCancelled
                        )
                    else
                      if kind == 2
                        then do
                          -- P1-1: Cancelled command (MLF_PROCESS_CANCELLED) must
                          -- be recorded as cancelled (125), never failed.
                          e0 <- supervisorClockMs
                          let ConcEnv _ _ _ _ _ t0 _ _ _ = env
                              finishedMs = S.max startedMs (e0 - t0)
                          (nextLocks, _, cleanErr) <- cleanupActiveJobResources updatedJob localLocks False
                          let taskRow = taskJsonStats identity "cancelled" 125 nextPid startedMs finishedMs nextCpu nextPeakRss nextAggRss
                              nextFail = if firstFail == 0 then 125 else firstFail
                          ioReturn
                            ( ConcState
                                remDeps
                                ready
                                (Map.delete compareString identity activeJobs)
                                unblockedResumable
                                qEmpty
                                nextLocks
                                extWaiters
                                nextInFlight
                                doneRes
                                doneRep
                                (Map.insert compareString identity taskRow tasks)
                                finMs
                                maxPar
                                lastSample
                                peakRssScope
                                nextFail
                                (S.max lastEnd finishedMs)
                                (cleanFail || (hadCleanupErr || cleanErr))
                                True
                            )
                        else do
                          -- P1-1: Cancel remaining in-flight children BEFORE running onDone
                          -- logging/flushing or cleanup.
                          (nextCancelled, cancelErr) <-
                            if firstFail == 0
                              then cancelScopeIfNeeded scopeId scopeCancelled nextInFlight
                              else ioReturn (scopeCancelled, False)
                          let baseState =
                                ConcState
                                  remDeps
                                  ready
                                  nextActive
                                  unblockedResumable
                                  qEmpty
                                  localLocks
                                  extWaiters
                                  nextInFlight
                                  doneRes
                                  doneRep
                                  tasks
                                  finMs
                                  maxPar
                                  lastSample
                                  peakRssScope
                                  firstFail
                                  lastEnd
                                  (cleanFail || (hadCleanupErr || cancelErr))
                                  nextCancelled
                          -- Run onDone on nonzero exit so captureStep records the
                          -- failing command row and durable stdout/stderr logs.
                          logged <- O.catchAnyFatal (onDone (B.CommandOutcome effExit))
                          let errMsg =
                                case logged of
                                  Left caught -> errorMessageText caught
                                  Right _ ->
                                    if kind == 3
                                      then "mlfpkg: build action timed out (124)\n"
                                      else
                                        if hadCleanupErr
                                          then "mlfpkg: process cleanup failed (126)\n"
                                          else "mlfpkg: build command failed (" ++ (showInt effExit ++ ")\n")
                          recordFailedActiveJob env updatedJob effExit errMsg baseState

drainCompletedEvents :: ConcEnv -> ConcState -> IO ConcState
drainCompletedEvents env@(ConcEnv _ _ _ scopeId _ _ _ _ _) st =
  let ConcState _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ firstFail _ _ scopeCancelled = st
   in if (firstFail /= 0) || scopeCancelled
        then drainCancelledEvents env st
        else do
          polled <- pollStats scopeId
          case polled of
            Right Nothing -> ioReturn st
            Right (Just (handle, stats)) -> do
              nextSt <- applyCompletedCommand env handle stats st
              case forceConcState nextSt of
                () -> drainCompletedEvents env nextSt
            Left (code, msg) -> do
              let ConcState remDeps ready activeJobs resumable deferred localLocks extWaiters inFlight doneRes doneRep tasks finMs maxPar lastSample peakRssScope _ lastEnd _ _ = st
                  nextFail = 126
              putErr ("mlfpkg: process supervisor poll error (" ++ (showInt code ++ ("): " ++ (msg ++ "\n"))))
              ioReturn
                ( ConcState
                    remDeps
                    ready
                    activeJobs
                    resumable
                    deferred
                    localLocks
                    extWaiters
                    inFlight
                    doneRes
                    doneRep
                    tasks
                    finMs
                    maxPar
                    lastSample
                    peakRssScope
                    nextFail
                    lastEnd
                    True
                    scopeCancelled
                )

-- Independent P0-1 triple verification of a succeeded job BEFORE unlocking its
-- dependents: verify in-memory result == result.json.result, in-memory report
-- == result.json.report == disk build-report.json, and checkedArtifactWith.
publishAndVerifyJob ::
  B.Builder ->
  String ->
  String ->
  J.Json ->
  Map String J.Json ->
  Map String J.Json ->
  B.Builder ->
  J.Json ->
  IO (J.Json, J.Json)
publishAndVerifyJob b directory invocation row doneRes doneRep w result = do
  let identity = jobId row
  report <- B.flushAndReadReport w
  J.write
    (resultPath directory identity)
    ( B.info
        [ ("complete", J.Boolean True),
          ("id", J.str identity),
          ("invocation_id", J.str invocation),
          ("result", result),
          ("report", report)
        ]
    )
  (diskRes, embeddedRep) <- readVerifiedJobReceipt directory invocation identity
  let diskReportPath = jobDirectory directory identity ++ "/build-report.json"
  diskPresent <- fileExists diskReportPath
  O.require diskPresent ("missing worker build-report: " ++ identity)
  diskRep <- J.read diskReportPath
  O.require
    (J.equal result diskRes && (J.equal report embeddedRep && J.equal diskRep embeddedRep))
    ("worker build-report mismatch: " ++ identity)
  _ <- checkedArtifactWith b identity diskRes
  let lookupDone depId =
        case Map.lookup compareString depId doneRes of
          Just prev -> ioReturn (prev, Map.lookup compareString depId doneRep)
          Nothing -> O.fatal ("missing verified predecessor for native verification: " ++ depId)
  verifyPipelinedJobRowWith b lookupDone row diskRes (Just embeddedRep)
  ioReturn (diskRes, embeddedRep)

stepJobUntilYield ::
  ConcEnv ->
  ActiveJob ->
  B.BuildStep J.Json ->
  ConcState ->
  IO ConcState
stepJobUntilYield env@(ConcEnv b directory invocation scopeId jobsLimit t0 _ totalDeadlineMs (GraphPlan jobById _ depOf _ _ _)) job@(ActiveJob identity w startedMs deadlineMs held dirs pid cpuUs peakRss aggRss lastExit) step st@(ConcState remDeps ready activeJobs resumable deferred localLocks extWaiters inFlight doneRes doneRep tasks finMs maxPar lastSample peakRssScope firstFail lastEnd cleanFail scopeCancelled) =
  -- P1-2: Always register or pop temporary cleanup directories BEFORE checking
  -- the deadline so a newly created work directory can never leak on timeout.
  case step of
    B.StepPushCleanup dir next -> do
      let updatedJob = ActiveJob identity w startedMs deadlineMs held (dir : dirs) pid cpuUs peakRss aggRss lastExit
          nextActive = Map.insert compareString identity updatedJob activeJobs
          stReg =
            ConcState remDeps ready nextActive resumable deferred localLocks extWaiters inFlight doneRes doneRep tasks finMs maxPar lastSample peakRssScope firstFail lastEnd cleanFail scopeCancelled
      nowMs <- supervisorClockMs
      if (nowMs >= deadlineMs) || (nowMs >= totalDeadlineMs)
        then recordFailedActiveJob env updatedJob 124 "mlfpkg: build action deadline exceeded (124)\n" stReg
        else do
          outcome <- O.catchAnyFatal next
          case outcome of
            Right nextStep ->
              case forceConcState stReg of
                () -> stepJobUntilYield env updatedJob nextStep stReg
            Left caught -> do
              let failCode = if lastExit /= 0 then lastExit else 1
              recordFailedActiveJob env updatedJob failCode (errorMessageText caught) stReg
    B.StepPopCleanup dir next -> do
      let nextDirs = filterStrict (\d -> S.not (eqString d dir)) dirs
          updatedJob = ActiveJob identity w startedMs deadlineMs held nextDirs pid cpuUs peakRss aggRss lastExit
          nextActive = Map.insert compareString identity updatedJob activeJobs
          stPop =
            ConcState remDeps ready nextActive resumable deferred localLocks extWaiters inFlight doneRes doneRep tasks finMs maxPar lastSample peakRssScope firstFail lastEnd cleanFail scopeCancelled
      nowMs <- supervisorClockMs
      if (nowMs >= deadlineMs) || (nowMs >= totalDeadlineMs)
        then recordFailedActiveJob env updatedJob 124 "mlfpkg: build action deadline exceeded (124)\n" stPop
        else do
          outcome <- O.catchAnyFatal next
          case outcome of
            Right nextStep ->
              case forceConcState stPop of
                () -> stepJobUntilYield env updatedJob nextStep stPop
            Left caught -> do
              let failCode = if lastExit /= 0 then lastExit else 1
              recordFailedActiveJob env updatedJob failCode (errorMessageText caught) stPop
    _ -> do
      nowMs <- supervisorClockMs
      let remMs = S.min (deadlineMs - nowMs) (totalDeadlineMs - nowMs)
      if remMs <= 0
        then recordFailedActiveJob env job 124 "mlfpkg: build action deadline exceeded (124)\n" st
        else case step of
          B.StepPushCleanup _ _ -> ioReturn st
          B.StepPopCleanup _ _ -> ioReturn st
          B.StepDone result -> do
            let selectedRow = Map.get compareString identity jobById
            verified <- O.catchAnyFatal (publishAndVerifyJob b directory invocation selectedRow doneRes doneRep w result)
            case verified of
              Left caught -> do
                let failCode = if lastExit /= 0 then lastExit else 1
                recordFailedActiveJob env job failCode (errorMessageText caught) st
              Right (verifiedRes, verifiedRep) -> do
                e0 <- supervisorClockMs
                -- P1-2: Recheck monotonic deadline BEFORE committing success or
                -- releasing downstream dependents.
                if (e0 >= deadlineMs) || (e0 >= totalDeadlineMs)
                  then recordFailedActiveJob env job 124 "mlfpkg: build action deadline exceeded (124)\n" st
                  else do
                    let finishedMs = S.max startedMs (e0 - t0)
                    (nextLocks, woken, cleanErr) <- cleanupActiveJobResources job localLocks True
                    if cleanErr
                      then
                        recordFailedActiveJob
                          env
                          (ActiveJob identity w startedMs deadlineMs [] [] pid cpuUs peakRss aggRss 126)
                          126
                          "mlfpkg: cleanup failed after action completion\n"
                          ( ConcState
                              remDeps
                              ready
                              activeJobs
                              resumable
                              deferred
                              nextLocks
                              extWaiters
                              inFlight
                              doneRes
                              doneRep
                              tasks
                              finMs
                              maxPar
                              lastSample
                              peakRssScope
                              firstFail
                              lastEnd
                              True
                              scopeCancelled
                          )
                      else
                        let children = Map.findWithDefault compareString [] identity depOf
                            (nextRemDeps, newlyReady) =
                              S.foldlStrict
                                ( \(dm, rq) child ->
                                    let d = Map.findWithDefault compareString 0 child dm - 1
                                        dm2 = Map.insert compareString child d dm
                                     in if d == 0
                                          then seq dm2 (dm2, child : rq)
                                          else seq dm2 (dm2, rq)
                                )
                                (remDeps, ready)
                                children
                            taskRow = taskJsonStats identity "succeeded" 0 pid startedMs finishedMs cpuUs peakRss aggRss
                            nextActive = Map.delete compareString identity activeJobs
                            nextMaxPar = S.min jobsLimit (S.max maxPar (S.max 1 (Map.size activeJobs)))
                         in ioReturn
                              ( ConcState
                                  nextRemDeps
                                  newlyReady
                                  nextActive
                                  (qPushList woken resumable)
                                  deferred
                                  nextLocks
                                  extWaiters
                                  inFlight
                                  (Map.insert compareString identity verifiedRes doneRes)
                                  (Map.insert compareString identity verifiedRep doneRep)
                                  (Map.insert compareString identity taskRow tasks)
                                  (Map.insert compareString identity finishedMs finMs)
                                  nextMaxPar
                                  lastSample
                                  peakRssScope
                                  firstFail
                                  (S.max lastEnd finishedMs)
                                  cleanFail
                                  scopeCancelled
                              )
          B.StepIO action -> do
            outcome <- O.catchAnyFatal action
            case outcome of
              Right nextStep ->
                case forceConcState st of
                  () -> stepJobUntilYield env job nextStep st
              Left caught -> do
                let failCode = if lastExit /= 0 then lastExit else 1
                recordFailedActiveJob env job failCode (errorMessageText caught) st
          B.StepLock lockPath cacheDest next ->
            case Map.lookup compareString lockPath localLocks of
              Just (ownerId, ownerFd, waitersQ) ->
                -- Coalesce local waiters by canonical lock key; activeJobs
                -- retains the waiter independently so failure never drops it.
                let nextLocks =
                      Map.insert
                        compareString
                        lockPath
                        (ownerId, ownerFd, qPush (WaitLocalLock identity lockPath cacheDest next) waitersQ)
                        localLocks
                 in ioReturn
                      ( ConcState
                          remDeps
                          ready
                          activeJobs
                          resumable
                          deferred
                          nextLocks
                          extWaiters
                          inFlight
                          doneRes
                          doneRep
                          tasks
                          finMs
                          maxPar
                          lastSample
                          peakRssScope
                          firstFail
                          lastEnd
                          cleanFail
                          scopeCancelled
                      )
              Nothing -> do
                locked <- O.catchAnyFatal (tryAcquireLockNonBlocking lockPath)
                case locked of
                  Left caught -> recordFailedActiveJob env job 126 (errorMessageText caught) st
                  Right (Left _) ->
                    -- External process holds the lock; back off without blocking
                    -- reaping of active subprocesses.
                    let waiter = WaitExtLock identity lockPath cacheDest next (nowMs + 5) 5
                     in ioReturn
                          ( ConcState
                              remDeps
                              ready
                              activeJobs
                              resumable
                              deferred
                              localLocks
                              (waiter : extWaiters)
                              inFlight
                              doneRes
                              doneRep
                              tasks
                              finMs
                              maxPar
                              lastSample
                              peakRssScope
                              firstFail
                              lastEnd
                              cleanFail
                              scopeCancelled
                          )
                  Right (Right fd) -> do
                    let nextLocks = Map.insert compareString lockPath (identity, fd, qEmpty) localLocks
                        updatedJob = ActiveJob identity w startedMs deadlineMs ((lockPath, fd) : held) dirs pid cpuUs peakRss aggRss lastExit
                        nextActive = Map.insert compareString identity updatedJob activeJobs
                        nextSt =
                          ConcState
                            remDeps
                            ready
                            nextActive
                            resumable
                            deferred
                            nextLocks
                            extWaiters
                            inFlight
                            doneRes
                            doneRep
                            tasks
                            finMs
                            maxPar
                            lastSample
                            peakRssScope
                            firstFail
                            lastEnd
                            cleanFail
                            scopeCancelled
                    -- P0-2: Evict cached proofs for cacheDest on EVERY OS lock
                    -- acquisition (first-try AND retry) so external updates
                    -- between unlocks never match stale cache entries.
                    evictOutcome <-
                      O.catchAnyFatal
                        (if eqString cacheDest "" then ioReturn () else B.evictCachePrefix w cacheDest)
                    case evictOutcome of
                      Left caught -> recordFailedActiveJob env updatedJob 126 (errorMessageText caught) nextSt
                      Right () -> do
                        outcome <- O.catchAnyFatal next
                        case outcome of
                          Right nextStep ->
                            case forceConcState nextSt of
                              () -> stepJobUntilYield env updatedJob nextStep nextSt
                          Left caught -> do
                            let failCode = if lastExit /= 0 then lastExit else 1
                            recordFailedActiveJob env updatedJob failCode (errorMessageText caught) nextSt
          B.StepUnlock lockPath next ->
            case B.popLockEntry lockPath held of
              Nothing ->
                recordFailedActiveJob env job 126 ("mlfpkg: unbalanced cache lock release: " ++ (lockPath ++ "\n")) st
              Just (fd, restHeld) -> do
                rel <- O.catchAnyFatal (releaseFileLock fd)
                case rel of
                  Left caught ->
                    let updatedJob = ActiveJob identity w startedMs deadlineMs restHeld dirs pid cpuUs peakRss aggRss 126
                     in recordFailedActiveJob
                          env
                          updatedJob
                          126
                          (errorMessageText caught)
                          ( ConcState
                              remDeps
                              ready
                              (Map.insert compareString identity updatedJob activeJobs)
                              resumable
                              deferred
                              (Map.delete compareString lockPath localLocks)
                              extWaiters
                              inFlight
                              doneRes
                              doneRep
                              tasks
                              finMs
                              maxPar
                              lastSample
                              peakRssScope
                              firstFail
                              lastEnd
                              True
                              scopeCancelled
                          )
                  Right () -> do
                    let (nextLocks, woken) =
                          case Map.lookup compareString lockPath localLocks of
                            Nothing -> (localLocks, [])
                            Just (_, _, waitersQ) ->
                              ( Map.delete compareString lockPath localLocks,
                                mapStrict (\(WaitLocalLock wId wLock wDest wCont) -> (wId, B.StepLock wLock wDest wCont)) (qToList waitersQ)
                              )
                        updatedJob = ActiveJob identity w startedMs deadlineMs restHeld dirs pid cpuUs peakRss aggRss lastExit
                        nextActive = Map.insert compareString identity updatedJob activeJobs
                        nextSt =
                          ConcState
                            remDeps
                            ready
                            nextActive
                            (qPushList woken resumable)
                            deferred
                            nextLocks
                            extWaiters
                            inFlight
                            doneRes
                            doneRep
                            tasks
                            finMs
                            maxPar
                            lastSample
                            peakRssScope
                            firstFail
                            lastEnd
                            cleanFail
                            scopeCancelled
                    outcome <- O.catchAnyFatal next
                    case outcome of
                      Right nextStep ->
                        case forceConcState nextSt of
                          () -> stepJobUntilYield env updatedJob nextStep nextSt
                      Left caught -> do
                        let failCode = if lastExit /= 0 then lastExit else 1
                        recordFailedActiveJob env updatedJob failCode (errorMessageText caught) nextSt
          B.StepCommand (B.CommandSpec cwd argv input output errors) onDone -> do
            -- Drain any completion observed immediately prior to submission, and
            -- submit via atomic submit-if-clean so an intervening failure/timeout
            -- refuses admission without launching the new command.
            prePoll <- pollStats scopeId
            case prePoll of
              Right (Just (handle, stats)) -> do
                afterEvent <- applyCompletedCommand env handle stats st
                let ConcState rd rq aj rs df ll ew inf dr dp ts fm mp ls pr ff le cf sc = afterEvent
                ioReturn (ConcState rd rq aj (qPush (identity, step) rs) df ll ew inf dr dp ts fm mp ls pr ff le cf sc)
              Left (code, msg) ->
                recordFailedActiveJob env job 126 ("mlfpkg: supervisor poll failed (" ++ (showInt code ++ ("): " ++ (msg ++ "\n")))) st
              Right Nothing -> do
                let effDeadlineMs = S.min deadlineMs totalDeadlineMs
                submitted <- O.catchAnyFatal (submitSupervisedUntil scopeId cwd argv input output errors effDeadlineMs)
                case submitted of
                  Left caught ->
                    recordFailedActiveJob env job 126 (errorMessageText caught) st
                  Right (Left (10, _)) ->
                    -- P1-3: Absolute monotonic deadline elapsed before or during
                    -- argument/FFI packaging or spec copy; supervisor refused launch.
                    recordFailedActiveJob env job 124 "mlfpkg: build action deadline exceeded (124)\n" st
                  Right (Left (8, _)) ->
                    -- Atomic submit-if-clean-until saw an unread event or stopping
                    -- child during its pump and refused to launch; requeue
                    -- and let concurrentLoop drain events before deciding.
                    ioReturn
                      ( ConcState
                          remDeps
                          ready
                          activeJobs
                          (qPush (identity, step) resumable)
                          deferred
                          localLocks
                          extWaiters
                          inFlight
                          doneRes
                          doneRep
                          tasks
                          finMs
                          maxPar
                          lastSample
                          peakRssScope
                          firstFail
                          lastEnd
                          cleanFail
                          scopeCancelled
                      )
                  Right (Left (6, _)) ->
                    -- 16 MiB spec budget temporarily full; defer until an in-flight
                    -- command finishes and frees spec memory.
                    if Map.size inFlight > 0
                      then
                        ioReturn
                          ( ConcState
                              remDeps
                              ready
                              activeJobs
                              resumable
                              (qPush (identity, step) deferred)
                              localLocks
                              extWaiters
                              inFlight
                              doneRes
                              doneRep
                              tasks
                              finMs
                              maxPar
                              lastSample
                              peakRssScope
                              firstFail
                              lastEnd
                              cleanFail
                              scopeCancelled
                          )
                      else recordFailedActiveJob env job 126 "mlfpkg: process specification exceeds supervisor memory budget\n" st
                  Right (Left (code, msg)) ->
                    recordFailedActiveJob
                      env
                      job
                      126
                      ("mlfpkg: process submission failed (" ++ (showInt code ++ ("): " ++ (msg ++ "\n"))))
                      st
                  Right (Right handle) -> do
                    nowSample <- supervisorClockMs
                    let nextInFlight = Map.insert compareString (procHandleKey handle) (RunningCmd identity handle onDone) inFlight
                        nextMaxPar = S.min jobsLimit (S.max maxPar (Map.size activeJobs))
                    (nextSampleClock, nextPeakScope) <-
                      if nowSample - lastSample >= 50
                        then do
                          sampled <- sampleScopeMemory scopeId
                          case sampled of
                            Right (_, peak) -> ioReturn (nowSample, S.max peakRssScope peak)
                            Left _ -> ioReturn (nowSample, peakRssScope)
                        else ioReturn (lastSample, peakRssScope)
                    ioReturn
                      ( ConcState
                          remDeps
                          ready
                          activeJobs
                          resumable
                          deferred
                          localLocks
                          extWaiters
                          nextInFlight
                          doneRes
                          doneRep
                          tasks
                          finMs
                          nextMaxPar
                          nextSampleClock
                          nextPeakScope
                          firstFail
                          lastEnd
                          cleanFail
                          scopeCancelled
                      )

retryExternalLocks ::
  ConcEnv ->
  Int ->
  [WaitExtLock] ->
  [WaitExtLock] ->
  ConcState ->
  IO ConcState
retryExternalLocks env@(ConcEnv _ _ _ _ _ _ _ totalDeadlineMs _) nowMs pending kept st =
  case pending of
    [] ->
      let ConcState rd rq aj rs df ll _ inf dr dp ts fm mp ls pr ff le cf sc = st
       in ioReturn (ConcState rd rq aj rs df ll (S.reverse kept) inf dr dp ts fm mp ls pr ff le cf sc)
    waiter@(WaitExtLock identity lockPath cacheDest cont nextTry backoff) : rest ->
      let ConcState rd rq aj rs df ll _ inf dr dp ts fm mp ls pr ff le cf sc = st
       in case Map.lookup compareString identity aj of
            Nothing -> retryExternalLocks env nowMs rest kept st
            Just job@(ActiveJob _ w startedMs deadlineMs held dirs pid cpuUs peakRss aggRss lastExit) ->
              if (nowMs >= deadlineMs) || (nowMs >= totalDeadlineMs)
                then do
                  failedSt <-
                    recordFailedActiveJob
                      env
                      job
                      124
                      "mlfpkg: build action timed out waiting for cache lock (124)\n"
                      st
                  let ConcState rd2 rq2 aj2 rs2 df2 ll2 _ inf2 dr2 dp2 ts2 fm2 mp2 ls2 pr2 ff2 le2 cf2 sc2 = failedSt
                  ioReturn (ConcState rd2 rq2 aj2 rs2 df2 ll2 (S.append (S.reverse kept) rest) inf2 dr2 dp2 ts2 fm2 mp2 ls2 pr2 ff2 le2 cf2 sc2)
                else
                  if nowMs < nextTry
                    then retryExternalLocks env nowMs rest (waiter : kept) st
                    else case Map.lookup compareString lockPath ll of
                      Just (ownerId, ownerFd, lWaitersQ) ->
                        let nextLocks =
                              Map.insert
                                compareString
                                lockPath
                                (ownerId, ownerFd, qPush (WaitLocalLock identity lockPath cacheDest cont) lWaitersQ)
                                ll
                         in retryExternalLocks
                              env
                              nowMs
                              rest
                              kept
                              (ConcState rd rq aj rs df nextLocks [] inf dr dp ts fm mp ls pr ff le cf sc)
                      Nothing -> do
                        locked <- O.catchAnyFatal (tryAcquireLockNonBlocking lockPath)
                        case locked of
                          Left caught -> do
                            failedSt <- recordFailedActiveJob env job 126 (errorMessageText caught) st
                            let ConcState rd2 rq2 aj2 rs2 df2 ll2 _ inf2 dr2 dp2 ts2 fm2 mp2 ls2 pr2 ff2 le2 cf2 sc2 = failedSt
                            ioReturn (ConcState rd2 rq2 aj2 rs2 df2 ll2 (S.append (S.reverse kept) rest) inf2 dr2 dp2 ts2 fm2 mp2 ls2 pr2 ff2 le2 cf2 sc2)
                          Right (Left _) ->
                            let nextBackoff = S.min 50 (backoff * 2)
                                updated = WaitExtLock identity lockPath cacheDest cont (nowMs + nextBackoff) nextBackoff
                             in retryExternalLocks env nowMs rest (updated : kept) st
                          Right (Right fd) -> do
                            let nextLocks = Map.insert compareString lockPath (identity, fd, qEmpty) ll
                                updatedJob = ActiveJob identity w startedMs deadlineMs ((lockPath, fd) : held) dirs pid cpuUs peakRss aggRss lastExit
                                nextActive = Map.insert compareString identity updatedJob aj
                                stLocked = ConcState rd rq nextActive rs df nextLocks [] inf dr dp ts fm mp ls pr ff le cf sc
                            -- External process released the lock and may have updated
                            -- destination on disk; evict stale cache entries before re-checking.
                            evictOutcome <-
                              O.catchAnyFatal
                                (if eqString cacheDest "" then ioReturn () else B.evictCachePrefix w cacheDest)
                            case evictOutcome of
                              Left caught -> do
                                failedSt <- recordFailedActiveJob env updatedJob 126 (errorMessageText caught) stLocked
                                let ConcState rd2 rq2 aj2 rs2 df2 ll2 _ inf2 dr2 dp2 ts2 fm2 mp2 ls2 pr2 ff2 le2 cf2 sc2 = failedSt
                                ioReturn (ConcState rd2 rq2 aj2 rs2 df2 ll2 (S.append (S.reverse kept) rest) inf2 dr2 dp2 ts2 fm2 mp2 ls2 pr2 ff2 le2 cf2 sc2)
                              Right () ->
                                let nextSt = ConcState rd rq nextActive (qPush (identity, B.StepIO cont) rs) df nextLocks [] inf dr dp ts fm mp ls pr ff le cf sc
                                 in retryExternalLocks env nowMs rest kept nextSt

-- Sweep ALL non-in-flight started jobs (local lock waiters, external lock
-- waiters, deferred, resumable) for action deadline expiry on every tick, even
-- when all execution slots are occupied.
findExpiredNonRunning :: Int -> Map String ActiveJob -> Map String RunningCmd -> Maybe ActiveJob
findExpiredNonRunning nowMs activeJobs inFlight =
  let runningIds =
        S.foldlStrict
          (\acc (_, RunningCmd jobIdVal _ _) -> Set.insert compareString jobIdVal acc)
          Set.empty
          (Map.toList inFlight)
      scan xs =
        case xs of
          [] -> Nothing
          (identity, job@(ActiveJob _ _ _ dMs _ _ _ _ _ _ _)) : rest ->
            if S.not (Set.member compareString identity runningIds) && (nowMs >= dMs)
              then Just job
              else scan rest
   in scan (Map.toList activeJobs)

drainCancelledEvents :: ConcEnv -> ConcState -> IO ConcState
drainCancelledEvents env@(ConcEnv _ directory _ scopeId _ t0 _ _ _) st@(ConcState remDeps ready activeJobs resumable deferred localLocks extWaiters inFlight doneRes doneRep tasks finMs maxPar lastSample peakRssScope firstFail lastEnd cleanFail scopeCancelled) = do
  polled <- pollStats scopeId
  case polled of
    Right Nothing -> ioReturn st
    Right (Just (handle, stats@(ProcStats kind code _ cleanup _ statsPid statsRss statsAggRss statsCpuUs))) ->
      let key = procHandleKey handle
       in case Map.lookup compareString key inFlight of
            Nothing -> drainCancelledEvents env st
            Just (RunningCmd identity _ onDone) ->
              case Map.lookup compareString identity activeJobs of
                Nothing ->
                  let nextSt =
                        ConcState remDeps ready activeJobs resumable deferred localLocks extWaiters (Map.delete compareString key inFlight) doneRes doneRep tasks finMs maxPar lastSample peakRssScope firstFail lastEnd (cleanFail || cleanup /= 0) scopeCancelled
                   in case forceConcState nextSt of
                        () -> drainCancelledEvents env nextSt
                Just job@(ActiveJob _ w startedMs _ _ _ pid cpuUs peakRss aggRss _) -> do
                  e0 <- supervisorClockMs
                  let finishedMs = S.max startedMs (e0 - t0)
                      nextInFlight = Map.delete compareString key inFlight
                      nextActive = Map.delete compareString identity activeJobs
                      nextPid = if pid == 0 && statsPid > 0 then statsPid else pid
                      nextCpu = cpuUs + statsCpuUs
                      nextPeakRss = S.max peakRss statsRss
                      nextAggRss = S.max aggRss statsAggRss
                      effExit = effectiveStatsExit stats
                      -- P1-1: Single authoritative terminal state mapping under
                      -- cancellation: cancelled (kind==2) and interrupted 0-exit
                      -- mid-action sub-commands become cancelled/125; genuine
                      -- committed timeouts, launch errors, and non-zero exits
                      -- retain failed with their real exit code and logs.
                      realFailure =
                        (kind == 3)
                          || ( (kind == 1)
                                 || ((kind == 0) && ((code /= 0) || (cleanup /= 0)))
                             )
                      taskState = if realFailure then "failed" else "cancelled"
                      taskExit = if realFailure then effExit else 125
                  nextDoneRep <-
                    if realFailure
                      then do
                        logged <- O.catchAnyFatal (onDone (B.CommandOutcome effExit))
                        let errMsg =
                              case logged of
                                Left caught -> errorMessageText caught
                                Right _ ->
                                  if kind == 3
                                    then "mlfpkg: build action timed out (124)\n"
                                    else "mlfpkg: build command failed (" ++ (showInt effExit ++ ")\n")
                        repRes <- O.catchAnyFatal (B.flushAndReadReport w)
                        _ <- O.catchAnyFatal (O.writeAtomic (jobDirectory directory identity ++ "/worker.stderr") errMsg)
                        case repRes of
                          Right rep -> ioReturn (Map.insert compareString identity rep doneRep)
                          Left _ -> ioReturn doneRep
                      else ioReturn doneRep
                  (nextLocks, _, cleanErr) <- cleanupActiveJobResources job localLocks False
                  let taskRow = taskJsonStats identity taskState taskExit nextPid startedMs finishedMs nextCpu nextPeakRss nextAggRss
                      nextSt =
                        ConcState
                          remDeps
                          ready
                          nextActive
                          resumable
                          deferred
                          nextLocks
                          extWaiters
                          nextInFlight
                          doneRes
                          nextDoneRep
                          (Map.insert compareString identity taskRow tasks)
                          finMs
                          maxPar
                          lastSample
                          peakRssScope
                          firstFail
                          (S.max lastEnd finishedMs)
                          (cleanFail || (cleanErr || cleanup /= 0))
                          scopeCancelled
                  case forceConcState nextSt of
                    () -> drainCancelledEvents env nextSt
    Left _ ->
      ioReturn
        ( ConcState
            remDeps
            ready
            activeJobs
            resumable
            deferred
            localLocks
            extWaiters
            inFlight
            doneRes
            doneRep
            tasks
            finMs
            maxPar
            lastSample
            peakRssScope
            firstFail
            lastEnd
            True
            scopeCancelled
        )

cleanupJobsList ::
  [ActiveJob] ->
  Map String (String, Int, StrictQueue WaitLocalLock) ->
  Bool ->
  IO (Map String (String, Int, StrictQueue WaitLocalLock), Bool)
cleanupJobsList pendingJobs localLocks hadErr =
  case pendingJobs of
    [] -> ioReturn (localLocks, hadErr)
    job : rest -> do
      (nextLocks, _, err) <- cleanupActiveJobResources job localLocks False
      cleanupJobsList rest nextLocks (hadErr || err)

releaseRemainingLocks :: [(String, (String, Int, StrictQueue WaitLocalLock))] -> Bool -> IO Bool
releaseRemainingLocks entries hadErr =
  case entries of
    [] -> ioReturn hadErr
    (_, (_, fd, _)) : rest -> do
      rel <- O.catchAnyFatal (releaseFileLock fd)
      let err = hadErr || case rel of Left _ -> True; Right () -> False
      releaseRemainingLocks rest err

shutdownOnFailure :: ConcEnv -> [J.Json] -> ConcState -> IO ConcState
shutdownOnFailure env@(ConcEnv _ _ _ scopeId _ t0 _ _ (GraphPlan _ _ depOf _ _ _)) jobs st = do
  let ConcState _ _ _ _ _ _ _ inFlight0 _ _ _ _ _ _ _ _ _ _ scopeCancelled0 = st
  (nextCancelled, cancelErr) <- cancelScopeIfNeeded scopeId scopeCancelled0 inFlight0
  let stCanc =
        let ConcState a b aj c c2 d e f g h i j k l m n o p _ = st
         in ConcState a b aj c c2 d e f g h i j k l m n o (p || cancelErr) nextCancelled
  st1 <- drainCancelledEvents env stCanc
  nowMs <- supervisorClockMs
  -- P1-3: activeJobs is authoritative across ALL started jobs (including local
  -- lock waiters whose holder already failed and removed its lock entry).
  let ConcState remDeps ready activeJobs1 _ _ localLocks _ _ doneRes doneRep tasks finMs maxPar lastSample peakRssScope firstFail lastEnd cleanFail sc1 = st1
      remainingActive = mapStrict S.snd (Map.toList activeJobs1)
      (tasksWithCancelled, endAfterCancel) =
        S.foldlStrict
          ( \(tMap, endAcc) (ActiveJob identity _ startedMs _ _ _ pid cpuUs peakRss aggRss _) ->
              if Map.member compareString identity tMap
                then (tMap, endAcc)
                else
                  let fin = S.max startedMs (nowMs - t0)
                      row = taskJsonStats identity "cancelled" 125 pid startedMs fin cpuUs peakRss aggRss
                   in (Map.insert compareString identity row tMap, S.max endAcc fin)
          )
          (tasks, lastEnd)
          remainingActive
  (leftoverLocks, cleanErr1) <- cleanupJobsList remainingActive localLocks cleanFail
  cleanErr2 <- releaseRemainingLocks (Map.toList leftoverLocks) cleanErr1
  let finalTasks = propagateBlockedGraph jobs depOf tasksWithCancelled
      finalFail = if firstFail /= 0 then firstFail else if cleanErr2 then 126 else 1
  ioReturn
    ( ConcState
        remDeps
        ready
        Map.empty
        qEmpty
        qEmpty
        Map.empty
        []
        Map.empty
        doneRes
        doneRep
        finalTasks
        finMs
        maxPar
        lastSample
        peakRssScope
        finalFail
        endAfterCancel
        cleanErr2
        sc1
    )

computeWaitMs :: Int -> Int -> Int -> Map String ActiveJob -> Map String RunningCmd -> [WaitExtLock] -> Int
computeWaitMs nowMs totalDeadlineMs lastSample activeJobs inFlight extWaiters =
  let base = S.min 50 (S.max 1 (totalDeadlineMs - nowMs))
      withSample =
        if Map.size inFlight > 0
          then S.min base (S.max 1 (50 - (nowMs - lastSample)))
          else base
      withActive =
        S.foldlStrict
          ( \acc (_, ActiveJob _ _ _ dMs _ _ _ _ _ _ _) ->
              S.min acc (S.max 1 (dMs - nowMs))
          )
          withSample
          (Map.toList activeJobs)
   in S.foldlStrict
        ( \acc (WaitExtLock _ _ _ _ nextTry _) ->
            S.min acc (S.max 1 (nextTry - nowMs))
        )
        withActive
        extWaiters

concurrentLoop :: ConcEnv -> [J.Json] -> ConcState -> IO ConcState
concurrentLoop env@(ConcEnv b directory _ scopeId jobsLimit t0 actionTimeoutMs totalDeadlineMs (GraphPlan jobById planIndex _ _ priorities _)) jobs state0 = do
  stDrained <- drainCompletedEvents env state0
  let ConcState remDeps ready activeJobs resumable deferred localLocks extWaiters inFlight doneRes doneRep tasks finMs maxPar lastSample peakRssScope firstFail lastEnd cleanFail scopeCancelled = stDrained
  if firstFail /= 0
    then shutdownOnFailure env jobs stDrained
    else
      if Map.size tasks == S.length jobs
        then ioReturn stDrained
        else do
          nowMs <- supervisorClockMs
          if nowMs >= totalDeadlineMs
            then
              shutdownOnFailure
                env
                jobs
                ( ConcState
                    remDeps
                    ready
                    activeJobs
                    resumable
                    deferred
                    localLocks
                    extWaiters
                    inFlight
                    doneRes
                    doneRep
                    tasks
                    finMs
                    maxPar
                    lastSample
                    peakRssScope
                    124
                    lastEnd
                    cleanFail
                    scopeCancelled
                )
            else do
              -- P2-2: Keep 50 ms periodic simultaneous RSS sampling active
              -- during hot-hit bursts whenever at least one child is in flight.
              (lsSampled, prSampled) <-
                if (Map.size inFlight > 0) && (nowMs - lastSample >= 50)
                  then do
                    sampled <- sampleScopeMemory scopeId
                    case sampled of
                      Right (_, peak) -> ioReturn (nowMs, S.max peakRssScope peak)
                      Left _ -> ioReturn (nowMs, peakRssScope)
                  else ioReturn (lastSample, peakRssScope)
              let stSampled =
                    ConcState
                      remDeps
                      ready
                      activeJobs
                      resumable
                      deferred
                      localLocks
                      extWaiters
                      inFlight
                      doneRes
                      doneRep
                      tasks
                      finMs
                      maxPar
                      lsSampled
                      prSampled
                      firstFail
                      lastEnd
                      cleanFail
                      scopeCancelled
              -- P1-2: Check deadlines across ALL started non-running actions
              -- (local/external lock waiters, deferred, resumable) on every tick.
              case findExpiredNonRunning nowMs activeJobs inFlight of
                Just expiredJob -> do
                  stExpired <-
                    recordFailedActiveJob
                      env
                      expiredJob
                      124
                      "mlfpkg: build action deadline exceeded (124)\n"
                      stSampled
                  shutdownOnFailure env jobs stExpired
                Nothing -> do
                  stAfterExt <-
                    if S.not (S.null extWaiters)
                      then retryExternalLocks env nowMs extWaiters [] stSampled
                      else ioReturn stSampled
                  let ConcState rd1 rq1 aj1 rs1 df1 ll1 ew1 inf1 dr1 dp1 ts1 fm1 mp1 ls1 pr1 ff1 le1 cf1 sc1 = stAfterExt
                  if ff1 /= 0
                    then shutdownOnFailure env jobs stAfterExt
                    else case qPop rs1 of
                      Just ((jobIdVal, nextStep), restRes) ->
                        let stPopped = ConcState rd1 rq1 aj1 restRes df1 ll1 ew1 inf1 dr1 dp1 ts1 fm1 mp1 ls1 pr1 ff1 le1 cf1 sc1
                         in case Map.lookup compareString jobIdVal aj1 of
                              Nothing ->
                                case forceConcState stPopped of
                                  () -> concurrentLoop env jobs stPopped
                              Just job -> do
                                nextSt <- stepJobUntilYield env job nextStep stPopped
                                case forceConcState nextSt of
                                  () -> concurrentLoop env jobs nextSt
                      Nothing ->
                        -- P1-2: Cap total concurrent started actions across ALL
                        -- states (running + waiting + deferred) at jobsLimit.
                        if (Map.size aj1 < jobsLimit) && (qNull df1 && S.not (S.null rq1))
                          then case pickBestReady priorities planIndex rq1 of
                            Nothing ->
                              case forceConcState stAfterExt of
                                () -> concurrentLoop env jobs stAfterExt
                            Just (identity, restReady) -> do
                              let selected = Map.get compareString identity jobById
                                  private = jobDirectory directory identity
                              s0 <- supervisorClockMs
                              let deps = J.getStrings "dependencies" selected
                                  maxDepFin =
                                    S.foldlStrict
                                      (\acc d -> S.max acc (Map.findWithDefault compareString 0 d fm1))
                                      0
                                      deps
                                  startedMs = S.max maxDepFin (s0 - t0)
                                  deadlineMs = s0 + actionTimeoutMs
                              w <- B.isolateWithCache b private
                              let dependencyReceipt key =
                                    case Map.lookup compareString key dr1 of
                                      Just prev -> do
                                        checked <- checkedResultWith w key prev
                                        let maybeRep = Map.lookup compareString key dp1
                                        O.require
                                          (B.verifyCachedProvenance maybeRep checked)
                                          ("invalid worker cached provenance: " ++ key)
                                        ioReturn (checked, maybeRep)
                                      Nothing -> O.fatal ("missing target prerequisite: " ++ key)
                                  activeJob = ActiveJob identity w startedMs deadlineMs [] [] 0 0 0 0 0
                                  nextActive = Map.insert compareString identity activeJob aj1
                                  nextMaxPar = S.min jobsLimit (S.max mp1 (Map.size nextActive))
                                  initialStep = executeActionStep w dependencyReceipt selected
                              nextSt <-
                                stepJobUntilYield
                                  env
                                  activeJob
                                  initialStep
                                  (ConcState rd1 restReady nextActive rs1 df1 ll1 ew1 inf1 dr1 dp1 ts1 fm1 nextMaxPar ls1 pr1 ff1 le1 cf1 sc1)
                              case forceConcState nextSt of
                                () -> concurrentLoop env jobs nextSt
                          else do
                            let waitMs = computeWaitMs nowMs totalDeadlineMs ls1 aj1 inf1 ew1
                            if Map.size inf1 > 0
                              then do
                                waited <- waitStats scopeId waitMs
                                case waited of
                                  Right (Just (handle, stats)) -> do
                                    afterEvent <- applyCompletedCommand env handle stats stAfterExt
                                    case forceConcState afterEvent of
                                      () -> concurrentLoop env jobs afterEvent
                                  Right Nothing ->
                                    case forceConcState stAfterExt of
                                      () -> concurrentLoop env jobs stAfterExt
                                  Left (code, msg) -> do
                                    putErr ("mlfpkg: process supervisor wait error (" ++ (showInt code ++ ("): " ++ (msg ++ "\n"))))
                                    shutdownOnFailure
                                      env
                                      jobs
                                      (ConcState rd1 rq1 aj1 rs1 df1 ll1 ew1 inf1 dr1 dp1 ts1 fm1 mp1 ls1 pr1 126 le1 True sc1)
                              else
                                if S.not (S.null ew1)
                                  then do
                                    _ <- supervisorCall ["pause", showInt (S.min 50 (S.max 1 waitMs))]
                                    case forceConcState stAfterExt of
                                      () -> concurrentLoop env jobs stAfterExt
                                  else
                                    shutdownOnFailure
                                      env
                                      jobs
                                      (ConcState rd1 rq1 aj1 rs1 df1 ll1 ew1 inf1 dr1 dp1 ts1 fm1 mp1 ls1 pr1 126 le1 True sc1)

-- The supervisor samples children, but a forked guardian also retains the
-- manager heap. Reserve 768 + 256 MiB once and 768 + 1024 MiB per live job.
-- Bound admission, including jobs parked on locks, before launching children.
concurrentBudgetMiB :: IO Int
concurrentBudgetMiB = do
  requested <- O.envDefault "MLF_BUILD_MEMORY_MIB" "15360"
  O.require (positive requested && S.not (O.starts "0" requested) && readInt requested >= 2816) "MLF_BUILD_MEMORY_MIB must be an integer from 2816 to 2147483647"
  let budget = readInt requested
      bounded path limit = do
        (err, bytes) <- readByteFileOrError path limit
        if eqString err ""
          then do
            text <- Bytes.strictUtf8 limit bytes
            case text of
              Right value -> ioReturn (O.words value)
              Left _ -> ioReturn []
          else ioReturn []
      cap current value divisor =
        if decimalDigits 18 value && (stringLength value == 1 || S.not (O.starts "0" value))
          then S.min current (quotInt (readInt value) divisor)
          else current
  linux <- directoryExists "/proc/self"
  if S.not linux
    then ioReturn budget
    else do
      info <- bounded "/proc/meminfo" 16384
      let available = case S.dropWhile (\k -> S.not (eqString k "MemAvailable:")) info of
            _ : kb : "kB" : _ -> cap budget kb 1024
            _ -> budget
      ceiling <- bounded "/sys/fs/cgroup/memory.max" 128
      case ceiling of
        [bytes] -> ioReturn (cap available bytes 1048576)
        _ -> ioReturn available

executeConcurrentInProcess ::
  B.Builder ->
  J.Json ->
  String ->
  String ->
  String ->
  String ->
  String ->
  Int ->
  Int ->
  GraphPlan ->
  [J.Json] ->
  [J.Json] ->
  IO [(String, String)]
executeConcurrentInProcess b schedRow directory invocation planPath digest resultFile jobsLimit timeoutSec plan@(GraphPlan _ _ _ initInDeg _ requiredRetained) jobs requests = do
  budget <- concurrentBudgetMiB
  let helper = J.get "helper" schedRow
      slots = S.min jobsLimit (S.max 1 (quotInt (budget - 1024) 1792))
  created <- supervisorCall ["create", showInt slots, "0", showInt requiredRetained]
  scopeId <-
    case created of
      Right [sid] -> ioReturn sid
      Left (code, msg) -> O.fatal ("failed to create process supervisor scope (" ++ (showInt code ++ ("): " ++ msg)))
      Right _ -> O.fatal "invalid process supervisor scope creation response"
  t0 <- supervisorClockMs
  let actionTimeoutMs = timeoutSec * 1000
      totalTimeoutSec = S.min 4294967 ((timeoutSec * S.max 1 (S.length jobs)) + 60)
      totalDeadlineMs = t0 + (totalTimeoutSec * 1000)
      env = ConcEnv b directory invocation scopeId slots t0 actionTimeoutMs totalDeadlineMs plan
      initialReady =
        mapStrict
          jobId
          (filterStrict (\row -> Map.findWithDefault compareString 0 (jobId row) initInDeg == 0) jobs)
      initialState =
        ConcState
          initInDeg
          initialReady
          Map.empty
          qEmpty
          qEmpty
          Map.empty
          []
          Map.empty
          Map.empty
          Map.empty
          Map.empty
          Map.empty
          0
          (t0 - 1000)
          0
          0
          0
          False
          False
  loopOutcome <- O.catchAnyFatal (concurrentLoop env jobs initialState)
  finalState <-
    case loopOutcome of
      Right st -> ioReturn st
      Left caught -> do
        _ <- cancelSupervisorScope scopeId 125
        _ <- closeSupervisorScope scopeId True
        case caught of
          O.FatalError message -> O.fatal message
          O.RawIOError err -> ioError err
  let ConcState _ _ _ _ _ _ _ _ doneResults doneReports finalTasks _ maxPar _ peakRssScope firstFail lastEnd cleanFail _ = finalState
  finalPeakRes <- scopeMemoryPeak scopeId
  let finalPeakRss =
        case finalPeakRes of
          Right peak -> S.max peakRssScope peak
          Left _ -> peakRssScope
  closeRes <- closeSupervisorScope scopeId (firstFail /= 0 || cleanFail)
  let closeFailed = case closeRes of Right () -> False; Left _ -> True
      anyCleanupFail = cleanFail || closeFailed
      exitCode =
        if firstFail /= 0
          then firstFail
          else if anyCleanupFail then 126 else 0
      failed = exitCode /= 0
  tEnd <- supervisorClockMs
  let totalWall = S.max lastEnd (tEnd - t0)
      effectiveMaxPar =
        if S.null jobs
          then 0
          else S.min jobsLimit (S.max 1 maxPar)
      orderedTasks =
        mapStrict
          ( \row ->
              let identity = jobId row
               in Map.findWithDefault compareString (taskJson identity "cancelled" 125 0 0) identity finalTasks
          )
          jobs
      outcome =
        B.info
          [ ("protocol_version", J.num 1),
            ("invocation_id", J.str invocation),
            ("plan_digest", J.str digest),
            ("complete", J.Boolean True),
            ("exit_code", J.num exitCode),
            ("jobs", J.num jobsLimit),
            ("memory_budget_mib", J.num budget),
            ("admitted_slots", J.num slots),
            ("maximum_parallel_jobs", J.num effectiveMaxPar),
            ("wall_seconds", secondsJson totalWall),
            ("aggregate_peak_rss_bytes", J.num finalPeakRss),
            ("memory_sample_interval_seconds", J.Number "0.05"),
            ("tasks", J.Array orderedTasks)
          ]
  J.write resultFile outcome
  B.record b "scheduler_results" outcome
  if failed
    then do
      mapM_Strict
        ( \row ->
            case Map.lookup compareString (jobId row) doneReports of
              Just report -> mergeConcurrentReport b doneReports row report
              Nothing -> ioReturn ()
        )
        jobs
      failures <-
        mapMStrict
          ( \row ->
              if eqString (J.getText "state" "" row) "failed"
                then O.readOptional (jobDirectory directory (jobId row) ++ "/worker.stderr")
                else ioReturn ""
          )
          orderedTasks
      let cleanupNote = if anyCleanupFail then "process supervisor cleanup failed\n" else ""
      O.fatal ("build actions failed; see " ++ (resultFile ++ ("\n" ++ (cleanupNote ++ S.concatStrings failures))))
    else do
      actualHelper <- fileDigest (J.getText "path" "" helper)
      O.require
        (eqString actualHelper (J.getText "sha256" "" helper))
        "build runner changed during invocation"
      O.require
        ( (S.length orderedTasks == S.length jobs)
            && J.equal (J.stringArray (mapStrict jobId orderedTasks)) (J.stringArray (mapStrict jobId jobs))
            && allStrict
              ( \row ->
                  eqString (J.getText "state" "" row) "succeeded"
                    && J.equal (J.get "exit_code" row) (J.num 0)
              )
              orderedTasks
        )
        "incomplete or invalid concurrent scheduler result"
      mapM_Strict
        ( \row -> do
            let identity = jobId row
                diskReportPath = jobDirectory directory identity ++ "/build-report.json"
            memRes <-
              case Map.lookup compareString identity doneResults of
                Just value -> ioReturn value
                Nothing -> O.fatal ("invalid worker result: " ++ identity)
            memRep <-
              case Map.lookup compareString identity doneReports of
                Just value -> ioReturn value
                Nothing -> O.fatal ("missing worker report: " ++ identity)
            (diskRes, embeddedRep) <- readVerifiedJobReceipt directory invocation identity
            diskPresent <- fileExists diskReportPath
            O.require diskPresent ("missing worker build-report: " ++ identity)
            diskRep <- J.read diskReportPath
            O.require
              (J.equal memRes diskRes && (J.equal memRep embeddedRep && J.equal diskRep embeddedRep))
              ("worker build-report mismatch: " ++ identity)
            _ <- checkedArtifactWith b identity diskRes
            let lookupDone depId =
                  case Map.lookup compareString depId doneResults of
                    Just prev -> ioReturn (prev, Map.lookup compareString depId doneReports)
                    Nothing -> O.fatal ("missing verified predecessor for native verification: " ++ depId)
            verifyPipelinedJobRowWith b lookupDone row diskRes (Just embeddedRep)
            mergeConcurrentReport b doneReports row embeddedRep
        )
        jobs
      recordInvocationAnchor b schedRow directory invocation planPath digest resultFile outcome jobs
      mapMStrict
        ( \selected -> do
            let name = J.getText "name" "" selected
                assemblyId = ("assemble-" ++ requestKey selected)
            artifact <- artifactOfWith b directory invocation assemblyId
            if J.getBool "publish" False selected
              then B.queuePublicationFor b name assemblyId artifact
              else ioReturn ()
            ioReturn (requestKey selected, artifact)
        )
        requests

propagateBlocked :: [J.Json] -> Set String -> Map String J.Json -> Map String J.Json
propagateBlocked jobs blockedSet taskStates =
  let step =
        S.foldl
          ( \(changed, (bSet, tMap)) row ->
              let identity = jobId row
               in if Map.member compareString identity tMap
                    then (changed, (bSet, tMap))
                    else
                      if S.any (\dep -> Set.member compareString dep bSet) (J.getStrings "dependencies" row)
                        then (True, (Set.insert compareString identity bSet, Map.insert compareString identity (taskJson identity "blocked" 125 0 0) tMap))
                        else (changed, (bSet, tMap))
          )
          (False, (blockedSet, taskStates))
          jobs
   in case step of
        (True, (nextBlocked, nextTasks)) -> propagateBlocked jobs nextBlocked nextTasks
        (False, (_, nextTasks)) ->
          S.foldl
            ( \tMap row ->
                let identity = jobId row
                 in if Map.member compareString identity tMap
                      then tMap
                      else Map.insert compareString identity (taskJson identity "cancelled" 125 0 0) tMap
            )
            nextTasks
            jobs

data InProcessState
  = InProcessState
      (Map String J.Json)
      (Map String J.Json)
      (Map String J.Json)
      (Set String)
      Int
      Bool

runInProcessLoop ::
  B.Builder ->
  String ->
  String ->
  [J.Json] ->
  Int ->
  InProcessState ->
  IO InProcessState
runInProcessLoop b directory invocation jobs t0 state@(InProcessState doneResults doneReports taskStates succeeded lastEnd failed) =
  if failed || (Map.size taskStates == S.length jobs)
    then ioReturn state
    else case S.find
      ( \row ->
          S.not (Map.member compareString (jobId row) taskStates)
            && S.all
              (\dep -> Set.member compareString dep succeeded)
              (J.getStrings "dependencies" row)
      )
      jobs of
      Nothing -> O.fatal "cyclic or unresolved build plan dependency"
      Just selected ->
        do
          let identity = jobId selected
              private = jobDirectory directory identity
          s0 <- Host.phaseClock
          let startedMs = S.max lastEnd (s0 - t0)
          w <- B.isolateWithCache b private
          let dependencyReceipt key =
                case Map.lookup compareString key doneResults of
                  Just prev -> do
                    checked <- checkedResultWith w key prev
                    let maybeRep = Map.lookup compareString key doneReports
                    O.require
                      (B.verifyCachedProvenance maybeRep checked)
                      ("invalid worker cached provenance: " ++ key)
                    ioReturn (checked, maybeRep)
                  Nothing -> O.fatal ("missing target prerequisite: " ++ key)
          outcome <- O.catchAnyFatal (executeAction w dependencyReceipt selected)
          e0 <- Host.phaseClock
          let finishedMs = S.max startedMs (e0 - t0)
          case outcome of
            Right result ->
              do
                report <- B.flushAndReadReport w
                J.write
                  (resultPath directory identity)
                  ( B.info
                      [("complete", J.Boolean True), ("id", J.str identity), ("invocation_id", J.str invocation), ("result", result), ("report", report)]
                  )
                runInProcessLoop
                  b
                  directory
                  invocation
                  jobs
                  t0
                  ( InProcessState
                      (Map.insert compareString identity result doneResults)
                      (Map.insert compareString identity report doneReports)
                      ( Map.insert
                          compareString
                          identity
                          (taskJson identity "succeeded" 0 startedMs finishedMs)
                          taskStates
                      )
                      (Set.insert compareString identity succeeded)
                      finishedMs
                      False
                  )
            Left caught ->
              do
                report <- B.flushAndReadReport w
                let errText =
                      case caught of
                        O.FatalError message -> ("mlfpkg: " ++ (message ++ "\n"))
                        O.RawIOError error -> (textFromChars (ioeGetErrorString error) ++ "\n")
                writeFile (private ++ "/worker.stderr") errText
                let withFailed =
                      Map.insert
                        compareString
                        identity
                        (taskJson identity "failed" 1 startedMs finishedMs)
                        taskStates
                    finalTasks =
                      propagateBlocked jobs (Set.insert compareString identity Set.empty) withFailed
                ioReturn
                  ( InProcessState
                      doneResults
                      (Map.insert compareString identity report doneReports)
                      finalTasks
                      succeeded
                      finishedMs
                      True
                  )

executeInProcess ::
  B.Builder ->
  J.Json ->
  String ->
  String ->
  String ->
  String ->
  String ->
  [J.Json] ->
  [J.Json] ->
  IO [(String, String)]
executeInProcess b schedRow directory invocation planPath digest resultFile jobs requests =
  do
    let helper = J.get "helper" schedRow
    t0 <- Host.phaseClock
    InProcessState doneResults doneReports finalTasks _ lastEnd failed <-
      runInProcessLoop
        b
        directory
        invocation
        jobs
        t0
        (InProcessState Map.empty Map.empty Map.empty Set.empty 0 False)
    tEnd <- Host.phaseClock
    let totalWall = S.max lastEnd (tEnd - t0)
        maxParallel = if S.null jobs then 0 else 1
        orderedTasks = S.map (\row -> Map.get compareString (jobId row) finalTasks) jobs
        outcome =
          B.info
            [("protocol_version", J.num 1), ("invocation_id", J.str invocation), ("plan_digest", J.str digest), ("complete", J.Boolean True), ("exit_code", J.num (if failed then 1 else 0)), ("jobs", J.num 1), ("maximum_parallel_jobs", J.num maxParallel), ("wall_seconds", secondsJson totalWall), ("aggregate_peak_rss_bytes", J.num 0), ("memory_sample_interval_seconds", J.Number "0.05"), ("tasks", J.Array orderedTasks)]
    J.write resultFile outcome
    B.record b "scheduler_results" outcome
    S.mapM_
      ( \row ->
          case Map.lookup compareString (jobId row) doneReports of
            Just report -> mergeReportWith False b row report
            Nothing -> ioReturn ()
      )
      jobs
    if failed
      then do
        failures <-
          S.mapM
            ( \row ->
                if eqString (J.getText "state" "" row) "failed"
                  then O.readOptional (jobDirectory directory (jobId row) ++ "/worker.stderr")
                  else ioReturn ""
            )
            orderedTasks
        O.fatal ("build actions failed; see " ++ (resultFile ++ ("\n" ++ S.concatStrings failures)))
      else do
        actualHelper <- fileDigest (J.getText "path" "" helper)
        O.require
          (eqString actualHelper (J.getText "sha256" "" helper))
          "build runner changed during invocation"
        S.mapM_
          ( \row ->
              do
                let identity = jobId row
                case Map.lookup compareString identity doneResults of
                  Just res ->
                    do
                      _ <- checkedArtifactWith b identity res
                      ioReturn ()
                  Nothing -> O.fatal ("invalid worker result: " ++ identity)
          )
          jobs
        recordInvocationAnchor b schedRow directory invocation planPath digest resultFile outcome jobs
        S.mapM
          ( \selected ->
              do
                let name = J.getText "name" "" selected
                    assemblyId = ("assemble-" ++ requestKey selected)
                artifact <-
                  case Map.lookup compareString assemblyId doneResults of
                    Just res -> checkedArtifactWith b assemblyId res
                    Nothing -> artifactOfWith b directory invocation assemblyId
                if J.getBool "publish" False selected
                  then B.queuePublicationFor b name assemblyId artifact
                  else ioReturn ()
                ioReturn (requestKey selected, artifact)
          )
          requests

executeDagWithHook :: B.BuiltinSource -> (Bool -> IO B.CompilerHook) -> String -> String -> String -> String -> IO ()
executeDagWithHook source makeHook contextPath invocation resultFile reportFile = do
  context <- readVerifiedContext contextPath invocation
  selfPath <- getExecutablePath
  selfDigest <- fileDigest selfPath
  O.require
    (eqString selfDigest (J.getText "sha256" "" (J.get "compiler" (J.get "tools" context))))
    "compiler executable differs from DAG context"
  let jobs = J.values (J.get "jobs" context)
      directory = O.parent contextPath
      graph = graphFrom (J.get "graph" context)
      config = J.get "config" context
      tools = J.get "tools" context
      initial = J.get "initial" context
      base = B.Builder graph config directory tools initial
      retainObjects =
        S.any (\row -> isCompileJob row && eqString (J.getText "link-mode" "" row) "ir") jobs
          || eqString (J.getText "link-mode" "" config) "ir"
          || S.not (B.supportsNativeCrates base)
  planDigest <- fileDigest (directory ++ "/plan.bin")
  hook <- makeHook retainObjects
  local <- B.withCompilerHook base hook
  let wired = B.withBuiltinSource source local
  B.withScheduleCache
    wired
    ( do
        t0 <- Host.phaseClock
        InProcessState _ doneReports finalTasks _ lastEnd failed <-
          runInProcessLoop
            wired
            directory
            invocation
            jobs
            t0
            (InProcessState Map.empty Map.empty Map.empty Set.empty 0 False)
        tEnd <- Host.phaseClock
        let totalWall = S.max lastEnd (tEnd - t0)
            maxParallel = if S.null jobs then 0 else 1
            orderedTasks = S.map (\row -> Map.get compareString (jobId row) finalTasks) jobs
            outcome =
              B.info
                [("protocol_version", J.num 1), ("invocation_id", J.str invocation), ("plan_digest", J.str planDigest), ("complete", J.Boolean True), ("exit_code", J.num (if failed then 1 else 0)), ("jobs", J.num 1), ("maximum_parallel_jobs", J.num maxParallel), ("wall_seconds", secondsJson totalWall), ("aggregate_peak_rss_bytes", J.num 0), ("memory_sample_interval_seconds", J.Number "0.05"), ("tasks", J.Array orderedTasks)]
        J.write reportFile (J.Object (Map.toList doneReports))
        J.write resultFile outcome
        if failed then exitWith 1 else ioReturn ()
    )

mergeFailedTaskReports :: B.Builder -> String -> String -> [J.Json] -> IO ()
mergeFailedTaskReports b directory invocation states =
  S.mapM_
    ( \row ->
        let identity = jobId row
            state = J.getText "state" "" row
         in if eqString state "succeeded"
              then do
                (_, rep) <- readVerifiedJobReceipt directory invocation identity
                mergeReport b row rep
              else
                if eqString state "failed"
                  then do
                    let path = (jobDirectory directory identity ++ "/build-report.json")
                    exists <- fileExists path
                    if exists
                      then do
                        rep <- J.read path
                        mergeReport b row rep
                      else ioReturn ()
                  else ioReturn ()
    )
    states

verifyAndMergeRunnerJob :: B.Builder -> String -> String -> J.Json -> IO ()
verifyAndMergeRunnerJob b directory invocation row = do
  let identity = jobId row
      path = (jobDirectory directory identity ++ "/build-report.json")
  (res, rep) <- readVerifiedJobReceipt directory invocation identity
  reportPresent <- fileExists path
  O.require reportPresent ("missing worker build-report: " ++ identity)
  diskRep <- J.read path
  O.require (J.equal diskRep rep) ("worker build-report mismatch: " ++ identity)
  B.requireCrateProvenance row rep res
  ignored <- checkedArtifactWith b identity res
  verifyPipelinedJobRowWith b (receiptOfWith b directory invocation) row res (Just rep)
  mergeReport b row rep

executeFusedInCompiler ::
  B.Builder ->
  J.Json ->
  String ->
  String ->
  String ->
  String ->
  String ->
  String ->
  String ->
  [J.Json] ->
  [J.Json] ->
  IO [(String, String)]
executeFusedInCompiler b schedRow directory contextPath invocation planPath digest resultFile timeout jobs requests = do
  let helper = J.get "helper" schedRow
      reportFile = directory ++ "/dag-reports.json"
      perJob = S.max 1 (S.min 2147483647 (readInt timeout))
      totalTimeout = S.min 2147483647 ((perJob * S.max 1 (S.length jobs)) + 60)
  code <-
    O.exec
      directory
      [B.compiler b, "build", "--execute-dag", contextPath, invocation, resultFile, reportFile]
      ""
      (directory ++ "/runner.stdout")
      (directory ++ "/runner.stderr")
      totalTimeout
  O.require (code /= 124) ("fused DAG compiler worker timed out (124); see " ++ directory)
  present <- fileExists resultFile
  O.require present ("fused DAG compiler worker did not produce a result; see " ++ directory)
  outcome <- J.read resultFile
  O.require
    ( J.equal (J.get "protocol_version" outcome) (J.num 1)
        && ( J.getBool "complete" False outcome
               && ( eqString (J.getText "invocation_id" "" outcome) invocation
                      && ( eqString (J.getText "plan_digest" "" outcome) digest
                             && J.equal (J.get "jobs" outcome) (J.num 1)
                         )
                  )
           )
    )
    "invalid or stale fused DAG compiler result"
  let states = J.values (J.get "tasks" outcome)
  O.require
    ( (S.length states == S.length jobs)
        && J.equal (J.stringArray (S.map jobId states)) (J.stringArray (S.map jobId jobs))
    )
    "incomplete or reordered fused DAG compiler result"
  B.record b "scheduler_results" outcome
  let allSucceeded =
        (code == 0)
          && ( J.equal (J.get "exit_code" outcome) (J.num 0)
                 && S.all
                   ( \row ->
                       ( eqString (J.getText "state" "" row) "succeeded"
                           && J.equal (J.get "exit_code" row) (J.num 0)
                       )
                   )
                   states
             )
  if S.not allSucceeded
    then do
      mergeFailedTaskReports b directory invocation states
      failures <-
        S.mapM
          ( \row ->
              if eqString (J.getText "state" "" row) "failed"
                then O.readOptional (jobDirectory directory (jobId row) ++ "/worker.stderr")
                else ioReturn ""
          )
          states
      O.fatal ("build actions failed; see " ++ (resultFile ++ ("\n" ++ S.concatStrings failures)))
    else do
      let compilerTool = J.get "compiler" (B.tools b)
      actualCompiler <- fileDigest (J.getText "path" "" compilerTool)
      O.require
        (eqString actualCompiler (J.getText "sha256" "" compilerTool))
        "compiler executable changed during invocation"
      actualHelper <- fileDigest (J.getText "path" "" helper)
      O.require
        (eqString actualHelper (J.getText "sha256" "" helper))
        "build runner changed during invocation"
      hasReports <- fileExists reportFile
      O.require hasReports ("missing fused DAG report summary: " ++ reportFile)
      reports <- J.read reportFile
      O.require
        (isJsonObject reports && (S.length (J.items reports) == S.length jobs))
        "incomplete or invalid fused DAG report summary"
      S.mapM_
        ( \row -> do
            let identity = jobId row
            (res, rep) <- readVerifiedJobReceipt directory invocation identity
            O.require
              (J.has identity reports && J.equal (J.get identity reports) rep)
              ("fused DAG report summary mismatch: " ++ identity)
            B.requireCrateProvenance row rep res
            ignored <- checkedArtifactWith b identity res
            mergeReport b row rep
        )
        jobs
      recordInvocationAnchor b schedRow directory invocation planPath digest resultFile outcome jobs
      S.mapM
        ( \selected -> do
            let name = J.getText "name" "" selected
                assemblyId = ("assemble-" ++ requestKey selected)
            artifact <- artifactOfWith b directory invocation assemblyId
            if J.getBool "publish" False selected
              then B.queuePublicationFor b name assemblyId artifact
              else ioReturn ()
            ioReturn (requestKey selected, artifact)
        )
        requests

-- A killed coordinator releases its lock before every descendant is reaped.
-- Fresh paths keep late writes from those workers out of the next build.
execute b buildExecutables libraryOnly requests =
  B.withBufferedReport
    b
    ( B.withScheduleCache
        b
        ( do
            let limit = J.getText "jobs" "1" (B.config b)
            let timeout = J.getText "timeout" "1800" (B.config b)
            O.require (positive limit) "--jobs must be a positive integer"
            O.require (positive timeout) "--timeout must be a positive integer"
            -- Capture whether the caller explicitly supplied MLF_BUILD_RUNNER
            -- BEFORE setEnv overwrites it with the resolved helper path.
            explicitRunnerEnv <- O.envDefault "MLF_BUILD_RUNNER" ""
            helper <- runner b
            setEnv "MLF_BUILD_RUNNER" (J.getText "path" "" helper)
            let strategy = hasStrategy (B.config b)
            O.require (S.not (strategy && libraryOnly)) "a strategy build requires an executable target"
            let config = B.config b
                singleLayout = eqString (J.getText "crate-layout" "multi" config) "single"
                fusedSchedule = eqString (buildSchedule config) "fused"
                delegated = buildExecutables && S.not libraryOnly && (singleLayout || B.installedMode config)
                explicitNative = eqString (J.getText "link-mode" "" config) "native"
            O.require
              ( S.not explicitNative
                  || ( B.supportsNativeCrates b
                         && S.all
                           ( \selected ->
                               S.null
                                 ( J.items
                                     ( B.pgoForTarget
                                         b
                                         (M.rootPackage (B.graph b))
                                         (J.getText "name" "" selected)
                                     )
                                 )
                           )
                           requests
                     )
              )
              "native crate linking requires a compatible target without whole-program PGO"
            if buildExecutables
              then
                S.mapM_
                  ( \selected ->
                      B.record
                        b
                        "build_strategies"
                        (J.set "target" (J.get "name" selected) (effectiveStrategy b selected))
                  )
                  requests
              else ioReturn ()
            planned <-
              if delegated
                then ioReturn (S.map (planJob b helper) requests)
                else do
                  detailed <- planTargets b [] requests
                  ioReturn (if J.has "link-mode" config then splitJobs b (J.getText "link-mode" "" config) detailed else detailed)
            let baseJobs =
                  if libraryOnly
                    then libraryJobs (B.graph b) (M.rootPackage (B.graph b)) J.empty
                    else planned
            let overrideRows = J.items (J.getObject "backend-crates" config)
            if S.null overrideRows
              then ioReturn ()
              else do
                O.require (S.not singleLayout && S.not (eqString (J.getText "link-mode" "" config) "ir")) "backend overrides require multi-crate native linking"
                let identity selected = case J.getText "kind" "" selected of
                      "library" -> M.crateIdentity (jobPackage (B.graph b) selected) "library"
                      "target" -> M.crateIdentity (M.rootPackage (B.graph b)) ("target-" ++ J.getText "name" "" selected)
                      _ -> ""
                    available = S.map identity baseJobs
                S.mapM_
                  (\(owner, _) -> O.require (S.elem eqString owner available) ("backend override does not name a selected crate: " ++ owner))
                  overrideRows
            nonce <-
              B.raw (B.directory b) [J.getText "path" "" helper, "--new-invocation-id"]
            O.require
              (B.validDigest (J.str (O.trim nonce)))
              "build runner returned invalid invocation identity"
            let directory = (B.directory b ++ ("/invocations/" ++ O.trim nonce))
            present <- fileExists directory
            existing <- directoryExists directory
            O.require (S.not (present || existing)) "build runner reused an invocation identity"
            manager <- getExecutablePath
            -- Route first and freeze the final job graph ONCE before creating
            -- invocations/<nonce> or writing context.json / plan.bin (P1-1).
            -- An explicit split keeps its command timeouts. Omitted and fused
            -- schedules keep runner supervision for an explicit action deadline.
            let supervisedTimeout = J.has "timeout" config && (S.not (J.has "schedule" config) || fusedSchedule)
                jobsLimit = readInt limit
                timeoutSec = readInt timeout
                hasReleaseJob =
                  S.any
                    ( \row ->
                        eqString (J.getText "kind" "" row) "library"
                          && M.isRelease (jobPackage (B.graph b) row)
                    )
                    baseJobs
                hasUnprofiledRuntime =
                  S.any
                    ( \row ->
                        eqString (J.getText "kind" "" row) "runtime"
                          && S.null (J.items (J.getObject "profile" row))
                    )
                    baseJobs
                baseConcurrentEligible =
                  (jobsLimit > 1)
                    && ( S.not delegated
                           && ( S.not supervisedTimeout
                                  && ( eqString explicitRunnerEnv ""
                                         && ( S.not hasReleaseJob
                                                && ( (timeoutSec <= 4294967)
                                                       && (S.length (M.packages (B.graph b)) <= 2000)
                                                   )
                                            )
                                     )
                              )
                       )
                tryConcurrentCandidate candJobs =
                  let candTotalTimeout = (timeoutSec * S.max 1 (S.length candJobs)) + 60
                   in if (candTotalTimeout > 4294967)
                        || (transportByteLength manager directory limit timeout candJobs > 268435456)
                        then Nothing
                        else case validateAndPlanGraph b jobsLimit candJobs of
                          Left _ -> Nothing
                          Right candPlan -> Just (candJobs, RouteConcurrent candPlan)
            -- A private serial hit needs no worker or compiler build
            -- process. Always retain whole-plan supervision for a deadline.
            localReceipt <- if delegated && B.installedMode config && jobsLimit == 1 && S.not (J.has "timeout" config)
              then B.targetStore b
              else ioReturn Nothing
            (jobs, selectedRoute) <-
              if (jobsLimit == 1) && ((S.not delegated || S.isJust localReceipt) && S.not supervisedTimeout)
                then ioReturn (baseJobs, RouteSerial)
                else
                  if S.not baseConcurrentEligible
                    then ioReturn (baseJobs, RouteExternal)
                    else do
                      syncRuntimeLibs <-
                        if hasUnprofiledRuntime
                          then B.hasRuntimeLibsActive b
                          else ioReturn False
                      if syncRuntimeLibs
                        then ioReturn (baseJobs, RouteExternal)
                        else do
                          capable <- probeConcurrentCapabilities
                          if S.not capable
                            then ioReturn (baseJobs, RouteExternal)
                            else do
                              -- Only speculate on a cold query cache. A warm serial
                              -- build already has a retained root and needs no check.
                              warm <- directoryExists (B.cacheDirectory b ++ "/.queries")
                              let pipelinedPick =
                                    if S.not libraryOnly
                                      && ( S.not singleLayout
                                             && ( B.supportsNativeCrates b
                                                    && S.not (eqString (J.getText "link-mode" "" config) "ir")
                                                )
                                         )
                                      then case pipelineNativeJobs b baseJobs of
                                        Just candJobs ->
                                          if warm || fusedSchedule || S.not (B.directBackend config && J.getBool "compiler-fused-codegen" False (B.tools b))
                                            then tryConcurrentCandidate candJobs
                                            else case tryConcurrentCandidate (pipelineColdTargets b candJobs) of
                                              Just picked -> Just picked
                                              Nothing -> tryConcurrentCandidate candJobs
                                        Nothing -> Nothing
                                      else Nothing
                              case pipelinedPick of
                                Just picked -> ioReturn picked
                                Nothing ->
                                  case tryConcurrentCandidate baseJobs of
                                    Just picked -> ioReturn picked
                                    Nothing -> ioReturn (baseJobs, RouteExternal)
            O.require
              (transportByteLength manager directory limit timeout jobs <= 268435456)
              "build plan exceeds 256 MiB raw plan limit"
            O.mkdir directory
            mapM_Strict (\row -> O.mkdir (jobDirectory directory (jobId row))) jobs
            let context =
                  J.set
                    "nonce"
                    (J.str (O.trim nonce))
                    ( B.info
                        [("format", J.num 1), ("graph", graphJson (B.graph b)), ("config", B.config b), ("tools", B.tools b), ("initial", B.initial b), ("jobs", J.Array jobs)]
                    )
            let contextPath = (directory ++ "/context.json")
            J.write contextPath context
            invocation <- fileDigest contextPath
            let header =
                  ["MLF_BUILD_PLAN", "1", invocation, limit, showInt (S.length jobs)]
            let transport =
                  O.pack
                    ( S.append
                        header
                        (S.concatMap (transportTask manager directory invocation timeout) jobs)
                    )
            let planPath = (directory ++ "/plan.bin")
            let resultFile = (directory ++ "/runner-result.json")
            O.require
              (utf8ByteLength transport <= 268435456)
              "build plan exceeds 256 MiB raw plan limit"
            writeFile planPath transport
            digest <- fileDigest planPath
            let recordScheduler executionMode =
                  let entry =
                        J.set
                          "invocation_id"
                          (J.str invocation)
                          ( B.info
                              [ ("helper", helper),
                                ("plan", J.str planPath),
                                ("plan_digest", J.str digest),
                                ("requested_schedule", J.str (buildSchedule config)),
                                ("execution", J.str executionMode),
                                ("jobs", J.Array jobs)
                              ]
                          )
                   in do
                        B.record b "scheduler" entry
                        ioReturn entry
            let runExternalRunner = do
                  schedRow <- recordScheduler "external-runner"
                  code <-
                    O.exec
                      directory
                      [J.getText "path" "" helper, planPath, resultFile]
                      ""
                      (directory ++ "/runner.stdout")
                      (directory ++ "/runner.stderr")
                      (S.min 2147483647 ((timeoutSec * S.max 1 (S.length jobs)) + 60))
                  present <- fileExists resultFile
                  O.require present ("build runner did not produce a result; see " ++ directory)
                  outcome <- J.read resultFile
                  O.require
                    ( J.equal (J.get "protocol_version" outcome) (J.num 1)
                        && ( J.getBool "complete" False outcome
                               && ( eqString (J.getText "invocation_id" "" outcome) invocation
                                      && ( eqString (J.getText "plan_digest" "" outcome) digest
                                             && J.equal (J.get "jobs" outcome) (J.num jobsLimit)
                                         )
                                  )
                           )
                    )
                    "invalid or stale build runner result"
                  let states = J.values (J.get "tasks" outcome)
                  O.require
                    ( (S.length states == S.length jobs)
                        && J.equal (J.stringArray (S.map jobId states)) (J.stringArray (S.map jobId jobs))
                    )
                    "incomplete or reordered build runner result"
                  B.record b "scheduler_results" outcome
                  let allSucceeded =
                        (code == 0)
                          && ( J.equal (J.get "exit_code" outcome) (J.num 0)
                                 && S.all
                                   ( \row ->
                                       ( eqString (J.getText "state" "" row) "succeeded"
                                           && J.equal (J.get "exit_code" row) (J.num 0)
                                       )
                                   )
                                   states
                             )
                  if S.not allSucceeded
                    then do
                      mergeFailedTaskReports b directory invocation states
                      failures <-
                        S.mapM
                          ( \row ->
                              if eqString (J.getText "state" "" row) "failed"
                                then O.readOptional (jobDirectory directory (jobId row) ++ "/worker.stderr")
                                else ioReturn ""
                          )
                          states
                      O.fatal ("build actions failed; see " ++ (resultFile ++ ("\n" ++ S.concatStrings failures)))
                    else do
                      actualHelper <- fileDigest (J.getText "path" "" helper)
                      O.require
                        (eqString actualHelper (J.getText "sha256" "" helper))
                        "build runner changed during invocation"
                      S.mapM_ (verifyAndMergeRunnerJob b directory invocation) jobs
                      recordInvocationAnchor b schedRow directory invocation planPath digest resultFile outcome jobs
                      S.mapM
                        ( \selected ->
                            do
                              let name = J.getText "name" "" selected
                                  assemblyId = ("assemble-" ++ requestKey selected)
                              artifact <- artifactOfWith b directory invocation assemblyId
                              if J.getBool "publish" False selected
                                then B.queuePublicationFor b name assemblyId artifact
                                else ioReturn ()
                              ioReturn (requestKey selected, artifact)
                        )
                        requests
            B.prepareModuleJobs b jobs
            case selectedRoute of
              RouteSerial -> do
                useFusedSession <-
                  if S.not delegated && (fusedSchedule && (S.not libraryOnly && B.supportsUnifiedDagSession b))
                    then B.compilerMatchesExecutable b directory
                    else ioReturn False
                if useFusedSession
                  then do
                    schedRow <- recordScheduler "fused-in-compiler"
                    executeFusedInCompiler b schedRow directory contextPath invocation planPath digest resultFile timeout jobs requests
                  else do
                    schedRow <- recordScheduler "in-process-serial"
                    executeInProcess b schedRow directory invocation planPath digest resultFile jobs requests
              RouteExternal -> runExternalRunner
              RouteConcurrent graphPlan -> do
                schedRow <- recordScheduler "in-process-concurrent"
                executeConcurrentInProcess
                  b
                  schedRow
                  directory
                  invocation
                  planPath
                  digest
                  resultFile
                  jobsLimit
                  timeoutSec
                  graphPlan
                  jobs
                  requests
        )
    )
