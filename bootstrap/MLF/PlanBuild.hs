-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module MLF.PlanBuild (run) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.X.Checked as Checked;
  import qualified Bootstrap.Std as S;
  import qualified Bootstrap.CrateSession as Session;
  import qualified Bootstrap.Host as Host;
  import qualified Bootstrap.CrateArtifact as Artifact;
  import qualified MLF.PreparedCompiler as Prepared;
  import qualified MLF.CrateNativeCommand as Native;
  import qualified MLF.NativeBuild as Output;
  import qualified Package.Build as B;
  import qualified Package.Manifest as M;
  import qualified Package.Scheduler as Scheduler;
  import qualified Package.Json as J;
  import qualified Package.OS as O;

  options acc args = case args of {
    [] -> ioReturn acc;
    (:) key ((:) value rest) -> do {
      O.require (S.elem eqString key ["--plan","--target","--crate-layout","--schedule","--link-mode",
        "--build-dir","--cache-dir","--build-report","-o"]) ("unknown build option: " ++ key);
      O.require (S.not (J.has key acc) && S.not (eqString value "")) ("duplicate or empty build option: " ++ key);
      options (J.set key (J.str value) acc) rest
    };
    _ -> O.fatal "missing value for build option"
  };
  choose key allowed value = do {
    O.require (S.elem eqString value allowed) ("invalid " ++ key ++ ": " ++ value);
    ioReturn ((,) key (J.str value))
  };
  requireResult :: forall a. Either String a -> IO a;
  requireResult = S.either O.fatal ioReturn;
  crateSpec b path identity entry modules imports noPrelude = do {
    let { key = J.getText "sha256" "" (J.get "compiler" (B.tools b));
          queries = B.cacheDirectory b ++ "/.queries/" ++ identity ++ "/" ++ key;
          builtin = B.cacheDirectory b ++ "/.queries/builtin-prelude/" ++ key ++ "/unit";
          mapping = S.map (\m -> B.packPair ((,) (M.moduleName m) (M.moduleSource m)))
            (S.sortBy (\a c -> compareString (M.moduleName a) (M.moduleName c)) modules) };
    O.mkdir path;
    O.mkdir queries;
    O.mkdir (O.parent builtin);
    writeFile (path ++ "/crate.spec") (B.pack ["MLF-CRATE-1", identity, entry,
      if noPrelude then "true" else "false", B.pack mapping,
      B.pack (S.map (\dep -> dep ++ "/unit.mlfci") imports), queries, builtin])
  };
  -- Checked releases retain their admitted on-disk interfaces in either schedule.
  prepareLibraries b fused noPrelude packages done steps = case packages of {
    [] -> ioReturn ((,) done (S.reverse steps));
    (:) pkg rest -> do {
      let { deps = B.directLibraries pkg done; name = M.packageName pkg };
      if fused && S.not (M.isRelease pkg) then do {
        let { dir = B.directory b ++ "/libraries/" ++ name };
        crateSpec b dir (M.crateIdentity pkg "library") "" (M.packageModules pkg) deps noPrelude;
        prepareLibraries b fused noPrelude rest ((:) ((,) name dir) done)
          ((:) (B.pack [dir ++ "/crate.spec", dir ++ "/unit"]) steps)
      } else do {
        result <- B.checkedLibraryResult b pkg deps noPrelude;
        prepareLibraries b fused noPrelude rest ((:) ((,) name (B.importPath result)) done) steps
      }
    }
  };
  timed b name action = do {
    start <- Host.phaseClock;
    value <- action;
    end <- Host.phaseClock;
    B.record b "stages" (J.object [(,) "name" (J.str name), (,) "wall_ms" (J.num (end - start))]);
    ioReturn value
  };
  emitFused emit b session native root deps = do {
    let { prefix = root ++ "/unit"; metadata = prefix ++ ".mlfci";
          spec = root ++ "/crate.spec"; dir = B.directory b;
          report = dir ++ "/native-report.json" };
    compiled <- ioBind (Session.compileInSession session False Prepared.installCompilerPrelude spec prefix) requireResult;
    rows <- if native then do {
      iface <- ioBind (Artifact.readInterface metadata) requireResult;
      B.nativeChoices b J.empty (S.map Artifact.dependencyPath (Artifact.crateDependencies iface))
    } else ioReturn [];
    chunks <- if native then do {
      args <- B.nativeArguments b dir (S.filter B.eligibleNative rows) report;
      case args of {
        ["--native-request", request] -> do {
          (,) plan path <- Native.programRequest request;
          Native.emitRetainedUsing Prepared.admitUnfoldingPrelude plan path prefix (Session.sessionObjects session)
            (Session.compiledInterfaces compiled) (Session.compiledObject compiled)
        };
        _ -> O.fatal "invalid generated native request"
      }
    } else do {
      checked <- ioBind (Prepared.linkCompiledCrateRetaining (Session.sessionObjects session) compiled) requireResult;
      requireResult (emit checked)
    };
    writeFile (dir ++ "/program.ll") (S.concatStrings chunks);
    choices <- if native then J.read report else ioReturn B.emptyNativeReport;
    inventory <- B.nativeLinkInventory rows choices;
    J.write (dir ++ "/native-dependencies.json") inventory;
    B.saveCrateClosure root deps
  };
  emitSplit b pkg name entry modules deps noPrelude native profile = do {
    let { kind = "target-" ++ name; identity = M.crateIdentity pkg kind };
    compilation <- B.compileCrateResult b pkg kind entry modules deps noPrelude;
    let { crate = B.artifactPath compilation };
    metaHash <- fileDigest (crate ++ "/unit.mlfci");
    objHash <- fileDigest (crate ++ "/unit.mlfco");
    emission <- if native then B.emitPackageCrate b identity crate metaHash objHash profile
      else B.emitCrateResultUsing b identity crate metaHash objHash (Just []);
    ioReturn ((,) crate (B.artifactPath emission))
  };
  compileTarget emit b pkg name target strategy =
    if eqString (J.getText "crate-layout" "" strategy) "multi" && eqString (J.getText "schedule" "" strategy) "split"
    then timed b "split-build" (Scheduler.executeSplitTarget b name target (eqString (J.getText "link-mode" "" strategy) "native"))
    else compileInPlan emit b pkg name target strategy;
  compileInPlan :: (Checked.CheckedTerm -> Either String ([] String)) -> B.Builder -> M.Package ->
    String -> J.Json -> J.Json -> IO J.Json;
  compileInPlan emit b pkg name target strategy = do {
    let { graph = B.graph b; dir = B.directory b; root = dir ++ "/root";
          single = eqString (J.getText "crate-layout" "" strategy) "single";
          fused = eqString (J.getText "schedule" "" strategy) "fused";
          native = eqString (J.getText "link-mode" "" strategy) "native";
          noPrelude = J.getBool "no-prelude" False target;
          own = if S.null (M.packageModules pkg) then [] else [M.packageName pkg];
          names = S.nubBy eqString (S.append (M.targetDependencyNames pkg target) own);
          libs = S.filter (\p -> S.not (S.null (M.packageModules p))) (Scheduler.neededPackages graph names);
          profile = B.pgoForTarget b pkg name };
    O.require (S.not single || S.all (\p -> eqString (M.packageName p) (M.packageName pkg)) libs)
      "single crate layout cannot merge distinct package boundaries";
    O.require (S.not native || B.supportsNativeCrates b) "native crate target unavailable";
    O.require (S.not native || S.null (J.items profile)) "native library linking is incompatible with whole-program PGO";
    (,) entry modules <- M.targetCrateModules graph pkg target;
    (,) built steps <- timed b "dependency-specifications" (prepareLibraries b fused noPrelude
      (if single then [] else libs) [] []);
    let { deps = S.mapMaybe (\n -> S.lookup eqString n built) names;
          rootModules = if single then S.append (M.packageModules pkg) modules else modules;
          plan = dir ++ "/build.plan" };
    session <- if fused then do {
      crateSpec b root (M.crateIdentity pkg ("target-" ++ name)) entry rootModules deps noPrelude;
      writeFile plan (B.pack ["MLF-CRATE-PLAN-1", B.pack steps]);
      timed b "dependency-compilation" (ioBind (Session.loadPlan Prepared.installCompilerPrelude plan) requireResult)
    } else ioReturn Session.freshSession;
    if native then timed b "native-libraries" (S.mapM_ (\p -> case S.lookup eqString (M.packageName p) built of {
      Just path -> if M.isRelease p then ioReturn () else B.primeNativeLibrary b (path ++ "/unit.mlfci");
      Nothing -> ioReturn ()
    }) libs) else ioReturn ();
    (,) crate emitted <- timed b "root-to-llvm" (if fused then do {
      emitFused emit b session native root deps;
      ioReturn ((,) root dir)
    } else emitSplit b pkg name entry rootModules deps noPrelude native profile);
    gc <- B.gcFlags b;
    object <- timed b "llvm-to-object" (B.nativeLLVMObjectWithPgo b emitted profile);
    runtime <- timed b "runtime" (B.runtimeObjectWithPgo b gc profile);
    linked <- timed b "native-link" (B.linkPackageResult b object runtime emitted gc profile);
    B.assembleTargetResult b pkg name target crate emitted (B.artifactPath linked) profile
  };
  publishResult b pkg name output result protected = do {
    let { dir = O.parent output; binary = J.getText "binary" "" result;
          stamp = J.get "files" result; artifact = B.artifactPath result;
          companions = S.map (\file -> B.publicationFile file (artifact ++ "/" ++ file)
            (J.text (J.get file stamp))) (B.windowsFiles b) };
    runner <- if eqString (M.packageName pkg) "mlf-compiler" && eqString name "mlfpkg" then do {
      helper <- Scheduler.runner b;
      ioReturn [B.publicationFile (O.base (B.executable b "mlf-build-runner"))
        (J.getText "path" "" helper) (J.getText "sha256" "" helper)]
    } else ioReturn [];
    let { primary = B.publicationFile (O.base output) binary (J.text (J.get (O.base binary) stamp));
          files = (:) primary (S.append companions runner) };
    if S.null companions && S.null runner then do {
      private <- Output.allocateDirectory (privatePrefix (O.join dir ".emlf-publish-") ((:) output protected)) 0;
      let { staged = private ++ "/program" };
      O.copy binary staged;
      actual <- fileDigest staged;
      O.require (eqString actual (J.getText "sha256" "" primary)) "staged binary changed";
      O.move staged output;
      O.remove private
    } else do {
      let { journal = dir ++ "/.emlf-publications" };
      S.mapM_ (\file -> Output.protect (O.join dir (J.getText "name" "" file)) protected) files;
      O.mkdir journal;
      lock <- acquireFileLock (journal ++ "/.lock");
      published <- B.publishFilesAt journal dir B.publicationMove files;
      releaseFileLock lock;
      O.require published "executable publication rolled back"
    }
  };
  -- User-chosen outputs may themselves have a scratch-like name.
  privatePrefix prefix paths = if S.any (O.starts prefix) paths
    then privatePrefix (prefix ++ "_") paths else prefix;
  -- External reports can live on a different filesystem from the executable.
  -- Publish from a private sibling to avoid sharing a ".new" file with callers.
  publishReport path value = do {
    let { parent = O.parent path };
    O.mkdir parent;
    staging <- Output.allocateDirectory (privatePrefix (O.join parent ".emlf-report-") [path,J.getText "output" "" value]) 0;
    let { file = O.join staging "report.json" };
    writeFile file (J.render value ++ "\n");
    O.move file path;
    O.remove staging
  };
  within dir file = eqString dir file || O.starts (O.join dir "") file;
  reportClaim plan destination path = J.object [
    (,) "report_kind" (J.str "emlf-build-v1"), (,) "plan" (J.str plan),
    (,) "report" (J.str path), (,) "output" (J.str destination), (,) "complete" (J.Boolean False)];
  -- Invalidate an earlier receipt on a failed retry even when validating the
  -- new graph fails. Never replace a user file based on a CLI argument alone.
  invalidatePrior path claim = do {
    previous <- B.readProofJson path;
    case previous of {
      Just row@(J.Object _) -> if J.equal (J.get "report_kind" row) (J.get "report_kind" claim) &&
         J.equal (J.get "report" row) (J.get "report" claim) &&
         J.equal (J.get "output" row) (J.get "output" claim)
        then publishReport path claim else ioReturn ();
      _ -> ioReturn ()
    }
  };
  data Request = Request J.Json String String String (Maybe String);
  readRequest arguments = do {
    args <- options J.empty arguments;
    O.require (J.has "-o" args && J.has "--plan" args) "emlf build requires --plan PLAN and -o OUTPUT";
    O.setupWindows;
    path <- canonicalPath (J.getText "--plan" "" args);
    destination <- Output.destinationPath (J.getText "-o" "" args);
    compiler <- getExecutablePath;
    Output.protect destination [compiler,path];
    isDirectory <- directoryExists destination;
    O.require (S.not isDirectory) "output is a directory";
    explicit <- if J.has "--build-report" args then do {
      report <- Output.destinationPath (J.getText "--build-report" "" args);
      Output.protect report [destination,compiler,path];
      O.require (S.not (within destination report || within report destination))
        "output and build report paths overlap";
      directory <- directoryExists report;
      O.require (S.not directory) "build report is a directory";
      ioReturn (Just report)
    } else ioReturn Nothing;
    -- Only existing, self-identifying receipts are invalidated before we know
    -- the new inputs. A new external report is written after all alias checks.
    case explicit of {
      Just report -> invalidatePrior report (reportClaim path destination report);
      Nothing -> ioReturn ()
    };
    ioReturn (Request args path destination compiler explicit)
  };
  loadPlan path = do {
    value <- J.read path;
    let { plan = J.getOr "build_plan" value value };
    O.require (eqString (J.getText "format" "" plan) "mlf-build-plan-v1") "unsupported emlf build plan";
    let { savedGraph = J.get "graph" plan; selectedRoot = J.getText "root" "" savedGraph;
          owners = S.filter (\row -> eqString selectedRoot (J.getText "name" "" (J.get "data" row)))
            (J.values (J.get "packages" savedGraph)); settings = J.getObject "options" plan };
    manifest <- case owners of {
      [owner] -> ioReturn (J.getText "path" "" owner); _ -> O.fatal "invalid package graph root"
    };
    -- A frozen GitHub dependency stays in the resolver's authenticated download
    -- cache even when this invocation selects a different compilation cache.
    let { resolver = J.getText "resolver-cache" (J.getText "cache-dir"
            (O.parent manifest ++ "/.mlf-build/cache") settings) plan };
    graph <- M.loadWith manifest (J.set "offline" (J.Boolean True)
      (J.set "cache-dir" (J.str resolver) settings));
    O.require (J.equal savedGraph (Scheduler.graphJson graph)) "build plan package graph differs from manifests";
    ioReturn ((,) plan graph)
  };
  option args settings key fallback = J.getText ("--" ++ key) (J.getText key fallback settings) args;
  targetFor args graph = do {
    let { pkg = M.rootPackage graph; targets = J.getObject "executables" (M.packageData pkg) };
    name <- if J.has "--target" args then ioReturn (J.getText "--target" "" args)
      else case M.keys targets of { [only] -> ioReturn only; _ -> O.fatal "select an executable with --target" };
    O.require (J.has name targets) ("unknown executable target: " ++ name);
    ioReturn ((,) name (J.get name targets))
  };
  strategyFor args settings = do {
    layout <- choose "crate-layout" ["single","multi"] (option args settings "crate-layout" "multi");
    schedule <- choose "schedule" ["split","fused"] (option args settings "schedule" "fused");
    linking <- choose "link-mode" ["ir","native"] (option args settings "link-mode" "ir");
    ioReturn (J.object [layout,schedule,linking])
  };
  protectInputs (Request _ path destination compiler explicit) graph settings = do {
    configured <- O.which (J.getText "compiler" compiler settings);
    toolPaths <- S.mapM O.which [J.getText "clang" "clang" settings, J.getText "pkg-config" "pkg-config" settings];
    sources <- S.mapM M.sourceFiles (M.packages graph);
    let { pkg = M.rootPackage graph;
          specified = S.filter (\v -> S.not (eqString v "")) (S.map (\k -> J.getText k "" settings) ["runtime","pgo-use"]);
          inputs = S.concat [[compiler,configured,path,M.packageRoot pkg ++ "/mlf.lock"],toolPaths,specified,
            S.map M.packagePath (M.packages graph),S.concat sources] };
    Output.protect destination inputs;
    case explicit of { Just report -> Output.protect report inputs; Nothing -> ioReturn () };
    ioReturn ((,) configured inputs)
  };
  workingPaths (Request args _ destination _ explicit) settings = do {
    O.mkdir (O.parent destination);
    requested <- if J.has "--build-dir" args then Output.destinationPath (J.getText "--build-dir" "" args)
      else Output.allocateDirectory (privatePrefix (O.join (O.parent destination) ".emlf-build-")
        [destination,S.fromMaybe "" explicit,option args settings "cache-dir" ""]) 0;
    let { internal = O.join requested "build-report.json"; report = S.fromMaybe internal explicit };
    cache <- Output.destinationPath (option args settings "cache-dir" (O.join requested "cache"));
    O.require (S.not (within requested destination || within destination requested)) "executable output overlaps private work directory";
    O.require (eqString report internal || S.not (within requested report || within report requested)) "build report overlaps private work directory";
    O.require (S.not (within cache requested || within cache destination || within cache report ||
      within destination cache || within report cache))
      "build work, output or report overlaps artifact cache";
    cacheFile <- fileExists cache;
    O.require (S.not cacheFile) "cache path is a file";
    if J.has "--build-dir" args then Output.freshDirectory requested else ioReturn ();
    ioReturn ((,,) requested cache report)
  };
  protectedToolInputs b inputs = let { tools = B.tools b; gmp = J.get "gmp" tools } in
    S.concat [inputs,S.map S.fst (J.items (J.get "runtime" tools)),
      S.map S.fst (J.items (J.get "libraries" gmp)),S.map S.fst (J.items (J.get "headers" gmp))];
  writeReports internal report value = do {
    J.write internal value;
    if eqString report internal then ioReturn () else publishReport report value
  };
  startBuild b name strategy claim inputs = do {
    let { destination = J.getText "output" "" claim; report = J.getText "report" "" claim;
          internal = O.join (B.directory b) "build-report.json"; protected = protectedToolInputs b inputs };
    Output.protect destination protected;
    Output.protect report protected;
    before <- J.read internal;
    let { started = J.set "strategy" strategy (J.set "target" (J.str name)
            (S.foldl (\v row -> J.set (S.fst row) (S.snd row) v) before (J.items claim))) };
    writeReports internal report started;
    ioReturn protected
  };
  finishBuild b name destination report protected result = do {
    B.verifyInputs b;
    valid <- B.validActionResult result;
    O.require valid "compiled target artifact failed validation";
    publishResult b (M.rootPackage (B.graph b)) name destination result ((:) report protected);
    let { internal = O.join (B.directory b) "build-report.json" };
    receipt <- J.read internal;
    let { complete = J.set "complete" (J.Boolean True) (J.set "artifact" (J.str (B.artifactPath result)) (J.set "result" result receipt)) };
    writeReports internal report complete;
    putStrLn report
  };
  run emit arguments = do {
    request@(Request args path destination _ _) <- readRequest arguments;
    (,) plan graph <- loadPlan path;
    let { settings = J.getObject "options" plan };
    (,) name target <- targetFor args graph;
    strategy <- strategyFor args settings;
    (,) configured inputs <- protectInputs request graph settings;
    (,,) work cache report <- workingPaths request settings;
    let { config = J.set "cache-dir" (J.str cache) (J.set "compiler" (J.str configured) settings) };
    b <- B.create graph config work;
    protected <- startBuild b name strategy (reportClaim path destination report) inputs;
    O.require (J.equal (B.initial b) (J.get "snapshot" plan)) "stale package snapshot in build plan";
    result <- compileTarget emit b (M.rootPackage graph) name target strategy;
    finishBuild b name destination report protected result
  }
}
