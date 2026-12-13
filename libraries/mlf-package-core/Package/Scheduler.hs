-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Package.Scheduler where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as S;
  import qualified Bootstrap.Map as Map;
  import qualified Bootstrap.Set as Set;
  import qualified Bootstrap.Host as Host;
  import qualified Bootstrap.Dependency as D;
  import qualified Bootstrap.IndexVec as V;
  import qualified Bootstrap.IntSet as IS;
  import qualified Package.OS as O;
  import qualified Package.Json as J;
  import qualified Package.Manifest as M;
  import qualified Package.Build as B;
  import qualified Package.DependencyMode as Mode;
  -- The coordinator resolves one graph. Workers deserialize it and execute one
  -- action; they never acquire the build-directory lock or call ordinary build.
  moduleJson m =
    B.info
      ((:) ((,) "name" (J.str (M.moduleName m)))
         ((:) ((,) "owner" (J.str (M.moduleOwner m)))
            ((:) ((,) "source" (J.str (M.moduleSource m)))
               ((:) ((,) "imports" (J.stringArray (M.moduleImports m))) []))));
  moduleFrom value =
    M.Module (J.getText "name" "" value) (J.getText "owner" "" value) (J.getText "source" "" value)
      (J.getStrings "imports" value);
  packageJson p =
    B.info
      ((:) ((,) "path" (J.str (M.packagePath p)))
         ((:) ((,) "data" (M.packageData p))
            ((:) ((,) "modules" (J.Array (S.map moduleJson (M.packageModules p)))) [])));
  packageFrom value =
    M.Package (J.getText "path" "" value) (J.get "data" value)
      (S.map moduleFrom (J.values (J.get "modules" value)));
  graphJson graph =
    B.info
      ((:) ((,) "root" (J.str (M.packageName (M.rootPackage graph))))
         ((:) ((,) "packages" (J.Array (S.map packageJson (M.packages graph))))
            ((:) ((,) "modules" (J.Array (S.map moduleJson (M.modules graph)))) [])));
  graphFrom value =
    let {
      ps = S.map packageFrom (J.values (J.get "packages" value))
    } in
    M.buildPackageGraph (J.getText "root" "" value) ps
      (S.map moduleFrom (J.values (J.get "modules" value)));
  strategyKeys :: [] String;
  strategyKeys = ["crate-layout", "schedule", "link-mode"];
  strategyFlag flag = S.elem eqString flag ["--crate-layout", "--schedule", "--link-mode"];
  hasStrategy config = S.any (\key -> J.has key config) strategyKeys;
  -- Keep only options which select compilation inputs or strategy. A consumer
  -- chooses its own private work directory and publication destination.
  resolverCache dir config = J.getOr "cache-dir" (J.str (dir ++ "/cache")) config;
  resolvedPlan graph snapshot config sourceCache = J.object [
    (,) "format" (J.str "mlf-build-plan-v1"), (,) "resolver-cache" sourceCache, (,) "graph" (graphJson graph),
    (,) "snapshot" snapshot, (,) "options" (J.object
      (S.filter (\row -> S.not (eqString (S.fst row) "compiler" && J.equal (S.snd row) (J.str "")) &&
        S.elem eqString (S.fst row) (S.append strategyKeys (O.words "cache-dir compiler clang pkg-config runtime runtime-libs gc-prefix timeout pgo-generate pgo-target pgo-use offline locked")))
        (J.items config)))];
  strategyArguments config = S.concatMap (\key ->
    if J.has key config then ["--" ++ key, J.getText key "" config] else []) strategyKeys;
  effectiveStrategy b selected = let {
    config = B.config b; pkg = M.rootPackage (B.graph b); name = J.getText "name" "" selected;
    useNative = B.supportsNativeCrates b && S.null (J.items (B.pgoForTarget b pkg name));
    strategy = J.object [(,) "crate-layout" (J.getOr "crate-layout" (J.str "multi") config),
      (,) "schedule" (J.getOr "schedule" (J.str "split") config),
      (,) "link-mode" (J.getOr "link-mode" (J.str (if useNative then "native" else "ir")) config)]
  } in strategy;
  planJob b selected = J.set "strategy" (effectiveStrategy b selected)
    (J.set "selection" selected (job "build-plan" ("assemble-" ++ requestKey selected) []));
  runPlanJob b selected = do {
    let { work = B.directory b; plan = work ++ "/build-plan.json";
          resultPath = work ++ "/compiler-report.json"; output = B.executable b (work ++ "/program");
          strategy = J.get "strategy" selected;
          name = J.getText "name" "" (J.get "selection" selected);
          config = B.config b;
          -- Workers execute from their private directory. Preserve the paths
          -- the parent resolved even when the user selected relative tools.
          path key = J.getText "path" "" (J.get key (B.tools b));
          settings = J.set "compiler" (J.str (path "compiler")) (J.set "clang" (J.str (path "clang"))
            (J.set "pkg-config" (J.str (path "pkg-config"))
            (J.set "runtime" (J.get "runtime-path" (B.tools b)) config))) };
    J.write plan (resolvedPlan (B.graph b) (B.initial b) settings (J.str (B.cacheDirectory b)));
    ignored <- B.capture b work (S.append [B.compiler b, "build", "--plan", plan, "--target", name,
      "--build-dir", work ++ "/compiler", "--cache-dir", B.cacheDirectory b,
      "--build-report", resultPath, "-o", output] (strategyArguments strategy)) "" "";
    report <- J.read resultPath;
    let { result = J.get "result" report };
    O.require (J.getBool "complete" False report && J.equal (J.get "strategy" report) strategy &&
      eqString (J.getText "target" "" report) name && eqString (J.getText "output" "" report) output)
      "compiler build report does not match the requested target and strategy";
    artifact <- checkedArtifact name result;
    O.require (eqString artifact (B.cacheDirectory b ++ "/" ++ J.getText "key" "" result))
      "compiler plan returned an artifact outside the selected cache";
    actual <- fileDigest output;
    O.require (J.equal (J.get (O.base output) (J.get "files" result)) (J.str actual))
      "compiler output differs from its target artifact";
    mergeReport b name report;
    ioReturn result
  };
  request name target publish =
    B.info
      ((:) ((,) "name" (J.str name))
         ((:) ((,) "target" target) ((:) ((,) "publish" (J.Boolean publish)) [])));
  requestKey selected =
    ((if J.getBool "publish" False selected then "e-" else "t-") ++ J.getText "name" "" selected);
  jobId job = J.getText "id" "" job;
  job kind identity deps =
    B.info
      ((:) ((,) "id" (J.str identity))
         ((:) ((,) "kind" (J.str kind)) ((:) ((,) "dependencies" (J.stringArray deps)) [])));
  addJob jobs next =
    case S.find (\row -> eqString (jobId row) (jobId next)) jobs of {
      Nothing -> S.snoc jobs next;
      Just previous ->
        if J.equal previous next then jobs else panic ("conflicting build variant: " ++ jobId next)
    };
  libraryId p noPrelude =
    ((if noPrelude then "library-no-prelude-" else "library-prelude-") ++ M.packageName p);
  neededPackages :: M.PackageGraph -> [] String -> [] M.Package;
  neededPackages graph names =
    let {
      pkgs = M.packageGraph graph;
      roots = S.map (M.packageId graph) names;
      reached = IS.fromList (S.map V.toInt (D.finishOrder (D.graphRows pkgs) roots))
    } in
    S.map (M.packageAt graph)
      (S.filter (\i -> IS.member (V.toInt i) reached) (V.indices (D.graphNodes pkgs)));
  libraryJobs graph p target =
    let {
      own = if S.null (M.packageModules p) then [] else (:) (M.packageName p) []
    } in
    let {
      needed = neededPackages graph (S.append (M.targetDependencyNames p target) own)
    } in
    let {
      noPrelude = J.getBool "no-prelude" False target
    } in
    S.map
      (\q ->
         let {
           deps =
             S.map (\r -> libraryId r noPrelude)
               (S.filter (\r -> S.not (S.null (M.packageModules r)))
                  (M.directPackages graph q))
         } in
         J.set "package" (J.str (M.packageName q))
           (J.set "no-prelude" (J.Boolean noPrelude) (job "library" (libraryId q noPrelude) deps)))
      (S.filter (\q -> S.not (S.null (M.packageModules q))) needed);
  planTarget b jobs selected =
    do {
      let {
        graph = B.graph b
      };
      let {
        p = M.rootPackage graph
      };
      let {
        name = J.getText "name" "" selected
      };
      let {
        label = requestKey selected
      };
      let {
        target = J.get "target" selected
      };
      let {
        noPrelude = J.getBool "no-prelude" False target
      };
      let {
        own = if S.null (M.packageModules p) then [] else (:) p []
      };
      let {
        direct =
          S.filter (\q -> S.not (S.null (M.packageModules q)))
            (S.append (M.targetDependencies graph p target) own)
      };
      let {
        deps = S.nubBy eqString (S.map (\q -> libraryId q noPrelude) direct)
      };
      boundValueShared1 <- M.targetCrateModules graph p target;
      case boundValueShared1 of {
        (,) entry modules ->
          do {
            let {
              profile = B.pgoForTarget b p name
            };
            profileKey <- B.fingerprint b profile;
            let {
              runtimeId = ("runtime-" ++ profileKey)
            };
            let {
              compileId = ("target-" ++ label)
            };
            let {
              emitId = ("emit-" ++ label)
            };
            let {
              objectId = ("object-" ++ label)
            };
            let {
              linkId = ("link-" ++ label)
            };
            let {
              assemblyId = ("assemble-" ++ label)
            };
            let {
              runtime = J.set "profile" profile (job "runtime" runtimeId [])
            };
            let {
              compilation =
                J.set "profile" profile (J.set "codegen-identity" (J.str (M.crateIdentity p ("target-" ++ label)))
                 (J.set "name" (J.str name)
                  (J.set "entry" (J.str entry)
                     (J.set "modules" (J.Array (S.map moduleJson modules))
                        (J.set "no-prelude" (J.Boolean noPrelude) (job "target" compileId deps))))))
            };
            let {
              emission =
                J.set "profile" profile (J.set "crate" (J.str compileId)
                  (J.set "identity" (J.str (M.crateIdentity p ("target-" ++ label)))
                     (job "emit" emitId ((:) compileId []))))
            };
            let {
              object =
                J.set "emitted" (J.str emitId)
                  (J.set "profile" profile (job "object" objectId ((:) emitId [])))
            };
            let {
              link =
                J.set "emitted" (J.str emitId) (J.set "llvm" (J.str objectId)
                  (J.set "runtime" (J.str runtimeId)
                     (J.set "profile" profile
                        (job "link" linkId [objectId, runtimeId, emitId]))))
            };
            let {
              assembly =
                J.set "selection" selected
                  (J.set "crate" (J.str compileId)
                     (J.set "emitted" (J.str emitId)
                        (J.set "linked" (J.str linkId)
                           (J.set "profile" profile
                              (job "assemble" assemblyId
                                 ((:) compileId ((:) emitId ((:) linkId []))))))))
            };
            ioReturn
              (S.foldl addJob jobs
                 (S.append (libraryJobs graph p target)
                    ((:) runtime
                       ((:) compilation
                          ((:) emission ((:) object ((:) link ((:) assembly []))))))))
          }
      }
    };
  planTargets :: B.Builder -> [] J.Json -> [] J.Json -> IO ([] J.Json);
  planTargets b jobs selected =
    case selected of {
      [] -> ioReturn jobs;
      (:) target rest ->
        do {
          next <- planTarget b jobs target;
          planTargets b next rest
        }
    };
  positive text =
    ((stringLength text > 0) &&
     (S.all M.digit (M.codes text) &&
      ((stringLength text < 11) && ((readInt text > 0) && (readInt text <= 2147483647)))));
  jobDirectory directory identity = (directory ++ ("/jobs/" ++ identity));
  resultPath directory identity = (jobDirectory directory identity ++ "/result.json");
  readResult directory invocation identity =
    do {
      value <- J.read (resultPath directory identity);
      O.require
        (J.getBool "complete" False value &&
         (eqString (J.getText "invocation_id" "" value) invocation &&
          eqString (J.getText "id" "" value) identity))
        ("invalid worker result: " ++ identity);
      ioReturn value
    };
  checkedArtifactWith :: B.Builder -> String -> J.Json -> IO String;
  checkedArtifactWith b identity result = do {
    let { artifact = B.artifactPath result };
    O.require (O.absolute artifact) "worker returned a relative artifact";
    valid <- B.cachedValidActionResult b result;
    O.require valid ("worker artifact failed validation: " ++ identity);
    ioReturn (B.importPath result)
  };
  checkedArtifact :: String -> J.Json -> IO String;
  checkedArtifact identity result = do {
    let { artifact = B.artifactPath result };
    O.require (O.absolute artifact) "worker returned a relative artifact";
    valid <- B.validActionResult result;
    O.require valid ("worker artifact failed validation: " ++ identity);
    ioReturn (B.importPath result)
  };
  artifactOfWith :: B.Builder -> String -> String -> String -> IO String;
  artifactOfWith b directory invocation identity = do {
    value <- readResult directory invocation identity;
    checkedArtifactWith b identity (J.get "result" value)
  };
  artifactOf directory invocation identity = do {
    value <- readResult directory invocation identity;
    checkedArtifact identity (J.get "result" value)
  };
  isCompileJob :: J.Json -> Bool;
  isCompileJob selected = S.elem eqString (J.getText "kind" "" selected) ["library", "target", "emit"];
  jobPackage graph selected = M.packageAt graph (M.packageId graph (J.getText "package" "" selected));
  runCompileJob :: B.Builder -> J.Json -> [] String -> IO J.Json;
  runCompileJob b selected dependencies = do {
    let { graph = B.graph b;
          kind = J.getText "kind" "" selected;
          noPrelude = J.getBool "no-prelude" False selected;
          closed = J.getBool "closed-llvm" False selected;
          ir = eqString (J.getText "link-mode" "" selected) "ir";
          profile = J.getObject "profile" selected };
    if eqString kind "library"
    then B.libraryResultUsing (S.not (closed || ir)) b (jobPackage graph selected) dependencies noPrelude
    else if eqString kind "target"
    then let { compile = if closed || ir then B.compileTargetCrateResult
             else \builder pkg kind identity entry modules deps mode ->
               B.compilePackageTarget builder pkg kind identity entry modules deps mode profile }
         in compile b (M.rootPackage graph) ("target-" ++ J.getText "name" "" selected)
           (J.getText "codegen-identity" "" selected) (J.getText "entry" "" selected)
           (S.map moduleFrom (J.values (J.get "modules" selected))) dependencies noPrelude
    else case dependencies of {
      [crate] -> do {
        O.require (S.eqList eqString (J.getStrings "dependencies" selected) [J.getText "crate" "" selected])
          "LLVM emission requires its declared target crate";
        metadata <- B.cachedFileDigest b (crate ++ "/unit.mlfci");
        object <- B.cachedFileDigest b (crate ++ "/unit.mlfco");
        let { identity = J.getText "identity" "" selected };
        if closed then B.emitCrateResult b identity crate metadata object
          else if ir then B.emitCrateResultUsing b identity crate metadata object (Just [])
          else B.emitPackageCrate b identity crate metadata object profile
      };
      _ -> O.fatal "LLVM emission requires exactly one target crate"
    }
  };
  -- A client supplying its own runtime consumes the same target plan through
  -- LLVM emission, with library and root results kept in the current session.
  llvmPlan :: B.Builder -> String -> J.Json -> IO ([] J.Json);
  llvmPlan b name target = do {
    jobs <- planTarget b [] (request name target True);
    ioReturn (S.map (J.set "closed-llvm" (J.Boolean True)) (S.filter isCompileJob jobs))
  };
  -- All members of a library are inputs to its checked crate. Pinned releases
  -- bind their object inventory through the verified manifest.
  llvmPlanFiles :: M.PackageGraph -> [] J.Json -> [] String;
  llvmPlanFiles graph jobs =
    let { files job = if eqString (J.getText "kind" "" job) "library"
            then let { p = jobPackage graph job } in (:) (M.packagePath p)
              (if M.isRelease p then [] else S.map M.moduleSource (M.packageModules p))
            else S.map (S.compose M.moduleSource moduleFrom)
              (J.values (J.getOr "modules" (J.Array []) job)) } in
    (:) (M.packagePath (M.rootPackage graph)) (S.concatMap files jobs);
  executeLLVMPlan :: B.Builder -> [] J.Json -> IO String;
  executeLLVMPlan b jobs = B.withScheduleCache b (do {
    let { run done job = do {
      dependencies <- S.mapM (\identity -> case S.lookup eqString identity done of {
        Nothing -> O.fatal ("missing target prerequisite: " ++ identity);
        Just result -> checkedArtifactWith b identity result
      }) (J.getStrings "dependencies" job);
      result <- runCompileJob b job dependencies;
      ioReturn ((:) ((,) (jobId job) result) done)
    } };
    completed <- S.foldM run [] jobs;
    case completed of {
      (:) ((,) identity result) _ -> checkedArtifactWith b identity result;
      [] -> O.fatal "empty LLVM target plan"
    }
  });
  -- The package supervisor and direct emlf builds run the same actions. They
  -- differ only in where their verified predecessor receipts come from.
  executeAction b gc dependency selected = do {
      let { p = M.rootPackage (B.graph b); profile = J.getObject "profile" selected };
      dependencies <- S.mapM dependency (J.getStrings "dependencies" selected);
      let { kind = J.getText "kind" "" selected };
      if eqString kind "build-plan" then runPlanJob b selected
        else if isCompileJob selected then runCompileJob b selected dependencies
        else if eqString kind "runtime" then B.runtimeObjectWithPgoResult b gc profile
        else if eqString kind "object" then do {
          emitted <- dependency (J.getText "emitted" "" selected);
          B.nativeLLVMObjectWithPgoResult b emitted profile
        } else if eqString kind "link" then do {
          llvm <- dependency (J.getText "llvm" "" selected);
          runtime <- dependency (J.getText "runtime" "" selected);
          emitted <- dependency (J.getText "emitted" "" selected);
          B.linkPackageResult b llvm runtime emitted gc profile
        } else if eqString kind "assemble" then do {
          crate <- dependency (J.getText "crate" "" selected);
          emitted <- dependency (J.getText "emitted" "" selected);
          linked <- dependency (J.getText "linked" "" selected);
          let { request = J.get "selection" selected };
          B.assembleTargetResult b p (J.getText "name" "" request) (J.get "target" request)
            crate emitted linked profile
        } else O.fatal "unsupported build action"
  };
  splitJobs link jobs = S.map (\selected -> if isCompileJob selected
    then J.set "link-mode" (J.str link) selected else selected) jobs;
  executeSplitTarget :: B.Builder -> String -> J.Json -> Bool -> IO J.Json;
  executeSplitTarget b name target native = B.withScheduleCache b (do {
    jobs <- planTarget b [] (request name target True);
    gc <- B.gcFlags b;
    let { run done selected = do {
      let { identity = jobId selected;
            dependency key = case S.lookup eqString key done of {
              Just result -> checkedArtifactWith b key result;
              Nothing -> O.fatal ("missing target prerequisite: " ++ key)
            } };
      start <- Host.phaseClock;
      result <- executeAction b gc dependency selected;
      end <- Host.phaseClock;
      B.record b "stages" (J.object [(,) "name" (J.get "id" selected), (,) "wall_ms" (J.num (end - start))]);
      ioReturn ((:) ((,) identity result) done)
    } };
    results <- S.foldM run [] (splitJobs (if native then "native" else "ir") jobs);
    case S.lookup eqString ("assemble-e-" ++ name) results of {
      Just result -> ioReturn result;
      Nothing -> O.fatal "split plan did not assemble the requested target"
    }
  });
  -- Reading every predecessor manifest is part of the worker contract even
  -- for non-crate actions. No worker infers readiness from file existence.
  worker contextPath invocation identity =
    do {
      digest <- fileDigest contextPath;
      O.require (eqString digest invocation) "worker context does not match invocation";
      context <- J.read contextPath;
      O.require (J.equal (J.get "format" context) (J.num 1)) "unsupported build context version";
      let {
        jobs = J.values (J.get "jobs" context)
      };
      let {
        selected =
          S.fromMaybe (panic "unknown build job")
            (S.find (\row -> eqString (jobId row) identity) jobs)
      };
      let {
        graph = graphFrom (J.get "graph" context)
      };
      let {
        directory = O.parent contextPath
      };
      let {
        private = jobDirectory directory identity
      };
      let {
        base =
          B.Builder graph (J.get "config" context) directory (J.get "tools" context)
            (J.get "initial" context)
      };
      b <- B.isolateBuffered base private;
      outcome <-
        O.catchAnyFatal
          (executeAction b (J.get "gc" context) (artifactOfWith b directory invocation) selected);
      case outcome of {
        Left (O.FatalError message) ->
          do {
            B.flushReport b;
            O.fatal message
          };
        Left (O.RawIOError error) ->
          do {
            B.flushReport b;
            ioError error
          };
        Right result ->
          do {
            report <- B.flushAndReadReport b;
            J.write (resultPath directory identity)
              (B.info
                 ((:) ((,) "complete" (J.Boolean True))
                    ((:) ((,) "id" (J.str identity))
                       ((:) ((,) "invocation_id" (J.str invocation))
                          ((:) ((,) "result" result) ((:) ((,) "report" report) []))))))
          }
      }
    };
  transportTask manager directory invocation timeout selected =
    let {
      identity = jobId selected
    } in
    let {
      private = jobDirectory directory identity
    } in
    let {
      deps = J.getStrings "dependencies" selected
    } in
    let {
      argv =
        (:) manager
          ((:) "__build-worker"
             ((:) (directory ++ "/context.json") ((:) invocation ((:) identity []))))
    } in
    S.append ((:) identity ((:) timeout ((:) (showInt (S.length deps)) deps)))
      ((:) directory
         ((:) ""
            ((:) (private ++ "/worker.stdout")
               ((:) (private ++ "/worker.stderr") ((:) (showInt (S.length argv)) argv)))));
  runner b =
    do {
      configured <- O.envDefault "MLF_BUILD_RUNNER" "";
      manager <- getExecutablePath;
      path <-
        O.executable
          (if eqString configured ""
           then (O.parent manager ++ "/mlf-build-runner")
           else configured);
      identity <- B.tool path;
      capability <-
        B.raw (B.directory b) ((:) (J.getText "path" "" identity) ((:) "--protocol-version" []));
      O.require (eqString (O.trim capability) "1")
        "incompatible mlf-build-runner protocol (expected 1)";
      ioReturn identity
    };
  mergeReportWith :: Bool -> B.Builder -> String -> J.Json -> IO ();
  mergeReportWith emitModes b identity report =
    S.mapM_
      (\((,) key value) ->
         if S.elem eqString key (O.words "commands builds crates releases codegen native_inputs runtime_header_bindings dependency_modes")
         then S.mapM_ (\row -> do {
                if emitModes && eqString key "dependency_modes"
                then Mode.emit (B.savedDecision row)
                else ioReturn ();
                B.record b key (J.set "job_id" (J.str identity) row)
              }) (J.values value)
         else ioReturn ())
      (J.items report);
  mergeReport b identity report = mergeReportWith True b identity report;
  secondsJson :: Int -> J.Json;
  secondsJson ms =
    let {
      clamped = S.max 0 ms;
      whole = quotInt clamped 1000;
      frac = remInt clamped 1000;
      pad = if frac < 10 then "00" else if frac < 100 then "0" else ""
    } in
    J.Number (showInt whole ++ ("." ++ (pad ++ showInt frac)));
  taskJson :: String -> String -> Int -> Int -> Int -> J.Json;
  taskJson identity state exitCode startedMs finishedMs =
    B.info
      ((:) ((,) "id" (J.str identity))
         ((:) ((,) "state" (J.str state))
            ((:) ((,) "exit_code" (J.num exitCode))
               ((:) ((,) "pid" (J.num 0))
                  ((:) ((,) "started_seconds" (secondsJson startedMs))
                     ((:) ((,) "finished_seconds" (secondsJson finishedMs))
                        ((:) ((,) "wall_seconds" (secondsJson (S.max 0 (finishedMs - startedMs))))
                           ((:) ((,) "cpu_seconds" (secondsJson 0))
                              ((:) ((,) "peak_rss_bytes" (J.num 0))
                                 ((:) ((,) "aggregate_peak_rss_bytes" (J.num 0)) []))))))))));
  propagateBlocked :: [] J.Json -> Set String -> Map String J.Json -> Map String J.Json;
  propagateBlocked jobs blockedSet taskStates =
    let {
      step =
        S.foldl
          (\((,) changed ((,) bSet tMap)) row ->
             let {
               identity = jobId row
             } in
             if Map.member compareString identity tMap
             then (,) changed ((,) bSet tMap)
             else if S.any (\dep -> Set.member compareString dep bSet) (J.getStrings "dependencies" row)
                  then (,) True
                         ((,) (Set.insert compareString identity bSet)
                            (Map.insert compareString identity (taskJson identity "blocked" 125 0 0) tMap))
                  else (,) changed ((,) bSet tMap))
          ((,) False ((,) blockedSet taskStates))
          jobs
    } in
    case step of {
      (,) True ((,) nextBlocked nextTasks) -> propagateBlocked jobs nextBlocked nextTasks;
      (,) False ((,) _ nextTasks) ->
        S.foldl
          (\tMap row ->
             let {
               identity = jobId row
             } in
             if Map.member compareString identity tMap
             then tMap
             else Map.insert compareString identity (taskJson identity "cancelled" 125 0 0) tMap)
          nextTasks
          jobs
    };
  data InProcessState =
    InProcessState
      (Map String J.Json)
      (Map String J.Json)
      (Map String J.Json)
      (Set String)
      Int
      Bool;
  runInProcessLoop :: B.Builder -> J.Json -> String -> String -> [] J.Json ->
    Int -> InProcessState -> IO InProcessState;
  runInProcessLoop b gc directory invocation jobs t0 state@(InProcessState doneResults doneReports taskStates succeeded lastEnd failed) =
    if failed || (Map.size taskStates == S.length jobs)
    then ioReturn state
    else case S.find
                (\row ->
                   S.not (Map.member compareString (jobId row) taskStates) &&
                   S.all (\dep -> Set.member compareString dep succeeded)
                     (J.getStrings "dependencies" row))
                jobs of {
           Nothing -> O.fatal "cyclic or unresolved build plan dependency";
           Just selected ->
             do {
               let {
                 identity = jobId selected;
                 private = jobDirectory directory identity
               };
               s0 <- Host.phaseClock;
               let {
                 startedMs = S.max lastEnd (s0 - t0)
               };
               w <- B.isolateWithCache b private;
               let {
                 dependency key =
                   case Map.lookup compareString key doneResults of {
                     Just prev -> checkedArtifactWith w key prev;
                     Nothing -> O.fatal ("missing target prerequisite: " ++ key)
                   }
               };
               outcome <- O.catchAnyFatal (executeAction w gc dependency selected);
               e0 <- Host.phaseClock;
               let {
                 finishedMs = S.max startedMs (e0 - t0)
               };
               case outcome of {
                 Right result ->
                   do {
                     report <- B.flushAndReadReport w;
                     J.write (resultPath directory identity)
                       (B.info
                          ((:) ((,) "complete" (J.Boolean True))
                             ((:) ((,) "id" (J.str identity))
                                ((:) ((,) "invocation_id" (J.str invocation))
                                   ((:) ((,) "result" result) ((:) ((,) "report" report) []))))));
                     runInProcessLoop b gc directory invocation jobs t0
                       (InProcessState
                          (Map.insert compareString identity result doneResults)
                          (Map.insert compareString identity report doneReports)
                          (Map.insert compareString identity
                             (taskJson identity "succeeded" 0 startedMs finishedMs) taskStates)
                          (Set.insert compareString identity succeeded)
                          finishedMs
                          False)
                   };
                 Left caught ->
                   do {
                     report <- B.flushAndReadReport w;
                     let {
                       errText =
                         case caught of {
                           O.FatalError message -> ("mlfpkg: " ++ (message ++ "\n"));
                           O.RawIOError error -> (textFromChars (ioeGetErrorString error) ++ "\n")
                         }
                     };
                     writeFile (private ++ "/worker.stderr") errText;
                     let {
                       withFailed =
                         Map.insert compareString identity
                           (taskJson identity "failed" 1 startedMs finishedMs)
                           taskStates;
                       finalTasks =
                         propagateBlocked jobs (Set.insert compareString identity Set.empty) withFailed
                     };
                     ioReturn
                       (InProcessState doneResults
                          (Map.insert compareString identity report doneReports)
                          finalTasks succeeded finishedMs True)
                   }
               }
             }
         };
  executeInProcess :: B.Builder -> J.Json -> J.Json -> String -> String -> String -> String ->
    [] J.Json -> [] J.Json -> IO ([] ((,) String String));
  executeInProcess b helper gc directory invocation digest resultFile jobs requests =
    do {
      t0 <- Host.phaseClock;
      InProcessState doneResults doneReports finalTasks _ lastEnd failed <-
        runInProcessLoop b gc directory invocation jobs t0
          (InProcessState Map.empty Map.empty Map.empty Set.empty 0 False);
      tEnd <- Host.phaseClock;
      let {
        totalWall = S.max lastEnd (tEnd - t0);
        maxParallel = if S.null jobs then 0 else 1;
        orderedTasks = S.map (\row -> Map.get compareString (jobId row) finalTasks) jobs;
        outcome =
          B.info
            ((:) ((,) "protocol_version" (J.num 1))
               ((:) ((,) "invocation_id" (J.str invocation))
                  ((:) ((,) "plan_digest" (J.str digest))
                     ((:) ((,) "complete" (J.Boolean True))
                        ((:) ((,) "exit_code" (J.num (if failed then 1 else 0)))
                           ((:) ((,) "jobs" (J.num 1))
                              ((:) ((,) "maximum_parallel_jobs" (J.num maxParallel))
                                 ((:) ((,) "wall_seconds" (secondsJson totalWall))
                                    ((:) ((,) "aggregate_peak_rss_bytes" (J.num 0))
                                       ((:) ((,) "memory_sample_interval_seconds" (J.Number "0.05"))
                                          ((:) ((,) "tasks" (J.Array orderedTasks)) [])))))))))))
      };
      J.write resultFile outcome;
      B.record b "scheduler_results" outcome;
      S.mapM_
        (\row ->
           case Map.lookup compareString (jobId row) doneReports of {
             Just report -> mergeReportWith False b (jobId row) report;
             Nothing -> ioReturn ()
           })
        jobs;
      if failed
      then do {
             failures <-
               S.mapM
                 (\row ->
                    if eqString (J.getText "state" "" row) "failed"
                    then O.readOptional (jobDirectory directory (jobId row) ++ "/worker.stderr")
                    else ioReturn "")
                 orderedTasks;
             O.fatal ("build actions failed; see " ++ (resultFile ++ ("\n" ++ S.concatStrings failures)))
           }
      else do {
             actualHelper <- fileDigest (J.getText "path" "" helper);
             O.require (eqString actualHelper (J.getText "sha256" "" helper))
               "build runner changed during invocation";
             S.mapM_
               (\row ->
                  do {
                    let {
                      identity = jobId row
                    };
                    case Map.lookup compareString identity doneResults of {
                      Just res ->
                        do {
                          _ <- checkedArtifactWith b identity res;
                          ioReturn ()
                        };
                      Nothing -> O.fatal ("invalid worker result: " ++ identity)
                    }
                  })
               jobs;
             S.mapM
               (\selected ->
                  do {
                    let {
                      name = J.getText "name" "" selected;
                      assemblyId = ("assemble-" ++ requestKey selected)
                    };
                    artifact <-
                      case Map.lookup compareString assemblyId doneResults of {
                        Just res -> checkedArtifactWith b assemblyId res;
                        Nothing -> artifactOfWith b directory invocation assemblyId
                      };
                    if J.getBool "publish" False selected
                    then B.queuePublication b name artifact
                    else ioReturn ();
                    ioReturn ((,) (requestKey selected) artifact)
                  })
               requests
           }
    };
  -- A killed coordinator releases its lock before every descendant is reaped.
  -- Fresh paths keep late writes from those workers out of the next build.
  execute b buildExecutables libraryOnly requests =
    B.withBufferedReport b
      (B.withScheduleCache b
         (do {
         let {
           limit = J.getText "jobs" "1" (B.config b)
         };
         let {
           timeout = J.getText "timeout" "1800" (B.config b)
         };
         O.require (positive limit) "--jobs must be a positive integer";
         O.require (positive timeout) "--timeout must be a positive integer";
         helper <- runner b;
         setEnv "MLF_BUILD_RUNNER" (J.getText "path" "" helper);
         gc <- if S.null requests then ioReturn J.empty else B.gcFlags b;
         let { strategy = hasStrategy (B.config b) };
         O.require (S.not (strategy && libraryOnly)) "a strategy build requires an executable target";
         let { config = B.config b;
               delegated = buildExecutables && S.not libraryOnly &&
                 (eqString (J.getText "schedule" "split" config) "fused" ||
                  eqString (J.getText "crate-layout" "multi" config) "single");
               explicitNative = eqString (J.getText "link-mode" "" config) "native" };
         O.require (S.not explicitNative || (B.supportsNativeCrates b &&
           S.all (\selected -> S.null (J.items (B.pgoForTarget b (M.rootPackage (B.graph b))
             (J.getText "name" "" selected)))) requests))
           "native crate linking requires a compatible target without whole-program PGO";
         if buildExecutables
         then S.mapM_ (\selected -> B.record b "build_strategies"
           (J.set "target" (J.get "name" selected) (effectiveStrategy b selected))) requests else ioReturn ();
         planned <- if delegated then ioReturn (S.map (planJob b) requests) else do {
           detailed <- planTargets b [] requests;
           ioReturn (if J.has "link-mode" config then splitJobs (J.getText "link-mode" "" config) detailed else detailed)
         };
         let {
           jobs =
             if libraryOnly
             then libraryJobs (B.graph b) (M.rootPackage (B.graph b)) J.empty
             else planned
         };
         nonce <-
           B.raw (B.directory b) ((:) (J.getText "path" "" helper) ((:) "--new-invocation-id" []));
         O.require (B.validDigest (J.str (O.trim nonce)))
           "build runner returned invalid invocation identity";
         let {
           directory = (B.directory b ++ ("/invocations/" ++ O.trim nonce))
         };
         present <- fileExists directory;
         existing <- directoryExists directory;
         O.require (S.not (present || existing)) "build runner reused an invocation identity";
         O.mkdir directory;
         S.mapM_ (\row -> O.mkdir (jobDirectory directory (jobId row))) jobs;
         let {
           context =
             J.set "nonce" (J.str (O.trim nonce))
               (B.info
                  ((:) ((,) "format" (J.num 1))
                     ((:) ((,) "graph" (graphJson (B.graph b)))
                        ((:) ((,) "config" (B.config b))
                           ((:) ((,) "tools" (B.tools b))
                              ((:) ((,) "initial" (B.initial b))
                                 ((:) ((,) "gc" gc) ((:) ((,) "jobs" (J.Array jobs)) []))))))))
         };
         let {
           contextPath = (directory ++ "/context.json")
         };
         J.write contextPath context;
         invocation <- fileDigest contextPath;
         manager <- getExecutablePath;
         let {
           header =
             (:) "MLF_BUILD_PLAN"
               ((:) "1" ((:) invocation ((:) limit ((:) (showInt (S.length jobs)) []))))
         };
         let {
           transport =
             O.pack
               (S.append header
                  (S.concatMap (transportTask manager directory invocation timeout) jobs))
         };
         let {
           planPath = (directory ++ "/plan.bin")
         };
         let {
           resultFile = (directory ++ "/runner-result.json")
         };
         writeFile planPath transport;
         digest <- fileDigest planPath;
         B.record b "scheduler"
           (J.set "invocation_id" (J.str invocation)
              (B.info
                 ((:) ((,) "helper" helper)
                    ((:) ((,) "plan" (J.str planPath))
                       ((:) ((,) "plan_digest" (J.str digest))
                          ((:) ((,) "jobs" (J.Array jobs)) []))))));
         if (readInt limit == 1) && S.not delegated
         then executeInProcess b helper gc directory invocation digest resultFile jobs requests
         else do {
                code <-
                  O.exec directory ((:) (J.getText "path" "" helper) ((:) planPath ((:) resultFile [])))
                    ""
                    (directory ++ "/runner.stdout")
                    (directory ++ "/runner.stderr")
                    (S.min 2147483647 ((readInt timeout * S.max 1 (S.length jobs)) + 60));
                present <- fileExists resultFile;
                O.require present ("build runner did not produce a result; see " ++ directory);
                outcome <- J.read resultFile;
                O.require
                  (J.equal (J.get "protocol_version" outcome) (J.num 1) &&
                   (J.getBool "complete" False outcome &&
                    (eqString (J.getText "invocation_id" "" outcome) invocation &&
                     (eqString (J.getText "plan_digest" "" outcome) digest &&
                      J.equal (J.get "jobs" outcome) (J.num (readInt limit))))))
                  "invalid or stale build runner result";
                let {
                  states = J.values (J.get "tasks" outcome)
                };
                O.require
                  ((S.length states == S.length jobs) &&
                   J.equal (J.stringArray (S.map jobId states)) (J.stringArray (S.map jobId jobs)))
                  "incomplete or reordered build runner result";
                B.record b "scheduler_results" outcome;
                S.mapM_
                  (\row ->
                     do {
                       let {
                         identity = jobId row
                       };
                       reportPresent <- fileExists (jobDirectory directory identity ++ "/build-report.json");
                       if reportPresent
                       then do {
                              report <- J.read (jobDirectory directory identity ++ "/build-report.json");
                              mergeReport b identity report
                            }
                       else ioReturn ()
                     })
                  jobs;
                failures <-
                  S.mapM
                    (\row ->
                       if eqString (J.getText "state" "" row) "failed"
                       then O.readOptional (jobDirectory directory (jobId row) ++ "/worker.stderr")
                       else ioReturn "")
                    states;
                O.require
                  ((code == 0) &&
                   (J.equal (J.get "exit_code" outcome) (J.num 0) &&
                    S.all
                      (\row ->
                         (eqString (J.getText "state" "" row) "succeeded" &&
                          J.equal (J.get "exit_code" row) (J.num 0)))
                      states))
                  ("build actions failed; see " ++ (resultFile ++ ("\n" ++ S.concatStrings failures)));
                actualHelper <- fileDigest (J.getText "path" "" helper);
                O.require (eqString actualHelper (J.getText "sha256" "" helper))
                  "build runner changed during invocation";
                S.mapM_
                  (\row ->
                     do {
                       ignored <- artifactOfWith b directory invocation (jobId row);
                       ioReturn ()
                     })
                  jobs;
                S.mapM
                  (\selected ->
                     do {
                       let {
                         name = J.getText "name" "" selected
                       };
                       artifact <- artifactOfWith b directory invocation ("assemble-" ++ requestKey selected);
                       if J.getBool "publish" False selected
                       then B.queuePublication b name artifact
                       else ioReturn ();
                       ioReturn ((,) (requestKey selected) artifact)
                     })
                  requests
              }
         }))
}
