-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Package.Manifest where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as S;
  import qualified Bootstrap.Dependency as D;
  import qualified Bootstrap.IndexVec as V;
  import qualified Bootstrap.Parser as P;
  import qualified Bootstrap.Lexer as Lexer;
  import qualified Bootstrap.Map as M;
  import qualified Package.OS as O;
  import qualified Package.Json as J;
  import qualified Package.Release as R;
  import qualified Package.Distribution as Distribution;
  data Package = Package String J.Json ([] Module);
  data Module = Module String String String ([] String);
  -- A package graph can reuse metadata only for an exact reread of the same
  -- source. The read and path validation still occur on every request.
  data ParsedModule = ParsedModule String SourceSyntax Module;
  parsedModule (ParsedModule _ _ m) = m;
  data PackageNode = PackageNode;
  data ModuleNode = ModuleNode;
  data PackageGraph = PackageGraph (V.Index PackageNode) (D.NamedGraph PackageNode Package)
                        (D.NamedGraph ModuleNode Module) ([] (V.Index ModuleNode)) |
                        WithParsedTargets PackageGraph (Map String ParsedModule);
  parsedTargets graph = case graph of {
    WithParsedTargets _ records -> records;
    _ -> M.empty
  };
  packageRoot (Package path _ _) = O.parent path;
  packagePath (Package path _ _) = path;
  packageData (Package _ value _) = value;
  packageName p = J.getText "name" "" (packageData p);
  isRelease p = J.has "release-sha256" (packageData p);
  crateIdentity p kind =
    (packageName p ++ ("/" ++ (J.getText "version" "" (packageData p) ++ ("/" ++ kind))));
  packageModules (Package _ _ modules) = modules;
  moduleName (Module name _ _ _) = name;
  moduleSource (Module _ _ source _) = source;
  moduleOwner (Module _ owner _ _) = owner;
  moduleImports (Module _ _ _ imports) = imports;
  keys value = S.map S.fst (J.items value);
  requireId :: forall d a. String -> D.NamedGraph d a -> String -> V.Index d;
  requireId label graph name = S.fromMaybe (panic (label ++ name)) (D.graphId graph name);
  buildPackageGraph root ps ms =
    let {
      pkgs = D.buildGraph packageName
               (\p -> S.sortBy compareString (keys (J.getObject "dependencies" (packageData p))))
               (\name -> panic ("missing package " ++ name)) ps;
      mods = D.buildGraph moduleName moduleImports (\name -> panic ("missing module " ++ name)) ms;
      roots = S.map (requireId "missing module " mods) (S.sortBy compareString (S.map moduleName ms));
      order = S.reverse (D.finishOrder (D.graphRows mods) roots)
    } in PackageGraph (requireId "missing package " pkgs root) pkgs mods order;
  packageGraph graph = case graph of {
    PackageGraph _ pkgs _ _ -> pkgs;
    WithParsedTargets original _ -> packageGraph original
  };
  rootPackage graph = case graph of {
    PackageGraph root pkgs _ _ -> V.at (D.graphNodes pkgs) root;
    WithParsedTargets original _ -> rootPackage original
  };
  packages graph = V.toList (D.graphNodes (packageGraph graph));
  modules graph = case graph of {
    PackageGraph _ _ mods order -> S.map (V.at (D.graphNodes mods)) order;
    WithParsedTargets original _ -> modules original
  };
  packageId graph = requireId "missing package " (packageGraph graph);
  packageAt graph = V.at (D.graphNodes (packageGraph graph));
  directPackages graph p =
    S.map (packageAt graph) (D.neighbors (D.graphRows (packageGraph graph)) (packageId graph (packageName p)));
  lower n = ((n >= 97) && (n <= 122));
  upper n = ((n >= 65) && (n <= 90));
  digit n = ((n >= 48) && (n <= 57));
  codes text = S.map (stringCodeAt text) (S.range 0 (stringLength text - 1));
  validName text =
    ((stringLength text > 0) &&
     (lower (stringCodeAt text 0) &&
      S.all (\c -> (lower c || (digit c || (c == 45)))) (codes text)));
  validModule text =
    (S.all
       (\part ->
          ((stringLength part > 0) &&
           (upper (stringCodeAt part 0) &&
            S.all (\c -> (lower c || (upper c || (digit c || ((c == 95) || (c == 39))))))
              (codes part))))
       (O.split 46 text) &&
     S.not (eqString text "Prelude" || eqString text "MLF.Primitive"));
  validVersion text =
    let {
      parts = O.split 46 text
    } in
    ((S.length parts == 3) &&
     S.all (\part -> ((stringLength part > 0) && S.all digit (codes part))) parts);
  localFile root value =
    do {
      let {
        name = J.text value
      };
      O.require ((stringLength name > 0) && (S.not (O.absolute name) && S.not (O.drivePath name)))
        "source paths must be relative";
      present <- fileExists (O.join root name);
      O.require present ("missing source: " ++ O.join root name);
      actual <- canonicalPath (O.join root name);
      let {
        path = O.normalize actual
      };
      O.require (O.starts (root ++ "/") path) ("source path outside package: " ++ path);
      ioReturn path
    };
  readModule owner source = readModuleWithSyntax "" owner source;
  readModuleWithSyntax expected owner source = ioBind
    (readModuleUsing M.empty expected owner source) (\record -> ioReturn (parsedModule record));
  readModuleUsing records = readModuleLooking (\source -> M.lookup compareString source records);
  readModuleLooking find expected owner source = do {
    text <- readSourceText expected source;
    let { parse = case P.parseModuleCheckingSyntax "main" (P.AssertSourceSyntax (matchSourceSyntax expected source)) source text of {
        Left error -> O.fatal error;
        Right parsed ->
          case parsed of {
            SourceModule _ _ _ imports _ _ _ _ _ syntax _ ->
              ioReturn
                (ParsedModule text syntax (Module (P.moduleIdentity parsed) owner source
                   (S.nubBy eqString
                      (S.filter (\n -> S.not (eqString n "Prelude" || eqString n "MLF.Primitive"))
                         (S.map
                            (\entry ->
                               case entry of {
                                 Import name _ _ _ -> name
                               })
                            imports)))))
          }
      } } in case find source of {
        Just saved@(ParsedModule previous syntax m) ->
          if eqString (moduleOwner m) owner && eqString previous text
          then case matchSourceSyntax expected source syntax of { Left e -> O.fatal e; Right () -> ioReturn saved }
          else parse;
        Nothing -> parse
      }
  };
  sourceSyntaxExpectation value fallback = J.getText "source-syntax" fallback value;
  validateSourceSyntax expected source =
    withSourceSyntax expected source (\_ _ -> ioReturn ());
  readSourceText expected source =
    do {
      O.require (S.elem eqString expected ((:) "" (O.words "legacy-emlf-v1 shared-haskell-v1 mlf-haskell-v1")))
        "unsupported source-syntax; expected legacy-emlf-v1, shared-haskell-v1 or mlf-haskell-v1";
      readFile source
    };
  matchSourceSyntax expected source syntax =
    if eqString expected "" || eqString expected (Lexer.sourceSyntaxName syntax)
    then Right ()
    else Left (source ++ ": source-syntax does not match source marker");
  withSourceSyntax :: forall a. String -> String -> (SourceSyntax -> String -> IO a) -> IO a;
  withSourceSyntax expected source action =
    do {
      text <- readSourceText expected source;
      case Lexer.sourceSyntax source text of {
        Left error -> O.fatal error;
        Right syntax -> case matchSourceSyntax expected source syntax of {
          Left error -> O.fatal error;
          Right () -> action syntax text
        }
      }
    };
  readModules root owner value = readModulesWithSyntax "" root owner value;
  readModulesWithSyntax expected root owner value = readModuleList
    (\m -> m) (readModuleWithSyntax expected) root owner value;
  readModuleList project readOne root owner value =
    S.mapM
      (\entry ->
         do {
           let {
             name = S.fst entry
           };
           O.require (validModule name) ("invalid or reserved module name: " ++ name);
           source <- localFile root (S.snd entry);
           row <- readOne owner source;
           let { m = project row };
           O.require (eqString name (moduleName m))
             ("manifest declares " ++ (name ++ (", source declares " ++ moduleName m)));
           ioReturn row
         })
      (J.items value);
  fields value allowed context = J.fields value (O.words allowed) context;
  readPackage = readPackageUsing readModulesWithSyntax;
  readPackageUsing targetModules path =
    do {
      value <- J.read path;
      fields value "format name version dependencies library executables tests source-syntax" path;
      O.require (J.equal (J.get "format" value) (J.num 1)) (path ++ ": expected format 1");
      let {
        name = J.getText "name" "" value
      };
      O.require (validName name) (path ++ ": invalid package name");
      O.require (validVersion (J.getText "version" "" value)) "version must be MAJOR.MINOR.PATCH";
      let {
        deps = J.getObject "dependencies" value
      };
      S.mapM_
        (\entry ->
           do {
             O.require (validName (S.fst entry)) "invalid dependency name";
             let {
               dep = S.snd entry
             };
             fields dep "path release github sha256 asset_sha256" ("dependency " ++ S.fst entry);
             O.require
               (S.length (S.filter (\key -> J.has key dep) (O.words "path release github")) == 1)
               "dependency must select exactly one of path, release, or github";
             if J.has "github" dep
             then Distribution.validateDependency dep
             else if J.has "release" dep
                  then do {
                         O.require (S.not (J.has "asset_sha256" dep))
                           "asset_sha256 requires a GitHub release dependency";
                         O.require (stringLength (J.getText "release" "" dep) > 0)
                           "dependency requires a release directory";
                         O.require (validDigest (J.getText "sha256" "" dep))
                           "release dependency requires a lowercase SHA-256 pin"
                       }
                  else do {
                         O.require (S.not (J.has "sha256" dep || J.has "asset_sha256" dep))
                           "sha256 requires a release dependency";
                         O.require (stringLength (J.getText "path" "" dep) > 0)
                           "dependency requires a local path"
                       }
           })
        (J.items deps);
      fields (J.getObject "library" value) "modules" "library";
      ms <-
        readModulesWithSyntax (sourceSyntaxExpectation value "") (O.parent path) name
          (J.getObject "modules" (J.getObject "library" value));
      let {
        p = Package path value ms
      };
      S.mapM_ (validateTargetUsing targetModules p False) (J.items (J.getObject "executables" value));
      S.mapM_ (validateTargetUsing targetModules p True) (J.items (J.getObject "tests" value));
      O.require
        (S.not (S.null ms) ||
         (S.not (S.null (keys (J.getObject "executables" value))) ||
          S.not (S.null (keys (J.getObject "tests" value)))))
        "package contains no targets";
      ioReturn p
    };
  validDigest text =
    ((stringLength text == 64) &&
     S.all (\c -> (digit c || ((c >= 97) && (c <= 102)))) (codes text));
  readRelease path digest =
    do {
      value <- R.readPinnedManifest (O.parent path) digest;
      let {
        name = J.getText "name" "" value
      };
      O.require (validName name && validVersion (J.getText "version" "" value))
        "invalid release package identity";
      let {
        names = J.getStrings "modules" value
      };
      O.require
        (S.not (S.null names) &&
         (S.all validModule names && (S.length names == S.length (S.nubBy eqString names))))
        "invalid release module inventory";
      let {
        releaseData =
          J.set "release-sha256" (J.str digest)
            (J.set "version" (J.get "version" value) (J.set "name" (J.str name) J.empty))
      };
      ioReturn
        (Package path releaseData (S.map (\moduleName -> Module moduleName name "" []) names))
    };
  visitRelease path digest done = visitReleaseFrom path digest J.Null done;
  visitReleaseFrom path digest origin done =
    do {
      original <- readRelease path digest;
      let {
        p =
          case original of {
            Package source value modules ->
              if J.equal origin J.Null
              then original
              else Package source (J.set "github-source" origin value) modules
          }
      };
      case S.find (\q -> eqString (packageName p) (packageName q)) done of {
        Just q ->
          do {
            O.require
              (isRelease q && eqString digest (J.getText "release-sha256" "" (packageData q)))
              ("conflicting release for package " ++ packageName p);
            O.require (J.equal origin (J.getOr "github-source" J.Null (packageData q)))
              ("conflicting release source for package " ++ packageName p);
            ioReturn done
          };
        Nothing -> ioReturn (S.snoc done p)
      }
    };
  validateTarget = validateTargetUsing readModulesWithSyntax;
  validateTargetUsing targetModules p testing entry =
    do {
      let {
        name = S.fst entry
      };
      let {
        target = S.snd entry
      };
      O.require (validName name) ("invalid target name: " ++ name);
      if (testing && J.has "command" target)
      then do {
             fields target "command requires" ("test " ++ name);
             let {
               argv = J.getStrings "command" target
             };
             O.require (S.not (S.null argv) && S.all (\x -> (stringLength x >= 0)) argv)
               "test command cannot be empty";
             let {
               required = J.getStrings "requires" target
             };
             O.require (S.all (\n -> J.has n (J.getObject "executables" (packageData p))) required)
               "unknown required executable"
           }
      else do {
             fields target
               "main modules dependencies link profile source-syntax no-prelude arguments stdin stdout"
               ("target " ++ name);
             let {
               dependencies = targetDependencyNames p target
             };
             O.require (S.length (S.nubBy eqString dependencies) == S.length dependencies)
               "duplicate target dependency";
             O.require
               (S.all (\name -> J.has name (J.getObject "dependencies" (packageData p)))
                  dependencies)
               "target dependency is not a direct package dependency";
             source <- localFile (packageRoot p) (J.get "main" target);
             let {
               syntax = sourceSyntaxExpectation target (sourceSyntaxExpectation (packageData p) "")
             };
             validateSourceSyntax syntax source;
             ms <-
               targetModules syntax (packageRoot p) (packageName p)
                 (J.getObject "modules" target);
             O.require
               (S.elem eqString (J.getText "link" "separate" target) (O.words "separate source"))
               "invalid link mode";
             O.require
               (S.elem eqString (J.getText "profile" "compact-gc" target)
                  (O.words "compact-gc compiler"))
               "invalid runtime profile; expected compact-gc (compiler is a compatibility alias)";
             O.require
               (J.getBool "no-prelude" False target || S.not (J.getBool "no-prelude" False target))
               "invalid no-prelude";
             O.require (S.all (\x -> (stringLength x >= 0)) (J.getStrings "arguments" target))
               "invalid arguments";
             O.require
               ((stringLength (J.getText "stdin" "" target) >= 0) &&
                (stringLength (J.getText "stdout" "" target) >= 0))
               "invalid test streams";
             O.require (S.not testing || J.has "stdout" target) "expected stdout is required"
           }
    };
  visit :: String -> [] String -> [] Package -> IO ([] Package);
  visit path trail done = visitWith J.empty path trail done;
  visitWith :: J.Json -> String -> [] String -> [] Package -> IO ([] Package);
  visitWith = visitReading readPackage;
  visitReading reader options path trail done =
    do {
      canonical <- canonicalPath path;
      O.require (S.not (S.elem eqString canonical trail))
        ("dependency cycle: " ++ S.intercalate " -> " (S.snoc trail canonical));
      case S.find (\p -> eqString canonical (packagePath p)) done of {
        Just _ -> ioReturn done;
        Nothing ->
          do {
            p <- reader canonical;
            O.require (S.not (S.any (\q -> eqString (packageName p) (packageName q)) done))
              ("package " ++ (packageName p ++ " resolves to multiple local paths"));
            children <-
              visitDependenciesReading reader options p (S.snoc trail canonical) done
                (S.sortBy (\a b -> compareString (S.fst a) (S.fst b))
                   (J.items (J.getObject "dependencies" (packageData p))));
            O.require (S.not (S.any (\q -> eqString (packageName p) (packageName q)) children))
              ("package " ++ (packageName p ++ " resolves to multiple local paths"));
            ioReturn (S.snoc children p)
          }
      }
    };
  visitDependencies :: J.Json ->
                       Package ->
                       [] String ->
                       [] Package -> [] ((,) String J.Json) -> IO ([] Package);
  visitDependencies = visitDependenciesReading readPackage;
  visitDependenciesReading reader options p trail done deps =
    case deps of {
      [] -> ioReturn done;
      (:) ((,) name dep) rest ->
        do {
          let {
            remote = J.has "github" dep
          };
          let {
            released = (remote || J.has "release" dep)
          };
          path <-
            if remote
            then Distribution.fetch options dep
            else canonicalPath
                   (O.join
                      (O.join (packageRoot p)
                         (J.getText (if released then "release" else "path") "" dep))
                      (if released then "release.json" else "mlf-package.json"));
          next <-
            if released
            then visitReleaseFrom path (J.getText "sha256" "" dep) (if remote then dep else J.Null)
                   done
            else visitReading reader options path trail done;
          let {
            child =
              if released
              then S.fromMaybe (panic "missing release dependency")
                     (S.find
                        (\q ->
                           (isRelease q &&
                            eqString (J.getText "release-sha256" "" (packageData q))
                              (J.getText "sha256" "" dep)))
                        next)
              else S.fromMaybe (panic "missing dependency")
                     (S.find (\q -> eqString path (packagePath q)) next)
          };
          O.require (eqString name (packageName child))
            ("dependency " ++ (name ++ (" resolves to package " ++ packageName child)));
          visitDependenciesReading reader options p trail next rest
        }
    };
  targetDependencyNames p target =
    S.sortBy compareString
      (if J.has "dependencies" target
       then J.getStrings "dependencies" target
       else keys (J.getObject "dependencies" (packageData p)));
  targetDependencies graph p target =
    if J.has "dependencies" target
    then S.map (\name -> packageAt graph (packageId graph name)) (targetDependencyNames p target)
    else directPackages graph p;
  visibleModules p direct =
    S.concatMap (\q -> S.map moduleName (packageModules q)) ((:) p direct);
  checkImports graph p local =
    let { visible = S.append (visibleModules p (directPackages graph p)) (S.map moduleName local) } in
    S.mapM_
      (\m ->
         S.mapM_
           (\name ->
              O.require (S.elem eqString name visible)
                (packageName p ++
                 (":" ++
                  (moduleName m ++
                   (": import " ++
                    (name ++ " is not declared in this package or a direct dependency"))))))
           (moduleImports m))
      local;
  targetCrateModules graph p target = ioBind (targetModuleReads graph p target)
    (\((,) name records) -> ioReturn ((,) name (S.map parsedModule records)));
  targetModuleReads graph = targetModuleReadsUsing (readModuleUsing (parsedTargets graph) "") graph;
  targetModuleReadsUsing reader graph p target =
    do {
      saved <- readModuleList parsedModule reader (packageRoot p) (packageName p) (J.getObject "modules" target);
      let { local = S.map parsedModule saved };
      source <- localFile (packageRoot p) (J.get "main" target);
      readEntry <- reader (packageName p) source;
      let { entry = parsedModule readEntry };
      O.require (S.not (S.any (\m -> eqString (moduleName m) (moduleName entry)) local))
        "entry module also appears in target modules";
      let {
        private = (:) entry local
      };
      O.require
        (S.not
           (S.any (\m -> S.any (\n -> eqString (moduleName m) (moduleName n)) (modules graph))
              private))
        "entry/private module conflicts with a library module";
      let {
        visible =
          S.append (visibleModules p (targetDependencies graph p target))
            (S.map moduleName private)
      };
      S.mapM_
        (\m ->
           S.mapM_
             (\name ->
                O.require (S.elem eqString name visible)
                  (packageName p ++
                   (":" ++
                    (moduleName m ++
                     (": import " ++
                      (name ++
                       " is not declared in this target or a selected direct dependency"))))))
             (moduleImports m))
        private;
      ioReturn ((,) (moduleName entry) ((:) readEntry saved))
    };
  load path = loadWith path J.empty;
  loadWith path options =
    do {
      let {
        selected =
          J.set "cache-dir"
            (J.getOr "cache-dir" (J.str (O.parent path ++ "/.mlf-build/cache")) options)
            options
      };
      -- Keep one bounded table for the sequential manifest walk. Dependency
      -- traversal and later target admission still reopen every source.
      slot <- stToIO (newSTArray 1 ((,) 4194304 M.empty));
      let {
        readTarget expected owner path = do {
          saved@((,) _ records) <- stToIO (readSTArray slot 0);
          row <- readModuleUsing records expected owner path;
          let { next = rememberModule 128 saved row };
          seq next (stToIO (writeSTArray slot 0 next));
          ioReturn (parsedModule row)
        };
        targetModules expected = readModuleList (\m -> m) (readTarget expected)
      };
      ps <- visitReading (readPackageUsing targetModules) selected path [] [];
      (,) _ checkedTargets <- stToIO (readSTArray slot 0);
      admitPackages checkedTargets ps
    };
  -- Validation reads are transient. Publish only sources admitted by the
  -- graph, using the usual order and budget even when a file has changed.
  admitPackages checkedTargets ps =
    do {
      let {
        p = S.last ps
      };
      let {
        ms = S.concatMap packageModules ps
      };
      O.require (S.length (S.nubBy eqString (S.map moduleName ms)) == S.length ms)
        "module is provided by multiple packages";
      let {
        graph = buildPackageGraph (packageName p) ps ms
      };
      S.mapM_ (\q -> checkImports graph q (packageModules q)) ps;
      let {
        visitTarget q saved@((,) remaining records) target =
          if J.has "main" target then do {
            let {
              find source = case M.lookup compareString source records of {
                Just record -> Just record;
                Nothing -> M.lookup compareString source checkedTargets
              }
            };
            parsed <- targetModuleReadsUsing (readModuleLooking find "") graph q target;
            let { next = S.foldlStrict (rememberModule 512) saved (S.snd parsed) };
            seq next (ioReturn next)
          } else ioReturn saved;
        visitPackage saved q = S.foldM (visitTarget q) saved
          (S.map S.snd (S.append (J.items (J.getObject "executables" (packageData q)))
            (J.items (J.getObject "tests" (packageData q)))))
      };
      -- Bound retained UTF-8 contents across the complete graph, including
      -- packages that contribute many targets. Unstored modules parse as usual.
      (,) remaining records <- S.foldM visitPackage ((,) 8388608 M.empty) ps;
      ioReturn (WithParsedTargets graph records)
    };
  rememberModule entries saved@((,) remaining records) row@(ParsedModule text _ m) =
    if M.size records >= entries then saved else let {
      path = moduleSource m; size = stringUtf8Length text
    } in if size > remaining || M.member compareString path records then saved
    else let { budget = remaining - size; next = M.insert compareString path row records } in
      seq budget (seq next ((,) budget next));
  libraryDependencies graph p =
    S.map (\q -> crateIdentity q "library")
      (S.filter (\q -> S.not (S.null (packageModules q)))
         (directPackages graph p));
  targetLibraryDependencies graph p target =
    S.map (\q -> crateIdentity q "library")
      (S.filter (\q -> S.not (S.null (packageModules q))) (targetDependencies graph p target));
  targetCrateDependencies graph p target =
    S.append (targetLibraryDependencies graph p target)
      (if S.null (packageModules p) then [] else (:) (crateIdentity p "library") []);
  cratePlanRow identity entry ms deps =
    J.Object
      ((:) ((,) "crate" (J.str identity))
         ((:) ((,) "entry" (J.str entry))
            ((:) ((,) "modules" (J.stringArray (S.sortBy compareString (S.map moduleName ms))))
               ((:) ((,) "dependencies" (J.stringArray deps)) []))));
  cratePlan graph =
    do {
      let {
        p = rootPackage graph
      };
      let {
        libraries =
          S.map
            (\q ->
               cratePlanRow (crateIdentity q "library") "" (packageModules q)
                 (libraryDependencies graph q))
            (S.filter (\q -> S.not (S.null (packageModules q))) (packages graph))
      };
      executables <-
        S.mapM
          (\((,) name target) ->
             do {
               boundValueShared1 <- targetCrateModules graph p target;
               case boundValueShared1 of {
                 (,) entry ms ->
                   do {
                     ioReturn
                       (cratePlanRow (crateIdentity p ("target-" ++ name)) entry ms
                          (targetCrateDependencies graph p target))
                   }
               }
             })
          (J.items (J.getObject "executables" (packageData p)));
      tests <-
        S.mapM
          (\((,) name target) ->
             do {
               boundValueShared2 <- targetCrateModules graph p target;
               case boundValueShared2 of {
                 (,) entry ms ->
                   do {
                     ioReturn
                       (cratePlanRow (crateIdentity p ("target-test-" ++ name)) entry ms
                          (targetCrateDependencies graph p target))
                   }
               }
             })
          (S.filter (\entry -> J.has "main" (S.snd entry))
             (J.items (J.getObject "tests" (packageData p))));
      ioReturn (J.Array (S.append libraries (S.append executables tests)))
    };
  sourceFiles = sourceFilesUsing M.empty;
  sourceFilesUsing records p =
    if isRelease p
    then ioReturn []
    else do {
           nested <-
             S.mapM
               (\target ->
                  if J.has "main" target
                  then do {
                         source <- localFile (packageRoot p) (J.get "main" target);
                         let {
                           syntax =
                             sourceSyntaxExpectation target
                               (sourceSyntaxExpectation (packageData p) "")
                         };
                         validateSourceSyntax syntax source;
                         ms <-
                           readModuleList parsedModule (readModuleUsing records syntax) (packageRoot p) (packageName p)
                             (J.getObject "modules" target);
                         ioReturn ((:) source (S.map (\r -> moduleSource (parsedModule r)) ms))
                       }
                  else ioReturn [])
               (S.map S.snd
                  (S.append (J.items (J.getObject "executables" (packageData p)))
                     (J.items (J.getObject "tests" (packageData p)))));
           ioReturn
             (S.sortBy compareString
                (S.nubBy eqString
                   (S.append (S.map moduleSource (packageModules p)) (S.concat nested))))
         };
  snapshot graph =
    do {
      rows <-
        S.mapM
          (\p ->
             do {
               if isRelease p
               then do {
                      ignored <-
                        readRelease (packagePath p) (J.getText "release-sha256" "" (packageData p));
                      ioReturn ()
                    }
               else ioReturn ();
               paths <- sourceFilesUsing (parsedTargets graph) p;
               hashes <-
                 S.mapM
                   (\path ->
                      do {
                        hash <- fileDigest path;
                        ioReturn ((,) (O.relative (packageRoot p) path) (J.str hash))
                      })
                   paths;
               manifest <- fileDigest (packagePath p);
               let {
                 row =
                   J.Object
                     ((:) ((,) "name" (J.str (packageName p)))
                        ((:) ((,) "version" (J.get "version" (packageData p)))
                           ((:)
                              ((,) "path"
                                 (J.str
                                    (O.relative (packageRoot (rootPackage graph)) (packageRoot p))))
                              ((:) ((,) "manifest" (J.str manifest))
                                 ((:) ((,) "sources" (J.Object hashes)) [])))))
               };
               let {
                 released = if isRelease p then J.set "release" (J.str manifest) row else row
               };
               let {
                 source = J.getOr "github-source" J.Null (packageData p)
               };
               ioReturn
                 (if J.equal source J.Null
                  then released
                  else J.set "source" source
                         (J.Object
                            (S.filter (\entry -> S.not (eqString (S.fst entry) "path"))
                               (J.items released))))
             })
          (packages graph);
      ioReturn
        (J.Object ((:) ((,) "format" (J.num 1)) ((:) ((,) "packages" (J.Array rows)) [])))
    }
}
