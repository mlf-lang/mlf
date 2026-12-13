-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Package.Manifest where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as S;
  import qualified Bootstrap.Map as Map;
  import qualified Bootstrap.Dependency as D;
  import qualified Bootstrap.IndexVec as V;
  import qualified Bootstrap.Parser as P;
  import qualified Bootstrap.Lexer as Lexer;
  import qualified Bootstrap.ArtifactStorage as Storage;
  import qualified Bootstrap.Bitstream as Bytes;
  import qualified Package.OS as O;
  import qualified Package.Json as J;
  import qualified Package.Release as R;
  import qualified Package.Distribution as Distribution;
  data Package = Package String J.Json ([] Module);
  data Module = Module String String String ([] String);
  data PackageNode = PackageNode;
  data ModuleNode = ModuleNode;
  data PackageGraph = PackageGraph (V.Index PackageNode) (D.NamedGraph PackageNode Package)
                        (D.NamedGraph ModuleNode Module) ([] (V.Index ModuleNode))
                        Bool
                        (Map String ((,) String ((,) String Module)))
                        (Map String String)
                        (Map String String);
  data LoadCache = LoadCache (STArray IOWorld (Map String ((,) String ((,) String Module))))
                     (STArray IOWorld (Map String ((,) String String)))
                     (STArray IOWorld (Map String String))
                     (STArray IOWorld (Map String String));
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
    buildPackageGraphUsing root ps ms False Map.empty Map.empty Map.empty;
  buildPackageGraphWithCache root ps ms parsed manifests bindings =
    buildPackageGraphUsing root ps ms True parsed manifests bindings;
  buildPackageGraphUsing root ps ms validated parsed manifests bindings =
    let {
      pkgs = D.buildGraph packageName
               (\p -> S.sortBy compareString (keys (J.getObject "dependencies" (packageData p))))
               (\name -> panic ("missing package " ++ name)) ps;
      mods = D.buildGraph moduleName moduleImports (\name -> panic ("missing module " ++ name)) ms;
      roots = S.map (requireId "missing module " mods) (S.sortBy compareString (S.map moduleName ms));
      order = S.reverse (D.finishOrder (D.graphRows mods) roots)
    } in PackageGraph (requireId "missing package " pkgs root) pkgs mods order validated parsed manifests bindings;
  packageGraph (PackageGraph _ pkgs _ _ _ _ _ _) = pkgs;
  rootPackage (PackageGraph root pkgs _ _ _ _ _ _) = V.at (D.graphNodes pkgs) root;
  packages graph = V.toList (D.graphNodes (packageGraph graph));
  modules (PackageGraph _ _ mods order _ _ _ _) = S.map (V.at (D.graphNodes mods)) order;
  packageValidated (PackageGraph _ _ _ _ validated _ _ _) = validated;
  packageValidatedModules (PackageGraph _ _ _ _ _ parsed _ _) = parsed;
  packageValidatedManifests (PackageGraph _ _ _ _ _ _ manifests _) = manifests;
  packageValidatedBindings (PackageGraph _ _ _ _ _ _ _ bindings) = bindings;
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
  declaredBindingKey root name = root ++ (stringFromCode 0 ++ name);
  localFileBound :: Maybe LoadCache -> String -> J.Json -> IO String;
  localFileBound cache root value =
    do {
      path <- localFile root value;
      case cache of {
        Nothing -> ioReturn path;
        Just (LoadCache _ _ _ bindSlot) ->
          do {
            let {
              key = declaredBindingKey root (J.text value)
            };
            saved <- stToIO (readSTArray bindSlot 0);
            case Map.lookup compareString key saved of {
              Just expected ->
                do {
                  O.require (eqString path expected)
                    "package sources or manifests changed during build/test";
                  ioReturn path
                };
              Nothing ->
                do {
                  stToIO (writeSTArray bindSlot 0 (Map.insert compareString key path saved));
                  ioReturn path
                }
            }
          }
      }
    };
  localFileFromGraph :: PackageGraph -> String -> J.Json -> IO String;
  localFileFromGraph graph root value =
    do {
      path <- localFile root value;
      if packageValidated graph
      then do {
             let {
               key = declaredBindingKey root (J.text value)
             };
             case Map.lookup compareString key (packageValidatedBindings graph) of {
               Just expected ->
                 do {
                   O.require (eqString path expected)
                     "package sources or manifests changed during build/test";
                   ioReturn path
                 };
               Nothing -> O.fatal "package sources or manifests changed during build/test"
             }
           }
      else ioReturn path
    };
  readTextWithDigest :: String -> IO ((,) String String);
  readTextWithDigest path =
    do {
      raw <- Storage.readRaw path;
      case raw of {
        Left error -> O.fatal error;
        Right bytes ->
          do {
            digest <- byteArrayDigest bytes;
            decoded <- Bytes.strictUtf8 Storage.maxBytes bytes;
            case decoded of {
              Left error -> O.fatal error;
              Right text -> ioReturn ((,) digest text)
            }
          }
      }
    };
  readModule owner source = readModuleWithSyntax "" owner source;
  readModuleWithSyntax expected owner source =
    do {
      parsed <- readModuleWithSyntaxDigest expected owner source;
      case parsed of {
        (,) _ ((,) _ m) -> ioReturn m
      }
    };
  readModuleWithSyntaxDigest :: String -> String -> String -> IO ((,) String ((,) String Module));
  readModuleWithSyntaxDigest expected owner source =
    withSourceSyntaxDigest expected source
      (\digest syntax text ->
         case P.parseModuleSelectedInPackage "main" syntax source text of {
           Left error -> O.fatal error;
           Right parsed ->
             case parsed of {
               SourceModule _ _ _ imports _ _ _ _ _ _ _ ->
                 ioReturn
                   ((,) digest
                      ((,) (Lexer.sourceSyntaxName syntax)
                         (Module (P.moduleIdentity parsed) owner source
                            (S.nubBy eqString
                               (S.filter (\n -> S.not (eqString n "Prelude" || eqString n "MLF.Primitive"))
                                  (S.map
                                     (\entry ->
                                        case entry of {
                                          Import name _ _ _ -> name
                                        })
                                     imports))))))
             }
         });
  checkExpectedSourceSyntax :: String -> IO ();
  checkExpectedSourceSyntax expected =
    O.require (S.elem eqString expected ((:) "" (O.words "legacy-emlf-v1 shared-haskell-v1 mlf-haskell-v1")))
      "unsupported source-syntax; expected legacy-emlf-v1, shared-haskell-v1 or mlf-haskell-v1";
  readModuleCached :: Maybe LoadCache -> String -> String -> String -> IO Module;
  readModuleCached cache expected owner source =
    case cache of {
      Nothing -> readModuleWithSyntax expected owner source;
      Just (LoadCache moduleSlot syntaxSlot _ _) ->
        do {
          checkExpectedSourceSyntax expected;
          saved <- stToIO (readSTArray moduleSlot 0);
          case Map.lookup compareString source saved of {
            Just ((,) savedDigest ((,) savedSyntax (Module name _ src imps))) ->
              do {
                actual <- fileDigest source;
                O.require (eqString actual savedDigest)
                  "package sources or manifests changed during build/test";
                O.require (eqString expected "" || eqString expected savedSyntax)
                  (source ++ ": source-syntax does not match source marker");
                ioReturn (Module name owner src imps)
              };
            Nothing ->
              do {
                entry <- readModuleWithSyntaxDigest expected owner source;
                case entry of {
                  (,) digest ((,) syntaxName m) ->
                    do {
                      savedSyntaxes <- stToIO (readSTArray syntaxSlot 0);
                      case Map.lookup compareString source savedSyntaxes of {
                        Just ((,) synDigest synSyntax) ->
                          O.require (eqString digest synDigest && eqString syntaxName synSyntax)
                            "package sources or manifests changed during build/test";
                        Nothing ->
                          stToIO (writeSTArray syntaxSlot 0 (Map.insert compareString source ((,) digest syntaxName) savedSyntaxes))
                      };
                      next <- stToIO (readSTArray moduleSlot 0);
                      stToIO (writeSTArray moduleSlot 0 (Map.insert compareString source ((,) digest ((,) syntaxName m)) next));
                      ioReturn m
                    }
                }
              }
          }
        }
    };
  readModuleFromGraph :: PackageGraph -> String -> String -> String -> IO Module;
  readModuleFromGraph graph expected owner source =
    do {
      checkExpectedSourceSyntax expected;
      if packageValidated graph
      then case Map.lookup compareString source (packageValidatedModules graph) of {
             Just ((,) savedDigest ((,) savedSyntax (Module name _ src imps))) ->
               do {
                 actual <- fileDigest source;
                 O.require (eqString actual savedDigest)
                   "package sources or manifests changed during build/test";
                 O.require (eqString expected "" || eqString expected savedSyntax)
                   (source ++ ": source-syntax does not match source marker");
                 ioReturn (Module name owner src imps)
               };
             Nothing -> O.fatal "package sources or manifests changed during build/test"
           }
      else readModuleWithSyntax expected owner source
    };
  sourceSyntaxExpectation value fallback = J.getText "source-syntax" fallback value;
  validateSourceSyntax expected source =
    withSourceSyntax expected source (\_ _ -> ioReturn ());
  validateSourceSyntaxCached :: Maybe LoadCache -> String -> String -> IO ();
  validateSourceSyntaxCached cache expected source =
    case cache of {
      Nothing -> validateSourceSyntax expected source;
      Just (LoadCache moduleSlot syntaxSlot _ _) ->
        do {
          checkExpectedSourceSyntax expected;
          saved <- stToIO (readSTArray moduleSlot 0);
          case Map.lookup compareString source saved of {
            Just ((,) savedDigest ((,) savedSyntax _)) ->
              do {
                actual <- fileDigest source;
                O.require (eqString actual savedDigest)
                  "package sources or manifests changed during build/test";
                O.require (eqString expected "" || eqString expected savedSyntax)
                  (source ++ ": source-syntax does not match source marker")
              };
            Nothing ->
              do {
                savedSyntaxes <- stToIO (readSTArray syntaxSlot 0);
                case Map.lookup compareString source savedSyntaxes of {
                  Just ((,) savedDigest savedSyntax) ->
                    do {
                      actual <- fileDigest source;
                      O.require (eqString actual savedDigest)
                        "package sources or manifests changed during build/test";
                      O.require (eqString expected "" || eqString expected savedSyntax)
                        (source ++ ": source-syntax does not match source marker")
                    };
                  Nothing ->
                    withSourceSyntaxDigest expected source
                      (\digest syntax _ ->
                         do {
                           next <- stToIO (readSTArray syntaxSlot 0);
                           stToIO
                             (writeSTArray syntaxSlot 0
                                (Map.insert compareString source ((,) digest (Lexer.sourceSyntaxName syntax)) next))
                         })
                }
              }
          }
        }
    };
  withSourceSyntax :: forall a. String -> String -> (SourceSyntax -> String -> IO a) -> IO a;
  withSourceSyntax expected source action =
    do {
      checkExpectedSourceSyntax expected;
      text <- readFile source;
      case Lexer.sourceSyntax source text of {
        Left error -> O.fatal error;
        Right syntax -> do {
          O.require (eqString expected "" || eqString expected (Lexer.sourceSyntaxName syntax))
            (source ++ ": source-syntax does not match source marker");
          action syntax text
        }
      }
    };
  withSourceSyntaxDigest :: forall a. String -> String -> (String -> SourceSyntax -> String -> IO a) -> IO a;
  withSourceSyntaxDigest expected source action =
    do {
      checkExpectedSourceSyntax expected;
      loaded <- readTextWithDigest source;
      case loaded of {
        (,) digest text ->
          case Lexer.sourceSyntax source text of {
            Left error -> O.fatal error;
            Right syntax -> do {
              O.require (eqString expected "" || eqString expected (Lexer.sourceSyntaxName syntax))
                (source ++ ": source-syntax does not match source marker");
              action digest syntax text
            }
          }
      }
    };
  readModules root owner value = readModulesWithSyntax "" root owner value;
  readModulesWithSyntax expected root owner value =
    readModulesUsing localFile readModuleWithSyntax expected root owner value;
  readModulesUsing resolveFile reader expected root owner value =
    S.mapM
      (\entry ->
         do {
           let {
             name = S.fst entry
           };
           O.require (validModule name) ("invalid or reserved module name: " ++ name);
           source <- resolveFile root (S.snd entry);
           m <- reader expected owner source;
           O.require (eqString name (moduleName m))
             ("manifest declares " ++ (name ++ (", source declares " ++ moduleName m)));
           ioReturn m
         })
      (J.items value);
  fields value allowed context = J.fields value (O.words allowed) context;
  readPackage path = readPackageWith Nothing path;
  readPackageWith cache path =
    do {
      present <- fileExists path;
      O.require present ("missing JSON file: " ++ path);
      loaded <- readTextWithDigest path;
      value <-
        case loaded of {
          (,) manifestDigest rawText ->
            do {
              case cache of {
                Nothing -> ioReturn ();
                Just (LoadCache _ _ manifests _) ->
                  do {
                    saved <- stToIO (readSTArray manifests 0);
                    stToIO (writeSTArray manifests 0 (Map.insert compareString path manifestDigest saved))
                  }
              };
              case J.parse rawText of {
                Left error -> O.fatal (path ++ (": " ++ error));
                Right parsed -> ioReturn parsed
              }
            }
        };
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
        readModulesUsing (localFileBound cache) (readModuleCached cache) (sourceSyntaxExpectation value "") (O.parent path) name
          (J.getObject "modules" (J.getObject "library" value));
      let {
        p = Package path value ms
      };
      S.mapM_ (validateTargetWith cache p False) (J.items (J.getObject "executables" value));
      S.mapM_ (validateTargetWith cache p True) (J.items (J.getObject "tests" value));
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
  validateTarget = validateTargetWith Nothing;
  validateTargetWith cache p testing entry =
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
             source <- localFileBound cache (packageRoot p) (J.get "main" target);
             let {
               syntax = sourceSyntaxExpectation target (sourceSyntaxExpectation (packageData p) "")
             };
             validateSourceSyntaxCached cache syntax source;
             ms <-
               readModulesUsing (localFileBound cache) (readModuleCached cache) syntax (packageRoot p) (packageName p)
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
  visitWith = visitWithCached Nothing;
  visitWithCached :: Maybe LoadCache -> J.Json -> String -> [] String -> [] Package -> IO ([] Package);
  visitWithCached cache options path trail done =
    do {
      canonical <- canonicalPath path;
      O.require (S.not (S.elem eqString canonical trail))
        ("dependency cycle: " ++ S.intercalate " -> " (S.snoc trail canonical));
      case S.find (\p -> eqString canonical (packagePath p)) done of {
        Just _ -> ioReturn done;
        Nothing ->
          do {
            p <- readPackageWith cache canonical;
            O.require (S.not (S.any (\q -> eqString (packageName p) (packageName q)) done))
              ("package " ++ (packageName p ++ " resolves to multiple local paths"));
            children <-
              visitDependenciesWith cache options p (S.snoc trail canonical) done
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
  visitDependencies = visitDependenciesWith Nothing;
  visitDependenciesWith :: Maybe LoadCache ->
                           J.Json ->
                           Package ->
                           [] String ->
                           [] Package -> [] ((,) String J.Json) -> IO ([] Package);
  visitDependenciesWith cache options p trail done deps =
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
            else visitWithCached cache options path trail done;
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
          visitDependenciesWith cache options p trail next rest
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
  targetCrateModules graph p target = targetCrateModulesWith Nothing graph p target;
  targetCrateModulesWith cache graph p target =
    do {
      let {
        syntax = sourceSyntaxExpectation target (sourceSyntaxExpectation (packageData p) "")
      };
      let {
        resolveFile root value =
          case cache of {
            Just _ -> localFileBound cache root value;
            Nothing -> localFileFromGraph graph root value
          }
      };
      let {
        reader expected owner source =
          case cache of {
            Just _ -> readModuleCached cache expected owner source;
            Nothing -> readModuleFromGraph graph expected owner source
          }
      };
      local <- readModulesUsing resolveFile reader syntax (packageRoot p) (packageName p) (J.getObject "modules" target);
      source <- resolveFile (packageRoot p) (J.get "main" target);
      entry <- reader syntax (packageName p) source;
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
      ioReturn ((,) (moduleName entry) private)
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
      moduleSlot <- stToIO (newSTArray 1 Map.empty);
      syntaxSlot <- stToIO (newSTArray 1 Map.empty);
      manifestSlot <- stToIO (newSTArray 1 Map.empty);
      bindingSlot <- stToIO (newSTArray 1 Map.empty);
      let {
        cache = LoadCache moduleSlot syntaxSlot manifestSlot bindingSlot
      };
      ps <- visitWithCached (Just cache) selected path [] [];
      let {
        p = S.last ps
      };
      let {
        ms = S.concatMap packageModules ps
      };
      O.require (S.length (S.nubBy eqString (S.map moduleName ms)) == S.length ms)
        "module is provided by multiple packages";
      let {
        initialGraph = buildPackageGraph (packageName p) ps ms
      };
      S.mapM_ (\q -> checkImports initialGraph q (packageModules q)) ps;
      S.mapM_
        (\q ->
           S.mapM_
             (\target ->
                if J.has "main" target
                then do {
                       ignored <- targetCrateModulesWith (Just cache) initialGraph q target;
                       ioReturn ()
                     }
                else ioReturn ())
             (S.map S.snd
                (S.append (J.items (J.getObject "executables" (packageData q)))
                   (J.items (J.getObject "tests" (packageData q))))))
        ps;
      validatedModules <- stToIO (readSTArray moduleSlot 0);
      validatedManifests <- stToIO (readSTArray manifestSlot 0);
      validatedBindings <- stToIO (readSTArray bindingSlot 0);
      ioReturn (buildPackageGraphWithCache (packageName p) ps ms validatedModules validatedManifests validatedBindings)
    };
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
  sourceFiles p =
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
                           readModulesWithSyntax syntax (packageRoot p) (packageName p)
                             (J.getObject "modules" target);
                         ioReturn ((:) source (S.map moduleSource ms))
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
  validatedSourceFiles graph p =
    if isRelease p
    then ioReturn []
    else do {
           libPaths <-
             S.mapM
               (\entry -> localFileFromGraph graph (packageRoot p) (S.snd entry))
               (J.items (J.getObject "modules" (J.getObject "library" (packageData p))));
           nested <-
             S.mapM
               (\target ->
                  if J.has "main" target
                  then do {
                         source <- localFileFromGraph graph (packageRoot p) (J.get "main" target);
                         ms <-
                           S.mapM
                             (\entry -> localFileFromGraph graph (packageRoot p) (S.snd entry))
                             (J.items (J.getObject "modules" target));
                         ioReturn ((:) source ms)
                       }
                  else ioReturn [])
               (S.map S.snd
                  (S.append (J.items (J.getObject "executables" (packageData p)))
                     (J.items (J.getObject "tests" (packageData p)))));
           ioReturn
             (S.sortBy compareString
                (S.nubBy eqString
                   (S.append libPaths (S.concat nested))))
         };
  snapshot graph =
    do {
      let {
        validated = packageValidated graph;
        validatedModules = packageValidatedModules graph;
        validatedManifests = packageValidatedManifests graph
      };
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
               paths <- if validated then validatedSourceFiles graph p else sourceFiles p;
               hashes <-
                 S.mapM
                   (\path ->
                      do {
                        hash <- fileDigest path;
                        if validated
                        then case Map.lookup compareString path validatedModules of {
                               Just ((,) savedDigest _) ->
                                 O.require (eqString hash savedDigest)
                                   "package sources or manifests changed during build/test";
                               Nothing ->
                                 O.fatal "package sources or manifests changed during build/test"
                             }
                        else ioReturn ();
                        ioReturn ((,) (O.relative (packageRoot p) path) (J.str hash))
                      })
                   paths;
               manifest <- fileDigest (packagePath p);
               if validated && S.not (isRelease p)
               then case Map.lookup compareString (packagePath p) validatedManifests of {
                      Just savedManifest ->
                        O.require (eqString manifest savedManifest)
                          "package sources or manifests changed during build/test";
                      Nothing ->
                        O.fatal "package sources or manifests changed during build/test"
                    }
               else ioReturn ();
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
