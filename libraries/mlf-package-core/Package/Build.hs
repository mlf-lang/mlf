-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Package.Build where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Lexer as Lexer;
  import qualified Bootstrap.Std as S;
  import qualified Bootstrap.Map as Map;
  import qualified Bootstrap.CrateArtifact as Artifact;
  import qualified Bootstrap.ArtifactStorage as Storage;
  import qualified Bootstrap.Bitstream as Bytes;
  import qualified Bootstrap.Host as Host;
  import qualified Package.OS as O;
  import qualified Package.Json as J;
  import qualified Package.Manifest as M;
  import qualified Package.DependencyMode as Mode;
  import qualified Package.NativeArtifact as Native;
  import qualified Package.Release as R;
  import qualified Package.RuntimeLibs as RuntimeLibs;
  data ReportBuffer = ReportBuffer Bool (Maybe J.Json);
  data CachedNative = CachedNative String J.Json J.Json;
  data ScheduleCache =
    ScheduleCache
      (Map String String)
      (Map String J.Json)
      (Map String Artifact.CrateInterface)
      (Map String Bool)
      (Map String ((,) String String))
      (Map String CachedNative);
  emptyScheduleCache :: ScheduleCache;
  emptyScheduleCache =
    ScheduleCache Map.empty Map.empty Map.empty Map.empty Map.empty Map.empty;
  -- Optional in-process retained-session compiler hook used by unified-DAG
  -- --schedule fused execution inside emlf. Every build still computes
  -- identical content-addressed cache keys and publishes identical artifacts.
  data CompilerHook =
    CompilerHook
      (String -> [] String -> String -> IO (Either String ()))
      (String -> IO ());
  data Builder =
    Builder M.PackageGraph J.Json String J.Json J.Json |
    ActiveBuilder M.PackageGraph J.Json String J.Json J.Json
      (STArray IOWorld ReportBuffer) (STArray IOWorld (Maybe ScheduleCache))
      (Maybe CompilerHook);
  config :: Builder -> J.Json;
  config b =
    case b of {
      Builder _ c _ _ _ -> c;
      ActiveBuilder _ c _ _ _ _ _ _ -> c
    };
  graph :: Builder -> M.PackageGraph;
  graph b =
    case b of {
      Builder g _ _ _ _ -> g;
      ActiveBuilder g _ _ _ _ _ _ _ -> g
    };
  directory :: Builder -> String;
  directory b =
    case b of {
      Builder _ _ d _ _ -> d;
      ActiveBuilder _ _ d _ _ _ _ _ -> d
    };
  cacheDirectory :: Builder -> String;
  cacheDirectory b = J.getText "cache-dir" (directory b ++ "/cache") (config b);
  tools :: Builder -> J.Json;
  tools b =
    case b of {
      Builder _ _ _ t _ -> t;
      ActiveBuilder _ _ _ t _ _ _ _ -> t
    };
  initial :: Builder -> J.Json;
  initial b =
    case b of {
      Builder _ _ _ _ s -> s;
      ActiveBuilder _ _ _ _ s _ _ _ -> s
    };
  reportSlot :: Builder -> Maybe (STArray IOWorld ReportBuffer);
  reportSlot b =
    case b of {
      Builder _ _ _ _ _ -> Nothing;
      ActiveBuilder _ _ _ _ _ slot _ _ -> Just slot
    };
  cacheSlot :: Builder -> Maybe (STArray IOWorld (Maybe ScheduleCache));
  cacheSlot b =
    case b of {
      Builder _ _ _ _ _ -> Nothing;
      ActiveBuilder _ _ _ _ _ _ slot _ -> Just slot
    };
  compilerHook :: Builder -> Maybe CompilerHook;
  compilerHook b =
    case b of {
      Builder _ _ _ _ _ -> Nothing;
      ActiveBuilder _ _ _ _ _ _ _ hook -> hook
    };
  withCompilerHook :: Builder -> CompilerHook -> IO Builder;
  withCompilerHook b hook =
    case b of {
      ActiveBuilder g c d t s rSlot cSlot _ ->
        ioReturn (ActiveBuilder g c d t s rSlot cSlot (Just hook));
      Builder g c d t s -> do {
        rSlot <- stToIO (newSTArray 1 (ReportBuffer False Nothing));
        cSlot <- stToIO (newSTArray 1 Nothing);
        ioReturn (ActiveBuilder g c d t s rSlot cSlot (Just hook))
      }
    };
  supportsUnifiedDagSession :: Builder -> Bool;
  supportsUnifiedDagSession b = J.getBool "compiler-unified-dag-session" False (tools b);
  compilerMatchesExecutable :: Builder -> String -> IO Bool;
  compilerMatchesExecutable b probeDir = do {
    let {
      outPath = (probeDir ++ "/compiler-image.stdout");
      errPath = (probeDir ++ "/compiler-image.stderr")
    };
    code <- O.exec probeDir [compiler b, "--executable-sha256"] "" outPath errPath 30;
    if (code /= 0)
    then ioReturn False
    else do {
      reported <- readFile outPath;
      ioReturn (eqString (O.trim reported) (J.getText "sha256" "" (J.get "compiler" (tools b))))
    }
  };
  root :: Builder -> String;
  root b = M.packageRoot (M.rootPackage (graph b));
  compiler :: Builder -> String;
  compiler b = J.getText "path" "" (J.get "compiler" (tools b));
  clang :: Builder -> String;
  clang b = J.getText "path" "" (J.get "clang" (tools b));
  reportPath :: Builder -> String;
  reportPath b = (directory b ++ "/build-report.json");
  readReport :: Builder -> IO J.Json;
  readReport b =
    case reportSlot b of {
      Nothing -> J.read (reportPath b);
      Just slot ->
        do {
          state <- stToIO (readSTArray slot 0);
          case state of {
            ReportBuffer _ (Just doc) -> ioReturn doc;
            ReportBuffer _ Nothing -> J.read (reportPath b)
          }
        }
    };
  record :: Builder -> String -> J.Json -> IO ();
  record b key value =
    case reportSlot b of {
      Nothing ->
        do {
          report <- J.read (reportPath b);
          J.write (reportPath b) (J.add key value report)
        };
      Just slot ->
        do {
          state <- stToIO (readSTArray slot 0);
          case state of {
            ReportBuffer _ (Just doc) ->
              stToIO (writeSTArray slot 0 (ReportBuffer True (Just (J.add key value doc))));
            ReportBuffer _ Nothing ->
              do {
                report <- J.read (reportPath b);
                J.write (reportPath b) (J.add key value report)
              }
          }
        }
    };
  flushReport :: Builder -> IO ();
  flushReport b =
    case reportSlot b of {
      Nothing -> ioReturn ();
      Just slot ->
        do {
          state <- stToIO (readSTArray slot 0);
          case state of {
            ReportBuffer True (Just doc) ->
              do {
                J.write (reportPath b) doc;
                stToIO (writeSTArray slot 0 (ReportBuffer False (Just doc)))
              };
            _ -> ioReturn ()
          }
        }
    };
  flushAndReadReport :: Builder -> IO J.Json;
  flushAndReadReport b =
    case reportSlot b of {
      Nothing -> J.read (reportPath b);
      Just slot ->
        do {
          state <- stToIO (readSTArray slot 0);
          case state of {
            ReportBuffer True (Just doc) ->
              do {
                J.write (reportPath b) doc;
                stToIO (writeSTArray slot 0 (ReportBuffer False (Just doc)));
                ioReturn doc
              };
            ReportBuffer False (Just doc) -> ioReturn doc;
            ReportBuffer _ Nothing -> J.read (reportPath b)
          }
        }
    };
  withBufferedReport :: forall a. Builder -> IO a -> IO a;
  withBufferedReport b action =
    case reportSlot b of {
      Nothing -> action;
      Just slot ->
        do {
          state <- stToIO (readSTArray slot 0);
          case state of {
            ReportBuffer _ (Just _) -> action;
            ReportBuffer _ Nothing ->
              do {
                doc <- J.read (reportPath b);
                stToIO (writeSTArray slot 0 (ReportBuffer False (Just doc)));
                result <- O.catchAnyFatal action;
                after <- stToIO (readSTArray slot 0);
                case after of {
                  ReportBuffer True (Just updated) -> J.write (reportPath b) updated;
                  _ -> ioReturn ()
                };
                stToIO (writeSTArray slot 0 (ReportBuffer False Nothing));
                case result of {
                  Right value -> ioReturn value;
                  Left (O.FatalError message) -> O.fatal message;
                  Left (O.RawIOError error) -> ioError error
                }
              }
          }
        }
    };
  withScheduleCache :: forall a. Builder -> IO a -> IO a;
  withScheduleCache b action =
    case cacheSlot b of {
      Nothing -> action;
      Just slot ->
        do {
          existing <- stToIO (readSTArray slot 0);
          case existing of {
            Just _ -> action;
            Nothing ->
              do {
                stToIO (writeSTArray slot 0 (Just emptyScheduleCache));
                result <- O.catchAnyFatal action;
                stToIO (writeSTArray slot 0 Nothing);
                case result of {
                  Right value -> ioReturn value;
                  Left (O.FatalError message) -> O.fatal message;
                  Left (O.RawIOError error) -> ioError error
                }
              }
          }
        }
    };
  withFreshScheduleCache :: forall a. Builder -> IO a -> IO a;
  withFreshScheduleCache b action =
    case cacheSlot b of {
      Nothing -> action;
      Just slot ->
        do {
          stToIO (writeSTArray slot 0 (Just emptyScheduleCache));
          result <- O.catchAnyFatal action;
          stToIO (writeSTArray slot 0 Nothing);
          case result of {
            Right value -> ioReturn value;
            Left (O.FatalError message) -> O.fatal message;
            Left (O.RawIOError error) -> ioError error
          }
        }
    };
  keepNotPrefix :: forall v. String -> Map String v -> Map String v;
  keepNotPrefix prefix table =
    let {
      slash = (prefix ++ "/")
    } in
    Map.fromList compareString
      (S.filter (\((,) key _) -> S.not (eqString key prefix || O.starts slash key))
         (Map.toList table));
  evictCachePrefix :: Builder -> String -> IO ();
  evictCachePrefix b prefix =
    case cacheSlot b of {
      Nothing -> ioReturn ();
      Just slot ->
        do {
          active <- stToIO (readSTArray slot 0);
          case active of {
            Nothing -> ioReturn ();
            Just (ScheduleCache digests jsons ifaces closures sources natives) ->
              stToIO
                (writeSTArray slot 0
                   (Just
                      (ScheduleCache (keepNotPrefix prefix digests) (keepNotPrefix prefix jsons)
                         (keepNotPrefix prefix ifaces) (keepNotPrefix prefix closures)
                         (keepNotPrefix prefix sources) (keepNotPrefix prefix natives))))
          }
        }
    };
  seedArtifactCache :: Builder -> String -> J.Json -> IO ();
  seedArtifactCache b destination stamp =
    case cacheSlot b of {
      Nothing -> ioReturn ();
      Just slot ->
        do {
          active <- stToIO (readSTArray slot 0);
          case active of {
            Nothing -> ioReturn ();
            Just (ScheduleCache digests jsons ifaces closures sources natives) ->
              do {
                let {
                  nextDigests =
                    case J.get "files" stamp of {
                      J.Object entries ->
                        S.foldl
                          (\acc ((,) rel value) ->
                             case value of {
                               J.String h ->
                                 if validDigest value
                                 then Map.insert compareString (destination ++ ("/" ++ rel)) h acc
                                 else acc;
                               _ -> acc
                             })
                          digests
                          entries;
                      _ -> digests
                    };
                  nextJsons = Map.insert compareString (destination ++ "/artifact.json") stamp jsons
                };
                stToIO
                  (writeSTArray slot 0
                     (Just (ScheduleCache nextDigests nextJsons ifaces closures sources natives)))
              }
          }
        }
    };
  cachedFileDigestMaybe :: Builder -> String -> IO (Maybe String);
  cachedFileDigestMaybe b path =
    let {
      direct =
        do {
          present <- fileExists path;
          if present
          then do {
                 digest <- fileDigest path;
                 ioReturn (if validDigest (J.str digest) then Just digest else Nothing)
               }
          else ioReturn Nothing
        }
    } in
    case cacheSlot b of {
      Nothing -> direct;
      Just slot ->
        do {
          active <- stToIO (readSTArray slot 0);
          case active of {
            Nothing -> direct;
            Just (ScheduleCache digests jsons ifaces closures sources natives) ->
              case Map.lookup compareString path digests of {
                Just digest -> ioReturn (Just digest);
                Nothing ->
                  do {
                    present <- fileExists path;
                    if S.not present
                    then ioReturn Nothing
                    else do {
                           digest <- fileDigest path;
                           if validDigest (J.str digest)
                           then do {
                                  stToIO
                                    (writeSTArray slot 0
                                       (Just
                                          (ScheduleCache
                                             (Map.insert compareString path digest digests)
                                             jsons ifaces closures sources natives)));
                                  ioReturn (Just digest)
                                }
                           else ioReturn Nothing
                         }
                  }
              }
          }
        }
    };
  cachedFileDigest :: Builder -> String -> IO String;
  cachedFileDigest b path =
    case cacheSlot b of {
      Nothing -> fileDigest path;
      Just slot ->
        do {
          active <- stToIO (readSTArray slot 0);
          case active of {
            Nothing -> fileDigest path;
            Just (ScheduleCache digests jsons ifaces closures sources natives) ->
              case Map.lookup compareString path digests of {
                Just digest -> ioReturn digest;
                Nothing ->
                  do {
                    digest <- fileDigest path;
                    if validDigest (J.str digest)
                    then stToIO
                           (writeSTArray slot 0
                              (Just
                                 (ScheduleCache (Map.insert compareString path digest digests)
                                    jsons ifaces closures sources natives)))
                    else ioReturn ();
                    ioReturn digest
                  }
              }
          }
        }
    };
  cachedDigestFile :: Builder -> String -> IO (Either String String);
  cachedDigestFile b path =
    do {
      found <- cachedFileDigestMaybe b path;
      case found of {
        Just digest -> ioReturn (Right digest);
        Nothing ->
          do {
            present <- fileExists path;
            ioReturn
              (Left
                 (if present
                  then ("cannot hash artifact file: " ++ path)
                  else ("missing artifact file: " ++ path)))
          }
      }
    };
  cachedReadJsonMaybe :: Builder -> String -> IO (Maybe J.Json);
  cachedReadJsonMaybe b path =
    case cacheSlot b of {
      Nothing -> readProofJson path;
      Just slot ->
        do {
          active <- stToIO (readSTArray slot 0);
          case active of {
            Nothing -> readProofJson path;
            Just (ScheduleCache digests jsons ifaces closures sources natives) ->
              case Map.lookup compareString path jsons of {
                Just value -> ioReturn (Just value);
                Nothing ->
                  do {
                    parsed <- readProofJson path;
                    case parsed of {
                      Nothing -> ioReturn Nothing;
                      Just value ->
                        do {
                          stToIO
                            (writeSTArray slot 0
                               (Just
                                  (ScheduleCache digests (Map.insert compareString path value jsons)
                                     ifaces closures sources natives)));
                          ioReturn (Just value)
                        }
                    }
                  }
              }
          }
        }
    };
  cachedReadJsonEither :: Builder -> String -> IO (Either String J.Json);
  cachedReadJsonEither b path =
    case cacheSlot b of {
      Nothing -> Native.readJson path;
      Just slot ->
        do {
          active <- stToIO (readSTArray slot 0);
          case active of {
            Nothing -> Native.readJson path;
            Just (ScheduleCache digests jsons ifaces closures sources natives) ->
              case Map.lookup compareString path jsons of {
                Just value -> ioReturn (Right value);
                Nothing ->
                  do {
                    parsed <- Native.readJson path;
                    case parsed of {
                      Left message -> ioReturn (Left message);
                      Right value ->
                        do {
                          stToIO
                            (writeSTArray slot 0
                               (Just
                                  (ScheduleCache digests (Map.insert compareString path value jsons)
                                     ifaces closures sources natives)));
                          ioReturn (Right value)
                        }
                    }
                  }
              }
          }
        }
    };
  cachedReadJson :: Builder -> String -> IO J.Json;
  cachedReadJson b path =
    case cacheSlot b of {
      Nothing -> J.read path;
      Just slot ->
        do {
          active <- stToIO (readSTArray slot 0);
          case active of {
            Nothing -> J.read path;
            Just (ScheduleCache digests jsons ifaces closures sources natives) ->
              case Map.lookup compareString path jsons of {
                Just value -> ioReturn value;
                Nothing ->
                  do {
                    value <- J.read path;
                    stToIO
                      (writeSTArray slot 0
                         (Just
                            (ScheduleCache digests (Map.insert compareString path value jsons)
                               ifaces closures sources natives)));
                    ioReturn value
                  }
              }
          }
        }
    };
  cachedReadInterface :: Builder -> String -> IO (Either String Artifact.CrateInterface);
  cachedReadInterface b path =
    case cacheSlot b of {
      Nothing -> Artifact.readInterface path;
      Just slot ->
        do {
          active <- stToIO (readSTArray slot 0);
          case active of {
            Nothing -> Artifact.readInterface path;
            Just (ScheduleCache digests jsons ifaces closures sources natives) ->
              case Map.lookup compareString path ifaces of {
                Just iface -> ioReturn (Right iface);
                Nothing ->
                  do {
                    decoded <- Artifact.readInterface path;
                    case decoded of {
                      Left message -> ioReturn (Left message);
                      Right iface ->
                        do {
                          stToIO
                            (writeSTArray slot 0
                               (Just
                                  (ScheduleCache digests jsons
                                     (Map.insert compareString path iface ifaces)
                                     closures sources natives)));
                          ioReturn (Right iface)
                        }
                    }
                  }
              }
          }
        }
    };
  cachedLoadInterfaces :: Builder -> [] String -> IO (Either String ([] ((,) String Artifact.CrateInterface)));
  cachedLoadInterfaces b paths =
    Artifact.loadGraphReading Nothing (cachedReadInterface b) [] [] paths;
  cachedSourceMeta :: Builder -> String -> IO ((,) String String);
  cachedSourceMeta b path =
    let {
      compute =
        do {
          raw <- Storage.readRaw path;
          (,) hash text <-
            case raw of {
              Right bytes ->
                do {
                  decoded <- Bytes.strictUtf8 Storage.maxBytes bytes;
                  case decoded of {
                    Right content ->
                      do {
                        digest <- byteArrayDigest bytes;
                        ioReturn ((,) digest content)
                      };
                    Left _ ->
                      do {
                        digest <- fileDigest path;
                        content <- readFile path;
                        ioReturn ((,) digest content)
                      }
                  }
                };
              Left _ ->
                do {
                  digest <- fileDigest path;
                  content <- readFile path;
                  ioReturn ((,) digest content)
                }
            };
          syntax <-
            case Lexer.sourceSyntax path text of {
              Left error -> O.fatal error;
              Right value -> ioReturn (Lexer.sourceSyntaxName value)
            };
          ioReturn ((,) hash syntax)
        }
    } in
    case cacheSlot b of {
      Nothing -> compute;
      Just slot ->
        do {
          active <- stToIO (readSTArray slot 0);
          case active of {
            Nothing -> compute;
            Just (ScheduleCache _ _ _ _ sources _) ->
              case Map.lookup compareString path sources of {
                Just pair -> ioReturn pair;
                Nothing ->
                  do {
                    pair@((,) hash _) <- compute;
                    after <- stToIO (readSTArray slot 0);
                    case after of {
                      Just (ScheduleCache d2 j2 i2 c2 s2 n2) ->
                        let {
                          d3 =
                            if validDigest (J.str hash)
                            then Map.insert compareString path hash d2
                            else d2
                        } in
                        stToIO
                          (writeSTArray slot 0
                             (Just
                                (ScheduleCache d3 j2 i2 c2
                                   (Map.insert compareString path pair s2) n2)));
                      Nothing -> ioReturn ()
                    };
                    ioReturn pair
                  }
              }
          }
        }
    };
  recordDependencyMode b stage decision = do {
    let { value = J.set "stage" (J.str stage) (Mode.json decision) };
    Mode.emit decision;
    record b "dependency_modes" value
  };
  savedDecision row = Mode.Decision (J.getText "dependency" "" row)
    (case J.getText "mode" "" row of {
      "native" -> Mode.Native;
      "ir" -> Mode.CheckedIR;
      "source" -> Mode.Source;
      "unused" -> Mode.Unused;
      _ -> panic "invalid dependency mode"
    }) (J.getText "reason" "" row);
  info :: [] ((,) String J.Json) -> J.Json;
  info fields = J.Object fields;
  obj1 :: String -> J.Json -> J.Json;
  obj1 k v = J.Object ((:) ((,) k v) []);
  obj2 :: String -> J.Json -> String -> J.Json -> J.Json;
  obj2 k v l w = J.Object ((:) ((,) k v) ((:) ((,) l w) []));
  hashFilesUsing :: (String -> IO String) -> [] String -> IO J.Json;
  hashFilesUsing digest paths =
    do {
      rows <-
        S.mapM
          (\path ->
             do {
               hash <- digest path;
               ioReturn ((,) path (J.str hash))
             })
          (S.sortBy compareString (S.nubBy eqString paths));
      ioReturn (J.Object rows)
    };
  hashFilesWith :: Builder -> [] String -> IO J.Json;
  hashFilesWith b = hashFilesUsing (cachedFileDigest b);
  hashFiles :: [] String -> IO J.Json;
  hashFiles = hashFilesUsing fileDigest;
  tool :: String -> IO J.Json;
  tool name =
    do {
      path <- O.which name;
      hash <- fileDigest path;
      ioReturn (obj2 "path" (J.str path) "sha256" (J.str hash))
    };
  raw :: String -> [] String -> IO String;
  raw directory argv =
    do {
      let {
        output = (directory ++ "/query.out")
      };
      let {
        errors = (directory ++ "/query.err")
      };
      code <- O.exec "" argv "" output errors 1800;
      if (code /= 0)
      then do {
             error <- readFile errors;
             O.fatal
               ("command failed (" ++
                (showInt code ++ ("): " ++ (S.intercalate " " argv ++ ("\n" ++ error)))))
           }
      else readFile output
    };
  -- Keep temporary directories on the destination filesystem. Each allocation
  -- has a new owner identity: a child surviving a killed lock owner cannot write
  -- into staging that a later owner publishes. Preserve whitespace in paths.
  temporaryDirectory :: String -> String -> IO String;
  temporaryDirectory scratch prefix = O.temporaryDirectory scratch prefix;
  -- pkg-config uses shell-style quoting in its output; decode words without
  -- executing them. In particular, escaped spaces remain in one argv entry.
  flags :: String -> [] String;
  flags text = flagsAt text 0 0 False "" [];
  flagsAt :: String -> Int -> Int -> Bool -> String -> [] String -> [] String;
  flagsAt text i quote escaped word acc =
    if (i >= stringLength text)
    then if ((quote /= 0) || escaped)
         then panic "invalid pkg-config quoting"
         else S.reverse (if eqString word "" then acc else (:) word acc)
    else let {
           c = stringCodeAt text i
         } in
         if escaped
         then flagsAt text (i + 1) quote False (word ++ O.char text i) acc
         else if ((c == 92) && (quote /= 39))
              then flagsAt text (i + 1) quote True word acc
              else if (quote /= 0)
                   then if (c == quote)
                        then flagsAt text (i + 1) 0 False word acc
                        else flagsAt text (i + 1) quote False (word ++ O.char text i) acc
                   else if ((c == 34) || (c == 39))
                        then flagsAt text (i + 1) c False word acc
                        else if J.space c
                             then flagsAt text (i + 1) 0 False ""
                                    (if eqString word "" then acc else (:) word acc)
                             else flagsAt text (i + 1) 0 False (word ++ O.char text i) acc;
  libraryFiles :: [] String -> IO ([] String);
  libraryFiles flags =
    do {
      let {
        dirs = S.map (O.drop 2) (S.filter (O.starts "-L") flags)
      };
      selected <-
        S.mapM
          (\flag ->
             do {
               present <- fileExists flag;
               if present
               then do {
                      path <- canonicalPath flag;
                      ioReturn ((:) path [])
                    }
               else if O.starts "-l" flag
                    then do {
                           candidates <-
                             S.mapM
                               (\dir ->
                                  S.mapM
                                    (\suffix ->
                                       do {
                                         let {
                                           path = (dir ++ ("/lib" ++ (O.drop 2 flag ++ suffix)))
                                         };
                                         yes <- fileExists path;
                                         if yes
                                         then do {
                                                actual <- canonicalPath path;
                                                ioReturn (Just actual)
                                              }
                                         else ioReturn Nothing
                                       })
                                    ((:) ".dylib" ((:) ".so" ((:) ".dll.a" ((:) ".a" [])))))
                               dirs;
                           ioReturn (S.take 1 (S.mapMaybe S.id (S.concat candidates)))
                         }
                    else ioReturn []
             })
          flags;
      ioReturn (S.concat selected)
    };
  flagIdentity :: [] String -> IO J.Json;
  flagIdentity flags =
    do {
      libraries <- libraryFiles flags;
      hashes <- hashFiles libraries;
      let {
        includes = S.map (O.drop 2) (S.filter (O.starts "-I") flags)
      };
      trees <- S.mapM O.files includes;
      headers <- hashFiles (S.filter (O.ends ".h") (S.concat trees));
      ioReturn
        (info
           ((:) ((,) "flags" (J.stringArray flags))
              ((:) ((,) "libraries" hashes) ((:) ((,) "headers" headers) []))))
    };
  -- Native PGO is an explicit construction option for one root executable.
  -- It never changes the source compiler identity or any other target's flags.
  pgoConfiguration :: M.PackageGraph -> J.Json -> IO J.Json;
  pgoConfiguration graph options =
    do {
      let {
        generate = J.has "pgo-generate" options
      };
      let {
        use = J.has "pgo-use" options
      };
      let {
        selected = J.has "pgo-target" options
      };
      O.require
        (S.not (generate && (use || selected)) && (if use then selected else S.not selected))
        "use either --pgo-generate TARGET or --pgo-target TARGET --pgo-use FILE";
      if S.not (generate || use)
      then ioReturn J.empty
      else do {
             let {
               name = J.getText (if generate then "pgo-generate" else "pgo-target") "" options
             };
             O.require
               (J.has name (J.getObject "executables" (M.packageData (M.rootPackage graph))))
               "PGO target must name a root executable";
             let {
               entry =
                 obj2 "target" (J.str name) "mode" (J.str (if generate then "generate" else "use"))
             };
             if generate
             then ioReturn entry
             else do {
                    path <- canonicalPath (J.getText "pgo-use" "" options);
                    hash <- fileDigest path;
                    ioReturn
                      (J.set "profile" (obj2 "path" (J.str path) "sha256" (J.str hash)) entry)
                  }
           }
    };
  pgoForTarget :: Builder -> M.Package -> String -> J.Json;
  pgoForTarget b p name =
    let {
      profile = J.getObject "native-pgo" (config b)
    } in
    if (eqString (M.packagePath p) (M.packagePath (M.rootPackage (graph b))) &&
        eqString name (J.getText "target" "" profile))
    then profile
    else J.empty;
  pgoFlags :: J.Json -> [] String;
  pgoFlags profile =
    let {
      matchValueShared1 = J.getText "mode" "" profile
    } in
    if MLF.Primitive.eqString matchValueShared1 ""
    then []
    else if MLF.Primitive.eqString matchValueShared1 "generate"
         then (:) "-fprofile-generate" []
         else if MLF.Primitive.eqString matchValueShared1 "use"
              then (:) ("-fprofile-use=" ++ J.getText "path" "" (J.get "profile" profile))
                     (O.words
                        "-Werror=profile-instr-unprofiled -Werror=profile-instr-out-of-date -Werror=backend-plugin")
              else panic "invalid native PGO mode";
  pgoInputs :: J.Json -> J.Json -> J.Json;
  pgoInputs profile inputs =
    if S.null (J.items profile) then inputs else J.set "native-pgo" profile inputs;
  verifyPgo :: J.Json -> IO ();
  verifyPgo profile =
    if eqString (J.getText "mode" "" profile) "use"
    then do {
           let {
             input = J.get "profile" profile
           };
           actual <- fileDigest (J.getText "path" "" input);
           O.require (eqString actual (J.getText "sha256" "" input))
             "native PGO profile changed during build/test"
         }
    else ioReturn ();
  create :: M.PackageGraph -> J.Json -> String -> IO Builder;
  create g options buildDirectory =
    do {
      profile <- pgoConfiguration g options;
      let {
        requestedCache = J.getText "cache-dir" (buildDirectory ++ "/cache") options
      };
      O.mkdir requestedCache;
      cache <- canonicalPath requestedCache;
      O.mkdir (cache ++ "/.locks");
      O.mkdir (buildDirectory ++ "/commands");
      comp <- tool (J.getText "compiler" "emlf" options);
      help <- raw buildDirectory ((:) (J.getText "path" "" comp) ((:) "--help" []));
      let { capabilities = O.words help;
            supports option = S.elem eqString option capabilities;
            fusedCodegen = supports "--codegen-cache";
            nativeCrates = supports "--link-mode" && supports "--native-request" };
      O.require (supports "crate-build-v1" && supports "--query-report")
        "package builds require crate-build-v1 with --query-report";
      implementation <- raw buildDirectory [J.getText "path" "" comp, "--implementation-identity"];
      cc <- tool (J.getText "clang" "clang" options);
      pkg <- tool (J.getText "pkg-config" "pkg-config" options);
      manager <- getExecutablePath;
      managerHash <- fileDigest manager;
      system <- raw buildDirectory ((:) "/usr/bin/uname" ((:) "-s" []));
      machine <- raw buildDirectory ((:) "/usr/bin/uname" ((:) "-m" []));
      version <- raw buildDirectory ((:) (J.getText "path" "" cc) ((:) "--version" []));
      windows <- O.isWindows;
      helper <-
        if windows
        then do {
               path <- O.windowsHost;
               tool path
             }
        else ioReturn J.empty;
      prefix <- if windows then O.nativePrefix else ioReturn "";
      dlls <-
        if windows
        then hashFiles
               (S.map (\name -> (prefix ++ ("/bin/" ++ name)))
                  (O.words "libgmp-10.dll libwinpthread-1.dll libpkgconf-8.dll"))
        else ioReturn J.empty;
      gmpText <-
        raw buildDirectory ((:) (J.getText "path" "" pkg) (O.words "--cflags --libs gmp"));
      gmp <- flagIdentity (flags gmpText);
      runtimeText <-
        if J.has "runtime" options
        then ioReturn (J.getText "runtime" "" options)
        else raw buildDirectory ((:) (J.getText "path" "" comp) ((:) "--llvm-runtime" []));
      runtime <- canonicalPath (O.trim runtimeText);
      runtimeFiles <- O.entries (O.parent runtime);
      runtimeHashes <-
        hashFiles
          (S.map (O.join (O.parent runtime))
             (S.filter (\n -> (O.ends ".c" n || O.ends ".h" n)) runtimeFiles));
      env <-
        S.mapM
          (\key ->
             do {
               value <- getEnv key;
               ioReturn ((,) key (J.str value))
             })
          (O.words "SDKROOT MACOSX_DEPLOYMENT_TARGET CPATH C_INCLUDE_PATH LIBRARY_PATH");
      snapshot <- M.snapshot g;
      let {
        baseIdentity =
          info
            ((:) ((,) "compiler" comp)
               ((:) ((,) "clang" cc)
                  ((:) ((,) "pkg-config" pkg)
                     ((:)
                        ((,) "manager" (obj2 "path" (J.str manager) "sha256" (J.str managerHash)))
                        ((:) ((,) "system" (J.str (O.trim system)))
                           ((:) ((,) "machine" (J.str (O.trim machine)))
                              ((:) ((,) "native_environment" (J.Object env))
                                 ((:) ((,) "runtime" runtimeHashes)
                                    ((:) ((,) "runtime-path" (J.str runtime))
                                       ((:) ((,) "gmp" gmp) []))))))))))
      };
      let {
        irFlags =
          if (windows && S.any (O.starts "clang version 14.") (O.lines version))
          then O.words "-mllvm -opaque-pointers"
          else S.concatMap (\line -> case O.words line of {
            ["Target:", triple] -> O.nativeTargetFlags triple;
            _ -> []
          }) (O.lines version)
      };
      let {
        identity =
          J.set "compiler-unified-build" (J.Boolean True) (J.set "implementation-identity" (J.str (O.trim implementation))
            (J.set "compiler-unified-dag-session" (J.Boolean (supports "unified-dag-session-v1"))
            (J.set "compiler-retained-library" (J.Boolean (supports "retained-native-library-v1"))
            (J.set "compiler-fused-codegen" (J.Boolean fusedCodegen)
             (J.set "compiler-query-report" (J.Boolean True)
               (J.set "ir-flags" (J.stringArray irFlags)
                  (if windows
                   then J.set "windows"
                          (info
                             ((:) ((,) "helper" helper)
                                ((:) ((,) "prefix" (J.str prefix))
                                   ((:) ((,) "dlls" dlls) []))))
                          baseIdentity
                   else baseIdentity)))))))
      };
      let {
        baseBuilder =
          Builder g
            (J.set "build-directory" (J.str buildDirectory)
               (J.set "cache-dir" (J.str cache) (J.set "native-pgo" profile options)))
            buildDirectory
            identity
            snapshot
      };
      nativeTarget <- if S.not nativeCrates then ioReturn (Left "compiler lacks native crate support") else do {
        let { emptyC = buildDirectory ++ "/native-target.c"; output = buildDirectory ++ "/native-target.ll" };
        writeFile emptyC "";
        let { probeFlags = S.filter (\flag -> S.not (eqString flag "-c")) (llvmObjectFlags baseBuilder J.empty) };
        code <- O.exec "" (S.append [J.getText "path" "" cc] (S.append probeFlags
          ["-S", "-emit-llvm", "-x", "c", emptyC, "-o", "-"])) "" output (buildDirectory ++ "/native-target.err") 1800;
        if code /= 0 then ioReturn (Left "Clang did not supply a native target layout") else do {
          probe <- readFile output;
          ioReturn (Native.targetConfig identity (llvmObjectFlags baseBuilder J.empty) J.empty probe)
        }
      };
      let { toolchain = case nativeTarget of {
              Left reason -> J.set "native-crate-unavailable" (J.str reason) identity;
              Right target -> J.set "native-crate-target" target identity
            } };
      rSlot <- stToIO (newSTArray 1 (ReportBuffer False Nothing));
      cSlot <- stToIO (newSTArray 1 Nothing);
      let { b = ActiveBuilder g (config baseBuilder) buildDirectory toolchain snapshot rSlot cSlot Nothing };
      J.write (reportPath b)
        (J.set "cache_directory" (J.str cache)
           (info
              ((:) ((,) "format" (J.num 1))
                 ((:) ((,) "complete" (J.Boolean False))
                    ((:) ((,) "implementation" (J.str "MLF"))
                       ((:) ((,) "packages" snapshot)
                          ((:) ((,) "toolchain" toolchain)
                             ((:) ((,) "commands" (J.Array []))
                                ((:) ((,) "builds" (J.Array []))
                                   ((:) ((,) "tests" (J.Array [])) []))))))))));
      ioReturn b
    };
  -- Workers inherit the coordinator's resolved graph and input snapshot. Each
  -- action gets its own report, command numbering and fingerprint scratch files.
  -- Only the coordinator merges these reports or publishes executable names.
  initialWorkerReport :: J.Json;
  initialWorkerReport =
    info
      ((:) ((,) "complete" (J.Boolean False))
         ((:) ((,) "commands" (J.Array [])) ((:) ((,) "builds" (J.Array [])) [])));
  isolate :: Builder -> String -> IO Builder;
  isolate b path =
    do {
      O.mkdir (path ++ "/commands");
      rSlot <- stToIO (newSTArray 1 (ReportBuffer False Nothing));
      cSlot <- stToIO (newSTArray 1 Nothing);
      let {
        worker = ActiveBuilder (graph b) (config b) path (tools b) (initial b) rSlot cSlot Nothing
      };
      J.write (reportPath worker) initialWorkerReport;
      ioReturn worker
    };
  isolateBuffered :: Builder -> String -> IO Builder;
  isolateBuffered b path =
    do {
      rSlot <- stToIO (newSTArray 1 (ReportBuffer True (Just initialWorkerReport)));
      cSlot <- stToIO (newSTArray 1 (Just emptyScheduleCache));
      ioReturn (ActiveBuilder (graph b) (config b) path (tools b) (initial b) rSlot cSlot Nothing)
    };
  isolateWithCache :: Builder -> String -> IO Builder;
  isolateWithCache b path =
    do {
      rSlot <- stToIO (newSTArray 1 (ReportBuffer True (Just initialWorkerReport)));
      cSlot <-
        case cacheSlot b of {
          Just shared -> ioReturn shared;
          Nothing -> stToIO (newSTArray 1 (Just emptyScheduleCache))
        };
      ioReturn (ActiveBuilder (graph b) (config b) path (tools b) (initial b) rSlot cSlot (compilerHook b))
    };
  reportKeys :: [] String;
  reportKeys =
    O.words "commands builds crates releases codegen native_inputs runtime_header_bindings dependency_modes tests pending-publications";
  mergeReport :: Builder -> J.Json -> IO ();
  mergeReport b saved =
    S.mapM_ (\key -> S.mapM_ (record b key) (J.values (J.getOr key (J.Array []) saved)))
      reportKeys;
  mergeReports :: Builder -> [] Builder -> IO ();
  mergeReports b workers =
    withBufferedReport b
      (S.mapM_
         (\worker ->
            do {
              saved <- readReport worker;
              mergeReport b saved
            })
         workers);
  artifactPath :: J.Json -> String;
  artifactPath result = J.getText "artifact" "" result;
  -- Released roots keep their canonical installed paths so a directly selected
  -- release and another release's bundled copy share one compiler identity.
  importPath :: J.Json -> String;
  importPath result = J.getText "import_artifact" (artifactPath result) result;
  capture :: Builder -> String -> [] String -> String -> String -> IO String;
  capture b cwd argv input output =
    do {
      O.mkdir (directory b ++ "/commands");
      report <- readReport b;
      let {
        stem =
          (directory b ++ ("/commands/" ++ showInt (S.length (J.values (J.get "commands" report)))))
      };
      let {
        result = if eqString output "" then (stem ++ ".stdout") else output
      };
      let {
        errors = (stem ++ ".stderr")
      };
      code <- O.exec cwd argv input result errors (readInt (J.getText "timeout" "1800" (config b)));
      recordedStdout <-
        if (code /= 0) && S.not (eqString output "")
        then do {
               let {
                 saved = (stem ++ ".stdout")
               };
               present <- fileExists result;
               if present then O.copy result saved else writeFile saved "";
               ioReturn saved
             }
        else ioReturn result;
      record b "commands"
        (info
           ((:) ((,) "argv" (J.stringArray argv))
              ((:) ((,) "cwd" (J.str cwd))
                 ((:) ((,) "exit_code" (J.num code))
                    ((:) ((,) "stdout" (J.str recordedStdout))
                       ((:) ((,) "stderr" (J.str errors)) []))))));
      if (code /= 0)
      then do {
             flushReport b;
             error <- readFile errors;
             O.fatal
               ("command failed (" ++
                (showInt code ++ ("): " ++ (S.intercalate " " argv ++ ("\n" ++ error)))))
           }
      else if eqString output "" then readFile result else ioReturn ""
    };
  runCompilerCommand :: Builder -> String -> [] String -> String -> IO ();
  runCompilerCommand b cwd args output =
    case compilerHook b of {
      Nothing -> do {
        _ <- capture b cwd ((:) (compiler b) args) "" output;
        ioReturn ()
      };
      Just (CompilerHook run _) -> do {
        let { argv = (:) (compiler b) args };
        outcome <- run cwd args output;
        case outcome of {
          Right () -> do {
            record b "commands"
              (J.set "in_session" (J.Boolean True)
                 (info
                    ((:) ((,) "argv" (J.stringArray argv))
                       ((:) ((,) "cwd" (J.str cwd))
                          ((:) ((,) "exit_code" (J.num 0))
                             ((:) ((,) "stdout" (J.str output))
                                ((:) ((,) "stderr" (J.str "")) [])))))));
            ioReturn ()
          };
          Left message -> do {
            O.mkdir (directory b ++ "/commands");
            report <- readReport b;
            let {
              stem =
                (directory b ++
                 ("/commands/" ++ showInt (S.length (J.values (J.get "commands" report)))));
              savedStdout = (stem ++ ".stdout");
              errors = (stem ++ ".stderr")
            };
            writeFile savedStdout "";
            writeFile errors (message ++ "\n");
            record b "commands"
              (J.set "in_session" (J.Boolean True)
                 (info
                    ((:) ((,) "argv" (J.stringArray argv))
                       ((:) ((,) "cwd" (J.str cwd))
                          ((:) ((,) "exit_code" (J.num 1))
                             ((:) ((,) "stdout" (J.str savedStdout))
                                ((:) ((,) "stderr" (J.str errors)) [])))))));
            flushReport b;
            O.fatal ("command failed (1): " ++ (S.intercalate " " argv ++ ("\n" ++ message)))
          }
        }
      }
    };
  notifyPublishedCrate :: Builder -> String -> IO ();
  notifyPublishedCrate b metadataPath =
    case compilerHook b of {
      Nothing -> ioReturn ();
      Just (CompilerHook _ register) -> register metadataPath
    };
  stackFlags :: Builder -> [] String;
  stackFlags b =
    if eqString (J.getText "system" "" (tools b)) "Darwin"
    then (:) "-Wl,-stack_size,0x10000000" []
    else if eqString (J.getText "system" "" (tools b)) "Windows"
         then (:) "-Wl,--stack,268435456" []
         else [];
  -- COFF timestamps are not semantic inputs. Keep separately rebuilt objects
  -- byte-identical so content-addressed linking can reuse their actual bytes.
  objectFlags :: Builder -> [] String;
  objectFlags b =
    if J.has "windows" (tools b) then (:) "-mno-incremental-linker-compatible" [] else [];
  executable b path =
    if eqString (J.getText "system" "" (tools b)) "Windows" then (path ++ ".exe") else path;
  windowsFiles b =
    if J.has "windows" (tools b)
    then O.words "libgmp-10.dll libwinpthread-1.dll mlf-host.exe"
    else [];
  copyWindowsFiles b destination =
    do {
      let {
        prefix = J.getText "prefix" "" (J.get "windows" (tools b))
      };
      S.mapM_
        (\name ->
           do {
             source <-
               if eqString name "mlf-host.exe"
               then O.windowsHost
               else ioReturn (prefix ++ ("/bin/" ++ name));
             O.copy source (destination ++ ("/" ++ name))
           })
        (windowsFiles b)
    };
  fingerprint :: Builder -> J.Json -> IO String;
  fingerprint _ value =
    let {
      payload =
        (J.render
           (obj2 "semantic-schema"
              (J.str (Lexer.frontendSemanticVersion ++ ("/" ++ Lexer.builtinInterfaceVersion)))
              "value"
              value) ++
         "\n")
    } in
    ioBind (byteArrayFromString payload) byteArrayDigest;
  validFilesWith :: (String -> IO (Maybe String)) -> String -> J.Json -> IO Bool;
  validFilesWith digest destination saved =
    do {
      checks <-
        S.mapM
          (\entry ->
             do {
               let {
                 path = S.fst entry
               };
               if (O.absolute path ||
                   (O.drivePath path || S.elem eqString ".." (O.split 47 (O.normalize path))))
               then ioReturn False
               else do {
                      found <- digest (destination ++ ("/" ++ path));
                      case found of {
                        Just actual -> ioReturn (eqString actual (J.text (S.snd entry)));
                        Nothing -> ioReturn False
                      }
                    }
             })
          (J.items saved);
      ioReturn (S.not (S.null checks) && S.and checks)
    };
  validFiles :: String -> J.Json -> IO Bool;
  validFiles =
    validFilesWith
      (\path ->
         do {
           present <- fileExists path;
           if present
           then do {
                  actual <- fileDigest path;
                  ioReturn (Just actual)
                }
           else ioReturn Nothing
         });
  cachedValidFiles :: Builder -> String -> J.Json -> IO Bool;
  cachedValidFiles b = validFilesWith (cachedFileDigestMaybe b);
  cacheValidWith :: (String -> IO (Maybe J.Json)) -> (String -> IO (Maybe String)) ->
    String -> String -> IO Bool;
  cacheValidWith readStamp digest destination key =
    do {
      parsed <- readStamp (destination ++ "/artifact.json");
      case parsed of {
        Nothing -> ioReturn False;
        Just value ->
          case value of {
            J.Object _ ->
              if J.equal (J.get "key" value) (J.str key)
              then case J.get "files" value of {
                     J.Object _ -> validFilesWith digest destination (J.get "files" value);
                     _ -> ioReturn False
                   }
              else ioReturn False;
            _ -> ioReturn False
          }
      }
    };
  cacheValid :: String -> String -> IO Bool;
  cacheValid =
    cacheValidWith readProofJson
      (\path ->
         do {
           present <- fileExists path;
           if present
           then do {
                  actual <- fileDigest path;
                  ioReturn (Just actual)
                }
           else ioReturn Nothing
         });
  cachedCacheValid :: Builder -> String -> String -> IO Bool;
  cachedCacheValid b = cacheValidWith (cachedReadJsonMaybe b) (cachedFileDigestMaybe b);
  cached :: Builder -> String -> J.Json -> (String -> IO ()) -> IO String;
  cached b kind inputs action = cachedChecked b kind inputs (\_ -> ioReturn True) action;
  cachedChecked :: Builder ->
                   String -> J.Json -> (String -> IO Bool) -> (String -> IO ()) -> IO String;
  cachedChecked b kind inputs validate action =
    do {
      result <- cachedCheckedResult b kind inputs validate action;
      ioReturn (artifactPath result)
    };
  cachedResult :: Builder -> String -> J.Json -> (String -> IO ()) -> IO J.Json;
  cachedResult b kind inputs action =
    cachedCheckedResult b kind inputs (\_ -> ioReturn True) action;
  cachedCheckedResult :: Builder ->
                         String ->
                         J.Json -> (String -> IO Bool) -> (String -> IO ()) -> IO J.Json;
  cachedCheckedResult b kind inputs validate action =
    do {
      key <- fingerprint b (obj2 "kind" (J.str kind) "inputs" inputs);
      let {
        destination = (cacheDirectory b ++ ("/" ++ key))
      };
      lock <- acquireFileLock (cacheDirectory b ++ ("/.locks/" ++ key));
      result <- catchIOError
        (cachedWhileLocked b kind inputs validate action key destination)
        (\error -> do { releaseFileLock lock; ioError error });
      releaseFileLock lock;
      ioReturn result
    };
  -- Process death still releases the OS lock; recoverable IO failures also
  -- release it before returning control to the current process.
  cachedWhileLocked :: Builder -> String -> J.Json -> (String -> IO Bool) ->
                       (String -> IO ()) -> String -> String -> IO J.Json;
  cachedWhileLocked b kind inputs validate action key destination =
    do {
      ownValid <- cachedCacheValid b destination key;
      reusable <- if ownValid then validate destination else ioReturn False;
      if reusable
      then ioReturn ()
      else do {
             evictCachePrefix b destination;
             putErr ("Building " ++ (kind ++ "\n"));
             work <- temporaryDirectory (directory b) (destination ++ ".work-");
             -- A rejected compile must neither publish a partial artifact nor
             -- retain a lock in a caller that recovers and continues testing.
             catchIOError (action work) (\error -> do {
               evictCachePrefix b work;
               O.remove work;
               ioError error
             });
             paths <- O.files work;
             hashes <-
               S.mapM
                 (\path ->
                    do {
                      hash <- fileDigest path;
                      ioReturn ((,) (O.relative work path) (J.str hash))
                    })
                 paths;
             O.require (S.not (S.null hashes)) (kind ++ " produced no artifacts");
             let {
               stampDoc =
                 info
                   ((:) ((,) "key" (J.str key))
                      ((:) ((,) "inputs" inputs) ((:) ((,) "files" (J.Object hashes)) [])))
             };
             J.write (work ++ "/artifact.json") stampDoc;
             O.remove destination;
             O.move work destination;
             evictCachePrefix b work;
             evictCachePrefix b destination;
             seedArtifactCache b destination stampDoc
           };
      let {
        row =
          info
            ((:) ((,) "kind" (J.str kind))
               ((:) ((,) "key" (J.str key)) ((:) ((,) "cached" (J.Boolean reusable)) [])))
      };
      stamp <- cachedReadJson b (destination ++ "/artifact.json");
      record b "builds" row;
      ioReturn
        (J.set "artifact" (J.str destination)
           (J.set "receipt" (J.str (destination ++ "/artifact.json"))
              (J.set "files" (J.get "files" stamp) (J.set "builds" (J.Array ((:) row [])) row))))
    };
  -- The package graph orders crates. Module imports only determine namespaces;
  -- declarations inside a crate are resolved and inferred together by the compiler.
  pack :: [] String -> String;
  pack fields =
    S.concatMapString (\value -> (showInt (stringLength value) ++ (":" ++ value))) fields;
  packPair :: (,) String String -> String;
  packPair ((,) a b) = pack ((:) a ((:) b []));
  directLibraries :: M.Package -> [] ((,) String String) -> [] String;
  directLibraries p built =
    S.mapMaybe (\name -> S.lookup eqString name built)
      (S.sortBy compareString (M.keys (J.getObject "dependencies" (M.packageData p))));
  validCrateClosure :: String -> IO Bool;
  -- The ordinary artifact stamp already checks our metadata, object and this
  -- receipt. Its recursive inputs were independently checked when saved;
  -- identical SHA256 bytes can reuse that check without decoding every SCC.
  validCrateClosure destination =
    do {
      present <- fileExists (destination ++ "/dependency-files.json");
      if S.not present
      then ioReturn False
      else do {
             saved <- J.read (destination ++ "/dependency-files.json");
             validDependencyFiles saved
           }
    };
  cachedValidCrateClosure :: Builder -> String -> IO Bool;
  cachedValidCrateClosure b destination =
    case cacheSlot b of {
      Nothing -> validCrateClosure destination;
      Just slot ->
        do {
          active <- stToIO (readSTArray slot 0);
          case active of {
            Nothing -> validCrateClosure destination;
            Just (ScheduleCache _ _ _ closures _ _) ->
              case Map.lookup compareString destination closures of {
                Just True -> ioReturn True;
                _ ->
                  do {
                    parsed <- cachedReadJsonMaybe b (destination ++ "/dependency-files.json");
                    case parsed of {
                      Nothing -> ioReturn False;
                      Just saved ->
                        do {
                          ok <- cachedValidDependencyFiles b saved;
                          if ok
                          then do {
                                 after <- stToIO (readSTArray slot 0);
                                 case after of {
                                   Just (ScheduleCache d j i c s n) ->
                                     stToIO
                                       (writeSTArray slot 0
                                          (Just
                                             (ScheduleCache d j i
                                                (Map.insert compareString destination True c) s n)));
                                   Nothing -> ioReturn ()
                                 };
                                 ioReturn True
                               }
                          else ioReturn False
                        }
                    }
                  }
              }
          }
        }
    };
  validDigest value =
    case value of {
      J.String digest ->
        ((stringLength digest == 64) &&
         S.all
           (\i ->
              let {
                c = stringCodeAt digest i
              } in
              (((c >= 48) && (c <= 57)) || ((c >= 97) && (c <= 102))))
           (S.range 0 63));
      _ -> False
    };
  validDependencyShape saved =
    case saved of {
      J.Object entries ->
        let {
          paths = S.map S.fst entries
        } in
        ((S.length paths == S.length (S.nubBy eqString paths)) &&
         S.all (\((,) path digest) -> (Host.absolutePath path && validDigest digest)) entries);
      _ -> False
    };
  validDependencyFilesWith :: (String -> IO (Maybe String)) -> J.Json -> IO Bool;
  validDependencyFilesWith digest saved =
    case saved of {
      J.Object entries ->
        do {
          if S.not (validDependencyShape saved)
          then ioReturn False
          else do {
                 matches <-
                   S.mapM
                     (\((,) path expected) ->
                        do {
                          found <- digest path;
                          case found of {
                            Nothing -> ioReturn False;
                            Just actual -> ioReturn (J.equal expected (J.str actual))
                          }
                        })
                     entries;
                 ioReturn (S.and matches)
               }
        };
      _ -> ioReturn False
    };
  validDependencyFiles saved =
    validDependencyFilesWith
      (\path ->
         do {
           present <- fileExists path;
           if S.not present
           then ioReturn Nothing
           else do {
                  actual <- fileDigest path;
                  ioReturn (Just actual)
                }
         })
      saved;
  cachedValidDependencyFiles :: Builder -> J.Json -> IO Bool;
  cachedValidDependencyFiles b saved = validDependencyFilesWith (cachedFileDigestMaybe b) saved;
  -- A diamond may name one verified file repeatedly, but conflicting SHA256
  -- claims must never be combined into a proof. Reject malformed receipts too.
  mergeDependencyProof left right =
    if S.not (validDependencyShape left && validDependencyShape right)
    then Left "malformed crate dependency proof"
    else do {
           entries <-
             S.foldEither
               (\done ((,) path digest) ->
                  case S.lookup eqString path done of {
                    Nothing -> Right ((:) ((,) path digest) done);
                    Just previous ->
                      if J.equal previous digest
                      then Right done
                      else Left ("conflicting crate dependency proof: " ++ path)
                  })
               (J.items left)
               (J.items right);
           Right (J.Object entries)
         };
  readProofJson path =
    do {
      present <- fileExists path;
      if S.not present
      then ioReturn Nothing
      else do {
             text <- readFile path;
             ioReturn (S.either (\_ -> Nothing) Just (J.parse text))
           }
    };
  validProofStamp artifact stamp =
    case stamp of {
      J.Object _ ->
        case J.get "files" stamp of {
          J.Object files ->
            (validDigest (J.str (O.base artifact)) &&
             (J.equal (J.get "key" stamp) (J.str (O.base artifact)) &&
              (S.all (\name -> J.has name (J.get "files" stamp))
                 (O.words "unit.mlfci unit.mlfco dependency-files.json") &&
               S.all (\((,) _ digest) -> validDigest digest) files)));
          _ -> False
        };
      _ -> False
    };
  verifiedDependencyProofUsing :: (String -> IO (Maybe J.Json)) -> (String -> String -> IO Bool) ->
    (String -> IO Bool) -> (String -> IO String) -> String -> IO J.Json;
  verifiedDependencyProofUsing readJsonFile checkCache checkClosure digest artifact =
    do {
      saved <- readJsonFile (artifact ++ "/artifact.json");
      case saved of {
        Nothing -> ioReturn J.empty;
        Just stamp ->
          if S.not (Host.absolutePath artifact && validProofStamp artifact stamp)
          then ioReturn J.empty
          else do {
                 ownValid <- checkCache artifact (O.base artifact);
                 if S.not ownValid
                 then ioReturn J.empty
                 else do {
                        receipt <- readJsonFile (artifact ++ "/dependency-files.json");
                        case receipt of {
                          Nothing -> ioReturn J.empty;
                          Just transitive ->
                            if S.not (validDependencyShape transitive)
                            then ioReturn J.empty
                            else do {
                                   closureValid <- checkClosure artifact;
                                   if S.not closureValid
                                   then ioReturn J.empty
                                   else do {
                                          let {
                                            files = J.get "files" stamp
                                          };
                                          receiptHash <-
                                            digest (artifact ++ "/dependency-files.json");
                                          if S.not
                                               (J.equal (J.get "dependency-files.json" files)
                                                  (J.str receiptHash))
                                          then ioReturn J.empty
                                          else case mergeDependencyProof
                                                      (obj2 (artifact ++ "/unit.mlfci")
                                                         (J.get "unit.mlfci" files)
                                                         (artifact ++ "/unit.mlfco")
                                                         (J.get "unit.mlfco" files))
                                                      transitive of {
                                                 Left message -> O.fatal message;
                                                 Right proof -> ioReturn proof
                                               }
                                        }
                                 }
                        }
                      }
               }
      }
    };
  verifiedDependencyProofWith :: Builder -> String -> IO J.Json;
  verifiedDependencyProofWith b =
    verifiedDependencyProofUsing (cachedReadJsonMaybe b) (cachedCacheValid b)
      (cachedValidCrateClosure b) (cachedFileDigest b);
  verifiedDependencyProof :: String -> IO J.Json;
  verifiedDependencyProof =
    verifiedDependencyProofUsing readProofJson cacheValid validCrateClosure fileDigest;
  -- Check every claimed path, including transitive paths outside the
  -- metadata graph we are about to consume. A changed proof falls back to
  -- independent decoding rather than authorizing a stale cached check.
  dependencyProofsUsing :: (String -> IO J.Json) -> (J.Json -> IO Bool) -> [] String -> IO J.Json;
  dependencyProofsUsing verifyProof checkFiles artifacts =
    do {
      saved <- S.mapM verifyProof artifacts;
      case S.foldEither mergeDependencyProof J.empty saved of {
        Left message -> O.fatal message;
        Right proof ->
          do {
            guarded <- checkFiles proof;
            ioReturn (if guarded then proof else J.empty)
          }
      }
    };
  dependencyProofsWith :: Builder -> [] String -> IO J.Json;
  dependencyProofsWith b =
    dependencyProofsUsing (verifiedDependencyProofWith b) (cachedValidDependencyFiles b);
  dependencyProofs :: [] String -> IO J.Json;
  dependencyProofs = dependencyProofsUsing verifiedDependencyProof validDependencyFiles;
  provenCrateFilesUsing :: (J.Json -> IO Bool) -> J.Json -> String -> IO Bool;
  provenCrateFilesUsing checkFiles proof metadata =
    let {
      object = Artifact.objectPath metadata
    } in
    if S.not (validDependencyShape proof && (J.has metadata proof && J.has object proof))
    then ioReturn False
    else checkFiles (obj2 metadata (J.get metadata proof) object (J.get object proof));
  provenCrateFilesWith :: Builder -> J.Json -> String -> IO Bool;
  provenCrateFilesWith b = provenCrateFilesUsing (cachedValidDependencyFiles b);
  provenCrateFiles :: J.Json -> String -> IO Bool;
  provenCrateFiles = provenCrateFilesUsing validDependencyFiles;
  checkCrateObjectsUsing :: (J.Json -> String -> IO Bool) -> String -> J.Json ->
    [] ((,) String Artifact.CrateInterface) -> IO ((,) Bool J.Json);
  checkCrateObjectsUsing checkProven ownMetadata proof interfaces =
    do {
      let {
        allIfaces = S.map S.snd interfaces
      };
      checked <-
        S.mapM
          (\((,) metadata iface) ->
             do {
               reused <-
                 if eqString metadata ownMetadata
                 then ioReturn False
                 else checkProven proof metadata;
               if reused
               then ioReturn ((,) True True)
               else do {
                      object <- Artifact.readObjectWithInterfaces allIfaces (Artifact.objectPath metadata) iface;
                      ioReturn ((,) (S.either (\_ -> False) (\_ -> True) object) False)
                    }
             })
          interfaces;
      let {
        count = S.length checked
      };
      let {
        reused = S.length (S.filter S.snd checked)
      };
      let {
        report =
          info
            ((:) ((,) "format" (J.num 1))
               ((:) ((,) "object_count" (J.num count))
                  ((:) ((,) "checked_objects" (J.num (count - reused)))
                     ((:) ((,) "reused_objects" (J.num reused))
                        ((:)
                           ((,) "root_checked"
                              (J.Boolean
                                 (S.any (\((,) metadata _) -> eqString metadata ownMetadata)
                                    interfaces)))
                           [])))))
      };
      ioReturn ((,) (S.all S.fst checked) report)
    };
  checkCrateObjectsWith :: Builder -> String -> J.Json -> [] ((,) String Artifact.CrateInterface) ->
    IO ((,) Bool J.Json);
  checkCrateObjectsWith b = checkCrateObjectsUsing (provenCrateFilesWith b);
  checkCrateObjects :: String -> J.Json -> [] ((,) String Artifact.CrateInterface) ->
    IO ((,) Bool J.Json);
  checkCrateObjects = checkCrateObjectsUsing provenCrateFiles;
  saveCrateClosureUsing :: ([] String -> IO (Either String ([] ((,) String Artifact.CrateInterface)))) ->
    ([] String -> IO J.Json) ->
    (String -> J.Json -> [] ((,) String Artifact.CrateInterface) -> IO ((,) Bool J.Json)) ->
    ([] String -> IO J.Json) -> String -> [] String -> IO ();
  saveCrateClosureUsing loadIfaces loadProofs checkObjects hashAll destination directArtifacts =
    do {
      loaded <- loadIfaces ((:) (destination ++ "/unit.mlfci") []);
      case loaded of {
        Left message -> O.fatal ("invalid generated crate dependency closure: " ++ message);
        Right interfaces ->
          do {
            proof <- loadProofs directArtifacts;
            ownMetadata <- canonicalPath (destination ++ "/unit.mlfci");
            boundValueShared2 <- checkObjects ownMetadata proof interfaces;
            case boundValueShared2 of {
              (,) checked validation ->
                do {
                  O.require checked "invalid generated crate dependency object";
                  O.require (J.getBool "root_checked" False validation)
                    "generated crate object was not independently checked";
                  let {
                    dependencies =
                      S.filter (\((,) path _) -> S.not (eqString path ownMetadata)) interfaces
                  };
                  hashes <-
                    hashAll
                      (S.concatMap
                         (\((,) path _) -> (:) path ((:) (Artifact.objectPath path) []))
                         dependencies);
                  J.write (destination ++ "/dependency-files.json") hashes;
                  J.write (destination ++ "/unit.validation.json") validation
                }
            }
          }
      }
    };
  saveCrateClosureWith :: Builder -> String -> [] String -> IO ();
  saveCrateClosureWith b =
    saveCrateClosureUsing (cachedLoadInterfaces b) (dependencyProofsWith b)
      (checkCrateObjectsWith b) (hashFilesWith b);
  saveCrateClosure :: String -> [] String -> IO ();
  saveCrateClosure =
    saveCrateClosureUsing Artifact.loadInterfaces dependencyProofs checkCrateObjects hashFiles;
  -- Keep declaration identities in the immutable compiler query report. Build
  -- actions repeatedly read their own report, so embed only the bounded summary.
  crateQuerySummary saved =
    J.set "group_count" (J.num (S.length (J.values (J.get "groups" saved))))
      (J.Object (S.filter (\((,) key _) -> S.not (eqString key "groups")) (J.items saved)));
  compileCrate :: Builder ->
                  M.Package ->
                  String -> String -> [] M.Module -> [] String -> Bool -> IO String;
  compileCrate b p kind entry modules dependencies noPrelude =
    do {
      result <- compileCrateResult b p kind entry modules dependencies noPrelude;
      ioReturn (artifactPath result)
    };
  compileCrateResult :: Builder ->
                        M.Package ->
                        String -> String -> [] M.Module -> [] String -> Bool -> IO J.Json;
  -- Keep query storage outside content-addressed crate artifacts so source edits
  -- can reuse checked declaration groups. Compiler identities isolate schemas.
  compileCrateResult = compileCrateResultUsing Nothing;
  -- Executables and tests retain their LLVM inside the checked artifact.
  -- A native library transfers its LLVM to a separately admitted provider.
  compileTargetCrateResult b p kind codegenIdentity entry modules dependencies noPrelude =
    compileCrateResultUsing
      (if J.getBool "compiler-fused-codegen" False (tools b) && S.not (eqString entry "")
       then Just ((,) codegenIdentity []) else Nothing)
      b p kind entry modules dependencies noPrelude;
  compilePackageTarget b p kind codegenIdentity entry modules dependencies noPrelude profile =
    if S.not (supportsNativeCrates b && J.getBool "compiler-fused-codegen" False (tools b)) ||
       S.null dependencies || S.not (S.null (J.items profile))
    then compileTargetCrateResult b p kind codegenIdentity entry modules dependencies noPrelude
    else do {
      rows <- nativeChoices b profile (S.map (\path -> path ++ "/unit.mlfci") dependencies);
      compileCrateResultUsing (Just ((,) codegenIdentity (S.filter eligibleNative rows)))
        b p kind entry modules dependencies noPrelude
    };
  compileCrateResultUsing = compileCrateResultWithLibrary Nothing;
  compileCrateResultWithLibrary retained codegenIdentity b p kind entry modules dependencies noPrelude =
    do {
      let {
        identity = M.crateIdentity p kind
      };
      let {
        ordered = S.sortBy (\a b -> compareString (M.moduleName a) (M.moduleName b)) modules
      };
      sources <-
        S.mapM
          (\m ->
             do {
               (,) hash syntax <- cachedSourceMeta b (M.moduleSource m);
               ioReturn
                 ((,) (M.moduleName m)
                    (J.set "syntax" (J.str syntax)
                       (obj2 "path" (J.str (M.moduleSource m)) "sha256" (J.str hash))))
             })
          ordered;
      imports <-
        S.mapM
          (\artifact ->
             do {
               metadata <- cachedFileDigest b (artifact ++ "/unit.mlfci");
               object <- cachedFileDigest b (artifact ++ "/unit.mlfco");
               ioReturn
                 (info
                    ((:) ((,) "path" (J.str (artifact ++ "/unit.mlfci")))
                       ((:) ((,) "metadata" (J.str metadata))
                          ((:) ((,) "object" (J.str object)) []))))
             })
          dependencies;
      let {
        checkedInputs =
          info
            ((:) ((,) "compiler" (J.get "compiler" (tools b)))
               ((:) ((,) "manager" (J.get "manager" (tools b)))
                  ((:) ((,) "crate" (J.str identity))
                     ((:) ((,) "entry" (J.str entry))
                        ((:) ((,) "no-prelude" (J.Boolean noPrelude))
                           ((:) ((,) "sources" (J.Object sources))
                              ((:) ((,) "dependencies" (J.Array imports)) [])))))))
      };
      let {
        inputs = case codegenIdentity of {
          Nothing -> checkedInputs;
          Just ((,) _ rows) -> if S.null rows then J.set "emission" (J.str "retained-root-v1") checkedInputs
            else J.set "native-plan" (J.Array (S.map nativeChoiceKey rows))
              (J.set "emission" (J.str "retained-native-root-v1") checkedInputs)
        }
      };
      let {
        queries =
          (cacheDirectory b ++
           ("/.queries/" ++
            (identity ++ ("/" ++ J.getText "sha256" "" (J.get "compiler" (tools b))))))
      };
      let {
        builtin =
          (cacheDirectory b ++
           ("/.queries/builtin-prelude/" ++
            (J.getText "sha256" "" (J.get "compiler" (tools b)) ++ "/unit")))
      };
      O.mkdir queries;
      O.mkdir (O.parent builtin);
      result <-
        cachedCheckedResult b ("crate " ++ identity) inputs (cachedValidCrateClosure b)
          (\work ->
             do {
               let {
                 spec =
                   pack
                     ((:) "MLF-CRATE-1"
                        ((:) identity
                           ((:) entry
                              ((:) (if noPrelude then "true" else "false")
                                 ((:)
                                    (pack
                                       (S.map
                                          (\m ->
                                             packPair ((,) (M.moduleName m) (M.moduleSource m)))
                                          ordered))
                                    ((:)
                                       (pack
                                          (S.map (\path -> (path ++ "/unit.mlfci")) dependencies))
                                       ((:) queries ((:) builtin []))))))))
               };
               writeFile (work ++ "/crate.spec") spec;
               case codegenIdentity of {
                 Nothing -> do {
                   case retained of {
                     Nothing ->
                       runCompilerCommand b work
                         ["build", "--emit", "checked", work ++ "/crate.spec", "-o", work ++ "/unit"] "";
                     Just slot -> do {
                       scratch <- lazyScratch b slot;
                       symbol <- nativeSymbol b identity;
                       (,) providers unfoldingTables <- nativeProvidersForMetadata b (S.map (\path -> path ++ "/unit.mlfci") dependencies);
                       options <- libraryRequestOptions scratch symbol J.empty providers unfoldingTables;
                       runCompilerCommand b work (S.concat [
                         ["build", "--emit", "library-llvm", work ++ "/crate.spec", "-o", work ++ "/unit"],
                         options, ["--closure-report", scratch ++ "/closure.json"]]) (scratch ++ "/library.ll")
                     }
                   }
                 };
                 Just ((,) identity []) -> do {
                   codegen <- codegenDirectory b identity;
                   O.mkdir codegen;
                   runCompilerCommand b work
                     ["build", "--emit", "llvm", work ++ "/crate.spec", "-o", work ++ "/unit",
                      "--codegen-cache", codegen, "--query-report", work ++ "/retained-codegen-query.json"]
                     (work ++ "/retained.ll");
                   present <- fileExists (work ++ "/retained-codegen-query.json");
                   O.require present "compiler did not report retained-root LLVM emission"
                 };
                 Just ((,) _ rows) -> do {
                   let { report = work ++ "/retained-native-report.json" };
                   nativeArgs <- nativeArguments b work rows report;
                   runCompilerCommand b work (S.append ["build", "--emit", "llvm", work ++ "/crate.spec",
                     "-o", work ++ "/unit"] nativeArgs)
                     (work ++ "/retained.ll");
                   present <- fileExists report;
                   O.require present "compiler did not report native-root dependency selections"
                 }
               };
               S.mapM_
                 (\extension ->
                    do {
                      present <- fileExists (work ++ ("/unit" ++ extension));
                      O.require present ("compiler did not produce crate artifact " ++ extension)
                    })
                 (O.words ".mlfci .mlfco .queries");
               evictCachePrefix b (O.parent builtin);
               saveCrateClosureWith b work dependencies;
               detailed <- J.read (work ++ "/unit.queries");
               J.write (work ++ "/unit.query-summary.json") (crateQuerySummary detailed);
               O.remove (work ++ "/crate.spec")
             });
      let {
        artifact = artifactPath result;
        reused = J.getBool "cached" False result
      };
      if S.not reused then notifyPublishedCrate b (artifact ++ "/unit.mlfci") else ioReturn ();
      saved <- cachedReadJson b (artifact ++ "/unit.query-summary.json");
      validation <- cachedReadJson b (artifact ++ "/unit.validation.json");
      let {
        current =
          if reused
          then J.set "inferred_groups" (J.num 0)
                 (J.set "reused_groups" (J.get "group_count" saved) saved)
          else saved
      };
      let {
        queriesNow =
          J.set "outer_cached" (J.Boolean reused)
            (J.set "cache_source" (J.str (if reused then "crate-artifact" else "inference-queries"))
               current)
      };
      let {
        validationNow =
          J.set "outer_cached" (J.Boolean reused)
            (J.set "cache_source"
               (J.str (if reused then "crate-artifact" else "dependency-receipts"))
               (if reused
                then J.set "root_checked" (J.Boolean False)
                       (J.set "checked_objects" (J.num 0)
                          (J.set "reused_objects" (J.get "object_count" validation) validation))
                else validation))
      };
      let {
        row =
          info
            ((:) ((,) "crate" (J.str identity))
               ((:) ((,) "outer_cached" (J.Boolean reused))
                  ((:) ((,) "metadata" (J.str (artifact ++ "/unit.mlfci")))
                     ((:) ((,) "query_report" (J.str (artifact ++ "/unit.queries")))
                        ((:) ((,) "queries" queriesNow)
                           ((:)
                              ((,) "validation_report"
                                 (J.str (artifact ++ "/unit.validation.json")))
                              ((:) ((,) "validation" validationNow) [])))))))
      };
      record b "crates" row;
      ioReturn
        (J.set "crates" (J.Array ((:) row []))
           (J.set "metadata" (J.str (artifact ++ "/unit.mlfci"))
              (J.set "validation" validationNow result)))
    };
  libraries :: Builder -> Bool -> IO ([] ((,) String String));
  libraries b noPrelude = libraryLoop b noPrelude [] (M.packages (graph b));
  -- A checked release is a library action too. Wrap its relocated root in an
  -- ordinary artifact receipt so workers and final validation use one contract.
  -- Materialization still runs on a cache hit to verify the pinned producer
  -- bundle and repair any damaged installed dependency before receipt reuse.
  lazyScratch :: Builder -> STArray IOWorld (Maybe String) -> IO String;
  lazyScratch b slot =
    do {
      existing <- stToIO (readSTArray slot 0);
      case existing of {
        Just path -> ioReturn path;
        Nothing ->
          do {
            path <- temporaryDirectory (directory b) (directory b ++ "/retained-library-");
            stToIO (writeSTArray slot 0 (Just path));
            ioReturn path
          }
      }
    };
  cleanupLazyScratch :: STArray IOWorld (Maybe String) -> IO ();
  cleanupLazyScratch slot =
    do {
      existing <- stToIO (readSTArray slot 0);
      case existing of {
        Just path -> O.remove path;
        Nothing -> ioReturn ()
      }
    };
  libraryResult :: Builder -> M.Package -> [] String -> Bool -> IO J.Json;
  libraryResult = libraryResultIn Nothing True;
  libraryResultUsing prime b p dependencies noPrelude =
    if prime && supportsNativeCrates b && S.not (M.isRelease p) &&
       J.getBool "compiler-retained-library" False (tools b)
    then do {
      slot <- stToIO (newSTArray 1 Nothing);
      result <- catchIOError (libraryResultIn (Just slot) prime b p dependencies noPrelude)
        (\error -> do { cleanupLazyScratch slot; ioError error });
      cleanupLazyScratch slot;
      ioReturn result
    } else libraryResultIn Nothing prime b p dependencies noPrelude;
  libraryResultIn retained prime b p dependencies noPrelude = do {
    result <- checkedLibraryResultUsing retained b p dependencies noPrelude;
    let { released = M.isRelease p; cached = J.getBool "cached" False result;
          identity = M.crateIdentity p "library";
          metadata = importPath result ++ "/unit.mlfci" };
    recordDependencyMode b "check" (if released
      then Mode.Decision identity Mode.CheckedIR "admitted pinned checked release"
      else if cached then Mode.Decision identity Mode.CheckedIR "reused checked crate"
      else Mode.Decision identity Mode.Source "compiled package sources");
    if prime && supportsNativeCrates b && S.not released
      then do {
             scratch <-
               case retained of {
                 Nothing -> ioReturn Nothing;
                 Just slot -> stToIO (readSTArray slot 0)
               };
             ensureNativeLibraryUsing scratch b metadata cached
           }
      else ioReturn ();
    ioReturn result
  };
  checkedLibraryResult = checkedLibraryResultUsing Nothing;
  checkedLibraryResultUsing retained b p dependencies noPrelude =
    if S.not (M.isRelease p)
    then compileCrateResultWithLibrary retained Nothing b p "library" "" (M.packageModules p) dependencies noPrelude
    else do {
           let {
             digest = J.getText "release-sha256" "" (M.packageData p)
           };
           let {
             identity = M.crateIdentity p "library"
           };
           path <-
             R.materializePinned (M.packageRoot p) digest (cacheDirectory b)
               (J.getText "sha256" "" (J.get "compiler" (tools b)))
               noPrelude;
           evictCachePrefix b (O.parent path);
           evictCachePrefix b
             (cacheDirectory b ++
              ("/.queries/builtin-prelude/" ++ J.getText "sha256" "" (J.get "compiler" (tools b))));
           current <- fileDigest (M.packagePath p);
           O.require (eqString current digest) "release manifest SHA-256 changed during import";
           metadata <- cachedFileDigest b (path ++ "/unit.mlfci");
           object <- cachedFileDigest b (path ++ "/unit.mlfco");
           let {
             inputs =
               info
                 ((:) ((,) "compiler" (J.get "compiler" (tools b)))
                    ((:) ((,) "manager" (J.get "manager" (tools b)))
                       ((:) ((,) "crate" (J.str identity))
                          ((:) ((,) "release" (J.str digest))
                             ((:) ((,) "no-prelude" (J.Boolean noPrelude))
                                ((:) ((,) "metadata" (J.str metadata))
                                   ((:) ((,) "object" (J.str object)) [])))))))
           };
           result <-
             cachedCheckedResult b ("release " ++ identity) inputs (cachedValidCrateClosure b)
               (\work ->
                  do {
                    O.copy (path ++ "/unit.mlfci") (work ++ "/unit.mlfci");
                    O.copy (path ++ "/unit.mlfco") (work ++ "/unit.mlfco");
                    copiedMetadata <- fileDigest (work ++ "/unit.mlfci");
                    copiedObject <- fileDigest (work ++ "/unit.mlfco");
                    O.require (eqString metadata copiedMetadata && eqString object copiedObject)
                      "installed release changed during import";
                    saveCrateClosureWith b work [];
                    closure <- J.read (work ++ "/dependency-files.json");
                    let {
                      installed =
                        obj2 (path ++ "/unit.mlfci") (J.str metadata) (path ++ "/unit.mlfco")
                          (J.str object)
                    };
                    case mergeDependencyProof closure installed of {
                      Left message -> O.fatal message;
                      Right proof -> J.write (work ++ "/dependency-files.json") proof
                    }
                  });
           let {
             row =
               info
                 ((:) ((,) "crate" (J.str identity))
                    ((:) ((,) "sha256" (J.str digest))
                       ((:) ((,) "metadata" (J.str (path ++ "/unit.mlfci")))
                          ((:) ((,) "artifact" (J.str (artifactPath result)))
                             ((:) ((,) "outer_cached" (J.get "cached" result))
                                ((:) ((,) "inferred_groups" (J.num 0)) []))))))
           };
           record b "releases" row;
           ioReturn
             (J.set "import_artifact" (J.str path)
                (J.set "releases" (J.Array ((:) row []))
                   (J.set "metadata" (J.str (path ++ "/unit.mlfci")) result)))
         };
  libraryLoop :: Builder ->
                 Bool ->
                 [] ((,) String String) -> [] M.Package -> IO ([] ((,) String String));
  libraryLoop b noPrelude done pending =
    case pending of {
      [] -> ioReturn done;
      (:) p rest ->
        if S.null (M.packageModules p)
        then libraryLoop b noPrelude done rest
        else do {
               result <- libraryResult b p (directLibraries p done) noPrelude;
               libraryLoop b noPrelude (S.snoc done ((,) (M.packageName p) (importPath result)))
                 rest
             }
    };
  releasePackage b destination =
    do {
      let {
        p = M.rootPackage (graph b)
      };
      O.require (S.not (S.null (M.packageModules p))) "release requires a package library";
      built <- libraries b False;
      let {
        artifact =
          S.fromMaybe (panic "missing release library") (S.lookup eqString (M.packageName p) built)
      };
      verifyInputs b;
      R.publish (artifact ++ "/unit.mlfci") (J.getText "sha256" "" (J.get "compiler" (tools b)))
        False
        (M.packageName p)
        (J.getText "version" "" (M.packageData p))
        destination
    };
  runtimeObject :: Builder -> IO String;
  runtimeObject b = runtimeObjectWithPgo b J.empty;
  runtimeObjectWithPgo :: Builder -> J.Json -> IO String;
  runtimeObjectWithPgo b profile =
    do {
      result <- runtimeObjectWithPgoResult b profile;
      ioReturn (artifactPath result)
    };
  runtimeObjectWithPgoResult :: Builder -> J.Json -> IO J.Json;
  -- Relative basename makes internal C function profile names independent of
  -- the build directory. Ordinary builds retain their original invocation.
  runtimeObjectWithPgoResult b profile =
    do {
      let {
        allFlags = J.getStrings "flags" (J.get "gmp" (tools b))
      };
      let {
        cflags =
          S.append (S.filter (\f -> (O.starts "-I" f || O.starts "-D" f)) allFlags) (objectFlags b)
      };
      let {
        inputs =
          info
            (S.append
               (S.map (\key -> (,) key (J.get key (tools b)))
                  (O.words "clang runtime runtime-path system machine native_environment gmp"))
               ((:) ((,) "flags" (J.stringArray (S.append (O.words "-O2 -std=c11") cflags))) []))
      };
      let {
        options = S.append (O.words "-O2 -std=c11") (S.append cflags (pgoFlags profile))
      };
      let {
        runtime = J.getText "runtime-path" "" (tools b)
      };
      let {
        profiled = S.not (S.null (J.items profile))
      };
      let {
        nativeInputs =
          if profiled
          then J.set "runtime-cwd" (J.str (O.parent runtime))
                 (J.set "flags" (J.stringArray options) (pgoInputs profile inputs))
          else inputs
      };
      let {
        compileFresh =
          cachedResult b "runtime object" nativeInputs
            (\work ->
               do {
                 ignored <-
                   capture b (if profiled then O.parent runtime else work)
                     (S.append ((:) (clang b) options)
                        ((:) "-c"
                           ((:) (if profiled then O.base runtime else runtime)
                              ((:) "-o" ((:) (work ++ "/runtime.o") [])))))
                     ""
                     "";
                 present <- fileExists (work ++ "/runtime.o");
                 O.require present "C compiler did not produce runtime object"
               });
        requestedLibs = J.getText "runtime-libs" "" (config b)
      };
      if profiled || eqString requestedLibs ""
      then compileFresh
      else do {
             let {
               system = J.getText "system" "" (tools b);
               machine = J.getText "machine" "" (tools b);
               archiveCflags = RuntimeLibs.compileFlags system allFlags;
               probeDir = directory b ++ "/runtime-libs-probe"
             };
             verified <-
               RuntimeLibs.verify requestedLibs probeDir (clang b) runtime archiveCflags
                 (J.get "gmp" (tools b)) system machine;
             case verified of {
               Right verifiedLibs ->
                 let {
                   coreArchive = RuntimeLibs.verifiedCorePath verifiedLibs;
                   sysArchive = RuntimeLibs.verifiedSysPath verifiedLibs;
                   coreSha = RuntimeLibs.verifiedCoreSha verifiedLibs;
                   sysSha = RuntimeLibs.verifiedSysSha verifiedLibs;
                   fp = RuntimeLibs.verifiedFingerprint verifiedLibs;
                   headerBindings = RuntimeLibs.verifiedHeaderBindings verifiedLibs;
                   manifest = RuntimeLibs.verifiedManifest verifiedLibs;
                   manifestText = J.render manifest ++ "\n";
                   archiveInputs =
                     J.set "runtime-libs-core-sha256" (J.str coreSha)
                       (J.set "runtime-libs-sys-sha256" (J.str sysSha)
                          (J.set "runtime-libs-header-bindings" headerBindings
                             (J.set "runtime-libs-fingerprint" (J.str fp)
                                (J.set "runtime-libs-format" (J.str RuntimeLibs.manifestFormat) inputs))));
                   expectedArchiveFiles =
                     S.sortBy compareString
                       [RuntimeLibs.coreArchiveName, RuntimeLibs.sysArchiveName, RuntimeLibs.manifestName];
                   validateCached dest =
                     do {
                       let {
                         cPath = dest ++ ("/" ++ RuntimeLibs.coreArchiveName);
                         sPath = dest ++ ("/" ++ RuntimeLibs.sysArchiveName);
                         mPath = dest ++ ("/" ++ RuntimeLibs.manifestName);
                         objPath = dest ++ "/runtime.o"
                       };
                       objPresent <- fileExists objPath;
                       cOk <- fileExists cPath;
                       sOk <- fileExists sPath;
                       mOk <- fileExists mPath;
                       stampParsed <- readProofJson (dest ++ "/artifact.json");
                       let {
                         stampExact =
                           case stampParsed of {
                             Just stamp ->
                               case J.get "files" stamp of {
                                 J.Object rows ->
                                   S.eqList eqString
                                     (S.sortBy compareString (S.map S.fst rows))
                                     expectedArchiveFiles;
                                 _ -> False
                               };
                             Nothing -> False
                           }
                       };
                       if objPresent || S.not (cOk && (sOk && (mOk && stampExact)))
                       then ioReturn False
                       else do {
                              cHash <- fileDigest cPath;
                              sHash <- fileDigest sPath;
                              mWant <- RuntimeLibs.digestString manifestText;
                              mHash <- fileDigest mPath;
                              ioReturn
                                (eqString cHash coreSha &&
                                 (eqString sHash sysSha && eqString mHash mWant))
                            }
                     }
                 } in
                 do {
                   record b "runtime_header_bindings" (J.Object [(,) "bindings" headerBindings]);
                   cachedCheckedResult b "runtime archives" archiveInputs validateCached
                     (\work ->
                        do {
                          let {
                            destCore = work ++ ("/" ++ RuntimeLibs.coreArchiveName);
                            destSys = work ++ ("/" ++ RuntimeLibs.sysArchiveName)
                          };
                          O.copy coreArchive destCore;
                          O.copy sysArchive destSys;
                          copiedCore <- fileDigest destCore;
                          copiedSys <- fileDigest destSys;
                          O.require (eqString copiedCore coreSha && eqString copiedSys sysSha)
                            "verified runtime archive changed during staging";
                          writeFile (work ++ ("/" ++ RuntimeLibs.manifestName)) manifestText
                        })
                 };
               Left reason ->
                 do {
                   putErr
                     ("mlfpkg: runtime-libs verification failed (" ++
                      (reason ++ "); falling back to source compile\n"));
                   O.mkdir probeDir;
                   resolvedProbe <- canonicalPath probeDir;
                   preDeps <-
                     RuntimeLibs.withExclusiveDir (resolvedProbe ++ ".lock")
                       (O.join resolvedProbe ".mlf-runtime-fallback-")
                       (\workDir ->
                          RuntimeLibs.probeSingleDepBindings workDir (clang b) runtime options);
                   record b "runtime_header_bindings" (J.Object [(,) "bindings" preDeps]);
                   let {
                     fallbackInputs = J.set "runtime-header-bindings" preDeps nativeInputs;
                     validateFallback dest =
                       do {
                         objOk <- fileExists (dest ++ "/runtime.o");
                         corePresent <- fileExists (dest ++ ("/" ++ RuntimeLibs.coreArchiveName));
                         sysPresent <- fileExists (dest ++ ("/" ++ RuntimeLibs.sysArchiveName));
                         stampParsed <- readProofJson (dest ++ "/artifact.json");
                         let {
                           stampExact =
                             case stampParsed of {
                               Just stamp ->
                                 case J.get "files" stamp of {
                                   J.Object rows -> S.eqList eqString (S.map S.fst rows) ["runtime.o"];
                                   _ -> False
                                 };
                               Nothing -> False
                             }
                         };
                         ioReturn (objOk && (S.not corePresent && (S.not sysPresent && stampExact)))
                       }
                   };
                   cachedCheckedResult b "runtime object" fallbackInputs validateFallback
                     (\work ->
                        do {
                          let { depFile = work ++ "/runtime.d" };
                          ignored <-
                            capture b work
                              (S.append ((:) (clang b) options)
                                 (S.append ["-MD", "-MT", "runtime.o", "-MF", depFile, "-c", runtime, "-o", work ++ "/runtime.o"] []))
                              ""
                              "";
                          present <- fileExists (work ++ "/runtime.o");
                          O.require present "C compiler did not produce runtime object";
                          actualDeps <- RuntimeLibs.depBindingsFromFile work depFile;
                          O.remove depFile;
                          postDeps <-
                            RuntimeLibs.withExclusiveDir (resolvedProbe ++ ".lock")
                              (O.join resolvedProbe ".mlf-runtime-fallback-post-")
                              (\workDir ->
                                 RuntimeLibs.probeSingleDepBindings workDir (clang b) runtime options);
                          O.require (J.equal preDeps actualDeps && J.equal preDeps postDeps)
                            "runtime headers changed during fallback compile"
                        })
                 }
             }
           }
    };
  emitCrate :: Builder -> String -> String -> String -> IO String;
  emitCrate b crate metadataHash objectHash =
    do {
      result <- emitCrateResult b "legacy" crate metadataHash objectHash;
      ioReturn (artifactPath result)
    };
  codegenDirectory :: Builder -> String -> IO String;
  codegenDirectory b targetIdentity = do {
    partition <- fingerprint b (J.str targetIdentity);
    ioReturn (cacheDirectory b ++ "/.codegen/" ++ partition ++
      "/" ++ J.getText "sha256" "" (J.get "compiler" (tools b)))
  };
  supportsNativeCrates b = case J.get "native-crate-target" (tools b) of {
    J.Object _ -> True;
    _ -> False
  };
  nativeLibraryKind :: String;
  nativeLibraryKind = "native crate library";
  -- A fixed-point compiler must emit the same symbols when rebuilt with its
  -- own executable or a different cache directory. The artifact key and
  -- admission receipt independently bind the producer, layout and all bodies.
  nativeSymbol b crate = fingerprint b (obj2 "crate" (J.str crate) "export-abi" (J.str Native.exportAbi));
  nativeLibraryInputs b metadata = do {
    result <- Native.producerInputsWith (cachedLoadInterfaces b) (cachedDigestFile b)
      (J.get "native-crate-target" (tools b)) metadata;
    case result of { Left message -> O.fatal message; Right inputs -> ioReturn inputs }
  };
  primeNativeLibrary b metadata = ensureNativeLibrary b metadata False;
  ensureNativeLibrary = ensureNativeLibraryUsing Nothing;
  withDirectProvidersDigest :: J.Json -> J.Json -> J.Json;
  withDirectProvidersDigest digest inputs = case digest of {
    J.Null -> inputs;
    _ -> J.set "direct_providers_sha256" digest inputs
  };
  withUnfoldingTablesDigest :: J.Json -> J.Json -> J.Json;
  withUnfoldingTablesDigest digest inputs = case digest of {
    J.Null -> inputs;
    _ -> J.set "unfolding_tables_sha256" digest inputs
  };
  ensureNativeLibraryUsing retained b metadata cached = do {
    loadedIface <- cachedReadInterface b metadata;
    let { depPaths = case loadedIface of {
      Right iface -> S.map Artifact.dependencyPath (Artifact.crateDependencies iface);
      Left _ -> []
    } };
    (,) providers unfoldingTables <- nativeProvidersForMetadata b depPaths;
    providersDigest <- directProvidersDigest providers;
    unfoldingsDigest <- unfoldingTablesDigest unfoldingTables;
    baseInputs <- nativeLibraryInputs b metadata;
    let { inputs = withUnfoldingTablesDigest unfoldingsDigest (withDirectProvidersDigest providersDigest baseInputs) };
    -- An IR-only build can already have published the checked crate. Build a
    -- missing native provider on demand; an existing damaged provider still
    -- goes through ordinary checked-IR fallback during artifact admission.
    existing <- if cached then do {
      key <- fingerprint b (obj2 "kind" (J.str nativeLibraryKind) "inputs" inputs);
      directoryExists (cacheDirectory b ++ "/" ++ key)
    } else ioReturn False;
    if existing then ioReturn () else
      buildNativeLibraryWithProviders retained b metadata inputs providers providersDigest unfoldingTables unfoldingsDigest
  };
  directProvidersFromChoices :: [] J.Json -> J.Json;
  directProvidersFromChoices rows = let {
    slotNum value = case value of { J.Number text -> readInt text; _ -> 0 - 1 };
    mergeWorkers exports directRows = case directRows of {
      [] -> [];
      (:) dw restDw -> let { target = slotNum (J.get "slot" dw) } in case exports of {
        [] -> [];
        (:) expRow restExp -> let { expSlot = slotNum (J.get "slot" expRow) } in
          if expSlot < target then mergeWorkers restExp directRows
          else if expSlot == target then (:) (J.object [
            (,) "key" (J.get "key" expRow),
            (,) "slot" (J.get "slot" dw),
            (,) "arity" (J.get "arity" dw),
            (,) "strict_order" (J.get "strict_order" dw)]) (mergeWorkers restExp restDw)
          else mergeWorkers exports restDw
      }
    };
    provider row = if S.not (eligibleNative row) then Nothing else let {
      contract = J.get "contract" row;
      directRows = case J.get "direct_workers" contract of { J.Array items -> items; _ -> [] };
      workers = if S.null directRows then []
        else mergeWorkers (J.values (J.get "exports" contract)) directRows
    } in if S.null workers then Nothing else Just (J.object [
      (,) "crate_id" (J.get "crate_id" row),
      (,) "identity" (J.get "identity" row),
      (,) "workers" (J.array workers)]);
    providers = S.mapMaybe provider rows
  } in if S.null providers then J.Null else J.array providers;
  unfoldingTablesFromChoices :: [] J.Json -> J.Json;
  unfoldingTablesFromChoices rows = let {
    tablePin row = if S.not (eligibleNative row) || S.not (J.has "unfoldings_sha256" row) then Nothing else let {
      cid = J.getText "crate_id" "" row;
      objPath = J.getText "path" "" row;
      pinned = J.getObject "pinned" row;
      ifaceRow = S.find (\entry -> eqString (J.getText "crate_id" "" entry) cid) (J.values (J.get "interfaces" pinned))
    } in case ifaceRow of {
      Nothing -> Nothing;
      Just entry -> Just ((,) cid (J.object [
        (,) "path" (J.str (O.parent objPath ++ "/unfoldings.mlfu")),
        (,) "sha256" (J.get "unfoldings_sha256" row),
        (,) "interface_sha256" (J.get "sha256" entry)]))
    };
    entries = S.sortBy (\a b -> compareString (S.fst a) (S.fst b)) (S.mapMaybe tablePin rows)
  } in if S.null entries then J.Null else J.Object entries;
  nativeProvidersForMetadata :: Builder -> [] String -> IO ((,) J.Json J.Json);
  nativeProvidersForMetadata b paths =
    if S.null paths || S.not (supportsNativeCrates b) then ioReturn ((,) J.Null J.Null)
    else do {
      rows <- nativeChoices b J.empty paths;
      ioReturn ((,) (directProvidersFromChoices rows) (unfoldingTablesFromChoices rows))
    };
  directProvidersDigest :: J.Json -> IO J.Json;
  directProvidersDigest providers = case providers of {
    J.Null -> ioReturn J.Null;
    _ -> do {
      digest <- ioBind (byteArrayFromString (J.render providers)) byteArrayDigest;
      ioReturn (J.str digest)
    }
  };
  unfoldingTablesDigest :: J.Json -> IO J.Json;
  unfoldingTablesDigest tables = case tables of {
    J.Null -> ioReturn J.Null;
    J.Object [] -> ioReturn J.Null;
    _ -> do {
      digest <- ioBind (byteArrayFromString (J.render tables)) byteArrayDigest;
      ioReturn (J.str digest)
    }
  };
  libraryRequestOptions work identity closure providers unfoldingTables = let {
    base = J.object
      [(,) "kind" (J.str "library"), (,) "identity" (J.str identity),
       (,) "contract" (J.str (work ++ "/contract.json")),
       (,) "unfoldings" (J.str (work ++ "/unfoldings.mlfu")),
       (,) "checked_closure" closure];
    withProviders = case providers of { J.Null -> base; _ -> J.set "direct_providers" providers base };
    full = case unfoldingTables of {
      J.Null -> withProviders;
      J.Object [] -> withProviders;
      _ -> J.set "unfolding_tables" unfoldingTables withProviders
    }
  } in nativeRequest work full;
  -- This proof lives in a fresh worker-private directory. Rebind only the
  -- root's two staging paths; every dependency path and digest stays exact.
  retainedLibraryMatches scratch metadata inputs providersDigest unfoldingsDigest = do {
    report <- readProofJson (scratch ++ "/closure.json");
    ir <- fileExists (scratch ++ "/library.ll");
    contract <- fileExists (scratch ++ "/contract.json");
    case report of {
      Just saved@(J.Object _) -> let {
        root = case J.get "root" saved of { J.String path -> path; _ -> "" };
        relocate path = if eqString path metadata then root
          else if eqString path (Artifact.objectPath metadata) then Artifact.objectPath root else path;
        expected = J.Object (S.map (\((,) path digest) -> (,) (relocate path) digest)
          (J.items (J.get "checked_closure" inputs)))
      } in ioReturn (ir && contract && Host.absolutePath root &&
        J.equal expected (J.get "checked_closure" saved) &&
        J.equal providersDigest (J.get "direct_providers_sha256" saved) &&
        J.equal unfoldingsDigest (J.get "unfolding_tables_sha256" saved));
      _ -> ioReturn False
    }
  };
  buildNativeLibrary = buildNativeLibraryUsing Nothing;
  buildNativeLibraryUsing retained b metadata inputs = do {
    loadedIface <- cachedReadInterface b metadata;
    let { depPaths = case loadedIface of {
      Right iface -> S.map Artifact.dependencyPath (Artifact.crateDependencies iface);
      Left _ -> []
    } };
    (,) providers unfoldingTables <- nativeProvidersForMetadata b depPaths;
    providersDigest <- directProvidersDigest providers;
    unfoldingsDigest <- unfoldingTablesDigest unfoldingTables;
    buildNativeLibraryWithProviders retained b metadata
      (withUnfoldingTablesDigest unfoldingsDigest (withDirectProvidersDigest providersDigest inputs))
      providers providersDigest unfoldingTables unfoldingsDigest
  };
  buildNativeLibraryWithProviders retained b metadata inputs providers providersDigest unfoldingTables unfoldingsDigest = do {
    identity <- nativeSymbol b (J.getText "crate_id" "" inputs);
    let { validate path = do {
      checked <- Native.admitWith (cachedDigestFile b) (cachedReadJsonEither b) path inputs identity;
      ioReturn (S.either (\_ -> False) (\_ -> True) checked)
    } };
    ignored <- cachedCheckedResult b nativeLibraryKind inputs validate (\work -> do {
      let { ir = work ++ "/library.ll"; contract = work ++ "/contract.json";
            unfoldings = work ++ "/unfoldings.mlfu" };
      let { fromFile = do {
        options <- libraryRequestOptions work identity (J.get "checked_closure" inputs) providers unfoldingTables;
        runCompilerCommand b work (S.append ["build", "--emit", "library-llvm", metadata] options) ir
      } };
      case retained of {
        Nothing -> fromFile;
        Just scratch -> do {
          same <- retainedLibraryMatches scratch metadata inputs providersDigest unfoldingsDigest;
          if same then do {
            O.move (scratch ++ "/library.ll") ir;
            O.move (scratch ++ "/contract.json") contract;
            hasUnfoldings <- fileExists (scratch ++ "/unfoldings.mlfu");
            if hasUnfoldings then O.move (scratch ++ "/unfoldings.mlfu") unfoldings else ioReturn ()
          }
          else fromFile
        }
      };
      status <- J.read contract;
      if eqString (J.getText "status" "" status) "eligible" then do {
        compiled <- capture b work (S.append ((:) (clang b) (llvmObjectFlags b J.empty))
          [ir, "-o", work ++ "/unit.o"]) "" "";
        ioReturn ()
      } else O.require (eqString (J.getText "status" "" status) "unsupported")
        "invalid native crate producer status";
      published <- Native.publish work inputs identity;
      case published of { Left message -> O.fatal message; Right _ -> ioReturn () }
    });
    ioReturn ()
  };
  missingNative crate reason = info [(,) "crate_id" (J.str crate),
    (,) "status" (J.str "unsupported"), (,) "reason" (J.str reason)];
  nativeStampFiles key inputs value = case value of {
    J.Object _ -> case J.get "files" value of {
      files@(J.Object entries) -> do {
        S.ensure (J.equal (J.get "key" value) (J.str key) && J.equal inputs (J.get "inputs" value))
          "cached native artifact inputs changed";
        S.ensure (J.has "contract.json" files && J.has "native.json" files &&
          S.all (S.compose validDigest S.snd) entries) "invalid native producer file inventory";
        Right files
      };
      _ -> Left "invalid native producer file inventory"
    };
    _ -> Left "invalid native producer receipt"
  };
  cachedNativeObjectUsing :: (String -> IO (Either String J.Json)) ->
    (String -> IO (Either String String)) -> (String -> IO String) ->
    String -> String -> J.Json -> String -> IO (Either String J.Json);
  cachedNativeObjectUsing readJsonFile digestFileFn fileDigestFn dir key inputs symbol =
    do {
      let { stamp = dir ++ "/artifact.json" };
      parsed <- readJsonFile stamp;
      case parsed of {
        Left message ->
          do {
            present <- fileExists stamp;
            if S.not present
            then ioReturn (Left "no cached native object")
            else ioReturn (Left message)
          };
        Right stampValue ->
          case nativeStampFiles key inputs stampValue of {
            Left message -> ioReturn (Left message);
            Right files ->
              do {
                checked <- Native.admitWith digestFileFn readJsonFile dir inputs symbol;
                case checked of {
                  Left message -> ioReturn (Left message);
                  Right row ->
                    do {
                      receipt <- fileDigestFn (dir ++ "/native.json");
                      ioReturn
                        (do {
                           S.ensure
                             (J.equal (J.get "native.json" files) (J.str receipt) &&
                              J.equal (J.get "contract.json" files) (J.get "contract_sha256" row) &&
                              (if eligibleNative row
                               then J.equal (J.get "unit.o" files) (J.get "sha256" row) &&
                                    J.equal (J.get "unfoldings.mlfu" files) (J.get "unfoldings_sha256" row)
                               else S.not (J.has "unit.o" files) && S.not (J.has "unfoldings.mlfu" files)))
                             "cached native artifact failed validation";
                           Right row
                         })
                    }
                }
              }
          }
      }
    };
  cachedNativeObjectWith :: Builder -> String -> String -> J.Json -> String -> IO (Either String J.Json);
  cachedNativeObjectWith b dir key inputs symbol =
    let {
      check =
        cachedNativeObjectUsing (cachedReadJsonEither b) (cachedDigestFile b)
          (cachedFileDigest b) dir key inputs symbol
    } in
    case cacheSlot b of {
      Nothing -> cachedNativeObject dir key inputs symbol;
      Just slot ->
        do {
          active <- stToIO (readSTArray slot 0);
          case active of {
            Nothing -> cachedNativeObject dir key inputs symbol;
            Just (ScheduleCache _ _ _ _ _ natives) ->
              case Map.lookup compareString dir natives of {
                Just (CachedNative cachedKey cachedInputs row) ->
                  if (eqString cachedKey key &&
                      (J.equal cachedInputs inputs &&
                       eqString (J.getText "identity" "" row) symbol))
                  then ioReturn (Right row)
                  else check;
                Nothing ->
                  do {
                    result <- check;
                    case result of {
                      Right row ->
                        do {
                          after <- stToIO (readSTArray slot 0);
                          case after of {
                            Just (ScheduleCache d j i c s n) ->
                              stToIO
                                (writeSTArray slot 0
                                   (Just
                                      (ScheduleCache d j i c s
                                         (Map.insert compareString dir
                                            (CachedNative key inputs row) n))));
                            Nothing -> ioReturn ()
                          };
                          ioReturn (Right row)
                        };
                      Left message -> ioReturn (Left message)
                    }
                  }
              }
          }
        }
    };
  cachedNativeObject :: String -> String -> J.Json -> String -> IO (Either String J.Json);
  cachedNativeObject = cachedNativeObjectUsing Native.readJson Native.digestFile fileDigest;
  nativeChoiceWithInputs b profile graphRows inputs ((,) metadata iface) = let {
    id = Artifact.crateId iface;
    missing reason = ioReturn (missingNative id reason)
  } in if S.not (supportsNativeCrates b) then missing
      (J.getText "native-crate-unavailable" "compiler lacks native crate support" (tools b))
    else if eqString id Artifact.builtinCrateIdentity then missing "compiler-owned checked Prelude"
    else if S.not (S.null (J.items profile)) then missing "target uses whole-program native PGO"
    else if O.starts (cacheDirectory b ++ "/.releases/") metadata then missing "pinned checked release"
    else do {
      identity <- nativeSymbol b id;
      key <- fingerprint b (obj2 "kind" (J.str nativeLibraryKind) "inputs" inputs);
      checked <- cachedNativeObjectWith b (cacheDirectory b ++ "/" ++ key) key inputs identity;
      case checked of {
        Left message -> missing message;
        Right row -> ioReturn (if eligibleNative row
          then J.set "pinned" (Native.pinnedRow graphRows metadata inputs row) row else row)
      }
    };
  nativeChoices b profile paths = do {
    loaded <- cachedLoadInterfaces b paths;
    case loaded of {
      Left message -> O.fatal message;
      Right rows -> do {
        let { canNative = supportsNativeCrates b && S.null (J.items profile) };
        prepared <- if canNative
          then Native.producerInputsForWith (cachedDigestFile b) (J.get "native-crate-target" (tools b)) rows
          else ioReturn (Right []);
        case prepared of {
          Left message -> O.fatal message;
          Right baseInputsList -> let {
            baseInputsMap = Map.fromList compareString baseInputsList;
            depMaps = S.foldlStrict (\acc ((,) _ iface) -> let {
              cid = Artifact.crateId iface;
              direct = S.map Artifact.dependencyId (Artifact.crateDependencies iface);
              trans = S.foldlStrict (\m d -> Map.union compareString m
                (Map.insert compareString d () (Map.findWithDefault compareString Map.empty d acc)))
                Map.empty direct
            } in seq trans (Map.insert compareString cid trans acc)) Map.empty rows;
            step ((,) chosenById chosenRev) row@((,) metadata iface) = let {
              cid = Artifact.crateId iface
            } in do {
              inputs <- if S.not canNative || eqString cid Artifact.builtinCrateIdentity ||
                  O.starts (cacheDirectory b ++ "/.releases/") metadata
                then ioReturn J.Null
                else let {
                  baseInputs = S.fromMaybe (panic "missing native producer inputs")
                    (Map.lookup compareString metadata baseInputsMap);
                  trans = Map.findWithDefault compareString Map.empty cid depMaps;
                  depChoices = S.mapMaybe (\((,) d _) -> Map.lookup compareString d chosenById) (Map.toList trans);
                  providers = directProvidersFromChoices depChoices;
                  unfoldingTables = unfoldingTablesFromChoices depChoices
                } in do {
                  digest <- directProvidersDigest providers;
                  unfoldingsDigest <- unfoldingTablesDigest unfoldingTables;
                  ioReturn (withUnfoldingTablesDigest unfoldingsDigest (withDirectProvidersDigest digest baseInputs))
                };
              choice <- nativeChoiceWithInputs b profile rows inputs row;
              let { nextMap = Map.insert compareString cid choice chosenById;
                    nextRev = (:) ((,) cid choice) chosenRev };
              seq nextMap (seq nextRev (ioReturn ((,) nextMap nextRev)))
            }
          } in do {
            (,) _ chosenRev <- S.foldM step ((,) Map.empty []) rows;
            ioReturn (S.map S.snd (S.sortBy (\a c -> compareString (S.fst a) (S.fst c)) chosenRev))
          }
        }
      }
    }
  };
  eligibleNative row = eqString (J.getText "status" "" row) "eligible";
  nativeRequestPath work = work ++ "/native-request.json";
  nativeRequest work request = do {
    let { path = nativeRequestPath work };
    J.write path (J.set "format" (J.str "mlf-native-request-v1") request);
    ioReturn ["--native-request", path]
  };
  nativeArguments b work rows report = do {
    let { target = work ++ "/native-target.json"; plan = work ++ "/native-plan.json" };
    J.write target (J.get "native-crate-target" (tools b));
    targetHash <- fileDigest target;
    J.write plan (info [(,) "format" (J.str Native.pinnedPlanFormat),
      (,) "target_sha256" (J.str targetHash), (,) "dependencies" (J.Array (S.map (J.get "pinned") rows))]);
    digest <- fileDigest plan;
    let { checkedPin row = case J.get "checked" (J.getObject "pinned" row) of {
            pinned@(J.Object _) -> Just ((,) (J.getText "path" "" pinned) (J.get "sha256" pinned));
            _ -> Nothing
          };
          tables = unfoldingTablesFromChoices rows;
          reqBase = J.object [(,) "kind" (J.str "program"), (,) "dependencies" (J.str plan),
            (,) "checked_unfoldings" (J.object (S.mapMaybe checkedPin rows)),
            (,) "sha256" (J.str digest), (,) "target" (J.str target), (,) "report" (J.str report)];
          reqFull = case tables of {
            J.Null -> reqBase;
            J.Object [] -> reqBase;
            _ -> J.set "unfolding_tables" tables reqBase
          } };
    nativeRequest work reqFull
  };
  nativeChoiceKey row = J.Object (S.filter (\((,) key _) -> S.not (eqString key "contract")) (J.items row));
  -- The compile action publishes these outputs in its ordinary immutable
  -- artifact receipt. File existence alone is not evidence that LLVM belongs
  -- to the current checked root and compiler. Older/checked-only artifacts
  -- continue through the independently cached disk emission path.
  validRetainedEmission :: Builder -> String -> String -> String -> IO Bool;
  validRetainedEmission b crate metadataHash objectHash =
    validRetainedFor b crate metadataHash objectHash [];
  validRetainedFor b crate metadataHash objectHash native = do {
    parsed <- cachedReadJsonMaybe b (crate ++ "/artifact.json");
    case parsed of {
      Nothing -> ioReturn False;
      Just stamp -> do {
        let { inputs = J.get "inputs" stamp; files = J.get "files" stamp };
        let { nativeMode = S.not (S.null native);
              basis = if nativeMode then eqString (J.getText "emission" "" inputs) "retained-native-root-v1" &&
                J.equal (J.get "native-plan" inputs) (J.Array (S.map nativeChoiceKey native))
              else eqString (J.getText "emission" "" inputs) "retained-root-v1" };
        if S.not (basis &&
                J.equal (J.get "compiler" inputs) (J.get "compiler" (tools b)) &&
                eqString (J.getText "unit.mlfci" "" files) metadataHash &&
                eqString (J.getText "unit.mlfco" "" files) objectHash)
        then ioReturn False else do {
          matches <- S.mapM (\name -> do {
            let { expected = J.get name files; path = crate ++ "/" ++ name };
            if S.not (validDigest expected) then ioReturn False else do {
              actual <- cachedFileDigestMaybe b path;
              case actual of {
                Nothing -> ioReturn False;
                Just digest -> ioReturn (J.equal expected (J.str digest))
              }
            }
          }) ["retained.ll", if nativeMode then "retained-native-report.json" else "retained-codegen-query.json"];
          ioReturn (S.and matches)
        }
      }
    }
  };
  emitCrateResult :: Builder -> String -> String -> String -> String -> IO J.Json;
  -- Query storage follows a stable target identity, never invocation IDs or the
  -- worker count. Independent targets therefore do not share an emission lock.
  -- Bootstrap seeds predate explicit report outputs. Their query storage is
  -- private to this worker even if an interrupted coordinator is restarted.
  emitCrateResult b targetIdentity crate metadataHash objectHash =
    emitCrateResultUsing b targetIdentity crate metadataHash objectHash Nothing;
  emitPackageCrate b targetIdentity crate metadataHash objectHash profile = do {
    loaded <- cachedReadInterface b (crate ++ "/unit.mlfci");
    case loaded of {
      Left message -> O.fatal message;
      Right iface -> do {
        rows <- nativeChoices b profile (S.map Artifact.dependencyPath (Artifact.crateDependencies iface));
        emitCrateResultUsing b targetIdentity crate metadataHash objectHash (Just rows)
      }
    }
  };
  nativeLinkInventory rows report = do {
    let { eligible = S.filter eligibleNative rows; id row = J.getText "crate_id" "" row;
          selected = J.getStrings "selected" report; modes = J.values (J.get "dependency_modes" report);
          availableIds = S.map id rows; ids = S.map id eligible;
          decisionIds = S.map (J.getText "dependency" "") modes };
    O.require (eqString (J.getText "format" "" report) Native.reportFormat &&
      S.length decisionIds == S.length (S.nubBy eqString decisionIds) &&
      S.all (\key -> S.elem eqString key availableIds) decisionIds &&
      S.all (\key -> S.elem eqString key decisionIds) ids &&
      S.length selected == S.length (S.nubBy eqString selected) &&
      S.all (\key -> S.elem eqString key ids) selected)
      "native program report differs from compiler request";
    decisions <- S.mapM (\row -> do {
      let { key = id row;
            bound = S.elem eqString key selected;
            result = S.find (\decision -> eqString (J.getText "dependency" "" decision) key) modes;
            mode = if bound then Mode.Native else case result of {
              Just actual -> if eqString (J.getText "mode" "" actual) "unused" then Mode.Unused else Mode.CheckedIR;
              Nothing -> Mode.CheckedIR
            };
            reason = case result of { Just actual -> if S.not (eligibleNative row) &&
                eqString (J.getText "mode" "" actual) "ir" then J.getText "reason" "" row
                else J.getText "reason" "" actual;
              Nothing -> J.getText "reason" "" row } };
      O.require (S.not (eqString reason "") && case result of {
        Nothing -> S.not (eligibleNative row);
        Just actual -> eqString (J.getText "mode" "" actual) (Mode.name mode)
      }) "incomplete native dependency decision";
      ioReturn (Mode.json (Mode.Decision key mode reason))
    }) rows;
    let { objects = S.map (\row -> info
            [(,) "dependency" (J.get "crate_id" row), (,) "identity" (J.get "identity" row),
             (,) "path" (J.get "path" row), (,) "sha256" (J.get "sha256" row),
             (,) "contract_sha256" (J.get "contract_sha256" row)])
          (S.filter (\row -> S.elem eqString (id row) selected) eligible) };
    ioReturn (info [(,) "dependency_modes" (J.Array decisions), (,) "objects" (J.Array objects)])
  };
  emptyNativeReport = info [(,) "format" (J.str Native.reportFormat),
    (,) "selected" (J.Array []), (,) "dependency_modes" (J.Array [])];
  emitCrateResultUsing b targetIdentity crate metadataHash objectHash choices =
    do {
      let { rows = S.fromMaybe [] choices; native = S.filter eligibleNative rows };
      let {
        basis =
          info
            ((:) ((,) "compiler" (J.get "compiler" (tools b)))
               ((:) ((,) "crate-path" (J.str crate))
                  ((:) ((,) "metadata" (J.str metadataHash))
                     ((:) ((,) "object" (J.str objectHash))
                        ((:) ((,) "abi" (J.str "compact-bdwgc-v1")) [])))))
      };
      let { inputs = case choices of {
        Nothing -> basis;
        Just _ -> J.set "dependency-artifacts" (J.Array (S.map nativeChoiceKey rows)) basis
      } };
      codegen <- codegenDirectory b targetIdentity;
      O.mkdir codegen;
      retained <- validRetainedFor b crate metadataHash objectHash native;
      result <-
        cachedResult b "LLVM emission" inputs
          (\work ->
             do {
               let {
                 report = (work ++ "/codegen-query.json")
               };
               let {
                 arguments =
                   ["build", "--emit", "llvm", "--interface", crate ++ "/unit.mlfci",
                    "--cache", codegen, "--query-report", report]
               };
               if S.not (S.null native) then do {
                 let { output = work ++ "/native-report.json" };
                 nativeArgs <- nativeArguments b work native output;
                 if retained then do {
                   O.copy (crate ++ "/retained.ll") (work ++ "/program.ll");
                   O.copy (crate ++ "/retained-native-report.json") output
                 } else
                   runCompilerCommand b work (S.append ["build", "--emit", "llvm", "--interface", crate ++ "/unit.mlfci"]
                     nativeArgs) (work ++ "/program.ll");
                 modes <- J.read output;
                 inventory <- nativeLinkInventory rows modes;
                 J.write (work ++ "/native-dependencies.json") inventory;
                 J.write report (info [(,) "backend" (J.str "native-crate"),
                   (,) "input_reused" (J.Boolean False), (,) "optimized_reused" (J.Boolean False)])
               } else do {
                 case choices of {
                   Nothing -> ioReturn ();
                   Just _ -> do {
                     inventory <- nativeLinkInventory rows emptyNativeReport;
                     J.write (work ++ "/native-dependencies.json") inventory
                   }
                 };
                 if retained then do {
                   O.copy (crate ++ "/retained.ll") (work ++ "/program.ll");
                   O.copy (crate ++ "/retained-codegen-query.json") report
                 } else
                   runCompilerCommand b work arguments (work ++ "/program.ll")
               };
               present <- fileExists report;
               O.require present "compiler did not report the LLVM cache query"
             });
      let {
        artifact = artifactPath result
      };
      saved <- cachedReadJson b (artifact ++ "/codegen-query.json");
      let {
        reused = J.getBool "cached" False result
      };
      let {
        current =
          if reused
          then J.set "input_reused" (J.Boolean True)
                 (J.set "optimized_reused" (J.Boolean True) saved)
          else saved
      };
      let {
        queries =
          J.set "outer_cached" (J.Boolean reused)
            (J.set "cache_source"
               (J.str (if reused then "emission-artifact"
                       else if retained then "retained-root"
                       else if S.null native then "codegen-queries" else "native-crates"))
               current)
      };
      let {
        row =
          info
            ((:) ((,) "metadata" (J.str (crate ++ "/unit.mlfci")))
               ((:) ((,) "query_report" (J.str (artifact ++ "/codegen-query.json")))
                  ((:) ((,) "queries" queries) [])))
      };
      let { reported = case choices of {
        Nothing -> row;
        Just _ -> J.set "native_report" (J.str (artifact ++ "/native-dependencies.json")) row
      } };
      record b "codegen" reported;
      case choices of {
        Nothing -> ioReturn ();
        Just _ -> do {
          inventory <- cachedReadJson b (artifact ++ "/native-dependencies.json");
          S.mapM_ (S.compose (recordDependencyMode b "link") savedDecision)
            (J.values (J.get "dependency_modes" inventory))
        }
      };
      ioReturn (J.set "codegen" (J.Array ((:) reported [])) result)
    };
  nativeLLVMObject :: Builder -> String -> IO String;
  nativeLLVMObject b emitted = nativeLLVMObjectWithPgo b emitted J.empty;
  nativeLLVMObjectWithPgo :: Builder -> String -> J.Json -> IO String;
  nativeLLVMObjectWithPgo b emitted profile =
    do {
      result <- nativeLLVMObjectWithPgoResult b emitted profile;
      ioReturn (artifactPath result)
    };
  llvmObjectFlags b profile = S.append (O.words "-O2 -Wno-override-module -c")
    (S.append (J.getStrings "ir-flags" (tools b)) (S.append (objectFlags b) (pgoFlags profile)));
  nativeLLVMObjectWithPgoResult :: Builder -> String -> J.Json -> IO J.Json;
  nativeLLVMObjectWithPgoResult b emitted profile =
    do {
      digest <- cachedFileDigest b (emitted ++ "/program.ll");
      let {
        options = llvmObjectFlags b profile
      };
      let {
        inputs =
          info
            (S.append
               (S.map (\key -> (,) key (J.get key (tools b)))
                  (O.words "clang system machine native_environment"))
               ((:) ((,) "llvm" (J.str digest))
                  ((:) ((,) "flags" (J.stringArray options)) [])))
      };
      cachedResult b "LLVM object" (pgoInputs profile inputs)
        (\work ->
           do {
             ignored <-
               capture b work
                 (S.append ((:) (clang b) options)
                    ((:) (emitted ++ "/program.ll") ((:) "-o" ((:) (work ++ "/program.o") []))))
                 ""
                 "";
             present <- fileExists (work ++ "/program.o");
             O.require present "LLVM compiler did not produce native object"
           })
    };
  linkNative :: Builder -> String -> String -> IO String;
  linkNative b llvm runtime = linkNativeWithPgo b llvm runtime J.empty;
  linkNativeWithPgo :: Builder -> String -> String -> J.Json -> IO String;
  linkNativeWithPgo b llvm runtime profile =
    do {
      result <- linkNativeWithPgoResult b llvm runtime profile;
      ioReturn (artifactPath result)
    };
  linkNativeWithPgoResult :: Builder -> String -> String -> J.Json -> IO J.Json;
  linkNativeWithPgoResult b llvm runtime profile =
    linkNativeObjects b llvm runtime profile [];
  verifyNativeLinkWith :: (J.Json -> IO Bool) -> Builder -> [] J.Json -> IO ();
  verifyNativeLinkWith checkFiles b objects = do {
    let { paths = S.map (J.getText "path" "") objects };
    O.require (S.length paths == S.length (S.nubBy eqString paths)) "duplicate native library object";
    S.mapM_ (\row -> do {
      let { path = J.getText "path" "" row; dir = O.parent path; key = O.base dir };
      O.require (eqString path (cacheDirectory b ++ ("/" ++ (key ++ "/unit.o"))) &&
        validDigest (J.str key) && validDigest (J.get "sha256" row) && validDigest (J.get "contract_sha256" row))
        "invalid native link artifact";
      valid <- checkFiles (obj2 path (J.get "sha256" row)
        (dir ++ "/contract.json") (J.get "contract_sha256" row));
      O.require valid ("native crate library changed before publication: " ++ path)
    }) objects
  };
  verifyNativeLink b objects = verifyNativeLinkWith validDependencyFiles b objects;
  cachedVerifyNativeLink b objects = verifyNativeLinkWith (cachedValidDependencyFiles b) b objects;
  linkPackageResult b llvm runtime emitted profile = do {
    inventory <- cachedReadJson b (emitted ++ "/native-dependencies.json");
    let { objects = J.values (J.get "objects" inventory) };
    cachedVerifyNativeLink b objects;
    result <- linkNativeObjects b llvm runtime profile objects;
    if J.getBool "cached" False result
    then ioReturn ()
    else verifyNativeLink b objects;
    ioReturn result
  };
  verifyRuntimeArchives :: String -> String -> String -> IO ();
  verifyRuntimeArchives runtime expectedCore expectedSys = do {
    actualCore <- fileDigest (runtime ++ ("/" ++ RuntimeLibs.coreArchiveName));
    actualSys <- fileDigest (runtime ++ ("/" ++ RuntimeLibs.sysArchiveName));
    O.require (eqString actualCore expectedCore && eqString actualSys expectedSys)
      "runtime archives changed before or during native link"
  };
  linkNativeObjects b llvm runtime profile objects =
    do {
      llvmHash <- cachedFileDigest b (llvm ++ "/program.o");
      runtimeStamp <- cachedReadJson b (runtime ++ "/artifact.json");
      let {
        stampInputs = J.get "inputs" runtimeStamp;
        stampFiles = J.get "files" runtimeStamp;
        coreArchive = runtime ++ ("/" ++ RuntimeLibs.coreArchiveName);
        sysArchive = runtime ++ ("/" ++ RuntimeLibs.sysArchiveName);
        system = J.getText "system" "" (tools b);
        isArchiveArtifact = J.has "runtime-libs-format" stampInputs
      };
      (,,) runtimeInputField runtimeLinkItems archiveCheck <-
        if isArchiveArtifact
        then do {
               strayObj <- fileExists (runtime ++ "/runtime.o");
               O.require
                 (S.not strayObj &&
                  (S.not (J.has "runtime.o" stampFiles) &&
                   (J.has RuntimeLibs.coreArchiveName stampFiles &&
                    (J.has RuntimeLibs.sysArchiveName stampFiles &&
                     J.has RuntimeLibs.manifestName stampFiles))))
                 "corrupt or mixed runtime archives cache artifact";
               let {
                 expectedCore = J.getText RuntimeLibs.coreArchiveName "" stampFiles;
                 expectedSys = J.getText RuntimeLibs.sysArchiveName "" stampFiles;
                 inputCore = J.getText "runtime-libs-core-sha256" "" stampInputs;
                 inputSys = J.getText "runtime-libs-sys-sha256" "" stampInputs
               };
               O.require (eqString expectedCore inputCore && eqString expectedSys inputSys)
                 "runtime archive stamp does not match verified digests";
               verifyRuntimeArchives runtime expectedCore expectedSys;
               ioReturn
                 ((,,)
                    ((,) "runtime-archives" (obj2 "core" (J.str expectedCore) "sys" (J.str expectedSys)))
                    (RuntimeLibs.archiveLinkArgs system coreArchive sysArchive)
                    (Just ((,) expectedCore expectedSys)))
             }
        else do {
               O.require
                 (J.has "runtime.o" stampFiles &&
                  (S.not (J.has RuntimeLibs.coreArchiveName stampFiles) &&
                   S.not (J.has RuntimeLibs.sysArchiveName stampFiles)))
                 "corrupt or mixed runtime object cache artifact";
               runtimeHash <- cachedFileDigest b (runtime ++ "/runtime.o");
               ioReturn
                 ((,,) ((,) "runtime-object" (J.str runtimeHash)) ((:) (runtime ++ "/runtime.o") []) Nothing)
             };
      let {
        libraries = J.getStrings "flags" (J.get "gmp" (tools b))
      };
      let {
        options =
          S.append (O.words "-O2 -Wno-override-module")
            (if eqString (J.getText "mode" "" profile) "generate"
             then (:) "-fprofile-generate" []
             else [])
      };
      let {
        hostFlags =
          if J.has "windows" (tools b)
          then (:) "-lshell32" ((:) "-Wl,--no-insert-timestamp" (stackFlags b))
          else stackFlags b
      };
      let {
        trailing = S.append libraries (S.append ((:) "-lm" []) hostFlags)
      };
      let {
        inputs =
          info
            (S.append
               (S.map (\key -> (,) key (J.get key (tools b)))
                  (O.words "clang system machine native_environment gmp"))
               ((:) ((,) "llvm-object" (J.str llvmHash))
                  ((:) runtimeInputField
                     ((:) ((,) "flags" (J.stringArray (S.append options trailing))) []))))
      };
      let { withLibraries = if S.null objects then inputs else J.set "native-crates" (J.Array objects) inputs };
      cachedResult b "native link"
        (pgoInputs profile
           (if J.has "windows" (tools b)
            then J.set "windows" (J.get "windows" (tools b)) withLibraries
            else withLibraries))
        (\work ->
           do {
             case archiveCheck of {
               Just ((,) expectedCore expectedSys) -> verifyRuntimeArchives runtime expectedCore expectedSys;
               Nothing -> ioReturn ()
             };
             ignored <-
               capture b work
                 (S.append ((:) (clang b) options)
                    (S.append ((:) (llvm ++ "/program.o") (S.map (J.getText "path" "") objects))
                       (S.append runtimeLinkItems
                          (S.append trailing ["-o", executable b (work ++ "/program")]))))
                 ""
                 "";
             case archiveCheck of {
               Just ((,) expectedCore expectedSys) -> verifyRuntimeArchives runtime expectedCore expectedSys;
               Nothing -> ioReturn ()
             };
             present <- fileExists (executable b (work ++ "/program"));
             O.require present "linker did not produce executable";
             copyWindowsFiles b work
           })
    };
  buildTarget :: Builder -> M.Package -> String -> J.Json -> Bool -> IO ((,) String String);
  buildTarget b p name target publish =
    do {
      boundValueShared3 <- M.targetCrateModules (graph b) p target;
      case boundValueShared3 of {
        (,) entry ms ->
          do {
            let {
              noPrelude = J.getBool "no-prelude" False target
            };
            built <- libraries b noPrelude;
            let {
              dependencies =
                S.nubBy eqString
                  (S.append
                     (S.mapMaybe (\n -> S.lookup eqString n built)
                        (M.targetDependencyNames p target))
                     (S.maybe [] (\path -> (:) path [])
                        (S.lookup eqString (M.packageName p) built)))
            };
            let { profile = pgoForTarget b p name };
            compilation <- compilePackageTarget b p ("target-" ++ name)
              (M.crateIdentity p ("target-" ++ name)) entry ms dependencies noPrelude profile;
            let { crate = artifactPath compilation };
            metadataHash <- cachedFileDigest b (crate ++ "/unit.mlfci");
            objectHash <- cachedFileDigest b (crate ++ "/unit.mlfco");
            emission <-
              emitPackageCrate b (M.crateIdentity p ("target-" ++ name)) crate metadataHash
                objectHash profile;
            let {
              emitted = artifactPath emission
            };
            llvm <- nativeLLVMObjectWithPgo b emitted profile;
            runtime <- runtimeObjectWithPgo b profile;
            link <- linkPackageResult b llvm runtime emitted profile;
            let { linked = artifactPath link };
            result <- assembleTargetResult b p name target crate emitted linked profile;
            let {
              artifact = artifactPath result
            };
            if publish then queuePublication b name artifact else ioReturn ();
            ioReturn ((,) (executable b (artifact ++ "/program")) artifact)
          }
      }
    };
  assembleTargetResult :: Builder ->
                          M.Package ->
                          String -> J.Json -> String -> String -> String -> J.Json -> IO J.Json;
  -- Preserve both the metadata's object sibling and the fixed-point IR record.
  assembleTargetResult b p name target crate emitted linked profile =
    do {
      metadataHash <- cachedFileDigest b (crate ++ "/unit.mlfci");
      objectHash <- cachedFileDigest b (crate ++ "/unit.mlfco");
      binaryHash <- cachedFileDigest b (executable b (linked ++ "/program"));
      llvmHash <- cachedFileDigest b (emitted ++ "/program.ll");
      nativeInventory <- cachedFileDigest b (emitted ++ "/native-dependencies.json");
      let {
        inputs =
          info
            ((:) ((,) "toolchain" (tools b))
               ((:) ((,) "target" target)
                  ((:) ((,) "crate-path" (J.str crate))
                     ((:) ((,) "metadata" (J.str metadataHash))
                        ((:) ((,) "object" (J.str objectHash))
                           ((:) ((,) "llvm" (J.str llvmHash))
                              ((:) ((,) "binary" (J.str binaryHash)) [])))))))
      };
      result <-
        cachedCheckedResult b ("executable " ++ (M.packageName p ++ (":" ++ name)))
          (pgoInputs profile (J.set "native-dependencies" (J.str nativeInventory) inputs))
          (cachedValidCrateClosure b)
          (\work ->
             do {
               O.copy (crate ++ "/unit.mlfci") (work ++ "/unit.mlfci");
               O.copy (crate ++ "/unit.mlfco") (work ++ "/unit.mlfco");
               O.copy (crate ++ "/dependency-files.json") (work ++ "/dependency-files.json");
               O.copy (emitted ++ "/program.ll") (work ++ "/program.ll");
               O.copy (emitted ++ "/native-dependencies.json") (work ++ "/native-dependencies.json");
               O.copy (executable b (linked ++ "/program")) (executable b (work ++ "/program"));
               copyWindowsFiles b work
             });
      ioReturn (J.set "binary" (J.str (executable b (artifactPath result ++ "/program"))) result)
    };
  queuePublication :: Builder -> String -> String -> IO ();
  queuePublication b name artifact =
    do {
      stamp <- cachedReadJson b (artifact ++ "/artifact.json");
      record b "pending-publications"
        (J.set "name" (J.str name)
           (J.set "binary" (J.str (executable b (artifact ++ "/program")))
              (J.set "files" (J.get "files" stamp)
                 (obj2 "artifact" (J.str artifact) "key" (J.str (O.base artifact))))))
    };
  -- A worker receipt fixes the bytes that the invocation consumed. Comparing
  -- it with the current artifact stamp also rejects a replacement whose own
  -- checksums are internally consistent but differ from the completed action.
  validActionResultWith :: (String -> String -> IO Bool) -> (String -> IO (Maybe J.Json)) ->
    (String -> IO Bool) -> J.Json -> IO Bool;
  validActionResultWith checkCache readJsonFile checkClosure result =
    do {
      let {
        artifact = artifactPath result
      };
      let {
        key = J.getText "key" "" result
      };
      if S.not
           (Host.absolutePath artifact &&
            (validDigest (J.str key) && eqString (O.base artifact) key))
      then ioReturn False
      else do {
             own <- checkCache artifact key;
             if S.not own
             then ioReturn False
             else do {
                    savedStamp <- readJsonFile (artifact ++ "/artifact.json");
                    case savedStamp of {
                      Nothing -> ioReturn False;
                      Just stamp ->
                        if S.not (J.equal (J.get "files" result) (J.get "files" stamp))
                        then ioReturn False
                        else do {
                               imported <- validImportResultWith readJsonFile result;
                               if S.not imported
                               then ioReturn False
                               else if (J.has "metadata" result || J.has "binary" result)
                                    then checkClosure artifact
                                    else ioReturn True
                             }
                    }
                  }
           }
    };
  validActionResult :: J.Json -> IO Bool;
  validActionResult = validActionResultWith cacheValid readProofJson validCrateClosure;
  cachedValidActionResult :: Builder -> J.Json -> IO Bool;
  cachedValidActionResult b =
    validActionResultWith (cachedCacheValid b) (cachedReadJsonMaybe b) (cachedValidCrateClosure b);
  validImportResultWith :: (String -> IO (Maybe J.Json)) -> J.Json -> IO Bool;
  validImportResultWith readJsonFile result =
    if S.not (J.has "import_artifact" result)
    then ioReturn True
    else do {
           let {
             path = importPath result
           };
           if S.not
                (Host.absolutePath path &&
                 eqString (J.getText "metadata" "" result) (path ++ "/unit.mlfci"))
           then ioReturn False
           else do {
                  saved <- readJsonFile (artifactPath result ++ "/dependency-files.json");
                  case saved of {
                    Nothing -> ioReturn False;
                    Just proof ->
                      do {
                        let {
                          files = J.get "files" result
                        };
                        ioReturn
                          (validDependencyShape proof &&
                           (J.has (path ++ "/unit.mlfci") proof &&
                            (J.has (path ++ "/unit.mlfco") proof &&
                             (J.equal (J.get (path ++ "/unit.mlfci") proof)
                                (J.get "unit.mlfci" files) &&
                              J.equal (J.get (path ++ "/unit.mlfco") proof)
                                (J.get "unit.mlfco" files)))))
                      }
                  }
                }
         };
  validImportResult result = validImportResultWith readProofJson result;
  validateWorkerResultsUsing :: (String -> IO String) -> (J.Json -> IO Bool) -> J.Json -> IO ();
  validateWorkerResultsUsing digest checkAction scheduled =
    do {
      let {
        directory = O.parent (J.getText "plan" "" scheduled)
      };
      invocation <- digest (directory ++ "/context.json");
      planDigest <- digest (J.getText "plan" "" scheduled);
      O.require
        (eqString invocation (J.getText "invocation_id" "" scheduled) &&
         eqString planDigest (J.getText "plan_digest" "" scheduled))
        "build invocation changed during build/test";
      S.mapM_
        (\job ->
           do {
             let {
               identity = J.getText "id" "" job
             };
             saved <- J.read (directory ++ ("/jobs/" ++ (identity ++ "/result.json")));
             O.require
               (J.getBool "complete" False saved &&
                (eqString (J.getText "id" "" saved) identity &&
                 eqString (J.getText "invocation_id" "" saved) invocation))
               ("worker receipt changed during build/test: " ++ identity);
             valid <- checkAction (J.get "result" saved);
             O.require valid ("worker artifact changed during build/test: " ++ identity)
           })
        (J.values (J.get "jobs" scheduled))
    };
  validateWorkerResultsWith :: Builder -> J.Json -> IO ();
  validateWorkerResultsWith b =
    validateWorkerResultsUsing (cachedFileDigest b) (cachedValidActionResult b);
  validateWorkerResults :: J.Json -> IO ();
  validateWorkerResults = validateWorkerResultsUsing fileDigest validActionResult;
  -- Published names form one transaction, including shared DLLs and the manager's
  -- helper. Backups remain until every rename succeeds. Recovery runs under the
  -- build-directory lock before a later command overwrites its report.
  publicationRoot :: String -> String;
  publicationRoot buildDirectory = (buildDirectory ++ "/bin/.mlf-publications");
  publicationName :: String -> Bool;
  publicationName name =
    ((stringLength name > 0) &&
     (S.not (O.starts "." name) &&
      S.all
        (\i ->
           let {
             c = stringCodeAt name i
           } in
           (((c >= 48) && (c <= 57)) ||
            (((c >= 65) && (c <= 90)) ||
             (((c >= 97) && (c <= 122)) || ((c == 45) || ((c == 46) || (c == 95)))))))
        (S.range 0 (stringLength name - 1))));
  publicationFile :: String -> String -> String -> J.Json;
  publicationFile name source digest =
    J.set "sha256" (J.str digest) (obj2 "name" (J.str name) "source" (J.str source));
  publicationFiles :: Builder -> J.Json -> [] J.Json -> IO ([] J.Json);
  publicationFiles b report publications =
    do {
      let {
        binaries =
          S.concatMap
            (\row ->
               let {
                 artifact = J.getText "artifact" "" row
               } in
               let {
                 files = J.get "files" row
               } in
               (:)
                 (publicationFile (O.base (executable b (J.getText "name" "" row)))
                    (executable b (artifact ++ "/program"))
                    (J.text (J.get (O.base (executable b "program")) files)))
                 (S.map
                    (\name ->
                       publicationFile name (artifact ++ ("/" ++ name)) (J.text (J.get name files)))
                    (windowsFiles b)))
            publications
      };
      let {
        manager =
          (eqString (M.packageName (M.rootPackage (graph b))) "mlf-compiler" &&
           S.any (\row -> eqString (J.getText "name" "" row) "mlfpkg") publications)
      };
      helper <-
        if manager
        then do {
               let {
                 helpers =
                   S.map (J.get "helper") (J.values (J.getOr "scheduler" (J.Array []) report))
               };
               O.require (S.not (S.null helpers)) "missing build runner installation identity";
               let {
                 identity = S.head helpers
               };
               ioReturn
                 ((:)
                    (publicationFile (O.base (executable b "mlf-build-runner"))
                       (J.getText "path" "" identity)
                       (J.getText "sha256" "" identity))
                    [])
             }
        else ioReturn [];
      S.foldM
        (\saved row ->
           do {
             let {
               name = J.getText "name" "" row
             };
             O.require (publicationName name && validDigest (J.get "sha256" row))
               "invalid publication file";
             case S.find (\old -> eqString (J.getText "name" "" old) name) saved of {
               Nothing -> ioReturn (S.append saved ((:) row []));
               Just old ->
                 do {
                   O.require (J.equal (J.get "sha256" old) (J.get "sha256" row))
                     ("conflicting publication files: " ++ name);
                   ioReturn saved
                 }
             }
           })
        []
        (S.append binaries helper)
    };
  publicationMove :: String -> String -> IO Int;
  publicationMove source destination =
    O.exec "" ((:) "/bin/mv" ((:) "-f" ((:) source ((:) destination [])))) "" "" "" 1800;
  publicationRemove :: String -> IO Int;
  publicationRemove path = O.exec "" ((:) "/bin/rm" ((:) "-rf" ((:) path []))) "" "" "" 1800;
  publicationDigest :: String -> IO String;
  publicationDigest path =
    do {
      present <- fileExists path;
      if present then fileDigest path else ioReturn ""
    };
  preparePublications :: String -> [] J.Json -> IO String;
  -- No published destination has changed when this recovery journal is written.
  preparePublications buildDirectory = preparePublicationsAt (publicationRoot buildDirectory) (buildDirectory ++ "/bin");
  preparePublicationsAt base destinationDir files =
    do {
      O.mkdir base;
      transaction <- temporaryDirectory base (base ++ "/transaction.");
      O.mkdir (transaction ++ "/new");
      O.mkdir (transaction ++ "/old");
      O.mkdir (transaction ++ "/restore");
      let {
        names = S.map (J.getText "name" "") files
      };
      O.require
        ((S.length names == S.length (S.nubBy eqString names)) && S.all publicationName names)
        "duplicate or invalid publication filename";
      entries <-
        S.mapM
          (\row ->
             do {
               let {
                 name = J.getText "name" "" row
               };
               let {
                 destination = (O.join destinationDir name)
               };
               let {
                 expected = J.getText "sha256" "" row
               };
               O.require (validDigest (J.str expected)) "invalid publication checksum";
               isDirectory <- directoryExists destination;
               O.require (S.not isDirectory)
                 ("publication destination is a directory: " ++ destination);
               O.copy (J.getText "source" "" row) (transaction ++ ("/new/" ++ name));
               staged <- fileDigest (transaction ++ ("/new/" ++ name));
               O.require (eqString staged expected) ("publication source changed: " ++ name);
               old <- publicationDigest destination;
               if eqString old ""
               then ioReturn ()
               else do {
                      O.copy destination (transaction ++ ("/old/" ++ name));
                      backup <- fileDigest (transaction ++ ("/old/" ++ name));
                      O.require (eqString backup old)
                        ("published file changed while staging: " ++ name)
                    };
               ioReturn (J.set "old" (J.str old) (obj2 "name" (J.str name) "new" (J.str expected)))
             })
          files;
      J.write (transaction ++ "/journal.json")
        (obj2 "format" (J.num 1) "entries" (J.Array entries));
      writeFile (transaction ++ "/committed.new") "complete\n";
      ioReturn transaction
    };
  publicationEntries :: String -> IO ([] J.Json);
  publicationEntries transaction =
    do {
      journal <- J.read (transaction ++ "/journal.json");
      let {
        entries = J.values (J.get "entries" journal)
      };
      let {
        names = S.map (J.getText "name" "") entries
      };
      O.require
        (J.equal (J.get "format" journal) (J.num 1) &&
         ((S.length names == S.length (S.nubBy eqString names)) &&
          (S.all publicationName names &&
           S.all
             (\row ->
                (validDigest (J.get "new" row) &&
                 (eqString (J.getText "old" "" row) "" || validDigest (J.get "old" row))))
             entries)))
        "invalid publication recovery journal";
      ioReturn entries
    };
  rollbackPublications :: String -> String -> [] J.Json -> IO Bool;
  -- Validate all backups and destinations before restoring anything. A changed
  -- unrelated file is never overwritten by recovery; keep the journal instead.
  rollbackPublications buildDirectory = rollbackPublicationsAt (buildDirectory ++ "/bin");
  rollbackPublicationsAt destinationDir transaction entries =
    do {
      checks <-
        S.mapM
          (\row ->
             do {
               let {
                 name = J.getText "name" "" row
               };
               let {
                 old = J.getText "old" "" row
               };
               let {
                 destination = (O.join destinationDir name)
               };
               isDirectory <- directoryExists destination;
               current <-
                 if isDirectory then ioReturn "directory" else publicationDigest destination;
               backup <-
                 if eqString old ""
                 then ioReturn ""
                 else publicationDigest (transaction ++ ("/old/" ++ name));
               ioReturn
                 (eqString old backup &&
                  (eqString current "" ||
                   (eqString current old || eqString current (J.getText "new" "" row))))
             })
          entries;
      if S.not (S.and checks)
      then ioReturn False
      else do {
             restored <-
               S.mapM
                 (\row ->
                    do {
                      let {
                        name = J.getText "name" "" row
                      };
                      let {
                        old = J.getText "old" "" row
                      };
                      let {
                        destination = (O.join destinationDir name)
                      };
                      current <- publicationDigest destination;
                      if eqString current old
                      then ioReturn True
                      else if eqString old ""
                           then do {
                                  code <- publicationRemove destination;
                                  ioReturn (code == 0)
                                }
                           else do {
                                  let {
                                    staged = (transaction ++ ("/restore/" ++ name))
                                  };
                                  copied <-
                                    O.exec ""
                                      ((:) "/bin/cp"
                                         ((:) "-p"
                                            ((:) (transaction ++ ("/old/" ++ name))
                                               ((:) staged []))))
                                      ""
                                      ""
                                      ""
                                      1800;
                                  if (copied /= 0)
                                  then ioReturn False
                                  else do {
                                         code <- publicationMove staged destination;
                                         ioReturn (code == 0)
                                       }
                                }
                    })
                 (S.reverse entries);
             ioReturn (S.and restored)
           }
    };
  recoverPublication :: String -> String -> IO ();
  recoverPublication buildDirectory = recoverPublicationAt (buildDirectory ++ "/bin");
  recoverPublicationAt destinationDir transaction =
    do {
      committed <- fileExists (transaction ++ "/committed");
      journal <- fileExists (transaction ++ "/journal.json");
      if (committed || S.not journal)
      then O.remove transaction
      else do {
             entries <- publicationEntries transaction;
             restored <- rollbackPublicationsAt destinationDir transaction entries;
             O.require restored
               ("cannot restore interrupted publication; preserved backups in " ++ transaction);
             O.remove transaction
           }
    };
  recoverPublications :: String -> IO ();
  recoverPublications buildDirectory = recoverPublicationsAt (publicationRoot buildDirectory) (buildDirectory ++ "/bin");
  recoverPublicationsAt base destinationDir =
    do {
      present <- directoryExists base;
      if S.not present
      then ioReturn ()
      else do {
             names <- O.entries base;
             S.mapM_
               (\name ->
                  if O.starts "transaction." name
                  then recoverPublicationAt destinationDir (base ++ ("/" ++ name))
                  else ioReturn ())
               (S.sortBy compareString names)
           }
    };
  commitPublicationFiles :: String ->
                            String -> (String -> String -> IO Int) -> [] J.Json -> IO Bool;
  commitPublicationFiles buildDirectory = commitPublicationFilesAt (buildDirectory ++ "/bin");
  commitPublicationFilesAt :: String -> String -> (String -> String -> IO Int) -> [] J.Json -> IO Bool;
  commitPublicationFilesAt destinationDir transaction move entries =
    case entries of {
      [] ->
        do {
          code <- publicationMove (transaction ++ "/committed.new") (transaction ++ "/committed");
          ioReturn (code == 0)
        };
      (:) row rest ->
        do {
          let {
            name = J.getText "name" "" row
          };
          code <- move (transaction ++ ("/new/" ++ name)) (O.join destinationDir name);
          if (code /= 0)
          then ioReturn False
          else commitPublicationFilesAt destinationDir transaction move rest
        }
    };
  publishFilesUsing :: String -> (String -> String -> IO Int) -> [] J.Json -> IO Bool;
  -- Cleanup failure does not turn a completed commit into a failed command.
  -- A committed journal can safely be cleaned by the next locked command.
  publishFilesUsing buildDirectory = publishFilesAt (publicationRoot buildDirectory) (buildDirectory ++ "/bin");
  publishFilesAt :: String -> String -> (String -> String -> IO Int) -> [] J.Json -> IO Bool;
  publishFilesAt base destinationDir move files =
    if S.null files
    then ioReturn True
    else do {
           recoverPublicationsAt base destinationDir;
           transaction <- preparePublicationsAt base destinationDir files;
           entries <- publicationEntries transaction;
           success <- commitPublicationFilesAt destinationDir transaction move entries;
           if success
           then do {
                  ignored <- publicationRemove transaction;
                  ioReturn True
                }
           else do {
                  restored <- rollbackPublicationsAt destinationDir transaction entries;
                  O.require restored
                    ("publication failed and rollback is pending; preserved backups in " ++
                     transaction);
                  O.remove transaction;
                  ioReturn False
                }
         };
  verifyHashesUsing :: (String -> IO String) -> J.Json -> IO ();
  verifyHashesUsing digest values =
    S.mapM_
      (\entry ->
         do {
           actual <- digest (S.fst entry);
           O.require (eqString actual (J.text (S.snd entry)))
             ("input changed during build/test: " ++ S.fst entry)
         })
      (J.items values);
  verifyHashesWith :: Builder -> J.Json -> IO ();
  verifyHashesWith b = verifyHashesUsing (cachedFileDigest b);
  verifyHashes :: J.Json -> IO ();
  verifyHashes = verifyHashesUsing fileDigest;
  finish :: Builder -> IO ();
  -- Validate the whole set before replacing any published name. Command tests
  -- run after scheduling and may have changed an artifact or its closure.
  finish b =
    withFreshScheduleCache b
      (do {
         report <- validateInCurrentPass b;
         let {
           publications = J.values (J.getOr "pending-publications" (J.Array []) report)
         };
         S.mapM_
           (\row ->
              do {
                valid <- cachedValidActionResult b row;
                O.require valid
                  ("queued executable changed during build/test: " ++ J.getText "name" "" row);
                let {
                  files = J.get "files" row
                };
                O.require
                  (S.all (\name -> J.has name files)
                     ((:) (O.base (executable b "program")) (windowsFiles b)))
                  "queued executable is missing a publication file"
              })
           publications;
         files <- publicationFiles b report publications;
         published <- publishFilesUsing (directory b) publicationMove files;
         O.require published "publication failed; previous executables restored";
         completeWithReport b report
       });
  completeWithReport :: Builder -> J.Json -> IO ();
  completeWithReport b report =
    do {
      let {
        done = J.set "complete" (J.Boolean True) report
      };
      J.write (reportPath b) done;
      case reportSlot b of {
        Nothing -> ioReturn ();
        Just slot -> stToIO (writeSTArray slot 0 (ReportBuffer False Nothing))
      }
    };
  complete :: Builder -> IO ();
  complete b =
    do {
      report <- readReport b;
      completeWithReport b report
    };
  verifyDepBindingsWith :: Builder -> J.Json -> IO ();
  verifyDepBindingsWith b entry =
    case entry of {
      J.Object _ ->
        case J.get "bindings" entry of {
          J.Array rows ->
            do {
              O.require (S.not (S.null rows)) "empty runtime header dependency binding record";
              S.mapM_
                (\row ->
                   case row of {
                     J.Array [J.String origPath, J.String expectedReal, J.String expectedSha] ->
                       do {
                         present <- fileExists origPath;
                         O.require present ("runtime header dependency missing: " ++ origPath);
                         actualReal <- canonicalPath origPath;
                         O.require (eqString actualReal expectedReal)
                           ("runtime header dependency target changed: " ++ origPath);
                         actualSha <- cachedFileDigest b actualReal;
                         O.require (eqString actualSha expectedSha)
                           ("runtime header dependency changed: " ++ origPath)
                       };
                     _ -> O.fatal "invalid runtime header dependency binding row"
                   })
                rows
            };
          _ -> O.fatal "missing bindings array in runtime_header_bindings record"
        };
      _ -> O.fatal "invalid runtime_header_bindings record"
    };
  verifyInputs :: Builder -> IO ();
  verifyInputs b = validate b;
  validate :: Builder -> IO ();
  validate b =
    withFreshScheduleCache b
      (do {
         _ <- validateInCurrentPass b;
         ioReturn ()
       });
  validateInCurrentPass :: Builder -> IO J.Json;
  validateInCurrentPass b =
    do {
      flushReport b;
      verifyPgo (J.getObject "native-pgo" (config b));
      snapshot <- M.snapshot (graph b);
      O.require (J.equal snapshot (initial b))
        "package sources or manifests changed during build/test";
      S.mapM_
        (\key ->
           do {
             let {
               identity = J.get key (tools b)
             };
             actual <- cachedFileDigest b (J.getText "path" "" identity);
             O.require (eqString actual (J.getText "sha256" "" identity))
               (key ++ " changed during build/test")
           })
        (O.words "compiler clang pkg-config manager");
      verifyHashesWith b (J.get "runtime" (tools b));
      verifyHashesWith b (J.get "libraries" (J.get "gmp" (tools b)));
      verifyHashesWith b (J.get "headers" (J.get "gmp" (tools b)));
      if J.has "windows" (tools b)
      then do {
             verifyHashesWith b (J.get "dlls" (J.get "windows" (tools b)));
             let {
               helper = J.get "helper" (J.get "windows" (tools b))
             };
             actual <- cachedFileDigest b (J.getText "path" "" helper);
             O.require (eqString actual (J.getText "sha256" "" helper))
               "Windows host helper changed during build/test"
           }
      else ioReturn ();
      report <- readReport b;
      S.mapM_ (\row -> if J.has "native_report" row then do {
        saved <- cachedReadJson b (J.getText "native_report" "" row);
        cachedVerifyNativeLink b (J.values (J.get "objects" saved))
      } else ioReturn ()) (J.values (J.getOr "codegen" (J.Array []) report));
      S.mapM_
        (\value ->
           do {
             verifyHashesWith b (J.get "libraries" value);
             verifyHashesWith b (J.get "headers" value)
           })
        (J.values (J.getOr "native_inputs" (J.Array []) report));
      S.mapM_ (verifyDepBindingsWith b) (J.values (J.getOr "runtime_header_bindings" (J.Array []) report));
      S.mapM_
        (\row ->
           do {
             let {
               helper = J.get "helper" row
             };
             actual <- cachedFileDigest b (J.getText "path" "" helper);
             O.require (eqString actual (J.getText "sha256" "" helper))
               "build runner changed during build/test"
           })
        (J.values (J.getOr "scheduler" (J.Array []) report));
      S.mapM_ (validateWorkerResultsWith b) (J.values (J.getOr "scheduler" (J.Array []) report));
      ioReturn report
    }
}
