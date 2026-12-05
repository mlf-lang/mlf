-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module MLF.CrateNativeCommand
  (Plan, programRequest, libraryRequest, emitLibrary, emitLibraryUsing, emitFile, emitFileUsing, emitRetained, emitRetainedUsing, nativeContract, nativeContractHeader,
   Program, programChunks, programObjects, programDecisions, emitDependencies) where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as SourceMap;
  import qualified Bootstrap.Set as Set;
  import qualified Bootstrap.ArtifactStorage as Storage;
  import qualified Bootstrap.Bitstream as W;
  import qualified Bootstrap.CrateArtifact as Artifact;
  import qualified Bootstrap.OpenFragment as Open;
  import qualified Bootstrap.CrateCodegen as CrateCodegen;
  import qualified Bootstrap.NativeCrate as NativeCrate;
  import qualified Bootstrap.LLVM as LLVM;
  import qualified Bootstrap.X.Pretty as Pretty;
  import qualified Package.DependencyMode as DependencyMode;
  import qualified Package.NativeArtifact as NativeArtifact;
  import qualified Package.Json as J;

  fatal message = ioBind (putErr (message ++ "\n")) (\_ -> exitWith 1);
  requireResult :: forall a. Either String a -> IO a;
  requireResult result = case result of { Left message -> fatal message; Right value -> ioReturn value };
  data Plan = Plan String String String J.Json;
  readRequest kind path = do {
    value <- ioBind (NativeArtifact.readJson path) requireResult;
    requireResult (do {
      format <- NativeArtifact.pinText "format" value;
      actual <- NativeArtifact.pinText "kind" value;
      L.ensure (eqString format "mlf-native-request-v1" && eqString actual kind) "invalid native emission request";
      Right value
    })
  };
  programRequest path = do {
    request <- readRequest "program" path;
    requireResult (do {
      dependencies <- NativeArtifact.pinText "dependencies" request;
      digest <- NativeArtifact.pinHash request;
      target <- NativeArtifact.pinText "target" request;
      report <- NativeArtifact.pinText "report" request;
      Right ((,) (Plan dependencies digest target (J.getObject "checked_unfoldings" request)) report)
    })
  };
  libraryRequest path = do {
    request <- readRequest "library" path;
    requireResult (do {
      identity <- NativeArtifact.pinText "identity" request;
      contract <- NativeArtifact.pinText "contract" request;
      Right ((,,) identity contract (J.getObject "checked_closure" request))
    })
  };
  nativeContractHeader owner identity = J.object [
    (,) "format" (J.str NativeArtifact.crateFormat), (,) "export_abi" (J.str NativeCrate.nativeABI),
    (,) "runtime_abi" (J.str LLVM.runtimeAbi), (,) "crate_id" (J.str owner), (,) "identity" (J.str identity)];
  nativeContract contract = let {
    binding slot ((,) key ty) = J.object [
      (,) "slot" (J.num slot), (,) "key" (J.str key), (,) "type" (J.str (Pretty.prettyType ty))];
    bindings rows = J.array (L.mapIndexed binding rows);
    tag ((,) name ((,) index arity)) = J.object [
      (,) "name" (J.str name), (,) "tag" (J.num index), (,) "arity" (J.num arity)];
    header = nativeContractHeader (NativeCrate.contractCrate contract) (NativeCrate.contractIdentity contract)
  } in J.set "status" (J.str "eligible")
    (J.set "constructor_tags" (J.array (L.map tag (NativeCrate.contractTags contract)))
      (J.set "imports" (bindings (NativeCrate.contractImports contract))
        (J.set "exports" (bindings (NativeCrate.contractExports contract)) header)));
  -- A package build already pins these exact implementation bytes in its
  -- native cache key. Old requests keep their header-only behavior.
  maxNonTailUnfoldingBytes :: Int;
  maxNonTailUnfoldingBytes = 524288;
  maxNonTailSymbolBytes :: Int;
  maxNonTailSymbolBytes = 8192;
  readU32LE :: ByteArray -> Int -> IO Int;
  readU32LE bytes offset = do {
    b0 <- readByteArray bytes offset;
    b1 <- readByteArray bytes (offset + 1);
    b2 <- readByteArray bytes (offset + 2);
    b3 <- readByteArray bytes (offset + 3);
    ioReturn (b0 + shiftLInt b1 8 + shiftLInt b2 16 + shiftLInt b3 24)
  };
  readVarint :: ByteArray -> Int -> Int -> Int -> Int -> IO (Maybe ((,) Int Int));
  readVarint bytes pos end shift acc =
    if pos >= end || shift > 28 then ioReturn Nothing else do {
      byte <- readByteArray bytes pos;
      let { next = orInt acc (shiftLInt (andInt byte 127) shift) };
      if andInt byte 128 == 0
      then ioReturn (Just ((,) next (pos + 1)))
      else readVarint bytes (pos + 1) end (shift + 7) next
    };
  -- Pre-decode bound on binary symbol lengths: OpenFragment's canonical stamp
  -- escapes each string literal via Pretty.escapeFrom, so a single large
  -- unused string literal would dominate consumer compile time even when
  -- total .mlfco bytes are small.
  symbolsWithinLimit :: Int -> ByteArray -> Int -> IO Bool;
  symbolsWithinLimit limit bytes size =
    if size < 80 then ioReturn True else do {
      isBin <- W.hasMagic bytes;
      if L.not isBin then ioReturn True else do {
        symbolCount <- readU32LE bytes 28;
        symbolOffset <- readU32LE bytes 32;
        symbolLength <- readU32LE bytes 36;
        let { symbolEnd = symbolOffset + symbolLength };
        if symbolOffset /= 80 || symbolLength < 0 || symbolEnd > size then ioReturn True else let {
          scan remaining pos =
            if remaining <= 0 || pos >= symbolEnd then ioReturn True else do {
              step <- readVarint bytes pos symbolEnd 0 0;
              case step of {
                Nothing -> ioReturn True;
                Just ((,) len afterLen) ->
                  if len > limit then ioReturn False
                  else if len < 0 || afterLen + len > symbolEnd then ioReturn True
                  else scan (remaining - 1) (afterLen + len)
              }
            }
        } in scan symbolCount symbolOffset
      }
    };
  loadUnfoldings admitPrelude proof retained rows root = let {
    wanted = NativeCrate.unfoldingRequests root;
    tailWanted = NativeCrate.tailUnfoldingRequests root;
    headers = L.map L.snd rows;
    owner = Artifact.crateId (Artifact.objectInterface root);
    hasAny keys iface = L.any (\b -> Set.member compareString (L.fst b) keys) (Artifact.crateBindings iface);
    collectSource iface source known = case source of {
      Artifact.UnfoldingObject object -> NativeCrate.collectUnfoldings wanted object known;
      Artifact.UnfoldingOpen _ pkg -> NativeCrate.collectUnfoldingsFrom wanted iface
        (L.map (\f -> (,) (Open.unfoldingFragmentParameters f) (Open.unfoldingFragmentBody f))
          (Open.unfoldingPackageFragments pkg))
        known
    };
    load ((,) known cache) row@((,) metadata iface) = let {
      path = Artifact.objectPath metadata;
      isBuiltin = eqString (Artifact.crateId iface) Artifact.builtinCrateIdentity;
      pinned = J.has path proof;
      needsTail = hasAny tailWanted iface;
      needsAny = hasAny wanted iface
    } in
      if eqString owner (Artifact.crateId iface) || Set.null wanted ||
        (L.not isBuiltin && (L.not pinned || L.not needsAny))
      then ioReturn ((,) known cache) else if pinned then do {
        digest <- requireResult (NativeArtifact.pinText path proof);
        raw <- Storage.readRaw path;
        bytes <- requireResult raw;
        actual <- byteArrayDigest bytes;
        _ <- requireResult (L.ensure (eqString actual digest) ("checked object SHA-256 mismatch: " ++ path));
        allow <- if needsTail || isBuiltin then ioReturn True else do {
          size <- lengthByteArray bytes;
          if size > maxNonTailUnfoldingBytes then ioReturn False
          else symbolsWithinLimit maxNonTailSymbolBytes bytes size
        };
        if L.not allow then ioReturn ((,) known cache) else do {
          admittedBuiltin <- if isBuiltin then admitPrelude metadata iface bytes else ioReturn Nothing;
          case admittedBuiltin of {
            Just object -> let { next = NativeCrate.collectUnfoldings wanted object known } in
              seq (SourceMap.size next) (ioReturn ((,) next cache));
            Nothing -> do {
              (,) source nextCache <- ioBind (Artifact.decodeOpenUnfoldingCached wanted cache bytes iface) requireResult;
              let { next = collectSource iface source known };
              seq (SourceMap.size next) (ioReturn ((,) next nextCache))
            }
          }
        }
      } else do {
        -- Unpinned builtin in emitPinned (IR-linked or unused): optional for
        -- unfolding. An absent unused builtin must not fail before dependency
        -- selection; if the checked root actually reaches builtin,
        -- emitDependenciesUsing still requires and authenticates it.
        raw <- Storage.readRaw path;
        admittedBuiltin <- case raw of {
          Right bytes -> admitPrelude metadata iface bytes;
          Left _ -> ioReturn Nothing
        };
        case admittedBuiltin of {
          Just object -> let { next = NativeCrate.collectUnfoldings wanted object known } in
            seq (SourceMap.size next) (ioReturn ((,) next cache));
          Nothing -> do {
            loaded <- Artifact.readClosureObject Nothing retained headers row;
            case loaded of {
              Left _ -> ioReturn ((,) known cache);
              Right object -> let { next = NativeCrate.collectUnfoldings wanted object known } in
                seq (SourceMap.size next) (ioReturn ((,) next cache))
            }
          }
        }
      }
  } in case proof of {
    J.Object [] -> ioReturn SourceMap.empty;
    J.Object _ -> do {
      initialCache <- requireResult (Artifact.prepareUnfoldingCache headers);
      ioBind (L.foldM load ((,) SourceMap.empty initialCache) rows) (\pair -> ioReturn (L.fst pair))
    };
    _ -> fatal "invalid checked unfolding pins"
  };
  noPreludeAdmission _ _ _ = ioReturn Nothing;
  emitLibrary = emitLibraryUsing noPreludeAdmission;
  emitLibraryUsing admitPrelude file identity report proof = do {
    if CrateCodegen.validDigest identity then ioReturn () else fatal "invalid native crate identity";
    (,) rows root <- ioBind (CrateCodegen.loadNativeFile file) requireResult;
    let { owner = Artifact.crateId (Artifact.objectInterface root) };
    templates <- loadUnfoldings admitPrelude proof SourceMap.empty rows root;
    result <- requireResult (NativeCrate.emitLibraryWithUnfoldings templates identity (L.map L.snd rows) root);
    case result of {
      Left reason -> do {
        J.write report (J.set "status" (J.str "unsupported")
          (J.set "reason" (J.str reason) (nativeContractHeader owner identity)));
        ioReturn []
      };
      Right ((,) chunks contract) -> do {
        J.write report (nativeContract contract);
        ioReturn chunks
      }
    }
  };
  data Program = Program ([] String) ([] J.Json) ([] DependencyMode.Decision);
  programChunks (Program chunks _ _) = chunks;
  programObjects (Program _ objects _) = objects;
  programDecisions (Program _ _ rows) = rows;
  decision :: (,,) String String String -> DependencyMode.Decision;
  decision ((,,) crate mode reason) = DependencyMode.Decision crate
    (case mode of { "native" -> DependencyMode.Native; "unused" -> DependencyMode.Unused; _ -> DependencyMode.CheckedIR }) reason;
  saveProgram report (Program chunks objects choices) = do {
    let { selected = L.mapMaybe (\row -> case row of {
            DependencyMode.Decision crate DependencyMode.Native _ -> Just crate; _ -> Nothing }) choices;
          modes = J.object [(,) "format" (J.str NativeArtifact.reportFormat), (,) "selected" (J.stringArray selected),
            (,) "dependency_modes" (J.array (L.map DependencyMode.json choices))] };
    J.write report (J.set "objects" (J.array objects) modes);
    ioReturn chunks
  };
  emitFile = emitFileUsing noPreludeAdmission;
  emitFileUsing admitPrelude plan report file = do {
    (,) rows root <- ioBind (CrateCodegen.loadNativeFile file) requireResult;
    emitPinned admitPrelude plan report SourceMap.empty rows root
  };
  emitRetained = emitRetainedUsing noPreludeAdmission;
  emitRetainedUsing admitPrelude plan report prefix retained interfaces root = do {
    metadata <- canonicalPath (prefix ++ ".mlfci");
    let { iface = Artifact.objectInterface root };
    emitPinned admitPrelude plan report retained (L.snoc interfaces ((,) metadata iface)) root
  };
  -- Checking a root initially needs only its own checked object. The linker
  -- identifies reachable implementors from declaration references and native
  -- factory arguments, and requests checked bodies only when it needs them.
  emitPinned admitPrelude (Plan path digest target proof) report retained rows initial = do {
    pins <- ioBind (NativeArtifact.readPinnedPlan path digest target rows) requireResult;
    templates <- loadUnfoldings admitPrelude proof retained rows initial;
    let { byCrate = SourceMap.fromList compareString (L.map (\pin -> (,) (NativeArtifact.pinnedCrate pin) pin) pins);
          findPin crate = SourceMap.lookup compareString crate byCrate;
          headers = L.map L.snd rows;
          locations = SourceMap.fromList compareString (L.map (\row -> (,) (Artifact.crateId (L.snd row)) row) rows);
          load ((,) crate why) = case SourceMap.lookup compareString crate locations of {
            Nothing -> ioReturn (Left ("unknown implementation: " ++ crate));
            Just row -> do {
              result <- case findPin crate of {
                Nothing -> Artifact.readClosureObject Nothing retained headers row;
                Just pin -> case NativeArtifact.pinnedChecked pin of {
                  Nothing -> ioReturn (Left "no checked fallback is pinned");
                  Just ((,) file expected) -> Artifact.readPinnedObjectWithInterfaces headers file expected (L.snd row)
                }
              };
              ioReturn (L.mapLeft (\message -> crate ++ ": " ++ why ++ "; " ++ message) result)
            }
          }
    };
    result <- ioBind (emitDependenciesUsing templates pins headers load initial) requireResult;
    saveProgram report result
  };
  -- Disk package plans and installed compiler registries differ only in how
  -- they authenticate providers and obtain a requested checked body. Selection,
  -- mixed linking, fallback and final object revalidation are shared here.
  emitDependencies :: [] NativeArtifact.Pinned -> [] Artifact.CrateInterface ->
    ((,) String String -> IO (Either String Artifact.CrateObject)) -> Artifact.CrateObject ->
    IO (Either String Program);
  emitDependencies = emitDependenciesUsing SourceMap.empty;
  emitDependenciesUsing templates pins headers load initial = let {
          root = Artifact.crateId (Artifact.objectInterface initial);
          byCrate = SourceMap.fromList compareString (L.map (\pin -> (,) (NativeArtifact.pinnedCrate pin) pin) pins);
          findPin crate = SourceMap.lookup compareString crate byCrate;
          request pin = let { contract = NativeArtifact.pinnedContract pin;
                              keys = L.either (\_ -> []) (\saved -> L.map (J.getText "key" "")
                                (J.values (J.get "imports" saved))) contract } in
            (,,) (NativeArtifact.pinnedCrate pin) (NativeArtifact.pinnedIdentity pin) keys;
          requests = L.map request pins;
          verify expected = case findPin (NativeCrate.contractCrate expected) of {
            Nothing -> Left "missing native provider pin";
            Just pin -> do {
              contract <- NativeArtifact.pinnedContract pin;
              L.ensure (J.equal contract (nativeContract expected)) "native producer contract differs from checked interface layouts"
            }
          };
          -- A combined ABI failure may admit several fallback choices. Load
          -- one available body, then let reachability and compatibility settle
          -- again before requiring another native-only provider to fall back.
          available pending failure = case pending of {
            [] -> ioReturn (Left failure);
            (:) row rest -> do {
              result <- load row;
              case result of {
                Right body -> ioReturn (Right [(,) row body]);
                Left message -> available rest (if eqString failure "" then message else failure)
              }
            }
          };
          allBodies pending = case pending of {
            [] -> ioReturn (Right []);
            (:) row rest -> do {
              result <- load row;
              case result of {
                Left message -> ioReturn (Left message);
                Right body -> do {
                  later <- allBodies rest;
                  ioReturn (L.mapEither ((:) ((,) row body)) later)
                }
              }
            }
          };
          run bodies loadedCrates = do {
            case NativeCrate.emitProgramFromInterfaces templates verify requests headers bodies root of {
              Left message -> ioReturn (Left message);
              Right step -> case step of {
              Right ((,) chunks decisions) -> do {
                let { used = L.mapMaybe (\((,,) crate mode _) -> if eqString mode "native" then findPin crate else Nothing) decisions };
                files <- L.mapM selectedObject used;
                ioReturn (L.mapEither (\objects -> Program chunks objects (L.map decision decisions))
                  (L.traverseEither (\value -> value) files))
              };
              Left [] -> ioReturn (Left "native dependency resolution made no progress");
              Left wanted -> do {
                let { fresh = L.filter (\row -> L.not (SourceMap.member compareString (L.fst row) loadedCrates)) wanted;
                      ordinary = L.filter (L.compose L.isNothing (L.compose findPin L.fst)) fresh };
                if L.null fresh then ioReturn (Left ("native dependency fallback made no progress: " ++ L.fst (L.head wanted))) else do {
                  loaded <- if L.null ordinary then available fresh "" else allBodies ordinary;
                  case loaded of {
                    Left message -> ioReturn (Left message);
                    Right entries -> run (L.append (L.map L.snd entries) bodies)
                      (SourceMap.union compareString (SourceMap.fromList compareString (L.map L.fst entries)) loadedCrates)
                  }
                }
              }
            } }
          }
    } in run [initial] SourceMap.empty;
  selectedObject pin = do {
    let { crate = NativeArtifact.pinnedCrate pin; object = NativeArtifact.pinnedObject pin;
          path = L.fst object; digest = L.snd object };
    current <- NativeArtifact.digestFile path;
    ioReturn (do {
      actual <- current;
      L.ensure (eqString actual digest) (crate ++ ": native object changed during code generation");
      Right (J.object [(,) "dependency" (J.str crate), (,) "path" (J.str path), (,) "sha256" (J.str digest)])
    })
  }
}
