-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Package.RuntimeLibs where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.Std as S;
  import qualified Bootstrap.LLVM as LLVM;
  import qualified Bootstrap.ArtifactStorage as Storage;
  import qualified Bootstrap.Bitstream as Bytes;
  import qualified Package.OS as O;
  import qualified Package.Json as J;

  manifestFormat :: String;
  manifestFormat = "MLF-RUNTIME-LIBS-1";

  coreArchiveName :: String;
  coreArchiveName = "libmlf_runtime_core.a";

  sysArchiveName :: String;
  sysArchiveName = "libmlf_runtime_sys.a";

  manifestName :: String;
  manifestName = "runtime-libs.json";

  data VerifiedRuntimeLibs =
    VerifiedRuntimeLibs String String String String String J.Json J.Json J.Json;

  verifiedCorePath :: VerifiedRuntimeLibs -> String;
  verifiedCorePath (VerifiedRuntimeLibs corePath _ _ _ _ _ _ _) = corePath;

  verifiedSysPath :: VerifiedRuntimeLibs -> String;
  verifiedSysPath (VerifiedRuntimeLibs _ sysPath _ _ _ _ _ _) = sysPath;

  verifiedCoreSha :: VerifiedRuntimeLibs -> String;
  verifiedCoreSha (VerifiedRuntimeLibs _ _ coreSha _ _ _ _ _) = coreSha;

  verifiedSysSha :: VerifiedRuntimeLibs -> String;
  verifiedSysSha (VerifiedRuntimeLibs _ _ _ sysSha _ _ _ _) = sysSha;

  verifiedFingerprint :: VerifiedRuntimeLibs -> String;
  verifiedFingerprint (VerifiedRuntimeLibs _ _ _ _ fp _ _ _) = fp;

  verifiedHeaderDependencies :: VerifiedRuntimeLibs -> J.Json;
  verifiedHeaderDependencies (VerifiedRuntimeLibs _ _ _ _ _ headers _ _) = headers;

  verifiedHeaderBindings :: VerifiedRuntimeLibs -> J.Json;
  verifiedHeaderBindings (VerifiedRuntimeLibs _ _ _ _ _ _ bindings _) = bindings;

  verifiedManifest :: VerifiedRuntimeLibs -> J.Json;
  verifiedManifest (VerifiedRuntimeLibs _ _ _ _ _ _ _ manifest) = manifest;

  digestString :: String -> IO String;
  digestString text = ioBind (byteArrayFromString text) byteArrayDigest;

  validDigest :: String -> Bool;
  validDigest text =
    (stringLength text == 64) &&
    S.all
      (\i ->
         let {
           c = stringCodeAt text i
         } in
         (((c >= 48) && (c <= 57)) || ((c >= 97) && (c <= 102))))
      (S.range 0 63);

  lookupField :: String -> J.Json -> Maybe J.Json;
  lookupField key value =
    case value of {
      J.Object rows -> S.lookup eqString key rows;
      _ -> Nothing
    };

  lookupText :: String -> J.Json -> Maybe String;
  lookupText key value =
    case lookupField key value of {
      Just (J.String text) -> Just text;
      _ -> Nothing
    };

  lookupObject :: String -> J.Json -> Maybe ([] ((,) String J.Json));
  lookupObject key value =
    case lookupField key value of {
      Just (J.Object rows) -> Just rows;
      _ -> Nothing
    };

  pathExists :: String -> IO Bool;
  pathExists path =
    do {
      f <- fileExists path;
      d <- directoryExists path;
      ioReturn (f || d)
    };

  removeIfExists :: String -> IO ();
  removeIfExists path =
    do {
      present <- pathExists path;
      if present then O.remove path else ioReturn ()
    };

  withFileLock :: forall a. String -> IO a -> IO a;
  withFileLock lockPath action =
    do {
      lock <- acquireFileLock lockPath;
      result <-
        catchIOError action
          (\err ->
             do {
               releaseFileLock lock;
               ioError err
             });
      releaseFileLock lock;
      ioReturn result
    };

  pickFreshLogPair :: String -> Int -> IO ((,) String String);
  pickFreshLogPair prefix serial =
    do {
      O.require (serial < 10000) ("too many temporary mktemp log files under " ++ prefix);
      let {
        outFile = prefix ++ ("mktemp-" ++ (showInt serial ++ ".out"));
        errFile = prefix ++ ("mktemp-" ++ (showInt serial ++ ".err"))
      };
      outBusy <- pathExists outFile;
      errBusy <- pathExists errFile;
      if outBusy || errBusy
      then pickFreshLogPair prefix (serial + 1)
      else ioReturn ((,) outFile errFile)
    };

  -- Allocate a guaranteed-exclusive temporary directory via OS-atomic `mktemp -d`
  -- (mapped on Windows to `mlf-host mktemp -d` using CreateDirectoryW).
  -- Caller must serialize concurrent access to `prefix` via a lock or private dir.
  allocateExclusiveDirLocked :: String -> IO String;
  allocateExclusiveDirLocked prefix =
    do {
      (,) outFile errFile <- pickFreshLogPair prefix 0;
      let {
        cleanupLogs =
          do {
            removeIfExists outFile;
            removeIfExists errFile
          }
      };
      catchIOError
        (do {
           code <- O.exec "" ["mktemp", "-d", prefix ++ "XXXXXXXX"] "" outFile errFile 120;
           if code /= 0
           then do {
                  errText <- O.readOptional errFile;
                  cleanupLogs;
                  O.fatal ("exclusive temporary directory allocation failed: " ++ errText)
                }
           else do {
                  rawRead <- readFileStrictUtf8 outFile;
                  cleanupLogs;
                  rawOut <-
                    case rawRead of {
                      Left err -> O.fatal ("cannot read mktemp output: " ++ err);
                      Right txt -> ioReturn txt
                    };
                  let {
                    firstLine =
                      case O.lines rawOut of {
                        (:) line _ -> line;
                        [] -> ""
                      };
                    cleanLine =
                      if O.ends "\r" firstLine
                      then stringSlice firstLine 0 (stringLength firstLine - 1)
                      else firstLine;
                    path = O.normalize cleanLine
                  };
                  O.require
                    (eqString (O.parent path) (O.parent prefix) &&
                     O.starts (O.base prefix) (O.base path))
                    ("invalid temporary directory allocated: " ++ path);
                  ioReturn path
                }
         })
        (\err ->
           do {
             cleanupLogs;
             ioError err
           })
    };

  withExclusiveDirLocked :: forall a. String -> (String -> IO a) -> IO a;
  withExclusiveDirLocked prefix action =
    do {
      dir <- allocateExclusiveDirLocked prefix;
      result <-
        catchIOError (action dir)
          (\err ->
             do {
               removeIfExists dir;
               ioError err
             });
      removeIfExists dir;
      ioReturn result
    };

  allocateExclusiveDir :: String -> String -> IO String;
  allocateExclusiveDir lockPath prefix =
    withFileLock lockPath (allocateExclusiveDirLocked prefix);

  withExclusiveDir :: forall a. String -> String -> (String -> IO a) -> IO a;
  withExclusiveDir lockPath prefix action =
    do {
      dir <- allocateExclusiveDir lockPath prefix;
      result <-
        catchIOError (action dir)
          (\err ->
             do {
               removeIfExists dir;
               ioError err
             });
      removeIfExists dir;
      ioReturn result
    };

  readFileStrictUtf8 :: String -> IO (Either String String);
  readFileStrictUtf8 path =
    do {
      raw <- Storage.readRaw path;
      case raw of {
        Left err -> ioReturn (Left ("cannot read file " ++ (path ++ (": " ++ err))));
        Right bytes ->
          do {
            decoded <- Bytes.strictUtf8 Storage.maxBytes bytes;
            case decoded of {
              Left err -> ioReturn (Left ("invalid UTF-8 in " ++ (path ++ (": " ++ err))));
              Right text -> ioReturn (Right text)
            }
          }
      }
    };

  readFileStrictUtf8OrFatal :: String -> IO String;
  readFileStrictUtf8OrFatal path =
    do {
      res <- readFileStrictUtf8 path;
      case res of {
        Left err -> O.fatal err;
        Right text -> ioReturn text
      }
    };

  hasRelativeSearchPaths :: IO Bool;
  hasRelativeSearchPaths =
    do {
      windows <- O.isWindows;
      let { sep = if windows then 59 else 58 };
      values <- S.mapM getEnv (O.words "CPATH C_INCLUDE_PATH LIBRARY_PATH");
      let {
        nonEmpty = S.filter (\val -> S.not (eqString val "")) values;
        segments = S.concatMap (O.split sep) nonEmpty
      };
      ioReturn (S.any (\seg -> S.not (O.absolute seg)) segments)
    };

  requireWritableFileSlot :: String -> IO ();
  requireWritableFileSlot path =
    do {
      isDir <- directoryExists path;
      O.require (S.not isDir) ("runtime-libs publication slot is a directory: " ++ path)
    };

  archiveLinkArgs :: String -> String -> String -> [] String;
  archiveLinkArgs system coreArchive sysArchive =
    if eqString system "Darwin"
    then [coreArchive, sysArchive]
    else [coreArchive, sysArchive, coreArchive];

  standardUmbrellaSha256 :: String;
  standardUmbrellaSha256 = "f3ad64cfbd06e63189dbdbd8e6d62794a0d2ce097709460ad767bf7c653ef513";

  isStandardSplitEntry :: String -> IO Bool;
  isStandardSplitEntry runtimePath =
    do {
      present <- fileExists runtimePath;
      if S.not present
      then ioReturn False
      else do {
             resolved <- canonicalPath runtimePath;
             if S.not (eqString (O.base resolved) "mlf_runtime.c")
             then ioReturn False
             else do {
                    let {
                      runtimeDir = O.parent resolved
                    };
                    coreExists <- fileExists (O.join runtimeDir "mlf_runtime_core.c");
                    sysExists <- fileExists (O.join runtimeDir "mlf_runtime_sys.c");
                    supExists <- fileExists (O.join runtimeDir "mlf_process_supervisor.c");
                    if S.not (coreExists && (sysExists && supExists))
                    then ioReturn False
                    else do {
                           contentRes <- readFileStrictUtf8 resolved;
                           case contentRes of {
                             Left _ -> ioReturn False;
                             Right content ->
                               do {
                                 normalizedHash <- digestString (O.replace "\r\n" "\n" content);
                                 ioReturn (eqString normalizedHash standardUmbrellaSha256)
                               }
                           }
                         }
                  }
           }
    };

  hashFiles :: [] String -> IO J.Json;
  hashFiles paths =
    do {
      resolved <- S.mapM canonicalPath paths;
      let {
        unique = S.sortBy compareString (S.nubBy eqString resolved)
      };
      pairs <-
        S.mapM
          (\actual ->
             do {
               hash <- fileDigest actual;
               ioReturn ((,) actual (J.str hash))
             })
          unique;
      ioReturn (J.Object pairs)
    };

  -- Preserve exact depfile order of (raw original absolute path, OS-canonical real_path, sha256)
  -- without lexically collapsing `alias/..` segments before OS canonicalPath resolution.
  hashDepBindings :: [] String -> IO ((,) J.Json J.Json);
  hashDepBindings paths =
    do {
      let {
        ordered = S.nubBy eqString paths
      };
      rows <-
        S.mapM
          (\origPath ->
             do {
               realPath <- canonicalPath origPath;
               hash <- fileDigest realPath;
               ioReturn
                 ((,)
                    ((,) origPath (J.str hash))
                    (J.Array [J.str origPath, J.str realPath, J.str hash]))
             })
          ordered;
      ioReturn ((,) (J.Object (S.map S.fst rows)) (J.Array (S.map S.snd rows)))
    };

  runtimeSourceHashes :: String -> IO J.Json;
  runtimeSourceHashes runtimeDir =
    do {
      entries <- O.entries runtimeDir;
      let {
        selected =
          S.map (O.join runtimeDir)
            (S.filter (\n -> (O.ends ".c" n || O.ends ".h" n)) entries)
      };
      hashFiles selected
    };

  nativeEnvironment :: IO J.Json;
  nativeEnvironment =
    do {
      pairs <-
        S.mapM
          (\key ->
             do {
               value <- getEnv key;
               ioReturn ((,) key (J.str value))
             })
          (O.words "CPATH C_INCLUDE_PATH LIBRARY_PATH MACOSX_DEPLOYMENT_TARGET SDKROOT");
      ioReturn (J.Object pairs)
    };

  tryWhich :: String -> IO (Maybe String);
  tryWhich command =
    do {
      result <- O.catchAnyFatal (O.which command);
      case result of {
        Right path -> ioReturn (Just path);
        Left _ -> ioReturn Nothing
      }
    };

  resolveArchiver :: String -> IO ((,) String Bool);
  resolveArchiver clangPath =
    do {
      let {
        sibling = O.join (O.parent clangPath) "llvm-ar"
      };
      sibExe <- O.executable sibling;
      sibPresent <- fileExists sibExe;
      if sibPresent
      then do {
             resolved <- canonicalPath sibExe;
             ioReturn ((,) resolved True)
           }
      else do {
             foundLlvmAr <- tryWhich "llvm-ar";
             case foundLlvmAr of {
               Just path -> ioReturn ((,) path True);
               Nothing ->
                 do {
                   arPath <- O.which "ar";
                   ioReturn ((,) arPath False)
                 }
             }
           }
    };

  extractQuoted :: String -> String -> String;
  extractQuoted prefix line =
    if O.starts prefix line
    then let {
           rest = O.drop (stringLength prefix) line;
           parts = O.split 34 rest
         } in
         case parts of {
           (:) value _ -> value;
           [] -> ""
         }
    else "";

  findPrefixed :: String -> [] String -> String;
  findPrefixed prefix lines =
    case lines of {
      [] -> "";
      (:) line rest ->
        let {
          value = extractQuoted prefix line
        } in
        if eqString value "" then findPrefixed prefix rest else value
    };

  probeTarget :: String -> String -> IO ((,) String String);
  probeTarget scratchDir clangPath =
    do {
      let {
        emptyC = O.join scratchDir "target-probe.c";
        targetLL = O.join scratchDir "target-probe.ll";
        probeErr = O.join scratchDir "target-probe.err"
      };
      writeFile emptyC "typedef int mlf_target_probe;\n";
      code <-
        O.exec "" [clangPath, "-S", "-emit-llvm", "-x", "c", emptyC, "-o", targetLL]
          "" "" probeErr 120;
      O.require (code == 0) ("clang target probe failed; see " ++ probeErr);
      text <- readFileStrictUtf8OrFatal targetLL;
      let {
        rows = O.lines text;
        triple = findPrefixed "target triple = \"" rows;
        layout = findPrefixed "target datalayout = \"" rows
      };
      O.require (S.not (eqString triple "") && S.not (eqString layout ""))
        "clang target probe did not emit target triple and datalayout";
      ioReturn ((,) triple layout)
    };

  -- Parse a GCC/Clang Make dependency file (.d) into lexically normalized absolute paths.
  parseDepfileTokens :: String -> Int -> String -> [] String -> [] String;
  parseDepfileTokens text i current acc =
    if i >= stringLength text
    then S.reverse (if eqString current "" then acc else (:) current acc)
    else let {
           c = stringCodeAt text i
         } in
         if (c == 92) && ((i + 1) < stringLength text)
         then let {
                next = stringCodeAt text (i + 1)
              } in
              if next == 10
              then parseDepfileTokens text (i + 2) current acc
              else if next == 13
                   then let {
                          skip = if ((i + 2) < stringLength text) && (stringCodeAt text (i + 2) == 10) then 3 else 2
                        } in
                        parseDepfileTokens text (i + skip) current acc
                   else if next == 32
                        then parseDepfileTokens text (i + 2) (current ++ " ") acc
                        else parseDepfileTokens text (i + 1) (current ++ "\\") acc
         else if (c == 32) || ((c == 9) || ((c == 10) || (c == 13)))
              then parseDepfileTokens text (i + 1) ""
                     (if eqString current "" then acc else (:) current acc)
              else parseDepfileTokens text (i + 1) (current ++ O.char text i) acc;

  dropTargetPrefix :: String -> Int -> String;
  dropTargetPrefix text i =
    if i >= stringLength text
    then ""
    else if (stringCodeAt text i == 58) &&
            (((i + 1) >= stringLength text) ||
             let {
               next = stringCodeAt text (i + 1)
             } in
             ((next == 32) || ((next == 9) || ((next == 10) || (next == 13)))))
         then O.drop (i + 1) text
         else dropTargetPrefix text (i + 1);

  parseDepfile :: String -> String -> [] String;
  parseDepfile baseDir depText =
    let {
      rhs = dropTargetPrefix depText 0;
      tokens = parseDepfileTokens rhs 0 "" []
    } in
    S.nubBy eqString (S.map (O.join baseDir) tokens);

  compileFlags :: String -> [] String -> [] String;
  compileFlags system extraFlags =
    S.append
      (S.append ["-O2", "-std=c11"]
         (S.filter (\f -> (O.starts "-I" f || O.starts "-D" f)) extraFlags))
      (if eqString system "Windows" then ["-mno-incremental-linker-compatible"] else []);

  runCommand :: String -> [] String -> String -> String -> IO ();
  runCommand cwd argv outPath errPath =
    do {
      code <- O.exec cwd argv "" outPath errPath 600;
      O.require (code == 0) ("runtime archive command failed (" ++ (showInt code ++ ("): " ++ errPath)))
    };

  probeSplitDepBindings :: String -> String -> String -> [] String -> IO ((,) J.Json J.Json);
  probeSplitDepBindings workDir clangResolved runtimeDir cflags =
    do {
      let {
        includeFlag = "-I" ++ runtimeDir;
        commonFlags = S.append cflags [includeFlag];
        coreSource = O.join runtimeDir "mlf_runtime_core.c";
        sysSource = O.join runtimeDir "mlf_runtime_sys.c";
        supSource = O.join runtimeDir "mlf_process_supervisor.c";
        coreDep = O.join workDir "probe-core.d";
        sysDep = O.join workDir "probe-sys.d";
        supDep = O.join workDir "probe-sup.d";
        coreCmd =
          S.append [clangResolved]
            (S.append commonFlags ["-M", "-MT", "core.o", "-MF", coreDep, coreSource]);
        sysCmd =
          S.append [clangResolved]
            (S.append commonFlags
               ["-DMLF_RUNTIME_EXTERNAL_PROCESS_SUPERVISOR=1", "-M", "-MT", "sys.o", "-MF", sysDep, sysSource]);
        supCmd =
          S.append [clangResolved]
            (S.append commonFlags ["-M", "-MT", "sup.o", "-MF", supDep, supSource])
      };
      runCommand workDir coreCmd (O.join workDir "probe-core.out") (O.join workDir "probe-core.err");
      runCommand workDir sysCmd (O.join workDir "probe-sys.out") (O.join workDir "probe-sys.err");
      runCommand workDir supCmd (O.join workDir "probe-sup.out") (O.join workDir "probe-sup.err");
      coreDepText <- readFileStrictUtf8OrFatal coreDep;
      sysDepText <- readFileStrictUtf8OrFatal sysDep;
      supDepText <- readFileStrictUtf8OrFatal supDep;
      let {
        depPaths =
          S.nubBy eqString
            (S.append (parseDepfile workDir coreDepText)
               (S.append (parseDepfile workDir sysDepText) (parseDepfile workDir supDepText)))
      };
      hashDepBindings depPaths
    };

  probeSingleDepBindings :: String -> String -> String -> [] String -> IO J.Json;
  probeSingleDepBindings workDir clangResolved runtimeResolved options =
    do {
      let {
        depFile = O.join workDir "probe-single.d";
        cmd = S.append [clangResolved] (S.append options ["-M", "-MT", "runtime.o", "-MF", depFile, runtimeResolved])
      };
      runCommand workDir cmd (O.join workDir "probe-single.out") (O.join workDir "probe-single.err");
      depText <- readFileStrictUtf8OrFatal depFile;
      (,) _ bindings <- hashDepBindings (parseDepfile workDir depText);
      ioReturn bindings
    };

  depBindingsFromFile :: String -> String -> IO J.Json;
  depBindingsFromFile baseDir depFile =
    do {
      depText <- readFileStrictUtf8OrFatal depFile;
      (,) _ bindings <- hashDepBindings (parseDepfile baseDir depText);
      ioReturn bindings
    };

  computeInputs :: String ->
                   String ->
                   String ->
                   String ->
                   String ->
                   [] String ->
                   J.Json ->
                   J.Json ->
                   String ->
                   String ->
                   IO ((,,,) String J.Json J.Json String);
  computeInputs runtimeResolved clangPath archiverPath triple layout cflags gcIdentity gmpIdentity system machine =
    do {
      clangResolved <- canonicalPath clangPath;
      clangHash <- fileDigest clangResolved;
      archiverResolved <- canonicalPath archiverPath;
      archiverHash <- fileDigest archiverResolved;
      entryHash <- fileDigest runtimeResolved;
      sources <- runtimeSourceHashes (O.parent runtimeResolved);
      env <- nativeEnvironment;
      let {
        inputs =
          J.Object
            [ (,) "archiver" (J.Object [(,) "path" (J.str archiverResolved), (,) "sha256" (J.str archiverHash)]),
              (,) "cflags" (J.stringArray cflags),
              (,) "clang" (J.Object [(,) "path" (J.str clangResolved), (,) "sha256" (J.str clangHash)]),
              (,) "data_layout" (J.str layout),
              (,) "format" (J.str manifestFormat),
              (,) "gc" gcIdentity,
              (,) "gmp" gmpIdentity,
              (,) "machine" (J.str machine),
              (,) "native_environment" env,
              (,) "runtime_abi" (J.str LLVM.runtimeAbi),
              (,) "runtime_entry" (J.Object [(,) "path" (J.str runtimeResolved), (,) "sha256" (J.str entryHash)]),
              (,) "runtime_sources" sources,
              (,) "system" (J.str system),
              (,) "target_triple" (J.str triple)
            ]
      };
      fp <- digestString (J.render inputs);
      ioReturn ((,,,) fp inputs sources entryHash)
    };

  archiveFlags :: Bool -> String;
  archiveFlags isLlvmAr = if isLlvmAr then "rcsD" else "rcs";

  build :: String ->
           String ->
           String ->
           [] String ->
           J.Json ->
           J.Json ->
           String ->
           String ->
           IO J.Json;
  build outputDir clangPath runtimePath cflags gcIdentity gmpIdentity system machine =
    do {
      relSearch <- hasRelativeSearchPaths;
      O.require (S.not relSearch)
        "runtime-libs cannot build with relative CPATH, C_INCLUDE_PATH, or LIBRARY_PATH";
      outputIsFile <- fileExists outputDir;
      O.require (S.not outputIsFile) ("runtime-libs output path is a file: " ++ outputDir);
      stdEntry <- isStandardSplitEntry runtimePath;
      O.require stdEntry ("runtime-libs requires the standard split runtime/mlf_runtime.c entry: " ++ runtimePath);
      runtimeResolved <- canonicalPath runtimePath;
      clangResolved <- canonicalPath clangPath;
      (,) archiverPath isLlvmAr <- resolveArchiver clangResolved;
      O.mkdir outputDir;
      resolvedOut <- canonicalPath outputDir;
      let {
        coreArchive = O.join resolvedOut coreArchiveName;
        sysArchive = O.join resolvedOut sysArchiveName;
        manifestPath = O.join resolvedOut manifestName
      };
      requireWritableFileSlot coreArchive;
      requireWritableFileSlot sysArchive;
      requireWritableFileSlot manifestPath;
      withFileLock (resolvedOut ++ ".lock")
        (withExclusiveDirLocked (O.join resolvedOut ".mlf-runtime-libs-work-")
           (\work ->
              do {
                let {
                  runtimeDir = O.parent runtimeResolved;
                  coreSource = O.join runtimeDir "mlf_runtime_core.c";
                  sysSource = O.join runtimeDir "mlf_runtime_sys.c";
                  supSource = O.join runtimeDir "mlf_process_supervisor.c"
                };
                (,) triple layout <- probeTarget work clangResolved;
                (,,,) fp inputs sourcesBefore entryHashBefore <-
                  computeInputs runtimeResolved clangResolved archiverPath triple layout cflags
                    gcIdentity gmpIdentity system machine;
                (,) preHeaderDeps preHeaderBindings <-
                  probeSplitDepBindings work clangResolved runtimeDir cflags;
                let {
                  includeFlag = "-I" ++ runtimeDir;
                  commonFlags = S.append cflags [includeFlag];
                  coreObj = O.join work "mlf_runtime_core.o";
                  sysObj = O.join work "mlf_runtime_sys.o";
                  supObj = O.join work "mlf_process_supervisor.o";
                  coreDep = O.join work "core.d";
                  sysDep = O.join work "sys.d";
                  supDep = O.join work "supervisor.d";
                  coreCmd =
                    S.append [clangResolved]
                      (S.append commonFlags ["-MD", "-MT", "core.o", "-MF", coreDep, "-c", coreSource, "-o", coreObj]);
                  sysCmd =
                    S.append [clangResolved]
                      (S.append commonFlags
                         ["-DMLF_RUNTIME_EXTERNAL_PROCESS_SUPERVISOR=1", "-MD", "-MT", "sys.o", "-MF", sysDep, "-c", sysSource, "-o", sysObj]);
                  supCmd =
                    S.append [clangResolved]
                      (S.append commonFlags ["-MD", "-MT", "sup.o", "-MF", supDep, "-c", supSource, "-o", supObj]);
                  coreArchiveTmp = O.join work coreArchiveName;
                  sysArchiveTmp = O.join work sysArchiveName;
                  manifestTmp = O.join work manifestName;
                  arMode = archiveFlags isLlvmAr;
                  coreArCmd = [archiverPath, arMode, coreArchiveTmp, coreObj];
                  sysArCmd = [archiverPath, arMode, sysArchiveTmp, sysObj, supObj]
                };
                runCommand work coreCmd (O.join work "core.out") (O.join work "core.err");
                runCommand work sysCmd (O.join work "sys.out") (O.join work "sys.err");
                runCommand work supCmd (O.join work "sup.out") (O.join work "sup.err");
                runCommand work coreArCmd (O.join work "core-ar.out") (O.join work "core-ar.err");
                runCommand work sysArCmd (O.join work "sys-ar.out") (O.join work "sys-ar.err");
                coreDepText <- readFileStrictUtf8OrFatal coreDep;
                sysDepText <- readFileStrictUtf8OrFatal sysDep;
                supDepText <- readFileStrictUtf8OrFatal supDep;
                let {
                  depPaths =
                    S.nubBy eqString
                      (S.append (parseDepfile work coreDepText)
                         (S.append (parseDepfile work sysDepText) (parseDepfile work supDepText)))
                };
                (,) postHeaderDeps postHeaderBindings <- hashDepBindings depPaths;
                sourcesAfter <- runtimeSourceHashes runtimeDir;
                entryHashAfter <- fileDigest runtimeResolved;
                O.require
                  (eqString entryHashBefore entryHashAfter &&
                   (J.equal sourcesBefore sourcesAfter &&
                    (J.equal preHeaderDeps postHeaderDeps &&
                     J.equal preHeaderBindings postHeaderBindings)))
                  "runtime sources or header dependencies changed during runtime-libs build";
                coreHash <- fileDigest coreArchiveTmp;
                sysHash <- fileDigest sysArchiveTmp;
                let {
                  manifest =
                    J.Object
                      [ (,) "core"
                          (J.Object
                             [ (,) "archive_command" (J.stringArray [archiverPath, arMode, coreArchive, coreObj]),
                               (,) "compile_command" (J.stringArray coreCmd),
                               (,) "path" (J.str coreArchive),
                               (,) "sha256" (J.str coreHash)
                             ]),
                        (,) "format" (J.str manifestFormat),
                        (,) "header_dependencies" postHeaderDeps,
                        (,) "header_dependency_bindings" postHeaderBindings,
                        (,) "input_fingerprint" (J.str fp),
                        (,) "inputs" inputs,
                        (,) "runtime_abi" (J.str LLVM.runtimeAbi),
                        (,) "sys"
                          (J.Object
                             [ (,) "archive_command" (J.stringArray [archiverPath, arMode, sysArchive, sysObj, supObj]),
                               (,) "compile_commands" (J.Array [J.stringArray sysCmd, J.stringArray supCmd]),
                               (,) "path" (J.str sysArchive),
                               (,) "sha256" (J.str sysHash)
                             ])
                      ]
                };
                writeFile manifestTmp (J.render manifest ++ "\n");
                requireWritableFileSlot coreArchive;
                requireWritableFileSlot sysArchive;
                requireWritableFileSlot manifestPath;
                O.move coreArchiveTmp coreArchive;
                O.move sysArchiveTmp sysArchive;
                publishedCoreHash <- fileDigest coreArchive;
                publishedSysHash <- fileDigest sysArchive;
                O.require (eqString publishedCoreHash coreHash && eqString publishedSysHash sysHash)
                  "runtime archive changed during publication";
                O.move manifestTmp manifestPath;
                ioReturn manifest
              }))
    };

  validHeaderEntries :: [] ((,) String J.Json) -> Bool;
  validHeaderEntries entries =
    case entries of {
      [] -> True;
      (:) ((,) _ expectedJson) rest ->
        case expectedJson of {
          J.String expected -> validDigest expected && validHeaderEntries rest;
          _ -> False
        }
    };

  validHeaderBindingEntries :: [] J.Json -> Bool;
  validHeaderBindingEntries entries =
    case entries of {
      [] -> True;
      (:) entry rest ->
        case entry of {
          J.Array [J.String origPath, J.String realPath, J.String sha] ->
            S.not (eqString origPath "") &&
            (S.not (eqString realPath "") && (validDigest sha && validHeaderBindingEntries rest));
          _ -> False
        }
    };

  data ParsedManifest =
    ParsedManifest String J.Json J.Json J.Json String String;

  parseManifestFields :: J.Json -> Either String ParsedManifest;
  parseManifestFields manifest =
    case lookupText "format" manifest of {
      Just fmt ->
        if S.not (eqString fmt manifestFormat)
        then Left "runtime-libs.json format mismatch"
        else case lookupText "runtime_abi" manifest of {
               Just abi ->
                 if S.not (eqString abi LLVM.runtimeAbi)
                 then Left "runtime-libs.json runtime_abi mismatch"
                 else case lookupText "input_fingerprint" manifest of {
                        Just recordedFp ->
                          if S.not (validDigest recordedFp)
                          then Left "runtime-libs.json invalid input_fingerprint"
                          else case lookupField "inputs" manifest of {
                                 Just recordedInputs@(J.Object _) ->
                                   case lookupObject "header_dependencies" manifest of {
                                     Just headerRows ->
                                       if S.null headerRows || S.not (validHeaderEntries headerRows)
                                       then Left "runtime-libs.json invalid header_dependencies"
                                       else case lookupField "header_dependency_bindings" manifest of {
                                              Just (J.Array bindingRows) ->
                                                if S.null bindingRows || S.not (validHeaderBindingEntries bindingRows)
                                                then Left "runtime-libs.json invalid header_dependency_bindings"
                                                else case lookupField "core" manifest of {
                                                       Just coreEntry ->
                                                         case lookupField "sys" manifest of {
                                                           Just sysEntry ->
                                                             case lookupText "sha256" coreEntry of {
                                                               Just wantCoreSha ->
                                                                 if S.not (validDigest wantCoreSha)
                                                                 then Left "libmlf_runtime_core.a invalid sha256"
                                                                 else case lookupText "sha256" sysEntry of {
                                                                        Just wantSysSha ->
                                                                          if S.not (validDigest wantSysSha)
                                                                          then Left "libmlf_runtime_sys.a invalid sha256"
                                                                          else Right
                                                                                 (ParsedManifest recordedFp recordedInputs
                                                                                    (J.Object headerRows) (J.Array bindingRows)
                                                                                    wantCoreSha wantSysSha);
                                                                        Nothing -> Left "runtime-libs.json sys.sha256 missing or invalid"
                                                                      };
                                                               Nothing -> Left "runtime-libs.json core.sha256 missing or invalid"
                                                             };
                                                           Nothing -> Left "runtime-libs.json sys entry missing"
                                                         };
                                                       Nothing -> Left "runtime-libs.json core entry missing"
                                                     };
                                              _ -> Left "runtime-libs.json header_dependency_bindings missing or invalid"
                                            };
                                     Nothing -> Left "runtime-libs.json header_dependencies missing or invalid"
                                   };
                                 _ -> Left "runtime-libs.json inputs missing or invalid"
                               };
                        Nothing -> Left "runtime-libs.json input_fingerprint missing or invalid"
                      };
               Nothing -> Left "runtime-libs.json runtime_abi missing or invalid"
             };
      Nothing -> Left "runtime-libs.json format missing or invalid"
    };

  verify :: String ->
            String ->
            String ->
            String ->
            [] String ->
            J.Json ->
            J.Json ->
            String ->
            String ->
            IO (Either String VerifiedRuntimeLibs);
  verify dir scratchDir clangPath runtimePath cflags gcIdentity gmpIdentity system machine =
    do {
      caught <-
        O.catchAnyFatal
          (do {
             relSearch <- hasRelativeSearchPaths;
             if relSearch
             then ioReturn (Left "relative CPATH/C_INCLUDE_PATH/LIBRARY_PATH disables precompiled runtime archives")
             else do {
             stdEntry <- isStandardSplitEntry runtimePath;
             if S.not stdEntry
             then ioReturn (Left "non-standard runtime entry; precompiled split archives disabled")
             else do {
                    dirPresent <- directoryExists dir;
                    if S.not dirPresent
                    then ioReturn (Left ("runtime libs directory missing: " ++ dir))
                    else do {
                           resolvedDir <- canonicalPath dir;
                           let {
                             manifestPath = O.join resolvedDir manifestName;
                             corePath = O.join resolvedDir coreArchiveName;
                             sysPath = O.join resolvedDir sysArchiveName
                           };
                           mExists <- fileExists manifestPath;
                           cExists <- fileExists corePath;
                           sExists <- fileExists sysPath;
                           if S.not (mExists && (cExists && sExists))
                           then ioReturn (Left "runtime libs manifest or archive missing")
                           else do {
                                  manifestRead <- readFileStrictUtf8 manifestPath;
                                  case manifestRead of {
                                    Left readErr -> ioReturn (Left readErr);
                                    Right rawText ->
                                      case J.parse rawText of {
                                        Left err -> ioReturn (Left ("invalid runtime-libs.json: " ++ err));
                                        Right manifest ->
                                          case parseManifestFields manifest of {
                                            Left reason -> ioReturn (Left reason);
                                            Right (ParsedManifest recordedFp recordedInputs recordedHeaders recordedBindings wantCoreSha wantSysSha) ->
                                              do {
                                                runtimeResolved <- canonicalPath runtimePath;
                                                clangResolved <- canonicalPath clangPath;
                                                (,) archiverPath _ <- resolveArchiver clangResolved;
                                                O.mkdir scratchDir;
                                                resolvedScratch <- canonicalPath scratchDir;
                                                withExclusiveDir (resolvedScratch ++ ".lock")
                                                  (O.join resolvedScratch ".mlf-runtime-libs-verify-")
                                                  (\probeDir ->
                                                     do {
                                                       (,) triple layout <- probeTarget probeDir clangResolved;
                                                       (,,,) expectedFp expectedInputs _ _ <-
                                                         computeInputs runtimeResolved clangResolved archiverPath
                                                           triple layout cflags gcIdentity gmpIdentity system machine;
                                                       if S.not (eqString recordedFp expectedFp && J.equal recordedInputs expectedInputs)
                                                       then ioReturn (Left "runtime-libs.json input fingerprint mismatch")
                                                       else do {
                                                              (,) actualHeaders actualBindings <-
                                                                probeSplitDepBindings probeDir clangResolved
                                                                  (O.parent runtimeResolved) cflags;
                                                              if S.not (J.equal actualHeaders recordedHeaders && J.equal actualBindings recordedBindings)
                                                              then ioReturn (Left "runtime-libs.json header_dependencies mismatch")
                                                              else do {
                                                                     actualCoreSha <- fileDigest corePath;
                                                                     actualSysSha <- fileDigest sysPath;
                                                                     if S.not (eqString actualCoreSha wantCoreSha)
                                                                     then ioReturn (Left "libmlf_runtime_core.a sha256 mismatch")
                                                                     else if S.not (eqString actualSysSha wantSysSha)
                                                                     then ioReturn (Left "libmlf_runtime_sys.a sha256 mismatch")
                                                                     else ioReturn
                                                                            (Right
                                                                               (VerifiedRuntimeLibs corePath sysPath
                                                                                  wantCoreSha wantSysSha recordedFp
                                                                                  recordedHeaders recordedBindings manifest))
                                                                   }
                                                            }
                                                     })
                                              }
                                          }
                                      }
                                  }
                                }
                         }
                  }
                  }
           });
      case caught of {
        Left (O.FatalError message) -> ioReturn (Left message);
        Left (O.RawIOError err) -> ioReturn (Left (textFromChars (ioeGetErrorString err)));
        Right result -> ioReturn result
      }
    }
}
