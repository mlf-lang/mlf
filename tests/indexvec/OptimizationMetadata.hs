{-# LANGUAGE OverloadedStrings #-}
module OptimizationMetadata (run) where

import Control.Exception (ErrorCall (..), IOException, bracket, catch, displayException, evaluate, try)
import Control.Monad (forM_, unless)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (intercalate)
import System.Directory (canonicalizePath, createDirectory, doesDirectoryExist, doesFileExist, getTemporaryDirectory,
                         removeDirectoryRecursive, removeFile)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO (IOMode (WriteMode), hClose, hPutChar, openBinaryFile, openBinaryTempFile)
import qualified Package.Json as PJson
import qualified Package.Manifest as Manifest
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactStructure as Structure
import qualified Bootstrap.Bitstream as Wire
import qualified Bootstrap.BuiltinPreludeLiteral as Literal
import qualified Bootstrap.Crate as Crate
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateCodegen as Codegen
import qualified Bootstrap.CrateGraph as CrateGraph
import qualified Bootstrap.CrateQuery as Query
import qualified Bootstrap.Data as D
import qualified Bootstrap.Native.Prepare as Prepare
import qualified Bootstrap.LLVM.Codegen as LLVM
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.CrateSession as Session
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.PreparedLibraries as PreparedLibraries
import qualified Bootstrap.PreparedLibraryLiteral as PreparedLibraryLiteral
import qualified Bootstrap.QueryGraph as QueryGraph
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as Set
import qualified Bootstrap.Std as Std
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.Map as M
import qualified Bootstrap.Types as T
import qualified MLF.BuiltinPreludeData as Builtin
import qualified MLF.Host.Base as H
import qualified MLF.Primitive as P
import qualified Package.Build as Build
import qualified Package.Json as Json
import qualified Package.NativeArtifact as Native

need :: String -> Bool -> IO ()
need label condition = unless condition (fail label)

observe result = case result of
  T.Left message -> Left (H.unpack message)
  T.Right iface -> Right (H.unpack (Artifact.encodeInterface iface))

run :: IO ()
run = bracket temporary cleanup $ \path -> do
  let file = H.literal path
      original = "metadata\NULsnapshot"
      write text = do
        bytes <- P.byteArrayFromString text
        message <- P.writeByteFileOrError file bytes
        need "metadata fixture write failed" (H.unpack message == "")
        pure bytes
  published <- write original
  -- The sentinel makes reuse observable. This cache is an internal immutable
  -- admission result; modified bytes must go through the ordinary decoder.
  let retained = M.singleton file
        (Artifact.PublishedMetadata published (T.Left "retained exact snapshot"))
      readRetained = Artifact.readInterfaceRetaining T.Nothing retained file
      header = Artifact.CrateInterface "header" [] [] [] [] [] [] [] [] [] "" "object" [] Modules.emptyFrontendMetadata
      pin snapshots = do
        (_, proof) <- Native.headerProofWith snapshots (file,header)
        pure $ case proof of
          T.Left message -> Left (H.unpack message)
          T.Right digest -> Right (H.unpack digest)
  same <- readRetained
  need "equal snapshots no longer reuse their admission result"
    (observe same == Left (path ++ ": retained exact snapshot"))
  forM_ ["MetadatA\NULsnapshot", "metadata\NULsnapshoT", "metadata\NULsnapShot",
         "metadata\NULsnapshot-longer", "", "metadata\NULsnapshot"] $ \current -> do
    _ <- write current
    expectedPin <- if current == original then pure (Left "retained exact snapshot") else pin M.empty
    checkedPin <- pin retained
    need "native pin reused modified metadata or lost exact admission" (expectedPin == checkedPin)
    actual <- readRetained
    if current == original then
      need "restored exact bytes were not recognized"
        (observe actual == Left (path ++ ": retained exact snapshot"))
    else do
      expected <- Artifact.readInterface file
      need "changed file reused a stale metadata admission" (observe expected == observe actual)
      need "invalid changed fixture unexpectedly used sentinel"
        (observe actual /= Left (path ++ ": retained exact snapshot"))
  removeFile path
  missing <- pin M.empty
  missingCached <- pin retained
  need "native pin reused a removed file" (missing == missingCached)
  expected <- Artifact.readInterface file
  actual <- readRetained
  need "retained metadata skipped a fresh failing file read" (observe expected == observe actual)
  denseTableChecks
  utf8Checks
  declarationInventoryChecks
  closedUnitChecks
  parameterInventoryChecks
  openInventoryChecks
  columnChecks
  pendingTaskChecks
  deepPlanChecks
  jsonChecks
  slotChecks
  graphChecks (path ++ ".graph")
  planPreludeChecks (path ++ ".plan")
  reusePolicyChecks
  loadPlanCheckedChecks (path ++ ".checked-plan")
  objectCacheChecks (path ++ ".objects")
  track4b1Checks
  where
    temporary = do
      directory <- getTemporaryDirectory
      (path, handle) <- openBinaryTempFile directory "mlf-pr55-metadata"
      hClose handle
      pure path
    cleanup path = do
      exists <- doesFileExist path
      if exists then removeFile path else pure ()

-- Compare checks on a shared SCC context with independent unit admission.
-- A renamed constructor can leave the same datatype name and arity.
closedUnitChecks :: IO ()
closedUnitChecks = do
  let a = T.DataDecl "Number" [] [T.ConstructorDecl "Zero" []]
      b = T.DataDecl "Number" [] [T.ConstructorDecl "One" []]
      make name header body digest =
        Separate.UnitObject (Separate.UnitInterface name [] [] header [] [] [] digest) body
      unit name header body = make name header body (Separate.fingerprint (Pretty.prettyTerm body))
      value decl ctor = T.XWithData [decl] (T.XConstructor ctor [])
      initial = unit "First" [a] (value a "Zero")
      empty = unit "Empty" [] (T.XWithData [] (T.XStringTerm "λ中"))
      cases = [unit "Second" [a] (value a "Zero"),
               unit "Second" [a] (T.XWithData [a] (T.XStringTerm "λ中")),
               unit "Second" [b] (value b "One"),
               unit "Second" [b] (value a "Zero"),
               unit "Second" [a] (value b "Zero"),
               unit "Second" [a,a] (value a "Zero"),
               unit "Second" [a] (value a "One"),
               unit "Second" [a] (T.XWithData [a] (T.XVarTerm (T.XName (-1) "x"))),
               unit "Second" [a] (T.XIntTerm 3),
               make "Second" [a] (value a "One") "incorrect",
               make "" [a] (value a "Zero") "incorrect"]
      independent [] = Right []
      independent (item:rest) = case Storage.checkUnit item of
        T.Left err -> Left (H.unpack err)
        T.Right object -> (H.unpack (Separate.encodeObject object) :) <$> independent rest
      batched items = case Storage.checkUnits items of
        T.Left err -> Left (H.unpack err)
        T.Right objects -> Right (map (H.unpack . Separate.encodeObject) objects)
  case independent [initial] of
    Left err -> fail err
    Right _ -> pure ()
  need "empty declaration prefix changed a scalar checksum" (batched [empty,empty] == independent [empty,empty])
  forM_ cases $ \item -> do
    let pair = [initial,item]
    need "SCC declaration sharing changed admission or error order" (batched pair == independent pair)
    need "SCC declaration sharing leaked a prior context" (batched [item,initial] == independent [item,initial])

declarationInventoryChecks :: IO ()
declarationInventoryChecks = do
  let a = T.DataDecl "Carrier" ["a"] [T.ConstructorDecl "Wrap" [T.Parameter "a"]]
      b = T.DataDecl "Solo" [] [T.ConstructorDecl "One" []]
      changed = T.DataDecl "Carrier" ["a"] [T.ConstructorDecl "Other" []]
      uses = T.DataDecl "Uses" [] [T.ConstructorDecl "Apply" [T.Applied "Carrier" [T.Applied "Solo" []]]]
      scalar = T.DataDecl "Carrier" [] [T.ConstructorDecl "Wrap" []]
      clash = T.DataDecl "Clash" [] [T.ConstructorDecl "One" []]
      bad = T.DataDecl "Bad" [] [T.ConstructorDecl "First" [T.Applied "Missing" []],
                                T.ConstructorDecl "lower" []]
      table = Open.declarationInventory [a,b,uses,clash,bad]
      term = T.XLet (T.XName 10 "value") (T.XIntTerm 7) (T.XConstructor "()" [])
      stamp build ds = case build ds of
        T.Left msg -> Left (H.unpack msg)
        T.Right env -> case Open.check env [] term of
          T.Left msg -> Left (H.unpack msg)
          T.Right f -> Right (H.unpack (Open.fingerprint f))
  forM_ [[a,b],[b,a],[],[b],[changed,b],[a,a],[uses,b,a],[a,uses],[uses,b],
         [uses,scalar,b],[bad],[bad,b,clash],[clash,b],[a,b,uses]] $ \ds ->
    need "cached declaration fields changed the checked environment or its stamp"
      (stamp Open.environment ds == stamp (Open.environmentFrom table) ds)
  let cached = stamp (Open.environmentFrom table)
  need "a selected context accepted a hidden field dependency"
    (cached [a,uses] == Left "unknown field type: Solo")
  need "the inventory used another scope's kind for an applied field"
    (cached [uses,scalar,b] == Left "invalid type constructor arity: Carrier expects 0, got 1")
  need "a later constructor header hid an earlier field error"
    (cached [bad] == Left "unknown field type: Missing")
  need "declaration checking bypassed the group constructor census"
    (cached [bad,b,clash] == Left "duplicate data constructor")
  case (stamp Open.environment [a], stamp Open.environment [changed]) of
    (Right x, Right y) -> need "same-name changed declarations should have distinct stamps" (x /= y)
    other -> fail (show other)
  case Open.environmentFrom table [a,a] of
    T.Left _ -> pure ()
    T.Right _ -> fail "declaration inventory bypassed duplicate checking"

parameterInventoryChecks :: IO ()
parameterInventoryChecks = do
  let int = T.XCon "Int" []
      bool = T.XCon "Bool" []
      var = T.XTyVar 8
      scheme = T.XForall var T.XBot (T.XArrow (T.XVar var) (T.XVar var))
      row i = (T.XName i (H.literal ("α:binding-" ++ show i)), if even i then int else scheme)
      entries = [row i | i <- [0..15]]
      inventory = Open.parameterInventory [(hint,t) | (T.XName _ hint,t) <- entries]
      term = T.XLet (T.XName 42 "value") (T.XIntTerm 7) (T.XConstructor "()" [])
      stamp env ps = case Open.check env ps term of
        T.Left msg -> Left (H.unpack msg)
        T.Right f -> Right (H.unpack (Open.fingerprint f))
      rename (T.XName i hint,t) = (T.XName (i + 100) hint,t)
      change t = (fst (row 0),t) : drop 1 entries
  env <- case Open.environment [] of
    T.Left msg -> fail (H.unpack msg)
    T.Right empty -> pure empty
  let warmed = stamp (Open.withParameterInventory inventory env)
  forM_ [[],entries,reverse entries,map rename entries,drop 9 entries,
         change bool,change (T.XVar var),row 16:entries,row 0:entries] $ \ps ->
    need "shared parameter fields changed fragment checking or its stamp" (warmed ps == stamp env ps)
  case (warmed entries,warmed (change bool),warmed (map rename entries)) of
    (Right x, Right y, Right z) -> need "parameter stamp lost current type or local binder" (x /= y && x /= z)
    other -> fail (show other)

-- The declaration list and the binding table are shared only within
-- one graph. Repin changed physical records so checks reach the inner
-- inventory and fingerprint validators.
openInventoryChecks :: IO ()
openInventoryChecks = do
  let expect (T.Left msg) = fail (H.unpack msg)
      expect (T.Right value) = pure value
      declaration = T.DataDecl "Single" [] [T.ConstructorDecl "Only" []]
      integers = M.fromList P.compareString [(name, T.XCon "Int" []) | name <- ["a", "z"]]
      readPackage bytes = do
        digest <- P.byteArrayDigest bytes
        Open.readPackage bytes digest "compiler" "metadata" integers (M.singleton "Single" declaration)
      reject values reason = do
        bytes <- Wire.encode Wire.defaultLimits 8 values >>= expect
        result <- readPackage bytes
        case result of
          T.Left msg -> need (H.unpack msg) (H.unpack msg == reason)
          T.Right _ -> fail ("accepted " ++ reason)
  env <- expect (Open.environment [declaration])
  let fragment i name = expect $ Open.check env []
        (T.XLet (T.XName i name) (T.XIntTerm i) (T.XConstructor "()" []))
  z <- fragment 2 "z"
  a <- fragment 1 "a"
  original <- Open.makePackage "compiler" "metadata" [("first",z),("second",a)] >>= expect
  let raw = Open.packageBytes original
  restored <- readPackage raw >>= expect
  need "restored slot order changed"
    (map (Open.fingerprint . snd) (Open.packageFragments restored) == map Open.fingerprint [z,a])
  [header,first@(Wire.VNode 401 (_:rest)),Wire.VNode 401 [label,h,ds,ps,t,Wire.VNode 1 [binding],uses]] <-
    Wire.decode Wire.defaultLimits 8 raw >>= expect
  let Wire.VNode 432 [fmt,compiler,association,Wire.VNode 1 [aRef,zRef],declarations,count] = header
      refs entries = Wire.VNode 432 [fmt,compiler,association,Wire.VNode 1 entries,declarations,count]
      second = Wire.VNode 401 [label,h,ds,ps,t,Wire.VNode 1 [binding],uses]
  forM_ [[aRef,aRef],[zRef,aRef]] $ \entries ->
    reject [refs entries,first,second] "duplicate or unordered open crate reference"
  reject [refs [Wire.VNode 2 []],first,second] "malformed binary artifact pair"
  reject [header,first,Wire.VNode 401 (label:rest)] "open crate binding reference inventory mismatch"
  reject [header,first,Wire.VNode 401 [label,h,ds,ps,t,Wire.VNode 1 [binding,binding],uses]]
    "duplicate open crate binding reference"
  reject [header,first,Wire.VNode 401 [label,h,Wire.VNode 1 [],ps,t,Wire.VNode 1 [binding],uses]]
    "open crate fragment fingerprint mismatch"

utf8Checks :: IO ()
utf8Checks = do
  let ascii n = replicate n 'x'
      valid text = do
        bytes <- P.byteArrayFromString (H.literal text)
        size <- P.lengthByteArray bytes
        answer <- Wire.strictUtf8 size bytes
        case answer of
          T.Right decoded -> need "UTF-8 chunk boundary corrupted text" (H.unpack decoded == text)
          T.Left message -> fail (H.unpack message)
      reject size edits expected = do
        bytes <- P.newByteArray size 97
        forM_ edits $ \(index, value) -> P.writeByteArray bytes index value
        answer <- Wire.strictUtf8 size bytes
        case answer of
          T.Left message -> need "UTF-8 chunk changed first diagnostic" (H.unpack message == expected)
          T.Right _ -> fail "accepted malformed UTF-8 chunk"
  forM_ [4093..4097] $ \n -> valid (ascii n ++ "😀" ++ ascii 8200 ++ "λ\NUL")
  valid (concat (replicate 4096 "中ø😀") ++ ascii 8192)
  reject 4097 [(4095,240),(4096,159)] "truncated binary UTF-8 scalar"
  reject 8200 [(4095,240),(4096,159),(4097,152),(4098,128),(8199,255)] "invalid binary UTF-8 leading byte"
  reject 8200 [(4095,194),(4096,97),(8191,255)] "invalid binary UTF-8 continuation"
  reject 8200 [(4095,237),(4096,160),(4097,128),(8191,255)] "noncanonical binary UTF-8 scalar"
  -- Verify incremental strictUtf8Prefix preserves multi-byte scalars straddling
  -- 4096-byte chunk boundaries and rejects malformed prefixes identically.
  let incrementalDecode bytes chunk = go 0 []
        where
          go pos acc = do
            size <- P.lengthByteArray bytes
            if pos >= size
              then pure (Right (concat (reverse acc)))
              else do
                res <- Wire.strictUtf8Prefix size bytes pos (pos + chunk)
                case res of
                  T.Left err -> pure (Left (H.unpack err))
                  T.Right (nextPos, piece) ->
                    if nextPos <= pos
                      then fail "strictUtf8Prefix made no forward progress"
                      else go nextPos (H.unpack piece : acc)
  forM_ [4093..4097] $ \n -> do
    forM_ ["ø", "中", "😀"] $ \glyph -> do
      let sample = ascii n ++ glyph ++ ascii 128 ++ glyph ++ ascii 64
      bytes <- P.byteArrayFromString (H.literal sample)
      decoded <- incrementalDecode bytes 4096
      need ("strictUtf8Prefix boundary mismatch at " ++ show n) (decoded == Right sample)
  -- Stray continuation byte at offset 4096 after ASCII byte 4095 must not
  -- poison prefix [0..4096), and must fail on the subsequent chunk.
  do
    bytes <- P.newByteArray 4100 97
    P.writeByteArray bytes 4096 128
    first <- Wire.strictUtf8Prefix 4100 bytes 0 4096
    case first of
      T.Right (nextPos, piece) ->
        need "ASCII prefix before stray continuation failed" (nextPos == 4096 && H.unpack piece == replicate 4096 'a')
      T.Left err -> fail ("ASCII prefix rejected stray continuation past boundary: " ++ H.unpack err)
    second <- Wire.strictUtf8Prefix 4100 bytes 4096 4100
    case second of
      T.Left err -> need "stray continuation diagnostic changed" (H.unpack err == "invalid binary UTF-8 leading byte")
      T.Right _ -> fail "accepted stray continuation byte"
  -- Multi-byte lead byte at 4095 followed by invalid continuation at 4096 must
  -- fail immediately on the first prefix with the exact same diagnostic.
  do
    bytes <- P.newByteArray 4100 97
    P.writeByteArray bytes 4095 228
    first <- Wire.strictUtf8Prefix 4100 bytes 0 4096
    case first of
      T.Left err -> need "straddling invalid continuation diagnostic changed" (H.unpack err == "invalid binary UTF-8 continuation")
      T.Right _ -> fail "accepted invalid continuation straddling 4096"
  -- Noncanonical scalar straddling 4096 must fail immediately.
  do
    bytes <- P.newByteArray 4100 97
    P.writeByteArray bytes 4095 237
    P.writeByteArray bytes 4096 160
    P.writeByteArray bytes 4097 128
    first <- Wire.strictUtf8Prefix 4100 bytes 0 4096
    case first of
      T.Left err -> need "straddling noncanonical scalar diagnostic changed" (H.unpack err == "noncanonical binary UTF-8 scalar")
      T.Right _ -> fail "accepted noncanonical scalar straddling 4096"
  -- P1 #4: 4094 ASCII + E4 61 | 61 must report invalid continuation (not truncated)
  -- matching full strictUtf8, while physical EOF 4094 ASCII + E4 61 still reports truncated.
  let checkUtf8CutParity label size patches expectedErr = do
        bytes <- P.newByteArray size 97
        forM_ patches $ \(idx, val) -> P.writeByteArray bytes idx val
        full <- Wire.strictUtf8 size bytes
        let want = case full of
              T.Left e -> Left (H.unpack e)
              T.Right s -> Right (H.unpack s)
        need (label ++ ": full strictUtf8 mismatch, got " ++ show want) (want == Left expectedErr)
        forM_ [1, 7, 64, 4095, 4096, 4097] $ \chunk -> do
          inc <- incrementalDecode bytes chunk
          need (label ++ ": incremental chunk=" ++ show chunk ++ " got " ++ show inc ++ " want " ++ show want) (inc == want)
  checkUtf8CutParity "4094 ASCII + E4 61 | 61" 4097 [(4094, 0xE4), (4095, 0x61), (4096, 0x61)] "invalid binary UTF-8 continuation"
  checkUtf8CutParity "4094 ASCII + E4 61 EOF" 4096 [(4094, 0xE4), (4095, 0x61)] "truncated binary UTF-8 scalar"
  checkUtf8CutParity "4093 ASCII + F0 90 61 | 61" 4097 [(4093, 0xF0), (4094, 0x90), (4095, 0x61), (4096, 0x61)] "invalid binary UTF-8 continuation"
  checkUtf8CutParity "4094 ASCII + ED A0 | 80 surrogate" 4097 [(4094, 0xED), (4095, 0xA0), (4096, 0x80)] "noncanonical binary UTF-8 scalar"
  checkUtf8CutParity "4094 ASCII + E0 80 | 80 overlong" 4097 [(4094, 0xE0), (4095, 0x80), (4096, 0x80)] "noncanonical binary UTF-8 scalar"
  checkUtf8CutParity "4095 ASCII + 80 | FF stray cont before bad byte" 4097 [(4095, 0x80), (4096, 0xFF)] "invalid binary UTF-8 leading byte"
  -- Valid 4-byte scalar ending at exactly 4096 followed by unrelated 0xFF at 4096:
  -- prefix [0..4096) must succeed without reading 0xFF, then [4096..4097) must reject 0xFF.
  do
    bytes <- P.newByteArray 4097 97
    P.writeByteArray bytes 4092 0xF0
    P.writeByteArray bytes 4093 0x90
    P.writeByteArray bytes 4094 0x80
    P.writeByteArray bytes 4095 0x80
    P.writeByteArray bytes 4096 0xFF
    first <- Wire.strictUtf8Prefix 4097 bytes 0 4096
    case first of
      T.Right (nextPos, _) -> need "valid 4-byte ending at 4096 over-read into 4096" (nextPos == 4096)
      T.Left err -> fail ("valid 4-byte ending at 4096 failed: " ++ H.unpack err)
    second <- Wire.strictUtf8Prefix 4097 bytes 4096 4097
    case second of
      T.Left err -> need "unrelated 0xFF diagnostic mismatch" (H.unpack err == "invalid binary UTF-8 leading byte")
      T.Right _ -> fail "accepted 0xFF at 4096"
  -- End-to-end ByteArray -> Package.Manifest boundary, mode isolation, upgrade, and drift checks.
  let withCatchFatal action = bracket
        (lookupEnv "MLF_INTERNAL_CATCH_FATAL")
        (\old -> case old of Nothing -> unsetEnv "MLF_INTERNAL_CATCH_FATAL"; Just v -> setEnv "MLF_INTERNAL_CATCH_FATAL" v)
        (\_ -> setEnv "MLF_INTERNAL_CATCH_FATAL" "1" >> action)
      tryIO :: IO b -> IO (Either IOException b)
      tryIO = try
      tryFatal :: IO a -> IO (Either String a)
      tryFatal act = do
        r <- tryIO act
        pure (case r of Left e -> Left (displayException e); Right v -> Right v)
      writeRawBytes path bs = bracket (openBinaryFile path WriteMode) hClose (\h -> mapM_ (hPutChar h . toEnum) bs)
      strBytes s = map fromEnum s
      hasSub sub str = any (isPref sub) (tailsS str)
      isPref [] _ = True
      isPref _ [] = False
      isPref (a:as) (b:bs) = a == b && isPref as bs
      tailsS [] = [[]]
      tailsS xs@(_:ys) = xs : tailsS ys
  withCatchFatal $ do
    tmpRoot <- getTemporaryDirectory
    (probeFile, probeHandle) <- openBinaryTempFile tmpRoot "mlf-hdr-manifest"
    hClose probeHandle
    removeFile probeFile
    bracket
      (createDirectory probeFile >> canonicalizePath probeFile)
      removeDirectoryRecursive
      $ \dir -> do
        let shPrologue =
              "-- mlf:syntax shared-haskell-v1\n" ++
              "{-# LANGUAGE FlexibleContexts, FlexibleInstances, KindSignatures, MultiParamTypeClasses, NoImplicitPrelude, NoMonomorphismRestriction, OverloadedStrings, RankNTypes #-}\n"
            -- 1) Multi-chunk boundary files (4095, 4096, 4097): valid UTF-8 header + imports straddling 4096.
        forM_ [4095, 4096, 4097] $ \padLen -> do
          let prefixPad = "-- " ++ replicate (padLen - length shPrologue - 6) 'a' ++ "中\n"
              src = shPrologue ++ prefixPad ++ "module Boundary" ++ show padLen ++ " (\n  val\n) where\nimport Good\nval = 1\n"
              p = dir ++ "/Boundary" ++ show padLen ++ ".hs"
          writeFile p src
          fullRes <- Manifest.readModuleWithSyntaxDigest "" "pkg" (H.literal p)
          hdrRes <- Manifest.readModuleHeaderWithSyntaxDigest "" "pkg" (H.literal p)
          let modView (d, (syn, Manifest.Module mn ow ms imps)) = (H.unpack d, H.unpack syn, H.unpack mn, H.unpack ow, H.unpack ms, map H.unpack imps)
          need ("Manifest boundary parity failed at " ++ show padLen) (modView fullRes == modView hdrRes)
        -- 2) Invalid UTF-8 & escape errors straddling 4096 in ManifestHeaderOnly match ManifestFullSyntax.
        let checkManifestRawErr name rawBytes wantNeedle = do
              let p = dir ++ "/" ++ name ++ ".hs"
              writeRawBytes p rawBytes
              rFull <- tryFatal (Manifest.readModuleWithSyntaxDigest "" "pkg" (H.literal p))
              rHdr <- tryFatal (Manifest.readModuleHeaderWithSyntaxDigest "" "pkg" (H.literal p))
              case (rFull, rHdr) of
                (Left ef, Left eh) -> do
                  need (name ++ " full missing " ++ wantNeedle ++ ", got: " ++ ef) (hasSub wantNeedle ef)
                  need (name ++ " hdr missing " ++ wantNeedle ++ ", got: " ++ eh) (hasSub wantNeedle eh)
                other -> fail (name ++ " expected Left/Left, got " ++ show (case other of (Right _, _) -> "RF"; _ -> "RH"))
            padTo4094 =
              let base = shPrologue ++ "-- "
              in strBytes base ++ replicate (4094 - length base) 97
        checkManifestRawErr "BadCont4094" (padTo4094 ++ [0xE4, 0x61, 0x61]) "invalid binary UTF-8 continuation"
        checkManifestRawErr "TruncEof4094" (padTo4094 ++ [0xE4, 0x61]) "truncated binary UTF-8 scalar"
        checkManifestRawErr "Surr4094" (padTo4094 ++ [0xED, 0xA0, 0x80, 10]) "noncanonical binary UTF-8 scalar"
        checkManifestRawErr "Overlong4094" (padTo4094 ++ [0xE0, 0x80, 0x80, 10]) "noncanonical binary UTF-8 scalar"
        checkManifestRawErr "Stray4095" (padTo4094 ++ [97, 0x80, 0xFF]) "invalid binary UTF-8 leading byte"
        checkManifestRawErr "TrailEscEof" (strBytes (shPrologue ++ "module A where { import \"abc\\")) "unterminated string escape"
        -- 3) Mode isolation, automatic upgrade (HeaderOnly -> FullSyntax), and file drift detection.
        let pkgDir = dir ++ "/modepkg"
        createDirectory pkgDir
        let goodPath = pkgDir ++ "/Good.hs"
            brokenBodyPath = pkgDir ++ "/BrokenBody.hs"
            badWsBodyPath = pkgDir ++ "/BadWsBody.hs"
            mainPath = pkgDir ++ "/Main.hs"
            manifestPath = pkgDir ++ "/mlf-package.json"
        writeFile goodPath (shPrologue ++ "module Good where\nval = 1\n")
        writeFile brokenBodyPath (shPrologue ++ "module BrokenBody where\nimport Good\nx = ;\n")
        writeFile badWsBodyPath (shPrologue ++ "module BadWsBody where\nimport Good\nx = 1\n\ty = 2\n")
        writeFile mainPath (shPrologue ++ "module Main where\nimport Good\nmain = val\n")
        writeFile manifestPath
          "{\"format\":1,\"name\":\"modepkg\",\"version\":\"0.1.0\",\"library\":{\"modules\":{\"Good\":\"Good.hs\",\"BrokenBody\":\"BrokenBody.hs\",\"BadWsBody\":\"BadWsBody.hs\"}},\"executables\":{\"app\":{\"main\":\"Main.hs\"}}}"
        -- FullSyntax load rejects BrokenBody; HeaderOnly load succeeds.
        rFullLoad <- tryFatal (Manifest.loadWithMode Manifest.ManifestFullSyntax (H.literal manifestPath) PJson.empty)
        need "FullSyntax load must reject BrokenBody" (case rFullLoad of Left e -> hasSub "unexpected ;" e; Right _ -> False)
        hdrGraph <- Manifest.loadWithMode Manifest.ManifestHeaderOnly (H.literal manifestPath) PJson.empty
        -- HeaderOnly graph serves HeaderOnly reads, but upgrading to FullSyntax rejects BrokenBody!
        _ <- Manifest.readModuleFromGraphWithMode Manifest.ManifestHeaderOnly hdrGraph "" "modepkg" (H.literal brokenBodyPath)
        rGraphUpgradeBad <- tryFatal (Manifest.readModuleFromGraphWithMode Manifest.ManifestFullSyntax hdrGraph "" "modepkg" (H.literal brokenBodyPath))
        need "readModuleFromGraphWithMode FullSyntax must not reuse HeaderOnly entry on BrokenBody"
          (case rGraphUpgradeBad of Left e -> hasSub "unexpected ;" e; Right _ -> False)
        _ <- Manifest.readModuleFromGraphWithMode Manifest.ManifestFullSyntax hdrGraph "" "modepkg" (H.literal goodPath)
        -- Shared LoadCache: HeaderOnly hit must upgrade on FullSyntax request for both readModule and validateSourceSyntax.
        mSlot <- P.stToIO (P.newSTArray 1 M.empty)
        sSlot <- P.stToIO (P.newSTArray 1 M.empty)
        mfSlot <- P.stToIO (P.newSTArray 1 M.empty)
        bSlot <- P.stToIO (P.newSTArray 1 M.empty)
        let sharedCache = T.Just (Manifest.LoadCache Manifest.ManifestHeaderOnly mSlot sSlot mfSlot bSlot)
        _ <- Manifest.readModuleCachedWithMode Manifest.ManifestHeaderOnly sharedCache "" "modepkg" (H.literal brokenBodyPath)
        rCacheUpgradeMod <- tryFatal (Manifest.readModuleCachedWithMode Manifest.ManifestFullSyntax sharedCache "" "modepkg" (H.literal brokenBodyPath))
        need "readModuleCachedWithMode FullSyntax must reject HeaderOnly-cached BrokenBody"
          (case rCacheUpgradeMod of Left e -> hasSub "unexpected ;" e; Right _ -> False)
        Manifest.validateSourceSyntaxCachedWithMode Manifest.ManifestHeaderOnly sharedCache "" (H.literal badWsBodyPath)
        rCacheUpgradeSyn <- tryFatal (Manifest.validateSourceSyntaxCachedWithMode Manifest.ManifestFullSyntax sharedCache "" (H.literal badWsBodyPath))
        need "validateSourceSyntaxCachedWithMode FullSyntax must reject HeaderOnly-cached BadWsBody"
          (case rCacheUpgradeSyn of Left e -> hasSub "spaces-only whitespace" e; Right _ -> False)
        _ <- Manifest.readModuleCachedWithMode Manifest.ManifestHeaderOnly sharedCache "" "modepkg" (H.literal goodPath)
        _ <- Manifest.readModuleCachedWithMode Manifest.ManifestFullSyntax sharedCache "" "modepkg" (H.literal goodPath)
        _ <- Manifest.readModuleCachedWithMode Manifest.ManifestHeaderOnly sharedCache "" "modepkg" (H.literal mainPath)
        -- File drift detection across both HeaderOnly -> FullSyntax upgrade and FullSyntax hit.
        writeFile goodPath (shPrologue ++ "module Good where\nval = 2\n")
        writeFile mainPath (shPrologue ++ "module Main where\nimport Good\nmain = val + 1\n")
        rDriftGraph <- tryFatal (Manifest.readModuleFromGraphWithMode Manifest.ManifestFullSyntax hdrGraph "" "modepkg" (H.literal goodPath))
        need "readModuleFromGraphWithMode must detect file drift"
          (case rDriftGraph of Left e -> hasSub "changed during build/test" e; Right _ -> False)
        rDriftCacheHit <- tryFatal (Manifest.readModuleCachedWithMode Manifest.ManifestFullSyntax sharedCache "" "modepkg" (H.literal goodPath))
        need "readModuleCachedWithMode FullSyntax hit must detect file drift"
          (case rDriftCacheHit of Left e -> hasSub "changed during build/test" e; Right _ -> False)
        rDriftCacheUpgrade <- tryFatal (Manifest.readModuleCachedWithMode Manifest.ManifestFullSyntax sharedCache "" "modepkg" (H.literal mainPath))
        need "readModuleCachedWithMode HeaderOnly->FullSyntax upgrade must detect file drift"
          (case rDriftCacheUpgrade of Left e -> hasSub "changed during build/test" e; Right _ -> False)
        -- 4) Shared header lexical profile ordering vs source-syntax mismatch (Case 1)
        --    and test target missing stdout (Case 2, without hoisting ordinary syntax errors).
        let orderDir = dir ++ "/orderpkg"
        createDirectory orderDir
        let badCommentMod = orderDir ++ "/BadComment.hs"
            syntaxErrMod = orderDir ++ "/SyntaxErr.hs"
            libBadCommentMf = orderDir ++ "/lib-bad-comment.json"
            libSyntaxErrMf = orderDir ++ "/lib-syntax-err.json"
            testBadCommentMf = orderDir ++ "/test-bad-comment.json"
            testSyntaxErrMf = orderDir ++ "/test-syntax-err.json"
        writeFile badCommentMod (shPrologue ++ "module A where\n--mlf:syntax x\nimport B\n")
        writeFile syntaxErrMod (shPrologue ++ "module A where ; import B\n")
        writeFile libBadCommentMf
          "{\"format\":1,\"name\":\"orderlib1\",\"version\":\"0.1.0\",\"source-syntax\":\"mlf-haskell-v1\",\"library\":{\"modules\":{\"A\":\"BadComment.hs\"}}}"
        writeFile libSyntaxErrMf
          "{\"format\":1,\"name\":\"orderlib2\",\"version\":\"0.1.0\",\"source-syntax\":\"mlf-haskell-v1\",\"library\":{\"modules\":{\"A\":\"SyntaxErr.hs\"}}}"
        writeFile testBadCommentMf
          "{\"format\":1,\"name\":\"ordertest1\",\"version\":\"0.1.0\",\"tests\":{\"t\":{\"main\":\"BadComment.hs\"}}}"
        writeFile testSyntaxErrMf
          "{\"format\":1,\"name\":\"ordertest2\",\"version\":\"0.1.0\",\"tests\":{\"t\":{\"main\":\"SyntaxErr.hs\"}}}"
        let checkLoadParity label mfPath wantNeedle = do
              rFull <- tryFatal (Manifest.loadWithMode Manifest.ManifestFullSyntax (H.literal mfPath) PJson.empty)
              rHdr <- tryFatal (Manifest.loadWithMode Manifest.ManifestHeaderOnly (H.literal mfPath) PJson.empty)
              case (rFull, rHdr) of
                (Left ef, Left eh) -> do
                  need (label ++ " full missing " ++ wantNeedle ++ ", got: " ++ ef) (hasSub wantNeedle ef)
                  need (label ++ " hdr missing " ++ wantNeedle ++ ", got: " ++ eh) (hasSub wantNeedle eh)
                _ -> fail (label ++ " expected Left/Left for loadWithMode")
        checkLoadParity "Case1-LibBadCommentVsMismatch" libBadCommentMf "shared line comments require a space after --"
        checkLoadParity "Case1-LibSyntaxErrVsMismatch" libSyntaxErrMf "source-syntax does not match source marker"
        checkLoadParity "Case2-TestBadCommentVsMissingStdout" testBadCommentMf "shared line comments require a space after --"
        checkLoadParity "Case2-TestSyntaxErrVsMissingStdout" testSyntaxErrMf "expected stdout is required"
        -- v4 SSOT: embedded '--' in operators and deferred token errors across lib mismatch and test missing stdout.
        let checkDualOrderParity tag body libNeedle testNeedle = do
              let modFile = tag ++ ".hs"
                  modPath = orderDir ++ "/" ++ modFile
                  libMf = orderDir ++ "/lib-" ++ tag ++ ".json"
                  testMf = orderDir ++ "/test-" ++ tag ++ ".json"
              writeFile modPath (shPrologue ++ body)
              writeFile libMf
                ("{\"format\":1,\"name\":\"orderlib\",\"version\":\"0.1.0\",\"source-syntax\":\"mlf-haskell-v1\",\"library\":{\"modules\":{\"A\":\"" ++ modFile ++ "\"}}}")
              writeFile testMf
                ("{\"format\":1,\"name\":\"ordertest\",\"version\":\"0.1.0\",\"tests\":{\"t\":{\"main\":\"" ++ modFile ++ "\"}}}")
              checkLoadParity ("v4-Lib-" ++ tag) libMf libNeedle
              checkLoadParity ("v4-Test-" ++ tag) testMf testNeedle
        checkDualOrderParity
          "EmbedDashTab"
          "module A where\nimport B (+-- \tx\n  )\n"
          "source-syntax does not match source marker"
          "expected stdout is required"
        checkDualOrderParity
          "EmbedDashAscii"
          "module A where\nimport B (+-- --x\n  )\n"
          "source-syntax does not match source marker"
          "expected stdout is required"
        checkDualOrderParity
          "EmbedDotDash"
          "module A where\nimport B.--x\n"
          "shared line comments require a space after --"
          "shared line comments require a space after --"
        checkDualOrderParity
          "EmbedDashQuote"
          "module A where\nimport B (+-- \"\n  )\n"
          "source-syntax does not match source marker"
          "expected stdout is required"
        checkDualOrderParity
          "EmbedDashLateMarker"
          "module A where\nimport B (+-- -- mlf:syntax x\n  )\n"
          "source-syntax does not match source marker"
          "expected stdout is required"
        checkDualOrderParity
          "EmbedDashUnparenQuote"
          "module A where\nimport B +-- \"\n"
          "source-syntax does not match source marker"
          "expected stdout is required"

-- Supply explicit physical tables. The normal writer would intern the
-- duplicates before the reader could exercise either rejection path.
denseTableChecks :: IO ()
denseTableChecks = do
  let expect (T.Left msg) = fail (H.unpack msg)
      expect (T.Right value) = pure value
      rejected tables = do
        layout <- expect (Wire.layout Wire.defaultLimits tables)
        bytes <- Wire.encodeTables 7 layout tables >>= expect
        result <- Wire.decodeGraph Wire.defaultLimits 7 bytes
        case result of
          T.Left message -> need "repeated node changed diagnostic"
            (H.unpack message == "duplicate binary structural node")
          T.Right _ -> fail "accepted duplicate structural node"
      pentad = Wire.ENode 7 [1,0,1,0,0]
      scalars = [Wire.EInt 0, Wire.EInt 1]
  rejected (Wire.Tables [Wire.Symbol "a" 1] [Wire.EText 0, Wire.EText 0] [0,1] 1 2 2 0)
  rejected (Wire.Tables [] (scalars ++ [pentad, pentad]) [0,1,2,3] 0 4 4 10)
  rejected (Wire.Tables [] (scalars ++ [Wire.ENode 8 [1], pentad, pentad]) [0,1,2,3,4] 0 5 5 11)
  -- All three distinct integers have the same low directory bits even
  -- after folding the upper word. The first owns the slot, the others
  -- collide with it. Reject repetitions from either storage path.
  let collisions = map Wire.EInt [0,34359738368,68719476736]
      distinct = Wire.Tables [] collisions [0,1,2] 0 3 3 0
  shape <- expect (Wire.layout Wire.defaultLimits distinct)
  ordinary <- Wire.encodeTables 7 shape distinct >>= expect
  _ <- Wire.decodeGraph Wire.defaultLimits 7 ordinary >>= expect
  forM_ collisions $ \repeated ->
    rejected (Wire.Tables [] (collisions ++ [repeated]) [0,1,2,3] 0 4 4 0)
  -- The shortest possible array catches speculative reads past the last
  -- referenced byte. Cross-check all shifts against the incremental reader.
  forM_ [16..25] $ \width -> forM_ [0..7] $ \offset -> do
    let end = width + offset
        count = (end + 7) `div` 8
        Wire.Read readField = Wire.getBits width
    bytes <- P.newByteArray count 0
    forM_ [0..count-1] $ \i -> P.writeByteArray bytes i ((i * 111 + 173) `mod` 256)
    (reference, _) <- Wire.getBitsAt bytes offset end width 0 0 >>= expect
    (actual, Wire.Cursor _ next stop) <- readField (Wire.Cursor bytes offset end) >>= expect
    need "unaligned reference changed value or position"
      (reference == actual && next == end && stop == end)
    short <- readField (Wire.Cursor bytes offset (end-1))
    case short of
      T.Left message -> need "short reference diagnostic changed" (H.unpack message == "truncated binary bitstream")
      T.Right _ -> fail "accepted a truncated reference"
  -- Compare the dense reader with the compatibility reader's
  -- independent postorder traversal. Include shared subtrees, gaps,
  -- repeated children and roots which first visit part of a subtree.
  let choices n = concat [sequence (replicate arity [0..fromIntegral n-1]) | arity <- [0..n]]
      roots = [[3],[0,3],[1,3],[2,3],[1,2,3],[0,1,2,3],[2,0,3],[0,1,2]]
      status (T.Left message) = Left (H.unpack message)
      status (T.Right _) = Right ()
  forM_ [(a,b,c) | a <- choices 1, b <- choices 2, c <- choices 3] $ \(a,b,c) ->
    forM_ roots $ \ids -> do
      let entries = Wire.EInt 0 : zipWith Wire.ENode [1..] [a,b,c]
          tables = Wire.Tables [] entries ids 0 4 (fromIntegral (length ids)) (fromIntegral (length a + length b + length c))
      layout <- expect (Wire.layout Wire.defaultLimits tables)
      raw <- Wire.encodeTables 7 layout tables >>= expect
      reference <- Wire.decodeTables Wire.defaultLimits raw layout
      dense <- Wire.decodeGraph Wire.defaultLimits 7 raw
      need ("postorder mismatch " ++ show (a,b,c,ids)) (status reference == status dense)
  let names = [Wire.Symbol "z" 1, Wire.Symbol "a" 1]
      invalid entries message = do
        let tables = Wire.Tables names entries [0,1] 2 2 2 0
        layout <- expect (Wire.layout Wire.defaultLimits tables)
        raw <- Wire.encodeTables 7 layout tables >>= expect
        result <- Wire.decodeGraph Wire.defaultLimits 7 raw
        case result of
          T.Left actual -> need "canonical symbol diagnostic changed" (H.unpack actual == message)
          T.Right _ -> fail "admitted a noncanonical symbol table"
  invalid [Wire.EText 1, Wire.EText 0] "noncanonical binary symbol first-use order"
  invalid [Wire.EText 0, Wire.EInt 0] "unused binary symbol table entries"
  -- First-use order differs from lexical order. References to prior
  -- symbols use the old node and cannot advance the symbol stream.
  let values = [Wire.VText "β", Wire.VInt 1, Wire.VText "β", Wire.VText "a\NUL", Wire.VText ""]
      observed graph = do
        let textAt i = do
              node <- expect (Wire.lookupGraphNode graph i)
              case node of
                Wire.GText text -> pure (H.unpack text)
                _ -> fail "lost symbol node"
        texts <- mapM textAt [0,2,3]
        need "symbol consumption changed physical IDs"
          (Wire.graphRoots graph == [0,1,0,2,3] && texts == ["β","a\NUL",""])
  plan <- expect (Wire.prepareGraphPlan Wire.defaultLimits values)
  expect (Wire.realizeGraphPlan plan) >>= observed
  wire <- Wire.encode Wire.defaultLimits 7 values >>= expect
  Wire.decodeGraph Wire.defaultLimits 7 wire >>= expect >>= observed
  -- Reuse a constructor after its first possible slot has left the
  -- writer's active page. A second parent sharing the newest child must
  -- remain distinct even though its tag and arity also match.
  let a = Wire.VInt 0
      b = Wire.VInt 1
      parent = Wire.VNode 7 [b,a,b,a,a]
      other = Wire.VNode 7 [b,a,b,a,b]
      roots = [a,b,parent] ++ map Wire.VInt [2..70] ++ [other,parent,other]
  bytes <- Wire.encode Wire.defaultLimits 7 roots >>= expect
  graph <- Wire.decodeGraph Wire.defaultLimits 7 bytes >>= expect
  need "distant parent index changed canonical wire order"
    (Wire.graphRoots graph == [0..71] ++ [72,2,72])

-- A repeated column must preserve the full occurrence budget and the
-- first-use ordering of every distinct label, including a late miss.
columnChecks :: IO ()
columnChecks = do
  let expect (T.Left message) = fail (H.unpack message)
      expect (T.Right value) = pure value
      one = Wire.VInt 1
      sample = [one,Wire.VNode 7 [],Wire.VNode 7 [one]]
      block = concat (replicate 20 sample)
      indexes = concat (replicate 20 [0,1,2])
      rows = block ++ [Wire.VNode 7 [Wire.VInt 2]] ++ block
      -- The root, two blocks of 20 x (1+1+2), and a two-node miss.
      budget = 163
      encode work values = Wire.planRootBounded Wire.defaultLimits work [Wire.VNode 1 values]
  (Wire.Tables _ entries roots _ _ _ edges, used) <- expect (encode budget rows)
  need "column occurrence accounting changed" (used == budget && edges == 123)
  case entries of
    [Wire.EInt 1, Wire.ENode 7 [], Wire.ENode 7 [0], Wire.EInt 2, Wire.ENode 7 [3], Wire.ENode 1 targets] ->
      need "column label order changed" (roots == [5] && targets == indexes ++ [4] ++ indexes)
    _ -> fail "column interned a different physical table"
  case encode (budget - 1) rows of
    T.Left message -> need "column work diagnostic changed" (H.unpack message == "binary expanded-work limit exceeded")
    T.Right _ -> fail "column bypassed occurrence budget"
  case encode 200 (block ++ [Wire.VNode (-1) (error "forced invalid tag's children")]) of
    T.Left message -> need "column tag diagnostic changed" (H.unpack message == "binary constructor tag out of range")
    T.Right _ -> fail "column admitted an invalid tag"
  -- A long run mixes indexed and out-of-range integers, two labels on
  -- one child, and a late failure after the directories are in use.
  let high = Wire.VInt 1024
      low = Wire.VInt (-511)
      start = [one, high, low, Wire.VNode 7 []]
      stripe = [one, high, low, Wire.VNode 7 [one], Wire.VNode 8 [one], Wire.VNode 7 [high]]
      long = start ++ concat (replicate 300 stripe)
      charged = 1 + 4 + 300 * 9
  (Wire.Tables _ table roots2 _ _ _ edges2, used2) <- expect (encode charged long)
  case last table of
    Wire.ENode 1 targets -> need "dense column collisions changed work or identity"
      (used2 == charged && edges2 == 1807 && roots2 == [7] &&
       targets == [0,1,2,3] ++ concat (replicate 300 [0,1,2,4,5,6]))
    _ -> fail "missing dense column"
  case encode (charged - 1) long of
    T.Left message -> need "dense column lost occurrence budget" (H.unpack message == "binary expanded-work limit exceeded")
    T.Right _ -> fail "dense column bypassed occurrence budget"
  case encode (charged + 2) (long ++ [Wire.VNode (-1) (error "forced late invalid tag's children")]) of
    T.Left message -> need "dense column tag diagnostic changed" (H.unpack message == "binary constructor tag out of range")
    T.Right _ -> fail "dense column admitted an invalid tag"

-- Traverse both sides of the small-tag boundary. The outer node visits
-- eight values and stores five edges. Its pair contributes two edges.
-- Repeated roots consume another five visits with both tables already full.
pendingTaskChecks :: IO ()
pendingTaskChecks = do
  let small = Wire.VNode 127 []
      large = Wire.VNode 128 []
      pair = Wire.VNode 42 [small,large]
      outer = Wire.VNode 7 [small,large,pair,small,large]
      roots = [outer,small,large,pair]
      limits = Wire.Limits 1024 0 0 0 4 7 3 8
      plan = Wire.planRootBounded limits
  case plan 13 roots of
    T.Right (Wire.Tables [] [Wire.ENode 127 [], Wire.ENode 128 [], Wire.ENode 42 [0,1],
                             Wire.ENode 7 [0,1,2,0,1]] [3,0,1,2] 0 4 4 7, 13) -> pure ()
    T.Left message -> fail (H.unpack message)
    _ -> fail "pending tasks changed node order, physical counts or work"
  forM_ [126,129] $ \tag ->
    case plan 15 (roots ++ [Wire.VNode tag [], error "forced root after failed nullary close"]) of
      T.Left message -> need "nullary miss changed first failure"
        (H.unpack message == "binary node count limit exceeded")
      T.Right _ -> fail "nullary miss bypassed node limit"

-- Alternate unary and binary closes down to the actual codec depth
-- boundary. Only one integer and one constructor per level are distinct.
deepPlanChecks :: IO ()
deepPlanChecks = do
  let depth = Wire.maxDepth Wire.defaultLimits
      leaf = Wire.VInt 0
      wrap n child = if even n then Wire.VNode 8 [child] else Wire.VNode 9 [leaf,child]
      term = foldr wrap leaf [1..depth-1]
      edges = depth - 1 + depth `div` 2
      plan value = Wire.planRootBounded Wire.defaultLimits (edges + 2) [value]
  case plan term of
    T.Left message -> fail (H.unpack message)
    T.Right (Wire.Tables _ _ roots _ count _ actualEdges, work) ->
      need "deep binary scheduling changed shape or budget"
        (roots == [depth - 1] && count == depth && actualEdges == edges && work == edges + 1)
  case plan (Wire.VNode 8 [term]) of
    T.Left message -> need "deep scheduling changed depth diagnostic"
      (H.unpack message == "binary graph depth limit exceeded")
    T.Right _ -> fail "deep scheduling bypassed codec depth limit"

slotChecks :: IO ()
slotChecks = do
  let row n k = Json.Object [("slot", Json.num n), ("key", Json.String k), ("type", Json.String "Int")]
      valid rows = Native.validSlots (Json.Array rows)
  need "empty native slot inventory rejected" (valid [])
  need "sorted native slots rejected" (valid [row 0 "a", row 1 "aa", row 2 "b"])
  forM_ [[row 0 ""], [row 1 "a"], [row 0 "a", row 1 "a"], [row 0 "b", row 1 "a"]] $ \rows ->
    need "invalid native slots admitted" (not (valid rows))

jsonChecks :: IO ()
jsonChecks = do
  let fields = [("z", Json.String "中\r\t\"\\"), ("a", Json.Array [Json.empty, Json.num 1, Json.Null])]
      expected = "{\"a\":[{},1,null],\"z\":\"中\\u000d\\u0009\\\"\\\\\"}"
      value = Json.Object fields
  need "contract JSON lost its sorted order or byte escaping" (Json.render value == expected)
  need "JSON comparison became sensitive to key order" (Json.equal value (Json.Object (reverse fields)))
  need "JSON comparison collapsed distinct numeric spellings" (not (Json.equal (Json.num 1) (Json.Number "1.0")))
  need "canonical fallback changed for raw numbers" (Json.equal (Json.Number "true") (Json.Boolean True))
  case Json.parse expected of
    T.Left message -> fail (H.unpack message)
    T.Right parsed -> need "contract JSON changed after parsing" (Json.equal parsed value)
  case Json.parse "{\"k\":1,\"k\":1}" of
    T.Left message -> need "duplicate key diagnostic changed" (H.unpack message == "duplicate JSON key: k")
    T.Right _ -> fail "accepted duplicate JSON keys"

-- Multiple dependents reuse the same admitted direct-worker projection.
-- Keep the exact array bytes, including quoted keys and absent providers.
providerChecks :: Build.Builder -> P.String -> IO ()
providerChecks worker dir = do
  let choice name k =
        let exports = Json.Array [Json.Object [("slot",Json.num 0), ("key",Json.String k)]]
            direct = Json.Array [Json.Object [("slot",Json.num 0), ("arity",Json.num 2),
                                 ("strict_order",Json.Array [Json.num 1, Json.num 0])]]
            contract = Json.Object [("exports",exports), ("direct_workers",direct)]
        in Json.Object [("status",Json.String "eligible"), ("crate_id",Json.String name),
                        ("identity",Json.String "symbol"), ("contract",contract)]
      a = choice "a" "q\"中"
      b = choice "b" "r\\s"
      unavailable = Json.Object [("status",Json.String "unavailable")]
      projected = Build.nativeSelection a
      inputs = Json.Object [("target",Json.String "tools"), ("closure",Json.String "hash")]
      key = "native"
      entry = Build.CachedNative key inputs projected
      load = Build.cachedNativeSelectionWith worker dir
      expectMiss action = do
        result <- action
        case result of
          T.Left message -> need "native cache miss diagnostic changed" (message == "no cached native object")
          T.Right _ -> fail "native projection escaped its checked cache key"
  forM_ [[], [unavailable], [a], [a, unavailable,b], [b,a], [choice "a" "changed", b]] $ \rows -> do
    expected <- Build.directProvidersDigest (Build.directProvidersFromChoices rows)
    actual <- Build.selectionProvidersDigest (map Build.nativeSelection rows)
    need "native provider digest changed" (Json.equal expected actual)
  -- The consumer's object key tracks the bytes, owning crate and checked
  -- interface. The retained-emission proof must still bind the actual path.
  let pin owner path content iface =
        Json.Object [(owner, Json.Object [("path",Json.String path), ("sha256",Json.String content),
                                         ("interface_sha256",Json.String iface)])]
      original = pin "a" "direct/u" "body" "iface"
      relocated = pin "a" "llvm/u" "body" "iface"
  before <- Build.unfoldingTablesDigest original
  after <- Build.unfoldingTablesDigest relocated
  need "relocating identical unfolding bytes invalidated consumer" (Json.equal before after)
  exact <- Build.requestPinsDigest original
  moved <- Build.requestPinsDigest relocated
  need "staging proof lost provider path" (not (Json.equal exact moved))
  forM_ [pin "b" "direct/u" "body" "iface", pin "a" "direct/u" "changed" "iface",
         pin "a" "direct/u" "body" "changed", Json.Null] $ \changed -> do
    other <- Build.unfoldingTablesDigest changed
    need "unfolding content escaped consumer key" (not (Json.equal before other))
  T.Just slot <- pure (Build.cacheSlot worker)
  T.Just (Build.ScheduleCache d j i c s _ v) <- P.stToIO (P.readSTArray slot 0)
  P.stToIO (P.writeSTArray slot 0 (T.Just (Build.ScheduleCache d j i c s (M.singleton dir entry) v)))
  hit <- load key inputs "symbol"
  case hit of
    T.Left message -> fail (H.unpack message)
    T.Right found -> need "lost admitted native projection" (Json.equal a (Build.selectedNative found))
  expectMiss (load "new" inputs "symbol")
  expectMiss (load key (Json.set "target" (Json.String "new-tools") inputs) "symbol")
  expectMiss (load key (Json.set "closure" (Json.String "new-hash") inputs) "symbol")
  expectMiss (load key inputs "different-symbol")
  Build.evictCachePrefix worker (H.literal (H.unpack dir ++ "-unrelated"))
  stillHit <- load key inputs "symbol"
  case stillHit of
    T.Left message -> fail (H.unpack message)
    T.Right found -> need "unrelated prefix evicted admitted native projection" (Json.equal a (Build.selectedNative found))
  Build.evictCachePrefix worker dir
  expectMiss (load key inputs "symbol")
  let depDir = H.literal (H.unpack dir ++ "-dep")
      depInputs = Json.set "checked_closure" (Json.Object [(H.literal (H.unpack depDir ++ "/unit.mlfci"), Json.String "digest")]) inputs
      depEntry = Build.CachedNative key depInputs projected
  T.Just (Build.ScheduleCache d2 j2 i2 c2 s2 _ v2) <- P.stToIO (P.readSTArray slot 0)
  P.stToIO (P.writeSTArray slot 0 (T.Just (Build.ScheduleCache d2 j2 i2 c2 s2 (M.singleton dir depEntry) v2)))
  Build.evictCachePrefix worker (H.literal (H.unpack depDir ++ "-other"))
  depHit <- load key depInputs "symbol"
  case depHit of
    T.Left message -> fail (H.unpack message)
    T.Right found -> need "unrelated prefix evicted closure-bound native projection" (Json.equal a (Build.selectedNative found))
  Build.evictCachePrefix worker depDir
  expectMiss (load key depInputs "symbol")

-- Producer and downstream actions share a ScheduleCache within one build pass.
-- In-place unit.o content changes or stray files in a cached native directory
-- must still fail validation before finish and evict the stale directory entry.
sharedCacheTamperChecks :: FilePath -> IO ()
sharedCacheTamperChecks rootDir = do
  let cacheRoot = rootDir ++ "/shared-direct-cache"
      target = Target.TargetLinuxX86_64
      targetObj = Json.Object [("target_triple", Json.String (Target.targetTriple target))]
      tools = Json.Object [("native-crate-target", targetObj)]
      cfg = Json.Object [("backend", Json.String "mlf-ncg"), ("cache-dir", Json.String (H.literal cacheRoot))]
      owner = "dep/0.1.0/library"
      directInputs =
        Json.Object
          [ ("crate_id", Json.String owner),
            ("target", targetObj),
            ("codegen", Build.objectFormatFor target)
          ]
      writeText p txt = do
        bs <- P.byteArrayFromString txt
        err <- P.writeByteFileOrError p bs
        need "shared cache tamper fixture write failed" (H.unpack err == "")
  createDirectory cacheRoot
  worker <- Build.isolateBuffered (Build.Builder (error "unused package graph") cfg (H.literal rootDir) tools Json.empty) (H.literal rootDir)
  key <- Build.fingerprint worker (Json.Object [("kind", Json.String Build.nativeLibraryKind), ("inputs", directInputs)])
  sym <- Build.nativeSymbol worker owner
  let artDirStr = cacheRoot ++ "/" ++ H.unpack key
      artDir = H.literal artDirStr
      objPath = H.literal (artDirStr ++ "/unit.o")
      natPath = H.literal (artDirStr ++ "/native.json")
      conPath = H.literal (artDirStr ++ "/contract.json")
      unfPath = H.literal (artDirStr ++ "/unfoldings.mlfu")
      stampPath = H.literal (artDirStr ++ "/artifact.json")
      strayPath = H.literal (artDirStr ++ "/stray.tmp")
  createDirectory artDirStr
  writeText objPath "direct-object-v1"
  writeText natPath "{}"
  writeText conPath "{}"
  writeText unfPath "unfoldings"
  objHash <- P.fileDigest objPath
  natHash <- P.fileDigest natPath
  conHash <- P.fileDigest conPath
  unfHash <- P.fileDigest unfPath
  let filesObj =
        Json.Object
          [ ("contract.json", Json.String conHash),
            ("native.json", Json.String natHash),
            ("unfoldings.mlfu", Json.String unfHash),
            ("unit.o", Json.String objHash)
          ]
      stampDoc = Json.Object [("key", Json.String key), ("inputs", directInputs), ("files", filesObj)]
      row =
        Json.Object
          [ ("status", Json.String "eligible"),
            ("crate_id", Json.String owner),
            ("identity", Json.String sym),
            ("contract", Json.Object [])
          ]
      actionResult =
        Json.Object
          [ ("kind", Json.String Build.nativeLibraryKind),
            ("key", Json.String key),
            ("artifact", Json.String artDir),
            ("receipt", Json.String stampPath),
            ("crate_id", Json.String owner),
            ("identity", Json.String sym),
            ("status", Json.String "eligible"),
            ("inputs", directInputs),
            ("files", filesObj),
            ("cached", Json.Boolean True),
            ( "builds",
              Json.Array
                [ Json.Object
                    [ ("kind", Json.String Build.nativeLibraryKind),
                      ("key", Json.String key),
                      ("cached", Json.Boolean True)
                    ]
                ]
            )
          ]
  Json.write stampPath stampDoc
  T.Just slot <- pure (Build.cacheSlot worker)
  let seedSharedCache =
        let digests =
              M.fromList
                P.compareString
                [(objPath, objHash), (natPath, natHash), (conPath, conHash), (unfPath, unfHash)]
            jsons = M.singleton stampPath stampDoc
            natives = M.singleton artDir (Build.CachedNative key directInputs (Build.nativeSelection row))
            validObjs = M.singleton objPath (Target.targetName target, objHash)
         in P.stToIO (P.writeSTArray slot 0 (T.Just (Build.ScheduleCache digests jsons M.empty M.empty M.empty natives validObjs)))
      assertEvicted label = do
        T.Just (Build.ScheduleCache d j _ _ _ n v) <- P.stToIO (P.readSTArray slot 0)
        need (label ++ ": digests retained evicted object") (case M.lookup P.compareString objPath d of T.Nothing -> True; _ -> False)
        need (label ++ ": jsons retained evicted stamp") (case M.lookup P.compareString stampPath j of T.Nothing -> True; _ -> False)
        need (label ++ ": natives retained evicted dir") (case M.lookup P.compareString artDir n of T.Nothing -> True; _ -> False)
        need (label ++ ": validObjs retained evicted object") (case M.lookup P.compareString objPath v of T.Nothing -> True; _ -> False)
  seedSharedCache
  strictHit <- Build.strictValidNativeArtifact worker key directInputs sym artDir
  need "shared ScheduleCache baseline strictValidNativeArtifact rejected valid direct object" strictHit
  actionHit <- Build.cachedValidActionResult worker actionResult
  need "shared ScheduleCache baseline cachedValidActionResult rejected valid direct object" actionHit
  -- In-place unit.o tamper with identical directory inventory must fail before finish.
  writeText objPath "direct-object-tampered"
  strictAfterTamper <- Build.strictValidNativeArtifact worker key directInputs sym artDir
  need "strictValidNativeArtifact accepted tampered unit.o on shared ScheduleCache" (not strictAfterTamper)
  assertEvicted "strict tamper"
  seedSharedCache
  actionAfterTamper <- Build.cachedValidActionResult worker actionResult
  need "cachedValidActionResult accepted tampered unit.o on shared ScheduleCache" (not actionAfterTamper)
  assertEvicted "action tamper"
  -- Restored unit.o plus a stray file in the cached directory must also fail and evict.
  writeText objPath "direct-object-v1"
  writeText strayPath "stray"
  seedSharedCache
  strictAfterStray <- Build.strictValidNativeArtifact worker key directInputs sym artDir
  need "strictValidNativeArtifact accepted stray file on shared ScheduleCache" (not strictAfterStray)
  assertEvicted "strict stray"
  seedSharedCache
  actionAfterStray <- Build.cachedValidActionResult worker actionResult
  need "cachedValidActionResult accepted stray file on shared ScheduleCache" (not actionAfterStray)
  assertEvicted "action stray"
  removeFile (H.unpack strayPath)

-- Load actual metadata through the normal reader, including a pre-admitted
-- dependency and a repeated root after the diamond has been traversed.

graphChecks :: FilePath -> IO ()
graphChecks scratch = bracket (createDirectory scratch >> canonicalizePath scratch) removeDirectoryRecursive $ \dir -> do
  let file name = H.literal (dir ++ "/" ++ name ++ ".mlfci")
      iface name deps = Artifact.CrateInterface (H.literal name) deps [] [] [] [] [] [] [] [] "" "object" [] Modules.emptyFrontendMetadata
      save name value = do
        published <- Artifact.publishMetadata (file name) value
        case published of
          T.Left message -> fail (H.unpack message)
          T.Right (Artifact.PublishedMetadata bytes admission) -> do
            decoded <- Wire.decodeGraph Wire.defaultLimits 3 bytes
            case decoded of
              T.Left message -> fail (H.unpack message)
              T.Right _ -> need "binary graph metadata changed its interface"
                (observe admission == Right (H.unpack (Artifact.encodeInterface value)))
      dep name value = (Artifact.crateId value, file name, Artifact.semanticFingerprint value)
      load done names = do
        result <- Artifact.loadGraph [] done (map file names)
        pure $ case result of
          T.Left message -> Left (H.unpack message)
          T.Right rows -> Right (map fst rows)
      seed = iface "seed" []
      leaf = iface "leaf" [dep "seed" seed]
      left = iface "left" [dep "leaf" leaf]
      right = iface "right" [dep "leaf" leaf]
      root = iface "root" [dep "left" left, dep "right" right]
      loaded = Artifact.LoadedInterfaces (T.Set (M.singleton (file "seed") ()))
        (M.singleton "seed" (Artifact.dependencyContract seed)) [(file "seed",seed)]
      Artifact.LoadedInterfaces _ _ done = loaded
  mapM_ (uncurry save) [("seed",seed),("leaf",leaf),("left",left),("right",right),("root",root)]
  order <- load done ["root","left"]
  need "dependency graph changed seeded postorder or duplicated a shared path"
    (order == Right (map file ["seed","leaf","left","right","root"]))
  let inventory = [seed, leaf, left, right, root]
      resolve = Artifact.openInterfaceDependencies inventory
      names result = case result of
        T.Left message -> Left (H.unpack message)
        T.Right rows -> Right (map (H.unpack . Artifact.crateId) rows)
      changed = Artifact.CrateInterface "leaf" [dep "seed" seed] ["Leaf"]
        [("Leaf", [])] [("Leaf", [])] [] [] [] [] [] "" "object" [] Modules.emptyFrontendMetadata
  -- Preserve the first admitted edge's lazy digest when extending a graph.
  -- A later edge must still present its own contract, and a new traversal
  -- over the same files must observe a replacement even in the same plan.
  prelude <- Artifact.newPlanPrelude
  let readRows = Artifact.loadGraphWithPreludeContracts (T.Just prelude) M.empty []
      staleRight = iface "right" [("leaf", file "leaf", "stale")]
      expectStale owner result = case result of
        T.Left message -> need "wrong dependency rejected after retaining a digest"
          (H.unpack message == "stale crate dependency interface: " ++ owner ++ " requires a different leaf; recompile " ++ owner)
        T.Right _ -> fail "accepted a stale dependency after retaining a digest"
  T.Right firstRows <- readRows [] [file "left"]
  T.Right allRows <- readRows firstRows [file "root"]
  need "retained contract rows differ from independently computed digests"
    (map (snd . snd) allRows == map Artifact.semanticFingerprint inventory &&
     Right (map fst (Artifact.contractInterfaces allRows)) == order)
  save "right" staleRight
  readRows firstRows [file "root"] >>= expectStale "right"
  save "right" right
  save "leaf" changed
  readRows [] [file "root"] >>= expectStale "left"
  save "leaf" leaf
  T.Right restoredRows <- readRows [] [file "root"]
  need "a rejected graph poisoned a later admission" (map (snd . snd) restoredRows == map (snd . snd) allRows)
  let plain = Build.Builder (error "unused package graph") Json.empty (H.literal dir) Json.empty Json.empty
  worker <- Build.isolateBuffered plain (H.literal dir)
  providerChecks worker (H.literal (dir ++ "/absent-native"))
  sharedCacheTamperChecks dir
  let cached = do
        result <- Build.cachedLoadInterfaces worker [file "root"]
        pure $ case result of
          T.Left message -> Left (H.unpack message)
          T.Right rows -> Right (map fst rows)
  initial <- cached
  need "schedule cache changed graph order" (initial == order)
  -- File-based codegen must retain all admitted paths in this diamond,
  -- then re-read a provider before accepting a pin on that snapshot.
  T.Right () <- Artifact.writeObjectEither (H.literal (dir ++ "/root")) (Artifact.makeObject root [])
  T.Right (snapshots,(rows,_)) <- Codegen.loadNativeFileSnapshot (file "root")
  need "native file admission omitted a checked snapshot"
    (M.size snapshots == 5 && all (\(path,_) -> M.member P.compareString path snapshots) rows)
  let verifyLeaf = Native.headerProofWith snapshots (file "leaf",leaf)
  (_, verified) <- verifyLeaf
  digest <- P.fileDigest (file "leaf")
  case verified of
    T.Right actual -> need "retained proof changed the physical file digest" (actual == digest)
    T.Left message -> fail (H.unpack message)
  save "leaf" changed
  (_, changedPin) <- verifyLeaf
  case changedPin of
    T.Left message -> need "changed native pin lost the interface mismatch diagnostic"
      (H.unpack message == "checked interface changed during native admission: " ++ H.unpack (file "leaf"))
    T.Right _ -> fail "native pin accepted a valid but different interface"
  Build.evictCachePrefix worker (file "leaf")
  stale <- cached
  need "schedule cache retained an evicted dependency fingerprint"
    (stale == Left "stale crate dependency interface: left requires a different leaf; recompile left")
  save "leaf" leaf
  Build.evictCachePrefix worker (file "leaf")
  restored <- cached
  need "schedule cache retained a rejected edge" (restored == order)
  need "sibling leaked into the selected dependency closure"
    (names (resolve left) == Right ["seed", "leaf"])
  need "reusing supplied interfaces changed diamond postorder"
    (names (resolve root) == Right ["seed", "leaf", "left", "right"])
  need "supplied root mismatch overlooked after a successful read"
    (names (resolve changed) == Left "open crate supplied root metadata mismatch")
  let reordered = iface "root" [dep "right" right, dep "left" left]
  need "canonical root comparison lost its normalization fallback"
    (names (resolve reordered) == Right ["seed", "leaf", "right", "left"])
  -- Root comparison may normalize dependencies, but the metadata digest
  -- preserves the original field order. Reuse needs the exact wire shape.
  receipt <- Artifact.newDependencyReceipt
  let retained = M.singleton "root" receipt
      checkDigest value = do
        T.Right expected <- Artifact.publicDependencyMetadata value
        T.Right actual <- Artifact.dependencyMetadataUsing retained value
        need "dependency receipt did not match the ordered fields" (expected == actual)
        pure actual
  first <- checkDigest root
  again <- checkDigest root
  different <- checkDigest reordered
  original <- checkDigest root
  need "dependency order did not invalidate metadata" (first == again && different /= first && original == first)
  -- Raw imports do not carry the inventory reader's validation. A bad
  -- contract must still fail before the empty object can be decoded.
  bytes <- P.newByteArray 0 0
  raw <- Artifact.decodeOpenObject bytes left (T.Right [changed])
  case raw of
    T.Left message -> need "raw open reader skipped root dependency admission"
      (H.unpack message == "stale crate dependency interface: left requires a different leaf; recompile left")
    T.Right _ -> fail "raw open reader accepted stale imports"
  need "a new inventory reused the previous leaf fingerprint"
    (names (Artifact.openInterfaceDependencies [seed, changed, left] left) ==
      Left "stale crate dependency interface: left requires a different leaf; recompile left")
  need "invalid disconnected header escaped inventory admission"
    (names (Artifact.openInterfaceDependencies (iface "" [] : inventory) root) ==
      Left "incomplete crate metadata")
  need "an independent root escaped validation"
    (names (resolve (iface "" [])) == Left "incomplete crate metadata")
  -- Native providers contribute headers without a synthetic object. A
  -- shared leaf still has to satisfy the second provider's required ABI.
  let staleRight = iface "right" [("leaf", file "leaf", "obsolete")]
  case Artifact.envelopePrepareObjectInputs [seed, leaf, left, staleRight] [] ["left", "right"] True of
    T.Left message -> need "native dependency check lost second-edge rejection"
      (H.unpack message == "stale crate dependency interface: right requires a different leaf; recompile right")
    T.Right _ -> fail "native dependency check accepted a stale second edge"
  save "leaf" (iface "leaf" [dep "root" root])
  cycleResult <- load done ["root"]
  need "metadata cycle lost the active path order"
    (cycleResult == Left ("cyclic crate metadata paths: " ++
      intercalate " -> " (map (H.unpack . file) ["root","left","leaf","root"])))
  save "left" seed
  duplicate <- load done ["left"]
  need "different metadata paths were accepted for a completed crate identity"
    (duplicate == Left "duplicate crate identity from different metadata paths: seed")

-- Compile independent targets against the actual binary Prelude in a single
-- plan. The sentinel makes a second decode distinguishable from snapshot reuse.
planPreludeChecks :: FilePath -> IO ()
planPreludeChecks scratch = bracket (createDirectory scratch >> canonicalizePath scratch) removeDirectoryRecursive $ \dir -> do
  let path name = H.literal (dir ++ "/" ++ name)
      file = path "builtin.mlfci"
      source = path "Fixture.emlf"
      save bytes = P.writeByteFileOrError file bytes >>= \err -> need "failed to write test Prelude" (H.unpack err == "")
      succeed action = action >>= \r -> case r of
        T.Left msg -> fail (H.unpack msg)
        T.Right v -> pure v
  bytes <- succeed (Literal.openCompilerImage Builtin.interfaceOctets)
  save bytes
  writeFile (H.unpack source) "module Fixture where\nvalue = 42\n"
  compiler <- Session.compilerImageDigest
  prelude@(Artifact.PlanPrelude slot) <- Artifact.newPlanPrelude
  let compileWith memory name = do
        let spec = path (name ++ ".spec")
            body = Separate.pack ["MLF-CRATE-1",H.literal name,"","true",
                    Separate.pack [Separate.pack ["Fixture",source]],Separate.pack [file],
                    path (name ++ ".cache"),path "builtin"]
        P.writeFile spec body
        Session.compileSpecFileRetainedInPlan (Session.PlanInputs compiler M.empty memory)
          False (\_ -> fail "explicit Prelude unexpectedly required installation") spec (path name)
      compile = compileWith prelude
      failure action = action >>= \r -> case r of
        T.Left msg -> pure (H.unpack msg)
        T.Right _ -> fail "expected dependency admission to fail"
  original <- succeed (compile "first")
  other <- succeed (compile "second")
  -- A retained compilation uses the same checked contracts as standalone
  -- compilation, including on the second root with a repeated import.
  let replay session name = Session.compileInSession session False
        (\_ -> fail "explicit Prelude unexpectedly required installation")
        (path (name ++ ".spec")) (path ("retained-" ++ name))
      objectBytes compiled = case Session.compiledObject compiled of
        Artifact.OpenCrateObject _ package -> Open.packageBytes package
        _ -> error "retained source did not produce an open object"
      compareObjects before after = P.byteArrayEqual (objectBytes before) (objectBytes after)
        >>= need "retaining metadata changed the published object"
  session <- Session.newRetainedSession
  retained <- succeed (replay session "first")
  compareObjects original retained
  next <- Session.recordCompiled True session (path "retained-first.mlfci") retained
  succeed (replay next "second") >>= compareObjects other
  snapshot <- P.stToIO (P.readSTArray slot 0)
  case M.lookup P.compareString file snapshot of
    T.Just (Artifact.PublishedMetadata observed (T.Right iface)) -> do
      equal <- P.byteArrayEqual bytes observed
      need "plan did not capture the bytes of the admitted Prelude"
        (equal && H.unpack (Artifact.crateId iface) == H.unpack Artifact.builtinCrateIdentity)
      P.stToIO (P.writeSTArray slot 0 (M.insert P.compareString file (Artifact.PublishedMetadata observed (T.Left "retained plan Prelude")) snapshot))
    _ -> fail "plan did not retain its first builtin admission"
  let sentinel = H.unpack file ++ ": retained plan Prelude"
  failure (compile "unchanged") >>= need "plan decoded the unchanged Prelude again" . (== sentinel)
  altered <- succeed (Literal.openCompilerImage Builtin.interfaceOctets)
  first <- P.readByteArray altered 0
  P.writeByteArray altered 0 (if first == 0 then 1 else 0)
  save altered
  ordinary <- failure (Artifact.readInterface file)
  failure (compile "modified") >>= need "plan reused a same-length modified Prelude" . (== ordinary)
  failure (replay next "second") >>= need "retained metadata reached a corrupt import" . (== ordinary)
  save bytes
  succeed (replay next "second") >>= compareObjects other
  failure (compile "restored") >>= need "plan did not recognize the restored bytes" . (== sentinel)
  removeFile (H.unpack file)
  fresh <- Artifact.newPlanPrelude
  let missing action = catch (failure action) (\(H.HostError message) -> pure message)
  expected <- missing (compileWith fresh "missing-fresh")
  actual <- missing (compile "missing")
  need "plan changed the ordinary missing-file diagnostic" (actual == expected)

-- Run against the real environment lookup, restoring the caller even on failure.
reusePolicyChecks :: IO ()
reusePolicyChecks = do
  let auditFlags = ["MLF_QUERY_SEMANTIC_AUDIT", "MLF_RENAME_AUDIT", "MLF_QUERY_PROFILE"]
      failpoint = "MLF_QUERY_FAILPOINT"
      profile = "MLF_CRATE_PROFILE"
      flags = profile : failpoint : auditFlags
      check label mode verify expected = do
        policy <- Session.reusePolicy mode verify
        let actual = case policy of Session.Ordinary -> False; Session.TryGeneration -> True
        need ("wrong checked reuse policy: " ++ label) (actual == expected)
      restore values = forM_ (zip flags values) $ \(name, value) -> maybe (unsetEnv name) (setEnv name) value
  bracket (mapM lookupEnv flags) restore $ \_ -> do
    mapM_ unsetEnv flags
    check "default" Session.Incremental False True
    check "direct" Session.NonIncremental False False
    check "ICH" Session.Incremental True False
    check "conflict" Session.NonIncremental True False
    forM_ flags $ \name -> do
      forM_ ["", "0", "1", "other"] $ \value -> do
        setEnv name value
        let eligible = if name == failpoint || name == profile then null value else value /= "1"
        check (name ++ "=" ++ value) Session.Incremental False eligible
      unsetEnv name

checkedInputChecks :: FilePath -> IO ()
checkedInputChecks dir = do
  -- Fully unwind a deep chain before consulting active/seen at the
  -- second root. A lazy series of deletes or inserts overflows small stacks.
  let chain = map (H.literal . show) [1 .. 16384 :: Int]
      paths = chain ++ ["second"]
      edges = [] : map (:[]) (init chain) ++ [[head chain]]
      roots = [last chain, "second"]
  need "deep dependency closure rejected" (Session.orderedClosure roots paths edges)
  need "unreachable second root accepted" (not (Session.orderedClosure [last chain] paths edges))
  let path name = H.literal (dir ++ "/" ++ name)
      specFile = path "inputs.spec"
      a = path "./Alpha.emlf"
      b = path "Beta.emlf"
      dependency = path "./builtin.mlfci"
      source name value = "module " ++ name ++ " where\n-- \955\nf = " ++ value ++ "\n"
      manifest = Separate.pack ["MLF-CRATE-1", "inputs", "", "true",
        Separate.pack [Separate.pack ["Beta", b], Separate.pack ["Alpha", a]],
        Separate.pack [dependency], path "unopened-cache", path "builtin"]
      succeed action = action >>= \r -> case r of
        T.Left msg -> fail (H.unpack msg)
        T.Right v -> pure v
      stamps = map (\(Crate.SourceStamp name raw canonical digest) ->
        map H.unpack [name, raw, canonical, digest])
      expected name raw = do
        canonical <- H.unpack <$> P.canonicalPath raw
        digest <- P.fileDigest raw
        pure [name, H.unpack raw, canonical, H.unpack digest]
      names = map (H.unpack . Modules.moduleIdentity)
  -- Decoding does not require existing sources and preserves the exact spec text.
  P.writeFile specFile manifest
  Crate.SpecRead spec text <- succeed (Crate.readSpec specFile)
  need "readSpec lost original framing" (P.eqString text manifest)
  let paths = Crate.specSources spec
  need "spec order" (map (H.unpack . fst) paths == ["Alpha", "Beta"])
  absent <- Crate.probeSources spec
  need "probe did not reject the first missing source" (case absent of
    T.Left msg -> H.unpack msg == "crate source does not exist: " ++ H.unpack a
    _ -> False)
  P.writeFile b (H.literal (source "Beta" "2"))
  P.writeFile a (H.literal (source "Alpha" "1"))
  observationChecks specFile (path "inputs") manifest a
  want <- sequence [expected "Alpha" a, expected "Beta" b]
  probe <- succeed (Crate.probeSources spec)
  need "probe source order, path or digest" (stamps probe == want)
  (ordinary, T.Nothing) <- succeed (Crate.loadSourcesObserved False "inputs" paths)
  (observed, T.Just actual) <- succeed (Crate.loadSourcesObserved True "inputs" paths)
  need "observed source order or parser bytes"
    (names ordinary == ["Alpha", "Beta"] && names observed == names ordinary && stamps actual == want)
  P.writeFile a (H.literal (source "Alpha" "3"))
  changed <- succeed (Crate.probeSources spec)
  revised <- sequence [expected "Alpha" a, expected "Beta" b]
  need "equal-length edit was ignored" (revised /= want && stamps changed == revised)
  removeFile (H.unpack specFile)
  (updated, parsed, deps, T.Just current) <-
    succeed (Crate.loadDecodedSpec True (pure . T.Right) spec)
  canonical <- H.unpack <$> P.canonicalPath dependency
  need "decoded spec lost canonical dependency or used the old probe"
    (map H.unpack deps == [canonical] && map H.unpack (Crate.specDependencies updated) == [canonical]
      && names parsed == names ordinary && stamps current == stamps changed)
  -- A valid digest does not admit a mismatched module. Dependency effects
  -- still run, but the first source diagnostic must win over both later errors.
  P.writeFile specFile manifest
  P.writeFile a (H.literal (source "Wrong" "3"))
  _ <- succeed (Crate.probeSources spec)
  removeFile (H.unpack b)
  called <- newIORef False
  let load _ = writeIORef called True >> pure (T.Left "dependency error")
  result <- Crate.loadSpecFile load specFile
  readIORef called >>= need "dependency loading skipped on source error"
  need "wrong error precedence in loadSpecFile" (case result of
    T.Left msg -> H.unpack msg == "crate source declares Wrong, expected Alpha"
    _ -> False)

-- The result of an unsuccessful read must travel through Either on both
-- hosts. A padded frame is legal in decodeSpec and canonicalizes away.
observationChecks :: P.String -> P.String -> P.String -> P.String -> IO ()
observationChecks file prefix raw source = do
  let succeed action = action >>= eitherMLF
      eitherMLF result = case result of
        T.Left e -> fail (H.unpack e)
        T.Right value -> pure value
      local = succeed (Session.observeLocal file prefix)
      rules = Session.ObservationRules "tool" "builtin" "checked" "compat"
      choice = Session.SourceChoice True "" "source"
      dep path semantic digest = Session.DependencyInput "unit" semantic "full" path 10 digest [("p","/p","x")]
      graph path semantic digest = Session.DependencyInputs Session.ProvidedBuiltin
        [("unit",path),("p","/p")] [Session.DependencyInput "p" "x" "meta" "/p" 1 "pbytes" [],dep path semantic digest]
      deps = graph "/a" "s" "ci"
      encode cfg inputs selection rows = Session.expectedFields (Session.ExpectedInputs cfg inputs selection rows)
      different reason before after = do
        h <- Query.sourceInputHash before
        h' <- Query.sourceInputHash after
        need (reason ++ " was ignored") (not (P.eqString before after || P.eqString h h'))
      same reason a b = need reason (P.eqString a b)
      fromLocal x = encode rules x choice deps
  first@(Session.LocalInputs spec name path target _ rawHash canonicalHash inputs) <- local
  let original = fromLocal first
      changes = [Session.ObservationRules "tool2" "builtin" "checked" "compat",
                 Session.ObservationRules "tool" "builtin2" "checked" "compat",
                 Session.ObservationRules "tool" "builtin" "verify" "compat",
                 Session.ObservationRules "tool" "builtin" "checked" "new-abi"]
  local >>= same "observation changed on identical bytes" original . fromLocal
  forM_ changes $ \cfg -> different "rule/config/image change" original (encode cfg first choice deps)
  forM_ [Session.SourceChoice False "" "source", Session.SourceChoice True "Main" "source",
         Session.SourceChoice True "" "lowered"] $ \selection ->
    different "source selection" original (encode rules first selection deps)
  case inputs of
    Crate.SourceInput stamp n _ : rest -> different "dialect" original
      (fromLocal (Session.LocalInputs spec name path target raw rawHash canonicalHash (Crate.SourceInput stamp n "other" : rest)))
    _ -> fail "empty source fixture"
  let (logical, physical) = Session.dependencyFields deps
      (relocated, moved) = Session.dependencyFields (graph "/b" "s" "ci")
      (changed, rewritten) = Session.dependencyFields (graph "/a" "new" "ci2")
      (sameContract, newBytes) = Session.dependencyFields (graph "/a" "s" "ci2")
      Session.DependencyInputs origin direct closure = deps
  same "path leaked into the dependency contract" logical relocated
  same "file checksum leaked into the dependency contract" logical sameContract
  different "relocation" physical moved
  different "body edit" physical newBytes
  different "contract change" logical changed
  different "interface file change" physical rewritten
  forM_ [Session.DependencyInputs origin (reverse direct) closure,
         Session.DependencyInputs origin direct (reverse closure)] $ \reordered ->
    different "dependency order" original (encode rules first choice reordered)
  P.writeFile file ("0" P.++ raw)
  padded@(Session.LocalInputs _ _ _ _ _ otherHash normalized _) <- local
  same "padded spec changed normalization" normalized canonicalHash
  different "raw framing digest" rawHash otherHash
  different "raw frame" original (fromLocal padded)
  let withCacheSpace s = case s of
        Crate.CrateSpec ident entry mode table edges cache builtin ->
          Crate.CrateSpec ident entry mode table edges (cache P.++ " ") builtin
        Crate.AuthorizedBaseLibrary inner ->
          Crate.AuthorizedBaseLibrary (withCacheSpace inner)
  P.writeFile file (Crate.canonicalSpec (withCacheSpace spec))
  edited@(Session.LocalInputs _ _ _ _ _ _ changedHash _) <- local
  different "significant spec whitespace" canonicalHash changedHash
  different "spec field" original (fromLocal edited)
  P.writeFile file raw
  before <- P.readFile source
  P.writeFile source (H.literal (init (H.unpack before) ++ " "))
  local >>= different "one source byte" original . fromLocal
  P.writeFile source before
  local >>= same "restored inputs differ" original . fromLocal

-- Read counts from the actual invocation. No projected all-hit flags.
readCheckedReport :: P.String -> IO (Session.ReportBasis, Session.RunFacts)
readCheckedReport file = do
  report <- PJson.read file
  let field key = PJson.text . PJson.get key
      count key = case PJson.get key report of
        PJson.Number n -> P.readInt n
        _ -> error "missing measured count"
      row group = Query.GroupResult (field "id" group) (PJson.getStrings "members" group)
        (PJson.bool (PJson.get "cached" group)) (field "semantic_fingerprint" group) (field "query_key" group)
      rows = map row (PJson.values (PJson.get "groups" report))
      actual = Query.QueryReport (count "inferred_groups") (count "reused_groups") rows
      unknown = Session.RunCosts T.Nothing T.Nothing T.Nothing T.Nothing T.Nothing T.Nothing
      owner = field "crate" report
      fingerprint = field "semantic_fingerprint" report
  pure (Session.reportBasis owner fingerprint actual,Session.runFacts owner fingerprint unknown actual)

reportChecks :: IO ()
reportChecks = do
  let first = Query.GroupResult "second" ["b", "a"] False "s1" "k1"
      lastGroup = Query.GroupResult "first" ["z"] True "s2" "k2"
      cold = Query.QueryReport 2 0 [first,Query.GroupResult "first" ["z"] False "s2" "k2"]
      basis = Session.reportBasis "c" "s" cold
      mixed = Query.QueryReport 1 1 [first,lastGroup]
      work n t = T.Just (Session.Work n t)
      costs = Session.RunCosts (work 3 700) T.Nothing (work 1 900) (work 2 300) (work 1 5) (work 1 6)
      facts@(Session.RunFacts _ _ _ _ _ outcomes _) = Session.runFacts "c" "s" costs mixed
      rejected result = case result of T.Left _ -> True; _ -> False
  let warm = Query.QueryReport 0 2 [Query.GroupResult "second" ["b","a"] True "s1" "k1",lastGroup]
      packed = Session.packedBasis basis
  case Session.replayReport "c" "s" packed of
    T.Right (json,_) -> need "whole hit report changed" (P.eqString json (Query.reportJSON "c" "s" warm))
    _ -> fail "whole hit report rejected"
  need "wrong owner accepted" (rejected (Session.replayReport "x" "s" packed))
  need "wrong semantic accepted" (rejected (Session.replayReport "c" "x" packed))
  need "wrong count accepted" (rejected (Session.assembleReport packed (Session.ReuseAll 3 costs)))
  need "mixed replay accepted" (rejected (Session.assembleReport packed facts))
  need "detached all-reused count accepted" (rejected (Session.assembleReport basis (Session.ReuseAll 2 costs)))
  case Session.assembleReport basis facts of
    T.Right (encoded, Session.RunCosts (T.Just (Session.Work 3 700)) T.Nothing (T.Just (Session.Work 1 900))
                       (T.Just (Session.Work 2 300)) (T.Just (Session.Work 1 5)) (T.Just (Session.Work 1 6))) ->
      need "mixed warm report changed" (P.eqString encoded (Query.reportJSON "c" "s" mixed))
    _ -> fail "current work measurements were lost"
  let other members digest = Session.reportBasis "c" "s" (Query.QueryReport 1 1
        [Query.GroupResult "second" members False digest "k1",lastGroup])
  forM_ [Session.reportBasis "other" "s" cold, Session.reportBasis "c" "other" cold,
         other ["a","b"] "s1", other ["b","a"] "changed"] $ \differentBasis ->
    need "accepted mixed facts from a different basis" (rejected (Session.assembleReport differentBasis facts))
  forM_ [Session.RunFacts "c" "s" 0 2 2 outcomes costs,Session.RunFacts "c" "s" 1 1 3 outcomes costs,
         Session.RunFacts "c" "s" 1 1 2 (reverse outcomes) costs] $ \bad ->
    need "accepted inconsistent report" (rejected (Session.assembleReport basis bad))

-- Verify loadPlanWith retainObjects=False drops upstream CrateObjects while
-- producing byte-identical .mlfci/.mlfco/.queries artifacts to standalone builds.
loadPlanCheckedChecks :: FilePath -> IO ()
loadPlanCheckedChecks scratch = bracket (createDirectory scratch >> canonicalizePath scratch) removeDirectoryRecursive $ \dir -> do
  let path name = H.literal (dir ++ "/" ++ name)
      preludeFile = path "builtin.mlfci"
      depSrc = path "Dep.emlf"
      rootSrc = path "Root.emlf"
      badSrc = path "Bad.emlf"
      save bytes = P.writeByteFileOrError preludeFile bytes >>= \err -> need "failed to write checked-plan Prelude" (H.unpack err == "")
      succeed action = action >>= \r -> case r of
        T.Left msg -> fail (H.unpack msg)
        T.Right v -> pure v
      expectLeft label want action = action >>= \r -> case r of
        T.Left msg -> need (label ++ ": got " ++ H.unpack msg) (H.unpack msg == want)
        T.Right _ -> fail (label ++ ": expected Left " ++ want)
      noInstall _ = fail "explicit Prelude unexpectedly required installation"
      writeSpec specPath identity srcMod srcPath deps cacheDir =
        P.writeFile specPath $
          Separate.pack
            [ "MLF-CRATE-1",
              identity,
              "",
              "true",
              Separate.pack [Separate.pack [srcMod, srcPath]],
              Separate.pack deps,
              cacheDir,
              path "builtin"
            ]
      snapshot stem = do
        ci <- succeed (Storage.readRaw (path (stem ++ ".mlfci")))
        co <- succeed (Storage.readRaw (path (stem ++ ".mlfco")))
        qr <- succeed (Storage.readRaw (path (stem ++ ".queries")))
        pure (ci, co, qr)
      sameArtifacts label (ci1, co1, _) (ci2, co2, _) = do
        eqCi <- P.byteArrayEqual ci1 ci2
        eqCo <- P.byteArrayEqual co1 co2
        need (label ++ " .mlfci mismatch") eqCi
        need (label ++ " .mlfco mismatch") eqCo
      sameTriplet label t1@(_, _, qr1) t2@(_, _, qr2) = do
        sameArtifacts label t1 t2
        eqQr <- P.byteArrayEqual qr1 qr2
        need (label ++ " .queries mismatch") eqQr
      released name = do
        exists <- doesFileExist (dir ++ "/" ++ name)
        need ("missing permanent lock " ++ name) exists
        bracket (P.acquireFileLock (path name)) P.releaseFileLock (const (pure ()))
      removeIfExists f = doesFileExist f >>= \e -> if e then removeFile f else pure ()
      removeDirIfExists d = doesDirectoryExist d >>= \e -> if e then removeDirectoryRecursive d else pure ()
  bytes <- succeed (Literal.openCompilerImage Builtin.interfaceOctets)
  save bytes
  writeFile (H.unpack depSrc) "module Dep (answer) where\nimport MLF.Primitive\nanswer :: Int\nanswer = 40\n"
  writeFile (H.unpack rootSrc) "module Root (total) where\nimport MLF.Primitive\nimport Dep (answer)\ntotal :: Int\ntotal = addInt answer 2\n"
  writeFile (H.unpack badSrc) "module Bad where\nimport MLF.Primitive\nbroken :: Int\nbroken = True\n"
  let depSpec = path "dep.spec"
      rootSpec = path "root.spec"
      badSpec = path "bad.spec"
      depPrefix = path "dep"
      rootPrefix = path "root"
      badPrefix = path "bad"
      depCache = dir ++ "/dep.cache"
      rootCache = dir ++ "/root.cache"
      badCache = dir ++ "/bad.cache"
  writeSpec depSpec "dep/0.1.0/library" "Dep" depSrc [preludeFile] (H.literal depCache)
  writeSpec rootSpec "root/0.1.0/library" "Root" rootSrc [preludeFile, path "dep.mlfci"] (H.literal rootCache)
  writeSpec badSpec "bad/0.1.0/library" "Bad" badSrc [preludeFile] (H.literal badCache)
  checkedInputChecks dir
  -- 1. Standalone baseline compilation (cold + warm) at exact paths.
  succeed (Session.compileSpecFileUsingInstaller False noInstall depSpec depPrefix)
  succeed (Session.compileSpecFileUsingInstaller False noInstall rootSpec rootPrefix)
  depBase <- snapshot "dep"
  rootBase <- snapshot "root"
  (expectedDep,_) <- readCheckedReport (path "dep.queries")
  (expectedRoot,_) <- readCheckedReport (path "root.queries")
  forM_ ["dep.mlfci", "dep.mlfco", "dep.queries", "root.mlfci", "root.mlfco", "root.queries"] $ \f ->
    removeIfExists (dir ++ "/" ++ f)
  succeed (Session.compileSpecFileUsingInstaller False noInstall depSpec depPrefix)
  succeed (Session.compileSpecFileUsingInstaller False noInstall rootSpec rootPrefix)
  depWarmBase <- snapshot "dep"
  rootWarmBase <- snapshot "root"
  let checkReport label basis (_, _, qr) = do
        (_,actual) <- readCheckedReport (path (label ++ ".queries"))
        (encoded,_) <- succeed (pure (Session.assembleReport basis actual))
        expected <- P.byteArrayFromString encoded
        P.byteArrayEqual expected qr >>= need (label ++ " projected warm report differs")
  checkReport "dep" expectedDep depWarmBase
  checkReport "root" expectedRoot rootWarmBase
  reportChecks
  let observeGraph admissions = do
        Crate.SpecRead spec _ <- succeed (Crate.readSpec rootSpec)
        sources <- succeed (Crate.loadSources (Crate.specSources spec))
        choice <- succeed (pure (Session.sourceChoice spec sources))
        succeed (Session.observeGraph admissions spec choice)
  (graph,admissions) <- observeGraph Session.emptyAdmissions
  (again,_) <- observeGraph admissions
  let projection rows = case Session.dependencyFields rows of (a,b) -> map H.unpack [a,b]
  need "admitted graph changed on reread" (projection graph == projection again)
  let metadata = path "dep.mlfci"
  disk <- succeed (Storage.readRaw metadata)
  initial <- P.readByteArray disk 0
  P.writeByteArray disk 0 (if initial == 0 then 1 else 0)
  P.writeByteFileOrError metadata disk >>= need "cannot replace observed interface" . (== "") . H.unpack
  Crate.SpecRead rootInput _ <- succeed (Crate.readSpec rootSpec)
  altered <- Session.observeGraph admissions rootInput (Session.SourceChoice False "" "source")
  need "stale admission bypassed disk bytes" (case altered of T.Left _ -> True; _ -> False)
  P.writeByteArray disk 0 initial
  P.writeByteFileOrError metadata disk >>= need "cannot restore observed interface" . (== "") . H.unpack
  (restored,_) <- observeGraph admissions
  need "valid interface not readmitted" (projection graph == projection restored)
  forM_ ["dep.queries", "root.queries"] $ \qf -> do
    rep <- PJson.read (path qf)
    need (qf ++ " standalone warm inferred_groups /= 0") (PJson.equal (PJson.get "inferred_groups" rep) (PJson.num 0))
    need (qf ++ " standalone warm reused_groups /= 1") (PJson.equal (PJson.get "reused_groups" rep) (PJson.num 1))
  forM_ ["dep.mlfci", "dep.mlfco", "dep.queries", "root.mlfci", "root.mlfco", "root.queries"] $ \f ->
    removeIfExists (dir ++ "/" ++ f)
  removeDirIfExists depCache
  removeDirIfExists rootCache
  -- 2. Retained plan compilation with retainObjects = False must keep sessionObjects empty
  --    and produce byte-identical .mlfci/.mlfco/.queries for every crate.
  let planFile = path "build.plan"
  P.writeFile planFile $ Separate.pack ["MLF-CRATE-PLAN-1", Separate.pack [Separate.pack [depSpec, depPrefix]]]
  let standalone = do
        succeed (Session.runCheckedFile Session.Incremental False noInstall depSpec depPrefix)
        succeed (Session.runCheckedFile Session.Incremental False noInstall rootSpec rootPrefix)
      planned = succeed (Session.runCheckedPlan Session.Incremental False noInstall planFile rootSpec rootPrefix)
      clearOutputs = forM_ ["dep", "root"] $ \stem ->
        forM_ [".mlfci", ".mlfco", ".queries"] $ \suffix -> removeIfExists (dir ++ "/" ++ stem ++ suffix)
  forM_ [("runCheckedFile", standalone), ("runCheckedPlan", planned)] $ \(label, action) -> do
    action
    snapshot "dep" >>= sameTriplet (label ++ " cold dep") depBase
    snapshot "root" >>= sameTriplet (label ++ " cold root") rootBase
    clearOutputs
    action
    snapshot "dep" >>= sameTriplet (label ++ " warm dep") depWarmBase
    snapshot "root" >>= sameTriplet (label ++ " warm root") rootWarmBase
    mapM_ released ["dep.lock", "root.lock", "dep.cache/.lock", "root.cache/.lock"]
    clearOutputs
    removeDirIfExists depCache
    removeDirIfExists rootCache
  sessionNoObj <- succeed (Session.loadPlanWith False False noInstall planFile)
  need "loadPlanWith False must not retain upstream CrateObjects" (M.null (Session.sessionObjects sessionNoObj))
  _ <- succeed (Session.compileInSession sessionNoObj False noInstall rootSpec rootPrefix)
  depPlanned <- snapshot "dep"
  rootPlanned <- snapshot "root"
  sameTriplet "dep standalone vs loadPlanWith False" depBase depPlanned
  sameTriplet "root standalone vs loadPlanWith False" rootBase rootPlanned
  -- 3. Warm rerun with verifyAll = True still keeps sessionObjects empty,
  --    matches the warm standalone .mlfci/.mlfco/.queries triplet, and reuses all cached groups.
  forM_ ["dep.mlfci", "dep.mlfco", "dep.queries", "root.mlfci", "root.mlfco", "root.queries"] $ \f ->
    removeIfExists (dir ++ "/" ++ f)
  sessionVerify <- succeed (Session.loadPlanWith False True noInstall planFile)
  need "loadPlanWith False True must not retain upstream CrateObjects" (M.null (Session.sessionObjects sessionVerify))
  _ <- succeed (Session.compileInSession sessionVerify True noInstall rootSpec rootPrefix)
  depWarm <- snapshot "dep"
  rootWarm <- snapshot "root"
  sameTriplet "dep warm standalone vs loadPlanWith False True" depWarmBase depWarm
  sameTriplet "root warm standalone vs loadPlanWith False True" rootWarmBase rootWarm
  forM_ ["dep.queries", "root.queries"] $ \qf -> do
    rep <- PJson.read (path qf)
    need (qf ++ " warm inferred_groups /= 0") (PJson.equal (PJson.get "inferred_groups" rep) (PJson.num 0))
    need (qf ++ " warm reused_groups /= 1") (PJson.equal (PJson.get "reused_groups" rep) (PJson.num 1))
  -- 4. Default loadPlan retains Dep's CrateObject by canonical path.
  sessionWithObj <- succeed (Session.loadPlan noInstall planFile)
  depMetaCanon <- P.canonicalPath (path "dep.mlfci")
  need "loadPlan must retain upstream CrateObject"
    (M.member P.compareString depMetaCanon (Session.sessionObjects sessionWithObj))
  -- 5. Empty plan succeeds with empty sessionObjects.
  let emptyPlan = path "empty.plan"
  P.writeFile emptyPlan $ Separate.pack ["MLF-CRATE-PLAN-1", Separate.pack []]
  sessionEmpty <- succeed (Session.loadPlanWith False False noInstall emptyPlan)
  need "empty plan must have empty sessionObjects" (M.null (Session.sessionObjects sessionEmpty))
  -- 6. Missing, directory, and malformed plans fail closed with the exact crate plan diagnostics.
  let missingPlan = path "missing.plan"
  expectLeft "missing plan file" ("crate plan does not exist: " ++ H.unpack missingPlan)
    (Session.loadPlanWith False False noInstall missingPlan)
  expectLeft "directory plan path" ("crate plan does not exist: " ++ dir)
    (Session.loadPlanWith False False noInstall (H.literal dir))
  let badPlan = path "malformed.plan"
  P.writeFile badPlan "not-a-plan"
  expectLeft "unframed plan" "malformed module artifact framing" (Session.loadPlanWith False False noInstall badPlan)
  P.writeFile badPlan $ Separate.pack ["WRONG-PLAN-HEADER", Separate.pack []]
  expectLeft "invalid plan header" "invalid crate plan" (Session.loadPlanWith False False noInstall badPlan)
  P.writeFile badPlan $ Separate.pack ["MLF-CRATE-PLAN-1", Separate.pack [Separate.pack ["only-spec"]]]
  expectLeft "invalid plan row" "invalid crate plan row" (Session.loadPlanWith False False noInstall badPlan)
  P.writeFile badPlan $ Separate.pack ["MLF-CRATE-PLAN-1", Separate.pack [Separate.pack ["", depPrefix]]]
  expectLeft "empty plan field" "empty crate plan specification or output" (Session.loadPlanWith False False noInstall badPlan)
  -- 7. A failing step aborts the plan before executing subsequent steps.
  let afterFailPrefix = path "after-fail"
      afterFailSpec = path "after-fail.spec"
  writeSpec afterFailSpec "after/0.1.0/library" "Dep" depSrc [preludeFile] (H.literal (dir ++ "/after.cache"))
  P.writeFile badPlan $
    Separate.pack
      [ "MLF-CRATE-PLAN-1",
        Separate.pack [Separate.pack [badSpec, badPrefix], Separate.pack [afterFailSpec, afterFailPrefix]]
      ]
  failRes <- Session.loadPlanWith False False noInstall badPlan
  need "failing plan step must return Left" (case failRes of T.Left _ -> True; T.Right _ -> False)
  afterExists <- doesFileExist (H.unpack afterFailPrefix ++ ".mlfci")
  need "failing plan step must not compile later steps" (not afterExists)
  mapM_ released ["bad.lock", "bad.cache/.lock"]
  -- 8. NonIncremental mode produces byte-identical .mlfci/.mlfco without creating
  --    .queries or touching query cache directories, and rejects verifyAll conflict.
  let noIncDepCache = dir ++ "/blocked-dep-cache"
      noIncRootCache = dir ++ "/blocked-root-cache"
      noIncDepSpec = path "noinc-dep.spec"
      noIncRootSpec = path "noinc-root.spec"
      noIncPlan = path "noinc.plan"
  -- Put regular files at the query cache paths so any accidental mkdir fails.
  writeFile noIncDepCache "not-a-directory"
  writeFile noIncRootCache "not-a-directory"
  writeSpec noIncDepSpec "dep/0.1.0/library" "Dep" depSrc [preludeFile] (H.literal noIncDepCache)
  writeSpec noIncRootSpec "root/0.1.0/library" "Root" rootSrc [preludeFile, path "dep.mlfci"] (H.literal noIncRootCache)
  P.writeFile noIncPlan $ Separate.pack ["MLF-CRATE-PLAN-1", Separate.pack [Separate.pack [noIncDepSpec, depPrefix]]]
  forM_ ["dep.mlfci", "dep.mlfco", "dep.queries", "root.mlfci", "root.mlfco", "root.queries"] $ \f ->
    removeIfExists (dir ++ "/" ++ f)
  removeDirIfExists depCache
  removeDirIfExists rootCache
  succeed (Session.compileSpecFileUsingMode Session.NonIncremental False noInstall noIncDepSpec depPrefix)
  succeed (Session.compileSpecFileUsingMode Session.NonIncremental False noInstall noIncRootSpec rootPrefix)
  depNoIncCi <- succeed (Storage.readRaw (path "dep.mlfci"))
  depNoIncCo <- succeed (Storage.readRaw (path "dep.mlfco"))
  rootNoIncCi <- succeed (Storage.readRaw (path "root.mlfci"))
  rootNoIncCo <- succeed (Storage.readRaw (path "root.mlfco"))
  sameArtifacts "dep standalone incremental vs NonIncremental" depBase (depNoIncCi, depNoIncCo, depNoIncCi)
  sameArtifacts "root standalone incremental vs NonIncremental" rootBase (rootNoIncCi, rootNoIncCo, rootNoIncCi)
  forM_ ["dep.queries", "root.queries"] $ \qf -> do
    exists <- doesFileExist (dir ++ "/" ++ qf)
    need (qf ++ " must not be created in NonIncremental standalone mode") (not exists)
  forM_ ["dep.mlfci", "dep.mlfco", "root.mlfci", "root.mlfco"] $ \f ->
    removeIfExists (dir ++ "/" ++ f)
  sessionNoInc <- succeed (Session.loadPlanWithMode Session.NonIncremental False False noInstall noIncPlan)
  need "loadPlanWithMode NonIncremental False must not retain CrateObjects" (M.null (Session.sessionObjects sessionNoInc))
  _ <- succeed (Session.compileInSessionWithMode Session.NonIncremental sessionNoInc False noInstall noIncRootSpec rootPrefix)
  depPlanNoIncCi <- succeed (Storage.readRaw (path "dep.mlfci"))
  depPlanNoIncCo <- succeed (Storage.readRaw (path "dep.mlfco"))
  rootPlanNoIncCi <- succeed (Storage.readRaw (path "root.mlfci"))
  rootPlanNoIncCo <- succeed (Storage.readRaw (path "root.mlfco"))
  sameArtifacts "dep planned NonIncremental vs baseline" depBase (depPlanNoIncCi, depPlanNoIncCo, depPlanNoIncCi)
  sameArtifacts "root planned NonIncremental vs baseline" rootBase (rootPlanNoIncCi, rootPlanNoIncCo, rootPlanNoIncCi)
  forM_ ["dep.queries", "root.queries"] $ \qf -> do
    exists <- doesFileExist (dir ++ "/" ++ qf)
    need (qf ++ " must not be created in NonIncremental planned mode") (not exists)
  expectLeft
    "NonIncremental + verifyAll conflict in loadPlanWithMode"
    "--no-incremental cannot be combined with -Zincremental-verify-ich"
    (Session.loadPlanWithMode Session.NonIncremental False True noInstall noIncPlan)
  expectLeft
    "NonIncremental + verifyAll conflict in compileSpecFileUsingMode"
    "--no-incremental cannot be combined with -Zincremental-verify-ich"
    (Session.compileSpecFileUsingMode Session.NonIncremental True noInstall noIncDepSpec depPrefix)
  expectLeft
    "resolveIncrementalMode CLI conflict"
    "--no-incremental cannot be combined with -Zincremental-verify-ich"
    (Session.resolveIncrementalMode True True)
  -- P2-1: Overwriting an existing incremental prefix with NonIncremental without
  -- pre-cleaning removes the stale PREFIX.queries only after publication succeeds,
  -- and rejects a directory at PREFIX.queries before publishing artifacts.
  succeed (Session.compileSpecFileUsingInstaller False noInstall depSpec depPrefix)
  staleBefore <- doesFileExist (dir ++ "/dep.queries")
  need "incremental compile must create dep.queries before NonIncremental overwrite" staleBefore
  succeed (Session.compileSpecFileUsingMode Session.NonIncremental False noInstall noIncDepSpec depPrefix)
  staleAfter <- doesFileExist (dir ++ "/dep.queries")
  need "NonIncremental overwrite must remove stale dep.queries" (not staleAfter)
  depOverwriteCi <- succeed (Storage.readRaw (path "dep.mlfci"))
  depOverwriteCo <- succeed (Storage.readRaw (path "dep.mlfco"))
  sameArtifacts "dep NonIncremental overwrite vs baseline" depBase (depOverwriteCi, depOverwriteCo, depOverwriteCi)
  let dirQueriesPrefix = path "dir-queries-dep"
  createDirectory (dir ++ "/dir-queries-dep.queries")
  expectLeft
    "NonIncremental directory at PREFIX.queries fails closed"
    ("stale query report path is a directory: " ++ dir ++ "/dir-queries-dep.queries")
    (Session.compileSpecFileUsingMode Session.NonIncremental False noInstall noIncDepSpec dirQueriesPrefix)
  dirQueriesStillDir <- doesDirectoryExist (dir ++ "/dir-queries-dep.queries")
  dirQueriesCi <- doesFileExist (dir ++ "/dir-queries-dep.mlfci")
  dirQueriesCo <- doesFileExist (dir ++ "/dir-queries-dep.mlfco")
  need "directory at PREFIX.queries must remain intact and block publication" (dirQueriesStillDir && not dirQueriesCi && not dirQueriesCo)
  mapM_ released ["dir-queries-dep.lock", "dep.lock", "root.lock"]
  -- Embedded NUL cannot be passed through OS argv. Both programmatic
  -- entry points must reject it before opening the truncated lock path.
  (dep, sources, interfaces) <- succeed (Crate.loadSpecFile Artifact.loadInterfaces depSpec)
  let nul = path "truncated\0suffix"
  expectLeft "direct prefix NUL" "file path contains NUL"
    (Session.runCheckedFile Session.NonIncremental False noInstall noIncDepSpec nul)
  expectLeft "source prefix NUL" "file path contains NUL"
    (Session.compileSources dep sources interfaces nul)
  doesFileExist (dir ++ "/truncated") >>= need "NUL truncated the lock path" . not
  forM_ ["", dir ++ "/", dir ++ "/.", dir ++ "/.."] $ \bad ->
    expectLeft ("empty leaf " ++ bad) "invalid crate output prefix"
      (Session.runCheckedFile Session.Incremental False noInstall depSpec (H.literal bad))
  succeed (Session.compileSources dep sources interfaces (path "from-sources"))
  released "from-sources.lock"
  snapshot "from-sources" >>= sameArtifacts "direct source publication" depBase
  -- P2-2: A RetainedSession opened by loadPlanWithMode NonIncremental can still
  -- execute a subsequent incremental compileInSession without an empty compiler digest.
  _ <- succeed (Session.compileInSessionWithMode Session.Incremental sessionNoInc False noInstall rootSpec rootPrefix)
  rootAfterMixedQueries <- doesFileExist (dir ++ "/root.queries")
  need "Incremental compileInSession on NonIncremental retained session must emit root.queries" rootAfterMixedQueries

-- The cache consumes a header and a digest, independent of lowering. Use a
-- minimal LC_BUILD_VERSION object and inject generation failures on hits.
objectCacheChecks :: FilePath -> IO ()
objectCacheChecks path = bracket (createDirectory path) (const (removeDirectoryRecursive path)) $ \_ -> do
  let ok (T.Right x) = pure x
      ok (T.Left message) = fail (H.unpack message)
      producer n = H.literal (replicate 64 n)
      cache = H.literal path
      prefix = path ++ "/" ++ H.unpack Codegen.objectCodegen
      generate bytes _ = pure (T.Right (Prepare.NativeObject bytes [] []))
      rejected _ = pure (T.Left "object must be regenerated")
      runWith lower owner context term = Codegen.emitCachedObject lower [] owner context cache term
      first lower term = runWith lower (producer 'a') "runtime-1" term
      miss action = do
        value <- action
        case value of
          T.Left message -> need "cache lost lowering failure" (H.unpack message == "object must be regenerated")
          T.Right _ -> fail "unexpected native object cache hit"
      header = [207,250,237,254,12,0,0,1,0,0,0,0,1,0,0,0,1,0,0,0,24,0,0,0,0,0,0,0,0,0,0,0,
                50,0,0,0,24,0,0,0,1,0,0,0,0,0,11,0,0,0,11,0,0,0,0,0]
  bytes <- P.newByteArray (fromIntegral (length header)) 0
  forM_ (zip [0..] header) $ \(i,n) -> P.writeByteArray bytes i n
  term <- ok (Checked.check (T.XIntTerm 42))
  changed <- ok (Checked.check (T.XIntTerm 43))
  _ <- Codegen.emitChecked cache False term >>= ok
  miss (first rejected term)
  let badReceipt exports references _ = pure (T.Right (Prepare.NativeObject bytes exports references))
      mustFail label action = do
        value <- action
        need label (case value of T.Left _ -> True; _ -> False)
  mustFail "unadmitted root reference accepted" (first (badReceipt [] [("@unowned", 1)]) term)
  mustFail "spurious root worker export accepted" (first (badReceipt [LLVM.DirectWorkerExport 0 1 []] []) term)
  P.writeByteArray bytes 36 0
  mustFail "zero-width command accepted" (first (generate bytes) term)
  P.writeByteArray bytes 36 24
  miss (first rejected term)
  Codegen.ObjectResult _ digest False False input key _ <- first (generate bytes) term >>= ok
  Codegen.ObjectResult _ same True False _ _ _ <- first rejected term >>= ok
  need "object hit digest" (same == digest)
  miss (first rejected changed)
  miss (runWith rejected (producer 'b') "runtime-1" term)
  miss (runWith rejected (producer 'a') "runtime-2" term)
  removeFile (prefix ++ "/inputs/" ++ H.unpack input ++ ".mlfcgo")
  Codegen.ObjectResult _ _ False True _ _ _ <- first rejected term >>= ok
  P.writeByteArray bytes 46 12
  _ <- P.writeByteFileOrError (Codegen.objectPath (H.literal prefix) key) bytes
  miss (first rejected term)
  P.writeByteArray bytes 12 2
  invalid <- first (generate bytes) term
  need "Mach-O executable accepted as a relocatable" (case invalid of T.Left _ -> True; _ -> False)
  miss (first rejected term)
  P.writeByteArray bytes 12 1
  Codegen.ObjectResult _ replaced False False _ _ _ <- first (generate bytes) term >>= ok
  need "stale direct object reused" (replaced /= digest)
  -- PR-B3b-1 P1-3: emitCachedObjectWithFacts distinguishes strictRows and hits across alpha-renaming.
  let tyInt = T.XCon "Int" []
      tySP = T.XCon "SPObj" []
      spDecl = T.DataDecl "SPObj" [] [T.ConstructorDecl "SPObj" [T.Applied "Int" [], T.Applied "Int" []]]
      mkSpTerm base =
        let w = T.XName base "Mod:$strict$SPObj"
            p0 = T.XName (base + 1) "p0"
            p1 = T.XName (base + 2) "p1"
            a = T.XName (base + 3) "a"
            b = T.XName (base + 4) "b"
            wRhs =
              T.XAbs p0 tyInt
                ( T.XAbs p1 tyInt
                    ( T.XApp
                        (T.XApp (T.XPrimitive T.PSeq [tyInt, tySP]) (T.XVarTerm p0))
                        (T.XApp (T.XApp (T.XConstructor "SPObj" []) (T.XVarTerm p0)) (T.XVarTerm p1))
                    )
                )
            body =
              T.XCase
                (T.XApp (T.XApp (T.XVarTerm w) (T.XIntTerm 1)) (T.XIntTerm 2))
                tyInt
                [T.XAlternative (T.XConstructorPattern "SPObj" [T.Just a, T.Just b]) (T.XVarTerm a)]
         in Checked.check (T.XWithData [spDecl] (T.XLet w wRhs body))
  spTerm1 <- ok (mkSpTerm 88000)
  spTerm2 <- ok (mkSpTerm 89000)
  let runFacts lower stricts t = Codegen.emitCachedObjectWithFacts lower stricts [] (producer 'a') "runtime-1" cache t
      rows0 = [("SPObj", [True, False], "Mod:$strict$SPObj")]
      rows1 = [("SPObj", [False, True], "Mod:$strict$SPObj")]
  Codegen.ObjectResult _ dSp0 False False in0 _ _ <- runFacts (generate bytes) rows0 spTerm1 >>= ok
  Codegen.ObjectResult _ dSpHit True False inHit _ _ <- runFacts rejected rows0 spTerm2 >>= ok
  need "B3b-1 object cache alpha-renamed warm hit" (dSpHit == dSp0 && inHit == in0)
  miss (runFacts rejected rows1 spTerm1)
  miss (runFacts rejected [] spTerm1)
  Codegen.ObjectResult _ _ False False in1 _ _ <- runFacts (generate bytes) rows1 spTerm1 >>= ok
  need "B3b-1 object cache strict bit flip changes input key" (in1 /= in0)
  llvm <- Codegen.emitChecked cache False term >>= ok
  need "native entries displaced the LLVM cache" (Codegen.inputReused llvm)

track4b1Checks :: IO ()
track4b1Checks = do
  let ok (T.Right x) = pure x
      ok (T.Left message) = fail (H.unpack message)
      sharedLeaf = Wire.VNode 10 [Wire.VText "shared-symbol", Wire.VInt 7]
      mkRoot i = Wire.VNode 20 [sharedLeaf, Wire.VText (H.literal ("root-" ++ show i)), Wire.VInt (fromIntegral i)]
  -- 1) planLayoutRootBounded + encodeTablesOwned byte-identical to encodeChecked across rootCount=0,1,4,5,16,40.
  forM_ [0, 1, 4, 5, 16, 40 :: Int] $ \count -> do
    let roots = map mkRoot [1 .. count]
    expected <- Wire.encodeChecked Wire.defaultLimits 6 roots >>= ok
    (Wire.PlannedTables geometry tables, used) <- ok (Wire.planLayoutRootBounded Wire.defaultLimits 1000000 roots)
    actual <- Wire.encodeTablesOwned 6 geometry tables >>= ok
    same <- P.byteArrayEqual expected actual
    need ("planLayoutRootBounded + encodeTablesOwned mismatch at rootCount=" ++ show count) same
    whenCount count used roots
  -- 2) Incremental emptyParameterInventory + insertParameterInventory matches parameterInventory.
  let intTy = T.XCon "Int" []
      boolTy = T.XCon "Bool" []
      var = T.XTyVar 9
      polyTy = T.XForall var T.XBot (T.XArrow (T.XVar var) (T.XVar var))
      entries = [(T.XName i (H.literal ("p4b-" ++ show i)), if even i then intTy else polyTy) | i <- [0 .. 11]]
      bulkInv = Open.parameterInventory [(hint, t) | (T.XName _ hint, t) <- entries]
      incInv =
        foldl
          (\acc (T.XName _ hint, t) -> Open.insertParameterInventory hint t acc)
          Open.emptyParameterInventory
          (entries ++ [(T.XName 99 "p4b-0", boolTy)])
      term = T.XLet (T.XName 77 "v") (T.XIntTerm 1) (T.XConstructor "()" [])
  baseEnv <- ok (Open.environment [])
  let stamp inv ps = case Open.check (Open.withParameterInventory inv baseEnv) ps term of
        T.Left msg -> Left (H.unpack msg)
        T.Right f -> Right (H.unpack (Open.fingerprint f))
  forM_ [[], entries, reverse entries, (T.XName 0 "p4b-0", boolTy) : drop 1 entries] $ \ps ->
    need "incremental ParameterInventory diverged from bulk parameterInventory"
      (stamp incInv ps == stamp bulkInv ps)
  -- 3) SyntaxMemo interleaved repeated parameter types round-trip cleanly in Open.makePackage / readPackage.
  let repeatedParams =
        [ (T.XName (fromIntegral (100 + i)) (H.literal ("ref-" ++ show i)), if i `mod` 3 == 0 then intTy else if i `mod` 3 == 1 then boolTy else polyTy)
        | i <- [0 .. 29 :: Int]
        ]
      refTerm = T.XLet (T.XName 500 "res") (T.XIntTerm 9) (T.XConstructor "()" [])
  fragA <- ok (Open.check baseEnv repeatedParams refTerm)
  fragB <- ok (Open.check baseEnv (reverse repeatedParams) (T.XLet (T.XName 501 "res2") (T.XIntTerm 10) (T.XConstructor "()" [])))
  pkg <- Open.makePackage "compiler-4b1" "meta-4b1" [("a", fragA), ("b", fragB)] >>= ok
  let refsMap = M.fromList P.compareString (("res", intTy) : ("res2", intTy) : [(hint, Separate.normalType ty) | (T.XName _ hint, ty) <- repeatedParams])
  dig <- P.byteArrayDigest (Open.packageBytes pkg)
  restored <- Open.readPackage (Open.packageBytes pkg) dig "compiler-4b1" "meta-4b1" refsMap M.empty >>= ok
  need "SyntaxMemo multi-slot Open.makePackage/readPackage fingerprint mismatch"
    (map (Open.fingerprint . snd) (Open.packageFragments restored) == map Open.fingerprint [fragA, fragB])
  -- 4) P1-2 differential tests on warmed SyntaxMemo: budget-first check and strict error-order parity.
  (_, _, warmSyntaxMemo) <- Open.hashSyntaxMemo Open.emptySyntaxMemo 100000 sharedLeaf >>= ok
  let nestSyntax 0 leaf = leaf
      nestSyntax d leaf = Wire.VNode 1 [nestSyntax (d - 1) leaf]
      sameSyntaxErr label rem val = do
        rMemo <- Open.hashSyntaxMemo warmSyntaxMemo rem val
        rDir <- Open.hashSyntaxBudget rem val
        case (rMemo, rDir) of
          (T.Left a, T.Left b) -> need label (P.eqString a b)
          _ -> fail (label ++ ": expected matching Left errors")
      text250 = Wire.VText (H.literal (replicate 250 'a'))
  sameSyntaxErr "SyntaxMemo remaining=0 must not force value" 0 (error "undef")
  sameSyntaxErr "SyntaxMemo remaining=-1 must not force value" (-1) (error "undef")
  sameSyntaxErr "SyntaxMemo remaining>maxInt32 must not force value" 2147483648 (error "undef")
  sameSyntaxErr "SyntaxMemo invalid tag before late error" 100000 (Wire.VNode (-1) [error "late"])
  sameSyntaxErr "SyntaxMemo tight remaining text work before late error" 300 (Wire.VNode 1 [text250, text250, error "late"])
  sameSyntaxErr "SyntaxMemo deep depth=17 cutoff before undefined tail" 100000 (Wire.VNode 1 [nestSyntax 17 (Wire.VNode (-1) [error "late"]), error "tail"])
  sameSyntaxErr "SyntaxMemo wide >128 cutoff before undefined tail" 100000 (Wire.VNode 1 (replicate 140 (Wire.VInt 1) ++ [Wire.VNode (-1) [error "late"], error "tail"]))
  sameSyntaxErr "SyntaxMemo tight remaining=10 wide spine before elem0 error" 10 (Wire.VNode 1 (error "e0" : replicate 20 (Wire.VInt 1)))
  sameSyntaxErr "SyntaxMemo lazy first VInt before invalid tag" 100000 (Wire.VNode 422 [Wire.VInt (error "early"), Wire.VNode (-1) []])
  sameSyntaxErr "SyntaxMemo lazy first VBits before invalid tag" 100000 (Wire.VNode 422 [Wire.VBits (error "early"), Wire.VNode (-1) []])
  sameSyntaxErr "SyntaxMemo lazy first VInt before tight work limit" 300 (Wire.VNode 422 [Wire.VInt (error "early"), text250, text250])
  sameSyntaxErr "SyntaxMemo lazy first VBits before tight work limit" 300 (Wire.VNode 422 [Wire.VBits (error "early"), text250, text250])
  let catchErr :: IO a -> IO (Either String ())
      catchErr act = do
        r <- try (act >>= evaluate)
        pure $ case r of
          Left (ErrorCall msg) -> Left msg
          Right _ -> Right ()
      sameSyntaxBoom label want val = do
        ea <- catchErr (Open.hashSyntaxMemo warmSyntaxMemo 100000 val)
        eb <- catchErr (Open.hashSyntaxBudget 100000 val)
        need label (ea == Left want && eb == Left want)
  sameSyntaxBoom "SyntaxMemo second VInt forces first VInt first" "first-int" (Wire.VNode 422 [Wire.VInt (error "first-int"), Wire.VInt (error "second-int")])
  sameSyntaxBoom "SyntaxMemo second VBits forces first VBits first" "first-bits" (Wire.VNode 422 [Wire.VBits (error "first-bits"), Wire.VBits (error "second-bits")])
  sameSyntaxBoom "SyntaxMemo cross VBits then VInt forces VInt first" "lazy-int" (Wire.VNode 422 [Wire.VBits (error "lazy-bits"), Wire.VInt (error "lazy-int")])
  -- 5) Wave 2A transient open packages preserve fragments and deterministic digest without wire encoding,
  --    and both Open.packageBytesChecked and Artifact.writeOpenObject explicitly reject disk serialization.
  let tPkg = Open.makeTransientPackage [("a", fragA), ("b", fragB)]
  need "transient package fragments mismatch"
    (map (Open.fingerprint . snd) (Open.packageFragments tPkg) == map Open.fingerprint [fragA, fragB])
  need "transient package hash must be non-empty" (P.stringLength (Open.packageHash tPkg) > 0)
  need "Open.packageBytesChecked must reject TransientPackage" $ case Open.packageBytesChecked tPkg of
    T.Left msg -> P.eqString msg "transient open package cannot be serialized to disk"
    T.Right _ -> False
  builtinObj <- ok Artifact.builtinPrelude
  writeRes <- Artifact.writeOpenObject "/tmp/mlf-transient-must-not-write" (Artifact.objectInterface builtinObj) tPkg
  need "Artifact.writeOpenObject must reject TransientPackage" $ case writeRes of
    T.Left msg -> P.eqString msg "transient open package cannot be serialized to disk"
    T.Right _ -> False
  -- 6) Test A: Streaming Artifact.semanticFingerprint differential parity against
  --    reference Separate.pack formula (real Builtin Prelude + synthetic rich Unicode/cross-crate interface).
  let refSemanticFingerprint iface =
        let exported = concatMap snd (Artifact.crateExports iface)
            publicNames = Artifact.exportedBindingNames iface
            public = filter (\p -> Set.member P.compareString (fst p) publicNames) (Artifact.crateBindings iface)
            publicProt = filter (\entry -> Set.member P.compareString (fst entry) publicNames) (Artifact.crateProtection iface)
            fields =
              [ "MLF-CRATE-SEMANTICS-7",
                Artifact.crateId iface,
                Artifact.encodeExports (Artifact.crateExports iface),
                Artifact.encodeImports (Artifact.crateImports iface),
                Artifact.sourceMetadata (Artifact.crateData iface) (Artifact.crateClasses iface) (Artifact.crateInstances iface),
                Separate.pack (map fst (Artifact.sortPairs (Artifact.crateInstances iface))),
                Std.unlines (map D.prettyDeclaration (Artifact.sortData (Artifact.crateLoweredData iface))),
                Artifact.encodeBindings public,
                Artifact.encodeProtection publicProt,
                Separate.pack
                  ( if any (\entity -> not (Std.elem P.eqString (Modules.owner entity) (Artifact.crateModules iface))) exported
                      then
                        map
                          (\(name, _, semantic) -> Separate.pack [name, semantic])
                          (Artifact.sortDependencies (Artifact.crateDependencies iface))
                      else []
                  ),
                Artifact.encodeFrontendMetadata (Artifact.crateFrontend iface)
              ]
         in Separate.fingerprint (Separate.pack fields)
      builtinIface = Artifact.objectInterface builtinObj
  need "streaming semanticFingerprint diverged on Builtin Prelude"
    (P.eqString (Artifact.semanticFingerprint builtinIface) (refSemanticFingerprint builtinIface))
  let entLocal = Modules.Entity "Mod\x03b1" "val\x03b2" Modules.Value
      entForeign = Modules.Entity "ForeignMod" "reexp" Modules.Value
      richData = T.DataDeclK "Box\x03b1" [("a", T.Star)] [T.ConstructorDecl "MkBox" [T.Parameter "a"]]
      richClass = T.SClassDecl "Show\x03b1" [("a", T.Star)] [] [("show\x03b1", T.STVar "a")]
      richInst = T.SInstanceDecl [] [] "Show\x03b1" [T.SCon "Int" []] [("show\x03b1", T.SVar "x")]
      richFrontend =
        Modules.FrontendMetadata
          [(entLocal, T.InfixLeft 6)]
          [T.TypeSynonymDecl "Syn\x03b1" [("a", T.Star)] (T.STVar "a")]
          [("NT", "MkNT", "Int")]
          [("Rec", "MkRec", ["f1", "f2"])]
          [("Show\x03b1", "show\x03b1", "defShow")]
          [("MkBox", [True], "Box\x03b1")]
          [("Show\x03b1", [([], [0])])]
      richIface =
        Artifact.CrateInterface
          "crate:\x03b1\x03b2-\x4e2d\x6587/1.0"
          [("dep-b", "/abs/dep-b.mlfci", "sem-b"), ("dep-a", "/abs/dep-a.mlfci", "sem-a")]
          ["Mod\x03b1"]
          [("Mod\x03b1", [entLocal, entForeign])]
          [("Mod\x03b1", ["ForeignMod", "Prelude"])]
          [richData]
          [richClass]
          [("inst_1", richInst)]
          [richData]
          [(Artifact.definitionName "crate:\x03b1\x03b2-\x4e2d\x6587/1.0" entLocal, intTy), ("private_binding", boolTy)]
          "entry_main"
          "obj-hash-123"
          [(Artifact.definitionName "crate:\x03b1\x03b2-\x4e2d\x6587/1.0" entLocal, True), ("private_binding", False)]
          richFrontend
  need "streaming semanticFingerprint diverged on rich Unicode/cross-crate interface"
    (P.eqString (Artifact.semanticFingerprint richIface) (refSemanticFingerprint richIface))
  -- 7) Test B: Bitstream flat path parity (encode vs encodeAtoms), first-scalar laziness,
  --    and wide 5000-symbol bulk table under 2 MiB C-stack.
  let bsVals =
        [ Wire.VNode 70 [Wire.VNode 31 [Wire.VInt 1, Wire.VText "x"]],
          Wire.VNode 81 [Wire.VNode 32 [Wire.VInt 2], Wire.VNode 1 []],
          Wire.VNode 82 [Wire.VText "sym-\x03b1", Wire.VNode 1 []],
          Wire.VNode 9 [Wire.VInt (-42), Wire.VBits 123456789, Wire.VText "plain", Wire.VNode 1 [], Wire.VNode 2 [Wire.VInt 7]]
        ]
  bsPlain <- Wire.encode Wire.defaultLimits 11 bsVals >>= ok
  bsAtoms <- Wire.encodeAtoms Structure.termAtomShapes Wire.defaultLimits 11 bsVals >>= ok
  bsEq <- P.byteArrayEqual bsPlain bsAtoms
  need "Bitstream flat encode vs encodeAtoms byte mismatch" bsEq
  _ <- Wire.decodeGraph Wire.defaultLimits 11 bsPlain >>= ok
  let checkLazyTag label val = do
        r <- Wire.encode Wire.defaultLimits 11 [val]
        case r of
          T.Left msg -> need label (P.eqString msg "binary constructor tag out of range")
          T.Right _ -> fail (label ++ ": unexpectedly succeeded")
  checkLazyTag "Bitstream lazy first VInt before invalid tag"
    (Wire.VNode 422 [Wire.VInt (error "early-bs-int"), Wire.VNode (-1) []])
  checkLazyTag "Bitstream lazy first VBits before invalid tag"
    (Wire.VNode 422 [Wire.VBits (error "early-bs-bits"), Wire.VNode (-1) []])
  let wideSyms = [Wire.VNode 1 [Wire.VText (H.literal ("wide-sym-" ++ show i)) | i <- [0 .. 4999 :: Int]]]
  wideBytes <- Wire.encode Wire.defaultLimits 11 wideSyms >>= ok
  _ <- Wire.decodeGraph Wire.defaultLimits 11 wideBytes >>= ok
  -- 8) Test C (P1 #1, #2, #3, #4, #5 & P2): Security, first-error/laziness order,
  --    transient literal rejection, lazy dependency tails, contract hash parity,
  --    and old-vs-new Bitstream writer differential checks across 4 MiB +/- 1 & UTF-8.
  let builtinId = Artifact.crateId builtinIface
      realBuiltinSem = Artifact.semanticFingerprint builtinIface
      mkDepObj depSem =
        let depIface =
              Artifact.CrateInterface
                "crate:wave2d-dep"
                [(builtinId, "/builtin/prelude.mlfci", depSem)]
                ["Wave2D"]
                []
                []
                []
                []
                []
                []
                []
                "missing-entry"
                (Open.packageHash tPkg)
                []
                Modules.emptyFrontendMetadata
         in Artifact.OpenCrateObject depIface tPkg
  -- P1 #1: linkCheckedObjects rejects forged digest and accepts real digest (no bare contract bypass API).
  need "linkCheckedObjects must reject mismatched dependency digest" $
    case Artifact.linkCheckedObjects [builtinObj, mkDepObj "forged-sem"] "crate:wave2d-dep" of
      T.Left msg -> P.eqString (P.stringSlice msg 0 32) "stale crate dependency interface"
      T.Right _ -> False
  need "linkCheckedObjects must admit valid dependency digest" $
    case Artifact.linkCheckedObjects [builtinObj, mkDepObj realBuiltinSem] "crate:wave2d-dep" of
      T.Left msg -> not (P.eqString (P.stringSlice msg 0 32) "stale crate dependency interface")
      T.Right _ -> True
  -- P1 #2: semanticFingerprint strict left-to-right first-error order & fingerprintAppend/encodingAppend semantics.
  let expectBoom :: String -> String -> a -> IO ()
      expectBoom label want expr = do
        r <- try (evaluate expr)
        case r of
          Left (ErrorCall msg) -> need (label ++ " (got: " ++ msg ++ ")") (msg == want)
          Right _ -> fail (label ++ ": expected error " ++ want)
      baseIface =
        Artifact.CrateInterface
          "crate:order"
          []
          ["M"]
          []
          []
          []
          []
          []
          []
          []
          ""
          "h"
          []
          Modules.emptyFrontendMetadata
  expectBoom "semanticFingerprint crateId before crateExports" "id" $
    Artifact.semanticFingerprint
      (Artifact.CrateInterface (error "id") [] ["M"] (error "exports") [] [] [] [] [] [] "" "h" [] Modules.emptyFrontendMetadata)
  expectBoom "semanticFingerprint export module name before entities" "exp-mod" $
    Artifact.semanticFingerprint
      (Artifact.CrateInterface "c" [] ["M"] [(error "exp-mod", error "exp-ents")] [] [] [] [] [] [] "" "h" [] Modules.emptyFrontendMetadata)
  expectBoom "semanticFingerprint import module name before list" "imp-mod" $
    Artifact.semanticFingerprint
      (Artifact.CrateInterface "c" [] ["M"] [] [(error "imp-mod", error "imp-list")] [] [] [] [] [] "" "h" [] Modules.emptyFrontendMetadata)
  expectBoom "semanticFingerprint data before classes and instances" "data-err" $
    Artifact.semanticFingerprint
      (Artifact.CrateInterface "c" [] ["M"] [] [] [error "data-err"] [error "class-err"] [error "inst-err"] [] [] "" "h" [] Modules.emptyFrontendMetadata)
  expectBoom "semanticFingerprint classes before instances" "class-err" $
    Artifact.semanticFingerprint
      (Artifact.CrateInterface "c" [] ["M"] [] [] [] [error "class-err"] [error "inst-err"] [] [] "" "h" [] Modules.emptyFrontendMetadata)
  expectBoom "hashNameTypePair name before type" "bind-name" $
    Separate.hashNameTypePair (error "bind-name") (error "bind-ty") Separate.hashInitial
  expectBoom "hashStringPair key before value" "prot-name" $
    Separate.hashStringPair (error "prot-name") (error "prot-val") Separate.hashInitial
  expectBoom "semanticFingerprint binding name before type" "bind-name" $
    Artifact.semanticFingerprint
      (Artifact.CrateInterface "c" [] ["M"] [("M", [Modules.Entity "M" "v" Modules.Value])] [] [] [] [] [] [(error "bind-name", error "bind-ty")] "" "h" [] Modules.emptyFrontendMetadata)
  expectBoom "semanticFingerprint protection name before bool" "prot-name" $
    Artifact.semanticFingerprint
      (Artifact.CrateInterface "c" [] ["M"] [("M", [Modules.Entity "M" "v" Modules.Value])] [] [] [] [] [] [] "" "h" [(error "prot-name", error "prot-bool")] Modules.emptyFrontendMetadata)
  expectBoom "fingerprintAppend powerA before B" "A" $
    Separate.fingerprintAppend (1, error "B") (error "A", 1, 0, 0)
  need "encodingLength . encodingAppend must remain lazy in powerA" $
    Separate.encodingLength (Separate.encodingAppend (Separate.FingerprintEncoding 1 (error "pa") 1 0 0) Separate.encodingEmpty) == 1
  forM_ [(2147483647 :: Int, 0 :: Int), (2147483649 :: Int, 2 :: Int)] $ \(pA, wantPA) ->
    case Separate.encodingAppend (Separate.FingerprintEncoding 1 (fromIntegral pA) 1 1 1) (Separate.FingerprintEncoding 1 1 1 0 0) of
      Separate.FingerprintEncoding _ outPA _ _ _ ->
        need ("encodingAppend non-canonical powerA=" ++ show pA) (outPA == fromIntegral wantPA)
  -- P1 #3: PreparedLibraryLiteral.rawLibraryPieces rejects TransientPackage with Left (no panic).
  let emptyTPkg = Open.makeTransientPackage []
      validTIface =
        Artifact.CrateInterface
          "crate:transient-literal-neg"
          []
          ["TMod"]
          [("TMod", [])]
          [("TMod", [])]
          []
          []
          []
          []
          []
          ""
          (Open.packageHash emptyTPkg)
          []
          Modules.emptyFrontendMetadata
      tRawLib =
        PreparedLibraries.RawLibrary
          "transient-id"
          "transient-schema"
          T.NoImplicitPrelude
          []
          [PreparedLibraries.LibraryObject "meta" (Open.packageHash emptyTPkg) (Artifact.OpenCrateObject validTIface emptyTPkg)]
          []
  rawLitRes <- PreparedLibraryLiteral.rawLibraryPieces tRawLib
  need "PreparedLibraryLiteral.rawLibraryPieces must return Left on TransientPackage" $ case rawLitRes of
    T.Left msg -> P.eqString msg "transient open package cannot be serialized to disk"
    T.Right _ -> False
  -- P1 #4: Lazy dependency tail checks (no forcing of late tail or unrelated interfaces).
  let nonEmptyIfaces = Artifact.interfaceMap [builtinIface, baseIface]
      lazyMissingIface =
        Artifact.CrateInterface
          "crate:lazy-tail"
          (("missing", "/m", "s") : error "late")
          ["M"]
          []
          []
          []
          []
          []
          []
          []
          ""
          "h"
          []
          Modules.emptyFrontendMetadata
  need "validateDependencies must fail on missing dep without forcing late tail" $
    case Artifact.validateDependencies nonEmptyIfaces lazyMissingIface of
      T.Left msg -> P.eqString msg "missing crate dependency: missing"
      T.Right _ -> False
  need "validateLinkDependencies must fail on missing dep without forcing late tail" $
    case Artifact.validateLinkDependencies nonEmptyIfaces M.empty [lazyMissingIface] of
      T.Left msg -> P.eqString msg "missing crate dependency: missing"
      T.Right _ -> False
  -- Single-edge validateDependencies compatibility (Right [()]) and validateDependenciesMany
  -- per-call isolation (A -> missing, A -> A' stale, and multi-edge verification in one round).
  let validDepIface = Artifact.objectInterface (mkDepObj realBuiltinSem)
      staleDepIface = Artifact.objectInterface (mkDepObj "forged-sem")
      mutatedBuiltinIface =
        Artifact.CrateInterface
          builtinId
          (Artifact.crateDependencies builtinIface)
          (Artifact.crateModules builtinIface)
          (Artifact.crateExports builtinIface)
          (Artifact.crateImports builtinIface)
          (Artifact.crateData builtinIface)
          (Artifact.crateClasses builtinIface)
          (Artifact.crateInstances builtinIface)
          (Artifact.crateLoweredData builtinIface)
          (Artifact.crateBindings builtinIface)
          (Artifact.crateEntry builtinIface)
          (Artifact.crateObjectFingerprint builtinIface)
          (Artifact.crateProtection builtinIface)
          richFrontend
      multiEdgeSameDepIface =
        Artifact.CrateInterface
          "crate:multi-edge-same-dep"
          [(builtinId, "/builtin/prelude.mlfci", realBuiltinSem), (builtinId, "/builtin/prelude.mlfci", "forged-sem")]
          ["Wave2D"]
          []
          []
          []
          []
          []
          []
          []
          ""
          (Open.packageHash tPkg)
          []
          Modules.emptyFrontendMetadata
      validDepIface2 =
        Artifact.CrateInterface
          "crate:wave2d-dep-2"
          [(builtinId, "/builtin/prelude.mlfci", realBuiltinSem)]
          ["Wave2D2"]
          []
          []
          []
          []
          []
          []
          []
          ""
          (Open.packageHash tPkg)
          []
          Modules.emptyFrontendMetadata
  need "mutatedBuiltinIface must differ in semanticFingerprint"
    (not (P.eqString (Artifact.semanticFingerprint mutatedBuiltinIface) realBuiltinSem))
  need "validateDependencies single-edge must return Right [()]" $
    case Artifact.validateDependencies (Artifact.interfaceMap [builtinIface]) validDepIface of
      T.Right [()] -> True
      _ -> False
  need "validateDependenciesMany round 1 with A must succeed" $
    case Artifact.validateDependenciesMany (Artifact.interfaceMap [builtinIface]) [validDepIface] of
      T.Right () -> True
      T.Left _ -> False
  need "validateDependenciesMany round 2 with M.empty (A -> missing) must report missing" $
    case Artifact.validateDependenciesMany M.empty [validDepIface] of
      T.Left msg -> P.eqString msg (P.concatString "missing crate dependency: " builtinId)
      T.Right _ -> False
  need "validateDependenciesMany round 3 with A' (same ID, changed semantics) must report stale" $
    case Artifact.validateDependenciesMany (Artifact.interfaceMap [mutatedBuiltinIface]) [validDepIface] of
      T.Left msg -> P.eqString (P.stringSlice msg 0 32) "stale crate dependency interface"
      T.Right _ -> False
  need "validateDependenciesMany must still validate second importer edge on memo hit" $
    case Artifact.validateDependenciesMany (Artifact.interfaceMap [builtinIface]) [validDepIface, staleDepIface] of
      T.Left msg -> P.eqString (P.stringSlice msg 0 32) "stale crate dependency interface"
      T.Right _ -> False
  need "validateDependenciesMany must still validate second edge on same crate after memo hit" $
    case Artifact.validateDependenciesMany (Artifact.interfaceMap [builtinIface]) [multiEdgeSameDepIface] of
      T.Left msg -> P.eqString (P.stringSlice msg 0 32) "stale crate dependency interface"
      T.Right _ -> False
  need "validateDependenciesMany with two valid importers of A must succeed" $
    case Artifact.validateDependenciesMany (Artifact.interfaceMap [builtinIface]) [validDepIface, validDepIface2] of
      T.Right () -> True
      T.Left _ -> False
  let poisonDup =
        Artifact.CrateInterface
          "dup-crate"
          []
          []
          []
          []
          []
          []
          []
          []
          []
          ""
          "h"
          []
          (error "must-not-fingerprint-before-duplicate-check")
      poisonInvalid =
        Artifact.CrateInterface
          ""
          []
          []
          []
          []
          []
          []
          []
          []
          []
          ""
          ""
          []
          (error "must-not-fingerprint-before-validate-interface")
  need "openInterfaceDependencies must reject duplicate crateId before fingerprinting" $
    case Artifact.openInterfaceDependencies [poisonDup, poisonDup] builtinIface of
      T.Left _ -> True
      T.Right _ -> False
  need "openInterfaceDependencies must reject invalid available interface before fingerprinting" $
    case Artifact.openInterfaceDependencies [poisonInvalid] builtinIface of
      T.Left _ -> True
      T.Right _ -> False
  -- P1 #5: Cold & warm CrateGraph.hashContractTable preserve QueryGraph.hashValue atom first-error order.
  let atomBoomVal = Wire.VNode 420 [Wire.VNode 70 [Wire.VNode 31 [Wire.VInt (error "id"), Wire.VText "x"]], Wire.VNode (-1) []]
  (_, warmContractTable) <- CrateGraph.hashContractTable CrateGraph.emptyContractHashTable (Wire.VNode 1 [Wire.VText "warm-seed"]) >>= ok
  eQHash <- catchErr (QueryGraph.hashValue atomBoomVal)
  eCold <- catchErr (CrateGraph.hashContractTable CrateGraph.emptyContractHashTable atomBoomVal)
  eWarm <- catchErr (CrateGraph.hashContractTable warmContractTable atomBoomVal)
  need "QueryGraph.hashValue and cold/warm hashContractTable must all report atom error 'id' first"
    (eQHash == Left "id" && eCold == Left "id" && eWarm == Left "id")
  -- P2: Direct differential parity between old writer (planLayoutRootBounded + encodeTablesOwned)
  --     and new flat writer (encodeRootBoundedWithWork) across 4 MiB +/- 1, UTF-8, limits, and laziness.
  let runOldWriter lims budget schema roots =
        case Wire.planLayoutRootBounded lims budget roots of
          T.Left e -> pure (T.Left e)
          T.Right (Wire.PlannedTables g t, u) -> do
            eb <- Wire.encodeTablesOwned schema g t
            pure $ case eb of
              T.Left e -> T.Left e
              T.Right b -> T.Right (b, u)
      sameWriterOk :: String -> Wire.Limits -> P.Int -> P.Int -> [Wire.Value] -> P.Int -> IO ()
      sameWriterOk label lims budget schema roots wantBytes = do
        oldRes <- runOldWriter lims budget schema roots
        newRes <- Wire.encodeRootBoundedWithWork lims budget schema roots
        case (oldRes, newRes) of
          (T.Right (b1, u1), T.Right (b2, u2)) -> do
            eq <- P.byteArrayEqual b1 b2
            sz <- P.lengthByteArray b2
            need (label ++ " used work mismatch") (u1 == u2)
            need (label ++ " byte mismatch") eq
            need (label ++ " size=" ++ show sz ++ " want=" ++ show wantBytes) (sz == wantBytes)
          (T.Left e1, T.Left e2) ->
            fail (label ++ ": expected Right " ++ show wantBytes ++ ", got Left (" ++ show e1 ++ ", " ++ show e2 ++ ")")
          _ -> fail (label ++ ": Left/Right mismatch between old and new Bitstream writers")
      sameWriterErr :: String -> Wire.Limits -> P.Int -> P.Int -> [Wire.Value] -> P.String -> IO ()
      sameWriterErr label lims budget schema roots wantErr = do
        oldRes <- runOldWriter lims budget schema roots
        newRes <- Wire.encodeRootBoundedWithWork lims budget schema roots
        case (oldRes, newRes) of
          (T.Left e1, T.Left e2) -> do
            need (label ++ " old error mismatch") (P.eqString e1 wantErr)
            need (label ++ " new error mismatch") (P.eqString e2 wantErr)
          _ -> fail (label ++ ": expected Left " ++ show wantErr ++ " from both Bitstream writers")
      chunk64k = H.literal (replicate 65536 'a')
      bigPrefix = P.concatStringList (replicate 64 chunk64k) -- 4194304 bytes
      mkSizedAscii n = P.stringSlice bigPrefix 0 n
      mkSizedUtf8 n = P.concatString (P.stringSlice bigPrefix 0 (n - 2)) "\x03b1" -- exact n UTF-8 bytes
      bigBudget = 16777216
  -- Exact 4 MiB - 1 (bulk), 4 MiB (bulk), 4 MiB + 1 (non-bulk) in ASCII and multi-byte UTF-8!
  sameWriterOk "Bitstream 4MiB-1 ASCII (bulk)" Wire.defaultLimits bigBudget 11 [Wire.VText (mkSizedAscii 4194217)] 4194303
  sameWriterOk "Bitstream 4MiB ASCII (bulk)" Wire.defaultLimits bigBudget 11 [Wire.VText (mkSizedAscii 4194218)] 4194304
  sameWriterOk "Bitstream 4MiB+1 ASCII (non-bulk)" Wire.defaultLimits bigBudget 11 [Wire.VText (mkSizedAscii 4194219)] 4194305
  sameWriterOk "Bitstream 4MiB-1 UTF-8 (bulk)" Wire.defaultLimits bigBudget 11 [Wire.VText (mkSizedUtf8 4194217)] 4194303
  sameWriterOk "Bitstream 4MiB UTF-8 (bulk)" Wire.defaultLimits bigBudget 11 [Wire.VText (mkSizedUtf8 4194218)] 4194304
  sameWriterOk "Bitstream 4MiB+1 UTF-8 (non-bulk)" Wire.defaultLimits bigBudget 11 [Wire.VText (mkSizedUtf8 4194219)] 4194305
  -- Limit rejections: maxNodes, maxBytes (validLimits single=total=80 hitting file byte limit), and root work budget.
  let limMaxNodes2 = Wire.Limits 268435456 1048576 16777216 134217728 2 16777216 16384 67108864
      limMaxBytes80 = Wire.Limits 80 1048576 80 80 4194304 16777216 16384 67108864
  sameWriterErr "Bitstream maxNodes exceeded" limMaxNodes2 1000 11 [Wire.VNode 1 [Wire.VInt 1, Wire.VInt 2]] "binary node count limit exceeded"
  sameWriterErr "Bitstream maxBytes exceeded" limMaxBytes80 1000 11 [Wire.VText "abc"] "binary file byte limit exceeded"
  sameWriterErr "Bitstream list count budget exceeded" Wire.defaultLimits 2 11 [Wire.VNode 1 [Wire.VInt 1, Wire.VInt 2]] "binary list count limit exceeded"
  sameWriterErr "Bitstream expanded-work budget exceeded" Wire.defaultLimits 2 11 [Wire.VNode 1 [Wire.VNode 2 [Wire.VInt 1]]] "binary expanded-work limit exceeded"
  -- Double error & lazy first VInt/VBits parity between old and new writers.
  sameWriterErr "Bitstream old-vs-new lazy first VInt before invalid tag" Wire.defaultLimits 1000 11
    [Wire.VNode 422 [Wire.VInt (error "early-int-diff"), Wire.VNode (-1) []]] "binary constructor tag out of range"
  sameWriterErr "Bitstream old-vs-new lazy first VBits before invalid tag" Wire.defaultLimits 1000 11
    [Wire.VNode 422 [Wire.VBits (error "early-bits-diff"), Wire.VNode (-1) []]] "binary constructor tag out of range"
  let sameWriterBoom label want roots = do
        ea <- catchErr (evaluate (Wire.planLayoutRootBounded Wire.defaultLimits 1000 roots))
        eb <- catchErr (Wire.encodeRootBoundedWithWork Wire.defaultLimits 1000 11 roots)
        need label (ea == Left want && eb == Left want)
  sameWriterBoom "Bitstream old-vs-new double VInt forces first" "vint-1"
    [Wire.VNode 422 [Wire.VInt (error "vint-1"), Wire.VInt (error "vint-2")]]
  sameWriterBoom "Bitstream old-vs-new double VBits forces first" "vbits-1"
    [Wire.VNode 422 [Wire.VBits (error "vbits-1"), Wire.VBits (error "vbits-2")]]
  where
    whenCount count used roots =
      if count == 0
        then need "empty planLayoutRootBounded used work should be 0" (used == 0)
        else do
          let okAtExact = case Wire.planLayoutRootBounded Wire.defaultLimits used roots of
                T.Right (_, u2) -> u2 == used
                T.Left _ -> False
              errAtMinus1 = case (Wire.planLayoutRootBounded Wire.defaultLimits (used - 1) roots, Wire.planRootBounded Wire.defaultLimits (used - 1) roots) of
                (T.Left a, T.Left b) -> P.eqString a b
                _ -> False
          need ("planLayoutRootBounded exact work boundary failed at count=" ++ show count) (okAtExact && errAtMinus1)
