-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Package.Manifest where

import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.BinaryCodec as Bytes
import qualified Bootstrap.Dependency as D
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.Layout as Layout
import qualified Bootstrap.Lexer as Lexer
import qualified Bootstrap.Map as Map
import qualified Bootstrap.Parser as P
import qualified Bootstrap.Set as Set
import qualified Bootstrap.Std as S
import Bootstrap.Types
import MLF.Primitive
import qualified Package.Distribution as Distribution
import qualified Package.Json as J
import qualified Package.OS as O
import qualified Package.Release as R
import qualified Package.Toml as Toml

data Package = Package String J.Json [Module]

data Module = Module String String String [String]

data PackageNode = PackageNode

data ModuleNode = ModuleNode

data ManifestMode = ManifestFullSyntax | ManifestHeaderOnly

data SourceProfileSpec
  = SourceProfileSpec String Bool String (Either String [(String, String)])

data PreparedSource
  = PreparedSource String String Bool String Bool [(String, String)] String String

data PreparedDetails
  = PreparedDetails PreparedSource SourceSyntax Lexer.Cursor String

data ClangIdentity
  = ClangIdentity String String

data PreparedCppKey
  = NoCppKey
  | WithCppKey ClangIdentity [(String, String)]

cppEnvKeys :: [String]
cppEnvKeys = O.words "SDKROOT MACOSX_DEPLOYMENT_TARGET CPATH C_INCLUDE_PATH LIBRARY_PATH"

readCppEnv :: IO [(String, String)]
readCppEnv =
  S.mapM
    ( \k -> do
        v <- getEnv k
        ioReturn (k, v)
    )
    cppEnvKeys

canonicalSourcePath :: String -> IO String
canonicalSourcePath source = do
  actual <- canonicalPath source
  ioReturn (O.normalize actual)

resolveClangIdentity :: String -> IO ClangIdentity
resolveClangIdentity clangCmd = do
  let name = if eqString clangCmd "" then "clang" else clangCmd
  resolved <- O.which name
  digest <- fileDigest resolved
  ioReturn (ClangIdentity resolved digest)

preparedSourceCacheKey ::
  String ->
  Bool ->
  String ->
  SourceProfileSpec ->
  PreparedCppKey ->
  String
preparedSourceCacheKey canonSource isHs rawDigest profile cppKey =
  let cppTag =
        case cppKey of
          NoCppKey -> O.pack ["no-cpp"]
          WithCppKey (ClangIdentity clangPath clangSha) envPairs ->
            O.pack
              [ "with-cpp",
                clangPath,
                clangSha,
                O.pack (S.map (\(k, v) -> O.pack [k, v]) envPairs)
              ]
   in O.pack
        [ "MLF-PREPARED-SOURCE-1",
          canonSource,
          if isHs then "1" else "0",
          rawDigest,
          sourceProfileCacheKey profile,
          cppTag
        ]

profileExpectedSyntax :: SourceProfileSpec -> String
profileExpectedSyntax (SourceProfileSpec expected _ _ _) = expected

profileAllowGuestHs :: SourceProfileSpec -> Bool
profileAllowGuestHs (SourceProfileSpec _ allow _ _) = allow

profileDeclared :: SourceProfileSpec -> String
profileDeclared (SourceProfileSpec _ _ declared _) = declared

profileCppDefinesResult :: SourceProfileSpec -> Either String [(String, String)]
profileCppDefinesResult (SourceProfileSpec _ _ _ defines) = defines

preparedRawDigest :: PreparedSource -> String
preparedRawDigest (PreparedSource raw _ _ _ _ _ _ _) = raw

preparedSyntax :: PreparedSource -> String
preparedSyntax (PreparedSource _ syntax _ _ _ _ _ _) = syntax

preparedNeedsStaging :: PreparedSource -> Bool
preparedNeedsStaging (PreparedSource _ _ staging _ _ _ _ _) = staging

preparedGuestProfile :: PreparedSource -> String
preparedGuestProfile (PreparedSource _ _ _ guest _ _ _ _) = guest

preparedUsesCpp :: PreparedSource -> Bool
preparedUsesCpp (PreparedSource _ _ _ _ uses _ _ _) = uses

preparedCppDefines :: PreparedSource -> [(String, String)]
preparedCppDefines (PreparedSource _ _ _ _ _ defines _ _) = defines

preparedStagedDigest :: PreparedSource -> String
preparedStagedDigest (PreparedSource _ _ _ _ _ _ staged _) = staged

preparedStagedText :: PreparedSource -> String
preparedStagedText (PreparedSource _ _ _ _ _ _ _ text) = text

defaultBaseVersion :: String
defaultBaseVersion = "4.17.0"

canonicalExpectedSyntax :: String -> String
canonicalExpectedSyntax declared =
  if eqString declared "haskell2010" then "mlf-haskell-v1" else declared

isGuestProfileName :: String -> Bool
isGuestProfileName declared =
  eqString declared "mlf-haskell-v1" || eqString declared "haskell2010"

validCppIdent :: String -> Bool
validCppIdent text =
  let size = stringLength text
      isFirst c = lower c || upper c || c == 95
      isTail c = isFirst c || digit c
      loop i =
        if i >= size
          then True
          else isTail (stringCodeAt text i) && loop (i + 1)
   in size > 0 && isFirst (stringCodeAt text 0) && loop 1

findCharCode :: Int -> String -> Int -> Int -> Int
findCharCode target text i size =
  if i >= size
    then 0 - 1
    else if stringCodeAt text i == target then i else findCharCode target text (i + 1) size

macroBaseName :: String -> String
macroBaseName key =
  let open = findCharCode 40 key 0 (stringLength key)
   in if open < 0 then key else stringSlice key 0 open

validCppMacroKey :: String -> Bool
validCppMacroKey key =
  let size = stringLength key
      open = findCharCode 40 key 0 size
      close = findCharCode 41 key 0 size
   in if size == 0
        then False
        else
          if open < 0
            then close < 0 && validCppIdent key
            else
              let base = stringSlice key 0 open
                  interior = stringSlice key (open + 1) (close - open - 1)
                  noExtraParens =
                    findCharCode 40 interior 0 (stringLength interior) < 0
                      && findCharCode 41 interior 0 (stringLength interior) < 0
               in close == size - 1
                    && validCppIdent base
                    && noExtraParens
                    && ( eqString interior ""
                           || let params = O.split 44 interior
                               in S.all validCppIdent params
                                    && S.length params == S.length (S.nubBy eqString params)
                       )

validCppMacroValue :: String -> Bool
validCppMacroValue text =
  let size = stringLength text
      loop i =
        if i >= size
          then True
          else
            let c = stringCodeAt text i
             in c /= 0 && c /= 10 && c /= 13 && loop (i + 1)
   in loop 0

validateCppDefines :: String -> J.Json -> IO ()
validateCppDefines canonicalSyntax obj =
  if S.not (J.has "cpp-defines" obj)
    then ioReturn ()
    else do
      O.require
        (S.not (eqString canonicalSyntax "shared-haskell-v1"))
        "cpp-defines is not allowed under shared-haskell-v1"
      case J.get "cpp-defines" obj of
        J.Object entries -> do
          let checkEntry seen items =
                case items of
                  [] -> ioReturn ()
                  (k, v) : rest -> do
                    O.require (validCppMacroKey k) ("invalid cpp-defines macro name: " ++ k)
                    let base = macroBaseName k
                    O.require
                      (S.not (Set.member compareString base seen))
                      ("duplicate cpp-defines macro: " ++ base)
                    case v of
                      J.String val ->
                        O.require
                          (validCppMacroValue val)
                          ("cpp-defines value must be a single-line string: " ++ k)
                      _ -> O.fatal ("cpp-defines value must be a string: " ++ k)
                    let nextSeen = Set.insert compareString base seen
                     in seq nextSeen (checkEntry nextSeen rest)
          checkEntry Set.empty entries
        _ -> O.fatal "cpp-defines must be a table"

stripLeadingZeros :: String -> String
stripLeadingZeros text =
  let size = stringLength text
      loop i =
        if i + 1 < size && stringCodeAt text i == 48
          then loop (i + 1)
          else stringSlice text i (size - i)
   in if size == 0 then "0" else loop 0

normalizeVersionComponent :: String -> Either String String
normalizeVersionComponent part =
  let norm = stripLeadingZeros part
   in if stringLength norm > 9
        then Left ("CPP MIN_VERSION component exceeds supported 9-digit range: " ++ part)
        else Right norm

minVersionMacro :: String -> Either String String
minVersionMacro version =
  let buildMacro majS minS patS = do
        maj <- normalizeVersionComponent majS
        minor <- normalizeVersionComponent minS
        pat <- normalizeVersionComponent patS
        Right
          ( "(((a)<"
              ++ maj
              ++ ")||((a)=="
              ++ maj
              ++ "&&(b)<"
              ++ minor
              ++ ")||((a)=="
              ++ maj
              ++ "&&(b)=="
              ++ minor
              ++ "&&(c)<="
              ++ pat
              ++ "))"
          )
   in if S.not (validVersion version)
        then Left ("invalid version for CPP MIN_VERSION macro: " ++ version)
        else case O.split 46 version of
          [majS, minS, patS] -> buildMacro majS minS patS
          [majS, minS, patS, _] -> buildMacro majS minS patS
          _ -> Left ("invalid version for CPP MIN_VERSION macro: " ++ version)

sanitizeMacroName :: String -> String
sanitizeMacroName name = O.replace "-" "_" name

insertCppDefinesFrom :: J.Json -> Map String (String, String) -> Map String (String, String)
insertCppDefinesFrom obj acc =
  case J.getOr "cpp-defines" J.empty obj of
    J.Object entries ->
      S.foldlStrict
        ( \m entry ->
            case entry of
              (k, J.String val) -> Map.insert compareString (macroBaseName k) (k, val) m
              _ -> m
        )
        acc
        entries
    _ -> acc

effectiveCppDefines :: [(String, String)] -> J.Json -> Maybe J.Json -> Either String [(String, String)]
effectiveCppDefines depVersions pkgJson maybeTarget = do
  baseMacro <- minVersionMacro defaultBaseVersion
  let baseSeed =
        Map.insert
          compareString
          "MIN_VERSION_base"
          ("MIN_VERSION_base(a,b,c)", baseMacro)
          Map.empty
      addDeps acc items =
        case items of
          [] -> Right acc
          (depName, depVer) : rest -> do
            macroVal <- minVersionMacro depVer
            let macro = "MIN_VERSION_" ++ sanitizeMacroName depName
                next = Map.insert compareString macro (macro ++ "(a,b,c)", macroVal) acc
             in seq next (addDeps next rest)
  withDeps <- addDeps baseSeed depVersions
  let withPkg = insertCppDefinesFrom pkgJson withDeps
      withTarget =
        case maybeTarget of
          Nothing -> withPkg
          Just target -> insertCppDefinesFrom target withPkg
  Right (S.map S.snd (Map.toList withTarget))

cppDefinesJson :: [(String, String)] -> J.Json
cppDefinesJson defines =
  J.Object (S.map (\(k, v) -> (k, J.str v)) defines)

makeSourceProfile :: String -> [(String, String)] -> J.Json -> Maybe J.Json -> SourceProfileSpec
makeSourceProfile declared depVersions pkgJson maybeTarget =
  let canonical = canonicalExpectedSyntax declared
      allowGuest = isGuestProfileName declared
      defines =
        if eqString canonical "shared-haskell-v1"
          then Right []
          else effectiveCppDefines depVersions pkgJson maybeTarget
   in SourceProfileSpec canonical allowGuest declared defines

encodeProfileDefinesKey :: Either String [(String, String)] -> [String]
encodeProfileDefinesKey defines =
  case defines of
    Left err -> ["<cpp-error>:" ++ err]
    Right ds -> S.map (\(k, v) -> k ++ ("=" ++ v)) ds

sourceProfileCacheKey :: SourceProfileSpec -> String
sourceProfileCacheKey (SourceProfileSpec canonical allowGuest declared defines) =
  if eqString canonical "shared-haskell-v1"
    then ""
    else
      O.pack
        ( canonical
            : (if allowGuest then "1" else "0")
            : declared
            : encodeProfileDefinesKey defines
        )

sourceProfileCompatibilityKey :: SourceProfileSpec -> String
sourceProfileCompatibilityKey (SourceProfileSpec canonical allowGuest _ defines) =
  if eqString canonical "shared-haskell-v1"
    then ""
    else
      O.pack
        ( canonical
            : (if allowGuest then "1" else "0")
            : encodeProfileDefinesKey defines
        )

moduleCacheKey :: String -> SourceProfileSpec -> String
moduleCacheKey source profile =
  let expected = profileExpectedSyntax profile
      allowGuest = profileAllowGuestHs profile
      isHs = Lexer.sourceHasSuffix source ".hs"
   in if eqString expected "shared-haskell-v1" || (S.not allowGuest && isHs)
        then source
        else
          let key = sourceProfileCacheKey profile
           in if eqString key "" then source else source ++ (O.nul ++ key)

rawAnchorKey :: String -> String
rawAnchorKey source = O.nul ++ ("raw" ++ (O.nul ++ source))

clangFromOptions :: J.Json -> String
clangFromOptions options = J.getText "clang" "clang" options

stripTrailingSlash :: String -> String
stripTrailingSlash path =
  if stringLength path > 1 && S.not (stringLength path == 3 && stringCodeAt path 1 == 58) && O.ends "/" path
    then stripTrailingSlash (stringSlice path 0 (stringLength path - 1))
    else path

tempRootDir :: IO String
tempRootDir = do
  t1 <- getEnv "TMPDIR"
  t2 <- if eqString t1 "" then getEnv "TEMP" else ioReturn t1
  t3 <- if eqString t2 "" then getEnv "TMP" else ioReturn t2
  let raw = if eqString t3 "" then "/tmp" else t3
      clean = stripTrailingSlash (O.normalize raw)
  O.mkdir clean
  canonicalPath clean

isCppHorizontalSpace :: Int -> Bool
isCppHorizontalSpace c = c == 32 || c == 9 || c == 11 || c == 12

isCppIdentChar :: Int -> Bool
isCppIdentChar c = lower c || upper c || digit c || c == 95

skipCppSplice :: String -> Int -> Int -> Int
skipCppSplice text size i =
  if i < size && stringCodeAt text i == 92
    then
      let skipH j =
            if j < size && isCppHorizontalSpace (stringCodeAt text j)
              then skipH (j + 1)
              else j
          j = skipH (i + 1)
       in if j < size
            then
              let c = stringCodeAt text j
               in if c == 10
                    then skipCppSplice text size (j + 1)
                    else
                      if c == 13
                        then
                          let next = if j + 1 < size && stringCodeAt text (j + 1) == 10 then j + 2 else j + 1
                           in skipCppSplice text size next
                        else i
            else i
    else i

nextCppChar :: String -> Int -> Int -> (Int, Int)
nextCppChar text size i =
  let p = skipCppSplice text size i
   in if p >= size then (0 - 1, size) else (stringCodeAt text p, p + 1)

skipCppBlockComment :: String -> Int -> Int -> Int
skipCppBlockComment text size i =
  case nextCppChar text size i of
    (c, next) ->
      if c < 0
        then size
        else
          if c == 42
            then case nextCppChar text size next of
              (c2, next2) -> if c2 == 47 then next2 else skipCppBlockComment text size next
            else skipCppBlockComment text size next

isForbiddenCppDirective :: String -> Bool
isForbiddenCppDirective name =
  eqString name "include"
    || eqString name "include_next"
    || eqString name "import"

-- Reject external header inclusion directives directly on the in-memory source
-- text following C preprocessor logical line splicing, digraphs, block
-- comments, and quoted literals so the contract is independent of working
-- directory or host include paths.
checkCppNoIncludes :: String -> String -> Either String ()
checkCppNoIncludes sourcePath text =
  let size = stringLength text
      readIdent i count revCodes =
        case nextCppChar text size i of
          (c, next) ->
            if c >= 0 && isCppIdentChar c
              then
                let nextCount = count + 1
                    nextRev = if count < 20 then c : revCodes else revCodes
                 in seq nextCount (seq nextRev (readIdent next nextCount nextRev))
              else (count, S.reverse revCodes, i)
      codesToString cs = S.concatStrings (S.map stringFromCode cs)
      checkDirective i =
        case nextCppChar text size i of
          (c, next) ->
            if c < 0 || c == 10 || c == 13
              then scanLineStart next
              else
                if isCppHorizontalSpace c
                  then checkDirective next
                  else
                    if c == 47
                      then case nextCppChar text size next of
                        (c2, next2) ->
                          if c2 == 42
                            then checkDirective (skipCppBlockComment text size next2)
                            else scanLineRest next
                      else
                        if isCppIdentChar c
                          then case readIdent i 0 [] of
                            (count, identCodes, afterIdent) ->
                              if count <= 20 && isForbiddenCppDirective (codesToString identCodes)
                                then Left (sourcePath ++ ": CPP include directives are not allowed")
                                else scanLineRest afterIdent
                          else scanLineRest next
      skipString i =
        case nextCppChar text size i of
          (c, next) ->
            if c < 0 || c == 10 || c == 13
              then scanLineStart next
              else
                if c == 34
                  then scanLineRest next
                  else
                    if c == 92
                      then case nextCppChar text size next of
                        (c2, next2) ->
                          if c2 < 0 || c2 == 10 || c2 == 13
                            then scanLineStart next2
                            else skipString next2
                      else skipString next
      scanLineRest i =
        case nextCppChar text size i of
          (c, next) ->
            if c < 0
              then Right ()
              else
                if c == 10 || c == 13
                  then scanLineStart next
                  else
                    if c == 34
                      then skipString next
                      else
                        if c == 39
                          then case nextCppChar text size next of
                            (c2, next2) ->
                              if c2 == 92
                                then case nextCppChar text size next2 of
                                  (c3, next3) ->
                                    if c3 >= 0 && c3 /= 10 && c3 /= 13
                                      then case nextCppChar text size next3 of
                                        (c4, next4) -> if c4 == 39 then scanLineRest next4 else scanLineRest next
                                      else scanLineRest next
                                else
                                  if c2 >= 0 && c2 /= 10 && c2 /= 13 && c2 /= 39
                                    then case nextCppChar text size next2 of
                                      (c3, next3) -> if c3 == 39 then scanLineRest next3 else scanLineRest next
                                    else scanLineRest next
                          else
                            if c == 47
                              then case nextCppChar text size next of
                                (c2, next2) ->
                                  if c2 == 42
                                    then scanLineRest (skipCppBlockComment text size next2)
                                    else scanLineRest next
                              else scanLineRest next
      scanLineStart i =
        case nextCppChar text size i of
          (c, next) ->
            if c < 0
              then Right ()
              else
                if c == 10 || c == 13 || isCppHorizontalSpace c
                  then scanLineStart next
                  else
                    if c == 35
                      then checkDirective next
                      else
                        if c == 37
                          then case nextCppChar text size next of
                            (c2, next2) ->
                              if c2 == 58
                                then checkDirective next2
                                else scanLineRest next
                          else
                            if c == 47
                              then case nextCppChar text size next of
                                (c2, next2) ->
                                  if c2 == 42
                                    then scanLineStart (skipCppBlockComment text size next2)
                                    else scanLineRest next
                              else scanLineRest i
   in scanLineStart 0

runCppPreprocessor :: String -> [(String, String)] -> String -> String -> IO (String, String)
runCppPreprocessor clangCmd defines sourcePath rawText = do
  case checkCppNoIncludes sourcePath rawText of
    Left err -> O.fatal err
    Right () -> ioReturn ()
  ClangIdentity clangPath shaBefore <- resolveClangIdentity clangCmd
  result <- runCppPreprocessorVerified clangPath defines sourcePath rawText
  ClangIdentity pathAfter shaAfter <- resolveClangIdentity clangCmd
  O.require
    (eqString pathAfter clangPath && eqString shaAfter shaBefore)
    ("clang changed during CPP preprocessing: " ++ clangPath)
  ioReturn result

runCppPreprocessorVerified :: String -> [(String, String)] -> String -> String -> IO (String, String)
runCppPreprocessorVerified clangPath defines sourcePath rawText = do
  tmpRoot <- tempRootDir
  workDir <- O.temporaryDirectory tmpRoot (tmpRoot ++ "/mlf-cpp-")
  let defineArg (k, v) = if eqString v "" then "-D" ++ k else "-D" ++ (k ++ ("=" ++ v))
      argv =
        S.concat
          [ [ clangPath,
              "-E",
              "-P",
              "-traditional-cpp",
              "-x",
              "c",
              "-undef",
              "-nostdinc",
              "-Wno-invalid-pp-token",
              "-Wno-unicode",
              "-Wno-trigraphs"
            ],
            S.map defineArg defines,
            ["-"]
          ]
      inFile = workDir ++ "/in.hs"
      outFile = workDir ++ "/out.emlf"
      errFile = workDir ++ "/err.txt"
  outcome <-
    O.catchAnyFatal
      ( do
          writeFile inFile rawText
          code <- O.exec "" argv inFile outFile errFile 300
          if code /= 0
            then do
              errText <- O.readOptional errFile
              O.fatal
                ( sourcePath
                    ++ ( ": CPP preprocessing failed ("
                           ++ ( showInt code
                                  ++ ( ")"
                                         ++ (if eqString (O.trim errText) "" then "" else ": " ++ errText)
                                     )
                              )
                       )
                )
            else do
              raw <- Storage.readRaw outFile
              case raw of
                Left err -> O.fatal (sourcePath ++ (": " ++ err))
                Right bytes -> do
                  digest <- byteArrayDigest bytes
                  decoded <- Bytes.strictUtf8 Storage.maxBytes bytes
                  case decoded of
                    Left err -> O.fatal (sourcePath ++ (": CPP output " ++ err))
                    Right text -> ioReturn (digest, text)
      )
  case outcome of
    Right result -> do
      O.remove workDir
      ioReturn result
    Left (O.FatalError msg) -> do
      _ <- O.catchAnyFatal (O.remove workDir)
      O.fatal msg
    Left (O.RawIOError err) -> do
      _ <- O.catchAnyFatal (O.remove workDir)
      ioError err

guestParsePath :: Bool -> String -> String
guestParsePath allowGuestHs source =
  if allowGuestHs && Lexer.sourceHasSuffix source ".hs"
    then source ++ ".emlf"
    else source

remapParseError :: String -> String -> String -> String
remapParseError parseName source err =
  if eqString parseName source then err else O.replace parseName source err

prepareSourceDetailed :: String -> SourceProfileSpec -> String -> IO PreparedDetails
prepareSourceDetailed = prepareSourceDetailedWithExpected Nothing Nothing

prepareSourceDetailedCached :: Maybe LoadCache -> String -> SourceProfileSpec -> String -> IO PreparedDetails
prepareSourceDetailedCached cache = prepareSourceDetailedWithExpected cache Nothing

prepareSourceDetailedWithExpected ::
  Maybe LoadCache ->
  Maybe ClangIdentity ->
  String ->
  SourceProfileSpec ->
  String ->
  IO PreparedDetails
prepareSourceDetailedWithExpected cache expectedClang clangCmd profile source = do
  let expected = profileExpectedSyntax profile
      allowGuest = profileAllowGuestHs profile
      declared = profileDeclared profile
      isHs = Lexer.sourceHasSuffix source ".hs"
  checkExpectedSourceSyntax declared
  (rawDigest, rawText) <- readTextWithDigest source
  let canCpp = S.not (eqString expected "shared-haskell-v1") && (allowGuest || S.not isHs)
  usesCppFlag <-
    if canCpp
      then case Lexer.sourceDeclaresCpp source rawText of
        Left err -> O.fatal err
        Right flag -> ioReturn flag
      else ioReturn False
  let finishFromPrepared prep effectiveText = do
        (syntax, _, end) <-
          case Lexer.selectSourcePrologueDetailsFor allowGuest source effectiveText of
            Left err -> O.fatal err
            Right details -> ioReturn details
        ioReturn (PreparedDetails prep syntax end effectiveText)
      buildPrepared usesCpp defs effectiveDigest effectiveText = do
        (syntax, _, end) <-
          case Lexer.selectSourcePrologueDetailsFor allowGuest source effectiveText of
            Left err -> O.fatal err
            Right details -> ioReturn details
        case Lexer.checkSourceDirectives syntax source effectiveText end of
          Left err -> O.fatal err
          Right () -> ioReturn ()
        let syntaxName = Lexer.sourceSyntaxName syntax
        O.require
          (eqString expected "" || eqString expected syntaxName)
          (source ++ ": source-syntax does not match source marker")
        let needsStaging = usesCpp || (allowGuest && isHs && S.not (Lexer.isSharedSyntax syntax))
            guestProfile = if allowGuest && isHs then declared else ""
            prepared =
              PreparedSource
                rawDigest
                syntaxName
                needsStaging
                guestProfile
                usesCpp
                defs
                effectiveDigest
                (if needsStaging then effectiveText else "")
        ioReturn (PreparedDetails prepared syntax end effectiveText)
  if usesCppFlag
    then do
      -- Preserve exact pre-check order: macro/PVP defines -> forbidden include directives -> clang lookup.
      defs <-
        case profileCppDefinesResult profile of
          Left err -> O.fatal err
          Right ds -> ioReturn ds
      case checkCppNoIncludes source rawText of
        Left err -> O.fatal err
        Right () -> ioReturn ()
      clangId@(ClangIdentity clangPath shaBefore) <- resolveClangIdentity clangCmd
      case expectedClang of
        Just (ClangIdentity expectedPath expectedSha) ->
          O.require
            (eqString clangPath expectedPath && eqString shaBefore expectedSha)
            ("clang changed during build/test: " ++ clangPath)
        Nothing -> ioReturn ()
      let runChecked = do
            (prepDigest, prepText) <- runCppPreprocessorVerified clangPath defs source rawText
            ClangIdentity pathAfter shaAfter <- resolveClangIdentity clangCmd
            O.require
              (eqString pathAfter clangPath && eqString shaAfter shaBefore)
              ("clang changed during CPP preprocessing: " ++ clangPath)
            buildPrepared True defs prepDigest prepText
      case cache of
        Nothing -> runChecked
        Just (LoadCache _ _ _ _ _ prepSlot) -> do
          canonSource <- canonicalSourcePath source
          cppEnv <- readCppEnv
          let key = preparedSourceCacheKey canonSource isHs rawDigest profile (WithCppKey clangId cppEnv)
          saved <- stToIO (readSTArray prepSlot 0)
          case Map.lookup compareString key saved of
            Just prep ->
              if preparedUsesCpp prep && eqString (preparedRawDigest prep) rawDigest
                then finishFromPrepared prep (preparedStagedText prep)
                else do
                  details@(PreparedDetails prepared _ _ _) <- runChecked
                  after <- stToIO (readSTArray prepSlot 0)
                  stToIO (writeSTArray prepSlot 0 (Map.insert compareString key prepared after))
                  ioReturn details
            Nothing -> do
              details@(PreparedDetails prepared _ _ _) <- runChecked
              after <- stToIO (readSTArray prepSlot 0)
              stToIO (writeSTArray prepSlot 0 (Map.insert compareString key prepared after))
              ioReturn details
    else case cache of
      Nothing -> buildPrepared False [] rawDigest rawText
      Just (LoadCache _ _ _ _ _ prepSlot) -> do
        canonSource <- canonicalSourcePath source
        let key = preparedSourceCacheKey canonSource isHs rawDigest profile NoCppKey
        saved <- stToIO (readSTArray prepSlot 0)
        case Map.lookup compareString key saved of
          Just prep ->
            if S.not (preparedUsesCpp prep) && eqString (preparedRawDigest prep) rawDigest
              then finishFromPrepared prep rawText
              else do
                details@(PreparedDetails prepared _ _ _) <- buildPrepared False [] rawDigest rawText
                after <- stToIO (readSTArray prepSlot 0)
                stToIO (writeSTArray prepSlot 0 (Map.insert compareString key prepared after))
                ioReturn details
          Nothing -> do
            details@(PreparedDetails prepared _ _ _) <- buildPrepared False [] rawDigest rawText
            after <- stToIO (readSTArray prepSlot 0)
            stToIO (writeSTArray prepSlot 0 (Map.insert compareString key prepared after))
            ioReturn details

prepareSourceForProfile :: String -> SourceProfileSpec -> String -> IO PreparedSource
prepareSourceForProfile = prepareSourceForProfileCached Nothing

prepareSourceForProfileWithExpected :: Maybe ClangIdentity -> String -> SourceProfileSpec -> String -> IO PreparedSource
prepareSourceForProfileWithExpected expectedClang clangCmd profile source = do
  PreparedDetails prepared _ _ _ <- prepareSourceDetailedWithExpected Nothing expectedClang clangCmd profile source
  ioReturn prepared

prepareSourceForProfileCached :: Maybe LoadCache -> String -> SourceProfileSpec -> String -> IO PreparedSource
prepareSourceForProfileCached cache clangCmd profile source = do
  PreparedDetails prepared _ _ _ <- prepareSourceDetailedCached cache clangCmd profile source
  ioReturn prepared

packageTargetForCrate :: Package -> String -> String -> Maybe J.Json
packageTargetForCrate p kind codegenIdentity =
  if eqString kind "library"
    then Nothing
    else
      if O.starts "target-" kind
        then
          let name = O.drop 7 kind
              execs = J.getObject "executables" (packageData p)
              tests = J.getObject "tests" (packageData p)
              testName = if O.starts "test-" name then O.drop 5 name else name
           in if O.ends ("/target-e-" ++ name) codegenIdentity
                then if J.has name execs then Just (J.get name execs) else Nothing
                else
                  if O.ends ("/target-t-" ++ name) codegenIdentity
                    then if J.has testName tests then Just (J.get testName tests) else Nothing
                    else
                      if O.starts "test-" name && J.has testName tests && S.not (J.has name execs)
                        then Just (J.get testName tests)
                        else
                          if J.has name execs
                            then Just (J.get name execs)
                            else if J.has testName tests then Just (J.get testName tests) else Nothing
        else Nothing

crateSourceProfile :: PackageGraph -> Package -> Maybe J.Json -> SourceProfileSpec
crateSourceProfile graph p maybeTarget =
  let pkgJson = packageData p
      declared =
        case maybeTarget of
          Nothing -> sourceSyntaxExpectation pkgJson ""
          Just target -> sourceSyntaxExpectation target (sourceSyntaxExpectation pkgJson "")
      deps =
        case maybeTarget of
          Nothing -> directPackages graph p
          Just target -> targetDependencies graph p target
      depVersions = S.map (\q -> (packageName q, J.getText "version" "" (packageData q))) deps
   in makeSourceProfile declared depVersions pkgJson maybeTarget

modeSatisfies :: ManifestMode -> ManifestMode -> Bool
modeSatisfies cached requested =
  case (cached, requested) of
    (ManifestFullSyntax, _) -> True
    (ManifestHeaderOnly, ManifestHeaderOnly) -> True
    (ManifestHeaderOnly, ManifestFullSyntax) -> False

strongerMode :: ManifestMode -> ManifestMode -> ManifestMode
strongerMode a b =
  case (a, b) of
    (ManifestFullSyntax, _) -> ManifestFullSyntax
    (_, ManifestFullSyntax) -> ManifestFullSyntax
    _ -> ManifestHeaderOnly

data PackageGraph
  = PackageGraph
      (V.Index PackageNode)
      (D.NamedGraph PackageNode Package)
      (D.NamedGraph ModuleNode Module)
      [V.Index ModuleNode]
      Bool
      ManifestMode
      (Map String (ManifestMode, (String, (String, Module))))
      (Map String String)
      (Map String String)
      (Map String PreparedSource)

data LoadCache
  = LoadCache
      ManifestMode
      (STArray IOWorld (Map String (ManifestMode, (String, (String, Module)))))
      (STArray IOWorld (Map String (ManifestMode, (String, String))))
      (STArray IOWorld (Map String String))
      (STArray IOWorld (Map String String))
      (STArray IOWorld (Map String PreparedSource))

newLoadCache :: ManifestMode -> IO LoadCache
newLoadCache mode = do
  moduleSlot <- stToIO (newSTArray 1 Map.empty)
  syntaxSlot <- stToIO (newSTArray 1 Map.empty)
  manifestSlot <- stToIO (newSTArray 1 Map.empty)
  bindingSlot <- stToIO (newSTArray 1 Map.empty)
  preparedSlot <- stToIO (newSTArray 1 Map.empty)
  ioReturn (LoadCache mode moduleSlot syntaxSlot manifestSlot bindingSlot preparedSlot)

loadCachePreparedSources :: LoadCache -> IO (Map String PreparedSource)
loadCachePreparedSources (LoadCache _ _ _ _ _ preparedSlot) =
  stToIO (readSTArray preparedSlot 0)

packageRoot (Package path _ _) = O.parent path

packagePath (Package path _ _) = path

packageData (Package _ value _) = value

packageName p = J.getText "name" "" (packageData p)

isRelease p = J.has "release-sha256" (packageData p)

isModuleRelease p = isRelease p && J.getBool "module-release" False (packageData p)

crateIdentity p kind =
  (packageName p ++ ("/" ++ (J.getText "version" "" (packageData p) ++ ("/" ++ kind))))

packageModules (Package _ _ modules) = modules

moduleName (Module name _ _ _) = name

moduleSource (Module _ _ source _) = source

moduleOwner (Module _ owner _ _) = owner

moduleImports (Module _ _ _ imports) = imports

keys value = S.map S.fst (J.items value)

requireId :: forall d a. String -> D.NamedGraph d a -> String -> V.Index d
requireId label graph name = S.fromMaybe (panic (label ++ name)) (D.graphId graph name)

buildPackageGraph root ps ms =
  buildPackageGraphUsing root ps ms False ManifestFullSyntax Map.empty Map.empty Map.empty Map.empty

buildPackageGraphWithCache mode root ps ms parsed manifests bindings prepared =
  buildPackageGraphUsing root ps ms True mode parsed manifests bindings prepared

buildPackageGraphUsing root ps ms validated mode parsed manifests bindings prepared =
  let pkgs =
        D.buildGraph
          packageName
          (\p -> S.sortBy compareString (keys (J.getObject "dependencies" (packageData p))))
          (\name -> panic ("missing package " ++ name))
          ps
      mods = D.buildGraph moduleName moduleImports (\name -> panic ("missing module " ++ name)) ms
      roots = S.map (requireId "missing module " mods) (S.sortBy compareString (S.map moduleName ms))
      order = S.reverse (D.finishOrder (D.graphRows mods) roots)
   in PackageGraph (requireId "missing package " pkgs root) pkgs mods order validated mode parsed manifests bindings prepared

packageGraph (PackageGraph _ pkgs _ _ _ _ _ _ _ _) = pkgs

rootPackage (PackageGraph root pkgs _ _ _ _ _ _ _ _) = V.at (D.graphNodes pkgs) root

packages graph = V.toList (D.graphNodes (packageGraph graph))

modules (PackageGraph _ _ mods order _ _ _ _ _ _) = S.map (V.at (D.graphNodes mods)) order

packageValidated (PackageGraph _ _ _ _ validated _ _ _ _ _) = validated

packageManifestMode (PackageGraph _ _ _ _ _ mode _ _ _ _) = mode

packageValidatedModules (PackageGraph _ _ _ _ _ _ parsed _ _ _) = parsed

packageValidatedManifests (PackageGraph _ _ _ _ _ _ _ manifests _ _) = manifests

packageValidatedBindings (PackageGraph _ _ _ _ _ _ _ _ bindings _) = bindings

packagePreparedSources (PackageGraph _ _ _ _ _ _ _ _ _ prepared) = prepared

packageId graph = requireId "missing package " (packageGraph graph)

packageAt graph = V.at (D.graphNodes (packageGraph graph))

directPackages graph p =
  S.map (packageAt graph) (D.neighbors (D.graphRows (packageGraph graph)) (packageId graph (packageName p)))

lower n = ((n >= 97) && (n <= 122))

upper n = ((n >= 65) && (n <= 90))

digit n = ((n >= 48) && (n <= 57))

codes text = S.map (stringCodeAt text) (S.range 0 (stringLength text - 1))

validName text =
  ( (stringLength text > 0)
      && ( lower (stringCodeAt text 0)
             && S.all (\c -> (lower c || (digit c || (c == 45)))) (codes text)
         )
  )

validModule text = validModuleFor False text

validModuleFor allowPrelude text =
  ( S.all
      ( \part ->
          ( (stringLength part > 0)
              && ( upper (stringCodeAt part 0)
                     && S.all
                       (\c -> (lower c || (upper c || (digit c || ((c == 95) || (c == 39))))))
                       (codes part)
                 )
          )
      )
      (O.split 46 text)
      && S.not (eqString text "MLF.Primitive" || (eqString text "Prelude" && S.not allowPrelude))
  )

validVersion :: String -> Bool
validVersion text =
  let parts = O.split 46 text
      count = S.length parts
   in (count == 3 || count == 4)
        && S.all (\part -> stringLength part > 0 && S.all digit (codes part)) parts

allowPreludeModule package kind =
  eqString kind "library"
    && J.getBool "allow-prelude-module" False (packageData package)
    && P.isAuthorizedBaseLibraryIdentity (crateIdentity package kind)

localFile root value =
  do
    let name = J.text value
    O.require
      ((stringLength name > 0) && (S.not (O.absolute name) && S.not (O.drivePath name)))
      "source paths must be relative"
    present <- fileExists (O.join root name)
    O.require present ("missing source: " ++ O.join root name)
    actual <- canonicalPath (O.join root name)
    let path = O.normalize actual
    O.require (O.starts (root ++ "/") path) ("source path outside package: " ++ path)
    ioReturn path

declaredBindingKey root name = root ++ (stringFromCode 0 ++ name)

localFileBound :: Maybe LoadCache -> String -> J.Json -> IO String
localFileBound cache root value =
  do
    path <- localFile root value
    case cache of
      Nothing -> ioReturn path
      Just (LoadCache _ _ _ _ bindSlot _) ->
        do
          let key = declaredBindingKey root (J.text value)
          saved <- stToIO (readSTArray bindSlot 0)
          case Map.lookup compareString key saved of
            Just expected ->
              do
                O.require
                  (eqString path expected)
                  "package sources or manifests changed during build/test"
                ioReturn path
            Nothing ->
              do
                stToIO (writeSTArray bindSlot 0 (Map.insert compareString key path saved))
                ioReturn path

localFileFromGraph :: PackageGraph -> String -> J.Json -> IO String
localFileFromGraph graph root value =
  do
    path <- localFile root value
    if packageValidated graph
      then do
        let key = declaredBindingKey root (J.text value)
        case Map.lookup compareString key (packageValidatedBindings graph) of
          Just expected ->
            do
              O.require
                (eqString path expected)
                "package sources or manifests changed during build/test"
              ioReturn path
          Nothing -> O.fatal "package sources or manifests changed during build/test"
      else ioReturn path

readTextWithDigest :: String -> IO (String, String)
readTextWithDigest path =
  do
    raw <- Storage.readRaw path
    case raw of
      Left error -> O.fatal error
      Right bytes ->
        do
          digest <- byteArrayDigest bytes
          decoded <- Bytes.strictUtf8 Storage.maxBytes bytes
          case decoded of
            Left error -> O.fatal error
            Right text -> ioReturn (digest, text)

readModule owner source = readModuleWithSyntax "" owner source

readModuleWithSyntax expected owner source =
  do
    parsed <- readModuleWithSyntaxDigest expected owner source
    case parsed of
      (_, (_, m)) -> ioReturn m

filterModuleImports :: [Import] -> [String]
filterModuleImports imports =
  let go seen acc xs =
        case xs of
          [] -> S.reverse acc
          Import name _ _ _ : rest ->
            if eqString name "MLF.Primitive" || Set.member compareString name seen
              then go seen acc rest
              else
                let nextSeen = Set.insert compareString name seen
                    nextAcc = name : acc
                 in seq nextSeen (seq nextAcc (go nextSeen nextAcc rest))
   in go Set.empty [] imports

readModuleWithSyntaxDigest :: String -> String -> String -> IO (String, (String, Module))
readModuleWithSyntaxDigest = readModuleWithSyntaxDigestFor False

readModuleWithSyntaxDigestFor :: Bool -> String -> String -> String -> IO (String, (String, Module))
readModuleWithSyntaxDigestFor allowPrelude expected owner source =
  do
    checkExpectedSourceSyntax expected
    let expectedCanonical = canonicalExpectedSyntax expected
    (digest, text) <- readTextWithDigest source
    -- Reject misplaced directives and mismatched markers before parsing
    -- the body, using exactly the source covered by the recorded digest.
    let check syntax end = do
          Lexer.checkSourceDirectives syntax source text end
          S.unless
            (eqString expectedCanonical "" || eqString expectedCanonical (Lexer.sourceSyntaxName syntax))
            (Left (source ++ ": source-syntax does not match source marker"))
    case P.parseModuleCheckingWith (P.PackageSource owner allowPrelude) check source text of
      Left error -> O.fatal error
      Right parsed ->
        case parsed of
          SourceModule _ _ _ imports _ _ _ _ _ syntax _ ->
            ioReturn
              ( digest,
                ( Lexer.sourceSyntaxName syntax,
                  Module (P.moduleIdentity parsed) owner source (filterModuleImports imports)
                )
              )

minInt :: Int -> Int -> Int
minInt a b = if a < b then a else b

maxInt :: Int -> Int -> Int
maxInt a b = if a > b then a else b

decodePrefixChunk :: ByteArray -> Int -> Int -> [String] -> IO (Int, [String], String)
decodePrefixChunk bytes decodedEnd targetEnd revChunks = do
  decoded <- Bytes.strictUtf8Prefix Storage.maxBytes bytes decodedEnd targetEnd
  case decoded of
    Left error -> O.fatal error
    Right (nextEnd, chunk) ->
      let nextChunks = chunk : revChunks
          text =
            case revChunks of
              [] -> chunk
              _ -> concatStringList (S.reverse nextChunks)
       in seq nextChunks (ioReturn (nextEnd, nextChunks, text))

finishRestUtf8 :: ByteArray -> Int -> Int -> [String] -> String -> IO String
finishRestUtf8 bytes decodedEnd size revChunks currentText =
  if decodedEnd >= size
    then ioReturn currentText
    else do
      (_, _, fullText) <- decodePrefixChunk bytes decodedEnd size revChunks
      ioReturn fullText

readModuleHeaderWithSyntaxDigest :: String -> String -> String -> IO (String, (String, Module))
readModuleHeaderWithSyntaxDigest = readModuleHeaderWithSyntaxDigestFor False

readModuleHeaderWithSyntaxDigestFor :: Bool -> String -> String -> String -> IO (String, (String, Module))
readModuleHeaderWithSyntaxDigestFor allowPrelude expected owner source =
  do
    checkExpectedSourceSyntax expected
    let expectedCanonical = canonicalExpectedSyntax expected
    raw <- Storage.readRaw source
    case raw of
      Left error -> O.fatal error
      Right bytes ->
        do
          digest <- byteArrayDigest bytes
          size <- lengthByteArray bytes
          O.require (size <= Storage.maxBytes) "UTF-8 file byte limit exceeded"
          let checkSyntax syntax _ =
                S.unless
                  (eqString expectedCanonical "" || eqString expectedCanonical (Lexer.sourceSyntaxName syntax))
                  (Left (source ++ ": source-syntax does not match source marker"))
              step decodedEnd revChunks targetEnd = do
                (nextEnd, nextChunks, text) <- decodePrefixChunk bytes decodedEnd targetEnd revChunks
                let isPartial = nextEnd < size
                    nextTarget = minInt size (maxInt (nextEnd + 4096) (nextEnd * 2))
                case Lexer.selectSourcePrologueHeader isPartial source text of
                  Left error -> O.fatal error
                  Right Lexer.PrologueNeedMore ->
                    step nextEnd nextChunks nextTarget
                  Right (Lexer.PrologueReady syntax _ _) ->
                    if Lexer.isSharedSyntax syntax
                      then case P.parseModuleHeaderPartialCheckingWith (P.PackageSource owner allowPrelude) isPartial checkSyntax source text of
                        Left error -> O.fatal error
                        Right P.ModuleHeaderNeedMore ->
                          step nextEnd nextChunks nextTarget
                        Right (P.ModuleHeaderReady header) ->
                          ioReturn
                            ( digest,
                              ( Lexer.sourceSyntaxName (P.headerSyntax header),
                                Module
                                  (P.headerModuleIdentity header)
                                  owner
                                  source
                                  (filterModuleImports (P.headerImports header))
                              )
                            )
                      else do
                        fullText <- finishRestUtf8 bytes nextEnd size nextChunks text
                        let checkFull s end = do
                              Lexer.checkSourceDirectives s source fullText end
                              checkSyntax s end
                        case P.parseModuleHeaderCheckingWith (P.PackageSource owner allowPrelude) checkFull source fullText of
                          Left error -> O.fatal error
                          Right header ->
                            ioReturn
                              ( digest,
                                ( Lexer.sourceSyntaxName (P.headerSyntax header),
                                  Module
                                    (P.headerModuleIdentity header)
                                    owner
                                    source
                                    (filterModuleImports (P.headerImports header))
                                )
                              )
          step 0 [] (minInt size 4096)

readModuleWithProfileModeDigest ::
  ManifestMode ->
  String ->
  SourceProfileSpec ->
  String ->
  String ->
  IO (String, (String, Module))
readModuleWithProfileModeDigest = readModuleWithProfileModeDigestFor False

readModuleWithProfileModeDigestFor ::
  Bool ->
  ManifestMode ->
  String ->
  SourceProfileSpec ->
  String ->
  String ->
  IO (String, (String, Module))
readModuleWithProfileModeDigestFor = readModuleWithProfileModeDigestCached Nothing

readModuleWithProfileModeDigestCached ::
  Maybe LoadCache ->
  Bool ->
  ManifestMode ->
  String ->
  SourceProfileSpec ->
  String ->
  String ->
  IO (String, (String, Module))
readModuleWithProfileModeDigestCached cache allowPrelude mode clangCmd profile owner source =
  let expected = profileExpectedSyntax profile
      allowGuest = profileAllowGuestHs profile
      isHs = Lexer.sourceHasSuffix source ".hs"
   in if eqString expected "shared-haskell-v1" || (S.not allowGuest && isHs)
        then readModuleWithModeDigestFor allowPrelude mode expected owner source
        else do
          PreparedDetails prepared _ _ effectiveText <- prepareSourceDetailedCached cache clangCmd profile source
          let rawDigest = preparedRawDigest prepared
              parseName = guestParsePath allowGuest source
              checkParsed s e = do
                Lexer.checkSourceDirectives s parseName effectiveText e
                S.unless
                  (eqString expected "" || eqString expected (Lexer.sourceSyntaxName s))
                  (Left (source ++ ": source-syntax does not match source marker"))
          case mode of
            ManifestFullSyntax ->
              case P.parseModuleCheckingWith (P.PackageSource owner allowPrelude) checkParsed parseName effectiveText of
                Left err -> O.fatal (remapParseError parseName source err)
                Right parsed ->
                  case parsed of
                    SourceModule _ _ _ imports _ _ _ _ _ parsedSyntax _ ->
                      ioReturn
                        ( rawDigest,
                          ( Lexer.sourceSyntaxName parsedSyntax,
                            Module (P.moduleIdentity parsed) owner source (filterModuleImports imports)
                          )
                        )
            ManifestHeaderOnly ->
              case P.parseModuleHeaderCheckingWith (P.PackageSource owner allowPrelude) checkParsed parseName effectiveText of
                Left err -> O.fatal (remapParseError parseName source err)
                Right header ->
                  ioReturn
                    ( rawDigest,
                      ( Lexer.sourceSyntaxName (P.headerSyntax header),
                        Module
                          (P.headerModuleIdentity header)
                          owner
                          source
                          (filterModuleImports (P.headerImports header))
                      )
                    )

readModuleWithModeDigest :: ManifestMode -> String -> String -> String -> IO (String, (String, Module))
readModuleWithModeDigest = readModuleWithModeDigestFor False

readModuleWithModeDigestFor :: Bool -> ManifestMode -> String -> String -> String -> IO (String, (String, Module))
readModuleWithModeDigestFor allowPrelude mode expected owner source =
  case mode of
    ManifestFullSyntax -> readModuleWithSyntaxDigestFor allowPrelude expected owner source
    ManifestHeaderOnly -> readModuleHeaderWithSyntaxDigestFor allowPrelude expected owner source

checkExpectedSourceSyntax :: String -> IO ()
checkExpectedSourceSyntax expected = do
  O.require
    (S.not (eqString expected "legacy-emlf-v1"))
    "legacy-emlf-v1 is retired; use shared-haskell-v1, mlf-haskell-v1, or haskell2010"
  O.require
    (S.elem eqString expected ("" : O.words "shared-haskell-v1 mlf-haskell-v1 haskell2010"))
    "unsupported source-syntax; expected shared-haskell-v1, mlf-haskell-v1, or haskell2010"

recordRawModuleAnchor :: STArray IOWorld (Map String (ManifestMode, (String, (String, Module)))) -> ManifestMode -> String -> String -> String -> Module -> IO ()
recordRawModuleAnchor moduleSlot mode source digest syntaxName m = do
  saved <- stToIO (readSTArray moduleSlot 0)
  let anchor = rawAnchorKey source
  case Map.lookup compareString anchor saved of
    Just (_, (savedDigest, _)) ->
      O.require
        (eqString digest savedDigest)
        "package sources or manifests changed during build/test"
    Nothing ->
      stToIO
        ( writeSTArray
            moduleSlot
            0
            (Map.insert compareString anchor (mode, (digest, (syntaxName, m))) saved)
        )

-- An authorized library uses its full, validated identity as cache owner.
-- Targets use the package name only. Restore the graph owner after reading.
readLibraryModuleProfile ::
  Maybe LoadCache ->
  String ->
  String ->
  Bool ->
  SourceProfileSpec ->
  String ->
  String ->
  IO Module
readLibraryModuleProfile cache clangCmd identity allowed profile owner source = do
  m <- readModuleCachedProfileFor allowed cache clangCmd profile (if allowed then identity else owner) source
  case m of
    Module name _ src imps -> ioReturn (Module name owner src imps)

readModuleCachedProfile :: Maybe LoadCache -> String -> SourceProfileSpec -> String -> String -> IO Module
readModuleCachedProfile = readModuleCachedProfileFor False

readModuleCachedProfileFor :: Bool -> Maybe LoadCache -> String -> SourceProfileSpec -> String -> String -> IO Module
readModuleCachedProfileFor allowPrelude cache clangCmd profile owner source =
  let requestedMode =
        case cache of
          Nothing -> ManifestFullSyntax
          Just (LoadCache mode _ _ _ _ _) -> mode
      expected = profileExpectedSyntax profile
      declared = profileDeclared profile
   in case cache of
        Nothing -> do
          parsed <- readModuleWithProfileModeDigestFor allowPrelude requestedMode clangCmd profile owner source
          case parsed of
            (_, (_, m)) -> ioReturn m
        Just (LoadCache _ moduleSlot syntaxSlot _ _ _) -> do
          checkExpectedSourceSyntax declared
          let key = moduleCacheKey source profile
          saved <- stToIO (readSTArray moduleSlot 0)
          case Map.lookup compareString key saved of
            Just (cachedMode, (savedDigest, (savedSyntax, Module name savedOwner src imps))) -> do
              actual <- fileDigest source
              O.require
                (eqString actual savedDigest)
                "package sources or manifests changed during build/test"
              if eqString savedOwner owner && (S.not (eqString name "Prelude") || allowPrelude) && modeSatisfies cachedMode requestedMode
                then do
                  O.require
                    (eqString expected "" || eqString expected savedSyntax)
                    (source ++ ": source-syntax does not match source marker")
                  ioReturn (Module name owner src imps)
                else do
                  entry <- readModuleWithProfileModeDigestCached cache allowPrelude requestedMode clangCmd profile owner source
                  case entry of
                    (digest, (syntaxName, m)) -> do
                      O.require
                        (eqString digest savedDigest && eqString syntaxName savedSyntax)
                        "package sources or manifests changed during build/test"
                      let upgradedMode = requestedMode
                      savedSyntaxes <- stToIO (readSTArray syntaxSlot 0)
                      let nextSyntaxMode =
                            case Map.lookup compareString key savedSyntaxes of
                              Just (synMode, _) -> strongerMode synMode upgradedMode
                              Nothing -> upgradedMode
                      stToIO
                        ( writeSTArray
                            syntaxSlot
                            0
                            (Map.insert compareString key (nextSyntaxMode, (digest, syntaxName)) savedSyntaxes)
                        )
                      next <- stToIO (readSTArray moduleSlot 0)
                      stToIO
                        ( writeSTArray
                            moduleSlot
                            0
                            (Map.insert compareString key (upgradedMode, (digest, (syntaxName, m))) next)
                        )
                      if S.not (eqString key source)
                        then recordRawModuleAnchor moduleSlot upgradedMode source digest syntaxName m
                        else ioReturn ()
                      ioReturn m
            Nothing -> do
              entry <- readModuleWithProfileModeDigestCached cache allowPrelude requestedMode clangCmd profile owner source
              case entry of
                (digest, (syntaxName, m)) -> do
                  savedSyntaxes <- stToIO (readSTArray syntaxSlot 0)
                  case Map.lookup compareString key savedSyntaxes of
                    Just (synMode, (synDigest, synSyntax)) -> do
                      O.require
                        (eqString digest synDigest && eqString syntaxName synSyntax)
                        "package sources or manifests changed during build/test"
                      let mergedSyntaxMode = strongerMode synMode requestedMode
                      stToIO
                        ( writeSTArray
                            syntaxSlot
                            0
                            (Map.insert compareString key (mergedSyntaxMode, (digest, syntaxName)) savedSyntaxes)
                        )
                    Nothing ->
                      stToIO
                        ( writeSTArray
                            syntaxSlot
                            0
                            (Map.insert compareString key (requestedMode, (digest, syntaxName)) savedSyntaxes)
                        )
                  next <- stToIO (readSTArray moduleSlot 0)
                  stToIO
                    ( writeSTArray
                        moduleSlot
                        0
                        (Map.insert compareString key (requestedMode, (digest, (syntaxName, m))) next)
                    )
                  if S.not (eqString key source)
                    then recordRawModuleAnchor moduleSlot requestedMode source digest syntaxName m
                    else ioReturn ()
                  ioReturn m

readModuleFromGraphWithProfile :: PackageGraph -> String -> SourceProfileSpec -> String -> String -> IO Module
readModuleFromGraphWithProfile graph clangCmd profile owner source = do
  let requestedMode = packageManifestMode graph
      expected = profileExpectedSyntax profile
      declared = profileDeclared profile
      key = moduleCacheKey source profile
  checkExpectedSourceSyntax declared
  if packageValidated graph
    then case Map.lookup compareString key (packageValidatedModules graph) of
      Just (cachedMode, (savedDigest, (savedSyntax, Module name savedOwner src imps))) -> do
        actual <- fileDigest source
        O.require
          (eqString actual savedDigest)
          "package sources or manifests changed during build/test"
        if eqString savedOwner owner && S.not (eqString name "Prelude") && modeSatisfies cachedMode requestedMode
          then do
            O.require
              (eqString expected "" || eqString expected savedSyntax)
              (source ++ ": source-syntax does not match source marker")
            ioReturn (Module name owner src imps)
          else do
            entry <- readModuleWithProfileModeDigest requestedMode clangCmd profile owner source
            case entry of
              (digest, (syntaxName, m)) -> do
                O.require
                  (eqString digest savedDigest && eqString syntaxName savedSyntax)
                  "package sources or manifests changed during build/test"
                ioReturn m
      Nothing -> O.fatal "package sources or manifests changed during build/test"
    else do
      parsed <- readModuleWithProfileModeDigest requestedMode clangCmd profile owner source
      case parsed of
        (_, (_, m)) -> ioReturn m

validateSourceSyntaxCachedProfile :: Maybe LoadCache -> String -> SourceProfileSpec -> String -> IO ()
validateSourceSyntaxCachedProfile cache clangCmd profile source =
  let requestedMode =
        case cache of
          Nothing -> ManifestFullSyntax
          Just (LoadCache mode _ _ _ _ _) -> mode
      expected = profileExpectedSyntax profile
      declared = profileDeclared profile
      allowGuest = profileAllowGuestHs profile
      isHs = Lexer.sourceHasSuffix source ".hs"
   in if eqString expected "shared-haskell-v1" || (S.not allowGuest && isHs)
        then validateSourceSyntaxCachedWithMode requestedMode cache expected source
        else case cache of
          Nothing -> do
            _ <- prepareSourceForProfile clangCmd profile source
            ioReturn ()
          Just (LoadCache _ moduleSlot syntaxSlot _ _ _) -> do
            checkExpectedSourceSyntax declared
            let key = moduleCacheKey source profile
            saved <- stToIO (readSTArray moduleSlot 0)
            case Map.lookup compareString key saved of
              Just (cachedMode, (savedDigest, (savedSyntax, _))) ->
                if modeSatisfies cachedMode requestedMode
                  then do
                    actual <- fileDigest source
                    O.require
                      (eqString actual savedDigest)
                      "package sources or manifests changed during build/test"
                    O.require
                      (eqString expected "" || eqString expected savedSyntax)
                      (source ++ ": source-syntax does not match source marker")
                  else do
                    prep <- prepareSourceForProfileCached cache clangCmd profile source
                    O.require
                      (eqString (preparedRawDigest prep) savedDigest && eqString (preparedSyntax prep) savedSyntax)
                      "package sources or manifests changed during build/test"
                    next <- stToIO (readSTArray syntaxSlot 0)
                    stToIO
                      ( writeSTArray
                          syntaxSlot
                          0
                          (Map.insert compareString key (ManifestFullSyntax, (preparedRawDigest prep, preparedSyntax prep)) next)
                      )
              Nothing -> do
                savedSyntaxes <- stToIO (readSTArray syntaxSlot 0)
                case Map.lookup compareString key savedSyntaxes of
                  Just (synMode, (savedDigest, savedSyntax)) ->
                    if modeSatisfies synMode requestedMode
                      then do
                        actual <- fileDigest source
                        O.require
                          (eqString actual savedDigest)
                          "package sources or manifests changed during build/test"
                        O.require
                          (eqString expected "" || eqString expected savedSyntax)
                          (source ++ ": source-syntax does not match source marker")
                      else do
                        prep <- prepareSourceForProfileCached cache clangCmd profile source
                        O.require
                          (eqString (preparedRawDigest prep) savedDigest && eqString (preparedSyntax prep) savedSyntax)
                          "package sources or manifests changed during build/test"
                        next <- stToIO (readSTArray syntaxSlot 0)
                        stToIO
                          ( writeSTArray
                              syntaxSlot
                              0
                              (Map.insert compareString key (ManifestFullSyntax, (preparedRawDigest prep, preparedSyntax prep)) next)
                          )
                  Nothing -> do
                    prep <- prepareSourceForProfileCached cache clangCmd profile source
                    next <- stToIO (readSTArray syntaxSlot 0)
                    stToIO
                      ( writeSTArray
                          syntaxSlot
                          0
                          (Map.insert compareString key (requestedMode, (preparedRawDigest prep, preparedSyntax prep)) next)
                      )

readModuleCached :: Maybe LoadCache -> String -> String -> String -> IO Module
readModuleCached cache expected owner source =
  case cache of
    Nothing -> readModuleWithSyntax expected owner source
    Just (LoadCache mode _ _ _ _ _) ->
      readModuleCachedWithMode mode cache expected owner source

readModuleCachedWithMode :: ManifestMode -> Maybe LoadCache -> String -> String -> String -> IO Module
readModuleCachedWithMode = readModuleCachedWithModeFor False

readModuleCachedWithModeFor :: Bool -> ManifestMode -> Maybe LoadCache -> String -> String -> String -> IO Module
readModuleCachedWithModeFor allowPrelude requestedMode cache expected owner source =
  case cache of
    Nothing ->
      do
        parsed <- readModuleWithModeDigestFor allowPrelude requestedMode expected owner source
        case parsed of
          (_, (_, m)) -> ioReturn m
    Just (LoadCache _ moduleSlot syntaxSlot _ _ _) ->
      do
        checkExpectedSourceSyntax expected
        let expectedCanonical = canonicalExpectedSyntax expected
        saved <- stToIO (readSTArray moduleSlot 0)
        case Map.lookup compareString source saved of
          Just (cachedMode, (savedDigest, (savedSyntax, Module name savedOwner src imps))) ->
            do
              actual <- fileDigest source
              O.require
                (eqString actual savedDigest)
                "package sources or manifests changed during build/test"
              if eqString savedOwner owner && (S.not (eqString name "Prelude") || allowPrelude) && modeSatisfies cachedMode requestedMode
                then do
                  O.require
                    (eqString expectedCanonical "" || eqString expectedCanonical savedSyntax)
                    (source ++ ": source-syntax does not match source marker")
                  ioReturn (Module name owner src imps)
                else do
                  entry <- readModuleWithModeDigestFor allowPrelude requestedMode expected owner source
                  case entry of
                    (digest, (syntaxName, m)) ->
                      do
                        O.require
                          (eqString digest savedDigest && eqString syntaxName savedSyntax)
                          "package sources or manifests changed during build/test"
                        let upgradedMode = requestedMode
                        savedSyntaxes <- stToIO (readSTArray syntaxSlot 0)
                        let nextSyntaxMode =
                              case Map.lookup compareString source savedSyntaxes of
                                Just (synMode, _) -> strongerMode synMode upgradedMode
                                Nothing -> upgradedMode
                        stToIO
                          ( writeSTArray
                              syntaxSlot
                              0
                              (Map.insert compareString source (nextSyntaxMode, (digest, syntaxName)) savedSyntaxes)
                          )
                        next <- stToIO (readSTArray moduleSlot 0)
                        stToIO
                          ( writeSTArray
                              moduleSlot
                              0
                              (Map.insert compareString source (upgradedMode, (digest, (syntaxName, m))) next)
                          )
                        ioReturn m
          Nothing ->
            do
              entry <- readModuleWithModeDigestFor allowPrelude requestedMode expected owner source
              case entry of
                (digest, (syntaxName, m)) ->
                  do
                    savedSyntaxes <- stToIO (readSTArray syntaxSlot 0)
                    case Map.lookup compareString source savedSyntaxes of
                      Just (synMode, (synDigest, synSyntax)) ->
                        do
                          O.require
                            (eqString digest synDigest && eqString syntaxName synSyntax)
                            "package sources or manifests changed during build/test"
                          let mergedSyntaxMode = strongerMode synMode requestedMode
                          stToIO
                            ( writeSTArray
                                syntaxSlot
                                0
                                (Map.insert compareString source (mergedSyntaxMode, (digest, syntaxName)) savedSyntaxes)
                            )
                      Nothing ->
                        stToIO
                          ( writeSTArray
                              syntaxSlot
                              0
                              (Map.insert compareString source (requestedMode, (digest, syntaxName)) savedSyntaxes)
                          )
                    next <- stToIO (readSTArray moduleSlot 0)
                    stToIO
                      ( writeSTArray
                          moduleSlot
                          0
                          (Map.insert compareString source (requestedMode, (digest, (syntaxName, m))) next)
                      )
                    ioReturn m

readModuleFromGraph :: PackageGraph -> String -> String -> String -> IO Module
readModuleFromGraph graph =
  readModuleFromGraphWithMode (packageManifestMode graph) graph

readModuleFromGraphWithMode :: ManifestMode -> PackageGraph -> String -> String -> String -> IO Module
readModuleFromGraphWithMode requestedMode graph expected owner source =
  do
    checkExpectedSourceSyntax expected
    let expectedCanonical = canonicalExpectedSyntax expected
    if packageValidated graph
      then case Map.lookup compareString source (packageValidatedModules graph) of
        Just (cachedMode, (savedDigest, (savedSyntax, Module name savedOwner src imps))) ->
          do
            actual <- fileDigest source
            O.require
              (eqString actual savedDigest)
              "package sources or manifests changed during build/test"
            if eqString savedOwner owner && S.not (eqString name "Prelude") && modeSatisfies cachedMode requestedMode
              then do
                O.require
                  (eqString expectedCanonical "" || eqString expectedCanonical savedSyntax)
                  (source ++ ": source-syntax does not match source marker")
                ioReturn (Module name owner src imps)
              else do
                entry <- readModuleWithModeDigest requestedMode expected owner source
                case entry of
                  (digest, (syntaxName, m)) ->
                    do
                      O.require
                        (eqString digest savedDigest && eqString syntaxName savedSyntax)
                        "package sources or manifests changed during build/test"
                      ioReturn m
        Nothing -> O.fatal "package sources or manifests changed during build/test"
      else do
        parsed <- readModuleWithModeDigest requestedMode expected owner source
        case parsed of
          (_, (_, m)) -> ioReturn m

sourceSyntaxExpectation value fallback = J.getText "source-syntax" fallback value

validateSourceSyntax expected source =
  withSourceSyntax expected source (\_ _ -> ioReturn ())

validateSourceSyntaxCached :: Maybe LoadCache -> String -> String -> IO ()
validateSourceSyntaxCached cache expected source =
  case cache of
    Nothing -> validateSourceSyntax expected source
    Just (LoadCache mode _ _ _ _ _) ->
      validateSourceSyntaxCachedWithMode mode cache expected source

validateSourceSyntaxCachedWithMode :: ManifestMode -> Maybe LoadCache -> String -> String -> IO ()
validateSourceSyntaxCachedWithMode requestedMode cache expected source =
  case cache of
    Nothing ->
      case requestedMode of
        ManifestFullSyntax -> validateSourceSyntax expected source
        ManifestHeaderOnly -> withSourceSyntaxDigestHeader expected source (\_ _ _ -> ioReturn ())
    Just (LoadCache _ moduleSlot syntaxSlot _ _ _) ->
      do
        checkExpectedSourceSyntax expected
        let expectedCanonical = canonicalExpectedSyntax expected
        saved <- stToIO (readSTArray moduleSlot 0)
        case Map.lookup compareString source saved of
          Just (cachedMode, (savedDigest, (savedSyntax, _))) ->
            if modeSatisfies cachedMode requestedMode
              then do
                actual <- fileDigest source
                O.require
                  (eqString actual savedDigest)
                  "package sources or manifests changed during build/test"
                O.require
                  (eqString expectedCanonical "" || eqString expectedCanonical savedSyntax)
                  (source ++ ": source-syntax does not match source marker")
              else do
                savedSyntaxes <- stToIO (readSTArray syntaxSlot 0)
                case Map.lookup compareString source savedSyntaxes of
                  Just (synMode, (synDigest, synSyntax)) ->
                    if modeSatisfies synMode requestedMode
                      then do
                        actual <- fileDigest source
                        O.require
                          (eqString actual savedDigest && eqString actual synDigest)
                          "package sources or manifests changed during build/test"
                        O.require
                          (eqString expectedCanonical "" || eqString expectedCanonical synSyntax)
                          (source ++ ": source-syntax does not match source marker")
                      else
                        withSourceSyntaxDigest
                          expected
                          source
                          ( \digest syntax _ ->
                              do
                                let syntaxName = Lexer.sourceSyntaxName syntax
                                O.require
                                  (eqString digest savedDigest && eqString digest synDigest && eqString syntaxName savedSyntax)
                                  "package sources or manifests changed during build/test"
                                next <- stToIO (readSTArray syntaxSlot 0)
                                stToIO
                                  ( writeSTArray
                                      syntaxSlot
                                      0
                                      (Map.insert compareString source (ManifestFullSyntax, (digest, syntaxName)) next)
                                  )
                          )
                  Nothing ->
                    withSourceSyntaxDigest
                      expected
                      source
                      ( \digest syntax _ ->
                          do
                            let syntaxName = Lexer.sourceSyntaxName syntax
                            O.require
                              (eqString digest savedDigest && eqString syntaxName savedSyntax)
                              "package sources or manifests changed during build/test"
                            next <- stToIO (readSTArray syntaxSlot 0)
                            stToIO
                              ( writeSTArray
                                  syntaxSlot
                                  0
                                  (Map.insert compareString source (ManifestFullSyntax, (digest, syntaxName)) next)
                              )
                      )
          Nothing ->
            do
              savedSyntaxes <- stToIO (readSTArray syntaxSlot 0)
              case Map.lookup compareString source savedSyntaxes of
                Just (synMode, (savedDigest, savedSyntax)) ->
                  if modeSatisfies synMode requestedMode
                    then do
                      actual <- fileDigest source
                      O.require
                        (eqString actual savedDigest)
                        "package sources or manifests changed during build/test"
                      O.require
                        (eqString expectedCanonical "" || eqString expectedCanonical savedSyntax)
                        (source ++ ": source-syntax does not match source marker")
                    else
                      withSourceSyntaxDigest
                        expected
                        source
                        ( \digest syntax _ ->
                            do
                              let syntaxName = Lexer.sourceSyntaxName syntax
                              O.require
                                (eqString digest savedDigest && eqString syntaxName savedSyntax)
                                "package sources or manifests changed during build/test"
                              next <- stToIO (readSTArray syntaxSlot 0)
                              stToIO
                                ( writeSTArray
                                    syntaxSlot
                                    0
                                    (Map.insert compareString source (ManifestFullSyntax, (digest, syntaxName)) next)
                                )
                        )
                Nothing ->
                  let record digest syntax _ =
                        do
                          next <- stToIO (readSTArray syntaxSlot 0)
                          stToIO
                            ( writeSTArray
                                syntaxSlot
                                0
                                (Map.insert compareString source (requestedMode, (digest, Lexer.sourceSyntaxName syntax)) next)
                            )
                   in case requestedMode of
                        ManifestFullSyntax -> withSourceSyntaxDigest expected source record
                        ManifestHeaderOnly -> withSourceSyntaxDigestHeader expected source record

withSourceSyntaxDigestHeader :: forall a. String -> String -> (String -> SourceSyntax -> String -> IO a) -> IO a
withSourceSyntaxDigestHeader expected source action =
  do
    checkExpectedSourceSyntax expected
    let expectedCanonical = canonicalExpectedSyntax expected
    raw <- Storage.readRaw source
    case raw of
      Left error -> O.fatal error
      Right bytes ->
        do
          digest <- byteArrayDigest bytes
          size <- lengthByteArray bytes
          O.require (size <= Storage.maxBytes) "UTF-8 file byte limit exceeded"
          let step decodedEnd revChunks targetEnd = do
                (nextEnd, nextChunks, text) <- decodePrefixChunk bytes decodedEnd targetEnd revChunks
                let isPartial = nextEnd < size
                    nextTarget = minInt size (maxInt (nextEnd + 4096) (nextEnd * 2))
                case Lexer.selectSourcePrologueHeader isPartial source text of
                  Left error -> O.fatal error
                  Right Lexer.PrologueNeedMore ->
                    step nextEnd nextChunks nextTarget
                  Right (Lexer.PrologueReady syntax _ end) ->
                    if Lexer.isSharedSyntax syntax
                      then
                        let finishShared = do
                              O.require
                                (eqString expectedCanonical "" || eqString expectedCanonical (Lexer.sourceSyntaxName syntax))
                                (source ++ ": source-syntax does not match source marker")
                              action digest syntax text
                         in case Layout.scanModuleHeaderTokens isPartial syntax source text end of
                              Left error -> O.fatal error
                              Right Layout.HeaderScanNeedMore ->
                                step nextEnd nextChunks nextTarget
                              Right (Layout.HeaderScanReady _ _ _) -> finishShared
                              Right (Layout.HeaderScanFallbackFull _) -> finishShared
                      else do
                        fullText <- finishRestUtf8 bytes nextEnd size nextChunks text
                        case Lexer.checkSourceDirectives syntax source fullText end of
                          Left error -> O.fatal error
                          Right _ -> do
                            O.require
                              (eqString expectedCanonical "" || eqString expectedCanonical (Lexer.sourceSyntaxName syntax))
                              (source ++ ": source-syntax does not match source marker")
                            action digest syntax fullText
          step 0 [] (minInt size 4096)

withSourceSyntax :: forall a. String -> String -> (SourceSyntax -> String -> IO a) -> IO a
withSourceSyntax expected source action =
  do
    checkExpectedSourceSyntax expected
    let expectedCanonical = canonicalExpectedSyntax expected
    text <- readFile source
    case Lexer.sourceSyntax source text of
      Left error -> O.fatal error
      Right syntax -> do
        O.require
          (eqString expectedCanonical "" || eqString expectedCanonical (Lexer.sourceSyntaxName syntax))
          (source ++ ": source-syntax does not match source marker")
        action syntax text

withSourceSyntaxDigest :: forall a. String -> String -> (String -> SourceSyntax -> String -> IO a) -> IO a
withSourceSyntaxDigest expected source action =
  do
    checkExpectedSourceSyntax expected
    let expectedCanonical = canonicalExpectedSyntax expected
    loaded <- readTextWithDigest source
    case loaded of
      (digest, text) ->
        case Lexer.sourceSyntax source text of
          Left error -> O.fatal error
          Right syntax -> do
            O.require
              (eqString expectedCanonical "" || eqString expectedCanonical (Lexer.sourceSyntaxName syntax))
              (source ++ ": source-syntax does not match source marker")
            action digest syntax text

readModules root owner value = readModulesWithSyntax "" root owner value

readModulesWithSyntax expected root owner value =
  readModulesUsing localFile readModuleWithSyntax expected root owner value

readModulesUsing = readModulesUsingWith False

readModulesUsingWith allowPrelude resolveFile reader expected root owner value =
  S.mapM
    ( \entry ->
        do
          let name = S.fst entry
          O.require (validModuleFor allowPrelude name) ("invalid or reserved module name: " ++ name)
          source <- resolveFile root (S.snd entry)
          m <- reader expected owner source
          O.require
            (eqString name (moduleName m))
            ("manifest declares " ++ (name ++ (", source declares " ++ moduleName m)))
          ioReturn m
    )
    (J.items value)

fields value allowed context = J.fields value (O.words allowed) context

readPackage path = readPackageWith Nothing path

readPackageHeaderWith cache path =
  do
    present <- fileExists path
    O.require present ("missing TOML file: " ++ path)
    loaded <- readTextWithDigest path
    value <-
      case loaded of
        (manifestDigest, rawText) ->
          do
            case cache of
              Nothing -> ioReturn ()
              Just (LoadCache _ _ _ manifests _ _) ->
                do
                  saved <- stToIO (readSTArray manifests 0)
                  stToIO (writeSTArray manifests 0 (Map.insert compareString path manifestDigest saved))
            case Toml.parse rawText of
              Left error -> O.fatal (path ++ (": " ++ error))
              Right parsed -> ioReturn parsed
    fields value "format name version dependencies library executables tests source-syntax cpp-defines allow-prelude-module" path
    O.require (J.equal (J.get "format" value) (J.num 1)) (path ++ ": expected format 1")
    let name = J.getText "name" "" value
    O.require (validName name) (path ++ ": invalid package name")
    O.require
      (validVersion (J.getText "version" "" value))
      "version must be MAJOR.MINOR.PATCH or MAJOR.MINOR.PATCH.REVISION"
    let allowPrelude =
          if J.has "allow-prelude-module" value
            then case J.get "allow-prelude-module" value of
              J.Boolean flag -> flag
              _ -> False
            else False
    O.require
      ( S.not (J.has "allow-prelude-module" value)
          || (case J.get "allow-prelude-module" value of J.Boolean _ -> True; _ -> False)
      )
      (path ++ ": allow-prelude-module must be boolean")
    let identity = name ++ ("/" ++ (J.getText "version" "" value ++ "/library"))
    O.require
      (S.not allowPrelude || (P.isAuthorizedBaseLibraryIdentity identity && J.has "library" value))
      (path ++ ": allow-prelude-module is reserved for mlf-base")
    let rootSyntax = sourceSyntaxExpectation value ""
    checkExpectedSourceSyntax rootSyntax
    validateCppDefines (canonicalExpectedSyntax rootSyntax) value
    let deps = J.getObject "dependencies" value
    S.mapM_
      ( \entry ->
          do
            O.require (validName (S.fst entry)) "invalid dependency name"
            let dep = S.snd entry
            fields dep "path release github sha256 asset_sha256" ("dependency " ++ S.fst entry)
            O.require
              (S.length (S.filter (\key -> J.has key dep) (O.words "path release github")) == 1)
              "dependency must select exactly one of path, release, or github"
            if J.has "github" dep
              then Distribution.validateDependency dep
              else
                if J.has "release" dep
                  then do
                    O.require
                      (S.not (J.has "asset_sha256" dep))
                      "asset_sha256 requires a GitHub release dependency"
                    O.require
                      (stringLength (J.getText "release" "" dep) > 0)
                      "dependency requires a release directory"
                    O.require
                      (validDigest (J.getText "sha256" "" dep))
                      "release dependency requires a lowercase SHA-256 pin"
                  else do
                    O.require
                      (S.not (J.has "sha256" dep || J.has "asset_sha256" dep))
                      "sha256 requires a release dependency"
                    O.require
                      (stringLength (J.getText "path" "" dep) > 0)
                      "dependency requires a local path"
      )
      (J.items deps)
    ioReturn (name, value)

finishPackageWith cache clangCmd depVersions path name value =
  do
    let rootSyntax = sourceSyntaxExpectation value ""
        pkgProfile = makeSourceProfile rootSyntax depVersions value Nothing
        allowPrelude = J.getBool "allow-prelude-module" False value
        identity = name ++ ("/" ++ (J.getText "version" "" value ++ "/library"))
    fields (J.getObject "library" value) "modules" "library"
    ms <-
      readModulesUsingWith
        allowPrelude
        (localFileBound cache)
        (readLibraryModuleProfile cache clangCmd identity allowPrelude)
        pkgProfile
        (O.parent path)
        name
        (J.getObject "modules" (J.getObject "library" value))
    let p = Package path value ms
    S.mapM_ (validateTargetWithProfile cache clangCmd depVersions p False) (J.items (J.getObject "executables" value))
    S.mapM_ (validateTargetWithProfile cache clangCmd depVersions p True) (J.items (J.getObject "tests" value))
    O.require
      ( S.not (S.null ms)
          || ( S.not (S.null (keys (J.getObject "executables" value)))
                 || S.not (S.null (keys (J.getObject "tests" value)))
             )
      )
      "package contains no targets"
    ioReturn p

readPackageWith cache path =
  do
    (name, value) <- readPackageHeaderWith cache path
    finishPackageWith cache "clang" [] path name value

validDigest text =
  ( (stringLength text == 64)
      && S.all (\c -> (digit c || ((c >= 97) && (c <= 102)))) (codes text)
  )

readRelease path digest =
  do
    value <- R.readDependencyManifest (O.parent path) digest
    let name = J.getText "name" "" value
    O.require
      (validName name && validVersion (J.getText "version" "" value))
      "invalid release package identity"
    let names = J.getStrings "modules" value
    O.require
      ( S.not (S.null names)
          && ( S.all (validModuleFor (J.getBool "allow_prelude_module" False value)) names
                 && (S.length names == S.length (S.nubBy eqString names))
             )
      )
      "invalid release module inventory"
    let standard =
          J.set
            "release-sha256"
            (J.str digest)
            (J.set "version" (J.get "version" value) (J.set "name" (J.str name) J.empty))
    let selected = if J.equal (J.get "format" value) (J.num 2)
          then J.set "module-release" (J.Boolean True) standard
          else standard
        releaseData = if J.getBool "allow_prelude_module" False value then J.set "allow-prelude-module" (J.Boolean True) selected else selected
    ioReturn
      (Package path releaseData (S.map (\moduleName -> Module moduleName name "" []) names))

visitRelease path digest done = visitReleaseFrom path digest J.Null done

visitReleaseFrom path digest origin done =
  do
    original <- readRelease path digest
    let p =
          case original of
            Package source value modules ->
              if J.equal origin J.Null
                then original
                else Package source (J.set "github-source" origin value) modules
    case S.find (\q -> eqString (packageName p) (packageName q)) done of
      Just q ->
        do
          O.require
            (isRelease q && eqString digest (J.getText "release-sha256" "" (packageData q)))
            ("conflicting release for package " ++ packageName p)
          O.require
            (J.equal origin (J.getOr "github-source" J.Null (packageData q)))
            ("conflicting release source for package " ++ packageName p)
          ioReturn done
      Nothing -> ioReturn (S.snoc done p)

validateTarget = validateTargetWith Nothing

validateTargetWith cache p testing entry =
  validateTargetWithProfile cache "clang" [] p testing entry

validateTargetWithProfile cache clangCmd depVersions p testing entry =
  do
    let name = S.fst entry
    let target = S.snd entry
    O.require (validName name) ("invalid target name: " ++ name)
    if (testing && J.has "command" target)
      then do
        fields target "command requires" ("test " ++ name)
        let argv = J.getStrings "command" target
        O.require
          (S.not (S.null argv) && S.all (\x -> (stringLength x >= 0)) argv)
          "test command cannot be empty"
        let required = J.getStrings "requires" target
        O.require
          (S.all (\n -> J.has n (J.getObject "executables" (packageData p))) required)
          "unknown required executable"
      else do
        fields
          target
          "main modules dependencies profile source-syntax cpp-defines no-prelude arguments stdin stdout"
          ("target " ++ name)
        let dependencies = targetDependencyNames p target
        O.require
          (S.length (S.nubBy eqString dependencies) == S.length dependencies)
          "duplicate target dependency"
        O.require
          ( S.all
              (\depName -> J.has depName (J.getObject "dependencies" (packageData p)))
              dependencies
          )
          "target dependency is not a direct package dependency"
        source <- localFileBound cache (packageRoot p) (J.get "main" target)
        let declaredSyntax = sourceSyntaxExpectation target (sourceSyntaxExpectation (packageData p) "")
        checkExpectedSourceSyntax declaredSyntax
        validateCppDefines (canonicalExpectedSyntax declaredSyntax) target
        let targetDepVersions = S.filter (\(depName, _) -> S.elem eqString depName dependencies) depVersions
            targetProfile = makeSourceProfile declaredSyntax targetDepVersions (packageData p) (Just target)
        validateSourceSyntaxCachedProfile cache clangCmd targetProfile source
        ms <-
          readModulesUsing
            (localFileBound cache)
            (readModuleCachedProfile cache clangCmd)
            targetProfile
            (packageRoot p)
            (packageName p)
            (J.getObject "modules" target)
        O.require
          (eqString (J.getText "profile" "compact-gc" target) "compact-gc")
          "invalid runtime profile; expected compact-gc or omit profile"
        O.require
          (J.getBool "no-prelude" False target || S.not (J.getBool "no-prelude" False target))
          "invalid no-prelude"
        O.require
          (S.all (\x -> (stringLength x >= 0)) (J.getStrings "arguments" target))
          "invalid arguments"
        O.require
          ( (stringLength (J.getText "stdin" "" target) >= 0)
              && (stringLength (J.getText "stdout" "" target) >= 0)
          )
          "invalid test streams"
        O.require (S.not testing || J.has "stdout" target) "expected stdout is required"

visit :: String -> [String] -> [Package] -> IO [Package]
visit path trail done = visitWith J.empty path trail done

visitWith :: J.Json -> String -> [String] -> [Package] -> IO [Package]
visitWith = visitWithCached Nothing

visitWithCached :: Maybe LoadCache -> J.Json -> String -> [String] -> [Package] -> IO [Package]
visitWithCached cache options path trail done =
  do
    canonical <- canonicalPath path
    O.require
      (S.not (S.elem eqString canonical trail))
      ("dependency cycle: " ++ S.intercalate " -> " (S.snoc trail canonical))
    case S.find (\p -> eqString canonical (packagePath p)) done of
      Just _ -> ioReturn done
      Nothing ->
        do
          (name, value) <- readPackageHeaderWith cache canonical
          O.require
            (S.not (S.any (\q -> eqString name (packageName q)) done))
            ("package " ++ (name ++ " resolves to multiple local paths"))
          let stub = Package canonical value []
              sortedDeps =
                S.sortBy
                  (\a b -> compareString (S.fst a) (S.fst b))
                  (J.items (J.getObject "dependencies" value))
          children <-
            visitDependenciesWith
              cache
              options
              stub
              (S.snoc trail canonical)
              done
              sortedDeps
          O.require
            (S.not (S.any (\q -> eqString name (packageName q)) children))
            ("package " ++ (name ++ " resolves to multiple local paths"))
          let depVersions =
                S.map
                  ( \entry ->
                      let depName = S.fst entry
                       in case S.find (\q -> eqString depName (packageName q)) children of
                            Just q -> (depName, J.getText "version" "" (packageData q))
                            Nothing -> panic ("missing dependency " ++ depName)
                  )
                  sortedDeps
          p <- finishPackageWith cache (clangFromOptions options) depVersions canonical name value
          ioReturn (S.snoc children p)

visitDependencies ::
  J.Json ->
  Package ->
  [String] ->
  [Package] ->
  [(String, J.Json)] ->
  IO [Package]
visitDependencies = visitDependenciesWith Nothing

visitDependenciesWith ::
  Maybe LoadCache ->
  J.Json ->
  Package ->
  [String] ->
  [Package] ->
  [(String, J.Json)] ->
  IO [Package]
visitDependenciesWith cache options p trail done deps =
  case deps of
    [] -> ioReturn done
    (name, dep) : rest ->
      do
        let remote = J.has "github" dep
        let released = (remote || J.has "release" dep)
        path <-
          if remote
            then Distribution.fetch options dep
            else
              canonicalPath
                ( O.join
                    ( O.join
                        (packageRoot p)
                        (J.getText (if released then "release" else "path") "" dep)
                    )
                    (if released then "release.json" else "mlf.toml")
                )
        next <-
          if released
            then
              visitReleaseFrom
                path
                (J.getText "sha256" "" dep)
                (if remote then dep else J.Null)
                done
            else visitWithCached cache options path trail done
        let child =
              if released
                then
                  S.fromMaybe
                    (panic "missing release dependency")
                    ( S.find
                        ( \q ->
                            ( isRelease q
                                && eqString
                                  (J.getText "release-sha256" "" (packageData q))
                                  (J.getText "sha256" "" dep)
                            )
                        )
                        next
                    )
                else
                  S.fromMaybe
                    (panic "missing dependency")
                    (S.find (\q -> eqString path (packagePath q)) next)
        O.require
          (eqString name (packageName child))
          ("dependency " ++ (name ++ (" resolves to package " ++ packageName child)))
        visitDependenciesWith cache options p trail next rest

targetDependencyNames p target =
  S.sortBy
    compareString
    ( if J.has "dependencies" target
        then J.getStrings "dependencies" target
        else keys (J.getObject "dependencies" (packageData p))
    )

targetDependencies graph p target =
  if J.has "dependencies" target
    then S.map (\name -> packageAt graph (packageId graph name)) (targetDependencyNames p target)
    else directPackages graph p

visibleModules p direct =
  S.concatMap (\q -> S.map moduleName (packageModules q)) (p : direct)

checkImports graph p local =
  let visible = S.append (visibleModules p (directPackages graph p)) (S.map moduleName local)
   in S.mapM_
        ( \m ->
            S.mapM_
              ( \name ->
                  O.require
                    (S.elem eqString name visible)
                    ( packageName p
                        ++ ( ":"
                               ++ ( moduleName m
                                      ++ ( ": import "
                                             ++ (name ++ " is not declared in this package or a direct dependency")
                                         )
                                  )
                           )
                    )
              )
              (moduleImports m)
        )
        local

targetCrateModules graph p target = targetCrateModulesWith Nothing "clang" graph p target

targetCrateModulesWith cache clangCmd graph p target =
  do
    let targetProfile = crateSourceProfile graph p (Just target)
    let resolveFile root value =
          case cache of
            Just _ -> localFileBound cache root value
            Nothing -> localFileFromGraph graph root value
    let reader profile owner source =
          case cache of
            Just _ -> readModuleCachedProfile cache clangCmd profile owner source
            Nothing -> readModuleFromGraphWithProfile graph clangCmd profile owner source
    local <- readModulesUsing resolveFile reader targetProfile (packageRoot p) (packageName p) (J.getObject "modules" target)
    source <- resolveFile (packageRoot p) (J.get "main" target)
    entry <- reader targetProfile (packageName p) source
    O.require
      (S.not (S.any (\m -> eqString (moduleName m) (moduleName entry)) local))
      "entry module also appears in target modules"
    let private = entry : local
    O.require
      ( S.not
          ( S.any
              (\m -> S.any (\n -> eqString (moduleName m) (moduleName n)) (modules graph))
              private
          )
      )
      "entry/private module conflicts with a library module"
    let visible =
          S.append
            (visibleModules p (targetDependencies graph p target))
            (S.map moduleName private)
    S.mapM_
      ( \m ->
          S.mapM_
            ( \name ->
                O.require
                  (S.elem eqString name visible)
                  ( packageName p
                      ++ ( ":"
                             ++ ( moduleName m
                                    ++ ( ": import "
                                           ++ ( name
                                                  ++ " is not declared in this target or a selected direct dependency"
                                              )
                                       )
                                )
                         )
                  )
            )
            (moduleImports m)
      )
      private
    ioReturn (moduleName entry, private)

load path = loadWith path J.empty

loadWith path options = loadWithMode ManifestFullSyntax path options

loadWithMode :: ManifestMode -> String -> J.Json -> IO PackageGraph
loadWithMode mode path options =
  do
    let selected =
          J.set
            "cache-dir"
            (J.getOr "cache-dir" (J.str (O.parent path ++ "/.mlf-build/cache")) options)
            options
    cache@(LoadCache _ moduleSlot _ manifestSlot bindingSlot preparedSlot) <- newLoadCache mode
    ps <- visitWithCached (Just cache) selected path [] []
    let p = S.last ps
    let ms = S.concatMap packageModules ps
    O.require
      (S.length (S.nubBy eqString (S.map moduleName ms)) == S.length ms)
      "module is provided by multiple packages"
    let initialGraph = buildPackageGraph (packageName p) ps ms
    S.mapM_ (\q -> checkImports initialGraph q (packageModules q)) ps
    S.mapM_
      ( \q ->
          S.mapM_
            ( \target ->
                if J.has "main" target
                  then do
                    ignored <- targetCrateModulesWith (Just cache) (clangFromOptions selected) initialGraph q target
                    ioReturn ()
                  else ioReturn ()
            )
            ( S.map
                S.snd
                ( S.append
                    (J.items (J.getObject "executables" (packageData q)))
                    (J.items (J.getObject "tests" (packageData q)))
                )
            )
      )
      ps
    validatedModules <- stToIO (readSTArray moduleSlot 0)
    validatedManifests <- stToIO (readSTArray manifestSlot 0)
    validatedBindings <- stToIO (readSTArray bindingSlot 0)
    preparedSources <- stToIO (readSTArray preparedSlot 0)
    ioReturn (buildPackageGraphWithCache mode (packageName p) ps ms validatedModules validatedManifests validatedBindings preparedSources)

libraryDependencies graph p =
  S.map
    (\q -> crateIdentity q "library")
    ( S.filter
        (\q -> S.not (S.null (packageModules q)))
        (directPackages graph p)
    )

targetLibraryDependencies graph p target =
  S.map
    (\q -> crateIdentity q "library")
    (S.filter (\q -> S.not (S.null (packageModules q))) (targetDependencies graph p target))

targetCrateDependencies graph p target =
  S.append
    (targetLibraryDependencies graph p target)
    (if S.null (packageModules p) then [] else [crateIdentity p "library"])

cratePlanRow identity entry ms deps =
  J.Object
    [("crate", J.str identity), ("entry", J.str entry), ("modules", J.stringArray (S.sortBy compareString (S.map moduleName ms))), ("dependencies", J.stringArray deps)]

cratePlan graph =
  do
    let p = rootPackage graph
    let libraries =
          S.map
            ( \q ->
                cratePlanRow
                  (crateIdentity q "library")
                  ""
                  (packageModules q)
                  (libraryDependencies graph q)
            )
            (S.filter (\q -> S.not (S.null (packageModules q))) (packages graph))
    executables <-
      S.mapM
        ( \(name, target) ->
            do
              boundValueShared1 <- targetCrateModules graph p target
              case boundValueShared1 of
                (entry, ms) ->
                  do
                    ioReturn
                      ( cratePlanRow
                          (crateIdentity p ("target-" ++ name))
                          entry
                          ms
                          (targetCrateDependencies graph p target)
                      )
        )
        (J.items (J.getObject "executables" (packageData p)))
    tests <-
      S.mapM
        ( \(name, target) ->
            do
              boundValueShared2 <- targetCrateModules graph p target
              case boundValueShared2 of
                (entry, ms) ->
                  do
                    ioReturn
                      ( cratePlanRow
                          (crateIdentity p ("target-test-" ++ name))
                          entry
                          ms
                          (targetCrateDependencies graph p target)
                      )
        )
        ( S.filter
            (\entry -> J.has "main" (S.snd entry))
            (J.items (J.getObject "tests" (packageData p)))
        )
    ioReturn (J.Array (S.append libraries (S.append executables tests)))

sourceFiles p =
  if isRelease p
    then ioReturn []
    else do
      nested <-
        S.mapM
          ( \target ->
              if J.has "main" target
                then do
                  source <- localFile (packageRoot p) (J.get "main" target)
                  let declared =
                        sourceSyntaxExpectation
                          target
                          (sourceSyntaxExpectation (packageData p) "")
                      profile = makeSourceProfile declared [] (packageData p) (Just target)
                  validateSourceSyntaxCachedProfile Nothing "clang" profile source
                  ms <-
                    readModulesUsing
                      localFile
                      (readModuleCachedProfile Nothing "clang")
                      profile
                      (packageRoot p)
                      (packageName p)
                      (J.getObject "modules" target)
                  ioReturn (source : S.map moduleSource ms)
                else ioReturn []
          )
          ( S.map
              S.snd
              ( S.append
                  (J.items (J.getObject "executables" (packageData p)))
                  (J.items (J.getObject "tests" (packageData p)))
              )
          )
      ioReturn
        ( S.sortBy
            compareString
            ( S.nubBy
                eqString
                (S.append (S.map moduleSource (packageModules p)) (S.concat nested))
            )
        )

validatedSourceFiles graph p =
  if isRelease p
    then ioReturn []
    else do
      libPaths <-
        S.mapM
          (\entry -> localFileFromGraph graph (packageRoot p) (S.snd entry))
          (J.items (J.getObject "modules" (J.getObject "library" (packageData p))))
      nested <-
        S.mapM
          ( \target ->
              if J.has "main" target
                then do
                  source <- localFileFromGraph graph (packageRoot p) (J.get "main" target)
                  ms <-
                    S.mapM
                      (\entry -> localFileFromGraph graph (packageRoot p) (S.snd entry))
                      (J.items (J.getObject "modules" target))
                  ioReturn (source : ms)
                else ioReturn []
          )
          ( S.map
              S.snd
              ( S.append
                  (J.items (J.getObject "executables" (packageData p)))
                  (J.items (J.getObject "tests" (packageData p)))
              )
          )
      ioReturn
        ( S.sortBy
            compareString
            ( S.nubBy
                eqString
                (S.append libPaths (S.concat nested))
            )
        )

snapshot graph =
  do
    let validated = packageValidated graph
        validatedModules = packageValidatedModules graph
        validatedManifests = packageValidatedManifests graph
    rows <-
      S.mapM
        ( \p ->
            do
              if isRelease p
                then do
                  ignored <-
                    readRelease (packagePath p) (J.getText "release-sha256" "" (packageData p))
                  ioReturn ()
                else ioReturn ()
              paths <- if validated then validatedSourceFiles graph p else sourceFiles p
              hashes <-
                S.mapM
                  ( \path ->
                      do
                        hash <- fileDigest path
                        if validated
                          then case Map.lookup compareString path validatedModules of
                            Just (_, (savedDigest, _)) ->
                              O.require
                                (eqString hash savedDigest)
                                "package sources or manifests changed during build/test"
                            Nothing ->
                              case Map.lookup compareString (rawAnchorKey path) validatedModules of
                                Just (_, (savedDigest, _)) ->
                                  O.require
                                    (eqString hash savedDigest)
                                    "package sources or manifests changed during build/test"
                                Nothing ->
                                  O.fatal "package sources or manifests changed during build/test"
                          else ioReturn ()
                        ioReturn (O.relative (packageRoot p) path, J.str hash)
                  )
                  paths
              manifest <- fileDigest (packagePath p)
              if validated && S.not (isRelease p)
                then case Map.lookup compareString (packagePath p) validatedManifests of
                  Just savedManifest ->
                    O.require
                      (eqString manifest savedManifest)
                      "package sources or manifests changed during build/test"
                  Nothing ->
                    O.fatal "package sources or manifests changed during build/test"
                else ioReturn ()
              let row =
                    J.Object
                      [ ("name", J.str (packageName p)),
                        ("version", J.get "version" (packageData p)),
                        ( "path",
                          J.str
                            (O.relative (packageRoot (rootPackage graph)) (packageRoot p))
                        ),
                        ("manifest", J.str manifest),
                        ("sources", J.Object hashes)
                      ]
              let released = if isRelease p then J.set "release" (J.str manifest) row else row
              let source = J.getOr "github-source" J.Null (packageData p)
              ioReturn
                ( if J.equal source J.Null
                    then released
                    else
                      J.set
                        "source"
                        source
                        ( J.Object
                            ( S.filter
                                (\entry -> S.not (eqString (S.fst entry) "path"))
                                (J.items released)
                            )
                        )
                )
        )
        (packages graph)
    ioReturn
      (J.Object [("format", J.num 1), ("packages", J.Array rows)])
