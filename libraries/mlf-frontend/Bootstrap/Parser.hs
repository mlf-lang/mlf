-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Parser where

import qualified Bootstrap.Data as D
import qualified Bootstrap.Desugar as Desugar
import Bootstrap.Fresh
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.Kinding as Kinding
import Bootstrap.Layout
import Bootstrap.Lexer
import qualified Bootstrap.Map as M
import Bootstrap.Parsec
import qualified Bootstrap.Set as Set
import Bootstrap.Std
import qualified Bootstrap.Std as SharedSyntax
import qualified Bootstrap.Surface as Surface
import Bootstrap.Types
import qualified Bootstrap.Unicode as U
import MLF.Primitive

data Top
  = DataTop DataDecl [SInstanceDecl] [(String, [Bool])] [RecordFieldDecl]
  | NewtypeTop DataDecl [SInstanceDecl] (String, String) [RecordFieldDecl]
  | ClassTop SClassDecl [FixityDecl] [(String, String, SExpr)] [([Int], [Int])]
  | InstanceTop SInstanceDecl
  | ValueTop Value
  | TypeTop TypeSynonymDecl
  | FixityTop FixityDecl

data ClassBodyItem
  = ClassFixityItem FixityDecl
  | ClassSigItem [(String, SType)]
  | ClassDefaultItem Value

data SharedStatement
  = SharedBind SPattern SExpr SourceSpan
  | SharedThen SExpr
  | SharedLet LocalBlock

data ListQualifier
  = ListGenerator SPattern SExpr
  | ListGuard SExpr
  | ListLet LocalBlock

data LocalBlock
  = NamedBlock [FixityDecl] [(String, Maybe SAnnotation, SExpr)]
  | PatternBlock [FixityDecl] [LocalDecl]

data LocalDecl = LocalValue Value | LocalPattern SPattern SExpr | LocalFixity FixityDecl

data Value
  = Signature String SAnnotation
  | Signatures [String] SAnnotation
  | Equation String [SPattern] (Maybe SAnnotation) SExpr

reservedWords :: [String]
reservedWords =
  ["data", "class", "instance", "where", "case", "of", "do", "let", "in", "if", "then", "else", "forall", "exists", "True", "False", "bot", "module", "import"]

-- Resolve the fixed vocabulary once for each syntax profile. A token now
-- needs one membership test, rather than composing three list searches.
metadataReservedSet = Set.fromList compareString reservedWords

sharedReservedSet =
  Set.fromList
    compareString
    ( append
        (filter (\word -> not (elem eqString word sharedOrdinaryLegacyWords)) reservedWords)
        sharedReservedWords
    )

sharedOperatorSet = Set.fromList compareString sharedValueOperators

sharedOperatorFixities :: Map String Fixity
sharedOperatorFixities =
  M.fromList
    compareString
    [ ("*", InfixLeft 7),
      ("/", InfixLeft 7),
      ("%", InfixLeft 7),
      ("+", InfixLeft 6),
      ("-", InfixLeft 6),
      ("++", InfixRight 5),
      ("==", InfixNone 4),
      ("/=", InfixNone 4),
      ("<", InfixNone 4),
      ("<=", InfixNone 4),
      (">", InfixNone 4),
      (">=", InfixNone 4),
      ("<$", InfixLeft 4),
      ("<*>", InfixLeft 4),
      ("*>", InfixLeft 4),
      ("<*", InfixLeft 4),
      ("&&", InfixRight 3),
      ("||", InfixRight 2),
      (">>=", InfixLeft 1),
      (">>", InfixLeft 1),
      ("$", InfixRight 0)
    ]

identifier :: Parser String
identifier = directToParser cIdentifier

upperIdentifier :: Parser String
upperIdentifier = directToParser cUpperIdent

lowerIdentifier :: Parser String
lowerIdentifier = directToParser cLowerIdent

reservedSetFor :: SourceSyntax -> Set String
reservedSetFor syntax =
  case syntax of
    MetadataSyntax -> metadataReservedSet
    _ -> sharedReservedSet

cNamedIdentifier :: (Int -> Bool) -> String -> ParseEnv -> [Token] -> [Token] -> CResult String
cNamedIdentifier predicate expected env tokens previous =
  case tokens of
    [] -> CErr ("unexpected end of input; expected " ++ expected) tokens previous False
    t : rest ->
      let name = tokenText t
       in if stringLength name > 0 && predicate (stringCodeAt name 0)
            then
              let syntax = peSyntax env
                  words = reservedSetFor syntax
               in if Set.member compareString name words
                    then CErr ("unexpected reserved word " ++ name) rest tokens False
                    else
                      if isHaskellSurfaceSyntax syntax && not (sharedIdentifier name)
                        then CErr "shared source identifiers must be ASCII" rest tokens False
                        else COk name rest tokens True
            else CErr ("unexpected " ++ (name ++ ("; expected " ++ expected))) tokens previous False

cLowerIdent :: ParseEnv -> [Token] -> [Token] -> CResult String
cLowerIdent env tokens previous =
  case tokens of
    [] -> CErr "unexpected end of input; expected variable name" tokens previous False
    t : rest ->
      let name = tokenText t
          len = stringLength name
          c0 = if len > 0 then stringCodeAt name 0 else (-1)
          okStart =
            if c0 >= 97 && c0 <= 122
              then True
              else c0 >= 128 && U.isLower c0
       in if okStart
            then
              let syntax = peSyntax env
                  words = reservedSetFor syntax
               in if Set.member compareString name words
                    then CErr ("unexpected reserved word " ++ name) rest tokens False
                    else
                      if isHaskellSurfaceSyntax syntax && not (sharedIdentifier name)
                        then CErr "shared source identifiers must be ASCII" rest tokens False
                        else COk name rest tokens True
            else CErr ("unexpected " ++ (name ++ "; expected variable name")) tokens previous False

cUpperIdent :: ParseEnv -> [Token] -> [Token] -> CResult String
cUpperIdent env tokens previous =
  case tokens of
    [] -> CErr "unexpected end of input; expected constructor name" tokens previous False
    t : rest ->
      let name = tokenText t
          len = stringLength name
          c0 = if len > 0 then stringCodeAt name 0 else (-1)
          okStart =
            if c0 >= 65 && c0 <= 90
              then True
              else c0 >= 128 && U.isUpper c0
       in if okStart
            then
              let syntax = peSyntax env
                  words = reservedSetFor syntax
               in if Set.member compareString name words
                    then CErr ("unexpected reserved word " ++ name) rest tokens False
                    else
                      if isHaskellSurfaceSyntax syntax && not (sharedIdentifier name)
                        then CErr "shared source identifiers must be ASCII" rest tokens False
                        else COk name rest tokens True
            else CErr ("unexpected " ++ (name ++ "; expected constructor name")) tokens previous False

cIdentifier :: ParseEnv -> [Token] -> [Token] -> CResult String
cIdentifier = cNamedIdentifier U.isAlpha "identifier"

cMlfQualifier :: ParseEnv -> [Token] -> [Token] -> CResult String
cMlfQualifier env tokens previous =
  let start = cursorToken env tokens
   in case cUpperIdent env tokens previous of
        CErr msg eTokens ePrev u -> CErr msg eTokens ePrev u
        COk prefix r1 p1 _ ->
          let mlf = isMlfHaskellSyntax (peSyntax env)
           in case r1 of
                [] -> CErr "expected ." r1 p1 True
                dot : rest2 ->
                  let checkDot =
                        if mlf
                          then
                            if not (adjacentTokens start dot)
                              then CErr "expected an adjacent qualifier dot" r1 p1 True
                              else cSymbolPrefix "." env r1 p1
                          else
                            if not (eqString (tokenText dot) ".")
                              then CErr "expected ." r1 p1 True
                              else
                                if not (adjacentTokens start dot)
                                  then CErr "expected an adjacent qualifier dot" r1 p1 True
                                  else COk "." rest2 r1 True
                   in case checkDot of
                        CErr msg eTokens ePrev _ -> CErr msg eTokens ePrev True
                        COk _ r2 p2 _ ->
                          let leaf = cursorToken env r2
                           in if tokenLine dot == tokenLine leaf && tokenColumn dot + 1 == tokenColumn leaf
                                then COk prefix r2 p2 True
                                else CErr "expected an adjacent qualified name" r2 p2 True

startsWithDot :: String -> Bool
startsWithDot text = stringLength text > 0 && stringCodeAt text 0 == 46

validQualifierName :: SourceSyntax -> String -> Bool
validQualifierName syntax name =
  let len = stringLength name
      c0 = if len > 0 then stringCodeAt name 0 else (-1)
      okStart =
        if c0 >= 65 && c0 <= 90
          then True
          else c0 >= 128 && U.isUpper c0
   in okStart
        && not (Set.member compareString name (reservedSetFor syntax))
        && (not (isHaskellSurfaceSyntax syntax) || sharedIdentifier name)

cQualifiers :: Bool -> Bool -> ParseEnv -> [String] -> [Token] -> [Token] -> Bool -> ([String], [Token], [Token], Bool)
cQualifiers adjacentFirst allowSplit env acc tokens previous consumed =
  case tokens of
    t1 : rest1 ->
      let s1 = tokenText t1
       in if validQualifierName (peSyntax env) s1
            then case rest1 of
              t2 : rest2 ->
                let finishWhole =
                      let leaf = cursorToken env rest2
                       in if tokenLine t2 == tokenLine leaf && tokenColumn t2 + 1 == tokenColumn leaf
                            then
                              let acc' = s1 : acc
                               in seq acc' (cQualifiers adjacentFirst allowSplit env acc' rest2 rest1 True)
                            else (reverse acc, tokens, previous, consumed)
                    finishSplit =
                      case cSymbolPrefix "." env rest1 tokens of
                        COk _ next nextPrev _ ->
                          let leaf = cursorToken env next
                           in if tokenLine t2 == tokenLine leaf && tokenColumn t2 + 1 == tokenColumn leaf
                                then
                                  let acc' = s1 : acc
                                   in seq acc' (cQualifiers adjacentFirst allowSplit env acc' next nextPrev True)
                                else (reverse acc, tokens, previous, consumed)
                        CErr _ _ _ _ -> (reverse acc, tokens, previous, consumed)
                 in if adjacentFirst
                      then
                        if adjacentTokens t1 t2
                          then
                            let s2 = tokenText t2
                             in if eqString s2 "."
                                  then finishWhole
                                  else
                                    if allowSplit && startsWithDot s2
                                      then finishSplit
                                      else (reverse acc, tokens, previous, consumed)
                          else (reverse acc, tokens, previous, consumed)
                      else
                        let s2 = tokenText t2
                         in if eqString s2 "."
                              then
                                if adjacentTokens t1 t2
                                  then finishWhole
                                  else (reverse acc, tokens, previous, consumed)
                              else
                                if allowSplit && startsWithDot s2 && adjacentTokens t1 t2
                                  then finishSplit
                                  else (reverse acc, tokens, previous, consumed)
              [] -> (reverse acc, tokens, previous, consumed)
            else (reverse acc, tokens, previous, consumed)
    [] -> (reverse acc, tokens, previous, consumed)

cIdentQualifiers :: ParseEnv -> [String] -> [Token] -> [Token] -> Bool -> ([String], [Token], [Token], Bool)
cIdentQualifiers env =
  let mlf = isMlfHaskellSyntax (peSyntax env)
   in cQualifiers mlf mlf env

cOpQualifiers :: ParseEnv -> [String] -> [Token] -> [Token] -> Bool -> ([String], [Token], [Token], Bool)
cOpQualifiers env = cQualifiers (isMlfHaskellSyntax (peSyntax env)) True env

cUpperLeaf :: ParseEnv -> [Token] -> [Token] -> CResult String
cUpperLeaf env tokens previous =
  case tokens of
    [] -> CErr "unexpected end of input; expected False" tokens previous False
    t : rest ->
      let name = tokenText t
       in if eqString name "True"
            then COk name rest tokens True
            else
              if eqString name "False"
                then COk name rest tokens True
                else case cUpperIdent env tokens previous of
                  ok@(COk _ _ _ _) -> ok
                  CErr msg eTokens ePrev False ->
                    let errFalse = CErr ("unexpected " ++ (name ++ "; expected False")) tokens previous False
                     in if cursorOffset env eTokens > cursorOffset env tokens
                          then CErr msg eTokens ePrev False
                          else errFalse
                  err -> err

cUpperReference :: ParseEnv -> [Token] -> [Token] -> CResult String
cUpperReference env tokens previous =
  case cIdentQualifiers env [] tokens previous False of
    (prefixes, rest, prev1, used1) ->
      case cUpperLeaf env rest prev1 of
        COk leaf rest2 prev2 used2 ->
          let qn = case prefixes of [] -> leaf; _ -> qualifiedName prefixes leaf
           in seq qn (COk qn rest2 prev2 (used1 || used2))
        CErr msg eTokens ePrev used2 ->
          CErr msg eTokens ePrev (used1 || used2)

upperReference :: Parser String
upperReference = directToParser cUpperReference

referenceAt located = do
  syntax <- pSourceSyntax
  case located of
    (location, name) -> case syntax of
      MetadataSyntax -> pPure (SVar name)
      _ -> pPure (SCallSite (referenceLeaf name) location (SVar name))

-- Select the token while the cursor is current. Delayed coordinate reads
-- then retain its token alone, even when they outlive the parser.
referenceToken :: Parser Token
referenceToken =
  Parser
    ( \state -> case state of
        ParseState _ (token : _) _ _ _ _ _ _ -> PSuccess token state False
        ParseState _ [] finish _ _ _ _ _ -> PSuccess finish state False
    )

-- The final identifier consumes one whole token; a successful qualifier
-- consumes an identifier followed by a dot. Capture those token endpoints
-- as the grammar runs, without measuring both remaining token lists.
cLocatedLowerReference :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cLocatedLowerReference env tokens previous =
  case tokens of
    Token text sl sc el ec : _ ->
      let c0 = if stringLength text > 0 then stringCodeAt text 0 else (-1)
       in if c0 >= 97 && c0 <= 122
            then case cLowerIdent env tokens previous of
              COk name r1 p1 _ ->
                case env of
                  ParseEnv file _ syntax _ owner pkg ->
                    case syntax of
                      MetadataSyntax ->
                        let node = SVar name
                         in seq node (COk node r1 p1 True)
                      _ ->
                        let loc = SourceSpan pkg owner file sl sc el ec
                            node = SCallSite name loc (SVar name)
                         in seq loc (seq node (COk node r1 p1 True))
              CErr msg eTokens ePrev _ -> CErr msg eTokens ePrev False
            else cLocatedLowerReferenceGeneral env tokens previous
    [] -> cLocatedLowerReferenceGeneral env tokens previous

cLocatedLowerReferenceGeneral :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cLocatedLowerReferenceGeneral env tokens previous =
  case cIdentQualifiers env [] tokens previous False of
    (prefixes, rest, prev1, used1) ->
      case cLowerIdent env rest prev1 of
        CErr msg eTokens ePrev _ -> CErr msg eTokens ePrev False
        COk suffix rest2 prev2 used2 ->
          let name = case prefixes of [] -> suffix; _ -> qualifiedName prefixes suffix
              used = used1 || used2
           in seq
                name
                ( case env of
                    ParseEnv file eof syntax _ owner pkg ->
                      case syntax of
                        MetadataSyntax ->
                          let node = SVar name
                           in seq node (COk node rest2 prev2 used)
                        _ ->
                          case (case tokens of t : _ -> t; [] -> eof) of
                            Token _ sl sc _ _ ->
                              case (case rest of t : _ -> t; [] -> eof) of
                                Token _ _ _ el ec ->
                                  let loc = SourceSpan pkg owner file sl sc el ec
                                      node = SCallSite suffix loc (SVar name)
                                   in seq loc (seq node (COk node rest2 prev2 used))
                )

locatedLowerReference :: Parser SExpr
locatedLowerReference = directToParser cLocatedLowerReference

cLowerReference :: ParseEnv -> [Token] -> [Token] -> CResult String
cLowerReference env tokens previous =
  case cIdentQualifiers env [] tokens previous False of
    (prefixes, rest, prev1, used1) ->
      case cLowerIdent env rest prev1 of
        CErr msg eTokens ePrev _ -> CErr msg eTokens ePrev False
        COk suffix rest2 prev2 used2 ->
          let qn = case prefixes of [] -> suffix; _ -> qualifiedName prefixes suffix
           in seq qn (COk qn rest2 prev2 (used1 || used2))

qualified :: Parser String -> Parser String
qualified = qualifiedWith qualifiedName

qualifiedName :: [String] -> String -> String
qualifiedName prefixes name =
  case prefixes of
    [] -> name
    _ -> concatStrings (qualifiedParts prefixes name)

qualifiedParts :: [String] -> String -> [String]
qualifiedParts prefixes name =
  case prefixes of
    [] -> [name]
    prefix : rest -> prefix : "." : qualifiedParts rest name

qualifiedWith build final = do
  prefixes <- pMany (pTry mlfQualifier)
  item <- final
  pPure (build prefixes item)

cModuleName :: ParseEnv -> [Token] -> [Token] -> CResult String
cModuleName env tokens previous =
  case cIdentQualifiers env [] tokens previous False of
    (prefixes, rest, prev1, used1) ->
      case cUpperIdent env rest prev1 of
        COk leaf rest2 prev2 used2 -> COk (qualifiedName prefixes leaf) rest2 prev2 (used1 || used2)
        CErr msg eTokens ePrev used2 -> CErr msg eTokens ePrev (used1 || used2)

moduleName :: Parser String
moduleName = directToParser cModuleName

-- Only contiguous Mod.leaf qualifies. The scanner may have combined the
-- separator and a symbol into one token (M.<$>, or M.. for composition).
mlfQualifier = directToParser cMlfQualifier

parseExpr :: String -> String -> Either String SExpr
parseExpr = parseExprWithProfile MlfHaskellV1

parseAnnotation :: String -> Either String SAnnotation
parseAnnotation = parseAnnotationWithProfile MlfHaskellV1

-- Fragment parsers have no file-selection authority. Their caller supplies
-- the grammar, while complete source files always go through the prologue.
parseExprWithProfile syntax file source = do
  tokens <- layoutTokensWithProfile syntax False file source
  result <- runDirectWithProfileAndTupleSectionsInPackage "main" syntax True cExpr file tokens
  when (isSharedSyntax syntax) (validateSharedExpression result)
  Right (if isMlfHaskellSyntax syntax then quantifyMlfExpr Set.empty result else result)

parseAnnotationWithProfile syntax source = do
  tokens <- layoutTokensWithProfile syntax False "<type>" source
  runDirectWithProfileAndTupleSectionsInPackage "main" syntax True cAnnotation "<type>" tokens

parseLayout :: forall a. Bool -> Parser a -> String -> String -> Either String a
parseLayout program parser file source = do
  tokens <- layoutTokensWithProfile MlfHaskellV1 program file source
  runParserWithProfile MlfHaskellV1 parser file tokens

parseModule :: String -> String -> Either String SourceModule
parseModule = parseSourceModuleWith BareSource Nothing

parseModuleInPackage :: String -> String -> String -> Either String SourceModule
parseModuleInPackage sourcePackage = parseSourceModule sourcePackage Nothing

-- Artifact metadata uses legacy quantification/annotation grammar but wired
-- canonical type names. This profile is never selected by a source marker.
parseMetadataModule :: String -> String -> Either String SourceModule
parseMetadataModule file source = do
  tokens <- layoutTokensWithProfile MetadataSyntax True file source
  runDirectWithProfileAndTupleSectionsInPackage "main" MetadataSyntax True (cSourceModuleWith cEquationExpression file) file tokens

sourceOrMetadata :: forall a. Parser a -> Parser a -> Parser a
sourceOrMetadata source metadata =
  Parser
    ( \state -> case state of
        ParseState _ _ _ MetadataSyntax _ _ _ _ -> pRun metadata state
        _ -> pRun source state
    )

metadataAtom :: forall a. (String -> a) -> Parser a -> Parser a
metadataAtom construct fallback =
  Parser
    ( \state -> case state of
        ParseState _ _ _ MetadataSyntax _ _ _ _ ->
          pRun (pChoice (pTry (pMap construct metadataBuiltinName)) fallback) state
        _ -> pRun fallback state
    )

cMetadataBuiltinName :: ParseEnv -> [Token] -> [Token] -> CResult String
cMetadataBuiltinName env tokens previous =
  case tokens of
    t1 : rest1 ->
      let s1 = tokenText t1
       in if eqString s1 "["
            then case rest1 of
              t2 : rest ->
                if eqString (tokenText t2) "]"
                  then COk "[]" rest rest1 True
                  else CErr ("unexpected " ++ (tokenText t2 ++ "; expected ]")) rest1 tokens True
              [] -> CErr "unexpected end of input; expected ]" [] tokens True
            else
              if eqString s1 "("
                then case rest1 of
                  [] -> CErr "unexpected end of input; expected )" [] tokens True
                  _ -> cMetadataTupleBuiltin env rest1 tokens
                else CErr ("unexpected " ++ (s1 ++ "; expected (")) tokens previous False
    [] -> CErr "unexpected end of input; expected (" tokens previous False

cMetadataTupleBuiltin :: ParseEnv -> [Token] -> [Token] -> CResult String
cMetadataTupleBuiltin env tokens previous =
  let loop count cur curPrev =
        case cur of
          t : rest ->
            let s = tokenText t
             in if eqString s ","
                  then
                    let next = count + 1
                     in seq next (loop next rest cur)
                  else
                    if eqString s ")"
                      then
                        if count == 0
                          then COk "()" rest cur True
                          else case sourceTupleNameEither (1 + count) of
                            Right name -> COk name rest cur True
                            Left msg -> CErr msg cur curPrev True
                      else
                        if count == 0
                          then CErr ("unexpected " ++ (s ++ "; expected )")) cur curPrev True
                          else case sourceTupleNameEither (1 + count) of
                            Right _ -> CErr ("unexpected " ++ (s ++ "; expected )")) cur curPrev True
                            Left msg -> CErr msg cur curPrev True
          [] ->
            if count == 0
              then CErr "unexpected end of input; expected )" cur curPrev True
              else case sourceTupleNameEither (1 + count) of
                Right _ -> CErr "unexpected end of input; expected )" cur curPrev True
                Left msg -> CErr msg cur curPrev True
   in loop 0 tokens previous

metadataBuiltinName :: Parser String
metadataBuiltinName = directToParser cMetadataBuiltinName

parseModuleWithProfile :: SourceSyntax -> String -> String -> Either String SourceModule
parseModuleWithProfile syntax = parseSourceModuleWith BareSource (Just syntax)

parseModuleWithProfileInPackage :: String -> SourceSyntax -> String -> String -> Either String SourceModule
parseModuleWithProfileInPackage sourcePackage syntax = parseSourceModule sourcePackage (Just syntax)

parseModuleSelectedInPackage = parseModuleWithProfileInPackage

-- The package printed in source locations is not an authority. In
-- particular, "main" is both a valid package and the default display name.
data SourceOrigin = BareSource | PackageSource String Bool

originPackage BareSource = "main"
originPackage (PackageSource pkg _) = pkg

parseSourceModule sourcePackage = parseSourceModuleWith (PackageSource sourcePackage False)

parseSourceModuleWith origin requested file source =
  let check syntax _ = case requested of
        Nothing -> Right ()
        Just expected -> checkSelectedProfile expected syntax file
   in parseModuleCheckingWith origin check file source

validPackageVersion :: String -> Bool
validPackageVersion version =
  let size = stringLength version
      scan i dots digits =
        if i == size
          then dots == 2 && digits
          else
            let code = stringCodeAt version i
             in if isDigit code
                  then scan (i + 1) dots True
                  else code == 46 && digits && dots < 2 && scan (i + 1) (dots + 1) False
   in scan 0 0 False

isAuthorizedBaseLibraryIdentity :: String -> Bool
isAuthorizedBaseLibraryIdentity identity =
  let size = stringLength identity
      prefix = "mlf-base/"
      suffix = "/library"
      start = stringLength prefix
      end = size - stringLength suffix
   in end
        > start
        && textStartsAt identity 0 prefix
        && textStartsAt identity end suffix
        && validPackageVersion (stringSlice identity start (end - start))

allowsBasePreludeDefinition syntax origin =
  case origin of
    BareSource -> False
    PackageSource identity allowed ->
      allowed && isMlfHaskellSyntax syntax && isAuthorizedBaseLibraryIdentity identity

allowsPackagePreludeImport syntax origin =
  isMlfHaskellSyntax syntax && case origin of
    BareSource -> False
    PackageSource pkg _ -> not (eqString pkg "")

-- Package assertions observe the selected syntax before layout. Keep the
-- prologue and checked source together so every caller still runs selection.
parseModuleChecking :: String -> (SourceSyntax -> Cursor -> Either String ()) -> String -> String -> Either String SourceModule
parseModuleChecking sourcePackage = parseModuleCheckingWith (PackageSource sourcePackage False)

parseModuleCheckingWith = parseModuleInput False

-- Only explicitly inline programs can end with an expression. They share
-- prologue selection, declaration checks and import policy with source files.
parseInlineModule :: String -> String -> Either String SourceModule
parseInlineModule = parseModuleInput True BareSource (\_ _ -> Right ())

parseModuleInput allowTrailingExpr origin check file source =
  do
    (syntax, extensions, end) <- selectSourcePrologueDetails file source
    let allowTupleSections =
          not (isSharedSyntax syntax) || elem eqString "TupleSections" extensions
    check syntax end
    tokens <- layoutTokensWithProfile syntax True file source
    result <-
      runDirectWithProfileAndTupleSectionsInPackage
        (originPackage origin)
        syntax
        allowTupleSections
        (cModuleInput allowTrailingExpr (isMlfHaskellSyntax syntax && elem eqString "UndecidableInstances" extensions) (cEquationExpressionWith True) file)
        file
        tokens
    when
      (eqString (moduleIdentity result) "MLF.Primitive")
      (Left "MLF.Primitive is a reserved native builtin module")
    when
      ( isHaskellSurfaceSyntax syntax
          && eqString (moduleIdentity result) "Prelude"
          && not (allowsBasePreludeDefinition syntax origin)
      )
      (Left "Prelude is reserved for the legacy guest builtin; Haskell source uses MLF.Primitive")
    when
      (isMlfHaskellSyntax syntax)
      ( case result of
          SourceModule _ _ _ imports _ _ _ _ _ _ _ -> mapM_ (validateSurfaceImportWith origin syntax) imports
      )
    if isSharedSyntax syntax
      then do
        validateSharedModuleSyntax result
        Right result
      else Right result

data ModuleHeader = ModuleHeader String [Import] SourceSyntax Cursor

data PartialModuleHeader
  = ModuleHeaderNeedMore
  | ModuleHeaderReady ModuleHeader

headerModuleIdentity :: ModuleHeader -> String
headerModuleIdentity (ModuleHeader identity _ _ _) = identity

headerImports :: ModuleHeader -> [Import]
headerImports (ModuleHeader _ imports _ _) = imports

headerSyntax :: ModuleHeader -> SourceSyntax
headerSyntax (ModuleHeader _ _ syntax _) = syntax

headerPrologueEnd :: ModuleHeader -> Cursor
headerPrologueEnd (ModuleHeader _ _ _ end) = end

checkListEither :: forall a. (a -> Either String ()) -> [a] -> Either String ()
checkListEither f xs =
  case xs of
    [] -> Right ()
    x : rest ->
      case f x of
        Left err -> Left err
        Right _ -> checkListEither f rest

-- Parse only the prologue, optional module header/export list, and leading
-- import declarations without lexing or parsing the module body.
parseModuleHeaderChecking ::
  (SourceSyntax -> Cursor -> Either String ()) ->
  String ->
  String ->
  Either String ModuleHeader
parseModuleHeaderChecking = parseModuleHeaderCheckingWith BareSource

parseModuleHeaderCheckingInPackage ::
  String ->
  (SourceSyntax -> Cursor -> Either String ()) ->
  String ->
  String ->
  Either String ModuleHeader
parseModuleHeaderCheckingInPackage sourcePackage = parseModuleHeaderCheckingWith (PackageSource sourcePackage False)

parseModuleHeaderCheckingWith origin check file source =
  case parseModuleHeaderPartialCheckingWith origin False check file source of
    Left err -> Left err
    Right ModuleHeaderNeedMore -> Left (file ++ ": unexpected incomplete module header")
    Right (ModuleHeaderReady header) -> Right header

parseModuleHeaderPartialChecking ::
  Bool ->
  (SourceSyntax -> Cursor -> Either String ()) ->
  String ->
  String ->
  Either String PartialModuleHeader
parseModuleHeaderPartialChecking = parseModuleHeaderPartialCheckingWith BareSource

parseModuleHeaderPartialCheckingInPackage ::
  String ->
  Bool ->
  (SourceSyntax -> Cursor -> Either String ()) ->
  String ->
  String ->
  Either String PartialModuleHeader
parseModuleHeaderPartialCheckingInPackage sourcePackage = parseModuleHeaderPartialCheckingWith (PackageSource sourcePackage False)

parseModuleHeaderPartialCheckingWith origin isPartial check file source =
  let finishHeader syntax extensions end tokens =
        let allowTupleSections =
              not (isSharedSyntax syntax) || elem eqString "TupleSections" extensions
         in do
              parsed <-
                runDirectWithProfileAndTupleSectionsInPackage
                  (originPackage origin)
                  syntax
                  allowTupleSections
                  cSourceModuleHeader
                  file
                  tokens
              case parsed of
                (header, imports) ->
                  let identity = case header of
                        Nothing -> "Main"
                        Just (name, _) -> name
                   in do
                        when
                          (eqString identity "MLF.Primitive")
                          (Left "MLF.Primitive is a reserved native builtin module")
                        when
                          ( isHaskellSurfaceSyntax syntax
                              && eqString identity "Prelude"
                              && not (allowsBasePreludeDefinition syntax origin)
                          )
                          (Left "Prelude is reserved for the legacy guest builtin; Haskell source uses MLF.Primitive")
                        when
                          (isMlfHaskellSyntax syntax)
                          (checkListEither (validateSurfaceImportWith origin syntax) imports)
                        when
                          (isSharedSyntax syntax)
                          ( do
                              unless
                                (isJust header)
                                (Left (file ++ ": shared source requires a named declaration-only module"))
                              checkListEither validateSharedImport imports
                              case header of
                                Just (_, Just items) -> checkListEither validateSharedExport items
                                _ -> Right ()
                          )
                        Right (ModuleHeaderReady (ModuleHeader identity imports syntax end))
      finishScan syntax extensions end scanned =
        case scanned of
          HeaderScanNeedMore -> Right ModuleHeaderNeedMore
          HeaderScanFallbackFull mbHeader -> do
            _ <- scanFullProfileTokens syntax file source
            tokens <- case mbHeader of
              Just (ordered, finish) -> layoutModuleHeaderScanned syntax file source ordered finish
              Nothing -> layoutTokensWithProfile syntax True file source
            finishHeader syntax extensions end tokens
          HeaderScanReady ordered finish _ -> do
            tokens <- layoutModuleHeaderScanned syntax file source ordered finish
            finishHeader syntax extensions end tokens
   in case selectSourcePrologueHeader isPartial file source of
        Left err -> Left err
        Right PrologueNeedMore -> Right ModuleHeaderNeedMore
        Right (PrologueReady syntax extensions end) ->
          if isSharedSyntax syntax
            then case scanModuleHeaderTokens isPartial syntax file source end of
              Left err -> Left err
              Right HeaderScanNeedMore -> Right ModuleHeaderNeedMore
              Right scanned ->
                do
                  check syntax end
                  finishScan syntax extensions end scanned
            else do
              check syntax end
              case scanModuleHeaderTokens isPartial syntax file source end of
                Left err -> Left err
                Right HeaderScanNeedMore -> Right ModuleHeaderNeedMore
                Right scanned -> finishScan syntax extensions end scanned

parseProgram :: String -> String -> Either String SProgram
parseProgram file source =
  case parseInlineModule file source of
    Left e -> Left e
    Right m ->
      case m of
        SourceModule _ name _ imports _ _ _ _ _ _ _ ->
          case name of
            Just _ ->
              Left
                "use parseModule and module-aware compilation for module declarations or imports"
            Nothing ->
              if null imports
                then standaloneProgram m
                else
                  Left
                    "use parseModule and module-aware compilation for module declarations or imports"

moduleIdentity :: SourceModule -> String
moduleIdentity (SourceModule _ name _ _ _ _ _ _ _ _ _) =
  case name of
    Nothing -> "Main"
    Just n -> n

standaloneProgram :: SourceModule -> Either String SProgram
standaloneProgram = standaloneProgramWith (\expression -> expression)

standaloneProgramWith wrapEntry source@(SourceModule _ _ _ _ _ _ _ _ _ syntax frontendDecls) =
  if not (isEmptySourceFrontendDecls frontendDecls)
    then Left "use parseModule and module-aware compilation for frontend metadata declarations"
    else case if isMlfHaskellSyntax syntax then quantifyMlfModule source else source of
      SourceModule _ _ _ _ datatypes classes instances values body _ _ ->
        let entry =
              case body of
                Just e -> Right e
                Nothing ->
                  if any (\(n, _, _) -> eqString n "main") values
                    then Right (SVar "main")
                    else Left "a declaration-only program needs a main binding"
         in case entry of
              Left e -> Left e
              Right e ->
                case Surface.bindValues values (wrapEntry e) of
                  Left error -> Left error
                  Right expression ->
                    case Surface.closeSourceInstances values instances of
                      Left error -> Left error
                      Right closed ->
                        Right
                          ( if (null classes && null closed)
                              then SProgram datatypes expression
                              else SClassProgram datatypes classes closed expression
                          )

cModuleHeaderDecl :: ParseEnv -> [Token] -> [Token] -> CResult (String, Maybe [Export])
cModuleHeaderDecl env tokens previous =
  case tokens of
    t : rest ->
      if eqString (tokenText t) "module"
        then case cModuleName env rest tokens of
          CErr msg eTokens ePrev _ -> CErr msg eTokens ePrev True
          COk name r1 p1 _ ->
            let afterExports exports r2 p2 =
                  case r2 of
                    tWhere : r3 ->
                      if eqString (tokenText tWhere) "where"
                        then COk (name, exports) r3 r2 True
                        else CErr ("unexpected " ++ (tokenText tWhere ++ "; expected where")) r2 p2 True
                    [] -> CErr "unexpected end of input; expected where" r2 p2 True
             in case r1 of
                  tOpen : _ ->
                    if eqString (tokenText tOpen) "("
                      then case cParens (cSepEndByToken (cExportItem True) ",") env r1 p1 of
                        COk items r2 p2 _ -> afterExports (Just items) r2 p2
                        CErr msg eTokens ePrev _ -> CErr msg eTokens ePrev True
                      else afterExports Nothing r1 p1
                  [] -> afterExports Nothing r1 p1
        else CErr ("unexpected " ++ (tokenText t ++ "; expected module")) tokens previous False
    [] -> CErr "unexpected end of input; expected module" tokens previous False

cImportWithSep :: ParseEnv -> [Token] -> [Token] -> CResult Import
cImportWithSep env tokens previous =
  case cImportDeclaration env tokens previous of
    CErr msg eTokens ePrev used -> CErr msg eTokens ePrev used
    COk imp r1 p1 used1 ->
      case cSeparator env r1 p1 of
        COk _ r2 p2 used2 -> COk imp r2 p2 (used1 || used2)
        CErr msg eTokens ePrev used2 -> CErr msg eTokens ePrev (used1 || used2)

cSourceModuleHeader :: ParseEnv -> [Token] -> [Token] -> CResult (Maybe (String, Maybe [Export]), [Import])
cSourceModuleHeader env tokens previous =
  let goHeader header r1 p1 used1 =
        let modName = case header of Just (name, _) -> name; Nothing -> "Main"
            env1 = envWithModule modName env
         in case cBraces (cMany cImportWithSep) env1 r1 p1 of
              COk imports r2 p2 used2 -> COk (header, imports) r2 p2 (used1 || used2)
              CErr msg eTokens ePrev used2 -> CErr msg eTokens ePrev (used1 || used2)
   in case cModuleHeaderDecl env tokens previous of
        COk hdr r1 p1 used1 -> goHeader (Just hdr) r1 p1 used1
        CErr _ _ _ False -> goHeader Nothing tokens previous False
        CErr msg eTokens ePrev True -> CErr msg eTokens ePrev True

cSourceModuleWith ::
  (ParseEnv -> [Token] -> [Token] -> CResult SExpr) ->
  String ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult SourceModule
cSourceModuleWith = cSourceModuleWithFlags False

cSourceModuleWithFlags = cModuleInput False

cModuleInput allowTrailingExpr allowUndecidable rhsDirect file env tokens previous =
  let syntax = peSyntax env
      declWithSep env1 t p =
        case cTopDeclarationWith rhsDirect env1 t p of
          CErr msg eTokens ePrev used -> CErr msg eTokens ePrev used
          COk decl r1 p1 used1 ->
            case cSeparator env1 r1 p1 of
              COk _ r2 p2 used2 -> COk decl r2 p2 (used1 || used2)
              CErr msg eTokens ePrev used2 -> CErr msg eTokens ePrev (used1 || used2)
      parseBody header r1 p1 used1 =
        let modName = case header of Just (name, _) -> name; Nothing -> "Main"
            env1 = envWithModule modName env
         in case cBraces
              ( \e ts ps ->
                  case cMany cImportWithSep e ts ps of
                    CErr msg et ep u -> CErr msg et ep u
                    COk imports r2 p2 u2 ->
                      case cMany declWithSep e r2 p2 of
                        CErr msg et ep u3 -> CErr msg et ep (u2 || u3)
                        COk declarations r3 p3 u3 ->
                          let u23 = u2 || u3
                              slot d = case d of
                                ValueTop value -> Just value
                                _ -> Nothing
                           in case groupValuesFor syntax (map slot declarations) of
                                Left err -> CErr err r3 p3 u23
                                Right values ->
                                  let finishWith body r4 p4 u4 =
                                        let fixities =
                                              concatMap
                                                ( \d -> case d of
                                                    FixityTop f -> [f]
                                                    ClassTop _ fs _ _ -> fs
                                                    _ -> []
                                                )
                                                declarations
                                            synonyms = append (namedKindChecks e r2) (concatMap (\d -> case d of TypeTop s -> [s]; _ -> []) declarations)
                                            newtypes = concatMap (\d -> case d of NewtypeTop _ _ pair _ -> [pair]; _ -> []) declarations
                                            strictFields = concatMap (\d -> case d of DataTop _ _ stricts _ -> stricts; _ -> []) declarations
                                            recordFields =
                                              concatMap
                                                ( \d -> case d of
                                                    DataTop _ _ _ recs -> recs
                                                    NewtypeTop _ _ _ recs -> recs
                                                    _ -> []
                                                )
                                                declarations
                                            classDefaults = concatMap (\d -> case d of ClassTop _ _ defs _ -> defs; _ -> []) declarations
                                            dependencies = concatMap (\d -> case d of ClassTop (SClassDecl cls _ _ _) _ _ fds -> if null fds then [] else [(cls, fds)]; _ -> []) declarations
                                            frontendDecls =
                                              if not allowUndecidable && null dependencies && (null fixities && (null synonyms && (null newtypes && (null strictFields && (null recordFields && null classDefaults)))))
                                                then emptySourceFrontendDecls
                                                else SourceFrontendDecls fixities synonyms newtypes strictFields recordFields classDefaults dependencies allowUndecidable
                                         in COk
                                              ( SourceModule
                                                  file
                                                  (case header of Nothing -> Nothing; Just (name, _) -> Just name)
                                                  (case header of Nothing -> Nothing; Just (_, exports) -> exports)
                                                  imports
                                                  ( concatMap
                                                      ( \d -> case d of
                                                          DataTop a _ _ _ -> [a]
                                                          NewtypeTop a _ _ _ -> [a]
                                                          _ -> []
                                                      )
                                                      declarations
                                                  )
                                                  (concatMap (\d -> case d of ClassTop a _ _ _ -> [a]; _ -> []) declarations)
                                                  ( concatMap
                                                      ( \d -> case d of
                                                          DataTop _ derived _ _ -> derived
                                                          NewtypeTop _ derived _ _ -> derived
                                                          InstanceTop a -> [a]
                                                          _ -> []
                                                      )
                                                      declarations
                                                  )
                                                  values
                                                  body
                                                  syntax
                                                  frontendDecls
                                              )
                                              r4
                                              p4
                                              u4
                                   in case r3 of
                                        t : _ ->
                                          if closesExpression (tokenText t) || eqString (tokenText t) "import"
                                            then finishWith Nothing r3 p3 u23
                                            else case header of
                                              Just _ -> CErr "named modules contain declarations only; define main for the entry point" r3 p3 True
                                              Nothing ->
                                                if allowTrailingExpr && isMlfHaskellSyntax syntax
                                                  then case cExpr e r3 p3 of
                                                    COk value r4 p4 u4 -> finishWith (Just value) r4 p4 (u23 || u4)
                                                    CErr msg et ep used -> CErr msg et ep (u23 || used)
                                                  else CErr "source files contain declarations only; define main or use --expr" r3 p3 True
                                        [] -> finishWith Nothing r3 p3 u23
              )
              env1
              r1
              p1 of
              COk m rEnd pEnd used2 -> COk m rEnd pEnd (used1 || used2)
              CErr msg et ep used2 -> CErr msg et ep (used1 || used2)
   in case cModuleHeaderDecl env tokens previous of
        COk hdr r1 p1 used1 -> parseBody (Just hdr) r1 p1 used1
        CErr _ _ _ False -> parseBody Nothing tokens previous False
        CErr msg et ep True -> CErr msg et ep True

cSeparator :: ParseEnv -> [Token] -> [Token] -> CResult String
cSeparator _ tokens previous =
  case tokens of
    t : rest ->
      let s = tokenText t
       in if eqString s ";"
            then COk s rest tokens True
            else
              if eqString s "}"
                then COk s tokens previous False
                else CErr ("unexpected " ++ (s ++ "; expected }")) tokens previous False
    [] -> CErr "unexpected end of input; expected }" tokens previous False

cExportItem :: Bool -> ParseEnv -> [Token] -> [Token] -> CResult Export
cExportItem exporting env tokens previous =
  let parseTypeExport e ts ps =
        let nameRes = if exporting then cUpperReference e ts ps else cUpperIdent e ts ps
         in case nameRes of
              CErr msg et ep u -> CErr msg et ep u
              COk name r1 p1 u1 ->
                case r1 of
                  tOpen : _ ->
                    if eqString (tokenText tOpen) "("
                      then case cParens
                        ( \e1 ts1 ps1 ->
                            case ts1 of
                              tDots : rDots ->
                                if eqString (tokenText tDots) ".."
                                  then COk AllMembers rDots ts1 True
                                  else case cSepEndByToken cExportMember "," e1 ts1 ps1 of
                                    COk ms rm pm um -> COk (Members ms) rm pm um
                                    CErr msg et ep um -> CErr msg et ep um
                              [] -> COk (Members []) ts1 ps1 False
                        )
                        e
                        r1
                        p1 of
                        COk members r2 p2 u2 -> COk (ExportType name members) r2 p2 (u1 || u2)
                        CErr msg et ep True -> CErr msg et ep True
                        CErr _ _ _ False -> COk (ExportType name Abstract) r1 p1 u1
                      else COk (ExportType name Abstract) r1 p1 u1
                  [] -> COk (ExportType name Abstract) r1 p1 u1
      parseValueExport e ts ps =
        case (if exporting then cValueReference else cBindingName) e ts ps of
          COk name r1 p1 u1 -> COk (ExportValue name) r1 p1 u1
          CErr msg et ep u -> CErr msg et ep u
      parseModuleExport e ts ps =
        if exporting
          then case ts of
            t : rest ->
              if eqString (tokenText t) "module"
                then case cModuleName e rest ts of
                  COk name r2 p2 _ -> COk (ExportModule name) r2 p2 True
                  CErr msg et ep _ -> CErr msg et ep True
                else CErr ("unexpected " ++ (tokenText t ++ "; expected module")) ts ps False
            [] -> CErr "unexpected end of input; expected module" ts ps False
          else CErr "module export" ts ps False
   in cChoice parseModuleExport (cChoice parseValueExport parseTypeExport) env tokens previous

cExportMember :: ParseEnv -> [Token] -> [Token] -> CResult String
cExportMember env tokens previous =
  case tokens of
    t : rest ->
      let s = tokenText t
       in if eqString s "("
            then cParens cOperatorName env tokens previous
            else
              if eqString s "True" || eqString s "False"
                then COk s rest tokens True
                else cChoice cIdentifier (cChoice (cParens cOperatorName) (cChoice (cToken "True") (cToken "False"))) env tokens previous
    [] -> CErr "unexpected end of input; expected False" tokens previous False

cImportDeclaration :: ParseEnv -> [Token] -> [Token] -> CResult Import
cImportDeclaration env tokens previous =
  case tokens of
    t : rest ->
      if eqString (tokenText t) "import"
        then case ( case rest of
                      tq : rq ->
                        if eqString (tokenText tq) "qualified"
                          then (True, rq, rest)
                          else (False, rest, tokens)
                      [] -> (False, rest, tokens)
                  ) of
          (onlyQualified, r1, p1) ->
            case cModuleName env r1 p1 of
              CErr msg et ep _ -> CErr msg et ep True
              COk name r2 p2 _ ->
                let finishWithAlias alias r3 p3 =
                      case r3 of
                        tSel : rSel ->
                          let s = tokenText tSel
                           in if eqString s "hiding"
                                then case cImportItems env rSel r3 of
                                  COk items r4 p4 _ -> COk (Import name onlyQualified alias (Hiding items)) r4 p4 True
                                  CErr msg et ep _ -> CErr msg et ep True
                                else
                                  if eqString s "("
                                    then case cImportItems env r3 p3 of
                                      COk items r4 p4 _ -> COk (Import name onlyQualified alias (Only items)) r4 p4 True
                                      CErr msg et ep True -> CErr msg et ep True
                                      CErr _ _ _ False -> COk (Import name onlyQualified alias Everything) r3 p3 True
                                    else COk (Import name onlyQualified alias Everything) r3 p3 True
                        [] -> COk (Import name onlyQualified alias Everything) r3 p3 True
                 in case r2 of
                      tAs : rAs ->
                        if eqString (tokenText tAs) "as"
                          then case cModuleName env rAs r2 of
                            COk aliasName r3 p3 _ -> finishWithAlias (Just aliasName) r3 p3
                            CErr msg et ep _ -> CErr msg et ep True
                          else finishWithAlias Nothing r2 p2
                      [] -> finishWithAlias Nothing r2 p2
        else CErr ("unexpected " ++ (tokenText t ++ "; expected import")) tokens previous False
    [] -> CErr "unexpected end of input; expected import" tokens previous False

cImportItems :: ParseEnv -> [Token] -> [Token] -> CResult [Export]
cImportItems = cParens (cSepEndByToken (cExportItem False) ",")

cTopDeclarationChoices :: (ParseEnv -> [Token] -> [Token] -> CResult SExpr) -> ParseEnv -> [Token] -> [Token] -> CResult Top
cTopDeclarationChoices rhsDirect =
  parserToDirect
    ( pChoices
        [ pMap (\(decl, derived, stricts, recs) -> DataTop decl derived stricts recs) dataDeclaration,
          pMap (\(decl, derived, pair, recs) -> NewtypeTop decl derived pair recs) newtypeDeclaration,
          pMap (\(decl, fs, defs, fds) -> ClassTop decl fs defs fds) classDeclarationWithDependencies,
          pMap InstanceTop instanceDeclaration,
          pMap TypeTop typeSynonymDeclaration,
          pMap FixityTop fixityDeclaration,
          pMap ValueTop (directToParser (cValueDeclarationWith rhsDirect))
        ]
    )

cTopDeclarationWith :: (ParseEnv -> [Token] -> [Token] -> CResult SExpr) -> ParseEnv -> [Token] -> [Token] -> CResult Top
cTopDeclarationWith rhsDirect env tokens previous =
  case tokens of
    [] -> cTopDeclarationChoices rhsDirect env tokens previous
    t : _ ->
      let s = tokenText t
          res =
            if eqString s "data"
              then case parserToDirect dataDeclaration env tokens previous of
                COk (decl, derived, stricts, recs) r p u -> COk (DataTop decl derived stricts recs) r p u
                CErr msg et ep u -> CErr msg et ep u
              else
                if eqString s "newtype"
                  then case parserToDirect newtypeDeclaration env tokens previous of
                    COk (decl, derived, pair, recs) r p u -> COk (NewtypeTop decl derived pair recs) r p u
                    CErr msg et ep u -> CErr msg et ep u
                  else
                    if eqString s "class"
                      then case parserToDirect classDeclarationWithDependencies env tokens previous of
                        COk (decl, fs, defs, fds) r p u -> COk (ClassTop decl fs defs fds) r p u
                        CErr msg et ep u -> CErr msg et ep u
                      else
                        if eqString s "instance" || eqString s "deriving"
                          then case parserToDirect instanceDeclaration env tokens previous of
                            COk inst r p u -> COk (InstanceTop inst) r p u
                            CErr msg et ep u -> CErr msg et ep u
                          else
                            if eqString s "type"
                              then case parserToDirect typeSynonymDeclaration env tokens previous of
                                COk syn r p u -> COk (TypeTop syn) r p u
                                CErr msg et ep u -> CErr msg et ep u
                              else
                                if eqString s "infixl" || eqString s "infixr" || eqString s "infix"
                                  then case parserToDirect fixityDeclaration env tokens previous of
                                    COk fix r p u -> COk (FixityTop fix) r p u
                                    CErr msg et ep u -> CErr msg et ep u
                                  else case cValueDeclarationWith rhsDirect env tokens previous of
                                    COk val r p u -> COk (ValueTop val) r p u
                                    CErr msg et ep u -> CErr msg et ep u
       in case res of
            CErr _ _ _ False -> cTopDeclarationChoices rhsDirect env tokens previous
            _ -> res

cBacktickFixityOp :: ParseEnv -> [Token] -> [Token] -> CResult String
cBacktickFixityOp env tokens previous =
  case tokens of
    tOpen : r1 ->
      if eqString (tokenText tOpen) "`"
        then case cChoice cLowerIdent cUpperIdent env r1 tokens of
          CErr msg et ep _ -> CErr msg et ep True
          COk name r2 p2 _ ->
            case r2 of
              tClose : r3 ->
                if eqString (tokenText tClose) "`"
                  then COk name r3 r2 True
                  else CErr ("unexpected " ++ (tokenText tClose ++ "; expected `")) r2 p2 True
              [] -> CErr "unexpected end of input; expected `" r2 p2 True
        else CErr ("unexpected " ++ (tokenText tOpen ++ "; expected `")) tokens previous False
    [] -> CErr "unexpected end of input; expected `" tokens previous False

fixityOperator :: Parser String
fixityOperator =
  do
    syntax <- pSourceSyntax
    if isMlfHaskellSyntax syntax
      then pChoice mlfOperatorName (pChoice (pToken ":") (directToParser cBacktickFixityOp))
      else pChoice mlfOperatorName (pToken ":")

fixityDeclaration :: Parser FixityDecl
fixityDeclaration =
  do
    assoc <-
      pChoices
        [pThen (pToken "infixl") (pPure InfixLeft), pThen (pToken "infixr") (pPure InfixRight), pThen (pToken "infix") (pPure InfixNone)]
    neg <- pOptional (pTry (pThen (pToken "-") naturalLiteral))
    when (isJust neg) (pFail "fixity precedence must be between 0 and 9")
    prec <-
      pOption
        9
        ( do
            n <- naturalLiteral
            if (n >= 0 && n <= 9)
              then pPure n
              else pFail "fixity precedence must be between 0 and 9"
        )
    ops <- pSepBy1 fixityOperator (pToken ",")
    pLook (pChoice (pToken ";") (pToken "}"))
    pPure (FixityDecl (assoc prec) ops)

typeSynonymDeclaration :: Parser TypeSynonymDecl
typeSynonymDeclaration =
  do
    pToken "type"
    name <- declarationIdentifier
    parameters <- pMany parameter
    let paramNames = map fst parameters
    unless
      (length paramNames == Set.size (Set.fromList compareString paramNames))
      (pFail ("duplicate type synonym parameter in " ++ name))
    pToken "="
    rhs <- typ
    pPure (TypeSynonymDecl name parameters rhs)

validateFixityGroup :: String -> Set String -> [FixityDecl] -> Either String ()
validateFixityGroup context declared fixities =
  let checkOp seen op =
        if Set.member compareString op seen
          then Left ("duplicate fixity declaration for " ++ op)
          else
            if not (Set.member compareString op declared)
              then Left (context ++ op)
              else Right (Set.insert compareString op seen)
      checkDecl seen (FixityDecl _ ops) = foldM checkOp seen ops
   in mapEither (\_ -> ()) (foldM checkDecl Set.empty fixities)

cAnnotationSymbol :: ParseEnv -> [Token] -> [Token] -> CResult String
cAnnotationSymbol env tokens previous =
  case tokens of
    t : rest ->
      let s = tokenText t
       in if eqString s "::"
            then COk s rest tokens True
            else case peSyntax env of
              MetadataSyntax ->
                if eqString s ":"
                  then COk s rest tokens True
                  else CErr ("unexpected " ++ (s ++ "; expected :")) tokens previous False
              _ -> CErr ("unexpected " ++ (s ++ "; expected ::")) tokens previous False
    [] ->
      case peSyntax env of
        MetadataSyntax -> CErr "unexpected end of input; expected :" tokens previous False
        _ -> CErr "unexpected end of input; expected ::" tokens previous False

cSignatureDeclaration :: ParseEnv -> [Token] -> [Token] -> CResult Value
cSignatureDeclaration env tokens previous =
  case cSepByToken1 cBindingName "," env tokens previous of
    CErr msg et ep _ -> CErr msg et ep False
    COk names r1 p1 _ ->
      case cAnnotationSymbol env r1 p1 of
        CErr msg et ep _ -> CErr msg et ep False
        COk _ r2 p2 _ ->
          -- After a binding name and ::, keep the signature error. A file
          -- cannot recover this diagnostic by retrying an expression.
          let commit = isHaskellSurfaceSyntax (peSyntax env)
           in case cAnnotation env r2 p2 of
                CErr msg et ep _ -> CErr msg et ep commit
                COk ty r3 p3 _ ->
                  case r3 of
                    tEnd : _ ->
                      let s = tokenText tEnd
                       in if eqString s ";" || eqString s "}"
                            then
                              COk
                                (case names of [name] -> Signature name ty; _ -> Signatures names ty)
                                r3
                                p3
                                True
                            else CErr ("unexpected " ++ (s ++ "; expected }")) r3 p3 commit
                    [] -> CErr "unexpected end of input; expected }" r3 p3 commit

cValueDeclarationWith :: (ParseEnv -> [Token] -> [Token] -> CResult SExpr) -> ParseEnv -> [Token] -> [Token] -> CResult Value
cValueDeclarationWith rhsDirect env tokens previous =
  let canBeSig =
        case tokens of
          t1 : rest1 ->
            if eqString (tokenText t1) "("
              then True
              else case rest1 of
                t2 : _ ->
                  let s2 = tokenText t2
                   in eqString s2 "::"
                        || eqString s2 ","
                        || (case peSyntax env of MetadataSyntax -> eqString s2 ":"; _ -> False)
                [] -> True
          [] -> True
   in if canBeSig
        then cChoice cSignatureDeclaration (cEquationWith rhsDirect) env tokens previous
        else case cEquationWith rhsDirect env tokens previous of
          CErr _ _ _ False -> cChoice cSignatureDeclaration (cEquationWith rhsDirect) env tokens previous
          result -> result

valueDeclaration :: Parser Value
valueDeclaration = directToParser (cValueDeclarationWith cEquationExpression)

cEquationWith :: (ParseEnv -> [Token] -> [Token] -> CResult SExpr) -> ParseEnv -> [Token] -> [Token] -> CResult Value
cEquationWith rhsDirect env tokens previous =
  case cBindingHead env tokens previous of
    CErr msg et ep u -> CErr msg et ep u
    COk (name, args, ty) r1 p1 u1 ->
      case cEquationRhs rhsDirect env r1 p1 of
        COk body r2 p2 u2 -> COk (Equation name args ty body) r2 p2 (u1 || u2)
        CErr msg et ep u2 -> CErr msg et ep (u1 || u2)

cEquationRhs :: (ParseEnv -> [Token] -> [Token] -> CResult SExpr) -> ParseEnv -> [Token] -> [Token] -> CResult SExpr
cEquationRhs rhsDirect env tokens previous =
  let afterBody body r1 p1 u1 = cEquationWhere env body r1 p1 u1
   in case tokens of
        t : rest ->
          if eqString (tokenText t) "="
            then case rhsDirect env rest tokens of
              COk body r1 p1 _ -> afterBody body r1 p1 True
              CErr msg et ep _ -> CErr msg et ep True
            else case parserToDirect (mlfGuardedBranches "=") env tokens previous of
              COk body r1 p1 u1 -> afterBody body r1 p1 u1
              CErr msg et ep u1 -> CErr msg et ep u1
        [] -> CErr "unexpected end of input; expected |" tokens previous False

cEquationWhere :: ParseEnv -> SExpr -> [Token] -> [Token] -> Bool -> CResult SExpr
cEquationWhere env body tokens previous used =
  case tokens of
    t : rest ->
      if eqString (tokenText t) "where"
        then case cLocalBlock env rest tokens of
          CErr msg et ep _ -> CErr msg et ep True
          COk locals r2 p2 _ ->
            case bindBlock locals body of
              Left err -> CErr err r2 p2 True
              Right bound -> COk bound r2 p2 True
        else COk body tokens previous used
    [] -> COk body tokens previous used

cInfixBindingOp :: ParseEnv -> [Token] -> [Token] -> CResult String
cInfixBindingOp env tokens previous =
  case tokens of
    tOpen : r1 ->
      if isMlfHaskellSyntax (peSyntax env) && eqString (tokenText tOpen) "`"
        then case cLowerIdent env r1 tokens of
          CErr msg et ep _ -> CErr msg et ep False
          COk name r2 p2 _ ->
            case r2 of
              tClose : r3 ->
                if eqString (tokenText tClose) "`"
                  then COk name r3 r2 True
                  else CErr ("unexpected " ++ (tokenText tClose ++ "; expected `")) r2 p2 True
              [] -> CErr "unexpected end of input; expected `" r2 p2 True
        else cOperatorName env tokens previous
    [] -> cOperatorName env tokens previous

data ParenHeadResult
  = ParenPattern SPattern
  | ParenOpPattern String
  | ParenFunLhs String [SPattern]

revAppend :: forall a. [a] -> [a] -> [a]
revAppend xs acc =
  case xs of
    [] -> acc
    x : rest ->
      let next = x : acc
       in seq next (revAppend rest next)

parenthesizePattern :: SPattern -> SPattern
parenthesizePattern pat =
  case pat of
    SInfixPatternChain _ (_ : _) -> SInfixPatternChain pat []
    _ -> pat

startsWithCanonicalParenCtor :: [Token] -> Bool
startsWithCanonicalParenCtor tokens =
  case tokens of
    t1 : t2 : _ ->
      eqString (tokenText t1) "(" && (eqString (tokenText t2) ":" || eqString (tokenText t2) ",")
    _ -> False

cParenHead :: ParseEnv -> [Token] -> [Token] -> CResult ParenHeadResult
cParenHead env tokens previous =
  let parseTupleRest acc e ts ps =
        case ts of
          t : r1 ->
            let s = tokenText t
             in if eqString s ","
                  then case cPattern e r1 ts of
                    CErr msg et ep _ -> CErr msg et ep False
                    COk nextPat r2 p2 _ ->
                      let acc' = nextPat : acc
                       in seq acc' (parseTupleRest acc' e r2 p2)
                  else
                    if eqString s ")"
                      then case sourceTupleValueEither (SConstructorPattern "()" []) constructorPattern (reverse acc) of
                        Left err -> CErr err ts ps False
                        Right val -> COk (ParenPattern val) r1 ts True
                      else CErr ("unexpected " ++ (s ++ "; expected )")) ts ps False
          [] -> CErr "unexpected end of input; expected )" ts ps False
      finishFromPat allowVarAnn pat e ts ps =
        case ts of
          t : r1 ->
            let s = tokenText t
             in if eqString s ")"
                  then COk (ParenPattern (parenthesizePattern pat)) r1 ts True
                  else
                    if eqString s ","
                      then parseTupleRest [pat] e ts ps
                      else
                        if allowVarAnn && eqString s "::"
                          then case pat of
                            SDefaultPattern (Just v) ->
                              case cMlfAnnotatedPatternTail v e r1 ts of
                                CErr msg et ep _ -> CErr msg et ep False
                                COk annPat rClose _ _ ->
                                  case rClose of
                                    _ : r3 -> COk (ParenPattern annPat) r3 rClose True
                                    [] -> CErr "unexpected end of input; expected )" rClose ts False
                            _ -> CErr ("unexpected " ++ (s ++ "; expected )")) ts ps False
                          else case cInfixBindingOp e ts ps of
                            CErr msg et ep _ -> CErr msg et ep False
                            COk op rOp pOp _ ->
                              case cInfixHeadPattern e rOp pOp of
                                CErr msg et ep _ -> CErr msg et ep False
                                COk rightPat rRight pRight _ ->
                                  case rRight of
                                    tClose : r3 ->
                                      if eqString (tokenText tClose) ")"
                                        then COk (ParenFunLhs op [rightPat, pat]) r3 rRight True
                                        else CErr ("unexpected " ++ (tokenText tClose ++ "; expected )")) rRight pRight False
                                    [] -> CErr "unexpected end of input; expected )" rRight pRight False
          [] -> CErr "unexpected end of input; expected )" ts ps False
      continueFromAtom atomPat e ts ps =
        case cInfixHeadPatternTail atomPat e ts ps True of
          CErr msg et ep _ -> CErr msg et ep False
          COk pat rTail pTail _ -> finishFromPat False pat e rTail pTail
      continueFromOp op e ts ps =
        case ts of
          t : r1 ->
            let s = tokenText t
             in if eqString s "::"
                  then case cMlfAnnotatedPatternTail op e r1 ts of
                    CErr msg et ep _ -> CErr msg et ep False
                    COk annPat rClose _ _ ->
                      case rClose of
                        _ : r3 -> COk (ParenPattern annPat) r3 rClose True
                        [] -> CErr "unexpected end of input; expected )" rClose ts False
                  else
                    if eqString s "@"
                      then case cPatternAtom e r1 ts of
                        CErr msg et ep _ -> CErr msg et ep False
                        COk inner r2 p2 _ -> continueFromAtom (SAsPattern op inner) e r2 p2
                      else continueFromAtom (SDefaultPattern (Just op)) e ts ps
          [] -> continueFromAtom (SDefaultPattern (Just op)) e ts ps
      tryBareOp e ts ps =
        case cOperatorName e ts ps of
          CErr msg et ep _ -> CErr msg et ep False
          COk op r1 p1 _ ->
            case r1 of
              tClose : r2 ->
                if eqString (tokenText tClose) ")"
                  then COk (ParenOpPattern op) r2 r1 True
                  else CErr ("unexpected " ++ (tokenText tClose ++ "; expected )")) r1 p1 False
              [] -> CErr "unexpected end of input; expected )" r1 p1 False
   in case tokens of
        tOpen : r1 ->
          if eqString (tokenText tOpen) "("
            then case r1 of
              tNext : r2 ->
                let sNext = tokenText tNext
                 in if eqString sNext ")"
                      then COk (ParenPattern (SConstructorPattern "()" [])) r2 r1 True
                      else
                        if eqString sNext "("
                          then
                            if startsWithCanonicalParenCtor r1
                              then case cInfixHeadPattern env r1 tokens of
                                CErr msg et ep _ -> CErr msg et ep False
                                COk pat rPat pPat _ -> finishFromPat False pat env rPat pPat
                              else case cParenHead env r1 tokens of
                                CErr msg et ep _ -> CErr msg et ep False
                                COk (ParenFunLhs name revArgs) rInner pInner _ ->
                                  case cNonemptyPatternArgs env rInner pInner of
                                    CErr msg et ep _ -> CErr msg et ep False
                                    COk extra rExtra pExtra _ ->
                                      case rExtra of
                                        tClose : r3 ->
                                          if eqString (tokenText tClose) ")"
                                            then
                                              let nextArgs = revAppend extra revArgs
                                               in seq nextArgs (COk (ParenFunLhs name nextArgs) r3 rExtra True)
                                            else CErr ("unexpected " ++ (tokenText tClose ++ "; expected )")) rExtra pExtra False
                                        [] -> CErr "unexpected end of input; expected )" rExtra pExtra False
                                COk (ParenOpPattern op) rInner pInner _ -> continueFromOp op env rInner pInner
                                COk (ParenPattern innerPat) rInner pInner _ -> continueFromAtom innerPat env rInner pInner
                          else case tryBareOp env r1 tokens of
                            ok@(COk _ _ _ _) -> ok
                            CErr _ _ _ _ ->
                              case cInfixHeadPattern env r1 tokens of
                                CErr msg et ep _ -> CErr msg et ep False
                                COk pat rPat pPat _ -> finishFromPat True pat env rPat pPat
              [] -> CErr "unexpected end of input; expected )" r1 tokens False
            else CErr ("unexpected " ++ (tokenText tOpen ++ "; expected (")) tokens previous False
        [] -> CErr "unexpected end of input; expected (" tokens previous False

cBindingHead :: ParseEnv -> [Token] -> [Token] -> CResult (String, [SPattern], Maybe SAnnotation)
cBindingHead env tokens previous =
  let checkEqOrGuard name args rEnd pEnd =
        case rEnd of
          tNext : _ ->
            let s = tokenText tNext
             in if eqString s "=" || eqString s "|"
                  then COk (name, args, Nothing) rEnd pEnd True
                  else CErr ("unexpected " ++ (s ++ "; expected |")) rEnd pEnd False
          [] -> CErr "unexpected end of input; expected |" rEnd pEnd False
      prefixHead e ts ps =
        case cBindingName e ts ps of
          CErr msg et ep _ -> CErr msg et ep False
          COk name r1 p1 _ ->
            case cPatternArgs e r1 p1 of
              CErr msg et ep _ -> CErr msg et ep False
              COk args r2 p2 _ -> checkEqOrGuard name args r2 p2
      finishInfixFromLeft leftPat e ts ps =
        case cInfixBindingOp e ts ps of
          CErr msg et ep _ -> CErr msg et ep False
          COk name r2 p2 _ ->
            case cInfixHeadPattern e r2 p2 of
              CErr msg et ep _ -> CErr msg et ep False
              COk rightPat r3 p3 _ -> checkEqOrGuard name [leftPat, rightPat] r3 p3
      infixOrParenHead e ts ps =
        if isMlfHaskellSyntax (peSyntax e)
          then case ts of
            t : _ ->
              if eqString (tokenText t) "(" && not (startsWithCanonicalParenCtor ts)
                then case cParenHead e ts ps of
                  CErr msg et ep _ -> CErr msg et ep False
                  COk (ParenFunLhs name revArgs) r1 p1 _ ->
                    case cNonemptyPatternArgs e r1 p1 of
                      CErr msg et ep _ -> CErr msg et ep False
                      COk extra r2 p2 _ ->
                        let allArgs = reverse (revAppend extra revArgs)
                         in seq allArgs (checkEqOrGuard name allArgs r2 p2)
                  COk (ParenOpPattern op) r1 p1 _ ->
                    let afterAtom atom rA pA =
                          case cInfixHeadPatternTail atom e rA pA True of
                            CErr msg et ep _ -> CErr msg et ep False
                            COk leftPat rTail pTail _ -> finishInfixFromLeft leftPat e rTail pTail
                     in case r1 of
                          tAt : r2 ->
                            if eqString (tokenText tAt) "@"
                              then case cPatternAtom e r2 r1 of
                                CErr msg et ep _ -> CErr msg et ep False
                                COk inner r3 p3 _ -> afterAtom (SAsPattern op inner) r3 p3
                              else afterAtom (SDefaultPattern (Just op)) r1 p1
                          [] -> afterAtom (SDefaultPattern (Just op)) r1 p1
                  COk (ParenPattern leftAtom) r1 p1 _ ->
                    case cInfixHeadPatternTail leftAtom e r1 p1 True of
                      CErr msg et ep _ -> CErr msg et ep False
                      COk leftPat rTail pTail _ -> finishInfixFromLeft leftPat e rTail pTail
                else case cInfixHeadPattern e ts ps of
                  CErr msg et ep _ -> CErr msg et ep False
                  COk leftPat r1 p1 _ -> finishInfixFromLeft leftPat e r1 p1
            [] -> CErr "expected a binding head" ts ps False
          else CErr "expected a binding head" ts ps False
   in case cChoice prefixHead infixOrParenHead env tokens previous of
        CErr msg et ep u -> CErr msg et ep u
        COk result@(_, args, _) rEnd pEnd u ->
          let names = concatMap Surface.patternVariables args
           in if length names == Set.size (Set.fromList compareString names)
                then COk result rEnd pEnd u
                else CErr "duplicate function parameter" rEnd pEnd u

-- Keep the adjacent-signature API for metadata and existing callers.
groupValues :: [Value] -> Either String [(String, Maybe SAnnotation, SExpr)]
groupValues = groupValuesWith False

groupValuesWith :: Bool -> [Value] -> Either String [(String, Maybe SAnnotation, SExpr)]
groupValuesWith separated declarations =
  if separated
    then groupMlfValues declarations
    else do
      values <- collectValues Nothing declarations
      _ <- checkDistinctValues values
      Right values

-- A non-value declaration ends an equation run, but does not end the
-- scope of signatures. Metadata historically omits such declarations.
groupValuesFor :: SourceSyntax -> [Maybe Value] -> Either String [(String, Maybe SAnnotation, SExpr)]
groupValuesFor syntax slots =
  case syntax of
    MetadataSyntax -> groupValues (catMaybes slots)
    _ -> groupValueSlots slots

checkDistinctValues :: [(String, Maybe SAnnotation, SExpr)] -> Either String (Set String)
checkDistinctValues values =
  let names = map (\(n, _, _) -> n) values
      defined = Set.fromList compareString names
   in if length names == Set.size defined
        then Right defined
        else Left "function equations must be contiguous; duplicate value declaration"

signatureEntries :: Value -> [(String, SAnnotation)]
signatureEntries value =
  case value of
    Signature n ty -> [(n, ty)]
    Signatures ns ty -> map (\n -> (n, ty)) ns
    Equation _ _ _ _ -> []

insertSignature :: Map String SAnnotation -> (String, SAnnotation) -> Either String (Map String SAnnotation)
insertSignature table (n, ty) =
  if M.member compareString n table
    then Left ("duplicate signature for " ++ n)
    else Right (M.insert compareString n ty table)

groupMlfValues :: [Value] -> Either String [(String, Maybe SAnnotation, SExpr)]
groupMlfValues declarations = groupValueSlots (map Just declarations)

groupValueSlots :: [Maybe Value] -> Either String [(String, Maybe SAnnotation, SExpr)]
groupValueSlots slots =
  do
    let entries = concatMap (maybe [] signatureEntries) slots
    signatures <- foldM insertSignature M.empty entries
    values <- collectSignedValueSlots signatures slots
    defined <- checkDistinctValues values
    mapM_
      ( \(n, _) ->
          unless
            (Set.member compareString n defined)
            (Left ("unexpected end of declarations; signature without a definition: " ++ n))
      )
      entries
    Right values

groupEquationRows ::
  String ->
  [SPattern] ->
  Maybe SAnnotation ->
  SExpr ->
  [Value] ->
  Either String ((String, Maybe SAnnotation, SExpr), [Value])
groupEquationRows = groupEquationRowsBy Just

groupEquationRowsBy ::
  forall a.
  (a -> Maybe Value) ->
  String ->
  [SPattern] ->
  Maybe SAnnotation ->
  SExpr ->
  [a] ->
  Either String ((String, Maybe SAnnotation, SExpr), [a])
groupEquationRowsBy project name args resultType body rest =
  let sameName slot = case project slot of
        Just (Equation n _ _ _) -> eqString n name
        _ -> False
   in case span sameName rest of
        (following, remaining) ->
          let more = mapMaybe project following
              rows =
                (args, body)
                  : map
                    ( \v ->
                        case v of
                          Equation _ ps _ rhs -> (ps, rhs)
                          _ -> ([], body)
                    )
                    more
           in if any
                ( \v ->
                    case v of
                      Equation _ _ (Just _) _ -> True
                      _ -> False
                )
                more
                then Left ("duplicate signature for " ++ name)
                else
                  if (not (null more) && null args)
                    then Left "multiple equations require function parameters"
                    else
                      if any (\(ps, _) -> (length ps /= length args)) rows
                        then Left "function equations have different arities"
                        else Right ((name, resultType, Surface.function rows), remaining)

collectMlfValues ::
  Map String SAnnotation ->
  [Value] ->
  Either String [(String, Maybe SAnnotation, SExpr)]
collectMlfValues signatures values = collectSignedValueSlots signatures (map Just values)

collectSignedValueSlots ::
  Map String SAnnotation ->
  [Maybe Value] ->
  Either String [(String, Maybe SAnnotation, SExpr)]
collectSignedValueSlots signatures slots =
  let loop acc remaining =
        case remaining of
          [] -> Right (reverse acc)
          Just (Equation name args inline body) : rest ->
            do
              resultType <-
                case M.lookup compareString name signatures of
                  Nothing -> Right inline
                  Just signedType ->
                    case inline of
                      Just _ -> Left ("duplicate signature for " ++ name)
                      Nothing -> Right (Just signedType)
              (entry, more) <- groupEquationRowsBy id name args resultType body rest
              let acc' = entry : acc
              seq acc' (loop acc' more)
          _ : rest -> loop acc rest
   in loop [] slots

collectValues ::
  Maybe (String, SAnnotation) ->
  [Value] ->
  Either String [(String, Maybe SAnnotation, SExpr)]
collectValues signature values =
  case values of
    [] ->
      case signature of
        Nothing -> Right []
        Just (n, _) ->
          Left ("unexpected end of declarations; signature without a definition: " ++ n)
    Signature n ty : rest ->
      case signature of
        Just _ -> Left ("duplicate signature for " ++ n)
        Nothing -> collectValues (Just (n, ty)) rest
    Signatures _ _ : _ -> Left "multi-name signatures are outside shared-haskell-v1"
    Equation name args inline body : rest ->
      do
        resultType <-
          case signature of
            Nothing -> Right inline
            Just (signedName, signedType) ->
              if not (eqString signedName name)
                then Left ("expected a definition of " ++ signedName)
                else case inline of
                  Just _ -> Left ("duplicate signature for " ++ name)
                  Nothing -> Right (Just signedType)
        (entry, remaining) <- groupEquationRows name args resultType body rest
        mapEither (entry :) (collectValues Nothing remaining)

cLocalBlock :: ParseEnv -> [Token] -> [Token] -> CResult LocalBlock
cLocalBlock env tokens previous =
  case cBraces (cSepEndByToken1 cLocalDeclaration ";") env tokens previous of
    CErr msg et ep u -> CErr msg et ep u
    COk declarations rEnd pEnd u ->
      let syntax = peSyntax env
          fixities = mapMaybe (\d -> case d of LocalFixity f -> Just f; _ -> Nothing) declarations
          nonFixity = filter (\d -> case d of LocalFixity _ -> False; _ -> True) declarations
          isPattern d = case d of LocalPattern _ _ -> True; _ -> False
          slot d = case d of LocalValue v -> Just v; _ -> Nothing
          boundNames =
            Set.fromList
              compareString
              ( concatMap
                  ( \d -> case d of
                      LocalValue (Equation n _ _ _) -> [n]
                      LocalPattern p _ -> Surface.patternVariables p
                      _ -> []
                  )
                  nonFixity
              )
          afterFixity =
            if not (any isPattern declarations)
              then case groupValuesFor syntax (map slot declarations) of
                Left err -> CErr err rEnd pEnd u
                Right grouped -> COk (NamedBlock fixities grouped) rEnd pEnd u
              else
                if isHaskellSurfaceSyntax syntax
                  then COk (PatternBlock fixities declarations) rEnd pEnd u
                  else case validateSharedLocalSignatures
                    ( Set.fromList
                        compareString
                        (concatMap (\d -> case d of LocalPattern p _ -> Surface.patternVariables p; _ -> []) nonFixity)
                    )
                    Nothing
                    nonFixity of
                    Left err -> CErr err rEnd pEnd u
                    Right () -> COk (PatternBlock fixities nonFixity) rEnd pEnd u
       in if null fixities
            then afterFixity
            else case validateFixityGroup "fixity declaration for undeclared local operator: " boundNames fixities of
              Left err -> CErr err rEnd pEnd u
              Right () -> afterFixity

validateSharedLocalSignatures :: Set String -> Maybe String -> [LocalDecl] -> Either String ()
validateSharedLocalSignatures patternBound pending declarations =
  case declarations of
    [] ->
      case pending of
        Nothing -> Right ()
        Just name -> Left ("unexpected end of declarations; signature without a definition: " ++ name)
    LocalValue (Signature name _) : rest ->
      case pending of
        Just signed ->
          Left (if eqString signed name then "duplicate signature for " ++ name else "expected a definition of " ++ signed)
        Nothing ->
          validateSharedLocalSignatures
            patternBound
            (if Set.member compareString name patternBound then Nothing else Just name)
            rest
    LocalValue (Signatures _ _) : _ ->
      Left "multi-name signatures are outside shared-haskell-v1"
    LocalValue (Equation name _ _ _) : rest ->
      case pending of
        Nothing -> validateSharedLocalSignatures patternBound Nothing rest
        Just signed ->
          if eqString signed name
            then validateSharedLocalSignatures patternBound Nothing rest
            else Left ("expected a definition of " ++ signed)
    LocalPattern _ _ : rest ->
      case pending of
        Nothing -> validateSharedLocalSignatures patternBound Nothing rest
        Just signed -> Left ("expected a definition of " ++ signed)
    LocalFixity _ : rest ->
      validateSharedLocalSignatures patternBound pending rest

cLocalDeclaration :: ParseEnv -> [Token] -> [Token] -> CResult LocalDecl
cLocalDeclaration env tokens previous =
  let parsePatternDecl e ts ps =
        case cPattern e ts ps of
          CErr msg et ep u -> CErr msg et ep u
          COk pat r1 p1 u1 ->
            case r1 of
              tEq : r2 ->
                if eqString (tokenText tEq) "="
                  then case cExpr e r2 r1 of
                    CErr msg et ep _ -> CErr msg et ep True
                    COk rhs r3 p3 _ ->
                      case cEquationWhere e rhs r3 p3 True of
                        COk bound r4 p4 u4 -> COk (LocalPattern pat bound) r4 p4 u4
                        CErr msg et ep u4 -> CErr msg et ep u4
                  else CErr ("unexpected " ++ (tokenText tEq ++ "; expected =")) r1 p1 u1
              [] -> CErr "unexpected end of input; expected =" r1 p1 u1
      parseVal e ts ps =
        case cValueDeclarationWith cEquationExpression e ts ps of
          COk v r p u -> COk (LocalValue v) r p u
          CErr msg et ep u -> CErr msg et ep u
      parseFix e ts ps =
        case parserToDirect fixityDeclaration e ts ps of
          COk f r p u -> COk (LocalFixity f) r p u
          CErr msg et ep u -> CErr msg et ep u
   in case tokens of
        t : _ ->
          let s = tokenText t
           in if eqString s "infixl" || eqString s "infixr" || eqString s "infix"
                then cChoice parseFix (cChoice parseVal parsePatternDecl) env tokens previous
                else cChoice parseVal parsePatternDecl env tokens previous
        [] -> cChoice parseFix (cChoice parseVal parsePatternDecl) env tokens previous

localNames declaration = case declaration of
  LocalValue (Signature n _) -> [n]
  LocalValue (Signatures ns _) -> ns
  LocalValue (Equation n ps _ rhs) -> n : append (concatMap Surface.patternVariables ps) (Desugar.allNames rhs)
  LocalPattern p rhs -> append (Surface.patternVariables p) (Desugar.allNames rhs)
  LocalFixity (FixityDecl _ ops) -> ops

blockNames block = case block of
  NamedBlock _ values -> concatMap (\(n, _, rhs) -> n : Desugar.allNames rhs) values
  PatternBlock _ declarations -> concatMap localNames declarations

wrapFixityScope :: [FixityDecl] -> SExpr -> SExpr
wrapFixityScope fixities expression =
  if null fixities then expression else SFixityScope fixities expression

bindBlock block body = case block of
  NamedBlock fixities values -> mapEither (wrapFixityScope fixities) (Surface.bindValues values body)
  PatternBlock fixities declarations ->
    mapEither
      (wrapFixityScope fixities)
      ( runFresh
          (append (blockNames block) (Desugar.allNames body))
          ( do
              -- Signatures of pattern variables belong to their projections. Keep
              -- ordinary adjacent equations and interleaved signatures intact when
              -- grouping the expanded rows.
              rows <- mapM expandLocal declarations
              -- Even a wildcard has an RHS witness. Only a fixity expands
              -- to no values, and it still separates adjacent equations.
              let slots (values, _) = case values of
                    [] -> [Nothing]
                    _ -> map Just values
              signed <- freshLift (groupValueSlots (concatMap slots rows))
              -- Instantiate even an unused matcher to check its type and dictionary
              -- obligations. Function arguments are lazy, so this never forces it.
              witness <- freshName "$patternWitness"
              let checked = foldr (\n b -> SApp (SLam witness Nothing b) (SVar n)) body (concatMap snd rows)
              freshLift (Surface.bindValues signed checked)
          )
      )

expandLocal declaration = case declaration of
  LocalFixity _ -> freshPure ([], [])
  LocalValue value -> freshPure ([value], [])
  -- Local pattern bindings are already irrefutable. A bare wildcard has
  -- no projections, so instantiate its shared RHS directly in the witness.
  LocalPattern (SLazyPattern inner) rhs -> expandLocal (LocalPattern inner rhs)
  LocalPattern (SDefaultPattern Nothing) rhs -> do
    source <- freshName "$patternRhs"
    freshPure ([Equation source [] Nothing rhs], [source])
  LocalPattern pattern rhs -> do
    let variables = Surface.patternVariables pattern
    unless
      (length variables == Set.size (Set.fromList compareString variables))
      (freshFail "duplicate pattern variable in local binding")
    source <- freshName "$patternRhs"
    match <- freshName "$patternMatch"
    let tree = Surface.buildLazyTree variables
        packed = Surface.packLazyTree (Surface.mapLazyTree Left tree)
        matched = SCase (SVar source) [SAlternative (SLazyPattern pattern) packed]
        define n e = Equation n [] Nothing e
    projections <-
      mapM
        ( \(name, path) -> do
            value <- Surface.projectLazyPath path (SVar match)
            freshPure (define name value)
        )
        (Surface.lazyTreePaths tree)
    freshPure (define source rhs : define match matched : projections, [match])

-- Declaration and instance-method signatures must not become expression coercions.
annotateMaybe :: SExpr -> Maybe SAnnotation -> SExpr
annotateMaybe expression ty =
  case ty of
    Nothing -> expression
    Just a -> SSignature expression a

cParameter :: ParseEnv -> [Token] -> [Token] -> CResult (String, Kind)
cParameter env tokens previous =
  case tokens of
    t : _ ->
      if eqString (tokenText t) "("
        then
          cParens
            ( \e ts ps ->
                case cTypeVariable e ts ps of
                  CErr msg et ep u -> CErr msg et ep u
                  COk n r1 p1 u1 ->
                    case cAnnotationSymbol e r1 p1 of
                      CErr msg et ep u2 -> CErr msg et ep (u1 || u2)
                      COk _ r2 p2 u2 ->
                        case cKindParser e r2 p2 of
                          COk k r3 p3 u3 -> COk (n, k) r3 p3 (u1 || u2 || u3)
                          CErr msg et ep u3 -> CErr msg et ep (u1 || u2 || u3)
            )
            env
            tokens
            previous
        else case cTypeVariable env tokens previous of
          COk n r p u -> COk (n, Star) r p u
          CErr msg et ep u -> CErr msg et ep u
    [] -> CErr "unexpected end of input; expected variable name" tokens previous False

parameter :: Parser (String, Kind)
parameter = directToParser cParameter

-- The shared and metadata grammars admit only star and arrows. Use
-- the same adjacency-aware qualified identifier cursor as cModuleName.
cKindAtom :: ParseEnv -> [Token] -> [Token] -> CResult Kind
cKindAtom = kindOnly cNamedKindAtom

kindOnly parser env tokens previous =
  case parser env tokens previous of
    COk (kind, _) rest prev used -> COk kind rest prev used
    CErr msg et ep used -> CErr msg et ep used

cNamedKindAtom :: ParseEnv -> [Token] -> [Token] -> CResult (Kind, [String])
cNamedKindAtom env tokens previous =
  case tokens of
    [] -> CErr "unexpected end of input; expected (" tokens previous False
    t : rest ->
      let s = tokenText t
          unexpected = CErr ("unexpected " ++ (s ++ "; expected (")) tokens previous False
       in if eqString s "*"
            then COk (Star, []) rest tokens True
            else
              if eqString s "("
                then cParens cNamedKind env tokens previous
                else
                  if isMlfHaskellSyntax (peSyntax env)
                    then case cIdentQualifiers env [] tokens previous False of
                      (prefixes, ts, prev, _) -> case cUpperIdent env ts prev of
                        COk leaf more endPrev _ ->
                          if eqString leaf "Type"
                            then COk (Star, [qualifiedName prefixes leaf]) more endPrev True
                            else unexpected
                        CErr _ _ _ _ -> unexpected
                    else unexpected

-- Kind is already the closed, checked representation. Retain source names
-- as private scope obligations in the existing frontend declaration stream.
-- The marker cannot be written by source and is never a local type.
kindCheckMarker :: String
kindCheckMarker = "$MLF.Kind"

-- Revisit binder heads only. A value annotation such as (x :: T) is not a
-- kind. Use the same cursors as the grammar, including class contexts,
-- bounded forall binders, qualified names and nested kind arrows.
namedKindChecks :: ParseEnv -> [Token] -> [TypeSynonymDecl]
namedKindChecks env input =
  let kindNames acc ts =
        case cNamedKind env ts ts of
          COk (_, refs) _ _ _ ->
            foldlStrict (\out raw -> TypeSynonymDecl kindCheckMarker [] (SCon raw []) : out) acc refs
          CErr _ _ _ _ -> acc
      binders acc ts =
        case cTypeBinder env ts ts of
          CErr _ _ _ _ -> acc
          COk _ rest _ _ ->
            let next = case ts of
                  open : _ : colon : more ->
                    if eqString (tokenText open) "(" && eqString (tokenText colon) "::"
                      then kindNames acc more
                      else acc
                  _ -> acc
             in seq next (binders next rest)
      scan acc ts =
        case ts of
          [] -> reverse acc
          t : rest ->
            let word = tokenText t
                afterName parser = case parserToDirect parser env rest ts of
                  COk _ params _ _ -> binders acc params
                  CErr _ _ _ _ -> acc
                next =
                  if eqString word "forall"
                    then binders acc rest
                    else
                      if elem eqString word ["type", "data", "newtype"]
                        then afterName declarationIdentifier
                        else
                          if eqString word "class"
                            then afterName (pThen (pOption [] context) upperIdentifier)
                            else acc
             in seq next (scan next rest)
   in if isMlfHaskellSyntax (peSyntax env) then scan [] input else []

cKindParser :: ParseEnv -> [Token] -> [Token] -> CResult Kind
cKindParser = kindOnly cNamedKind

cNamedKind :: ParseEnv -> [Token] -> [Token] -> CResult (Kind, [String])
cNamedKind env tokens previous =
  let loop frames refs current cur prev used =
        let end =
              let kind = foldlStrict (\right left -> KArrow left right) current frames
               in seq kind (COk (kind, concat (reverse refs)) cur prev used)
         in case cur of
              [] -> end
              t : rest ->
                if eqString (tokenText t) "->"
                  then case cNamedKindAtom env rest cur of
                    CErr msg et ep _ -> CErr msg et ep True
                    COk (next, names) r p _ -> loop (current : frames) (names : refs) next r p True
                  else end
   in case cNamedKindAtom env tokens previous of
        CErr msg et ep u -> CErr msg et ep u
        COk (first, names) r p u -> loop [] [names] first r p u

kindParser :: Parser Kind
kindParser = directToParser cKindParser

cQuantifiedParam :: ParseEnv -> [Token] -> [Token] -> CResult (String, Maybe Kind)
cQuantifiedParam env tokens previous =
  case tokens of
    t : _ ->
      if eqString (tokenText t) "("
        then
          cParens
            ( \e ts ps ->
                case cTypeVariable e ts ps of
                  CErr msg et ep u -> CErr msg et ep u
                  COk n r1 p1 u1 ->
                    case cAnnotationSymbol e r1 p1 of
                      CErr msg et ep u2 -> CErr msg et ep (u1 || u2)
                      COk _ r2 p2 u2 ->
                        case cKindParser e r2 p2 of
                          COk k r3 p3 u3 -> COk (n, Just k) r3 p3 (u1 || u2 || u3)
                          CErr msg et ep u3 -> CErr msg et ep (u1 || u2 || u3)
            )
            env
            tokens
            previous
        else case cTypeVariable env tokens previous of
          COk n r p u -> COk (n, Nothing) r p u
          CErr msg et ep u -> CErr msg et ep u
    [] -> CErr "unexpected end of input; expected variable name" tokens previous False

cAtomicPredicate :: ParseEnv -> [Token] -> [Token] -> CResult SPredicate
cAtomicPredicate env tokens previous =
  case cUpperReference env tokens previous of
    CErr msg et ep u -> CErr msg et ep u
    COk n r1 p1 u1 ->
      let argsRes =
            if eqString (referenceLeaf n) "HasCallStack" || eqString n "MLFHasCallStack"
              then cMany cTypeAtom env r1 p1
              else cSome cTypeAtom env r1 p1
       in case argsRes of
            COk args r2 p2 u2 -> COk (SPredicate n args) r2 p2 (u1 || u2)
            CErr msg et ep u2 -> CErr msg et ep (u1 || u2)

cQuantifiedPredicate :: ParseEnv -> [Token] -> [Token] -> CResult SPredicate
cQuantifiedPredicate env tokens previous =
  case tokens of
    t : rest ->
      if eqString (tokenText t) "forall"
        then case cSome cQuantifiedParam env rest tokens of
          CErr msg et ep _ ->
            case rest of
              tDot : _ ->
                if eqString (tokenText tDot) "."
                  then CErr "quantified constraint requires at least one type variable" rest tokens True
                  else CErr msg et ep True
              [] -> CErr msg et ep True
          COk vars r1 p1 _ ->
            case r1 of
              tDot : r2 ->
                if eqString (tokenText tDot) "."
                  then
                    let parseHead ctx cur curPrev =
                          case cPredicateWith (Just "nested quantified constraint in head is not supported") 0 env cur curPrev of
                            CErr msg et ep _ -> CErr msg et ep True
                            COk (SPredicate cls args) r3 p3 _ ->
                              case r3 of
                                tArr : _ ->
                                  if eqString (tokenText tArr) "=>"
                                    then CErr "nested implication in quantified constraint is not supported" r3 p3 True
                                    else COk (SQuantifiedPredicate vars ctx cls args) r3 p3 True
                                [] -> COk (SQuantifiedPredicate vars ctx cls args) r3 p3 True
                            COk (SQuantifiedPredicate _ _ _ _) r3 p3 _ ->
                              CErr "nested quantified constraint in head is not supported" r3 p3 True
                        -- A no-premise head is parsed only once. A leading
                        -- forall is already an invalid nested head.
                        hasPremises = case r2 of
                          first : _ -> not (eqString (tokenText first) "forall") && hasContextArrow r2
                          [] -> False
                        premise = cPredicateWith (Just "nested quantified constraints are not supported") 0
                     in if hasPremises
                          then case cContextWith premise env r2 r1 of
                            COk ctx r3 p3 _ -> parseHead ctx r3 p3
                            CErr msg et ep _ -> CErr msg et ep True
                          else parseHead [] r2 r1
                  else CErr ("unexpected " ++ (tokenText tDot ++ "; expected .")) r1 p1 True
              [] -> CErr "unexpected end of input; expected ." r1 p1 True
        else CErr ("unexpected " ++ (tokenText t ++ "; expected forall")) tokens previous False
    [] -> CErr "unexpected end of input; expected forall" tokens previous False

cPredicate :: ParseEnv -> [Token] -> [Token] -> CResult SPredicate
cPredicate = cPredicateWith Nothing 0

-- A quantified premise or head has an atomic grammar, even under
-- parentheses. Reject a nested forall before parsing its binders.
cPredicateWith :: Maybe String -> Int -> ParseEnv -> [Token] -> [Token] -> CResult SPredicate
cPredicateWith nestedError depth env tokens previous =
  let inside e ts ps = case ts of
        first : _ ->
          if not (eqString (tokenText first) "forall") && hasContextArrow ts
            then CErr "implication predicate without forall variables is not supported" ts ps True
            else cPredicateWith nestedError (depth + 1) e ts ps
        [] -> CErr "unexpected ); expected predicate" ts ps True
   in case tokens of
        t : _ ->
          let s = tokenText t
           in if eqString s "forall"
                then case nestedError of
                  Just message -> CErr message tokens previous True
                  Nothing -> cQuantifiedPredicate env tokens previous
                else
                  if eqString s "("
                    then
                      if depth >= 64
                        then CErr "predicate parentheses exceed nesting limit" tokens previous True
                        else cParens inside env tokens previous
                    else cAtomicPredicate env tokens previous
        [] -> cAtomicPredicate env tokens previous

predicate :: Parser SPredicate
predicate = directToParser cPredicate

cContext :: ParseEnv -> [Token] -> [Token] -> CResult [SPredicate]
cContext = cContextWith cPredicate

cContextWith ::
  (ParseEnv -> [Token] -> [Token] -> CResult SPredicate) ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult [SPredicate]
cContextWith readPredicate env tokens previous =
  let parenPreds e ts ps =
        case ts of
          tOpen : _ ->
            if eqString (tokenText tOpen) "("
              then
                let checkInner e1 t1 p1 =
                      case t1 of
                        tFirst : _ ->
                          if not (eqString (tokenText tFirst) "forall") && hasContextArrow t1
                            then CErr "implication predicate without forall variables is not supported" t1 p1 True
                            else case cSepByToken1 readPredicate "," e1 t1 p1 of
                              CErr msg et ep u -> CErr msg et ep u
                              COk items r1 p1' u1 ->
                                case r1 of
                                  tNext : _ ->
                                    if eqString (tokenText tNext) "=>"
                                      then CErr "implication predicate without forall variables is not supported" r1 p1' True
                                      else COk items r1 p1' u1
                                  [] -> COk items r1 p1' u1
                        [] -> CErr "unexpected ); expected predicate" t1 p1 False
                 in cParens checkInner e ts ps
              else CErr ("unexpected " ++ (tokenText tOpen ++ "; expected (")) ts ps False
          [] -> CErr "unexpected end of input; expected (" ts ps False
      singlePred e ts ps =
        case cAtomicPredicate e ts ps of
          COk p r p1 u -> COk [p] r p1 u
          CErr msg et ep u -> CErr msg et ep u
      predsRes =
        case tokens of
          t : _ ->
            if eqString (tokenText t) "("
              then parenPreds env tokens previous
              else singlePred env tokens previous
          [] -> singlePred env tokens previous
   in case predsRes of
        -- A same-level => commits the context regardless of which inner
        -- parser failed. Without it a parenthesized type can still be
        -- an ordinary argument, including a rank-N one.
        CErr msg et ep committed -> CErr msg et ep (committed && hasContextArrow tokens)
        COk ps r1 p1 _ ->
          case r1 of
            tArr : r2 ->
              if eqString (tokenText tArr) "=>"
                then COk ps r2 r1 True
                else CErr ("unexpected " ++ (tokenText tArr ++ "; expected =>")) r1 p1 False
            [] -> CErr "unexpected end of input; expected =>" r1 p1 False

context :: Parser [SPredicate]
context = directToParser cContext

classMethodGroup :: Parser [(String, SType)]
classMethodGroup =
  do
    names <- pSepBy1 bindingName (pToken ",")
    annotationSymbol
    t <- typ
    if length names == Set.size (Set.fromList compareString names)
      then pPure (map (\n -> (n, t)) names)
      else pFail "duplicate class method signature"

checkContiguousClassDefaults :: Set String -> Maybe String -> [ClassBodyItem] -> Either String ()
checkContiguousClassDefaults seen active list =
  case list of
    [] -> Right ()
    ClassDefaultItem (Equation m _ _ _) : rest ->
      if eqMaybe eqString active (Just m)
        then checkContiguousClassDefaults seen active rest
        else
          if Set.member compareString m seen
            then Left ("duplicate or non-contiguous default method equations for " ++ m)
            else checkContiguousClassDefaults (Set.insert compareString m seen) (Just m) rest
    _ : rest -> checkContiguousClassDefaults seen Nothing rest

classDependencies :: [(String, Kind)] -> Parser [([Int], [Int])]
classDependencies params = do
  let positions = mapIndexed (\i p -> (fst p, i)) params
      variable = do
        v <- typeVariable
        case lookup eqString v positions of
          Just i -> pPure i
          Nothing -> pFail ("unknown class parameter in functional dependency: " ++ v)
      side xs = Set.toList (Set.fromList compareInt xs)
      dependency = do
        left <- pMany variable
        pToken "->"
        right <- pMany variable
        when (null right) (pFail "empty right-hand side of functional dependency")
        pPure (side left, side right)
  pToken "|"
  deps <- pSepBy1 dependency (pToken ",")
  pPure (Set.toList (Set.fromList (comparePair (compareList compareInt) (compareList compareInt)) deps))

classDeclaration :: Parser (SClassDecl, [FixityDecl], [(String, String, SExpr)])
classDeclaration = pMap (\(decl, fs, defs, _) -> (decl, fs, defs)) classDeclarationWithDependencies

declarationBody :: forall a. Parser [a] -> Parser [a]
declarationBody body =
  let withWhere = pThen (pToken "where") body
   in sourceOrMetadata (pOption [] withWhere) withWhere

classDeclarationWithDependencies :: Parser (SClassDecl, [FixityDecl], [(String, String, SExpr)], [([Int], [Int])])
classDeclarationWithDependencies =
  do
    syntax <- pSourceSyntax
    pToken "class"
    supers <- pOption [] context
    name <- upperIdentifier
    params <- pSome parameter
    fds <- if isMlfHaskellSyntax syntax then pOption [] (classDependencies params) else pPure []
    let classBody =
          pBraces
            ( pSepEndBy
                ( pChoices
                    [pMap ClassFixityItem fixityDeclaration, pTry (pMap ClassSigItem classMethodGroup), pMap ClassDefaultItem valueDeclaration]
                )
                (pToken ";")
            )
    items <- declarationBody classBody
    let methods = concat (concatMap (\item -> case item of ClassSigItem ms -> [ms]; _ -> []) items)
        fixities = concatMap (\item -> case item of ClassFixityItem f -> [f]; _ -> []) items
        defaultValues = concatMap (\item -> case item of ClassDefaultItem v -> [v]; _ -> []) items
        methodSet = Set.fromList compareString (map fst methods)
    when
      (not (null fixities))
      ( pEither
          ( validateFixityGroup
              ("fixity declaration in class " ++ (name ++ " for undeclared method: "))
              methodSet
              fixities
          )
      )
    defaults <-
      if null defaultValues
        then pPure []
        else do
          when
            ( any
                ( \v ->
                    case v of
                      Signature _ _ -> True
                      Signatures _ _ -> True
                      _ -> False
                )
                defaultValues
            )
            (pFail ("malformed signature in class " ++ name))
          pEither (checkContiguousClassDefaults Set.empty Nothing items)
          grouped <- pEither (groupMlfValues defaultValues)
          pEither
            ( mapM
                ( \(m, _, e) ->
                    if Set.member compareString m methodSet
                      then Right (name, m, e)
                      else Left ("default method in class " ++ (name ++ (" for undeclared method: " ++ m)))
                )
                grouped
            )
    pPure (SClassDecl name params supers methods, fixities, defaults, fds)

instanceDeclaration :: Parser SInstanceDecl
instanceDeclaration =
  do
    syntax <- pSourceSyntax
    let metadata = case syntax of
          MetadataSyntax -> True
          _ -> False
    via <-
      pOptional
        ( do
            pToken "deriving"
            unless (metadata || isMlfHaskellSyntax syntax) (pFail "standalone deriving is outside shared-haskell-v1")
            pChoice (pToken "via") (pFail "standalone deriving requires via")
            directToParser cTypeApp
        )
    pToken "instance"
    vars <- pOption [] (pThen (pToken "forall") (pBefore (pSome parameter) (pToken ".")))
    givens <- pOption [] context
    name <- upperReference
    headType <- pSome typeAtom
    let instanceBody =
          pBraces
            ( pSepEndBy
                ( pChoice
                    ( do
                        pSatisfy (\word -> elem eqString word ["infix", "infixl", "infixr"]) "fixity declaration"
                        pFail "fixity declarations are not allowed in instance declarations"
                    )
                    valueDeclaration
                )
                (pToken ";")
            )
    declarations <-
      case (metadata, via) of
        (True, Just _) -> pThen (pToken "where") instanceBody
        (False, Just _) -> do
          state <- pState
          when (eqString (tokenText (stateToken state)) "where") (pFail "deriving via instance cannot have a where clause")
          pPure []
        (_, Nothing) -> declarationBody instanceBody
    pBySyntax
      ( if any
          ( \declaration ->
              case declaration of
                Signature _ _ -> True
                Signatures _ _ -> True
                _ -> False
          )
          declarations
          then pFail "instance signatures are outside shared-haskell-v1"
          else pPure ()
      )
      (pPure ())
    methods <- pEither (instanceMethods (isHaskellSurfaceSyntax syntax) declarations)
    pPure (SInstanceDecl vars (maybe givens (\ty -> Surface.viaOrigin ty : givens) via) name headType methods)

instanceMethods :: Bool -> [Value] -> Either String [(String, SExpr)]
instanceMethods separated declarations =
  if all
    ( \v ->
        case v of
          Equation _ [] _ _ -> True
          _ -> False
    )
    declarations
    then
      Right
        ( map
            ( \v ->
                case v of
                  Equation n _ a e -> (n, annotateMaybe e a)
                  _ -> ("", SVar "")
            )
            declarations
        )
    else case groupValuesWith separated declarations of
      Left e -> Left e
      Right values -> Right (map (\(n, a, e) -> (n, annotateMaybe e a)) values)

-- A complete equation made of first-order syntax can be read from its
-- token spine in one pass. Delimiters remain for the enclosing grammar.
-- Retrying at the equation boundary limits a near miss to one extra scan.
cEquationExpression :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cEquationExpression = cEquationExpressionWith False

equationExpression = directToParser cEquationExpression

-- The general constructor alternatives compare token offsets while
-- choosing a diagnostic. Only source scanned by the module reader has
-- fully defined token positions. Manual token streams retain that demand.
cEquationExpressionWith :: Bool -> ParseEnv -> [Token] -> [Token] -> CResult SExpr
cEquationExpressionWith scanned env tokens previous =
  case env of
    ParseEnv file _ syntax _ owner packageName ->
      if not (isHaskellSurfaceSyntax syntax)
        then cExpr env tokens previous
        else
          let words = sharedReservedSet
              appendAtom prior atomNode = case prior of Nothing -> atomNode; Just f -> SApp f atomNode
              -- Several nested applications can end at consecutive closing tokens.
              -- Collapse these frames directly, retaining the first following token.
              close known groups body lastSlot remaining = case groups of
                [] -> Nothing
                parent : outer ->
                  let next = appendAtom parent body
                   in seq
                        next
                        ( case remaining of
                            Token name _ _ _ _ : more ->
                              if eqString name ")"
                                then close known outer next remaining more
                                else scan known outer (Just next) lastSlot remaining
                            [] -> finishAt outer (Just next) lastSlot []
                        )
              scan known groups current endpoint remaining = case remaining of
                [] -> finishAt groups current endpoint remaining
                Token name sl sc el ec : more ->
                  let size = stringLength name
                      code = if size > 0 then stringCodeAt name 0 else (-1)
                      put names atomNode = let next = appendAtom current atomNode in seq next (scan names groups (Just next) remaining more)
                   in if size == 1 && code == 40
                        then scan known (current : groups) Nothing remaining more
                        else
                          if size == 1 && code == 41
                            then case current of
                              Just body -> close known groups body remaining more
                              Nothing -> Nothing
                            else
                              if size == 1 && (code == 59 || code == 125)
                                then finishAt groups current endpoint remaining
                                else
                                  if (code >= 97 && code <= 122) || (scanned && code >= 65 && code <= 90)
                                    then
                                      let lower = code >= 97
                                          -- Variables retain each occurrence's call site. Constructors
                                          -- have no call-site wrapper in the shared expression grammar.
                                          reference names leaf =
                                            put
                                              names
                                              ( if lower
                                                  then SCallSite name (SourceSpan packageName owner file sl sc el ec) leaf
                                                  else leaf
                                              )
                                       in case M.lookup compareString name known of
                                            Just leaf -> reference known leaf
                                            Nothing ->
                                              if sharedIdentifier name && not (Set.member compareString name words)
                                                then
                                                  let leaf = if lower then SVar name else SConstructor (sharedSourceName name)
                                                      next = if M.size known < 64 then M.insert compareString name leaf known else known
                                                   in reference next leaf
                                                else Nothing
                                    else
                                      if isDigit code
                                        then case naturalValue name of
                                          Right number -> put known (SIntLit number)
                                          Left _ -> Nothing
                                        else Nothing
              finishAt groups current endpoint remaining = case (groups, current) of
                ([], Just body) -> Just (COk body remaining endpoint True)
                _ -> Nothing
           in case scan M.empty [] Nothing previous tokens of
                Just result -> result
                Nothing -> cExpr env tokens previous

equationExpressionWith scanned = directToParser (cEquationExpressionWith scanned)

cFinishExprTail :: ParseEnv -> [Token] -> SExpr -> [Token] -> [Token] -> Bool -> CResult SExpr
cFinishExprTail env startTokens first tokens previous used =
  case cFinishSurfaceInfix env first tokens previous used of
    err@(CErr _ _ _ _) -> err
    COk e rest endPrev used1 ->
      case rest of
        Token t _ _ _ _ : _ ->
          if eqString t "::" || (case peSyntax env of MetadataSyntax -> eqString t ":"; _ -> False)
            then cExprAnnotation env startTokens e rest endPrev used1
            else COk e rest endPrev used1
        [] -> COk e rest endPrev used1

cExpr :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cExpr env tokens previous =
  case cSurfaceInfix env tokens previous of
    err@(CErr _ _ _ _) -> err
    COk e rest endPrev used ->
      case rest of
        Token t _ _ _ _ : _ ->
          if eqString t "::" || (case peSyntax env of MetadataSyntax -> eqString t ":"; _ -> False)
            then cExprAnnotation env tokens e rest endPrev used
            else COk e rest endPrev used
        [] -> COk e rest endPrev used

cExprAnnotation :: ParseEnv -> [Token] -> SExpr -> [Token] -> [Token] -> Bool -> CResult SExpr
cExprAnnotation env startTokens e tokens previous used =
  case tokens of
    t : rest ->
      let s = tokenText t
          isSym = eqString s "::" || (case peSyntax env of MetadataSyntax -> eqString s ":"; _ -> False)
       in if isSym
            then case cSpanStartingAt startTokens cAnnotation env rest tokens of
              CErr msg et ep _ -> CErr msg et ep True
              COk (location, a) r2 p2 _ ->
                let expression = SAnn e a
                    res =
                      case peSyntax env of
                        MetadataSyntax -> expression
                        _ ->
                          if annotationHasManagedStack a
                            then SCallSite "an expression type signature" location expression
                            else expression
                 in COk res r2 p2 True
            else COk e tokens previous used
    [] -> COk e tokens previous used

expr :: Parser SExpr
expr = directToParser cExpr

annotationHasManagedStack :: SAnnotation -> Bool
annotationHasManagedStack (SAnnotation _ ty) = typeHasManagedStack ty

predicateHasManagedStack :: SPredicate -> Bool
predicateHasManagedStack pred = case pred of
  SPredicate name _ -> eqString (referenceLeaf name) "HasCallStack" || eqString name "MLFHasCallStack"
  SQuantifiedPredicate _ ctx name _ ->
    eqString (referenceLeaf name) "HasCallStack"
      || eqString name "MLFHasCallStack"
      || any predicateHasManagedStack ctx

typeHasManagedStack :: SType -> Bool
typeHasManagedStack ty = case ty of
  SForall _ _ _ body -> typeHasManagedStack body
  SQualified predicates body ->
    any predicateHasManagedStack predicates || typeHasManagedStack body
  _ -> False

annotationSymbol :: Parser String
annotationSymbol = directToParser cAnnotationSymbol

freePredicateNames :: [String] -> SPredicate -> [String]
freePredicateNames bound pred = freeTypeNames bound (SQualified [pred] SBottom)

freeTypeNames :: [String] -> SType -> [String]
freeTypeNames bound = Kinding.collectFreeSTypeNames False (Set.fromList compareString bound)

-- Matches Constraint.leadingVariables: only consecutive leading flexible
-- unconstrained quantifiers (SBottom / SBottomKind) introduce RHS skolems.
-- Hidden compiler-synthesized quantifiers ($implicit$...) never expose a
-- source-visible scope.
isExplicitRhsBinder :: Flag -> String -> SType -> Bool
isExplicitRhsBinder flag name lower =
  let visible = not (textStartsAt name 0 implicitTypeVarPrefix)
   in case (flag, lower) of
        (Flexible, SBottom) -> visible
        (Flexible, SBottomKind _) -> visible
        _ -> False

explicitBoundVars :: Set String -> SType -> Set String
explicitBoundVars bound ty =
  case ty of
    SForall flag name lower body ->
      if isExplicitRhsBinder flag name lower
        then
          let next = Set.insert compareString name bound
           in seq next (explicitBoundVars next body)
        else bound
    _ -> bound

-- Only a qualified expression annotation is checked like a signed binding.
-- Its explicit leading variables scope over the annotated expression.
qualifiedAnnBoundVars :: Set String -> SAnnotation -> Set String
qualifiedAnnBoundVars scope ann =
  case ann of
    SAnnotation [] ty ->
      let peel cur =
            case cur of
              SForall _ _ _ body -> peel body
              SQualified (_ : _) _ -> explicitBoundVars scope ty
              _ -> scope
       in peel ty
    _ -> scope

freeTypeVarsInOrder :: Set String -> SType -> [String]
freeTypeVarsInOrder = Kinding.freeSTypeNamesInOrderFrom

implicitTypeVarPrefix :: String
implicitTypeVarPrefix = "$implicit$"

implicitTypeVarName :: String -> String
implicitTypeVarName name = implicitTypeVarPrefix ++ name

-- A quantified predicate has its own renaming while its premises and head
-- are visited. Resume the surrounding list with the original renaming.
data RenamePredTail
  = RTBody SType
  | RTContext [(String, Maybe Kind)] String [SType] [SPredicate] [SPredicate] (Map String String) RenamePredTail

data RenameTypeFrame
  = RTArrowLeft SType (Map String String)
  | RTArrowRight SType
  | RTAppLeft SType (Map String String)
  | RTAppRight SType
  | RTConArg String [SType] [SType] (Map String String)
  | RTForallBound Flag String SType (Map String String)
  | RTForallBody Flag String SType
  | RTPredArg [SPredicate] ([SType] -> SPredicate) [SType] [SType] [SPredicate] RenamePredTail (Map String String) (Map String String)
  | RTQualBody [SPredicate]

renameFreeTypeVars :: Map String String -> SType -> SType
renameFreeTypeVars initRenames root =
  if M.null initRenames
    then root
    else
      let stepCon frames renames con revArgs remaining =
            case remaining of
              [] -> up frames (SCon con (reverse revArgs))
              arg : more -> down renames (RTConArg con revArgs more renames : frames) arg
          stepPredArgs frames inner outer revPreds build revArgs remainingArgs morePreds target =
            case remainingArgs of
              [] -> stepPreds frames outer (build (reverse revArgs) : revPreds) morePreds target
              arg : more ->
                down inner (RTPredArg revPreds build revArgs more morePreds target inner outer : frames) arg
          stepPreds frames renames revPreds remainingPreds target =
            case remainingPreds of
              [] -> case target of
                RTBody body -> down renames (RTQualBody (reverse revPreds) : frames) body
                RTContext vars cls args prev more outer next ->
                  stepPredArgs frames renames outer prev (SQuantifiedPredicate vars (reverse revPreds) cls) [] args more next
              SPredicate predName args : more ->
                stepPredArgs frames renames renames revPreds (SPredicate predName) [] args more target
              SQuantifiedPredicate vars ctx cls args : more ->
                let inner = foldlStrict (\env (v, _) -> M.delete compareString v env) renames vars
                    next = RTContext vars cls args revPreds more renames target
                 in seq inner (stepPreds frames inner [] ctx next)
          down renames frames ty =
            if M.null renames
              then up frames ty
              else case ty of
                STVar name ->
                  case M.lookup compareString name renames of
                    Just renamed -> up frames (STVar renamed)
                    Nothing -> up frames ty
                SArrow a b -> down renames (RTArrowLeft b renames : frames) a
                STypeApp f a -> down renames (RTAppLeft a renames : frames) f
                SCon con args -> stepCon frames renames con [] args
                SForall flag name lower body ->
                  down renames (RTForallBound flag name body renames : frames) lower
                SQualified preds body -> stepPreds frames renames [] preds (RTBody body)
                _ -> up frames ty
          up frames val =
            case frames of
              [] -> val
              frame : rest ->
                case frame of
                  RTArrowLeft b renames -> down renames (RTArrowRight val : rest) b
                  RTArrowRight a -> up rest (SArrow a val)
                  RTAppLeft a renames -> down renames (RTAppRight val : rest) a
                  RTAppRight f -> up rest (STypeApp f val)
                  RTConArg con revArgs more renames ->
                    stepCon rest renames con (val : revArgs) more
                  RTForallBound flag name body renames ->
                    let innerRenames = M.delete compareString name renames
                     in seq innerRenames (down innerRenames (RTForallBody flag name val : rest) body)
                  RTForallBody flag name lower -> up rest (SForall flag name lower val)
                  RTPredArg revPreds build revArgs more morePreds target inner outer ->
                    stepPredArgs rest inner outer revPreds build (val : revArgs) more morePreds target
                  RTQualBody preds -> up rest (SQualified preds val)
       in down initRenames [] root

quantifyMlfAnnotation :: Set String -> SAnnotation -> (SAnnotation, Set String)
quantifyMlfAnnotation outerBound ann =
  case ann of
    SAnnotation [] ty ->
      case ty of
        SForall _ _ _ _ ->
          let inner = explicitBoundVars outerBound ty
           in seq inner (ann, inner)
        _ ->
          case freeTypeVarsInOrder outerBound ty of
            [] -> (ann, outerBound)
            freeVars ->
              let pairs = map (\name -> (name, implicitTypeVarName name)) freeVars
                  renames = M.fromList compareString pairs
                  renamedBody = renameFreeTypeVars renames ty
                  wrapped =
                    foldlStrict
                      (\rest (_, hidden) -> SForall Flexible hidden SBottom rest)
                      renamedBody
                      (reverse pairs)
               in seq wrapped (SAnnotation [] wrapped, outerBound)
    _ -> (ann, outerBound)

annotationNeedsImplicitQuantification :: SAnnotation -> Bool
annotationNeedsImplicitQuantification ann =
  case ann of
    SAnnotation [] (SForall _ _ _ _) -> False
    SAnnotation [] ty -> not (null (freeTypeVarsInOrder Set.empty ty))
    _ -> False

exprNeedsImplicitQuantification :: SExpr -> Bool
exprNeedsImplicitQuantification root =
  let pushExprs extract items rest =
        foldlStrict (\acc item -> extract item : acc) rest items
      modeNeeds mode =
        case mode of
          CheckRecursive ann -> annotationNeedsImplicitQuantification ann
          InferRecursive -> False
      stmtNeeds stmt =
        case stmt of
          SDoLet _ (Just ann) _ -> annotationNeedsImplicitQuantification ann
          SDoLetRec defs -> any (\(_, mode, _) -> modeNeeds mode) defs
          _ -> False
      pushStmtExprs stmts rest =
        foldlStrict
          ( \acc stmt ->
              case stmt of
                SDoBind _ e -> e : acc
                SDoThen e -> e : acc
                SDoLet _ _ e -> e : acc
                SDoLetRec defs -> pushExprs (\(_, _, e) -> e) defs acc
          )
          rest
          stmts
      go work =
        case work of
          [] -> False
          expr : rest ->
            case expr of
              SSignature body ann ->
                if annotationNeedsImplicitQuantification ann then True else go (body : rest)
              SLetRec defs body ->
                if any (\(_, mode, _) -> modeNeeds mode) defs
                  then True
                  else go (pushExprs (\(_, _, e) -> e) defs (body : rest))
              SLocalRec defs body ->
                if any (\(_, mode, _) -> modeNeeds mode) defs
                  then True
                  else go (pushExprs (\(_, _, e) -> e) defs (body : rest))
              SDo stmts body ->
                if any stmtNeeds stmts
                  then True
                  else go (pushStmtExprs stmts (body : rest))
              SApp a b -> go (a : b : rest)
              SLet _ a b -> go (a : b : rest)
              SLocalLet _ a b -> go (a : b : rest)
              SLam _ _ b -> go (b : rest)
              SLocalLambda _ _ b -> go (b : rest)
              SAnn b _ -> go (b : rest)
              SChecked _ b -> go (b : rest)
              SCase scrut alts ->
                go (scrut : pushExprs (\(SAlternative _ b) -> b) alts rest)
              SEquations rows ->
                go (pushExprs snd rows rest)
              SSharedBind _ a b c d -> go (a : b : c : d : rest)
              SInfixChain a items -> go (a : pushExprs snd items rest)
              SLeftSection a _ -> go (a : rest)
              SRightSection _ a -> go (a : rest)
              SUnaryNeg a -> go (a : rest)
              SRecordConstruct _ fields -> go (pushExprs snd fields rest)
              SRecordUpdate a fields -> go (a : pushExprs snd fields rest)
              SGuard c b f -> go (c : b : f : rest)
              SBindDictionaries _ b -> go (b : rest)
              SGivenScope _ b -> go (b : rest)
              SDeclScope _ b -> go (b : rest)
              SSourceDefinition b -> go (b : rest)
              SCallSite _ _ b -> go (b : rest)
              SFixityScope _ b -> go (b : rest)
              _ -> go rest
   in go [root]

data QuantifyDoKind
  = QFDoBind SPattern
  | QFDoThen
  | QFDoLet String (Maybe SAnnotation)

data QuantifyFrame
  = QFLetRhs String SExpr (Set String)
  | QFLetBody String SExpr
  | QFLocalLetRhs Binder SExpr (Set String)
  | QFLocalLetBody Binder SExpr
  | QFDeclScope [V.Index Declaration]
  | QFSourceDef
  | QFCallSite String SourceSpan
  | QFSig SAnnotation
  | QFChecked SType
  | QFAppLeft SExpr (Set String)
  | QFAppRight SExpr
  | QFLam String (Maybe SAnnotation)
  | QFLocalLam Binder (Maybe SAnnotation)
  | QFAnn SAnnotation
  | QFLetRecRhs [(String, RecursiveMode, SExpr)] String RecursiveMode [(String, RecursiveMode, SExpr)] SExpr (Set String)
  | QFLetRecBody [(String, RecursiveMode, SExpr)]
  | QFLocalRecRhs [(Binder, RecursiveMode, SExpr)] Binder RecursiveMode [(Binder, RecursiveMode, SExpr)] SExpr (Set String)
  | QFLocalRecBody [(Binder, RecursiveMode, SExpr)]
  | QFCaseSubj [SAlternative] (Set String)
  | QFCaseAlt SExpr [SAlternative] SPattern [SAlternative] (Set String)
  | QFEqRow [([SPattern], SExpr)] [SPattern] [([SPattern], SExpr)] (Set String)
  | QFDoStmt [SStatement] QuantifyDoKind [SStatement] SExpr (Set String)
  | QFDoLetRec [SStatement] [(String, RecursiveMode, SExpr)] String RecursiveMode [(String, RecursiveMode, SExpr)] [SStatement] SExpr (Set String)
  | QFDoBody [SStatement]
  | QFSharedBind1 SPattern SExpr SExpr SExpr (Set String)
  | QFSharedBind2 SPattern SExpr SExpr SExpr (Set String)
  | QFSharedBind3 SPattern SExpr SExpr SExpr (Set String)
  | QFSharedBind4 SPattern SExpr SExpr SExpr
  | QFInfixFirst [(SInfixItem, SExpr)] (Set String)
  | QFInfixItem SExpr [(SInfixItem, SExpr)] SInfixItem [(SInfixItem, SExpr)] (Set String)
  | QFLeftSec SInfixItem
  | QFRightSec SInfixItem
  | QFUnaryNeg
  | QFRecConField String [(String, SExpr)] String [(String, SExpr)] (Set String)
  | QFRecUpdBase [(String, SExpr)] (Set String)
  | QFRecUpdField SExpr [(String, SExpr)] String [(String, SExpr)] (Set String)
  | QFGuardCond SExpr SExpr (Set String)
  | QFGuardBody SExpr SExpr (Set String)
  | QFGuardFall SExpr SExpr
  | QFBindDicts [String]
  | QFGivenScope [String]
  | QFFixityScope [FixityDecl]

quantifyMlfExpr :: Set String -> SExpr -> SExpr
quantifyMlfExpr outerScope root =
  if not (exprNeedsImplicitQuantification root)
    then root
    else
      let stepLetRec frames scope revDefs remaining body =
            case remaining of
              [] -> down scope (QFLetRecBody (reverse revDefs) : frames) body
              (n, mode, rhs) : more ->
                case mode of
                  InferRecursive ->
                    down scope (QFLetRecRhs revDefs n InferRecursive more body scope : frames) rhs
                  CheckRecursive ann ->
                    case quantifyMlfAnnotation scope ann of
                      (ann', innerScope) ->
                        down innerScope (QFLetRecRhs revDefs n (CheckRecursive ann') more body scope : frames) rhs
          stepLocalRec frames scope revDefs remaining body =
            case remaining of
              [] -> down scope (QFLocalRecBody (reverse revDefs) : frames) body
              (b, mode, rhs) : more ->
                case mode of
                  InferRecursive ->
                    down scope (QFLocalRecRhs revDefs b InferRecursive more body scope : frames) rhs
                  CheckRecursive ann ->
                    case quantifyMlfAnnotation scope ann of
                      (ann', innerScope) ->
                        down innerScope (QFLocalRecRhs revDefs b (CheckRecursive ann') more body scope : frames) rhs
          stepDoLetRec frames scope revStmts revDefs remaining moreStmts body =
            case remaining of
              [] -> stepDo frames scope (SDoLetRec (reverse revDefs) : revStmts) moreStmts body
              (n, mode, rhs) : moreDefs ->
                case mode of
                  InferRecursive ->
                    down scope (QFDoLetRec revStmts revDefs n InferRecursive moreDefs moreStmts body scope : frames) rhs
                  CheckRecursive ann ->
                    case quantifyMlfAnnotation scope ann of
                      (ann', innerScope) ->
                        down innerScope (QFDoLetRec revStmts revDefs n (CheckRecursive ann') moreDefs moreStmts body scope : frames) rhs
          stepDo frames scope revStmts remaining body =
            case remaining of
              [] -> down scope (QFDoBody (reverse revStmts) : frames) body
              stmt : more ->
                case stmt of
                  SDoBind p e ->
                    down scope (QFDoStmt revStmts (QFDoBind p) more body scope : frames) e
                  SDoThen e ->
                    down scope (QFDoStmt revStmts QFDoThen more body scope : frames) e
                  SDoLet n Nothing e ->
                    down scope (QFDoStmt revStmts (QFDoLet n Nothing) more body scope : frames) e
                  SDoLet n (Just ann) e ->
                    case quantifyMlfAnnotation scope ann of
                      (ann', innerScope) ->
                        down innerScope (QFDoStmt revStmts (QFDoLet n (Just ann')) more body scope : frames) e
                  SDoLetRec defs -> stepDoLetRec frames scope revStmts [] defs more body
          stepCase frames scope scrut revAlts remaining =
            case remaining of
              [] -> up frames (SCase scrut (reverse revAlts))
              SAlternative p rhs : more ->
                down scope (QFCaseAlt scrut revAlts p more scope : frames) rhs
          stepEq frames scope revRows remaining =
            case remaining of
              [] -> up frames (SEquations (reverse revRows))
              (ps, rhs) : more ->
                down scope (QFEqRow revRows ps more scope : frames) rhs
          stepInfix frames scope first revItems remaining =
            case remaining of
              [] -> up frames (SInfixChain first (reverse revItems))
              (item, rhs) : more ->
                down scope (QFInfixItem first revItems item more scope : frames) rhs
          stepRecCon frames scope con revFields remaining =
            case remaining of
              [] -> up frames (SRecordConstruct con (reverse revFields))
              (fn, rhs) : more ->
                down scope (QFRecConField con revFields fn more scope : frames) rhs
          stepRecUpd frames scope base revFields remaining =
            case remaining of
              [] -> up frames (SRecordUpdate base (reverse revFields))
              (fn, rhs) : more ->
                down scope (QFRecUpdField base revFields fn more scope : frames) rhs
          down scope frames expr =
            case expr of
              SLet n a b -> down scope (QFLetRhs n b scope : frames) a
              SLocalLet b a body -> down scope (QFLocalLetRhs b body scope : frames) a
              SDeclScope ids b -> down scope (QFDeclScope ids : frames) b
              SSourceDefinition b -> down scope (QFSourceDef : frames) b
              SCallSite n sp b -> down scope (QFCallSite n sp : frames) b
              SSignature body ann ->
                case quantifyMlfAnnotation scope ann of
                  (ann', innerScope) -> down innerScope (QFSig ann' : frames) body
              SChecked ty body ->
                let innerScope = explicitBoundVars scope ty
                 in seq innerScope (down innerScope (QFChecked ty : frames) body)
              SLetRec defs body -> stepLetRec frames scope [] defs body
              SLocalRec defs body -> stepLocalRec frames scope [] defs body
              SApp a b -> down scope (QFAppLeft b scope : frames) a
              SLam n ann b -> down scope (QFLam n ann : frames) b
              SLocalLambda b ann body -> down scope (QFLocalLam b ann : frames) body
              SAnn b ann ->
                let innerScope = qualifiedAnnBoundVars scope ann
                 in seq innerScope (down innerScope (QFAnn ann : frames) b)
              SCase scrut alts -> down scope (QFCaseSubj alts scope : frames) scrut
              SEquations rows -> stepEq frames scope [] rows
              SDo stmts body -> stepDo frames scope [] stmts body
              SSharedBind p a b c d -> down scope (QFSharedBind1 p b c d scope : frames) a
              SInfixChain first items -> down scope (QFInfixFirst items scope : frames) first
              SLeftSection a item -> down scope (QFLeftSec item : frames) a
              SRightSection item a -> down scope (QFRightSec item : frames) a
              SUnaryNeg a -> down scope (QFUnaryNeg : frames) a
              SRecordConstruct con fields -> stepRecCon frames scope con [] fields
              SRecordUpdate base fields -> down scope (QFRecUpdBase fields scope : frames) base
              SGuard c b f -> down scope (QFGuardCond b f scope : frames) c
              SBindDictionaries ns b -> down scope (QFBindDicts ns : frames) b
              SGivenScope ns b -> down scope (QFGivenScope ns : frames) b
              SFixityScope fs b -> down scope (QFFixityScope fs : frames) b
              _ -> up frames expr
          up frames val =
            case frames of
              [] -> val
              frame : rest ->
                case frame of
                  QFLetRhs n b scope -> down scope (QFLetBody n val : rest) b
                  QFLetBody n a -> up rest (SLet n a val)
                  QFLocalLetRhs b body scope -> down scope (QFLocalLetBody b val : rest) body
                  QFLocalLetBody b a -> up rest (SLocalLet b a val)
                  QFDeclScope ids -> up rest (SDeclScope ids val)
                  QFSourceDef -> up rest (SSourceDefinition val)
                  QFCallSite n sp -> up rest (SCallSite n sp val)
                  QFSig ann -> up rest (SSignature val ann)
                  QFChecked ty -> up rest (SChecked ty val)
                  QFAppLeft b scope -> down scope (QFAppRight val : rest) b
                  QFAppRight a -> up rest (SApp a val)
                  QFLam n ann -> up rest (SLam n ann val)
                  QFLocalLam b ann -> up rest (SLocalLambda b ann val)
                  QFAnn ann -> up rest (SAnn val ann)
                  QFLetRecRhs revDefs n mode more body scope ->
                    stepLetRec rest scope ((n, mode, val) : revDefs) more body
                  QFLetRecBody defs -> up rest (SLetRec defs val)
                  QFLocalRecRhs revDefs b mode more body scope ->
                    stepLocalRec rest scope ((b, mode, val) : revDefs) more body
                  QFLocalRecBody defs -> up rest (SLocalRec defs val)
                  QFCaseSubj alts scope -> stepCase rest scope val [] alts
                  QFCaseAlt scrut revAlts p more scope ->
                    stepCase rest scope scrut (SAlternative p val : revAlts) more
                  QFEqRow revRows ps more scope ->
                    stepEq rest scope ((ps, val) : revRows) more
                  QFDoStmt revStmts kind more body scope ->
                    let stmt =
                          case kind of
                            QFDoBind p -> SDoBind p val
                            QFDoThen -> SDoThen val
                            QFDoLet n ann -> SDoLet n ann val
                     in stepDo rest scope (stmt : revStmts) more body
                  QFDoLetRec revStmts revDefs n mode moreDefs moreStmts body scope ->
                    stepDoLetRec rest scope revStmts ((n, mode, val) : revDefs) moreDefs moreStmts body
                  QFDoBody stmts -> up rest (SDo stmts val)
                  QFSharedBind1 p b c d scope -> down scope (QFSharedBind2 p val c d scope : rest) b
                  QFSharedBind2 p a c d scope -> down scope (QFSharedBind3 p a val d scope : rest) c
                  QFSharedBind3 p a b d scope -> down scope (QFSharedBind4 p a b val : rest) d
                  QFSharedBind4 p a b c -> up rest (SSharedBind p a b c val)
                  QFInfixFirst items scope -> stepInfix rest scope val [] items
                  QFInfixItem first revItems item more scope ->
                    stepInfix rest scope first ((item, val) : revItems) more
                  QFLeftSec item -> up rest (SLeftSection val item)
                  QFRightSec item -> up rest (SRightSection item val)
                  QFUnaryNeg -> up rest (SUnaryNeg val)
                  QFRecConField con revFields fn more scope ->
                    stepRecCon rest scope con ((fn, val) : revFields) more
                  QFRecUpdBase fields scope -> stepRecUpd rest scope val [] fields
                  QFRecUpdField base revFields fn more scope ->
                    stepRecUpd rest scope base ((fn, val) : revFields) more
                  QFGuardCond b f scope -> down scope (QFGuardBody val f scope : rest) b
                  QFGuardBody c f scope -> down scope (QFGuardFall c val : rest) f
                  QFGuardFall c b -> up rest (SGuard c b val)
                  QFBindDicts ns -> up rest (SBindDictionaries ns val)
                  QFGivenScope ns -> up rest (SGivenScope ns val)
                  QFFixityScope fs -> up rest (SFixityScope fs val)
       in down outerScope [] root

quantifyMlfModule :: SourceModule -> SourceModule
quantifyMlfModule (SourceModule file name exports imports datatypes classes instances values body syntax frontendDecls) =
  let quantifyValue (vName, ann, rhs) =
        case ann of
          Nothing -> (vName, Nothing, quantifyMlfExpr Set.empty rhs)
          Just a ->
            case quantifyMlfAnnotation Set.empty a of
              (a', rhsScope) -> (vName, Just a', quantifyMlfExpr rhsScope rhs)
      quantifyInstance (SInstanceDecl vars givens cls headTypes methods) =
        let contextFree =
              freeTypeVarsInOrder Set.empty (SQualified givens SBottom)
            headFree = concatMap (freeTypeVarsInOrder Set.empty) headTypes
            instBound =
              foldlStrict
                (\acc v -> Set.insert compareString v acc)
                (Set.fromList compareString (map fst vars))
                (append contextFree headFree)
            methods' = map (\(mName, mBody) -> (mName, quantifyMlfExpr instBound mBody)) methods
         in SInstanceDecl vars givens cls headTypes methods'
   in SourceModule
        file
        name
        exports
        imports
        datatypes
        classes
        (map quantifyInstance instances)
        (map quantifyValue values)
        (case body of Nothing -> Nothing; Just exprVal -> Just (quantifyMlfExpr Set.empty exprVal))
        syntax
        frontendDecls

cOperandChoices :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cOperandChoices env tokens previous =
  cChoice
    cLetExpr
    (cChoice cLambdaExpr (cChoice cCaseExpr (cChoice cIfExpr cApp)))
    env
    tokens
    previous

-- The first four alternatives commit on their opening token. Keep
-- the ordered alternatives for non-consuming failures and their diagnostics.
cOperand :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cOperand env tokens previous =
  case tokens of
    [] -> cOperandChoices env tokens previous
    token : _ ->
      let res = case tokenText token of
            "let" -> cLetExpr env tokens previous
            "\\" -> cLambdaExpr env tokens previous
            "case" -> cCaseExpr env tokens previous
            "if" -> cIfExpr env tokens previous
            _ -> cApp env tokens previous
       in case res of
            CErr _ _ _ False -> cOperandChoices env tokens previous
            _ -> res

operand :: Parser SExpr
operand = directToParser cOperand

cApp :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cApp env tokens previous =
  case cSurfaceAtom env tokens previous of
    CErr message endTokens endPrev used -> CErr message endTokens endPrev used
    COk first next nextPrev used -> cAppArgs env first next nextPrev used

application :: Parser SExpr
application = directToParser cApp

-- These delimiters and reserved words cannot start an atom or an
-- infix reference in any of the three grammar profiles.
closesExpression text =
  eqString text ")"
    || eqString text ","
    || eqString text ";"
    || eqString text "]"
    || eqString text "}"
    || eqString text "then"
    || eqString text "else"
    || eqString text "of"
    || eqString text "in"
    || eqString text "where"

nextIsExplicitBrace :: SourceSyntax -> [Token] -> Bool
nextIsExplicitBrace syntax rem =
  isHaskellSurfaceSyntax syntax
    && case rem of
      tok : _ ->
        let t = tokenText tok
         in stringLength t == 1 && stringCodeAt t 0 == 123 && not (isVirtualToken tok)
      [] -> False

cAppArgs :: ParseEnv -> SExpr -> [Token] -> [Token] -> Bool -> CResult SExpr
cAppArgs env function tokens previous used =
  case tokens of
    [] -> COk function tokens previous used
    Token text sl sc el ec : more ->
      if closesExpression text
        then COk function tokens previous used
        else
          let len = stringLength text
              c0 = if len > 0 then stringCodeAt text 0 else (-1)
           in if len > 0 && (isOperator c0 || (isMlfHaskellSyntax (peSyntax env) && c0 == 96))
                then COk function tokens previous used
                else
                  let syntax = peSyntax env
                      fallback =
                        case cSurfaceAtom env tokens previous of
                          CErr message endTokens endPrev True -> CErr message endTokens endPrev True
                          CErr _ _ _ False -> COk function tokens previous used
                          COk argument next nextPrev moreUsed ->
                            let fn' = SApp function argument
                                used' = used || moreUsed
                             in seq fn' (seq used' (cAppArgs env fn' next nextPrev used'))
                   in if c0 >= 97 && c0 <= 122
                        then
                          if sharedIdentifier text
                            && not (Set.member compareString text (reservedSetFor syntax))
                            && not (nextIsExplicitBrace syntax more)
                            then case env of
                              ParseEnv file _ _ _ owner pkg ->
                                case syntax of
                                  MetadataSyntax ->
                                    let fn' = SApp function (SVar text)
                                     in seq fn' (cAppArgs env fn' more tokens True)
                                  _ ->
                                    let loc = SourceSpan pkg owner file sl sc el ec
                                        arg = SCallSite text loc (SVar text)
                                        fn' = SApp function arg
                                     in seq loc (seq arg (seq fn' (cAppArgs env fn' more tokens True)))
                            else fallback
                        else
                          if c0 >= 65 && c0 <= 90
                            then
                              if not (eqString text "True" || eqString text "False")
                                && sharedIdentifier text
                                && not (nextIsExplicitBrace syntax more)
                                && ( case more of
                                       [] -> True
                                       Token nextT _ _ _ _ : _ -> not (startsWithDot nextT)
                                   )
                                then
                                  let fn' = SApp function (SConstructor text)
                                   in seq fn' (cAppArgs env fn' more tokens True)
                                else fallback
                            else
                              if c0 >= 48 && c0 <= 57
                                then
                                  if not (isFloating text && not (len > 1 && (stringCodeAt text 1 == 120 || stringCodeAt text 1 == 88)))
                                    && not (nextIsExplicitBrace syntax more)
                                    then case naturalValue text of
                                      Right number ->
                                        let fn' = SApp function (SIntLit number)
                                         in seq fn' (cAppArgs env fn' more tokens True)
                                      Left _ -> fallback
                                    else fallback
                                else fallback

primitive2 :: Primitive -> SExpr -> SExpr -> SExpr
primitive2 primitive a b = SApp (SApp (SPrimitive primitive) a) b

conditional :: SExpr -> SExpr -> SExpr -> SExpr
conditional condition yes no = SApp (primitive2 PIfThenElse condition yes) no

notValue :: SExpr -> SExpr
notValue a = conditional a (SBoolLit False) (SBoolLit True)

negateValue :: SExpr -> SExpr
negateValue a =
  case a of
    SIntLit n -> SIntLit (0 - n)
    SDoubleLit n -> SDoubleLit (mulDouble (SharedSyntax.negateDouble 1.0) n)
    _ -> primitive2 PSubInt (SIntLit 0) a

cIfExpr :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cIfExpr env tokens previous =
  let unwind frames expr cur curPrev =
        case frames of
          [] -> seq expr (COk expr cur curPrev True)
          (elseStart, cond, yes) : restFrames ->
            case cFinishExprTail env elseStart expr cur curPrev True of
              CErr msg et ep _ -> CErr msg et ep True
              COk finished rNext pNext _ ->
                let wrapped = conditional cond yes finished
                 in seq wrapped (unwind restFrames wrapped rNext pNext)
      loop frames cur curPrev =
        case cur of
          t : rest ->
            if eqString (tokenText t) "if"
              then case cExpr env rest cur of
                CErr msg et ep _ -> CErr msg et ep True
                COk cond r1 p1 _ ->
                  case r1 of
                    tThen : r2 ->
                      if eqString (tokenText tThen) "then"
                        then case cExpr env r2 r1 of
                          CErr msg et ep _ -> CErr msg et ep True
                          COk yes r3 p3 _ ->
                            case r3 of
                              tElse : r4 ->
                                if eqString (tokenText tElse) "else"
                                  then
                                    let parseElseExpr =
                                          case cExpr env r4 r3 of
                                            CErr msg et ep _ -> CErr msg et ep True
                                            COk no r5 p5 _ ->
                                              let wrapped = conditional cond yes no
                                               in seq wrapped (unwind frames wrapped r5 p5)
                                     in case r4 of
                                          tNext : _ ->
                                            if eqString (tokenText tNext) "if"
                                              then
                                                let frames' = (r4, cond, yes) : frames
                                                 in seq frames' (loop frames' r4 r3)
                                              else parseElseExpr
                                          [] -> parseElseExpr
                                  else CErr ("unexpected " ++ (tokenText tElse ++ "; expected else")) r3 p3 True
                              [] -> CErr "unexpected end of input; expected else" r3 p3 True
                        else CErr ("unexpected " ++ (tokenText tThen ++ "; expected then")) r1 p1 True
                    [] -> CErr "unexpected end of input; expected then" r1 p1 True
              else CErr ("unexpected " ++ (tokenText t ++ "; expected if")) cur curPrev (not (null frames))
          [] -> CErr "unexpected end of input; expected if" cur curPrev (not (null frames))
   in loop [] tokens previous

ifExpr :: Parser SExpr
ifExpr = directToParser cIfExpr

data GuardQualifier
  = GuardPattern SPattern SExpr
  | GuardCondition SExpr

applyGuardQualifier :: GuardQualifier -> SExpr -> SExpr -> SExpr
applyGuardQualifier qualifier continuation fallback = case qualifier of
  GuardPattern pat source ->
    SGuard (SBoolLit True) (Surface.guardMatch source pat continuation) fallback
  GuardCondition cond -> SGuard cond continuation fallback

-- Match a full pattern only when followed by <-. Expressions without <-
-- (including C x == y, -1 == n, (x :: Bool), or records) backtrack to expr.
mlfGuardQualifier :: Parser GuardQualifier
mlfGuardQualifier =
  pChoice
    ( do
        pat <- pTry (pBefore patternP (pToken "<-"))
        source <- pExpecting "expression after <- in pattern guard" expr
        pPure (GuardPattern pat source)
    )
    (pMap GuardCondition expr)

-- Commas extend only the success path. The first qualifier owns the
-- next branch, outside all the bindings introduced by this branch.
mlfGuardBranch :: String -> Parser (SExpr -> SExpr)
mlfGuardBranch delimiter =
  do
    pToken "|"
    first <- pExpecting "guard qualifier after |" mlfGuardQualifier
    more <- pMany (pThen (pToken ",") (pExpecting "guard qualifier after comma" mlfGuardQualifier))
    pSatisfy (eqString delimiter) (delimiter ++ " after guard condition")
    body <- pExpecting ("expression after " ++ delimiter ++ " in guarded branch") expr
    let tailExpr = foldlStrict (\rest qualifier -> applyGuardQualifier qualifier rest SGuardFail) body (reverse more)
    seq tailExpr (pPure (\next -> applyGuardQualifier first tailExpr next))

mlfGuardedBranches :: String -> Parser SExpr
mlfGuardedBranches delimiter =
  pMap
    (\branches -> foldlStrict (\rest branch -> branch rest) SGuardFail (reverse branches))
    (pSome (mlfGuardBranch delimiter))

cLetExpr :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cLetExpr env tokens previous =
  let unwind blocks expr cur curPrev =
        case blocks of
          [] -> seq expr (COk expr cur curPrev True)
          (inStart, block) : restBlocks ->
            case cFinishExprTail env inStart expr cur curPrev True of
              CErr msg et ep _ -> CErr msg et ep True
              COk finished rNext pNext _ ->
                case bindBlock block finished of
                  Left err -> CErr err rNext pNext True
                  Right wrapped -> seq wrapped (unwind restBlocks wrapped rNext pNext)
      loop blocks cur curPrev =
        case cur of
          t : rest ->
            if eqString (tokenText t) "let"
              then case cLocalBlock env rest cur of
                CErr msg et ep _ -> CErr msg et ep True
                COk block r1 p1 _ ->
                  case r1 of
                    tIn : r2 ->
                      if eqString (tokenText tIn) "in"
                        then
                          let parseBody =
                                case cExpr env r2 r1 of
                                  CErr msg et ep _ -> CErr msg et ep True
                                  COk body r3 p3 _ ->
                                    case bindBlock block body of
                                      Left err -> CErr err r3 p3 True
                                      Right bound -> seq bound (unwind blocks bound r3 p3)
                           in case r2 of
                                tNext : _ ->
                                  if eqString (tokenText tNext) "let"
                                    then
                                      let blocks' = (r2, block) : blocks
                                       in seq blocks' (loop blocks' r2 r1)
                                    else parseBody
                                [] -> parseBody
                        else CErr ("unexpected " ++ (tokenText tIn ++ "; expected in")) r1 p1 True
                    [] -> CErr "unexpected end of input; expected in" r1 p1 True
              else CErr ("unexpected " ++ (tokenText t ++ "; expected let")) cur curPrev (not (null blocks))
          [] -> CErr "unexpected end of input; expected let" cur curPrev (not (null blocks))
   in loop [] tokens previous

letExpr :: Parser SExpr
letExpr = directToParser cLetExpr

cLambdaExpr :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cLambdaExpr env tokens previous =
  let unwind frames expr cur curPrev =
        case frames of
          [] -> seq expr (COk expr cur curPrev True)
          (bodyStart, ps, dup) : restFrames ->
            case cFinishExprTail env bodyStart expr cur curPrev True of
              CErr msg et ep _ -> CErr msg et ep True
              COk finished rNext pNext _ ->
                if dup
                  then CErr "duplicate pattern variable" rNext pNext True
                  else
                    let wrapped = Surface.function [(ps, finished)]
                     in seq wrapped (unwind restFrames wrapped rNext pNext)
      loop frames cur curPrev =
        case cur of
          t : rest ->
            if eqString (tokenText t) "\\"
              then case cNonemptyPatternArgs env rest cur of
                CErr msg et ep _ -> CErr msg et ep True
                COk args r1 p1 _ ->
                  case r1 of
                    tArr : r2 ->
                      if eqString (tokenText tArr) "->"
                        then
                          let names = concatMap Surface.patternVariables args
                              dup = length names /= Set.size (Set.fromList compareString names)
                              parseBody =
                                case cExpr env r2 r1 of
                                  CErr msg et ep _ -> CErr msg et ep True
                                  COk body r3 p3 _ ->
                                    if dup
                                      then CErr "duplicate pattern variable" r3 p3 True
                                      else
                                        let wrapped = Surface.function [(args, body)]
                                         in seq wrapped (unwind frames wrapped r3 p3)
                           in case r2 of
                                tNext : _ ->
                                  if eqString (tokenText tNext) "\\"
                                    then
                                      let frames' = (r2, args, dup) : frames
                                       in seq dup (seq frames' (loop frames' r2 r1))
                                    else parseBody
                                [] -> parseBody
                        else CErr ("unexpected " ++ (tokenText tArr ++ "; expected ->")) r1 p1 True
                    [] -> CErr "unexpected end of input; expected ->" r1 p1 True
              else CErr ("unexpected " ++ (tokenText t ++ "; expected \\")) cur curPrev (not (null frames))
          [] -> CErr "unexpected end of input; expected \\" cur curPrev (not (null frames))
   in loop [] tokens previous

lambda :: Parser SExpr
lambda = directToParser cLambdaExpr

cCaseExpr :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cCaseExpr env tokens previous =
  case tokens of
    t : rest ->
      if eqString (tokenText t) "case"
        then case cExpr env rest tokens of
          CErr msg et ep _ -> CErr msg et ep True
          COk scrutinee r1 p1 _ ->
            case r1 of
              tOf : r2 ->
                if eqString (tokenText tOf) "of"
                  then case cBraces (cSepEndByToken1 cAlternative ";") env r2 r1 of
                    COk alternatives r3 p3 _ -> COk (SCase scrutinee alternatives) r3 p3 True
                    CErr msg et ep _ -> CErr msg et ep True
                  else CErr ("unexpected " ++ (tokenText tOf ++ "; expected of")) r1 p1 True
              [] -> CErr "unexpected end of input; expected of" r1 p1 True
        else CErr ("unexpected " ++ (tokenText t ++ "; expected case")) tokens previous False
    [] -> CErr "unexpected end of input; expected case" tokens previous False

caseExpr :: Parser SExpr
caseExpr = directToParser cCaseExpr

cAlternative :: ParseEnv -> [Token] -> [Token] -> CResult SAlternative
cAlternative env tokens previous =
  case cPattern env tokens previous of
    CErr msg et ep u -> CErr msg et ep u
    COk pat r1 p1 u1 ->
      case r1 of
        tArr : r2 ->
          if eqString (tokenText tArr) "->"
            then case cExpr env r2 r1 of
              COk val r3 p3 _ -> COk (SAlternative pat val) r3 p3 True
              CErr msg et ep _ -> CErr msg et ep True
            else case parserToDirect (mlfGuardedBranches "->") env r1 p1 of
              COk val r3 p3 u2 -> COk (SAlternative pat val) r3 p3 (u1 || u2)
              CErr msg et ep u2 -> CErr msg et ep (u1 || u2)
        [] -> CErr "unexpected end of input; expected |" r1 p1 u1

cPatternTerm :: ParseEnv -> [Token] -> [Token] -> CResult SPattern
cPatternTerm env tokens previous =
  case tokens of
    t : _ ->
      if eqString (tokenText t) "-" && isHaskellSurfaceSyntax (peSyntax env)
        then cNegativeIntPattern env tokens previous
        else cPatternApp env tokens previous
    [] -> cPatternApp env tokens previous

cBacktickCtorOp :: ParseEnv -> [Token] -> [Token] -> CResult String
cBacktickCtorOp env tokens previous =
  if not (isMlfHaskellSyntax (peSyntax env))
    then CErr "expected :" tokens previous False
    else case tokens of
      tOpen : r1 ->
        if eqString (tokenText tOpen) "`"
          then case cUpperReference env r1 tokens of
            CErr msg et ep _ -> CErr msg et ep False
            COk name r2 p2 _ ->
              case r2 of
                tClose : r3 ->
                  if eqString (tokenText tClose) "`"
                    then COk name r3 r2 True
                    else CErr ("unexpected " ++ (tokenText tClose ++ "; expected `")) r2 p2 True
                [] -> CErr "unexpected end of input; expected `" r2 p2 True
          else CErr ("unexpected " ++ (tokenText tOpen ++ "; expected `")) tokens previous False
      [] -> CErr "unexpected end of input; expected `" tokens previous False

cInfixHeadPatternTail ::
  SPattern ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  Bool ->
  CResult SPattern
cInfixHeadPatternTail firstPat env tokens previous used0 =
  let mlf = isMlfHaskellSyntax (peSyntax env)
      finish revItems cur curPrev used =
        let res =
              case revItems of
                [] -> firstPat
                _ -> SInfixPatternChain firstPat (reverse revItems)
         in seq res (COk res cur curPrev used)
      loop revItems cur curPrev used =
        case cur of
          t : rest ->
            let s = tokenText t
             in if eqString s ":"
                  then case cPatternTerm env rest cur of
                    CErr msg et ep _ -> CErr msg et ep True
                    COk nextVal r2 p2 _ ->
                      let nextItems = (":", nextVal) : revItems
                       in seq nextItems (loop nextItems r2 p2 True)
                  else
                    if mlf && eqString s "`"
                      then case cBacktickCtorOp env cur curPrev of
                        COk op r1 p1 _ ->
                          case cPatternTerm env r1 p1 of
                            CErr msg et ep _ -> CErr msg et ep True
                            COk nextVal r2 p2 _ ->
                              let nextItems = (op, nextVal) : revItems
                               in seq nextItems (loop nextItems r2 p2 True)
                        CErr msg et ep True -> CErr msg et ep True
                        CErr _ _ _ False -> finish revItems cur curPrev used
                      else finish revItems cur curPrev used
          [] -> finish revItems cur curPrev used
   in loop [] tokens previous used0

cInfixHeadPattern :: ParseEnv -> [Token] -> [Token] -> CResult SPattern
cInfixHeadPattern env tokens previous =
  case cPatternTerm env tokens previous of
    CErr msg et ep u -> CErr msg et ep u
    COk first r1 p1 u1 -> cInfixHeadPatternTail first env r1 p1 u1

cPattern :: ParseEnv -> [Token] -> [Token] -> CResult SPattern
cPattern env tokens previous =
  let mlf = isMlfHaskellSyntax (peSyntax env)
      finish first revItems hasBacktick cur curPrev used =
        let foldColon right items =
              case items of
                [] -> constructorPattern ":" [first, right]
                (_, left) : more ->
                  let combined = constructorPattern ":" [left, right]
                   in seq combined (foldColon combined more)
            res =
              case revItems of
                [] -> first
                (_, lastPat) : more ->
                  if hasBacktick
                    then SInfixPatternChain first (reverse revItems)
                    else foldColon lastPat more
         in seq res (COk res cur curPrev used)
      loop first revItems hasBacktick cur curPrev used =
        case cur of
          t : rest ->
            let s = tokenText t
             in if eqString s ":"
                  then case cPatternTerm env rest cur of
                    CErr msg et ep _ -> CErr msg et ep True
                    COk nextVal r2 p2 _ ->
                      let nextItems = (":", nextVal) : revItems
                       in seq nextItems (loop first nextItems hasBacktick r2 p2 True)
                  else
                    if mlf && eqString s "`"
                      then case cBacktickCtorOp env cur curPrev of
                        COk op r1 p1 _ ->
                          case cPatternTerm env r1 p1 of
                            CErr msg et ep _ -> CErr msg et ep True
                            COk nextVal r2 p2 _ ->
                              let nextItems = (op, nextVal) : revItems
                               in seq nextItems (loop first nextItems True r2 p2 True)
                        CErr msg et ep True -> CErr msg et ep True
                        CErr _ _ _ False -> finish first revItems hasBacktick cur curPrev used
                      else finish first revItems hasBacktick cur curPrev used
          [] -> finish first revItems hasBacktick cur curPrev used
   in case cPatternTerm env tokens previous of
        CErr msg et ep u -> CErr msg et ep u
        COk first r1 p1 u1 -> loop first [] False r1 p1 u1

patternP :: Parser SPattern
patternP = directToParser cPattern

-- A negative integer is a full pattern. Function and constructor arguments
-- still use atomic patterns, so x - 1 = ... keeps its infix binding head.
cNegativeIntPattern :: ParseEnv -> [Token] -> [Token] -> CResult SPattern
cNegativeIntPattern env tokens previous =
  case tokens of
    t : rest ->
      if eqString (tokenText t) "-"
        then case cNaturalLiteral env rest tokens of
          COk n r1 p1 _ -> COk (SIntPattern (0 - n)) r1 p1 True
          CErr msg et ep _ -> CErr msg et ep True
        else CErr ("unexpected " ++ (tokenText t ++ "; expected -")) tokens previous False
    [] -> CErr "unexpected end of input; expected -" tokens previous False

cCanonicalPatternName :: ParseEnv -> [Token] -> [Token] -> CResult String
cCanonicalPatternName env tokens previous =
  case tokens of
    t1 : rest1 ->
      if eqString (tokenText t1) "("
        then case rest1 of
          t2 : rest2 ->
            if eqString (tokenText t2) ":"
              then case rest2 of
                t3 : rest ->
                  if eqString (tokenText t3) ")"
                    then COk ":" rest rest2 True
                    else cChoice (cTry cMetadataBuiltinName) (cParens (cToken ":")) env tokens previous
                [] -> cChoice (cTry cMetadataBuiltinName) (cParens (cToken ":")) env tokens previous
              else cChoice (cTry cMetadataBuiltinName) (cParens (cToken ":")) env tokens previous
          [] -> cChoice (cTry cMetadataBuiltinName) (cParens (cToken ":")) env tokens previous
        else cChoice (cTry cMetadataBuiltinName) (cParens (cToken ":")) env tokens previous
    [] -> cChoice (cTry cMetadataBuiltinName) (cParens (cToken ":")) env tokens previous

cPatternApp :: ParseEnv -> [Token] -> [Token] -> CResult SPattern
cPatternApp env tokens previous =
  let syntax = peSyntax env
      ctorApp e ts ps =
        let nameRes =
              case syntax of
                MetadataSyntax -> cUpperReference e ts ps
                _ -> cChoice cUpperReference (cTry cCanonicalPatternName) e ts ps
         in case nameRes of
              CErr msg et ep _ -> CErr msg et ep False
              COk name r1 p1 _ ->
                case r1 of
                  tok : _ ->
                    if eqString (tokenText tok) "{" && not (isVirtualToken tok)
                      then CErr "unexpected token" r1 p1 False
                      else case cPatternArgs e r1 p1 of
                        CErr msg et ep _ -> CErr msg et ep False
                        COk fields r2 p2 _ ->
                          let pat =
                                case syntax of
                                  MetadataSyntax -> constructorPattern name fields
                                  _ -> constructorPattern (sharedSourceName name) fields
                           in COk pat r2 p2 True
                  [] ->
                    case cPatternArgs e r1 p1 of
                      CErr msg et ep _ -> CErr msg et ep False
                      COk fields r2 p2 _ ->
                        let pat =
                              case syntax of
                                MetadataSyntax -> constructorPattern name fields
                                _ -> constructorPattern (sharedSourceName name) fields
                         in COk pat r2 p2 True
   in case tokens of
        Token text _ _ _ _ : rest ->
          let len = stringLength text
              c0 = if len > 0 then stringCodeAt text 0 else (-1)
           in if eqString text "_"
                then COk (SDefaultPattern Nothing) rest tokens True
                else
                  if isHaskellSurfaceSyntax syntax
                    && c0
                    >= 97
                    && c0
                    <= 122
                    && sharedIdentifier text
                    && not (Set.member compareString text sharedReservedSet)
                    && (case rest of Token next _ _ _ _ : _ -> not (eqString next "@"); [] -> True)
                    then COk (SDefaultPattern (Just text)) rest tokens True
                    else
                      if eqString text "("
                        then case rest of
                          Token next _ _ _ _ : _ ->
                            if not (eqString next ")" || eqString next "," || eqString next ":")
                              then cPatternAtom env tokens previous
                              else cChoice ctorApp cPatternAtom env tokens previous
                          [] -> cChoice ctorApp cPatternAtom env tokens previous
                        else
                          if eqString text "["
                            then case rest of
                              Token next _ _ _ _ : _ ->
                                if not (eqString next "]")
                                  then cPatternAtom env tokens previous
                                  else cChoice ctorApp cPatternAtom env tokens previous
                              [] -> cChoice ctorApp cPatternAtom env tokens previous
                            else
                              if c0 == 126 || c0 == 34 || (c0 >= 48 && c0 <= 57)
                                then cPatternAtom env tokens previous
                                else cChoice ctorApp cPatternAtom env tokens previous
        [] -> cChoice ctorApp cPatternAtom env tokens previous

constructorPattern :: String -> [SPattern] -> SPattern
constructorPattern name fields =
  if (eqString name "True" && null fields)
    then SBoolPattern True
    else
      if (eqString name "False" && null fields)
        then SBoolPattern False
        else
          if all
            ( \p ->
                case p of
                  SDefaultPattern _ -> True
                  _ -> False
            )
            fields
            then
              SConstructorPattern
                name
                ( map
                    ( \p ->
                        case p of
                          SDefaultPattern n -> n
                          _ -> Nothing
                    )
                    fields
                )
            else SNestedPattern name fields

-- Only a trailing repetition may discard an unconsumed failure. These
-- delimiters cannot start an atomic pattern. Leave them to the enclosing
-- parser, keeping the offset demand of the failed alternatives for callers
-- that supply tokens directly.
cPatternArgsLoop :: ParseEnv -> [SPattern] -> [Token] -> [Token] -> Bool -> CResult [SPattern]
cPatternArgsLoop env acc tokens previous consumed =
  let syntax = peSyntax env
   in seq
        syntax
        ( case tokens of
            Token text _ _ _ _ : _ ->
              if isHaskellSurfaceSyntax syntax && (eqString text "=" || eqString text "->" || eqString text ")")
                then
                  let out = reverse acc
                   in seq (cursorOffset env tokens) (seq out (COk out tokens previous consumed))
                else case cPatternAtom env tokens previous of
                  COk pat next nextPrev step ->
                    let acc' = pat : acc
                        consumed' = consumed || step
                     in seq acc' (seq consumed' (cPatternArgsLoop env acc' next nextPrev consumed'))
                  CErr msg et ep True -> CErr msg et ep True
                  CErr _ _ _ False ->
                    let out = reverse acc
                     in seq out (COk out tokens previous consumed)
            [] ->
              let out = reverse acc
               in seq out (COk out tokens previous consumed)
        )

cPatternArgs :: ParseEnv -> [Token] -> [Token] -> CResult [SPattern]
cPatternArgs env tokens previous = cPatternArgsLoop env [] tokens previous False

cNonemptyPatternArgs :: ParseEnv -> [Token] -> [Token] -> CResult [SPattern]
cNonemptyPatternArgs env tokens previous =
  case cPatternAtom env tokens previous of
    CErr msg et ep u -> CErr msg et ep u
    COk first next nextPrev u -> cPatternArgsLoop env [first] next nextPrev u

patternArguments :: Parser [SPattern]
patternArguments = directToParser cPatternArgs

nonemptyPatternArguments :: Parser [SPattern]
nonemptyPatternArguments = directToParser cNonemptyPatternArgs

cPatternAtom :: ParseEnv -> [Token] -> [Token] -> CResult SPattern
cPatternAtom env tokens previous =
  let syntax = peSyntax env
   in case tokens of
        Token name _ _ _ _ : rest ->
          if not (isHaskellSurfaceSyntax syntax)
            then cGeneralSharedPatternAtom env tokens previous
            else
              let words = sharedReservedSet
                  first = if stringLength name == 0 then 0 else stringCodeAt name 0
                  asPattern = case rest of
                    Token next _ _ _ _ : _ -> eqString next "@"
                    [] -> False
               in if eqString name "_"
                    then COk (SDefaultPattern Nothing) rest tokens True
                    else
                      if first
                        >= 97
                        && first
                        <= 122
                        && sharedIdentifier name
                        && not (Set.member compareString name words || asPattern)
                        then COk (SDefaultPattern (Just name)) rest tokens True
                        else cGeneralSharedPatternAtom env tokens previous
        [] -> cGeneralSharedPatternAtom env tokens previous

patternAtom :: Parser SPattern
patternAtom = directToParser cPatternAtom

sharedPatternAtom :: Parser SPattern
sharedPatternAtom = directToParser cPatternAtom

cGeneralSharedPatternAtom :: ParseEnv -> [Token] -> [Token] -> CResult SPattern
cGeneralSharedPatternAtom env tokens previous =
  case tokens of
    t : rest ->
      let s = tokenText t
       in if eqString s "~"
            then case cPatternAtom env rest tokens of
              COk inner r2 p2 _ -> COk (SLazyPattern inner) r2 p2 True
              CErr msg et ep _ -> CErr msg et ep True
            else
              let tryAs e ts ps =
                    case cChoice cLowerIdent (cParens cOperatorName) e ts ps of
                      CErr msg et ep _ -> CErr msg et ep False
                      COk name r1 p1 _ ->
                        case r1 of
                          tAt : r2 ->
                            if eqString (tokenText tAt) "@"
                              then case cPatternAtom e r2 r1 of
                                COk inner r3 p3 _ -> COk (SAsPattern name inner) r3 p3 True
                                CErr msg et ep _ -> CErr msg et ep False
                              else CErr ("unexpected " ++ (tokenText tAt ++ "; expected @")) r1 p1 False
                          [] -> CErr "unexpected end of input; expected @" r1 p1 False
                  c0 = if stringLength s > 0 then stringCodeAt s 0 else (-1)
                  syntax = peSyntax env
                  okLowerStart = if c0 >= 97 && c0 <= 122 then True else c0 >= 128 && U.isLower c0
                  canBeLowerIdent =
                    okLowerStart
                      && not (Set.member compareString s (reservedSetFor syntax))
                      && not (isHaskellSurfaceSyntax syntax && not (sharedIdentifier s))
                  canBeAs =
                    eqString s "("
                      || (canBeLowerIdent && case rest of Token next _ _ _ _ : _ -> eqString next "@"; [] -> False)
               in if canBeAs
                    then cChoice tryAs cSharedBasicPatternAtom env tokens previous
                    else cSharedBasicPatternAtom env tokens previous
    [] -> cSharedBasicPatternAtom env tokens previous

cSharedBasicPatternAtom :: ParseEnv -> [Token] -> [Token] -> CResult SPattern
cSharedBasicPatternAtom env tokens previous =
  let parseParenPat =
        cParens
          ( \e ts ps ->
              let innerChoice =
                    let negCase e1 t1 p1 =
                          case cNegativeIntPattern e1 t1 p1 of
                            CErr msg et ep _ -> CErr msg et ep False
                            COk pat r1 pr1 _ ->
                              case r1 of
                                tClose : _ ->
                                  if eqString (tokenText tClose) ")"
                                    then COk pat r1 pr1 True
                                    else CErr ("unexpected " ++ (tokenText tClose ++ "; expected )")) r1 pr1 False
                                [] -> CErr "unexpected end of input; expected )" r1 pr1 False
                        opCase e1 t1 p1 =
                          case cOperatorName e1 t1 p1 of
                            CErr msg et ep _ -> CErr msg et ep False
                            COk op r1 pr1 _ ->
                              case r1 of
                                tClose : _ ->
                                  if eqString (tokenText tClose) ")"
                                    then COk (SDefaultPattern (Just op)) r1 pr1 True
                                    else CErr ("unexpected " ++ (tokenText tClose ++ "; expected )")) r1 pr1 False
                                [] -> CErr "unexpected end of input; expected )" r1 pr1 False
                        tupleCase e1 t1 p1 =
                          case cCollectionItems ")" cPattern e1 t1 p1 of
                            CErr msg et ep u -> CErr msg et ep u
                            COk items r1 pr1 u1 ->
                              case sourceTupleValueEither (SConstructorPattern "()" []) constructorPattern items of
                                Left err -> CErr err r1 pr1 u1
                                Right val -> COk (parenthesizePattern val) r1 pr1 u1
                        tryMain e1 t1 p1 =
                          case cChoice negCase (cChoice opCase tupleCase) e1 t1 p1 of
                            CErr msg et ep _ -> CErr msg et ep False
                            COk val r1 pr1 u1 ->
                              case r1 of
                                tClose : _ ->
                                  if eqString (tokenText tClose) ")"
                                    then COk val r1 pr1 u1
                                    else CErr ("unexpected " ++ (tokenText tClose ++ "; expected )")) r1 pr1 False
                                [] -> CErr "unexpected end of input; expected )" r1 pr1 False
                     in cChoice tryMain cAnnotatedVariable e ts ps
               in innerChoice
          )
      parseListPat e ts ps =
        case ts of
          t : rest ->
            if eqString (tokenText t) "["
              then case cCollectionItems "]" cPattern e rest ts of
                CErr msg et ep _ -> CErr msg et ep True
                COk items r1 p1 _ ->
                  case r1 of
                    tClose : r2 ->
                      if eqString (tokenText tClose) "]"
                        then COk (foldr (\a b -> constructorPattern ":" [a, b]) (constructorPattern "[]" []) items) r2 r1 True
                        else CErr ("unexpected " ++ (tokenText tClose ++ "; expected ]")) r1 p1 True
                    [] -> CErr "unexpected end of input; expected ]" r1 p1 True
              else CErr ("unexpected " ++ (tokenText t ++ "; expected [")) ts ps False
          [] -> CErr "unexpected end of input; expected [" ts ps False
      parseRecordPat e ts ps =
        let headTry =
              case cUpperReference e ts ps of
                CErr msg et ep _ -> CErr msg et ep False
                COk con r1 p1 _ ->
                  case r1 of
                    tok : r2 ->
                      if eqString (tokenText tok) "{" && not (isVirtualToken tok)
                        then COk con r2 r1 True
                        else CErr "explicit '{'" r1 p1 False
                    [] -> CErr "explicit '{'" r1 p1 False
         in case headTry of
              CErr msg et ep u -> CErr msg et ep u
              COk con r1 p1 _ ->
                let fieldEntry ef tf pf =
                      case cLowerReference ef tf pf of
                        CErr msg et ep u -> CErr msg et ep u
                        COk f rf1 pf1 u1 ->
                          case rf1 of
                            tEq : rf2 ->
                              if eqString (tokenText tEq) "="
                                then case cPattern ef rf2 rf1 of
                                  COk p rf3 pf3 _ -> COk (f, p) rf3 pf3 True
                                  CErr msg et ep _ -> CErr msg et ep True
                                else CErr ("unexpected " ++ (tokenText tEq ++ "; expected =")) rf1 pf1 u1
                            [] -> CErr "unexpected end of input; expected =" rf1 pf1 u1
                 in case cSepByToken fieldEntry "," e r1 p1 of
                      CErr msg et ep _ -> CErr msg et ep True
                      COk fields r2 p2 _ ->
                        case r2 of
                          tClose : r3 ->
                            if eqString (tokenText tClose) "}"
                              then
                                if length fields == Set.size (Set.fromList compareString (map fst fields))
                                  then COk (SRecordPattern (sharedSourceName con) fields) r3 r2 True
                                  else CErr "duplicate field in record pattern" r3 r2 True
                              else CErr ("unexpected " ++ (tokenText tClose ++ "; expected }")) r2 p2 True
                          [] -> CErr "unexpected end of input; expected }" r2 p2 True
      parseBoolPat e ts ps =
        case cBooleanLiteral e ts ps of
          COk b r p u -> COk (SConstructorPattern (sharedSourceName (if b then "True" else "False")) []) r p u
          CErr msg et ep u -> CErr msg et ep u
      parseStrPat e ts ps =
        case cSourceStringLiteral e ts ps of
          COk txt r p u -> COk (SOverloadedStringPattern txt "$MLF.Primitive.==" "$MLF.Primitive.fromString") r p u
          CErr msg et ep u -> CErr msg et ep u
      parseIntPat e ts ps =
        case cNaturalLiteral e ts ps of
          COk n r p u -> COk (SIntPattern n) r p u
          CErr msg et ep u -> CErr msg et ep u
      parseCtorPat e ts ps =
        case cUpperReference e ts ps of
          COk n r p u -> COk (SConstructorPattern (sharedSourceName n) []) r p u
          CErr msg et ep u -> CErr msg et ep u
      parseFieldPat e ts ps =
        case ts of
          t : rest ->
            if eqString (tokenText t) "_"
              then COk (SDefaultPattern Nothing) rest ts True
              else case cLowerIdent e ts ps of
                COk n r p u -> COk (SDefaultPattern (Just n)) r p u
                CErr msg et ep u -> CErr msg et ep u
          [] -> case cLowerIdent e ts ps of
            COk n r p u -> COk (SDefaultPattern (Just n)) r p u
            CErr msg et ep u -> CErr msg et ep u
      allChoices =
        cChoice
          parseParenPat
          ( cChoice
              parseListPat
              ( cChoice
                  parseBoolPat
                  ( cChoice
                      parseStrPat
                      ( cChoice
                          parseIntPat
                          (cChoice parseRecordPat (cChoice parseCtorPat parseFieldPat))
                      )
                  )
              )
          )
   in case tokens of
        Token text _ _ _ _ : rest ->
          let len = stringLength text
              c0 = if len > 0 then stringCodeAt text 0 else (-1)
           in if eqString text "("
                then parseParenPat env tokens previous
                else
                  if eqString text "["
                    then parseListPat env tokens previous
                    else
                      if eqString text "True" || eqString text "False"
                        then parseBoolPat env tokens previous
                        else
                          if c0 == 34
                            then parseStrPat env tokens previous
                            else
                              if c0 >= 48 && c0 <= 57
                                then case parseIntPat env tokens previous of
                                  CErr _ _ _ False -> allChoices env tokens previous
                                  ok -> ok
                                else
                                  if eqString text "_"
                                    then COk (SDefaultPattern Nothing) rest tokens True
                                    else allChoices env tokens previous
        [] -> allChoices env tokens previous

cMlfAnnotatedPatternTail :: String -> ParseEnv -> [Token] -> [Token] -> CResult SPattern
cMlfAnnotatedPatternTail name env tokens previous =
  case cAnnotation env tokens previous of
    CErr msg et ep _ -> CErr msg et ep False
    COk ann r1 p1 _ ->
      case r1 of
        tClose : _ ->
          if eqString (tokenText tClose) ")"
            then COk (SAnnotatedPattern name ann) r1 p1 True
            else CErr ("unexpected " ++ (tokenText tClose ++ "; expected )")) r1 p1 False
        [] -> CErr "unexpected end of input; expected )" r1 p1 False

cAnnotatedVariable :: ParseEnv -> [Token] -> [Token] -> CResult SPattern
cAnnotatedVariable env tokens previous =
  case cChoice cLowerIdent (cParens cOperatorName) env tokens previous of
    CErr msg et ep _ -> CErr msg et ep False
    COk n r1 p1 _ ->
      case r1 of
        tCol : r2 ->
          if eqString (tokenText tCol) "::"
            then cMlfAnnotatedPatternTail n env r2 r1
            else CErr ("unexpected " ++ (tokenText tCol ++ "; expected ::")) r1 p1 False
        [] -> CErr "unexpected end of input; expected ::" r1 p1 False

isVirtualToken :: Token -> Bool
isVirtualToken (Token _ sl sc el ec) = sl == el && sc == ec

pExplicitOpenBrace :: Parser String
pExplicitOpenBrace =
  do
    tok <- referenceToken
    if eqString (tokenText tok) "{" && not (isVirtualToken tok)
      then pToken "{"
      else pFail "explicit '{'"

cRecordExprBinding :: ParseEnv -> [Token] -> [Token] -> CResult (String, SExpr)
cRecordExprBinding env tokens previous =
  case cLowerReference env tokens previous of
    CErr msg et ep u -> CErr msg et ep u
    COk field r1 p1 u1 ->
      case r1 of
        tEq : r2 ->
          if eqString (tokenText tEq) "="
            then case cExpr env r2 r1 of
              COk value r3 p3 _ -> COk (field, value) r3 p3 True
              CErr msg et ep _ -> CErr msg et ep True
            else CErr ("unexpected " ++ (tokenText tEq ++ "; expected =")) r1 p1 u1
        [] -> CErr "unexpected end of input; expected =" r1 p1 u1

cRecordExprBindings :: Bool -> ParseEnv -> [Token] -> [Token] -> CResult [(String, SExpr)]
cRecordExprBindings allowEmpty env tokens previous =
  let res =
        if allowEmpty
          then cSepByToken cRecordExprBinding "," env tokens previous
          else cSepByToken1 cRecordExprBinding "," env tokens previous
   in case res of
        CErr msg et ep u -> CErr msg et ep u
        COk fields r p u ->
          if length fields == Set.size (Set.fromList compareString (map fst fields))
            then COk fields r p u
            else CErr "duplicate field in record expression" r p u

cMlfRecordSuffixes :: Bool -> SExpr -> ParseEnv -> [Token] -> [Token] -> Bool -> CResult SExpr
cMlfRecordSuffixes allowConstruct base env tokens previous used =
  case tokens of
    tok : rest ->
      if eqString (tokenText tok) "{" && not (isVirtualToken tok)
        then case (if allowConstruct then base else SIntLit 0) of
          SConstructor con ->
            case cRecordExprBindings True env rest tokens of
              CErr msg et ep _ -> CErr msg et ep True
              COk fields r1 p1 _ ->
                case r1 of
                  tClose : r2 ->
                    if eqString (tokenText tClose) "}"
                      then cMlfRecordSuffixes False (SRecordConstruct con fields) env r2 r1 True
                      else CErr ("unexpected " ++ (tokenText tClose ++ "; expected }")) r1 p1 True
                  [] -> CErr "unexpected end of input; expected }" r1 p1 True
          _ ->
            case cRecordExprBindings False env rest tokens of
              CErr msg et ep _ -> CErr msg et ep True
              COk fields r1 p1 _ ->
                case r1 of
                  tClose : r2 ->
                    if eqString (tokenText tClose) "}"
                      then cMlfRecordSuffixes False (SRecordUpdate base fields) env r2 r1 True
                      else CErr ("unexpected " ++ (tokenText tClose ++ "; expected }")) r1 p1 True
                  [] -> CErr "unexpected end of input; expected }" r1 p1 True
        else COk base tokens previous used
    [] -> COk base tokens previous used

cSurfaceAtom :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cSurfaceAtom env tokens previous =
  case cSharedAtom env tokens previous of
    COk base nextTokens nextPrev used ->
      case nextTokens of
        tok : _ ->
          let t = tokenText tok
           in if isHaskellSurfaceSyntax (peSyntax env) && stringLength t == 1 && stringCodeAt t 0 == 123 && not (isVirtualToken tok)
                then
                  let first = tokenText (cursorToken env tokens)
                      bareCtor = stringLength first > 0 && let c = stringCodeAt first 0 in c >= 65 && c <= 90
                   in cMlfRecordSuffixes bareCtor base env nextTokens nextPrev used
                else COk base nextTokens nextPrev used
        [] -> COk base nextTokens nextPrev used
    failure -> failure

surfaceAtom :: Parser SExpr
surfaceAtom = directToParser cSurfaceAtom

atom :: Parser SExpr
atom = surfaceAtom

-- Keep the full alternative ordering on ambiguity or failed speculation.
-- Ordinary identifiers and literals can only succeed as one kind of atom.
cSharedAtom :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cSharedAtom env tokens previous =
  case tokens of
    token@(Token text sl sc el ec) : rest ->
      let syntax = peSyntax env
          len = stringLength text
          first = if len > 0 then stringCodeAt text 0 else (-1)
       in if first >= 97 && first <= 122
            then
              if eqString text "do"
                then cDoExpr env tokens previous
                else case cLowerIdent env tokens previous of
                  COk name endTokens endPrev used ->
                    case env of
                      ParseEnv file _ _ _ owner pkg ->
                        case syntax of
                          MetadataSyntax ->
                            let node = SVar name
                             in seq node (COk node endTokens endPrev used)
                          _ ->
                            let loc = SourceSpan pkg owner file sl sc el ec
                                node = SCallSite name loc (SVar name)
                             in seq loc (seq node (COk node endTokens endPrev used))
                  _ -> cSharedAtomChoices env tokens previous
            else
              if first == 40 && len == 1
                then cParens cParenAtom env tokens previous
                else
                  if first == 91 && len == 1
                    then cListExpr env tokens previous
                    else
                      if first >= 48 && first <= 57
                        then case cNumberAtom env tokens previous of
                          ok@(COk _ _ _ _) -> ok
                          _ -> cSharedAtomChoices env tokens previous
                        else
                          if first == 34
                            then cStringAtom env tokens previous
                            else
                              if eqString text "True"
                                then COk (SConstructor "$MLF.Source.True") rest tokens True
                                else
                                  if eqString text "False"
                                    then COk (SConstructor "$MLF.Source.False") rest tokens True
                                    else
                                      if first >= 65 && first <= 90 && sharedIdentifier text
                                        then case rest of
                                          [] -> COk (SConstructor text) rest tokens True
                                          nextTok@(Token next _ _ _ _) : more ->
                                            if not (startsWithDot next) || not (adjacentTokens token nextTok)
                                              then COk (SConstructor text) rest tokens True
                                              else
                                                if eqString next "."
                                                  then case more of
                                                    leafTok@(Token leaf _ _ _ _) : _ ->
                                                      let c = if stringLength leaf > 0 then stringCodeAt leaf 0 else (-1)
                                                       in if c >= 97 && c <= 122 && adjacentTokens nextTok leafTok
                                                            then case cLocatedLowerReference env tokens previous of
                                                              ok@(COk _ _ _ _) -> ok
                                                              _ -> cSharedAtomChoices env tokens previous
                                                            else cSharedAtomChoices env tokens previous
                                                    [] -> cSharedAtomChoices env tokens previous
                                                  else cSharedAtomChoices env tokens previous
                                        else cSharedAtomChoices env tokens previous
    [] -> cSharedAtomChoices env tokens previous

cNumberAtom :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cNumberAtom env tokens previous =
  case tokens of
    t : rest ->
      let s = tokenText t
          len = stringLength s
       in if len > 0 && isDigit (stringCodeAt s 0)
            then
              let isHex = len > 1 && (stringCodeAt s 1 == 120 || stringCodeAt s 1 == 88)
               in if isFloating s && not isHex
                    then
                      let value = readDouble s
                       in if (andInt (doubleToBits value) 9218868437227405312) == 9218868437227405312
                            then CErr "non-finite Double literal" rest tokens False
                            else COk (SDoubleLit value) rest tokens True
                    else case naturalValue s of
                      Right n -> COk (SIntLit n) rest tokens True
                      Left err -> CErr err rest tokens True
            else CErr ("unexpected " ++ (s ++ "; expected integer")) tokens previous False
    [] -> CErr "unexpected end of input; expected integer" tokens previous False

sharedAtom :: Parser SExpr
sharedAtom = directToParser cSharedAtom

-- An unqualified constructor cannot be a prefix operator. A single
-- qualifier before a lower-case identifier selects the located reference
-- parser, which still checks adjacency and the active profile. A dot
-- prefix such as ".+" or a longer path needs the full grammar.
directUpperAtom :: Token -> [Token] -> Maybe (Parser SExpr)
directUpperAtom token rest =
  let text = tokenText token
      first = if stringLength text > 0 then stringCodeAt text 0 else (-1)
      constructor = Just (pMap (\name -> SConstructor (sharedSourceName name)) upperIdentifier)
      reserved = eqString text "True" || eqString text "False"
   in if stringLength text == 0 || first < 65 || first > 90 || reserved || not (sharedIdentifier text)
        then Nothing
        else case rest of
          [] -> constructor
          nextTok@(Token next _ _ _ _) : more ->
            -- Only inspect the leaf after an adjacent whole dot.
            -- A split operator never needs the following token.
            if not (startsWithDot next) || not (adjacentTokens token nextTok)
              then constructor
              else
                if eqString next "."
                  then case more of
                    leafTok@(Token leaf _ _ _ _) : _ ->
                      let c = if stringLength leaf > 0 then stringCodeAt leaf 0 else (-1)
                       in if c >= 97 && c <= 122 && adjacentTokens nextTok leafTok
                            then Just locatedLowerReference
                            else Nothing
                    [] -> Nothing
                  else Nothing

cStringAtom :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cStringAtom env tokens previous =
  case cSourceStringLiteral env tokens previous of
    COk txt r p u ->
      COk (SApp (SVar "$MLF.Primitive.fromString") (Surface.sourceStringExpression txt)) r p u
    CErr msg et ep u -> CErr msg et ep u

cSharedAtomChoices :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cSharedAtomChoices env tokens previous =
  let boolAtom e ts ps =
        case cBooleanLiteral e ts ps of
          COk b r p u -> COk (SConstructor (sharedSourceName (if b then "True" else "False"))) r p u
          CErr msg et ep u -> CErr msg et ep u
      dblAtom e ts ps =
        case cDoubleLiteral e ts ps of
          COk d r p u -> COk (SDoubleLit d) r p u
          CErr msg et ep u -> CErr msg et ep u
      intAtom e ts ps =
        case cNaturalLiteral e ts ps of
          COk n r p u -> COk (SIntLit n) r p u
          CErr msg et ep u -> CErr msg et ep u
      ctorAtom e ts ps =
        case cTry cOperatorRef e ts ps of
          COk _ _ _ _ -> CErr "unexpected token" ts ps False
          CErr _ _ _ _ ->
            case cUpperReference e ts ps of
              COk name r p u -> COk (SConstructor (sharedSourceName name)) r p u
              CErr msg et ep u -> CErr msg et ep u
   in cChoice
        (cParens cParenAtom)
        ( cChoice
            cListExpr
            ( cChoice
                cDoExpr
                ( cChoice
                    boolAtom
                    ( cChoice
                        dblAtom
                        ( cChoice
                            intAtom
                            (cChoice cStringAtom (cChoice cLocatedLowerReference ctorAtom))
                        )
                    )
                )
            )
        )
        env
        tokens
        previous

sharedAtomChoices = directToParser cSharedAtomChoices

sourceConsExpression :: SExpr -> SExpr -> SExpr
sourceConsExpression a b = SApp (SApp (SConstructor ":") a) b

-- Open-ended source ranges enumerate machine Ints. Stop at the last
-- representable element, including when the last step would overflow.
openRange :: SExpr -> Maybe SExpr -> SExpr
openRange first second =
  let item = SVar "$rangeItem"
      empty = SConstructor "[]"
      lastInt = SIntLit 9223372036854775807
      recur = SApp (SVar "$rangeLoop")
      loop start body =
        SLetRec
          [("$rangeLoop", InferRecursive, SLam "$rangeItem" Nothing body)]
          (recur start)
   in case second of
        Nothing ->
          loop
            first
            ( conditional
                (primitive2 PEqInt item lastInt)
                (sourceConsExpression item empty)
                (sourceConsExpression item (recur (primitive2 PAddInt item (SIntLit 1))))
            )
        Just next ->
          let toInteger = SApp (SPrimitive PIntToInteger)
              start = SVar "$rangeStart"
              step = SVar "$rangeStep"
              descending = SVar "$rangeDescending"
              firstInt = SIntLit (0 - 9223372036854775807 - 1)
              pastBound =
                conditional
                  descending
                  (primitive2 PLtInteger item (toInteger firstInt))
                  (primitive2 PLtInteger (toInteger lastInt) item)
           in SLet
                "$rangeStart"
                (toInteger first)
                ( SLet
                    "$rangeStep"
                    (primitive2 PSubInteger (toInteger next) start)
                    ( SLet
                        "$rangeDescending"
                        (primitive2 PLtInteger step (toInteger (SIntLit 0)))
                        ( loop
                            start
                            ( conditional
                                pastBound
                                empty
                                ( sourceConsExpression
                                    (SApp (SPrimitive PIntegerToInt) item)
                                    (recur (primitive2 PAddInteger item step))
                                )
                            )
                        )
                    )
                )

closedRange first second end =
  let -- These binders cannot be spelled by a source identifier. Endpoint
      -- expressions occur once, and only an in-bounds item is narrowed to Int.
      wide = SApp (SPrimitive PIntToInteger)
      start = SVar "$rangeStart"
      limit = SVar "$rangeLimit"
      step = SVar "$rangeStep"
      item = SVar "$rangeItem"
      delta = case second of Nothing -> wide (SIntLit 1); Just next -> primitive2 PSubInteger (wide next) start
      past = conditional (SVar "$rangeDescending") (primitive2 PLtInteger item limit) (primitive2 PLtInteger limit item)
      loop = SApp (SVar "$rangeLoop")
      more = sourceConsExpression (SApp (SPrimitive PIntegerToInt) item) (loop (primitive2 PAddInteger item step))
      enumerate =
        SLetRec
          [ ( "$rangeLoop",
              InferRecursive,
              SLam
                "$rangeItem"
                Nothing
                (conditional past (SConstructor "[]") more)
            )
          ]
          (loop start)
   in SLet
        "$rangeStart"
        (wide first)
        ( SLet
            "$rangeLimit"
            (wide end)
            (SLet "$rangeStep" delta (SLet "$rangeDescending" (primitive2 PLtInteger step (wide (SIntLit 0))) enumerate))
        )

cRangeTail :: SExpr -> Maybe SExpr -> ParseEnv -> [Token] -> [Token] -> CResult SExpr
cRangeTail first second env tokens previous =
  case tokens of
    t : rest ->
      if eqString (tokenText t) ".."
        then
          let atEnd = case rest of
                next : _ -> eqString (tokenText next) "]"
                [] -> False
           in if not (isHaskellSurfaceSyntax (peSyntax env)) || atEnd
                then COk (openRange first second) rest tokens True
                else case cExpr env rest tokens of
                  COk endExpr r2 p2 _ -> COk (closedRange first second endExpr) r2 p2 True
                  CErr msg et ep _ -> CErr msg et ep True
        else CErr ("unexpected " ++ (tokenText t ++ "; expected ..")) tokens previous False
    [] -> CErr "unexpected end of input; expected .." tokens previous False

cListExpr :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cListExpr env tokens previous =
  cDelimited
    "["
    "]"
    ( \e ts ps ->
        let parseNonEmpty =
              case cExpr e ts ps of
                CErr msg et ep u -> CErr msg et ep u
                COk first r1 p1 u1 ->
                  case r1 of
                    tSep : r2 ->
                      let s = tokenText tSep
                       in if eqString s "|"
                            then case cSepByToken1 cListQualifier "," e r2 r1 of
                              CErr msg et ep _ -> CErr msg et ep True
                              COk qualifiers r3 p3 _ ->
                                case lowerListQualifiers qualifiers (sourceConsExpression first (SConstructor "[]")) of
                                  Left err -> CErr err r3 p3 True
                                  Right lowered -> COk lowered r3 p3 True
                            else
                              if eqString s ".."
                                then case cRangeTail first Nothing e r1 p1 of
                                  COk val r3 p3 u2 -> COk val r3 p3 (u1 || u2)
                                  CErr msg et ep u2 -> CErr msg et ep (u1 || u2)
                                else
                                  if eqString s ","
                                    then case cCollectionElement "]" cExpr e r2 r1 of
                                      CErr msg et ep _ -> CErr msg et ep True
                                      COk second r3 p3 _ ->
                                        case r3 of
                                          tDots : _ ->
                                            if eqString (tokenText tDots) ".."
                                              then cRangeTail first (Just second) e r3 p3
                                              else case cCollectionRestLoop "]" cExpr e [second, first] r3 p3 True of
                                                COk items r4 p4 u4 ->
                                                  let res = foldlStrict (\acc x -> sourceConsExpression x acc) (SConstructor "[]") items
                                                   in seq res (COk res r4 p4 u4)
                                                CErr msg et ep u4 -> CErr msg et ep u4
                                          [] -> case cCollectionRestLoop "]" cExpr e [second, first] r3 p3 True of
                                            COk items r4 p4 u4 ->
                                              let res = foldlStrict (\acc x -> sourceConsExpression x acc) (SConstructor "[]") items
                                               in seq res (COk res r4 p4 u4)
                                            CErr msg et ep u4 -> CErr msg et ep u4
                                    else COk (sourceConsExpression first (SConstructor "[]")) r1 p1 u1
                    [] -> COk (sourceConsExpression first (SConstructor "[]")) r1 p1 u1
         in case ts of
              tClose : _ ->
                if eqString (tokenText tClose) "]"
                  then COk (SConstructor "[]") ts ps False
                  else parseNonEmpty
              [] -> parseNonEmpty
    )
    env
    tokens
    previous

cListQualifier :: ParseEnv -> [Token] -> [Token] -> CResult ListQualifier
cListQualifier env tokens previous =
  let tryGen e ts ps =
        case cPattern e ts ps of
          CErr msg et ep _ -> CErr msg et ep False
          COk pat r1 p1 _ ->
            case r1 of
              tArr : r2 ->
                if eqString (tokenText tArr) "<-"
                  then case cExpr e r2 r1 of
                    COk src r3 p3 _ -> COk (ListGenerator pat src) r3 p3 True
                    CErr msg et ep _ -> CErr msg et ep True
                  else CErr ("unexpected " ++ (tokenText tArr ++ "; expected <-")) r1 p1 False
              [] -> CErr "unexpected end of input; expected <-" r1 p1 False
      tryLet e ts ps =
        case ts of
          t : r1 ->
            if eqString (tokenText t) "let"
              then case cLocalBlock e r1 ts of
                CErr msg et ep _ -> CErr msg et ep False
                COk vals r2 p2 _ ->
                  case r2 of
                    tNext : _ ->
                      if eqString (tokenText tNext) "," || eqString (tokenText tNext) "]"
                        then COk (ListLet vals) r2 p2 True
                        else CErr ("unexpected " ++ (tokenText tNext ++ "; expected ]")) r2 p2 False
                    [] -> CErr "unexpected end of input; expected ]" r2 p2 False
              else CErr ("unexpected " ++ (tokenText t ++ "; expected let")) ts ps False
          [] -> CErr "unexpected end of input; expected let" ts ps False
      guardQual e ts ps =
        case cExpr e ts ps of
          COk g r p u -> COk (ListGuard g) r p u
          CErr msg et ep u -> CErr msg et ep u
   in cChoice tryGen (cChoice tryLet guardQual) env tokens previous

-- Use the wired list Monad and the same pattern lowering as shared do.
-- A refutable generator skips the element using an empty list fallback.
lowerListQualifiers :: [ListQualifier] -> SExpr -> Either String SExpr
lowerListQualifiers qualifiers result = case qualifiers of
  [] -> Right result
  qualifier : rest -> do
    continuation <- lowerListQualifiers rest result
    case qualifier of
      ListGenerator pattern source ->
        Right
          ( SSharedBind
              pattern
              source
              continuation
              (SVar "$MLF.Primitive.>>=")
              (SConstructor "[]")
          )
      ListGuard condition -> Right (conditional condition continuation (SConstructor "[]"))
      ListLet values -> bindBlock values continuation

-- Nonempty collection items (patterns, types, datatype fields, and list
-- literals) never admit empty slots or a trailing comma.
-- The separator check also gives ranges/comprehensions a direct diagnostic.
cCollectionItems ::
  forall a.
  String ->
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult [a]
cCollectionItems closing item env tokens previous =
  let parseFirst =
        case item env tokens previous of
          CErr msg et ep u -> CErr msg et ep u
          COk first r1 p1 u1 ->
            case cCollectionRestLoop closing item env [first] r1 p1 u1 of
              COk revItems rEnd pEnd uEnd ->
                let out = reverse revItems
                 in seq out (COk out rEnd pEnd uEnd)
              CErr msg et ep uEnd -> CErr msg et ep uEnd
   in case tokens of
        t : _ ->
          if eqString (tokenText t) closing
            then COk [] tokens previous False
            else parseFirst
        [] -> parseFirst

cCollectionRestLoop ::
  forall a.
  String ->
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  ParseEnv ->
  [a] ->
  [Token] ->
  [Token] ->
  Bool ->
  CResult [a]
cCollectionRestLoop closing item env acc tokens previous consumed =
  let next = tokenText (cursorToken env tokens)
   in if eqString next "|"
        then CErr "list comprehensions are not supported" tokens previous consumed
        else
          if eqString next ".."
            then CErr "list ranges are not supported" tokens previous consumed
            else
              if eqString next ","
                then case tokens of
                  _ : r1 ->
                    case cCollectionElement closing item env r1 tokens of
                      CErr msg et ep _ -> CErr msg et ep True
                      COk val r2 p2 _ ->
                        let acc' = val : acc
                         in seq acc' (cCollectionRestLoop closing item env acc' r2 p2 True)
                  [] -> CErr "unexpected end of input; expected ," tokens previous consumed
                else COk acc tokens previous consumed

cCollectionElement ::
  forall a.
  String ->
  (ParseEnv -> [Token] -> [Token] -> CResult a) ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult a
cCollectionElement closing item env tokens previous =
  if eqString (tokenText (cursorToken env tokens)) closing
    then CErr "trailing comma or missing collection element" tokens previous False
    else item env tokens previous

collectionItems :: forall a. String -> Parser a -> Parser [a]
collectionItems closing item =
  let parseElem =
        pBind
          pState
          ( \end ->
              if eqString (tokenText (stateToken end)) closing
                then pFail "trailing comma or missing collection element"
                else item
          )
      restLoop acc state consumed =
        let next = tokenText (stateToken state)
         in if eqString next "|"
              then PFailure "list comprehensions are not supported" state consumed
              else
                if eqString next ".."
                  then PFailure "list ranges are not supported" state consumed
                  else
                    if eqString next ","
                      then case pRun (pToken ",") state of
                        PFailure msg s1 c1 -> PFailure msg s1 (consumed || c1)
                        PSuccess _ s1 c1 ->
                          let c1' = consumed || c1
                           in case pRun parseElem s1 of
                                PFailure msg s2 c2 -> PFailure msg s2 (c1' || c2)
                                PSuccess val s2 c2 ->
                                  let acc' = val : acc
                                      c2' = c1' || c2
                                   in seq acc' (seq c2' (restLoop acc' s2 c2'))
                      else
                        let out = reverse acc
                         in seq out (PSuccess out state consumed)
   in pChoice
        (pThen (pLook (pToken closing)) (pPure []))
        ( Parser
            ( \state ->
                case pRun item state of
                  PFailure msg s1 c1 -> PFailure msg s1 c1
                  PSuccess first s1 c1 -> restLoop [first] s1 c1
            )
        )

sourceTupleNameEither :: Int -> Either String String
sourceTupleNameEither arity =
  if arity >= 2 && arity <= 64
    then Right ("(" ++ (foldr (++) "" (replicate (arity - 1) ",") ++ ")"))
    else Left "tuple arity must be between 2 and 64"

sourceTupleValueEither :: forall a. a -> (String -> [a] -> a) -> [a] -> Either String a
sourceTupleValueEither unit construct values =
  case values of
    [] -> Right unit
    [value] -> Right value
    _ -> mapEither (\name -> construct name values) (sourceTupleNameEither (length values))

sourceTupleValue :: forall a. a -> (String -> [a] -> a) -> [a] -> Parser a
sourceTupleValue unit construct values = pEither (sourceTupleValueEither unit construct values)

cBooleanLiteral :: ParseEnv -> [Token] -> [Token] -> CResult Bool
cBooleanLiteral _ tokens previous =
  case tokens of
    t : rest ->
      let s = tokenText t
       in if eqString s "True"
            then COk True rest tokens True
            else
              if eqString s "False"
                then COk False rest tokens True
                else CErr ("unexpected " ++ (s ++ "; expected False")) tokens previous False
    [] -> CErr "unexpected end of input; expected False" tokens previous False

cNaturalLiteral :: ParseEnv -> [Token] -> [Token] -> CResult Int
cNaturalLiteral _ tokens previous =
  case tokens of
    t : rest ->
      let s = tokenText t
          len = stringLength s
       in if len
            > 0
            && isDigit (stringCodeAt s 0)
            && not (isFloating s && not (len > 1 && (stringCodeAt s 1 == 120 || stringCodeAt s 1 == 88)))
            then case naturalValue s of
              Right n -> COk n rest tokens True
              Left err -> CErr err rest tokens True
            else CErr ("unexpected " ++ (s ++ "; expected integer")) tokens previous False
    [] -> CErr "unexpected end of input; expected integer" tokens previous False

naturalLiteral :: Parser Int
naturalLiteral = directToParser cNaturalLiteral

cDoubleLiteral :: ParseEnv -> [Token] -> [Token] -> CResult Double
cDoubleLiteral _ tokens previous =
  case tokens of
    t : rest ->
      let s = tokenText t
          len = stringLength s
       in if len
            > 0
            && isDigit (stringCodeAt s 0)
            && isFloating s
            && not (len > 1 && (stringCodeAt s 1 == 120 || stringCodeAt s 1 == 88))
            then
              let value = readDouble s
               in if (andInt (doubleToBits value) 9218868437227405312) == 9218868437227405312
                    then CErr "non-finite Double literal" rest tokens False
                    else COk value rest tokens True
            else CErr ("unexpected " ++ (s ++ "; expected Double")) tokens previous False
    [] -> CErr "unexpected end of input; expected Double" tokens previous False

cSourceStringLiteral :: ParseEnv -> [Token] -> [Token] -> CResult SourceString
cSourceStringLiteral _ tokens previous =
  case tokens of
    t : rest ->
      let s = tokenText t
       in if stringLength s > 0 && stringCodeAt s 0 == 34
            then case sourceStringValue s of
              Right val -> COk val rest tokens True
              Left err -> CErr err rest tokens True
            else CErr ("unexpected " ++ (s ++ "; expected string literal")) tokens previous False
    [] -> CErr "unexpected end of input; expected string literal" tokens previous False

-- MLF-only type and annotation extensions over standard Haskell 2010
-- (active in mlf-haskell-v1; shared-haskell-v1 restricts types and
-- annotations to the dual-host subset enforced by validateShared*):
--   1. Bounded and rigid quantifiers: forall (a >= Type). / forall (a = Type).
--   2. Existential annotations (exists a ... . Type) and bottom type (bot).
--   3. First-class impredicative and qualified type arguments (bypassing
--      validateSharedMonotype / validateSharedField).
--   4. Annotated variable/operator parameter patterns ((x :: Annotation)).
allowsMlfTypeExtensions :: SourceSyntax -> Bool
allowsMlfTypeExtensions = isMlfHaskellSyntax

mlfTypeExtensionWords :: [String]
mlfTypeExtensionWords = ["exists", "bot"]

isMlfReservedTypeWord :: SourceSyntax -> String -> Bool
isMlfReservedTypeWord syntax name =
  allowsMlfTypeExtensions syntax && (eqString name "exists" || eqString name "bot")

isMlfBottomTypeToken :: SourceSyntax -> String -> Bool
isMlfBottomTypeToken syntax name =
  allowsMlfTypeExtensions syntax && eqString name "bot"

cMlfBottomTypeAtom :: ParseEnv -> [Token] -> [Token] -> CResult SType
cMlfBottomTypeAtom env tokens previous =
  case tokens of
    t : rest ->
      if isMlfBottomTypeToken (peSyntax env) (tokenText t)
        then COk SBottom rest tokens True
        else CErr "unexpected token" tokens previous False
    [] -> CErr "unexpected token" tokens previous False

cMlfBoundedTypeBinder :: String -> ParseEnv -> [Token] -> [Token] -> CResult (Flag, String, SType)
cMlfBoundedTypeBinder name env tokens previous =
  let bound flag sym e1 t1 p1 =
        case t1 of
          tSym : r2 ->
            if eqString (tokenText tSym) sym
              then case cType e1 r2 t1 of
                COk ty r3 p3 _ -> COk (flag, name, ty) r3 p3 True
                CErr msg et ep _ -> CErr msg et ep True
              else CErr ("unexpected " ++ (tokenText tSym ++ ("; expected " ++ sym))) t1 p1 False
          [] -> CErr ("unexpected end of input; expected " ++ sym) t1 p1 False
   in cChoice (bound Flexible ">=") (bound Rigid "=") env tokens previous

cExistentialAnnotation ::
  (ParseEnv -> [Token] -> [Token] -> CResult String) ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  CResult SAnnotation
cExistentialAnnotation varParser env tokens previous =
  let afterVars variables r1 p1 u1 =
        if length variables /= length (nubBy eqString variables)
          then CErr "duplicate existential variable" r1 p1 u1
          else case cType env r1 p1 of
            COk ty r2 p2 u2 -> COk (SAnnotation variables ty) r2 p2 (u1 || u2)
            CErr msg et ep u2 -> CErr msg et ep (u1 || u2)
   in case tokens of
        t : rest ->
          if eqString (tokenText t) "exists"
            then case cSome varParser env rest tokens of
              CErr msg et ep _ -> CErr msg et ep True
              COk vars r1 p1 _ ->
                case r1 of
                  tDot : r2 ->
                    if eqString (tokenText tDot) "."
                      then afterVars vars r2 r1 True
                      else CErr ("unexpected " ++ (tokenText tDot ++ "; expected .")) r1 p1 True
                  [] -> CErr "unexpected end of input; expected ." r1 p1 True
            else afterVars [] tokens previous False
        [] -> afterVars [] tokens previous False

cAnnotation :: ParseEnv -> [Token] -> [Token] -> CResult SAnnotation
cAnnotation env tokens previous =
  case peSyntax env of
    SharedHaskellV1 ->
      case cType env tokens previous of
        CErr msg et ep u -> CErr msg et ep u
        COk ty r p u ->
          case validateSharedScheme ty of
            Left err -> CErr err r p u
            Right () -> COk (SAnnotation [] ty) r p u
    MlfHaskellV1 -> cExistentialAnnotation cTypeVariable env tokens previous
    MetadataSyntax -> cExistentialAnnotation cIdentifier env tokens previous

annotation :: Parser SAnnotation
annotation = directToParser cAnnotation

cTypeVariable :: ParseEnv -> [Token] -> [Token] -> CResult String
cTypeVariable env tokens previous =
  case tokens of
    t : _ ->
      if isMlfReservedTypeWord (peSyntax env) (tokenText t)
        then CErr "unexpected token" tokens previous False
        else cLowerIdent env tokens previous
    [] -> cLowerIdent env tokens previous

typeVariable :: Parser String
typeVariable = directToParser cTypeVariable

-- Quick zero-allocation lookahead: can a `=>` context arrow appear at
-- top level before a type delimiter or `->`?
hasContextArrow :: [Token] -> Bool
hasContextArrow tokens =
  let go depth ts =
        case ts of
          [] -> False
          Token s _ _ _ _ : rest ->
            if eqString s "(" || eqString s "["
              then let d' = depth + 1 in seq d' (go d' rest)
              else
                if eqString s ")" || eqString s "]"
                  then if depth == 0 then False else let d' = depth - 1 in seq d' (go d' rest)
                  else
                    if depth == 0
                      then
                        if eqString s "=>"
                          then True
                          else
                            if eqString s "->"
                              || eqString s ";"
                              || eqString s "}"
                              || eqString s "="
                              || eqString s "|"
                              || eqString s ","
                              || eqString s "::"
                              || eqString s "where"
                              || eqString s "in"
                              || eqString s "of"
                              || eqString s "then"
                              || eqString s "else"
                              then False
                              else go 0 rest
                      else go depth rest
   in go 0 tokens

cTypeArrowChain :: ParseEnv -> [Token] -> [Token] -> CResult SType
cTypeArrowChain env tokens previous =
  let loop frames current cur curPrev used =
        case cur of
          t : rest ->
            if eqString (tokenText t) "->"
              then case cTypeApp env rest cur of
                CErr msg et ep _ -> CErr msg et ep True
                COk nextVal r2 p2 _ ->
                  let frames' = current : frames
                   in seq frames' (loop frames' nextVal r2 p2 True)
              else
                let res = foldlStrict (\right left -> SArrow left right) current frames
                 in seq res (COk res cur curPrev used)
          [] ->
            let res = foldlStrict (\right left -> SArrow left right) current frames
             in seq res (COk res cur curPrev used)
   in case cTypeApp env tokens previous of
        CErr msg et ep u -> CErr msg et ep u
        COk first r1 p1 u1 -> loop [] first r1 p1 u1

cTypeChoices :: ParseEnv -> [Token] -> [Token] -> CResult SType
cTypeChoices env tokens previous =
  let qualType e ts ps =
        case cContext e ts ps of
          CErr msg et ep u -> CErr msg et ep u
          COk ps1 r1 p1 u1 ->
            case cType e r1 p1 of
              COk body r2 p2 u2 -> COk (SQualified ps1 body) r2 p2 (u1 || u2)
              CErr msg et ep u2 -> CErr msg et ep (u1 || u2)
   in cChoice cQuantified (cChoice qualType cTypeArrowChain) env tokens previous

cType :: ParseEnv -> [Token] -> [Token] -> CResult SType
cType env tokens previous =
  case tokens of
    Token s _ _ _ _ : rest ->
      if eqString s "forall"
        then cQuantified env tokens previous
        else
          let len = stringLength s
              c0 = if len > 0 then stringCodeAt s 0 else (-1)
              mightBeContext =
                if eqString s "("
                  then case rest of
                    Token s2 _ _ _ _ : _ ->
                      let c2 = if stringLength s2 > 0 then stringCodeAt s2 0 else (-1)
                       in (((c2 >= 65 && c2 <= 90) || c2 >= 128) || eqString s2 "forall" || eqString s2 "(")
                            && hasContextArrow tokens
                    [] -> False
                  else ((c0 >= 65 && c0 <= 90) || c0 >= 128) && hasContextArrow tokens
           in if mightBeContext
                then case cContext env tokens previous of
                  COk ps1 r1 p1 u1 ->
                    case cType env r1 p1 of
                      COk body r2 p2 u2 -> COk (SQualified ps1 body) r2 p2 (u1 || u2)
                      CErr msg et ep u2 -> CErr msg et ep (u1 || u2)
                  CErr _ _ _ False ->
                    case cTypeArrowChain env tokens previous of
                      CErr _ _ _ False -> cTypeChoices env tokens previous
                      res -> res
                  CErr msg et ep True -> CErr msg et ep True
                else case cTypeArrowChain env tokens previous of
                  CErr _ _ _ False -> cTypeChoices env tokens previous
                  res -> res
    [] -> cTypeChoices env tokens previous

typ :: Parser SType
typ = directToParser cType

cQuantified :: ParseEnv -> [Token] -> [Token] -> CResult SType
cQuantified env tokens previous =
  let wrapBinders binders body = foldr (\(f, n, b) t -> SForall f n b t) body binders
      loop groups cur curPrev =
        case cur of
          t : rest ->
            if eqString (tokenText t) "forall"
              then case cSome cTypeBinder env rest cur of
                CErr msg et ep _ -> CErr msg et ep True
                COk binders r1 p1 _ ->
                  case r1 of
                    tDot : r2 ->
                      if eqString (tokenText tDot) "."
                        then
                          let parseBody =
                                case cType env r2 r1 of
                                  CErr msg et ep _ -> CErr msg et ep True
                                  COk body r3 p3 _ ->
                                    let res = foldlStrict (\b bs -> wrapBinders bs b) (wrapBinders binders body) groups
                                     in seq res (COk res r3 p3 True)
                           in case r2 of
                                tNext : _ ->
                                  if eqString (tokenText tNext) "forall"
                                    then
                                      let groups' = binders : groups
                                       in seq groups' (loop groups' r2 r1)
                                    else parseBody
                                [] -> parseBody
                        else CErr ("unexpected " ++ (tokenText tDot ++ "; expected .")) r1 p1 True
                    [] -> CErr "unexpected end of input; expected ." r1 p1 True
              else CErr ("unexpected " ++ (tokenText t ++ "; expected forall")) cur curPrev (not (null groups))
          [] -> CErr "unexpected end of input; expected forall" cur curPrev (not (null groups))
   in loop [] tokens previous

quantified :: Parser SType
quantified = directToParser cQuantified

cTypeBinder :: ParseEnv -> [Token] -> [Token] -> CResult (Flag, String, SType)
cTypeBinder env tokens previous =
  case peSyntax env of
    MetadataSyntax -> cMetadataTypeBinder env tokens previous
    syntax ->
      let plainVar =
            case cTypeVariable env tokens previous of
              COk name r p u -> COk (Flexible, name, SBottom) r p u
              CErr msg et ep u -> CErr msg et ep u
       in case tokens of
            t : _ ->
              if eqString (tokenText t) "("
                then
                  cParens
                    ( \e ts ps ->
                        case cTypeVariable e ts ps of
                          CErr msg et ep u -> CErr msg et ep u
                          COk name r1 p1 u1 ->
                            let kindBound e1 t1 p1' =
                                  case t1 of
                                    tCol : r2 ->
                                      if eqString (tokenText tCol) "::"
                                        then case cKindParser e1 r2 t1 of
                                          COk k r3 p3 _ -> COk (Flexible, name, case k of { Star -> SBottom; _ -> SBottomKind k }) r3 p3 True
                                          CErr msg et ep _ -> CErr msg et ep True
                                        else CErr ("unexpected " ++ (tokenText tCol ++ "; expected ::")) t1 p1' False
                                    [] -> CErr "unexpected end of input; expected ::" t1 p1' False
                                res =
                                  if allowsMlfTypeExtensions syntax
                                    then cChoice kindBound (cMlfBoundedTypeBinder name) e r1 p1
                                    else kindBound e r1 p1
                             in case res of
                                  COk val rEnd pEnd u2 -> COk val rEnd pEnd (u1 || u2)
                                  CErr msg et ep u2 -> CErr msg et ep (u1 || u2)
                    )
                    env
                    tokens
                    previous
                else plainVar
            [] -> plainVar

cMetadataTypeBinder :: ParseEnv -> [Token] -> [Token] -> CResult (Flag, String, SType)
cMetadataTypeBinder = parserToDirect metadataTypeBinder

metadataTypeBinder :: Parser (Flag, String, SType)
metadataTypeBinder =
  pChoice
    ( pParens
        ( do
            name <- identifier
            bound <-
              pOptional
                ( pChoice
                    ( pMap
                        ( \k ->
                            ( Flexible,
                              case k of
                                Star -> SBottom
                                _ -> SBottomKind k
                            )
                        )
                        (pThen annotationSymbol kindParser)
                    )
                    ( do
                        flag <-
                          pChoice
                            (pMap (\_ -> Flexible) (pChoice (pToken ">=") (pToken ">")))
                            (pMap (\_ -> Rigid) (pToken "="))
                        ty <- typ
                        pPure (flag, ty)
                    )
                )
            pPure
              ( case bound of
                  Nothing -> (Flexible, name, SBottom)
                  Just (flag, ty) -> (flag, name, ty)
              )
        )
    )
    (pMap (\name -> (Flexible, name, SBottom)) identifier)

cTypeApp :: ParseEnv -> [Token] -> [Token] -> CResult SType
cTypeApp env tokens previous =
  let loop first revArgs cur curPrev used =
        case cur of
          [] -> COk (D.applySTypeArgs first (reverse revArgs)) cur curPrev used
          Token s _ _ _ _ : _ ->
            if eqString s "->"
              || eqString s "=>"
              || eqString s ")"
              || eqString s "]"
              || eqString s ","
              || eqString s ";"
              || eqString s "}"
              || eqString s "="
              || eqString s "|"
              || eqString s "where"
              || eqString s "in"
              || eqString s "then"
              || eqString s "else"
              || eqString s "of"
              then COk (D.applySTypeArgs first (reverse revArgs)) cur curPrev used
              else case cTypeAtom env cur curPrev of
                COk arg r1 p1 step ->
                  let nextArgs = arg : revArgs
                      used' = used || step
                   in seq nextArgs (seq used' (loop first nextArgs r1 p1 used'))
                CErr msg et ep True -> CErr msg et ep True
                CErr _ _ _ False -> COk (D.applySTypeArgs first (reverse revArgs)) cur curPrev used
   in case cTypeAtom env tokens previous of
        CErr msg et ep u -> CErr msg et ep u
        COk first r1 p1 u1 -> loop first [] r1 p1 u1

applyType :: SType -> SType -> SType
applyType = D.applySType

cTypeAtom :: ParseEnv -> [Token] -> [Token] -> CResult SType
cTypeAtom env tokens previous =
  case peSyntax env of
    MetadataSyntax ->
      let metaBuiltin e ts ps =
            case cTry cMetadataBuiltinName e ts ps of
              COk name r p u -> COk (SCon name []) r p u
              CErr msg et ep u -> CErr msg et ep u
       in cChoice metaBuiltin cMetadataTypeAtom env tokens previous
    syntax ->
      case tokens of
        Token s _ _ _ _ : rest ->
          let len = stringLength s
              c0 = if len > 0 then stringCodeAt s 0 else (-1)
           in if eqString s "("
                then cSourceTupleTypeAtom env tokens previous
                else
                  if eqString s "["
                    then cSourceListTypeAtom env tokens previous
                    else
                      if isMlfBottomTypeToken syntax s
                        then COk SBottom rest tokens True
                        else
                          if c0 >= 97 && c0 <= 122
                            then case cTypeVariable env tokens previous of
                              COk v r p u -> COk (STVar v) r p u
                              CErr _ _ _ False -> cOrdinaryTypeAtomChoices env tokens previous
                              CErr msg et ep True -> CErr msg et ep True
                            else
                              if c0 >= 65 && c0 <= 90
                                then case cUpperReference env tokens previous of
                                  COk n r p u -> COk (SCon (sharedSourceName n) []) r p u
                                  CErr _ _ _ False -> cOrdinaryTypeAtomChoices env tokens previous
                                  CErr msg et ep True -> CErr msg et ep True
                                else cOrdinaryTypeAtomChoices env tokens previous
        [] -> cOrdinaryTypeAtomChoices env tokens previous

cOrdinaryTypeAtomChoices :: ParseEnv -> [Token] -> [Token] -> CResult SType
cOrdinaryTypeAtomChoices env tokens previous =
  let varCase e ts ps =
        case cTypeVariable e ts ps of
          COk v r p u -> COk (STVar v) r p u
          CErr msg et ep u -> CErr msg et ep u
      conCase e ts ps =
        case cUpperReference e ts ps of
          COk n r p u -> COk (SCon (sharedSourceName n) []) r p u
          CErr msg et ep u -> CErr msg et ep u
   in cChoice
        cSourceTupleTypeAtom
        (cChoice cSourceListTypeAtom (cChoice cMlfBottomTypeAtom (cChoice varCase conCase)))
        env
        tokens
        previous

cMetadataTypeAtom :: ParseEnv -> [Token] -> [Token] -> CResult SType
cMetadataTypeAtom env tokens previous =
  let botCase e ts ps =
        case ts of
          t : r ->
            if eqString (tokenText t) "bot" || eqString (tokenText t) "⊥"
              then case r of
                tOpen : _ ->
                  if eqString (tokenText tOpen) "["
                    then case cDelimited "[" "]" cKindParser e r ts of
                      COk k r1 p1 _ -> COk (SBottomKind k) r1 p1 True
                      CErr msg et ep _ -> CErr msg et ep True
                    else COk SBottom r ts True
                [] -> COk SBottom r ts True
              else CErr ("unexpected " ++ (tokenText t ++ "; expected ⊥")) ts ps False
          [] -> CErr "unexpected end of input; expected ⊥" ts ps False
      varCase e ts ps =
        case cLowerIdent e ts ps of
          COk v r p u -> COk (STVar v) r p u
          CErr msg et ep u -> CErr msg et ep u
      conCase e ts ps =
        case cUpperReference e ts ps of
          COk n r p u -> COk (SCon n []) r p u
          CErr msg et ep u -> CErr msg et ep u
   in cChoice cSourceTupleTypeAtom (cChoice cSourceListTypeAtom (cChoice botCase (cChoice varCase conCase))) env tokens previous

typeAtom :: Parser SType
typeAtom = directToParser cTypeAtom

cSourceTupleTypeAtom :: ParseEnv -> [Token] -> [Token] -> CResult SType
cSourceTupleTypeAtom =
  cParens
    ( \env tokens previous ->
        let parseItems =
              case cCollectionItems ")" cType env tokens previous of
                CErr msg et ep u -> CErr msg et ep u
                COk items r p u ->
                  case sourceTupleValueEither (SCon "()" []) SCon items of
                    Left err -> CErr err r p u
                    Right val -> COk val r p u
         in case tokens of
              t : r0 ->
                if eqString (tokenText t) "->"
                  then COk (SCon "->" []) r0 tokens True
                  else
                    if eqString (tokenText t) ","
                      then
                        let countCommas n cur curPrev =
                              case cur of
                                tc : r ->
                                  if eqString (tokenText tc) ","
                                    then
                                      let n' = n + 1
                                       in seq n' (countCommas n' r cur)
                                    else case sourceTupleNameEither (1 + n) of
                                      Right name -> COk (SCon name []) cur curPrev True
                                      Left err -> CErr err cur curPrev True
                                [] ->
                                  case sourceTupleNameEither (1 + n) of
                                    Right name -> COk (SCon name []) cur curPrev True
                                    Left err -> CErr err cur curPrev True
                         in countCommas 0 tokens previous
                      else parseItems
              [] -> parseItems
    )

cSourceListTypeAtom :: ParseEnv -> [Token] -> [Token] -> CResult SType
cSourceListTypeAtom =
  cDelimited
    "["
    "]"
    ( \env tokens previous ->
        let parseElem =
              case cType env tokens previous of
                COk ty r p u -> COk (SCon "[]" [ty]) r p u
                CErr msg et ep u -> CErr msg et ep u
         in case tokens of
              t : _ ->
                if eqString (tokenText t) "]"
                  then COk (SCon "[]" []) tokens previous False
                  else parseElem
              [] -> parseElem
    )

-- Reserved Boolean spellings are parsed in declarations so semantic validation
-- can report the same inference rejection as the maintained seed compiler.
declarationIdentifier :: Parser String
declarationIdentifier =
  pChoices [upperIdentifier, pToken "True", pToken "False"]

fieldWithStrict :: Parser (Bool, Field)
fieldWithStrict =
  do
    strict <- pOption False (pMap (\_ -> True) (pToken "!"))
    field <- fieldAtom
    pPure (strict, field)

recordFieldDeclGroup :: Bool -> Parser [(String, Bool, Field)]
recordFieldDeclGroup allowStrict =
  do
    names <- pSepBy1 lowerIdentifier (pToken ",")
    annotationSymbol
    strict <- pOption False (pMap (\_ -> True) (pToken "!"))
    when
      (strict && not allowStrict)
      (pFail "strictness annotations are not allowed in newtype declarations")
    ty <- if strict then fieldAtom else fieldType
    pPure (map (\n -> (n, strict, ty)) names)

dataDeclaration :: Parser (DataDecl, [SInstanceDecl], [(String, [Bool])], [RecordFieldDecl])
dataDeclaration =
  do
    pToken "data"
    name <- declarationIdentifier
    parameters <- pMany parameter
    state <- pState
    let next = tokenText (stateToken state)
    if elem eqString next reservedWords
      then pFail ("unexpected reserved word " ++ next)
      else pPure ()
    pToken "="
    constructorRows <-
      pSepBy1
        ( do
            n <- declarationIdentifier
            let positionalFields = do
                  fields <- pMany fieldWithStrict
                  let bits = map fst fields
                      strictEntry = if any (\b -> b) bits then [(n, bits)] else []
                  pPure (ConstructorDecl n (map snd fields), strictEntry, [])
            pChoice
              ( do
                  pExplicitOpenBrace
                  groups <- pSepBy (recordFieldDeclGroup True) (pToken ",")
                  pToken "}"
                  let entries = concat groups
                      fnames = map (\(f, _, _) -> f) entries
                      bits = map (\(_, s, _) -> s) entries
                      fields = map (\(_, _, t) -> t) entries
                      strictEntry = if any (\b -> b) bits then [(n, bits)] else []
                      recEntry = [RecordFieldDecl name n fnames]
                  if length fnames == Set.size (Set.fromList compareString fnames)
                    then pPure (ConstructorDecl n fields, strictEntry, recEntry)
                    else pFail ("duplicate record field in constructor " ++ n)
              )
              positionalFields
        )
        (pToken "|")
    let constructors = map (\(c, _, _) -> c) constructorRows
        strictFields = concatMap (\(_, s, _) -> s) constructorRows
        recordFields = concatMap (\(_, _, r) -> r) constructorRows
    (derivedNames, via) <- pOption ([], Nothing) derivingViaClause
    when (isJust via) (pFail "deriving via requires a newtype declaration")
    sharedSyntax <- pMap isSharedSyntax pSourceSyntax
    let decl =
          if all
            ( \(_, k) ->
                case k of
                  Star -> True
                  _ -> False
            )
            parameters
            then DataDecl name (map (\(n, _) -> n) parameters) constructors
            else DataDeclK name parameters constructors
    derived <- pEither (buildDerivedInstances sharedSyntax name parameters constructors recordFields derivedNames)
    pPure (decl, derived, strictFields, recordFields)

newtypeDeclaration :: Parser (DataDecl, [SInstanceDecl], (String, String), [RecordFieldDecl])
newtypeDeclaration =
  do
    pToken "newtype"
    name <- declarationIdentifier
    parameters <- pMany parameter
    state <- pState
    let next = tokenText (stateToken state)
    if elem eqString next reservedWords
      then pFail ("unexpected reserved word " ++ next)
      else pPure ()
    pToken "="
    ctor <- declarationIdentifier
    (field, recordFields) <-
      pChoice
        ( do
            pExplicitOpenBrace
            groups <- pSepBy (recordFieldDeclGroup False) (pToken ",")
            pToken "}"
            case concat groups of
              [(fname, _, fty)] ->
                pPure (fty, [RecordFieldDecl name ctor [fname]])
              _ -> pFail "newtype record constructor requires exactly one field"
        )
        ( do
            bang <- pOptional (pToken "!")
            when (isJust bang) (pFail "strictness annotations are not allowed in newtype declarations")
            f <- pChoice fieldAtom (pFail "newtype constructor requires exactly one field")
            pPure (f, [])
        )
    pChoice
      (pLook (pChoices [pToken "deriving", pToken ";", pToken "}"]))
      (pFail "newtype declarations must have exactly one constructor with one field")
    syntax <- pSourceSyntax
    clauses <- if isMlfHaskellSyntax syntax then pMany derivingViaClause else pOption [] (pMap singleton derivingViaClause)
    let stock = concatMap (\(cs, via) -> if isJust via then [] else cs) clauses
        vias = concatMap (\(cs, via) -> maybe [] (\ty -> map (\cls -> (cls, ty)) cs) via) clauses
        constructors = [ConstructorDecl ctor [field]]
        decl =
          if all
            ( \(_, k) ->
                case k of
                  Star -> True
                  _ -> False
            )
            parameters
            then DataDecl name (map (\(n, _) -> n) parameters) constructors
            else DataDeclK name parameters constructors
    derived <- pEither (buildDerivedInstances (isSharedSyntax syntax) name parameters constructors recordFields stock)
    pPure (decl, append derived (map (attachedVia name parameters field) vias), (name, ctor), recordFields)

-- The stock parser is optional. It deliberately leaves a trailing
-- via clause for its caller (or the end-of-input check).
derivingClause :: Parser [String]
derivingClause = pOption [] derivingClassNames

derivingClassNames :: Parser [String]
derivingClassNames = do
  pToken "deriving"
  pChoice (pParens (pSepBy upperReference (pToken ","))) (pMap singleton upperReference)

derivingViaClause :: Parser ([String], Maybe SType)
derivingViaClause = do
  classes <- derivingClassNames
  via <-
    pOptional
      ( do
          pToken "via"
          syntax <- pSourceSyntax
          unless (isMlfHaskellSyntax syntax) (pFail "deriving via is outside shared-haskell-v1")
          when (null classes) (pFail "deriving via requires a class")
          directToParser cTypeApp
      )
  pPure (classes, via)

-- Only drop trailing parameters passed through to the field in order.
-- The resolved, substituted representation is checked before lowering.
attachedVia :: String -> [(String, Kind)] -> Field -> (String, SType) -> SInstanceDecl
attachedVia name params field (cls, via) =
  let free = freeTypeNames [] via
      trim rev remaining = case (rev, remaining) of
        ((v, _) : more, Parameter a : rest) ->
          if eqString a v && not (elem eqString v free) then trim more rest else reverse rev
        _ -> reverse rev
      args = case D.collectFieldSpine field [] of
        (Applied _ xs, ys) -> append xs ys
        (Function a b, ys) -> a : b : ys
        (_, ys) -> ys
      kept = trim (reverse params) (reverse args)
      -- Only attached clauses infer a context. A written standalone
      -- context must pass the ordinary instance checks unchanged.
      context = if null free then [] else [SPredicate "$MLF.Derived" [], SPredicate cls [via]]
   in SInstanceDecl kept (Surface.viaOrigin via : context) cls [SCon name (map (\p -> STVar (fst p)) kept)] []

buildDerivedInstances ::
  Bool ->
  String ->
  [(String, Kind)] ->
  [ConstructorDecl] ->
  [RecordFieldDecl] ->
  [String] ->
  Either String [SInstanceDecl]
buildDerivedInstances sharedSyntax name parameters constructors recordFields classes =
  case classes of
    [] -> Right []
    _ ->
      let normalize cls =
            let leaf = referenceLeaf cls
             in if (eqString leaf "Eq" || (eqString leaf "Ord" || eqString leaf "Show"))
                  then
                    let classRef =
                          if not sharedSyntax && (eqString cls leaf || eqString cls ("MLF.Primitive." ++ leaf))
                            then "$MLF.Primitive." ++ leaf
                            else "$MLF.Deriving." ++ cls
                     in Right (leaf, classRef)
                  else Left ("deriving supports Eq, Ord, and Show; unsupported class: " ++ cls)
          checkUnique seen rest =
            case rest of
              [] -> Right ()
              (cls, _) : more ->
                if Set.member compareString cls seen
                  then Left ("duplicate derived class: " ++ cls)
                  else checkUnique (Set.insert compareString cls seen) more
          recordMap =
            M.fromList
              compareString
              (map (\(RecordFieldDecl _ ctor fields) -> (ctor, fields)) recordFields)
          buildOne (leaf, classRef) =
            if eqString leaf "Eq"
              then deriveEqInstance classRef name parameters constructors
              else
                if eqString leaf "Ord"
                  then deriveOrdInstance classRef name parameters constructors
                  else deriveShowInstance classRef name parameters constructors recordMap
       in do
            normalized <- traverseEither normalize classes
            checkUnique Set.empty normalized
            traverseEither buildOne normalized

fieldToDerivedSType :: String -> Map String Kind -> Field -> Either String SType
fieldToDerivedSType cls kinds field =
  case field of
    Parameter n ->
      case M.lookup compareString n kinds of
        Just Star -> Right (STVar n)
        Nothing -> Right (STVar n)
        Just _ -> Left ("cannot derive " ++ (cls ++ (" for higher-kinded type parameter: " ++ n)))
    Applied ctor fields -> mapEither (SCon ctor) (traverseEither (fieldToDerivedSType cls kinds) fields)
    Application f a ->
      do
        left <- fieldToDerivedSType cls kinds f
        right <- fieldToDerivedSType cls kinds a
        Right (STypeApp left right)
    Function _ _ -> Left ("cannot derive " ++ (cls ++ " for datatype with function or quantified field"))
    Quantified _ _ _ -> Left ("cannot derive " ++ (cls ++ " for datatype with function or quantified field"))

derivedContextPredicates ::
  String ->
  [(String, Kind)] ->
  [ConstructorDecl] ->
  Either String [SPredicate]
derivedContextPredicates cls parameters constructors =
  let kinds = M.fromList compareString parameters
      allFields = concatMap (\(ConstructorDecl _ fields) -> fields) constructors
      tag = "$MLF.Primitive." ++ cls
   in mapEither
        (\tys -> SPredicate "$MLF.Derived" [] : map (\ty -> SPredicate tag [ty]) tys)
        (traverseEither (fieldToDerivedSType cls kinds) allFields)

deriveEqInstance ::
  String ->
  String ->
  [(String, Kind)] ->
  [ConstructorDecl] ->
  Either String SInstanceDecl
deriveEqInstance classRef name parameters constructors =
  do
    contextPreds <- derivedContextPredicates "Eq" parameters constructors
    let headType = SCon name (map (\(param, _) -> STVar param) parameters)
        method = derivedEqMethod constructors
    Right
      ( SInstanceDecl
          parameters
          contextPreds
          classRef
          [headType]
          [("==", method)]
      )

derivedEqMethod :: [ConstructorDecl] -> SExpr
derivedEqMethod constructors =
  let single = length constructors == 1
      branch (ConstructorDecl ctor fields) =
        let arity = length fields
            indices = if arity == 0 then [] else range 0 (arity - 1)
            leftVars = map (\i -> "$eqL" ++ showInt i) indices
            rightVars = map (\i -> "$eqR" ++ showInt i) indices
            matchRight =
              SAlternative
                (SConstructorPattern ctor (map Just rightVars))
                (derivedEqFields (zip leftVars rightVars))
            rightArms =
              if single
                then [matchRight]
                else [matchRight, SAlternative (SDefaultPattern Nothing) (SBoolLit False)]
         in SAlternative
              (SConstructorPattern ctor (map Just leftVars))
              (SCase (SVar "$eqRight") rightArms)
   in SLam "$eqLeft" Nothing (SLam "$eqRight" Nothing (SCase (SVar "$eqLeft") (map branch constructors)))

derivedEqFields :: [(String, String)] -> SExpr
derivedEqFields pairs =
  case pairs of
    [] -> SBoolLit True
    [(l, r)] -> SApp (SApp (SVar "$MLF.Primitive.==") (SVar l)) (SVar r)
    (l, r) : rest ->
      SApp
        ( SApp
            ( SApp
                (SPrimitive PIfThenElse)
                (SApp (SApp (SVar "$MLF.Primitive.==") (SVar l)) (SVar r))
            )
            (derivedEqFields rest)
        )
        (SBoolLit False)

deriveOrdInstance ::
  String ->
  String ->
  [(String, Kind)] ->
  [ConstructorDecl] ->
  Either String SInstanceDecl
deriveOrdInstance classRef name parameters constructors =
  do
    contextPreds <- derivedContextPredicates "Ord" parameters constructors
    let headType = SCon name (map (\(param, _) -> STVar param) parameters)
        method = derivedOrdMethod constructors
    Right
      ( SInstanceDecl
          parameters
          contextPreds
          classRef
          [headType]
          [("compare", method)]
      )

derivedOrdMethod :: [ConstructorDecl] -> SExpr
derivedOrdMethod constructors =
  let count = length constructors
      indexed = if count == 0 then [] else zip (range 0 (count - 1)) constructors
      tagFn =
        SLam
          "$ordVal"
          Nothing
          ( SCase
              (SVar "$ordVal")
              ( map
                  ( \(idx, ConstructorDecl ctor fields) ->
                      SAlternative (SConstructorPattern ctor (replicate (length fields) Nothing)) (SIntLit idx)
                  )
                  indexed
              )
          )
      branch (idx, ConstructorDecl ctor fields) =
        let arity = length fields
            indices = if arity == 0 then [] else range 0 (arity - 1)
            leftVars = map (\i -> "$ordL" ++ showInt i) indices
            rightVars = map (\i -> "$ordR" ++ showInt i) indices
            matchRight =
              SAlternative
                (SConstructorPattern ctor (map Just rightVars))
                (derivedOrdFields (zip leftVars rightVars))
            mismatchExpr =
              if idx == 0
                then SConstructor "$MLF.Primitive.LT"
                else
                  if idx == count - 1
                    then SConstructor "$MLF.Primitive.GT"
                    else
                      SApp
                        ( SApp
                            ( SApp
                                (SPrimitive PIfThenElse)
                                ( SApp
                                    (SApp (SPrimitive PLtInt) (SIntLit idx))
                                    (SApp (SVar "$ordTag") (SVar "$ordRight"))
                                )
                            )
                            (SConstructor "$MLF.Primitive.LT")
                        )
                        (SConstructor "$MLF.Primitive.GT")
            rightArms =
              if count == 1
                then [matchRight]
                else [matchRight, SAlternative (SDefaultPattern Nothing) mismatchExpr]
         in SAlternative
              (SConstructorPattern ctor (map Just leftVars))
              (SCase (SVar "$ordRight") rightArms)
      body = SCase (SVar "$ordLeft") (map branch indexed)
      wrapped = if count >= 3 then SLet "$ordTag" tagFn body else body
   in SLam "$ordLeft" Nothing (SLam "$ordRight" Nothing wrapped)

derivedOrdFields :: [(String, String)] -> SExpr
derivedOrdFields pairs =
  case pairs of
    [] -> SConstructor "$MLF.Primitive.EQ"
    [(l, r)] -> SApp (SApp (SVar "$MLF.Primitive.compare") (SVar l)) (SVar r)
    (l, r) : rest ->
      SCase
        (SApp (SApp (SVar "$MLF.Primitive.compare") (SVar l)) (SVar r))
        [SAlternative (SConstructorPattern "$MLF.Primitive.EQ" []) (derivedOrdFields rest), SAlternative (SDefaultPattern (Just "$ordStep")) (SVar "$ordStep")]

derivedConsChar :: Int -> SExpr -> SExpr
derivedConsChar code rest = SApp (SApp (SConstructor ":") (SApp (SPrimitive PCharFromCode) (SIntLit code))) rest

derivedPrependChars :: String -> SExpr -> SExpr
derivedPrependChars text rest =
  let go i acc =
        if i < 0
          then acc
          else go (i - 1) (derivedConsChar (stringCodeAt text i) acc)
   in go (stringLength text - 1) rest

deriveShowInstance ::
  String ->
  String ->
  [(String, Kind)] ->
  [ConstructorDecl] ->
  Map String [String] ->
  Either String SInstanceDecl
deriveShowInstance classRef name parameters constructors recordMap =
  do
    contextPreds <- derivedContextPredicates "Show" parameters constructors
    let headType = SCon name (map (\(param, _) -> STVar param) parameters)
        method = derivedShowMethod constructors recordMap
    Right
      ( SInstanceDecl
          parameters
          contextPreds
          classRef
          [headType]
          [("showsPrec", method)]
      )

derivedShowMethod :: [ConstructorDecl] -> Map String [String] -> SExpr
derivedShowMethod constructors recordMap =
  let hasNonNullary = any (\(ConstructorDecl _ fields) -> not (null fields)) constructors
      showParenFn =
        SLam
          "$showCond"
          Nothing
          ( SLam
              "$showBody"
              Nothing
              ( SLam
                  "$showTail"
                  Nothing
                  ( SApp
                      ( SApp
                          (SApp (SPrimitive PIfThenElse) (SVar "$showCond"))
                          (derivedConsChar 40 (SApp (SVar "$showBody") (derivedConsChar 41 (SVar "$showTail"))))
                      )
                      (SApp (SVar "$showBody") (SVar "$showTail"))
                  )
              )
          )
      showPosFields vars endExpr =
        case vars of
          [] -> endExpr
          v : rest ->
            derivedConsChar
              32
              ( SApp
                  (SApp (SApp (SVar "$MLF.Primitive.showsPrec") (SIntLit 11)) (SVar v))
                  (showPosFields rest endExpr)
              )
      showRecFields first pairs endExpr =
        case pairs of
          [] -> derivedPrependChars "}" endExpr
          (fname, v) : rest ->
            let prefix = if first then fname ++ " = " else ", " ++ (fname ++ " = ")
             in derivedPrependChars
                  prefix
                  ( SApp
                      (SApp (SApp (SVar "$MLF.Primitive.showsPrec") (SIntLit 0)) (SVar v))
                      (showRecFields False rest endExpr)
                  )
      branch (ConstructorDecl ctor fields) =
        let arity = length fields
            indices = if arity == 0 then [] else range 0 (arity - 1)
            vars = map (\i -> "$showF" ++ showInt i) indices
            rhs =
              if arity == 0
                then derivedPrependChars ctor (SVar "$showRest")
                else
                  let inner =
                        case M.lookup compareString ctor recordMap of
                          Just fnames ->
                            if length fnames == arity
                              then derivedPrependChars (ctor ++ " {") (showRecFields True (zip fnames vars) (SVar "$showOut"))
                              else derivedPrependChars ctor (showPosFields vars (SVar "$showOut"))
                          Nothing -> derivedPrependChars ctor (showPosFields vars (SVar "$showOut"))
                   in SApp
                        ( SApp
                            (SApp (SVar "$showParen") (SApp (SApp (SPrimitive PLtInt) (SIntLit 10)) (SVar "$showPrec")))
                            (SLam "$showOut" Nothing inner)
                        )
                        (SVar "$showRest")
         in SAlternative (SConstructorPattern ctor (map Just vars)) rhs
      body = SCase (SVar "$showVal") (map branch constructors)
      wrapped = if hasNonNullary then SLet "$showParen" showParenFn body else body
   in SLam "$showPrec" Nothing (SLam "$showVal" Nothing (SLam "$showRest" Nothing wrapped))

data FieldParseStep
  = FPQuant [(String, Kind)]
  | FPArrow Field

foldFieldParseSteps :: Field -> [FieldParseStep] -> Field
foldFieldParseSteps acc steps =
  case steps of
    [] -> acc
    step : rest ->
      let acc1 =
            case step of
              FPQuant binders -> foldlStrict (\body (n, k) -> Quantified n k body) acc (reverse binders)
              FPArrow lhs -> Function lhs acc
       in seq acc1 (foldFieldParseSteps acc1 rest)

fieldType :: Parser Field
fieldType =
  let forallHeader =
        do
          pToken "forall"
          binders <- pSome parameter
          pToken "."
          pPure binders
      arrowToken = pToken "->"
      loop steps state consumed =
        case pRun forallHeader state of
          PSuccess binders next _ ->
            let steps1 = FPQuant binders : steps
             in seq steps1 (loop steps1 next True)
          PFailure message end True -> PFailure message end True
          PFailure _ _ False ->
            case pRun fieldApplication state of
              PFailure message end used -> PFailure message end (consumed || used)
              PSuccess lhs afterLhs usedLhs ->
                let consumed1 = consumed || usedLhs
                 in case pRun arrowToken afterLhs of
                      PFailure _ _ False ->
                        PSuccess (foldFieldParseSteps lhs steps) afterLhs consumed1
                      PFailure message end True -> PFailure message end True
                      PSuccess _ afterArrow _ ->
                        let steps1 = FPArrow lhs : steps
                         in seq steps1 (loop steps1 afterArrow True)
   in Parser (\state -> loop [] state False)

fieldApplication :: Parser Field
fieldApplication =
  pMap
    ( \fields ->
        case fields of
          [] -> Parameter ""
          first : rest -> D.applyFieldArgs first rest
    )
    (pSome fieldAtom)

applyField :: Field -> Field -> Field
applyField f a = D.applyFieldArgs f [a]

fieldAtom :: Parser Field
fieldAtom =
  sourceOrMetadata
    (pChoice (pTry (pMap (\name -> Applied name []) metadataBuiltinName)) ordinaryFieldAtom)
    (metadataAtom (\name -> Applied name []) ordinaryFieldAtom)

ordinaryFieldAtom :: Parser Field
ordinaryFieldAtom =
  sourceOrMetadata
    ( pChoices
        [ pTry (pParens (pThen (pToken "->") (pPure (Applied "->" [])))),
          pParens
            ( pBind
                (collectionItems ")" fieldType)
                (sourceTupleValue (Applied "()" []) Applied)
            ),
          pMap
            (\ty -> Applied "[]" [ty])
            (pThen (pToken "[") (pBefore fieldType (pToken "]"))),
          pMap (\n -> Applied (sharedSourceName n) []) upperReference,
          pMap Parameter typeVariable
        ]
    )
    metadataFieldAtom

metadataFieldAtom :: Parser Field
metadataFieldAtom =
  pChoices
    [ pTry (pParens (pThen (pToken "->") (pPure (Applied "->" [])))),
      pParens (pBind (collectionItems ")" fieldType) (sourceTupleValue (Applied "()" []) Applied)),
      pMap
        (\ty -> Applied "[]" [ty])
        (pThen (pToken "[") (pBefore fieldType (pToken "]"))),
      pMap (\n -> Applied n []) upperReference,
      pMap Parameter lowerIdentifier
    ]

sharedOrdinaryLegacyWords :: [String]
sharedOrdinaryLegacyWords = mlfTypeExtensionWords

sharedReservedWords :: [String]
sharedReservedWords =
  ["type", "newtype", "deriving", "default", "infix", "infixl", "infixr", "foreign"]

referenceLeaf :: String -> String
referenceLeaf name = referenceLeafAt name (stringLength name - 1)

referenceLeafAt :: String -> Int -> String
referenceLeafAt name i =
  if (i < 0)
    then name
    else
      if (stringCodeAt name i == 46)
        then stringSlice name (i + 1) ((stringLength name - i) - 1)
        else referenceLeafAt name (i - 1)

validateSharedOperator :: String -> Either String ()
validateSharedOperator name =
  let leaf = operatorLeaf name
   in if mlfValueOperator leaf && not (Set.member compareString leaf sharedOperatorSet)
        then Left ("operator is outside shared-haskell-v1: " ++ name)
        else Right ()

validateSharedBinding :: String -> Either String ()
validateSharedBinding = validateSharedOperator

-- Dual-host portability validators for shared-haskell-v1: reject the four
-- MLF-only type/annotation extensions (existential annotations, bounded/rigid
-- quantifiers, bottom type, impredicative/qualified type arguments, and typed
-- variable patterns) plus Haskell 2010 features excluded from compiler crates.
validateSharedAnnotation :: SAnnotation -> Either String ()
validateSharedAnnotation (SAnnotation variables ty) = do
  unless (null variables) (Left "existential annotations are outside shared-haskell-v1")
  validateSharedScheme ty

validateSharedScheme :: SType -> Either String ()
validateSharedScheme ty =
  do
    unless
      (null (freeTypeNames [] ty))
      (Left "shared signatures require explicit forall for every free type variable")
    validateSharedType True ty

validateSharedType :: Bool -> SType -> Either String ()
validateSharedType outer ty =
  case ty of
    SForall flag name bound body ->
      do
        case flag of
          Rigid -> Left "rigid quantifiers are outside shared-haskell-v1"
          Flexible -> Right ()
        case bound of
          SBottom -> Right ()
          SBottomKind _ -> Right ()
          _ -> Left "bounded quantifiers are outside shared-haskell-v1"
        validateSharedType outer body
    SQualified predicates body ->
      do
        unless outer (Left "nested qualified types are outside shared-haskell-v1")
        mapM_ validateSharedSuperclassPredicate predicates
        validateSharedType False body
    SArrow a b ->
      do
        validateSharedType False a
        validateSharedType False b
    SCon _ arguments -> mapM_ validateSharedMonotype arguments
    STypeApp _ _ -> case D.collectSTypeSpine ty [] of
      (hd, args) -> do
        validateSharedType False hd
        mapM_ validateSharedMonotype args
    STVar _ -> Right ()
    _ -> Left "bottom types are outside shared-haskell-v1"

validateSharedAtomicPredicate :: SPredicate -> Either String ()
validateSharedAtomicPredicate pred =
  case pred of
    SPredicate _ arguments -> mapM_ validateSharedMonotype arguments
    SQuantifiedPredicate _ _ _ _ -> Left "quantified constraints are not supported in instance contexts"

validateSharedSuperclassPredicate :: SPredicate -> Either String ()
validateSharedSuperclassPredicate pred =
  case pred of
    SPredicate _ arguments -> mapM_ validateSharedMonotype arguments
    SQuantifiedPredicate vars ctx _ arguments -> do
      checkQuantifiedWidth vars ctx
      mapM_
        ( \premise -> case premise of
            SPredicate _ pArgs -> mapM_ validateSharedMonotype pArgs
            SQuantifiedPredicate _ _ _ _ -> Left "nested quantified constraints are not supported"
        )
        ctx
      mapM_ validateSharedMonotype arguments

validateSharedMonotype :: SType -> Either String ()
validateSharedMonotype ty =
  case ty of
    SForall _ _ _ _ -> Left "impredicative type arguments are outside shared-haskell-v1"
    SQualified _ _ -> Left "qualified type arguments are outside shared-haskell-v1"
    SArrow a b ->
      do
        validateSharedMonotype a
        validateSharedMonotype b
    STypeApp _ _ -> case D.collectSTypeSpine ty [] of
      (hd, args) -> do
        validateSharedMonotype hd
        mapM_ validateSharedMonotype args
    SCon _ arguments -> mapM_ validateSharedMonotype arguments
    STVar _ -> Right ()
    _ -> Left "bottom types are outside shared-haskell-v1"

validateSharedModule :: SourceModule -> Either String ()
validateSharedModule source =
  do
    validateSharedModuleSyntax source
    case source of
      SourceModule _ _ _ _ _ _ _ values _ _ _ -> do
        Surface.bindValues values (SConstructor "()")
        Right ()

sharedFrontendDeclsAllowed :: SourceFrontendDecls -> Bool
sharedFrontendDeclsAllowed decls =
  case decls of
    -- Positional newtypes and strict data fields share the ordinary datatype checks.
    SourceFrontendDecls [] [] _ _ [] [] [] False -> True
    _ -> False

validateSharedModuleSyntax :: SourceModule -> Either String ()
validateSharedModuleSyntax (SourceModule file name exports imports datatypes classes instances values body _ frontendDecls) =
  do
    unless
      (isJust name && not (isJust body))
      (Left (file ++ ": shared source requires a named declaration-only module"))
    unless
      (sharedFrontendDeclsAllowed frontendDecls)
      (Left (file ++ ": mlf-haskell-v1 frontend declarations are outside shared-haskell-v1"))
    mapM_ validateSharedImport imports
    case exports of
      Nothing -> Right ()
      Just items -> mapM_ validateSharedExport items
    mapM_ validateSharedDatatype datatypes
    mapM_
      ( \(n, _, expression) ->
          do
            validateSharedBinding n
            validateSharedExpression expression
      )
      values
    mapM_
      ( \(SClassDecl _ parameters supers methods) ->
          do
            mapM_ validateSharedSuperclassPredicate supers
            mapM_
              ( \(n, ty) ->
                  do
                    validateSharedBinding n
                    validateSharedType False ty
                    unless
                      (null (freeTypeNames (map fst parameters) ty))
                      (Left "unbound type variable in shared class method")
              )
              methods
      )
      classes
    mapM_
      ( \(SInstanceDecl _ context _ head methods) ->
          do
            mapM_ validateSharedAtomicPredicate context
            mapM_ validateSharedMonotype head
            mapM_ (\(n, expression) -> do validateSharedBinding n; validateSharedExpression expression) methods
      )
      instances

validateSharedImport :: Import -> Either String ()
validateSharedImport imp@(Import _ _ _ selection) = do
  validateSurfaceImport SharedHaskellV1 imp
  case selection of
    Only items -> mapM_ validateSharedExport items
    Hiding items -> mapM_ validateSharedExport items
    Everything -> Right ()

validateSurfaceImport :: SourceSyntax -> Import -> Either String ()
validateSurfaceImport = validateSurfaceImportWith BareSource

validateSurfaceImportInPackage :: String -> SourceSyntax -> Import -> Either String ()
validateSurfaceImportInPackage sourcePackage = validateSurfaceImportWith (PackageSource sourcePackage False)

validateSurfaceImportWith :: SourceOrigin -> SourceSyntax -> Import -> Either String ()
validateSurfaceImportWith origin syntax (Import name _ _ _) = do
  when
    (eqString name "Prelude" && not (allowsPackagePreludeImport syntax origin))
    ( Left
        ( if isMlfHaskellSyntax syntax
            then "legacy Prelude is outside mlf-haskell-v1; use MLF.Primitive"
            else "shared source uses the standard MLF.Primitive facade; legacy Prelude is outside shared-haskell-v1"
        )
    )
  when
    (textStartsAt name 0 "MLF.Host.")
    (Left "shared modules use MLF.Primitive rather than host adapter internals")

validateSharedExport :: Export -> Either String ()
validateSharedExport item = case item of
  ExportValue name -> validateSharedOperator name
  ExportType _ (Members names) -> mapM_ validateSharedOperator names
  _ -> Right ()

validateSharedPattern :: SPattern -> Either String ()
validateSharedPattern pattern =
  do
    let vars = Surface.patternVariables pattern
    when (any mlfValueOperator vars) (Left "symbolic variable patterns are outside shared-haskell-v1")
    mapM_ validateSharedBinding vars
    case pattern of
      SStringPattern _ -> Left "string patterns are outside shared-haskell-v1"
      SAnnotatedPattern _ _ -> Left "typed patterns are outside shared-haskell-v1"
      SAsPattern _ inner -> validateSharedPattern inner
      SLazyPattern inner -> validateSharedPattern inner
      SNestedPattern _ patterns -> mapM_ validateSharedPattern patterns
      SInfixPatternChain _ _ -> Left "infix pattern chains are outside shared-haskell-v1"
      SRecordPattern _ _ -> Left "record patterns are outside shared-haskell-v1"
      _ -> Right ()

validateSharedExpression :: SExpr -> Either String ()
validateSharedExpression expression =
  case expression of
    SCallSite _ _ body -> validateSharedExpression body
    SSharedBind pattern action continuation bind failure -> do
      validateSharedPattern pattern
      mapM_ validateSharedExpression [action, continuation, bind, failure]
    SVar name -> validateSharedOperator name
    SBindDictionaries _ _ -> Left "dictionary binders are reserved for class translation"
    SLam name annotation body ->
      do
        when (mlfValueOperator name) (Left "symbolic variable patterns are outside shared-haskell-v1")
        validateSharedBinding name
        when (isJust annotation) (Left "typed lambda patterns are outside shared-haskell-v1")
        validateSharedExpression body
    SApp a b ->
      do
        validateSharedExpression a
        validateSharedExpression b
    SLet name a b ->
      do
        validateSharedBinding name
        validateSharedExpression a
        validateSharedExpression b
    SAnn e ann ->
      do
        validateSharedAnnotation ann
        validateSharedExpression e
    SSignature e ann ->
      do
        validateSharedAnnotation ann
        validateSharedExpression e
    SCase value branches ->
      do
        validateSharedExpression value
        mapM_
          ( \(SAlternative pattern body) ->
              do
                validateSharedPattern pattern
                validateSharedExpression body
          )
          branches
    SEquations rows ->
      mapM_
        ( \(patterns, body) ->
            do
              mapM_ validateSharedPattern patterns
              validateSharedExpression body
        )
        rows
    SLetRec definitions body ->
      do
        mapM_
          ( \(name, mode, value) ->
              do
                validateSharedBinding name
                validateSharedRecursiveMode mode
                validateSharedExpression value
          )
          definitions
        validateSharedExpression body
    SDo _ _ -> Left "internal error: shared do was not normalized"
    SInfixChain _ _ -> Left "infix chains are outside shared-haskell-v1"
    SLeftSection _ _ -> Left "operator sections are outside shared-haskell-v1"
    SRightSection _ _ -> Left "operator sections are outside shared-haskell-v1"
    SUnaryNeg _ -> Left "unary negation nodes are outside shared-haskell-v1"
    SRecordConstruct _ _ -> Left "record construction is outside shared-haskell-v1"
    SRecordUpdate _ _ -> Left "record update is outside shared-haskell-v1"
    SGuard _ _ _ -> Left "guard expressions are outside shared-haskell-v1"
    SGuardFail -> Left "guard failure nodes are outside shared-haskell-v1"
    SFixityScope _ _ -> Left "local fixity scopes are outside shared-haskell-v1"
    _ -> Right ()

validateSharedRecursiveMode :: RecursiveMode -> Either String ()
validateSharedRecursiveMode mode =
  case mode of
    InferRecursive -> Right ()
    CheckRecursive ann -> validateSharedAnnotation ann

cDoExpr :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cDoExpr env tokens previous =
  case tokens of
    t : rest ->
      if eqString (tokenText t) "do"
        then case cBraces (cSepEndByToken1 cSharedStatement ";") env rest tokens of
          CErr msg et ep _ -> CErr msg et ep True
          COk statements r1 p1 _ ->
            case reverse statements of
              SharedThen result : restStmts ->
                case runFresh
                  (append (Desugar.allNames result) (concatMap sharedStatementNames restStmts))
                  (lowerSharedStatements (reverse restStmts) result) of
                  Left err -> CErr err r1 p1 True
                  Right lowered -> COk lowered r1 p1 True
              _ -> CErr "a shared do block must end with an expression" r1 p1 True
        else CErr ("unexpected " ++ (tokenText t ++ "; expected do")) tokens previous False
    [] -> CErr "unexpected end of input; expected do" tokens previous False

cSharedStatement :: ParseEnv -> [Token] -> [Token] -> CResult SharedStatement
cSharedStatement env tokens previous =
  let tryBind e ts ps =
        case cTry
          ( cWithSpan
              ( \e1 t1 p1 ->
                  case cPattern e1 t1 p1 of
                    CErr msg et ep u -> CErr msg et ep u
                    COk pat r1 pr1 u1 ->
                      case r1 of
                        tArr : r2 ->
                          if eqString (tokenText tArr) "<-"
                            then case cExpr e1 r2 r1 of
                              COk val r3 pr3 _ -> COk (pat, val) r3 pr3 True
                              CErr msg et ep _ -> CErr msg et ep True
                            else CErr ("unexpected " ++ (tokenText tArr ++ "; expected <-")) r1 pr1 u1
                        [] -> CErr "unexpected end of input; expected <-" r1 pr1 u1
              )
          )
          e
          ts
          ps of
          COk (location, (pat, val)) r p u -> COk (SharedBind pat val location) r p u
          CErr msg et ep u -> CErr msg et ep u
      tryLet e ts ps =
        case ts of
          t : r1 ->
            if eqString (tokenText t) "let"
              then case cLocalBlock e r1 ts of
                CErr msg et ep _ -> CErr msg et ep False
                COk vals r2 p2 _ ->
                  case r2 of
                    tEnd : _ ->
                      if eqString (tokenText tEnd) ";" || eqString (tokenText tEnd) "}"
                        then COk (SharedLet vals) r2 p2 True
                        else CErr ("unexpected " ++ (tokenText tEnd ++ "; expected }")) r2 p2 False
                    [] -> CErr "unexpected end of input; expected }" r2 p2 False
              else CErr ("unexpected " ++ (tokenText t ++ "; expected let")) ts ps False
          [] -> CErr "unexpected end of input; expected let" ts ps False
      thenStmt e ts ps =
        case cExpr e ts ps of
          COk val r p u -> COk (SharedThen val) r p u
          CErr msg et ep u -> CErr msg et ep u
   in case tokens of
        t : _ ->
          if eqString (tokenText t) "let"
            then cChoice tryLet thenStmt env tokens previous
            else cChoice tryBind (cChoice tryLet thenStmt) env tokens previous
        [] -> cChoice tryBind (cChoice tryLet thenStmt) env tokens previous

sharedStatement :: Parser SharedStatement
sharedStatement = directToParser cSharedStatement

sharedStatementNames :: SharedStatement -> [String]
sharedStatementNames statement =
  case statement of
    SharedBind pattern value _ ->
      append (Desugar.patternVariables pattern) (Desugar.allNames value)
    SharedThen value -> Desugar.allNames value
    SharedLet values -> blockNames values

lowerSharedStatements :: [SharedStatement] -> SExpr -> Fresh SExpr
lowerSharedStatements statements result =
  case statements of
    [] -> freshPure result
    statement : rest ->
      do
        continuation <- lowerSharedStatements rest result
        case statement of
          SharedLet values ->
            case bindBlock values continuation of
              Left error -> freshFail error
              Right body -> freshPure body
          SharedBind pattern value location ->
            freshPure
              ( SSharedBind
                  pattern
                  value
                  continuation
                  (SVar "$MLF.Primitive.>>=")
                  ( SApp
                      (SCallSite "a do statement" location (SVar "$MLF.Primitive.fail"))
                      (SApp (SPrimitive PTextToChars) (SStringLit "Pattern match failure in do expression"))
                  )
              )
          SharedThen value ->
            freshPure (SApp (SApp (SVar "$MLF.Primitive.>>") value) continuation)

validateSharedDatatype :: DataDecl -> Either String ()
validateSharedDatatype declaration =
  case declaration of
    DataDecl _ _ constructors -> mapM_ validateSharedConstructor constructors
    DataDeclK _ _ constructors -> mapM_ validateSharedConstructor constructors

validateSharedConstructor :: ConstructorDecl -> Either String ()
validateSharedConstructor (ConstructorDecl _ fields) = mapM_ (validateSharedField True) fields

validateSharedField :: Bool -> Field -> Either String ()
validateSharedField polymorphic field =
  case field of
    Quantified _ _ body ->
      if polymorphic
        then validateSharedField True body
        else Left "impredicative datatype fields are outside shared-haskell-v1"
    Function a b ->
      do
        validateSharedField polymorphic a
        validateSharedField polymorphic b
    Applied _ fields -> mapM_ (validateSharedField False) fields
    Application a b ->
      do
        validateSharedField False a
        validateSharedField False b
    Parameter _ -> Right ()

cOperatorName :: ParseEnv -> [Token] -> [Token] -> CResult String
cOperatorName _ tokens previous =
  case tokens of
    t : rest ->
      let s = tokenText t
       in if mlfValueOperator s
            then COk s rest tokens True
            else CErr ("unexpected " ++ (s ++ "; expected value operator")) tokens previous False
    [] -> CErr "unexpected end of input; expected value operator" tokens previous False

operatorName :: Parser String
operatorName = directToParser cOperatorName

mlfOperatorName = operatorName

cOperatorRef :: ParseEnv -> [Token] -> [Token] -> CResult String
cOperatorRef env tokens previous =
  case tokens of
    t : rest ->
      let s = tokenText t
       in if mlfValueOperator s
            then COk s rest tokens True
            else case cOpQualifiers env [] tokens previous False of
              (prefixes, r1, p1, u1) ->
                case cOperatorName env r1 p1 of
                  COk name r2 p2 u2 ->
                    let qn = case prefixes of [] -> name; _ -> qualifiedName prefixes name
                     in seq qn (COk qn r2 p2 (u1 || u2))
                  CErr msg et ep u2 -> CErr msg et ep (u1 || u2)
    [] -> CErr "unexpected end of input; expected value operator" tokens previous False

operatorReference :: Parser String
operatorReference = directToParser cOperatorRef

-- Both prefix and infix references consume the final operator token in full.
-- Save its endpoint while parsing, including a suffix split from ".+", so a
-- short reference never measures the two unconsumed token-list suffixes.
cOperatorRefSpan :: ParseEnv -> [Token] -> [Token] -> CResult (SourceSpan, String)
cOperatorRefSpan env tokens previous =
  case tokens of
    Token s sl sc el ec : rest ->
      if mlfValueOperator s
        then case env of
          ParseEnv file _ _ _ owner pkg ->
            let loc = SourceSpan pkg owner file sl sc el ec
             in seq loc (COk (loc, s) rest tokens True)
        else case cOpQualifiers env [] tokens previous False of
          (prefixes, r1, p1, u1) ->
            case cOperatorName env r1 p1 of
              COk name r2 p2 u2 ->
                case env of
                  ParseEnv file eof _ _ owner pkg ->
                    case (case r1 of t : _ -> t; [] -> eof) of
                      Token _ _ _ endL endC ->
                        let loc = SourceSpan pkg owner file sl sc endL endC
                            qn = case prefixes of [] -> name; _ -> qualifiedName prefixes name
                         in seq loc (seq qn (COk (loc, qn) r2 p2 (u1 || u2)))
              CErr msg et ep u2 -> CErr msg et ep (u1 || u2)
    [] -> CErr "unexpected end of input; expected value operator" tokens previous False

operatorReferenceSpan :: Parser (SourceSpan, String)
operatorReferenceSpan = directToParser cOperatorRefSpan

cParenthesizedOperatorReference :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cParenthesizedOperatorReference env tokens previous =
  case cOperatorRefSpan env tokens previous of
    CErr msg et ep u -> CErr msg et ep u
    COk (location, name) r1 p1 u1 ->
      case r1 of
        tClose : _ ->
          if eqString (tokenText tClose) ")"
            then case peSyntax env of
              MetadataSyntax ->
                let node = SVar name
                 in seq node (COk node r1 p1 u1)
              _ ->
                let node = SCallSite (operatorLeaf name) location (SVar name)
                 in seq node (COk node r1 p1 u1)
            else CErr ("unexpected " ++ (tokenText tClose ++ "; expected )")) r1 p1 u1
        [] -> CErr "unexpected end of input; expected )" r1 p1 u1

parenthesizedOperatorReference :: Parser SExpr
parenthesizedOperatorReference = directToParser cParenthesizedOperatorReference

cBindingName :: ParseEnv -> [Token] -> [Token] -> CResult String
cBindingName env tokens previous =
  case tokens of
    t : rest ->
      let s = tokenText t
       in if eqString s "("
            then cParens cOperatorName env tokens previous
            else case peSyntax env of
              MetadataSyntax ->
                if eqString s "exists" || eqString s "bot"
                  then COk s rest tokens True
                  else cChoice cLowerIdent (cParens cOperatorName) env tokens previous
              _ -> cChoice cLowerIdent (cParens cOperatorName) env tokens previous
    [] -> cChoice cLowerIdent (cParens cOperatorName) env tokens previous

bindingName :: Parser String
bindingName = directToParser cBindingName

cValueReference :: ParseEnv -> [Token] -> [Token] -> CResult String
cValueReference env tokens previous =
  case tokens of
    t : _ ->
      if eqString (tokenText t) "("
        then cParens cOperatorRef env tokens previous
        else cChoice cLowerReference (cParens cOperatorRef) env tokens previous
    [] -> cChoice cLowerReference (cParens cOperatorRef) env tokens previous

namedOperator name a b = SApp (SApp (SVar (sourceOperatorName name)) a) b

sourceOperatorName :: String -> String
sourceOperatorName name =
  if elem eqString (referenceLeaf name) ["==", "/="]
    then name
    else "$MLF.Infix." ++ name

sharedSourceName name = if elem eqString name ["True", "False"] then "$MLF.Source." ++ name else name

-- Prefix minus has the fixity of infixl 6. Keep the enclosing operator
-- while reading its operand, so a sign after a tighter operator is rejected.
precedence fixity = case fixity of
  InfixLeft n -> n
  InfixRight n -> n
  InfixNone n -> n

bindsToRight :: Fixity -> Fixity -> Either String Bool
bindsToRight enclosing next =
  if precedence enclosing /= precedence next
    then Right (precedence enclosing < precedence next)
    else case (enclosing, next) of
      (InfixLeft _, InfixLeft _) -> Right False
      (InfixRight _, InfixRight _) -> Right True
      _ -> Left "ambiguous operators of equal precedence; add parentheses"

cSymbolicInfixItem :: ParseEnv -> [Token] -> [Token] -> CResult SInfixItem
cSymbolicInfixItem env tokens previous =
  case tokens of
    Token s sl sc el ec : rest ->
      if eqString s ":"
        then COk (SInfixItem ":" True Nothing) rest tokens True
        else
          if mlfValueOperator s
            then case env of
              ParseEnv file _ _ _ owner pkg ->
                let loc = SourceSpan pkg owner file sl sc el ec
                    item = SInfixItem s False (Just loc)
                 in seq loc (seq item (COk item rest tokens True))
            else case cOperatorRefSpan env tokens previous of
              COk (location, name) r p u -> COk (SInfixItem name False (Just location)) r p u
              CErr msg et ep u -> CErr msg et ep u
    [] -> CErr "unexpected end of input; expected value operator" tokens previous False

cBacktickInfixItem :: ParseEnv -> [Token] -> [Token] -> CResult SInfixItem
cBacktickInfixItem env tokens previous =
  case tokens of
    Token s sl sc _ _ : r1 ->
      if eqString s "`"
        then
          let finishBacktick isCon name r2 p2 =
                case r2 of
                  Token closeText _ _ el ec : r3 ->
                    if eqString closeText "`"
                      then
                        if isCon
                          then COk (SInfixItem name True Nothing) r3 r2 True
                          else case env of
                            ParseEnv file _ _ _ owner pkg ->
                              let loc = SourceSpan pkg owner file sl sc el ec
                                  item = SInfixItem name False (Just loc)
                               in seq loc (seq item (COk item r3 r2 True))
                      else CErr ("unexpected " ++ (closeText ++ "; expected `")) r2 p2 True
                  [] -> CErr "unexpected end of input; expected `" r2 p2 True
           in case cIdentQualifiers env [] r1 tokens False of
                (prefixes, rest, prev1, _) ->
                  case cLowerIdent env rest prev1 of
                    COk name r2 p2 _ ->
                      let qn = case prefixes of [] -> name; _ -> qualifiedName prefixes name
                       in seq qn (finishBacktick False qn r2 p2)
                    CErr _ _ _ _ ->
                      case cUpperLeaf env rest prev1 of
                        COk name r2 p2 _ ->
                          let qn = case prefixes of [] -> name; _ -> qualifiedName prefixes name
                           in seq qn (finishBacktick True qn r2 p2)
                        CErr msg et ep _ ->
                          case rest of
                            t : _ ->
                              let w = tokenText t
                               in if Set.member compareString w (reservedSetFor (peSyntax env))
                                    then CErr ("unexpected reserved word " ++ w) rest prev1 True
                                    else CErr msg et ep True
                            [] -> CErr msg et ep True
        else CErr ("unexpected " ++ (s ++ "; expected `")) tokens previous False
    [] -> CErr "unexpected end of input; expected `" tokens previous False

cInfixItem :: ParseEnv -> [Token] -> [Token] -> CResult SInfixItem
cInfixItem env tokens previous =
  case tokens of
    Token s _ _ _ _ : _ ->
      if isMlfHaskellSyntax (peSyntax env) && eqString s "`"
        then cBacktickInfixItem env tokens previous
        else cSymbolicInfixItem env tokens previous
    [] -> cSymbolicInfixItem env tokens previous

cNextInfixItem :: ParseEnv -> [Token] -> [Token] -> CResult SInfixItem
cNextInfixItem env tokens previous =
  case tokens of
    Token s _ _ _ _ : _ ->
      if isMlfHaskellSyntax (peSyntax env) && eqString s "`"
        then cBacktickInfixItem env tokens previous
        else cTry cSymbolicInfixItem env tokens previous
    [] -> cTry cSymbolicInfixItem env tokens previous

mlfInfixItem :: Parser SInfixItem
mlfInfixItem = directToParser cInfixItem

operatorLeaf :: String -> String
operatorLeaf name = operatorLeafAt name 0 (stringLength name)

operatorLeafAt :: String -> Int -> Int -> String
operatorLeafAt name start size =
  if (start < size && U.isUpper (stringCodeAt name start))
    then case findQualifierDot name (start + 1) size of
      Just dot -> operatorLeafAt name (dot + 1) size
      Nothing -> stringSlice name start (size - start)
    else stringSlice name start (size - start)

findQualifierDot :: String -> Int -> Int -> Maybe Int
findQualifierDot name i size =
  if (i >= size)
    then Nothing
    else
      let c = stringCodeAt name i
       in if (c == 46)
            then Just i
            else
              if (U.isAlphaNum c || (c == 95 || c == 39))
                then findQualifierDot name (i + 1) size
                else Nothing

infixItemExpr :: SInfixItem -> SExpr
infixItemExpr (SInfixItem name isCon span) =
  if isCon
    then SConstructor (if eqString name ":" then ":" else sharedSourceName name)
    else case span of
      Nothing -> SVar name
      Just location -> SCallSite (operatorLeaf name) location (SVar name)

sharedOperatorItemExpr :: (String -> String) -> SInfixItem -> SExpr
sharedOperatorItemExpr markName (SInfixItem name isCon span) =
  if isCon
    then SConstructor name
    else
      let leaf = operatorLeaf name
          target = SVar (markName name)
          isLevel4 = case M.lookup compareString leaf sharedOperatorFixities of
            Just f -> precedence f == 4
            Nothing -> False
       in if isLevel4
            then target
            else case span of
              Nothing -> target
              Just location -> SCallSite leaf location target

sharedInfixItemExpr :: SInfixItem -> SExpr
sharedInfixItemExpr = sharedOperatorItemExpr sourceOperatorName

sharedSectionItemExpr :: SInfixItem -> SExpr
sharedSectionItemExpr = sharedOperatorItemExpr (\name -> "$MLF.Infix." ++ name)

lookupSharedFixity :: SInfixItem -> Either String Fixity
lookupSharedFixity (SInfixItem op isCon _) =
  if isCon && eqString op ":"
    then Right (InfixRight 5)
    else case M.lookup compareString (operatorLeaf op) sharedOperatorFixities of
      Just f -> Right f
      Nothing -> Left ("operator is outside shared-haskell-v1: " ++ op)

-- Only pending operators need a frame. Reduce a completed operand before
-- consuming the next item, keeping lookahead and section boundaries intact.
data InfixPending
  = InfixDone
  | InfixNegate Fixity InfixPending
  | InfixBinary Fixity SExpr InfixPending

resolveInfixChainWith ::
  Bool ->
  (SInfixItem -> Either String Fixity) ->
  (SInfixItem -> SExpr) ->
  (SExpr -> Either String SExpr) ->
  Fixity ->
  SExpr ->
  [(SInfixItem, SExpr)] ->
  Either String (SExpr, Maybe Fixity, [(SInfixItem, SExpr)])
resolveInfixChainWith allowUnaryNeg lookupFixity itemExpr resolveSub initial firstHead items =
  let headStep pending enclosing first rest =
        case first of
          SUnaryNeg inner ->
            if not allowUnaryNeg
              then Left "unary negation is outside shared-haskell-v1"
              else
                if precedence enclosing < 6
                  then headStep (InfixNegate enclosing pending) (InfixLeft 6) inner rest
                  else Left "prefix minus requires parentheses after this operator"
          _ -> case resolveSub first of
            Left message -> Left message
            Right value -> case rest of
              [] -> finish pending enclosing value
              (item, nextHead) : more -> case lookupFixity item of
                Left message -> Left message
                Right fixity -> shift pending enclosing value Nothing item fixity nextHead more rest
      shift pending enclosing left top item fixity nextHead more rest =
        case bindsToRight enclosing fixity of
          Left message -> Left message
          Right True ->
            let operator = SApp (itemExpr item) left
                frame = InfixBinary enclosing operator pending
             in seq operator (seq frame (headStep frame fixity nextHead more))
          Right False -> case pending of
            InfixDone -> Right (left, top, rest)
            InfixNegate outer prior ->
              shift prior outer (negateOperand left) (Just enclosing) item fixity nextHead more rest
            InfixBinary outer operator prior ->
              let applied = SApp operator left
               in seq applied (shift prior outer applied (Just enclosing) item fixity nextHead more rest)
      finish pending enclosing value = case pending of
        InfixDone -> Right (value, Nothing, [])
        InfixNegate outer prior -> restore prior enclosing outer (negateOperand value)
        InfixBinary outer operator prior ->
          let applied = SApp operator value
           in seq applied (restore prior enclosing outer applied)
      restore prior fixity outer result = case prior of
        InfixDone -> Right (result, Just fixity, [])
        _ -> finish prior outer result
   in headStep InfixDone initial firstHead items

checkLeftSectionTop :: Fixity -> Maybe Fixity -> Either String ()
checkLeftSectionTop secFixity mTop =
  case mTop of
    Nothing -> Right ()
    Just topF ->
      case bindsToRight topF secFixity of
        Right False -> Right ()
        Right True -> Left "ambiguous or lower-precedence operator in left section; add parentheses"
        Left err -> Left err

makeSection :: Bool -> SExpr -> SExpr -> Either String SExpr
makeSection isLeft operandExpr opExpr =
  runFresh
    (append (Desugar.allNames operandExpr) (Desugar.allNames opExpr))
    ( do
        arg <- freshName "section"
        let apply a b = SApp (SApp opExpr a) b
        freshPure (SLam arg Nothing (if isLeft then apply operandExpr (SVar arg) else apply (SVar arg) operandExpr))
    )

resolveSharedInfix :: SExpr -> Either String SExpr
resolveSharedInfix expression =
  case expression of
    SInfixChain first items ->
      do
        (result, _, leftover) <-
          resolveInfixChainWith False lookupSharedFixity sharedInfixItemExpr Right (InfixLeft (-1)) first items
        unless (null leftover) (Left "malformed infix expression")
        Right result
    SLeftSection lhs item ->
      do
        secFixity <- lookupSharedFixity item
        let opExpr = sharedSectionItemExpr item
        leftExpr <-
          case lhs of
            SInfixChain inner (firstItem : more) ->
              do
                (resolved, topFixity, leftover) <-
                  resolveInfixChainWith False lookupSharedFixity sharedInfixItemExpr Right (InfixLeft (-1)) inner (firstItem : more)
                unless (null leftover) (Left "malformed infix expression in left section")
                checkLeftSectionTop secFixity topFixity
                Right resolved
            _ -> resolveSharedInfix lhs
        makeSection True leftExpr opExpr
    SRightSection item rhs ->
      do
        secFixity <- lookupSharedFixity item
        let opExpr = sharedSectionItemExpr item
        rightExpr <-
          case rhs of
            SInfixChain inner (firstItem : more) ->
              do
                (resolved, _, leftover) <-
                  resolveInfixChainWith False lookupSharedFixity sharedInfixItemExpr Right secFixity inner (firstItem : more)
                if null leftover
                  then Right resolved
                  else Left "ambiguous or lower-precedence operator in right section; add parentheses"
            _ -> resolveSharedInfix rhs
        makeSection False rightExpr opExpr
    SUnaryNeg _ -> Left "unary negation is outside shared-haskell-v1"
    _ -> Right expression

cSurfaceInfix :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cSurfaceInfix env tokens previous =
  case cFlatInfix env tokens previous of
    CErr msg et ep u -> CErr msg et ep u
    COk raw r p u ->
      if isSharedSyntax (peSyntax env)
        then case resolveSharedInfix raw of
          Right resolved -> COk resolved r p u
          Left err -> CErr err r p u
        else COk raw r p u

surfaceInfixExpr :: Parser SExpr
surfaceInfixExpr = directToParser cSurfaceInfix

cSignedOperand :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cSignedOperand env tokens previous =
  case tokens of
    t : rest ->
      if eqString (tokenText t) "-"
        then case cSignedOperand env rest tokens of
          COk inner r p _ -> COk (SUnaryNeg inner) r p True
          CErr msg et ep _ -> CErr msg et ep True
        else cOperand env tokens previous
    [] -> cOperand env tokens previous

buildInfixChain :: SExpr -> [(SInfixItem, SExpr)] -> SExpr
buildInfixChain first items =
  case items of
    [] -> first
    _ -> SInfixChain first items

parenthesizeInfix :: SExpr -> SExpr
parenthesizeInfix value =
  case value of
    SUnaryNeg _ -> SInfixChain value []
    SInfixChain _ (_ : _) -> SInfixChain value []
    _ -> value

canStartInfixItemFor :: SourceSyntax -> [Token] -> Bool
canStartInfixItemFor syntax tokens =
  case tokens of
    [] -> False
    Token s _ _ _ _ : rest ->
      if closesExpression s
        then False
        else
          if eqString s ":" || mlfValueOperator s || (isMlfHaskellSyntax syntax && eqString s "`")
            then True
            else
              let len = stringLength s
                  c0 = if len > 0 then stringCodeAt s 0 else (-1)
               in (c0 >= 65 && c0 <= 90 || c0 >= 128)
                    && case rest of
                      Token next _ _ _ _ : _ -> startsWithDot next
                      [] -> False

canStartInfixItem :: [Token] -> Bool
canStartInfixItem = canStartInfixItemFor SharedHaskellV1

cFinishSurfaceInfix :: ParseEnv -> SExpr -> [Token] -> [Token] -> Bool -> CResult SExpr
cFinishSurfaceInfix env first tokens previous used =
  if not (canStartInfixItemFor (peSyntax env) tokens)
    then COk first tokens previous used
    else case cFlatInfixLoop first [] env tokens previous used of
      CErr msg et ep u -> CErr msg et ep u
      COk raw r p u ->
        if isSharedSyntax (peSyntax env)
          then case resolveSharedInfix raw of
            Right resolved -> COk resolved r p u
            Left err -> CErr err r p u
          else COk raw r p u

cFlatInfixLoop ::
  SExpr ->
  [(SInfixItem, SExpr)] ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  Bool ->
  CResult SExpr
cFlatInfixLoop first acc env cur curPrev used =
  if not (canStartInfixItemFor (peSyntax env) cur)
    then
      let rev = reverse acc
          res = buildInfixChain first rev
       in seq rev (seq res (COk res cur curPrev used))
    else case cNextInfixItem env cur curPrev of
      CErr msg et ep True -> CErr msg et ep True
      CErr _ _ _ False ->
        let rev = reverse acc
            res = buildInfixChain first rev
         in seq rev (seq res (COk res cur curPrev used))
      COk item r1 p1 _ ->
        case cSignedOperand env r1 p1 of
          CErr msg et ep _ -> CErr msg et ep True
          COk rhs r2 p2 _ ->
            let acc' = (item, rhs) : acc
             in seq acc' (cFlatInfixLoop first acc' env r2 p2 True)

cFlatInfix :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cFlatInfix env tokens previous =
  case cSignedOperand env tokens previous of
    CErr msg et ep u -> CErr msg et ep u
    COk first r1 p1 u1 ->
      if not (canStartInfixItemFor (peSyntax env) r1)
        then COk first r1 p1 u1
        else cFlatInfixLoop first [] env r1 p1 u1

cFlatInfixTailWithSection ::
  SExpr ->
  [(SInfixItem, SExpr)] ->
  ParseEnv ->
  [Token] ->
  [Token] ->
  Bool ->
  CResult (Either SExpr SExpr)
cFlatInfixTailWithSection first acc env tokens previous used =
  if not (canStartInfixItemFor (peSyntax env) tokens)
    then
      let rev = reverse acc
          res = buildInfixChain first rev
       in seq rev (seq res (COk (Right res) tokens previous used))
    else case cNextInfixItem env tokens previous of
      CErr msg et ep True -> CErr msg et ep True
      CErr _ _ _ False ->
        let rev = reverse acc
            res = buildInfixChain first rev
         in seq rev (seq res (COk (Right res) tokens previous used))
      COk item r1 p1 _ ->
        let parseRhs =
              case cSignedOperand env r1 p1 of
                CErr msg et ep _ -> CErr msg et ep True
                COk rhs r2 p2 _ ->
                  let acc' = (item, rhs) : acc
                   in seq acc' (cFlatInfixTailWithSection first acc' env r2 p2 True)
         in case r1 of
              tClose : _ ->
                if eqString (tokenText tClose) ")"
                  then
                    let rev = reverse acc
                        lhs = buildInfixChain first rev
                     in seq rev (seq lhs (COk (Left (SLeftSection lhs item)) r1 p1 True))
                  else parseRhs
              [] -> parseRhs

negateOperand value = case value of
  SDoubleLit d -> SDoubleLit (SharedSyntax.negateDouble d)
  _ -> negateValue value

cTupleSectionSlot :: ParseEnv -> [Token] -> [Token] -> CResult (Maybe SExpr)
cTupleSectionSlot env tokens previous =
  let next = tokenText (cursorToken env tokens)
   in if eqString next "," || eqString next ")"
        then COk Nothing tokens previous False
        else case cExpr env tokens previous of
          COk e r p u -> COk (Just e) r p u
          CErr msg et ep u -> CErr msg et ep u

cTupleSectionTail :: Int -> [Maybe SExpr] -> ParseEnv -> [Token] -> [Token] -> Bool -> CResult [Maybe SExpr]
cTupleSectionTail count acc env tokens previous used =
  let next = tokenText (cursorToken env tokens)
   in if eqString next ","
        then
          if count >= 64
            then case sourceTupleNameEither 65 of
              Left err -> CErr err tokens previous used
              Right _ -> COk [] tokens previous used
            else case tokens of
              _ : r1 ->
                case cTupleSectionSlot env r1 tokens of
                  CErr msg et ep _ -> CErr msg et ep True
                  COk slot r2 p2 _ ->
                    let nextCount = count + 1
                        nextAcc = slot : acc
                     in seq nextCount (seq nextAcc (cTupleSectionTail nextCount nextAcc env r2 p2 True))
              [] -> CErr "unexpected end of input; expected ," tokens previous used
        else
          let out = reverse acc
           in seq out (COk out tokens previous used)

presentTupleExprs :: [Maybe SExpr] -> [SExpr]
presentTupleExprs slots =
  case slots of
    [] -> []
    Nothing : rest -> presentTupleExprs rest
    Just e : rest -> e : presentTupleExprs rest

allocateTupleSlots :: [Maybe SExpr] -> Fresh ([String], [SExpr])
allocateTupleSlots slots =
  case slots of
    [] -> freshPure ([], [])
    Just e : rest -> do
      pair <- allocateTupleSlots rest
      case pair of
        (params, args) -> freshPure (params, e : args)
    Nothing : rest -> do
      param <- freshName "tuple"
      pair <- allocateTupleSlots rest
      case pair of
        (params, args) -> freshPure (param : params, SVar param : args)

cBuildTupleSection :: [Maybe SExpr] -> ParseEnv -> [Token] -> [Token] -> Bool -> CResult SExpr
cBuildTupleSection slots env tokens previous used =
  case sourceTupleNameEither (length slots) of
    Left err -> CErr err tokens previous used
    Right ctorName ->
      if all isNothing slots
        then COk (SConstructor ctorName) tokens previous used
        else
          let present = presentTupleExprs slots
           in if length present == length slots
                then
                  let res = foldlStrict SApp (SConstructor ctorName) present
                   in seq res (COk res tokens previous used)
                else case peSyntax env of
                  MetadataSyntax -> CErr "tuple sections are not supported in metadata syntax" tokens previous used
                  _ ->
                    if not (peAllowTupleSections env)
                      then CErr "tuple sections in shared-haskell-v1 require {-# LANGUAGE TupleSections #-}" tokens previous used
                      else case runFresh
                        (concatMap Desugar.allNames present)
                        ( do
                            pair <- allocateTupleSlots slots
                            case pair of
                              (params, args) ->
                                let tupleExpr = foldl SApp (SConstructor ctorName) args
                                 in freshPure (foldr (\p acc -> SLam p Nothing acc) tupleExpr params)
                        ) of
                        Left err -> CErr err tokens previous used
                        Right lowered -> COk lowered tokens previous used

cParenExpr :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cParenExpr env tokens previous =
  let syntax = peSyntax env
   in case cSignedOperand env tokens previous of
        CErr msg et ep u -> CErr msg et ep u
        COk first r1 p1 u1 ->
          case cFlatInfixTailWithSection first [] env r1 p1 u1 of
            CErr msg et ep u2 -> CErr msg et ep u2
            COk (Left sectionExpr) r2 p2 u2 ->
              if isSharedSyntax syntax
                then case resolveSharedInfix sectionExpr of
                  Right resolved -> COk resolved r2 p2 u2
                  Left err -> CErr err r2 p2 u2
                else COk sectionExpr r2 p2 u2
            COk (Right raw) r2 p2 u2 ->
              let resolvedRes =
                    if isSharedSyntax syntax
                      then resolveSharedInfix raw
                      else Right raw
               in case resolvedRes of
                    Left err -> CErr err r2 p2 u2
                    Right value ->
                      let afterAnn annotated r3 p3 u3 =
                            let wrapped = if isSharedSyntax syntax then annotated else parenthesizeInfix annotated
                                done = seq wrapped (COk wrapped r3 p3 u3)
                             in case r3 of
                                  tNext : _ ->
                                    if eqString (tokenText tNext) ","
                                      then case cTupleSectionTail 1 [Just annotated] env r3 p3 u3 of
                                        CErr msg et ep u4 -> CErr msg et ep u4
                                        COk slots r4 p4 u4 ->
                                          case slots of
                                            [_] -> seq wrapped (COk wrapped r4 p4 u4)
                                            _ -> cBuildTupleSection slots env r4 p4 u4
                                      else done
                                  [] -> done
                       in case r2 of
                            Token t _ _ _ _ : _ ->
                              if eqString t "::" || (case syntax of MetadataSyntax -> eqString t ":"; _ -> False)
                                then case cExprAnnotation env tokens value r2 p2 u2 of
                                  CErr msg et ep u3 -> CErr msg et ep u3
                                  COk annotated r3 p3 u3 -> afterAnn annotated r3 p3 u3
                                else afterAnn value r2 p2 u2
                            [] -> afterAnn value r2 p2 u2

cParenAtom :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cParenAtom env tokens previous =
  case tokens of
    token : rest ->
      let text = tokenText token
          len = stringLength text
          first = if len > 0 then stringCodeAt text 0 else (-1)
          simple = (first >= 97 && first <= 122) || (first >= 48 && first <= 57) || first == 40 || first == 34
       in if len == 1 && first == 41
            then COk (SConstructor "()") tokens previous False
            else
              if len > 0 && (simple || isJust (directUpperAtom token rest))
                then cParenExpr env tokens previous
                else cParenAtomChoices env tokens previous
    [] -> cParenAtomChoices env tokens previous

mlfParenthesizedAtom = directToParser cParenAtom

cParenAtomChoices :: ParseEnv -> [Token] -> [Token] -> CResult SExpr
cParenAtomChoices env tokens previous =
  let unitCase _ ts ps =
        case ts of
          t : _ ->
            if eqString (tokenText t) ")"
              then COk (SConstructor "()") ts ps False
              else CErr ("unexpected " ++ (tokenText t ++ "; expected )")) ts ps False
          [] -> CErr "unexpected end of input; expected )" ts ps False
      commaTuple e ts ps =
        case ts of
          t : rest ->
            if eqString (tokenText t) ","
              then case cTupleSectionSlot e rest ts of
                CErr msg et ep _ -> CErr msg et ep True
                COk second r1 p1 _ ->
                  case cTupleSectionTail 2 [second, Nothing] e r1 p1 True of
                    CErr msg et ep _ -> CErr msg et ep True
                    COk slots r2 p2 _ -> cBuildTupleSection slots e r2 p2 True
              else CErr ("unexpected " ++ (tokenText t ++ "; expected ,")) ts ps False
          [] -> CErr "unexpected end of input; expected ," ts ps False
      bareOp e ts ps =
        case cSymbolicInfixItem e ts ps of
          CErr msg et ep _ -> CErr msg et ep False
          COk item r1 p1 _ ->
            case r1 of
              tClose : _ ->
                if eqString (tokenText tClose) ")"
                  then COk (infixItemExpr item) r1 p1 True
                  else CErr ("unexpected " ++ (tokenText tClose ++ "; expected )")) r1 p1 False
              [] -> CErr "unexpected end of input; expected )" r1 p1 False
      parenNegLit e ts ps =
        case ts of
          t : rest ->
            if eqString (tokenText t) "-"
              then case cNaturalLiteral e rest ts of
                CErr msg et ep _ -> CErr msg et ep False
                COk n r1 p1 _ ->
                  case r1 of
                    tClose : _ ->
                      if eqString (tokenText tClose) ")"
                        then COk (SIntLit (0 - n)) r1 p1 True
                        else CErr ("unexpected " ++ (tokenText tClose ++ "; expected )")) r1 p1 False
                    [] -> CErr "unexpected end of input; expected )" r1 p1 False
              else CErr ("unexpected " ++ (tokenText t ++ "; expected -")) ts ps False
          [] -> CErr "unexpected end of input; expected -" ts ps False
      rightSection e ts ps =
        let parseSec =
              case cNextInfixItem e ts ps of
                CErr msg et ep True -> CErr msg et ep True
                CErr msg et ep False -> CErr msg et ep False
                COk item r1 p1 _ ->
                  case cFlatInfix e r1 p1 of
                    CErr msg et ep _ -> CErr msg et ep True
                    COk right r2 p2 _ ->
                      case r2 of
                        tClose : _ ->
                          if eqString (tokenText tClose) ")"
                            then
                              let sec = SRightSection item right
                               in if isSharedSyntax (peSyntax e)
                                    then case resolveSharedInfix sec of
                                      Right resolved -> COk resolved r2 p2 True
                                      Left err -> CErr err r2 p2 True
                                    else COk sec r2 p2 True
                            else CErr ("unexpected " ++ (tokenText tClose ++ "; expected )")) r2 p2 True
                        [] -> CErr "unexpected end of input; expected )" r2 p2 True
         in case ts of
              t : _ ->
                if eqString (tokenText t) "-"
                  then CErr "unexpected token" ts ps False
                  else parseSec
              [] -> parseSec
   in cChoice
        unitCase
        ( cChoice
            commaTuple
            (cChoice bareOp (cChoice parenNegLit (cChoice rightSection cParenExpr)))
        )
        env
        tokens
        previous

mlfParenthesizedAtomChoices = directToParser cParenAtomChoices
