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

import qualified Bootstrap.Desugar as Desugar
import Bootstrap.Fresh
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
  | ClassTop SClassDecl [FixityDecl] [(String, String, SExpr)]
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
identifier = namedIdentifier U.isAlpha "identifier"

upperIdentifier :: Parser String
upperIdentifier = namedIdentifier U.isUpper "constructor name"

lowerIdentifier :: Parser String
lowerIdentifier = namedIdentifier U.isLower "variable name"

namedIdentifier :: (Int -> Bool) -> String -> Parser String
namedIdentifier predicate expected =
  pTry
    ( do
        name <- pSatisfy (\n -> ((stringLength n > 0) && predicate (stringCodeAt n 0))) expected
        syntax <- pSourceSyntax
        let words = case syntax of
              MetadataSyntax -> metadataReservedSet
              _ -> sharedReservedSet
        if Set.member compareString name words
          then pFail ("unexpected reserved word " ++ name)
          else
            if (isHaskellSurfaceSyntax syntax && not (sharedIdentifier name))
              then pFail "shared source identifiers must be ASCII"
              else pPure name
    )

upperReference :: Parser String
upperReference =
  qualified (pChoices [upperIdentifier, pToken "True", pToken "False"])

locatedReference :: Parser String -> Parser SExpr
locatedReference parser = pBind (pWithSpan parser) referenceAt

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
locatedLowerReference = do
  original <- pState
  first <- referenceToken
  result <-
    pTry
      ( qualifiedWith
          ( \prefixes (token, suffix) ->
              (token, qualifiedName prefixes suffix)
          )
          ( do
              final <- referenceToken
              suffix <- lowerIdentifier
              pPure (final, suffix)
          )
      )
  case original of
    ParseState file _ _ _ _ sourceModule sourcePackage _ ->
      let final = fst result
       in referenceAt
            ( SourceSpan
                sourcePackage
                sourceModule
                file
                (tokenLine first)
                (tokenColumn first)
                (tokenEndLine final)
                (tokenEndColumn final),
              snd result
            )

lowerReference :: Parser String
lowerReference = pTry (qualified lowerIdentifier)

qualified :: Parser String -> Parser String
qualified = qualifiedWith qualifiedName

qualifiedName prefixes name = foldr (\prefix suffix -> prefix ++ ("." ++ suffix)) name prefixes

qualifiedWith build final = do
  prefixes <- pMany (pTry (byMlfHaskell mlfQualifier (pBefore upperIdentifier (pToken "."))))
  item <- final
  pPure (build prefixes item)

moduleName :: Parser String
moduleName =
  byMlfHaskell
    (qualified upperIdentifier)
    (pMap (intercalate ".") (pSepBy1 upperIdentifier (pToken ".")))

-- Only contiguous Mod.leaf qualifies. The scanner may have combined the
-- separator and a symbol into one token (M.<$>, or M.. for composition).
mlfQualifier = do
  start <- referenceToken
  prefix <- upperIdentifier
  dot <- referenceToken
  unless (adjacentTokens start dot) (pFail "expected an adjacent qualifier dot")
  pSymbolPrefix "."
  leaf <- referenceToken
  unless
    (tokenLine dot == tokenLine leaf && tokenColumn dot + 1 == tokenColumn leaf)
    (pFail "expected an adjacent qualified name")
  pPure prefix

parseExpr :: String -> String -> Either String SExpr
parseExpr = parseExprWithProfile MlfHaskellV1

parseAnnotation :: String -> Either String SAnnotation
parseAnnotation = parseAnnotationWithProfile MlfHaskellV1

-- Fragment parsers have no file-selection authority. Their caller supplies
-- the grammar, while complete source files always go through the prologue.
parseExprWithProfile syntax file source = do
  tokens <- layoutTokensWithProfile syntax False file source
  result <- runParserWithProfile syntax expr file tokens
  when (isSharedSyntax syntax) (validateSharedExpression result)
  Right result

parseAnnotationWithProfile syntax source = do
  tokens <- layoutTokensWithProfile syntax False "<type>" source
  runParserWithProfile syntax annotation "<type>" tokens

parseLayout :: forall a. Bool -> Parser a -> String -> String -> Either String a
parseLayout program parser file source = do
  tokens <- layoutTokensWithProfile MlfHaskellV1 program file source
  runParserWithProfile MlfHaskellV1 parser file tokens

parseModule :: String -> String -> Either String SourceModule
parseModule = parseModuleInPackage "main"

parseModuleInPackage :: String -> String -> String -> Either String SourceModule
parseModuleInPackage sourcePackage = parseSourceModule sourcePackage Nothing

-- Artifact metadata uses legacy quantification/annotation grammar but wired
-- canonical type names. This profile is never selected by a source marker.
parseMetadataModule :: String -> String -> Either String SourceModule
parseMetadataModule file source = do
  tokens <- layoutTokensWithProfile MetadataSyntax True file source
  runParserWithProfile MetadataSyntax (sourceModule file) file tokens

sourceOrMetadata :: forall a. Parser a -> Parser a -> Parser a
sourceOrMetadata source metadata = do
  syntax <- pSourceSyntax
  case syntax of { MetadataSyntax -> metadata; _ -> source }

metadataAtom :: forall a. (String -> a) -> Parser a -> Parser a
metadataAtom construct fallback = do
  syntax <- pSourceSyntax
  case syntax of
    MetadataSyntax -> pChoice (pTry (pMap construct metadataBuiltinName)) fallback
    _ -> fallback

metadataBuiltinName :: Parser String
metadataBuiltinName =
  pChoice
    (pThen (pToken "[") (pThen (pToken "]") (pPure "[]")))
    ( pParens
        ( do
            commas <- pMany (pToken ",")
            if null commas then pPure "()" else sourceTupleName (1 + length commas)
        )
    )

parseModuleWithProfile :: SourceSyntax -> String -> String -> Either String SourceModule
parseModuleWithProfile = parseModuleWithProfileInPackage "main"

parseModuleWithProfileInPackage :: String -> SourceSyntax -> String -> String -> Either String SourceModule
parseModuleWithProfileInPackage sourcePackage syntax = parseSourceModule sourcePackage (Just syntax)

parseModuleSelectedInPackage = parseModuleWithProfileInPackage

parseSourceModule sourcePackage requested file source =
  let check syntax _ = case requested of
        Nothing -> Right ()
        Just expected -> checkSelectedProfile expected syntax file
   in parseModuleChecking sourcePackage check file source

-- Package assertions observe the selected syntax before layout. Keep the
-- prologue and checked source together so every caller still runs selection.
parseModuleChecking :: String -> (SourceSyntax -> Cursor -> Either String ()) -> String -> String -> Either String SourceModule
parseModuleChecking sourcePackage check file source =
  do
    (syntax, extensions, end) <- selectSourcePrologueDetails file source
    let allowTupleSections =
          not (isSharedSyntax syntax) || elem eqString "TupleSections" extensions
    check syntax end
    tokens <- layoutTokensWithProfile syntax True file source
    result <-
      runParserWithProfileAndTupleSectionsInPackage
        sourcePackage
        syntax
        allowTupleSections
        (sourceModuleWith (equationExpressionWith True) file)
        file
        tokens
    when
      (eqString (moduleIdentity result) "MLF.Primitive")
      (Left "MLF.Primitive is a reserved native builtin module")
    when
      (isHaskellSurfaceSyntax syntax && eqString (moduleIdentity result) "Prelude")
      (Left "Prelude is reserved for the legacy guest builtin; Haskell source uses MLF.Primitive")
    when
      (isMlfHaskellSyntax syntax)
      ( case result of
          SourceModule _ _ _ imports _ _ _ _ _ _ _ -> mapM_ (validateSurfaceImport syntax) imports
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
parseModuleHeaderChecking check file source =
  case parseModuleHeaderPartialChecking False check file source of
    Left err -> Left err
    Right ModuleHeaderNeedMore -> Left (file ++ ": unexpected incomplete module header")
    Right (ModuleHeaderReady header) -> Right header

parseModuleHeaderPartialChecking ::
  Bool ->
  (SourceSyntax -> Cursor -> Either String ()) ->
  String ->
  String ->
  Either String PartialModuleHeader
parseModuleHeaderPartialChecking isPartial check file source =
  let finishHeader syntax extensions end tokens =
        let allowTupleSections =
              not (isSharedSyntax syntax) || elem eqString "TupleSections" extensions
         in do
              parsed <-
                runParserWithProfileAndTupleSectionsInPackage
                  "main"
                  syntax
                  allowTupleSections
                  sourceModuleHeader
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
                          (isHaskellSurfaceSyntax syntax && eqString identity "Prelude")
                          (Left "Prelude is reserved for the legacy guest builtin; Haskell source uses MLF.Primitive")
                        when
                          (isMlfHaskellSyntax syntax)
                          (checkListEither (validateSurfaceImport syntax) imports)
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
  case parseModule file source of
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

standaloneProgramWith wrapEntry (SourceModule _ _ _ _ datatypes classes instances values body _ frontendDecls) =
  if not (isEmptySourceFrontendDecls frontendDecls)
    then Left "use parseModule and module-aware compilation for frontend metadata declarations"
    else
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

moduleHeaderDecl :: Parser (String, Maybe [Export])
moduleHeaderDecl =
  pThen
    (pToken "module")
    ( do
        name <- moduleName
        exports <- pOptional (pParens (pSepEndBy (exportItem True) (pToken ",")))
        pToken "where"
        pPure (name, exports)
    )

manyHeaderImports :: Parser [Import]
manyHeaderImports =
  let item = pBefore importDeclaration separator
      go acc state consumed =
        case pRun item state of
          PSuccess value next step ->
            let acc' = value : acc
                consumed' = consumed || step
             in seq acc' (seq consumed' (go acc' next consumed'))
          PFailure err failState True -> PFailure err failState True
          PFailure _ _ False -> PSuccess (reverse acc) state consumed
   in Parser (\initial -> go [] initial False)

sourceModuleHeader :: Parser (Maybe (String, Maybe [Export]), [Import])
sourceModuleHeader =
  do
    header <- pOptional moduleHeaderDecl
    pSetSourceModule (case header of Just (name, _) -> name; Nothing -> "Main")
    imports <- pBraces manyHeaderImports
    pPure (header, imports)

sourceModule :: String -> Parser SourceModule
sourceModule = sourceModuleWith equationExpression

sourceModuleWith rhs file =
  do
    syntax <- pSourceSyntax
    header <- pOptional moduleHeaderDecl
    pSetSourceModule (case header of Just (name, _) -> name; Nothing -> "Main")
    pBraces
      ( do
          imports <- pMany (pBefore importDeclaration separator)
          declarations <- pMany (pBefore (topDeclarationWith rhs) separator)
          values <-
            pEither
              ( groupValuesWith
                  (isMlfHaskellSyntax syntax)
                  ( concatMap
                      ( \d ->
                          case d of
                            ValueTop value -> [value]
                            _ -> []
                      )
                      declarations
                  )
              )
          body <- pOptional expr
          let hasHeader =
                case header of
                  Just _ -> True
                  Nothing -> False
          let hasBody =
                case body of
                  Just _ -> True
                  Nothing -> False
          let fixities =
                concatMap
                  ( \d ->
                      case d of
                        FixityTop f -> [f]
                        ClassTop _ fs _ -> fs
                        _ -> []
                  )
                  declarations
              synonyms =
                concatMap
                  ( \d ->
                      case d of
                        TypeTop s -> [s]
                        _ -> []
                  )
                  declarations
              newtypes =
                concatMap
                  ( \d ->
                      case d of
                        NewtypeTop _ _ pair _ -> [pair]
                        _ -> []
                  )
                  declarations
              strictFields =
                concatMap
                  ( \d ->
                      case d of
                        DataTop _ _ stricts _ -> stricts
                        _ -> []
                  )
                  declarations
              recordFields =
                concatMap
                  ( \d ->
                      case d of
                        DataTop _ _ _ recs -> recs
                        NewtypeTop _ _ _ recs -> recs
                        _ -> []
                  )
                  declarations
              classDefaults =
                concatMap
                  ( \d ->
                      case d of
                        ClassTop _ _ defs -> defs
                        _ -> []
                  )
                  declarations
              frontendDecls =
                if (null fixities && (null synonyms && (null newtypes && (null strictFields && (null recordFields && null classDefaults)))))
                  then emptySourceFrontendDecls
                  else SourceFrontendDecls fixities synonyms newtypes strictFields recordFields classDefaults
          if (hasHeader && hasBody)
            then pFail "named modules contain declarations only; define main for the entry point"
            else
              pPure
                ( SourceModule
                    file
                    ( case header of
                        Nothing -> Nothing
                        Just (name, _) -> Just name
                    )
                    ( case header of
                        Nothing -> Nothing
                        Just (_, exports) -> exports
                    )
                    imports
                    ( concatMap
                        ( \d ->
                            case d of
                              DataTop a _ _ _ -> [a]
                              NewtypeTop a _ _ _ -> [a]
                              _ -> []
                        )
                        declarations
                    )
                    ( concatMap
                        ( \d ->
                            case d of
                              ClassTop a _ _ -> [a]
                              _ -> []
                        )
                        declarations
                    )
                    ( concatMap
                        ( \d ->
                            case d of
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
      )

separator :: Parser String
separator = pChoice (pToken ";") (pLook (pToken "}"))

exportItem :: Bool -> Parser Export
exportItem exporting =
  pChoices
    [ if exporting
        then pMap ExportModule (pThen (pToken "module") moduleName)
        else pFail "module export",
      pMap ExportValue (if exporting then valueReference else bindingName),
      do
        name <- if exporting then upperReference else upperIdentifier
        members <-
          pOption
            Abstract
            ( pParens
                ( pChoice
                    (pMap (\_ -> AllMembers) (pToken ".."))
                    (pMap Members (pSepEndBy exportMember (pToken ",")))
                )
            )
        pPure (ExportType name members)
    ]

exportMember :: Parser String
exportMember = pChoices [identifier, pParens operatorName, pToken "True", pToken "False"]

importDeclaration :: Parser Import
importDeclaration =
  do
    pToken "import"
    onlyQualified <- pOption False (pMap (\_ -> True) (pToken "qualified"))
    name <- moduleName
    alias <- pOptional (pThen (pToken "as") moduleName)
    selection <-
      pOption
        Everything
        (pChoice (pMap Hiding (pThen (pToken "hiding") importItems)) (pMap Only importItems))
    pPure (Import name onlyQualified alias selection)

importItems :: Parser [Export]
importItems = pParens (pSepEndBy (exportItem False) (pToken ","))

topDeclaration :: Parser Top
topDeclaration = topDeclarationWith equationExpression

topDeclarationWith rhs =
  pChoices
    [pMap (\(decl, derived, stricts, recs) -> DataTop decl derived stricts recs) dataDeclaration, pMap (\(decl, derived, pair, recs) -> NewtypeTop decl derived pair recs) newtypeDeclaration, pMap (\(decl, fs, defs) -> ClassTop decl fs defs) classDeclaration, pMap InstanceTop instanceDeclaration, pMap TypeTop typeSynonymDeclaration, pMap FixityTop fixityDeclaration, pMap ValueTop (valueDeclarationWith rhs)]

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
    ops <- pSepBy1 (pChoice mlfOperatorName (pToken ":")) (pToken ",")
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

valueDeclaration :: Parser Value
valueDeclaration = valueDeclarationWith equationExpression

valueDeclarationWith rhs = namedValueDeclaration rhs

namedValueDeclaration rhs =
  pChoice
    ( pTry
        ( do
            names <- pSepBy1 bindingName (pToken ",")
            annotationSymbol
            ty <- annotation
            pLook (pChoice (pToken ";") (pToken "}"))
            case names of
              [name] -> pPure (Signature name ty)
              _ -> pPure (Signatures names ty)
        )
    )
    (equationWith rhs)

equation :: Parser Value
equation = equationWith equationExpression

equationWith rhs =
  do
    (name, args, ty) <- bindingHead
    body <- equationRhs rhs
    pPure (Equation name args ty body)

equationRhs rhs = do
  body <- pChoice (pThen (pToken "=") rhs) (mlfGuardedBranches "=")
  equationWhere body

equationWhere body =
  pOption
    body
    ( do
        pToken "where"
        locals <- localBlock
        pEither (bindBlock locals body)
    )

bindingHead :: Parser (String, [SPattern], Maybe SAnnotation)
bindingHead =
  do
    result <-
      pChoice
        ( pTry
            ( do
                name <- bindingName
                args <- patternArguments
                pLook (pChoice (pToken "=") (pToken "|"))
                pPure (name, args, Nothing)
            )
        )
        ( byMlfHaskell
            ( pTry
                ( do
                    left <- patternP
                    name <- mlfOperatorName
                    right <- patternP
                    pLook (pChoice (pToken "=") (pToken "|"))
                    pPure (name, [left, right], Nothing)
                )
            )
            (pFail "expected a binding head")
        )
    case result of
      (_, args, _) ->
        let names = concatMap Surface.patternVariables args
         in if (length names == Set.size (Set.fromList compareString names))
              then pPure result
              else pFail "duplicate function parameter"

groupValues :: [Value] -> Either String [(String, Maybe SAnnotation, SExpr)]
groupValues = groupValuesWith False

groupValuesWith :: Bool -> [Value] -> Either String [(String, Maybe SAnnotation, SExpr)]
groupValuesWith separated declarations =
  if separated
    then groupMlfValues declarations
    else case collectValues Nothing declarations of
      Left e -> Left e
      Right values ->
        let names = map (\(n, _, _) -> n) values
         in if (length names == Set.size (Set.fromList compareString names))
              then Right values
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
groupMlfValues declarations =
  do
    let entries = concatMap signatureEntries declarations
    signatures <- foldM insertSignature M.empty entries
    values <- collectMlfValues signatures declarations
    let names = map (\(n, _, _) -> n) values
        defined = Set.fromList compareString names
    unless
      (length names == Set.size defined)
      (Left "function equations must be contiguous; duplicate value declaration")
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
groupEquationRows name args resultType body rest =
  case span
    ( \v ->
        case v of
          Equation n _ _ _ -> eqString n name
          _ -> False
    )
    rest of
    (more, remaining) ->
      let rows =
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
collectMlfValues signatures values =
  case values of
    [] -> Right []
    Signature _ _ : rest -> collectMlfValues signatures rest
    Signatures _ _ : rest -> collectMlfValues signatures rest
    Equation name args inline body : rest ->
      do
        resultType <-
          case M.lookup compareString name signatures of
            Nothing -> Right inline
            Just signedType ->
              case inline of
                Just _ -> Left ("duplicate signature for " ++ name)
                Nothing -> Right (Just signedType)
        (entry, remaining) <- groupEquationRows name args resultType body rest
        mapEither (entry :) (collectMlfValues signatures remaining)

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

localBlock :: Parser LocalBlock
localBlock = do
  syntax <- pSourceSyntax
  declarations <- pBraces (pSepEndBy1 localDeclaration (pToken ";"))
  let fixities = mapMaybe (\d -> case d of LocalFixity f -> Just f; _ -> Nothing) declarations
      nonFixity = filter (\d -> case d of LocalFixity _ -> False; _ -> True) declarations
      named = mapMaybe (\d -> case d of LocalValue v -> Just v; _ -> Nothing) nonFixity
      boundNames =
        Set.fromList
          compareString
          ( concatMap
              ( \d ->
                  case d of
                    LocalValue (Equation n _ _ _) -> [n]
                    LocalPattern p _ -> Surface.patternVariables p
                    _ -> []
              )
              nonFixity
          )
  when
    (not (null fixities))
    (pEither (validateFixityGroup "fixity declaration for undeclared local operator: " boundNames fixities))
  if length nonFixity == length named
    then pMap (NamedBlock fixities) (pEither (groupValuesWith (isMlfHaskellSyntax syntax) named))
    else do
      unless
        (isMlfHaskellSyntax syntax)
        ( pEither
            ( validateSharedLocalSignatures
                ( Set.fromList
                    compareString
                    (concatMap (\d -> case d of LocalPattern p _ -> Surface.patternVariables p; _ -> []) nonFixity)
                )
                Nothing
                nonFixity
            )
        )
      pPure (PatternBlock fixities nonFixity)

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

localDeclaration =
  pChoice
    (pMap LocalFixity fixityDeclaration)
    ( pChoice
        (pMap LocalValue valueDeclaration)
        ( do
            pattern <- patternP
            pToken "="
            rhs <- expr
            pMap (LocalPattern pattern) (equationWhere rhs)
        )
    )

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
              signed <- freshLift (groupValuesWith True (concatMap fst rows))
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

parameter :: Parser (String, Kind)
parameter =
  pChoice
    ( pParens
        ( do
            n <- typeVariable
            annotationSymbol
            k <- kindParser
            pPure (n, k)
        )
    )
    (pMap (\n -> (n, Star)) typeVariable)

kindParser :: Parser Kind
kindParser =
  pChainr
    (pChoice (pMap (\_ -> Star) (pToken "*")) (pParens kindParser))
    (pMap (\_ -> KArrow) (pToken "->"))

predicate :: Parser SPredicate
predicate =
  do
    n <- upperReference
    args <-
      if (eqString (referenceLeaf n) "HasCallStack" || eqString n "MLFHasCallStack")
        then pMany typeAtom
        else pSome typeAtom
    pPure (SPredicate n args)

context :: Parser [SPredicate]
context =
  pTry
    ( pBefore
        (pChoice (pParens (pSepBy1 predicate (pToken ","))) (pMap (\p -> [p]) predicate))
        (pToken "=>")
    )

classMethodGroup :: Parser [(String, SType)]
classMethodGroup =
  do
    syntax <- pSourceSyntax
    names <- pSepBy1 bindingName (pToken ",")
    annotationSymbol
    t <- typ
    when
      (isSharedSyntax syntax && length names > 1)
      (pFail "multi-name signatures are outside shared-haskell-v1")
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

classDeclaration :: Parser (SClassDecl, [FixityDecl], [(String, String, SExpr)])
classDeclaration =
  do
    pToken "class"
    supers <- pOption [] context
    name <- upperIdentifier
    params <- pSome parameter
    pToken "where"
    items <-
      pBraces
        ( pSepEndBy
            ( pChoices
                [pMap ClassFixityItem fixityDeclaration, pTry (pMap ClassSigItem classMethodGroup), pMap ClassDefaultItem valueDeclaration]
            )
            (pToken ";")
        )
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
          grouped <- pEither (groupValuesWith True defaultValues)
          pEither
            ( mapM
                ( \(m, _, e) ->
                    if Set.member compareString m methodSet
                      then Right (name, m, e)
                      else Left ("default method in class " ++ (name ++ (" for undeclared method: " ++ m)))
                )
                grouped
            )
    pPure (SClassDecl name params supers methods, fixities, defaults)

instanceDeclaration :: Parser SInstanceDecl
instanceDeclaration =
  do
    syntax <- pSourceSyntax
    pToken "instance"
    vars <- pOption [] (pThen (pToken "forall") (pBefore (pSome parameter) (pToken ".")))
    givens <- pOption [] context
    name <- upperReference
    headType <- pSome typeAtom
    pToken "where"
    declarations <-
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
    methods <- pEither (instanceMethods (isMlfHaskellSyntax syntax) declarations)
    pPure (SInstanceDecl vars givens name headType methods)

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
equationExpression = equationExpressionWith False

-- The general constructor alternatives compare token offsets while
-- choosing a diagnostic. Only source scanned by the module reader has
-- fully defined token positions. Manual token streams retain that demand.
equationExpressionWith scanned =
  Parser
    ( \state -> case state of
        ParseState file tokens end syntax allowTupleSections owner packageName previous ->
          if not (isHaskellSurfaceSyntax syntax)
            then pRun expr state
            else
              let words = sharedReservedSet
                  appendAtom prior atom = case prior of Nothing -> atom; Just f -> SApp f atom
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
                          put names atom = let next = appendAtom current atom in seq next (scan names groups (Just next) remaining more)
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
                    ([], Just body) ->
                      Just
                        ( PSuccess
                            body
                            (ParseState file remaining end syntax allowTupleSections owner packageName endpoint)
                            True
                        )
                    _ -> Nothing
               in case scan M.empty [] Nothing previous tokens of Just result -> result; Nothing -> pRun expr state
    )

expr :: Parser SExpr
expr = do
  start <- pState
  e <- surfaceInfixExpr
  expressionAnnotation start e

expressionAnnotation start e =
  pOption
    e
    ( do
        annotationSymbol
        -- Only a signature can retain this range. The required type consumes
        -- at least one whole token and supplies the expression's final token.
        located <- pSpanStartingAt start annotation
        syntax <- pSourceSyntax
        case located of
          (location, a) ->
            let expression = SAnn e a
             in case syntax of
                  MetadataSyntax -> pPure expression
                  _ ->
                    if annotationHasManagedStack a
                      then pPure (SCallSite "an expression type signature" location expression)
                      else pPure expression
    )

annotationHasManagedStack :: SAnnotation -> Bool
annotationHasManagedStack (SAnnotation _ ty) = typeHasManagedStack ty

typeHasManagedStack :: SType -> Bool
typeHasManagedStack ty = case ty of
  SForall _ _ _ body -> typeHasManagedStack body
  SQualified predicates body ->
    any (\(SPredicate name _) -> eqString (referenceLeaf name) "HasCallStack" || eqString name "MLFHasCallStack") predicates || typeHasManagedStack body
  _ -> False

annotationSymbol :: Parser String
annotationSymbol = sourceOrMetadata (pToken "::") (pChoice (pToken "::") (pToken ":"))

freeTypeNames :: [String] -> SType -> [String]
freeTypeNames bound ty =
  case ty of
    STVar n -> if elem eqString n bound then [] else [n]
    SArrow a b -> append (freeTypeNames bound a) (freeTypeNames bound b)
    STypeApp a b -> append (freeTypeNames bound a) (freeTypeNames bound b)
    SCon _ args -> concatMap (freeTypeNames bound) args
    SForall _ n lower body ->
      append (freeTypeNames bound lower) (freeTypeNames (n : bound) body)
    SQualified predicates body ->
      append
        (concatMap (\(SPredicate _ args) -> concatMap (freeTypeNames bound) args) predicates)
        (freeTypeNames bound body)
    _ -> []

operand :: Parser SExpr
-- The first four alternatives commit on their opening token. Keep
-- the ordered alternatives for non-consuming failures and their diagnostics.
operand =
  let alternatives = pChoices [letExpr, lambda, caseExpr, ifExpr, application]
   in Parser
        ( \state -> case state of
            ParseState _ [] _ _ _ _ _ _ -> pRun alternatives state
            ParseState _ (token : _) _ _ _ _ _ _ ->
              let branch = case tokenText token of
                    "let" -> letExpr
                    "\\" -> lambda
                    "case" -> caseExpr
                    "if" -> ifExpr
                    _ -> application
               in case pRun branch state of
                    PFailure _ _ False -> pRun alternatives state
                    result -> result
        )

application :: Parser SExpr
application =
  Parser
    ( \state -> case pRun atom state of
        PFailure message end used -> PFailure message end used
        PSuccess first next used -> applicationArguments first next used
    )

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

applicationArguments :: SExpr -> ParseState -> Bool -> PResult SExpr
applicationArguments function state used = case state of
  ParseState _ [] _ _ _ _ _ _ -> PSuccess function state used
  ParseState _ (token : _) _ _ _ _ _ _ ->
    let text = tokenText token
     in if closesExpression text || (stringLength text > 0 && isOperator (stringCodeAt text 0))
          then PSuccess function state used
          else case pRun atom state of
            PFailure message end True -> PFailure message end True
            PFailure _ _ False -> PSuccess function state used
            PSuccess argument next more -> applicationArguments (SApp function argument) next (used || more)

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

ifExpr :: Parser SExpr
ifExpr =
  do
    pToken "if"
    pChoice
      ( pBySyntax
          (pFail "shared guard-if syntax is not supported")
          ( pBind
              (pBraces (pMany (pBefore (guardBranch "->") (pOptional (pToken ";")))))
              (\rows -> pEither (guarded rows))
          )
      )
      ( do
          condition <- expr
          pToken "then"
          yes <- expr
          pToken "else"
          no <- expr
          pPure (conditional condition yes no)
      )

-- Guards are total Boolean decisions within one RHS, not pattern-matrix rows.
-- Recognize otherwise only immediately before the delimiter: existing names
-- and applications such as otherwise x remain ordinary Boolean expressions.
guardBranch :: String -> Parser (Maybe SExpr, SExpr)
guardBranch delimiter =
  do
    pToken "|"
    condition <-
      pChoice
        (pMap (\_ -> Nothing) (pTry (pBefore (pToken "otherwise") (pLook (pToken delimiter)))))
        (pMap Just expr)
    pSatisfy (eqString delimiter) (delimiter ++ " after guard condition")
    body <- expr
    pPure (condition, body)

guarded :: [(Maybe SExpr, SExpr)] -> Either String SExpr
guarded rows =
  case rows of
    [] -> Left "guard block requires a final otherwise branch"
    [(Nothing, body)] -> Right body
    (Nothing, _) : _ -> Left "otherwise must be the final guard branch"
    (Just condition, body) : rest ->
      mapEither (conditional condition body) (guarded rest)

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

letExpr :: Parser SExpr
letExpr =
  do
    pToken "let"
    block <- localBlock
    pToken "in"
    body <- expr
    pEither (bindBlock block body)

lambda :: Parser SExpr
lambda =
  do
    pToken "\\"
    args <- nonemptyPatternArguments
    pToken "->"
    body <- expr
    let names = concatMap Surface.patternVariables args
    if (length names == Set.size (Set.fromList compareString names))
      then pPure (Surface.function [(args, body)])
      else pFail "duplicate pattern variable"

caseExpr :: Parser SExpr
caseExpr =
  do
    pToken "case"
    scrutinee <- expr
    pToken "of"
    alternatives <- pBraces (pSepEndBy1 alternative (pToken ";"))
    pPure (SCase scrutinee alternatives)

alternative :: Parser SAlternative
alternative =
  do
    pattern <- patternP
    let plain = pThen (pToken "->") expr
    value <- pChoice plain (mlfGuardedBranches "->")
    pPure (SAlternative pattern value)

patternP :: Parser SPattern
patternP =
  pChainr
    (byMlfHaskell (pChoice negativeIntPattern patternApplication) patternApplication)
    (pMap (\_ a b -> constructorPattern ":" [a, b]) (pToken ":"))

-- A negative integer is a full pattern. Function and constructor arguments
-- still use atomic patterns, so x - 1 = ... keeps its infix binding head.
negativeIntPattern = pThen (pToken "-") (pMap (\n -> SIntPattern (0 - n)) naturalLiteral)

patternApplication :: Parser SPattern
patternApplication =
  pChoice
    ( pTry
        ( do
            name <-
              sourceOrMetadata
                (pChoice upperReference (pTry canonicalPatternName))
                upperReference
            pNot pExplicitOpenBrace
            fields <- patternArguments
            sourceOrMetadata (pPure (constructorPattern (sharedSourceName name) fields)) (pPure (constructorPattern name fields))
        )
    )
    patternAtom

canonicalPatternName :: Parser String
canonicalPatternName =
  pChoice
    (pTry metadataBuiltinName)
    (pParens (pThen (pToken ":") (pPure ":")))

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
patternArguments :: Parser [SPattern]
patternArguments =
  Parser
    ( \state ->
        let ordinary = pRun (pChoice nonemptyPatternArguments (pPure [])) state
         in case state of
              ParseState _ (Token text _ _ _ _ : _) _ syntax _ _ _ _ ->
                if isHaskellSurfaceSyntax syntax && (eqString text "=" || eqString text "->" || eqString text ")")
                  then seq (stateOffset state) (PSuccess [] state False)
                  else ordinary
              _ -> ordinary
    )

nonemptyPatternArguments :: Parser [SPattern]
nonemptyPatternArguments = pBind patternAtom (\first -> pMap (first :) patternArguments)

patternAtom :: Parser SPattern
patternAtom = sharedPatternAtom

sharedPatternAtom :: Parser SPattern
sharedPatternAtom =
  Parser
    ( \state ->
        let ordinary = pRun generalSharedPatternAtom state
         in case state of
              ParseState file tokens@(Token name _ _ _ _ : rest) end syntax allowTupleSections owner pkg _ ->
                if not (isHaskellSurfaceSyntax syntax)
                  then ordinary
                  else
                    let words = sharedReservedSet
                        accept variable =
                          PSuccess
                            (SDefaultPattern variable)
                            (ParseState file rest end syntax allowTupleSections owner pkg tokens)
                            True
                        first = if stringLength name == 0 then 0 else stringCodeAt name 0
                        asPattern = case rest of
                          Token next _ _ _ _ : _ -> eqString next "@"
                          [] -> False
                     in if eqString name "_"
                          then accept Nothing
                          else
                            if first
                              >= 97
                              && first
                              <= 122
                              && sharedIdentifier name
                              && not (Set.member compareString name words || asPattern)
                              then accept (Just name)
                              else ordinary
              _ -> ordinary
    )

generalSharedPatternAtom =
  pChoice
    ( pTry
        ( do
            name <- pChoice lowerIdentifier (pParens mlfOperatorName)
            pToken "@"
            pMap (SAsPattern name) sharedPatternAtom
        )
    )
    (pChoice (pThen (pToken "~") (pMap SLazyPattern sharedPatternAtom)) sharedBasicPatternAtom)

sharedBasicPatternAtom :: Parser SPattern
sharedBasicPatternAtom =
  pChoices
    [ pParens
        ( pChoice
            ( pTry
                ( pBefore
                    ( pChoices
                        [ pTry (pBefore negativeIntPattern (pLook (pToken ")"))),
                          pTry (pBefore (pMap (\op -> SDefaultPattern (Just op)) mlfOperatorName) (pLook (pToken ")"))),
                          pBind
                            (collectionItems ")" patternP)
                            (sourceTupleValue (SConstructorPattern "()" []) constructorPattern)
                        ]
                    )
                    (pLook (pToken ")"))
                )
            )
            annotatedVariable
        ),
      pMap
        ( foldr
            (\a b -> constructorPattern ":" [a, b])
            (constructorPattern "[]" [])
        )
        (pThen (pToken "[") (pBefore (collectionItems "]" patternP) (pToken "]"))),
      pMap (\b -> SConstructorPattern (sharedSourceName (if b then "True" else "False")) []) booleanLiteral,
      pMap (\text -> SOverloadedStringPattern text "$MLF.Primitive.==" "$MLF.Primitive.fromString") sourceStringLiteral,
      pMap SIntPattern naturalLiteral,
      do
        con <- pTry (do c <- upperReference; pExplicitOpenBrace; pPure c)
        fields <-
          pSepBy
            ( do
                f <- lowerReference
                pToken "="
                p <- patternP
                pPure (f, p)
            )
            (pToken ",")
        pToken "}"
        if length fields == Set.size (Set.fromList compareString (map fst fields))
          then pPure (SRecordPattern (sharedSourceName con) fields)
          else pFail "duplicate field in record pattern",
      pMap (\n -> SConstructorPattern (sharedSourceName n) []) upperReference,
      pMap SDefaultPattern patternField
    ]

annotatedVariable :: Parser SPattern
annotatedVariable =
  pTry
    ( do
        n <- pChoice lowerIdentifier (pParens mlfOperatorName)
        a <- pThen (pToken "::") annotation
        pLook (pToken ")")
        pPure (SAnnotatedPattern n a)
    )

patternField :: Parser (Maybe String)
patternField = pChoice (pMap (\_ -> Nothing) (pToken "_")) (pMap Just lowerIdentifier)

doExpr :: Parser SExpr
doExpr = sharedDoExpr

isVirtualToken :: Token -> Bool
isVirtualToken (Token _ sl sc el ec) = sl == el && sc == ec

pExplicitOpenBrace :: Parser String
pExplicitOpenBrace =
  do
    tok <- referenceToken
    if eqString (tokenText tok) "{" && not (isVirtualToken tok)
      then pToken "{"
      else pFail "explicit '{'"

recordExprBinding :: Parser (String, SExpr)
recordExprBinding =
  do
    field <- lowerReference
    pToken "="
    value <- expr
    pPure (field, value)

recordExprBindings :: Bool -> Parser [(String, SExpr)]
recordExprBindings allowEmpty =
  do
    fields <-
      if allowEmpty
        then pSepBy recordExprBinding (pToken ",")
        else pSepBy1 recordExprBinding (pToken ",")
    if length fields == Set.size (Set.fromList compareString (map fst fields))
      then pPure fields
      else pFail "duplicate field in record expression"

mlfRecordSuffixes :: Bool -> SExpr -> Parser SExpr
mlfRecordSuffixes allowConstruct base =
  do
    next <- referenceToken
    if eqString (tokenText next) "{" && not (isVirtualToken next)
      then do
        pToken "{"
        nextBase <-
          case if allowConstruct then base else SIntLit 0 of
            SConstructor con ->
              do
                fields <- recordExprBindings True
                pToken "}"
                pPure (SRecordConstruct con fields)
            _ ->
              do
                fields <- recordExprBindings False
                pToken "}"
                pPure (SRecordUpdate base fields)
        mlfRecordSuffixes False nextBase
      else pPure base

surfaceAtom :: Parser SExpr
surfaceAtom =
  Parser
    ( \state -> case pRun sharedAtom state of
        PSuccess base nextState used -> case nextState of
          ParseState _ (tok : _) _ syntax _ _ _ _ ->
            let t = tokenText tok
             in if isHaskellSurfaceSyntax syntax && stringLength t == 1 && stringCodeAt t 0 == 123 && not (isVirtualToken tok)
                  then
                    let first = tokenText (stateToken state)
                        bareCtor = stringLength first > 0 && let c = stringCodeAt first 0 in c >= 65 && c <= 90
                     in case pRun (mlfRecordSuffixes bareCtor base) nextState of
                          PSuccess updated final more -> PSuccess updated final (used || more)
                          PFailure message end more -> PFailure message end (used || more)
                  else PSuccess base nextState used
          _ -> PSuccess base nextState used
        failure -> failure
    )

atom :: Parser SExpr
atom = surfaceAtom

sharedAtom :: Parser SExpr
-- Keep the full alternative ordering on ambiguity or failed speculation.
-- Ordinary identifiers and literals can only succeed as one kind of atom.
sharedAtom =
  Parser
    ( \state -> case state of
        ParseState file (Token text sl sc el ec : rest) _ syntax _ sourceModule sourcePackage _ ->
          let first = stringCodeAt text 0
           in if stringLength text > 0 && first >= 97 && first <= 122
                then case pRun lowerIdentifier state of
                  PSuccess name end used ->
                    let value = SVar name
                        location = SourceSpan sourcePackage sourceModule file sl sc el ec
                     in PSuccess
                          ( case syntax of
                              MetadataSyntax -> value
                              SharedHaskellV1 -> SCallSite name location value
                              MlfHaskellV1 -> SCallSite name location value
                          )
                          end
                          used
                  _ -> pRun sharedAtomChoices state
                else
                  if stringLength text > 0 && first >= 48 && first <= 57
                    then case pRun (pChoice (pMap SDoubleLit doubleLiteral) (pMap SIntLit naturalLiteral)) state of
                      success@(PSuccess _ _ _) -> success
                      _ -> pRun sharedAtomChoices state
                    else
                      if stringLength text > 0 && first == 34
                        then pRun stringAtom state
                        else case directUpperAtom syntax text rest of
                          Nothing -> pRun sharedAtomChoices state
                          Just branch -> case pRun branch state of
                            success@(PSuccess _ _ _) -> success
                            _ -> pRun sharedAtomChoices state
        _ -> pRun sharedAtomChoices state
    )

-- An unqualified constructor cannot be a prefix operator. A single
-- qualifier before a lower-case identifier selects the located reference
-- parser, which still checks adjacency and the active profile. A dot
-- prefix such as ".+" or a longer path needs the full grammar.
directUpperAtom :: SourceSyntax -> String -> [Token] -> Maybe (Parser SExpr)
directUpperAtom syntax text rest =
  let first = stringCodeAt text 0
      constructor = Just (pMap (\name -> SConstructor (sharedSourceName name)) upperIdentifier)
      reserved = eqString text "True" || eqString text "False"
   in if stringLength text == 0 || first < 65 || first > 90 || reserved || not (sharedIdentifier text)
        then Nothing
        else case rest of
          [] -> constructor
          Token next _ _ _ _ : more ->
            -- Only inspect the leaf after a whole dot in shared source.
            -- A split operator never needs the following token.
            if not (textStartsAt next 0 ".")
              then constructor
              else
                if isSharedSyntax syntax && eqString next "."
                  then case more of
                    Token leaf _ _ _ _ : _ ->
                      let c = stringCodeAt leaf 0
                       in if stringLength leaf > 0 && c >= 97 && c <= 122
                            then Just locatedLowerReference
                            else Nothing
                    [] -> Nothing
                  else Nothing

parenthesizedAtom = mlfParenthesizedAtom

stringAtom :: Parser SExpr
stringAtom =
  pMap
    ( \text ->
        SApp
          (SVar "$MLF.Primitive.fromString")
          (Surface.sourceStringExpression text)
    )
    sourceStringLiteral

sharedAtomChoices =
  pChoices
    [ pParens parenthesizedAtom,
      sharedListExpression,
      doExpr,
      pMap (\b -> SConstructor (sharedSourceName (if b then "True" else "False"))) booleanLiteral,
      pMap SDoubleLit doubleLiteral,
      pMap SIntLit naturalLiteral,
      stringAtom,
      locatedLowerReference,
      pThen (pNot (pTry operatorReference)) (pMap (\name -> SConstructor (sharedSourceName name)) upperReference)
    ]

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

rangeTail first second =
  pThen
    (pToken "..")
    ( byMlfHaskell
        (pChoice (pThen (pLook (pToken "]")) (pPure (openRange first second))) (pMap (closedRange first second) expr))
        (pPure (openRange first second))
    )

sharedListExpression :: Parser SExpr
sharedListExpression =
  pBetween
    (pToken "[")
    (pToken "]")
    ( pChoice
        (pThen (pLook (pToken "]")) (pPure (SConstructor "[]")))
        ( do
            first <- expr
            pChoices
              [ pThen
                  (pToken "|")
                  ( do
                      qualifiers <- pSepBy1 listQualifier (pToken ",")
                      pEither (lowerListQualifiers qualifiers (sourceConsExpression first (SConstructor "[]")))
                  ),
                rangeTail first Nothing,
                pThen
                  (pToken ",")
                  ( do
                      second <- collectionElement "]" expr
                      pChoice
                        (rangeTail first (Just second))
                        ( pMap
                            (foldr sourceConsExpression (SConstructor "[]"))
                            (pMap (\rest -> first : second : rest) (collectionRest "]" expr))
                        )
                  ),
                pPure (sourceConsExpression first (SConstructor "[]"))
              ]
        )
    )

listQualifier :: Parser ListQualifier
listQualifier =
  pChoices
    [ pBind (pTry (pBefore patternP (pToken "<-"))) (\pattern -> pMap (ListGenerator pattern) expr),
      pTry
        ( do
            pToken "let"
            values <- localBlock
            pLook (pChoice (pToken ",") (pToken "]"))
            pPure (ListLet values)
        ),
      pMap ListGuard expr
    ]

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
collectionItems :: forall a. String -> Parser a -> Parser [a]
collectionItems closing item =
  pChoice
    (pThen (pLook (pToken closing)) (pPure []))
    ( do
        first <- item
        rest <- collectionRest closing item
        pPure (first : rest)
    )

collectionRest :: forall a. String -> Parser a -> Parser [a]
collectionRest closing item =
  do
    state <- pState
    let next = tokenText (stateToken state)
    if eqString next "|"
      then pFail "list comprehensions are not supported"
      else
        if eqString next ".."
          then pFail "list ranges are not supported"
          else
            if eqString next ","
              then do
                pToken ","
                value <- collectionElement closing item
                rest <- collectionRest closing item
                pPure (value : rest)
              else pPure []

collectionElement :: forall a. String -> Parser a -> Parser a
collectionElement closing item = do
  end <- pState
  if eqString (tokenText (stateToken end)) closing
    then pFail "trailing comma or missing collection element"
    else item

sourceTupleName :: Int -> Parser String
sourceTupleName arity =
  if arity >= 2 && arity <= 64
    then pPure ("(" ++ (foldr (++) "" (replicate (arity - 1) ",") ++ ")"))
    else pFail "tuple arity must be between 2 and 64"

sourceTupleValue :: forall a. a -> (String -> [a] -> a) -> [a] -> Parser a
sourceTupleValue unit construct values =
  case values of
    [] -> pPure unit
    [value] -> pPure value
    _ -> pMap (\name -> construct name values) (sourceTupleName (length values))

booleanLiteral :: Parser Bool
booleanLiteral = pChoice (pMap (\_ -> True) (pToken "True")) (pMap (\_ -> False) (pToken "False"))

naturalLiteral :: Parser Int
naturalLiteral =
  pBind
    ( pSatisfy
        ( \s ->
            ( (stringLength s > 0)
                && ( isDigit (stringCodeAt s 0)
                       && not
                         ( isFloating s
                             && not
                               ( (stringLength s > 1)
                                   && ((stringCodeAt s 1 == 120) || (stringCodeAt s 1 == 88))
                               )
                         )
                   )
            )
        )
        "integer"
    )
    (\s -> pEither (naturalValue s))

doubleLiteral :: Parser Double
doubleLiteral =
  pTry
    ( do
        spelling <-
          pSatisfy
            ( \s ->
                ( (stringLength s > 0)
                    && ( isDigit (stringCodeAt s 0)
                           && ( isFloating s
                                  && not
                                    ( (stringLength s > 1)
                                        && ((stringCodeAt s 1 == 120) || (stringCodeAt s 1 == 88))
                                    )
                              )
                       )
                )
            )
            "Double"
        let value = readDouble spelling
        if ((andInt (doubleToBits value) 9218868437227405312) == 9218868437227405312)
          then pFail "non-finite Double literal"
          else pPure value
    )

sourceStringLiteral :: Parser SourceString
sourceStringLiteral =
  pBind
    (pSatisfy (\s -> ((stringLength s > 0) && (stringCodeAt s 0 == 34))) "string literal")
    (\s -> pEither (sourceStringValue s))

annotation :: Parser SAnnotation
annotation =
  do
    syntax <- pSourceSyntax
    if isSharedSyntax syntax
      then do
        ty <- typ
        pEither (validateSharedScheme ty)
        pPure (SAnnotation [] ty)
      else do
        variables <-
          pOption
            []
            ( pThen
                (pToken "exists")
                (pBefore (pSome (byMlfHaskell typeVariable identifier)) (pToken "."))
            )
        if (length variables /= length (nubBy eqString variables))
          then pFail "duplicate existential variable"
          else pMap (SAnnotation variables) typ

typeVariable :: Parser String
typeVariable = do
  byMlfHaskell (pNot (pChoice (pToken "exists") (pToken "bot"))) (pPure ())
  lowerIdentifier

typ :: Parser SType
typ =
  pChoices
    [ quantified,
      do
        ps <- context
        body <- typ
        pPure (SQualified ps body),
      pChainr typeApp (pMap (\_ -> SArrow) (pToken "->"))
    ]

quantified :: Parser SType
quantified =
  do
    pToken "forall"
    binders <- pSome typeBinder
    pToken "."
    body <- typ
    pPure (foldr (\(f, n, b) t -> SForall f n b t) body binders)

typeBinder :: Parser (Flag, String, SType)
typeBinder =
  sourceOrMetadata
    ( pChoice
        ( pParens
            ( do
                name <- typeVariable
                let kindBound = pThen (pToken "::") (pMap (\k -> (Flexible, name, case k of Star -> SBottom; _ -> SBottomKind k)) kindParser)
                    bound flag token = pThen (pToken token) (pMap (flag,name,) typ)
                byMlfHaskell (pChoices [kindBound, bound Flexible ">=", bound Rigid "="]) kindBound
            )
        )
        (pMap (\name -> (Flexible, name, SBottom)) typeVariable)
    )
    metadataTypeBinder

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

typeApp :: Parser SType
typeApp =
  pMap
    ( \types ->
        case types of
          [] -> SBottom
          first : rest -> foldl applyType first rest
    )
    (pSome typeAtom)

applyType :: SType -> SType -> SType
applyType f a =
  case f of
    SCon n args -> SCon n (append args [a])
    _ -> STypeApp f a

typeAtom :: Parser SType
typeAtom = metadataAtom (\name -> SCon name []) ordinaryTypeAtom

ordinaryTypeAtom :: Parser SType
ordinaryTypeAtom =
  sourceOrMetadata
    ( pChoices
        [ sourceTupleTypeAtom,
          sourceListTypeAtom,
          byMlfHaskell
            (pChoice (pThen (pToken "bot") (pPure SBottom)) (pMap STVar typeVariable))
            (pMap STVar typeVariable),
          pMap (\n -> SCon (sharedSourceName n) []) upperReference
        ]
    )
    metadataTypeAtom

metadataTypeAtom :: Parser SType
metadataTypeAtom =
  pChoices [sourceTupleTypeAtom, sourceListTypeAtom, pMap (\_ -> SBottom) (pChoice (pToken "bot") (pToken "⊥")), pMap STVar lowerIdentifier, pMap (\n -> SCon n []) upperReference]

sourceTupleTypeAtom :: Parser SType
sourceTupleTypeAtom =
  pParens
    ( pChoice
        ( pBind
            (pSome (pToken ","))
            (\commas -> pMap (\n -> SCon n []) (sourceTupleName (1 + length commas)))
        )
        (pBind (collectionItems ")" typ) (sourceTupleValue (SCon "()" []) SCon))
    )

sourceListTypeAtom :: Parser SType
sourceListTypeAtom =
  pThen
    (pToken "[")
    ( pBefore
        ( pChoice
            (pThen (pLook (pToken "]")) (pPure (SCon "[]" [])))
            (pMap (\ty -> SCon "[]" [ty]) typ)
        )
        (pToken "]")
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
    derivedNames <- derivingClause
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
    derivedNames <- derivingClause
    sharedSyntax <- pMap isSharedSyntax pSourceSyntax
    let constructors = [ConstructorDecl ctor [field]]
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
    derived <- pEither (buildDerivedInstances sharedSyntax name parameters constructors recordFields derivedNames)
    pPure (decl, derived, (name, ctor), recordFields)

derivingClause :: Parser [String]
derivingClause =
  pOption
    []
    ( do
        pToken "deriving"
        pChoice
          (pParens (pSepBy upperReference (pToken ",")))
          (pMap (\n -> [n]) upperReference)
    )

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

fieldType :: Parser Field
fieldType =
  pChoice
    ( do
        pToken "forall"
        binders <- pSome parameter
        pToken "."
        body <- fieldType
        pPure (foldr (\(n, k) b -> Quantified n k b) body binders)
    )
    (pChainr fieldApplication (pMap (\_ -> Function) (pToken "->")))

fieldApplication :: Parser Field
fieldApplication =
  pMap
    ( \fields ->
        case fields of
          [] -> Parameter ""
          first : rest -> foldl applyField first rest
    )
    (pSome fieldAtom)

applyField :: Field -> Field -> Field
applyField f a =
  case f of
    Applied n fields -> Applied n (append fields [a])
    _ -> Application f a

fieldAtom :: Parser Field
fieldAtom =
  sourceOrMetadata
    (pChoice (pTry (pMap (\name -> Applied name []) metadataBuiltinName)) ordinaryFieldAtom)
    (metadataAtom (\name -> Applied name []) ordinaryFieldAtom)

ordinaryFieldAtom :: Parser Field
ordinaryFieldAtom =
  sourceOrMetadata
    ( pChoices
        [ pParens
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
    [ pParens (pBind (collectionItems ")" fieldType) (sourceTupleValue (Applied "()" []) Applied)),
      pMap
        (\ty -> Applied "[]" [ty])
        (pThen (pToken "[") (pBefore fieldType (pToken "]"))),
      pMap (\n -> Applied n []) upperReference,
      pMap Parameter lowerIdentifier
    ]

sharedOrdinaryLegacyWords :: [String]
sharedOrdinaryLegacyWords = ["exists", "bot"]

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
        mapM_ (\(SPredicate _ arguments) -> mapM_ validateSharedMonotype arguments) predicates
        validateSharedType False body
    SArrow a b ->
      do
        validateSharedType False a
        validateSharedType False b
    SCon _ arguments -> mapM_ validateSharedMonotype arguments
    STypeApp f a ->
      do
        validateSharedType False f
        validateSharedMonotype a
    STVar _ -> Right ()
    _ -> Left "bottom types are outside shared-haskell-v1"

validateSharedMonotype :: SType -> Either String ()
validateSharedMonotype ty =
  case ty of
    SForall _ _ _ _ -> Left "impredicative type arguments are outside shared-haskell-v1"
    SQualified _ _ -> Left "qualified type arguments are outside shared-haskell-v1"
    SArrow a b ->
      do
        validateSharedMonotype a
        validateSharedMonotype b
    STypeApp a b ->
      do
        validateSharedMonotype a
        validateSharedMonotype b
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
    SourceFrontendDecls [] [] _ _ [] [] -> True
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
            mapM_ (\(SPredicate _ args) -> mapM_ validateSharedMonotype args) supers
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
            mapM_ (\(SPredicate _ args) -> mapM_ validateSharedMonotype args) context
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
validateSurfaceImport syntax (Import name _ _ _) = do
  when
    (eqString name "Prelude")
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

sharedDoExpr :: Parser SExpr
sharedDoExpr =
  do
    pToken "do"
    statements <- pBraces (pSepEndBy1 sharedStatement (pToken ";"))
    case reverse statements of
      SharedThen result : rest ->
        pEither
          ( runFresh
              (append (Desugar.allNames result) (concatMap sharedStatementNames rest))
              (lowerSharedStatements (reverse rest) result)
          )
      _ -> pFail "a shared do block must end with an expression"

sharedStatement :: Parser SharedStatement
sharedStatement =
  pChoices
    [ pTry
        ( do
            located <-
              pWithSpan
                ( do
                    pattern <- patternP
                    pToken "<-"
                    value <- expr
                    pPure (pattern, value)
                )
            case located of
              (location, (pattern, value)) -> pPure (SharedBind pattern value location)
        ),
      pTry
        ( do
            pToken "let"
            values <- localBlock
            pLook (pChoice (pToken ";") (pToken "}"))
            pPure (SharedLet values)
        ),
      pMap SharedThen expr
    ]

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

operatorName :: Parser String
operatorName = mlfOperatorName

mlfOperatorName = pSatisfy mlfValueOperator "value operator"

operatorReference :: Parser String
operatorReference = operatorReferenceWith qualifiedName operatorName

operatorReferenceWith build suffix = do
  prefixes <- pMany (pTry (byMlfHaskell mlfQualifier (pBefore upperIdentifier (pSymbolPrefix "."))))
  item <- suffix
  pPure (build prefixes item)

-- Both prefix and infix references consume the final operator token in full.
-- Save its endpoint while parsing, including a suffix split from ".+", so a
-- short reference never measures the two unconsumed token-list suffixes.
operatorReferenceSpan :: Parser (SourceSpan, String)
operatorReferenceSpan = do
  original <- pState
  first <- referenceToken
  located <-
    operatorReferenceWith
      ( \prefixes (final, name) ->
          (final, qualifiedName prefixes name)
      )
      ( do
          final <- referenceToken
          name <- operatorName
          pPure (final, name)
      )
  case original of
    ParseState file _ _ _ _ sourceModule sourcePackage _ ->
      let final = fst located
       in pPure
            ( SourceSpan
                sourcePackage
                sourceModule
                file
                (tokenLine first)
                (tokenColumn first)
                (tokenEndLine final)
                (tokenEndColumn final),
              snd located
            )

parenthesizedOperatorReference :: Parser SExpr
parenthesizedOperatorReference =
  pBind
    (pBefore operatorReferenceSpan (pLook (pToken ")")))
    ( \(location, name) -> do
        syntax <- pSourceSyntax
        case syntax of
          MetadataSyntax -> pPure (SVar name)
          _ -> pPure (SCallSite (operatorLeaf name) location (SVar name))
    )

bindingName :: Parser String
bindingName =
  pChoice
    ( sourceOrMetadata
        lowerIdentifier
        (pChoices [lowerIdentifier, pToken "exists", pToken "bot"])
    )
    (pParens operatorName)

valueReference :: Parser String
valueReference = pChoice lowerReference (pParens operatorReference)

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

mlfInfixItem :: Parser SInfixItem
mlfInfixItem =
  pChoice
    (pThen (pToken ":") (pPure (SInfixItem ":" True Nothing)))
    ( do
        (location, name) <- operatorReferenceSpan
        pPure (SInfixItem name False (Just location))
    )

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
    then SConstructor name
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

resolveInfixChainWith ::
  Bool ->
  (SInfixItem -> Either String Fixity) ->
  (SInfixItem -> SExpr) ->
  (SExpr -> Either String SExpr) ->
  Fixity ->
  SExpr ->
  [(SInfixItem, SExpr)] ->
  Either String (SExpr, Maybe Fixity, [(SInfixItem, SExpr)])
resolveInfixChainWith allowUnaryNeg lookupFixity itemExpr resolveSub =
  let headStep enclosing first rest =
        case first of
          SUnaryNeg inner ->
            if not allowUnaryNeg
              then Left "unary negation is outside shared-haskell-v1"
              else
                if precedence enclosing < 6
                  then do
                    (value, _, remaining) <- headStep (InfixLeft 6) inner rest
                    tailStep enclosing (negateOperand value) (Just (InfixLeft 6)) remaining
                  else Left "prefix minus requires parentheses after this operator"
          _ ->
            do
              first' <- resolveSub first
              tailStep enclosing first' Nothing rest
      tailStep enclosing left topFixity rest =
        case rest of
          [] -> Right (left, topFixity, [])
          (item, nextHead) : more ->
            do
              fixity <- lookupFixity item
              shift <- bindsToRight enclosing fixity
              if shift
                then do
                  (right, _, after) <- headStep fixity nextHead more
                  tailStep enclosing (SApp (SApp (itemExpr item) left) right) (Just fixity) after
                else Right (left, topFixity, rest)
   in headStep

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

surfaceInfixExpr :: Parser SExpr
surfaceInfixExpr = do
  syntax <- pSourceSyntax
  raw <- mlfFlatInfixExpr
  if isSharedSyntax syntax then pEither (resolveSharedInfix raw) else pPure raw

mlfSignedOperand :: Parser SExpr
mlfSignedOperand =
  Parser
    ( \state -> case state of
        ParseState _ (token : _) _ _ _ _ _ _ ->
          if eqString (tokenText token) "-"
            then pRun (pThen (pToken "-") (pMap SUnaryNeg mlfSignedOperand)) state
            else pRun operand state
        _ -> pRun operand state
    )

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

mlfFlatInfixExpr :: Parser SExpr
mlfFlatInfixExpr =
  pBind
    mlfSignedOperand
    ( \first ->
        Parser
          ( \state -> case state of
              ParseState _ [] _ _ _ _ _ _ -> PSuccess first state False
              ParseState _ (token : _) _ _ _ _ _ _ ->
                if closesExpression (tokenText token)
                  then PSuccess first state False
                  else
                    pRun
                      ( do
                          items <-
                            pMany
                              ( do
                                  item <- pTry mlfInfixItem
                                  rhs <- mlfSignedOperand
                                  pPure (item, rhs)
                              )
                          pPure (buildInfixChain first items)
                      )
                      state
          )
    )

mlfFlatInfixTailWithSection :: SExpr -> [(SInfixItem, SExpr)] -> Parser (Either SExpr SExpr)
mlfFlatInfixTailWithSection first acc =
  do
    next <-
      Parser
        ( \state -> case state of
            ParseState _ (token : _) _ _ _ _ _ _ ->
              if closesExpression (tokenText token)
                then PSuccess Nothing state False
                else pRun (pOptional (pTry mlfInfixItem)) state
            _ -> pRun (pOptional (pTry mlfInfixItem)) state
        )
    case next of
      Nothing -> pPure (Right (buildInfixChain first (reverse acc)))
      Just item ->
        pChoice
          ( pThen
              (pLook (pToken ")"))
              (pPure (Left (SLeftSection (buildInfixChain first (reverse acc)) item)))
          )
          ( do
              rhs <- mlfSignedOperand
              mlfFlatInfixTailWithSection first ((item, rhs) : acc)
          )

negateOperand value = case value of
  SDoubleLit d -> SDoubleLit (SharedSyntax.negateDouble d)
  _ -> negateValue value

tupleSectionSlot :: Parser (Maybe SExpr)
tupleSectionSlot =
  do
    state <- pState
    let next = tokenText (stateToken state)
    if eqString next "," || eqString next ")"
      then pPure Nothing
      else pMap Just expr

tupleSectionTail :: Int -> [Maybe SExpr] -> Parser [Maybe SExpr]
tupleSectionTail count acc =
  do
    state <- pState
    let next = tokenText (stateToken state)
    if eqString next ","
      then
        if count >= 64
          then pThen (sourceTupleName 65) (pPure [])
          else do
            pToken ","
            slot <- tupleSectionSlot
            let nextCount = count + 1
                nextAcc = slot : acc
            seq nextCount (seq nextAcc (tupleSectionTail nextCount nextAcc))
      else pPure (reverse acc)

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

buildTupleSection :: [Maybe SExpr] -> Parser SExpr
buildTupleSection slots = do
  ctorName <- sourceTupleName (length slots)
  if all isNothing slots
    then pPure (SConstructor ctorName)
    else
      let present = presentTupleExprs slots
       in if length present == length slots
            then pPure (foldl SApp (SConstructor ctorName) present)
            else do
              syntax <- pSourceSyntax
              case syntax of
                MetadataSyntax -> pFail "tuple sections are not supported in metadata syntax"
                _ -> do
                  allowed <- pAllowTupleSections
                  unless
                    allowed
                    (pFail "tuple sections in shared-haskell-v1 require {-# LANGUAGE TupleSections #-}")
                  pEither
                    ( runFresh
                        (concatMap Desugar.allNames present)
                        ( do
                            pair <- allocateTupleSlots slots
                            case pair of
                              (params, args) ->
                                let tupleExpr = foldl SApp (SConstructor ctorName) args
                                 in freshPure (foldr (\p acc -> SLam p Nothing acc) tupleExpr params)
                        )
                    )

mlfParenthesizedExpr = do
  syntax <- pSourceSyntax
  start <- pState
  first <- mlfSignedOperand
  part <- mlfFlatInfixTailWithSection first []
  case part of
    Left sectionExpr ->
      if isSharedSyntax syntax
        then pEither (resolveSharedInfix sectionExpr)
        else pPure sectionExpr
    Right raw -> do
      value <- if isSharedSyntax syntax then pEither (resolveSharedInfix raw) else pPure raw
      annotated <- expressionAnnotation start value
      slots <- tupleSectionTail 1 [Just annotated]
      case slots of
        [_] -> pPure (if isSharedSyntax syntax then annotated else parenthesizeInfix annotated)
        _ -> buildTupleSection slots

mlfParenthesizedAtom =
  Parser
    ( \state -> case state of
        ParseState _ (token : rest) _ syntax _ _ _ _ ->
          let text = tokenText token
              first = stringCodeAt text 0
              simple = (first >= 97 && first <= 122) || (first >= 48 && first <= 57) || first == 40 || first == 34
           in if stringLength text > 0 && (simple || isJust (directUpperAtom syntax text rest))
                then pRun mlfParenthesizedExpr state
                else pRun mlfParenthesizedAtomChoices state
        _ -> pRun mlfParenthesizedAtomChoices state
    )

mlfParenthesizedAtomChoices =
  pChoices
    [ pThen (pLook (pToken ")")) (pPure (SConstructor "()")),
      pThen
        (pToken ",")
        ( do
            second <- tupleSectionSlot
            slots <- tupleSectionTail 2 [second, Nothing]
            buildTupleSection slots
        ),
      pMap infixItemExpr (pTry (pBefore mlfInfixItem (pLook (pToken ")")))),
      pTry
        ( do
            syntax <- pSourceSyntax
            unless (isSharedSyntax syntax) (pFail "not shared")
            pBefore (pMap SIntLit (pThen (pToken "-") (pMap (\n -> 0 - n) naturalLiteral))) (pLook (pToken ")"))
        ),
      pThen
        (pNot (pToken "-"))
        ( do
            syntax <- pSourceSyntax
            item <- pTry mlfInfixItem
            right <- mlfFlatInfixExpr
            pLook (pToken ")")
            if isSharedSyntax syntax
              then pEither (resolveSharedInfix (SRightSection item right))
              else pPure (SRightSection item right)
        ),
      mlfParenthesizedExpr
    ]
