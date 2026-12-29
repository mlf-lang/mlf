-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.PreparedLibraryLiteral (rawLibrary, rawLibraryPieces) where

import qualified Bootstrap.Module as Modules
import qualified Bootstrap.BinaryCodec as W
import qualified Bootstrap.BuiltinPreludeLiteral as L
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.PreparedLibraries as P
import qualified Bootstrap.Separate as Separate
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

-- An installed open object is one exact byte image plus its checked header.
-- Ordinary package decoding supplies its fragments when an IR body is needed;
-- no second AST can claim that image's identity.
unitInterface value = case value of
  Separate.UnitInterface identity dependencies exports declarations classes instances bindings fingerprint ->
    L.application
      "UnitInterface"
      [ L.string identity,
        L.list (L.pair L.string L.string) dependencies,
        L.list L.entity exports,
        L.list L.declaration declarations,
        L.list L.sourceClass classes,
        L.list (L.pair L.string L.sourceInstance) instances,
        L.list (L.pair L.string L.typeLiteral) bindings,
        L.string fingerprint
      ]

source value = case value of
  P.LibrarySource identity path text digest syntax ->
    L.application
      "LibrarySource"
      [L.string identity, L.string path, L.string text, L.string digest, L.sourceSyntax syntax]

mode :: PreludeMode -> String
mode value = case value of
  ImplicitPrelude -> "ImplicitPrelude"
  NoImplicitPrelude -> "NoImplicitPrelude"

rawLibrary :: P.RawLibrary -> IO (Either String String)
rawLibrary value = do
  result <- rawLibraryPieces value
  ioReturn
    ( mapEither
        ( \(definitions, expression) ->
            "let { " ++ definitions ++ " } in " ++ expression
        )
        result
    )

fragmentPiece value serial =
  let pieces = L.termPieces (Separate.objectTerm value) serial
      label = "mlfLiteralUnit" ++ showInt (L.pieceNext pieces)
      definition =
        label
          ++ " :: () -> UnitObject;\n"
          ++ label
          ++ " _ = "
          ++ L.application "UnitObject" [unitInterface (Separate.objectInterface value), L.pieceText pieces]
          ++ ";\n"
   in L.TermPieces
        (L.pieceNext pieces + 1)
        (append (L.pieceDefinitions pieces) [definition])
        ("(" ++ label ++ " ())")

closedObjectPiece value serial =
  let units = L.listPieces (map fragmentPiece (Artifact.objectFragments value)) serial
      label = "mlfLiteralObject" ++ showInt (L.pieceNext units)
      rendered = case value of
        Artifact.OpenCrateObject _ _ -> panic "open literal dispatch invariant"
        Artifact.CrateObject iface _ -> L.application "CrateObject" [L.interface iface, L.pieceText units]
        Artifact.EnvelopeCrateObject iface _ ->
          L.application "EnvelopeCrateObject" [L.interface iface, L.pieceText units]
      definition = label ++ " :: () -> CrateObject;\n" ++ label ++ " _ = " ++ rendered ++ ";\n"
   in L.TermPieces (L.pieceNext units + 1) (append (L.pieceDefinitions units) [definition]) ("(" ++ label ++ " ())")

encodedPiece metadata digest iface image serial =
  L.TermPieces
    serial
    []
    ( L.application
        "EncodedLibraryObject"
        [ L.string metadata,
          L.string digest,
          L.interface iface,
          "(" ++ L.objectLiteral (fst image) ++ ", " ++ L.objectLiteral (snd image) ++ ")"
        ]
    )

recordedPiece :: [Artifact.CrateInterface] -> P.LibraryObject -> Int -> IO (Either String L.TermPieces)
recordedPiece headers recorded serial = do
  actual <- P.readLibraryObject headers recorded
  case actual of
    Left message -> ioReturn (Left message)
    Right object -> case if Artifact.envelopeMarked object || Artifact.openMarked object
      then checkObject object
      else Right () of
      Left message -> ioReturn (Left message)
      Right () -> case recorded of
        P.EncodedLibraryObject metadata digest iface image ->
          ioReturn (Right (encodedPiece metadata digest iface image serial))
        P.LibraryObject metadata digest value -> case value of
          Artifact.OpenCrateObject iface package -> case Open.packageBytesChecked package of
            Left message -> ioReturn (Left message)
            Right bytes -> do
              actualHash <- byteArrayDigest bytes
              if not (eqString actualHash digest)
                then ioReturn (Left "prepared object image SHA mismatch")
                else do
                  size <- lengthByteArray bytes
                  image <- L.compilerImageFields bytes size
                  ioReturn (Right (encodedPiece metadata digest iface image serial))
          _ ->
            let pieces = closedObjectPiece value serial
             in ioReturn
                  ( Right
                      ( L.TermPieces
                          (L.pieceNext pieces)
                          (L.pieceDefinitions pieces)
                          (L.application "LibraryObject" [L.string metadata, L.string digest, L.pieceText pieces])
                      )
                  )

recordedPieces headers entries serial = case entries of
  [] -> ioReturn (Right (L.TermPieces serial [] "[]"))
  entry : rest -> do
    first <- recordedPiece headers entry serial
    case first of
      Left message -> ioReturn (Left message)
      Right pieces -> do
        later <- recordedPieces headers rest (L.pieceNext pieces)
        ioReturn
          ( mapEither
              ( \tail ->
                  L.TermPieces
                    (L.pieceNext tail)
                    (append (L.pieceDefinitions pieces) (L.pieceDefinitions tail))
                    ("(" ++ L.pieceText pieces ++ " : " ++ L.pieceText tail ++ ")")
              )
              later
          )

rawLibraryPieces :: P.RawLibrary -> IO (Either String (String, String))
rawLibraryPieces value = case value of
  P.RawLibrary identity schema prelude sources objects witnesses -> do
    result <- recordedPieces (map P.libraryInterface objects) objects 0
    ioReturn
      ( mapEither
          ( \pieces ->
              ( concatStringList (L.pieceDefinitions pieces),
                L.application
                  "RawLibrary"
                  [ L.string identity,
                    L.string schema,
                    mode prelude,
                    L.list source sources,
                    L.pieceText pieces,
                    L.list L.sourceModule witnesses
                  ]
              )
          )
          result
      )

-- Meter the values that the literal printer will actually see. The DC
-- section deliberately omits instance method bodies, so success of the
-- binary writer cannot stand in for this check. Suspend each sibling list
-- and run one loop even for a very deep term. No wire tags, interning or
-- rendered text are needed. A shared child is charged at every occurrence.
data Pending
  = Enter !Int (Int -> [Pending] -> [Pending])
  | Label !Int String
  | Siblings !Int [Int -> Pending]
  | More ([Pending] -> [Pending])
  | Columns (() -> Int)

pushFields :: [Int -> Pending] -> Int -> [Pending] -> [Pending]
pushFields fields depth tail = case fields of
  [] -> tail
  first : rest -> first depth : Siblings depth rest : tail

branch :: [Int -> Pending] -> Int -> Pending
branch children depth = Enter depth (pushFields children)

countText :: String -> Int -> Pending
countText text depth = Label depth text

scalar :: forall a. a -> Int -> Pending
scalar _ = branch []

countPrimitive :: Primitive -> Int -> Pending
countPrimitive p = branch [scalar p]

countList :: forall a. (a -> Int -> Pending) -> [a] -> Int -> Pending
countList visit values depth =
  let walk d items rest = case items of
        [] -> rest
        item : more -> visit item d : More (walk d more) : rest
   in Enter depth (\d -> walk d values)

countMaybe :: forall a. (a -> Int -> Pending) -> Maybe a -> Int -> Pending
countMaybe visit value depth = case value of
  Nothing -> branch [] depth
  Just child -> branch [visit child] depth

countPair :: forall a b. (a -> Int -> Pending) -> (b -> Int -> Pending) -> (a, b) -> Int -> Pending
countPair f g (x, y) depth = branch [f x, g y] depth

countTriple :: forall a b c. (a -> Int -> Pending) -> (b -> Int -> Pending) -> (c -> Int -> Pending) -> (a, b, c) -> Int -> Pending
countTriple f g h (x, y, z) depth = branch [f x, g y, h z] depth

-- The printer expands projections and instantiations. Their old compact
-- forms could charge MORE text than the raw AST. After charging every
-- expanded child, also cover possible packed decimal fields: up to 6 bytes
-- for a length prefix, 23 per signed Int (20 digits including sign plus
-- framing), 4 for a head slot and flags (0..63). Only 16..4096 rows can
-- pack. This is deliberately conservative, without building a column.
columnBranch :: forall a. [a] -> Int -> [Int -> Pending] -> Int -> Pending
columnBranch rows price children depth =
  Enter depth (\d rest ->
    let finish _ = case W.boundedLength 4096 rows of
          Right n -> if n >= 16 then price * n else 0
          Left _ -> 0
     in pushFields children d (Columns finish : rest))

countKind :: Kind -> Int -> Pending
countKind value depth = case value of
  Star -> branch [] depth
  KArrow x0 x1 -> branch [countKind x0, countKind x1] depth

countFlag :: Flag -> Int -> Pending
countFlag value depth = case value of
  Flexible -> branch [] depth
  Rigid -> branch [] depth

countField :: Field -> Int -> Pending
countField value depth = case value of
  Parameter x0 -> branch [countText x0] depth
  Function x0 x1 -> branch [countField x0, countField x1] depth
  Applied x0 x1 -> branch [countText x0, (countList countField) x1] depth
  Application x0 x1 -> branch [countField x0, countField x1] depth
  Quantified x0 x1 x2 -> branch [countText x0, countKind x1, countField x2] depth

countConstructorDecl :: ConstructorDecl -> Int -> Pending
countConstructorDecl value depth = case value of
  ConstructorDecl x0 x1 -> branch [countText x0, (countList countField) x1] depth

countDataDecl :: DataDecl -> Int -> Pending
countDataDecl value depth = case value of
  DataDecl x0 x1 x2 -> branch [countText x0, (countList countText) x1, (countList countConstructorDecl) x2] depth
  DataDeclK x0 x1 x2 -> branch [countText x0, (countList (countPair countText countKind)) x1, (countList countConstructorDecl) x2] depth

countXTyVar :: XTyVar -> Int -> Pending
countXTyVar value depth = case value of
  XTyVar x0 -> branch [scalar x0] depth

countXName :: XName -> Int -> Pending
countXName value depth = case value of
  XName x0 x1 -> branch [scalar x0, countText x1] depth

countXType :: XType -> Int -> Pending
countXType value depth = case value of
  XVar x0 -> branch [countXTyVar x0] depth
  XBot -> branch [] depth
  XBotKind x0 -> branch [countKind x0] depth
  XArrow x0 x1 -> branch [countXType x0, countXType x1] depth
  XCon x0 x1 -> branch [countText x0, (countList countXType) x1] depth
  XApply x0 x1 -> branch [countXType x0, countXType x1] depth
  XForall x0 x1 x2 -> branch [countXTyVar x0, countXType x1, countXType x2] depth

countXComputation :: XComputation -> Int -> Pending
countXComputation value depth = case value of
  XRefl -> branch [] depth
  XBottom x0 -> branch [countXType x0] depth
  XHyp x0 -> branch [countXTyVar x0] depth
  XInner x0 -> branch [countXComputation x0] depth
  XOuter x0 x1 -> branch [countXTyVar x0, countXComputation x1] depth
  XElim -> branch [] depth
  XIntro x0 -> branch [countXTyVar x0] depth
  XIntroKind x0 x1 -> branch [countXTyVar x0, countKind x1] depth
  XThen x0 x1 -> branch [countXComputation x0, countXComputation x1] depth

countXTerm :: XTerm -> Int -> Pending
countXTerm value depth = case value of
  XVarTerm x0 -> branch [countXName x0] depth
  XAbs x0 x1 x2 -> branch [countXName x0, countXType x1, countXTerm x2] depth
  XApp x0 x1 -> branch [countXTerm x0, countXTerm x1] depth
  XTypeAbs x0 x1 x2 -> branch [countXTyVar x0, countXType x1, countXTerm x2] depth
  XTypeApp x0 x1 -> branch [countXTerm x0, countXComputation x1] depth
  XLet x0 x1 x2 -> branch [countXName x0, countXTerm x1, countXTerm x2] depth
  XLetRec x0 x1 -> branch [(countList (countTriple countXName countXType countXTerm)) x0, countXTerm x1] depth
  XIntTerm x0 -> branch [scalar x0] depth
  XDoubleTerm x0 -> branch [scalar x0] depth
  XBoolTerm x0 -> branch [scalar x0] depth
  XStringTerm x0 -> branch [countText x0] depth
  XPrimitive x0 x1 -> branch [countPrimitive x0, (countList countXType) x1] depth
  XConstructor x0 x1 -> branch [countText x0, (countList countXType) x1] depth
  XCase x0 x1 x2 -> branch [countXTerm x0, countXType x1, (countList countXAlternative) x2] depth
  XWithData x0 x1 -> branch [(countList countDataDecl) x0, countXTerm x1] depth
  XProjection rows selected ->
    columnBranch rows 75 [countList (countTriple countXName countXTyVar (countMaybe countXTyVar)) rows, countXName selected] depth
  XInstantiationSpine head rows ->
    columnBranch rows 33 [countXName head, countList (countTriple countText scalar countXTerm) rows] depth

countXPattern :: XPattern -> Int -> Pending
countXPattern value depth = case value of
  XConstructorPattern x0 x1 -> branch [countText x0, (countList (countMaybe countXName)) x1] depth
  XDefaultPattern x0 -> branch [(countMaybe countXName) x0] depth

countXAlternative :: XAlternative -> Int -> Pending
countXAlternative value depth = case value of
  XAlternative x0 x1 -> branch [countXPattern x0, countXTerm x1] depth

countSType :: SType -> Int -> Pending
countSType value depth = case value of
  STVar x0 -> branch [countText x0] depth
  SBottom -> branch [] depth
  SBottomKind x0 -> branch [countKind x0] depth
  SArrow x0 x1 -> branch [countSType x0, countSType x1] depth
  SCon x0 x1 -> branch [countText x0, (countList countSType) x1] depth
  STypeApp x0 x1 -> branch [countSType x0, countSType x1] depth
  SForall x0 x1 x2 x3 -> branch [countFlag x0, countText x1, countSType x2, countSType x3] depth
  SQualified x0 x1 -> branch [(countList countSPredicate) x0, countSType x1] depth

countSAnnotation :: SAnnotation -> Int -> Pending
countSAnnotation value depth = case value of
  SAnnotation x0 x1 -> branch [(countList countText) x0, countSType x1] depth

countRecursiveMode :: RecursiveMode -> Int -> Pending
countRecursiveMode value depth = case value of
  InferRecursive -> branch [] depth
  CheckRecursive x0 -> branch [countSAnnotation x0] depth

countSourceSpan :: SourceSpan -> Int -> Pending
countSourceSpan value depth = case value of
  SourceSpan x0 x1 x2 x3 x4 x5 x6 -> branch [countText x0, countText x1, countText x2, scalar x3, scalar x4, scalar x5, scalar x6] depth

countSourceString :: SourceString -> Int -> Pending
countSourceString value depth = case value of
  ScalarString x0 -> branch [countText x0] depth
  CharString x0 -> branch [(countList scalar) x0] depth

countEvidenceRole :: EvidenceRole -> Int -> Pending
countEvidenceRole value depth = case value of
  GivenEvidence -> branch [] depth
  SuperclassEvidence -> branch [] depth
  InstanceEvidence -> branch [] depth

countBinder :: Binder -> Int -> Pending
countBinder value depth = case value of
  Binder x0 x1 -> branch [scalar x0, countText x1] depth

countTermRef :: TermRef -> Int -> Pending
countTermRef value depth = case value of
  LexicalRef x0 -> branch [countText x0] depth
  LocalRef x0 -> branch [countBinder x0] depth
  DeclRef x0 x1 -> branch [scalar x0, countText x1] depth

countScopeOwner :: ScopeOwner -> Int -> Pending
countScopeOwner value depth = case value of
  ModuleScope x0 -> branch [scalar x0] depth
  InstanceScope x0 -> branch [scalar x0] depth
  GlobalScope -> branch [] depth

countCandidateEnvironment :: CandidateEnvironment -> Int -> Pending
countCandidateEnvironment value depth = case value of
  CandidateEnvironment x0 x1 -> branch [countScopeOwner x0, (countList (countPair countEvidenceRole countTermRef)) x1] depth

countSExpr :: SExpr -> Int -> Pending
countSExpr value depth = case value of
  SVar x0 -> branch [countText x0] depth
  SConstructor x0 -> branch [countText x0] depth
  SLam x0 x1 x2 -> branch [countText x0, (countMaybe countSAnnotation) x1, countSExpr x2] depth
  SApp x0 x1 -> branch [countSExpr x0, countSExpr x1] depth
  SLet x0 x1 x2 -> branch [countText x0, countSExpr x1, countSExpr x2] depth
  SAnn x0 x1 -> branch [countSExpr x0, countSAnnotation x1] depth
  SSignature x0 x1 -> branch [countSExpr x0, countSAnnotation x1] depth
  SIntLit x0 -> branch [scalar x0] depth
  SDoubleLit x0 -> branch [scalar x0] depth
  SBoolLit x0 -> branch [scalar x0] depth
  SStringLit x0 -> branch [countText x0] depth
  SPrimitive x0 -> branch [countPrimitive x0] depth
  SCase x0 x1 -> branch [countSExpr x0, (countList countSAlternative) x1] depth
  SDo x0 x1 -> branch [(countList countSStatement) x0, countSExpr x1] depth
  SEquations x0 -> branch [(countList (countPair (countList countSPattern) countSExpr)) x0] depth
  SLetRec x0 x1 -> branch [(countList (countTriple countText countRecursiveMode countSExpr)) x0, countSExpr x1] depth
  SWanted x0 x1 -> branch [countText x0, (countList (countPair countEvidenceRole countText)) x1] depth
  SChecked x0 x1 -> branch [countSType x0, countSExpr x1] depth
  SSourceDefinition x0 -> branch [countSExpr x0] depth
  SCallSite x0 x1 x2 -> branch [countText x0, countSourceSpan x1, countSExpr x2] depth
  SSharedBind x0 x1 x2 x3 x4 -> branch [countSPattern x0, countSExpr x1, countSExpr x2, countSExpr x3, countSExpr x4] depth
  SInfixChain x0 x1 -> branch [countSExpr x0, (countList (countPair countSInfixItem countSExpr)) x1] depth
  SLeftSection x0 x1 -> branch [countSExpr x0, countSInfixItem x1] depth
  SRightSection x0 x1 -> branch [countSInfixItem x0, countSExpr x1] depth
  SUnaryNeg x0 -> branch [countSExpr x0] depth
  SRecordConstruct x0 x1 -> branch [countText x0, (countList (countPair countText countSExpr)) x1] depth
  SRecordUpdate x0 x1 -> branch [countSExpr x0, (countList (countPair countText countSExpr)) x1] depth
  SGuard x0 x1 x2 -> branch [countSExpr x0, countSExpr x1, countSExpr x2] depth
  SGuardFail -> branch [] depth
  SFixityScope x0 x1 -> branch [(countList countFixityDecl) x0, countSExpr x1] depth
  SLocalLambda x0 x1 x2 -> branch [countBinder x0, (countMaybe countSAnnotation) x1, countSExpr x2] depth
  SLocalLet x0 x1 x2 -> branch [countBinder x0, countSExpr x1, countSExpr x2] depth
  SLocalRec x0 x1 -> branch [(countList (countTriple countBinder countRecursiveMode countSExpr)) x0, countSExpr x1] depth
  SLocalUse x0 -> branch [countBinder x0] depth
  SGlobal x0 x1 -> branch [scalar x0, countText x1] depth
  SDeclScope x0 x1 -> branch [(countList scalar) x0, countSExpr x1] depth
  SGivenScope x0 x1 -> branch [(countList countText) x0, countSExpr x1] depth
  SWantedScope x0 x1 -> branch [countText x0, countCandidateEnvironment x1] depth
  SWantedRefs x0 x1 -> branch [countText x0, (countList (countPair countEvidenceRole countTermRef)) x1] depth
  SBindDictionaries x0 x1 -> branch [(countList countText) x0, countSExpr x1] depth
  SApplyDictionaries x0 x1 -> branch [countTermRef x0, (countList countText) x1] depth

countSPattern :: SPattern -> Int -> Pending
countSPattern value depth = case value of
  SConstructorPattern x0 x1 -> branch [countText x0, (countList (countMaybe countText)) x1] depth
  SDefaultPattern x0 -> branch [(countMaybe countText) x0] depth
  SNestedPattern x0 x1 -> branch [countText x0, (countList countSPattern) x1] depth
  SAnnotatedPattern x0 x1 -> branch [countText x0, countSAnnotation x1] depth
  SIntPattern x0 -> branch [scalar x0] depth
  SStringPattern x0 -> branch [countText x0] depth
  SOverloadedStringPattern text equality conversion -> branch [countSourceString text, countText equality, countText conversion] depth
  SBoolPattern x0 -> branch [scalar x0] depth
  SAsPattern x0 x1 -> branch [countText x0, countSPattern x1] depth
  SLazyPattern x0 -> branch [countSPattern x0] depth
  SInfixPatternChain x0 x1 -> branch [countSPattern x0, (countList (countPair countText countSPattern)) x1] depth
  SRecordPattern x0 x1 -> branch [countText x0, (countList (countPair countText countSPattern)) x1] depth
  SLocalConstructorPattern x0 x1 -> branch [countText x0, (countList (countMaybe countBinder)) x1] depth
  SLocalVariablePattern x0 -> branch [countBinder x0] depth
  SLocalAnnotatedPattern x0 x1 -> branch [countBinder x0, countSAnnotation x1] depth
  SLocalAsPattern x0 x1 -> branch [countBinder x0, countSPattern x1] depth
  SIndexedStringPattern x0 x1 x2 -> branch [countSourceString x0, countTermRef x1, countTermRef x2] depth

countSAlternative :: SAlternative -> Int -> Pending
countSAlternative value depth = case value of
  SAlternative x0 x1 -> branch [countSPattern x0, countSExpr x1] depth

countSStatement :: SStatement -> Int -> Pending
countSStatement value depth = case value of
  SDoBind x0 x1 -> branch [countSPattern x0, countSExpr x1] depth
  SDoThen x0 -> branch [countSExpr x0] depth
  SDoLet x0 x1 x2 -> branch [countText x0, (countMaybe countSAnnotation) x1, countSExpr x2] depth
  SDoLetRec x0 -> branch [(countList (countTriple countText countRecursiveMode countSExpr)) x0] depth

countSPredicate :: SPredicate -> Int -> Pending
countSPredicate value depth = case value of
  SPredicate x0 x1 -> branch [countText x0, (countList countSType) x1] depth
  SQuantifiedPredicate x0 x1 x2 x3 ->
    branch
      [ (countList (countPair countText (countMaybe countKind))) x0,
        (countList countSPredicate) x1,
        countText x2,
        (countList countSType) x3
      ]
      depth

countSClassDecl :: SClassDecl -> Int -> Pending
countSClassDecl value depth = case value of
  SClassDecl x0 x1 x2 x3 -> branch [countText x0, (countList (countPair countText countKind)) x1, (countList countSPredicate) x2, (countList (countPair countText countSType)) x3] depth

countSInstanceDecl :: SInstanceDecl -> Int -> Pending
countSInstanceDecl value depth = case value of
  SInstanceDecl x0 x1 x2 x3 x4 -> branch [(countList (countPair countText countKind)) x0, (countList countSPredicate) x1, countText x2, (countList countSType) x3, (countList (countPair countText countSExpr)) x4] depth

countRole :: Modules.Role -> Int -> Pending
countRole value depth = case value of
  Modules.Value -> branch [] depth
  Modules.Datatype -> branch [] depth
  Modules.Class -> branch [] depth
  Modules.Constructor x0 -> branch [countText x0] depth
  Modules.Method x0 -> branch [countText x0] depth
  Modules.BuiltinType -> branch [] depth
  Modules.Primitive x0 -> branch [countPrimitive x0] depth
  Modules.Boolean x0 -> branch [scalar x0] depth
  Modules.ManagedConstraint -> branch [] depth
  Modules.TypeSynonym -> branch [] depth
  Modules.FieldSelector x0 -> branch [countText x0] depth

countEntity :: Modules.Entity -> Int -> Pending
countEntity value depth = case value of
  Modules.Entity x0 x1 x2 -> branch [countText x0, countText x1, countRole x2] depth

countFixity :: Fixity -> Int -> Pending
countFixity value depth = case value of
  InfixLeft x0 -> branch [scalar x0] depth
  InfixRight x0 -> branch [scalar x0] depth
  InfixNone x0 -> branch [scalar x0] depth

countTypeSynonymDecl :: TypeSynonymDecl -> Int -> Pending
countTypeSynonymDecl value depth = case value of
  TypeSynonymDecl x0 x1 x2 -> branch [countText x0, (countList (countPair countText countKind)) x1, countSType x2] depth

countSInfixItem :: SInfixItem -> Int -> Pending
countSInfixItem value depth = case value of
  SInfixItem x0 x1 x2 -> branch [countText x0, scalar x1, (countMaybe countSourceSpan) x2] depth

countFixityDecl :: FixityDecl -> Int -> Pending
countFixityDecl value depth = case value of
  FixityDecl x0 x1 -> branch [countFixity x0, (countList countText) x1] depth

countFrontendMetadata :: Modules.FrontendMetadata -> Int -> Pending
countFrontendMetadata value depth = case value of
  Modules.FrontendMetadata x0 x1 x2 x3 x4 x5 x6 -> branch [(countList (countPair countEntity countFixity)) x0, (countList countTypeSynonymDecl) x1, (countList (countTriple countText countText countText)) x2, (countList (countTriple countText countText (countList countText))) x3, (countList (countTriple countText countText countText)) x4, (countList (countTriple countText (countList scalar) countText)) x5, (countList (countPair countText (countList (countPair (countList scalar) (countList scalar))))) x6] depth

countUnit :: Separate.UnitInterface -> Int -> Pending
countUnit value = case value of
  Separate.UnitInterface a b c d e f g h ->
    branch
      [ countText a,
        countList (countPair countText countText) b,
        countList countEntity c,
        countList countDataDecl d,
        countList countSClassDecl e,
        countList (countPair countText countSInstanceDecl) f,
        countList (countPair countText countXType) g,
        countText h
      ]

countInterface :: Artifact.CrateInterface -> Int -> Pending
countInterface value = case value of
  Artifact.CrateInterface a b c d e f g h i j k l m n ->
    branch
      [ countText a,
        countList (countTriple countText countText countText) b,
        countList countText c,
        countList (countPair countText (countList countEntity)) d,
        countList (countPair countText (countList countText)) e,
        countList countDataDecl f,
        countList countSClassDecl g,
        countList (countPair countText countSInstanceDecl) h,
        countList countDataDecl i,
        countList (countPair countText countXType) j,
        countText k,
        countText l,
        countList (countPair countText scalar) m,
        countFrontendMetadata n
      ]

countFragment :: Separate.UnitObject -> Int -> Pending
countFragment value =
  branch
    [countUnit (Separate.objectInterface value), countXTerm (Separate.objectTerm value)]

countObject :: Artifact.CrateObject -> Int -> Pending
countObject value = case value of
  Artifact.OpenCrateObject iface package ->
    branch
      [ countInterface iface,
        countList
          ( \(owner, fragment) ->
              branch
                [ countText owner,
                  countList countDataDecl (Open.declarations (Open.context fragment)),
                  countList (countPair countXName countXType) (Open.parameters fragment),
                  countXTerm (Open.body fragment)
                ]
          )
          (Open.packageFragments package)
      ]
  _ ->
    branch
      [ scalar False,
        countInterface (Artifact.objectInterface value),
        countList countFragment (Artifact.objectFragments value)
      ]

measure :: Artifact.CrateEnvelopeLimits -> [Pending] -> Int -> Int -> Either String ()
measure limits tasks nodes bytes =
  let work n b = Artifact.envelopeAdd "literal expanded work" (Artifact.envelopeMaxWork limits) n b
      advance depth = do
        ensure (depth <= W.maxDepth W.defaultLimits) "prepared literal input depth limit exceeded"
        next <- Artifact.envelopeAdd "literal expanded nodes" (Artifact.envelopeMaxNodes limits) nodes 1
        _ <- work next bytes
        Right next
      charge n amount rest = do
        total <- Artifact.envelopeAdd "literal expanded text" (Artifact.envelopeMaxText limits) bytes amount
        _ <- work n total
        seq total (measure limits rest n total)
   in case tasks of
        [] -> Right ()
        task : rest -> case task of
          Siblings depth fields -> measure limits (pushFields fields depth rest) nodes bytes
          More resume -> measure limits (resume rest) nodes bytes
          Columns amount -> charge nodes (amount ()) rest
          Enter depth children -> do
            next <- advance depth
            seq next (measure limits (children (depth + 1) rest) next bytes)
          Label depth text -> do
            next <- advance depth
            size <- W.utf8Size (Artifact.envelopeMaxText limits - bytes) text
            charge next size rest

checkObjectWith :: Artifact.CrateEnvelopeLimits -> Artifact.CrateObject -> Either String ()
checkObjectWith limits value = do
  ensure (Artifact.envelopeValidLimits limits) "invalid prepared literal input limits"
  measure limits [countObject value 1] 0 0

checkObject :: Artifact.CrateObject -> Either String ()
checkObject value = do
  checkObjectWith Artifact.crateEnvelopeLimits value
  case value of
    Artifact.OpenCrateObject _ package -> mapM_ (compose Open.audit snd) (Open.packageFragments package)
    _ -> mapEither (\_ -> ()) (Artifact.envelopePrepareMarkedLink Artifact.crateEnvelopeLimits value)
