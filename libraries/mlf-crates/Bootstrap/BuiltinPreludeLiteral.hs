-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.BuiltinPreludeLiteral where

import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactStructure as Structure
import qualified Bootstrap.Bitstream as W
import qualified Bootstrap.BuiltinPreludeContext as Context
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.SourceInference as Source
import qualified Bootstrap.Std as L
import Bootstrap.Types
import qualified Bootstrap.Unicode as Unicode
import qualified Bootstrap.X.Pretty as Pretty
import MLF.Primitive

-- This is a structural source-literal printer, not a source translator or
-- checker. It preserves constructor tags, identities, list order and map
-- shape. The generated consumer uses the ordinary shared source syntax.
application :: String -> [String] -> String
application constructor arguments = case arguments of
  [] -> constructor
  _ -> "(" ++ L.intercalate " " (constructor : arguments) ++ ")"

list :: forall a. (a -> String) -> [a] -> String
list render values = "[" ++ L.intercalate "," (L.map render values) ++ "]"

pair :: forall a b. (a -> String) -> (b -> String) -> (a, b) -> String
pair first second (a, b) = "(" ++ first a ++ "," ++ second b ++ ")"

triple :: forall a b c. (a -> String) -> (b -> String) -> (c -> String) -> (a, b, c) -> String
triple first second third (a, b, c) =
  "(" ++ first a ++ "," ++ second b ++ "," ++ third c ++ ")"

maybe :: forall a. (a -> String) -> Maybe a -> String
maybe render value = case value of
  Nothing -> "Nothing"
  Just body -> application "Just" [render body]

integer :: Int -> String
integer value = if value < 0 then "(" ++ showInt value ++ ")" else showInt value

boolean :: Bool -> String
boolean value = if value then "True" else "False"

unit :: () -> String
unit value = case value of () -> "()"

-- Decimal rendering is unnecessary here: the primitive reconstructs the
-- exact IEEE bits, including negative zero and non-finite payloads.
double :: Double -> String
double value = application "doubleFromBits" [integer (doubleToBits value)]

string :: String -> String
string value = "\"" ++ concatStringList (stringParts value 0 (stringLength value)) ++ "\""

stringParts :: String -> Int -> Int -> [String]
stringParts value offset size =
  if offset >= size
    then []
    else
      let scalar = stringCodeAt value offset
          quoted =
            if scalar < 128 || Unicode.isPrint scalar
              then Pretty.escapeScalar scalar
              else "\\" ++ showInt scalar ++ "\\&"
       in quoted : stringParts value (offset + 1) size

map :: forall a b. (a -> String) -> (b -> String) -> Map a b -> String
map key value entries = case entries of
  MapEmpty -> "MapEmpty"
  MapNode size k v left right ->
    application
      "MapNode"
      [integer size, key k, value v, map key value left, map key value right]

mapString :: forall a. (a -> String) -> Map String a -> String
mapString = map string

set :: forall a. (a -> String) -> Set a -> String
set value entries = case entries of
  Set tree -> application "Set" [map value unit tree]

kind :: Kind -> String
kind value = case value of
  Star -> "Star"
  KArrow domain result -> application "KArrow" [kind domain, kind result]

flag :: Flag -> String
flag value = case value of Flexible -> "Flexible"; Rigid -> "Rigid"

field :: Field -> String
field value = case value of
  Parameter n -> application "Parameter" [string n]
  Function a b -> application "Function" [field a, field b]
  Applied n arguments -> application "Applied" [string n, list field arguments]
  Application a b -> application "Application" [field a, field b]
  Quantified n k body -> application "Quantified" [string n, kind k, field body]

constructor :: ConstructorDecl -> String
constructor value = case value of
  ConstructorDecl n fields -> application "ConstructorDecl" [string n, list field fields]

declaration :: DataDecl -> String
declaration value = case value of
  DataDecl n parameters constructors ->
    application
      "DataDecl"
      [string n, list string parameters, list constructor constructors]
  DataDeclK n parameters constructors ->
    application
      "DataDeclK"
      [string n, list (pair string kind) parameters, list constructor constructors]

primitive :: Primitive -> String
primitive value = case value of
  PIOReturn -> "PIOReturn"
  PIOBind -> "PIOBind"
  PPutStr -> "PPutStr"
  PPutStrLn -> "PPutStrLn"
  PGetLine -> "PGetLine"
  PPrintInt -> "PPrintInt"
  PConcatString -> "PConcatString"
  PShowInt -> "PShowInt"
  PAddInt -> "PAddInt"
  PSubInt -> "PSubInt"
  PEqInt -> "PEqInt"
  PLtInt -> "PLtInt"
  PEqString -> "PEqString"
  PIfThenElse -> "PIfThenElse"
  PMulInt -> "PMulInt"
  PQuotInt -> "PQuotInt"
  PRemInt -> "PRemInt"
  PReadInt -> "PReadInt"
  PAddDouble -> "PAddDouble"
  PSubDouble -> "PSubDouble"
  PMulDouble -> "PMulDouble"
  PDivDouble -> "PDivDouble"
  PSqrtDouble -> "PSqrtDouble"
  PEqDouble -> "PEqDouble"
  PLtDouble -> "PLtDouble"
  PIntToDouble -> "PIntToDouble"
  PFormatDouble -> "PFormatDouble"
  PNewIntArray -> "PNewIntArray"
  PReadIntArray -> "PReadIntArray"
  PWriteIntArray -> "PWriteIntArray"
  PLengthIntArray -> "PLengthIntArray"
  PNewDoubleArray -> "PNewDoubleArray"
  PReadDoubleArray -> "PReadDoubleArray"
  PWriteDoubleArray -> "PWriteDoubleArray"
  PLengthDoubleArray -> "PLengthDoubleArray"
  PNewByteArray -> "PNewByteArray"
  PReadByteArray -> "PReadByteArray"
  PWriteByteArray -> "PWriteByteArray"
  PLengthByteArray -> "PLengthByteArray"
  PByteArrayFromString -> "PByteArrayFromString"
  PPutBytes -> "PPutBytes"
  PGetByteLine -> "PGetByteLine"
  PNewIntTable -> "PNewIntTable"
  PReadIntTable -> "PReadIntTable"
  PWriteIntTable -> "PWriteIntTable"
  PAndInt -> "PAndInt"
  PStringLength -> "PStringLength"
  PStringCodeAt -> "PStringCodeAt"
  PStringSlice -> "PStringSlice"
  PStringFromCode -> "PStringFromCode"
  PCompareString -> "PCompareString"
  PReadDouble -> "PReadDouble"
  PDoubleToBits -> "PDoubleToBits"
  PDoubleFromBits -> "PDoubleFromBits"
  PSeq -> "PSeq"
  PPanic -> "PPanic"
  PReadFile -> "PReadFile"
  PWriteFile -> "PWriteFile"
  PFileExists -> "PFileExists"
  PCanonicalPath -> "PCanonicalPath"
  PGetArgCount -> "PGetArgCount"
  PGetArg -> "PGetArg"
  PPutErr -> "PPutErr"
  PExitWith -> "PExitWith"
  PGetExecutablePath -> "PGetExecutablePath"
  PGetContents -> "PGetContents"
  PSTReturn -> "PSTReturn"
  PSTBind -> "PSTBind"
  PRunST -> "PRunST"
  PNewSTArray -> "PNewSTArray"
  PReadSTArray -> "PReadSTArray"
  PWriteSTArray -> "PWriteSTArray"
  PLengthSTArray -> "PLengthSTArray"
  PGetEnv -> "PGetEnv"
  PSetEnv -> "PSetEnv"
  PUnsetEnv -> "PUnsetEnv"
  PRunProcess -> "PRunProcess"
  PListDirectory -> "PListDirectory"
  PDirectoryExists -> "PDirectoryExists"
  PFileDigest -> "PFileDigest"
  PAcquireFileLock -> "PAcquireFileLock"
  PReleaseFileLock -> "PReleaseFileLock"
  PProcessSupervisor -> "PProcessSupervisor"
  PAsyncScopeNew -> "PAsyncScopeNew"
  PAsyncScopeClose -> "PAsyncScopeClose"
  PAsyncNewCompletion -> "PAsyncNewCompletion"
  PAsyncResolveCompletion -> "PAsyncResolveCompletion"
  PAsyncReadCompletion -> "PAsyncReadCompletion"
  PAsyncSubscribeCompletion -> "PAsyncSubscribeCompletion"
  PAsyncSubscriptionStatus -> "PAsyncSubscriptionStatus"
  PAsyncCancelSubscription -> "PAsyncCancelSubscription"
  PAsyncStep -> "PAsyncStep"
  PAsyncEnqueue -> "PAsyncEnqueue"
  PAsyncDelay -> "PAsyncDelay"
  PAsyncWait -> "PAsyncWait"
  PTextToChars -> "PTextToChars"
  PTextFromChars -> "PTextFromChars"
  PCharCode -> "PCharCode"
  PCharFromCode -> "PCharFromCode"
  PUserError -> "PUserError"
  PIOError -> "PIOError"
  PCatchIOError -> "PCatchIOError"
  PIOErrorString -> "PIOErrorString"
  PEmptyCallStack -> "PEmptyCallStack"
  PPushCallStack -> "PPushCallStack"
  PPrettyCallStack -> "PPrettyCallStack"
  PIOErrorWithStack -> "PIOErrorWithStack"
  PConcatStringList -> "PConcatStringList"
  POrInt -> "POrInt"
  PXorInt -> "PXorInt"
  PShiftLInt -> "PShiftLInt"
  PShiftRInt -> "PShiftRInt"
  PUnsignedShiftRInt -> "PUnsignedShiftRInt"
  PCountLeadingZerosInt -> "PCountLeadingZerosInt"
  PCountTrailingZerosInt -> "PCountTrailingZerosInt"
  PPopCountInt -> "PPopCountInt"
  PIntToInteger -> "PIntToInteger"
  PIntegerToInt -> "PIntegerToInt"
  PAddInteger -> "PAddInteger"
  PSubInteger -> "PSubInteger"
  PMulInteger -> "PMulInteger"
  PQuotInteger -> "PQuotInteger"
  PRemInteger -> "PRemInteger"
  PEqInteger -> "PEqInteger"
  PLtInteger -> "PLtInteger"
  PShowInteger -> "PShowInteger"
  PReadInteger -> "PReadInteger"
  PIntegerToDouble -> "PIntegerToDouble"
  PUnsignedLtInt -> "PUnsignedLtInt"
  PReadByteFileOrError -> "PReadByteFileOrError"
  PWriteByteFileOrError -> "PWriteByteFileOrError"
  PByteArrayDigest -> "PByteArrayDigest"
  PFreezeSTArray -> "PFreezeSTArray"
  PSTToIO -> "PSTToIO"
  PByteArrayCRC32 -> "PByteArrayCRC32"
  PPackStringFields -> "PPackStringFields"
  PStringUtf8Length -> "PStringUtf8Length"
  PByteArrayEqual -> "PByteArrayEqual"
  POpenByteReaderOrError -> "POpenByteReaderOrError"
  PReadByteRangeOrError -> "PReadByteRangeOrError"
  POpenByteWriterOrError -> "POpenByteWriterOrError"
  PWriteByteSliceOrError -> "PWriteByteSliceOrError"
  PCloseByteHandleOrError -> "PCloseByteHandleOrError"
  PSha256StartOrError -> "PSha256StartOrError"
  PSha256FeedOrError -> "PSha256FeedOrError"
  PSha256FeedByteBufOrError -> "PSha256FeedByteBufOrError"
  PSha256FinishOrError -> "PSha256FinishOrError"
  PSha256Abort -> "PSha256Abort"
  PNewByteBufOrError -> "PNewByteBufOrError"
  PByteBufPutU8 -> "PByteBufPutU8"
  PByteBufPutVarInt -> "PByteBufPutVarInt"
  PByteBufPutUtf8 -> "PByteBufPutUtf8"
  PByteBufPutSlice -> "PByteBufPutSlice"
  PByteBufLengthOrError -> "PByteBufLengthOrError"
  PByteBufFinishOrError -> "PByteBufFinishOrError"
  PByteBufAbort -> "PByteBufAbort"
  PWriteByteBufOrError -> "PWriteByteBufOrError"
  PCopyByteArraySliceOrError -> "PCopyByteArraySliceOrError"
  PSinDouble -> "PSinDouble"
  PCosDouble -> "PCosDouble"
  PAtan2Double -> "PAtan2Double"
  PExpDouble -> "PExpDouble"
  PGpuQuote -> "PGpuQuote"
  PGpuDeviceNewOrError -> "PGpuDeviceNewOrError"
  PGpuBufferOrError -> "PGpuBufferOrError"
  PGpuTextureOrError -> "PGpuTextureOrError"
  PGpuPipelineOrError -> "PGpuPipelineOrError"
  PGpuSubmitGraphOrError -> "PGpuSubmitGraphOrError"
  PGpuReleaseOrError -> "PGpuReleaseOrError"
  PDecodeImageRgbaOrError -> "PDecodeImageRgbaOrError"

sourceType :: SType -> String
sourceType value = case value of
  STVar n -> application "STVar" [string n]
  SBottom -> "SBottom"
  SBottomKind k -> application "SBottomKind" [kind k]
  SArrow a b -> application "SArrow" [sourceType a, sourceType b]
  SCon n arguments -> application "SCon" [string n, list sourceType arguments]
  STypeApp a b -> application "STypeApp" [sourceType a, sourceType b]
  SForall permission n bound body ->
    application
      "SForall"
      [flag permission, string n, sourceType bound, sourceType body]
  SQualified predicates body -> application "SQualified" [list predicate predicates, sourceType body]

annotation :: SAnnotation -> String
annotation value = case value of
  SAnnotation variables ty -> application "SAnnotation" [list string variables, sourceType ty]

recursiveMode :: RecursiveMode -> String
recursiveMode value = case value of
  InferRecursive -> "InferRecursive"
  CheckRecursive signature -> application "CheckRecursive" [annotation signature]

sourceSpan :: SourceSpan -> String
sourceSpan value = case value of
  SourceSpan package file owner startLine startColumn endLine endColumn ->
    application
      "SourceSpan"
      [string package, string file, string owner, integer startLine, integer startColumn, integer endLine, integer endColumn]

indexLiteral :: forall d. V.Index d -> String
indexLiteral i = application "indexSlot" [integer (V.toInt i)]

binderLiteral :: Binder -> String
binderLiteral value = case value of
  Binder i hint -> application "Binder" [indexLiteral i, string hint]

termRefLiteral :: TermRef -> String
termRefLiteral value = case value of
  LexicalRef n -> application "LexicalRef" [string n]
  LocalRef b -> application "LocalRef" [binderLiteral b]
  DeclRef i n -> application "DeclRef" [indexLiteral i, string n]

scopeOwnerLiteral :: ScopeOwner -> String
scopeOwnerLiteral value = case value of
  ModuleScope i -> application "ModuleScope" [indexLiteral i]
  InstanceScope i -> application "InstanceScope" [indexLiteral i]
  GlobalScope -> "GlobalScope"

candidateEnvironmentLiteral :: CandidateEnvironment -> String
candidateEnvironmentLiteral value = case value of
  CandidateEnvironment owner refs ->
    application
      "CandidateEnvironment"
      [scopeOwnerLiteral owner, list (pair evidenceRole termRefLiteral) refs]

sourceExpression :: SExpr -> String
sourceExpression value = case value of
  SLocalLambda binder signature body -> application "SLocalLambda" [binderLiteral binder, maybe annotation signature, sourceExpression body]
  SLocalLet binder rhs body -> application "SLocalLet" [binderLiteral binder, sourceExpression rhs, sourceExpression body]
  SLocalRec definitions body -> application "SLocalRec" [list (triple binderLiteral recursiveMode sourceExpression) definitions, sourceExpression body]
  SLocalUse binder -> application "SLocalUse" [binderLiteral binder]
  SGlobal i n -> application "SGlobal" [indexLiteral i, string n]
  SDeclScope ids body -> application "SDeclScope" [list indexLiteral ids, sourceExpression body]
  SGivenScope names body -> application "SGivenScope" [list string names, sourceExpression body]
  SWantedScope n env -> application "SWantedScope" [string n, candidateEnvironmentLiteral env]
  SWantedRefs n xs -> application "SWantedRefs" [string n, list (pair evidenceRole termRefLiteral) xs]
  SVar n -> application "SVar" [string n]
  SConstructor n -> application "SConstructor" [string n]
  SLam n signature body -> application "SLam" [string n, maybe annotation signature, sourceExpression body]
  SBindDictionaries names body -> application "SBindDictionaries" [list string names, sourceExpression body]
  SApp a b -> application "SApp" [sourceExpression a, sourceExpression b]
  SApplyDictionaries function names -> application "SApplyDictionaries" [termRefLiteral function, list string names]
  SLet n a b -> application "SLet" [string n, sourceExpression a, sourceExpression b]
  SAnn body signature -> application "SAnn" [sourceExpression body, annotation signature]
  SSignature body signature -> application "SSignature" [sourceExpression body, annotation signature]
  SIntLit n -> application "SIntLit" [integer n]
  SDoubleLit n -> application "SDoubleLit" [double n]
  SBoolLit b -> application "SBoolLit" [boolean b]
  SStringLit text -> application "SStringLit" [string text]
  SPrimitive p -> application "SPrimitive" [primitive p]
  SCase body alternatives -> application "SCase" [sourceExpression body, list sourceAlternative alternatives]
  SDo statements body -> application "SDo" [list statement statements, sourceExpression body]
  SEquations equations -> application "SEquations" [list (pair (list sourcePattern) sourceExpression) equations]
  SLetRec definitions body ->
    application
      "SLetRec"
      [list (triple string recursiveMode sourceExpression) definitions, sourceExpression body]
  SWanted n candidates -> application "SWanted" [string n, list (pair evidenceRole string) candidates]
  SChecked ty body -> application "SChecked" [sourceType ty, sourceExpression body]
  SSourceDefinition body -> application "SSourceDefinition" [sourceExpression body]
  SCallSite n location body -> application "SCallSite" [string n, sourceSpan location, sourceExpression body]
  SSharedBind pattern action binding failure continuation ->
    application
      "SSharedBind"
      [sourcePattern pattern, sourceExpression action, sourceExpression binding, sourceExpression failure, sourceExpression continuation]
  SInfixChain first items ->
    application
      "SInfixChain"
      [sourceExpression first, list (pair infixItemLiteral sourceExpression) items]
  SLeftSection e op -> application "SLeftSection" [sourceExpression e, infixItemLiteral op]
  SRightSection op e -> application "SRightSection" [infixItemLiteral op, sourceExpression e]
  SUnaryNeg e -> application "SUnaryNeg" [sourceExpression e]
  SRecordConstruct con fields ->
    application
      "SRecordConstruct"
      [string con, list (pair string sourceExpression) fields]
  SRecordUpdate e fields ->
    application
      "SRecordUpdate"
      [sourceExpression e, list (pair string sourceExpression) fields]
  SGuard cond body fallback ->
    application
      "SGuard"
      [sourceExpression cond, sourceExpression body, sourceExpression fallback]
  SGuardFail -> "SGuardFail"
  SFixityScope fixities body ->
    application
      "SFixityScope"
      [list fixityDeclLiteral fixities, sourceExpression body]

fixityLiteral :: Fixity -> String
fixityLiteral value = case value of
  InfixLeft p -> application "InfixLeft" [integer p]
  InfixRight p -> application "InfixRight" [integer p]
  InfixNone p -> application "InfixNone" [integer p]

typeSynonymDeclLiteral :: TypeSynonymDecl -> String
typeSynonymDeclLiteral (TypeSynonymDecl n params ty) =
  application "TypeSynonymDecl" [string n, list (pair string kind) params, sourceType ty]

infixItemLiteral :: SInfixItem -> String
infixItemLiteral (SInfixItem op isCon span) =
  application "SInfixItem" [string op, boolean isCon, maybe sourceSpan span]

fixityDeclLiteral :: FixityDecl -> String
fixityDeclLiteral (FixityDecl f ops) =
  application "FixityDecl" [fixityLiteral f, list string ops]

recordFieldDeclLiteral :: RecordFieldDecl -> String
recordFieldDeclLiteral (RecordFieldDecl ty con fields) =
  application "RecordFieldDecl" [string ty, string con, list string fields]

classDependenciesLiteral = list (pair string (list (pair (list integer) (list integer))))

sourceFrontendDeclsLiteral :: SourceFrontendDecls -> String
sourceFrontendDeclsLiteral (SourceFrontendDecls fixities syns newtypes stricts records defaults fds allow) =
  application
    "SourceFrontendDecls"
    [ list fixityDeclLiteral fixities,
      list typeSynonymDeclLiteral syns,
      list (pair string string) newtypes,
      list (pair string (list boolean)) stricts,
      list recordFieldDeclLiteral records,
      list (triple string string sourceExpression) defaults,
      classDependenciesLiteral fds,
      boolean allow
    ]

frontendMetadataLiteral :: Modules.FrontendMetadata -> String
frontendMetadataLiteral (Modules.FrontendMetadata fixities syns newtypes records defaults stricts fds) =
  application
    "FrontendMetadata"
    [ list (pair entity fixityLiteral) fixities,
      list typeSynonymDeclLiteral syns,
      list (triple string string string) newtypes,
      list (triple string string (list string)) records,
      list (triple string string string) defaults,
      list (triple string (list boolean) string) stricts,
      classDependenciesLiteral fds
    ]

sourceString :: SourceString -> String
sourceString value = case value of
  ScalarString text -> application "ScalarString" [string text]
  CharString codes -> application "CharString" [list integer codes]

sourcePattern :: SPattern -> String
sourcePattern value = case value of
  SLocalConstructorPattern n fields -> application "SLocalConstructorPattern" [string n, list (maybe binderLiteral) fields]
  SConstructorPattern n fields -> application "SConstructorPattern" [string n, list (maybe string) fields]
  SLocalAsPattern binder inner -> application "SLocalAsPattern" [binderLiteral binder, sourcePattern inner]
  SLocalVariablePattern binder -> application "SLocalVariablePattern" [binderLiteral binder]
  SDefaultPattern n -> application "SDefaultPattern" [maybe string n]
  SNestedPattern n fields -> application "SNestedPattern" [string n, list sourcePattern fields]
  SAnnotatedPattern n signature -> application "SAnnotatedPattern" [string n, annotation signature]
  SLocalAnnotatedPattern binder signature -> application "SLocalAnnotatedPattern" [binderLiteral binder, annotation signature]
  SIntPattern n -> application "SIntPattern" [integer n]
  SStringPattern text -> application "SStringPattern" [string text]
  SIndexedStringPattern text eq from -> application "SIndexedStringPattern" [sourceString text, termRefLiteral eq, termRefLiteral from]
  SOverloadedStringPattern literal equality conversion ->
    application
      "SOverloadedStringPattern"
      [sourceString literal, string equality, string conversion]
  SBoolPattern b -> application "SBoolPattern" [boolean b]
  SAsPattern n body -> application "SAsPattern" [string n, sourcePattern body]
  SLazyPattern body -> application "SLazyPattern" [sourcePattern body]
  SInfixPatternChain first items ->
    application
      "SInfixPatternChain"
      [sourcePattern first, list (pair string sourcePattern) items]
  SRecordPattern con fields ->
    application
      "SRecordPattern"
      [string con, list (pair string sourcePattern) fields]

sourceAlternative :: SAlternative -> String
sourceAlternative value = case value of
  SAlternative pattern body -> application "SAlternative" [sourcePattern pattern, sourceExpression body]

statement :: SStatement -> String
statement value = case value of
  SDoBind pattern body -> application "SDoBind" [sourcePattern pattern, sourceExpression body]
  SDoThen body -> application "SDoThen" [sourceExpression body]
  SDoLet n signature body -> application "SDoLet" [string n, maybe annotation signature, sourceExpression body]
  SDoLetRec definitions -> application "SDoLetRec" [list (triple string recursiveMode sourceExpression) definitions]

predicate :: SPredicate -> String
predicate value = case value of
  SPredicate n arguments -> application "SPredicate" [string n, list sourceType arguments]
  SQuantifiedPredicate vars ctx n arguments ->
    application
      "SQuantifiedPredicate"
      [ list (pair string (maybe kind)) vars,
        list predicate ctx,
        string n,
        list sourceType arguments
      ]

sourceClass :: SClassDecl -> String
sourceClass value = case value of
  SClassDecl n parameters parents methods ->
    application
      "SClassDecl"
      [string n, list (pair string kind) parameters, list predicate parents, list (pair string sourceType) methods]

sourceInstance :: SInstanceDecl -> String
sourceInstance value = case value of
  SInstanceDecl variables predicates n arguments methods ->
    application
      "SInstanceDecl"
      [ list (pair string kind) variables,
        list predicate predicates,
        string n,
        list sourceType arguments,
        list (pair string sourceExpression) methods
      ]

evidenceRole :: EvidenceRole -> String
evidenceRole value = case value of
  GivenEvidence -> "GivenEvidence"
  SuperclassEvidence -> "SuperclassEvidence"
  InstanceEvidence -> "InstanceEvidence"

sourceSyntax :: SourceSyntax -> String
sourceSyntax value = case value of
  SharedHaskellV1 -> "SharedHaskellV1"
  MlfHaskellV1 -> "MlfHaskellV1"
  MetadataSyntax -> "MetadataSyntax"

members :: Members -> String
members value = case value of
  Abstract -> "Abstract"
  AllMembers -> "AllMembers"
  Members entries -> application "Members" [list string entries]

sourceExport :: Export -> String
sourceExport value = case value of
  ExportValue n -> application "ExportValue" [string n]
  ExportType n exported -> application "ExportType" [string n, members exported]
  ExportModule n -> application "ExportModule" [string n]

selection :: Selection -> String
selection value = case value of
  Everything -> "Everything"
  Only entries -> application "Only" [list sourceExport entries]
  Hiding entries -> application "Hiding" [list sourceExport entries]

sourceImport :: Import -> String
sourceImport value = case value of
  Import n qualified alias selected ->
    application
      "Import"
      [string n, boolean qualified, maybe string alias, selection selected]

sourceModule :: SourceModule -> String
sourceModule value = case value of
  SourceModule file n exports imports declarations classes instances values body syntax frontendDecls ->
    application
      "SourceModule"
      [ string file,
        maybe string n,
        maybe (list sourceExport) exports,
        list sourceImport imports,
        list declaration declarations,
        list sourceClass classes,
        list sourceInstance instances,
        list (triple string (maybe annotation) sourceExpression) values,
        maybe sourceExpression body,
        sourceSyntax syntax,
        sourceFrontendDeclsLiteral frontendDecls
      ]

variable :: XTyVar -> String
variable value = case value of XTyVar identity -> application "XTyVar" [integer identity]

name :: XName -> String
name value = case value of XName identity hint -> application "XName" [integer identity, string hint]

typeLiteral :: XType -> String
typeLiteral value = case value of
  XVar a -> application "XVar" [variable a]
  XBot -> "XBot"
  XBotKind k -> application "XBotKind" [kind k]
  XArrow a b -> application "XArrow" [typeLiteral a, typeLiteral b]
  XCon n arguments -> application "XCon" [string n, list typeLiteral arguments]
  XApply a b -> application "XApply" [typeLiteral a, typeLiteral b]
  XForall a bound body -> application "XForall" [variable a, typeLiteral bound, typeLiteral body]

computation :: XComputation -> String
computation value = case value of
  XRefl -> "XRefl"
  XBottom ty -> application "XBottom" [typeLiteral ty]
  XHyp a -> application "XHyp" [variable a]
  XInner body -> application "XInner" [computation body]
  XOuter a body -> application "XOuter" [variable a, computation body]
  XElim -> "XElim"
  XIntro a -> application "XIntro" [variable a]
  XIntroKind a k -> application "XIntroKind" [variable a, kind k]
  XThen first second -> application "XThen" [computation first, computation second]

term :: XTerm -> String
term value = case value of
  XVarTerm n -> application "XVarTerm" [name n]
  XAbs n ty body -> application "XAbs" [name n, typeLiteral ty, term body]
  XApp a b -> application "XApp" [term a, term b]
  XProjection binders selected ->
    application
      "XProjection"
      [list (triple name variable (maybe variable)) binders, name selected]
  XInstantiationSpine callee rows ->
    application
      "XInstantiationSpine"
      [name callee, list (triple string boolean term) rows]
  XTypeAbs a bound body -> application "XTypeAbs" [variable a, typeLiteral bound, term body]
  XTypeApp body proof -> application "XTypeApp" [term body, computation proof]
  XLet n a b -> application "XLet" [name n, term a, term b]
  XLetRec definitions body -> application "XLetRec" [list (triple name typeLiteral term) definitions, term body]
  XIntTerm n -> application "XIntTerm" [integer n]
  XDoubleTerm n -> application "XDoubleTerm" [double n]
  XBoolTerm b -> application "XBoolTerm" [boolean b]
  XStringTerm text -> application "XStringTerm" [string text]
  XPrimitive p arguments -> application "XPrimitive" [primitive p, list typeLiteral arguments]
  XConstructor n arguments -> application "XConstructor" [string n, list typeLiteral arguments]
  XCase body ty alternatives -> application "XCase" [term body, typeLiteral ty, list alternative alternatives]
  XWithData declarations body -> application "XWithData" [list declaration declarations, term body]

patternLiteral :: XPattern -> String
patternLiteral value = case value of
  XConstructorPattern n fields -> application "XConstructorPattern" [string n, list (maybe name) fields]
  XDefaultPattern n -> application "XDefaultPattern" [maybe name n]

alternative :: XAlternative -> String
alternative value = case value of
  XAlternative pattern body -> application "XAlternative" [patternLiteral pattern, term body]

role :: Modules.Role -> String
role value = case value of
  Modules.Value -> "Value"
  Modules.Datatype -> "Datatype"
  Modules.Class -> "Class"
  Modules.Constructor parent -> application "Constructor" [string parent]
  Modules.Method parent -> application "Method" [string parent]
  Modules.BuiltinType -> "BuiltinType"
  Modules.Primitive p -> application "Primitive" [primitive p]
  Modules.Boolean b -> application "Boolean" [boolean b]
  Modules.ManagedConstraint -> "ManagedConstraint"
  Modules.TypeSynonym -> "TypeSynonym"
  Modules.FieldSelector parent -> application "FieldSelector" [string parent]

entity :: Modules.Entity -> String
entity value = case value of
  Modules.Entity owner spelling entityRole -> application "Entity" [string owner, string spelling, role entityRole]

moduleSpace :: Modules.ModuleSpace -> String
moduleSpace value = case value of Modules.Terms -> "Terms"; Modules.Types -> "Types"

moduleInterface :: Modules.Interface -> String
moduleInterface value = case value of
  Modules.Interface entries -> application "Interface" [map (pair moduleSpace string) (set entity) entries]

names :: Modules.Names -> String
names value = case value of Modules.Names entries -> application "Names" [map entity string entries]

sourceContract :: Source.SourceContract -> String
sourceContract value = case value of
  Source.SourceContract ty classes protected ->
    application
      "SourceContract"
      [typeLiteral ty, list string classes, boolean protected]

interface :: Artifact.CrateInterface -> String
interface value = case value of
  Artifact.CrateInterface
    identity
    dependencies
    modules
    exports
    imports
    declarations
    classes
    instances
    lowered
    bindings
    entry
    fingerprint
    protection
    frontend ->
      application
        "CrateInterface"
        [ string identity,
          list (triple string string string) dependencies,
          list string modules,
          list (pair string (list entity)) exports,
          list (pair string (list string)) imports,
          list declaration declarations,
          list sourceClass classes,
          list (pair string sourceInstance) instances,
          list declaration lowered,
          list (pair string typeLiteral) bindings,
          string entry,
          string fingerprint,
          list (pair string boolean) protection,
          frontendMetadataLiteral frontend
        ]

rawPrelude :: Context.RawPrelude -> String
rawPrelude value = case value of
  Context.RawPrelude identity primitiveCount iface body available serial sourceNames visible values protected sourceContracts witnesses ->
    application
      "RawPrelude"
      [ string identity,
        integer primitiveCount,
        interface iface,
        term body,
        mapString (pair name typeLiteral) available,
        integer serial,
        names sourceNames,
        moduleInterface visible,
        set string values,
        set string protected,
        mapString sourceContract sourceContracts,
        list sourceModule witnesses
      ]

-- Bound the inference problem for generated target data. Every chunk is an
-- ordinary signed source definition and retains the normal checker path.
data TermPieces = TermPieces Int [String] String

pieceText (TermPieces _ _ text) = text

pieceNext (TermPieces next _ _) = next

pieceDefinitions (TermPieces _ definitions _) = definitions

constantPiece text serial = TermPieces serial [] text

collectPieces :: [Int -> TermPieces] -> Int -> (Int, [String], [String])
collectPieces renderers serial = case renderers of
  [] -> (serial, [], [])
  render : rest ->
    let first = render serial
        remaining = collectPieces rest (pieceNext first)
     in case remaining of
          (next, definitions, texts) ->
            (next, L.append (pieceDefinitions first) definitions, pieceText first : texts)

assemblePieces constructor renderers serial = case collectPieces renderers serial of
  (next, definitions, texts) -> TermPieces next definitions (application constructor texts)

listPieces renderers serial = case collectPieces renderers serial of
  (next, definitions, texts) -> TermPieces next definitions ("[" ++ L.intercalate "," texts ++ "]")

tuplePieces renderers serial = case collectPieces renderers serial of
  (next, definitions, texts) -> TermPieces next definitions ("(" ++ L.intercalate "," texts ++ ")")

termPieces :: XTerm -> Int -> TermPieces
termPieces value serial =
  let c = constantPiece
      child = termPieces
      node = case value of
        XVarTerm n -> assemblePieces "XVarTerm" [c (name n)]
        XAbs n ty body -> assemblePieces "XAbs" [c (name n), c (typeLiteral ty), child body]
        XApp a b -> assemblePieces "XApp" [child a, child b]
        XTypeAbs a bound body -> assemblePieces "XTypeAbs" [c (variable a), c (typeLiteral bound), child body]
        XTypeApp body proof -> assemblePieces "XTypeApp" [child body, c (computation proof)]
        XLet n a b -> assemblePieces "XLet" [c (name n), child a, child b]
        XLetRec definitions body ->
          assemblePieces
            "XLetRec"
            [listPieces (L.map (\(n, ty, rhs) -> tuplePieces [c (name n), c (typeLiteral ty), child rhs]) definitions), child body]
        XCase body ty alternatives ->
          assemblePieces
            "XCase"
            [ child body,
              c (typeLiteral ty),
              listPieces
                ( L.map
                    ( \(XAlternative pat rhs) ->
                        assemblePieces "XAlternative" [c (patternLiteral pat), child rhs]
                    )
                    alternatives
                )
            ]
        XWithData declarations body -> assemblePieces "XWithData" [c (list declaration declarations), child body]
        _ -> c (term value)
      result = node serial
   in if stringLength (pieceText result) < 8192
        then result
        else
          let label = "mlfLiteralTerm" ++ showInt (pieceNext result)
              definition = label ++ " :: () -> XTerm;\n" ++ label ++ " _ = " ++ pieceText result ++ ";\n"
           in TermPieces
                (pieceNext result + 1)
                (L.snoc (pieceDefinitions result) definition)
                ("(" ++ label ++ " ())")

-- Use the existing canonical binary object image also on cache misses.
-- Check the physical representation and the complete linked witness.
checkedCrateImage prepared encoded =
  if stringLength encoded > 2796204
    then ioReturn (Left "prepared Prelude object exceeds literal limit")
    else do
      raw <- Storage.decodeBase64 encoded
      case raw of
        Left message -> ioReturn (Left message)
        Right bytes -> do
          size <- lengthByteArray bytes
          if size > 2097152
            then ioReturn (Left "prepared Prelude object exceeds literal limit")
            else do
              decoded <- Storage.decode 4 bytes
              case decoded of
                Left message -> ioReturn (Left message)
                Right graph -> case Artifact.decodeBinaryObject (Context.interface prepared) graph of
                  Left message -> ioReturn (Left message)
                  Right object -> do
                    canonical <- imageTexts object
                    ioReturn (do
                        (_, body) <- canonical
                        L.ensure (eqString body encoded) "noncanonical prepared Prelude object"
                        let expected = Context.preparedRaw prepared
                        rebuilt <- Context.prepareObject (Context.inputIdentity expected) object
                        L.ensure
                          (eqString (rawPrelude rebuilt) (rawPrelude expected))
                          "prepared Prelude object differs from its checked linked witness"
                        Right object
                      )

-- Keep string literals in the generated shared module bounded even when
-- the complete split object is large.
objectLiteralPieces text offset =
  if offset == stringLength text
    then []
    else
      let size = L.min 2048 (stringLength text - offset)
       in string (stringSlice text offset size) : objectLiteralPieces text (offset + size)

-- Produce the same v1 pair as the ordinary artifact writer. Limit this
-- compiler-owned witness to the small, checked builtin crate.
imageTexts = imageFields imageText

imageFields :: forall a. (Int -> W.Value -> IO (Either String a)) -> Artifact.CrateObject -> IO (Either String (a, a))
imageFields emit object =
  let iface = Structure.toCrateInterfaceFields (Artifact.binaryInterfaceFields (Artifact.objectInterface object))
      unit = Structure.toCrateObjectFields (Artifact.binaryObjectFields object)
   in if Artifact.envelopeMarked object || Artifact.envelopeAboveOldWork [unit]
        then ioReturn (Left "prepared Prelude binary image exceeds the v1 domain")
        else do
          metadata <- emit 3 iface
          body <- emit 4 unit
          ioReturn (do a <- metadata; b <- body; Right (a, b))

imageText = imageWith (\bytes _ -> Storage.encodeBase64 bytes)

imageWith emit schema value = do
  encoded <- Storage.encode schema [value]
  case encoded of
    Left message -> ioReturn (Left message)
    Right bytes -> do
      size <- lengthByteArray bytes
      if size > 2097152
        then ioReturn (Left "prepared Prelude binary image exceeds its limit")
        else emit bytes size

-- A non-NUL ASCII template can be copied to a mutable byte array in one
-- operation. Corrections advance over unchanged bytes. Codes 1..32 set
-- the high bit, 33..64 restore zero and 65..96 restore 128. Code 97 skips
-- 32 unchanged bytes before a correction at a more distant position.
compilerImageFields bytes size =
  let offset gap kind tail =
        if gap < 32
          then stringFromCode (kind + gap) : tail
          else offset (gap - 32) kind ("a" : tail)
      page i end gap low patches =
        if i == end
          then ioReturn (gap, concatStringList (L.reverse low), concatStringList (L.reverse patches))
          else do
            byte <- readByteArray bytes i
            let part = stringFromCode (L.max 1 (andInt byte 127)) : low
                kind = if byte == 0 then 33 else if byte == 128 then 65 else 1
            if byte > 0 && byte < 128
              then page (i + 1) end (gap + 1) part patches
              else page (i + 1) end 0 part (offset gap kind patches)
      pages start gap lows patches =
        if start == size
          then
            ioReturn
              (concatStringList (L.reverse lows), concatStringList (L.reverse patches))
          else do
            let end = L.min size (start + 1024)
            fields <- page start end gap [] []
            case fields of
              (pending, low, ops) ->
                seq
                  low
                  ( seq
                      ops
                      (pages end pending (low : lows) (ops : patches))
                  )
   in pages 0 0 [] []

literalImage =
  imageWith
    ( \bytes size -> do
        text <- Storage.encodeBase64 bytes
        case text of
          Left message -> ioReturn (Left message)
          Right base64 -> do
            fields <- compilerImageFields bytes size
            ioReturn (Right (base64, fields))
    )

openCompilerImage :: (String, String) -> IO (Either String ByteArray)
openCompilerImage (low, patches) =
  let count = stringLength low
      length = stringLength patches
      invalid = Left "invalid compiler image"
      fill bytes i base =
        if i == length
          then ioReturn (Right bytes)
          else
            let code = stringCodeAt patches i
                next = i + 1
                write position byte =
                  if position >= count
                    then ioReturn invalid
                    else do
                      writeByteArray bytes position byte
                      fill bytes next (position + 1)
             in if code < 1
                  then ioReturn invalid
                  else
                    if code <= 32
                      then let at = base + code - 1 in write at (stringCodeAt low at + 128)
                      else
                        if code <= 64
                          then write (base + code - 33) 0
                          else
                            if code <= 96
                              then write (base + code - 65) 128
                              else
                                if code == 97 && next < length && base + 32 < count
                                  then fill bytes next (base + 32)
                                  else ioReturn invalid
   in if count
        > 2097152
        || stringUtf8Length low
        /= count
        || length
        > count
        || stringUtf8Length patches
        /= length
        then ioReturn invalid
        else do
          bytes <- byteArrayFromString low
          fill bytes 0 0

objectLiteral text = "concatStringList [" ++ L.intercalate "," (objectLiteralPieces text 0) ++ "]"

rawPreludePieces :: Context.RawPrelude -> (String, String)
rawPreludePieces value = case value of
  Context.RawPrelude identity primitiveCount iface body available serial sourceNames visible values protected sourceContracts witnesses ->
    let pieces = termPieces body 0
     in ( concatStringList (pieceDefinitions pieces),
          application
            "RawPrelude"
            [ string identity,
              integer primitiveCount,
              interface iface,
              pieceText pieces,
              mapString (pair name typeLiteral) available,
              integer serial,
              names sourceNames,
              moduleInterface visible,
              set string values,
              set string protected,
              mapString sourceContract sourceContracts,
              list sourceModule witnesses
            ]
        )
