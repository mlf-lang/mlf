-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.Types where {
  import MLF.Primitive;
  import qualified Bootstrap.IndexVec as V;
  -- Shared data representations. Term slots belong to one resolver session.




  -- Resolver, Core and native layout use this domain for top-level value slots.
  data Declaration = Declaration;
  -- Local slots are owned by one resolved expression (a declaration RHS,
  -- instance method, or entry expression). Spellings survive for diagnostics.
  data LocalBinder = LocalBinder;
  data Binder = Binder (V.Index LocalBinder) String;
  binderSpelling (Binder _ text) = text;
  indexSlot :: forall d. Int -> V.Index d;
  indexSlot = V.fromInt;
  data Maybe a = Nothing | Just a;
  data Either e a = Left e | Right a;
  -- Keep MapNode's key and child fields lazy so raw MapNode demand tests
  -- (map-policy/BalanceDemand) preserve balance's exact evaluation order;
  -- Map.node forces them in normal construction.
  data Map k v = MapEmpty | MapNode !Int k v (Map k v) (Map k v);
  data Set a = Set (Map a ());
  -- The smart constructors force every IntMap/IntSet subtree. Expose that
  -- invariant to callers inspecting a node, keeping IntMap values lazy.
  data IntMapTree a = IntMapNil | IntMapTip !Int a | IntMapBin !Int !Int !(IntMapTree a) !(IntMapTree a);
  data IntMap a = IntMap (IntMapTree a);
  data IntSetTree = IntSetNil | IntSetTip !Int !Int !Int | IntSetBin !Int !Int !IntSetTree !IntSetTree;
  data IntSet = IntSet IntSetTree;
  data IntTreeRelation = IntTreeABL | IntTreeABR | IntTreeBAL | IntTreeBAR | IntTreeEQL | IntTreeNOM;
  data Kind = Star | KArrow Kind Kind;
  data Flag = Flexible | Rigid;
  data Field =
    Parameter String |
    Function Field Field |
    Applied String [Field] |
    Application Field Field |
    Quantified String Kind Field;
  data ConstructorDecl = ConstructorDecl String [Field];
  data DataDecl =
    DataDecl String [String] [ConstructorDecl] |
    DataDeclK String [(String, Kind)] [ConstructorDecl];
  data DataEnv =
    DataEnv (Map String DataDecl) (Map String (DataDecl, ConstructorDecl)) (Map String Kind);
  data Primitive =
    PIOReturn |
    PIOBind |
    PPutStr |
    PPutStrLn |
    PGetLine |
    PPrintInt |
    PConcatString |
    PShowInt |
    PAddInt |
    PSubInt |
    PEqInt |
    PLtInt |
    PEqString |
    PIfThenElse |
    PMulInt |
    PQuotInt |
    PRemInt |
    PReadInt |
    PAddDouble |
    PSubDouble |
    PMulDouble |
    PDivDouble |
    PSqrtDouble |
    PEqDouble |
    PLtDouble |
    PIntToDouble |
    PFormatDouble |
    PNewIntArray |
    PReadIntArray |
    PWriteIntArray |
    PLengthIntArray |
    PNewDoubleArray |
    PReadDoubleArray |
    PWriteDoubleArray |
    PLengthDoubleArray |
    PNewByteArray |
    PReadByteArray |
    PWriteByteArray |
    PLengthByteArray |
    PByteArrayFromString |
    PPutBytes |
    PGetByteLine |
    PNewIntTable |
    PReadIntTable |
    PWriteIntTable |
    PAndInt |
    PStringLength |
    PStringCodeAt |
    PStringSlice |
    PStringFromCode |
    PCompareString |
    PReadDouble |
    PDoubleToBits |
    PDoubleFromBits |
    PSeq |
    PPanic |
    PReadFile |
    PWriteFile |
    PFileExists |
    PCanonicalPath |
    PGetArgCount |
    PGetArg |
    PPutErr |
    PExitWith |
    PGetExecutablePath |
    PGetContents |
    PSTReturn |
    PSTBind |
    PRunST |
    PNewSTArray |
    PReadSTArray |
    PWriteSTArray |
    PLengthSTArray |
    PGetEnv |
    PSetEnv |
    PUnsetEnv |
    PRunProcess |
    PListDirectory |
    PDirectoryExists |
    PFileDigest |
    PAcquireFileLock |
    PReleaseFileLock |
    PProcessSupervisor |
    PAsyncScopeNew |
    PAsyncScopeClose |
    PAsyncNewCompletion |
    PAsyncResolveCompletion |
    PAsyncReadCompletion |
    PAsyncSubscribeCompletion |
    PAsyncSubscriptionStatus |
    PAsyncCancelSubscription |
    PAsyncStep |
    PAsyncEnqueue |
    PAsyncDelay |
    PAsyncWait |
    PTextToChars |
    PTextFromChars |
    PCharCode |
    PCharFromCode |
    PUserError |
    PIOError |
    PCatchIOError |
    PIOErrorString |
    PEmptyCallStack |
    PPushCallStack |
    PPrettyCallStack |
    PIOErrorWithStack |
    PConcatStringList |
    POrInt |
    PXorInt |
    PShiftLInt |
    PShiftRInt |
    PUnsignedShiftRInt |
    PCountLeadingZerosInt |
    PCountTrailingZerosInt |
    PPopCountInt |
    PIntToInteger |
    PIntegerToInt |
    PAddInteger |
    PSubInteger |
    PMulInteger |
    PQuotInteger |
    PRemInteger |
    PEqInteger |
    PLtInteger |
    PShowInteger |
    PReadInteger |
    PIntegerToDouble |
    PUnsignedLtInt |
    PReadByteFileOrError |
    PWriteByteFileOrError |
    PByteArrayDigest |
    PFreezeSTArray |
    PSTToIO |
    PByteArrayCRC32 |
    PPackStringFields |
    PStringUtf8Length |
    PByteArrayEqual |
    POpenByteReaderOrError |
    PReadByteRangeOrError |
    POpenByteWriterOrError |
    PWriteByteSliceOrError |
    PCloseByteHandleOrError |
    PSha256StartOrError |
    PSha256FeedOrError |
    PSha256FeedByteBufOrError |
    PSha256FinishOrError |
    PSha256Abort |
    PNewByteBufOrError |
    PByteBufPutU8 |
    PByteBufPutVarInt |
    PByteBufPutUtf8 |
    PByteBufPutSlice |
    PByteBufLengthOrError |
    PByteBufFinishOrError |
    PByteBufAbort |
    PWriteByteBufOrError |
    PCopyByteArraySliceOrError |
    PSinDouble |
    PCosDouble |
    PAtan2Double |
    PExpDouble |
    PGpuQuote |
    PGpuDeviceNewOrError |
    PGpuBufferOrError |
    PGpuTextureOrError |
    PGpuPipelineOrError |
    PGpuSubmitGraphOrError |
    PGpuReleaseOrError |
    PDecodeImageRgbaOrError;
  data SType =
    STVar String |
    SBottom |
    SBottomKind Kind |
    SArrow SType SType |
    SCon String [SType] |
    STypeApp SType SType |
    SForall Flag String SType SType |
    SQualified [SPredicate] SType;
  data SAnnotation = SAnnotation [String] SType;
  data RecursiveMode = InferRecursive | CheckRecursive SAnnotation;
  data SourceSpan = SourceSpan String String String Int Int Int Int;
  data TermRef = LexicalRef String | LocalRef Binder | DeclRef (V.Index Declaration) String;
  -- The owner identifies an immutable defining scope within one resolved file
  -- graph. Persistent observations use the ordered declaration references.
  data DefiningScope = DefiningScope;
  data InstancePosition = InstancePosition;
  data ScopeOwner = ModuleScope (V.Index DefiningScope) | InstanceScope (V.Index InstancePosition) | GlobalScope;
  data ScopeOwnerTable a = ScopeOwnerTable (IntMap a) (IntMap a) (Maybe a);
  emptyScopeOwnerTable :: forall a. ScopeOwnerTable a;
  emptyScopeOwnerTable = ScopeOwnerTable (IntMap IntMapNil) (IntMap IntMapNil) Nothing;
  sameScopeOwner :: ScopeOwner -> ScopeOwner -> Bool;
  sameScopeOwner a b = case (a, b) of {
    (ModuleScope i, ModuleScope j) -> eqInt (V.toInt i) (V.toInt j);
    (InstanceScope i, InstanceScope j) -> eqInt (V.toInt i) (V.toInt j);
    (GlobalScope, GlobalScope) -> True;
    _ -> False
  };
  -- Retained for compatibility tests; memo tables use injective ScopeOwnerTable.
  scopeOwnerKey :: ScopeOwner -> Int;
  scopeOwnerKey owner = case owner of {
    ModuleScope i -> V.toInt i; InstanceScope i -> 0 - 2 - V.toInt i; GlobalScope -> 0 - 1
  };
  data CandidateEnvironment = CandidateEnvironment ScopeOwner [(EvidenceRole, TermRef)];
  wantedScopeRefs givens environment = case givens of {
    [] -> case environment of { CandidateEnvironment _ candidates -> candidates };
    given : rest -> (GivenEvidence, LexicalRef given) : wantedScopeRefs rest environment
  };
  data Fixity = InfixLeft Int | InfixRight Int | InfixNone Int;
  data TypeSynonymDecl = TypeSynonymDecl String [(String, Kind)] SType;
  data SInfixItem = SInfixItem String Bool (Maybe SourceSpan);
  data FixityDecl = FixityDecl Fixity [String];
  data RecordFieldDecl = RecordFieldDecl String String [String];
  data SExpr =
    SLocalLambda Binder (Maybe SAnnotation) SExpr | SLocalLet Binder SExpr SExpr | SLocalUse Binder |
    SGlobal (V.Index Declaration) String |
    SDeclScope [V.Index Declaration] SExpr |
    SWantedRefs String [(EvidenceRole, TermRef)] |
    SWantedScope String CandidateEnvironment |
    SGivenScope [String] SExpr |
    SVar String |
    SConstructor String |
    SLam String (Maybe SAnnotation) SExpr |
    SApp SExpr SExpr |
    SApplyDictionaries TermRef [String] |
    SBindDictionaries [String] SExpr |
    SLet String SExpr SExpr |
    SAnn SExpr SAnnotation |
    -- Declaration provenance is distinct from expression annotation/coercion.
    SSignature SExpr SAnnotation |
    SIntLit Int |
    SDoubleLit Double |
    SBoolLit Bool |
    SStringLit String |
    SPrimitive Primitive |
    SCase SExpr [SAlternative] |
    SDo [SStatement] SExpr |
    SEquations [([SPattern], SExpr)] |
    SLetRec [(String, RecursiveMode, SExpr)] SExpr |
    SLocalRec [(Binder, RecursiveMode, SExpr)] SExpr |
    SWanted String [(EvidenceRole, String)] |
    SChecked SType SExpr |
    SSourceDefinition SExpr |
    SCallSite String SourceSpan SExpr |
    SSharedBind SPattern SExpr SExpr SExpr SExpr |
    SInfixChain SExpr [(SInfixItem, SExpr)] |
    SLeftSection SExpr SInfixItem |
    SRightSection SInfixItem SExpr |
    SUnaryNeg SExpr |
    SRecordConstruct String [(String, SExpr)] |
    SRecordUpdate SExpr [(String, SExpr)] |
    SGuard SExpr SExpr SExpr |
    SGuardFail |
    SFixityScope [FixityDecl] SExpr;
  data SourceString = ScalarString String | CharString [Int];
  data SPattern =
    SConstructorPattern String [Maybe String] |
    SLocalConstructorPattern String [Maybe Binder] |
    SDefaultPattern (Maybe String) | SLocalVariablePattern Binder |
    SNestedPattern String [SPattern] |
    SAnnotatedPattern String SAnnotation | SLocalAnnotatedPattern Binder SAnnotation |
    SIntPattern Int |
    SStringPattern String |
    SOverloadedStringPattern SourceString String String |
    SIndexedStringPattern SourceString TermRef TermRef |
    SBoolPattern Bool |
    SAsPattern String SPattern | SLocalAsPattern Binder SPattern |
    SLazyPattern SPattern |
    SInfixPatternChain SPattern [(String, SPattern)] |
    SRecordPattern String [(String, SPattern)];
  data SAlternative = SAlternative SPattern SExpr;
  data SStatement =
    SDoBind SPattern SExpr |
    SDoThen SExpr |
    SDoLet String (Maybe SAnnotation) SExpr |
    SDoLetRec [(String, RecursiveMode, SExpr)];
  data SPredicate =
    SPredicate String [SType] |
    SQuantifiedPredicate [(String, Maybe Kind)] [SPredicate] String [SType];
  data SClassDecl =
    SClassDecl String [(String, Kind)] [SPredicate] [(String, SType)];
  data SInstanceDecl =
    SInstanceDecl [(String, Kind)] [SPredicate] String [SType] ([]
                                                                                   (String, SExpr));
  data EvidenceRole = GivenEvidence | SuperclassEvidence | InstanceEvidence;
  data SProgram =
    SProgram [DataDecl] SExpr |
    SClassProgram [DataDecl] [SClassDecl] [SInstanceDecl] SExpr;
  data SourceSyntax = SharedHaskellV1 | MetadataSyntax | MlfHaskellV1;
  data SourceFrontendDecls =
    SourceFrontendDecls
      [FixityDecl]
      [TypeSynonymDecl]
      [(String, String)]
      [(String, [Bool])]
      [RecordFieldDecl]
      [(String, String, SExpr)]
      [(String, [([Int], [Int])])]
      Bool;
  emptySourceFrontendDecls :: SourceFrontendDecls;
  emptySourceFrontendDecls = SourceFrontendDecls [] [] [] [] [] [] [] False;
  isEmptySourceFrontendDecls :: SourceFrontendDecls -> Bool;
  isEmptySourceFrontendDecls decls = case decls of {
    SourceFrontendDecls [] [] [] [] [] [] [] False -> True;
    _ -> False
  };
  data SourceModule =
    SourceModule String (Maybe String) (Maybe [Export]) [Import] [DataDecl] ([]
                                                                                            SClassDecl) ([]
                                                                                                         SInstanceDecl) ([]
                                                                                                                         (String, Maybe
                                                                                                                           SAnnotation, SExpr)) (Maybe
                                                                                                                                   SExpr) SourceSyntax SourceFrontendDecls;
  data Import = Import String Bool (Maybe String) Selection;
  data Selection = Everything | Only [Export] | Hiding [Export];
  data Export = ExportValue String | ExportType String Members | ExportModule String;
  data Members = Abstract | AllMembers | Members [String];
  data PreludeMode = ImplicitPrelude | NoImplicitPrelude;
  data LinkedModule = LinkedModule SProgram (Map String String) (Map String IntSet) [IntSet];
  data XTyVar = XTyVar !Int;
  data XName = XName Int String;
  data XType =
    XVar XTyVar |
    XBot |
    XBotKind Kind |
    XArrow XType XType |
    XCon String [XType] |
    XApply XType XType |
    XForall XTyVar XType XType;
  data XComputation =
    XRefl |
    XBottom XType |
    XHyp XTyVar |
    XInner XComputation |
    XOuter XTyVar XComputation |
    XElim |
    XIntro XTyVar |
    XIntroKind XTyVar Kind |
    XThen XComputation XComputation;
  data XTerm =
    XVarTerm XName |
    XAbs XName XType XTerm |
    XApp XTerm XTerm |
    XTypeAbs XTyVar XType XTerm |
    XProjection [(XName, XTyVar, Maybe XTyVar)] XName |
    XInstantiationSpine XName [(String, Bool, XTerm)] |
    XTypeApp XTerm XComputation |
    XLet XName XTerm XTerm |
    XLetRec [(XName, XType, XTerm)] XTerm |
    XIntTerm Int |
    XDoubleTerm Double |
    XBoolTerm Bool |
    XStringTerm String |
    XPrimitive Primitive [XType] |
    XConstructor String [XType] |
    XCase XTerm XType [XAlternative] |
    XWithData [DataDecl] XTerm;
  data XPattern = XConstructorPattern String [Maybe XName] | XDefaultPattern (Maybe XName);
  data XAlternative = XAlternative XPattern XTerm;
  data XEnv = XEnv (Map XTyVar XType) (Map XName XType);
  data GTag =
    GBot |
    GBotK Kind |
    GArr Int Int |
    GCon String [Int] |
    GTyCon String Kind |
    GSkolem Int Kind |
    GTyApp Int Int |
    GGen Int;
  data Node = Node GTag (Maybe Int) Flag;
  data Graph = Graph (IntMap Node) (IntMap Int) Int;
  data Permission = Green | Orange | Red | Inert;
  data ScopeIndex = ScopeIndex (IntMap (Int, Int)) [IntMap Int];
  data Solver = Solver Graph (IntMap IntSet) (IntMap IntSet) ScopeIndex;
  data Edge = Edge Int Int;
  -- Case projection barriers precede every use of their sealed field schemes.
  data SolveStep = Instantiate Edge | ProjectCase [(Int, Int)];
  -- A quantified dictionary request keeps its source role across solving.
  -- Its evidence form and Gen are consumed normally by elaboration.
  data Typed = Typed Int Form | QuantifiedWanted Int Form;
  data PrimitiveOperand = PrimitiveUse Typed Edge | ClosedPrimitiveForm Form;
  data SpineHead = SpineVariable XName Edge | SpineConstructor String [Int];
  data Form =
    FVariable XName (Maybe Edge) |
    FDeclaredVariable XName XType Edge |
    FLambda XName Int Typed Edge |
    FBindDictionaries [(XName, Int)] Typed Edge |
    FApply Typed Typed Edge Edge |
    FApplySpine SpineHead [(Typed, Edge)] |
    FApplyDictionaries XName Edge [XName] |
    FApplyPrimitive Primitive [Int] [PrimitiveOperand] |
    FPrimitiveStringConversion Primitive XName XType Typed Edge String |
    FIntStringCalls XName Typed Typed Edge Int [StringCallArm] Typed Edge |
    FBinding XName Typed Typed Edge |
    FCoercion XName Int Int |
    FIntegerLiteral Int |
    FDoubleLiteral Double |
    FBooleanLiteral Bool |
    FStringLiteral String |
    FPrimitive Primitive [Int] |
    FConstructor String [Int] |
    FMatch Typed Edge [Branch] |
    FRecursive [RecursiveDefinition] Typed Edge |
    FEvidence [EvidenceBinding] |
    FScopedEvidence ResolvedCandidateEnvironment |
    FWithGivens [EvidenceBinding] Form |
    FChecked [(XTyVar, Kind)] Typed Edge;
  data StringCallArm = StringCallArm Int String Typed Edge Edge;
  data RecursiveClosure = RecursiveClosure Int (IntMap Int);
  data RecursiveDefinition = RecursiveDefinition XName Int Typed Edge (Maybe RecursiveClosure);
  data Branch = Branch XPattern Typed Edge;
  data ResolvedCandidateEnvironment = ResolvedCandidateEnvironment Int [EvidenceBinding];
  data EvidenceBinding = EvidenceBinding EvidenceRole XName Int Bool | DeclaredEvidenceBinding EvidenceRole XName XType;
  -- Only used between class lowering and constraint generation.
  data FunDepEnv = NoFunDeps | FunDepEnv DataEnv (Map String [([Int], [Int])]) [(EvidenceRole, String, XType)];
  data Constraints = Constraints Graph Typed [(Int, Int)] [SolveStep];
  data Core =
    CGlobal (V.Index Declaration) String |
    CDeclScope [V.Index Declaration] Core |
    CWantedRefs String [(EvidenceRole, TermRef)] |
    CWantedScope String CandidateEnvironment |
    CGivenScope [String] Core |
    CLocalLambda Binder Core | CLocalLet Binder Core Core | CLocalUse Binder |
    CVar String |
    CLam String Core |
    CBindDictionaries [String] Core |
    CApp Core Core |
    CApplyDictionaries TermRef [String] |
    CApplyScopedDictionaries TermRef [(String, CandidateEnvironment)] |
    CLet String Core Core |
    CCoerce SAnnotation |
    CInt Int |
    CDouble Double |
    CBool Bool |
    CString String |
    CPrimitive Primitive |
    CConstructor String |
    CCase Core [(SPattern, Core)] |
    CRec [(TermRef, RecursiveMode, Core)] Core |
    CWanted String [(EvidenceRole, String)] |
    CChecked SType SExpr;
  data Binding = Mono XName Int | Poly XName Int | DeclaredPoly XName Int XType |
    RecursiveMono XName Int Int | RecursiveDictionaryMono XName Int Int Int;
  data Phase = Parsing | ModuleResolution | Inference | Resolution | Elaboration | Verification;
  data CompileError = CompileError Phase String
}
