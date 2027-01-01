-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module MLF.Tests.SharedFrontend where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import Bootstrap.Std;
  import qualified Bootstrap.Parser as P;
  import qualified Bootstrap.RuntimeIR as IR;
  import qualified Bootstrap.Parsec as Parsing;
  import qualified Bootstrap.Lexer as Lexer;
  import qualified Bootstrap.Separate as Separate;
  import qualified Bootstrap.CrateArtifact as Artifact;
  import qualified Bootstrap.ArtifactDeclarations as DC;
  import qualified Bootstrap.Crate as Crate;
  import qualified Bootstrap.ArtifactStorage as Storage;
  import qualified Bootstrap.CrateSession as Session;
  import qualified Bootstrap.CrateQuery as Query;
  import qualified Bootstrap.CrateGraph as CrateGraph;
  import qualified Bootstrap.QueryGraph as QueryGraph;
  import qualified Bootstrap.Bitstream as Wire;
  import qualified Bootstrap.ArtifactStructure as Structure;
  import qualified Bootstrap.ArtifactDeclarations as ArtifactDecls;
  import qualified Bootstrap.ArtifactTypes as ArtifactTypes;
  import qualified Bootstrap.BinaryCodec as BinaryCodec;
  import qualified Bootstrap.Evidence as Evidence;
  import qualified Bootstrap.EvidenceBoundary as Boundary;
  import qualified Bootstrap.InferenceUnit as Inference;
  import qualified Bootstrap.SourceInference as Source;
  import qualified Bootstrap.IntSet as IntSet;
  import qualified Bootstrap.OpenFragment as Open;
  import qualified Bootstrap.IndexVec as Index;
  import qualified Bootstrap.Lexer as L;
  import qualified Bootstrap.Module as Modules;
  import qualified Bootstrap.ModuleCut as Cut;
  import qualified Bootstrap.Standalone as Standalone;
  import qualified Bootstrap.NameEncoding as NameEncoding;
  import qualified Bootstrap.Surface as Surface;
  import qualified Bootstrap.Dependency as Dependency;
  import qualified Bootstrap.SourceEquality as SourceEquality;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.Compiler as C;
  import qualified Bootstrap.CompilerCore as Core;
  import qualified Bootstrap.SourceCrate as SourceCrate;
  import qualified Bootstrap.BuiltinPreludeContext as BuiltinContext;
  import qualified Bootstrap.Constraint as Constraint;
  import qualified Bootstrap.Elaborate as Elaborate;
  import qualified Bootstrap.Graph as Graph;
  import qualified Bootstrap.Graph.Solver as Solver;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.Data as Data;
  import qualified Bootstrap.Kind as Kind;
  import qualified Bootstrap.Kinding as Kinding;
  import qualified Bootstrap.Classes as Classes;
  import qualified Bootstrap.Fresh as Fresh;
  import qualified Bootstrap.Set as Set;
  import qualified Bootstrap.X.Parser as XP;
  import qualified Bootstrap.X.Pretty as Pretty;
  import qualified Bootstrap.X.Check as Check;
  import qualified Bootstrap.X.Type as XT;
  import qualified Bootstrap.Runtime as Runtime;
  import qualified Bootstrap.X.Syntax as X;
  import qualified Tests.IndependentCheck as Independent;
  import qualified Tests.IndependentType as IndependentType;
  import qualified MLF.Tests.CallStackEvidence as CallStack;
  import qualified MLF.Tests.ClassDemand as ClassDemandTests;
  import qualified Test.Assert as A;
  import qualified Test.Case as Case;
  import qualified Test.Runner as Runner;
  prologue :: String;
  prologue =
    "-- mlf:syntax shared-haskell-v1\n{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}\n";
  source body = (prologue ++ ("module Example where\nimport MLF.Primitive\n" ++ (body ++ "\n")));
  parse body = P.parseModule "Example.hs" (source body);
  accept body = isRight (parse body);
  reject body = isLeft (parse body);
  linked text =
    case parse text of {
      Left _ -> False;
      Right m -> isRight (Modules.linkModules ImplicitPrelude [m])
    };
  atomNameCase = case (parse "main = true", parse "main = True") of {
    (Right (SourceModule _ _ _ _ _ _ _ [(_, _, SCallSite label (SourceSpan _ _ _ 5 8 5 12) (SVar variable))] _ _ _), Right (SourceModule _ _ _ _ _ _ _ [(_, _, SConstructor constructor)] _ _ _)) ->
      eqString variable "true" && eqString label variable && eqString constructor "$MLF.Source.True";
    _ -> False
  };
  openSymbolOrder = let {
    iface names = Artifact.CrateInterface "crate" [] [] [] [] [] [] [] []
      (map (\n -> (n, XCon "Int" [])) names) "" "" [] Modules.emptyFrontendMetadata
  } in case (Artifact.openIndex [iface ["z","a"]] [], Artifact.openIndex [iface ["x"],iface ["x"]] []) of {
    (Right (Artifact.OpenIndex ids _ _ _), Left message) ->
      eqString message "duplicate crate crate symbol" &&
      case (M.lookup compareString "z" ids, M.lookup compareString "a" ids) of {
        (Just first, Just second) -> Index.toInt first == 0 && Index.toInt second == 1;
        _ -> False
      };
    _ -> False
  };
  boundedDeclarationReads = let {
    readId i = XVarTerm (XName i "same hint");
    source = XLetRec [(XName 1 "binder", XCon "Int" [], readId (0 - 3))]
      (XApp (readId 5) (XApp (readId 4) (readId 90)));
    before name = if X.nameId name < 5 then Set.singleton name else Set.empty;
    ids names = map X.nameId (Set.toList names)
  } in eqList eqInt (ids (Artifact.variableReadsWith before source)) [0 - 3,4] &&
    eqList eqInt (ids (Artifact.declarationVariableReads source)) [0 - 3,4,5,90];
  forwardScope =
    case parse "main = let { x = y; y = 3 } in x" of {
      Right (SourceModule _ _ _ _ _ _ _ [(_, _, SLet y (SIntLit 3)
        (SLet x (SCallSite yLabel (SourceSpan yPackage yModule yFile 5 18 5 19) (SVar reference))
          (SCallSite xLabel (SourceSpan xPackage xModule xFile 5 32 5 33) (SVar result))))] _ SharedHaskellV1 _) ->
        eqString y "y" && eqString x "x" && eqString reference "y" && eqString result "x" &&
        eqString yLabel "y" && eqString xLabel "x" &&
        eqString yPackage "main" && eqString xPackage "main" &&
        eqString yModule "Example" && eqString xModule "Example" &&
        eqString yFile "Example.hs" && eqString xFile "Example.hs";
      _ -> False
    };
  refutableDo =
    case parse "data Maybe a = Nothing | Just a\nmain = do { Just x <- ioReturn (Just 3); ioReturn x }" of {
      Right (SourceModule _ _ _ _ _ _ _ [(_, _, SSharedBind (SConstructorPattern constructor [Just binder])
          (SApp (SCallSite actionLabel _ (SVar action)) (SApp (SConstructor valueConstructor) (SIntLit 3)))
          (SApp (SCallSite continuationLabel _ (SVar continuation)) (SCallSite resultLabel _ (SVar result)))
          (SVar bindMethod)
          (SApp (SCallSite failureLabel _ (SVar failureMethod))
            (SApp (SPrimitive PTextToChars) (SStringLit message))))] _ SharedHaskellV1 _) ->
        eqString constructor "Just" && eqString valueConstructor "Just" &&
        eqString binder "x" && eqString result "x" && eqString resultLabel "x" &&
        eqString action "ioReturn" && eqString actionLabel "ioReturn" &&
        eqString continuation "ioReturn" && eqString continuationLabel "ioReturn" &&
        eqString bindMethod "$MLF.Primitive.>>=" &&
        eqString failureMethod "$MLF.Primitive.fail" && eqString failureLabel "a do statement" &&
        eqString message "Pattern match failure in do expression";
      _ -> False
    };
  fixedDo =
    case parse "main = let { bind = 7 } in do { value <- ioReturn 3; ioReturn value }" of {
      Right (SourceModule _ _ _ _ _ _ _ [(_, _, expression)] _ _ _) ->
        elem eqString "$MLF.Primitive.>>=" (Surface.freeNames expression);
      _ -> False
    };
  legacyScope =
    case P.parseExpr "mlf.emlf" "let x = 1 in let x = x + 1 in x" of {
      Right (SLet _ (SIntLit 1) (SLetRec _ _)) -> True;
      _ -> False
    };
  mixedGraph =
    case parse "main = Support.answer" of {
      Left _ -> False;
      Right (SourceModule path name exports _ ds cs instances values body syntax frontend) ->
        let {
          root =
            SourceModule path name exports
              [ Import "MLF.Primitive" False Nothing Everything
              , Import "Support" False Nothing Everything
              ]
              ds
              cs
              instances
              values
              body
              syntax
              frontend
        } in
        case Modules.loadModuleMap
               (M.singleton "Support"
                  ("Support.emlf", "module Support where\nanswer = let x = 1 in let x = x + 1 in x\n"))
               root of {
          Left _ -> False;
          Right graph ->
            ((length graph == 2) && isRight (Modules.linkModules ImplicitPrelude graph))
        }
    };
  importedHook =
    case parse "main = 1" of {
      Left _ -> False;
      Right (SourceModule path name exports _ ds cs instances values body syntax frontend) ->
        let {
          root =
            SourceModule path name exports
              [ Import "MLF.Primitive" False Nothing Everything
              , Import "Bad" False Nothing Everything
              ]
              ds
              cs
              instances
              values
              body
              syntax
              frontend
        } in
        case P.parseModule "Bad.emlf" "module Bad where\nfromInteger x = x\n" of {
          Left _ -> False;
          Right bad -> isRight (Modules.linkModules ImplicitPrelude [bad, root])
        }
    };
  linkRaw text = case P.parseModule "Example.hs" (prologue ++ text) of { Left _ -> False; Right m -> isRight (Modules.linkModules ImplicitPrelude [m]) };

  evaluated :: String -> IO (Either String Runtime.RValue);
  evaluated body = do {
    compilation <- C.compile "Example.hs" (source body);
    ioReturn (do {
      result <- mapLeft C.prettyError compilation;
      let { term = C.compiledTerm result };
      state <- Runtime.prepare False term;
      Runtime.evaluate (fst state) (Runtime.REnv M.empty) (X.erase term)
    })
  };
  evaluatesInt :: String -> Int -> IO Bool;
  evaluatesInt body expected = do {
    result <- evaluated body;
    ioReturn (case result of { Right (Runtime.RInteger actual) -> actual == expected; _ -> False })
  };
  failsWith :: String -> String -> IO Bool;
  failsWith body expected = do {
    result <- evaluated body;
    ioReturn (case result of { Left actual -> eqString actual expected; Right _ -> False })
  };
  saturatedPrimitiveRouting = let {
    predicate = SApp (SApp (SPrimitive PEqInt) (SIntLit 1)) (SIntLit 1);
    program = SProgram [] (SApp (SApp (SApp (SPrimitive PIfThenElse) predicate) (SIntLit 7)) (SIntLit 9));
    form = mapEither (compose Constraint.form Constraint.skeleton)
  } in case (form (Constraint.generateFileProgram program), form (Constraint.generateProgram program)) of {
    (Right (FApplyPrimitive PIfThenElse [_]
      [PrimitiveUse (Typed _ (FApplyPrimitive PEqInt [] [_,_])) _,_,_]), Right (FApply _ _ _ _)) -> True;
    _ -> False
  };
  boxFunctor :: String;
  boxFunctor = "data Box a = Box a\ninstance Functor Box where { fmap f (Box x) = Box (f x) }\nunBox (Box x) = x\n";
  boxApplicative :: String;
  boxApplicative = boxFunctor ++ "instance Applicative Box where { pure = Box; (<*>) (Box f) (Box x) = Box (f x) }\n";
  boxMonad :: String;
  boxMonad = boxApplicative ++ "instance Monad Box where { (>>=) (Box x) f = f x }\n";
  check :: String -> Bool -> IO ();
  check name okay =
    if okay
    then ioReturn ()
    else ioError (userError (textToChars ("shared frontend failure: " ++ name)));
  checkIO :: String -> IO Bool -> IO ();
  checkIO name action = ioBind action (check name);
  -- Unsigned groups now pass parsing. The negative operator case belongs to
  -- module resolution: shadowed infix uses must still select the canonical
  -- primitive binding, independently of recursive signature availability.
  recursiveInfixRejected body = do {
    compilation <- C.compile "Example.hs" (source body);
    ioReturn (case compilation of {
      Left error ->
        (case C.phase error of { ModuleResolution -> True; _ -> False }) &&
        eqString (C.diagnostic error)
          "Example.hs: shared infix use requires a canonical MLF.Primitive binding; use the symbolic binding in prefix form";
      Right _ -> False
    })
  };
  captureDefaults :: String;
  captureDefaults = "data Box a = Box a\ndefaultX f (Box x) = Box (f x)\ninstance Functor Box where { fmap = defaultX }\nunBox (Box x) = x\nmain = let { mlfInternal_36_102 = 40 } in unBox (mlfInternal_36_102 <$ Box 2)\n";
  targetRoundTrip term =
    case XP.parseTerm "<target roundtrip>" (Pretty.prettyTerm term) of {
      Left _ -> False;
      Right decoded ->
        case Check.checkClosed term of {
          Left _ -> False;
          Right before -> case Check.checkClosed decoded of {
            Left _ -> False;
            Right after -> XT.alphaEq before after && X.equalErased (X.erase term) (X.erase decoded)
          }
        }
    };
  hintRoundTrip hint =
    let { n = XName 17 (Constraint.targetNameHint hint) } in
    targetRoundTrip (XAbs n (XCon "Int" []) (XVarTerm n));
  sourceRoundTrip body = do {
    compilation <- C.compile "Example.hs" (source body);
    ioReturn (case compilation of {
      Left _ -> False;
      Right compiled -> targetRoundTrip (C.compiledTerm compiled)
    })
  };
  builtinRoundTrip =
    case Artifact.builtinPrelude of {
      Left _ -> False;
      Right object ->
        let { encodedInterface = Artifact.encodeInterface (Artifact.objectInterface object);
              encodedObject = Artifact.encodeObject object } in
        case Artifact.decodeInterface encodedInterface of {
          Left _ -> False;
          Right iface ->
            case Artifact.decodeObject iface encodedObject of {
              Left _ -> False;
              Right decoded ->
                eqString encodedInterface (Artifact.encodeInterface (Artifact.objectInterface decoded)) &&
                eqString encodedObject (Artifact.encodeObject decoded)
            }
        }
    };
  -- These are direct host calls into the current source compiler, not guest
  -- tests interpreted by a prebuilt compiler. Expected types are authored here;
  -- neither the current checker nor inferred output supplies the oracle.
  recursiveInt :: XType;
  recursiveInt = XCon "Int" [];
  recursiveBool :: XType;
  recursiveBool = XCon "Bool" [];
  recursiveIdentity :: XType;
  recursiveIdentity =
    XForall (XTyVar 0) XBot (XArrow (XVar (XTyVar 0)) (XVar (XTyVar 0)));
  recursiveRight :: forall a. String -> Either String a -> IO a;
  recursiveRight label result =
    case result of {
      Right value -> ioReturn value;
      Left message -> do {
        putErr ("shared frontend failure: " ++ (label ++ (": " ++ (message ++ "\n"))));
        exitWith 1
      }
    };
  recursiveCheckedType :: String -> XType -> Either String XType -> IO ();
  recursiveCheckedType label expected result = do {
    actual <- recursiveRight label result;
    check label (IndependentType.alphaEq actual expected)
  };
  recursiveAccepted :: String -> String -> XType -> IO XTerm;
  recursiveAccepted label program expected = do {
    compilation <- C.compile "RecursiveInference.emlf" program;
    result <- recursiveRight (label ++ " source compilation")
      (mapLeft C.prettyError compilation);
    recursiveCompilation label result expected
  };
  recursiveCompilation :: String -> C.Compilation -> XType -> IO XTerm;
  recursiveCompilation label result expected = do {
    let { term = C.compiledTerm result };
    check (label ++ " inferred type") (IndependentType.alphaEq (C.inferredType result) expected);
    recursiveCheckedType (label ++ " current target") expected (Check.checkClosed term);
    recursiveCheckedType (label ++ " independent target") expected (Independent.checkClosed term);
    decoded <- recursiveRight (label ++ " target parse")
      (XP.parseTerm "RecursiveInference.xmlf" (Pretty.prettyTerm term));
    recursiveCheckedType (label ++ " current roundtrip") expected (Check.checkClosed decoded);
    recursiveCheckedType (label ++ " independent roundtrip") expected (Independent.checkClosed decoded);
    check (label ++ " roundtrip erasure") (X.equalErased (X.erase term) (X.erase decoded));
    -- C.compile also checks source-skeleton erasure against this same target.
    ioReturn term
  };
  recursiveModulesAccepted :: String -> Map String (String, String) -> String -> XType -> IO XTerm;
  recursiveModulesAccepted label modules program expected = do {
    compilation <- C.compileModules modules "Main.emlf" program;
    result <- recursiveRight (label ++ " module compilation")
      (mapLeft C.prettyError compilation);
    recursiveCompilation label result expected
  };
  recursiveStartsWith :: String -> String -> Bool;
  recursiveStartsWith prefix text =
    if stringLength text < stringLength prefix then False
    else eqString (stringSlice text 0 (stringLength prefix)) prefix;
  recursiveEndsWith :: String -> String -> Bool;
  recursiveEndsWith suffix text =
    if stringLength text < stringLength suffix then False
    else eqString (stringSlice text (stringLength text - stringLength suffix)
                   (stringLength suffix)) suffix;
  recursiveContains :: String -> String -> Bool;
  recursiveContains needle haystack = let {
    nLen = stringLength needle;
    hLen = stringLength haystack;
    go i =
      if i + nLen > hLen then False
      else if eqString needle (stringSlice haystack i nLen) then True
      else go (i + 1)
  } in go 0;
  recursiveRejected :: String -> String -> String -> IO ();
  recursiveRejected label program diagnostic = do {
    compilation <- C.compile "RecursiveInference.emlf" program;
    case compilation of {
      Left error -> do {
        check (label ++ " inference phase")
          (case C.phase error of { Inference -> True; _ -> False });
        let { msg = C.diagnostic error };
        check (label ++ " diagnostic")
          (recursiveStartsWith diagnostic msg ||
           (recursiveStartsWith "RecursiveInference.emlf:" msg && recursiveContains diagnostic msg))
      };
      Right _ -> check (label ++ " unexpectedly accepted") False
    }
  };
  recursiveGroups :: IR.CoreExpr -> [[String]];
  recursiveGroups term =
    case term of {
      IR.CLam _ _ body -> recursiveGroups body;
      IR.CApp function argument -> append (recursiveGroups function) (recursiveGroups argument);
      IR.CLet _ _ value body -> append (recursiveGroups value) (recursiveGroups body);
      IR.CLetRec definitions body ->
        map (\(name, _, _) -> X.nameHint name) definitions : append (concatMap (\(_, _, rhs) -> recursiveGroups rhs) definitions) (recursiveGroups body);
      IR.CJoin _ _ _ rhs body -> append (recursiveGroups rhs) (recursiveGroups body);
      IR.CJoinRec _ definitions body ->
        append (concatMap (\(_, _, rhs) -> recursiveGroups rhs) definitions) (recursiveGroups body);
      IR.CJump _ args -> concatMap recursiveGroups args;
      IR.CCase scrutinee _ _ alternatives -> append (recursiveGroups scrutinee)
        (concatMap (\(IR.CoreAlt _ body) -> recursiveGroups body) alternatives);
      _ -> []
    };
  recursiveOrder :: String -> [String] -> XTerm -> IO ();
  recursiveOrder label names term =
    check label
      (length (filter (X.equalList eqString names) (recursiveGroups (X.erase term))) == 1);
  recursiveProjection :: String -> Elaborate.TypeContext -> IntMap Int ->
                         [(XTyVar, XType)] -> XType -> XType -> IO ();
  recursiveProjection label context copies bounds source expected = do {
    proof <- recursiveRight (label ++ " evidence")
      (Elaborate.proveInstanceUsing Data.emptyDataEnv
        (Elaborate.recursiveReplacementIn context copies bounds) M.empty source expected);
    recursiveCheckedType (label ++ " current computation") expected
      (Check.checkComputation M.empty proof source);
    recursiveCheckedType (label ++ " independent computation") expected
      (Independent.checkComputation M.empty proof source)
  };
  recursiveProjectionChecks :: IO ();
  recursiveProjectionChecks = do {
    let {
      a = XTyVar 1;
      b = XTyVar 2;
      c = XTyVar 3;
      dependent = XForall c XBot (XArrow (XVar c) (XVar a));
      bounds = [(a, XBot), (b, dependent)];
      source = XForall a XBot (XForall b dependent recursiveInt);
      empty = Elaborate.prepareTypes Graph.emptyGraph;
      copied = Elaborate.prepareTypes
        (Graph.mkGraph (IM.singleton 100 (Node GBot Nothing Flexible)) IM.empty 101)
    };
    recursiveProjection "recursive projection drops dependent peer bound"
      empty IM.empty bounds source recursiveInt;
    recursiveProjection "recursive projection retains renamed dependency"
      copied (IM.singleton 1 100) bounds source
      (XForall (XTyVar 100) XBot recursiveInt);
    recursiveProjection "recursive projection drops higher kind bottom"
      empty IM.empty [(a, XBotKind (KArrow Star Star))]
      (XForall a (XBotKind (KArrow Star Star)) recursiveInt) recursiveInt
  };
  -- Remove only a generated Inspect dictionary abstraction; its uses and the
  -- declared recursive scheme remain, so both checkers must detect bad scope.
  generatedInspectDictionary :: XType -> Bool;
  generatedInspectDictionary ty = case ty of {
    XCon name _ -> recursiveStartsWith "DictInspect" name;
    XApply function _ -> generatedInspectDictionary function;
    _ -> False
  };
  generatedDictionaryParameters :: XTerm -> [XName];
  generatedDictionaryParameters term = case term of {
    XAbs name ty body ->
      let { nested = generatedDictionaryParameters body } in
      if recursiveStartsWith "wantedDictionary" (X.nameHint name) &&
         generatedInspectDictionary ty
      then name : nested else nested;
    XApp function argument -> append (generatedDictionaryParameters function)
      (generatedDictionaryParameters argument);
    XTypeAbs _ _ body -> generatedDictionaryParameters body;
    XTypeApp body _ -> generatedDictionaryParameters body;
    XLet _ rhs body -> append (generatedDictionaryParameters rhs)
      (generatedDictionaryParameters body);
    XLetRec definitions body -> append
      (concatMap (\(_, _, rhs) -> generatedDictionaryParameters rhs) definitions)
      (generatedDictionaryParameters body);
    XCase scrutinee _ alternatives -> append (generatedDictionaryParameters scrutinee)
      (concatMap (\(XAlternative _ body) -> generatedDictionaryParameters body) alternatives);
    XWithData _ body -> generatedDictionaryParameters body;
    _ -> []
  };
  removeDictionaryAbstractions :: [XName] -> XTerm -> XTerm;
  removeDictionaryAbstractions names term = case term of {
    XAbs name ty body ->
      if elem X.equalName name names
      then body
      else XAbs name ty (removeDictionaryAbstractions names body);
    XApp function argument -> XApp (removeDictionaryAbstractions names function)
      (removeDictionaryAbstractions names argument);
    XTypeAbs variable bound body -> XTypeAbs variable bound
      (removeDictionaryAbstractions names body);
    XTypeApp body proof -> XTypeApp (removeDictionaryAbstractions names body) proof;
    XLet name rhs body -> XLet name (removeDictionaryAbstractions names rhs)
      (removeDictionaryAbstractions names body);
    XLetRec definitions body -> XLetRec
      (map (\(name, ty, rhs) -> (name, ty, removeDictionaryAbstractions names rhs)) definitions)
      (removeDictionaryAbstractions names body);
    XCase scrutinee ty alternatives -> XCase (removeDictionaryAbstractions names scrutinee) ty
      (map (\(XAlternative pattern body) -> XAlternative pattern (removeDictionaryAbstractions names body)) alternatives);
    XWithData declarations body -> XWithData declarations (removeDictionaryAbstractions names body);
    _ -> term
  };
  recursiveDictionaryScopeControl :: IO ();
  recursiveDictionaryScopeControl = do {
    original <- recursiveAccepted "generated recursive dictionary target"
      ("class Inspect a where { inspect :: a -> Bool }; " ++
       "instance Inspect Int where { inspect = \\x -> True }; " ++
       "let { f x = if inspect x then True else f x } in f 0") recursiveBool;
    let { parameters = generatedDictionaryParameters original };
    check "dictionary scope mutation has a generated parameter" (not (null parameters));
    let { malformed = removeDictionaryAbstractions parameters original };
    check "current checker rejects escaped recursive dictionary"
      (isLeft (Check.checkClosed malformed));
    check "independent checker rejects escaped recursive dictionary"
      (isLeft (Independent.checkClosed malformed))
  };
  recursiveResolutionRejected :: String -> String -> IO ();
  recursiveResolutionRejected label program = do {
    compilation <- C.compile "RecursiveInference.emlf" program;
    case compilation of {
      Left error -> do {
        check (label ++ " resolution phase")
          (case C.phase error of { Resolution -> True; _ -> False });
        let {
          message = C.diagnostic error;
          prefix = "no instance or given constraint for ";
          suffix = "ambiguous uses need a type annotation"
        };
        check (label ++ " missing or ambiguous evidence")
          ((recursiveStartsWith prefix message ||
            (recursiveStartsWith "RecursiveInference.emlf:" message && recursiveContains prefix message)) &&
           recursiveEndsWith suffix message)
      };
      Right _ -> check (label ++ " unexpectedly accepted") False
    }
  };
  qualifiedRecursiveChecks :: IO ();
  qualifiedRecursiveChecks = do {
    let {
      inspectClass = "class Inspect a where { inspect :: a -> Bool }; ";
      inspectInt = "instance Inspect Int where { inspect = \\x -> True }; ";
      inspectBool = "instance Inspect Bool where { inspect = \\x -> x }; ";
      inspectInstances = inspectClass ++ inspectInt ++ inspectBool;
      strongClass = "class Inspect a => Strong a where { strong :: a -> Bool }; ";
      strongInstances = inspectInstances ++ strongClass ++
        "instance Strong Int where { strong = \\x -> True }; " ++
        "instance Strong Bool where { strong = \\x -> x }; "
    };
    recursiveAccepted "unsigned recursive class interface generalized"
      (inspectInstances ++
       "let { f x = if True then inspect x else f x } in let b = f 0 in f True")
      recursiveBool;
    recursiveAccepted "mutual unsigned class interfaces generalized"
      (inspectInstances ++
       "let { f x = if inspect x then True else g x; g y = f y } in let b = f 0 in g True")
      recursiveBool;
    recursiveAccepted "recursive qualified function passed as first class argument"
      (inspectInstances ++
       "let { f x = if inspect x then True else (\\h -> h x) f } in let b = f 0 in f True")
      recursiveBool;
    recursiveAccepted "recursive multiparameter demands retain argument order"
      ("class C a b where { compareC :: a -> b -> Bool }; " ++
       "instance C Int Bool where { compareC = \\x y -> y }; " ++
       "instance C Bool Int where { compareC = \\x y -> x }; " ++
       "let { f x y = if compareC x y then compareC y x else f x y } in let b = f 0 True in f False 1")
      recursiveBool;
    recursiveAccepted "recursive higher kind dictionary slot varies constructor"
      ("data Box a = Box a; data Wrap a = Wrap a; " ++
       "class InspectF (f :: * -> *) where { inspectF :: forall a. f a -> Bool }; " ++
       "instance InspectF Box where { inspectF = \\x -> True }; " ++
       "instance InspectF Wrap where { inspectF = \\x -> False }; " ++
       "let { visit x = if inspectF x then True else visit x } in let b = visit (Box 0) in visit (Wrap True)")
      recursiveBool;
    recursiveAccepted "recursive same class demands keep distinct arguments"
      (inspectInstances ++
       "let { f x y = if inspect x then inspect y else f x y } in let b = f 0 True in f False 1")
      recursiveBool;
    recursiveAccepted "recursive class planner retains no leaf demand cycle"
      (inspectClass ++ "let { f x = g x; g x = f x } in True")
      recursiveBool;
    recursiveAccepted "recursive unused lexical let does not export peer demand"
      (inspectClass ++
       "let { f x = if inspect x then True else g x; g y = let k = f in True } in g 0")
      recursiveBool;
    recursiveAccepted "recursive captured predicate preserves independent argument generalization"
      (inspectInstances ++
       "let choose = \\y -> let { f x = if inspect y then True else f x } in let b = f 0 in f True in let b = choose 0 in choose True")
      recursiveBool;
    recursiveAccepted "nested recursive class demand feeds outer recursion"
      (inspectInstances ++
       "let { f n = let { h x = if inspect x then f 0 else h x } in if h True then h 0 else f n } in f 1")
      recursiveBool;
    let {
      genericBox = inspectClass ++ "data Box a = Box a; " ++
        "instance Inspect (Box a) where { inspect = \\x -> True }; ";
      boxRecursion =
        "let { f (Box x) = if inspect (Box x) then True else f (Box x) } in "
    };
    recursiveAccepted "recursive generic instance retains polymorphic Box export"
      (genericBox ++ boxRecursion ++ "f")
      (XForall (XTyVar 0) XBot
        (XArrow (XCon "Box" [XVar (XTyVar 0)]) recursiveBool));
    recursiveAccepted "recursive generic instance accepts Box Int and Box Bool"
      (genericBox ++ boxRecursion ++ "let b = f (Box 0) in f (Box True)")
      recursiveBool;
    recursiveAccepted "mixed signed unsigned qualified recursion"
      (inspectInstances ++
       "let { f :: forall a. Inspect a => a -> Bool; f x = if inspect x then True else g x; g y = f y } in let b = f 0 in g True")
      recursiveBool;
    recursiveAccepted "mixed qualified recursion uses superclass given"
      (strongInstances ++
       "let { f :: forall a. Strong a => a -> Bool; f x = if inspect x then g x else strong x; g y = f y } in let b = f 0 in g True")
      recursiveBool;
    recursiveAccepted "unsigned recursion preserves captured superclass given"
      (inspectClass ++ strongClass ++
       "let { outer :: forall a. Strong a => a -> Bool; outer = \\y -> let { f x = if inspect y then True else f x } in f 0 } in True")
      recursiveBool;
    recursiveAccepted "mutual recursive demands preserve superclass and subclass"
      (strongInstances ++
       "let { f x = if strong x then True else g x; g y = if inspect y then True else f y } in let b = f 0 in g True")
      recursiveBool;
    recursiveResolutionRejected "recursive ambiguity never defaults to sole instance"
      (inspectClass ++ inspectInt ++
       "let { f x = if inspect x then True else f x } in f");
    recursiveResolutionRejected "recursive class demand rejects missing concrete instance"
      (inspectClass ++ inspectInt ++
       "let { f x = if inspect x then True else f x } in f True");
    recursiveResolutionRejected "unsigned peer cannot invent a signed given"
      (inspectClass ++
       "let { f :: forall a. a -> Bool; f x = g x; g y = if inspect y then True else f y } in True");
    recursiveResolutionRejected "recursive output ambiguity never picks sole instance"
      ("class Convert a b where { convert :: a -> b }; " ++
       "instance Convert Int Bool where { convert = \\x -> True }; " ++
       "let { f x = if True then convert x else f x } in f 0");
    putStrLn "shared frontend: qualified recursive inference checks passed"
  };
  -- Declaration provenance and declared-field schemes are independent repairs.
  -- Keep expression annotations and ordinary datatype parameters as controls;
  -- neither is permission to invent a higher-rank checking boundary.
  frontendRepairTarget :: String -> XType -> XTerm -> IO ();
  frontendRepairTarget label expected term = do {
    recursiveCheckedType (label ++ " current target") expected (Check.checkClosed term);
    recursiveCheckedType (label ++ " independent target") expected (Independent.checkClosed term);
    decoded <- recursiveRight (label ++ " target parse")
      (XP.parseTerm "FrontendRepair.xmlf" (Pretty.prettyTerm term));
    recursiveCheckedType (label ++ " current roundtrip") expected (Check.checkClosed decoded);
    recursiveCheckedType (label ++ " independent roundtrip") expected (Independent.checkClosed decoded);
    check (label ++ " roundtrip erasure") (X.equalErased (X.erase term) (X.erase decoded))
  };
  frontendRepairProvenanceChecks :: IO ();
  frontendRepairProvenanceChecks = do {
    declaration <- recursiveRight "parse declaration provenance"
      (P.parseExpr "FrontendRepair.emlf" "let { id :: forall a. a -> a; id = \\x -> x } in id");
    annotation <- recursiveRight "parse expression annotation provenance"
      (P.parseExpr "FrontendRepair.emlf" "let id = ((\\x -> x) :: forall a. a -> a) in id");
    check "declaration parser retains SSignature"
      (case declaration of { SLet _ (SSignature _ _) _ -> True; _ -> False });
    check "expression parser retains SAnn"
      (case annotation of { SLet _ (SAnn _ _) _ -> True; _ -> False });
    hygienicDeclaration <- recursiveRight "hygiene declaration provenance" (Separate.hygiene declaration);
    hygienicAnnotation <- recursiveRight "hygiene expression annotation provenance" (Separate.hygiene annotation);
    check "separate hygiene retains SSignature"
      (case hygienicDeclaration of { SLet _ (SSignature _ _) _ -> True; _ -> False });
    check "separate hygiene retains SAnn"
      (case hygienicAnnotation of { SLet _ (SAnn _ _) _ -> True; _ -> False });
    let {
      identityType = SForall Flexible "a" SBottom (SArrow (STVar "a") (STVar "a"));
      signature = SAnnotation [] (SArrow identityType (SCon "Bool" []));
      expected = XArrow recursiveIdentity recursiveBool;
      unit = XCon "()" [];
      scopedMember = \variable -> ("id", Just (SAnnotation [] (SForall Flexible variable SBottom
          (SArrow (STVar variable) (STVar variable)))), SLam "x" (Just (SAnnotation [] (STVar variable)))
          (SAnn (SVar "x") (SAnnotation [] (STVar variable))))
    };
    let {
      rhs = SLam "g" Nothing (SLet "n" (SApp (SVar "g") (SIntLit 1)) (SApp (SVar "g") (SBoolLit True)))
    };
    declared <- recursiveRight "extract declaration signature"
      (Inference.extractLoweredDeclarations
        (SLet "use" (SSignature rhs signature) (SConstructor "()")));
    annotated <- recursiveRight "extract expression annotation"
      (Inference.extractLoweredDeclarations
        (SLet "use" (SAnn rhs signature) (SConstructor "()")));
    checked <- recursiveRight "extract generated checking boundary"
      (Inference.extractLoweredDeclarations
        (SLet "use" (SChecked (SArrow identityType (SCon "Bool" [])) rhs)
          (SConstructor "()")));
    check "separate extraction recognizes declaration signatures only"
      (case declared of { [(_, Just _, _)] -> True; _ -> False });
    check "separate extraction does not promote SAnn"
      (case annotated of { [(_, Nothing, SAnn _ _)] -> True; _ -> False });
    check "separate extraction does not promote SChecked"
      (case checked of { [(_, Nothing, SChecked _ _)] -> True; _ -> False });
    check "query keys distinguish declaration and expression provenance"
      (not (eqString
        (Query.encodeMember (Query.canonicalMember
          ("use", Nothing, SSignature rhs signature)))
        (Query.encodeMember (Query.canonicalMember
          ("use", Nothing, SAnn rhs signature)))));
    check "query keys alpha rename declaration scoped type variables"
      (eqString (Query.encodeMember (Query.canonicalMember (scopedMember "a")))
        (Query.encodeMember (Query.canonicalMember (scopedMember "b"))));
    object <- recursiveRight "separate rank two declaration inference"
      (Inference.compileLoweredGroup "FrontendRepair" [] [] declared);
    check "separate declaration preserves prescribed rank two interface"
      (case lookup eqString "use" (Separate.unitBindings (Separate.objectInterface object)) of {
        Just actual -> IndependentType.alphaEq actual expected;
        Nothing -> False
      });
    frontendRepairTarget "separate rank two declaration" unit (Separate.objectTerm object);
    check "separate expression annotation still rejects rank two inference"
      (case Inference.compileLoweredGroup "FrontendRepair" [] [] annotated of {
        Left message -> recursiveStartsWith "Inference: type constructor mismatch" message;
        Right _ -> False
      });
    consumer <- recursiveRight "separate rank two imported use"
      (Inference.compileLoweredGroup "FrontendRepairConsumer"
        [Separate.objectInterface object] []
        [("answer", Nothing, SApp (SVar "use") (SLam "x" Nothing (SVar "x")))]);
    check "separate imported rank two use preserves prescribed Bool interface"
      (case lookup eqString "answer" (Separate.unitBindings (Separate.objectInterface consumer)) of {
        Just actual -> IndependentType.alphaEq actual recursiveBool;
        Nothing -> False
      });
    frontendRepairTarget "separate imported rank two use"
      (XArrow expected unit) (Separate.objectTerm consumer)
  };
  frontendTransparentLetChecks :: IO ();
  frontendTransparentLetChecks = do {
    let {
      declared = "let { use :: (forall a. a -> a) -> Bool; use = let marker = True in \\g -> let n = g 1 in g True } in use (\\x -> x)";
      dummy = "class Dummy a where { dummy :: a -> Bool }; "
    };
    recursiveAccepted "checked signature crosses transparent let" declared recursiveBool;
    recursiveAccepted "checked signature crosses transparent let with unused class"
      (dummy ++ declared) recursiveBool;
    recursiveAccepted "checked transparent let retains ordinary rhs generalization"
      "let { use :: (forall a. a -> a) -> Bool; use = let id = \\x -> x in let n = id 1 in \\g -> let b = id True in let m = g 1 in g True } in use (\\x -> x)"
      recursiveBool;
    recursiveRejected "checked transparent let does not generalize captured environment"
      "\\y -> let { use :: (forall a. a -> a) -> Bool; use = let { n :: Int; n = y } in \\g -> (y :: Bool) } in use (\\x -> x)"
      "type constructor mismatch";
    recursiveRejected "checked transparent let preserves expected skolem"
      "let { use :: forall p. (forall a. a -> a) -> p; use = let marker = True in \\g -> True } in use"
      "type constructor mismatch";
    recursiveRejected "checked transparent let preserves explicit lambda annotation"
      "let { use :: (forall a. a -> a) -> Bool; use = let marker = True in \\(g :: Int -> Int) -> g True } in use"
      "type constructor mismatch";
    recursiveRejected "transparent let expression annotation remains a coercion"
      "let use = ((let marker = True in \\g -> let n = g 1 in g True) :: (forall a. a -> a) -> Bool) in use (\\x -> x)"
      "type constructor mismatch"
  };
  frontendRepairSignatureChecks :: IO ();
  frontendRepairSignatureChecks = do {
    frontendTransparentLetChecks;
    let {
      dummy = "class Dummy a where { dummy :: a -> Bool }; ";
      declaration = "let { use :: (forall a. a -> a) -> Bool; use = \\g -> let n = g 1 in g True } in use (\\x -> x)";
      annotation = "let use = ((\\g -> let n = g 1 in g True) :: (forall a. a -> a) -> Bool) in use (\\x -> x)";
      invalid = "let { id :: forall a. a -> a; id = \\x -> 1 } in id True";
      sharedDeclaration = "use :: (forall a. a -> a) -> Bool\nuse g = let { n = g 1 } in g True\nmain = use (\\x -> x)";
      sharedLocal = "main = let { use :: (forall a. a -> a) -> Bool; use g = let { n = g 1 } in g True } in use (\\x -> x)";
      sharedAnnotation = "main = let { use = ((\\g -> let { n = g 1 } in g True) :: (forall a. a -> a) -> Bool) } in use (\\x -> x)"
    };
    recursiveAccepted "rank two declaration without classes" declaration recursiveBool;
    recursiveAccepted "rank two declaration with unused class" (dummy ++ declaration) recursiveBool;
    recursiveRejected "rank two expression annotation without classes" annotation "type constructor mismatch";
    recursiveRejected "rank two expression annotation with unused class" (dummy ++ annotation) "type constructor mismatch";
    recursiveRejected "invalid universal declaration without classes" invalid "type constructor mismatch";
    recursiveRejected "invalid universal declaration with unused class" (dummy ++ invalid) "type constructor mismatch";
    recursiveAccepted "declaration signature scopes parameter type variable"
      "let { f :: forall a. a -> a; f = \\(x :: a) -> x } in f" recursiveIdentity;
    recursiveAccepted "declaration signature scopes parameter type variable with unused class"
      (dummy ++ "let { f :: forall a. a -> a; f = \\(x :: a) -> x } in f") recursiveIdentity;
    recursiveAccepted "recursive declaration signature scopes parameter type variable"
      "let { f :: forall a. a -> a; f = \\(x :: a) -> x } in f" recursiveIdentity;
    recursiveAccepted "recursive declaration signature scopes parameter type variable with unused class"
      (dummy ++ "let { f :: forall a. a -> a; f = \\(x :: a) -> x } in f") recursiveIdentity;
    recursiveAccepted "qualified expression annotation retains dictionary arity"
      "class C a where { method :: a -> Int }; instance C Int where { method x = x }; let f = ((\\x -> method x) :: forall a. C a => a -> Int) in f 1"
      recursiveInt;
    recursiveAccepted "raw do declaration preserves rank two checking"
      "do { let { use :: (forall a. a -> a) -> Bool; use = \\g -> let n = g 1 in g True }; use (\\x -> x) }"
      recursiveBool;
    recursiveRejected "raw do expression annotation preserves inference"
      "do { let { use = ((\\g -> let n = g 1 in g True) :: (forall a. a -> a) -> Bool) }; use (\\x -> x) }"
      "type constructor mismatch";
    recursiveAccepted "shared top declaration preserves rank two checking"
      (source sharedDeclaration) recursiveBool;
    recursiveAccepted "shared local declaration preserves rank two checking"
      (source sharedLocal) recursiveBool;
    recursiveRejected "shared expression annotation preserves inference"
      (source sharedAnnotation) "type constructor mismatch";
    recursiveModulesAccepted "cross module declaration preserves rank two checking"
      (M.singleton "Use" ("Use.emlf", "module Use where\nuse :: (forall a. a -> a) -> Bool\nuse g = let n = g 1 in g True\n"))
      "module Main where\nimport Use\nmain = use (\\x -> x)\n" recursiveBool;
    recursiveModulesAccepted "shared cross module declaration preserves rank two checking"
      (M.singleton "Use" ("Use.hs", prologue ++
        "module Use where\nimport MLF.Primitive\nuse :: (forall a. a -> a) -> Bool\nuse g = let { n = g 1 } in g True\n"))
      (prologue ++ "module Main where\nimport MLF.Primitive\nimport Use\nmain = use (\\x -> x)\n")
      recursiveBool;
    frontendRepairProvenanceChecks
  };
  frontendRepairFieldChecks :: IO ();
  frontendRepairFieldChecks = do {
    let {
      poly = "data Poly = Poly (forall a. a -> a); ";
      polyType = XCon "Poly" [];
      maybe = "data Maybe a = Nothing | Just a; ";
      list = "data List a = Nil | Cons a (List a); ";
      maybeBool = XCon "Maybe" [recursiveBool]
    };
    recursiveAccepted "declared forall field automatic integer instance"
      (poly ++ "\\p -> case p of { Poly g -> g 1 }")
      (XArrow polyType recursiveInt);
    recursiveAccepted "declared forall field independent Int and Bool instances"
      (poly ++ "\\p -> case p of { Poly g -> let n = g 1 in g True }")
      (XArrow polyType recursiveBool);
    recursiveAccepted "declared forall field captured by mutual recursion"
      (poly ++ "\\p -> case p of { Poly g -> let { f n = if eqInt n 0 then g True else h (g n); h n = f n } in f 1 }")
      (XArrow polyType recursiveBool);
    recursiveAccepted "declared forall field preserves captured result parameter"
      "data H a = H (forall b. b -> a); \\x -> case H (\\z -> x) of { H f -> let n = f 1 in f True }"
      recursiveIdentity;
    recursiveRejected "declared forall field cannot generalize captured result parameter"
      "data H a = H (forall b. b -> a); \\x -> case H (\\z -> x) of { H f -> let { n :: Int; n = f 1 } in (f True :: Bool) }"
      "type constructor mismatch";
    recursiveAccepted "declared forall field shadows datatype parameter"
      "data Shadow a = Shadow (forall a. a -> a); \\p -> case p of { Shadow f -> let n = f 1 in f True }"
      (XForall (XTyVar 0) XBot
        (XArrow (XCon "Shadow" [XVar (XTyVar 0)]) recursiveBool));
    recursiveAccepted "declared forall fields retain independent schemes"
      "data P = P (forall a. a -> a) (forall a. a -> a); \\p -> case p of { P f g -> let n = f 1 in let b = g True in let m = g 2 in f False }"
      (XArrow (XCon "P" []) recursiveBool);
    recursiveAccepted "declared forall field nested pattern extraction"
      "data P = P (forall a. a -> a); data Outer = Outer P; \\o -> case o of { Outer (P f) -> let n = f 1 in f True }"
      (XArrow (XCon "Outer" []) recursiveBool);
    recursiveAccepted "declared forall field term shadowing retains lexical scope"
      "data P = P (forall a. a -> a); \\p -> case p of { P f -> let f = \\x -> 1 in f True }"
      (XArrow (XCon "P" []) recursiveInt);
    recursiveAccepted "declared forall field preserves nested rank"
      "data P = P (forall t. (forall a. a -> a) -> t -> t); \\p -> case p of { P f -> let n = f (\\x -> x) 1 in f (\\x -> x) True }"
      (XArrow (XCon "P" []) recursiveBool);
    recursiveAccepted "ordinary field preserves existing nested rank"
      "data Use = Use ((forall a. a -> a) -> Bool); \\v -> case v of { Use k -> k (\\x -> x) }"
      (XArrow (XCon "Use" []) recursiveBool);
    recursiveAccepted "declared forall field independently instantiates higher kinds"
      (maybe ++ list ++
       "data HK = HK (forall (f :: * -> *) a. f a -> f a); \\v -> case v of { HK k -> let n = k (Just 1) in k (Cons True Nil) }")
      (XArrow (XCon "HK" []) (XCon "List" [recursiveBool]));
    recursiveAccepted "declared forall field preserves captured higher kind"
      (maybe ++
       "data Wrap (f :: * -> *) = Wrap (forall a. f a -> f a); \\v -> case v of { Wrap k -> let n = k (Just 1) in k (Just True) }")
      (XArrow (XCon "Wrap" [XCon "Maybe" []]) maybeBool);
    recursiveRejected "declared forall field cannot generalize captured higher kind"
      (maybe ++ list ++
       "data Wrap (f :: * -> *) = Wrap (forall a. f a -> f a); \\v -> case v of { Wrap k -> let n = k (Just 1) in k (Cons True Nil) }")
      "type constructor mismatch";
    recursiveRejected "ordinary unknown field remains monomorphic"
      "data Box a = Box a; case Box (\\x -> x) of { Box f -> let n = f 1 in f True }"
      "type constructor mismatch";
    recursiveAccepted "scrutinee annotated polymorphic datatype argument"
      "data Box a = Box a; case (Box (\\x -> x) :: Box (forall a. a -> a)) of { Box f -> let n = f 1 in f True }"
      recursiveBool;
    recursiveRejected "declared universal field still checks constructor argument"
      "data P = P (forall a. a -> a); P (\\x -> 1)"
      "cannot instantiate a rigid or protected type variable";
    recursiveAccepted "declared vacuous forall field extracts normalized instance"
      "data V = V (forall a. Int); \\v -> case v of { V x -> x }"
      (XArrow (XCon "V" []) recursiveInt);
    recursiveAccepted "declared vacuous forall field preserves captured parameter"
      "data V p = V (forall a. p); \\v -> case v of { V x -> x }"
      (XForall (XTyVar 0) XBot
        (XArrow (XCon "V" [XVar (XTyVar 0)]) (XVar (XTyVar 0))));
    frontendRepairParameterFieldChecks;
    frontendRepairSourceFieldChecks
  };
  frontendRepairParameterFieldChecks :: IO ();
  frontendRepairParameterFieldChecks = do {
    let {
      box = "data Box a = Box a; ";
      boxType = \field -> XCon "Box" [field];
      boxIdentity = boxType recursiveIdentity;
      boxToBool = XArrow boxIdentity recursiveBool;
      useIdentity = "case box of { Box f -> let n = f 1 in f True }";
      choice = "data Choice a = L a | R a; ";
      chosen = "case (L (\\x -> x) :: Choice (forall a. a -> a)) of { ";
      recursivePrefix = "let { loop x = loop x } in ";
      maybe = "data Maybe a = Nothing | Just a; ";
      list = "data List a = Nil | Cons a (List a); ";
      maybeBool = XCon "Maybe" [recursiveBool];
      listBool = XCon "List" [recursiveBool];
      parameter = XVar (XTyVar 0);
      argument = XVar (XTyVar 1);
      capturedResult = XForall (XTyVar 1) XBot (XArrow argument parameter);
      capturedOuter = box ++ "data Outer p = Outer (Box (forall b. b -> p)); ";
      capturedHigher = box ++ maybe ++ list ++
        "data Higher (f :: * -> *) = Higher (Box (forall a. f a -> f a)); ";
      applied = XApply parameter argument;
      higherIdentity = XForall (XTyVar 0) (XBotKind (KArrow Star Star))
        (XForall (XTyVar 1) XBot (XArrow applied applied));
      appliedInt = XApply parameter recursiveInt;
      appliedBool = XApply parameter recursiveBool;
      capturedHigherIdentity = XForall (XTyVar 1) XBot (XArrow applied applied)
    };
    recursiveAccepted "known parameter field from annotated lambda"
      (box ++ "\\(box :: Box (forall a. a -> a)) -> " ++ useIdentity) boxToBool;
    recursiveAccepted "known parameter field from directly checked signed lambda"
      (box ++ "let { use :: Box (forall a. a -> a) -> Bool; use = \\box -> " ++
       useIdentity ++ " } in use") boxToBool;
    recursiveAccepted "checked signature reaches known parameter field through ordinary let"
      (box ++ "let { use :: Box (forall a. a -> a) -> Bool; use = let marker = True in \\box -> " ++
       useIdentity ++ " } in use") boxToBool;
    recursiveAccepted "known parameter field passed first class"
      (box ++ "let { use :: (forall a. a -> a) -> Bool; use = \\g -> let n = g 1 in g True } in " ++
       "\\(box :: Box (forall a. a -> a)) -> case box of { Box f -> use f }") boxToBool;
    recursiveAccepted "known parameter fields share interface not instantiations"
      "data Pair a = Pair a a; \\(pair :: Pair (forall a. a -> a)) -> case pair of { Pair f g -> let n = f 1 in let b = g True in let m = g 2 in f False }"
      (XArrow (XCon "Pair" [recursiveIdentity]) recursiveBool);
    recursiveAccepted "known parameter field nested constructor pattern"
      (box ++ "\\(outer :: Box (Box (forall a. a -> a))) -> case outer of { Box (Box f) -> let n = f 1 in f True }")
      (XArrow (boxType boxIdentity) recursiveBool);
    recursiveAccepted "known parameter field nested case preserves local barrier"
      (box ++ "\\(outer :: Box (Box (forall a. a -> a))) -> case outer of { Box inner -> case inner of { Box f -> let n = f 1 in f True } }")
      (XArrow (boxType boxIdentity) recursiveBool);
    recursiveAccepted "known parameter field term shadowing retains lexical scope"
      (box ++ "\\(box :: Box (forall a. a -> a)) -> case box of { Box f -> let n = f 1 in let f = \\x -> 1 in f True }")
      (XArrow boxIdentity recursiveInt);
    recursiveAccepted "known parameter field preserves captured outer variable"
      (capturedOuter ++ "\\outer -> case outer of { Outer box -> case box of { Box f -> let n = f 1 in f True } }")
      (XForall (XTyVar 0) XBot
        (XArrow (XCon "Outer" [parameter]) parameter));
    recursiveRejected "known parameter field cannot generalize captured outer variable"
      (capturedOuter ++ "\\outer -> case outer of { Outer box -> case box of { Box f -> let { n :: Int; n = f 1 } in (f True :: Bool) } }")
      "type constructor mismatch";
    recursiveAccepted "known parameter field preserves captured skolem identity"
      (box ++ "let { use :: forall p. Box (forall b. b -> p) -> p; use = \\box -> " ++
       useIdentity ++ " } in use")
      (XForall (XTyVar 0) XBot (XArrow (boxType capturedResult) parameter));
    recursiveRejected "known parameter field cannot instantiate captured skolem"
      (box ++ "let { use :: forall p. Box (forall b. b -> p) -> Bool; use = \\box -> case box of { Box f -> let { n :: Int; n = f 1 } in (f True :: Bool) } } in use")
      "type constructor mismatch: Skolem";
    recursiveRejected "abstract parameter is not its polymorphic lower bound"
      (box ++ "let { use :: forall p. Box p -> Bool; use = \\box -> case box of { Box f -> let n = f 1 in f True } } in use")
      "type constructor mismatch: Skolem";
    recursiveAccepted "known parameter field independently instantiates higher kinds"
      (box ++ maybe ++ list ++
       "\\(box :: Box (forall (f :: * -> *) a. f a -> f a)) -> case box of { Box k -> let n = k (Just 1) in k (Cons True Nil) }")
      (XArrow (boxType higherIdentity) listBool);
    recursiveAccepted "known parameter field preserves captured higher kind skolem"
      (box ++ "let { use :: forall (f :: * -> *). Box (forall a. f a -> f a) -> f Int -> f Bool -> f Bool; use = " ++
       "\\box x y -> case box of { Box k -> let n = k x in k y } } in use")
      (XForall (XTyVar 0) (XBotKind (KArrow Star Star))
        (XArrow (boxType capturedHigherIdentity)
          (XArrow appliedInt (XArrow appliedBool appliedBool))));
    recursiveAccepted "known parameter field preserves captured higher kind constructor"
      (capturedHigher ++ "\\outer -> case outer of { Higher box -> case box of { Box k -> let n = k (Just 1) in k (Just True) } }")
      (XArrow (XCon "Higher" [XCon "Maybe" []]) maybeBool);
    recursiveRejected "known parameter field cannot generalize captured higher kind"
      (capturedHigher ++ "\\outer -> case outer of { Higher box -> case box of { Box k -> let n = k (Just 1) in k (Cons True Nil) } }")
      "type constructor mismatch";
    recursiveAccepted "known parameter field exact rigid bottom"
      (box ++ "\\(box :: Box (forall a. a)) -> case box of { Box f -> let n = addInt f 1 in if f then True else False }")
      (XArrow (boxType XBot) recursiveBool);
    recursiveRejected "unknown parameter field is not exact bottom"
      (box ++ "\\box -> case box of { Box f -> let n = addInt f 1 in if f then True else False }")
      "type constructor mismatch";
    recursiveAccepted "parameter field nested rank alone does not require projection"
      (box ++ "\\(box :: Box ((forall a. a -> a) -> Bool)) -> case box of { Box f -> f (\\x -> x) }")
      (XArrow (boxType (XArrow recursiveIdentity recursiveBool)) recursiveBool);
    recursiveAccepted "unknown parameter field ordinary extraction"
      (box ++ "\\box -> case box of { Box value -> value }")
      (XForall (XTyVar 0) XBot (XArrow (boxType parameter) parameter));
    recursiveAccepted "unknown parameter field let alias preserves shared type"
      (box ++ "\\box -> case box of { Box value -> let alias = value in alias }")
      (XForall (XTyVar 0) XBot (XArrow (boxType parameter) parameter));
    recursiveAccepted "unknown parameter field single application"
      (box ++ "case Box (\\x -> x) of { Box f -> f 1 }") recursiveInt;
    recursiveRejected "unknown lambda parameter field remains monomorphic"
      (box ++ "\\box -> " ++ useIdentity) "type constructor mismatch";
    -- Projection is a one-shot local decision. Later application information
    -- must not reopen an unknown field at the earlier case barrier.
    recursiveRejected "later annotated argument cannot reopen parameter projection"
      (box ++ "(\\box -> " ++ useIdentity ++ ") (Box (\\x -> x) :: Box (forall a. a -> a))")
      "type constructor mismatch";
    -- Every alternative must be prepared before the first branch body can
    -- flush generation through an unsigned recursive group, even before use.
    recursiveAccepted "known parameter fields prepared before first branch recursive flush"
      (choice ++ chosen ++ "L f -> " ++ recursivePrefix ++
       "let n = f 1 in f True; R g -> let n = g 2 in g False }") recursiveBool;
    recursiveAccepted "known parameter fields prepared before reversed branch recursive flush"
      (choice ++ chosen ++ "R g -> " ++ recursivePrefix ++
       "let n = g 2 in g False; L f -> let n = f 1 in f True }") recursiveBool;
    recursiveAccepted "known parameter fields prepared before nested case recursive flush"
      (choice ++ "data Unit = Unit; " ++ chosen ++
       "L f -> case Unit of { Unit -> " ++ recursivePrefix ++
       "let n = f 1 in f True }; R g -> let n = g 2 in g False }") recursiveBool;
    recursiveAccepted "known parameter fields prepared before nested recursive group flush"
      (choice ++ chosen ++ "L f -> let { outer x = let { inner y = inner y } in outer x } in " ++
       "let n = f 1 in f True; R g -> let n = g 2 in g False }") recursiveBool;
    ioReturn ()
  };
  frontendCanonicalField :: String -> Field -> Field -> IO ();
  frontendCanonicalField label original expected = do {
    let { actual = Data.canonicalSourceField original };
    check label (eqString (Query.encodeField actual) (Query.encodeField expected));
    check (label ++ " idempotent")
      (eqString (Query.encodeField (Data.canonicalSourceField actual))
        (Query.encodeField actual))
  };
  frontendRepairSourceFieldPureChecks :: IO ();
  frontendRepairSourceFieldPureChecks = do {
    let {
      int = Applied "Int" [];
      bool = Applied "Bool" [];
      dead = Quantified "a" Star int;
      live = Quantified "a" Star (Parameter "a");
      identity = Quantified "a" Star (Function (Parameter "a") (Parameter "a"));
      higherKind = KArrow Star Star;
      declare = \name field -> DataDecl name []
        [ConstructorDecl name [field]];
      checked = declare "Checked" dead;
      local = declare "Local" (Function dead (Applied "Checked" []));
      normalized = declare "Local" (Function int (Applied "Checked" []));
      unbound = declare "Unbound" (Quantified "unused" Star (Parameter "missing"));
      unknown = declare "Unknown" (Quantified "unused" Star (Applied "Missing" []));
      illKinded = DataDeclK "IllKinded" [("f", higherKind)]
        [ConstructorDecl "IllKinded"
          [Quantified "unused" Star (Parameter "f")]]
    };
    frontendCanonicalField "source field drops nested binders inner to outer"
      (Quantified "a" Star (Quantified "b" Star int)) int;
    frontendCanonicalField "source field preserves live alias forall" live live;
    frontendCanonicalField "source field drops only shadowed outer binder"
      (Quantified "a" Star identity) identity;
    frontendCanonicalField "source field preserves outer occurrence beside shadow"
      (Quantified "a" Star (Function (Parameter "a") identity))
      (Quantified "a" Star (Function (Parameter "a") identity));
    frontendCanonicalField "source field retains captured datatype parameter"
      (Quantified "unused" Star (Parameter "p")) (Parameter "p");
    frontendCanonicalField "source field normalizes arrow domain and codomain"
      (Function dead (Quantified "b" Star bool)) (Function int bool);
    frontendCanonicalField "source field normalizes constructor arguments"
      (Applied "Pair" [dead, Quantified "b" Star bool])
      (Applied "Pair" [int, bool]);
    frontendCanonicalField "source field normalizes application function and argument"
      (Application (Quantified "unused" Star (Parameter "f")) dead)
      (Application (Parameter "f") int);
    frontendCanonicalField "source field drops higher kind dead binder"
      (Quantified "f" higherKind dead) int;
    frontendCanonicalField "source field preserves higher kind live binder"
      (Quantified "f" higherKind (Application (Parameter "f") dead))
      (Quantified "f" higherKind (Application (Parameter "f") int));
    actual <- recursiveRight "source declarations validate against checked context"
      (Data.canonicalSourceDeclarations [checked] [local]);
    check "source declarations return only normalized local layouts"
      (case actual of {
        [declaration] -> eqString (Query.encodeDatatype declaration)
          (Query.encodeDatatype normalized);
        _ -> False
      });
    repeated <- recursiveRight "source declaration normalization repeats"
      (Data.canonicalSourceDeclarations [checked] actual);
    check "source declarations are idempotent"
      (eqString (Query.list Query.encodeDatatype repeated)
        (Query.list Query.encodeDatatype actual));
    empty <- recursiveRight "source declarations accept empty source batch"
      (Data.canonicalSourceDeclarations [checked] []);
    check "checked context is not returned as source" (null empty);
    -- Revalidate the combined contract and inspect the checked layout. The
    -- source operation must not rewrite the imported nominal field scheme.
    environment <- recursiveRight "normalized source and unchanged checked context validate"
      (Data.validateDeclarations (append [checked] actual));
    preserved <- recursiveRight "checked context layout remains available"
      (Data.lookupDatatype environment "Checked");
    check "checked context retains its vacuous quantified field"
      (case Data.datatypeConstructors preserved of {
        [ConstructorDecl _ [field]] ->
          eqString (Query.encodeField field) (Query.encodeField dead);
        _ -> False
      });
    check "source normalization rejects original unbound field"
      (case Data.canonicalSourceDeclarations [] [unbound] of {
        Left message -> eqString message "unbound data type parameter: missing";
        Right _ -> False
      });
    check "source normalization rejects original ill kinded field"
      (case Data.canonicalSourceDeclarations [] [illKinded] of {
        Left message -> eqString message "constructor field must have kind *";
        Right _ -> False
      });
    check "source normalization rejects original unknown field constructor"
      (case Data.canonicalSourceDeclarations [] [unknown] of {
        Left message -> eqString message "unknown field type: Missing";
        Right _ -> False
      });
    check "source normalization validates checked context too"
      (case Data.canonicalSourceDeclarations [unbound]
          [declare "Valid" int] of {
        Left message -> eqString message "unbound data type parameter: missing";
        Right _ -> False
      });
    check "source normalization validates combined declaration identities"
      (case Data.canonicalSourceDeclarations [checked] [checked] of {
        Left message -> eqString message "duplicate data type";
        Right _ -> False
      })
  };
  frontendRepairSourceFieldChecks :: IO ();
  frontendRepairSourceFieldChecks = do {
    let {
      vacuous = "data V = V (forall a. Int); ";
      v = XCon "V" [];
      captured = XForall (XTyVar 0) XBot
        (XArrow (XVar (XTyVar 0)) (XCon "Captured" [XVar (XTyVar 0)]))
    };
    recursiveAccepted "vacuous forall constructor as value"
      (vacuous ++ "V") (XArrow recursiveInt v);
    recursiveAccepted "vacuous forall constructor application"
      (vacuous ++ "V 1") v;
    recursiveAccepted "vacuous forall constructor typed payload"
      (vacuous ++ "V (1 :: Int)") v;
    recursiveAccepted "vacuous forall constructor explicitly quantified payload"
      (vacuous ++ "V (1 :: forall a. Int)") v;
    recursiveAccepted "vacuous forall constructor signed local payload"
      (vacuous ++ "let { n :: forall a. Int; n = 1 } in V n") v;
    recursiveAccepted "vacuous forall constructor let alias"
      (vacuous ++ "let make = V in make 1") v;
    recursiveAccepted "vacuous forall constructor partial application"
      "data Partial = Partial (forall a. Int) Bool; Partial 1"
      (XArrow recursiveBool (XCon "Partial" []));
    recursiveAccepted "vacuous forall nested in arrow domain"
      "data Domain = Domain ((forall a. Int) -> Bool); Domain (\\n -> eqInt n 1)"
      (XCon "Domain" []);
    recursiveAccepted "vacuous forall nested in arrow codomain"
      "data Codomain = Codomain (Int -> (forall a. Bool)); Codomain (\\n -> eqInt n 1)"
      (XCon "Codomain" []);
    recursiveAccepted "vacuous forall nested in constructor argument"
      "data Maybe a = Nothing | Just a; data Nested = Nested (Maybe (forall a. Int)); Nested (Just 1)"
      (XCon "Nested" []);
    recursiveAccepted "vacuous forall constructor captures datatype parameter"
      "data Captured p = Captured (forall a. p); \\x -> Captured x" captured;
    recursiveAccepted "vacuous forall constructor shadows datatype parameter"
      "data Shadow a = Shadow (forall a. Int); Shadow"
      (XForall (XTyVar 0) XBot
        (XArrow recursiveInt (XCon "Shadow" [XVar (XTyVar 0)])));
    recursiveAccepted "vacuous forall constructor retains live inner shadow"
      "data Shadow = Shadow (forall a. forall a. a -> a); Shadow"
      (XArrow recursiveIdentity (XCon "Shadow" []));
    recursiveAccepted "vacuous forall constructor drops higher kind dead binder"
      "data Higher = Higher (forall (f :: * -> *) a. Int); Higher 1"
      (XCon "Higher" []);
    recursiveAccepted "vacuous forall constructor preserves live higher rank field"
      "data Mixed = Mixed (forall a b. a -> a); Mixed"
      (XArrow recursiveIdentity (XCon "Mixed" []));
    recursiveRejected "vacuous forall constructor rejects wrong payload"
      (vacuous ++ "V True") "type constructor mismatch";
    recursiveRejected "vacuous forall captured parameter is not generalized"
      "data Captured p = Captured (forall a. p); \\v -> case v of { Captured x -> let { n :: Int; n = x } in (x :: Bool) }"
      "type constructor mismatch";
    recursiveRejected "source normalization rejects raw unbound field"
      "data Unbound = Unbound (forall a. missing); True"
      "unbound data type parameter: missing";
    recursiveRejected "source normalization rejects raw ill kinded field"
      "data IllKinded (f :: * -> *) = IllKinded (forall a. f); True"
      "constructor field must have kind *";
    unknownField <- C.compile "FrontendRepair.emlf" "data Unknown = Unknown (forall a. Missing); True";
    check "source normalization rejects raw unknown field constructor"
      (case unknownField of {
        Left error -> (case C.phase error of { ModuleResolution -> True; _ -> False }) &&
          recursiveContains "name is not in scope: Missing" (C.diagnostic error);
        Right _ -> False
      });
    -- A live alias forall is not empty. Its graph/target agreement limitation
    -- remains unresolved and must not be hidden by dropping the binder.
    compilation <- C.compile "FrontendRepair.emlf" "data Abs = Abs (forall a. a); Abs";
    check "live alias forall constructor remains explicit residual"
      (case compilation of {
        Left error -> (case C.phase error of { Verification -> True; _ -> False }) &&
          eqString "FrontendRepair.emlf: elaboration changed the inferred type" (C.diagnostic error);
        Right _ -> False
      });
    frontendRepairSourceFieldPureChecks
  };
  frontendCanonicalClassType :: String -> SType -> SType -> IO ();
  frontendCanonicalClassType label original expected = do {
    let { actual = Classes.canonicalSourceType original };
    check label (eqString (Query.encodeType actual) (Query.encodeType expected));
    check (label ++ " idempotent")
      (eqString (Query.encodeType (Classes.canonicalSourceType actual))
        (Query.encodeType actual))
  };
  frontendEqualClass :: SClassDecl -> SClassDecl -> Bool;
  frontendEqualClass (SClassDecl name parameters supers methods)
                     (SClassDecl other otherParameters otherSupers otherMethods) =
    eqString name other &&
    eqList (\(a, k) (b, l) -> eqString a b && eqKind k l)
      parameters otherParameters &&
    eqString (Query.list Query.encodePredicate supers)
      (Query.list Query.encodePredicate otherSupers) &&
    eqList (\(a, ty) (b, otherType) -> eqString a b &&
      eqString (Query.encodeType ty) (Query.encodeType otherType)) methods otherMethods;
  frontendRepairSourceClassTypeChecks :: IO ();
  frontendRepairSourceClassTypeChecks = do {
    let {
      int = SCon "Int" [];
      bool = SCon "Bool" [];
      dead = SForall Flexible "unused" SBottom int;
      live = SForall Flexible "a" SBottom (STVar "a");
      identity = SForall Flexible "a" SBottom (SArrow (STVar "a") (STVar "a"));
      higherKind = KArrow Star Star;
      predicate = \ty -> SQualified [SPredicate "Parent" [ty]] int;
      dependent = SForall Flexible "a" SBottom
        (SForall Flexible "b" (STVar "a") (SArrow (STVar "b") (STVar "b")));
      ownBound = SForall Flexible "a" SBottom
        (SForall Flexible "a" (STVar "a") int)
    };
    frontendCanonicalClassType "source class type drops nested dead binders"
      (SForall Flexible "a" SBottom (SForall Flexible "b" SBottom int)) int;
    frontendCanonicalClassType "source class type preserves live alias forall" live live;
    frontendCanonicalClassType "source class type drops only shadowed outer binder"
      (SForall Flexible "a" SBottom identity) identity;
    frontendCanonicalClassType "source class type keeps outer occurrence beside shadow"
      (SForall Flexible "a" SBottom (SArrow (STVar "a") identity))
      (SForall Flexible "a" SBottom (SArrow (STVar "a") identity));
    frontendCanonicalClassType "source class type keeps predicate-only variable"
      (SForall Flexible "a" SBottom (predicate (STVar "a")))
      (SForall Flexible "a" SBottom (predicate (STVar "a")));
    frontendCanonicalClassType "source class type normalizes predicate arguments"
      (SForall Flexible "a" SBottom
        (predicate (SForall Flexible "unused" SBottom (STVar "a"))))
      (SForall Flexible "a" SBottom (predicate (STVar "a")));
    frontendCanonicalClassType "source class type drops predicate shadow outer binder"
      (SForall Flexible "a" SBottom (predicate identity)) (predicate identity);
    frontendCanonicalClassType "source class type retains later bound dependency"
      dependent dependent;
    frontendCanonicalClassType "source class binder does not scope its own bound"
      ownBound ownBound;
    frontendCanonicalClassType "source class type normalizes retained quantifier bound"
      (SForall Flexible "a" dead (STVar "a"))
      (SForall Flexible "a" int (STVar "a"));
    frontendCanonicalClassType "source class type never erases bounded syntax"
      (SForall Flexible "unused" int bool) (SForall Flexible "unused" int bool);
    frontendCanonicalClassType "source class type never erases rigid syntax"
      (SForall Rigid "unused" SBottom int) (SForall Rigid "unused" SBottom int);
    frontendCanonicalClassType "source class type normalizes arrow domain and codomain"
      (SArrow dead (SForall Flexible "unused" SBottom bool)) (SArrow int bool);
    frontendCanonicalClassType "source class type normalizes constructor arguments"
      (SCon "Pair" [dead, SForall Flexible "unused" SBottom bool])
      (SCon "Pair" [int, bool]);
    frontendCanonicalClassType "source class type normalizes both application branches"
      (STypeApp (SForall Flexible "unused" SBottom (STVar "f")) dead)
      (STypeApp (STVar "f") int);
    frontendCanonicalClassType "source class type drops higher kind dead binder"
      (SForall Flexible "f" (SBottomKind higherKind) dead) int;
    frontendCanonicalClassType "source class type retains higher kind live binder"
      (SForall Flexible "f" (SBottomKind higherKind) (STypeApp (STVar "f") dead))
      (SForall Flexible "f" (SBottomKind higherKind) (STypeApp (STVar "f") int))
  };
  frontendRepairSourceClassHeaderChecks :: IO ();
  frontendRepairSourceClassHeaderChecks = do {
    let {
      int = SCon "Int" [];
      a = STVar "a";
      parameters = [("a", Star)];
      rawMethod = SForall Flexible "unused" SBottom (SArrow a int);
      checked = SClassDecl "Checked" parameters [] [("checkedMethod", rawMethod)];
      local = SClassDecl "Local" parameters
        [SPredicate "Checked" [SForall Flexible "unused" SBottom a]]
        [("localMethod", SArrow a (SForall Flexible "unused" SBottom int))];
      normalized = SClassDecl "Local" parameters
        [SPredicate "Checked" [a]]
        [("localMethod", SArrow a int)];
      importedNames = Set.singleton "Checked";
      checkedInfo = Classes.Info checked "Dict_Checked" "Make_Checked" [] [];
      declared = \name method ty -> SClassDecl name parameters [] [(method, ty)];
      importedDuplicate = declared "Imported" "sharedMethod" rawMethod;
      sourceDuplicate = declared "Source" "sharedMethod" rawMethod;
      secondDuplicate = declared "Second" "sharedMethod" rawMethod;
      implicit = declared "Implicit" "implicitMethod"
        (SForall Flexible "unused" SBottom (SArrow a (SArrow (STVar "b") (STVar "b"))));
      implicitExpected = declared "Implicit" "implicitMethod"
        (SArrow a (SArrow (STVar "b") (STVar "b")))
    };
    check "source class maps method and superclass types without changing identities"
      (frontendEqualClass (Classes.canonicalSourceClass local) normalized);
    actual <- recursiveRight "source class headers validate checked context"
      (Classes.canonicalSourceClasses importedNames [] [checked] [local]);
    check "source class headers return only normalized local headers"
      (eqList frontendEqualClass actual [normalized]);
    repeated <- recursiveRight "source class headers normalize repeatedly"
      (Classes.canonicalSourceClasses importedNames [] [checked] actual);
    check "source class header normalization is idempotent"
      (eqList frontendEqualClass repeated actual);
    empty <- recursiveRight "source class headers accept empty source batch"
      (Classes.canonicalSourceClasses importedNames [] [checked] []);
    check "checked class headers are not returned as source" (null empty);
    let { infos = M.fromList compareString
      [ ("Checked", checkedInfo)
      , ("Local", Classes.Info normalized "Dict_Local" "Make_Local" [] [])
      ] };
    checkedDictionary <- recursiveRight "checked class dictionary remains reconstructible"
      (Classes.dictionaryDecl infos checkedInfo);
    check "checked class dictionary preserves its raw quantified method layout"
      (case Data.datatypeConstructors checkedDictionary of {
        [ConstructorDecl _ [field]] ->
          eqString (Query.encodeField field)
            (Query.encodeField (Quantified "unused" Star
              (Function (Parameter "a") (Applied "Int" []))));
        _ -> False
      });
    original <- recursiveRight "source headers retain implicit quantification provenance"
      (Classes.canonicalSourceClasses Set.empty [] [] [implicit]);
    check "source headers return original syntax not inserted implicit quantifiers"
      (eqList frontendEqualClass original [implicitExpected]);
    grouped <- recursiveRight "source class method names preserve imported namespace grouping"
      (Classes.canonicalSourceClasses (Set.singleton "Imported") []
        [importedDuplicate] [sourceDuplicate]);
    check "source class duplicate grouping still normalizes own header"
      (eqList frontendEqualClass grouped
        [declared "Source" "sharedMethod" (SArrow a int)]);
    check "source class same namespace duplicate methods remain invalid"
      (case Classes.canonicalSourceClasses Set.empty []
          [importedDuplicate] [sourceDuplicate] of {
        Left message -> eqString message "duplicate class method";
        Right _ -> False
      });
    check "source class imported grouping never masks duplicate own methods"
      (case Classes.canonicalSourceClasses (Set.singleton "Imported") []
          [importedDuplicate] [sourceDuplicate, secondDuplicate] of {
        Left message -> eqString message "duplicate class method";
        Right _ -> False
      });
    -- This wrapper owns every source header. Its imported-name set separates
    -- method namespaces; unlike checkedHeaders, it is not artifact provenance.
    program <- recursiveRight "source class program normalizes all fresh headers"
      (Classes.canonicalSourceProgram importedNames
        (SClassProgram [] [checked, local] [] (SIntLit 1)));
    check "source class program does not mistake imported names for checked headers"
      (case program of {
        SClassProgram [] headers [] (SIntLit 1) ->
          eqList frontendEqualClass headers
            [declared "Checked" "checkedMethod" (SArrow a int), normalized];
        _ -> False
      });
    check "source class normalization validates raw checked header context"
      (case Classes.canonicalSourceClasses importedNames []
          [declared "Checked" "checkedMethod"
            (SForall Flexible "unused" int (SArrow a int))] [local] of {
        Left message -> eqString message
          "class methods require ordinary forall signatures without bounded or nested class constraints";
        Right _ -> False
      })
  };
  frontendRepairSourceClassChecks :: IO ();
  frontendRepairSourceClassChecks = do {
    let {
      instanceInt = "instance Ignore Int where { ignore = \\x -> x }; ignore 1";
      parent = "class Parent a where { parent :: a -> Int }; ";
      boundedDiagnostic =
        "class methods require ordinary forall signatures without bounded or nested class constraints"
    };
    recursiveAccepted "ordinary class method normalization control"
      ("class Ignore a where { ignore :: a -> Int }; " ++ instanceInt) recursiveInt;
    recursiveAccepted "source class drops leading dead method forall"
      ("class Ignore a where { ignore :: forall b. a -> Int }; " ++ instanceInt) recursiveInt;
    recursiveAccepted "source class drops dead method result forall"
      ("class Ignore a where { ignore :: a -> (forall b. Int) }; " ++ instanceInt) recursiveInt;
    recursiveAccepted "source class drops dead method argument forall"
      ("class Ignore a where { ignore :: a -> (forall b. Int) -> Int }; " ++
       "instance Ignore Int where { ignore = \\x n -> n }; ignore 0 1") recursiveInt;
    recursiveAccepted "source class drops dead forall inside nominal method result"
      ("data Maybe a = Nothing | Just a; " ++
       "class Build a where { build :: a -> Maybe (forall b. Int) }; " ++
       "instance Build Int where { build x = Just x }; build 1")
      (XCon "Maybe" [recursiveInt]);
    recursiveAccepted "source class drops higher kind dead method forall"
      ("class Ignore a where { ignore :: forall (f :: * -> *) b. a -> Int }; " ++ instanceInt)
      recursiveInt;
    recursiveAccepted "source class retains captured higher kind parameter"
      ("data Box a = Box a; " ++
       "class IgnoreF (f :: * -> *) where { ignoreF :: forall b. f Int -> Int }; " ++
       "instance IgnoreF Box where { ignoreF = \\x -> 1 }; ignoreF (Box 0)") recursiveInt;
    recursiveAccepted "source class retains live method forall beside dead binder"
      ("class Keep a where { keep :: forall b c. a -> b -> b }; " ++
       "instance Keep Int where { keep = \\x y -> y }; keep 0 True") recursiveBool;
    recursiveAccepted "source class normalizes superclass argument and preserves given projection"
      (parent ++ "class Parent (forall b. a) => Child a where { child :: a -> Int }; " ++
       "instance Parent Int where { parent = \\x -> x }; " ++
       "instance Child Int where { child = \\x -> x }; " ++
       "let { use :: forall a. Child a => a -> Int; use = \\x -> parent x } in use (child 1)") recursiveInt;
    recursiveRejected "source class rejects raw dead bounded method forall"
      "class Invalid a where { invalid :: forall (b >= Int). a -> Int }; True"
      boundedDiagnostic;
    recursiveRejected "source class rejects raw dead rigid method forall"
      "class Invalid a where { invalid :: forall (b = Int). a -> Int }; True"
      boundedDiagnostic;
    recursiveRejected "source class rejects raw higher kind method result"
      "class Invalid (f :: * -> *) where { invalid :: forall b. f }; True"
      "term annotation must have kind *";
    recursiveRejected "source class rejects raw dead bounded superclass forall"
      (parent ++ "class Parent (forall (b >= Int). a) => Invalid a where { invalid :: a -> Int }; True")
      boundedDiagnostic;
    recursiveRejected "source class rejects free variable in dead superclass bound"
      (parent ++ "class Parent (forall (b >= missing). a) => Invalid a where { invalid :: a -> Int }; True")
      "unbound annotation type variable: missing";
    recursiveRejected "source class rejects kind error in dead superclass bound"
      (parent ++ "class Parent (forall (b >= Int Bool). a) => Invalid a where { invalid :: a -> Int }; True")
      "invalid type constructor arity: a type of kind * cannot be applied";
    recursiveRejected "source class captured parameter cannot become another result type"
      ("class Keep a where { keep :: forall b. a -> a }; " ++
       "instance Keep Int where { keep = \\x -> True }; keep 1")
      "type constructor mismatch";
    recursiveRejected "source class rejects ambiguous method-local constraint"
      (parent ++ "class Invalid a where { invalid :: forall b. Parent b => a -> Int }; True")
      "ambiguous class method";
    frontendRepairSourceClassTypeChecks;
    frontendRepairSourceClassHeaderChecks
  };
  frontendKindInferenceChecks :: IO ();
  frontendKindInferenceChecks = do {
    let {
      starToStar = KArrow Star Star;
      transKind = KArrow starToStar starToStar;
      readerKind = KArrow Star (KArrow starToStar (KArrow Star Star));
      buildDeepKind n =
        let {
          go i acc = if i <= 0 then acc else go (i - 1) (KArrow Star acc)
        } in go n Star;
      deepK = buildDeepKind 12000;
      deepIK = Kind.fromKind deepK;
      buildVarChain n st0 =
        let {
          alloc i acc cur =
            if i < 0
              then (acc, cur)
              else case Kind.freshKindVar cur of {
                (v, cur1) -> alloc (i - 1) (v : acc) cur1
              };
          link vars cur =
            case vars of {
              v1 : v2 : rest ->
                case Kind.unifyKind v1 v2 cur of {
                  Left err -> Left err;
                  Right cur1 -> link (v2 : rest) cur1
                };
              _ -> Right cur
            };
          chainLen subst v acc =
            case v of {
              Kind.IKVar vid ->
                case IM.lookup vid subst of {
                  Just next@(Kind.IKVar _) -> chainLen subst next (acc + 1);
                  _ -> acc
                };
              _ -> acc
            }
        } in case alloc n [] st0 of {
          (descVars, st1) ->
            case (descVars, reverse descVars) of {
              (topVar : _, baseVar : _) ->
                case link descVars st1 of {
                  Left err -> Left err;
                  Right stLinked ->
                    let { rawLen = chainLen (Kind.kindSubst stLinked) topVar 0 } in
                    case Kind.unifyKind baseVar (Kind.IKArrow 0 Kind.IKStar Kind.IKStar) stLinked of {
                      Left err -> Left err;
                      Right stDone ->
                        Right (rawLen, Kind.defaultKind (Kind.kindSubst stDone) topVar)
                    }
                };
              _ -> Left "empty variable chain"
            }
        };
      buildDeclChain n =
        let {
          go i acc =
            if i < 0
              then acc
              else
                let {
                  name = "Chain" ++ showInt i;
                  field =
                    if i == n
                      then Application (Parameter "f") (Parameter "a")
                      else Applied ("Chain" ++ showInt (i + 1)) [Parameter "f", Parameter "a"];
                  decl = DataDecl name ["f", "a"] [ConstructorDecl ("Mk" ++ name) [field]]
                } in go (i - 1) (decl : acc)
        } in go n [];
      buildCycleScc n =
        let {
          go i acc =
            if i < 0
              then acc
              else
                let {
                  name = "Cycle" ++ showInt i;
                  nextIdx = if i == n then 0 else i + 1;
                  refNext = Applied ("Cycle" ++ showInt nextIdx) [Parameter "f", Parameter "a"];
                  fields =
                    if i == n
                      then [refNext, Application (Parameter "f") (Parameter "a")]
                      else [refNext];
                  decl = DataDecl name ["f", "a"] [ConstructorDecl ("Mk" ++ name) fields]
                } in go (i - 1) (decl : acc)
        } in go n [];
      buildDeepField n =
        let {
          intF = Applied "Int" [];
          go i acc = if i <= 0 then acc else go (i - 1) (Function intF acc)
        } in go n intF;
      buildDeepArrow n =
        let {
          intT = SCon "Int" [];
          go i acc = if i <= 0 then acc else go (i - 1) (SArrow intT acc)
        } in SForall Flexible "a" SBottom (go n (STVar "a"));
      buildDeepLambdas n =
        let {
          argB = Binder (Index.fromInt 9001) "x";
          go i acc = if i <= 0 then acc else go (i - 1) (SLocalLambda argB Nothing acc)
        } in go n (SIntLit 0);
      buildDeepLeftApps n =
        let {
          go i acc = if i <= 0 then acc else go (i - 1) (SApp acc (SIntLit 1))
        } in go n (SVar "f");
      buildBombPrefix n =
        let {
          params = map (\i -> "f" ++ showInt i) (range 0 n);
          lastF = "f" ++ showInt n;
          intF = Applied "Int" [];
          stepFields i acc =
            if i <= 0
              then acc
              else
                let {
                  fi = Parameter ("f" ++ showInt i);
                  fnext = Parameter ("f" ++ showInt (i + 1));
                  fld = Application (Application fi fnext) fnext
                } in stepFields (i - 1) (fld : acc)
        } in (params, Application (Application (Parameter lastF) intF) intF : reverse (stepFields (n - 1) []));
      buildBombDecl n =
        case buildBombPrefix n of {
          (params, prefixFields) ->
            DataDecl "Bomb" params
              [ConstructorDecl "Bomb"
                (append prefixFields [Application (Application (Parameter "f0") (Parameter "f1")) (Parameter "f0")])]
        };
      buildSharedDagMismatchDecl n =
        case buildBombPrefix n of {
          (params, prefixFields) ->
            DataDecl "SharedDagMismatch" params
              [ConstructorDecl "SharedDagMismatch"
                (append prefixFields
                  [Application (Application (Parameter "f0") (Parameter "f1")) (Parameter "f1"),
                   Application (Application (Parameter "f0") (Parameter "f1")) (Applied "Int" [])])]
        };
      buildSharedDagValidDecl n =
        case buildBombPrefix n of {
          (params, prefixFields) ->
            DataDecl "SharedDagValid" params
              [ConstructorDecl "SharedDagValid"
                (append prefixFields
                  [Application (Application (Parameter "f0") (Parameter "f1")) (Parameter "f1")])]
        };
      buildIsoDagPair n =
        let {
          mkDag st0 =
            let {
              alloc i acc cur =
                if i < 0 then (acc, cur)
                else case Kind.freshKindVar cur of { (v, cur1) -> alloc (i - 1) (v : acc) cur1 };
              bindChain vars cur =
                case vars of {
                  [lastV] ->
                    case Kind.mkArrow Kind.IKStar Kind.IKStar cur of {
                      (k1, cur1) ->
                        case Kind.mkArrow Kind.IKStar k1 cur1 of {
                          (k2, cur2) -> Kind.unifyKind lastV k2 cur2
                        }
                    };
                  v1 : v2 : rest ->
                    case Kind.mkArrow v2 Kind.IKStar cur of {
                      (k1, cur1) ->
                        case Kind.mkArrow v2 k1 cur1 of {
                          (k2, cur2) ->
                            case Kind.unifyKind v1 k2 cur2 of {
                              Left err -> Left err;
                              Right cur3 -> bindChain (v2 : rest) cur3
                            }
                        }
                    };
                  [] -> Left "empty dag"
                }
            } in case alloc n [] st0 of {
              (revVars, st1) ->
                let { fwd = reverse revVars } in
                case fwd of {
                  v0 : _ ->
                    case bindChain fwd st1 of {
                      Left err -> Left err;
                      Right st2 -> Right (v0, st2)
                    };
                  [] -> Left "empty dag"
                }
            }
        } in case mkDag Kind.emptyKindState of {
          Left err -> Left err;
          Right (rootA, stA) ->
            case mkDag stA of {
              Left err -> Left err;
              Right (rootB, stB) -> Kind.unifyKind rootA rootB stB
            }
        };
      buildStaggeredUnify n =
        let {
          mkF x cur =
            case Kind.mkArrow x Kind.IKStar cur of {
              (k1, cur1) -> Kind.mkArrow x k1 cur1
            };
          mkFF x cur =
            case mkF x cur of {
              (fx, cur1) -> mkF fx cur1
            };
          step i aPrev bPrev cur =
            if i <= 0
              then
                case mkF aPrev cur of {
                  (fa, cur1) -> Kind.unifyKind fa bPrev cur1
                }
              else
                case Kind.freshKindVar cur of {
                  (ai, cur1) ->
                    case Kind.freshKindVar cur1 of {
                      (bi, cur2) ->
                        case mkFF aPrev cur2 of {
                          (ffa, cur3) ->
                            case Kind.unifyKind ai ffa cur3 of {
                              Left err -> Left err;
                              Right cur4 ->
                                case mkFF bPrev cur4 of {
                                  (ffb, cur5) ->
                                    case Kind.unifyKind bi ffb cur5 of {
                                      Left err -> Left err;
                                      Right cur6 -> step (i - 1) ai bi cur6
                                    }
                                }
                            }
                        }
                    }
                }
        } in case mkF Kind.IKStar Kind.emptyKindState of {
          (b0, st0) -> step n Kind.IKStar b0 st0
        };
      buildStaggeredDeclGroup includeMismatch n =
        let {
          mkHelper name =
            DataDecl name ["x", "y"]
              [ConstructorDecl ("Mk" ++ name)
                [Quantified "z" Star (Application (Parameter "z") (Applied "Root" []))]];
          aDecls = map (\i -> mkHelper ("StagA" ++ showInt i)) (range 1 n);
          bDecls = map (\i -> mkHelper ("StagB" ++ showInt i)) (range 1 n);
          endDecl = mkHelper "StagEnd";
          rootParams =
            append
              (map (\i -> "f" ++ showInt i) (range 0 n))
              (append (map (\i -> "g" ++ showInt i) (range 0 n)) ["h"]);
          pairStep i =
            let {
              j = i - 1;
              ai = "StagA" ++ showInt i;
              bi = "StagB" ++ showInt i;
              fj = Parameter ("f" ++ showInt j);
              fi = Parameter ("f" ++ showInt i);
              gj = Parameter ("g" ++ showInt j);
              gi = Parameter ("g" ++ showInt i)
            } in
              [ Applied ai [fj, fj]
              , Application (Application fi (Applied ai [])) (Applied ai [])
              , Applied bi [gj, gj]
              , Application (Application gi (Applied bi [])) (Applied bi [])
              ];
          tailFields =
            let {
              baseTail =
                [ Applied "StagEnd" [Parameter ("f" ++ showInt n), Parameter ("f" ++ showInt n)]
                , Application (Parameter "h") (Applied "StagEnd" [])
                , Application (Parameter "h") (Parameter ("g" ++ showInt n))
                ]
            } in if includeMismatch
              then append baseTail [Application (Parameter "f0") (Applied "Int" [])]
              else baseTail;
          rootFields =
            append
              [ Parameter "f0"
              , Application (Application (Parameter "g0") (Applied "Int" [])) (Applied "Int" [])
              ]
              (append (concatMap pairStep (range 1 n)) tailFields);
          rootDecl = DataDecl "Root" rootParams [ConstructorDecl "MkRoot" rootFields]
        } in append aDecls (append bDecls [endDecl, rootDecl]);
      pad5 i =
        let { s = showInt i } in
        if i < 10 then "0000" ++ s
        else if i < 100 then "000" ++ s
        else if i < 1000 then "00" ++ s
        else if i < 10000 then "0" ++ s
        else s;
      buildWideImplicitClass n =
        let {
          go i acc =
            if i > n then SArrow (STVar "a") acc
            else go (i + 1) (SArrow (STVar ("z" ++ pad5 i)) acc)
        } in SClassDecl "WideImp" [("a", Star)] [] [("wideOp", go 1 (STVar "a"))];
      checkStrictlyAscendingForalls ty =
        let {
          go prev count cur =
            case cur of {
              SForall Flexible v SBottom rest ->
                case prev of {
                  Nothing -> go (Just v) (count + 1) rest;
                  Just p ->
                    if compareString p v < 0
                      then go (Just v) (count + 1) rest
                      else (count, False)
                };
              _ -> (count, True)
            }
        } in go Nothing 0 ty;
      checkStrictlyAscendingNames names =
        let {
          go prev count remaining =
            case remaining of {
              [] -> (count, True);
              v : rest ->
                case prev of {
                  Nothing -> go (Just v) (count + 1) rest;
                  Just p ->
                    if compareString p v < 0
                      then go (Just v) (count + 1) rest
                      else (count, False)
                }
            }
        } in go Nothing 0 names;
      buildDeepForallSig n =
        let {
          go i acc =
            if i <= 0 then acc
            else go (i - 1) (SForall Flexible ("a" ++ showInt i) SBottom acc)
        } in go n (SArrow (STVar "a1") (STVar "a1"));
      buildCheckedSynChain n =
        let {
          go i acc =
            if i > n then reverse acc
            else
              let {
                rhs = if i == 0 then SCon "IO" [] else SCon ("SynChain" ++ showInt (i - 1)) []
              } in go (i + 1) (TypeSynonymDecl ("SynChain" ++ showInt i) [] rhs : acc)
        } in go 0 [];
      countDeepField field =
        let {
          go acc f =
            case f of {
              Function (Applied "Int" []) rest -> go (acc + 1) rest;
              Applied "Int" [] -> (acc, True);
              _ -> (acc, False)
            }
        } in go 0 field;
      buildFibSuperclasses n =
        let {
          go i acc =
            if i > n
              then reverse acc
              else
                let {
                  cname = "FibC" ++ showInt i;
                  supers =
                    if i == 0 then []
                    else if i == 1 then [SPredicate "FibC0" [STVar "a"]]
                    else [SPredicate ("FibC" ++ showInt (i - 1)) [STVar "a"], SPredicate ("FibC" ++ showInt (i - 2)) [STVar "a"]];
                  decl = SClassDecl cname [("a", Star)] supers [("fibm" ++ showInt i, SArrow (STVar "a") (SCon "Int" []))]
                } in go (i + 1) (decl : acc)
        } in go 0 [];
      buildChainSuperclasses n =
        let {
          go i acc =
            if i > n
              then reverse acc
              else
                let {
                  cname = "SupC" ++ showInt i;
                  supers = if i == 0 then [] else [SPredicate ("SupC" ++ showInt (i - 1)) [STVar "a"]];
                  decl = SClassDecl cname [("a", Star)] supers [("supm" ++ showInt i, SArrow (STVar "a") (SCon "Int" []))]
                } in go (i + 1) (decl : acc)
        } in go 0 [];
      identityDecl = DataDecl "Identity" ["a"] [ConstructorDecl "Identity" [Parameter "a"]];
      stateTDecl = DataDecl "StateT" ["s", "m", "a"]
        [ConstructorDecl "StateT"
          [Function (Parameter "s") (Application (Parameter "m") (Applied "(,)" [Parameter "a", Parameter "s"]))]];
      callCCSyn = TypeSynonymDecl "CallCC" [("m", Star), ("a", Star), ("b", Star)]
        (SArrow
          (SArrow (SArrow (STVar "a") (STypeApp (STVar "m") (STVar "b"))) (STypeApp (STVar "m") (STVar "a")))
          (STypeApp (STVar "m") (STVar "a")));
      stateSyn = TypeSynonymDecl "State" [("s", Star)]
        (SCon "StateT" [STVar "s", SCon "Identity" []]);
      stateUseDecl = DataDecl "UseState" ["x"]
        [ConstructorDecl "UseState" [Applied "State" [Parameter "x", Applied "Int" []]]];
      badPartialSynDecl = DataDecl "BadPartial" ["x"]
        [ConstructorDecl "BadPartial" [Applied "State" []]];
      readerTDecl = DataDecl "ReaderT" ["r", "m", "a"]
        [ConstructorDecl "ReaderT" [Function (Parameter "r") (Application (Parameter "m") (Parameter "a"))]];
      monadTransDecl = SClassDecl "MonadTrans" [("t", Star)] []
        [("lift", SArrow (STypeApp (STVar "m") (STVar "a")) (STypeApp (STypeApp (STVar "t") (STVar "m")) (STVar "a")))];
      badOccursSyn = TypeSynonymDecl "BadOccurs" [("m", Star)]
        (STypeApp (STVar "m") (STVar "m"));
      forgedCheckedParamClass = SClassDecl "ForgedParam" [("f", Star)] []
        [("forgedOp", SArrow (STypeApp (STVar "f") (SCon "Int" [])) (SCon "Int" []))];
      forgedCheckedForallClass = SClassDecl "ForgedForall" [("a", Star)] []
        [("forgedForallOp", SForall Flexible "g" SBottom (SArrow (STypeApp (STVar "g") (STVar "a")) (SCon "Int" [])))];
      legacyStarClass = SClassDecl "LegacyOrder" [("a", Star)] []
        [("legacyOp", SArrow (STVar "a") (SArrow (STVar "z") (SArrow (STVar "b") (STVar "z"))))];
      synA = TypeSynonymDecl "SynA" [] (SCon "IO" []);
      synB = TypeSynonymDecl "SynB" [] (SCon "SynA" []);
      useSynBGood = DataDecl "UseSynBGood" [] [ConstructorDecl "UseSynBGood" [Applied "SynB" [Applied "Int" []]]];
      useSynBBad = DataDecl "UseSynBBad" [] [ConstructorDecl "UseSynBBad" [Applied "SynB" []]];
      signedId = SSignature (SLam "x" Nothing (SVar "x"))
        (SAnnotation [] (SForall Flexible "a" SBottom (SArrow (STVar "a") (STVar "a"))));
      rawHigherData = DataDecl "RawHigher" ["f"] [ConstructorDecl "MkRawHigher" [Application (Parameter "f") (Applied "Int" [])]]
    };
    check "iterative deep kind conversion and defaulting are stack-safe"
      (Kind.eqKind (Kind.defaultKind IM.empty deepIK) deepK);
    check "iterative deep 8000-hop kind unification pointer chain resolves root kind"
      (case buildVarChain 8000 Kind.emptyKindState of {
        Right (rawLen, k) -> rawLen == 8000 && Kind.eqKind k starToStar;
        Left _ -> False
      });
    check "kind unification rejects cyclic occurs check"
      (case Kind.freshKindVar Kind.emptyKindState of {
        (v0, st0) ->
          case Kind.unifyKind v0 (Kind.IKArrow 0 v0 Kind.IKStar) st0 of {
            Left msg -> Runner.contains "infinite kind" msg;
            Right _ -> False
          }
      });
    check "memoized occurs check rejects depth-40 exponential arrow DAG bomb"
      (case Kinding.inferDataDeclarations [] [buildBombDecl 40] of {
        Left msg -> Runner.contains "infinite kind" msg;
        Right _ -> False
      });
    check "DAG-aware unifyKind rejects depth-40 shared-DAG mismatch without hitting size limit"
      (case Kinding.inferDataDeclarations [] [buildSharedDagMismatchDecl 40] of {
        Left msg -> Runner.contains "kind mismatch: expected" msg && not (Runner.contains "exceeds maximum size" msg);
        Right _ -> False
      });
    check "DAG-aware unifyKind unifies two distinct depth-40 isomorphic arrow DAGs"
      (case buildIsoDagPair 40 of {
        Right _ -> True;
        Left _ -> False
      });
    check "DAG-aware unifyKind unifies staggered 20-layer (2^41) variable/arrow DAGs"
      (case buildStaggeredUnify 20 of {
        Right _ -> True;
        Left _ -> False
      });
    check "staggered 20-layer declaration-group SCC reaches real f0 Int mismatch while control without f0 Int hits size limit"
      (case (Kinding.inferDataDeclarations [] (buildStaggeredDeclGroup True 20),
             Kinding.inferDataDeclarations [] (buildStaggeredDeclGroup False 20)) of {
        (Left msgBad, Left msgCtrl) ->
          Runner.contains "kind mismatch: expected" msgBad &&
          not (Runner.contains "exceeds maximum size" msgBad) &&
          Runner.contains "exceeds maximum size" msgCtrl;
        _ -> False
      });
    check "combined header kind size limit accepts n=15 and rejects n=16 and n=40"
      (case (Kinding.inferDataDeclarations [] [buildSharedDagValidDecl 15],
             Kinding.inferDataDeclarations [] [buildSharedDagValidDecl 16],
             Kinding.inferDataDeclarations [] [buildSharedDagValidDecl 40]) of {
        (Right [_], Left msg16, Left msg40) ->
          Runner.contains "exceeds maximum size" msg16 &&
          Runner.contains "exceeds maximum size" msg40;
        _ -> False
      });
    check "kindOf on SCon evaluates all argument errors before constructor arity mismatch"
      (case Kinding.kindOf Data.emptyDataEnv M.empty (SCon "Int" [SCon "Int" [], STVar "missing"]) of {
        Left msg -> Runner.contains "unbound annotation type variable: missing" msg;
        Right _ -> False
      });
    chainDecls <- recursiveRight "deep 2000-declaration SCC kind inference succeeds"
      (Kinding.inferDataDeclarations [] (buildDeclChain 2000));
    check "deep SCC chain propagates higher-kinded parameter to head"
      (case chainDecls of {
        DataDeclK "Chain0" [("f", kf), ("a", ka)] _ : _ ->
          Kind.eqKind kf starToStar && Kind.eqKind ka Star;
        _ -> False
      });
    cycleDecls <- recursiveRight "500-node mutual SCC cycle propagates higher kind across full cycle"
      (Kinding.inferDataDeclarations [] (buildCycleScc 500));
    check "500-node mutual SCC cycle infers higher-kinded parameter on Cycle0"
      (case cycleDecls of {
        DataDeclK "Cycle0" [("f", kf), ("a", ka)] _ : _ ->
          Kind.eqKind kf starToStar && Kind.eqKind ka Star;
        _ -> False
      });
    deepFieldDecls <- recursiveRight "20000-deep Function constructor field is stack-safe"
      (Kinding.inferDataDeclarations [] [DataDecl "DeepField" [] [ConstructorDecl "MkDeepField" [buildDeepField 20000]]]);
    check "20000-deep Function field forces full zonkInferField result to terminal Int"
      (case deepFieldDecls of {
        [DataDecl "DeepField" [] [ConstructorDecl "MkDeepField" [fld]]] ->
          case countDeepField fld of { (depth, ok) -> depth == 20000 && ok };
        _ -> False
      });
    emptyDataEnv <- recursiveRight "empty DataEnv validates" (Data.validateDeclarations []);
    deepSchemeRes <- recursiveRight "20000-deep SArrow inferSchemeKinds is stack-safe"
      (Kinding.inferSchemeKinds emptyDataEnv M.empty M.empty True (buildDeepArrow 20000));
    check "20000-deep SArrow inferSchemeKinds returns SForall"
      (case deepSchemeRes of {
        SForall Flexible "a" SBottom (SArrow _ _) -> True;
        _ -> False
      });
    check "tail-recursive kindArity handles 20000-arrow DataEnv constructor under 2 MiB stack"
      (let { wideEnv = Data.withKinds [("Wide", buildDeepKind 20000)] } in
       case Kinding.inferSchemeKinds wideEnv M.empty M.empty True (SCon "Wide" []) of {
         Left msg -> Runner.contains "invalid type constructor arity" msg;
         Right _ -> False
       });
    let {
      innerLocalSig = SSignature (SLam "y" Nothing (SLam "z" Nothing (SVar "z")))
        (SAnnotation [] (SForall Flexible "b" SBottom (SArrow (STVar "b") (SArrow (STVar "a1") (STVar "a1")))));
      outerDeepForallExpr = SSignature (SLet "inner" innerLocalSig (SVar "inner"))
        (SAnnotation [] (buildDeepForallSig 10000));
      outerDeepBoundExpr = SSignature (SLet "inner" innerLocalSig (SVar "inner"))
        (SAnnotation [] (SForall Rigid "a1" (buildDeepArrow 20000) (SArrow (STVar "a1") (STVar "a1"))))
    };
    deepForallScopeRes <- recursiveRight "10000-forall outer scope entering inner signature is stack-safe"
      (Kinding.inferExpressionAnnotations emptyDataEnv M.empty M.empty outerDeepForallExpr);
    deepBoundScopeRes <- recursiveRight "20000-arrow rigid SForall bound via iterative kindOf is stack-safe"
      (Kinding.inferExpressionAnnotations emptyDataEnv M.empty M.empty outerDeepBoundExpr);
    check "deep outer scope tests preserve SSignature structure"
      (case (deepForallScopeRes, deepBoundScopeRes) of {
        (SSignature (SLet "inner" _ _) _, SSignature (SLet "inner" _ _) _) -> True;
        _ -> False
      });
    deepLamRes <- recursiveRight "20000-deep SLocalLambda inferExpressionAnnotations is stack-safe"
      (Kinding.inferExpressionAnnotations emptyDataEnv M.empty M.empty (SLet "id" signedId (buildDeepLambdas 20000)));
    deepAppRes <- recursiveRight "20000-deep left-nested SApp inferExpressionAnnotations is stack-safe"
      (Kinding.inferExpressionAnnotations emptyDataEnv M.empty M.empty (SLet "id" signedId (buildDeepLeftApps 20000)));
    check "deep SLocalLambda and SApp inferExpressionAnnotations preserve outer SLet"
      (case (deepLamRes, deepAppRes) of {
        (SLet "id" _ (SLocalLambda _ _ _), SLet "id" _ (SApp _ _)) -> True;
        _ -> False
      });
    synGroup <- recursiveRight "higher-kinded type synonyms and datatypes infer together"
      (Kinding.inferDeclarationGroup [] [] [] [identityDecl, stateTDecl, stateUseDecl] [callCCSyn, stateSyn] []);
    check "type synonyms infer higher-kinded parameters and result kind"
      (case synGroup of {
        ([DataDecl "Identity" ["a"] _, DataDeclK "StateT" [("s", ks), ("m", km), ("a", ka)] _, DataDecl "UseState" ["x"] _],
         [TypeSynonymDecl "CallCC" [("m", kmc), ("a", kac), ("b", kbc)] _, TypeSynonymDecl "State" [("s", kss)] _],
         []) ->
          Kind.eqKind ks Star && Kind.eqKind km starToStar && Kind.eqKind ka Star &&
          Kind.eqKind kmc starToStar && Kind.eqKind kac Star && Kind.eqKind kbc Star &&
          Kind.eqKind kss Star;
        _ -> False
      });
    checkedSyns1 <- recursiveRight "higher-kinded chained synonyms infer via inferTypeSynonyms"
      (Kinding.inferTypeSynonyms [] [] [synA, synB]);
    checkedSynGood <- recursiveRight "checked chained synonyms retain higher-kinded result across groups (reverse order)"
      (Kinding.inferDeclarationGroup [] (reverse checkedSyns1) [] [useSynBGood] [] []);
    check "checked chained synonym accepts saturated application and rejects bare kind * -> *"
      (case (checkedSynGood, Kinding.inferDeclarationGroup [] checkedSyns1 [] [useSynBBad] [] []) of {
        (([DataDecl "UseSynBGood" [] _], [], []), Left _) -> True;
        _ -> False
      });
    let {
      longCheckedSyns = buildCheckedSynChain 5000;
      useChainTip = DataDecl "UseChainTip" [] [ConstructorDecl "UseChainTip" [Applied "SynChain5000" [Applied "Int" []]]];
      useIntOnly = DataDecl "UseIntOnly" [] [ConstructorDecl "UseIntOnly" [Applied "Int" []]]
    };
    longChainFwd <- recursiveRight "5000-link checked synonym chain (forward) evaluates strictly at tip"
      (Kinding.inferDeclarationGroup [] longCheckedSyns [] [useChainTip] [] []);
    longChainRev <- recursiveRight "5000-link checked synonym chain (reverse) evaluates strictly at tip"
      (Kinding.inferDeclarationGroup [] (reverse longCheckedSyns) [] [useChainTip] [] []);
    check "5000-link checked synonym chain succeeds in both forward and reverse orders"
      (case (longChainFwd, longChainRev) of {
        (([DataDecl "UseChainTip" [] _], [], []), ([DataDecl "UseChainTip" [] _], [], [])) -> True;
        _ -> False
      });
    check "invalid or cyclic checked type synonym propagates exact error on independent own datatype"
      (case (Kinding.inferDeclarationGroup [] [TypeSynonymDecl "BrokenSyn" [] (SArrow (SCon "IO" []) (SCon "Int" []))] [] [useIntOnly] [] [],
             Kinding.inferDeclarationGroup [] [TypeSynonymDecl "CycA" [] (SCon "CycB" []), TypeSynonymDecl "CycB" [] (SCon "CycA" [])] [] [useIntOnly] [] []) of {
        (Left msg1, Left msg2) ->
          Runner.contains "invalid type constructor arity" msg1 &&
          Runner.contains "cyclic type synonym" msg2;
        _ -> False
      });
    check "partially applied type synonym is rejected during kind inference"
      (case Kinding.inferDeclarationGroup [] [] [] [identityDecl, stateTDecl, badPartialSynDecl] [stateSyn] [] of {
        Left msg -> Runner.contains "partially applied type synonym" msg;
        Right _ -> False
      });
    check "occurs check rejects infinite kind in type synonym"
      (case Kinding.inferTypeSynonyms [] [] [badOccursSyn] of {
        Left msg -> Runner.contains "infinite kind" msg;
        Right _ -> False
      });
    check "checked class header with recorded Star parameter is rejected by canonicalSourceHeaders and lowerSeparateClasses"
      (case (Classes.canonicalSourceHeaders Set.empty [] [forgedCheckedParamClass] [] [],
             Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [forgedCheckedParamClass] [] (SConstructor "()"))) of {
        (Left _, Left _) -> True;
        _ -> False
      });
    check "checked class method with recorded SBottom forall is not widened by canonicalSourceClasses or lowerSeparateClasses"
      (case (Classes.canonicalSourceClasses Set.empty [] [forgedCheckedForallClass] [],
             Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [forgedCheckedForallClass] [] (SConstructor "()"))) of {
        (Left _, Left _) -> True;
        _ -> False
      });
    check "imported external value signature with recorded SBottom forall is rejected while explicit * -> * passes"
      (let {
        forgedExt = SForall Flexible "g" SBottom (SArrow (STypeApp (STVar "g") (SCon "Int" [])) (SCon "Int" []));
        validExt = SForall Flexible "g" (SBottomKind starToStar) (SArrow (STypeApp (STVar "g") (SCon "Int" [])) (SCon "Int" []))
      } in case (Classes.lowerSeparateClasses (M.singleton "ext" forgedExt) [] (SClassProgram [] [legacyStarClass] [] (SConstructor "()")),
                 Classes.lowerSeparateClasses (M.singleton "ext" validExt) [] (SClassProgram [] [legacyStarClass] [] (SConstructor "()"))) of {
        (Left msg, Right _) -> Runner.contains "a type of kind * cannot be applied" msg;
        _ -> False
      });
    wideMethodCls <- recursiveRight "10000 distinct all-Star implicit method variables sort stack-safely"
      (Kinding.inferMethodImplicitKinds emptyDataEnv (M.singleton "WideImp" [Star]) (buildWideImplicitClass 10000));
    check "10000 all-Star implicit method variables are quantified in strictly ascending order"
      (case wideMethodCls of {
        SClassDecl "WideImp" _ [] [("wideOp", mty)] ->
          case checkStrictlyAscendingForalls mty of { (cnt, ok) -> cnt == 10000 && ok };
        _ -> False
      });
    let {
      wideTEnv = Data.withKinds [("WideT", buildDeepKind 10000)];
      wideInstArgs = [SCon "WideT" (map (\i -> STVar ("z" ++ pad5 i)) (reverse (range 1 10000)))]
    };
    wideInstRes <- recursiveRight "10000 distinct instance variables sort stack-safely in inferInstanceHeadKinds"
      (Kinding.inferInstanceHeadKinds wideTEnv (M.singleton "WideC" [Star]) [] "WideC" wideInstArgs);
    check "10000 instance variables are returned in strictly ascending order"
      (case wideInstRes of {
        (vs, _) -> case checkStrictlyAscendingNames (map fst vs) of { (cnt, ok) -> cnt == 10000 && ok }
      });
    fibClasses <- recursiveRight "30-level Fibonacci superclass DAG validates in linear time"
      (Classes.canonicalSourceClasses Set.empty [] [] (buildFibSuperclasses 30));
    chainClasses <- recursiveRight "500-deep linear superclass chain validates through canonicalSourceClasses"
      (Classes.canonicalSourceClasses Set.empty [] [] (buildChainSuperclasses 500));
    deepCycleCheck <- recursiveRight "20000-deep reversed linear superclass chain is stack-safe in checkSuperclassCycles"
      (Classes.checkSuperclassCycles (reverse (buildChainSuperclasses 20000)));
    check "Fibonacci DAG and deep reversed superclass chain checks succeed"
      (seq deepCycleCheck (length fibClasses == 31 && length chainClasses == 501));
    legacyInferred <- recursiveRight "legacy all-Star implicit method variables stay sorted b then z"
      (Kinding.inferMethodImplicitKinds emptyDataEnv (M.singleton "LegacyOrder" [Star]) legacyStarClass);
    legacyLowered <- recursiveRight "lowerSeparateClasses canonicalizes Dict_LegacyOrder to first-occurrence z then b"
      (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [legacyStarClass] [] (SConstructor "()")));
    check "all-Star implicit method inference keeps alphabetical b, z while Dict_ layout canonicalizes to graph DFS order z, b"
      (case (legacyInferred, legacyLowered) of {
        (SClassDecl "LegacyOrder" _ [] [("legacyOp", SForall Flexible "b" SBottom (SForall Flexible "z" SBottom _))],
         (SProgram [DataDeclK "Dict_LegacyOrder" _ [ConstructorDecl "Make_LegacyOrder" [Quantified "z" Star (Quantified "b" Star _)]]] _, _)) -> True;
        _ -> False
      });
    check "managed method constraints preserve nested q (q (a -> a)), interleaved forall, and single [p, p] without merging while rejecting inner arrow/app/con/bound constraints"
      (let {
        p = SPredicate "MLFHasCallStack" [];
        q = SQualified [p];
        aa = SArrow (STVar "a") (STVar "a");
        nestedCls = SClassDecl "C" [("a", Star)] [] [("op", q (q aa))];
        interleavedCls = SClassDecl "CI" [("a", Star)] [] [("op", q (SForall Flexible "b" SBottom (q (SArrow (STVar "a") (SArrow (STVar "b") (STVar "b"))))))];
        singleDupCls = SClassDecl "CD" [("a", Star)] [] [("op", SQualified [p, p] aa)];
        innerArrowCls = SClassDecl "CBad1" [("a", Star)] [] [("op", SArrow (STVar "a") (q (STVar "a")))];
        outerInnerArrowCls = SClassDecl "CBad2" [("a", Star)] [] [("op", q (SArrow (STVar "a") (q (STVar "a"))))];
        innerAppCls = SClassDecl "CBad3" [("f", starToStar)] [] [("op", STypeApp (STVar "f") (q (SCon "Int" [])))];
        innerConCls = SClassDecl "CBad4" [("a", Star)] [] [("op", SCon "Maybe" [q (STVar "a")])];
        innerBoundCls = SClassDecl "CBad5" [("a", Star)] [] [("op", SForall Flexible "b" (q (STVar "a")) (SArrow (STVar "b") (STVar "a")))];
        dualIntArityCls = SClassDecl "CDualInt" [("a", Star)] [] [("op", q (SArrow (SCon "Int" [STVar "a"]) (q (STVar "a"))))];
        dualIOArityCls = SClassDecl "CDualIO" [("a", Star)] [] [("op", q (SArrow (SCon "IO" []) (q (STVar "a"))))];
        dualBoundQualCls = SClassDecl "CDualBndQ" [("a", Star)] [] [("op", q (SForall Flexible "b" (q (STVar "a")) (SArrow (STVar "b") (q (STVar "a")))))];
        dualBoundArityCls = SClassDecl "CDualBndA" [("a", Star)] [] [("op", q (SForall Flexible "b" (SCon "Int" [STVar "a"]) (SArrow (STVar "b") (q (STVar "a")))))];
        buildDeepLeftArrowQual n =
          let {
            go i acc = if i <= 0 then acc else go (i - 1) (SArrow acc (STVar "a"))
          } in q (go n (q (STVar "a")));
        deepLeftQualCls = SClassDecl "CDeepBad" [("a", Star)] [] [("op", buildDeepLeftArrowQual 20000)];
        maybeDecl = DataDecl "Maybe" ["x"] [ConstructorDecl "Nothing" [], ConstructorDecl "Just" [Parameter "x"]];
        twoEvidenceField fld =
          case fld of {
            Function (Applied "MLFStackEvidence" []) (Function (Applied "MLFStackEvidence" []) (Function (Parameter "a") (Parameter "a"))) -> True;
            _ -> False
          };
        okNestedHdr =
          case Classes.canonicalSourceHeaders Set.empty [] [] [] [nestedCls] of {
            Right ([], [SClassDecl "C" [("a", Star)] [] [("op", SQualified [SPredicate "MLFHasCallStack" []] (SQualified [SPredicate "MLFHasCallStack" []] (SArrow (STVar "a") (STVar "a"))))]]) -> True;
            _ -> False
          };
        okNestedSep =
          case Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [nestedCls] [] (SConstructor "()")) of {
            Right (SProgram [DataDeclK "Dict_C" [("a", Star)] [ConstructorDecl "Make_C" [fld]]] _, _) -> twoEvidenceField fld;
            _ -> False
          };
        okInterleaved =
          case (Classes.canonicalSourceHeaders Set.empty [] [] [] [interleavedCls],
                Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [interleavedCls] [] (SConstructor "()"))) of {
            (Right ([], [SClassDecl "CI" [("a", Star)] [] [("op", SQualified [SPredicate "MLFHasCallStack" []] (SForall Flexible "b" SBottom (SQualified [SPredicate "MLFHasCallStack" []] (SArrow (STVar "a") (SArrow (STVar "b") (STVar "b"))))))]]),
             Right (SProgram [DataDeclK "Dict_CI" [("a", Star)] [ConstructorDecl "Make_CI" [Function (Applied "MLFStackEvidence" []) (Quantified "b" Star (Function (Applied "MLFStackEvidence" []) (Function (Parameter "a") (Function (Parameter "b") (Parameter "b")))))]]] _, _)) -> True;
            _ -> False
          };
        okSingleDupHdr =
          case Classes.canonicalSourceHeaders Set.empty [] [] [] [singleDupCls] of {
            Right ([], [SClassDecl "CD" [("a", Star)] [] [("op", SQualified [SPredicate "MLFHasCallStack" [], SPredicate "MLFHasCallStack" []] (SArrow (STVar "a") (STVar "a")))]]) -> True;
            _ -> False
          };
        okSingleDupSep =
          case Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [singleDupCls] [] (SConstructor "()")) of {
            Right (SProgram [DataDeclK "Dict_CD" [("a", Star)] [ConstructorDecl "Make_CD" [fld]]] _, _) -> twoEvidenceField fld;
            _ -> False
          };
        rejectsWith needle msgRes =
          case msgRes of {
            Left msg -> Runner.contains needle msg;
            Right _ -> False
          };
        rejectsOuter = rejectsWith "managed method constraints must occur outside the method body type";
        rejectsBound = rejectsWith "class constraints must be translated before kind checking";
        okBad =
          rejectsOuter (Classes.canonicalSourceHeaders Set.empty [] [] [] [innerArrowCls]) &&
          rejectsOuter (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [innerArrowCls] [] (SConstructor "()"))) &&
          rejectsOuter (Classes.canonicalSourceHeaders Set.empty [] [] [] [outerInnerArrowCls]) &&
          rejectsOuter (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [outerInnerArrowCls] [] (SConstructor "()"))) &&
          rejectsOuter (Classes.canonicalSourceHeaders Set.empty [] [] [] [innerAppCls]) &&
          rejectsOuter (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [innerAppCls] [] (SConstructor "()"))) &&
          rejectsOuter (Classes.canonicalSourceHeaders Set.empty [] [] [maybeDecl] [innerConCls]) &&
          rejectsOuter (Classes.lowerSeparateClasses M.empty [] (SClassProgram [maybeDecl] [innerConCls] [] (SConstructor "()"))) &&
          rejectsBound (Classes.canonicalSourceHeaders Set.empty [] [] [] [innerBoundCls]) &&
          rejectsBound (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [innerBoundCls] [] (SConstructor "()"))) &&
          rejectsOuter (Classes.canonicalSourceHeaders Set.empty [] [] [] [dualIntArityCls]) &&
          rejectsOuter (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [dualIntArityCls] [] (SConstructor "()"))) &&
          rejectsOuter (Classes.canonicalSourceHeaders Set.empty [] [] [] [dualIOArityCls]) &&
          rejectsOuter (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [dualIOArityCls] [] (SConstructor "()"))) &&
          rejectsOuter (Classes.canonicalSourceHeaders Set.empty [] [] [] [dualBoundQualCls]) &&
          rejectsOuter (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [dualBoundQualCls] [] (SConstructor "()"))) &&
          rejectsOuter (Classes.canonicalSourceHeaders Set.empty [] [] [] [dualBoundArityCls]) &&
          rejectsOuter (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [dualBoundArityCls] [] (SConstructor "()"))) &&
          rejectsOuter (Classes.canonicalSourceHeaders Set.empty [] [] [] [deepLeftQualCls]) &&
          rejectsOuter (Kinding.inferMethodImplicitKinds emptyDataEnv (M.singleton "CDeepBad" [Star]) deepLeftQualCls)
      } in okNestedHdr && okNestedSep && okInterleaved && okSingleDupHdr && okSingleDupSep && okBad);
    directLower <- recursiveRight "lowerClasses accepts raw unannotated higher-kinded DataDecl directly"
      (Classes.lowerClasses (SClassProgram [rawHigherData] [] [] (SConstructor "()")));
    check "lowerClasses infers DataDeclK for raw higher-kinded datatype"
      (case directLower of {
        (SProgram [DataDeclK "RawHigher" [("f", kf)] _] _, _) -> Kind.eqKind kf starToStar;
        _ -> False
      });
    check "instance C (Int -> Int) reports class parameter kind mismatch before head-shape error"
      (let {
        hkClass = SClassDecl "HK" [("f", starToStar)] [] [("hkOp", SArrow (STypeApp (STVar "f") (SCon "Int" [])) (SCon "Int" []))];
        badInst = SInstanceDecl [] [] "HK" [SArrow (SCon "Int" []) (SCon "Int" [])] [("hkOp", SLam "x" Nothing (SIntLit 0))]
      } in case Classes.lowerClasses (SClassProgram [] [hkClass] [badInst] (SConstructor "()")) of {
        Left msg -> Runner.contains "class parameter kind mismatch" msg;
        Right _ -> False
      });
    headers1 <- recursiveRight "canonicalSourceHeaders infers ReaderT and MonadTrans"
      (Classes.canonicalSourceHeaders Set.empty [] [] [readerTDecl] [monadTransDecl]);
    headers2 <- recursiveRight "canonicalSourceHeaders is idempotent on inferred higher-kinded headers"
      (case headers1 of {
        (ds1, cs1) -> Classes.canonicalSourceHeaders Set.empty [] [] ds1 cs1
      });
    check "canonicalSourceHeaders infers exact kinds and preserves idempotence"
      (case (headers1, headers2) of {
        (([DataDeclK "ReaderT" rParams _], [c1@(SClassDecl "MonadTrans" [("t", kt)] [] [("lift", SArrow _ _)])]),
         ([DataDeclK "ReaderT" rParams2 _], [c2])) ->
          Kind.eqKind (foldr (\(_, k) acc -> KArrow k acc) Star rParams) readerKind &&
          Kind.eqKind (foldr (\(_, k) acc -> KArrow k acc) Star rParams2) readerKind &&
          Kind.eqKind kt transKind &&
          frontendEqualClass c1 c2;
        _ -> False
      });
    inferredTrans <- recursiveRight "inferMethodImplicitKinds preserves first-occurrence order and higher kind"
      (case headers1 of {
        (ds1, [c1]) ->
          case Data.validateDeclarations ds1 of {
            Left err -> Left err;
            Right dEnv ->
              Kinding.inferMethodImplicitKinds dEnv (M.singleton "MonadTrans" [transKind]) c1
          };
        _ -> Left "unexpected canonicalSourceHeaders shape"
      });
    check "inferMethodImplicitKinds binds m :: * -> * before a :: * on MonadTrans.lift"
      (case inferredTrans of {
        SClassDecl "MonadTrans" [("t", kt)] []
          [("lift", SForall Flexible "m" (SBottomKind km) (SForall Flexible "a" SBottom _))] ->
          Kind.eqKind kt transKind && Kind.eqKind km starToStar;
        _ -> False
      });
    let {
      baseMod =
        "-- mlf:syntax mlf-haskell-v1\n" ++
        "module BaseM where\n" ++
        "data Identity a = Identity a\n" ++
        "runIdentity (Identity x) = x\n" ++
        "newtype ReaderT r m a = ReaderT { runReaderT :: r -> m a }\n" ++
        "newtype StateT s m a = StateT { runStateT :: s -> m (a, s) }\n" ++
        "class Monad m => MonadState s m where\n" ++
        "  get :: m s\n" ++
        "  put :: s -> m ()\n" ++
        "  state :: (s -> (a, s)) -> m a\n" ++
        "  state f = do\n" ++
        "    s <- get\n" ++
        "    case f s of\n" ++
        "      (a, s') -> do\n" ++
        "        put s'\n" ++
        "        return a\n" ++
        "class MonadTrans t where\n" ++
        "  lift :: m a -> t m a\n" ++
        "instance Functor Identity where\n" ++
        "  fmap f (Identity x) = Identity (f x)\n" ++
        "instance Applicative Identity where\n" ++
        "  pure x = Identity x\n" ++
        "  Identity f <*> Identity x = Identity (f x)\n" ++
        "instance Monad Identity where\n" ++
        "  Identity x >>= f = f x\n" ++
        "instance Functor m => Functor (ReaderT r m) where\n" ++
        "  fmap f (ReaderT g) = ReaderT (\\r -> fmap f (g r))\n" ++
        "instance Applicative m => Applicative (ReaderT r m) where\n" ++
        "  pure x = ReaderT (\\_ -> pure x)\n" ++
        "  ReaderT ff <*> ReaderT fx = ReaderT (\\r -> ff r <*> fx r)\n" ++
        "instance Monad m => Monad (ReaderT r m) where\n" ++
        "  ReaderT g >>= k = ReaderT (\\r -> g r >>= (\\a -> runReaderT (k a) r))\n" ++
        "instance MonadTrans (ReaderT r) where\n" ++
        "  lift ma = ReaderT (\\_ -> ma)\n" ++
        "instance Functor m => Functor (StateT s m) where\n" ++
        "  fmap f (StateT g) = StateT (\\s -> fmap (\\(a, s') -> (f a, s')) (g s))\n" ++
        "instance Monad m => Applicative (StateT s m) where\n" ++
        "  pure a = StateT (\\s -> return (a, s))\n" ++
        "  StateT ff <*> StateT fx = StateT (\\s -> ff s >>= (\\(f, s1) -> fx s1 >>= (\\(x, s2) -> return (f x, s2))))\n" ++
        "instance Monad m => Monad (StateT s m) where\n" ++
        "  StateT g >>= k = StateT (\\s -> g s >>= (\\(a, s1) -> runStateT (k a) s1))\n" ++
        "instance Monad m => MonadState s (StateT s m) where\n" ++
        "  get = StateT (\\s -> return (s, s))\n" ++
        "  put s = StateT (\\_ -> return ((), s))\n";
      mainMod =
        "-- mlf:syntax mlf-haskell-v1\n" ++
        "module Main where\n" ++
        "import BaseM\n" ++
        "instance MonadState s m => MonadState s (ReaderT r m) where\n" ++
        "  get = lift get\n" ++
        "  put s = lift (put s)\n" ++
        "mapReaderT :: forall m n r a b. (m a -> n b) -> ReaderT r m a -> ReaderT r n b\n" ++
        "mapReaderT f (ReaderT g) = ReaderT (\\r -> f (g r))\n" ++
        "ask :: forall m r. Monad m => ReaderT r m r\n" ++
        "ask = ReaderT (\\r -> return r)\n" ++
        "prog :: ReaderT Int (StateT Int Identity) Int\n" ++
        "prog = do\n" ++
        "  r <- ask\n" ++
        "  s <- get\n" ++
        "  put (s + r)\n" ++
        "  s2 <- state (\\cur -> (cur * 2, cur + 1))\n" ++
        "  return (s2 + r)\n" ++
        "main = case runIdentity (runStateT (runReaderT prog 10) 5) of\n" ++
        "  (res, st) -> res + st\n"
    };
    crossMod <- C.compileModulesWithPrelude ImplicitPrelude (M.singleton "BaseM" ("BaseM.emlf", baseMod)) "Main.emlf" mainMod;
    compiled <- recursiveRight "cross-module higher-kinded inference compiles and checks"
      (case crossMod of {
        Left err -> Left (C.diagnostic err);
        Right res -> Right res
      });
    check "cross-module higher-kinded transformer program has Int type"
      (XT.alphaEq (C.inferredType compiled) recursiveInt);
    evaluated <- recursiveRight "cross-module higher-kinded transformer program evaluates to 56"
      (case Runtime.prepare False (C.compiledTerm compiled) of {
        Left err -> Left err;
        Right (env, _) ->
          case Runtime.evaluate env (Runtime.REnv M.empty) (X.erase (C.compiledTerm compiled)) of {
            Left err -> Left err;
            Right (Runtime.RInteger n) -> if n == 56 then Right () else Left ("expected 56, got " ++ showInt n);
            Right _ -> Left "unexpected non-integer evaluation result"
          }
      });
    seq evaluated (ioReturn ())
  };
  frontendMethodInterfaceChecks :: IO ();
  frontendMethodInterfaceChecks = do {
    let {
      stackTy = SCon "MLFCallStack" [];
      ty = SQualified [SPredicate "EqC" [SCon "Int" []], SPredicate stackPredicateName []] stackTy;
      translated = SArrow (SCon "Dict_EqC" [SCon "Int" []]) (SArrow Classes.callStackEvidenceType stackTy);
      checkGivens lower =
        case Fresh.runFresh []
          (lower (Dependency.NamedScopes M.empty) Data.emptyDataEnv M.empty (Classes.NamedEvidence []) M.empty
            (SSourceDefinition (SVar "$MLF.Stack.callStack")) ty translated) of {
          Right (SChecked checked (SLam ordinary Nothing (SLam stack Nothing (SCase (SVar used)
              [SAlternative (SConstructorPattern wrapper _) (SVar _)])))) ->
            SourceEquality.eqSType checked translated && not (eqString ordinary stack) &&
            eqString stack used && eqString wrapper "MLFStackEvidence";
          _ -> False
        };
      parseQuantified = XP.parseAll XP.quantifiedField "<quantified field>";
      result = Quantified "b" Star (Function (Parameter "b") (Parameter "b"));
      field = Quantified "a" Star (Quantified "f" (KArrow Star Star)
        (Function (Application (Parameter "f") (Parameter "a")) result))
    };
    check "both signed-body interfaces bind ordinary and managed dictionaries in signature order"
      (checkGivens Classes.lowerSignedBodyIn &&
       checkGivens (Classes.lowerSignedBodyInWithTypeScope (M.singleton "outer" Star)) &&
       (case Classes.lowerSignedBodyIn (Dependency.NamedScopes M.empty) Data.emptyDataEnv M.empty
          (Classes.NamedEvidence []) M.empty (SVar "x") (panic "lazy ty") (SCon "Int" []) of {
          Fresh.Fresh _ -> True
        }) &&
       (case Classes.lowerSignedBodyInWithTypeScope M.empty (Dependency.NamedScopes M.empty) Data.emptyDataEnv M.empty
          (Classes.NamedEvidence []) M.empty (SVar "x") (panic "lazy ty") (SCon "Int" []) of {
          Fresh.Fresh _ -> True
        }));
    check "quantifiedField requires its own leading forall and scopes all following arrows"
      ((case parseQuantified "forall a (f : * -> *). f a -> forall b. b -> b" of {
          Right parsed -> SourceEquality.eqField parsed field;
          Left _ -> False
        }) &&
       isLeft (parseQuantified "Int") && isLeft (parseQuantified "a -> b") &&
       isLeft (parseQuantified "(forall a. a -> a)"))
  };
  frontendMethodDependencyChecks :: IO ();
  frontendMethodDependencyChecks = do {
    let {
      k = STVar "k";
      v = STVar "v";
      z = STVar "z";
      result = SArrow k (SCon "Int" []);
      stack = SPredicate stackPredicateName [];
      mark = SPredicate "MarkFD" [v];
      markDecl = SClassDecl "MarkFD" [("v", Star)] [] [("markFD", SArrow v (SCon "Int" []))];
      store ty = SClassDecl "StoreFD" [("k", Star), ("v", Star)] []
        [("inspectFD", ty),
         ("keepFD", SQualified [stack] (SForall Flexible "z" SBottom (SQualified [stack] (SArrow k (SArrow z z)))))];
      rows = [("StoreFD", [([0], [1])])];
      deps = M.fromList compareString rows;
      classes = [markDecl, store (SQualified [mark, stack] result)];
      sourceWith table cs = Classes.canonicalSourceHeadersWithFunDeps table Set.empty [] [] [] cs;
      checkedWith table cs = Classes.lowerCheckedClasses table M.empty M.empty [] (SClassProgram [] cs [] (SConstructor "()"));
      fails needle res = case res of { Left err -> Runner.contains needle err; Right _ -> False };
      rejectBoth table cs =
        fails "ambiguous class method" (sourceWith table cs) &&
        fails "ambiguous class method" (checkedWith table cs);
      localTy preds = SForall Flexible "v" SBottom (SQualified preds result);
      useFD = SClassDecl "UseFD" [("k", Star)] []
        [("useFD", localTy [mark, SPredicate "StoreFD" [k, v]])];
      byContext = append classes [useFD];
      -- The owner first determines v, then the method context determines z.
      chained = store (SForall Flexible "z" SBottom
        (SQualified [SPredicate "MarkFD" [z], SPredicate "StoreFD" [v, z]] result));
      short = store (SQualified [SPredicate "StoreFD" [k]] result);
      budget n = [markDecl, store (SQualified (replicate n mark) result)];
      limit = "class method constraint count exceeds limit of 32";
      callback _ _ _ = Left "method callback";
      bad n = [markDecl, store (SQualified (replicate n mark) (SArrow k (SCon "Int" [k])))];
      header n = Kinding.inferHeaderKindsWith callback [] [] [] (bad n)
    };
    check "method ambiguity closes over owners and method-local dependencies without capturing shadowed variables"
      (isRight (sourceWith deps byContext) && isRight (checkedWith deps byContext) &&
       isRight (sourceWith deps [markDecl, chained]) && isRight (checkedWith deps [markDecl, chained]) &&
       rejectBoth M.empty classes &&
       rejectBoth deps [markDecl, store (localTy [mark])] &&
       rejectBoth deps [markDecl, store (SForall Flexible "k" SBottom (SQualified [mark] result))]);
    check "method budgets precede the kind-error callback and retain the exact 32-predicate boundary"
      (isRight (sourceWith deps (budget 32)) && isRight (checkedWith deps (budget 32)) &&
       fails limit (sourceWith deps (budget 33)) && fails limit (checkedWith deps (budget 33)) &&
       fails "method callback" (header 32) && fails limit (header 33));
    check "only a determined owner lets the original method kind error take precedence"
      (fails "ambiguous class method" (sourceWith M.empty (bad 1)) &&
       fails "invalid type constructor arity" (sourceWith deps (bad 1)) &&
       fails "class argument arity mismatch" (sourceWith deps [short]));
    headers <- recursiveRight "source method with a dependency-determined parameter" (sourceWith deps classes);
    lowered <- recursiveRight "checked method with a dependency-determined parameter" (checkedWith deps (snd headers));
    case fst lowered of {
      SProgram layouts _ -> do {
        let {
          meta = Modules.FrontendMetadata [] [] [] [] [] [] rows;
          payload = DC.Declarations [] classes [] layouts meta;
          ordered d = case d of {
            DataDeclK "Dict_StoreFD" _ [ConstructorDecl _
              [Function (Applied "Dict_MarkFD" [Parameter "v"])
                (Function (Applied "MLFStackEvidence" []) (Function (Parameter "k") (Applied "Int" []))),
               Function (Applied "MLFStackEvidence" []) (Quantified "z" Star
                (Function (Applied "MLFStackEvidence" []) (Function (Parameter "k") (Function (Parameter "z") (Parameter "z")))))]] -> True;
            _ -> False
          }
        };
        budget0 <- recursiveRight "DC v2 method budget" (ArtifactTypes.start BinaryCodec.defaultLimits 1048576);
        enc <- DC.encode budget0 payload;
        encoded <- recursiveRight "DC v2 encode constrained methods" enc;
        dec <- DC.decode budget0 (fst encoded);
        decoded <- recursiveRight "DC v2 decode constrained methods" dec;
        case fst decoded of {
          DC.Declarations [] cs [] ds frontend -> do {
            let {
              iface = Artifact.CrateInterface "test:method-fd:1" [] ["M"] [("M", [])] [("M", [])]
                [] cs [] ds [] "" (Artifact.fragmentFingerprint []) [] frontend
            };
            loaded <- recursiveRight "MLFCI-7 constrained methods" (Artifact.decodeInterface (Artifact.encodeInterface iface));
            check "DC v2 and MLFCI-7 preserve dependencies, method predicates and ordered evidence fields"
              (eqList frontendEqualClass classes cs && any ordered ds &&
               eqList frontendEqualClass classes (Artifact.crateClasses loaded) &&
               eqString (Artifact.encodeClassFunDeps rows)
                 (Artifact.encodeClassFunDeps (Modules.frontendClassFunDeps (Artifact.crateFrontend loaded))) &&
               isRight (Artifact.validateLayouts [loaded]) &&
               isRight (Classes.canonicalSourceHeadersWithFunDeps (Artifact.interfaceDependencies [loaded])
                 (Set.fromList compareString ["MarkFD", "StoreFD"]) [] (Artifact.crateClasses loaded) [] [useFD]))
          };
          _ -> check "unexpected DC method payload" False
        }
      };
      _ -> check "unexpected method dictionary program" False
    }
  };
  frontendConstrainedMethodChecks :: IO ();
  frontendConstrainedMethodChecks = do {
    frontendMethodInterfaceChecks;
    frontendMethodDependencyChecks;
    let {
      starToStar = KArrow Star Star;
      transKind = KArrow starToStar starToStar;
      eqDecl = SClassDecl "EqC" [("a", Star)] [] [("eqOp", SArrow (STVar "a") (SArrow (STVar "a") (SCon "Bool" [])))];
      showDecl = SClassDecl "ShowC" [("a", Star)] [] [("showOp", SArrow (STVar "a") (SCon "Int" []))];
      monadDecl =
        SClassDecl "MonadC" [("m", starToStar)] []
          [ ("pureC", SForall Flexible "a" SBottom (SArrow (STVar "a") (STypeApp (STVar "m") (STVar "a"))))
          , ("bindC", SForall Flexible "a" SBottom (SForall Flexible "b" SBottom (SArrow (STypeApp (STVar "m") (STVar "a")) (SArrow (SArrow (STVar "a") (STypeApp (STVar "m") (STVar "b"))) (STypeApp (STVar "m") (STVar "b"))))))
          ];
      monadTransRaw =
        SClassDecl "MonadTransC" [("t", Star)] []
          [("liftC", SQualified [SPredicate "MonadC" [STVar "m"]] (SArrow (STypeApp (STVar "m") (STVar "a")) (STypeApp (STypeApp (STVar "t") (STVar "m")) (STVar "a"))))];
      monadTransChecked =
        SClassDecl "MonadTransC" [("t", transKind)] []
          [("liftC", SForall Flexible "m" (SBottomKind starToStar) (SForall Flexible "a" SBottom (SQualified [SPredicate "MonadC" [STVar "m"]] (SArrow (STypeApp (STVar "m") (STVar "a")) (STypeApp (STypeApp (STVar "t") (STVar "m")) (STVar "a"))))))];
      monadTransTampered =
        SClassDecl "MonadTransC" [("t", transKind)] []
          [("liftC", SForall Flexible "m" SBottom (SForall Flexible "a" SBottom (SQualified [SPredicate "MonadC" [STVar "m"]] (SArrow (STypeApp (STVar "m") (STVar "a")) (STypeApp (STypeApp (STVar "t") (STVar "m")) (STVar "a"))))))];
      rejectsWith needle res =
        case res of {
          Left msg -> Runner.contains needle msg;
          Right _ -> False
        };
      eqPred x = SQualified [SPredicate "EqC" [x]];
      showPred x = SQualified [SPredicate "ShowC" [x]];
      buildDeepArrows n =
        let {
          go i acc = if i <= 0 then acc else go (i - 1) (SArrow acc (STVar "a"))
        } in go n (STVar "a")
    };
    check "canonicalSourceHeaders infers higher-kinded constrained MonadTransC alongside MonadC"
      (case Classes.canonicalSourceHeaders Set.empty [] [] [] [monadTransRaw, monadDecl] of {
        Right ([], [SClassDecl "MonadTransC" [("t", kt)] [] [("liftC", SQualified [SPredicate "MonadC" [STVar "m"]] _)], SClassDecl "MonadC" [("m", km)] [] _]) ->
          Kind.eqKind kt transKind && Kind.eqKind km starToStar;
        _ -> False
      });
    check "Classes.fieldIn lowers ordinary constrained method to polymorphic Dict arrow while Classes.field rejects unknown class"
      (let {
        infos = M.singleton "MonadC" (Classes.Info monadDecl "Dict_MonadC" "Make_MonadC" [] []);
        mty = SForall Flexible "m" (SBottomKind starToStar) (SForall Flexible "a" SBottom (SQualified [SPredicate "MonadC" [STVar "m"]] (SArrow (STypeApp (STVar "m") (STVar "a")) (STypeApp (STypeApp (STVar "t") (STVar "m")) (STVar "a")))))
      } in case (Classes.fieldIn infos mty, Classes.field mty) of {
        (Right (Quantified "m" km (Quantified "a" Star (Function (Applied "Dict_MonadC" [Parameter "m"]) (Function (Application (Parameter "m") (Parameter "a")) (Application (Application (Parameter "t") (Parameter "m")) (Parameter "a")))))), Left msg) ->
          Kind.eqKind km starToStar && Runner.contains "unknown class" msg;
        _ -> False
      });
    check "lowerSeparateClasses builds Dict_MonadTransC layout and keeps recorded method forall rigid against tampering"
      (let {
        okSep =
          case Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [monadDecl, monadTransChecked] [] (SConstructor "()")) of {
            Right (SProgram ds _, _) ->
              any
                (\d -> case d of {
                  DataDeclK "Dict_MonadTransC" [("t", kt)] [ConstructorDecl "Make_MonadTransC" [Quantified "m" km (Quantified "a" Star (Function (Applied "Dict_MonadC" [Parameter "m"]) _))]] ->
                    Kind.eqKind kt transKind && Kind.eqKind km starToStar;
                  _ -> False
                })
                ds;
            _ -> False
          };
        rejectsTampered =
          rejectsWith "kind mismatch"
            (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [monadDecl, monadTransTampered] [] (SConstructor "()")));
        predRigidRaw =
          SClassDecl "PredRigid" [("a", Star)] []
            [("op", SForall Flexible "m" SBottom (SQualified [SPredicate "MonadC" [STVar "m"]] (SArrow (STVar "a") (SArrow (STypeApp (STVar "f") (STVar "m")) (STVar "a")))))];
        predRigidFixed =
          SClassDecl "PredRigid" [("a", Star)] []
            [("op", SForall Flexible "m" (SBottomKind starToStar) (SQualified [SPredicate "MonadC" [STVar "m"]] (SArrow (STVar "a") (SArrow (STypeApp (STVar "f") (STVar "m")) (STVar "a")))))];
        rejectsPredRigidSeparate =
          rejectsWith "class parameter kind mismatch"
            (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [monadDecl, predRigidRaw] [] (SConstructor "()")));
        acceptsPredRigidFixed =
          case Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [monadDecl, predRigidFixed] [] (SConstructor "()")) of {
            Right (SProgram ds _, _) ->
              any
                (\d -> case d of {
                  DataDeclK "Dict_PredRigid" [("a", Star)] [ConstructorDecl "Make_PredRigid" [Quantified "m" km (Quantified "f" kf (Function (Applied "Dict_MonadC" [Parameter "m"]) _))]] ->
                    Kind.eqKind kf (KArrow starToStar Star) && Kind.eqKind km starToStar;
                  _ -> False
                })
                ds;
            _ -> False
          };
        acceptsPredRigidSource =
          case Classes.canonicalSourceHeaders Set.empty [] [] [] [monadDecl, predRigidRaw] of {
            Right ([], [_, SClassDecl "PredRigid" [("a", Star)] [] [("op", SForall Flexible "m" (SBottomKind km) _)]]) ->
              Kind.eqKind km starToStar;
            _ -> False
          };
        stackTransChecked =
          SClassDecl "StackTransC" [("t", transKind)] []
            [("stackLiftC", SForall Flexible "m" (SBottomKind starToStar) (SForall Flexible "a" SBottom (SQualified [SPredicate "MLFHasCallStack" [], SPredicate "MonadC" [STVar "m"]] (SArrow (STypeApp (STVar "m") (STVar "a")) (STypeApp (STypeApp (STVar "t") (STVar "m")) (STVar "a"))))))];
        okV2AndMetadataParity =
          case Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [monadDecl, monadTransChecked, stackTransChecked] [] (SConstructor "()")) of {
            Right (SProgram ds _, _) ->
              let {
                checkDecl dictDecl =
                  let { printed = Data.prettyDeclaration dictDecl }
                   in (case Storage.v2MeasureDeclaration 100000 100000 dictDecl of {
                        Right bounds ->
                          case Storage.v2RenderDeclarationText bounds dictDecl of {
                            Right (v2Text, _) -> eqString printed v2Text;
                            Left _ -> False
                          };
                        Left _ -> False
                      }) && (case P.parseMetadataModule "<m1b dict pool>" ("module CrateDataPool where {\n" ++ (printed ++ "\n}")) of {
                        Right parsed ->
                          case Modules.sourceDatatypes parsed of {
                            [reloaded] -> eqString printed (Data.prettyDeclaration reloaded);
                            _ -> False
                          };
                        Left _ -> False
                      });
                iface =
                  Artifact.CrateInterface "test:m1b-v2:1" [] ["M"]
                    [("M", [])] [("M", [])] [] [monadDecl, monadTransChecked, stackTransChecked] [] ds
                    [] "" "checked" [] Modules.emptyFrontendMetadata;
                okEnvelope =
                  case Artifact.envelopeSemanticFingerprint Artifact.crateEnvelopeLimits Artifact.envelopeEmptyRenderBudget iface of {
                    Right (_, digest) -> eqString digest (Artifact.semanticFingerprint iface);
                    Left _ -> False
                  }
              } in length ds == 3 && all checkDecl ds && okEnvelope;
            _ -> False
          }
      } in okSep && rejectsTampered && rejectsPredRigidSeparate && acceptsPredRigidFixed && acceptsPredRigidSource && okV2AndMetadataParity);
    check "constrained method ambiguity, prenex boundaries, nested-body first-diagnostic, and bound diagnostics hold on both source and separate entrypoints"
      (let {
        ambigLocal = SClassDecl "CAmb1" [("a", Star)] [] [("bad", eqPred (STVar "b") (SArrow (STVar "a") (STVar "a")))];
        ambigClassParam = SClassDecl "CAmb2" [("a", Star)] [] [("bad", eqPred (STVar "a") (SArrow (SCon "Int" []) (SCon "Int" [])))];
        ambigShadowClassParam = SClassDecl "CAmb3" [("a", Star)] [] [("bad", SForall Flexible "a" SBottom (eqPred (STVar "a") (SArrow (STVar "a") (STVar "a"))))];
        ambigMulti = SClassDecl "CAmb4" [("a", Star)] [] [("bad", SQualified [SPredicate "EqC" [STVar "b"], SPredicate "ShowC" [STVar "b"]] (SArrow (STVar "a") (STVar "a")))];
        nonPrenexInterleaved = SClassDecl "CNp1" [("t", transKind)] [] [("bad", SForall Flexible "m" (SBottomKind starToStar) (SQualified [SPredicate "MonadC" [STVar "m"]] (SForall Flexible "a" SBottom (SQualified [SPredicate "EqC" [STVar "a"]] (SArrow (STypeApp (STVar "m") (STVar "a")) (STypeApp (STypeApp (STVar "t") (STVar "m")) (STVar "a")))))))];
        nonPrenexForallAfterQual = SClassDecl "CNp2" [("t", transKind)] [] [("bad", SForall Flexible "m" (SBottomKind starToStar) (SQualified [SPredicate "MonadC" [STVar "m"]] (SForall Flexible "a" SBottom (SArrow (STypeApp (STVar "m") (STVar "a")) (STypeApp (STypeApp (STVar "t") (STVar "m")) (STVar "a"))))))];
        nonPrenexChained = SClassDecl "CNp3" [("a", Star)] [] [("bad", eqPred (STVar "a") (showPred (STVar "a") (SArrow (STVar "a") (STVar "a"))))];
        nonPrenexSplitManaged = SClassDecl "CNp4" [("a", Star)] [] [("bad", SQualified [SPredicate "MLFHasCallStack" []] (eqPred (STVar "a") (SArrow (STVar "a") (STVar "a"))))];
        nonPrenexOrdThenManaged = SClassDecl "CNp5" [("a", Star)] [] [("bad", eqPred (STVar "a") (SQualified [SPredicate "MLFHasCallStack" []] (SArrow (STVar "a") (STVar "a"))))];
        nestedOrd = SClassDecl "CNest1" [("a", Star)] [] [("bad", SArrow (STVar "a") (eqPred (STVar "a") (STVar "a")))];
        dualOrdArity = SClassDecl "CNest2" [("a", Star)] [] [("bad", eqPred (STVar "a") (SArrow (SCon "Int" [STVar "a"]) (eqPred (STVar "a") (STVar "a"))))];
        boundOnly = SClassDecl "CBndOrd" [("a", Star)] [] [("bad", SForall Flexible "b" (eqPred (STVar "a") (STVar "a")) (SArrow (STVar "b") (STVar "a")))];
        badStackArgs = SClassDecl "CBadStk" [("a", Star)] [] [("bad", SQualified [SPredicate "MLFHasCallStack" [STVar "a"]] (SArrow (STVar "a") (STVar "a")))];
        unknownCls = SClassDecl "CUnk" [("a", Star)] [] [("bad", SQualified [SPredicate "NoSuchClass" [STVar "a"]] (SArrow (STVar "a") (STVar "a")))];
        badPredKind = SClassDecl "CBadK" [("a", Star)] [] [("bad", SQualified [SPredicate "MonadC" [SCon "Int" []]] (SArrow (STVar "a") (STVar "a")))];
        bothReject needle extra cls =
          rejectsWith needle (Classes.canonicalSourceHeaders Set.empty [] [] [] (append extra [cls])) &&
          rejectsWith needle (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] (append extra [cls]) [] (SConstructor "()")))
      } in
        bothReject "ambiguous class method" [eqDecl] ambigLocal &&
        bothReject "ambiguous class method" [eqDecl] ambigClassParam &&
        bothReject "ambiguous class method" [eqDecl] ambigShadowClassParam &&
        bothReject "ambiguous class method" [eqDecl, showDecl] ambigMulti &&
        bothReject "class constraints must occur at the outside of a type scheme" [eqDecl, monadDecl] nonPrenexInterleaved &&
        bothReject "class constraints must occur at the outside of a type scheme" [monadDecl] nonPrenexForallAfterQual &&
        bothReject "class constraints must occur at the outside of a type scheme" [eqDecl, showDecl] nonPrenexChained &&
        bothReject "class constraints must occur at the outside of a type scheme" [eqDecl] nonPrenexSplitManaged &&
        bothReject "class constraints must occur at the outside of a type scheme" [eqDecl] nonPrenexOrdThenManaged &&
        bothReject "method constraints must occur outside the method body type" [eqDecl] nestedOrd &&
        bothReject "method constraints must occur outside the method body type" [eqDecl] dualOrdArity &&
        bothReject "class constraints must be translated before kind checking" [eqDecl] boundOnly &&
        bothReject "HasCallStack takes no type arguments" [] badStackArgs &&
        bothReject "unknown class: NoSuchClass" [] unknownCls &&
        bothReject "class parameter kind mismatch" [monadDecl] badPredKind);
    let {
      countFieldArrows fld =
        let {
          go n work =
            case work of {
              [] -> n;
              cur : rest ->
                case cur of {
                  Function a b -> let { n1 = n + 1 } in seq n1 (go n1 (a : b : rest));
                  Quantified _ _ b -> go n (b : rest);
                  _ -> go n rest
                }
            }
        } in go 0 [fld];
      countLams expr =
        let {
          go n cur =
            case cur of {
              SLam _ _ b -> let { n1 = n + 1 } in seq n1 (go n1 b);
              _ -> n
            }
        } in go 0 expr;
      infosEq = M.singleton "EqC" (Classes.Info eqDecl "Dict_EqC" "Make_EqC" [] []);
      deep20k = eqPred (STVar "a") (buildDeepArrows 20000);
      collidingData = DataDecl "Dict_MonadC" [] [ConstructorDecl "Dict_MonadC" []];
      wideCls =
        SClassDecl "CWide" [("a", Star)] []
          [("op", SQualified (replicate 32 (SPredicate "EqC" [STVar "a"])) (SArrow (STVar "a") (STVar "a")))];
      wideCls33 =
        SClassDecl "CWide33" [("a", Star)] []
          [("op", SQualified (replicate 33 (SPredicate "EqC" [STVar "a"])) (SArrow (STVar "a") (STVar "a")))];
      eqIntInst =
        SInstanceDecl [] [] "EqC" [SCon "Int" []]
          [("eqOp", SLam "x" Nothing (SLam "y" Nothing (SBoolLit True)))];
      wideIntInst =
        SInstanceDecl [] [] "CWide" [SCon "Int" []]
          [("op", SLam "x" Nothing (SVar "x"))];
      runMethod lowered expectedType checkTerm matches =
        case Core.finishCompilationWith Constraint.generateProgram lowered of {
          Left _ -> False;
          Right comp ->
            let { term = Core.compiledTerm comp } in
              XT.alphaEq (Core.inferredType comp) expectedType &&
              isRight (Check.checkClosed term) && checkTerm term &&
              (case Runtime.prepare False term of {
                Left _ -> False;
                Right (env, _) ->
                  case Runtime.evaluate env (Runtime.REnv M.empty) (X.erase term) of {
                    Right value -> matches value;
                    Left _ -> False
                  }
              })
        };
      returnsInt lowered want =
        runMethod lowered recursiveInt (\_ -> True)
          (\value -> case value of { Runtime.RInteger n -> n == want; _ -> False });
      checkFullLowerAndConstraint clsName insts decls callExpr expectedInt =
        case Classes.lowerSeparateClasses M.empty (map (\i -> "inst_" ++ showInt i) (range 0 (length insts - 1))) (SClassProgram [] decls insts callExpr) of {
          Right lowered@(SProgram ds body, _) ->
            let {
              okDict =
                any
                  (\d -> case d of {
                    DataDeclK dn _ [ConstructorDecl _ [fld]] ->
                      eqString dn ("Dict_" ++ clsName) && countFieldArrows fld == 33;
                    _ -> False
                  })
                  ds;
              okInst =
                if null insts
                  then True
                  else case body of {
                    SLetRec defs _ ->
                      any
                        (\(_, _, rhs) -> case rhs of {
                          SChecked _ (SApp (SConstructor ctor) (SChecked _ lamBody)) ->
                            eqString ctor ("Make_" ++ clsName) && countLams lamBody == 33;
                          _ -> False
                        })
                        defs;
                    _ -> False
                  };
              okExec =
                case expectedInt of {
                  Nothing -> isRight (Constraint.generateProgram (SProgram ds body));
                  Just want -> returnsInt lowered want
                }
            } in okDict && okInst && okExec;
          _ -> False
        };
      okWideSource =
        case Classes.canonicalSourceHeaders Set.empty [] [] [] [eqDecl, wideCls] of {
          Right ([], [_, SClassDecl "CWide" [("a", Star)] [] [("op", SQualified ps _)]]) -> length ps == 32;
          _ -> False
        };
      deepStackPrefix n =
        let {
          go i acc = if i <= 0 then acc else go (i - 1) (SQualified [SPredicate "MLFHasCallStack" []] acc)
        } in go n (SArrow (STVar "a") (STVar "a"));
      deepStackCls = SClassDecl "CDeepS" [("a", Star)] [] [("op", deepStackPrefix 32)];
      deepStackCls33 = SClassDecl "CDeepS33" [("a", Star)] [] [("op", deepStackPrefix 33)];
      deepStackInst = SInstanceDecl [] [] "CDeepS" [SCon "Int" []] [("op", SLam "x" Nothing (SVar "x"))];
      buildQuantField n =
        let {
          go i acc = if i <= 0 then acc else go (i - 1) (Quantified "b" Star acc)
        } in go n (Parameter "a");
      q20k = buildQuantField 20000;
      buildWideConstrainedClass n =
        let {
          go i acc = if i <= 0 then acc else go (i - 1) (SArrow (STVar ("v" ++ showInt i)) acc)
        } in SClassDecl "WideImpC" [("a", Star)] [] [("op", SQualified [SPredicate "EqC" [STVar "a"]] (go n (STVar "a")))];
      stackPred = SPredicate "MLFHasCallStack" [];
      managed = SQualified [stackPred];
      ciBody = SArrow (STVar "a") (SArrow (STVar "b") (STVar "b"));
      ciType result = managed (SForall Flexible "b" SBottom result);
      ciInst = SInstanceDecl [] [] "CI" [SCon "Int" []] [("op", SLam "x" Nothing (SLam "y" Nothing (SVar "y")))];
      rank2PredCls =
        SClassDecl "Rank2Pred" [("a", Star)] []
          [("opPred", SQualified [SPredicate "EqC" [SArrow (STVar "a") (SForall Flexible "b" SBottom (SArrow (STVar "b") (STVar "b")))]]
            (SArrow (STVar "a") (STVar "a")))];
      rank2BodyCls =
        SClassDecl "Rank2Body" [("a", Star)] []
          [("opBody", SQualified [SPredicate "EqC" [STVar "a"]]
            (SArrow (STVar "a") (SForall Flexible "b" SBottom (SArrow (STVar "b") (STVar "b")))))];
      roundTripsDecl dictDecl =
        let { printed = Data.prettyDeclaration dictDecl }
         in (case Storage.v2MeasureDeclaration 100000 100000 dictDecl of {
              Right bounds ->
                case Storage.v2RenderDeclarationText bounds dictDecl of {
                  Right (v2Text, _) -> eqString printed v2Text;
                  Left _ -> False
                };
              Left _ -> False
            }) &&
            (case P.parseMetadataModule "<m1b dict pool>" ("module CrateDataPool where {\n" ++ (printed ++ "\n}")) of {
              Right parsed ->
                case Modules.sourceDatatypes parsed of {
                  [reloaded] -> eqString printed (Data.prettyDeclaration reloaded);
                  _ -> False
                };
              Left _ -> False
            }) &&
            (case XP.parseTerm "<m1b xmlf dict>" (printed ++ "\ntrue") of {
              Right (XWithData [reloaded] _) -> eqString printed (Data.prettyDeclaration reloaded);
              _ -> False
            })
    };
    check "iterative methodEvidenceTypeIn, fieldType, and Data.fieldKindUsing stay stack-safe at 20000 depth"
      (case Classes.fieldIn infosEq deep20k of {
        Right fld ->
          let {
            dDict = DataDecl "Dict_EqC" ["a"] [ConstructorDecl "Make_EqC" []];
            dDeep = DataDecl "Deep20k" ["a"] [ConstructorDecl "Make_Deep20k" [fld]]
          } in case Data.validateDeclarations [dDict, dDeep] of {
            Right _ -> countFieldArrows fld == 20001;
            Left _ -> False
          };
        Left _ -> False
      });
    check "Data.fieldKindUsing stays 2 MiB stack-safe on 20000 nested Quantified fields and restores scope after Function left branch"
      (isRight (Data.validateDeclarations [DataDecl "Quant20k" ["a"] [ConstructorDecl "MkQ" [q20k]]]) &&
       isRight (Data.validateDeclarations [DataDecl "QuantLeftOk" ["a"] [ConstructorDecl "MkQL" [Function q20k (Parameter "a")]]]) &&
       rejectsWith "unbound data type parameter: b"
         (Data.validateDeclarations [DataDecl "QuantLeftLeak" ["a"] [ConstructorDecl "MkQBad" [Function q20k (Parameter "b")]]]) &&
       isRight (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [eqDecl, buildWideConstrainedClass 1000] [] (SConstructor "()"))));
    check "quantified fields restore a shadowed higher kind before Function and Applied siblings"
      (let {
        b = Parameter "b";
        inner = Quantified "b" Star b;
        applied = Application b (Applied "Int" []);
        shadow = Quantified "b" starToStar (Function inner applied);
        pair = DataDecl "FieldPair" ["x", "y"] [ConstructorDecl "MkFieldPair" []];
        siblings = Applied "FieldPair" [Quantified "b" starToStar inner, applied];
        scoped = DataDeclK "Scoped" [("b", starToStar)] [ConstructorDecl "MkScoped" [shadow, siblings]];
        missing = DataDecl "Missing" [] [ConstructorDecl "MkMissing" [Applied "FieldPair" [inner, b]]]
      } in isRight (Data.validateDeclarations [pair, scoped]) &&
           rejectsWith "unbound data type parameter: b" (Data.validateDeclarations [pair, missing]));
    check "canonicalSourceHeaders tolerates user datatype colliding with temporary Dict_ name"
      (case Classes.canonicalSourceHeaders Set.empty [] [] [collidingData] [monadTransRaw, monadDecl] of {
        Right ([DataDecl "Dict_MonadC" [] _], [SClassDecl "MonadTransC" [("t", kt)] [] _, _]) -> Kind.eqKind kt transKind;
        _ -> False
      });
    let {
      segmentsMatch ty sizes =
        case Classes.methodEvidenceTypeIn infosEq ty of {
          Left _ -> False;
          Right translated ->
            case Classes.methodEvidenceSegments ty translated of {
              Right segments -> eqList eqInt (map (\(Classes.MethodEvidenceSegment ps _) -> length ps) segments) sizes;
              Left _ -> False
            }
        };
      checkCI ty =
        let {
          decl = SClassDecl "CI" [("a", Star)] [] [("op", ty)];
          call = SApp (SApp (SVar "op") (SIntLit 1)) (SBoolLit True)
        } in case Classes.lowerSeparateClasses M.empty ["inst_ci"] (SClassProgram [] [decl] [ciInst] call) of {
          Right lowered@(SProgram ds _, _) ->
            all roundTripsDecl ds &&
            runMethod lowered recursiveBool (\term -> isRight (Independent.checkClosed term))
              (\value -> case value of { Runtime.RBoolean True -> True; _ -> False });
          _ -> False
        };
      interleaved = ciType (managed ciBody);
      trailing = ciType ciBody
    };
    check "interleaved HasCallStack method (CI) checks both evidence segments and evaluates to True"
      (segmentsMatch interleaved [1, 1] && checkCI interleaved);
    check "trailing forall after HasCallStack checks a polymorphic body without another evidence lambda"
      (segmentsMatch trailing [1, 0] && checkCI trailing);
    let {
      outside = "class constraints must occur at the outside of a type scheme";
      limit = "class method constraint count exceeds limit of 32";
      bothFail expected ty =
        case (Kinding.validateMethodConstraints ty, Classes.methodEvidenceTypeIn infosEq ty) of {
          (Left a, Left b) -> eqString a expected && eqString b expected;
          _ -> False
        };
      bothAccept ty sizes = isRight (Kinding.validateMethodConstraints ty) && segmentsMatch ty sizes;
      mixed n = SQualified (stackPred : replicate n (SPredicate "EqC" [STVar "a"])) ciBody;
      split n = SQualified (replicate n stackPred) (SQualified [] (SForall Flexible "b" SBottom (managed ciBody)));
      emptyGroups = foldlStrict (\rest _ -> SQualified [] (SForall Flexible "b" SBottom rest)) ciBody (range 1 20000);
      -- Use every binder so graph pruning cannot turn this into one run of evidence arrows.
      names = map (\i -> "b" ++ showInt i) (range 1 31);
      args = foldr (\n rest -> SArrow (STVar n) rest) (STVar "a") names;
      many = managed (foldr (\n rest -> SForall Flexible n SBottom (managed rest)) (SArrow (STVar "a") args) names);
      manyDecl = SClassDecl "Many" [("a", Star)] [] [("op", many)];
      manyBody = SLam "x" Nothing (foldr (\n rest -> SLam n Nothing rest) (SVar "x") names);
      manyInst = SInstanceDecl [] [] "Many" [SCon "Int" []] [("op", manyBody)];
      manyCall = foldlStrict (\f _ -> SApp f (SIntLit 0)) (SApp (SVar "op") (SIntLit 42)) names
    };
    check "direct method validators count mixed and split 31+1, reject 32+1 and huge lists with the same diagnostic"
      (bothAccept (mixed 31) [32] && bothFail limit (mixed 32) &&
       bothAccept (split 31) [31, 1] && bothFail limit (split 32) &&
       bothFail limit (deepStackPrefix 33) &&
       bothFail limit (SQualified (replicate 33 (SPredicate "EqC" [STVar "a"])) ciBody) &&
       bothFail limit (SQualified (replicate 20000 (SPredicate "EqC" [STVar "a"])) ciBody) &&
       bothFail outside (SQualified [SPredicate "EqC" [STVar "a"], SPredicate "MLFHasCallStack" [STVar "a"]] (SForall Flexible "b" SBottom ciBody)));
    let {
      a = STVar "a";
      plain = SArrow a a;
      eqArg arg = eqPred arg plain;
      methodClasses ty = [eqDecl, SClassDecl "ArgC" [("a", Star)] [] [("op", ty)]];
      sourceHeaders ty = Classes.canonicalSourceHeaders Set.empty [] [] [] (methodClasses ty);
      separate ty = Classes.lowerSeparateClasses M.empty [] (SClassProgram [] (methodClasses ty) [] (SConstructor "()"));
      exactly expected result =
        case result of {
          Left msg -> eqString expected msg;
          Right _ -> False
        };
      allFail expected ty =
        bothFail expected ty && exactly expected (sourceHeaders ty) && exactly expected (separate ty);
      generates ty =
        isRight (sourceHeaders ty) &&
        (case separate ty of {
          Right (program, _) -> isRight (Constraint.generateProgram program);
          _ -> False
        });
      depthLimit = "class method constraint argument depth exceeds limit of 32";
      sizeLimit = "class method constraint argument size exceeds limit of 256";
      nest n wrap = foldlStrict (\t _ -> wrap t) a (range 1 n);
      deep n =
        all (\arg -> allFail depthLimit (eqArg arg))
          [buildDeepArrows n,
           nest n (\t -> SCon "Box" [t]),
           nest n (\t -> STypeApp t a),
           nest n (SForall Flexible "b" SBottom)];
      binary levels = nest (levels - 1) (\t -> SArrow t t);
      manyArgs n = SQualified [SPredicate "EqC" (replicate n a)] plain;
      malformed = SQualified [SPredicate "EqC" [], SPredicate stackPredicateName [a]] plain;
      wide n = SCon "Wide" (replicate n a);
      nested = STypeApp (STVar "f") (STypeApp (STVar "g") a);
      higher = SForall Flexible "f" (SBottomKind starToStar)
        (SForall Flexible "g" (SBottomKind starToStar) (eqPred nested (SArrow nested a)));
      rankTwo = SArrow a (SForall Flexible "b" SBottom (SArrow (STVar "b") (STVar "b")))
    };
    check "zero-instance method selectors reach constraint generation at depth 32 and at higher ranks"
      (generates (eqArg (buildDeepArrows 32)) && generates (eqArg rankTwo) && generates higher);
    check "method predicate budgets count depth from zero and share 256 nodes across argument roots"
      (deep 33 && deep 20000 &&
       isRight (Kinding.validateMethodPredicateArgs [wide 255]) &&
       isRight (Kinding.validateMethodPredicateArgs [binary 8, a]) &&
       isRight (Kinding.validateMethodPredicates [SPredicate "One" [wide 255], SPredicate "Two" [wide 255]]) &&
       allFail sizeLimit (manyArgs 257) && allFail sizeLimit (eqArg (wide 256)) &&
       allFail sizeLimit (eqArg (binary 9)) && allFail sizeLimit (eqArg (wide 20000)) &&
       allFail sizeLimit (manyArgs 20000));
    check "nested bounds and qualified arguments cannot bypass the method budget"
      (allFail depthLimit (eqArg (SForall Flexible "b" (buildDeepArrows 32) a)) &&
       allFail depthLimit (eqArg (nest 33 (SQualified []))) &&
       allFail sizeLimit (eqArg (SQualified [SPredicate "Nested" (replicate 256 a)] a)) &&
       allFail sizeLimit (eqArg (SQualified (replicate 20000 stackPred) a)) &&
       isRight (Kinding.validateMethodPredicateArgs [SQualified [stackPred] a]));
    check "both public and both direct method paths agree on mixed arity and count diagnostics"
      (allFail "HasCallStack takes no type arguments" malformed &&
       allFail limit (mixed 32) && allFail limit (split 32) &&
       allFail limit (SQualified (replicate 20000 (SPredicate "EqC" [a])) plain) &&
       allFail limit (managed many));
    let {
      twoMethods = [SClassDecl "TwoErrC" [("a", Star)] []
        [("op", SArrow a (SQualified [stackPred] a)),
         ("bad", SQualified [SPredicate stackPredicateName [a]] a)]];
      nestedManagedMsg = "managed method constraints must occur outside the method body type";
      deepAppKind n = foldlStrict (\k _ -> KArrow Star k) Star (range 1 n);
      deepAppType n = foldlStrict (\t _ -> STypeApp t (SCon "Int" [])) (STVar "f") (range 1 n);
      deepApp20k = deepAppType 20000;
      deepAppK20k = deepAppKind 20000;
      arrowApp = STypeApp (STypeApp (SCon "->" []) (SCon "Int" [])) (SCon "Bool" []);
      deepAppPlain = SClassProgram [] [SClassDecl "DeepAppPlainC" [("f", deepAppK20k)] [] [("op", deepApp20k)]] [] (SConstructor "()");
      deepAppConstrained = SClassProgram []
        [eqDecl, SClassDecl "DeepAppConC" [("f", deepAppK20k)] [] [("op", SQualified [SPredicate "EqC" [SCon "Int" []]] deepApp20k)]]
        [] (SConstructor "()")
    };
    check "source and rigid paths agree on first diagnostic across multiple invalid methods"
      (exactly nestedManagedMsg (Classes.canonicalSourceHeaders Set.empty [] [] [] twoMethods) &&
       exactly nestedManagedMsg (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] twoMethods [] (SConstructor "()"))));
    check "20000-deep left-nested STypeApp forces head without thunk chain and keeps (->) normalization"
      ((case Classes.fieldType deepApp20k of { Right (Application _ (Applied "Int" [])) -> True; _ -> False }) &&
       (case Fresh.runFresh [] (Classes.instantiateMethod M.empty deepApp20k) of { Right (STypeApp _ (SCon "Int" [])) -> True; _ -> False }) &&
       (case Classes.substitute "missing" (SCon "Int" []) deepApp20k of { STypeApp _ (SCon "Int" []) -> True; _ -> False }) &&
       isRight (Classes.lowerSeparateClasses M.empty [] deepAppPlain) &&
       isRight (Classes.lowerSeparateClasses M.empty [] deepAppConstrained) &&
       (case Classes.fieldType arrowApp of { Right (Function (Applied "Int" []) (Applied "Bool" [])) -> True; _ -> False }) &&
       (case Fresh.runFresh [] (Classes.instantiateMethod M.empty arrowApp) of { Right (SArrow (SCon "Int" []) (SCon "Bool" [])) -> True; _ -> False }) &&
       SourceEquality.eqSType (Classes.substitute "missing" (SCon "Int" []) arrowApp) (SArrow (SCon "Int" []) (SCon "Bool" [])));
    check "empty method groups preserve qualification order without introducing checks or evidence"
      (bothAccept emptyGroups [0] &&
       bothAccept (managed (SQualified [] (managed ciBody))) [2] &&
       bothAccept (SQualified [] (deepStackPrefix 32)) [32] &&
       bothFail outside (SQualified [] (mixed 1)));
    let {
      slot = Modules.buildClassDefaultAnnotation "CI" [("a", Star)] (Set.fromList compareString ["a"]);
      owner = SPredicate "CI" [STVar "a"];
      ciSlot = SForall Flexible "a" SBottom (SForall Flexible "b" SBottom
        (SQualified [owner, stackPred, stackPred] ciBody));
      -- The first c is free twice. Later c, a and b shadow an implicit
      -- variable, a class parameter and an explicit binder respectively.
      outerBound = SCon "F" [STVar "c", STVar "c"];
      shadowResult = SCon "T" [STVar "c", STVar "a", STVar "b"];
      shadowB = SForall Flexible "b" (STVar "b") shadowResult;
      shadowA = SForall Flexible "a" (SArrow (STVar "a") (STVar "c")) shadowB;
      shadowC = SForall Flexible "c" (STVar "b") shadowA;
      shadowed = managed (SForall Flexible "b" outerBound (managed shadowC));
      keepsFirst ps rest =
        let { ty = SQualified ps rest }
         in case Modules.peelMethodScheme ty of {
              ([], actual, body) -> eqList SourceEquality.eqSPredicate actual ps && SourceEquality.eqSType body rest;
              _ -> False
            };
      ordinary = SPredicate "EqC" [STVar "a"]
    };
    check "only the CI default slot moves both stack arguments beside the class dictionary"
      (case slot interleaved of {
        (ann, scope) ->
          SourceEquality.eqSAnnotation ann (SAnnotation [] ciSlot) &&
          eqList eqString (Set.toList scope) ["a", "b"] &&
          eqList eqString (Classes.qualifiedClasses ciSlot) ["CI", stackPredicateName, stackPredicateName] &&
          segmentsMatch interleaved [1, 1]
      });
    check "default slots collect free variables in lexical order and rename only inside binder scope"
      (case slot shadowed of {
        (SAnnotation [] ty, scope) ->
          eqList eqString (Set.toList scope) ["a"] &&
          case Classes.scheme ty of {
            ([(Flexible, "a", SBottom), (Flexible, extra, SBottom), (Flexible, oldB, lower),
              (Flexible, "c", STVar boundC), (Flexible, innerA, SArrow (STVar "a") (STVar "c")),
              (Flexible, "b", STVar boundB)], ps, result) ->
              eqString extra "$implicit$c" && eqString oldB "$implicit$dm$1" &&
              eqString innerA "$implicit$dm$3" && eqString boundC oldB && eqString boundB oldB &&
              SourceEquality.eqSType lower (SCon "F" [STVar extra, STVar extra]) &&
              eqList SourceEquality.eqSPredicate ps [owner, stackPred, stackPred] &&
              SourceEquality.eqSType result (SCon "T" [STVar "c", STVar innerA, STVar "b"]) &&
              null (Kinding.freeSTypeNamesInOrder ty);
            _ -> False
          };
        _ -> False
      });
    check "default slots retain the innermost explicit name across distinct kinds and managed groups"
      (let {
        outer = SBottomKind starToStar;
        method = managed (SForall Flexible "b" outer (managed (SForall Flexible "b" SBottom ciBody)));
        expected = SForall Flexible "a" SBottom (SForall Flexible "$implicit$dm$1" outer
          (SForall Flexible "b" SBottom (SQualified [owner, stackPred, stackPred] ciBody)));
        classShadow = managed (SForall Flexible "a" SBottom plain);
        renamedClass = "$implicit$dm$class$a";
        expectedClass = SForall Flexible renamedClass SBottom (SForall Flexible "a" SBottom
          (SQualified [SPredicate "CI" [STVar renamedClass], stackPred] plain));
        extra = SArrow (STVar "w") (SArrow a (STVar "v"));
        expectedExtra = SForall Flexible "a" SBottom (SForall Flexible "$implicit$w" SBottom
          (SForall Flexible "$implicit$v" SBottom
            (SQualified [owner] (SArrow (STVar "$implicit$w") (SArrow a (STVar "$implicit$v"))))))
      } in (case slot method of {
             (ann, scope) -> SourceEquality.eqSAnnotation ann (SAnnotation [] expected) &&
                             eqList eqString (Set.toList scope) ["a", "b"]
           }) &&
           (case slot classShadow of {
             (ann, scope) -> SourceEquality.eqSAnnotation ann (SAnnotation [] expectedClass) &&
                             eqList eqString (Set.toList scope) ["a"]
           }) &&
           (case slot extra of {
             (ann, scope) -> SourceEquality.eqSAnnotation ann (SAnnotation [] expectedExtra) &&
                             eqList eqString (Set.toList scope) ["a"]
           }));
    check "bounded quantifiers do not take over the visible RHS binder"
      (let {
        bound = SCon "Int" [];
        method = SForall Flexible "a" SBottom (managed (SForall Flexible "a" bound (SArrow a (STVar "p"))));
        hidden = "$implicit$dm$2";
        expected = SForall Flexible "p" SBottom (SForall Flexible "a" SBottom (SForall Flexible hidden bound
          (SQualified [SPredicate "C" [STVar "p"], stackPred] (SArrow (STVar hidden) (STVar "p")))))
      } in case Modules.buildClassDefaultAnnotation "C" [("p", Star)] (Set.fromList compareString ["p"]) method of {
             (ann, scope) ->
               SourceEquality.eqSAnnotation ann (SAnnotation [] expected) &&
               eqList eqString (Set.toList scope) ["a", "p"]
           });
    check "default slot renaming avoids pre-existing synthetic binders and free names"
      (let {
        nestedName = "$implicit$dm$class$a";
        freeName = "$implicit$dm$1";
        result = SArrow a (SForall Flexible nestedName SBottom (STVar freeName));
        method = managed (SForall Flexible "a" SBottom (managed (SForall Flexible "a" SBottom result)))
      } in case slot method of {
        (SAnnotation [] ty, scope) ->
          eqList eqString (Set.toList scope) ["a"] &&
          case Classes.scheme ty of {
            ([(Flexible, cls, _), (Flexible, free, _), (Flexible, old, _), (Flexible, "a", _)],
             [SPredicate "CI" [STVar used], _, _], actual) ->
              eqString cls used &&
              Set.size (Set.fromList compareString [cls, free, old, "a", nestedName, freeName]) == 6 &&
              SourceEquality.eqSType actual (SArrow a (SForall Flexible nestedName SBottom (STVar free))) &&
              null (Kinding.freeSTypeNamesInOrder ty);
            _ -> False
          };
        _ -> False
      });
    check "renaming a shadowed binder in a 20000-deep body uses an explicit stack"
      (case slot (SForall Flexible "b" (SCon "Int" []) (managed (SForall Flexible "a" SBottom (buildDeepArrows 20000)))) of {
        (SAnnotation [] ty, scope) ->
          eqList eqString (Set.toList scope) ["a"] &&
          case Classes.scheme ty of {
            ([_, _, (_, hidden, _)], _, result) ->
              eqString hidden "$implicit$dm$2" &&
              eqList eqString (Kinding.freeSTypeNamesInOrder result) [hidden];
            _ -> False
          };
        _ -> False
      });
    check "default slots keep ordinary, mixed and malformed contexts on the original path"
      (keepsFirst [ordinary] ciBody && keepsFirst [stackPred, ordinary] ciBody &&
       keepsFirst [stackPred] (SForall Flexible "b" SBottom (SQualified [ordinary] ciBody)) &&
       keepsFirst [SPredicate stackPredicateName [STVar "a"]] interleaved);
    check "default slots handle 20000 shadowing quantifiers separated by empty groups"
      (case slot (managed emptyGroups) of {
        (SAnnotation [] ty, scope) ->
          eqList eqString (Set.toList scope) ["a", "b"] &&
          case Classes.scheme ty of {
            (vars, ps, SArrow (STVar "a") (SArrow (STVar n) (STVar m))) ->
              length vars == 20001 && eqList SourceEquality.eqSPredicate ps [owner, stackPred] &&
              (case reverse vars of { (_, inner, _) : _ -> eqString inner n && eqString inner m; _ -> False });
            _ -> False
          };
        _ -> False
      });
    frontendManagedDefaultChecks;
    check "32 interleaved managed evidence segments survive checking, elaboration and execution"
      (bothAccept many (replicate 32 1) && bothFail limit (managed many) &&
       (case Classes.lowerSeparateClasses M.empty ["inst_many"] (SClassProgram [] [manyDecl] [manyInst] manyCall) of {
          Right lowered -> returnsInt lowered 42;
          Left _ -> False
        }));
    let {
      bothFields input acceptResult =
        case Lexer.scanTokens "<method field>" input of {
          Left _ -> False;
          Right (Lexer.Scanned tokens eof) ->
            let {
              start = Parsing.initialParseState "<method field>" tokens eof MetadataSyntax "M" "test"
            } in acceptResult (Parsing.pRun P.fieldType start) && acceptResult (Parsing.pRun XP.fieldType start)
        };
      parsesAs expected result =
        case result of {
          Parsing.PSuccess actual (Parsing.ParseState _ [] _ _ _ _ _ _) True -> SourceEquality.eqField actual expected;
          _ -> False
        };
      failsAtEnd result =
        case result of {
          Parsing.PFailure _ (Parsing.ParseState _ [] _ _ _ _ _ _) True -> True;
          _ -> False
        };
      poly = Quantified "b" Star (Function (Parameter "b") (Parameter "b"));
      shortField = Function (Parameter "a") poly;
      arrowParts = replicate 2048 "Int -> ";
      longArrows = concatStrings arrowParts;
      longField = foldlStrict (\rest _ -> Function (Applied "Int" []) rest) poly arrowParts
    };
    check "both field parsers keep right association and the scope of an optional parenthesized forall"
      (bothFields "a -> forall b. b -> b" (parsesAs shortField) &&
       bothFields "a -> (forall b. b -> b)" (parsesAs shortField) &&
       bothFields (longArrows ++ "forall b. b -> b") (parsesAs longField));
    check "both field parsers commit truncated right arrows and incomplete forall headers at EOF"
      (bothFields longArrows failsAtEnd &&
       bothFields "a -> forall b" failsAtEnd &&
       bothFields "a -> forall b." failsAtEnd);
    check "rank-2 right-branch forall dictionaries (predicate arg and method body) round-trip identically across prettyField, V2, Parser.parseMetadataModule, X.Parser, and envelope fingerprint"
      (case Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [eqDecl, rank2PredCls, rank2BodyCls] [] (SConstructor "()")) of {
        Right (SProgram ds _, _) ->
          let {
            makeInterface layouts =
              Artifact.CrateInterface "test:m1b-r2-rank2:1" [] ["M"]
                [("M", [])] [("M", [])] [] [eqDecl, rank2PredCls, rank2BodyCls] [] layouts
                [] "" (Artifact.fragmentFingerprint []) [] Modules.emptyFrontendMetadata;
            iface = makeInterface ds;
            -- Keep a valid nominal layout, but change the rank-2 result from b to Int.
            tamper decl =
              if eqString (Data.datatypeName decl) "Dict_Rank2Body"
                then DataDecl "Dict_Rank2Body" ["a"]
                  [ConstructorDecl "Make_Rank2Body"
                    [Function (Applied "Dict_EqC" [Parameter "a"])
                      (Function (Parameter "a") (Quantified "b" Star (Function (Parameter "b") (Applied "Int" []))))]]
                else decl;
            checkLayouts altered =
              let {
                saved = if altered then makeInterface (map tamper ds) else iface
              } in case Artifact.decodeInterface (Artifact.encodeInterface saved) of {
                Left _ -> False;
                Right loaded ->
                  let {
                    objects = M.singleton (Artifact.crateId loaded) (Artifact.EnvelopeCrateObject loaded [])
                  } in case Artifact.envelopeCollectLinkAdmissions objects [loaded] M.empty of {
                    Left _ -> False;
                    Right table ->
                      let {
                        plain = Artifact.validateLayouts [loaded];
                        marked = Artifact.envelopeValidateLayouts table [loaded]
                      } in isRight (Data.validateDeclarations (Artifact.crateLoweredData loaded)) &&
                           (if altered
                              then rejectsWith "crate lowered datatype metadata mismatch" plain &&
                                   rejectsWith "inconsistent crate datatype context: Dict_Rank2Body" marked
                              else isRight plain && isRight marked)
                  }
              };
            okEnv =
              case Artifact.envelopeSemanticFingerprint Artifact.crateEnvelopeLimits Artifact.envelopeEmptyRenderBudget iface of {
                Right (_, digest) -> eqString digest (Artifact.semanticFingerprint iface);
                Left _ -> False
              };
            deepFieldDecl = DataDecl "DeepFieldParse" ["a"] [ConstructorDecl "MkDeepFP" [Function (buildQuantField 2000) (Parameter "a")]]
          } in length ds == 3 && all roundTripsDecl ds && okEnv && roundTripsDecl deepFieldDecl &&
               checkLayouts False && checkLayouts True;
        _ -> False
      });
    check "32-wide ordinary and 32-deep managed methods pass end-to-end Constraint + X.Check + Runtime under 2 MiB while 33 is rejected on both entrypoints"
      (okWideSource &&
       checkFullLowerAndConstraint "CWide" [] [eqDecl, wideCls] (SConstructor "()") Nothing &&
       checkFullLowerAndConstraint "CWide" [eqIntInst, wideIntInst] [eqDecl, wideCls] (SApp (SVar "op") (SIntLit 42)) (Just 42) &&
       checkFullLowerAndConstraint "CDeepS" [] [deepStackCls] (SConstructor "()") Nothing &&
       checkFullLowerAndConstraint "CDeepS" [deepStackInst] [deepStackCls] (SApp (SVar "op") (SIntLit 42)) (Just 42) &&
       rejectsWith "class method constraint count exceeds limit of 32"
         (Classes.canonicalSourceHeaders Set.empty [] [] [] [eqDecl, wideCls33]) &&
       rejectsWith "class method constraint count exceeds limit of 32"
         (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [eqDecl, wideCls33] [] (SConstructor "()"))) &&
       rejectsWith "class method constraint count exceeds limit of 32"
         (Classes.canonicalSourceHeaders Set.empty [] [] [] [deepStackCls33]) &&
       rejectsWith "class method constraint count exceeds limit of 32"
         (Classes.lowerSeparateClasses M.empty [] (SClassProgram [] [deepStackCls33] [] (SConstructor "()"))));
    let {
      baseTrans =
        "-- mlf:syntax mlf-haskell-v1\n" ++
        "module BaseTrans where\n" ++
        "data Identity a = Identity a\n" ++
        "runIdentity (Identity x) = x\n" ++
        "newtype IdentityT m a = IdentityT { runIdentityT :: m a }\n" ++
        "newtype ReaderT r m a = ReaderT { runReaderT :: r -> m a }\n" ++
        "newtype StateT s m a = StateT { runStateT :: s -> m (a, s) }\n" ++
        "class MonadTrans t where\n" ++
        "  lift :: Monad m => m a -> t m a\n" ++
        "  lift2 :: (HasCallStack, Monad m) => m a -> t m a\n" ++
        "  lift2 = lift\n" ++
        "  liftEq :: (Monad m, Eq a) => a -> m a -> t m Bool\n" ++
        "  liftEq x ma = lift (ma >>= (\\y -> return (x == y)))\n" ++
        "instance Functor Identity where\n" ++
        "  fmap f (Identity x) = Identity (f x)\n" ++
        "instance Applicative Identity where\n" ++
        "  pure x = Identity x\n" ++
        "  Identity f <*> Identity x = Identity (f x)\n" ++
        "instance Monad Identity where\n" ++
        "  Identity x >>= f = f x\n" ++
        "instance Functor m => Functor (StateT s m) where\n" ++
        "  fmap f (StateT g) = StateT (\\s -> fmap (\\(a, s') -> (f a, s')) (g s))\n" ++
        "instance Monad m => Applicative (StateT s m) where\n" ++
        "  pure a = StateT (\\s -> return (a, s))\n" ++
        "  StateT ff <*> StateT fx = StateT (\\s -> ff s >>= (\\(f, s1) -> fx s1 >>= (\\(x, s2) -> return (f x, s2))))\n" ++
        "instance Monad m => Monad (StateT s m) where\n" ++
        "  StateT g >>= k = StateT (\\s -> g s >>= (\\(a, s1) -> runStateT (k a) s1))\n" ++
        "instance MonadTrans IdentityT where\n" ++
        "  lift = IdentityT\n" ++
        "instance MonadTrans (ReaderT r) where\n" ++
        "  lift ma = ReaderT (\\_ -> ma)\n" ++
        "instance MonadTrans (StateT s) where\n" ++
        "  lift ma = StateT (\\s -> ma >>= (\\a -> return (a, s)))\n";
      mainTrans =
        "-- mlf:syntax mlf-haskell-v1\n" ++
        "module Main where\n" ++
        "import BaseTrans\n" ++
        "liftPoly :: forall t m a. (MonadTrans t, Monad m) => m a -> t m a\n" ++
        "liftPoly ma = lift ma\n" ++
        "main =\n" ++
        "  let f ma = lift ma\n" ++
        "      a = runIdentity (runIdentityT (f (Identity 10) :: IdentityT Identity Int))\n" ++
        "      b = runIdentity (runReaderT (lift2 (Identity 12) :: ReaderT Int Identity Int) 0)\n" ++
        "      c = case runIdentity (runStateT (runReaderT (f (liftPoly (Identity 20) :: StateT Int Identity Int) :: ReaderT Int (StateT Int Identity) Int) 0) 5) of\n" ++
        "            (v, s) -> v + s\n" ++
        "      d = if runIdentity (runIdentityT (liftEq 7 (Identity 7) :: IdentityT Identity Bool)) then 10 else 0\n" ++
        "   in a + b + c + d\n"
    };
    crossTrans <- C.compileModulesWithPrelude ImplicitPrelude (M.singleton "BaseTrans" ("BaseTrans.emlf", baseTrans)) "Main.emlf" mainTrans;
    compiledTrans <- recursiveRight "cross-module constrained MonadTrans compiles and passes X.Check"
      (case crossTrans of {
        Left err -> Left (C.diagnostic err);
        Right res -> Right res
      });
    check "cross-module constrained MonadTrans program has Int type"
      (XT.alphaEq (C.inferredType compiledTrans) recursiveInt);
    evalTrans <- recursiveRight "cross-module constrained MonadTrans program evaluates to 57"
      (case Runtime.prepare False (C.compiledTerm compiledTrans) of {
        Left err -> Left err;
        Right (env, _) ->
          case Runtime.evaluate env (Runtime.REnv M.empty) (X.erase (C.compiledTerm compiledTrans)) of {
            Left err -> Left err;
            Right (Runtime.RInteger n) -> if n == 57 then Right () else Left ("expected 57, got " ++ showInt n);
            Right _ -> Left "unexpected non-integer evaluation result"
          }
      });
    seq evalTrans (ioReturn ());
    -- The client sees the higher-kinded alias and both constrained defaults
    -- through an import. The ordinary direct-head control above stays intact.
    let {
      layerSrc = baseTrans ++
        "newtype Layer m a = Layer { runLayer :: m a }\n" ++
        "type Through = Layer\n";
      useLayer = mlfHeader ++ unlines
        [ "module Main where"
        , "import BaseTrans"
        , "instance MonadTrans Through where { lift = Layer }"
        , "main = if runIdentity (runLayer (liftEq (7 :: Int) (Identity 7)))"
        , "       then runIdentity (runLayer (lift2 (Identity 42))) else 0"
        ]
    };
    layerRes <- C.compileModulesWithPrelude ImplicitPrelude (M.singleton "BaseTrans" ("BaseTrans.emlf", layerSrc)) "Main.emlf" useLayer;
    layer <- recursiveRight "imported MonadTrans alias" (mapLeft C.prettyError layerRes);
    let { layerTerm = C.compiledTerm layer };
    recursiveCheckedType "MonadTrans alias X.Check" recursiveInt (Check.checkClosed layerTerm);
    recursiveCheckedType "MonadTrans alias independent checker" recursiveInt (Independent.checkClosed layerTerm);
    groundLocalInt "alias inherits mixed and ordinary MonadTrans defaults" layerTerm 42
  };
  frontendManagedDefaultChecks :: IO ();
  frontendManagedDefaultChecks = do {
    let {
      header name = mlfHeader ++ ("module " ++ (name ++ " where\n"));
      declaration prefix =
        "class CI a where\n" ++
        ("  op :: " ++ prefix ++ "a -> b -> (b, CallStack)\n") ++
        "  op x y = (y, callStack)\n" ++
        "  keep :: HasCallStack => forall b. HasCallStack => a -> b -> b\n" ++
        "  keep x y = y\n";
      prefix = "HasCallStack => forall b. HasCallStack => ";
      emptyInstance = "instance CI Int where {}\n";
      use = "main = op (1 :: Int) (keep (1 :: Int) True)\n";
      local body = header "Main" ++ declaration body ++ emptyInstance ++ use;
      modules = M.fromList compareString
        [("Base", ("Base.emlf", header "Base" ++ declaration prefix)),
         ("Inst", ("Inst.emlf", header "Inst" ++ "import Base\n" ++ emptyInstance))];
      client = header "Main" ++ "import Base\nimport Inst\n" ++ use;
      expected = XCon "(,)" [recursiveBool, XCon "MLFCallStack" []];
      isOp line fields =
        case fields of {
          [Right (Runtime.RString name), _, Right (Runtime.RString owner), Right (Runtime.RString file),
           Right (Runtime.RInteger row), Right (Runtime.RInteger col), _, _] ->
            eqString name "op" && eqString owner "Main" && eqString file "Main.emlf" && row == line && col == 8;
          _ -> False
        };
      run label sources program line = do {
        compilation <- C.compileModules sources "Main.emlf" program;
        compiled <- recursiveRight label (mapLeft C.prettyError compilation);
        let { term = C.compiledTerm compiled };
        recursiveCheckedType (label ++ " X.Check") expected (Check.checkClosed term);
        recursiveCheckedType (label ++ " independent checker") expected (Independent.checkClosed term);
        prepared <- recursiveRight label (Runtime.prepare False term);
        value <- recursiveRight label (Runtime.evaluate (fst prepared) (Runtime.REnv M.empty) (X.erase term));
        check (label ++ " returns True and the op call site")
          (case value of {
            Runtime.RConstructor "(,)" [Right (Runtime.RBoolean True), Right (Runtime.RCallStack frames)] ->
              length (filter (isOp line) frames) == 1;
            _ -> False
          })
      };
      runInt label sources program _ = do {
        compilation <- C.compileModules sources "Main.emlf" program;
        compiled <- recursiveRight label (mapLeft C.prettyError compilation);
        let { term = C.compiledTerm compiled };
        recursiveCheckedType (label ++ " X.Check") recursiveInt (Check.checkClosed term);
        recursiveCheckedType (label ++ " independent checker") recursiveInt (Independent.checkClosed term);
        groundLocalInt label term 42
      };
      rejectName label missing sources program = do {
        compilation <- C.compileModules sources "Main.emlf" program;
        check (label ++ " rejects " ++ missing)
          (case compilation of {
            Left err -> Runner.contains ("unbound annotation type variable: " ++ missing) (C.prettyError err);
            Right _ -> False
          })
      };
      ci outer rhs =
        "class CI a where\n" ++
        "  op :: HasCallStack => forall (" ++ outer ++ " :: * -> *). HasCallStack => forall b. a -> b -> (b, CallStack)\n" ++
        "  op x y = ((y :: " ++ rhs ++ "), callStack)\n";
      c middle outer rhs =
        "class C p where\n" ++
        "  op :: HasCallStack => forall (" ++ outer ++ " :: * -> *). " ++ middle ++ "forall a. p -> a -> p\n" ++
        "  op x y = (\\u -> x) (y :: " ++ rhs ++ ")\n";
      exercise cls declare runner inner other label = do {
        let {
          instanceText = "instance " ++ cls ++ " Int where {}\n";
          entry = "main = op (42 :: Int) True\n";
          localText decl = header "Main" ++ decl ++ instanceText ++ entry;
          libraries decl = M.fromList compareString
            [("Base", ("Base.emlf", header "Base" ++ decl)),
             ("Inst", ("Inst.emlf", header "Inst" ++ "import Base\n" ++ instanceText))];
          imports = "import Base\nimport Inst\n" ++ entry;
          mainMlf = header "Main" ++ imports;
          mainShared = prologue ++ "module Main where\nimport MLF.Primitive\n" ++ imports;
          success outer = do {
            let { decl = declare outer inner; tag = label ++ " outer " ++ outer };
            runner (tag ++ " local") M.empty (localText decl) 7;
            runner (tag ++ " imported") (libraries decl) mainMlf 5;
            runner (tag ++ " shared client") (libraries decl) mainShared 7
          };
          missing = inner ++ "0";
          bad = declare inner missing
        };
        success inner;
        success other;
        rejectName (label ++ " local") missing M.empty (localText bad);
        rejectName (label ++ " imported") missing (libraries bad) mainMlf;
        rejectName (label ++ " shared client") missing (libraries bad) mainShared;
        -- Shared modules may consume these defaults but cannot declare them.
        check (label ++ " shared default declaration stays outside the syntax") (reject (declare inner inner))
      }
    };
    run "local interleaved defaults" M.empty (local prefix) 9;
    run "imported interleaved defaults" modules client 5;
    run "shadowed interleaved default" M.empty (local (prefix ++ "forall b. ")) 9;
    let {
      store =
        "class Flag v where { flag :: v -> Bool }\n" ++
        "class Flag v => Permit v where { permit :: v -> Bool }\n" ++
        "class Store k v | k -> v where\n" ++
        "  loadValue :: k -> v\n" ++
        "  testValue :: (Permit v, Eq v) => k -> k -> Bool\n" ++
        "  testValue x y = if loadValue x == loadValue y then False else flag (loadValue x)\n" ++
        "  op :: HasCallStack => forall b. HasCallStack => k -> b -> (b, CallStack)\n" ++
        "  op x y = (y, callStack)\n";
      instances =
        "instance Flag Bool where { flag x = x }\n" ++
        "instance Permit Bool where { permit x = x }\n" ++
        "instance Store Int Bool where { loadValue n = n == (1 :: Int) }\n";
      storeModules = M.fromList compareString
        [("Base", ("Base.emlf", header "Base" ++ store)),
         ("Inst", ("Inst.emlf", header "Inst" ++ "import Base\n" ++ instances))];
      storeUse = "import Base\nimport Inst\nmain = op (1 :: Int) (testValue (1 :: Int) (2 :: Int))\n"
    };
    run "dependency improves imported method constraints and managed defaults" storeModules (header "Main" ++ storeUse) 5;
    run "shared client uses imported dependency and managed defaults" storeModules
      (prologue ++ "module Main where\nimport MLF.Primitive\n" ++ storeUse) 7;
    exercise "CI" ci run "b" "u" "annotated stack result";
    exercise "C" (c "") runInt "a" "z" "single managed context";
    exercise "C" (c "HasCallStack => ") runInt "a" "z" "interleaved managed contexts";
    -- B3 + M1-B synergy: synonym-introduced foralls stay isolated across
    -- HasCallStack prefixes, while explicit foralls after HasCallStack supply
    -- RHS scope to local implicit-forall value signatures.
    let {
      synAfterStackOk =
        "type Alias p = forall a. p -> a -> p\n" ++
        "class CS a where\n" ++
        "  op :: HasCallStack => Alias a\n" ++
        "  op x y = let { k :: a -> b -> b; k _ v = v } in k x x\n";
      synAfterStackLeak =
        "type Alias p = forall a. p -> a -> p\n" ++
        "class CS p where\n" ++
        "  op :: HasCallStack => Alias p\n" ++
        "  op x y = (\\u -> x) (y :: a)\n";
      synBotAfterStackOk =
        "type Id t = t\n" ++
        "class CS p where\n" ++
        "  op :: HasCallStack => forall (a >= Id bot). p -> a -> p\n" ++
        "  op x y = let { keep :: a -> b -> p; keep _ _ = x } in keep (y :: a) True\n";
      explicitAfterStackLocalSig =
        "type Id t = t\n" ++
        "class CS p where\n" ++
        "  op :: HasCallStack => forall (a :: * -> *). HasCallStack => forall a. p -> Id a -> p\n" ++
        "  op x y = let { keep :: a -> b -> p; keep _ _ = x } in keep (y :: a) True\n";
      synArgManagedForallLeak =
        "type Id t = t\n" ++
        "class CS p where\n" ++
        "  op :: Id (HasCallStack => forall a. p -> a -> p)\n" ++
        "  op x y = (\\u -> x) (y :: a)\n";
      synArgManagedForallRenamedLeak =
        "type Id t = t\n" ++
        "class CS p where\n" ++
        "  op :: Id (HasCallStack => forall z. p -> z -> p)\n" ++
        "  op x y = (\\u -> x) (y :: a)\n";
      synArgManagedForallOk =
        "type Id t = t\n" ++
        "class CS p where\n" ++
        "  op :: Id (HasCallStack => forall a. p -> a -> p)\n" ++
        "  op x y = let { k :: p -> b -> p; k r _ = r } in k x y\n";
      synArgManagedAliasLeak =
        "type Id t = t\n" ++
        "type Alias p = forall a. p -> a -> p\n" ++
        "class CS p where\n" ++
        "  op :: Id (HasCallStack => Alias p)\n" ++
        "  op x y = (\\u -> x) (y :: a)\n";
      synArgManagedAliasRenamedLeakA =
        "type Id t = t\n" ++
        "type AliasZ p = forall z. p -> z -> p\n" ++
        "class CS p where\n" ++
        "  op :: Id (HasCallStack => AliasZ p)\n" ++
        "  op x y = (\\u -> x) (y :: a)\n";
      synArgManagedAliasRenamedLeakZ =
        "type Id t = t\n" ++
        "type AliasZ p = forall z. p -> z -> p\n" ++
        "class CS p where\n" ++
        "  op :: Id (HasCallStack => AliasZ p)\n" ++
        "  op x y = (\\u -> x) (y :: z)\n";
      synArgManagedAliasOk =
        "type Id t = t\n" ++
        "type Alias p = forall a. p -> a -> p\n" ++
        "class CS a where\n" ++
        "  op :: Id (HasCallStack => Alias a)\n" ++
        "  op x y = let { k :: a -> b -> b; k _ v = v } in k x x\n";
      synArgOuterExplicitOk =
        "type Id t = t\n" ++
        "type Alias p = forall a. p -> a -> p\n" ++
        "class CS p where\n" ++
        "  op :: forall a. Id (HasCallStack => Alias p)\n" ++
        "  op x y = let { idA :: a -> a; idA v = v } in x\n";
      synArgOuterExplicitShadowedMismatch =
        "type Id t = t\n" ++
        "class CS p where\n" ++
        "  op :: forall a. Id (HasCallStack => forall a. p -> a -> p)\n" ++
        "  op x y = (\\u -> x) (y :: a)\n";
      synArgOuterExplicitDistinctOk =
        "type Id t = t\n" ++
        "type Alias p = forall a. p -> a -> p\n" ++
        "class CS p where\n" ++
        "  op :: forall z. HasCallStack => Id (HasCallStack => Alias p)\n" ++
        "  op x y = let { idZ :: z -> z; idZ v = v } in x\n";
      synArgOuterExplicitDistinctLeak =
        "type Id t = t\n" ++
        "type Alias p = forall a. p -> a -> p\n" ++
        "class CS p where\n" ++
        "  op :: forall z. HasCallStack => Id (HasCallStack => Alias p)\n" ++
        "  op x y = (\\u -> x) (y :: a)\n";
      synArgRepeatedManagedLeak =
        "type Id t = t\n" ++
        "type Alias p = forall a. p -> a -> p\n" ++
        "class CS p where\n" ++
        "  op :: Id (HasCallStack => HasCallStack => Alias p)\n" ++
        "  op x y = (\\u -> x) (y :: a)\n";
      synArgInterleavedManagedLeak =
        "type Id t = t\n" ++
        "class CS p where\n" ++
        "  op :: Id (HasCallStack => forall a. HasCallStack => forall b. p -> a -> b -> p)\n" ++
        "  op x y z = (\\u -> x) (z :: b)\n";
      synArgMixedGroupRejected =
        "type Id t = t\n" ++
        "class EqLike a where\n" ++
        "  eqLike :: a -> a -> Bool\n" ++
        "class CS p where\n" ++
        "  op :: Id ((HasCallStack, EqLike p) => forall a. p -> a -> p)\n" ++
        "  op x _ = x\n";
      synArgBadArityManagedRejected =
        "type Id t = t\n" ++
        "class CS p where\n" ++
        "  op :: Id (HasCallStack Int => forall a. p -> a -> p)\n" ++
        "  op x _ = x\n";
      csInst = "instance CS Int where {}\n";
      csMain = "main = op (42 :: Int) True\n";
      csMain3 = "main = op (42 :: Int) True False\n";
      csLocal decl = header "Main" ++ decl ++ csInst ++ csMain;
      csLibs decl = M.fromList compareString
        [("Base", ("Base.emlf", header "Base" ++ decl)),
         ("Inst", ("Inst.emlf", header "Inst" ++ "import Base\n" ++ csInst))];
      csClientMlf = header "Main" ++ "import Base\nimport Inst\n" ++ csMain;
      csClientMlf3 = header "Main" ++ "import Base\nimport Inst\n" ++ csMain3;
      csClientShared = prologue ++ "module Main where\nimport MLF.Primitive\nimport Base\nimport Inst\n" ++ csMain
    };
    runInt "managed prefix before polymorphic synonym local" M.empty (csLocal synAfterStackOk) 0;
    runInt "managed prefix before polymorphic synonym imported" (csLibs synAfterStackOk) csClientMlf 0;
    runInt "managed prefix before polymorphic synonym shared client" (csLibs synAfterStackOk) csClientShared 0;
    rejectName "managed prefix before polymorphic synonym rejects leaked a" "a" M.empty (csLocal synAfterStackLeak);
    runInt "managed prefix before synonym-expanded bottom bound local" M.empty (csLocal synBotAfterStackOk) 0;
    runInt "managed prefix before synonym-expanded bottom bound imported" (csLibs synBotAfterStackOk) csClientMlf 0;
    runInt "managed prefix before synonym-expanded bottom bound shared client" (csLibs synBotAfterStackOk) csClientShared 0;
    runInt "explicit forall after managed prefix scopes local implicit-forall signature local" M.empty (csLocal explicitAfterStackLocalSig) 0;
    runInt "explicit forall after managed prefix scopes local implicit-forall signature imported" (csLibs explicitAfterStackLocalSig) csClientMlf 0;
    runInt "explicit forall after managed prefix scopes local implicit-forall signature shared client" (csLibs explicitAfterStackLocalSig) csClientShared 0;
    rejectName "synonym argument managed forall rejects leaked a local" "a" M.empty (csLocal synArgManagedForallLeak);
    rejectName "synonym argument managed forall rejects leaked a imported" "a" (csLibs synArgManagedForallLeak) csClientMlf;
    rejectName "synonym argument managed forall rejects leaked a shared client" "a" (csLibs synArgManagedForallLeak) csClientShared;
    rejectName "synonym argument managed renamed forall still rejects a" "a" M.empty (csLocal synArgManagedForallRenamedLeak);
    runInt "synonym argument managed forall positive local" M.empty (csLocal synArgManagedForallOk) 0;
    runInt "synonym argument managed forall positive imported" (csLibs synArgManagedForallOk) csClientMlf 0;
    runInt "synonym argument managed forall positive shared client" (csLibs synArgManagedForallOk) csClientShared 0;
    rejectName "synonym argument managed alias rejects leaked a local" "a" M.empty (csLocal synArgManagedAliasLeak);
    rejectName "synonym argument managed alias rejects leaked a imported" "a" (csLibs synArgManagedAliasLeak) csClientMlf;
    rejectName "synonym argument managed alias rejects leaked a shared client" "a" (csLibs synArgManagedAliasLeak) csClientShared;
    rejectName "synonym argument managed renamed alias rejects a local" "a" M.empty (csLocal synArgManagedAliasRenamedLeakA);
    rejectName "synonym argument managed renamed alias rejects a imported" "a" (csLibs synArgManagedAliasRenamedLeakA) csClientMlf;
    rejectName "synonym argument managed renamed alias rejects z local" "z" M.empty (csLocal synArgManagedAliasRenamedLeakZ);
    rejectName "synonym argument managed renamed alias rejects z imported" "z" (csLibs synArgManagedAliasRenamedLeakZ) csClientMlf;
    runInt "synonym argument managed alias positive local" M.empty (csLocal synArgManagedAliasOk) 0;
    runInt "synonym argument managed alias positive imported" (csLibs synArgManagedAliasOk) csClientMlf 0;
    runInt "synonym argument managed alias positive shared client" (csLibs synArgManagedAliasOk) csClientShared 0;
    runInt "explicit outer forall preserved across synonym argument managed alias local" M.empty (csLocal synArgOuterExplicitOk) 0;
    runInt "explicit outer forall preserved across synonym argument managed alias imported" (csLibs synArgOuterExplicitOk) csClientMlf 0;
    runInt "explicit outer forall preserved across synonym argument managed alias shared client" (csLibs synArgOuterExplicitOk) csClientShared 0;
    shadowedRes <- C.compileModules M.empty "Main.emlf" (csLocal synArgOuterExplicitShadowedMismatch);
    check "explicit outer forall stays distinct from hidden inner synonym-arg forall local"
      (case shadowedRes of {
        Left err -> not (Runner.contains "unbound annotation type variable: a" (C.prettyError err));
        Right _ -> False
      });
    shadowedImpRes <- C.compileModules (csLibs synArgOuterExplicitShadowedMismatch) "Main.emlf" csClientMlf;
    check "explicit outer forall stays distinct from hidden inner synonym-arg forall imported"
      (case shadowedImpRes of {
        Left err -> not (Runner.contains "unbound annotation type variable: a" (C.prettyError err));
        Right _ -> False
      });
    runInt "explicit outer distinct forall preserved across managed synonym alias local" M.empty (csLocal synArgOuterExplicitDistinctOk) 0;
    runInt "explicit outer distinct forall preserved across managed synonym alias imported" (csLibs synArgOuterExplicitDistinctOk) csClientMlf 0;
    runInt "explicit outer distinct forall preserved across managed synonym alias shared client" (csLibs synArgOuterExplicitDistinctOk) csClientShared 0;
    rejectName "explicit outer distinct forall still hides inner alias a local" "a" M.empty (csLocal synArgOuterExplicitDistinctLeak);
    rejectName "explicit outer distinct forall still hides inner alias a imported" "a" (csLibs synArgOuterExplicitDistinctLeak) csClientMlf;
    rejectName "synonym argument repeated managed segments reject leaked a local" "a" M.empty (csLocal synArgRepeatedManagedLeak);
    rejectName "synonym argument repeated managed segments reject leaked a imported" "a" (csLibs synArgRepeatedManagedLeak) csClientMlf;
    rejectName "synonym argument interleaved managed foralls reject leaked b local" "b" M.empty (header "Main" ++ synArgInterleavedManagedLeak ++ csInst ++ csMain3);
    rejectName "synonym argument interleaved managed foralls reject leaked b imported" "b" (csLibs synArgInterleavedManagedLeak) csClientMlf3;
    mixedRes <- C.compileModules M.empty "Main.emlf" (csLocal synArgMixedGroupRejected);
    check "synonym argument mixed managed and ordinary constraint before forall stays rejected"
      (case mixedRes of {
        Left err -> Runner.contains "class constraints must occur at the outside of a type scheme" (C.prettyError err);
        Right _ -> False
      });
    badArityRes <- C.compileModules M.empty "Main.emlf" (csLocal synArgBadArityManagedRejected);
    check "synonym argument non-zero-arg HasCallStack stays rejected"
      (case badArityRes of {
        Left err -> Runner.contains "HasCallStack does not take type arguments" (C.prettyError err);
        Right _ -> False
      });
    -- Canonical quantifier ordering for class dictionary fields / checked
    -- instance methods (R3): aligns Method/Field Quantified clusters with
    -- Constraint.embedType + Elaborate.localBoundOrder left-to-right DFS order.
    let {
      qCombine =
        "class Combine m where\n" ++
        "  combine :: m -> m -> m\n" ++
        "instance Combine Int where\n" ++
        "  combine x y = addInt x y\n";
      qGather sig =
        "class Gather t where\n" ++
        "  gather :: " ++ sig ++ "\n" ++
        "data Duo a = Duo a a\n" ++
        "instance Gather Duo where\n" ++
        "  gather f (Duo x y) = combine (f x) (f y)\n";
      qGiven sig =
        header "Main" ++ qCombine ++ qGather sig ++
        "newtype Wrapped t a = Wrapped (t a)\n" ++
        "instance Gather t => Gather (Wrapped t) where\n" ++
        "  gather f (Wrapped x) = gather f x\n" ++
        "main = gather (\\x -> addInt x 1) (Wrapped (Duo (19 :: Int) (21 :: Int)))\n";
      qContext sig =
        header "Main" ++ qCombine ++ qGather sig ++
        "newtype Wrapped b a = Wrapped (Duo a)\n" ++
        "instance Eq b => Gather (Wrapped b) where\n" ++
        "  gather f (Wrapped x) = gather f x\n" ++
        "main = gather (\\x -> addInt x 1) (Wrapped (Duo (19 :: Int) (21 :: Int)) :: Wrapped Int Int)\n";
      qPolyAM =
        header "Main" ++ qCombine ++ qGather "forall a m. Combine m => (a -> m) -> t a -> m" ++
        "newtype Wrapped b a = Wrapped (Duo a)\n" ++
        "instance Gather (Wrapped b) where\n" ++
        "  gather f (Wrapped x) = gather f x\n" ++
        "main = gather (\\x -> addInt x 1) (Wrapped (Duo (19 :: Int) (21 :: Int)) :: Wrapped Int Int)\n";
      qSupAM =
        header "Main" ++ qCombine ++
        "class Label t where\n  label :: forall a. t a -> Int\n" ++
        "class Label t => Gather t where\n  gather :: forall a m. Combine m => (a -> m) -> t a -> m\n" ++
        "data Duo a = Duo a a\n" ++
        "instance Label Duo where\n  label _ = 1\n" ++
        "instance Gather Duo where\n  gather f (Duo x y) = combine (f x) (f y)\n" ++
        "newtype Wrapped a = Wrapped (Duo a)\n" ++
        "instance Label Wrapped where\n  label _ = 42\n" ++
        "instance Gather Wrapped where\n  gather f (Wrapped x) = gather f x\n" ++
        "main = gather (\\x -> addInt x 1) (Wrapped (Duo (19 :: Int) (21 :: Int)))\n";
      qNoConstraintBA =
        header "Main" ++
        "class Swap t where\n  swapOp :: forall a b. (b -> a) -> t b -> a\n" ++
        "data Wrap c x = Wrap c x\n" ++
        "instance Eq c => Swap (Wrap c) where\n  swapOp f (Wrap _ x) = f x\n" ++
        "main = swapOp (\\flag -> if flag then (42 :: Int) else (0 :: Int)) (Wrap (1 :: Int) True)\n";
      qMulti1 =
        header "Main" ++
        "class C1 m where\n  c1Val :: m -> Int\n" ++
        "class C2 n where\n  c2Val :: n -> Int\n" ++
        "instance C1 Int where\n  c1Val x = x\n" ++
        "instance C2 Int where\n  c2Val x = addInt x 10\n" ++
        "class Multi t where\n  multiOp :: forall a b m n. (C1 m, C2 n) => (a -> m) -> (b -> n) -> t a b -> Int\n" ++
        "data PairBox c a b = PairBox c a b\n" ++
        "instance Eq c => Multi (PairBox c) where\n  multiOp f g (PairBox _ x y) = addInt (c1Val (f x)) (c2Val (g y))\n" ++
        "main = multiOp (\\x -> addInt x 1) (\\y -> addInt y 2) (PairBox (0 :: Int) (14 :: Int) (15 :: Int))\n";
      qMulti2 =
        header "Main" ++
        "class C1 m where\n  c1Val :: m -> Int\n" ++
        "class C2 n where\n  c2Val :: n -> Int\n" ++
        "instance C1 Int where\n  c1Val x = x\n" ++
        "instance C2 Int where\n  c2Val x = addInt x 10\n" ++
        "class Multi t where\n  multiOp :: forall a m b n. (C1 m, C2 n) => (b -> n) -> (a -> m) -> t a b -> Int\n" ++
        "data PairBox c a b = PairBox c a b\n" ++
        "instance Eq c => Multi (PairBox c) where\n  multiOp g f (PairBox _ x y) = addInt (c1Val (f x)) (c2Val (g y))\n" ++
        "main = multiOp (\\y -> addInt y 2) (\\x -> addInt x 1) (PairBox (0 :: Int) (14 :: Int) (15 :: Int))\n";
      qInterleavedStack =
        header "Main" ++
        "class StackGather t where\n  stackGather :: forall a b. HasCallStack => forall c d. (d -> c) -> (b -> a) -> t a b c d -> c\n" ++
        "data Quad p a b c d = Quad p a b c d\n" ++
        "instance Eq p => StackGather (Quad p) where\n  stackGather f _ (Quad _ _ _ _ y) = f y\n" ++
        "main = stackGather (\\x -> addInt x 1) (\\y -> y) (Quad (0 :: Int) True False (0 :: Int) (41 :: Int))\n";
      qManagedAndOrdinary =
        header "Main" ++ qCombine ++
        "class StackCombine t where\n  scOp :: forall a m. (HasCallStack, Combine m) => (a -> m) -> t a -> m\n" ++
        "data Duo a = Duo a a\n" ++
        "instance StackCombine Duo where\n  scOp f (Duo x y) = combine (f x) (f y)\n" ++
        "newtype Wrapped t a = Wrapped (t a)\n" ++
        "instance StackCombine t => StackCombine (Wrapped t) where\n  scOp f (Wrapped x) = scOp f x\n" ++
        "main = scOp (\\x -> addInt x 1) (Wrapped (Duo (19 :: Int) (21 :: Int)))\n";
      qRank2Arg =
        header "Main" ++ qCombine ++
        "class Rank2C t where\n  runR2 :: forall a m. Combine m => (forall x y. y -> x -> x) -> (a -> m) -> t a -> m\n" ++
        "data Wrap c a = Wrap c a a\n" ++
        "instance Eq c => Rank2C (Wrap c) where\n  runR2 pick f (Wrap _ x y) = combine (f (pick True x)) (f (pick False y))\n" ++
        "main = runR2 (\\_ x -> x) (\\n -> addInt n 1) (Wrap (0 :: Int) (19 :: Int) (21 :: Int))\n";
      qHigherKinded =
        header "Main" ++
        "class WrapF f where\n  unwrapF :: f Int -> Int\n" ++
        "data IdBox a = IdBox a\n" ++
        "instance WrapF IdBox where\n  unwrapF (IdBox x) = x\n" ++
        "class HK t where\n  hkOp :: forall a (f :: * -> *). WrapF f => (a -> f Int) -> t a -> Int\n" ++
        "data Box c a = Box c a\n" ++
        "instance Eq c => HK (Box c) where\n  hkOp f (Box _ x) = unwrapF (f x)\n" ++
        "main = hkOp (\\n -> IdBox (addInt n 1)) (Box (0 :: Int) (41 :: Int))\n";
      qDefaultAM =
        header "Main" ++ qCombine ++
        "class Gather t where\n" ++
        "  step :: forall a. t a -> a\n" ++
        "  gather :: forall a m. Combine m => (a -> m) -> t a -> m\n" ++
        "  gather f x = let { v :: a; v = step x } in combine (f v) (f v)\n" ++
        "data One c a = One c a\n" ++
        "instance Eq c => Gather (One c) where\n  step (One _ x) = x\n" ++
        "main = gather (\\x -> addInt x 1) (One (0 :: Int) (20 :: Int))\n";
      qShadowInner =
        header "Main" ++ qCombine ++
        "class ShadowC t where\n  shadowOp :: forall a b. Combine b => (forall b. b -> a) -> (a -> b) -> t a -> b\n" ++
        "data One c a = One c a\n" ++
        "instance Eq c => ShadowC (One c) where\n  shadowOp pick f (One _ x) = combine (f (pick True)) (f x)\n" ++
        "main = shadowOp (\\_ -> (20 :: Int)) (\\n -> addInt n 1) (One (0 :: Int) (20 :: Int))\n";
      qCaptureCollision =
        header "Main" ++ qCombine ++ qGather "forall a m. Combine m => (a -> m) -> t a -> m" ++
        "data Wrap a m x = Wrap a m x x\n" ++
        "instance (Eq a, Eq m) => Gather (Wrap a m) where\n  gather f (Wrap _ _ x y) = combine (f x) (f y)\n" ++
        "main = gather (\\x -> addInt x 1) (Wrap (0 :: Int) True (19 :: Int) (21 :: Int))\n";
      qCrossModules = M.fromList compareString
        [("Base", ("Base.emlf", header "Base" ++ qCombine ++ qGather "forall a m. Combine m => (a -> m) -> t a -> m")),
         ("Inst", ("Inst.emlf", header "Inst" ++ "import Base\nnewtype Wrapped t a = Wrapped (t a)\ninstance Gather t => Gather (Wrapped t) where\n  gather f (Wrapped x) = gather f x\n"))];
      qCrossMain = header "Main" ++ "import Base\nimport Inst\nmain = gather (\\x -> addInt x 1) (Wrapped (Duo (19 :: Int) (21 :: Int)))\n";
      qCrossShared = prologue ++ "module Main where\nimport MLF.Primitive\nimport Base\nimport Inst\nmain = gather (\\x -> addInt x 1) (Wrapped (Duo (19 :: Int) (21 :: Int)))\n";
      qCrossRichModules = M.fromList compareString
        [("Base", ("Base.emlf",
          header "Base" ++
          "class C1 m where\n  c1Val :: m -> Int\n" ++
          "class C2 n where\n  c2Val :: n -> Int\n" ++
          "instance C1 Int where\n  c1Val x = x\n" ++
          "instance C2 Int where\n  c2Val x = addInt x 10\n" ++
          "class Multi t where\n" ++
          "  multiOp :: forall a b m n. (C1 m, C2 n) => (forall x y. y -> x -> x) -> (a -> m) -> (b -> n) -> t a b -> Int\n" ++
          "  swapImplicit :: (b -> a) -> t b a -> a\n")),
         ("Inst", ("Inst.emlf",
          header "Inst" ++
          "import Base\n" ++
          "data PairBox c a b = PairBox c a b\n" ++
          "instance Eq c => Multi (PairBox c) where\n" ++
          "  multiOp pick f g (PairBox _ x y) = addInt (c1Val (f (pick True x))) (c2Val (g (pick False y)))\n" ++
          "  swapImplicit f (PairBox _ x _) = f x\n"))];
      qCrossRichMain =
        header "Main" ++
        "import Base\nimport Inst\n" ++
        "main = let { a = multiOp (\\_ x -> x) (\\x -> addInt x 1) (\\y -> addInt y 2) (PairBox (0 :: Int) (14 :: Int) (15 :: Int)); b = swapImplicit (\\flag -> if flag then (42 :: Int) else (0 :: Int)) (PairBox (0 :: Int) True (0 :: Int)) } in if eqInt a b then a else 0\n";
      combineInfo = M.singleton "Combine" (Classes.Info (SClassDecl "Combine" [("m", Star)] [] []) "Dict_Combine" "Make_Combine" [] [])
    };
    check "methodEvidenceTypeIn/fieldIn canonicalizes quantifier clusters while keeping dead/shadowed binders outside"
      (let {
        amTy = SForall Flexible "a" SBottom (SForall Flexible "m" SBottom (SQualified [SPredicate "Combine" [STVar "m"]] (SArrow (SArrow (STVar "a") (STVar "m")) (SArrow (STypeApp (STVar "t") (STVar "a")) (STVar "m")))));
        deadAmTy = SForall Flexible "u" SBottom amTy;
        shadowKindTy = SForall Flexible "a" SBottom (SForall Flexible "b" SBottom (SForall Flexible "a" (SBottomKind (KArrow Star Star)) (STypeApp (STVar "a") (STVar "b"))))
      } in (case Classes.fieldIn combineInfo amTy of {
              Right (Quantified "m" Star (Quantified "a" Star (Function (Applied "Dict_Combine" [Parameter "m"]) _))) -> True;
              _ -> False
            }) &&
           (case Classes.fieldIn combineInfo deadAmTy of {
              Right (Quantified "u" Star (Quantified "m" Star (Quantified "a" Star (Function (Applied "Dict_Combine" [Parameter "m"]) _)))) -> True;
              _ -> False
            }) &&
           (case Classes.fieldIn M.empty shadowKindTy of {
              Right (Quantified "a" Star (Quantified "a" k1 (Quantified "b" Star (Application (Parameter "a") (Parameter "b"))))) ->
                Kind.eqKind k1 (KArrow Star Star);
              _ -> False
            }));
    runInt "quantifier order GivenAM" M.empty (qGiven "forall a m. Combine m => (a -> m) -> t a -> m") 0;
    runInt "quantifier order GivenMA" M.empty (qGiven "forall m a. Combine m => (a -> m) -> t a -> m") 0;
    runInt "quantifier order ContextAM" M.empty (qContext "forall a m. Combine m => (a -> m) -> t a -> m") 0;
    runInt "quantifier order ContextMA" M.empty (qContext "forall m a. Combine m => (a -> m) -> t a -> m") 0;
    runInt "quantifier order PolyAM" M.empty qPolyAM 0;
    runInt "quantifier order SupAM" M.empty qSupAM 0;
    runInt "quantifier order zero-constraint swapped BA" M.empty qNoConstraintBA 0;
    runInt "quantifier order implicit forall AM with given" M.empty (qGiven "Combine m => (a -> m) -> t a -> m") 0;
    runInt "quantifier order unused binder + swapped AM with given" M.empty (qGiven "forall u a m. Combine m => (a -> m) -> t a -> m") 0;
    runInt "quantifier order multi-constraint interleaved a b m n" M.empty qMulti1 0;
    runInt "quantifier order multi-constraint interleaved a m b n" M.empty qMulti2 0;
    runInt "quantifier order interleaved HasCallStack outer/inner swap" M.empty qInterleavedStack 0;
    runInt "quantifier order mixed (HasCallStack, Combine m) swapped AM" M.empty qManagedAndOrdinary 0;
    runInt "quantifier order nested rank-2 argument swapped x y" M.empty qRank2Arg 0;
    runInt "quantifier order higher-kinded swapped a f" M.empty qHigherKinded 0;
    runInt "quantifier order default method scoped var swapped AM" M.empty qDefaultAM 0;
    runInt "quantifier order inner shadowed forall preserved" M.empty qShadowInner 0;
    runInt "quantifier order instance head capture collision a m" M.empty qCaptureCollision 0;
    runInt "quantifier order cross-module GivenAM" qCrossModules qCrossMain 0;
    runInt "quantifier order cross-module GivenAM shared client" qCrossModules qCrossShared 0;
    runInt "quantifier order cross-module rich multi-constraint + rank-2 + implicit swap" qCrossRichModules qCrossRichMain 0;
    -- Reuse the method's a and m as *different* instance binders. A captured
    -- binder or a mistaken default in the second dictionary changes the result.
    let {
      aliasBase = header "AliasBase" ++ qCombine ++ unlines
        [ "type Id v = v"
        , "data One c x = One c x"
        , "data Two c x = Two c x"
        , "type First c dropped = One c"
        , "type Second c = Two c"
        , "class Gather t where"
        , "  step :: forall a. t a -> a"
        , "  gather :: forall a m. Combine (Id m) => (a -> m) -> t a -> m"
        , "  gather f x = let { v :: a; v = step x } in combine (f v) (f v)"
        ];
      aliasInst = header "AliasInst" ++ unlines
        [ "import AliasBase"
        , "instance forall a. Eq (Id a) => Gather (First a Bool) where"
        , "  step (One _ x) = x"
        , "instance Eq (Id m) => Gather (Second m) where"
        , "  step (Two _ x) = x"
        , "  gather f (Two _ x) = f x"
        ];
      aliasModules = M.fromList compareString
        [("AliasBase", ("AliasBase.emlf", aliasBase)), ("AliasInst", ("AliasInst.emlf", aliasInst))];
      aliasCall = header "Main" ++ unlines
        [ "import AliasBase"
        , "import AliasInst"
        , "main = addInt (gather (\\x -> addInt x 1) (One True (10 :: Int))) (gather (\\x -> addInt x 2) (Two False (18 :: Int)))"
        ]
    };
    runInt "reversed forall with imported alias, context, default and override" aliasModules aliasCall 0;
    sharedAlias <- C.compileModules (M.singleton "AliasBase" ("AliasBase.emlf", aliasBase)) "Main.hs"
      (prologue ++ unlines
        [ "module Main where"
        , "import MLF.Primitive"
        , "import AliasBase"
        , "instance Gather (Second Int) where { step (Two _ x) = x }"
        , "main = 42"
        ]);
    check "shared-haskell-v1 rejects the imported alias even with a constrained default"
      (case sharedAlias of {
        Left (CompileError ModuleResolution msg) -> Runner.contains "outermost instance head: Second" msg;
        _ -> False
      });
    -- Paired unconstrained control proving shared-haskell-v1 specifically rejects default method bodies.
    let {
      sharedPlainNoDefault = prologue ++ "module SharedPlainOk where\nclass SharedPlain a where\n  plainOp :: a -> a\n";
      sharedPlainWithDefault = sharedPlainNoDefault ++ "  plainOp x = x\n"
    };
    check "shared-haskell-v1 accepts unconstrained class signature and rejects its default body specifically"
      (isRight (P.parseModule "SharedPlainOk.hs" sharedPlainNoDefault) &&
       case P.parseModule "SharedPlainBad.hs" sharedPlainWithDefault of {
         Left err -> Runner.contains "mlf-haskell-v1 frontend declarations are outside shared-haskell-v1" err;
         Right _ -> False
       })
  };
  frontendRepairChecks :: IO ();
  frontendRepairChecks = do {
    frontendRepairSignatureChecks;
    frontendRepairFieldChecks;
    frontendRepairSourceClassChecks;
    frontendKindInferenceChecks;
    frontendConstrainedMethodChecks;
    putStrLn "shared frontend: declaration provenance and declared forall field checks passed"
  };
  recursiveInferenceChecks :: IO ();
  recursiveInferenceChecks = do { recursiveProgramChecks; recursiveDeclarationChecks };
  recursiveProgramChecks :: IO ();
  recursiveProgramChecks = do {
    recursiveRight "recursive class demand planner" ClassDemandTests.checkAll;
    recursiveAccepted "ordinary unsigned factorial"
      "let { fact n = if eqInt n 0 then 1 else mulInt n (fact (subInt n 1)) } in fact"
      (XArrow recursiveInt recursiveInt);
    let {
      evenDefinition = "even n = if eqInt n 0 then True else odd (subInt n 1)";
      oddDefinition = "odd n = if eqInt n 0 then False else even (subInt n 1)"
    };
    mutual <- recursiveAccepted "mutual unsigned even odd"
      ("let { " ++ (evenDefinition ++ ("; " ++ (oddDefinition ++ " } in even"))))
      (XArrow recursiveInt recursiveBool);
    recursiveOrder "mutual source order retains one runtime knot"
      ["even", "odd"] mutual;
    reordered <- recursiveAccepted "mutual declaration reordering"
      ("let { " ++ (oddDefinition ++ ("; " ++ (evenDefinition ++ " } in even"))))
      (XArrow recursiveInt recursiveBool);
    recursiveOrder "reordered source retains one runtime knot"
      ["even", "odd"] reordered;
    recursiveAccepted "recursive identity generalized export"
      "let { f x = if True then x else f x } in f" recursiveIdentity;
    recursiveAccepted "recursive higher rank parameter annotation"
      "let { f = \\(g :: forall a. a -> a) -> \\n -> if eqInt n 0 then let { x :: Int; x = g 1 } in (g True :: Bool) else f g (subInt n 1) } in f"
      (XArrow recursiveIdentity (XArrow recursiveInt recursiveBool));
    recursiveRejected "recursive unannotated parameter stays monomorphic"
      "let { f = \\g -> \\n -> if eqInt n 0 then let { x :: Int; x = g 1 } in (g True :: Bool) else f g (subInt n 1) } in f"
      "type constructor mismatch";
    recursiveAccepted "recursive export used at Int and Bool"
      "let { f x = if True then x else f x } in let { n :: Int; n = f 1 } in (f True :: Bool)"
      recursiveBool;
    recursiveAccepted "mutual SCC generalized only after solving"
      "let { f x = if True then x else g x; g y = f y } in let { n :: Int; n = f 1 } in (g True :: Bool)"
      recursiveBool;
    recursiveAccepted "mutual SCC exports independent instances"
      "let { f x = if True then x else g x; g y = f y } in let { n :: Int; n = g 1 } in (f True :: Bool)"
      recursiveBool;
    mixed <- recursiveAccepted "mixed signed polymorphic cycle"
      "let { f :: forall a. a -> a; f x = g x; g x = f x } in let { n :: Int; n = f 1 } in (g True :: Bool)"
      recursiveBool;
    recursiveOrder "mixed signed source order retains one runtime knot"
      ["f", "g"] mixed;
    recursiveAccepted "mixed signed cycle exports unsigned polymorphism"
      "let { g x = f x; f :: forall a. a -> a; f x = g x } in g"
      recursiveIdentity;
    let {
      nest = "data Nest a = Tip a | Step (Nest (Nest a)); ";
      depth = "depth n = case n of { Tip x -> 0; Step ns -> addInt 1 (depth ns) }"
    };
    recursiveAccepted "signed Nest polymorphic recursion preserved"
      (nest ++ ("let { depth :: forall a. Nest a -> Int; " ++ (depth ++ " } in depth")))
      (XForall (XTyVar 0) XBot
        (XArrow (XCon "Nest" [XVar (XTyVar 0)]) recursiveInt));
    recursiveRejected "unsigned Nest polymorphic recursion rejected"
      (nest ++ ("let { " ++ (depth ++ " } in depth"))) "cyclic structure/binding dependencies";
    recursiveAccepted "nonrecursive capture still generalizes independent argument"
      "\\z -> let f = \\n -> z in let i = f 0 in f True" recursiveIdentity;
    recursiveRejected "nonrecursive capture cannot generalize environment"
      "\\z -> let f = \\n -> z in let { i :: Int; i = f 0 } in (f True :: Bool)"
      "type constructor mismatch";
    recursiveAccepted "recursive entire root remains environment owned"
      "\\z -> let { f = if True then z else f } in f" recursiveIdentity;
    recursiveRejected "recursive entire root cannot generalize environment"
      "\\z -> let { f = if True then z else f } in let { i :: Int; i = f } in (f :: Bool)"
      "type constructor mismatch";
    recursiveAccepted "recursive capture generalizes independent argument"
      "\\z -> let { f n y = if eqInt n 0 then z else f (subInt n 1) y } in let i = f 0 True in f 1 0"
      recursiveIdentity;
    recursiveRejected "recursive capture cannot generalize environment"
      "\\z -> let { f n = if eqInt n 0 then z else f (subInt n 1) } in let { i :: Int; i = f 0 } in (f 1 :: Bool)"
      "type constructor mismatch";
    recursiveAccepted "mutual capture preserves environment sharing"
      "\\z -> let { f n = if eqInt n 0 then g n else f (subInt n 1); g n = if eqInt n 0 then z else f (subInt n 1) } in f 1"
      recursiveIdentity;
    recursiveRejected "indirect recursive capture cannot generalize environment"
      "\\z -> let { f n = if eqInt n 0 then g n else f (subInt n 1); g n = if eqInt n 0 then z else f (subInt n 1) } in let { i :: Int; i = f 0 } in (g 1 :: Bool)"
      "type constructor mismatch";
    recursiveRejected "recursive self application occurs check"
      "let { f x = f f } in f" "cyclic structure/binding dependencies";
    recursiveRejected "recursive shared uses conflict at Int and Bool"
      "let { f x = if True then x else let { n :: Int; n = f 1 } in (f True :: Bool) } in f"
      "type constructor mismatch";
    recursiveRejected "mutual SCC cannot generalize early"
      "let { f x = if True then x else g x; g y = let { n :: Int; n = f 1 } in (f True :: Bool) } in f"
      "type constructor mismatch";
    recursiveRejected "mixed signed universal contract still checked"
      "let { f :: forall a. a -> a; f x = g x; g y = if True then 1 else f y } in f"
      "type constructor mismatch: Skolem";
    recursiveAccepted "nested group captures outer recursive binder"
      "let { f n = let { g m = if eqInt m 0 then f 0 else g (subInt m 1) } in if eqInt n 0 then 0 else g (subInt n 1) } in f"
      (XArrow recursiveInt recursiveInt);
    recursiveAccepted "peer only variables retain recursive evidence scope"
      "let { f x y = if g x then y else f x y; g x = let k = f x in True } in let { b :: Bool; b = f 0 True } in let { n :: Int; n = f True 0 } in g 0"
      recursiveBool;
    -- Both wants are concrete, but belong to distinct instances of one class.
    -- This does not ask the unsigned SCC to invent a generalized dictionary API.
    recursiveAccepted "recursive concrete class wants retain distinct instances"
      ("class Inspect a where { inspect :: a -> Bool }; " ++
       "instance Inspect Int where { inspect = \\x -> True }; " ++
       "instance Inspect Bool where { inspect = \\x -> x }; " ++
       "let { f n = if eqInt n 0 then inspect n else if inspect True then f (subInt n 1) else False } in f")
      (XArrow recursiveInt recursiveBool);
    let {
      divergentModules = M.fromList compareString
        [ ("A", ("A.emlf", "module A where\nimport qualified B\nf x = B.g x\n"))
        , ("B", ("B.emlf", "module B where\nimport qualified A\ng x = A.f x\n"))
        ];
      identityModules = M.fromList compareString
        [ ("A", ("A.emlf", "module A where\nimport qualified B\nf x = if True then x else B.g x\n"))
        , ("B", ("B.emlf", "module B where\nimport qualified A\ng x = A.f x\n"))
        ]
    };
    -- This original source diverges. Compile and check it, never evaluate it.
    recursiveModulesAccepted "cross module unsigned divergent cycle type only"
      divergentModules "module Main where\nimport A\nmain = f 0\n" XBot;
    recursiveModulesAccepted "cross module unsigned identity generalized export"
      identityModules "module Main where\nimport A\nmain = f\n" recursiveIdentity;
    recursiveModulesAccepted "cross module unsigned exports used at Int and Bool"
      identityModules
      "module Main where\nimport A\nmain = let { n :: Int; n = f 1 } in (f True :: Bool)\n" recursiveBool;
    let {
      transitiveInstances = M.fromList compareString
        [ ("Inspect", ("Inspect.emlf", "module Inspect where\nclass Inspect a where { inspect :: a -> Bool }\n"))
        , ("Instances", ("Instances.emlf", "module Instances () where\nimport Inspect\ninstance Inspect Int where { inspect = \\x -> True }\n"))
        , ("Bridge", ("Bridge.emlf", "module Bridge () where\nimport Instances ()\n"))
        , ("A", ("A.emlf", "module A (f) where\nimport Inspect\nimport Bridge ()\nimport qualified B\nf n = if eqInt n 0 then inspect n else B.g (subInt n 1)\n"))
        , ("B", ("B.emlf", "module B (g) where\nimport qualified A\ng n = A.f n\n"))
        ]
    };
    recursiveModulesAccepted "cross module unsigned recursion sees transitive defining instance"
      transitiveInstances "module Main where\nimport A\nmain = f 1\n" recursiveBool;
    recursiveDictionaryScopeControl;
    qualifiedRecursiveChecks;
    recursiveProjectionChecks
  };
  recursiveDeclarationChecks :: IO ();
  recursiveDeclarationChecks = do {
    frontendRepairChecks;
    let {
      f = XName 1 "f";
      x = XName 2 "x";
      malformed = XLetRec
        [(f, XArrow recursiveInt recursiveInt, XAbs x recursiveInt (XBoolTerm True))] (XVarTerm f)
    };
    check "current checker rejects recursive RHS type mismatch" (isLeft (Check.checkClosed malformed));
    check "independent checker rejects recursive RHS type mismatch" (isLeft (Independent.checkClosed malformed));
    putStrLn "shared frontend: recursive inference checks passed"
  };
  -- Compare maintained parser trees, using explicit braces as the layout
  -- oracle. Only call-site positions are erased for these value-only cases;
  -- signatures, binding order, shadowing and recursive groups stay exact.
  layoutValueModule (SourceModule file name exports imports ds cs instances values body syntax frontend) =
    SourceModule file name exports imports ds cs instances
      (map (\(n, a, e) -> (n, a, Classes.eraseCallSites e)) values)
      body syntax frontend;
  sameLayout left right = case (parse left, parse right) of {
    (Right a, Right b) -> SourceEquality.eqSourceModule (layoutValueModule a) (layoutValueModule b);
    _ -> False
  };
  formatterChecks :: IO ();
  formatterChecks = do {
      check "inline shared let" (accept "main = let x = 1 in x");
      check "inline shared let forward scope" (sameLayout "main = let x = y; y = 3 in x" "main = let { x = y; y = 3 } in x");
      check "multiline shared let forward scope"
        (sameLayout "main =\n  let x = y\n      y = 3\n   in x" "main = let { x = y; y = 3 } in x");
      check "inline nested let shadowing"
        (sameLayout "main = let x = 1 in let x = 2; y = x in y" "main = let { x = 1 } in let { x = 2; y = x } in y");
      check "implicit inline do" (accept "main = do ioReturn 1");
      check "implicit inline case" (sameLayout "main = case True of True -> 1; False -> 2" "main = case True of { True -> 1; False -> 2 }");
      check "inline case before next declaration"
        (sameLayout "f b = case b of True -> 1; False -> 2\nmain = f False" "f b = case b of { True -> 1; False -> 2 }\nmain = f False");
      check "case scrutinee closes implicit nested case"
        (sameLayout "main = case case True of True -> False; False -> True of True -> 1; False -> 2" "main = case case True of { True -> False; False -> True } of { True -> 1; False -> 2 }");
      check "case scrutinee closes implicit do"
        (accept "main = case do ioReturn 1 of value -> value");
      check "inline case closes at parenthesis"
        (sameLayout "f a b = a + b\nmain = f (case True of True -> 1; False -> 2) 3" "f a b = a + b\nmain = f (case True of { True -> 1; False -> 2 }) 3");
      check "inline case closes at collection comma"
        (sameLayout "main = [case True of True -> 1; False -> 2, 3]" "main = [case True of { True -> 1; False -> 2 }, 3]");
      check "inline do closes at else"
        (accept "main = if True then do ioReturn 1; ioReturn 2 else do ioReturn 3; ioReturn 4");
      check "inline do explicit let group"
        (accept "main = do let { x = y; y = 3 }; ioReturn x");
      check "multiline do implicit let group"
        (accept "main = do\n  let x = y\n      y = 3\n  ioReturn x");
      check "formatter split prologue and relocated marker"
        (isRight (P.parseModule "Example.hs"
          ("{-# LANGUAGE FlexibleContexts #-}\n{-# LANGUAGE FlexibleInstances #-}\n{-# LANGUAGE KindSignatures #-}\n{-# LANGUAGE MultiParamTypeClasses #-}\n{-# LANGUAGE OverloadedStrings #-}\n{-# LANGUAGE RankNTypes #-}\n-- mlf:syntax shared-haskell-v1\n{-# LANGUAGE NoImplicitPrelude #-}\n{-# LANGUAGE NoMonomorphismRestriction #-}\nmodule Example where\nmain = 1\n")));
      check "same-indent of after do rejected"
        (reject "main = case do ioReturn 1; ioReturn 2\nof x -> x");
      check "same-indent of after case rejected"
        (reject "main = case case True of True -> 1; False -> 2\nof x -> x");
      check "same-indent in after case rejected"
        (reject "main = let x = case True of True -> 1; False -> 2\nin x");
      check "formatter retains legacy sequential scope" legacyScope;
      check "formatter same-indent RHS rejected" (reject "main =\n1");
      check "formatter same-indent operator rejected" (reject "main = 1 +\n2");
      check "formatter retains explicit boundary rejection" (reject "main = do { ioReturn 1; do\n  ioReturn 2 }")
  };
  -- Compare the new partial checker with the retained general solver, then
  -- ask the frozen target checker independently. Binder IDs may differ, so
  -- erasure equality follows lexical binding rather than printed hints.
  -- The general elaborator emits identity coercions and aliases. Compare
  -- erasures modulo only those two administrative laws, not arbitrary beta
  -- reduction or an optimizer supplied by the candidate.
  monomorphicAdministrative names term = case term of {
    IR.CVar name -> IR.CVar (M.findWithDefault X.compareName name name names);
    IR.CLam name rep body -> IR.CLam name rep (monomorphicAdministrative (M.delete X.compareName name names) body);
    IR.CApp function argument -> let { f = monomorphicAdministrative names function;
      a = monomorphicAdministrative names argument } in case f of {
        IR.CLam x _ (IR.CVar y) -> if X.equalName x y then a else IR.CApp f a;
        _ -> IR.CApp f a
      };
    IR.CLet name rep rhs body -> case monomorphicAdministrative names rhs of {
      IR.CVar original -> monomorphicAdministrative (M.insert X.compareName name original names) body;
      value -> IR.CLet name rep value (monomorphicAdministrative (M.delete X.compareName name names) body)
    };
    IR.CLetRec bindings body -> let {
      scope = foldl (\env (name, _, _) -> M.delete X.compareName name env) names bindings
    } in IR.mkLetRec (map (\(name, rep, rhs) -> (name, rep, monomorphicAdministrative scope rhs)) bindings)
      (monomorphicAdministrative scope body);
    IR.CCase subject mb rep alternatives -> let {
      base = maybe names (\n -> M.delete X.compareName n names) mb
    } in IR.CCase (monomorphicAdministrative names subject) mb rep
      (map (\(IR.CoreAlt pattern body) -> let {
        scope = foldl (\env name -> M.delete X.compareName name env) base (X.patternNames pattern)
      } in IR.CoreAlt pattern (monomorphicAdministrative scope body)) alternatives);
    _ -> term
  };
  monomorphicErasure names left right = case (left, right) of {
    (IR.CVar a, IR.CVar b) -> case M.lookup X.compareName a names of {
      Just actual -> X.equalName actual b; Nothing -> False
    };
    (IR.CLam a _ body, IR.CLam b _ other) ->
      monomorphicErasure (M.insert X.compareName a b names) body other;
    (IR.CApp f a, IR.CApp g b) -> monomorphicErasure names f g && monomorphicErasure names a b;
    (IR.CLet a _ value body, IR.CLet b _ other rest) -> monomorphicErasure names value other &&
      monomorphicErasure (M.insert X.compareName a b names) body rest;
    (IR.CLetRec xs body, IR.CLetRec ys rest) ->
      length xs == length ys && let {
        scope = foldl (\env ((a, _, _), (b, _, _)) -> M.insert X.compareName a b env) names (zip xs ys)
      } in all (\((_, _, a), (_, _, b)) -> monomorphicErasure scope a b) (zip xs ys) &&
        monomorphicErasure scope body rest;
    (IR.CCase subject mb1 _ alternatives, IR.CCase other mb2 _ branches) ->
      monomorphicErasure names subject other &&
      (case (mb1, mb2) of {
        (Nothing, Nothing) ->
          eqList (\(IR.CoreAlt pattern body) (IR.CoreAlt target result) ->
            case erasurePatternScope names pattern target of {
              Just scope -> monomorphicErasure scope body result;
              Nothing -> False
            }) alternatives branches;
        (Just a, Just b) ->
          let { base = M.insert X.compareName a b names } in
          eqList (\(IR.CoreAlt pattern body) (IR.CoreAlt target result) ->
            case erasurePatternScope base pattern target of {
              Just scope -> monomorphicErasure scope body result;
              Nothing -> False
            }) alternatives branches;
        _ -> False
      });
    _ -> X.equalErased left right
  };
  erasurePatternScope names left right = let {
    binder env pair = case pair of {
      (Nothing, Nothing) -> Just env;
      (Just a, Just b) -> Just (M.insert X.compareName a b env);
      _ -> Nothing
    };
    fields env a b = case (a, b) of {
      ([], []) -> Just env;
      (x : xs, y : ys) -> case binder env (x, y) of {
        Just scope -> fields scope xs ys;
        Nothing -> Nothing
      };
      _ -> Nothing
    }
  } in case (left, right) of {
    (XConstructorPattern a xs, XConstructorPattern b ys) ->
      if eqString a b then fields names xs ys else Nothing;
    (XDefaultPattern a, XDefaultPattern b) -> binder names (a, b);
    _ -> Nothing
  };
  monomorphicGroupCase = inferenceGroupCase Inference.monomorphicIndexed;
  groundGroupCase = inferenceGroupCase Inference.groundIndexed;
  inferenceGroupCase route label expectedFast parameters members =
    inferenceGroupCaseWithData route label expectedFast [] parameters members;
  inferenceGroupCaseWithData route label expectedFast datatypes parameters members = do {
    prepared <- recursiveRight label (Inference.prepareIndexedGroup parameters datatypes members);
    let { candidate = route parameters members (snd prepared) };
    check (label ++ " route") (isRight candidate == expectedFast);
    ordinary <- recursiveRight (label ++ " ordinary")
      (Inference.finishOpenGroup (fst prepared) (map snd members) (snd prepared));
    actual <- recursiveRight (label ++ " indexed")
      (Inference.compileOpenGroupIndexed "control" parameters datatypes members);
    let { a = Open.closedTerm actual; b = Open.closedTerm ordinary };
    check (label ++ " erasure") (monomorphicErasure M.empty (monomorphicAdministrative M.empty (X.erase a))
      (monomorphicAdministrative M.empty (X.erase b)));
    check (label ++ " exported type")
      (eqList (\(n, ty) (m, other) -> eqString (X.nameHint n) (X.nameHint m) && XT.alphaEq ty other)
        (Open.bindings actual) (Open.bindings ordinary));
    actualType <- recursiveRight (label ++ " frozen target") (Independent.checkClosed a);
    ordinaryType <- recursiveRight (label ++ " ordinary frozen target") (Independent.checkClosed b);
    check (label ++ " independent type") (XT.alphaEq actualType ordinaryType)
  };
  templateGroupChecks = do {
    let { a = XTyVar 100; ty = XForall a XBot
          (XArrow (XArrow (XVar a) (XVar a)) (XArrow (XVar a) (XVar a)));
      parameters = \identity name scheme -> [(Index.fromInt identity, name, scheme)];
      member = \foreignId owner stepId argId name -> [(Index.fromInt owner, (name, Nothing, SDeclScope [Index.fromInt stepId] (SLam "step" Nothing
          (SDeclScope [Index.fromInt argId] (SLam "value" Nothing
            (SApp (SGlobal (Index.fromInt stepId) "step")
              (SApp (SApp (SGlobal (Index.fromInt foreignId) "wrong hint")
                (SGlobal (Index.fromInt stepId) "step")) (SGlobal (Index.fromInt argId) "value"))))))))];
      ps = parameters 3 "previous" ty;
      first = member 3 10 11 12 "first";
      second = member 23 30 31 32 "second" };
    installed <- recursiveRight "template initial inference"
      (CrateGraph.compileIndexedMemo "context" M.empty "first" ps [] first);
    check "checked polymorphic template is retained" (M.size (snd installed) == 1);
    repeated <- recursiveRight "template renamed inference"
      (CrateGraph.compileIndexedMemo "context" (snd installed) "second"
        (parameters 23 "otherPrevious" ty) [] second);
    check "alpha-equivalent dependency and owner use one template" (M.size (snd repeated) == 1);
    inferenceGroupCase (\inputs members _ -> mapEither fst
        (CrateGraph.compileIndexedMemo "context" (snd installed) "second" inputs [] members))
      "reused polymorphic template" True (parameters 23 "otherPrevious" ty) second;
    key <- recursiveRight "template source key" (CrateGraph.inferenceTemplateKey "context" ps first);
    let { b = XTyVar 200;
      alpha = XForall b XBot (XArrow (XArrow (XVar b) (XVar b)) (XArrow (XVar b) (XVar b)));
      bounded = XForall a (XCon "Int" [])
        (XArrow (XArrow (XVar a) (XVar a)) (XArrow (XVar a) (XVar a)));
      application = XForall a XBot (XForall b XBot
        (XArrow (XArrow (XVar a) (XVar b)) (XArrow (XVar a) (XVar b))));
      different label context inputs members = do {
        other <- recursiveRight label (CrateGraph.inferenceTemplateKey context inputs members);
        check label (not (eqString key other))
      } };
    renamedKey <- recursiveRight "template alpha-renamed key"
      (CrateGraph.inferenceTemplateKey "context" (parameters 23 "otherPrevious" alpha) second);
    check "template alpha-renaming preserves the key" (eqString key renamedKey);
    different "template includes datatype context" "other-context" ps first;
    different "template includes quantified bounds" "context" (parameters 3 "previous" bounded) first;
    check "unsupported bounded dependency is not accepted through an older template"
      (isLeft (Inference.compileOpenGroupIndexed "bounded" (parameters 3 "previous" bounded) [] first) &&
       isLeft (CrateGraph.compileIndexedMemo "context" (snd installed) "bounded"
         (parameters 3 "previous" bounded) [] first));
    inferenceGroupCase (\inputs members _ -> mapEither fst
        (CrateGraph.compileIndexedMemo "context" (snd installed) "application" inputs [] members))
      "changed dependency scheme is inferred again" True (parameters 3 "previous" application) first;
    let { two = append ps (parameters 4 "spare" ty) };
    leftKey <- recursiveRight "first dependency position" (CrateGraph.inferenceTemplateKey "context" two first);
    rightKey <- recursiveRight "second dependency position"
      (CrateGraph.inferenceTemplateKey "context" two (member 4 10 11 12 "first"));
    check "template distinguishes equally typed dependencies" (not (eqString leftKey rightKey));
    check "template rejects unresolved identities"
      (isLeft (CrateGraph.inferenceTemplateKey "context" ps (member 99 10 11 12 "first")));
    check "template rejects binder identity capture"
      (isLeft (CrateGraph.inferenceTemplateKey "context" ps (member 3 10 3 12 "first")));
    check "template rejects recursive ownership"
      (isLeft (CrateGraph.inferenceTemplateKey "context" ps (member 10 10 11 12 "first")));
    let { full = M.fromList compareString (map (\i -> (showInt i, fst installed)) (range 1 64)) };
    limited <- recursiveRight "bounded template inventory"
      (CrateGraph.compileIndexedMemo "context" full "second" (parameters 23 "otherPrevious" ty) [] second);
    check "template inventory stays bounded" (M.size (snd limited) == 64)
  };
  checkedGroundUses = do {
    let { a = XTyVar 41; x = XName 10 "poly"; t = XVar a;
      use target = XTypeApp (XVarTerm x) (XThen (XInner (XBottom target)) XElim);
      scope signature = XEnv M.empty (M.singleton x signature);
      same = XForall a XBot (XArrow t t); alwaysBool = XForall a XBot (XArrow t recursiveBool);
      repeated = XApp (use recursiveInt) (XApp (use recursiveInt) (XIntTerm 7));
      compare label signature term expected = do {
        recursiveCheckedType label expected (Check.inferIn Data.emptyDataEnv (scope signature) term);
        recursiveCheckedType (label ++ " independent") expected (Independent.inferIn Data.emptyDataEnv (scope signature) term)
      }
    };
    compare "repeated ground instantiation" same repeated recursiveInt;
    compare "same binder identity with a different scheme" alwaysBool (use recursiveInt) (XArrow recursiveInt recursiveBool);
    compare "same binder with another type argument" same (use recursiveBool) (XArrow recursiveBool recursiveBool);
    let { b = XTyVar 42; outer = XForall a XBot; inner = XForall b XBot };
    compare "ground substitution through a dependent inner bound"
      (outer (inner (XForall a t (XArrow t (XVar b))))) (use recursiveInt)
      (inner (XForall a recursiveInt (XArrow t (XVar b))));
    compare "a shadowing bottom binder retains its occurrences"
      (outer (inner (outer (XArrow t (XVar b))))) (use recursiveInt)
      (inner (outer (XArrow t (XVar b))));
    let { raw = XApply (XCon "Wrap" []) recursiveInt;
      ds = Data.withKinds [("Wrap", KArrow Star Star)] };
    check "an unused quantifier preserves the original application in its body"
      (case Check.checkComputationIn ds M.empty XElim (XForall a recursiveInt (inner raw)) of {
        Right (XForall _ XBot (XApply (XCon name []) _)) -> eqString name "Wrap"; _ -> False
      });
    let { open = XEnv (M.singleton b XBot) (M.singleton x (outer (inner (XArrow t (XVar b)))));
      expected = XForall a XBot (XArrow (XVar b) t) };
    recursiveCheckedType "open type argument avoids capture" expected
      (Check.inferIn Data.emptyDataEnv open (use (XVar b)));
    check "ground instantiation on a monomorphic variable still fails"
      (case Check.inferIn Data.emptyDataEnv (scope recursiveInt) (use recursiveInt) of {
        Left reason -> eqString reason "Inst-Inner requires a forall source"; Right _ -> False
      })
  };
  groundGroupChecks = do {
    checkedGroundUses;
    groundAliasChecks;
    groundRecursiveChecks;
    groundRecursiveSourceRoutes;
    groundCaseEvidenceCheck;
    groundLocalEvidenceChecks;
    let { a = XTyVar 100; b = XTyVar 101; c = XTyVar 102;
      xa = XVar a; xb = XVar b; xc = XVar c;
      int = SCon "Int" []; arrow = SArrow int int;
      identity = XForall a XBot (XArrow xa xa);
      constant = XForall a XBot (XForall b (XForall c XBot (XArrow xc xa)) (XArrow xa xb));
      apply = XForall a XBot (XForall b XBot (XArrow (XArrow xa xb) (XArrow xa xb)));
      composeTy = XForall a XBot (XForall b XBot
        (XForall c (XForall (XTyVar 103) XBot
          (XArrow (XArrow (XVar (XTyVar 103)) xa) (XArrow (XVar (XTyVar 103)) xb)))
          (XArrow (XArrow xa xb) xc)));
      parameter = \ty -> [(Index.fromInt 3, "poly", ty)];
      use = SGlobal (Index.fromInt 3) "wrong-hint";
      localIdentity = SLam "v" Nothing (SVar "v");
      row = \ty body -> [(Index.fromInt 10, ("function", Just (SAnnotation [] ty), body))];
      conditional = \p yes no -> SApp (SApp (SApp (SPrimitive PIfThenElse) p) yes) no };
    let { ps = parameter identity; typed = row arrow (SLam "x" Nothing (SApp use (SVar "x"))) };
    direct <- recursiveRight "direct unary import" (Inference.signedApplicationGroup ps [] typed);
    elaborated <- recursiveRight "elaborated unary import" (Inference.compileElaboratedGroup ps [] typed);
    check "direct unary import preserves the checked term"
      (eqString (Open.fingerprint direct) (Open.fingerprint elaborated));
    recursiveRight "frozen unary import" (Independent.checkClosed (Open.closedTerm direct));
    check "bounded import requires full elaboration"
      (isLeft (Inference.signedApplicationGroup (parameter constant) [] typed));
    let { applied = XApply xa xb;
      higher = XForall a (XBotKind (KArrow Star Star)) (XForall b XBot (XArrow applied applied));
      unsigned value = [(Index.fromInt 10, ("result", Nothing, value))];
      box = [DataDecl "Cell" ["a"] [ConstructorDecl "Cell" [Parameter "a"]]];
      viaHigher = inferenceGroupCaseWithData (Inference.unsignedGroundIndexedIn Nothing) };
    viaHigher "unsigned higher-kinded application" True box (parameter higher)
      (unsigned (SApp use (SApp (SConstructor "Cell") (SIntLit 7))));
    viaHigher "unsolved higher-kinded parameter retains principal type" False box (parameter higher)
      (unsigned (SLam "x" Nothing (SApp use (SVar "x"))));
    let { cell = XCon "Cell" [xa];
      result = XForall c XBot (XArrow xc xa);
      selector = XForall a XBot (XForall b result (XArrow cell (XArrow recursiveInt xb)));
      project = SApp (SApp use (SApp (SConstructor "Cell") (SIntLit 8))) (SIntLit 0) };
    viaHigher "selector result depends on an earlier parameter" True box (parameter selector)
      (unsigned (SApp project (SBoolLit True)));
    let { selectInt = XArrow (XCon "Cell" [recursiveInt]) (XArrow recursiveInt (XArrow recursiveBool recursiveInt));
          consumer = (Index.fromInt 4, "consume", XArrow selectInt recursiveInt);
          feed = SApp (SGlobal (Index.fromInt 4) "consume") use };
    viaHigher "a higher-order argument determines every selector variable" True box
      (consumer : parameter selector) (unsigned feed);
    viaHigher "bare selector without a closed demand retains its scheme" False box
      (parameter selector) (unsigned use);
    check "result variable in a selector argument prevents elimination"
      (isNothing (Inference.groundBoundArrow b result (XArrow (XCon "Cell" [xb]) xb)));
    let { shadowedDomain = XForall b XBot (XArrow xb xb);
          boundOccDomain = XForall b (XCon "Cell" [xb]) (XArrow recursiveInt recursiveInt);
          freeUnderOther = XForall c XBot (XArrow xb xc) };
    check "forall binder shadows itself in body for result elimination"
      (case Inference.groundBoundArrow b result (XArrow shadowedDomain xb) of {
        Just actual -> XT.alphaEq actual (XArrow shadowedDomain result);
        Nothing -> False
      });
    check "forall binder remains free in its own bound for result elimination"
      (isNothing (Inference.groundBoundArrow b result (XArrow boundOccDomain xb)));
    check "distinct forall binder leaves result variable free in body"
      (isNothing (Inference.groundBoundArrow b result (XArrow freeUnderOther xb)));
    let { consumePartial = (Index.fromInt 4, "consumePartial",
            XArrow (XArrow recursiveInt (XArrow recursiveBool recursiveInt)) recursiveInt);
          partialUse = SApp (SGlobal (Index.fromInt 4) "consumePartial")
            (SApp use (SApp (SConstructor "Cell") (SIntLit 8))) };
    viaHigher "under-applied selector declines direct path to ordinary ground use" True box
      (consumePartial : parameter selector) (unsigned partialUse);
    let { overAppliedSelector = SApp (SApp (SApp (SApp use (SApp (SConstructor "Cell") localIdentity))
            (SIntLit 0)) (SBoolLit True)) (SIntLit 7) };
    viaHigher "over-applied selector stays on direct ground path" True box
      (parameter selector) (unsigned overAppliedSelector);
    let { dictData = [DataDecl "Dict" ["a"] [ConstructorDecl "Dict" [Parameter "a"]]];
          dictTy = XCon "Dict" [xa];
          nestId = XForall a XBot (XArrow dictTy (XForall b XBot (XArrow xb xb)));
          dictInt = XCon "Dict" [recursiveInt];
          nestParams = [(Index.fromInt 4, "dictInt", dictInt), (Index.fromInt 3, "nestId", nestId)];
          overAppliedNested = SApp (SApp (SApp (SGlobal (Index.fromInt 3) "nestId")
            (SGlobal (Index.fromInt 4) "dictInt")) localIdentity) (SIntLit 7) };
    inferenceGroupCaseWithData Inference.groundIndexed
      "over-applied nested scheme stays on direct ground path" True dictData nestParams
      (row int overAppliedNested);
    let { badNested = XForall a XBot (XArrow xa (XForall b (XCon "Int" []) (XArrow xb xb)));
          badNestedUse = row int (SApp (SApp use (SIntLit 1)) (SIntLit 2)) };
    badNestedPrepared <- recursiveRight "nested non-result bound preparation"
      (Inference.prepareIndexedGroup (parameter badNested) [] badNestedUse);
    check "nested scheme with non-result bound declines direct path"
      (isLeft (Inference.groundIndexed (parameter badNested) badNestedUse (snd badNestedPrepared)));
    check "ordinary solver rejects nested non-result bound"
      (isLeft (Inference.finishOpenGroup (fst badNestedPrepared) (map snd badNestedUse) (snd badNestedPrepared)));
    check "combined route rejects nested non-result bound"
      (isLeft (Inference.compileOpenGroupIndexed "control" (parameter badNested) [] badNestedUse));
    let { seqMethod = XForall a XBot (XArrow dictTy (XForall b XBot (XForall c XBot (XArrow xb (XArrow xc xc)))));
          nestSeq n tail = if n == 0 then tail
            else SApp (SApp (SApp (SGlobal (Index.fromInt 3) "seqMethod") (SGlobal (Index.fromInt 4) "dictInt"))
              (SIntLit 0)) (nestSeq (n - 1) tail);
          seqLeaf = SLet "id" localIdentity (SApp (SVar "id") (SIntLit 7)) };
    inferenceGroupCaseWithData Inference.groundIndexed
      "deep nested chain fallback stays linear" False dictData
      [(Index.fromInt 4, "dictInt", dictInt), (Index.fromInt 3, "seqMethod", seqMethod)]
      (row int (nestSeq 28 seqLeaf));
    boxEnv <- recursiveRight "direct precheck box data" (Open.environmentUsing Nothing box);
    dictEnv <- recursiveRight "direct precheck dict data" (Open.environmentUsing Nothing dictData);
    let { directCtx ds = Inference.GroundContext Inference.GroundSingleUseLets ds [];
          directState = Inference.GroundState 0 IM.empty IM.empty 10;
          selectorBinding = Inference.GroundPrincipalSelector (XName 3 "poly") selector 3;
          selectorGlobals = M.singleton 3 selectorBinding;
          badNestedGlobals = M.singleton 3 (Inference.GroundImport (XName 3 "poly") badNested);
          higherDomain = XForall a XBot (XArrow (XForall b XBot (XArrow xb xb)) (XForall c XBot (XArrow xc xc)));
          higherDomainGlobals = M.singleton 3 (Inference.GroundImport (XName 3 "poly") higherDomain);
          nestGlobals = M.fromList compareInt
            [(3, Inference.GroundImport (XName 3 "nestId") nestId),
             (4, Inference.GroundImport (XName 4 "dictInt") dictInt)];
          seqGlobals = M.fromList compareInt
            [(3, Inference.GroundImport (XName 3 "seqMethod") seqMethod),
             (4, Inference.GroundImport (XName 4 "dictInt") dictInt)];
          returnsInt answer = case answer of {
            Just (Right (_, ty, solved)) -> case Inference.groundClosed solved ty of {
              Right closed -> XT.alphaEq closed recursiveInt;
              Left _ -> False
            };
            _ -> False
          };
          isDirectLeft answer = case answer of { Just (Left _) -> True; _ -> False } };
    check "direct precheck declines under-applied selector with Nothing"
      (isNothing (Inference.groundImportedApplication (directCtx (Open.dataEnvironment boxEnv))
        selectorGlobals M.empty directState (SApp use (SApp (SConstructor "Cell") (SIntLit 8)))));
    check "direct precheck declines nested non-result bound with Nothing"
      (isNothing (Inference.groundImportedApplication (directCtx Data.emptyDataEnv)
        badNestedGlobals M.empty directState (SApp (SApp use (SIntLit 1)) (SIntLit 2))));
    check "direct precheck declines higher-rank-domain nested scheme with Nothing"
      (isNothing (Inference.groundImportedApplication (directCtx Data.emptyDataEnv)
        higherDomainGlobals M.empty directState (SApp (SApp use localIdentity) (SIntLit 7))));
    check "direct precheck accepts over-applied selector with Just Right"
      (returnsInt (Inference.groundImportedApplication (directCtx (Open.dataEnvironment boxEnv))
        selectorGlobals M.empty directState overAppliedSelector));
    check "direct precheck accepts over-applied nested scheme with Just Right"
      (returnsInt (Inference.groundImportedApplication (directCtx (Open.dataEnvironment dictEnv))
        nestGlobals M.empty directState overAppliedNested));
    check "direct precheck propagates committed selector argument error with Just Left"
      (isDirectLeft (Inference.groundImportedApplication (directCtx (Open.dataEnvironment boxEnv))
        selectorGlobals M.empty directState (SApp (SApp (SApp use (SIntLit 0)) (SIntLit 0)) (SBoolLit True))));
    check "direct precheck propagates committed continuation failure with Just Left"
      (isDirectLeft (Inference.groundImportedApplication
        (Inference.GroundContext Inference.GroundMonomorphicLets (Open.dataEnvironment dictEnv) [])
        seqGlobals M.empty directState (nestSeq 3 seqLeaf)));
    let { localBody value = SLet "id" localIdentity
            (conditional (SApp (SVar "id") (SBoolLit True))
              (SApp (SVar "id") value) value);
      captured = SLam "x" Nothing (SLet "constant" (SLam "ignored" Nothing (SVar "x"))
        (conditional (SApp (SVar "constant") (SBoolLit True))
          (SApp (SVar "constant") (SIntLit 1)) (SBoolLit False))) };
    viaHigher "unsigned local identity at Bool and Int" True [] []
      (unsigned (localBody (SIntLit 7)));
    viaHigher "local quantifiers keep captured variables monomorphic" True [] []
      (unsigned captured);
    viaHigher "unconstrained outer parameter still generalizes" True [] []
      (unsigned (SLam "x" Nothing (localBody (SVar "x"))));
    viaHigher "higher-rank lambda alias needs a non-bottom bound" False [] []
      (unsigned (SLam "f" Nothing (SApp (SVar "f") (SLam "z" Nothing (SLet "y" (SVar "z") (SVar "y"))))));
    let { feed arg n = SApp (SApp (SPrimitive PAddInt) n) (SApp (SVar "f") arg);
          callback = SLam "n" Nothing (SLam "f" Nothing (SLam "x" Nothing (feed (SVar "x") (SVar "n")))) };
    viaHigher "inferred callback argument after a closed prefix" True [] [] (unsigned callback);
    let { combined = SApp (SApp (SPrimitive PAddInt) (SVar "d1")) (SVar "d2");
          grouped = SBindDictionaries ["d1", "d2"]
            (SLam "f" Nothing (SLam "x" Nothing (feed (SVar "x") combined))) };
    viaHigher "one result bound for a closed dictionary prefix" True [] [] (unsigned grouped);
    viaHigher "polymorphic callback input needs a non-bottom bound" False [] (parameter identity)
      (unsigned (SLam "f" Nothing (feed use (SIntLit 0))));
    viaHigher "lambda input needs a non-bottom bound" False [] []
      (unsigned (SLam "f" Nothing (feed localIdentity (SIntLit 0))));
    let { slot n text = Binder (Index.fromInt n) text;
          even = slot 101 "even"; odd = slot 102 "odd";
          n = slot 103 "n"; m = slot 104 "m";
          localCall f i = SApp (SLocalUse f) (SApp (SApp (SPrimitive PSubInt) (SLocalUse i)) (SIntLit 1));
          branch i base next = SLocalLambda i Nothing
            (conditional (SApp (SApp (SPrimitive PLtInt) (SLocalUse i)) (SIntLit 1)) base (localCall next i));
          localPair = SLocalRec
            [(even, InferRecursive, branch n (SIntLit 8) odd),
             (odd, InferRecursive, branch m (SIntLit 9) even)]
            (SApp (SLocalUse even) (SIntLit 4)) };
    viaHigher "resolved local recursion uses one monomorphic component" True [] [] (unsigned localPair);
    groundGroupCase "ground imported identity" True (parameter identity)
      (row arrow (SLam "x" Nothing (SApp use (SVar "x"))));
    groundGroupCase "ground independent Bool and Int instantiations" True (parameter identity)
      (row int (conditional (SApp use (SBoolLit True)) (SApp use (SIntLit 7)) (SApp use (SIntLit 8))));
    groundGroupCase "ground bounded constant scheme" True (parameter constant)
      (row int (SApp (SApp use (SIntLit 7)) (SBoolLit True)));
    groundGroupCase "ground function application" True (parameter apply)
      (row int (SApp (SApp use localIdentity) (SIntLit 7)));
    groundGroupCase "ground bounded composition scheme" True (parameter composeTy)
      (row int (SApp (SApp (SApp use localIdentity) localIdentity) (SIntLit 7)));
    groundGroupCase "ground resolved local identity" True (parameter identity)
      (row arrow (SDeclScope [Index.fromInt 12]
        (SLam "poly" Nothing (SApp use (SGlobal (Index.fromInt 12) "wrong-local")))));
    groundGroupCase "ground specialization leaves polymorphic argument to solver" False (parameter constant)
      (row int (SApp (SApp use (SIntLit 7)) localIdentity));
    groundGroupCase "ground specialization leaves local generalization to solver" False []
      (row int (SLet "id" localIdentity (SApp (SVar "id") (SIntLit 7))));
    groundLocalLetChecks;
    groundGroupCase "ground specialization never generalizes unsigned exports" False []
      [(Index.fromInt 10, ("function", Nothing, localIdentity))];
    groundGroupCase "ground specialization leaves higher-rank argument to solver" False
      (parameter (XArrow identity (XCon "Int" [])))
      (row int (SApp use (SAnn localIdentity
        (SAnnotation [] (SForall Flexible "a" SBottom (SArrow (STVar "a") (STVar "a")))))));
    let { bounded = parameter (XForall a (XCon "Int" []) (XArrow xa xa));
      invalid = row (SCon "Bool" []) (SApp use (SBoolLit True)) };
    boundedPrepared <- recursiveRight "bounded rejection preparation" (Inference.prepareIndexedGroup bounded [] invalid);
    check "ground specialization respects non-bottom bound"
      (isLeft (Inference.groundIndexed bounded invalid (snd boundedPrepared)));
    check "ordinary solver rejects the same non-bottom bound"
      (isLeft (Inference.finishOpenGroup (fst boundedPrepared) (map snd invalid) (snd boundedPrepared)));
    check "combined route rejects the same non-bottom bound"
      (isLeft (Inference.compileOpenGroupIndexed "control" bounded [] invalid));
    let { bad = [row int (SApp (SApp use (SIntLit 7)) (SBoolLit True)),
          row arrow (SLam "x" Nothing (SApp (SVar "x") (SVar "x"))),
          row int (SGlobal (Index.fromInt 99) "poly")] };
    mapM_ (\members -> do {
      prepared <- recursiveRight "ground bad preparation" (Inference.prepareIndexedGroup (parameter identity) [] members);
      check "ground invalid use rejects fast route"
        (isLeft (Inference.groundIndexed (parameter identity) members (snd prepared)));
      check "ground invalid use rejects ordinary route"
        (isLeft (Inference.finishOpenGroup (fst prepared) (map snd members) (snd prepared)));
      check "ground invalid use rejects combined route"
        (isLeft (Inference.compileOpenGroupIndexed "control" (parameter identity) [] members))
    }) bad
  };
  groundLocalLetChecks = do {
    let { int = recursiveInt; a = Index.fromInt 33; b = Index.fromInt 34;
      sig = Just (SAnnotation [] (SCon "Int" []));
      identity = SLam "value" Nothing (SVar "value");
      app f x = SApp f (SIntLit x);
      add x y = SApp (SApp (SPrimitive PAddInt) x) y;
      conditional b yes no = SApp (SApp (SApp (SPrimitive PIfThenElse) b) yes) no;
      lexical = SVar "id"; owned = SGlobal a "misleading"; shadow = SGlobal b "id";
      local body = SLet "id" identity body;
      indexed body = SDeclScope [a] (local body);
      selected route = case route of { Inference.IndexedSignedGround -> True; _ -> False };
      ordinary route = case route of { Inference.IndexedOrdinary -> True; _ -> False };
      run label strict route rhs answer = groundLocalLetCase label sig strict route rhs int
        (\term -> groundLocalInt label term answer);
      candidate ref = SWantedScope "CaseDictionary" (CandidateEnvironment (ModuleScope (Index.fromInt 0)) [(GivenEvidence, ref)]);
      lexicalWanted = candidate (LexicalRef "id");
      ownedWanted = candidate (DeclRef a "other hint") };
    run "signed lexical one-use specialization" False selected (local (app lexical 7)) 7;
    run "signed resolved one-use with an identically named shadow" False selected
      (indexed (add (app owned 7) (app (SDeclScope [b] (SLam "id" Nothing shadow)) 2))) 9;
    run "repeated polymorphic local at different types" False ordinary
      (local (conditional (SApp lexical (SBoolLit True)) (app lexical 7) (SIntLit 0))) 7;
    run "repeated polymorphic local at the same type" False ordinary
      (indexed (add (app owned 7) (app (SGlobal a "id") 8))) 15;
    let { localId = Binder (Index.fromInt 35) "id"; arg = Binder (Index.fromInt 36) "x";
          ref = SLocalUse localId;
          scoped body = SLocalLet localId (SLocalLambda arg Nothing (SLocalUse arg)) body };
    run "signed local slot instantiated at Bool and Int" False selected
      (scoped (conditional (SApp ref (SBoolLit True)) (app ref 9) (SIntLit 0))) 9;
    run "repeated closed local stays specialized" True selected
      (SLet "f" (SLam "x" Nothing (add (SVar "x") (SIntLit 1)))
        (add (app (SVar "f") 7) (app (SVar "f") 9))) 18;
    check "one potential implicit use is not one explicit use"
      (not (Inference.groundSingleUse Nothing "id" lexicalWanted));
    check "an explicit use plus a lexical wanted candidate cannot specialize"
      (not (Inference.groundSingleUse Nothing "id" (SApp lexical lexicalWanted)));
    check "an explicit use plus a resolved wanted candidate cannot specialize"
      (not (Inference.groundSingleUse (Just a) "id" (SApp owned ownedWanted)));
    check "two implicit sites cannot specialize"
      (not (Inference.groundSingleUse (Just a) "id" (SApp ownedWanted ownedWanted)));
    check "an unrelated same-spelled resolved candidate is not a use"
      (Inference.groundSingleUse (Just a) "owner" (SApp owned (candidate (DeclRef b "owner"))));
    groundLocalLetCase "escaped local identity retains its principal export"
      Nothing False ordinary (local lexical) recursiveIdentity groundLocalPrincipalUse;
    let { collision =
      "class LocalRouteValue a where { localRouteValue :: a -> Int }\n" ++
      ("instance LocalRouteValue Int where { localRouteValue x = addInt x 3 }\n" ++
        ("useLocalRoute :: forall a. LocalRouteValue a => a -> Int\n" ++
          ("useLocalRoute givenDictionary0 = let once = \\v -> v in if once True then (\\givenDictionary1 -> addInt (localRouteValue givenDictionary0) givenDictionary1) 4 else 0\n" ++
            "main = useLocalRoute 7"))) };
    compilation <- C.compile "Example.hs" (source collision);
    result <- recursiveRight "qualified source permits user givenDictionary names"
      (mapLeft C.prettyError compilation);
    check "qualified source collision result type"
      (IndependentType.alphaEq recursiveInt (C.inferredType result));
    groundLocalInt "qualified source given names do not capture evidence" (C.compiledTerm result) 14
  };
  localEvidenceAndContinuationChecks :: IO ();
  localEvidenceAndContinuationChecks = do {
    let {
      branchChain n = let {
        step i = "  level" ++ (showInt i ++ (" z = if ltInt z " ++ (showInt i ++
          (" then level" ++ (showInt (i - 1) ++ (" (addInt z " ++ (showInt i ++
          (") else level" ++ (showInt (i - 1) ++ (" (subInt z " ++ (showInt i ++ ")")))))))))))
      } in "hot start = let {\n  level0 z = if ltInt z 0 then stringLength \"a\" else stringLength \"bb\";\n" ++
        (intercalate ";\n" (map step (range 1 n)) ++ ("\n} in level" ++ (showInt n ++ " start\nmain = hot 0")));
      recursiveChain n = let {
        step i = "  h" ++ (showInt i ++ (" k = if k == 0 then 1 else h" ++ (showInt i ++
          (" (k - 1) + h" ++ (showInt (i - 1) ++ " 1")))))
      } in "run base = let {\n  h0 k = if k == 0 then base else h0 (k - 1);\n" ++
        (intercalate ";\n" (map step (range 1 n)) ++ ("\n} in h" ++ (showInt n ++ " 1\nmain = run 5")));
      rejectsPhase label expectedPhase body = do {
        compilation <- C.compile "Example.hs" (source body);
        check label (case compilation of {
          Left err -> expectedPhase (C.phase err);
          Right _ -> False
        })
      };
      isInference p = case p of { Inference -> True; _ -> False };
      isResolution p = case p of { Resolution -> True; _ -> False };
      equalSolver a b =
        IM.eqIntMap Graph.equalNode (Graph.nodes (Solver.graph a)) (Graph.nodes (Solver.graph b)) &&
        IM.eqIntMap eqInt (Graph.links (Solver.graph a)) (Graph.links (Solver.graph b)) &&
        Graph.nextId (Solver.graph a) == Graph.nextId (Solver.graph b) &&
        IM.eqIntMap IntSet.eqIntSet (Solver.structuralParents a) (Solver.structuralParents b) &&
        IM.eqIntMap IntSet.eqIntSet (Solver.bindingChildren a) (Solver.bindingChildren b) &&
        Solver.equalScopes (Solver.scopeIndex a) (Solver.scopeIndex b);
      continuationParity = case (do {
        let { p0 = Graph.newNode (GGen (0 - 1)) Nothing Flexible Graph.emptyGraph;
              root = fst p0;
              g0 = snd p0;
              p1 = Graph.newNode (GCon "Int" []) (Just root) Flexible g0;
              base = fst p1;
              g1 = snd p1;
              g2 = Graph.setNode root (Graph.mkNode (GGen base) Nothing Flexible) g1;
              p2 = Graph.freshId g2;
              reserved = fst p2;
              g3 = snd p2 };
        solved <- Solver.solveFileGraph g3 [] [];
        let { g4 = Solver.solverGraph solved;
              p3 = Graph.newNode (GGen (0 - 1)) (Just root) Flexible g4;
              childGen = fst p3;
              g5 = snd p3;
              p4 = Graph.newNode (GArr base base) (Just childGen) Flexible g5;
              childTy = fst p4;
              g6 = snd p4;
              g7 = Graph.setNode childGen (Graph.mkNode (GGen childTy) (Just root) Flexible) g6;
              p5 = Graph.newNode (GCon "Bool" []) (Just reserved) Flexible g7;
              expTy = fst p5;
              g8 = snd p5;
              g9 = Graph.setNode reserved (Graph.mkNode (GGen expTy) (Just root) Flexible) g8 };
        inc <- Solver.prepareContinuation solved [reserved] g9;
        full <- Solver.prepare g9;
        let { badGraph = Graph.setNode reserved (Graph.mkNode (GGen (0 - 99)) (Just root) Flexible) g8 };
        let { pad k g = if k <= 0 then g else snd (Graph.newNode GBot (Just root) Flexible (pad (k - 1) g));
              bigGraph = pad 260 g3 };
        bigSolved <- Solver.solveFileGraph bigGraph [] [];
        let { bigBase = Solver.solverGraph bigSolved;
              q0 = Graph.newNode (GGen (0 - 1)) Nothing Flexible bigBase;
              extraRoot = fst q0;
              q1 = Graph.newNode GBot (Just extraRoot) Flexible (snd q0);
              twoRoots = Graph.setNode extraRoot (Graph.mkNode (GGen (fst q1)) Nothing Flexible) (snd q1);
              expectOneRoot result = case result of {
                Left msg -> eqString msg "graph must have one binding root";
                Right _ -> False
              };
              sparseBase = Graph.mkGraph (Graph.nodes bigBase) (Graph.links bigBase) (Graph.nextId bigBase + 2000000);
              s0 = Graph.newNode (GCon "Bool" []) (Just root) Flexible sparseBase;
              sparseGraph = snd s0;
              signedMap = IM.fromList
                [(0 - 100, 1), (0 - 1, 2), (0, 3), (1, 4), (64, 5), (256, 6), (2000000, 7)];
              entriesFromOk =
                eqList (eqPair eqInt eqInt) (Solver.mapEntriesFrom (0 - 200) signedMap) (IM.toAscList signedMap) &&
                eqList (eqPair eqInt eqInt) (Solver.mapEntriesFrom (0 - 1) signedMap)
                  [(0 - 1, 2), (0, 3), (1, 4), (64, 5), (256, 6), (2000000, 7)] &&
                eqList (eqPair eqInt eqInt) (Solver.mapEntriesFrom 0 signedMap)
                  [(0, 3), (1, 4), (64, 5), (256, 6), (2000000, 7)] &&
                eqList (eqPair eqInt eqInt) (Solver.mapEntriesFrom 65 signedMap) [(256, 6), (2000000, 7)] &&
                null (Solver.mapEntriesFrom 2000001 signedMap) };
        sparseInc <- Solver.prepareContinuation bigSolved [] sparseGraph;
        sparseCont <- Solver.continueFileGraph bigSolved [] sparseGraph [] [];
        sparseFull <- Solver.prepare sparseGraph;
        Right (equalSolver inc full &&
          isLeft (Solver.prepareContinuation solved [reserved] badGraph) &&
          expectOneRoot (Solver.prepare twoRoots) &&
          expectOneRoot (Solver.prepareContinuation bigSolved [] twoRoots) &&
          expectOneRoot (Solver.continueFileGraph bigSolved [] twoRoots [] []) &&
          equalSolver sparseInc sparseFull &&
          equalSolver sparseCont sparseFull &&
          entriesFromOk)
      }) of { Right ok -> ok; Left _ -> False }
    };
    checkIO "direct local evidence handles deep branching overloaded string fanout"
      (evaluatesInt (branchChain 16) 2);
    checkIO "direct local evidence and continuation handle multi-flush recursive local chain"
      (evaluatesInt (recursiveChain 10) 15);
    checkIO "polymorphic unsigned local helper used at two types falls back in signed root"
      (evaluatesInt
        ("f :: Int -> Int\n" ++
         "f x = let { eqSame a b = a == b } in if eqSame x x && eqSame (\"ab\" :: String) (\"ab\" :: String) then 11 else 0\n" ++
         "main = f 3")
        11);
    checkIO "polymorphic unsigned local helper used at two types falls back in unsigned root"
      (evaluatesInt
        ("f x = let { eqSame a b = a == b } in if eqSame x x && eqSame (\"ab\" :: String) (\"ab\" :: String) then 13 else 0\n" ++
         "main = f 3")
        13);
    checkIO "polymorphic unsigned local IsString helper falls back for String and Char list"
      (evaluatesInt
        ("countChars :: [] Char -> Int\n" ++
         "countChars xs = case xs of { [] -> 0; (:) _ rest -> addInt 1 (countChars rest) }\n" ++
         "f :: Int -> Int\n" ++
         "f _ = let { lit = \"abc\" } in addInt (stringLength (lit :: String)) (countChars (lit :: [] Char))\n" ++
         "main = f 0")
        6);
    checkIO "unused ambiguous unsigned local binding falls back cleanly"
      (evaluatesInt
        ("f :: Int -> Int\n" ++
         "f x = let { dead y = y == y } in addInt x 1\n" ++
         "g x = let { dead y = y == y } in addInt x 2\n" ++
         "main = addInt (f 10) (g 20)")
        33);
    checkIO "local given with skolem works inside unsigned local recursion"
      (evaluatesInt
        ("sameAny :: forall a. Eq a => a -> a -> Bool\n" ++
         "sameAny x y = let { go k = if k == 0 then x == y else go (k - 1) } in go 2\n" ++
         "main = if sameAny 4 4 && sameAny (\"hi\" :: String) (\"hi\" :: String) then 19 else 0")
        19);
    checkIO "nested signed local binding resets given scope cleanly"
      (evaluatesInt
        ("outer :: forall a. Eq a => a -> Int\n" ++
         "outer x = let { inner :: Int -> Bool; inner n = let { h m = m == n } in h 5 } in if x == x && inner 5 then 23 else 0\n" ++
         "main = outer (\"ok\" :: String)")
        23);
    checkIO "unsigned top-level function infers class constraint through unsigned local helper"
      (evaluatesInt
        ("sameViaLocal x = let { go y = y == x } in go x\n" ++
         "main = if sameViaLocal 7 && sameViaLocal True then 29 else 0")
        29);
    checkIO "unsigned top-level function keeps overloaded string local polymorphic"
      (evaluatesInt
        ("sameLit x = let { val = \"ok\" } in x == val\n" ++
         "main = if sameLit (\"ok\" :: String) && sameLit (textToChars \"ok\") then 31 else 0")
        31);
    rejectsPhase "ill-typed unsigned local binding preserves Inference error phase" isInference
      ("f :: Int -> Int\nf x = let { h y = if y == 0 then (\"bad\" :: String) else 1 } in h x\nmain = f 1");
    rejectsPhase "missing instance inside unsigned local binding preserves Resolution error phase" isResolution
      ("data NoEq = NoEq Int\nf :: NoEq -> Bool\nf x = let { h y = y == x } in h x\nmain = if f (NoEq 1) then 1 else 0");
    rejectsPhase "unsigned root with parametric local instance retains class constraint" isInference
      ("data Box a = Box a\nclass Measure a where { measure :: a -> Int }\ninstance Measure (Box a) where { measure _ = 1 }\nf x = let { h y = measure (Box y) } in h x\nusePoly :: (forall a. a -> Int) -> Int\nusePoly g = g 1\nmain = usePoly f");
    checkIO "unsigned polymorphic root with ground local dictionary exports exact baseline qualified type"
      (do {
        direct <- C.compile "Direct.hs"
          (source "f x = if (1 :: Int) == (1 :: Int) then x else x\nmain = f");
        local <- C.compile "Local.hs"
          (source "f x = let { h y = y == (1 :: Int) } in if h 1 then x else x\nmain = f");
        localRec <- C.compile "LocalRec.hs"
          (source "f x = let { h i = if i == (0 :: Int) then x else h (subInt i 1) } in h 1\nmain = f");
        ioReturn (case (direct, local, localRec) of {
          (Right d, Right l, Right r) -> let {
            tyVar = XTyVar 1;
            plainPoly = XForall tyVar XBot (XArrow (XVar tyVar) (XVar tyVar))
          } in IndependentType.alphaEq (C.inferredType l) (C.inferredType d) &&
               IndependentType.alphaEq (C.inferredType r) (C.inferredType d) &&
               not (IndependentType.alphaEq (C.inferredType l) plainPoly);
          _ -> False
        })
      });
    checkIO "unsigned root with parametric local instance still compiles and evaluates at distinct instantiations"
      (evaluatesInt
        ("data Box a = Box a\nclass Measure a where { measure :: a -> Int }\ninstance Measure (Box a) where { measure _ = 1 }\nf x = let { h y = measure (Box y) } in h x\nmain = addInt (f 1) (f True)")
        2);
    checkIO "uncalled parametric local instance matches baseline Int -> Int export"
      (evaluatesInt
        ("data Box a = Box a\nclass Measure a where { measure :: a -> Int }\ninstance Measure (Box a) where { measure _ = 1 }\nf n = let { h y = measure (Box y) } in addInt n 1\nuseInt :: (Int -> Int) -> Int\nuseInt g = g 1\nmain = useInt f")
        2);
    checkIO "mixed residual and local ground evidence compiles and evaluates cleanly"
      (evaluatesInt
        ("f x = let { h y = (y :: Int) == 0 } in if h 0 then x == x else False\nmain = if f 0 && f True then 37 else 0")
        37);
    check "incremental continuation matches full Solver.prepare and rejects invalid continuations"
      continuationParity
  };
  groundLocalLetCase label annotation strict route rhs expected use = do {
    let { members = [(Index.fromInt 10, ("answer", annotation, rhs))];
      bind = Surface.bindIndexedMembers };
    env <- recursiveRight (label ++ " environment") (Open.environment []);
    (external, lowered) <- recursiveRight (label ++ " prepare")
      (Inference.prepareIndexedGroupIn (Just env) bind [] [] members);
    check (label ++ " conservative admission")
      (isRight (Inference.groundIndexed [] members lowered) == strict);
    (selected, actual) <- recursiveRight (label ++ " file compiler")
      (Inference.compileFileGroupRoutingIn (,) env bind "local-let-control" [] [] members);
    check (label ++ " selected route") (route selected);
    ordinary <- recursiveRight (label ++ " ordinary solver") (Inference.finishOpenGroup external (map snd members) lowered);
    let { target fragment = case (Open.bindings fragment, Open.body fragment) of {
      ([(binder, ty)], XLet owner value (XConstructor "()" [])) ->
        if eqString (X.nameHint binder) "answer" && X.equalName owner binder && XT.alphaEq ty expected
        then Right (XWithData (Open.declarations (Open.context fragment)) (XLet owner value (XVarTerm binder)))
        else Left "wrong export";
      _ -> Left "expected one exported let"
    } };
    actualTerm <- recursiveRight (label ++ " select actual export") (target actual);
    ordinaryTerm <- recursiveRight (label ++ " select ordinary export") (target ordinary);
    recursiveCheckedType (label ++ " actual independent export") expected (Independent.checkClosed actualTerm);
    recursiveCheckedType (label ++ " ordinary independent export") expected (Independent.checkClosed ordinaryTerm);
    check (label ++ " erasure agrees with ordinary")
      (monomorphicErasure M.empty (monomorphicAdministrative M.empty (X.erase actualTerm))
        (monomorphicAdministrative M.empty (X.erase ordinaryTerm)));
    use actualTerm;
    use ordinaryTerm
  };
  groundLocalInt label term expected = do {
    state <- recursiveRight (label ++ " runtime data") (Runtime.prepare False term);
    actual <- recursiveRight label (Runtime.evaluate (fst state) (Runtime.REnv M.empty) (X.erase term));
    check label (case actual of { Runtime.RInteger n -> n == expected; _ -> False })
  };
  groundLocalPrincipalUse term = case term of {
    XWithData datatypes (XLet owner rhs variable) -> do {
      let { applied ty arg =
        XWithData datatypes (XLet owner rhs (XApp (X.instantiate variable (X.typeApplication ty)) arg));
        int = applied recursiveInt (XIntTerm 7);
        bool = applied recursiveBool (XBoolTerm True) };
      recursiveCheckedType "escaped identity instantiated at Int" recursiveInt (Independent.checkClosed int);
      recursiveCheckedType "escaped identity instantiated at Bool" recursiveBool (Independent.checkClosed bool);
      groundLocalInt "escaped identity runtime at Int" int 7;
      state <- recursiveRight "escaped identity Bool runtime data" (Runtime.prepare False bool);
      value <- recursiveRight "escaped identity Bool evaluation"
        (Runtime.evaluate (fst state) (Runtime.REnv M.empty) (X.erase bool));
      check "escaped identity runtime at Bool" (case value of { Runtime.RBoolean actual -> actual; _ -> False })
    };
    _ -> check "escaped identity target has one let" False
  };
  -- A use in the continuation cannot fix otherwise ambiguous evidence
  -- in a polymorphic local's RHS. Check the original resolution error.
  groundLocalEvidenceChecks = let {
    ds = [DataDecl "Evidence" ["a"] [ConstructorDecl "Evidence" [Parameter "a"]]];
    a = XTyVar 100; b = XTyVar 101; c = XTyVar 102;
    evidence ty = XCon "Evidence" [ty];
    get = XForall a XBot (XArrow (evidence (XVar a)) (XVar a));
    seqEv = XForall a XBot (XArrow (evidence (XVar a))
      (XForall b XBot (XForall c XBot (XArrow (XVar b) (XArrow (XVar c) (XVar c))))));
    i = Index.fromInt 1; j = Index.fromInt 2; k = Index.fromInt 3;
    ps = [(i, "get", get), (j, "given", evidence recursiveInt), (k, "seqEv", seqEv)];
    scope = CandidateEnvironment (ModuleScope (Index.fromInt 1)) [(GivenEvidence, DeclRef j "given")];
    read = SApp (SGlobal i "get") (SWantedScope "Evidence" scope);
    demand value = SApp (SApp (SPrimitive PAddInt) value) (SIntLit 1);
    nestEv n tail = if n == 0 then tail
      else SApp (SApp (SApp (SGlobal k "seqEv") (SGlobal j "given")) (SIntLit 0)) (nestEv (n - 1) tail);
    f = Binder (Index.fromInt 30) "f"; x = Binder (Index.fromInt 31) "x";
    member value = [(Index.fromInt 10, ("test", Nothing, value))];
    reject label value = do {
      let { ms = member value };
      prepared <- recursiveRight label (Inference.prepareIndexedGroup ps ds ms);
      let { ordinary = Inference.finishOpenGroup (fst prepared) (map snd ms) (snd prepared);
            indexed = Inference.compileOpenGroupIndexed "control" ps ds ms };
      check label (case (ordinary, indexed) of {
        (Left expected, Left actual) -> eqString actual expected && recursiveStartsWith "Resolution:" expected;
        _ -> False })
    }
  } in do {
    reject "single use cannot choose local evidence" (SLet "f" read (demand (SVar "f")));
    reject "deep do-style chain with ambiguous local evidence fails fast"
      (nestEv 28 (SLet "f" read (demand (SVar "f"))));
    evEnv <- recursiveRight "direct precheck evidence data" (Open.environmentUsing Nothing ds);
    let { evCtx = Inference.GroundContext Inference.GroundGeneralizeLets (Open.dataEnvironment evEnv) [];
          evGlobals = M.fromList compareInt
            [(1, Inference.GroundImport (XName 1 "get") get),
             (2, Inference.GroundImport (XName 2 "given") (evidence recursiveInt)),
             (3, Inference.GroundImport (XName 3 "seqEv") seqEv)];
          evState = Inference.GroundState 0 IM.empty IM.empty 10 };
    check "direct precheck propagates local evidence failure with Just Left"
      (case Inference.groundImportedApplication evCtx evGlobals M.empty evState
              (nestEv 3 (SLet "f" read (demand (SVar "f")))) of {
        Just (Left _) -> True;
        _ -> False
      });
    reject "nested local evidence is checked before use" (SLocalLet f
      (SLocalLet x read (SLocalUse x)) (demand (SLocalUse f)));
    reject "recursive local cannot defer evidence until application" (SLocalRec
      [(f, InferRecursive, SLocalLambda x Nothing read)] (demand (SApp (SLocalUse f) (SIntLit 2))));
    inferenceGroupCaseWithData (Inference.unsignedGroundIndexedIn Nothing)
      "evidence resolved inside a polymorphic local" True ds ps
      (member (SLocalLet f (SLocalLambda x Nothing (demand read)) (SApp (SLocalUse f) (SIntLit 2))))
  };
  groundCaseEvidenceCheck = let {
    datatypes = [DataDecl "CaseDictionary" ["a"]
      [ConstructorDecl "CaseDictionary" [Function (Parameter "a") (Parameter "a")]]];
    variable = STVar "a";
    annotation = SAnnotation [] (SForall Flexible "a" SBottom
      (SArrow (SCon "CaseDictionary" [variable]) (SArrow variable variable)));
    wanted = SWantedScope "CaseDictionary" (CandidateEnvironment (ModuleScope (Index.fromInt 0)) []);
    rhs = SLam "dictionary" Nothing (SLam "input" Nothing (SGivenScope ["dictionary"]
      (SCase wanted [SAlternative (SConstructorPattern "CaseDictionary" [Just "method"])
        (SApp (SVar "method") (SVar "input"))])));
    members = [(Index.fromInt 10, ("applyDictionary", Just annotation, rhs))]
  } in inferenceGroupCaseWithData Inference.groundIndexed
    "signed polymorphic case with lexical evidence" True datatypes [] members;
  groundRecursiveChecks = do {
    let { int = SCon "Int" []; bool = SCon "Bool" [];
      sig = \ty -> Just (SAnnotation [] (SArrow int ty));
      peer = \i -> SGlobal (Index.fromInt i) "non-authoritative hint";
      member = \i name annotation rhs -> (Index.fromInt i, (name, annotation, SDeclScope [Index.fromInt (i + 100)] (SLam "x" Nothing (rhs (peer (i + 100))))));
      choose = \yes no -> SApp (SApp (SApp (SPrimitive PIfThenElse) (SBoolLit True)) yes) no;
      left = member 20 "left" (sig int) (\x -> choose (SIntLit 7) (SApp (peer 10) x));
      right = member 10 "right" (sig int) (\x -> SApp (peer 20) x);
      self = member 40 "self" (sig int) (\x -> choose x (SApp (peer 40) x));
      a = XTyVar 50; poly = [(Index.fromInt 3, "identity", XForall a XBot (XArrow (XVar a) (XVar a)))];
      imported = member 10 "right" (sig int) (\x -> SApp (peer 3) (SApp (peer 20) x));
      wrong = member 10 "right" (sig bool) (\x -> SApp (peer 20) x);
      mixed = member 10 "right" Nothing (\x -> SApp (peer 20) x);
      route = inferenceGroupCase Inference.groundRecursiveIndexed };
    route "recursive ground mutual by declaration identity" True [] [right,left];
    route "recursive ground use of polymorphic import" True poly [imported,left];
    route "recursive ground self edge" True [] [self];
    let { first = member 10 "first" Nothing
            (\x -> choose (SApp (peer 20) (SIntLit 3)) (SApp (peer 30) x));
          second = member 30 "second" Nothing (\x -> SApp (peer 10) x);
          dispatch = Inference.groundRecursiveDispatchIn (\_ fragment -> fragment) Nothing };
    let { cell = [DataDecl "Marker" ["a"] [ConstructorDecl "Marker" []]];
          start = member 10 "start" Nothing (\x -> choose (SIntLit 1)
            (SApp (peer 20) (SApp (SApp (SPrimitive PAddInt) x) (SIntLit 1))));
          relay = member 20 "relay" Nothing (\x ->
            SCase (SConstructor "Marker") [SAlternative (SConstructorPattern "Marker" [])
              (SApp (peer 10) x)]) };
    inferenceGroupCaseWithData dispatch "internal phantom argument in a closed recursive group"
      True cell [] [start,relay];
    let { inferredSelf = member 40 "self" Nothing
            (\x -> choose (SIntLit 7) (SApp (peer 40) (SApp (SApp (SPrimitive PSubInt) x) (SIntLit 1))));
          openSelf = member 40 "self" Nothing (\x -> choose x (SApp (peer 40) x)) };
    inferenceGroupCase dispatch "self recursion closes without a caller" True [] [inferredSelf];
    inferenceGroupCase dispatch "recursive argument needs generalization" False [] [openSelf];
    let { caller = member 10 "caller" Nothing (\x -> SApp (peer 30)
            (SApp (SApp (SPrimitive PSubInt) x) (SIntLit 1)));
          callee = member 30 "callee" Nothing (\x -> SApp (peer 20) x);
          openCallee = member 30 "callee" Nothing (\_ -> SApp (peer 20) (SIntLit 0));
          hrCaller = member 10 "caller" Nothing (\x -> SApp (peer 30)
            (SLam "g" Nothing (SApp (SApp (SPrimitive PSubInt) x) (SIntLit 1))));
          hrCallee = member 30 "callee" Nothing (\f ->
            choose (SApp f (SLam "v" Nothing (SVar "v"))) (SApp (peer 20) (SIntLit 0))) };
    inferenceGroupCase dispatch "unsigned components close in dependency order" True []
      [caller,left,callee];
    inferenceGroupCase dispatch "an unsigned caller instantiates its generalized predecessor" True []
      [caller,left,openCallee];
    inferenceGroupCase dispatch "an unsigned caller cannot specialize an ungeneralizable predecessor" False []
      [hrCaller,left,hrCallee];
    let { openLoop = member 10 "loop" Nothing (\x ->
            choose (SApp (peer 10) x) (SApp (peer 20) (SIntLit 0))) };
    inferenceGroupCase dispatch "signed caller cannot specialize an open self edge" False [] [openLoop,left];
    inferenceGroupCase dispatch "signed caller does not specialize an unsigned cycle" False []
      [first,second,left];
    prepared <- recursiveRight "recursive ground mixed preparation"
      (Inference.prepareIndexedGroup [] [] [mixed,left]);
    check "recursive ground requires every signature"
      (isLeft (Inference.groundRecursiveIndexed [] [mixed,left] (snd prepared)));
    invalid <- recursiveRight "recursive ground mismatched peer preparation"
      (Inference.prepareIndexedGroup [] [] [wrong,left]);
    check "recursive ground rejects a mismatched peer"
      (isLeft (Inference.groundRecursiveIndexed [] [wrong,left] (snd invalid)));
    check "recursive ground keeps ordinary error" (case (Inference.finishOpenGroup (fst invalid) (map snd [wrong,left]) (snd invalid), Inference.compileOpenGroupIndexed "control" [] [] [wrong,left]) of {
        (Left expected, Left actual) -> eqString expected actual;
        _ -> False
      })
  };
  groundRecursiveSourceRoutes = do {
    let { sourceRows = "goSigned :: Int -> Int\ngoSigned x = if eqInt x 0 then 7 else goForward x\n";
      forwarder = "goForward x = goSigned x";
      mixed route = case route of { Inference.IndexedMixedForwarder -> True; _ -> False };
      signed route = case route of { Inference.IndexedSignedRecursion -> True; _ -> False };
      ordinary route = case route of { Inference.IndexedOrdinary -> True; _ -> False } };
    groundRecursiveSourceCase "unsigned peers determine each other"
      (\route -> case route of { Inference.IndexedSpecialized -> True; _ -> False })
      "goSigned x = if eqInt x 0 then 7 else goForward x\ngoForward x = addInt (goSigned (subInt x 1)) 1";
    groundRecursiveSourceCase "self recursion beside a signed caller"
      (\route -> case route of { Inference.IndexedSpecialized -> True; _ -> False })
      (sourceRows ++ "goForward x = if eqInt x 0 then goSigned x else goForward (subInt x 1)");
    groundRecursiveSourceCase "one unsigned forwarder selects mixed recursion" mixed (sourceRows ++ forwarder);
    groundRecursiveSourceCase "two signed peers select signed recursion" signed
      (sourceRows ++ ("goForward :: Int -> Int\n" ++ forwarder));
    groundRecursiveSourceCase "unsigned computation selects specialized recursion"
      (\route -> case route of { Inference.IndexedSpecialized -> True; _ -> False })
      (sourceRows ++ "goForward x = addInt (goSigned x) 1");
    groundRecursiveSourceCase "unsigned polymorphic annotation falls back to ordinary recursion" ordinary
      (sourceRows ++ "goForward x = ((\\y -> y) :: forall a. a -> a) (goSigned x)")
  };
  groundRecursiveSourceCase label expectedRoute text = do {
    parsed <- recursiveRight (label ++ " parse") (parse text);
    resolved <- recursiveRight (label ++ " resolve")
      (Modules.resolveCrate NoImplicitPrelude M.empty Modules.spelling [parsed]);
    -- Resolution installs the primitive facade as a real module. Its own
    -- declarations are not members of the test's source compilation unit.
    let { modules = filter (\entry -> eqString (Modules.moduleIdentity parsed)
          (Modules.moduleIdentity (Modules.resolvedSource entry))) (Modules.resolvedCrateModules resolved);
      values = Modules.boundIn resolved modules;
      scopes = Modules.resolvedValueScopesIn resolved modules;
      reads = Dependency.fileLastDeclarationOccurrences;
      bind = Surface.bindIndexedMembersWith (Dependency.occurrenceGlobalIds reads) };
    (planned, _) <- recursiveRight (label ++ " plan")
      (Source.prepareResolvedSourcePlan values M.empty [] [] [] [] scopes []);
    original <- case planned of { Just plan -> ioReturn plan; Nothing -> panic (label ++ " lacks a resolved plan") };
    (plan, open) <- recursiveRight (label ++ " query plan")
      (Source.protectedQueryPlanReading Dependency.fileDeclarationOccurrences original M.empty);
    contracts <- recursiveRight (label ++ " initial contracts") (Source.initialContracts plan M.empty M.empty);
    (checked, steps) <- recursiveRight (label ++ " open contracts") (open contracts);
    (owners, prepare) <- case steps of {
      [step] -> ioReturn step; _ -> panic (label ++ " must be one source SCC")
    };
    (slots, prepared) <- recursiveRight (label ++ " prepared slots") (do {
      group <- prepare checked;
      Source.slotPreparedWith (Dependency.fileLastValueOccurrences False) checked owners group
    });
    members <- recursiveRight (label ++ " indexed members") (Source.indexedMembers slots prepared);
    inventory <- recursiveRight (label ++ " datatype inventory") (Query.prepareData (Source.planData plan));
    let { parameters = Source.expectedParameters slots prepared;
      datatypes = Query.requiredFileDataIn inventory (Source.groupMembers prepared)
        (append (Source.groupBindings prepared) (Source.groupCandidateBindings prepared));
      int = XCon "Int" []; expectedType = XArrow int int;
      types fragment = let { bindings = Open.bindings fragment } in
        eqList eqString (sortBy compareString (map (compose X.nameHint fst) bindings)) ["goForward","goSigned"] &&
        all (\entry -> XT.alphaEq expectedType (snd entry)) bindings;
      knot fragment = case Open.body fragment of {
        XLetRec [_,_] (XConstructor "()" []) -> True;
        _ -> False
      } };
    check (label ++ " closed inputs") (null parameters);
    env <- recursiveRight (label ++ " environment") (Open.environment datatypes);
    (route, actual) <- recursiveRight (label ++ " file compile")
      (Inference.compileFileGroupRoutingIn (,) env bind "mixed-source-control" parameters datatypes members);
    check (label ++ " selected route") (expectedRoute route);
    _ <- recursiveRight (label ++ " validate prepared fragment") (Source.validatePreparedOpen slots prepared actual);
    (external, lowered) <- recursiveRight (label ++ " prepare ordinary")
      (Inference.prepareIndexedGroupIn (Just env) bind parameters datatypes members);
    ordinary <- recursiveRight (label ++ " ordinary") (Inference.finishOpenGroup external (map snd members) lowered);
    check (label ++ " exact exports and recursive knot") (types actual && types ordinary && knot actual && knot ordinary);
    let { a = Open.closedTerm actual; b = Open.closedTerm ordinary };
    check (label ++ " erasure") (monomorphicErasure M.empty (monomorphicAdministrative M.empty (X.erase a))
      (monomorphicAdministrative M.empty (X.erase b)));
    actualType <- recursiveRight (label ++ " frozen target") (Independent.checkClosed a);
    ordinaryType <- recursiveRight (label ++ " ordinary frozen target") (Independent.checkClosed b);
    check (label ++ " independent type") (XT.alphaEq actualType ordinaryType)
  };
  groundAliasDepth known identity = case IM.lookup identity known of {
    Just (Inference.GroundVar next) -> 1 + groundAliasDepth known next;
    _ -> 0
  };
  groundAliasChecks = do {
    let { a = XTyVar 100; ty = XForall a XBot (XArrow (XVar a) (XVar a));
      globals = M.singleton 3 (Inference.GroundImport (XName 0 "poly") ty);
      call = \body -> SApp (SGlobal (Index.fromInt 3) "wrong") body;
      body = SLam "x" Nothing (foldl (\body _ -> call body) (SVar "x") (range 0 255)) };
    (template, actual, inferred) <- recursiveRight "nested ground uses"
      (Inference.groundInfer globals M.empty (Inference.GroundState 0 IM.empty IM.empty 1) body);
    wanted <- recursiveRight "nested ground target"
      (Inference.groundType M.empty (XArrow (XCon "Int" []) (XCon "Int" [])));
    solved <- recursiveRight "nested ground solve" (Inference.groundUnify inferred actual wanted);
    case solved of { Inference.GroundState _ known _ _ ->
      check "nested polymorphic uses do not build a linear type-alias chain"
        (all (\identity -> groundAliasDepth known identity <= 16) (IM.keys known))
    };
    sealed <- recursiveRight "nested ground seal" (Inference.groundSeal solved template);
    checked <- recursiveRight "nested ground independent check" (Independent.checkClosed (XAbs (XName 0 "poly") ty sealed));
    check "nested polymorphic uses preserve their closed type"
      (XT.alphaEq checked (XArrow ty (XArrow (XCon "Int" []) (XCon "Int" []))))
  };
  monomorphicGroupChecks = do {
    let { int = SCon "Int" []; bool = SCon "Bool" []; arrow = SArrow int int;
      row = \ty body -> [(Index.fromInt 10, ("function", Just (SAnnotation [] ty), body))];
      unsigned = \body -> [(Index.fromInt 10, ("function", Nothing, body))];
      add = \a b -> SApp (SApp (SPrimitive PAddInt) a) b;
      identity = SLam "x" Nothing (SVar "x") };
    monomorphicGroupCase "signed primitive lambda" True []
      (row arrow (SChecked arrow (SLam "x" Nothing (add (SVar "x") (SIntLit 7)))));
    monomorphicGroupCase "signed boolean" True [] (row bool (SBoolLit True));
    monomorphicGroupCase "signed Unicode text" True [] (row (SCon "String" []) (SStringLit "lambda λ"));
    monomorphicGroupCase "signed floating value" True [] (row (SCon "Double" []) (SDoubleLit (doubleFromBits (-9223372036854775808))));
    monomorphicGroupCase "signed higher order lambda" True []
      (row (SArrow arrow arrow) (SLam "f" Nothing (SLam "x" Nothing (SApp (SVar "f") (SVar "x")))));
    monomorphicGroupCase "signed application checks lambda argument" True []
      (row int (SApp (SAnn (SLam "f" Nothing (SApp (SVar "f") (SIntLit 8)))
        (SAnnotation [] (SArrow arrow int))) identity));
    monomorphicGroupCase "signed local shadowing" True []
      (row arrow (SLam "x" Nothing (SLet "x" (SIntLit 4) (SVar "x"))));
    monomorphicGroupCase "signed resolved import ignores hint" True
      [(Index.fromInt 3, "outside", XCon "Int" [])]
      (row arrow (SLam "x" Nothing (add (SVar "x") (SGlobal (Index.fromInt 3) "wrong-hint"))));
    monomorphicGroupCase "signed named import is shadowed locally" True
      [(Index.fromInt 3, "x", XCon "Int" [])]
      (row arrow identity);
    monomorphicGroupCase "polymorphic annotation uses solver" False []
      (row (SForall Flexible "a" SBottom (SArrow (STVar "a") (STVar "a"))) identity);
    monomorphicGroupCase "unsigned declaration uses solver" False []
      [(Index.fromInt 10, ("function", Nothing, identity))];
    monomorphicGroupCase "inferred primitive lambda" True []
      (unsigned (SLam "x" Nothing (add (SVar "x") (SIntLit 7))));
    monomorphicGroupCase "inferred two arguments" True []
      (unsigned (SLam "x" Nothing (SLam "y" Nothing (add (SVar "x") (SVar "y")))));
    monomorphicGroupCase "inferred resolved parameter" True []
      (unsigned (SDeclScope [Index.fromInt 12]
        (SLam "x" Nothing (add (SGlobal (Index.fromInt 12) "wrong") (SIntLit 1)))));
    monomorphicGroupCase "inferred closed global" True
      [(Index.fromInt 3, "outside", XArrow (XCon "Int" []) (XCon "Int" []))]
      (unsigned (SLam "x" Nothing (SApp (SGlobal (Index.fromInt 3) "wrong") (SVar "x"))));
    monomorphicGroupCase "inferred literal" True [] (unsigned (SIntLit 7));
    monomorphicGroupCase "inferred boolean" True [] (unsigned (SBoolLit True));
    monomorphicGroupCase "inferred Unicode" True [] (unsigned (SStringLit "λ"));
    monomorphicGroupCase "inferred negative zero" True []
      (unsigned (SDoubleLit (doubleFromBits (-9223372036854775808))));
    monomorphicGroupCase "inferred inline lambda application uses solver" False []
      (unsigned (SLam "x" Nothing (SApp (SLam "y" Nothing (add (SVar "y") (SIntLit 1))) (SVar "x"))));
    monomorphicGroupCase "inferred unused parameter remains polymorphic" False []
      (unsigned (SLam "x" Nothing (SIntLit 1)));
    monomorphicGroupCase "inferred unknown function uses solver" False []
      (unsigned (SLam "f" Nothing (SApp (SVar "f") (SIntLit 1))));
    monomorphicGroupCase "inferred let generalization uses solver" False []
      (unsigned (SLet "id" identity (SApp (SVar "id") (SIntLit 1))));
    monomorphicGroupCase "inferred shadowing leaves outer parameter polymorphic" False []
      (unsigned (SLam "x" Nothing (SLam "x" Nothing (add (SVar "x") (SIntLit 1)))));
    monomorphicGroupCase "recursive declaration uses solver" False []
      (row arrow (SLam "x" Nothing (SApp (SGlobal (Index.fromInt 10) "function") (SVar "x"))));
    let { bad = [row int (SBoolLit True), row arrow (SLam "x" (Just (SAnnotation [] bool)) (SIntLit 1)),
          row int (SGlobal (Index.fromInt 99) "outside"), row int (SVar "missing"),
          row arrow (SChecked (SArrow bool bool) identity),
          unsigned (SLam "x" Nothing (add (SVar "x") (SBoolLit True))),
          unsigned (SLam "x" Nothing (add (SVar "x")
            (SApp (SAnn (SLam "b" Nothing (SIntLit 1)) (SAnnotation [] (SArrow bool int))) (SVar "x"))))] };
    mapM_ (\members -> do {
      check "bad monomorphic declaration rejects"
        (isLeft (Inference.compileOpenGroupIndexed "control" [] [] members));
      case Inference.prepareIndexedGroup [] [] members of {
        Left _ -> ioReturn ();
        Right prepared -> check "bad monomorphic declaration ordinary rejects"
          (isLeft (Inference.finishOpenGroup (fst prepared) (map snd members) (snd prepared)))
      }
    }) bad;
    let { entry = Artifact.definitionName "entry-control" (Modules.Entity "Main" "<crate-entry>" Modules.Value);
      plain = XCon "Int" []; legacy = XForall (XTyVar 1) XBot plain;
      iface = \bindings -> Artifact.CrateInterface "entry-control" [] ["Main"] [("Main", [])]
        [("Main", [])] [] [] [] [] bindings entry "checked" (map (\binding -> (fst binding, False)) bindings)
        Modules.emptyFrontendMetadata;
      bindings = [(entry, plain), ("select_legacy", legacy)];
      available = M.fromList compareString [(entry, (XName 0 "main", plain)),
        ("select_legacy", (XName 2 "legacy", legacy))];
      root = iface bindings };
    check "direct entry preserves legacy import adaptation rejection"
      (isLeft (Artifact.linkEntry 3 [root] root available entry));
    let { ordinary = iface [(entry, plain)]; value = M.fromList compareString [(entry, (XName 0 "main", plain))] };
    check "direct entry accepts checked closed monotype"
      (case Artifact.linkEntry 3 [ordinary] ordinary value entry of { Right (XVarTerm n) -> X.nameId n == 0; _ -> False });
    check "direct entry rejects import type mismatch"
      (isLeft (Artifact.linkEntry 3 [ordinary] ordinary (M.fromList compareString [(entry, (XName 0 "main", XCon "Bool" []))]) entry));
    let { variable = XTyVar 5;
      scheme = XForall variable XBot
        (XArrow (XCon "Dict_Eq" [XVar variable]) (XArrow (XVar variable) (XCon "Bool" [])));
      polymorphic = iface [(entry, scheme)];
      polyValue = M.fromList compareString [(entry, (XName 0 "same", scheme))] };
    check "direct entry retains quantified dictionary arguments"
      (case Artifact.linkEntry 3 [polymorphic] polymorphic polyValue entry of {
        Right (XVarTerm name) -> X.nameId name == 0;
        _ -> False
      })
  };
  sourceCandidateChecks = do {
    let { int = SCon "Int" [];
      klass = SClassDecl "Probe" [("a", Star)] [] [("probe", SArrow (STVar "a") int)];
      instanceValue = SInstanceDecl [] [] "Probe" [int] [("probe", SLam "x" Nothing (SVar "x"))];
      members = [("plain", Nothing, SLam "x" Nothing (SApp (SApp (SPrimitive PAddInt) (SVar "x")) (SIntLit 1))),
        ("overloaded", Nothing, SLam "x" Nothing (SApp (SVar "probe") (SVar "x")))];
      scope = IntSet.fromList [0] };
    planned <- recursiveRight "candidate-demand source plan"
      (Source.prepareSourcePlan M.empty [] [klass] [("probeInt", instanceValue)]
        (M.fromList compareString [("plain", scope),("overloaded", scope)]) [scope] members);
    plan <- case planned of { Just value -> ioReturn value; Nothing -> panic "candidate-demand source plan fallback" };
    dictionary <- case M.lookup compareString "Probe" (Classes.inventoryOrdinaryRegistry (Source.planInventory plan)) of {
      Just value -> ioReturn value; Nothing -> panic "candidate-demand dictionary missing"
    };
    let { contracts = M.singleton "probeInt" (Source.SourceContract (XCon dictionary [XCon "Int" []]) [] False) };
    plain <- recursiveRight "plain prepared source" (Source.prepareGroup plan contracts ["plain"]);
    overloaded <- recursiveRight "overloaded prepared source" (Source.prepareGroup plan contracts ["overloaded"]);
    check "unsigned root without evidence slots has no candidate dependencies" (null (Source.groupCandidateBindings plain));
    check "unsigned overloaded root retains its exact candidate dependency"
      (eqList eqString (map fst (Source.groupCandidateBindings overloaded)) ["probeInt"]);
    check "unsigned overloaded root retains evidence slots" (case Source.groupAuthority overloaded of {
      Just (Source.RootAuthority _ labels _ _ _) -> not (null labels); _ -> False
    })
  };
  rebuiltHashChecks = do {
    check "open group owner uses exact framing"
      (eqString (Separate.compactOpenGroupName "c" ["a","b"])
        "16:MLF-OPEN-GROUP-31:c20:8:3:raw1:a8:3:raw1:b");
    let { owners = map (\(crate, members) -> Separate.compactOpenGroupName crate members)
          [("c", ["a","b"]),("c", ["a","c"]),("c", ["a1:b"]),
           ("c", ["ab"]),("c1:a", ["b"]),("d", ["a","b"]),("λ", ["a",""])] };
    check "open group owner retains crate, full membership, boundaries and Unicode"
      (length (nubBy eqString owners) == length owners);
    check "open group owner canonicalizes member order"
      (eqString (Separate.compactOpenGroupName "c" ["a","b"]) (Separate.compactOpenGroupName "c" ["b","a"]));
    check "open owner reader rejects obsolete owners"
      (all (\owner -> not (Artifact.openGroupOwnerMatches "c" ["a","b"] owner))
        [Separate.queryGroupName "c" ["a","b"],"16:MLF-OPEN-GROUP-11:c6:1:a1:b",
         "16:MLF-OPEN-GROUP-21:c20:8:3:raw1:a8:3:raw1:b"]);
    check "open owner reader admits exact new ownership"
      (Artifact.openGroupOwnerMatches "c" ["a","b"] (Separate.compactOpenGroupName "c" ["a","b"]));
    check "open owner reader rejects empty ownership"
      (not (Artifact.openGroupOwnerMatches "c" [] (Separate.compactOpenGroupName "c" [])));
    check "open owner reader rejects changed ownership"
      (all (\owner -> not (Artifact.openGroupOwnerMatches "c" ["a","b"] owner))
        [Separate.compactOpenGroupName "d" ["a","b"],Separate.compactOpenGroupName "c" ["a"],
         Separate.compactOpenGroupName "c" ["a","c"],Separate.compactOpenGroupName "c" ["a","b","c"]]);
    let { prepared names original lowered metadata = Wire.VNode 421
            [Wire.VText "v",Structure.toList Structure.toText names,Wire.VText original,
             Wire.VText lowered,Structure.toList Structure.toText metadata];
      finished group fragment bindings = Wire.VNode 427 [Wire.VText group,Wire.VText fragment,
        Structure.toList (Structure.toPair Structure.toText Structure.toText) bindings];
      preparedBase = prepared ["a"] "body" "lowered" ["metadata"];
      finishBase = finished "g" "h" [("a", "d")];
      inventory fields = Wire.VNode 422 (map Wire.VText fields);
      scope fields edges = Wire.VNode 423 [inventory fields,
        Structure.toList (Structure.toPair Structure.toText Structure.toText) edges];
      literal label value text = do {
        bytes <- byteArrayFromString text;
        expected <- byteArrayDigest bytes;
        result <- CrateGraph.hashRebuiltValue value;
        actual <- recursiveRight label result;
        check label (eqString expected actual)
      } };
    literal "prepared input fixed framing" preparedBase
      "25:MLF-PREPARED-INPUT-TEXT-11:v1:11:a4:body7:lowered1:18:metadata";
    literal "finish receipt fixed framing" finishBase
      "25:MLF-FINISH-RECEIPT-TEXT-11:g1:h1:11:a1:d";
    literal "scope inventory fixed framing" (inventory ["a","bc"])
      "26:MLF-SCOPE-INVENTORY-TEXT-11:21:a2:bc";
    literal "scope dependencies fixed framing" (scope ["a"] [("k", "h")])
      "22:MLF-SCOPE-READS-TEXT-11:11:a1:11:k1:h";
    let { variants = [preparedBase,prepared [] "body" "lowered" ["metadata"],
          prepared [""] "body" "lowered" ["metadata"],
          prepared ["a","b"] "body" "lowered" ["metadata"],
          prepared ["a1:b"] "body" "lowered" ["metadata"],
          prepared ["a"] "lowered" "body" ["metadata"],
          prepared ["a"] "body" "lowered" ["meta","data"],
          prepared ["a"] "body" "lowered" ["meta4:data"],
          prepared ["a"] ("λ" ++ stringFromCode 0 ++ stringFromCode 128512) "lowered" ["metadata"],
          finishBase,finished "h" "g" [("a", "d")],finished "g" "h" [("d", "a")],
          inventory [],inventory [""],inventory ["a","bc"],inventory ["ab","c"],
          inventory ["bc","a"],inventory ["λ" ++ stringFromCode 0 ++ stringFromCode 128512],
          scope [] [],scope ["a"] [],scope ["a"] [("k", "h")],
          scope ["a"] [("k", "changed")],scope ["b"] [("k", "h")],
          scope ["a"] [("k", "h"),("j", "i")],scope ["a"] [("j", "i"),("k", "h")]] };
    hashes <- mapM (\value -> CrateGraph.hashRebuiltValue value >>= recursiveRight "rebuilt hash") variants;
    check "rebuilt hashes retain domains, list boundaries, order and Unicode"
      (length (nubBy eqString hashes) == length variants);
    check "framed allocation bound accepts exact size"
      (eqMaybe (\a b -> a == b) (CrateGraph.framedSize 6 0 ["a","b"]) (Just 6));
    check "framed allocation bound rejects one byte short"
      (isNothing (CrateGraph.framedSize 5 0 ["a","b"]));
    let { ordinary = Wire.VNode 999 [Wire.VBits (-1)] };
    expected <- QueryGraph.hashValue ordinary >>= recursiveRight "ordinary hash";
    actual <- CrateGraph.hashRebuiltValue ordinary >>= recursiveRight "fallback hash";
    check "unknown rebuilt shape retains ordinary encoding" (eqString expected actual);
    let { unknownScope = Wire.VNode 422 [Wire.VBits 1] };
    scopeExpected <- QueryGraph.hashValue unknownScope >>= recursiveRight "ordinary scope shape";
    scopeActual <- CrateGraph.hashRebuiltValue unknownScope >>= recursiveRight "fallback scope shape";
    check "non-text scope shape retains ordinary encoding" (eqString scopeExpected scopeActual);
    first <- CrateGraph.hashRebuiltMemo False CrateGraph.emptyRebuiltMemo (scope ["a"] [("k", "h")])
      >>= recursiveRight "initial scope hash";
    repeated <- CrateGraph.hashRebuiltMemo False (snd first) (scope ["a"] [("k", "h")])
      >>= recursiveRight "repeated scope hash";
    check "exact scope reuses validated digest" (eqString (fst first) (fst repeated));
    mapM_ (\value -> do {
      fresh <- CrateGraph.hashRebuiltValue value >>= recursiveRight "changed scope fresh hash";
      changed <- CrateGraph.hashRebuiltMemo False (snd repeated) value >>= recursiveRight "changed scope cached hash";
      check "scope memo preserves changed metadata and dependency hashes"
        (eqString fresh (fst changed) && not (eqString (fst repeated) (fst changed)))
    }) [scope ["b"] [("k", "h")],scope ["a"] [("k", "new")],
        scope ["a"] [],inventory ["a"],unknownScope];
    invalidCached <- CrateGraph.hashRebuiltMemo False (snd repeated)
      (Wire.VNode 423 [inventory ["a"],Wire.VNode 1 [Wire.VNode (-1) []]]);
    check "scope memo still rejects invalid new wire value" (isLeft invalidCached);
    invalid <- CrateGraph.hashRebuiltValue (Wire.VNode (-1) []);
    check "rebuilt hash preserves wire admission rejection" (isLeft invalid)
  };
  declarationInventoryChecks :: IO ();
  declarationInventoryChecks = do {
    let { names = ["z", "alpha", "a", "last"];
      equation name = P.Equation name [] Nothing (SIntLit 1);
      declarations ns = map (\name -> (name, Nothing, SIntLit 1)) ns;
      moduleFor ns ds cs = SourceModule "Inventory.hs" (Just "Inventory") Nothing
        [] ds cs [] (declarations ns) Nothing SharedHaskellV1 emptySourceFrontendDecls;
      duplicate result = case result of {
        Left message -> eqString message "Inventory: duplicate declaration";
        Right _ -> False
      } };
    grouped <- recursiveRight "distinct declaration inventory" (P.groupValues (map equation names));
    check "group inventory preserves source order"
      (eqList eqString (map (\(name, _, _) -> name) grouped) names);
    check "separated equations retain their duplicate diagnostic"
      (case P.groupValues (map equation ["z", "a", "z"]) of {
        Left message -> eqString message "function equations must be contiguous; duplicate value declaration";
        Right _ -> False
      });
    check "preconstructed shared module rejects duplicate values"
      (case P.validateSharedModule (moduleFor ["f", "f"] [] []) of {
        Left message -> eqString message "duplicate value declaration"; Right _ -> False
      });
    let { open = Just (SAnnotation ["a"] (STVar "a"));
          raw rhs = SourceModule "Inventory.hs" (Just "Inventory") Nothing [] [] [] []
            [("f", open, rhs)] Nothing SharedHaskellV1 emptySourceFrontendDecls };
    check "preconstructed recursive group requires a closed signature"
      (case P.validateSharedModule (raw (SVar "f")) of {
        Left message -> eqString message "recursive definition f requires an explicit closed signature";
        Right _ -> False
      });
    check "preconstructed nonrecursive annotation keeps its scope"
      (isRight (P.validateSharedModule (raw (SIntLit 1))));
    let { slot = Index.fromInt 3; span = SourceSpan "pkg" "Inventory" "Inventory.hs" 1 1 1 2;
          scoped rhs = SDeclScope [slot] (SLet "x" rhs (SCallSite "f" span (SGlobal slot "f")));
          core = scoped (SIntLit 1) };
    check "surface lowering preserves declaration IDs, hints and spans"
      (case Surface.lowerExpression core of {
        Right result -> SourceEquality.eqSExprBits result core; Left _ -> False
      });
    check "surface lowering finds equations inside a scope"
      (case Surface.lowerExpression (scoped (SEquations [])) of {
        Left message -> eqString message "function has no equations"; Right _ -> False
      });
    check "adjacent equations still form one declaration"
      (accept "choose True = 1\nchoose False = 2");
    let { large = map (\n -> "value" ++ showInt n) (range 0 1023) };
    check "large distinct module inventory" (isRight (Modules.locals (moduleFor large [] [])));
    check "identical duplicate entity cannot disappear in a set"
      (duplicate (Modules.locals (moduleFor (append large ["value0"]) [] [])));
    check "duplicate final key is rejected"
      (duplicate (Modules.locals (moduleFor (append large ["value1023"]) [] [])));
    let { thing = DataDecl "Thing" [] [ConstructorDecl "Thing" []] };
    check "type and constructor may share their spelling"
      (isRight (Modules.locals (moduleFor [] [thing] [])));
    check "constructor and value share the term namespace"
      (duplicate (Modules.locals (moduleFor ["Thing"] [thing] [])));
    check "class and datatype share the type namespace"
      (duplicate (Modules.locals (moduleFor [] [thing] [SClassDecl "Thing" [] [] []])));
    check "method and value share the term namespace"
      (duplicate (Modules.locals (moduleFor ["method"] []
        [SClassDecl "Class" [] [] [("method", STVar "a")]])))
  };
  -- Unified infix parser + fixity resolver equivalence checks. The 21 shared
  -- value operators plus (:) must preserve exact precedence, associativity,
  -- call-site spans, residual tokens and non-associative comparison errors.
  precedenceParserChecks :: IO ();
  precedenceParserChecks = let {
    at choices = Parsing.pMap (\(location, operator) a b ->
      SApp (SApp (SCallSite (P.operatorLeaf operator) location
        (SVar (P.sourceOperatorName operator))) a) b)
      (Parsing.pTry (do {
        (location, name) <- P.operatorReferenceSpan;
        if elem eqString (P.referenceLeaf name) choices then Parsing.pPure (location, name) else Parsing.pFail "operator at another precedence"
      }));
    product = Parsing.pChainl P.operand (at ["*","/","%"]);
    sum = Parsing.pChainl product (at ["+","-"]);
    concatOp = Parsing.pChoice (Parsing.pMap (\_ -> P.sourceConsExpression) (Parsing.pToken ":")) (at ["++"]);
    joined = Parsing.pChainr sum concatOp;
    comparisons = ["==","/=","<","<=",">",">="];
    level4Ops = append comparisons ["<*>","<$","*>","<*"];
    level4 = do {
      first <- joined;
      rest <- Parsing.pMany (do {
        (location, op) <- Parsing.pTry (do {
          (location, op) <- P.operatorReferenceSpan;
          if elem eqString (P.referenceLeaf op) level4Ops
          then Parsing.pPure (location, op)
          else Parsing.pFail "operator at another precedence"
        });
        value <- joined;
        Parsing.pPure (location, op, value)
      });
      when (length rest > 1 && any (\(_, op, _) -> elem eqString (P.referenceLeaf op) comparisons) rest)
        (Parsing.pFail "ambiguous use of a non-associative comparison operator");
      Parsing.pPure (foldl (\left (_, op, right) -> P.namedOperator op left right) first rest)
    };
    conjunction = Parsing.pChainr level4 (at ["&&"]);
    disjunction = Parsing.pChainr conjunction (at ["||"]);
    reference = Parsing.pChainl disjunction (at [">>=",">>"]);
    fullRef = Parsing.pChainr reference (at ["$"]);
    remaining = \(Parsing.ParseState _ tokens _ _ _ _ _ _) -> map Lexer.tokenText tokens;
    sameState = \a b -> Parsing.stateOffset a == Parsing.stateOffset b && eqList eqString (remaining a) (remaining b);
    isUpperStart s = stringLength s > 0 && stringCodeAt s 0 >= 65 && stringCodeAt s 0 <= 90;
    placeTokens col prev words = case words of {
      [] -> [];
      word : rest -> let {
        attach = eqString prev "." ||
          (isUpperStart prev && stringLength word > 0 && stringCodeAt word 0 == 46);
        startCol = if attach then col else col + 1;
        endCol = startCol + stringLength word
      } in Lexer.Token word 3 startCol 3 endCol : placeTokens endCol word rest
    };
    agrees = \spellings -> let {
      tokens = placeTokens 1 "" spellings;
      start = Parsing.initialParseState "Prec.hs" tokens (Lexer.Token "" 4 1 4 1) SharedHaskellV1 "Prec" "pkg"
    } in case (Parsing.pRun fullRef start, Parsing.pRun P.surfaceInfixExpr start) of {
      (Parsing.PSuccess a end used, Parsing.PSuccess b next more) ->
        used == more && sameState end next && SourceEquality.eqSExprBits a b;
      (Parsing.PFailure a end used, Parsing.PFailure b next more) ->
        used == more && sameState end next &&
        (eqString a b ||
          (eqString a "ambiguous use of a non-associative comparison operator" &&
           eqString b "ambiguous operators of equal precedence; add parentheses"));
      _ -> False
    };
    operators = append [":"] Lexer.sharedValueOperators;
    combinations = concatMap (\a -> map (\b -> ["x",a,"y",b,"z",")"]) operators) operators;
    examples = [[],["x"],["x","M",".","+","y"],["x","M",".+","y"],["x","M",".","N",".++","y"],["M",".","x","+","y"],["x","+"],
      ["x","<","y","==","z"],["(","x","+","y",")","*","z"],["(",")"],["(","-","1",")"],
      ["(","+",")","x"],["(",",",")"],["1.5",";"],["f","[","x",",","y","]"],["(","let"],["1","(","x"]]
  } in do {
    mapM_ (\s -> check ("shared infix precedence, associativity, spans, residual tokens and errors: " ++ intercalate " " s) (agrees s))
      (append examples combinations);
    check "trailing dot fails infix parse"
      (case Parsing.pRun P.surfaceInfixExpr
         (Parsing.initialParseState "Prec.hs"
            [Lexer.Token "x" 3 5 3 6, Lexer.Token "M" 3 10 3 11, Lexer.Token "." 3 11 3 12]
            (Lexer.Token "" 4 1 4 1) SharedHaskellV1 "Prec" "pkg") of {
         Parsing.PFailure _ _ _ -> True;
         _ -> False
       });
    check "spaced trailing dot fails infix parse"
      (case Parsing.pRun P.surfaceInfixExpr
         (Parsing.initialParseState "Prec.hs"
            [Lexer.Token "x" 3 5 3 6, Lexer.Token "M" 3 10 3 11, Lexer.Token "." 3 15 3 16]
            (Lexer.Token "" 4 1 4 1) SharedHaskellV1 "Prec" "pkg") of {
         Parsing.PFailure _ _ _ -> True;
         _ -> False
       })
  };
  applicationParserChecks :: IO ();
  applicationParserChecks = let {
    reference = Parsing.pBind P.atom (\first -> Parsing.pMap (foldl SApp first) (Parsing.pMany P.atom));
    remaining = \(Parsing.ParseState _ tokens _ _ _ _ _ _) -> map Lexer.tokenText tokens;
    sameState = \a b -> Parsing.stateOffset a == Parsing.stateOffset b &&
      eqList eqString (remaining a) (remaining b);
    agrees expected actual syntax spellings = let {
      tokens = zipWith (\col spelling -> Lexer.Token spelling 3 col 3 (col + stringLength spelling))
        (range 1 (length spellings)) spellings;
      state = Parsing.initialParseState "App.hs" tokens (Lexer.Token "" 4 1 4 1) syntax "App" "pkg"
    } in case (Parsing.pRun expected state, Parsing.pRun actual state) of {
      (Parsing.PSuccess a end used, Parsing.PSuccess b next more) ->
        used == more && sameState end next && SourceEquality.eqSExpr a b;
      (Parsing.PFailure a end used, Parsing.PFailure b next more) ->
        used == more && sameState end next && eqString a b;
      _ -> False
    };
    examples = append (map (\stop -> ["f","x",stop,"y"]) [")",",",";","}","]"])
      [[],[")"],["f"],["f","(","g","x",")","y"],["f","(",")"],
       ["f","("],["f","[","x",","],["f","then"],["f","M",".","g"]];
    equations = append examples [
      ["Fork","(","Tip","x",")","(","Tip","x",")",";","next"],
      ["Z9'","(","A_","(","B1","x",")",")","}"],["True","(","A","x",")",";"],
      ["Node","M",".","Leaf",";"],["Node","(","x",",","Leaf",")"],["Node","(","Leaf"],
      ["f","(","g","(","x",")",")","x",";","next"],["if","x","then","y","else","z"],
      ["f","(","x",",","y",")"],["x","::","Int"],["x","+",")"],["x","}"],
      ["f","0xff","3.25","9e-2"],["x","(","let","{","x","=","1","}","in","x",")"],
      ["M",".","f","x"],["x",":::", "y"],["f","(","(","g","x",")",")","x",")"]];
    profiles = [SharedHaskellV1, MetadataSyntax, MlfHaskellV1]
  } in do {
    check "application tree, residual tokens and committed failures"
      (all (\syntax -> all (agrees reference P.application syntax) examples) profiles);
    check "equation RHS tree, coordinates, remaining tokens and committed failures"
      (all (\syntax -> all (agrees P.expr P.equationExpression syntax) equations) profiles);
    check "scanned source equation constructors, coordinates and general grammar fallback"
      (all (\syntax -> all (agrees P.expr (P.equationExpressionWith True) syntax) equations) profiles)
  };
  finalGeometryChecks :: IO ();
  finalGeometryChecks = do {
    let { texts = \glyph -> Wire.VNode 8 (replicate 40 (Wire.VText
              (concatStringList (replicate 65536 glyph))));
      ascii = texts "a"; multibyte = texts (stringFromCode 128512) };
    check "source geometry charges UTF-8 bytes independently of node count" (case
      (Source.smallFinalValue ascii, Source.smallFinalValue multibyte) of {
        (Just False, Nothing) -> True; _ -> False });
    check "full graph admits the shared ASCII and multibyte trees"
      (all (\raw -> isRight (Wire.planGraph Wire.defaultLimits [raw])) [ascii,multibyte]);
    check "legacy task-list geometry preserves its four-unit scalar budget"
      (case (Source.smallFinalTasks [(1, False, [Wire.VText "x"])] 5 1 False, Source.smallFinalTasks [(1, False, [Wire.VText "x"])] 4 1 False) of {
        (Just False, Nothing) -> True; _ -> False })
  };
  mlfHeader :: String;
  mlfHeader = "-- mlf:syntax mlf-haskell-v1\n";
  mlfParse body = P.parseInlineModule "script.emlf" (mlfHeader ++ body);
  mlfInt text = mlfScriptInt ("import MLF.Primitive\n" ++ text);
  mlfScriptInt text expected = do {
    result <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf" (mlfHeader ++ text);
    case result of {
      Left err -> check (text ++ " / " ++ C.prettyError err) False;
      Right compiled -> groundLocalInt text (C.compiledTerm compiled) expected
    }
  };
  mlfTypeError text = do {
    result <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf" (mlfHeader ++ "import MLF.Primitive\n" ++ text);
    check ("expected type error for " ++ text) (case result of {
      Left (CompileError Inference _) -> True; _ -> False
    })
  };
  mlfMinusChecks = do {
    mlfInt "let y = -5 in y" (-5);
    mlfInt "case [-1, -2] of { [a,b] -> a + b; _ -> 0 }" (-3);
    mlfInt "case (-1, 2) of { (a,b) -> (-a + b) }" 3;
    mlfInt "negate x = 100\nf x = x + 1\n-f 2 + 5" 2;
    mlfInt "case 1 of { _ -> -5 }" (-5);
    mlfInt "case (-1) of { -1 -> -5; _ -> -1 }" (-5);
    mlfInt "case ((-1),[-1,2]) of { (-1,-1:x:_) -> x; _ -> 0 }" 2;
    check "both profiles accept negative integers only in full patterns"
      (all accept ["main = case 0 of { -1 -> 0; _ -> 1 }",
                   "main = case 0 of { (-1) -> 0; _ -> 1 }", "f (-1) = 1"] &&
       reject "f -1 = 1" &&
       all (\p -> let { body = "main = case 0 of { " ++ p ++ " -> 0; _ -> 1 }" }
                   in reject body && isLeft (mlfParse body)) ["+1","-x","-1.0"]);
    checkIO "shared negative integer pattern matches a negative literal"
      (evaluatesInt "main = case (-1) of { -1 -> 42; _ -> 0 }" 42);
    mlfInt "(-1 + 2) + (- 1)" 0;
    mlfInt "(-) 1 4" (-3);
    mlfTypeError "(\\x -> -x) (2.5 :: Double)";
    let {
      parseExpr = P.parseExprWithProfile MlfHaskellV1 "script.emlf";
      primScope = case Modules.standaloneBuiltinScope [] of {
        Right (_, env, _) -> env;
        Left _ -> Modules.emptyInterface
      };
      resolveMlfExpr text = do {
        parsed <- parseExpr text;
        Modules.resolveMlfInfixExpr
          (Modules.union primScope
             (Modules.interface [Modules.Entity "Test" "x" Modules.Value, Modules.Entity "Test" "y" Modules.Value]))
          Modules.builtinEntityFixities parsed
      }
    };
    check "prefix minus encloses multiplication" (case resolveMlfExpr "-x * y" of {
      Right (SApp (SApp (SPrimitive PSubInt) (SIntLit 0)) (SApp (SApp (SCallSite "*" _ _) _) _)) -> True;
      _ -> False });
    check "parenthesized prefix minus stays inside multiplication" (case resolveMlfExpr "(-x) * y" of {
      Right (SApp (SApp (SCallSite "*" _ _) (SApp (SApp (SPrimitive PSubInt) (SIntLit 0)) _)) _) -> True;
      _ -> False });
    check "negative Double literal keeps its sign bit" (case resolveMlfExpr "-0.0" of {
      Right (SDoubleLit d) -> doubleToBits d == (-9223372036854775808); _ -> False });
    check "negative fractional exponent" (case resolveMlfExpr "-2.5e-2" of {
      Right (SDoubleLit d) -> eqDouble d (negateDouble 0.025); _ -> False });
    check "prefix sign boundaries"
      (all (\text -> isLeft (resolveMlfExpr text)) ["x * -y","x + -y","- - x","+1"] &&
       all (\text -> isRight (resolveMlfExpr text)) ["x * (-y)","x + (-y)","- (- x)","x $ -y","x == -1"]);
    check "shared prefix minus boundary" (all reject ["main = -1","main = (-2.5)","main = (-1, 2)"])
  };
  mlfWhereChecks = do {
    mlfInt "f x | ok = y | otherwise = 0 where { y = twice x; ok = y > 0; twice a = a + a }\nf 21" 42;
    mlfInt "f x\n  | ok = y\n  | otherwise = 0\n  where\n    y = twice x\n    ok = y > 0\n    twice a = a + a\nf 21" 42;
    mlfInt "f True = y where { y = 2 }\nf False = y where { y = 40 }\nf True + f False" 42;
    mlfInt "f n = yes n where { yes k = if k == 0 then 42 else no (k-1); no k = yes k }\nf 2" 42;
    mlfInt "f x = case x of { _ -> y } where { y = g where { g = 42 } }\nf True" 42;
    mlfInt "class Test a where { test :: a -> Int }\ninstance Test Int where { test n = twice n where { twice k = k + k } }\ntest (21 :: Int)" 42;
    check "where closes the final implicit do" (isRight (mlfParse
      "f n = do\n  ioReturn y\n  where\n    y = n"));
    check "where requires an indented nonempty block" (all (\s -> isLeft (mlfParse s))
      ["f x = x where {}", "f x = x\n  where\ng = 1"]);
    check "shared guarded equation with where remains excluded" (reject "f x | True = y where { y = x }\nmain = f 1");
    let { escapes s = do {
      result <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf" (mlfHeader ++ s);
      check ("where scope: " ++ s) (case result of { Left (CompileError ModuleResolution _) -> True; _ -> False })
    } };
    escapes "f True = y where { y = 1 }\nf False = y\nf False";
    escapes "class Test a where { first :: a -> Int; second :: a -> Int }\ninstance Test Int where { first n = y where { y = n }; second n = y }\nsecond (1 :: Int)"
  };
  mlfPatternChecks = do {
    mlfInt "let { (a,b) = (q,2); q = 40 } in a+b" 42;
    mlfInt "let { (x,y) = (1,x) } in y" 1;
    mlfInt "data Maybe a = Nothing | Just a\nlet { Just x = Nothing } in 7" 7;
    mlfInt "data Maybe a = Nothing | Just a\nlet { w@(Just x) = Just 4 } in case w of { Just n -> x+n; _ -> 0 }" 8;
    mlfInt "data Maybe a = Nothing | Just a\nlet { a :: Int; (Just a, ~(_,b)) = (Just 40,(1,2)) } in a + b" 42;
    mlfInt "let { (a :: Int) = 42; _ = 1 / 0 } in a" 42;
    mlfInt "f n = a + b where { (a,b) = (n,2) }\nf 40" 42;
    mlfInt "case [a+b | let { (a,b) = (40,2) }] of { [n] -> n; _ -> 0 }" 42;
    mlfInt "let { (identity,k) = (\\x -> x,2); a = identity 40; b = identity True } in if b then a+k else 0" 42;
    mlfTypeError "data Maybe a = Nothing | Just a\nlet { Just _ = True } in 7";
    mlfTypeError "data Maybe a = Nothing | Just a\nlet { Just x = True } in 7";
    forced <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "data Maybe a = Nothing | Just a\nlet { Just x = Nothing } in (x :: Int)");
    case forced of {
      Left err -> check (C.prettyError err) False;
      Right compiled -> do {
        let { term = C.compiledTerm compiled };
        state <- recursiveRight "local pattern runtime data" (Runtime.prepare False term);
        check "demanding a failed pattern projection" (case Runtime.evaluate (fst state) (Runtime.REnv M.empty) (X.erase term) of {
          Left message -> eqString "Irrefutable pattern failed" message; _ -> False })
      }
    };
    mlfInt "data Box a = Box a\ndata Maybe a = Nothing | Just a\ncase do { let { Just x = Nothing }; Box 42 } of { Box n -> n }" 42;
    mlfInt "case do { let { (a,b) = (q,2); q = 40 }; [a+b] } of { [n] -> n; _ -> 0 }" 42;
    mlfInt "case do { let { (_,x) = (1,42) }; [x] :: [Int] } of { [n] -> n; _ -> 0 }" 42;
    let { constrained = "import MLF.Primitive\nf :: forall a. a -> Int\nf x = let { \"a\" = x } in 7\nf True" };
    constraint <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf" (mlfHeader ++ constrained);
    check "unused pattern retains its dictionary obligations" (case constraint of {
      Left (CompileError Inference _) -> True; Left (CompileError Resolution _) -> True; _ -> False });
    let { classDecl = "class C a where { f :: a -> Int }\n";
          missing text = do {
            result <- C.compileWithPrelude ImplicitPrelude "Main.emlf"
              (mlfHeader ++ "module Main where\nimport MLF.Primitive\n" ++ classDecl ++ text);
            case result of {
              Left err -> let { message = C.prettyError err;
                    missingInstance = "no instance or given constraint for " } in
                check (text ++ " / " ++ message)
                  ((recursiveStartsWith "Resolution: Main.emlf:" message ||
                    recursiveStartsWith "Verification: Resolution: " message) &&
                   recursiveContains missingInstance message);
              Right _ -> check ("missing C () accepted for " ++ text) False
            }
          } };
    mapM_ missing ["main = let _ = f () in 7","main = let ~_ = f () in 7",
      "main = do { let { _ = f () }; printInt 7 }","main = 7 where { _ = f () }",
      "main = [7 | let { _ = f () }]"];
    mlfInt (classDecl ++ "instance C () where { f u = 3 }\nlet _ = f () in 7") 7;
    mlfInt "let _ = (panic \"unused\" :: Int) in 7" 7;
    check "layout do-let with a following statement" (isRight (mlfParse
      "main = do\n  let (x,y) = (40,2)\n  printInt (x+y)"));
    check "invalid local pattern declarations" (all (\s -> isLeft (mlfParse s))
      ["let { (a,a) = (1,2) } in a","let { (a,b) = (1,2); a z = z } in b",
       "let { (a,b) = (1,2); (b,c) = (2,3) } in a","let { a :: Int; (b,c) = (1,2) } in b",
       "module M where { (x,y) = (1,2) }",
       "main = case (do { let (a, b) = (40, 2); [a + b] }) of { [n] -> n; _ -> 0 }",
       "main = case (do { let x = 1; [x] }) of { [n] -> n; _ -> 0 }"]);
    check "mlf layout enforces unified Haskell 2010 offside rules"
      (all (\s -> case mlfParse s of {
        Left msg -> recursiveContains "an explicit brace cannot close" msg;
        Right _ -> False
      })
        ["main = do { ioReturn 1; do\n  ioReturn 2 }",
         "main = case True of { True -> case False of\n  False -> 1 }",
         "main = do {\n  case True of\n    True -> ioReturn 1\n    False -> ioReturn 0\n    }",
         "main = do {\n  case True of\n    True -> ioReturn 1\n    False -> ioReturn 0\n      }",
         "main = do {\n  case True of\n    True -> do\n      ioReturn 1\n     }",
         "main = do {\n  case True of\n    True -> do\n      ioReturn 1\n    }"] &&
       all (\s -> case P.parseModule "Example.hs" (source s) of {
        Left msg -> recursiveContains "an explicit brace cannot close" msg;
        Right _ -> False
      })
        ["main = do { ioReturn 1; do\n  ioReturn 2 }",
         "main = do {\n  case True of\n    True -> ioReturn 1\n    False -> ioReturn 0\n    }",
         "main = do {\n  case True of\n    True -> ioReturn 1\n    False -> ioReturn 0\n      }",
         "main = do {\n  case True of\n    True -> do\n      ioReturn 1\n     }",
         "main = do {\n  case True of\n    True -> do\n      ioReturn 1\n    }"] &&
       all (\s -> isLeft (mlfParse s))
        ["f x = case x of True -> y where y = 1",
         "f x = case x of\n  True -> y\n    where y = 1",
         "main = let rec { x :: Int; x = x } in 1"] &&
       all (\s -> isRight (mlfParse s) && accept s)
        ["main = do {\n  case True of\n    True -> ioReturn 1\n    False -> ioReturn 0\n}",
         "main = do {\n  case True of\n    True -> do\n      ioReturn 1\n}",
         "main = do {\n  case True of\n    True -> do\n      ioReturn 1\n    False -> ioReturn 0\n}",
         "main = do {\n  case True of\n    True -> ioReturn 1;\n    False -> ioReturn 0;\n}"] &&
       all (\s -> isRight (mlfParse s))
        ["f x = case x of\n  True -> y\n  where y = 1",
         "main = do { let { x = 1 }; ioReturn x }",
         "module A where { data Flag = On; On .+ x = x }"] &&
       isLeft (mlfParse "module A where { data Flag = On; On.+ x = x }"));
    check "shared local pattern bindings accept let, do-let, and where" (all accept
      ["main = let { (a,b) = (1,2) } in a","main = do { let { (a,b) = (1,2) }; ioReturn a }",
       "main = [a | let { (a,b) = (1,2) }]","main = a where { (a,b) = (1,2) }"])
  };
  mlfRangeChecks = do {
    let { exact elements pattern = mlfInt ("case " ++ elements ++ " of { " ++ pattern ++ " -> 1; _ -> 0 }") 1 };
    exact "[1..3]" "[1,2,3]";
    exact "[1,3..6]" "[1,3,5]";
    exact "[5,3..1]" "[5,3,1]";
    exact "[2..1]" "[]";
    exact "[3,3..5]" "3 : 3 : 3 : _";
    exact "[3,3..2]" "[]";
    mlfInt "hi = 9223372036854775807\nlo = -hi - 1\ncase ([hi-1..hi], [lo+1,lo..lo], [lo,hi..hi], [hi,lo..lo]) of { ([a,b],[c,d],[e,f],[g,h]) -> if b == hi && d == lo && f == hi && h == lo then 42 else 0; _ -> 0 }" 42;
    mlfInt "case [1..case [2..3] of { [_,n] -> n; _ -> 0 }] of { [1,2,3] -> 42; _ -> 0 }" 42;
    mlfTypeError "[1.0..2.0]";
    check "range and collection delimiters" (all (\s -> isRight (mlfParse s))
      ["[1..]","[1,3..]","[1,2,3]","[x | x <- [1..3]]","module M (T(..)) where { data T = T }"] &&
      all (\s -> isLeft (mlfParse s)) ["[1 .. 2, 3]","[1, .. 3]"]);
    check "shared ranges require a start and at most two initial values"
      (all accept ["main = [1..3]","main = [1,3..5]","main = [1..]","main = [1,3..]"] &&
       all reject ["main = [..]","main = [1 .. 2, 3]","main = [1, .. 3]"]);
    checkIO "shared bounded ranges use wide steps in both directions"
      (evaluatesInt "lo = 0 - 9223372036854775807 - 1\nhi = 9223372036854775807\nmain = case ([lo,hi..hi],[hi,lo..lo],[3..2],[1..3]) of { ([_,h],[_,l],[],[1,2,3]) -> if h == hi && l == lo then 42 else 0; _ -> 0 }" 42)
  };
  mlfFixityChecks = let {
    -- Independently tabulate the contract, then inspect the post-resolution
    -- tree for every pair. A negative direction associates left, zero is
    -- non-associative.
    levels = [(9, 1, ["."]),(9, (-1), ["%%"]),(7, (-1), ["*","/","%"]),
      (6, (-1), ["+","-"]),(6, 1, ["<>"]),(5, 1, [":","++"]),
      (4, 0, ["==","/=","<","<=",">",">="]),(4, (-1), ["<$>","<*>","<$","*>","<*"]),
      (3, 1, ["&&"]),(2, 1, ["||"]),(1, (-1), [">>=",">>"]),(0, 1, ["$"])];
    operators = concatMap (\(p, d, ns) -> map (\n -> ((p :: Int), (d :: Int), n)) ns) levels;
    primScope = case Modules.standaloneBuiltinScope [] of {
      Right (_, env, _) -> env;
      Left _ -> Modules.emptyInterface
    };
    customDot = Modules.Entity "Test" "." Modules.Value;
    customPct = Modules.Entity "Test" "%%" Modules.Value;
    customSemi = Modules.Entity "Test" "<>" Modules.Value;
    customFmap = Modules.Entity "Test" "<$>" Modules.Value;
    testEnv = Modules.union primScope
      (Modules.interface [customDot, customPct, customSemi, customFmap,
        Modules.Entity "Test" "a" Modules.Value,
        Modules.Entity "Test" "b" Modules.Value,
        Modules.Entity "Test" "c" Modules.Value]);
    testFixities = M.union Modules.compareEntity
      (M.fromList Modules.compareEntity
         [(customDot, InfixRight 9), (customSemi, InfixRight 6), (customFmap, InfixLeft 4)])
      Modules.builtinEntityFixities;
    agrees (p, d, op) (q, e, next) = let {
      expected = if p > q then (-1) else if p < q then 1 else if d == e then d else 0
    } in case bindEither (P.parseExprWithProfile MlfHaskellV1 "fixity" ("a " ++ op ++ " b " ++ next ++ " c"))
           (Modules.resolveMlfInfixExpr testEnv testFixities) of {
      Left _ -> expected == 0;
      Right (SApp (SApp _ (SApp (SApp _ _) _)) _) -> expected == (-1);
      Right (SApp (SApp _ _) (SApp (SApp _ _) _)) -> expected == 1;
      _ -> False
    }
  } in check "scoped MLF operator table and all pairwise associativity conflicts"
    (all (\a -> all (agrees a) operators) operators);
  mlfOperatorChecks = do {
    mlfFixityChecks;
    mlfInt "((+ 1) 2) + ((1 +) 2)" 6;
    mlfInt "(1 -) 3" (-2);
    mlfInt "let { (%%) x y = x - y } in (10 %%) 3" 7;
    mlfScriptInt "a %% b = a - b\n(%%) 10 1 %% 2" 7;
    mlfInt "(.) f g x = f (g x)\n((+ 2) . (10 -)) 3" 9;
    mlfInt "let { section0 = 40 } in (section0 +) 2" 42;
    mlfInt "let { (+) a b = a - b } in (10 + 3) - ((+) 10 3) + ((10 +) 3)" 7;
    mlfInt "let { infixl 6 +; (+) a b = a - b } in (10 + 3) - ((+) 10 3) + ((10 +) 3)" (-7);
    mlfInt "let { (-) a b = 100 } in (\\x -> -x) 2" (-2);
    mlfInt "case ((: []) 2, (1 :) []) of { ([a],[b]) -> a+b; _ -> 0 }" 3;
    mlfInt "(1 * 2 +) 40" 42;
    mlfInt "let { x - 1 = x; x - y = addInt x y } in 10 - 1" 10;
    mlfInt "let { (.) a b = addInt a b; x = 4 } in (1 . x) + (1 . x)" 10;
    mlfInt "let { (.) a b = if eqDouble a 1.5 then b else 0; x = 4 } in 1.5 . x" 4;
    check "spaced points after numbers retain independent token boundaries"
      (case Lexer.scanMlfTokens "script.emlf" "1.5 1..10 (1 . x)" of {
        Right (Lexer.Scanned ts _) -> eqList eqString (map Lexer.tokenText ts)
          ["1.5","1","..","10","(","1",".","x",")"];
        _ -> False });
    check "numeric-dot boundary checks are unified across shared and MLF profiles"
      (all (\s -> isLeft (Lexer.scanValidatedSharedTokens "Example.hs" s) &&
                  (case Lexer.scanMlfTokens "Example.emlf" s of {
                    Left msg -> recursiveContains "malformed numeric token boundary" msg;
                    Right _ -> False
                  }))
         ["1.x","1. x","(1.)","1.5.x","1x"]);
    let {
      parseExpr = P.parseExprWithProfile MlfHaskellV1 "p";
      primScope = case Modules.standaloneBuiltinScope [] of {
        Right (_, env, _) -> env;
        Left _ -> Modules.emptyInterface
      };
      mDot = Modules.Entity "M" "." Modules.Value;
      mPct = Modules.Entity "M" "%%" Modules.Value;
      tDot = Modules.Entity "Test" "." Modules.Value;
      tPct = Modules.Entity "Test" "%%" Modules.Value;
      tSemi = Modules.Entity "Test" "<>" Modules.Value;
      tFmap = Modules.Entity "Test" "<$>" Modules.Value;
      checkEnv = Modules.union primScope
        (Modules.union
           (Modules.qualify "M" (Modules.interface [mDot, mPct]))
           (Modules.interface [tDot, tPct, tSemi, tFmap,
             Modules.Entity "Test" "a" Modules.Value, Modules.Entity "Test" "b" Modules.Value,
             Modules.Entity "Test" "c" Modules.Value, Modules.Entity "Test" "f" Modules.Value,
             Modules.Entity "Test" "g" Modules.Value, Modules.Entity "Test" "x" Modules.Value]));
      checkFixities = M.union Modules.compareEntity
        (M.fromList Modules.compareEntity
           [(tDot, InfixRight 9), (mDot, InfixRight 9),
            (tSemi, InfixRight 6), (tFmap, InfixLeft 4)])
        Modules.builtinEntityFixities;
      resolveExpr text = bindEither (parseExpr text) (Modules.resolveMlfInfixExpr checkEnv checkFixities)
    };
    check "qualified operator span and dotted leaf" (case resolveExpr "f M.. g" of {
      Right (SApp (SApp (SCallSite "." (SourceSpan _ _ "p" 1 3 1 6) (SVar "M..")) _) _) -> True; _ -> False });
    check "prefix and section preserve the actual operator spelling" (case (parseExpr "(A.B.<.>)", resolveExpr "(M.%% 3)") of {
      (Right (SCallSite "<.>" (SourceSpan _ _ _ 1 2 1 9) (SVar "A.B.<.>")), Right (SLam _ _ (SApp (SApp (SCallSite "%%" (SourceSpan _ _ _ 1 2 1 6) (SVar "M.%%")) _) _))) -> True; _ -> False });
    check "ordinary and qualified dots" (all (\s -> isRight (parseExpr s))
      ["Just . f", "(Just .)", "Just .+ x", "M.f", "(M.<$>)","(M..)","x M.<$> y","(1 M.%%)","((1+2) *)"]);
    check "malformed qualified dot adjacency rejected in MLF"
      ((case Lexer.scanMlfTokens "Q.emlf" "M. f" of { Left msg -> recursiveContains "whitespace after the dot" msg; Right _ -> False }) &&
       (case Lexer.scanMlfTokens "Q.emlf" "M." of { Left msg -> recursiveContains "incomplete qualified name" msg; Right _ -> False }) &&
       (case Lexer.scanMlfTokens "Q.emlf" "M .x" of { Left msg -> recursiveContains "whitespace before the dot" msg; Right _ -> False }) &&
       all (\s -> isLeft (mlfParse s))
         ["module A where\nimport B . C\nmain = 1",
          "module A where\nimport B\n.C\nmain = 1",
          "module A where\nimport B.\nmain = 1",
          "main = (Just.)"]);
    check "ambiguous operators and malformed sections"
      (all (\s -> isLeft (resolveExpr s))
         ["a <> b + c","a + b <> c","a < b < c","a <$> b == c","a . b %% c",
          "(1 + 2 *)","(* 1 + 2)","(- x *)","(* - x)","(+ 1 + 2)","(1 : 2 :)","(1 == 2 ==)"] &&
       all (\s -> isRight (resolveExpr s))
         ["((1 + 2) *)","(* (1 + 2))","((- x) *)","(- x +)","(* (- x))","($ - x)","(+ 1 * 2)","(++ \"a\" ++ \"b\")","(1 * 2 +)"] &&
       all (\s -> isLeft (parseExpr s))
         ["(->)","(=>)","(..)","(:+:)","(`mod`)","(`Pair`)","a `M.+` b","a `M.` b","a `mod b"]);
    check "backtick infix expressions, qualified spans, fixity, and sections"
      ((case P.parseExprWithProfile MlfHaskellV1 "p" "a `M.mod` b" of {
          Right (SInfixChain _ [(SInfixItem "M.mod" False (Just (SourceSpan _ _ "p" 1 3 1 10)), _)]) -> True; _ -> False
        }) &&
       all (\s -> isRight (parseExpr s))
         ["a `mod` b","a `M.mod` b","a `Pair` b","a `M.Pair` b",
          "(a `mod`)","(`mod` b)","(a `M.mod`)","(`M.mod` b)",
          "(a `Pair`)","(`Pair` b)","(Just `mod`)","(M.. x)","(x M..)","(M.f .)",
          "($ \\k -> k)","(. g . h)"]);
    mlfInt "let { infixl 1 `pick`; a `pick` b = a + b * 10 } in 1 + 2 `pick` 3 + 4" 73;
    mlfInt "let { (a `add3` b) c = a + b + c; ((a `add4` b) c) d = a + b + c + d } in (1 `add3` 2) 3 + ((10 `add4` 20) 3) 3" 42;
    mlfInt "data Pair a b = Pair a b\nlet { swap (a `Pair` b) = b `Pair` a; p = (40 `Pair`) 2 } in case swap p of { b `Pair` a -> a + b }" 42;
    mlfInt "data Pair a b = Pair a b\nlet { a `Pair` b = 40 `Pair` 2 } in a + b" 42;
    mlfInt "let { (~(a, ~(b, c))) = (10, (20, 12)); ~() = (panic \"unused\" :: ()); p@ ~(x, _) = (40, panic \"unused\" :: Int); ~q@(y, _) = (2, panic \"unused\" :: Int) } in a + b + c + x - 40 + y - 2" 42;
    check "parenthesized funlhs requires nonempty trailing args while pattern fallback stays intact"
      (all (\s -> isLeft (mlfParse s))
         ["(a `op` b) = a", "((a `op` b)) c = a", "(a + b) = a", "((a + b)) c = a",
          "((x) :: Int) %% z = x", "(((+)) :: Int -> Int -> Int) %% z = z",
          "z %% ((x) :: Int) = x"] &&
       all (\s -> isRight (mlfParse s))
         ["(a `op` b) c = a", "((a `op` b) c) d = a",
          "(:) x xs %% z = x", "z %% (:) x xs = x",
          "(,) x y %% z = x", "z %% (,) x y = x",
          "((:) x xs `op` z) w = x", "((,) x y `op` z) w = x",
          "(((:) x xs `op` z) w) u = x", "(((:) x xs) `op` z) w = x",
          "(x :: Int) %% z = x", "((+) :: Int -> Int -> Int) %% z = z",
          "main = let { (a : b) = [1, 2]; ((x, y)) = (3, 4); ((:) h t) = [5, 6] } in a + x + y + h"]);
    check "mixed infix binding head precedence and parenthesized controls"
      (let {
        linkOne src = case P.parseModule "Mixed.emlf" ("-- mlf:syntax mlf-haskell-v1\nmodule Mixed where\n" ++ src) of {
          Left _ -> False;
          Right m -> isRight (Modules.linkModules ImplicitPrelude [m])
        };
        pairDecl = "data Pair a b = Pair a b\n";
        qLib = "-- mlf:syntax mlf-haskell-v1\nmodule QLib where\ndata Pair a b = Pair a b\ninfixr 4 `Pair`\n";
        linkWithQ body = case (P.parseModule "QLib.emlf" qLib, P.parseModule "QMain.emlf" ("-- mlf:syntax mlf-haskell-v1\nmodule QMain where\nimport qualified QLib\n" ++ body)) of {
          (Right lm, Right mm) -> isRight (Modules.linkModules ImplicitPrelude [lm, mm]);
          _ -> False
        }
      } in
        not (linkOne (pairDecl ++ "infixr 4 `Pair`\ninfixl 7 `op`\nx `Pair` y `op` z = x\nmain = 1\n")) &&
        not (linkOne (pairDecl ++ "infixr 4 `Pair`\ninfixl 7 `op`\nx `op` y `Pair` z = x\nmain = 1\n")) &&
        not (linkOne (pairDecl ++ "infixl 6 `Pair`\ninfixr 6 `op`\nx `Pair` y `op` z = x\nmain = 1\n")) &&
        not (linkOne (pairDecl ++ "infixr 6 `Pair`\ninfixr 6 `op`\nx `Pair` y `op` z = x\nmain = 1\n")) &&
        not (linkOne (pairDecl ++ "infixl 6 `Pair`\ninfixl 6 `op`\nx `op` y `Pair` z = x\nmain = 1\n")) &&
        not (linkOne (pairDecl ++ "infix 6 `Pair`\ninfix 6 `op`\nx `Pair` y `op` z = x\nmain = 1\n")) &&
        not (linkOne "main = let { infixl 7 `op`; x : y `op` z = x } in [1] `op` 2\n") &&
        not (linkOne "infixl 7 `op`\n(:) x xs : ys `op` z = x\nmain = 1\n") &&
        not (linkWithQ "infixl 7 `op`\nx `QLib.Pair` y `op` z = x\nmain = 1\n") &&
        linkOne (pairDecl ++ "infixr 4 `Pair`\ninfixl 7 `op`\n(x `Pair` y) `op` z = x\nmain = 1\n") &&
        linkOne (pairDecl ++ "infixr 4 `Pair`\ninfixl 7 `op`\nx `op` (y `Pair` z) = x\nmain = 1\n") &&
        linkOne (pairDecl ++ "infixl 7 `Pair`\ninfixl 4 `op`\nx `Pair` y `op` z = x\nmain = 1\n") &&
        linkOne (pairDecl ++ "infixl 7 `Pair`\ninfixl 4 `op`\nx `op` y `Pair` z = x\nmain = 1\n") &&
        linkOne (pairDecl ++ "infixl 6 `Pair`\ninfixl 6 `op`\nx `Pair` y `op` z = x\nmain = 1\n") &&
        linkOne (pairDecl ++ "infixr 6 `Pair`\ninfixr 6 `op`\nx `op` y `Pair` z = x\nmain = 1\n") &&
        linkOne "main = let { infixl 4 `op`; x : y `op` z = x } in [1] `op` 2\n" &&
        linkOne "infixl 7 `op`\n(:) x xs `op` z = x\nmain = 1\n" &&
        linkWithQ "infixl 7 `op`\n(x `QLib.Pair` y) `op` z = x\nmain = 1\n");
    let {
      standaloneClassHdr = "class Pick a where { pickHead :: [a] -> a -> a }\n";
      standaloneMain = "main = pickHead [1] (2 :: Int)\n";
      scriptDirectBad = standaloneClassHdr ++ "instance Pick Int where { x : xs `pickHead` y = x; [] `pickHead` y = y }\n" ++ standaloneMain;
      scriptDirectOk = standaloneClassHdr ++ "instance Pick Int where { (x : xs) `pickHead` y = x; [] `pickHead` y = y }\n" ++ standaloneMain;
      scriptHelperBad = standaloneClassHdr ++ "helper t = t\ninstance Pick Int where { x : xs `pickHead` y = helper x; [] `pickHead` y = y }\n" ++ standaloneMain;
      scriptHelperOk = standaloneClassHdr ++ "helper t = t\ninstance Pick Int where { (x : xs) `pickHead` y = helper x; [] `pickHead` y = y }\n" ++ standaloneMain;
      scriptRecHdr = standaloneClassHdr ++ "evenH :: Int -> Int\nevenH n = if n == 0 then 0 else oddH (n - 1)\noddH :: Int -> Int\noddH n = if n == 0 then 1 else evenH (n - 1)\n";
      scriptRecBad = scriptRecHdr ++ "instance Pick Int where { x : xs `pickHead` y = evenH x; [] `pickHead` y = y }\n" ++ standaloneMain;
      scriptRecOk = scriptRecHdr ++ "instance Pick Int where { (x : xs) `pickHead` y = evenH x; [] `pickHead` y = y }\n" ++ standaloneMain
    };
    sdBad <- C.compile "ScriptDirectBad.emlf" scriptDirectBad;
    sdOk <- C.compile "ScriptDirectOk.emlf" scriptDirectOk;
    shBad <- C.compile "ScriptHelperBad.emlf" scriptHelperBad;
    shOk <- C.compile "ScriptHelperOk.emlf" scriptHelperOk;
    srBad <- C.compile "ScriptRecBad.emlf" scriptRecBad;
    srOk <- C.compile "ScriptRecOk.emlf" scriptRecOk;
    check "standalone script instance methods validate mixed infix heads across direct, helper, and recursive-helper closures"
      (isLeft sdBad && isRight sdOk && isLeft shBad && isRight shOk && isLeft srBad && isRight srOk);
    let {
      optIdHdr =
        "data Opt a = None | Some a\n" ++
        "newtype Identity a = Identity { runIdentity :: a }\n" ++
        "instance Functor Identity where { fmap f (Identity a) = Identity (f a) }\n" ++
        "instance Applicative Identity where { pure = Identity; Identity f <*> Identity a = Identity (f a) }\n" ++
        "instance Monad Identity where { Identity a >>= k = k a }\n"
    };
    noTildeRes <- C.compile "NoTilde.emlf"
      (optIdHdr ++ "runIdentity (do { Some _ <- Identity (None :: Opt Int); return 42 })\n");
    withTildeRes <- C.compile "WithTilde.emlf"
      (optIdHdr ++ "runIdentity (do { ~(Some _) <- Identity (None :: Opt Int); return 42 })\n");
    check "refutable two-constructor do-bind requires MonadFail without tilde"
      (isLeft noTildeRes && isRight withTildeRes);
    check "multi-module where-less class/instance, backtick fixity, and infix constructor pattern"
      (let {
        libSrc = "-- mlf:syntax mlf-haskell-v1\nmodule Lib where\ndata Pair a b = Pair a b\ninfixr 4 `Pair`\ninfixl 1 `pick`\nclass Inspect a where\n  inspect :: a -> Int\nclass Inspect a => Tag a\ninstance Inspect Int where\n  inspect x = x\ninstance Tag Int\nx `pick` y = x + y * 10\n";
        mainSrc = "-- mlf:syntax mlf-haskell-v1\nmodule Main where\nimport qualified Lib\nimport Lib (Tag, inspect, Pair(..))\nuseTag :: forall a. Tag a => a -> Int\nuseTag x = inspect x\nmain = case 1 `Lib.Pair` 2 : [] of\n  (a `Lib.Pair` (b : _)) -> useTag (a `Lib.pick` b)\n  _ -> 0\n"
      } in case (P.parseModule "Lib.emlf" libSrc, P.parseModule "Main.emlf" mainSrc) of {
        (Right libM, Right mainM) -> isRight (Modules.linkModules ImplicitPrelude [libM, mainM]);
        _ -> False
      });
    check "operator layout continuations" (all (\s -> isRight (mlfParse s))
      ["f a = a\n  %% 2", "f a = a %%\n  2", "f a = a\n  `op` 2", "f a = a `op`\n  2",
       "infixl 1 `op`\nf x = x", "class C a\ninstance C Int\nmain = 1"] &&
      all (\s -> isLeft (mlfParse s))
        ["f a = a\n%% 2","f a = a %%\n2","f a = a\n`op` 2","f a = a `op`\n2"]);
    check "shared empty class and instance may omit where"
      (accept "class Empty a\ninstance Empty Int");
    check "source-only declaration boundary"
      (all reject ["data R = R { field :: Int }","infixl 6 %%","infixr 9 .","infix 4 <>","type Alias = Int","newtype N = N { unN :: Int }",
                   "main = 1 `addInt` 2","main = (1 `addInt`) 2","main = (`addInt` 2) 1"]);
    check "shared operators and fixities stay fixed" (all reject
      ["main = (1 %%)","main = (%% 1)","main = (f .)","main = (. g)","main = (a <>)","main = (<$> x)",
       "a %% b = a","a + b = a","main = f . g","main = a <> b","main = a <$> b",
       "instance C Int where { (%%) a b = a }","instance C Int where { (.) a b = a }",
       "import Foo ((%%))","import Foo ((.))"]);
    check "shared level-4 infix operators keep bare SVar while prefix and level-5 keep SCallSite"
      ((case P.parseExprWithProfile SharedHaskellV1 "Eq.hs" "1 == 2" of {
          Right (SApp (SApp (SVar name) (SIntLit 1)) (SIntLit 2)) -> eqString name "=="; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Eq.hs" "x M.== y" of {
          Right (SApp (SApp (SVar name) _) _) -> eqString name "M.=="; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Eq.hs" "x <*> y" of {
          Right (SApp (SApp (SVar name) _) _) -> eqString name "$MLF.Infix.<*>"; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Eq.hs" "x ++ y" of {
          Right (SApp (SApp (SCallSite "++" _ (SVar "$MLF.Infix.++")) _) _) -> True; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Eq.hs" "(==)" of {
          Right (SCallSite "==" _ (SVar "==")) -> True; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Eq.hs" "(-1)" of {
          Right (SIntLit (-1)) -> True; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Eq.hs" "(-x)" of {
          Left msg -> Lexer.textStartsAt msg 0 "Eq.hs:"; _ -> False
        }) &&
       (case P.parseExprWithProfile MlfHaskellV1 "Eq.emlf" "(-1)" of {
          Right (SIntLit (-1)) -> True; _ -> False
        }) &&
       (case P.parseExprWithProfile MlfHaskellV1 "Eq.emlf" "(-0x20)" of {
          Right (SIntLit (-32)) -> True; _ -> False
        }) &&
       (case P.parseExprWithProfile MlfHaskellV1 "Eq.emlf" "(-9223372036854775808)" of {
          Right (SIntLit n) -> n == (0 - 9223372036854775807 - 1); _ -> False
        }) &&
       (case P.parseExprWithProfile MlfHaskellV1 "Eq.emlf" "(-x)" of {
          Right (SInfixChain (SUnaryNeg _) []) -> True; _ -> False
        }) &&
       (case P.parseExprWithProfile MlfHaskellV1 "Eq.emlf" "(-1 + 2)" of {
          Right (SInfixChain (SInfixChain (SUnaryNeg (SIntLit 1)) [_]) []) -> True; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Expr.hs" "(1 +)" of {
          Right (SLam arg Nothing (SApp (SApp (SCallSite "+" _ (SVar "$MLF.Infix.+")) (SIntLit 1)) (SVar v))) -> eqString arg v; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Expr.hs" "(+ 1)" of {
          Right (SLam arg Nothing (SApp (SApp (SCallSite "+" _ (SVar "$MLF.Infix.+")) (SVar v)) (SIntLit 1))) -> eqString arg v; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Eq.hs" "(1 ==)" of {
          Right (SLam arg Nothing (SApp (SApp (SVar "$MLF.Infix.==") (SIntLit 1)) (SVar v))) -> eqString arg v; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Eq.hs" "(== 1)" of {
          Right (SLam arg Nothing (SApp (SApp (SVar "$MLF.Infix.==") (SVar v)) (SIntLit 1))) -> eqString arg v; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Eq.hs" "(1 /=)" of {
          Right (SLam arg Nothing (SApp (SApp (SVar "$MLF.Infix./=") (SIntLit 1)) (SVar v))) -> eqString arg v; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Eq.hs" "(/= 1)" of {
          Right (SLam arg Nothing (SApp (SApp (SVar "$MLF.Infix./=") (SVar v)) (SIntLit 1))) -> eqString arg v; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Eq.hs" "(1 Q.==)" of {
          Right (SLam arg Nothing (SApp (SApp (SVar "$MLF.Infix.Q.==") (SIntLit 1)) (SVar v))) -> eqString arg v; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Eq.hs" "(Q./= 1)" of {
          Right (SLam arg Nothing (SApp (SApp (SVar "$MLF.Infix.Q./=") (SVar v)) (SIntLit 1))) -> eqString arg v; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Q.hs" "M.+" of {
          Left msg -> eqString msg "Q.hs:1:1: unexpected token"; Right _ -> False
        }) &&
       (case P.parseExprWithProfile MlfHaskellV1 "Q.emlf" "M.+" of {
          Left msg -> eqString msg "Q.emlf:1:3: unexpected +; expected variable name"; Right _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Q.hs" "(M.+)" of {
          Right (SCallSite "+" (SourceSpan "main" "Main" "Q.hs" 1 2 1 5) (SVar "M.+")) -> True; _ -> False
        }) &&
       (case P.parseExprWithProfile MlfHaskellV1 "Q.emlf" "(M.+)" of {
          Right (SCallSite "+" (SourceSpan "main" "Main" "Q.emlf" 1 2 1 5) (SVar "M.+")) -> True; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Q.hs" "x M.+ y" of {
          Right (SApp (SApp (SCallSite "+" (SourceSpan "main" "Main" "Q.hs" 1 3 1 6) (SVar "$MLF.Infix.M.+")) _) _) -> True; _ -> False
        }) &&
       (case P.parseExprWithProfile MlfHaskellV1 "Q.emlf" "x M.+ y" of {
          Right (SInfixChain _ [(SInfixItem op False (Just (SourceSpan "main" "Main" "Q.emlf" 1 3 1 6)), _)]) -> eqString op "M.+"; _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Expr.hs" "x < y == z && q" of {
          Left msg -> Lexer.textStartsAt msg 0 "Expr.hs:"; Right _ -> False
        }));
    let { sharedShadowBad = C.compile "ShadowEqBad.hs" (source "main = let { (==) a b = True } in (1 == 2 == 3)");
          sharedShadowOk = C.compile "ShadowEqOk.hs" (source "main = let { (==) a b = a < 4 && b < 4 } in if (1 + 2 == 3) then 42 else 0");
          sharedShadowCallStack = C.compile "ShadowEqStack.hs"
            (source "len [] = 0\nlen (_ : xs) = 1 + len xs\nlocalEq :: (HasCallStack) => Int -> Int -> [Char]\nlocalEq _ _ = prettyCallStack callStack\nmain = let { (==) :: (HasCallStack) => Int -> Int -> [Char]; (==) a b = localEq a b } in if len (1 == 2) < len ((==) 1 2) then 42 else 0") };
    shadowBadResult <- sharedShadowBad;
    check "shared shadowed (==) keeps non-associative fixity"
      (case shadowBadResult of { Left (CompileError Parsing _) -> True; _ -> False });
    shadowOkResult <- sharedShadowOk;
    case shadowOkResult of {
      Right c -> groundLocalInt "shared shadowed (==) keeps precedence below (+)" (C.compiledTerm c) 42;
      Left err -> check (C.prettyError err) False };
    shadowStackResult <- sharedShadowCallStack;
    case shadowStackResult of {
      Right c -> groundLocalInt "shared shadowed (==) keeps bare level-4 HasCallStack vs prefix (==)" (C.compiledTerm c) 42;
      Left err -> check (C.prettyError err) False };
    let { lib = M.singleton "Ops" ("Ops.emlf", mlfHeader ++ "module Ops where { x %% y = x - y; (.) f g x = f (g x) }");
          compile text = C.compileModulesWithPrelude ImplicitPrelude lib "Main.emlf" (mlfHeader ++ text) };
    scoped <- compile "module Main where { import qualified Ops as Q; main = ((+ 1) Q.. (10 Q.%%)) 3 }";
    case scoped of {
      Right c -> groundLocalInt "qualified operator section and composition" (C.compiledTerm c) 8;
      Left err -> check (C.prettyError err) False };
    mapM_ (\s -> do {
      result <- compile s;
      check ("operator scope: " ++ s) (case result of { Left (CompileError ModuleResolution _) -> True; _ -> False })
    }) ["import Ops hiding ((%%))\n1 %% 2","1 <$> 2","import Ops hiding ((%%))\n(1 %%) 2"]
  };
  mlfOperatorInterfaceChecks = do {
    let { parse name text = P.parseModule (name ++ ".emlf") (mlfHeader ++ text);
          producer = "module Ops where { data Box = Box; class Join a where { (<>) :: a -> a -> a; (%%) :: a -> a -> a; (<.>) :: a -> a -> a }; instance Join Box where { x <> y = x; (%%) x y = y; x <.> y = x } }";
          client = "module Main where { import Ops (Box(..), Join((<>),(%%),(<.>))); main = case (Box <> Box) %% (Box <.> Box) of { Box -> 42 } }" };
    lib <- recursiveRight "parse operator class" (parse "Ops" producer);
    builtin <- recursiveRight "builtin dependency" Artifact.builtinPrelude;
    let { base = [("/builtin/prelude.mlfci", Artifact.objectInterface builtin)] };
    built <- Session.compileSourceRoot Session.MemoryQueries NoImplicitPrelude "ops" "" [lib] base;
    root <- recursiveRight "build operator interface" (mapLeft C.prettyError built);
    let { object = Session.rootObject root; iface = Artifact.objectInterface object };
    textual <- recursiveRight "read textual operator metadata" (Artifact.decodeInterface (Artifact.encodeInterface iface));
    check "textual operator method names round-trip" (Artifact.sameInterface iface textual);
    encoded <- Storage.encode 3 [Structure.toStoredCrateInterfaceFields (Artifact.binaryInterfaceFields iface)];
    bytes <- recursiveRight "seal operator interface" encoded;
    readBack <- Artifact.decodeInterfaceBytes bytes;
    admitted <- recursiveRight "admit operator method wire metadata" readBack;
    check "sealed operator interface round-trip" (Artifact.sameInterface iface admitted);
    entry <- recursiveRight "parse importing client" (parse "Main" client);
    imported <- Session.compileSourceRoot Session.MemoryQueries NoImplicitPrelude "client" "Main" [entry]
      (("/ops.mlfci", admitted) : base);
    result <- recursiveRight "compile exclusively against sealed imports" (mapLeft C.prettyError imported);
    term <- recursiveRight "link imported operator dictionaries" (Artifact.linkObjects [Session.rootObject result,object,builtin] "client");
    groundLocalInt "call imported operator methods" term 42;
    check "metadata rejects reserved structural methods" (all (\name ->
      isLeft (Storage.admit [Storage.AdmitMethods [(name, STVar "a")]]) &&
      isLeft (Storage.admit [Storage.AdmitMethodNames [(name, SIntLit 0)]]) &&
      isLeft (P.parseMetadataModule "meta" ("class C a where { (" ++ name ++ ") : a }")))
      ["->","<-","=>","::","..","|","=","\\","~","@",":+:","--"]);
    mapM_ (\param -> do {
      let { metaText = "module CrateMetadata where { data Box " ++ param ++ " = Box " ++ param ++ "; }";
            probeSource = "module Probe where { data Box " ++ param ++ " = Box " ++ param ++ "; unbox :: forall " ++ param ++ ". Box " ++ param ++ " -> " ++ param ++ "; unbox (Box x) = x }";
            clientSource = "module Main where { import Probe (Box(..), unbox); main = unbox (Box 42) }" };
      check ("metadata parses lifted type parameter " ++ param) (isRight (P.parseMetadataModule "meta" metaText));
      probeMod <- recursiveRight ("parse lifted type parameter producer " ++ param) (parse "Probe" probeSource);
      probeBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude ("probe-" ++ param) "" [probeMod] base;
      probeRoot <- recursiveRight ("compile lifted type parameter producer " ++ param) (mapLeft C.prettyError probeBuilt);
      let { probeObj = Session.rootObject probeRoot; probeIface = Artifact.objectInterface probeObj };
      probeTextIface <- recursiveRight ("decode textual metadata for " ++ param) (Artifact.decodeInterface (Artifact.encodeInterface probeIface));
      check ("textual metadata round-trip for " ++ param) (Artifact.sameInterface probeIface probeTextIface);
      let { probeClosedObj = Artifact.closedObjectProjection probeObj };
      probeClosedIface <- recursiveRight ("decode closed textual metadata for " ++ param)
        (Artifact.decodeInterface (Artifact.encodeInterface (Artifact.objectInterface probeClosedObj)));
      probeTextObj <- recursiveRight ("decode textual object for " ++ param)
        (Artifact.decodeObject probeClosedIface (Artifact.encodeObject probeClosedObj));
      probeIfaceWire <- Storage.encode 3 [Structure.toStoredCrateInterfaceFields (Artifact.binaryInterfaceFields probeIface)];
      probeIfaceBytes <- recursiveRight ("seal binary interface for " ++ param) probeIfaceWire;
      probeBinIfaceRead <- Artifact.decodeInterfaceBytes probeIfaceBytes;
      probeBinIface <- recursiveRight ("admit binary interface for " ++ param) probeBinIfaceRead;
      check ("binary interface round-trip for " ++ param) (Artifact.sameInterface probeIface probeBinIface);
      probeObjWire <- Storage.encode 4 [Structure.toCrateObjectFields (Artifact.binaryObjectFields probeClosedObj)];
      probeObjBytes <- recursiveRight ("seal binary object for " ++ param) probeObjWire;
      probeObjDecoded <- Storage.decode 4 probeObjBytes;
      probeBinObj <- recursiveRight ("admit binary object for " ++ param)
        (bindEither probeObjDecoded (Artifact.decodeBinaryObject probeClosedIface));
      probeClientMod <- recursiveRight ("parse downstream client for " ++ param) (parse "Main" clientSource);
      probeClientBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude ("client-" ++ param) "Main" [probeClientMod]
        (("/probe.mlfci", probeBinIface) : base);
      probeClientRoot <- recursiveRight ("compile downstream client for " ++ param) (mapLeft C.prettyError probeClientBuilt);
      probeLinked <- recursiveRight ("link downstream client for " ++ param)
        (Artifact.linkObjects [Session.rootObject probeClientRoot, probeBinObj, builtin] ("client-" ++ param));
      groundLocalInt ("evaluate downstream client using " ++ param) probeLinked 42;
      _ <- recursiveRight ("link textual object for " ++ param)
        (Artifact.linkObjects [Session.rootObject probeClientRoot, probeTextObj, builtin] ("client-" ++ param));
      ioReturn ()
    }) ["rec", "true", "false"];
    check "xMLF boolean literals and bot/exists data parameter reservations remain intact"
      ((case XP.parseTerm "<bool-t>" "true" of { Right (XBoolTerm True) -> True; _ -> False }) &&
       (case XP.parseTerm "<bool-f>" "false" of { Right (XBoolTerm False) -> True; _ -> False }) &&
       all (\bad ->
         let { decl = DataDecl "Box" [bad] [ConstructorDecl "Box" [Parameter bad]] } in
         isLeft (Data.validateDeclarations [decl]) &&
         isLeft (Storage.admit [Storage.AdmitData True [decl]]) &&
         isLeft (Storage.admit [Storage.AdmitData False [decl]]))
         ["bot", "exists"])
  };
  mlfGrammarChecks = do {
    let { positive text = case mlfParse text of {
            Right _ -> ioReturn (); Left message -> check (text ++ " / " ++ message) False
          };
          negative text = check ("unexpectedly parsed " ++ text) (isLeft (mlfParse text)) };
    mapM_ positive [
      "((\\x -> x) :: exists a b. a -> b)",
      "data Nest (f :: * -> *) = Nest (f (forall a. a -> a))",
      "data Box a = Box a\nf :: Box (forall a. a -> a)\nf = Box (\\x -> x)",
      "\\(f :: forall a. a -> a) -> f f",
      "\\(x,y) (z) (-1) (a : xs) -> (x,z,a)",
      "f (x :: Int) = x\nmain = case 1 of { (y :: Int) -> f y }",
      "exists bot = bot\nmain = exists 2",
      "main = let { x = y; y = 1 } in x",
      "f x | x > 0 = 1 | otherwise = 0\nmain = f 2",
      "main = case True of { True | False -> 0 | otherwise -> 1; False -> 2 }",
      "let true = 1 in true", "false = 1\nfalse", "rec = 1\nrec", "data Value = Unit\nUnit"];
    mapM_ negative [
      "main : Int\nmain = 2", "f x :: Int = x", "main = \\x . x",
      "main = \955x -> x", "True : forall a. a", "\\(f : forall a. a) -> f",
      "\\((x,y) :: (Int,Int)) -> x", "f :: exists a a. a\nf = 1",
      "f :: exists. Int\nf = 1", "f :: exists a. \nf = 1", "f :: exists A. Int\nf = 1",
      "f :: forall exists. Int\nf = 1", "f :: forall bot. Int\nf = 1",
      "data T bot = T", "f :: (exists -> Int)\nf = 1",
      "f :: forall (a > Int). a\nf = 1", "f :: forall (a : *). a\nf = 1",
      "f :: forall (a). a\nf = 1", "f :: forall (a :: Int). a\nf = 1", "f :: \8869\nf = 1",
      "if {}", "if { ; | otherwise -> 1 }", "if { | True -> 1 ;; | otherwise -> 2 }",
      "if { | True -> 1 }", "if { | otherwise -> 1; | True -> 2 }",
      "if { | (otherwise) -> 1 }", "if { | otherwise x -> 1 }",
      "if { | otherwise -> 1; | otherwise -> 2 }", "if | True -> 1",
      "main = if { | False -> 0; | otherwise -> 1; }",
      "main = if { | False -> 0; | otherwise -> 1 }",
      "main = if | True -> 31 | otherwise -> 0",
      "main = if | True -> 1\n            | otherwise -> 2",
      "main = if\n  | False -> 0\n  | otherwise -> 1",
      "main = [if | otherwise -> 1, 2]",
      "main = (if | otherwise -> 1, if | otherwise -> 2)",
      "main = if True then\n  if | True -> 1\n     | otherwise -> 2\n  else 3",
      "main = case (if | otherwise -> True) of\n  True -> 1\n  False -> 0",
      "module Main where { main = (if | False -> do { ioReturn 0 }\n                                     | otherwise -> do { ioReturn 1 }) }",
      "main = if | case True of { True -> True; _ -> False } -> 1\n          | otherwise -> 0",
      "main = case if | otherwise -> True of { True -> 1; False -> 2 }",
      "main = let { x = (if | otherwise -> 1) } in x",
      "main = if\n  | False -> do\n      ioReturn 0\n  | otherwise -> do\n      ioReturn 1",
      "main = if True then if { | otherwise -> 1 } else 2",
      "main = if | True -> 1\n        | otherwise -> 2",
      "module Main where { main = if | False -> do { ioReturn 0 }\n                              | otherwise -> do { ioReturn 1 } }",
      "main = let { x = if | otherwise -> 1 } in x",
      "f (:) = 1", "\\(%%) (%%) -> 1", "let { ((%%),(%%)) = (addInt,addInt) } in 1",
      "\\(->) -> 1", "\\(%% :: Int -> Int -> Int) -> 1",
      "f = 1\n{-# LANGUAGE GADTs #-}", "import Prelude\n1", "import MLF.Host.Base\n1", "main = 1\n-- mlf:syntax mlf-haskell-v1"];
    check "mlf-haskell-v1 rejects retired braced and layout guard-if"
      (all (\s -> isLeft (mlfParse s)) [
        "if {}",
        "main = if { | True -> 31; | otherwise -> 0 }",
        "main = if | True -> 31 | otherwise -> 0",
        "main = if\n  | False -> 0\n  | otherwise -> 1"] &&
       all (\e -> isLeft (P.parseExprWithProfile MlfHaskellV1 "Expr.emlf" e)) [
        "if {}",
        "if { | True -> 31; | otherwise -> 0 }",
        "if | True -> 31 | otherwise -> 0"]);
    check "shared syntax rejects guard-if and symbolic variable patterns"
      (all reject [
        "main = if | True -> 31 | otherwise -> 0",
        "main = if { | True -> 31; | otherwise -> 0 }",
        "f (%%) = 1",
        "main = (\\(%%) -> 1) addInt",
        "main = let { ((%%), n) = (addInt, 17) } in n",
        "f ((%%)@op) = 1",
        "f (op@(%%)) = 1",
        "f ((%%) :: Int -> Int -> Int) = 1",
        "f (+) = 1",
        "main = (\\(+) -> 1) addInt",
        "main = let { ((+), n) = (addInt, 17) } in n",
        "f ((+)@op) = 1",
        "f (op@(+)) = 1",
        "main = case 1 of { (+) -> 1 }",
        "f ((+) :: Int -> Int -> Int) = 1"]);
    check "shared post-parse validator catches unified Haskell surface forms"
      (all reject [
        "data R = R {}\nmain = 1",
        "infixl 6 +\nmain = 1",
        "main = let { infixl 6 +; (+) x y = x } in 1",
        "class C a where { infixl 6 +; (+) :: a -> a -> a }\nmain = 1",
        "class C a where { m :: a -> Int }\ninstance C Int where { infixl 6 + }\nmain = 1",
        "f :: bot -> bot\nf x = x\nmain = 1",
        "f :: forall (a >= bot). a -> a\nf x = x\nmain = 1",
        "main = let rec { x = 1 } in x",
        "main = case 1 of { x | x == 1 -> 1; _ -> 0 }"] &&
       all (\e -> isLeft (P.parseExprWithProfile SharedHaskellV1 "Expr.hs" e))
         ["R { a = 1 }", "case 1 of { x | x == 1 -> 1 }", "\\(+) -> 1", "\\(x :: Int) -> x"] &&
       all (\a -> isLeft (P.parseAnnotationWithProfile SharedHaskellV1 a))
         ["exists a. a -> a", "forall (a >= bot). a -> a", "forall (a >= Int). a -> a",
          "forall (a = Int). a -> a", "bot -> Int", "a -> a"] &&
       all (\a -> isRight (P.parseAnnotationWithProfile SharedHaskellV1 a))
         ["forall bot. bot -> bot", "forall exists. exists -> exists", "forall (a :: *). a -> a"] &&
       all (\s -> isRight (P.parseModule "Shared.hs" (source s)))
         ["data Box bot = Box bot\ndata T exists = T exists\nf :: forall bot. bot -> bot\nf x = x\nmain = let { rec = 1 } in if rec >= 1 then 42 else 0",
          "main = let rec = 1 in rec"] &&
       all (\a -> isLeft (P.parseAnnotationWithProfile MlfHaskellV1 a))
         ["forall bot. bot -> bot", "forall exists. exists -> exists"] &&
       isRight (P.parseAnnotationWithProfile MlfHaskellV1 "forall (a >= bot). a -> a") &&
       isRight (mlfParse "f :: forall (a >= bot). a -> a\nf x = x") &&
       all (\s -> isLeft (mlfParse s)) ["data Box bot = Box bot", "data T exists = T exists"] &&
       (case P.parseAnnotationWithProfile SharedHaskellV1 "a -> a" of {
          Left msg -> eqString msg "<type>:1:7: shared signatures require explicit forall for every free type variable";
          Right _ -> False
        }) &&
       (case P.parseExprWithProfile SharedHaskellV1 "Expr.hs" "x :: a" of {
          Left msg -> eqString msg "Expr.hs:1:7: shared signatures require explicit forall for every free type variable";
          Right _ -> False
        }) &&
       (case P.parseModule "Shared.hs" (source "f :: a -> a\nf x = x\nmain = 1") of {
          Left msg -> let { want = "shared signatures require explicit forall for every free type variable";
                            n = stringLength want } in
            Lexer.textStartsAt msg 0 "Shared.hs:6:1: " &&
            stringLength msg >= n && eqString (stringSlice msg (stringLength msg - n) n) want;
          Right _ -> False
        }));
    check "mlf-haskell-v1 fast paths preserve reserved words, records, and where"
      (all (\s -> isLeft (mlfParse s))
         ["f x = where", "f x = case", "f x = newtype", "f where = 1", "f in = 1"] &&
       all (\s -> isRight (mlfParse s))
         ["f x = true", "f x = false", "f x = Unit", "f x = rec", "f true = 1", "f rec = 1",
          "data R = R { a :: Int }\nf x = R { a = x }",
          "f x y = g (h x y) 42",
          "f x = g x where { g n = n }"]);
    check "retired legacy-emlf-v1 marker is explicitly rejected"
      (case P.parseModule "Legacy.emlf" "-- mlf:syntax legacy-emlf-v1\nmain = 1" of {
         Left msg -> Lexer.textStartsAt msg 0 "legacy-emlf-v1 is retired";
         Right _ -> False
       });
    mlfInt "let { true = 10; false = 20; rec = 12 } in true + false + rec" 42;
    mlfScriptInt "data Unit = Unit\ncase Unit of { Unit -> 42 }" 42;
    mlfInt "case (1 :: Int) of { n | n == 1 -> 31 | otherwise -> 0 }" 31;
    mlfInt "case (2 :: Int) of { n | n == 1 -> 1 | n == 2 -> 31 | otherwise -> 0 }" 31;
    mlfInt "let { ((%%), n) = (addInt, 17) } in 14 %% n" 31;
    mlfInt "(\\(%%) -> 14 %% 17) addInt" 31;
    mlfScriptInt "f (%%) = 14 %% 17\nf addInt" 31;
    mlfInt "(\\((%%) :: Int -> Int -> Int) -> 14 %% 17) addInt" 31;
    mlfScriptInt "f ((%%) :: Int -> Int -> Int) = 14 %% 17\nf addInt" 31;
    mlfInt "case (addInt, 17) of { ((%%), n) -> 14 %% n }" 31;
    mlfInt "case addInt of { (%%) -> 14 %% 17 }" 31;
    mlfInt "let { (%%)@op = addInt } in (14 %% 17) + op 0 0" 31;
    mlfInt "let { op@(%%) = addInt } in (14 %% 17) + op 0 0" 31;
    mlfInt "let { ((-), n) = (addInt, 17) } in 14 - n" 31;
    mlfInt "let { ((+), n) = (subInt, 17) } in 48 + n" 31;
    mlfInt "case (-1) of { (-1) -> 31; _ -> 0 }" 31;
    mlfInt "let { (%%) :: Int -> Int -> Int; ((%%), n) = (addInt, 17) } in 14 %% n" 31;
    check "non-shared sourceSyntax scanner preserves lexical edge cases" (
      isRight (Lexer.sourceSyntax "M.emlf" "a !-- mlf:syntax mlf-haskell-v1\n") &&
      isRight (Lexer.sourceSyntax "M.emlf" "x = \"-- mlf:syntax mlf-haskell-v1\"\n") &&
      isRight (Lexer.sourceSyntax "M.emlf" (mlfHeader ++ "x = \"{-# LANGUAGE GADTs #-}\"\n")) &&
      isRight (Lexer.sourceSyntax "M.emlf" "x = 1\n{- -- mlf:syntax mlf-haskell-v1 -}\n") &&
      isRight (Lexer.sourceSyntax "M.emlf" (mlfHeader ++ "x = 1\n{- {- nested -} {-# LANGUAGE GADTs #-} -}\n")) &&
      isLeft (Lexer.sourceSyntax "M.emlf" "x = 1\n{-# LANGUAGE GADTs #-}\n") &&
      isLeft (Lexer.sourceSyntax "M.emlf" (mlfHeader ++ "x = 1\n-- mlf:syntax legacy-emlf-v1\n")) &&
      isLeft (Lexer.sourceSyntax "M.emlf" (mlfHeader ++ "x = 1\n{-# LANGUAGE RankNTypes #-}\n")) &&
      isLeft (Lexer.sourceSyntax "M.emlf" "x = 1\n{- unterminated") &&
      isLeft (Lexer.sourceSyntax "M.emlf" "x = 1\n{- {- nested -}") &&
      isLeft (Lexer.sourceSyntax "M.emlf" "x = \"unterminated") &&
      isLeft (Lexer.sourceSyntax "M.emlf" "x = \"\\q\"") &&
      isLeft (Lexer.sourceSyntax "M.emlf" (mlfHeader ++ "x = \"gap\\\n\\\" -- mlf:syntax mlf-haskell-v1\n")));
    check "headless imports remain explicit" (case mlfParse "data T = T\nT" of {
      Right (SourceModule _ Nothing Nothing [] _ _ _ _ (Just _) MlfHaskellV1 _) -> True; _ -> False
    });
    check "MLF annotation binder shapes" (case P.parseAnnotationWithProfile MlfHaskellV1
      "exists x. forall (a >= bot) (b = x) (f :: * -> *). a" of {
        Right (SAnnotation ["x"] (SForall Flexible "a" SBottom
          (SForall Rigid "b" (STVar "x") (SForall Flexible "f" (SBottomKind (KArrow Star Star)) (STVar "a"))))) -> True;
        _ -> False
      });
    check "Phase S3 MLF type/annotation extensions isolated from shared-haskell-v1"
      (P.allowsMlfTypeExtensions MlfHaskellV1 &&
       not (P.allowsMlfTypeExtensions SharedHaskellV1) &&
       not (P.allowsMlfTypeExtensions MetadataSyntax) &&
       P.isMlfReservedTypeWord MlfHaskellV1 "exists" &&
       P.isMlfReservedTypeWord MlfHaskellV1 "bot" &&
       not (P.isMlfReservedTypeWord SharedHaskellV1 "exists") &&
       not (P.isMlfReservedTypeWord SharedHaskellV1 "bot") &&
       all (\a -> isRight (P.parseAnnotationWithProfile MlfHaskellV1 a) &&
                  isLeft (P.parseAnnotationWithProfile SharedHaskellV1 a))
         ["forall (a >= Int). a -> a",
          "forall (a = Int). a -> a",
          "exists a. a -> (forall b. b -> b)",
          "bot -> Int",
          "[forall a. a -> a]",
          "(forall a. a -> a, Int)",
          "Box (forall a. a -> a)",
          "forall a. Box (Eq a => a -> a)"] &&
       (case P.parseAnnotationWithProfile SharedHaskellV1 "forall a. Box (Eq a => a -> a)" of {
         Left msg -> recursiveContains "qualified type arguments are outside shared-haskell-v1" msg;
         Right _ -> False
       }) &&
       (case P.parseAnnotationWithProfile SharedHaskellV1 "Box (forall a. a -> a)" of {
         Left msg -> recursiveContains "impredicative type arguments are outside shared-haskell-v1" msg;
         Right _ -> False
       }) &&
       all (\a -> isRight (P.parseAnnotationWithProfile MlfHaskellV1 a) &&
                  isRight (P.parseAnnotationWithProfile SharedHaskellV1 a))
         ["forall a. a -> a",
          "forall (f :: * -> *) a. f a -> f a",
          "forall a. Eq a => a -> a -> Bool"] &&
       all (\e -> isRight (P.parseExprWithProfile MlfHaskellV1 "P.emlf" e) &&
                  isLeft (P.parseExprWithProfile SharedHaskellV1 "P.hs" e))
         ["\\(f :: forall a. a -> a) -> f f",
          "\\((%%) :: Int -> Int -> Int) -> 1 %% 2",
          "case 1 of { (x :: Int) -> x }"] &&
       isRight (mlfParse "exists :: Int -> Int\nexists bot = bot\nmain = exists 42"));
    check "marked hs rejects MLF profile in both entry points"
      (isLeft (P.parseModule "M.hs" (mlfHeader ++ "module M where { main = 1 }")) &&
       isLeft (P.parseModuleWithProfile MlfHaskellV1 "M.hs" (mlfHeader ++ "main = 1")) &&
       isLeft (P.parseModuleSelectedInPackage "test" MlfHaskellV1 "M.hs" (mlfHeader ++ "module M where {}")) &&
       isLeft (P.parseModuleWithProfile SharedHaskellV1 "Unmarked.hs" "module M where {}"));
    check "unmarked emlf selects MlfHaskellV1 while MetadataSyntax is never public" (isRight
      (P.parseModuleWithProfile MlfHaskellV1 "M.emlf" "main = 1") &&
      isLeft (P.parseModuleWithProfile MetadataSyntax "M.emlf" "main = 1"));
    check "nested prologue comments and marker-shaped strings" (case
      P.parseModule "M.emlf" ("{- {- -- mlf:syntax legacy-emlf-v1 -} -}\n" ++ mlfHeader ++ "main = \"-- mlf:syntax bad\"") of {
        Right (SourceModule _ _ _ _ _ _ _ _ _ MlfHaskellV1 _) -> True; _ -> False
      });
    check "leading spaces before an MLF marker" (isRight (P.parseModule "M.emlf" (" \n  " ++ mlfHeader ++ "main = 1")));
    let { file = P.parseModule "M.emlf";
          inline = P.parseInlineModule "M.emlf";
          namedTail = "module M where\nf = 42\nf";
          tails = ["42", "f = 42; f", "main = 42\nmain",
                   "import MLF.Primitive\nlet x = 42 in x"] };
    check "only inline programs admit a final expression"
      (all (\src -> isLeft (file src) && isRight (inline src)) tails &&
       isLeft (file namedTail) && isLeft (inline namedTail) &&
       isLeft (P.parseModule "<expression>" "42") &&
       isLeft (P.parseModuleInPackage "test" "M.emlf" "42") &&
       isLeft (P.parseModuleWithProfile MlfHaskellV1 "M.emlf" "42") &&
       isRight (P.parseProgram "M.emlf" "f = 42; f") &&
       isRight (P.parseExpr "M.emlf" "42"));
    check "malformed headerless signatures preserve their first error"
      ((case P.parseModule "Main.emlf" "main :: Int = 1" of {
          Left msg -> eqString msg "Main.emlf:1:13: unexpected =; expected }";
          Right _ -> False
        }) &&
       (case P.parseInlineModule "Main.emlf" "main :: Int = 1" of {
          Left msg -> eqString msg "Main.emlf:1:13: unexpected =; expected }";
          Right _ -> False
        }) &&
       (case P.parseModule "M.emlf" "a, b :: Int = 1" of {
          Left msg -> eqString msg "M.emlf:1:13: unexpected =; expected }";
          Right _ -> False
        }) &&
       isRight (P.parseInlineModule "M.emlf" "(x :: Int) + 1"));
    check "implicit Main and library declarations need no header"
      (all (\src -> isRight (file src) && isRight (inline src))
           ["main = 42", "data T = T", "module M where\nf = 42"]);
    check "unmarked emlf defaults to MlfHaskellV1" (case P.parseModule "M.emlf" "main = True" of {
      Right (SourceModule _ _ _ _ _ _ _ _ _ MlfHaskellV1 _) -> True; _ -> False
    });
    let { late = "main = True\n-- mlf:syntax mlf-haskell-v1\n" };
    check "misplaced marker is rejected by module, selector and package identity"
      (isLeft (P.parseModule "M.emlf" late) && isLeft (Lexer.sourceSyntax "M.emlf" late) &&
       isLeft (Lexer.validateProfileSelection MlfHaskellV1 "M.emlf" late));
    check "late legacy marker is also rejected as a misplaced marker"
      (isLeft (Lexer.validateProfileSelection MlfHaskellV1 "M.emlf" "main = True\n-- mlf:syntax legacy-emlf-v1"));
    check "MLF extension list and duplicate markers" (isLeft (mlfParse "{-# LANGUAGE GADTs #-}\nmain = 1") &&
      isLeft (mlfParse (mlfHeader ++ "main = 1")))
  };
  mlfIdentityChecks = let {
    profiles = [(SharedHaskellV1, 201), (MetadataSyntax, 202), (MlfHaskellV1, 216)];
    source name syntax = SourceModule "same.emlf" (Just name) Nothing [] [] [] [] [] Nothing syntax emptySourceFrontendDecls;
    key deps root = SourceCrate.sourceProfileKey (append deps [source "Main" root]);
    graphRead reader node = do {
      graph <- Wire.planGraph Wire.defaultLimits [node];
      case Wire.graphRoots graph of {
        [index] -> reader graph index;
        _ -> Left "expected a single root"
      }
    };
    same syntax result = case result of {
      Right actual -> SourceEquality.eqSourceSyntax syntax actual; _ -> False
    };
    test (syntax, tag) = do {
      mapM_ (\(other, code) -> check "distinct persisted profiles"
        (SourceEquality.eqSourceSyntax syntax other == (tag == code) &&
         SourceEquality.eqSourceModule (source "M" syntax) (source "M" other) == (tag == code))) profiles;
      let { node = Wire.VNode tag [] };
      check "published syntax tag, tree and graph" (case Structure.toSourceSyntax syntax of {
        Wire.VNode actual [] -> actual == tag && same syntax (Structure.fromSourceSyntax node) && same syntax (graphRead Structure.fromGraphSourceSyntax node);
        _ -> False
      })
    }
  } in do {
    mapM_ test profiles;
    mapM_ (\node -> check "malformed or retired source syntax in both readers"
      (isLeft (Structure.fromSourceSyntax node) && isLeft (graphRead Structure.fromGraphSourceSyntax node)))
      [Wire.VNode 200 [], Wire.VNode 216 [Wire.VInt 0], Wire.VNode 217 [], Wire.VNode 203 []];
    let { newModule = source "A" MlfHaskellV1; tree = Structure.toSourceModule newModule;
          moduleMatches actual = case actual of {
            Right loaded -> SourceEquality.eqSourceModule newModule loaded; Left _ -> False
          } };
    check "complete new-profile source module round-trips" (moduleMatches (Structure.fromSourceModule tree) &&
      moduleMatches (graphRead Structure.fromGraphSourceModule tree));
    case tree of {
      Wire.VNode tag fields -> let {
        malformedSyntax = Wire.VNode tag (append (take 9 fields) (append [Wire.VNode 217 []] (drop 10 fields)));
        malformedFrontend = Wire.VNode tag (append (take 10 fields) [Wire.VNode 229 []])
      } in do {
        check "source module rejects a malformed syntax field" (isLeft (Structure.fromSourceModule malformedSyntax) &&
          isLeft (graphRead Structure.fromGraphSourceModule malformedSyntax));
        check "source module rejects a malformed frontend declarations field" (isLeft (Structure.fromSourceModule malformedFrontend) &&
          isLeft (graphRead Structure.fromGraphSourceModule malformedFrontend))
      };
      _ -> check "expected source module node" False
    };
    case BuiltinContext.prepareFresh "syntax-test" of {
      Right (BuiltinContext.RawPrelude ident count iface term available serial names env values protected contracts
             (SourceModule path owner exports imports ds cs ins bs body _ frontend : more)) -> let {
        witness = SourceModule path owner exports imports ds cs ins bs body SharedHaskellV1 frontend;
        altered = BuiltinContext.RawPrelude ident count iface term available serial names env values protected contracts (witness : more)
      } in check "changing only the builtin witness profile invalidates preparation"
        (case BuiltinContext.checkCompilerPrelude altered of {
          Left reason -> eqString reason "prepared Prelude canonical source witness is stale"; Right _ -> False
        });
      _ -> check "canonical builtin preparation for the witness control" False
    };
    let { a = newModule; b = source "B" SharedHaskellV1 };
    check "source cache binds root and every dependency profile" (
      not (eqString (key [a,b] MlfHaskellV1) (key [a,b] SharedHaskellV1)) &&
      not (eqString (key [a,b] MlfHaskellV1) (key [source "A" SharedHaskellV1,b] MlfHaskellV1)) &&
      eqString (key [a,b] MlfHaskellV1) (key [b,a] MlfHaskellV1))
  };
  mlfScopeChecks = let {
    lib = ("Lib.emlf", mlfHeader ++ "module Lib where { data T = T; make = T; bind = 99 }");
    compile mode = C.compileModulesWithPrelude mode (M.singleton "Lib" lib) "script.emlf";
    typed mode text expected = do {
      result <- compile mode (mlfHeader ++ text);
      case result of {
        Left err -> check (text ++ " / " ++ C.prettyError err) False;
        Right compiled -> check (text ++ " inferred " ++ C.sourceType compiled) (eqString expected (C.sourceType compiled))
      }
    };
    rejected mode text = do {
      result <- compile mode (mlfHeader ++ text);
      check ("scope allowed " ++ text) (case result of { Left (CompileError ModuleResolution _) -> True; _ -> False })
    }
  } in do {
    typed ImplicitPrelude "data T = T\nT" "T";
    typed ImplicitPrelude "import qualified Lib\ndata T = T\n(T, Lib.make)" "(,) T Lib.T";
    typed ImplicitPrelude "module Main where { data T = T; main = T }" "Main.T";
    typed ImplicitPrelude "module Main where { bind = 4; main = bind }" "Int";
    typed ImplicitPrelude "MLF.Primitive.addInt 1 2" "Int";
    typed ImplicitPrelude "import qualified MLF.Primitive as P\nP.addInt 1 2" "Int";
    rejected ImplicitPrelude "import qualified MLF.Primitive as P\naddInt 1 2";
    rejected ImplicitPrelude "import MLF.Primitive hiding (addInt)\naddInt 1 2";
    rejected ImplicitPrelude "import MLF.Primitive ()\naddInt 1 2";
    rejected ImplicitPrelude "import Lib (bind)\nimport MLF.Primitive (bind)\nbind";
    rejected NoImplicitPrelude "addInt 1 2";
    rejected NoImplicitPrelude "module Main where { main = addInt 1 2 }";
    typed NoImplicitPrelude "import MLF.Primitive (addInt)\naddInt 1 2" "Int";
    typed NoImplicitPrelude "import MLF.Primitive (String)\ncase (\"ok\" :: String) of { \"ok\" -> 1; _ -> 0 }" "Int";
    let { a8 = "\\(auto' :: forall b. (forall a. a -> a) -> b -> b) -> " ++
               "\\(choose :: forall a. a -> a -> a) -> \\(id :: forall a. a -> a) -> choose id auto'" };
    check "headless declaration-only input needs main" (case mlfParse "data T = T" of {
      Right parsed -> isLeft (P.standaloneProgram parsed); _ -> False
    });
    let { unnamed = M.singleton "Lib" ("Lib.emlf", mlfHeader ++ "main = 7") };
    check "headless source cannot satisfy a named dependency" (case mlfParse "import Lib\nLib.main" of {
      Right root -> isLeft (Modules.loadModuleMap unnamed root); _ -> False
    });
    typed ImplicitPrelude "class Identity a where { exists :: a -> a }\ninstance Identity Int where { exists n = n }\nexists (7 :: Int)" "Int";
    let { lazy = "f n | n == 1 = 7 | otherwise = 1 / 0\n" ++
            "case 1 of { n | False -> 1 / 0 | otherwise -> case n of { m | m == 1 -> f m | otherwise -> 1 / 0 } }" };
    guardedResult <- compile ImplicitPrelude (mlfHeader ++ lazy);
    case guardedResult of {
      Right compiled -> groundLocalInt "MLF guards evaluate only the first selected RHS" (C.compiledTerm compiled) 7;
      Left err -> check (C.prettyError err) False
    };
    check "Figure 12 A8 parses" (isRight (mlfParse a8));
    result <- compile ImplicitPrelude (mlfHeader ++ a8);
    check "Figure 12 A8 retains inference rejection" (case result of {
      Left (CompileError Inference _) -> True; _ -> False
    })
  };
  mlfAuditChecks :: IO ();
  mlfAuditChecks = let {
    mainModule = ("Main.emlf", mlfHeader ++ "module Main where { data T = T; make = T; n = 41 }");
    via = ("Via.emlf", mlfHeader ++ "module Via where { import qualified Main as M; value = M.n }");
    viaOnly = M.singleton "Via" via;
    both = M.insert compareString "Main" mainModule viaOnly;
    root imports expression = mlfHeader ++ imports ++ "\nn = 7\n" ++ expression;
    direct = root "import qualified Main as L" "L.n";
    transitive = root "import qualified Via" "Via.value";
    compile mods input = C.compileModules mods "Root.emlf" input;
    refused mods input diagnostic = do {
      result <- compile mods input;
      check ("expected " ++ diagnostic ++ " in " ++ input) (case result of {
        Left (CompileError ModuleResolution message) -> recursiveEndsWith diagnostic message; _ -> False
      })
    };
    accepted input expected = do {
      result <- compile both input;
      case result of {
        Right c -> check input (eqString (C.sourceType c) expected);
        Left err -> check (C.prettyError err) False
      }
    };
    owner = Modules.scriptOwner;
    entry name = Artifact.definitionName "script-test" (Modules.Entity name "<crate-entry>" Modules.Value);
    iface names reach entryName = let {
      bindings = if eqString entryName "" then [] else [(entryName, XCon "Int" [])]
    } in Artifact.CrateInterface "script-test" [] names (map (\n -> (n, [])) names) reach [] [] [] []
      bindings entryName "checked" (map (\b -> (fst b, False)) bindings) Modules.emptyFrontendMetadata
  } in do {
    case P.parseInlineModule "Root.emlf" direct of {
      Left message -> check message False;
      Right parsed -> check "loaded graph retains both the named module and the unmodified script header/imports"
        (case Modules.loadModuleMap both parsed of {
          Right [dependency,script] -> eqMaybe eqString (Modules.sourceModuleName dependency) (Just "Main") &&
            not (isJust (Modules.sourceModuleName script)) &&
            eqList eqString (map Modules.importedModule (Modules.sourceImports script)) ["Main"] &&
            eqString (Modules.moduleIdentity script) owner && not (eqString owner "Main");
          _ -> False
        })
    };
    mapM_ (\input -> do {
      answer <- compile both input;
      case answer of {
        Right c -> groundLocalInt "real Main supplies the imported value" (C.compiledTerm c) 41;
        Left err -> check (C.prettyError err) False
      };
      refused viaOnly input "cannot find module Main"
    }) [direct,transitive];
    accepted (mlfHeader ++ "import qualified Main as L\ndata T = T\n(T, L.make)") "(,) T Main.T";
    accepted (mlfHeader ++ "data T = T\nmain = \\(x :: T) -> x") "T -> T";
    mapM_ (\prefix -> do {
      refused both (mlfHeader ++ prefix ++ "main = \\(x :: Ghost) -> x") "name is not in scope: Ghost";
      mapM_ (\name -> refused both (mlfHeader ++ prefix ++ "data T = " ++ name ++ "\nmain = " ++ name)
        ("cannot redefine a primitive constructor: " ++ name)) ["True", "False"]
    }) ["","import qualified Via\n","module App where\n"];
    refused both "data T = True\nmain = True" "cannot redefine a primitive constructor: True";
    refused both "data T = False\nmain = False" "cannot redefine a primitive constructor: False";
    refused both "main = ((\\x -> x) :: Ghost -> Ghost)" "name is not in scope: Ghost";
    check "private owner is not an importable or manifest module name" (isLeft (Separate.validModuleName owner));
    check "only an actual checked entry may own the private module"
      (isRight (Artifact.validateInterface (iface [owner] [(owner, [owner])] (entry owner))) &&
       isLeft (Artifact.validateInterface (iface [owner] [(owner, [])] "")) &&
       isLeft (Artifact.validateInterface (iface ["Main", owner] [("Main", []), (owner, [])] (entry "Main"))) &&
       isLeft (Artifact.validateInterface (iface ["Main", owner] [("Main", [owner]), (owner, [])] (entry owner))))
  };
  mlfWaveF1aChecks :: IO ();
  mlfWaveF1aChecks = do {
    -- 1. Multi-name type signatures and MLF quantification
    mlfInt "x, y :: Int\nx = 10\ny = 32\nx + y" 42;
    mlfInt "a, b :: Int\nb = 2\na = 40\na + b" 42;
    mlfInt "id1, id2 :: forall a. a -> a\nid1 x = x\nid2 x = x\nid1 (id2 42)" 42;
    -- #584 B3: implicit outermost forall quantification for mlf-haskell-v1 value signatures
    mlfInt "id1, id2 :: a -> a\nid1 x = x\nid2 x = x\nif id1 True then id2 42 else 0" 42;
    mlfScriptInt "id1, id2 :: a -> a\nid1 x = x\nid2 x = x\nif id1 True then id2 42 else 0" 42;
    mlfInt "newtype Reader r a = Reader { runReader :: r -> a }\nwithReader :: (r' -> r) -> Reader r a -> Reader r' a\nwithReader f m = Reader (\\r' -> runReader m (f r'))\nrunReader (withReader (\\n -> n + 2) (Reader (\\x -> x))) 40" 42;
    mlfScriptInt "newtype Reader r a = Reader { runReader :: r -> a }\nwithReader :: (r' -> r) -> Reader r a -> Reader r' a\nwithReader f m = Reader (\\r' -> runReader m (f r'))\nrunReader (withReader (\\n -> n + 2) (Reader (\\x -> x))) 40" 42;
    mlfInt "same :: Eq a => a -> a -> Bool\nsame x y = x == y\nclass Marker a where { mark :: a -> Int }\ninstance Marker Int where { mark x = x }\nuseBoth :: (Eq a, Marker a) => a -> a -> Int\nuseBoth x y = if same x y then mark x else 0\nuseBoth 42 42" 42;
    mlfInt "applyId :: (forall a. a -> a) -> b -> b\napplyId f x = f x\napplyId (\\y -> y) 42" 42;
    mlfInt "let { id' :: a -> a; id' x = x; go :: [a] -> Int; go [] = 0; go (_ : xs) = 1 + go xs } in if id' True then id' 40 + go [1, 2] else 0" 42;
    mlfInt "f x = g x where { g :: a -> a; g y = y }\nif f True then f 42 else 0" 42;
    mlfInt "case do { let { id' :: a -> a; id' x = x }; if id' True then [id' 42] else [] } of { [n] -> n; _ -> 0 }" 42;
    mlfInt "let { idP :: a -> a; (idP, _) = (\\x -> x, True) } in if idP True then idP 42 else 0" 42;
    mlfInt "outer :: forall a. a -> a\nouter x = let { y :: a; y = x; keep :: a -> b -> a; keep u _ = (u :: a) } in keep y True\nouter 42" 42;
    mlfInt "let { f :: forall a. a -> a; f = \\(x :: a) -> x } in f 42" 42;
    mlfInt "f :: forall a. a -> a\nf x = (x :: a)\nf 42" 42;
    mlfInt "f :: forall a. a -> a\nf x = let { g :: forall b. b -> a; g _ = x } in g True\nf 42" 42;
    -- The fragment parser must scope the local signature before compileExpr
    -- receives the AST. Scripts and named modules enter through separate paths.
    bareAnn <- recursiveRight "B3 parse qualified expression"
      (P.parseExprWithProfile MlfHaskellV1 "QualifiedExpr.emlf"
        "let f = ((\\x -> let { y :: a; y = x } in if y == x then 42 else 0) :: forall a. Eq a => a -> Int) in f (0 :: Int)");
    bareResult <- C.compileExpr bareAnn;
    bareCompiled <- recursiveRight "B3 compile qualified expression" (mapLeft C.prettyError bareResult);
    groundLocalInt "B3 bare qualified expression scopes a over y" (C.compiledTerm bareCompiled) 42;
    let {
      annClass = "class C a where { method :: a -> Int }\ninstance C Int where { method x = x }\n";
      annExpr binder =
        "let f = ((\\x -> let { y :: a; y = x } in method y) :: forall " ++
        (binder ++ ". C a => a -> Int) in f (42 :: Int)");
      annMain = "module Main where\nimport MLF.Primitive\n" ++ annClass
    };
    mlfScriptInt (annClass ++ annExpr "a") 42;
    mlfScriptInt (annMain ++ ("main = " ++ annExpr "a")) 42;
    mlfScriptInt (annMain ++ ("type Id t = t\nmain = " ++ annExpr "(a >= Id bot)")) 42;
    mlfInt "boundedOuter :: forall (a >= Int). a -> a\nboundedOuter x = let { g :: a -> b -> a; g u _ = u } in g x True\nboundedOuter 42" 42;
    mlfInt "data Box a = Box a\ninstance Functor Box where { fmap :: forall a b. (a -> b) -> Box a -> Box b; fmap f (Box x) = Box (f (x :: a)) }\ncase fmap (\\n -> n + 1) (Box 41) of { Box n -> n }" 42;
    mlfInt "outer :: a -> Int\nouter x = let { k :: a -> Int; k _ = 21 } in k True + k x\nouter 0" 42;
    mlfInt "data Box a = Box a\ninstance Functor Box where { fmap :: (a -> b) -> Box a -> Box b; fmap f (Box x) = Box (f x) }\ninstance Eq a => Eq (Box a) where { (==) :: Box a -> Box a -> Bool; Box x == Box y = x == y }\ncase fmap (\\n -> n + 1) (Box 41) of { Box n -> if Box n == Box 42 then n else 0 }" 42;
    mlfInt "class WithDef a where\n  valOf :: a -> Int\n  runDef :: a -> Int\n  runDef x = useLocal x\n    where\n      useLocal :: a -> Int\n      useLocal y = idLocal (valOf y)\n      idLocal :: b -> b\n      idLocal z = z\ninstance WithDef Int where { valOf n = n }\nrunDef (42 :: Int)" 42;
    mlfInt "withStack :: HasCallStack => a -> a\nwithStack x = x\nwithStack 42" 42;
    -- Polymorphic type synonyms: valid polymorphic use and explicit outer scope still work
    -- across both standalone and imported-module paths.
    mlfScriptInt "type Alias p = forall a. p -> a -> a\nf :: Alias a\nf x y = y\nf True 42" 42;
    mlfInt "type Alias p = forall a. p -> a -> a\nf :: Alias a\nf x y = y\nf True 42" 42;
    mlfScriptInt "type Alias p = forall t. p -> t -> t\nf :: Alias a\nf x y = y\nf True 42" 42;
    mlfInt "type Alias p = forall t. p -> t -> t\nf :: Alias a\nf x y = y\nf True 42" 42;
    mlfScriptInt "type Alias p = forall a. p -> a -> a\nf :: forall a. Alias a\nf x y = let { _ = (x :: a) } in y\nf True 42" 42;
    mlfInt "type Alias p = forall a. p -> a -> a\nf :: forall a. Alias a\nf x y = let { _ = (x :: a) } in y\nf True 42" 42;
    mlfInt "type Alias p = forall a. p -> a -> a\nlet { f :: Alias a; f x y = y } in f True 42" 42;
    mlfInt "type Id t = t\nf :: Id (forall a. a -> a)\nf x = x\nif f True then f 42 else 0" 42;
    mlfInt "type Id t = t\nf :: forall b. Id (forall a. b -> a -> a)\nf x y = let { _ = (x :: b) } in y\nf True 42" 42;
    -- Class default method synonym isolation (both alias spellings and explicit positive control)
    mlfScriptInt "type Alias p = forall a. p -> a -> a\nclass C p where\n  pick :: Alias p\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) y } in k y y\ninstance C Int where {}\npick (0 :: Int) (42 :: Int)" 42;
    mlfInt "type Alias p = forall a. p -> a -> a\nclass C p where\n  pick :: Alias p\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) y } in k y y\ninstance C Int where {}\npick (0 :: Int) (42 :: Int)" 42;
    mlfScriptInt "type Alias p = forall t. p -> t -> t\nclass C p where\n  pick :: Alias p\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) y } in k y y\ninstance C Int where {}\npick (0 :: Int) (42 :: Int)" 42;
    mlfInt "type Alias p = forall t. p -> t -> t\nclass C p where\n  pick :: Alias p\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) y } in k y y\ninstance C Int where {}\npick (0 :: Int) (42 :: Int)" 42;
    mlfInt "type Id t = t\nclass C p where\n  pick :: Id (forall a. p -> a -> a)\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) y } in k y y\ninstance C Int where {}\npick (0 :: Int) (42 :: Int)" 42;
    mlfScriptInt "class C p where\n  pick :: forall a. p -> a -> a\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) (y :: a) } in k y y\ninstance C Int where {}\npick (0 :: Int) (42 :: Int)" 42;
    mlfInt "class C p where\n  pick :: forall a. p -> a -> a\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) (y :: a) } in k y y\ninstance C Int where {}\npick (0 :: Int) (42 :: Int)" 42;
    mlfInt "type Id t = t\nclass C p where\n  pick :: forall (a >= Id bot). p -> a -> a\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) (y :: a) } in k y y\ninstance C Int where {}\npick (0 :: Int) (42 :: Int)" 42;
    -- The innermost visible binder must keep its spelling and kind in $dm.
    let {
      shadowPick outer =
        "class C p where { pick :: forall (" ++
        (outer ++ " :: * -> *). forall a. p -> a -> p; pick x y = let { k :: a -> b -> b; k _ v = v } in k y x }\ninstance C Int where {}\npick (42 :: Int) True")
    };
    mlfScriptInt (shadowPick "a") 42;
    mlfInt (shadowPick "a") 42;
    mlfInt (shadowPick "z") 42;
    -- Class default method own implicit type parameter isolation (without type synonyms)
    mlfScriptInt "class C p where\n  pick :: p -> a -> p\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) y } in k y x\ninstance C Int where {}\npick (42 :: Int) True" 42;
    mlfInt "class C p where\n  pick :: p -> a -> p\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) y } in k y x\ninstance C Int where {}\npick (42 :: Int) True" 42;
    mlfScriptInt "class C p where\n  pick :: p -> t -> p\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) y } in k y x\ninstance C Int where {}\npick (42 :: Int) True" 42;
    mlfInt "class C p where\n  pick :: p -> a -> a\n  pick _ y = y\ninstance C Int where {}\npick (0 :: Int) (42 :: Int)" 42;
    mlfScriptInt "class C p where\n  pick :: forall a. p -> a -> p\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) (y :: a) } in k y x\ninstance C Int where {}\npick (42 :: Int) True" 42;
    mlfInt "class C p where\n  pick :: forall a. p -> a -> p\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) (y :: a) } in k y x\ninstance C Int where {}\npick (42 :: Int) True" 42;
    -- Instance head synonym dropping vs preserving a type variable
    mlfScriptInt "type Drop t = Int\ndata Box t = Box t\nclass C p where\n  getValue :: p -> Int\ninstance C (Box (Drop a)) where\n  getValue (Box n) = let { ident :: a -> a; ident z = z } in if ident True then ident n else 0\ngetValue (Box (42 :: Int))" 42;
    mlfInt "type Drop t = Int\ndata Box t = Box t\nclass C p where\n  getValue :: p -> Int\ninstance C (Box (Drop a)) where\n  getValue (Box n) = let { ident :: a -> a; ident z = z } in if ident True then ident n else 0\ngetValue (Box (42 :: Int))" 42;
    mlfInt "type Drop t = Int\ndata Box t = Box t\nclass C p where\n  getValue :: p -> Int\ninstance C (Box (Drop b)) where\n  getValue (Box n) = let { ident :: a -> a; ident z = z } in if ident True then ident n else 0\ngetValue (Box (42 :: Int))" 42;
    mlfInt "data Box t = Box t\nclass C p where\n  getValue :: p -> Int\ninstance C (Box Int) where\n  getValue (Box n) = let { ident :: a -> a; ident z = z } in if ident True then ident n else 0\ngetValue (Box (42 :: Int))" 42;
    mlfInt "type Id t = t\ndata Box t = Box t\nclass C p where\n  getValue :: p -> Int\ninstance C (Box (Id a)) where\n  getValue (Box n) = let { k :: a; k = n; keep :: a -> Int -> Int; keep _ r = r } in keep k 42\ngetValue (Box (1 :: Int))" 42;
    -- Instance context-only FD variables stay in method scope (Drop vs Id, implicit vs explicit, AST)
    let {
      ctxUi = "{-# LANGUAGE UndecidableInstances #-}\nimport MLF.Primitive\n";
      ctxScopeBody = "where { d _ = let { ident :: b -> b; ident z = z } in if ident True then ident 42 else 0 }\nd [42]";
      ctxTypeErr label src = do {
        r <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf" (mlfHeader ++ src);
        case r of {
          Left (CompileError Inference msg) ->
            check (label ++ " expected a type constructor mismatch, got " ++ msg)
              (Runner.contains "type constructor mismatch:" msg);
          Left err -> check (label ++ " wrong phase: " ++ C.prettyError err) False;
          Right _ -> check (label ++ " unexpectedly accepted") False
        }
      }
    };
    ctxTypeErr "implicit context b not re-quantified" (ctxUi ++ "class C a b | a -> b\ninstance C Int Bool\nclass D p where { d :: p -> Int }\ninstance C a b => D [a] " ++ ctxScopeBody);
    ctxTypeErr "explicit context b control" (ctxUi ++ "class C a b | a -> b\ninstance C Int Bool\nclass D p where { d :: p -> Int }\ninstance forall a b. C a b => D [a] " ++ ctxScopeBody);
    mlfScriptInt (ctxUi ++ "class C a b | a -> b where { getB :: a -> b }\ninstance C Int Bool where { getB _ = True }\nclass D p where { d :: p -> Int }\ninstance C a b => D [a] where { d (x : _) = let { ident :: b -> b; ident z = z; keep :: b -> Int -> Int; keep _ r = r } in keep (ident (getB x)) 42; d [] = 0 }\nd [1]") 42;
    mlfScriptInt (ctxUi ++ "type Drop t = Int\nclass C a b | a -> b\ninstance C Int Int\nclass D p where { d :: p -> Int }\ninstance C a (Drop b) => D [a] " ++ ctxScopeBody) 42;
    ctxTypeErr "Id synonym in context keeps b in scope" (ctxUi ++ "type Id t = t\nclass C a b | a -> b\ninstance C Int Bool\nclass D p where { d :: p -> Int }\ninstance C a (Id b) => D [a] " ++ ctxScopeBody);
    -- Keep erases b from the head. Only the expanded context can scope it.
    ctxTypeErr "b survives in the context alone after head expansion" (ctxUi ++ "type Keep a b = [a]\ntype Id t = t\nclass C a b | a -> b\ninstance C Int Bool\nclass D p where { d :: p -> Int }\ninstance C a (Id b) => D (Keep a b) " ++ ctxScopeBody);
    mlfScriptInt (ctxUi ++ "type Keep a b = [a]\ntype Drop t = Int\nclass C a b | a -> b\ninstance C Int Int\nclass D p where { d :: p -> Int }\ninstance C a (Drop b) => D (Keep a b) " ++ ctxScopeBody) 42;
    -- Add a method dictionary to the context-only FD test. The method's
    -- m is independent of b, even when the instance has an explicit forall.
    let {
      constrainedCtx binders synonym = ctxUi ++ unlines
        [ "type Keep a b = [a]"
        , "type Id t = t"
        , "type Drop t = Int"
        , "class C a b | a -> b"
        , "instance C Int Int"
        , "class Cost m where { cost :: m -> Int }"
        , "instance Cost Int where { cost x = x }"
        , "class D p where { d :: Cost (Id m) => p -> m -> Int }"
        , "instance " ++ binders ++ "C a (" ++ synonym ++ " b) => D (Keep a b) where"
        , "  d _ x = let { ident :: b -> b; ident z = z } in if ident True then ident (cost x) else 0"
        , "d [42] (42 :: Int)"
        ]
    };
    ctxTypeErr "constrained method retains implicit context b" (constrainedCtx "" "Id");
    ctxTypeErr "constrained method retains explicit context b" (constrainedCtx "forall a b. " "Id");
    mlfScriptInt (constrainedCtx "" "Drop") 42;
    case (mlfParse "class C a b\nclass D p where { d :: p -> Int }\ninstance C a b => D [a]\n  where { d _ = let { ident :: b -> b; ident z = z } in 42 }\nd [42]",
          mlfParse "class C a b\nclass D p where { d :: p -> Int }\ninstance forall a b. C a b => D [a]\n  where { d _ = let { ident :: b -> b; ident z = z } in 42 }\nd [42]") of {
      (Right parsedImp, Right parsedExp) ->
        case (parsedImp, parsedExp, P.quantifyMlfModule parsedImp, P.quantifyMlfModule parsedExp) of {
          (SourceModule _ _ _ _ _ _ [SInstanceDecl _ _ _ _ [(_, rawImp)]] _ _ _ _,
           SourceModule _ _ _ _ _ _ [SInstanceDecl _ _ _ _ [(_, rawExp)]] _ _ _ _,
           SourceModule _ _ _ _ _ _ [SInstanceDecl _ _ _ _ [(_, impBody)]] _ _ _ _,
           SourceModule _ _ _ _ _ _ [SInstanceDecl _ _ _ _ [(_, expBody)]] _ _ _ _) -> do {
            check "B3xM1-C quantifyMlfModule keeps context-only b unquantified" (SourceEquality.eqSExpr rawImp impBody);
            check "B3xM1-C quantifyMlfModule keeps explicit forall b unquantified" (SourceEquality.eqSExpr rawExp expBody);
            check "B3xM1-C quantifyMlfModule implicit matches explicit forall a b" (SourceEquality.eqSExpr impBody expBody)
          };
          _ -> check "B3xM1-C unexpected quantified instance AST shape" False
        };
      _ -> check "B3xM1-C parse context scope AST failed" False
    };
    -- Resolved lower-bound scoping: direct bot, local Id bot, nested let Id bot, and imported Id bot
    mlfScriptInt "outer :: forall (a >= bot). a -> a\nouter x = let { y :: a; y = x } in y\nouter 42" 42;
    mlfInt "outer :: forall (a >= bot). a -> a\nouter x = let { y :: a; y = x } in y\nouter 42" 42;
    mlfScriptInt "type Id t = t\nouter :: forall (a >= Id bot). a -> a\nouter x = let { y :: a; y = x } in y\nouter 42" 42;
    mlfInt "type Id t = t\nouter :: forall (a >= Id bot). a -> a\nouter x = let { y :: a; y = x } in y\nouter 42" 42;
    mlfInt "type Id t = t\nf :: Int -> Int\nf n = let { outer :: forall (a >= Id bot). a -> a; outer x = let { y :: a; y = x } in y } in outer n\nf 42" 42;
    mlfInt "type Id t = t\nboundedOuter :: forall (a >= Id Int). a -> a\nboundedOuter x = let { g :: a -> b -> a; g u _ = u } in g x True\nboundedOuter 42" 42;
    mlfTypeError "type Id t = t\nouter :: forall (a >= Id Int). a -> a\nouter x = let { y :: a; y = x } in y\nouter 42";
    let {
      synIdLib = M.singleton "SynId" ("SynId.emlf", mlfHeader ++ "module SynId (Id) where\ntype Id t = t\n");
      compileWithSynId text = C.compileModulesWithPrelude ImplicitPrelude synIdLib "Main.emlf" (mlfHeader ++ text)
    };
    importedIdBot <- compileWithSynId "module Main where\nimport SynId\nouter :: forall (a >= Id bot). a -> a\nouter x = let { y :: a; y = x } in y\nmain = outer 42\n";
    case importedIdBot of {
      Right c -> groundLocalInt "B3 imported Id bot keeps outer a in local signature scope" (C.compiledTerm c) 42;
      Left err -> check ("B3 imported Id bot failed: " ++ C.prettyError err) False
    };
    importedIdInt <- compileWithSynId "module Main where\nimport SynId\nouter :: forall (a >= Id Int). a -> a\nouter x = let { y :: a; y = x } in y\nmain = outer 42\n";
    check "B3 imported Id Int keeps bounded stop rule for local signature"
      (case importedIdInt of { Left (CompileError Inference _) -> True; _ -> False });
    mlfTypeError "outer :: a -> a\nouter x = let { y :: a; y = x } in y\nouter 42";
    mlfTypeError "bad :: forall a. a -> b\nbad x = x\nbad 42";
    mlfTypeError "bad :: exists a. a -> b\nbad x = x\nbad 42";
    mlfTypeError "(\\x -> x) :: a -> a";
    mlfTypeError "(\\(x :: a) -> x) 42";
    let {
      checkMlfUnboundOne label expectedSuffix useImport src = do {
        res <-
          if useImport
            then C.compileModulesWithPrelude ImplicitPrelude M.empty "UnboundCheck.emlf" (mlfHeader ++ ("import MLF.Primitive\n" ++ src))
            else C.compileWithPrelude ImplicitPrelude "UnboundCheck.emlf" (mlfHeader ++ src);
        case res of {
          Left err -> do {
            check (label ++ " inference phase") (case C.phase err of { Inference -> True; _ -> False });
            let { msg = C.diagnostic err };
            check (label ++ " diagnostic: " ++ msg)
              (eqString msg expectedSuffix || recursiveEndsWith (": " ++ expectedSuffix) msg)
          };
          Right _ -> check (label ++ " unexpectedly accepted") False
        }
      };
      checkMlfUnbound label varName src = do {
        let { suffix = "unbound annotation type variable: " ++ varName };
        checkMlfUnboundOne (label ++ " (standalone)") suffix False src;
        checkMlfUnboundOne (label ++ " (module)") suffix True src
      }
    };
    checkMlfUnbound "B3 explicit forall with unbound var keeps exact diagnostic"
      "b"
      "bad :: forall a. a -> b\nbad x = x\nbad 42";
    checkMlfUnbound "B3 implicit forall does not scope into lambda parameter annotation"
      "a"
      "let { f :: a -> a; f = \\(x :: a) -> x } in f 42";
    checkMlfUnbound "B3 implicit forall does not scope into RHS expression annotation"
      "a"
      "f :: a -> a\nf x = (x :: a)\nf 42";
    -- A synonym RHS cannot contain (=>). Supply the qualified type through
    -- an argument to test the expanded head without changing that rule.
    checkMlfUnbound "B3 synonym-introduced qualified forall does not scope into the expression"
      "a"
      (annClass ++ "type MyQual t = t\nlet f = ((\\x -> method (x :: a)) :: MyQual (forall a. C a => a -> Int)) in f (42 :: Int)");
    checkMlfUnbound "B3 implicit forall does not scope into inner explicit forall signature"
      "a"
      "f :: a -> a\nf x = let { g :: forall b. b -> a; g _ = x } in g True\nf 42";
    checkMlfUnbound "B3 mixed outer explicit a and inner implicit b keeps b isolated from RHS"
      "b"
      "outer :: forall a. a -> a\nouter x = let { g :: a -> b -> a; g u v = let { _ = (v :: b) } in u } in g x True\nouter 42";
    checkMlfUnbound "B3 implicit instance method signature does not leak into RHS"
      "a"
      "data Box a = Box a\ninstance Functor Box where { fmap :: (a -> b) -> Box a -> Box b; fmap f (Box x) = Box (f (x :: a)) }\ncase fmap (\\n -> n + 1) (Box 41) of { Box n -> n }";
    checkMlfUnbound "B3 type-synonym internal forall (same name a) does not capture RHS annotation"
      "a"
      "type Alias p = forall a. p -> a -> a\nf :: Alias a\nf x y = (y :: a)\nf True 42";
    checkMlfUnbound "B3 type-synonym internal forall (renamed t) rejects same RHS annotation"
      "a"
      "type Alias p = forall t. p -> t -> t\nf :: Alias a\nf x y = (y :: a)\nf True 42";
    checkMlfUnbound "B3 local let type-synonym internal forall does not capture RHS annotation"
      "a"
      "type Alias p = forall a. p -> a -> a\nlet { f :: Alias a; f x y = (y :: a) } in f True 42";
    checkMlfUnbound "B3 type-synonym argument forall brought to head does not capture RHS annotation"
      "a"
      "type Id t = t\nf :: Id (forall a. a -> a)\nf x = (x :: a)\nf 42";
    checkMlfUnbound "B3 explicit outer b plus synonym-argument forall a keeps a isolated from RHS"
      "a"
      "type Id t = t\nf :: forall b. Id (forall a. b -> a -> a)\nf x y = (y :: a)\nf True 42";
    checkMlfUnbound "B3 class default method synonym forall (same name a) does not capture RHS annotation"
      "a"
      "type Alias p = forall a. p -> a -> a\nclass C p where\n  pick :: Alias p\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) (y :: a) } in k y y\ninstance C Int where {}\npick (0 :: Int) (42 :: Int)";
    checkMlfUnbound "B3 class default method synonym forall (renamed t) rejects same RHS annotation"
      "a"
      "type Alias p = forall t. p -> t -> t\nclass C p where\n  pick :: Alias p\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) (y :: a) } in k y y\ninstance C Int where {}\npick (0 :: Int) (42 :: Int)";
    checkMlfUnbound "B3 class default method synonym-argument forall does not capture RHS annotation"
      "a"
      "type Id t = t\nclass C p where\n  pick :: Id (forall a. p -> a -> a)\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) (y :: a) } in k y y\ninstance C Int where {}\npick (0 :: Int) (42 :: Int)";
    checkMlfUnbound "B3 class default method own implicit var (same name a) does not capture RHS annotation"
      "a"
      "class C p where\n  pick :: p -> a -> p\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) (y :: a) } in k y x\ninstance C Int where {}\npick (42 :: Int) True";
    checkMlfUnbound "B3 class default method own implicit var (renamed t) rejects same RHS annotation"
      "a"
      "class C p where\n  pick :: p -> t -> p\n  pick x y = let { k :: a -> b -> b; k _ v = (\\u -> v) (y :: a) } in k y x\ninstance C Int where {}\npick (42 :: Int) True";
    checkMlfUnbound "B3 class default method duplicate implicit var a does not capture RHS annotation"
      "a"
      "class C p where\n  pick :: p -> a -> a\n  pick _ y = (y :: a)\ninstance C Int where {}\npick (0 :: Int) (42 :: Int)";
    checkMlfUnbound "B3 shadowed default forall cannot expose a generated a0 to the RHS"
      "a0"
      "class C p where { pick :: forall a. forall a. p -> a -> p; pick x y = let { k :: a0 -> b -> b; k _ v = (\\u -> v) (y :: a0) } in k y x }\ninstance C Int where {}\npick (42 :: Int) True";
    let {
      checkMlfFirstError label body = do {
        result <- C.compileModulesWithPrelude ImplicitPrelude M.empty "Main.emlf"
          (mlfHeader ++ ("module Main where\nimport MLF.Primitive\n" ++ body));
        check label (case result of {
          Left (CompileError ModuleResolution msg) -> recursiveEndsWith "name is not in scope: missingValue" msg;
          _ -> False
        })
      }
    };
    checkMlfFirstError "B3 MLF reports the local RHS error before the invalid signature"
      "main = let { k :: MissingType; k = missingValue } in k\n";
    checkMlfFirstError "B3 MLF reports the instance method error before the invalid head"
      "class C p where { pick :: p -> p }\ninstance C MissingType where { pick x = missingValue }\nmain = 0\n";
    -- Shared-haskell-v1 SSignature retains RHS-before-type first-error order
    sharedOrderErr <- C.compileModulesWithPrelude ImplicitPrelude M.empty "SharedOrder.hs"
      (source "f :: Int\nf = let { k :: MissingType; k = missingValue } in 0\nmain = printInt f");
    check "B3 shared-haskell-v1 local signature preserves RHS-before-type first error"
      (case sharedOrderErr of {
        Left err ->
          (case C.phase err of { ModuleResolution -> True; _ -> False })
            && recursiveContains "missingValue" (C.diagnostic err);
        Right _ -> False
      });
    sharedInstanceErr <- C.compileModulesWithPrelude ImplicitPrelude M.empty "SharedInstanceOrder.hs"
      (source "class C a where { pick :: a -> a }\ninstance C MissingType where { pick x = missingValue }\nmain = printInt 0");
    check "B3 shared-haskell-v1 reports the instance method error before the invalid head"
      (case sharedInstanceErr of {
        Left (CompileError ModuleResolution msg) -> recursiveEndsWith "name is not in scope: missingValue" msg;
        _ -> False
      });
    -- M3-B unifies non-recursive local qualified signatures with outer explicit
    -- forall / instance scopes (while recursive local interfaces remain closed).
    -- Both implicit and explicit forms compile and evaluate to 42 on standalone
    -- and module paths, while returning Int rejects because outer `a` stays rigid.
    let {
      checkMlfQualLocal42 label src = do {
        r1 <- C.compileWithPrelude ImplicitPrelude "QualLocal.emlf" (mlfHeader ++ src);
        case r1 of {
          Right c -> groundLocalInt (label ++ " (standalone)") (C.compiledTerm c) 42;
          Left err -> check (label ++ " (standalone) / " ++ C.prettyError err) False
        };
        r2 <- C.compileModulesWithPrelude ImplicitPrelude M.empty "QualLocal.emlf" (mlfHeader ++ ("import MLF.Primitive\n" ++ src));
        case r2 of {
          Right c -> groundLocalInt (label ++ " (module)") (C.compiledTerm c) 42;
          Left err -> check (label ++ " (module) / " ++ C.prettyError err) False
        }
      }
    };
    checkMlfQualLocal42 "B3 qualified local under outer explicit forall preserves scoped outer a (implicit)"
      "outer :: forall a. a -> a\nouter x = let { k :: Eq b => b -> a; k z = if z == z then x else x } in k True\nouter 42";
    checkMlfQualLocal42 "B3 qualified local under outer explicit forall preserves scoped outer a (explicit)"
      "outer :: forall a. a -> a\nouter x = let { k :: forall b. Eq b => b -> a; k z = if z == z then x else x } in k True\nouter 42";
    mlfTypeError "outer :: forall a. a -> a\nouter x = let { k :: Eq b => b -> a; k z = if z == z then (1 :: Int) else (1 :: Int) } in k True\nouter 42";
    checkMlfUnbound "B3 recursive local under outer explicit forall preserves closed baseline parity (implicit)"
      "a"
      "outer :: forall a. a -> a\nouter x = let { go :: [b] -> a; go [] = x; go (_ : ys) = go ys } in go [True]\nouter 42";
    checkMlfUnbound "B3 recursive local under outer explicit forall preserves closed baseline parity (explicit)"
      "a"
      "outer :: forall a. a -> a\nouter x = let { go :: forall b. [b] -> a; go [] = x; go (_ : ys) = go ys } in go [True]\nouter 42";
    check "B3 shared-haskell-v1 still rejects implicit forall on top-level and local signatures"
      (all reject
         ["f :: a -> a\nf x = x\nmain = f 42",
          "main = let { f :: a -> a; f x = x } in f 42",
          "main = f 42 where { f :: a -> a; f x = x }"]);
    mlfInt "f, g :: Int -> Int\nf 0 = 1\nf n = n\ng x = x + 1\nf 0 + f 40 + g 0" 42;
    mlfScriptInt "(%%), (##) :: Int -> Int -> Int\nx %% y = x + y\nx ## y = x - y\n(50 ## 10) %% 2" 42;
    mlfInt "let { x, y :: Int; x = 40; y = 2 } in x + y" 42;
    mlfInt "let { x, y :: Int; (x, y) = (40, 2) } in x + y" 42;
    mlfInt "f n = a + b where { a, b :: Int; a = n; b = 2 }\nf 40" 42;
    mlfInt "case do { let { x, y :: Int; x = 40; y = 2 }; [x + y] } of { [n] -> n; _ -> 0 }" 42;
    mlfInt "class PairOps a where { firstOp, secondOp :: a -> Int }\ninstance PairOps Int where { firstOp, secondOp :: Int -> Int; firstOp n = n + 1; secondOp n = n + 2 }\nfirstOp (20 :: Int) + secondOp (19 :: Int)" 42;
    mlfTypeError "x, y :: Int\nx = 1\ny = True\nx";
    check "multi-name signature negative cases"
      (all (\s -> isLeft (mlfParse s))
         ["x, x :: Int\nx = 1\n1",
          "x, y :: Int\nx :: Int\nx = 1\ny = 2\nx",
          "x, y :: Int\nx = 1\nx",
          "let { x, y :: Int; (x, z) = (1, 2) } in x",
          "let { x, x :: Int; (x, y) = (1, 2) } in x",
          "let { f True = 1; x, y :: Int; f False = 0; (x, y) = (40, 1) } in f True + x + y",
          "class C a where { f, f :: a -> Int }\n1",
          "f True = 1\ng :: Int\nf False = 0\ng = 2\ng"]);
    let {
      mlfModule text = mlfParse ("module Example where\n" ++ text);
      splitEquations result = case result of {
        Left msg -> recursiveContains "function equations must be contiguous" msg;
        Right _ -> False
      };
      rejectsSplit text = splitEquations (parse text) && splitEquations (mlfModule text);
      contiguous text = accept text && isRight (mlfModule text);
      signaturePair make expected = do {
        let { bad = make "True"; good = make "2" };
        check ("signature parses before inference: " ++ bad) (accept bad);
        result <- C.compile "Example.hs" (source bad);
        check ("signature rejected during inference: " ++ bad)
          (case result of { Left (CompileError Inference _) -> True; _ -> False });
        checkIO ("signature accepts the declared type: " ++ good) (evaluatesInt good expected)
      }
    };
    check "non-value declarations interrupt equations in both profiles"
      (all rejectsSplit
        ["f True = 1\nclass Empty a\nf False = 0",
         "class Empty a\nf True = 1\ninstance Empty Int\nf False = 0",
         "f True = 1\ndata D = D\nf False = 0",
         "f, g :: Bool -> Int\nf True = 1\ndata D = D\nf False = 0\ng _ = 2",
         "f, g :: Bool -> Int\nf True = 1\nclass Empty a\nf False = 0\ng _ = 2"]);
    check "non-value declarations do not interrupt signature scope"
      (all contiguous
        ["f :: Bool -> Int\nclass Empty a\nf True = 1\nf False = 0",
         "f, g :: Bool -> Int\nclass Empty a\nf True = 1\nf False = 0\ndata D = D\ng _ = 2"]);
    check "MLF type, newtype and fixity declarations interrupt equations"
      (all (\text -> splitEquations (mlfModule text))
        ["f True = 1\ntype T = Int\nf False = 0",
         "f True = 1\nnewtype Box = Box Int\nf False = 0",
         "f True n = n\ninfixl 5 `f`\nf False _ = 0"]);
    check "local fixity interrupts equations before and after pattern expansion"
      (all (\text -> splitEquations (mlfModule text))
        ["main = let { f True n = n; infixl 5 `f`; f False _ = 0 } in f True 1",
         "main = let { (x, _) = (1, 2); f True n = n; infixl 5 `f`; f False _ = 0 } in f True x"] &&
       isRight (mlfModule "main = let { f :: Bool -> Int -> Int; infixl 5 `f`; f True n = n; f False _ = 0 } in f True 1"));
    signaturePair (\y -> "x, y :: Int\nx = 1\ny = " ++ y ++ "\nmain = x") 1;
    signaturePair (\y -> "x = 1\ny = " ++ y ++ "\nx, y :: Int\nmain = x") 1;
    signaturePair (\y -> "main = let { x, y :: Int; (y, _) = (" ++ y ++ ", 0); x = 40 } in x") 40;
    check "shared signatures cover several names and can follow definitions"
      (all accept
         ["x, y :: Int\nx = 1\ny = 2\nmain = x + y",
          "class C a where { f, g :: a -> Int }\nmain = 1",
          "x = 1\ny = 2\nx, y :: Int\nmain = x + y"]);
    checkIO "shared signature groups attach by name across top level and where"
      (evaluatesInt "x, y :: Int\ny = 2\nf n = a + b where { b = y; a, b :: Int; a = n }\nx = 40\nmain = f x" 42);
    checkIO "shared do-let signatures attach by name"
      (evaluatesInt "main = case do { let { x, y :: Int; y = 2; x = 40 }; [x + y] } of { [n] -> n; _ -> 0 }" 42);
    check "shared signatures retain duplicate, missing, arity and instance checks"
      (all reject
         ["x, x :: Int\nx = 1",
          "x, y :: Int\nx :: Int\nx = 1\ny = 2",
          "x, y :: Int\nx = 1",
          "f True = 1\ng :: Int\nf False = 0\ng = 2",
          "f True = 1\nf False x = 0",
          "class C a where { f, f :: a -> Int }",
          "class C a where { f :: a -> Int }\ninstance C Int where { f :: Int -> Int; f n = n }\nmain = 1"] &&
       isLeft (P.parseModule "Legacy.emlf" "x, y : Int\nx = 1\ny = 2\nmain = x + y"));

    -- 2. deriving Eq / deriving (Eq) / deriving () (mlf-haskell-v1 only)
    mlfInt "data Solo = Solo deriving Eq\nif Solo == Solo && (Solo /= Solo) == False then 42 else 0" 42;
    unitStrict <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "import MLF.Primitive\ndata Solo = Solo deriving Eq\nSolo == (panic \"boom\" :: Solo)");
    case unitStrict of {
      Left err -> check (C.prettyError err) False;
      Right compiled -> do {
        let { term = C.compiledTerm compiled };
        state <- recursiveRight "derived Eq strict nullary data" (Runtime.prepare False term);
        check "derived Eq forces both operands on nullary constructors"
          (case Runtime.evaluate (fst state) (Runtime.REnv M.empty) (X.erase term) of {
             Left message -> eqString "boom" message;
             _ -> False
           })
      }
    };
    mlfInt "data Color = Red | Green | Blue deriving Eq\nif Red == Red && Red /= Blue && (Green == Blue) == False then 42 else 0" 42;
    mlfInt "data Pair a b = Pair a b deriving (Eq)\nif Pair 1 (\"hi\" :: String) == Pair 1 (\"hi\" :: String) && Pair 1 (\"a\" :: String) /= Pair 1 (\"b\" :: String) then 42 else 0" 42;
    mlfInt "data Maybe2 a = None2 | Some2 a\n  deriving (Eq)\nif Some2 [1,2] == Some2 [1,2] && None2 /= Some2 [1] then 42 else 0" 42;
    mlfInt "data Proxy a = Proxy deriving Eq\np1, p2 :: Proxy (Int -> Int)\np1 = Proxy\np2 = Proxy\nif p1 == p2 then 42 else 0" 42;
    mlfInt "data HKProxy (f :: * -> *) = HKProxy deriving Eq\np1, p2 :: HKProxy []\np1 = HKProxy\np2 = HKProxy\nif p1 == p2 then 42 else 0" 42;
    mlfInt "data Tree a = Leaf | Node a (Tree a) (Tree a) deriving Eq\nt1 = Node 1 (Node 2 Leaf Leaf) Leaf\nt2 = Node 1 (Node 2 Leaf Leaf) Leaf\nt3 = Node 1 Leaf (Node 2 Leaf Leaf)\nif t1 == t2 && t1 /= t3 then 42 else 0" 42;
    mlfInt "data Even = EZ | ES Odd deriving Eq\ndata Odd = OS Even deriving Eq\nif ES (OS EZ) == ES (OS EZ) && ES (OS EZ) /= EZ then 42 else 0" 42;
    mlfInt "data Pair a b = Pair a b deriving (MLF.Primitive.Eq)\nif Pair 1 (panic \"rhs\" :: Int) == Pair 2 (panic \"rhs2\" :: Int) then 0 else 42" 42;
    mlfInt "data Tag = Tag deriving ()\n42" 42;
    noEqTag <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "import MLF.Primitive\ndata Tag = Tag deriving ()\nTag == Tag");
    check "empty deriving () does not synthesize Eq"
      (case noEqTag of {
         Left err ->
           let {
             message = C.prettyError err;
             missingInstance = "no instance or given constraint for "
           } in
           (recursiveStartsWith "Resolution: script.emlf:" message ||
            recursiveStartsWith "Verification: Resolution: " message) &&
             recursiveContains missingInstance message;
         Right _ -> False
       });
    noPreludeEq <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "import MLF.Primitive (Int, Bool)\nimport qualified MLF.Primitive as P\ndata Flag = On | Off deriving Eq\nif (P.==) On On then 42 else 0");
    case noPreludeEq of {
      Left err -> check ("NoImplicitPrelude deriving Eq: " ++ C.prettyError err) False;
      Right compiled -> groundLocalInt "NoImplicitPrelude deriving Eq" (C.compiledTerm compiled) 42
    };
    hidingEq <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "import MLF.Primitive hiding ((==))\ndata Flag = On | Off deriving Eq\nif On /= Off then 42 else 0");
    case hidingEq of {
      Left err -> check ("hiding (==) deriving Eq: " ++ C.prettyError err) False;
      Right compiled -> groundLocalInt "hiding (==) deriving Eq" (C.compiledTerm compiled) 42
    };
    standaloneDerived <- C.compileWithPrelude ImplicitPrelude "StandaloneDerived.emlf"
      (mlfHeader ++ "data Bit = B0 | B1 deriving Eq\nif B1 == B1 && B0 /= B1 then 42 else 0");
    case standaloneDerived of {
      Left err -> check ("standalone deriving Eq: " ++ C.prettyError err) False;
      Right compiled -> groundLocalInt "standalone deriving Eq" (C.compiledTerm compiled) 42
    };
    -- Cross-crate sealed .mlfci round-trip for deriving Eq (zero MLFCI-5 change)
    let {
      parseMod name text = P.parseModule (name ++ ".emlf") (mlfHeader ++ text);
      producerMod = "module Palette where { data Color = Red | Green | Blue deriving (Eq, Ord, Show) }";
      clientMod = "module Main where { import Palette (Color(..)); main = if Red == Red && Red /= Green && compare Red Blue == LT && compare Green Red == GT && eqString (textFromChars (show Blue)) \"Blue\" then 42 else 0 }"
    };
    paletteMod <- recursiveRight "parse deriving Eq producer" (parseMod "Palette" producerMod);
    builtin <- recursiveRight "builtin dependency for deriving Eq" Artifact.builtinPrelude;
    let { base = [("/builtin/prelude.mlfci", Artifact.objectInterface builtin)] };
    paletteBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "palette" "" [paletteMod] base;
    paletteRoot <- recursiveRight "build deriving Eq interface" (mapLeft C.prettyError paletteBuilt);
    let { paletteObj = Session.rootObject paletteRoot; paletteIface = Artifact.objectInterface paletteObj };
    paletteEncoded <- Storage.encode 3 [Structure.toStoredCrateInterfaceFields (Artifact.binaryInterfaceFields paletteIface)];
    paletteBytes <- recursiveRight "seal deriving Eq interface" paletteEncoded;
    paletteRead <- Artifact.decodeInterfaceBytes paletteBytes;
    paletteAdmitted <- recursiveRight "admit deriving Eq interface" paletteRead;
    check "sealed deriving Eq interface round-trip" (Artifact.sameInterface paletteIface paletteAdmitted);
    clientParsed <- recursiveRight "parse deriving Eq client" (parseMod "Main" clientMod);
    clientBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "client" "Main" [clientParsed]
      (("/palette.mlfci", paletteAdmitted) : base);
    clientRoot <- recursiveRight "compile deriving Eq client against sealed interface" (mapLeft C.prettyError clientBuilt);
    linkedDerived <- recursiveRight "link deriving Eq across crates"
      (Artifact.linkObjects [Session.rootObject clientRoot, paletteObj, builtin] "client");
    groundLocalInt "cross-crate deriving Eq evaluation" linkedDerived 42;
    check "deriving negative parse cases"
      (all (\s -> isLeft (mlfParse s))
         ["data T = T deriving Unknown\n1",
          "data T = T deriving (Eq, Eq)\n1",
          "data T = T deriving (Ord, Ord)\n1",
          "data T = T deriving (Show, Show)\n1",
          "data T = T deriving (Eq, Ord, MLF.Primitive.Ord)\n1",
          "data Fn = Fn (Int -> Int) deriving Eq\n1",
          "data Fn = Fn (Int -> Int) deriving Ord\n1",
          "data Fn = Fn (Int -> Int) deriving Show\n1",
          "data Poly = Poly (forall a. a -> a) deriving Eq\n1",
          "data Poly = Poly (forall a. a -> a) deriving Ord\n1",
          "data Poly = Poly (forall a. a -> a) deriving Show\n1",
          "data Wrap (f :: * -> *) a = Wrap (f a) deriving Eq\n1",
          "data Wrap (f :: * -> *) a = Wrap (f a) deriving Ord\n1",
          "data Wrap (f :: * -> *) a = Wrap (f a) deriving Show\n1"]);
    missingFieldEq <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "import MLF.Primitive\ndata NoEq = NoEq\ndata Box = Box NoEq deriving Eq\nBox NoEq == Box NoEq");
    check "deriving Eq with non-Eq field fails Resolution"
      (case missingFieldEq of {
         Left (CompileError Resolution _) -> True;
         _ -> False
       });
    missingOrdSuperclass <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "import MLF.Primitive\ndata OnlyOrd = OnlyOrd deriving Ord\ncompare OnlyOrd OnlyOrd");
    check "deriving Ord without Eq superclass fails"
      (isLeft missingOrdSuperclass);
    missingFieldShow <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "import MLF.Primitive\ndata NoShow = NoShow\ndata Box = Box NoShow deriving Show\nshow (Box NoShow)");
    check "deriving Show with non-Show field fails Resolution"
      (case missingFieldShow of {
         Left (CompileError Resolution _) -> True;
         _ -> False
       });
    duplicateDerivedEq <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "import MLF.Primitive\ndata T = T deriving Eq\ninstance Eq T where { (==) _ _ = True }\nT == T");
    check "duplicate manual and derived Eq instance is rejected"
      (isLeft duplicateDerivedEq);
    check "shared and unmarked emlf accept deriving (Eq, Ord, Show)"
      (accept "data T = T deriving (Eq, Ord, Show)\nmain = if T == T && compare T T == EQ then show T else []" &&
       case P.parseModule "Default.emlf" "data T = T deriving Eq\nmain = 1" of {
         Right (SourceModule _ _ _ _ _ _ [(SInstanceDecl _ _ _ _ _)] _ _ MlfHaskellV1 _) -> True;
         _ -> False
       });
    -- 2b. Builtin Ordering / Ord / Show & deriving (Ord, Show) semantics and hygiene
    mlfInt
      ("data Color = Red | Green | Blue | Yellow deriving (Eq, Ord, Show)\n" ++
       "data Tree a = Leaf | Node (Tree a) a (Tree a) deriving (Eq, Ord, Show)\n" ++
       "data Point a = Point { px :: a, py :: a } deriving (Eq, Ord, Show)\n" ++
       "newtype Box a = Box { unBox :: a } deriving (Eq, Ord, Show)\n" ++
       "data Phantom a = Phantom deriving (Eq, Ord, Show)\n" ++
       "data Wrap a = Wrap (Phantom a) deriving (Eq, Ord, Show)\n" ++
       "newtype NWrap a = NWrap (Phantom a) deriving (Eq, Ord, Show)\n" ++
       "data Needs a = Needs [a] deriving (Eq, Ord, Show)\n" ++
       "data ShowWrap a = ShowWrap a deriving (Eq, Ord, Show)\n" ++
       "data DBox = DBox Double deriving (Eq, Ord, Show)\n" ++
       "data NoInst = NoInst\n" ++
       "data RevInt = RevInt Int deriving (Eq, Show)\n" ++
       "instance Ord RevInt where { compare (RevInt a) (RevInt b) = compare b a }\n" ++
       "data ByShow = ByShow Int\n" ++
       "instance Show ByShow where { show (ByShow n) = textToChars (\"ByShow#\" ++ showInt n) }\n" ++
       "max a b = if a < b then b else a\n" ++
       "wrapNoInst :: Wrap NoInst\n" ++
       "wrapNoInst = Wrap Phantom\n" ++
       "nwrapNoInst :: NWrap NoInst\n" ++
       "nwrapNoInst = NWrap Phantom\n" ++
       "ok = compare (1 :: Int) 2 == LT && compare (\"a\" :: String) \"b\" == LT && " ++
       "  compare False True == LT && compare ([1, 2] :: [Int]) [1, 3] == LT && " ++
       "  compare ((1 :: Int), (\"a\" :: String)) (1, \"b\") == LT && max 3 1 == 3 && 1 < 2 && " ++
       "  compare Red Yellow == LT && compare Yellow Blue == GT && compare Red Green == LT && " ++
       "  compare (Node Leaf (1 :: Int) Leaf) (Node Leaf 2 Leaf) == LT && " ++
       "  compare (Phantom :: Phantom NoInst) Phantom == EQ && " ++
       "  compare wrapNoInst wrapNoInst == EQ && wrapNoInst == wrapNoInst && " ++
       "  eqString (textFromChars (show wrapNoInst)) \"Wrap Phantom\" && " ++
       "  compare nwrapNoInst nwrapNoInst == EQ && eqString (textFromChars (show nwrapNoInst)) \"NWrap Phantom\" && " ++
       "  eqString (textFromChars (show (Needs [1 :: Int, 2]))) \"Needs [1,2]\" && " ++
       "  compare (RevInt 1) (RevInt 2) == GT && compare (RevInt 2) (RevInt 1) == LT && " ++
       "  eqString (textFromChars (show (ShowWrap (negate (5 :: Int))))) \"ShowWrap (-5)\" && " ++
       "  eqString (textFromChars (show (1.5 :: Double))) \"1.5\" && " ++
       "  eqString (textFromChars (show (0.01 :: Double))) \"1.0e-2\" && " ++
       "  eqString (textFromChars (show (0.1 :: Double))) \"0.1\" && " ++
       "  eqString (textFromChars (show (10000000.0 :: Double))) \"1.0e7\" && " ++
       "  eqString (textFromChars (show (doubleFromBits 1))) \"5.0e-324\" && " ++
       "  eqString (textFromChars (show (divDouble 1.0 3.0))) \"0.3333333333333333\" && " ++
       "  eqString (textFromChars (show (divDouble 1.0 10000000000000000.0))) \"1.0e-16\" && " ++
       "  eqString (textFromChars (show (DBox (doubleFromBits 1)))) \"DBox 5.0e-324\" && " ++
       "  eqString (textFromChars (show (DBox (subDouble 0.0 0.01)))) \"DBox (-1.0e-2)\" && " ++
       "  eqString (textFromChars (show (\"hi\\n\" :: String))) \"\\\"hi\\\\n\\\"\" && " ++
       "  eqString (textFromChars (show (Node Leaf (negate (5 :: Int)) Leaf))) \"Node Leaf (-5) Leaf\" && " ++
       "  eqString (textFromChars (show (ShowWrap (Point (1 :: Int) 2)))) \"ShowWrap (Point {px = 1, py = 2})\" && " ++
       "  eqString (textFromChars (show (Point (Node Leaf (negate (1 :: Int)) Leaf) Leaf))) \"Point {px = Node Leaf (-1) Leaf, py = Leaf}\" && " ++
       "  eqString (textFromChars (show (Box (negate (7 :: Int))))) \"Box {unBox = -7}\" && " ++
       "  eqString (textFromChars (show [ByShow 1, ByShow 2])) \"[ByShow#1,ByShow#2]\"\n" ++
       "if ok then 42 else 0")
      42;
    hidingOrdShow <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++
       "import MLF.Primitive hiding (Ordering(..), Char, compare, show)\n" ++
       "import qualified MLF.Primitive as P\n" ++
       "data Dir = North | South | East deriving (Eq, Ord, Show)\n" ++
       "if P.compare North East == P.LT && eqString (textFromChars (P.show South)) \"South\" then 42 else 0");
    case hidingOrdShow of {
      Left err -> check ("hiding Ordering/Char/Ord/Show methods deriving hygiene: " ++ C.prettyError err) False;
      Right compiled -> groundLocalInt "hiding Ordering/Char/Ord/Show methods deriving hygiene" (C.compiledTerm compiled) 42
    };
    noPreludeOrdShow <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++
       "import MLF.Primitive (Int, Bool, String, textFromChars, eqString)\n" ++
       "import qualified MLF.Primitive as P\n" ++
       "data Flag = On | Off | Mid deriving (Eq, Ord, Show)\n" ++
       "if (P.&&) ((P.&&) ((P.==) (P.compare On Mid) P.LT) ((P.==) (P.compare Mid Off) P.GT)) (eqString (textFromChars (P.show Mid)) \"Mid\") then 42 else 0");
    case noPreludeOrdShow of {
      Left err -> check ("NoImplicitPrelude deriving (Eq, Ord, Show) without Char: " ++ C.prettyError err) False;
      Right compiled -> groundLocalInt "NoImplicitPrelude deriving (Eq, Ord, Show) without Char" (C.compiledTerm compiled) 42
    };
    standaloneOrdShow <- C.compileWithPrelude ImplicitPrelude "StandaloneOrdShow.emlf"
      (mlfHeader ++
       "data MyOrd = LT | EQ | GT\n" ++
       "data Dir = N | S | E | W deriving (Eq, Ord, Show)\n" ++
       "data ShowWrap a = ShowWrap a deriving (Eq, Ord, Show)\n" ++
       "data Phantom a = Phantom deriving (Eq, Ord, Show)\n" ++
       "data Wrap a = Wrap (Phantom a) deriving (Eq, Ord, Show)\n" ++
       "data NoInst = NoInst\n" ++
       "w :: Wrap NoInst\n" ++
       "w = Wrap Phantom\n" ++
       "nan = divDouble 0.0 0.0\n" ++
       "inf = divDouble 1.0 0.0\n" ++
       "ninf = subDouble 0.0 inf\n" ++
       "nzero = mulDouble (subDouble 0.0 1.0) 0.0\n" ++
       "s1 = [charFromCode 14, charFromCode 72]\n" ++
       "s2 = [charFromCode 128, charFromCode 48]\n" ++
       "ok = eqString (textFromChars (show (compare N W))) \"LT\" && " ++
       "  eqString (textFromChars (show (compare W S))) \"GT\" && " ++
       "  eqString (textFromChars (show (compare nan 1.0))) \"GT\" && " ++
       "  eqString (textFromChars (show (compare nzero 0.0))) \"EQ\" && " ++
       "  eqString (textFromChars (show E)) \"E\" && " ++
       "  eqString (textFromChars (show w)) \"Wrap Phantom\" && " ++
       "  eqString (textFromChars (show (compare w w))) \"EQ\" && " ++
       "  eqString (textFromChars (show (ShowWrap nan))) \"ShowWrap NaN\" && " ++
       "  eqString (textFromChars (show (ShowWrap ninf))) \"ShowWrap (-Infinity)\" && " ++
       "  eqString (textFromChars (show (ShowWrap nzero))) \"ShowWrap (-0.0)\" && " ++
       "  eqString (textFromChars (show (doubleFromBits 1))) \"5.0e-324\" && " ++
       "  eqString (textFromChars (show inf)) \"Infinity\" && " ++
       "  eqString (textFromChars (show s1)) \"\\\"\\\\SO\\\\&H\\\"\" && " ++
       "  eqString (textFromChars (show s2)) \"\\\"\\\\128\\\\&0\\\"\"\n" ++
       "if ok then 42 else 0");
    case standaloneOrdShow of {
      Left err -> check ("standalone deriving (Eq, Ord, Show) hygiene & Double/Char edges: " ++ C.prettyError err) False;
      Right compiled -> groundLocalInt "standalone deriving (Eq, Ord, Show) hygiene & Double/Char edges" (C.compiledTerm compiled) 42
    };
    emptyOrdRejected <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "import MLF.Primitive\ndata T = T deriving Eq\ninstance Ord T where {}\ncompare T T");
    check "empty Ord instance is rejected" (isLeft emptyOrdRejected);
    emptyShowRejected <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "import MLF.Primitive\ndata T = T\ninstance Show T where {}\nshow T");
    check "empty Show instance is rejected" (isLeft emptyShowRejected);
    let {
      sharedPrologue =
        "-- mlf:syntax shared-haskell-v1\n" ++
        "{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,\n" ++
        "             KindSignatures, FlexibleContexts, FlexibleInstances,\n" ++
        "             MultiParamTypeClasses, OverloadedStrings #-}\n"
    };
    showsPrecCallRejected <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "SharedShowsPrec.hs"
      (sharedPrologue ++ "module Main where {\n  import MLF.Primitive;\n  render :: Int -> Bool -> [Char];\n  render d x = showsPrec d x [];\n  main = render 7 True\n}\n");
    check "shared hides showsPrec to prevent Int64 vs Prelude.Int divergence"
      (case showsPrecCallRejected of { Left (CompileError ModuleResolution _) -> True; _ -> False });
    showsPrecInstanceRejected <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "SharedShowsPrecInst.hs"
      (sharedPrologue ++ "module Main where {\n  import MLF.Primitive;\n  data T = T;\n  instance Show T where { showsPrec d x s = s };\n  main = show T\n}\n");
    check "shared rejects manual showsPrec instance method"
      (case showsPrecInstanceRejected of { Left (CompileError ModuleResolution _) -> True; _ -> False });
    showsPrecChecks builtin;
    needsNoInstShowRejected <- C.compileModulesWithPrelude ImplicitPrelude M.empty "NeedsNoInstShow.emlf"
      (mlfHeader ++ "import MLF.Primitive\ndata NoInst = NoInst\ndata Needs a = Needs [a] deriving (Eq, Ord, Show)\nshow (Needs [NoInst])");
    check "derived Show on Needs [a] still requires element Show dictionary"
      (case needsNoInstShowRejected of { Left err -> recursiveContains "no instance or given constraint" (C.prettyError err); _ -> False });
    needsNoInstOrdRejected <- C.compileModulesWithPrelude ImplicitPrelude M.empty "NeedsNoInstOrd.emlf"
      (mlfHeader ++ "import MLF.Primitive\ndata NoInst = NoInst\ndata Needs a = Needs [a] deriving (Eq, Ord, Show)\ncompare (Needs [NoInst]) (Needs [NoInst])");
    check "derived Ord on Needs [a] still requires element Ord dictionary"
      (case needsNoInstOrdRejected of { Left err -> recursiveContains "no instance or given constraint" (C.prettyError err); _ -> False });
    sharedQualifiedDeriving <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "SharedQualDerive.hs"
      (sharedPrologue ++ "module Main where {\n  import qualified MLF.Primitive as P;\n  data Q = Q deriving (P.Eq, P.Ord, P.Show);\n  main = P.show Q\n}\n");
    check "shared accepts qualified deriving (P.Eq, P.Ord, P.Show)" (isRight sharedQualifiedDeriving);
    sharedUnqualifiedHiddenDeriving <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "SharedHiddenDerive.hs"
      (sharedPrologue ++ "module Main where {\n  import qualified MLF.Primitive as P;\n  data Q = Q deriving Show;\n  main = P.show Q\n}\n");
    check "shared rejects unqualified deriving Show when Show is not in scope"
      (case sharedUnqualifiedHiddenDeriving of { Left (CompileError ModuleResolution _) -> True; _ -> False });
    doubleTieModule <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "DoubleTies.hs"
      (sharedPrologue ++
       "module Main where {\n" ++
       "  import MLF.Primitive;\n" ++
       "  data DBox = DBox Double deriving (Eq, Ord, Show);\n" ++
       "  d1 = doubleFromBits 4950912855330343670;\n" ++
       "  d2 = doubleFromBits 4850873199050653698;\n" ++
       "  d3 = doubleFromBits 4850873199050653704;\n" ++
       "  ok = eqString (textFromChars (show d1)) \"9.999999999999999e22\" &&\n" ++
       "    eqString (textFromChars (show d2)) \"2.0000000000000008e16\" &&\n" ++
       "    eqString (textFromChars (show d3)) \"2.0000000000000032e16\" &&\n" ++
       "    eqString (textFromChars (show (DBox d1))) \"DBox 9.999999999999999e22\" &&\n" ++
       "    eqString (textFromChars (show (DBox d2))) \"DBox 2.0000000000000008e16\" &&\n" ++
       "    eqString (textFromChars (show (DBox d3))) \"DBox 2.0000000000000032e16\";\n" ++
       "  main = if ok then 42 else 0\n" ++
       "}\n");
    case doubleTieModule of {
      Left err -> check ("Show Double half-ULP tie boundaries match GHC 9.14.1: " ++ C.prettyError err) False;
      Right compiled -> groundLocalInt "Show Double half-ULP tie boundaries match GHC 9.14.1" (C.compiledTerm compiled) 42
    };
    rotPos <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "RotPos.hs"
      (sharedPrologue ++
       "module Main where {\n" ++
       "  import MLF.Primitive;\n" ++
       "  data Rot a b c d e = Stop a | Step (Rot b c d e a) deriving Show;\n" ++
       "  v :: Rot Bool Char Double Ordering Int;\n" ++
       "  v = Step (Step (Step (Step (Stop 42))));\n" ++
       "  main = if eqString (textFromChars (show v)) \"Step (Step (Step (Step (Stop 42))))\" then 42 else 0\n" ++
       "}\n");
    case rotPos of {
      Left err -> check ("Rot a b c d e deriving Show fixed point positive: " ++ C.prettyError err) False;
      Right compiled -> groundLocalInt "Rot a b c d e deriving Show fixed point positive" (C.compiledTerm compiled) 42
    };
    rotNeg <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "RotNeg.hs"
      (sharedPrologue ++
       "module Main where {\n" ++
       "  import MLF.Primitive;\n" ++
       "  data NoShow = NoShow;\n" ++
       "  data Rot a b c d e = Stop a | Step (Rot b c d e a) deriving Show;\n" ++
       "  v :: Rot Bool Char Double Int NoShow;\n" ++
       "  v = Stop True;\n" ++
       "  main = show v\n" ++
       "}\n");
    check "Rot a b c d e deriving Show still requires Show e"
      (case rotNeg of { Left err -> recursiveContains "no instance or given constraint" (C.prettyError err); _ -> False });
    let {
      manyFieldDecls =
        foldr (++) "" (map (\i -> "  data F" ++ showInt i ++ " = F" ++ showInt i ++ " deriving Show;\n") (range 1 66));
      manyFieldTypes =
        foldr (++) "" (map (\i -> " F" ++ showInt i) (range 1 66));
      manyFieldVals =
        foldr (++) "" (map (\i -> " F" ++ showInt i) (range 1 66))
    };
    manyFieldsPos <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "ManyFieldsPos.hs"
      (sharedPrologue ++
       "module Main where {\n" ++
       "  import MLF.Primitive;\n" ++
       manyFieldDecls ++
       "  data Many a = Many" ++ manyFieldTypes ++ " a deriving Show;\n" ++
       "  v :: Many Int;\n" ++
       "  v = Many" ++ manyFieldVals ++ " 42;\n" ++
       "  main = case show v of { [] -> 0; (:) _ _ -> 42 }\n" ++
       "}\n");
    case manyFieldsPos of {
      Left err -> check ("deriving Show with >64 matched fields preserves trailing a (positive): " ++ C.prettyError err) False;
      Right compiled -> groundLocalInt "deriving Show with >64 matched fields preserves trailing a (positive)" (C.compiledTerm compiled) 42
    };
    manyFieldsNeg <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "ManyFieldsNeg.hs"
      (sharedPrologue ++
       "module Main where {\n" ++
       "  import MLF.Primitive;\n" ++
       manyFieldDecls ++
       "  data NoShow = NoShow;\n" ++
       "  data Many a = Many" ++ manyFieldTypes ++ " a deriving Show;\n" ++
       "  v :: Many NoShow;\n" ++
       "  v = Many" ++ manyFieldVals ++ " NoShow;\n" ++
       "  main = show v\n" ++
       "}\n");
    check "deriving Show with >64 matched fields does not drop trailing Show a"
      (case manyFieldsNeg of { Left err -> recursiveContains "no instance or given constraint" (C.prettyError err); _ -> False });
    let {
      loopClass = SClassDecl "Show" [("a", Star)] [] [];
      loopInst =
        SInstanceDecl [("a", Star)]
          [SPredicate "Show" [SCon "[]" [SCon "[]" [STVar "a"]]]]
          "Show" [SCon "[]" [STVar "a"]] [];
      loopDerived =
        SInstanceDecl [("a", Star)]
          [ SPredicate "$MLF.Derived" []
          , SPredicate "Show" [SCon "[]" [STVar "a"]]
          ]
          "Show" [SCon "Loop" [STVar "a"]] []
    };
    check "simplifyDerivedInstances fails explicitly when reduction budget is exhausted"
      (case Surface.simplifyDerivedInstances [loopClass] [("Ext", loopInst)] M.empty [("Main", loopDerived)] of {
         Left err -> recursiveContains "exceeded reduction limit" err;
         Right _ -> False
       });
    duoPos <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "DuoPos.hs"
      (sharedPrologue ++
       "module Main where {\n" ++
       "  import MLF.Primitive;\n" ++
       "  data Tag a = Tag deriving Show;\n" ++
       "  class Show (Tag a) => Cap a where { cap :: a -> Bool };\n" ++
       "  data W a = W a;\n" ++
       "  instance Cap a => Show (W a) where { show _ = \"W\" };\n" ++
       "  data Duo a = Duo a (W a) deriving Show;\n" ++
       "  instance Cap Int where { cap _ = True };\n" ++
       "  main = if eqString (textFromChars (show (Duo (7 :: Int) (W 7)))) \"Duo 7 W\" then 42 else 0\n" ++
       "}\n");
    case duoPos of {
      Left err -> check ("superclass Show (Tag a) => Cap a does not falsely prune Show a (positive): " ++ C.prettyError err) False;
      Right compiled -> groundLocalInt "superclass Show (Tag a) => Cap a does not falsely prune Show a (positive)" (C.compiledTerm compiled) 42
    };
    duoNeg <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "DuoNeg.hs"
      (sharedPrologue ++
       "module Main where {\n" ++
       "  import MLF.Primitive;\n" ++
       "  data Tag a = Tag deriving Show;\n" ++
       "  class Show (Tag a) => Cap a where { cap :: a -> Bool };\n" ++
       "  data W a = W a;\n" ++
       "  instance Cap a => Show (W a) where { show _ = \"W\" };\n" ++
       "  data Duo a = Duo a (W a) deriving Show;\n" ++
       "  data CapOnly = CapOnly;\n" ++
       "  instance Cap CapOnly where { cap _ = True };\n" ++
       "  main = show (Duo CapOnly (W CapOnly))\n" ++
       "}\n");
    check "superclass Show (Tag a) => Cap a preserves Show a requirement on Duo"
      (case duoNeg of { Left err -> recursiveContains "no instance or given constraint" (C.prettyError err); _ -> False });
    flagZeroPos <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "FlagZeroPos.hs"
      (sharedPrologue ++
       "module Main where {\n" ++
       "  import MLF.Primitive;\n" ++
       "  data Flag a = Flag deriving Ord;\n" ++
       "  instance Eq a => Eq (Flag a) where { (==) _ _ = True };\n" ++
       "  f :: Flag Int;\n" ++
       "  f = Flag;\n" ++
       "  main = if compare f f == EQ then 42 else 0\n" ++
       "}\n");
    case flagZeroPos of {
      Left err -> check ("zero-field data Flag a = Flag deriving Ord infers Eq a (positive): " ++ C.prettyError err) False;
      Right compiled -> groundLocalInt "zero-field data Flag a = Flag deriving Ord infers Eq a (positive)" (C.compiledTerm compiled) 42
    };
    flagZeroNeg <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "FlagZeroNeg.hs"
      (sharedPrologue ++
       "module Main where {\n" ++
       "  import MLF.Primitive;\n" ++
       "  data NoEq = NoEq;\n" ++
       "  data Flag a = Flag deriving Ord;\n" ++
       "  instance Eq a => Eq (Flag a) where { (==) _ _ = True };\n" ++
       "  f :: Flag NoEq;\n" ++
       "  f = Flag;\n" ++
       "  main = compare f f\n" ++
       "}\n");
    check "zero-field data Flag a = Flag deriving Ord requires Eq a via Eq (Flag a)"
      (case flagZeroNeg of { Left err -> recursiveContains "no instance or given constraint" (C.prettyError err); _ -> False });
    let {
      chainModuleHeader ctors =
        sharedPrologue ++
        "module Main where {\n" ++
        "  import MLF.Primitive;\n" ++
        "  class Rel a b where { rel :: a -> b -> Bool };\n" ++
        "  data Mark a b = Mark a b;\n" ++
        "  instance (Rel a b, Rel b a) => Show (Mark a b) where { show _ = \"M\" };\n" ++
        "  data Chain a b = " ++ ctors ++ " deriving Show;\n"
    };
    chainRecFirstPos <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "ChainRecFirstPos.hs"
      (chainModuleHeader "Step (Chain a b) | End (Mark a b)" ++
       "  instance Rel Int Bool where { rel _ _ = True };\n" ++
       "  instance Rel Bool Int where { rel _ _ = True };\n" ++
       "  v :: Chain Int Bool;\n" ++
       "  v = Step (End (Mark 1 True));\n" ++
       "  main = if eqString (textFromChars (show v)) \"Step (End M)\" then 42 else 0\n" ++
       "}\n");
    case chainRecFirstPos of {
      Left err -> check ("recursive field first with symmetric multi-param predicates converges (positive): " ++ C.prettyError err) False;
      Right compiled -> groundLocalInt "recursive field first with symmetric multi-param predicates converges (positive)" (C.compiledTerm compiled) 42
    };
    chainEndFirstPos <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "ChainEndFirstPos.hs"
      (chainModuleHeader "End (Mark a b) | Step (Chain a b)" ++
       "  instance Rel Int Bool where { rel _ _ = True };\n" ++
       "  instance Rel Bool Int where { rel _ _ = True };\n" ++
       "  v :: Chain Int Bool;\n" ++
       "  v = Step (End (Mark 1 True));\n" ++
       "  main = if eqString (textFromChars (show v)) \"Step (End M)\" then 42 else 0\n" ++
       "}\n");
    case chainEndFirstPos of {
      Left err -> check ("recursive field second with symmetric multi-param predicates converges (positive): " ++ C.prettyError err) False;
      Right compiled -> groundLocalInt "recursive field second with symmetric multi-param predicates converges (positive)" (C.compiledTerm compiled) 42
    };
    chainMissingRev <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "ChainMissingRev.hs"
      (chainModuleHeader "Step (Chain a b) | End (Mark a b)" ++
       "  instance Rel Int Bool where { rel _ _ = True };\n" ++
       "  v :: Chain Int Bool;\n" ++
       "  v = Step (End (Mark 1 True));\n" ++
       "  main = show v\n" ++
       "}\n");
    check "Chain deriving Show preserves Rel b a when only Rel a b is provided"
      (case chainMissingRev of { Left err -> recursiveContains "no instance or given constraint" (C.prettyError err); _ -> False });
    chainMissingFwd <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "ChainMissingFwd.hs"
      (chainModuleHeader "Step (Chain a b) | End (Mark a b)" ++
       "  instance Rel Bool Int where { rel _ _ = True };\n" ++
       "  v :: Chain Int Bool;\n" ++
       "  v = Step (End (Mark 1 True));\n" ++
       "  main = show v\n" ++
       "}\n");
    check "Chain deriving Show preserves Rel a b when only Rel b a is provided"
      (case chainMissingFwd of { Left err -> recursiveContains "no instance or given constraint" (C.prettyError err); _ -> False });

    -- 3. Mixed Rank-2 annotated + pattern lambdas & static exhaustiveness
    mlfInt "(\\(f :: forall a. a -> a) (x, y) -> if f True then f x + y else 0) (\\z -> z) (40, 2)" 42;
    mlfInt "(\\(x, y) (f :: forall a. a -> a) -> if f True then f x + y else 0) (40, 2) (\\z -> z)" 42;
    mlfInt "(\\(a, (b, c)) (f :: forall x. x -> x) (d, _) -> if f True then f a + b + c + d else 0) (10, (12, 8)) (\\z -> z) (12, panic \"unused\" :: Int)" 42;
    mlfInt "data Box a = Box a\n(\\(Box x) (f :: forall a. a -> a) -> if f True then f x else 0) (Box 42) (\\z -> z)" 42;
    mlfInt "(\\p@(a, b) (f :: forall x. x -> x) ~(c, d) -> if f True then f a + b + (case p of { (u, _) -> u }) else c + d) (20, 2) (\\z -> z) (panic \"lazy\" :: (Int, Int))" 42;
    mlfInt "(\\_ (f :: forall a. a -> a) -> if f True then f 42 else 0) (panic \"ignored\" :: Int) (\\z -> z)" 42;
    mlfInt "applyPair (f :: forall a. a -> a) (x, y) = if f True then f x + y else 0\napplyPair (\\z -> z) (40, 2)" 42;
    refutableCtorLambda <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "import MLF.Primitive\ndata Maybe a = Nothing | Just a\n(\\(Just x) -> x) (Just 1)");
    check "refutable single-clause constructor lambda stays statically non-exhaustive"
      (case refutableCtorLambda of {
         Left (CompileError Inference message) -> recursiveStartsWith "script.emlf:4:15: non-exhaustive case; missing: Nothing" message;
         _ -> False
       });
    refutableRank2CtorLambda <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "import MLF.Primitive\ndata Maybe a = Nothing | Just a\n(\\(f :: forall a. a -> a) (Just x) -> f x) (\\z -> z) (Just 1)");
    check "Rank-2 annotated + refutable constructor lambda stays statically non-exhaustive"
      (case refutableRank2CtorLambda of {
         Left (CompileError Inference message) -> recursiveStartsWith "script.emlf:4:39: non-exhaustive case; missing: Nothing" message;
         _ -> False
       });
    refutableLitLambda <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "import MLF.Primitive\n(\\1 -> 42) 1");
    check "refutable literal lambda stays statically non-exhaustive"
      (case refutableLitLambda of {
         Left (CompileError Inference message) -> eqString "non-exhaustive patterns" message;
         _ -> False
       });
    check "duplicate binder across annotated and pattern lambda parameter is rejected"
      (isLeft (mlfParse "\\(f :: Int) (f, y) -> f"))
  };
  -- Keep the producer's real Show entity intact through export, installation
  -- and cyclic discovery. Only the consumer determines source visibility.
  showsPrecChecks :: Artifact.CrateObject -> IO ();
  showsPrecChecks builtin = do {
    let {
      hidden result = case result of { Left (CompileError ModuleResolution _) -> True; _ -> False };
      compile mode libs body = C.compileModulesWithPrelude mode libs "Main.emlf" (mlfHeader ++ body);
      shared libs body = C.compileModulesWithPrelude NoImplicitPrelude libs "Main.hs"
        (prologue ++ "module Main where {\n" ++ body ++ "\n}\n");
      relay = M.fromList compareString [
        ("Relay", ("Relay.emlf", "module Relay (Show(..)) where\nimport Text.Show (Show(..))\n")),
        ("Text.Show", ("Text/Show.emlf", "module Text.Show (Show(..)) where\nimport MLF.Primitive (Show(..))\nimport Relay ()\n"))]
    };
    manual <- compile ImplicitPrelude M.empty
      "import MLF.Primitive\ndata T = T\ninstance Show T where { showsPrec d x s = s }\nshow T";
    check "mlf-haskell-v1 accepts showsPrec alone" (isRight manual);
    wide <- compile NoImplicitPrelude relay
      "import qualified Relay as R (Show(..))\nimport MLF.Primitive (Bool(..))\nR.showsPrec 11 True []";
    check "qualified re-export retains Show members in mlf-haskell-v1" (isRight wide);
    narrow <- compile ImplicitPrelude M.empty
      "import MLF.Primitive (Show(show))\ndata T = T\ninstance Show T where { showsPrec d x s = s }\nshow T";
    check "Show(show) grants no manual showsPrec" (hidden narrow);
    denied <- compile NoImplicitPrelude relay
      "import Relay hiding (showsPrec)\nshowsPrec";
    check "hiding on a cyclic re-export excludes showsPrec" (hidden denied);
    pickedMethod <- compile NoImplicitPrelude M.empty
      "import MLF.Primitive (Show(showsPrec), Bool(..))\nshowsPrec 0 True []";
    check "explicit method import without implicit Prelude" (isRight pickedMethod);
    missing <- compile NoImplicitPrelude M.empty "showsPrec";
    check "intrinsic import alone grants no showsPrec" (hidden missing);
    byAlias <- shared M.empty "import qualified MLF.Primitive as P;\nmain = P.showsPrec 0 P.True []";
    check "shared rejects qualified showsPrec" (hidden byAlias);
    picked <- shared M.empty "import MLF.Primitive (Show(showsPrec));\nmain = 1";
    check "shared rejects explicit Show(showsPrec)" (hidden picked);
    forwarded <- shared relay "import qualified Relay as R;\nmain = R.showsPrec";
    check "shared cannot acquire showsPrec through an mlf-haskell-v1 alias" (hidden forwarded);
    local <- compile ImplicitPrelude M.empty "showsPrec x = x\nshowsPrec 42";
    check "local showsPrec shadows only the implicit facade" (isRight local);
    other <- shared M.empty "import MLF.Primitive;\nclass Other a where { showsPrec :: a -> Int };\ninstance Other Bool where { showsPrec x = 42 };\nmain = showsPrec True";
    check "shared keeps another class's showsPrec" (isRight other);
    standalone <- C.compileWithPrelude ImplicitPrelude "StandaloneShowsPrec.emlf"
      (mlfHeader ++ "data T = T\ninstance Show T where { showsPrec d x s = if d == 11 then textToChars \"x\" else s }\n" ++
       "if eqString (textFromChars (showsPrec 11 T [])) \"x\" then 42 else 0");
    case standalone of {
      Left err -> check ("standalone showsPrec: " ++ C.prettyError err) False;
      Right compiled -> groundLocalInt "standalone showsPrec dispatch" (C.compiledTerm compiled) 42
    };
    raw <- recursiveRight "reread builtin Show method" (BuiltinContext.prepareObject "show-view" builtin);
    installed <- recursiveRight "check reread Prelude" (BuiltinContext.checkCompilerPrelude raw);
    let {
      provided = BuiltinContext.environment installed;
      names = Modules.resolveNames (BuiltinContext.names installed);
      rewrite syntax mode = Standalone.rewriteRootForProfile syntax mode names provided (SProgram [] (SVar "MLF.Primitive.showsPrec"));
      -- Keep the complete binding table even when a host narrows or qualifies its interface.
      hostView label syntax env prefix exposedMethod = do {
        let {
          run = Standalone.rewriteRootForProfile syntax ImplicitPrelude names env;
          direct name = run (SProgram [] (SVar name));
          ctor = ConstructorDecl "T" [];
          cls = prefix ++ "Show";
          instanceRoot inst = run (SClassProgram [DataDecl "T" [] [ctor]] [] [inst] (SIntLit 0));
          manual name body = instanceRoot (SInstanceDecl [] [] cls [SCon "T" []] [(name,body)]);
          rhs = SLam "d" Nothing (SLam "x" Nothing (SLam "s" Nothing (SVar "s")));
          completed result = case result of {
            Left _ -> False;
            Right root -> case Standalone.rewrittenProgram root of {
              SClassProgram _ _ [SInstanceDecl _ _ _ _ methods] _ ->
                length methods == 3 && all (\name -> case Modules.bindingSpelling names
                  (Modules.Entity "MLF.Primitive" name (Modules.Method "Show")) of {
                    Left _ -> False;
                    Right actual -> elem eqString actual (map fst methods)
                  }) ["showsPrec","show","showList"];
              _ -> False
            }
          }
        };
        check (label ++ " direct reference")
          (if exposedMethod then isRight (direct (prefix ++ "showsPrec")) else isLeft (direct (prefix ++ "showsPrec")));
        check (label ++ " unqualified reference")
          (if exposedMethod && eqString prefix "" then isRight (direct "showsPrec") else isLeft (direct "showsPrec"));
        check (label ++ " manual method") (let { result = manual "showsPrec" rhs } in
          if exposedMethod then completed result else case result of {
            Left message -> eqString message "instance method is not visible: showsPrec";
            Right _ -> False
          });
        derived <- recursiveRight label (P.buildDerivedInstances True "T" [] [ctor] [] [cls]);
        check (label ++ " deriving Show") (case derived of { [inst] -> completed (instanceRoot inst); _ -> False });
        check (label ++ " show alone supplies defaults") (completed (manual "show" (SLam "x" Nothing (SConstructor "[]"))))
      };
      method env = Set.member Modules.compareEntity Modules.showsPrecEntity (Modules.lookupEntities Modules.Terms "showsPrec" env);
      src syntax items = SourceModule "Cycle.emlf" (Just "Cycle") Nothing items [] [] [] [] Nothing syntax emptySourceFrontendDecls;
      ordinary selection = Import "Relay" False Nothing selection;
      intrinsic = Import "MLF.Primitive" True (Just "$MLF.Intrinsics") Everything;
      allShow = ExportType "Show" AllMembers;
      exposed = [Everything, Hiding [ExportValue "show"], Only [allShow]];
      restricted = [Only [ExportType "Show" (Members ["show"])], Hiding [allShow], Only []];
      matches syntax entry env expected = let {
        consumer = src syntax [entry];
        selection = Modules.importSelection entry;
        encoded = Cut.siteSelection consumer entry env;
        projected = Modules.selectImport env encoded;
        sourceView = Modules.selectImport (Modules.importInterface consumer entry env) selection
      } in SourceEquality.eqSelection encoded expected && case (projected, sourceView) of {
        (Right a, Right b) -> Modules.eqInterface a b;
        _ -> False
      };
      unchanged syntax env selection = matches syntax (ordinary selection) env selection;
      hide = Hiding [ExportValue "showsPrec"];
      spec = Crate.CrateSpec "sites" "" ImplicitPrelude [] [] "" "";
      srcs = [src MlfHaskellV1 [], SourceModule "Use.hs" (Just "Use") Nothing [ordinary (Only [allShow])]
        [] [] [] [] Nothing SharedHaskellV1 emptySourceFrontendDecls];
      providers = M.fromList compareString [("Prelude",provided),("MLF.Primitive",provided),("Relay",provided)];
      sameSites = eqList (eqPair eqString (eqList (eqPair eqString SourceEquality.eqSelection)));
      expectedSites internal members =
        [("Cycle",[("Prelude",Everything),("MLF.Primitive",internal)]),
         ("Use",[("MLF.Primitive",internal),("Relay",Only [ExportType "Show" members])])];
      partial syntax = Modules.partialScope NoImplicitPrelude (M.singleton "Relay" provided)
        (src syntax [ordinary (Only [allShow])]) Modules.emptyInterface
    };
    check "installed Prelude uses the standalone consumer profile"
      (isRight (rewrite MlfHaskellV1 ImplicitPrelude) &&
       isLeft (rewrite SharedHaskellV1 ImplicitPrelude) &&
       isLeft (rewrite MlfHaskellV1 NoImplicitPrelude));
    hostView "MLF full" MlfHaskellV1 provided "" True;
    hostView "MLF restricted" MlfHaskellV1 (Modules.publicPrimitiveInterface provided) "" False;
    hostView "MLF qualified" MlfHaskellV1 (Modules.qualify "P" provided) "P." True;
    hostView "shared full" SharedHaskellV1 provided "" False;
    hostView "shared restricted" SharedHaskellV1 (Modules.publicPrimitiveInterface provided) "" False;
    hostView "shared qualified" SharedHaskellV1 (Modules.qualify "P" provided) "P." False;
    check "a local showsPrec still shadows the hidden selector"
      (isRight (Standalone.rewriteRootForProfile SharedHaskellV1 ImplicitPrelude names provided
        (SProgram [] (SLam "showsPrec" Nothing (SVar "showsPrec")))));
    check "source sites preserve raw selections with opaque namespace values"
      (sameSites (Cut.sites spec srcs (M.singleton "Prelude" ())) (expectedSites Everything AllMembers));
    check "artifact sites project intrinsic and shared imports in source order"
      (sameSites (Cut.projectedSites spec srcs providers) (expectedSites hide (Members ["show","showList"])));
    check "cyclic partial import filters before Show(..)" (method provided && method (partial MlfHaskellV1) && not (method (partial SharedHaskellV1)));
    check "project dialect selection onto provider before discarding aliases"
      (matches MlfHaskellV1 intrinsic provided hide &&
       matches SharedHaskellV1 (ordinary Everything) provided hide &&
       matches SharedHaskellV1 (Import "Prelude" True (Just "P") Everything) provided hide &&
       matches SharedHaskellV1 (Import "Text.Show" True (Just "T") Everything) provided hide &&
       matches MetadataSyntax (ordinary Everything) provided hide &&
       matches SharedHaskellV1 (ordinary (Hiding [ExportValue "show"])) provided
         (Hiding [ExportValue "showsPrec",ExportValue "show"]) &&
       matches SharedHaskellV1 (ordinary (Only [allShow])) provided
         (Only [ExportType "Show" (Members ["show","showList"])]) &&
       all (unchanged MlfHaskellV1 provided) (append exposed restricted) &&
       all (unchanged SharedHaskellV1 provided) restricted &&
       unchanged SharedHaskellV1 (Modules.interface [Modules.Entity "Relay" "showsPrec" Modules.Value]) Everything)
  };

  mlfWaveF2Pr1Checks :: IO ();
  mlfWaveF2Pr1Checks = let {
    crateName = "wave-f2-pr1";
    defName entity = Artifact.definitionName crateName entity;
    boxEntity = Modules.Entity "M" "Box" Modules.Datatype;
    boxCtorEntity = Modules.Entity "M" "Box" (Modules.Constructor "Box");
    maybeEntity = Modules.Entity "M" "Maybe2" Modules.Datatype;
    nothingCtorEntity = Modules.Entity "M" "Nothing2" (Modules.Constructor "Maybe2");
    justCtorEntity = Modules.Entity "M" "Just2" (Modules.Constructor "Maybe2");
    classEntity = Modules.Entity "M" "C" Modules.Class;
    methodEntity = Modules.Entity "M" "m" (Modules.Method "C");
    synEntity = Modules.Entity "M" "Alias" Modules.TypeSynonym;
    fieldEntity = Modules.Entity "M" "unBox" (Modules.FieldSelector "Box");
    valEntity = Modules.Entity "M" "op" Modules.Value;
    boxTyName = defName boxEntity;
    boxCtorName = defName boxCtorEntity;
    maybeTyName = defName maybeEntity;
    nothingCtorName = defName nothingCtorEntity;
    justCtorName = defName justCtorEntity;
    className = defName classEntity;
    methodName = defName methodEntity;
    synName = defName synEntity;
    fieldName = defName fieldEntity;
    valName = defName valEntity;
    wrapperNewtype = defName (Modules.Entity "M" "$newtype_Box" Modules.Value);
    wrapperDefault = defName (Modules.Entity "M" "$default_C_m" Modules.Value);
    wrapperStrict = defName (Modules.Entity "M" "$strict_Box" Modules.Value);
    boxDecl = DataDecl boxTyName ["a"] [ConstructorDecl boxCtorName [Parameter "a"]];
    maybeDecl = DataDecl maybeTyName ["a"]
      [ConstructorDecl nothingCtorName [], ConstructorDecl justCtorName [Parameter "a"]];
    classDecl = SClassDecl className [("a", Star)] []
      [(methodName, SArrow (STVar "a") (STVar "a"))];
    intTy = XCon "Int" [];
    synTypes =
      [ STVar "a"
      , SBottom
      , SBottomKind Star
      , SBottomKind (KArrow Star Star)
      , SArrow (STVar "a") (SCon "Int" [])
      , STypeApp (SCon "[]" []) (STVar "a")
      , SCon "()" []
      , SCon "[]" [STVar "a"]
      , SCon "(,)" [STVar "a", SCon "Int" []]
      , SForall Flexible "b" SBottom (STVar "b")
      , SForall Rigid "c" (SBottomKind Star) (STVar "c")
      , SQualified [SPredicate "Eq" [STVar "a"]] (STVar "a")
      ];
    richMeta = Modules.FrontendMetadata
      [(valEntity, InfixLeft 0), (boxCtorEntity, InfixRight 5), (fieldEntity, InfixNone 9)]
      (TypeSynonymDecl synName [("a", Star)] (SCon "Box" [STVar "a"]) : zipWith (\i ty -> TypeSynonymDecl ("Syn" ++ showInt i) [("a", Star)] ty) (range 0 11) synTypes)
      [(boxTyName, boxCtorName, wrapperNewtype)]
      [(boxTyName, boxCtorName, ["unBox"])]
      [(className, methodName, wrapperDefault)]
      [(boxCtorName, [True], wrapperStrict)] [];
    bindings =
      [(valName, intTy)
      ,(fieldName, intTy)
      ,(wrapperNewtype, intTy)
      ,(wrapperDefault, intTy)
      ,(wrapperStrict, intTy)];
    protection = map (\pair -> (fst pair, False)) bindings;
    mkIface exports meta = Artifact.CrateInterface crateName [] ["M"]
      [("M", exports)] [("M", [])] [boxDecl, maybeDecl] [classDecl] [] [boxDecl, maybeDecl]
      bindings "" "checked" protection meta;
    emptyIface = mkIface [boxEntity, boxCtorEntity, valEntity] Modules.emptyFrontendMetadata;
    richIface = mkIface [boxEntity, boxCtorEntity, synEntity, fieldEntity, valEntity] richMeta;
    envelopeParity iface = case Artifact.envelopeSemanticFingerprint Artifact.crateEnvelopeLimits Artifact.envelopeEmptyRenderBudget iface of {
      Right (_, digest) -> eqString digest (Artifact.semanticFingerprint iface);
      Left _ -> False
    };
    graphFieldsRoundTrip iface = let {
      value = Structure.toCrateInterfaceFields (Artifact.binaryInterfaceFields iface)
    } in case (bindEither (Structure.fromCrateInterfaceFields value) Artifact.fromBinaryInterfaceFields, (do {
      graph <- Wire.planGraph Wire.defaultLimits [value];
      case Wire.graphRoots graph of {
        [root] -> bindEither (Structure.fromGraphCrateInterfaceFields graph root) Artifact.fromBinaryInterfaceFields;
        _ -> Left "expected single root"
      }
    })) of {
      (Right a, Right b) ->
        eqString (Artifact.encodeInterface a) (Artifact.encodeInterface iface) &&
        eqString (Artifact.encodeInterface b) (Artifact.encodeInterface iface);
      _ -> False
    };
    nonEmptySourceDecls = SourceFrontendDecls
      [FixityDecl (InfixLeft 6) ["+"]] [] [] [] [] [] [] False;
    sharedWith expr pat decls = SourceModule "Check.hs" (Just "Check") Nothing [] [] [] []
      [("f", Nothing, SCase expr [SAlternative pat (SIntLit 1)])] Nothing SharedHaskellV1 decls;
    newExprs =
      [ SInfixChain (SIntLit 1) [(SInfixItem "+" False Nothing, SIntLit 2)]
      , SLeftSection (SIntLit 1) (SInfixItem "+" False Nothing)
      , SRightSection (SInfixItem "+" False Nothing) (SIntLit 2)
      , SUnaryNeg (SIntLit 1)
      , SRecordConstruct "Box" [("unBox", SIntLit 1)]
      , SRecordUpdate (SVar "r") [("unBox", SIntLit 1)]
      , SGuard (SBoolLit True) (SIntLit 1) SGuardFail
      , SGuardFail
      , SFixityScope [FixityDecl (InfixLeft 6) ["+"]] (SIntLit 1)
      ];
    newPatterns =
      [ SInfixPatternChain (SDefaultPattern Nothing) [(":", SDefaultPattern Nothing)]
      , SRecordPattern "Box" [("unBox", SDefaultPattern Nothing)]
      ]
  } in do {
    check "Role TypeSynonym and FieldSelector metadata"
      (Modules.roleCode Modules.TypeSynonym == 9 &&
       Modules.roleCode (Modules.FieldSelector "Box") == 10 &&
       Modules.compareSpace (Modules.space synEntity) Modules.Types == 0 &&
       Modules.compareSpace (Modules.space fieldEntity) Modules.Terms == 0 &&
       isNothing (Modules.parent synEntity) &&
       (case Modules.parent fieldEntity of { Just (o, dt) -> eqString o "M" && eqString dt "Box"; Nothing -> False }) &&
       (case Separate.decodeEntity (Separate.entityEncoding synEntity) of { Right e -> Modules.compareEntity e synEntity == 0; Left _ -> False }) &&
       (case Separate.decodeEntity (Separate.entityEncoding fieldEntity) of { Right e -> Modules.compareEntity e fieldEntity == 0; Left _ -> False }));
    check "MLFCI-7 text round-trip preserves non-empty FrontendMetadata"
      (case Artifact.decodeInterface (Artifact.encodeInterface richIface) of {
        Right restored -> eqString (Artifact.encodeInterface restored) (Artifact.encodeInterface richIface);
        Left _ -> False
      });
    check "MLFCI-7 binary VNode 242/220 tree and graph round-trip"
      (graphFieldsRoundTrip emptyIface && graphFieldsRoundTrip richIface);
    check "semanticFingerprint matches envelopeSemanticFingerprint on empty and non-empty FrontendMetadata"
      (envelopeParity emptyIface && envelopeParity richIface &&
       not (eqString (Artifact.semanticFingerprint emptyIface) (Artifact.semanticFingerprint richIface)));
    check "validateInterface accepts valid empty and non-empty FrontendMetadata and exports"
      (isRight (Artifact.validateInterface emptyIface) && isRight (Artifact.validateInterface richIface));
    check "validateInterface rejects undeclared TypeSynonym export"
      (isLeft (Artifact.validateInterface (mkIface [boxEntity, synEntity] Modules.emptyFrontendMetadata)));
    check "validateInterface rejects out-of-range fixity precedence"
      (isLeft (Artifact.validateInterface (mkIface [] (Modules.FrontendMetadata [(valEntity, InfixLeft (0 - 1))] [] [] [] [] [] []))) &&
       isLeft (Artifact.validateInterface (mkIface [] (Modules.FrontendMetadata [(valEntity, InfixRight 10)] [] [] [] [] [] []))));
    check "validateInterface rejects duplicate fixities and missing wrapper bindings"
      (isLeft (Artifact.validateInterface (mkIface [] (Modules.FrontendMetadata [(valEntity, InfixLeft 5), (valEntity, InfixRight 5)] [] [] [] [] [] []))) &&
       isLeft (Artifact.validateInterface (mkIface [] (Modules.FrontendMetadata [] [] [(boxTyName, boxCtorName, "missing")] [] [] [] []))) &&
       isLeft (Artifact.validateInterface (mkIface [] (Modules.FrontendMetadata [] [] [] [] [(className, methodName, "missing")] [] []))) &&
       isLeft (Artifact.validateInterface (mkIface [] (Modules.FrontendMetadata [] [] [] [] [] [(boxCtorName, [True], "missing")] []))));
    check "validateInterface rejects multi-constructor newtype, duplicate synonym params, and undeclared class defaults"
      (isLeft (Artifact.validateInterface (mkIface [] (Modules.FrontendMetadata [] [] [(maybeTyName, justCtorName, wrapperNewtype)] [] [] [] []))) &&
       isLeft (Artifact.validateInterface (mkIface [] (Modules.FrontendMetadata [] [TypeSynonymDecl synName [("a", Star), ("a", Star)] (STVar "a")] [] [] [] [] []))) &&
       isLeft (Artifact.validateInterface (mkIface [] (Modules.FrontendMetadata [] [TypeSynonymDecl synName [("", Star)] (SCon "Int" [])] [] [] [] [] []))) &&
       isLeft (Artifact.validateInterface (mkIface [] (Modules.FrontendMetadata [] [] [] [] [("MissingClass", methodName, wrapperDefault)] [] []))) &&
       isLeft (Artifact.validateInterface (mkIface [] (Modules.FrontendMetadata [] [] [] [] [(className, "missingMethod", wrapperDefault)] [] []))));
    check "validateInterface rejects strictBits and record field arity mismatches"
      (isLeft (Artifact.validateInterface (mkIface [] (Modules.FrontendMetadata [] [] [] [] [] [(boxCtorName, [True, False], wrapperStrict)] []))) &&
       isLeft (Artifact.validateInterface (mkIface [] (Modules.FrontendMetadata [] [] [] [(boxTyName, boxCtorName, ["a", "b"])] [] [] []))) &&
       isLeft (Artifact.validateInterface (mkIface [] (Modules.FrontendMetadata [] [] [] [(boxTyName, boxCtorName, ["a", "a"])] [] [] []))));
    check "standaloneProgram rejects non-empty SourceFrontendDecls"
      (isLeft (P.standaloneProgram (SourceModule "Script.emlf" Nothing Nothing [] [] [] [] [] (Just (SIntLit 1)) MlfHaskellV1 nonEmptySourceDecls)));
    check "validateSharedModule rejects non-empty SourceFrontendDecls and new surface AST nodes"
      (isLeft (P.validateSharedModule (sharedWith (SIntLit 1) (SDefaultPattern Nothing) nonEmptySourceDecls)) &&
       all (\e -> isLeft (P.validateSharedModule (sharedWith e (SDefaultPattern Nothing) emptySourceFrontendDecls))) newExprs &&
       all (\p -> isLeft (P.validateSharedModule (sharedWith (SIntLit 1) p emptySourceFrontendDecls))) newPatterns)
  };
  mlfWaveF1bGuardChecks :: IO ();
  mlfWaveF1bGuardChecks = let {
    compileScript mode text = C.compileModulesWithPrelude mode M.empty "script.emlf" (mlfHeader ++ text);
    compileMlf text = compileScript ImplicitPrelude ("import MLF.Primitive\n" ++ text);
    expectFail label mode text expectedPhase expectedSub = do {
      result <- compileScript mode text;
      check label (case result of {
        Left (CompileError p message) -> eqString (showPhase p) (showPhase expectedPhase) &&
          (recursiveStartsWith expectedSub message ||
           (recursiveStartsWith "script.emlf:" message && recursiveContains expectedSub message));
        Right _ -> False
      })
    };
    showPhase p = case p of {
      Parsing -> "Parsing";
      ModuleResolution -> "ModuleResolution";
      Inference -> "Inference";
      Resolution -> "Resolution";
      _ -> "Other"
    };
    parseMod name text = P.parseModule (name ++ ".emlf") (mlfHeader ++ text)
  } in do {
    -- 1. Cross-clause equation guard fallthrough (single & multi-arg, Module + Standalone paths)
    mlfInt "f x | x > 10 = 100 | x > 0 = x\nf 0 = 42\nf _ = 0\nf 20 + f 5 + f 0 + f (-3) - 105" 42;
    mlfScriptInt "f x | x > 10 = 100 | x > 0 = x\nf 0 = 42\nf _ = 0\nf 0" 42;
    mlfInt "g x y | x > 0 = x + y\ng 0 y = y\ng _ _ = 7\ng 10 2 + g 0 23 + g (-1) 99" 42;

    -- 2. Constructor + guard fallthrough (to sibling constructor, wildcard, and complete-family + wildcard)
    mlfInt "data Maybe a = Nothing | Just a\nh (Just x) | x > 0 = x\nh (Just _) = 10\nh Nothing = 20\nh (Just 12) + h (Just (-1)) + h Nothing" 42;
    mlfInt "data Maybe a = Nothing | Just a\nh (Just x) | x > 0 = x\nh _ = 20\nh (Just 2) + h (Just (-1)) + h Nothing" 42;
    mlfInt "data Maybe a = Nothing | Just a\nh (Just x) | x > 0 = x\nh Nothing = 10\nh _ = 30\nh (Just 2) + h Nothing + h (Just (-5))" 42;

    -- 3. Guarded case alternatives with flat patterns (bypassing flat SCase fast path)
    mlfInt "data Maybe a = Nothing | Just a\ncase Just (-3) of { Just n | n > 0 -> n; Just _ -> 42; Nothing -> 0 }" 42;
    mlfInt "case 0 of { n | n > 0 -> 1; _ -> 42 }" 42;
    mlfScriptInt "case 0 of { n | n > 0 -> 1; _ -> 42 }" 42;

    -- 4. Clause-scoped where (value & pattern bindings): zero leakage & lazy fallback / lazy where
    mlfInt "y = 40\nf x | ok = y where { y = x + 1; ok = y > 10 }\nf x = y + x\nf 2" 42;
    mlfInt "f x | a > 0 = a + b where { (a, b) = (x, 2) }\nf _ = 42\nf 40 + f 0 - 42" 42;
    mlfInt "f x | x > 0 = 42\nf _ = panic \"fallback evaluated eagerly\"\nf 1" 42;
    mlfInt "f x | x > 0 = y where { y = panic \"unused where evaluated eagerly\" }\nf _ = 42\nf 0" 42;

    -- 5. Ordinary shadowable otherwise (parameter, let, standalone top-level, module top-level, qualified)
    mlfInt "f otherwise | otherwise = 10\nf _ = 32\nf True + f False" 42;
    mlfInt "let { otherwise = False } in case 1 of { _ | otherwise -> 1; _ -> 42 }" 42;
    mlfInt "let { otherwise = False } in case 1 of { _ | otherwise -> 1 | MLF.Primitive.otherwise -> 42 }" 42;
    mlfScriptInt "otherwise = False\nf x | otherwise = 1\nf _ = 42\nf 0" 42;
    mlfScriptInt "f x | otherwise = x\nf 42" 42;
    mlfScriptInt "module Main where\nimport MLF.Primitive hiding (otherwise)\notherwise = False\nf x | otherwise = 1\nf _ = 42\nmain = f 0" 42;
    mlfScriptInt "module Main where\nimport qualified MLF.Primitive as P\nf x | x P.> 0 = x | P.otherwise = 42\nmain = f 0" 42;

    -- 6. Overloaded string patterns + guarded fallthrough (1-arg direct and 2-arg non-direct)
    mlfInt "f :: String -> Int\nf \"a\" | False = 1\nf \"a\" = 42\nf _ = 0\nf \"a\"" 42;
    mlfInt "data Maybe a = Nothing | Just a\ng :: String -> Maybe Int -> Int\ng \"a\" (Just x) | x > 0 = x\ng _ _ = 20\ng \"a\" (Just 2) + g \"a\" (Just (-1)) + g \"b\" (Just 9)" 42;

    -- 7. As-pattern (@) and lazy pattern (~) with guarded fallthrough
    mlfInt "f p@(a, b) | a > 0 = (case p of { (u, _) -> u }) + b\nf _ = 20\nf (20, 2) + f (0, 99)" 42;
    mlfInt "g ~(a, b) | a > 0 = b\ng _ = 20\ng (1, 22) + g (0, panic \"lazy unused\")" 42;

    -- 8. Nested guarded case inside guarded equation (inner fallthrough stays inner)
    mlfInt "f x | x >= 0 = case x of { n | n > 10 -> 100; _ -> 42 }\nf _ = 0\nf 5 + f (-1)" 42;

    -- 9. Polymorphic guarded fallthrough, Rank-2 annotated parameter with guard, and guarded instance methods
    mlfInt "pick flag | flag = (\\x -> x)\npick _ = (\\y -> y)\nif pick False True then pick True 42 else 0" 42;
    mlfInt "apply (f :: forall a. a -> a) (x, y) | x > 0 = f x + y | otherwise = f y\napply (\\z -> z) (20, 2) + apply (\\z -> z) (0, 20)" 42;
    mlfInt "data Maybe a = Nothing | Just a\nclass Eval a where { eval :: a -> Int }\ninstance Eval (Maybe Int) where { eval (Just n) | n > 0 = n; eval _ = 42 }\neval (Just (-5))" 42;
    mlfInt "let { step n | n > 0 = n; step _ = 42 } in step (-1)" 42;

    -- 10. Static exhaustiveness rejections (parseable H2010, rejected statically, zero runtime PPanic)
    check "unguarded-fallback-free equations/cases parse in mlf-haskell-v1"
      (isRight (mlfParse "f n | n > 0 = 1") &&
       isRight (mlfParse "case 1 of { n | n > 0 -> 2 }") &&
       isRight (mlfParse "case 1 of { n | otherwise -> 2 | otherwise -> 3 }"));
    expectFail "single-clause guard without fallback is statically non-exhaustive"
      ImplicitPrelude "import MLF.Primitive\nf n | n > 0 = 1\nf 1" Inference "non-exhaustive patterns";
    expectFail "guarded case without fallback is statically non-exhaustive"
      ImplicitPrelude "import MLF.Primitive\ncase 1 of { n | n > 0 -> 2 }" Inference "non-exhaustive patterns";
    expectFail "constructor guard without fallback for same constructor is non-exhaustive"
      ImplicitPrelude "import MLF.Primitive\ndata Maybe a = Nothing | Just a\nf (Just x) | x > 0 = x\nf Nothing = 0\nf (Just 1)" Inference "non-exhaustive patterns";
    expectFail "shadowed otherwise does not satisfy static exhaustiveness"
      ImplicitPrelude "import MLF.Primitive\nlet { otherwise = False } in case 1 of { _ | otherwise -> 1 }" Inference "non-exhaustive patterns";
    expectFail "NoImplicitPrelude rejects unbound otherwise in module guard"
      NoImplicitPrelude "module Main where\nf x | otherwise = 1\nmain = f 0" ModuleResolution "";
    expectFail "NoImplicitPrelude rejects unbound otherwise in standalone guard"
      NoImplicitPrelude "f x | otherwise = 1\nf 0" ModuleResolution "";

    -- 11. Unreachable guard / clause & non-Bool annotated guard rejections
    expectFail "guard after unshadowed otherwise is unreachable"
      ImplicitPrelude "import MLF.Primitive\ncase 1 of { n | otherwise -> 2 | otherwise -> 3 }" Inference "unreachable guard branch";
    expectFail "guard after literal True is unreachable"
      ImplicitPrelude "import MLF.Primitive\nf x | True = 1 | x > 0 = 2\nf 1" Inference "unreachable guard branch";
    expectFail "clause after total guarded clause is unreachable"
      ImplicitPrelude "import MLF.Primitive\nf x | x > 0 = 1 | otherwise = 2\nf _ = 3\nf 1" Inference "unreachable pattern or function equation";
    badGuardAnn <- compileMlf "f x | (otherwise :: Int) = 1 | otherwise = 2\nf 0";
    check "annotated non-Bool otherwise guard is rejected at Inference"
      (case badGuardAnn of { Left (CompileError Inference _) -> True; _ -> False });

    -- 12. Cross-crate sealed .mlfci/.mlfco round-trip for fallthrough guards + where
    let {
      guardLib = "module GuardLib where\nclassify x | ok = y where { y = x + 1; ok = y > 10 }\nclassify 0 = 42\nclassify _ = 7\n";
      guardClient = "module Main where\nimport GuardLib (classify)\nmain = classify 15 + classify 0 + classify (-1) - 23\n"
    };
    gLibParsed <- recursiveRight "parse guard producer crate" (parseMod "GuardLib" guardLib);
    gBuiltin <- recursiveRight "builtin dependency for guards" Artifact.builtinPrelude;
    let { gBase = [("/builtin/prelude.mlfci", Artifact.objectInterface gBuiltin)] };
    gLibBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "guardlib" "" [gLibParsed] gBase;
    gLibRoot <- recursiveRight "compile guard producer crate" (mapLeft C.prettyError gLibBuilt);
    let { gLibObj = Session.rootObject gLibRoot; gLibIface = Artifact.objectInterface gLibObj };
    gClientParsed <- recursiveRight "parse guard client crate" (parseMod "Main" guardClient);
    gClientBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "guardclient" "Main" [gClientParsed]
      (("/guardlib.mlfci", gLibIface) : gBase);
    gClientRoot <- recursiveRight "compile guard client crate" (mapLeft C.prettyError gClientBuilt);
    gLinked <- recursiveRight "link cross-crate fallthrough guards"
      (Artifact.linkObjects [Session.rootObject gClientRoot, gLibObj, gBuiltin] "guardclient");
    groundLocalInt "cross-crate fallthrough guards evaluation" gLinked 42;

    -- Comma-separated Boolean guards. A failing qualifier skips its tail and
    -- tries the next branch before the next equation or case alternative.
    check "one guard keeps its original condition and failure edge"
      (case mlfParse "f x | x = 1" of {
        Right (SourceModule _ _ _ _ _ _ _ [(_, _, SLam _ Nothing
          (SGuard (SCallSite _ _ (SVar _)) (SIntLit 1) SGuardFail))] _ _ _) -> True;
        _ -> False
      });
    mlfScriptInt "f x | x > 0, x < 10 = 1\nf _ = 0\nf 1 + f 9 + f 0 + f 10" 2;
    mlfInt "f x | x > 0, x < 10, panic \"late\" = 0 | x > 9, x < 20 = 2\nf _ = 40\nf 10 + f 0" 42;
    mlfScriptInt "case 0 of { n | False, panic \"late\" -> n | True, n > 0 -> 1; _ -> 42 }" 42;
    mlfInt "case 1 of { n | True, n > 1 -> 0 | n > 0, n < 2 -> 42; _ -> 1 }" 42;
    mlfInt "f x | x > 0, x < 3 = case x of { n | True, n > 1 -> 0; _ -> 42 }\nf _ = 1\nf 1" 42;
    mlfInt "f :: String -> Int -> Int\nf \"a\" n | n > 0, n < 2 = 2\nf _ _ = 40\nf \"a\" 1 + f \"a\" 2" 42;
    mlfInt "ok (x,(y,z)) = x + y == z\nf x | ok (x,(2,42)), (let { y = x } in y > 0) = x + 2\nf _ = 0\nf 40" 42;
    mlfScriptInt "module Main where\nimport MLF.Primitive hiding ((&&))\na && b = False\nf x | x > 0, x < 10, x == 1 = 42\nf _ = 0\nmain = f 1" 42;
    forced <- compileMlf "f x | x, False = 0\nf _ = 1\nf (panic \"first guard\")";
    compiled <- recursiveRight "compile strict first guard" (mapLeft C.prettyError forced);
    let { term = C.compiledTerm compiled };
    state <- recursiveRight "prepare strict first guard" (Runtime.prepare False term);
    check "a later False still demands the first guard"
      (case Runtime.evaluate (fst state) (Runtime.REnv M.empty) (X.erase term) of {
        Left message -> recursiveStartsWith "first guard" message;
        Right _ -> False
      });

    -- Every qualifier resolves otherwise in its own row's lexical scope.
    mlfScriptInt "f otherwise | True, otherwise = 1\nf _ = 42\nf False" 42;
    mlfScriptInt "f x | otherwise, True = 1 where { otherwise = False }\nf x | True, otherwise = x\nf 42" 42;
    mlfScriptInt "case 42 of { n | MLF.Primitive.otherwise, True, otherwise -> n }" 42;
    mlfScriptInt "module Main where\nimport MLF.Primitive\nimport qualified MLF.Primitive as P\nf x | True, otherwise = 1 where { otherwise = False }\nf x | P.otherwise, True, P.otherwise = x\nmain = f 42" 42;
    mlfTypeError "f x | False, (1 :: Int) = x\nf _ = 42\nf 0";
    mlfTypeError "case 0 of { n | True, (otherwise :: Int) -> n; _ -> 42 }";
    expectFail "an unbound later guard is still resolved"
      NoImplicitPrelude "f x | x, otherwise = 1\nf _ = 0\nf 1" ModuleResolution "";
    expectFail "a True prefix does not make a guard list exhaustive"
      ImplicitPrelude "f x | True, False = x\nf 0" Inference "non-exhaustive patterns";
    expectFail "a shadowed otherwise does not establish coverage"
      ImplicitPrelude "case False of { otherwise | True, otherwise -> 1 }" Inference "non-exhaustive patterns";
    expectFail "total guard list makes the next branch unreachable"
      ImplicitPrelude "case 1 of { n | otherwise, True -> n | False -> 2 }" Inference "unreachable guard branch";
    expectFail "total guard list makes the next equation unreachable"
      ImplicitPrelude "f x | True, otherwise = x\nf _ = 0\nf 1" Inference "unreachable pattern or function equation";

    check "malformed comma guards and unsupported let/if-comma guards remain rejected"
      (all (\s -> isLeft (mlfParse s)) [
        "f x | x, = 1", "case 0 of { n | True, -> n }", "f x | True, , x = 1",
        "case 1 of { n | True, let { x = n }, x > 0 -> x }",
        "if { | True, False -> 0; | otherwise -> 1 }"]);
    check "comma guards stay out of shared and retired legacy marker"
      (reject "f x | x, True = 1 | otherwise = 0" &&
       isLeft (P.parseModule "Legacy.emlf" "-- mlf:syntax legacy-emlf-v1\nf x | x, True = 1 | otherwise = 0") &&
       isRight (P.parseModule "Default.emlf" "f x | x, True = 1 | otherwise = 0"));

    -- Refutable unary constructor pattern guards in mlf-haskell-v1 (A06).
    mlfScriptInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "extract x\n",
        "  | Just y <- x, y > 10 = y\n",
        "  | Just y <- x = y + 30\n",
        "  | otherwise = 0\n",
        "extract (Just 12) + extract (Just 0) + extract Nothing"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "pick x = case x of\n",
        "  v | v > 0, Just y <- Just (v + 1), y > 40 -> y\n",
        "    | otherwise -> 0\n",
        "pick 41 + pick 0"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "data Either a b = Left a | Right b\n",
        "chain x\n",
        "  | Left e <- x, Just y <- e = y\n",
        "  | Right n <- x = n\n",
        "  | otherwise = 99\n",
        "chain (Left (Just 40)) + chain (Right 2) + (chain (Left Nothing) - 99)"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "skip x\n",
        "  | False, Just y <- panic \"skipped pattern guard\" = y\n",
        "  | otherwise = 42\n",
        "skip 0"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "scoped x\n",
        "  | Just y <- x, y == 0 = 1\n",
        "  | otherwise = 42\n",
        "scoped (Just 5)"
      ])
      42;
    expectFail "True prefix before refutable pattern guard is not exhaustive"
      ImplicitPrelude
      "data Maybe a = Nothing | Just a\nf x | True, Just y <- x = y\nf (Just 1)"
      Inference "non-exhaustive patterns";
    mlfScriptInt
      "data Box a = Box a\nf x | Box y <- x = y\nf (Box 42)" 42;
    mlfScriptInt
      "newtype Wrap a = Wrap a\nf x | Wrap y <- x = y\nf (Wrap 42)" 42;
    expectFail "irrefutable single-constructor data pattern guard makes next equation unreachable"
      ImplicitPrelude
      "data Box a = Box a\nf x | Box y <- x = y\nf _ = 0\nf (Box 1)"
      Inference "unreachable pattern or function equation";
    expectFail "irrefutable newtype pattern guard makes next equation unreachable"
      ImplicitPrelude
      "newtype Wrap a = Wrap a\nf x | Wrap y <- x = y\nf _ = 0\nf (Wrap 1)"
      Inference "unreachable pattern or function equation";
    expectFail "pattern guard binder does not leak to subsequent guard branch"
      ImplicitPrelude
      "data Maybe a = Nothing | Just a\nf x | Just y <- x, False = y | otherwise = y\nf (Just 1)"
      ModuleResolution "";
    check "general constructor patterns parse in mlf-haskell-v1 pattern guards"
      (all (\s -> isRight (mlfParse s)) [
        "f x | True, y <- x = y",
        "f x | (Just y) <- x = y",
        "f x | Nothing <- x = 0",
        "f x | Pair a b <- x = a",
        "f x | Just (Just y) <- x = y",
        "f x | Just _ <- x = 1"]);
    check "pattern guards stay out of shared and retired legacy marker"
      (reject "f x | Just y <- x = y | otherwise = 0" &&
       isLeft (P.parseModule "Legacy.emlf" "-- mlf:syntax legacy-emlf-v1\nf x | Just y <- x = y | otherwise = 0") &&
       isRight (P.parseModule "Default.emlf" "f x | Just y <- x = y | otherwise = 0"));

    -- Shared syntax boundary remains intact
    check "shared syntax still rejects guarded equations and retired legacy marker fails"
      (reject "f x | x > 0 = 1 | otherwise = 2\nmain = f 1" &&
       isLeft (P.parseModule "Legacy.emlf" "-- mlf:syntax legacy-emlf-v1\nchoose x | x > 0 = x\nmain = choose 1\n"))
  };
  mlfWaveF4aPatternGuardChecks :: IO ();
  mlfWaveF4aPatternGuardChecks = let {
    compileWith mode mods text = C.compileModulesWithPrelude mode mods "Main.emlf" (mlfHeader ++ text);
    containsText needle haystack =
      let {
        nLen = stringLength needle;
        hLen = stringLength haystack;
        scan i =
          if i + nLen > hLen then False
          else if Lexer.textStartsAt haystack i needle then True
          else scan (i + 1)
      } in scan 0;
    showPhase p = case p of {
      Parsing -> "Parsing";
      ModuleResolution -> "ModuleResolution";
      Inference -> "Inference";
      Resolution -> "Resolution";
      _ -> "Other"
    };
    expectPhase label mode mods text wantPhase needle = do {
      result <- compileWith mode mods text;
      case result of {
        Left (CompileError p message) ->
          check (label ++ " (" ++ message ++ ")")
            (eqString (showPhase p) (showPhase wantPhase) &&
             (eqString needle "" || containsText needle message));
        Right _ -> check (label ++ " unexpectedly succeeded") False
      }
    };
    expectMissingInstance label text = do {
      result <- C.compileWithPrelude ImplicitPrelude "Main.emlf"
        (mlfHeader ++ "module Main where\nimport MLF.Primitive\n" ++ text);
      case result of {
        Left err ->
          let { message = C.prettyError err } in
          check (label ++ " / " ++ message)
            ((recursiveStartsWith "Resolution: Main.emlf:" message ||
              recursiveStartsWith "Verification: Resolution: " message) &&
             containsText "no instance or given constraint for " message);
        Right _ -> check ("missing instance accepted for " ++ label) False
      }
    };
    expectTermPanic label term needle = do {
      state <- recursiveRight (label ++ " runtime data") (Runtime.prepare False term);
      case Runtime.evaluate (fst state) (Runtime.REnv M.empty) (X.erase term) of {
        Left msg -> check (label ++ " (got: " ++ msg ++ ")") (eqString needle "" || containsText needle msg);
        Right _ -> check (label ++ " unexpectedly succeeded instead of panicking") False
      }
    };
    mlfPanic label text needle = do {
      result <- compileWith ImplicitPrelude M.empty text;
      case result of {
        Left err -> check (label ++ " failed to compile: " ++ C.prettyError err) False;
        Right compiled -> expectTermPanic label (C.compiledTerm compiled) needle
      }
    };
    mlfModInt mods text expected = do {
      result <- compileWith ImplicitPrelude mods text;
      case result of {
        Left err -> check ("module pattern guard failed: " ++ C.prettyError err) False;
        Right compiled -> do {
          state <- recursiveRight "module pattern guard runtime" (Runtime.prepare False (C.compiledTerm compiled));
          case Runtime.evaluate (fst state) (Runtime.REnv M.empty) (X.erase (C.compiledTerm compiled)) of {
            Right (Runtime.RInteger n) -> check ("module pattern guard value == " ++ showInt expected) (n == expected);
            Right _ -> check "module pattern guard did not evaluate to Int" False;
            Left msg -> check ("module pattern guard runtime failure: " ++ msg) False
          }
        }
      }
    };
    qualifiedHelper = M.fromList compareString [
      ("Helpers", ("Helpers.emlf", mlfHeader ++ concatStrings [
        "module Helpers (Opt(..), Rec(..)) where\n",
        "import MLF.Primitive\n",
        "data Opt a = None | Some a\n",
        "data Rec = Rec { rA :: Int, rB :: Int }\n"
      ]))
    ];
    classDecl = "class C a where { f :: a -> Int }\n";
    classMaybeDecl = "data Maybe a = Nothing | Just a\nclass C a where { g :: a -> Maybe Int }\n"
  } in do {
    -- 1. General patternP coverage: nullary, multi-ary, nested, unit, tuples,
    --    lists, cons (:), literals, @, ~, _, var, annotated, records, qualified.
    mlfScriptInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "data Pair a b = Pair a b\n",
        "run x\n",
        "  | Nothing <- x = 10\n",
        "  | (Just (Just y)) <- x = y\n",
        "  | Just _ <- x = 2\n",
        "  | otherwise = 0\n",
        "pairSum p | Pair a b <- p = a + b\n",
        "run Nothing + run (Just (Just 20)) + run (Just Nothing) + pairSum (Pair 4 6)"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "f t xs s b u\n",
        "  | (a, (c, d)) <- t, [p, q] <- xs, h : _ <- xs, \"ok\" <- s, True <- b, () <- u, (-1) <- (0 - 1) = a + c + d + p + q + h\n",
        "  | otherwise = 0\n",
        "f (10, (5, 7)) [8, 4] (\"ok\" :: String) True ()"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "pick x = case x of\n",
        "  v | [] <- v -> 40\n",
        "    | 0 : _ <- v -> 1\n",
        "    | (-1) : n : _ <- v -> n\n",
        "    | otherwise -> 0\n",
        "pick [] + pick [0, 9] + pick [-1, 1]"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "f x\n",
        "  | p@(a, b) <- x, (y :: Int) <- a + b = case p of { (u, _) -> u + y }\n",
        "f (12, 18)"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Rec = Rec { rA :: Int, rB :: Int }\n",
        "newtype NRec = NRec { unNRec :: Int }\n",
        "f r n\n",
        "  | Rec { rA = a } <- r, Rec {} <- r, NRec {} <- n = a + 2\n",
        "f (Rec { rA = 40, rB = 0 }) (panic \"lazy newtype record\")"
      ])
      42;
    mlfModInt qualifiedHelper
      (concatStrings [
        "module Main where\n",
        "import MLF.Primitive\n",
        "import qualified Helpers as H\n",
        "pick opt rec\n",
        "  | H.Some n <- opt, H.Rec { H.rA = a } <- rec = n + a\n",
        "  | H.None <- opt = 0\n",
        "  | otherwise = 0\n",
        "main = pick (H.Some 40) (H.Rec { H.rA = 2, H.rB = 9 })\n"
      ])
      42;

    -- Backtracking boundaries: Boolean expressions that resemble pattern prefixes
    -- must backtrack cleanly to expr when no <- follows.
    mlfScriptInt
      (concatStrings [
        "data Tag = A Int | B\n",
        "eqTag (A x) (A y) = x == y\n",
        "eqTag B B = True\n",
        "eqTag _ _ = False\n",
        "data Rec = Rec { rv :: Int }\n",
        "f n x\n",
        "  | eqTag (A n) (A 1), -1 == (0 - 1), -n == (0 - 1), (True :: Bool), rv (Rec { rv = 5 }) == 5 = x\n",
        "  | otherwise = 0\n",
        "f 1 42"
      ])
      42;

    -- 2. P0-1: Unused wildcard/var/as/lazy/annotated pattern guards must retain
    --    class dictionary obligations while staying lazy on bottoms, and must not
    --    duplicate instantiation for used overloaded bindings.
    expectMissingInstance "bare wildcard pattern guard missing C ()"
      (classDecl ++ "main | _ <- f () = 7\n");
    expectMissingInstance "lazy wildcard pattern guard missing C ()"
      (classDecl ++ "main | ~_ <- f () = 7\n");
    expectMissingInstance "unused variable pattern guard missing C ()"
      (classDecl ++ "main | x <- f () = 7\n");
    expectMissingInstance "unused as-wildcard pattern guard missing C ()"
      (classDecl ++ "main | x@_ <- f () = 7\n");
    expectMissingInstance "unused annotated pattern guard missing C ()"
      (classDecl ++ "main | (x :: Int) <- f () = 7\n");
    expectMissingInstance "unused lazy constructor pattern guard missing C ()"
      (classMaybeDecl ++ "main | ~(Just _) <- g () = 7\n");
    expectMissingInstance "shadowed unused outer variable pattern guard missing C ()"
      (classDecl ++ "main | x <- f (), x <- 7 = x\n");
    -- R2 P0: dead local let RHSs (alias, two-hop alias, lambda, recursive group,
    -- shadowed alias, and local pattern let) must not mask missing C () obligations.
    expectMissingInstance "dead local let alias in pattern guard missing C ()"
      (classDecl ++ "main | x <- f () = let { dead = x } in 7\n");
    expectMissingInstance "two-hop dead local let alias in pattern guard missing C ()"
      (classDecl ++ "main | x <- f () = let { a = x; b = a } in 7\n");
    expectMissingInstance "dead local lambda binding in pattern guard missing C ()"
      (classDecl ++ "main | x <- f () = let { dead z = x } in 7\n");
    expectMissingInstance "dead recursive local let group in pattern guard missing C ()"
      (classDecl ++ "main | x <- f () = let { a = b; b = x } in 7\n");
    expectMissingInstance "shadowed inner let binder does not satisfy outer guard witness"
      (classDecl ++ "main | x <- f () = let { x = 1; a = x } in a\n");
    expectMissingInstance "local pattern binding referencing guard binder still demands C ()"
      (classDecl ++ "main | x <- f () = let { (a, b) = (x, 1) } in 7\n");
    expectMissingInstance "dead wildcard case on guard binder still demands C ()"
      (classDecl ++ "main | x <- f () = case x of { _ -> 7 }\n");
    expectMissingInstance "nested dead local let referencing guard binder still demands C ()"
      (classDecl ++ "main | x <- f () = let { dead = let { inner = x } in inner } in 7\n");
    expectMissingInstance "chained dead local let across irrefutable pattern guards still demands C ()"
      (classDecl ++ "main | x <- f (), y <- x = let { dead = y } in 7\n");
    expectMissingInstance "unused newtype wildcard pattern guard still demands C ()"
      ("newtype Box a = Box a\nclass C a where { f :: a -> Box Int }\nmain | Box _ <- f () = 7\n");
    expectMissingInstance "unused lazy tuple wildcard pattern guard still demands C ()"
      ("class C a where { f :: a -> (Int, Int) }\nmain | ~(_, _) <- f () = 7\n");
    expectMissingInstance "live two-hop alias in pattern guard missing C ()"
      (classDecl ++ "main | x <- f () = let { a = x; b = a } in b\n");
    expectMissingInstance "live local lambda binding in pattern guard missing C ()"
      (classDecl ++ "main | x <- f () = let { live z = x } in live 0\n");
    expectPhase "standalone/indexed script dead local let alias rejects missing C ()"
      ImplicitPrelude M.empty
      (classDecl ++ "main | x <- f () = let { dead = x } in 7\nmain")
      Resolution "no instance or given constraint for ";
    mlfScriptInt
      (concatStrings [
        classDecl,
        "instance C () where { f u = 3 }\n",
        "main | x <- f () = let { a = x; b = a; dead z = x } in 42\n",
        "main"
      ])
      42;
    mlfScriptInt
      "main | x <- (panic \"dead let lazy\" :: Int) = let { a = x; b = a; dead z = x } in 42\nmain"
      42;
    mlfScriptInt
      (concatStrings [
        "f a b\n",
        "  | eqf <- (\\u v -> u == v)\n",
        "  = let { h = eqf } in if h a b then 42 else 0\n",
        "f 1 1"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "extract x\n",
        "  | Just (a, _) <- x, a > 10 = a\n",
        "  | Just (a, b) <- x = a + b\n",
        "  | otherwise = 0\n",
        "extract (Just (12, 0)) + extract (Just (10, 20)) + extract Nothing"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "use :: (forall a. a -> a) -> Int\n",
        "use g = if g True then g 42 else 0\n",
        "pickEq :: Bool -> (forall a. a -> a)\n",
        "pickEq flag | Just f <- Just (\\z -> z), flag = f\n",
        "pickEq _ = (\\z -> z)\n",
        "use (pickEq True) + use (pickEq False) - 42"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "f x | Just y <- x, y > 0 = y | otherwise = panic \"unselected fallback\"\n",
        "f (Just 42)"
      ])
      42;
    mlfPanic "failing condition panics before unselected fallback"
      "data Maybe a = Nothing | Just a\nf x | Just y <- x, panic \"cond-first\" = y | otherwise = panic \"fallback-second\"\nf (Just 1)"
      "cond-first";
    mlfScriptInt
      (concatStrings [
        concatStrings (map (\i -> "g \"s" ++ showInt i ++ "\" q | y <- q, y = " ++ showInt i ++ "\n") (range 1 25)),
        "g _ _ = 42\n",
        "g (\"none\" :: String) True"
      ])
      42;
    -- P2: same overloaded string hits first row whose guard fails, falling
    -- through to a Rank-2 polymorphic second row without evaluating panics.
    mlfScriptInt
      (concatStrings [
        "use :: (forall a. a -> a) -> Int\n",
        "use h = if h True then h 42 else 0\n",
        "pick :: String -> Bool -> (forall a. a -> a)\n",
        "pick \"hit\" flag | y <- flag, y = panic \"first-row-unselected\"\n",
        "pick \"hit\" _ = (\\z -> z)\n",
        "pick _ _ = panic \"later-row-unselected\"\n",
        "use (pick (\"hit\" :: String) False)"
      ])
      42;
    -- R3 P0-A: single-instantiation parity across variable, as, lazy-as, lazy
    -- destructuring, and newtype pattern guards with polymorphic C uses.
    let {
      polyClassMod body = concatStrings [
        "module Main where\n",
        "import MLF.Primitive\n",
        "newtype Wrap a = Wrap a\n",
        "newtype Box a = Box a\n",
        "data Single a = Single a\n",
        "class C a where { f :: a -> Int }\n",
        "instance C () where { f u = 40 }\n",
        "instance C Int where { f u = 2 }\n",
        body
      ];
      polyClassScript body = concatStrings [
        "newtype Wrap a = Wrap a\n",
        "newtype Box a = Box a\n",
        "data Single a = Single a\n",
        "class C a where { f :: a -> Int }\n",
        "instance C () where { f u = 40 }\n",
        "instance C Int where { f u = 2 }\n",
        body,
        "\nmain"
      ];
      expectResolutionExact label text needles = do {
        result <- C.compileWithPrelude ImplicitPrelude "Main.emlf"
          (mlfHeader ++ "module Main where\nimport MLF.Primitive\n" ++ text);
        case result of {
          Left err ->
            let { message = C.prettyError err } in
            check (label ++ " / " ++ message)
              ((recursiveStartsWith "Resolution: Main.emlf:" message ||
                recursiveStartsWith "Verification: Resolution: " message) &&
               all (\needle -> containsText needle message) needles);
          Right _ -> check ("expected Resolution error for " ++ label) False
        }
      };
      buildEnSigned n leaf =
        foldlStrict
          (\acc i -> "(let { u" ++ showInt i ++ " = (let { h" ++ showInt i ++ " :: Int; h" ++ showInt i ++ " = " ++ acc ++ " } in 0) } in u" ++ showInt i ++ ")")
          leaf
          (range 1 n);
      buildEnUnsigned n leaf =
        foldlStrict
          (\acc i -> "(let { u" ++ showInt i ++ " = " ++ acc ++ " } in u" ++ showInt i ++ ")")
          leaf
          (range 1 n)
    };
    mlfScriptInt (polyClassMod "main :: Int\nmain | k <- (\\z -> f z) = k () + k 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | k@_ <- (\\z -> f z) = k () + k 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~k <- (\\z -> f z) = k () + k 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(k@_) <- (\\z -> f z) = k () + k 1\n") 42;
    mlfScriptInt (polyClassScript "main :: Int\nmain | ~(k@_) <- (\\z -> f z) = k () + k 1") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(a@(b@_)) <- (\\z -> f z) = a () + a 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(a, b) <- ((\\z -> f z), 1) = a () + a 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | Box k <- Box (\\z -> f z) = k () + k 1\n") 42;
    mlfScriptInt (polyClassScript "main :: Int\nmain | Box k <- Box (\\z -> f z) = k () + k 1") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | Box (Wrap k) <- Box (Wrap (\\z -> f z)) = k () + k 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(Box k) <- Box (\\z -> f z) = k () + k 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(Box _) <- Box (\\z -> f z) = case p of { Box g -> g () + g 1 }\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(~(a, _)) <- ((\\z -> f z), 1) = (case p of { (g, _) -> g () }) + (case p of { (g, _) -> g 1 })\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | Box (~(k@_)) <- Box (\\z -> f z) = k () + k 1\n") 42;
    -- R4 P0-A: monomorphic scrutinee sharing inside lazy patterns (~(p@(Box k)),
    -- ~(p@(a,b)), ~(p@(Single k)), double newtype) and shared outer-@ hook pair.
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(p@(Box k)) <- Box (\\z -> f z) = k () + k 1\n") 42;
    mlfScriptInt (polyClassScript "main :: Int\nmain | ~(p@(Box k)) <- Box (\\z -> f z) = k () + k 1") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(p@(Box k)) <- Box (\\z -> f z) = case p of { Box g -> g () + g 1 }\n") 42;
    mlfScriptInt (polyClassScript "main :: Int\nmain | ~(p@(Box k)) <- Box (\\z -> f z) = case p of { Box g -> g () + g 1 }") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(p@(Box k)) <- Box (\\z -> f z) = (case p of { Box g -> g () }) + k 1\n") 42;
    mlfScriptInt (polyClassScript "main :: Int\nmain | ~(p@(Box k)) <- Box (\\z -> f z) = (case p of { Box g -> g () }) + k 1") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(p@(Box k)) <- Box (\\z -> f z) = let { h :: Box (() -> Int) -> Int; h (Box g) = g () } in let { _ = h p } in k 1 + 40\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(p@(Box k)) <- Box (\\z -> f z) = let { h :: Int; h = case p of { Box g -> g () } } in 42\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(p@(a, b)) <- ((\\z -> f z), 2) = a () + a 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(p@(a, b)) <- ((\\z -> f z), 2) = (case p of { (g, _) -> g () }) + (case p of { (g, _) -> g 1 })\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(p@(a, b)) <- ((\\z -> f z), 2) = (case p of { (g, _) -> g () }) + a 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(p@(Single k)) <- Single (\\z -> f z) = k () + k 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(p@(Single k)) <- Single (\\z -> f z) = (case p of { Single g -> g () }) + (case p of { Single g -> g 1 })\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(p@(Single k)) <- Single (\\z -> f z) = (case p of { Single g -> g () }) + k 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(p@(Box (q@(Wrap k)))) <- Box (Wrap (\\z -> f z)) = k () + k 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(p@(Box (q@(Wrap k)))) <- Box (Wrap (\\z -> f z)) = case q of { Wrap g -> g () + g 1 }\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(p@(Box (q@(Wrap k)))) <- Box (Wrap (\\z -> f z)) = (case p of { Box (Wrap g) -> g () }) + (case q of { Wrap g -> g 1 })\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | a@(~(b@(Box k))) <- Box (\\z -> f z) = (case a of { Box g -> g () }) + k 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain = case Box (\\z -> f z) of { ~(p@(Box k)) -> k () + k 1 }\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(~(\"ok\", _)) <- ((\"ok\" :: String), (\\z -> f z)) = case p of { (_, g) -> g () + 2 }\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(~(\"ok\", _)) <- ((\"ok\" :: String), (\\z -> f z)) = (case p of { (_, g) -> g () }) + (case p of { (_, g) -> g 1 })\n") 42;
    mlfScriptInt (polyClassScript "main :: Int\nmain | p@(~(\"ok\", _)) <- ((\"ok\" :: String), (\\z -> f z)) = (case p of { (_, g) -> g () }) + (case p of { (_, g) -> g 1 })") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(~(\"ok\", x)) <- ((\"ok\" :: String), (\\z -> f z)) = let { dead = x } in (case p of { (_, g) -> g () }) + (case p of { (_, g) -> g 1 })\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(Box (~(\"ok\", _))) <- Box ((\"ok\" :: String), (\\z -> f z)) = (case p of { Box (_, g) -> g () }) + (case p of { Box (_, g) -> g 1 })\n") 42;
    -- R5 P0: unified single-instantiation scrutinee sharing across strict @
    -- patterns (Single, tuple, Maybe with fallback, nested @, newtype-over-strict,
    -- @ with inner ::, ordinary case) plus anti-double-dictionary rejections.
    let {
      pickClassMod body = concatStrings [
        "module Main where\n",
        "import MLF.Primitive\n",
        "newtype Box a = Box a\n",
        "data Single a = Single a\n",
        "data Opt a = None | Some a\n",
        "class Pick a where { pick :: () -> a }\n",
        "instance Pick Bool where { pick u = True }\n",
        "instance Pick Int where { pick u = 40 }\n",
        body
      ];
      pickClassScript body = concatStrings [
        "newtype Box a = Box a\n",
        "data Single a = Single a\n",
        "data Opt a = None | Some a\n",
        "class Pick a where { pick :: () -> a }\n",
        "instance Pick Bool where { pick u = True }\n",
        "instance Pick Int where { pick u = 40 }\n",
        body,
        "\nmain"
      ];
      expectInferenceMod label text = do {
        result <- C.compileWithPrelude ImplicitPrelude "Main.emlf" (mlfHeader ++ text);
        case result of {
          Left (CompileError p message) ->
            check (label ++ " (" ++ showPhase p ++ ": " ++ message ++ ")")
              (eqString (showPhase p) (showPhase Inference));
          Right _ -> check ("expected Inference rejection for " ++ label) False
        }
      }
    };
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(Single _) <- Single (\\z -> f z) = case p of { Single g -> g () + 2 }\n") 42;
    mlfScriptInt (polyClassScript "main :: Int\nmain | p@(Single _) <- Single (\\z -> f z) = case p of { Single g -> g () + 2 }") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(Single k) <- Single (\\z -> f z) = k () + 2\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(Single k) <- Single (\\z -> f z) = (case p of { Single g -> g () }) + (k () - 38)\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain = case Single (\\z -> f z) of { p@(Single _) -> case p of { Single g -> g () + 2 } }\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(_, _) <- ((\\z -> f z), 2) = case p of { (g, n) -> g () + n }\n") 42;
    mlfScriptInt (polyClassScript "main :: Int\nmain | p@(a, b) <- ((\\z -> f z), 2) = (case p of { (g, n) -> g () + n }) + (a () - 40)") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(a, b) <- ((\\z -> f z), 2) = a () + b\n") 42;
    mlfScriptInt (polyClassMod "data Opt a = None | Some a\nmain :: Int\nmain | p@(Some _) <- Some (\\z -> f z) = case p of { Some g -> g () + 2; None -> 0 }\n     | otherwise = 0\n") 42;
    mlfScriptInt (polyClassScript "data Opt a = None | Some a\nmain :: Int\nmain | p@(Some k) <- Some (\\z -> f z) = (case p of { Some g -> g (); None -> 0 }) + (k () - 38)\n     | otherwise = 0") 42;
    mlfScriptInt (polyClassMod "data Opt a = None | Some a\nmain :: Int\nmain | p@(Some k) <- (None :: Opt (() -> Int)) = k () + 2\n     | otherwise = 42\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | a@(Single (b@(Single _))) <- Single (Single (\\z -> f z)) = case a of { Single (Single g) -> g () + 2 }\n") 42;
    mlfScriptInt (polyClassScript "main :: Int\nmain | a@(Single (b@(Single k))) <- Single (Single (\\z -> f z)) = (case b of { Single g -> g () }) + (k () - 38)") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(Box (Single _)) <- Box (Single (\\z -> f z)) = case p of { Box (Single g) -> g () + 2 }\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | Single (p@(Box _)) <- Single (Box (\\z -> f z)) = case p of { Box g -> g () + 2 }\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(\"ok\", _) <- ((\"ok\" :: String), (\\z -> f z)) = case p of { (_, g) -> g () + 2 }\n     | otherwise = 0\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(Box k) <- Box (\\z -> f z) = (case p of { Box g -> g () }) + k 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(Box (~(a, _))) <- Box ((\\z -> f z), 1) = (case p of { Box (g, _) -> g () }) + a 1\n") 42;
    expectInferenceMod "strict p@(Single True) rejects cross-dictionary Bool vs Int via p"
      (pickClassMod "main :: Int\nmain | p@(Single True) <- Single (pick ()) = case p of { Single n -> n + 2 }\n     | otherwise = 0\n");
    expectPhase "indexed strict p@(Single True) rejects cross-dictionary Bool vs Int via p"
      ImplicitPrelude M.empty
      (pickClassScript "main :: Int\nmain | p@(Single True) <- Single (pick ()) = case p of { Single n -> n + 2 }\n     | otherwise = 0")
      Inference "";
    expectInferenceMod "strict p@(Single k) rejects conflicting types across p and k"
      (polyClassMod "main :: Int\nmain | p@(Single k) <- Single (\\z -> f z) = (case p of { Single g -> g () }) + k 1\n");
    expectInferenceMod "strict p@(Box True) rejects cross-dictionary Bool vs Int via p"
      (pickClassMod "main :: Int\nmain | p@(Box True) <- Box (pick ()) = case p of { Box n -> n + 2 }\n     | otherwise = 0\n");
    expectInferenceMod "outer as p@(~(Single True)) rejects cross-dictionary Bool vs Int via p"
      (pickClassMod "main :: Int\nmain | p@(~(Single True)) <- Single (pick ()) = case p of { Single n -> n + 2 }\n");
    expectInferenceMod "outer as p@(Box (~(Single True))) rejects cross-dictionary Bool vs Int via p"
      (pickClassMod "main :: Int\nmain | p@(Box (~(Single True))) <- Box (Single (pick ())) = case p of { Box (Single n) -> n + 2 }\n");
    expectInferenceMod "strict p@(True, _) rejects cross-dictionary Bool vs Int via p"
      (pickClassMod "main :: Int\nmain | p@(True, _) <- (pick (), 2) = case p of { (n, m) -> n + m }\n     | otherwise = 0\n");
    expectInferenceMod "strict p@(Some True) rejects cross-dictionary Bool vs Int via p"
      (pickClassMod "main :: Int\nmain | p@(Some True) <- Some (pick ()) = case p of { Some n -> n + 2; None -> 0 }\n     | otherwise = 0\n");
    expectInferenceMod "nested strict a@(Single (b@(Single True))) rejects cross-dictionary Bool vs Int via a"
      (pickClassMod "main :: Int\nmain | a@(Single (b@(Single True))) <- Single (Single (pick ())) = case a of { Single (Single n) -> n + 2 }\n     | otherwise = 0\n");
    expectInferenceMod "as over annotated var p@(k :: Bool) constrains p to Bool"
      (pickClassMod "main :: Int\nmain | p@(k :: Bool) <- pick () = p + 2\n");
    expectInferenceMod "lazy as over annotated var ~(p@(k :: Bool)) constrains p to Bool"
      (pickClassMod "main :: Int\nmain | ~(p@(k :: Bool)) <- pick () = p + 2\n");
    expectInferenceMod "ordinary case p@(Single True) rejects cross-dictionary Bool vs Int via p"
      (pickClassMod "main :: Int\nmain = case Single (pick ()) of { p@(Single True) -> case p of { Single n -> n + 2 }; _ -> 0 }\n");
    expectMissingInstance "dead strict p@(Single _) still demands C ()"
      ("data Single a = Single a\n" ++ classDecl ++ "main | p@(Single _) <- Single (f ()) = 42\n");
    expectMissingInstance "dead strict p@(_, _) still demands C ()"
      (classDecl ++ "main | p@(_, _) <- (f (), 2) = 42\n");
    expectMissingInstance "dead strict p@(Some _) still demands C ()"
      ("data Opt a = None | Some a\n" ++ classDecl ++ "main | p@(Some _) <- Some (f ()) = 42\n     | otherwise = 0\n");
    expectMissingInstance "dead nested strict a@(Single (b@(Single _))) still demands C ()"
      ("data Single a = Single a\n" ++ classDecl ++ "main | a@(Single (b@(Single _))) <- Single (Single (f ())) = 42\n");
    expectMissingInstance "dead strict p@(Single _) with polymorphic source rejects unconstrained C bot"
      ("data Single a = Single a\n" ++ classDecl ++ "instance C () where { f u = 40 }\nmain :: Int\nmain | p@(Single _) <- Single (\\z -> f z) = 42\n");
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(Box _) <- Box (\\z -> f z) = case p of { Box g -> g () + 2 }\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(Box (Box _)) <- Box (Box (\\z -> f z)) = case p of { Box (Box g) -> g () + 2 }\n") 42;
    expectInferenceMod "as over newtype wrapping annotated var p@(Box (k :: Bool)) constrains p to Box Bool"
      (pickClassMod "main :: Int\nmain | p@(Box (k :: Bool)) <- Box (pick ()) = case p of { Box n -> n + 2 }\n");
    expectInferenceMod "nested strict as a@(Single (b@(Single _))) shares one monomorphic type across a and b"
      (polyClassMod "main :: Int\nmain | a@(Single (b@(Single _))) <- Single (Single (\\z -> f z)) = (case a of { Single (Single g) -> g () }) + (case b of { Single h -> h 1 })\n");
    mlfScriptInt (polyClassMod "main :: Int\nmain | Single (p@(Single _)) <- Single (Single (\\z -> f z)) = case p of { Single g -> g () + 2 }\n") 42;
    expectInferenceMod "inner strict as Single (p@(Single True)) rejects cross-dictionary Bool vs Int via p"
      (pickClassMod "main :: Int\nmain | Single (p@(Single True)) <- Single (Single (pick ())) = case p of { Single n -> n + 2 }\n     | otherwise = 0\n");
    expectInferenceMod "newtype wrapping lazy-as Box (p@(~(Single True))) rejects cross-dictionary Bool vs Int via p"
      (pickClassMod "main :: Int\nmain | Box (p@(~(Single True))) <- Box (Single (pick ())) = case p of { Single n -> n + 2 }\n");
    mlfScriptInt
      (concatStrings [
        "data Box a = Box a\n",
        "use :: Box (Box (forall a. a -> a)) -> Int\n",
        "use outer | Box (Box f) <- outer = if f True then f 42 else 0\n",
        "use (Box (Box (\\z -> z)))"
      ])
      42;
    -- R6 P0: strict whole-value as-patterns bind via single-default SCase so
    -- known impredicative scrutinee interfaces remain visible before ProjectCase
    -- while preserving single-instantiation dictionary sharing and bottom safety.
    mlfScriptInt
      (concatStrings [
        "module Main where\n",
        "import MLF.Primitive\n",
        "data Box a = Box a\n",
        "main :: Int\n",
        "main = if (case (Box (\\x -> x) :: Box (forall a. a -> a)) of { p@(Box f) -> let { n = f 1 } in f True }) then 42 else 0\n"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Box a = Box a\n",
        "if (case (Box (\\x -> x) :: Box (forall a. a -> a)) of { p@(Box f) -> let { n = f 1 } in f True }) then 42 else 0"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "module Main where\n",
        "import MLF.Primitive\n",
        "data Box a = Box a\n",
        "main :: Int\n",
        "main = if (case (Box (\\x -> x) :: Box (forall a. a -> a)) of { p@(Box f) -> case p of { Box _ -> let { n = f 1 } in f True } }) then 42 else 0\n"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Box a = Box a\n",
        "if (case (Box (\\x -> x) :: Box (forall a. a -> a)) of { p@(Box f) -> case p of { Box _ -> let { n = f 1 } in f True } }) then 42 else 0"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "module Main where\n",
        "import MLF.Primitive\n",
        "data Choice a = L a | R a\n",
        "main :: Int\n",
        "main = if (case (L (\\x -> x) :: Choice (forall a. a -> a)) of { L f -> let { n = f 1 } in f True; p@(R _) -> False }) then 42 else 0\n"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Choice a = L a | R a\n",
        "if (case (L (\\x -> x) :: Choice (forall a. a -> a)) of { L f -> let { n = f 1 } in f True; p@(R _) -> False }) then 42 else 0"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "module Main where\n",
        "import MLF.Primitive\n",
        "data Choice a = L a | R a\n",
        "main :: Int\n",
        "main = if (case (L (\\x -> x) :: Choice (forall a. a -> a)) of { p@(R _) -> False; L f -> let { n = f 1 } in f True }) then 42 else 0\n"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Choice a = L a | R a\n",
        "if (case (L (\\x -> x) :: Choice (forall a. a -> a)) of { L f -> let { loop x = loop x } in let { n = f 1 } in f True; p@(R g) -> let { n = g 2 } in g False }) then 42 else 0"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Choice a = L a | R a\n",
        "if (case (L (\\x -> x) :: Choice (forall a. a -> a)) of { p@(R g) -> let { loop x = loop x } in let { n = g 2 } in g False; L f -> let { n = f 1 } in f True }) then 42 else 0"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "module Main where\n",
        "import MLF.Primitive\n",
        "data Box a = Box a\n",
        "use :: Box (Box (forall a. a -> a)) -> Int\n",
        "use outer | p@(Box (Box f)) <- outer = if f True then f 42 else 0\n",
        "main :: Int\n",
        "main = use (Box (Box (\\z -> z)))\n"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Box a = Box a\n",
        "use :: Box (Box (forall a. a -> a)) -> Int\n",
        "use outer | p@(Box (Box f)) <- outer = if f True then f 42 else 0\n",
        "use (Box (Box (\\z -> z)))"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "module Main where\n",
        "import MLF.Primitive\n",
        "data Box a = Box a\n",
        "main :: Int\n",
        "main = if (case (Box (Box (\\x -> x)) :: Box (Box (forall a. a -> a))) of { p@(Box (Box f)) -> let { n = f 1 } in f True }) then 42 else 0\n"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "module Main where\n",
        "import MLF.Primitive\n",
        "data Choice a = L a | R a\n",
        "use :: Choice (forall a. a -> a) -> Int\n",
        "use c | p@(L f) <- c = if f True then f 42 else 0\n",
        "      | otherwise = 0\n",
        "main :: Int\n",
        "main = use (L (\\z -> z))\n"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Choice a = L a | R a\n",
        "use :: Choice (forall a. a -> a) -> Int\n",
        "use c | p@(L f) <- c = if f True then f 42 else 0\n",
        "      | otherwise = 0\n",
        "use (L (\\z -> z))"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Choice a = L a | R a\n",
        "if (case (L (\\x -> x) :: Choice (forall a. a -> a)) of { _ | False -> False; p@(L f) -> let { n = f 1 } in f True; R _ -> False }) then 42 else 0"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Opt a = None | Some a\n",
        "let { cond = True } in case (panic \"lazy-leading-case\" :: Opt Int) of { _ | cond -> 42; p@(Some _) -> 0; None -> 0 }"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "newtype NBox a = NBox a\n",
        "main | p@(NBox (k :: Bool)) <- (panic \"lazy-newtype-ann\" :: NBox Bool) = 42\n",
        "main"
      ])
      42;
    expectInferenceMod "deferred lazy-leading case still rejects cross-dictionary Bool vs Int in strict as fallback"
      (pickClassMod "main :: Int\nmain = case Single (pick ()) of { _ | False -> 0; p@(Single True) -> case p of { Single n -> n + 2 }; _ -> 0 }\n");
    expectInferenceMod "unannotated Box with strict as still keeps unknown field monomorphic"
      "module Main where\nimport MLF.Primitive\ndata Box a = Box a\nmain :: Bool\nmain = case Box (\\x -> x) of { p@(Box f) -> let { n = f 1 } in f True }\n";
    expectInferenceMod "later annotated argument through unannotated lambda with strict as cannot reopen projection"
      "module Main where\nimport MLF.Primitive\ndata Box a = Box a\nmain :: Bool\nmain = (\\box -> case box of { p@(Box f) -> let { n = f 1 } in f True }) (Box (\\x -> x) :: Box (forall a. a -> a))\n";
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(~((x :: Int), k)) <- (1, \\z -> f z) = k () + k 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | ~(p@((x :: Int), k)) <- (1, \\z -> f z) = k () + k 1\n") 42;
    mlfScriptInt (polyClassScript "main :: Int\nmain | p@(~((x :: Int), k)) <- (1, \\z -> f z) = k () + k 1") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | p@(Box (~((x :: Int), k))) <- Box (1, \\z -> f z) = k () + k 1\n") 42;
    expectInferenceMod "as over lazy tuple with annotated Bool field p@(~((x :: Bool), _)) constrains p"
      (pickClassMod "main :: Int\nmain | p@(~((x :: Bool), _)) <- (pick (), 1) = case p of { (n, _) -> n + 2 }\n");
    expectInferenceMod "as over newtype lazy tuple with annotated Bool field p@(Box (~((x :: Bool), _))) constrains p"
      (pickClassMod "main :: Int\nmain | p@(Box (~((x :: Bool), _))) <- Box (pick (), 1) = case p of { Box (n, _) -> n + 2 }\n");
    mlfScriptInt
      (concatStrings [
        "data Single a = Single a\n",
        "main | ",
        concatStrings (map (\i -> "a" ++ showInt i ++ "@") (range 1 60)),
        "(Single x) <- Single 42 = x\n",
        "main"
      ])
      42;
    -- R7 Clauses A/B/C/D: bindMonoScrutinee (WHNF-lazy 2-tuple wrapper),
    -- narrowed S2 (>=2 non-wild arms or patNeedsShare), N (Choice (forall ...)),
    -- --no-prelude, independent intermediate @-aliases over lazy inner patterns,
    -- dead-witness scoping for annotated newtype leaves, and deep interleaved spines.
    expectInferenceMod "Clause A: two named case arms reject cross-dictionary Pick Bool vs Pick Int"
      (pickClassMod "main :: Int\nmain = case pick () of { x | x -> 0; y -> y + 2 }\n");
    expectPhase "Clause A indexed: two named case arms reject cross-dictionary Pick Bool vs Pick Int"
      ImplicitPrelude M.empty
      (pickClassScript "main :: Int\nmain = case pick () of { x | x -> 0; y -> y + 2 }")
      Inference "";
    expectInferenceMod "R6 P0-A: named guard row plus strict as fallback rejects Pick Bool vs Pick Int"
      (pickClassMod "main :: Int\nmain = case pick () of { x | (if x then False else True) -> 0; p@40 -> p + 2; _ -> 0 }\n");
    expectPhase "R6 P0-A indexed: named guard row plus strict as fallback rejects Pick Bool vs Pick Int"
      ImplicitPrelude M.empty
      (pickClassScript "main :: Int\nmain = case pick () of { x | (if x then False else True) -> 0; p@40 -> p + 2; _ -> 0 }")
      Inference "";
    expectInferenceMod "R6 P0-A: named Single row plus strict as Single True rejects Pick Bool vs Pick Int"
      (pickClassMod "main :: Int\nmain = case Single (pick ()) of { x | Single n <- x, n > 40 -> 0; p@(Single True) -> 42; _ -> 0 }\n");
    expectPhase "R6 P0-A indexed: named Single row plus strict as Single True rejects Pick Bool vs Pick Int"
      ImplicitPrelude M.empty
      (pickClassScript "main :: Int\nmain = case Single (pick ()) of { x | Single n <- x, n > 40 -> 0; p@(Single True) -> 42; _ -> 0 }")
      Inference "";
    mlfScriptInt
      (concatStrings [
        "module Main where\n",
        "import MLF.Primitive\n",
        "main :: Int\n",
        "main = case ((\\x -> x) :: forall a. a -> a) of { _ | False -> 0; g -> if g True then g 42 else 0 }\n"
      ])
      42;
    mlfScriptInt
      "case ((\\x -> x) :: forall a. a -> a) of { _ | False -> 0; g -> if g True then g 42 else 0 }"
      42;
    expectInferenceMod "Clause A: two named arms on bare top-level forall instantiate shared scrutinee"
      "module Main where\nimport MLF.Primitive\nmain :: Int\nmain = case ((\\x -> x) :: forall a. a -> a) of { f | False -> 0; g -> if g True then g 42 else 0 }\n";
    expectPhase "Clause A indexed: two named arms on bare top-level forall instantiate shared scrutinee"
      ImplicitPrelude M.empty
      "case ((\\x -> x) :: forall a. a -> a) of { f | False -> 0; g -> if g True then g 42 else 0 }"
      Inference "";
    mlfScriptInt (polyClassMod "main :: Int\nmain = case Box (\\z -> f z) of { _ | False -> 0; Box k -> k () + k 1 }\n") 42;
    mlfScriptInt (polyClassScript "main :: Int\nmain = case Box (\\z -> f z) of { _ | False -> 0; Box k -> k () + k 1 }") 42;
    mlfScriptInt "let { cond = True } in case (panic \"lazy-two-named\" :: Int) of { x | cond -> 42; y -> y + 1 }" 42;
    mlfScriptInt
      (concatStrings [
        "module Main where\n",
        "import MLF.Primitive\n",
        "newtype N a = N a\n",
        "data Choice a = L a | R a\n",
        "main :: Int\n",
        "main = if (case (N (L (\\z -> z)) :: N (Choice (forall a. a -> a))) of { N _ | False -> False; N (L g) -> let { n = g 1 } in g True; p@(N (R _)) -> False }) then 42 else 0\n"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "newtype N a = N a\n",
        "data Choice a = L a | R a\n",
        "if (case (N (L (\\z -> z)) :: N (Choice (forall a. a -> a))) of { _ | False -> False; N _ | False -> False; N (L g) -> let { n = g 1 } in g True; p@(N (R _)) -> False }) then 42 else 0"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "module Main where\n",
        "import MLF.Primitive\n",
        "newtype N a = N a\n",
        "main :: Int\n",
        "main = case (N (\\z -> z) :: N (forall a. a -> a)) of { N _ | False -> 0; p@(N g) -> if g True then g 42 else 0 }\n"
      ])
      42;
    do {
      noPreludeRes <- C.compileWithPrelude NoImplicitPrelude "Main.emlf"
        (concatStrings [
          mlfHeader,
          "module Main where\n",
          "import MLF.Primitive\n",
          "data Choice a = L a | R a\n",
          "use :: Choice (forall a. a -> a) -> Int\n",
          "use c = case c of { _ | False -> 0; p@(L g) -> if g True then g 42 else 0; R _ -> 0 }\n",
          "main :: Int\n",
          "main = use (L (\\x -> x))\n"
        ]);
      case noPreludeRes of {
        Left err -> check ("Clause B NoPrelude bindMonoScrutinee failed: " ++ C.prettyError err) False;
        Right compiled -> do {
          state <- recursiveRight "Clause B NoPrelude runtime prep" (Runtime.prepare False (C.compiledTerm compiled));
          check "Clause B NoPrelude bindMonoScrutinee evaluates to 42"
            (case Runtime.evaluate (fst state) (Runtime.REnv M.empty) (X.erase (C.compiledTerm compiled)) of {
              Right (Runtime.RInteger 42) -> True;
              _ -> False
            })
        }
      }
    };
    -- Clause C: intermediate @-aliases independent of lazyInner failure + N (pick ()) + dead-witness scoping.
    mlfScriptInt
      (concatStrings [
        "module Main where\n",
        "import MLF.Primitive\n",
        "newtype N a = N a\n",
        "data Maybe a = Nothing | Just a\n",
        "main :: Int\n",
        "main | p@(N (q@(N (~(Just x))))) <- N (N (Nothing :: Maybe Int)) = case q of { N Nothing -> 42; _ -> 0 }\n"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "newtype N a = N a\n",
        "data Maybe a = Nothing | Just a\n",
        "main | p@(N (q@(N (~(Just x))))) <- N (N (Nothing :: Maybe Int)) = case q of { N Nothing -> 42; _ -> 0 }\n",
        "main"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "newtype N a = N a\n",
        "data Maybe a = Nothing | Just a\n",
        "main | p@(N (q@(N (~(Just x))))) <- N (N (Nothing :: Maybe Int)) = case p of { N (N Nothing) -> 42; _ -> 0 }\n",
        "main"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "newtype N a = N a\n",
        "data Maybe a = Nothing | Just a\n",
        "main | p@(N (q@(N (~(Just x))))) <- N (N (Just 42)) = x\n",
        "main"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "newtype N a = N a\n",
        "data Maybe a = Nothing | Just a\n",
        "main | p@(N (q@(N (~(Just x))))) <- (panic \"boom\" :: N (N (Maybe Int))) = 42\n",
        "main"
      ])
      42;
    mlfPanic "Clause C: demanding x in p@(N (q@(N (~(Just x))))) on Nothing panics"
      "newtype N a = N a\ndata Maybe a = Nothing | Just a\nmain | p@(N (q@(N (~(Just x))))) <- N (N (Nothing :: Maybe Int)) = x\nmain"
      "Irrefutable pattern failed";
    mlfPanic "Clause C: guard panic runs before source panic in lazy newtype spine"
      "newtype N a = N a\ndata Maybe a = Nothing | Just a\nmain | p@(N (q@(N (~(Just x))))) <- (panic \"src-boom\" :: N (N (Maybe Int))), panic \"guard-boom\" = 1\n     | otherwise = 0\nmain"
      "guard-boom";
    mlfPanic "Clause C: N (Single _) forces outer Single"
      "newtype N a = N a\ndata Single a = Single a\nmain | N (Single _) <- N (panic \"single-boom\" :: Single Int) = 42\nmain"
      "single-boom";
    expectInferenceMod "Clause C: N (pick ()) cross-row rejects Pick Bool vs Pick Int"
      (pickClassMod "main :: Int\nmain = case Box (pick ()) of { Box x | x -> 0; Box y -> y + 2 }\n");
    expectResolutionExact "Clause C: mid alias over nested newtype lazy string hook still rejects Eq StrNoEq"
      "newtype N a = N a\ndata StrNoEq = StrNoEq\ninstance IsString StrNoEq where { fromString _ = StrNoEq }\nmain | p@(N (q@(N (~(\"ok\", _))))) <- N (N (StrNoEq, 42)) = case q of { N (_, n) -> n }\n"
      ["no instance or given constraint for ", "Eq", "StrNoEq"];
    mlfScriptInt (pickClassMod "main :: Int\nmain | Box (k :: Bool) <- Box (pick ()) = 42\n") 42;
    mlfScriptInt (pickClassScript "main :: Int\nmain | Box (k :: Bool) <- Box (pick ()) = 42") 42;
    mlfScriptInt (pickClassMod "main :: Int\nmain | Box (Box (k :: Bool)) <- Box (Box (pick ())) = 42\n") 42;
    mlfScriptInt (pickClassMod "main :: Int\nmain | Box (~(k :: Bool)) <- Box (pick ()) = 42\n") 42;
    mlfScriptInt (pickClassMod "main :: Int\nmain | ~(Box (k :: Bool)) <- Box (pick ()) = 42\n") 42;
    mlfScriptInt (pickClassMod "data Maybe a = Nothing | Just a\nmain :: Int\nmain | Box (~(Just (k :: Bool))) <- Box (Just (pick ())) = 42\n") 42;
    mlfScriptInt (pickClassMod "main :: Int\nmain | p@(Box (k :: Bool)) <- Box (pick ()) = 42\n") 42;
    mlfScriptInt (pickClassMod "main :: Int\nmain = case Box (Box (pick ())) of { Box (Box (k :: Bool)) -> 42 }\n") 42;
    mlfScriptInt "newtype Box a = Box a\nmain | Box (k :: Bool) <- (panic \"boom\" :: Box Bool) = 42\nmain" 42;
    expectResolutionExact "Clause C: dead N (k :: Bool) missing Pick Bool reports Pick Bool (not Pick bot)"
      "newtype N a = N a\nclass Pick a where { pick :: () -> a }\ninstance Pick Int where { pick _ = 1 }\nmain :: Int\nmain | N (k :: Bool) <- N (pick ()) = 42\n"
      ["no instance or given constraint for Main.Pick Bool"];
    expectResolutionExact "Clause C: dead N (N (k :: Bool)) missing Pick Bool reports Pick Bool"
      "newtype N a = N a\nclass Pick a where { pick :: () -> a }\ninstance Pick Int where { pick _ = 1 }\nmain :: Int\nmain | N (N (k :: Bool)) <- N (N (pick ())) = 42\n"
      ["no instance or given constraint for Main.Pick Bool"];
    expectResolutionExact "Clause C: dead N (~(k :: Bool)) missing Pick Bool reports Pick Bool"
      "newtype N a = N a\nclass Pick a where { pick :: () -> a }\ninstance Pick Int where { pick _ = 1 }\nmain :: Int\nmain | N (~(k :: Bool)) <- N (pick ()) = 42\n"
      ["no instance or given constraint for Main.Pick Bool"];
    expectResolutionExact "Clause C: dead N (~(Just (k :: Bool))) missing Pick Bool reports Pick Bool"
      "newtype N a = N a\ndata Maybe a = Nothing | Just a\nclass Pick a where { pick :: () -> a }\ninstance Pick Int where { pick _ = 1 }\nmain :: Int\nmain | N (~(Just (k :: Bool))) <- N (Just (pick ())) = 42\n"
      ["no instance or given constraint for Main.Pick Bool"];
    -- R8 P0: multi-row peelCommonNewtypePrefix witnesses annotated terminal
    -- binder inside its own arm scope (keeping fallback outside and preserving
    -- narrowed S2 + single lazy witness across False/runtime guards, double Box,
    -- Box (~(k :: Bool)), indexed scripts, and panic laziness).
    mlfScriptInt (pickClassMod "main :: Int\nmain = case Box (pick ()) of { Box (k :: Bool) | False -> 0; _ -> 42 }\n") 42;
    mlfScriptInt (pickClassScript "main :: Int\nmain = case Box (pick ()) of { Box (k :: Bool) | False -> 0; _ -> 42 }") 42;
    mlfScriptInt (pickClassMod "main :: Int\nmain = let { cond = False } in case Box (pick ()) of { Box (k :: Bool) | cond -> 0; _ -> 42 }\n") 42;
    mlfScriptInt (pickClassScript "main :: Int\nmain = let { cond = False } in case Box (pick ()) of { Box (k :: Bool) | cond -> 0; _ -> 42 }") 42;
    mlfScriptInt (pickClassMod "main :: Int\nmain = let { cond = True } in case Box (pick ()) of { Box (k :: Bool) | cond -> 42; _ -> 0 }\n") 42;
    mlfScriptInt (pickClassMod "main :: Int\nmain = let { cond = False } in case Box (Box (pick ())) of { Box (Box (k :: Bool)) | cond -> 0; _ -> 42 }\n") 42;
    mlfScriptInt (pickClassScript "main :: Int\nmain = let { cond = False } in case Box (Box (pick ())) of { Box (Box (k :: Bool)) | cond -> 0; _ -> 42 }") 42;
    mlfScriptInt (pickClassMod "main :: Int\nmain = let { cond = False } in case Box (pick ()) of { Box (~(k :: Bool)) | cond -> 0; _ -> 42 }\n") 42;
    mlfScriptInt (pickClassScript "main :: Int\nmain = let { cond = False } in case Box (pick ()) of { Box (~(k :: Bool)) | cond -> 0; _ -> 42 }") 42;
    mlfScriptInt (pickClassMod "main :: Int\nmain = case Box (pick ()) of { Box (k :: Bool) | False -> let { dead = k } in 0; _ -> 42 }\n") 42;
    mlfScriptInt "newtype Box a = Box a\nlet { cond = False } in case (panic \"boom\" :: Box Bool) of { Box (k :: Bool) | cond -> 0; _ -> 42 }" 42;
    mlfScriptInt "newtype Box a = Box a\nlet { cond = False } in case (panic \"boom\" :: Box (Box Bool)) of { Box (Box (k :: Bool)) | cond -> 0; _ -> 42 }" 42;
    mlfScriptInt "newtype Box a = Box a\nlet { cond = False } in case (panic \"boom\" :: Box Bool) of { Box (~(k :: Bool)) | cond -> 0; _ -> 42 }" 42;
    expectResolutionExact "R8 P0: multi-row Box (k :: Bool) | False missing Pick Bool reports Pick Bool"
      "newtype Box a = Box a\nclass Pick a where { pick :: () -> a }\ninstance Pick Int where { pick _ = 1 }\nmain :: Int\nmain = case Box (pick ()) of { Box (k :: Bool) | False -> 0; _ -> 42 }\n"
      ["no instance or given constraint for Main.Pick Bool"];
    expectPhase "R8 P0 indexed: multi-row Box (k :: Bool) | False missing Pick Bool reports Pick Bool"
      ImplicitPrelude M.empty
      "newtype Box a = Box a\nclass Pick a where { pick :: () -> a }\ninstance Pick Int where { pick _ = 1 }\nmain :: Int\nmain = case Box (pick ()) of { Box (k :: Bool) | False -> 0; _ -> 42 }\nmain"
      Resolution "Pick Bool";
    expectResolutionExact "R8 P0: multi-row Box (k :: Bool) | cond missing Pick Bool reports Pick Bool"
      "newtype Box a = Box a\nclass Pick a where { pick :: () -> a }\ninstance Pick Int where { pick _ = 1 }\nmain :: Int\nmain = let { cond = False } in case Box (pick ()) of { Box (k :: Bool) | cond -> 0; _ -> 42 }\n"
      ["no instance or given constraint for Main.Pick Bool"];
    expectResolutionExact "R8 P0: multi-row double Box (Box (k :: Bool)) | cond missing Pick Bool reports Pick Bool"
      "newtype Box a = Box a\nclass Pick a where { pick :: () -> a }\ninstance Pick Int where { pick _ = 1 }\nmain :: Int\nmain = let { cond = False } in case Box (Box (pick ())) of { Box (Box (k :: Bool)) | cond -> 0; _ -> 42 }\n"
      ["no instance or given constraint for Main.Pick Bool"];
    expectResolutionExact "R8 P0: multi-row Box (~(k :: Bool)) | cond missing Pick Bool reports Pick Bool"
      "newtype Box a = Box a\nclass Pick a where { pick :: () -> a }\ninstance Pick Int where { pick _ = 1 }\nmain :: Int\nmain = let { cond = False } in case Box (pick ()) of { Box (~(k :: Bool)) | cond -> 0; _ -> 42 }\n"
      ["no instance or given constraint for Main.Pick Bool"];
    expectResolutionExact "R8 P0: multi-row Box (k :: Bool) | False dead local let missing Pick Bool reports Pick Bool"
      "newtype Box a = Box a\nclass Pick a where { pick :: () -> a }\ninstance Pick Int where { pick _ = 1 }\nmain :: Int\nmain = case Box (pick ()) of { Box (k :: Bool) | False -> let { dead = k } in 0; _ -> 42 }\n"
      ["no instance or given constraint for Main.Pick Bool"];
    -- R8 pure-Bool case fast path preserves XLet lowering for unguarded True/False
    -- while still rejecting Bool + named fallback dictionary splitting.
    mlfScriptInt (pickClassMod "main :: Int\nmain = case pick () of { True -> 42; False -> 0 }\n") 42;
    expectInferenceMod "R8: Bool pattern plus named fallback rejects Pick Bool vs Pick Int"
      (pickClassMod "main :: Int\nmain = case pick () of { True -> 0; y -> y + 2 }\n");
    expectInferenceMod "R8: guarded Bool pattern plus False rejects Pick Bool vs Pick Int"
      (pickClassMod "main :: Int\nmain = case pick () of { True | False -> 0; y -> y + 2 }\n");
    -- Clause D: deep interleaved @/N and N (~^40 k) chains.
    mlfScriptInt
      (concatStrings [
        "newtype N a = N a\n",
        "main | ",
        concatStrings (map (\i -> "a" ++ showInt i ++ "@(N (") (range 1 60)),
        "x",
        concatStrings (map (\_ -> "))") (range 1 60)),
        " <- ",
        concatStrings (map (\_ -> "N (") (range 1 60)),
        "42",
        concatStrings (map (\_ -> ")") (range 1 60)),
        " = case a30 of { N _ -> x }\n",
        "main"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "newtype N a = N a\n",
        "main | N (",
        concatStrings (map (\_ -> "~(") (range 1 40)),
        "k",
        concatStrings (map (\_ -> ")") (range 1 40)),
        ") <- N 42 = k\n",
        "main"
      ])
      42;
    mlfScriptInt "main | p@(~(\"ok\", _)) <- ((panic \"lazy-hook\" :: String), 42) = case p of { (_, n) -> n }\nmain" 42;
    mlfScriptInt "main | p@(~(\"ok\", _)) <- ((\"no\" :: String), 42) = case p of { (_, n) -> n }\nmain" 42;
    mlfScriptInt "newtype Box a = Box a\nmain | ~(p@(Box k)) <- Box (panic \"lazy-box-as\" :: Int) = case p of { Box _ -> 42 }\nmain" 42;
    mlfScriptInt "main | ~(k@_) <- (panic \"lazy-tilde-as\" :: Int) = 42\nmain" 42;
    expectMissingInstance "unused ~(k@_) pattern guard still demands C ()"
      (classDecl ++ "main | ~(k@_) <- f () = 7\n");
    expectMissingInstance "unused ~(a@(b@_)) pattern guard still demands C ()"
      (classDecl ++ "main | ~(a@(b@_)) <- f () = 7\n");
    expectMissingInstance "all-dead ~(p@(Box k)) still demands C ()"
      ("newtype Box a = Box a\n" ++ classDecl ++ "main | ~(p@(Box k)) <- Box (f ()) = 42\n");
    expectMissingInstance "all-dead ~(p@(a, b)) still demands C ()"
      (classDecl ++ "main | ~(p@(a, b)) <- (f (), 2) = 42\n");
    expectMissingInstance "all-dead ~(p@(Single k)) still demands C ()"
      ("data Single a = Single a\n" ++ classDecl ++ "main | ~(p@(Single k)) <- Single (f ()) = 42\n");
    expectMissingInstance "all-dead ~(p@(Box (q@(Wrap k)))) still demands C ()"
      ("newtype Box a = Box a\nnewtype Wrap a = Wrap a\n" ++ classDecl ++ "main | ~(p@(Box (q@(Wrap k)))) <- Box (Wrap (f ())) = 42\n");
    expectMissingInstance "dead local let on ~(a, b) projection still demands C ()"
      (classDecl ++ "main | ~(a, b) <- (f (), 1) = let { dead = a } in 7\n");
    expectMissingInstance "dead local let on Box k payload still demands C ()"
      ("newtype Box a = Box a\n" ++ classDecl ++ "main | Box k <- Box (f ()) = let { dead = k } in 7\n");
    expectMissingInstance "unused nested newtype Box (Wrap _) still demands C ()"
      ("newtype Wrap a = Wrap a\nnewtype Box a = Box (Wrap a)\nclass C a where { f :: a -> Box Int }\nmain | Box (Wrap _) <- f () = 7\n");
    expectMissingInstance "dead local let on outer as of newtype still demands C ()"
      ("newtype Box a = Box a\n" ++ classDecl ++ "main | p@(Box _) <- Box (f ()) = let { dead = p } in 7\n");
    expectResolutionExact "live outer as over lazy string hook with IsString-only type rejects Eq StrNoEq"
      "data StrNoEq = StrNoEq\ninstance IsString StrNoEq where { fromString _ = StrNoEq }\nmain | p@(~(\"ok\", _)) <- (StrNoEq, 42) = case p of { (_, n) -> n }\n"
      ["no instance or given constraint for ", "Eq", "StrNoEq"];
    expectResolutionExact "dead outer as over lazy string hook with IsString-only type rejects Eq StrNoEq"
      "data StrNoEq = StrNoEq\ninstance IsString StrNoEq where { fromString _ = StrNoEq }\nmain | p@(~(\"ok\", _)) <- (StrNoEq, 42) = 42\n"
      ["no instance or given constraint for ", "Eq", "StrNoEq"];
    expectResolutionExact "live outer as over Box lazy string hook with IsString-only type rejects Eq StrNoEq"
      "newtype Box a = Box a\ndata StrNoEq = StrNoEq\ninstance IsString StrNoEq where { fromString _ = StrNoEq }\nmain | p@(Box (~(\"ok\", _))) <- Box (StrNoEq, 42) = case p of { Box (_, n) -> n }\n"
      ["no instance or given constraint for ", "Eq", "StrNoEq"];
    -- R3/R4 P0-B: signed local let/recursive bindings and qualified SAnn are
    -- self-closing demand roots, while unsigned dead local lets and true dead
    -- mutual SCCs stay dormant; signed shadowing does not satisfy outer guards.
    mlfScriptInt (polyClassMod "main :: Int\nmain | k <- (\\z -> f z) = let { h :: () -> Int; h = k } in 42\n") 42;
    mlfScriptInt (polyClassScript "main :: Int\nmain | k <- (\\z -> f z) = let { h :: () -> Int; h = k } in 42") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | k <- (\\z -> f z) = let { h :: () -> Int; h = k } in h () + 2\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | k <- (\\z -> f z) = let { h1 :: () -> Int; h1 = k; h2 :: Int -> Int; h2 = k } in 42\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | k <- (\\z -> f z) = let { h :: forall a. C a => a -> Int; h = k } in 42\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | k <- (\\z -> f z) = let { t = k; h1 :: () -> Int; h1 = t; h2 :: Int -> Int; h2 = t } in 42\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | k <- (\\z -> f z) = let { h :: Bool -> Int; h b = if b then k () else h True } in 42\n") 42;
    mlfScriptInt (polyClassScript "main :: Int\nmain | k <- (\\z -> f z) = let { h :: Bool -> Int; h b = if b then k () else h True } in 42") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | k <- (\\z -> f z) = let { dead = let { h1 :: () -> Int; h1 = k; h2 :: Int -> Int; h2 = k } in 1 } in 42\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | k <- (\\z -> f z) = let { dead = let { t = k; h1 :: () -> Int; h1 = t; h2 :: Int -> Int; h2 = t } in 1 } in 42\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | k <- (\\z -> f z) = let { dead = (k :: forall a. C a => a -> Int) } in 42\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | k <- (\\z -> f z) = let { dead = (k :: forall a. C a => a -> Int) () } in 42\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | k <- (\\z -> f z) = (k :: forall a. C a => a -> Int) () + (k :: forall a. C a => a -> Int) 1\n") 42;
    mlfScriptInt (polyClassMod "main :: Int\nmain | Box k <- Box (\\z -> f z) = let { h1 :: () -> Int; h1 = k; h2 :: Int -> Int; h2 = k } in 42\n") 42;
    expectMissingInstance "signed local let shadowing outer missing guard variable still demands outer C ()"
      (classDecl ++ "main | k <- f () = let { k :: Int; k = 1 } in k\n");
    expectMissingInstance "signed local let missing C () still fails in Resolution"
      (classDecl ++ "main | k <- (\\z -> f z) = let { h :: () -> Int; h = k } in 42\n");
    expectMissingInstance "unrelated inner signature inside dead unsigned let still demands guard C ()"
      (classDecl ++ "main | x <- f () = let { dead = let { h :: Int; h = 1 } in x } in 42\n");
    -- R4 P1: single-pass demand graph stays linear on deeply nested signed/unsigned
    -- lets (depth 25 would exceed 2^25 visits under dual-mode re-scanning).
    mlfScriptInt
      ("module Main where\nimport MLF.Primitive\nmain :: Int\nmain | k <- (1 :: Int) = addInt 0 " ++ buildEnSigned 25 "42" ++ "\n")
      0;
    mlfScriptInt
      ("module Main where\nimport MLF.Primitive\nmain :: Int\nmain | k <- (1 :: Int) = addInt 0 " ++ buildEnUnsigned 25 "42" ++ "\n")
      42;
    mlfScriptInt
      ("module Main where\nimport MLF.Primitive\nmain :: Int\nmain | k <- (1 :: Int) = let { dead = " ++ buildEnSigned 25 "42" ++ " } in addInt 42 0\n")
      42;
    expectResolutionExact "deeply nested E_25 reaching guard var at end leaf still rejects missing C ()"
      (classDecl ++ "main | k <- f () = addInt 0 " ++ buildEnSigned 25 "k" ++ "\n")
      ["no instance or given constraint for Main.C ()"];
    -- R4 P2: multi-error compile first-error contrast locking stage, location, and order.
    expectResolutionExact "multi-error guard branches report first branch error at line 7 col 12"
      (concatStrings [
        "class C a where { fc :: a -> Int }\n",
        "class D a where { fd :: a -> Int }\n",
        "answer :: Bool -> Int\n",
        "answer b | b, _ <- fc () = 1\n",
        "         | _ <- fd (1 :: Int) = 2\n",
        "main = answer True\n"
      ])
      ["Main.emlf:7:12:", "no instance or given constraint for Main.C ()"];
    expectResolutionExact "swapped multi-error guard branches report swapped first branch error at line 7 col 12"
      (concatStrings [
        "class C a where { fc :: a -> Int }\n",
        "class D a where { fd :: a -> Int }\n",
        "answer :: Bool -> Int\n",
        "answer b | b, _ <- fd (1 :: Int) = 1\n",
        "         | _ <- fc () = 2\n",
        "main = answer True\n"
      ])
      ["Main.emlf:7:12:", "no instance or given constraint for Main.D Int"];
    -- P2: true mutual-recursive SCCs (dead vs live, missing instance vs lazy positive)
    expectMissingInstance "dead true mutual-recursive SCC still demands guard C ()"
      (classDecl ++ "main | x <- f () = let { a z = if z then x else b True; b z = a z } in 7\n");
    expectMissingInstance "live true mutual-recursive SCC demands guard C ()"
      (classDecl ++ "main | x <- f () = let { a z = if z then x else b True; b z = a z } in a True\n");
    mlfScriptInt
      (concatStrings [
        classDecl,
        "instance C () where { f u = 42 }\n",
        "main | x <- f () = let { a z = if z then x else b True; b z = a z } in a True\n",
        "main"
      ])
      42;
    mlfScriptInt
      "main | x <- (panic \"lazy-scc\" :: Int) = let { a z = if z then x else b True; b z = a z } in 42\nmain"
      42;
    mlfScriptInt
      (classDecl ++ "instance C () where { f u = 3 }\nmain | _ <- f (), ~_ <- f (), x <- f (), y@_ <- f (), (z :: Int) <- f () = 42\nmain")
      42;
    mlfScriptInt
      (concatStrings [
        "main\n",
        "  | _ <- (panic \"unused wild\" :: Int)\n",
        "  , ~_ <- (panic \"unused lazy wild\" :: Int)\n",
        "  , x <- (panic \"unused var\" :: Int)\n",
        "  , y@_ <- (panic \"unused as\" :: Int)\n",
        "  , (z :: Int) <- (panic \"unused ann\" :: Int)\n",
        "  = 42\n",
        "main"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "f a b\n",
        "  | eqf <- (\\u v -> u == v)\n",
        "  , eqf a b\n",
        "  = 42\n",
        "  | otherwise = 0\n",
        "f 1 1"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "main\n",
        "  | id' <- (\\z -> z)\n",
        "  , id' True\n",
        "  = id' 42\n",
        "  | otherwise = 0\n",
        "main"
      ])
      42;
    mlfTypeError "main | (x :: Bool) <- (1 :: Int) = 7\nmain";

    -- 3. P0-2: Coverage vs strictness separation (newtype/~pat laziness vs
    --    single-ctor data/tuple/unit strictness, order, and [String] ground dispatch).
    mlfScriptInt "newtype Box a = Box a\nf x | Box _ <- x = 42\nf (panic \"b\")" 42;
    mlfScriptInt "newtype Box a = Box a\nf x | Box y <- x, False = y | otherwise = 42\nf (panic \"b\")" 42;
    mlfScriptInt "newtype Wrap a = Wrap a\nnewtype Box a = Box (Wrap a)\nf x | Box (Wrap _) <- x = 42\nf (panic \"b\")" 42;
    mlfScriptInt "data Single a = Single a\nnewtype Box a = Box a\nf x | Single (Box _) <- x = 42\nf (Single (panic \"b\"))" 42;
    mlfScriptInt "data Maybe a = Nothing | Just a\nf x | ~(Just y) <- x = 42\nf Nothing" 42;
    mlfPanic "demanding failed ~pat in guard panics with Irrefutable pattern failed"
      "data Maybe a = Nothing | Just a\nf x | ~(Just y) <- x = y\nf Nothing"
      "Irrefutable pattern failed";
    expectPhase "lazy refutable pattern guard is irrefutable so next branch is unreachable"
      ImplicitPrelude M.empty
      "data Maybe a = Nothing | Just a\nf x | ~(Just y) <- x = y | otherwise = 42\nf Nothing"
      Inference "unreachable guard branch";
    mlfPanic "single-constructor data pattern guard forces outer constructor"
      "data Single a = Single a\nf x | Single _ <- x = 42\nf (panic \"strict-single\")"
      "strict-single";
    mlfPanic "tuple pattern guard forces outer pair"
      "f x | (_, _) <- x = 42\nf (panic \"strict-tuple\")"
      "strict-tuple";
    mlfPanic "unit pattern guard forces unit"
      "f x | () <- x = 42\nf (panic \"strict-unit\")"
      "strict-unit";
    mlfPanic "newtype wrapping single-constructor data forces inner data"
      "data Single a = Single a\nnewtype Box a = Box (Single a)\nf x | Box (Single _) <- x = 42\nf (panic \"strict-box-single\")"
      "strict-box-single";
    mlfPanic "newtype wrapping refutable data forces inner data"
      "data Maybe a = Nothing | Just a\nnewtype Box a = Box (Maybe a)\nf x | Box (Just y) <- x = y | otherwise = 42\nf (panic \"strict-box-maybe\")"
      "strict-box-maybe";
    mlfScriptInt
      "data Single a = Single a\nf x | False, Single _ <- x = 1 | otherwise = 42\nf (panic \"skipped-single\")"
      42;
    mlfPanic "Single _ before False still forces before False skips"
      "data Single a = Single a\nf x | Single _ <- x, False = 1 | otherwise = 42\nf (panic \"forced-before-false\")"
      "forced-before-false";
    mlfScriptInt
      (concatStrings [
        "newtype Box a = Box a\n",
        "g :: [String] -> Int\n",
        "g xs = case xs of\n",
        "  [\"a\"] | Box _ <- panic \"lazy-ground-newtype\" -> 42\n",
        "  _ -> 0\n",
        "g [\"a\"]"
      ])
      42;
    mlfPanic "ground [String] dispatch still forces single-constructor data guard"
      (concatStrings [
        "data Single a = Single a\n",
        "g :: [String] -> Int\n",
        "g xs = case xs of\n",
        "  [\"a\"] | Single _ <- panic \"strict-ground-single\" -> 42\n",
        "  _ -> 0\n",
        "g [\"a\"]"
      ])
      "strict-ground-single";

    -- 4. P1: Arity first-error, duplicate pattern variables, shadowing, hygiene,
    --    exhaustiveness/unreachability, overloaded strings, rank-2, instance methods.
    expectPhase "arity mismatch beats non-exhaustive in pattern guard"
      ImplicitPrelude M.empty
      "data T = C Int Int | N\nf t | C y <- t = y\nf N"
      Inference "constructor pattern arity mismatch: C";
    expectPhase "nested arity mismatch reported in pattern guard"
      ImplicitPrelude M.empty
      "data Maybe a = Nothing | Just a\ndata T = C Int Int | N\nf t | Just (C y) <- t = y | otherwise = 0\nf Nothing"
      Inference "constructor pattern arity mismatch: C";
    expectPhase "as/lazy inner arity mismatch reported in pattern guard"
      ImplicitPrelude M.empty
      "data T = C Int Int | N\nf t | ~(p@(C y)) <- t = y\nf N"
      Inference "constructor pattern arity mismatch: C";
    expectPhase "zero-arg binding arity mismatch reported in pattern guard"
      ImplicitPrelude M.empty
      "data T = C Int Int | N\nmain | C y <- N = y | otherwise = 0\nmain"
      Inference "constructor pattern arity mismatch: C";
    expectPhase "newtype arity mismatch reported in pattern guard"
      ImplicitPrelude M.empty
      "newtype Box a = Box a\nf x | Box a b <- x = a\nf (Box 1)"
      Inference "constructor pattern arity mismatch: Box";
    expectPhase "duplicate variable in tuple pattern guard rejected"
      ImplicitPrelude M.empty
      "f x | (y, y) <- x = y\nf (1, 2)"
      Inference "duplicate pattern variable";
    expectPhase "duplicate variable in as-pattern guard rejected"
      ImplicitPrelude M.empty
      "f x | y@(y, _) <- x = 1\nf (1, 2)"
      Inference "duplicate pattern variable";
    expectPhase "duplicate variable in lazy pattern guard rejected"
      ImplicitPrelude M.empty
      "f x | ~(y, y) <- x = y\nf (1, 2)"
      Inference "duplicate pattern variable";
    expectPhase "duplicate variable in record pattern guard rejected"
      ImplicitPrelude M.empty
      "data Rec = Rec { rA :: Int, rB :: Int }\nf x | Rec { rA = y, rB = y } <- x = y\nf (Rec { rA = 1, rB = 2 })"
      Inference "duplicate pattern variable";

    -- Same-branch shadowing, double shadowing, compiler-prefix collision, local otherwise.
    mlfScriptInt
      "data Maybe a = Nothing | Just a\nf x | Just x <- Just 1, False = x | otherwise = x\nf 42"
      42;
    mlfScriptInt
      "data Maybe a = Nothing | Just a\nf x | y <- x + 1, Just y <- Just (y + 1), y > 40 = y | otherwise = 0\nf 40"
      42;
    mlfScriptInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "f guardNext0 guardValue1\n",
        "  | Just z <- guardValue1, z > 100 = z\n",
        "  | otherwise = guardNext0\n",
        "f 42 (Just 1)"
      ])
      42;
    mlfScriptInt
      "f x | otherwise <- False, otherwise = 1 | otherwise = x\nf 42"
      42;
    expectPhase "shadowing otherwise by pattern guard removes exhaustiveness"
      ImplicitPrelude M.empty
      "f x | otherwise <- False, otherwise = 1\nf 42"
      Inference "non-exhaustive patterns";
    expectPhase "True then irrefutable then False can still fail"
      ImplicitPrelude M.empty
      "f x | True, y <- x, False = y\nf 1"
      Inference "non-exhaustive patterns";
    expectPhase "irrefutable then unshadowed otherwise makes next branch unreachable"
      ImplicitPrelude M.empty
      "f x | y <- x, otherwise = y | otherwise = 0\nf 1"
      Inference "unreachable guard branch";
    expectPhase "newtype wrapping refutable constructor can fail"
      ImplicitPrelude M.empty
      "data Maybe a = Nothing | Just a\nnewtype Box a = Box (Maybe a)\nf x | Box (Just y) <- x = y\nf (Box Nothing)"
      Inference "non-exhaustive patterns";
    expectPhase "zero-arg binding with refutable guard requires fallback"
      ImplicitPrelude M.empty
      "data Maybe a = Nothing | Just a\nmain | Just y <- Nothing = y\nmain"
      Inference "non-exhaustive patterns";
    expectPhase "zero-arg binding with irrefutable guard rejects unreachable branch"
      ImplicitPrelude M.empty
      "newtype Box a = Box a\nmain | Box y <- Box 42 = y | otherwise = 0\nmain"
      Inference "unreachable guard branch";

    -- Overloaded strings (direct and non-direct), rank-2, instance methods, where.
    mlfInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "g :: String -> Maybe Int -> (String, String) -> Int\n",
        "g \"a\" (Just n) p | (\"x\", \"y\") <- p, n > 0 = n + 40\n",
        "g _ _ _ = 1\n",
        "g \"a\" (Just 2) (\"x\", \"y\") + g \"a\" (Just 2) (\"x\", \"z\") - 1"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "pick flag\n",
        "  | Just f <- Just (\\z -> z), flag = f\n",
        "  | otherwise = (\\z -> z)\n",
        "if pick True True then pick False 42 else 0"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "use :: (forall a. a -> a) -> Int\n",
        "use g = if g True then g 42 else 0\n",
        "pick :: Bool -> (forall a. a -> a)\n",
        "pick flag\n",
        "  | Just f <- Just (\\z -> z), flag = f\n",
        "  | otherwise = (\\z -> z)\n",
        "use (pick True) + use (pick False) - 42"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "many x\n",
        concatStrings (map (\i -> "  | Just y <- x, y == " ++ showInt i ++ " = " ++ showInt i ++ "\n") (range 1 25)),
        "  | otherwise = 42\n",
        "many (Just 999)"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "apply (f :: forall a. a -> a) x\n",
        "  | Just y <- f (Just x), y > 0 = f y\n",
        "  | otherwise = f 0\n",
        "apply (\\z -> z) 42"
      ])
      42;
    mlfScriptInt
      (concatStrings [
        "data Maybe a = Nothing | Just a\n",
        "class Run a where { run :: a -> Int }\n",
        "instance Run (Maybe (Int, Int)) where\n",
        "  run m\n",
        "    | Just (a, b) <- m, a > 0 = a + b + bonus\n",
        "    | otherwise = bonus\n",
        "    where bonus = 2\n",
        "run (Just (10, 30))"
      ])
      42;
    check "shared-haskell-v1 continues to reject general pattern guards"
      (reject "f x | y <- x = y" && reject "f x | (a, b) <- x = a")
  };
  mlfWaveF2Pr2Checks :: IO ();
  mlfWaveF2Pr2Checks = let {
    parseMod name text = P.parseModule (name ++ ".emlf") (mlfHeader ++ text);
    compileWith mode mods text = C.compileModulesWithPrelude mode mods "Main.emlf" (mlfHeader ++ text);
    containsText needle haystack =
      let {
        nLen = stringLength needle;
        hLen = stringLength haystack;
        scan i =
          if i + nLen > hLen then False
          else if Lexer.textStartsAt haystack i needle then True
          else scan (i + 1)
      } in scan 0;
    expectPhase label mode mods text wantPhase needle = do {
      result <- compileWith mode mods text;
      case result of {
        Left (CompileError p message) ->
          check (label ++ " (" ++ message ++ ")")
            (eqString (showPhase p) (showPhase wantPhase) &&
             (eqString needle "" || containsText needle message));
        Right _ -> check (label ++ " unexpectedly succeeded") False
      }
    };
    showPhase p = case p of {
      Parsing -> "Parsing";
      ModuleResolution -> "ModuleResolution";
      Inference -> "Inference";
      _ -> "Other"
    }
  } in do {
    -- 1. Scoped top-level, class, where, let, do-let and list-comp-let fixities (including offside layout)
    mlfScriptInt "infixr 6 <+>\na <+> b = a - b\n10 <+> 5 <+> 1" 6;
    mlfScriptInt "infixl 6 <+>\na <+> b = a - b\n10 <+> 5 <+> 1" 4;
    mlfScriptInt "infixr <+>\na <+> b = a - b\n10 <+> 5 <+> 1" 6;
    mlfScriptInt "infixl 6 <+>,\n  <*>\na <+> b = a - b\na <*> b = a + b\n10 <+> 5 <*> 2" 7;
    mlfScriptInt "infixr 5 <+>\na <+> b = a - b\n10 - 6 <+> 2 <+> 1" 3;
    mlfScriptInt "infixr 7 <+>\na <+> b = a - b\n10 - 6 <+> 2 <+> 1" 5;
    mlfScriptInt "class Combine a where\n  infixr 6 <+>\n  (<+>) :: a -> a -> a\ninstance Combine Int where\n  a <+> b = a - b\n(10 :: Int) <+> 5 <+> 1" 6;
    mlfScriptInt "f x = 10 <+> 5 <+> x\n  where\n    infixr 6 <+>\n    a <+> b = a - b\nf 1" 6;
    mlfScriptInt "f x | 10 <+> 5 <+> x == 6 = 42 | otherwise = 0\n  where\n    infixr 6 <+>\n    a <+> b = a - b\nf 1" 42;
    mlfScriptInt "main = let\n  infixr 6 <+>\n  a <+> b = a - b\n  in 10 <+> 5 <+> 1\nmain" 6;
    mlfScriptInt "main = let\n  a <+> b = a - b\n  infixr 6 <+>\n  in 10 <+> 5 <+> 1\nmain" 6;
    mlfScriptInt "let { infixr 6 <+>; ((<+>), y) = (\\a b -> a - b, 1) } in 10 <+> 5 <+> y" 6;
    mlfScriptInt "data Id a = Id a\ninstance Functor Id where { fmap f (Id x) = Id (f x) }\ninstance Applicative Id where { pure = Id; (<*>) (Id f) (Id x) = Id (f x) }\ninstance Monad Id where { (>>=) (Id x) f = f x }\ncase (do\n  let\n    infixr 6 <+>\n    a <+> b = a - b\n  pure (10 <+> 5 <+> 1)) of { Id n -> n }" 6;
    mlfScriptInt "data Id a = Id a\ninstance Functor Id where { fmap f (Id x) = Id (f x) }\ninstance Applicative Id where { pure = Id; (<*>) (Id f) (Id x) = Id (f x) }\ninstance Monad Id where { (>>=) (Id x) f = f x }\ncase (do { let { infixr 6 <+>; a <+> b = a - b }; pure (10 <+> 5 <+> 1) }) of { Id n -> n }" 6;
    mlfScriptInt "data Id a = Id a\ninstance Functor Id where { fmap f (Id x) = Id (f x) }\ninstance Applicative Id where { pure = Id; (<*>) (Id f) (Id x) = Id (f x) }\ninstance Monad Id where { (>>=) (Id x) f = f x }\ncase (do\n  let a <+> b = a - b; infixr 6 <+>\n  pure (10 <+> 5 <+> 1)) of { Id n -> n }" 6;
    mlfScriptInt "case [10 <+> 5 <+> x | x <- [1], let { infixr 6 <+>; a <+> b = a - b }] of { [n] -> n; _ -> 0 }" 6;

    -- 2. P0-1: pendingFixities isolation across nested lets + local shadowing resets to InfixLeft 9
    mlfScriptInt
      ("main = let\n" ++
       "  infixr 6 <+>\n" ++
       "  x = let { (<+>) p q = p - q } in 10 <+> 5 <+> 1\n" ++
       "  a <+> b = a - b\n" ++
       "  in (10 <+> 5 <+> 1) * 10 + x\nmain") 64;
    mlfScriptInt
      ("infixr 6 <+>\n" ++
       "a <+> b = a - b\n" ++
       "outerVal = 10 <+> 5 <+> 1\n" ++
       "innerLet = let { (<+>) a b = a - b } in 10 <+> 5 <+> 1\n" ++
       "innerLam = (\\(<+>) -> 10 <+> 5 <+> 1) (\\a b -> a - b)\n" ++
       "outerVal * 100 + innerLet * 10 + innerLam") 644;
    mlfScriptInt "let { infixl 5 -; (-) a b = subInt a b } in 10 - 5" 5;
    noPrelLocal <- compileWith NoImplicitPrelude M.empty "data Tree a = Leaf a | Node (Tree a) (Tree a)\nlet { infixr 6 <+>; a <+> b = Node a b } in case Leaf 10 <+> Leaf 5 <+> Leaf 1 of { Node (Leaf a) (Node (Leaf _) (Leaf _)) -> a; _ -> 0 }";
    case noPrelLocal of {
      Right compiled -> groundLocalInt "headless standalone NoImplicitPrelude local infixr + ADT" (C.compiledTerm compiled) 10;
      Left err -> check ("headless standalone NoImplicitPrelude local infixr + ADT: " ++ C.prettyError err) False
    };
    mlfScriptInt "data Pair a b = Pair a b\nlet { f x = 10 <+> 5 <+> x where { infixr 6 <+>; a <+> b = a - b } } in case Pair (f 1) 0 of { Pair n _ -> n }" 6;

    -- 3. Invalid fixity declarations rejected (H2010 4.4.2)
    expectPhase "fixity precedence > 9 rejected" ImplicitPrelude M.empty "infixl 10 <+>\na <+> b = a\n1 <+> 2" Parsing "between 0 and 9";
    expectPhase "negative fixity precedence rejected" ImplicitPrelude M.empty "infixl -1 <+>\na <+> b = a\n1 <+> 2" Parsing "between 0 and 9";
    expectPhase "duplicate top-level fixity rejected" ImplicitPrelude M.empty "infixl 6 <+>\ninfixr 6 <+>\na <+> b = a\n1 <+> 2" ModuleResolution "duplicate fixity";
    expectPhase "duplicate class + top-level fixity rejected" ImplicitPrelude M.empty
      "class C a where { infixl 6 <+>; (<+>) :: a -> a -> a }\ninfixr 6 <+>\ninstance C Int where { a <+> b = a }\n(1 :: Int) <+> 2" ModuleResolution "duplicate fixity";
    expectPhase "class fixity for non-method rejected" ImplicitPrelude M.empty
      "a <+> b = a\nclass C a where { infixl 6 <+>; f :: a -> a }\n1 <+> 2" Parsing "undeclared method";
    expectPhase "orphan top-level fixity for imported operator rejected" ImplicitPrelude M.empty
      "infixr 6 +\n1 + 2" ModuleResolution "undeclared operator";
    expectPhase "orphan top-level fixity for list cons rejected" ImplicitPrelude M.empty
      "infixl 5 :\n1 : []" ModuleResolution "undeclared operator";
    expectPhase "orphan local fixity rejected" ImplicitPrelude M.empty
      "let { infixl 6 <+>; x = 1 } in x" Parsing "undeclared local operator";
    expectPhase "duplicate local fixity rejected" ImplicitPrelude M.empty
      "let { infixl 6 <+>; infixr 6 <+>; a <+> b = a } in 1 <+> 2" Parsing "duplicate fixity";
    expectPhase "fixity in instance declaration rejected" ImplicitPrelude M.empty
      "class C a where { (<+>) :: a -> a -> a }\ninstance C Int where { infixr 6 <+>; a <+> b = a }\n(1 :: Int) <+> 2" Parsing "instance";
    expectPhase "non-associative custom operator chain rejected" ImplicitPrelude M.empty
      "infix 4 ===\na === b = a == b\n1 === 2 === 3" ModuleResolution "ambiguous";
    expectPhase "equal-precedence mixed associativity rejected" ImplicitPrelude M.empty
      "infixl 6 <+>\ninfixr 6 <*>\na <+> b = a + b\na <*> b = a * b\n1 <+> 2 <*> 3" ModuleResolution "ambiguous";

    -- 4. SInfixPatternChain resolution check
    let {
      patChain = SInfixPatternChain (SDefaultPattern (Just "a"))
        [(":", SDefaultPattern (Just "b")), (":", SDefaultPattern (Just "xs"))]
    };
    check "SInfixPatternChain resolves right-associatively for :"
      (case Modules.resolveFixityPattern Modules.emptyInterface Modules.builtinEntityFixities patChain of {
        Right (SNestedPattern ":" [SDefaultPattern (Just "a"), SConstructorPattern ":" [Just "b", Just "xs"]]) -> True;
        _ -> False
      });

    -- 5. Type synonyms: basic, higher-kinded, over-application, diamond, Datatype Field + deriving Eq, alpha-renaming
    mlfScriptInt "type IntAlias = Int\nf :: IntAlias -> IntAlias\nf x = x + 1\nf 41" 42;
    mlfScriptInt "type Pair a = (a, a)\nsumPair :: Pair Int -> Int\nsumPair (a, b) = a + b\nsumPair (20, 22)" 42;
    mlfScriptInt "type Apply (f :: * -> *) a = f a\ndata Box a = Box a\nunbox :: Apply Box Int -> Int\nunbox (Box n) = n\nunbox (Box 42)" 42;
    mlfScriptInt "type Id a = a\ndata Maybe a = Nothing | Just a\nf :: Id Maybe Int -> Int\nf (Just n) = n\nf Nothing = 0\nf (Just 42)" 42;
    mlfScriptInt "type Pair2 = (,)\nf :: Pair2 Int Int -> Int\nf (a, b) = a + b\nf (12, 30)" 42;
    mlfScriptInt "type A = Int\ntype B = (A, A)\ntype C = (B, B)\nf :: C -> Int\nf ((a, b), (c, d)) = a + b + c + d\nf ((10, 11), (12, 9))" 42;
    mlfScriptInt "type MyInt = Int\ntype Pair a = (a, a)\ndata Wrap a = Wrap MyInt (Pair a) deriving Eq\nif Wrap 1 (2, 3) == Wrap 1 (2, 3) then (if Wrap 1 (2, 3) == Wrap 1 (2, 4) then 0 else 42) else 0" 42;
    mlfScriptInt "type Endo a = a -> a\ntype Poly = forall a. a -> a\ndata Runner a = Runner (Endo a) Poly\nrun :: Runner Int -> Int\nrun (Runner f g) = f (g 40)\nrun (Runner (\\x -> x + 2) (\\y -> y))" 42;
    mlfScriptInt "type ApplyTo a = forall b. (a -> b) -> b\nwrap :: forall b. b -> ApplyTo b\nwrap x = \\k -> k x\nwrap 41 (\\n -> n + 1)" 42;
    mlfScriptInt "type Bounded a = forall (b >= a). b -> a\nuseBounded :: forall b. b -> Bounded b\nuseBounded x = \\_ -> x\nuseBounded (42 :: Int) (0 :: Int)" 42;
    mlfScriptInt "type MyInt = Int\nf (x :: MyInt) = x + 1\n(\\ (y :: MyInt) -> f y) 41" 42;

    -- 6. Type synonym negative rules (cycles, partial application, MLF 5 hard rules, member lists)
    expectPhase "direct type synonym cycle rejected" ImplicitPrelude M.empty
      "type Loop = [Loop]\n42" ModuleResolution "cyclic type synonym";
    expectPhase "mutual type synonym cycle rejected" ImplicitPrelude M.empty
      "type A = B\ntype B = A\n42" ModuleResolution "cyclic type synonym";
    expectPhase "partial application of type synonym rejected" ImplicitPrelude M.empty
      "type Pair a b = (a, b)\ndata Proxy (f :: * -> *) = Proxy\nx :: Proxy (Pair Int)\nx = Proxy\n42" ModuleResolution "partially applied";
    expectPhase "H2010 partial synonym as arg to another synonym rejected" ImplicitPrelude M.empty
      "type Apply2 (f :: * -> * -> *) x y = f x y\ntype Pair a b = (a, b)\nf :: Apply2 Pair Int Int -> Int\nf (a, b) = a + b\nf (1, 2)" ModuleResolution "partially applied";
    expectPhase "qualified type (=>) in type synonym RHS rejected" ImplicitPrelude M.empty
      "type EqFun a = Eq a => a -> Bool\n42" ModuleResolution "qualified types";
    expectPhase "qualified type under forall in type synonym RHS rejected" ImplicitPrelude M.empty
      "class C a where { method :: a -> Int }\ntype MyQual = forall a. C a => a -> Int\n42"
      ModuleResolution "qualified types (=>) are not allowed in type synonym MyQual";
    expectPhase "standalone bot in type synonym RHS rejected" ImplicitPrelude M.empty
      "type BotAlias = bot\n42" ModuleResolution "bottom type";
    expectPhase "rigid bot bound in type synonym RHS rejected" ImplicitPrelude M.empty
      "type RigidBot = forall (a = bot). a\n42" ModuleResolution "bottom type";
    expectPhase "exists in type synonym RHS rejected" ImplicitPrelude M.empty
      "type Ex = exists a. a\n42" Parsing "";
    expectPhase "unbound type variable in type synonym RHS rejected" ImplicitPrelude M.empty
      "type Bad a = b\n42" ModuleResolution "unbound type variable";
    expectPhase "bounded forall from type synonym in DataDecl Field rejected" ImplicitPrelude M.empty
      "type Bnd = forall (a >= Int -> Int). a -> a\ndata Box = Box Bnd\n42" ModuleResolution "bounded quantifier";
    expectPhase "rigid forall from type synonym in DataDecl Field rejected" ImplicitPrelude M.empty
      "type Rig = forall (a = Int). a -> a\ndata Box = Box Rig\n42" ModuleResolution "rigid quantifier";
    mlfScriptInt "type PairInt = (Int, Int)\nclass Tag a where { tag :: a -> Int }\ninstance Tag PairInt where { tag (a, b) = a + b }\ntag (20, 22)" 42;
    expectPhase "synonym-equivalent duplicate instance head rejected (PairInt vs (Int, Int))" ImplicitPrelude M.empty
      "type PairInt = (Int, Int)\nclass Tag a where { tag :: a -> Int }\ninstance Tag PairInt where { tag _ = 1 }\ninstance Tag (Int, Int) where { tag _ = 2 }\n42" Inference "overlapping instances for <script>.Tag";
    expectPhase "type synonym expanding to bare type variable in single-parameter instance head rejected" ImplicitPrelude M.empty
      "type Id a = a\nclass Tag a where { tag :: a -> Int }\ninstance Tag (Id a) where { tag _ = 1 }\n42" Inference "instance head must start with a named type constructor";
    expectPhase "type synonym expanding to variable-headed type application in single-parameter instance head rejected" ImplicitPrelude M.empty
      "type App f a = f a\nclass Tag a where { tag :: a -> Int }\ninstance Tag (App f a) where { tag _ = 1 }\n42" Inference "instance head must start with a named type constructor";
    expectPhase "type synonym expanding to polymorphic type in single-parameter instance head rejected" ImplicitPrelude M.empty
      "type Poly = forall a. a -> a\nclass Tag a where { tag :: a -> Int }\ninstance Tag Poly where { tag _ = 1 }\n42" Inference "instance head must start with a named type constructor";
    expectPhase "type synonym expanding to polymorphic type in multiparameter instance head rejected" ImplicitPrelude M.empty
      "type Poly = forall a. a -> a\nclass Multi a b where { mp :: a -> b -> Int }\ninstance Multi Poly Int where { mp _ _ = 1 }\n42" Inference "instance heads must be monotypes";
    expectPhase "identity synonym wrapping polymorphic type in multiparameter instance head rejected" ImplicitPrelude M.empty
      "type Id t = t\nclass Multi a b where { mp :: a -> b -> Int }\ninstance Multi (Id (forall a. a -> a)) Int where { mp _ _ = 1 }\n42" Inference "instance heads must be monotypes";
    let {
      liberal = "{-# LANGUAGE UndecidableInstances #-}\n";
      namedHead = "instance head must start with a named type constructor";
      tag = "class Tag a where { tag :: a -> Int }\n";
      erased = "type Drop a = Int\nclass Pick x y | x -> y\n";
      lifted = "type Key a = [a]\ntype Id b = b\nclass Pick x y | x -> y where { pick :: x -> y }\n" ++
               "instance Pick Int Bool where { pick _ = True }\n" ++
               "instance Pick (Id a) (Id b) => Pick (Key a) (Id b) where { pick (x : _) = pick x; pick [] = panic \"empty\" }\n";
      paterson = "type Id a = a\nclass Small a\nclass Large a\ninstance Small Int\n" ++
                 "instance Small (Id Int) => Large (Id Int)\n42"
    };
    -- The pragma permits a direct variable head. An alias in the sole
    -- argument must still expand to a constructor or an arrow.
    mlfScriptInt (liberal ++ tag ++ "instance Tag a where { tag _ = 42 }\ntag True") 42;
    expectPhase "liberal single alias cannot hide a bare variable" ImplicitPrelude M.empty
      (liberal ++ tag ++ "type Id a = a\ninstance Tag (Id a) where { tag _ = 1 }\n42") ModuleResolution namedHead;
    expectPhase "liberal single alias cannot hide a variable application" ImplicitPrelude M.empty
      (liberal ++ tag ++ "type App f a = f a\ninstance Tag (App f a) where { tag _ = 1 }\n42") ModuleResolution namedHead;
    expectPhase "liberal alias cannot hide a polymorphic head" ImplicitPrelude M.empty
      (liberal ++ tag ++ "type Poly = forall a. a -> a\ninstance Tag Poly where { tag _ = 1 }\n42") Inference "instance heads must be monotypes";
    expectPhase "strict Paterson uses the expanded head and context" ImplicitPrelude M.empty
      paterson Inference "instance context must be structurally smaller than its head";
    mlfScriptInt (liberal ++ paterson) 42;
    expectPhase "strict coverage cannot close over an instance context" ImplicitPrelude M.empty
      (lifted ++ "42") Inference "functional dependency coverage condition fails";
    mlfScriptInt (liberal ++ lifted ++ "if pick [1] then 42 else 0") 42;
    expectPhase "expanded determinant drops its only variable under strict coverage" ImplicitPrelude M.empty
      (erased ++ "instance Pick (Drop a) a\n42") Inference "functional dependency coverage condition fails";
    expectPhase "liberal coverage still needs a determining context" ImplicitPrelude M.empty
      (liberal ++ erased ++ "instance Pick (Drop a) a\n42") Inference "functional dependency coverage condition fails";
    expectPhase "under-saturated type synonym in instance head rejected" ImplicitPrelude M.empty
      "type Pair a = (a, a)\nclass Tag a where { tag :: a -> Int }\ninstance Tag Pair where { tag _ = 1 }\n42" ModuleResolution "partially applied type synonym";
    expectPhase "unsaturated AppIO cannot stand for IO in a determinant" ImplicitPrelude M.empty
      "type AppIO a = IO a\nclass Err e (m :: * -> *) | m -> e\ninstance Err IOError AppIO\n42" ModuleResolution "partially applied type synonym";
    expectPhase "cyclic type synonym in instance head rejected" ImplicitPrelude M.empty
      "type Cyc = Cyc\nclass Tag a where { tag :: a -> Int }\ninstance Tag Cyc where { tag _ = 1 }\n42" ModuleResolution "cyclic type synonym";
    expectPhase "missing-body error precedes malformed synonym instance head error in mlf-haskell-v1" ImplicitPrelude M.empty
      "type Pair a = (a, a)\nclass Tag a where { tag :: a -> Int }\ninstance Tag Pair where { tag _ = missingValue }\n42" ModuleResolution "missingValue";
    expectPhase "type synonym export with (..) member list rejected" ImplicitPrelude M.empty
      "module M (Alias(..)) where\ntype Alias = Int\nmain = 1" ModuleResolution "member list";
    expectPhase "type synonym import with (..) member list rejected" ImplicitPrelude
      (M.singleton "Def" ("Def.emlf", mlfHeader ++ "module Def (Alias) where\ntype Alias = Int\n"))
      "module Main where\nimport Def (Alias(..))\nmain = 1" ModuleResolution "member list";
    expectPhase "cross-module mutual type synonym cycle in same crate rejected" ImplicitPrelude
      (M.singleton "CycB" ("CycB.emlf", mlfHeader ++ "module CycB where\nimport Main\ntype B = A\n"))
      "module Main where\nimport CycB\ntype A = B\nmain = 1" ModuleResolution "cyclic type synonym";

    -- 7. Sealed A -> B (re-export) -> C tests for hiding, overlap and dependencies.
    let {
      crateASrc =
        "module CrateA (Alias, Pair, (<+>), Combine(..), SynTag(..), Assoc(..), usePriv) where\n" ++
        "import MLF.Primitive\n" ++
        "type Priv = Int\n" ++
        "type Alias = Priv\n" ++
        "type Pair a = (a, a)\n" ++
        "infixr 6 <+>\n" ++
        "a <+> b = a - b\n" ++
        "infixr 6 <^>\n" ++
        "a <^> b = a - b\n" ++
        "class Combine a where\n" ++
        "  infixr 7 <**>\n" ++
        "  (<**>) :: a -> a -> a\n" ++
        "instance Combine Int where\n" ++
        "  a <**> b = a - b\n" ++
        "class SynTag a where\n" ++
        "  synTag :: a -> Int\n" ++
        "instance SynTag Alias where\n" ++
        "  synTag x = x + 1\n" ++
        "class Assoc a b | a -> b where\n" ++
        "  assoc :: a -> b\n" ++
        "  chooseAssoc :: forall v. Eq v => v -> v -> a -> a -> b\n" ++
        "  chooseAssoc x y l r = assoc (if x == y then l else r)\n" ++
        "instance Assoc Alias Alias where { assoc x = x }\n" ++
        "usePriv :: Alias -> Int\n" ++
        "usePriv x = 10 <^> 5 <^> x\n";
      crateBSrc =
        "module CrateB (module CrateA) where\n" ++
        "import CrateA\n";
      crateCSrc =
        "module Main where\n" ++
        "import MLF.Primitive\n" ++
        "import CrateB (Alias, Pair, (<+>), Combine(..), usePriv)\n" ++
        "addPair :: Pair Alias -> Alias\n" ++
        "addPair (a, b) = a + b\n" ++
        "main = addPair (10 <+> 5 <+> 1, 10 <**> 5 <**> 1) + usePriv 1 + 24\n";
      goodInstSrc =
        "{-# LANGUAGE UndecidableInstances #-}\n" ++
        "module Main where\n" ++
        "import MLF.Primitive\n" ++
        "import CrateB (Alias, SynTag(..), Assoc(..))\n" ++
        "instance Assoc Bool Alias where { assoc x = if x then 1 else 0 }\n" ++
        "class Tag a where { tag :: a -> Int }\n" ++
        "instance Tag Alias where { tag x = x + 1 }\n" ++
        "main = if chooseAssoc True False False True == 1 && chooseAssoc True True (20 :: Alias) 0 == 20 then tag 20 + synTag 20 else 0\n";
      conflictSrc =
        "{-# LANGUAGE UndecidableInstances #-}\n" ++
        "module Main where\n" ++
        "import MLF.Primitive\n" ++
        "import CrateB (Assoc(..))\n" ++
        "instance Assoc Int Bool where { assoc _ = True }\n" ++
        "main = 1\n";
      conflictMessage = "functional dependencies conflict between instance declarations";
      overlapInstSrc =
        "module Main where\n" ++
        "import MLF.Primitive\n" ++
        "import CrateB (Alias, Combine(..))\n" ++
        "instance Combine Alias where { a <**> b = a + b }\n" ++
        "main = 1\n";
      revOverlapInstSrc =
        "module Main where\n" ++
        "import MLF.Primitive\n" ++
        "import CrateB (SynTag(..))\n" ++
        "instance SynTag Int where { synTag x = x }\n" ++
        "main = 1\n";
      sharedBadInstSrc =
        prologue ++
        "module Main where\n" ++
        "import MLF.Primitive\n" ++
        "import CrateB (Alias)\n" ++
        "class Tag a where { tag :: a -> Int }\n" ++
        "instance Tag Alias where { tag x = x }\n" ++
        "main = 1\n";
      legacyDepIface = Modules.interface [Modules.Entity "Dep" "Alias" Modules.TypeSynonym];
      legacyMlfInstSrc =
        "module Main where\n" ++
        "import MLF.Primitive\n" ++
        "import Dep (Alias)\n" ++
        "class Tag a where { tag :: a -> Int }\n" ++
        "instance Tag Alias where { tag x = x }\n" ++
        "main = 1\n";
      legacySharedInstSrc =
        prologue ++
        "module Main where\n" ++
        "import MLF.Primitive\n" ++
        "import Dep (Alias)\n" ++
        "class Tag a where { tag :: a -> Int }\n" ++
        "instance Tag Alias where { tag x = x }\n" ++
        "main = 1\n"
    };
    pBuiltin <- recursiveRight "builtin dependency for PR 2" Artifact.builtinPrelude;
    let { pBase = [("/builtin/prelude.mlfci", Artifact.objectInterface pBuiltin)] };
    expectPhase "expanded determinant conflicts through a module re-export despite UndecidableInstances"
      ImplicitPrelude
      (M.fromList compareString [("CrateA", ("CrateA.emlf", mlfHeader ++ crateASrc)), ("CrateB", ("CrateB.emlf", mlfHeader ++ crateBSrc))])
      conflictSrc Inference conflictMessage;
    modA <- recursiveRight "parse CrateA" (parseMod "CrateA" crateASrc);
    builtA <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "crateA" "" [modA] pBase;
    rootA <- recursiveRight "compile CrateA" (mapLeft C.prettyError builtA);
    let { objA = Session.rootObject rootA; ifaceA = Artifact.objectInterface objA; frontA = Artifact.crateFrontend ifaceA };
    check "CrateA exports only public fixities and expanded public type synonyms"
      (length (Modules.frontendFixities frontA) == 2 &&
       length (Modules.frontendTypeSynonyms frontA) == 2 &&
       not (any (\(e, _) -> eqString (Modules.spelling e) "<^>") (Modules.frontendFixities frontA)));
    textA <- recursiveRight "textual MLFCI-7 round-trip for CrateA" (Artifact.decodeInterface (Artifact.encodeInterface ifaceA));
    check "CrateA textual metadata round-trip matches" (Artifact.sameInterface ifaceA textA);
    check "MLFCI-7 preserves the defining dependency and constrained default"
      (length (Modules.frontendClassFunDeps (Artifact.crateFrontend textA)) == 1 &&
       length (Modules.frontendClassDefaults (Artifact.crateFrontend textA)) == 1);
    wireAEncoded <- Storage.encode 3 [Structure.toStoredCrateInterfaceFields (Artifact.binaryInterfaceFields textA)];
    wireA <- recursiveRight "wire encode CrateA" wireAEncoded;
    readBackA <- Artifact.decodeInterfaceBytes wireA;
    admittedA <- recursiveRight "wire decode CrateA" readBackA;
    check "CrateA wire metadata round-trip matches" (Artifact.sameInterface ifaceA admittedA);
    modB <- recursiveRight "parse CrateB" (parseMod "CrateB" crateBSrc);
    builtB <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "crateB" "" [modB] (("/crateA.mlfci", admittedA) : pBase);
    rootB <- recursiveRight "compile CrateB" (mapLeft C.prettyError builtB);
    let { objB = Session.rootObject rootB; ifaceB = Artifact.objectInterface objB };
    modC <- recursiveRight "parse CrateC" (parseMod "Main" crateCSrc);
    builtC <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "crateC" "Main" [modC]
      [("/crateB.mlfci", ifaceB), ("/crateA.mlfci", admittedA), ("/builtin/prelude.mlfci", Artifact.objectInterface pBuiltin)];
    rootC <- recursiveRight "compile CrateC against transitive sealed imports" (mapLeft C.prettyError builtC);
    linkedC <- recursiveRight "link CrateC -> CrateB -> CrateA"
      (Artifact.linkObjects [Session.rootObject rootC, objB, objA, pBuiltin] "crateC");
    groundLocalInt "transitive cross-crate fixities and type synonyms" linkedC 42;
    modGoodInst <- recursiveRight "parse cross-crate synonym instance (mlf-haskell-v1)" (parseMod "Main" goodInstSrc);
    goodInstBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "goodInst" "Main" [modGoodInst]
      [("/crateB.mlfci", ifaceB), ("/crateA.mlfci", admittedA), ("/builtin/prelude.mlfci", Artifact.objectInterface pBuiltin)];
    rootGoodInst <- recursiveRight "compile cross-crate synonym instance (mlf-haskell-v1)" (mapLeft C.prettyError goodInstBuilt);
    linkedGoodInst <- recursiveRight "link cross-crate synonym instance (mlf-haskell-v1)"
      (Artifact.linkObjects [Session.rootObject rootGoodInst, objB, objA, pBuiltin] "goodInst");
    groundLocalInt "cross-crate alias instances inherit the re-exported constrained default" linkedGoodInst 42;
    modConflict <- recursiveRight "parse imported functional dependency conflict" (parseMod "Main" conflictSrc);
    conflictBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "conflict" "Main" [modConflict]
      [("/crateB.mlfci", ifaceB), ("/crateA.mlfci", admittedA), ("/builtin/prelude.mlfci", Artifact.objectInterface pBuiltin)];
    check "expanded determinant conflicts across MLFCI-7 and the binary interface via a re-export"
      (case conflictBuilt of {
        Left (CompileError Inference msg) -> containsText conflictMessage msg;
        _ -> False
      });
    modOverlapInst <- recursiveRight "parse cross-crate overlapping synonym instance" (parseMod "Main" overlapInstSrc);
    overlapInstBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "overlapInst" "Main" [modOverlapInst]
      [("/crateB.mlfci", ifaceB), ("/crateA.mlfci", admittedA), ("/builtin/prelude.mlfci", Artifact.objectInterface pBuiltin)];
    check "cross-crate synonym-equivalent overlapping instance rejected (Alias vs Int)"
      (case overlapInstBuilt of {
        Left (CompileError Inference msg) -> containsText "overlapping instances for" msg;
        _ -> False
      });
    modRevOverlapInst <- recursiveRight "parse reverse cross-crate overlapping synonym instance" (parseMod "Main" revOverlapInstSrc);
    revOverlapInstBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "revOverlapInst" "Main" [modRevOverlapInst]
      [("/crateB.mlfci", ifaceB), ("/crateA.mlfci", admittedA), ("/builtin/prelude.mlfci", Artifact.objectInterface pBuiltin)];
    check "reverse cross-crate wire-round-tripped overlapping instance rejected (producer SynTag Alias vs consumer SynTag Int)"
      (case revOverlapInstBuilt of {
        Left (CompileError Inference msg) -> containsText "overlapping instances for" msg;
        _ -> False
      });
    modSharedBadInst <- recursiveRight "parse cross-crate synonym instance (shared-haskell-v1)" (P.parseModule "Main.hs" sharedBadInstSrc);
    sharedBadInstBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "sharedBadInst" "Main" [modSharedBadInst]
      [("/crateB.mlfci", ifaceB), ("/crateA.mlfci", admittedA), ("/builtin/prelude.mlfci", Artifact.objectInterface pBuiltin)];
    check "shared-haskell-v1 rejects cross-crate synonym as outermost instance head"
      (case sharedBadInstBuilt of {
        Left (CompileError ModuleResolution msg) -> containsText "outermost instance head" msg;
        _ -> False
      });
    modLegacyMlfInst <- recursiveRight "parse legacy empty-context mlf synonym instance" (parseMod "Main" legacyMlfInstSrc);
    check "legacy resolveCrateDefinitions rejects mlf-haskell-v1 outermost synonym with missing definition"
      (case Modules.resolveCrateDefinitions ImplicitPrelude (M.singleton "Dep" legacyDepIface) Modules.label [modLegacyMlfInst] of {
        Left msg -> containsText "missing type synonym definition: Dep.Alias" msg;
        Right _ -> False
      });
    modLegacySharedInst <- recursiveRight "parse legacy empty-context shared synonym instance" (P.parseModule "Main.hs" legacySharedInstSrc);
    check "legacy resolveCrateDefinitions rejects shared-haskell-v1 outermost synonym"
      (case Modules.resolveCrateDefinitions ImplicitPrelude (M.singleton "Dep" legacyDepIface) Modules.label [modLegacySharedInst] of {
        Left msg -> containsText "outermost instance head" msg;
        Right _ -> False
      });

    -- 8. Retired legacy marker and shared syntax isolation
    check "retired legacy marker is rejected for fixity and type declarations"
      (isLeft (P.parseModule "Legacy.emlf" "-- mlf:syntax legacy-emlf-v1\ninfixl 6 +\nmain = 1\n") &&
       isLeft (P.parseModule "Legacy.emlf" "-- mlf:syntax legacy-emlf-v1\ntype T = Int\nmain = 1\n"));
    check "shared-haskell-v1 rejects top-level/local fixity and type synonym declarations"
      (reject "infixl 6 +\nmain = 1" &&
       reject "type T = Int\nmain = 1" &&
       reject "main = let { infixl 6 <+>; a <+> b = a } in 1");

    -- 9. Direct parseProgram -> compileProgram on mlf-haskell-v1 scripts (e.g. Snake rule checks)
    let {
      snakeStyleSrc = unlines
        [ "-- mlf:syntax mlf-haskell-v1"
        , "data Pair a b = Pair a b"
        , "data Maybe a = Nothing | Just a"
        , "f x y = if x == 1 && y == 2 then Pair x (y + 39) else Pair 0 0"
        , "main = case f 1 2 of { Pair a b -> a + b }"
        ];
      primOnlySrc = unlines
        [ "-- mlf:syntax mlf-haskell-v1"
        , "main = 20 + 22"
        ]
    };
    snakeProg <- recursiveRight "parseProgram mlf-haskell-v1 with local data & infix" (P.parseProgram "SnakeStyle.emlf" snakeStyleSrc);
    snakeCompiled <- C.compileProgram snakeProg;
    check "compileProgram resolves deferred mlf-haskell-v1 infix chains"
      (case snakeCompiled of { Right _ -> True; Left _ -> False });
    primProg <- recursiveRight "parseProgram primitive-only mlf-haskell-v1 script" (P.parseProgram "PrimOnly.emlf" primOnlySrc);
    primCompiled <- C.compileProgram primProg;
    check "compileProgram retains resolved infix AST when no Prelude rewrite is needed"
      (case primCompiled of { Right _ -> True; Left _ -> False })
  };
  mlfWaveF2Pr3Checks :: IO ();
  mlfWaveF2Pr3Checks = let {
    parseMod name text = P.parseModule (name ++ ".emlf") (mlfHeader ++ text);
    compileWith mode mods text = C.compileModulesWithPrelude mode mods "Main.emlf" (mlfHeader ++ text);
    containsText needle haystack =
      let {
        nLen = stringLength needle;
        hLen = stringLength haystack;
        scan i =
          if i + nLen > hLen then False
          else if Lexer.textStartsAt haystack i needle then True
          else scan (i + 1)
      } in scan 0;
    expectPhase label mode mods text wantPhase needle = do {
      result <- compileWith mode mods text;
      case result of {
        Left (CompileError p message) ->
          check (label ++ " (" ++ message ++ ")")
            (eqString (showPhase p) (showPhase wantPhase) &&
             (eqString needle "" || containsText needle message));
        Right _ -> check (label ++ " unexpectedly succeeded") False
      }
    };
    showPhase p = case p of {
      Parsing -> "Parsing";
      ModuleResolution -> "ModuleResolution";
      Inference -> "Inference";
      _ -> "Other"
    };
    expectTermPanic label term needle = do {
      state <- recursiveRight (label ++ " runtime data") (Runtime.prepare False term);
      case Runtime.evaluate (fst state) (Runtime.REnv M.empty) (X.erase term) of {
        Left msg -> check (label ++ " (got: " ++ msg ++ ")") (eqString needle "" || containsText needle msg);
        Right _ -> check (label ++ " unexpectedly succeeded instead of panicking") False
      }
    };
    mlfPanic label text needle = do {
      result <- compileWith ImplicitPrelude M.empty text;
      case result of {
        Left err -> check (label ++ " failed to compile: " ++ C.prettyError err) False;
        Right compiled -> expectTermPanic label (C.compiledTerm compiled) needle
      }
    }
  } in do {
    -- 1. H2010 newtype bottom laws (all 6 core laws + nested/as/guard/do/let/Rank-2/recursive)
    mlfScriptInt "newtype N = MkN Int\ncase panic \"bot\" of { MkN _ -> 42 }" 42;
    mlfScriptInt "newtype N = MkN Int\ncase MkN (panic \"bot\") of { MkN _ -> 42 }" 42;
    mlfPanic "seq (MkN (panic \"bot\")) diverges"
      "newtype N = MkN Int\nseq (MkN (panic \"bot\")) 1" "bot";
    mlfScriptInt "newtype N = MkN Int\nseq (MkN 1) 42" 42;
    mlfPanic "case panic of { MkN 0 -> 1; _ -> 2 } diverges"
      "newtype N = MkN Int\ncase panic \"bot\" of { MkN 0 -> 1; _ -> 2 }" "bot";
    mlfScriptInt "newtype N = MkN Int\ncase MkN 1 of { MkN 0 -> 1; _ -> 42 }" 42;
    mlfScriptInt "data Maybe a = Nothing | Just a\nnewtype N = MkN Int\ncase Just (panic \"bot\") of { Just (MkN _) -> 42; Nothing -> 0 }" 42;
    mlfScriptInt "newtype N2 = N2 Int\nnewtype N1 = N1 N2\ncase panic \"bot\" of { N1 (N2 _) -> 42 }" 42;
    mlfScriptInt "newtype N = MkN Int\ncase panic \"bot\" of { p@(MkN _) -> 42 }" 42;
    mlfScriptInt "newtype N = MkN Int\nf (MkN x) | False = x\nf _ = 42\nf (panic \"bot\")" 42;
    mlfScriptInt "newtype N = MkN Int\nf (MkN _) = 42\nf (panic \"bot\")" 42;
    mlfScriptInt "newtype N = MkN Int\nlet { MkN _ = panic \"bot\" } in 42" 42;
    mlfScriptInt
      ("data Id a = Id a\nnewtype N = MkN Int\n" ++
       "instance Functor Id where { fmap f (Id x) = Id (f x) }\n" ++
       "instance Applicative Id where { pure = Id; (<*>) (Id f) (Id x) = Id (f x) }\n" ++
       "instance Monad Id where { (>>=) (Id x) f = f x }\n" ++
       "case (do { MkN _ <- Id (panic \"bot\"); pure 42 }) of { Id n -> n }") 42;
    mlfScriptInt
      ("newtype N = MkN Int\n" ++
       "(\\(MkN _) (f :: forall a. a -> a) -> f 42) (panic \"bot\") (\\x -> x)") 42;
    mlfScriptInt
      ("newtype N = MkN Int\n" ++
       "let f = MkN in case f (panic \"bot\") of { MkN _ -> 42 }") 42;
    mlfPanic "first-class newtype constructor forces argument under seq"
      "newtype N = MkN Int\nlet f = MkN in seq (f (panic \"bot\")) 1" "bot";
    mlfScriptInt
      ("newtype Loop = Loop Loop\n" ++
       "let x = Loop x in case x of { Loop _ -> 42 }") 42;
    mlfScriptInt
      ("newtype Flag = Flag Bool\n" ++
       "f x = case x of { Flag True -> 42; Flag False -> 0 }\n" ++
       "f (Flag True)") 42;
    expectPhase "non-exhaustive newtype match rejected" ImplicitPrelude M.empty
      "newtype Flag = Flag Bool\nf x = case x of { Flag True -> 1 }\nf (Flag True)" Inference "non-exhaustive";

    -- 2. Strict fields (!T) semantics (lazy vs strict, partial WHNF, higher-order, evaluation order)
    mlfScriptInt "data P a b = P !a b\ncase P 42 (panic \"lazy\") of { P a _ -> a }" 42;
    mlfPanic "strict field forces argument on saturated construction"
      "data P a b = P !a b\ncase P (panic \"strict\") 2 of { P _ b -> b }" "strict";
    mlfScriptInt "data P a b = P !a b\nseq (P (panic \"strict\")) 42" 42;
    mlfPanic "first-class strict constructor forces argument"
      "data Box a = Box !a\nlet mk = Box in case mk (panic \"ho-strict\") of { Box _ -> 1 }" "ho-strict";
    mlfScriptInt
      ("data Box a = Box !a\n" ++
       "myMap f [] = []\n" ++
       "myMap f (x : xs) = f x : myMap f xs\n" ++
       "let xs = myMap Box [42, panic \"elem2\"] in case xs of { (Box n : _) -> n; _ -> 0 }") 42;
    mlfPanic "strict constructor inside map forces second element on demand"
      ("data Box a = Box !a\n" ++
       "myMap f [] = []\n" ++
       "myMap f (x : xs) = f x : myMap f xs\n" ++
       "let xs = myMap Box [1, panic \"elem2\"] in case xs of { (_ : Box n : _) -> n; _ -> 0 }") "elem2";
    mlfPanic "multi-strict constructor forces left-to-right"
      "data Pair2 = Pair2 !Int !Int\ncase Pair2 (panic \"first\") (panic \"second\") of { Pair2 _ _ -> 0 }" "first";
    mlfScriptInt
      ("data EitherS a b = LeftS !a | RightS b\n" ++
       "case RightS (panic \"lazy-r\") of { LeftS _ -> 0; RightS _ -> 42 }") 42;
    mlfPanic "strict constructor in multi-constructor ADT forces payload"
      ("data EitherS a b = LeftS !a | RightS b\n" ++
       "case LeftS (panic \"strict-l\") of { LeftS _ -> 0; RightS _ -> 42 }") "strict-l";
    mlfScriptInt
      ("data Maybe a = Nothing | Just a\n" ++
       "data Wrap a = Wrap !(Maybe a)\n" ++
       "case Wrap (Just 42) of { Wrap (Just n) -> n; _ -> 0 }") 42;

    -- 3. Type interactions: Rank-2 fields, unused quantifier, DataDeclK, deriving Eq, type synonyms, NoImplicitPrelude, private newtype
    mlfScriptInt "newtype Poly = Poly (forall a. a -> a)\ncase Poly (\\x -> x) of { Poly f -> f 42 }" 42;
    mlfScriptInt "data StrictPoly = StrictPoly !(forall a. a -> a) Int\ncase StrictPoly (\\x -> x) 42 of { StrictPoly f n -> f n }" 42;
    mlfScriptInt "newtype Unused = Unused (forall a. Int)\ncase Unused 42 of { Unused n -> n }" 42;
    mlfScriptInt
      ("data Maybe a = Nothing | Just a\n" ++
       "newtype Fix (f :: * -> *) = Fix (f (Fix f))\n" ++
       "case Fix (Just (Fix Nothing)) of { Fix (Just (Fix Nothing)) -> 42; _ -> 0 }") 42;
    mlfScriptInt
      ("data Maybe a = Nothing | Just a\n" ++
       "data HKStrict (f :: * -> *) a = HKStrict !(f a)\n" ++
       "case HKStrict (Just 42) of { HKStrict (Just n) -> n; _ -> 0 }") 42;
    mlfScriptInt
      ("newtype Age = Age Int deriving Eq\n" ++
       "if Age 42 == Age 42 && Age 1 /= Age 2 then 42 else 0") 42;
    mlfScriptInt
      ("data Point = Point !Int !Int deriving Eq\n" ++
       "if Point 1 2 == Point 1 2 && Point 1 2 /= Point 1 3 then 42 else 0") 42;
    mlfScriptInt
      ("type MyInt = Int\n" ++
       "newtype Age = Age MyInt\n" ++
       "data Box = Box !MyInt\n" ++
       "case (Age 20, Box 22) of { (Age a, Box b) -> a + b }") 42;
    noPrelStrict <- compileWith NoImplicitPrelude M.empty
      "newtype N a = MkN a\ndata B a = B !a\ncase (MkN 42, B 1) of { (MkN a, B _) -> a }";
    case noPrelStrict of {
      Right compiled -> groundLocalInt "NoImplicitPrelude newtype and strict field" (C.compiledTerm compiled) 42;
      Left err -> check ("NoImplicitPrelude newtype and strict field: " ++ C.prettyError err) False
    };
    let {
      privMod = unlines
        [ "module PrivMod (run) where"
        , "newtype Secret = Secret Int"
        , "run :: Int"
        , "run = case panic \"bot\" of { Secret _ -> 42 }"
        ]
    };
    privCompiled <- compileWith ImplicitPrelude (M.fromList compareString [("PrivMod", ("PrivMod.emlf", mlfHeader ++ privMod))])
      "import PrivMod\nrun";
    case privCompiled of {
      Right compiled -> groundLocalInt "private unexported newtype remains lazy" (C.compiledTerm compiled) 42;
      Left err -> check ("private unexported newtype remains lazy: " ++ C.prettyError err) False
    };

    -- 4. PR 2 P2-1 regression: synonym RHS with forall under outer forall avoids capture even when subst is empty
    mlfScriptInt
      ("type Poly = forall a. a -> a\n" ++
       "f :: forall a. a -> Poly -> a\n" ++
       "f x g = g x\n" ++
       "f 42 (\\y -> y)") 42;

    -- 5. Negative parse rejections (H2010 4.2.1 / 4.2.3 & syntax isolation)
    expectPhase "newtype with strict bang rejected" ImplicitPrelude M.empty
      "newtype N = MkN !Int\n1" Parsing "strictness annotations are not allowed";
    expectPhase "newtype with multiple constructors rejected" ImplicitPrelude M.empty
      "newtype N = A Int | B Int\n1" Parsing "exactly one constructor";
    expectPhase "newtype with zero fields rejected" ImplicitPrelude M.empty
      "newtype N = MkN\n1" Parsing "exactly one field";
    expectPhase "newtype with two fields rejected" ImplicitPrelude M.empty
      "newtype N = MkN Int Int\n1" Parsing "one field";
    expectPhase "strictness bang inside nested type argument rejected" ImplicitPrelude M.empty
      "data Maybe a = Nothing | Just a\ndata T = T (Maybe !Int)\n1" Parsing "";
    expectPhase "strictness bang in type synonym rejected" ImplicitPrelude M.empty
      "type S = !Int\n1" Parsing "";
    check "shared newtypes require one constructor with one positional field and no bang"
      (all reject ["newtype N = A Int | B Int", "newtype N = N", "newtype N = N Int Int",
                   "newtype N = N !Int", "newtype N = N Int\ntype Alias = N"]);
    let {
      wrappers = prologue ++ unlines
        [ "module Wrappers (Build(..), Tree(..), IntMap(..), Hidden) where"
        , "import MLF.Primitive"
        , "newtype Build a = Build (Int -> (a, Int))"
        , "data Tree a = Leaf a"
        , "newtype IntMap a = IntMap (Tree a)"
        , "newtype Hidden = Secret Int"
        ];
      consumer body = C.compileModulesWithPrelude NoImplicitPrelude
        (M.singleton "Wrappers" ("Wrappers.hs", wrappers)) "Example.hs"
        (source ("import qualified Wrappers as W\n" ++ body))
    };
    lazyResult <- consumer (unlines
      [ "run (W.Build f) = f 40"
      , "wrap ctor x = ctor (W.Leaf x)"
      , "ignore (W.IntMap _) = seq W.IntMap 2"
      , "main = case run (W.Build (\\n -> (wrap W.IntMap n, panic \"unused\"))) of"
      , "  (W.IntMap (W.Leaf x), _) -> seq (W.Leaf (panic \"data\")) (x + ignore (panic \"lazy\"))"
      ]);
    lazyCompiled <- recursiveRight "shared imported newtypes" (mapLeft C.prettyError lazyResult);
    groundLocalInt "shared higher-order constructors and lazy newtype patterns" (C.compiledTerm lazyCompiled) 42;
    strictResult <- consumer "apply f x = f x\nmain = seq (apply W.IntMap (panic \"forced\")) 1";
    strictCompiled <- recursiveRight "shared newtype seq" (mapLeft C.prettyError strictResult);
    expectTermPanic "seq forces the wrapped field through an unapplied constructor" (C.compiledTerm strictCompiled) "forced";
    hiddenResult <- consumer "main = W.Secret 1";
    check "shared newtype exports preserve constructor hiding"
      (case hiddenResult of { Left (CompileError ModuleResolution _) -> True; _ -> False });
    nominalResult <- consumer "main :: W.Tree Int\nmain = W.IntMap (W.Leaf 1)";
    check "shared newtypes are distinct from their representation"
      (case nominalResult of { Left (CompileError Inference _) -> True; _ -> False });
    check "shared-haskell-v1 rejects bang operator and nested strict field bang while accepting positional strict fields"
      (reject "main = 1 ! 2" &&
       reject "data M a = M a\ndata S = S (M !Int)\nmain = 1" &&
       isLeft (P.parseModule "LegacyStrict.emlf" "-- mlf:syntax legacy-emlf-v1\ndata S = S !Int\nmain = 1\n") &&
       (case parse "data S a = S !Int a\nmain = 1" of {
         Right m ->
           case Modules.sourceStrictFields (Modules.sourceFrontendDecls m) of {
             [(ctor, bits)] -> eqString ctor "S" && eqList SourceEquality.eqBool bits [True, False];
             _ -> False
           };
         Left _ -> False
       }));
    do {
      sharedStrictOk <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "Example.hs"
        (source "data S a = S !Int a\nmain = case S 42 (panic \"lazy\") of { S n _ -> n }");
      case sharedStrictOk of {
        Right compiled -> groundLocalInt "shared-haskell-v1 positional strict field keeps lazy sibling" (C.compiledTerm compiled) 42;
        Left err -> check ("shared-haskell-v1 positional strict field keeps lazy sibling: " ++ C.prettyError err) False
      };
      sharedStrictBang <- C.compileModulesWithPrelude NoImplicitPrelude M.empty "Example.hs"
        (source "data S a = S !Int a\nmain = case S (panic \"strict\") 42 of { S _ n -> n }");
      case sharedStrictBang of {
        Right compiled -> expectTermPanic "shared-haskell-v1 positional strict field forces strict argument" (C.compiledTerm compiled) "strict";
        Left err -> check ("shared-haskell-v1 positional strict field forces strict argument: " ++ C.prettyError err) False
      }
    };
    check "retired legacy marker is rejected for newtype"
      (isLeft (P.parseModule "Legacy.emlf" "-- mlf:syntax legacy-emlf-v1\nnewtype 1\n"));

    -- 6. Three-crate sealed .mlfci/.mlfco round-trip (CrateA -> CrateB -> CrateC)
    pBuiltin <- recursiveRight "prepare builtin prelude for PR 3 crates" Artifact.builtinPrelude;
    let {
      pBase = [("/builtin/prelude.mlfci", Artifact.objectInterface pBuiltin)];
      crateASrc = unlines
        [ "module CrateA (Age(..), StrictBox(..), StrictPair(..), Hidden, mkHidden) where"
        , "newtype Age = Age Int"
        , "data StrictBox a = StrictBox !a"
        , "data StrictPair a b = StrictPair !a b"
        , "newtype Hidden = Hidden Int"
        , "newtype Priv = Priv Int"
        , "mkHidden :: Int -> Hidden"
        , "mkHidden n = Hidden n"
        ];
      crateBSrc = unlines
        [ "module CrateB (Age(..), StrictBox(..), StrictPair(..)) where"
        , "import CrateA"
        ];
      crateCLazySrc = unlines
        [ "module Main where"
        , "import CrateB"
        , "myMap f [] = []"
        , "myMap f (x : xs) = f x : myMap f xs"
        , "main = let"
        , "  a = case panic \"bot\" of { Age _ -> 10 }"
        , "  b = case Age (panic \"bot\") of { Age _ -> 10 }"
        , "  c = seq (Age 1) 10"
        , "  d = seq (StrictPair (panic \"ok-whnf\")) 10"
        , "  xs = myMap StrictBox [2, panic \"unused\"]"
        , "  e = case xs of { (StrictBox n : _) -> n; _ -> 0 }"
        , "  in a + b + c + d + e"
        ];
      crateCNewtypeSeqPanicSrc = unlines
        [ "module Main where"
        , "import CrateB"
        , "main = seq (Age (panic \"cross-nt-bot\")) 1"
        ];
      crateCStrictPanicSrc = unlines
        [ "module Main where"
        , "import CrateB"
        , "main = case StrictBox (panic \"cross-strict-bot\") of { StrictBox _ -> 1 }"
        ]
    };
    modA <- recursiveRight "parse PR 3 CrateA" (parseMod "CrateA" crateASrc);
    builtA <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "crateA" "" [modA] pBase;
    rootA <- recursiveRight "compile PR 3 CrateA" (mapLeft C.prettyError builtA);
    let {
      objA = Session.rootObject rootA;
      ifaceA = Artifact.objectInterface objA;
      frontA = Artifact.crateFrontend ifaceA
    };
    check "CrateA MLFCI-7 exports only exported-ctor newtypes and strict fields (no Hidden/Priv leakage)"
      (length (Modules.frontendNewtypes frontA) == 1 &&
       length (Modules.frontendStrictFields frontA) == 2);
    textA <- recursiveRight "textual MLFCI-7 round-trip for PR 3 CrateA" (Artifact.decodeInterface (Artifact.encodeInterface ifaceA));
    check "PR 3 CrateA textual metadata round-trip matches" (Artifact.sameInterface ifaceA textA);
    wireAEncoded <- Storage.encode 3 [Structure.toStoredCrateInterfaceFields (Artifact.binaryInterfaceFields ifaceA)];
    wireA <- recursiveRight "wire encode PR 3 CrateA" wireAEncoded;
    readBackA <- Artifact.decodeInterfaceBytes wireA;
    admittedA <- recursiveRight "wire decode PR 3 CrateA" readBackA;
    check "PR 3 CrateA wire metadata round-trip matches" (Artifact.sameInterface ifaceA admittedA);
    modB <- recursiveRight "parse PR 3 CrateB" (parseMod "CrateB" crateBSrc);
    builtB <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "crateB" "" [modB] (("/crateA.mlfci", admittedA) : pBase);
    rootB <- recursiveRight "compile PR 3 CrateB" (mapLeft C.prettyError builtB);
    let { objB = Session.rootObject rootB; ifaceB = Artifact.objectInterface objB };
    let {
      crateCDeps = [("/crateB.mlfci", ifaceB), ("/crateA.mlfci", admittedA), ("/builtin/prelude.mlfci", Artifact.objectInterface pBuiltin)]
    };
    modCLazy <- recursiveRight "parse PR 3 CrateC lazy" (parseMod "Main" crateCLazySrc);
    builtCLazy <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "crateCLazy" "Main" [modCLazy] crateCDeps;
    rootCLazy <- recursiveRight "compile PR 3 CrateC lazy" (mapLeft C.prettyError builtCLazy);
    linkedCLazy <- recursiveRight "link PR 3 CrateC lazy"
      (Artifact.linkObjects [Session.rootObject rootCLazy, objB, objA, pBuiltin] "crateCLazy");
    groundLocalInt "3-crate sealed newtype bottom laws & strict WHNF/map" linkedCLazy 42;
    modCNtPanic <- recursiveRight "parse PR 3 CrateC newtype seq panic" (parseMod "Main" crateCNewtypeSeqPanicSrc);
    builtCNtPanic <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "crateCNtPanic" "Main" [modCNtPanic] crateCDeps;
    rootCNtPanic <- recursiveRight "compile PR 3 CrateC newtype seq panic" (mapLeft C.prettyError builtCNtPanic);
    linkedCNtPanic <- recursiveRight "link PR 3 CrateC newtype seq panic"
      (Artifact.linkObjects [Session.rootObject rootCNtPanic, objB, objA, pBuiltin] "crateCNtPanic");
    expectTermPanic "3-crate sealed seq (Age (panic)) diverges" linkedCNtPanic "cross-nt-bot";
    modCStrictPanic <- recursiveRight "parse PR 3 CrateC strict panic" (parseMod "Main" crateCStrictPanicSrc);
    builtCStrictPanic <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "crateCStrictPanic" "Main" [modCStrictPanic] crateCDeps;
    rootCStrictPanic <- recursiveRight "compile PR 3 CrateC strict panic" (mapLeft C.prettyError builtCStrictPanic);
    linkedCStrictPanic <- recursiveRight "link PR 3 CrateC strict panic"
      (Artifact.linkObjects [Session.rootObject rootCStrictPanic, objB, objA, pBuiltin] "crateCStrictPanic");
    expectTermPanic "3-crate sealed StrictBox (panic) diverges" linkedCStrictPanic "cross-strict-bot";

    -- 7. Persistent FileQueries incremental cache invalidation across data <-> newtype toggle (pattern-only consumer)
    let {
      toggleCacheDir = "/tmp/mlf-shared-frontend-pr3-newtype-cache";
      toggleDataSrc = unlines
        [ "module Main where"
        , "data ToggleN = ToggleMkN Int"
        , "f :: ToggleN -> Int"
        , "f x = case x of { ToggleMkN _ -> 42 }"
        , "main = f (panic \"toggle-bot\")"
        ];
      toggleNewtypeSrc = unlines
        [ "module Main where"
        , "newtype ToggleN = ToggleMkN Int"
        , "f :: ToggleN -> Int"
        , "f x = case x of { ToggleMkN _ -> 42 }"
        , "main = f (panic \"toggle-bot\")"
        ]
    };
    _ <- Query.cacheCommand ["/bin/rm", "-rf", toggleCacheDir];
    modToggleData1 <- recursiveRight "parse cache toggle data 1" (parseMod "Main" toggleDataSrc);
    builtToggleData1 <- Session.compileSourceRoot (Session.FileQueries toggleCacheDir) ImplicitPrelude "cacheToggle" "Main" [modToggleData1] pBase;
    rootToggleData1 <- recursiveRight "compile cache toggle data 1" (mapLeft C.prettyError builtToggleData1);
    linkedToggleData1 <- recursiveRight "link cache toggle data 1"
      (Artifact.linkObjects [Session.rootObject rootToggleData1, pBuiltin] "cacheToggle");
    expectTermPanic "persistent cache initial data ToggleN is strict" linkedToggleData1 "toggle-bot";
    modToggleNt <- recursiveRight "parse cache toggle newtype" (parseMod "Main" toggleNewtypeSrc);
    builtToggleNt <- Session.compileSourceRoot (Session.FileQueries toggleCacheDir) ImplicitPrelude "cacheToggle" "Main" [modToggleNt] pBase;
    rootToggleNt <- recursiveRight "compile cache toggle newtype" (mapLeft C.prettyError builtToggleNt);
    linkedToggleNt <- recursiveRight "link cache toggle newtype"
      (Artifact.linkObjects [Session.rootObject rootToggleNt, pBuiltin] "cacheToggle");
    groundLocalInt "persistent cache invalidates data -> newtype toggle" linkedToggleNt 42;
    modToggleData2 <- recursiveRight "parse cache toggle data 2" (parseMod "Main" toggleDataSrc);
    builtToggleData2 <- Session.compileSourceRoot (Session.FileQueries toggleCacheDir) ImplicitPrelude "cacheToggle" "Main" [modToggleData2] pBase;
    rootToggleData2 <- recursiveRight "compile cache toggle data 2" (mapLeft C.prettyError builtToggleData2);
    linkedToggleData2 <- recursiveRight "link cache toggle data 2"
      (Artifact.linkObjects [Session.rootObject rootToggleData2, pBuiltin] "cacheToggle");
    expectTermPanic "persistent cache invalidates newtype -> data toggle" linkedToggleData2 "toggle-bot";
    _ <- Query.cacheCommand ["/bin/rm", "-rf", toggleCacheDir];
    ioReturn ()
  };
  mlfWaveF2Pr4Checks :: IO ();
  mlfWaveF2Pr4Checks = let {
    parseMod name text = P.parseModule (name ++ ".emlf") (mlfHeader ++ text);
    compileWith mode mods body =
      C.compileModulesWithPrelude mode mods "Main.emlf" (mlfHeader ++ body);
    containsText needle haystack =
      let {
        nLen = stringLength needle;
        hLen = stringLength haystack;
        scan i =
          if i + nLen > hLen then False
          else if Lexer.textStartsAt haystack i needle then True
          else scan (i + 1)
      } in scan 0;
    expectTermPanic label term expected = do {
      state <- recursiveRight (label ++ " prepare") (Runtime.prepare False term);
      check label
        (case Runtime.evaluate (fst state) (Runtime.REnv M.empty) (X.erase term) of {
          Left message -> eqString expected "" || containsText expected message;
          Right _ -> False
        })
    };
    expectPanic label body expected = do {
      result <- compileWith ImplicitPrelude M.empty body;
      case result of {
        Left err -> check (label ++ " unexpected compile error: " ++ C.prettyError err) False;
        Right compiled -> expectTermPanic label (C.compiledTerm compiled) expected
      }
    };
    expectPhase label mode mods body wantPhase wantSub = do {
      result <- compileWith mode mods body;
      check label
        (case result of {
          Left err ->
            let {
              phaseOk = case (C.phase err, wantPhase) of {
                (Parsing, Parsing) -> True;
                (ModuleResolution, ModuleResolution) -> True;
                (Inference, Inference) -> True;
                _ -> False
              }
            } in phaseOk && (eqString wantSub "" || containsText wantSub (C.diagnostic err));
          Right _ -> False
        })
    }
  } in do {
    -- 1. Record declarations, selectors, construction, patterns, updates, and layout
    mlfScriptInt
      ("data Point = Point { px, py :: !Int, plabel :: String } deriving Eq\n" ++
       "data EmptyRec = EmptyRec {}\n" ++
       "p1 = Point { py = 10 * 2, px = 20 + 2, plabel = \"ok\" }\n" ++
       "p2 = Point 22 20 \"ok\"\n" ++
       "e = EmptyRec {}\n" ++
       "if p1 == p2 then case e of { EmptyRec {} -> px p1 + py p1 } else 0") 42;
    mlfScriptInt
      ("data Point = Point { px, py :: !Int, plabel :: String }\n" ++
       "p = Point { px = 42, py = 0 }\n" ++
       "px p") 42;
    expectPanic "record missing lazy field panics when demanded"
      ("data Point = Point { px :: !Int, plabel :: Int }\n" ++
       "p = Point { px = 1 }\n" ++
       "plabel p") "uninitialized record field";
    expectPhase "record missing strict field rejected at compile time" ImplicitPrelude M.empty
      "data Point = Point { px :: !Int, py :: Int }\nPoint { py = 1 }"
      ModuleResolution "missing strict record field";
    mlfScriptInt
      ("type MyInt = Int\n" ++
       "data Shape = Circle { sTag :: Int, sRad :: MyInt, sPoly :: forall a. a -> a }\n" ++
       "           | Rect   { sTag :: MyInt, sW, sH :: Int, sPoly :: forall b. b -> b }\n" ++
       "           | EmptyShape\n" ++
       "c = Circle { sTag = 10, sRad = 12, sPoly = \\x -> x }\n" ++
       "r = Rect { sTag = 20, sW = 3, sH = 4, sPoly = \\y -> y }\n" ++
       "sPoly c (sTag c + sRad c) + sPoly r (sTag r)") 42;
    expectPanic "selector panics on constructor lacking field"
      ("data Shape = Circle { sRad :: Int } | EmptyShape\n" ++
       "sRad EmptyShape") "is not present in constructor";
    mlfScriptInt
      ("data Mix = Rec { mx :: Int, my :: Int } | Plain Int\n" ++
       "r1 = Rec { mx = 1, my = 2 }\n" ++
       "r2 = r1 { mx = 40 }\n" ++
       "mx r2 + my r2") 42;
    expectPanic "record update panics on non-matching constructor without forcing RHS"
      ("data Mix = Rec { mx :: Int } | Plain Int\n" ++
       "case (Plain 1) { mx = panic \"unused-rhs\" } of { Rec n -> n; Plain n -> n }")
      "record update failed";

    -- 2. Newtype records (H2010 3.15.2 / 3.15.3)
    mlfScriptInt
      ("newtype Age = Age { unAge :: Int } deriving Eq\n" ++
       "a = Age { unAge = 40 }\n" ++
       "b = a { unAge = 42 }\n" ++
       "if a /= b && (case Age {} of { Age _ -> True }) && (case (panic \"bot\" :: Age) of { Age { unAge = _ } -> True }) && (case (panic \"bot\" :: Age) of { Age {} -> True }) then unAge ((panic \"bot2\" :: Age) { unAge = 42 }) else 0") 42;
    expectPanic "newtype Age {} diverges under seq"
      ("newtype Age = Age { unAge :: Int }\n" ++
       "seq (Age {}) 1") "uninitialized record field";
    expectPanic "newtype update with bottom RHS diverges under seq"
      ("newtype Age = Age { unAge :: Int }\n" ++
       "seq ((panic \"bot\" :: Age) { unAge = panic \"new-bot\" }) 1") "new-bot";

    -- 3. Polymorphic update, chaining, precedence, patterns, non-record C {}, and Layout.hs Explicit "record"
    mlfScriptInt
      ("data Box a b = Box { bval :: a, btag :: b }\n" ++
       "b1 :: Box Int Int\n" ++
       "b1 = Box { bval = 1, btag = 10 }\n" ++
       "b2 :: Box Bool Int\n" ++
       "b2 = b1 { bval = True } { btag = 42 }\n" ++
       "if bval b2 then btag b2 else 0") 42;
    mlfScriptInt
      ("data Point = Point { px :: Int, py :: Int }\n" ++
       "data Outer = Outer { oInner :: Point, oExtra :: Int }\n" ++
       "getX Point { px = x } = x\n" ++
       "p = Point { px = 1, py = 2 }\n" ++
       "o = Outer { oInner = p { px = 30 }, oExtra = 12 }\n" ++
       "a = getX p { px = 42 }\n" ++
       "b = case o of { Outer { oInner = Point { px = x }, oExtra = e } -> x + e }\n" ++
       "c = case p of { q@(Point { py = y }) -> px q + y }\n" ++
       "d = case (panic \"lazy-rec\" :: Point) of { ~(Point { px = _ }) -> 42 }\n" ++
       "if a == 42 && b == 42 && c == 3 && d == 42 then 42 else 0") 42;
    mlfScriptInt
      ("data Foo = Foo Int\n" ++
       "data Bar = Bar Int Int\n" ++
       "a = case Foo {} of { Foo {} -> 20 }\n" ++
       "b = case Bar 1 2 of { Bar {} -> 22 }\n" ++
       "a + b") 42;
    mlfScriptInt
      ("data Maybe a = Nothing | Just a\n" ++
       "data HKRec (f :: * -> *) a = HKRec { hkVal :: f a }\n" ++
       "r = HKRec { hkVal = Just 42 }\n" ++
       "case hkVal r of { Just n -> n; Nothing -> 0 }") 42;
    mlfScriptInt
      ("data PairR = PairR { ra :: Int, rb :: Int }\n" ++
       "p = PairR { ra = case 1 of\n" ++
       "              1 -> 40\n" ++
       "              _ -> 0, rb = 2 }\n" ++
       "ra p + rb p") 42;
    explicitBraceMod <- compileWith ImplicitPrelude M.empty
      ("module Main where {\n" ++
       "  f = a + b\n" ++
       "    where\n" ++
       "      a, b :: Int\n" ++
       "      a = 40\n" ++
       "      b = 2\n" ++
       "  ; main = f\n" ++
       "}");
    case explicitBraceMod of {
      Right compiled -> groundLocalInt "explicit module brace preserves comma in nested implicit where" (C.compiledTerm compiled) 42;
      Left err -> check ("explicit module brace + nested where: " ++ C.prettyError err) False
    };

    -- 4. Record negative cases & visibility isolation
    expectPhase "duplicate field in record constructor declaration rejected" ImplicitPrelude M.empty
      "data R = R { a :: Int, a :: Int }\n1" Parsing "duplicate record field";
    expectPhase "conflicting shared field types rejected" ImplicitPrelude M.empty
      "data R = A { x :: Int } | B { x :: Bool }\n1" ModuleResolution "conflicting types for record field";
    expectPhase "duplicate field across datatypes rejected" ImplicitPrelude M.empty
      "data R1 = R1 { x :: Int }\ndata R2 = R2 { x :: Int }\n1" ModuleResolution "duplicate declaration";
    expectPhase "field colliding with top-level value rejected" ImplicitPrelude M.empty
      "data R = R { x :: Int }\nx = 1\n1" ModuleResolution "duplicate declaration";
    expectPhase "duplicate field in record construction rejected" ImplicitPrelude M.empty
      "data R = R { a :: Int }\nR { a = 1, a = 2 }" Parsing "duplicate field";
    expectPhase "duplicate field in record pattern rejected" ImplicitPrelude M.empty
      "data R = R { a :: Int }\ncase R 1 of { R { a = x, a = y } -> x + y }" Parsing "duplicate field";
    expectPhase "empty record update rejected" ImplicitPrelude M.empty
      "data R = R { a :: Int }\nr = R 1\nr {}" Parsing "";
    expectPhase "record update mixing datatypes rejected" ImplicitPrelude M.empty
      "data R1 = R1 { a :: Int }\ndata R2 = R2 { b :: Int }\n(R1 1) { a = 2, b = 3 }"
      ModuleResolution "different datatypes";
    expectPhase "record update with disjoint constructors rejected" ImplicitPrelude M.empty
      "data R = A { a :: Int } | B { b :: Int }\n(A 1) { a = 2, b = 3 }"
      ModuleResolution "contains all updated fields";
    expectPhase "newtype record with strict bang rejected" ImplicitPrelude M.empty
      "newtype N = MkN { unN :: !Int }\n1" Parsing "strictness annotations are not allowed";
    expectPhase "newtype record with two fields rejected" ImplicitPrelude M.empty
      "newtype N = MkN { a :: Int, b :: Int }\n1" Parsing "exactly one field";
    expectPhase "newtype record with zero fields rejected" ImplicitPrelude M.empty
      "newtype N = MkN {}\n1" Parsing "exactly one field";
    let {
      qualMod = M.fromList compareString [("QRec", ("QRec.emlf", mlfHeader ++ "module QRec (R(..), mkR) where { data R = R { a :: Int }; mkR = R { a = 40 } }"))]
    };
    qualRecOk <- compileWith ImplicitPrelude qualMod
      "import qualified QRec as Q\nQ.a (Q.R { Q.a = 40 } { Q.a = 42 })";
    case qualRecOk of {
      Right compiled -> groundLocalInt "qualified record construct + chained update + selector" (C.compiledTerm compiled) 42;
      Left err -> check ("qualified record construct + update: " ++ C.prettyError err) False
    };
    qualVarUpd <- compileWith ImplicitPrelude qualMod
      "import qualified QRec as Q\nQ.a (Q.mkR { Q.a = 42 })";
    case qualVarUpd of {
      Right compiled -> groundLocalInt "qualified record variable update" (C.compiledTerm compiled) 42;
      Left err -> check ("qualified record variable update: " ++ C.prettyError err) False
    };
    expectPhase "qualified + unqualified duplicate field in construct rejected" ImplicitPrelude qualMod
      "import QRec\nR { a = 1, QRec.a = 2 }" ModuleResolution "duplicate field";
    expectPhase "qualified + unqualified duplicate field in update rejected" ImplicitPrelude qualMod
      "import QRec\n(R 1) { a = 2, QRec.a = 3 }" ModuleResolution "duplicate field";
    expectPhase "qualified + unqualified duplicate field in pattern rejected" ImplicitPrelude qualMod
      "import QRec\ncase R 1 of { R { a = x, QRec.a = y } -> x + y }" ModuleResolution "duplicate field";
    check "shared-haskell-v1 rejects record expressions and patterns"
      (reject "data R = R Int\nmain = R { a = 1 }" &&
       reject "data R = R Int\nf (R { a = x }) = x\nmain = 1" &&
       reject "data R = R Int\nmain = (R 1) { a = 2 }");

    -- 5. Class default methods (H2010 4.3.1)
    mlfScriptInt
      ("class Greet a where\n" ++
       "  greet :: a -> Int\n" ++
       "  greet _ = 40\n" ++
       "  greet2 :: a -> Int\n" ++
       "  greet2 x = greet x + 2\n" ++
       "instance Greet Int where {}\n" ++
       "instance Greet Bool where\n" ++
       "  greet _ = 10\n" ++
       "if greet2 (0 :: Int) == 42 && greet2 True == 12 then 42 else 0") 42;
    mlfScriptInt
      ("class MyEq a where\n" ++
       "  myEq, myNeq :: a -> a -> Bool\n" ++
       "  myEq x y = if myNeq x y then False else True\n" ++
       "  myNeq x y = if myEq x y then False else True\n" ++
       "instance MyEq Int where\n" ++
       "  myEq = (==)\n" ++
       "instance MyEq Bool where\n" ++
       "  myNeq a b = a /= b\n" ++
       "if myNeq (1 :: Int) 2 && myEq True True && (myEq (1 :: Int) 2 == False) then 42 else 0") 42;
    mlfScriptInt
      ("class Eq a => Tagged a where\n" ++
       "  tag :: a -> Int\n" ++
       "  sameTag :: a -> a -> Bool\n" ++
       "  sameTag x y = x == y && tag x == tag y\n" ++
       "instance Tagged Int where\n" ++
       "  tag n = n + 1\n" ++
       "if sameTag (5 :: Int) 5 && (sameTag (5 :: Int) 6 == False) then 42 else 0") 42;
    mlfScriptInt
      ("class Combine a where\n" ++
       "  combine :: forall b. a -> b -> a\n" ++
       "  combine x _ = x\n" ++
       "instance Combine Int where {}\n" ++
       "combine (42 :: Int) (\"ok\" :: String)") 42;
    mlfScriptInt
      ("class Eq a => OpClass a where\n" ++
       "  infixl 6 <+>\n" ++
       "  (<+>) :: a -> a -> a\n" ++
       "  x <+> y = x\n" ++
       "  step :: a -> a -> a\n" ++
       "  step x y\n" ++
       "    | x == y = x <+> y\n" ++
       "    | otherwise = bonus\n" ++
       "    where bonus = x <+> y <+> x\n" ++
       "instance OpClass Int where\n" ++
       "  x <+> y = x + y\n" ++
       "instance OpClass Bool where {}\n" ++
       "if True <+> False then step (14 :: Int) 14 + step (4 :: Int) 6 else 0") 42;
    mlfScriptInt
      ("class HasWrap (f :: * -> *) where\n" ++
       "  wrap :: forall a. a -> f a\n" ++
       "  wrapInt :: Int -> f Int\n" ++
       "  wrapInt n = wrap n\n" ++
       "data Box a = Box a\n" ++
       "instance HasWrap Box where\n" ++
       "  wrap = Box\n" ++
       "case wrapInt 42 of { Box n -> n }") 42;
    mlfScriptInt
      ("class MultiC a b where\n" ++
       "  combine2 :: a -> b -> Int\n" ++
       "  combine2 _ _ = 42\n" ++
       "instance MultiC Int Bool where {}\n" ++
       "combine2 (1 :: Int) True") 42;
    mlfScriptInt
      ("class TraceC a where\n" ++
       "  traceVal :: HasCallStack => a -> Int\n" ++
       "  traceVal _ = 42\n" ++
       "instance TraceC Int where {}\n" ++
       "traceVal (1 :: Int)") 42;
    noPrelDef <- compileWith NoImplicitPrelude M.empty
      ("class Only a where\n" ++
       "  pick :: a -> a\n" ++
       "  pick x = x\n" ++
       "data Unit1 = Unit1\n" ++
       "instance Only Unit1 where {}\n" ++
       "case pick Unit1 of { Unit1 -> 42 }");
    case noPrelDef of {
      Right compiled -> groundLocalInt "NoImplicitPrelude class default method" (C.compiledTerm compiled) 42;
      Left err -> check ("NoImplicitPrelude class default method: " ++ C.prettyError err) False
    };
    expectPhase "class default for undeclared method rejected" ImplicitPrelude M.empty
      "class C a where { m :: a -> Int; ghost x = 1 }\n1" Parsing "undeclared method";
    expectPhase "duplicate class default method rejected" ImplicitPrelude M.empty
      "class C a where { m :: a -> Int; m x = 1; n :: a -> Int; m x = 2 }\n1" Parsing "";
    expectPhase "missing non-default method still rejected" ImplicitPrelude M.empty
      "class C a where { req :: a -> Int; opt :: a -> Int; opt _ = 1 }\ninstance C Int where {}\nopt (1 :: Int)"
      Inference "missing";
    check "shared-haskell-v1 rejects class default methods"
      (reject "class C a where { m :: a -> Int; m x = 1 }\nmain = 1");

    -- 6. Three-crate sealed .mlfci/.mlfco round-trip (records + visibility + partial/abstract class defaults)
    pBuiltin <- recursiveRight "prepare builtin prelude for PR 4 crates" Artifact.builtinPrelude;
    let {
      pBase = [("/builtin/prelude.mlfci", Artifact.objectInterface pBuiltin)];
      crateASrc = unlines
        [ "module CrateA (Rec(..), HiddenCtor(hf), mkHC, OnlyCtor(OC), NRec(unNR), mkNR, Score(baseScore), useScore, AutoC, useAuto) where"
        , "data Rec = R1 { rf1 :: !Int, rf2 :: Int } | R2 { rf1 :: !Int, rg :: Bool } | RPlain Int"
        , "data HiddenCtor = HC { hf :: !Int, hl :: Int }"
        , "mkHC :: Int -> Int -> HiddenCtor"
        , "mkHC a b = HC a b"
        , "data OnlyCtor = OC { ocf :: Int }"
        , "newtype NRec = MkNR { unNR :: Int }"
        , "mkNR :: Int -> NRec"
        , "mkNR n = MkNR n"
        , "data PrivRec = PrivRec { pf :: Int }"
        , "class Score a where"
        , "  baseScore :: a -> Int"
        , "  bonusScore :: a -> Int"
        , "  bonusScore x = baseScore x + 10"
        , "useScore :: forall a. Score a => a -> Int"
        , "useScore x = bonusScore x"
        , "class AutoC a where"
        , "  autoVal :: a -> Int"
        , "  autoVal _ = 12"
        , "useAuto :: forall a. AutoC a => a -> Int"
        , "useAuto x = autoVal x"
        , "class PrivC a where"
        , "  pv :: a -> Int"
        , "  pv _ = 1"
        ];
      crateBSrc = unlines
        [ "module CrateB (Rec(..), HiddenCtor(hf), mkHC, OnlyCtor(OC), NRec(unNR), mkNR, Score(baseScore), useScore, AutoC, useAuto) where"
        , "import CrateA"
        ];
      crateCMainSrc = unlines
        [ "module Main where"
        , "import CrateB"
        , "instance Score Int where"
        , "  baseScore n = n"
        , "instance AutoC Int where {}"
        , "main = let"
        , "  r = R1 { rf1 = 5, rf2 = 1 }"
        , "  r' = r { rf1 = 10 }"
        , "  h = (mkHC 1 2) { hf = 5 }"
        , "  ocOk = case OC {} of { OC {} -> 5 }"
        , "  nr = unNR ((panic \"bot\" :: NRec) { unNR = 10 })"
        , "  sc = useScore (0 :: Int)"
        , "  au = useAuto (0 :: Int)"
        , "  in rf1 r' + hf h + ocOk + nr + sc + au - 10"
        ];
      crateCStrictUpdatePanicSrc = unlines
        [ "module Main where"
        , "import CrateB"
        , "main = hf ((mkHC 1 2) { hf = panic \"cross-rec-strict\" })"
        ];
      crateCOnlyCtorFieldRejectedSrc = unlines
        [ "module Main where"
        , "import CrateB"
        , "main = OC { ocf = 1 }"
        ]
    };
    modA <- recursiveRight "parse PR 4 CrateA" (parseMod "CrateA" crateASrc);
    builtA <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "crateA4" "" [modA] pBase;
    rootA <- recursiveRight "compile PR 4 CrateA" (mapLeft C.prettyError builtA);
    let {
      objA = Session.rootObject rootA;
      ifaceA = Artifact.objectInterface objA;
      frontA = Artifact.crateFrontend ifaceA
    };
    check "CrateA MLFCI-7 exports exact visible records, stricts, newtypes, and class defaults (no PrivRec/PrivC leakage)"
      (length (Modules.frontendRecords frontA) == 5 &&
       length (Modules.frontendClassDefaults frontA) == 2 &&
       length (Modules.frontendNewtypes frontA) == 1 &&
       length (Modules.frontendStrictFields frontA) == 3);
    textA <- recursiveRight "textual MLFCI-7 round-trip for PR 4 CrateA" (Artifact.decodeInterface (Artifact.encodeInterface ifaceA));
    check "PR 4 CrateA textual metadata round-trip matches" (Artifact.sameInterface ifaceA textA);
    wireAEncoded <- Storage.encode 3 [Structure.toStoredCrateInterfaceFields (Artifact.binaryInterfaceFields ifaceA)];
    wireA <- recursiveRight "wire encode PR 4 CrateA" wireAEncoded;
    readBackA <- Artifact.decodeInterfaceBytes wireA;
    admittedA <- recursiveRight "wire decode PR 4 CrateA" readBackA;
    check "PR 4 CrateA wire metadata round-trip matches" (Artifact.sameInterface ifaceA admittedA);
    modB <- recursiveRight "parse PR 4 CrateB" (parseMod "CrateB" crateBSrc);
    builtB <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "crateB4" "" [modB] (("/crateA4.mlfci", admittedA) : pBase);
    rootB <- recursiveRight "compile PR 4 CrateB" (mapLeft C.prettyError builtB);
    let { objB = Session.rootObject rootB; ifaceB = Artifact.objectInterface objB };
    let {
      crateCDeps = [("/crateB4.mlfci", ifaceB), ("/crateA4.mlfci", admittedA), ("/builtin/prelude.mlfci", Artifact.objectInterface pBuiltin)]
    };
    modCMain <- recursiveRight "parse PR 4 CrateC main" (parseMod "Main" crateCMainSrc);
    builtCMain <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "crateC4Main" "Main" [modCMain] crateCDeps;
    rootCMain <- recursiveRight "compile PR 4 CrateC main" (mapLeft C.prettyError builtCMain);
    linkedCMain <- recursiveRight "link PR 4 CrateC main"
      (Artifact.linkObjects [Session.rootObject rootCMain, objB, objA, pBuiltin] "crateC4Main");
    groundLocalInt "3-crate sealed records + hidden-ctor update + abstract/partial class defaults" linkedCMain 42;
    modCPanic <- recursiveRight "parse PR 4 CrateC strict hidden-ctor update panic" (parseMod "Main" crateCStrictUpdatePanicSrc);
    builtCPanic <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "crateC4Panic" "Main" [modCPanic] crateCDeps;
    rootCPanic <- recursiveRight "compile PR 4 CrateC strict hidden-ctor update panic" (mapLeft C.prettyError builtCPanic);
    linkedCPanic <- recursiveRight "link PR 4 CrateC strict hidden-ctor update panic"
      (Artifact.linkObjects [Session.rootObject rootCPanic, objB, objA, pBuiltin] "crateC4Panic");
    expectTermPanic "3-crate sealed hidden-ctor strict update forces !T" linkedCPanic "cross-rec-strict";
    modCReject <- recursiveRight "parse PR 4 CrateC OnlyCtor unexported field" (parseMod "Main" crateCOnlyCtorFieldRejectedSrc);
    builtCReject <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "crateC4Reject" "Main" [modCReject] crateCDeps;
    check "3-crate sealed R(OC) rejects unexported field in OC { ocf = 1 }"
      (case builtCReject of {
        Left err -> case C.phase err of { ModuleResolution -> True; _ -> False };
        Right _ -> False
      })
  };
  mlfCrossCratePolymorphicBoxChecks :: IO ();
  mlfCrossCratePolymorphicBoxChecks = let {
    parseMod name text = P.parseModule (name ++ ".emlf") (mlfHeader ++ text);
    containsText needle haystack =
      let {
        nLen = stringLength needle;
        hLen = stringLength haystack;
        scan i =
          if i + nLen > hLen then False
          else if Lexer.textStartsAt haystack i needle then True
          else scan (i + 1)
      } in scan 0;
    polyProviderSrc = unlines
      [ "module PolyBox (Box(..), boxed) where"
      , "data Box a = Box a"
      , "boxed = Box (\\x -> x) :: Box (forall a. a -> a)"
      ];
    monoProviderSrc = unlines
      [ "module PolyBox (Box(..), boxed) where"
      , "data Box a = Box a"
      , "boxed = Box (\\x -> x) :: Box (Int -> Int)"
      ];
    consumerTrueSrc = unlines
      [ "module Main (main) where"
      , "import PolyBox (Box(..), boxed)"
      , "main = case boxed of"
      , "  Box f -> f 42 + (if f True then 17 else 9)"
      ];
    consumerFalseSrc = unlines
      [ "module Main (main) where"
      , "import PolyBox (Box(..), boxed)"
      , "main = case boxed of"
      , "  Box f -> f 42 + (if f False then 17 else 9)"
      ];
    consumerIntOnlySrc = unlines
      [ "module Main (main) where"
      , "import PolyBox (Box(..), boxed)"
      , "main = case boxed of"
      , "  Box f -> f 42"
      ]
  } in do {
    builtin <- recursiveRight "builtin dependency for cross-crate polymorphic Box" Artifact.builtinPrelude;
    let { baseDeps = [("/builtin/prelude.mlfci", Artifact.objectInterface builtin)] };
    polyMod <- recursiveRight "parse polymorphic PolyBox producer" (parseMod "PolyBox" polyProviderSrc);
    polyBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "polybox-poly" "" [polyMod] baseDeps;
    polyRoot <- recursiveRight "compile polymorphic PolyBox producer" (mapLeft C.prettyError polyBuilt);
    let { polyObj = Session.rootObject polyRoot; polyIface = Artifact.objectInterface polyObj };
    polyText <- recursiveRight "textual .mlfci round-trip for polymorphic PolyBox"
      (Artifact.decodeInterface (Artifact.encodeInterface polyIface));
    check "polymorphic PolyBox textual interface round-trip matches" (Artifact.sameInterface polyIface polyText);
    polyWireEncoded <- Storage.encode 3 [Structure.toStoredCrateInterfaceFields (Artifact.binaryInterfaceFields polyIface)];
    polyWire <- recursiveRight "wire encode polymorphic PolyBox interface" polyWireEncoded;
    polyReadBack <- Artifact.decodeInterfaceBytes polyWire;
    admittedPoly <- recursiveRight "wire decode polymorphic PolyBox interface" polyReadBack;
    check "polymorphic PolyBox wire interface round-trip matches" (Artifact.sameInterface polyIface admittedPoly);
    let { polyDeps = ("/polybox-poly.mlfci", admittedPoly) : baseDeps };
    modTrue <- recursiveRight "parse dual-use Box consumer (True)" (parseMod "Main" consumerTrueSrc);
    builtTrue <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "box-consumer-true" "Main" [modTrue] polyDeps;
    rootTrue <- recursiveRight "compile dual-use Box consumer (True)" (mapLeft C.prettyError builtTrue);
    linkedTrue <- recursiveRight "link dual-use Box consumer (True)"
      (Artifact.linkObjects [Session.rootObject rootTrue, polyObj, builtin] "box-consumer-true");
    groundLocalInt "cross-crate Box (forall a. a -> a) Int+Bool True" linkedTrue 59;
    modFalse <- recursiveRight "parse dual-use Box consumer (False)" (parseMod "Main" consumerFalseSrc);
    builtFalse <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "box-consumer-false" "Main" [modFalse] polyDeps;
    rootFalse <- recursiveRight "compile dual-use Box consumer (False)" (mapLeft C.prettyError builtFalse);
    linkedFalse <- recursiveRight "link dual-use Box consumer (False)"
      (Artifact.linkObjects [Session.rootObject rootFalse, polyObj, builtin] "box-consumer-false");
    groundLocalInt "cross-crate Box (forall a. a -> a) Int+Bool False" linkedFalse 51;
    monoMod <- recursiveRight "parse monomorphic PolyBox producer" (parseMod "PolyBox" monoProviderSrc);
    monoBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "polybox-mono" "" [monoMod] baseDeps;
    monoRoot <- recursiveRight "compile monomorphic PolyBox producer" (mapLeft C.prettyError monoBuilt);
    let { monoObj = Session.rootObject monoRoot; monoIface = Artifact.objectInterface monoObj };
    monoWireEncoded <- Storage.encode 3 [Structure.toStoredCrateInterfaceFields (Artifact.binaryInterfaceFields monoIface)];
    monoWire <- recursiveRight "wire encode monomorphic PolyBox interface" monoWireEncoded;
    monoReadBack <- Artifact.decodeInterfaceBytes monoWire;
    admittedMono <- recursiveRight "wire decode monomorphic PolyBox interface" monoReadBack;
    check "monomorphic PolyBox wire interface round-trip matches" (Artifact.sameInterface monoIface admittedMono);
    let { monoDeps = ("/polybox-mono.mlfci", admittedMono) : baseDeps };
    modIntOnly <- recursiveRight "parse Int-only Box consumer" (parseMod "Main" consumerIntOnlySrc);
    builtIntOnly <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "box-consumer-int" "Main" [modIntOnly] monoDeps;
    rootIntOnly <- recursiveRight "compile Int-only Box consumer" (mapLeft C.prettyError builtIntOnly);
    linkedIntOnly <- recursiveRight "link Int-only Box consumer"
      (Artifact.linkObjects [Session.rootObject rootIntOnly, monoObj, builtin] "box-consumer-int");
    groundLocalInt "cross-crate monomorphic Box (Int -> Int) Int-only" linkedIntOnly 42;
    builtRejected <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "box-consumer-rejected" "Main" [modTrue] monoDeps;
    check "monomorphic Box (Int -> Int) rejects dual-use Int+Bool consumer at Inference"
      (case builtRejected of {
        Left (CompileError Inference message) ->
          containsText "Bool" message && containsText "Int" message;
        _ -> False
      })
  };
  mlfCrossPackageAndGuardDiagnosticChecks :: IO ();
  mlfCrossPackageAndGuardDiagnosticChecks = let {
    parseMod name text = P.parseModule (name ++ ".emlf") (mlfHeader ++ text);
    repeatText n chunk = let {
      go k acc = if k <= 0 then acc else let { next = chunk : acc } in seq next (go (k - 1) next)
    } in concatStringList (go n []);
    containsText needle haystack = let {
      nLen = stringLength needle;
      hLen = stringLength haystack;
      scan i =
        if i + nLen > hLen then False
        else if Lexer.textStartsAt haystack i needle then True
        else scan (i + 1)
    } in scan 0;
    eqMaybeString a b = case (a, b) of {
      (Nothing, Nothing) -> True;
      (Just x, Just y) -> eqString x y;
      _ -> False
    };
    roundTrips sample =
      eqMaybeString (NameEncoding.decodeCompactName (NameEncoding.compactName sample)) (Just sample);
    expectParseDiag label src want forbid =
      case P.parseModule "Main.emlf" (mlfHeader ++ src) of {
        Left msg ->
          check (label ++ " (" ++ msg ++ ")")
            (containsText want msg && (eqString forbid "" || not (containsText forbid msg)));
        Right _ -> check (label ++ " unexpectedly parsed") False
      };
    longZ = repeatText 4000 "z";
    longColon = repeatText 4000 ":";
    localShapedName = "Module_c1_p_1z3azM1z3azT4z3azdata0z3az";
    gateSrc = concatStrings [
      "module Gate (Choice(Open), sample) where\n",
      "data Choice = Open Int | Hidden Int\n",
      "sample :: Choice\n",
      "sample = Open 42\n"
    ];
    bridgeSrc = concatStrings [
      "module Bridge (Choice(Open), bridgeSample) where\n",
      "import Gate (Choice(Open), sample)\n",
      "bridgeSample :: Choice\n",
      "bridgeSample = sample\n"
    ];
    partialConsumerSrc = concatStrings [
      "module Main (main) where\n",
      "import Gate\n",
      "main :: Int\n",
      "main = case Gate.sample of\n",
      "  Open n -> n\n"
    ];
    transitiveConsumerSrc = concatStrings [
      "module Main (main) where\n",
      "import Bridge\n",
      "main :: Int\n",
      "main = case Bridge.bridgeSample of\n",
      "  Open n -> n\n"
    ]
  } in do {
    -- 1. NameEncoding.decodeCompactName exact round-trips, canonical rejections,
    --    and O(1)-stack tail-recursive decoding on long escaped inputs.
    check "decodeCompactName round-trips ASCII, z, colons, symbols, Unicode and long escapes"
      (all roundTrips
        ["", "Gate", "zero", "zz", "4:Gate6:Hidden11:constructor6:Choice",
         "a_b-c.d/0", "\0", "λ😀", longZ, longColon]);
    check "decodeCompactName rejects malformed and non-canonical escapes"
      (all (\bad -> case NameEncoding.decodeCompactName bad of { Nothing -> True; Just _ -> False })
        ["z", "z00z", "z61z", "z7az", "zd800z", "z110000z", "foo_bar", "z3AZ", "z1234567z"]);

    -- 2. Crate.unpackEntityQuad decodes exactly four canonical length-prefixed fields
    --    without recursion over frame counts.
    check "unpackEntityQuad decodes canonical four-field entity"
      (case Crate.unpackEntityQuad "4:Gate6:Hidden11:constructor6:Choice" of {
        Just (o, n, t, a) ->
          eqString o "Gate" && eqString n "Hidden" && eqString t "constructor" && eqString a "Choice";
        Nothing -> False
      });
    check "unpackEntityQuad rejects malformed, leading-zero, and excess-frame inputs"
      (all (\bad -> case Crate.unpackEntityQuad bad of { Nothing -> True; Just _ -> False })
        ["", "1:a", "1:a1:b1:c", "1:a1:b1:c0:0:", "01:a1:b1:c0:", "4:ab", repeatText 2000 "0:"]);

    -- 3. Standalone local scripts and unmapped identifiers are never rewritten by text shape.
    check "displayNames leaves mangled-shaped text unchanged when absent from display table"
      (eqString (Modules.displayNames M.empty localShapedName) localShapedName);
    localShaped <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "data " ++ localShapedName ++ " = K\nK");
    case localShaped of {
      Left err -> check ("local mangled-shaped datatype failed: " ++ C.prettyError err) False;
      Right compiled ->
        check ("local mangled-shaped datatype keeps exact source name (got " ++ C.sourceType compiled ++ ")")
          (eqString localShapedName (C.sourceType compiled))
    };
    localPartial <- C.compileModulesWithPrelude ImplicitPrelude M.empty "script.emlf"
      (mlfHeader ++ "data Local = A | B\ncase A of { A -> 1 }");
    check "local non-exhaustive case reports bare local constructor name"
      (case localPartial of {
        Left (CompileError Inference message) ->
          containsText "non-exhaustive case; missing: B" message &&
          not (containsText "Module_c1_" message);
        _ -> False
      });

    -- The file driver rejects an unnamed non-entry before preparation. Exercise
    -- preparation itself through the parsed-source API, with no library entry.
    script <- recursiveRight "parse library body" (P.parseInlineModule "Library.emlf" "42\n");
    libraryBody <- Session.compileSourceRoot Session.MemoryQueries NoImplicitPrelude
      "library-expression/0.1.0/library" "" [script] [];
    check "a parsed non-entry body cannot be discarded"
      (case libraryBody of {
        Left (CompileError ModuleResolution message) ->
          eqString message "imported module contains a top-level expression: <script>";
        _ -> False
      });

    -- 4. End-to-end direct and transitive cross-package unexported constructor diagnostics,
    --    backed strictly by admitted dependency interface metadata.
    builtin <- recursiveRight "builtin dependency for cross-package diagnostic test" Artifact.builtinPrelude;
    let { baseDeps = [("/builtin/prelude.mlfci", Artifact.objectInterface builtin)] };
    gateMod <- recursiveRight "parse Gate producer" (parseMod "Gate" gateSrc);
    gateBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "diag-gate/0.1.0/library" "" [gateMod] baseDeps;
    gateRoot <- recursiveRight "compile Gate producer" (mapLeft C.prettyError gateBuilt);
    let { gateIface = Artifact.objectInterface (Session.rootObject gateRoot);
          gateDeps = ("/diag-gate.mlfci", gateIface) : baseDeps };
    consumerMod <- recursiveRight "parse partial Gate consumer" (parseMod "Main" partialConsumerSrc);
    consumerBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "diag-consumer" "Main" [consumerMod] gateDeps;
    check "cross-package non-exhaustive case displays Gate.Hidden without mangled Module_c1_ leakage"
      (case consumerBuilt of {
        Left (CompileError Inference message) ->
          containsText "non-exhaustive case; missing: Gate.Hidden" message &&
          not (containsText "Module_c1_" message);
        _ -> False
      });
    bridgeMod <- recursiveRight "parse Bridge re-exporter" (parseMod "Bridge" bridgeSrc);
    bridgeBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "diag-bridge/0.1.0/library" "" [bridgeMod] gateDeps;
    bridgeRoot <- recursiveRight "compile Bridge re-exporter" (mapLeft C.prettyError bridgeBuilt);
    let { bridgeIface = Artifact.objectInterface (Session.rootObject bridgeRoot);
          bridgeDeps = ("/diag-bridge.mlfci", bridgeIface) : gateDeps };
    transitiveMod <- recursiveRight "parse transitive Gate consumer" (parseMod "Main" transitiveConsumerSrc);
    transitiveBuilt <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "diag-transitive" "Main" [transitiveMod] bridgeDeps;
    check "transitive cross-package non-exhaustive case displays Gate.Hidden without mangled leakage"
      (case transitiveBuilt of {
        Left (CompileError Inference message) ->
          containsText "non-exhaustive case; missing: Gate.Hidden" message &&
          not (containsText "Module_c1_" message);
        _ -> False
      });
    let {
      gateId = "diag-gate/0.1.0/library";
      validDtName = Artifact.definitionName gateId (Modules.Entity "Gate" "Valid" Modules.Datatype);
      goodCtorName = Artifact.definitionName gateId (Modules.Entity "Gate" "Good" (Modules.Constructor "Valid"));
      badParentCtorName = Artifact.definitionName gateId (Modules.Entity "Gate" "BadParent" (Modules.Constructor "Other"));
      badOwnerCtorName = Artifact.definitionName gateId (Modules.Entity "OtherMod" "BadOwner" (Modules.Constructor "Valid"));
      forgedValueDt = DataDecl
        "Module_c1_diagz2dzgatez2fz0z2ez1z2ez0z2fzlibrary_4z3azGate4z3azFake5z3azvalue0z3az"
        [] [ConstructorDecl
          "Module_c1_diagz2dzgatez2fz0z2ez1z2ez0z2fzlibrary_4z3azGate4z3azFake11z3azconstructor5z3azOther"
          []];
      mixedDt = DataDecl validDtName []
        [ConstructorDecl goodCtorName [],
         ConstructorDecl badParentCtorName [],
         ConstructorDecl badOwnerCtorName []];
      forgedIface = case gateIface of {
        Artifact.CrateInterface cid deps mods exps reach ds cs insts imps binds entry mode stricts fe ->
          Artifact.CrateInterface cid deps mods exps reach (forgedValueDt : mixedDt : ds) cs insts imps binds entry mode stricts fe
      };
      forgedMap = Crate.hiddenInterfaceDisplayNames [("/forged.mlfci", forgedIface)]
    };
    check "hiddenInterfaceDisplayNames accepts matching declarations and rejects invalid role, parent, or owner"
      (isNothing (M.lookup compareString (Data.datatypeName forgedValueDt) forgedMap) &&
       all (\c -> isNothing (M.lookup compareString (Data.constructorName c) forgedMap))
         (Data.datatypeConstructors forgedValueDt) &&
       eqMaybeString (M.lookup compareString validDtName forgedMap) (Just "Gate.Valid") &&
       eqMaybeString (M.lookup compareString goodCtorName forgedMap) (Just "Gate.Good") &&
       isNothing (M.lookup compareString badParentCtorName forgedMap) &&
       isNothing (M.lookup compareString badOwnerCtorName forgedMap));

    -- 5. Clear mlf-haskell-v1 guard parse diagnostics (replacing 'expected False')
    --    while preserving deeper parse errors and exact positions unchanged.
    expectParseDiag "missing pattern guard source reports expected expression after <-"
      "f x | Just y <- = 1"
      "unexpected =; expected expression after <- in pattern guard"
      "expected False";
    expectParseDiag "trailing comma in guard reports expected guard qualifier after comma"
      "f x | Just y <- x, = 1"
      "unexpected =; expected guard qualifier after comma"
      "expected False";
    expectParseDiag "empty guard after bar reports expected guard qualifier after |"
      "f x | = 1"
      "unexpected =; expected guard qualifier after |"
      "expected False";
    expectParseDiag "missing guarded equation body reports expected expression after ="
      "f x | True ="
      "expected expression after = in guarded branch"
      "expected False";
    expectParseDiag "missing pattern guard source in case reports expected expression after <-"
      "f x = case x of\n  Just y | Just z <- -> y\n"
      "unexpected ->; expected expression after <- in pattern guard"
      "expected False";
    expectParseDiag "deeper syntax error inside pattern guard source preserves location and inner expectation"
      "f x | Just y <- (1 + 2 = y"
      "Main.emlf:2:24: unexpected =; expected )"
      "expression after <- in pattern guard"
  };
  sharedWhereAndLetPatternChecks :: IO ();
  sharedWhereAndLetPatternChecks = let {
    sharedInt label body expected = checkIO label (evaluatesInt body expected);
    sharedFail label body expected = checkIO label (failsWith body expected);
    sharedRejected label phase body = do {
      result <- C.compile "Example.hs" (source body);
      check label (case result of {
        Left (CompileError actual _) -> eqString (C.prettyPhase actual) phase;
        Right _ -> False
      })
    };
    countVarRefs target expression = case expression of {
      SVar name -> if eqString name target then 1 else 0;
      SCallSite _ _ inner -> countVarRefs target inner;
      SLam _ _ inner -> countVarRefs target inner;
      SApp f a -> countVarRefs target f + countVarRefs target a;
      SLet _ rhs body -> countVarRefs target rhs + countVarRefs target body;
      SLetRec defs body ->
        foldr (\(_, _, rhs) acc -> countVarRefs target rhs + acc) (countVarRefs target body) defs;
      SCase scrut branches ->
        foldr (\(SAlternative _ rhs) acc -> countVarRefs target rhs + acc) (countVarRefs target scrut) branches;
      SAnn inner _ -> countVarRefs target inner;
      SSignature inner _ -> countVarRefs target inner;
      SEquations rows -> foldr (\(_, rhs) acc -> countVarRefs target rhs + acc) 0 rows;
      SSharedBind _ a b c d ->
        countVarRefs target a + countVarRefs target b + countVarRefs target c + countVarRefs target d;
      _ -> 0
    };
    sharedModuleRefs target body = case parse body of {
      Right (SourceModule _ _ _ _ _ _ _ values _ _ _) ->
        Just (foldr (\(_, _, rhs) acc -> countVarRefs target rhs + acc) 0 values);
      Left _ -> Nothing
    }
  } in do {
    -- 1. Function-level and instance-level where in shared-haskell-v1 (braced & layout).
    sharedInt "shared where braced helpers"
      "f x = y where { y = twice x; twice a = a + a }\nmain = f 21" 42;
    sharedInt "shared where layout helpers and local signature"
      "f x = y\n  where\n    y :: Int\n    y = twice x\n    twice a = a + a\nmain = f 21" 42;
    sharedInt "shared where nested layout"
      "f x = a\n  where\n    a = b\n      where\n        b = x + 1\nmain = f 41" 42;
    sharedInt "shared where mutual recursion"
      "f n = yes n\n  where\n    yes k = if k == 0 then 42 else no (k - 1)\n    no k = yes k\nmain = f 2" 42;
    sharedInt "shared where per-equation scope"
      "f True = y where { y = 2 }\nf False = y where { y = 40 }\nmain = f True + f False" 42;
    sharedInt "shared where closes implicit case"
      "y = 40\nf b = case b of\n  True -> y\n  False -> y\n  where\n    y = 2\nmain = f True + f False" 4;
    sharedInt "shared where after explicit braced case"
      "y = 40\nf b = case b of { True -> y; False -> y } where { y = 2 }\nmain = f True + f False" 4;
    sharedInt "shared where closes implicit case inside do"
      "y = 40\nf b = do\n  a <- [1]\n  case b of\n    True -> [a + y]\n    False -> [a + y]\n  where\n    y = 2\nmain = case f True of { [n] -> n; _ -> 0 }" 3;
    sharedInt "shared where closes do inside case when aligned with case"
      "y = 40\nf b = case b of\n  True -> [y]\n  False -> do\n    a <- [1]\n    [a + y]\n  where\n    y = 2\nmain = case f True of { [n] -> n; _ -> 0 }" 2;
    sharedInt "shared where closes implicit do"
      "f n = do\n  let k = 2\n  [y + k]\n  where\n    y = n\nmain = case f 40 of { [v] -> v; _ -> 0 }" 42;
    sharedInt "shared semicolon clears inner let mark before outer in"
      "main = let a = do let { x = 42 }; [x] in case a of { [v] -> v; _ -> 0 }" 42;
    sharedInt "shared semicolon clears inner let mark before equation where"
      "f n = do\n  let { k = 2 }; [y + k]\n  where\n    y = n\nmain = case f 40 of { [v] -> v; _ -> 0 }" 42;
    sharedInt "shared instance method where"
      "class Twice a where\n  twice :: a -> Int\ninstance Twice Int where\n  twice n = helper n\n    where\n      helper k = k + k\nmain = twice (21 :: Int)" 42;
    sharedRejected "shared where does not escape sibling equation" "ModuleResolution"
      "f True = y where { y = 1 }\nf False = y\nmain = f False";
    sharedRejected "shared where does not escape instance method" "ModuleResolution"
      "class Test a where { first :: a -> Int; second :: a -> Int }\ninstance Test Int where { first n = y where { y = n }; second n = y }\nmain = second (1 :: Int)";
    check "shared where rejects empty, dedented, guarded, fixity, and case-branch blocks"
      (all reject
        ["f x = x where {}\nmain = f 1",
         "f x = x\n  where\ng = 1\nmain = f 1",
         "f x | True = y where { y = x }\nmain = f 1",
         "f x = x where { infixl 6 <+>; a <+> b = a }\nmain = f 1",
         "y = 40\nf b = case b of\n  True -> y\n  False -> y where { y = 2 }\nmain = f True",
         "y = 40\nf b = case b of\n  True -> y\n  False -> y\n    where\n      y = 2\nmain = f True",
         "y = 40\nf b = case b of { True -> y; False -> y where { y = 2 } }\nmain = f True",
         "y = 40\nf b c = case b of\n  True -> y\n  False -> case c of\n    True -> y\n    False -> y\n    where\n      y = 2\nmain = f True True",
         "y = 40\nf b = case b of\n  True -> [y]\n  False -> do\n    a <- [1]\n    [a + y] where { y = 2 }\nmain = case f True of { [n] -> n; _ -> 0 }",
         "y = 40\nf b = case b of\n  True -> [y]\n  False -> do\n    a <- [1]\n    [a + y]\n    where\n      y = 2\nmain = case f True of { [n] -> n; _ -> 0 }"]);

    -- 2. Lazy + shared let / do-let / where pattern destructuring in shared-haskell-v1.
    sharedInt "shared let tuple and nested tuple patterns"
      "main = let ((a, b), (c, d)) = ((10, 20), (10, 2)) in a + b + c + d" 42;
    sharedInt "shared let single-constructor datatype and as-pattern"
      "data Box a = Box a\nmain = let w@(Box (a, _)) = Box (40, panic \"unused field\" :: Int) in case w of { Box (x, _) -> if x == a then a + 2 else 0 }" 42;
    sharedInt "shared let laziness never forces unused RHS"
      "main = let (a, b) = (panic \"unused rhs\" :: (Int, Int)) in 42" 42;
    sharedInt "shared let laziness never forces unused wildcard or refutable RHS"
      "data Maybe2 a = Nothing2 | Just2 a\nmain = let { Just2 x = Nothing2; _ = (panic \"unused wild\" :: Int) } in 42" 42;
    sharedFail "shared let forcing failed refutable pattern panics lazily"
      "data Maybe2 a = Nothing2 | Just2 a\nmain = let { Just2 x = Nothing2 } in (x :: Int)"
      "Irrefutable pattern failed";
    sharedFail "shared let checks the whole refutable pattern before returning a field"
      "data M a = N | J a\nmain = let (J x, N) = (J (panic \"field\" :: Int), J 0) in x"
      "Irrefutable pattern failed";
    sharedFail "shared let demands the selected field first"
      "main = let (x, y, z) = (panic \"left\" :: Int, 0, panic \"right\" :: Int) in seq z x"
      "right";
    let {
      sharingSrc = "makePair n = (n, 2)\nmain = let (a, b) = makePair 40 in a + b"
    };
    check "shared let pattern binding references RHS exactly once (single-evaluation sharing)"
      (case sharedModuleRefs "makePair" sharingSrc of { Just count -> count == 1; Nothing -> False });
    sharedInt "shared let pattern binding evaluates shared pair correctly" sharingSrc 42;
    sharedInt "shared let mutual recursion with pattern binding"
      "main = let { (a, b) = (q, 2); q = 40 } in a + b" 42;
    sharedInt "shared let self-recursive pair binding"
      "main = let (x, y) = (42, x) in y" 42;
    sharedInt "shared let pattern variable signature and polymorphic projection"
      "main = let { a :: Int; (identity, k) = (\\x -> x, 2); (a, b) = (identity 40, identity True) } in if b then a + k else 0" 42;
    sharedInt "shared let recursive projections keep signatures and polymorphism"
      "main = let { a :: Int; (f, k) = (\\x -> x, 2); (a, b, c) = (f n, f True, k); n = if b then 40 else 0 } in a + c" 42;
    sharedInt "shared let single-leaf polymorphic projection"
      "main = let (f, _) = (\\x -> x, 0) in if f True then f 42 else 0" 42;
    sharedInt "shared mixed pattern block allows adjacent ordinary signature and pattern signature"
      "main = let { v :: Int; v = 40; a :: Int; (a, _) = (2, True) } in v + a" 42;
    sharedInt "shared where pattern binding (braced and layout)"
      "f n = a + b\n  where\n    (a, b) = (n, 2)\nmain = f 40" 42;
    sharedInt "shared do-let pattern binding braced, inline-semi, layout, and shadowing"
      "main = case (do\n  let x = 1\n  let (a, b) = (q, 2)\n      q = 40\n  let (x, y) = (a, b)\n  [x + y]) of { [n] -> n; _ -> 0 }" 42;
    sharedInt "shared do-let explicit-brace pattern binding"
      "main = case (do { let { (a, b) = (40, 2) }; [a + b] }) of { [n] -> n; _ -> 0 }" 42;
    sharedInt "shared do-let lazy refutable pattern unused"
      "data Maybe2 a = Nothing2 | Just2 a\nmain = case (do { let { Just2 x = Nothing2 }; [42] }) of { [n] -> n; _ -> 0 }" 42;
    sharedRejected "shared unused pattern binding still typechecked" "Inference"
      "data Maybe2 a = Nothing2 | Just2 a\nmain = let Just2 _ = True in 7";
    missing <- C.compile "Example.hs" (source
      "class C a where { evidence :: a -> Int }\nmain = let (_, _) = (evidence (), 2) in 42");
    check "shared let with no bound fields still checks dictionary obligations"
      (case missing of { Left err -> recursiveContains "no instance or given constraint" (C.prettyError err); Right _ -> False });
    check "shared mixed pattern and value signatures attach throughout a group"
      (all accept
        ["main = let { v :: Int; z = 0; v = 42; _ = 1 } in v",
         "main = let { v :: Int; _ = 1; v = 42 } in v",
         "main = let { v = 42; _ = 1; v :: Int } in v",
         "main = let { x :: Int; y :: Int; x = 1; (y, _) = (2, 3) } in x + y"]);
    sharedInt "shared multi-name signature spans a binding and a pattern projection"
      "main = let { x, y :: Int; (y, _) = (2, 0); x = 40 } in x + y" 42;
    check "shared local patterns retain dialect boundaries and duplicate checks"
      (all reject
        ["(x, y) = (1, 2)\nmain = x",
         "main = case (do { let (a, b) = (40, 2); [a + b] }) of { [n] -> n; _ -> 0 }",
         "main = case (do { let x = 1; [x] }) of { [n] -> n; _ -> 0 }",
         "main = let { (a, a) = (1, 2) } in a",
         "main = let { (a, b) = (1, 2); a z = z } in b",
         "main = let { (a, b) = (1, 2); (b, c) = (2, 3) } in a",
         "main = let { a :: Int; (b, c) = (1, 2) } in b",
         "main = let { (a :: Int) = 42 } in a",
         "main = let { ~(a :: Int) = 42 } in a",
         "main = let { w@(a :: Int) = 42 } in w",
         "data R = R Int\nmain = let { R { f = x } = R 1 } in x"])
  };
  readableDiagnosticsChecks :: IO ();
  readableDiagnosticsChecks = let {
    containsText needle haystack = let {
      nLen = stringLength needle;
      hLen = stringLength haystack;
      go i =
        if i + nLen > hLen then False
        else if eqString needle (stringSlice haystack i nLen) then True
        else go (i + 1)
    } in go 0;
    noRawTokens msg =
      not (containsText "Con \"" msg) &&
      not (containsText "Arr " msg) &&
      not (containsText "TyApp " msg) &&
      not (containsText "TyCon \"" msg) &&
      not (containsText "KArrow" msg) &&
      not (containsText "Star" msg) &&
      not (containsText "Module_c1_" msg) &&
      not (containsText "instance_" msg);
    checkDiag label path body expectedParts = do {
      result <- C.compileModulesWithPrelude ImplicitPrelude M.empty path (mlfHeader ++ body);
      check label (case result of {
        Left (CompileError Inference msg) ->
          noRawTokens msg && all (\part -> containsText part msg) expectedParts;
        _ -> False
      })
    }
  } in do {
    checkDiag "readable Bool vs Int with file:line:col" "demo/Mismatch.emlf"
      "module Mismatch where\nmain = addInt 1 True\n"
      ["demo/Mismatch.emlf:3:8: ", "type constructor mismatch:", "Bool versus Int"];
    checkDiag "readable arrow vs Double with parens" "demo/Arrow.emlf"
      "module Arrow where\nf :: Double\nf = \\x -> x + 1\nmain = f\n"
      ["demo/Arrow.emlf:4:", "type constructor mismatch:", "Int -> Int", "Double"];
    checkDiag "readable polymorphic arrow vs Bool" "demo/PolyArrow.emlf"
      "module PolyArrow where\nf :: Bool\nf = (\\x -> x)\nmain = f\n"
      ["demo/PolyArrow.emlf:4:", "type constructor mismatch:", "Bool", "a -> a"];
    checkDiag "readable list sugar [Int] vs Bool" "demo/ListSugar.emlf"
      "module ListSugar where\nf :: [Int]\nf = True\nmain = f\n"
      ["demo/ListSugar.emlf: in ListSugar.f: ", "type constructor mismatch: Bool versus [Int]"];
    checkDiag "readable tuple sugar (Int, Bool) vs Int" "demo/TupleSugar.emlf"
      "module TupleSugar where\nf :: (Int, Bool)\nf = 42\nmain = f\n"
      ["demo/TupleSugar.emlf: in TupleSugar.f: ", "type constructor mismatch: Int versus (Int, Bool)"];
    checkDiag "readable Skolem mismatch without raw numeric id" "demo/Skolem.emlf"
      "module Skolem where\nf :: forall a. a -> Int\nf x = x\nmain = f 1\n"
      ["demo/Skolem.emlf:4:", "type constructor mismatch:", "Skolem a", "Int"];
    checkDiag "readable distinct Skolems a vs b" "demo/TwoSkolems.emlf"
      "module TwoSkolems where\nf :: forall a b. a -> b\nf x = x\nmain = f 1\n"
      ["demo/TwoSkolems.emlf:4:", "type constructor mismatch:", "Skolem a", "Skolem b"];
    checkDiag "readable ST a vs IO higher-kinded mismatch" "demo/STvsIO.emlf"
      "module STvsIO where\nmain :: IO Int\nmain = stReturn 1\n"
      ["demo/STvsIO.emlf:4:", "type constructor mismatch:", "ST a", "IO"];
    checkDiag "higher-kinded application mismatch renders readable types with location" "demo/KindMismatch.emlf"
      "module KindMismatch where\ndata Box a = Box a\nf :: forall (f :: * -> *). f Int -> Int\nf _ = 0\nmain = f (1 :: Int)\n"
      ["demo/KindMismatch.emlf:6:", "type constructor mismatch:"];
    checkDiag "upper-layer kind mismatch renders * and * -> * with location" "demo/KindErr.emlf"
      "module KindErr where\ndata Box a = Box a\nmain :: Box IO\nmain = panic \"unused\"\n"
      ["demo/KindErr.emlf:", "kind mismatch:", "*", "* -> *"];
    checkDiag "literal-only failing decl gets file: in <decl>: fallback" "demo/LiteralOnly.emlf"
      "module LiteralOnly where\nbad :: Int\nbad = True\nmain = bad\n"
      ["demo/LiteralOnly.emlf: in LiteralOnly.bad: ", "type constructor mismatch: Bool versus Int"];
    do {
      let {
        libSource = mlfHeader ++ "module Lib where\nbad :: Int\nbad = True\n";
        mainSource = mlfHeader ++ "module Main where\nimport Lib\nmain = bad\n";
        libs = M.fromList compareString [("Lib", ("demo/Lib.emlf", libSource))]
      };
      multiResult <- C.compileModulesWithPrelude ImplicitPrelude libs "demo/Main.emlf" mainSource;
      check "cross-module literal-only failure attributes to defining Lib.emlf, not Main.emlf"
        (case multiResult of {
          Left (CompileError Inference msg) ->
            noRawTokens msg &&
            containsText "demo/Lib.emlf: in Lib.bad: " msg &&
            containsText "type constructor mismatch: Bool versus Int" msg &&
            not (containsText "demo/Main.emlf" msg);
          _ -> False
        })
    };
    checkDiag "standalone script fallback omits internal crate-entry name" "demo/Script.emlf"
      "(\\x -> 42) :: forall a. a -> a\n"
      ["demo/Script.emlf: cannot instantiate a rigid or protected type variable"];
    checkDiag "instance method mismatch never leaks internal instance_ prefix" "demo/InstDict.emlf"
      "module InstDict where\nclass Tag a where { tag :: a -> Int }\ninstance Tag Bool where { tag x = x }\nmain = tag True\n"
      ["demo/InstDict.emlf: type constructor mismatch:", "Bool versus Int"];
    check "direct-AST CompilerCore.finishCompilation stays readable with zero fake file"
      (case Core.finishCompilation (SProgram [] (SAnn (SBoolLit True) (SAnnotation [] (SCon "Int" []))), M.empty) of {
        Left (CompileError Inference msg) ->
          eqString msg "type constructor mismatch: Bool versus Int" && noRawTokens msg;
        _ -> False
      });
    do {
      let {
        badAnn = SAnn (SBoolLit True) (SAnnotation [] (SCon "Int" []));
        recProg = SProgram [] (SLetRec [("bad", InferRecursive, badAnn)] (SVar "bad"));
        isPrettyBoolInt res = case res of {
          Left (CompileError Inference msg) ->
            containsText "type constructor mismatch:" msg &&
            containsText "Bool" msg &&
            containsText "Int" msg &&
            noRawTokens msg;
          _ -> False
        }
      };
      compiledRec <- C.compileProgram recProg;
      check "SLetRec early-flush errors stay readable across CompilerCore, compileProgram and generateProgramPretty while raw generateProgram preserves oracle"
        (isPrettyBoolInt (Core.finishCompilation (recProg, M.empty)) &&
         isPrettyBoolInt compiledRec &&
         (case Constraint.generateProgramPretty recProg of {
            Left msg ->
              containsText "type constructor mismatch:" msg &&
              containsText "Bool" msg &&
              containsText "Int" msg &&
              noRawTokens msg;
            _ -> False
          }) &&
         (case Constraint.generateProgram recProg of {
            Left msg -> containsText "Con \"Bool\" []" msg && containsText "Con \"Int\" []" msg;
            _ -> False
          }))
    };
    check "shared arrow DAG (30 levels, 2^30 leaves) stays bounded with ... in Graph.unifyPretty"
      (let {
         buildDag i acc =
           if i > 32 then acc
           else buildDag (i + 1) ((i, Graph.mkNode (GArr (i - 1) (i - 1)) (Just 0) Flexible) : acc);
         dagNodes = IM.fromList (buildDag 3
           [(0, Graph.mkNode (GGen 33) Nothing Flexible),
            (1, Graph.mkNode (GCon "Bool" []) (Just 0) Flexible),
            (2, Graph.mkNode (GCon "Int" []) (Just 0) Flexible),
            (33, Graph.mkNode (GArr 1 32) (Just 0) Flexible)]);
         gDag = Graph.mkGraph dagNodes IM.empty 34;
         isBoundedDag res = case res of {
           Left msg ->
             stringLength msg < 1024 &&
             containsText "type constructor mismatch:" msg &&
             containsText "Bool" msg &&
             containsText "Int" msg &&
             containsText "..." msg &&
             noRawTokens msg;
           _ -> False
         }
       } in
       isBoundedDag (Graph.unifyPretty [(1, 32)] gDag) &&
       isBoundedDag (Graph.unifyPretty [(32, 1)] gDag));
    check "Graph.unifyPretty renders readable kind mismatch (* versus * -> *) while Graph.unify preserves oracle format"
      (let {
         gKind = Graph.mkGraph
           (IM.fromList [(0, Graph.mkNode (GGen 3) Nothing Flexible),
                         (1, Graph.mkNode GBot (Just 0) Flexible),
                         (2, Graph.mkNode (GBotK (KArrow Star Star)) (Just 0) Flexible),
                         (3, Graph.mkNode (GTyApp 2 1) (Just 0) Flexible)])
           IM.empty 4;
         gCon = Graph.mkGraph
           (IM.fromList [(0, Graph.mkNode (GGen 3) Nothing Flexible),
                         (1, Graph.mkNode (GCon "Bool" []) (Just 0) Flexible),
                         (2, Graph.mkNode (GCon "Int" []) (Just 0) Flexible),
                         (3, Graph.mkNode (GArr 1 2) (Just 0) Flexible)])
           IM.empty 4
       } in
       (case Graph.unifyPretty [(1, 2)] gKind of {
          Left msg -> eqString msg "kind mismatch during unification: * versus * -> *";
          _ -> False
        }) &&
       (case Graph.unify [(1, 2)] gKind of {
          Left msg -> eqString msg "kind mismatch during unification: Star versus KArrow Star Star";
          _ -> False
        }) &&
       (case Graph.unify [(1, 2)] gCon of {
          Left msg -> eqString msg "type constructor mismatch: Con \"Bool\" [] versus Con \"Int\" []";
          _ -> False
        }))
  };
  sharedSectionAndTupleSectionChecks :: IO ();
  sharedSectionAndTupleSectionChecks = let {
    basePragmas =
      "{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}\n";
    tuplePragmas =
      "{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings, TupleSections #-}\n";
    sharedModWith pragmas body =
      "-- mlf:syntax shared-haskell-v1\n" ++ pragmas ++ "module Example where\nimport MLF.Primitive\n" ++ body ++ "\n";
    tupleSource body = sharedModWith tuplePragmas body;
    sharedInt label body expected = checkIO label (evaluatesInt body expected);
    sharedTupleInt label body expected = do {
      result <- C.compileModulesWithPrelude ImplicitPrelude M.empty "TupleSection.hs" (tupleSource body);
      case result of {
        Right c -> groundLocalInt label (C.compiledTerm c) expected;
        Left err -> check (label ++ ": " ++ C.prettyError err) False
      }
    };
    sharedParseAccept label text =
      check label (isRight (P.parseExprWithProfile SharedHaskellV1 "Section.hs" text));
    sharedParseReject label text =
      check label (isLeft (P.parseExprWithProfile SharedHaskellV1 "Section.hs" text));
    sharedModReject label phase text = do {
      result <- C.compile "Section.hs" (source text);
      check label (case result of {
        Left (CompileError actual msg) ->
          eqString (C.prettyPhase actual) phase &&
          eqString msg "Section.hs: shared infix use requires a canonical MLF.Primitive binding; use the symbolic binding in prefix form";
        Right _ -> False
      })
    };
    nonCanonLib =
      M.singleton "CustomOps"
        ("CustomOps.hs",
          "-- mlf:syntax shared-haskell-v1\n" ++ basePragmas ++
           "module CustomOps where\nimport MLF.Primitive hiding ((+), (==), (/=))\n" ++
           "(+) :: Int -> Int -> Int\n(+) a b = subInt a b\n" ++
           "(==) :: Int -> Int -> Int\n(==) a b = subInt a b\n" ++
           "(/=) :: Int -> Int -> Int\n(/=) a b = addInt a b\n");
    sharedTupleParseReject label text =
      check label (isLeft (P.parseModule "TupleNeg.hs" (tupleSource text)));
    mlfTupleParseReject label text =
      check label (isLeft (P.parseModule "TupleNeg.emlf" (mlfHeader ++ text)));
    repeatCommas = \n -> let {
      go k acc chunk =
        if k <= 0
          then acc
          else go (quotInt k 2) (if remInt k 2 == 1 then acc ++ chunk else acc) (chunk ++ chunk)
    } in go n "" ",";
    evalMlfTuple label body expected = mlfInt body expected
  } in do {
    -- Part A: shared-haskell-v1 operator sections (GHC 9.14.1 precedence, associativity, unary minus, bounded fixity)
    sharedInt "shared canonical arithmetic sections"
      "main = ((1 +) 2) + ((+ 3) 4) + ((10 -) 3) + ((2 *) 5) + ((* 2) 5) + ((10 /) 2) + ((/ 2) 10) + ((7 %) 4) + ((% 4) 7) - 11" 42;
    sharedInt "shared canonical cons and append sections"
      "main = case ((1 :) [2], (: [2]) 1, (: 1 : []) 0, (: 1 + 2 : []) 0, (\"ab\" ++) \"c\" == \"abc\", (++ \"c\") \"ab\" == \"abc\") of { ([a, b], [c, d], [e, f], [g, h], True, True) -> a + b + c + d + e + f + g + h + 32; _ -> 0 }" 42;
    sharedInt "shared canonical logic, comparison, and application sections"
      "main = if (True &&) True && (&& True) True && (False ||) True && (|| False) True && (1 ==) 1 && (== 2) 2 && (1 /=) 2 && (/= 1) 2 && (1 <) 2 && (< 2) 1 && (1 <=) 1 && (<= 2) 1 && (2 >) 1 && (> 1) 2 && (2 >=) 2 && (>= 1) 2 && ((\\x -> x + 1) $) 41 == 42 then 42 else 0" 42;
    sharedInt "shared canonical functor, applicative, and monad sections"
      "data Box a = Box a\ninstance Functor Box where { fmap f (Box x) = Box (f x) }\ninstance Applicative Box where { pure = Box; (<*>) (Box f) (Box x) = Box (f x) }\ninstance Monad Box where { (>>=) (Box x) k = k x }\nmain = case ((42 <$) (Box 0), (<$ Box 0) 42, (Box (\\x -> x + 1) <*>) (Box 41), (<*> Box 41) (Box (\\x -> x + 1)), (Box 1 *>) (Box 2), (*> Box 2) (Box 1), (Box 1 <*) (Box 2), (<* Box 2) (Box 1), (Box 40 >>=) (\\x -> Box (x + 2)), (>>= (\\x -> Box (x + 2))) (Box 40), (Box 1 >>) (Box 2), (>> Box 2) (Box 1)) of { (Box a, Box b, Box c, Box d, Box e, Box f, Box g, Box h, Box i, Box j, Box k, Box l) -> if a == b && c == d && e == f && g == h && i == j && k == l then 42 else 0 }" 42;
    sharedInt "shared unary minus literals inside sections"
      "main = ((-1) +) 23 + (+ (-1)) 21" 42;
    sharedInt "shared capture avoidance in operator sections"
      "main = let { section0 = 40 } in ((section0 +) 2) + ((+ 0) 0)" 42;
    sharedInt "shared right-section capture avoidance"
      "main = let { section0 = 2 } in (+ section0) 40" 42;
    do {
      qualRes <- C.compileModulesWithPrelude ImplicitPrelude M.empty "QualSection.hs"
        ("-- mlf:syntax shared-haskell-v1\n" ++ basePragmas ++
         "module Main where\nimport qualified MLF.Primitive as P\nmain = ((1 P.+) 20) P.+ ((P.+ 1) 20)\n");
      case qualRes of {
        Right c -> groundLocalInt "shared qualified canonical operator sections" (C.compiledTerm c) 42;
        Left err -> check ("shared qualified canonical operator sections: " ++ C.prettyError err) False
      }
    };
    mapM_ (\e -> sharedParseAccept ("shared section accepted: " ++ e) e)
      ["(1 * 2 +)","(1 + 2 +)","((1 + 2) *)","(* (1 + 2))","(+ 1 * 2)",
       "(1 + 2 :)","(: 1 : [])","(: 1 + 2 : [])","(++ \"a\" ++ \"b\")",
       "((-1) +)","(+ (-1))","(1 == 2 &&)","(1 + 2 ==)"];
    mapM_ (\e -> sharedParseReject ("shared section rejected: " ++ e) e)
      ["(1 + 2 *)","(* 1 + 2)","(+ 1 + 2)","(1 : 2 :)","(1 == 2 ==)",
       "(== 1 == 2)","(1 == 2 <*>)","(1 <*> 2 ==)","(\"a\" ++ \"b\" ++)",
       "(-x)","(-x +)","(+ -x)","(1 %%)","(%% 1)","(f .)","(. g)","(a <>)","(<$> x)"];
    check "shared (-x) is rejected while mlf (-x) parses as unary negation"
      (isLeft (P.parseExprWithProfile SharedHaskellV1 "Minus.hs" "(-x)") &&
       (case P.parseExprWithProfile MlfHaskellV1 "Minus.emlf" "(-x)" of {
          Right (SInfixChain (SUnaryNeg _) []) -> True; _ -> False
        }));
    sharedModReject "shared locally shadowed (+) left section rejected" "ModuleResolution"
      "main = let { (+) a b = subInt a b } in (1 +) 2";
    sharedModReject "shared locally shadowed (+) right section rejected" "ModuleResolution"
      "main = let { (+) a b = subInt a b } in (+ 2) 1";
    sharedModReject "shared locally shadowed (==) precedence left section rejected" "ModuleResolution"
      "main = let { (==) a b = subInt a b } in (1 + 2 ==) 3";
    sharedModReject "shared locally shadowed (/=) precedence right section rejected" "ModuleResolution"
      "main = let { (/=) a b = subInt a b } in (/= 1 + 2) 3";
    sharedModReject "shared locally shadowed (==) left section rejected" "ModuleResolution"
      "main = let { (==) a b = subInt a b } in (1 ==) 2";
    sharedModReject "shared locally shadowed (==) right section rejected" "ModuleResolution"
      "main = let { (==) a b = subInt a b } in (== 2) 1";
    sharedModReject "shared locally shadowed (/=) left section rejected" "ModuleResolution"
      "main = let { (/=) a b = subInt a b } in (1 /=) 2";
    sharedModReject "shared locally shadowed (/=) right section rejected" "ModuleResolution"
      "main = let { (/=) a b = subInt a b } in (/= 2) 1";
    sharedInt "shared canonical Eq method and precedence sections"
      "data Tag = TagA | TagB\ninstance Eq Tag where { (==) TagA TagA = True; (==) TagB TagB = True; (==) _ _ = False; (/=) TagA TagB = True; (/=) TagB TagA = True; (/=) _ _ = False }\nmain = if (1 + 2 ==) 3 && (/= 1 + 2) 2 && (TagA ==) TagA && (== TagB) TagB && (TagA /=) TagB && (/= TagA) TagB then 42 else 0" 42;
    sharedInt "shared shadowed (==) and (/=) prefix and explicit parenthesized controls"
      "main = let { (==) a b = subInt a b; (/=) a b = addInt a b } in ((\\x -> (==) (1 + 2) x) 1) + ((\\x -> (/=) x (1 + 2)) 37)" 42;
    do {
      qualEqRes <- C.compileModulesWithPrelude ImplicitPrelude M.empty "QualEqSection.hs"
        ("-- mlf:syntax shared-haskell-v1\n" ++ basePragmas ++
         "module Main where\nimport qualified MLF.Primitive as P\nmain = if (1 P.==) 1 P.&& (P.== 1) 1 P.&& (1 P./=) 2 P.&& (P./= 1) 2 then 42 else 0\n");
      case qualEqRes of {
        Right c -> groundLocalInt "shared qualified canonical (==) and (/=) sections" (C.compiledTerm c) 42;
        Left err -> check ("shared qualified canonical (==) and (/=) sections: " ++ C.prettyError err) False
      };
      impUnqual <- C.compileModulesWithPrelude ImplicitPrelude nonCanonLib "ImpUnqual.hs"
        ("-- mlf:syntax shared-haskell-v1\n" ++ basePragmas ++
         "module Main where\nimport MLF.Primitive hiding ((+))\nimport CustomOps ((+))\nmain = (1 +) 2\n");
      check "shared imported non-canonical unqualified (+) section rejected"
        (case impUnqual of { Left (CompileError ModuleResolution msg) -> recursiveContains "shared infix use requires a canonical MLF.Primitive binding" msg; _ -> False });
      impQual <- C.compileModulesWithPrelude ImplicitPrelude nonCanonLib "ImpQual.hs"
        ("-- mlf:syntax shared-haskell-v1\n" ++ basePragmas ++
         "module Main where\nimport MLF.Primitive\nimport qualified CustomOps as Q\nmain = (Q.+ 2) 1\n");
      check "shared imported non-canonical qualified (Q.+) section rejected"
        (case impQual of { Left (CompileError ModuleResolution msg) -> recursiveContains "shared infix use requires a canonical MLF.Primitive binding" msg; _ -> False });
      mapM_ (\(label, body) -> do {
        r <- C.compileModulesWithPrelude ImplicitPrelude nonCanonLib "ImpEqUnqual.hs"
          ("-- mlf:syntax shared-haskell-v1\n" ++ basePragmas ++
           "module Main where\nimport MLF.Primitive hiding ((==), (/=))\nimport CustomOps ((==), (/=))\n" ++ body ++ "\n");
        check label (case r of { Left (CompileError ModuleResolution msg) -> recursiveContains "shared infix use requires a canonical MLF.Primitive binding" msg; _ -> False })
      }) [("shared imported non-canonical unqualified (1 ==) rejected", "main = (1 ==) 2"),
          ("shared imported non-canonical unqualified (1 + 2 ==) rejected", "main = (1 + 2 ==) 3"),
          ("shared imported non-canonical unqualified (== 2) rejected", "main = (== 2) 1"),
          ("shared imported non-canonical unqualified (1 /=) rejected", "main = (1 /=) 2"),
          ("shared imported non-canonical unqualified (/= 2) rejected", "main = (/= 2) 1"),
          ("shared imported non-canonical unqualified (/= 1 + 2) rejected", "main = (/= 1 + 2) 3")];
      mapM_ (\(label, body) -> do {
        r <- C.compileModulesWithPrelude ImplicitPrelude nonCanonLib "ImpEqQual.hs"
          ("-- mlf:syntax shared-haskell-v1\n" ++ basePragmas ++
           "module Main where\nimport MLF.Primitive\nimport qualified CustomOps as Q\n" ++ body ++ "\n");
        check label (case r of { Left (CompileError ModuleResolution msg) -> recursiveContains "shared infix use requires a canonical MLF.Primitive binding" msg; _ -> False })
      }) [("shared imported non-canonical qualified (1 Q.==) rejected", "main = (1 Q.==) 2"),
          ("shared imported non-canonical qualified (1 + 2 Q.==) rejected", "main = (1 + 2 Q.==) 3"),
          ("shared imported non-canonical qualified (Q.== 2) rejected", "main = (Q.== 2) 1"),
          ("shared imported non-canonical qualified (1 Q./=) rejected", "main = (1 Q./=) 2"),
          ("shared imported non-canonical qualified (Q./= 2) rejected", "main = (Q./= 2) 1"),
          ("shared imported non-canonical qualified (Q./= 1 + 2) rejected", "main = (Q./= 1 + 2) 3")];
      nonCanonUnqualCtrl <- C.compileModulesWithPrelude ImplicitPrelude nonCanonLib "ImpEqUnqualCtrl.hs"
        ("-- mlf:syntax shared-haskell-v1\n" ++ basePragmas ++
         "module Main where\nimport MLF.Primitive hiding ((==), (/=))\nimport CustomOps ((==), (/=))\nmain = (==) 5 2 + (/=) 19 20\n");
      case nonCanonUnqualCtrl of {
        Right c -> groundLocalInt "shared imported non-canonical unqualified (==) and (/=) prefix controls" (C.compiledTerm c) 42;
        Left err -> check ("shared imported non-canonical unqualified prefix controls: " ++ C.prettyError err) False
      };
      nonCanonCtrl <- C.compileModulesWithPrelude ImplicitPrelude nonCanonLib "ImpEqCtrl.hs"
        ("-- mlf:syntax shared-haskell-v1\n" ++ basePragmas ++
         "module Main where\nimport MLF.Primitive\nimport qualified CustomOps as Q\nmain = (Q.==) 5 2 + (Q./=) 19 20\n");
      case nonCanonCtrl of {
        Right c -> groundLocalInt "shared imported non-canonical (Q.==) and (Q./=) prefix controls" (C.compiledTerm c) 42;
        Left err -> check ("shared imported non-canonical prefix controls: " ++ C.prettyError err) False
      }
    };

    -- Part B: TupleSections pragma allowlist and gating
    check "TupleSections pragma allowlist (single, split, duplicate, missing base, unknown, bare, mlf)"
      (isRight (Lexer.sourceSyntax "T.hs" (tupleSource "main = 1")) &&
       isRight (Lexer.sourceSyntax "T.hs" ("{-# LANGUAGE TupleSections #-}\n" ++ source "main = 1")) &&
       isLeft (Lexer.sourceSyntax "T.hs" ("{-# LANGUAGE TupleSections #-}\n" ++ tupleSource "main = 1")) &&
       isLeft (Lexer.sourceSyntax "T.hs" ("-- mlf:syntax shared-haskell-v1\n{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings, TupleSections #-}\nmodule T where\nmain = 1\n")) &&
       isLeft (Lexer.sourceSyntax "T.hs" ("{-# LANGUAGE GADTs #-}\n" ++ tupleSource "main = 1")) &&
       isLeft (Lexer.sourceSyntax "T.hs" ("{-# TupleSections #-}\n" ++ source "main = 1")) &&
       isLeft (Lexer.sourceSyntax "T.hs" ("{-# RankNTypes #-}\n" ++ source "main = 1")) &&
       isLeft (P.parseModule "T.hs" ("{-# TupleSections #-}\n" ++ source "main = 1")) &&
       isRight (Lexer.sourceSyntax "T.emlf" (mlfHeader ++ "{-# LANGUAGE TupleSections #-}\nmain = 1\n")) &&
       isLeft (Lexer.sourceSyntax "T.emlf" (mlfHeader ++ "{-# TupleSections #-}\nmain = 1\n")) &&
       isLeft (Lexer.sourceSyntax "T.emlf" (mlfHeader ++ "{-# RankNTypes #-}\nmain = 1\n")) &&
       isLeft (P.parseModule "T.emlf" (mlfHeader ++ "{-# TupleSections #-}\nmain = 1\n")) &&
       isLeft (Lexer.sourceSyntax "T.emlf" (mlfHeader ++ "{-# LANGUAGE TupleSections, TupleSections #-}\nmain = 1\n")) &&
       isLeft (Lexer.sourceSyntax "T.emlf" (mlfHeader ++ "{-# LANGUAGE TupleSections #-}\n{-# LANGUAGE TupleSections #-}\nmain = 1\n")) &&
       isLeft (Lexer.sourceSyntax "T.emlf" (mlfHeader ++ "{-# LANGUAGE RankNTypes, TupleSections #-}\n{-# LANGUAGE TupleSections #-}\nmain = 1\n")) &&
       isLeft (P.parseModule "T.emlf" (mlfHeader ++ "{-# LANGUAGE TupleSections, TupleSections #-}\nmain = 1\n")) &&
       isLeft (P.parseModule "T.emlf" (mlfHeader ++ "{-# LANGUAGE TupleSections #-}\n{-# LANGUAGE TupleSections #-}\nmain = 1\n")) &&
       isRight (Lexer.sourceSyntax "T.emlf" (mlfHeader ++ "{-# LANGUAGE RankNTypes, RankNTypes #-}\nmain = 1\n")) &&
       isRight (P.parseModule "T.emlf" (mlfHeader ++ "{-# LANGUAGE RankNTypes, RankNTypes #-}\nmain = 1\n")));
    check "guest LANGUAGE pragma allowlist accepted in mlf-haskell-v1 and rejected in shared-haskell-v1"
      (let {
        openPragma = "{-# ";
        guestExts = [
          "Safe", "Trustworthy", "FunctionalDependencies", "UndecidableInstances",
          "TypeSynonymInstances", "ScopedTypeVariables", "PolyKinds", "QuantifiedConstraints", "DerivingVia",
          "StandaloneDeriving", "GeneralizedNewtypeDeriving", "DeriveGeneric",
          "AutoDeriveTypeable", "DeriveDataTypeable", "EmptyDataDecls", "CPP"];
        forbiddenExts = ["GADTs", "TypeFamilies", "TemplateHaskell", "MagicHash", "<guest pragma>", "invalidLower", "123Bad"];
        allCombined = openPragma ++ "LANGUAGE " ++ intercalate ", " guestExts ++ " #-}\nmodule G where\nval = 1\n";
        cppAfterOpt = openPragma ++ "OPTIONS_GHC -Wall #-}\n" ++ openPragma ++ "LANGUAGE Safe, CPP #-}\n#if 1\nmodule G where\n#endif\n";
        sharedTabLang = "-- mlf:syntax shared-haskell-v1\n" ++ openPragma ++ "LANGUAGE\tNoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}\nmodule T where\nmain = 1\n";
        mlfTabLang = openPragma ++ "LANGUAGE\tSafe #-}\nmodule G where\nval = 1\n";
        mlfSentinelExt = openPragma ++ "LANGUAGE Safe, <guest pragma> #-}\nmodule G where\nval = 1\n"
      } in
        all (\ext ->
          let { hdr = openPragma ++ "LANGUAGE " ++ ext ++ " #-}\nmodule G where\nval = 1\n" } in
            isRight (Lexer.sourceSyntax "G.emlf" hdr) &&
            isRight (Lexer.sourceSyntaxFor True "G.hs" hdr) &&
            isLeft (Lexer.sourceSyntax "G.hs" hdr) &&
            isRight (P.parseModule "G.emlf" hdr) &&
            isLeft (Lexer.sourceSyntax "T.hs" (openPragma ++ "LANGUAGE " ++ ext ++ " #-}\n" ++ source "main = 1"))
        ) guestExts &&
        isRight (Lexer.sourceSyntax "G.emlf" allCombined) &&
        isRight (Lexer.sourceSyntaxFor True "G.hs" allCombined) &&
        isRight (P.parseModule "G.emlf" allCombined) &&
        all (\ext ->
          let { hdr = openPragma ++ "LANGUAGE " ++ ext ++ " #-}\nmodule G where\nval = 1\n" } in
            isLeft (Lexer.sourceSyntax "G.emlf" hdr) &&
            isLeft (Lexer.sourceSyntaxFor True "G.hs" hdr) &&
            isLeft (P.parseModule "G.emlf" hdr)
        ) forbiddenExts &&
        isLeft (Lexer.sourceSyntax "T.hs" sharedTabLang) &&
        isLeft (Lexer.sourceSyntaxFor True "T.hs" sharedTabLang) &&
        isLeft (P.parseModule "T.hs" sharedTabLang) &&
        isLeft (Lexer.sourceSyntax "G.emlf" mlfTabLang) &&
        isLeft (Lexer.sourceSyntaxFor True "G.hs" mlfTabLang) &&
        isLeft (P.parseModule "G.emlf" mlfTabLang) &&
        isLeft (Lexer.sourceSyntax "G.emlf" mlfSentinelExt) &&
        isLeft (Lexer.sourceSyntaxFor True "G.hs" mlfSentinelExt) &&
        isLeft (P.parseModule "G.emlf" mlfSentinelExt) &&
        (case Lexer.sourceSyntaxFor True "G.hs" "module G where\nval = 1\n" of {
           Right MlfHaskellV1 -> True; _ -> False
         }) &&
        (case Lexer.sourceSyntaxFor True "G.hs" (source "main = 1") of {
           Right SharedHaskellV1 -> True; _ -> False
         }) &&
        (case Lexer.sourceDeclaresCpp "G.hs" cppAfterOpt of { Right True -> True; _ -> False }) &&
        (case Lexer.sourceDeclaresCpp "G.hs" (openPragma ++ "LANGUAGE\tCPP #-}\nmodule G where\n") of { Right False -> True; _ -> False }) &&
        (case Lexer.sourceDeclaresCpp "G.hs" (openPragma ++ "LANGUAGE Safe #-}\nmodule G where\n") of { Right False -> True; _ -> False }) &&
        (case Lexer.sourceDeclaresCpp "G.hs" (source "main = 1") of { Right False -> True; _ -> False }));
    check "guest skippable pragmas preserve spans in mlf-haskell-v1 and stay rejected in shared-haskell-v1"
      (let {
        openPragma = "{-# ";
        skippables = [
          openPragma ++ "OPTIONS_GHC -Wall -Wno-unused-imports #-}",
          openPragma ++ "MINIMAL (>>=), return | join #-}",
          openPragma ++ "INLINE f #-}",
          openPragma ++ "INLINE[1] f #-}",
          openPragma ++ "INLINE~[0] f #-}",
          openPragma ++ "INLINABLE f #-}",
          openPragma ++ "INLINEABLE f #-}",
          openPragma ++ "NOINLINE[2] f #-}",
          openPragma ++ "OPTIONS_GHC\n  {- nested -}\n  -fno-warn-orphans #-}",
          openPragma ++ "INLINE f {- comment -} #-}"];
        badPragmas = [
          openPragma ++ "INLINE f -}",
          openPragma ++ "OPTIONS_GHC -Wall -}",
          "{-#-}",
          "{-# #-}",
          openPragma ++ "INLINE_EXTRA f #-}",
          openPragma ++ "SPECIALIZE f :: Int -> Int #-}"];
        spanSrc = "module G where\n" ++ openPragma ++ "OPTIONS_GHC -Wall\n  -fno-warn-orphans #-}\n  x = " ++ openPragma ++ "INLINE[1] f #-} 1\n";
        spanOk = case Lexer.scanMlfTokens "G.emlf" spanSrc of {
          Right (Lexer.Scanned toks _) ->
            let {
              findTok want xs = case xs of {
                [] -> Nothing;
                t : ts -> if eqString (Lexer.tokenText t) want then Just t else findTok want ts
              }
            } in case (findTok "x" toks, findTok "1" toks) of {
              (Just tx, Just t1) ->
                Lexer.tokenLine tx == 4 && Lexer.tokenColumn tx == 3 &&
                Lexer.tokenLine t1 == 4 && Lexer.tokenColumn t1 == 27;
              _ -> False
            };
          Left _ -> False
        }
      } in
        all (\p ->
          let {
            inPrologue = p ++ "\nmodule G where\nf x = x\n";
            inBody = "module G where\n" ++ p ++ "\nf x = " ++ p ++ " x\n";
            sharedProl = p ++ "\n" ++ source "main = 1";
            sharedBody = source (p ++ "\nmain = 1")
          } in
            isRight (Lexer.sourceSyntax "G.emlf" inPrologue) &&
            isRight (Lexer.sourceSyntaxFor True "G.hs" inPrologue) &&
            isRight (P.parseModule "G.emlf" inPrologue) &&
            isRight (Lexer.sourceSyntax "G.emlf" inBody) &&
            isRight (Lexer.sourceSyntaxFor True "G.hs" inBody) &&
            isRight (P.parseModule "G.emlf" inBody) &&
            isLeft (Lexer.sourceSyntax "T.hs" sharedProl) &&
            isLeft (Lexer.sourceSyntax "T.hs" sharedBody)
        ) skippables &&
        all (\p ->
          isLeft (Lexer.sourceSyntax "G.emlf" (p ++ "\nmodule G where\nf = 1\n")) &&
          isLeft (Lexer.sourceSyntax "G.emlf" ("module G where\n" ++ p ++ "\nf = 1\n")) &&
          isLeft (P.parseModule "G.emlf" ("module G where\n" ++ p ++ "\nf = 1\n"))
        ) badPragmas &&
        isLeft (Lexer.sourceSyntax "G.emlf" ("module G where\n" ++ openPragma ++ "LANGUAGE Safe #-}\nf = 1\n")) &&
        isLeft (Lexer.sourceSyntax "G.emlf" ("module G where\n" ++ openPragma ++ "LANGUAGE CPP #-}\nf = 1\n")) &&
        isLeft (Lexer.sourceSyntax "G.emlf" ("module G where\n" ++ openPragma ++ "INLINE f")) &&
        isLeft (P.parseModule "G.emlf" ("module G where\n" ++ openPragma ++ "INLINE f")) &&
        spanOk);
    check "shared module without TupleSections pragma rejects mixed-slot tuple sections while preserving constructors and fragments"
      ((case P.parseModule "NoPragma.hs" (sharedModWith basePragmas "main = (1,) 2") of {
          Left msg -> recursiveContains "{-# LANGUAGE TupleSections #-}" msg; _ -> False
        }) &&
       (case P.parseModule "NoPragma.hs" (sharedModWith basePragmas "main = (, 2) 1") of {
          Left msg -> recursiveContains "{-# LANGUAGE TupleSections #-}" msg; _ -> False
        }) &&
       isRight (P.parseModule "NoPragma.hs" (sharedModWith basePragmas "main = ((), (1), (,) 1 2, (,,) 1 2 3, (1, 2))")) &&
       isRight (P.parseModule "WithPragma.hs" (tupleSource "main = ((1,) 2, (, 2) 1)")) &&
       isRight (P.parseModule "SplitPragma.hs" ("{-# LANGUAGE TupleSections #-}\n" ++ sharedModWith basePragmas "main = (1,) 2")) &&
       isRight (P.parseExprWithProfile SharedHaskellV1 "Frag.hs" "(1,)"));

    -- Part B: Tuple sections across head forms, laziness, order, capture avoidance, and polymorphism
    sharedTupleInt "shared tuple section basic positions"
      "main = case ((10,) 1, (, 2) 10, (1, , 3) 2, (, 5, ) 3 4, (,, 6) 1 0, (1,,) 0 0) of { ((a, b), (c, d), (e, f, g), (h, i, j), (k, l, m), (n, o, p)) -> a + b + c + d + e + f + g + h + i + j + k + l + m + n + o + p - 7 }" 42;
    sharedTupleInt "shared tuple section head forms"
      "main = case ((True,) 1, (1,) 2, (\"hi\" :: String,) 3, ([1, 2],) 4, ((10, 20),) 5, ((-1),) 6, ((+ 1),) 7, ((1 +),) 8, (\\x -> x,) 9, (let { x = 1 } in x,) 10, (if True then 1 else 0,) 11, (case True of { True -> 1; False -> 0 },) 12, (1 :: Int,) 13, (, 1 :: Int) 14) of { ((True, a), (b, _), (s, _), ([_, _], _), ((p, q), _), (neg, _), (rf, _), (lf, _), (idf, _), (lx, _), (ix, _), (cx, _), (ax, _), (_, ay)) -> if s == (\"hi\" :: String) then a + b + p + q + neg + rf 0 + lf 0 + idf 0 + lx + ix + cx + ax + ay + 4 else 0; _ -> 0 }" 42;
    sharedTupleInt "shared tuple section existing forms unchanged"
      "main = case ((), (40), (,) 1 1, (,,) 0 0 0) of { ((), x, (y, z), (0, 0, 0)) -> x + y + z; _ -> 0 }" 42;
    sharedTupleInt "shared tuple section capture avoidance"
      "main = let { tuple0 = 10; tuple1 = 20 } in case ((tuple0,) 5, (, tuple0, , tuple1) 3 4, ((tuple0,),) 0) of { ((a, b), (c, d, e, f), (_, _)) -> a + b + c + d + e + f - 10 }" 42;
    sharedTupleInt "shared tuple section laziness and left-to-right order"
      "main = let { s1 = case (panic \"boom\" :: Int,) 42 of { (_, y) -> y }; s2 = case (, panic \"boom\" :: Int) 42 of { (x, _) -> x }; s3 = case (42,) (panic \"boom\" :: Int) of { (x, _) -> x }; ord = case (, 2, ) 100 58 of { (a, b, c) -> a - b - c } } in if s1 == 42 && s2 == 42 && s3 == 42 && ord == 40 then 42 else 0" 42;
    sharedTupleInt "shared tuple section polymorphism"
      "main = let { f = (, 1, ) } in case (f 40 True, f (\"ok\" :: String) 1) of { ((x, y, True), (s, z, w)) -> if s == (\"ok\" :: String) then x + y + z + w - 1 else 0; _ -> 0 }" 42;
    evalMlfTuple "mlf tuple section capture avoidance and laziness"
      "let { tuple0 = 10; tuple1 = 20 } in case ((tuple0,) 5, (, tuple0, , tuple1) 3 4, case (panic \"boom\",) 10 of { (_, y) -> y }, case (, panic \"boom\") 0 of { (x, _) -> x }) of { ((a, b), (c, d, e, f), s1, s2) -> a + b + c + d + e + f + s1 + s2 - 20 }" 42;
    check "tuple section arity 64 accepted, 65 and 40k commas rejected immediately on both profiles"
      (let {
        arityMsg file text = case P.parseExprWithProfile SharedHaskellV1 file text of {
          Left msg -> Lexer.textStartsAt msg 0 (file ++ ":") && recursiveContains "tuple arity must be between 2 and 64" msg;
          Right _ -> False
        };
        mlfArityMsg file text = case P.parseExprWithProfile MlfHaskellV1 file text of {
          Left msg -> Lexer.textStartsAt msg 0 (file ++ ":") && recursiveContains "tuple arity must be between 2 and 64" msg;
          Right _ -> False
        };
        nested = let { wrap n e = if n <= 0 then e else wrap (n - 1) ("(" ++ e ++ ",)") } in wrap 16 "1"
      } in
       isRight (P.parseExprWithProfile SharedHaskellV1 "A64.hs" ("(a" ++ repeatCommas 63 ++ ")")) &&
       isRight (P.parseExprWithProfile SharedHaskellV1 "A64.hs" ("(" ++ repeatCommas 63 ++ "a)")) &&
       isRight (P.parseExprWithProfile SharedHaskellV1 "A64.hs" ("(" ++ repeatCommas 63 ++ ")")) &&
       arityMsg "A65.hs" ("(a" ++ repeatCommas 64 ++ ")") &&
       arityMsg "A65.hs" ("(" ++ repeatCommas 64 ++ "a)") &&
       arityMsg "A65.hs" ("(" ++ repeatCommas 64 ++ ")") &&
       arityMsg "A40k.hs" ("(a" ++ repeatCommas 40000 ++ ")") &&
       arityMsg "A40k.hs" ("(" ++ repeatCommas 40000 ++ "a)") &&
       isRight (P.parseExprWithProfile MlfHaskellV1 "A64.emlf" ("(a" ++ repeatCommas 63 ++ ")")) &&
       isRight (P.parseExprWithProfile MlfHaskellV1 "A64.emlf" ("(" ++ repeatCommas 63 ++ "a)")) &&
       isRight (P.parseExprWithProfile MlfHaskellV1 "A64.emlf" ("(" ++ repeatCommas 63 ++ ")")) &&
       mlfArityMsg "A65.emlf" ("(a" ++ repeatCommas 64 ++ ")") &&
       mlfArityMsg "A65.emlf" ("(" ++ repeatCommas 64 ++ "a)") &&
       mlfArityMsg "A65.emlf" ("(" ++ repeatCommas 64 ++ ")") &&
       mlfArityMsg "A40k.emlf" ("(a" ++ repeatCommas 40000 ++ ")") &&
       mlfArityMsg "A40k.emlf" ("(" ++ repeatCommas 40000 ++ "a)") &&
       isRight (P.parseExprWithProfile SharedHaskellV1 "Nested16.hs" nested) &&
       isRight (P.parseExprWithProfile MlfHaskellV1 "Nested16.emlf" nested));
    mapM_ (\(label, text) -> do {
      sharedTupleParseReject ("shared tuple section negative: " ++ label) text;
      mlfTupleParseReject ("mlf tuple section negative: " ++ label) text
    }) [("lambda pattern (a,)", "f = \\(a,) -> a"),
        ("lambda pattern (,a)", "f = \\(,a) -> a"),
        ("case pattern (a,)", "f x = case x of { (a,) -> a }"),
        ("type (Int,)", "f :: (Int,)\nf = 1"),
        ("type (,Int)", "f :: (,Int)\nf = 1"),
        ("data field (Int,)", "data D = D (Int,)"),
        ("list [1,]", "main = [1,]"),
        ("list [,1]", "main = [,1]"),
        ("list [1, , 2]", "main = [1, , 2]"),
        ("unparenthesized (1 +,)", "main = (1 +,)"),
        ("unparenthesized (, + 1)", "main = (, + 1)")]
  };
  mlfArrowAndTypeSynonymChecks :: IO ();
  mlfArrowAndTypeSynonymChecks = let {
    intT = XCon "Int" [];
    boolT = XCon "Bool" [];
    arrKind = KArrow Star (KArrow Star Star);
    unaryKind = KArrow Star Star;
    containsText needle haystack =
      let {
        nLen = stringLength needle;
        hLen = stringLength haystack;
        scan i =
          if i + nLen > hLen then False
          else if Lexer.textStartsAt haystack i needle then True
          else scan (i + 1)
      } in scan 0;
    parseMod name text = P.parseModule (name ++ ".emlf") (mlfHeader ++ text);
    compileMlf mode libs text =
      C.compileModulesWithPrelude mode libs "ArrowSyn.emlf" (mlfHeader ++ text);
    checkCompiledInt label mode libs text expected = do {
      compiledRes <- compileMlf mode libs text;
      compiled <- recursiveRight label (mapLeft C.prettyError compiledRes);
      let { term = C.compiledTerm compiled };
      checkedCur <- recursiveRight (label ++ " X.Check") (Check.checkClosed term);
      checkedInd <- recursiveRight (label ++ " IndependentCheck") (Independent.checkClosed term);
      check (label ++ " X.Check vs IndependentCheck alphaEq")
        (XT.alphaEq checkedCur (C.inferredType compiled) &&
         IndependentType.alphaEq checkedInd (C.inferredType compiled) &&
         IndependentType.alphaEq checkedCur checkedInd);
      parsed <- recursiveRight (label ++ " xMLF round-trip parse") (XP.parseTerm "<arrow-xmlf>" (Pretty.prettyTerm term));
      rtCur <- recursiveRight (label ++ " xMLF round-trip X.Check") (Check.checkClosed parsed);
      rtInd <- recursiveRight (label ++ " xMLF round-trip IndependentCheck") (Independent.checkClosed parsed);
      check (label ++ " xMLF round-trip type and erasure")
        (XT.alphaEq rtCur checkedCur &&
         IndependentType.alphaEq rtInd checkedInd &&
         X.equalErased (X.erase term) (X.erase parsed));
      groundLocalInt label term expected
    };
    expectReject label mode libs text expectedPhase needle = do {
      res <- compileMlf mode libs text;
      check label (case res of {
        Left (CompileError actual msg) ->
          eqString (C.prettyPhase actual) expectedPhase &&
          (eqString needle "" || containsText needle msg);
        Right _ -> False
      })
    };
    roundTripXType ty = case XP.parseType (Pretty.prettyType ty) of {
      Right parsed -> XT.alphaEq parsed ty && IndependentType.alphaEq parsed ty;
      Left _ -> False
    };
    isRightKind expected res = case res of {
      Right actual -> Graph.equalKind actual expected;
      Left _ -> False
    };
    tyVar0 = XTyVar 0;
    tyVar1 = XTyVar 1
  } in do {
    -- 1. Mirror checks: Bootstrap.X.Type and Tests.IndependentType agree on (->)
    check "X.Type and IndependentType apply normalizes (->) a b to XArrow"
      (case (XT.apply (XCon "->" [intT]) boolT, IndependentType.apply (XCon "->" [intT]) boolT) of {
        (XArrow (XCon "Int" []) (XCon "Bool" []), XArrow (XCon "Int" []) (XCon "Bool" [])) -> True;
        _ -> False
      });
    check "X.Type and IndependentType applicationView exposes XCon -> [a] for XArrow"
      (case (XT.applicationView (XArrow intT boolT), IndependentType.applicationView (XArrow intT boolT)) of {
        (Just (XCon "->" [XCon "Int" []], XCon "Bool" []), Just (XCon "->" [XCon "Int" []], XCon "Bool" [])) -> True;
        _ -> False
      });
    check "X.Type and IndependentType alphaEq equates XArrow with XApply/XCon arrow spines"
      (let {
        arrow = XArrow intT boolT;
        app1 = XApply (XCon "->" [intT]) boolT;
        app2 = XApply (XApply (XCon "->" []) intT) boolT;
        con2 = XCon "->" [intT, boolT];
        con3 = XCon "->" [intT, boolT, intT]
      } in
        XT.alphaEq arrow app1 && IndependentType.alphaEq arrow app1 &&
        XT.alphaEq arrow app2 && IndependentType.alphaEq arrow app2 &&
        XT.alphaEq arrow con2 && IndependentType.alphaEq arrow con2 &&
        not (XT.alphaEq arrow con3) && not (IndependentType.alphaEq arrow con3));
    check "X.Type and IndependentType substitute and instantiateField normalize XCon -> [x, y]"
      (let {
        s1 = XT.substitute tyVar0 intT (XCon "->" [XVar tyVar0, boolT]);
        s2 = IndependentType.substitute tyVar0 intT (XCon "->" [XVar tyVar0, boolT]);
        env = M.fromList compareString [("a", intT), ("b", boolT)];
        f1 = XT.instantiateField env (Applied "->" [Parameter "a", Parameter "b"]);
        f2 = IndependentType.instantiateField env (Applied "->" [Parameter "a", Parameter "b"])
      } in
        case (s1, s2, f1, f2) of {
          (XArrow _ _, XArrow _ _, Right (XArrow _ _), Right (XArrow _ _)) ->
            XT.alphaEq s1 (XArrow intT boolT) && IndependentType.alphaEq s2 (XArrow intT boolT);
          _ -> False
        });
    check "X.Type and IndependentType kindOf agrees on (->) valid and invalid arities/kinds"
      (let {
        ds = Data.emptyDataEnv;
        b0 = M.empty;
        ok0 = isRightKind arrKind (XT.kindOf ds b0 (XCon "->" [])) &&
              isRightKind arrKind (IndependentType.kindOf ds b0 (XCon "->" []));
        ok1 = isRightKind unaryKind (XT.kindOf ds b0 (XCon "->" [intT])) &&
              isRightKind unaryKind (IndependentType.kindOf ds b0 (XCon "->" [intT]));
        ok2 = isRightKind Star (XT.kindOf ds b0 (XArrow intT boolT)) &&
              isRightKind Star (IndependentType.kindOf ds b0 (XArrow intT boolT));
        badNested = isLeft (XT.kindOf ds b0 (XCon "->" [XCon "->" [intT]])) &&
                    isLeft (IndependentType.kindOf ds b0 (XCon "->" [XCon "->" [intT]]));
        badArity = isLeft (XT.kindOf ds b0 (XCon "->" [intT, boolT, intT])) &&
                   isLeft (IndependentType.kindOf ds b0 (XCon "->" [intT, boolT, intT]));
        badArrowDom = isLeft (XT.kindOf ds b0 (XArrow (XCon "->" [intT]) boolT)) &&
                      isLeft (IndependentType.kindOf ds b0 (XArrow (XCon "->" [intT]) boolT));
        badVar = isLeft (XT.kindOf ds (M.singleton tyVar1 (XBotKind unaryKind)) (XArrow (XVar tyVar1) boolT)) &&
                 isLeft (IndependentType.kindOf ds (M.singleton tyVar1 (XBotKind unaryKind)) (XArrow (XVar tyVar1) boolT))
      } in ok0 && ok1 && ok2 && badNested && badArity && badArrowDom && badVar);

    -- 2. X.Pretty / X.Parser / Data.prettyDeclaration round-trips for (->)
    check "X.Pretty and X.Parser round-trip (->), (->) Int, DictFunctor ((->) Int), and Int -> Bool"
      (roundTripXType (XCon "->" []) &&
       roundTripXType (XCon "->" [intT]) &&
       roundTripXType (XCon "DictFunctor" [XCon "->" [intT]]) &&
       roundTripXType (XArrow intT boolT));
    check "X.Parser rejects (->) as value, pattern, or datatype constructor"
      (isLeft (XP.parseTerm "<bad-arrow-ctor>" "construct (->)()") &&
       isLeft (XP.parseTerm "<bad-arrow-data>" "data (->) = Mk;\n1") &&
       isLeft (XP.parseTerm "<bad-arrow-pat>" "case 1 return Int of { (->) -> 1 }"));
    check "Data.prettyDeclaration and X.Parser round-trip datatype field with Applied -> [r]"
      (let {
        decls = [ DataDeclK "Wrap" [("f", unaryKind), ("a", Star)] [ConstructorDecl "Wrap" [Application (Parameter "f") (Parameter "a")]]
                , DataDecl "FnWrap" ["r", "a"] [ConstructorDecl "FnWrap" [Applied "Wrap" [Applied "->" [Parameter "r"], Parameter "a"]]]
                ];
        term = XWithData decls (XIntTerm 42)
      } in case XP.parseTerm "<data-arrow>" (Pretty.prettyTerm term) of {
        Right parsed ->
          isRight (Check.checkClosed parsed) && isRight (Independent.checkClosed parsed);
        Left _ -> False
      });

    -- 3. ArtifactTypes (TY v1) lossless binary round-trip with 0 wire-format changes
    do {
      let {
        roots = [ XCon "->" []
                , XCon "->" [intT]
                , XCon "->" [intT, boolT]
                , XCon "DictFunctor" [XCon "->" [intT]]
                , XArrow intT boolT
                ]
      };
      budget <- recursiveRight "ArtifactTypes budget" (ArtifactTypes.start BinaryCodec.defaultLimits 1048576);
      encRes <- ArtifactTypes.encode budget roots;
      encoded <- recursiveRight "ArtifactTypes encode (->)" encRes;
      decRes <- ArtifactTypes.decode budget (fst encoded);
      decoded <- recursiveRight "ArtifactTypes decode (->)" decRes;
      check "ArtifactTypes TY v1 preserves raw (->) shapes losslessly"
        (eqList XT.alphaEq roots (fst decoded) &&
         eqList IndependentType.alphaEq roots (fst decoded) &&
         case fst decoded of {
           [XCon "->" [], XCon "->" [XCon "Int" []], XCon "->" [XCon "Int" [], XCon "Bool" []], XCon "DictFunctor" [XCon "->" [XCon "Int" []]], XArrow (XCon "Int" []) (XCon "Bool" [])] -> True;
           _ -> False
         })
    };

    -- 4. Elaborate.structuralPairs public signature, Graph.unify / Graph.unifyPretty controls (P1-1, P1-2, P1-3, P2-2)
    check "Elaborate.structuralPairs preserves its public 2-argument signature"
      (case Elaborate.structuralPairs (GArr 1 2) (GArr 3 4) of {
        [(1, 3), (2, 4)] -> True;
        _ -> False
      });
    check "Graph.unify arrow expansion, missing-node guard, higher-order kind guard, scope escape, and batch stress"
      (let {
        -- 4a: GArr Int Bool unified with GTyApp (GBotK (* -> *)) Bool -> f resolves to (->) Int
        gExpand = Graph.mkGraph
          (IM.fromList [ (0, Graph.mkNode (GGen 5) Nothing Flexible)
                       , (1, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
                       , (2, Graph.mkNode (GCon "Bool" []) (Just 0) Rigid)
                       , (3, Graph.mkNode (GArr 1 2) (Just 0) Flexible)
                       , (4, Graph.mkNode (GBotK unaryKind) (Just 0) Flexible)
                       , (5, Graph.mkNode (GTyApp 4 2) (Just 0) Flexible)
                       ])
          IM.empty 6;
        okExpand = case Graph.unify [(3, 5)] gExpand of {
          Right solved ->
            XT.alphaEq (Elaborate.typeAt solved 4) (XCon "->" [intT]) &&
            XT.alphaEq (Elaborate.typeAt solved 3) (XArrow intT boolT);
          Left _ -> False
        };
        -- 4b: Missing equation endpoints must fail BEFORE any arrow expansion (both orders, IDs 6 and 7)
        expectMissing expected res = case res of {
          Left msg -> eqString msg expected;
          Right _ -> False
        };
        okMissing =
          expectMissing "missing graph node 6" (Graph.unify [(3, 5), (6, 6)] gExpand) &&
          expectMissing "missing graph node 6" (Graph.unify [(6, 6), (3, 5)] gExpand) &&
          expectMissing "missing graph node 7" (Graph.unify [(3, 5), (7, 7)] gExpand) &&
          expectMissing "missing graph node 7" (Graph.unify [(7, 7), (3, 5)] gExpand) &&
          expectMissing "missing graph node 6" (Graph.unifyPretty [(3, 5), (6, 6)] gExpand) &&
          expectMissing "missing graph node 6" (Graph.unifyPretty [(6, 6), (3, 5)] gExpand) &&
          expectMissing "missing graph node 7" (Graph.unifyPretty [(3, 5), (7, 7)] gExpand) &&
          expectMissing "missing graph node 7" (Graph.unifyPretty [(7, 7), (3, 5)] gExpand);
        -- 4c: Maybe Bool vs Int -> Bool keeps exact mismatch without expanding GArr
        gMismatch = Graph.mkGraph
          (IM.fromList [ (0, Graph.mkNode (GGen 5) Nothing Flexible)
                       , (1, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
                       , (2, Graph.mkNode (GCon "Bool" []) (Just 0) Rigid)
                       , (3, Graph.mkNode (GArr 1 2) (Just 0) Rigid)
                       , (4, Graph.mkNode (GTyCon "Maybe" unaryKind) (Just 5) Rigid)
                       , (5, Graph.mkNode (GTyApp 4 2) (Just 0) Rigid)
                       ])
          IM.empty 6;
        okMismatch = case Graph.unifyPretty [(5, 3)] gMismatch of {
          Left msg -> eqString msg "type constructor mismatch: Maybe Bool versus Int -> Bool";
          Right _ -> False
        };
        -- 4d: Higher-order f :: (* -> *) -> * applied to Maybe must NOT expand GArr (exact baseline diagnostic)
        gHoKind = Graph.mkGraph
          (IM.fromList [ (0, Graph.mkNode (GGen 5) Nothing Flexible)
                       , (1, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
                       , (2, Graph.mkNode (GCon "Bool" []) (Just 0) Rigid)
                       , (3, Graph.mkNode (GArr 1 2) (Just 0) Flexible)
                       , (4, Graph.mkNode (GBotK (KArrow unaryKind Star)) (Just 0) Flexible)
                       , (5, Graph.mkNode (GTyApp 4 6) (Just 0) Flexible)
                       , (6, Graph.mkNode (GTyCon "Maybe" unaryKind) (Just 5) Rigid)
                       ])
          IM.empty 7;
        okHoKind = case Graph.unifyPretty [(5, 3)] gHoKind of {
          Left msg -> eqString msg "type constructor mismatch: a Maybe versus Int -> Bool";
          Right _ -> False
        };
        -- 4e: 3-layer GTyApp head (h :: * -> * -> * -> *) must NOT expand GArr
        gDeep3 = Graph.mkGraph
          (IM.fromList [ (0, Graph.mkNode (GGen 7) Nothing Flexible)
                       , (1, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
                       , (2, Graph.mkNode (GCon "Bool" []) (Just 0) Rigid)
                       , (3, Graph.mkNode (GArr 1 2) (Just 0) Flexible)
                       , (4, Graph.mkNode (GBotK (KArrow Star arrKind)) (Just 0) Flexible)
                       , (5, Graph.mkNode (GTyApp 4 1) (Just 6) Rigid)
                       , (6, Graph.mkNode (GTyApp 5 1) (Just 7) Rigid)
                       , (7, Graph.mkNode (GTyApp 6 2) (Just 0) Flexible)
                       ])
          IM.empty 8;
        okDeep3 = case Graph.unifyPretty [(7, 3)] gDeep3 of {
          Left msg -> containsText "type constructor mismatch" msg;
          Right _ -> False
        };
        -- 4f: Left-to-right diagnostic precedence: earlier non-arrow mismatch wins without expanding later arrow
        okLeftToRight = case Graph.unifyPretty [(1, 2), (3, 5)] gExpand of {
          Left msg -> eqString msg "type constructor mismatch: Int versus Bool";
          Right _ -> False
        };
        -- 4g: GTyApp (f :: * -> *) (a :: *) vs rigid (forall x. x -> x) must reject raising protected x
        gEscape = Graph.mkGraph
          (IM.fromList [ (0, Graph.mkNode (GGen 5) Nothing Flexible)
                       , (1, Graph.mkNode (GArr 2 2) (Just 0) Rigid)
                       , (2, Graph.mkNode GBot (Just 1) Flexible)
                       , (3, Graph.mkNode (GBotK unaryKind) (Just 0) Flexible)
                       , (4, Graph.mkNode GBot (Just 0) Flexible)
                       , (5, Graph.mkNode (GTyApp 3 4) (Just 0) Flexible)
                       ])
          IM.empty 6;
        okEscape = case Graph.unify [(1, 5)] gEscape of {
          Left msg -> containsText "cannot raise a protected type variable" msg;
          Right _ -> False
        };
        -- 4h: Batch stress: 32 independent GArr vs GTyApp pairs solved in a single unify batch
        batchCount = 32;
        batchNodes =
          IM.fromList
            ( (0, Graph.mkNode (GGen 3) Nothing Flexible)
            : (1, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
            : (2, Graph.mkNode (GCon "Bool" []) (Just 0) Rigid)
            : concatMap
                (\i ->
                  let { base = 3 + i * 3 }
                   in [ (base, Graph.mkNode (GArr 1 2) (Just 0) Flexible)
                      , (base + 1, Graph.mkNode (GBotK unaryKind) (Just 0) Flexible)
                      , (base + 2, Graph.mkNode (GTyApp (base + 1) 2) (Just 0) Flexible)
                      ])
                (range 0 (batchCount - 1))
            );
        batchEqs = map (\i -> let { base = 3 + i * 3 } in (base, base + 2)) (range 0 (batchCount - 1));
        gBatch = Graph.mkGraph batchNodes IM.empty (3 + batchCount * 3);
        okBatch = case Graph.unify batchEqs gBatch of {
          Right solved ->
            all (\i -> XT.alphaEq (Elaborate.typeAt solved (3 + i * 3 + 1)) (XCon "->" [intT]))
              (range 0 (batchCount - 1));
          Left _ -> False
        };
        -- 4i (P0-1): Simple deep GArr chain preserves fast path without non-tail kindsAt recursion
        deepN = 256;
        gDeepSimple = Graph.mkGraph
          (IM.fromList
            ( (0, Graph.mkNode (GGen 1) Nothing Flexible)
            : (1, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
            : (2, Graph.mkNode (GCon "Bool" []) (Just 0) Rigid)
            : map (\i -> (i, Graph.mkNode (GArr 1 (i - 1)) (Just 0) Flexible)) (range 3 deepN)
            ))
          IM.empty (deepN + 1);
        okDeepSimple =
          (case Graph.unifyPretty [(1, 2), (deepN, deepN)] gDeepSimple of {
            Left msg -> eqString msg "type constructor mismatch: Int versus Bool";
            Right _ -> False
          }) &&
          (case Solver.solveGeneratedPretty gDeepSimple [(1, 2), (deepN, deepN - 1)] [] of {
            Left msg -> eqString msg "type constructor mismatch: Int versus Bool";
            Right _ -> False
          });
        -- 4j (P0-2): Fresh-area wide GCon batch expansion through Solver.runInstantiation + shared GArr dedup
        wideK = 32;
        -- 0=GGen tBase (outer scope), 1=GGen 3 (inner source scope), 2=GCon Int (at 0),
        -- 3=GCon Wide [4..4+wideK-1] (at 1), 4..4+wideK-1=GArr 2 2 (at 3),
        -- tBase=4+wideK: tBase=GCon Wide [apps...] (at 0), f_i = GBotK unaryKind (at 0), app_i = GTyApp f_i 2 (at 0)
        srcArrIds = map (\i -> 4 + i) (range 0 (wideK - 1));
        tBase = 4 + wideK;
        tgtAppIds = map (\i -> tBase + 1 + i * 2 + 1) (range 0 (wideK - 1));
        gWideFresh = Graph.mkGraph
          (IM.fromList
            ( (0, Graph.mkNode (GGen tBase) Nothing Flexible)
            : (1, Graph.mkNode (GGen 3) (Just 0) Flexible)
            : (2, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
            : (3, Graph.mkNode (GCon "Wide" srcArrIds) (Just 1) Flexible)
            : (tBase, Graph.mkNode (GCon "Wide" tgtAppIds) (Just 0) Flexible)
            : append
                (map (\i -> (4 + i, Graph.mkNode (GArr 2 2) (Just 3) Flexible)) (range 0 (wideK - 1)))
                (concatMap
                  (\i ->
                    let { fId = tBase + 1 + i * 2; aId = fId + 1 }
                     in [ (fId, Graph.mkNode (GBotK unaryKind) (Just 0) Flexible)
                        , (aId, Graph.mkNode (GTyApp fId 2) (Just 0) Flexible)
                        ])
                  (range 0 (wideK - 1)))
            ))
          IM.empty (tBase + 1 + wideK * 2);
        okWideFresh = case Solver.prepare gWideFresh of {
          Right s0 -> case Solver.runInstantiation (Solver.ExpandOne Solver.emptyUnificationCache 1 tBase s0) of {
            Right (s1, _) ->
              let { gSolved = Solver.solverGraph s1 }
               in all (\i -> XT.alphaEq (Elaborate.typeAt gSolved (tBase + 1 + i * 2)) (XCon "->" [intT]))
                    (range 0 (wideK - 1));
            Left _ -> False
          };
          Left _ -> False
        };
        -- 4k (P2-1): Reverse-shared batch (32 distinct GArr 1 2 paired with ONE GTyApp f 2) + 32 GTyApp vs ONE GArr
        gRevBatch = Graph.mkGraph
          (IM.fromList
            ( (0, Graph.mkNode (GGen 4) Nothing Flexible)
            : (1, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
            : (2, Graph.mkNode (GCon "Bool" []) (Just 0) Rigid)
            : (3, Graph.mkNode (GBotK unaryKind) (Just 0) Flexible)
            : (4, Graph.mkNode (GTyApp 3 2) (Just 0) Flexible)
            : map (\i -> (5 + i, Graph.mkNode (GArr 1 2) (Just 0) Flexible)) (range 0 (batchCount - 1))
            ))
          IM.empty (5 + batchCount);
        okRevBatch = case Graph.unify (map (\i -> (5 + i, 4)) (range 0 (batchCount - 1))) gRevBatch of {
          Right solved -> XT.alphaEq (Elaborate.typeAt solved 3) (XCon "->" [intT]);
          Left _ -> False
        };
        -- 4l (P0-3): Wrong-kind GTyCon "->" (* -> * -> * -> *) rejected by Graph.unify, groundInstance, instantiateClosed, instantiateClosedPrepared
        gBadArrowKind = Graph.mkGraph
          (IM.fromList [ (0, Graph.mkNode (GGen 3) Nothing Flexible)
                       , (1, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
                       , (2, Graph.mkNode (GCon "Bool" []) (Just 0) Rigid)
                       , (3, Graph.mkNode (GArr 1 2) (Just 0) Rigid)
                       , (4, Graph.mkNode (GTyCon "->" (KArrow Star arrKind)) (Just 0) Rigid)
                       , (5, Graph.mkNode (GTyApp 4 1) (Just 0) Rigid)
                       , (6, Graph.mkNode (GTyApp 5 2) (Just 0) Rigid)
                       ])
          IM.empty 7;
        okBadArrowKind =
          isLeft (Graph.unify [(3, 6)] gBadArrowKind) &&
          not (Solver.groundInstance gBadArrowKind 0 6) &&
          (case Solver.prepare gBadArrowKind of {
            Right s0 ->
              isLeft (Solver.instantiateClosed 0 6 s0) &&
              isLeft (Solver.instantiateClosedPrepared 0 6 s0);
            Left _ -> False
          });
        -- 4m (P1-1): Trailing equation (3, 12) must NEVER perturb failing prefix [(9, 7), (10, 8)] diagnostic
        gDrift = Graph.mkGraph
          (IM.fromList [ (0, Graph.mkNode (GGen 9) Nothing Flexible)
                       , (1, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
                       , (2, Graph.mkNode (GCon "Bool" []) (Just 0) Rigid)
                       , (3, Graph.mkNode (GArr 1 2) (Just 0) Flexible)
                       , (4, Graph.mkNode (GTyCon "Maybe" unaryKind) (Just 5) Rigid)
                       , (5, Graph.mkNode (GTyApp 4 2) (Just 0) Flexible)
                       , (6, Graph.mkNode (GBotK unaryKind) (Just 0) Flexible)
                       , (7, Graph.mkNode (GTyApp 6 2) (Just 0) Flexible)
                       , (8, Graph.mkNode (GTyApp 6 2) (Just 0) Flexible)
                       , (9, Graph.mkNode (GArr 3 2) (Just 0) Flexible)
                       , (10, Graph.mkNode (GArr 5 2) (Just 0) Flexible)
                       , (11, Graph.mkNode (GBotK unaryKind) (Just 0) Flexible)
                       , (12, Graph.mkNode (GTyApp 11 2) (Just 0) Flexible)
                       ])
          IM.empty 13;
        wantDrift = "type constructor mismatch: Maybe Bool versus Int -> Bool";
        okDrift =
          (case Graph.unifyPretty [(9, 7), (10, 8)] gDrift of {
            Left msg -> eqString msg wantDrift;
            Right _ -> False
          }) &&
          (case Graph.unifyPretty [(9, 7), (10, 8), (3, 12)] gDrift of {
            Left msg -> eqString msg wantDrift;
            Right _ -> False
          }) &&
          (case Solver.solveGeneratedPretty gDrift [(9, 7), (10, 8), (3, 12)] [] of {
            Left msg -> eqString msg wantDrift;
            Right _ -> False
          });
        -- 4n (R3 P0-1): Multi-round 2-chain batch expansion (strictly tail-recursive) — success and trailing conflict
        -- Chain A: 3..3+chainN-1, fA = 3+chainN, tA = 4+chainN
        -- Chain B: 5+chainN..5+2*chainN-1, fB = 5+2*chainN, tB = 6+2*chainN
        chainN = 12;
        aStart = 3;
        fA = aStart + chainN;
        tA = fA + 1;
        bStart = tA + 1;
        fB = bStart + chainN;
        tB = fB + 1;
        gMultiRound = Graph.mkGraph
          (IM.fromList
            ( (0, Graph.mkNode (GGen aStart) Nothing Flexible)
            : (1, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
            : (2, Graph.mkNode (GCon "Bool" []) (Just 0) Rigid)
            : (fA, Graph.mkNode (GBotK unaryKind) (Just 0) Flexible)
            : (tA, Graph.mkNode (GTyApp fA 2) (Just 0) Flexible)
            : (fB, Graph.mkNode (GBotK unaryKind) (Just 0) Flexible)
            : (tB, Graph.mkNode (GTyApp fB 2) (Just 0) Flexible)
            : append
                (map (\i -> (aStart + i, Graph.mkNode (GArr 1 2) (Just 0) Flexible)) (range 0 (chainN - 1)))
                (map (\i -> (bStart + i, Graph.mkNode (GArr 1 2) (Just 0) Flexible)) (range 0 (chainN - 1)))
            ))
          IM.empty (tB + 1);
        chainEqs start tNode =
          append
            (map (\i -> (start + i, start + i - 1)) (range 1 (chainN - 1)))
            [(start + chainN - 1, tNode)];
        multiEqs = append (chainEqs aStart tA) (chainEqs bStart tB);
        multiFailEqs = append multiEqs [(1, 2)];
        okMultiRound =
          (case Graph.unify multiEqs gMultiRound of {
            Right solved ->
              XT.alphaEq (Elaborate.typeAt solved fA) (XCon "->" [intT]) &&
              XT.alphaEq (Elaborate.typeAt solved fB) (XCon "->" [intT]);
            Left _ -> False
          }) &&
          (case Graph.unifyPretty multiFailEqs gMultiRound of {
            Left msg -> eqString msg "type constructor mismatch: Int versus Bool";
            Right _ -> False
          }) &&
          (case Solver.solveGeneratedPretty gMultiRound multiEqs [] of {
            Right solved ->
              let { gS = Solver.solverGraph solved }
               in XT.alphaEq (Elaborate.typeAt gS fA) (XCon "->" [intT]) &&
                  XT.alphaEq (Elaborate.typeAt gS fB) (XCon "->" [intT]);
            Left _ -> False
          }) &&
          (case Solver.solveGeneratedPretty gMultiRound multiFailEqs [] of {
            Left msg -> eqString msg "type constructor mismatch: Int versus Bool";
            Right _ -> False
          });
        -- 4o (R3 P0-1): Multi-round instantiation through Solver.runInstantiation (fresh-region & old-region, success & trailing conflict)
        instN = 6;
        -- Fresh-region multi-round: two chains in source (under GGen 1), paired against X_i / T in target (under GGen 0)
        -- 0=GGen tgtRoot, 1=GGen srcRoot (at 0), 2=Int (at 0), 3=Bool (at 0), 4=srcRoot (at 1), 5=tgtRoot (at 0)
        -- Chain A arrows: 6..6+instN-1 (at 4), Chain B arrows: 6+instN..6+2*instN-1 (at 4)
        -- X_A: xBase..xBase+instN-2 (at 0), fA, tA; X_B: ... fB, tB
        mA0 = 6;
        mB0 = mA0 + instN;
        xA0 = mB0 + instN;
        mfA = xA0 + instN - 1;
        mtA = mfA + 1;
        xB0 = mtA + 1;
        mfB = xB0 + instN - 1;
        mtB = mfB + 1;
        chainSrcIds start =
          append
            (concatMap (\i -> [start + i, start + i + 1]) (range 0 (instN - 2)))
            [start + instN - 1];
        chainTgtIds x0 tId =
          append
            (concatMap (\i -> [x0 + i, x0 + i]) (range 0 (instN - 2)))
            [tId];
        mkInstMultiGraph trailSrc trailTgt =
          Graph.mkGraph
            (IM.fromList
              ( (0, Graph.mkNode (GGen 5) Nothing Flexible)
              : (1, Graph.mkNode (GGen 4) (Just 0) Flexible)
              : (2, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
              : (3, Graph.mkNode (GCon "Bool" []) (Just 0) Rigid)
              : (4, Graph.mkNode (GCon "Wide" (append (append (chainSrcIds mA0) (chainSrcIds mB0)) trailSrc)) (Just 1) Flexible)
              : (5, Graph.mkNode (GCon "Wide" (append (append (chainTgtIds xA0 mtA) (chainTgtIds xB0 mtB)) trailTgt)) (Just 0) Flexible)
              : (mfA, Graph.mkNode (GBotK unaryKind) (Just 0) Flexible)
              : (mtA, Graph.mkNode (GTyApp mfA 3) (Just 0) Flexible)
              : (mfB, Graph.mkNode (GBotK unaryKind) (Just 0) Flexible)
              : (mtB, Graph.mkNode (GTyApp mfB 3) (Just 0) Flexible)
              : append
                  (append
                    (map (\i -> (mA0 + i, Graph.mkNode (GArr 2 3) (Just 4) Flexible)) (range 0 (instN - 1)))
                    (map (\i -> (mB0 + i, Graph.mkNode (GArr 2 3) (Just 4) Flexible)) (range 0 (instN - 1))))
                  (append
                    (map (\i -> (xA0 + i, Graph.mkNode GBot (Just 0) Flexible)) (range 0 (instN - 2)))
                    (map (\i -> (xB0 + i, Graph.mkNode GBot (Just 0) Flexible)) (range 0 (instN - 2))))
              ))
            IM.empty (mtB + 1);
        -- Old-region multi-round: arrows in target (old region at 0), X_i / T in source (at 4)
        chainOldSrcIds x0 tId =
          append
            (concatMap (\i -> [x0 + i, x0 + i]) (range 0 (instN - 2)))
            [tId];
        chainOldTgtIds start =
          append
            (concatMap (\i -> [start + i + 1, start + i]) (range 0 (instN - 2)))
            [start + instN - 1];
        mkInstMultiOldGraph trailSrc trailTgt =
          Graph.mkGraph
            (IM.fromList
              ( (0, Graph.mkNode (GGen 5) Nothing Flexible)
              : (1, Graph.mkNode (GGen 4) (Just 0) Flexible)
              : (2, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
              : (3, Graph.mkNode (GCon "Bool" []) (Just 0) Rigid)
              : (4, Graph.mkNode (GCon "Wide" (append (append (chainOldSrcIds xA0 mtA) (chainOldSrcIds xB0 mtB)) trailSrc)) (Just 1) Flexible)
              : (5, Graph.mkNode (GCon "Wide" (append (append (chainOldTgtIds mA0) (chainOldTgtIds mB0)) trailTgt)) (Just 0) Flexible)
              : (mfA, Graph.mkNode (GBotK unaryKind) (Just 4) Flexible)
              : (mtA, Graph.mkNode (GTyApp mfA 3) (Just 4) Flexible)
              : (mfB, Graph.mkNode (GBotK unaryKind) (Just 4) Flexible)
              : (mtB, Graph.mkNode (GTyApp mfB 3) (Just 4) Flexible)
              : append
                  (append
                    (map (\i -> (mA0 + i, Graph.mkNode (GArr 2 3) (Just 0) Flexible)) (range 0 (instN - 1)))
                    (map (\i -> (mB0 + i, Graph.mkNode (GArr 2 3) (Just 0) Flexible)) (range 0 (instN - 1))))
                  (append
                    (map (\i -> (xA0 + i, Graph.mkNode GBot (Just 4) Flexible)) (range 0 (instN - 2)))
                    (map (\i -> (xB0 + i, Graph.mkNode GBot (Just 4) Flexible)) (range 0 (instN - 2))))
              ))
            IM.empty (mtB + 1);
        runExpandOk g = case Solver.prepare g of {
          Right s0 -> case Solver.runInstantiation (Solver.ExpandOne Solver.emptyUnificationCache 1 5 s0) of {
            Right _ -> True;
            Left _ -> False
          };
          Left _ -> False
        };
        runExpandFailPretty g = case Solver.prepare g of {
          Right s0 -> case Solver.runInstantiationUsing True (Solver.ExpandOne Solver.emptyUnificationCache 1 5 s0) of {
            Left msg -> eqString msg "type constructor mismatch: Int versus Bool";
            Right _ -> False
          };
          Left _ -> False
        };
        okInstMulti =
          runExpandOk (mkInstMultiGraph [] []) &&
          runExpandFailPretty (mkInstMultiGraph [2] [3]) &&
          runExpandOk (mkInstMultiOldGraph [] []) &&
          runExpandFailPretty (mkInstMultiOldGraph [2] [3]);
        -- 4p (R3 P2-1): Near-maxInt nextId supply must not panic on speculative multi-arrow batch
        gNearMax = Graph.mkGraph
          (IM.fromList [ (0, Graph.mkNode (GGen 3) Nothing Flexible)
                       , (1, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
                       , (2, Graph.mkNode (GCon "Bool" []) (Just 0) Rigid)
                       , (3, Graph.mkNode (GArr 1 2) (Just 0) Flexible)
                       , (4, Graph.mkNode (GBotK arrKind) (Just 0) Flexible)
                       , (5, Graph.mkNode (GTyApp 4 1) (Just 0) Flexible)
                       , (6, Graph.mkNode (GTyApp 5 2) (Just 0) Flexible)
                       , (7, Graph.mkNode (GTyCon "Pair" arrKind) (Just 0) Rigid)
                       , (8, Graph.mkNode (GArr 1 2) (Just 0) Flexible)
                       , (9, Graph.mkNode (GBotK unaryKind) (Just 0) Flexible)
                       , (10, Graph.mkNode (GTyApp 9 2) (Just 0) Flexible)
                       ])
          IM.empty 9223372036854775805;
        okNearMax = case Graph.unifyPretty [(3, 6), (4, 7), (8, 10)] gNearMax of {
          Left msg -> containsText "Pair" msg && containsText "(->)" msg;
          Right _ -> False
        };
        -- 4q (R4 P2-1): Mixed [fresh, single old] must still replay cleanly on failure (exact raw diagnostic)
        gMixedOrder = Graph.mkGraph
          (IM.fromList [ (0, Graph.mkNode (GGen 5) Nothing Flexible)
                       , (1, Graph.mkNode (GGen 4) (Just 0) Flexible)
                       , (2, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
                       , (3, Graph.mkNode (GCon "Bool" []) (Just 0) Rigid)
                       , (4, Graph.mkNode (GCon "Wide" [6, 10, 12]) (Just 1) Flexible)
                       , (5, Graph.mkNode (GCon "Wide" [15, 15, 16]) (Just 0) Flexible)
                       , (6, Graph.mkNode (GArr 2 3) (Just 4) Flexible)
                       , (7, Graph.mkNode (GTyCon "K" (KArrow Star arrKind)) (Just 4) Rigid)
                       , (8, Graph.mkNode (GTyApp 7 2) (Just 4) Flexible)
                       , (9, Graph.mkNode (GTyApp 8 2) (Just 4) Flexible)
                       , (10, Graph.mkNode (GTyApp 9 3) (Just 4) Flexible)
                       , (11, Graph.mkNode (GBotK unaryKind) (Just 4) Flexible)
                       , (12, Graph.mkNode (GTyApp 11 3) (Just 4) Flexible)
                       , (13, Graph.mkNode (GBotK arrKind) (Just 0) Flexible)
                       , (14, Graph.mkNode (GTyApp 13 2) (Just 0) Flexible)
                       , (15, Graph.mkNode (GTyApp 14 3) (Just 0) Flexible)
                       , (16, Graph.mkNode (GArr 2 3) (Just 0) Flexible)
                       ])
          IM.empty 17;
        gMixedPrefix = Graph.mkGraph
          (IM.insert 16 (Graph.mkNode GBot (Just 0) Flexible) (Graph.nodes gMixedOrder))
          IM.empty 17;
        okMixedOrder = case (Solver.prepare gMixedOrder, Solver.prepare gMixedPrefix) of {
          (Right sFull, Right sPref) ->
            case ( Solver.runInstantiation (Solver.ExpandOne Solver.emptyUnificationCache 1 5 sFull)
                 , Solver.runInstantiation (Solver.ExpandOne Solver.emptyUnificationCache 1 5 sPref) ) of {
              (Left mFull, Left mPref) -> eqString mFull mPref;
              _ -> False
            };
          _ -> False
        };
        -- 4r (R4 P2-2a): Direct & Solver multi-round near-maxInt (nextId = M-4) replay cleanly without exhausting supply
        gNearMax2 = Graph.mkGraph
          (IM.insert 11 (Graph.mkNode (GArr 1 2) (Just 0) Flexible) (Graph.nodes gNearMax))
          IM.empty 9223372036854775803;
        okNearMax2 =
          (case Graph.unifyPretty [(3, 11), (3, 6), (4, 7), (8, 10)] gNearMax2 of {
            Left msg -> containsText "Pair" msg && containsText "(->)" msg;
            Right _ -> False
          }) &&
          (case Solver.prepare gNearMax2 of {
            Right s0 -> case Solver.solverUnifyPretty [(3, 11), (3, 6), (4, 7), (8, 10)] s0 of {
              Left msg -> containsText "Pair" msg && containsText "(->)" msg;
              Right _ -> False
            };
            Left _ -> False
          });
        -- 4s (R4 P2-2b): Instantiation near-maxInt (nextId = M-10) accounts for re-copy budget
        gNearMaxInst = Graph.mkGraph
          (IM.fromList [ (0, Graph.mkNode (GGen 5) Nothing Flexible)
                       , (1, Graph.mkNode (GGen 4) (Just 0) Flexible)
                       , (2, Graph.mkNode (GCon "Int" []) (Just 0) Rigid)
                       , (3, Graph.mkNode (GCon "Bool" []) (Just 0) Rigid)
                       , (4, Graph.mkNode (GCon "Wide" [8, 8, 10]) (Just 1) Flexible)
                       , (5, Graph.mkNode (GCon "Wide" [11, 14, 15]) (Just 0) Flexible)
                       , (6, Graph.mkNode (GBotK arrKind) (Just 4) Flexible)
                       , (7, Graph.mkNode (GTyApp 6 2) (Just 4) Flexible)
                       , (8, Graph.mkNode (GTyApp 7 3) (Just 4) Flexible)
                       , (9, Graph.mkNode (GBotK unaryKind) (Just 4) Flexible)
                       , (10, Graph.mkNode (GTyApp 9 3) (Just 4) Flexible)
                       , (11, Graph.mkNode (GArr 2 3) (Just 0) Flexible)
                       , (12, Graph.mkNode (GTyCon "Pair" arrKind) (Just 0) Rigid)
                       , (13, Graph.mkNode (GTyApp 12 2) (Just 0) Flexible)
                       , (14, Graph.mkNode (GTyApp 13 3) (Just 0) Flexible)
                       , (15, Graph.mkNode (GArr 2 3) (Just 0) Flexible)
                       ])
          IM.empty 9223372036854775797;
        okNearMaxInst = case Solver.prepare gNearMaxInst of {
          Right s0 -> case Solver.runInstantiationUsing True (Solver.ExpandOne Solver.emptyUnificationCache 1 5 s0) of {
            Left msg -> containsText "Pair" msg && containsText "(->)" msg;
            Right _ -> False
          };
          Left _ -> False
        }
      } in okExpand && okMissing && okMismatch && okHoKind && okDeep3 && okLeftToRight && okEscape && okBatch && okDeepSimple && okWideFresh && okRevBatch && okBadArrowKind && okDrift && okMultiRound && okInstMulti && okNearMax && okMixedOrder && okNearMax2 && okNearMaxInst);

    -- 5. Full end-to-end ((->) r) Functor/Applicative/Monad/MonadReader + Category (->) + oversaturated synonyms
    checkCompiledInt "((->) r) Prelude Functor/Applicative/Monad + custom MonadReader r + Category (->)" ImplicitPrelude M.empty
      (unlines
        [ "module Main where"
        , "class Monad m => MonadReader r (m :: * -> *) where"
        , "  ask :: m r"
        , "  local :: forall a. (r -> r) -> m a -> m a"
        , "instance Functor ((->) r) where"
        , "  fmap f g = \\r -> f (g r)"
        , "instance Applicative ((->) r) where"
        , "  pure x = \\_ -> x"
        , "  (<*>) mf mx = \\r -> mf r (mx r)"
        , "instance Monad ((->) r) where"
        , "  (>>=) m k = \\r -> k (m r) r"
        , "instance MonadReader r ((->) r) where"
        , "  ask = \\r -> r"
        , "  local f m = \\r -> m (f r)"
        , "class Category (cat :: * -> * -> *) where"
        , "  idCat :: forall a. cat a a"
        , "  compCat :: forall a b c. cat b c -> cat a b -> cat a c"
        , "instance Category (->) where"
        , "  idCat = \\x -> x"
        , "  compCat f g = \\x -> f (g x)"
        , "readerProg :: forall (m :: * -> *). MonadReader Int m => m Int"
        , "readerProg = do"
        , "  a <- ask"
        , "  b <- local (\\r -> r * 2) ask"
        , "  c <- fmap (\\x -> x + 2) (pure 5)"
        , "  pure (a + b + c)"
        , "data Wrap (f :: * -> *) a = Wrap (f a)"
        , "data FnWrap r a = FnWrap (Wrap ((->) r) a)"
        , "data ArrBox a b = ArrBox ((->) a b)"
        , "runFnWrap :: forall r a. FnWrap r a -> r -> a"
        , "runFnWrap (FnWrap (Wrap f)) r = f r"
        , "runArrBox :: forall a b. ArrBox a b -> a -> b"
        , "runArrBox (ArrBox f) x = f x"
        , "main :: Int"
        , "main = let"
        , "  v1 = readerProg 5"
        , "  v2 = (compCat (\\x -> x + 3) idCat) 4"
        , "  v3 = runFnWrap (FnWrap (Wrap (\\x -> x + 1))) 5"
        , "  v4 = runArrBox (ArrBox (\\x -> x * 2)) 3"
        , "  in v1 + v2 + v3 + v4"
        ]) 41;

    checkCompiledInt "oversaturated higher-order type synonyms (State s a, CallCC m (t m a) b, ReaderFn r, Arr, App)" ImplicitPrelude M.empty
      (unlines
        [ "module Main where"
        , "data Identity a = Identity a"
        , "runIdentity (Identity x) = x"
        , "data StateT s (m :: * -> *) a = StateT (s -> m (a, s))"
        , "runStateT (StateT f) s = f s"
        , "type State s = StateT s Identity"
        , "data Machine s a = Machine (State s a)"
        , "runState :: forall s a. State s a -> s -> (a, s)"
        , "runState st s = runIdentity (runStateT st s)"
        , "type CallCC m a b = ((a -> m b) -> m a) -> m a"
        , "liftCallCC :: forall (t :: (* -> *) -> * -> *) (m :: * -> *) a b."
        , "  (forall x. m (t m x) -> t m x) ->"
        , "  (forall x. t m x -> m (t m x)) ->"
        , "  (forall x. m x -> t m x) ->"
        , "  (forall x. x -> t m x) ->"
        , "  CallCC m (t m a) b -> CallCC (t m) a b"
        , "liftCallCC wrap unwrap lift pureT cc f ="
        , "  wrap (cc (\\c -> unwrap (f (\\a -> lift (c (pureT a))))))"
        , "liftCallCCState :: forall (m :: * -> *) s a b. CallCC m (a, s) (b, s) -> CallCC (StateT s m) a b"
        , "liftCallCCState cc f ="
        , "  StateT (\\s -> cc (\\c -> runStateT (f (\\a -> StateT (\\s' -> c (a, s')))) s))"
        , "type ReaderFn r = (->) r"
        , "type Arr = (->)"
        , "type App f a = f a"
        , "class LocalMap (f :: * -> *) where { lmap :: forall a b. (a -> b) -> f a -> f b }"
        , "instance LocalMap ((->) r) where { lmap f g = \\r -> f (g r) }"
        , "applyReaderFn :: ReaderFn Int Int -> Int -> Int"
        , "applyReaderFn f x = f x"
        , "applyArr :: Arr Int Int -> Int -> Int"
        , "applyArr f x = f x"
        , "applyAppFn :: App ((->) Int) Int -> Int -> Int"
        , "applyAppFn f x = f x"
        , "applyAppState :: App (State Int) Int -> Int -> Int"
        , "applyAppState st s = case runState st s of { (a, s') -> a + s' }"
        , "main :: Int"
        , "main = let"
        , "  m = Machine (StateT (\\s -> Identity (s + 4, s + 1)))"
        , "  a1 = case m of { Machine st -> applyAppState st 3 }"
        , "  a2 = applyReaderFn (applyArr (lmap (\\x -> x + 2) (\\r -> r * 3))) 2"
        , "  a3 = applyAppFn (\\x -> x + 5) 4"
        , "  stCC = liftCallCCState (\\k -> k (\\p -> Identity p)) (\\exit -> StateT (\\s -> runStateT (exit (s + 10)) (s + 2)))"
        , "  a4 = case runState stCC 1 of { (x, y) -> x + y }"
        , "  in a1 + a2 + a3 + a4"
        ]) 42;

    -- 6. shared-haskell-v1 syntax support for (->)
    checkIO "shared-haskell-v1 supports (->) type constructor in signatures and fields"
      (evaluatesInt
        (unlines
          [ "data Wrap (f :: * -> *) a = Wrap (f a)"
          , "applyFn :: (->) Int Int -> Int -> Int"
          , "applyFn f x = f x"
          , "unwrapFn :: Wrap ((->) Int) Int -> Int -> Int"
          , "unwrapFn (Wrap f) x = f x"
          , "main = addInt (applyFn (\\x -> addInt x 10) 10) (unwrapFn (Wrap (\\x -> addInt x 12)) 10)"
          ])
        42);

    -- 7. Cross-crate sealed MLFCI wire, text, and V2 envelope round-trip with ((->) r), (->), datatype field, and oversaturated State s a
    do {
      pBuiltin <- recursiveRight "prepare builtin prelude for M1-D crates" Artifact.builtinPrelude;
      let {
        pBase = [("/builtin/prelude.mlfci", Artifact.objectInterface pBuiltin)];
        libSrc = unlines
          [ "module Trans (Identity(..), runIdentity, StateT(..), runStateT, State, runState, ReaderFn, Wrap(..), FnWrap(..), runFnWrap, LocalCategory(..), MonadReader(..)) where"
          , "class Monad m => MonadReader r (m :: * -> *) where"
          , "  ask :: m r"
          , "  local :: forall a. (r -> r) -> m a -> m a"
          , "class LocalCategory (k :: * -> * -> *) where"
          , "  idCat :: forall a. k a a"
          , "  compCat :: forall a b c. k b c -> k a b -> k a c"
          , "instance Functor ((->) r) where"
          , "  fmap f g = \\r -> f (g r)"
          , "instance Applicative ((->) r) where"
          , "  pure x = \\_ -> x"
          , "  (<*>) mf mx = \\r -> mf r (mx r)"
          , "instance Monad ((->) r) where"
          , "  (>>=) m k = \\r -> k (m r) r"
          , "instance MonadReader r ((->) r) where"
          , "  ask = \\r -> r"
          , "  local f m = \\r -> m (f r)"
          , "instance LocalCategory (->) where"
          , "  idCat = \\x -> x"
          , "  compCat f g = \\x -> f (g x)"
          , "data Wrap (f :: * -> *) a = Wrap (f a)"
          , "data FnWrap r a = FnWrap (Wrap ((->) r) a)"
          , "runFnWrap :: forall r a. FnWrap r a -> r -> a"
          , "runFnWrap (FnWrap (Wrap f)) r = f r"
          , "type ReaderFn r = (->) r"
          , "data Identity a = Identity a"
          , "runIdentity (Identity x) = x"
          , "data StateT s (m :: * -> *) a = StateT (s -> m (a, s))"
          , "runStateT (StateT f) s = f s"
          , "type State s = StateT s Identity"
          , "runState :: forall s a. State s a -> s -> (a, s)"
          , "runState st s = runIdentity (runStateT st s)"
          ];
        appSrc = unlines
          [ "module Main where"
          , "import Trans"
          , "prog :: forall (m :: * -> *). MonadReader Int m => m Int"
          , "prog = do { a <- ask; b <- local (\\r -> r + 4) ask; pure (a + b) }"
          , "useReader :: ReaderFn Int Int -> Int -> Int"
          , "useReader f x = f x"
          , "st :: State Int Int"
          , "st = StateT (\\s -> Identity (s * 2, s + 3))"
          , "main :: Int"
          , "main = prog 5 + (case runState st 5 of { (a, s) -> a + s }) + useReader (compCat (\\x -> x + 1) idCat) 4 + runFnWrap (FnWrap (Wrap (\\r -> r + 2))) 3"
          ]
      };
      modLib <- recursiveRight "parse M1-D Trans crate" (parseMod "Trans" libSrc);
      builtLib <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "m1dTrans" "" [modLib] pBase;
      rootLib <- recursiveRight "compile M1-D Trans crate" (mapLeft C.prettyError builtLib);
      let { objLib = Session.rootObject rootLib; ifaceLib = Artifact.objectInterface objLib };
      wireEnc <- Storage.encode 3 [Structure.toStoredCrateInterfaceFields (Artifact.binaryInterfaceFields ifaceLib)];
      wireBytes <- recursiveRight "wire encode M1-D Trans interface" wireEnc;
      wireDec <- Artifact.decodeInterfaceBytes wireBytes;
      admittedLib <- recursiveRight "wire decode M1-D Trans interface" wireDec;
      check "M1-D Trans MLFCI wire round-trip matches" (Artifact.sameInterface ifaceLib admittedLib);
      textAdmitted <- recursiveRight "text decode M1-D Trans interface" (Artifact.decodeInterface (Artifact.encodeInterface ifaceLib));
      check "M1-D Trans MLFCI text round-trip matches" (Artifact.sameInterface ifaceLib textAdmitted);
      envDigest <- recursiveRight "V2 envelope semantic fingerprint for M1-D Trans"
        (Artifact.envelopeSemanticFingerprint Artifact.crateEnvelopeLimits Artifact.envelopeEmptyRenderBudget ifaceLib);
      check "M1-D Trans V2 envelope semantic fingerprint matches legacy semanticFingerprint"
        (eqString (snd envDigest) (Artifact.semanticFingerprint ifaceLib));
      modApp <- recursiveRight "parse M1-D App crate" (parseMod "Main" appSrc);
      builtApp <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "m1dApp" "Main" [modApp]
        (("/m1dTrans.mlfci", admittedLib) : pBase);
      rootApp <- recursiveRight "compile M1-D App crate" (mapLeft C.prettyError builtApp);
      linked <- recursiveRight "link M1-D cross-crate app"
        (Artifact.linkObjects [Session.rootObject rootApp, objLib, pBuiltin] "m1dApp");
      _ <- recursiveRight "M1-D cross-crate IndependentCheck" (Independent.checkClosed linked);
      groundLocalInt "M1-D cross-crate ((->) r), (->), FnWrap, ReaderFn, State s a round-trip" linked 42;

      -- 7b. P1-4 / P2-2 / P2-3: Wire and text admission reject noncanonical saturated/layered (->) across XType, Field, SType, and TypeSynonymDecl RHS
      let {
        rejectWire label expectedSub mutated = do {
          enc <- Storage.encode 3 [Structure.toStoredCrateInterfaceFields (Artifact.binaryInterfaceFields mutated)];
          bytes <- recursiveRight ("encode noncanonical " ++ label) enc;
          dec <- Artifact.decodeInterfaceBytes bytes;
          check ("MLFCI wire admission rejects " ++ label ++ " with " ++ expectedSub) (case dec of {
            Left msg -> containsText expectedSub msg;
            Right _ -> False
          })
        };
        replaceFirstBinding ty iface = case Artifact.crateBindings iface of {
          (bName, _) : rest ->
            Artifact.CrateInterface
              (Artifact.crateId iface) (Artifact.crateDependencies iface) (Artifact.crateModules iface)
              (Artifact.crateExports iface) (Artifact.crateImports iface) (Artifact.crateData iface)
              (Artifact.crateClasses iface) (Artifact.crateInstances iface) (Artifact.crateLoweredData iface)
              ((bName, ty) : rest) (Artifact.crateEntry iface) (Artifact.crateObjectFingerprint iface)
              (Artifact.crateProtection iface) (Artifact.crateFrontend iface);
          [] -> iface
        };
        withBadData field iface =
          let { badDecl = DataDecl "BadArrowField" ["a", "b"] [ConstructorDecl "MkBadArrowField" [field]] }
           in Artifact.CrateInterface
                (Artifact.crateId iface) (Artifact.crateDependencies iface) (Artifact.crateModules iface)
                (Artifact.crateExports iface) (Artifact.crateImports iface) (badDecl : Artifact.crateData iface)
                (Artifact.crateClasses iface) (Artifact.crateInstances iface) (badDecl : Artifact.crateLoweredData iface)
                (Artifact.crateBindings iface) (Artifact.crateEntry iface) (Artifact.crateObjectFingerprint iface)
                (Artifact.crateProtection iface) (Artifact.crateFrontend iface);
        withBadInst headTy iface = case Artifact.crateInstances iface of {
          (iName, SInstanceDecl vars ctx cls _ methods) : rest ->
            Artifact.CrateInterface
              (Artifact.crateId iface) (Artifact.crateDependencies iface) (Artifact.crateModules iface)
              (Artifact.crateExports iface) (Artifact.crateImports iface) (Artifact.crateData iface)
              (Artifact.crateClasses iface) ((iName, SInstanceDecl vars ctx cls [headTy] methods) : rest) (Artifact.crateLoweredData iface)
              (Artifact.crateBindings iface) (Artifact.crateEntry iface) (Artifact.crateObjectFingerprint iface)
              (Artifact.crateProtection iface) (Artifact.crateFrontend iface);
          [] -> iface
        };
        withBadSynonym rhs iface = case Artifact.crateFrontend iface of {
          Modules.FrontendMetadata fixities syns newtypes records defaults stricts fds ->
            let { badSyn = TypeSynonymDecl "BadArrowSyn" [] rhs }
             in Artifact.CrateInterface
                  (Artifact.crateId iface) (Artifact.crateDependencies iface) (Artifact.crateModules iface)
                  (Artifact.crateExports iface) (Artifact.crateImports iface) (Artifact.crateData iface)
                  (Artifact.crateClasses iface) (Artifact.crateInstances iface) (Artifact.crateLoweredData iface)
                  (Artifact.crateBindings iface) (Artifact.crateEntry iface) (Artifact.crateObjectFingerprint iface)
                  (Artifact.crateProtection iface)
                  (Modules.FrontendMetadata fixities (badSyn : syns) newtypes records defaults stricts fds)
        }
      };
      rejectWire "XCon -> [Int, Bool]" "noncanonical saturated arrow type constructor" (replaceFirstBinding (XCon "->" [intT, boolT]) ifaceLib);
      rejectWire "XApply (XCon -> []) Int" "noncanonical arrow type application" (replaceFirstBinding (XApply (XCon "->" []) intT) ifaceLib);
      rejectWire "XApply (XCon -> [Int]) Bool" "noncanonical arrow type application" (replaceFirstBinding (XApply (XCon "->" [intT]) boolT) ifaceLib);
      rejectWire "XApply (XApply (XCon -> []) Int) Bool" "noncanonical arrow type application" (replaceFirstBinding (XApply (XApply (XCon "->" []) intT) boolT) ifaceLib);
      rejectWire "Applied -> [a, b]" "noncanonical saturated arrow field constructor" (withBadData (Applied "->" [Parameter "a", Parameter "b"]) ifaceLib);
      rejectWire "Application (Applied -> []) a" "noncanonical arrow field application" (withBadData (Application (Applied "->" []) (Parameter "a")) ifaceLib);
      rejectWire "Application (Applied -> [a]) b" "noncanonical arrow field application" (withBadData (Application (Applied "->" [Parameter "a"]) (Parameter "b")) ifaceLib);
      rejectWire "SCon -> [a, b]" "noncanonical saturated arrow surface type constructor" (withBadInst (SCon "->" [STVar "a", STVar "b"]) ifaceLib);
      rejectWire "STypeApp (SCon -> []) a" "noncanonical arrow surface type application" (withBadInst (STypeApp (SCon "->" []) (STVar "a")) ifaceLib);
      rejectWire "STypeApp (SCon -> [a]) b" "noncanonical arrow surface type application" (withBadInst (STypeApp (SCon "->" [STVar "a"]) (STVar "b")) ifaceLib);
      let {
        badSynSat = withBadSynonym (SCon "->" [SCon "Int" [], SCon "Bool" []]) ifaceLib;
        badSynApp = withBadSynonym (STypeApp (SCon "->" []) (SCon "Int" [])) ifaceLib
      };
      rejectWire "FrontendMetadata TypeSynonymDecl SCon -> [Int, Bool]" "noncanonical saturated arrow surface type constructor" badSynSat;
      rejectWire "FrontendMetadata TypeSynonymDecl STypeApp (SCon -> []) Int" "noncanonical arrow surface type application" badSynApp;
      check "MLFCI text admission rejects FrontendMetadata TypeSynonymDecl noncanonical arrows"
        ((case Artifact.decodeInterface (Artifact.encodeInterface badSynSat) of {
            Left msg -> containsText "noncanonical saturated arrow surface type constructor" msg;
            Right _ -> False
          }) &&
         (case Artifact.decodeInterface (Artifact.encodeInterface badSynApp) of {
            Left msg -> containsText "noncanonical arrow surface type application" msg;
            Right _ -> False
          }))
    };

    -- 7c. P0-1 controls: wide deriving head, deep left-nested variable head, and saturated (->) + extra arg
    check "Data.applySTypeCon and Data.applySTypeArgs normalize saturated (->) + overflow arg"
      (let {
        sInt = SCon "Int" [];
        sBool = SCon "Bool" [];
        deepVar = foldlStrict STypeApp (STVar "f") (replicate 20 sInt)
      } in
        (case Data.applySTypeCon "->" [sInt, sBool, sInt] of {
          STypeApp (SArrow (SCon "Int" []) (SCon "Bool" [])) (SCon "Int" []) -> True;
          _ -> False
        }) &&
        (case Data.applySTypeArgs (SCon "->" [sInt]) [sBool, sInt] of {
          STypeApp (SArrow (SCon "Int" []) (SCon "Bool" [])) (SCon "Int" []) -> True;
          _ -> False
        }) &&
        (case Data.collectSTypeSpine deepVar [] of {
          (STVar "f", xs) -> length xs == 20;
          _ -> False
        }) &&
        (case Data.applyArrowSTypeArgs (SCon "Box" []) [sInt] of {
          STypeApp (SCon "Box" []) (SCon "Int" []) -> True;
          _ -> False
        }) &&
        (case Data.applyArrowSTypeArgs (SCon "->" [sInt]) [sBool] of {
          SArrow (SCon "Int" []) (SCon "Bool" []) -> True;
          _ -> False
        }) &&
        (case Data.applyArrowFieldArgs (Applied "Box" []) [Parameter "a"] of {
          Application (Applied "Box" []) (Parameter "a") -> True;
          _ -> False
        }) &&
        (case Data.applyArrowFieldArgs (Applied "->" [Parameter "a"]) [Parameter "b"] of {
          Function (Parameter "a") (Parameter "b") -> True;
          _ -> False
        }) &&
        (case Classes.substitute "m" (SCon "Box" [])
                (SQualified [SPredicate "MLFHasCallStack" []] (STypeApp (STVar "m") (STVar "a"))) of {
          SQualified _ (STypeApp (SCon "Box" []) (STVar "a")) -> True;
          _ -> False
        }) &&
        (case Classes.substitute "f" (SCon "->" [STVar "r"])
                (STypeApp (STVar "f") (STVar "a")) of {
          SArrow (STVar "r") (STVar "a") -> True;
          _ -> False
        }));
    checkCompiledInt "wide deriving Eq head (32 type parameters) without quadratic rebuild" ImplicitPrelude M.empty
      (unlines
        [ "module Main where"
        , "data WideProxy " ++ unwords (map (\i -> "a" ++ showInt i) (range 1 32)) ++ " = WideProxy deriving Eq"
        , "p :: WideProxy " ++ unwords (replicate 32 "Int")
        , "p = WideProxy"
        , "main :: Int"
        , "main = if p == p then 42 else 0"
        ]) 42;
    checkCompiledInt "deep left-nested variable type application spine in synonym and signature" ImplicitPrelude M.empty
      (unlines
        [ "module Main where"
        , "data T8 a b c d e f g h = T8 Int"
        , "type Apply8 k a b c d e f g h = k a b c d e f g h"
        , "unT8 :: Apply8 T8 Int Int Int Int Int Int Int Int -> Int"
        , "unT8 (T8 n) = n"
        , "main :: Int"
        , "main = unT8 (T8 42)"
        ]) 42;

    -- 8. Negative rejections: overlap, arity, kinding, higher-order probe, saturated+extra, under-saturated synonym, primitive redefinition
    expectReject "higher-order f :: (* -> *) -> * probe rejects arrow value" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "data Maybe a = Nothing | Just a"
        , "probe :: forall (f :: (* -> *) -> *). f Maybe -> Int"
        , "probe _ = 1"
        , "main = probe (\\x -> x)"
        ]) "Inference" "";
    expectReject "oversaturated Arr Int Bool Int rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "type Arr = (->)"
        , "f :: Arr Int Bool Int"
        , "f = 1"
        , "main = 1"
        ]) "Inference" "kind * cannot be applied";
    expectReject "Apply3 (->) Int Bool Int rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "type Apply3 f a b c = f a b c"
        , "f :: Apply3 (->) Int Bool Int"
        , "f = 1"
        , "main = 1"
        ]) "Inference" "kind * cannot be applied";
    expectReject "overlap between instance C (a -> b) and instance C ((->) a b)" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "class Tag a where { tag :: a -> Int }"
        , "instance Tag (a -> b) where { tag _ = 1 }"
        , "instance Tag ((->) a b) where { tag _ = 2 }"
        , "main = 1"
        ]) "Inference" "overlapping instances";
    expectReject "overlap between instance Functor ((->) r) and instance Functor ((->) Int)" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "instance Functor ((->) r) where { fmap f g = \\r -> f (g r) }"
        , "instance Functor ((->) Int) where { fmap f g = \\r -> f (g r) }"
        , "main = 1"
        ]) "Inference" "overlapping instances";
    expectReject "over-applied (->) Int Bool Int rejected" ImplicitPrelude M.empty
      "module Bad where\nf :: (->) Int Bool Int\nf = 1\nmain = 1\n"
      "Inference" "kind * cannot be applied";
    expectReject "under-applied (->) Int in term annotation rejected" ImplicitPrelude M.empty
      "module Bad where\nf :: (->) Int\nf = \\x -> x\nmain = 1\n"
      "Inference" "invalid type constructor arity: -> expects 2, got 1";
    expectReject "ill-kinded ((->) Int) -> Bool rejected" ImplicitPrelude M.empty
      "module Bad where\nf :: ((->) Int) -> Bool\nf _ = True\nmain = 1\n"
      "Inference" "invalid type constructor arity: -> expects 2, got 1";
    expectReject "ill-kinded (->) ((->) Int) Bool rejected" ImplicitPrelude M.empty
      "module Bad where\nf :: (->) ((->) Int) Bool\nf _ = True\nmain = 1\n"
      "Inference" "invalid type constructor arity: -> expects 2, got 1";
    expectReject "under-saturated type synonym State rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "data Identity a = Identity a"
        , "data StateT s (m :: * -> *) a = StateT (s -> m (a, s))"
        , "type State s = StateT s Identity"
        , "f :: State -> Int"
        , "f _ = 1"
        , "main = 1"
        ]) "ModuleResolution" "partially applied type synonym";
    expectReject "redefining primitive data (->) rejected" ImplicitPrelude M.empty
      "module Bad where\ndata (->) a b = MkArr a b\nmain = 1\n"
      "Parsing" "";
    checkCompiledInt "mlf-haskell-v1 TypeSynonymInstances (ReaderFn, Arr, Endo, Wrap, Drop/Pair B3 scoping)" ImplicitPrelude M.empty
      (unlines
        [ "{-# LANGUAGE TypeSynonymInstances #-}"
        , "module Main where"
        , "data Box a = Box a"
        , "type ReaderFn r = (->) r"
        , "type Arr = (->)"
        , "type Endo a = a -> a"
        , "type Wrap f a = f a"
        , "type Drop a = Int"
        , "type Pair a = (a, a)"
        , "class LocalMap (f :: * -> *) where { lmap :: forall a b. (a -> b) -> f a -> f b }"
        , "instance LocalMap (ReaderFn r) where { lmap f g = \\r -> f (g r) }"
        , "class Cat (c :: * -> * -> *) where { cid :: forall a. c a a }"
        , "instance Cat Arr where { cid x = x }"
        , "class EvalEndo a where { evalEndo :: a -> Int }"
        , "instance EvalEndo (Endo Int) where { evalEndo f = f 10 }"
        , "class UnwrapBox a where { unwrapBox :: a -> Int }"
        , "instance UnwrapBox (Wrap Box Int) where { unwrapBox (Box n) = n }"
        , "class DropTag a where { dropTag :: a -> Int }"
        , "instance DropTag (Drop a) where { dropTag x = let { g :: a -> a; g z = z } in if g True then g x else 0 }"
        , "class PairTag a where { pairTag :: a -> Int }"
        , "instance PairTag (Pair a) where { pairTag (x, _) = let { g :: a -> a; g _ = x } in let { _ = g x } in 3 }"
        , "main :: Int"
        , "main ="
        , "  (lmap (\\x -> x + 2) (\\r -> r * 3)) 4"
        , "  + cid 5"
        , "  + evalEndo (\\n -> n + 1)"
        , "  + unwrapBox (Box 6)"
        , "  + dropTag (3 :: Int)"
        , "  + pairTag (True, False)"
        ]) 42;
    let {
      defaultScope scheme = unlines
        [ "module Main where"
        , "type Drop t = Int"
        , "type Id t = t"
        , "class D a where { value :: a -> Int }"
        , "instance D Int where { value x = x }"
        , "class C p where"
        , "  f :: " ++ scheme
        , "  f _ x = value (x :: a)"
        , "instance C (Drop a) where {}"
        , "main = f (0 :: Int) (42 :: Int)"
        ];
      signature = "D (Id a) => p -> a -> Int"
    };
    checkCompiledInt "explicit method forall scopes a through a dropped alias instance" ImplicitPrelude M.empty
      (defaultScope ("forall a. " ++ signature)) 42;
    expectReject "implicit method variable stays out of the default RHS" ImplicitPrelude M.empty
      (defaultScope signature) "Inference" "unbound annotation type variable: a";
    expectReject "a forall exposed by an alias stays out of the default RHS" ImplicitPrelude M.empty
      (defaultScope ("Id (forall a. " ++ signature ++ ")")) "Inference" "unbound annotation type variable: a";
    expectReject "erased method argument cannot determine a dictionary through Id" ImplicitPrelude M.empty
      (unlines
        [ "module Main where"
        , "type Drop t = Int"
        , "type Id t = t"
        , "class D a where { value :: a -> Int }"
        , "class C p where { f :: forall a. D (Id a) => p -> Drop a -> Int }"
        , "instance C (Drop b) where { f _ x = x }"
        , "main = 42"
        ]) "Inference" "mentions variables unreachable from method type:";
    do {
      ioCompiledRes <- compileMlf ImplicitPrelude
        (M.singleton "Exc" ("Exc.emlf", unlines
          [ "module Exc (IOException) where"
          , "import MLF.Primitive (IOError)"
          , "type IOException = IOError"
          ]))
        (unlines
          [ "{-# LANGUAGE TypeSynonymInstances, FunctionalDependencies, UndecidableInstances #-}"
          , "module Main where"
          , "import Exc (IOException)"
          , "type App = IO"
          , "type AppIO a = IO a"
          , "type Via f = f"
          , "type Handler e m a = e -> m a"
          , "class Monad (Via m) => MonadError e (m :: * -> *) | m -> e where"
          , "  throwErr :: forall a. e -> m a"
          , "  catchErr :: forall a. m a -> Handler e m a -> m a"
          , "  errorCode :: m Int"
          , "  codeIf :: forall a. Eq (Via a) => a -> a -> m Int"
          , "  codeIf x y = if x == y then errorCode else pure 0"
          , "instance MonadError IOException App where"
          , "  throwErr = ioError"
          , "  catchErr = catchIOError"
          , "  errorCode = pure 2"
          , "main :: AppIO ()"
          , "main = do"
          , "  n <- catchErr (throwErr (userError \"boom\")) (\\e -> if ioeGetErrorString (e :: IOException) == \"boom\" then pure 40 else ioError (userError \"wrong\"))"
          -- Only the determinant m is visible at this use of errorCode.
          , "  code <- errorCode"
          , "  same <- codeIf n (40 :: Int)"
          , "  different <- codeIf True False"
          , "  if n + code == 42 && same == 2 && different == 0 then pure () else ioError (userError \"bad\")"
          ]);
      ioCompiled <- recursiveRight "compile MonadError IOException IO runtime check" (mapLeft C.prettyError ioCompiledRes);
      let { ioTerm = C.compiledTerm ioCompiled };
      ioCheckedCur <- recursiveRight "MonadError IOException IO X.Check" (Check.checkClosed ioTerm);
      ioCheckedInd <- recursiveRight "MonadError IOException IO IndependentCheck" (Independent.checkClosed ioTerm);
      check "MonadError IOException IO X.Check vs IndependentCheck alphaEq"
        (XT.alphaEq ioCheckedCur (C.inferredType ioCompiled) &&
         IndependentType.alphaEq ioCheckedInd (C.inferredType ioCompiled) &&
         IndependentType.alphaEq ioCheckedCur ioCheckedInd);
      ioRunRes <- Runtime.runTerm ioTerm;
      check "MonadError improves IO to IOException and executes throwErr/catchErr/errorCode/codeIf" (isRight ioRunRes)
    };
    let {
      deepChainDecls =
        "type Id a = a"
        : "type Chain0 a = a"
        : map (\i -> "type Chain" ++ showInt i ++ " a = Chain" ++ showInt (i - 1) ++ " a") (range 1 40);
      wrapIds n ty = if n <= 0 then ty else "Id (" ++ wrapIds (n - 1) ty ++ ")";
      deepHeadSrc = unlines
        ( "module Main where"
        : append deepChainDecls
            [ "class DeepTag a where { deepTag :: a -> Int }"
            , "instance DeepTag (Chain40 (" ++ wrapIds 32 "Int" ++ ")) where { deepTag x = x }"
            , "main :: Int"
            , "main = deepTag 42"
            ]
        )
    } in checkCompiledInt "deep real instance head synonym chain + nested Id (40 + 32) under 2 MiB stack" ImplicitPrelude M.empty deepHeadSrc 42;
    expectReject "mlf-haskell-v1 instance head reports outermost unknown type before inner unknown type" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "data Box a = Box a"
        , "class C a b where { m :: a -> b -> Int }"
        , "instance C (Box MissingInner) MissingOuter where { m _ _ = 0 }"
        , "main = 1"
        ]) "ModuleResolution" "MissingOuter";
    expectReject "Paterson equal-size context after outermost synonym expansion rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "type Id a = a"
        , "class Tag a where { tag :: a -> Int }"
        , "instance Tag Int => Tag (Id Int) where { tag _ = 1 }"
        , "main = 1"
        ]) "Inference" "instance context must be structurally smaller than its head";
    expectReject "Paterson repeated-variable count overflow after outermost synonym expansion rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "data Box a = Box a"
        , "data Big a b = Big a b"
        , "type Dup a = (a, a)"
        , "type BigSyn a b = Big (Box a) (Box b)"
        , "class Tag a where { tag :: a -> Int }"
        , "instance Tag (Dup a) => Tag (BigSyn a b) where { tag _ = 1 }"
        , "main = 1"
        ]) "Inference" "instance context must be structurally smaller than its head";
    expectReject "synonym-equivalent overlapping instance ReaderFn r vs (->) r rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "type ReaderFn r = (->) r"
        , "class LocalMap (f :: * -> *) where { lmap :: forall a b. (a -> b) -> f a -> f b }"
        , "instance LocalMap (ReaderFn r) where { lmap f g = \\r -> f (g r) }"
        , "instance LocalMap ((->) r) where { lmap f g = \\r -> f (g r) }"
        , "main = 1"
        ]) "Inference" "overlapping instances for Bad.LocalMap";
    expectReject "synonym-equivalent overlapping instance MonadError IOException IO vs IOError IO rejected (intra-module)" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "type IOException = IOError"
        , "class Monad m => MonadError e (m :: * -> *) where"
        , "  throwErr :: forall a. e -> m a"
        , "  catchErr :: forall a. m a -> (e -> m a) -> m a"
        , "instance MonadError IOException IO where { throwErr = ioError; catchErr = catchIOError }"
        , "instance MonadError IOError IO where { throwErr = ioError; catchErr = catchIOError }"
        , "main = 1"
        ]) "Inference" "overlapping instances for Bad.MonadError";
    expectReject "synonym-equivalent overlapping instance MonadError IOException IO vs IOError IO rejected (cross-module)" ImplicitPrelude
      (M.fromList compareString
        [ ("Exc", ("Exc.emlf", unlines
            [ "module Exc (IOException) where"
            , "import MLF.Primitive (IOError)"
            , "type IOException = IOError"
            ]))
        , ("ErrClass", ("ErrClass.emlf", unlines
            [ "module ErrClass (MonadError(..)) where"
            , "import Exc (IOException)"
            , "class Monad m => MonadError e (m :: * -> *) where"
            , "  throwErr :: forall a. e -> m a"
            , "  catchErr :: forall a. m a -> (e -> m a) -> m a"
            , "instance MonadError IOException IO where"
            , "  throwErr = ioError"
            , "  catchErr = catchIOError"
            ]))
        ])
      (unlines
        [ "module Main where"
        , "import ErrClass (MonadError(..))"
        , "instance MonadError IOError IO where"
        , "  throwErr = ioError"
        , "  catchErr = catchIOError"
        , "main = 1"
        ]) "Inference" "overlapping instances for ErrClass.MonadError";
    expectReject "explicit forall variable eliminated by outermost instance synonym rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "type Drop a = Int"
        , "class DropTag a where { dropTag :: a -> Int }"
        , "instance forall a. DropTag (Drop a) where { dropTag x = x }"
        , "main = 1"
        ]) "Inference" "instance variables must occur in the instance head";
    expectReject "context variable eliminated by outermost instance synonym rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "type Drop a = Int"
        , "class DropTag a where { dropTag :: a -> Int }"
        , "instance DropTag a => DropTag (Drop a) where { dropTag x = x }"
        , "main = 1"
        ]) "Inference" "instance context has a variable absent from the head";
    -- M4-B x B7-1 & M3-B x B7-1 integration checks: deriving via and quantified
    -- superclasses see expanded outermost type synonyms in mlf-haskell-v1.
    checkCompiledInt "deriving via supports single- and multi-param outermost type synonyms in mlf-haskell-v1" ImplicitPrelude M.empty
      (unlines
        [ "{-# LANGUAGE TypeSynonymInstances, DerivingVia, StandaloneDeriving, FunctionalDependencies, UndecidableInstances #-}"
        , "module Main where"
        , "newtype Age = Age Int"
        , "type AliasAge = Age"
        , "type RawInt = Int"
        , "class Score a where { score :: a -> Int }"
        , "instance Score Int where { score x = x + 1 }"
        , "deriving via RawInt instance Score AliasAge"
        , "class HasEnv r (m :: * -> *) | m -> r where { askEnv :: m r }"
        , "data Id a = Id a"
        , "data T (m :: * -> *) a = T (m a)"
        , "newtype Lifting (t :: (* -> *) -> * -> *) (m :: * -> *) a = Lift (t m a)"
        , "type EnvKey r = r"
        , "type TAlias m = T m"
        , "instance HasEnv Int Id where { askEnv = Id 20 }"
        , "instance HasEnv r m => HasEnv r (Lifting T m) where { askEnv = Lift (T askEnv) }"
        , "deriving via (Lifting T m) instance HasEnv (EnvKey r) (Lifting T m) => HasEnv (EnvKey r) (TAlias m)"
        , "unwrap :: T Id a -> a"
        , "unwrap (T (Id x)) = x"
        , "main :: Int"
        , "main = score (Age 21) + unwrap askEnv"
        ]) 42;
    checkCompiledInt "quantified superclass works with outermost type synonym instances and deriving via" ImplicitPrelude M.empty
      (unlines
        [ "{-# LANGUAGE TypeSynonymInstances, QuantifiedConstraints, DerivingVia, StandaloneDeriving #-}"
        , "module Main where"
        , "newtype Box a = Box a"
        , "type BoxAlias = Box"
        , "type Same a = a"
        , "class (forall a. Eq (Same a) => Eq (f a)) => Eq1 (f :: * -> *) where"
        , "  eq1 :: forall a. Eq a => f a -> f a -> Bool"
        , "  eq1 x y = x == y"
        , "instance Eq a => Eq (Box a) where { (==) (Box x) (Box y) = x == y }"
        , "instance Eq1 BoxAlias where {}"
        , "newtype Wrap (f :: * -> *) a = Wrap (f a)"
        , "type WrapAlias f = Wrap f"
        , "deriving via (f a) instance Eq (f a) => Eq (WrapAlias f a)"
        , "deriving via f instance Eq1 f => Eq1 (WrapAlias f)"
        , "main :: Int"
        , "main = if eq1 (Box (42 :: Int)) (Box 42) && eq1 (Wrap (Box (7 :: Int))) (Wrap (Box 7)) then 42 else 0"
        ]) 42;
    expectReject "deriving via on outermost type synonym overlaps ordinary newtype instance" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "newtype Age = Age Int"
        , "type AliasAge = Age"
        , "class Score a where { score :: a -> Int }"
        , "instance Score Int where { score x = x }"
        , "instance Score Age where { score (Age x) = x }"
        , "deriving via Int instance Score AliasAge"
        , "main = 1"
        ]) "Inference" "overlapping instances for Bad.Score";
    expectReject "deriving via under UndecidableInstances cannot hide a bare variable via outermost synonym" ImplicitPrelude M.empty
      (unlines
        [ "{-# LANGUAGE UndecidableInstances #-}"
        , "module Bad where"
        , "newtype Wrap a = Wrap a"
        , "type Id a = a"
        , "class Tag a where { tag :: a -> Int }"
        , "instance Tag (Wrap a) where { tag _ = 42 }"
        , "deriving via (Wrap a) instance Tag (Id a)"
        , "main = 1"
        ]) "ModuleResolution" "instance head must start with a named type constructor";
    expectReject "deriving via rejects via variable erased by outermost synonym head" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "newtype Age = Age Int"
        , "type Keep a b = Age"
        , "class Tag a where { tag :: a -> Int }"
        , "deriving via b instance Tag (Keep a b)"
        , "main = 1"
        ]) "ModuleResolution" "unbound type variable in deriving via"
  };

  quantifiedTraversalChecks :: IO ();
  quantifiedTraversalChecks = do {
    (names, env, _) <- recursiveRight "quantified traversal scope" (Modules.standaloneBuiltinScope []);
    let {
      scope = Standalone.Scope MlfHaskellV1 NoImplicitPrelude names env Set.empty Set.empty M.empty M.empty;
      count = 20000;
      args = replicate count (STVar "x");
      spine = foldlStrict STypeApp (STVar "f") args;
      complete ty = case Data.collectSTypeSpine ty [] of {
        (STVar "f", actual) -> length actual == count;
        _ -> False
      };
      rejects needle result = case result of { Left msg -> eqString needle msg; _ -> False };
      checkWidth needle pred =
        rejects needle (Modules.resolvePredicate names env pred) &&
        rejects needle (Modules.resolvePredicateDfs names M.empty env Set.empty Set.empty M.empty pred) &&
        case Standalone.rewritePredicate scope pred of {
          Standalone.Rewrite result -> rejects needle result
        };
      wideBinders = SQuantifiedPredicate (replicate count ("a", Nothing)) [] "Missing" [STVar "a"];
      widePremises = SQuantifiedPredicate [("a", Nothing)] (replicate count (SPredicate "Missing" [])) "Missing" [STVar "a"]
    };
    check "quantified widths are rejected before class lookup and recursive rewriting"
      (checkWidth "quantified constraint exceeds binder limit" wideBinders &&
       checkWidth "quantified constraint exceeds premise limit" widePremises);
    check "module resolution, synonym DFS and standalone rewriting preserve a long type application"
      (null (P.freeTypeNames ["f", "x"] spine) &&
       isRight (P.validateSharedMonotype spine) &&
       isRight (Modules.validateSynonymRhs "Large" spine) &&
       (case Modules.resolveType names env spine of { Right ty -> complete ty; _ -> False }) &&
       (case Modules.resolveTypeDfs names M.empty env Set.empty Set.empty M.empty spine of {
         Right (ty, _) -> complete ty; _ -> False
       }) &&
       (case Standalone.rewriteType scope spine of {
         Standalone.Rewrite (Right (False, ty)) -> complete ty; _ -> False
       }))
  };

  -- An implicit outer binder must stay distinct from the binders of
  -- individual quantified predicates, even when the next predicate uses
  -- their spelling as a free variable.
  quantifiedImplicitChecks :: IO ();
  quantifiedImplicitChecks = do {
    ds <- recursiveRight "implicit quantified scheme data" (Data.validateDeclarations []);
    let {
      unary = KArrow Star Star;
      trans = KArrow unary unary;
      hidden = "$implicit$t";
      classes = M.fromList compareString [("Monad", [unary]), ("C", [unary])];
      rule v kind = SQuantifiedPredicate [("m", kind)] [SPredicate "Monad" [STVar "m"]]
        "C" [STypeApp (STVar v) (STVar "m")];
      scheme v kind = SQualified [rule v kind]
        (SArrow (STypeApp (STypeApp (STVar v) (SCon "IO" [])) (SCon "Int" [])) (SCon "Int" []));
      raw = scheme "t" Nothing;
      mixed x y m = SQualified
        [ SQuantifiedPredicate [("m", Nothing)]
            [SPredicate "A" [STVar x, STVar "m"], SPredicate "B" [STVar y]]
            "C" [STVar y, STVar "m", STVar x]
        , SPredicate "D" [STVar m]
        ] (STVar m);
      sibling = mixed "x" "y" "m";
      changed = M.fromList compareString [("x", "$implicit$x"), ("y", "$implicit$y"), ("m", "$implicit$m")];
      outer = SClassDecl "D" [("t", Star)] [rule "t" Nothing] [];
      premise = SClassDecl "Monad" [("m", unary)] [] [];
      target = SClassDecl "C" [("f", unary)] [] []
    };
    check "B3 collects only the free transformer in a quantified predicate"
      (eqList eqString (P.freeTypeVarsInOrder Set.empty raw) ["t"] &&
       null (P.freeTypeVarsInOrder (Set.singleton "t") raw));
    check "B3 renames the transformer in the predicate and body, M1-A infers both kinds"
      (case P.quantifyMlfAnnotation Set.empty (SAnnotation [] raw) of {
        (SAnnotation [] ty, visible) ->
          Set.null visible && SourceEquality.eqSType ty (SForall Flexible hidden SBottom (scheme hidden Nothing)) &&
          case Kinding.inferSchemeKinds ds classes M.empty True ty of {
            Right inferred -> SourceEquality.eqSType inferred
              (SForall Flexible hidden (SBottomKind trans) (scheme hidden (Just unary)));
            _ -> False
          };
        _ -> False
      });
    check "quantified premises use source order and shadowing ends before the sibling and body"
      (eqList eqString (P.freeTypeVarsInOrder Set.empty sibling) ["x", "y", "m"] &&
       eqList eqString (Kinding.freeSTypeNamesInOrder sibling) ["x", "y", "m"] &&
       eqList eqString (P.freeTypeNames [] sibling) ["x", "y", "y", "x", "m", "m"] &&
       SourceEquality.eqSType (P.renameFreeTypeVars changed sibling) (mixed "$implicit$x" "$implicit$y" "$implicit$m"));
    check "annotation pre-pass retains the outer-context diagnostic under an arrow"
      (case Kinding.inferExpressionAnnotations ds classes M.empty
        (SSignature (SIntLit 0) (SAnnotation [] (SArrow raw (SCon "Int" [])))) of {
        Left msg -> eqString msg "class constraints must occur at the outside of a type scheme";
        _ -> False
      });
    check "class inference follows forward references in both quantified premises and heads"
      (case Kinding.inferHeaderKinds [] [] [] [outer, target, premise] of {
        Right ([], [SClassDecl "D" [("t", k)] [p] [], _, _]) ->
          eqKind k trans && SourceEquality.eqSPredicate p (rule "t" (Just unary));
        _ -> False
      })
  };

  -- These signatures describe external callers from before deriving via.
  stockClause :: Parsing.Parser [String];
  stockClause = P.derivingClause;

  ordinaryDefinition :: Dependency.ValueScopes Classes.WantedScope -> DataEnv ->
    Map String Classes.Info -> Map String (String, [String]) ->
    String -> SInstanceDecl -> Classes.WantedScope -> Fresh.Fresh (String, SAnnotation, SExpr);
  ordinaryDefinition = Classes.instanceDefinition;

  publicDerivingChecks :: DataEnv -> IO ();
  publicDerivingChecks ds = do {
    let {
      info = Classes.Info (SClassDecl "C" [("a", Star)] [] []) "DC" "MkDC" [] [];
      int = SCon "Int" [];
      inst = SInstanceDecl [] [] "C" [int] [];
      definition = ordinaryDefinition (Dependency.NamedScopes M.empty) ds (M.singleton "C" info)
        M.empty "dictCInt" inst (Classes.NamedEvidence []);
      stock = P.parseLayout False stockClause "<stock>";
      ctx = Modules.FrontendContext M.empty M.empty M.empty Set.empty M.empty M.empty M.empty M.empty M.empty
    };
    check "public instanceDefinition still builds an ordinary dictionary with seven arguments"
      (case Fresh.runFresh [] definition of {
        Right (name, SAnnotation [] ty, SConstructor ctor) ->
          eqString name "dictCInt" && eqString ctor "MkDC" && SourceEquality.eqSType ty (SCon "DC" [int]);
        _ -> False
      });
    check "public derivingClause remains optional and leaves via for its caller"
      (case (stock "", stock "deriving (Eq, Show)", stock "deriving Eq via Int") of {
        (Right [], Right names, Left _) -> eqList eqString names ["Eq", "Show"] &&
          (case P.parseLayout False (Parsing.pBefore stockClause
                    (Parsing.pThen (Parsing.pToken "via") (Parsing.pToken "Int"))) "<suffix>" "deriving Eq via Int" of {
             Right [name] -> eqString name "Eq"; _ -> False
          });
        _ -> False
      });
    check "public FrontendContext keeps the fourth field as a set"
      (case ctx of {
        Modules.FrontendContext _ _ _ names _ _ _ _ _ ->
          Set.null names && Set.null (Modules.contextNewtypes ctx) &&
          Set.null (Modules.contextNewtypes Modules.emptyFrontendContext)
      })
  };

  derivedBudgetChecks :: IO ();
  derivedBudgetChecks = do {
    let {
      a = STVar "a";
      x = STVar "x";
      pair t = SCon "Pair" [t,t];
      size t = SPredicate "Size" [t];
      f i t = SCon ("F" ++ showInt i) [t];
      origin = Surface.viaOrigin (f 0 a);
      derived = SPredicate "$MLF.Derived" [];
      adapter name wanted = SInstanceDecl [("a",Star)] (origin : derived : wanted)
        "Size" [SCon name [a]] [];
      step i = ("Ext",SInstanceDecl [("x",Star)] [size (f (i + 1) (pair x))] "Size" [f i x] []);
      subst = M.singleton "x" (pair a);
      lastStep = size (f 2 (pair x));
      terminal = size (f 2 (pair (pair a)));
      row name = ("Main",adapter name [size (f 0 a)]);
      chain n fuel rows = Surface.simplifyDerivedInstancesWithBudget n fuel [] [step 0,step 1] M.empty rows;
      one n fuel = chain n fuel [row "N"];
      limited result = case result of {
        Left message -> eqString message "derived instance context simplification exceeded size/work limit";
        _ -> False
      };
      context (_,SInstanceDecl _ ctx _ _ _) = ctx;
      exact result = case result of {
        Right [r] -> eqList Surface.eqSPredBasic (context r) [origin,terminal];
        _ -> False
      };
      decl name supers = SClassDecl name [("a",Star)] supers [];
      deep i t = SPredicate ("D" ++ showInt i) [t];
      branch i = decl ("D" ++ showInt i) [deep (i + 1) (pair a)];
      marked = SPredicate "Marked" [a];
      shallow supers = Surface.simplifyDerivedInstancesWithBudget 16 160
        (decl "Marked" supers : decl "D13" [] : map branch (range 0 12))
        [] M.empty [("Main",adapter "N" [size a,marked])];
      pruned result = case result of {
        Right [r] -> eqList Surface.eqSPredBasic (context r) [origin,marked];
        _ -> False
      };
      -- D11 has 4096 nodes including the predicate. An unrelated class
      -- must need no substitutions. When the last slot is reachable the
      -- budget covers one traversal per round, not one per premise.
      tower supers = decl "D11" supers : map branch (range 0 10);
      wide via reachable =
        let {
          others = if via then ["b","c","d","e","f","g","h"] else ["b","c","d","e","f","g","h","i","j","k"];
          vars = map (\v -> (v,Star)) ("a" : others);
          args = map STVar ("a" : others);
          goal t = SPredicate (if via then "P" else "Show") [t];
          wanted = deep 0 a : map (\v -> goal (STVar v)) others;
          rep = SCon "Rep" args;
          source = SInstanceDecl vars wanted "Size" [rep] [];
          roots = if via then [Surface.viaOrigin rep,derived,size rep] else derived : wanted;
          inst = SInstanceDecl vars roots (if via then "Size" else "Show") [SCon "Duo" args] [];
          limit = if reachable then 4096 else 16;
          fuel = if via then 100000 else 130000;
          result = Surface.simplifyDerivedInstancesWithBudget limit fuel
            (tower (if reachable then [goal a] else []))
            (if via then [("Ext",source)] else []) M.empty [("Main",inst)]
        } in case result of {
          Right [r] -> eqList Surface.eqSPredBasic (context r)
            (if via then Surface.viaOrigin rep : wanted else wanted);
          _ -> False
        };
      -- Size is queried first, with D0 ahead of Marked. Both roots can
      -- reach Size but only the second one entails it in a single hop.
      multi = Surface.simplifyDerivedInstancesWithBudget 16 360
        (decl "Marked" [size a,deep 0 a] : tower [size a])
        [] M.empty [("Main",adapter "N" [marked,deep 0 a,size a])];
      -- The second sibling lies outside the stock DFS cutoff, even if
      -- an attached via appears beside the two stock rows.
      link i = SPredicate ("L" ++ showInt i) [SCon "Int" []];
      late = SPredicate "Late" [a];
      stock = SPredicate "Stock" [a];
      classes = decl "Stock" [link 0,late] :
        map (\i -> decl ("L" ++ showInt i) [link (i + 1)]) (range 0 254);
      plain cls wanted = ("Main",SInstanceDecl [("a",Star)] (derived : wanted) cls [a] []);
      mixed = Surface.simplifyDerivedInstances classes [] M.empty
        [plain "Stock" [], row "N", plain "Plain" [stock,late]]
    };
    check "derived volume rejects eight and counts nine repeated nodes"
      (case (Surface.expandedPredVolume 8 subst [lastStep],Surface.expandedPredVolume 9 subst [lastStep]) of {
        (Left message,Right n) -> eqString message "derived instance context simplification exceeded size/work limit" && n == 9;
        _ -> False
      });
    check "derived simplification bounds the substitution before constructing F2"
      (limited (one 8 1000));
    check "derived simplification retains exactly the open F2 premise"
      (exact (one 9 1000));
    -- 115 nodes per reduction pass, plus 12 for each nonempty context
    -- inspected by the two comparisons (one on the first pass, two on the last).
    check "derived simplification charges the last stable comparison"
      (limited (one 16 265) && exact (one 16 266));
    check "derived simplification shares work across rounds and rows"
      (limited (one 16 127) && limited (chain 16 400 [row "N",row "M"]) && exact (one 16 400));
    check "derived pruning only instantiates the required superclass slots"
      (pruned (shallow [size a,deep 0 a]) && pruned (shallow [deep 0 a,size a]));
    check "stock pruning skips unrelated class paths" (wide False False);
    check "stock pruning shares one DFS across ten targets" (wide False True);
    check "attached via pruning skips unrelated class paths" (wide True False);
    check "attached via pruning shares one FIFO across seven targets" (wide True True);
    check "attached via pruning serves shallow roots before deeper layers" (pruned multi);
    check "stock closure and pruning retain the DFS cutoff beside attached via"
      (case mixed of {
        Right [r,_,s] -> null (context r) && eqList Surface.eqSPredBasic (context s) [late,stock];
        _ -> False
      })
  };

  viaBudgetChecks :: DataEnv -> IO ();
  viaBudgetChecks ds = do {
    derivedBudgetChecks;
    let {
      a = STVar "a";
      int = SCon "Int" [];
      bool = SCon "Bool" [];
      pair t = SCon "Pair" [t,t];
      n t = SCon "N" [t];
      size t = SPredicate "Size" [t];
      origin = Surface.viaOrigin;
      root = SInstanceDecl [] [origin (n int)] "Size" [SCon "K" []] [];
      grow = SInstanceDecl [("a",Star)] [origin (n (pair a)), size (n (pair a))] "Size" [n a] [];
      ground = SInstanceDecl [("a",Star)] [] "Size" [n a] [];
      back = SInstanceDecl [("a",Star)] [origin (SCon "K" [])] "Size" [n a] [];
      rows inner = [(("root",root),[(InstanceEvidence,"inner")]), (("inner",inner),[(InstanceEvidence,"root")])];
      run inner = Classes.checkViaCycles Set.empty ds [] (\_ -> False) (rows inner);
      limited result = case result of {
        Left message -> eqString message "deriving via dictionary check exceeded evidence size/work limit";
        Right _ -> False
      };
      subst = M.singleton "a" (pair a);
      both = SPredicate "Both" [int,bool];
      bridge = SInstanceDecl [("x",Star),("y",Star)] [SPredicate "Pick" [STVar "x",STVar "y"]]
        "Both" [STVar "x",STVar "y"] [];
      pick = SInstanceDecl [] [] "Pick" [int,bool] [];
      instances cls = if eqString cls "Both" then [bridge] else if eqString cls "Pick" then [pick] else [];
      marked = SInstanceDecl [("a",Star),("b",Star)] [SPredicate "Both" [a,STVar "b"]] "Marked" [a] [];
      complete givens instances = Classes.runViaCheck
        (Classes.viaCompleteContext givens instances marked (M.singleton "a" int)) 1000;
      -- A complete traversal of this finite hierarchy exceeds even the
      -- production bound. Shallow answers need only a few projections.
      decl name supers = SClassDecl name [("a",Star)] supers [];
      deep i t = SPredicate ("D" ++ showInt i) [t];
      branch i = decl ("D" ++ showInt i) [deep (i + 1) (pair a)];
      chain = decl "D13" [] : map branch (range 0 12);
      first = [size a, deep 0 a];
      later = [deep 0 a, size a];
      early classes context = let {
        adapter = SInstanceDecl [("a",Star)] (origin a : context) "Size" [n a] []
      } in case Classes.checkViaCyclesWithFuel 128 Set.empty ds (append classes chain)
           (\_ -> False) [(("adapter",adapter),[])] of {
        Right () -> True;
        Left _ -> False
      };
      marker = SPredicate "Marked" [a];
      premise t = SPredicate "P" [t];
      rule = SQuantifiedPredicate [("x",Just Star)] [premise (STVar "x")] "Q" [STVar "x"];
      determined result = case result of {
        Right (s,_) -> case M.lookup compareString "b" s of {
          Just t -> Surface.eqSTypeBasic t bool;
          _ -> False
        };
        _ -> False
      }
    };
    check "via counts repeated replacements once in the caller's scope"
      (case Classes.viaTypeSize 7 subst [pair a] of { Right count -> count == 7; _ -> False });
    check "via stops before constructing an oversized substitution"
      (limited (Classes.viaTypeSize 6 subst [pair a]));
    check "via doubling exhausts the size budget before the reentry limit" (limited (run grow));
    check "via shares the work budget across requests"
      (limited (Classes.checkViaCyclesWithFuel 5 Set.empty ds [] (\_ -> False) (rows ground)));
    check "via accepts the same small grounded request with enough work"
      (case run ground of { Right () -> True; _ -> False });
    check "via reports a small direct cycle separately"
      (case run back of { Left message -> eqString message "cyclic deriving via dictionary for Size"; _ -> False });
    check "via completes a context argument using only an ordinary given"
      (determined (complete [both] (\_ -> [])));
    check "via improves a unique candidate through its own context"
      (determined (complete [] instances));
    check "via never chooses the first of disagreeing context arguments"
      (case complete [both,SPredicate "Both" [int,int]] (\_ -> []) of {
        Right (s,_) -> not (M.member compareString "b" s);
        _ -> False
      });
    check "via stops after the first ordinary superclass"
      (early [decl "Marked" first] [marker]);
    check "via visits siblings and older roots before descendants"
      (early [decl "Marked" later] [marker] && early [decl "Marked" first] [deep 0 a,marker]);
    check "via tries every direct given before projecting"
      (early [] first && early [] later);
    check "via stops at the first provable quantified projection"
      (early [decl "All" [rule],decl "Q" first] [SPredicate "All" [a],premise a])
  };

  -- M3-B forbids a quantified premise in an instance. It must survive
  -- representation reduction so the instance checker can reject it.
  viaPremiseChecks :: IO ();
  viaPremiseChecks = do {
    let {
      var = STVar "x";
      premise = SQuantifiedPredicate [("x", Just Star)] [] "D" [STVar "a", var];
      marked = SPredicate "$MLF.Derived" [];
      rep = SCon "Rep" [var];
      source = SInstanceDecl [("a", Star)] [premise] "C" [SCon "Rep" [STVar "a"]] [];
      target = SInstanceDecl [("x", Star)] [Surface.viaOrigin rep, marked, SPredicate "C" [rep]] "C" [SCon "Wrap" [var]] [];
      reduced = Surface.simplifyInstanceContexts M.empty [("A", source)] M.empty [("B", target)];
      ordinary = SPredicate "C" [var];
      mixed = SClassDecl "Mixed" [("a", Star)] [premise, SPredicate "C" [STVar "a"]] []
    };
    check "via keeps a quantified premise without capturing an outer instance variable"
      (case reduced of {
        Right [(_, SInstanceDecl _ [_, SQuantifiedPredicate [(v, Just Star)] [] _ [STVar free, STVar bound]] _ _ _)] ->
          eqString free "x" && eqString v bound && not (eqString v free);
        _ -> False
      });
    check "ordinary projections retain their constructor slot after a quantified field"
      (case Surface.directSuperSlots (M.singleton "Mixed" mixed) (SPredicate "Mixed" [var]) of {
        [(i, p)] -> i == 1 && Surface.eqSPredBasic ordinary p; _ -> False
      })
  };

  quantifiedLexicalChecks :: DataEnv -> IO ();
  quantifiedLexicalChecks ds = do {
    let {
      info = Classes.Info (SClassDecl "C" [("a", Star)] [] []) "DC" "MkDC" [] [];
      infos = M.singleton "C" info;
      kinds = M.singleton "a" Star;
      pred = SQuantifiedPredicate [("b", Just Star)] [] "C" [SCon "PairF" [STVar "a", STVar "b"]];
      local = SQualified [pred] (SCon "Int" []);
      shadow = SForall Flexible "r" (STVar "a") (SForall Flexible "a" SBottom local);
      scoped = Dependency.NamedScopes M.empty;
      candidates = Classes.NamedEvidence [];
      env = Classes.qualifiedEnvironment scoped M.empty;
      signed = SSignature (SIntLit 1) (SAnnotation [] local);
      plan expr = Classes.planAtCountWithKinds kinds False False [] Nothing scoped ds infos 0 env candidates expr 1 Set.empty;
      function expr = Classes.planFunctionStepWithKinds kinds False False Nothing scoped ds infos 0 env candidates expr 1 Set.empty;
      unbound result = case result of {
        Left msg -> eqString msg "unbound annotation type variable: a";
        _ -> False
      };
      fInt = STypeApp (STVar "f") (SCon "Int" []);
      unaryKind = KArrow Star Star;
      higherUnannotated = SForall Flexible "f" SBottom (SQualified [SPredicate "C" [fInt]] fInt);
      higherAnnotated = SForall Flexible "f" (SBottomKind unaryKind) (SQualified [SPredicate "C" [fInt]] fInt);
      higherExpected = SForall Flexible "f" (SBottomKind unaryKind) (SArrow (SCon "DC" [fInt]) fInt);
      matchesHigher result = case result of {
        Right translated -> SourceEquality.eqSType translated higherExpected;
        _ -> False
      }
    };
    check "a later forall cannot shadow the outer variable in an earlier lower bound"
      (isRight (Classes.translateSchemeWithTypeScope True ds infos kinds shadow) &&
       isLeft (Classes.translateSchemeWithTypeScope True ds infos M.empty shadow) &&
       isLeft (Classes.translateLocalScheme ds infos shadow));
    check "public translateSchemeIn preserves Bool inferKinds vs rigid mode"
      (matchesHigher (Classes.translateSchemeIn True ds infos higherUnannotated) &&
       isLeft (Classes.translateSchemeIn False ds infos higherUnannotated) &&
       matchesHigher (Classes.translateSchemeIn False ds infos higherAnnotated));
    check "copied source definitions reset captured kinds on both planner paths"
      (isRight (plan signed) && isRight (function signed) &&
       unbound (plan (SSourceDefinition signed)) && unbound (function (SSourceDefinition signed)))
  };

  quantifiedHeadCoverageChecks :: DataEnv -> IO ();
  quantifiedHeadCoverageChecks ds = do {
    let {
      info = Classes.Info (SClassDecl "C" [("t", Star)] [] []) "DC" "MkDC" [] [];
      infos = M.singleton "C" info;
      int = SCon "Int" [];
      steps = range 1 5000;
      leftPair = foldlStrict (\t _ -> SCon "PairF" [t, int]) int steps;
      leftArrow = foldlStrict (\t _ -> SArrow t int) int steps;
      pairHead = SCon "PairF" [leftPair, STVar "a"];
      arrowHead = SArrow leftArrow (STVar "a");
      predicate names arg = SQuantifiedPredicate (map (\v -> (v, Just Star)) names) [] "C" [arg];
      checkHead arg = Classes.checkAllowedPredicate ds infos M.empty (predicate ["a"] arg);
      lateForall = SCon "PairF" [STVar "a", SForall Flexible "b" SBottom (STVar "b")];
      missing = SQualified [predicate ["z", "a", "b", "m"] pairHead] int;
      scoped = SQuantifiedPredicate [("a", Just Star)] [SPredicate "C" [SArrow (STVar "p") (STVar "a")]]
        "C" [SArrow pairHead (STypeApp (STVar "x") (STVar "p"))];
      raw = SForall Flexible "x" (STVar "x") (SQualified [scoped] (SArrow (STVar "body") (STVar "x")))
    };
    check "quantified head coverage reaches the final binder after 5000 left-nested pairs or arrows"
      (isRight (checkHead pairHead) && isRight (checkHead arrowHead));
    check "implicit binders and kind inference traverse deep quantified heads without a recursive type walk"
      (let {
        deep = SQualified [predicate ["a"] pairHead, predicate ["a"] arrowHead] (STVar "x");
        rewritten = P.renameFreeTypeVars (M.singleton "x" "y") deep
      } in eqList eqString (P.freeTypeVarsInOrder Set.empty rewritten) ["y"] &&
           eqList eqString (P.freeTypeNames [] rewritten) ["y"] &&
           isRight (Kinding.inferSchemeKinds ds (M.singleton "C" [Star]) (M.singleton "y" Star) True rewritten));
    check "source head coverage still rejects a later forall after finding every binder"
      (case checkHead lateForall of {
        Left msg -> eqString msg "higher-rank type inside quantified constraint argument is not supported";
        _ -> False
      });
    check "scheme translation reports every missing binder in declaration order"
      (case Classes.translateScheme ds infos missing of {
        Left msg -> eqString msg "quantified constraint variables must occur free in head: z, b, m";
        _ -> False
      });
    check "deep free-variable traversal preserves scope, order and repetitions"
      (eqList eqString (Classes.freePredicateRaw scoped) ["p", "x", "p"] &&
       eqList eqString (Classes.freeTypeRaw raw) ["x", "body", "p", "p"])
  };

  quantifiedDictionaryWidthChecks :: IO ();
  quantifiedDictionaryWidthChecks = do {
    let {
      dictionaries = M.fromList compareString [("DC", "C"), ("DD", "D")];
      registry = M.fromList compareString [("C", "DC"), ("D", "DD")];
      role = Boundary.GeneratedOrdinary Classes.quantifiedClassToken Classes.quantifiedClassToken;
      int = XCon "Int" [];
      r = XTyVar 100;
      domain n p =
        let {
          vs = map XTyVar (range 1 n);
          arg = foldlStrict (\t v -> XCon "PairF" [XVar v, t]) int vs;
          head = XCon "DD" [arg];
          body = foldr XArrow head (replicate p (XCon "DC" [int]))
        } in foldr (\v ty -> XForall v XBot ty) body vs;
      checked dom = Separate.checkedImportClasses dictionaries
        (XForall r (XArrow dom int) (XArrow (XCon "DC" [int]) (XVar r)));
      accepted = domain 64 64;
      asSurface dom = Separate.sourceSchemeIn dictionaries False dom;
      rejected dom needle =
        (case checked dom of { Left msg -> eqString msg needle; _ -> False }) &&
        isLeft (Separate.checkedImportConventions (\_ -> dictionaries) (M.singleton "f" (XArrow dom int))) &&
        not (isJust (Separate.quantifiedDictionaryPredicate dictionaries dom)) &&
        not (isJust (Classes.quantifiedDictClasses dictionaries (asSurface dom))) &&
        (case Boundary.validateRole registry role dom of {
          Left msg -> eqString msg "quantified slot is not a valid quantified dictionary type";
          _ -> False
        });
      ordinary = foldr (\v ty -> XForall (XTyVar v) XBot ty) int (range 1 65)
    };
    check "checked dictionary imports and role validation accept exactly 64 binders and premises"
      ((case checked accepted of { Right cs -> eqList eqString cs ["C", Classes.quantifiedClassToken]; _ -> False }) &&
       isJust (Classes.quantifiedDictClasses dictionaries (asSurface accepted)) &&
       isRight (Boundary.validateRole registry role accepted));
    check "oversized quantified slots fail before ABI reconstruction, ordinary rank-n types stay ordinary"
      (rejected (domain 65 1) "quantified constraint exceeds binder limit" &&
       rejected (domain 1 65) "quantified constraint exceeds premise limit" &&
       case checked ordinary of { Right cs -> eqList eqString cs ["C"]; _ -> False })
  };

  mlfQuantifiedConstraintsChecks :: IO ();
  mlfQuantifiedConstraintsChecks = let {
    intT = XCon "Int" [];
    unaryKind = KArrow Star Star;
    transKind = KArrow unaryKind unaryKind;
    containsText needle haystack =
      let {
        nLen = stringLength needle;
        hLen = stringLength haystack;
        scan i =
          if i + nLen > hLen then False
          else if Lexer.textStartsAt haystack i needle then True
          else scan (i + 1)
      } in scan 0;
    parseMlf name text = P.parseModule (name ++ ".emlf") (mlfHeader ++ text);
    parseShared name text = P.parseModule (name ++ ".hs") (prologue ++ "module " ++ name ++ " where\nimport MLF.Primitive\n" ++ text ++ "\n");
    compileMlf mode libs text =
      C.compileModulesWithPrelude mode libs "QuantConst.emlf" (mlfHeader ++ text);
    checkCompiledInt label mode libs text expected = do {
      compiledRes <- compileMlf mode libs text;
      compiled <- recursiveRight label (mapLeft C.prettyError compiledRes);
      let { term = C.compiledTerm compiled };
      checkedCur <- recursiveRight (label ++ " X.Check") (Check.checkClosed term);
      checkedInd <- recursiveRight (label ++ " IndependentCheck") (Independent.checkClosed term);
      check (label ++ " X.Check vs IndependentCheck alphaEq")
        (XT.alphaEq checkedCur (C.inferredType compiled) &&
         IndependentType.alphaEq checkedInd (C.inferredType compiled) &&
         IndependentType.alphaEq checkedCur checkedInd);
      parsed <- recursiveRight (label ++ " xMLF round-trip parse") (XP.parseTerm "<qc-xmlf>" (Pretty.prettyTerm term));
      rtCur <- recursiveRight (label ++ " xMLF round-trip X.Check") (Check.checkClosed parsed);
      rtInd <- recursiveRight (label ++ " xMLF round-trip IndependentCheck") (Independent.checkClosed parsed);
      check (label ++ " xMLF round-trip type and erasure")
        (XT.alphaEq rtCur checkedCur &&
         IndependentType.alphaEq rtInd checkedInd &&
         X.equalErased (X.erase term) (X.erase parsed));
      groundLocalInt label term expected
    };
    expectReject label mode libs text expectedPhase needle = do {
      res <- compileMlf mode libs text;
      check label (case res of {
        Left (CompileError actual msg) ->
          eqString (C.prettyPhase actual) expectedPhase &&
          (eqString needle "" || containsText needle msg);
        Right _ -> False
      })
    };
    expectParseReject label text needle =
      check label (case parseMlf "BadQC" text of {
        Left msg -> eqString needle "" || containsText needle msg;
        Right _ -> False
      });
    commonDefs = unlines
      [ "data Identity a = Identity a"
      , "runIdentity (Identity x) = x"
      , "instance Functor Identity where { fmap f (Identity x) = Identity (f x) }"
      , "instance Applicative Identity where { pure x = Identity x; (<*>) (Identity f) (Identity x) = Identity (f x) }"
      , "instance Monad Identity where { (>>=) (Identity x) f = f x }"
      , "data ReaderT r (m :: * -> *) a = ReaderT (r -> m a)"
      , "runReaderT (ReaderT f) r = f r"
      , "instance forall r (m :: * -> *). Functor m => Functor (ReaderT r m) where { fmap f (ReaderT g) = ReaderT (\\r -> fmap f (g r)) }"
      , "instance forall r (m :: * -> *). Applicative m => Applicative (ReaderT r m) where { pure x = ReaderT (\\_ -> pure x); (<*>) (ReaderT ff) (ReaderT fa) = ReaderT (\\r -> ff r <*> fa r) }"
      , "instance forall r (m :: * -> *). Monad m => Monad (ReaderT r m) where { (>>=) (ReaderT ma) f = ReaderT (\\r -> ma r >>= (\\a -> runReaderT (f a) r)) }"
      , "data IdentityT (m :: * -> *) a = IdentityT (m a)"
      , "runIdentityT (IdentityT ma) = ma"
      , "instance forall (m :: * -> *). Functor m => Functor (IdentityT m) where { fmap f (IdentityT ma) = IdentityT (fmap f ma) }"
      , "instance forall (m :: * -> *). Applicative m => Applicative (IdentityT m) where { pure x = IdentityT (pure x); (<*>) (IdentityT ff) (IdentityT fa) = IdentityT (ff <*> fa) }"
      , "instance forall (m :: * -> *). Monad m => Monad (IdentityT m) where { (>>=) (IdentityT ma) f = IdentityT (ma >>= (\\a -> runIdentityT (f a))) }"
      ]
  } in do {
    -- 1. Parser & AST: bare Nothing vs explicit Just Star, multi-var, 0/1/multi-premise, double-paren, Rank-2 non-regression, committed rejections
    check "Parser distinguishes bare forall m. (Nothing) vs explicit forall (m :: *). (Just Star)"
      (case (parseMlf "Bare" "module Bare where\nclass (forall m. Monad m => Monad (t m)) => MT (t :: (* -> *) -> * -> *) where { mt :: t Identity Int -> Int }\nmain = 1\n",
             parseMlf "Explicit" "module Explicit where\nclass (forall (m :: *). Monad m => Monad (t m)) => MT (t :: (* -> *) -> * -> *) where { mt :: t Identity Int -> Int }\nmain = 1\n") of {
        (Right (SourceModule _ _ _ _ _ [SClassDecl "MT" _ [SQuantifiedPredicate [("m", Nothing)] [SPredicate "Monad" [STVar "m"]] "Monad" [STypeApp (STVar "t") (STVar "m")]] _] _ _ _ _ _),
         Right (SourceModule _ _ _ _ _ [SClassDecl "MT" _ [SQuantifiedPredicate [("m", Just Star)] [SPredicate "Monad" [STVar "m"]] "Monad" [STypeApp (STVar "t") (STVar "m")]] _] _ _ _ _ _)) -> True;
        _ -> False
      });
    check "Parser accepts multi-var, multi-premise, 0-premise, mixed superclasses, and double-paren round-trip"
      (case parseMlf "Multi" (unlines
        [ "module Multi where"
        , "class (Eq t, forall (m :: * -> *) a. (Eq a, Monad m) => Show (t m a), forall m. Functor (t m)) => Mix (t :: (* -> *) -> * -> *) where { mix :: t Identity Int -> Int }"
        , "class ((forall (m :: * -> *). (Monad m) => Monad (t m))) => DoubleParen (t :: (* -> *) -> * -> *) where { dp :: t Identity Int -> Int }"
        , "f :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (forall m'. Monad m' => Monad (t m'), Monad m) => t m Int -> t m Int"
        , "f x = x"
        , "main = 1"
        ]) of {
        Right (SourceModule _ _ _ _ _ [SClassDecl "Mix" _ [SPredicate "Eq" _, SQuantifiedPredicate [("m", Just (KArrow Star Star)), ("a", Nothing)] [SPredicate "Eq" _, SPredicate "Monad" _] "Show" _, SQuantifiedPredicate [("m", Nothing)] [] "Functor" _] _, SClassDecl "DoubleParen" _ [SQuantifiedPredicate [("m", Just (KArrow Star Star))] [SPredicate "Monad" _] "Monad" _] _] _ _ _ _ _) -> True;
        _ -> False
      });
    check "Parser preserves Rank-2 function types without mistaking them for quantified contexts"
      (isRight (parseMlf "Rank2" "module Rank2 where\nf :: (forall a. a -> a) -> Int\nf g = g 1\ng :: forall (m :: * -> *). Monad m => (forall a. a -> a) -> m Int\ng h = pure (h 2)\nmain = 1\n"));
    expectParseReject "Parser rejects empty forall . quantified constraint"
      "module Bad where\nclass (forall . Monad Int) => Bad a where { bad :: a }\nmain = 1\n"
      "quantified constraint requires at least one type variable";
    expectParseReject "Parser rejects 0-var implication (Eq a => Show a) => in class superclass"
      "module Bad where\nclass (Eq a => Show a) => Bad a where { bad :: a }\nmain = 1\n"
      "implication predicate without forall variables is not supported";
    expectParseReject "Parser rejects 0-var implication in mixed context (Eq a, (Show a => Ord a)) =>"
      "module Bad where\nclass (Eq a, (Show a => Ord a)) => Bad a where { bad :: a }\nmain = 1\n"
      "implication predicate without forall variables is not supported";
    expectParseReject "Parser rejects 0-var grouped implication ((Eq a, Show a) => Ord a) =>"
      "module Bad where\nclass ((Eq a, Show a) => Ord a) => Bad a where { bad :: a }\nmain = 1\n"
      "implication predicate without forall variables is not supported";
    expectParseReject "Parser rejects 0-var implication in function signature"
      "module Bad where\nf :: forall a. (Eq a => Show a) => a -> a\nf x = x\nmain = 1\n"
      "implication predicate without forall variables is not supported";
    expectParseReject "Parser rejects nested implication inside quantified constraint"
      "module Bad where\nclass (forall m. Functor m => Monad m => Monad (t m)) => Bad (t :: (* -> *) -> * -> *) where { bad :: t Identity Int }\nmain = 1\n"
      "nested implication in quantified constraint is not supported";
    expectParseReject "Parser rejects nested quantified constraint in head"
      "module Bad where\nclass (forall m. Monad m => (forall n. Monad n => Monad (t m))) => Bad (t :: (* -> *) -> * -> *) where { bad :: t Identity Int }\nmain = 1\n"
      "nested quantified constraint in head is not supported";
    let {
      nestedHeadFrom base = foldlStrict (\inner _ -> "(forall a. C a (" ++ inner ++ ")) => Int") base (range 1 25);
      nestedHead = nestedHeadFrom "Int";
      mixedBadHead = foldlStrict (\inner _ -> "(Eq a, ((forall b. C b (" ++ inner ++ ")))) => Int") "Int ->" (range 1 25);
      missingResult input = case P.parseAnnotation input of {
        Left msg -> containsText "unexpected )" msg;
        Right _ -> False
      };
      wrappedPredicate n =
        "(Eq t, " ++ concatStrings (replicate n "(") ++ "C t" ++ concatStrings (replicate n ")") ++ ") => t -> Int";
      deepClass context = "module Bad where\nclass " ++ context ++ " => Bad t where { bad :: t }\nmain = 1\n"
    };
    check "twenty-five nested no-premise heads parse once then fail quantified argument admission"
      (case P.parseAnnotation nestedHead of {
        Right (SAnnotation [] (SQualified [p] _)) ->
          case Classes.resolveQuantifiedPredicate (DataEnv M.empty M.empty M.empty)
            (M.singleton "C" [Star, Star]) M.empty p of {
              Left msg -> containsText "class constraints must be translated before kind checking" msg;
              _ -> False
          };
        _ -> False
      });
    check "malformed quantified heads keep the innermost arrow error across 25 contexts"
      (missingResult (nestedHeadFrom "Int ->") && missingResult mixedBadHead &&
       missingResult "(Eq a, forall b. C b (Int ->)) => a -> Int");
    check "rank-N arguments without a context arrow remain ordinary types"
      (isRight (P.parseAnnotation "(forall a. a -> a) -> Int") &&
       isRight (P.parseAnnotation "((forall a. Eq a => a -> a)) -> Int"));
    check "predicate parentheses allow 64 redundant pairs and reject 65"
      (isRight (P.parseAnnotation (wrappedPredicate 64)) &&
       case P.parseAnnotation (wrappedPredicate 65) of {
         Left msg -> containsText "predicate parentheses exceed nesting limit" msg;
         Right _ -> False
       });
    expectParseReject "nested forall is rejected at the first nested binder"
      (deepClass ("(" ++ concatStrings (replicate 2000 "forall a. ") ++ "C a)"))
      "nested quantified constraint in head is not supported";
    expectParseReject "redundant predicate parentheses have bounded nesting"
      (deepClass (concatStrings (replicate 2000 "(") ++ "C t" ++ concatStrings (replicate 2000 ")")))
      "predicate parentheses exceed nesting limit";
    check "shared-haskell-v1 rejects quantified constraint in instance context"
      (case parseShared "BadInst" "class C (t :: (* -> *) -> * -> *) where { c :: t Maybe Int }\ninstance (forall m. Monad m => Monad (t m)) => C t where { c = c }\nmain = 1" of {
        Left msg -> containsText "quantified constraints are not supported in instance contexts" msg;
        Right _ -> False
      });

    -- 2. Kind inference & semantic validation (positive & negative)
    expectReject "Explicit forall (m :: *). is rigid and rejected when * -> * is needed" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "class (forall (m :: *). Monad m => Monad (t m)) => BadTrans (t :: (* -> *) -> * -> *) where { bt :: t IO Int }"
        , "main = 1"
        ]) "Inference" "kind mismatch in quantified constraint";
    expectReject "Explicit forall (m :: *). in function signature is rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "f :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (forall (m' :: *). Monad m' => Monad (t m')) => t m Int -> t m Int"
        , "f x = x"
        , "main = 1"
        ]) "Inference" "kind mismatch in quantified constraint";
    expectReject "Head coverage checked after type synonym expansion rejects dead quantified variable" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "type ConstK (a :: * -> *) (b :: * -> *) = a"
        , "class (forall m. Monad m => Monad (ConstK (t IO) m)) => BadCov (t :: (* -> *) -> * -> *) where { bc :: t IO Int }"
        , "main = 1"
        ]) "Inference" "quantified constraint variables must occur free in head";
    expectReject "Duplicate quantified variable rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "class (forall m m. Monad m => Monad (t m)) => BadDup (t :: (* -> *) -> * -> *) where { bd :: t IO Int }"
        , "main = 1"
        ]) "Inference" "duplicate quantified constraint variable";
    expectParseReject "Parser rejects a nested quantified premise before reading it"
      (unlines
        [ "module Bad where"
        , "class (forall m. (forall n. Monad n => Monad (t n)) => Monad (t m)) => BadNest (t :: (* -> *) -> * -> *) where { bn :: t IO Int }"
        , "main = 1"
        ]) "nested quantified constraints are not supported";
    expectReject "HasCallStack in quantified constraint head rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "class (forall m. Monad m => HasCallStack) => BadCS (t :: (* -> *) -> * -> *) where { bcs :: t IO Int }"
        , "main = 1"
        ]) "ModuleResolution" "HasCallStack is not allowed in quantified constraints";
    expectReject "HasCallStack in quantified constraint premise rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "class (forall m. HasCallStack => Monad (t m)) => BadCS2 (t :: (* -> *) -> * -> *) where { bcs2 :: t IO Int }"
        , "main = 1"
        ]) "Inference" "HasCallStack is not permitted in a quantified constraint";
    expectReject "Superclass cycle through quantified head (A -> B -> A) rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "class (forall a. B a) => A a where { ma :: a -> Int }"
        , "class (forall a. A a) => B a where { mb :: a -> Int }"
        , "main = 1"
        ]) "Inference" "cyclic superclass hierarchy";
    expectReject "Self superclass cycle through quantified head (A -> A) rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "class (forall a. A a) => A a where { ma :: a -> Int }"
        , "main = 1"
        ]) "Inference" "cyclic superclass hierarchy";
    expectReject "Quantified constraint in instance context rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "class C (t :: (* -> *) -> * -> *) where { mc :: t IO Int }"
        , "data Box (m :: * -> *) a = Box (m a)"
        , "instance (forall m. Monad m => Monad (Box m)) => C Box where { mc = Box (ioReturn 1) }"
        , "main = 1"
        ]) "Inference" "quantified constraints are not permitted in an instance context";
    expectReject "UndecidableInstances cannot relax coverage of a quantified superclass" ImplicitPrelude M.empty
      (unlines
        [ "{-# LANGUAGE UndecidableInstances #-}"
        , "module Bad where"
        , "class QGet a b | a -> b where { qget :: a -> b }"
        , "class (forall a. QGet a t => QGet t Int) => QCap t where { qcap :: t -> Int }"
        , "main = 1"
        ]) "Inference" "quantified constraint variables must occur free in head";
    expectReject "UndecidableInstances cannot introduce a quantified instance premise" ImplicitPrelude M.empty
      (unlines
        [ "{-# LANGUAGE UndecidableInstances #-}"
        , "module Bad where"
        , "class C a where { c :: a -> Int }"
        , "class D a where { d :: a -> Int }"
        , "instance (forall a. C a) => D Int where { d n = n }"
        , "main = 1"
        ]) "Inference" "quantified constraints are not permitted in an instance context";
    -- An unused result still has to agree with the evidence in scope.
    let {
      convertClass = "class Convert a b | a -> b where { convert :: a -> b }; ";
      throughSub = convertClass ++ "class Convert a b => Sub a b where { sub :: a -> b }; ";
      discarded = "(\\x y -> x) 42 (convert x) } in 42";
      fdInt label text = checkCompiledInt label ImplicitPrelude M.empty text 42
    };
    fdInt "FD given improves a discarded result"
      (convertClass ++ "let { f :: forall a b. Convert a b => a -> Int; f = \\x -> " ++ discarded);
    fdInt "FD given-projection improves a discarded result"
      (throughSub ++ "let { f :: forall a b. Sub a b => a -> b -> Int; f = \\x y -> " ++ discarded);
    pairResult <- compileMlf ImplicitPrelude M.empty
      (convertClass ++ "let f = \\x -> (convert x, convert x) in f");
    pairCompiled <- recursiveRight "FD wanted-pair" (mapLeft C.prettyError pairResult);
    check ("FD wanted-pair shares one dictionary and one result variable / " ++ C.sourceType pairCompiled)
      (case C.inferredType pairCompiled of {
        XForall a XBot (XForall b XBot (XArrow (XCon _ [u,v]) (XArrow x (XCon "(,)" [y,z])))) ->
          containsText "Convert " (C.sourceType pairCompiled) &&
          all (\t -> XT.alphaEq t (XVar a)) [u,x] &&
          all (\t -> XT.alphaEq t (XVar b)) [v,y,z];
        _ -> False
      });
    -- The FD ignores t. Erasing a rule's forall would force Int ~ Bool
    -- on the first column match, even though the rule cannot prove this use.
    let {
      pickClass = "class Pick a b t | a -> b where { pick :: a -> t -> b }; ";
      pickInt = pickClass ++ "instance Pick Int Int Int where { pick x y = x }; ";
      rule = "(forall t. Pick Int Bool t)";
      cap = "class " ++ rule ++ " => Cap a where { cap :: a -> Int }; ";
      usePick given = "let { f :: " ++ given ++ " => Int -> Int; f = \\x -> pick x 42 } in 42";
      needRule = "let { need :: " ++ rule ++ " => Int -> Int; need = \\x -> x } in "
    };
    fdInt "FD ignores a premise-free quantified given" (pickInt ++ usePick rule);
    fdInt "FD ignores a quantified given with a premise"
      (pickInt ++ usePick "(forall t. Eq t => Pick Int Bool t)");
    fdInt "FD ignores a selector returning a quantified rule" (pickInt ++ cap ++ usePick "Cap Int");
    fdInt "FD ignores a forwarded quantified wanted"
      (pickInt ++ needRule ++ "let { f :: " ++ rule ++ " => Int -> Int; f = \\x -> need x } in 42");
    expectReject "FD leaves an unsatisfied quantified superclass to evidence resolution" ImplicitPrelude M.empty
      (pickInt ++ cap ++ "instance Cap Int where { cap x = x }; cap 42")
      "Resolution" "no instance or given constraint";
    let {
      pickDecl = DataDecl "Pick" ["a","b","t"] [ConstructorDecl "MkPick" []];
      witnessType = SForall Flexible "t" SBottom (SCon "Pick" [SCon "Int" [],SCon "Bool" [],STVar "t"]);
      requests name = [SWanted name [], SWantedRefs name [], SWantedScope name (CandidateEnvironment GlobalScope [])];
      hasRole expected expr = case Constraint.generateProgram (SProgram [pickDecl] (SGivenScope [] expr)) of {
        Left _ -> False;
        Right cs -> case Constraint.skeleton cs of {
          QuantifiedWanted _ _ -> expected;
          Typed _ _ -> not expected
        }
      };
      witnesses = requests "$MLF.Quantified"
    };
    check "FD request provenance survives explicit, referenced and shared candidate stores"
      (all (hasRole False) (requests "Pick") && all (hasRole True) witnesses &&
       all (hasRole True) (map (SChecked witnessType) witnesses));
    -- Exercise both parameter representations before elaboration. The
    -- graphs differ only in the owner of t: forall t. Pick Int Bool t -> Int
    -- versus (forall t. Pick Int Bool t) -> Int. A flexible constructor
    -- below Pick is present in both and cannot decide the outcome.
    let {
      pickInstance = XCon "Pick" [intT,intT,intT];
      pickCandidates = [(InstanceEvidence, "pickInt", pickInstance)];
      pickGraph owner = Graph.mkGraph (IM.fromList
        [ (0, Node (GGen 1) Nothing Flexible)
        , (1, Node (GArr 2 6) (Just 0) Flexible)
        , (2, Node (GCon "Pick" [3,4,5]) (Just 1) Rigid)
        , (3, Node (GCon "Int" []) (Just 2) Flexible)
        , (4, Node (GCon "Bool" []) (Just 2) Rigid)
        , (5, Node GBot (Just owner) Flexible)
        , (6, Node (GCon "Int" []) (Just 1) Rigid)
        , (7, Node (GGen 8) (Just 0) Flexible)
        , (8, Node (GCon "Int" []) (Just 7) Flexible)
        ]) IM.empty 9;
      slot = XName 0 "slot";
      slotBody = Typed 7 (FIntegerLiteral 42);
      slotProof = Edge 7 6;
      slotLambda = FLambda slot 2 slotBody slotProof;
      solveSlot candidates form owner = Constraint.solveFileConstraintsWithDeps
        (FunDepEnv Data.emptyDataEnv (M.singleton "Pick" [([0],[1])]) candidates)
        True Constraint.NoFlushCache (Constraints (pickGraph owner) (Typed 0 form) [] []);
      fdMismatch outcome = case outcome of {
        Left msg -> containsText "type constructor mismatch" msg; _ -> False
      };
      checkSlot label form = do {
        check (label ++ " ordinary parameter exposes incompatible output")
          (fdMismatch (solveSlot pickCandidates form 1));
        check (label ++ " keeps the inner forall local") (isRight (solveSlot pickCandidates form 2))
      };
      directRows ty = [(GivenEvidence, "given", ty)];
      selectorRows ty = let { a = XTyVar 17; parent t = XCon "Cap" [t] } in
        [(GivenEvidence, "parent", parent intT),
         (SuperclassEvidence, "selector", XForall a XBot (XArrow (parent (XVar a)) ty))];
      checkRows label rows = let {
        t = XTyVar 18;
        headTy = XCon "Pick" [intT,intT,XVar t];
        skips ty = isRight (solveSlot (rows (XForall t XBot ty)) slotLambda 1)
      } in do {
        check (label ++ " preserves an ordinary fact") (fdMismatch (solveSlot (rows pickInstance) slotLambda 1));
        check (label ++ " excludes both rule shapes") (skips headTy && skips (XArrow (XCon "Eq" [XVar t]) headTy))
      }
    };
    checkSlot "FD lambda" slotLambda;
    checkSlot "FD dictionary prefix" (FBindDictionaries [(slot,2)] slotBody slotProof);
    checkRows "FD declared given" directRows;
    checkRows "FD declared selector" selectorRows;
    expectReject "UndecidableInstances expansion under a quantified witness keeps depth 64" ImplicitPrelude M.empty
      (unlines
        [ "{-# LANGUAGE UndecidableInstances #-}"
        , "module Bad where"
        , "data Box a = Box a"
        , "class C a where { c :: a -> Int }"
        , "instance forall a. C (Box a) => C a where { c _ = 0 }"
        , "class (forall a. C a) => D t where { d :: t -> Int }"
        , "instance D Int where { d x = x }"
        , "main = d (42 :: Int)"
        ]) "Resolution" "dictionary resolution depth limit exceeded";
    expectReject "Quantified constraint in class method signature rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "class C (t :: (* -> *) -> * -> *) where { mc :: forall (m :: * -> *). (forall m'. Monad m' => Monad (t m')) => t m Int -> t m Int }"
        , "main = 1"
        ]) "Inference" "quantified constraints are not permitted in class method contexts";
    expectReject "An ordinary predicate and a default do not admit a quantified method context" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "class Bad (f :: * -> *) where"
        , "  bad :: forall b. (Eq b, forall x. Eq x => Eq (f x)) => f b -> Bool"
        , "  bad x = x == x"
        , "main = 1"
        ]) "Inference" "quantified constraints are not permitted in class method contexts";
    expectReject "Quantified constraint inside arrow rejected" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "f :: forall (t :: (* -> *) -> * -> *). ((forall m. Monad m => Monad (t m)) => Int) -> Int"
        , "f _ = 1"
        , "main = 1"
        ]) "Inference" "class constraints must occur at the outside of a type scheme";
    expectReject "Higher-rank forall inside quantified constraint argument rejected (R1 P1-6)" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "data T a b = T a b"
        , "class C a where { c :: a -> Int }"
        , "f :: (forall a. C (T a (forall b. b -> b))) => Int -> Int"
        , "f x = x"
        , "main = 1"
        ]) "Inference" "higher-rank type inside quantified constraint argument";
    expectReject "Exponential doubling kind in quantified constraint rejected cleanly by bounded kind solver (R1 P0-2)" ImplicitPrelude M.empty
      (let {
        ks = range 0 23;
        rowParams = intercalate " " (map (\i -> "a" ++ showInt i) ks);
        qVars = intercalate " " (map (\i -> "f" ++ showInt i) ks);
        rowArgs =
          intercalate " "
            ( "f23"
              : map (\i -> "(f" ++ showInt i ++ " f" ++ showInt (i + 1) ++ " f" ++ showInt (i + 1) ++ ")") (reverse (range 0 22))
            )
      } in unlines
        [ "module Bad where"
        , "data Row " ++ rowParams ++ " = Row"
        , "class C a where { c :: a -> Int }"
        , "class (forall " ++ qVars ++ ". C (Row " ++ rowArgs ++ ")) => D z where { d :: z -> Int }"
        , "main = 1"
        ]) "Inference" "quantified constraint kind exceeds size limit";
    quantifiedTraversalChecks;
    quantifiedImplicitChecks;
    quantifiedDictionaryWidthChecks;
    expectReject "Wide quantified constraint exceeding binder limit rejected cleanly (R1 P0-3)" ImplicitPrelude M.empty
      (let {
        ks = range 0 64;
        vars = intercalate " " (map (\i -> "a" ++ showInt i) ks)
      } in unlines
        [ "module Bad where"
        , "class C a where { c :: a -> Int }"
        , "class (forall " ++ vars ++ ". C a0) => D z where { d :: z -> Int }"
        , "main = 1"
        ]) "ModuleResolution" "quantified constraint exceeds binder limit";
    expectReject "Wide quantified constraint exceeding premise limit rejected cleanly (R1 P0-3)" ImplicitPrelude M.empty
      (let {
        prems = intercalate ", " (replicate 65 "C a")
      } in unlines
        [ "module Bad where"
        , "class C a where { c :: a -> Int }"
        , "class (forall a. (" ++ prems ++ ") => C a) => D z where { d :: z -> Int }"
        , "main = 1"
        ]) "ModuleResolution" "quantified constraint exceeds premise limit";
    expectReject "Local quantified signature kind mismatch against captured outer variable rejected (R1 P1-4)" ImplicitPrelude M.empty
      (unlines
        [ "module Bad where"
        , "f :: forall (t :: *). t -> Int"
        , "f x = let { go :: (forall n. Monad n => Monad (t n)) => Int -> Int; go y = y } in go 1"
        , "main = 1"
        ]) "Inference" "kind mismatch in quantified constraint";

    -- 3. End-to-end compilation, X.Check, IndependentCheck, xMLF round-trip & execution
    let {
      boxEq = unlines
        [ "data Box a = Box a"
        , "instance forall a. Eq a => Eq (Box a) where { (==) (Box x) (Box y) = x == y }"
        ]
    };
    checkCompiledInt "A constrained default uses its Eq argument to instantiate its owner's quantified superclass"
      ImplicitPrelude M.empty
      (unlines
        [ "module Main where"
        , boxEq
        , "class (forall a. Eq a => Eq (f a)) => CompareF (f :: * -> *) where"
        , "  sameF :: forall b. Eq b => f b -> f b -> Bool"
        , "  sameF x y = x == y"
        , "instance CompareF Box where {}"
        , "givenF :: forall (f :: * -> *) b. (CompareF f, Eq b) => f b -> f b -> Bool"
        , "givenF x y = sameF x y"
        , "ruleF :: forall (g :: * -> *) b. (forall a. Eq a => Eq (g a), Eq b) => Box (g b) -> Box (g b) -> Bool"
        , "ruleF x y = sameF x y"
        , "main = if sameF (Box True) (Box True) then"
        , "         if givenF (Box False) (Box True) then 0 else"
        , "           if ruleF (Box (Box True)) (Box (Box True)) then 42 else 0"
        , "       else 0"
        ]) 42;
    checkCompiledInt "A constrained instance method projects a rule and improves a discarded FD result"
      ImplicitPrelude M.empty
      (unlines
        [ "module Main where"
        , boxEq
        , "class Convert a b | a -> b where { convert :: a -> b }"
        , "instance Convert Int Bool where { convert n = n == 42 }"
        , "class (forall a. Eq a => Eq (f a)) => HasEq (f :: * -> *) where { tag :: f Int -> Int }"
        , "instance HasEq Box where { tag (Box n) = n }"
        , "class (forall a. Eq a => Eq (f a)) => UseEq (f :: * -> *) t where"
        , "  useEq :: forall a b. (Convert a b, Eq a) => f a -> f a -> a -> t -> Int"
        , "instance forall (f :: * -> *). HasEq f => UseEq f Int where"
        , "  useEq u v x n = if u == v then (\\keep unused -> keep) n (convert x) else 0"
        , "main = useEq (Box 3) (Box 3) (42 :: Int) (42 :: Int)"
        ]) 42;
    -- Put the second binder first in the evidence at both levels. The
    -- method itself keeps a single binder to isolate superclass layout.
    checkCompiledInt "Reverse forall in a function and a two-binder superclass under an instance given"
      ImplicitPrelude M.empty
      (unlines
        [ "module Main where"
        , boxEq
        , "outer :: forall a (m :: * -> *). (forall x. Eq x => Eq (m x)) => a -> m Int -> Bool"
        , "outer _ mx = mx == mx"
        , "data Tag t = Tag t"
        , "class Row t a b where { row :: t -> a -> b -> b -> Bool }"
        , "instance forall t a b. (Eq t, Eq b) => Row (Tag t) a b where"
        , "  row (Tag z) _ x y = if z == z then x == y else False"
        , "class (forall a b. Eq b => Row t a b) => Rows t where"
        , "  matches :: forall b. Eq b => t -> b -> b -> Bool"
        , "instance forall t. Eq t => Rows (Tag t) where { matches _ x y = x == y }"
        , "project :: forall t. Rows t => t -> Bool"
        , "project t = if matches t False True then False else row t (0 :: Int) True True"
        , "main = if outer True (Box 7) then (if project (Tag (1 :: Int)) then 42 else 0) else 0"
        ]) 42;
    -- Both fields mention their second binder first. In the Wrapped method
    -- only the Gather t projection and the local Combine m can supply Row t a m.
    checkCompiledInt "GivenAM and ContextAM with a reversed quantified superclass and a quantified caller"
      ImplicitPrelude M.empty
      (unlines
        [ "module Main where"
        , "class Combine m where { combine :: m -> m -> m }"
        , "instance Combine Int where { combine x y = x + y }"
        , "data Box a = Box a"
        , "instance forall a. Combine a => Combine (Box a) where"
        , "  combine (Box x) (Box y) = Box (combine x y)"
        , "class Row (t :: * -> *) a b where { row :: (a -> b) -> t a -> b }"
        , "class (forall a b. Combine b => Row t a b) => Gather (t :: * -> *) where"
        , "  gather :: forall a m. Combine m => (a -> m) -> t a -> m"
        , "data Duo p a = Duo p a a"
        , "instance forall p a b. (Eq p, Combine b) => Row (Duo p) a b where"
        , "  row f (Duo p x y) = if p == p then combine (f x) (f y) else f x"
        , "instance forall p. Eq p => Gather (Duo p) where"
        , "  gather f xs = row f xs"
        , "newtype Wrapped t a = Wrapped (t a)"
        , "instance forall (t :: * -> *) a b. (Gather t, Combine b) => Row (Wrapped t) a b where"
        , "  row f (Wrapped xs) = gather f xs"
        , "instance forall (t :: * -> *). Gather t => Gather (Wrapped t) where"
        , "  gather f (Wrapped xs) = row f xs"
        , "point :: Bool -> Int"
        , "point x = if x then 20 else 22"
        , "viaRow :: forall (t :: * -> *). Gather t => t Bool -> Int"
        , "viaRow xs = row point xs"
        , "viaRule :: forall (t :: * -> *) (g :: * -> *). (Gather t, forall x. Combine x => Combine (g x)) => (Bool -> g Int) -> t Bool -> g Int"
        , "viaRule f xs = gather f xs"
        , "main = if viaRow (Wrapped (Duo (1 :: Int) True True)) == 40 then"
        , "         case viaRule (\\x -> Box (point x)) (Wrapped (Duo (2 :: Int) False True)) of { Box n -> n }"
        , "       else 0"
        ]) 42;
    checkCompiledInt "implicit outer transformer and locally quantified Monad premise"
      ImplicitPrelude M.empty
      (unlines
        [ "module Main where"
        , "class C (f :: * -> *) where { c :: f Int -> Int }"
        , "data WrapQ (m :: * -> *) a = WrapQ a"
        , "instance forall (m :: * -> *). C (WrapQ m) where { c (WrapQ n) = n }"
        , "f :: (forall m. Monad m => C (t m)) => t IO Int -> Int"
        , "f x = c x"
        , "seed :: WrapQ IO Int"
        , "seed = WrapQ 37"
        , "main = f seed"
        ]) 37;
    checkCompiledInt "MonadTrans, transitive Monad/Applicative/Functor, 2-layer stack, 0-premise, liftCallCC signature, covariant forwarding, unsigned call, local call, type synonym, outer context & shadowing"
      ImplicitPrelude M.empty
      (unlines
        [ "module Main where"
        , commonDefs
        , "type IdK (f :: * -> *) = f"
        , "class (forall m. Monad m => Monad (t (IdK m))) => MonadTrans (t :: (* -> *) -> * -> *) where"
        , "  lift :: forall (m :: * -> *) a. m a -> t m a"
        , "instance forall r. MonadTrans (ReaderT r) where { lift ma = ReaderT (\\_ -> ma) }"
        , "instance MonadTrans IdentityT where { lift ma = IdentityT ma }"
        , "class MonadTrans t => SubTrans (t :: (* -> *) -> * -> *) where { subTag :: t Identity Int -> Int }"
        , "instance forall r. SubTrans (ReaderT r) where { subTag _ = 1 }"
        , "class (forall m. Functor (t m)) => AlwaysFunctor (t :: (* -> *) -> * -> *) where { afVal :: t Identity Int -> Int }"
        , "data ConstT (m :: * -> *) a = ConstT a"
        , "instance forall (m :: * -> *). Functor (ConstT m) where { fmap f (ConstT a) = ConstT (f a) }"
        , "instance AlwaysFunctor ConstT where { afVal (ConstT n) = n }"
        , "class (forall r. Eq r => Eq (w r)) => WrapEq (w :: * -> *) where { wsTag :: w Int -> Int }"
        , "data BoxW r a = BoxW a"
        , "instance forall r a. Eq a => Eq (BoxW r a) where { (==) (BoxW x) (BoxW y) = x == y }"
        , "instance forall r. Eq r => WrapEq (BoxW r) where { wsTag _ = 2 }"
        , "useTrans :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (MonadTrans t, Monad m) => m Int -> t m Int"
        , "useTrans mx = fmap (\\x -> x + 1) (pure (\\y -> y + 2) <*> (lift mx >>= (\\z -> pure (z + 3))))"
        , "useTwo :: forall (t :: (* -> *) -> * -> *) (u :: (* -> *) -> * -> *) (m :: * -> *). (MonadTrans t, MonadTrans u, Monad m) => m Int -> t (u m) Int"
        , "useTwo mx = lift (lift mx >>= (\\a -> pure (a + 1))) >>= (\\b -> pure (b + 2))"
        , "useAF :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). AlwaysFunctor t => t m Int -> t m Int"
        , "useAF = fmap (\\x -> x + 3)"
        , "useQuant :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (forall m'. Monad m' => Monad (t m'), Monad m) => t m Int -> t m Int"
        , "useQuant tma = tma >>= (\\x -> pure (x + 4))"
        , "forwardFromSub :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (SubTrans t, Monad m) => t m Int -> t m Int"
        , "forwardFromSub = useQuant"
        , "covariantFun :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (forall m'. Monad m' => Functor (t m'), Monad m) => t m Int -> t m Int"
        , "covariantFun = fmap (\\x -> x + 5)"
        , "forwardCov :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (MonadTrans t, Monad m) => t m Int -> t m Int"
        , "forwardCov = covariantFun"
        , "concreteQ :: ReaderT Int Identity Int -> ReaderT Int Identity Int"
        , "concreteQ = useQuant"
        , "unsignedQ = useQuant (ReaderT (\\r -> Identity (r + 1)))"
        , "localQ :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (MonadTrans t, Monad m) => t m Int -> t m Int"
        , "localQ x = let { go :: (forall n. Monad n => Monad (t n)) => t m Int -> t m Int; go y = useQuant y } in go x"
        , "localShadow :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (MonadTrans t, Monad m) => t m Int -> Int"
        , "localShadow x = let { go :: forall (m :: *). (forall n. Monad n => Monad (t n)) => m -> m; go z = z } in go 0"
        , "loopQuant b x = case b of { True -> useQuant x; False -> loopQuant True x }"
        , "useWS :: forall (w :: * -> *). WrapEq w => w Int -> Int"
        , "useWS x = if x == x then wsTag x else 0"
        , "main :: Int"
        , "main ="
        , "  runIdentity (runReaderT (useTrans (Identity 1)) 0)"           -- 1+3+2+1 = 7
        , "  + runIdentity (runIdentityT (runReaderT (useTwo (Identity 2)) 0))" -- 2+1+2 = 5
        , "  + (case useAF (ConstT 3 :: ConstT Identity Int) of { ConstT n -> n })" -- 3+3 = 6
        , "  + runIdentity (runReaderT (forwardFromSub (ReaderT (\\r -> Identity r))) 1)" -- 1+4 = 5
        , "  + runIdentity (runReaderT (forwardCov (ReaderT (\\r -> Identity r))) 1)"     -- 1+5 = 6
        , "  + runIdentity (runReaderT (concreteQ (ReaderT (\\r -> Identity r))) 1)"      -- 1+4 = 5
        , "  + runIdentity (runReaderT unsignedQ 1)"                                       -- 1+1+4 = 6
        , "  + runIdentity (runReaderT (localQ (ReaderT (\\r -> Identity r))) 0)"         -- 0+4 = 4
        , "  + localShadow (ReaderT (\\r -> Identity r))"                                   -- 0
        , "  + (runIdentity (runReaderT (loopQuant False (ReaderT (\\r -> Identity r))) 0) - 4)" -- 4-4 = 0
        , "  - useWS (BoxW 0 :: BoxW Int Int)"                                             -- -2 -> total 42
        ]) 42;

    checkCompiledInt "instance method local quantified signature captures its instance variable"
      ImplicitPrelude M.empty
      (unlines
        [ "module Main where"
        , "data Box a = Box a"
        , "data PairF a b = PairF a b"
        , "class C a where { mc :: a -> Int }"
        , "class F a where { mf :: a -> Int }"
        , "instance forall a. F (Box a) where { mf x = let { go :: (forall b. C (PairF a b) => C (PairF a b)) => Int -> Int; go n = n } in go 42 }"
        , "main :: Int"
        , "main = mf (Box 0)"
        ]) 42;

    -- 3b. Ordinary deep Box^64 instance proof preserved without quantified depth cap (R1 P1-1)
    checkCompiledInt "Ordinary non-quantified C (Box^64 Int) proof succeeds without 64-depth truncation (R1 P1-1)"
      ImplicitPrelude M.empty
      (let {
        mkVal n = if n == 0 then "0" else "(Box " ++ mkVal (n - 1) ++ ")"
      } in unlines
        [ "module Main where"
        , "data Box a = Box a"
        , "class C a where { c :: a -> Int }"
        , "instance C Int where { c x = x }"
        , "instance forall a. C a => C (Box a) where { c (Box x) = c x + 1 }"
        , "main :: Int"
        , "main = c " ++ mkVal 64
        ]) 64;

    -- A generated superclass must request the entire implication. Chain0
    -- consumes the first slot, so Chain255 is the final admissible row.
    do {
      let {
        header = "module Main where\nimport MLF.Primitive (Int)\n";
        chain i = "Chain" ++ showInt i;
        declare top arg i =
          let { parent = if i == top then "" else chain (i + 1) ++ " " ++ arg ++ " => " }
          in "class " ++ parent ++ chain i ++ " a where { m" ++ showInt i ++ " :: a -> Int }";
        hierarchy top arg = unlines (map (declare top arg) (reverse (range 0 top)));
        wrap headText = unlines
          [ "class (forall a. Chain0 a => " ++ headText ++ ") => Wrap t where { w :: t -> Int }"
          , "instance Wrap Int where { w x = x }"
          , "main = w (42 :: Int)"
          ];
        quantifiedChain n = header ++ hierarchy n "a" ++ wrap (chain n ++ " a");
        doubling = header ++ unlines
          [ "data PairF a b = PairF a b"
          , "data BoxF a = BoxF a"
          , "class D a where { md :: a -> Int }"
          , "instance forall a. D (BoxF a) where { md _ = 0 }"
          ] ++ hierarchy 40 "(PairF a a)" ++ wrap "D (BoxF a)";
        ordinary = header ++ hierarchy 260 "a" ++ unlines
          [ "class Chain260 a => Wrap a t where { w :: a -> t -> Int }"
          , "instance forall a. Chain0 a => Wrap a Int where { w _ n = n }"
          , "main = let { use :: forall a. Chain0 a => a -> Int; use x = w x (42 :: Int) } in 42"
          ];
        acceptsChain label src = do {
          outcome <- compileMlf NoImplicitPrelude M.empty src;
          compiled <- recursiveRight label (mapLeft C.prettyError outcome);
          checked <- recursiveRight (label ++ " IndependentCheck") (Independent.checkClosed (C.compiledTerm compiled));
          check label (IndependentType.alphaEq checked intT);
          groundLocalInt label (C.compiledTerm compiled) 42
        }
      };
      acceptsChain "generated quantified superclass accepts 255 projections" (quantifiedChain 255);
      expectReject "generated quantified superclass rejects projection 256" NoImplicitPrelude M.empty
        (quantifiedChain 256) "Resolution" "dictionary closure limit exceeded";
      expectReject "generated quantified superclass rejects projection 260" NoImplicitPrelude M.empty
        (quantifiedChain 260) "Resolution" "dictionary closure limit exceeded";
      expectReject "generated quantified superclass rejects doubling before the BoxF instance" NoImplicitPrelude M.empty
        doubling "Resolution" "type-size limit";
      acceptsChain "ordinary instance superclass can project 260 times" ordinary
    };

    -- 3c. Outer lambda XName does not collide with quantified evidence lambdas across multi-premise gap (R1 P1-2)
    checkCompiledInt "Quantified evidence lambdas avoid outer ordinary lambda XName identities (R1 P1-2)"
      ImplicitPrelude M.empty
      (let {
        prems = intercalate ", " (replicate 12 "D a")
      } in unlines
        [ "module Main where"
        , "class D a where { dd :: a -> Int }"
        , "class E b where { ee :: b -> Int }"
        , "instance D Int where { dd _ = 1 }"
        , "instance E Int where { ee x = x + 40 }"
        , "use :: (forall a. (" ++ prems ++ ") => D a) => Int -> Int"
        , "use n = n + dd 0"
        , "outer :: forall b. E b => b -> Int"
        , "outer x = use (ee x)"
        , "main :: Int"
        , "main = outer 1"
        ]) 42;

    -- 3d. Quantified-only unsigned single-member self-recursive worker compiles & checks cleanly (终审二席 P1-1)
    do {
      resOnly <- compileMlf ImplicitPrelude M.empty
        (unlines
          [ "module Main where"
          , "data Box a = Box a"
          , "class C a where { mc :: a -> Int }"
          , "class D a where { md :: a -> Int }"
          , "need :: (forall a. C a => D (Box a)) => Bool -> Bool"
          , "need b = b"
          , "loopOnly x = loopOnly (need x)"
          , "main :: Int"
          , "main = 42"
          ]);
      compOnly <- recursiveRight "compile quantified-only unsigned self-recursive worker" (mapLeft C.prettyError resOnly);
      _ <- recursiveRight "IndependentCheck quantified-only unsigned self-recursive worker"
        (Independent.checkClosed (C.compiledTerm compOnly));
      groundLocalInt "quantified-only unsigned self-recursive worker compiles cleanly" (C.compiledTerm compOnly) 42
    };

    check "recursive worker checks ordinary registry slots on both sides of a quantified slot"
      (let {
        token = Classes.quantifiedClassToken;
        worker = SBindDictionaries ["g1", "g2"] (SLetRec [("loop", InferRecursive, SVar "loop")] (SVar "loop"));
        member = ("owner", Nothing, worker);
        labels cs = Source.workerPrefixLabels
          (Source.PreparedGroup [member] [member] [] (M.singleton "C" "DC") [("owner", cs, False)] Nothing []);
        missing cs = case labels cs of {
          Left msg -> eqString msg "recursive evidence has no ordinary class"; _ -> False
        }
      } in missing [token, "Missing"] && missing ["Missing", token] &&
        (case labels [token, "C"] of { Right Nothing -> True; _ -> False }) &&
        (case labels ["C", "C"] of { Right (Just [("g1", "C", "DC"), ("g2", "C", "DC")]) -> True; _ -> False }));

    check "forall substitution preserves the original bound and avoids capture in nested qualified types"
      (let {
        inner = SQuantifiedPredicate [("a", Just Star)] [] "C" [SCon "Pair" [STVar "b_1", STVar "a"]];
        p = SPredicate "D" [SForall Flexible "b" (STVar "b_1")
              (SQualified [inner] (SArrow (STVar "b") (STVar "b_2")))];
        safe result = case result of {
          SPredicate "D" [SForall Flexible n (STVar "b")
            (SQualified [SQuantifiedPredicate [("a", Just Star)] [] "C" [SCon "Pair" [STVar "b", STVar "a"]]]
              (SArrow (STVar v) (STVar "b_2")))] ->
                eqString n v && not (elem eqString n ["b", "b_1", "b_2"]);
          _ -> False
        }
      } in safe (Classes.substitutePredicate "b_1" (STVar "b") p) &&
           safe (Surface.substSPredBasic (M.singleton "b_1" (STVar "b")) p));

    check "Classes.substitutePredicate is capture-avoiding (forward and target-collision reverse, R1 P2-1)"
      (let {
        p = SQuantifiedPredicate [("m", Just unaryKind)] [SPredicate "Monad" [STVar "m"]] "Monad" [STypeApp (STVar "t") (STVar "m")];
        res = Classes.substitutePredicate "t" (SCon "ReaderT" [STVar "m"]) p;
        pClosed = SQuantifiedPredicate [("m", Just Star)] [] "C" [STVar "m"];
        resRev = Classes.substitutePredicate "m_1" (STVar "m") pClosed
      } in (case res of {
        SQuantifiedPredicate [(v, Just (KArrow Star Star))] [SPredicate "Monad" [STVar v1]] "Monad" [STypeApp (SCon "ReaderT" [STVar "m"]) (STVar v2)] ->
          not (eqString v "m") && eqString v v1 && eqString v v2;
        _ -> False
      }) && (case resRev of {
        SQuantifiedPredicate [(v, Just Star)] [] "C" [STVar v1] ->
          not (eqString v "m") && not (eqString v "m_1") && eqString v v1;
        _ -> False
      }));

    check "Surface.substSPredBasic is capture-avoiding on quantified predicates (R1 P2-1)"
      (let {
        p = SQuantifiedPredicate [("m", Just Star)] [] "C" [SCon "Pair" [STVar "x", STVar "m"]];
        res = Surface.substSPredBasic (M.singleton "x" (STVar "m")) p
      } in case res of {
        SQuantifiedPredicate [(v, Just Star)] [] "C" [SCon "Pair" [STVar "m", STVar v1]] ->
          not (eqString v "m") && eqString v v1;
        _ -> False
      });

    -- 4. Direct Evidence.hs unit tests: priority, diamond, selective backtrack, overlap (no fallback!), depth 64, budget 256, closure 256, InvalidEvidence, maxBound NameId
    do {
      let {
        mkDict name = DataDeclK name [("a", Star)] [ConstructorDecl ("Mk" ++ name) []];
        mkChainDict i = DataDeclK ("Chain" ++ showInt i) [("a", Star)] [ConstructorDecl ("MkChain" ++ showInt i) []];
        mkFailDict i = DataDeclK ("Fail" ++ showInt i) [("a", Star)] [ConstructorDecl ("MkFail" ++ showInt i) []];
        baseDecls =
          append
            [ mkDict "DC", mkDict "DD", mkDict "DE", mkDict "DBase", mkDict "DMid1", mkDict "DMid2", mkDict "DTop",
              DataDeclK "BoxF" [("a", Star)] [ConstructorDecl "MkBoxF" []],
              DataDeclK "PairF" [("a", Star), ("b", Star)] [ConstructorDecl "MkPairF" []] ]
            (append (map mkChainDict (range 0 260)) (map mkFailDict (range 0 19)));
        tv0 = XTyVar 0;
        tv1 = XTyVar 1;
        dCon name t = XCon name [t];
        selTy fromD toD = XForall tv0 XBot (XArrow (dCon fromD (XVar tv0)) (dCon toD (XVar tv0)));
        qRuleTy premD headD = XForall tv0 XBot (XArrow (dCon premD (XVar tv0)) (dCon headD (XVar tv0)));
        instD name = (InstanceEvidence, XName 900 ("inst_" ++ name), dCon name intT);
        isNoEntailment needle res = case res of {
          Left (Evidence.NoEntailment msg) -> eqString needle "" || containsText needle msg;
          _ -> False
        };
        isInvalidEv res = case res of {
          Left (Evidence.InvalidEvidence _) -> True;
          _ -> False
        }
      };
      ds <- recursiveRight "Evidence test DataEnv" (Data.validateDeclarations baseDecls);
      quantifiedLexicalChecks ds;
      quantifiedHeadCoverageChecks ds;
      -- An ordinary instance enters a quantified rule. Inside it a liberal
      -- instance must recover its context-only argument, then prove the row.
      let {
        contextOnly = (InstanceEvidence, XName 940 "deFromOutput",
          XForall tv1 XBot (XArrow (XCon "PairF" [intT, XVar tv1]) (dCon "DE" intT)));
        fixedOutput = (InstanceEvidence, XName 941 "fixedOutput", XCon "PairF" [intT, intT]);
        viaRule = (GivenEvidence, XName 942 "viaRule", qRuleTy "DE" "DD");
        ordinaryParent = (InstanceEvidence, XName 943 "parent", XArrow (dCon "DD" intT) (dCon "DC" intT));
        mixedRule rows = Evidence.resolveDictionaryDetailed ds M.empty
          (ordinaryParent : viaRule : contextOnly : rows) (dCon "DC" intT)
      };
      check "quantified fallback recovers a context-only type without assuming its proof"
        (case mixedRule [fixedOutput] of {
          Right (XApp (XVarTerm (XName 943 _))
            (XApp (XTypeApp (XVarTerm (XName 942 _)) _)
              (XApp (XTypeApp (XVarTerm (XName 940 _)) _) (XVarTerm (XName 941 _))))) ->
                isNoEntailment "" (mixedRule []);
          _ -> False
        });
      -- 4a: Priority Direct > Ground > Quantified > Instance
      let {
        cDirect = [ (GivenEvidence, XName 1 "directD", dCon "DD" intT)
                  , (GivenEvidence, XName 2 "givenTop", dCon "DTop" intT)
                  , (SuperclassEvidence, XName 3 "scTopD", selTy "DTop" "DD")
                  , (GivenEvidence, XName 4 "qCD", qRuleTy "DC" "DD")
                  , (GivenEvidence, XName 5 "givenC", dCon "DC" intT)
                  , instD "DD" ];
        cGround = drop 1 cDirect;
        cQuant  = drop 3 cDirect;
        cInst   = [ (GivenEvidence, XName 4 "qCD", qRuleTy "DC" "DD"), instD "DD" ]
      };
      check "Evidence priority: Direct beats Ground, Quantified, and Instance"
        (case Evidence.resolveDictionaryDetailed ds M.empty cDirect (dCon "DD" intT) of {
          Right (XVarTerm (XName 1 _)) -> True; _ -> False
        });
      check "Evidence priority: Ground beats Quantified and Instance"
        (case Evidence.resolveDictionaryDetailed ds M.empty cGround (dCon "DD" intT) of {
          Right (XApp (XTypeApp (XVarTerm (XName 3 _)) _) (XVarTerm (XName 2 _))) -> True; _ -> False
        });
      check "Evidence priority: Quantified beats Instance"
        (case Evidence.resolveDictionaryDetailed ds M.empty cQuant (dCon "DD" intT) of {
          Right (XApp (XTypeApp (XVarTerm (XName 4 _)) _) (XVarTerm (XName 5 _))) -> True; _ -> False
        });
      check "Evidence priority: Instance used when Quantified premise cleanly misses"
        (case Evidence.resolveDictionaryDetailed ds M.empty cInst (dCon "DD" intT) of {
          Right (XVarTerm (XName 900 _)) -> True; _ -> False
        });
      let {
        firstHit = append (take 2 cGround)
          ((SuperclassEvidence, XName 80 "branch", selTy "DTop" "Chain0") : map growing (range 0 39));
        growing i = (SuperclassEvidence, XName (81 + i) ("grow" ++ showInt i),
          XForall tv0 XBot (XArrow (dCon ("Chain" ++ showInt i) (XVar tv0))
            (dCon ("Chain" ++ showInt (i + 1)) (XCon "PairF" [XVar tv0, XVar tv0]))));
        wideRoots = append
          (map (\i -> (GivenEvidence, XName (1000 + i) ("root" ++ showInt i), dCon "DC" intT)) (range 1 2000))
          [instD "DD"]
      };
      check "ordinary FIFO stops before the forty doubling selectors on the second branch"
        (case Evidence.resolveDictionaryDetailed ds M.empty firstHit (dCon "DD" intT) of {
          Right (XApp (XTypeApp (XVarTerm (XName 3 _)) _) (XVarTerm (XName 2 _))) -> True; _ -> False
        });
      check "two thousand distinct ordinary roots with no projections reach the instance"
        (case Evidence.resolveDictionaryDetailed ds M.empty wideRoots (dCon "DD" intT) of {
          Right (XVarTerm (XName 900 _)) -> True; _ -> False
        });
      -- 4b: Diamond superclass under ONE quantified given has NO false self-ambiguity
      let {
        cDiamond = [ (GivenEvidence, XName 10 "qCTop", qRuleTy "DC" "DTop")
                   , (GivenEvidence, XName 11 "givenC", dCon "DC" intT)
                   , (SuperclassEvidence, XName 12 "scTopM1", selTy "DTop" "DMid1")
                   , (SuperclassEvidence, XName 13 "scTopM2", selTy "DTop" "DMid2")
                   , (SuperclassEvidence, XName 14 "scM1Base", selTy "DMid1" "DBase")
                   , (SuperclassEvidence, XName 15 "scM2Base", selTy "DMid2" "DBase") ]
      };
      check "Evidence diamond under single quantified given resolves uniquely without false ambiguity"
        (isRight (Evidence.resolveDictionaryDetailed ds M.empty cDiamond (dCon "DBase" intT)));
      -- 4c: Two distinct overlapping quantified givens rejected and NEVER fall back to top-level instance
      let {
        cOverlap = [ (GivenEvidence, XName 20 "qCD", qRuleTy "DC" "DD")
                   , (GivenEvidence, XName 21 "qED", qRuleTy "DE" "DD")
                   , (GivenEvidence, XName 22 "givenC", dCon "DC" intT)
                   , (GivenEvidence, XName 23 "givenE", dCon "DE" intT)
                   , instD "DD" ]
      };
      check "Evidence overlapping quantified givens rejected without instance fallback"
        (isNoEntailment "overlapping quantified constraints"
          (Evidence.resolveDictionaryDetailed ds M.empty cOverlap (dCon "DD" intT)));
      -- 4c-2: Two distinct givens with IDENTICAL quantified type (both orders) must be ambiguous (R1 P1-3 / 终审二席 P1-2)
      let {
        cOverlapSame1 = [ (GivenEvidence, XName 20 "qCD1", qRuleTy "DC" "DD")
                        , (GivenEvidence, XName 21 "qCD2", qRuleTy "DC" "DD")
                        , (GivenEvidence, XName 22 "givenC", dCon "DC" intT)
                        , instD "DD" ];
        cOverlapSame2 = [ (GivenEvidence, XName 21 "qCD2", qRuleTy "DC" "DD")
                        , (GivenEvidence, XName 20 "qCD1", qRuleTy "DC" "DD")
                        , (GivenEvidence, XName 22 "givenC", dCon "DC" intT)
                        , instD "DD" ];
        projQTy parentD = XForall tv0 XBot (XArrow (dCon parentD (XVar tv0)) (qRuleTy "DC" "DD"));
        cOverlapParents1 = [ (GivenEvidence, XName 24 "gTop", dCon "DTop" intT)
                           , (GivenEvidence, XName 25 "gMid1", dCon "DMid1" intT)
                           , (SuperclassEvidence, XName 26 "scTopQ", projQTy "DTop")
                           , (SuperclassEvidence, XName 27 "scMid1Q", projQTy "DMid1")
                           , (GivenEvidence, XName 28 "givenC", dCon "DC" intT)
                           , instD "DD" ];
        cOverlapParents2 = [ (GivenEvidence, XName 25 "gMid1", dCon "DMid1" intT)
                           , (GivenEvidence, XName 24 "gTop", dCon "DTop" intT)
                           , (SuperclassEvidence, XName 27 "scMid1Q", projQTy "DMid1")
                           , (SuperclassEvidence, XName 26 "scTopQ", projQTy "DTop")
                           , (GivenEvidence, XName 28 "givenC", dCon "DC" intT)
                           , instD "DD" ]
      };
      check "Evidence identical-type distinct quantified givens rejected in both orders without instance fallback (R1 P1-3)"
        (isNoEntailment "overlapping quantified constraints"
          (Evidence.resolveDictionaryDetailed ds M.empty cOverlapSame1 (dCon "DD" intT)) &&
         isNoEntailment "overlapping quantified constraints"
          (Evidence.resolveDictionaryDetailed ds M.empty cOverlapSame2 (dCon "DD" intT)));
      check "Evidence two independent parent dicts projecting identical quantified rule rejected in both orders (R1 P1-3)"
        (isNoEntailment "overlapping quantified constraints"
          (Evidence.resolveDictionaryDetailed ds M.empty cOverlapParents1 (dCon "DD" intT)) &&
         isNoEntailment "overlapping quantified constraints"
          (Evidence.resolveDictionaryDetailed ds M.empty cOverlapParents2 (dCon "DD" intT)));
      let {
        sameWanted = qRuleTy "DC" "DD";
        ambiguous rows = isNoEntailment "overlapping quantified constraints"
          (Evidence.resolveDictionaryDetailed ds M.empty rows sameWanted);
        sameRoot =
          [ (GivenEvidence, XName 201 "gTop", dCon "DTop" intT)
          , (SuperclassEvidence, XName 202 "scTopLeft", selTy "DTop" "DMid1")
          , (SuperclassEvidence, XName 203 "scTopRight", selTy "DTop" "DMid2")
          , (SuperclassEvidence, XName 204 "scLeftQ", projQTy "DMid1")
          , (SuperclassEvidence, XName 205 "scRightQ", projQTy "DMid2") ];
        directQ = (GivenEvidence, XName 206 "directQ", sameWanted);
        legacyProofs rows = Evidence.closeGiven ds M.empty rows [] (Evidence.givenSeeds rows);
        overlapProofs rows proofs =
          length (filter (\pair -> XT.alphaEq (snd pair) sameWanted) proofs) == 2 &&
          isNoEntailment "overlapping quantified constraints"
            (Evidence.searchDetailed ds M.empty rows proofs [] sameWanted);
        legacyOverlap rows = overlapProofs rows (legacyProofs rows);
        twoParents = (GivenEvidence, XName 207 "otherTop", dCon "DTop" intT) : sameRoot;
        wrapSeed (proof, ty, path) =
          let { alias = XName 208 "alias" }
          in (XLet alias proof (XVarTerm alias), ty, path);
        anonymousProofs rows = Evidence.closeGiven ds M.empty rows [] (map wrapSeed (Evidence.givenSeeds rows))
      };
      check "public closure retains both projected roots and merges only a same-root diamond"
        (legacyOverlap cOverlapParents1 && legacyOverlap cOverlapParents2 &&
         length (filter (\pair -> XT.alphaEq (snd pair) sameWanted) (legacyProofs sameRoot)) == 1);
      check "external XLet seeds keep distinct roots but each diamond projects only once"
        (length (filter (\pair -> XT.alphaEq (snd pair) sameWanted) (anonymousProofs sameRoot)) == 1 &&
         overlapProofs twoParents (anonymousProofs twoParents) &&
         overlapProofs (reverse twoParents) (anonymousProofs (reverse twoParents)));
      check "quantified wanted detects distinct direct and projected roots in both orders"
        (all ambiguous [cOverlapSame1, cOverlapSame2, cOverlapParents1, cOverlapParents2] &&
         isNoEntailment "overlapping quantified constraints"
           (Evidence.searchDetailed ds M.empty cOverlapSame1 [] [] sameWanted));
      check "ordinary wanted retains both roots through an intermediate superclass"
        (isNoEntailment "overlapping quantified constraints"
          (Evidence.resolveDictionaryDetailed ds M.empty (instD "DC" : twoParents) (dCon "DD" intT)));
      -- Equal seeds have physical volumes 4096 and 4097. Only the first
      -- fits after doubling. A disconnected quantified selector must not
      -- force an otherwise redundant projection of the second.
      let {
        pairT a = XCon "PairF" [a, a];
        growT n = if n == 0 then intT else pairT (growT (n - 1));
        rowT = growT 10;
        compactRoot = (GivenEvidence, XName 945 "compact", dCon "DE" (pairT rowT));
        appliedRoot = (GivenEvidence, XName 946 "applied", dCon "DE" (XApply (XCon "PairF" [rowT]) rowT));
        doubleT = (SuperclassEvidence, XName 947 "double",
          XForall tv0 XBot (XArrow (dCon "DE" (XVar tv0)) (dCon "DD" (pairT (XVar tv0)))));
        disconnected = (SuperclassEvidence, XName 948 "elsewhere", projQTy "DTop")
      };
      check "unrelated quantified selector preserves ordinary alpha-equivalent seed sharing"
        (isRight (Evidence.resolveDictionaryDetailed ds M.empty
          [compactRoot, appliedRoot, doubleT, disconnected, instD "DBase"] (dCon "DBase" intT)));
      check "quantified wanted deduplicates a diamond and gives direct evidence priority"
        (isRight (Evidence.resolveDictionaryDetailed ds M.empty sameRoot sameWanted) &&
         case Evidence.resolveDictionaryDetailed ds M.empty (directQ : cOverlapParents1) sameWanted of {
           Right (XVarTerm (XName 206 _)) -> True; _ -> False
         });
      -- 4d: Selective backtracking picks unique succeeding quantified rule
      let {
        cBacktrack = [ (GivenEvidence, XName 20 "qCD", qRuleTy "DC" "DD")
                     , (GivenEvidence, XName 21 "qED", qRuleTy "DE" "DD")
                     , (GivenEvidence, XName 23 "givenE", dCon "DE" intT)
                     , instD "DD" ]
      };
      check "Evidence selective backtracking resolves unique succeeding quantified rule"
        (case Evidence.resolveDictionaryDetailed ds M.empty cBacktrack (dCon "DD" intT) of {
          Right (XApp (XTypeApp (XVarTerm (XName 21 _)) _) (XVarTerm (XName 23 _))) -> True; _ -> False
        });
      -- 4e: Expanding quantified rule hits depth cap 64 and NEVER falls back to top-level instance
      let {
        cDepth = [ (GivenEvidence, XName 30 "qExpand", XForall tv0 XBot (XArrow (dCon "DC" (XCon "BoxF" [XVar tv0])) (dCon "DC" (XVar tv0))))
                 , instD "DC" ]
      };
      check "Evidence expanding quantified rule hits depth cap 64 without stack overflow or instance fallback"
        (isNoEntailment "dictionary resolution depth limit exceeded"
          (Evidence.resolveDictionaryDetailed ds M.empty cDepth (dCon "DC" intT)));
      -- 4e-2: Binary doubling quantified rule PairF a a hits type-size limit with or without fallback instance (R1 P0-1)
      let {
        pairExpandRule = (GivenEvidence, XName 31 "qPairExpand", XForall tv0 XBot (XArrow (dCon "DC" (XCon "PairF" [XVar tv0, XVar tv0])) (dCon "DC" (XVar tv0))));
        cPairNoFallback = [pairExpandRule];
        cPairWithFallback = [pairExpandRule, instD "DC"]
      };
      check "Evidence binary doubling quantified rule hits type-size limit cleanly without instance fallback (R1 P0-1)"
        (isInvalidEv (Evidence.resolveDictionaryDetailed ds M.empty cPairNoFallback (dCon "DC" intT)) &&
         isInvalidEv (Evidence.resolveDictionaryDetailed ds M.empty cPairWithFallback (dCon "DC" intT)));
      -- 4e-3: Ordinary non-quantified shrinking BoxF^64 succeeds (with and without unrelated quantified rule, R1 P1-1)
      let {
        mkBoxT n = if n == 0 then intT else XCon "BoxF" [mkBoxT (n - 1)];
        cOrdDeep = [ (InstanceEvidence, XName 32 "instCInt", dCon "DC" intT)
                   , (InstanceEvidence, XName 33 "instCBox", XForall tv0 XBot (XArrow (dCon "DC" (XVar tv0)) (dCon "DC" (XCon "BoxF" [XVar tv0])))) ];
        cOrdDeepWithUnrelQ = (GivenEvidence, XName 34 "qUnrel", qRuleTy "DE" "DD") : cOrdDeep
      };
      check "Evidence ordinary BoxF^64 instance proof succeeds without quantified depth cap (R1 P1-1)"
        (isRight (Evidence.resolveDictionaryDetailed ds M.empty cOrdDeep (dCon "DC" (mkBoxT 64))) &&
         isRight (Evidence.resolveDictionaryDetailed ds M.empty cOrdDeepWithUnrelQ (dCon "DC" (mkBoxT 64))));
      let {
        bigOrdinary = dCon "DC" (mkBoxT 511);
        ordinaryInstance = (InstanceEvidence, XName 35 "big", bigOrdinary);
        unrelated = (GivenEvidence, XName 36 "qUnrelated", qRuleTy "DE" "DD");
        ordinaryGiven = (GivenEvidence, XName 37 "bigGiven", dCon "DE" (mkBoxT 511));
        related = (GivenEvidence, XName 38 "qRelated", qRuleTy "DE" "DC")
      };
      check "disjoint quantified heads and large ordinary seeds do not truncate ordinary proofs"
        (isRight (Evidence.resolveDictionaryDetailed ds M.empty [unrelated, ordinaryInstance] bigOrdinary) &&
         isRight (Evidence.resolveDictionaryDetailed ds M.empty [ordinaryGiven, unrelated, instD "DC"] (dCon "DC" intT)) &&
         isInvalidEv (Evidence.resolveDictionaryDetailed ds M.empty [related, ordinaryInstance] bigOrdinary));
      -- 4f: Shared search budget 256 exhausted across failed backtracks (depth <= 9, closure = 17 << 256) and NEVER falls back to top-level instance
      let {
        mkBin1 k =
          (GivenEvidence, XName (100 + k * 2) ("qBin1_" ++ showInt k),
            XForall tv0 XBot (XArrow (dCon ("Fail" ++ showInt (k + 1)) (XVar tv0)) (dCon ("Fail" ++ showInt k) (XVar tv0))));
        mkBin2 k =
          (GivenEvidence, XName (101 + k * 2) ("qBin2_" ++ showInt k),
            XForall tv0 XBot (XArrow (dCon ("Fail" ++ showInt (k + 1)) (XVar tv0)) (XArrow (dCon ("Fail" ++ showInt (k + 1)) (XVar tv0)) (dCon ("Fail" ++ showInt k) (XVar tv0)))));
        cBudget =
          (GivenEvidence, XName 99 "qRoot", XForall tv0 XBot (XArrow (dCon "Fail0" (XVar tv0)) (dCon "DD" (XVar tv0))))
            : append (concatMap (\k -> [mkBin1 k, mkBin2 k]) (range 0 7)) [instD "DD"]
      };
      check "Evidence shared search budget 256 exhaustion across failed backtracks never falls back to instance"
        (isNoEntailment "dictionary resolution search budget exceeded"
          (Evidence.resolveDictionaryDetailed ds M.empty cBudget (dCon "DD" intT)));
      let {
        miss i = (GivenEvidence, XName (100 + i) ("miss" ++ showInt i), qRuleTy ("Chain" ++ showInt i) "DD");
        exactBudget n = Evidence.resolveDictionaryDetailed ds M.empty
          (append (map miss (range 1 n)) [instD "DD"]) (dCon "DD" intT);
        twoChildren = (InstanceEvidence, XName 944 "both",
          XArrow (dCon "DD" intT) (XArrow (dCon "DD" intT) (dCon "DC" intT)));
        siblingBudget n = Evidence.resolveDictionaryDetailed ds M.empty
          (twoChildren : append (map miss (range 1 n)) [instD "DD"]) (dCon "DC" intT);
        finalHit = Evidence.resolveDictionaryDetailed ds M.empty
          (append (map miss (range 1 128)) [instD "Chain128"]) (dCon "DD" intT)
      };
      check "ordinary instance premises share the quantified search budget"
        (isRight (siblingBudget 63) &&
         isNoEntailment "dictionary resolution search budget exceeded" (siblingBudget 64));
      check "127 two-step misses leave budget for the fallback instance"
        (case exactBudget 127 of { Right (XVarTerm (XName 900 _)) -> True; _ -> False });
      check "a completed last proof remains valid when the final premise consumed the budget"
        (case finalHit of {
          Right (XApp (XTypeApp (XVarTerm (XName 228 _)) _) (XVarTerm (XName 900 _))) -> True;
          _ -> False
        });
      check "128 and 129 two-step misses cannot start a fallback instance at zero"
        (all (\n -> isNoEntailment "dictionary resolution search budget exceeded" (exactBudget n)) [128, 129]);
      -- 4g: Quantified rule closure cap 256 truncation fails closed without falling back to instance; ordinary 260-deep ground chain still succeeds (R1 P1-1)
      let {
        chainSels = map (\i -> (SuperclassEvidence, XName (601 + i) ("scC" ++ showInt i), selTy ("Chain" ++ showInt i) ("Chain" ++ showInt (i + 1)))) (range 0 259);
        cQuantClosure =
          (GivenEvidence, XName 600 "qChain0", qRuleTy "DC" "Chain0")
            : append chainSels [instD "DD"];
        cOrdClosure =
          (GivenEvidence, XName 600 "givenChain0", dCon "Chain0" intT)
            : append chainSels [instD "DD"]
      };
      let {
        directChain n = Evidence.resolveDictionaryDetailed ds M.empty (take n chainSels)
          (qRuleTy "Chain0" ("Chain" ++ showInt n))
      };
      check "direct quantified closure has exactly 256 entries including the seed"
        (isRight (directChain 255) && isNoEntailment "dictionary closure limit exceeded" (directChain 256));
      check "Evidence quantified closure cap 256 truncation fails closed without falling back to instance"
        (isNoEntailment "dictionary closure limit exceeded"
          (Evidence.resolveDictionaryDetailed ds M.empty cQuantClosure (dCon "DD" intT)));
      check "Evidence ordinary 260-deep ground superclass chain succeeds uncapped (R1 P1-1)"
        (isRight (Evidence.resolveDictionaryDetailed ds M.empty cOrdClosure (dCon "Chain260" intT)));
      let {
        hugeArg = foldlStrict (\t _ -> XCon "PairF" [t, t]) (XVar tv0) (range 1 10);
        hugeWanted = XForall tv0 XBot (dCon "DC" hugeArg);
        hugeGiven = (GivenEvidence, XName 861 "huge", hugeWanted);
        largeArg = foldlStrict (\t _ -> XCon "BoxF" [t]) (XVar tv0) (range 1 260);
        doubled t = XCon "PairF" [t, t];
        proj = (SuperclassEvidence, XName 862 "double",
          XForall tv1 XBot (XArrow (dCon "DC" (XVar tv1)) (dCon "DE" (doubled (XVar tv1)))));
        instanceStep = (InstanceEvidence, XName 863 "step",
          XForall tv1 XBot (XArrow (dCon "DE" (doubled (XVar tv1))) (dCon "DD" (XVar tv1))));
        fallback = (InstanceEvidence, XName 864 "universal", XForall tv1 XBot (dCon "DD" (XVar tv1)));
        largeIntro = XForall tv0 XBot (XArrow (dCon "DC" largeArg) (dCon "DD" (XVar tv0)));
        largeInstGoal = XForall tv0 XBot (dCon "DD" largeArg);
        limitFailure res = case res of {
          Left (Evidence.InvalidEvidence msg) -> containsText "type-size limit" msg; _ -> False
        }
      };
      let {
        lateOverflow =
          [ (GivenEvidence, XName 870 "late", dCon "DC" (mkBoxT 260))
          , proj ];
        beforeOverflow rows = ambiguous (append rows lateOverflow)
      };
      check "second projected root reports overlap before a later oversized projection"
        (all beforeOverflow [cOverlapParents1, cOverlapParents2]);
      check "oversized quantified root fails before alpha equality with an identical given"
        (limitFailure (Evidence.resolveDictionaryDetailed ds M.empty [hugeGiven] hugeWanted) &&
         limitFailure (Evidence.searchDetailed ds M.empty [hugeGiven] [] [hugeWanted] hugeWanted));
      check "quantified introduction bounds superclass expansion and specialized instance premises"
        (isNoEntailment "dictionary closure limit exceeded"
           (Evidence.resolveDictionaryDetailed ds M.empty chainSels (qRuleTy "Chain0" "Chain260")) &&
         limitFailure (Evidence.resolveDictionaryDetailed ds M.empty [proj, fallback] largeIntro) &&
         limitFailure (Evidence.resolveDictionaryDetailed ds M.empty [instanceStep] largeInstGoal));
      let {
        qCD = (GivenEvidence, XName 4 "qCD", sameWanted);
        resolverResults gamma rows wanted =
          [ Evidence.resolveDictionaryDetailed ds gamma (qCD : rows) wanted
          , Evidence.indexedResolver ds gamma (qCD : rows) wanted
          , Evidence.scopedResolver ds (qCD : rows) gamma [] wanted
          , Evidence.scopedResolver ds [qCD] gamma rows wanted
          ];
        expectedProof result = case result of {
          Right (XApp (XTypeApp (XVarTerm (XName 4 _)) (XThen (XInner (XBottom (XCon "Int" []))) XElim)) (XVarTerm (XName 900 _))) -> True;
          _ -> False
        };
        checkOrders gamma depth =
          let { rows = [(InstanceEvidence, XName 35 "otherBox", dCon "DC" (mkBoxT depth)), instD "DC"] }
          in all (\order -> all expectedProof (resolverResults gamma order (dCon "DD" intT))) [rows, reverse rows];
        checkRelated gamma =
          let { rows = [ordinaryInstance, (InstanceEvidence, XName 39 "allC", XForall tv0 XBot (dCon "DC" (XVar tv0)))] }
          in all (\order ->
            all limitFailure (resolverResults gamma order (dCon "DD" (mkBoxT 1))) &&
            all limitFailure (resolverResults gamma order (XForall tv1 XBot (dCon "DC" (XVar tv1)))))
              [rows, reverse rows];
        gammas = [M.empty, M.singleton (XTyVar 999) XBot]
      };
      check "disjoint 512/513-node instances agree across direct, indexed and scoped global/local lookup"
        (all (\gamma -> checkOrders gamma 510 && checkOrders gamma 511) gammas);
      check "same rigid head or a variable argument keeps an oversized instance fatal across all lookups"
        (all checkRelated gammas);
      let {
        boxD v = dCon "DD" (XCon "BoxF" [XVar v]);
        customGoal = XForall tv1 XBot (XArrow (dCon "DC" (XVar tv1)) (boxD tv1));
        pair = (XName 11 "customD", XForall tv0 XBot (boxD tv0));
        prior = (XName 10 "prior", dCon "DE" intT);
        headOnly ty = case ty of { XCon "DD" _ -> [pair]; _ -> [] };
        checked = Check.checkerIn ds (XEnv M.empty (M.fromList X.compareName [prior, pair]))
      };
      check "proveDictionary reserves the instance returned only for the stripped goal head"
        (case Evidence.proveDictionary ds M.empty [prior] [] headOnly checked customGoal of {
          Right (XTypeAbs _ _ (XAbs (XName 12 _) _ (XTypeApp (XVarTerm (XName 11 _)) _))) -> True;
          _ -> False
        });
      -- 4h: InvalidEvidence (ill-formed candidate type causing checker failure) NEVER falls back to top-level instance
      let {
        cBadCheck =
          [ (GivenEvidence, XName 700 "qCD", qRuleTy "DC" "DD")
          , (GivenEvidence, XName 701 "givenC", dCon "DC" intT)
          , (GivenEvidence, XName 702 "badEnv", XVar (XTyVar 999))
          , instD "DD" ]
      };
      check "Evidence InvalidEvidence fails closed without falling back to instance"
        (isInvalidEv (Evidence.resolveDictionaryDetailed ds M.empty cBadCheck (dCon "DD" intT)));
      -- 4i: introQuantifiedGoal handles XName maxBound safely (0-premise succeeds, 1-premise fails cleanly without Int64 overflow)
      let {
        maxName = XName 9223372036854775807 "instMax";
        cMax0 = [(InstanceEvidence, maxName, XForall tv0 XBot (dCon "DC" (XVar tv0)))];
        cMax1 = [(InstanceEvidence, maxName, XForall tv0 XBot (XArrow (dCon "DC" (XVar tv0)) (dCon "DD" (XVar tv0))))]
      };
      check "Evidence introQuantifiedGoal 0-premise succeeds at XName maxBound"
        (isRight (Evidence.resolveDictionaryDetailed ds M.empty cMax0 (XForall tv1 XBot (dCon "DC" (XVar tv1)))));
      check "Evidence introQuantifiedGoal 1-premise at XName maxBound rejects cleanly without Int64 wrap"
        (isInvalidEv (Evidence.resolveDictionaryDetailed ds M.empty cMax1 (XForall tv1 XBot (XArrow (dCon "DC" (XVar tv1)) (dCon "DD" (XVar tv1))))));
      -- 4j: Shadowed XForall binder in quantified goal is opened cleanly without outer-binder capture
      let {
        cShadow = [(InstanceEvidence, XName 710 "instDAll", XForall tv0 XBot (dCon "DD" (XVar tv0)))];
        shadowGoal = XForall tv0 (XBotKind unaryKind) (XForall tv0 XBot (dCon "DD" (XVar tv0)))
      };
      check "Evidence introQuantifiedGoal handles shadowed XForall binders soundly"
        (isRight (Evidence.resolveDictionaryDetailed ds M.empty cShadow shadowGoal));
      -- 4k: Mutually cyclic quantified rules still allow acyclic proof via instance for premise
      let {
        cMutual =
          [ (GivenEvidence, XName 720 "qED", qRuleTy "DE" "DD")
          , (GivenEvidence, XName 721 "qDE", qRuleTy "DD" "DE")
          , (InstanceEvidence, XName 722 "instE", dCon "DE" intT) ]
      };
      check "Evidence mutually cyclic quantified rules do not poison valid acyclic premise instance"
        (isRight (Evidence.resolveDictionaryDetailed ds M.empty cMutual (dCon "DD" intT)));
      -- 4l: Pure cyclic top-level instance still reports cyclic dictionary resolution
      let {
        cPureCycle = [(InstanceEvidence, XName 730 "instLoop", qRuleTy "DD" "DD")]
      };
      check "Evidence pure cyclic instance still reports cyclic dictionary resolution"
        (isNoEntailment "cyclic dictionary resolution"
          (Evidence.resolveDictionaryDetailed ds M.empty cPureCycle (dCon "DD" intT)));
      -- 4m: Legacy searchDetailed retains matching polymorphic premise-free givens (R1 P2-2)
      let {
        cPolyGiven = [(GivenEvidence, XName 740 "gAllD", XForall tv0 XBot (dCon "DD" (XVar tv0)))]
      };
      check "Evidence.searchDetailed matches polymorphic premise-free given (R1 P2-2)"
        (isRight (Evidence.searchDetailed ds M.empty cPolyGiven [] [] (dCon "DD" intT)));
      -- 4n: EvidenceBoundary.validateRole rejects non-dictionary XForall for $MLF.Quantified (R1 P2-3 / 终审二席 P2-1)
      let {
        bReg = M.fromList compareString [("C", "DC"), ("D", "DD")];
        qSlotRole = Boundary.GeneratedOrdinary "$MLF.Quantified" "$MLF.Quantified"
      };
      check "EvidenceBoundary.validateRole rejects arbitrary forall a. a -> a and accepts registered quantified dict (R1 P2-3)"
        (isLeft (Boundary.validateRole bReg qSlotRole (XForall tv0 XBot (XArrow (XVar tv0) (XVar tv0)))) &&
         isRight (Boundary.validateRole bReg qSlotRole (qRuleTy "DC" "DD")));
      let {
        selected = XName 11 "p";
        projection = XProjection [(selected, tv0, Nothing)] selected
      };
      check "projection freshening keeps the selected parameter and detects exhausted identities"
        (Evidence.termHasBinder projection &&
         isLeft (Evidence.freshenEvidenceTerm Evidence.maxNameIdentity projection) &&
         case Evidence.freshenEvidenceTerm 11 projection of {
           Right (term@(XProjection [(XName 12 _, _, Nothing)] (XName 12 _)), 12) ->
             let { wrapped = XAbs selected intT term }
             in isRight (Check.checkClosed wrapped) && isRight (Independent.checkClosed wrapped);
           _ -> False
         });
      -- 4o: Evidence.freshenEvidenceMap avoids colliding with outer ordinary XAbs binder (R1 P1-2 deterministic check)
      let {
        cColl = [(GivenEvidence, XName 10 "d", dCon "DE" intT)];
        qSelfGoal = XForall tv0 XBot (XArrow (dCon "DD" (XVar tv0)) (dCon "DD" (XVar tv0)))
      };
      collProof <- recursiveRight "Evidence resolve self-entailed quantified goal"
        (mapLeft (\_ -> "failed") (Evidence.resolveDictionaryDetailed ds M.empty cColl qSelfGoal));
      freshMap <- recursiveRight "Evidence.freshenEvidenceMap shifts past outer XAbs 11"
        (Evidence.freshenEvidenceMap 11 (IM.singleton 0 collProof));
      check "Freshened quantified evidence checks cleanly inside outer XAbs (XName 11) while unfreshened collides (R1 P1-2)"
        (isLeft (Check.checkClosed (XWithData baseDecls (XAbs (XName 11 "x") intT collProof))) &&
         case IM.lookup 0 freshMap of {
          Just freshProof ->
            let { wrapped = XWithData baseDecls (XAbs (XName 11 "x") intT freshProof) }
            in isRight (Check.checkClosed wrapped) && isRight (Independent.checkClosed wrapped);
          Nothing -> False
        })
    };

    -- 5. DC v2 Tag 174, ArtifactStructure Tag 174, ArtifactStorage admission, CrateQuery, Separate vs V2Predicate
    do {
      let {
        atomicPred = SPredicate "Eq" [STVar "a"];
        qPred1 = SQuantifiedPredicate [("m", Just unaryKind)] [SPredicate "Monad" [STVar "m"]] "Monad" [STypeApp (STVar "t") (STVar "m")];
        qPredMulti = SQuantifiedPredicate [("m", Just unaryKind), ("a", Just Star)] [SPredicate "Monad" [STVar "m"], SPredicate "Eq" [STVar "a"]] "Show" [STypeApp (STypeApp (STVar "t") (STVar "m")) (STVar "a")];
        qPredZeroPrem = SQuantifiedPredicate [("m", Just unaryKind)] [] "Functor" [STypeApp (STVar "t") (STVar "m")];
        qPredUnresolved = SQuantifiedPredicate [("m", Nothing)] [SPredicate "Monad" [STVar "m"]] "Monad" [STypeApp (STVar "t") (STVar "m")];
        qPredEmptyVars = SQuantifiedPredicate [] [SPredicate "Eq" [STVar "a"]] "Show" [STVar "a"];
        mkDecls supers =
          ArtifactDecls.Declarations
            []
            [SClassDecl "TestC" [("t", transKind)] supers [("m", SCon "Int" [])]]
            []
            []
            Modules.emptyFrontendMetadata;
        sameDecls (ArtifactDecls.Declarations [] cs1 [] [] meta1) (ArtifactDecls.Declarations [] cs2 [] [] meta2) =
          eqList SourceEquality.eqSClassDecl cs1 cs2 && Artifact.eqFrontendMetadata meta1 meta2;
        sameDecls _ _ = False;
        checkDcRoundTrip label supers = checkDcPayload label (mkDecls supers);
        checkDcPayload label payload = do {
          budget <- recursiveRight (label ++ " budget") (ArtifactTypes.start BinaryCodec.defaultLimits 1048576);
          mBud <- ArtifactDecls.measure budget payload;
          eRes <- ArtifactDecls.encode budget payload;
          (bytes, eBud) <- recursiveRight (label ++ " encode") eRes;
          dRes <- ArtifactDecls.decode budget bytes;
          (decoded, dBud) <- recursiveRight (label ++ " decode") dRes;
          check (label ++ " payload and exact budget match")
            (sameDecls payload decoded && ArtifactTypes.sameBudget mBud eBud && ArtifactTypes.sameBudget eBud dBud)
        };
        putWords ws out = case ws of {
          [] -> ioReturn out;
          w : more -> do { next <- ArtifactTypes.putWord w out; putWords more next }
        };
        putSyms ss out = case ss of {
          [] -> ioReturn out;
          s : more -> do { next <- ArtifactTypes.putSymbol s out; putSyms more next }
        }
      };
      checkDcRoundTrip "DC v2 Tag 170 atomic golden unchanged" [atomicPred];
      -- Independent DC v2 bytes for TestC with Eq a and method m :: Int.
      do {
        bGold <- recursiveRight "DC v2 golden budget" (ArtifactTypes.start BinaryCodec.defaultLimits 1048576);
        encGold <- ArtifactDecls.encode bGold (mkDecls [atomicPred]);
        (actualGold, _) <- recursiveRight "DC v2 encode golden" encGold;
        rawGold <- ArtifactTypes.writeLinear bGold (\o -> do {
          o1 <- putWords [68, 67, 2, 0, 1] o;
          o2 <- ArtifactTypes.putSymbol "TestC" o1;
          o3 <- putWords [1] o2;
          o4 <- ArtifactTypes.putSymbol "t" o3;
          o5 <- putWords [10, 10, 11, 10, 10, 11, 11, 0, 1, 100] o4;
          o6 <- ArtifactTypes.putSymbol "a" o5;
          o7 <- putWords [170, 1] o6;
          o8 <- ArtifactTypes.putSymbol "Eq" o7;
          o9 <- putWords [0, 1] o8;
          o10 <- ArtifactTypes.putSymbol "m" o9;
          o11 <- putWords [104, 0] o10;
          o12 <- ArtifactTypes.putSymbol "Int" o11;
          -- End the method type, then two declaration lists and seven metadata lists.
          putWords [0, 0, 0, 0, 0, 0, 0, 0, 0, 0] o12
        });
        (expectedGold, _) <- recursiveRight "DC v2 build expected golden" rawGold;
        goldSame <- byteArrayEqual actualGold expectedGold;
        check "DC v2 Tag 170 matches the independent eleven-list wire" goldSame
      };
      checkDcRoundTrip "DC v2 Tag 174 single-var quantified" [qPred1];
      checkDcRoundTrip "DC v2 Tag 174 multi-var multi-premise quantified" [qPredMulti];
      checkDcRoundTrip "DC v2 Tag 174 zero-premise quantified" [qPredZeroPrem];
      checkDcRoundTrip "DC v2 mixed Tag 170 + Tag 174 superclasses" [atomicPred, qPred1, qPredZeroPrem];
      checkDcPayload "DC v2 retains both a quantified superclass and a nonempty dependency table"
        (ArtifactDecls.Declarations []
          [ SClassDecl "QGet" [("x", Star), ("y", Star)] [] []
          , SClassDecl "QCap" [("t", Star)]
              [SQuantifiedPredicate [("a", Just Star)] [] "QGet" [SCon "QBox" [STVar "t", STVar "a"], STVar "a"]] []
          ] [] [] (Modules.FrontendMetadata [] [] [] [] [] [] [("QGet", [([0], [1])])]));
      budget0 <- recursiveRight "DC v2 negative budget" (ArtifactTypes.start BinaryCodec.defaultLimits 1048576);
      badNothingEnc <- ArtifactDecls.encode budget0 (mkDecls [qPredUnresolved]);
      check "DC v2 encode rejects Nothing kind" (isLeft badNothingEnc);
      badEmptyEnc <- ArtifactDecls.encode budget0 (mkDecls [qPredEmptyVars]);
      check "DC v2 encode rejects empty quantified vars" (isLeft badEmptyEnc);
      -- Hand-crafted malformed DC v2 Tag 174 streams
      let {
        checkBadDcWire label needle writeTerm = do {
          rawRes <- ArtifactTypes.writeLinear budget0 (\out -> do {
            o1 <- putWords [68, 67, 2, 0, 1] out; -- magic DC v2, 0 data, 1 class
            o2 <- ArtifactTypes.putSymbol "Bad" o1;
            o3 <- putWords [1] o2;
            o4 <- ArtifactTypes.putSymbol "t" o3;
            o5 <- putWords [10, 0, 1] o4; -- Star, end term, 1 superclass predicate
            o6 <- writeTerm o5;
            putWords [0, 0, 0, 0, 0, 0, 0, 0, 0, 0] o6
          });
          (rawBytes, _) <- recursiveRight (label ++ " raw build") rawRes;
          dec <- ArtifactDecls.decode budget0 rawBytes;
          check label (case dec of { Left msg -> containsText needle msg; Right _ -> False })
        }
      };
      checkBadDcWire "DC v2 Tag 174 rejects varCount = 0" "declaration quantified variables"
        (\o -> do { o1 <- putWords [174, 0, 0, 0] o; o2 <- ArtifactTypes.putSymbol "Monad" o1; ArtifactTypes.putWord 0 o2 });
      checkBadDcWire "DC v2 Tag 174 rejects arity underflow" "declaration arity"
        (\o -> do { o1 <- putWords [174, 1, 0, 1] o; o2 <- putSyms ["Monad", "m"] o1; ArtifactTypes.putWord 0 o2 });
      checkBadDcWire "DC v2 Tag 174 rejects swapped operand types (S instead of K)" "declaration kind"
        (\o -> do { o1 <- ArtifactTypes.putWord 100 o; o2 <- ArtifactTypes.putSymbol "m" o1; o3 <- ArtifactTypes.putWord 100 o2; o4 <- ArtifactTypes.putSymbol "m" o3; o5 <- putWords [174, 1, 0, 1] o4; o6 <- putSyms ["Monad", "m"] o5; ArtifactTypes.putWord 0 o6 });
      checkBadDcWire "DC v2 Tag 174 rejects multi-root stack" "declaration root"
        (\o -> do { o1 <- putWords [10, 10, 100] o; o2 <- ArtifactTypes.putSymbol "m" o1; o3 <- putWords [174, 1, 0, 1] o2; o4 <- putSyms ["Monad", "m"] o3; ArtifactTypes.putWord 0 o4 });
      -- Depth limit exceeded on Tag 174
      tinyDepthBud <- recursiveRight "tiny depth budget" (ArtifactTypes.start (BinaryCodec.Limits 65536 1024 1024 65536 4096 8192 2 65536) 65536);
      depthEnc <- ArtifactDecls.encode budget0 (mkDecls [qPred1]);
      (depthBytes, _) <- recursiveRight "encode for depth test" depthEnc;
      depthDec <- ArtifactDecls.decode tinyDepthBud depthBytes;
      check "DC v2 Tag 174 rejects exceeded depth limit"
        (case depthDec of { Left msg -> containsText "declaration depth" msg; Right _ -> False });

      -- ArtifactStructure Tag 174 & Tag 170 round-trip + malformed rejections
      check "ArtifactStructure encodes SPredicate with Tag 170 and SQuantifiedPredicate with Tag 174"
        (case (Structure.toSPredicate atomicPred, Structure.toSPredicate qPred1) of {
          (Wire.VNode 170 _, Wire.VNode 174 _) -> True; _ -> False
        });
      check "ArtifactStructure fromSPredicate round-trips atomic and quantified predicates"
        (case (Structure.fromSPredicate (Structure.toSPredicate atomicPred), Structure.fromSPredicate (Structure.toSPredicate qPredMulti)) of {
          (Right p1, Right p2) -> SourceEquality.eqSPredicate p1 atomicPred && SourceEquality.eqSPredicate p2 qPredMulti;
          _ -> False
        });
      structWireRes <- Wire.encode Wire.defaultLimits 3 [Structure.toSPredicate qPredMulti];
      structWireBytes <- recursiveRight "ArtifactStructure wire encode Tag 174" structWireRes;
      structGraphRes <- Wire.decodeGraph Wire.defaultLimits 3 structWireBytes;
      structGraph <- recursiveRight "ArtifactStructure wire decode Tag 174" structGraphRes;
      check "ArtifactStructure fromGraphSPredicate round-trips Tag 174"
        (case Wire.graphRoots structGraph of {
          [r] -> case Structure.fromGraphSPredicate structGraph r of {
            Right p -> SourceEquality.eqSPredicate p qPredMulti;
            Left _ -> False
          };
          _ -> False
        });
      check "ArtifactStructure rejects unknown tag 175 and bad arity for Tag 174"
        (isLeft (Structure.fromSPredicate (Wire.VNode 175 [])) &&
         isLeft (Structure.fromSPredicate (Wire.VNode 174 [])));

      -- ArtifactStorage admission boundaries
      check "ArtifactStorage admits solved quantified predicates in class superclasses"
        (isRight (Storage.admit [Storage.AdmitClasses [SClassDecl "MT" [("t", transKind)] [qPred1] [("m", SForall Flexible "a" SBottom (STVar "a"))]]]));
      check "ArtifactStorage rejects quantified predicates in AdmitPredicates, AdmitInstances, AdmitMethods, and AdmitSurface"
        (isLeft (Storage.admit [Storage.AdmitPredicates [qPred1]]) &&
         isLeft (Storage.admit [Storage.AdmitInstances [("inst", SInstanceDecl [] [qPred1] "MT" [SCon "Maybe" []] [])]]) &&
         isLeft (Storage.admit [Storage.AdmitMethods [("m", SForall Flexible "a" SBottom (SQualified [qPred1] (STVar "a")))]]) &&
         isLeft (Storage.admit [Storage.AdmitSurface (SArrow (SQualified [qPred1] (SCon "Int" [])) (SCon "Int" []))]) &&
         isLeft (Storage.admit [Storage.AdmitSurface (SCon "Box" [SQualified [qPred1] (SCon "Int" [])])]));
      check "ArtifactStorage AdmitSuperclassPredicates rejects empty vars, Nothing kind, duplicate/invalid binder, nested quantified, HasCallStack, MLFHasCallStack, and noncanonical arrow"
        (isLeft (Storage.admit [Storage.AdmitSuperclassPredicates [qPredEmptyVars]]) &&
         isLeft (Storage.admit [Storage.AdmitSuperclassPredicates [qPredUnresolved]]) &&
         isLeft (Storage.admit [Storage.AdmitSuperclassPredicates [SQuantifiedPredicate [("m", Just Star), ("m", Just Star)] [] "Eq" [STVar "m"]]]) &&
         isLeft (Storage.admit [Storage.AdmitSuperclassPredicates [SQuantifiedPredicate [("Bad", Just Star)] [] "Eq" [STVar "Bad"]]]) &&
         isLeft (Storage.admit [Storage.AdmitSuperclassPredicates [SQuantifiedPredicate [("m", Just unaryKind)] [qPred1] "Monad" [STVar "m"]]]) &&
         isLeft (Storage.admit [Storage.AdmitSuperclassPredicates [SQuantifiedPredicate [("m", Just Star)] [SPredicate "HasCallStack" []] "Eq" [STVar "m"]]]) &&
         isLeft (Storage.admit [Storage.AdmitSuperclassPredicates [SQuantifiedPredicate [("m", Just Star)] [] "MLFHasCallStack" [STVar "m"]]]) &&
         isLeft (Storage.admit [Storage.AdmitSuperclassPredicates [SQuantifiedPredicate [("a", Just Star)] [] "Eq" [SCon "->" [STVar "a", STVar "a"]]]]) &&
         isLeft (Storage.admit [Storage.AdmitSuperclassPredicates [SQuantifiedPredicate [("a", Just Star)] [] "Eq" [SCon "Box" [SForall Flexible "b" SBottom (SArrow (STVar "b") (STVar "b"))]]]]));
      check "ArtifactStorage.admitSynonymSurface rejects SQuantifiedPredicate (resolved, Nothing, nested) while keeping atomic SPredicate (终审二席 P1-4 勘正)"
        (isLeft (Storage.admitSynonymSurface (SQualified [qPred1] (SCon "Int" []))) &&
         isLeft (Storage.admitSynonymSurface (SQualified [qPredUnresolved] (SCon "Int" []))) &&
         isLeft (Storage.admitSynonymSurface (SArrow (SQualified [qPred1] (SCon "Int" [])) (SCon "Int" []))) &&
         isRight (Storage.admitSynonymSurface (SQualified [atomicPred] (SCon "Int" []))));

      -- CrateQuery alpha-equivalence & encoding
      let {
        qPredAlpha = SQuantifiedPredicate [("n", Just unaryKind)] [SPredicate "Monad" [STVar "n"]] "Monad" [STypeApp (STVar "t") (STVar "n")]
      };
      check "CrateQuery.canonicalPredicate equates alpha-equivalent quantified predicates"
        (SourceEquality.eqSPredicate
          (Query.canonicalPredicate M.empty 0 qPred1)
          (Query.canonicalPredicate M.empty 0 qPredAlpha));
      check "CrateQuery.predicateEncoding distinguishes atomic vs quantified predicates"
        (let { renderField (Query.FieldEncoding _ chunks) = concatStringList (chunks []) }
         in not (eqString (renderField (Query.predicateEncoding atomicPred)) (renderField (Query.predicateEncoding qPred1))))
    };

    -- 6. Cross-crate .mlfci round-trip (wire + text + V2 envelope fingerprint == legacy semanticFingerprint + activeInstanceMask hidden-class preservation)
    do {
      pBuiltin <- recursiveRight "prepare builtin prelude for M3-B crates" Artifact.builtinPrelude;
      let {
        pBase = [("/builtin/prelude.mlfci", Artifact.objectInterface pBuiltin)];
        libSrc = unlines
          [ "module QLib"
          , "  ( Identity(..), runIdentity, ReaderT(..), runReaderT"
          , "  , MonadTrans(..), HiddenC(..), HiddenD(..)"
          , "  , QBox(..), QGet(..), QCap(..), fromRule"
          , "  , useQuantSig, loopRecQuant, useHiddenQuant"
          , "  ) where"
          , commonDefs
          , "class (forall m. Monad m => Monad (t m)) => MonadTrans (t :: (* -> *) -> * -> *) where"
          , "  lift :: forall (m :: * -> *) a. Monad m => m a -> t m a"
          , "instance forall r. MonadTrans (ReaderT r) where { lift ma = ReaderT (\\_ -> ma >>= pure) }"
          , "data QBox t a = QBox t a"
          , "class QGet x y | x -> y where { qget :: x -> y }"
          , "instance forall t a. QGet (QBox t a) a where { qget (QBox _ x) = x }"
          , "class (forall a. QGet (QBox t a) a) => QCap t where { qcap :: t -> Int }"
          , "instance QCap Int where { qcap x = x }"
          , "fromRule :: forall t. (forall a. QGet (QBox t a) a) => t -> Int"
          , "fromRule t = qget (QBox t 42)"
          , "class HiddenC (m :: * -> *) where { hc :: m Int -> Int }"
          , "class HiddenD (m :: * -> *) where { hd :: m Int -> Int }"
          , "instance HiddenC Identity where { hc (Identity n) = n + 1 }"
          , "instance forall (m :: * -> *). HiddenC m => HiddenD (ReaderT Int m) where { hd (ReaderT f) = hc (f 3) + 4 }"
          , "useQuantSig :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (forall m'. Monad m' => Monad (t m'), Monad m) => t m Int -> t m Int"
          , "useQuantSig tma = tma >>= (\\x -> pure (x + 5))"
          , "loopRecQuant b x = case b of { True -> useQuantSig x; False -> loopRecQuant True x }"
          , "useHiddenQuant :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (forall m'. HiddenC m' => HiddenD (t m'), HiddenC m) => t m Int -> Int"
          , "useHiddenQuant x = hd x"
          ];
        appSrc = unlines
          [ "module Main where"
          , "import QLib (Identity(..), runIdentity, ReaderT(..), runReaderT, MonadTrans(..), useQuantSig, loopRecQuant, useHiddenQuant, QCap(..), fromRule)"
          , "fromSuper :: forall t. QCap t => t -> Int"
          , "fromSuper t = fromRule t"
          , "useT :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (MonadTrans t, Monad m) => m Int -> t m Int"
          , "useT mx = fmap (\\x -> x + 1) (lift mx >>= (\\y -> pure (y + 2)))"
          , "fwd :: forall (t :: (* -> *) -> * -> *) (m :: * -> *). (MonadTrans t, Monad m) => t m Int -> t m Int"
          , "fwd = useQuantSig"
          , "conc :: ReaderT Int Identity Int -> ReaderT Int Identity Int"
          , "conc = useQuantSig"
          , "uns = useQuantSig (ReaderT (\\r -> Identity (r + 1)))"
          , "main :: Int"
          , "main ="
          , "  fromSuper (0 :: Int) - 42"
          , "  + runIdentity (runReaderT (useT (Identity 4)) 0)"                            -- 4+2+1 = 7
          , "  + runIdentity (runReaderT (fwd (ReaderT (\\r -> Identity (r + 1)))) 2)"     -- 3+5 = 8
          , "  + runIdentity (runReaderT (conc (ReaderT (\\r -> Identity (r + 2)))) 2)"    -- 4+5 = 9
          , "  + runIdentity (runReaderT uns 2)"                                           -- 3+5 = 8
          , "  + (runIdentity (runReaderT (loopRecQuant False (ReaderT (\\r -> Identity (r + 1)))) 2) - 8)" -- 8-8 = 0
          , "  + useHiddenQuant (ReaderT (\\r -> Identity (r + 2)))"                       -- ((3+2)+1)+4 = 10 -> total 42
          ]
      };
      modLib <- recursiveRight "parse M3-B QLib crate" (parseMlf "QLib" libSrc);
      builtLib <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "m3bQLib" "" [modLib] pBase;
      rootLib <- recursiveRight "compile M3-B QLib crate" (mapLeft C.prettyError builtLib);
      let { objLib = Session.rootObject rootLib; ifaceLib = Artifact.objectInterface objLib };
      wireEnc <- Storage.encode 3 [Structure.toStoredCrateInterfaceFields (Artifact.binaryInterfaceFields ifaceLib)];
      wireBytes <- recursiveRight "wire encode M3-B QLib interface" wireEnc;
      wireDec <- Artifact.decodeInterfaceBytes wireBytes;
      admittedLib <- recursiveRight "wire decode M3-B QLib interface" wireDec;
      check "M3-B QLib MLFCI wire round-trip matches" (Artifact.sameInterface ifaceLib admittedLib);
      textAdmitted <- recursiveRight "text decode M3-B QLib interface" (Artifact.decodeInterface (Artifact.encodeInterface ifaceLib));
      let {
        hasRule (SClassDecl _ _ supers _) =
          any (\p -> case p of { SQuantifiedPredicate _ _ _ _ -> True; _ -> False }) supers;
        keepsBoth iface =
          any hasRule (Artifact.crateClasses iface) &&
          any (\row -> case snd row of { [([0], [1])] -> True; _ -> False })
            (Modules.frontendClassFunDeps (Artifact.crateFrontend iface))
      };
      check "MLFCI-7 text and binary interfaces retain both fundeps and quantified superclasses"
        (case Artifact.interfaceFields ifaceLib of {
          "MLFCI-7" : _ -> Artifact.sameInterface ifaceLib textAdmitted && all keepsBoth [ifaceLib, textAdmitted, admittedLib];
          _ -> False
        });
      -- Text & binary admission parity: Nothing-kind superclass & quantified TypeSynonymDecl RHS rejected in BOTH MLFCI text, MLFCI binary, and MLFI standalone text (R1 P1-5 / 终审二席 P1-4)
      let {
        unresolvePred p = case p of {
          SQuantifiedPredicate vs ctx c args -> SQuantifiedPredicate (map (\(v, _) -> (v, Nothing)) vs) ctx c args;
          _ -> p
        };
        unresolveClass (SClassDecl n ps supers ms) = SClassDecl n ps (map unresolvePred supers) ms;
        badNothingIface = case ifaceLib of {
          Artifact.CrateInterface a b c d e f cs h i j k l m n ->
            Artifact.CrateInterface a b c d e f (map unresolveClass cs) h i j k l m n
        };
        withSyn syn = case ifaceLib of {
          Artifact.CrateInterface a b c d e f cs h i j k l m (Modules.FrontendMetadata fx syns nt rc df st fds) ->
            Artifact.CrateInterface a b c d e f cs h i j k l m (Modules.FrontendMetadata fx (syn : syns) nt rc df st fds)
        };
        badSynUnres = withSyn (TypeSynonymDecl "BadSynQ" [] (SQualified [SQuantifiedPredicate [("a", Nothing)] [] "C" [STVar "a"]] (SCon "Int" [])));
        badSynRes = withSyn (TypeSynonymDecl "BadSynQR" [] (SQualified [SQuantifiedPredicate [("a", Just Star)] [] "C" [STVar "a"]] (SCon "Int" [])));
        badSynNest = withSyn (TypeSynonymDecl "BadSynQN" [] (SArrow (SQualified [SQuantifiedPredicate [("a", Just Star)] [] "C" [STVar "a"]] (SCon "Int" [])) (SCon "Int" [])));
        badUnitNothing =
          Separate.UnitInterface "BadUnit" [] [] []
            [SClassDecl "MT" [("t", transKind)] [SQuantifiedPredicate [("m", Nothing)] [SPredicate "Monad" [STVar "m"]] "Monad" [STypeApp (STVar "t") (STVar "m")]] []]
            [] [] "0000"
      };
      badNothingWire <- Storage.encode 3 [Structure.toStoredCrateInterfaceFields (Artifact.binaryInterfaceFields badNothingIface)];
      badNothingWireBytes <- recursiveRight "wire encode Nothing-kind QLib" badNothingWire;
      badNothingWireDec <- Artifact.decodeInterfaceBytes badNothingWireBytes;
      check "MLFCI text, MLFCI binary, and MLFI text all reject Nothing-kind quantified superclass (R1 P1-5)"
        (isLeft (Artifact.decodeInterface (Artifact.encodeInterface badNothingIface)) &&
         isLeft badNothingWireDec &&
         isLeft (Separate.decodeInterface (Separate.encodeInterface badUnitNothing)));
      badSynUnresWire <- Storage.encode 3 [Structure.toStoredCrateInterfaceFields (Artifact.binaryInterfaceFields badSynUnres)];
      badSynUnresWireBytes <- recursiveRight "wire encode badSynUnres" badSynUnresWire;
      badSynUnresWireDec <- Artifact.decodeInterfaceBytes badSynUnresWireBytes;
      badSynResWire <- Storage.encode 3 [Structure.toStoredCrateInterfaceFields (Artifact.binaryInterfaceFields badSynRes)];
      badSynResWireBytes <- recursiveRight "wire encode badSynRes" badSynResWire;
      badSynResWireDec <- Artifact.decodeInterfaceBytes badSynResWireBytes;
      badSynNestWire <- Storage.encode 3 [Structure.toStoredCrateInterfaceFields (Artifact.binaryInterfaceFields badSynNest)];
      badSynNestWireBytes <- recursiveRight "wire encode badSynNest" badSynNestWire;
      badSynNestWireDec <- Artifact.decodeInterfaceBytes badSynNestWireBytes;
      check "MLFCI text and binary reject quantified predicates in TypeSynonymDecl RHS (resolved, Nothing, nested) (终审二席 P1-4)"
        (isLeft (Artifact.decodeInterface (Artifact.encodeInterface badSynUnres)) &&
         isLeft badSynUnresWireDec &&
         isLeft (Artifact.decodeInterface (Artifact.encodeInterface badSynRes)) &&
         isLeft badSynResWireDec &&
         isLeft (Artifact.decodeInterface (Artifact.encodeInterface badSynNest)) &&
         isLeft badSynNestWireDec);
      -- Replace only the selected wire field and re-sign the framing.
      -- Construct the nested qp headers inside out without asking the
      -- recursive encoder to visit the malformed tree.
      let {
        wireAt slot payload =
          let {
            fields = zipWith (\i s -> if i == slot then payload else s)
              (range 0 13) (Artifact.interfaceFields ifaceLib)
          } in Separate.pack (snoc fields (Separate.fingerprint (Separate.pack fields)));
        failsAt slot payload needle = case Artifact.decodeInterface (wireAt slot payload) of {
          Left msg -> containsText needle msg; _ -> False
        };
        v = Artifact.encodeFrontendQuantifiedVar ("a", Just Star);
        prefix = Separate.pack ["qp", Separate.pack [v]];
        suffix = Separate.pack ["C", Separate.pack [Artifact.encodeFrontendSType (STVar "a")]];
        seed = Artifact.encodeFrontendPredicate (SPredicate "C" [STVar "a"]);
        addFrame (n, headers) _ =
          let {
            entry = showInt n ++ ":";
            header = prefix ++ showInt (stringLength entry + n) ++ ":" ++ entry;
            size = stringLength header + n + stringLength suffix
          } in seq size (size, header : headers);
        frames = foldlStrict addFrame (stringLength seed, []) (range 1 2000);
        qp = concatStrings (append (snd frames) (seed : replicate 2000 suffix));
        rhs = Separate.pack ["q", Separate.pack [qp], Artifact.encodeFrontendSType (SCon "Int" [])];
        deepFrontend = Separate.pack ["", Separate.pack [Separate.pack ["DeepQ", "", rhs]], "", "", "", "", ""];
        nestedSuper = "class (" ++ concatStrings (replicate 2000 "(forall (a : *). (") ++
          "C a" ++ concatStrings (replicate 2000 ") => C a)") ++ ") => Bad (t : *) where { bad : t }"
      };
      check "MLFCI text rejects the first forbidden qp of 2000 in a synonym RHS"
        (failsAt 13 deepFrontend "quantified constraints are not supported in type synonyms");
      check "MLFCI class metadata rejects the first nested quantified superclass premise"
        (failsAt 6 nestedSuper "nested quantified constraints are not supported");
      -- Bounded-result activeInstanceMask check (终审二席 P1-3)
      let {
        mkClassInfo cName dName =
          (cName, Classes.Info (SClassDecl cName [("a", Star)] [] []) dName ("Mk" ++ dName) [] []);
        bEntries = [mkClassInfo "C" "Dict_C", mkClassInfo "D" "Dict_D", mkClassInfo "E" "Dict_E"];
        bInsts =
          [ SInstanceDecl [("a", Star)] [SPredicate "C" [STVar "a"]] "D" [SCon "Box" [STVar "a"]] []
          , SInstanceDecl [] [] "E" [SCon "Int" []] [] ];
        bNames = ["instD", "instE"];
        bDicts = M.fromList compareString [("Dict_C", "C"), ("Dict_D", "D"), ("Dict_E", "E")];
        intX = XCon "Int" [];
        tvQ = XTyVar 11; tvR = XTyVar 12;
        qDom = XForall tvQ XBot (XArrow (XCon "Dict_C" [XVar tvQ]) (XCon "Dict_D" [XCon "Box" [XVar tvQ]]));
        bXBounded = XForall tvR (XArrow qDom intX) (XArrow (XCon "Dict_E" [intX]) (XVar tvR));
        stackBound name = XForall tvR (XArrow (XCon name []) (XArrow qDom intX)) (XArrow (XCon "Dict_E" [intX]) (XVar tvR));
        stackX = stackBound "MLFStackEvidence";
        rawX = stackBound "MLFCallStack";
        bXUnused = XForall tvR (XArrow qDom intX) (XArrow intX intX);
        bXShadow = XForall tvR (XArrow qDom intX) (XForall tvR intX (XVar tvR));
        bXTrunc = XForall tvR (XArrow qDom intX) (XArrow intX (XVar tvR));
        deepArg = foldlStrict (\t _ -> XCon "PairF" [t, intX]) intX (range 1 5000);
        deepPair = XCon "PairF" [deepArg, XVar tvQ];
        deepDomain arg = XForall tvQ XBot (XCon "Dict_D" [arg]);
        deepQ = deepDomain deepPair;
        deepQMissing = deepDomain deepArg;
        premiseOnly = XForall tvQ XBot (XArrow (XCon "Dict_D" [XVar tvQ]) (XCon "Dict_D" [intX]));
        deepDictBound arg = XForall tvR (XArrow (deepDomain arg) intX) (XVar tvR);
        deepImports ty expected = case Separate.checkedImportClasses bDicts ty of {
          Right slots -> eqList eqString slots expected;
          _ -> False
        };
        deepRole = Boundary.GeneratedOrdinary Classes.quantifiedClassToken Classes.quantifiedClassToken;
        validateDeep dom = Boundary.validateRole (M.singleton "D" "Dict_D") deepRole dom;
        innerForall = XForall tvR XBot (XVar tvR);
        lateNested = deepDomain (XCon "PairF" [XVar tvQ, XArrow intX innerForall]);
        longPrefix = foldlStrict (\t _ -> XArrow qDom t) intX (range 1 5000);
        mixedPrefix = XArrow (XCon "Dict_E" [intX])
          (XArrow qDom (XArrow (XCon "Dict_C" [intX]) (XArrow intX (XArrow qDom intX))));
        deepLocal = foldlStrict (\t _ -> SCon "PairF" [t, SCon "Int" []])
          (SQualified [SPredicate "D" [SCon "Int" []]] (SCon "Int" [])) (range 1 5000);
        maskFor xty =
          let {
            extMap = M.fromList compareString
              [ ("impFn", Separate.sourceScheme bDicts xty)
              , ("instD", SCon "Int" [])
              , ("instE", SCon "Int" [])
              ]
          }
          in Classes.activeInstanceMaskWith extMap bEntries bInsts bNames extMap M.empty Nothing Nothing (SVar "impFn")
      };
      check "external prefix stops at a 5000-deep ordinary parameter, local annotations use a worklist"
        (let { mask = maskFor (XArrow deepArg intX) }
         in not (IntSet.member 0 mask || IntSet.member 1 mask) &&
            eqList eqString (Classes.typePredicates deepLocal) ["D"] &&
            eqList eqString (Classes.predicateClasses (SPredicate "C" [deepLocal])) ["C", "D"]);
      check "5000-deep rank-N arguments skip non-dictionary heads and check coverage in result bounds"
        (not (IntSet.member 0 (maskFor (XArrow (XForall tvQ XBot deepPair) intX))) &&
         IntSet.member 0 (maskFor (deepDictBound deepPair)) &&
         not (IntSet.member 0 (maskFor (deepDictBound deepArg))));
      check "checked imports recognize covered 5000-deep dictionary heads directly and through a result bound"
        (deepImports (XArrow deepQ intX) ["$MLF.Quantified"] &&
         deepImports (XArrow deepQMissing intX) [] &&
         deepImports (deepDictBound deepPair) ["$MLF.Quantified"] &&
         deepImports (deepDictBound deepArg) []);
      check "sourceScheme reconstructs the covered binder and leaves a missing binder as an ordinary argument"
        ((case Separate.sourceScheme bDicts (XArrow deepQ intX) of {
           SQualified [SQuantifiedPredicate [(v, Just Star)] [] "D" [SCon "PairF" [_, STVar a]]] (SCon "Int" []) ->
             eqString v a;
           _ -> False
         }) &&
         case Separate.sourceScheme bDicts (XArrow deepQMissing intX) of {
           SArrow (SForall _ _ _ _) (SCon "Int" []) -> True;
           _ -> False
         });
      check "quantified slot validation checks deep coverage and scans beyond the last covered binder"
        (isRight (validateDeep deepQ) && isLeft (validateDeep deepQMissing) &&
         isLeft (validateDeep premiseOnly) && deepImports (XArrow premiseOnly intX) [] &&
         not (Boundary.hasForall deepPair) &&
         Boundary.hasForall (XApply (XCon "Box" []) (XArrow deepPair innerForall)) &&
         isLeft (validateDeep lateNested) && deepImports (XArrow lateNested intX) []);
      check "sourceScheme collects 5000 consecutive quantified dictionary domains"
        (case Separate.sourceScheme bDicts longPrefix of {
          SQualified ps (SCon "Int" []) -> length ps == 5000;
          _ -> False
        });
      check "sourceScheme keeps mixed dictionary order and stops qualification at the first ordinary domain"
        (case Separate.sourceScheme bDicts mixedPrefix of {
          SQualified ps (SArrow (SCon "Int" []) (SArrow (SForall _ _ _ _) (SCon "Int" []))) ->
            eqList eqString (map Classes.predicateClassTag ps) ["E", Classes.quantifiedClassToken, "C"] &&
            eqList eqString (map Classes.predicateHeadClass ps) ["E", "D", "C"];
          _ -> False
        });
      check "bounded managed stack evidence continues to the quantified dictionary, raw CallStack stops"
        (eqList eqString (Separate.importClasses bDicts stackX) ["E", Classes.callStackPredicate, Classes.quantifiedClassToken] &&
         eqList eqString (Separate.importDependencyClasses bDicts stackX) ["E", Classes.callStackPredicate, "D", "C"] &&
         eqList eqString (Separate.importClasses bDicts rawX) ["E"] &&
         IntSet.member 0 (maskFor stackX) && not (IntSet.member 0 (maskFor rawX)));
      check "Separate.importDependencyClasses & activeInstanceMaskWith activate D for bounded quantified result and skip unused/shadowed/truncated bounds (终审二席 P1-3)"
        (eqList eqString (Separate.importClasses bDicts bXBounded) ["E", Classes.quantifiedClassToken] &&
         eqList eqString (Separate.importDependencyClasses bDicts bXBounded) ["E", "D", "C"] &&
         null (Separate.importDependencyClasses bDicts bXUnused) &&
         null (Separate.importDependencyClasses bDicts bXShadow) &&
         null (Separate.importDependencyClasses bDicts bXTrunc) &&
         IntSet.member 0 (maskFor bXBounded) &&
         IntSet.member 1 (maskFor bXBounded) &&
         not (IntSet.member 0 (maskFor bXUnused)) &&
         not (IntSet.member 0 (maskFor bXShadow)) &&
         not (IntSet.member 0 (maskFor bXTrunc)));
      envDigest <- recursiveRight "V2 envelope semantic fingerprint for M3-B QLib"
        (Artifact.envelopeSemanticFingerprint Artifact.crateEnvelopeLimits Artifact.envelopeEmptyRenderBudget ifaceLib);
      check "M3-B QLib V2 envelope semantic fingerprint matches legacy semanticFingerprint (Separate vs V2Predicate exact)"
        (eqString (snd envDigest) (Artifact.semanticFingerprint ifaceLib));
      modApp <- recursiveRight "parse M3-B App crate" (parseMlf "Main" appSrc);
      builtApp <- Session.compileSourceRoot Session.MemoryQueries ImplicitPrelude "m3bApp" "Main" [modApp]
        (("/m3bQLib.mlfci", admittedLib) : pBase);
      rootApp <- recursiveRight "compile M3-B App crate" (mapLeft C.prettyError builtApp);
      linked <- recursiveRight "link M3-B cross-crate app"
        (Artifact.linkObjects [Session.rootObject rootApp, objLib, pBuiltin] "m3bApp");
      _ <- recursiveRight "M3-B cross-crate IndependentCheck" (Independent.checkClosed linked);
      groundLocalInt "M3-B cross-crate constrained MonadTrans.lift + quantified superclass + unsigned + hidden activeInstanceMask" linked 42
    }
  };

  frontendChecks :: IO ();
  frontendChecks = do { frontendGrammarChecks; recursiveInferenceChecks; frontendPassed };
  frontendPassed :: IO ();
  frontendPassed = putStrLn "shared frontend: parser and namespace checks passed";
  frontendGrammarChecks :: IO ();
  frontendGrammarChecks =
    do {
      ds <- recursiveRight "ordinary dictionary data environment" (Data.validateDeclarations []);
      publicDerivingChecks ds;
      viaPremiseChecks;
      viaBudgetChecks ds;
      mlfGrammarChecks;
      mlfMinusChecks;
      mlfWhereChecks;
      mlfPatternChecks;
      sharedWhereAndLetPatternChecks;
      sharedSectionAndTupleSectionChecks;
      readableDiagnosticsChecks;
      mlfRangeChecks;
      mlfOperatorChecks;
      mlfOperatorInterfaceChecks;
      mlfWaveF1aChecks;
      mlfArrowAndTypeSynonymChecks;
      mlfQuantifiedConstraintsChecks;
      mlfWaveF1bGuardChecks;
      mlfWaveF4aPatternGuardChecks;
      mlfWaveF2Pr1Checks;
      mlfWaveF2Pr2Checks;
      mlfWaveF2Pr3Checks;
      mlfWaveF2Pr4Checks;
      mlfCrossCratePolymorphicBoxChecks;
      mlfCrossPackageAndGuardDiagnosticChecks;
      mlfIdentityChecks;
      mlfScopeChecks;
      mlfAuditChecks;
      declarationInventoryChecks;
      applicationParserChecks;
      precedenceParserChecks;
      finalGeometryChecks;
      formatterChecks;
      monomorphicGroupChecks;
      groundGroupChecks;
      localEvidenceAndContinuationChecks;
      templateGroupChecks;
      sourceCandidateChecks;
      rebuiltHashChecks;
      check "mlf malformed pragma rejected"
        (isLeft
           (P.parseModule "Legacy.emlf" "{-# LANGUAGE X, #-}\nmodule Legacy where\nmain = 1\n"));
      check "mlf pragma-shaped comment rejected"
        (isLeft
           (P.parseModule "Legacy.emlf"
              "{-# arbitrary legacy comment -}\nmodule Legacy where\nmain = 1\n"));
      check "shared malformed pragma rejected"
        (isLeft
           (P.parseModule "Example.hs"
              (prologue ++
               "{-# LANGUAGE X, #-}\nmodule Example where\nimport MLF.Primitive\nmain = 1\n")));
      let { plain = concatStringList (map (\_ -> "a") (range 1 257));
            invalid = "x\n" ++ plain ++ "\t" } in
        check "plain source run keeps the next error at its scalar column"
          (case L.validateSharedSource "Run.hs" invalid (stringLength invalid) (L.Cursor 0 1 1) 0 of {
            Left message -> eqString message "Run.hs:2:258: shared source requires LF and spaces-only whitespace";
            Right _ -> False
          });
      check "module metadata" (accept "main = 42");
      check "forward group scope" forwardScope;
      check "ordinary true and constructor True" atomNameCase;
      check "open symbol slot order and repeated names" openSymbolOrder;
      check "bounded Prelude variable reads" boundedDeclarationReads;
      check "legacy sequential scope" legacyScope;
      check "fixed do identity" fixedDo;
      check "mixed per-file profiles" mixedGraph;
      check "imported hook identity" importedHook;
      check "primitive facade link" (linked "main = do { printInt 42; ioReturn () }");
      check "facade implementation host" (linked "main = implementationHost");
      check "ordinary bind binding"
        (case P.parseModule "Example.hs"
                (prologue ++
                 "module Example where\nimport MLF.Primitive hiding (bind)\nbind = 42\nmain = do { ioReturn bind; ioReturn bind }\n") of {
           Left _ -> False;
           Right m -> isRight (Modules.linkModules ImplicitPrelude [m])
         });
      check "closed recursive group"
        (accept "main = let { f :: Int -> Int; f x = g x; g :: Int -> Int; g x = f x } in 1");
      check "unsigned recursive group" (accept "main = let { f x = f x } in 1");
      check "mixed signed cycle"
        (accept "main = let { f :: Int -> Int; f x = g x; g x = f x } in 1");
      check "do let forward scope" (accept "main = do { let { x = y; y = 3 }; ioReturn x }");
      check "constructor do patterns accepted"
        (accept "main = do { Pair x y <- ioReturn (Pair 1 2); ioReturn x }");
      check "refutable do preserves pattern and canonical failure hooks" refutableDo;
      check "wildcard do bind" (accept "main = do { _ <- ioReturn 1; ioReturn 2 }");
      check "same-indent operator continuation rejected" (reject "main = 1 +\n2");
      check "same-indent RHS rejected" (reject "main =\n1");
      check "indented RHS accepted" (accept "main =\n  1");
      check "explicit separator layout accepted" (accept "a = 1;\nmain = a");
      check "implicit block closed by explicit brace rejected"
        (reject "main = do { ioReturn 1; do\n  ioReturn 2 }");
      check "recursive spelling rejected" (reject "main = let rec { x :: Int; x = x } in 1");
      check "single-colon signature" (reject "main : Int\nmain = 1");
      check "inline signature" (reject "main :: Int = 1");
      check "double-colon kinds" (accept "f :: forall (m :: * -> *) a. m a -> m a\nf x = x");
      check "legacy kind colon rejected" (reject "f :: forall (m : * -> *) a. m a -> m a\nf x = x");
      check "free signature variable" (reject "f :: a -> a\nf x = x");
      check "higher rank arrow" (accept "f :: (forall a. a -> a) -> Int\nf g = g 1");
      check "impredicative argument" (reject "f :: Box (forall a. a -> a)\nf = Box (\\x -> x)");
      check "bounded forall rejected" (reject "f :: forall (a >= Int). a -> a\nf x = x");
      check "rigid forall rejected" (reject "f :: forall (a = Int). a -> a\nf x = x");
      check "existential annotation rejected" (reject "f :: exists a. a -> a\nf x = x");
      check "nested context rejected" (reject "f :: forall a. (Monad IO => IO a) -> IO a\nf x = x");
      check "string patterns accepted" (accept "f \"x\" = 1\nf _ = 2");
      check "typed patterns rejected" (reject "f (x :: Int) = x");
      check "tuple expressions accepted" (accept "main = (1,2)");
      check "unit sugar accepted" (accept "main = ()");
      check "list sugar accepted" (accept "main = [1]");
      check "list comprehension with a missing source rejected"
        (reject "main = [x | x <- ]");
      check "list comprehension with a trailing comma rejected"
        (reject "main = [x | x <- [1], ]");
      check "open-ended range without a start rejected" (reject "main = [..]");
      check "canonical list-tail accepted" (accept "main = 1 : []");
      check "tuple types accepted" (accept "main :: (Int, Int)\nmain = (1,2)");
      check "tuple patterns accepted" (accept "f (x,y) = x");
      check "typed negative literal" (accept "main :: Int\nmain = (-1)");
      check "bare negative rejected" (reject "main = -1");
      check "unary plus rejected" (reject "main = +1");
      check "nonfinite floating rejected" (reject "main = 1e999");
      check "malformed numeric adjacency" (reject "main = 1abc");
      check "unicode identifiers rejected" (reject "é = 1");
      check "unicode strings accepted" (accept "main = \"λ\"");
      check "lambda-dot rejected" (reject "main = \\x.x");
      check "compact delimiter-prefix rejected" (reject "main = \\x->-1");
      check "Haskell reserved identifiers" (reject "type = 1");
      check "ordinary contextual identifiers" (accept "pattern x = x\nmain = pattern 1");
      check "ordinary fromInteger binding" (accept "main = let { fromInteger = 1 } in fromInteger");
      check "ordinary negate binding" (accept "main = \\negate -> negate");
      check "ordinary otherwise binding"
        (accept "main = case Unit of { Unit -> \\otherwise -> otherwise }");
      check "ordinary fromString spelling" (accept "main = fromString \"x\"");
      check "qualified ordinary spelling" (accept "main = MLF.Primitive.fromInteger 1");
      check "ordinary ifThenElse use" (linked "main = ifThenElse True 1 2");
      check "otherwise value" (linked "main = otherwise");
      check "guarded equations explicitly excluded" (reject "f x | x == 0 = 1 | otherwise = 2");
      check "partial guard rejected" (reject "f x | x == 0 = 1");
      check "tab rejected" (reject "main =\n\t1");
      check "comment operator ambiguity rejected" (reject "main = 1 --oops");
      check "embedded marker is data" (accept "main = \"-- mlf:syntax unknown\"");
      check "missing marker rejected"
        (isLeft (P.parseModule "Example.hs" "module Example where\nmain = 1\n"));
      check "unknown marker rejected"
        (isLeft
           (P.parseModule "Example.emlf"
              "-- mlf:syntax future-v2\nmodule Example where\nmain = 1\n"));
      check "duplicate marker rejected"
        (isLeft
           (P.parseModule "Example.hs"
              (prologue ++
               "-- mlf:syntax shared-haskell-v1\nmodule Example where\nimport MLF.Primitive\nmain = 1\n")));
      check "missing extensions rejected"
        (isLeft
           (P.parseModule "Example.hs"
              "-- mlf:syntax shared-haskell-v1\nmodule Example where\nimport MLF.Primitive\nmain = 1\n"));
      check "unsupported pragma rejected"
        (isLeft
           (P.parseModule "Example.hs"
              (prologue ++
               "{-# LANGUAGE Strict #-}\nmodule Example where\nimport MLF.Primitive\nmain = 1\n")));
      check "profile mismatch rejected"
        (isLeft (P.parseModuleWithProfile MlfHaskellV1 "Example.hs" (source "main = 1")));
      check "facade import optional"
        (isRight (P.parseModule "Example.hs" (prologue ++ "module Example where\nmain = 1\n")));
      check "selective facade accepted"
        (isRight
           (P.parseModule "Example.hs"
              (prologue ++ "module Example where\nimport MLF.Primitive (Int)\nmain = 1\n")));
      check "qualified facade accepted"
        (isRight
           (P.parseModule "Example.hs"
              (prologue ++ "module Example where\nimport qualified MLF.Primitive\nmain = 1\n")));
      check "ordinary hook hiding accepted"
        (isRight
           (P.parseModule "Example.hs"
              (prologue ++
               "module Example where\nimport MLF.Primitive hiding (ifThenElse)\nmain = 1\n")));
      check "facade reexport accepted"
        (isRight
           (P.parseModule "Example.hs"
              (prologue ++
               "module Example (module MLF.Primitive) where\nimport MLF.Primitive\nmain = 1\n")));
    check "RebindableSyntax excluded" (isLeft (P.parseModule "Example.hs" (prologue ++ "{-# LANGUAGE RebindableSyntax #-}\nmodule Example where\nmain = 1\n")));
    check "ordinary source True needs scope" (not (linkRaw "module Example where\nmain = True\n"));
    check "ordinary source Unit needs scope" (not (linkRaw "module Example where\nmain = Unit\n"));
    check "ordinary Unit type needs scope" (not (linkRaw "module Example where\nmain :: Unit\nmain = 1\n"));
    check "hidden Bool constructor" (not (linkRaw "module Example where\nimport MLF.Primitive hiding (True)\nmain = True\n"));
    check "qualified canonical operator" (linked "main = 1 MLF.Primitive.+ 2");
    check "operator prefix" (linked "main = (+) 1 2");
    check "qualified application operator" (linked "main = addInt 40 MLF.Primitive.$ 2");
    check "application operator selective import"
      (linkRaw "module Example where\nimport MLF.Primitive (($), addInt)\nmain = ($) (addInt 40) 2\n");
    check "application operator honors hiding"
      (not (linkRaw "module Example where\nimport MLF.Primitive hiding (($))\nmain = addInt 40 $ 2\n"));
    check "shadowed application operator is accepted in prefix form"
      (linked "main = let { ($) x y = subInt x y } in ($) 10 3");
    checkIO "shadowed application operator is rejected in infix form"
      (recursiveInfixRejected "main = let { ($) x y = subInt x y } in 10 $ 3");
    check "ordinary symbolic local prefix" (linked "main = let { (++) x y = subInt x y } in (++) 10 3");
    check "noncanonical infix explicit rejection" (not (linked "main = let { (++) x y = subInt x y } in 10 ++ 3 ++ 1"));
    check "method selective import" (linkRaw "module Example where\nimport MLF.Primitive (IO, Monad((>>=)), ioReturn)\nmain = ioReturn 1 >>= ioReturn\n");
    check "qualified methods visible" (linkRaw "module Example where\nimport qualified MLF.Primitive as P\ndata Box a = Box a\ninstance P.Functor Box where { fmap f (Box x) = Box (f x) }\nmain = Box 1\n");
    check "hidden instance method rejected" (not (linkRaw "module Example where\nimport MLF.Primitive (Functor)\ndata Box a = Box a\ninstance Functor Box where { fmap f (Box x) = Box (f x) }\nmain = Box 1\n"));
    check "standard hierarchy defaults" (linked "data Box a = Box a\ninstance Functor Box where { fmap f (Box x) = Box (f x) }\ninstance Applicative Box where { pure = Box; (<*>) (Box f) (Box x) = Box (f x) }\ninstance Monad Box where { (>>=) (Box x) f = f x }\nmain = do { Box 1; return 2 }");
    check "standard liftA2 minimum" (linked "data Box a = Box a\ninstance Functor Box where { fmap f (Box x) = Box (f x) }\ninstance Applicative Box where { pure = Box; liftA2 f (Box x) (Box y) = Box (f x y) }\nmain = pure 1");
    check "standard missing minimum rejected" (not (linked "data Box a = Box a\ninstance Functor Box where { (<$) x y = Box x }\nmain = Box 1"));
      checkIO "recursive local infix rejected" (recursiveInfixRejected "main = let { (+) x y = x + y } in (+) 1 2");
      checkIO "signed recursive local infix rejected" (recursiveInfixRejected "main = let { (+) :: Int -> Int -> Int; (+) x y = x + y } in (+) 1 2");
      check "qualified operator whitespace rejected" (reject "main = 1 MLF.Primitive . + 2");
      check "legacy Prelude excluded" (isLeft (P.parseModule "Example.hs" (prologue ++ "module Example where\nimport Prelude\nmain = 1\n")));
      check "legacy Prelude identity excluded" (isLeft (P.parseModule "Prelude.hs" (prologue ++ "module Prelude where\nmain = 1\n")));
      check "legacy-only words are ordinary identifiers" (accept "rec = 1\nexists = 2\ntrue = 3\nfalse = 4\nbot = 5\nmain = rec + exists + true + false + bot");
      check "metadata accepts MLF.Primitive" (isRight (Separate.validModuleName "MLF.Primitive"));
      check "metadata accepts Prelude" (isRight (Separate.validModuleName "Prelude"));
      check "metadata accepts Example.Nested" (isRight (Separate.validModuleName "Example.Nested"));
      check "metadata rejects malformed identity 0" (isLeft (Separate.validModuleName ""));
      check "metadata rejects malformed identity 1" (isLeft (Separate.validModuleName "lowercase"));
      check "metadata rejects malformed identity 2" (isLeft (Separate.validModuleName "Example..Nested"));
      check "metadata rejects malformed identity 3" (isLeft (Separate.validModuleName "Example where {}"));
      check "metadata rejects malformed identity 4" (isLeft (Separate.validModuleName " Example"));
      check "metadata rejects malformed identity 5" (isLeft (Separate.validModuleName "Example "));
      check "metadata rejects malformed identity 6" (isLeft (Separate.validModuleName "Example {- comment -}"));
      check "shared builtin source ownership reserved" (isLeft (P.parseModule "Primitive.hs" (prologue ++ "module MLF.Primitive where\nmain = 1\n")));
      check "legacy builtin source ownership reserved" (isLeft (P.parseModule "Primitive.emlf" "module MLF.Primitive where\nmain = 1\n"));
      check "builtin checked artifact round trip" builtinRoundTrip;
      check "unsafe hint roundtrip 0" (hintRoundTrip "$f");
      check "unsafe hint roundtrip 1" (hintRoundTrip "$defaultA");
      check "unsafe hint roundtrip 2" (hintRoundTrip ">>=");
      check "unsafe hint roundtrip 3" (hintRoundTrip "");
      check "unsafe hint roundtrip 4" (hintRoundTrip "_x");
      check "valid hint preserved alpha_2" (eqString (Constraint.targetNameHint "alpha_2") "alpha_2");
      check "valid hint preserved beta'" (eqString (Constraint.targetNameHint "beta'") "beta'");
      check "valid hint preserved λ" (eqString (Constraint.targetNameHint "λ") "λ");
      check "valid hint preserved let" (eqString (Constraint.targetNameHint "let") "let");
      check "valid hint preserved mlfInternal_36_102" (eqString (Constraint.targetNameHint "mlfInternal_36_102") "mlfInternal_36_102");
      checkIO "default and generated-name capture roundtrip" (sourceRoundTrip captureDefaults)
    };
  listExpressionChecks :: IO ();
  listExpressionChecks =
    let {
      cases =
        [("comprehension skips a refutable generator and preserves nested generator order",
          "case [10 * x + y | Symbol x <- [Symbol 1, Missing, Symbol 2], (_,y) <- [(0,x),(0,x + 1)]] of { [11,12,22,23] -> 42; _ -> 0 }"),
         ("comprehension lets and guards use the preceding qualifier scope",
          "case [y | x <- [19,20,21], let { y = x * 2 }, y > 40] of { [42] -> 42; _ -> 0 }"),
         ("implicit comprehension let ends before the next qualifier",
          "case [y | x <- [40], let y = x + 2, y > 0] of { [y] -> y; _ -> 0 }"),
         ("final implicit comprehension let ends at the closing bracket",
          "case [y | x <- [40], let y = x + 2] of { [y] -> y; _ -> 0 }"),
         ("comprehension does not force an ignored element or unused tail",
          "case [42 | _ <- (panic \"unused element\" :: Int) : panic \"unused tail\"] of { x : _ -> x; [] -> 0 }"),
         ("typed open-ended range supplies a finite prefix lazily",
          "case [40 :: Int ..] of { x : y : z : _ -> z; _ -> 0 }"),
         ("compact open-ended range stops at Int's upper bound",
          "case ([9223372036854775807..] :: [Int]) of { [_] -> 42; _ -> 0 }"),
         ("stepped open-ended range descends",
          "case [46,44..] of { x : y : z : _ -> z; _ -> 0 }"),
         ("zero-step open-ended range repeats",
          "case [42,42..] of { x : y : z : _ -> z; _ -> 0 }"),
         ("stepped open-ended range handles a step wider than Int",
          "let { low = 0 - 9223372036854775807 - 1; high = 9223372036854775807 } in case ([low,high..] :: [Int]) of { [a,b] -> if a == low && b == high then 42 else 0; _ -> 0 }"),
         ("application operator is right-associative", "addInt 2 $ mulInt 2 $ 20"),
         ("application operator binds below arithmetic", "mulInt 2 $ 20 + 1"),
         ("application operator binds below monadic bind", "unBox $ Box 20 >>= (\\x -> Box (x + 22))"),
         ("application operator accepts a lambda and preserves laziness",
          "(\\f -> f (panic \"unused argument\" :: Int)) $ \\_ -> 42")];
      -- Compile the controls together to share the compiler's builtin setup.
      numbered = zip (range 1 (length cases)) cases;
      requireExpression (ordinal, (_, expression)) rest =
        "require " ++ showInt ordinal ++ " (" ++ expression ++ ") (" ++ rest ++ ")";
      fixture = boxMonad ++
        "data Symbol = Missing | Symbol Int\nrequire :: Int -> Int -> Int -> Int\n" ++
        "require ordinal actual rest = if actual == 42 then rest else ordinal\nmain = " ++
        foldr requireExpression "0" numbered
    } in
    ioBind (evaluated fixture) (\result -> case result of {
      Right (Runtime.RInteger 0) -> ioReturn ();
      Right (Runtime.RInteger ordinal) -> check (fst (index cases (ordinal - 1))) False;
      Right _ -> check "list-expression controls returned an unexpected value" False;
      Left error -> check ("list-expression controls: " ++ error) False
    });
  nativeFirst :: IO ();
  nativeFirst = do {
    listExpressionChecks;
    -- Demand every projection at the tuple limit and its uneven split.
    -- Weighting by position detects swapped fields as well as missing ones.
    let {
      wideLet n expected = let {
        fields = range 1 n;
        name i = "x" ++ showInt i;
        tuple f = "(" ++ intercalate "," (map f fields) ++ ")";
        term i = name i ++ " * " ++ showInt i
      } in checkIO ("native local tuple projections at width " ++ showInt n)
        (evaluatesInt ("main = let " ++ tuple name ++ " = " ++ tuple showInt ++ " in " ++
          intercalate " + " (map term fields)) expected)
    };
    wideLet 63 85344;
    wideLet 64 89440;
    check "file-owned constraints specialize saturated primitives" saturatedPrimitiveRouting;
    checkIO "wildcard columns stay lazy and a binder in a later row shadows the outer name"
      (evaluatesInt
        ("outer = 40\npick _ _ _ True = outer\npick _ _ outer False = outer\n" ++
         "unused :: Int\nunused = panic \"unused pattern column\"\n" ++
         "main = addInt (pick unused unused unused True) (pick unused unused 2 False)")
        42);
    checkIO "saturated conditional preserves rank and lazy integer alternatives"
      (evaluatesInt
        ("choose :: Bool -> (forall a. a -> a) -> (forall a. a -> a) -> Int\n" ++
         "choose test f g = (if test then f else g) 13\n" ++
         "pick n = case n of { 1 -> choose True (\\x -> x) (\\x -> panic \"unselected function\"); 0 -> panic \"unselected alternative\"; _ -> 16 }\n" ++
         "main = addInt (pick 1) (pick 8)")
        29);
    checkIO "default and generated-name capture execution" (evaluatesInt captureDefaults 40);
    checkIO "native standard hierarchy inference" (evaluatesInt (boxMonad ++ "main = unBox (do { x <- pure 40; return (x + 2) })") 42);
    checkIO "native Applicative defaults" (evaluatesInt (boxApplicative ++ "main = unBox (liftA2 addInt (Box 30) (Box 12))") 42);
    checkIO "native Applicative liftA2 minimum" (evaluatesInt (boxFunctor ++ "instance Applicative Box where { pure = Box; liftA2 f (Box x) (Box y) = Box (f x y) }\nmain = unBox (Box (addInt 30) <*> Box 12)") 42);
    checkIO "native do preserves overridden sequencing" (failsWith (boxApplicative ++ "instance Monad Box where { (>>=) (Box x) f = f x; (>>) a b = panic \"overridden sequence\" }\nmain = unBox (do { Box 1; Box 2 })") "overridden sequence");
    checkIO "native fmap default partial demand" (failsWith "data Box a = Box a\ninstance Functor Box where { fmap = panic \"fmap bottom\" }\nmain = seq (((<$) 1) :: Box Int -> Box Int) 7" "fmap bottom");
      putStrLn "shared frontend: first native semantics checks passed"
    };
  nativeSecond :: IO ();
  nativeSecond = do {
    checkIO "native ap default function demand" (failsWith (boxFunctor ++ "instance Applicative Box where { pure = Box; liftA2 = panic \"liftA2 bottom\" }\nmain = seq ((<*>) :: Box (Int -> Int) -> Box Int -> Box Int) 7") "liftA2 bottom");
    checkIO "native left default function demand" (failsWith (boxFunctor ++ "instance Applicative Box where { pure = Box; liftA2 = panic \"liftA2 bottom\" }\nmain = seq ((<*) :: Box Int -> Box Int -> Box Int) 7") "liftA2 bottom");
    checkIO "native liftA2 default partial demand" (failsWith (boxFunctor ++ "instance Applicative Box where { pure = Box; (<*>) = panic \"ap bottom\" }\nmain = seq (liftA2 addInt (Box 1) :: Box Int -> Box Int) 7") "ap bottom");
    checkIO "native return default function demand" (failsWith (boxFunctor ++ "instance Applicative Box where { pure = panic \"pure bottom\"; (<*>) (Box f) (Box x) = Box (f x) }\ninstance Monad Box where { (>>=) (Box x) f = f x }\nmain = seq (return :: Int -> Box Int) 7") "pure bottom");
    checkIO "native sequencing default partial WHNF" (evaluatesInt (boxApplicative ++ "instance Monad Box where { (>>=) = panic \"bind bottom\" }\nmain = seq (((>>) (Box 1)) :: Box Int -> Box Int) 7") 7);
      putStrLn "shared frontend: checks passed"
    };

  checkFiles :: Int -> Int -> IO ();
  checkFiles i count = if i >= count then putStrLn "shared source files: grammar checks passed" else do {
    file <- getArg i;
    text <- readFile file;
    case P.parseModule file text of {
      Left error -> do { putErr (file ++ (": " ++ (error ++ "\n"))); exitWith 1 };
      Right _ -> checkFiles (i + 1) count
    }
  };
  -- The old flags and frozen driver use these same case actions. The
  -- grouped actions keep their existing source-sharing and exact banners.
  recoverFrontend :: IO () -> A.Test ();
  recoverFrontend action =
    A.Test (catchIOError (do { action; ioReturn (Right ()) }) (\error ->
      let { message = textFromChars (ioeGetErrorString error) } in
      if recursiveStartsWith "shared frontend failure: " message
      then ioReturn (Left (A.Failure message Nothing))
      else ioError error));
  frontendCase name label action =
    Case.test ("shared-frontend/" ++ name) label ["family:shared-frontend"] (recoverFrontend action);
  sharedTokenStackChecks = do {
    let {
      double n text = if n == 0 then text else double (n - 1) (text ++ text);
      text = double 15 "\"ok\"\n";
      valid input = Lexer.scanValidatedSharedTokens "tokens.hs" input;
      expected = "tokens.hs: malformed numeric token boundary"
    };
    check "many deferred token checks" (isRight (valid text));
    check "last deferred token diagnostic" (case valid (text ++ "42abc") of {
      Left err -> eqString err expected; Right _ -> False
    });
    check "raw token validation" (case Lexer.scanSourceTokens "tokens.hs" text of {
      Right (Lexer.Scanned tokens _) -> isRight (Lexer.validateSharedTokens "tokens.hs" tokens);
      Left _ -> False
    })
  };
  standard = [
    frontendCase "frontend" "parser, declarations and recursive inference" frontendChecks,
    frontendCase "shared-token-stack" "long deferred token checks and diagnostics" sharedTokenStackChecks,
    frontendCase "native-first" "first native semantics group" nativeFirst,
    frontendCase "native-second" "second native semantics group" nativeSecond
  ];
  frontendRegistry = append standard [
    frontendCase "call-stack-evidence" "managed call-stack lowering and source behavior"
      (do { CallStack.structuralChecks; CallStack.sourceChecks }),
    frontendCase "recursive-inference" "focused recursive inference" recursiveInferenceChecks,
    frontendCase "formatter" "formatter grammar"
      (do { formatterChecks; putStrLn "shared frontend: formatter checks passed" }),
    frontendCase "arrow-type-synonym" "partial (->) constructor and oversaturated higher-order type synonyms"
      (do { mlfArrowAndTypeSynonymChecks; putStrLn "shared frontend: arrow constructor and oversaturated type synonym checks passed" }),
    frontendCase "quantified-constraints" "quantified superclass dictionaries and outer qualified constraints"
      (do { mlfQuantifiedConstraintsChecks; putStrLn "shared frontend: quantified constraints checks passed" })
  ];
  argumentsFrom index count =
    if index >= count then ioReturn []
    else do {
      arg <- getArg index;
      rest <- argumentsFrom (index + 1) count;
      ioReturn (arg : rest)
    };
  -- Private subdivisions of the single frontend case. A part is complete
  -- only after its last action, even if an earlier check emitted a banner.
  frontendPart mode action = do {
    A.orExit (recoverFrontend action);
    putStrLn ("completed " ++ mode)
  };
  main :: IO ();
  main = do {
    count <- getArgCount;
    args <- argumentsFrom 0 count;
    case args of {
      [] -> mapM_ (\entry -> A.orExit (Case.action entry)) standard;
      mode : _ ->
        let {
          selects = startsRegistry mode;
          legacy = if recursiveStartsWith "--" mode then find (\entry -> eqString (Case.id entry)
            ("shared-frontend/" ++ (stringSlice mode 2 (stringLength mode - 2)))) frontendRegistry else Nothing
        } in
        if count == 1 && eqString mode "--frontend-grammar" then
          frontendPart mode (do { frontendGrammarChecks; frontendPassed })
        else if count == 1 && eqString mode "--frontend-programs" then
          frontendPart mode recursiveProgramChecks
        else if count == 1 && eqString mode "--frontend-declarations" then
          frontendPart mode recursiveDeclarationChecks
        else if selects then do {
          code <- Runner.run args frontendRegistry;
          if code == 0 then ioReturn () else exitWith code
        } else
          case legacy of {
            Just entry -> A.orExit (Case.action entry);
            Nothing -> checkFiles 0 count
          }
    }
  };
  startsRegistry mode =
    elem eqString mode ["--list", "--exact", "--filter", "--tag", "--group", "--format", "--report"]
}
