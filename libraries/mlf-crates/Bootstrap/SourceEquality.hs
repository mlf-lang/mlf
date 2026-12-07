-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.SourceEquality where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import qualified Bootstrap.IndexVec as V;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Primitive as P;
  eqSourceString :: SourceString -> SourceString -> Bool;
  eqSourceString a b = case a of {
    ScalarString x -> case b of { ScalarString y -> eqString x y; _ -> False };
    CharString x -> case b of { CharString y -> L.eqList eqInt x y; _ -> False }
  };
  eqBool :: Bool -> Bool -> Bool;
  eqBool a b = if a then b else L.not b;
  eqTriple :: forall a b c. (a -> a -> Bool) ->
                            (b -> b -> Bool) ->
                            (c -> c -> Bool) -> (,,) a b c -> (,,) a b c -> Bool;
  eqTriple ea eb ec ((,,) a b c) ((,,) x y z) = (ea a x && (eb b y && ec c z));
  eqField :: Field -> Field -> Bool;
  eqField a b =
    case a of {
      Parameter x0 ->
        case b of {
          Parameter y0 -> eqString x0 y0;
          _ -> False
        };
      Function x0 x1 ->
        case b of {
          Function y0 y1 -> (eqField x0 y0 && eqField x1 y1);
          _ -> False
        };
      Applied x0 x1 ->
        case b of {
          Applied y0 y1 -> (eqString x0 y0 && L.eqList eqField x1 y1);
          _ -> False
        };
      Application x0 x1 ->
        case b of {
          Application y0 y1 -> (eqField x0 y0 && eqField x1 y1);
          _ -> False
        };
      Quantified x0 x1 x2 ->
        case b of {
          Quantified y0 y1 y2 -> (eqString x0 y0 && (L.eqKind x1 y1 && eqField x2 y2));
          _ -> False
        }
    };
  eqConstructorDecl :: ConstructorDecl -> ConstructorDecl -> Bool;
  eqConstructorDecl a b =
    case a of {
      ConstructorDecl x0 x1 ->
        case b of {
          ConstructorDecl y0 y1 -> (eqString x0 y0 && L.eqList eqField x1 y1)
        }
    };
  eqDataDecl :: DataDecl -> DataDecl -> Bool;
  eqDataDecl a b =
    case a of {
      DataDecl x0 x1 x2 ->
        case b of {
          DataDecl y0 y1 y2 ->
            (eqString x0 y0 && (L.eqList eqString x1 y1 && L.eqList eqConstructorDecl x2 y2));
          _ -> False
        };
      DataDeclK x0 x1 x2 ->
        case b of {
          DataDeclK y0 y1 y2 ->
            (eqString x0 y0 &&
             (L.eqList (L.eqPair eqString L.eqKind) x1 y1 && L.eqList eqConstructorDecl x2 y2));
          _ -> False
        }
    };
  eqSType :: SType -> SType -> Bool;
  eqSType a b =
    case a of {
      STVar x0 ->
        case b of {
          STVar y0 -> eqString x0 y0;
          _ -> False
        };
      SBottom ->
        case b of {
          SBottom -> True;
          _ -> False
        };
      SBottomKind x0 ->
        case b of {
          SBottomKind y0 -> L.eqKind x0 y0;
          _ -> False
        };
      SArrow x0 x1 ->
        case b of {
          SArrow y0 y1 -> (eqSType x0 y0 && eqSType x1 y1);
          _ -> False
        };
      SCon x0 x1 ->
        case b of {
          SCon y0 y1 -> (eqString x0 y0 && L.eqList eqSType x1 y1);
          _ -> False
        };
      STypeApp x0 x1 ->
        case b of {
          STypeApp y0 y1 -> (eqSType x0 y0 && eqSType x1 y1);
          _ -> False
        };
      SForall x0 x1 x2 x3 ->
        case b of {
          SForall y0 y1 y2 y3 ->
            (L.eqFlag x0 y0 && (eqString x1 y1 && (eqSType x2 y2 && eqSType x3 y3)));
          _ -> False
        };
      SQualified x0 x1 ->
        case b of {
          SQualified y0 y1 -> (L.eqList eqSPredicate x0 y0 && eqSType x1 y1);
          _ -> False
        }
    };
  eqSAnnotation :: SAnnotation -> SAnnotation -> Bool;
  eqSAnnotation a b =
    case a of {
      SAnnotation x0 x1 ->
        case b of {
          SAnnotation y0 y1 -> (L.eqList eqString x0 y0 && eqSType x1 y1)
        }
    };
  eqRecursiveMode :: RecursiveMode -> RecursiveMode -> Bool;
  eqRecursiveMode a b =
    case a of {
      InferRecursive ->
        case b of {
          InferRecursive -> True;
          _ -> False
        };
      CheckRecursive annotation ->
        case b of {
          CheckRecursive other -> eqSAnnotation annotation other;
          _ -> False
        }
    };
  eqBinder :: Binder -> Binder -> Bool;
  eqBinder (Binder i h1) (Binder j h2) = eqInt (V.toInt i) (V.toInt j) && eqString h1 h2;
  eqTermRefExact :: TermRef -> TermRef -> Bool;
  eqTermRefExact a b = case (,) a b of {
    (,) (LocalRef x) (LocalRef y) -> eqBinder x y;
    (,) (LexicalRef x) (LexicalRef y) -> eqString x y;
    (,) (DeclRef i x) (DeclRef j y) -> eqInt (V.toInt i) (V.toInt j) && eqString x y;
    _ -> False
  };
  eqScopeOwner :: ScopeOwner -> ScopeOwner -> Bool;
  eqScopeOwner = sameScopeOwner;
  eqCandidateEnvironment :: CandidateEnvironment -> CandidateEnvironment -> Bool;
  eqCandidateEnvironment (CandidateEnvironment o1 r1) (CandidateEnvironment o2 r2) =
    eqScopeOwner o1 o2 && L.eqList (L.eqPair eqEvidenceRole eqTermRefExact) r1 r2;
  eqSExpr :: SExpr -> SExpr -> Bool;
  eqSExpr = eqSExprWith eqDouble;
  -- Encoding equivalence preserves IEEE payloads and the sign of zero.
  eqSExprBits :: SExpr -> SExpr -> Bool;
  eqSExprBits = eqSExprWith (\a b -> eqInt (doubleToBits a) (doubleToBits b));
  -- Prepared-key memo equivalence matches CrateQuery's exact structural encoding.
  eqPreparedSExprBits :: SExpr -> SExpr -> Bool;
  eqPreparedSExprBits = eqSExprBits;
  eqSExprWith :: (Double -> Double -> Bool) -> SExpr -> SExpr -> Bool;
  eqSExprWith doubles a b = let {
    same = eqSExprWith doubles
  } in
    case a of {
      SLocalLambda b1 ann1 body1 -> case b of {
        SLocalLambda b2 ann2 body2 -> eqBinder b1 b2 && L.eqMaybe eqSAnnotation ann1 ann2 && same body1 body2;
        _ -> False
      };
      SLocalLet b1 rhs1 body1 -> case b of {
        SLocalLet b2 rhs2 body2 -> eqBinder b1 b2 && same rhs1 rhs2 && same body1 body2;
        _ -> False
      };
      SLocalRec defs1 body1 -> case b of {
        SLocalRec defs2 body2 -> L.eqList (eqTriple eqBinder eqRecursiveMode same) defs1 defs2 && same body1 body2;
        _ -> False
      };
      SLocalUse b1 -> case b of {
        SLocalUse b2 -> eqBinder b1 b2;
        _ -> False
      };
      SGlobal i n -> case b of {
        SGlobal j m -> eqInt (V.toInt i) (V.toInt j) && eqString n m;
        _ -> False
      };
      SDeclScope slots term -> case b of {
        SDeclScope slots2 term2 -> L.eqList (\i j -> eqInt (V.toInt i) (V.toInt j)) slots slots2 && same term term2;
        _ -> False
      };
      SGivenScope names body -> case b of {
        SGivenScope others inner -> L.eqList eqString names others && same body inner;
        _ -> False
      };
      SWantedScope n env -> case b of {
        SWantedScope m env2 -> eqString n m && eqCandidateEnvironment env env2;
        _ -> False
      };
      SWantedRefs n candidates -> case b of {
        SWantedRefs m others -> eqString n m && L.eqList (L.eqPair eqEvidenceRole eqTermRefExact) candidates others;
        _ -> False
      };
      SVar x0 ->
        case b of {
          SVar y0 -> eqString x0 y0;
          _ -> False
        };
      SConstructor x0 ->
        case b of {
          SConstructor y0 -> eqString x0 y0;
          _ -> False
        };
      SLam x0 x1 x2 ->
        case b of {
          SLam y0 y1 y2 -> (eqString x0 y0 && (L.eqMaybe eqSAnnotation x1 y1 && same x2 y2));
          _ -> False
        };
      SBindDictionaries names body -> case b of {
        SBindDictionaries others inner -> L.eqList eqString names others && same body inner;
        _ -> False
      };
      SApp x0 x1 ->
        case b of {
          SApp y0 y1 -> (same x0 y0 && same x1 y1);
          _ -> False
        };
      SApplyDictionaries f names -> case b of {
        SApplyDictionaries g others -> eqTermRefExact f g && L.eqList eqString names others;
        _ -> False
      };
      SLet x0 x1 x2 ->
        case b of {
          SLet y0 y1 y2 -> (eqString x0 y0 && (same x1 y1 && same x2 y2));
          _ -> False
        };
      SAnn x0 x1 ->
        case b of {
          SAnn y0 y1 -> (same x0 y0 && eqSAnnotation x1 y1);
          _ -> False
        };
      SSignature x0 x1 ->
        case b of {
          SSignature y0 y1 -> (same x0 y0 && eqSAnnotation x1 y1);
          _ -> False
        };
      SIntLit x0 ->
        case b of {
          SIntLit y0 -> eqInt x0 y0;
          _ -> False
        };
      SDoubleLit x0 ->
        case b of {
          SDoubleLit y0 -> doubles x0 y0;
          _ -> False
        };
      SBoolLit x0 ->
        case b of {
          SBoolLit y0 -> eqBool x0 y0;
          _ -> False
        };
      SStringLit x0 ->
        case b of {
          SStringLit y0 -> eqString x0 y0;
          _ -> False
        };
      SPrimitive x0 ->
        case b of {
          SPrimitive y0 -> P.eqPrimitive x0 y0;
          _ -> False
        };
      SCase x0 x1 ->
        case b of {
          SCase y0 y1 -> (same x0 y0 && L.eqList (eqSAlternativeWith same) x1 y1);
          _ -> False
        };
      SSourceDefinition body ->
        case b of {
          SSourceDefinition body2 -> same body body2;
          _ -> False
        };
      SCallSite label span body ->
        case b of {
          SCallSite label2 span2 body2 ->
            (eqString label label2 && (eqSourceSpan span span2 && same body body2));
          _ -> False
        };
      SSharedBind pattern action continuation bindMethod failure ->
        case b of {
          SSharedBind pattern2 action2 continuation2 bindMethod2 failure2 ->
            (eqSPattern pattern pattern2 && (same action action2 &&
             (same continuation continuation2 && (same bindMethod bindMethod2 &&
              same failure failure2))));
          _ -> False
        };
      SDo x0 x1 ->
        case b of {
          SDo y0 y1 -> (L.eqList (eqSStatementWith same) x0 y0 && same x1 y1);
          _ -> False
        };
      SEquations x0 ->
        case b of {
          SEquations y0 -> L.eqList (L.eqPair (L.eqList eqSPattern) same) x0 y0;
          _ -> False
        };
      SLetRec x0 x1 ->
        case b of {
          SLetRec y0 y1 ->
            (L.eqList (eqTriple eqString eqRecursiveMode same) x0 y0 && same x1 y1);
          _ -> False
        };
      SWanted x0 x1 ->
        case b of {
          SWanted y0 y1 -> (eqString x0 y0 && L.eqList (L.eqPair eqEvidenceRole eqString) x1 y1);
          _ -> False
        };
      SChecked x0 x1 ->
        case b of {
          SChecked y0 y1 -> (eqSType x0 y0 && same x1 y1);
          _ -> False
        };
      SInfixChain x0 x1 ->
        case b of {
          SInfixChain y0 y1 -> (same x0 y0 && L.eqList (L.eqPair eqSInfixItem same) x1 y1);
          _ -> False
        };
      SLeftSection x0 x1 ->
        case b of {
          SLeftSection y0 y1 -> (same x0 y0 && eqSInfixItem x1 y1);
          _ -> False
        };
      SRightSection x0 x1 ->
        case b of {
          SRightSection y0 y1 -> (eqSInfixItem x0 y0 && same x1 y1);
          _ -> False
        };
      SUnaryNeg x0 ->
        case b of {
          SUnaryNeg y0 -> same x0 y0;
          _ -> False
        };
      SRecordConstruct x0 x1 ->
        case b of {
          SRecordConstruct y0 y1 -> (eqString x0 y0 && L.eqList (L.eqPair eqString same) x1 y1);
          _ -> False
        };
      SRecordUpdate x0 x1 ->
        case b of {
          SRecordUpdate y0 y1 -> (same x0 y0 && L.eqList (L.eqPair eqString same) x1 y1);
          _ -> False
        };
      SGuard x0 x1 x2 ->
        case b of {
          SGuard y0 y1 y2 -> (same x0 y0 && (same x1 y1 && same x2 y2));
          _ -> False
        };
      SGuardFail ->
        case b of {
          SGuardFail -> True;
          _ -> False
        };
      SFixityScope x0 x1 ->
        case b of {
          SFixityScope y0 y1 -> (L.eqList eqFixityDecl x0 y0 && same x1 y1);
          _ -> False
        }
    };
  eqFixity :: Fixity -> Fixity -> Bool;
  eqFixity a b = case a of {
    InfixLeft x -> case b of { InfixLeft y -> eqInt x y; _ -> False };
    InfixRight x -> case b of { InfixRight y -> eqInt x y; _ -> False };
    InfixNone x -> case b of { InfixNone y -> eqInt x y; _ -> False }
  };
  eqTypeSynonymDecl :: TypeSynonymDecl -> TypeSynonymDecl -> Bool;
  eqTypeSynonymDecl (TypeSynonymDecl n1 p1 t1) (TypeSynonymDecl n2 p2 t2) =
    eqString n1 n2 && L.eqList (L.eqPair eqString L.eqKind) p1 p2 && eqSType t1 t2;
  eqSInfixItem :: SInfixItem -> SInfixItem -> Bool;
  eqSInfixItem (SInfixItem n1 c1 s1) (SInfixItem n2 c2 s2) =
    eqString n1 n2 && eqBool c1 c2 && L.eqMaybe eqSourceSpan s1 s2;
  eqFixityDecl :: FixityDecl -> FixityDecl -> Bool;
  eqFixityDecl (FixityDecl f1 os1) (FixityDecl f2 os2) =
    eqFixity f1 f2 && L.eqList eqString os1 os2;
  eqRecordFieldDecl :: RecordFieldDecl -> RecordFieldDecl -> Bool;
  eqRecordFieldDecl (RecordFieldDecl t1 c1 fs1) (RecordFieldDecl t2 c2 fs2) =
    eqString t1 t2 && eqString c1 c2 && L.eqList eqString fs1 fs2;
  eqSourceFrontendDeclsWith :: (SExpr -> SExpr -> Bool) -> SourceFrontendDecls -> SourceFrontendDecls -> Bool;
  eqSourceFrontendDeclsWith exprEqual (SourceFrontendDecls a1 b1 c1 d1 e1 f1) (SourceFrontendDecls a2 b2 c2 d2 e2 f2) =
    L.eqList eqFixityDecl a1 a2 &&
    L.eqList eqTypeSynonymDecl b1 b2 &&
    L.eqList (L.eqPair eqString eqString) c1 c2 &&
    L.eqList (L.eqPair eqString (L.eqList eqBool)) d1 d2 &&
    L.eqList eqRecordFieldDecl e1 e2 &&
    L.eqList (eqTriple eqString eqString exprEqual) f1 f2;
  eqSPattern :: SPattern -> SPattern -> Bool;
  eqSPattern = eqSPatternBy eqTermRefExact;
  eqSPatternBy :: (TermRef -> TermRef -> Bool) -> SPattern -> SPattern -> Bool;
  eqSPatternBy hook a b = let { nested = eqSPatternBy hook } in
    case a of {
      SLocalAsPattern (Binder i hint) inner -> case b of {
        SLocalAsPattern (Binder j other) pattern -> eqInt (V.toInt i) (V.toInt j) && eqString hint other && nested inner pattern;
        _ -> False
      };
      SLocalAnnotatedPattern (Binder i hint) ann -> case b of {
        SLocalAnnotatedPattern (Binder j other) otherAnn -> eqInt (V.toInt i) (V.toInt j) && eqString hint other && eqSAnnotation ann otherAnn;
        _ -> False
      };
      SLocalVariablePattern (Binder i hint) -> case b of {
        SLocalVariablePattern (Binder j other) -> eqInt (V.toInt i) (V.toInt j) && eqString hint other;
        _ -> False
      };
      SLocalConstructorPattern tag fields -> case b of {
        SLocalConstructorPattern other values -> let {
          same (Binder i hint) (Binder j label) = eqInt (V.toInt i) (V.toInt j) && eqString hint label
        } in eqString tag other && L.eqList (L.eqMaybe same) fields values;
        _ -> False
      };
      SConstructorPattern x0 x1 ->
        case b of {
          SConstructorPattern y0 y1 -> (eqString x0 y0 && L.eqList (L.eqMaybe eqString) x1 y1);
          _ -> False
        };
      SDefaultPattern x0 ->
        case b of {
          SDefaultPattern y0 -> L.eqMaybe eqString x0 y0;
          _ -> False
        };
      SNestedPattern x0 x1 ->
        case b of {
          SNestedPattern y0 y1 -> (eqString x0 y0 && L.eqList nested x1 y1);
          _ -> False
        };
      SAnnotatedPattern x0 x1 ->
        case b of {
          SAnnotatedPattern y0 y1 -> (eqString x0 y0 && eqSAnnotation x1 y1);
          _ -> False
        };
      SIntPattern x0 ->
        case b of {
          SIntPattern y0 -> eqInt x0 y0;
          _ -> False
        };
      SStringPattern x0 ->
        case b of {
          SStringPattern y0 -> eqString x0 y0;
          _ -> False
        };
      SIndexedStringPattern text eq from -> case b of {
        SIndexedStringPattern other eq2 from2 -> eqSourceString text other && hook eq eq2 && hook from from2;
        _ -> False
      };
      SOverloadedStringPattern x0 x1 x2 ->
        case b of {
          SOverloadedStringPattern y0 y1 y2 ->
            (eqSourceString x0 y0 && (eqString x1 y1 && eqString x2 y2));
          _ -> False
        };
      SAsPattern n pattern ->
        case b of {
          SAsPattern n2 pattern2 -> (eqString n n2 && nested pattern pattern2);
          _ -> False
        };
      SLazyPattern pattern ->
        case b of { SLazyPattern pattern2 -> nested pattern pattern2; _ -> False };
      SBoolPattern x0 ->
        case b of {
          SBoolPattern y0 -> eqBool x0 y0;
          _ -> False
        };
      SInfixPatternChain x0 x1 ->
        case b of {
          SInfixPatternChain y0 y1 -> (nested x0 y0 && L.eqList (L.eqPair eqString nested) x1 y1);
          _ -> False
        };
      SRecordPattern x0 x1 ->
        case b of {
          SRecordPattern y0 y1 -> (eqString x0 y0 && L.eqList (L.eqPair eqString nested) x1 y1);
          _ -> False
        }
    };
  eqSAlternative :: SAlternative -> SAlternative -> Bool;
  eqSAlternative = eqSAlternativeWith eqSExpr;
  eqSAlternativeWith :: (SExpr -> SExpr -> Bool) -> SAlternative -> SAlternative -> Bool;
  eqSAlternativeWith = eqSAlternativeBy eqSPattern;
  eqSAlternativeBy :: (SPattern -> SPattern -> Bool) -> (SExpr -> SExpr -> Bool) -> SAlternative -> SAlternative -> Bool;
  eqSAlternativeBy patternEqual same a b =
    case a of {
      SAlternative x0 x1 ->
        case b of {
          SAlternative y0 y1 -> (patternEqual x0 y0 && same x1 y1)
        }
    };
  eqSStatement :: SStatement -> SStatement -> Bool;
  eqSStatement = eqSStatementWith eqSExpr;
  eqSStatementWith :: (SExpr -> SExpr -> Bool) -> SStatement -> SStatement -> Bool;
  eqSStatementWith = eqSStatementBy eqSPattern;
  eqSStatementBy :: (SPattern -> SPattern -> Bool) -> (SExpr -> SExpr -> Bool) -> SStatement -> SStatement -> Bool;
  eqSStatementBy patternEqual same a b =
    case a of {
      SDoBind x0 x1 ->
        case b of {
          SDoBind y0 y1 -> (patternEqual x0 y0 && same x1 y1);
          _ -> False
        };
      SDoThen x0 ->
        case b of {
          SDoThen y0 -> same x0 y0;
          _ -> False
        };
      SDoLet x0 x1 x2 ->
        case b of {
          SDoLet y0 y1 y2 -> (eqString x0 y0 && (L.eqMaybe eqSAnnotation x1 y1 && same x2 y2));
          _ -> False
        };
      SDoLetRec x0 ->
        case b of {
          SDoLetRec y0 -> L.eqList (eqTriple eqString eqRecursiveMode same) x0 y0;
          _ -> False
        }
    };
  eqSPredicate :: SPredicate -> SPredicate -> Bool;
  eqSPredicate a b =
    case a of {
      SPredicate x0 x1 ->
        case b of {
          SPredicate y0 y1 -> (eqString x0 y0 && L.eqList eqSType x1 y1)
        }
    };
  eqSClassDecl :: SClassDecl -> SClassDecl -> Bool;
  eqSClassDecl a b =
    case a of {
      SClassDecl x0 x1 x2 x3 ->
        case b of {
          SClassDecl y0 y1 y2 y3 ->
            (eqString x0 y0 &&
             (L.eqList (L.eqPair eqString L.eqKind) x1 y1 &&
              (L.eqList eqSPredicate x2 y2 && L.eqList (L.eqPair eqString eqSType) x3 y3)))
        }
    };
  eqSInstanceDecl :: SInstanceDecl -> SInstanceDecl -> Bool;
  eqSInstanceDecl = eqSInstanceDeclWith eqSExpr;
  eqSInstanceDeclBits :: SInstanceDecl -> SInstanceDecl -> Bool;
  eqSInstanceDeclBits = eqSInstanceDeclWith eqSExprBits;
  eqSInstanceDeclWith :: (SExpr -> SExpr -> Bool) -> SInstanceDecl -> SInstanceDecl -> Bool;
  eqSInstanceDeclWith exprEqual a b =
    case a of {
      SInstanceDecl x0 x1 x2 x3 x4 ->
        case b of {
          SInstanceDecl y0 y1 y2 y3 y4 ->
            (L.eqList (L.eqPair eqString L.eqKind) x0 y0 &&
             (L.eqList eqSPredicate x1 y1 &&
              (eqString x2 y2 &&
               (L.eqList eqSType x3 y3 && L.eqList (L.eqPair eqString exprEqual) x4 y4))))
        }
    };
  eqEvidenceRole :: EvidenceRole -> EvidenceRole -> Bool;
  eqEvidenceRole a b =
    case a of {
      GivenEvidence ->
        case b of {
          GivenEvidence -> True;
          _ -> False
        };
      SuperclassEvidence ->
        case b of {
          SuperclassEvidence -> True;
          _ -> False
        };
      InstanceEvidence ->
        case b of {
          InstanceEvidence -> True;
          _ -> False
        }
    };
  eqSProgram :: SProgram -> SProgram -> Bool;
  eqSProgram = eqSProgramWith eqSExpr;
  eqSProgramBits :: SProgram -> SProgram -> Bool;
  eqSProgramBits = eqSProgramWith eqSExprBits;
  eqSProgramWith :: (SExpr -> SExpr -> Bool) -> SProgram -> SProgram -> Bool;
  eqSProgramWith exprEqual a b =
    case a of {
      SProgram x0 x1 ->
        case b of {
          SProgram y0 y1 -> (L.eqList eqDataDecl x0 y0 && exprEqual x1 y1);
          _ -> False
        };
      SClassProgram x0 x1 x2 x3 ->
        case b of {
          SClassProgram y0 y1 y2 y3 ->
            (L.eqList eqDataDecl x0 y0 &&
             (L.eqList eqSClassDecl x1 y1 && (L.eqList (eqSInstanceDeclWith exprEqual) x2 y2 && exprEqual x3 y3)));
          _ -> False
        }
    };
  eqSourceModule :: SourceModule -> SourceModule -> Bool;
  eqSourceModule = eqSourceModuleWith eqSExpr;
  eqSourceModuleBits :: SourceModule -> SourceModule -> Bool;
  eqSourceModuleBits = eqSourceModuleWith eqSExprBits;
  eqSourceModuleWith :: (SExpr -> SExpr -> Bool) -> SourceModule -> SourceModule -> Bool;
  eqSourceModuleWith exprEqual a b =
    case a of {
      SourceModule x0 x1 x2 x3 x4 x5 x6 x7 x8 x9 x10 ->
        case b of {
          SourceModule y0 y1 y2 y3 y4 y5 y6 y7 y8 y9 y10 ->
            (eqString x0 y0 &&
             (L.eqMaybe eqString x1 y1 &&
              (L.eqMaybe (L.eqList eqExport) x2 y2 &&
               (L.eqList eqImport x3 y3 &&
                (L.eqList eqDataDecl x4 y4 &&
                 (L.eqList eqSClassDecl x5 y5 &&
                  (L.eqList (eqSInstanceDeclWith exprEqual) x6 y6 &&
                   (L.eqList (eqTriple eqString (L.eqMaybe eqSAnnotation) exprEqual) x7 y7 &&
                    (L.eqMaybe exprEqual x8 y8 &&
                     (eqSourceSyntax x9 y9 && eqSourceFrontendDeclsWith exprEqual x10 y10))))))))))
        }
    };
  eqImport :: Import -> Import -> Bool;
  eqImport a b =
    case a of {
      Import x0 x1 x2 x3 ->
        case b of {
          Import y0 y1 y2 y3 ->
            (eqString x0 y0 && (eqBool x1 y1 && (L.eqMaybe eqString x2 y2 && eqSelection x3 y3)))
        }
    };
  eqSelection :: Selection -> Selection -> Bool;
  eqSelection a b =
    case a of {
      Everything ->
        case b of {
          Everything -> True;
          _ -> False
        };
      Only x0 ->
        case b of {
          Only y0 -> L.eqList eqExport x0 y0;
          _ -> False
        };
      Hiding x0 ->
        case b of {
          Hiding y0 -> L.eqList eqExport x0 y0;
          _ -> False
        }
    };
  eqExport :: Export -> Export -> Bool;
  eqExport a b =
    case a of {
      ExportValue x0 ->
        case b of {
          ExportValue y0 -> eqString x0 y0;
          _ -> False
        };
      ExportType x0 x1 ->
        case b of {
          ExportType y0 y1 -> (eqString x0 y0 && eqMembers x1 y1);
          _ -> False
        };
      ExportModule x0 ->
        case b of {
          ExportModule y0 -> eqString x0 y0;
          _ -> False
        }
    };
  eqMembers :: Members -> Members -> Bool;
  eqMembers a b =
    case a of {
      Abstract ->
        case b of {
          Abstract -> True;
          _ -> False
        };
      AllMembers ->
        case b of {
          AllMembers -> True;
          _ -> False
        };
      Members x0 ->
        case b of {
          Members y0 -> L.eqList eqString x0 y0;
          _ -> False
        }
    };
  eqPreludeMode :: PreludeMode -> PreludeMode -> Bool;
  eqPreludeMode a b =
    case a of {
      ImplicitPrelude ->
        case b of {
          ImplicitPrelude -> True;
          _ -> False
        };
      NoImplicitPrelude ->
        case b of {
          NoImplicitPrelude -> True;
          _ -> False
        }
    };
  eqType :: SType -> SType -> Bool;
  eqType a b = eqSType a b;
  eqAnnotation :: SAnnotation -> SAnnotation -> Bool;
  eqAnnotation a b = eqSAnnotation a b;
  eqPattern :: SPattern -> SPattern -> Bool;
  eqPattern a b = eqSPattern a b;
  eqExpr :: SExpr -> SExpr -> Bool;
  eqExpr a b = eqSExpr a b;
  eqSourceSpan :: SourceSpan -> SourceSpan -> Bool;
  eqSourceSpan (SourceSpan p m f sl sc el ec) (SourceSpan p2 m2 f2 sl2 sc2 el2 ec2) =
    (eqString p p2 && (eqString m m2 && (eqString f f2 &&
      (eqInt sl sl2 && (eqInt sc sc2 && (eqInt el el2 && eqInt ec ec2))))));
  eqSourceSyntax :: SourceSyntax -> SourceSyntax -> Bool;
  eqSourceSyntax a b =
    case a of {
      LegacyEmlfV1 ->
        case b of {
          LegacyEmlfV1 -> True;
          _ -> False
        };
      MlfHaskellV1 -> case b of { MlfHaskellV1 -> True; _ -> False };
      MetadataSyntax ->
        case b of {
          MetadataSyntax -> True;
          _ -> False
        };
      SharedHaskellV1 ->
        case b of {
          SharedHaskellV1 -> True;
          _ -> False
        }
    }
}
