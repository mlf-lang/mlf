-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.X.Check where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import Bootstrap.Kind;
  import qualified Bootstrap.Std as L;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.IntMap as IM;
  import qualified Bootstrap.IndexVec as V;
  import qualified Bootstrap.Set as S;
  import qualified Bootstrap.Data as D;
  import qualified Bootstrap.Primitive as P;
  import qualified Bootstrap.X.Type as T;
  import qualified Bootstrap.X.Syntax as X;
  emptyEnv = XEnv M.empty M.empty;
  typeEnv (XEnv ts _) = ts;
  termEnv (XEnv _ es) = es;
  ensure :: Bool -> String -> Either String ();
  ensure condition message = if condition then Right () else Left message;
  wellFormed :: Map XTyVar XType -> XType -> Either String ();
  wellFormed env ty = wellFormedIn D.emptyDataEnv env ty;
  wellFormedIn :: DataEnv -> Map XTyVar XType -> XType -> Either String ();
  wellFormedIn ds env ty =
    do {
      k <- T.kindOf ds env ty;
      return ()
    };
  termType :: DataEnv -> Map XTyVar XType -> XType -> Either String ();
  termType ds env ty =
    do {
      k <- T.kindOf ds env ty;
      if eqKind k Star
      then Right ()
      else case ty of {
             XCon c args ->
               do {
                 D.checkArity ds c (L.length args);
                 Left "term type must have kind *"
               };
             _ -> Left "term type must have kind *"
           }
    };
  fresh :: Map XTyVar XType -> XTyVar -> Either String ();
  fresh env a =
    ensure (L.not (M.member T.compareTyVar a env))
      ("type binder already in scope: " ++ showInt (T.tyVarId a));
  checkComputation :: Map XTyVar XType -> XComputation -> XType -> Either String XType;
  checkComputation env p source = checkComputationIn D.emptyDataEnv env p source;
  checkComputationIn :: DataEnv -> Map XTyVar XType -> XComputation -> XType -> Either String XType;
  checkComputationIn ds env p source =
    do {
      validateTypeEnv ds env;
      checkComputationScoped ds env p source
    };
  checkComputationScoped :: DataEnv ->
                            Map XTyVar XType -> XComputation -> XType -> Either String XType;
  checkComputationScoped ds env p source =
    do {
      wellFormedIn ds env source;
      checkedComputationResult ds env p source
    };
  -- The source has passed kind checking in this exact environment. Each
  -- composition passes its checked result to the next computation.
  checkedComputationResult ds env p source = let {
    checkedResult = do {
      result <- computeResult ds env p source;
      wellFormedIn ds env result;
      Right result
    }
  } in case p of {
    XRefl -> Right source;
    -- Inst-Bot already checks the target kind against its bottom source.
    XBottom _ -> computeResult ds env p source;
    -- Substituting the admitted bound for its binder preserves the
    -- kind of the body. XElim performs the capture-avoiding substitution.
    XElim -> computeResult ds env p source;
    XInner inner -> case source of {
      XForall binder XBot body -> case inner of {
        XBottom argument -> do {
          termType ds env argument;
          -- The admitted binder and its new bound both have kind *.
          Right (XForall binder argument body)
        };
        _ -> checkedResult
      };
      _ -> checkedResult
    };
    XThen first second -> do {
      middle <- checkedComputationResult ds env first source;
      checkedComputationResult ds env second middle
    };
    _ -> checkedResult
  };
  computeResult :: DataEnv -> Map XTyVar XType -> XComputation -> XType -> Either String XType;
  computeResult ds env p source =
    case p of {
      XRefl -> Right source;
      XBottom t ->
        case source of {
          XBot ->
            do {
              termType ds env t;
              return t
            };
          XBotKind k ->
            do {
              actual <- T.kindOf ds env t;
              ensure (eqKind actual k) "Inst-Bot kind mismatch";
              return t
            };
          _ -> Left "Inst-Bot requires a bottom source"
        };
      XHyp a ->
        case M.lookup T.compareTyVar a env of {
          Just bound ->
            if T.alphaEq bound source then Right (XVar a) else Left "Inst-Hyp bound mismatch";
          Nothing -> Left "Inst-Hyp unbound variable"
        };
      XThen p1 p2 ->
        do {
          t <- checkComputationScoped ds env p1 source;
          checkComputationScoped ds env p2 t
        };
      XInner q ->
        case source of {
          XForall a bound body ->
            do {
              newBound <- checkComputationScoped ds env q bound;
              return (XForall a newBound body)
            };
          _ -> Left "Inst-Inner requires a forall source"
        };
      XOuter a q ->
        case source of {
          XForall b bound body ->
            do {
              fresh env a;
              ensure (T.equalTyVar a b || L.not (S.member T.compareTyVar a (T.freeVars body)))
                "Inst-Outer would capture a variable";
              result <-
                checkComputationScoped ds (M.insert T.compareTyVar a bound env) q
                  (T.substitute b (XVar a) body);
              return (XForall a bound result)
            };
          _ -> Left "Inst-Outer requires a forall source"
        };
      XElim ->
        case source of {
          XForall a bound body -> Right (T.substituteBound a bound body);
          _ -> Left "Inst-Elim requires a forall source"
        };
      XIntro a -> introduce ds env a XBot source;
      XIntroKind a k -> introduce ds env a (T.bottomKind k) source
    };
  introduce :: DataEnv -> Map XTyVar XType -> XTyVar -> XType -> XType -> Either String XType;
  introduce ds env a bound source =
    do {
      fresh env a;
      ensure (L.not (S.member T.compareTyVar a (T.freeVars source)))
        "Inst-Quant-Intro would capture a variable";
      return (XForall a bound source)
    };
  infer :: XEnv -> XTerm -> Either String XType;
  infer env term =
    case term of {
      XWithData declarations body ->
        do {
          ds <- D.validateDeclarations declarations;
          inferWithData ds env body
        };
      _ -> inferWithData D.emptyDataEnv env term
    };
  inferWithData :: DataEnv -> XEnv -> XTerm -> Either String XType;
  inferWithData ds env body = do {
    check <- checkerIn ds env;
    check body
  };
  -- Several independent proofs may have exactly the same complete scope.
  checkerIn :: DataEnv -> XEnv -> Either String (XTerm -> Either String XType);
  checkerIn ds env = do {
    validateTypeEnv ds (typeEnv env);
    L.mapM (termType ds (typeEnv env)) (M.elems (termEnv env));
    Right (inferIn ds env)
  };
  -- Lexical evidence precedes module evidence in the original binding list,
  -- so a duplicate name retains the later module type. When the base is
  -- valid, only surviving new types require validation. When it is invalid,
  -- the combined map preserves the original first-error order.
  checkerWithEarlierBindings ds base = let {
    checked = checkerIn ds base;
    types = typeEnv base;
    globals = termEnv base
  } in \earlier -> if M.null earlier then checked else let {
    env = XEnv types (M.union X.compareName globals earlier)
  } in case checked of {
    Left _ -> checkerIn ds env;
    Right _ -> do {
      L.mapM (\((,) n ty) -> if M.member X.compareName n globals then Right () else termType ds types ty)
        (M.toList earlier);
      Right (inferIn ds env)
    }
  };
  -- A successful check under an empty type scope certifies that all module
  -- term types are closed. Validate each new type scope and its surviving
  -- lexical bindings in the same order before checking evidence there.
  checkerWithModuleBindings ds globals = let {
    closed = checkerWithEarlierBindings ds (XEnv M.empty globals);
    certificate = closed M.empty
  } in \types -> if M.null types then closed else case certificate of {
    Left _ -> checkerWithEarlierBindings ds (XEnv types globals);
    Right _ -> let { valid = validateTypeEnv ds types } in \earlier -> do {
      valid;
      L.mapM (\((,) n ty) -> if M.member X.compareName n globals then Right () else termType ds types ty)
        (M.toList earlier);
      Right (inferIn ds (XEnv types (M.union X.compareName globals earlier)))
    }
  };
  -- With no type arguments a primitive's result depends only on its ABI
  -- identity. Share that instantiation across checks in every term scope.
  instantiateClosedPrimitive :: Primitive -> Either String XType;
  instantiateClosedPrimitive p = case P.primitiveSignature p of {
    (,) [] field -> T.instantiateField M.empty field;
    _ -> Left "primitive type argument arity mismatch"
  };
  closedPrimitiveTypes :: IntMap (Either String XType);
  closedPrimitiveTypes = IM.fromList (L.map (\p ->
    (,) (P.primitiveCode p) (closedPrimitiveType p)) P.allPrimitives);
  -- The primitive registry is in wire-code order. Compute each closed
  -- signature on first demand and index it directly on subsequent checks.
  closedPrimitiveType :: Primitive -> Either String XType;
  closedPrimitiveType = let {
    results :: V.IndexVec Primitive (Either String XType);
    results = V.fromList (L.map instantiateClosedPrimitive P.allPrimitives)
  } in \p -> V.at results (V.fromInt (P.primitiveCode p));
  inferIn :: DataEnv -> XEnv -> XTerm -> Either String XType;
  inferIn ds env term = inferApplications ds env (scopeApplications ds env) term;
  checkedLookup :: forall k a b. (k -> k -> Int) -> (k -> a -> b) -> Map k a -> k -> Maybe b;
  checkedLookup = M.lookupProjected;
  data VariableInstantiation = InstantiatedType XType |
    TypeApplications XType (String -> Maybe ((,) (Either String XType) (Either String VariableInstantiation)));
  instantiationType state = case state of {
    InstantiatedType ty -> ty;
    TypeApplications ty _ -> ty
  };
  scopeApplications ds env = let {
    types = typeEnv env;
    cached ty = let {
      check name _ = let {
        first = checkedComputationResult ds types (XInner (XBottom (XCon name []))) ty;
        eliminated = do {
          middle <- first;
          result <- checkedComputationResult ds types XElim middle;
          Right (cached result)
        }
      } in (,) first eliminated;
      primitive = checkedLookup compareString check D.primitiveKinds;
      named = case ds of { DataEnv _ _ declared -> checkedLookup compareString check declared };
      arguments name = case primitive name of { Nothing -> named name; found -> found }
    } in case ty of {
      XForall _ XBot _ -> TypeApplications ty arguments;
      _ -> InstantiatedType ty
    };
    scheme _ ty = (,) (wellFormedIn ds types ty) (cached ty)
  } in checkedLookup X.compareName scheme (termEnv env);
  -- Each completed type application has its own lazy table for the next
  -- argument. A composed proof checks its left side before examining its
  -- right side, including when the first side fails. Each table belongs to
  -- one variable, datatype environment and sequence of checked arguments.
  checkedVariableApplication ds env admitted origin proof = do {
    admitted;
    result <- variableInstantiation ds env origin proof;
    Right (instantiationType result)
  };
  variableInstantiation ds env state proof = let {
    ordinary source computation = fmap InstantiatedType (checkedComputationResult ds env computation source)
  } in case state of {
    InstantiatedType ty -> ordinary ty proof;
    TypeApplications ty arguments -> case proof of {
      XThen first following -> case first of {
        XThen _ _ -> do {
          next <- variableInstantiation ds env state first;
          variableInstantiation ds env next following
        };
        XInner (XBottom (XCon name [])) -> case arguments name of {
          Nothing -> ordinary ty proof;
          Just ((,) firstChecked eliminated) -> do {
            middle <- firstChecked;
            case following of { XElim -> eliminated; _ -> ordinary middle following }
          }
        };
        _ -> ordinary ty proof
      };
      _ -> ordinary ty proof
    }
  };
  -- For a constructor with no supplied type arguments, the declaration and
  -- result are fixed throughout this checking scope. Keep its ordinary checks
  -- and share the result selected by the exact constructor key.
  constructorApplication ds env name ((,) d ctor) = let {
    instantiate arguments = do {
      ensure (L.length arguments == L.length (D.datatypeParameters d))
        ("constructor type argument arity mismatch: " ++ name);
      actualKinds <- L.mapM (T.kindOf ds env) arguments;
      ensure (X.equalList eqKind actualKinds (L.map L.snd (D.datatypeBinders d)))
        "constructor type argument kind mismatch";
      let { parameters = M.fromList compareString (L.zip (D.datatypeParameters d) arguments) };
      fields <- L.mapM (T.instantiateField parameters) (D.constructorFields ctor);
      return (L.foldr XArrow (XCon (D.datatypeName d) arguments) fields)
    };
    bare = instantiate []
  } in \arguments -> case arguments of { [] -> bare; _ -> instantiate arguments };
  inferApplications ds env applications = let {
    constructors = case ds of { DataEnv _ cs _ ->
      checkedLookup compareString (constructorApplication ds (typeEnv env)) cs }
  } in inferWithConstructors ds env applications constructors;
  -- Instantiate the bottom and result binders of a direct application
  -- together. Keep closed arguments in a substitution table while walking
  -- the shared suffix. Only domain leaves and the final result are read.
  checkedApplicationSpine ds env infer expression = let {
    parts term pending = case term of {
      XApp (XTypeApp fn proof) arg -> case argument proof of {
        Just ((,) ty bound) -> parts fn ((:) ((,,) ty bound arg) pending);
        Nothing -> Nothing
      };
      XVarTerm name -> case pending of {
        [] -> Nothing;
        _ -> L.mapOptional (\scheme -> (,) scheme pending) (M.lookup X.compareName name (termEnv env))
      };
      _ -> Nothing
    };
    argument proof = case proof of {
      XThen (XInner (XBottom ty@(XCon _ []))) XElim -> Just ((,) ty False);
      XThen (XThen (XInner (XBottom ty@(XCon _ []))) XElim) XElim -> Just ((,) ty True);
      XThen (XInner (XBottom ty@(XCon _ []))) (XThen XElim XElim) -> Just ((,) ty True);
      _ -> Nothing
    }
  } in case parts expression [] of {
    Just ((,) scheme pending) -> checkApplicationRows ds env infer scheme pending;
    Nothing -> Right Nothing
  };
  checkApplicationRows ds env infer scheme rows = let {
    complete count pending = case pending of {
      [] -> count == 0;
      (:) ((,,) _ eliminate _) remaining ->
        count > 0 && eliminate == (count > 1) && complete (count - 1) remaining
    };
    -- In a closed projection every argument binds its own type. The
    -- selected argument is the only substitution needed by the result.
    project selected index result pending = case pending of {
      [] -> Right result;
      (:) ((,,) actual _ value) rest -> do {
        termType ds (typeEnv env) actual;
        input <- infer value;
        ensure (T.alphaEq actual input) "application type mismatch";
        project selected (index + 1) (if index == selected then Just actual else result) rest
      }
    };
    atom substitutions ty = case ty of {
      XVar a -> Just (M.findWithDefault T.compareTyVar ty a substitutions);
      XCon _ [] -> Just ty;
      _ -> Nothing
    };
    arrow binder ty = case (,) binder ty of {
      (,) False (XArrow domain range) -> Just ((,) domain range);
      (,) True (XForall r bound (XArrow domain (XVar selected))) -> let {
        independent = case domain of { XVar input -> L.not (T.equalTyVar r input); _ -> True }
      } in if T.equalTyVar r selected && independent then Just ((,) domain bound) else Nothing;
      _ -> Nothing
    };
    check substitutions ty pending = case pending of {
      [] -> Right (atom substitutions ty);
      (:) ((,,) actual bound value) rest -> case ty of {
        XForall a XBot body -> case arrow bound body of {
          Just ((,) domain range) -> let {
            current = M.insert T.compareTyVar a actual substitutions
          } in case atom current domain of {
            Nothing -> Right Nothing;
            Just expected -> do {
              termType ds (typeEnv env) actual;
              input <- infer value;
              ensure (T.alphaEq expected input) "application type mismatch";
              check current range rest
            }
          };
          Nothing -> Right Nothing
        };
        _ -> Right Nothing
      }
    };
    ordinary = do {
      wellFormedIn ds (typeEnv env) scheme;
      check M.empty scheme rows
    }
  } in case T.projectionTypeLayout scheme of {
    Just ((,) width selected) -> if complete width rows then project selected 0 Nothing rows else ordinary;
    Nothing -> ordinary
  };
  inferWithConstructors :: forall a. DataEnv -> XEnv ->
    (XName -> Maybe ((,) (Either String a) VariableInstantiation)) ->
    (String -> Maybe (([] XType) -> Either String XType)) ->
    XTerm -> Either String XType;
  inferWithConstructors ds env applications constructors term =
    case term of {
      XVarTerm x ->
        case M.lookup X.compareName x (termEnv env) of {
          Nothing -> Left ("unbound term variable " ++ X.nameHint x);
          Just t -> Right t
        };
      XAbs _ _ _ -> inferSpine ds env [] term;
      XApp f a -> let {
        infer = inferWithConstructors ds env applications constructors;
        ordinary = do {
          ft <- infer f;
          at <- infer a;
          case ft of {
            XArrow domain result ->
              if T.alphaEq domain at then Right result else Left "application type mismatch";
            _ -> Left "application of a non-function"
          }
        }
      } in case f of {
        XTypeApp _ _ -> do {
          checked <- checkedApplicationSpine ds env infer term;
          case checked of { Just result -> Right result; Nothing -> ordinary }
        };
        _ -> ordinary
      };
      XInstantiationSpine name rows -> case M.lookup X.compareName name (termEnv env) of {
        Nothing -> Left ("unbound term variable " ++ X.nameHint name);
        Just scheme -> do {
          ensure (L.all (\((,,) _ _ operand) -> X.plainSpineOperand operand) rows)
            "instantiation spine operand contains a proof";
          let { infer = inferWithConstructors ds env applications constructors };
          checked <- checkApplicationRows ds env infer scheme
            (L.map (\((,,) tag result operand) -> (,,) (XCon tag []) result operand) rows);
          case checked of {
            Just ty -> Right ty;
            Nothing -> infer (X.expandInstantiationSpine name rows)
          }
        }
      };
      XProjection rows selected -> do {
        let { binder ((,) names types) ((,,) n a result) = do {
          ensure (L.not (M.member X.compareName n names)) "term binder already in scope";
          fresh types a;
          let { domain = M.insert T.compareTyVar a XBot types };
          scope <- case result of {
            Nothing -> Right domain;
            Just r -> do { fresh domain r; Right (M.insert T.compareTyVar r XBot domain) }
          };
          Right ((,) (M.insert X.compareName n XBot names) scope)
        } };
        _ <- L.foldM binder ((,) (termEnv env) (typeEnv env)) rows;
        fmap L.fst (X.projectionParts rows selected)
      };
      XTypeAbs _ _ _ -> inferSpine ds env [] term;
      XTypeApp t p -> case t of {
        XVarTerm name -> case applications name of {
          Nothing -> Left ("unbound term variable " ++ X.nameHint name);
          Just ((,) valid choices) -> checkedVariableApplication ds (typeEnv env) valid choices p
        };
        _ -> do {
          source <- inferWithConstructors ds env applications constructors t;
          checkComputationScoped ds (typeEnv env) p source
        }
      };
      XLet _ _ _ -> inferSpine ds env [] term;
      XLetRec _ _ -> inferSpine ds env [] term;
      XIntTerm _ -> Right (XCon "Int" []);
      XDoubleTerm n ->
        do {
          ensure (andInt (doubleToBits n) 9218868437227405312 /= 9218868437227405312)
            "non-finite Double literal";
          return (XCon "Double" [])
        };
      XBoolTerm _ -> Right (XCon "Bool" []);
      XStringTerm text ->
        do {
          ensure (validScalars text 0) "invalid Unicode scalar in string literal";
          return (XCon "String" [])
        };
      XPrimitive p arguments ->
        case P.primitiveSignature p of {
          (,) parameters signature -> case arguments of {
            [] -> closedPrimitiveType p;
            _ -> do {
              ensure (L.length arguments == L.length parameters)
                "primitive type argument arity mismatch";
              actualKinds <- L.mapM (T.kindOf ds (typeEnv env)) arguments;
              ensure (X.equalList eqKind actualKinds (L.map L.snd parameters))
                "primitive type argument kind mismatch";
              T.instantiateField
                (M.fromList compareString (L.zip (L.map L.fst parameters) arguments))
                signature
            }
          }
        };
      XConstructor c arguments -> do {
        instantiate <- D.requireConstructor c (constructors c);
        instantiate arguments
      };
      XCase scrutinee result alternatives ->
        do {
          st <- inferWithConstructors ds env applications constructors scrutinee;
          termType ds (typeEnv env) result;
          owner <- D.checkAlternatives ds (L.map shape alternatives);
          parameters <- caseParameters ds st owner;
          L.mapM (checkAlternative ds env st result parameters) alternatives;
          return result
        };
      XWithData _ _ -> Left "data declarations must be at the outermost level"
    };
  inferLetBinding :: DataEnv -> XEnv -> XName -> XTerm -> Either String XType;
  inferLetBinding ds env name rhs = do {
    ensure (L.not (M.member X.compareName name (termEnv env))) "term binder already in scope";
    inferIn ds env rhs
  };
  data SpineFrame = ArrowFrame XType | ForallFrame XTyVar XType;
  wrapSpineFrames :: [] SpineFrame -> XType -> XType;
  wrapSpineFrames revFrames result = case revFrames of {
    [] -> result;
    (:) frame rest -> let { wrapped = case frame of {
      ArrowFrame arg -> XArrow arg result;
      ForallFrame a bound -> XForall a bound result
    } } in seq wrapped (wrapSpineFrames rest wrapped)
  };
  inferSpine :: DataEnv -> XEnv -> [] SpineFrame -> XTerm -> Either String XType;
  inferSpine ds env revFrames source = case source of {
    XAbs name ty body ->
      case termType ds (typeEnv env) ty of {
        Left err -> Left err;
        Right _ ->
          if M.member X.compareName name (termEnv env)
          then Left "term binder already in scope"
          else let {
            nextTerms = M.insert X.compareName name ty (termEnv env);
            nextFrames = (:) (ArrowFrame ty) revFrames
          } in seq nextTerms
            (inferSpine ds (XEnv (typeEnv env) nextTerms) nextFrames body)
      };
    XTypeAbs a bound body ->
      case fresh (typeEnv env) a of {
        Left err -> Left err;
        Right _ ->
          case wellFormedIn ds (typeEnv env) bound of {
            Left err -> Left err;
            Right _ -> let {
              nextTypes = M.insert T.compareTyVar a bound (typeEnv env);
              nextFrames = (:) (ForallFrame a bound) revFrames
            } in seq nextTypes
              (inferSpine ds (XEnv nextTypes (termEnv env)) nextFrames body)
          }
      };
    XLet x a b ->
      case inferLetBinding ds env x a of {
        Left err -> Left err;
        Right t -> let {
          nextTerms = M.insert X.compareName x t (termEnv env)
        } in seq nextTerms (inferSpine ds (XEnv (typeEnv env) nextTerms) revFrames b)
      };
    XLetRec bindings body ->
      case inferRecursiveScope ds env bindings of {
        Left err -> Left err;
        Right scope -> inferSpine ds scope revFrames body
      };
    _ ->
      case inferIn ds env source of {
        Left err -> Left err;
        Right ty -> case revFrames of {
          [] -> Right ty;
          _ -> let { wrapped = wrapSpineFrames revFrames ty } in seq wrapped (Right wrapped)
        }
      }
  };
  inferRecursiveScope :: DataEnv -> XEnv -> [] ((,,) XName XType XTerm) -> Either String XEnv;
  inferRecursiveScope ds env bindings =
    case bindings of {
      [] -> Right env;
      _ -> do {
        let { names = L.map bindingName bindings };
        ensure (uniqueNames names) "duplicate recursive binder";
        ensure (L.not (L.any (\n -> M.member X.compareName n (termEnv env)) names))
          "recursive binder already in scope";
        L.mapM (\b -> termType ds (typeEnv env) (bindingType b)) bindings;
        let { nextTerms = M.union X.compareName (M.fromList X.compareName (L.map bindingPair bindings)) (termEnv env) };
        let { scope = XEnv (typeEnv env) nextTerms };
        seq nextTerms (do {
          L.mapM (checkBinding ds scope) bindings;
          Right scope
        })
      }
    };
  -- Capture only the outer declaration spine during its independent check.
  -- RHS checks use inferIn, so their local bindings never become exports.
  -- Fragment-shape/closed-export requirements remain a separate result: an
  -- arbitrary valid closed term must not be rejected by Checked.check merely
  -- because it is not a linkable declaration fragment.
  -- Walk both outer spines with direct tail recursion (no Either.(>>=)) so
  -- arbitrarily deep checked declaration spines run in O(1) native stack.
  reverseAppendEntries :: [] ((,) XName XType) -> [] ((,) XName XType) -> [] ((,) XName XType);
  reverseAppendEntries entries rev = case entries of {
    [] -> rev;
    (:) entry rest -> reverseAppendEntries rest ((:) entry rev)
  };
  prependEntry :: XName -> XType ->
    Either String ([] ((,) XName XType)) -> Either String ([] ((,) XName XType));
  prependEntry name ty acc = case acc of {
    Left err -> Left err;
    Right rev ->
      if S.null (T.freeVars ty)
      then Right ((:) ((,) name ty) rev)
      else Left "inference binding has an open type"
  };
  prependReversedEntries :: [] ((,) XName XType) ->
    Either String ([] ((,) XName XType)) -> Either String ([] ((,) XName XType));
  prependReversedEntries entries acc = case acc of {
    Left err -> Left err;
    Right rev ->
      if L.all (\entry -> S.null (T.freeVars (L.snd entry))) entries
      then let { nextRev = reverseAppendEntries entries rev } in seq nextRev (Right nextRev)
      else Left "inference binding has an open type"
  };
  inferDeclarationSpineLoop :: DataEnv -> XEnv ->
    Either String ([] ((,) XName XType)) -> XTerm ->
    Either String ((,) XType (Either String ([] ((,) XName XType))));
  inferDeclarationSpineLoop ds env acc source = case source of {
    XLet name rhs body ->
      case inferLetBinding ds env name rhs of {
        Left err -> Left err;
        Right ty -> let {
          nextTerms = M.insert X.compareName name ty (termEnv env);
          nextAcc = prependEntry name ty acc
        } in seq nextTerms (seq nextAcc
          (inferDeclarationSpineLoop ds (XEnv (typeEnv env) nextTerms) nextAcc body))
      };
    XLetRec bindings body ->
      case inferRecursiveScope ds env bindings of {
        Left err -> Left err;
        Right scope ->
          case bindings of {
            [] -> inferDeclarationSpineLoop ds scope acc body;
            _ -> let {
              nextAcc = prependReversedEntries (L.map bindingPair bindings) acc
            } in seq nextAcc (inferDeclarationSpineLoop ds scope nextAcc body)
          }
      };
    _ ->
      case inferIn ds env source of {
        Left err -> Left err;
        Right ty -> let {
          inventory = case acc of {
            Left err -> Left err;
            Right rev -> case source of {
              XConstructor name [] -> if eqString name "()" then Right (L.reverse rev)
                else Left "invalid inference fragment: expected declarations ending in ()";
              _ -> Left "invalid inference fragment: expected declarations ending in ()"
            }
          }
        } in Right ((,) ty inventory)
      }
  };
  inferDeclarationSpine :: DataEnv -> XEnv -> XTerm ->
    Either String ((,) XType (Either String ([] ((,) XName XType))));
  inferDeclarationSpine ds env source = inferDeclarationSpineLoop ds env (Right []) source;
  wrapParameterTypes :: [] XType -> XType -> XType;
  wrapParameterTypes revParams result = case revParams of {
    [] -> result;
    (:) arg rest -> wrapParameterTypes rest (XArrow arg result)
  };
  inferParameterSpineLoop :: DataEnv -> XEnv -> [] XType -> XTerm ->
    Either String ((,) XType (Either String ([] ((,) XName XType))));
  inferParameterSpineLoop ds env revParams source = case source of {
    XAbs name ty body ->
      case termType ds (typeEnv env) ty of {
        Left err -> Left err;
        Right _ ->
          if M.member X.compareName name (termEnv env)
          then Left "term binder already in scope"
          else let {
            nextTerms = M.insert X.compareName name ty (termEnv env);
            nextParams = (:) ty revParams
          } in seq nextTerms
            (inferParameterSpineLoop ds (XEnv (typeEnv env) nextTerms) nextParams body)
      };
    _ ->
      case inferDeclarationSpine ds env source of {
        Left err -> Left err;
        Right ((,) ty inventory) -> Right ((,) (wrapParameterTypes revParams ty) inventory)
      }
  };
  inferParameterSpine :: DataEnv -> XEnv -> XTerm ->
    Either String ((,) XType (Either String ([] ((,) XName XType))));
  inferParameterSpine ds env source = inferParameterSpineLoop ds env [] source;
  checkClosedWithBindings :: XTerm ->
    Either String ((,) XType (Either String ([] ((,) XName XType))));
  checkClosedWithBindings source = case source of {
    XWithData declarations body -> do {
      ds <- D.validateDeclarations declarations;
      inferParameterSpine ds emptyEnv body
    };
    _ -> inferParameterSpine D.emptyDataEnv emptyEnv source
  };
  validScalars :: String -> Int -> Bool;
  validScalars text i =
    if (i >= stringLength text)
    then True
    else let {
           c = stringCodeAt text i
         } in
         (((c < 55296) || (c > 57343)) && validScalars text (i + 1));
  bindingName ((,,) n _ _) = n;
  bindingType ((,,) _ t _) = t;
  bindingPair ((,,) n t _) = (,) n t;
  uniqueNames :: [] XName -> Bool;
  uniqueNames ns = (L.length ns == S.size (S.fromList X.compareName ns));
  checkBinding :: DataEnv -> XEnv -> (,,) XName XType XTerm -> Either String ();
  checkBinding ds env ((,,) _ expected rhs) =
    do {
      actual <- inferIn ds env rhs;
      ensure (T.alphaEq expected actual) "recursive definition does not have its declared type"
    };
  shape (XAlternative (XConstructorPattern c ns) _) = (,) (Just c) (L.length ns);
  shape (XAlternative (XDefaultPattern _) _) = (,) Nothing 0;
  caseParameters :: DataEnv -> XType -> Maybe DataDecl -> Either String (Map String XType);
  caseParameters ds st Nothing = Right M.empty;
  caseParameters ds st (Just d) =
    case st of {
      XCon c args ->
        if eqString c (D.datatypeName d)
        then do {
               D.checkArity ds c (L.length args);
               return (M.fromList compareString (L.zip (D.datatypeParameters d) args))
             }
        else Left "case scrutinee has the wrong data type";
      _ -> Left "case scrutinee has the wrong data type"
    };
  checkAlternative :: DataEnv ->
                      XEnv ->
                      XType -> XType -> Map String XType -> XAlternative -> Either String ();
  checkAlternative ds env st result parameters (XAlternative pat body) =
    do {
      let {
        names = X.patternNames pat
      };
      ensure (uniqueNames names) "duplicate pattern variable";
      ensure (L.not (L.any (\n -> M.member X.compareName n (termEnv env)) names))
        "pattern binder already in scope";
      bindings <- patternBindings ds st parameters pat;
      bt <-
        inferIn ds
          (XEnv (typeEnv env)
             (M.union X.compareName (M.fromList X.compareName bindings) (termEnv env)))
          body;
      ensure (T.alphaEq bt result) "case alternative result type mismatch"
    };
  patternBindings :: DataEnv ->
                     XType ->
                     Map String XType -> XPattern -> Either String ([] ((,) XName XType));
  patternBindings ds st parameters (XDefaultPattern n) =
    Right (L.map (\x -> (,) x st) (L.maybeToList n));
  patternBindings ds st parameters (XConstructorPattern c ns) =
    do {
      boundValueShared2 <- D.lookupConstructor ds c;
      case boundValueShared2 of {
        (,) d ctor ->
          do {
            fields <- L.mapM (T.instantiateField parameters) (D.constructorFields ctor);
            return (L.concatMap namedBinding (L.zip ns fields))
          }
      }
    };
  namedBinding ((,) Nothing t) = [];
  namedBinding ((,) (Just n) t) = (:) ((,) n t) [];
  checkClosed :: XTerm -> Either String XType;
  checkClosed term = infer emptyEnv term;
  validateTypeEnv :: DataEnv -> Map XTyVar XType -> Either String ();
  validateTypeEnv ds env =
    do {
      L.mapM (visitTypeEnv ds env S.empty) (M.keys env);
      return ()
    };
  visitTypeEnv :: DataEnv -> Map XTyVar XType -> Set XTyVar -> XTyVar -> Either String ();
  visitTypeEnv ds env path a =
    if S.member T.compareTyVar a path
    then Left "cyclic type environment"
    else case M.lookup T.compareTyVar a env of {
           Nothing -> Left ("unbound variable in type environment: " ++ showInt (T.tyVarId a));
           Just bound ->
             do {
               wellFormedIn ds (M.delete T.compareTyVar a env) bound;
               L.mapM (visitTypeEnv ds env (S.insert T.compareTyVar a path))
                 (S.toList (T.freeVars bound));
               return ()
             }
         }
}
