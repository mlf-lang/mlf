-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.Desugar where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import Bootstrap.Std;
  import Bootstrap.Fresh;
  import qualified Bootstrap.Data as D;
  import qualified Bootstrap.IndexVec as V;
  import qualified Bootstrap.Set as Set;
  -- Named encodings need a capture-free projection. The original binder
  -- spelling is also the preferred spelling for its uses, even when the
  -- diagnostic hints carried on those uses differ.
  localUses :: Int -> SExpr -> [] ();
  localUses = localUsesWith True;
  localUsesWith :: Bool -> Int -> SExpr -> [] ();
  localUsesWith includeCandidates slot expression = let {
    shadows patterns = any (\(Binder i _) -> V.toInt i == slot) (concatMap equationBinders patterns);
    patternUses pat rest = case pat of {
      SIndexedStringPattern _ equal conv -> useRef equal (useRef conv rest);
      SLocalAsPattern _ inner -> patternUses inner rest;
      SAsPattern _ inner -> patternUses inner rest;
      SLazyPattern inner -> patternUses inner rest;
      SNestedPattern _ fields -> foldr patternUses rest fields;
      SInfixPatternChain first items -> patternUses first (foldr (\((,) _ p) -> patternUses p) rest items);
      SRecordPattern _ fields -> foldr (\((,) _ p) -> patternUses p) rest fields;
      _ -> rest
    };
    useRef ref rest = case ref of {
      LocalRef (Binder i _) -> if V.toInt i == slot then (:) () rest else rest;
      _ -> rest
    };
    candidates refs rest = if includeCandidates then foldr (\((,) _ ref) -> useRef ref) rest refs else rest;
    walk term rest = case term of {
      SLocalUse (Binder i _) -> if V.toInt i == slot then (:) () rest else rest;
      SLocalLambda (Binder i _) _ body -> if V.toInt i == slot then rest else walk body rest;
      SLocalLet (Binder i _) rhs body -> walk rhs (if V.toInt i == slot then rest else walk body rest);
      SLam _ _ body -> walk body rest;
      SLet _ rhs body -> walk rhs (walk body rest);
      SLetRec defs body -> foldr (\((,,) _ _ rhs) -> walk rhs) (walk body rest) defs;
      SSharedBind pattern action body method failure ->
        patternUses pattern (walk action (walk method (walk failure (if shadows [pattern] then rest else walk body rest))));
      SInfixChain first items -> walk first (foldr (\((,) _ rhs) -> walk rhs) rest items);
      SLeftSection e _ -> walk e rest;
      SRightSection _ e -> walk e rest;
      SUnaryNeg e -> walk e rest;
      SRecordConstruct _ fields -> foldr (\((,) _ e) -> walk e) rest fields;
      SRecordUpdate e fields -> walk e (foldr (\((,) _ v) -> walk v) rest fields);
      SGuard cond body fallback -> walk cond (walk body (walk fallback rest));
      SGuardFail -> rest;
      SFixityScope _ body -> walk body rest;
      SLocalRec defs body -> if any (\((,,) (Binder i _) _ _) -> V.toInt i == slot) defs then rest
        else foldr (\((,,) _ _ rhs) -> walk rhs) (walk body rest) defs;
      SCase subject arms -> walk subject (foldr (\(SAlternative pattern body) more ->
        patternUses pattern (if shadows [pattern] then more else walk body more)) rest arms);
      SEquations rows -> let {
        row ((,) patterns body) more = foldr patternUses (if shadows patterns then more else walk body more) patterns
      } in foldr row rest rows;
      SApp f x -> walk f (walk x rest);
      SAnn body _ -> walk body rest;
      SSignature body _ -> walk body rest;
      SChecked _ body -> walk body rest;
      SDeclScope _ body -> walk body rest;
      SGivenScope _ body -> walk body rest;
      SBindDictionaries _ body -> walk body rest;
      SApplyDictionaries ref _ -> useRef ref rest;
      SWantedRefs _ refs -> candidates refs rest;
      SWantedScope _ (CandidateEnvironment _ refs) -> candidates refs rest;
      SSourceDefinition body -> walk body rest;
      SCallSite _ _ body -> walk body rest;
      SDo statements body -> let {
        walkStatements remaining acc = case remaining of {
          [] -> walk body acc;
          (:) statement more -> case statement of {
            SDoBind pattern rhs -> patternUses pattern (walk rhs (if shadows [pattern] then acc else walkStatements more acc));
            SDoThen rhs -> walk rhs (walkStatements more acc);
            SDoLet _ _ rhs -> walk rhs (walkStatements more acc);
            SDoLetRec defs -> foldr (\((,,) _ _ rhs) -> walk rhs) (walkStatements more acc) defs
          }
        }
      } in walkStatements statements rest;
      _ -> rest
    }
  } in walk expression [];
  equationBinders pattern = case pattern of {
    SLocalAsPattern binder inner -> (:) binder (equationBinders inner);
    SAsPattern _ inner -> equationBinders inner;
    SLazyPattern inner -> equationBinders inner;
    SLocalConstructorPattern _ fields -> catMaybes fields;
    SLocalVariablePattern binder -> [binder];
    SLocalAnnotatedPattern binder _ -> [binder];
    SNestedPattern _ fields -> concatMap equationBinders fields;
    SInfixPatternChain first items -> append (equationBinders first) (concatMap (\((,) _ p) -> equationBinders p) items);
    SRecordPattern _ fields -> concatMap (\((,) _ p) -> equationBinders p) fields;
    _ -> []
  };
  hasEquationBinders rows = any (\row -> any (\p -> not (null (equationBinders p))) (fst row)) rows;
  projectEquationPattern name pattern = case pattern of {
    SLocalAsPattern binder inner -> SAsPattern (name binder) (projectEquationPattern name inner);
    SAsPattern n inner -> SAsPattern n (projectEquationPattern name inner);
    SLazyPattern inner -> SLazyPattern (projectEquationPattern name inner);
    SLocalConstructorPattern tag fields -> SConstructorPattern tag (map (mapOptional name) fields);
    SLocalVariablePattern binder -> SDefaultPattern (Just (name binder));
    SLocalAnnotatedPattern binder a -> SAnnotatedPattern (name binder) a;
    SNestedPattern tag fields -> SNestedPattern tag (map (projectEquationPattern name) fields);
    SInfixPatternChain first items ->
      SInfixPatternChain (projectEquationPattern name first) (map (\((,) op p) -> (,) op (projectEquationPattern name p)) items);
    SRecordPattern con fields ->
      SRecordPattern con (map (\((,) f p) -> (,) f (projectEquationPattern name p)) fields);
    _ -> pattern
  };
  hasPatternSlots pattern = case pattern of {
      SLocalAsPattern _ _ -> True;
      SAsPattern _ inner -> hasPatternSlots inner;
      SLocalConstructorPattern _ _ -> True;
      SLocalVariablePattern _ -> True;
      SLocalAnnotatedPattern _ _ -> True;
      SLazyPattern inner -> hasPatternSlots inner;
      SNestedPattern _ fields -> any hasPatternSlots fields;
      SInfixPatternChain first items -> hasPatternSlots first || any (\((,) _ p) -> hasPatternSlots p) items;
      SRecordPattern _ fields -> any (\((,) _ p) -> hasPatternSlots p) fields;
      _ -> False
  };
  hasLocalPattern arms = any (\(SAlternative pattern _) -> hasPatternSlots pattern) arms;
  hasLocalDo statements = any (\statement -> case statement of {
    SDoBind pattern _ -> hasPatternSlots pattern;
    _ -> False
  }) statements;
  hasLocalRef :: TermRef -> Bool;
  hasLocalRef ref = case ref of { LocalRef _ -> True; _ -> False };
  hasLocalSyntaxPattern :: SPattern -> Bool;
  hasLocalSyntaxPattern pattern = case pattern of {
    SLocalAsPattern _ _ -> True;
    SLocalConstructorPattern _ _ -> True;
    SLocalVariablePattern _ -> True;
    SLocalAnnotatedPattern _ _ -> True;
    SIndexedStringPattern _ eq conv -> hasLocalRef eq || hasLocalRef conv;
    SAsPattern _ inner -> hasLocalSyntaxPattern inner;
    SLazyPattern inner -> hasLocalSyntaxPattern inner;
    SNestedPattern _ fields -> any hasLocalSyntaxPattern fields;
    SInfixPatternChain first items -> hasLocalSyntaxPattern first || any (\((,) _ p) -> hasLocalSyntaxPattern p) items;
    SRecordPattern _ fields -> any (\((,) _ p) -> hasLocalSyntaxPattern p) fields;
    _ -> False
  };
  hasLocalSyntax :: SExpr -> Bool;
  hasLocalSyntax expression = case expression of {
    SLocalLambda _ _ _ -> True;
    SLocalLet _ _ _ -> True;
    SLocalRec _ _ -> True;
    SLocalUse _ -> True;
    SApplyDictionaries ref _ -> hasLocalRef ref;
    SWantedRefs _ refs -> any (\((,) _ ref) -> hasLocalRef ref) refs;
    SWantedScope _ (CandidateEnvironment _ refs) -> any (\((,) _ ref) -> hasLocalRef ref) refs;
    SLam _ _ body -> hasLocalSyntax body;
    SBindDictionaries _ body -> hasLocalSyntax body;
    SApp a b -> hasLocalSyntax a || hasLocalSyntax b;
    SLet _ a b -> hasLocalSyntax a || hasLocalSyntax b;
    SAnn a _ -> hasLocalSyntax a;
    SSignature a _ -> hasLocalSyntax a;
    SCase a arms -> hasLocalSyntax a || any (\(SAlternative p b) -> hasLocalSyntaxPattern p || hasLocalSyntax b) arms;
    SDo statements body -> any (\st -> case st of {
      SDoBind p rhs -> hasLocalSyntaxPattern p || hasLocalSyntax rhs;
      SDoThen rhs -> hasLocalSyntax rhs;
      SDoLet _ _ rhs -> hasLocalSyntax rhs;
      SDoLetRec defs -> any (\((,,) _ _ rhs) -> hasLocalSyntax rhs) defs
    }) statements || hasLocalSyntax body;
    SEquations rows -> any (\((,) ps body) -> any hasLocalSyntaxPattern ps || hasLocalSyntax body) rows;
    SLetRec defs body -> any (\((,,) _ _ rhs) -> hasLocalSyntax rhs) defs || hasLocalSyntax body;
    SChecked _ body -> hasLocalSyntax body;
    SDeclScope _ body -> hasLocalSyntax body;
    SGivenScope _ body -> hasLocalSyntax body;
    SSourceDefinition body -> hasLocalSyntax body;
    SCallSite _ _ body -> hasLocalSyntax body;
    SSharedBind p a b c d -> hasLocalSyntaxPattern p || hasLocalSyntax a || hasLocalSyntax b || hasLocalSyntax c || hasLocalSyntax d;
    SInfixChain first items -> hasLocalSyntax first || any (\((,) _ rhs) -> hasLocalSyntax rhs) items;
    SLeftSection e _ -> hasLocalSyntax e;
    SRightSection _ e -> hasLocalSyntax e;
    SUnaryNeg e -> hasLocalSyntax e;
    SRecordConstruct _ fields -> any (\((,) _ e) -> hasLocalSyntax e) fields;
    SRecordUpdate e fields -> hasLocalSyntax e || any (\((,) _ v) -> hasLocalSyntax v) fields;
    SGuard cond body fallback -> hasLocalSyntax cond || hasLocalSyntax body || hasLocalSyntax fallback;
    SGuardFail -> False;
    SFixityScope _ body -> hasLocalSyntax body;
    _ -> False
  };
  namedLocalFunction expression = namedLocalFunctionWith (evidenceExpression isStackType expression) expression;
  namedLocalFunctionWith :: Bool -> SExpr -> SExpr;
  namedLocalFunctionWith implicitSites = namedLocalFunctionAvoiding implicitSites [];
  namedLocalFunctionAvoiding :: Bool -> [] String -> SExpr -> SExpr;
  namedLocalFunctionAvoiding implicitSites = namedLocalFunctionIn implicitSites False;
  namedLocalFunctionPreservingFree :: Bool -> SExpr -> SExpr;
  namedLocalFunctionPreservingFree implicitSites = namedLocalFunctionIn implicitSites True [];
  namedLocalFunctionIn :: Bool -> Bool -> [] String -> SExpr -> SExpr;
  namedLocalFunctionIn implicitSites preserveFree extraReserved expression = let {
    refNames ref rest = case ref of {
      LocalRef _ -> rest;
      LexicalRef name -> (:) name rest;
      DeclRef _ name -> (:) name rest
    };
    namedPatternVars pattern rest = case pattern of {
      SAsPattern name inner -> (:) name (namedPatternVars inner rest);
      SDefaultPattern name -> case name of { Nothing -> rest; Just n -> (:) n rest };
      SConstructorPattern _ names -> foldr (\entry acc -> case entry of { Nothing -> acc; Just n -> (:) n acc }) rest names;
      SAnnotatedPattern name _ -> (:) name rest;
      SOverloadedStringPattern _ equal conv -> (:) equal ((:) conv rest);
      SIndexedStringPattern _ equal conv -> refNames equal (refNames conv rest);
      SLocalAsPattern _ inner -> namedPatternVars inner rest;
      SLazyPattern inner -> namedPatternVars inner rest;
      SNestedPattern _ fields -> foldr namedPatternVars rest fields;
      SInfixPatternChain first items -> namedPatternVars first (foldr (\((,) _ p) -> namedPatternVars p) rest items);
      SRecordPattern _ fields -> foldr (\((,) _ p) -> namedPatternVars p) rest fields;
      _ -> rest
    };
    namedSymbols term rest = case term of {
      SVar name -> (:) name rest;
      SGlobal _ name -> (:) name rest;
      SLam name _ body -> (:) name (namedSymbols body rest);
      SLet name rhs body -> (:) name (namedSymbols rhs (namedSymbols body rest));
      SLetRec defs body -> foldr (\((,,) name _ rhs) acc -> (:) name (namedSymbols rhs acc)) (namedSymbols body rest) defs;
      SBindDictionaries names body -> append names (namedSymbols body rest);
      SApplyDictionaries ref names -> refNames ref (append names rest);
      SGivenScope names body -> append names (namedSymbols body rest);
      SWantedRefs _ refs -> foldr (\((,) _ ref) -> refNames ref) rest refs;
      SWantedScope _ (CandidateEnvironment _ refs) -> foldr (\((,) _ ref) -> refNames ref) rest refs;
      SWanted _ candidates -> foldr (\((,) _ name) acc -> (:) name acc) rest candidates;
      SLocalLambda _ _ body -> namedSymbols body rest;
      SLocalLet _ rhs body -> namedSymbols rhs (namedSymbols body rest);
      SLocalRec defs body -> foldr (\((,,) _ _ rhs) -> namedSymbols rhs) (namedSymbols body rest) defs;
      SCase value arms -> namedSymbols value (foldr (\(SAlternative pat rhs) acc ->
        namedPatternVars pat (namedSymbols rhs acc)) rest arms);
      SEquations rows -> foldr (\((,) ps rhs) acc ->
        foldr namedPatternVars (namedSymbols rhs acc) ps) rest rows;
      SSharedBind pat action body method failure -> namedPatternVars pat
        (namedSymbols action (namedSymbols body (namedSymbols method (namedSymbols failure rest))));
      SDo statements body -> if null statements then namedSymbols body rest
        else (:) "$MLF.Primitive.>>" ((:) "$MLF.Primitive.>>=" ((:) "$MLF.Primitive.fail"
          (foldr namedStatement (namedSymbols body rest) statements)));
      SApp f x -> namedSymbols f (namedSymbols x rest);
      SAnn body _ -> namedSymbols body rest;
      SSignature body _ -> namedSymbols body rest;
      SChecked _ body -> namedSymbols body rest;
      SDeclScope _ body -> namedSymbols body rest;
      SSourceDefinition body -> namedSymbols body rest;
      SCallSite _ _ body -> namedSymbols body rest;
      SInfixChain first items -> namedSymbols first (foldr (\((,) (SInfixItem op _ _) rhs) acc -> (:) op (namedSymbols rhs acc)) rest items);
      SLeftSection e (SInfixItem op _ _) -> (:) op (namedSymbols e rest);
      SRightSection (SInfixItem op _ _) e -> (:) op (namedSymbols e rest);
      SUnaryNeg e -> namedSymbols e rest;
      SRecordConstruct _ fields -> foldr (\((,) _ e) -> namedSymbols e) rest fields;
      SRecordUpdate e fields -> namedSymbols e (foldr (\((,) _ v) -> namedSymbols v) rest fields);
      SGuard cond body fallback -> namedSymbols cond (namedSymbols body (namedSymbols fallback rest));
      SGuardFail -> rest;
      SFixityScope _ body -> namedSymbols body rest;
      _ -> rest
    };
    namedStatement statement rest = case statement of {
      SDoBind pat rhs -> namedPatternVars pat (namedSymbols rhs rest);
      SDoThen rhs -> namedSymbols rhs rest;
      SDoLet name _ rhs -> (:) name (namedSymbols rhs rest);
      SDoLetRec defs -> foldr (\((,,) name _ rhs) acc -> (:) name (namedSymbols rhs acc)) rest defs
    };
    reserved = Set.fromList compareString ((:) stackIntrinsic (append extraReserved (namedSymbols expression [])));
    hookNames = scopeExprNames expression [];
    unboundLocal scope hint = let {
      choose name = if Set.member compareString name reserved || any (\entry -> eqString name (snd entry)) scope
        then choose (name ++ "'") else name
    } in choose ("$MLF.Primitive.free-local:" ++ hint);
    projectRef scope ref = case ref of {
      LocalRef (Binder i hint) -> case lookup eqInt (V.toInt i) scope of {
        Just name -> LexicalRef name;
        Nothing -> if preserveFree then ref else LexicalRef (unboundLocal scope hint)
      };
      _ -> ref
    };
    namedPatternBinders pattern rest = case pattern of {
      SAsPattern name inner -> (:) name (namedPatternBinders inner rest);
      SDefaultPattern name -> case name of { Nothing -> rest; Just n -> (:) n rest };
      SConstructorPattern _ names -> foldr (\entry acc -> case entry of { Nothing -> acc; Just n -> (:) n acc }) rest names;
      SAnnotatedPattern name _ -> (:) name rest;
      SLocalAsPattern _ inner -> namedPatternBinders inner rest;
      SLazyPattern inner -> namedPatternBinders inner rest;
      SNestedPattern _ fields -> foldr namedPatternBinders rest fields;
      SInfixPatternChain first items -> namedPatternBinders first (foldr (\((,) _ p) -> namedPatternBinders p) rest items);
      SRecordPattern _ fields -> foldr (\((,) _ p) -> namedPatternBinders p) rest fields;
      _ -> rest
    };
    projectPattern outerScope boundScope pattern = let {
      name (Binder i hint) = fromMaybe hint (lookup eqInt (V.toInt i) boundScope)
    } in case pattern of {
      SLocalAsPattern binder inner -> SAsPattern (name binder) (projectPattern outerScope boundScope inner);
      SAsPattern n inner -> SAsPattern n (projectPattern outerScope boundScope inner);
      SLazyPattern inner -> SLazyPattern (projectPattern outerScope boundScope inner);
      SLocalConstructorPattern tag fields -> SConstructorPattern tag (map (mapOptional name) fields);
      SLocalVariablePattern binder -> SDefaultPattern (Just (name binder));
      SLocalAnnotatedPattern binder a -> SAnnotatedPattern (name binder) a;
      SIndexedStringPattern text equal conv -> SIndexedStringPattern text (projectRef outerScope equal) (projectRef outerScope conv);
      SNestedPattern tag fields -> SNestedPattern tag (map (projectPattern outerScope boundScope) fields);
      SInfixPatternChain first items ->
        SInfixPatternChain (projectPattern outerScope boundScope first)
          (map (\((,) op p) -> (,) op (projectPattern outerScope boundScope p)) items);
      SRecordPattern con fields ->
        SRecordPattern con (map (\((,) f p) -> (,) f (projectPattern outerScope boundScope p)) fields);
      _ -> pattern
    };
    enterPattern seen scope (Binder i hint) body make = let {
      blocked name = Set.member compareString name reserved || elem eqString name seen ||
        any (\((,) slot outer) -> eqString name outer && not (null (localUses slot body))) scope;
      choose name = if blocked name then choose (name ++ "'") else name;
      name = choose hint
    } in make name ((:) ((,) (V.toInt i) name) scope);
    enter = enterPattern [];
    bind observable scope binder body make = enter scope binder body (\name inside -> make name (walk observable inside body));
    bindPatterns scope patterns body make = let {
      explicitNamed = foldr namedPatternBinders [] patterns;
      initialHints = map (\n -> (,) n n) explicitNamed;
      collect seenHints seenPicked inside remaining = case remaining of {
        [] -> make inside;
        (:) binder@(Binder i hint) more -> case lookup eqString hint seenHints of {
          Just existing -> collect seenHints seenPicked ((:) ((,) (V.toInt i) existing) inside) more;
          Nothing -> enterPattern seenPicked inside binder body (\picked next ->
            collect ((:) ((,) hint picked) seenHints) ((:) picked seenPicked) next more)
        }
      }
    } in collect initialHints explicitNamed scope (concatMap equationBinders patterns);
    underPatterns observable scope patterns body = bindPatterns scope patterns body (\inside ->
      (,) (projectPattern scope inside) (walk observable inside body));
    arm observable scope (SAlternative pattern body) = case underPatterns observable scope [pattern] body of {
      (,) project inner -> SAlternative (project pattern) inner
    };
    equation observable scope ((,) ps body) = case underPatterns observable scope ps body of {
      (,) project inner -> (,) (map project ps) inner
    };
    walkDo observable scope statements body = case doHookSites observable hookNames (projectRef scope) statements of {
      [] -> (,) [] (walk observable scope body);
      (:) statement more -> case statement of {
        SDoBind pattern rhs -> bindPatterns scope [pattern] (SDo more body) (\inside ->
          case walkDo observable inside more body of {
            (,) rest finalBody -> (,) ((:) (SDoBind (projectPattern scope inside pattern) (walk observable scope rhs)) rest) finalBody
          });
        SDoThen rhs -> case walkDo observable scope more body of {
          (,) rest finalBody -> (,) ((:) (SDoThen (walk observable scope rhs)) rest) finalBody
        };
        SDoLet name ann rhs -> case walkDo observable scope more body of {
          (,) rest finalBody -> (,) ((:) (SDoLet name ann (walk observable scope rhs)) rest) finalBody
        };
        SDoLetRec defs -> case walkDo observable scope more body of {
          (,) rest finalBody -> (,) ((:) (SDoLetRec (map (\((,,) n m r) -> (,,) n m (walk observable scope r)) defs)) rest) finalBody
        }
      }
    };
    walk observable scope term = case matchHookSites observable hookNames (projectRef scope) term of {
      SLocalRec defs body -> let {
        bindMember inside ((,,) (Binder i hint) _ _) = let {
          choose name = if Set.member compareString name reserved || any (\entry -> eqString name (snd entry)) inside
            then choose (name ++ "'") else name
        } in (:) ((,) (V.toInt i) (choose hint)) inside;
        inside = foldlStrict bindMember scope defs;
        member ((,,) (Binder i hint) mode rhs) = (,,) (fromMaybe hint (lookup eqInt (V.toInt i) inside)) mode (walk observable inside rhs)
      } in SLetRec (map member defs) (walk observable inside body);
      SEquations rows -> SEquations (map (equation observable scope) rows);
      SLocalLambda binder annotation body -> bind observable scope binder body (\n -> SLam n annotation);
      SLocalLet binder rhs body -> bind observable scope binder body (\n -> SLet n (walk observable scope rhs));
      SLocalUse binder@(Binder i hint) -> case lookup eqInt (V.toInt i) scope of {
        Just found -> projectedReference observable hint found (SVar found);
        Nothing -> if preserveFree then SLocalUse binder
          else let { name = unboundLocal scope hint } in projectedReference observable hint name (SVar name)
      };
      SLam name annotation body -> SLam name annotation (walk observable scope body);
      SLet name rhs body -> SLet name (walk observable scope rhs) (walk observable scope body);
      SLetRec defs body -> SLetRec (map (\((,,) n mode rhs) -> (,,) n mode (walk observable scope rhs)) defs) (walk observable scope body);
      SBindDictionaries names body -> SBindDictionaries names (walk observable scope body);
      SApplyDictionaries ref names -> SApplyDictionaries (projectRef scope ref) names;
      SWantedRefs dictionary refs -> SWantedRefs dictionary (map (\((,) role ref) -> (,) role (projectRef scope ref)) refs);
      SWantedScope dictionary (CandidateEnvironment owner refs) -> SWantedScope dictionary
        (CandidateEnvironment owner (map (\((,) role ref) -> (,) role (projectRef scope ref)) refs));
      SGivenScope names body -> SGivenScope names (walk observable scope body);
      SDeclScope ids body -> SDeclScope ids (walk observable scope body);
      SSourceDefinition body -> SSourceDefinition (walk observable scope body);
      SCallSite n location b -> SCallSite n location (walk False scope b);
      SChecked ty body -> SChecked ty (walk observable scope body);
      SCase value arms -> SCase (walk observable scope value) (map (arm observable scope) arms);
      SSharedBind p action body method failure -> case arm observable scope (SAlternative p body) of {
        SAlternative pattern continuation -> SSharedBind pattern (walk observable scope action) continuation (walk observable scope method) (walk observable scope failure)
      };
      SDo statements body -> case walkDo observable scope statements body of {
        (,) rewritten finalBody -> SDo rewritten finalBody
      };
      SApp f x -> SApp (walk observable scope f) (walk observable scope x);
      SAnn body annotation -> SAnn (walk observable scope body) annotation;
      SSignature body annotation -> SSignature (walk observable scope body) annotation;
      SInfixChain first items ->
        SInfixChain (walk observable scope first) (map (\((,) op rhs) -> (,) op (walk observable scope rhs)) items);
      SLeftSection e op -> SLeftSection (walk observable scope e) op;
      SRightSection op e -> SRightSection op (walk observable scope e);
      SUnaryNeg e -> SUnaryNeg (walk observable scope e);
      SRecordConstruct con fields ->
        SRecordConstruct con (map (\((,) f e) -> (,) f (walk observable scope e)) fields);
      SRecordUpdate e fields ->
        SRecordUpdate (walk observable scope e) (map (\((,) f v) -> (,) f (walk observable scope v)) fields);
      SGuard cond body fallback ->
        SGuard (walk observable scope cond) (walk observable scope body) (walk observable scope fallback);
      SGuardFail -> SGuardFail;
      SFixityScope fixities body -> SFixityScope fixities (walk observable scope body);
      _ -> term
    }
  } in walk implicitSites [] expression;
  lexicalPatternVariables :: SPattern -> [] String;
  lexicalPatternVariables pattern =
    case pattern of {
      SLocalAsPattern _ inner -> lexicalPatternVariables inner;
      SAsPattern name inner -> (:) name (lexicalPatternVariables inner);
      SLazyPattern inner -> lexicalPatternVariables inner;
      SDefaultPattern name ->
        case name of {
          Nothing -> [];
          Just n -> (:) n []
        };
      SConstructorPattern _ names ->
        concatMap
          (\n ->
             case n of {
               Nothing -> [];
               Just a -> (:) a []
             })
          names;
      SNestedPattern _ patterns -> concatMap lexicalPatternVariables patterns;
      SInfixPatternChain first items ->
        append (lexicalPatternVariables first) (concatMap (\((,) _ p) -> lexicalPatternVariables p) items);
      SRecordPattern _ fields -> concatMap (\((,) _ p) -> lexicalPatternVariables p) fields;
      SAnnotatedPattern n _ -> (:) n [];
      _ -> []
    };
  patternTermRefs :: SPattern -> [] TermRef;
  patternTermRefs pattern =
    append (map LexicalRef (lexicalPatternVariables pattern))
      (map LocalRef (equationBinders pattern));
  patternVariables :: SPattern -> [] String;
  patternVariables pattern =
    case pattern of {
      SLocalAsPattern binder inner -> (:) (binderSpelling binder) (patternVariables inner);
      SAsPattern name inner -> (:) name (patternVariables inner);
      SLazyPattern inner -> patternVariables inner;
      SDefaultPattern name ->
        case name of {
          Nothing -> [];
          Just n -> (:) n []
        };
      SLocalVariablePattern binder -> [binderSpelling binder];
      SLocalConstructorPattern _ fields -> map binderSpelling (catMaybes fields);
      SConstructorPattern _ names ->
        concatMap
          (\n ->
             case n of {
               Nothing -> [];
               Just a -> (:) a []
             })
          names;
      SNestedPattern _ patterns -> concatMap patternVariables patterns;
      SInfixPatternChain first items ->
        append (patternVariables first) (concatMap (\((,) _ p) -> patternVariables p) items);
      SRecordPattern _ fields -> concatMap (\((,) _ p) -> patternVariables p) fields;
      SAnnotatedPattern n _ -> (:) n [];
      SLocalAnnotatedPattern binder _ -> [binderSpelling binder];
      _ -> []
    };
  allNames :: SExpr -> [] String;
  allNames expression = namesBefore expression [];
  -- Thread the following occurrences through each subtree in source order.
  namesBefore expression rest = case expression of {
    SSourceDefinition body -> namesBefore body rest;
    SCallSite _ _ body -> namesBefore body rest;
    SSharedBind pattern action body binding failure -> append (patternVariables pattern)
      (namesBefore action (namesBefore body (namesBefore binding (namesBefore failure rest))));
    SVar n -> (:) n rest;
    SLocalLambda n _ b -> (:) (binderSpelling n) (namesBefore b rest);
    SLocalLet n a b -> (:) (binderSpelling n) (namesBefore a (namesBefore b rest));
    SLocalUse n -> (:) (binderSpelling n) rest;
    SGlobal _ n -> (:) n rest;
    SDeclScope _ body -> namesBefore body rest;
    SGivenScope names body -> append names (namesBefore body rest);
    SWantedScope n env -> namesBefore (SWantedRefs n (wantedScopeRefs [] env)) rest;
    SWantedRefs n candidates -> (:) n (foldr (\candidate more -> (:) (termRefName (snd candidate)) more) rest candidates);
    SConstructor n -> (:) n rest;
    SLam n _ body -> (:) n (namesBefore body rest);
    SBindDictionaries names body -> append names (namesBefore body rest);
    SApp f a -> namesBefore f (namesBefore a rest);
    SApplyDictionaries f names -> (:) (termRefName f) (append names rest);
    SLet n rhs body -> (:) n (namesBefore rhs (namesBefore body rest));
    SAnn body _ -> namesBefore body rest;
    SSignature body _ -> namesBefore body rest;
    SCase body arms -> namesBefore body (foldr (\(SAlternative pat rhs) more ->
      append (patternVariables pat) (namesBefore rhs more)) rest arms);
    SEquations rows -> foldr (\((,) ps rhs) more ->
      foldr (\pat tail -> append (patternVariables pat) tail) (namesBefore rhs more) ps) rest rows;
    SLocalRec defs body -> foldr (\((,,) b _ rhs) more -> (:) (binderSpelling b) (namesBefore rhs more)) (namesBefore body rest) defs;
    SLetRec definitions body -> foldr definitionNamesBefore (namesBefore body rest) definitions;
    SDo statements body -> foldr statementNamesBefore (namesBefore body rest) statements;
    SChecked _ body -> namesBefore body rest;
    SWanted n candidates -> (:) n (foldr (\candidate more -> (:) (snd candidate) more) rest candidates);
    SInfixChain first items ->
      namesBefore first (foldr (\((,) (SInfixItem op _ _) rhs) acc -> (:) op (namesBefore rhs acc)) rest items);
    SLeftSection e (SInfixItem op _ _) -> (:) op (namesBefore e rest);
    SRightSection (SInfixItem op _ _) e -> (:) op (namesBefore e rest);
    SUnaryNeg e -> namesBefore e rest;
    SRecordConstruct con fields ->
      (:) con (foldr (\((,) f e) acc -> (:) f (namesBefore e acc)) rest fields);
    SRecordUpdate e fields ->
      namesBefore e (foldr (\((,) f v) acc -> (:) f (namesBefore v acc)) rest fields);
    SGuard cond body fallback -> namesBefore cond (namesBefore body (namesBefore fallback rest));
    SGuardFail -> rest;
    SFixityScope _ body -> namesBefore body rest;
    _ -> rest
  };
  -- Class initialization needs a set of spellings. Consume application
  -- operands and their enclosing binders directly in the same order as
  -- allNames, leaving uncommon forms to its ordinary name enumeration.
  reservedExpressionNames expression following = let {
    visit state term = case term of {
      SApp f a -> let { next = visit state f } in seq next (visit next a);
      SCallSite _ _ value -> visit state value;
      SSourceDefinition value -> visit state value; SDeclScope _ value -> visit state value;
      SAnn value _ -> visit state value; SSignature value _ -> visit state value;
      SChecked _ value -> visit state value;
      SLocalLambda n _ b -> let { next = reserveName state (binderSpelling n) } in seq next (visit next b);
      SLocalLet n a b -> let { next = visit (reserveName state (binderSpelling n)) a } in seq next (visit next b);
      SLocalUse n -> reserveName state (binderSpelling n);
      SVar name -> reserveName state name; SGlobal _ name -> reserveName state name;
      SConstructor name -> reserveName state name;
      SPrimitive _ -> state; SIntLit _ -> state; SBoolLit _ -> state;
      SStringLit _ -> state; SDoubleLit _ -> state;
      SLam name _ value -> let { next = reserveName state name } in seq next (visit next value);
      SBindDictionaries names body -> let { next = foldlStrict reserveName state names }
        in seq next (visit next body);
      SLet name value body -> let {
        named = reserveName state name; next = seq named (visit named value)
      } in seq next (visit next body);
      SLetRec defs body -> let {
        definition prior ((,,) name _ value) = let { named = reserveName prior name } in seq named (visit named value);
        next = foldlStrict definition state defs
      } in seq next (visit next body);
      _ -> foldlStrict reserveName state (allNames term)
    };
    initial = visit NoNames expression
  } in seq initial (finishedNames (foldlStrict reserveName initial following));
  definitionNamesBefore ((,,) n _ expr) rest = (:) n (namesBefore expr rest);
  statementNames :: SStatement -> [] String;
  statementNames statement = statementNamesBefore statement [];
  statementNamesBefore statement rest = case statement of {
    SDoBind pat e -> append (patternVariables pat) (namesBefore e rest);
    SDoThen e -> namesBefore e rest;
    SDoLet n _ e -> (:) n (namesBefore e rest);
    SDoLetRec ds -> foldr definitionNamesBefore rest ds
  };
  -- Refutability is a property of resolved datatype families, not constructor
  -- spelling or how many constructors happen to be imported into scope.
  patternCannotFail :: DataEnv -> SPattern -> Either String Bool;
  patternCannotFail env pattern = case pattern of {
    SLocalAsPattern _ inner -> patternCannotFail env inner;
    SLocalVariablePattern _ -> Right True;
    SLocalConstructorPattern name _ -> patternCannotFail env (SConstructorPattern name []);
    SDefaultPattern _ -> Right True;
    SAnnotatedPattern _ _ -> Right True;
    SLocalAnnotatedPattern _ _ -> Right True;
    SLazyPattern _ -> Right True;
    SAsPattern _ inner -> patternCannotFail env inner;
    SConstructorPattern name _ -> do {
      found <- D.lookupConstructor env name;
      case found of { (,) declaration _ -> Right (length (D.datatypeConstructors declaration) == 1) }
    };
    SNestedPattern name patterns -> do {
      found <- D.lookupConstructor env name;
      case found of {
        (,) declaration _ -> if length (D.datatypeConstructors declaration) /= 1 then Right False
          else do { results <- mapM (patternCannotFail env) patterns; Right (all (\x -> x) results) }
      }
    };
    _ -> Right False
  };
  lowerSharedDo :: DataEnv -> SExpr -> Either String SExpr;
  lowerSharedDo env expression = runFresh (allNames expression) (sharedGo env expression);
  sharedGo :: DataEnv -> SExpr -> Fresh SExpr;
  sharedGo env expression = case expression of {
    SSharedBind pattern action body binding failure -> do {
      a <- sharedGo env action; b <- sharedGo env body;
      f <- sharedGo env binding;
      name <- case pattern of {
        SLocalVariablePattern binder -> freshPure (binderSpelling binder);
        SDefaultPattern (Just n) -> freshPure n;
        _ -> freshName "sharedPatternValue"
      };
      continuation <- case pattern of {
        SLocalVariablePattern binder -> freshPure (SLocalLambda binder Nothing b);
        SDefaultPattern _ -> freshPure (SLam name Nothing b);
        _ -> do {
          cannotFail <- case patternCannotFail env pattern of { Left e -> freshFail e; Right result -> freshPure result };
          fallback <- if cannotFail then freshPure [] else do {
            e <- sharedGo env failure;
            freshPure ((:) (SAlternative (SDefaultPattern Nothing) e) [])
          };
          freshPure (SLam name Nothing (SCase (SVar name) ((:) (SAlternative pattern b) fallback)))
        }
      };
      freshPure (SApp (SApp f a) continuation)
    };
    SDeclScope ids body -> do { b <- sharedGo env body; freshPure (SDeclScope ids b) };
    SGivenScope names body -> do { b <- sharedGo env body; freshPure (SGivenScope names b) };
    SBindDictionaries names body -> do { b <- sharedGo env body; freshPure (SBindDictionaries names b) };
    SSourceDefinition body -> do { b <- sharedGo env body; freshPure (SSourceDefinition b) };
    SCallSite n location body -> do { b <- sharedGo env body; freshPure (SCallSite n location b) };
    SLocalLambda binder annotation body -> fmap (SLocalLambda binder annotation) (sharedGo env body);
    SLocalLet binder rhs body -> do { a <- sharedGo env rhs; fmap (SLocalLet binder a) (sharedGo env body) };
    SLam n annotation body -> do { b <- sharedGo env body; freshPure (SLam n annotation b) };
    SApp a b -> do { x <- sharedGo env a; y <- sharedGo env b; freshPure (SApp x y) };
    SLet n a b -> do { x <- sharedGo env a; y <- sharedGo env b; freshPure (SLet n x y) };
    SAnn a ty -> do { x <- sharedGo env a; freshPure (SAnn x ty) };
    SSignature a ty -> do { x <- sharedGo env a; freshPure (SSignature x ty) };
    SCase a branches -> do {
      x <- sharedGo env a;
      bs <- mapM (\(SAlternative p b) -> do { y <- sharedGo env b; freshPure (SAlternative p y) }) branches;
      freshPure (SCase x bs)
    };
    SEquations rows -> do {
      rs <- mapM (\((,) ps b) -> do { y <- sharedGo env b; freshPure ((,) ps y) }) rows;
      freshPure (SEquations rs)
    };
    SLocalRec definitions body -> do {
      ds <- mapM (\((,,) n ty b) -> do { y <- sharedGo env b; freshPure ((,,) n ty y) }) definitions;
      b <- sharedGo env body; freshPure (SLocalRec ds b)
    };
    SLetRec definitions body -> do {
      ds <- mapM (\((,,) n ty b) -> do { y <- sharedGo env b; freshPure ((,,) n ty y) }) definitions;
      b <- sharedGo env body; freshPure (SLetRec ds b)
    };
    SChecked ty body -> do { b <- sharedGo env body; freshPure (SChecked ty b) };
    SInfixChain first items -> do {
      a <- sharedGo env first;
      bs <- mapM (\((,) op rhs) -> do { y <- sharedGo env rhs; freshPure ((,) op y) }) items;
      freshPure (SInfixChain a bs)
    };
    SLeftSection e op -> fmap (\x -> SLeftSection x op) (sharedGo env e);
    SRightSection op e -> fmap (SRightSection op) (sharedGo env e);
    SUnaryNeg e -> fmap SUnaryNeg (sharedGo env e);
    SRecordConstruct con fields -> do {
      fs <- mapM (\((,) f e) -> do { y <- sharedGo env e; freshPure ((,) f y) }) fields;
      freshPure (SRecordConstruct con fs)
    };
    SRecordUpdate e fields -> do {
      x <- sharedGo env e;
      fs <- mapM (\((,) f v) -> do { y <- sharedGo env v; freshPure ((,) f y) }) fields;
      freshPure (SRecordUpdate x fs)
    };
    SGuard cond body fallback -> do {
      c <- sharedGo env cond; b <- sharedGo env body; f <- sharedGo env fallback;
      freshPure (SGuard c b f)
    };
    SGuardFail -> freshPure SGuardFail;
    SFixityScope fixities body -> fmap (SFixityScope fixities) (sharedGo env body);
    SDo _ _ -> sharedGo env (desugarDo expression);
    _ -> freshPure expression
  };
  desugarDo :: SExpr -> SExpr;
  desugarDo expression =
    case runFresh (allNames expression) (go expression) of {
      Left error -> panic error;
      Right result -> result
    };
  go :: SExpr -> Fresh SExpr;
  go expression =
    case expression of {
      SDeclScope ids body -> do { b <- go body; freshPure (SDeclScope ids b) };
      SGivenScope names body -> do { b <- go body; freshPure (SGivenScope names b) };
      SBindDictionaries names body -> do { b <- go body; freshPure (SBindDictionaries names b) };
      SSourceDefinition body -> do { b <- go body; freshPure (SSourceDefinition b) };
      SCallSite name location body -> do {
        result <- go body; freshPure (SCallSite name location result)
      };
      SSharedBind pattern action body binding failure -> do {
        a <- go action; b <- go body; f <- go binding; e <- go failure;
        freshPure (SSharedBind pattern a b f e)
      };
      SLocalLambda binder a b ->
        do {
          body <- go b;
          freshPure (SLocalLambda binder a body)
        };
      SLocalLet binder a b ->
        do {
          value <- go a;
          body <- go b;
          freshPure (SLocalLet binder value body)
        };
      SLam n a b ->
        do {
          body <- go b;
          freshPure (SLam n a body)
        };
      SApp a b ->
        do {
          f <- go a;
          x <- go b;
          freshPure (SApp f x)
        };
      SLet n a b ->
        do {
          value <- go a;
          body <- go b;
          freshPure (SLet n value body)
        };
      SAnn a t ->
        do {
          value <- go a;
          freshPure (SAnn value t)
        };
      SSignature a t ->
        do {
          value <- go a;
          freshPure (SSignature value t)
        };
      SCase a alternatives ->
        do {
          value <- go a;
          branches <-
            mapM
              (\(SAlternative p b) ->
                 do {
                   body <- go b;
                   freshPure (SAlternative p body)
                 })
              alternatives;
          freshPure (SCase value branches)
        };
      SEquations rows ->
        do {
          rows2 <-
            mapM
              (\((,) ps b) ->
                 do {
                   body <- go b;
                   freshPure ((,) ps body)
                 })
              rows;
          freshPure (SEquations rows2)
        };
      SDo statements result ->
        do {
          end <- go result;
          block statements end
        };
      SLocalRec defs body -> do {
        ds <- mapM (\((,,) b mode rhs) -> fmap ((,,) b mode) (go rhs)) defs;
        fmap (SLocalRec ds) (go body)
      };
      SLetRec definitions body ->
        do {
          ds <- mapM goDefinition definitions;
          end <- go body;
          freshPure (SLetRec ds end)
        };
      SChecked ty a ->
        do {
          value <- go a;
          freshPure (SChecked ty value)
        };
      SInfixChain first items -> do {
        a <- go first;
        bs <- mapM (\((,) op rhs) -> do { y <- go rhs; freshPure ((,) op y) }) items;
        freshPure (SInfixChain a bs)
      };
      SLeftSection e op -> fmap (\x -> SLeftSection x op) (go e);
      SRightSection op e -> fmap (SRightSection op) (go e);
      SUnaryNeg e -> fmap SUnaryNeg (go e);
      SRecordConstruct con fields -> do {
        fs <- mapM (\((,) f e) -> do { y <- go e; freshPure ((,) f y) }) fields;
        freshPure (SRecordConstruct con fs)
      };
      SRecordUpdate e fields -> do {
        x <- go e;
        fs <- mapM (\((,) f v) -> do { y <- go v; freshPure ((,) f y) }) fields;
        freshPure (SRecordUpdate x fs)
      };
      SGuard cond body fallback -> do {
        c <- go cond; b <- go body; f <- go fallback;
        freshPure (SGuard c b f)
      };
      SGuardFail -> freshPure SGuardFail;
      SFixityScope fixities body -> fmap (SFixityScope fixities) (go body);
      _ -> freshPure expression
    };
  goDefinition :: (,,) String RecursiveMode SExpr -> Fresh ((,,) String RecursiveMode SExpr);
  goDefinition ((,,) n mode a) =
    do {
      value <- go a;
      freshPure ((,,) n mode value)
    };
  block :: [] SStatement -> SExpr -> Fresh SExpr;
  block statements result =
    case statements of {
      [] -> freshPure result;
      (:) statement rest ->
        do {
          continuation <- block rest result;
          case statement of {
            SDoLet n annotation value ->
              do {
                value2 <- go value;
                freshPure
                  (SLet n
                     (case annotation of {
                        Nothing -> value2;
                        Just a -> SSignature value2 a
                      })
                     continuation)
              };
            SDoThen action ->
              do {
                value <- go action;
                freshPure (SApp (SApp (SVar "$MLF.Primitive.>>") value) continuation)
              };
            SDoBind pattern action -> binding pattern action continuation;
            SDoLetRec definitions ->
              do {
                ds <- mapM goDefinition definitions;
                freshPure (SLetRec ds continuation)
              }
          }
        }
    };
  -- Public raw AST do nodes use the same canonical, deferred pattern path as
  -- source do. No ordinary lexical bind/fail name can intercept this lowering.
  binding :: SPattern -> SExpr -> SExpr -> Fresh SExpr;
  binding pattern action continuation =
    do {
      value <- go action;
      freshPure (SSharedBind pattern value continuation (SVar "$MLF.Primitive.>>=")
        (SApp (SCallSite "a do statement"
          (SourceSpan "main" "<direct-ast>" "<generated>" 0 0 0 0)
          (SVar "$MLF.Primitive.fail"))
          (SApp (SPrimitive PTextToChars) (SStringLit "Pattern match failure in do expression"))))
    }
}
