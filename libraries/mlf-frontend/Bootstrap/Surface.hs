-- mlf:syntax shared-haskell-v1
{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes,
             KindSignatures, FlexibleContexts, FlexibleInstances,
             MultiParamTypeClasses, OverloadedStrings #-}
module Bootstrap.Surface where {
  import MLF.Primitive;
  import Bootstrap.Types;
  import Bootstrap.Std;
  import Bootstrap.Fresh;
  import qualified Bootstrap.Desugar as Desugar;
  import qualified Bootstrap.Dependency as Dependency;
  import qualified Bootstrap.Resolved as R;
  import qualified Bootstrap.IndexVec as V;
  import qualified Bootstrap.ST as ST;
  import qualified Bootstrap.IntSet as IS;
  import qualified Bootstrap.Map as M;
  import qualified Bootstrap.Set as Set;
  import qualified Bootstrap.Data as D;
  valueClosure :: Map String ((,,) String (Maybe SAnnotation) SExpr) ->
                  Set String -> Set String -> Set String;
  valueClosure values seen todo =
    case Set.minView todo of {
      Nothing -> seen;
      Just ((,) name rest) ->
        if Set.member compareString name seen
        then valueClosure values seen rest
        else case M.lookup compareString name values of {
               Nothing -> valueClosure values seen rest;
               Just ((,,) _ _ expression) ->
                 valueClosure values (Set.insert compareString name seen)
                   (Set.union compareString rest
                      (Set.fromList compareString (freeNames expression)))
             }
    };
  closeSourceMethod :: [] ((,,) String (Maybe SAnnotation) SExpr) ->
                       Map String ((,,) String (Maybe SAnnotation) SExpr) ->
                       SExpr -> Either String SExpr;
  closeSourceMethod values valueMap expression =
    let {
      needed = valueClosure valueMap Set.empty (Set.fromList compareString (freeNames expression))
    } in
    bindValues
      (map (\((,,) name annotation body) -> (,,) name annotation (SSourceDefinition body))
        (filter (\((,,) name _ _) -> Set.member compareString name needed) values)) expression;
  closeSourceInstance :: [] ((,,) String (Maybe SAnnotation) SExpr) ->
                         Map String ((,,) String (Maybe SAnnotation) SExpr) ->
                         SInstanceDecl -> Either String SInstanceDecl;
  closeSourceInstance values valueMap (SInstanceDecl variables context name head methods) =
    do {
      closed <- mapM
        (\method -> do {
          body <- closeSourceMethod values valueMap (snd method);
          Right ((,) (fst method) body)
        }) methods;
      Right (SInstanceDecl variables context name head closed)
    };
  closeSourceInstances :: [] ((,,) String (Maybe SAnnotation) SExpr) ->
                          [] SInstanceDecl -> Either String ([] SInstanceDecl);
  closeSourceInstances values instances =
    let {
      valueMap = M.fromList compareString (map (\value -> case value of {
        (,,) name _ _ -> (,) name value
      }) values)
    } in mapM (closeSourceInstance values valueMap) instances;
  patternVariables :: SPattern -> [] String;
  patternVariables = Desugar.patternVariables;
  lexicalPatternVariables :: SPattern -> [] String;
  lexicalPatternVariables = Desugar.lexicalPatternVariables;
  patternTermRefs :: SPattern -> [] TermRef;
  patternTermRefs = Desugar.patternTermRefs;
  patternReferences :: SPattern -> [] String;
  patternReferences pattern = case patternReferencesPair IS.empty pattern of { (,) lexRefs declRefs -> append lexRefs declRefs };
  freeTermRefPair :: IntSet -> TermRef -> (,) ([] String) ([] String);
  freeTermRefPair decls ref = case ref of {
    LexicalRef n -> (,) ((:) (Dependency.lexicalValueName n) []) [];
    DeclRef i n -> (,) [] (if IS.member (V.toInt i) decls then [] else [n]);
    LocalRef _ -> (,) [] []
  };
  combineFree :: (,) ([] String) ([] String) -> (,) ([] String) ([] String) -> (,) ([] String) ([] String);
  combineFree ((,) l1 d1) ((,) l2 d2) = (,) (append l1 l2) (append d1 d2);
  concatFree :: [] ((,) ([] String) ([] String)) -> (,) ([] String) ([] String);
  concatFree = foldr combineFree ((,) [] []);
  withoutLexical :: (,) ([] String) ([] String) -> [] String -> (,) ([] String) ([] String);
  withoutLexical ((,) lexRefs declRefs) bound = (,) (without lexRefs bound) declRefs;
  patternReferencesPair :: IntSet -> SPattern -> (,) ([] String) ([] String);
  patternReferencesPair decls pattern =
    case pattern of {
      SLocalAsPattern _ inner -> patternReferencesPair decls inner;
      SAsPattern _ inner -> patternReferencesPair decls inner;
      SLazyPattern inner -> patternReferencesPair decls inner;
      SOverloadedStringPattern _ equality conversion -> (,) ((:) equality ((:) conversion [])) [];
      SIndexedStringPattern _ eq from -> combineFree (freeTermRefPair decls eq) (freeTermRefPair decls from);
      SNestedPattern _ patterns -> concatFree (map (patternReferencesPair decls) patterns);
      SInfixPatternChain first items ->
        combineFree (patternReferencesPair decls first)
          (concatFree (map (\((,) _ p) -> patternReferencesPair decls p) items));
      SRecordPattern _ fields -> concatFree (map (\((,) _ p) -> patternReferencesPair decls p) fields);
      _ -> (,) [] []
    };
  freeNames :: SExpr -> [] String;
  freeNames e = nubBy eqString (freeNamesRaw e);
  without :: [] String -> [] String -> [] String;
  without names bound = filter (\n -> not (elem eqString n bound)) names;
  freeNamesRaw :: SExpr -> [] String;
  freeNamesRaw e = case freeNamesPair IS.empty e of { (,) lexRefs declRefs -> append lexRefs declRefs };
  freeNamesPair :: IntSet -> SExpr -> (,) ([] String) ([] String);
  freeNamesPair decls e = let { walk = freeNamesPair decls; patRefs = patternReferencesPair decls } in
    case e of {
      SSourceDefinition body -> walk body;
      SCallSite _ _ body -> walk body;
      SSharedBind pattern action body binding failure ->
        combineFree (patRefs pattern)
          (combineFree (withoutLexical (walk body) (lexicalPatternVariables pattern))
            (concatFree (map walk ((:) action ((:) binding ((:) failure []))))));
      SVar n -> (,) ((:) (Dependency.lexicalValueName n) []) [];
      SLocalLambda _ _ inner -> walk inner; SLocalLet _ rhs body -> combineFree (walk rhs) (walk body); SLocalUse _ -> (,) [] [];
      SGlobal i n -> (,) [] (if IS.member (V.toInt i) decls then [] else [n]);
      SDeclScope ids b -> let {
        inside = foldr (\i s -> IS.insert (V.toInt i) s) decls ids
      } in case (,) ids b of {
        (,) [_] (SLam _ _ body) -> freeNamesPair inside body;
        (,) [_] (SLet _ a body) -> combineFree (walk a) (freeNamesPair inside body);
        (,) _ (SLetRec definitions body) -> if length ids == length definitions
          then combineFree (freeNamesPair inside body) (concatFree (map (\((,,) _ _ a) -> freeNamesPair inside a) definitions))
          else freeNamesPair inside b;
        _ -> freeNamesPair inside b
      };
      SGivenScope names body -> combineFree ((,) (map Dependency.lexicalValueName names) []) (walk body);
      SWantedScope n env -> walk (SWantedRefs n (wantedScopeRefs [] env));
      SWantedRefs _ candidates -> concatFree (map (\((,) _ ref) -> freeTermRefPair decls ref) candidates);
      SWanted _ candidates -> (,) (map (\((,) _ n) -> Dependency.lexicalValueName n) candidates) [];
      SLam n _ b -> withoutLexical (walk b) ((:) n []);
      SBindDictionaries names body -> withoutLexical (walk body) names;
      SApp a b -> combineFree (walk a) (walk b);
      SApplyDictionaries f names -> combineFree (freeTermRefPair decls f) ((,) names []);
      SLet n a b -> combineFree (walk a) (withoutLexical (walk b) ((:) n []));
      SAnn a _ -> walk a;
      SSignature a _ -> walk a;
      SCase a branches ->
        combineFree (walk a)
          (concatFree (map (\(SAlternative p b) -> combineFree (patRefs p) (withoutLexical (walk b) (lexicalPatternVariables p)))
             branches));
      SEquations rows ->
        concatFree (map (\((,) ps b) -> combineFree (concatFree (map patRefs ps)) (withoutLexical (walk b) (concatMap lexicalPatternVariables ps))) rows);
      SLocalRec defs body -> combineFree (walk body) (concatFree (map (\((,,) _ _ a) -> walk a) defs));
      SLetRec definitions body ->
        withoutLexical
          (combineFree (walk body) (concatFree (map (\((,,) _ _ a) -> walk a) definitions)))
          (map (\((,,) n _ _) -> n) definitions);
      SDo _ _ -> walk (Desugar.desugarDo e);
      SChecked _ a -> walk a;
      SInfixChain first items ->
        combineFree (walk first)
          (concatFree (map (\((,) (SInfixItem op isCon _) rhs) ->
            let { r = walk rhs } in
            if isCon then r else combineFree ((,) [Dependency.lexicalValueName op] []) r) items));
      SLeftSection a (SInfixItem op isCon _) ->
        let { r = walk a } in
        if isCon then r else combineFree r ((,) [Dependency.lexicalValueName op] []);
      SRightSection (SInfixItem op isCon _) a ->
        let { r = walk a } in
        if isCon then r else combineFree ((,) [Dependency.lexicalValueName op] []) r;
      SUnaryNeg a -> walk a;
      SRecordConstruct _ fields -> concatFree (map (\((,) _ v) -> walk v) fields);
      SRecordUpdate a fields -> combineFree (walk a) (concatFree (map (\((,) _ v) -> walk v) fields));
      SGuard cond body fallback -> combineFree (walk cond) (combineFree (walk body) (walk fallback));
      SGuardFail -> (,) [] [];
      SFixityScope _ body -> walk body;
      _ -> (,) [] []
    };
  function :: [] ((,) ([] SPattern) SExpr) -> SExpr;
  function rows =
    case rows of {
      (:) ((,) patterns body) [] ->
        if all simpleParameter patterns then foldr addParameter body patterns else SEquations rows;
      _ -> SEquations rows
    };
  simpleParameter :: SPattern -> Bool;
  simpleParameter pattern =
    case pattern of {
      SDefaultPattern (Just _) -> True;
      SAnnotatedPattern _ _ -> True;
      SLocalAnnotatedPattern _ _ -> True;
      _ -> False
    };
  addParameter :: SPattern -> SExpr -> SExpr;
  addParameter pattern body =
    case pattern of {
      SDefaultPattern (Just n) -> SLam n Nothing body;
      SAnnotatedPattern n a -> SLam n (Just a) body;
      SLocalAnnotatedPattern binder a -> SLocalLambda binder (Just a) body;
      _ -> body
    };
  recursiveValues :: [] ((,,) String (Maybe SAnnotation) SExpr) ->
                     Either String ([] ((,,) String RecursiveMode SExpr));
  recursiveValues values =
    traverseEither
      (\((,,) n a e) ->
         case a of {
           Nothing -> Right ((,,) n InferRecursive e);
           Just (SAnnotation [] ty) -> Right ((,,) n (CheckRecursive (SAnnotation [] ty)) e);
           _ -> Left ("recursive definition " ++ (n ++ " requires an explicit closed signature"))
         })
      values;
  valueName :: (,,) String (Maybe SAnnotation) SExpr -> String;
  valueName ((,,) n _ _) = n;
  valueBody :: (,,) String (Maybe SAnnotation) SExpr -> SExpr;
  valueBody ((,,) _ _ e) = e;
  bindValues :: [] ((,,) String (Maybe SAnnotation) SExpr) -> SExpr -> Either String SExpr;
  bindValues values body =
    let {
      table = M.fromList compareString (map (\v -> (,) (valueName v) v) values);
      ordered = M.elems table;
      edges = Dependency.declarationEdges ordered;
      hasLocal entry = any (\name -> M.member compareString name table) (snd entry)
    } in if length values /= M.size table then Left "duplicate value declaration"
    else if any hasLocal edges then
      wrapIndexed table (M.fromDistinctAscList edges) (Dependency.components edges) body
    -- In the absence of local edges, lexical DFS closes each root immediately.
    else Right (foldr bindSingle body ordered);
  -- Independently lowered source and generated rows may introduce or remove
  -- dependencies. Only references to IDs in this group can close its SCC.
  indexedMemberGroups entries = mapEither (map (map fst)) (indexedMemberComponents entries);
  indexedMemberComponents = indexedMemberComponentsWith Dependency.expressionGlobalIds;
  indexedMemberComponentsWith globalIds entries = let {
    ordered = V.fromList (sortBy (\a b -> compareString (valueName (snd a)) (valueName (snd b))) entries);
    ids = map fst entries;
    ranks = M.fromList compareInt (map (\rank -> (,) (V.toInt (fst (V.at ordered rank))) rank) (V.indices ordered));
    row member = V.fromList (map V.fromInt (IS.toAscList (IS.fromList (mapMaybe
      (\ref -> mapOptional V.toInt (M.lookup compareInt (V.toInt ref) ranks))
      (globalIds (valueBody (snd member)))))));
    rows = Dependency.Rows (V.fromList (map row (V.toList ordered)));
    describe rank = (,) (fst (V.at ordered rank))
      (any (\child -> V.toInt child == V.toInt rank) (Dependency.neighbors rows rank));
    groups = Dependency.componentsById rows (V.indices ordered)
  } in do {
    ensure (M.size ranks == length ids && Set.size (Set.fromList compareString (map (compose valueName snd) entries))
      == length ids) "duplicate value declaration";
    Right (map (\ranks -> map describe (sortBy (\a b -> compareInt (V.toInt a) (V.toInt b)) ranks)) groups)
  };
  bindIndexedMembers = bindIndexedMembersWith Dependency.expressionGlobalIds;
  bindIndexedMembersWith globalIds entries body = do {
    groups <- indexedMemberComponentsWith globalIds entries;
    let { values = M.fromList compareInt (map (\((,) i row) -> (,) (V.toInt i) row) entries);
          wrap continuation group = let { ids = map fst group } in
            mapEither (SDeclScope ids) (wrapValueGroup (map (\i -> M.get compareInt (V.toInt i) values) ids)
              (length group > 1 || any snd group) continuation)
    };
    foldM wrap body (reverse groups)
  };
  bindResolvedExpr values@(Dependency.BoundValues symbols _) body =
    bindResolved values (R.namedExpr (Dependency.symbolName symbols) body);
  bindResolved = bindResolvedWith Dependency.boundValue (\_ expression -> expression);
  bindIndexedExpr values@(Dependency.BoundValues symbols _) body =
    bindIndexed values (R.indexedExpr (Dependency.symbolName symbols) body);
  indexedValue symbols (Dependency.Bound i annotation rhs) =
    (,,) (Dependency.symbolName symbols i) annotation (R.indexedMember (Dependency.symbolName symbols) annotation rhs);
  bindIndexed = bindResolvedWith indexedValue SDeclScope;
  -- Build each active declaration's projection once. The SCC validation runs
  -- before the table is demanded, including for sparse or malformed inputs.
  projectedBindings project (Dependency.BoundValues symbols bindings) = runST
    (stBind (V.filled (V.count (Dependency.symbolNodes symbols)) (panic "unbound declaration ID")) (\table ->
      stBind (ST.map_ (\binding -> V.set table (Dependency.boundId binding) (project symbols binding)) bindings)
        (\_ -> V.freeze table)));
  bindResolvedWith project scoped values = bindResolvedRows scoped values
    (V.at (projectedBindings project values));
  bindResolvedRows scoped values = bindResolvedEdgeRows scoped (Dependency.checkedSourceEdges values);
  sourceBindingGroups = Dependency.sourceComponents;
  bindResolvedEdgeRows scoped edges member body = do {
    groups <- sourceBindingGroups edges;
    bindResolvedGroups scoped member body groups
  };
  bindResolvedGroups scoped member body groups = let {
    wrap continuation group = let { ids = map fst group } in mapEither (scoped ids)
      (wrapValueGroup (map member ids) (length group > 1 || any snd group) continuation)
  } in foldM wrap body (reverse groups);
  -- Instance methods copy only source helpers reachable from their resolved
  -- bodies. Imported IDs stay outside this table even if a local prints alike.
  data HelperScope = HelperScope Dependency.DeclarationGraph
    (V.IndexVec Declaration (Maybe ((,) Dependency.Bound (Maybe ([] (V.Index Declaration))))));
  helperScope values = helperEdgeScope (Dependency.checkedSourceEdges values);
  helperEdgeScope (Dependency.SourceEdges (Dependency.BoundValues symbols members) references graph) = let {
    store slots member ((,) i edges) = V.set slots i (Just ((,) member edges));
    table = runST (stBind (V.filled (V.count (Dependency.symbolNodes symbols)) Nothing) (\slots ->
      stBind (ST.map_ id (zipWith (store slots) members references)) (\_ -> V.freeze slots)))
  } in HelperScope graph table;
  helperBindings :: HelperScope -> IntSet -> [] (V.Index Declaration) -> [] Dependency.Bound -> Either String ([] Dependency.Bound);
  helperBindings scope@(HelperScope _ table) seen pending result = case pending of {
    [] -> Right result;
    (:) i rest -> if IS.member (V.toInt i) seen then helperBindings scope seen rest result
      else if V.toInt i < 0 || V.toInt i >= V.count table then Left "declaration slot out of bounds"
      else let { next = IS.insert (V.toInt i) seen } in case V.at table i of {
        Nothing -> helperBindings scope next rest result;
        Just ((,) _ Nothing) -> Left "declaration slot out of bounds";
        Just ((,) (Dependency.Bound j annotation rhs) (Just edges)) -> helperBindings scope next (append edges rest)
          ((:) (Dependency.Bound j annotation (R.SourceDefinition rhs)) result)
      }
  };
  -- Each copy has fresh lexical binders. Relocation leaves declaration IDs
  -- untouched, so the copied group keeps its definition-site edges.
  closeMethodBindings scope@(HelperScope (Dependency.DeclarationGraph symbols _ _) _) method = do {
    closure <- helperBindings scope IS.empty (R.references method) [];
    let { copy (Dependency.Bound owner annotation rhs) =
      fmap (Dependency.Bound owner annotation) (R.relocateLocals rhs) };
    case closure of {
      [] -> Right ((,) (Dependency.BoundValues symbols []) method);
      _ -> runFreshFrom Set.empty (do {
        body <- R.relocateLocals method;
        members <- mapM copy closure;
        freshPure ((,) (Dependency.BoundValues symbols members) body)
      })
    }
  };
  closeResolvedInstance = closeInstanceWith Dependency.boundValue (\_ expression -> expression) R.namedExpr;
  closeIndexedInstance = closeInstanceWith indexedValue SDeclScope R.indexedExpr;
  closeInstanceWith project scoped projectBody scope@(HelperScope graph@(Dependency.DeclarationGraph symbols _ _) _) (R.Instance vars context klass head methods) = do {
    closed <- mapM (\((,) i rhs) -> do {
      (,) needed@(Dependency.BoundValues _ members) body <- closeMethodBindings scope rhs;
      -- The method closure contains every active successor. Its lexical roots
      -- determine diagnostic order even when several methods share these rows.
      let { nodes = Dependency.symbolNodes symbols;
            roots = sortBy (Dependency.compareSlots nodes) (map Dependency.boundId members) };
      ensure (Dependency.uniqueSlots nodes roots) "duplicate value declaration";
      mapEither ((,) (Dependency.symbolName symbols i)) (bindResolvedGroups scoped
        (V.at (projectedBindings project needed)) (projectBody (Dependency.symbolName symbols) body)
        (Dependency.declarationComponents graph roots))
    }) methods;
    Right (SInstanceDecl vars context klass head closed)
  };
  wrapGroups :: [] ((,,) String (Maybe SAnnotation) SExpr) ->
                [] ((,) String ([] String)) ->
                [] ([] String) -> SExpr -> Either String SExpr;
  wrapGroups values dependencies groups body =
    wrapIndexed (M.fromList compareString (map (\v -> (,) (valueName v) v) values))
      (M.fromList compareString dependencies)
      groups
      body;
  wrapIndexed :: Map String ((,,) String (Maybe SAnnotation) SExpr) ->
                 Map String ([] String) -> [] ([] String) -> SExpr -> Either String SExpr;
  wrapIndexed values dependencies groups body =
    case groups of {
      [] -> Right body;
      (:) group rest ->
        case wrapIndexed values dependencies rest body of {
          Left error -> Left error;
          Right continuation ->
            let {
              local = map (\n -> M.get compareString n values) group
            } in
            let {
              cyclic =
                ((length group > 1) ||
                 any (\n -> elem eqString n (M.findWithDefault compareString [] n dependencies))
                   group)
            } in
            wrapValueGroup local cyclic continuation
        }
    };
  wrapValueGroup local cyclic continuation =
    if cyclic then mapEither (\ds -> SLetRec ds continuation) (recursiveValues local)
    else case local of {
      [value@((,,) _ _ _)] -> Right (bindSingle value continuation);
      _ -> Left "invalid declaration group"
    };
  bindSingle ((,,) name annotation rhs) continuation =
    SLet name (case annotation of { Nothing -> rhs; Just t -> SSignature rhs t }) continuation;
  lowerSurface :: SProgram -> Either String SProgram;
  lowerSurface = lowerSurfaceWithNewtypes Set.empty;
  lowerSurfaceWithNewtypes :: Set String -> SProgram -> Either String SProgram;
  lowerSurfaceWithNewtypes newtypes program = do {
    env <- D.validateDeclarations (case program of { SProgram ds _ -> ds; SClassProgram ds _ _ _ -> ds });
    lowerSurfaceInWithNewtypes newtypes env program
  };
  lowerSurfaceIn :: DataEnv -> SProgram -> Either String SProgram;
  lowerSurfaceIn = lowerSurfaceInWithNewtypes Set.empty;
  lowerSurfaceInWithNewtypes :: Set String -> DataEnv -> SProgram -> Either String SProgram;
  lowerSurfaceInWithNewtypes newtypes env program =
    case program of {
      SProgram ds e -> mapEither (SProgram ds) (lowerExpressionWithNewtypes newtypes env e);
      SClassProgram ds cs instances e ->
        do {
          lowered <-
            traverseEither
              (\(SInstanceDecl vars context name types methods) ->
                 do {
                   ms <-
                     traverseEither (\((,) n value) -> mapEither ((,) n) (lowerExpressionWithNewtypes newtypes env value))
                       methods;
                   Right (SInstanceDecl vars context name types ms)
                 })
              instances;
          body <- lowerExpressionWithNewtypes newtypes env e;
          Right (SClassProgram ds cs lowered body)
        }
    };
  lowerExpression :: SExpr -> Either String SExpr;
  lowerExpression = lowerExpressionWithData D.emptyDataEnv;
  lowerExpressionWithData :: DataEnv -> SExpr -> Either String SExpr;
  lowerExpressionWithData = lowerExpressionWithNewtypes Set.empty;
  lowerExpressionWithNewtypes :: Set String -> DataEnv -> SExpr -> Either String SExpr;
  lowerExpressionWithNewtypes newtypes env original =
    if surfaceCoreWithNewtypes newtypes original then Right original else do {
      shared <- Desugar.lowerSharedDo env original;
      -- lowerSharedDo also expands every legacy do block it visits.
      runFresh (Desugar.allNames shared) (lowerWithNewtypes newtypes env shared)
    };
  -- These forms need no pattern compilation or fresh names. Preserve the
  -- existing tree, including its declaration IDs, name hints and source spans.
  -- Flat cases already have their lowered shape. Other patterns, equations
  -- and do blocks enter the ordinary lowering path.
  isNewtypePattern :: Set String -> SPattern -> Bool;
  isNewtypePattern newtypes pattern =
    case pattern of {
      SConstructorPattern c _ -> Set.member compareString c newtypes;
      SLocalConstructorPattern c _ -> Set.member compareString c newtypes;
      SNestedPattern c _ -> Set.member compareString c newtypes;
      _ -> False
    };
  isIdentityNewtypeUnwrap :: Set String -> [] SAlternative -> Bool;
  isIdentityNewtypeUnwrap newtypes alternatives =
    case alternatives of {
      (:) (SAlternative (SConstructorPattern c ((:) (Just p) [])) (SVar q)) [] ->
        Set.member compareString c newtypes && eqString p q;
      (:) (SAlternative (SLocalConstructorPattern c ((:) (Just (Binder i1 _)) [])) (SLocalUse (Binder i2 _))) [] ->
        Set.member compareString c newtypes && V.toInt i1 == V.toInt i2;
      _ -> False
    };
  surfaceCoreWithNewtypes :: Set String -> SExpr -> Bool;
  surfaceCoreWithNewtypes newtypes expression =
    if Set.null newtypes
    then surfaceCore expression
    else let { go = surfaceCoreWithNewtypes newtypes } in
         case expression of {
           SDeclScope _ body -> go body;
           SSourceDefinition body -> go body;
           SCallSite _ _ body -> go body;
           SLam _ _ body -> go body;
           SBindDictionaries _ body -> go body;
           SApp f x -> go f && go x;
           SApplyDictionaries _ _ -> True;
           SLet _ rhs body -> go rhs && go body;
           SAnn body _ -> go body;
           SSignature body _ -> go body;
           SChecked _ body -> go body;
           SLocalRec ds body -> all (\((,,) _ _ rhs) -> go rhs) ds && go body;
           SLetRec ds body -> all (\((,,) _ _ rhs) -> go rhs) ds && go body;
           SCase scrutinee alternatives -> go scrutinee &&
             all (\(SAlternative pattern body) -> flatPattern pattern && go body) alternatives &&
             (not (any (\(SAlternative pattern _) -> isNewtypePattern newtypes pattern) alternatives) ||
              isIdentityNewtypeUnwrap newtypes alternatives);
           SEquations _ -> False;
           SDo _ _ -> False;
           SSharedBind _ _ _ _ _ -> False;
           SInfixChain _ _ -> False;
           SLeftSection _ _ -> False;
           SRightSection _ _ -> False;
           SUnaryNeg _ -> False;
           SRecordConstruct _ _ -> False;
           SRecordUpdate _ _ -> False;
           SGuard _ _ _ -> False;
           SGuardFail -> False;
           SFixityScope _ _ -> False;
           SLocalLambda _ _ body -> go body; SLocalLet _ a b -> go a && go b; SLocalUse _ -> True;
           SGlobal _ _ -> True;
           SWantedScope _ _ -> True;
           SGivenScope _ body -> go body;
           SWantedRefs _ _ -> True;
           SVar _ -> True;
           SConstructor _ -> True;
           SIntLit _ -> True;
           SDoubleLit _ -> True;
           SBoolLit _ -> True;
           SStringLit _ -> True;
           SPrimitive _ -> True;
           SWanted _ _ -> True
         };
  surfaceCore :: SExpr -> Bool;
  surfaceCore expression = case expression of {
    SDeclScope _ body -> surfaceCore body;
    SSourceDefinition body -> surfaceCore body;
    SCallSite _ _ body -> surfaceCore body;
    SLam _ _ body -> surfaceCore body;
    SBindDictionaries _ body -> surfaceCore body;
    SApp f x -> surfaceCore f && surfaceCore x;
    SApplyDictionaries _ _ -> True;
    SLet _ rhs body -> surfaceCore rhs && surfaceCore body;
    SAnn body _ -> surfaceCore body;
    SSignature body _ -> surfaceCore body;
    SChecked _ body -> surfaceCore body;
    SLocalRec ds body -> all (\((,,) _ _ rhs) -> surfaceCore rhs) ds && surfaceCore body;
    SLetRec ds body -> all (\((,,) _ _ rhs) -> surfaceCore rhs) ds && surfaceCore body;
    SCase scrutinee alternatives -> surfaceCore scrutinee &&
      all (\(SAlternative pattern body) -> flatPattern pattern && surfaceCore body) alternatives;
    SEquations _ -> False;
    SDo _ _ -> False;
    SSharedBind _ _ _ _ _ -> False;
    SInfixChain _ _ -> False;
    SLeftSection _ _ -> False;
    SRightSection _ _ -> False;
    SUnaryNeg _ -> False;
    SRecordConstruct _ _ -> False;
    SRecordUpdate _ _ -> False;
    SGuard _ _ _ -> False;
    SGuardFail -> False;
    SFixityScope _ _ -> False;
    SLocalLambda _ _ body -> surfaceCore body; SLocalLet _ a b -> surfaceCore a && surfaceCore b; SLocalUse _ -> True;
    SGlobal _ _ -> True;
    SWantedScope _ _ -> True;
    SGivenScope _ body -> surfaceCore body;
    SWantedRefs _ _ -> True;
    SVar _ -> True;
    SConstructor _ -> True;
    SIntLit _ -> True;
    SDoubleLit _ -> True;
    SBoolLit _ -> True;
    SStringLit _ -> True;
    SPrimitive _ -> True;
    SWanted _ _ -> True
  };
  flatPattern :: SPattern -> Bool;
  flatPattern pattern =
    case pattern of {
      SLocalConstructorPattern _ _ -> True;
      SLocalVariablePattern _ -> True;
      SConstructorPattern _ _ -> True;
      SDefaultPattern _ -> True;
      _ -> False
    };
  lower :: DataEnv -> SExpr -> Fresh SExpr;
  lower = lowerWithNewtypes Set.empty;
  lowerWithNewtypes :: Set String -> DataEnv -> SExpr -> Fresh SExpr;
  lowerWithNewtypes newtypes env expression =
    let {
      go = lowerWithNewtypes newtypes env
    } in
    case expression of {
      SDeclScope ids body -> do { b <- go body; freshPure (SDeclScope ids b) };
      SGivenScope names body -> do { b <- go body; freshPure (SGivenScope names b) };
      SBindDictionaries names body -> do { b <- go body; freshPure (SBindDictionaries names b) };
      SSourceDefinition body -> do { b <- go body; freshPure (SSourceDefinition b) };
      SCallSite name location body -> do { b <- go body; freshPure (SCallSite name location b) };
      SSharedBind _ _ _ _ _ -> freshFail "internal error: shared do escaped metadata lowering";
      SInfixChain _ _ -> freshFail "infix chain escaped frontend lowering";
      SLeftSection _ _ -> freshFail "left operator section escaped frontend lowering";
      SRightSection _ _ -> freshFail "right operator section escaped frontend lowering";
      SUnaryNeg _ -> freshFail "unary negation escaped frontend lowering";
      SRecordConstruct _ _ -> freshFail "record construction escaped frontend lowering";
      SRecordUpdate _ _ -> freshFail "record update escaped frontend lowering";
      SGuard _ _ _ -> do {
        lowered <- lowerGuardRhsWithNewtypes newtypes env expression;
        resolveGuardRhs Nothing lowered
      };
      SGuardFail -> freshFail "non-exhaustive patterns";
      SFixityScope _ _ -> freshFail "local fixity scope escaped frontend lowering";
      SLocalLambda binder a body -> fmap (SLocalLambda binder a) (go body);
      SLocalLet binder rhs body -> do { value <- go rhs; fmap (SLocalLet binder value) (go body) };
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
      SAnn a ty ->
        do {
          value <- go a;
          freshPure (SAnn value ty)
        };
      SSignature a ty ->
        do {
          value <- go a;
          freshPure (SSignature value ty)
        };
      SLocalRec defs body -> do {
        ds <- mapM (\((,,) b mode rhs) -> fmap ((,,) b mode) (go rhs)) defs;
        fmap (SLocalRec ds) (go body)
      };
      SLetRec definitions body ->
        do {
          ds <-
            mapM
              (\((,,) n mode a) ->
                 do {
                   value <- go a;
                   freshPure ((,,) n mode value)
                 })
              definitions;
          b <- go body;
          freshPure (SLetRec ds b)
        };
      SChecked ty a ->
        do {
          value <- go a;
          freshPure (SChecked ty value)
        };
      SEquations [] -> freshFail "function has no equations";
      SEquations rows ->
        let {
          arity =
            case head rows of {
              (,) ps _ -> length ps
            }
        } in
        if not (all (\((,) ps _) -> (length ps == arity)) rows)
        then freshFail "function equations have different arities"
        else case rows of {
               (:) ((,) patterns rhs) [] ->
                 if any hasAnnotatedPattern patterns
                 then lowerSingleEquationWithNewtypes newtypes env patterns rhs
                 else do {
                        names <- freshNames arity "matchValue";
                        body <- matchingForWithNewtypes Nothing newtypes env (map SVar names) rows;
                        freshPure (foldr (\n b -> SLam n Nothing b) body names)
                      };
               _ ->
                 do {
                   names <- freshNames arity "matchValue";
                   body <- matchingForWithNewtypes Nothing newtypes env (map SVar names) rows;
                   freshPure (foldr (\n b -> SLam n Nothing b) body names)
                 }
             };
      SCase a branches ->
        do {
          value <- go a;
          if all (\(SAlternative p b) -> flatPattern p && not (hasGuardedRhs b)) branches &&
             (Set.null newtypes ||
              not (any (\(SAlternative p _) -> isNewtypePattern newtypes p) branches) ||
              isIdentityNewtypeUnwrap newtypes branches)
          then do {
                 lowered <-
                   mapM
                     (\(SAlternative p b) ->
                        do {
                          body <- go b;
                          freshPure (SAlternative p body)
                        })
                     branches;
                 freshPure (SCase value lowered)
               }
          else do {
                 name <- freshName "matchValue";
                 body <-
                   matchingForWithNewtypes Nothing newtypes env ((:) (SVar name) [])
                     (map (\(SAlternative p b) -> (,) ((:) p []) b) branches);
                 freshPure (SLet name value body)
               }
        };
      SDo _ _ -> go (Desugar.desugarDo expression);
      _ -> freshPure expression
    };
  hasAnnotatedPattern :: SPattern -> Bool;
  hasAnnotatedPattern pattern =
    case pattern of {
      SAnnotatedPattern _ _ -> True;
      SLocalAnnotatedPattern _ _ -> True;
      _ -> False
    };
  data SingleParameter =
    PlainParameter String (Maybe SAnnotation) |
    LocalParameter Binder (Maybe SAnnotation);
  wrapSingleParameter :: SingleParameter -> SExpr -> SExpr;
  wrapSingleParameter param body =
    case param of {
      PlainParameter name annotation -> SLam name annotation body;
      LocalParameter binder annotation -> SLocalLambda binder annotation body
    };
  -- Preserve rigid lambda annotations (e.g. Rank-2 parameters) when a
  -- single-clause lambda or equation mixes annotated variables with pattern
  -- parameters.
  lowerSingleEquation :: DataEnv -> [] SPattern -> SExpr -> Fresh SExpr;
  lowerSingleEquation = lowerSingleEquationWithNewtypes Set.empty;
  lowerSingleEquationWithNewtypes :: Set String -> DataEnv -> [] SPattern -> SExpr -> Fresh SExpr;
  lowerSingleEquationWithNewtypes newtypes env patterns rhs =
    let {
      names = concatMap patternVariables patterns;
      slots = map (\(Binder i _) -> V.toInt i) (concatMap Desugar.equationBinders patterns)
    } in
    if (length names /= Set.size (Set.fromList compareString names) ||
        length slots /= IS.size (IS.fromList slots))
    then freshFail "duplicate pattern variable"
    else do {
           classified <-
             mapM
               (\pattern ->
                  case pattern of {
                    SDefaultPattern (Just n) ->
                      freshPure ((,) (PlainParameter n Nothing) Nothing);
                    SDefaultPattern Nothing ->
                      do {
                        name <- freshName "matchValue";
                        freshPure ((,) (PlainParameter name Nothing) Nothing)
                      };
                    SAnnotatedPattern n annotation ->
                      freshPure ((,) (PlainParameter n (Just annotation)) Nothing);
                    SLocalVariablePattern binder ->
                      freshPure ((,) (LocalParameter binder Nothing) Nothing);
                    SLocalAnnotatedPattern binder annotation ->
                      freshPure ((,) (LocalParameter binder (Just annotation)) Nothing);
                    _ ->
                      do {
                        name <- freshName "matchValue";
                        freshPure ((,) (PlainParameter name Nothing) (Just ((,) (SVar name) pattern)))
                      }
                  })
               patterns;
           let {
             binders = map fst classified;
             matched = catMaybes (map snd classified)
           };
           body <-
             if null matched
             then lowerWithNewtypes newtypes env rhs
             else matchingForWithNewtypes Nothing newtypes env (map fst matched) ((:) ((,) (map snd matched) rhs) []);
           freshPure (foldr wrapSingleParameter body binders)
         };
  -- A singleton declaration's complete, unqualified monotype fixes the
  -- scrutinee and the result of each terminal alternative. Other expression
  -- positions continue through ordinary lowering.
  groundDispatchSignature :: SAnnotation -> Bool;
  groundDispatchSignature annotation = let {
    hasInput ty = case ty of {
      SArrow a b -> stringListInput a || hasInput b;
      _ -> False
    }
  } in case annotation of {
    SAnnotation [] ty -> closedSourceMonotype ty && hasInput ty;
    _ -> False
  };
  stringListInput :: SType -> Bool;
  stringListInput ty = case ty of {
    SCon a [SCon b []] -> eqString a "[]" && eqString b "String";
    STypeApp (SCon a []) (SCon b []) -> eqString a "[]" && eqString b "String";
    _ -> False
  };
  groundDispatchBody :: DataEnv -> SAnnotation -> SExpr -> Either String SExpr;
  groundDispatchBody env annotation original = let {
    wrap f action = case action of {
      Just changed -> Just (fmap f changed);
      Nothing -> Nothing
    };
    add scope ref ty = M.insert compareTermRef ref ty scope;
    argument pattern = case pattern of {
      SDefaultPattern (Just n) -> Just (LexicalRef n);
      SLocalVariablePattern binder -> Just (LocalRef binder);
      _ -> Nothing
    };
    consume scope ty patterns = case patterns of {
      [] -> Just ((,) scope ty);
      (:) pat rest -> case (,) (argument pat) ty of {
        (,) (Just ref) (SArrow arg result) -> consume (add scope ref arg) result rest;
        _ -> Nothing
      }
    };
    reference subject = case subject of {
      SVar n -> Just (LexicalRef n);
      SLocalUse binder -> Just (LocalRef binder);
      SGlobal i n -> Just (DeclRef i n);
      SCallSite _ _ b -> reference b;
      _ -> Nothing
    };
    overloaded pat = case pat of {
      SOverloadedStringPattern _ _ _ -> True;
      SIndexedStringPattern _ _ _ -> True;
      SNestedPattern _ ps -> any overloaded ps;
      _ -> False
    };
    visit scope ty value = let {
      lambda ref rebuild body = case ty of {
        SArrow arg result -> wrap rebuild (visit (add scope ref arg) result body);
        _ -> Nothing
      };
      hide ref = M.delete compareTermRef ref scope;
      hideGroup ref defs = foldl (\s ((,,) n _ _) -> M.delete compareTermRef (ref n) s) scope defs
    } in case value of {
      SLam n Nothing body -> lambda (LexicalRef n) (SLam n Nothing) body;
      SLocalLambda binder Nothing body -> lambda (LocalRef binder) (SLocalLambda binder Nothing) body;
      SSourceDefinition b -> wrap SSourceDefinition (visit scope ty b);
      SDeclScope ids b -> case (,) ids b of {
        (,) [i] (SLam n Nothing body) -> lambda (DeclRef i n) (\inner -> SDeclScope ids (SLam n Nothing inner)) body;
        (,) [i] (SLet n rhs body) -> wrap (\inner -> SDeclScope ids (SLet n rhs inner)) (visit (hide (DeclRef i n)) ty body);
        (,) _ (SLetRec defs body) -> if length ids == length defs
          then wrap (\inner -> SDeclScope ids (SLetRec defs inner))
            (visit (foldl (\s ((,) i ((,,) n _ _)) -> M.delete compareTermRef (DeclRef i n) s) scope (zip ids defs)) ty body)
          else wrap (SDeclScope ids) (visit scope ty b);
        _ -> wrap (SDeclScope ids) (visit scope ty b)
      };
      SCallSite n location b -> wrap (SCallSite n location) (visit scope ty b);
      SEquations [((,) patterns b)] -> case consume scope ty patterns of {
        Just ((,) local result) -> wrap (\v -> SEquations [((,) patterns v)]) (visit local result b);
        Nothing -> Nothing
      };
      SLet n rhs b -> wrap (SLet n rhs) (visit (hide (LexicalRef n)) ty b);
      SLocalLet binder rhs b -> wrap (SLocalLet binder rhs) (visit (hide (LocalRef binder)) ty b);
      SLetRec defs b -> wrap (SLetRec defs) (visit (hideGroup LexicalRef defs) ty b);
      SLocalRec defs b -> wrap (SLocalRec defs) (visit (hideGroup LocalRef defs) ty b);
      SCase subject branches -> case reference subject >>= (\ref -> M.lookup compareTermRef ref scope) of {
        Just arg -> if stringListInput arg && any (\(SAlternative p _) -> overloaded p) branches
          then Just (do {
            tmp <- freshName "matchValue";
            body <- matchingFor (Just ty) env [SVar tmp]
              (map (\(SAlternative pat rhs) -> (,) [pat] rhs) branches);
            freshPure (SLet tmp subject body)
          }) else Nothing;
        _ -> Nothing
      };
      _ -> Nothing
    }
  } in case annotation of {
    SAnnotation [] ty -> case visit M.empty ty original of {
      Nothing -> Left "no grounded string dispatch";
      Just _ -> do {
        shared <- Desugar.lowerSharedDo env original;
        case visit M.empty ty shared of {
          Just rewrite -> runFresh (Desugar.allNames shared) rewrite;
          Nothing -> Left "no grounded string dispatch"
        }
      }
    };
    _ -> Left "qualified string dispatch"
  };

  data MatchRow = MatchRow ([] SPattern) SExpr Int;
  matching :: DataEnv -> [] SExpr -> [] ((,) ([] SPattern) SExpr) -> Fresh SExpr;
  matching = matchingFor Nothing;
  matchingFor mode = matchingForWithNewtypes mode Set.empty;
  matchingForWithNewtypes mode newtypes env values equations =
    if any
         (\((,) patterns _) ->
            let {
              names = concatMap patternVariables patterns;
              slots = map (\(Binder i _) -> V.toInt i) (concatMap Desugar.equationBinders patterns)
            } in
            (length names /= Set.size (Set.fromList compareString names) ||
             length slots /= IS.size (IS.fromList slots)))
         equations
    then freshFail "duplicate pattern variable"
    else do {
           rows <-
             mapM
               (\((,) i ((,) ps b)) ->
                  do {
                    body <- if hasGuardedRhs b then lowerGuardRhsWithNewtypes newtypes env b else lowerWithNewtypes newtypes env b;
                    freshPure (MatchRow ps body i)
                  })
               (zip (range 0 (length equations - 1)) equations);
           boundValueShared1 <- matrixWithNewtypes mode newtypes env values rows;
           case boundValueShared1 of {
             (,) body used ->
               do {
                 if (length (nubBy eqInt used) == length rows)
                 then freshPure body
                 else freshFail "unreachable pattern or function equation"
               }
           }
         };
  wild :: SPattern;
  wild = SDefaultPattern Nothing;
  isVariable :: SPattern -> Bool;
  isVariable pattern =
    case pattern of {
      SLocalVariablePattern _ -> True;
      SDefaultPattern _ -> True;
      SAnnotatedPattern _ _ -> True;
      SLocalAnnotatedPattern _ _ -> True;
      _ -> False
    };
  bindPattern :: SExpr -> SPattern -> SExpr -> SExpr;
  bindPattern value pattern body =
    case pattern of {
      SLocalVariablePattern binder -> SLocalLet binder value body;
      SDefaultPattern (Just n) -> SLet n value body;
      SAnnotatedPattern n a -> SLet n (SAnn value a) body;
      SLocalAnnotatedPattern binder a -> SLocalLet binder (SAnn value a) body;
      _ -> body
    };
  constructor :: SPattern -> Maybe ((,) String ([] SPattern));
  constructor pattern =
    case pattern of {
      SLocalConstructorPattern c fields -> Just ((,) c (map (maybe wild SLocalVariablePattern) fields));
      SConstructorPattern c names -> Just ((,) c (map SDefaultPattern names));
      SNestedPattern c ps -> Just ((,) c ps);
      _ -> Nothing
    };
  replace :: forall a. Int -> [] a -> [] a -> [] a;
  replace column fields values =
    append (take column values) (append fields (drop (column + 1) values));
  rowPatterns :: MatchRow -> [] SPattern;
  rowPatterns (MatchRow ps _ _) = ps;
  matrix :: Maybe SType -> DataEnv -> [] SExpr -> [] MatchRow -> Fresh ((,) SExpr ([] Int));
  matrix mode = matrixWithNewtypes mode Set.empty;
  matrixWithNewtypes :: Maybe SType -> Set String -> DataEnv -> [] SExpr -> [] MatchRow -> Fresh ((,) SExpr ([] Int));
  matrixWithNewtypes mode newtypes env values rows = let {
    ordinary = do {
      normalized <- mapM (normalizeRowWithNewtypes newtypes env values) rows;
      matrixReadyWithNewtypes mode newtypes env values normalized
    };
    bareTail (MatchRow patterns body index) = case patterns of {
      (:) (SDefaultPattern Nothing) rest -> Just (MatchRow rest body index);
      _ -> Nothing
    }
  } in case (,) values rows of {
    (,) ((:) _ rest) ((:) _ _) -> case mapM bareTail rows of {
      -- Every row ignores this column. Source binders, generated constructor
      -- fields, row order and fresh names remain owned by their original arms.
      Just shorter -> matrixWithNewtypes mode newtypes env rest shorter;
      Nothing -> ordinary
    };
    _ -> ordinary
  };
  normalizeRow :: DataEnv -> [] SExpr -> MatchRow -> Fresh MatchRow;
  normalizeRow = normalizeRowWithNewtypes Set.empty;
  normalizeRowWithNewtypes :: Set String -> DataEnv -> [] SExpr -> MatchRow -> Fresh MatchRow;
  normalizeRowWithNewtypes newtypes env values (MatchRow patterns body rowIndex) = do {
    result <- foldM
      (\((,) done b) ((,) value pattern) -> do {
        normalized <- normalizePatternWithNewtypes newtypes env value pattern b;
        case normalized of { (,) p rhs -> freshPure ((,) ((:) p done) rhs) }
      }) ((,) [] body) (zip values patterns);
    case result of { (,) ps b -> freshPure (MatchRow (reverse ps) b rowIndex) }
  };
  normalizePattern :: DataEnv -> SExpr -> SPattern -> SExpr -> Fresh ((,) SPattern SExpr);
  normalizePattern = normalizePatternWithNewtypes Set.empty;
  normalizePatternWithNewtypes :: Set String -> DataEnv -> SExpr -> SPattern -> SExpr -> Fresh ((,) SPattern SExpr);
  normalizePatternWithNewtypes newtypes env value pattern body = case pattern of {
    SLocalAsPattern binder inner -> normalizePatternWithNewtypes newtypes env value inner (SLocalLet binder value body);
    SAsPattern name inner -> normalizePatternWithNewtypes newtypes env value inner (SLet name value body);
    SLazyPattern inner -> do { b <- lazyPatternBindingsWithNewtypes newtypes env value inner body; freshPure ((,) wild b) };
    _ -> freshPure ((,) pattern body)
  };
  -- Keep the binding for each delayed projection paired with the reference
  -- packed by the successful match, in pattern order.
  lazyVariables :: SPattern -> [] (Either String Binder);
  lazyVariables pattern = case pattern of {
    SLocalVariablePattern binder -> [Right binder];
    SLocalAnnotatedPattern binder _ -> [Right binder];
    SLocalConstructorPattern _ fields -> map Right (catMaybes fields);
    SLocalAsPattern binder inner -> (:) (Right binder) (lazyVariables inner);
    SAsPattern name inner -> (:) (Left name) (lazyVariables inner);
    SNestedPattern _ fields -> concatMap lazyVariables fields;
    SLazyPattern inner -> lazyVariables inner;
    SInfixPatternChain first items ->
      append (lazyVariables first) (concatMap (\((,) _ p) -> lazyVariables p) items);
    SRecordPattern _ fields -> concatMap (\((,) _ p) -> lazyVariables p) fields;
    _ -> map Left (patternVariables pattern)
  };
  packPatternVariables :: [] String -> SExpr;
  packPatternVariables variables = foldr (\n rest -> SApp (SApp (SConstructor "(,)") (SVar n)) rest)
    (SConstructor "()") variables;
  lazyPatternBindingsWithNewtypes :: Set String -> DataEnv -> SExpr -> SPattern -> SExpr -> Fresh SExpr;
  lazyPatternBindingsWithNewtypes newtypes env value pattern body =
    if isVariable pattern then freshPure (bindPattern value pattern body)
    -- Even a lazy pattern with no bindings constrains the scrutinee type and
    -- required dictionaries. Retain let-polymorphism for projected payloads,
    -- but instantiate the match in an undemanded witness use so its ordinary
    -- class obligations cannot disappear when all pattern binders are unused.
    else do {
      name <- freshName "lazyPatternMatch";
      let {
        variables = lazyVariables pattern;
        reference v = case v of { Left n -> SVar n; Right binder -> SLocalUse binder };
        bind v = case v of { Left n -> SLet n; Right binder -> SLocalLet binder };
        packed = foldr (\v rest -> SApp (SApp (SConstructor "(,)") (reference v)) rest)
                   (SConstructor "()") variables
      };
      cannotFail <- case Desugar.patternCannotFail env pattern of { Left e -> freshFail e; Right result -> freshPure result };
      let {
        fallback = if cannotFail then [] else
          (:) (SAlternative wild (SApp (SPrimitive PPanic) (SStringLit "Irrefutable pattern failed"))) []
      };
      matched <- lowerWithNewtypes newtypes env (SCase value ((:) (SAlternative pattern packed) fallback));
      bindings <- mapM (\((,) i n) -> do {
        projection <- lazyProjection i (SVar name);
        freshPure ((,) n projection)
      }) (zip (range 0 (length variables - 1)) variables);
      witness <- freshName "lazyPatternWitness";
      freshPure (SLet name matched
        (SApp (SLam witness Nothing (foldr (\((,) v p) b -> bind v p b) body bindings)) (SVar name)))
    };
  lazyProjection :: Int -> SExpr -> Fresh SExpr;
  lazyProjection i value = do {
    first <- freshName "lazyPatternHead"; rest <- freshName "lazyPatternTail";
    selected <- if i == 0 then freshPure (SVar first) else lazyProjection (i - 1) (SVar rest);
    freshPure (SCase value ((:)
      (SAlternative (SConstructorPattern "(,)" ((:) (Just first) ((:) (Just rest) []))) selected) []))
  };
  stripGuardCallSite :: SExpr -> SExpr;
  stripGuardCallSite expression = case expression of {
    SCallSite _ _ inner -> stripGuardCallSite inner;
    _ -> expression
  };
  isAlwaysTrueGuard :: SExpr -> Bool;
  isAlwaysTrueGuard cond = case stripGuardCallSite cond of {
    SBoolLit True -> True;
    _ -> False
  };
  -- A bare failure in the default arm cannot be a user-written case.
  -- Keep this scoped match on a guard's success edge through resolution.
  -- Its miss and every failed qualifier in the arm share the same exit.
  guardMatch :: SExpr -> SPattern -> SExpr -> SExpr;
  guardMatch source pat body =
    SCase source [SAlternative pat body, SAlternative wild SGuardFail];
  guardMatchParts :: SExpr -> Maybe ((,,) SExpr SPattern SExpr);
  guardMatchParts expression = case expression of {
    SCase source [SAlternative pat body, SAlternative (SDefaultPattern Nothing) SGuardFail] ->
      case pat of {
        SConstructorPattern _ [Just _] -> Just ((,,) source pat body);
        SLocalConstructorPattern _ [Just _] -> Just ((,,) source pat body);
        _ -> Nothing
      };
    _ -> Nothing
  };
  hasGuardedRhs :: SExpr -> Bool;
  hasGuardedRhs expression = case expression of {
    SGuard _ _ _ -> True;
    SGuardFail -> True;
    SLet _ _ body -> hasGuardedRhs body;
    SLocalLet _ _ body -> hasGuardedRhs body;
    SLetRec _ body -> hasGuardedRhs body;
    SLocalRec _ body -> hasGuardedRhs body;
    SDeclScope _ body -> hasGuardedRhs body;
    SGivenScope _ body -> hasGuardedRhs body;
    SBindDictionaries _ body -> hasGuardedRhs body;
    SSourceDefinition body -> hasGuardedRhs body;
    SCallSite _ _ body -> hasGuardedRhs body;
    SApp (SLam _ Nothing body) _ -> hasGuardedRhs body;
    SApp (SLocalLambda _ Nothing body) _ -> hasGuardedRhs body;
    _ -> False
  };
  guardCanFail :: SExpr -> Bool;
  guardCanFail expression = case expression of {
    SGuard cond body fallback ->
      if isJust (guardMatchParts body) || not (isAlwaysTrueGuard cond)
      then guardCanFail fallback else False;
    SGuardFail -> True;
    SLet _ _ body -> guardCanFail body;
    SLocalLet _ _ body -> guardCanFail body;
    SLetRec _ body -> guardCanFail body;
    SLocalRec _ body -> guardCanFail body;
    SDeclScope _ body -> guardCanFail body;
    SGivenScope _ body -> guardCanFail body;
    SBindDictionaries _ body -> guardCanFail body;
    SSourceDefinition body -> guardCanFail body;
    SCallSite _ _ body -> guardCanFail body;
    SApp (SLam _ Nothing body) _ -> guardCanFail body;
    SApp (SLocalLambda _ Nothing body) _ -> guardCanFail body;
    _ -> False
  };
  lowerGuardRhsWithNewtypes :: Set String -> DataEnv -> SExpr -> Fresh SExpr;
  lowerGuardRhsWithNewtypes newtypes env expression =
    let {
      go = lowerWithNewtypes newtypes env;
      goGuard = lowerGuardRhsWithNewtypes newtypes env;
      -- Fold adjacent Boolean tests up to the next match. A match starts
      -- a new scope for the remaining qualifiers and the result.
      -- Only a known True can be dropped. False must still typecheck its tail.
      goBranch cond body = do {
        c <- go cond;
        case body of {
          SGuard next rhs SGuardFail -> do {
            (,) rest result <- goBranch next rhs;
            freshPure ((,) (if isAlwaysTrueGuard c then rest else choose c rest (SBoolLit False)) result)
          };
          _ -> case guardMatchParts body of {
            Nothing -> fmap ((,) c) (go body);
            Just ((,,) source pat success) -> do {
              -- This subset requires a refutable one-field constructor.
              -- Consult the resolved declaration before creating a strict case.
              case constructor pat of {
                Just ((,) name _) -> do {
                  owners <- freshLift (D.alternativeOwners env [(,) (Just name) 1]);
                  when (isNewtypePattern newtypes pat ||
                        any (\d -> length (D.datatypeConstructors d) < 2) owners)
                    (freshFail ("pattern guard requires a refutable data constructor: " ++ name))
                };
                Nothing -> freshFail "invalid constructor in pattern guard"
              };
              value <- go source;
              k <- goGuard success;
              freshPure ((,) c (guardMatch value pat k))
            }
          }
        }
      }
    } in
    case expression of {
      SGuard cond body fallback -> do {
        (,) c b <- goBranch cond body;
        f <- goGuard fallback;
        freshPure (SGuard c b f)
      };
      SGuardFail -> freshPure SGuardFail;
      SLet n rhs body -> do {
        value <- go rhs;
        fmap (SLet n value) (goGuard body)
      };
      SLocalLet binder rhs body -> do {
        value <- go rhs;
        fmap (SLocalLet binder value) (goGuard body)
      };
      SLetRec definitions body -> do {
        ds <- mapM (\((,,) n mode a) -> fmap ((,,) n mode) (go a)) definitions;
        fmap (SLetRec ds) (goGuard body)
      };
      SLocalRec definitions body -> do {
        ds <- mapM (\((,,) b mode a) -> fmap ((,,) b mode) (go a)) definitions;
        fmap (SLocalRec ds) (goGuard body)
      };
      SDeclScope ids body -> fmap (SDeclScope ids) (goGuard body);
      SGivenScope names body -> fmap (SGivenScope names) (goGuard body);
      SBindDictionaries names body -> fmap (SBindDictionaries names) (goGuard body);
      SSourceDefinition body -> fmap SSourceDefinition (goGuard body);
      SCallSite n location body -> fmap (SCallSite n location) (goGuard body);
      SApp (SLam witness Nothing body) arg ->
        if hasGuardedRhs body
        then do {
          a <- go arg;
          b <- goGuard body;
          freshPure (SApp (SLam witness Nothing b) a)
        } else go expression;
      SApp (SLocalLambda witness Nothing body) arg ->
        if hasGuardedRhs body
        then do {
          a <- go arg;
          b <- goGuard body;
          freshPure (SApp (SLocalLambda witness Nothing b) a)
        } else go expression;
      _ -> go expression
    };
  resolveGuardRhs :: Maybe SExpr -> SExpr -> Fresh SExpr;
  resolveGuardRhs fallbackExpr expression = case expression of {
    SGuard cond body next -> case guardMatchParts body of {
      Just ((,,) source pat success) -> do {
        -- Bind the next branch once outside the pattern. Even a True
        -- prefix cannot make the match exhaustive.
        rest <- resolveGuardRhs fallbackExpr next;
        name <- freshName "guardNext";
        let { miss = SVar name };
        hit <- resolveGuardRhs (Just miss) success;
        let { matched = SCase source [SAlternative pat hit, SAlternative wild miss] };
        freshPure (SLet name rest (if isAlwaysTrueGuard cond then matched else choose cond matched miss))
      };
      Nothing ->
        if isAlwaysTrueGuard cond
        then case next of {
               SGuardFail -> freshPure body;
               _ -> freshFail "unreachable guard branch"
             }
        else do {
               rest <- resolveGuardRhs fallbackExpr next;
               freshPure (choose cond body rest)
             }
    };
    SGuardFail ->
      case fallbackExpr of {
        Just failRef -> freshPure failRef;
        Nothing -> freshFail "non-exhaustive patterns"
      };
    SLet n rhs body -> fmap (SLet n rhs) (resolveGuardRhs fallbackExpr body);
    SLocalLet binder rhs body -> fmap (SLocalLet binder rhs) (resolveGuardRhs fallbackExpr body);
    SLetRec definitions body -> fmap (SLetRec definitions) (resolveGuardRhs fallbackExpr body);
    SLocalRec definitions body -> fmap (SLocalRec definitions) (resolveGuardRhs fallbackExpr body);
    SDeclScope ids body -> fmap (SDeclScope ids) (resolveGuardRhs fallbackExpr body);
    SGivenScope names body -> fmap (SGivenScope names) (resolveGuardRhs fallbackExpr body);
    SBindDictionaries names body -> fmap (SBindDictionaries names) (resolveGuardRhs fallbackExpr body);
    SSourceDefinition body -> fmap SSourceDefinition (resolveGuardRhs fallbackExpr body);
    SCallSite n location body -> fmap (SCallSite n location) (resolveGuardRhs fallbackExpr body);
    SApp (SLam witness Nothing body) arg ->
      if hasGuardedRhs body
      then fmap (\b -> SApp (SLam witness Nothing b) arg) (resolveGuardRhs fallbackExpr body)
      else freshPure expression;
    SApp (SLocalLambda witness Nothing body) arg ->
      if hasGuardedRhs body
      then fmap (\b -> SApp (SLocalLambda witness Nothing b) arg) (resolveGuardRhs fallbackExpr body)
      else freshPure expression;
    _ -> freshPure expression
  };
  mapGuardLeaves :: (SExpr -> SExpr) -> SExpr -> SExpr;
  mapGuardLeaves f expression = case expression of {
    SGuard cond body fallback -> let {
      hit = case guardMatchParts body of {
        Just ((,,) source pat success) -> guardMatch source pat (mapGuardLeaves f success);
        Nothing -> f body
      }
    } in SGuard cond hit (mapGuardLeaves f fallback);
    SGuardFail -> SGuardFail;
    SLet n rhs body -> SLet n rhs (mapGuardLeaves f body);
    SLocalLet binder rhs body -> SLocalLet binder rhs (mapGuardLeaves f body);
    SLetRec definitions body -> SLetRec definitions (mapGuardLeaves f body);
    SLocalRec definitions body -> SLocalRec definitions (mapGuardLeaves f body);
    SDeclScope ids body -> SDeclScope ids (mapGuardLeaves f body);
    SGivenScope names body -> SGivenScope names (mapGuardLeaves f body);
    SBindDictionaries names body -> SBindDictionaries names (mapGuardLeaves f body);
    SSourceDefinition body -> SSourceDefinition (mapGuardLeaves f body);
    SCallSite n location body -> SCallSite n location (mapGuardLeaves f body);
    SApp (SLam witness Nothing body) arg ->
      if hasGuardedRhs body then SApp (SLam witness Nothing (mapGuardLeaves f body)) arg else f expression;
    SApp (SLocalLambda witness Nothing body) arg ->
      if hasGuardedRhs body then SApp (SLocalLambda witness Nothing (mapGuardLeaves f body)) arg else f expression;
    _ -> f expression
  };
  matrixReadyWithNewtypes :: Maybe SType -> Set String -> DataEnv -> [] SExpr -> [] MatchRow -> Fresh ((,) SExpr ([] Int));
  matrixReadyWithNewtypes mode newtypes env values rows =
    case rows of {
      [] -> freshFail "non-exhaustive patterns";
      (:) (MatchRow firstPatterns firstBody firstIndex) restRows ->
        if any (\row -> (length (rowPatterns row) /= length values)) rows
        then freshFail "function equations have different arities"
        else if all isVariable firstPatterns
             then if guardCanFail firstBody
                  then case restRows of {
                         [] -> freshFail "non-exhaustive patterns";
                         _ -> do {
                           boundFallback <- matrixWithNewtypes mode newtypes env values restRows;
                           case boundFallback of {
                             (,) fallbackExpr usedRest -> do {
                               failName <- freshName "guardFallback";
                               guardedBody <- resolveGuardRhs (Just (SVar failName)) firstBody;
                               let {
                                 bound =
                                   foldr (\((,) value pattern) b -> bindPattern value pattern b)
                                     guardedBody (zip values firstPatterns)
                               };
                               freshPure ((,) (SLet failName fallbackExpr bound) ((:) firstIndex usedRest))
                             }
                           }
                         }
                       }
                  else do {
                         resolvedBody <-
                           if hasGuardedRhs firstBody
                           then resolveGuardRhs Nothing firstBody
                           else freshPure firstBody;
                         freshPure
                           ((,)
                              (foldr (\((,) value pattern) b -> bindPattern value pattern b) resolvedBody
                                 (zip values firstPatterns))
                              ((:) firstIndex []))
                       }
             else let {
                    column = length (takeWhile isVariable firstPatterns)
                  } in
                  let {
                    value = index values column
                  } in
                  let {
                    patterns =
                      filter (\p -> not (isVariable p))
                        (map (\row -> index (rowPatterns row) column) rows)
                  } in
                  let {
                    defaults =
                      concatMap
                        (\(MatchRow ps b i) ->
                           let {
                             p = index ps column
                           } in
                           if isVariable p
                           then (:) (MatchRow (replace column [] ps) (bindPattern value p b) i)
                                  []
                           else [])
                        rows
                  } in
                  case head patterns of {
                    SLocalConstructorPattern _ _ ->
                      constructorsMatrixWithNewtypes mode newtypes env column value values rows patterns defaults;
                    SConstructorPattern _ _ ->
                      constructorsMatrixWithNewtypes mode newtypes env column value values rows patterns defaults;
                    SNestedPattern _ _ ->
                      constructorsMatrixWithNewtypes mode newtypes env column value values rows patterns defaults;
                    SBoolPattern _ ->
                      if not (all isBool patterns)
                      then freshFail "mixed literal pattern types"
                      else do {
                             boundValueShared3 <-
                               literalBranchWithNewtypes mode newtypes env column values rows (SBoolPattern True);
                             case boundValueShared3 of {
                               (,) yes usedYes ->
                                 do {
                                   boundValueShared2 <-
                                     literalBranchWithNewtypes mode newtypes env column values rows (SBoolPattern False);
                                   case boundValueShared2 of {
                                     (,) no usedNo ->
                                       do {
                                         freshPure
                                           ((,) (choose value yes no) (append usedYes usedNo))
                                       }
                                   }
                                 }
                             }
                           };
                    SIntPattern _ ->
                      literalMatrixWithNewtypes mode newtypes env column values rows defaults patterns isInt (SPrimitive PEqInt)
                        (\p ->
                           case p of {
                             SIntPattern n -> SIntLit n;
                             _ -> value
                           });
                    SIndexedStringPattern _ _ _ -> overloadedStringMatrixWithNewtypes mode newtypes env column values rows;
                    SOverloadedStringPattern _ _ _ ->
                      overloadedStringMatrixWithNewtypes mode newtypes env column values rows;
                    SStringPattern _ ->
                      literalMatrixWithNewtypes mode newtypes env column values rows defaults patterns isString (SPrimitive PEqString)
                        (\p ->
                           case p of {
                             SStringPattern s -> SStringLit s;
                             _ -> value
                           });
                    _ -> freshFail "invalid pattern matrix"
                  }
    };
  completeConstructorFamily :: DataEnv -> [] String -> Bool;
  completeConstructorFamily env names = case names of {
    [] -> False;
    (:) first _ -> case D.lookupConstructor env first of {
      Left _ -> False;
      Right ((,) declaration _) ->
        all (\c -> elem eqString (D.constructorName c) names) (D.datatypeConstructors declaration) &&
        all (\name -> case D.lookupConstructor env name of {
          Left _ -> False;
          Right ((,) owner _) -> eqString (D.datatypeName owner) (D.datatypeName declaration)
        }) names
    }
  };
  constructorsMatrixWithNewtypes :: Maybe SType -> Set String -> DataEnv -> Int ->
                        SExpr ->
                        [] SExpr ->
                        [] MatchRow ->
                        [] SPattern -> [] MatchRow -> Fresh ((,) SExpr ([] Int));
  constructorsMatrixWithNewtypes mode newtypes env column value values rows patterns defaults =
    if not
         (all
            (\p ->
               case constructor p of {
                 Nothing -> False;
                 Just _ -> True
               })
            patterns)
    then freshFail "mixed constructor and literal patterns"
    else do {
           let {
             names =
               nubBy eqString
                 (map
                    (\p ->
                       case constructor p of {
                         Just ((,) c _) -> c;
                         Nothing -> ""
                       })
                    patterns)
           };
           case names of {
             (:) ctor [] ->
               if Set.member compareString ctor newtypes
               then let {
                      arities =
                        concatMap
                          (\p ->
                             case constructor p of {
                               Just ((,) n ps) -> if eqString ctor n then (:) (length ps) [] else [];
                               Nothing -> []
                             })
                          patterns
                    } in
                    if not (all (eqInt 1) arities)
                    then freshFail ("constructor pattern arity mismatch: " ++ ctor)
                    else do {
                           unwrapped <- freshName "newtypeValue";
                           payload <- freshName "newtypeField";
                           witness <- freshName "newtypeWitness";
                           let {
                             specialized = concatMap (specializeRow column value ctor 1) rows
                           };
                           matched <- matrixWithNewtypes mode newtypes env (replace column ((:) (SVar unwrapped) []) values) specialized;
                           case matched of {
                             (,) body used ->
                               let {
                                 unwrapExpr = SCase value ((:) (SAlternative (SConstructorPattern ctor ((:) (Just payload) [])) (SVar payload)) [])
                               } in
                               freshPure ((,) (SLet unwrapped unwrapExpr (SApp (SLam witness Nothing body) (SVar unwrapped))) used)
                           }
                         }
               else constructorsMatrixOrdinary mode newtypes env column value values rows patterns defaults names;
             _ -> constructorsMatrixOrdinary mode newtypes env column value values rows patterns defaults names
           }
         };
  constructorsMatrixOrdinary :: Maybe SType -> Set String -> DataEnv -> Int ->
                        SExpr ->
                        [] SExpr ->
                        [] MatchRow ->
                        [] SPattern -> [] MatchRow -> [] String -> Fresh ((,) SExpr ([] Int));
  constructorsMatrixOrdinary mode newtypes env column value values rows patterns defaults names =
    do {
      branches <- mapM (constructorBranchWithNewtypes mode newtypes env column value values rows patterns) names;
      fallback <-
        if (null defaults || completeConstructorFamily env names)
        then freshPure []
        else do {
               boundValueShared4 <- matrixWithNewtypes mode newtypes env (replace column [] values) defaults;
               case boundValueShared4 of {
                 (,) body used ->
                   do {
                     freshPure
                       ((:) ((,) (SAlternative (SDefaultPattern Nothing) body) used) [])
                   }
               }
             };
      let {
        alternatives = append branches fallback
      };
      freshPure ((,) (SCase value (map fst alternatives)) (concatMap snd alternatives))
    };
  constructorBranchWithNewtypes :: Maybe SType -> Set String -> DataEnv -> Int ->
                       SExpr ->
                       [] SExpr ->
                       [] MatchRow ->
                       [] SPattern -> String -> Fresh ((,) SAlternative ([] Int));
  constructorBranchWithNewtypes mode newtypes env column value values rows patterns name =
    let {
      arities =
        concatMap
          (\p ->
             case constructor p of {
               Just ((,) n ps) -> if eqString name n then (:) (length ps) [] else [];
               Nothing -> []
             })
          patterns
    } in
    case arities of {
      [] -> freshFail "invalid constructor specialization";
      (:) arity rest ->
        if not (all (eqInt arity) rest)
        then freshFail ("constructor pattern arity mismatch: " ++ name)
        else do {
               names <- freshNames arity "matchValue";
               let {
                 specialized = concatMap (specializeRow column value name arity) rows
               };
               boundValueShared5 <- matrixWithNewtypes mode newtypes env (replace column (map SVar names) values) specialized;
               case boundValueShared5 of {
                 (,) body used ->
                   do {
                     freshPure
                       ((,) (SAlternative (SConstructorPattern name (map Just names)) body) used)
                   }
               }
             }
    };
  specializeRow :: Int -> SExpr -> String -> Int -> MatchRow -> [] MatchRow;
  specializeRow column value name arity (MatchRow ps b i) =
    let {
      pattern = index ps column
    } in
    case constructor pattern of {
      Just ((,) n fields) ->
        if eqString name n then (:) (MatchRow (replace column fields ps) b i) [] else [];
      Nothing ->
        if isVariable pattern
        then (:)
               (MatchRow (replace column (replicate arity wild) ps) (bindPattern value pattern b) i)
               []
        else []
    };
  isBool :: SPattern -> Bool;
  isBool p =
    case p of {
      SBoolPattern _ -> True;
      _ -> False
    };
  isInt :: SPattern -> Bool;
  isInt p =
    case p of {
      SIntPattern _ -> True;
      _ -> False
    };
  isString :: SPattern -> Bool;
  isString p =
    case p of {
      SStringPattern _ -> True;
      _ -> False
    };
  -- Unlike primitive literals, two distinct overloaded string spellings can
  -- compare equal. Preserve row order and retry ALL later rows when another
  -- column fails; lexical partitioning here silently changes user Eq behavior.
  -- Scalar fast path avoids a surface node per ordinary source character.
  sourceStringExpression :: SourceString -> SExpr;
  sourceStringExpression literal = case literal of {
    ScalarString text -> SApp (SPrimitive PTextToChars) (SStringLit text);
    CharString codes -> foldr
      (\code rest -> SApp (SApp (SConstructor ":")
        (SApp (SPrimitive PCharFromCode) (SIntLit code))) rest)
      (SConstructor "[]") codes
  };
  eqSourceString :: SourceString -> SourceString -> Bool;
  eqSourceString a b = case a of {
    ScalarString x -> case b of { ScalarString y -> eqString x y; _ -> False };
    CharString x -> case b of { CharString y -> eqList eqInt x y; _ -> False }
  };
  overloadedStringMatrixWithNewtypes :: Maybe SType -> Set String -> DataEnv -> Int -> [] SExpr -> [] MatchRow -> Fresh ((,) SExpr ([] Int));
  overloadedStringMatrixWithNewtypes mode newtypes env column values rows =
    case rows of {
      [] -> freshFail "non-exhaustive patterns";
      (:) (MatchRow patterns body rowIndex) rest ->
        let { compareLiteral text equality conversion = do {
            fallbackResult <- matrixWithNewtypes mode newtypes env values rest;
            case fallbackResult of {
              (,) fallback usedRest -> do {
                let { check yes no = matrixWithNewtypes mode newtypes env values
                        ((:) (MatchRow (replace column ((:) wild []) patterns) yes rowIndex)
                          ((:) (MatchRow (replicate (length values) wild) no (-1)) []));
                      condition = SApp (SApp (referenceExpr equality) (index values column))
                                (SApp (referenceExpr conversion) (sourceStringExpression text));
                      used items = append (filter (\i -> i /= (-1)) items) usedRest;
                      empty = SConstructor "[]";
                      single = mapGuardLeaves (\leaf -> SApp (SApp (SConstructor ":") leaf) empty) body;
                      remaining = replace column [wild] patterns;
                      -- Synthetic rows already carry the cheap miss marker.
                      direct = all isVariable remaining || case rest of {
                        [MatchRow _ _ i] -> i < 0;
                        _ -> False
                      }
                } in if direct then
                    if guardCanFail body
                    then do {
                      failName <- freshName "stringMatchFallback";
                      result <- check body (SVar failName);
                      case result of { (,) matched seen ->
                        freshPure ((,) (SLet failName fallback (choose condition matched (SVar failName))) (used seen)) }
                    } else do {
                      result <- check body fallback;
                      case result of { (,) matched seen ->
                        freshPure ((,) (choose condition matched fallback) (used seen)) }
                    }
                  else case mode of {
                    Just ty -> do {
                      n <- freshName "matchFallback";
                      ignored <- freshName "matchUnused";
                      let { later = SApp (SVar n) (SConstructor "()") };
                      result <- check body later;
                      case result of { (,) matched seen ->
                        freshPure ((,) (SApp (SLam n (Just (SAnnotation [] (SArrow (SCon "()" []) ty)))
                          (choose condition matched later)) (SLam ignored Nothing fallback)) (used seen)) }
                    };
                    Nothing -> do {
                    -- Match the rest of this row to a singleton (hit) or empty
                    -- list (miss). Only the miss arm contains the later rows.
                    name <- freshName "patternHit";
                    result <- check single empty;
                    case result of { (,) matched seen ->
                      freshPure ((,) (SCase (choose condition matched empty)
                        [SAlternative (SConstructorPattern "[]" []) fallback,
                         SAlternative (SConstructorPattern ":" [Just name,Nothing]) (SVar name)]) (used seen)) }
                  }
                  }
              }
            }
          } } in case index patterns column of {
          SOverloadedStringPattern text eq from -> compareLiteral text (LexicalRef eq) (LexicalRef from);
          SIndexedStringPattern text eq from -> compareLiteral text eq from;
          _ -> freshFail "invalid overloaded string pattern row"
        }
    };
  isOverloadedString :: SPattern -> Bool;
  isOverloadedString p =
    case p of {
      SOverloadedStringPattern _ _ _ -> True;
      SIndexedStringPattern _ _ _ -> True;
      _ -> False
    };
  eqLiteral :: SPattern -> SPattern -> Bool;
  eqLiteral p q =
    case p of {
      SIntPattern n ->
        case q of {
          SIntPattern m -> (n == m);
          _ -> False
        };
      SIndexedStringPattern n eq from -> case q of {
        SIndexedStringPattern m eq2 from2 -> eqSourceString n m && eqTermRef eq eq2 && eqTermRef from from2;
        _ -> False
      };
      SOverloadedStringPattern n eq from ->
        case q of {
          SOverloadedStringPattern m eq2 from2 ->
            (eqSourceString n m && (eqString eq eq2 && eqString from from2));
          _ -> False
        };
      SStringPattern n ->
        case q of {
          SStringPattern m -> eqString n m;
          _ -> False
        };
      SBoolPattern n ->
        case q of {
          SBoolPattern m -> if n then m else not m;
          _ -> False
        };
      _ -> False
    };
  literalBranchWithNewtypes :: Maybe SType -> Set String -> DataEnv -> Int -> [] SExpr -> [] MatchRow -> SPattern -> Fresh ((,) SExpr ([] Int));
  literalBranchWithNewtypes mode newtypes env column values rows literal =
    let {
      value = index values column
    } in
    matrixWithNewtypes mode newtypes env (replace column [] values)
      (concatMap
         (\(MatchRow ps b i) ->
            let {
              p = index ps column
            } in
            if (eqLiteral p literal || isVariable p)
            then (:) (MatchRow (replace column [] ps) (bindPattern value p b) i) []
            else [])
         rows);
  literalMatrixWithNewtypes :: Maybe SType -> Set String -> DataEnv -> Int ->
                   [] SExpr ->
                   [] MatchRow ->
                   [] MatchRow ->
                   [] SPattern ->
                   (SPattern -> Bool) ->
                   SExpr -> (SPattern -> SExpr) -> Fresh ((,) SExpr ([] Int));
  literalMatrixWithNewtypes mode newtypes env column values rows defaults patterns predicate equality literalValue =
    if not (all predicate patterns)
    then freshFail "mixed literal pattern types"
    else do {
           fallback <- matrixWithNewtypes mode newtypes env (replace column [] values) defaults;
           foldM
             (\((,) rest used) pattern ->
                do {
                  boundValueShared6 <- literalBranchWithNewtypes mode newtypes env column values rows pattern;
                  case boundValueShared6 of {
                    (,) body nextUsed ->
                      do {
                        let {
                          condition =
                            SApp (SApp equality (index values column))
                              (literalValue pattern)
                        };
                        freshPure ((,) (choose condition body rest) (append used nextUsed))
                      }
                  }
                })
             fallback
             (reverse (nubBy eqLiteral patterns))
         };
  choose :: SExpr -> SExpr -> SExpr -> SExpr;
  choose condition yes no = SApp (SApp (SApp (SPrimitive PIfThenElse) condition) yes) no;
  -- Simplify raw field constraints on derived instances (marked by the
  -- explicit "$MLF.Derived" origin sentinel) against visible instances
  -- (builtin, external, and co-derived local instances) to minimal
  -- Haskell 2010 variable contexts.
  isDerivedOrigin :: SPredicate -> Bool;
  isDerivedOrigin (SPredicate cls args) = eqString cls "$MLF.Derived" && null args;
  isDerivedInstance :: SInstanceDecl -> Bool;
  isDerivedInstance (SInstanceDecl _ ctx _ _ _) = any isDerivedOrigin ctx;
  eqSTypeBasic :: SType -> SType -> Bool;
  eqSTypeBasic a b =
    case (,) a b of {
      (,) (STVar x) (STVar y) -> eqString x y;
      (,) SBottom SBottom -> True;
      (,) (SCon n1 xs) (SCon n2 ys) -> eqString n1 n2 && eqList eqSTypeBasic xs ys;
      (,) (STypeApp f1 a1) (STypeApp f2 a2) -> eqSTypeBasic f1 f2 && eqSTypeBasic a1 a2;
      (,) (SArrow a1 b1) (SArrow a2 b2) -> eqSTypeBasic a1 a2 && eqSTypeBasic b1 b2;
      _ -> False
    };
  eqSPredBasic :: SPredicate -> SPredicate -> Bool;
  eqSPredBasic (SPredicate c1 as1) (SPredicate c2 as2) =
    eqString c1 c2 && eqList eqSTypeBasic as1 as2;
  compareListBy :: forall a. (a -> a -> Int) -> [] a -> [] a -> Int;
  compareListBy cmp xs ys =
    case (,) xs ys of {
      (,) [] [] -> 0;
      (,) [] _ -> 0 - 1;
      (,) _ [] -> 1;
      (,) ((:) a ar) ((:) b br) ->
        let { c = cmp a b } in
        if c == 0 then compareListBy cmp ar br else c
    };
  compareSTypeBasic :: Map String Int -> SType -> SType -> Int;
  compareSTypeBasic varOrder a b =
    let {
      tag ty =
        case ty of {
          STVar _ -> 0;
          SBottom -> 1;
          SCon _ _ -> 2;
          STypeApp _ _ -> 3;
          SArrow _ _ -> 4;
          _ -> 5
        };
      ta = tag a;
      tb = tag b
    } in
    if ta /= tb then compareInt ta tb
    else case (,) a b of {
           (,) (STVar x) (STVar y) ->
             let {
               ox = M.findWithDefault compareString (0 - 1) x varOrder;
               oy = M.findWithDefault compareString (0 - 1) y varOrder
             } in
             if ox /= oy then compareInt ox oy else compareString x y;
           (,) (SCon n1 xs) (SCon n2 ys) ->
             let { cn = compareString n1 n2 } in
             if cn /= 0 then cn else compareListBy (compareSTypeBasic varOrder) xs ys;
           (,) (STypeApp f1 a1) (STypeApp f2 a2) ->
             let { cf = compareSTypeBasic varOrder f1 f2 } in
             if cf /= 0 then cf else compareSTypeBasic varOrder a1 a2;
           (,) (SArrow a1 b1) (SArrow a2 b2) ->
             let { ca = compareSTypeBasic varOrder a1 a2 } in
             if ca /= 0 then ca else compareSTypeBasic varOrder b1 b2;
           _ -> 0
         };
  compareSPredBasic :: Map String Int -> SPredicate -> SPredicate -> Int;
  compareSPredBasic varOrder (SPredicate c1 as1) (SPredicate c2 as2) =
    let { cc = compareString c1 c2 } in
    if cc /= 0 then cc else compareListBy (compareSTypeBasic varOrder) as1 as2;
  matchHeadType :: Map String SType -> SType -> SType -> Maybe (Map String SType);
  matchHeadType subst pat target =
    case pat of {
      STVar v ->
        case M.lookup compareString v subst of {
          Nothing -> Just (M.insert compareString v target subst);
          Just prev -> if eqSTypeBasic prev target then Just subst else Nothing
        };
      SBottom -> case target of { SBottom -> Just subst; _ -> Nothing };
      SCon n1 as1 ->
        case target of {
          SCon n2 as2 ->
            if eqString n1 n2 && length as1 == length as2
            then matchHeadTypes subst as1 as2
            else Nothing;
          _ -> Nothing
        };
      STypeApp f1 a1 ->
        case target of {
          STypeApp f2 a2 ->
            case matchHeadType subst f1 f2 of {
              Nothing -> Nothing;
              Just s1 -> matchHeadType s1 a1 a2
            };
          _ -> Nothing
        };
      SArrow a1 b1 ->
        case target of {
          SArrow a2 b2 ->
            case matchHeadType subst a1 a2 of {
              Nothing -> Nothing;
              Just s1 -> matchHeadType s1 b1 b2
            };
          _ -> Nothing
        };
      _ -> Nothing
    };
  matchHeadTypes :: Map String SType -> [] SType -> [] SType -> Maybe (Map String SType);
  matchHeadTypes subst ps ts =
    case (,) ps ts of {
      (,) [] [] -> Just subst;
      (,) ((:) p pr) ((:) t tr) ->
        case matchHeadType subst p t of {
          Nothing -> Nothing;
          Just s1 -> matchHeadTypes s1 pr tr
        };
      _ -> Nothing
    };
  substSTypeBasic :: Map String SType -> SType -> SType;
  substSTypeBasic subst ty =
    case ty of {
      STVar v -> M.findWithDefault compareString ty v subst;
      SArrow a b -> SArrow (substSTypeBasic subst a) (substSTypeBasic subst b);
      SCon n as -> SCon n (map (substSTypeBasic subst) as);
      STypeApp f a -> STypeApp (substSTypeBasic subst f) (substSTypeBasic subst a);
      SForall fl v b body ->
        let { s' = M.delete compareString v subst } in
        SForall fl v (substSTypeBasic subst b) (substSTypeBasic s' body);
      SQualified ps body ->
        SQualified (map (\(SPredicate c as) -> SPredicate c (map (substSTypeBasic subst) as)) ps)
          (substSTypeBasic subst body);
      _ -> ty
    };
  directSupers :: Map String SClassDecl -> SPredicate -> [] SPredicate;
  directSupers classMap (SPredicate c args) =
    case M.lookup compareString c classMap of {
      Just (SClassDecl _ params supers _) ->
        if length params == length args
        then let { s = M.fromList compareString (zip (map fst params) args) } in
             map (\(SPredicate sc sargs) -> SPredicate sc (map (substSTypeBasic s) sargs)) supers
        else [];
      Nothing -> []
    };
  strictSuperClosure :: Map String SClassDecl -> SPredicate -> [] SPredicate;
  strictSuperClosure classMap seed =
    let {
      go budget seen acc work =
        if budget <= 0
        then acc
        else case work of {
               [] -> acc;
               (:) p rest ->
                 if elem eqSPredBasic p seen
                 then go budget seen acc rest
                 else go (budget - 1) ((:) p seen) ((:) p acc) (append (directSupers classMap p) rest)
             }
    } in go 256 ((:) seed []) [] (directSupers classMap seed);
  pruneEntailedPredicates :: Map String SClassDecl -> [] SPredicate -> [] SPredicate;
  pruneEntailedPredicates classMap preds =
    let {
      unique = nubBy eqSPredBasic preds;
      supersOf = map (\p -> (,) p (strictSuperClosure classMap p)) unique;
      entails q p =
        case find (\((,) x _) -> eqSPredBasic x q) supersOf of {
          Just ((,) _ ps) -> elem eqSPredBasic p ps;
          Nothing -> False
        };
      go kept remaining =
        case remaining of {
          [] -> reverse kept;
          (:) p rest ->
            if any (\other -> entails other p) (append kept rest)
            then go kept rest
            else go ((:) p kept) rest
        }
    } in go [] unique;
  simplifyDerivedInstances :: [] SClassDecl ->
                              [] ((,) String SInstanceDecl) ->
                              Map String (Set String) ->
                              [] ((,) String SInstanceDecl) ->
                              Either String ([] ((,) String SInstanceDecl));
  simplifyDerivedInstances classes externalInstances reach localInstances =
    if not (any (\((,) _ inst) -> isDerivedInstance inst) localInstances)
    then Right localInstances
    else let {
      classMap = M.fromList compareString (map (\d@(SClassDecl n _ _ _) -> (,) n d) classes);
      visible owner target =
        if M.null reach then True
        else Set.member compareString target (M.findWithDefault compareString (Set.singleton owner) owner reach);
      isParamVar paramSet ty =
        case ty of {
          STVar v -> Set.member compareString v paramSet;
          _ -> False
        };
      meta =
        map
          (\((,) owner inst@(SInstanceDecl _ ctx cls headArgs _)) ->
             let { isDer = isDerivedInstance inst } in
             (,,,) owner inst isDer
               (if isDer
                then append (filter (\p -> not (isDerivedOrigin p)) ctx)
                       (strictSuperClosure classMap (SPredicate cls headArgs))
                else []))
          localInstances;
      initialCtxs =
        map (\((,,,) _ (SInstanceDecl _ ctx _ _ _) isDer _) -> if isDer then [] else ctx) meta;
      findMatch avail cls args =
        case avail of {
          [] -> Nothing;
          (:) (SInstanceDecl _ cctx ccls chead _) rest ->
            if eqString ccls cls && length chead == length args
            then case matchHeadTypes M.empty chead args of {
                   Just subst -> Just ((,) cctx subst);
                   Nothing -> findMatch rest cls args
                 }
            else findMatch rest cls args
        };
      reduceWork stepsLeft paramSet avail seen acc work =
        case work of {
          [] -> Right acc;
          (:) ((,) depth p@(SPredicate cls args)) rest ->
            if elem eqSPredBasic p seen
            then reduceWork stepsLeft paramSet avail seen acc rest
            else if stepsLeft <= 0 || depth > 64
            then Left ("derived instance context simplification exceeded reduction limit for " ++ cls)
            else let { seen' = (:) p seen } in
                 if not (null args) && all (isParamVar paramSet) args
                 then let { acc' = if elem eqSPredBasic p acc then acc else (:) p acc } in
                      reduceWork stepsLeft paramSet avail seen' acc' rest
                 else case findMatch avail cls args of {
                        Just ((,) cctx subst) ->
                          let {
                            expanded =
                              map (\(SPredicate pc pas) -> (,) (depth + 1) (SPredicate pc (map (substSTypeBasic subst) pas))) cctx
                          } in
                          reduceWork (stepsLeft - 1) paramSet avail seen' acc (append expanded rest);
                        Nothing -> reduceWork stepsLeft paramSet avail seen' acc rest
                      }
        };
      orderPreds vars preds =
        let {
          pruned = pruneEntailedPredicates classMap (nubBy eqSPredBasic preds);
          varOrder =
            M.fromList compareString
              (zip (map fst vars) (if null vars then [] else range 0 (length vars - 1)));
          varSet = Set.fromList compareString (map fst vars);
          isSingleParam p =
            case p of {
              SPredicate _ ((:) (STVar w) []) -> Set.member compareString w varSet;
              _ -> False
            };
          forParam ((,) v _) =
            sortBy (\(SPredicate c1 _) (SPredicate c2 _) -> compareString c1 c2)
              (filter (\p -> case p of { SPredicate _ ((:) (STVar w) []) -> eqString v w; _ -> False }) pruned);
          multi =
            sortBy (compareSPredBasic varOrder)
              (filter (\p -> not (isSingleParam p)) pruned)
        } in append (concatMap forParam vars) multi;
      derivedCount = length (filter (\((,,,) _ _ isDer _) -> isDer) meta);
      varBudget =
        sum (map (\((,,,) _ (SInstanceDecl vs _ _ _ _) isDer _) -> if isDer then max 1 (length vs) else 0) meta);
      fixLimit = max 64 (varBudget * max 1 (length classes) * 4 + derivedCount * 4 + 16);
      iterateFix limit currentCtxs =
        do {
          let {
            currentLocals =
              zipWith
                (\((,,,) owner (SInstanceDecl vars _ cls headArgs methods) _ _) ctx ->
                   (,) owner (SInstanceDecl vars ctx cls headArgs methods))
                meta
                currentCtxs;
            allPool = append externalInstances currentLocals
          };
          nextCtxs <-
            traverseEither
              (\((,) ((,,,) owner (SInstanceDecl vars _ _ _ _) isDer rawWanted) oldCtx) ->
                 if not isDer
                 then Right oldCtx
                 else do {
                   let {
                     paramSet = Set.fromList compareString (map fst vars);
                     avail = map snd (filter (\((,) instOwner _) -> visible owner instOwner) allPool);
                     stepLimit = max 512 (length rawWanted * 16)
                   };
                   reduced <- reduceWork stepLimit paramSet avail [] [] (map (\p -> (,) 0 p) rawWanted);
                   Right (orderPreds vars reduced)
                 })
              (zip meta currentCtxs);
          if eqList (eqList eqSPredBasic) currentCtxs nextCtxs
          then Right nextCtxs
          else if limit <= 0
          then Left "derived instance context simplification did not converge"
          else iterateFix (limit - 1) nextCtxs
        }
    } in
    mapEither
      (\finalCtxs ->
         zipWith
           (\((,,,) owner (SInstanceDecl vars _ cls headArgs methods) _ _) ctx ->
              (,) owner (SInstanceDecl vars ctx cls headArgs methods))
           meta
           finalCtxs)
      (iterateFix fixLimit initialCtxs);
  simplifyProgramDerivedInstances :: [] SClassDecl -> [] SInstanceDecl -> Either String ([] SInstanceDecl);
  simplifyProgramDerivedInstances classes instances =
    mapEither (map snd) (simplifyDerivedInstances classes [] M.empty (map (\i -> (,) "" i) instances))
}
