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

module Bootstrap.Surface where

import qualified Bootstrap.Data as D
import qualified Bootstrap.Dependency as Dependency
import qualified Bootstrap.Desugar as Desugar
import Bootstrap.Fresh
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.Resolved as R
import qualified Bootstrap.ST as ST
import qualified Bootstrap.Set as Set
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

valueClosure ::
  Map String (String, Maybe SAnnotation, SExpr) ->
  Set String ->
  Set String ->
  Set String
valueClosure values seen todo =
  case Set.minView todo of
    Nothing -> seen
    Just (name, rest) ->
      if Set.member compareString name seen
        then valueClosure values seen rest
        else case M.lookup compareString name values of
          Nothing -> valueClosure values seen rest
          Just (_, _, expression) ->
            valueClosure
              values
              (Set.insert compareString name seen)
              ( Set.union
                  compareString
                  rest
                  (Set.fromList compareString (freeNames expression))
              )

closeSourceMethod ::
  [(String, Maybe SAnnotation, SExpr)] ->
  Map String (String, Maybe SAnnotation, SExpr) ->
  SExpr ->
  Either String SExpr
closeSourceMethod values valueMap expression =
  let needed = valueClosure valueMap Set.empty (Set.fromList compareString (freeNames expression))
   in bindValues
        ( map
            (\(name, annotation, body) -> (name, annotation, SSourceDefinition body))
            (filter (\(name, _, _) -> Set.member compareString name needed) values)
        )
        expression

closeSourceInstance ::
  [(String, Maybe SAnnotation, SExpr)] ->
  Map String (String, Maybe SAnnotation, SExpr) ->
  SInstanceDecl ->
  Either String SInstanceDecl
closeSourceInstance values valueMap (SInstanceDecl variables context name head methods) =
  do
    closed <-
      mapM
        ( \method -> do
            body <- closeSourceMethod values valueMap (snd method)
            Right (fst method, body)
        )
        methods
    Right (SInstanceDecl variables context name head closed)

closeSourceInstances ::
  [(String, Maybe SAnnotation, SExpr)] ->
  [SInstanceDecl] ->
  Either String [SInstanceDecl]
closeSourceInstances values instances =
  let valueMap =
        M.fromList
          compareString
          ( map
              ( \value -> case value of
                  (name, _, _) -> (name, value)
              )
              values
          )
   in mapM (closeSourceInstance values valueMap) instances

-- Collect every binder in a pattern in source order in O(N) time and O(1)
-- stack, avoiding Desugar.hs's per-node concatMap list copies on deep spines.
patternBindersInOrder :: SPattern -> [Either String Binder]
patternBindersInOrder root =
  let addMaybes wrap revAcc items =
        foldlStrict
          (\acc m -> case m of Nothing -> acc; Just x -> let next = wrap x : acc in seq next next)
          revAcc
          items
      go revAcc pending = case pending of
        [] -> reverse revAcc
        pat : rest -> case pat of
          SLocalAsPattern binder inner -> go (Right binder : revAcc) (inner : rest)
          SAsPattern name inner -> go (Left name : revAcc) (inner : rest)
          SLazyPattern inner -> go revAcc (inner : rest)
          SDefaultPattern (Just n) -> go (Left n : revAcc) rest
          SLocalVariablePattern binder -> go (Right binder : revAcc) rest
          SAnnotatedPattern n _ -> go (Left n : revAcc) rest
          SLocalAnnotatedPattern binder _ -> go (Right binder : revAcc) rest
          SConstructorPattern _ fields ->
            let next = addMaybes Left revAcc fields
             in seq next (go next rest)
          SLocalConstructorPattern _ fields ->
            let next = addMaybes Right revAcc fields
             in seq next (go next rest)
          SNestedPattern _ fields -> go revAcc (append fields rest)
          SInfixPatternChain first items -> go revAcc (first : append (map snd items) rest)
          SRecordPattern _ fields -> go revAcc (append (map snd fields) rest)
          _ -> go revAcc rest
   in go [] [root]

patternVariables :: SPattern -> [String]
patternVariables pattern =
  map
    (\v -> case v of Left n -> n; Right (Binder _ spelling) -> spelling)
    (patternBindersInOrder pattern)

lexicalPatternVariables :: SPattern -> [String]
lexicalPatternVariables pattern =
  reverse
    ( foldlStrict
        (\acc v -> case v of Left n -> n : acc; Right _ -> acc)
        []
        (patternBindersInOrder pattern)
    )

patternLocalBinders :: SPattern -> [Binder]
patternLocalBinders pattern =
  reverse
    ( foldlStrict
        (\acc v -> case v of Left _ -> acc; Right b -> b : acc)
        []
        (patternBindersInOrder pattern)
    )

patternTermRefs :: SPattern -> [TermRef]
patternTermRefs = Desugar.patternTermRefs

patternReferences :: SPattern -> [String]
patternReferences pattern = case patternReferencesPair IS.empty pattern of (lexRefs, declRefs) -> append lexRefs declRefs

freeTermRefPair :: IntSet -> TermRef -> ([String], [String])
freeTermRefPair decls ref = case ref of
  LexicalRef n -> ([Dependency.lexicalValueName n], [])
  DeclRef i n -> ([], if IS.member (V.toInt i) decls then [] else [n])
  LocalRef _ -> ([], [])

combineFree :: ([String], [String]) -> ([String], [String]) -> ([String], [String])
combineFree (l1, d1) (l2, d2) = (append l1 l2, append d1 d2)

concatFree :: [([String], [String])] -> ([String], [String])
concatFree = foldr combineFree ([], [])

withoutLexical :: ([String], [String]) -> [String] -> ([String], [String])
withoutLexical (lexRefs, declRefs) bound = (without lexRefs bound, declRefs)

patternReferencesPair :: IntSet -> SPattern -> ([String], [String])
patternReferencesPair decls pattern =
  case pattern of
    SLocalAsPattern _ inner -> patternReferencesPair decls inner
    SAsPattern _ inner -> patternReferencesPair decls inner
    SLazyPattern inner -> patternReferencesPair decls inner
    SOverloadedStringPattern _ equality conversion -> ([equality, conversion], [])
    SIndexedStringPattern _ eq from -> combineFree (freeTermRefPair decls eq) (freeTermRefPair decls from)
    SNestedPattern _ patterns -> concatFree (map (patternReferencesPair decls) patterns)
    SInfixPatternChain first items ->
      combineFree
        (patternReferencesPair decls first)
        (concatFree (map (\(_, p) -> patternReferencesPair decls p) items))
    SRecordPattern _ fields -> concatFree (map (\(_, p) -> patternReferencesPair decls p) fields)
    _ -> ([], [])

freeNames :: SExpr -> [String]
freeNames e = nubBy eqString (freeNamesRaw e)

without :: [String] -> [String] -> [String]
without names bound = filter (\n -> not (elem eqString n bound)) names

freeNamesRaw :: SExpr -> [String]
freeNamesRaw e = case freeNamesPair IS.empty e of (lexRefs, declRefs) -> append lexRefs declRefs

freeNamesPair :: IntSet -> SExpr -> ([String], [String])
freeNamesPair decls e =
  let walk = freeNamesPair decls; patRefs = patternReferencesPair decls
   in case e of
        SSourceDefinition body -> walk body
        SCallSite _ _ body -> walk body
        SSharedBind pattern action body binding failure ->
          combineFree
            (patRefs pattern)
            ( combineFree
                (withoutLexical (walk body) (lexicalPatternVariables pattern))
                (concatFree (map walk [action, binding, failure]))
            )
        SVar n -> ([Dependency.lexicalValueName n], [])
        SLocalLambda _ _ inner -> walk inner
        SLocalLet _ rhs body -> combineFree (walk rhs) (walk body)
        SLocalUse _ -> ([], [])
        SGlobal i n -> ([], if IS.member (V.toInt i) decls then [] else [n])
        SDeclScope ids b ->
          let inside = foldr (\i s -> IS.insert (V.toInt i) s) decls ids
           in case (ids, b) of
                ([_], SLam _ _ body) -> freeNamesPair inside body
                ([_], SLet _ a body) -> combineFree (walk a) (freeNamesPair inside body)
                (_, SLetRec definitions body) ->
                  if length ids == length definitions
                    then combineFree (freeNamesPair inside body) (concatFree (map (\(_, _, a) -> freeNamesPair inside a) definitions))
                    else freeNamesPair inside b
                _ -> freeNamesPair inside b
        SGivenScope names body -> combineFree (map Dependency.lexicalValueName names, []) (walk body)
        SWantedScope n env -> walk (SWantedRefs n (wantedScopeRefs [] env))
        SWantedRefs _ candidates -> concatFree (map (\(_, ref) -> freeTermRefPair decls ref) candidates)
        SWanted _ candidates -> (map (\(_, n) -> Dependency.lexicalValueName n) candidates, [])
        SLam n _ b -> withoutLexical (walk b) [n]
        SBindDictionaries names body -> withoutLexical (walk body) names
        SApp a b -> combineFree (walk a) (walk b)
        SApplyDictionaries f names -> combineFree (freeTermRefPair decls f) (names, [])
        SLet n a b -> combineFree (walk a) (withoutLexical (walk b) [n])
        SAnn a _ -> walk a
        SSignature a _ -> walk a
        SCase a branches ->
          combineFree
            (walk a)
            ( concatFree
                ( map
                    (\(SAlternative p b) -> combineFree (patRefs p) (withoutLexical (walk b) (lexicalPatternVariables p)))
                    branches
                )
            )
        SEquations rows ->
          concatFree (map (\(ps, b) -> combineFree (concatFree (map patRefs ps)) (withoutLexical (walk b) (concatMap lexicalPatternVariables ps))) rows)
        SLocalRec defs body -> combineFree (walk body) (concatFree (map (\(_, _, a) -> walk a) defs))
        SLetRec definitions body ->
          withoutLexical
            (combineFree (walk body) (concatFree (map (\(_, _, a) -> walk a) definitions)))
            (map (\(n, _, _) -> n) definitions)
        SDo _ _ -> walk (Desugar.desugarDo e)
        SChecked _ a -> walk a
        SInfixChain first items ->
          combineFree
            (walk first)
            ( concatFree
                ( map
                    ( \(SInfixItem op isCon _, rhs) ->
                        let r = walk rhs
                         in if isCon then r else combineFree ([Dependency.lexicalValueName op], []) r
                    )
                    items
                )
            )
        SLeftSection a (SInfixItem op isCon _) ->
          let r = walk a
           in if isCon then r else combineFree r ([Dependency.lexicalValueName op], [])
        SRightSection (SInfixItem op isCon _) a ->
          let r = walk a
           in if isCon then r else combineFree ([Dependency.lexicalValueName op], []) r
        SUnaryNeg a -> walk a
        SRecordConstruct _ fields -> concatFree (map (\(_, v) -> walk v) fields)
        SRecordUpdate a fields -> combineFree (walk a) (concatFree (map (\(_, v) -> walk v) fields))
        SGuard cond body fallback -> combineFree (walk cond) (combineFree (walk body) (walk fallback))
        SGuardFail -> ([], [])
        SFixityScope _ body -> walk body
        _ -> ([], [])

function :: [([SPattern], SExpr)] -> SExpr
function rows =
  case rows of
    [(patterns, body)] ->
      if all simpleParameter patterns then foldr addParameter body patterns else SEquations rows
    _ -> SEquations rows

simpleParameter :: SPattern -> Bool
simpleParameter pattern =
  case pattern of
    SDefaultPattern (Just _) -> True
    SAnnotatedPattern _ _ -> True
    SLocalAnnotatedPattern _ _ -> True
    _ -> False

addParameter :: SPattern -> SExpr -> SExpr
addParameter pattern body =
  case pattern of
    SDefaultPattern (Just n) -> SLam n Nothing body
    SAnnotatedPattern n a -> SLam n (Just a) body
    SLocalAnnotatedPattern binder a -> SLocalLambda binder (Just a) body
    _ -> body

recursiveValues ::
  [(String, Maybe SAnnotation, SExpr)] ->
  Either String [(String, RecursiveMode, SExpr)]
recursiveValues values =
  traverseEither
    ( \(n, a, e) ->
        case a of
          Nothing -> Right (n, InferRecursive, e)
          Just (SAnnotation [] ty) -> Right (n, CheckRecursive (SAnnotation [] ty), e)
          _ -> Left ("recursive definition " ++ (n ++ " requires an explicit closed signature"))
    )
    values

valueName :: (String, Maybe SAnnotation, SExpr) -> String
valueName (n, _, _) = n

valueBody :: (String, Maybe SAnnotation, SExpr) -> SExpr
valueBody (_, _, e) = e

bindValues :: [(String, Maybe SAnnotation, SExpr)] -> SExpr -> Either String SExpr
bindValues values body =
  let table = M.fromList compareString (map (\v -> (valueName v, v)) values)
      ordered = M.elems table
      edges = Dependency.declarationEdges ordered
      hasLocal entry = any (\name -> M.member compareString name table) (snd entry)
   in if length values /= M.size table
        then Left "duplicate value declaration"
        else
          if any hasLocal edges
            then wrapIndexed table (M.fromDistinctAscList edges) (Dependency.components edges) body
            else -- In the absence of local edges, lexical DFS closes each root immediately.
              Right (foldr bindSingle body ordered)

-- Independently lowered source and generated rows may introduce or remove
-- dependencies. Only references to IDs in this group can close its SCC.
indexedMemberGroups entries = mapEither (map (map fst)) (indexedMemberComponents entries)

indexedMemberComponents = indexedMemberComponentsWith Dependency.expressionGlobalIds

indexedMemberComponentsWith globalIds entries =
  let ordered = V.fromList (sortBy (\a b -> compareString (valueName (snd a)) (valueName (snd b))) entries)
      ids = map fst entries
      ranks = M.fromList compareInt (map (\rank -> (V.toInt (fst (V.at ordered rank)), rank)) (V.indices ordered))
      row member =
        V.fromList
          ( map
              V.fromInt
              ( IS.toAscList
                  ( IS.fromList
                      ( mapMaybe
                          (\ref -> mapOptional V.toInt (M.lookup compareInt (V.toInt ref) ranks))
                          (globalIds (valueBody (snd member)))
                      )
                  )
              )
          )
      rows = Dependency.Rows (V.fromList (map row (V.toList ordered)))
      describe rank = (fst (V.at ordered rank), any (\child -> V.toInt child == V.toInt rank) (Dependency.neighbors rows rank))
      groups = Dependency.componentsById rows (V.indices ordered)
   in do
        ensure
          ( M.size ranks
              == length ids
              && Set.size (Set.fromList compareString (map (compose valueName snd) entries))
              == length ids
          )
          "duplicate value declaration"
        Right (map (\ranks -> map describe (sortBy (\a b -> compareInt (V.toInt a) (V.toInt b)) ranks)) groups)

bindIndexedMembers = bindIndexedMembersWith Dependency.expressionGlobalIds

bindIndexedMembersWith globalIds entries body = do
  groups <- indexedMemberComponentsWith globalIds entries
  let values = M.fromList compareInt (map (\(i, row) -> (V.toInt i, row)) entries)
      wrap continuation group =
        let ids = map fst group
         in mapEither
              (SDeclScope ids)
              ( wrapValueGroup
                  (map (\i -> M.get compareInt (V.toInt i) values) ids)
                  (length group > 1 || any snd group)
                  continuation
              )
  foldM wrap body (reverse groups)

bindResolvedExpr values@(Dependency.BoundValues symbols _) body =
  bindResolved values (R.namedExpr (Dependency.symbolName symbols) body)

bindResolved = bindResolvedWith Dependency.boundValue (\_ expression -> expression)

bindIndexedExpr values@(Dependency.BoundValues symbols _) body =
  bindIndexed values (R.indexedExpr (Dependency.symbolName symbols) body)

indexedValue symbols (Dependency.Bound i annotation rhs) =
  (Dependency.symbolName symbols i, annotation, R.indexedMember (Dependency.symbolName symbols) annotation rhs)

bindIndexed = bindResolvedWith indexedValue SDeclScope

-- Build each active declaration's projection once. The SCC validation runs
-- before the table is demanded, including for sparse or malformed inputs.
projectedBindings project (Dependency.BoundValues symbols bindings) =
  runST
    ( stBind
        (V.filled (V.count (Dependency.symbolNodes symbols)) (panic "unbound declaration ID"))
        ( \table ->
            stBind
              (ST.map_ (\binding -> V.set table (Dependency.boundId binding) (project symbols binding)) bindings)
              (\_ -> V.freeze table)
        )
    )

bindResolvedWith project scoped values =
  bindResolvedRows
    scoped
    values
    (V.at (projectedBindings project values))

bindResolvedRows scoped values = bindResolvedEdgeRows scoped (Dependency.checkedSourceEdges values)

sourceBindingGroups = Dependency.sourceComponents

bindResolvedEdgeRows scoped edges member body = do
  groups <- sourceBindingGroups edges
  bindResolvedGroups scoped member body groups

bindResolvedGroups scoped member body groups =
  let wrap continuation group =
        let ids = map fst group
         in mapEither
              (scoped ids)
              (wrapValueGroup (map member ids) (length group > 1 || any snd group) continuation)
   in foldM wrap body (reverse groups)

-- Instance methods copy only source helpers reachable from their resolved
-- bodies. Imported IDs stay outside this table even if a local prints alike.
data HelperScope
  = HelperScope
      Dependency.DeclarationGraph
      (V.IndexVec Declaration (Maybe (Dependency.Bound, Maybe [V.Index Declaration])))

helperScope values = helperEdgeScope (Dependency.checkedSourceEdges values)

helperEdgeScope (Dependency.SourceEdges (Dependency.BoundValues symbols members) references graph) =
  let store slots member (i, edges) = V.set slots i (Just (member, edges))
      table =
        runST
          ( stBind
              (V.filled (V.count (Dependency.symbolNodes symbols)) Nothing)
              ( \slots ->
                  stBind (ST.map_ id (zipWith (store slots) members references)) (\_ -> V.freeze slots)
              )
          )
   in HelperScope graph table

helperBindings :: HelperScope -> IntSet -> [V.Index Declaration] -> [Dependency.Bound] -> Either String [Dependency.Bound]
helperBindings scope@(HelperScope _ table) seen pending result = case pending of
  [] -> Right result
  i : rest ->
    if IS.member (V.toInt i) seen
      then helperBindings scope seen rest result
      else
        if V.toInt i < 0 || V.toInt i >= V.count table
          then Left "declaration slot out of bounds"
          else
            let next = IS.insert (V.toInt i) seen
             in case V.at table i of
                  Nothing -> helperBindings scope next rest result
                  Just (_, Nothing) -> Left "declaration slot out of bounds"
                  Just (Dependency.Bound j annotation rhs, Just edges) ->
                    helperBindings
                      scope
                      next
                      (append edges rest)
                      (Dependency.Bound j annotation (R.SourceDefinition rhs) : result)

-- Each copy has fresh lexical binders. Relocation leaves declaration IDs
-- untouched, so the copied group keeps its definition-site edges.
closeMethodBindings scope@(HelperScope (Dependency.DeclarationGraph symbols _ _) _) method = do
  closure <- helperBindings scope IS.empty (R.references method) []
  let copy (Dependency.Bound owner annotation rhs) =
        fmap (Dependency.Bound owner annotation) (R.relocateLocals rhs)
  case closure of
    [] -> Right (Dependency.BoundValues symbols [], method)
    _ ->
      runFreshFrom
        Set.empty
        ( do
            body <- R.relocateLocals method
            members <- mapM copy closure
            freshPure (Dependency.BoundValues symbols members, body)
        )

closeResolvedInstance = closeInstanceWith Dependency.boundValue (\_ expression -> expression) R.namedExpr

closeIndexedInstance = closeInstanceWith indexedValue SDeclScope R.indexedExpr

closeInstanceWith project scoped projectBody scope@(HelperScope graph@(Dependency.DeclarationGraph symbols _ _) _) (R.Instance vars context klass head methods) = do
  closed <-
    mapM
      ( \(i, rhs) -> do
          (needed@(Dependency.BoundValues _ members), body) <- closeMethodBindings scope rhs
          -- The method closure contains every active successor. Its lexical roots
          -- determine diagnostic order even when several methods share these rows.
          let nodes = Dependency.symbolNodes symbols
              roots = sortBy (Dependency.compareSlots nodes) (map Dependency.boundId members)
          ensure (Dependency.uniqueSlots nodes roots) "duplicate value declaration"
          mapEither
            (Dependency.symbolName symbols i,)
            ( bindResolvedGroups
                scoped
                (V.at (projectedBindings project needed))
                (projectBody (Dependency.symbolName symbols) body)
                (Dependency.declarationComponents graph roots)
            )
      )
      methods
  Right (SInstanceDecl vars context klass head closed)

wrapGroups ::
  [(String, Maybe SAnnotation, SExpr)] ->
  [(String, [String])] ->
  [[String]] ->
  SExpr ->
  Either String SExpr
wrapGroups values dependencies groups body =
  wrapIndexed
    (M.fromList compareString (map (\v -> (valueName v, v)) values))
    (M.fromList compareString dependencies)
    groups
    body

wrapIndexed ::
  Map String (String, Maybe SAnnotation, SExpr) ->
  Map String [String] ->
  [[String]] ->
  SExpr ->
  Either String SExpr
wrapIndexed values dependencies groups body =
  case groups of
    [] -> Right body
    group : rest ->
      case wrapIndexed values dependencies rest body of
        Left error -> Left error
        Right continuation ->
          let local = map (\n -> M.get compareString n values) group
           in let cyclic =
                    ( (length group > 1)
                        || any
                          (\n -> elem eqString n (M.findWithDefault compareString [] n dependencies))
                          group
                    )
               in wrapValueGroup local cyclic continuation

wrapValueGroup local cyclic continuation =
  if cyclic
    then mapEither (\ds -> SLetRec ds continuation) (recursiveValues local)
    else case local of
      [value@(_, _, _)] -> Right (bindSingle value continuation)
      _ -> Left "invalid declaration group"

bindSingle (name, annotation, rhs) continuation =
  SLet name (case annotation of Nothing -> rhs; Just t -> SSignature rhs t) continuation

lowerSurface :: SProgram -> Either String SProgram
lowerSurface = lowerSurfaceWithNewtypes Set.empty

lowerSurfaceWithNewtypes :: Set String -> SProgram -> Either String SProgram
lowerSurfaceWithNewtypes newtypes program = do
  env <- D.validateDeclarations (case program of SProgram ds _ -> ds; SClassProgram ds _ _ _ -> ds)
  lowerSurfaceInWithNewtypes newtypes env program

lowerSurfaceIn :: DataEnv -> SProgram -> Either String SProgram
lowerSurfaceIn = lowerSurfaceInWithNewtypes Set.empty

lowerSurfaceInWithNewtypes :: Set String -> DataEnv -> SProgram -> Either String SProgram
lowerSurfaceInWithNewtypes newtypes env program =
  case program of
    SProgram ds e -> mapEither (SProgram ds) (lowerExpressionWithNewtypes newtypes env e)
    SClassProgram ds cs instances e ->
      do
        lowered <-
          traverseEither
            ( \(SInstanceDecl vars context name types methods) ->
                do
                  ms <-
                    traverseEither
                      (\(n, value) -> mapEither (n,) (lowerExpressionWithNewtypes newtypes env value))
                      methods
                  Right (SInstanceDecl vars context name types ms)
            )
            instances
        body <- lowerExpressionWithNewtypes newtypes env e
        Right (SClassProgram ds cs lowered body)

lowerExpression :: SExpr -> Either String SExpr
lowerExpression = lowerExpressionWithData D.emptyDataEnv

lowerExpressionWithData :: DataEnv -> SExpr -> Either String SExpr
lowerExpressionWithData = lowerExpressionWithNewtypes Set.empty

lowerExpressionWithNewtypes :: Set String -> DataEnv -> SExpr -> Either String SExpr
lowerExpressionWithNewtypes newtypes env original =
  if surfaceCoreWithNewtypes newtypes original
    then Right original
    else do
      shared <- expandSharedDo env original
      runFreshFrom (Desugar.generatedNameConflicts shared) (lowerWithNewtypes newtypes env shared)

-- These forms need no pattern compilation or fresh names. Preserve the
-- existing tree, including its declaration IDs, name hints and source spans.
-- Flat cases already have their lowered shape. Other patterns, equations
-- and do blocks enter the ordinary lowering path.
isNewtypePattern :: Set String -> SPattern -> Bool
isNewtypePattern newtypes pattern =
  case pattern of
    SConstructorPattern c _ -> Set.member compareString c newtypes
    SLocalConstructorPattern c _ -> Set.member compareString c newtypes
    SNestedPattern c _ -> Set.member compareString c newtypes
    _ -> False

isIdentityNewtypeUnwrap :: Set String -> [SAlternative] -> Bool
isIdentityNewtypeUnwrap newtypes alternatives =
  case alternatives of
    [SAlternative (SConstructorPattern c [Just p]) (SVar q)] ->
      Set.member compareString c newtypes && eqString p q
    [SAlternative (SLocalConstructorPattern c [Just (Binder i1 _)]) (SLocalUse (Binder i2 _))] ->
      Set.member compareString c newtypes && V.toInt i1 == V.toInt i2
    _ -> False

-- The parser produces shared binds directly. Public ASTs can also
-- contain raw do. Skip only the pass whose input is already in its
-- required form, retaining the original subtree and its source sites.
data SurfaceForm = ParsedDo | ExpandedDo | PatternCore (Set String)

expandSharedDo :: DataEnv -> SExpr -> Either String SExpr
expandSharedDo env expression =
  if readyFor ExpandedDo expression
    then Right expression
    else Desugar.lowerSharedDo env expression

surfaceCore :: SExpr -> Bool
surfaceCore = readyFor (PatternCore Set.empty)

surfaceCoreWithNewtypes :: Set String -> SExpr -> Bool
surfaceCoreWithNewtypes newtypes expression =
  if Set.null newtypes then surfaceCore expression else readyFor (PatternCore newtypes) expression

readyFor :: SurfaceForm -> SExpr -> Bool
readyFor form expression =
  let go = readyFor form
      onlyDo = case form of PatternCore _ -> False; _ -> True
   in case expression of
        SDo _ _ -> False
        SSharedBind _ action body binding failure -> case form of
          ParsedDo -> go action && go body && go binding && go failure
          _ -> False
        SDeclScope _ body -> go body
        SSourceDefinition body -> go body
        SCallSite _ _ body -> go body
        SLam _ _ body -> go body
        SBindDictionaries _ body -> go body
        SApp f x -> go f && go x
        SApplyDictionaries _ _ -> True
        SLet _ rhs body -> go rhs && go body
        SAnn body _ -> go body
        SSignature body _ -> go body
        SChecked _ body -> go body
        SLocalRec ds body -> all (\(_, _, rhs) -> go rhs) ds && go body
        SLetRec ds body -> all (\(_, _, rhs) -> go rhs) ds && go body
        SCase scrutinee alternatives ->
          go scrutinee
            && all (\(SAlternative pattern body) -> (onlyDo || flatPattern pattern) && go body) alternatives
            && ( case form of
                   PatternCore newtypes ->
                     Set.null newtypes
                       || not (any (\(SAlternative pattern _) -> isNewtypePattern newtypes pattern) alternatives)
                       || isIdentityNewtypeUnwrap newtypes alternatives
                   _ -> True
               )
        SEquations rows -> onlyDo && all (\(_, rhs) -> go rhs) rows
        SInfixChain first items -> onlyDo && go first && all (\(_, rhs) -> go rhs) items
        SLeftSection e _ -> onlyDo && go e
        SRightSection _ e -> onlyDo && go e
        SUnaryNeg e -> onlyDo && go e
        SRecordConstruct _ fields -> onlyDo && all (\(_, rhs) -> go rhs) fields
        SRecordUpdate e fields -> onlyDo && go e && all (\(_, rhs) -> go rhs) fields
        SGuard cond body fallback -> onlyDo && go cond && go body && go fallback
        SGuardFail -> onlyDo
        SFixityScope _ body -> onlyDo && go body
        SLocalLambda _ _ body -> go body
        SLocalLet _ a b -> go a && go b
        SLocalUse _ -> True
        SGlobal _ _ -> True
        SWantedScope _ _ -> True
        SGivenScope _ body -> go body
        SWantedRefs _ _ -> True
        SVar _ -> True
        SConstructor _ -> True
        SIntLit _ -> True
        SDoubleLit _ -> True
        SBoolLit _ -> True
        SStringLit _ -> True
        SPrimitive _ -> True
        SWanted _ _ -> True

flatPattern :: SPattern -> Bool
flatPattern pattern =
  case pattern of
    SLocalConstructorPattern _ _ -> True
    SLocalVariablePattern _ -> True
    SConstructorPattern _ _ -> True
    SDefaultPattern _ -> True
    _ -> False

lower :: DataEnv -> SExpr -> Fresh SExpr
lower = lowerWithNewtypes Set.empty

lowerWithNewtypes :: Set String -> DataEnv -> SExpr -> Fresh SExpr
lowerWithNewtypes newtypes env expression =
  let go = lowerWithNewtypes newtypes env
   in case expression of
        SDeclScope ids body -> do b <- go body; freshPure (SDeclScope ids b)
        SGivenScope names body -> do b <- go body; freshPure (SGivenScope names b)
        SBindDictionaries names body -> do b <- go body; freshPure (SBindDictionaries names b)
        SSourceDefinition body -> do b <- go body; freshPure (SSourceDefinition b)
        SCallSite name location body -> do b <- go body; freshPure (SCallSite name location b)
        SSharedBind _ _ _ _ _ -> freshFail "internal error: shared do escaped metadata lowering"
        SInfixChain _ _ -> freshFail "infix chain escaped frontend lowering"
        SLeftSection _ _ -> freshFail "left operator section escaped frontend lowering"
        SRightSection _ _ -> freshFail "right operator section escaped frontend lowering"
        SUnaryNeg _ -> freshFail "unary negation escaped frontend lowering"
        SRecordConstruct _ _ -> freshFail "record construction escaped frontend lowering"
        SRecordUpdate _ _ -> freshFail "record update escaped frontend lowering"
        SGuard _ _ _ -> do
          lowered <- lowerGuardRhsWithNewtypes newtypes env expression
          resolveGuardRhs Nothing newtypes env Nothing lowered
        SGuardFail -> freshFail "non-exhaustive patterns"
        SFixityScope _ _ -> freshFail "local fixity scope escaped frontend lowering"
        SLocalLambda binder a body -> fmap (SLocalLambda binder a) (go body)
        SLocalLet binder rhs body -> do value <- go rhs; fmap (SLocalLet binder value) (go body)
        SLam n a b ->
          do
            body <- go b
            freshPure (SLam n a body)
        SApp a b ->
          do
            f <- go a
            x <- go b
            freshPure (SApp f x)
        SLet n a b ->
          do
            value <- go a
            body <- go b
            freshPure (SLet n value body)
        SAnn a ty ->
          do
            value <- go a
            freshPure (SAnn value ty)
        SSignature a ty ->
          do
            value <- go a
            freshPure (SSignature value ty)
        SLocalRec defs body -> do
          ds <- mapM (\(b, mode, rhs) -> fmap (b,mode,) (go rhs)) defs
          fmap (SLocalRec ds) (go body)
        SLetRec definitions body ->
          do
            ds <-
              mapM
                ( \(n, mode, a) ->
                    do
                      value <- go a
                      freshPure (n, mode, value)
                )
                definitions
            b <- go body
            freshPure (SLetRec ds b)
        SChecked ty a ->
          do
            value <- go a
            freshPure (SChecked ty value)
        SEquations [] -> freshFail "function has no equations"
        SEquations rows ->
          let arity =
                case head rows of
                  (ps, _) -> length ps
           in if not (all (\(ps, _) -> (length ps == arity)) rows)
                then freshFail "function equations have different arities"
                else case rows of
                  [(patterns, rhs)] ->
                    if any hasAnnotatedPattern patterns
                      then lowerSingleEquationWithNewtypes newtypes env patterns rhs
                      else do
                        names <- freshNames arity "matchValue"
                        body <- matchingForWithNewtypes Nothing newtypes env (map SVar names) rows
                        freshPure (foldr (\n b -> SLam n Nothing b) body names)
                  _ ->
                    do
                      names <- freshNames arity "matchValue"
                      body <- matchingForWithNewtypes Nothing newtypes env (map SVar names) rows
                      freshPure (foldr (\n b -> SLam n Nothing b) body names)
        SCase a branches ->
          do
            value <- go a
            if all (\(SAlternative p b) -> flatPattern p && not (hasGuardedRhs b)) branches
              && ( Set.null newtypes
                     || not (any (\(SAlternative p _) -> isNewtypePattern newtypes p) branches)
                     || isIdentityNewtypeUnwrap newtypes branches
                 )
              then do
                lowered <-
                  mapM
                    ( \(SAlternative p b) ->
                        do
                          body <- go b
                          freshPure (SAlternative p body)
                    )
                    branches
                freshPure (SCase value lowered)
              else do
                name <- freshName "matchValue"
                let isPureBoolCase =
                      not (null branches)
                        && all (\(SAlternative p b) -> isBool p && not (hasGuardedRhs b)) branches
                    needsMono =
                      not isPureBoolCase
                        && ( atLeastTwoNonWild branches
                               || any (\(SAlternative p _) -> patNeedsShare (classifyPattern newtypes p)) branches
                           )
                body <-
                  matchingForWithNewtypes
                    Nothing
                    newtypes
                    env
                    [SVar name]
                    (map (\(SAlternative p b) -> ([p], b)) branches)
                if needsMono
                  then freshPure (bindMonoScrutinee name value body)
                  else freshPure (SLet name value body)
        SDo _ _ -> go (Desugar.desugarDo expression)
        _ -> freshPure expression

hasAnnotatedPattern :: SPattern -> Bool
hasAnnotatedPattern pattern =
  case pattern of
    SAnnotatedPattern _ _ -> True
    SLocalAnnotatedPattern _ _ -> True
    _ -> False

data SingleParameter
  = PlainParameter String (Maybe SAnnotation)
  | LocalParameter Binder (Maybe SAnnotation)

wrapSingleParameter :: SingleParameter -> SExpr -> SExpr
wrapSingleParameter param body =
  case param of
    PlainParameter name annotation -> SLam name annotation body
    LocalParameter binder annotation -> SLocalLambda binder annotation body

-- Preserve rigid lambda annotations (e.g. Rank-2 parameters) when a
-- single-clause lambda or equation mixes annotated variables with pattern
-- parameters.
lowerSingleEquation :: DataEnv -> [SPattern] -> SExpr -> Fresh SExpr
lowerSingleEquation = lowerSingleEquationWithNewtypes Set.empty

lowerSingleEquationWithNewtypes :: Set String -> DataEnv -> [SPattern] -> SExpr -> Fresh SExpr
lowerSingleEquationWithNewtypes newtypes env patterns rhs =
  let names = concatMap patternVariables patterns
      slots = map (\(Binder i _) -> V.toInt i) (concatMap patternLocalBinders patterns)
   in if ( length names
             /= Set.size (Set.fromList compareString names)
             || length slots
             /= IS.size (IS.fromList slots)
         )
        then freshFail "duplicate pattern variable"
        else do
          classified <-
            mapM
              ( \pattern ->
                  case pattern of
                    SDefaultPattern (Just n) ->
                      freshPure (PlainParameter n Nothing, Nothing)
                    SDefaultPattern Nothing ->
                      do
                        name <- freshName "matchValue"
                        freshPure (PlainParameter name Nothing, Nothing)
                    SAnnotatedPattern n annotation ->
                      freshPure (PlainParameter n (Just annotation), Nothing)
                    SLocalVariablePattern binder ->
                      freshPure (LocalParameter binder Nothing, Nothing)
                    SLocalAnnotatedPattern binder annotation ->
                      freshPure (LocalParameter binder (Just annotation), Nothing)
                    _ ->
                      do
                        name <- freshName "matchValue"
                        freshPure (PlainParameter name Nothing, Just (SVar name, pattern))
              )
              patterns
          let binders = map fst classified
              matched = catMaybes (map snd classified)
          body <-
            if null matched
              then lowerWithNewtypes newtypes env rhs
              else matchingForWithNewtypes Nothing newtypes env (map fst matched) [(map snd matched, rhs)]
          freshPure (foldr wrapSingleParameter body binders)

-- A singleton declaration's complete, unqualified monotype fixes the
-- scrutinee and the result of each terminal alternative. Other expression
-- positions continue through ordinary lowering.
groundDispatchSignature :: SAnnotation -> Bool
groundDispatchSignature annotation =
  let hasInput ty = case ty of
        SArrow a b -> stringListInput a || hasInput b
        _ -> False
   in case annotation of
        SAnnotation [] ty -> closedSourceMonotype ty && hasInput ty
        _ -> False

stringListInput :: SType -> Bool
stringListInput ty = case ty of
  SCon a [SCon b []] -> eqString a "[]" && eqString b "String"
  STypeApp (SCon a []) (SCon b []) -> eqString a "[]" && eqString b "String"
  _ -> False

groundDispatchBody :: DataEnv -> SAnnotation -> SExpr -> Either String SExpr
groundDispatchBody env annotation original =
  let wrap f action = case action of
        Just changed -> Just (fmap f changed)
        Nothing -> Nothing
      add scope ref ty = M.insert compareTermRef ref ty scope
      argument pattern = case pattern of
        SDefaultPattern (Just n) -> Just (LexicalRef n)
        SLocalVariablePattern binder -> Just (LocalRef binder)
        _ -> Nothing
      consume scope ty patterns = case patterns of
        [] -> Just (scope, ty)
        pat : rest -> case (argument pat, ty) of
          (Just ref, SArrow arg result) -> consume (add scope ref arg) result rest
          _ -> Nothing
      reference subject = case subject of
        SVar n -> Just (LexicalRef n)
        SLocalUse binder -> Just (LocalRef binder)
        SGlobal i n -> Just (DeclRef i n)
        SCallSite _ _ b -> reference b
        _ -> Nothing
      overloaded pat = case pat of
        SOverloadedStringPattern _ _ _ -> True
        SIndexedStringPattern _ _ _ -> True
        SNestedPattern _ ps -> any overloaded ps
        _ -> False
      visit scope ty value =
        let lambda ref rebuild body = case ty of
              SArrow arg result -> wrap rebuild (visit (add scope ref arg) result body)
              _ -> Nothing
            hide ref = M.delete compareTermRef ref scope
            hideGroup ref defs = foldl (\s (n, _, _) -> M.delete compareTermRef (ref n) s) scope defs
         in case value of
              SLam n Nothing body -> lambda (LexicalRef n) (SLam n Nothing) body
              SLocalLambda binder Nothing body -> lambda (LocalRef binder) (SLocalLambda binder Nothing) body
              SSourceDefinition b -> wrap SSourceDefinition (visit scope ty b)
              SDeclScope ids b -> case (ids, b) of
                ([i], SLam n Nothing body) -> lambda (DeclRef i n) (\inner -> SDeclScope ids (SLam n Nothing inner)) body
                ([i], SLet n rhs body) -> wrap (\inner -> SDeclScope ids (SLet n rhs inner)) (visit (hide (DeclRef i n)) ty body)
                (_, SLetRec defs body) ->
                  if length ids == length defs
                    then
                      wrap
                        (\inner -> SDeclScope ids (SLetRec defs inner))
                        (visit (foldl (\s (i, (n, _, _)) -> M.delete compareTermRef (DeclRef i n) s) scope (zip ids defs)) ty body)
                    else wrap (SDeclScope ids) (visit scope ty b)
                _ -> wrap (SDeclScope ids) (visit scope ty b)
              SCallSite n location b -> wrap (SCallSite n location) (visit scope ty b)
              SEquations [(patterns, b)] -> case consume scope ty patterns of
                Just (local, result) -> wrap (\v -> SEquations [(patterns, v)]) (visit local result b)
                Nothing -> Nothing
              SLet n rhs b -> wrap (SLet n rhs) (visit (hide (LexicalRef n)) ty b)
              SLocalLet binder rhs b -> wrap (SLocalLet binder rhs) (visit (hide (LocalRef binder)) ty b)
              SLetRec defs b -> wrap (SLetRec defs) (visit (hideGroup LexicalRef defs) ty b)
              SLocalRec defs b -> wrap (SLocalRec defs) (visit (hideGroup LocalRef defs) ty b)
              SCase subject branches -> case reference subject >>= (\ref -> M.lookup compareTermRef ref scope) of
                Just arg ->
                  if stringListInput arg && any (\(SAlternative p _) -> overloaded p) branches
                    then
                      Just
                        ( do
                            tmp <- freshName "matchValue"
                            body <-
                              matchingFor
                                (Just ty)
                                env
                                [SVar tmp]
                                (map (\(SAlternative pat rhs) -> ([pat], rhs)) branches)
                            freshPure (SLet tmp subject body)
                        )
                    else Nothing
                _ -> Nothing
              _ -> Nothing
   in case annotation of
        SAnnotation [] ty -> case visit M.empty ty original of
          Nothing -> Left "no grounded string dispatch"
          Just _ -> do
            shared <- expandSharedDo env original
            case visit M.empty ty shared of
              Just rewrite -> runFreshFrom (Desugar.generatedNameConflicts shared) rewrite
              Nothing -> Left "no grounded string dispatch"
        _ -> Left "qualified string dispatch"

data MatchRow = MatchRow [SPattern] SExpr Int

matching :: DataEnv -> [SExpr] -> [([SPattern], SExpr)] -> Fresh SExpr
matching = matchingFor Nothing

matchingFor mode = matchingForWithNewtypes mode Set.empty

matchingForWithNewtypes mode newtypes env values equations =
  if any
    ( \(patterns, _) ->
        let names = concatMap patternVariables patterns
            slots = map (\(Binder i _) -> V.toInt i) (concatMap patternLocalBinders patterns)
         in ( length names
                /= Set.size (Set.fromList compareString names)
                || length slots
                /= IS.size (IS.fromList slots)
            )
    )
    equations
    then freshFail "duplicate pattern variable"
    else do
      rows <-
        mapM
          ( \(i, (ps, b)) ->
              do
                body <- if hasGuardedRhs b then lowerGuardRhsWithNewtypes newtypes env b else lowerWithNewtypes newtypes env b
                freshPure (MatchRow ps body i)
          )
          (zip (range 0 (length equations - 1)) equations)
      boundValueShared1 <- matrixWithNewtypes mode newtypes env values rows
      case boundValueShared1 of
        (body, used) ->
          do
            if (length (nubBy eqInt used) == length rows)
              then freshPure body
              else freshFail "unreachable pattern or function equation"

wild :: SPattern
wild = SDefaultPattern Nothing

isVariable :: SPattern -> Bool
isVariable pattern =
  case pattern of
    SLocalVariablePattern _ -> True
    SDefaultPattern _ -> True
    SAnnotatedPattern _ _ -> True
    SLocalAnnotatedPattern _ _ -> True
    _ -> False

bindPattern :: SExpr -> SPattern -> SExpr -> SExpr
bindPattern value pattern body =
  case pattern of
    SLocalVariablePattern binder -> SLocalLet binder value body
    SDefaultPattern (Just n) -> SLet n value body
    SAnnotatedPattern n a -> SLet n (SAnn value a) body
    SLocalAnnotatedPattern binder a -> SLocalLet binder (SAnn value a) body
    _ -> body

constructor :: SPattern -> Maybe (String, [SPattern])
constructor pattern =
  case pattern of
    SLocalConstructorPattern c fields -> Just (c, map (maybe wild SLocalVariablePattern) fields)
    SConstructorPattern c names -> Just (c, map SDefaultPattern names)
    SNestedPattern c ps -> Just (c, ps)
    _ -> Nothing

replace :: forall a. Int -> [a] -> [a] -> [a]
replace column fields values =
  append (take column values) (append fields (drop (column + 1) values))

rowPatterns :: MatchRow -> [SPattern]
rowPatterns (MatchRow ps _ _) = ps

data MatrixHint
  = MatrixOrdinary
  | MatrixGuardResolved !(Set String) !IntSet !Bool

hintResolvedLeaves :: MatrixHint -> Bool
hintResolvedLeaves hint = case hint of
  MatrixOrdinary -> False
  MatrixGuardResolved _ _ _ -> True

clearOuterCovered :: MatrixHint -> MatrixHint
clearOuterCovered hint = case hint of
  MatrixOrdinary -> MatrixOrdinary
  MatrixGuardResolved usedLex usedSlots _ -> MatrixGuardResolved usedLex usedSlots False

matrix :: Maybe SType -> DataEnv -> [SExpr] -> [MatchRow] -> Fresh (SExpr, [Int])
matrix mode = matrixWithNewtypes mode Set.empty

matrixWithNewtypes :: Maybe SType -> Set String -> DataEnv -> [SExpr] -> [MatchRow] -> Fresh (SExpr, [Int])
matrixWithNewtypes = matrixWithNewtypesMode MatrixOrdinary

matrixWithNewtypesMode :: MatrixHint -> Maybe SType -> Set String -> DataEnv -> [SExpr] -> [MatchRow] -> Fresh (SExpr, [Int])
matrixWithNewtypesMode hint mode newtypes env values rows =
  let ordinary = case (values, rows) of
        ([value], [MatchRow [pattern] body rowIndex]) ->
          case peelNewtypeSpine newtypes pattern of
            NewtypeSpine steps@(_ : _) tailAs leaf ->
              lowerSingleNewtypeSpine hint mode newtypes env value steps tailAs leaf body rowIndex
            _ -> do
              (normPat, normBody, nextHint) <- normalizePatternWithNewtypesMode hint newtypes env value pattern body
              matrixReadyWithNewtypesMode nextHint mode newtypes env values [MatchRow [normPat] normBody rowIndex]
        _ -> do
          normalized <- mapM (normalizeRowWithNewtypesMode hint newtypes env values) rows
          matrixReadyWithNewtypesMode (clearOuterCovered hint) mode newtypes env values normalized
      bareTail (MatchRow patterns body index) = case patterns of
        SDefaultPattern Nothing : rest -> Just (MatchRow rest body index)
        _ -> Nothing
   in case (values, rows) of
        (_ : rest, _ : _) -> case mapM bareTail rows of
          -- Every row ignores this column. Source binders, generated constructor
          -- fields, row order and fresh names remain owned by their original arms.
          Just shorter -> matrixWithNewtypesMode (clearOuterCovered hint) mode newtypes env rest shorter
          Nothing -> ordinary
        _ -> ordinary

normalizeRow :: DataEnv -> [SExpr] -> MatchRow -> Fresh MatchRow
normalizeRow = normalizeRowWithNewtypes Set.empty

normalizeRowWithNewtypes :: Set String -> DataEnv -> [SExpr] -> MatchRow -> Fresh MatchRow
normalizeRowWithNewtypes = normalizeRowWithNewtypesMode MatrixOrdinary

normalizeRowWithNewtypesMode :: MatrixHint -> Set String -> DataEnv -> [SExpr] -> MatchRow -> Fresh MatchRow
normalizeRowWithNewtypesMode hint newtypes env values (MatchRow patterns body rowIndex) = do
  result <-
    foldM
      ( \(done, b) (value, pattern) -> do
          (p, rhs, _) <- normalizePatternWithNewtypesMode (clearOuterCovered hint) newtypes env value pattern b
          freshPure (p : done, rhs)
      )
      ([], body)
      (zip values patterns)
  case result of { (ps, b) -> freshPure (MatchRow (reverse ps) b rowIndex) }

normalizePattern :: DataEnv -> SExpr -> SPattern -> SExpr -> Fresh (SPattern, SExpr)
normalizePattern = normalizePatternWithNewtypes Set.empty

normalizePatternWithNewtypes :: Set String -> DataEnv -> SExpr -> SPattern -> SExpr -> Fresh (SPattern, SExpr)
normalizePatternWithNewtypes newtypes env value pattern body = do
  (p, rhs, _) <- normalizePatternWithNewtypesMode MatrixOrdinary newtypes env value pattern body
  freshPure (p, rhs)

peelOuterAs :: SPattern -> ([Either String Binder], SPattern)
peelOuterAs pat =
  let go acc p = case p of
        SAsPattern n inner -> go (Left n : acc) inner
        SLocalAsPattern b inner -> go (Right b : acc) inner
        _ -> (reverse acc, p)
   in go [] pat

bindOuterAs :: SExpr -> [Either String Binder] -> SExpr -> SExpr
bindOuterAs val binders body =
  foldlStrict
    (\acc b -> case b of Left n -> SLet n val acc; Right binder -> SLocalLet binder val acc)
    body
    (reverse binders)

-- Bind a shared scrutinee via a lazy 2-tuple wrapper so it stays WHNF-lazy
-- (never forcing bottoms before matching), enters the branch as a single
-- QualifiedKnown binding (Classes.hs:3485-3505), and projects outer datatype /
-- newtype interfaces before body ProjectCase barriers via the bare Parameter
-- DeclaredPoly outer root proxy (Constraint.hs:2177-2183,2206-2240).
bindMonoScrutinee :: String -> SExpr -> SExpr -> SExpr
bindMonoScrutinee tmp source body =
  SCase
    (SApp (SApp (SConstructor "(,)") source) (SConstructor "()"))
    [SAlternative (SConstructorPattern "(,)" [Just tmp, Nothing]) body]

-- True iff at least two alternatives have patterns other than a bare wildcard
-- (SDefaultPattern Nothing). Counts up to 2 without inspecting RHSs or guards.
atLeastTwoNonWild :: [SAlternative] -> Bool
atLeastTwoNonWild =
  let go seen alts = case alts of
        [] -> False
        SAlternative (SDefaultPattern Nothing) _ : rest -> go seen rest
        _ : rest ->
          if seen >= (1 :: Int)
            then True
            else let next = seen + 1 in seq next (go next rest)
   in go 0

data SpineFrame
  = SpineAs
  | SpineLazy
  | SpineNewtype

-- Single-pass structural summary along the unary @ / ~ / newtype spine:
--   exposedAnn: an inner :: annotation not isolated by a non-var-like ~pat
--   varLike:    only variables, wildcards, @, ::, and ~
--   asWithAnn:  var-like pattern containing @ over ::
--   pureLazy:   no strict discrimination outside ~ and no @ over exposed ::
--   needsShare: combines @ with strict discrimination or exposed :: at this
--               scrutinee (directly or through pure newtype unwraps)
data PatternInfo = PatternInfo !Bool !Bool !Bool !Bool !Bool

patNeedsShare :: PatternInfo -> Bool
patNeedsShare (PatternInfo _ _ _ _ needsShare) = needsShare

classifyPattern :: Set String -> SPattern -> PatternInfo
classifyPattern newtypes root =
  let step (PatternInfo exposedAnn varLike asWithAnn pureLazy needsShare) frame = case frame of
        SpineAs ->
          let nextPure = not exposedAnn && pureLazy
           in PatternInfo exposedAnn varLike exposedAnn nextPure (not nextPure)
        SpineLazy ->
          if varLike
            then PatternInfo exposedAnn True asWithAnn (not asWithAnn) asWithAnn
            else PatternInfo False False False True False
        SpineNewtype ->
          PatternInfo exposedAnn False False pureLazy needsShare
      descend frames pat = case pat of
        SAsPattern _ inner -> descend (SpineAs : frames) inner
        SLocalAsPattern _ inner -> descend (SpineAs : frames) inner
        SLazyPattern inner -> descend (SpineLazy : frames) inner
        SNestedPattern ctor [sub] ->
          if Set.member compareString ctor newtypes
            then descend (SpineNewtype : frames) sub
            else foldlStrict step (PatternInfo False False False False False) frames
        SDefaultPattern _ ->
          foldlStrict step (PatternInfo False True False True False) frames
        SLocalVariablePattern _ ->
          foldlStrict step (PatternInfo False True False True False) frames
        SAnnotatedPattern _ _ ->
          foldlStrict step (PatternInfo True True False True False) frames
        SLocalAnnotatedPattern _ _ ->
          foldlStrict step (PatternInfo True True False True False) frames
        SConstructorPattern ctor [_] ->
          let isNewtype = Set.member compareString ctor newtypes
           in foldlStrict step (PatternInfo False False False isNewtype False) frames
        SLocalConstructorPattern ctor [_] ->
          let isNewtype = Set.member compareString ctor newtypes
           in foldlStrict step (PatternInfo False False False isNewtype False) frames
        _ ->
          foldlStrict step (PatternInfo False False False False False) frames
   in descend [] root

data NewtypeStep = NewtypeStep ![Either String Binder] !String

data NewtypeSpine = NewtypeSpine ![NewtypeStep] ![Either String Binder] !SPattern

peelNewtypeSpine :: Set String -> SPattern -> NewtypeSpine
peelNewtypeSpine newtypes root =
  let go revSteps curAs pat = case pat of
        SAsPattern n inner -> go revSteps (Left n : curAs) inner
        SLocalAsPattern b inner -> go revSteps (Right b : curAs) inner
        SNestedPattern ctor [sub] ->
          if Set.member compareString ctor newtypes
            then go (NewtypeStep (reverse curAs) ctor : revSteps) [] sub
            else NewtypeSpine (reverse revSteps) (reverse curAs) pat
        SConstructorPattern ctor [field] ->
          if Set.member compareString ctor newtypes
            then NewtypeSpine (reverse (NewtypeStep (reverse curAs) ctor : revSteps)) [] (SDefaultPattern field)
            else NewtypeSpine (reverse revSteps) (reverse curAs) pat
        SLocalConstructorPattern ctor [field] ->
          if Set.member compareString ctor newtypes
            then NewtypeSpine (reverse (NewtypeStep (reverse curAs) ctor : revSteps)) [] (maybe wild SLocalVariablePattern field)
            else NewtypeSpine (reverse revSteps) (reverse curAs) pat
        _ -> NewtypeSpine (reverse revSteps) (reverse curAs) pat
   in go [] [] root

spineHasAnyAs :: [NewtypeStep] -> [Either String Binder] -> Bool
spineHasAnyAs steps tailAs =
  not (null tailAs) || any (\(NewtypeStep stepAs _) -> not (null stepAs)) steps

unwrapNewtypeSpine ::
  SExpr ->
  [NewtypeStep] ->
  [Either String Binder] ->
  Fresh (String, [(String, SExpr)], [(Either String Binder, SExpr)])
unwrapNewtypeSpine startVal steps tailAs =
  let addAliases val revAcc binders =
        foldlStrict (\acc b -> (b, val) : acc) revAcc binders
      go curVal revUnwraps revAliases remaining = case remaining of
        [] -> case revUnwraps of
          (lastName, _) : _ ->
            freshPure (lastName, revUnwraps, reverse (addAliases curVal revAliases tailAs))
          [] -> freshFail "empty newtype spine"
        NewtypeStep stepAs ctor : rest -> do
          unwrapped <- freshName "newtypeValue"
          payload <- freshName "newtypeField"
          let unwrapExpr = SCase curVal [SAlternative (SConstructorPattern ctor [Just payload]) (SVar payload)]
              nextAliases = addAliases curVal revAliases stepAs
          go (SVar unwrapped) ((unwrapped, unwrapExpr) : revUnwraps) nextAliases rest
   in go startVal [] [] steps

lowerLazyNewtypeSpineWithAliases ::
  MatrixHint ->
  Set String ->
  DataEnv ->
  SExpr ->
  [NewtypeStep] ->
  [Either String Binder] ->
  SPattern ->
  SExpr ->
  Fresh SExpr
lowerLazyNewtypeSpineWithAliases hint newtypes env value steps tailAs lazyInner body = do
  scrut <- freshName "lazyScrutinee"
  name <- freshName "lazyPatternMatch"
  (innermost, revUnwraps, aliasEntries) <- unwrapNewtypeSpine (SVar scrut) steps tailAs
  let innerVars = lazyVariables lazyInner
      innerTree = buildLazyTree innerVars
      packedInner = packLazyTree innerTree
      aliasTree = buildLazyTree aliasEntries
      packedAliases = packLazyExprTree aliasTree
      aliasBinders = map fst aliasEntries
  cannotFail <- case Desugar.patternCannotFail env lazyInner of Left e -> freshFail e; Right result -> freshPure result
  let fallback =
        if cannotFail
          then []
          else [SAlternative wild (SApp (SPrimitive PPanic) (SStringLit "Irrefutable pattern failed"))]
  innerMatched <- lowerWithNewtypes newtypes env (SCase (SVar innermost) (SAlternative lazyInner packedInner : fallback))
  innerMatchName <- freshName "lazyInnerMatch"
  let pairCore =
        SLet
          innerMatchName
          innerMatched
          (SApp (SApp (SConstructor "(,)") packedAliases) (SVar innerMatchName))
      pairBody = foldlStrict (\acc (u, e) -> SLet u e acc) pairCore revUnwraps
      pairRhs = SApp (SLam scrut Nothing pairBody) value
  projHead <- freshName "lazyPatternHead"
  projTail <- freshName "lazyPatternTail"
  let aliasRoot =
        SCase
          (SVar name)
          [SAlternative (SConstructorPattern "(,)" [Just projHead, Nothing]) (SVar projHead)]
      innerRoot =
        SCase
          (SVar name)
          [SAlternative (SConstructorPattern "(,)" [Nothing, Just projTail]) (SVar projTail)]
  aliasBindings <- lazyTreeBindings aliasRoot (mapLazyTree fst aliasTree)
  innerBindings <- lazyTreeBindings innerRoot innerTree
  let bindingsBody = bindLazyBindings aliasBindings (bindLazyBindings innerBindings body)
      demanded = case hint of
        MatrixGuardResolved usedLex usedSlots outerCovered ->
          outerCovered
            || lazyVarsDemanded aliasBinders usedLex usedSlots
            || lazyVarsDemanded innerVars usedLex usedSlots
        MatrixOrdinary ->
          exprDemandsVars (append aliasBinders innerVars) body
  if demanded
    then freshPure (SLet name pairRhs bindingsBody)
    else do
      witness <- freshName "lazyPatternWitness"
      freshPure (SLet name pairRhs (SApp (SLam witness Nothing bindingsBody) (SVar name)))

lowerSingleNewtypeSpine ::
  MatrixHint ->
  Maybe SType ->
  Set String ->
  DataEnv ->
  SExpr ->
  [NewtypeStep] ->
  [Either String Binder] ->
  SPattern ->
  SExpr ->
  Int ->
  Fresh (SExpr, [Int])
lowerSingleNewtypeSpine hint mode newtypes env value steps tailAs leaf body rowIndex =
  let bindAliasPairs pairs target =
        foldlStrict
          (\acc (b, expr) -> case b of Left n -> SLet n expr acc; Right binder -> SLocalLet binder expr acc)
          target
          (reverse pairs)
   in case leaf of
        SLazyPattern lazyInner ->
          if isVarLikePattern lazyInner
            then lowerSingleVarLikeNewtypeSpine hint mode newtypes env value steps tailAs leaf body rowIndex
            else
              if spineHasAnyAs steps tailAs
                then do
                  lowered <- lowerLazyNewtypeSpineWithAliases hint newtypes env value steps tailAs lazyInner body
                  if hintResolvedLeaves hint
                    then freshPure (lowered, [rowIndex])
                    else matrixReadyWithNewtypesMode MatrixOrdinary mode newtypes env [value] [MatchRow [wild] lowered rowIndex]
                else do
                  (innermost, revUnwraps, _) <- unwrapNewtypeSpine value steps []
                  lowered <- lazyPatternBindingsWithNewtypesMode (clearOuterCovered hint) [] newtypes env (SVar innermost) lazyInner body
                  let wrapped = foldlStrict (\acc (u, e) -> SLet u e acc) lowered revUnwraps
                  if hintResolvedLeaves hint
                    then freshPure (wrapped, [rowIndex])
                    else matrixReadyWithNewtypesMode MatrixOrdinary mode newtypes env [value] [MatchRow [wild] wrapped rowIndex]
        _ ->
          if isVarLikePattern leaf
            then lowerSingleVarLikeNewtypeSpine hint mode newtypes env value steps tailAs leaf body rowIndex
            else do
              (innermost, revUnwraps, aliasEntries) <- unwrapNewtypeSpine value steps tailAs
              let bodyWithAliases = bindAliasPairs aliasEntries body
              (matched, used) <-
                matrixWithNewtypesMode
                  (clearOuterCovered hint)
                  mode
                  newtypes
                  env
                  [SVar innermost]
                  [MatchRow [leaf] bodyWithAliases rowIndex]
              freshPure (foldlStrict (\acc (u, e) -> SLet u e acc) matched revUnwraps, used)

lowerSingleVarLikeNewtypeSpine ::
  MatrixHint ->
  Maybe SType ->
  Set String ->
  DataEnv ->
  SExpr ->
  [NewtypeStep] ->
  [Either String Binder] ->
  SPattern ->
  SExpr ->
  Int ->
  Fresh (SExpr, [Int])
lowerSingleVarLikeNewtypeSpine hint mode newtypes env value steps tailAs leaf body rowIndex = do
  (innermost, revUnwraps, aliasEntries) <- unwrapNewtypeSpine value steps tailAs
  resolvedBody <-
    if hintResolvedLeaves hint
      then freshPure body
      else do
        canFail <- freshLift (guardCanFailWith env body)
        if canFail
          then freshFail "non-exhaustive patterns"
          else
            if hasGuardedRhs body
              then resolveGuardRhs mode newtypes env Nothing body
              else freshPure body
  let aliasBinders = map fst aliasEntries
      demanded = case hint of
        MatrixGuardResolved usedLex usedSlots outerCovered ->
          outerCovered
            || lazyVarsDemanded aliasBinders usedLex usedSlots
            || irrefPatternDemandsScrut usedLex usedSlots leaf
        MatrixOrdinary ->
          exprDemandsVars (append aliasBinders (lazyVariables leaf)) resolvedBody
            || exprDemandsValue value resolvedBody
  leafBody <-
    if demanded
      then freshPure (bindVarLikePattern (SVar innermost) leaf resolvedBody)
      else do
        witness <- freshName "newtypeWitness"
        freshPure
          ( bindVarLikePattern
              (SVar innermost)
              leaf
              (SApp (SLam witness Nothing resolvedBody) (preferredGuardWitness innermost leaf))
          )
  let withAliases =
        foldlStrict
          (\acc (b, expr) -> case b of Left n -> SLet n expr acc; Right binder -> SLocalLet binder expr acc)
          leafBody
          (reverse aliasEntries)
      wrapped = foldlStrict (\acc (u, e) -> SLet u e acc) withAliases revUnwraps
  freshPure (wrapped, [rowIndex])

normalizePatternWithNewtypesMode :: MatrixHint -> Set String -> DataEnv -> SExpr -> SPattern -> SExpr -> Fresh (SPattern, SExpr, MatrixHint)
normalizePatternWithNewtypesMode hint newtypes env value pattern body =
  case peelNewtypeSpine newtypes pattern of
    NewtypeSpine [] outerAs inner ->
      let outerUsed = case hint of
            MatrixOrdinary -> False
            MatrixGuardResolved usedLex usedSlots covered ->
              covered || lazyVarsDemanded outerAs usedLex usedSlots
          nextHint = case hint of
            MatrixOrdinary -> MatrixOrdinary
            MatrixGuardResolved usedLex usedSlots _ ->
              MatrixGuardResolved usedLex usedSlots outerUsed
       in case inner of
            SLazyPattern lazyInner -> do
              b <- lazyPatternBindingsWithNewtypesMode hint outerAs newtypes env value lazyInner body
              freshPure (wild, b, clearOuterCovered hint)
            _ -> freshPure (inner, bindOuterAs value outerAs body, nextHint)
    NewtypeSpine steps tailAs leaf ->
      case leaf of
        SLazyPattern lazyInner ->
          if not (isVarLikePattern lazyInner) && spineHasAnyAs steps tailAs
            then do
              lowered <- lowerLazyNewtypeSpineWithAliases hint newtypes env value steps tailAs lazyInner body
              freshPure (wild, lowered, clearOuterCovered hint)
            else
              let (outerAs, inner) = peelOuterAs pattern
               in freshPure (inner, bindOuterAs value outerAs body, clearOuterCovered hint)
        _ ->
          let (outerAs, inner) = peelOuterAs pattern
           in freshPure (inner, bindOuterAs value outerAs body, clearOuterCovered hint)

patternHasStringHook :: SPattern -> Bool
patternHasStringHook root =
  let go pending = case pending of
        [] -> False
        pat : rest -> case pat of
          SOverloadedStringPattern _ _ _ -> True
          SIndexedStringPattern _ _ _ -> True
          SAsPattern _ inner -> go (inner : rest)
          SLocalAsPattern _ inner -> go (inner : rest)
          SLazyPattern inner -> go (inner : rest)
          SNestedPattern _ ps -> go (append ps rest)
          SInfixPatternChain first items -> go (first : append (map snd items) rest)
          SRecordPattern _ fields -> go (append (map snd fields) rest)
          _ -> go rest
   in go [root]

bindVarLikePattern :: SExpr -> SPattern -> SExpr -> SExpr
bindVarLikePattern value root body =
  let collect wrappers pat = case pat of
        SDefaultPattern Nothing -> wrappers
        SDefaultPattern (Just n) -> (\b -> SLet n value b) : wrappers
        SLocalVariablePattern binder -> (\b -> SLocalLet binder value b) : wrappers
        SAnnotatedPattern n ann -> (\b -> SLet n (SAnn value ann) b) : wrappers
        SLocalAnnotatedPattern binder ann -> (\b -> SLocalLet binder (SAnn value ann) b) : wrappers
        SAsPattern n inner -> collect ((\b -> SLet n value b) : wrappers) inner
        SLocalAsPattern binder inner -> collect ((\b -> SLocalLet binder value b) : wrappers) inner
        SLazyPattern inner -> collect wrappers inner
        _ -> wrappers
   in foldlStrict (\acc wrap -> wrap acc) body (collect [] root)

lazyVarsDemanded :: [Either String Binder] -> Set String -> IntSet -> Bool
lazyVarsDemanded vars usedLex usedSlots =
  any
    ( \v -> case v of
        Left n -> Set.member compareString n usedLex
        Right (Binder i _) -> IS.member (V.toInt i) usedSlots
    )
    vars

irrefPatternDemandsScrut :: Set String -> IntSet -> SPattern -> Bool
irrefPatternDemandsScrut usedLex usedSlots root =
  let go demanded pat = case pat of
        SDefaultPattern Nothing -> demanded
        SDefaultPattern (Just n) -> demanded || Set.member compareString n usedLex
        SLocalVariablePattern (Binder i _) -> demanded || IS.member (V.toInt i) usedSlots
        SAnnotatedPattern n _ -> demanded || Set.member compareString n usedLex
        SLocalAnnotatedPattern (Binder i _) _ -> demanded || IS.member (V.toInt i) usedSlots
        SAsPattern n inner ->
          let next = demanded || Set.member compareString n usedLex
           in seq next (go next inner)
        SLocalAsPattern (Binder i _) inner ->
          let next = demanded || IS.member (V.toInt i) usedSlots
           in seq next (go next inner)
        SLazyPattern inner -> go demanded inner
        _ -> True
   in go False root

-- Keep the binding for each delayed projection paired with the reference
-- packed by the successful match, in pattern order.
lazyVariables :: SPattern -> [Either String Binder]
lazyVariables = patternBindersInOrder

data LazyTree a
  = LazyEmpty
  | LazyLeaf a
  | LazyBranch !(LazyTree a) !(LazyTree a)

splitAtStrict :: forall a. Int -> [a] -> ([a], [a])
splitAtStrict n xs =
  let go k revL rest =
        if k <= 0
          then (reverse revL, rest)
          else case rest of
            [] -> (reverse revL, [])
            y : ys -> go (k - 1) (y : revL) ys
   in go n [] xs

buildLazyTree :: forall a. [a] -> LazyTree a
buildLazyTree xs =
  let go n ys = case ys of
        [] -> LazyEmpty
        [x] -> LazyLeaf x
        _ ->
          let half = quotInt n 2
           in case splitAtStrict half ys of
                (left, right) ->
                  let l = go half left
                      r = go (n - half) right
                   in seq l (seq r (LazyBranch l r))
   in go (length xs) xs

packLazyTree :: LazyTree (Either String Binder) -> SExpr
packLazyTree tree = case tree of
  LazyEmpty -> SConstructor "()"
  LazyLeaf v -> case v of Left n -> SVar n; Right binder -> SLocalUse binder
  LazyBranch l r -> SApp (SApp (SConstructor "(,)") (packLazyTree l)) (packLazyTree r)

packLazyExprTree :: LazyTree (Either String Binder, SExpr) -> SExpr
packLazyExprTree tree = case tree of
  LazyEmpty -> SConstructor "()"
  LazyLeaf (_, expr) -> expr
  LazyBranch l r -> SApp (SApp (SConstructor "(,)") (packLazyExprTree l)) (packLazyExprTree r)

mapLazyTree :: forall a b. (a -> b) -> LazyTree a -> LazyTree b
mapLazyTree f tree = case tree of
  LazyEmpty -> LazyEmpty
  LazyLeaf x -> LazyLeaf (f x)
  LazyBranch l r ->
    let l1 = mapLazyTree f l
        r1 = mapLazyTree f r
     in seq l1 (seq r1 (LazyBranch l1 r1))

lazyTreePaths :: forall a. LazyTree a -> [(a, [Bool])]
lazyTreePaths tree =
  let go revPath acc t = case t of
        LazyEmpty -> acc
        LazyLeaf x -> (x, reverse revPath) : acc
        LazyBranch l r -> go (False : revPath) (go (True : revPath) acc r) l
   in go [] [] tree

projectLazyPath :: [Bool] -> SExpr -> Fresh SExpr
projectLazyPath path root = case path of
  [] -> freshPure root
  goRight : rest -> do
    field <- freshName (if goRight then "lazyPatternTail" else "lazyPatternHead")
    selected <- projectLazyPath rest (SVar field)
    let pat =
          if goRight
            then SConstructorPattern "(,)" [Nothing, Just field]
            else SConstructorPattern "(,)" [Just field, Nothing]
    freshPure (SCase root [SAlternative pat selected])

lazyTreeBindings :: SExpr -> LazyTree (Either String Binder) -> Fresh [(Either String Binder, SExpr)]
lazyTreeBindings root tree =
  mapM
    ( \(v, path) -> do
        projection <- projectLazyPath path root
        freshPure (v, projection)
    )
    (lazyTreePaths tree)

bindLazyBindings :: [(Either String Binder, SExpr)] -> SExpr -> SExpr
bindLazyBindings bindings body =
  let bind v = case v of Left n -> SLet n; Right binder -> SLocalLet binder
   in foldlStrict (\b (v, p) -> bind v p b) body (reverse bindings)

lazyPatternBindingsWithNewtypes :: Set String -> DataEnv -> SExpr -> SPattern -> SExpr -> Fresh SExpr
lazyPatternBindingsWithNewtypes = lazyPatternBindingsWithNewtypesMode MatrixOrdinary []

lazyPatternBindingsWithNewtypesMode :: MatrixHint -> [Either String Binder] -> Set String -> DataEnv -> SExpr -> SPattern -> SExpr -> Fresh SExpr
lazyPatternBindingsWithNewtypesMode hint outerAs newtypes env value pattern body =
  if isVarLikePattern pattern
    then freshPure (bindOuterAs value outerAs (bindVarLikePattern value pattern body))
    else -- Share the scrutinee through a single monomorphic lambda parameter inside
    -- the let-polymorphic lazy match so inner @-aliases and fields share one
    -- instantiation of value. Pack variables in a balanced pair tree so wide
    -- lazy patterns have O(k log k) projection size and O(log k) depth.
      do
        scrut <- freshName "lazyScrutinee"
        name <- freshName "lazyPatternMatch"
        let variables = lazyVariables pattern
            tree = buildLazyTree variables
            packed = packLazyTree tree
        cannotFail <- case Desugar.patternCannotFail env pattern of Left e -> freshFail e; Right result -> freshPure result
        let fallback =
              if cannotFail
                then []
                else [SAlternative wild (SApp (SPrimitive PPanic) (SStringLit "Irrefutable pattern failed"))]
        matchedBody <- lowerWithNewtypes newtypes env (SCase (SVar scrut) (SAlternative pattern packed : fallback))
        let hasHook = patternHasStringHook pattern
            (innerDemanded, outerDemanded) = case hint of
              MatrixGuardResolved usedLex usedSlots outerCovered ->
                ( lazyVarsDemanded variables usedLex usedSlots,
                  outerCovered || lazyVarsDemanded outerAs usedLex usedSlots
                )
              _ ->
                let innerLive = exprDemandsVars variables body
                    outerLive =
                      if not (null outerAs)
                        then exprDemandsVars outerAs body
                        else not hasHook && exprDemandsValue value body
                 in (innerLive, outerLive)
        if not (null outerAs)
          then do
            -- Share the scrutinee once between every outer @-alias and the lazy
            -- match body by packing (scrut, match) under one monomorphic lambda
            -- inside the let-polymorphic lazyPatternMatch. Outer aliases stay
            -- lazy and polymorphic while sharing inner type and class obligations.
            let pairRhs =
                  SApp
                    (SLam scrut Nothing (SApp (SApp (SConstructor "(,)") (SVar scrut)) matchedBody))
                    value
            projHead <- freshName "lazyPatternHead"
            projTail <- freshName "lazyPatternTail"
            let outerProj =
                  SCase
                    (SVar name)
                    [SAlternative (SConstructorPattern "(,)" [Just projHead, Nothing]) (SVar projHead)]
                innerRoot =
                  SCase
                    (SVar name)
                    [SAlternative (SConstructorPattern "(,)" [Nothing, Just projTail]) (SVar projTail)]
            bindings <- lazyTreeBindings innerRoot tree
            let bindingsBody = bindOuterAs outerProj outerAs (bindLazyBindings bindings body)
            if innerDemanded || outerDemanded
              then freshPure (SLet name pairRhs bindingsBody)
              else do
                witness <- freshName "lazyPatternWitness"
                freshPure (SLet name pairRhs (SApp (SLam witness Nothing bindingsBody) (SVar name)))
          else do
            bindings <- lazyTreeBindings (SVar name) tree
            let matched = SApp (SLam scrut Nothing matchedBody) value
                bindingsBody = bindLazyBindings bindings body
            if innerDemanded || (outerDemanded && not hasHook)
              then freshPure (SLet name matched bindingsBody)
              else do
                witness <- freshName "lazyPatternWitness"
                freshPure (SLet name matched (SApp (SLam witness Nothing bindingsBody) (SVar name)))

stripGuardCallSite :: SExpr -> SExpr
stripGuardCallSite expression = case expression of
  SCallSite _ _ inner -> stripGuardCallSite inner
  _ -> expression

isAlwaysTrueGuard :: SExpr -> Bool
isAlwaysTrueGuard cond = case stripGuardCallSite cond of
  SBoolLit True -> True
  _ -> False

-- A bare failure in the default arm cannot be a user-written case.
-- Keep this scoped match on a guard's success edge through resolution.
-- Its miss and every failed qualifier in the arm share the same exit.
guardMatch :: SExpr -> SPattern -> SExpr -> SExpr
guardMatch source pat body =
  SCase source [SAlternative pat body, SAlternative wild SGuardFail]

guardMatchParts :: SExpr -> Maybe (SExpr, SPattern, SExpr)
guardMatchParts expression = case expression of
  SCase source [SAlternative pat body, SAlternative (SDefaultPattern Nothing) SGuardFail] ->
    Just (source, pat, body)
  _ -> Nothing

data GuardWrapper
  = WrapLet String SExpr
  | WrapLocalLet Binder SExpr
  | WrapLetRec [(String, RecursiveMode, SExpr)]
  | WrapLocalRec [(Binder, RecursiveMode, SExpr)]
  | WrapDeclScope [V.Index Declaration]
  | WrapGivenScope [String]
  | WrapBindDictionaries [String]
  | WrapSourceDefinition
  | WrapCallSite String SourceSpan
  | WrapLamApp String SExpr
  | WrapLocalLamApp Binder SExpr

applyGuardWrapper :: GuardWrapper -> SExpr -> SExpr
applyGuardWrapper wrapper body = case wrapper of
  WrapLet n rhs -> SLet n rhs body
  WrapLocalLet b rhs -> SLocalLet b rhs body
  WrapLetRec ds -> SLetRec ds body
  WrapLocalRec ds -> SLocalRec ds body
  WrapDeclScope ids -> SDeclScope ids body
  WrapGivenScope ns -> SGivenScope ns body
  WrapBindDictionaries ns -> SBindDictionaries ns body
  WrapSourceDefinition -> SSourceDefinition body
  WrapCallSite n loc -> SCallSite n loc body
  WrapLamApp w arg -> SApp (SLam w Nothing body) arg
  WrapLocalLamApp w arg -> SApp (SLocalLambda w Nothing body) arg

-- Peel scoped wrappers only when they enclose a genuine guard node.
-- Returns wrappers in inner-to-outer order for strict foldlStrict rewrapping.
peelGuardWrappers :: SExpr -> ([GuardWrapper], SExpr)
peelGuardWrappers original =
  let go acc expr = case expr of
        SGuard _ _ _ -> Just (acc, expr)
        SGuardFail -> Just (acc, expr)
        SCase _ [SAlternative _ _, SAlternative (SDefaultPattern Nothing) SGuardFail] -> Just (acc, expr)
        SLet n rhs body -> go (WrapLet n rhs : acc) body
        SLocalLet b rhs body -> go (WrapLocalLet b rhs : acc) body
        SLetRec ds body -> go (WrapLetRec ds : acc) body
        SLocalRec ds body -> go (WrapLocalRec ds : acc) body
        SDeclScope ids body -> go (WrapDeclScope ids : acc) body
        SGivenScope ns body -> go (WrapGivenScope ns : acc) body
        SBindDictionaries ns body -> go (WrapBindDictionaries ns : acc) body
        SSourceDefinition body -> go (WrapSourceDefinition : acc) body
        SCallSite n loc body -> go (WrapCallSite n loc : acc) body
        SApp (SLam w Nothing body) arg -> go (WrapLamApp w arg : acc) body
        SApp (SLocalLambda w Nothing body) arg -> go (WrapLocalLamApp w arg : acc) body
        _ -> Nothing
   in case go [] original of
        Just result -> result
        Nothing -> ([], original)

hasGuardedRhs :: SExpr -> Bool
hasGuardedRhs expression = case expression of
  SGuard _ _ _ -> True
  SGuardFail -> True
  SCase _ [SAlternative _ _, SAlternative (SDefaultPattern Nothing) SGuardFail] -> True
  SLet _ _ body -> hasGuardedRhs body
  SLocalLet _ _ body -> hasGuardedRhs body
  SLetRec _ body -> hasGuardedRhs body
  SLocalRec _ body -> hasGuardedRhs body
  SDeclScope _ body -> hasGuardedRhs body
  SGivenScope _ body -> hasGuardedRhs body
  SBindDictionaries _ body -> hasGuardedRhs body
  SSourceDefinition body -> hasGuardedRhs body
  SCallSite _ _ body -> hasGuardedRhs body
  SApp (SLam _ Nothing body) _ -> hasGuardedRhs body
  SApp (SLocalLambda _ Nothing body) _ -> hasGuardedRhs body
  _ -> False

hasDuplicatePatternVariables :: SPattern -> Bool
hasDuplicatePatternVariables pattern =
  let names = patternVariables pattern
      slots = map (\(Binder i _) -> V.toInt i) (patternLocalBinders pattern)
   in length names
        /= Set.size (Set.fromList compareString names)
        || length slots
        /= IS.size (IS.fromList slots)

validateGuardPattern :: DataEnv -> SPattern -> Either String ()
validateGuardPattern env pattern =
  if hasDuplicatePatternVariables pattern
    then Left "duplicate pattern variable"
    else validateGuardPatternArity env pattern

validateGuardPatternArity :: DataEnv -> SPattern -> Either String ()
validateGuardPatternArity env root =
  let go pending = case pending of
        [] -> Right ()
        pat : rest -> case pat of
          SConstructorPattern name fields -> do
            _ <- D.alternativeOwners env [(Just name, length fields)]
            go rest
          SLocalConstructorPattern name fields -> do
            _ <- D.alternativeOwners env [(Just name, length fields)]
            go rest
          SNestedPattern name patterns -> do
            _ <- D.alternativeOwners env [(Just name, length patterns)]
            go (append patterns rest)
          SAsPattern _ inner -> go (inner : rest)
          SLocalAsPattern _ inner -> go (inner : rest)
          SLazyPattern inner -> go (inner : rest)
          _ -> go rest
   in go [root]

guardCanFailWith :: DataEnv -> SExpr -> Either String Bool
guardCanFailWith env expression =
  let (_, core) = peelGuardWrappers expression
      branchCanFail expr =
        let (_, inner) = peelGuardWrappers expr
         in case inner of
              SGuard cond body SGuardFail ->
                if not (isAlwaysTrueGuard cond)
                  then Right True
                  else branchCanFail body
              SGuard cond body fallback -> do
                failBody <- branchCanFail body
                if isAlwaysTrueGuard cond && not failBody
                  then Right False
                  else guardCanFailWith env fallback
              SGuardFail -> Right True
              _ -> case guardMatchParts inner of
                Just (_, pat, success) -> do
                  irref <- Desugar.patternCannotFail env pat
                  if not irref
                    then Right True
                    else branchCanFail success
                Nothing -> Right False
   in case core of
        SGuard cond body fallback ->
          if not (isAlwaysTrueGuard cond)
            then guardCanFailWith env fallback
            else do
              failBody <- branchCanFail body
              if failBody
                then guardCanFailWith env fallback
                else Right False
        SGuardFail -> Right True
        _ -> case guardMatchParts core of
          Just (_, pat, success) -> do
            irref <- Desugar.patternCannotFail env pat
            if not irref
              then Right True
              else branchCanFail success
          Nothing -> Right False

isVarLikePattern :: SPattern -> Bool
isVarLikePattern pattern = case pattern of
  SDefaultPattern _ -> True
  SLocalVariablePattern _ -> True
  SAnnotatedPattern _ _ -> True
  SLocalAnnotatedPattern _ _ -> True
  SAsPattern _ inner -> isVarLikePattern inner
  SLocalAsPattern _ inner -> isVarLikePattern inner
  SLazyPattern inner -> isVarLikePattern inner
  _ -> False

preferredGuardWitness :: String -> SPattern -> SExpr
preferredGuardWitness tmp pattern =
  let findAnnotated pat = case pat of
        SAnnotatedPattern n _ -> Just (SVar n)
        SLocalAnnotatedPattern b _ -> Just (SLocalUse b)
        SAsPattern _ inner -> findAnnotated inner
        SLocalAsPattern _ inner -> findAnnotated inner
        SLazyPattern inner -> findAnnotated inner
        _ -> Nothing
      findFirstBinder best pat = case pat of
        SDefaultPattern (Just n) -> Just (SVar n)
        SLocalVariablePattern b -> Just (SLocalUse b)
        SAsPattern n inner -> findFirstBinder (Just (SVar n)) inner
        SLocalAsPattern b inner -> findFirstBinder (Just (SLocalUse b)) inner
        SLazyPattern inner -> findFirstBinder best inner
        _ -> best
   in case findAnnotated pattern of
        Just expr -> expr
        Nothing -> case findFirstBinder Nothing pattern of
          Just expr -> expr
          Nothing -> SVar tmp

deleteLexNames :: [String] -> Set String -> Set String
deleteLexNames names s = foldlStrict (\m n -> Set.delete compareString n m) s names

deleteLocalSlots :: [Binder] -> IntSet -> IntSet
deleteLocalSlots binders s = foldlStrict (\m (Binder i _) -> IS.delete (V.toInt i) m) s binders

addPatternCandidates :: SPattern -> (Set String, IntSet) -> (Set String, IntSet)
addPatternCandidates pat (lexSet, slotSet) =
  let lex1 = foldlStrict (\s n -> Set.insert compareString n s) lexSet (lexicalPatternVariables pat)
      slot1 = foldlStrict (\s (Binder i _) -> IS.insert (V.toInt i) s) slotSet (patternLocalBinders pat)
   in seq lex1 (seq slot1 (lex1, slot1))

addWrapperCandidates :: GuardWrapper -> (Set String, IntSet) -> (Set String, IntSet)
addWrapperCandidates wrapper (lexSet, slotSet) = case wrapper of
  WrapLet n _ ->
    let lex1 = Set.insert compareString n lexSet
     in seq lex1 (lex1, slotSet)
  WrapLocalLet (Binder i _) _ ->
    let slot1 = IS.insert (V.toInt i) slotSet
     in seq slot1 (lexSet, slot1)
  WrapLetRec ds ->
    let lex1 = foldlStrict (\s (n, _, _) -> Set.insert compareString n s) lexSet ds
     in seq lex1 (lex1, slotSet)
  WrapLocalRec ds ->
    let slot1 = foldlStrict (\s (Binder i _, _, _) -> IS.insert (V.toInt i) s) slotSet ds
     in seq slot1 (lexSet, slot1)
  _ -> (lexSet, slotSet)

data BindingState
  = BoundOpaque
  | BoundLet !Int

data NodeEdges
  = NodeEdges ![Int] ![String] ![Int]

data GraphWork
  = GraphExpr !Int !(Map String BindingState) !(IntMap BindingState) SExpr
  | GraphPat !Int !(Map String BindingState) !(IntMap BindingState) SPattern

-- Match Classes.hs:332-340,2923-2925 exactly: inspect only the first
-- SQualified after leading SForall binders.
hasQualifiedClasses :: SType -> Bool
hasQualifiedClasses ty = case ty of
  SForall _ _ _ body -> hasQualifiedClasses body
  SQualified preds _ -> not (null preds)
  _ -> False

isClosedSignatureExpr :: SExpr -> Maybe SExpr
isClosedSignatureExpr expr = case expr of
  SSignature inner (SAnnotation [] _) -> Just inner
  _ -> Nothing

-- Two-phase demand-reachability search over fixed candidate sets:
-- Phase 1 visits every AST node at most once on an explicit tail-recursive
-- stack, assigning each unsigned local let/rec binding a unique bid (>= 1)
-- and recording edges under its owning bid (0 = live root or self-closing
-- signed boundary).
-- Phase 2 propagates reachability from live seed roots in O(V + E) time
-- with strict IntMap/IntSet/Set updates and O(1) call stack.
collectUsedGraph ::
  Set String ->
  IntSet ->
  Int ->
  [Int] ->
  [GraphWork] ->
  (Set String, IntSet) ->
  (Set String, IntSet)
collectUsedGraph candLex candSlots initialBid seedRoots initialWork initialFound =
  let candLexCount = Set.size candLex
      candSlotCount = IS.size candSlots
      insertOpaqueLex m n =
        let m1 = M.insert compareString n BoundOpaque m
         in seq m1 m1
      insertOpaqueSlot m (Binder i _) =
        let m1 = IM.insert (V.toInt i) BoundOpaque m
         in seq m1 m1
      bindOpaqueLex names env = foldlStrict insertOpaqueLex env names
      bindOpaqueSlots binders env = foldlStrict insertOpaqueSlot env binders
      addBidEdge owner dep graph =
        if owner == dep
          then graph
          else case IM.lookup owner graph of
            Nothing ->
              let e = NodeEdges [dep] [] []
                  g1 = IM.insert owner e graph
               in seq e (seq g1 g1)
            Just (NodeEdges ds ls ss) -> case ds of
              d : _ ->
                if d == dep
                  then graph
                  else
                    let e = NodeEdges (dep : ds) ls ss
                        g1 = IM.insert owner e graph
                     in seq e (seq g1 g1)
              [] ->
                let e = NodeEdges [dep] ls ss
                    g1 = IM.insert owner e graph
                 in seq e (seq g1 g1)
      addLexEdge owner key graph = case IM.lookup owner graph of
        Nothing ->
          let e = NodeEdges [] [key] []
              g1 = IM.insert owner e graph
           in seq e (seq g1 g1)
        Just (NodeEdges ds ls ss) -> case ls of
          l : _ ->
            if eqString l key
              then graph
              else
                let e = NodeEdges ds (key : ls) ss
                    g1 = IM.insert owner e graph
                 in seq e (seq g1 g1)
          [] ->
            let e = NodeEdges ds [key] ss
                g1 = IM.insert owner e graph
             in seq e (seq g1 g1)
      addSlotEdge owner key graph = case IM.lookup owner graph of
        Nothing ->
          let e = NodeEdges [] [] [key]
              g1 = IM.insert owner e graph
           in seq e (seq g1 g1)
        Just (NodeEdges ds ls ss) -> case ss of
          s : _ ->
            if s == key
              then graph
              else
                let e = NodeEdges ds ls (key : ss)
                    g1 = IM.insert owner e graph
                 in seq e (seq g1 g1)
          [] ->
            let e = NodeEdges ds ls [key]
                g1 = IM.insert owner e graph
             in seq e (seq g1 g1)
      recordLexKey owner lexEnv key graph found@(foundLex, foundSlots) =
        case M.lookup compareString key lexEnv of
          Just BoundOpaque -> (graph, found)
          Just (BoundLet dep) ->
            let g1 = addBidEdge owner dep graph
             in seq g1 (g1, found)
          Nothing ->
            if Set.member compareString key candLex && not (Set.member compareString key foundLex)
              then
                if owner == 0
                  then
                    let next = Set.insert compareString key foundLex
                     in seq next (graph, (next, foundSlots))
                  else
                    let g1 = addLexEdge owner key graph
                     in seq g1 (g1, found)
              else (graph, found)
      recordLex owner lexEnv name graph found =
        recordLexKey owner lexEnv (Dependency.lexicalValueName name) graph found
      recordSlot owner slotEnv (Binder i _) graph found@(foundLex, foundSlots) =
        let key = V.toInt i
         in case IM.lookup key slotEnv of
              Just BoundOpaque -> (graph, found)
              Just (BoundLet dep) ->
                let g1 = addBidEdge owner dep graph
                 in seq g1 (g1, found)
              Nothing ->
                if IS.member key candSlots && not (IS.member key foundSlots)
                  then
                    if owner == 0
                      then
                        let next = IS.insert key foundSlots
                         in seq next (graph, (foundLex, next))
                      else
                        let g1 = addSlotEdge owner key graph
                         in seq g1 (g1, found)
                  else (graph, found)
      recordRef owner lexEnv slotEnv ref graph found = case ref of
        LexicalRef n -> recordLex owner lexEnv n graph found
        LocalRef b -> recordSlot owner slotEnv b graph found
        DeclRef _ _ -> (graph, found)
      pushExprs owner lexEnv slotEnv exprs rest =
        foldlStrict (\w e -> GraphExpr owner lexEnv slotEnv e : w) rest exprs
      pushPats owner lexEnv slotEnv pats rest =
        foldlStrict (\w p -> GraphPat owner lexEnv slotEnv p : w) rest pats
      build nextBid graph work found@(foundLex, foundSlots) =
        if Set.size foundLex == candLexCount && IS.size foundSlots == candSlotCount
          then (graph, found)
          else case work of
            [] -> (graph, found)
            item : rest -> case item of
              GraphPat owner lexEnv slotEnv pat -> case pat of
                SOverloadedStringPattern _ eq conv ->
                  case recordLex owner lexEnv eq graph found of
                    (g1, f1) -> case recordLex owner lexEnv conv g1 f1 of
                      (g2, f2) -> seq g2 (seq f2 (build nextBid g2 rest f2))
                SIndexedStringPattern _ eq conv ->
                  case recordRef owner lexEnv slotEnv eq graph found of
                    (g1, f1) -> case recordRef owner lexEnv slotEnv conv g1 f1 of
                      (g2, f2) -> seq g2 (seq f2 (build nextBid g2 rest f2))
                SAsPattern _ inner -> build nextBid graph (GraphPat owner lexEnv slotEnv inner : rest) found
                SLocalAsPattern _ inner -> build nextBid graph (GraphPat owner lexEnv slotEnv inner : rest) found
                SLazyPattern inner -> build nextBid graph (GraphPat owner lexEnv slotEnv inner : rest) found
                SNestedPattern _ ps -> build nextBid graph (pushPats owner lexEnv slotEnv ps rest) found
                SInfixPatternChain first items ->
                  build nextBid graph (GraphPat owner lexEnv slotEnv first : pushPats owner lexEnv slotEnv (map snd items) rest) found
                SRecordPattern _ fields ->
                  build nextBid graph (pushPats owner lexEnv slotEnv (map snd fields) rest) found
                _ -> build nextBid graph rest found
              GraphExpr owner lexEnv slotEnv term -> case term of
                SVar n ->
                  case recordLex owner lexEnv n graph found of
                    (g1, f1) -> seq g1 (seq f1 (build nextBid g1 rest f1))
                SLocalUse b ->
                  case recordSlot owner slotEnv b graph found of
                    (g1, f1) -> seq g1 (seq f1 (build nextBid g1 rest f1))
                SApplyDictionaries f names ->
                  case recordRef owner lexEnv slotEnv f graph found of
                    (g1, f1) ->
                      case foldlStrict
                        (\(gAcc, fAcc) n -> recordLexKey owner lexEnv n gAcc fAcc)
                        (g1, f1)
                        names of
                        (g2, f2) -> seq g2 (seq f2 (build nextBid g2 rest f2))
                SWantedScope _ env ->
                  case foldlStrict
                    (\(gAcc, fAcc) (_, ref) -> recordRef owner lexEnv slotEnv ref gAcc fAcc)
                    (graph, found)
                    (wantedScopeRefs [] env) of
                    (g1, f1) -> seq g1 (seq f1 (build nextBid g1 rest f1))
                SWantedRefs _ candidates ->
                  case foldlStrict
                    (\(gAcc, fAcc) (_, ref) -> recordRef owner lexEnv slotEnv ref gAcc fAcc)
                    (graph, found)
                    candidates of
                    (g1, f1) -> seq g1 (seq f1 (build nextBid g1 rest f1))
                SWanted _ candidates ->
                  case foldlStrict
                    (\(gAcc, fAcc) (_, n) -> recordLex owner lexEnv n gAcc fAcc)
                    (graph, found)
                    candidates of
                    (g1, f1) -> seq g1 (seq f1 (build nextBid g1 rest f1))
                SGivenScope names body ->
                  case foldlStrict
                    (\(gAcc, fAcc) n -> recordLex owner lexEnv n gAcc fAcc)
                    (graph, found)
                    names of
                    (g1, f1) -> seq g1 (seq f1 (build nextBid g1 (GraphExpr owner lexEnv slotEnv body : rest) f1))
                SBindDictionaries names body ->
                  let innerLex = bindOpaqueLex names lexEnv
                   in seq innerLex (build nextBid graph (GraphExpr owner innerLex slotEnv body : rest) found)
                SSignature inner (SAnnotation [] _) ->
                  build nextBid graph (GraphExpr 0 lexEnv slotEnv inner : rest) found
                SSignature inner _ ->
                  build nextBid graph (GraphExpr owner lexEnv slotEnv inner : rest) found
                SAnn inner (SAnnotation [] ty) ->
                  let nextOwner = if hasQualifiedClasses ty then 0 else owner
                   in seq nextOwner (build nextBid graph (GraphExpr nextOwner lexEnv slotEnv inner : rest) found)
                SAnn inner _ ->
                  build nextBid graph (GraphExpr owner lexEnv slotEnv inner : rest) found
                SSourceDefinition body -> build nextBid graph (GraphExpr owner lexEnv slotEnv body : rest) found
                SCallSite _ _ body -> build nextBid graph (GraphExpr owner lexEnv slotEnv body : rest) found
                SDeclScope _ body -> build nextBid graph (GraphExpr owner lexEnv slotEnv body : rest) found
                SChecked _ body -> build nextBid graph (GraphExpr owner lexEnv slotEnv body : rest) found
                SFixityScope _ body -> build nextBid graph (GraphExpr owner lexEnv slotEnv body : rest) found
                SUnaryNeg body -> build nextBid graph (GraphExpr owner lexEnv slotEnv body : rest) found
                SApp f x ->
                  build nextBid graph (GraphExpr owner lexEnv slotEnv f : GraphExpr owner lexEnv slotEnv x : rest) found
                SLam n _ body ->
                  let innerLex = M.insert compareString n BoundOpaque lexEnv
                   in seq innerLex (build nextBid graph (GraphExpr owner innerLex slotEnv body : rest) found)
                SLocalLambda (Binder i _) _ body ->
                  let innerSlots = IM.insert (V.toInt i) BoundOpaque slotEnv
                   in seq innerSlots (build nextBid graph (GraphExpr owner lexEnv innerSlots body : rest) found)
                SLet n rhs body ->
                  case isClosedSignatureExpr rhs of
                    Just inner ->
                      let innerLex = M.insert compareString n BoundOpaque lexEnv
                       in seq innerLex (build nextBid graph (GraphExpr owner innerLex slotEnv body : GraphExpr 0 lexEnv slotEnv inner : rest) found)
                    Nothing ->
                      let bid = nextBid
                          nextBid1 = bid + 1
                          innerLex = M.insert compareString n (BoundLet bid) lexEnv
                       in seq nextBid1 (seq innerLex (build nextBid1 graph (GraphExpr owner innerLex slotEnv body : GraphExpr bid lexEnv slotEnv rhs : rest) found))
                SLocalLet (Binder i _) rhs body ->
                  case isClosedSignatureExpr rhs of
                    Just inner ->
                      let innerSlots = IM.insert (V.toInt i) BoundOpaque slotEnv
                       in seq innerSlots (build nextBid graph (GraphExpr owner lexEnv innerSlots body : GraphExpr 0 lexEnv slotEnv inner : rest) found)
                    Nothing ->
                      let bid = nextBid
                          nextBid1 = bid + 1
                          innerSlots = IM.insert (V.toInt i) (BoundLet bid) slotEnv
                       in seq nextBid1 (seq innerSlots (build nextBid1 graph (GraphExpr owner lexEnv innerSlots body : GraphExpr bid lexEnv slotEnv rhs : rest) found))
                SLetRec defs body ->
                  let assign (bid, envAcc, revUnsigned, revSigned) (n, mode, rhs) =
                        case mode of
                          CheckRecursive (SAnnotation [] _) ->
                            let env1 = M.insert compareString n BoundOpaque envAcc
                             in seq env1 (bid, env1, revUnsigned, rhs : revSigned)
                          _ ->
                            let bid1 = bid + 1
                                env1 = M.insert compareString n (BoundLet bid) envAcc
                             in seq bid1 (seq env1 (bid1, env1, (bid, rhs) : revUnsigned, revSigned))
                      (nextBid1, innerLex, revUnsigned, revSigned) = foldlStrict assign (nextBid, lexEnv, [], []) defs
                      withUnsigned = foldlStrict (\w (bid, rhs) -> GraphExpr bid innerLex slotEnv rhs : w) rest revUnsigned
                      withSigned = foldlStrict (\w rhs -> GraphExpr 0 innerLex slotEnv rhs : w) withUnsigned revSigned
                   in seq nextBid1 (seq innerLex (build nextBid1 graph (GraphExpr owner innerLex slotEnv body : withSigned) found))
                SLocalRec defs body ->
                  let assign (bid, envAcc, revUnsigned, revSigned) (Binder i _, mode, rhs) =
                        case mode of
                          CheckRecursive (SAnnotation [] _) ->
                            let env1 = IM.insert (V.toInt i) BoundOpaque envAcc
                             in seq env1 (bid, env1, revUnsigned, rhs : revSigned)
                          _ ->
                            let bid1 = bid + 1
                                env1 = IM.insert (V.toInt i) (BoundLet bid) envAcc
                             in seq bid1 (seq env1 (bid1, env1, (bid, rhs) : revUnsigned, revSigned))
                      (nextBid1, innerSlots, revUnsigned, revSigned) = foldlStrict assign (nextBid, slotEnv, [], []) defs
                      withUnsigned = foldlStrict (\w (bid, rhs) -> GraphExpr bid lexEnv innerSlots rhs : w) rest revUnsigned
                      withSigned = foldlStrict (\w rhs -> GraphExpr 0 lexEnv innerSlots rhs : w) withUnsigned revSigned
                   in seq nextBid1 (seq innerSlots (build nextBid1 graph (GraphExpr owner lexEnv innerSlots body : withSigned) found))
                SCase scrut arms ->
                  let armWork =
                        foldlStrict
                          ( \w (SAlternative p b) ->
                              let innerLex = bindOpaqueLex (lexicalPatternVariables p) lexEnv
                                  innerSlots = bindOpaqueSlots (patternLocalBinders p) slotEnv
                               in seq innerLex (seq innerSlots (GraphPat owner lexEnv slotEnv p : GraphExpr owner innerLex innerSlots b : w))
                          )
                          rest
                          arms
                   in build nextBid graph (GraphExpr owner lexEnv slotEnv scrut : armWork) found
                SEquations rows ->
                  let rowWork =
                        foldlStrict
                          ( \w (ps, b) ->
                              let innerLex = bindOpaqueLex (concatMap lexicalPatternVariables ps) lexEnv
                                  innerSlots = bindOpaqueSlots (concatMap patternLocalBinders ps) slotEnv
                               in seq innerLex (seq innerSlots (pushPats owner lexEnv slotEnv ps (GraphExpr owner innerLex innerSlots b : w)))
                          )
                          rest
                          rows
                   in build nextBid graph rowWork found
                SSharedBind p action body binding failure ->
                  let innerLex = bindOpaqueLex (lexicalPatternVariables p) lexEnv
                      innerSlots = bindOpaqueSlots (patternLocalBinders p) slotEnv
                   in seq
                        innerLex
                        ( seq
                            innerSlots
                            ( build
                                nextBid
                                graph
                                ( GraphPat owner lexEnv slotEnv p
                                    : GraphExpr owner lexEnv slotEnv action
                                    : GraphExpr owner lexEnv slotEnv binding
                                    : GraphExpr owner lexEnv slotEnv failure
                                    : GraphExpr owner innerLex innerSlots body
                                    : rest
                                )
                                found
                            )
                        )
                SDo _ _ -> build nextBid graph (GraphExpr owner lexEnv slotEnv (Desugar.desugarDo term) : rest) found
                SInfixChain first items ->
                  case foldlStrict
                    ( \(gAcc, fAcc) (SInfixItem op isCon _, _) ->
                        if isCon then (gAcc, fAcc) else recordLex owner lexEnv op gAcc fAcc
                    )
                    (graph, found)
                    items of
                    (g1, f1) -> seq g1 (seq f1 (build nextBid g1 (GraphExpr owner lexEnv slotEnv first : pushExprs owner lexEnv slotEnv (map snd items) rest) f1))
                SLeftSection a (SInfixItem op isCon _) ->
                  let nextW = GraphExpr owner lexEnv slotEnv a : rest
                   in if isCon
                        then build nextBid graph nextW found
                        else case recordLex owner lexEnv op graph found of
                          (g1, f1) -> seq g1 (seq f1 (build nextBid g1 nextW f1))
                SRightSection (SInfixItem op isCon _) a ->
                  let nextW = GraphExpr owner lexEnv slotEnv a : rest
                   in if isCon
                        then build nextBid graph nextW found
                        else case recordLex owner lexEnv op graph found of
                          (g1, f1) -> seq g1 (seq f1 (build nextBid g1 nextW f1))
                SRecordConstruct _ fields ->
                  build nextBid graph (pushExprs owner lexEnv slotEnv (map snd fields) rest) found
                SRecordUpdate base fields ->
                  build nextBid graph (GraphExpr owner lexEnv slotEnv base : pushExprs owner lexEnv slotEnv (map snd fields) rest) found
                SGuard c b f ->
                  build
                    nextBid
                    graph
                    ( GraphExpr owner lexEnv slotEnv c
                        : GraphExpr owner lexEnv slotEnv b
                        : GraphExpr owner lexEnv slotEnv f
                        : rest
                    )
                    found
                _ -> build nextBid graph rest found
      propagate graph stack visited found@(foundLex, foundSlots) =
        if Set.size foundLex == candLexCount && IS.size foundSlots == candSlotCount
          then found
          else case stack of
            [] -> found
            bid : rest -> case IM.lookup bid graph of
              Nothing -> propagate graph rest visited found
              Just (NodeEdges deps lexes slots) ->
                let foundLex1 =
                      foldlStrict
                        (\s n -> let s1 = Set.insert compareString n s in seq s1 s1)
                        foundLex
                        lexes
                    foundSlots1 =
                      foldlStrict
                        (\s i -> let s1 = IS.insert i s in seq s1 s1)
                        foundSlots
                        slots
                    (stack1, visited1) =
                      foldlStrict
                        ( \(st, vis) dep ->
                            if IS.member dep vis
                              then (st, vis)
                              else let vis1 = IS.insert dep vis in seq vis1 (dep : st, vis1)
                        )
                        (rest, visited)
                        deps
                 in seq foundLex1 (seq foundSlots1 (seq visited1 (propagate graph stack1 visited1 (foundLex1, foundSlots1))))
      (graph0, found0@(foundLex0, foundSlots0)) = build initialBid IM.empty initialWork initialFound
   in if IM.null graph0
        || (Set.size foundLex0 == candLexCount && IS.size foundSlots0 == candSlotCount)
        then found0
        else
          let initVisited = foldlStrict (\s b -> let s1 = IS.insert b s in seq s1 s1) IS.empty seedRoots
           in seq initVisited (propagate graph0 seedRoots initVisited found0)

collectUsedCand :: Set String -> IntSet -> SExpr -> (Set String, IntSet) -> (Set String, IntSet)
collectUsedCand candLex candSlots expr found@(foundLex, foundSlots) =
  if (Set.null candLex && IS.null candSlots)
    || (Set.size foundLex == Set.size candLex && IS.size foundSlots == IS.size candSlots)
    then found
    else collectUsedGraph candLex candSlots 1 [0] [GraphExpr 0 M.empty IM.empty expr] found

exprDemandsVars :: [Either String Binder] -> SExpr -> Bool
exprDemandsVars vars body =
  if null vars
    then False
    else
      let (candLex, candSlots) =
            foldlStrict
              ( \(ls, ss) v -> case v of
                  Left n ->
                    let ls1 = Set.insert compareString (Dependency.lexicalValueName n) ls
                     in seq ls1 (ls1, ss)
                  Right (Binder i _) ->
                    let ss1 = IS.insert (V.toInt i) ss
                     in seq ss1 (ls, ss1)
              )
              (Set.empty, IS.empty)
              vars
          (foundLex, foundSlots) = collectUsedCand candLex candSlots body (Set.empty, IS.empty)
       in not (Set.null foundLex) || not (IS.null foundSlots)

exprDemandsValue :: SExpr -> SExpr -> Bool
exprDemandsValue value body = case value of
  SVar v -> exprDemandsVars [Left v] body
  SLocalUse b -> exprDemandsVars [Right b] body
  _ -> False

exprDemandsMatchTargets :: [String] -> SExpr -> Bool -> SExpr -> Bool
exprDemandsMatchTargets matchNames value hasHook body =
  let baseLex =
        foldlStrict
          (\s n -> let s1 = Set.insert compareString n s in seq s1 s1)
          Set.empty
          matchNames
      (candLex, candSlots) =
        if hasHook
          then (baseLex, IS.empty)
          else case value of
            SVar v -> (Set.insert compareString (Dependency.lexicalValueName v) baseLex, IS.empty)
            SLocalUse (Binder i _) -> (baseLex, IS.singleton (V.toInt i))
            _ -> (baseLex, IS.empty)
      (foundLex, foundSlots) = collectUsedCand candLex candSlots body (Set.empty, IS.empty)
   in not (Set.null foundLex) || not (IS.null foundSlots)

collectUsedCandPat :: Set String -> IntSet -> SPattern -> (Set String, IntSet) -> (Set String, IntSet)
collectUsedCandPat candLex candSlots pat found@(foundLex, foundSlots) =
  if (Set.null candLex && IS.null candSlots)
    || (Set.size foundLex == Set.size candLex && IS.size foundSlots == IS.size candSlots)
    then found
    else collectUsedGraph candLex candSlots 1 [0] [GraphPat 0 M.empty IM.empty pat] found

patUsesLiveBinders :: SPattern -> (Set String, IntSet) -> Bool
patUsesLiveBinders pattern (usedLex, usedSlots) =
  any (\n -> Set.member compareString n usedLex) (lexicalPatternVariables pattern)
    || any (\(Binder i _) -> IS.member (V.toInt i) usedSlots) (patternLocalBinders pattern)

wrapperUpdateUsed :: Set String -> IntSet -> GuardWrapper -> (Set String, IntSet) -> (Set String, IntSet)
wrapperUpdateUsed candLex candSlots wrapper used@(usedLex, usedSlots) =
  if Set.null candLex && IS.null candSlots
    then used
    else case wrapper of
      WrapLet n rhs ->
        case isClosedSignatureExpr rhs of
          Just inner -> collectUsedCand candLex candSlots inner (Set.delete compareString n usedLex, usedSlots)
          Nothing ->
            if Set.member compareString n usedLex
              then collectUsedCand candLex candSlots rhs (Set.delete compareString n usedLex, usedSlots)
              else collectUsedGraph candLex candSlots 2 [0] [GraphExpr 1 M.empty IM.empty rhs] used
      WrapLocalLet (Binder i _) rhs ->
        let key = V.toInt i
         in case isClosedSignatureExpr rhs of
              Just inner -> collectUsedCand candLex candSlots inner (usedLex, IS.delete key usedSlots)
              Nothing ->
                if IS.member key usedSlots
                  then collectUsedCand candLex candSlots rhs (usedLex, IS.delete key usedSlots)
                  else collectUsedGraph candLex candSlots 2 [0] [GraphExpr 1 M.empty IM.empty rhs] used
      WrapLetRec ds ->
        let assign (bid, envAcc, revUnsigned, revSigned) (n, mode, rhs) =
              case mode of
                CheckRecursive (SAnnotation [] _) ->
                  let env1 = M.insert compareString n BoundOpaque envAcc
                   in seq env1 (bid, env1, revUnsigned, rhs : revSigned)
                _ ->
                  let bid1 = bid + 1
                      env1 = M.insert compareString n (BoundLet bid) envAcc
                   in seq bid1 (seq env1 (bid1, env1, (bid, n, rhs) : revUnsigned, revSigned))
            (nextBid, innerLex, revUnsigned, revSigned) = foldlStrict assign (1, M.empty, [], []) ds
            signedWork = foldlStrict (\w rhs -> GraphExpr 0 innerLex IM.empty rhs : w) [] revSigned
            (seedWork, seedRoots) =
              foldlStrict
                ( \(wAcc, rAcc) (bid, n, rhs) ->
                    let rAcc1 = if Set.member compareString n usedLex then bid : rAcc else rAcc
                     in (GraphExpr bid innerLex IM.empty rhs : wAcc, rAcc1)
                )
                (signedWork, [0])
                revUnsigned
            names = map (\(n, _, _) -> n) ds
            base = (deleteLexNames names usedLex, usedSlots)
         in if null seedWork
              then base
              else seq innerLex (collectUsedGraph candLex candSlots nextBid seedRoots seedWork base)
      WrapLocalRec ds ->
        let assign (bid, envAcc, revUnsigned, revSigned) (Binder i _, mode, rhs) =
              case mode of
                CheckRecursive (SAnnotation [] _) ->
                  let env1 = IM.insert (V.toInt i) BoundOpaque envAcc
                   in seq env1 (bid, env1, revUnsigned, rhs : revSigned)
                _ ->
                  let bid1 = bid + 1
                      env1 = IM.insert (V.toInt i) (BoundLet bid) envAcc
                   in seq bid1 (seq env1 (bid1, env1, (bid, V.toInt i, rhs) : revUnsigned, revSigned))
            (nextBid, innerSlots, revUnsigned, revSigned) = foldlStrict assign (1, IM.empty, [], []) ds
            signedWork = foldlStrict (\w rhs -> GraphExpr 0 M.empty innerSlots rhs : w) [] revSigned
            (seedWork, seedRoots) =
              foldlStrict
                ( \(wAcc, rAcc) (bid, key, rhs) ->
                    let rAcc1 = if IS.member key usedSlots then bid : rAcc else rAcc
                     in (GraphExpr bid M.empty innerSlots rhs : wAcc, rAcc1)
                )
                (signedWork, [0])
                revUnsigned
            binders = map (\(b, _, _) -> b) ds
            base = (usedLex, deleteLocalSlots binders usedSlots)
         in if null seedWork
              then base
              else seq innerSlots (collectUsedGraph candLex candSlots nextBid seedRoots seedWork base)
      WrapBindDictionaries ns -> (deleteLexNames ns usedLex, usedSlots)
      WrapGivenScope ns ->
        foldlStrict
          ( \(fl, fs) n ->
              let key = Dependency.lexicalValueName n
               in if Set.member compareString key candLex
                    then let fl1 = Set.insert compareString key fl in seq fl1 (fl1, fs)
                    else (fl, fs)
          )
          used
          ns
      WrapLamApp w arg ->
        collectUsedCand candLex candSlots arg (Set.delete compareString w usedLex, usedSlots)
      WrapLocalLamApp (Binder i _) arg ->
        collectUsedCand candLex candSlots arg (usedLex, IS.delete (V.toInt i) usedSlots)
      _ -> used

attachUnusedGuardWitness :: String -> SPattern -> (Set String, IntSet) -> SExpr -> Fresh SExpr
attachUnusedGuardWitness tmp pat used hit =
  if isVarLikePattern pat && not (patUsesLiveBinders pat used)
    then do
      witness <- freshName "guardWitness"
      freshPure (SApp (SLam witness Nothing hit) (preferredGuardWitness tmp pat))
    else freshPure hit

lowerGuardWrapperWithNewtypes :: Set String -> DataEnv -> GuardWrapper -> Fresh GuardWrapper
lowerGuardWrapperWithNewtypes newtypes env wrapper =
  let go = lowerWithNewtypes newtypes env
   in case wrapper of
        WrapLet n rhs -> fmap (WrapLet n) (go rhs)
        WrapLocalLet b rhs -> fmap (WrapLocalLet b) (go rhs)
        WrapLetRec ds -> fmap WrapLetRec (mapM (\(n, mode, a) -> fmap (n,mode,) (go a)) ds)
        WrapLocalRec ds -> fmap WrapLocalRec (mapM (\(b, mode, a) -> fmap (b,mode,) (go a)) ds)
        WrapLamApp w arg -> fmap (WrapLamApp w) (go arg)
        WrapLocalLamApp w arg -> fmap (WrapLocalLamApp w) (go arg)
        _ -> freshPure wrapper

lowerGuardWrappersWithNewtypes :: Set String -> DataEnv -> [GuardWrapper] -> Fresh [GuardWrapper]
lowerGuardWrappersWithNewtypes newtypes env wrappers =
  let go acc remaining = case remaining of
        [] -> freshPure (reverse acc)
        w : rest -> do
          w' <- lowerGuardWrapperWithNewtypes newtypes env w
          seq w' (go (w' : acc) rest)
   in go [] wrappers

data LoweredGuardStep
  = LoweredBool SExpr
  | LoweredMatch SExpr SPattern
  | LoweredWrapper GuardWrapper

lowerGuardRhsWithNewtypes :: Set String -> DataEnv -> SExpr -> Fresh SExpr
lowerGuardRhsWithNewtypes newtypes env expression =
  let go = lowerWithNewtypes newtypes env
      -- Fold adjacent Boolean tests up to the next match or wrapper.
      -- Only a known True can be dropped; False must still typecheck its tail.
      combineBools revBools = case revBools of
        [] -> SBoolLit True
        lastBool : earlier ->
          foldlStrict
            ( \rest cond ->
                if isAlwaysTrueGuard cond
                  then rest
                  else if isAlwaysTrueGuard rest then cond else choose cond rest (SBoolLit False)
            )
            lastBool
            earlier
      flushBools revBools revSteps = case revBools of
        [] -> revSteps
        _ -> LoweredBool (combineBools revBools) : revSteps
      lowerBranchSteps revBools revSteps term =
        let (wrappers, inner) = peelGuardWrappers term
         in case wrappers of
              _ : _ -> do
                let steps1 = flushBools revBools revSteps
                loweredWs <- lowerGuardWrappersWithNewtypes newtypes env wrappers
                let steps2 = foldlStrict (\acc w -> LoweredWrapper w : acc) steps1 (reverse loweredWs)
                seq steps2 (lowerBranchSteps [] steps2 inner)
              [] -> case inner of
                SGuard cond body SGuardFail -> do
                  c <- go cond
                  seq c (lowerBranchSteps (c : revBools) revSteps body)
                SGuard _ _ _ -> do
                  nested <- lowerGuardRhsWithNewtypes newtypes env inner
                  freshPure (flushBools revBools revSteps, nested)
                SGuardFail ->
                  freshPure (flushBools revBools revSteps, SGuardFail)
                _ -> case guardMatchParts inner of
                  Just (source, pat, success) -> do
                    freshLift (validateGuardPattern env pat)
                    value <- go source
                    let steps1 = LoweredMatch value pat : flushBools revBools revSteps
                    seq steps1 (lowerBranchSteps [] steps1 success)
                  Nothing -> do
                    leaf <- go inner
                    freshPure (flushBools revBools revSteps, leaf)
      rebuildBranchSteps leaf revSteps =
        let goStep acc remaining = case remaining of
              [] -> acc
              step : rest ->
                let next = case step of
                      LoweredWrapper w -> applyGuardWrapper w acc
                      LoweredMatch source pat -> SGuard (SBoolLit True) (guardMatch source pat acc) SGuardFail
                      LoweredBool cond -> SGuard cond acc SGuardFail
                 in seq next (goStep next rest)
         in goStep leaf revSteps
      lowerBranch cond body = do
        c <- go cond
        (revSteps, leaf) <- lowerBranchSteps [c] [] body
        -- Reconstruct preserving outer SGuard (head cond) (tail) for the enclosing fallback.
        case reverse revSteps of
          LoweredBool firstCond : restSteps ->
            let tailExpr = rebuildBranchSteps leaf (reverse restSteps)
             in seq tailExpr (freshPure (firstCond, tailExpr))
          _ ->
            let tailExpr = rebuildBranchSteps leaf revSteps
             in seq tailExpr (freshPure (SBoolLit True, tailExpr))
      lowerBranches revAcc term = case term of
        SGuard cond body fallback -> do
          pair <- lowerBranch cond body
          seq pair (lowerBranches (pair : revAcc) fallback)
        SGuardFail -> freshPure (revAcc, SGuardFail)
        _ -> case guardMatchParts term of
          Just _ -> do
            pair <- lowerBranch (SBoolLit True) term
            seq pair (freshPure (pair : revAcc, SGuardFail))
          Nothing -> do
            leaf <- go term
            freshPure (revAcc, leaf)
      (outerWrappers, core) = peelGuardWrappers expression
   in do
        loweredOuter <- lowerGuardWrappersWithNewtypes newtypes env outerWrappers
        (revBranches, tailExpr) <- lowerBranches [] core
        let rebuilt =
              foldlStrict
                (\rest (c, b) -> SGuard c b rest)
                tailExpr
                revBranches
        freshPure (foldlStrict (\body w -> applyGuardWrapper w body) rebuilt loweredOuter)

data GuardStep
  = GuardStepBool SExpr
  | GuardStepMatch SExpr SPattern Bool
  | GuardStepWrapper GuardWrapper
  | GuardStepNested SExpr

data CollectedBranch
  = CollectedBranch [GuardStep] Bool SExpr (Set String) IntSet

collectBranchSteps :: DataEnv -> SExpr -> SExpr -> Either String CollectedBranch
collectBranchSteps env firstCond firstBody =
  let go revSteps canFail cands expr =
        let (wrappers, inner) = peelGuardWrappers expr
            revWrappers = reverse wrappers
            revSteps1 = foldlStrict (\acc w -> GuardStepWrapper w : acc) revSteps revWrappers
            cands1 = foldlStrict (\acc w -> addWrapperCandidates w acc) cands revWrappers
         in seq
              cands1
              ( case inner of
                  SGuard cond body SGuardFail ->
                    if isAlwaysTrueGuard cond
                      then go revSteps1 canFail cands1 body
                      else go (GuardStepBool cond : revSteps1) True cands1 body
                  SGuard _ _ _ -> do
                    nestedFail <- guardCanFailWith env inner
                    case cands1 of
                      (candLex, candSlots) ->
                        Right (CollectedBranch (GuardStepNested inner : revSteps1) (canFail || nestedFail) inner candLex candSlots)
                  SGuardFail -> case cands1 of
                    (candLex, candSlots) -> Right (CollectedBranch revSteps1 True SGuardFail candLex candSlots)
                  _ -> case guardMatchParts inner of
                    Just (source, pat, success) -> do
                      irref <- Desugar.patternCannotFail env pat
                      let nextFail = canFail || not irref
                          nextCands =
                            if irref
                              then addPatternCandidates pat cands1
                              else cands1
                      seq nextFail (seq nextCands (go (GuardStepMatch source pat irref : revSteps1) nextFail nextCands success))
                    Nothing -> case cands1 of
                      (candLex, candSlots) -> Right (CollectedBranch revSteps1 canFail inner candLex candSlots)
              )
      emptyCands = (Set.empty, IS.empty)
   in if isAlwaysTrueGuard firstCond
        then go [] False emptyCands firstBody
        else go [GuardStepBool firstCond] True emptyCands firstBody

resolveGuardRhs :: Maybe SType -> Set String -> DataEnv -> Maybe SExpr -> SExpr -> Fresh SExpr
resolveGuardRhs mode newtypes env fallbackExpr expression =
  let (outerWrappers, core) = peelGuardWrappers expression
      assembleSteps candLex candSlots missRef acc used steps = case steps of
        [] -> freshPure acc
        step : rest -> do
          (next, nextUsed) <- case step of
            GuardStepWrapper wrapper ->
              let u1 = wrapperUpdateUsed candLex candSlots wrapper used
               in seq u1 (freshPure (applyGuardWrapper wrapper acc, u1))
            GuardStepNested nestedExpr -> do
              resolved <- resolveGuardRhs mode newtypes env missRef nestedExpr
              freshPure (resolved, used)
            GuardStepBool cond ->
              let u1 = collectUsedCand candLex candSlots cond used
               in seq
                    u1
                    ( if isAlwaysTrueGuard cond
                        then freshPure (acc, u1)
                        else case missRef of
                          Just miss -> freshPure (choose cond acc miss, u1)
                          Nothing -> freshFail "non-exhaustive patterns"
                    )
            GuardStepMatch source pat irref -> do
              tmp <- freshName "guardValue"
              let (usedLex, usedSlots) = used
                  afterBind =
                    ( deleteLexNames (lexicalPatternVariables pat) usedLex,
                      deleteLocalSlots (patternLocalBinders pat) usedSlots
                    )
                  u1 = collectUsedCand candLex candSlots source (collectUsedCandPat candLex candSlots pat afterBind)
                  patInfo = classifyPattern newtypes pat
                  bindScrut matched =
                    if patNeedsShare patInfo
                      then bindMonoScrutinee tmp source matched
                      else SLet tmp source matched
              if irref
                then do
                  hit <- attachUnusedGuardWitness tmp pat used acc
                  (matched, _) <-
                    matrixWithNewtypesMode
                      (MatrixGuardResolved usedLex usedSlots False)
                      mode
                      newtypes
                      env
                      [SVar tmp]
                      [MatchRow [pat] hit 0]
                  seq u1 (freshPure (bindScrut matched, u1))
                else case missRef of
                  Nothing -> freshFail "non-exhaustive patterns"
                  Just miss -> do
                    (matched, _) <-
                      matrixWithNewtypesMode
                        (MatrixGuardResolved usedLex usedSlots False)
                        mode
                        newtypes
                        env
                        [SVar tmp]
                        [MatchRow [pat] acc 0, MatchRow [wild] miss (-1)]
                    seq u1 (freshPure (bindScrut matched, u1))
          seq next (seq nextUsed (assembleSteps candLex candSlots missRef next nextUsed rest))
      runBranchSteps missRef (CollectedBranch revSteps _ leaf candLex candSlots) =
        let initAcc = case (leaf, missRef) of
              (SGuardFail, Just miss) -> miss
              _ -> leaf
            initUsed = collectUsedCand candLex candSlots initAcc (Set.empty, IS.empty)
         in seq initUsed (assembleSteps candLex candSlots missRef initAcc initUsed revSteps)
      collectBranches revBranches term = case term of
        SGuard cond body next -> do
          collected@(CollectedBranch _ canFail _ _ _) <- freshLift (collectBranchSteps env cond body)
          if not canFail
            then case next of
              SGuardFail -> freshPure (collected : revBranches, Nothing)
              _ -> freshFail "unreachable guard branch"
            else collectBranches (collected : revBranches) next
        SGuardFail ->
          case fallbackExpr of
            Just failRef -> freshPure (revBranches, Just failRef)
            Nothing -> freshFail "non-exhaustive patterns"
        _ -> case guardMatchParts term of
          Just _ -> collectBranches revBranches (SGuard (SBoolLit True) term SGuardFail)
          Nothing -> freshPure (revBranches, Just term)
      sameFallbackVar expr = case (fallbackExpr, expr) of
        (Just (SVar fName), SVar rName) -> eqString fName rName
        _ -> False
      assembleBranches restExpr branches = case branches of
        [] -> freshPure restExpr
        branch@(CollectedBranch revSteps canFail leaf _ _) : more -> do
          nextExpr <-
            if not canFail
              then runBranchSteps Nothing branch
              else case revSteps of
                [GuardStepBool cond] ->
                  case leaf of
                    SGuardFail -> freshPure (choose cond restExpr restExpr)
                    _ -> freshPure (choose cond leaf restExpr)
                _ ->
                  if sameFallbackVar restExpr
                    then runBranchSteps (Just restExpr) branch
                    else do
                      name <- freshName "guardNext"
                      let miss = SVar name
                      branchExpr <- runBranchSteps (Just miss) branch
                      freshPure (SApp (SLam name Nothing branchExpr) restExpr)
          seq nextExpr (assembleBranches nextExpr more)
   in do
        (revBranches, terminal) <- collectBranches [] core
        assembled <- case revBranches of
          [] -> case terminal of
            Just expr -> freshPure expr
            Nothing -> freshFail "non-exhaustive patterns"
          lastBranch@(CollectedBranch _ lastCanFail _ _ _) : earlier ->
            if not lastCanFail
              then do
                base <- runBranchSteps Nothing lastBranch
                seq base (assembleBranches base earlier)
              else case terminal of
                Nothing -> freshFail "non-exhaustive patterns"
                Just termExpr -> assembleBranches termExpr revBranches
        freshPure (foldlStrict (\body wrapper -> applyGuardWrapper wrapper body) assembled outerWrappers)

mapGuardLeaves :: (SExpr -> SExpr) -> SExpr -> SExpr
mapGuardLeaves f expression =
  let (wrappers, core) = peelGuardWrappers expression
      mappedCore = case core of
        SGuard cond body fallback ->
          let hit = if hasGuardedRhs body then mapGuardLeaves f body else f body
           in SGuard cond hit (mapGuardLeaves f fallback)
        SGuardFail -> SGuardFail
        _ -> case guardMatchParts core of
          Just (source, pat, success) ->
            let hit = if hasGuardedRhs success then mapGuardLeaves f success else f success
             in guardMatch source pat hit
          Nothing -> f core
   in foldlStrict (\body wrapper -> applyGuardWrapper wrapper body) mappedCore wrappers

matrixReadyWithNewtypes :: Maybe SType -> Set String -> DataEnv -> [SExpr] -> [MatchRow] -> Fresh (SExpr, [Int])
matrixReadyWithNewtypes = matrixReadyWithNewtypesMode MatrixOrdinary

matrixReadyWithNewtypesMode :: MatrixHint -> Maybe SType -> Set String -> DataEnv -> [SExpr] -> [MatchRow] -> Fresh (SExpr, [Int])
matrixReadyWithNewtypesMode hint mode newtypes env values rows =
  case rows of
    [] -> freshFail "non-exhaustive patterns"
    MatchRow firstPatterns firstBody firstIndex : restRows ->
      if any (\row -> (length (rowPatterns row) /= length values)) rows
        then freshFail "function equations have different arities"
        else
          if all isVariable firstPatterns
            then
              let bindVars body =
                    foldlStrict
                      (\b (value, pattern) -> bindPattern value pattern b)
                      body
                      (reverse (zip values firstPatterns))
               in if hintResolvedLeaves hint
                    then freshPure (bindVars firstBody, [firstIndex])
                    else do
                      canFail <- freshLift (guardCanFailWith env firstBody)
                      if canFail
                        then case restRows of
                          [] -> freshFail "non-exhaustive patterns"
                          _ -> do
                            boundFallback <- matrixWithNewtypesMode MatrixOrdinary mode newtypes env values restRows
                            case boundFallback of
                              (fallbackExpr, usedRest) -> do
                                failName <- freshName "guardFallback"
                                guardedBody <- resolveGuardRhs mode newtypes env (Just (SVar failName)) firstBody
                                freshPure (SApp (SLam failName Nothing (bindVars guardedBody)) fallbackExpr, firstIndex : usedRest)
                        else do
                          resolvedBody <-
                            if hasGuardedRhs firstBody
                              then resolveGuardRhs mode newtypes env Nothing firstBody
                              else freshPure firstBody
                          freshPure (bindVars resolvedBody, [firstIndex])
            else
              let column = length (takeWhile isVariable firstPatterns)
               in let value = index values column
                   in let patterns =
                            filter
                              (\p -> not (isVariable p))
                              (map (\row -> index (rowPatterns row) column) rows)
                       in let defaults =
                                concatMap
                                  ( \(MatchRow ps b i) ->
                                      let p = index ps column
                                       in if isVariable p
                                            then [MatchRow (replace column [] ps) (bindPattern value p b) i]
                                            else []
                                  )
                                  rows
                           in case head patterns of
                                SLocalConstructorPattern _ _ ->
                                  constructorsMatrixWithNewtypesMode hint mode newtypes env column value values rows patterns defaults
                                SConstructorPattern _ _ ->
                                  constructorsMatrixWithNewtypesMode hint mode newtypes env column value values rows patterns defaults
                                SNestedPattern _ _ ->
                                  constructorsMatrixWithNewtypesMode hint mode newtypes env column value values rows patterns defaults
                                SBoolPattern _ ->
                                  if not (all isBool patterns)
                                    then freshFail "mixed literal pattern types"
                                    else do
                                      boundValueShared3 <-
                                        literalBranchWithNewtypesMode (clearOuterCovered hint) mode newtypes env column values rows (SBoolPattern True)
                                      case boundValueShared3 of
                                        (yes, usedYes) ->
                                          do
                                            boundValueShared2 <-
                                              literalBranchWithNewtypesMode (clearOuterCovered hint) mode newtypes env column values rows (SBoolPattern False)
                                            case boundValueShared2 of
                                              (no, usedNo) ->
                                                do
                                                  freshPure
                                                    (choose value yes no, append usedYes usedNo)
                                SIntPattern _ ->
                                  literalMatrixWithNewtypesMode
                                    (clearOuterCovered hint)
                                    mode
                                    newtypes
                                    env
                                    column
                                    values
                                    rows
                                    defaults
                                    patterns
                                    isInt
                                    (SPrimitive PEqInt)
                                    ( \p ->
                                        case p of
                                          SIntPattern n -> SIntLit n
                                          _ -> value
                                    )
                                SIndexedStringPattern _ _ _ -> overloadedStringMatrixWithNewtypesMode (clearOuterCovered hint) mode newtypes env column values rows
                                SOverloadedStringPattern _ _ _ ->
                                  overloadedStringMatrixWithNewtypesMode (clearOuterCovered hint) mode newtypes env column values rows
                                SStringPattern _ ->
                                  literalMatrixWithNewtypesMode
                                    (clearOuterCovered hint)
                                    mode
                                    newtypes
                                    env
                                    column
                                    values
                                    rows
                                    defaults
                                    patterns
                                    isString
                                    (SPrimitive PEqString)
                                    ( \p ->
                                        case p of
                                          SStringPattern s -> SStringLit s
                                          _ -> value
                                    )
                                _ -> freshFail "invalid pattern matrix"

completeConstructorFamily :: DataEnv -> [String] -> Bool
completeConstructorFamily env names = case names of
  [] -> False
  first : _ -> case D.lookupConstructor env first of
    Left _ -> False
    Right (declaration, _) ->
      all (\c -> elem eqString (D.constructorName c) names) (D.datatypeConstructors declaration)
        && all
          ( \name -> case D.lookupConstructor env name of
              Left _ -> False
              Right (owner, _) -> eqString (D.datatypeName owner) (D.datatypeName declaration)
          )
          names

constructorsMatrixWithNewtypes ::
  Maybe SType ->
  Set String ->
  DataEnv ->
  Int ->
  SExpr ->
  [SExpr] ->
  [MatchRow] ->
  [SPattern] ->
  [MatchRow] ->
  Fresh (SExpr, [Int])
constructorsMatrixWithNewtypes = constructorsMatrixWithNewtypesMode MatrixOrdinary

constructorsMatrixWithNewtypesMode ::
  MatrixHint ->
  Maybe SType ->
  Set String ->
  DataEnv ->
  Int ->
  SExpr ->
  [SExpr] ->
  [MatchRow] ->
  [SPattern] ->
  [MatchRow] ->
  Fresh (SExpr, [Int])
constructorsMatrixWithNewtypesMode hint mode newtypes env column value values rows patterns defaults =
  if not
    ( all
        ( \p ->
            case constructor p of
              Nothing -> False
              Just _ -> True
        )
        patterns
    )
    then freshFail "mixed constructor and literal patterns"
    else do
      let names =
            nubBy
              eqString
              ( map
                  ( \p ->
                      case constructor p of
                        Just (c, _) -> c
                        Nothing -> ""
                  )
                  patterns
              )
      case names of
        [ctor] ->
          if Set.member compareString ctor newtypes
            then peelCommonNewtypePrefix hint mode newtypes env column value values rows
            else constructorsMatrixOrdinaryMode (clearOuterCovered hint) mode newtypes env column value values rows patterns defaults names
        _ -> constructorsMatrixOrdinaryMode (clearOuterCovered hint) mode newtypes env column value values rows patterns defaults names

data LayerRowKind
  = LayerVar ![Either String Binder] SPattern
  | LayerCtor ![Either String Binder] !String [SPattern]

peelCommonNewtypePrefix ::
  MatrixHint ->
  Maybe SType ->
  Set String ->
  DataEnv ->
  Int ->
  SExpr ->
  [SExpr] ->
  [MatchRow] ->
  Fresh (SExpr, [Int])
peelCommonNewtypePrefix hint mode newtypes env column value values rows =
  let classifyRows revAcc seenCtor badArity remaining = case remaining of
        [] -> case seenCtor of
          Nothing -> Right Nothing
          Just ctor ->
            if badArity
              then Left ("constructor pattern arity mismatch: " ++ ctor)
              else Right (Just (ctor, reverse revAcc))
        row@(MatchRow ps _ _) : rest ->
          let (outerAs, core) = peelOuterAs (index ps column)
           in if isVariable core
                then classifyRows ((row, LayerVar outerAs core) : revAcc) seenCtor badArity rest
                else case constructor core of
                  Just (c, fields) ->
                    if not (Set.member compareString c newtypes)
                      then Right Nothing
                      else case seenCtor of
                        Nothing ->
                          let bad = not (eqInt 1 (length fields))
                           in classifyRows ((row, LayerCtor outerAs c fields) : revAcc) (Just c) (badArity || bad) rest
                        Just firstCtor ->
                          if eqString firstCtor c
                            then
                              let bad = not (eqInt 1 (length fields))
                               in classifyRows ((row, LayerCtor outerAs c fields) : revAcc) seenCtor (badArity || bad) rest
                            else Right Nothing
                  Nothing -> Right Nothing
      specializeLayer curVal pairs =
        let go revOut items = case items of
              [] -> reverse revOut
              (MatchRow ps b i, kind) : rest ->
                let nextRow = case kind of
                      LayerVar outerAs core ->
                        MatchRow (replace column [wild] ps) (bindPattern curVal core (bindOuterAs curVal outerAs b)) i
                      LayerCtor outerAs _ fields ->
                        let sub = case fields of
                              [s] -> s
                              _ -> wild
                         in MatchRow (replace column [sub] ps) (bindOuterAs curVal outerAs b) i
                 in seq nextRow (go (nextRow : revOut) rest)
         in go [] pairs
      peelLayers curVal curRows revUnwraps revNames = do
        classified <- freshLift (classifyRows [] Nothing False curRows)
        case classified of
          Just (ctor, pairs) -> do
            unwrapped <- freshName "newtypeValue"
            payload <- freshName "newtypeField"
            let unwrapExpr = SCase curVal [SAlternative (SConstructorPattern ctor [Just payload]) (SVar payload)]
                nextRows = specializeLayer curVal pairs
            peelLayers (SVar unwrapped) nextRows ((unwrapped, unwrapExpr) : revUnwraps) (unwrapped : revNames)
          Nothing -> case revNames of
            [] -> freshFail "empty common newtype prefix"
            innermost : _ -> do
              let (subHint, singleGuardDemanded) = case (hint, curRows) of
                    (MatrixGuardResolved usedLex usedSlots outerCovered, [MatchRow [subPat] _ _]) ->
                      let outerOk = outerCovered && not (patternHasStringHook subPat)
                       in ( MatrixGuardResolved usedLex usedSlots outerOk,
                            Just (outerOk || irrefPatternDemandsScrut usedLex usedSlots subPat)
                          )
                    (MatrixGuardResolved usedLex usedSlots _, _) ->
                      (MatrixGuardResolved usedLex usedSlots False, Just True)
                    (MatrixOrdinary, _) -> (MatrixOrdinary, Nothing)
              matched <- matrixWithNewtypesMode subHint mode newtypes env (replace column [SVar innermost] values) curRows
              case matched of
                (body, used) ->
                  let demanded = case singleGuardDemanded of
                        Just known -> known
                        Nothing ->
                          let hasHook = any (\(MatchRow ps _ _) -> any patternHasStringHook ps) curRows
                           in exprDemandsMatchTargets revNames value hasHook body
                   in if demanded
                        then freshPure (foldlStrict (\acc (u, e) -> SLet u e acc) body revUnwraps, used)
                        else do
                          witness <- freshName "newtypeWitness"
                          let witnessed = case injectAnnotatedNewtypeWitness innermost witness body of
                                Just scoped -> scoped
                                Nothing -> SApp (SLam witness Nothing body) (SVar innermost)
                          freshPure (foldlStrict (\acc (u, e) -> SLet u e acc) witnessed revUnwraps, used)
   in peelLayers value rows [] []

data WitnessFrame
  = WfAppL SExpr
  | WfAppR SExpr
  | WfLam String (Maybe SAnnotation)
  | WfLocalLam Binder (Maybe SAnnotation)
  | WfLet String SExpr
  | WfLocalLet Binder SExpr
  | WfLetRec [(String, RecursiveMode, SExpr)]
  | WfLocalRec [(Binder, RecursiveMode, SExpr)]
  | WfCaseScrut [SAlternative]
  | WfCaseAlt SExpr [SAlternative] SPattern [SAlternative]
  | WfSig SAnnotation
  | WfAnn SAnnotation
  | WfCallSite String SourceSpan
  | WfDeclScope [V.Index Declaration]
  | WfGivenScope [String]
  | WfBindDicts [String]
  | WfSourceDef
  | WfChecked SType
  | WfFixityScope [FixityDecl]

-- Place the single lazy newtype witness inside the scope of an annotated
-- terminal binder (let k = (innermost :: T) in (\witness -> ...) k) when one
-- exists in the lowered body, so unused annotated leaves resolve against T
-- instead of creating an unconstrained witness on innermost. Tail-recursive
-- zipper keeps O(1) call stack and visits each node at most once.
injectAnnotatedNewtypeWitness :: String -> String -> SExpr -> Maybe SExpr
injectAnnotatedNewtypeWitness innermost witness root =
  let isAnnOfInnermost rhs = case rhs of
        SAnn (SVar u) _ -> eqString u innermost
        _ -> False
      applyFrame expr frame = case frame of
        WfAppL r -> SApp expr r
        WfAppR l -> SApp l expr
        WfLam n ann -> SLam n ann expr
        WfLocalLam b ann -> SLocalLambda b ann expr
        WfLet n rhs -> SLet n rhs expr
        WfLocalLet b rhs -> SLocalLet b rhs expr
        WfLetRec ds -> SLetRec ds expr
        WfLocalRec ds -> SLocalRec ds expr
        WfCaseScrut alts -> SCase expr alts
        WfCaseAlt scrut revDone pat restAlts ->
          SCase scrut (append (reverse revDone) (SAlternative pat expr : restAlts))
        WfSig ann -> SSignature expr ann
        WfAnn ann -> SAnn expr ann
        WfCallSite n loc -> SCallSite n loc expr
        WfDeclScope ids -> SDeclScope ids expr
        WfGivenScope ns -> SGivenScope ns expr
        WfBindDicts ns -> SBindDictionaries ns expr
        WfSourceDef -> SSourceDefinition expr
        WfChecked ty -> SChecked ty expr
        WfFixityScope fx -> SFixityScope fx expr
      rebuild frames expr = foldlStrict applyFrame expr frames
      backtrack frames expr = case frames of
        [] -> Nothing
        WfAppL r : rest -> descend (WfAppR expr : rest) r
        WfCaseScrut alts : rest -> case alts of
          [] -> backtrack rest (SCase expr [])
          SAlternative p b : more -> descend (WfCaseAlt expr [] p more : rest) b
        WfCaseAlt scrut revDone p more : rest -> case more of
          [] -> backtrack rest (SCase scrut (reverse (SAlternative p expr : revDone)))
          SAlternative p2 b2 : more2 ->
            descend (WfCaseAlt scrut (SAlternative p expr : revDone) p2 more2 : rest) b2
        frame : rest -> backtrack rest (applyFrame expr frame)
      descend frames expr = case expr of
        SLet n rhs inner ->
          if isAnnOfInnermost rhs
            then Just (rebuild frames (SLet n rhs (SApp (SLam witness Nothing inner) (SVar n))))
            else descend (WfLet n rhs : frames) inner
        SLocalLet b rhs inner ->
          if isAnnOfInnermost rhs
            then Just (rebuild frames (SLocalLet b rhs (SApp (SLam witness Nothing inner) (SLocalUse b))))
            else descend (WfLocalLet b rhs : frames) inner
        SApp l r -> descend (WfAppL r : frames) l
        SLam n ann b -> descend (WfLam n ann : frames) b
        SLocalLambda b ann body -> descend (WfLocalLam b ann : frames) body
        SLetRec ds b -> descend (WfLetRec ds : frames) b
        SLocalRec ds b -> descend (WfLocalRec ds : frames) b
        SCase s alts -> descend (WfCaseScrut alts : frames) s
        SSignature inner ann -> descend (WfSig ann : frames) inner
        SAnn inner ann -> descend (WfAnn ann : frames) inner
        SCallSite n loc inner -> descend (WfCallSite n loc : frames) inner
        SDeclScope ids inner -> descend (WfDeclScope ids : frames) inner
        SGivenScope ns inner -> descend (WfGivenScope ns : frames) inner
        SBindDictionaries ns inner -> descend (WfBindDicts ns : frames) inner
        SSourceDefinition inner -> descend (WfSourceDef : frames) inner
        SChecked ty inner -> descend (WfChecked ty : frames) inner
        SFixityScope fx inner -> descend (WfFixityScope fx : frames) inner
        _ -> backtrack frames expr
   in descend [] root

constructorsMatrixOrdinaryMode ::
  MatrixHint ->
  Maybe SType ->
  Set String ->
  DataEnv ->
  Int ->
  SExpr ->
  [SExpr] ->
  [MatchRow] ->
  [SPattern] ->
  [MatchRow] ->
  [String] ->
  Fresh (SExpr, [Int])
constructorsMatrixOrdinaryMode hint mode newtypes env column value values rows patterns defaults names =
  do
    branches <- mapM (constructorBranchWithNewtypesMode hint mode newtypes env column value values rows patterns) names
    fallback <-
      if (null defaults || completeConstructorFamily env names)
        then freshPure []
        else do
          boundValueShared4 <- matrixWithNewtypesMode hint mode newtypes env (replace column [] values) defaults
          case boundValueShared4 of
            (body, used) ->
              do
                freshPure
                  [(SAlternative (SDefaultPattern Nothing) body, used)]
    let alternatives = append branches fallback
    freshPure (SCase value (map fst alternatives), concatMap snd alternatives)

constructorBranchWithNewtypesMode ::
  MatrixHint ->
  Maybe SType ->
  Set String ->
  DataEnv ->
  Int ->
  SExpr ->
  [SExpr] ->
  [MatchRow] ->
  [SPattern] ->
  String ->
  Fresh (SAlternative, [Int])
constructorBranchWithNewtypesMode hint mode newtypes env column value values rows patterns name =
  let arities =
        concatMap
          ( \p ->
              case constructor p of
                Just (n, ps) -> if eqString name n then [length ps] else []
                Nothing -> []
          )
          patterns
   in case arities of
        [] -> freshFail "invalid constructor specialization"
        arity : rest ->
          if not (all (eqInt arity) rest)
            then freshFail ("constructor pattern arity mismatch: " ++ name)
            else do
              names <- freshNames arity "matchValue"
              let specialized = concatMap (specializeRow column value name arity) rows
              boundValueShared5 <- matrixWithNewtypesMode hint mode newtypes env (replace column (map SVar names) values) specialized
              case boundValueShared5 of
                (body, used) ->
                  do
                    freshPure
                      (SAlternative (SConstructorPattern name (map Just names)) body, used)

specializeRow :: Int -> SExpr -> String -> Int -> MatchRow -> [MatchRow]
specializeRow column value name arity (MatchRow ps b i) =
  let pattern = index ps column
   in case constructor pattern of
        Just (n, fields) ->
          if eqString name n then [MatchRow (replace column fields ps) b i] else []
        Nothing ->
          if isVariable pattern
            then [MatchRow (replace column (replicate arity wild) ps) (bindPattern value pattern b) i]
            else []

isBool :: SPattern -> Bool
isBool p =
  case p of
    SBoolPattern _ -> True
    _ -> False

isInt :: SPattern -> Bool
isInt p =
  case p of
    SIntPattern _ -> True
    _ -> False

isString :: SPattern -> Bool
isString p =
  case p of
    SStringPattern _ -> True
    _ -> False

-- Unlike primitive literals, two distinct overloaded string spellings can
-- compare equal. Preserve row order and retry ALL later rows when another
-- column fails; lexical partitioning here silently changes user Eq behavior.
-- Scalar fast path avoids a surface node per ordinary source character.
sourceStringExpression :: SourceString -> SExpr
sourceStringExpression literal = case literal of
  ScalarString text -> SApp (SPrimitive PTextToChars) (SStringLit text)
  CharString codes ->
    foldr
      ( \code rest ->
          SApp
            ( SApp
                (SConstructor ":")
                (SApp (SPrimitive PCharFromCode) (SIntLit code))
            )
            rest
      )
      (SConstructor "[]")
      codes

eqSourceString :: SourceString -> SourceString -> Bool
eqSourceString a b = case a of
  ScalarString x -> case b of ScalarString y -> eqString x y; _ -> False
  CharString x -> case b of CharString y -> eqList eqInt x y; _ -> False

overloadedStringMatrixWithNewtypes :: Maybe SType -> Set String -> DataEnv -> Int -> [SExpr] -> [MatchRow] -> Fresh (SExpr, [Int])
overloadedStringMatrixWithNewtypes = overloadedStringMatrixWithNewtypesMode MatrixOrdinary

overloadedStringMatrixWithNewtypesMode :: MatrixHint -> Maybe SType -> Set String -> DataEnv -> Int -> [SExpr] -> [MatchRow] -> Fresh (SExpr, [Int])
overloadedStringMatrixWithNewtypesMode hint mode newtypes env column values rows =
  case rows of
    [] -> freshFail "non-exhaustive patterns"
    MatchRow patterns body rowIndex : rest ->
      let resolvedLeaves = hintResolvedLeaves hint
          compareLiteral text equality conversion = do
            fallbackResult <- matrixWithNewtypesMode hint mode newtypes env values rest
            case fallbackResult of
              (fallback, usedRest) -> do
                let check yes no =
                      matrixWithNewtypesMode
                        hint
                        mode
                        newtypes
                        env
                        values
                        [MatchRow (replace column [wild] patterns) yes rowIndex, MatchRow (replicate (length values) wild) no (-1)]
                    condition =
                      SApp
                        (SApp (referenceExpr equality) (index values column))
                        (SApp (referenceExpr conversion) (sourceStringExpression text))
                    used items = append (filter (\i -> i /= (-1)) items) usedRest
                    empty = SConstructor "[]"
                    single = if resolvedLeaves then SApp (SApp (SConstructor ":") body) empty else mapGuardLeaves (\leaf -> SApp (SApp (SConstructor ":") leaf) empty) body
                    remaining = replace column [wild] patterns
                    -- Synthetic rows already carry the cheap miss marker.
                    direct =
                      all isVariable remaining || case rest of
                        [MatchRow _ _ i] -> i < 0
                        _ -> False
                 in if direct
                      then do
                        canFail <- if resolvedLeaves then freshPure False else freshLift (guardCanFailWith env body)
                        if canFail
                          then do
                            failName <- freshName "stringMatchFallback"
                            result <- check body (SVar failName)
                            case result of
                              (matched, seen) ->
                                freshPure (SApp (SLam failName Nothing (choose condition matched (SVar failName))) fallback, used seen)
                          else do
                            result <- check body fallback
                            case result of
                              (matched, seen) ->
                                freshPure (choose condition matched fallback, used seen)
                      else case mode of
                        Just ty -> do
                          n <- freshName "matchFallback"
                          ignored <- freshName "matchUnused"
                          let later = SApp (SVar n) (SConstructor "()")
                          result <- check body later
                          case result of
                            (matched, seen) ->
                              freshPure
                                ( SApp
                                    ( SLam
                                        n
                                        (Just (SAnnotation [] (SArrow (SCon "()" []) ty)))
                                        (choose condition matched later)
                                    )
                                    (SLam ignored Nothing fallback),
                                  used seen
                                )
                        Nothing -> do
                          -- Match the rest of this row to a singleton (hit) or empty
                          -- list (miss). Only the miss arm contains the later rows.
                          name <- freshName "patternHit"
                          result <- check single empty
                          case result of
                            (matched, seen) ->
                              freshPure
                                ( SCase
                                    (choose condition matched empty)
                                    [ SAlternative (SConstructorPattern "[]" []) fallback,
                                      SAlternative (SConstructorPattern ":" [Just name, Nothing]) (SVar name)
                                    ],
                                  used seen
                                )
       in case index patterns column of
            SOverloadedStringPattern text eq from -> compareLiteral text (LexicalRef eq) (LexicalRef from)
            SIndexedStringPattern text eq from -> compareLiteral text eq from
            _ -> freshFail "invalid overloaded string pattern row"

isOverloadedString :: SPattern -> Bool
isOverloadedString p =
  case p of
    SOverloadedStringPattern _ _ _ -> True
    SIndexedStringPattern _ _ _ -> True
    _ -> False

eqLiteral :: SPattern -> SPattern -> Bool
eqLiteral p q =
  case p of
    SIntPattern n ->
      case q of
        SIntPattern m -> (n == m)
        _ -> False
    SIndexedStringPattern n eq from -> case q of
      SIndexedStringPattern m eq2 from2 -> eqSourceString n m && eqTermRef eq eq2 && eqTermRef from from2
      _ -> False
    SOverloadedStringPattern n eq from ->
      case q of
        SOverloadedStringPattern m eq2 from2 ->
          (eqSourceString n m && (eqString eq eq2 && eqString from from2))
        _ -> False
    SStringPattern n ->
      case q of
        SStringPattern m -> eqString n m
        _ -> False
    SBoolPattern n ->
      case q of
        SBoolPattern m -> if n then m else not m
        _ -> False
    _ -> False

literalBranchWithNewtypesMode :: MatrixHint -> Maybe SType -> Set String -> DataEnv -> Int -> [SExpr] -> [MatchRow] -> SPattern -> Fresh (SExpr, [Int])
literalBranchWithNewtypesMode hint mode newtypes env column values rows literal =
  let value = index values column
   in matrixWithNewtypesMode
        hint
        mode
        newtypes
        env
        (replace column [] values)
        ( concatMap
            ( \(MatchRow ps b i) ->
                let p = index ps column
                 in if (eqLiteral p literal || isVariable p)
                      then [MatchRow (replace column [] ps) (bindPattern value p b) i]
                      else []
            )
            rows
        )

literalMatrixWithNewtypesMode ::
  MatrixHint ->
  Maybe SType ->
  Set String ->
  DataEnv ->
  Int ->
  [SExpr] ->
  [MatchRow] ->
  [MatchRow] ->
  [SPattern] ->
  (SPattern -> Bool) ->
  SExpr ->
  (SPattern -> SExpr) ->
  Fresh (SExpr, [Int])
literalMatrixWithNewtypesMode hint mode newtypes env column values rows defaults patterns predicate equality literalValue =
  if not (all predicate patterns)
    then freshFail "mixed literal pattern types"
    else do
      fallback <- matrixWithNewtypesMode hint mode newtypes env (replace column [] values) defaults
      foldM
        ( \(rest, used) pattern ->
            do
              boundValueShared6 <- literalBranchWithNewtypesMode hint mode newtypes env column values rows pattern
              case boundValueShared6 of
                (body, nextUsed) ->
                  do
                    let condition =
                          SApp
                            (SApp equality (index values column))
                            (literalValue pattern)
                    freshPure (choose condition body rest, append used nextUsed)
        )
        fallback
        (reverse (nubBy eqLiteral patterns))

choose :: SExpr -> SExpr -> SExpr -> SExpr
choose condition yes no = SApp (SApp (SApp (SPrimitive PIfThenElse) condition) yes) no

-- Internal origins are never predicates on the wire. A via instance
-- carries its representation separately from the real context.
reservedInstanceOrigin :: String -> Bool
reservedInstanceOrigin name = eqString name "$MLF.Derived" || eqString name "$MLF.DerivingVia"

viaOrigin :: SType -> SPredicate
viaOrigin ty = SPredicate "$MLF.DerivingVia" [ty]

viaType :: [SPredicate] -> Maybe SType
viaType context = case context of
  SPredicate name [ty] : _ -> if eqString name "$MLF.DerivingVia" then Just ty else Nothing
  _ -> Nothing

-- An attached clause can carry both markers before simplification.
realContext :: [SPredicate] -> [SPredicate]
realContext = filter (\p -> not (isDerivedOrigin p || isJust (viaType [p])))

viaMethods :: SClassDecl -> [(String, SExpr)]
viaMethods (SClassDecl _ _ _ methods) =
  map (\(n, _) -> (n, SApp (SPrimitive PPanic) (SStringLit "interface method"))) methods

fieldToSType :: Field -> SType
fieldToSType field =
  case field of
    Parameter n -> STVar n
    Function a b -> SArrow (fieldToSType a) (fieldToSType b)
    Applied c fs -> SCon c (map fieldToSType fs)
    Application f a -> STypeApp (fieldToSType f) (fieldToSType a)
    Quantified v k body ->
      SForall Flexible v (case k of Star -> SBottom; _ -> SBottomKind k) (fieldToSType body)

-- Check one constructor in either direction. Complete both sides with
-- the same fresh variables before comparing. A simultaneous substitution
-- keeps a caller's variables distinct from same-named datatype binders.
viaConstructor :: Map String DataDecl -> Set String -> SType -> SType -> Either String (String, Bool)
viaConstructor types newtypes target via =
  let normal = substSTypeBasic M.empty
      wraps outer inner = case normal outer of
        SCon name args -> case M.lookup compareString name types of
          Just decl -> case D.datatypeConstructors decl of
            [ConstructorDecl ctor [field]] ->
              let vars = map fst (D.datatypeBinders decl)
                  rest = drop (length args) vars
                  fresh = map (\v -> STVar ("$viaEta$" ++ v)) rest
                  subst = M.fromList compareString (zip vars (append args fresh))
                  actual = substSTypeBasic subst (fieldToSType field)
                  expected = normal (D.applyArrowSTypeArgs inner fresh)
               in if Set.member compareString ctor newtypes && length args <= length vars && eqSTypeBasic actual expected
                    then Just ctor
                    else Nothing
            _ -> Nothing
          Nothing -> Nothing
        _ -> Nothing
   in if eqSTypeBasic (normal target) (normal via)
        then Left "deriving via requires a distinct representation"
        else case wraps target via of
          Just ctor -> Right (ctor, True)
          Nothing -> case wraps via target of
            Just ctor -> Right (ctor, False)
            Nothing -> Left "deriving via requires a single matching newtype constructor in scope"

-- Stock fields and attached via representations request an inferred
-- context. Standalone via clauses have only the via marker.
isDerivedOrigin :: SPredicate -> Bool
isDerivedOrigin pred = case pred of
  SPredicate cls args -> eqString cls "$MLF.Derived" && null args
  SQuantifiedPredicate _ _ _ _ -> False

isDerivedInstance :: SInstanceDecl -> Bool
isDerivedInstance (SInstanceDecl _ ctx _ _ _) = any isDerivedOrigin ctx

eqSTypeBasic :: SType -> SType -> Bool
eqSTypeBasic a b =
  case (a, b) of
    (STVar x, STVar y) -> eqString x y
    (SBottom, SBottom) -> True
    (SCon n1 xs, SCon n2 ys) -> eqString n1 n2 && eqList eqSTypeBasic xs ys
    (STypeApp f1 a1, STypeApp f2 a2) -> eqSTypeBasic f1 f2 && eqSTypeBasic a1 a2
    (SArrow a1 b1, SArrow a2 b2) -> eqSTypeBasic a1 a2 && eqSTypeBasic b1 b2
    _ -> False

eqSPredBasic :: SPredicate -> SPredicate -> Bool
eqSPredBasic a b =
  case (a, b) of
    (SPredicate c1 as1, SPredicate c2 as2) ->
      eqString c1 c2 && eqList eqSTypeBasic as1 as2
    (SQuantifiedPredicate v1 ctx1 c1 as1, SQuantifiedPredicate v2 ctx2 c2 as2) ->
      eqList (eqPair eqString (eqMaybe eqKind)) v1 v2
        && eqList eqSPredBasic ctx1 ctx2
        && eqString c1 c2
        && eqList eqSTypeBasic as1 as2
    _ -> False

compareListBy :: forall a. (a -> a -> Int) -> [a] -> [a] -> Int
compareListBy cmp xs ys =
  case (xs, ys) of
    ([], []) -> 0
    ([], _) -> 0 - 1
    (_, []) -> 1
    (a : ar, b : br) ->
      let c = cmp a b
       in if c == 0 then compareListBy cmp ar br else c

compareSTypeBasic :: Map String Int -> SType -> SType -> Int
compareSTypeBasic varOrder a b =
  let tag ty =
        case ty of
          STVar _ -> 0
          SBottom -> 1
          SCon _ _ -> 2
          STypeApp _ _ -> 3
          SArrow _ _ -> 4
          _ -> 5
      ta = tag a
      tb = tag b
   in if ta /= tb
        then compareInt ta tb
        else case (a, b) of
          (STVar x, STVar y) ->
            let ox = M.findWithDefault compareString (0 - 1) x varOrder
                oy = M.findWithDefault compareString (0 - 1) y varOrder
             in if ox /= oy then compareInt ox oy else compareString x y
          (SCon n1 xs, SCon n2 ys) ->
            let cn = compareString n1 n2
             in if cn /= 0 then cn else compareListBy (compareSTypeBasic varOrder) xs ys
          (STypeApp f1 a1, STypeApp f2 a2) ->
            let cf = compareSTypeBasic varOrder f1 f2
             in if cf /= 0 then cf else compareSTypeBasic varOrder a1 a2
          (SArrow a1 b1, SArrow a2 b2) ->
            let ca = compareSTypeBasic varOrder a1 a2
             in if ca /= 0 then ca else compareSTypeBasic varOrder b1 b2
          _ -> 0

compareSPredBasic :: Map String Int -> SPredicate -> SPredicate -> Int
compareSPredBasic varOrder a b =
  case (a, b) of
    (SPredicate c1 as1, SPredicate c2 as2) ->
      let cc = compareString c1 c2
       in if cc /= 0 then cc else compareListBy (compareSTypeBasic varOrder) as1 as2
    (SPredicate _ _, SQuantifiedPredicate _ _ _ _) -> 0 - 1
    (SQuantifiedPredicate _ _ _ _, SPredicate _ _) -> 1
    (SQuantifiedPredicate v1 ctx1 c1 as1, SQuantifiedPredicate v2 ctx2 c2 as2) ->
      let cc = compareString c1 c2
       in if cc /= 0
            then cc
            else
              let cv = compareListBy (\x y -> compareString (fst x) (fst y)) v1 v2
               in if cv /= 0
                    then cv
                    else
                      let cctx = compareListBy (compareSPredBasic varOrder) ctx1 ctx2
                       in if cctx /= 0 then cctx else compareListBy (compareSTypeBasic varOrder) as1 as2

matchHeadType :: Map String SType -> SType -> SType -> Maybe (Map String SType)
matchHeadType subst pat target =
  case pat of
    STVar v ->
      case M.lookup compareString v subst of
        Nothing -> Just (M.insert compareString v target subst)
        Just prev -> if eqSTypeBasic prev target then Just subst else Nothing
    SBottom -> case target of SBottom -> Just subst; _ -> Nothing
    SCon n1 as1 ->
      case target of
        SCon n2 as2 ->
          if eqString n1 n2 && length as1 == length as2
            then matchHeadTypes subst as1 as2
            else Nothing
        _ -> Nothing
    STypeApp f1 a1 ->
      case target of
        STypeApp f2 a2 ->
          case matchHeadType subst f1 f2 of
            Nothing -> Nothing
            Just s1 -> matchHeadType s1 a1 a2
        _ -> Nothing
    SArrow a1 b1 ->
      case target of
        SArrow a2 b2 ->
          case matchHeadType subst a1 a2 of
            Nothing -> Nothing
            Just s1 -> matchHeadType s1 b1 b2
        _ -> Nothing
    _ -> Nothing

matchHeadTypes :: Map String SType -> [SType] -> [SType] -> Maybe (Map String SType)
matchHeadTypes subst ps ts =
  case (ps, ts) of
    ([], []) -> Just subst
    (p : pr, t : tr) ->
      case matchHeadType subst p t of
        Nothing -> Nothing
        Just s1 -> matchHeadTypes s1 pr tr
    _ -> Nothing

-- Both substitution paths share lexical scope and capture avoidance.
-- Class instantiation preserves the representation of non-arrow applications.
collectTypeVars :: Set String -> SType -> Set String
collectTypeVars acc ty = case ty of
  STVar v -> Set.insert compareString v acc
  SArrow a b -> collectTypeVars (collectTypeVars acc a) b
  SCon _ ts -> foldlStrict collectTypeVars acc ts
  STypeApp _ _ -> case D.collectSTypeSpine ty [] of
    (hd, args) -> foldlStrict collectTypeVars (collectTypeVars acc hd) args
  SForall _ v b body -> collectTypeVars (collectTypeVars (Set.insert compareString v acc) b) body
  SQualified ps body -> foldlStrict collectPredVars (collectTypeVars acc body) ps
  _ -> acc

collectPredVars :: Set String -> SPredicate -> Set String
collectPredVars acc p = case p of
  SPredicate _ ts -> foldlStrict collectTypeVars acc ts
  SQuantifiedPredicate pvs pctx _ pts ->
    let acc1 = foldlStrict (\s (v, _) -> Set.insert compareString v s) acc pvs
        acc2 = foldlStrict collectPredVars acc1 pctx
     in foldlStrict collectTypeVars acc2 pts

freshSubstName :: Set String -> String -> Int -> String
freshSubstName avoid base idx =
  let cand = base ++ ("_" ++ showInt idx)
   in if Set.member compareString cand avoid
        then freshSubstName avoid base (idx + 1)
        else cand

substSPredBasic :: Map String SType -> SPredicate -> SPredicate
substSPredBasic = substSPredUsing D.applySTypeArgs

substSPredUsing :: (SType -> [SType] -> SType) -> Map String SType -> SPredicate -> SPredicate
substSPredUsing applyArgs subst pred =
  case pred of
    SPredicate c as -> SPredicate c (map (substSTypeUsing applyArgs subst) as)
    SQuantifiedPredicate vars ctx c as ->
      let s' = foldlStrict (\m (v, _) -> M.delete compareString v m) subst vars
          codomainFree = foldlStrict collectTypeVars Set.empty (M.elems s')
          avoid0 =
            Set.union
              compareString
              codomainFree
              (Set.union compareString (Set.fromList compareString (M.keys s')) (collectPredVars Set.empty pred))
          renameVars avoid curSubst revVars remaining = case remaining of
            [] -> (reverse revVars, curSubst)
            (v, mk) : more ->
              if Set.member compareString v codomainFree
                then
                  let v' = freshSubstName avoid v 1
                      avoid' = Set.insert compareString v' avoid
                      curSubst' = M.insert compareString v (STVar v') curSubst
                      revVars' = (v', mk) : revVars
                   in seq avoid' (seq curSubst' (seq revVars' (renameVars avoid' curSubst' revVars' more)))
                else
                  let revVars' = (v, mk) : revVars
                   in seq revVars' (renameVars avoid curSubst revVars' more)
       in case renameVars avoid0 s' [] vars of
            (vars', fullSubst) ->
              SQuantifiedPredicate vars' (map (substSPredUsing applyArgs fullSubst) ctx) c (map (substSTypeUsing applyArgs fullSubst) as)

-- Compare application spines one way, with rigid goal variables, as in
-- Evidence.matchApplication. Repack bindings before substituting them
-- into predicates so later checks still see canonical constructors.
viaSpine :: SType -> SType
viaSpine ty = case ty of
  SCon c args -> foldl STypeApp (SCon c []) (map viaSpine args)
  SArrow a b -> viaSpine (SCon "->" [a, b])
  STypeApp f a -> STypeApp (viaSpine f) (viaSpine a)
  _ -> ty

matchViaHead :: [SType] -> [SType] -> Maybe (Map String SType)
matchViaHead patterns args =
  mapOptional
    (M.map (substSTypeBasic M.empty))
    (matchHeadTypes M.empty (map viaSpine patterns) (map viaSpine args))

substSTypeBasic :: Map String SType -> SType -> SType
substSTypeBasic = substSTypeUsing D.applySTypeArgs

substSTypeUsing :: (SType -> [SType] -> SType) -> Map String SType -> SType -> SType
substSTypeUsing applyArgs subst ty =
  let descend = substSTypeUsing applyArgs subst
   in case ty of
        STVar v -> M.findWithDefault compareString ty v subst
        SArrow a b -> SArrow (descend a) (descend b)
        SCon n as -> D.applySTypeCon n (map descend as)
        STypeApp _ _ -> case D.collectSTypeSpine ty [] of
          (hd, spine) -> applyArgs (descend hd) (map descend spine)
        SForall fl v b body ->
          let local = M.delete compareString v subst
              codomain = foldlStrict collectTypeVars Set.empty (M.elems local)
              rebuild name env = SForall fl name (descend b) (substSTypeUsing applyArgs env body)
           in if Set.member compareString v codomain
                then
                  let avoid = collectTypeVars (Set.union compareString codomain (Set.fromList compareString (M.keys subst))) ty
                      v' = freshSubstName avoid v 1
                   in rebuild v' (M.insert compareString v (STVar v') local)
                else rebuild v local
        SQualified ps body -> SQualified (map (substSPredUsing applyArgs subst) ps) (descend body)
        _ -> ty

directSupers :: Map String SClassDecl -> SPredicate -> [SPredicate]
directSupers classMap pred = map snd (directSuperSlots classMap pred)

-- Quantified fields occupy dictionary slots too, but are not ordinary
-- projections. Number before filtering to retain the constructor layout.
directSuperSlots :: Map String SClassDecl -> SPredicate -> [(Int, SPredicate)]
directSuperSlots classMap pred =
  let (s, supers) = rawSuperFields classMap pred
      project i sup = case sup of
        SPredicate _ _ -> [(i, substSPredBasic s sup)]
        SQuantifiedPredicate _ _ _ _ -> []
   in concat (mapIndexed project supers)

-- Keep fields uninstantiated until the caller needs each projection.
rawSuperFields :: Map String SClassDecl -> SPredicate -> (Map String SType, [SPredicate])
rawSuperFields classMap pred =
  case pred of
    SPredicate c args ->
      case M.lookup compareString c classMap of
        Just (SClassDecl _ params supers _) ->
          if length params == length args
            then (M.fromList compareString (zip (map fst params) args), supers)
            else (M.empty, [])
        Nothing -> (M.empty, [])
    SQuantifiedPredicate _ _ _ _ -> (M.empty, [])

strictSuperClosure :: Map String SClassDecl -> SPredicate -> [SPredicate]
strictSuperClosure classMap seed =
  let go budget seen acc work =
        if budget <= 0
          then acc
          else case work of
            [] -> acc
            p : rest ->
              if elem eqSPredBasic p seen
                then go budget seen acc rest
                else go (budget - 1) (p : seen) (p : acc) (append (directSupers classMap p) rest)
   in go 256 [seed] [] (directSupers classMap seed)

pruneEntailedPredicates :: Map String SClassDecl -> [SPredicate] -> [SPredicate]
pruneEntailedPredicates classMap preds =
  let unique = nubBy eqSPredBasic preds
      supersOf = map (\p -> (p, strictSuperClosure classMap p)) unique
      entails q p =
        case find (\(x, _) -> eqSPredBasic x q) supersOf of
          Just (_, ps) -> elem eqSPredBasic p ps
          Nothing -> False
      go kept remaining =
        case remaining of
          [] -> reverse kept
          p : rest ->
            if any (\other -> entails other p) (append kept rest)
              then go kept rest
              else go (p : kept) rest
   in go [] unique

maxDerivedNodes :: Int
maxDerivedNodes = 8192

derivedSimplifyFuel :: Int
derivedSimplifyFuel = 2000000

data ExpandedWork = ExpandedTypes [SType] | ExpandedPredicates [SPredicate]

-- Count occurrences before constructing the substitution. In particular,
-- traverse a replacement once per occurrence, in the caller's scope (no
-- second substitution). Keep the tail of a wide argument list unforced.
expandedVolume :: String -> Int -> Map String SType -> ExpandedWork -> Either String Int
expandedVolume message limit subst batch =
  let visit count pending = case pending of
        [] -> Right count
        (s, work) : rest ->
          let next = count + 1
              more stack = if next > limit then Left message else visit next stack
              push ts = (s, ExpandedTypes ts)
              without vs = foldlStrict (\m (v, _) -> M.delete compareString v m) s vs
           in case work of
                ExpandedTypes (t : ts) ->
                  let tail = push ts : rest
                   in case t of
                        STVar v -> case M.lookup compareString v s of
                          Nothing -> more tail
                          Just value -> visit count ((M.empty, ExpandedTypes [value]) : tail)
                        SArrow a b -> more (push [a, b] : tail)
                        SCon _ args -> more (push args : tail)
                        STypeApp f x -> more (push [f, x] : tail)
                        SForall _ v lower body -> more (push [lower] : (M.delete compareString v s, ExpandedTypes [body]) : tail)
                        SQualified ctx body -> more ((s, ExpandedPredicates ctx) : push [body] : tail)
                        _ -> more tail
                ExpandedPredicates (p : ps) ->
                  let tail = (s, ExpandedPredicates ps) : rest
                   in case p of
                        SPredicate _ args -> more (push args : tail)
                        SQuantifiedPredicate vs ctx _ args ->
                          let inner = without vs
                           in more ((inner, ExpandedPredicates ctx) : (inner, ExpandedTypes args) : tail)
                _ -> visit count rest
   in visit 0 [(subst, batch)]

derivedSizeLimit :: String
derivedSizeLimit = "derived instance context simplification exceeded size/work limit"

expandedTypeVolume :: Int -> Map String SType -> [SType] -> Either String Int
expandedTypeVolume limit subst ts = expandedVolume derivedSizeLimit limit subst (ExpandedTypes ts)

expandedPredVolume :: Int -> Map String SType -> [SPredicate] -> Either String Int
expandedPredVolume limit subst ps = expandedVolume derivedSizeLimit limit subst (ExpandedPredicates ps)

simplifyDerivedInstances ::
  [SClassDecl] ->
  [(String, SInstanceDecl)] ->
  Map String (Set String) ->
  [(String, SInstanceDecl)] ->
  Either String [(String, SInstanceDecl)]
simplifyDerivedInstances = simplifyDerivedInstancesWithBudget maxDerivedNodes derivedSimplifyFuel

simplifyDerivedInstancesWithBudget ::
  Int ->
  Int ->
  [SClassDecl] ->
  [(String, SInstanceDecl)] ->
  Map String (Set String) ->
  [(String, SInstanceDecl)] ->
  Either String [(String, SInstanceDecl)]
simplifyDerivedInstancesWithBudget nodeLimit fuel classes externalInstances reach rows =
  let needsMethods (_, SInstanceDecl _ ctx _ _ _) = isJust (viaType ctx)
      classMap = M.fromList compareString (map (\d@(SClassDecl n _ _ _) -> (n, d)) classes)
      fill row@(owner, SInstanceDecl vars ctx cls args _) =
        case viaType ctx of
          Nothing -> row
          Just _ -> case M.lookup compareString cls classMap of
            Nothing -> row
            Just decl -> (owner, SInstanceDecl vars ctx cls args (viaMethods decl))
      localInstances = if any needsMethods rows then map fill rows else rows
   in simplifyInstanceContextsWithBudget nodeLimit fuel classMap externalInstances reach localInstances

simplifyInstanceContexts = simplifyInstanceContextsWithBudget maxDerivedNodes derivedSimplifyFuel

simplifyInstanceContextsWithBudget nodeLimit initialFuel classMap externalInstances reach localInstances =
  if not (any (\(_, inst) -> isDerivedInstance inst) localInstances)
    then Right localInstances
    else
      let visible owner target =
            if M.null reach
              then True
              else Set.member compareString target (M.findWithDefault compareString (Set.singleton owner) owner reach)
          isParamVar paramSet ty =
            case ty of
              STVar v -> Set.member compareString v paramSet
              _ -> False
          -- The node ceiling applies to one expansion. Work is shared by
          -- all instances and rounds, including failed matches and pruning.
          charge subst fuel pred = do
            n <- expandedPredVolume (min nodeLimit fuel) subst [pred]
            let left = fuel - n
            seq left (Right left)
          inspect = charge M.empty
          sameHead p q = case (p, q) of
            (SPredicate c xs, SPredicate d ys) -> eqString c d && length xs == length ys
            (SQuantifiedPredicate vs _ c xs, SQuantifiedPredicate ws _ d ys) ->
              eqString c d && length xs == length ys && length vs == length ws
            _ -> False
          equal fuel p q =
            if sameHead p q
              then do
                f <- inspect fuel p
                left <- inspect f q
                Right (eqSPredBasic p q, left)
              else do
                ensure (fuel > 0) derivedSizeLimit
                Right (False, fuel - 1)
          member fuel p ps = case ps of
            [] -> Right (False, fuel)
            q : rest -> do
              (same, left) <- equal fuel p q
              if same then Right (True, left) else member left p rest
          -- Each ordinary class is visited at most once per source class.
          -- A name path is necessary, never sufficient, for a projection.
          ordinaryName p = case p of
            SPredicate name _ -> Just name
            SQuantifiedPredicate _ _ _ _ -> Nothing
          edges = M.map (\(SClassDecl _ _ supers _) -> mapMaybe ordinaryName supers) classMap
          reachable seen work = case work of
            [] -> seen
            c : rest ->
              if Set.member compareString c seen
                then reachable seen rest
                else
                  let children = M.findWithDefault compareString [] c edges
                   in reachable (Set.insert compareString c seen) (append children rest)
          destinations = M.map (reachable Set.empty) edges
          canReachClass goal (_, root) = case (root, goal) of
            (SPredicate c _, SPredicate d _) ->
              Set.member compareString d (M.findWithDefault compareString Set.empty c destinations)
            _ -> False
          -- A root owns its visited predicates, reverse projections and
          -- uninstantiated slots. A hit leaves the next slot ready to resume.
          fields = rawSuperFields classMap
          initialRoot seed = (0, 256, [seed], [], [fields seed], [])
          projections (_, _, _, acc, _, _) = acc
          -- Stock drains one DFS in the original order. For attached via,
          -- return to the scheduler before entering the next FIFO layer.
          advance fifo target state fuel =
            let walk layer budget seen acc ready pending f =
                  if budget <= 0
                    then Right (False, (layer, 0, seen, acc, [], []), f)
                    else case ready of
                      [] -> Right (False, (layer + 1, budget, seen, acc, reverse pending, []), f)
                      (_, []) : rest -> walk layer budget seen acc rest pending f
                      (s, raw : more) : rest ->
                        let siblings = (s, more) : rest
                         in case raw of
                              SQuantifiedPredicate _ _ _ _ -> walk layer budget seen acc siblings pending f
                              SPredicate _ _ -> do
                                paid <- charge s f raw
                                let p = substSPredBasic s raw
                                (known, left) <- member paid p seen
                                if known
                                  then walk layer budget seen acc siblings pending left
                                  else do
                                    (hit, next) <- case target of
                                      Nothing -> Right (False, left)
                                      Just goal -> equal left p goal
                                    let ready' = if fifo then siblings else fields p : siblings
                                        pending' = if fifo then fields p : pending else pending
                                        seen' = p : seen
                                        acc' = p : acc
                                    if hit
                                      then Right (True, (layer, budget - 1, seen', acc', ready', pending'), next)
                                      else walk layer (budget - 1) seen' acc' ready' pending' next
             in case state of
                  (layer, budget, seen, acc, ready, pending) -> walk layer budget seen acc ready pending fuel
          prepare (rows, fuel) (owner, inst@(SInstanceDecl _ ctx cls args _)) = do
            let derived = isDerivedInstance inst
                seed = SPredicate cls args
            (_, extra, left) <-
              if derived && not (isJust (viaType ctx))
                then do
                  f <- inspect fuel seed
                  (hit, root, rest) <- advance False Nothing (initialRoot seed) f
                  Right (hit, projections root, rest)
                else Right (False, [], fuel)
            let wanted = if derived then append (realContext ctx) extra else []
            Right ((owner, inst, derived, wanted) : rows, left)
          findMatch match avail cls args fuel =
            case avail of
              [] -> Right (Nothing, fuel)
              SInstanceDecl _ cctx ccls chead _ : rest -> do
                ensure (fuel > 0) derivedSizeLimit
                let remaining = fuel - 1
                if eqString ccls cls && length chead == length args
                  then do
                    f <- inspect remaining (SPredicate cls chead)
                    left <- inspect f (SPredicate cls args)
                    case match chead args of
                      Just subst -> Right (Just (realContext cctx, subst), left)
                      Nothing -> findMatch match rest cls args left
                  else findMatch match rest cls args remaining
          reduceWork keepOpen paramSet avail =
            let match = if keepOpen then matchViaHead else matchHeadTypes M.empty
                -- Each queue entry holds a raw premise. Never expand a
                -- sibling, or even this entry, before paying for its tree.
                go stepsLeft seen acc work fuel = case work of
                  [] -> Right (acc, fuel)
                  (depth, subst, raw) : rest -> do
                    paid <- charge subst fuel raw
                    let p = if depth == 0 then raw else substSPredBasic subst raw
                        keep = if keepOpen then p : acc else acc
                    case p of
                      -- Keep a representation's whole premise for validation.
                      SQuantifiedPredicate _ _ _ _ -> go stepsLeft seen keep rest paid
                      SPredicate cls args -> do
                        (known, left) <- member paid p seen
                        if known
                          then go stepsLeft seen acc rest left
                          else do
                            ensure
                              (stepsLeft > 0 && depth <= 64)
                              ("derived instance context simplification exceeded reduction limit for " ++ cls)
                            let resume = go stepsLeft (p : seen)
                            if not (null args) && all (isParamVar paramSet) args
                              then do
                                (present, f) <- member left p acc
                                resume (if present then acc else p : acc) rest f
                              else do
                                (result, f) <- findMatch match avail cls args left
                                case result of
                                  Just (cctx, s) ->
                                    let children = map (\pr -> (depth + 1, s, pr)) cctx
                                     in go (stepsLeft - 1) (p : seen) acc (append children rest) f
                                  -- A representation such as t m can be open.
                                  Nothing -> resume keep rest f
             in go
          orderPreds via vars preds fuel =
            let unique (seen, f) p = do
                  (known, left) <- member f p seen
                  Right (if known then seen else p : seen, left)
                rootAt cache (i, seed) = M.findWithDefault compareInt (initialRoot seed) i cache
                -- Check cached projections first. Resume stock roots in
                -- order, but let all via roots compete at the shallowest
                -- unfinished layer. Ties retain the current premise order.
                entails p others cache f =
                  let relevant = filter (canReachClass p) others
                      resume roots saved left =
                        let choose best row =
                              case rootAt saved row of
                                (layer, budget, _, _, ready, _) ->
                                  if budget <= 0 || null ready
                                    then best
                                    else case best of
                                      Just (depth, _) -> if layer < depth then Just (layer, row) else best
                                      Nothing -> Just (layer, row)
                         in case foldlStrict choose Nothing roots of
                              Nothing -> Right (False, saved, left)
                              Just (_, row@(i, _)) -> do
                                (hit, state, next) <- advance via (Just p) (rootAt saved row) left
                                let updated = M.insert compareInt i state saved
                                if hit then Right (True, updated, next) else resume roots updated next
                      lookupRoot rows saved left = case rows of
                        [] -> if via then resume relevant saved left else Right (False, saved, left)
                        row : rest -> do
                          (found, next) <- member left p (projections (rootAt saved row))
                          if found
                            then Right (True, saved, next)
                            else
                              if via
                                then lookupRoot rest saved next
                                else do
                                  (hit, updated, remaining) <- resume [row] saved next
                                  if hit then Right (True, updated, remaining) else lookupRoot rest updated remaining
                   in lookupRoot relevant cache f
                prune kept remaining cache f = case remaining of
                  [] -> Right (map snd (reverse kept), f)
                  row@(_, p) : rest -> do
                    (implied, updated, left) <- entails p (append kept rest) cache f
                    prune (if implied then kept else row : kept) rest updated left
                varOrder =
                  M.fromList
                    compareString
                    (zip (map fst vars) (if null vars then [] else range 0 (length vars - 1)))
                varSet = Set.fromList compareString (map fst vars)
                isSingleParam p = case p of
                  SPredicate _ [STVar w] -> Set.member compareString w varSet
                  _ -> False
                -- An element can meet each other element at most once
                -- during merge sort. Reserve both operands before sorting.
                sortGroup (groups, f) group = do
                  let comparisons = length group - 1
                      reserve available p = do
                        left <- inspect available p
                        let n = available - left
                        ensure (comparisons <= quotInt available n) derivedSizeLimit
                        let remaining = available - comparisons * n
                        seq remaining (Right remaining)
                  left <- if comparisons > 0 then foldM reserve f group else Right f
                  Right (sortBy (compareSPredBasic varOrder) group : groups, left)
             in do
                  (rev, f) <- foldM unique ([], fuel) preds
                  case rev of
                    [] -> Right ([], f)
                    [_] -> Right (rev, f)
                    _ -> do
                      (pruned, left) <- prune [] (mapIndexed (\i p -> (i, p)) (reverse rev)) M.empty f
                      let forParam (v, _) =
                            filter (\p -> case p of SPredicate _ [STVar w] -> eqString v w; _ -> False) pruned
                          multi = filter (\p -> not (isSingleParam p)) pruned
                      (groups, remaining) <- foldM sortGroup ([], left) (append (map forParam vars) [multi])
                      Right (concat (reverse groups), remaining)
          update allPool (rows, fuel) ((owner, SInstanceDecl vars original _ _ _, isDer, wanted), oldCtx) =
            if not isDer
              then Right (oldCtx : rows, fuel)
              else do
                let paramSet = Set.fromList compareString (map fst vars)
                    avail = map snd (filter (\(instOwner, _) -> visible owner instOwner) allPool)
                    stepLimit = max 512 (length wanted * 16)
                    via = viaType original
                    work = map (\p -> (0, M.empty, p)) wanted
                (reduced, left) <- reduceWork (isJust via) paramSet avail stepLimit [] [] work fuel
                (ordered, remaining) <- orderPreds (isJust via) vars reduced left
                Right (append (maybe [] (\ty -> [viaOrigin ty]) via) ordered : rows, remaining)
          locals meta =
            zipWith
              ( \(owner, SInstanceDecl vars _ cls headArgs methods, _, _) ctx ->
                  (owner, SInstanceDecl vars ctx cls headArgs methods)
              )
              meta
          iterateFix meta limit currentCtxs fuel = do
            let allPool = append externalInstances (locals meta currentCtxs)
            (rev, f) <- foldM (update allPool) ([], fuel) (zip meta currentCtxs)
            let nextCtxs = reverse rev
            -- Charge both trees by occurrence, including the final stable
            -- round. A context may contain many individually small premises.
            left <- foldM (foldM inspect) f currentCtxs
            remaining <- foldM (foldM inspect) left nextCtxs
            if eqList (eqList eqSPredBasic) currentCtxs nextCtxs
              then Right (locals meta nextCtxs)
              else
                if limit <= 0
                  then Left "derived instance context simplification did not converge"
                  else iterateFix meta (limit - 1) nextCtxs remaining
       in do
            (rev, fuel) <- foldM prepare ([], initialFuel) localInstances
            let meta = reverse rev
                initialCtxs = map (\(_, SInstanceDecl _ ctx _ _ _, isDer, _) -> if isDer then [] else ctx) meta
                derivedCount = length (filter (\(_, _, isDer, _) -> isDer) meta)
                varBudget =
                  sum (map (\(_, SInstanceDecl vs _ _ _ _, isDer, _) -> if isDer then max 1 (length vs) else 0) meta)
                fixLimit = max 64 (varBudget * max 1 (M.size classMap) * 4 + derivedCount * 4 + 16)
            iterateFix meta fixLimit initialCtxs fuel

simplifyProgramDerivedInstances :: [SClassDecl] -> [SInstanceDecl] -> Either String [SInstanceDecl]
simplifyProgramDerivedInstances classes instances =
  mapEither (map snd) (simplifyDerivedInstances classes [] M.empty (map (\i -> ("", i)) instances))
