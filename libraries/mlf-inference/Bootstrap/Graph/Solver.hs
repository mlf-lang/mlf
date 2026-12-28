-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Graph.Solver where

import qualified Bootstrap.Graph as G
import qualified Bootstrap.Graph.ScopeIndex as Scope
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntRank as Rank
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.IntTree as IT
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

-- The incremental solver projects a component closed under both directions
-- of type structure and binding. Generalization scopes are retained with
-- their common ancestors; unused scope roots have private bottom witnesses.
solverGraph :: Solver -> Graph
solverGraph (Solver graph parents descendants scopes) = graph

graph :: Solver -> Graph
graph solver = solverGraph solver

structuralParents :: Solver -> IntMap IntSet
structuralParents (Solver graph parents descendants scopes) = parents

bindingChildren :: Solver -> IntMap IntSet
bindingChildren (Solver graph parents descendants scopes) = descendants

scopeIndex :: Solver -> ScopeIndex
scopeIndex (Solver graph parents descendants scopes) = scopes

scopeIntervals :: ScopeIndex -> IntMap (Int, Int)
scopeIntervals (ScopeIndex intervals jumps) = intervals

forceIntSet :: IntSet -> ()
forceIntSet (IntSet tree) = seq tree ()

strictScopes :: ScopeIndex -> ScopeIndex
-- The scope index is immutable across component updates. Force its required
-- fields without allocating another wrapper for every added/removed node.
strictScopes scopes =
  case scopes of
    ScopeIndex intervals jumps -> seq (G.forceIntMap intervals) (seq jumps scopes)

mkSolver :: Graph -> IntMap IntSet -> IntMap IntSet -> ScopeIndex -> Solver
mkSolver current parents descendants scopes =
  let strict = G.strictGraph current
   in let strictIndex = strictScopes scopes
       in seq
            strict
            ( seq
                (G.forceIntMap parents)
                ( seq
                    (G.forceIntMap descendants)
                    (seq strictIndex (Solver strict parents descendants strictIndex))
                )
            )

withGraph :: Graph -> Solver -> Solver
withGraph graph (Solver old parents descendants scopes) =
  mkSolver graph parents descendants scopes

insertIndex :: Int -> Int -> IntMap IntSet -> IntMap IntSet
insertIndex key value (IntMap tree) = IM.wrap (insertIndexTree key value tree)

-- One Patricia traversal updates a reverse edge. Changed set roots remain
-- strict, while unrelated map values retain their existing laziness.
insertIndexTree :: Int -> Int -> IntMapTree IntSet -> IntMapTree IntSet
insertIndexTree key value tree =
  IM.alterTree
    ( \previous ->
        let updated = case previous of
              Nothing -> IS.singleton value
              Just old -> IS.insert value old
         in seq (forceIntSet updated) (Just updated)
    )
    key
    tree

removeIndex :: Int -> Int -> IntMap IntSet -> IntMap IntSet
removeIndex key value (IntMap tree) = IM.wrap (removeIndexTree key value tree)

removeIndexTree :: Int -> Int -> IntMapTree IntSet -> IntMapTree IntSet
removeIndexTree key value tree =
  IM.alterTree
    ( \previous -> case previous of
        Nothing -> Nothing
        Just old ->
          let remaining = IS.delete value old
           in if IS.size remaining == 0 then Nothing else Just remaining
    )
    key
    tree

addNode :: Solver -> (Int, Node) -> Solver
addNode (Solver graph parents descendants scopes) (n, v) =
  mkSolver
    graph
    (L.foldlStrict (\index -> \child -> insertIndex child n index) parents (G.children (G.tag v)))
    ( case G.binder v of
        Nothing -> descendants
        Just parent -> insertIndex parent n descendants
    )
    scopes

removeNode :: Solver -> (Int, Node) -> Solver
removeNode (Solver graph parents descendants scopes) (n, v) =
  mkSolver
    graph
    (L.foldlStrict (\index -> \child -> removeIndex child n index) parents (G.children (G.tag v)))
    ( case G.binder v of
        Nothing -> descendants
        Just parent -> removeIndex parent n descendants
    )
    scopes

scopeLevels = Scope.scopeLevels

indexScopes = Scope.indexScopes

scopeContains = Scope.scopeContains

scopeLCA = Scope.scopeLCA

sortScopes = Scope.sortScopes

projectScopes = Scope.projectScopes

-- The initial graph is validated and canonical. Its children and binders
-- are live keys. Accumulate their incoming edges by offset, then construct
-- each set from ascending parent IDs. Duplicate edges set the same bit.
initialSolver graph =
  let entries = IM.toAscList (G.nodes graph)
      scopes = indexScopes graph
   in case G.denseBounds graph of
        Nothing -> L.foldlStrict addNode (mkSolver graph IM.empty IM.empty scopes) entries
        Just (low, high) -> runST (initialDenseSolver graph scopes entries low high)

initialDenseSolver ::
  forall s.
  Graph ->
  ScopeIndex ->
  [(Int, Node)] ->
  Int ->
  Int ->
  ST s Solver
initialDenseSolver graph scopes entries low high = do
  let size = high - low + 1
  parents <- newSTArray size IS.NoState
  descendants <- newSTArray size IS.NoState
  let insertRow rows n key =
        stBind
          (G.readDense low rows key)
          ( \old ->
              let next = IS.ascInsert old n
               in seq next (G.writeDense low rows key next)
          )
      insertRows rows n keys = case keys of
        [] -> stReturn ()
        key : rest -> stBind (insertRow rows n key) (\_ -> insertRows rows n rest)
      addAll items = case items of
        [] -> stReturn ()
        (n, v) : rest ->
          stBind
            (insertRows parents n (G.children (G.tag v)))
            ( \_ ->
                stBind
                  (case G.binder v of Nothing -> stReturn (); Just b -> insertRow descendants n b)
                  (\_ -> addAll rest)
            )
      finish rows =
        stBind
          (freezeSTArray rows)
          ( \at ->
              stReturn
                ( IM.mapMaybeWithKey
                    ( \n _ -> case at (n - low) of
                        IS.NoState -> Nothing
                        row -> let slots = IS.finishAsc row in seq (forceIntSet slots) (Just slots)
                    )
                    (G.nodes graph)
                )
          )
  addAll entries
  structural <- finish parents
  binding <- finish descendants
  stReturn (mkSolver graph structural binding scopes)

prepare :: Graph -> Either String Solver
prepare input = do
  G.validateGraph input
  let nodes = G.nodes input
      links = G.links input
      fresh = G.nextId input
      noAliases = IM.null links
  G.check
    (noAliases || IM.allWithKey (\n _ -> IM.notMember n links) nodes)
    "live graph identities cannot also be aliases"
  G.check (IM.allWithKey (\n _ -> n < fresh) nodes) "fresh identity counter overlaps graph nodes"
  G.check (IM.allWithKey (\n _ -> n < fresh) links) "fresh identity counter overlaps graph aliases"
  -- With no aliases every structural child is already canonical. Preserve
  -- strict node fields without rebuilding every tag and Patricia branch.
  let canonical =
        if noAliases
          then seq (IM.allWithKey (\_ v -> seq (G.strictNode v) True) nodes) input
          else G.canonicalize input
  Right (initialSolver canonical)

mapEntriesFromTree :: forall a. Int -> IntMapTree a -> [(Int, a)] -> [(Int, a)]
mapEntriesFromTree low tree acc = case tree of
  IntMapNil -> acc
  IntMapTip key value -> if key >= low then (key, value) : acc else acc
  IntMapBin _ prefix left right ->
    if IT.signBranch prefix
      then
        if low < 0
          then mapEntriesFromTree low right (IM.foldrTree (\k v r -> (k, v) : r) acc left)
          else mapEntriesFromTree low left acc
      else
        if (low < 0) /= (prefix < 0)
          then
            if low < 0 then IM.foldrTree (\k v r -> (k, v) : r) acc tree else acc
          else
            if IT.nomatch low prefix
              then
                if low < prefix then IM.foldrTree (\k v r -> (k, v) : r) acc tree else acc
              else
                if IT.left low prefix
                  then
                    mapEntriesFromTree low left (IM.foldrTree (\k v r -> (k, v) : r) acc right)
                  else mapEntriesFromTree low right acc

mapEntriesFrom :: forall a. Int -> IntMap a -> [(Int, a)]
mapEntriesFrom low (IntMap tree) = mapEntriesFromTree low tree []

-- Internal file-generation continuation: incrementally prepare an append-only
-- extension of an already solved graph (plus reserved export Gen identities
-- installed since the previous flush). Callers (Constraint.FlushCache)
-- guarantee that existing nodes and links below prevNext are unchanged; any
-- violated structural or bound precondition returns Left so continueFileGraph
-- falls back to full Solver.prepare.
prepareContinuation :: Solver -> [Int] -> Graph -> Either String Solver
prepareContinuation previous exports input =
  let prevGraph = graph previous
      prevNodes = G.nodes prevGraph
      prevLinks = G.links prevGraph
      prevNext = G.nextId prevGraph
      inputNodes = G.nodes input
      inputLinks = G.links input
      inputNext = G.nextId input
      uniqueExports = IS.toList (IS.fromList exports)
      validExport k = k >= 0 && k < prevNext && IM.notMember k prevNodes && IM.notMember k prevLinks
      collectExports rows acc = case rows of
        [] -> acc
        k : rest -> case IM.lookup k inputNodes of
          Just v -> collectExports rest ((k, v) : acc)
          Nothing -> collectExports rest acc
      added = collectExports uniqueExports (mapEntriesFrom prevNext inputNodes)
      boundsValid =
        (case IM.lookupMin inputNodes of Nothing -> False; Just (lo, _) -> lo >= 0)
          && (case IM.lookupMax inputNodes of Nothing -> False; Just (hi, _) -> hi < inputNext)
          && (case IM.lookupMax inputLinks of Nothing -> True; Just (hi, _) -> hi < prevNext)
          && L.all (\(n, _) -> IM.notMember n inputLinks) added
   in if L.not
        ( L.not (IM.null prevNodes)
            && boundsValid
            && inputNext
            >= prevNext
            && IM.size inputLinks
            == IM.size prevLinks
            && L.all validExport uniqueExports
            && IM.size inputNodes
            == IM.size prevNodes
            + L.length added
        )
        then Left "continuation graph does not match append-only prefix"
        else
          if L.null added
            then Right (withGraph input previous)
            else
              let canonicalizeEntry (cmap, cnodes, clist) (n, v) =
                    let tag0 = G.tag v
                        changed = L.any (\c -> G.resolve input c /= c) (G.children tag0)
                        cv = if changed then G.mkNode (G.mapTag (G.resolve input) tag0) (G.binder v) (G.flag v) else v
                        nextMap = IM.insert n cv cmap
                        nextNodes = if changed then G.insertNodeMap n cv cnodes else cnodes
                     in seq nextMap (seq nextNodes (nextMap, nextNodes, (n, cv) : clist))
                  canonicalized = L.foldlStrict canonicalizeEntry (IM.empty, inputNodes, []) added
                  addedMap = case canonicalized of (m, _, _) -> m
                  canonNodes = case canonicalized of (_, ns, _) -> ns
                  canonAdded = case canonicalized of (_, _, xs) -> xs
                  canonGraph = G.mkGraph canonNodes inputLinks inputNext
                  nodeOf k = case IM.lookup k addedMap of Just v -> Just v; Nothing -> IM.lookup k prevNodes
                  validBasic (_, v) =
                    (L.not (G.isGen (G.tag v)) || G.equalFlag (G.flag v) Flexible)
                      && L.all
                        (\c -> case nodeOf c of Just cn -> L.not (G.isGen (G.tag cn)); Nothing -> False)
                        (G.children (G.tag v))
                      && ( case G.binder v of
                             Nothing -> False
                             Just b -> case nodeOf b of
                               Nothing -> False
                               Just bn -> L.not (G.isGen (G.tag v)) || G.isGen (G.tag bn)
                         )
                  checkBindCycle states k = case IM.lookup k addedMap of
                    Nothing -> Right states
                    Just v -> case IM.lookup k states of
                      Just 1 -> Left "binding cycle"
                      Just 2 -> Right states
                      _ -> case G.binder v of
                        Nothing -> Right (IM.insert k 2 states)
                        Just b ->
                          G.bindE
                            (checkBindCycle (IM.insert k 1 states) b)
                            (\next -> Right (IM.insert k 2 next))
                  prevParents = case scopeIndex previous of ScopeIndex _ (p : _) -> p; _ -> IM.empty
                  extendScopes (changed, parents) (n, v) =
                    if G.isGen (G.tag v)
                      then
                        let p = case G.binder v of Nothing -> n; Just b -> b
                            next = IM.insert n p parents
                         in seq next (True, next)
                      else (changed, parents)
                  scopeUpdate = L.foldlStrict extendScopes (False, prevParents) canonAdded
                  newScopes = case scopeUpdate of
                    (False, _) -> scopeIndex previous
                    (True, parents) -> Scope.indexScopesFromParents parents
                  dominatedBy bc cur =
                    if cur == bc
                      then True
                      else case nodeOf cur of
                        Nothing -> False
                        Just cn ->
                          if G.isGen (G.tag cn)
                            then case nodeOf bc of
                              Just bn -> G.isGen (G.tag bn) && Scope.scopeContains newScopes bc cur
                              Nothing -> False
                            else case G.binder cn of Nothing -> False; Just p -> dominatedBy bc p
                  validDomination (n, v) =
                    L.all
                      ( \c -> case nodeOf c of
                          Nothing -> False
                          Just cn -> case G.binder cn of Nothing -> False; Just bc -> dominatedBy bc n
                      )
                      (G.children (G.tag v))
                  structurallyContains target seen queue = case queue of
                    [] -> False
                    cur : rest ->
                      if cur == target
                        then True
                        else
                          if IS.member cur seen
                            then structurallyContains target seen rest
                            else case IM.lookup cur addedMap of
                              Nothing -> structurallyContains target (IS.insert cur seen) rest
                              Just cv ->
                                structurallyContains
                                  target
                                  (IS.insert cur seen)
                                  (L.append (G.children (G.tag cv)) rest)
                  validTypeBinder (n, v) = case G.binder v of
                    Nothing -> True
                    Just b -> case nodeOf b of
                      Nothing -> False
                      Just bn ->
                        if G.isGen (G.tag bn)
                          then True
                          else
                            IM.member b addedMap
                              && ( L.any (\c -> c == n) (G.children (G.tag bn))
                                     || structurallyContains n IS.empty (G.children (G.tag bn))
                                 )
                  kindOf state@(colours, kinds) k = case IM.lookup k addedMap of
                    Nothing -> G.bindE (G.validatedKindUsing True prevGraph k) (\kd -> Right (kd, state))
                    Just v -> case IM.lookup k colours of
                      Just 1 -> Left "infinite type (occurs check)"
                      Just 2 -> Right (IM.get k kinds, state)
                      _ ->
                        let started = (IM.insert k 1 colours, kinds)
                            finishKind kd (c2, k2) = Right (kd, (IM.insert k 2 c2, IM.insert k kd k2))
                         in case G.tag v of
                              GBot -> finishKind Star started
                              GBotK kd -> finishKind kd started
                              GTyCon _ kd -> finishKind kd started
                              GSkolem _ kd -> finishKind kd started
                              GGen child -> G.bindE (kindOf started child) (\(kd, st) -> finishKind kd st)
                              GArr a b ->
                                G.bindE
                                  (kindOf started a)
                                  ( \(ka, s1) ->
                                      G.bindE
                                        (kindOf s1 b)
                                        ( \(kb, s2) ->
                                            if G.equalKind ka Star && G.equalKind kb Star
                                              then finishKind Star s2
                                              else Left "function types require kind * arguments"
                                        )
                                  )
                              GCon _ cs ->
                                G.bindE
                                  ( G.foldE
                                      ( \st c ->
                                          G.bindE
                                            (kindOf st c)
                                            ( \(kd, s1) ->
                                                if G.equalKind kd Star then Right s1 else Left "legacy type constructor has a non-* argument"
                                            )
                                      )
                                      started
                                      cs
                                  )
                                  (finishKind Star)
                              GTyApp f a ->
                                G.bindE
                                  (kindOf started f)
                                  ( \(kf, s1) ->
                                      G.bindE
                                        (kindOf s1 a)
                                        ( \(ka, s2) ->
                                            G.bindE (G.applyKind kf ka) (\kd -> finishKind kd s2)
                                        )
                                  )
               in do
                    G.check
                      (L.not (L.any (\(_, v) -> G.equalMaybeInt (G.binder v) Nothing) canonAdded))
                      "graph must have one binding root"
                    G.check (L.all validBasic canonAdded) "continuation basic graph check failed"
                    G.foldE (\st (n, _) -> checkBindCycle st n) IM.empty canonAdded
                    G.check (L.all validDomination canonAdded) "continuation domination check failed"
                    G.check (L.all validTypeBinder canonAdded) "continuation type binder check failed"
                    G.foldE
                      (\st (n, _) -> G.bindE (kindOf st n) (\(_, next) -> Right next))
                      (IM.empty, IM.empty)
                      canonAdded
                    Right
                      ( L.foldlStrict
                          addNode
                          (mkSolver canonGraph (structuralParents previous) (bindingChildren previous) newScopes)
                          canonAdded
                      )

equalIntervals :: IntMap (Int, Int) -> IntMap (Int, Int) -> Bool
equalIntervals a b =
  IM.eqIntMap
    ( \p ->
        \q ->
          case p of
            (x, y) ->
              case q of
                (z, w) -> ((x == z) && (y == w))
    )
    a
    b

equalScopes :: ScopeIndex -> ScopeIndex -> Bool
equalScopes (ScopeIndex first left) (ScopeIndex second right) =
  (equalIntervals first second && L.eqList (IM.eqIntMap (\a -> \b -> (a == b))) left right)

-- Check both directions instead of constructing a second persistent index.
-- Ordered enumeration and root cardinalities preserve eqIntMap/eqIntSet's
-- observable checks, including malformed, empty and duplicate index entries.
ascending :: [Int] -> Bool
ascending keys =
  case keys of
    [] -> True
    first : rest -> ascendingAfter first rest

ascendingAfter :: Int -> [Int] -> Bool
ascendingAfter previous keys =
  case keys of
    [] -> True
    first : rest -> ((previous < first) && ascendingAfter first rest)

indexEntryAgrees :: Graph -> Bool -> (Int, IntSet) -> Bool
indexEntryAgrees current structural (target, sources) =
  let entries = IS.toList sources
   in ( (IS.size sources == L.length entries)
          && ( L.not (L.null entries)
                 && ( ascending entries
                        && L.all
                          ( \source ->
                              case IM.lookup source (G.nodes current) of
                                Nothing -> False
                                Just node ->
                                  if structural
                                    then L.any (\child -> (child == target)) (G.children (G.tag node))
                                    else case G.binder node of
                                      Nothing -> False
                                      Just parent -> (parent == target)
                          )
                          entries
                    )
             )
      )

indexAgrees :: Graph -> Bool -> IntMap IntSet -> Bool
indexAgrees current structural index =
  let entries = IM.toList index
   in ( (IM.size index == L.length entries)
          && (ascending (L.map L.fst entries) && L.all (indexEntryAgrees current structural) entries)
      )

nodeIndexed :: IntMap IntSet -> IntMap IntSet -> (Int, Node) -> Bool
nodeIndexed parents descendants (n, node) =
  ( L.all
      (\child -> IS.member n (IM.findWithDefault IS.empty child parents))
      (G.children (G.tag node))
      && ( case G.binder node of
             Nothing -> True
             Just parent -> IS.member n (IM.findWithDefault IS.empty parent descendants)
         )
  )

-- For distinct graph identities, membership of every required edge plus
-- equal cardinalities proves equality of the two finite edge sets. Audit
-- index ordering, recorded sizes and nonempty buckets before counting; this
-- retains the malformed-index checks without a second graph lookup per edge.
ascendingNodes :: [(Int, Node)] -> Bool
ascendingNodes entries =
  case entries of
    [] -> True
    (n, _) : rest -> ascendingNodesAfter n rest

ascendingNodesAfter :: Int -> [(Int, Node)] -> Bool
ascendingNodesAfter previous entries =
  case entries of
    [] -> True
    (n, _) : rest -> ((previous < n) && ascendingNodesAfter n rest)

indexCardinality :: IntMap IntSet -> Maybe Int
indexCardinality index =
  let entries = IM.toList index
   in if ((IM.size index == L.length entries) && ascending (L.map L.fst entries))
        then indexCardinalityFrom 0 entries
        else Nothing

indexCardinalityFrom :: Int -> [(Int, IntSet)] -> Maybe Int
indexCardinalityFrom total entries =
  case entries of
    [] -> Just total
    (_, sources) : rest ->
      let members = IS.toList sources
       in if ((IS.size sources == L.length members) && (L.not (L.null members) && ascending members))
            then
              let next = (total + IS.size sources)
               in seq next (indexCardinalityFrom next rest)
            else Nothing

distinctChildCount :: [Int] -> Int
distinctChildCount children =
  case children of
    [] -> 0
    [_] -> 1
    [a, b] -> if (a == b) then 1 else 2
    _ -> IS.size (IS.fromList children)

requiredCardinalities :: [(Int, Node)] -> (Int, Int)
requiredCardinalities entries =
  L.foldlStrict
    ( \(structural, binding) (_, node) ->
        let nextStructural = (structural + distinctChildCount (G.children (G.tag node)))
         in let nextBinding =
                  ( binding
                      + ( case G.binder node of
                            Nothing -> 0
                            Just _ -> 1
                        )
                  )
             in seq nextStructural (seq nextBinding (nextStructural, nextBinding))
    )
    (0, 0)
    entries

indicesAgree :: Graph -> IntMap IntSet -> IntMap IntSet -> Bool
-- Preserve the preceding audit for manually forged non-BST node maps.
indicesAgree current parents descendants =
  let entries = IM.toList (G.nodes current)
   in if L.not (ascendingNodes entries)
        then
          ( indexAgrees current True parents
              && ( indexAgrees current False descendants
                     && L.all (nodeIndexed parents descendants) entries
                 )
          )
        else case indexCardinality parents of
          Nothing -> False
          Just structural ->
            case indexCardinality descendants of
              Nothing -> False
              Just binding ->
                case requiredCardinalities entries of
                  (expectedStructural, expectedBinding) ->
                    ( (structural == expectedStructural)
                        && ( (binding == expectedBinding)
                               && L.all (nodeIndexed parents descendants) entries
                           )
                    )

-- The complete graph check in finish establishes a binding tree whose
-- Gen nodes form this ancestry forest. Validate the stored DFS intervals
-- against the exact original child/root order, and validate jump levels by
-- their defining recurrence. No expected interval/jump trees are allocated.
-- Exact map keys and recorded root sizes are checked, including forged maps.
equalScopeLevel :: IntMap Int -> IntMap Int -> Bool
equalScopeLevel previous next =
  IM.eqIntMap (\parent ancestor -> eqInt (IM.get parent previous) ancestor) previous next

equalScopeEntries :: IntMap Int -> [(Int, Int)] -> [(Int, Int)] -> Bool
equalScopeEntries previous =
  L.eqList
    (L.eqPair eqInt (\parent ancestor -> eqInt (IM.get parent previous) ancestor))

scopeLevelCount :: IntMap Int -> Int -> [IntMap Int] -> Bool
scopeLevelCount previous remaining levels =
  if (remaining == 0)
    then L.null levels
    else case levels of
      [] -> False
      next : rest ->
        (equalScopeLevel previous next && scopeLevelCount next (remaining - 1) rest)

scopeCheckedVisit :: IntMap [Int] -> IntMap (Int, Int) -> Int -> Int -> Int -> Int -> Maybe (Int, Int)
scopeCheckedVisit descendants intervals depth position deepest n =
  case IM.lookup n intervals of
    Nothing -> Nothing
    Just (start, end) ->
      if (start /= position)
        then Nothing
        else case scopeCheckedChildren
          descendants
          intervals
          (depth + 1)
          (position + 1)
          (L.max deepest depth)
          (IM.findWithDefault [] n descendants) of
          Nothing -> Nothing
          Just result@(actualEnd, _) -> if (actualEnd == end) then Just result else Nothing

scopeCheckedChildren ::
  IntMap [Int] ->
  IntMap (Int, Int) ->
  Int ->
  Int ->
  Int ->
  [Int] ->
  Maybe (Int, Int)
scopeCheckedChildren descendants intervals depth position deepest children =
  case children of
    [] -> Just (G.strictPair position deepest)
    child : rest ->
      case scopeCheckedVisit descendants intervals depth position deepest child of
        Nothing -> Nothing
        Just (next, height) -> scopeCheckedChildren descendants intervals depth next height rest

scopesAgreeValidated :: Graph -> ScopeIndex -> Bool
-- Preserve the general audit on a graph outside the validated Gen
-- forest precondition, including its existing failure behavior.
scopesAgreeValidated graph actual =
  case actual of
    ScopeIndex intervals levels ->
      let gens = L.filter (\(_, node) -> G.isGen (G.tag node)) (IM.toList (G.nodes graph))
       in let parents =
                L.map
                  ( \(n, node) ->
                      ( n,
                        case G.binder node of
                          Nothing -> n
                          Just parent -> G.resolve graph parent
                      )
                  )
                  gens
           in let names = L.map L.fst parents
               in let count = L.length parents
                   in if L.not (ascending names)
                        then equalScopes actual (indexScopes graph)
                        else case levels of
                          [] -> False
                          first : rest ->
                            if ( (IM.size first /= count)
                                   || L.not
                                     ( L.eqList
                                         (\(n, p) (m, q) -> ((n == m) && (p == q)))
                                         (IM.toList first)
                                         parents
                                     )
                               )
                              then False
                              else
                                if L.not (L.all (\(_, parent) -> IM.member parent first) parents)
                                  then equalScopes actual (indexScopes graph)
                                  else
                                    if ( (IM.size intervals /= count)
                                           || L.not (L.eqList eqInt (IM.keys intervals) names)
                                       )
                                      then False
                                      else
                                        let descendants =
                                              L.foldlStrict
                                                ( \table (n, parent) ->
                                                    if (n == parent)
                                                      then table
                                                      else
                                                        let previous = IM.findWithDefault [] parent table
                                                         in seq
                                                              previous
                                                              (IM.insert parent (n : previous) table)
                                                )
                                                IM.empty
                                                parents
                                         in let roots =
                                                  L.map
                                                    L.fst
                                                    (L.filter (\(n, parent) -> (n == parent)) parents)
                                             in case scopeCheckedChildren descendants intervals 0 0 0 roots of
                                                  Nothing -> False
                                                  Just (actualCount, depth) ->
                                                    ( (actualCount == count)
                                                        && scopeLevelCount first (scopeLevels depth - 1) rest
                                                    )

finish :: Solver -> Either String Graph
finish solver =
  G.bindE
    (G.validateGraph (graph solver))
    ( \ignored ->
        let current = graph solver
         in let parents = structuralParents solver
             in let descendants = bindingChildren solver
                 in if ( indicesAgree current parents descendants
                           && scopesAgreeValidated current (scopeIndex solver)
                       )
                      then Right current
                      else Left "incremental graph index disagrees with the graph"
    )

-- Normalization only changes flags on non-Gen nodes. It preserves every tag,
-- structural edge, binder, identity and alias, and leaves Gen flags unchanged.
-- These are exactly the facts checked by validateGraph and the reverse/scope
-- index audit in finish, so the checked result remains valid after normalization.
finishNormalized :: Solver -> Either String Solver
finishNormalized solver =
  G.bindE (finish solver) (\checked -> Right (withGraph (G.normalizeUsingChildren (Just (bindingChildren solver)) checked) solver))

-- Collect scope boundaries while inspecting each newly discovered node.
-- The identity has just been resolved, so a second alias lookup is redundant.
componentScopesVisit ::
  Solver ->
  IntSet ->
  IntSet ->
  [Int] ->
  Either String (IntSet, IntSet)
componentScopesVisit solver seen scopes pending =
  case pending of
    [] -> Right (seen, scopes)
    original : rest ->
      let currentGraph = graph solver
       in let n = G.resolve currentGraph original
           in if IS.member n seen
                then componentScopesVisit solver seen scopes rest
                else case IM.lookup n (G.nodes currentGraph) of
                  Nothing -> Left ("missing graph node " ++ showInt n)
                  Just node ->
                    let boundary = G.isGen (G.tag node)
                     in let connected =
                              if boundary
                                then rest
                                else
                                  L.append
                                    (G.children (G.tag node))
                                    ( L.append
                                        (L.maybeToList (G.binder node))
                                        ( L.append
                                            ( IS.toList
                                                (IM.findWithDefault IS.empty n (structuralParents solver))
                                            )
                                            ( L.append
                                                ( IS.toList
                                                    (IM.findWithDefault IS.empty n (bindingChildren solver))
                                                )
                                                rest
                                            )
                                        )
                                    )
                         in componentScopesVisit
                              solver
                              (IS.insert n seen)
                              (if boundary then IS.insert n scopes else scopes)
                              connected

-- Prepared solver graphs keep canonical live fields; callers resolve only
-- incoming external equation identities before entering this traversal.
-- Keep the nodes already read while discovering a canonical component.
-- The projection uses this same immutable view, including scope ancestors.
componentCanonicalNodesVisit ::
  Solver ->
  IntMap Node ->
  IntSet ->
  [Int] ->
  Either String (IntMap Node, IntSet)
componentCanonicalNodesVisit solver seen scopes pending =
  case pending of
    [] -> Right (seen, scopes)
    original : rest ->
      let currentGraph = graph solver
       in let n = original
           in if IM.member n seen
                then componentCanonicalNodesVisit solver seen scopes rest
                else case IM.lookup n (G.nodes currentGraph) of
                  Nothing -> Left ("missing graph node " ++ showInt n)
                  Just node ->
                    let boundary = G.isGen (G.tag node)
                     in let connected =
                              if boundary
                                then rest
                                else
                                  L.append
                                    (G.children (G.tag node))
                                    ( L.append
                                        (L.maybeToList (G.binder node))
                                        ( L.append
                                            ( IS.toList
                                                (IM.findWithDefault IS.empty n (structuralParents solver))
                                            )
                                            ( L.append
                                                ( IS.toList
                                                    (IM.findWithDefault IS.empty n (bindingChildren solver))
                                                )
                                                rest
                                            )
                                        )
                                    )
                         in componentCanonicalNodesVisit
                              solver
                              (IM.insert n node seen)
                              (if boundary then IS.insert n scopes else scopes)
                              connected

componentVisit :: Solver -> IntSet -> [Int] -> Either String IntSet
componentVisit solver seen pending =
  G.bindE
    (componentScopesVisit solver seen IS.empty pending)
    (\(connected, scopes) -> Right connected)

component :: Solver -> [Int] -> Either String IntSet
component solver starts = componentVisit solver IS.empty starts

componentScopes :: Solver -> [Int] -> Either String (IntSet, IntSet)
componentScopes solver starts = componentScopesVisit solver IS.empty IS.empty starts

-- The ordered component set already stores subtree cardinalities. Its ranks
-- and selection are the two inverse compact renamings; avoid constructing two
-- more persistent maps for every local unification. Identities remain Int.
rankIdentity :: forall a. Int -> Int -> Rank.MapIndex a -> Int
rankIdentity wanted offset tree =
  case Rank.mapRank wanted offset tree of
    Nothing -> panic "map key not found"
    Just position -> position

rankSetIdentity :: Int -> Rank.SetIndex -> Int
rankSetIdentity wanted tree =
  case Rank.setRank wanted tree of
    Nothing -> panic "map key not found"
    Just position -> position

compactIdentity :: Graph -> IntSet -> Int -> Int
compactIdentity graph selected original =
  rankSetIdentity (G.resolve graph original) (Rank.indexSet selected)

projectedBinder :: Graph -> IntSet -> IntMap (Maybe Int) -> Int -> Node -> Maybe Int
projectedBinder graph forward scopes n node =
  G.mapMaybeInt
    (compactIdentity graph forward)
    (if G.isGen (G.tag node) then IM.get n scopes else G.binder node)

localNode :: Graph -> IntSet -> IntMap (Maybe Int) -> IntMap Int -> Int -> Node -> Node
localNode graph forward scopes stubs n node =
  G.mkNode
    ( case IM.lookup n stubs of
        Just stub -> GGen stub
        Nothing -> G.mapTag (compactIdentity graph forward) (G.tag node)
    )
    (projectedBinder graph forward scopes n node)
    (G.flag node)

-- The originals enumerate the selected set in ascending order. Their
-- compact identities are consecutive positions; field identities still pass
-- through the alias-resolving rank lookup in localNode.
projectNodes ::
  Graph ->
  IntSet ->
  IntMap (Maybe Int) ->
  IntMap Int ->
  Int ->
  [(Int, Node)] ->
  [(Int, Node)]
projectNodes graph selected scopes stubs position originals =
  case originals of
    [] -> []
    (n, node) : rest ->
      (position, localNode graph selected scopes stubs n node) : projectNodes graph selected scopes stubs (position + 1) rest

compactCanonical :: IntSet -> Int -> Int
compactCanonical selected identity = rankSetIdentity identity (Rank.indexSet selected)

localCanonicalNode :: Rank.MapIndex Node -> IntMap (Maybe Int) -> IntMap Int -> Int -> Node -> Node
localCanonicalNode forward scopes stubs n node =
  G.mkNode
    ( case IM.lookup n stubs of
        Just stub -> GGen stub
        Nothing -> G.mapTag (\n -> rankIdentity n 0 forward) (G.tag node)
    )
    ( G.mapMaybeInt
        (\n -> rankIdentity n 0 forward)
        (if G.isGen (G.tag node) then IM.get n scopes else G.binder node)
    )
    (G.flag node)

projectCanonicalNodes ::
  Rank.MapIndex Node ->
  IntMap (Maybe Int) ->
  IntMap Int ->
  Int ->
  [(Int, Node)] ->
  [(Int, Node)]
projectCanonicalNodes selected scopes stubs position originals =
  case originals of
    [] -> []
    (n, node) : rest ->
      (position, localCanonicalNode selected scopes stubs n node) : projectCanonicalNodes selected scopes stubs (position + 1) rest

matchesNode :: IntMap Node -> Int -> Node -> Bool
matchesNode table n node =
  case IM.lookup n table of
    Nothing -> False
    Just other -> G.equalNode node other

selectIdentity :: forall a. Int -> Rank.MapIndex a -> Either String Int
selectIdentity position tree =
  case Rank.mapSelect position tree of
    Nothing -> Left "scope placeholder escaped local unification"
    Just key -> Right key

originalIdentity :: IntSet -> Int -> Either String Int
originalIdentity selected n =
  case Rank.setSelect n (Rank.indexSet selected) of
    Nothing -> Left "scope placeholder escaped local unification"
    Just key -> Right key

traverseTag :: (Int -> Either String Int) -> GTag -> Either String GTag
traverseTag action t =
  case t of
    GArr a b -> G.bindE (action a) (\x -> G.bindE (action b) (\y -> Right (GArr x y)))
    GCon c ns -> G.bindE (G.mapE action ns) (\xs -> Right (GCon c xs))
    GGen n -> G.bindE (action n) (\x -> Right (GGen x))
    GTyApp a b -> G.bindE (action a) (\x -> G.bindE (action b) (\y -> Right (GTyApp x y)))
    _ -> Right t

restoreNode :: Graph -> Graph -> IntSet -> (Int, Node) -> Either String (Int, Node)
restoreNode old withAliases backward (n, node) =
  G.bindE
    (originalIdentity backward n)
    ( \original ->
        restoreKnownUsing
          withAliases
          (originalIdentity backward)
          original
          (G.nodeAt old original)
          node
    )

restoreKnownNode ::
  forall a.
  Graph ->
  Rank.MapIndex a ->
  Int ->
  Node ->
  Node ->
  Either String (Int, Node)
restoreKnownNode withAliases backward original previous node =
  restoreKnownUsing withAliases (\n -> selectIdentity n backward) original previous node

restoreKnownUsing ::
  Graph ->
  (Int -> Either String Int) ->
  Int ->
  Node ->
  Node ->
  Either String (Int, Node)
restoreKnownUsing withAliases restore original previous node =
  G.bindE
    ( case G.tag previous of
        GGen root -> Right (GGen (G.resolve withAliases root))
        _ -> traverseTag restore (G.tag node)
    )
    ( \restoredTag ->
        G.bindE
          ( if G.isGen (G.tag previous)
              then Right (G.binder previous)
              else case G.binder node of
                Nothing -> Right Nothing
                Just b -> G.bindE (restore b) (\parent -> Right (Just parent))
          )
          ( \restoredBinder ->
              Right (original, G.mkNode restoredTag restoredBinder (G.flag node))
          )
    )

-- Both lists are ascending and distinct. Local keys are positions in originals;
-- skip deleted positions and reuse the saved identity and original node. Field
-- identities still use the checked inverse, and Gen roots still resolve aliases.
restoreProjectedNodes ::
  forall a.
  Graph ->
  Rank.MapIndex a ->
  Int ->
  [(Int, Node)] ->
  [(Int, Node)] ->
  Either String [(Int, Node)]
restoreProjectedNodes withAliases backward position originals solved =
  case solved of
    [] -> Right []
    (n, node) : remaining ->
      case originals of
        [] -> Left "scope placeholder escaped local unification"
        (original, previous) : rest ->
          if (n < position)
            then Left "scope placeholder escaped local unification"
            else
              if (n > position)
                then restoreProjectedNodes withAliases backward (position + 1) rest solved
                else
                  G.bindE
                    (restoreKnownNode withAliases backward original previous node)
                    ( \restored ->
                        G.bindE
                          ( restoreProjectedNodes
                              withAliases
                              backward
                              (position + 1)
                              rest
                              remaining
                          )
                          (\following -> Right (restored : following))
                    )

restoreAliases :: forall a. Rank.MapIndex a -> (Int, Int) -> Either String (Int, Int)
restoreAliases backward (a, b) =
  G.bindE
    (selectIdentity a backward)
    (\left -> G.bindE (selectIdentity b backward) (\right -> Right (left, right)))

checkPreservedScope ::
  Graph ->
  Graph ->
  Rank.MapIndex Node ->
  IntMap (Maybe Int) ->
  (Int, Node) ->
  Either String ()
checkPreservedScope original solved forward scopes (n, node) =
  if L.not (G.isGen (G.tag node))
    then Right ()
    else case IM.lookup (rankIdentity (G.resolve original n) 0 forward) (G.nodes solved) of
      Nothing -> Left "local unification changed a generalization scope"
      Just next ->
        let projected =
              G.mapMaybeInt
                (\identity -> rankIdentity (G.resolve original identity) 0 forward)
                (IM.get n scopes)
         in G.check
              ( G.equalMaybeInt (G.binder next) projected
                  && G.equalFlag (G.flag next) (G.flag node)
              )
              "local unification changed a generalization scope"

-- Both lists enumerate distinct identities in ascending order. Compare them
-- once, rather than building a temporary map and doing three lookup passes.
-- The three result lists retain the original removal/insertion order.
projectionChanges ::
  [(Int, Node)] ->
  [(Int, Node)] ->
  ([(Int, Node)], [(Int, Node)], [Int])
projectionChanges before after =
  case before of
    [] -> ([], after, [])
    (n, v) : rest ->
      case after of
        [] -> (before, [], L.map L.fst before)
        (m, w) : tail ->
          if (n < m)
            then case projectionChanges rest after of
              (removed, changed, deleted) ->
                ((n, v) : removed, changed, n : deleted)
            else
              if (n > m)
                then case projectionChanges before tail of
                  (removed, changed, deleted) ->
                    (removed, (m, w) : changed, deleted)
                else
                  if G.equalNode v w
                    then projectionChanges rest tail
                    else case projectionChanges rest tail of
                      (removed, changed, deleted) ->
                        ((n, v) : removed, (m, w) : changed, deleted)

-- Only changed edges affect reverse indices. Common children and unchanged
-- binders retain their existing entries, including when only a flag changes.
missingChildren :: [Int] -> [Int] -> [Int]
missingChildren before after =
  if (L.length after <= 8)
    then L.filter (\n -> L.not (L.elem eqInt n after)) before
    else
      let present = IS.fromList after
       in L.filter (\n -> L.not (IS.member n present)) before

patchNodeEdges :: Int -> Node -> Node -> Solver -> Solver
patchNodeEdges n old next solver =
  let before = G.children (G.tag old)
   in let after = G.children (G.tag next)
       in let sameChildren = L.eqList eqInt before after
           in let sameBinder = G.equalMaybeInt (G.binder old) (G.binder next)
               in if (sameChildren && sameBinder)
                    then solver
                    else
                      let parents =
                            if sameChildren
                              then structuralParents solver
                              else
                                L.foldlStrict
                                  (\index -> \child -> insertIndex child n index)
                                  ( L.foldlStrict
                                      (\index -> \child -> removeIndex child n index)
                                      (structuralParents solver)
                                      (missingChildren before after)
                                  )
                                  (missingChildren after before)
                       in let descendants =
                                if sameBinder
                                  then bindingChildren solver
                                  else
                                    let removed =
                                          case G.binder old of
                                            Nothing -> bindingChildren solver
                                            Just parent -> removeIndex parent n (bindingChildren solver)
                                     in case G.binder next of
                                          Nothing -> removed
                                          Just parent -> insertIndex parent n removed
                           in mkSolver (graph solver) parents descendants (scopeIndex solver)

patchIndexedNodes :: Solver -> [(Int, Node)] -> [(Int, Node)] -> Solver
patchIndexedNodes solver before after =
  case before of
    [] -> L.foldlStrict addNode solver after
    (n, v) : rest ->
      case after of
        [] -> L.foldlStrict removeNode solver before
        (m, w) : tail ->
          if (n < m)
            then patchIndexedNodes (removeNode solver (n, v)) rest after
            else
              if (n > m)
                then patchIndexedNodes (addNode solver (m, w)) before tail
                else patchIndexedNodes (patchNodeEdges n v w solver) rest tail

restoreProjection ::
  Solver ->
  [(Int, Node)] ->
  Rank.MapIndex Node ->
  Int ->
  Graph ->
  Either String Solver
-- Compact identities and their inverse both preserve ascending order.
restoreProjection solver originals backward count solved =
  G.bindE
    (G.mapE (restoreAliases backward) (IM.toList (G.links solved)))
    ( \aliases ->
        let originalGraph = graph solver
         in let withAliases =
                  G.mkGraph
                    (G.nodes originalGraph)
                    (IM.union (IM.fromDistinctAscList aliases) (G.links originalGraph))
                    (G.nextId originalGraph)
             in G.bindE
                  ( restoreProjectedNodes
                      withAliases
                      backward
                      0
                      originals
                      ( L.filter
                          ( \entry ->
                              case entry of
                                (n, v) -> (n < count)
                          )
                          (IM.toList (G.nodes solved))
                      )
                  )
                  ( \restored ->
                      case projectionChanges originals restored of
                        (removedNodes, changedNodes, deleted) ->
                          let retained =
                                L.foldlStrict (\ns -> \n -> IM.delete n ns) (G.nodes originalGraph) deleted
                           in let updated =
                                    L.foldlStrict
                                      ( \ns ->
                                          \entry ->
                                            case entry of
                                              (n, v) -> G.insertNodeMap n v ns
                                      )
                                      retained
                                      changedNodes
                               in let patched = G.mkGraph updated (G.links withAliases) (G.nextId originalGraph)
                                   in let indexed = patchIndexedNodes solver removedNodes changedNodes
                                       in Right (withGraph patched indexed)
                  )
    )

unifyDistinct :: [(Int, Int)] -> Solver -> Either String Solver
-- Original positions precede the fresh placeholder positions.
unifyDistinct = unifyDistinctUsing False

unifyDistinctUsing :: Bool -> [(Int, Int)] -> Solver -> Either String Solver
unifyDistinctUsing pretty equations solver =
  G.bindE
    ( componentCanonicalNodesVisit
        solver
        IM.empty
        IS.empty
        (L.map (G.resolve (graph solver)) (L.concatMap G.equationNodes equations))
    )
    ( \(connected, boundaries) ->
        let old = graph solver
         in let scopes = projectScopes (scopeIndex solver) boundaries
             in let selected =
                      L.foldlStrict
                        ( \found n ->
                            if IM.member n found then found else IM.insert n (IM.get n (G.nodes old)) found
                        )
                        connected
                        (IM.keys scopes)
                 in case unifyDenseIdentitiesUsing pretty equations solver scopes selected of
                      Right result -> Right result
                      Left _ -> unifyCompactIdentitiesUsing pretty equations solver old scopes selected
    )

unifyCompactIdentities :: [(Int, Int)] -> Solver -> Graph -> IntMap (Maybe Int) -> IntMap Node -> Either String Solver
unifyCompactIdentities = unifyCompactIdentitiesUsing False

unifyCompactIdentitiesUsing :: Bool -> [(Int, Int)] -> Solver -> Graph -> IntMap (Maybe Int) -> IntMap Node -> Either String Solver
unifyCompactIdentitiesUsing pretty equations solver old scopes selected =
  let originals = IM.toList selected
   in let count = L.length originals
       in let forward =
                Rank.indexMap selected
           in let backward = forward
               in let compact = \n -> rankIdentity (G.resolve old n) 0 forward
                   in let hiddenRoots =
                            L.filter
                              ( \entry ->
                                  case entry of
                                    (n, v) ->
                                      case G.tag v of
                                        GGen root -> L.not (IM.member root selected)
                                        _ -> False
                              )
                              originals
                       in let stubIds = L.range count ((count + L.length hiddenRoots) - 1)
                           in let stubs =
                                    IM.fromDistinctAscList
                                      ( L.zip
                                          ( L.map
                                              ( \entry ->
                                                  case entry of
                                                    (n, v) -> n
                                              )
                                              hiddenRoots
                                          )
                                          stubIds
                                      )
                               in let existing = projectCanonicalNodes forward scopes stubs 0 originals
                                   in let placeholders =
                                            L.map
                                              ( \entry ->
                                                  case entry of
                                                    (original, stub) ->
                                                      (stub, G.mkNode GBot (Just (rankIdentity original 0 forward)) Flexible)
                                              )
                                              (IM.toList stubs)
                                       in let local =
                                                G.mkGraph
                                                  (G.nodesFromDistinctAscList (L.append existing placeholders))
                                                  IM.empty
                                                  (count + L.length hiddenRoots)
                                           in G.bindE
                                                ( (if pretty then G.unifyRawPretty else G.unifyRaw)
                                                    ( L.map
                                                        ( \entry ->
                                                            case entry of
                                                              (a, b) -> (compact a, compact b)
                                                        )
                                                        equations
                                                    )
                                                    local
                                                )
                                                ( \solved ->
                                                    G.bindE
                                                      ( G.mapE_
                                                          ( \stub ->
                                                              G.check
                                                                ( matchesNode (G.nodes solved) stub (G.nodeAt local stub)
                                                                    && (G.resolve solved stub == stub)
                                                                )
                                                                "local unification changed a hidden scope root"
                                                          )
                                                          (IM.elems stubs)
                                                      )
                                                      ( \checkedStubs ->
                                                          G.bindE
                                                            (G.mapE_ (checkPreservedScope old solved forward scopes) originals)
                                                            ( \checkedScopes ->
                                                                restoreProjection solver originals backward count solved
                                                            )
                                                      )
                                                )

-- Keep original identities when the selected graph is already dense. Only
-- scope rows need edits; all other nodes retain their fields. A decline runs
-- the existing compact projection, including its error order.
unifyDenseIdentities :: [(Int, Int)] -> Solver -> IntMap (Maybe Int) -> IntMap Node -> Either String Solver
unifyDenseIdentities = unifyDenseIdentitiesUsing False

unifyDenseIdentitiesUsing :: Bool -> [(Int, Int)] -> Solver -> IntMap (Maybe Int) -> IntMap Node -> Either String Solver
unifyDenseIdentitiesUsing pretty equations solver scopes selected = do
  let old = graph solver; count = IM.size selected
  _ <- G.check (count >= 64) "small local component"
  low <- case IM.lookupMin selected of Nothing -> Left "empty local component"; Just (n, _) -> Right n
  high <- case IM.lookupMax selected of Nothing -> Left "empty local component"; Just (n, _) -> Right n
  _ <-
    G.check
      ( high
          - low
          >= 0
          && high
          - low
          <= 4
          * count
          && high
          <= 9223372036854775807
          - IM.size scopes
          - 1
      )
      "sparse local component"
  let hidden = L.filter (\n -> L.not (IM.member (G.genRoot old n) selected)) (IM.keys scopes)
      firstStub = high + 1
      stubs = IM.fromDistinctAscList (L.zip hidden (L.range firstStub (firstStub + L.length hidden - 1)))
      setScope nodes n parent =
        let oldScope = G.nodeAt old n; root = IM.findWithDefault (G.genRoot old n) n stubs
         in G.insertNodeMap n (G.mkNode (GGen root) parent (G.flag oldScope)) nodes
      existing = IM.foldlWithKey setScope selected scopes
      placeholders =
        IM.foldlWithKey
          (\ns n stub -> G.insertNodeMap stub (G.mkNode GBot (Just n) Flexible) ns)
          IM.empty
          stubs
      local = G.mkGraph (IM.union existing placeholders) IM.empty (firstStub + L.length hidden)
  let canonical = L.map (\(a, b) -> (G.resolve old a, G.resolve old b)) equations
  solved <- (if pretty then G.unifyRawPretty else G.unifyRaw) canonical local
  _ <-
    G.mapE_
      ( \stub ->
          G.check
            ( matchesNode (G.nodes solved) stub (G.nodeAt local stub)
                && G.resolve solved stub
                == stub
            )
            "local unification changed a hidden scope root"
      )
      (IM.elems stubs)
  _ <-
    G.mapE_
      ( \(n, parent) -> case IM.lookup n (G.nodes solved) of
          Nothing -> Left "local unification changed a generalization scope"
          Just v ->
            G.check
              ( G.equalMaybeInt (G.binder v) parent
                  && G.equalFlag (G.flag v) (G.flag (G.nodeAt old n))
              )
              "local unification changed a generalization scope"
      )
      (IM.toList scopes)
  _ <-
    G.mapE_
      ( \(a, b) ->
          G.check
            (a < firstStub && b < firstStub)
            "scope placeholder escaped local unification"
      )
      (IM.toList (G.links solved))
  let aliases = IM.union (G.links solved) (G.links old)
      withAliases = G.mkGraph (G.nodes old) aliases (G.nextId old)
      restore entry@(n, v) = case IM.lookup n scopes of
        Nothing -> entry
        Just _ ->
          let previous = G.nodeAt old n
           in (n, G.mkNode (GGen (G.resolve withAliases (G.genRoot old n))) (G.binder previous) (G.flag v))
      restored = L.map restore (L.takeWhile (\entry -> L.fst entry < firstStub) (IM.toList (G.nodes solved)))
  case projectionChanges (IM.toList selected) restored of
    (removed, changed, deleted) ->
      let retained = L.foldlStrict (\nodes n -> IM.delete n nodes) (G.nodes old) deleted
          updated = L.foldlStrict (\nodes (n, v) -> G.insertNodeMap n v nodes) retained changed
          next = G.mkGraph updated aliases (G.nextId old)
       in Right (withGraph next (patchIndexedNodes solver removed changed))

solverUnify :: [(Int, Int)] -> Solver -> Either String Solver
solverUnify = solverUnifyUsing False

solverUnifyPretty :: [(Int, Int)] -> Solver -> Either String Solver
solverUnifyPretty = solverUnifyUsing True

solverUnifyUsing :: Bool -> [(Int, Int)] -> Solver -> Either String Solver
solverUnifyUsing = unifyEquationsWith unifyDistinctUsing

-- A validated file graph has the same prerequisites as an expansion with
-- an empty fresh fragment. Its equations can touch several type components,
-- but every change still starts at a quotient class. Keep the old Gen tree
-- and let the local rebinder update the touched nodes and reverse edges.
-- Failed attempts replay the ordered component projection for diagnostics.
unifyFileEquations :: Bool -> [(Int, Int)] -> Solver -> Either String Solver
unifyFileEquations = unifyEquationsWith unifyFileTypes

unifyFileTypes :: Bool -> [(Int, Int)] -> Solver -> Either String Solver
unifyFileTypes pretty pending solver =
  let old = graph solver
      isType n = L.not (G.isGen (G.tag (G.nodeAtRepresentative old n n)))
      local = solveLocalExpansionDemandUsing pretty CompareSurvivors True (scopeContains (scopeIndex solver)) False pending solver old []
      ordinary = unifyDistinctUsing pretty pending solver
   in if L.all (\(a, b) -> isType a && isType b) pending
        then case local of
          Right (LocalSolved solved) -> Right solved
          _ -> ordinary
        else ordinary

expandArrowInSolver :: Int -> Solver -> Maybe Solver
expandArrowInSolver rawId solver =
  let old = graph solver
      identity = G.resolve old rawId
   in case IM.lookup identity (G.nodes old) of
        Nothing -> Nothing
        Just oldNode ->
          case G.expandArrowNode identity old of
            Nothing -> Nothing
            Just (nextGraph, updatedArr, addedNodes) ->
              let patched = patchIndexedNodes solver [(identity, oldNode)] [updatedArr]
                  indexed = L.foldlStrict addNode patched addedNodes
               in Just (withGraph nextGraph indexed)

expandArrowsInSolverVisit :: [Int] -> Solver -> Bool -> Maybe Solver
expandArrowsInSolverVisit pending current changed =
  case pending of
    [] -> if changed then Just current else Nothing
    rawId : rest ->
      case expandArrowInSolver rawId current of
        Nothing -> expandArrowsInSolverVisit rest current changed
        Just nextSolver -> seq nextSolver (expandArrowsInSolverVisit rest nextSolver True)

expandArrowsInSolver :: [Int] -> Solver -> Maybe Solver
expandArrowsInSolver arrIds solver = expandArrowsInSolverVisit arrIds solver False

reverseOnto :: forall a. [a] -> [a] -> [a]
reverseOnto acc items =
  case items of
    [] -> acc
    first : rest -> reverseOnto (first : acc) rest

replaceExpandedFreshMapVisit :: IntMap Node -> [(Int, Node)] -> [(Int, Node)] -> [(Int, Node)]
replaceExpandedFreshMapVisit replacements acc entries =
  case entries of
    [] -> acc
    entry@(n, _) : rest ->
      let item = case IM.lookup n replacements of
            Nothing -> entry
            Just replacement -> (n, replacement)
       in seq item (replaceExpandedFreshMapVisit replacements (item : acc) rest)

replaceExpandedFreshMap :: IntMap Node -> [(Int, Node)] -> [(Int, Node)] -> [(Int, Node)]
replaceExpandedFreshMap replacements extra entries =
  reverseOnto extra (replaceExpandedFreshMapVisit replacements [] entries)

expandArrowsInFreshVisit ::
  [Int] ->
  Graph ->
  IntMap Node ->
  [(Int, Node)] ->
  Bool ->
  [(Int, Node)] ->
  Maybe (Graph, [(Int, Node)])
expandArrowsInFreshVisit pending currentGraph replaced revAdded changed currentFresh =
  case pending of
    [] ->
      if changed
        then Just (currentGraph, replaceExpandedFreshMap replaced (reverseOnto [] revAdded) currentFresh)
        else Nothing
    rawId : rest ->
      case G.expandArrowNode rawId currentGraph of
        Nothing -> expandArrowsInFreshVisit rest currentGraph replaced revAdded changed currentFresh
        Just (nextG, (arrId, newArrNode), addedNodes) ->
          let nextReplaced = IM.insert arrId newArrNode replaced
              nextRevAdded = reverseOnto revAdded addedNodes
           in seq
                (G.strictGraph nextG)
                ( seq
                    (G.forceIntMap nextReplaced)
                    (seq nextRevAdded (expandArrowsInFreshVisit rest nextG nextReplaced nextRevAdded True currentFresh))
                )

expandArrowsInFresh :: [Int] -> Graph -> [(Int, Node)] -> Maybe (Graph, [(Int, Node)])
expandArrowsInFresh arrIds currentGraph currentFresh =
  expandArrowsInFreshVisit arrIds currentGraph IM.empty [] False currentFresh

partitionArrowIds :: Int -> [Int] -> [Int] -> [Int] -> ([Int], [Int])
partitionArrowIds first oldAcc freshAcc items =
  case items of
    [] -> (reverseOnto [] oldAcc, reverseOnto [] freshAcc)
    arrId : rest ->
      if arrId < first
        then partitionArrowIds first (arrId : oldAcc) freshAcc rest
        else partitionArrowIds first oldAcc (arrId : freshAcc) rest

unifyEquationsWith ::
  (Bool -> [(Int, Int)] -> Solver -> Either String Solver) ->
  Bool ->
  [(Int, Int)] ->
  Solver ->
  Either String Solver
unifyEquationsWith distinct pretty equations solver =
  let old = graph solver
   in let canonical =
            L.map
              ( \entry ->
                  case entry of
                    (a, b) -> (G.resolve old a, G.resolve old b)
              )
              equations
       in G.bindE
            ( G.mapE_
                (\n -> G.check (IM.member n (G.nodes old)) ("missing graph node " ++ showInt n))
                (L.concatMap G.equationNodes canonical)
            )
            ( \checked ->
                let pending =
                      L.filter
                        ( \entry ->
                            case entry of
                              (a, b) -> L.not (a == b)
                        )
                        canonical
                 in case pending of
                      [] -> Right solver
                      _ ->
                        case unifyEquationsBatch distinct pretty pending False solver of
                          Right solved -> Right solved
                          Left (usedBatch, message) ->
                            if usedBatch
                              then unifyEquationsWithSingle distinct pretty pending solver
                              else Left message
            )

unifyEquationsBatch ::
  (Bool -> [(Int, Int)] -> Solver -> Either String Solver) ->
  Bool ->
  [(Int, Int)] ->
  Bool ->
  Solver ->
  Either (Bool, String) Solver
unifyEquationsBatch distinct pretty pending usedBatch solver =
  case distinct pretty pending solver of
    Right solved -> Right solved
    Left message ->
      let old = graph solver
       in case G.findArrowAppConflicts old pending of
            [] -> Left (usedBatch, message)
            [singleId] ->
              if usedBatch && L.not (G.canSupplyArrowSteps old 1)
                then Left (True, message)
                else case expandArrowInSolver singleId solver of
                  Nothing -> Left (usedBatch, message)
                  Just expandedSolver ->
                    unifyEquationsBatch distinct pretty pending usedBatch expandedSolver
            firstId : moreIds ->
              let batch = firstId : moreIds
               in if G.canSupplyArrowBatch old batch
                    then case expandArrowsInSolver batch solver of
                      Nothing -> Left (usedBatch, message)
                      Just expandedSolver ->
                        unifyEquationsBatch distinct pretty pending True expandedSolver
                    else
                      if usedBatch && L.not (G.canSupplyArrowSteps old 1)
                        then Left (True, message)
                        else case expandArrowInSolver firstId solver of
                          Nothing -> Left (usedBatch, message)
                          Just expandedSolver ->
                            unifyEquationsBatch distinct pretty pending usedBatch expandedSolver

unifyEquationsWithSingle ::
  (Bool -> [(Int, Int)] -> Solver -> Either String Solver) ->
  Bool ->
  [(Int, Int)] ->
  Solver ->
  Either String Solver
unifyEquationsWithSingle distinct pretty pending solver =
  case distinct pretty pending solver of
    Right solved -> Right solved
    Left message ->
      case G.findArrowAppConflicts (graph solver) pending of
        [] -> Left message
        firstId : _ ->
          case expandArrowInSolver firstId solver of
            Nothing -> Left message
            Just expandedSolver ->
              unifyEquationsWithSingle distinct pretty pending expandedSolver

unify :: [(Int, Int)] -> Solver -> Either String Solver
unify equations solver = solverUnify equations solver

expanded ::
  Int ->
  Int ->
  Solver ->
  Either String (Int, IntMap Int, [(Int, Int)], Solver)
expanded source target solver =
  let old = graph solver
   in case IM.lookup (G.resolve old source) (G.nodes old) of
        Nothing -> Left "missing instance source"
        Just sourceNode ->
          if L.not (G.isGen (G.tag sourceNode))
            then Left "instance source must be a gen node"
            else case IM.lookup (G.resolve old target) (G.nodes old) of
              Nothing -> Left "missing instance target"
              Just targetNode ->
                case G.binder targetNode of
                  Nothing -> Left "instance target has no binder"
                  Just destination ->
                    G.bindE
                      ( G.expandWithScopes
                          (scopeIntervals (scopeIndex solver))
                          source
                          destination
                          old
                      )
                      ( \answer ->
                          case answer of
                            ((root, copies, frontier), next) ->
                              let fresh = allocatedNodes (G.nextId old) (G.nextId next) (G.nodes next)
                               in Right
                                    (root, copies, frontier, L.foldlStrict addNode (withGraph next solver) fresh)
                      )

-- Expansion only allocates within this interval. Lookups preserve ascending
-- identity order and skip gaps without traversing the pre-existing graph.
allocatedNodes :: Int -> Int -> IntMap Node -> [(Int, Node)]
allocatedNodes first stop nodes =
  if (first >= stop)
    then []
    else case IM.lookup first nodes of
      Nothing -> allocatedNodes (first + 1) stop nodes
      Just node -> (first, node) : allocatedNodes (first + 1) stop nodes

projectField :: Int -> Int -> Solver -> Either String (IntMap Int, Solver)
projectField source destination solver =
  projectFieldUsing G.materializeField source destination solver

projectFieldUsing ::
  (Int -> Int -> Graph -> Either String (IntMap Int, Graph)) ->
  Int ->
  Int ->
  Solver ->
  Either String (IntMap Int, Solver)
projectFieldUsing materialize source destination solver =
  let old = graph solver; target = G.resolve old destination
   in G.bindE
        (materialize source target old)
        ( \(copies, next) ->
            let fresh = allocatedNodes (G.nextId old) (G.nextId next) (G.nodes next)
                indexed =
                  L.foldlStrict
                    addNode
                    (removeNode solver (target, G.nodeAt old target))
                    ((target, G.nodeAt next target) : fresh)
             in Right (copies, withGraph next indexed)
        )

-- Classify the sealed descriptors against ONE immutable incoming graph.
-- No branch-body edge, copy, or later argument can reopen this decision.
projectCaseFields :: [(Int, Int)] -> Solver -> Either String Solver
projectCaseFields fields solver =
  let current = graph solver
   in G.bindE
        ( G.mapE
            ( \(source, destination) ->
                G.bindE
                  (G.require current destination)
                  ( \proxy ->
                      G.bindE
                        ( G.check
                            ( case G.tag proxy of
                                GGen root ->
                                  G.resolve current root
                                    == G.resolve current source
                                    && L.not (G.underBinder current source destination)
                                _ -> False
                            )
                            "pattern projection requires its original external-root proxy"
                        )
                        ( \checked ->
                            G.bindE
                              (G.knownFieldInterface current source)
                              (\eligible -> Right (if eligible then Just (source, destination) else Nothing))
                        )
                  )
            )
            fields
        )
        ( \classified ->
            case L.catMaybes classified of
              [] -> Right solver
              selected ->
                G.bindE
                  ( G.foldE
                      ( \state (source, destination) ->
                          G.bindE
                            (projectFieldUsing G.materializeFieldIn source destination state)
                            (\answer -> Right (L.snd answer))
                      )
                      solver
                      selected
                  )
                  (\result -> G.bindE (finish result) (\checked -> Right result))
        )

instantiate :: Int -> Int -> Solver -> Either String Solver
instantiate source target solver =
  G.bindE
    (expanded source target solver)
    ( \answer ->
        case answer of
          (root, copies, frontier, next) ->
            solverUnify (L.append frontier [(root, target)]) next
    )

-- Generated expansions already have their ascending rows. Delay adding
-- reverse edges until the surviving nodes are known. An old node cannot
-- point into this fresh range. Fresh structural parents are all inside
-- that range, and the one proxy guard on binding children needs only the
-- set of binder keys. Public graft operations receive fully indexed input.
data GraftIndex = IndexedGraft | PendingGraft [(Int, Node)] IntSet

graftRows :: GraftIndex -> Int -> Graph -> [(Int, Node)]
graftRows index first current = case index of
  IndexedGraft -> allocatedNodes first (G.nextId current) (G.nodes current)
  PendingGraft rows _ -> rows

indexedRows :: GraftIndex -> [(Int, Node)] -> [(Int, Node)]
indexedRows index fresh = case index of
  IndexedGraft -> fresh
  PendingGraft _ _ -> []

-- A prepared copy inherits every kind from its validated source and the
-- frontier proxies have the corresponding bottom kinds. Read the result
-- kind along the function spine without rechecking the copied subtree.
graftKind :: GraftIndex -> Graph -> Int -> Either String Kind
graftKind index = case index of
  IndexedGraft -> G.kindAt
  PendingGraft _ _ -> G.validatedKindUsing True

-- A fresh closed expansion into a green bottom only merges its fresh root
-- with that bottom. Both roots have the same binder and flexible flag;
-- every other copied binder and flag is unchanged by the general rebinder.
-- Keep the expansion's identities, allocation budget and root alias exactly,
-- so this is an exact specialization of instantiate, not type matching.
-- Like groundGraft, this consumes a Solver established by prepare and kept
-- valid by solver operations. Independently validate the entire fresh closed
-- fragment before admitting it; arbitrary forged Solver values are not a
-- substitute for prepare, and finish still audits the complete final state.
freshBottomGraft :: Int -> Int -> Int -> [(Int, Int)] -> Solver -> Maybe Solver
freshBottomGraft = freshBottomGraftWith IndexedGraft validFreshFragment

freshBottomGraftWith ::
  GraftIndex ->
  (Int -> Maybe Int -> [(Int, Node)] -> Int -> Bool) ->
  Int ->
  Int ->
  Int ->
  [(Int, Int)] ->
  Solver ->
  Maybe Solver
freshBottomGraftWith index fragmentCheck first originalTarget root frontier solver =
  let current = graph solver; target = G.resolve current originalTarget
   in if L.not (L.null frontier) || target >= first || root < first || root == target
        then Nothing
        else case IM.lookup target (G.nodes current) of
          Nothing -> Nothing
          Just old -> case G.tag old of
            GBot -> freshBottomGraftKindWith index fragmentCheck first target root old Star solver
            GBotK kind -> freshBottomGraftKindWith index fragmentCheck first target root old kind solver
            _ -> Nothing

freshBottomGraftKind :: Int -> Int -> Int -> Node -> Kind -> Solver -> Maybe Solver
freshBottomGraftKind = freshBottomGraftKindWith IndexedGraft validFreshFragment

freshBottomGraftKindWith ::
  GraftIndex ->
  (Int -> Maybe Int -> [(Int, Node)] -> Int -> Bool) ->
  Int ->
  Int ->
  Int ->
  Node ->
  Kind ->
  Solver ->
  Maybe Solver
freshBottomGraftKindWith index fragmentCheck first target root old kind solver =
  let current = graph solver
      directGen = case G.binder old of
        Nothing -> False
        Just parent -> case IM.lookup parent (G.nodes current) of
          Just node -> G.isGen (G.tag node) && G.equalFlag (G.flag node) Flexible
          Nothing -> False
   in if L.not (green current target)
        || L.not directGen
        || L.not (IS.null (IM.findWithDefault IS.empty target (bindingChildren solver)))
        then Nothing
        else case IM.lookup root (G.nodes current) of
          Nothing -> Nothing
          Just source ->
            if L.not (G.equalFlag (G.flag source) Flexible)
              || L.not (G.equalMaybeInt (G.binder source) (G.binder old))
              then Nothing
              else
                let fresh = graftRows index first current
                    identities = IS.fromList (L.map L.fst fresh)
                    closed = \(identity, node) ->
                      L.not (G.isGen (G.tag node))
                        && L.all (\child -> IS.member child identities) (G.children (G.tag node))
                        && ( if identity == root
                               then True
                               else case G.binder node of
                                 Nothing -> False
                                 Just parent -> IS.member parent identities
                           )
                 in if L.not
                      ( IS.member root identities
                          && L.all closed fresh
                          && fragmentCheck root (G.binder old) fresh (G.nextId current)
                      )
                      then Nothing
                      else case graftKind index current root of
                        Left _ -> Nothing
                        Right sourceKind ->
                          if L.not (G.equalKind sourceKind kind)
                            then Nothing
                            else
                              let image = \identity -> if identity == root then target else identity
                                  mergedTag = if G.isBottom (G.tag source) then G.tag old else G.tag source
                                  replacement =
                                    G.mkNode
                                      (G.mapTag image mergedTag)
                                      (G.binder old)
                                      (G.flag old)
                                  descendants =
                                    L.map
                                      ( \(identity, node) ->
                                          ( identity,
                                            G.mkNode
                                              (G.mapTag image (G.tag node))
                                              (G.mapMaybeInt image (G.binder node))
                                              (G.flag node)
                                          )
                                      )
                                      (L.filter (\(identity, _) -> identity /= root) fresh)
                                  updated =
                                    G.insertNodeMap
                                      target
                                      replacement
                                      ( IM.union
                                          (G.nodesFromDistinctAscList descendants)
                                          (IM.delete root (G.nodes current))
                                      )
                                  next =
                                    G.mkGraph
                                      updated
                                      (IM.insert root target (G.links current))
                                      (G.nextId current)
                                  indexed =
                                    patchIndexedNodes
                                      solver
                                      ((target, old) : indexedRows index fresh)
                                      ((target, replacement) : descendants)
                               in Just (withGraph next indexed)

validFreshFragment :: Int -> Maybe Int -> [(Int, Node)] -> Int -> Bool
validFreshFragment root parent fresh next = case parent of
  Nothing -> False
  Just scope ->
    -- Validation sees the exact copied graph under one Gen anchor. Relabel
    -- only this temporary graph so its old anchor cannot force a sparse
    -- validation path; the returned solver retains all original identities.
    let count = L.length fresh
        copies = IM.fromList (G.freshCopyEntries 1 (L.map L.fst fresh))
        renaming = IM.insert scope 0 copies
        known = \(identity, node) ->
          L.all (\child -> IM.member child renaming) (G.children (G.tag node))
            && ( case G.binder node of
                   Nothing -> True
                   Just parent -> IM.member parent renaming
               )
     in if IM.size copies
          /= count
          || IM.member scope copies
          || L.not (IM.member root copies && L.all known fresh)
          then False
          else
            let image = \identity -> IM.get identity renaming
                entries =
                  L.map
                    ( \(identity, node) ->
                        ( image identity,
                          G.mkNode
                            (G.mapTag image (G.tag node))
                            (G.mapMaybeInt image (G.binder node))
                            (G.flag node)
                        )
                    )
                    fresh
                fragment =
                  G.mkGraph
                    ( IM.insert
                        0
                        (G.mkNode (GGen (image root)) Nothing Flexible)
                        (G.nodesFromDistinctAscList entries)
                    )
                    IM.empty
                    (count + 1)
             in case G.validateGraph fragment of
                  Left _ -> False
                  Right _ -> True

-- Prepared expansion copies a validated source. Its structural traversal
-- preserves occupied edges and kinds, and gives exterior children bottoms
-- of the original kinds. Binding paths inside the source scope now go
-- through the copied root, whose binder is the destination. A copied type
-- binder still structurally contains its children: a path to a local node
-- cannot pass through an exterior node because that edge would violate
-- dominance in the source. Check that every copied binder is present.
preparedFragmentCheck :: Int -> Int -> Maybe Int -> [(Int, Node)] -> Int -> Bool
preparedFragmentCheck first root parent fresh next = case parent of
  Nothing -> False
  Just scope ->
    let present n = first <= n && n < next
        bound (n, node) = case G.binder node of
          Nothing -> False
          Just binder -> binder == scope || present binder
     in scope
          < first
          && present root
          && L.all bound fresh
          || validFreshFragment root parent fresh next

-- External frontier proxies can be removed in the same root graft only
-- when their original Gen scope already dominates the destination Gen.
-- The originals then keep their exact binders and flags: every eliminated
-- proxy is flexible/Green both at its old and its final binder. A non-bottom
-- final target retains the general simultaneous unifier; doing these merges
-- eagerly and then allowing arbitrary further rebinding is not licensed.
frontierBottomGraft :: Int -> Int -> Int -> [(Int, Int)] -> Solver -> Maybe Solver
frontierBottomGraft = frontierBottomGraftUsing IndexedGraft True validFreshFragment

frontierBottomGraftUsing ::
  GraftIndex ->
  Bool ->
  (Int -> Maybe Int -> [(Int, Node)] -> Int -> Bool) ->
  Int ->
  Int ->
  Int ->
  [(Int, Int)] ->
  Solver ->
  Maybe Solver
frontierBottomGraftUsing index checkKinds fragmentCheck first originalTarget root frontier solver =
  let current = graph solver; target = G.resolve current originalTarget
   in case IM.lookup target (G.nodes current) of
        Nothing -> Nothing
        Just old -> case G.binder old of
          Nothing -> Nothing
          Just destination -> case IM.lookup destination (G.nodes current) of
            Nothing -> Nothing
            Just scope ->
              if L.null frontier
                || target
                >= first
                || root
                < first
                || L.not
                  ( G.isBottom (G.tag old)
                      && G.equalFlag (G.flag old) Flexible
                      && G.isGen (G.tag scope)
                      && G.equalFlag (G.flag scope) Flexible
                  )
                || L.not (IS.null (IM.findWithDefault IS.empty target (bindingChildren solver)))
                then Nothing
                else frontierBottomGraftInUsing index checkKinds fragmentCheck first target destination root old frontier solver

frontierBottomGraftIn :: Int -> Int -> Int -> Int -> Node -> [(Int, Int)] -> Solver -> Maybe Solver
frontierBottomGraftIn = frontierBottomGraftInUsing IndexedGraft True validFreshFragment

frontierBottomGraftInUsing ::
  GraftIndex ->
  Bool ->
  (Int -> Maybe Int -> [(Int, Node)] -> Int -> Bool) ->
  Int ->
  Int ->
  Int ->
  Int ->
  Node ->
  [(Int, Int)] ->
  Solver ->
  Maybe Solver
frontierBottomGraftInUsing index checkKinds fragmentCheck first target destination root old frontier solver =
  let current = graph solver
      fresh = graftRows index first current
      identities = IS.fromList (L.map L.fst fresh)
      proxies = IM.fromList (L.map (\(original, proxy) -> (proxy, original)) frontier)
      closed = \(identity, node) ->
        L.not (G.isGen (G.tag node))
          && L.all (\child -> IS.member child identities) (G.children (G.tag node))
          && ( case G.binder node of
                 Nothing -> False
                 Just parent -> parent == destination || IS.member parent identities
             )
      rootOriginal = IM.lookup root proxies
      rootAllowed = case rootOriginal of
        Nothing -> True
        Just original ->
          original
            < target
            && L.length fresh
            == 1
            && ( case IM.lookup original (G.nodes current) of
                   Nothing -> False
                   Just node -> L.not (G.isBottom (G.tag node)) || G.equalTag (G.tag node) (G.tag old)
               )
   in if L.not
        ( IS.member root identities
            && IM.size proxies
            == L.length frontier
            && rootAllowed
            && L.all closed fresh
            && G.equalMaybeInt (G.binder (G.nodeAt current root)) (Just destination)
            && G.equalFlag (G.flag (G.nodeAt current root)) Flexible
            && fragmentCheck root (Just destination) fresh (G.nextId current)
            && L.all (frontierGraftSourceUsing index checkKinds first target destination identities solver) frontier
        )
        then Nothing
        else case graftKind index current root of
          Left _ -> Nothing
          Right kind -> case graftKind index current target of
            Left _ -> Nothing
            Right expected ->
              if L.not (G.equalKind kind expected)
                then Nothing
                else
                  let aliases = case rootOriginal of
                        Nothing -> IM.insert root target proxies
                        Just original -> IM.insert target original proxies
                      image = \identity -> IM.findWithDefault identity identity aliases
                      rewrite = \node ->
                        G.mkNode
                          (G.mapTag image (G.tag node))
                          (G.mapMaybeInt image (G.binder node))
                          (G.flag node)
                      descendants =
                        L.map
                          (\(identity, node) -> (identity, rewrite node))
                          (L.filter (\(identity, _) -> IM.notMember identity aliases) fresh)
                      parents = case rootOriginal of
                        Nothing -> []
                        Just _ ->
                          L.map
                            (\identity -> (identity, G.nodeAt current identity))
                            (IS.toList (IM.findWithDefault IS.empty target (structuralParents solver)))
                      replacement = case rootOriginal of
                        Just _ -> []
                        Nothing ->
                          [ ( target,
                              G.mkNode
                                (G.mapTag image (G.tag (G.nodeAt current root)))
                                (G.binder old)
                                (G.flag old)
                            )
                          ]
                      before = IM.fromList (L.append ((target, old) : indexedRows index fresh) parents)
                      after =
                        IM.fromList
                          ( L.append
                              replacement
                              (L.append descendants (L.map (\(identity, node) -> (identity, rewrite node)) parents))
                          )
                      removed =
                        L.foldlStrict
                          (\nodes identity -> IM.delete identity nodes)
                          (G.nodes current)
                          (IM.keys aliases)
                      next =
                        G.mkGraph
                          (IM.union after removed)
                          (IM.union aliases (G.links current))
                          (G.nextId current)
                      indexed = patchIndexedNodes solver (IM.toList before) (IM.toList after)
                   in Just (withGraph next indexed)

frontierGraftSource :: Int -> Int -> Int -> IntSet -> Solver -> (Int, Int) -> Bool
frontierGraftSource = frontierGraftSourceUsing IndexedGraft True

frontierGraftSourceUsing :: GraftIndex -> Bool -> Int -> Int -> Int -> IntSet -> Solver -> (Int, Int) -> Bool
frontierGraftSourceUsing index checkKind first target destination identities solver pair =
  frontierGraftSourceShape index first target destination identities solver pair
    && (L.not checkKind || sameGraftKinds (graph solver) [pair])

-- Structural and permission checks do not need a kind traversal. Congruent
-- reuse checks all pair kinds together after these guards, sharing completed
-- kind results across every fresh node and existing image.
frontierGraftSourceShape :: GraftIndex -> Int -> Int -> Int -> IntSet -> Solver -> (Int, Int) -> Bool
frontierGraftSourceShape index first target destination identities solver (original, proxy) =
  let current = graph solver
   in original
        < first
        && original
        /= target
        && IS.member proxy identities
        && ( case IM.lookup original (G.nodes current) of
               Nothing -> False
               Just source -> case IM.lookup proxy (G.nodes current) of
                 Nothing -> False
                 Just copy ->
                   L.not (G.isGen (G.tag source))
                     && G.isBottom (G.tag copy)
                     && (L.not (G.isBottom (G.tag source)) || G.equalTag (G.tag source) (G.tag copy))
                     && G.equalFlag (G.flag copy) Flexible
                     && G.equalMaybeInt (G.binder copy) (Just destination)
                     && ( case index of
                            PendingGraft _ binders -> IS.notMember proxy binders
                            IndexedGraft ->
                              IS.null (IM.findWithDefault IS.empty proxy (bindingChildren solver))
                                && L.all
                                  (\parent -> parent >= first)
                                  (IS.toList (IM.findWithDefault IS.empty proxy (structuralParents solver)))
                        )
                     && IS.notMember target (G.reachableVisit current IS.empty [original])
                     && ( case G.binder source of
                            Nothing -> False
                            Just parent -> case IM.lookup parent (G.nodes current) of
                              Nothing -> False
                              Just scope ->
                                G.isGen (G.tag scope)
                                  && G.equalFlag (G.flag scope) Flexible
                                  && scopeContains (scopeIndex solver) parent destination
                        )
           )

sameGraftKinds :: Graph -> [(Int, Int)] -> Bool
sameGraftKinds current pairs =
  case G.kindsAt current (L.concatMap (\(source, target) -> [source, target]) pairs) of
    Left _ -> False
    Right kinds ->
      L.all
        ( \(source, target) ->
            case IM.lookup (G.resolve current source) kinds of
              Nothing -> False
              Just kind -> case IM.lookup (G.resolve current target) kinds of
                Nothing -> False
                Just expected -> G.equalKind kind expected
        )
        pairs

-- An external root that is already the destination contributes only its
-- fresh frontier proxy. Both equations identify that proxy with the same
-- original node; no existing structure, permission or binding can change.
frontierIdentityGraft :: Int -> Int -> Int -> [(Int, Int)] -> Solver -> Maybe Solver
frontierIdentityGraft = frontierIdentityGraftWith IndexedGraft validFreshFragment

frontierIdentityGraftWith ::
  GraftIndex ->
  (Int -> Maybe Int -> [(Int, Node)] -> Int -> Bool) ->
  Int ->
  Int ->
  Int ->
  [(Int, Int)] ->
  Solver ->
  Maybe Solver
frontierIdentityGraftWith index fragmentCheck first originalTarget root frontier solver =
  let current = graph solver; target = G.resolve current originalTarget
   in case frontier of
        [(original, proxy)] ->
          if original /= target || proxy /= root || root < first || target >= first
            then Nothing
            else case IM.lookup target (G.nodes current) of
              Nothing -> Nothing
              Just old -> case G.binder old of
                Nothing -> Nothing
                Just destination -> case IM.lookup destination (G.nodes current) of
                  Nothing -> Nothing
                  Just scope -> case graftRows index first current of
                    [(identity, copy)] ->
                      if identity
                        /= root
                        || G.isGen (G.tag old)
                        || L.not
                          ( G.isGen (G.tag scope)
                              && G.equalFlag (G.flag scope) Flexible
                              && G.isBottom (G.tag copy)
                              && G.equalFlag (G.flag copy) Flexible
                              && G.equalMaybeInt (G.binder copy) (Just destination)
                              && (L.not (G.isBottom (G.tag old)) || G.equalTag (G.tag old) (G.tag copy))
                              && IS.null (IM.findWithDefault IS.empty root (structuralParents solver))
                              && IS.null (IM.findWithDefault IS.empty root (bindingChildren solver))
                              && fragmentCheck root (Just destination) [(root, copy)] (G.nextId current)
                          )
                        then Nothing
                        else case graftKind index current target of
                          Left _ -> Nothing
                          Right kind -> case graftKind index current root of
                            Left _ -> Nothing
                            Right proxyKind ->
                              if L.not (G.equalKind kind proxyKind)
                                then Nothing
                                else
                                  let next =
                                        G.mkGraph
                                          (IM.delete root (G.nodes current))
                                          (IM.insert root target (G.links current))
                                          (G.nextId current)
                                      indexed = patchIndexedNodes solver (indexedRows index [(root, copy)]) []
                                   in Just (withGraph next indexed)
                    _ -> Nothing
        _ -> Nothing

-- A congruent copy may reuse existing nodes only when every fresh node has
-- one existing image and the existing graph is unchanged. Mapped tags and
-- binders must match exactly, merged flags must retain the existing flag,
-- and Flexible nodes under a rigid binder are excluded. A fresh Green bottom
-- can take the existing type, while fixed external frontier images retain
-- their independently checked dominating Gen scopes. Shared fresh nodes must
-- agree on their image; multiple fresh nodes may share one unchanged image.
-- These guards preserve all rebinding/permission obligations. General
-- unification remains the fallback for any old-node merge or mutation.
congruentExpansionMap :: Graph -> Int -> IntMap Int -> [(Int, Int)] -> Maybe (IntMap Int)
congruentExpansionMap current first images pending = case pending of
  [] -> Just images
  (source, target) : rest ->
    if source < first || target >= first
      then Nothing
      else case IM.lookup source images of
        Just previous -> if previous == target then congruentExpansionMap current first images rest else Nothing
        Nothing -> case IM.lookup source (G.nodes current) of
          Nothing -> Nothing
          Just copy -> case IM.lookup target (G.nodes current) of
            Nothing -> Nothing
            Just old ->
              if G.isGen (G.tag old)
                || G.isGen (G.tag copy)
                || (G.isBottom (G.tag old) && L.not (G.isBottom (G.tag copy)))
                then Nothing
                else case G.tagEquations (G.tag copy) (G.tag old) of
                  Left _ -> Nothing
                  Right (tag, pairs) ->
                    congruentExpansionMap
                      current
                      first
                      (IM.insert source target images)
                      (L.append pairs rest)

congruentExpansionGraft :: Int -> Int -> Int -> [(Int, Int)] -> Solver -> Maybe Solver
congruentExpansionGraft = congruentExpansionGraftWith IndexedGraft validFreshFragment

congruentExpansionGraftWith ::
  GraftIndex ->
  (Int -> Maybe Int -> [(Int, Node)] -> Int -> Bool) ->
  Int ->
  Int ->
  Int ->
  [(Int, Int)] ->
  Solver ->
  Maybe Solver
congruentExpansionGraftWith index fragmentCheck first originalTarget root frontier solver =
  let current = graph solver
      target = G.resolve current originalTarget
      fresh = graftRows index first current
      identities = IS.fromList (L.map L.fst fresh)
      proxies = IM.fromList (L.map (\(original, proxy) -> (proxy, original)) frontier)
   in case IM.lookup target (G.nodes current) of
        Nothing -> Nothing
        Just old -> case G.binder old of
          Nothing -> Nothing
          Just destination -> case IM.lookup destination (G.nodes current) of
            Nothing -> Nothing
            Just scope ->
              if L.not
                ( G.isGen (G.tag scope)
                    && G.equalFlag (G.flag scope) Flexible
                    && L.all
                      ( \(identity, node) ->
                          L.not (G.isGen (G.tag node))
                            && L.all (\child -> IS.member child identities) (G.children (G.tag node))
                            && (case G.binder node of Nothing -> False; Just parent -> parent == destination || IS.member parent identities)
                      )
                      fresh
                )
                then Nothing
                else case congruentExpansionMap current first proxies [(root, target)] of
                  Nothing -> Nothing
                  Just images ->
                    if IM.size images
                      /= L.length fresh
                      || L.not
                        ( fragmentCheck root (Just destination) fresh (G.nextId current)
                            && L.all (frontierGraftSourceShape index first target destination identities solver) frontier
                        )
                      then Nothing
                      else
                        let image = \identity -> IM.findWithDefault identity identity images
                            permitted = \identity -> G.equalFlag (G.flag (G.nodeAt current identity)) Rigid || green current identity
                            exact = \(identity, node) ->
                              if IM.member identity proxies
                                then True
                                else
                                  let destination = IM.get identity images; old = G.nodeAt current destination
                                   in G.equalMaybeInt (G.mapMaybeInt image (G.binder node)) (G.binder old)
                                        && (G.equalFlag (G.flag node) Flexible || G.equalFlag (G.flag old) Rigid)
                                        && permitted identity
                                        && permitted destination
                                        && ( if G.isBottom (G.tag node)
                                               then green current identity
                                               else G.equalTag (G.mapTag image (G.tag node)) (G.tag old)
                                           )
                         in -- A copied non-bottom tag is equal to its image, including
                            -- each child and any explicit kind. Only a copied bottom
                            -- needs a separate check against the kind of its image.
                            let bottomPairs =
                                  L.map
                                    (\(n, _) -> (n, IM.get n images))
                                    (L.filter (\(_, node) -> G.isBottom (G.tag node)) fresh)
                             in if L.not (L.all exact fresh) || L.not (sameGraftKinds current bottomPairs)
                                  then Nothing
                                  else
                                    let remaining = L.foldlStrict (\nodes identity -> IM.delete identity nodes) (G.nodes current) (IM.keys images)
                                        next = G.mkGraph remaining (IM.union images (G.links current)) (G.nextId current)
                                        indexed = patchIndexedNodes solver (indexedRows index fresh) []
                                     in Just (withGraph next indexed)

expansionBottomGraft :: Int -> Int -> Int -> [(Int, Int)] -> Solver -> Maybe Solver
expansionBottomGraft = expansionBottomGraftWith validFreshFragment

expansionBottomGraftWith ::
  (Int -> Maybe Int -> [(Int, Node)] -> Int -> Bool) ->
  Int ->
  Int ->
  Int ->
  [(Int, Int)] ->
  Solver ->
  Maybe Solver
expansionBottomGraftWith = expansionBottomGraftUsing IndexedGraft

expansionBottomGraftUsing ::
  GraftIndex ->
  (Int -> Maybe Int -> [(Int, Node)] -> Int -> Bool) ->
  Int ->
  Int ->
  Int ->
  [(Int, Int)] ->
  Solver ->
  Maybe Solver
expansionBottomGraftUsing index fragmentCheck first target root frontier solver =
  let direct =
        if L.null frontier
          then freshBottomGraftWith index fragmentCheck first target root frontier solver
          else case frontierIdentityGraftWith index fragmentCheck first target root frontier solver of
            Just answer -> Just answer
            -- A copy prepared in this solve derives each proxy's kind from its
            -- source and checks presence of copied binders before installing it.
            Nothing -> case index of
              PendingGraft _ _ -> frontierBottomGraftUsing index False fragmentCheck first target root frontier solver
              IndexedGraft -> frontierBottomGraft first target root frontier solver
   in case direct of
        Just answer -> Just answer
        Nothing -> congruentExpansionGraftWith index fragmentCheck first target root frontier solver

instantiateWithFreshBottom :: Int -> Int -> Solver -> Either String Solver
instantiateWithFreshBottom source target solver =
  G.bindE
    (expanded source target solver)
    ( \answer -> case answer of
        (root, copies, frontier, next) ->
          case expansionBottomGraft (G.nextId (graph solver)) target root frontier next of
            Just grafted -> Right grafted
            Nothing -> solverUnify (L.append frontier [(root, target)]) next
    )

-- Closed ground types have no frontier and cannot change permissions. Their
-- exact graft keeps the destination's identity and copies only descendants.
groundNodes :: Graph -> IntSet -> [Int] -> Maybe IntSet
groundNodes current seen pending =
  case pending of
    [] -> Just seen
    original : rest ->
      let n = G.resolve current original
       in if IS.member n seen
            then groundNodes current seen rest
            else case IM.lookup n (G.nodes current) of
              Nothing -> Nothing
              Just node ->
                case G.tag node of
                  GBot -> Nothing
                  GBotK k -> Nothing
                  GSkolem identity kind -> Nothing
                  GGen root -> Nothing
                  t -> groundNodes current (IS.insert n seen) (L.append (G.children t) rest)

groundGraft :: Int -> Int -> Solver -> Maybe Solver
groundGraft source destination solver =
  let current = graph solver
   in let target = G.resolve current destination
       in case IM.lookup target (G.nodes current) of
            Nothing -> Nothing
            Just old ->
              case G.tag old of
                GBot -> groundGraftKind source target old Star solver
                GBotK kind -> groundGraftKind source target old kind solver
                _ -> Nothing

groundGraftKind :: Int -> Int -> Node -> Kind -> Solver -> Maybe Solver
-- Descendants receive increasing fresh identities in list order.
groundGraftKind source target old kind solver =
  let current = graph solver
   in if L.not (green current target)
        then Nothing
        else case IM.lookup (G.resolve current source) (G.nodes current) of
          Nothing -> Nothing
          Just sourceNode ->
            case G.tag sourceNode of
              GGen originalRoot ->
                let root = G.resolve current originalRoot
                 in case groundNodes current IS.empty [root] of
                      Nothing -> Nothing
                      Just originals ->
                        case G.kindAt current root of
                          Left message -> Nothing
                          Right sourceKind ->
                            if L.not (G.equalKind sourceKind kind)
                              then Nothing
                              else
                                let descendants = IS.toList (IS.delete root originals)
                                 in let count = L.length descendants
                                     in let freshLimit = L.advanceIdentity (G.nextId current) count
                                         in let copies =
                                                  IM.insert
                                                    root
                                                    target
                                                    ( IM.fromDistinctAscList
                                                        ( L.zip
                                                            descendants
                                                            ( L.range
                                                                (G.nextId current)
                                                                (freshLimit - 1)
                                                            )
                                                        )
                                                    )
                                             in let image = \n -> IM.get (G.resolve current n) copies
                                                 in let replacement =
                                                          G.mkNode
                                                            (G.mapTag image (G.tag (G.nodeAt current root)))
                                                            (G.binder old)
                                                            (G.flag old)
                                                     in let fresh =
                                                              L.map
                                                                ( \n ->
                                                                    ( image n,
                                                                      G.mkNode
                                                                        (G.mapTag image (G.tag (G.nodeAt current n)))
                                                                        (Just target)
                                                                        Rigid
                                                                    )
                                                                )
                                                                descendants
                                                         in let next =
                                                                  G.mkGraph
                                                                    ( G.insertNodeMap
                                                                        target
                                                                        replacement
                                                                        ( IM.union
                                                                            (G.nodesFromDistinctAscList fresh)
                                                                            (G.nodes current)
                                                                        )
                                                                    )
                                                                    (G.links current)
                                                                    freshLimit
                                                             in let indexed =
                                                                      L.foldlStrict
                                                                        addNode
                                                                        (removeNode solver (target, old))
                                                                        ((target, replacement) : fresh)
                                                                 in Just (withGraph next indexed)
              _ -> Nothing

-- Exact seed groundGraft guard: a flexible chain must reach a Gen. Unlike a
-- general permission query, a known bottom needs no inertness index, and a
-- missing binder is not a green graft destination.
green :: Graph -> Int -> Bool
green current identity =
  case G.nodeAt current identity of
    Node (GGen _) _ _ -> True
    Node _ parent Flexible ->
      case parent of
        Nothing -> False
        Just ancestor -> green current ancestor
    _ -> False

pairSeen :: Int -> Int -> IntMap IntSet -> Bool
pairSeen a b seen = IS.member b (IM.findWithDefault IS.empty a seen)

insertPair :: Int -> Int -> IntMap IntSet -> IntMap IntSet
insertPair a b seen = IM.insert a (IS.insert b (IM.findWithDefault IS.empty a seen)) seen

sameGroundShape :: GTag -> GTag -> Maybe [(Int, Int)]
sameGroundShape a b =
  case a of
    GTyCon c k ->
      case b of
        GTyCon d l -> if (eqString c d && G.equalKind k l) then Just [] else Nothing
        _ -> Nothing
    GArr p q ->
      case b of
        GArr r s -> Just [(p, r), (q, s)]
        _ -> Nothing
    GTyApp p q ->
      case b of
        GTyApp r s -> Just [(p, r), (q, s)]
        _ -> Nothing
    GCon c ps ->
      case b of
        GCon d qs ->
          if (eqString c d && (L.length ps == L.length qs)) then Just (L.zip ps qs) else Nothing
        _ -> Nothing
    _ -> Nothing

equalGround :: Graph -> IntMap IntSet -> [(Int, Int)] -> Bool
equalGround current seen pending =
  case pending of
    [] -> True
    (x, y) : rest ->
      let a = G.resolve current x
       in let b = G.resolve current y
           in if ((a == b) || pairSeen a b seen)
                then equalGround current seen rest
                else
                  let leftTag = G.tag (G.nodeAtRepresentative current a a)
                      rightTag = G.tag (G.nodeAtRepresentative current b b)
                      matched = case sameGroundShape leftTag rightTag of
                        Just pairs -> Just pairs
                        Nothing -> case (G.arrowParts current leftTag, G.arrowParts current rightTag) of
                          (Just (p, q), Just (r, s)) -> Just [(p, r), (q, s)]
                          _ -> Nothing
                   in case matched of
                        Nothing -> False
                        Just pairs -> equalGround current (insertPair a b seen) (L.append pairs rest)

groundInstanceVisit :: Graph -> Int -> IntMap IntSet -> IntMap Int -> [(Int, Int)] -> Bool
groundInstanceVisit current source seen images pending =
  case pending of
    [] -> True
    (x, y) : rest ->
      let a = G.resolve current x
       in let b = G.resolve current y
           in if pairSeen a b seen
                then groundInstanceVisit current source seen images rest
                else case IM.lookup a (G.nodes current) of
                  Nothing -> False
                  Just left ->
                    case IM.lookup b (G.nodes current) of
                      Nothing -> False
                      Just right ->
                        case G.tag left of
                          GBot -> groundInstanceVariable current source seen images rest a b left Star
                          GBotK kind ->
                            groundInstanceVariable current source seen images rest a b left kind
                          _ ->
                            let leftTag = G.tag left
                                rightTag = G.tag right
                                matched = case sameGroundShape leftTag rightTag of
                                  Just pairs -> Just pairs
                                  Nothing -> case (G.arrowParts current leftTag, G.arrowParts current rightTag) of
                                    (Just (p, q), Just (r, s)) -> Just [(p, r), (q, s)]
                                    _ -> Nothing
                             in case matched of
                                  Nothing -> False
                                  Just pairs ->
                                    groundInstanceVisit
                                      current
                                      source
                                      (insertPair a b seen)
                                      images
                                      (L.append pairs rest)

groundInstanceVariable ::
  Graph ->
  Int ->
  IntMap IntSet ->
  IntMap Int ->
  [(Int, Int)] ->
  Int ->
  Int ->
  Node ->
  Kind ->
  Bool
groundInstanceVariable current source seen images rest a b node kind =
  if ( L.not (G.equalFlag (G.flag node) Flexible)
         || L.not (G.equalMaybeInt (G.binder node) (Just (G.resolve current source)))
     )
    then False
    else case G.kindAt current b of
      Left error -> False
      Right actual ->
        if L.not (G.equalKind actual kind)
          then False
          else case IM.lookup a images of
            Nothing ->
              groundInstanceVisit
                current
                source
                (insertPair a b seen)
                (IM.insert a b images)
                rest
            Just previous ->
              ( equalGround current IM.empty [(previous, b)]
                  && groundInstanceVisit current source (insertPair a b seen) images rest
              )

groundInstance :: Graph -> Int -> Int -> Bool
groundInstance current source target =
  case IM.lookup (G.resolve current source) (G.nodes current) of
    Nothing -> False
    Just node ->
      case G.tag node of
        GGen root ->
          case groundNodes current IS.empty [target] of
            Nothing -> False
            Just seen ->
              groundInstanceVisit current source IM.empty IM.empty [(root, target)]
        _ -> False

instantiateClosed :: Int -> Int -> Solver -> Either String Solver
instantiateClosed source target solver =
  case groundGraft source target solver of
    Just grafted -> Right grafted
    Nothing ->
      if groundInstance (graph solver) source target
        then Right solver
        else instantiateWithFreshBottom source target solver

witness :: Int -> Int -> Solver -> Either String (IntMap Int, Solver)
witness source target solver =
  G.bindE
    (expanded source target solver)
    ( \answer ->
        case answer of
          (root, copies, frontier, next) ->
            G.bindE
              (solverUnify frontier next)
              ( \frontierSolved ->
                  G.bindE
                    (solverUnify [(root, target)] frontierSolved)
                    (\result -> Right (copies, result))
              )
    )

-- The Constraint drivers establish prepare and preserve canonical live
-- fields, disjoint allocation and complete indexes. Keep the copied nodes
-- in ascending order for any transaction that publishes the expansion.
expandedGraphPrepared ::
  Int ->
  Int ->
  Solver ->
  Either String (Int, IntMap Int, [(Int, Int)], Graph)
expandedGraphPrepared source target solver =
  G.bindE
    (expandPrepared source target solver)
    (\(G.PreparedExpansion root copies frontier _ expanded) -> Right (root, copies, frontier, expanded))

expandPrepared :: Int -> Int -> Solver -> Either String G.PreparedExpansion
expandPrepared = expandUsing G.expandPreparedWithScopes

expandUsing ::
  (IntMap (Int, Int) -> Int -> Int -> Graph -> Either String G.PreparedExpansion) ->
  Int ->
  Int ->
  Solver ->
  Either String G.PreparedExpansion
expandUsing buildExpansion source target solver =
  let old = graph solver
      original = G.resolve old source
   in case IM.lookup original (G.nodes old) of
        Nothing -> Left "missing instance source"
        Just sourceNode ->
          if L.not (G.isGen (G.tag sourceNode))
            then Left "instance source must be a gen node"
            else case IM.lookup (G.resolve old target) (G.nodes old) of
              Nothing -> Left "missing instance target"
              Just targetNode ->
                case G.binder targetNode of
                  Nothing -> Left "instance target has no binder"
                  Just destination ->
                    buildExpansion
                      (scopeIntervals (scopeIndex solver))
                      original
                      destination
                      old

forceExpansionChildIds :: [Int] -> ()
forceExpansionChildIds children = case children of
  [] -> ()
  child : rest -> seq child (forceExpansionChildIds rest)

forceExpansionEdges :: [(Int, Node)] -> ()
forceExpansionEdges entries = case entries of
  [] -> ()
  (identity, node) : rest ->
    seq
      (forceExpansionChildIds (G.children (G.tag node)))
      ( seq
          ( case G.binder node of
              Nothing -> ()
              Just parent -> seq parent ()
          )
          (forceExpansionEdges rest)
      )

fallbackStageEligible :: Int -> Int -> Int -> [(Int, Int)] -> Graph -> Bool
fallbackStageEligible first root target frontier current =
  case IM.lookup target (G.nodes current) of
    Nothing -> False
    Just old ->
      L.not (G.isBottom (G.tag old))
        && ( case frontier of
               [(original, proxy)] ->
                 L.not (original == target && proxy == root && root >= first && target < first)
               _ -> True
           )

-- Never skip an unknown payload comparison to look for a later conflict.
-- This is the exact safe prefix of congruentExpansionMap, not a type matcher.
fallbackPrefixRejected :: Graph -> Int -> IntMap Int -> [(Int, Int)] -> Bool
fallbackPrefixRejected current first images pending = case pending of
  [] -> False
  (source, target) : rest ->
    if source < first || target >= first
      then False
      else case IM.lookup source images of
        Just previous ->
          if previous == target
            then fallbackPrefixRejected current first images rest
            else True
        Nothing -> case IM.lookup source (G.nodes current) of
          Nothing -> False
          Just copy -> case IM.lookup target (G.nodes current) of
            Nothing -> False
            Just old ->
              if G.isGen (G.tag old) || G.isGen (G.tag copy)
                then False
                else
                  if G.isBottom (G.tag old) && L.not (G.isBottom (G.tag copy))
                    then True
                    else
                      let next = IM.insert source target images
                       in if G.isBottom (G.tag copy)
                            then fallbackPrefixRejected current first next rest
                            else case G.tag copy of
                              GArr a b -> case G.tag old of
                                GArr c d ->
                                  fallbackPrefixRejected
                                    current
                                    first
                                    next
                                    ((a, c) : (b, d) : rest)
                                _ -> False
                              GTyApp a b -> case G.tag old of
                                GTyApp c d ->
                                  fallbackPrefixRejected
                                    current
                                    first
                                    next
                                    ((a, c) : (b, d) : rest)
                                _ -> False
                              _ -> False

-- Every fresh node is reachable from copied root and is not a Gen boundary.
-- Old component entry points cover equations and all external fresh edges.
-- No Solver containing an expanded Graph with incomplete indexes is built.
expandedOldSeeds :: Int -> [(Int, Node)] -> [Int]
expandedOldSeeds first fresh =
  L.concatMap
    ( \(identity, node) ->
        L.filter
          (\n -> n < first)
          (L.append (G.children (G.tag node)) (L.maybeToList (G.binder node)))
    )
    fresh

expandedCompact :: Int -> Int -> Rank.MapIndex Node -> Int -> Int
expandedCompact first stop oldSelected identity =
  if identity < first
    then rankIdentity identity 0 oldSelected
    else
      if identity < stop
        then Rank.mapSize oldSelected + (identity - first)
        else panic "map key not found"

expandedOriginal :: Int -> Int -> Rank.MapIndex Node -> Int -> Either String Int
expandedOriginal first count oldSelected position =
  let oldCount = Rank.mapSize oldSelected
   in if position < oldCount
        then selectIdentity position oldSelected
        else
          if position < count
            then Right (first + (position - oldCount))
            else Left "scope placeholder escaped local unification"

projectExpandedNodes ::
  Int ->
  Int ->
  Rank.MapIndex Node ->
  IntMap (Maybe Int) ->
  IntMap Int ->
  Int ->
  [(Int, Node)] ->
  [(Int, Node)]
projectExpandedNodes first stop selected scopes stubs position originals =
  case originals of
    [] -> []
    (n, node) : rest ->
      let compact = expandedCompact first stop selected
       in ( position,
            G.mkNode
              ( case IM.lookup n stubs of
                  Just stub -> GGen stub
                  Nothing -> G.mapTag compact (G.tag node)
              )
              ( G.mapMaybeInt
                  compact
                  (if G.isGen (G.tag node) then IM.get n scopes else G.binder node)
              )
              (G.flag node)
          )
            : projectExpandedNodes first stop selected scopes stubs (position + 1) rest

-- Returned local graph/equations are the actual inputs to unchanged G.unify.
-- Original ascending IDs consist of oldSelected followed by [first,stop).
preparedFallbackProjection ::
  Solver ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  [(Int, Int)] ->
  Either
    String
    (Graph, [(Int, Int)], [(Int, Node)], (Rank.MapIndex Node, IntMap (Maybe Int), IntMap Int))
preparedFallbackProjection solver current first fresh equations =
  G.bindE
    ( componentCanonicalNodesVisit
        solver
        IM.empty
        IS.empty
        ( L.append
            (L.filter (\n -> n < first) (L.concatMap G.equationNodes equations))
            (expandedOldSeeds first fresh)
        )
    )
    ( \(connected, boundaries) ->
        projectExpandedComponent
          current
          first
          fresh
          equations
          connected
          (projectScopes (scopeIndex solver) boundaries)
    )

projectExpandedComponent ::
  Graph ->
  Int ->
  [(Int, Node)] ->
  [(Int, Int)] ->
  IntMap Node ->
  IntMap (Maybe Int) ->
  Either
    String
    (Graph, [(Int, Int)], [(Int, Node)], (Rank.MapIndex Node, IntMap (Maybe Int), IntMap Int))
projectExpandedComponent current first fresh equations connected scopes =
  let selected =
        L.foldlStrict
          ( \found n ->
              if IM.member n found
                then found
                else IM.insert n (IM.get n (G.nodes current)) found
          )
          connected
          (IM.keys scopes)
   in let oldOriginals = IM.toList selected
       in let originals = L.append oldOriginals fresh
           in let count = L.length originals
               in let forward = Rank.indexMap selected
                   in let compact = \n -> expandedCompact first (G.nextId current) forward (G.resolve current n)
                       in let hiddenRoots =
                                L.filter
                                  ( \(n, v) -> case G.tag v of
                                      GGen root -> L.not (IM.member root selected)
                                      _ -> False
                                  )
                                  oldOriginals
                           in let stubIds = L.range count ((count + L.length hiddenRoots) - 1)
                               in let stubs = IM.fromDistinctAscList (L.zip (L.map L.fst hiddenRoots) stubIds)
                                   in let existing = projectExpandedNodes first (G.nextId current) forward scopes stubs 0 originals
                                       in let placeholders =
                                                L.map
                                                  ( \(original, stub) ->
                                                      (stub, G.mkNode GBot (Just (rankIdentity original 0 forward)) Flexible)
                                                  )
                                                  (IM.toList stubs)
                                           in let local =
                                                    G.mkGraph
                                                      (G.nodesFromDistinctAscList (L.append existing placeholders))
                                                      IM.empty
                                                      (count + L.length hiddenRoots)
                                               in Right (local, L.map (\(a, b) -> (compact a, compact b)) equations, originals, (forward, scopes, stubs))

restoreExpandedKnownNode ::
  Graph ->
  (Int -> Either String Int) ->
  Int ->
  Node ->
  Node ->
  Either String (Int, Node)
restoreExpandedKnownNode withAliases backward original previous node =
  G.bindE
    ( case G.tag previous of
        GGen root -> Right (GGen (G.resolve withAliases root))
        _ -> traverseTag backward (G.tag node)
    )
    ( \restoredTag ->
        G.bindE
          ( if G.isGen (G.tag previous)
              then Right (G.binder previous)
              else case G.binder node of
                Nothing -> Right Nothing
                Just b -> G.bindE (backward b) (\parent -> Right (Just parent))
          )
          ( \restoredBinder ->
              Right
                (original, G.mkNode restoredTag restoredBinder (G.flag node))
          )
    )

restoreExpandedNodes ::
  Graph ->
  (Int -> Either String Int) ->
  Int ->
  [(Int, Node)] ->
  [(Int, Node)] ->
  Either String [(Int, Node)]
restoreExpandedNodes withAliases backward position originals solved =
  case solved of
    [] -> Right []
    (n, node) : remaining -> case originals of
      [] -> Left "scope placeholder escaped local unification"
      (original, previous) : rest ->
        if n < position
          then Left "scope placeholder escaped local unification"
          else
            if n > position
              then restoreExpandedNodes withAliases backward (position + 1) rest solved
              else
                G.bindE
                  (restoreExpandedKnownNode withAliases backward original previous node)
                  ( \restored ->
                      G.bindE
                        (restoreExpandedNodes withAliases backward (position + 1) rest remaining)
                        (\following -> Right (restored : following))
                  )

restoreExpandedProjection ::
  Solver ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  Rank.MapIndex Node ->
  Int ->
  Graph ->
  Either String Solver
restoreExpandedProjection solver originalGraph first originals oldSelected count solved =
  let backward = expandedOriginal first count oldSelected
   in G.bindE
        ( G.mapE
            ( \(a, b) ->
                G.bindE
                  (backward a)
                  (\left -> G.bindE (backward b) (\right -> Right (left, right)))
            )
            (IM.toList (G.links solved))
        )
        ( \aliases ->
            let withAliases =
                  G.mkGraph
                    (G.nodes originalGraph)
                    (IM.union (IM.fromDistinctAscList aliases) (G.links originalGraph))
                    (G.nextId originalGraph)
             in G.bindE
                  ( restoreExpandedNodes
                      withAliases
                      backward
                      0
                      originals
                      (L.filter (\(n, v) -> n < count) (IM.toList (G.nodes solved)))
                  )
                  ( \restored ->
                      -- Do not drop fresh equalNode comparisons: their payload demand
                      -- and the complete original deletion/insertion order are retained.
                      case projectionChanges originals restored of
                        (removedNodes, changedNodes, deleted) ->
                          let retained =
                                L.foldlStrict
                                  (\ns n -> IM.delete n ns)
                                  (G.nodes originalGraph)
                                  deleted
                           in let updated =
                                    L.foldlStrict
                                      (\ns (n, v) -> G.insertNodeMap n v ns)
                                      retained
                                      changedNodes
                               in let patched = G.mkGraph updated (G.links withAliases) (G.nextId originalGraph)
                                   in let indexedOld =
                                            patchIndexedNodes
                                              solver
                                              (L.filter (\(n, v) -> n < first) removedNodes)
                                              (L.filter (\(n, v) -> n < first) changedNodes)
                                       in -- Unchanged fresh survivors also need their FIRST publication.
                                          -- Deleted fresh edges were never published and are not removed.
                                          let indexed =
                                                L.foldlStrict
                                                  addNode
                                                  indexedOld
                                                  (L.filter (\(n, v) -> n >= first) restored)
                                           in Right (withGraph patched indexed)
                  )
        )

-- Identical projected components and ordered equations have the same local
-- unifier. Keep at most four successful variants for each of the first
-- 64 node counts in this fold. Larger components remain uncached.
-- A hit still checks the current hidden roots and scopes, restores the
-- current original identities and updates the current reverse indices.
data ProjectedUnification = ProjectedUnification [(Int, Int)] Graph Graph

data UnificationCache = Uncached | UnificationCache (IntMap [ProjectedUnification])

emptyUnificationCache = UnificationCache IM.empty

solveProjected ::
  UnificationCache ->
  [(Int, Int)] ->
  Graph ->
  Either String (Graph, UnificationCache)
solveProjected = solveProjectedUsing G.unifyRaw

solveProjectedUsing ::
  ([(Int, Int)] -> Graph -> Either String Graph) ->
  UnificationCache ->
  [(Int, Int)] ->
  Graph ->
  Either String (Graph, UnificationCache)
solveProjectedUsing solve cache equations local =
  let size = G.nextId local
      uncached = G.bindE (solve equations local) (\solved -> Right (solved, cache))
   in case cache of
        Uncached -> uncached
        UnificationCache entries ->
          if size > 64
            then uncached
            else
              let bucket = IM.findWithDefault [] size entries
                  fresh =
                    G.bindE
                      (solve equations local)
                      ( \solved ->
                          let updated = IM.insert size (ProjectedUnification equations local solved : L.take 3 bucket) entries
                           in seq updated (Right (solved, UnificationCache updated))
                      )
                  match candidates = case candidates of
                    [] -> fresh
                    ProjectedUnification prior before result : rest ->
                      if L.eqList (L.eqPair eqInt eqInt) equations prior
                        && IM.eqIntMap G.equalNode (G.nodes local) (G.nodes before)
                        && IM.eqIntMap eqInt (G.links local) (G.links before)
                        then Right (result, cache)
                        else match rest
               in match bucket

-- A completed permission check supplies its own rejection. When the local
-- binding plan needs the component, keep the completed first-order result.
data LocalUnification = LocalSolved Solver | LocalRejected String | LocalNeedsComponent String Graph

unifyExpandedLocally ::
  [(Int, Int)] ->
  Solver ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  Int ->
  Either String Solver
unifyExpandedLocally equations solver current destination fresh root = do
  result <- unifyExpandedLocallyWith validFreshFragment equations solver current destination fresh root
  case result of
    LocalSolved solved -> Right solved
    LocalRejected message -> Left message
    LocalNeedsComponent message _ -> Left message

unifyExpandedLocallyWith ::
  (Int -> Maybe Int -> [(Int, Node)] -> Int -> Bool) ->
  [(Int, Int)] ->
  Solver ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  Int ->
  Either String LocalUnification
unifyExpandedLocallyWith fragmentCheck equations solver current destination fresh root = do
  _ <-
    G.check
      (localExpansionAdmissible fragmentCheck current destination fresh root)
      "expansion is not a closed fragment under a scope"
  solveLocalExpansion False equations solver current fresh

localExpansionAdmissible ::
  (Int -> Maybe Int -> [(Int, Node)] -> Int -> Bool) ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  Int ->
  Bool
localExpansionAdmissible fragmentCheck current destination fresh root =
  G.isGen (G.tag (G.nodeAt current destination))
    && fragmentCheck root (Just destination) fresh (G.nextId current)

noScopeLift :: Int -> Int -> Bool
noScopeLift _ _ = False

solveLocalExpansion ::
  Bool ->
  [(Int, Int)] ->
  Solver ->
  Graph ->
  [(Int, Node)] ->
  Either String LocalUnification
solveLocalExpansion = solveLocalExpansionUsing noScopeLift

solveLocalExpansionUsing ::
  (Int -> Int -> Bool) ->
  Bool ->
  [(Int, Int)] ->
  Solver ->
  Graph ->
  [(Int, Node)] ->
  Either String LocalUnification
solveLocalExpansionUsing = solveLocalExpansionWithKinds False

solveLocalExpansionWithKinds ::
  Bool ->
  (Int -> Int -> Bool) ->
  Bool ->
  [(Int, Int)] ->
  Solver ->
  Graph ->
  [(Int, Node)] ->
  Either String LocalUnification
solveLocalExpansionWithKinds = solveLocalExpansionDemand CompareSurvivors

data SurvivorDemand = CompareSurvivors | SourcePayloads ()

-- Source graphs contain finite names and kinds. Demand them once, on the
-- first successful local quotient. Expansion copies these payloads; solving
-- changes only validated identities, links, binders and flags. Comparing
-- survivors thereafter cannot introduce a new payload demand.
sourcePayloads graph =
  SourcePayloads
    (L.foldlStrict (\_ node -> seq (G.equalNode node node) ()) () (IM.elems (G.nodes graph)))

solveLocalExpansionDemand = solveLocalExpansionDemandUsing False

solveLocalExpansionDemandUsing pretty demand prepared scopeLift projectedErrors equations solver current fresh = do
  let before = G.mkGraph (G.nodes current) IM.empty (G.nextId current)
      canonical = L.map (\(a, b) -> (G.resolve current a, G.resolve current b)) equations
      first = G.nextId (graph solver)
      pending = L.filter (\(a, b) -> a /= b) canonical
      projection = preparedFallbackProjection solver current first fresh pending
      -- The type graph keeps its first-order result. Relabel a failure for
      -- the established compact projection only when a diagnostic needs it.
      projectedMismatch a b =
        G.bindE
          projection
          ( \(_, _, _, (forward, _, _)) ->
              let compact n = expandedCompact first (G.nextId current) forward (G.resolve current n)
               in G.typeMismatch (G.mapTag compact a) (G.mapTag compact b)
          )
      diagnostic message = case projection of
        Left earlier -> earlier
        Right (component, _, _, _) -> case G.validateGraph component of
          Left earlier -> earlier
          Right _ -> message
      mismatch = if projectedErrors then projectedMismatch else G.typeMismatch
      -- Every congruence class contains only members of one kind. The fresh
      -- copy and the immutable pre-quotient graph provide that original kind.
      -- The resulting quotient still undergoes its full cycle and kind check.
      quotient =
        if pretty
          then
            ( if prepared
                then
                  G.foldE (G.firstOrderKindsPretty (G.validatedKindUsing True) before) before canonical
                else
                  G.bindE
                    (G.kindsAt before (L.concatMap G.equationNodes canonical))
                    (\kinds -> G.foldE (G.firstOrderPretty kinds) before canonical)
            )
          else
            if prepared
              then
                G.foldE (G.firstOrderKindsUsing mismatch (G.validatedKindUsing True) before) before canonical
              else
                G.bindE
                  (G.kindsAt before (L.concatMap G.equationNodes canonical))
                  (\kinds -> G.foldE (G.firstOrderWith mismatch kinds) before canonical)
  case quotient of
    Left message ->
      if projectedErrors
        then Right (LocalRejected (diagnostic message))
        else Left message
    Right skeleton -> case closeLocalQuotientUsing scopeLift solver current before skeleton fresh of
      Left message -> Right (LocalNeedsComponent message skeleton)
      Right result ->
        if L.not projectedErrors
          then Right result
          else case result of
            LocalSolved solved -> case demand of
              SourcePayloads proof -> seq proof (Right result)
              CompareSurvivors ->
                G.bindE
                  projection
                  ( \(_, _, originals, _) ->
                      G.bindE
                        (compareExpandedSurvivors (graph solved) originals)
                        (\_ -> Right result)
                  )
            _ -> Right result

-- The projected restoration compares nodes that survive, in ascending
-- original identity order. Keep that demand on constructor names and kinds
-- when returning the local fast result, without a second unification or
-- constructing the compact graph. Deleted nodes and unrelated components
-- must not acquire new demand.
compareExpandedSurvivors :: Graph -> [(Int, Node)] -> Either String ()
compareExpandedSurvivors solved =
  G.mapE_
    ( \(identity, previous) ->
        case IM.lookup identity (G.nodes solved) of
          Nothing -> Right ()
          Just current -> seq (G.equalNode previous current) (Right ())
    )

-- Several quotient passes ask for images in the same immutable graph.
-- Share each visited branch and the final representative of a queried alias.
localAliasImage :: Graph -> (Int -> Int)
localAliasImage skeleton =
  let search tree = case tree of
        IntMapNil -> \n -> n
        IntMapTip key next ->
          let winner = G.resolve skeleton next
           in \n -> if n == key then winner else n
        IntMapBin _ prefix left right ->
          let below = search left; above = search right
           in \n -> if IT.left n prefix then below n else above n
   in case G.links skeleton of IntMap aliases -> search aliases

closeLocalQuotientUsing :: (Int -> Int -> Bool) -> Solver -> Graph -> Graph -> Graph -> [(Int, Node)] -> Either String LocalUnification
closeLocalQuotientUsing scopeLift solver current before skeleton fresh = do
  let image = localAliasImage skeleton
      aliases = G.links skeleton
      classes =
        IM.foldlWithKey
          ( \found n _ ->
              let winner = image n
               in IM.insert winner (n : IM.findWithDefault [winner] winner found) found
          )
          IM.empty
          aliases
      members = \n -> IM.findWithDefault [n] n classes
      filled = \n ->
        L.not (G.isBottom (G.tag (G.nodeAt skeleton n)))
          && L.any (\original -> G.isBottom (G.tag (G.nodeAt before original))) (members n)
      grafted =
        L.foldlStrict
          ( \seen n ->
              if filled n
                then G.reachableVisit skeleton seen (G.children (G.tag (G.nodeAt skeleton n)))
                else seen
          )
          IS.empty
          (IM.keys classes)
      merged = IS.fromList (IM.keys classes)
      first = G.nextId (graph solver)
      freshIndexes = L.foldlStrict addNode (mkSolver current IM.empty IM.empty (scopeIndex solver)) fresh
      -- The fragment has no edge to the old graph except its binder scope.
      -- That Gen cannot be merged or reached from a type graft. Read each
      -- affected node's reverse edges from its own index until publication.
      reverseEdges index n =
        IM.findWithDefault
          IS.empty
          n
          (index (if n < first then solver else freshIndexes))
      users index =
        IM.foldlWithKey
          ( \found n _ ->
              IS.union found (reverseEdges index n)
          )
          IS.empty
          aliases
      scopes = scopeIndex solver
      candidates widened n =
        let originals =
              IS.fromList
                ( L.map
                    image
                    ( L.concatMap
                        (\original -> L.maybeToList (G.binder (G.nodeAt before original)))
                        (members n)
                    )
                )
         in if IS.member n widened
              then
                L.foldlStrict
                  ( \found original ->
                      L.foldlStrict
                        (\parents p -> IS.insert (image p) parents)
                        found
                        (IS.toList (reverseEdges structuralParents original))
                  )
                  originals
                  (members n)
              else originals
      binderAt placements n = case IM.lookup n placements of
        Nothing -> G.mapMaybeInt image (G.binder (G.nodeAt skeleton n))
        Just parent -> Just parent
      hasAncestor placements ancestor n =
        if ancestor == n
          then True
          else
            if G.isGen (G.tag (G.nodeAt skeleton n))
              then scopeContains scopes ancestor n
              else case binderAt placements n of
                Nothing -> False
                Just parent -> hasAncestor placements ancestor parent
      binderChanged placements n =
        let parent = binderAt placements n
         in L.any
              ( \original ->
                  L.not
                    (G.equalMaybeInt (G.mapMaybeInt image (G.binder (G.nodeAt before original))) parent)
              )
              (members n)
      -- Every legal lift shortens an old binder path modulo aliases. Its
      -- new binding descendants are among the old descendants of its class.
      missingDomination placements seen missing pending = case pending of
        [] -> missing
        n : rest ->
          if IS.member n seen
            then missingDomination placements seen missing rest
            else
              let checkChild found originalChild =
                    let child = image originalChild
                     in case binderAt placements child of
                          Just parent -> if hasAncestor placements parent n then found else IS.insert child found
                          Nothing -> IS.insert child found
                  fromChildren = L.foldlStrict checkChild missing (G.children (G.tag (G.nodeAt skeleton n)))
                  descendants =
                    L.foldlStrict
                      ( \more original ->
                          L.foldlStrict
                            (\pendingChildren child -> image child : pendingChildren)
                            more
                            (IS.toList (reverseEdges bindingChildren original))
                      )
                      rest
                      (members n)
               in missingDomination placements (IS.insert n seen) fromChildren descendants
      place widened = do
        let rebound = IS.toList (IS.union merged widened)
            plan =
              LocalBinders
                skeleton
                scopes
                (IM.fromDistinctAscList (L.map (\n -> (n, IS.toList (candidates widened n))) rebound))
        placements <-
          G.foldE
            (\known n -> L.mapEither L.snd (placeLocalBinder plan IS.empty known n))
            IM.empty
            rebound
        let lifted = L.filter (binderChanged placements) rebound
            missing = missingDomination placements IS.empty IS.empty lifted
            more = IS.difference (IS.intersection missing grafted) widened
        if IS.size missing == 0
          then Right placements
          else
            -- A file batch can expose one more lift at every level of a
            -- deep type. On the first miss include all grafted descendants,
            -- exactly the nodes for which the full rebinder adds structural
            -- parents. This closes the plan in at most one more pass.
            -- Small expansion copies retain their demand-driven frontier.
            if IS.size more == 0
              then Left "ill-dominated local edge"
              else place (if L.null fresh then grafted else IS.union widened more)
  -- Each new structural cycle goes through a merged class.
  _ <- G.kindsAt skeleton (IM.keys classes)
  -- A singleton starts with its original binder's image. Compute a closed
  -- plan before checking permissions or patching indexes. Only a graft
  -- descendant can gain structural parent candidates.
  placements <- place IS.empty
  checked <-
    G.foldE
      ( \known n ->
          G.foldE
            ( \result original -> case result of
                Nothing -> Right Nothing
                Just cache -> localLiftProvenWithPaths scopeLift before skeleton (IM.member n classes) n (IM.get n placements) cache original
            )
            known
            (members n)
      )
      (Just (IM.empty, IS.empty))
      (IM.keys placements)
  permissions <- case checked of
    Just _ -> Right (Right ())
    Nothing ->
      checkLocalPermissions
        before
        skeleton
        ( \n ->
            IS.union
              (IM.findWithDefault IS.empty n (bindingChildren solver))
              (IM.findWithDefault IS.empty n (bindingChildren freshIndexes))
        )
        classes
        placements
  case permissions of
    Left message -> Right (LocalRejected message)
    Right _ ->
      let touched =
            IS.union
              placedIds
              (IS.union (users structuralParents) (users bindingChildren))
          survivors =
            L.filter
              (\n -> IM.notMember n aliases)
              (L.takeWhile (\n -> n < first) (IS.toList touched))
          -- The quotient mutates a winner's tag, discards its aliases, and
          -- may place a surviving binder. Every other old node retains its
          -- outgoing edges after their destination keys have been renamed.
          oldIds keys = L.takeWhile (\n -> n < first) (IS.toList keys)
          placedIds = IS.fromList (IM.keys placements)
          editIds = IS.union merged placedIds
          removed =
            L.map
              ( \n ->
                  let v = G.nodeAt before n
                   in (n, G.mkNode (G.mapTag image (G.tag v)) (G.mapMaybeInt image (G.binder v)) (G.flag v))
              )
              (oldIds (IS.union editIds (IS.fromList (IM.keys aliases))))
          -- Incoming edges can change even for a singleton class. Its original
          -- flag is already on the surviving node. Force the new binder identity
          -- before publishing it so a live edge cannot retain the old quotient.
          replacement n =
            let v = G.nodeAtRepresentative skeleton n n
                newFlag = case IM.lookup n classes of
                  Nothing -> G.flag v
                  Just originals ->
                    if L.any
                      ( \original ->
                          G.equalFlag
                            (G.flag (G.nodeAtRepresentative before original original))
                            Rigid
                      )
                      originals
                      then Rigid
                      else Flexible
                parent = binderAt placements n
                strictParent = case parent of Nothing -> Nothing; Just key -> seq key parent
             in (n, G.mkNode (G.mapTag image (G.tag v)) strictParent newFlag)
          -- All incoming edges of an alias acquire the same destination.
          -- Move their source set once, then patch the outgoing edges of each
          -- changed or deleted node against that renamed index.
          moveIncoming index alias _ = case IM.lookup alias index of
            Nothing -> index
            Just sources -> IM.insertWith IS.union (image alias) sources (IM.delete alias index)
          renameIndex index = IM.foldlWithKey moveIncoming index aliases
          renamed =
            mkSolver
              current
              (renameIndex (structuralParents solver))
              (renameIndex (bindingChildren solver))
              scopes
          changed = L.map replacement survivors
          retainedFresh =
            L.map
              (\entry@(n, _) -> if IS.member n touched then replacement n else entry)
              (L.filter (\(n, _) -> IM.notMember n aliases) fresh)
          published = G.nodesFromDistinctAscList (L.append changed retainedFresh)
          result =
            G.mkGraph
              (IM.union published (G.nodes skeleton))
              (IM.union aliases (G.links current))
              (G.nextId current)
          -- Share the exact replacements already materialized for the graph.
          indexedEdits = L.map (\n -> (n, IM.get n published)) (oldIds editIds)
       in Right
            ( LocalSolved
                ( withGraph
                    result
                    ( patchIndexedNodes
                        renamed
                        removed
                        (L.append indexedEdits retainedFresh)
                    )
                )
            )

data LocalBinders = LocalBinders Graph ScopeIndex (IntMap [Int])

data LocalBinderPath = LocalBinderPath [Int] Int

placeLocalBinder :: LocalBinders -> IntSet -> IntMap Int -> Int -> Either String (Int, IntMap Int)
placeLocalBinder plan@(LocalBinders skeleton _ _) active known n =
  placeLocalBinderWith plan active known n (G.nodeAt skeleton n)

placeLocalBinderWith :: LocalBinders -> IntSet -> IntMap Int -> Int -> Node -> Either String (Int, IntMap Int)
placeLocalBinderWith plan@(LocalBinders skeleton _ candidates) active known n v =
  case IM.lookup n known of
    Just parent -> Right (parent, known)
    Nothing -> case IM.lookup n candidates of
      Nothing -> case G.binder v of
        Nothing -> Left "missing local binder"
        Just parent -> Right (G.resolve skeleton parent, known)
      Just wanted ->
        if IS.member n active
          then Left "cyclic local binder candidates"
          else do
            (parent, next) <- chooseLocalBinder plan (IS.insert n active) known wanted
            _ <- G.validateNodeBinder skeleton (n, G.mkNode (G.tag v) (Just parent) (G.flag v))
            Right (G.strictPair parent (IM.insert n parent next))

chooseLocalBinder :: LocalBinders -> IntSet -> IntMap Int -> [Int] -> Either String (Int, IntMap Int)
chooseLocalBinder plan@(LocalBinders _ scopes _) active known wanted = case wanted of
  [] -> Left "missing local binder candidates"
  [first] -> Right (first, known)
  first : rest -> do
    (path, next) <- localBinderPath plan active known first
    (LocalBinderPath common scope, placed) <-
      G.foldE
        ( \(prior, table) candidate -> do
            (path, updated) <- localBinderPath plan active table candidate
            Right (commonLocalBinderPath scopes prior path, updated)
        )
        (path, next)
        rest
    Right (case common of [] -> scope; parent : _ -> parent, placed)

localBinderPath :: LocalBinders -> IntSet -> IntMap Int -> Int -> Either String (LocalBinderPath, IntMap Int)
localBinderPath plan@(LocalBinders skeleton _ _) active known n =
  let node = G.nodeAt skeleton n
   in if G.isGen (G.tag node)
        then Right (LocalBinderPath [] n, known)
        else do
          (parent, next) <- placeLocalBinderWith plan active known n node
          (LocalBinderPath path scope, placed) <- localBinderPath plan active next parent
          Right (LocalBinderPath (n : path) scope, placed)

commonLocalBinderPath :: ScopeIndex -> LocalBinderPath -> LocalBinderPath -> LocalBinderPath
commonLocalBinderPath scopes (LocalBinderPath left a) (LocalBinderPath right b) =
  if a /= b
    then LocalBinderPath [] (scopeLCA scopes a b)
    else LocalBinderPath (commonBinderSuffix left right) a

-- Paths in the placed binding tree share a suffix after their first common
-- ancestor. Align their depths once, then walk in lockstep. Return the
-- existing right suffix so no ancestor list is copied. Equal starting nodes
-- keep their constant-time path and do not force either tail.
commonBinderSuffix :: [Int] -> [Int] -> [Int]
commonBinderSuffix left right = case (left, right) of
  (a : _, b : _) ->
    if a == b
      then right
      else
        let excess = L.length left - L.length right
         in if excess >= 0
              then alignedBinderSuffix (L.drop excess left) right
              else alignedBinderSuffix left (L.drop (0 - excess) right)
  _ -> []

alignedBinderSuffix :: [Int] -> [Int] -> [Int]
alignedBinderSuffix left right = case (left, right) of
  (a : as, b : bs) -> if a == b then right else alignedBinderSuffix as bs
  _ -> []

-- A failed path sends the entire quotient to the full permission check.
-- Only successful paths need caching. Keep the climb tail recursive and
-- consult only previous proofs: the pending prefix cannot prove itself.
proveFlexiblePath :: Graph -> IntSet -> Node -> Maybe IntSet
proveFlexiblePath before known =
  let visit pending node = case node of
        Node (GGen _) _ _ -> Just pending
        Node _ _ Rigid -> Nothing
        Node _ Nothing Flexible -> Just pending
        Node _ (Just parent) Flexible ->
          if IS.member parent known
            then Just pending
            else
              let next = IS.insert parent pending
               in seq next (visit next (G.nodeAt before parent))
   in visit known

-- A single lift accepts only the caller's ancestor cache. Flexible paths
-- belong to one immutable quotient and must not escape that traversal.
localLiftProvenUsing ::
  (Int -> Int -> Bool) ->
  Graph ->
  Graph ->
  Bool ->
  Int ->
  Int ->
  IntMap IntSet ->
  Int ->
  Either String (Maybe (IntMap IntSet))
localLiftProvenUsing scopeLift before skeleton merged winner parent cache original =
  L.mapEither
    (L.mapOptional L.fst)
    (localLiftProvenWithPaths scopeLift before skeleton merged winner parent (cache, IS.empty) original)

localLiftProvenWithPaths ::
  (Int -> Int -> Bool) ->
  Graph ->
  Graph ->
  Bool ->
  Int ->
  Int ->
  (IntMap IntSet, IntSet) ->
  Int ->
  Either String (Maybe (IntMap IntSet, IntSet))
localLiftProvenWithPaths scopeLift before skeleton merged winner parent (cache, paths) original =
  let old = G.nodeAt before original
      direct = G.equalMaybeInt (G.mapMaybeInt (G.resolve skeleton) (G.binder old)) (Just parent)
      fillsBottom = G.isBottom (G.tag old) && L.not (G.isBottom (G.tag (G.nodeAt skeleton winner)))
      -- An unchanged singleton has no permission obligation. Otherwise a
      -- rigid node cannot be Red, and a flexible path stays flexible when
      -- lifted. Only the immutable preimage is shared by all placements:
      -- cache its common ancestor paths for the duration of this quotient.
      permission =
        if (direct && L.not merged) || (G.equalFlag (G.flag old) Rigid && L.not fillsBottom)
          then Just paths
          else proveFlexiblePath before paths old
   in case permission of
        Nothing -> Right Nothing
        Just known ->
          if direct
            then Right (Just (cache, known))
            else do
              proven <- liftAncestorsUsing scopeLift before skeleton parent (IM.findWithDefault IS.empty parent cache) (G.binder old)
              let next = IM.insert parent proven cache
              seq next (Right (Just (next, known)))

-- A successful climb proves its intermediate binders for the same target.
-- The cache belongs to one expansion and its immutable quotient.
liftAncestors :: Graph -> Graph -> Int -> IntSet -> Maybe Int -> Either String IntSet
liftAncestors = liftAncestorsUsing noScopeLift

liftAncestorsUsing :: (Int -> Int -> Bool) -> Graph -> Graph -> Int -> IntSet -> Maybe Int -> Either String IntSet
liftAncestorsUsing scopeLift before skeleton wanted proven current = case current of
  Nothing -> Left "a node's binder cannot be lowered"
  Just n ->
    -- A positive interval result covers only immutable, old Gen nodes.
    -- Other binders still follow their exact pre-quotient ancestry.
    if IS.member n proven || G.resolve skeleton n == wanted || scopeLift wanted n
      then Right proven
      else do
        found <- liftAncestorsUsing scopeLift before skeleton wanted proven (G.binder (IM.get n (G.nodes before)))
        let next = IS.insert n found
        seq next (Right next)

checkLocalPermissions ::
  Graph ->
  Graph ->
  (Int -> IntSet) ->
  IntMap [Int] ->
  IntMap Int ->
  Either String (Either String ())
checkLocalPermissions before skeleton oldChildren classes placements = do
  let classMembers = IM.mapWithKey (\n _ -> IM.findWithDefault [n] n classes) placements
      raise winner original =
        G.bindE
          (G.raisedBinderClimb before skeleton (IM.get winner placements) (G.binder (G.nodeAt before original)))
          (\parent -> Right (original, parent))
  groups <- G.mapE (\(winner, originals) -> G.mapE (raise winner) originals) (IM.toList classMembers)
  let up = IM.fromList (L.concat groups)
      changed =
        L.filter
          (\(n, parent) -> L.not (G.equalMaybeInt parent (G.binder (G.nodeAt before n))))
          (IM.toList up)
      indexChild n parent index = case parent of
        Nothing -> index
        Just p -> insertIndex p n index
      edgeChanges =
        L.foldlStrict
          ( \(removed, added) (n, parent) ->
              G.strictPair (indexChild n (G.binder (G.nodeAt before n)) removed) (indexChild n parent added)
          )
          (IM.empty, IM.empty)
          changed
      raisedChildren n =
        IS.toList
          ( IS.union
              (IS.difference (oldChildren n) (IM.findWithDefault IS.empty n (L.fst edgeChanges)))
              (IM.findWithDefault IS.empty n (L.snd edgeChanges))
          )
      -- Permissions are checked in the raised preimage. Tags, flags and
      -- identities stay original until the permissions on each class pass.
      raisedNodes =
        G.nodesFromDistinctAscList
          ( L.map
              ( \(n, parent) ->
                  let v = G.nodeAt before n in (n, G.mkNode (G.tag v) parent (G.flag v))
              )
              changed
          )
      raised = G.mkGraph (IM.union raisedNodes (G.nodes before)) (G.links before) (G.nextId before)
      originals = IM.keys up
      oldPermissions = G.permissionsAt before (\n -> IS.toList (oldChildren n)) originals
      raisedPermissions = G.permissionsAt raised raisedChildren originals
      newFlags = G.flagsIndex before classMembers
  Right
    ( do
        _ <-
          G.mapE_
            (G.checkOriginalPermission skeleton oldPermissions raisedPermissions newFlags up)
            (L.map (\n -> (n, G.nodeAt before n)) originals)
        G.mapE_ (G.checkMergePairs raisedPermissions up) (IM.elems classes)
    )

unifyPreparedFallback ::
  [(Int, Int)] ->
  Solver ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  Either String Solver
unifyPreparedFallback equations solver current first fresh =
  L.mapEither
    L.fst
    (unifyPreparedFallbackWith Uncached equations solver current first fresh)

unifyPreparedFallbackWith ::
  UnificationCache ->
  [(Int, Int)] ->
  Solver ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  Either String (Solver, UnificationCache)
unifyPreparedFallbackWith = unifyPreparedFallbackUsing G.unifyRaw

unifyPreparedFallbackUsing ::
  ([(Int, Int)] -> Graph -> Either String Graph) ->
  UnificationCache ->
  [(Int, Int)] ->
  Solver ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  Either String (Solver, UnificationCache)
unifyPreparedFallbackUsing solve cache equations solver current first fresh =
  unifyPreparedComponentWithUnify
    solve
    Nothing
    cache
    equations
    solver
    current
    first
    fresh
    (preparedFallbackProjection solver current first fresh)

unifyPreparedFromQuotient ::
  UnificationCache ->
  [(Int, Int)] ->
  Solver ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  Graph ->
  Either String (Solver, UnificationCache)
unifyPreparedFromQuotient cache equations solver current first fresh quotient =
  unifyPreparedComponentUsing
    (Just quotient)
    cache
    equations
    solver
    current
    first
    fresh
    (preparedFallbackProjection solver current first fresh)

unifyPreparedComponentWith ::
  UnificationCache ->
  [(Int, Int)] ->
  Solver ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  ( [(Int, Int)] ->
    Either
      String
      (Graph, [(Int, Int)], [(Int, Node)], (Rank.MapIndex Node, IntMap (Maybe Int), IntMap Int))
  ) ->
  Either String (Solver, UnificationCache)
unifyPreparedComponentWith = unifyPreparedComponentUsing Nothing

unifyPreparedComponentUsing ::
  Maybe Graph ->
  UnificationCache ->
  [(Int, Int)] ->
  Solver ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  ( [(Int, Int)] ->
    Either
      String
      (Graph, [(Int, Int)], [(Int, Node)], (Rank.MapIndex Node, IntMap (Maybe Int), IntMap Int))
  ) ->
  Either String (Solver, UnificationCache)
unifyPreparedComponentUsing = unifyPreparedComponentWithUnify G.unifyRaw

unifyPreparedComponentWithUnify ::
  ([(Int, Int)] -> Graph -> Either String Graph) ->
  Maybe Graph ->
  UnificationCache ->
  [(Int, Int)] ->
  Solver ->
  Graph ->
  Int ->
  [(Int, Node)] ->
  ( [(Int, Int)] ->
    Either
      String
      (Graph, [(Int, Int)], [(Int, Node)], (Rank.MapIndex Node, IntMap (Maybe Int), IntMap Int))
  ) ->
  Either String (Solver, UnificationCache)
unifyPreparedComponentWithUnify solve quotient cache equations solver current first fresh project =
  let canonical =
        L.map
          (\(a, b) -> (G.resolve current a, G.resolve current b))
          equations
   in G.bindE
        ( G.mapE_
            ( \n ->
                G.check
                  (IM.member n (G.nodes current))
                  ("missing graph node " ++ showInt n)
            )
            (L.concatMap G.equationNodes canonical)
        )
        ( \checked ->
            let pending = L.filter (\(a, b) -> L.not (a == b)) canonical
             in case pending of
                  [] -> Right (L.foldlStrict addNode (withGraph current solver) fresh, cache)
                  head : tail ->
                    G.bindE
                      (project pending)
                      ( \(local, localEquations, originals, (forward, scopes, stubs)) ->
                          let solvedComponent = case quotient of
                                Nothing -> solveProjectedUsing solve cache localEquations local
                                Just skeleton ->
                                  solveProjectedUsing
                                    ( \_ projected ->
                                        G.bindE
                                          (G.validateGraph projected)
                                          ( \_ ->
                                              G.finishUnification
                                                projected
                                                (projectQuotient current first projected originals forward scopes stubs skeleton)
                                          )
                                    )
                                    cache
                                    localEquations
                                    local
                           in G.bindE
                                solvedComponent
                                ( \(solved, updated) ->
                                    G.bindE
                                      ( G.mapE_
                                          ( \stub ->
                                              G.check
                                                ( matchesNode (G.nodes solved) stub (G.nodeAt local stub)
                                                    && G.resolve solved stub
                                                    == stub
                                                )
                                                "local unification changed a hidden scope root"
                                          )
                                          (IM.elems stubs)
                                      )
                                      ( \checkedStubs ->
                                          G.bindE
                                            (G.mapE_ (checkPreservedScope current solved forward scopes) originals)
                                            ( \checkedScopes ->
                                                L.mapEither
                                                  (\result -> (result, updated))
                                                  (restoreExpandedProjection solver current first originals forward (L.length originals) solved)
                                            )
                                      )
                                )
                      )
        )

-- Compaction preserves the first-order identity order. Scope rows and
-- hidden roots come from the projection because the equations merge types.
projectQuotient ::
  Graph ->
  Int ->
  Graph ->
  [(Int, Node)] ->
  Rank.MapIndex Node ->
  IntMap (Maybe Int) ->
  IntMap Int ->
  Graph ->
  Graph
projectQuotient current first projected originals forward scopes stubs skeleton =
  let compact n = expandedCompact first (G.nextId current) forward (G.resolve current n)
      aliases = G.links skeleton
      remaining = L.filter (\(n, _) -> IM.notMember n aliases) originals
      relabel (n, _) =
        let identity = compact n
         in if IM.member n scopes
              then (identity, G.nodeAt projected identity)
              else
                let node = G.nodeAt skeleton n
                 in ( identity,
                      G.mkNode
                        (G.mapTag compact (G.tag node))
                        (G.mapMaybeInt compact (G.binder node))
                        (G.flag node)
                    )
      links = IM.fromDistinctAscList (L.map (\(a, b) -> (compact a, compact b)) (IM.toList aliases))
      placeholders = L.map (\n -> (n, G.nodeAt projected n)) (IM.elems stubs)
   in G.mkGraph
        (G.nodesFromDistinctAscList (L.append (L.map relabel remaining) placeholders))
        links
        (G.nextId projected)

-- A closed arrow copied onto a scoped arrow with two distinct flexible
-- bottoms can only remove fresh nodes. The old endpoints keep their common
-- Gen binder, which already dominates every external structural parent.
-- Type binders of the fresh descendants remain inside the fragment. The
-- destination scope can therefore serve as the root of the compact solve.
closedArrowComponent :: Graph -> Int -> Int -> Int -> Int -> Maybe (IntMap Node)
closedArrowComponent current first scope root target =
  case G.tag (G.nodeAt current root) of
    GArr a b ->
      if a < first || b < first || a == b
        then Nothing
        else
          let gate = G.nodeAt current scope; arrow = G.nodeAt current target
           in if L.not (G.isGen (G.tag gate))
                then Nothing
                else case G.tag arrow of
                  GArr left right ->
                    if left == right
                      then Nothing
                      else
                        let x = G.nodeAt current left; y = G.nodeAt current right
                         in if scopedBottom scope x && scopedBottom scope y
                              then Just (IM.fromList [(scope, gate), (target, arrow), (left, x), (right, y)])
                              else Nothing
                  _ -> Nothing
    _ -> Nothing

-- A copied tree of *-kind arrows/bottoms/nullary constructors with every
-- child bound to its immediate structural parent needs no binder search.
-- Only the two roots grafted onto the old bottoms move to the scope; all
-- their descendants retain their immediate binding parent modulo aliases.
graftClosedArrowTree :: Solver -> Graph -> [(Int, Node)] -> Int -> Int -> Int -> IntMap Node -> Maybe Solver
graftClosedArrowTree = graftClosedArrowUsing False

graftClosedArrowUsing allowClosedCopy solver current fresh scope root target connected =
  case G.tag (G.nodeAt current root) of
    GArr a b -> case G.tag (IM.get target connected) of
      GArr left right ->
        let first = G.nextId (graph solver)
            treeNode (n, node) = case G.tag node of
              GBot -> True
              GCon _ [] -> True
              GArr x y -> directChild n x && directChild n y
              _ -> False
            directChild n child =
              child
                >= first
                && child
                < G.nextId current
                && G.equalMaybeInt (G.binder (G.nodeAt current child)) (Just n)
            freshId child = child >= first && child < G.nextId current
            -- The old arrow's two distinct bottoms and the copied root are
            -- flexible under the destination Gen. A fresh child bound to the
            -- copied root only moves up that flexible edge. A deeper binder
            -- keeps its image. A fresh bottom meeting an old bottom keeps the
            -- old GBot tag, so a direct GBotK uses the ordinary quotient.
            closedNode (n, v) =
              ( case G.binder v of
                  Nothing -> False
                  Just parent -> if n == root then parent == scope else freshId parent
              )
                && ( case G.tag v of
                       GArr _ _ -> True
                       GTyApp _ _ -> True
                       GCon _ _ -> True
                       GTyCon _ _ -> True
                       GBot -> True
                       GBotK _ -> n /= a && n /= b
                       _ -> False
                   )
                && L.all freshId (G.children (G.tag v))
            closedCopy = allowClosedCopy && L.all closedNode fresh
            rootNode = G.nodeAt current root
         in if L.not
              ( G.equalFlag (G.flag rootNode) Flexible
                  && G.equalMaybeInt (G.binder rootNode) (Just scope)
                  && (L.all treeNode fresh || closedCopy)
              )
              then Nothing
              else
                let image n = if n == root then target else if n == a then left else if n == b then right else n
                    edge n node =
                      G.mkNode
                        (G.mapTag image (G.tag node))
                        ( if n == a || n == b || G.equalMaybeInt (G.binder node) (Just root)
                            then Just scope
                            else G.mapMaybeInt image (G.binder node)
                        )
                        (G.flag node)
                    replacement n = edge n (G.nodeAt current n)
                    before = graph solver
                    leftNode = replacement a
                    rightNode = replacement b
                    retained =
                      L.map
                        (\(n, node) -> (n, edge n node))
                        (L.filter (\(n, _) -> n /= root && n /= a && n /= b) fresh)
                    nodes = G.insertNodeMap left leftNode (G.insertNodeMap right rightNode (G.nodes before))
                    aliases = IM.fromList [(root, target), (a, left), (b, right)]
                    result =
                      G.mkGraph
                        (IM.union (G.nodesFromDistinctAscList retained) nodes)
                        (IM.union aliases (G.links before))
                        (G.nextId current)
                    patched =
                      patchNodeEdges
                        right
                        (IM.get right connected)
                        rightNode
                        (patchNodeEdges left (IM.get left connected) leftNode solver)
                 in Just (withGraph result (L.foldlStrict addNode patched retained))
      _ -> Nothing
    _ -> Nothing

scopedBottom :: Int -> Node -> Bool
scopedBottom scope node = case node of
  Node GBot (Just owner) Flexible -> owner == scope
  _ -> False

instantiateExpandedPrepared :: Int -> Int -> Solver -> Either String Solver
instantiateExpandedPrepared source target solver =
  L.mapEither
    L.fst
    (instantiateExpandedWith Uncached source target solver)

instantiateExpandedWith :: UnificationCache -> Int -> Int -> Solver -> Either String (Solver, UnificationCache)
instantiateExpandedWith cache source target solver = runInstantiation (ExpandOne cache source target solver)

instantiateClosedPrepared source target solver =
  L.mapEither
    L.fst
    (instantiateClosedWith Uncached source target solver)

instantiateClosedWith cache source target solver = runInstantiation (CloseOne cache source target solver)

solveGenerated input equations steps = L.mapEither L.fst (runInstantiation (SolveGenerated input equations steps))

solveFileGraph input equations steps = L.mapEither L.fst (runInstantiation (SolveFileGraph input equations steps))

continueFileGraph previous exports input equations steps =
  L.mapEither
    L.fst
    (runInstantiation (ContinueFileGraph previous exports input equations steps))

solveGeneratedPretty input equations steps = L.mapEither L.fst (runInstantiationUsing True (SolveGenerated input equations steps))

solveFileGraphPretty input equations steps = L.mapEither L.fst (runInstantiationUsing True (SolveFileGraph input equations steps))

continueFileGraphPretty previous exports input equations steps =
  L.mapEither
    L.fst
    (runInstantiationUsing True (ContinueFileGraph previous exports input equations steps))

data InstantiationRequest
  = ExpandOne UnificationCache Int Int Solver
  | CloseOne UnificationCache Int Int Solver
  | SolveGenerated Graph [(Int, Int)] [SolveStep]
  | SolveFileGraph Graph [(Int, Int)] [SolveStep]
  | ContinueFileGraph Solver [Int] Graph [(Int, Int)] [SolveStep]

data InstantiationInput = Supplied Solver | Generated Solver SurvivorDemand

-- Only the generated request prepares a graph and can enter the certified fold.
-- Every step preserves the original generalization scopes and their binders.
runInstantiation = runInstantiationUsing False

runInstantiationUsing pretty request =
  let unifyGraph = if pretty then G.unifyRawPretty else G.unifyRaw
      current input = case input of Supplied s -> s; Generated s _ -> s
      closed input cache source target =
        let solver = current input
         in case groundGraft source target solver of
              Just grafted -> Right (grafted, cache)
              Nothing ->
                if groundInstance (graph solver) source target
                  then Right (solver, cache)
                  else expanded input cache source target
      -- Thread the solver and its matching cache directly. A projection
      -- carries the cache across unchanged. Stop at the first failed step.
      advance demand solver cache pending = case pending of
        [] -> Right (solver, cache)
        Instantiate (Edge source target) : rest ->
          case closed (Generated solver demand) cache source target of
            Left message -> Left message
            Right (next, following) -> advance demand next following rest
        ProjectCase fields : rest ->
          case projectCaseFields fields solver of
            Left message -> Left message
            Right next -> advance demand next cache rest
      expanded input cache source target =
        case expandedBatch False input cache source target of
          Right solved -> Right solved
          Left (usedBatch, message) ->
            if usedBatch
              then expandedSingle input cache source target
              else Left message
      expandedBatch usedBatch input cache source target =
        expandedCore
          Right
          (\msg -> Left (usedBatch, msg))
          (retryFreshArrowBatch usedBatch input cache source target)
          input
          cache
          source
          target
      expandedSingle input cache source target =
        expandedCore
          Right
          Left
          (retryFreshArrowSingle input cache source target)
          input
          cache
          source
          target
      retryFreshArrowSingle input cache source target solver first equations currentGraph currentFresh message =
        case G.findArrowAppConflicts currentGraph equations of
          [] -> Left message
          firstId : _ ->
            if firstId < first
              then case expandArrowInSolver firstId solver of
                Nothing -> Left message
                Just nextSolver ->
                  let nextInput = case input of
                        Supplied _ -> Supplied nextSolver
                        Generated _ known -> Generated nextSolver known
                   in expandedSingle nextInput cache source target
              else case expandArrowsInFresh [firstId] currentGraph currentFresh of
                Nothing -> Left message
                Just (nextCurrent, nextFresh) ->
                  case unifyPreparedFallbackUsing unifyGraph cache equations solver nextCurrent first nextFresh of
                    Right solved -> Right solved
                    Left nextMessage -> retryFreshArrowSingle input cache source target solver first equations nextCurrent nextFresh nextMessage
      retryFreshArrowBatch usedBatch input cache source target solver first equations currentGraph currentFresh message =
        case G.findArrowAppConflicts currentGraph equations of
          [] -> Left (usedBatch, message)
          [singleId] ->
            if singleId < first
              then
                if usedBatch && L.not (G.canSupplyArrowSteps currentGraph 2)
                  then Left (True, message)
                  else case expandArrowInSolver singleId solver of
                    Nothing -> Left (usedBatch, message)
                    Just nextSolver ->
                      let nextInput = case input of
                            Supplied _ -> Supplied nextSolver
                            Generated _ known -> Generated nextSolver known
                       in expandedBatch usedBatch nextInput cache source target
              else
                if usedBatch && L.not (G.canSupplyArrowSteps currentGraph 1)
                  then Left (True, message)
                  else case expandArrowsInFresh [singleId] currentGraph currentFresh of
                    Nothing -> Left (usedBatch, message)
                    Just (nextCurrent, nextFresh) ->
                      case unifyPreparedFallbackUsing unifyGraph cache equations solver nextCurrent first nextFresh of
                        Right solved -> Right solved
                        Left nextMessage -> retryFreshArrowBatch usedBatch input cache source target solver first equations nextCurrent nextFresh nextMessage
          firstId : moreIds ->
            let stepSingle =
                  if firstId < first
                    then
                      if usedBatch && L.not (G.canSupplyArrowSteps currentGraph 2)
                        then Left (True, message)
                        else case expandArrowInSolver firstId solver of
                          Nothing -> Left (usedBatch, message)
                          Just nextSolver ->
                            let nextInput = case input of
                                  Supplied _ -> Supplied nextSolver
                                  Generated _ known -> Generated nextSolver known
                             in expandedBatch usedBatch nextInput cache source target
                    else
                      if usedBatch && L.not (G.canSupplyArrowSteps currentGraph 1)
                        then Left (True, message)
                        else case expandArrowsInFresh [firstId] currentGraph currentFresh of
                          Nothing -> Left (usedBatch, message)
                          Just (nextCurrent, nextFresh) ->
                            case unifyPreparedFallbackUsing unifyGraph cache equations solver nextCurrent first nextFresh of
                              Right solved -> Right solved
                              Left nextMessage -> retryFreshArrowBatch usedBatch input cache source target solver first equations nextCurrent nextFresh nextMessage
             in case partitionArrowIds first [] [] (firstId : moreIds) of
                  (oldIds, freshIds) ->
                    if L.not (L.null oldIds)
                      then
                        if G.canSupplyArrowSteps currentGraph (2 * L.length oldIds)
                          then case expandArrowsInSolver oldIds solver of
                            Nothing -> Left (usedBatch, message)
                            Just nextSolver ->
                              let nextInput = case input of
                                    Supplied _ -> Supplied nextSolver
                                    Generated _ known -> Generated nextSolver known
                               in expandedBatch True nextInput cache source target
                          else stepSingle
                      else
                        if G.canSupplyArrowBatch currentGraph freshIds
                          then case expandArrowsInFresh freshIds currentGraph currentFresh of
                            Nothing -> Left (usedBatch, message)
                            Just (nextCurrent, nextFresh) ->
                              case unifyPreparedFallbackUsing unifyGraph cache equations solver nextCurrent first nextFresh of
                                Right solved -> Right solved
                                Left nextMessage -> retryFreshArrowBatch True input cache source target solver first equations nextCurrent nextFresh nextMessage
                          else stepSingle
      expandedCore ok failDirect onRetry input cache source target =
        let solver = current input
            checkedKinds = case input of Supplied _ -> False; Generated _ _ -> True
            demand = case input of Supplied _ -> CompareSurvivors; Generated _ known -> known
            expansion =
              if checkedKinds
                then expandUsing (G.expandPreparedRetaining G.preparedFrontierKinds)
                else expandPrepared
         in case expansion source target solver of
              Left msg -> failDirect msg
              Right (G.PreparedExpansion root _ frontier fresh current) ->
                let first = G.nextId (graph solver)
                    fragmentCheck = preparedFragmentCheck first
                    scopeLift = case input of Supplied _ -> noScopeLift; Generated s _ -> scopeContains (scopeIndex s)
                    prepared = checkedKinds
                    binders = IS.fromList (L.mapMaybe (\(_, node) -> G.binder node) fresh)
                    graftIndex = if prepared then PendingGraft fresh binders else IndexedGraft
                    indexed = L.foldlStrict addNode (withGraph current solver) (indexedRows graftIndex fresh)
                    equations = L.append frontier [(root, target)]
                    oldTarget = G.resolve current target
                    targetIsScope = G.isGen (G.tag (G.nodeAtRepresentative current oldTarget oldTarget))
                    scope = G.binder (G.nodeAt current root)
                    -- A certified copy under an old type binder fails the original
                    -- graph validation: that binder has no structural path to fresh IDs.
                    invalidTypeBinder = case scope of
                      Just destination ->
                        destination
                          < first
                          && L.not (G.isGen (G.tag (G.nodeAt current destination)))
                          && fragmentCheck root scope fresh (G.nextId current)
                      Nothing -> False
                    component = unifyPreparedFallbackUsing unifyGraph cache equations solver current first fresh
                    -- Admission is decided before any equation is processed. In an
                    -- admitted copy both the root and structural frontier are types:
                    -- prepare has already ruled out Gen nodes as structural children.
                    plan destination =
                      if L.not (localExpansionAdmissible fragmentCheck current destination fresh root)
                        then component
                        else do
                          result <- solveLocalExpansionDemandUsing pretty demand checkedKinds scopeLift True equations solver current fresh
                          case result of
                            LocalRejected message -> Left message
                            LocalSolved solved -> Right (solved, cache)
                            LocalNeedsComponent _ quotient ->
                              unifyPreparedFromQuotient cache equations solver current first fresh quotient
                    ordinary = case expansionBottomGraftUsing graftIndex fragmentCheck first target root frontier indexed of
                      Just grafted -> Right (grafted, cache)
                      Nothing -> case scope of
                        Nothing -> component
                        Just destination -> plan destination
                    attempt =
                      seq
                        (G.strictGraph current)
                        ( if invalidTypeBinder
                            then Left G.typeBinderContainmentError
                            else
                              if targetIsScope
                                then component
                                else
                                  if fallbackStageEligible first root oldTarget frontier current
                                    then
                                      seq
                                        (forceExpansionEdges fresh)
                                        ( if fallbackPrefixRejected
                                            current
                                            first
                                            (IM.fromList (L.map (\(original, proxy) -> (proxy, original)) frontier))
                                            [(root, oldTarget)]
                                            then case scope of
                                              Nothing -> component
                                              Just destination ->
                                                let closed =
                                                      if L.null frontier
                                                        then closedArrowComponent current first destination root oldTarget
                                                        else Nothing
                                                 in case closed of
                                                      Nothing -> plan destination
                                                      Just connected -> case graftClosedArrowUsing checkedKinds solver current fresh destination root oldTarget connected of
                                                        Just solved -> Right (solved, cache)
                                                        Nothing -> plan destination
                                            else ordinary
                                        )
                                    else ordinary
                        )
                 in case attempt of
                      Right solved -> ok solved
                      Left message ->
                        if invalidTypeBinder || targetIsScope
                          then failDirect message
                          else onRetry solver first equations current fresh message
      generated unifyInitial demandFor input equations steps = do
        prepared <- prepare input
        initial <- unifyInitial pretty equations prepared
        advance (demandFor (graph initial)) initial emptyUnificationCache steps
   in case request of
        ExpandOne cache source target solver -> expanded (Supplied solver) cache source target
        CloseOne cache source target solver -> closed (Supplied solver) cache source target
        SolveGenerated input equations steps -> generated solverUnifyUsing (\_ -> CompareSurvivors) input equations steps
        SolveFileGraph input equations steps -> generated unifyFileEquations sourcePayloads input equations steps
        ContinueFileGraph previous exports input equations steps ->
          let prevCount = IM.size (G.nodes (graph previous))
              addedCount = IM.size (G.nodes input) - prevCount
           in if prevCount >= 256 && addedCount >= 0 && addedCount * 4 <= prevCount
                then case prepareContinuation previous exports input of
                  Right prepared -> do
                    initial <- unifyFileEquations pretty equations prepared
                    advance (sourcePayloads (graph initial)) initial emptyUnificationCache steps
                  Left _ -> generated unifyFileEquations sourcePayloads input equations steps
                else generated unifyFileEquations sourcePayloads input equations steps
