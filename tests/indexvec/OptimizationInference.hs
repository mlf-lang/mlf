{-# LANGUAGE OverloadedStrings #-}
module OptimizationInference (run) where

import Control.Monad (filterM, forM_, unless)
import Data.Bits (testBit)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Bootstrap.Data as Data
import qualified Bootstrap.Elaborate as E
import qualified Bootstrap.Graph as G
import qualified Bootstrap.Graph.Solver as Solver
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.Types as T
import qualified Bootstrap.X.Type as XT
import qualified MLF.Host.Base as H

check :: (Eq a, Show a) => String -> a -> a -> IO ()
check label expected actual = unless (expected == actual) $
  fail (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

right :: String -> T.Either H.String a -> IO a
right label result = case result of
  T.Left message -> fail (label ++ ": " ++ H.unpack message)
  T.Right value -> pure value

-- This oracle uses the input adjacency list and host containers, independently
-- of both the production traversal and the certificate/rank representation.
postorder :: Map.Map H.Int [H.Int] -> H.Int -> [H.Int]
postorder edges root = snd (visit Set.empty root)
  where
    visit seen n
      | Set.member n seen = (seen, [])
      | otherwise = let
          child (prior, done) next = let (visited, suffix) = visit prior next
                                    in (visited, done ++ suffix)
          (visited, children) = foldl child (Set.insert n seen, []) (edges Map.! n)
        in (visited, children ++ [n])

orderingChecks :: IO ()
orderingChecks = do
  check "inference/order-empty-does-not-build-index" []
    (E.orderedBoundCandidates (error "empty built index") (error "empty read graph") 0 IS.empty)
  check "inference/order-singleton-does-not-build-index" [13]
    (E.orderedBoundCandidates (error "singleton built index") (error "singleton read graph") 0
      (IS.singleton 13))
  -- Every four-node DAG, with both edge orders and non-topological identities.
  -- All subsets of the reachable nodes exercise arbitrary binder selections.
  forM_ [0..63 :: Int] $ \mask -> forM_ [False, True] $ \backwards -> do
    let names = [91, -37, 600003, 2]
        pairs = [(a,b) | a <- [0..3], b <- [a+1..3]]
        rows = [(names !! a, order [names !! b | (bit,(x,b)) <- zip [0..] pairs,
                                              x == a, testBit mask bit]) | a <- [0..3]]
        order = if backwards then reverse else id
        edges = Map.fromList rows
        graph = G.mkGraph (IM.fromList [(n,T.Node (T.GCon "Tuple" cs) T.Nothing T.Flexible)
                                     | (n,cs) <- rows]) IM.empty 700000
        index = E.boundOrder graph
    forM_ names $ \root -> do
      let expected = postorder edges root
      forM_ (filterM (const [False,True]) expected) $ \wanted ->
        check "inference/root-local-postorder-for-all-small-dags"
          (filter (`elem` wanted) expected)
          (E.orderedBoundCandidates index graph root (IS.fromList wanted))
  let branchGraph = G.mkGraph (IM.fromList
        [(1,node (T.GArr 3 4)), (2,node (T.GArr 4 3)), (3,node T.GBot), (4,node T.GBot)])
        IM.empty 5
      node tag = T.Node tag T.Nothing T.Flexible
      sharedIndex = E.boundOrder branchGraph
  check "inference/shared-dag-keeps-first-roots-order" [3,4]
    (E.orderedBoundCandidates sharedIndex branchGraph 1 (IS.fromList [3,4]))
  check "inference/shared-dag-keeps-second-roots-reversed-order" [4,3]
    (E.orderedBoundCandidates sharedIndex branchGraph 2 (IS.fromList [3,4]))
  let repeatedGraph = G.mkGraph (IM.fromList
        [(1,node (T.GCon "Tuple" [4,3,4])), (3,node T.GBot), (4,node T.GBot)]) IM.empty 5
      E.BoundOrder repeatedCertificates _ = E.boundOrder repeatedGraph
  check "inference/repeated-structural-edge-selects-exact-fallback" False (IM.get 1 repeatedCertificates)
  check "inference/repeated-structural-edge-is-only-emitted-once" [4,3]
    (E.orderedBoundCandidates (E.boundOrder repeatedGraph) repeatedGraph 1 (IS.fromList [3,4]))
  let low = minBound + 11
      high = maxBound - 11
      graph = G.mkGraph (IM.fromList
        [(77,node (T.GArr 100 42)), (low,node T.GBot), (42,node T.GBot),
         (high,node (T.GGen 77))]) (IM.fromList [(100,101),(101,low)]) 200
      E.BoundOrder certificates _ = E.boundOrder graph
  check "inference/alias-resolved-tree-is-certified" True (IM.get 77 certificates)
  check "inference/signed-sparse-ids-use-structural-order" [low,42,77]
    (E.orderedBoundCandidates (E.boundOrder graph) graph 77 (IS.fromList [77,42,low]))

data TypeShape = Var H.Int | Bot | KindBot String | Arrow TypeShape TypeShape |
  Con String [TypeShape] | Apply TypeShape TypeShape | Forall H.Int TypeShape TypeShape
  deriving (Eq, Show)

typeShape :: T.XType -> TypeShape
typeShape ty = case ty of
  T.XVar (T.XTyVar n) -> Var n
  T.XBot -> Bot
  T.XBotKind kind -> KindBot (kindShape kind)
  T.XArrow a b -> Arrow (typeShape a) (typeShape b)
  T.XCon name children -> Con (H.unpack name) (map typeShape children)
  T.XApply a b -> Apply (typeShape a) (typeShape b)
  T.XForall (T.XTyVar n) bound body -> Forall n (typeShape bound) (typeShape body)

kindShape :: T.Kind -> String
kindShape kind = case kind of
  T.Star -> "*"
  T.KArrow a b -> "(" ++ kindShape a ++ "->" ++ kindShape b ++ ")"

-- A type tree with many two-child binders makes the old per-binder traversal
-- repeatedly visit the remaining chain. Alternate rigid leaves to exercise
-- filtering, and resolve one structural edge through two historical aliases.
quantifiedGraph :: H.Int -> H.Int -> Int -> T.Graph
quantifiedGraph offset stride depth = G.mkGraph (IM.fromList entries) aliases next
  where
    at n = offset + stride * fromIntegral n
    root = (at 0,T.Node (T.GGen (at 1)) T.Nothing T.Flexible)
    final = (at (2*depth+1),T.Node T.GBot (T.Just (at (2*depth-1))) T.Flexible)
    entry i =
      [(at (2*i+1),T.Node (T.GArr (if i == 0 then at (2*depth+4) else at (2*i+2))
                            (at (2*i+3)))
          (T.Just (at (if i == 0 then 0 else 2*i-1))) T.Flexible),
       (at (2*i+2),T.Node (if i `mod` 3 == 2 then T.GCon "Int" [] else T.GBot)
          (T.Just (at (2*i+1))) (if i `mod` 3 == 2 then T.Rigid else T.Flexible))]
    entries = root : final : concatMap entry [0..depth-1]
    aliases = IM.fromList [(at (2*depth+3),at 2),(at (2*depth+4),at (2*depth+3))]
    next = maximum (map fst entries ++ IM.keys aliases) + 1

translationChecks :: IO ()
translationChecks = forM_ [(0,1,9),(0,1,72),(-800003,10007,72)] $ \(offset,stride,depth) -> do
  initial <- right "inference/prepare-quantified-tree" (Solver.prepare (quantifiedGraph offset stride depth))
  solved <- right "inference/normalize-quantified-tree" (Solver.finishNormalized initial)
  let graph = Solver.solverGraph solved
      raw = E.prepareTypes graph
      sparse = E.prepareSolvedTypes solved
      dense = E.prepareValidatedSolvedTypes solved
      bounds context n = [(v,typeShape ty) | (T.XTyVar v,ty) <- E.boundsAtIn context n]
      contexts = [sparse,dense]
      ids = IM.keys (G.nodes graph) ++ IM.keys (G.links graph)
  check "inference/dense-context-selected-only-for-dense-identities"
    (depth >= 64 && stride == 1)
    (case dense of E.DenseTypeContext {} -> True; _ -> False)
  forM_ contexts $ \context -> forM_ ids $ \n -> do
    check "inference/quantifier-identities-flags-bounds-and-order" (bounds raw n) (bounds context n)
    unless (G.isGen (G.tag (G.nodeAt graph n))) $
      check "inference/exact-translated-type-through-historical-aliases"
        (typeShape (E.typeAtIn raw n)) (typeShape (E.typeAtIn context n))
  check "inference/complete-quantified-scheme"
    (typeShape (E.schemeTypeIn raw offset)) (typeShape (E.schemeTypeIn dense offset))

dagTranslationChecks :: IO ()
dagTranslationChecks = do
  let node tag parent flag = T.Node tag parent flag
      input = G.mkGraph (IM.fromList
        [(0,node (T.GGen 1) T.Nothing T.Flexible),
         (1,node (T.GArr 2 3) (T.Just 0) T.Flexible),
         (2,node (T.GArr 4 5) (T.Just 1) T.Flexible),
         (3,node (T.GArr 5 100) (T.Just 1) T.Flexible),
         (4,node T.GBot (T.Just 1) T.Flexible),
         (5,node (T.GCon "Int" []) (T.Just 1) T.Rigid)]) (IM.singleton 100 4) 101
  initial <- right "inference/prepare-shared-quantified-dag" (Solver.prepare input)
  solved <- right "inference/normalize-shared-quantified-dag" (Solver.finishNormalized initial)
  let graph = Solver.solverGraph solved
      raw = E.prepareTypes graph
      prepared = E.prepareSolvedTypes solved
      E.BoundOrder certificates _ = E.boundOrder graph
      bounds context n = [(v,typeShape ty) | (T.XTyVar v,ty) <- E.boundsAtIn context n]
  check "inference/solved-shared-dag-does-not-use-forest-ranks" False (IM.get 1 certificates)
  forM_ [0..5] $ \n ->
    check "inference/solved-shared-dag-preserves-bound-order-flags-and-types"
      (bounds raw n) (bounds prepared n)
  check "inference/solved-shared-dag-preserves-complete-scheme"
    (typeShape (E.schemeTypeIn raw 0)) (typeShape (E.schemeTypeIn prepared 0))

pathChecks :: IO ()
pathChecks = do
  let parents = Map.fromList [(n,if n < 4 then 0 else n `div` 2) | n <- [1..63 :: H.Int]]
      path 0 = []
      path n = n : path (parents Map.! n)
      paths = map path [0..63]
      original left = dropWhile (`notElem` left)
  forM_ paths $ \left -> forM_ paths $ \rightPath ->
    check "inference/linear-common-path-equals-membership-oracle-on-lawful-trees"
      (original left rightPath) (Solver.commonBinderSuffix left rightPath)
  check "inference/equal-head-keeps-lazy-constant-time-path" 7
    (head (Solver.commonBinderSuffix (7:error "forced equal left tail")
      (7:error "forced equal right tail")))
  let gen n parent = (n,T.Node (T.GGen n) parent T.Flexible)
      scopes = Solver.indexScopes (G.mkGraph (IM.fromList
        [gen 0 T.Nothing,gen 5 (T.Just 0),gen 8 (T.Just 5),gen 13 (T.Just 0)]) IM.empty 14)
      inspect (Solver.LocalBinderPath ns scope) = (ns,scope)
  check "inference/different-generalization-scopes-use-scope-lca" ([],0)
    (inspect (Solver.commonLocalBinderPath scopes
      (Solver.LocalBinderPath (error "forced first cross-scope path") 8)
      (Solver.LocalBinderPath (error "forced second cross-scope path") 13)))
  check "inference/ancestor-generalization-scope-is-retained" ([],5)
    (inspect (Solver.commonLocalBinderPath scopes
      (Solver.LocalBinderPath [3,2] 8) (Solver.LocalBinderPath [4] 5)))

-- Instantiate a shared variable at the tips of two deep branches into a tree
-- whose tips have distinct type binders. The actual local quotient must place
-- the merged variable at the common branch root, through commonLocalBinderPath.
localGraph :: H.Int -> H.Int -> H.Int -> (T.Graph,H.Int,H.Int,H.Int)
localGraph offset stride depth = (G.mkGraph (IM.fromList entries) aliases (at (targetBase+width)),at 2,at targetBase,at (targetBase+1))
  where
    at n = offset + stride * fromIntegral n
    width = 4*depth+6
    targetBase = 3+width
    node tag parent = T.Node (G.mapTag at tag) (maybe T.Nothing (T.Just . at) parent) T.Flexible
    tree base shared =
      [(base,node (T.GGen (base+1)) (Just 0)),
       (base+1,node (T.GArr (base+2) (base+2+2*depth)) (Just base))] ++
      concat [branch base shared side | side <- [0,1]] ++
      [(base+2+4*depth,node T.GBot (Just (if shared then base+1 else base+2+2*(depth-1))))] ++
      (if shared then [] else
        [(base+3+4*depth,node T.GBot (Just (base+2+2*depth+2*(depth-1))))])
    branch base shared side = concatMap entry [0..depth-1]
      where
        start = base+2+side*2*depth
        tip = base+2+4*depth + if shared then 0 else side
        entry i = [(start+2*i,node (T.GArr (start+2*i+1)
                                   (if i+1 == depth then tip else start+2*i+2))
                      (Just (if i == 0 then base+1 else start+2*i-2))),
                   (start+2*i+1,node T.GBot (Just (start+2*i)))]
    entries = [(at 0,node (T.GGen 1) Nothing),(at 1,node T.GBot (Just 0))] ++
      [(at n,v) | (n,v) <- tree 2 True ++ tree targetBase False]
    aliases = IM.fromList [(at (targetBase+width-1),at (targetBase+1))]

localSolveChecks :: IO ()
localSolveChecks = forM_ [(0,1,1),(0,1,8),(-1701,1031,12)] $ \(offset,stride,depth) -> do
  let (input,source,destination,target) = localGraph offset stride depth
  initial <- right "inference/prepare-two-deep-binding-branches" (Solver.prepare input)
  (root,_,frontier,expanded) <- right "inference/expand-shared-variable-at-both-tips"
    (Solver.expandedGraphPrepared source target initial)
  let first = G.nextId (Solver.solverGraph initial)
      fresh = Solver.allocatedNodes first (G.nextId expanded) (G.nodes expanded)
      equations = frontier ++ [(root,target)]
      same a b = G.nextId a == G.nextId b &&
        IM.eqIntMap G.equalNode (G.nodes a) (G.nodes b) && IM.eqIntMap (==) (G.links a) (G.links b)
  expected <- right "inference/general-unifier-reference-for-deep-lca" (G.unify equations expanded)
  local <- right "inference/deep-binding-paths-use-actual-local-solver"
    (Solver.unifyExpandedLocally equations initial expanded destination fresh root)
  actual <- right "inference/audit-deep-local-quotient" (Solver.finish local)
  check "inference/local-lca-preserves-complete-graph-links-binders-and-flags" True (same expected actual)

intMapDisjointChecks :: IO ()
intMapDisjointChecks = do
  let sets :: [[H.Int]]
      sets =
        [ [],
          [0],
          [-1],
          [minBound],
          [maxBound],
          [minBound, maxBound],
          [-1, 0, 1],
          [minBound, minBound + 1, -7, -1],
          [0, 1, 2, 3, 7, 8, 63, 64, 65],
          [-65, -64, -63, -2, 0, 64, maxBound - 1, maxBound],
          [1024, 1025, 2048, 4096],
          [1026, 2049, 4097, maxBound],
          [minBound, -4096, -1024, 1024, 4096]
        ]
      toMap ks = IM.fromList [(k, error ("disjoint/member forced value for " ++ show k)) | k <- ks]
  forM_ sets $ \xs -> do
    let mx = toMap xs
        sx = Set.fromList xs
    forM_ [minBound, minBound + 1, -64, -1, 0, 1, 64, 1024, 1026, maxBound] $ \probe ->
      check "intmap/member-direct-matches-set-without-forcing-value"
        (Set.member probe sx) (IM.member probe mx)
    forM_ sets $ \ys -> do
      let my = toMap ys
          expected = Set.disjoint sx (Set.fromList ys)
      check "intmap/disjoint-matches-set-oracle" expected (IM.disjoint mx my)
      check "intmap/disjoint-is-symmetric" (IM.disjoint mx my) (IM.disjoint my mx)

denseValidationTreeChecks :: IO ()
denseValidationTreeChecks = do
  let gen child parent = T.Node (T.GGen child) parent T.Flexible
      arr a b parent = T.Node (T.GArr a b) parent T.Flexible
      bot parent = T.Node T.GBot parent T.Flexible
      diagnostic result = case result of
        T.Left msg -> Just (H.unpack msg)
        T.Right _ -> Nothing
      -- 0 roots + a missing binder: root count must still report first.
      zeroRootMissing = G.mkGraph (IM.fromList
        [(0, gen 1 (T.Just 99)), (1, bot (T.Just 0))]) IM.empty 2
      -- 2 roots + a missing binder: root count must still report first.
      twoRootMissing = G.mkGraph (IM.fromList
        [(0, gen 1 T.Nothing), (1, gen 2 T.Nothing), (2, bot (T.Just 99))]) IM.empty 3
      -- 1 root + a missing binder.
      missingBinder = G.mkGraph (IM.fromList
        [(0, gen 1 T.Nothing), (1, bot (T.Just 99))]) IM.empty 2
      -- 1 root + a cycle in the binding tree (1 -> 2 -> 1).
      cyclicBinding = G.mkGraph (IM.fromList
        [(0, gen 1 T.Nothing), (1, arr 2 3 (T.Just 2)), (2, bot (T.Just 1)), (3, bot (T.Just 0))]) IM.empty 4
      -- Valid dense graph crossing the sign boundary (-2..2).
      signedDense = G.mkGraph (IM.fromList
        [(-2, gen (-1) T.Nothing),
         (-1, arr 0 1 (T.Just (-2))),
         (0, bot (T.Just (-1))),
         (1, arr 2 0 (T.Just (-1))),
         (2, bot (T.Just 1))]) IM.empty 3
      forgeCount count table = case table of
        T.IntMap T.IntMapNil -> table
        T.IntMap (T.IntMapTip key value) -> T.IntMap (T.IntMapBin count (key + 1) (T.IntMapTip key value) T.IntMapNil)
        T.IntMap (T.IntMapBin _ prefix left right) -> T.IntMap (T.IntMapBin count prefix left right)
      -- Valid 7-node graph whose IntMapBin root header count is forged to 70.
      forgedValidNodes = forgeCount 70 (IM.fromList
        [(0, gen 1 T.Nothing),
         (1, arr 2 3 (T.Just 0)),
         (2, bot (T.Just 1)),
         (3, bot (T.Just 1)),
         (4, bot (T.Just 0)),
         (5, bot (T.Just 0)),
         (6, bot (T.Just 0))])
      forgedValid = G.mkGraph forgedValidNodes IM.empty 7
      -- Cyclic 4-node graph (only 2 nodes reachable from root 0) whose IntMapBin
      -- root header count is forged down to 2 to match the reachable count.
      forgedCyclic = G.mkGraph (forgeCount 2 (G.nodes cyclicBinding)) IM.empty 4
  check "graph/dense-bounds-selected-for-signed-dense-graph" (Just (-2, 2))
    (case G.denseBounds signedDense of { T.Just pair -> Just pair; T.Nothing -> Nothing })
  check "graph/dense-zero-roots-precedes-missing-binder"
    (Just "graph must have one binding root") (diagnostic (G.validateGraph zeroRootMissing))
  check "graph/dense-two-roots-precedes-missing-binder"
    (Just "graph must have one binding root") (diagnostic (G.validateGraph twoRootMissing))
  check "graph/dense-missing-binder"
    (Just "missing binder") (diagnostic (G.validateGraph missingBinder))
  check "graph/dense-cyclic-binding-tree"
    (Just "cyclic binding tree") (diagnostic (G.validateGraph cyclicBinding))
  check "graph/dense-signed-valid-matches-sparse"
    (diagnostic (G.validateSparse signedDense)) (diagnostic (G.validateGraph signedDense))
  check "graph/dense-signed-valid-succeeds" Nothing (diagnostic (G.validateGraph signedDense))
  check "graph/dense-forged-count-valid-succeeds" Nothing (diagnostic (G.validateGraph forgedValid))
  check "graph/dense-forged-count-cyclic-rejected"
    (Just "cyclic binding tree") (diagnostic (G.validateGraph forgedCyclic))
  check "graph/export-counter-valid-empty" True (G.exportCounterValid (G.mkGraph IM.empty IM.empty minBound))
  check "graph/export-counter-valid-signed-boundary" True
    (G.exportCounterValid (G.mkGraph (IM.fromList [(-10, bot T.Nothing), (4, bot T.Nothing)]) (IM.singleton (-1) 4) 5))
  check "graph/export-counter-rejects-node-at-next-id" False
    (G.exportCounterValid (G.mkGraph (IM.fromList [(-10, bot T.Nothing), (5, bot T.Nothing)]) IM.empty 5))
  check "graph/export-counter-rejects-link-at-next-id" False
    (G.exportCounterValid (G.mkGraph (IM.fromList [(-10, bot T.Nothing)]) (IM.singleton 5 (-10)) 5))

xTypeAndDataChecks :: IO ()
xTypeAndDataChecks = do
  let scalar n = T.XCon n []
      int = scalar "Int"
      bool = scalar "Bool"
      var i = T.XVar (T.XTyVar i)
      kindDiag result = case result of
        T.Left msg -> Left (H.unpack msg)
        T.Right k -> Right (kindShape k)
      higherDecl = T.DataDeclK "Higher" [("f", T.KArrow T.Star T.Star), ("a", T.Star)]
        [T.ConstructorDecl "MkHigher" [T.Application (T.Parameter "f") (T.Parameter "a")]]
      wrapDecl = T.DataDecl "Wrap" [] [T.ConstructorDecl "MkWrap" [T.Applied "Higher" [T.Applied "[]" [], T.Applied "Int" []]]]
  ds <- right "data/validate-declarations-single-kind-map" (Data.validateDeclarations [wrapDecl, higherDecl])
  let bombBounds = error "closed XType unexpectedly forced bounds environment"
      closedMono = T.XArrow (T.XCon "[]" [T.XCon "[]" [T.XCon "[]" [int]]])
        (T.XCon "(,)" [T.XApply (scalar "[]") bool, T.XCon "Higher" [scalar "[]", int]])
      closedPoly = T.XForall (T.XTyVar 0) T.XBot
        (T.XForall (T.XTyVar 1) (T.XBotKind (T.KArrow T.Star T.Star))
          (T.XArrow (T.XApply (var 1) (var 0)) (T.XCon "[]" [var 0])))
      closedProj = T.XForall (T.XTyVar 0) T.XBot
        (T.XForall (T.XTyVar 1) (T.XArrow (var 0) int) (T.XArrow (var 0) (var 1)))
  check "xtype/closed-mono-skips-bounds-and-freevars" (Right "*") (kindDiag (XT.kindOf ds bombBounds closedMono))
  check "xtype/closed-poly-skips-bounds-and-freevars" (Right "*") (kindDiag (XT.kindOf ds bombBounds closedPoly))
  check "xtype/closed-projection-nested-arrow-skips-bounds" (Right "*") (kindDiag (XT.kindOf ds bombBounds closedProj))
  -- Open valid type with closed bound in bounds map exercises visitKind closed fast path.
  let openEnv = M.fromList XT.compareTyVar [(T.XTyVar 1, T.XArrow int bool), (T.XTyVar 2, scalar "[]")]
  check "xtype/open-valid-resolves-closed-bounds" (Right "*")
    (kindDiag (XT.kindOf ds openEnv (T.XArrow (var 1) (T.XApply (var 2) int))))
  -- Competing structural kind error (IO :: * -> * in arrow) + unbound free var 99:
  -- free-variable resolution must still fire BEFORE structural kind error.
  check "xtype/unbound-var-precedes-structural-kind-error" (Left "unbound type variable 99")
    (kindDiag (XT.kindOf ds M.empty (T.XArrow (scalar "IO") (var 99))))
  -- Cyclic var 2 precedes unbound var 9 in signed ascending order.
  let cyclicEnv = M.singleton (T.XTyVar 2) (var 2)
  check "xtype/cyclic-var-precedes-higher-unbound-var" (Left "cyclic type environment")
    (kindDiag (XT.kindOf ds cyclicEnv (T.XApply (var 9) (T.XArrow (var 2) (var 5)))))
  -- Capture-avoiding, shadowed, and non-free substitution using freeIn.
  let captureCase = XT.substitute (T.XTyVar 0) (var 1) (T.XForall (T.XTyVar 1) T.XBot (T.XArrow (var 0) (var 1)))
      shadowCase = XT.substitute (T.XTyVar 0) int (T.XForall (T.XTyVar 0) (var 0) (var 0))
      unusedBody = XT.substitute (T.XTyVar 0) int (T.XForall (T.XTyVar 1) (var 0) (T.XArrow (var 1) bool))
  check "xtype/substitute-avoids-capture" True
    (XT.alphaEq captureCase (T.XForall (T.XTyVar 2) T.XBot (T.XArrow (var 1) (var 2))))
  check "xtype/substitute-respects-shadowing-in-body-not-bound"
    (typeShape (T.XForall (T.XTyVar 0) int (var 0))) (typeShape shadowCase)
  check "xtype/substitute-skips-body-when-target-not-free"
    (typeShape (T.XForall (T.XTyVar 1) int (T.XArrow (var 1) bool))) (typeShape unusedBody)

localOrderingChecks :: IO ()
localOrderingChecks = do
  let node tag parent flag = T.Node tag parent flag
      flex tag = node tag T.Nothing T.Flexible
      smallGraph = G.mkGraph (IM.fromList
        [(1, flex (T.GArr 2 3)), (2, flex T.GBot), (3, flex T.GBot)]) IM.empty 4
      smallCtx = E.prepareTypes smallGraph
  -- Small subtrees (<= 64 nodes) must resolve via bounded local DFS without forcing LocalBoundOrder.
  check "inference/local-small-subtree-does-not-force-index" [2,3]
    (E.orderBoundCandidates (error "small root forced local bound order") smallCtx smallGraph 1 (IS.fromList [2,3]))
  -- Large dense reachable tree + large unreachable imported junk component (including shared/cyclic junk).
  let depth = 80
      chain = quantifiedGraph 0 1 depth
      junkBase = 500
      junkNodes = IM.fromList
        ([(junkBase + i, flex (T.GArr (junkBase + ((i + 1) `mod` 200)) (junkBase + ((i + 7) `mod` 200))))
         | i <- [0..199 :: H.Int]])
      combined = G.mkGraph (IM.union (G.nodes chain) junkNodes) (G.links chain) 800
  initial <- right "inference/prepare-dense-with-junk" (Solver.prepare chain)
  solved <- right "inference/normalize-dense-with-junk" (Solver.finishNormalized initial)
  let solvedGraph = Solver.solverGraph solved
      solvedBindings = Solver.bindingChildren solved
      solvedCtx = E.prepareValidatedSolvedTypes solved
      denseLocal = E.localBoundOrder solvedCtx (T.Just solvedBindings) solvedGraph
  check "inference/large-dense-reachable-subgraph-selects-dense-order" True
    (case denseLocal of E.DenseBoundOrder {} -> True; _ -> False)
  let withJunkGraph = G.mkGraph (IM.union (G.nodes solvedGraph) junkNodes) (G.links solvedGraph) 900
      withJunkCtx = E.prepareTypesWith (T.Just solvedBindings) withJunkGraph
      junkLocal = E.localBoundOrder withJunkCtx (T.Just solvedBindings) withJunkGraph
      fullRef = E.boundOrder solvedGraph
  forM_ (IM.keys (G.nodes solvedGraph)) $ \n -> do
    let root = E.boundRoot n (G.nodeAt solvedGraph n)
        cands = IM.findWithDefault IS.empty n solvedBindings
        eligible identity = let v = G.nodeAt solvedGraph identity in E.isFlexible (G.flag v) && not (G.isGen (G.tag v))
        wanted = IS.filter eligible cands
    check "inference/local-dense-order-matches-boundOrder"
      (E.orderedBoundCandidates fullRef solvedGraph root wanted)
      (E.orderBoundCandidates denseLocal solvedCtx solvedGraph root wanted)
    check "inference/local-order-ignores-unreachable-junk-components"
      (E.orderedBoundCandidates fullRef solvedGraph root wanted)
      (E.orderBoundCandidates junkLocal withJunkCtx withJunkGraph root wanted)
  -- Signed extreme IDs must not overflow high - low in dense check and must match exact postorder.
  let lo = minBound + 11
      hi = maxBound - 11
      extremeBindings = IM.singleton hi (IS.fromList [lo, 42, 77])
      extremeGraph = G.mkGraph (IM.fromList
        [(77, flex (T.GArr 100 42)), (lo, flex T.GBot), (42, flex T.GBot), (hi, flex (T.GGen 77))])
        (IM.fromList [(100, 101), (101, lo)]) 200
      extremeCtx = E.prepareTypesWith (T.Just extremeBindings) extremeGraph
      extremeOrder = E.localBoundOrder extremeCtx (T.Just extremeBindings) extremeGraph
  check "inference/extreme-signed-ids-select-sparse-local-order" True
    (case extremeOrder of E.SparseBoundOrder {} -> True; _ -> False)
  check "inference/extreme-signed-ids-match-postorder" [lo, 42, 77]
    (E.orderBoundCandidates extremeOrder extremeCtx extremeGraph 77 (IS.fromList [77, 42, lo]))
  -- Deterministic pseudo-random DAGs across small, medium, and large (>64, >=128) sizes,
  -- mixing trees, shared diamonds, repeated edges, and aliases.
  let lcg s = (s * 6364136223846793005 + 1442695040888963407) `mod` 2147483647
      takeRand 0 _ = []
      takeRand k s = let s' = lcg s in s' : takeRand (k - 1) s'
  forM_ ([1..24 :: Int]) $ \seed -> do
    let size = case seed `mod` 3 of { 0 -> 150; 1 -> 80; _ -> 18 }
        stride = if seed `mod` 4 == 0 then 997 else 1
        offset = if seed `mod` 5 == 0 then (-50000) else 0
        nid i = offset + stride * fromIntegral i
        rands = takeRand (size * 4) (seed * 7919 + 17)
        mkNode i =
          let r1 = rands !! (i * 3)
              r2 = rands !! (i * 3 + 1)
              r3 = rands !! (i * 3 + 2)
              remN = size - 1 - i
              tag
                | remN <= 0 = T.GBot
                | seed `mod` 6 == 0 && i + 2 < size =
                    -- tree-like deep chain with occasional shared edge
                    T.GArr (nid (i + 1)) (nid (if r1 `mod` 13 == 0 then size - 1 else i + 2))
                | r1 `mod` 5 == 0 = T.GBot
                | r1 `mod` 5 == 1 = T.GCon "P" [nid (i + 1 + (r2 `mod` remN)), nid (i + 1 + (r3 `mod` remN)), nid (i + 1 + (r2 `mod` remN))]
                | otherwise = T.GArr (nid (i + 1 + (r2 `mod` remN))) (nid (i + 1 + (r3 `mod` remN)))
          in (nid i, flex tag)
        graph = G.mkGraph (IM.fromList (map mkNode [0..size - 1])) IM.empty (nid size + 10)
        refOrder = E.boundOrder graph
        roots = [nid 0, nid (size `div` 4), nid (size `div` 2)]
        bindings = IM.fromList [(r, IS.fromList (filter (\x -> x `mod` 2 == 0) (G.orderedBelow graph r))) | r <- roots]
        ctx = E.prepareTypesWith (T.Just bindings) graph
        locOrder = E.localBoundOrder ctx (T.Just bindings) graph
    forM_ roots $ \r -> do
      let cands = IM.findWithDefault IS.empty r bindings
          expected = filter (\x -> IS.member x cands) (G.orderedBelow graph r)
      check ("inference/random-dag-local-order-seed-" ++ show seed)
        expected
        (E.orderBoundCandidates locOrder ctx graph r cands)
      check ("inference/random-dag-boundOrder-seed-" ++ show seed)
        expected
        (E.orderedBoundCandidates refOrder graph r cands)

run :: IO ()
run = do
  orderingChecks
  localOrderingChecks
  translationChecks
  dagTranslationChecks
  pathChecks
  localSolveChecks
  intMapDisjointChecks
  denseValidationTreeChecks
  xTypeAndDataChecks
