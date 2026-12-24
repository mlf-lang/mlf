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
import qualified Bootstrap.InferenceUnit as Inference
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.Types as T
import qualified Bootstrap.X.Check as XC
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

groundCaptureChecks :: IO ()
groundCaptureChecks = do
  let var = Inference.GroundVar
      arrow = Inference.GroundArrow
      bind = Inference.GroundLocal (T.XName 0 "capture")
      rigid = Inference.GroundRigid (T.XTyVar 99)
      state = Inference.GroundState 160 (IM.fromList
        [(2,var 6),(6,var 9),(47,arrow (var 8) (var 64)),(87,Inference.GroundCon "Int" [])]) IM.empty 0
      base = Inference.GroundContext Inference.GroundGeneralizeLets Data.emptyDataEnv []
      named = M.singleton "poly" (Inference.GroundGeneric (T.XName 1 "poly") [64] (arrow (var 47) rigid))
      local = Inference.GroundLocals (IM.singleton 7 (bind (Inference.GroundApply (var 2) (var 71)))) base
      global = M.singleton 3 (bind (arrow (var 64) rigid))
      ty = arrow (var 2) (Inference.GroundCon "Bundle" [var 47,var 71,Inference.GroundApply (var 8) (var 99),var 87])
  -- A name captures 8 but quantifies 64. A slot captures 9 through the
  -- chain 2 -> 6 -> 9 and captures 71 directly. Only the global captures
  -- 64. The rigid variable with identity 99 never captures the unifier 99.
  forM_ [0..7 :: Int] $ \mask -> do
    let scope = if testBit mask 1 then local else base
        globals = if testBit mask 2 then global else M.empty
        names = if testBit mask 0 then named else M.empty
        free = [i | (i,bit) <- [(8,0),(9,1),(64,2),(71,1)], not (testBit mask bit)] ++ [99]
    check ("inference/ground-captures-" ++ show mask) free
      (Inference.groundLocalVariables scope globals names state ty)
  check "inference/captured-name-stops-before-slots" []
    (Inference.groundLocalVariables (error "forced slots") (error "forced globals") named state (var 8))
  check "inference/captured-slot-stops-before-globals" []
    (Inference.groundLocalVariables local (error "forced globals") M.empty state (var 2))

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

-- Force both sides of the speculative traversal budget. The short
-- path must not demand the shared graph index. The long path must
-- discard its partial answer on both a tree and a shared subgraph.
budgetOrderingChecks :: IO ()
budgetOrderingChecks = do
  let node children = T.Node (T.GCon "Tuple" children) T.Nothing T.Flexible
      chain length' =
        [(i,[i+1]) | i <- [1..length'-1]] ++ [(length',[])]
      graph rows = G.mkGraph (IM.fromList [(i,node cs) | (i,cs) <- rows]) IM.empty 900
      selected = IS.fromList [1,4,180,192]
      short = graph (chain 192)
  check "inference/small-postorder-does-not-build-index" [192,180,4,1]
    (E.orderedBoundCandidates (error "forced shared index") short 1 selected)
  let checkLong label rows root = do
        let g = graph rows
            wanted = IS.fromList [1,4,180,192,193,300]
            reference = filter (\n -> IS.member n wanted) (postorder (Map.fromList rows) root)
        check (label ++ "/walk-exhausted") True
          (case E.localBoundOrder g wanted 192 IS.empty [] root of
             E.LargeWalk -> True
             _ -> False)
        check (label ++ "/complete-result") reference
          (E.orderedBoundCandidates (E.boundOrder g) g root wanted)
  checkLong "inference/rank-fallback" (chain 300) 1
  checkLong "inference/shared-postorder-fallback" ((0,[193,1,4]):chain 300) 0
  checkLong "inference/repeated-edge-budget" ((0,replicate 240 300 ++ [1]):chain 300) 0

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

sharedLookupChecks :: IO ()
sharedLookupChecks = do
  let gen = T.Node (T.GGen 3) (error "forced Gen binder") T.Rigid
      flex n = T.Node T.GBot (T.Just n) T.Flexible
      before = G.mkGraph (IM.fromList
        [(0,gen),(1,flex 0),(2,flex (-5)),(3,flex (-5)),
         (4,T.Node T.GBot (error "forced rigid binder") T.Rigid)])
        (IM.fromList [(-5,-2),(-2,1)]) 5
      prove known n = Solver.proveFlexiblePath before known (G.nodeAt before n)
      paths = case prove IS.empty 2 of
        T.Just first -> case prove first 3 of
          T.Just next -> IS.toList next
          _ -> error "second path failed"
        _ -> error "first path failed"
  check "inference/flexible-path-shares-alias-suffix-and-stops-at-rigid-gen" [-5,0] paths
  check "inference/rigid-path-stops-before-its-parent" False
    (case Solver.proveFlexiblePath before IS.empty (flex 4) of
       T.Nothing -> False
       T.Just _ -> True)
  let depth = 8192
      deep = G.mkGraph (IM.fromDistinctAscList
        ((0,T.Node T.GBot T.Nothing T.Flexible) : [(i,flex (i-1)) | i <- [1..depth]]))
        IM.empty (depth+1)
  check "inference/deep-flexible-path-retains-each-parent-once" depth
    (case Solver.proveFlexiblePath deep IS.empty (G.nodeAt deep depth) of
       T.Nothing -> -1
       T.Just known -> IS.size known)
  -- A failed path must still request full permission checking. An unchanged
  -- singleton does not need permission and must not demand that same path.
  let permissions = G.mkGraph (IM.fromList
        [(1,flex 4),(4,T.Node T.GBot (error "forced rigid binder") T.Rigid)]) IM.empty 5
      liftResult merged = case Solver.localLiftProvenWithPaths Solver.noScopeLift
          permissions permissions merged 1 4 (IM.empty,IS.empty) 1 of
        T.Right T.Nothing -> "fallback"
        T.Right (T.Just _) -> "proven"
        T.Left message -> H.unpack message
  check "inference/merged-flexible-under-rigid-needs-permission" "fallback" (liftResult True)
  check "inference/unchanged-singleton-skips-permission" "proven" (liftResult False)
  let cache = IM.singleton 8 (IS.singleton 9)
  check "inference/direct-lift-preserves-ancestor-cache" [9]
    (case Solver.localLiftProvenUsing Solver.noScopeLift permissions permissions False 1 4 cache 1 of
       T.Right (T.Just next) -> IS.toList (IM.get 8 next)
       _ -> [])
  let noScope = error "forced unused scope index"
      absent = Solver.LocalBinders G.emptyGraph noScope (IM.singleton 7 [0])
  (placed,_) <- right "inference/known-placement-does-not-force-missing-node"
    (Solver.placeLocalBinder absent IS.empty (IM.singleton 7 8) 7)
  check "inference/known-placement-retained" 8 placed
  check "inference/binder-cycle-precedes-node-lookup" "cyclic local binder candidates"
    (case Solver.placeLocalBinder absent (IS.singleton 7) IM.empty 7 of
       T.Left message -> H.unpack message
       T.Right _ -> "unexpected placement")
  let plan = Solver.LocalBinders before noScope IM.empty
  (Solver.LocalBinderPath ns scope,_) <- right "inference/local-binder-uses-canonical-parent"
    (Solver.localBinderPath plan IS.empty IM.empty 2)
  check "inference/binder-resolves-alias-before-climbing" ([2,1],0) (ns,scope)
  -- The smaller identity wins but inherits the left operand's binder and flag.
  let left = T.Node T.GBot (T.Just 9) T.Rigid
      concrete = T.GCon "Int" []
      graph = G.mkGraph (IM.fromList [(8,left),(2,T.Node concrete (T.Just 0) T.Flexible)])
        (IM.singleton (-1) 8) 10
      kinds = IM.fromList [(2,T.Star),(8,T.Star)]
  forM_ [G.firstOrder kinds, G.firstOrderValidated graph] $ \unify -> do
    merged <- right "inference/unify-from-historical-alias" (unify graph (-1,2))
    check "inference/old-left-node-supplies-binder-and-flag" True
      (G.equalNode (T.Node concrete (T.Just 9) T.Rigid) (G.nodeAt merged 2))
    check "inference/left-alias-follows-smaller-winner" 2 (G.resolve merged (-1))
    _ <- right "inference/equal-representatives-skip-both-node-reads" (unify G.emptyGraph (99,99))
    pure ()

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
      -- Non-Gen type binder (node 1) with 2-hop structural containment of leaf -1
      -- (via node 2). Because denseKindTree visits signed keys in ascending order,
      -- -1 is checked while node 1 is still DenseUnvisited, exercising the cold
      -- denseStructurally success branch rather than the DenseActive shortcut.
      coldTypeBinderValid = G.mkGraph (IM.fromList
        [(-1, bot (T.Just 1)),
         (0, gen 1 T.Nothing),
         (1, arr 2 2 (T.Just 0)),
         (2, arr (-1) (-1) (T.Just 1))]) IM.empty 3
      coldTypeBinderEscaped = G.mkGraph (IM.fromList
        [(0, gen 1 T.Nothing),
         (1, arr 2 2 (T.Just 0)),
         (2, bot (T.Just 1)),
         (3, bot (T.Just 1))]) IM.empty 4
      -- Host demand-order controls: dense validation must not force unused Kind
      -- payloads in GBotK (when caching known Star states) or before missing
      -- sibling checks in GCon.
      lazyUnusedKind = G.mkGraph (IM.fromList
        [(0, gen 1 T.Nothing),
         (1, G.mkNode (T.GBotK (errorWithoutStackTrace "unused-kind")) (T.Just 0) T.Flexible)]) IM.empty 2
      lazyGConMissingSibling = G.mkGraph (IM.fromList
        [(0, gen 1 T.Nothing),
         (1, G.mkNode (T.GCon "C" [2, 3]) (T.Just 0) T.Flexible),
         (2, G.mkNode (T.GBotK (errorWithoutStackTrace "unused-kind")) (T.Just 1) T.Flexible)]) IM.empty 4
      lazyGConLeftToRight = G.mkGraph (IM.fromList
        [(0, gen 1 T.Nothing),
         (1, G.mkNode (T.GCon "C" [2, 3]) (T.Just 0) T.Flexible),
         (2, G.mkNode (T.GBotK (T.KArrow T.Star T.Star)) (T.Just 1) T.Flexible),
         (3, G.mkNode (T.GBotK (errorWithoutStackTrace "later-kind")) (T.Just 1) T.Flexible)]) IM.empty 4
      -- Signed dense graph with node ID -1 as both sibling and parent (verifies
      -- intrusive 0-based slot sentinel -1 never collides with negative node IDs).
      signedNegOneSiblings = G.mkGraph (IM.fromList
        [(-3, gen (-2) T.Nothing),
         (-2, arr (-1) 0 (T.Just (-3))),
         (-1, arr 1 2 (T.Just (-2))),
         (0, bot (T.Just (-2))),
         (1, bot (T.Just (-1))),
         (2, bot (T.Just (-1)))]) IM.empty 3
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
  check "graph/dense-signed-neg-one-siblings-succeeds" Nothing (diagnostic (G.validateGraph signedNegOneSiblings))
  check "graph/dense-cold-type-binder-contained-matches-sparse"
    (diagnostic (G.validateSparse coldTypeBinderValid)) (diagnostic (G.validateGraph coldTypeBinderValid))
  check "graph/dense-cold-type-binder-contained-succeeds" Nothing (diagnostic (G.validateGraph coldTypeBinderValid))
  check "graph/dense-cold-type-binder-escaped-rejected"
    (diagnostic (G.validateSparse coldTypeBinderEscaped)) (diagnostic (G.validateGraph coldTypeBinderEscaped))
  check "graph/dense-cold-type-binder-escaped-is-error" True
    (case G.validateGraph coldTypeBinderEscaped of { T.Left _ -> True; T.Right _ -> False })
  check "graph/dense-lazy-unused-kind-matches-sparse"
    (diagnostic (G.validateSparse lazyUnusedKind)) (diagnostic (G.validateGraph lazyUnusedKind))
  check "graph/dense-lazy-unused-kind-succeeds" Nothing (diagnostic (G.validateGraph lazyUnusedKind))
  check "graph/dense-lazy-gcon-missing-sibling"
    (Just "missing graph node 3") (diagnostic (G.validateGraph lazyGConMissingSibling))
  check "graph/dense-lazy-gcon-left-to-right-matches-sparse"
    (diagnostic (G.validateSparse lazyGConLeftToRight)) (diagnostic (G.validateGraph lazyGConLeftToRight))
  check "graph/dense-lazy-gcon-left-to-right"
    (Just "legacy type constructor has a non-* argument") (diagnostic (G.validateGraph lazyGConLeftToRight))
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
  let primitiveOnly = T.DataEnv M.empty M.empty (error "primitive consulted user kinds")
      unusedArity = error "known constructor forced fallback arity"
  forM_ (M.toList Data.primitiveKinds) $ \(name, kind) ->
    check ("data/primitive-precedence-" ++ H.unpack name) (kindShape kind)
      (kindShape (Data.constructorKind primitiveOnly name unusedArity))
  forM_ [replicate 64 'A', replicate 65 'B', replicate 66 'C', replicate 17 '😀', "A\0B", ""] $ \text -> do
    let name = H.literal text
        higher = T.KArrow (T.KArrow T.Star T.Star) T.Star
        supplied = T.DataEnv M.empty M.empty (M.singleton name higher)
    check "data/declared-kind-with-nonprimitive-name" "((*->*)->*)"
      (kindShape (Data.constructorKind supplied name unusedArity))
    check "data/unknown-name-keeps-fallback-arity" "(*->(*->*))"
      (kindShape (Data.constructorKind Data.emptyDataEnv name 2))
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
  let unary = T.KArrow T.Star T.Star
      arrowDs = Data.withKinds [("Lift", T.KArrow unary T.Star), ("Partial", T.KArrow T.Star unary)]
      takes name x = T.XArrow (T.XCon name [x])
      chain = takes "[]" int . takes "[]" bool . takes "Lift" (scalar "[]")
      arrowResult = kindDiag . XT.kindOf arrowDs M.empty
      closedResult ty = case XT.closedKindIn arrowDs M.empty ty of
        T.Just k -> Just (kindShape k)
        T.Nothing -> Nothing
  check "xtype/adjacent-domains-change-kind-and-resume" (Right "*")
    (kindDiag (XT.kindOf arrowDs bombBounds (chain (takes "Lift" (scalar "IO") (takes "[]" int bool)))))
  check "xtype/adjacent-domains-resolve-each-binder" (Just "*")
    (closedResult (T.XForall (T.XTyVar 1) T.XBot (takes "[]" int (takes "[]" (var 1) bool))))
  check "xtype/adjacent-domains-reject-later-kind-mismatch" (Left "kind mismatch: expected * -> *, got *")
    (arrowResult (chain (takes "Lift" int bool)))
  check "xtype/adjacent-domains-reject-non-star-result" (Left "function types require kind * arguments")
    (arrowResult (chain (takes "Partial" int bool)))
  check "xtype/adjacent-domains-preserve-free-variable-priority" (Left "unbound type variable -3")
    (arrowResult (chain (takes "Lift" int (T.XArrow (var 8) (var (-3))))))
  check "xtype/adjacent-domains-check-argument-before-head" Nothing
    (closedResult (chain (takes (error "forced head before argument") (var 8) int)))
  check "xtype/adjacent-domains-stop-before-tail" Nothing
    (closedResult (chain (takes "Lift" int (error "forced tail after invalid domain"))))
  check "xtype/adjacent-domains-reject-non-star-tail" Nothing
    (closedResult (chain (scalar "[]")))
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

singleApplicationChecks :: IO ()
singleApplicationChecks = do
  let name = T.XName 23 "f"
      a = T.XTyVar 5
      x = T.XVar a
      int = T.XCon "Int" []
      list t = T.XCon "[]" [t]
      scheme domain result = T.XForall a T.XBot (T.XArrow domain result)
      scope ty = T.XEnv M.empty (M.singleton name ty)
      call actual arg = T.XApp (T.XTypeApp (T.XVarTerm name)
        (T.XThen (T.XInner (T.XBottom actual)) T.XElim)) arg
      output value = case value of
        T.Left reason -> Left (H.unpack reason)
        T.Right ty -> Right (typeShape ty)
      infer ty actual arg = output (XC.inferIn Data.emptyDataEnv (scope ty) (call actual arg))
      one = T.XIntTerm 1
      miss = T.XVarTerm (T.XName 71 "missing")
      delayed = error "evaluated argument before checking type application"
  check "xcheck/direct-arrow-nested-result" (Right (Con "[]" [Con "Int" []]))
    (infer (scheme x (list x)) int one)
  check "xcheck/direct-arrow-higher-order-domain" (Right (Con "Int" []))
    (infer (scheme (T.XArrow x x) x) int (T.XAbs (T.XName 71 "id") int miss))
  check "xcheck/direct-arrow-shadowing-in-body-only" (Right (Forall 5 (Con "Int" []) (Var 5)))
    (infer (scheme x (T.XForall a x x)) int one)
  check "xcheck/direct-arrow-wrong-operand" (Left "application type mismatch")
    (infer (scheme (list x) x) int one)
  check "xcheck/direct-arrow-checks-binder-before-actual" (Left "unbound type variable 19")
    (infer (scheme x (T.XVar (T.XTyVar 19))) (T.XCon "IO" []) delayed)
  check "xcheck/direct-arrow-checks-actual-before-operand"
    (Left "invalid type constructor arity: IO expects 1, got 0")
    (infer (scheme x (list x)) (T.XCon "IO" []) delayed)
  check "xcheck/direct-arrow-validates-operand" (Left "unbound term variable missing")
    (infer (scheme x (list x)) int miss)
  let custom _ = T.Just (T.Left "external admission" :: T.Either H.String (), XC.InstantiatedType int)
  check "xcheck/direct-arrow-respects-external-admission" (Left "external admission")
    (output (XC.inferWithConstructors Data.emptyDataEnv (scope (scheme (list x) x))
      custom (const T.Nothing) (call int delayed)))

run :: IO ()
run = do
  orderingChecks
  groundCaptureChecks
  budgetOrderingChecks
  translationChecks
  dagTranslationChecks
  pathChecks
  sharedLookupChecks
  localSolveChecks
  intMapDisjointChecks
  denseValidationTreeChecks
  xTypeAndDataChecks
  singleApplicationChecks
