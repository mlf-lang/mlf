{-# LANGUAGE OverloadedStrings #-}

module LocalSolveControls (main) where

import qualified Bootstrap.Graph as G
import qualified Bootstrap.Graph.Solver as S
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.Types as T
import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (forM_)
import qualified MLF.Host.Base as B
import qualified MLF.Primitive as P
import qualified OracleTypes as Model
import qualified SessionOracle as O
import qualified SessionUnderTest as N

-- The nontrivial class is formed by 3=4 followed by 2=3.
-- The minimum identity survives each step. The second equation must read
-- the new tag at 3. Existing aliases to 3 and duplicate edges in Wide
-- remain observable. The Gen's actual root is outside the component.
data Stage = Initial | FirstOrder | Solved | Reordered deriving (Eq)

wide :: B.Int -> B.Int -> B.Int -> Stage -> T.Graph
wide base count spanWidth stage = T.Graph (Model.fromMapEntries nodes) (Model.fromMapEntries links) next
  where
    at i = if i == count - 1 then base + spanWidth else base + i
    hidden = base + spanWidth + 1
    alias = hidden + 1
    next = alias + 2
    bound tag flag = T.Node tag (T.Just base) flag
    atom = T.GCon "A" []
    merged = stage /= Initial
    image n = if n == 3 || n == 4 then 2 else n
    children = [2 .. count - 1] ++ [3, 4, 3]
    wideTag = T.GCon "Wide" (map (at . if stage == Solved || stage == Reordered then image else id) children)
    leaf n
      | n == 4 || (n == 2 && merged) = bound atom (if stage == FirstOrder then T.Flexible else T.Rigid)
      | n == 5 = bound (T.GCon "B" []) T.Flexible
      | otherwise = bound T.GBot T.Flexible
    nodes =
      [(base, T.Node (T.GGen hidden) T.Nothing T.Flexible), (at 1, bound wideTag T.Flexible)]
        ++ [(at n, leaf n) | n <- [2 .. count - 1], not (merged && (n == 3 || n == 4))]
        ++ [(hidden, bound (T.GCon "Hidden" []) T.Rigid)]
    -- The supplied first-order quotient is alias-free on entry, so it only
    -- records the two new links. Its structural children are still raw.
    links =
      (if stage == FirstOrder then [] else [(alias, at 3), (alias + 1, alias)])
        ++ (if merged then [(at 3, at 2), (at 4, at (if stage == Reordered then 2 else 3))] else [])

equations :: B.Int -> T.Graph -> [(B.Int, B.Int)]
equations base g = [(G.nextId g - 1, base + 4), (base + 2, base + 3)]

checkState :: String -> T.Graph -> T.Solver -> IO ()
checkState label expected actual@(T.Solver graph _ _ _) = do
  O.assert (label ++ " nodes, direct aliases, flags, binders, counter") (O.sameGraphLogical expected graph)
  O.auditLiveScopeState label actual
  checkIndexes label expected actual

checkIndexes label expected (T.Solver _ parents bindings _) = do
  let nodes = O.mapEntries (G.nodes expected)
      index edges = O.indexOracle [(target, owner) | (owner, node) <- nodes, target <- edges node]
  O.assert (label ++ " structural parents") (O.indexEntries parents == index O.nodeChildren)
  O.assert (label ++ " binding children") (O.indexEntries bindings == index O.nodeBinder)

expectError :: String -> String -> T.Either B.String a -> IO ()
expectError label wanted result = case result of
  T.Left why -> O.assert (label ++ ": " ++ B.unpack why) (wanted == B.unpack why)
  T.Right _ -> fail (label ++ ": unexpectedly solved")

ordinary :: B.Int -> B.Int -> B.Int -> IO ()
ordinary base count spanWidth = do
  let input = wide base count spanWidth Initial
      solved = wide base count spanWidth Solved
      es = equations base input
      bad = es ++ [(base + 2, base + 5)]
      missing = G.nextId input
      label = show (base, count, spanWidth)
      mismatch = "type constructor mismatch: Con \"A\" [] versus Con \"B\" []"
  initial <- O.right label (S.prepare input)
  public <- O.right label (S.unify es initial)
  checkState (label ++ "/normal") solved public
  expectError (label ++ "/ordered constructor mismatch") mismatch (S.unify bad initial)
  let missingFirst = bad ++ ((missing, base) : errorWithoutStackTrace "equation after missing endpoint")
  expectError
    (label ++ "/endpoint validation precedes merging")
    ("missing graph node " ++ show missing)
    (S.unify missingFirst initial)
  let (frozen, rejected, afterFailure, retry, sibling) = P.runST $ do
        state <- N.openSession initial
        isolated <- N.openSession initial
        before <- N.freezeSession state
        failure <- N.solverUnify bad state
        after <- N.freezeSession state
        success <- N.solverUnify es state
        committed <- case success of
          T.Left why -> pure (T.Left why)
          T.Right next -> fmap T.Right (N.freezeSession next)
        other <- N.freezeSession isolated
        pure (before, case failure of T.Left why -> T.Left why; T.Right _ -> T.Right (), after, committed, other)
  expectError (label ++ "/private late failure") mismatch rejected
  final <- O.right label retry
  checkState (label ++ "/private retry") solved final
  mapM_ (checkState (label ++ "/detached or isolated") input) [frozen, afterFailure, sibling, initial]

prepared :: IO ()
prepared = do
  let run base stage = wide base 8 7 stage
      normal cache base pairs solver =
        S.unifyPreparedFallbackWith
          cache
          pairs
          solver
          (run base Initial)
          (G.nextId (run base Initial))
          []
      cold = -(2 ^ 50)
      hot = 2 ^ 48
      pairs base = equations base (run base Initial)
      continued cache base quotient solver =
        S.unifyPreparedFromQuotient
          cache
          (pairs base)
          solver
          (run base Initial)
          (G.nextId (run base Initial))
          []
          quotient
  initial <- O.right "prepare cache origin" (S.prepare (run cold Initial))
  (first, cache) <- O.right "cold prepared solve" (normal S.emptyUnificationCache cold (pairs cold) initial)
  checkState "cold prepared" (run cold Solved) first
  relocated <- O.right "prepare different global identities" (S.prepare (run hot Initial))
  (hit, _) <-
    O.right
      "hit must skip quotient and restore current coordinates"
      (continued cache hot (errorWithoutStackTrace "cache hit demanded first-order quotient") relocated)
  checkState "relocated cache hit" (run hot Solved) hit
  (resumed, _) <-
    O.right
      "cache miss finishes handwritten first-order quotient"
      (continued S.emptyUnificationCache hot (run hot FirstOrder) relocated)
  checkState "projected first-order quotient" (run hot Solved) resumed
  (reordered, _) <-
    O.right
      "cache rejects reordered equations"
      (normal cache hot (reverse (pairs hot)) relocated)
  checkState "reordered cache miss" (run hot Reordered) reordered

-- Copy the source's 130 nodes under the destination Gen. A flexible target
-- accepts the copy; a rigid bottom rejects it after expansion. The retained
-- handle in that case has the old graph but the expanded reverse indexes.
data CopyStage = BeforeCopy | Expanded | Published deriving (Eq)

copyGraph flag stage = T.Graph (Model.fromMapEntries nodes) (Model.fromMapEntries links) next
  where
    bound tag parent f = T.Node tag (T.Just parent) f
    gen n parent = bound (T.GGen n) parent T.Flexible
    shape start = T.GCon "Tuple" [start .. start + 128]
    leaves parent start = [(n, bound T.GBot parent T.Flexible) | n <- [start .. start + 128]]
    target = case stage of
      Published -> bound (shape 143) 140 flag
      _ -> bound T.GBot 140 flag
    nodes =
      [ (0, T.Node (T.GGen 1) T.Nothing T.Flexible),
        (1, bound (T.GCon "Hidden" []) 0 T.Rigid),
        (2, gen 3 0),
        (3, bound (shape 4) 2 T.Flexible)
      ]
        ++ leaves 3 4
        ++ [(140, gen 141 0), (141, target)]
        ++ case stage of
          BeforeCopy -> []
          Expanded -> (142, bound (shape 143) 140 T.Flexible) : leaves 142 143
          Published -> leaves 141 143
    links = [(142, 141) | stage == Published]
    next = if stage == BeforeCopy then 142 else 272

copyControls :: IO ()
copyControls = forM_ [T.Rigid, T.Flexible] $ \flag -> do
  let original = copyGraph flag BeforeCopy
      final = copyGraph flag Published
      why = "cannot instantiate a rigid or protected type variable"
  initial <- O.right "prepare large copy" (S.prepare original)
  let (saved, result, retained) = P.runST $ do
        state <- N.openSession initial
        before <- N.freezeSession state
        answer <- N.instantiateClosed 2 141 state
        observed <- case answer of
          T.Left message -> pure (T.Left message)
          T.Right next -> fmap T.Right (N.freezeSession next)
        after <- N.freezeSession state
        pure (before, observed, after)
      public = S.instantiateExpandedPrepared 2 141 initial
  case flag of
    T.Flexible -> do
      O.right "private copy" result >>= checkState "130 fresh IDs and root graft" final
      O.right "prepared copy" public >>= checkState "prepared fresh IDs and graft" final
    T.Rigid -> do
      expectError "private rigid copy" why result
      expectError "prepared rigid copy" why public
      O.assert "failed instantiation retained graph and counter" (O.sameGraphLogical original (S.graph retained))
      O.assert "failed instantiation retained scopes" (O.sameScopesPhysical (S.scopeIndex initial) (S.scopeIndex retained))
      checkIndexes "failed instantiation published expansion edges" (copyGraph flag Expanded) retained
  checkState "delayed pre-expansion snapshot" original saved

cyclicInput :: IO ()
cyclicInput = do
  let graph =
        T.Graph
          ( Model.fromMapEntries
              [ (0, T.Node (T.GGen 1) T.Nothing T.Flexible),
                (1, T.Node (T.GArr 1 1) (T.Just 0) T.Flexible)
              ]
          )
          (Model.fromMapEntries [])
          2
      why = "infinite type (occurs check)"
  expectError "public cyclic structure" why (S.prepare graph)
  expectError
    "private graph admission before equations"
    why
    (N.solvePrepared (T.Constraints graph (error "unused typed term") (error "unused equations") []))

-- Both component implementations consume these global equations. The prepared
-- component receives no fresh rows, so its count remains the global frontier.
checkAcross label input pairs expected = do
  initial <- O.right label (S.prepare input)
  let private = P.runST $ do
        session <- N.openSession initial
        answer <- N.solverUnify pairs session
        case answer of
          T.Left why -> pure (T.Left why)
          T.Right next -> fmap T.Right (N.freezeSession next)
      results =
        [ ("normal", S.unify pairs initial),
          ("prepared", S.unifyPreparedFallback pairs initial input (G.nextId input) []),
          ("private", private)
        ]
  forM_ results $ \(route, result) -> case expected of
    Left why -> expectError (label ++ " " ++ route) why result
    Right wanted -> O.right (label ++ " " ++ route) result >>= checkState (label ++ " " ++ route) wanted

-- Merge descending IDs, always reading the original last node. Its chain
-- grows by one on each step. Keep every immediate link in the published graph.
longChain :: IO ()
longChain = forM_ layouts $ \(label, at) -> do
  let root = at 0
      lastLeaf = 82
      ids = [2 .. lastLeaf]
      bound tag flag = T.Node tag (T.Just root) flag
      linked solved =
        T.Graph
          ( Model.fromMapEntries
              ( [ (root, T.Node (T.GGen (at 83)) T.Nothing T.Flexible),
                  (at 1, bound (T.GCon "Tuple" (map (at . if solved then const 2 else id) ids)) T.Flexible),
                  (at 83, bound (T.GCon "Hidden" []) T.Rigid)
                ]
                  ++ [ (at n, if n == lastLeaf || solved then bound (T.GCon "Atom" []) T.Rigid else bound T.GBot T.Flexible)
                     | n <- ids,
                       not solved || n == 2
                     ]
              )
          )
          (Model.fromMapEntries ([(at 84, at lastLeaf)] ++ [(at n, at (n - 1)) | solved, n <- [3 .. lastLeaf]]))
          (at 85)
      pairs = [(at 84, at n) | n <- [lastLeaf - 1, lastLeaf - 2 .. 2]]
  checkAcross label (linked False) pairs (Right (linked True))
  where
    layouts :: [(String, B.Int -> B.Int)]
    layouts =
      [ ("retained negative holes", \n -> -501 + 3 * n),
        ("high global group", \n -> maxBound - 100 + n),
        ("opposite signed extremes", \n -> if n < 42 then minBound + 1 + n else maxBound - 100 + n)
      ]

higherKinds :: IO ()
higherKinds = do
  let arrowKind = T.KArrow T.Star T.Star
      bound tag flag = T.Node tag (T.Just 0) flag
      graph solved =
        T.Graph
          ( Model.fromMapEntries
              ( [ (0, T.Node (T.GGen 7) T.Nothing T.Flexible),
                  (1, bound (T.GCon "Tuple" [3, if solved then 3 else 6]) T.Flexible),
                  (2, bound (T.GTyCon "F" arrowKind) T.Rigid),
                  (3, bound (T.GTyApp (if solved then 2 else 4) 5) T.Flexible),
                  (5, bound (T.GCon "Int" []) T.Rigid),
                  (7, bound (T.GCon "Hidden" []) T.Rigid)
                ]
                  ++ if solved
                    then []
                    else
                      [ (4, bound (T.GBotK arrowKind) T.Flexible),
                        (6, bound (T.GTyApp 2 5) T.Flexible)
                      ]
              )
          )
          (Model.fromMapEntries (if solved then [(4, 2), (6, 3)] else []))
          8
  checkAcross "application on losing left operand" (graph False) [(6, 3)] (Right (graph True))
  checkAcross
    "subsequent equation reads constructor kind"
    (graph False)
    [(6, 3), (4, 5)]
    (Left "kind mismatch during unification: KArrow Star Star versus Star")

-- Retaining IDs only rebuilds Gen entries. The compact projection constructs
-- a new node map, forcing every node. A failed retained-ID attempt in unify
-- retries the compact projection. Exercise the public helpers independently.
retainedDemand :: IO ()
retainedDemand = do
  let input = wide 0 65 64 Initial
      badFlag = errorWithoutStackTrace "unused flag"
      rows = IM.insert 62 (T.Node T.GBot (T.Just 0) badFlag) (G.nodes input)
      malformed = IM.insert 63 (T.Node T.GBot T.Nothing T.Flexible) rows
      scopeRows = IM.singleton 0 T.Nothing
      pairs = [(4, 5)]
      mismatch = "type constructor mismatch: Con \"A\" [] versus Con \"B\" []"
      observe answer = case answer of
        T.Left why -> pure (B.unpack why)
        T.Right _ -> fail "expected rejection"
      demand label expected answer = do
        observed <- try (observe answer >>= \message -> evaluate (length message) >> pure message)
        O.assert label (either (displayException :: SomeException -> String) id observed == expected)
  initial <- O.right "prepare retained-ID demand control" (S.prepare input)
  forM_ [(rows, mismatch), (malformed, "graph must have one binding root")] $ \(nodes, why) -> do
    let raw = T.Graph nodes (G.links input) (G.nextId input)
        T.Solver _ parents bindings scopes = initial
        forged = T.Solver raw parents bindings scopes
        selected = IM.delete 65 nodes -- hidden root, supplied by a local stub
    demand
      "retained-ID error precedes an unrelated flag"
      why
      (S.unifyDenseIdentities pairs forged scopeRows selected)
    demand
      "compact projected row requires its flag"
      "unused flag"
      (S.unifyCompactIdentities pairs forged raw scopeRows selected)
  -- Signed retained-ID inputs must match canonicalize's mapNodeTree demand order
  -- on surviving rows: non-negative survivors are forced before negative ones,
  -- including rewritten negative GCon rows and before rebinding reads merged losers.
  let signedDemand label flagAt expected = do
        let root = -32
            row n
              | n == root = (n, T.Node (T.GGen (-31)) T.Nothing T.Flexible)
              | n == -31 = (n, T.Node (T.GCon "Wide" [-30 .. 31]) (T.Just root) (flagAt n))
              | otherwise = (n, T.Node T.GBot (T.Just root) (flagAt n))
            ns = IM.fromDistinctAscList (map row [-32 .. 31])
            g = T.Graph ns IM.empty 32
            s0 = S.initialSolver g
            es = [(-5, -4)]
            check tag answer = do
              observed <- try (observe answer >>= \message -> evaluate (length message) >> pure message)
              O.assert (label ++ " (" ++ tag ++ ")") (either (displayException :: SomeException -> String) id observed == expected)
        check "graph" (G.unify es g)
        check "retained" (S.unifyDenseIdentities es s0 (IM.singleton root T.Nothing) ns)
        check "public" (S.unify es s0)
  signedDemand
    "positive survivor flag precedes negative survivor flag"
    (\n -> if n == 2 then errorWithoutStackTrace "positive flag" else if n == -2 then errorWithoutStackTrace "negative flag" else T.Flexible)
    "positive flag"
  signedDemand
    "positive survivor flag precedes rewritten negative GCon flag"
    (\n -> if n == 2 then errorWithoutStackTrace "positive flag" else if n == -31 then errorWithoutStackTrace "negative gcon flag" else T.Flexible)
    "positive flag"
  signedDemand
    "positive survivor flag precedes merged negative loser flag"
    (\n -> if n == 2 then errorWithoutStackTrace "positive survivor flag" else if n == -4 then errorWithoutStackTrace "loser flag" else T.Flexible)
    "positive survivor flag"
  -- All-non-negative survivor-before-loser demand (canonicalize drops merged
  -- losers before rebinding reads original rows).
  let nonNegRow n
        | n == 0 = (n, T.Node (T.GGen 1) T.Nothing T.Flexible)
        | n == 1 = (n, T.Node (T.GCon "Wide" [2 .. 63]) (T.Just 0) T.Flexible)
        | n == 3 = (n, T.Node T.GBot (T.Just 0) (errorWithoutStackTrace "loser"))
        | n == 7 = (n, T.Node T.GBot (T.Just 0) (errorWithoutStackTrace "survivor"))
        | otherwise = (n, T.Node T.GBot (T.Just 0) T.Flexible)
      nonNegNs = IM.fromDistinctAscList (map nonNegRow [0 .. 63])
      nonNegG = T.Graph nonNegNs IM.empty 64
      nonNegS = S.initialSolver nonNegG
      nonNegCheck tag answer = do
        observed <- try (observe answer >>= \message -> evaluate (length message) >> pure message)
        O.assert ("non-negative survivor precedes loser (" ++ tag ++ ")") (either (displayException :: SomeException -> String) id observed == "survivor")
  nonNegCheck "graph" (G.unify [(2, 3)] nonNegG)
  nonNegCheck "retained" (S.unifyDenseIdentities [(2, 3)] nonNegS (IM.singleton 0 T.Nothing) nonNegNs)
  nonNegCheck "public" (S.unify [(2, 3)] nonNegS)
  -- Direct retained helper with an out-of-selected scope (e.g. scope 65 above
  -- selected 0..63) falls back cleanly instead of writing past the dense table.
  let outScopeNs =
        IM.fromDistinctAscList
          ( (0, T.Node (T.GCon "Wide" [1 .. 63]) (T.Just 65) T.Flexible)
              : [(n, T.Node T.GBot (T.Just 65) T.Flexible) | n <- [1 .. 63]]
              ++ [(65, T.Node (T.GGen 0) T.Nothing T.Flexible)]
          )
      outScopeG = T.Graph outScopeNs IM.empty 66
      outSelected = IM.delete 65 outScopeNs
  outPrepared <- O.right "prepare out-of-selected scope graph" (S.prepare outScopeG)
  outSolved <- O.right "direct retained helper handles out-of-selected scope" (S.unifyDenseIdentities [(1, 2)] outPrepared (IM.singleton 65 T.Nothing) outSelected)
  let outFinal = S.graph outSolved
  _ <- O.right "out-of-selected scope result validates" (G.validateGraph outFinal)
  O.assert "out-of-selected scope nextId/resolve/count" (G.nextId outFinal == 66 && G.resolve outFinal 2 == 1 && IM.size (G.nodes outFinal) == 64)
  -- Wide GCon child list (640 entries) rewrites every edge via tail-recursive ST worker.
  let wideChildren = take 640 (concat (replicate 320 [2, 3]))
      wideG =
        T.Graph
          ( IM.fromDistinctAscList
              [ (0, T.Node (T.GGen 1) T.Nothing T.Flexible),
                (1, T.Node (T.GCon "Wide" wideChildren) (T.Just 0) T.Flexible),
                (2, T.Node T.GBot (T.Just 0) T.Flexible),
                (3, T.Node T.GBot (T.Just 0) T.Flexible)
              ]
          )
          IM.empty
          4
  wideS0 <- O.right "prepare wide 640-child GCon graph" (S.prepare wideG)
  wideS1 <- O.right "unify wide 640-child GCon graph" (S.unify [(2, 3)] wideS0)
  case G.tag (G.nodeAt (S.graph wideS1) 1) of
    T.GCon "Wide" mapped -> O.assert "wide 640-child GCon maps all children" (length mapped == 640 && all (== 2) mapped)
    _ -> fail "expected wide GCon after unification"
  -- Deep equal-length GArr chains (>512 levels) merge via explicit tail-recursive worklist.
  let chainDepth = 640
      sharedBot = 2
      leftStart = 3
      rightStart = leftStart + chainDepth + 1
      chainEnd = rightStart + chainDepth + 1
      chainBound t = T.Node t (T.Just 0) T.Flexible
      mkChain first =
        [ (first + i, chainBound (if i == chainDepth then T.GBot else T.GArr (first + i + 1) sharedBot))
        | i <- [0 .. chainDepth]
        ]
      deepRows =
        [ (0, T.Node (T.GGen 1) T.Nothing T.Flexible),
          (1, chainBound (T.GArr leftStart rightStart)),
          (sharedBot, chainBound T.GBot)
        ]
          ++ mkChain leftStart
          ++ mkChain rightStart
      deepInput = T.Graph (IM.fromDistinctAscList deepRows) IM.empty chainEnd
      deepExpectedLinks = [(rightStart + i, leftStart + i) | i <- [0 .. chainDepth]]
  deepS0 <- O.right "prepare deep 640-level GArr chain" (S.prepare deepInput)
  deepS1 <- O.right "unify deep 640-level GArr chain" (S.unify [(leftStart, rightStart)] deepS0)
  let deepFinal = S.graph deepS1
  _ <- O.right "deep 640-level GArr chain validates" (G.validateGraph deepFinal)
  O.assert
    "deep 640-level GArr chain produces exact quotient"
    ( IM.toList (G.links deepFinal) == deepExpectedLinks
        && G.nextId deepFinal == chainEnd
        && IM.size (G.nodes deepFinal) == chainEnd - chainDepth - 1
        && G.equalTag (G.tag (G.nodeAt deepFinal 1)) (T.GArr leftStart leftStart)
        && G.resolve deepFinal (rightStart + chainDepth) == leftStart + chainDepth
    )
  -- Explicit worklist preserves exact depth-first left-to-right first-error order:
  -- nested child equations of the first pair precede both sibling children and
  -- subsequent top-level equations (64 rows so both compact and retained routes execute).
  let errBound t = T.Node t (T.Just 0) T.Flexible
      dfsErrGraph =
        T.Graph
          ( IM.fromDistinctAscList
              ( [ (0, T.Node (T.GGen 1) T.Nothing T.Flexible),
                  (1, errBound (T.GCon "Root" ([2, 3, 12, 13] ++ [14 .. 63]))),
                  (2, errBound (T.GArr 4 5)),
                  (3, errBound (T.GArr 6 7)),
                  (4, errBound (T.GArr 8 9)),
                  (5, errBound (T.GCon "SiblingLeft" [])),
                  (6, errBound (T.GArr 10 11)),
                  (7, errBound (T.GCon "SiblingRight" [])),
                  (8, errBound (T.GCon "DeepLeft" [])),
                  (9, errBound T.GBot),
                  (10, errBound (T.GCon "DeepRight" [])),
                  (11, errBound T.GBot),
                  (12, errBound (T.GCon "SecondEqLeft" [])),
                  (13, errBound (T.GCon "SecondEqRight" []))
                ]
                  ++ [(n, errBound T.GBot) | n <- [14 .. 63]]
              )
          )
          IM.empty
          64
      dfsExpected = "type constructor mismatch: Con \"DeepLeft\" [] versus Con \"DeepRight\" []"
  dfsS0 <- O.right "prepare DFS first-error graph" (S.prepare dfsErrGraph)
  expectError "DFS worklist nested child precedes sibling and later equation (graph)" dfsExpected (G.unify [(2, 3), (12, 13)] dfsErrGraph)
  expectError "DFS worklist nested child precedes sibling and later equation (public)" dfsExpected (S.unify [(2, 3), (12, 13)] dfsS0)
  expectError "DFS worklist nested child precedes sibling and later equation (retained)" dfsExpected (S.unifyDenseIdentities [(2, 3), (12, 13)] dfsS0 (IM.singleton 0 T.Nothing) (G.nodes dfsErrGraph))
  expectError "DFS worklist nested child precedes sibling and later equation (compact)" dfsExpected (S.unifyCompactIdentities [(2, 3), (12, 13)] dfsS0 dfsErrGraph (IM.singleton 0 T.Nothing) (G.nodes dfsErrGraph))

main :: IO ()
main = do
  forM_
    [ (0, 8, 7),
      (-32, 63, 62),
      (-32, 64, 63),
      (17, 64, 256),
      (17, 64, 257),
      (-(2 ^ 50), 65, 2 ^ 45)
    ]
    $ \(base, count, spanWidth) -> ordinary base count spanWidth
  prepared
  copyControls
  cyclicInput
  longChain
  higherKinds
  retainedDemand
  putStrLn "PASS local solves preserve ordered alias chains, scope stubs, snapshots, reverse edges and prepared cache restoration"
