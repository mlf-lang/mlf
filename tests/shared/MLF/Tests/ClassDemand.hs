-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module MLF.Tests.ClassDemand where

import qualified Bootstrap.ClassDemand as Q
import qualified Bootstrap.Classes as C
import qualified Bootstrap.Data as D
import qualified Bootstrap.Dependency as Dependency
import qualified Bootstrap.Fresh as F
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.Set as S
import qualified Bootstrap.SourceEquality as SE
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

frames :: [Q.Frame]
frames = [Q.Frame 0 Nothing 100, Q.Frame 1 (Just 0) 90, Q.Frame 2 (Just 1) 10, Q.Frame 3 (Just 1) 20]

oneSeed :: [Q.Seed]
oneSeed = [Q.Seed 10 "Inspect" 2]

assertSlots :: Q.Plan -> Int -> [Int] -> Either String ()
assertSlots plan node expected =
  do
    actual <- Q.slotsAt plan node
    ensure
      (IS.eqIntSet (IS.fromList actual) (IS.fromList expected))
      "unexpected demand slots"

rejects :: Either String Q.Plan -> Either String ()
rejects result =
  case result of
    Left _ -> Right ()
    Right _ -> Left "invalid planner input was accepted"

emptyCycle :: Either String ()
emptyCycle =
  do
    plan <-
      Q.solve
        frames
        []
        []
        (IM.fromList [(0, Q.RefNode 1), (1, Q.RefNode 0)])
    assertSlots plan 0 []
    ensure
      (Q.universeSize plan == 0 && Q.saturationUpdates plan == 0)
      "a seedless cycle invented a dictionary"

assertEmptyPlan :: IntSet -> Q.Plan -> Either String ()
assertEmptyPlan expected (Q.Plan universe values updates) =
  ensure
    ( Q.nextSlot universe
        == 0
        && IM.null (Q.universeSlots universe)
        && IM.null (Q.universeSeeds universe)
        && IM.null (Q.universeTransitions universe)
        && IS.eqIntSet expected (IM.keysSet values)
        && IM.foldl (\empty value -> empty && IS.null value) True values
        && updates
        == 0
    )
    "seedless plan changed its exact universe, node sets, or update count"

emptyDemandKinds :: Either String ()
emptyDemandKinds = do
  let nodes =
        IM.fromList
          [(0, Q.Empty), (1, Q.RefNode 2), (2, Q.UnionNodes [0, 1, 3]), (3, Q.InstantiateNode 100 2)]
  plan <- Q.solve frames [] [Q.Use 100 2 1] nodes
  assertEmptyPlan (IM.keysSet nodes) plan
  empty <- Q.solve frames [] [] IM.empty
  assertEmptyPlan IS.empty empty

rejectsExactly :: String -> Either String Q.Plan -> Either String ()
rejectsExactly expected result = case result of
  Left actual -> ensure (eqString expected actual) "planner validation diagnostic changed"
  Right _ -> Left "invalid seedless planner input was accepted"

emptyValidation :: Either String ()
emptyValidation = do
  rejectsExactly
    "class demand: unknown demand dependency 1"
    (Q.solve frames [] [] (IM.singleton 0 (Q.InstantiateNode 99 1)))
  rejectsExactly
    "class demand: unknown use 99"
    (Q.solve frames [] [] (IM.singleton 0 (Q.InstantiateNode 99 0)))
  rejectsExactly
    "class demand: unknown seed 10"
    (Q.solve frames [] [] (IM.singleton 0 (Q.SeedNode 10)))
  rejectsExactly
    "class demand: negative demand node identity"
    (Q.solve frames [] [] (IM.singleton (0 - 1) (Q.RefNode 99)))
  rejectsExactly
    "class demand: duplicate frame finish rank"
    (Q.solve [Q.Frame 0 Nothing 1, Q.Frame 1 (Just 99) 1] [] [] IM.empty)
  rejectsExactly
    "class demand: unknown parent frame 99"
    (Q.solve [Q.Frame 0 (Just 99) 1] [] [] IM.empty)
  rejectsExactly
    "class demand: instantiation receiver must finish after its binding"
    (Q.solve frames [] [Q.Use 100 1 2] IM.empty)

sameClassOrigins :: Either String ()
sameClassOrigins =
  do
    plan <-
      Q.solve
        frames
        [Q.Seed 10 "Inspect" 1, Q.Seed 11 "Inspect" 1]
        []
        (IM.fromList [(0, Q.SeedNode 10), (1, Q.SeedNode 11), (2, Q.UnionNodes [0, 1])])
    values <- Q.slotsAt plan 2
    ensure
      (length values == 2 && Q.universeSize plan == 2)
      "same-class origins were merged"

nestedReentry :: Either String ()
nestedReentry =
  do
    plan <-
      Q.solve
        frames
        oneSeed
        [Q.Use 100 2 1]
        (IM.fromList [(0, Q.SeedNode 10), (1, Q.UnionNodes [0, 2]), (2, Q.InstantiateNode 100 1)])
    local <- Q.seedSlot plan 10
    promoted <- Q.instantiateSlot plan 100 local
    inherited <- Q.instantiateSlot plan 100 promoted
    ensure
      (local /= promoted && promoted == inherited)
      "nested reentry freshened an inherited origin"
    assertSlots plan 1 [local, promoted]
    assertSlots plan 2 [promoted]
    -- Both h parameters must still be supplied, despite one outward demand.
    arguments <- mapM (Q.instantiateSlot plan 100) [local, promoted]
    ensure
      (eqList eqInt arguments [promoted, promoted])
      "instantiation lost actual dictionary argument multiplicity"
    ensure
      (Q.universeSize plan == 2 && Q.transitionCount plan == 2)
      "nested feedback allocated an unbounded lineage"

twoNestedUses :: Either String ()
twoNestedUses =
  do
    plan <-
      Q.solve
        frames
        oneSeed
        [Q.Use 100 2 1, Q.Use 101 2 1]
        (IM.fromList [(0, Q.SeedNode 10), (1, Q.UnionNodes [0, 4]), (2, Q.InstantiateNode 100 1), (3, Q.InstantiateNode 101 1), (4, Q.UnionNodes [2, 3])])
    local <- Q.seedSlot plan 10
    first <- Q.instantiateSlot plan 100 local
    second <- Q.instantiateSlot plan 101 local
    ensure (first /= second) "distinct nested uses shared their local dictionary"
    assertSlots plan 4 [first, second]
    ensure
      (Q.universeSize plan == 3 && Q.transitionCount plan == 6)
      "nested uses manufactured extra recursive origins"

siblingLineage :: Either String ()
siblingLineage =
  do
    plan <-
      Q.solve
        frames
        oneSeed
        [Q.Use 100 2 3, Q.Use 101 2 3, Q.Use 102 3 1]
        (IM.fromList [(0, Q.SeedNode 10), (1, Q.InstantiateNode 100 0), (2, Q.InstantiateNode 101 0), (3, Q.UnionNodes [1, 2]), (4, Q.InstantiateNode 102 3)])
    local <- Q.seedSlot plan 10
    first <- Q.instantiateSlot plan 100 local
    second <- Q.instantiateSlot plan 101 local
    firstOuter <- Q.instantiateSlot plan 102 first
    secondOuter <- Q.instantiateSlot plan 102 second
    ensure
      (firstOuter /= secondOuter)
      "origin lineage was collapsed to seed and last use"
    assertSlots plan 4 [firstOuter, secondOuter]
    ensure (Q.universeSize plan == 5) "completed sibling origin count changed"

capturedOrigin :: Either String ()
capturedOrigin =
  do
    plan <-
      Q.solve
        frames
        [Q.Seed 10 "Inspect" 1]
        [Q.Use 100 2 1]
        (IM.fromList [(0, Q.SeedNode 10), (1, Q.InstantiateNode 100 0)])
    local <- Q.seedSlot plan 10
    inherited <- Q.instantiateSlot plan 100 local
    ensure
      (inherited == local && Q.universeSize plan == 1)
      "captured outer dictionary was independently instantiated"

inheritedExact :: Either String ()
inheritedExact = do
  let seeds = [Q.Seed 10 "Inspect" 1, Q.Seed 11 "Inspect" 1, Q.Seed 12 "Unused" 0]
  let uses = [Q.Use 100 2 1, Q.Use 101 2 1, Q.Use 102 2 1, Q.Use 103 1 0]
  let nodes =
        IM.fromList
          [ (0, Q.SeedNode 10),
            (1, Q.SeedNode 11),
            (2, Q.UnionNodes [0, 8]),
            (8, Q.InstantiateNode 100 2),
            (9, Q.InstantiateNode 100 1),
            (10, Q.RefNode 11),
            (11, Q.InstantiateNode 101 10),
            (12, Q.InstantiateNode 102 2)
          ]
  let frameMap = IM.fromList (map (\frame -> (Q.frameId frame, frame)) frames)
  let seedMap = IM.fromList (map (\seed -> (Q.seedId seed, seed)) seeds)
  let useMap = IM.fromList (map (\use -> (Q.useId use, use)) uses)
  let dependents = Q.dependentNodes nodes
  plan <- Q.solve frames seeds uses nodes
  Q.Discovery original reached _ <- Q.discoverUniverse frameMap seedMap useMap nodes dependents
  (values, updates) <-
    Q.saturate
      original
      (IM.keysSet (Q.universeSlots original))
      nodes
      dependents
      (IM.keysSet nodes)
      (IM.map (\_ -> IS.empty) nodes)
      0
  let universe = Q.planUniverse plan
  case universe of
    Q.InheritedUniverse next _ _ _ ->
      ensure
        (next == Q.nextSlot original)
        "inherited transports allocated a new origin"
    _ -> Left "inherited transports did not use shared input sets"
  ensure
    ( IM.eqIntMap IS.eqIntSet values reached
        && IM.eqIntMap IS.eqIntSet values (Q.nodeSets plan)
        && updates
        == Q.saturationUpdates plan
        && Q.universeSize plan
        == 3
        && Q.transitionCount plan
        == 3
        && IM.eqIntMap (IM.eqIntMap eqInt) (Q.universeTransitions original) (Q.universeTransitions universe)
    )
    "inherited sets changed reachability, worklist order or transition inventory"
  first <- Q.instantiateSlot plan 100 0
  second <- Q.instantiateSlot plan 100 1
  ensure (first == 0 && second == 1) "an inherited use changed its input slot"
  let missing use slot expected = case Q.instantiateSlot plan use slot of
        Left actual -> ensure (eqString actual expected) "inherited lookup changed the diagnostic"
        Right _ -> Left "inherited lookup accepted an unreachable transition"
  missing 101 0 "class demand: unknown reachable instantiation 101"
  missing 103 0 "class demand: unknown reachable instantiation 103"
  missing 100 2 "class demand: unknown instantiation input slot 2"

singleCopyOrder :: Either String ()
singleCopyOrder = do
  let children = Q.Frame 4 (Just 2) 5 : frames
  let seeds = [Q.Seed 10 "Inspect" 2, Q.Seed 11 "Inspect" 2, Q.Seed 12 "Convert" 1]
  let uses = [Q.Use 100 2 1, Q.Use 101 4 2, Q.Use 102 4 2]
  let nodes =
        IM.fromList
          [ (0, Q.SeedNode 10),
            (1, Q.SeedNode 11),
            (2, Q.SeedNode 12),
            (3, Q.RefNode 0),
            (4, Q.RefNode 3),
            (5, Q.InstantiateNode 101 8),
            (6, Q.UnionNodes [1, 2, 4, 5]),
            (7, Q.InstantiateNode 102 6),
            (8, Q.InstantiateNode 100 6),
            (9, Q.InstantiateNode 100 2)
          ]
  plan <- Q.solve children seeds uses nodes
  case Q.planUniverse plan of
    Q.SingleCopyUniverse next _ _ use _ _ ->
      ensure
        (next == 5 && use == 100)
        "single-copy plan changed the origin supply"
    _ -> Left "the mixed plan did not use its sole copying instantiation"
  first <- Q.instantiateSlot plan 100 1
  second <- Q.instantiateSlot plan 100 0
  ensure (first == 3 && second == 4) "copy order did not follow discovery distance"
  inherited <- mapM (Q.instantiateSlot plan 100) [2, 3, 4]
  ensure
    (eqList eqInt inherited [2, 3, 4] && Q.transitionCount plan == 13)
    "an inherited input created another origin or duplicate transition"
  assertSlots plan 8 [2, 3, 4]
  assertSlots plan 9 [2]

unreachableUses :: Either String ()
unreachableUses =
  do
    plan <-
      Q.solve
        frames
        [Q.Seed 10 "Inspect" 2, Q.Seed 11 "Convert" 2]
        [Q.Use 100 2 1, Q.Use 101 2 3]
        (IM.fromList [(0, Q.SeedNode 10), (1, Q.SeedNode 11), (2, Q.Empty), (3, Q.InstantiateNode 100 2), (4, Q.InstantiateNode 101 2)])
    ensure
      (Q.universeSize plan == 2 && Q.transitionCount plan == 0)
      "unrelated lexical uses expanded the universe"
    selected <- Q.selectedSlotCount plan [3, 4]
    ensure (selected == 0) "empty let continuation inherited an unused RHS demand"

validation :: Either String ()
validation =
  do
    rejects (Q.solve frames oneSeed [Q.Use 100 2 2] IM.empty)
    rejects (Q.solve frames oneSeed [Q.Use 100 1 2] IM.empty)
    rejects
      ( Q.solve
          [Q.Frame 0 Nothing 0, Q.Frame 1 (Just 0) 1]
          []
          []
          IM.empty
      )
    rejects (Q.solve frames [Q.Seed 10 "A" 2, Q.Seed 10 "B" 2] [] IM.empty)
    rejects (Q.solve frames [] [] (IM.singleton 0 (Q.RefNode 1)))
    rejects (Q.solve frames [] [] (IM.singleton 0 (Q.InstantiateNode 99 0)))
    rejectsExactly
      "class demand: unrelated owner escaped into a binding interface"
      ( Q.solve
          frames
          [Q.Seed 10 "Inspect" 3]
          [Q.Use 100 2 1]
          (IM.fromList [(0, Q.SeedNode 10), (1, Q.InstantiateNode 100 0)])
      )
    Right ()

plainApplication :: Either String ()
plainApplication = do
  (plain, left, right) <-
    F.runFresh
      []
      ( do
          f <- C.qualifiedPlain (SVar "f")
          x <- C.qualifiedPlain (SIntLit 3)
          fx <- C.qualifiedApplication f x
          y <- C.qualifiedPlain (SIntLit 5)
          plain <- C.qualifiedApplication fx y
          needed <-
            C.qualifiedMake
              (C.QualifiedVariable (LexicalRef "method") 5 Nothing)
              (Q.SeedNode 10)
              (C.QualifiedBuild [] oneSeed [] [])
          left <- C.qualifiedApplication needed plain
          right <- C.qualifiedApplication plain needed
          F.freshPure (plain, left, right)
      )
  case (C.qualifiedExpression plain, C.qualifiedBuild plain) of
    (C.QualifiedExpr 4 (C.QualifiedPlain (SApp (SApp (SVar name) (SIntLit 3)) (SIntLit 5))), C.QualifiedBuild [] [] [] [(4, Q.Empty)]) ->
      ensure (eqString name "f") "plain application changed the callee"
    _ -> Left "plain application changed its tree, fresh supply or root demand"
  mapM_
    ( \(expected, result) -> case C.qualifiedBuild result of
        C.QualifiedBuild [] seeds [] nodes -> do
          ensure
            ( C.qualifiedNode (C.qualifiedExpression result)
                == expected
                && eqList eqInt (IM.keys (IM.fromList nodes)) [4, 5, expected]
            )
            "mixed application lost a reachable node"
          plan <- Q.solve frames seeds [] (IM.fromList nodes)
          slot <- Q.seedSlot plan 10
          assertSlots plan 4 []
          assertSlots plan expected [slot]
        _ -> Left "mixed application changed its frame or use table"
    )
    [(6, left), (7, right)]

orderedSeedEquations :: Either String ()
orderedSeedEquations = do
  let seeds = [Q.Seed 30 "Unused" 2, Q.Seed 20 "Inspect" 2, Q.Seed 10 "Inspect" 2]
  let nodes =
        IM.fromList
          [ (1, Q.Empty),
            (3, Q.SeedNode 20),
            (5, Q.RefNode 1),
            (7, Q.SeedNode 10),
            (8, Q.UnionNodes [7, 3, 7]),
            (9, Q.RefNode 8),
            (12, Q.UnionNodes [9, 5, 8]),
            (14, Q.SeedNode 20)
          ]
  plan <- Q.solve frames seeds [Q.Use 100 2 1] nodes
  let universe = Q.allocateSeeds (IM.fromList (map (\seed -> (Q.seedId seed, seed)) seeds))
  (fixed, updates) <-
    Q.saturate
      universe
      (IM.keysSet (Q.universeSlots universe))
      nodes
      (Q.dependentNodes nodes)
      (IM.keysSet nodes)
      (IM.map (\_ -> IS.empty) nodes)
      0
  ensure
    ( IM.eqIntMap IS.eqIntSet fixed (Q.nodeSets plan)
        && Q.saturationUpdates plan
        == updates
        && updates
        == 6
        && Q.universeSize plan
        == 3
        && Q.transitionCount plan
        == 0
    )
    "ordered demand equations disagree with immutable saturation"
  first <- Q.seedSlot plan 10
  second <- Q.seedSlot plan 20
  ensure (first == 0 && second == 1) "seed slots changed allocation order"
  assertSlots plan 9 [first, second]

buildAppSpine :: Int -> SExpr -> SExpr
buildAppSpine n acc =
  seq
    n
    ( seq
        acc
        ( if n <= 0
            then acc
            else buildAppSpine (n - 1) (SApp (SVar "plain") acc)
        )
    )

buildDoStmts :: Int -> [SStatement] -> [SStatement]
buildDoStmts n acc =
  seq
    n
    ( seq
        acc
        ( if n <= 0
            then acc
            else buildDoStmts (n - 1) (SDoBind (SDefaultPattern (Just "x")) (SVar "plain") : acc)
        )
    )

buildLeftAppSpine :: Int -> SExpr -> SExpr
buildLeftAppSpine n acc =
  seq
    n
    ( seq
        acc
        ( if n <= 0
            then acc
            else buildLeftAppSpine (n - 1) (SApp acc (SVar "x"))
        )
    )

localBinder :: Int -> Binder
localBinder n = Binder (V.fromInt n) ("x" ++ showInt n)

buildLocalLambdaChain :: Int -> SExpr -> SExpr
buildLocalLambdaChain n acc =
  seq
    n
    ( seq
        acc
        ( if n <= 0
            then acc
            else buildLocalLambdaChain (n - 1) (SLocalLambda (localBinder n) Nothing acc)
        )
    )

buildGivenChain :: Int -> SExpr -> SExpr
buildGivenChain n acc =
  seq
    n
    ( seq
        acc
        ( if n <= 0
            then acc
            else buildGivenChain (n - 1) (SGivenScope ["g"] acc)
        )
    )

buildWideSeedCase :: Int -> [SAlternative] -> [SAlternative]
buildWideSeedCase n acc =
  seq
    n
    ( seq
        acc
        ( if n <= 0
            then acc
            else buildWideSeedCase (n - 1) (SAlternative (SDefaultPattern Nothing) (SApp (SVar "inspect") (SIntLit n)) : acc)
        )
    )

buildVarList :: Int -> [SExpr] -> [SExpr]
buildVarList n acc =
  seq
    n
    ( seq
        acc
        ( if n <= 0
            then acc
            else buildVarList (n - 1) (SVar "d" : acc)
        )
    )

testClassInfos :: Map String C.Info
testClassInfos =
  M.fromList
    compareString
    [ ("Inspect", C.Info (SClassDecl "Inspect" [] [] []) "dictInspect" "Inspect" [] [])
    ]

testClassEnv :: Map String (String, [String])
testClassEnv =
  M.fromList
    compareString
    [ ("inspect", ("inspect", ["Inspect"])),
      ("plain", ("plain", [])),
      ("id", ("id", [])),
      ("f", ("f", [])),
      ("stackOp", ("stackOp", [stackPredicateName]))
    ]

testNamedScopes :: Dependency.ValueScopes C.WantedScope
testNamedScopes = Dependency.NamedScopes M.empty

testEmptyWanted :: C.WantedScope
testEmptyWanted = C.NamedEvidence []

workerUsePoly :: forall d. V.Index d -> Int -> C.QualifiedExpr -> Bool
workerUsePoly = C.qualifiedWorkerUses

buildWideBinderPattern :: Int -> [Maybe Binder] -> SPattern
buildWideBinderPattern n acc =
  if n <= 0
    then SLocalConstructorPattern "Wide" acc
    else
      let next = Just (localBinder (n + 10)) : acc
       in seq next (buildWideBinderPattern (n - 1) next)

assertCompactParity :: String -> Bool -> Bool -> Int -> Set String -> SExpr -> Either String ()
assertCompactParity label expectSuccess directLocal startCount reserved expr =
  let runFull = do
        (planned, plan, frames) <-
          C.prepareQualifiedUsing
            directLocal
            (\_ -> Nothing)
            Nothing
            testNamedScopes
            D.emptyDataEnv
            testClassInfos
            testClassEnv
            testEmptyWanted
            expr
        (lowered, wants) <- C.renderWithWants False testClassInfos planned plan frames
        probe <- F.freshName "wantedDictionary"
        F.freshPure (lowered, wants, probe)
      runCompact = do
        (lowered, wants) <-
          C.lowerExprUsing
            directLocal
            False
            (\_ -> Nothing)
            Nothing
            testNamedScopes
            D.emptyDataEnv
            testClassInfos
            testClassEnv
            testEmptyWanted
            expr
        probe <- F.freshName "wantedDictionary"
        F.freshPure (lowered, wants, probe)
      sameWants xs ys =
        eqList (\(a, b) (c, d) -> eqString a c && eqString b d) xs ys
      sameSet s1 s2 =
        eqList eqString (S.toAscList s1) (S.toAscList s2)
   in case (F.runFreshState runFull startCount reserved, F.runFreshState runCompact startCount reserved) of
        (Left e1, Left e2) ->
          if expectSuccess
            then Left (label ++ (": unexpected failure on both paths: " ++ e1))
            else ensure (eqString e1 e2) (label ++ (": first error mismatch: " ++ (e1 ++ (" vs " ++ e2))))
        (Right ((expr1, wants1, probe1), c1, u1), Right ((expr2, wants2, probe2), c2, u2)) ->
          if not expectSuccess
            then Left (label ++ ": expected failure on both paths")
            else
              ensure
                ( SE.eqSExprBits expr1 expr2
                    && sameWants wants1 wants2
                    && eqString probe1 probe2
                    && eqInt c1 c2
                    && sameSet u1 u2
                )
                (label ++ ": compact lowering diverged from full preparation")
        _ -> Left (label ++ ": full and compact disagreed on success/failure")

compactLoweringDifferentialParity :: Either String ()
compactLoweringDifferentialParity =
  let reserved = F.reservedNames ["wantedDictionary6", "wantedDictionary7", "givenDictionary0"]
      inspectX = SApp (SVar "inspect") (SVar "x")
      deadSignedRhs =
        SLet
          "dead"
          (SSignature inspectX (SAnnotation [] (SQualified [SPredicate "Inspect" []] (SCon "Int" []))))
          (SIntLit 42)
      deadUnsignedRhs =
        SLet "dead" inspectX (SIntLit 42)
      seedlessRec =
        SLocalRec
          [(localBinder 1, InferRecursive, SLocalLambda (localBinder 2) Nothing (SApp (SLocalUse (localBinder 1)) (SLocalUse (localBinder 2))))]
          (SApp (SLocalUse (localBinder 1)) (SIntLit 0))
      seedlessManaged =
        SApp (SVar "stackOp") (SIntLit 1)
      mixedEmptyCycle =
        SLocalRec
          [ ( localBinder 1,
              InferRecursive,
              SLocalLambda
                (localBinder 2)
                Nothing
                (SApp (SApp (SVar "plain") (SApp (SLocalUse (localBinder 1)) (SLocalUse (localBinder 2)))) inspectX)
            )
          ]
          (SApp (SLocalUse (localBinder 1)) (SIntLit 0))
      deepUnary = buildLocalLambdaChain 64 (buildGivenChain 16 inspectX)
      deepFnGiven = SApp (buildGivenChain 32 (SVar "inspect")) (SVar "x")
      deepLeft = buildLeftAppSpine 64 (SApp (SVar "f") inspectX)
      deepRight = buildAppSpine 64 inspectX
      plainLocalRhs = SLocalLet (localBinder 1) (buildLocalLambdaChain 64 (SLocalUse (localBinder 1))) inspectX
      wideCase = SCase (SVar "x") (buildWideSeedCase 64 [])
      wideBinderCase =
        SCase
          inspectX
          [SAlternative (buildWideBinderPattern 64 []) (SLocalLambda (localBinder 1) Nothing (SBoolLit True))]
      deepZeroSeedCollapse = buildLocalLambdaChain 64 seedlessManaged
      cases =
        [ ("deep unary lambdas and givens", True, False, 0, reserved, deepUnary),
          ("deep function-position givens", True, False, 0, reserved, deepFnGiven),
          ("deep left application with seed", True, False, 0, reserved, deepLeft),
          ("deep right application with seed", True, False, 0, reserved, deepRight),
          ("plain local lambda RHS reserveLocalNodes", True, False, 0, reserved, plainLocalRhs),
          ("wide flat case with seeds", True, False, 0, reserved, wideCase),
          ("wide binder case with constant lambda", True, False, 0, reserved, wideBinderCase),
          ("dead signed RHS with seed", True, False, 0, reserved, deadSignedRhs),
          ("dead unsigned RHS with seed", True, False, 0, reserved, deadUnsignedRhs),
          ("zero-seed local recursion", True, False, 0, reserved, seedlessRec),
          ("zero-seed managed call stack", True, False, 0, reserved, seedlessManaged),
          ("deep zero-seed collapse around stackOp", True, False, 0, reserved, deepZeroSeedCollapse),
          ("mixed-empty recursive copy cycle", True, False, 0, reserved, mixedEmptyCycle),
          ("negative initial supply fallback", False, False, (-1), reserved, deepLeft),
          ("directLocal rejection parity", False, True, 0, reserved, SIntLit 7)
        ]
   in do
        ensure
          (workerUsePoly (V.fromInt 0 :: V.Index LocalBinder) 0 (C.QualifiedExpr 0 (C.QualifiedPlain (SIntLit 0))))
          "qualifiedWorkerUses rejected non-Declaration index domain"
        foldM (\_ (label, expectSuccess, directLocal, startCount, used, expr) -> assertCompactParity label expectSuccess directLocal startCount used expr) () cases

compactLoweringConstantStack :: Either String ()
compactLoweringConstantStack =
  let inspectX = SApp (SVar "inspect") (SLocalUse (localBinder 1))
      run expr =
        F.runFresh
          []
          ( C.lowerExprUsing
              False
              False
              (\_ -> Nothing)
              Nothing
              testNamedScopes
              D.emptyDataEnv
              testClassInfos
              testClassEnv
              testEmptyWanted
              expr
          )
      expectWants label count expr = case run expr of
        Left err -> Left (label ++ (": unexpected error: " ++ err))
        Right (lowered, wants) ->
          seq lowered (ensure (length wants == count) (label ++ ": unexpected wanted count"))
   in do
        expectWants "4096 local lambdas with seed" 1 (buildLocalLambdaChain 4096 inspectX)
        expectWants "4096 local lambdas seedless" 0 (buildLocalLambdaChain 4096 (SLocalUse (localBinder 1)))
        expectWants "4096 plain local RHS reserveLocalNodes" 1 (SLocalLet (localBinder 1) (buildLocalLambdaChain 4096 (SLocalUse (localBinder 1))) inspectX)
        expectWants "4096 given scopes in value position" 1 (buildGivenChain 4096 inspectX)
        expectWants "4096 given scopes in function position" 1 (SApp (buildGivenChain 4096 (SVar "inspect")) (SIntLit 0))
        expectWants "4096 left-nested application with seed" 1 (buildLeftAppSpine 4096 (SApp (SVar "f") inspectX))
        expectWants "4096 right-nested application with seed" 1 (buildAppSpine 4096 inspectX)
        expectWants "4096 left-nested application seedless" 0 (buildLeftAppSpine 4096 (SApp (SVar "f") (SLocalUse (localBinder 1))))
        expectWants "4096 local lambdas wrapping stackOp (deep CollapseFrame)" 0 (buildLocalLambdaChain 4096 (SApp (SVar "stackOp") (SIntLit 1)))
        expectWants "4096 left-nested apps wrapping stackOp (deep CollapseFrame)" 0 (buildLeftAppSpine 4096 (SApp (SVar "f") (SApp (SVar "stackOp") (SIntLit 1))))
        expectWants "2048 wide flat case with seeds" 2048 (SCase (SIntLit 0) (buildWideSeedCase 2048 []))
        expectWants
          "2048 single-branch pattern binders with constant lambda"
          1
          (SCase inspectX [SAlternative (buildWideBinderPattern 2048 []) (SLocalLambda (localBinder 1) Nothing (SBoolLit True))])
        let wideVars = buildVarList 2048 []
            wideApplied = C.applyQualifiedContext (Just (LexicalRef "callee")) (SVar "callee") wideVars
            wideFallback = C.applyQualifiedContext (Just (LexicalRef "callee")) (SVar "callee") (SIntLit 0 : wideVars)
        case (wideApplied, wideFallback) of
          (SApplyDictionaries _ names, SApp _ _) ->
            ensure (length names == 2048) "wide applyQualifiedContext dropped dictionaries"
          _ -> Left "wide applyQualifiedContext returned unexpected expression"

activeInstanceMaskConstantStack :: Either String ()
activeInstanceMaskConstantStack =
  let entries =
        [ ("Active", C.Info (SClassDecl "Active" [] [] []) "dictActive" "Active" [] []),
          ("Unused", C.Info (SClassDecl "Unused" [] [] []) "dictUnused" "Unused" [] [])
        ]
      checkedInstances =
        [ SInstanceDecl [] [] "Active" [] [],
          SInstanceDecl [] [] "Unused" [] []
        ]
      names = ["instActive", "instUnused"]
      externalSchemes = M.fromList compareString [("instActive", ()), ("instUnused", ())]
      methodEnv = M.singleton "useActive" ((), ["Active"])
      maskApp =
        C.activeInstanceMask
          entries
          checkedInstances
          names
          externalSchemes
          methodEnv
          Nothing
          Nothing
          (buildAppSpine 40000 (SVar "useActive"))
      maskDo =
        C.activeInstanceMask
          entries
          checkedInstances
          names
          externalSchemes
          methodEnv
          Nothing
          Nothing
          (SDo (buildDoStmts 40000 []) (SVar "useActive"))
   in ensure
        (IS.eqIntSet maskApp (IS.singleton 0) && IS.eqIntSet maskDo (IS.singleton 0))
        "activeInstanceMask did not retain only active instance"

checks :: [(String, Either String ())]
checks =
  append
    [ ("ordered seed equations share final slot sets", orderedSeedEquations),
      ("plain applications and evidence boundaries", plainApplication),
      ("inherited uses share fixed-point input sets", inheritedExact),
      ("one copying instantiation preserves breadth-first origin order", singleCopyOrder),
      ("active instance mask stays constant-stack on deep AST and do chains", activeInstanceMaskConstantStack),
      ("compact lowering matches full preparation across evidence shapes", compactLoweringDifferentialParity),
      ("compact lowering stays constant-stack on deep chains and wide cases", compactLoweringConstantStack)
    ]
    ( append
        [("slot supply independent of cardinality", independentSupply), ("seedless exact plan across all demand forms", emptyDemandKinds), ("seedless exact validation and error order", emptyValidation)]
        [("empty recursive demand cycle", emptyCycle), ("same-class origin distinction", sameClassOrigins), ("nested owner reentry and actual multiplicity", nestedReentry), ("two nested polymorphic uses", twoNestedUses), ("completed sibling full lineage", siblingLineage), ("captured ancestor origin", capturedOrigin), ("no unreachable Cartesian expansion", unreachableUses), ("invalid rank and reference rejection", validation)]
    )

independentSupply :: Either String ()
independentSupply = do
  let frameMap = IM.fromList (map (\frame -> (Q.frameId frame, frame)) frames)
  let seed = Q.Slot 0 "Inspect" 2 (Q.SeedOrigin 10)
  -- A removed/reserved range must not cause a slot identity to be reused.
  let initial = Q.Universe 10 (IM.singleton 0 seed) (IM.singleton 10 0) IM.empty
  allocated <- Q.allocateAt frameMap (Q.Use 100 2 1) 0 initial
  case allocated of
    (output, universe) -> do
      ensure
        ( output
            == 10
            && Q.nextSlot universe
            == 11
            && eqList eqInt (IM.keys (Q.universeSlots universe)) [0, 10]
        )
        "slot allocation reused a removed identity"
      repeated <- Q.allocateAt frameMap (Q.Use 100 2 1) 0 universe
      case repeated of
        (again, unchanged) ->
          ensure
            (again == 10 && Q.nextSlot unchanged == 11)
            "cached transition consumed another slot"

checkAll :: Either String ()
checkAll =
  foldM
    ( \_ (label, result) ->
        case result of
          Left message -> Left (label ++ (": " ++ message))
          Right () -> Right ()
    )
    ()
    checks
