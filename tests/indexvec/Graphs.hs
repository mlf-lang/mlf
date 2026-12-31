{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (filterM, forM_, unless)
import Data.Bits (testBit)
import Data.List (intercalate, isInfixOf, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactStructure as Structure
import qualified Bootstrap.Bitstream as W
import qualified Bootstrap.BuiltinPreludeLiteral as BuiltinLiteral
import qualified Bootstrap.Constraint as C
import qualified Bootstrap.GroundProofEdit as Edit
import qualified Bootstrap.Graph as Graph
import qualified Bootstrap.Graph.Solver as Solver
import qualified Bootstrap.ClassDemand as Demand
import qualified Bootstrap.Classes as Classes
import qualified Bootstrap.Compiler as Compiler
import qualified Bootstrap.CompilerCore as CompilerCore
import qualified Bootstrap.Crate as Crate
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateGraph as CrateGraph
import qualified Bootstrap.CrateQuery as CQ
import qualified Bootstrap.Data as Data
import qualified Bootstrap.Dependency as D
import qualified Bootstrap.Desugar as Desugar
import qualified Bootstrap.Elaborate as Elaborate
import qualified Bootstrap.Evidence as Evidence
import qualified Bootstrap.EvidenceBoundary as EvidenceBoundary
import qualified Bootstrap.Fresh as Fresh
import qualified Bootstrap.IntMap as IntMap
import qualified Bootstrap.IntSet as IntSet
import qualified Bootstrap.LLVM.Core as Core
import qualified XCheckerDepthChecks
import qualified DemandSaturationChecks
import qualified MapComparisonChecks
import qualified FinalSyntaxChecks
import qualified ScopedCallChecks
import qualified Bootstrap.Layout as Layout
import qualified Bootstrap.Lexer as Lexer
import qualified Bootstrap.Parsec as Parsec
import qualified Bootstrap.Resolved as R
import qualified Bootstrap.SourceEquality as Equality
import qualified Bootstrap.Standalone as Standalone
import qualified Bootstrap.SourceInference as Source
import qualified Bootstrap.Surface as Surface
import qualified Bootstrap.QueryGraph as Q
import qualified Bootstrap.InferenceUnit as Inference
import qualified Bootstrap.ImportParameters as Parameters
import qualified Bootstrap.ImportedRoot as ImportedRoot
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.Separate as Separate
import qualified Test.Assert as Assert
import qualified Test.Case as Case
import qualified Test.CaseSelection as Selection
import qualified Bootstrap.X.Traversal as Traversal
import qualified Bootstrap.LLVM.FunctionPolicy as Policy
import qualified Bootstrap.LLVM.Analysis as Analysis
import qualified Bootstrap.LLVM.Build as Build
import qualified Bootstrap.LLVM.Codegen as Codegen
import qualified Bootstrap.LLVM.Optimize as Optimize
import qualified Bootstrap.X.Check as XCheck
import qualified Bootstrap.X.Parser as XParser
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as XT
import qualified Bootstrap.Runtime as Runtime
import qualified Tests.IndependentCheck as Independent
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntSet as I
import qualified Bootstrap.Parser as Parser
import qualified Bootstrap.Primitive as Primitives
import qualified Bootstrap.Std as Std
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Types as T
import qualified Bootstrap.Set as S
import qualified MLF.Host.Base as H
import qualified MLF.Primitive as Prim
import qualified Package.Json as J
import qualified Package.Manifest as P
import qualified Package.Scheduler as Jobs
import qualified OptimizationCrates
import qualified IdentityBoundChecks
import qualified OptimizationFrontend
import qualified OptimizationInference
import qualified NativeEntry
import qualified NativeDominance
import qualified NativePrepare
import qualified OptimizationLLVM
import qualified OptimizationMetadata
import qualified FingerprintPageChecks

fixtureBinder slot = T.Binder (V.fromInt slot)

check label expected actual =
  unless (expected == actual) (error (label ++ ": expected " ++ show expected ++ ", got " ++ show actual))

-- Establish membership independently by mutual reachability. Only the DFS
-- finish order is needed to select the historical order of disjoint SCCs.
reference entries = assemble (reverse finish) Set.empty []
  where
    byName = Map.fromList entries
    roots = Map.keys byName
    row n = sort (nub [d | d <- byName Map.! n, Map.member d byName])
    walk n state@(seen, done)
      | Set.member n seen = state
      | otherwise = let (seen', done') = foldl (flip walk) (Set.insert n seen, done) (row n)
                    in (seen', done' ++ [n])
    finish = snd (foldl (flip walk) (Set.empty, []) roots)
    reaches n = fst (walk n (Set.empty, []))
    assemble [] _ groups = groups
    assemble (n:ns) seen groups
      | Set.member n seen = assemble ns seen groups
      | otherwise = let members = [d | d <- roots, Set.member d (reaches n), Set.member n (reaches d)]
                    in assemble ns (seen <> Set.fromList members) (members:groups)

testGraph entries = do
  check "declaration groups/order" (reference entries)
    (map (map H.unpack) (D.components [(H.literal k, map H.literal deps) | (k, deps) <- entries]))
  let direct = Map.fromList entries
      walk seen [] = seen
      walk seen (x:xs) | Set.member x seen = walk seen xs
                       | otherwise = walk (Set.insert x seen) (Map.findWithDefault [] x direct ++ xs)
      expected = [(x, Set.toAscList (walk Set.empty [x])) | x <- Map.keys direct]
      host = M.fromList H.v_compareString [(H.literal k,S.fromList H.v_compareString (map H.literal vs))
                                          | (k,vs) <- entries]
  check "reach including external leaves" expected
    [(H.unpack k,map H.unpack (S.toList v)) | (k,v) <- M.toList (Modules.moduleReach host)]

allGraphs = [[(k, [v | (j,v) <- zip [0..] names, testBit mask (i*3+j)])
             | (i,k) <- zip [0..] names] | mask <- [0..511 :: Int]]
  where names = ["z","a","id900000000000"]

-- The imported reference becomes a selector edge, and a scope target
-- overlaps an existing source edge. Check adjacency itself: a missing
-- or duplicated edge need not change the strongly connected components.
extendedDeclarationRows = do
  let names = ["Z","A","T","imported"]
      symbols ns = D.symbols [(name,False) | name <- ns]
      slot = V.fromInt
      bound i refs = D.Bound (slot i) T.Nothing
        (foldr (R.App . R.Global . slot) (R.Constructor "()") refs)
      D.SourceEdges _ references source = D.checkedSourceEdges
        (D.BoundValues (symbols names) [bound 0 [1,2,1,3],bound 1 [],bound 2 [0]])
      rows final order activeSelector =
        let table = symbols (final ++ ["K","B"])
            selector i = T.Just (slot i,[])
            selectors = [T.Nothing,activeSelector,T.Nothing,selector 5,T.Nothing,T.Nothing]
            generated = D.GeneratedTable table (map slot [4,5]) M.empty M.empty (V.fromList selectors)
            scope i = if V.toInt i == 0 then map slot [4,2] else []
            supports = [(slot 4,map slot [0,1,1]),(slot 5,[])]
            D.DeclarationGraph _ _ result = D.extendDeclarationGraph source table (map slot order)
              generated references scope supports
        in [map V.toInt (D.neighbors result (slot i)) | i <- [0,1,2,4,5]]
  check "source edges and generated targets interleave once" [[1,5,4,2],[],[0],[1,0],[]]
    (rows names [1,5,4,2,0] T.Nothing)
  check "a redirected active selector replaces its old source target" [[5,4,2],[],[0],[1,0],[]]
    (rows names [1,5,4,2,0] (T.Just (slot 4,[])))
  check "changed source spellings reorder the reused edges" [[2,5,4,1],[],[0],[1,0],[]]
    (rows ["Z","T","A","imported"] [2,5,4,1,0] T.Nothing)

package name deps mods = P.Package (H.literal ("/packages/" ++ name ++ "/mlf-package.json"))
  (J.Object [("name",J.str (H.literal name)),("version",J.str "1.0.0"),
             ("dependencies",J.Object [(H.literal n,J.empty) | n <- deps])]) mods
modl owner name deps = P.Module name owner (H.v_concatString name ".hs") deps

permissionMemoPages = do
  let observed n = Prim.runST $ do
        memo <- Graph.newPermissionMemo n (0 :: H.Int)
        let indices = [0,511,512,1024,n-1]
        before <- mapM (Graph.readPermissionMemo memo) indices
        forM_ (zip indices [1..]) $ \(i,v) -> Graph.writePermissionMemo memo i v
        after <- mapM (Graph.readPermissionMemo memo) (reverse indices)
        hole <- Graph.readPermissionMemo memo 1023
        pure (before,after,hole)
  forM_ [4095,4096,4101,4609] $ \n -> check "permission memo page boundaries"
    ([0,0,0,0,0],[5,4,3,2,1],0) (observed n)

groupedMergePermissions = do
  let run grouped parents permissions members = Prim.runST $ do
        let count=fromIntegral (length parents)
            unused=error "merge permission read an unrelated scratch array"
        raised <- Prim.newSTArray count T.Nothing
        cache <- Prim.newSTArray count 0
        forM_ (zip3 [0..] parents permissions) $ \(i,parent,permission) -> do
          Prim.writeSTArray raised i parent
          case permission of
            Nothing -> Prim.writeSTArray cache i 0
            Just p -> Prim.writeSTArray cache i (Prim.shiftLInt (Graph.packPermissionCode p) 4)
        let state=Graph.DensePermissions 0 unused unused unused unused (Graph.FlatMemo cache)
            checkClass=if grouped then Graph.denseCheckClassMerges else Graph.denseCheckMerges
        result <- checkClass 0 raised state members
        pure (case result of T.Left err -> Left (H.unpack err); T.Right () -> Right ())
      absent=T.Nothing
      lo=T.Just minBound
      hi=T.Just maxBound
      skip=Nothing
      parents=[lo,absent,hi,absent,lo,T.Just 4,hi,lo]
      members=[0..7]
      compareChecks ps perms ms=check "grouped and pairwise protected merge checks agree"
        (run False ps perms ms) (run True ps perms ms)
  forM_ [0..255::Int] $ \bits -> do
    let perms=[Just (if testBit bits i then T.Red else [T.Inert,T.Green,T.Orange]!!(i `mod` 3)) | i<-[0..7]]
    compareChecks parents perms members
    compareChecks parents perms (reverse members)
    compareChecks parents perms [0,1,2,3,3,2,1,0]
  compareChecks parents [Just T.Green,skip,Just T.Orange,Just T.Green,Just T.Red,skip,Just T.Green,Just T.Green] members
  compareChecks parents (replicate 5 (Just T.Green)++[skip,Just T.Green,Just T.Orange]) members
  compareChecks (map T.Just [0..7]) (replicate 8 skip) members

denseRaisedAncestors = do
  let low = -41
      count = 128
      ids = [low .. low+count-1]
      index n = (n-low) `mod` 64
      parent n
        | index n==0 = T.Nothing
        | index n==33 = T.Just (n-33)
        | otherwise = T.Just (n-1)
      image n = if index n `elem` [0,8,40] then low else low+1
      entries = [(n,T.Node T.GBot (parent n) T.Flexible) | n<-ids]
      old = Graph.mkGraph (IntMap.fromDistinctAscList entries) IntMap.empty (low+count)
      quotient = Graph.mkGraph (IntMap.fromDistinctAscList (take 2 entries))
        (IntMap.fromList [(n,image n) | n<-ids,n/=image n]) (low+count)
      solve indexed wanted = Prim.runST $ do
        images <- Prim.newSTArray count low
        tree <- Prim.newSTArray count T.Nothing
        binders <- Prim.newSTArray count T.Nothing
        raised <- Prim.newSTArray count T.Nothing
        let unused = error "binder lifting read an unrelated rebinding field"
            state = Graph.DenseRebinding old quotient low (low+count-1) unused unused images
              unused unused unused tree unused unused binders raised
        forM_ ids $ \n -> do
          Graph.writeDenseInt low images n (image n)
          Graph.writeDense low binders n (parent n)
        Graph.writeDense low tree (low+1) (T.Just wanted)
        result <- (if indexed then Graph.denseRaiseBinders else Graph.denseRaiseOriginals) state entries
        case result of
          T.Left why -> pure (Left (H.unpack why))
          T.Right () -> Right <$> mapM (\n -> do
            up <- Graph.readDense low raised n
            pure (case up of T.Nothing -> Nothing; T.Just v -> Just v)) ids
      expected n
        | image n==low = Nothing
        | offset<8 || (offset>=33 && offset<40) = Just start
        | offset<33 = Just (start+8)
        | otherwise = Just (start+40)
        where offset=index n; start=n-offset
  check "duplicate images choose the nearest strict ancestor in their own binding tree"
    (Right (map expected ids)) (solve True low)
  forM_ [low,low+1,low+2] $ \wanted ->
    check "indexed lifting preserves missing and self-only ancestor diagnostics"
      (solve False wanted) (solve True wanted)

sourcePayloadChecks :: IO ()
sourcePayloadChecks = do
  let proof graph = case Solver.sourcePayloads graph of
        Solver.SourcePayloads p -> p
        _ -> error "missing source payload witness"
      graph ns = T.Graph (IntMap.fromList ns) (error "unused aliases") (error "unused fresh ID")
      node n = T.Node (T.GArr n (n+1)) (T.Just (n-1)) T.Flexible
      unused = case Solver.sourcePayloads (error "unused graph") of
        Solver.SourcePayloads _ -> True
        _ -> False
  check "constructing the payload witness leaves the graph lazy" True unused
  forM_ [0,1,4,31,128,512] $ \n -> do
    let ks = take n [-37..]
    check "payload checks traverse every valid signed-key node" ()
      (proof (graph [(k,node k) | k <- reverse ks]))
  let entries = [(9,T.Node T.GBot T.Nothing (error "positive flag")),
                 (-2,T.Node (T.GArr (error "negative child") 1) T.Nothing T.Flexible)]
  failure <- try (evaluate (proof (graph entries))) :: IO (Either ErrorCall ())
  check "payload checks keep signed key order and nested field demand" True
    (case failure of Left e -> isInfixOf "negative child" (displayException e); Right () -> False)

denseTypeBinderAncestorChecks :: IO ()
denseTypeBinderAncestorChecks = do
  let nodes = IntMap.fromList
        [(0,T.Node (T.GGen 1) T.Nothing T.Flexible),
         (1,typeNode (T.GArr 2 3) 0), (2,typeNode (T.GArr 100 5) 1),
         (3,typeNode T.GBot 1), (4,typeNode T.GBot 1), (5,typeNode T.GBot 2)]
      typeNode tag parent = T.Node tag (T.Just parent) T.Flexible
      inspect entries = case Graph.validateGraph (Graph.mkGraph entries (IntMap.singleton 100 4) 101) of
        T.Left reason -> Left (H.unpack reason)
        T.Right () -> Right ()
  check "the structural stack witnesses an indirect type binder through an alias" (Right ()) (inspect nodes)
  check "an unreachable type-bound node is still rejected"
    (Left "a type binder must structurally contain its node") (inspect (IntMap.insert 6 (typeNode T.GBot 1) nodes))
  check "the structural witness preserves missing child diagnostics" (Left "missing graph node 4")
    (inspect (IntMap.delete 4 nodes))

denseBindingValidationOrderChecks :: IO ()
denseBindingValidationOrderChecks = forM_ [1,100003] $ \stride -> do
  let at n = n * stride
      root = T.Node (T.GGen (at 1)) T.Nothing T.Flexible
      bound parent = T.Node T.GBot (T.Just (at parent)) T.Flexible
      inspect entries = case Graph.validateGraph (Graph.mkGraph (IntMap.fromList entries) IntMap.empty (at 8)) of
        T.Left reason -> Left (H.unpack reason)
        T.Right () -> Right ()
      valid = [(at 0,root), (at 1,bound 0)]
      missing = [(at 0,root), (at 1,bound 7)]
  check "binding traversal accepts a complete tree" (Right ()) (inspect valid)
  check "binding traversal diagnoses an absent parent before checking edges" (Left "missing binder")
    (inspect missing)
  check "duplicate roots precede the absent parent diagnostic" (Left "graph must have one binding root")
    (inspect (missing ++ [(at 2,root)]))
  check "binding traversal still rejects a disconnected cycle" (Left "cyclic binding tree")
    (inspect (valid ++ [(at 2,bound 3), (at 3,bound 2)]))

solvedTypeBoundsChecks :: IO ()
solvedTypeBoundsChecks = do
  let node tag parent = T.Node tag parent T.Flexible
      graph = Graph.mkGraph (IntMap.fromList
        [(0,node (T.GGen 1) T.Nothing), (1,node (T.GArr 90 20) (T.Just 0)),
         (20,node (T.GArr 50 30) (T.Just 1)), (30,T.Node (T.GCon "Int" []) (T.Just 20) T.Rigid),
         (50,node T.GBot (T.Just 20)), (90,node T.GBot (T.Just 1)), (100,node T.GBot (T.Just 0))])
        IntMap.empty 101
      right answer = case answer of
        T.Left reason -> fail (H.unpack reason)
        T.Right result -> pure result
      ids context n = [i | (T.XTyVar i,_) <- Elaborate.boundsAtIn context n]
  preparedSolver <- right (Solver.prepare graph)
  indexed <- right (Solver.finishNormalized preparedSolver)
  let simple = Elaborate.prepareTypes (Solver.solverGraph indexed)
      prepared = Elaborate.prepareSolvedTypes indexed
      roots = [0,1,20,30,50,90,100]
  check "indexed bounds agree with structural postorder" (map (ids simple) roots) (map (ids prepared) roots)
  check "index order follows the structural edges" [90,20] (ids prepared 1)
  check "a singleton bound uses the local graph node" [50] (ids prepared 20)
  check "an unreachable existential does not become a quantifier" [] (ids prepared 0)

scopeProjectionChecks :: IO ()
scopeProjectionChecks = do
  let parents = Map.fromList
        [(17,17), (4,17), (-2,4), (11,-2), (6,11), (8,4), (22,17), (13,22), (-5,-5), (5,-5)]
      gen (n,parent) = (n,T.Node (T.GGen n) (if n == parent then T.Nothing else T.Just parent) T.Flexible)
      index = Solver.indexScopes (T.Graph (IntMap.fromList (map gen (Map.toList parents))) IntMap.empty 23)
      ancestors n = n : if n == parent then [] else ancestors parent
        where parent = parents Map.! n
      common a b = take 1 (filter (`elem` ancestors b) (ancestors a))
      projected seeds = seeds ++ map (last . ancestors) seeds ++
        concat [common a b | a <- seeds, b <- seeds, a < b]
      reference seeds =
        let selected = Set.fromList (projected seeds)
            nearest = listToMaybe . filter (`Set.member` selected) . tail . ancestors
        in [(n,nearest n) | n <- Set.toAscList selected]
      hostMaybe T.Nothing = Nothing
      hostMaybe (T.Just n) = Just n
  -- Enumerate every boundary in a branching forest with sparse, signed IDs.
  -- The oracle uses parent walks and all pairs, independent of DFS ordering.
  forM_ (filterM (const [False,True]) (Map.keys parents)) $ \seeds ->
    check ("scope projection for " ++ show seeds) (reference seeds)
      [(n,hostMaybe parent) | (n,parent) <- IntMap.toList (Solver.projectScopes index (I.fromList seeds))]

finalSyntaxLeafChecks :: IO ()
finalSyntaxLeafChecks = do
  let right (T.Right x) = pure x
      right (T.Left message) = fail (H.unpack message)
      name = T.XName 1 "x"
      a = T.XTyVar 2
      intType = T.XCon "Int" []
      variable = T.XVarTerm name
      leaves = [variable, T.XIntTerm 42, T.XDoubleTerm 1.25, T.XBoolTerm True,
                T.XStringTerm "表λ", T.XPrimitive T.PAddInt [], T.XConstructor "Just" [intType],
                T.XProjection [(name,a,T.Nothing)] name, T.XInstantiationSpine name []]
      shared = T.XLet name (T.XIntTerm 3)
                 (T.XApp (T.XApp (T.XPrimitive T.PAddInt []) variable) variable)
      proofs = [T.XRefl, T.XBottom intType, T.XHyp a, T.XElim, T.XIntro a, T.XIntroKind a T.Star]
      terms = shared : leaves ++ map (T.XTypeApp variable) proofs
      bytes value = W.encode W.defaultLimits 8 [value] >>= right
  forM_ terms $ \term -> do
    let raw = Structure.toXTerm term
    graph <- right (W.planGraph W.defaultLimits [raw])
    case W.graphRoots graph of
      [root] -> do
        result <- right (Source.finalSyntaxRun graph [Source.FinalVisit root (Source.FinalTerm term)] []
          (Source.FinalSyntaxState M.empty M.empty 0 0 0))
        check "source finalization preserves the original leaf identity" True (Source.finalSyntaxUnchanged root result)
        actual <- right (Source.finalSyntaxTerm result)
        expected <- bytes raw
        got <- bytes (Structure.toXTerm actual)
        equal <- Prim.byteArrayEqual expected got
        check "source finalization preserves leaf fields and shared child order" True equal
      _ -> fail "one source-finalization graph root expected"

-- Each source row contributes a direct global read. Only the last occurrence
-- of the shared candidate environment contributes its unmasked entries.
lastFileReadOrderChecks :: IO ()
lastFileReadOrderChecks = do
  let direct = V.fromInt 20
      candidate = V.fromInt 21
      shared = T.CandidateEnvironment (T.ModuleScope (V.fromInt 17))
        [(T.InstanceEvidence,T.LexicalRef "bound"),
         (T.InstanceEvidence,T.LexicalRef "visible"),
         (T.InstanceEvidence,T.DeclRef candidate "candidate")]
      sourceRow = T.SLet "bound" (T.SGlobal direct "direct")
        (T.SGivenScope ["given"] (T.SApp (T.SWantedScope "C" shared) (T.SVar "bound")))
      describe (T.LexicalRef n) = H.unpack n
      describe (T.DeclRef _ n) = H.unpack n
      association xs = [foldl1 T.SApp xs,foldr1 T.SApp xs]
  forM_ [1,8,128] $ \count -> forM_ (association (replicate count sourceRow)) $ \expression -> do
    forM_ [False,True] $ \inventory ->
      check "file last reads keep source order and retain the rightmost shared environment"
        (concat (replicate count ["direct","given"]) ++ ["visible","candidate"])
        (map describe (D.fileLastValueOccurrences inventory expression))
    check "declaration reads preserve every direct occurrence before the final candidate"
      (replicate count "direct" ++ ["candidate"])
      (map describe (D.fileLastDeclarationOccurrences expression))

capturedGivenChecks :: IO ()
capturedGivenChecks = do
  let source = H.literal (unlines
        ["class Score a where { score :: a -> Int };"
        ,"instance Score Int where { score = \\n -> addInt n 10 };"
        ,"instance Score Bool where { score = \\b -> if b then 100 else 0 };"
        ,"let { loop fuel x = if eqInt fuel 0 then score x else"
        ,"  let helper = \\y -> addInt (score y) (loop (subInt fuel 1) x) in"
        ,"  addInt (helper 1) (helper True) } in loop 1 3"])
  compiled <- Compiler.compile "CapturedGivens.emlf" source >>= \outcome -> case outcome of
    T.Left err -> fail (H.unpack (CompilerCore.prettyError err))
    T.Right result -> pure result
  let term = Compiler.compiledTerm compiled
  case Runtime.prepare False term of
    T.Left message -> fail (H.unpack message)
    T.Right (datatypes,_) -> case Runtime.integer
      (Runtime.evaluate datatypes (Runtime.REnv M.empty) (X.erase term)) of
        T.Left message -> fail (H.unpack message)
        T.Right result -> check "a captured given preserves each owned dictionary specialization" 137 result

evidenceInventoryChecks :: IO ()
evidenceInventoryChecks = do
  let ty n = let v = T.XTyVar n in T.XForall v T.XBot (T.XArrow (T.XVar v) (T.XVar v))
      rows = [(T.XName n "first",ty n) | n <- [-128..128]]
      copies = [(T.XName n "second",ty (n+1)) | n <- [128,127..(-128)]]
      conflict = (T.XName 2 "other",T.XCon "Int" [])
      inspect (T.Left e) = Left (H.unpack e)
      inspect (T.Right entries) = Right [(X.nameId n,H.unpack (X.nameHint n),H.unpack (Pretty.prettyType t)) | (n,t) <- entries]
      candidate (n,t) = EvidenceBoundary.Candidate T.InstanceEvidence n t
      scope i entries = EvidenceBoundary.EvidenceScope i (map candidate entries)
      selected scopes = case EvidenceBoundary.mergeAuthorized 0 scopes rows of
        T.Left e -> Left (H.unpack e)
        T.Right (_,_,combined) -> inspect (T.Right combined)
  forM_ [[],rows,copies ++ rows,rows ++ copies,rows ++ [conflict]] $ \entries ->
    check "indexed evidence merge agrees with the ordered merge"
      (inspect (Std.foldM EvidenceBoundary.mergeType [] entries))
      (inspect (EvidenceBoundary.mergeTypes entries))
  let extra = (T.XName 129 "root",ty 7)
      hidden = (T.XName 130 "hidden",ty 8)
  forM_ [[scope 0 (extra:copies)], [scope 1 [hidden],scope 0 (extra:copies)]] $ \scopes ->
    check "only the authorized scope contributes new evidence"
      (inspect (T.Right (rows ++ [extra]))) (selected scopes)
  check "a conflict in another scope still fails"
    (Left "conflicting ambient/candidate parameter types") (selected [scope 0 [extra],scope 1 [conflict]])
  let names = map fst (rows ++ copies)
  check "duplicate evidence identities retain the first occurrence"
    [(-128,"first"),(-127,"first")] (take 2 [(X.nameId n,H.unpack (X.nameHint n)) | n <- EvidenceBoundary.nubNames names])
  check "evidence identities ignore hints" (length rows) (length (EvidenceBoundary.nubNames names))
  check "different labels cannot disguise duplicate evidence" False (EvidenceBoundary.uniqueNames names)

inferredDictionaryPrefixChecks :: IO ()
inferredDictionaryPrefixChecks = do
  let a = T.XTyVar 10
      b = T.XTyVar 11
      d1 = T.XName 12 "first"
      d2 = T.XName 13 "second"
      dictionary v = T.XCon "DictTest" [T.XVar v]
      first = dictionary a
      registry = M.fromList H.v_compareString [("Test", "DictTest")]
      labels = [("first", "Test", "DictTest"), ("second", "Test", "DictTest")]
      quantified = T.XForall a T.XBot . T.XForall b T.XBot
      abstracted = T.XTypeAbs a T.XBot . T.XTypeAbs b T.XBot
      scheme second = quantified (T.XArrow first (T.XArrow second second))
      rhs second = abstracted (T.XAbs d1 first (T.XAbs d2 second (T.XVarTerm d2)))
      right (T.Right value) = pure value
      right (T.Left message) = fail (H.unpack message)
      compact second = right (EvidenceBoundary.compactInferredPrefix registry labels (scheme second) (rhs second))
  case EvidenceBoundary.compactInferredPrefix registry (reverse labels) (scheme first) (rhs first) of
    T.Left message -> check "swapped evidence labels" "inferred evidence prefix changed source identity" (H.unpack message)
    T.Right _ -> fail "accepted swapped labels for identical inferred predicates"
  shared <- compact first
  case shared of
    T.Nothing -> fail "identical inferred predicates retained two dictionary parameters"
    T.Just (target, term, classes) -> do
      check "one inferred class remains" ["Test"] (map H.unpack classes)
      check "only one dictionary arrow remains" True
        (XT.alphaEq target (quantified (T.XArrow first first)))
      datatypes <- right (Data.validateDeclarations [T.DataDecl "DictTest" ["a"] [T.ConstructorDecl "TestDict" []]])
      actual <- right (XCheck.inferWithData datatypes (T.XEnv M.empty M.empty) term)
      check "compacted dictionary alias checks" True (XT.alphaEq actual target)
  let concrete = T.XCon "DictTest" [T.XCon "Int" []]
      headName = T.XName 80 "identity"
      headType = T.XForall a T.XBot (T.XArrow concrete concrete)
      env = T.XEnv M.empty (M.singleton headName headType)
      originalType = T.XArrow concrete (T.XArrow concrete concrete)
      rows = [("Int",False,T.XVarTerm d2)]
  datatypes <- right (Data.validateDeclarations [T.DataDecl "DictTest" ["a"] [T.ConstructorDecl "TestDict" []]])
  forM_ [T.XInstantiationSpine headName rows, X.expandInstantiationSpine headName rows,
         T.XInstantiationSpine d2 []] $ \body -> do
    let original = T.XAbs d1 concrete (T.XAbs d2 concrete body)
    before <- right (XCheck.inferWithData datatypes env original)
    check "dictionary spine fixture is well typed" True (XT.alphaEq before originalType)
    compacted <- right (EvidenceBoundary.compactInferredPrefix registry labels originalType original)
    case compacted of
      T.Just (ty,term,[_]) -> do
        after <- right (XCheck.inferWithData datatypes env term)
        check "spine heads and operands refer to the retained dictionary" True
          (XT.alphaEq ty after && XT.alphaEq ty (T.XArrow concrete concrete))
      _ -> fail "expected exactly one retained dictionary"
  distinct <- compact (dictionary b)
  case distinct of
    T.Nothing -> pure ()
    T.Just _ -> fail "distinct type variables shared an inferred dictionary"
  let ambient = T.XName 70 "unused"
      candidates = [(T.InstanceEvidence, "instance", first)]
      term = T.XIntTerm 0
  [candidate] <- right (Source.candidateParameters [(ambient, first)] term candidates)
  check "definition-site evidence reserves unused ambient names" 71
    (X.nameId (EvidenceBoundary.candidateName candidate))
  case Source.candidateParameters [(T.XName 9223372036854775807 "unused", first)] term candidates of
    T.Left message -> check "evidence identity exhaustion" "evidence identity supply exhausted" (H.unpack message)
    T.Right _ -> fail "definition-site evidence identity wrapped"

dictionaryApplicationChecks :: IO ()
dictionaryApplicationChecks = do
  let names = map (H.literal . ("given" ++) . show) [0..7 :: Int]
      formals = map (H.literal . ("parameter" ++) . show) [0..7 :: Int]
      values = concat [[T.SIntLit n,T.SBoolLit enabled] |
        (n,enabled) <- [(2,True),(3,False),(5,False),(7,True)]]
      apply f = foldl T.SApp (T.SPrimitive f)
      contribution (number,flag) = apply T.PIfThenElse [T.SVar flag,T.SVar number,T.SIntLit 0]
      body = foldl (\a b -> apply T.PAddInt [a,b]) (T.SIntLit 0)
        (map contribution (zip (takeEveryOther formals) (takeEveryOther (drop 1 formals))))
      takeEveryOther (a:_:rest) = a : takeEveryOther rest
      takeEveryOther xs = xs
      abstraction given result = T.SLam given T.Nothing result
      callee = foldr abstraction body formals
      plain = foldl T.SApp (T.SVar "consume") (map T.SVar names)
      grouped = T.SApplyDictionaries (T.LexicalRef "consume") names
      replacements = M.fromList H.v_compareString [(last names,"Evidence")]
      lambdaArguments call = foldl T.SApp (foldr abstraction call names) values
      letArguments call = foldr (uncurry T.SLet) call (zip names values)
      run into call = do
        compiled <- case CompilerCore.finishCompilation (T.SProgram [] (T.SLet "consume" callee (into call)),M.empty) of
          T.Left err -> fail (H.unpack (CompilerCore.prettyError err))
          T.Right result -> pure result
        case Runtime.integer (Runtime.evaluate Data.emptyDataEnv (Runtime.REnv M.empty)
          (X.erase (CompilerCore.compiledTerm compiled))) of
          T.Left message -> fail (H.unpack message)
          T.Right value -> pure value
  forM_ [lambdaArguments,letArguments] $ \arguments -> do
    plainValue <- run arguments plain
    check "ordinary mixed-argument application" 9 plainValue
    groupedValue <- run arguments grouped
    check "implicit application preserves argument order and types" plainValue groupedValue
  check "a dictionary placeholder receives the same evidence as an ordinary variable" True
    (Equality.eqSExpr (Classes.closeWanted replacements [] plain) (Classes.closeWanted replacements [] grouped))

  let referenceName (T.LexicalRef n) = H.unpack n
      referenceName (T.DeclRef _ n) = H.unpack n
      scoped f ns = T.SBindDictionaries ["hidden"] (T.SApplyDictionaries f ns)
      inputs = replicate 65536 "hidden" ++ ["$MLF.Infix.visible","hidden","last"]
      lexical = scoped (T.LexicalRef "callee") inputs
      declared = scoped (T.DeclRef (V.fromInt 23) "callee") inputs
      expected = ["callee","visible","last"]
  check "long dictionary call skips masked arguments in source order" expected
    (map referenceName (D.fileValueOccurrences False lexical))
  check "last-read walk preserves the visible dictionary sequence" expected
    (map referenceName (D.fileLastValueOccurrences False lexical))
  check "declaration walk keeps only the indexed callee" ["callee"]
    (map referenceName (D.fileDeclarationOccurrences declared))
  check "last-declaration walk keeps only the indexed callee" ["callee"]
    (map referenceName (D.fileLastDeclarationOccurrences declared))
  check "value reads produce a prefix without demanding later arguments" ["callee","visible"]
    (take 2 (map referenceName (D.fileValueOccurrences False
      (scoped (T.LexicalRef "callee") ("$MLF.Infix.visible" : error "forced later dictionaries")))))
  check "declaration walk skips the spelling of a lexical argument" ["callee"]
    (map referenceName (D.fileDeclarationOccurrences
      (scoped (T.DeclRef (V.fromInt 23) "callee") [error "forced a lexical spelling"])))

variableApplicationChecks :: IO ()
variableApplicationChecks = do
  let identity = T.SLam "x" T.Nothing (T.SVar "x")
      local = T.SVar "f"
      call = T.SApp local
      binding rhs body = T.SLet "f" rhs body
      int n = T.SIntLit n
      boolean = T.SBoolLit True
      route generate body = case generate (T.SProgram [] body) of
        T.Right constraints -> case C.form (C.skeleton constraints) of
          T.FBinding _ _ use _ -> case C.form use of
            T.FApplySpine (T.SpineVariable _ _) [_] -> pure True
            T.FApply _ _ _ _ -> pure False
            _ -> fail "unexpected variable application form"
          _ -> fail "missing application binding"
        T.Left message -> fail (H.unpack message)
      ordinary = binding identity (call (int 3))
      slot = V.fromInt 7
      declared = T.SDeclScope [slot] (binding identity (T.SApp (T.SGlobal slot "f") (int 3)))
      barrier = T.SLetRec [("g",T.InferRecursive,identity)] (T.SApp (T.SVar "g") (int 3))
  forM_ [ordinary,declared] $ \program -> do
    check "file call instantiates the named scheme directly" True =<< route C.generateFileProgram program
    check "reference call retains the variable generalization" False =<< route C.generateProgram program
  forM_ [binding boolean (call (int 3)),binding identity (call barrier),
         binding identity (call (iterate call (int 3) !! 8))] $ \program ->
    check "unknown arrow, recursive operand, and deep operand retain ordinary application" False
      =<< route C.generateFileProgram program
  let choose condition yes no = foldl T.SApp (T.SPrimitive T.PIfThenElse) [condition,yes,no]
      independent = binding identity (choose (call boolean) (call (int 17)) (int 0))
  forM_ [C.generateFileProgram,C.generateProgram] $ \generate -> do
    result <- case CompilerCore.finishCompilationWith generate (T.SProgram [] independent,M.empty) of
      T.Left problem -> fail (H.unpack (CompilerCore.prettyError problem))
      T.Right result -> pure result
    check "independent calls preserve the checked result type" True
      (XT.alphaEq (CompilerCore.inferredType result) (T.XCon "Int" []))
    case Runtime.integer (Runtime.evaluate Data.emptyDataEnv (Runtime.REnv M.empty)
      (X.erase (CompilerCore.compiledTerm result))) of
      T.Left problem -> fail (H.unpack problem)
      T.Right value -> check "independent Bool and Int calls evaluate" 17 value

recursiveBatchAdmissionChecks :: IO ()
recursiveBatchAdmissionChecks = do
  let declaration index hint = T.DeclRef (V.fromInt index) hint
      first = declaration 1 "first"
      second = declaration 2 "second"
      imported = declaration 3 "imported"
      local = T.LexicalRef "local"
      given = T.LexicalRef "compilerGiven0"
      variable (T.DeclRef slot hint) = T.CGlobal slot hint
      variable (T.LexicalRef hint) = T.CVar hint
      member owner body = [(owner, T.InferRecursive, body)]
      literal = T.CInt 1
      emptyScope = C.BindingEnv M.empty M.empty
      term = T.XName 10 "reference"
      graph = Graph.mkGraph (IntMap.fromList
        [(0, T.Node (T.GGen 1) T.Nothing T.Flexible),
         (1, T.Node (T.GCon "Int" []) (T.Just 0) T.Rigid),
         (2, T.Node (T.GGen 1) (T.Just 0) T.Flexible)]) IntMap.empty 11
      admits scope body = C.closedRecursiveBatch graph scope [member first body, member second literal]
      sizes = map length . C.independentRecursiveBatches
      closed = C.bindTerm emptyScope imported (T.Poly term 0)
      open = C.bindTerm emptyScope imported (T.Poly term 2)
      captured = C.bindTerm emptyScope given (T.Mono term 1)
      candidates ref = T.CandidateEnvironment (T.ModuleScope (V.fromInt 0)) [(T.GivenEvidence, ref)]
      wanted ref = T.CWantedScope "D" (candidates ref)
      application ref = T.CApplyScopedDictionaries first [("D", candidates ref)]
  check "no inferred declarations form no batches" [] (sizes [])
  check "one inferred declaration preserves the singleton cutoff" [1] (sizes [member first literal])
  check "two independent inferred declarations can share a solve" [2]
    (sizes [member first literal, member second literal])
  check "a dependency on a later declaration ends a batch" [1, 1]
    (sizes [member first (variable second), member second literal])
  check "a dependency on an earlier declaration ends a batch" [1, 1]
    (sizes [member first literal, member second (variable first)])
  check "a dependency in a wanted scope ends a batch" [1, 1]
    (sizes [member first (wanted second), member second literal])
  check "a dependency in a scoped dictionary operand ends a batch" [1, 1]
    (sizes [member first (application second), member second literal])
  check "independent closed Poly permits batching" True (admits closed (variable imported))
  check "open Poly preserves sequential inference" False (admits open (variable imported))
  check "unsolved Mono preserves sequential inference" False
    (admits (C.bindTerm emptyScope imported (T.Mono term 1)) (variable imported))
  check "missing declaration preserves sequential inference" False (admits emptyScope (variable imported))
  check "unshadowed primitive permits batching" True (admits emptyScope (T.CVar "addInt"))
  check "lexically shadowed primitive preserves sequential inference" False
    (admits (C.bindTerm emptyScope (T.LexicalRef "addInt") (T.Mono term 1)) (T.CVar "addInt"))
  check "a local recursive member preserves sequential inference" False
    (C.closedRecursiveBatch graph emptyScope [member local literal, member second literal])
  check "a captured lexical reference preserves sequential inference" False (admits captured (variable given))
  check "a scope introducing a lexical given preserves sequential inference" False
    (admits captured (T.CGivenScope ["compilerGiven0"] literal))
  check "a scoped wanted with a lexical given preserves sequential inference" False
    (admits captured (wanted given))
  check "a scoped application with a lexical given preserves sequential inference" False
    (admits captured (application given))

recursiveExportBatchChecks :: IO ()
recursiveExportBatchChecks = do
  let input = Graph.mkGraph (IntMap.fromList
        [(0,T.Node (T.GGen 1) T.Nothing T.Flexible),
         (1,T.Node (T.GCon "Int" []) (T.Just 0) T.Rigid),
         (2,T.Node (T.GGen 3) (T.Just 0) T.Flexible),
         (3,T.Node (T.GArr 4 5) (T.Just 2) T.Flexible),
         (4,T.Node (T.GArr 6 7) (T.Just 2) T.Flexible),
         (5,T.Node (T.GArr 7 6) (T.Just 2) T.Flexible),
         (6,T.Node T.GBot (T.Just 2) T.Flexible),
         (7,T.Node (T.GCon "Int" []) (T.Just 2) T.Rigid)])
        (IntMap.fromList [(11,4)]) 13
      sequential graph members = case members of
        [] -> T.Right ([],graph)
        (source,destination):rest -> case Graph.materializeCheckedExport 2 source destination 0 graph of
          T.Left why -> T.Left why
          T.Right (export,next) -> case sequential next rest of
            T.Left why -> T.Left why
            T.Right (exports,result) -> T.Right (export:exports,result)
      sameExport (x,m) (y,n) = x == y && IntMap.eqIntMap (==) m n
      same left right = case (left,right) of
        (T.Left why,T.Left message) -> Prim.eqString why message
        (T.Right (xs,g),T.Right (ys,h)) -> length xs == length ys && and (zipWith sameExport xs ys) &&
          Graph.nextId g == Graph.nextId h && IntMap.eqIntMap Graph.equalNode (Graph.nodes g) (Graph.nodes h) &&
          IntMap.eqIntMap (==) (Graph.links g) (Graph.links h)
        _ -> False
      cases = [[(4,8),(5,9)],[(5,9),(11,8),(4,10)],[(4,8),(4,8)],
               [(32,8),(5,4)],[(2,8),(32,9)],[(4,8),(32,9)],[(4,8),(13,9)]]
  case Graph.validateGraph input of
    T.Left message -> fail (H.unpack message)
    T.Right () -> pure ()
  forM_ cases $ \members ->
    check ("batched recursive exports preserve copies and first diagnostic " ++ show members) True
      (same (sequential input members) (Graph.materializeCheckedExports 2 members 0 input))
  case Graph.materializeCheckedExports 2 [(4,8),(5,9)] 0 input of
    T.Right ([_,_],_) -> pure ()
    _ -> fail "expected two checked recursive exports"

localExpansionChecks :: IO ()
localExpansionChecks = do
  let right label answer = case answer of
        T.Left why -> fail (label ++ ": " ++ H.unpack why)
        T.Right value -> pure value
      outcome actual = case actual of
        T.Left why -> Left (H.unpack why)
        T.Right _ -> Right ()
      same a b = IntMap.eqIntMap Graph.equalNode (Graph.nodes a) (Graph.nodes b) &&
        IntMap.eqIntMap (==) (Graph.links a) (Graph.links b) && Graph.nextId a == Graph.nextId b
  forM_ [(0,1),(-101,8192)] $ \(offset,stride) -> do
    let at n = offset + stride*n
        node tag parent flag = T.Node (Graph.mapTag at tag) (maybe T.Nothing (T.Just . at) parent) flag
        gen n parent = node (T.GGen n) parent T.Flexible
        original flag tag = Graph.mkGraph (IntMap.fromList [(at n,v) | (n,v) <-
          [(0,gen 1 Nothing), (1,node T.GBot (Just 0) T.Flexible),
           (2,gen 3 (Just 0)), (3,node (T.GArr 4 4) (Just 2) T.Flexible),
           (4,node T.GBot (Just 3) T.Flexible), (5,gen 6 (Just 0)),
           (6,node (T.GArr 8 11) (Just 5) T.Flexible), (8,node T.GBot (Just 0) flag),
           (11,node tag (Just 5) T.Flexible), (12,node (T.GCon "Int" []) (Just 5) T.Rigid),
           (13,gen 14 (Just 5)), (14,node (T.GArr 11 11) (Just 13) T.Flexible)]])
          (IntMap.fromList [(at 16,at 6),(at 17,at 16)]) (at 18)
        source = at 2
        destination = at 17
    initial <- right "prepare local expansion" (Solver.prepare (original T.Flexible (T.GArr 12 12)))
    -- Reuse the component solver as a differential oracle for file batches.
    -- Include unrelated scopes, type binders, aliases, missing endpoints and
    -- conflicting constraints. The second pair can expose stale reverse edges.
    let fileInput = Solver.graph initial
        endpoints = map at [0,1,3,4,6,8,11,12,14,17,99]
        batches = [ [(a,b)] | a <- endpoints, b <- endpoints ] ++
          [ [(at 1,at 8),(at 4,at 12)], [(at 4,at 12),(at 1,at 8)]
          , [(at 1,at 3),(at 3,at 17)], [(at 3,at 12),(at 4,at 99)] ]
    forM_ batches $ \pairs -> do
      let expectedBatch = Solver.solverUnify pairs initial
          actualBatch = Solver.solveFileGraph fileInput pairs []
          label = "initial file equations " ++ show pairs
      check (label ++ " preserve the first diagnostic") (outcome expectedBatch) (outcome actualBatch)
      case (expectedBatch, actualBatch) of
        (T.Right reference,T.Right result) -> do
          checked <- right (label ++ " audit reverse edges") (Solver.finish result)
          check (label ++ " preserve every node, link and fresh ID") True
            (same (Solver.graph reference) checked)
        _ -> pure ()
    -- A graft into the outer scope forces every node along this inner
    -- arrow spine to lift. The first pass only sees the first missing
    -- domination. Rebinding the whole graft must expose all later lifts.
    forM_ [1,8,128] $ \depth -> do
      let spine n = node (if n == depth+3 then T.GBot else T.GArr (n+1) (n+1)) (Just 2) T.Flexible
          rows = [(0,gen 1 Nothing),(1,node T.GBot (Just 0) T.Flexible),(2,gen 3 (Just 0))] ++
                 [(n,spine n) | n <- [3..depth+3]]
          nested = Graph.mkGraph (IntMap.fromList [(at n,v) | (n,v) <- rows]) IntMap.empty (at (depth+4))
          equation = [(at 1,at 3)]
      ready <- right "prepare nested binder lifts" (Solver.prepare nested)
      reference <- right "project nested binder lifts" (Solver.solverUnify equation ready)
      result <- right "batch nested binder lifts" (Solver.solveFileGraph nested equation [])
      checked <- right "audit nested binder lifts" (Solver.finish result)
      check "full graft lift preserves nodes and aliases" True (same (Solver.graph reference) checked)
      check "last arrow descendant lifts to outer scope" True
        (Graph.equalMaybeInt (Graph.binder (Graph.nodeAt checked (at (depth+3)))) (T.Just (at 0)))
    (root,_,frontier,expanded) <- right "expand shared variable" (Solver.expandedGraphPrepared source destination initial)
    let first = Graph.nextId (Solver.graph initial)
        fresh = Solver.allocatedNodes first (Graph.nextId expanded) (Graph.nodes expanded)
        equations = frontier ++ [(root,destination)]
    expected <- right "raw graph unification" (Graph.unify equations expanded)
    local <- right "unify local expansion" (Solver.unifyExpandedLocally equations initial expanded (at 5) fresh root)
    actual <- right "finish local expansion" (Solver.finish local)
    check "local expansion preserves the full graph and alias chain" True (same expected actual)
    prepared <- right "unify prepared expansion" (Solver.instantiateExpandedPrepared source destination initial)
    integrated <- right "finish prepared expansion" (Solver.finish prepared)
    check "prepared expansion publishes exact tags, binders and flags" True (same expected integrated)
    batch <- right "solve the same edge with a batch-owned scope index"
      (Solver.solveGenerated (original T.Flexible (T.GArr 12 12)) [] [T.Instantiate (T.Edge source destination)])
    batchGraph <- right "audit the batch-owned scope index" (Solver.finish batch)
    check "scope ancestry preserves the raw graph and alias chain" True (same expected batchGraph)
    fileBatch <- right "solve the file-generated graph"
      (Solver.solveFileGraph (original T.Flexible (T.GArr 12 12)) [] [T.Instantiate (T.Edge source destination)])
    fileGraph <- right "finish the file-generated graph" (Solver.finish fileBatch)
    check "file-generated expansion preserves nodes, links and identities" True (same expected fileGraph)
    let T.Solver raw parents descendants (T.ScopeIndex intervals jumps) = initial
        falseInterval = IntMap.get (at 5) intervals
        forged = T.Solver raw parents descendants (T.ScopeIndex (IntMap.insert (at 2) falseInterval intervals) jumps)
    check "forged scope intervals claim two unrelated scopes coincide" True
      (Solver.scopeContains (Solver.scopeIndex forged) (at 2) (at 5))
    check "manual binder lift follows the actual graph for sibling scopes"
      (Left "a node's binder cannot be lowered")
      (outcome (Solver.liftAncestors (Solver.graph forged) raw (at 2) I.empty (T.Just (at 5))))
    check "a fabricated interval still fails the public solver audit"
      (Left "incremental graph index disagrees with the graph") (outcome (Solver.finish forged))
    let before = Graph.mkGraph (Graph.nodes expanded) IntMap.empty (Graph.nextId expanded)
        canonical = [(Graph.resolve expanded a, Graph.resolve expanded b) | (a,b) <- equations]
    kinds <- right "compute original equation kinds" (Graph.kindsAt before (concatMap Graph.equationNodes canonical))
    quotient <- right "compute first-order classes once" (Graph.foldE (Graph.firstOrder kinds) before canonical)
    (continued,_) <- right "complete the component from its existing classes"
      (Solver.unifyPreparedFromQuotient Solver.Uncached equations initial expanded first fresh quotient)
    continuedGraph <- right "finish the widened component" (Solver.finish continued)
    check "reusing the equation classes preserves external aliases and binders" True (same expected continuedGraph)
    let typeBinderExpected = outcome (Solver.instantiateWithFreshBottom source (at 4) initial)
    check "the reference rejects a copy into an ordinary type binder before solving equations"
      (Left "a type binder must structurally contain its node") typeBinderExpected
    check "prepared type-binder admission returns the same structural diagnostic" typeBinderExpected
      (outcome (Solver.instantiateExpandedPrepared source (at 4) initial))
    let scopeTarget = at 5
        scopeError = outcome (Solver.instantiateWithFreshBottom source scopeTarget initial)
    check "the component rejects a generalization as an instance target"
      (Left "cannot unify generalization nodes") scopeError
    check "a generalization target goes straight to the component plan" scopeError
      (outcome (Solver.instantiateExpandedPrepared source scopeTarget initial))
    forM_ [(T.Rigid,T.GArr 12 12),(T.Flexible,T.GArr 8 8)] $ \(flag,tag) -> do
      invalid <- right "prepare rejected expansion" (Solver.prepare (original flag tag))
      let expectedError = outcome (Solver.instantiateWithFreshBottom source destination invalid)
      case expectedError of
        Left _ -> check "prepared expansion retains the original diagnostic" expectedError
          (outcome (Solver.instantiateExpandedPrepared source destination invalid))
        Right () -> fail "expected the reference expansion to reject the input"
    let boxed target = Graph.mkGraph (IntMap.fromList [(at n,v) | (n,v) <-
          [(0,gen 1 Nothing), (1,node T.GBot (Just 0) T.Flexible),
           (2,gen 3 (Just 0)), (3,node (T.GCon "Box" [1]) (Just 2) T.Flexible),
           (5,gen 6 (Just 0)), (6,node (T.GCon target [8]) (Just 5) T.Flexible),
           (8,node (T.GCon "Int" []) (Just 6) T.Flexible)]]) IntMap.empty (at 10)
        boxedTarget = at 6
    boxedSolver <- right "prepare expansion with an external type variable" (Solver.prepare (boxed "Box"))
    (boxedRoot,_,boxedFrontier,boxedExpanded) <- right "copy boxed type"
      (Solver.expandedGraphPrepared source boxedTarget boxedSolver)
    check "boxed expansion has one external equation" 1 (length boxedFrontier)
    boxedExpected <- right "unify boxed type with the full graph"
      (Graph.unify (boxedFrontier ++ [(boxedRoot,boxedTarget)]) boxedExpanded)
    boxedPrepared <- right "unify boxed type with the prepared solver"
      (Solver.instantiateExpandedPrepared source boxedTarget boxedSolver)
    boxedActual <- right "finish boxed expansion" (Solver.finish boxedPrepared)
    check "local boxed expansion preserves the full graph and alias chain" True (same boxedExpected boxedActual)
    mismatch <- right "prepare a different constructor" (Solver.prepare (boxed "Other"))
    let rejected = outcome (Solver.instantiateWithFreshBottom source boxedTarget mismatch)
    case rejected of
      Left _ -> do
        check "local attempt preserves the constructor mismatch diagnostic" rejected
          (outcome (Solver.instantiateExpandedPrepared source boxedTarget mismatch))
        (wrongRoot,_,wrongFrontier,wrongExpanded) <- right "expand mismatched constructors"
          (Solver.expandedGraphPrepared source boxedTarget mismatch)
        let firstWrong = Graph.nextId (Solver.graph mismatch)
            wrongFresh = Solver.allocatedNodes firstWrong (Graph.nextId wrongExpanded) (Graph.nodes wrongExpanded)
            mismatchPlan = Solver.solveLocalExpansion True
              (wrongFrontier ++ [(wrongRoot,boxedTarget)]) mismatch wrongExpanded wrongFresh
        check "constructor mismatch is admitted to the local solve" True
          (Solver.localExpansionAdmissible (Solver.preparedFragmentCheck firstWrong)
            wrongExpanded (at 5) wrongFresh wrongRoot)
        case mismatchPlan of
          T.Right (Solver.LocalRejected message) ->
            check "first-order rejection uses the original projected diagnostic directly" rejected (Left (H.unpack message))
          _ -> fail "expected a local constructor mismatch"
      Right () -> fail "expected mismatched constructors to be rejected"
    let liftInput = Graph.mkGraph (IntMap.fromList [(at n,v) | (n,v) <-
          [(0,gen 1 Nothing), (1,node T.GBot (Just 0) T.Flexible),
           (5,gen 6 (Just 0)), (6,node (T.GArr 7 9) (Just 5) T.Flexible),
           (7,node (T.GArr 8 8) (Just 6) T.Flexible),
           (8,node (T.GArr 10 11) (Just 6) T.Flexible),
           (9,node T.GBot (Just 6) T.Flexible),
           (10,node (T.GCon "Int" []) (Just 6) T.Flexible),
           (11,node (T.GCon "Bool" []) (Just 6) T.Flexible)]])
          IntMap.empty (at 12)
        liftRoot = at 12
        liftFresh = node T.GBot (Just 5) T.Flexible
        addLiftFresh input = Graph.mkGraph (Graph.insertNodeMap liftRoot liftFresh (Graph.nodes input))
          IntMap.empty (at 13)
        liftExpanded = addLiftFresh liftInput
        liftEquations = [(liftRoot,at 7)]
    liftSolver <- right "prepare local graft with nested structural parents" (Solver.prepare liftInput)
    liftExpected <- right "retain all graft binder dependencies" (Graph.unify liftEquations liftExpanded)
    liftPlan <- right "place all affected binders before publishing"
      (Solver.unifyExpandedLocally liftEquations liftSolver liftExpanded (at 5) [(liftRoot,liftFresh)] liftRoot)
    liftActual <- right "finish local graft" (Solver.finish liftPlan)
    check "local graft widens the binder through two structural edges" True
      (all (Graph.equalMaybeInt (T.Just (at 5)) . Graph.binder . Graph.nodeAt liftActual . at) [7,8,10,11])
    check "local graft preserves unrelated binders and exact graph identity" True (same liftExpected liftActual)
    let inertUnderRigid = Graph.setNode (at 6) (node (T.GArr 7 9) (Just 5) T.Rigid) liftInput
        solveLiftLocally input = do
          solver <- right "prepare protected-variable scope" (Solver.prepare input)
          pure (Solver.unifyExpandedLocally liftEquations solver (addLiftFresh input)
            (at 5) [(liftRoot,liftFresh)] liftRoot)
        redUnderRigid =
          Graph.setNode (at 9) (node T.GBot (Just 7) T.Flexible)
            (Graph.setNode (at 7) (node (T.GArr 8 9) (Just 6) T.Flexible)
              (Graph.setNode (at 6) (node (T.GArr 7 7) (Just 5) T.Rigid) liftInput))
    inertExpected <- right "general unifier allows inert nodes to rise"
      (Graph.unify liftEquations (addLiftFresh inertUnderRigid))
    inertLocal <- solveLiftLocally inertUnderRigid >>= right "local permissions allow inert nodes to rise"
    inertActual <- right "finish locally checked inert graft" (Solver.finish inertLocal)
    check "exact local permissions preserve the raised graph" True (same inertExpected inertActual)
    let redExpected = outcome (Graph.unify liftEquations (addLiftFresh redUnderRigid))
    check "general unifier protects a flexible type above a bottom" (Left "cannot raise a protected type variable") redExpected
    redLocal <- solveLiftLocally redUnderRigid
    check "local permissions preserve rejection of a protected lift" redExpected (outcome redLocal)
    redSolver <- right "prepare protected lift with competing errors" (Solver.prepare redUnderRigid)
    let concrete = node (T.GCon "Int" []) (Just 5) T.Flexible
        competing = Graph.mkGraph
          (Graph.insertNodeMap (at 13) concrete (Graph.nodes (addLiftFresh redUnderRigid)))
          IntMap.empty (at 14)
        bothEquations = liftEquations ++ [(at 9,at 13)]
        originalError = outcome (Graph.unify bothEquations competing)
        permissionResult = Solver.unifyExpandedLocallyWith Solver.validFreshFragment
          bothEquations redSolver competing (at 5) [(liftRoot,liftFresh),(at 13,concrete)] liftRoot
    check "a competing protected instantiation retains the first diagnostic" redExpected originalError
    case permissionResult of
      T.Right (Solver.LocalRejected message) ->
        check "complete local plan returns the exact rejection directly" originalError (Left (H.unpack message))
      _ -> fail "expected a definitive local permission rejection"
    case Solver.unifyExpandedLocallyWith (\_ _ _ _ -> False) liftEquations
        redSolver (addLiftFresh redUnderRigid) (at 5) [(liftRoot,liftFresh)] liftRoot of
      T.Left _ -> pure ()
      T.Right _ -> fail "an unchecked fragment cannot issue a definitive permission rejection"
    let cyclicEquations = liftEquations ++ [(at 9,at 6)]
        liftFragment = [(liftRoot,liftFresh)]
        cycleExpected = outcome (Solver.unifyPreparedFallback cyclicEquations liftSolver liftExpanded
          liftRoot liftFragment)
    case Solver.unifyExpandedLocallyWith Solver.validFreshFragment
        cyclicEquations liftSolver liftExpanded (at 5) liftFragment liftRoot of
      T.Right (Solver.LocalNeedsComponent _ partial) ->
        case cycleExpected of
          Left _ -> check "the widened plan preserves the cycle diagnostic"
            cycleExpected (outcome (Solver.unifyPreparedFromQuotient Solver.Uncached cyclicEquations
              liftSolver liftExpanded liftRoot liftFragment partial))
          Right () -> fail "expected the reference component to reject an occurs check"
      _ -> fail "expected the first-order result to survive the local occurs check"
    let scopedArrow = Graph.mkGraph (IntMap.fromList [(at n,v) | (n,v) <-
          [(0,gen 1 Nothing), (1,node T.GBot (Just 0) T.Flexible),
           (2,gen 3 (Just 0)), (3,node (T.GArr 4 5) (Just 2) T.Flexible),
           (4,node (T.GCon "Int" []) (Just 3) T.Rigid),
           (5,node (T.GArr 6 7) (Just 3) T.Rigid),
           (6,node (T.GCon "Int" []) (Just 5) T.Rigid),
           (7,node (T.GCon "Int" []) (Just 5) T.Rigid),
           (10,gen 11 (Just 0)), (11,node T.GBot (Just 10) T.Flexible),
           (12,node (T.GArr 13 14) (Just 10) T.Flexible),
           (13,node T.GBot (Just 10) T.Flexible), (14,node T.GBot (Just 10) T.Flexible),
           (20,gen 21 (Just 10)), (21,node (T.GArr 13 14) (Just 20) T.Flexible)]])
          IntMap.empty (at 22)
        ancestorBound = Graph.setNode (at 6) (node (T.GCon "Int" []) (Just 3) T.Rigid) scopedArrow
    forM_ [(True, scopedArrow), (False, ancestorBound)] $ \(tree,initialArrow) -> do
      arrowSolver <- right "prepare scoped arrow" (Solver.prepare initialArrow)
      (copy,_,outside,expandedArrow) <- right "expand closed arrow"
        (Solver.expandedGraphPrepared source (at 12) arrowSolver)
      component <- case Solver.closedArrowComponent expandedArrow (at 22) (at 10) copy (at 12) of
        T.Just nodes -> pure nodes
        T.Nothing -> fail "closed arrow projection rejected an endpoint with external parents"
      let arrowFresh = Solver.allocatedNodes (at 22) (Graph.nextId expandedArrow) (Graph.nodes expandedArrow)
      rawArrow <- right "raw closed-arrow unification" (Graph.unify (outside ++ [(copy,at 12)]) expandedArrow)
      case Solver.graftClosedArrowTree arrowSolver expandedArrow arrowFresh (at 10) copy (at 12) component of
        T.Nothing -> check "direct graft requires immediate binders" False tree
        T.Just grafted -> do
          check "direct graft requires immediate binders" True tree
          checked <- right "finish direct closed-arrow graft" (Solver.finish grafted)
          check "direct graft preserves the complete raw graph" True (same rawArrow checked)
      (_,cache) <- right "solve closed-arrow unification"
        (Solver.instantiateExpandedWith Solver.emptyUnificationCache source (at 12) arrowSolver)
      (cached,_) <- right "repeat closed-arrow unification" (Solver.instantiateExpandedWith cache source (at 12) arrowSolver)
      restored <- right "finish closed-arrow unification" (Solver.finish cached)
      check "closed-arrow unification preserves external parents and hidden scope roots" True
        (same rawArrow restored)
    forM_ [(side,tag,flag) | side <- [False,True], tag <- [T.GBot,T.GBotK T.Star],
            flag <- [T.Flexible,T.Rigid]] $ \(swap,tag,flag) -> do
      let shape = if swap then T.GArr 5 4 else T.GArr 4 5
          arrow = Graph.setNode (at 3) (node shape (Just 2) T.Flexible)
            (Graph.setNode (at 4) (node tag (Just 3) flag) scopedArrow)
          target = at 12
          endpoint = if swap then at 14 else at 13
      initial <- right "prepare arrow with a direct bottom" (Solver.prepare arrow)
      (copy,_,frontier,expanded) <- right "expand direct bottom" (Solver.expandedGraphPrepared source target initial)
      expected <- right "unify direct bottom" (Graph.unify (frontier ++ [(copy,target)]) expanded)
      solved <- right "solve generated arrow with a direct bottom"
        (Solver.solveGenerated arrow [] [T.Instantiate (T.Edge source target)])
      actual <- right "validate the direct bottom quotient" (Solver.finish solved)
      let retained = Graph.nodeAt actual endpoint
      check "direct bottom keeps the older GBot tag and merged flag" True
        (Graph.equalTag T.GBot (Graph.tag retained) && Graph.equalFlag flag (Graph.flag retained))
      check "direct bottom preserves the complete reference quotient" True (same expected actual)
  forM_ [0,-55] $ \base -> do
    let root = base + 82
        entries = [(base, T.Node (T.GGen root) T.Nothing T.Flexible),
                   (base+1, T.Node (T.GCon "Wide" [base+2..base+81]) (T.Just base) T.Flexible)] ++
          [(n,T.Node T.GBot (T.Just base) T.Flexible) | n <- [base+2..root]]
        initialGraph = Graph.mkGraph (IntMap.fromList entries)
          (IntMap.fromList [(base+90,base+2)]) (base+91)
        equations = [(base+90,base+81),(base+79,base+3)]
    initial <- right "prepare dense component" (Solver.prepare initialGraph)
    raw <- right "raw dense-component unification" (Graph.unify equations initialGraph)
    solved <- right "solve dense component with a hidden scope root" (Solver.unify equations initial)
    restored <- right "finish dense component" (Solver.finish solved)
    check "the dense projection preserves signed identities and an outside scope root" True
      (same raw restored)

integerReductionChecks :: IO ()
integerReductionChecks = do
  let base = T.XName 1 "base"
      callback = T.XName 2 "callback"
      worker = T.XName 3 "worker"
      supplied = T.XName 4 "supplied"
      lam n = IR.mkLam [(n, IR.RepPtr)]
      app = IR.mkErasedApp
      add a b = app (app (IR.CPrim T.PAddInt) a) b
      leaf i n = let arg = T.XName i "arg" in
        IR.CLet arg IR.RepPtr (add (IR.CVar base) (IR.CInt n)) (app (IR.CVar callback) (IR.CVar arg))
      term values = IR.CLet worker IR.RepPtr (lam base (lam callback (foldr1 add (zipWith leaf [10..] values))))
        (lam supplied (app (app (IR.CVar worker) (IR.CInt 91)) (IR.CVar supplied)))
  forM_ [(True,[8,6..(-6)]), (False,[0..6]), (False,[0,1,2,3,4,5,6,9]),
         (False,[4611686018427387897..4611686018427387904])] $ \(loop,values) ->
    case Codegen.generate M.empty (term values) of
      T.Left why -> fail (H.unpack why)
      T.Right (_,chunks) -> do
        let ir = unlines (map H.unpack chunks)
        check "integer reductions require alpha-equivalent leaves and a compact progression" loop
          ("br label %sum.loop." `isInfixOf` ir)
        check "immediately entered application cells call the runtime force routine" True
          ("call ptr @mlf_force(ptr %" `isInfixOf` ir)
  let boxedLeaf i (tag,n) =
        let field = T.XName i "field"
        in IR.CCase (IR.CVar base) T.Nothing IR.RepPtr [IR.CoreAlt (T.XConstructorPattern tag [T.Just field])
             (app (IR.CVar callback) (add (IR.CVar field) (IR.CInt n)))]
      boxedTerm tags = IR.CLet worker IR.RepPtr
        (lam base (lam callback (foldr1 add (zipWith boxedLeaf [10..] (zip tags [0..])))))
        (lam supplied (app
          (app (IR.CVar worker) (app (IR.CCon "Box") (IR.CInt 91)))
          (IR.CVar supplied)))
      constructors = M.fromList H.v_compareString [("Box",(0,1)),("Other",(1,1))]
  forM_ [(True,replicate 8 "Box"),(False,"Other":replicate 7 "Box")] $ \(loop,tags) ->
    case Codegen.generate constructors (boxedTerm tags) of
      T.Left why -> fail (H.unpack why)
      T.Right (_,chunks) ->
        check "integer reductions share cases only when their patterns agree" loop
          ("br label %sum.loop." `isInfixOf` unlines (map H.unpack chunks))

rebindingAncestors = do
  let bot parent = T.Node T.GBot parent T.Flexible
      sameGraph a b = Graph.nextId a == Graph.nextId b &&
        IntMap.eqIntMap Graph.equalNode (Graph.nodes a) (Graph.nodes b) &&
        IntMap.eqIntMap (==) (Graph.links a) (Graph.links b)
      cases = [(0,8,Just 0),(15,0,Just 0),(9,17,Just 5),(14,12,Just 12),
               (17,17,Just 17),(19,26,Just 19),(0,19,Nothing),(2,26,Nothing)]
  forM_ [(37,1),(-103,1),(2^60,701)] $ \(offset,stride) -> do
    let at i = offset + i*stride
        parent i | i == 0 || i == 19 = T.Nothing
                 | i == 10 = T.Just (at 5)
                 | otherwise = T.Just (at (i-1))
        -- Two chains fork at 5; a separate chain starts at 19. The final
        -- two nodes merge, requiring the LCA of their original binders.
        forest = [(at i,bot (parent i)) | i <- [0..26]]
        fresh = at 29
        source a b = Graph.mkGraph (IntMap.fromList
          (forest ++ [(at 27,bot (T.Just (at a))), (at 28,bot (T.Just (at b)))]))
          IntMap.empty fresh
        merged p = Graph.mkGraph (IntMap.fromList (forest ++ [(at 27,bot (T.Just (at p)))]))
          (IntMap.fromList [(at 28,at 27)]) fresh
    forM_ cases $ \(a,b,expected) -> do
      let label = "rebind ancestors " ++ show (offset,stride,a,b)
      case (expected, Graph.rebind (source a b) (merged a)) of
        (Just p,T.Right graph) -> check label True (sameGraph (merged p) graph)
        (Nothing,T.Left why) -> check label "binders have no common ancestor" (H.unpack why)
        (_,T.Left why) -> fail (label ++ ": " ++ H.unpack why)
        (Nothing,T.Right _) -> fail (label ++ ": merged disconnected binders")

wantedBindingRoots = do
  ds <- case Data.validateDeclarations [T.DataDecl "Dict" ["a"] [T.ConstructorDecl "DictValue" [T.Parameter "a"]]] of
    T.Right ok -> pure ok
    T.Left why -> fail (H.unpack why)
  let hole = T.CWantedRefs "Dict" []
      nested = T.CLet "value" hole (T.CLam "local" (T.CApp hole hole))
  forM_ [37,901] $ \root -> do
    let parent = root + 5
        next = parent + 2
        gen i b = (i,T.Node (T.GGen (i+1)) b T.Flexible)
        body i = (i+1,T.Node T.GBot (T.Just i) T.Flexible)
        graph = Graph.mkGraph (IntMap.fromList [gen root T.Nothing,body root,gen parent (T.Just root),body parent])
          IntMap.empty next
        state = C.Generation graph [] []
        action = C.build ds M.empty (T.Just parent) M.empty nested
    case C.runGenerate action state of
      T.Left why -> fail (H.unpack why)
      T.Right (_,C.Generation result _ _) -> do
        let allocated = [(i,b) | (i,T.Node T.GBot (T.Just b) T.Flexible) <- IntMap.toList (Graph.nodes result), i>=next]
        check "each nested dictionary parameter belongs to the input graph's outer binding root"
          3 (length [i | (i,b)<-allocated,b==root])

-- Generate against the same two module environments at many independent
-- holes. A declaration shadow changes their graph bindings, a lexical lambda
-- only changes the explicitly marked given frame.
candidateSkeletonChecks = do
  env <- case Data.validateDeclarations [T.DataDecl "Dict" [] [T.ConstructorDecl "DictValue" []]] of
    T.Right ok -> pure ok
    T.Left why -> fail (H.unpack why)
  let slot n = V.fromInt n
      global i = (T.InstanceEvidence,T.DeclRef (slot i) "candidate")
      base owner is = T.CandidateEnvironment (T.ModuleScope (V.fromInt owner)) (map global is)
      hole owner is = T.CWantedScope "Dict" (base owner is)
      request = hole 0 [0]
      start = C.BindingEnv M.empty (M.fromList C.compareRefSlot
        [(slot i,T.Poly (T.XName (1000+i) "import") i) | i <- [0,1]])
      run memo term = case C.runGeneration memo (C.buildIn env M.empty T.Nothing start term)
                             (C.Generation Graph.emptyGraph [] []) of
        T.Right (typed,_) -> pure typed
        T.Left why -> fail (H.unpack why)
      bindingName (T.EvidenceBinding _ (T.XName i _) _ _) = i
      bindingName (T.DeclaredEvidenceBinding _ (T.XName i _) _) = i
      wanted active (T.Typed _ form) = walk active form
      walk active form = case form of
        T.FWithGivens bindings body -> walk (map bindingName bindings) body
        T.FScopedEvidence (T.ResolvedCandidateEnvironment token rows) -> [(token,map bindingName rows,active)]
        T.FBinding _ a b _ -> wanted active a ++ wanted active b
        T.FLambda _ _ b _ -> wanted active b
        T.FApply a b _ _ -> wanted active a ++ wanted active b
        T.FApplyPrimitive _ _ arguments -> concatMap (\operand -> case operand of
          T.PrimitiveUse argument _ -> wanted active argument
          T.ClosedPrimitiveForm nested -> walk active nested) arguments
        T.FPrimitiveStringConversion _ _ _ argument _ _ -> wanted active argument
        T.FApplySpine _ arguments -> concatMap (wanted active . fst) arguments
        _ -> []
      file = C.SharedEnvironments T.emptyScopeOwnerTable
      rep = replicate 64 request
      local = T.CLam "d" (T.CGivenScope ["d"] (T.CApp request (T.CGivenScope [] request)))
      shadow = T.CDeclScope [slot 0] (T.CLet "candidate" (T.CInt 8) request)
      spans = foldr1 T.CApp (rep ++ [local,shadow,request,hole 1 [1,0]])
  rows <- wanted [] <$> run file spans
  let tokens = [token | (token,_,_) <- rows]
      ids = [names | (_,names,_) <- rows]
      givens = [active | (_,_,active) <- rows]
      outer = head tokens
  check "one resolved module environment across lexical scopes" (replicate 66 outer) (take 66 tokens)
  check "rebound declaration receives separate graph identity" True (tokens !! 66 /= outer)
  check "leaving declaration restores outer environment" outer (tokens !! 67)
  check "distinct defining module has its own inventory" [1001,1000] (last ids)
  check "shadowed binding cannot reuse outer rows" True (ids !! 66 /= [1000])
  check "eligible given enters and resets lexically" (1,[]) (length (givens !! 64),givens !! 65)
  -- Generic callers may compose input from two independently numbered snapshots.
  let owned kind is = T.CWantedScope "Dict" (T.CandidateEnvironment kind (map global is))
      domainCheck = foldr1 T.CApp [owned (T.ModuleScope (slot 0)) [0],
        owned (T.InstanceScope (slot 0)) [1],owned T.GlobalScope [1,0],owned (T.ModuleScope (slot 0)) [0]]
  distinct <- wanted [] <$> run file domainCheck
  check "module zero, positional instance zero and the global scope resolve independent candidate lists"
    [[1000],[1001],[1001,1000],[1000]] [names | (_,names,_) <- distinct]
  manual <- wanted [] <$> run C.SeparateEnvironments (T.CApp request (hole 0 [1]))
  check "manual source never conflates equal snapshot-local ordinals"
    [[1000],[1001]] [names | (_,names,_) <- manual]

packageChecks = do
  let leaf = package "leaf" [] [modl "leaf" "Leaf" []]
      left = package "left" ["leaf"] [modl "left" "Left" ["Leaf","Leaf"]]
      right = package "right" ["leaf"] [modl "right" "Right" ["Leaf"]]
      root = package "root" ["right","left"]
               [modl "root" "A" ["B","Right"], modl "root" "B" ["A","Left"]]
      pkgs = [leaf,left,right,root]
      mods = concatMap P.packageModules pkgs
      graph = P.buildPackageGraph "root" pkgs mods
      names = map (H.unpack . P.packageName)
  check "namespace cycle, diamond, repeated import" ["Leaf","Left","B","Right","A"]
    (map (H.unpack . P.moduleName) (P.modules graph))
  check "transitive scheduler closure" ["leaf","left","right","root"]
    (names (Jobs.neededPackages graph ["root","left","root"]))
  check "target subset" ["right"] (names (P.targetDependencies graph root (J.Object [("dependencies",J.stringArray ["right"])])))
  let jobs = Jobs.libraryJobs graph root J.empty
  check "stable scheduler job IDs" ["library-prelude-leaf","library-prelude-left","library-prelude-right","library-prelude-root"]
    (map (H.unpack . Jobs.jobId) jobs)
  check "scheduler dependency direction/order" [[],["library-prelude-leaf"],["library-prelude-leaf"],
    ["library-prelude-left","library-prelude-right"]] (map (map H.unpack . J.getStrings "dependencies") jobs)
  let encoded = Jobs.graphJson graph
  check "worker graph roundtrip" (H.unpack (J.render encoded)) (H.unpack (J.render (Jobs.graphJson (Jobs.graphFrom encoded))))
  let user = Modules.Entity "Zed" "value" Modules.Value
      extra = Modules.Entity "Prelude" "freezeSTArray" (Modules.Primitive T.PFreezeSTArray)
      nameOf entities = case Modules.resolvedName (Modules.freshNames [] (S.fromList Modules.compareEntity entities)) user of
        T.Right name -> H.unpack name
        T.Left err -> error (H.unpack err)
  check "appended primitive preserves existing generated name" (nameOf [user]) (nameOf [extra,user])
  let world = Modules.Entity "Prelude" "IOWorld" Modules.BuiltinType
      bridge = Modules.Entity "Prelude" "stToIO" (Modules.Primitive T.PSTToIO)
  check "IO world entities preserve existing generated name" (nameOf [user]) (nameOf [world,bridge,extra,user])
  let frame fields = concat [show (length value) ++ ":" ++ value | value <- fields]
      branches = [Modules.Entity "M" "葉:🌿" (Modules.Constructor "T"),
                  Modules.Entity "M" "a" Modules.Value, Modules.Entity "M" "a" Modules.Value]
      fields = [frame ["M","葉:🌿","constructor","T"],frame ["M","a","value",""],frame ["M","a","value",""]]
      exportRows = [("界",branches),("A",[]),("界",[])]
      expectedExports = frame [frame ["A",""],frame ["界",frame (sort fields)],frame ["界",""]]
  check "canonical export rows preserve scalar framing, duplicate entities and same-owner order"
    expectedExports (H.unpack (Artifact.encodeExports exportRows))
  let suffixes = [(s, i) | s <- ["", "_z9", "\0a\DEL", "葉:🌿", "á"], i <- [0..length s+1]]
      scalarSuffix s i = concatMap (\c -> show (fromEnum c) ++ "_") (drop i s)
  check "legacy identifier suffixes encode Unicode scalar offsets"
    [scalarSuffix s i | (s,i) <- suffixes]
    [H.unpack (Separate.encodedFrom (H.literal s) (fromIntegral i)) | (s,i) <- suffixes]
  let builtin ident modules = Artifact.CrateInterface ident [] modules [] [] [] [] [] [] [] "" "" [] Modules.emptyFrontendMetadata
      identityCheck iface = case Artifact.validateBuiltinOwnership iface of
        T.Left message -> Left (H.unpack message)
        T.Right _ -> Right ()
  check "current builtin identity admitted" (Right ())
    (identityCheck (builtin "mlf:builtin-shared-haskell-v1:16" ["MLF.Primitive"]))
  check "preceding builtin identity rejected" (Left "stale or forged builtin crate identity")
    (identityCheck (builtin "mlf:builtin-shared-haskell-v1:15" ["MLF.Primitive","Prelude"]))
  let bogus = builtin "wrong" ["MLF.Primitive"]
      source = T.SourceModule "Shared.hs" (T.Just "Shared") T.Nothing [] [] [] [] [] T.Nothing T.SharedHaskellV1 T.emptySourceFrontendDecls
      noLoad _ = error "invalid dependency reached the loader or installer"
      spec = Crate.CrateSpec "example" "" T.NoImplicitPrelude [] [] "cache" "prelude"
  existing <- Crate.withPreludeLoading noLoad noLoad spec [source] [("bogus.mlfci",bogus)]
  case (Artifact.validateInterface bogus,existing) of
    (T.Left expected,T.Left actual) -> check "caller supplied Prelude metadata receives full validation"
      (H.unpack expected) (H.unpack actual)
    _ -> fail "invalid caller supplied Prelude metadata was accepted"
  check "retired Prelude ownership rejected" (Left "builtin crate must own exactly MLF.Primitive")
    (identityCheck (builtin "mlf:builtin-shared-haskell-v1:16" ["Prelude"]))
  check "extra Prelude ownership rejected" (Left "builtin crate must own exactly MLF.Primitive")
    (identityCheck (builtin "mlf:builtin-shared-haskell-v1:16" ["MLF.Primitive","Prelude"]))
  let direct = M.fromList H.v_compareString
                 [(H.literal k,S.fromList H.v_compareString (map H.literal ns))
                  | (k,ns) <- [("A",["B","External"]),("B",["A"]),("Alone",[])]]
  check "instance reach including external leaf"
    [("A",["A","B","External"]),("Alone",["Alone"]),("B",["A","B","External"])]
    [(H.unpack k, map H.unpack (S.toList ns)) | (k,ns) <- M.toList (Modules.moduleReach direct)]

methodOwnerChecks = do
  let primitive = T.SourceModule "<MLF.Primitive>" (T.Just "MLF.Primitive") T.Nothing [] [] [] [] [] T.Nothing T.MlfHaskellV1 T.emptySourceFrontendDecls
      right (T.Right value) = pure value
      right (T.Left message) = fail (H.unpack message)
  source <- right (Parser.parseModule "Owner.emlf" (H.literal (unlines ["module Owner where","import MLF.Primitive","class Inspect a where { inspect :: a -> Bool }",
    "class Mark a where { mark :: a -> Bool }","instance Inspect Bool where { inspect x = x }",
    "instance Mark Bool where { mark x = inspect x }","use :: Bool -> Bool","use x = inspect x"])))
  plan <- right (Crate.prepareFileCrate (\_ _ _ _ plan _ _ -> plan)
    (Crate.CrateSpec "owner" "" T.NoImplicitPrelude [] [] "" "") [] [primitive,source])
  protectedPlan <- right (Source.initializeProtection plan M.empty)
  groups <- mapM (right . Source.prepareGroup protectedPlan M.empty) (Source.planGroups protectedPlan)
  let scopes (T.SWantedScope _ (T.CandidateEnvironment owner _)) = [T.scopeOwnerKey owner]
      scopes (T.SGivenScope _ b) = scopes b
      scopes (T.SDeclScope _ b) = scopes b
      scopes (T.SLam _ _ b) = scopes b
      scopes (T.SLocalLambda _ _ b) = scopes b
      scopes (T.SApp a b) = scopes a ++ scopes b
      scopes (T.SChecked _ b) = scopes b
      scopes (T.SCallSite _ _ b) = scopes b
      scopes _ = []
      uses = [(H.unpack name,i) | (name,_,rhs) <- concatMap Source.groupMembers groups, i <- scopes rhs]
  case ([i | (name,i) <- uses,"instance_" `isInfixOf` name],[i | (name,i) <- uses,"use" `isInfixOf` name]) of
    ([method],[value]) -> check "lowered instance method and value carry the same module environment" value method
    _ -> error ("missing dictionary requests in lowered module: " ++ show uses)

-- Construct the typed input independently of the writer, including the
-- noncanonical row order that an older reader accepts and must republish.
sharedWantedProjectionChecks = do
  let ref i = T.DeclRef (V.fromInt i) (H.literal ("hint:" ++ show i))
      entries = [(T.InstanceEvidence,ref 2),(T.SuperclassEvidence,ref 0),(T.InstanceEvidence,ref 2)]
      base owner rows = T.CandidateEnvironment (T.ModuleScope (V.fromInt owner)) rows
      hole owner rows = T.SWantedScope "D" (base owner rows)
      want names rows = T.SWantedRefs "D" ([(T.GivenEvidence,T.LexicalRef n) | n <- names] ++ rows)
      terms a b c = T.SLam "g" T.Nothing (T.SApp a (T.SLam "h" T.Nothing (T.SApp b c)))
      source = terms (T.SGivenScope ["g"] (hole 7 entries))
        (T.SGivenScope ["h","g"] (T.SApp (hole 7 entries) (T.SGivenScope [] (hole 7 entries))))
        (T.SGivenScope ["g"] (hole 13 entries))
      legacy = terms (want ["g"] entries)
        (T.SApp (want ["h","g"] entries) (want [] entries)) (want ["g"] entries)
      ranks = M.fromList Source.compareDecl [(V.fromInt i, V.fromInt j) | (i,j) <- [(0,1),(1,2),(2,0)]]
      table = CQ.ReferenceTable [] M.empty ranks
      member e = ("entry",T.Nothing,e)
      canonical = CQ.encodeMember . CQ.referenceMember table . member
      field limit fast e = CQ.preparedKeyField limit (CQ.keyList (CQ.memberKeyWith fast CQ.KeyScope)
        [CQ.referenceMemberReading fast table (member e)])
  check "scoped wanteds preserve exact declaration ranks, lexical givens and resets"
    (H.unpack (canonical legacy)) (H.unpack (canonical source))
  forM_ [0,16777216] $ \limit -> do
    check "prepared source uses the same first-use pool and admitted inline bytes"
      (H.unpack (field limit False legacy)) (H.unpack (field limit True source))
    let other = drop 1 entries
    check "generic projections resolve mixed snapshots by actual contents"
      (H.unpack (field limit False (T.SApp (want [] entries) (want [] other))))
      (H.unpack (field limit False (T.SApp (hole 7 entries) (hole 7 other))))
    let different = terms (T.SGivenScope ["g"] (hole 7 (reverse other)))
          (T.SGivenScope [] (hole 13 entries)) (hole 7 (reverse other))
    unless (H.unpack (field limit True different) /= H.unpack (field limit True source))
      (fail "projected wanted lost allocation-independent content")
  let outer = Classes.SharedEvidence ["g"] (base 7 entries)
      inner = T.SGivenScope [] (T.SApp (hole 7 entries) (T.SVar "outerWanted"))
      closed = Classes.closeWantedIn (M.singleton "outerWanted" "D") outer inner
      actual = Classes.withGivenScope outer closed
      expectedClosed = T.SApp (want [] entries) (want ["g"] entries)
      expected = T.SGivenScope ["g"] expectedClosed
  check "substitution under a closed inner region restores the outer wanted's eligibility"
    (H.unpack (canonical expectedClosed)) (H.unpack (canonical closed))
  check "outer given scope around a closed inner region preserves entry validation"
    (H.unpack (canonical expected)) (H.unpack (canonical actual))

preparedScopeFingerprintChecks = do
  let candidates = [(T.InstanceEvidence,H.literal ("ref:" ++ show i)) | i <- [1..1024::Int]]
      terms 1 hole = hole
      terms n hole = let child = terms (n `div` 2) hole in T.SApp child child
      member xs = [("entry",T.Nothing,terms (1024::Int) (T.SWanted "Score" xs))]
      lowered xs = let (_,field,_) = CrateGraph.preparedSyntax T.Nothing [] (member xs) in field
      digest xs = do
        result <- CrateGraph.hashPrepared ["entry"] "" (lowered xs) []
        case result of { T.Right value -> pure value; T.Left message -> fail (H.unpack message) }
  first <- digest candidates
  let swaps = [(T.InstanceEvidence,"ref:2"),(T.InstanceEvidence,"ref:1")] ++ drop 2 candidates
  reordered <- digest swaps
  unless (H.unpack first /= H.unpack reordered) (fail "Prepared fingerprint lost ordered evidence candidates")
  unless (H.v_stringLength (lowered candidates) < 65536) (fail "Prepared fingerprint expanded the repeated candidate scopes")
  let unicode = [(T.GivenEvidence,"界"),(T.InstanceEvidence,"λ"),(T.InstanceEvidence,"λ")]
      scoped xs = CQ.KeyFields [CQ.KeyText "e:0", CQ.KeyScope xs]
      inline = CQ.renderKey M.empty (CQ.KeyFields [CQ.KeyText "e:0", CQ.inlineScopeKey unicode])
      bytes = H.v_stringUtf8Length inline
  check "admitted UTF-8 field keeps exact prior scalar framing" (H.unpack inline)
    (H.unpack (CQ.preparedKeyField bytes (scoped unicode)))
  let spill xs = H.unpack (CQ.preparedKeyField (bytes-1) (scoped xs))
  check "overflow uses distinct typed encoding" "F6" (take 2 (spill unicode))
  forM_ [reverse unicode, drop 1 unicode, init unicode,
         [(T.InstanceEvidence,"界"),(T.InstanceEvidence,"λ"),(T.InstanceEvidence,"λ")]] $ \xs ->
    unless (spill unicode /= spill xs) (fail "spilled Prepared scope lost role, order, name or multiplicity")
  let block = H.literal (replicate 4096 'x')
      large = H.v_concatStringList (replicate 4096 block)
      chunked suffix = CrateGraph.hashPrepared ["entry"] "" (H.v_concatString large suffix) [] >>= \result ->
        case result of { T.Right value -> pure value; T.Left message -> fail (H.unpack message) }
  a <- chunked "a"
  b <- chunked "b"
  unless (a /= b) (fail "chunked Prepared field lost its final scalar")
  -- PR-TC-B2c stack-safety & repeated-scope anti-quadratic controls:
  -- deep left spine, deep right spine, wide list, repeated large KeyScope, and forced F6 spill.
  let buildLeft 0 acc = acc
      buildLeft n acc = let next = CQ.KeyFields [CQ.KeyText "apply", acc, CQ.KeyText "x"] in next `seq` buildLeft (n - 1) next
      buildRight 0 acc = acc
      buildRight n acc = let next = CQ.KeyFields [CQ.KeyText "apply", CQ.KeyText "x", acc] in next `seq` buildRight (n - 1) next
      deepLeft = buildLeft (5000 :: Int) (CQ.KeyText "0")
      deepRight = buildRight (5000 :: Int) (CQ.KeyText "0")
      wideList = CQ.KeyFields [CQ.KeyText (H.literal (show i)) | i <- [1 .. 5000 :: Int]]
      bigCand = [(T.InstanceEvidence, H.literal ("cand:" ++ show i)) | i <- [1 .. 64 :: Int]]
      repScope = CQ.KeyFields (replicate 200 (CQ.KeyScope bigCand))
  forM_ [("deepLeft", deepLeft), ("deepRight", deepRight), ("wideList", wideList)] $ \(lbl, k) -> do
    let r = CQ.renderKey M.empty k
        bLen = H.v_stringUtf8Length r
        expectedF6 = H.v_concatString "F6" (Separate.pack [r, ""])
    check ("B2c stack-safe admitted " ++ lbl) (H.unpack r) (H.unpack (CQ.preparedKeyField bLen k))
    check ("B2c stack-safe spilled F6 exact " ++ lbl) (H.unpack expectedF6) (H.unpack (CQ.preparedKeyField (bLen - 1) k))
  let repRow = Separate.pack (map CQ.encodeCandidate bigCand)
      repInline = Separate.pack (replicate 200 repRow)
      repBytes = H.v_stringUtf8Length repInline
      repExpectedF6 = H.v_concatString "F6" (Separate.pack [Separate.pack (replicate 200 "0"), Separate.pack [repRow]])
  check "B2c repeated large KeyScope admitted exact" (H.unpack repInline) (H.unpack (CQ.preparedKeyField repBytes repScope))
  check "B2c repeated large KeyScope spilled F6 exact" (H.unpack repExpectedF6) (H.unpack (CQ.preparedKeyField (repBytes - 1) repScope))
  check "B2c pooledSourceKey on deep left spine" True (H.v_stringLength (CQ.pooledSourceKey [deepLeft, repScope]) > 0)


queryChecks = do
  let origin = T.SourceSpan "pkg" "Mod" "file" 1 1 1 1
      prepared scope budget expression = case CrateGraph.packedOriginIn scope origin 0 budget expression "header" of
        T.Nothing -> Nothing
        T.Just value -> Just (H.unpack value)
      source = CrateGraph.SourceOrigin id (M.singleton "ctor" "local:0") 0 M.empty 0
      names = map H.literal (["","ctor","葉:λ","a\0"] ++ map show [1..40 :: Int])
      uses = take 150 (cycle names)
      expr = foldr (T.SApp . T.SConstructor) (T.SConstructor "end") uses
      literal name = CQ.encodeExpression (T.SConstructor name)
      field name = "x" ++ H.unpack (Separate.pack [literal name])
      charge name = H.v_stringUtf8Length (literal name)
      budget = charge "end" + sum [25 + charge name | name <- uses]
      framed name = let value = H.unpack name in show (length value) ++ ":" ++ value
      symbol seen name = case lookup name (zip seen [0..]) of
        Just slot -> ('c' : [toEnum slot],seen)
        Nothing | length seen < 32 -> ('C' : framed name,seen ++ [name])
                | otherwise -> (field name,seen)
      encode seen [] = fst (symbol seen "end")
      encode seen (name:rest) = let (encoded,next) = symbol seen name
                                in 'a' : encoded ++ encode next rest
      bytes = "P4header" ++ encode [] uses
  forM_ [CrateGraph.WrittenOrigin,source] $ \scope -> do
    check "prepared constructors retain definitions and references across pages" (Just bytes) (prepared scope budget expr)
    check "prepared constructors charge each occurrence" Nothing (prepared scope (budget-1) expr)
    check "a prepared tree without pooled constructors or literals keeps its P3 key"
      (Just "P3headerv") (fmap (take 9) (prepared scope 10000 (T.SVar "x")))
    let ctor = T.SConstructor "C"
        unary = T.SApp ctor ctor
        binary = T.SApp (T.SApp ctor unary) ctor
        cost = 3*25 + 4*charge "C"
        ref = "c" ++ [toEnum 0]
    check "unary and binary constructor fields retain preorder and dictionary slots"
      (Just ("P4header" ++ "aaC1:C" ++ "a" ++ ref ++ ref ++ ref)) (prepared scope cost binary)
    check "grouped constructor fields charge every application and every occurrence"
      Nothing (prepared scope (cost-1) binary)
    let literal n = T.SIntLit n
        packed ns = prepared scope 10000 (foldr1 T.SApp (map literal ns))
    check "prepared literals carry preorder deltas across applications"
      (Just ("P5header" ++ "a=a+a-I" ++ [toEnum 64,toEnum 1]))
      (packed [0,1,0,32])
    check "the successor of the maximum signed integer wraps to the minimum"
      (Just '+') (fmap last (packed [maxBound,minBound]))
    check "an isolated integer still charges its signed decimal payload"
      Nothing (prepared scope 31 (literal minBound))
    check "a minimum signed literal fits at its exact ordinary budget"
      True (case prepared scope 32 (literal minBound) of { Just _ -> True; Nothing -> False })
    let large = H.literal (replicate 4097 '葉')
    check "a constructor above the dictionary limit keeps its ordinary framing"
      (Just ("P3header" ++ field large)) (prepared scope (charge large) (T.SConstructor large))
  do
    let repeatedSite = T.SCallSite "s" (T.SourceSpan "pkg" "Mod" "file" 0 0 0 0) (T.SVar "s")
        appliedSites n = foldr (\_ rest -> T.SApp (T.SApp repeatedSite repeatedSite) rest) (T.SIntLit 0) [1..n]
        firstField = "d" ++ [toEnum 127] ++ "1:s" ++ "\0\0v\0"
        nextField = "d\0\0\0v\0"
    forM_ [1,3,22,43,129 :: Int] $ \n -> do
      let tree = appliedSites n
          bytes = "P5headeraa" ++ firstField ++ nextField ++
            concat (replicate (n-1) ("aa" ++ nextField ++ nextField)) ++ "="
          ordinaryCost = fromIntegral (164*n+12)
      check "cached source leaves followed by two applications keep exact preorder bytes across pages"
        (Just bytes) (prepared CrateGraph.WrittenOrigin ordinaryCost tree)
      check "the following application nodes retain their ordinary admission costs"
        Nothing (prepared CrateGraph.WrittenOrigin (ordinaryCost-1) tree)
  let spine depth = foldr (T.SApp . T.SConstructor) (T.SStringLit "尾:😀")
          (take depth (cycle ["節", "λ:𐐀"]))
      members body = [("表:λ", T.Nothing, body)]
  forM_ [63, 256, 513] $ \depth -> do
    let raw = members (T.SSourceDefinition (spine depth))
        lowered = members (spine depth)
        (a, b, retained) = CrateGraph.preparedSyntax T.Nothing raw lowered
        expected = map (H.unpack . CQ.list CQ.encodeMember) [raw, lowered]
    check "deep prepared members preserve recursive scalar framing" expected (map H.unpack [a,b])
    check "oversized prepared members stay outside the lowered cache" True
      (case retained of { T.Nothing -> True; T.Just _ -> False })
  let sha = H.literal (replicate 64 '1')
      other = H.literal (replicate 64 '2')
      node k reads = Q.QueryNode k sha reads T.Nothing
      table ns = M.fromList H.v_compareString [(Q.nodeKey n,n) | n <- ns]
      result (T.Left err) = Left (H.unpack err)
      result (T.Right _) = Right ()
      a = node "a" []
      shared = [("a",sha),("a",sha)]
      b = node "b" shared
      c = node "c" shared
  check "read multiplicity" False (Q.sameNode b (node "b" [("a",sha)]))
  check "read order" False (Q.sameNode (node "c" [("a",sha),("b",sha)])
                                       (node "c" [("b",sha),("a",sha)]))
  check "payload location" False (Q.sameNode a (Q.QueryNode "a" sha [] (T.Just sha)))
  let stable (Q.QueryNode k h edges location) = Q.QueryNode (Q.key "Binding" k) h
        [(Q.key "Binding" target, digest) | (target,digest) <- edges] location
      generation previous ns = do
        answer <- Q.publication "cfg" previous (table (map stable [a,b,c])) (table (map stable ns))
        pure $ case answer of
          T.Left err -> Left (H.unpack err)
          T.Right T.Nothing -> Right False
          T.Right (T.Just _) -> Right True
  check "matching admitted generation" (Right False) =<< generation sha [a,b,c]
  check "publish a fresh generation" (Right True) =<< generation "" [a,b,c]
  check "changed reads, same value hash" (Right True) =<< generation sha [a,node "b" [],c]
  check "reject stale reads in edited generation" (Left "query publication has stale dependency version")
    =<< generation sha [a,node "b" [("a",other)],c]
  -- Both generations describe A.f, although its declaration slot changes
  -- when A.a is added. Edges refer to the producer generation's digest.
  let l = W.VNode 1
      row desc h reads = (desc,W.VText h,reads)
      binding = W.VInt
      query tag i = W.VNode tag [W.VInt i]
      group = l . map binding
      snapshot names groups requests types rows = W.VNode 412
        [W.VText "MLF-CRATE-QUERY-GRAPH-3",W.VText "cfg",l (map W.VText names),l groups,
         l requests,l (map W.VText types),l [k | (k,_,_) <- rows],l [h | (_,h,_) <- rows],
         l [W.VInt (fromIntegral (length edges)) | (_,_,edges) <- rows],
         l (concat [edges | (_,_,edges) <- rows]),l []]
      admit value = case W.planGraph W.defaultLimits [value] of
        T.Left err -> error (H.unpack err)
        T.Right graph -> Q.admitIndex "cfg" graph
      logical value k = case admit value of
        T.Right (m,_) -> case M.lookup H.v_compareString k m of
          T.Just n -> [(H.unpack target,H.unpack h) | (target,h) <- Q.nodeReads n]
          T.Nothing -> error "missing restored row"
        T.Left err -> error (H.unpack err)
      generationAt names g i h = snapshot names [group [i]] [] []
        [row (binding i) h [],row (query 419 g) sha [binding i,binding i]]
      target = Q.key "Binding" "A.f"
      groupKey = Q.key "InferScc" "3:A.f"
      reads h = replicate 2 (H.unpack target,H.unpack h)
  check "old generation resolves slot zero twice with its old version" (reads sha)
    (logical (generationAt ["A.f"] 0 0 sha) groupKey)
  check "new generation resolves slot one twice with its new version" (reads other)
    (logical (generationAt ["A.a","A.f"] 0 1 other) groupKey)
  let invalid label value = case result (admit value) of
        Left _ -> pure ()
        Right () -> error ("accepted " ++ label)
      f = row (binding 0) sha []
      fx = ["A.f","A.x"]
      two = [group [0,1]]
      e = W.VNode 414 [W.VInt 0,W.VInt 7,W.VText "Goal"]
      scoped = snapshot fx two [e] ["A.f"]
        [f,row (query 415 0) sha [],row (query 416 0) sha [],row (query 417 0) sha [],
         row (query 418 0) sha [],row (query 419 0) sha [],row (query 431 0) sha [],
         row (query 432 0) sha [binding 0,query 419 0,query 433 0],row (query 433 0) sha [],
         row (query 434 0) sha []]
      evKey = Q.key "Evidence" "10:3:A.f3:A.x1:74:Goal"
  check "typed group, binding, evidence and datatype targets preserve order"
    [(H.unpack k,H.unpack sha) | k <- [target,Q.key "InferScc" "3:A.f3:A.x",Q.key "Datatype" "A.f"]]
    (logical scoped evKey)
  let bindingF = Q.key "Binding" "A.f"
      groupId = "3:A.f3:A.x"
      infer = Q.key "InferScc" groupId
      input k name = Q.inputKey (Q.key k name)
      tags =
        [(bindingF,binding 0,[]),
         (Q.key "Binding" "表:λ",binding 2,[]),
         (input "Binding" "A.f",query 415 0,[]),
         (input "Prepared" groupId,query 416 0,[]),
         (input "ScopeInventory" groupId,query 417 0,[]),
         (Q.key "Scope" groupId,query 418 0,[]),
         (infer,query 419 0,[]),
         (Q.key "FinishScc" groupId,query 431 0,[]),
         (evKey,query 432 0,[(infer,query 419 0),(bindingF,binding 0),(infer,query 419 0)]),
         (Q.key "Datatype" "A.f",query 433 0,[]),
         (input "Datatype" "表:λ",query 434 1,[]),
         (input "EmptyScopeInventory" "",W.VNode 435 [],[]),
         (Q.key "EmptyScope" "",W.VNode 436 [],[])]
      ordered = Map.elems (Map.fromList
        [(H.unpack k,row descriptor sha (map snd edges)) | (k,descriptor,edges) <- tags])
      ordinary (k,_,edges) = node k [(targetKey,sha) | (targetKey,_) <- edges]
      digest value = Q.hashValue value >>= \answer -> case answer of
        T.Left err -> fail (H.unpack err)
        T.Right h -> pure (H.unpack h)
  expected <- digest (snapshot (fx ++ ["表:λ"]) two [e] ["A.f","表:λ"] ordered)
  forM_ [tags,reverse tags] $ \inputRows ->
    case Q.encodeIndex "cfg" (table (map ordinary inputRows)) of
      T.Left err -> fail (H.unpack err)
      T.Right value -> check "canonical ranks across every generation address kind" expected =<< digest value
  mapM_ (uncurry invalid)
    [("negative declaration",snapshot fx [] [] [] [row (binding (-1)) sha []]),
     ("out of range declaration",snapshot fx [] [] [] [row (binding 2) sha []]),
     ("duplicate declaration",snapshot ["A.f","A.f"] [] [] [] [f]),
     ("duplicate group members",snapshot fx [group [1,1]] [] [] []),
     ("empty group",snapshot fx [group []] [] [] []),
     ("duplicate row",snapshot fx [] [] [] [f,f]),
     ("dangling typed read",snapshot fx two [] [] [row (binding 0) sha [query 419 0]]),
     ("cycle",snapshot fx [] [] [] [row (binding 0) sha [binding 0]]),
     ("wrong evidence group",snapshot fx [] [e] [] []),
     ("unknown edge kind",snapshot fx [] [] [] [row (query 410 0) sha []]),
     ("wrong datatype domain",snapshot fx [] [] [] [row (query 433 0) sha []])]
  check "exact logical identity budget" (Right ()) (result (Q.checkIdentityBudget 4 ["a","bcd"]))
  check "reject oversize logical identity population" (Left "query snapshot identity work limit exceeded")
    (result (Q.checkIdentityBudget 3 ["a","bcd"]))
  let chain n = [node (key i) [(key (i+1),sha) | i+1 < n] | i <- [0..n-1]]
      key i = H.literal (show (10000+i :: Int))
  check "unbroken dependency path beyond 4096 nodes" (Right ())
    (result (Q.validateClosure (table (chain 16384))))
  let reverseChain n = [node (key i) [(key (i-1),sha) | i > 0] | i <- [0..n-1]]
  check "already-complete tails remain shareable" (Right ())
    (result (Q.validateClosure (table (reverseChain 16384))))
  let size = 8192
      query i = Q.key "Q" (key i)
      input = Q.inputKey "root"
      links i = if i == size-1 then [(input,sha)] else [(query (i+1),sha), (query (i+1),sha)]
      queries = [node (query i) (links i) | i <- [0..size-1]]
      session old active = Q.Session Q.MemoryStore "" "" (table old) (table active) M.empty
      validate old active = Q.validate (query 0) (session old active)
      reused (answer,stable) = (case answer of { T.Just _ -> True; T.Nothing -> False },
                                M.size (Q.currentNodes stable))
  check "deep shared reads restore every verified row exactly once" (True,fromIntegral size+1)
    (reused (validate queries [node input []]))
  check "a changed input invalidates the entire dependent path" (False,1)
    (reused (validate queries [Q.QueryNode input other [] T.Nothing]))
  let backEdge = node (query (size-1)) [(query 0,sha)]
      cyclic = backEdge : init queries
  check "a deep back edge rejects publication" (Left "cyclic query graph")
    (result (Q.validateClosure (table cyclic)))
  check "a deep back edge rejects cache reuse" (False,0) (reused (validate cyclic []))
  -- Direct-loop parity and 20,000-row index roundtrip controls for QueryGraph.
  check "empty identity budget preserves laziness on budget" (Right ())
    (result (Q.checkIdentityBudget (error "unused budget") []))
  check "empty name rejected by identity budget" (Left "query snapshot identity work limit exceeded")
    (result (Q.checkIdentityBudget 10 [""]))
  check "encodeIndex rejects malformed row digest" (Left "invalid query graph digest")
    (result (Q.encodeIndex "cfg" (table [Q.QueryNode (Q.key "Binding" "A.f") "bad" [] T.Nothing])))
  check "encodeIndex rejects mismatched payload digest" (Left "invalid query graph digest")
    (result (Q.encodeIndex "cfg" (table [Q.QueryNode (Q.key "Binding" "A.f") sha [] (T.Just other)])))
  let rawSnapshot names ks hs cs ts ps = W.VNode 412
        [W.VText "MLF-CRATE-QUERY-GRAPH-3",W.VText "cfg",l (map W.VText names),l [],
         l [],l [],l ks,l hs,l cs,l ts,l ps]
  check "admitIndex rejects non-increasing payload rows" (Left "query payload row order/range")
    (result (admit (rawSnapshot ["A.f"] [binding 0] [W.VText sha] [W.VInt 0] [] [W.VInt 0,W.VInt 0])))
  check "admitIndex rejects out-of-range payload row" (Left "query payload row order/range")
    (result (admit (rawSnapshot ["A.f"] [binding 0] [W.VText sha] [W.VInt 0] [] [W.VInt 1])))
  check "admitIndex rejects negative payload row" (Left "query payload row order/range")
    (result (admit (rawSnapshot ["A.f"] [binding 0] [W.VText sha] [W.VInt 0] [] [W.VInt (-1)])))
  check "admitIndex rejects trailing read targets" (Left "query read column trailing targets")
    (result (admit (rawSnapshot ["A.f"] [binding 0] [W.VText sha] [W.VInt 0] [binding 0] [])))
  check "admitIndex rejects invalid column row digest" (Left "invalid query graph digest")
    (result (admit (rawSnapshot ["A.f"] [binding 0] [W.VText "bad"] [W.VInt 0] [] [])))
  check "admitIndex rejects negative column read count" (Left "query read column length")
    (result (admit (rawSnapshot ["A.f"] [binding 0] [W.VText sha] [W.VInt (-1)] [] [])))
  check "admitIndex rejects column read count past remaining" (Left "query read column length")
    (result (admit (rawSnapshot ["A.f"] [binding 0] [W.VText sha] [W.VInt 2] [binding 0] [])))
  check "admitIndex rejects mismatched column lengths" (Left "query column lengths")
    (result (admit (rawSnapshot ["A.f"] [binding 0] [] [W.VInt 0] [] [])))
  let emptyTables = Q.SnapshotTables (V.fromList []) (V.fromList []) (V.fromList []) (V.fromList [])
      tinyGraph = case W.planGraph W.defaultLimits [W.VInt 0] of
        T.Left err -> error (H.unpack err)
        T.Right g -> g
  check "columnRows directly rejects mismatched column lengths" (Left "query column lengths")
    (result (Q.columnRows tinyGraph emptyTables [0] [] [0] [] 0 [] 0 100 []))
  check "columnRows directly rejects trailing payloads" (Left "query read column trailing targets")
    (result (Q.columnRows tinyGraph emptyTables [] [] [] [] 0 [0] 0 100 []))
  check "admitIndex rejects duplicate declaration table entry" (Left "duplicate query snapshot identity")
    (result (admit (rawSnapshot ["A.f","A.f"] [binding 0] [W.VText sha] [W.VInt 0] [] [])))
  let bigCount = 20000 :: Int
      bigKey i = Q.key "Binding" (H.literal ("M.f" ++ show (10000 + i)))
      bigRow i =
        Q.QueryNode (bigKey i) sha
          (if i == 0 || mod i 5 == 0 then [] else [(bigKey (i - 1), sha)])
          (if mod i 4 == 0 then T.Just sha else T.Nothing)
      bigNodes = table [bigRow i | i <- [0..bigCount - 1]]
  case Q.encodeIndex "cfg" bigNodes of
    T.Left err -> fail ("20000-row encodeIndex failed: " ++ H.unpack err)
    T.Right value -> case admit value of
      T.Left err -> fail ("20000-row admitIndex failed: " ++ H.unpack err)
      T.Right (restored, canonical) -> do
        check "20000-row query graph roundtrips canonically" (True, fromIntegral bigCount)
          (canonical, M.size restored)
        check "20000-row query graph preserves boundary payload and read"
          (Just (H.unpack sha, [], Just (H.unpack sha)),
           Just (H.unpack sha, [(H.unpack (bigKey (bigCount - 2)), H.unpack sha)], Nothing))
          (case M.lookup H.v_compareString (bigKey 0) restored of
             T.Nothing -> Nothing
             T.Just n -> Just (H.unpack (Q.nodeHash n),
                               [(H.unpack k, H.unpack h) | (k, h) <- Q.nodeReads n],
                               case Q.nodePayload n of { T.Nothing -> Nothing; T.Just p -> Just (H.unpack p) }),
           case M.lookup H.v_compareString (bigKey (bigCount - 1)) restored of
             T.Nothing -> Nothing
             T.Just n -> Just (H.unpack (Q.nodeHash n),
                               [(H.unpack k, H.unpack h) | (k, h) <- Q.nodeReads n],
                               case Q.nodePayload n of { T.Nothing -> Nothing; T.Just p -> Just (H.unpack p) }))

datatypeChecks = do
  let decl name constructor children = T.DataDecl name []
        [T.ConstructorDecl constructor [T.Applied child [] | child <- children]]
      ds = [decl "Z" "MkZ" ["A","B"],decl "B" "MkB" ["A"],
            decl "Unused" "MkUnused" [],decl "A" "MkA" ["B"],
            decl "Top" "MkTop" ["L","R"],decl "R" "MkR" ["B"],decl "L" "MkL" ["A"]]
      names groups = map (H.unpack . Data.datatypeName) groups
  case CQ.prepareData ds of
    T.Left err -> error (H.unpack err)
    T.Right inventory -> do
      check "constructor selects its recursive datatype component" ["A","B"]
        (names (CQ.requiredDataIn inventory [("x",T.Nothing,T.SConstructor "MkB")] []))
      check "shared component selected once, in lexical order" ["A","B","Z"]
        (names (CQ.requiredDataIn inventory [] [("x",T.XCon "Z" []),("y",T.XCon "B" [])]))
      check "unrelated datatype roots" [] (names (CQ.requiredDataIn inventory [] [("x",T.XCon "External" [])]))
      let select expr schemes = names (CQ.requiredFileDataIn inventory [("value",T.Nothing,expr)] schemes)
          a = T.SAnnotation [] (T.SCon "Unused" [])
          leaf = T.SConstructor "MkA"
          alt = T.SAlternative (T.SNestedPattern "MkZ" [T.SConstructorPattern "MkB" []]) leaf
      check "file datatype roots include annotated binders and nested constructor patterns"
        ["A","B","Unused","Z"] (select (T.SLam "x" (T.Just a) (T.SCase (T.SVar "x") [alt])) [])
      check "repeated application constructors select each reachable layout once"
        ["A","B"] (select (T.SApp leaf (T.SApp (T.SConstructor "MkB") leaf)) [("p",T.XCon "External" [])])
      let evidence = T.SWantedScope "Unused" (T.CandidateEnvironment (T.ModuleScope (V.fromInt 0)) (error "unneeded candidate entries"))
          inside = T.SGivenScope ["local"] (T.SApp evidence (T.SCase (T.SVar "local") [alt]))
          nested = T.SGivenScope (error "unneeded local evidence names") (T.SGivenScope [] inside)
      check "given scopes retain dictionary types and constructor patterns" ["A","B","Unused","Z"]
        (select nested [])
      check "a large application in a given scope visits each datatype only once" ["A","B","Unused","Z"]
        (select (T.SGivenScope [] (foldl T.SApp nested (replicate 16000 leaf))) [])
      check "indexed wanted evidence selects its dictionary datatype"
        ["A","B","Unused"] (select (T.SWantedRefs "Unused" []) [("p",T.XCon "B" [])])
      check "ordinary term names cannot introduce file datatype roots"
        [] (select (T.SApp (T.SVar "MkZ") (T.SVar "Unused")) [])
      let con n = T.XCon n []
          both label expected ty = do
            let schemes = [("p",ty)]
            check (label ++ " (declaration)") expected (names (CQ.requiredDataIn inventory [] schemes))
            check (label ++ " (file)") expected (select (T.SVar "value") schemes)
          forallTy = T.XForall (T.XTyVar 0)
          diamond = ["A","B","L","R","Top"]
      both "diamond shares a recursive component" diamond (con "Top")
      both "unknown and repeated roots still visit every argument" ["A","B","L","R","Unused","Z"]
        (forallTy (con "Unused") (T.XArrow (con "Z")
          (T.XApply (T.XCon "External" [con "L"]) (T.XCon "B" [con "R",con "L"]))))
      let deep step = foldl step (con "Top") (replicate 16000 (con "A"))
      both "deep quantifier bounds" diamond (deep forallTy)
      both "left-nested arrows" diamond (deep T.XArrow)
      both "wide arguments before an arrow result" diamond
        (T.XArrow (T.XCon "External" (replicate 16000 (con "B"))) (con "Top"))

-- Both query consumers give the last occurrence priority. Exercise adjacent
-- and separated scopes, including two different masks on the same environment.
evidenceReadChecks = do
  let table = D.symbolsWithKeys [("left","same-key",False),("right","same-key",False),
                                 ("x","X",False),("root","Root",False)]
      ids@[a,b,x,owner] = V.indices (D.symbolNodes table)
      scope = Source.declarationScope table ids [] []
      slots = Source.GroupSlots scope [owner] [] []
      entries = [(T.InstanceEvidence,T.DeclRef a "first"),(T.InstanceEvidence,T.DeclRef b "second")]
      globals = T.CandidateEnvironment (T.ModuleScope (V.fromInt 17)) entries
      other = T.CandidateEnvironment (T.ModuleScope (V.fromInt 29)) [(T.SuperclassEvidence,T.DeclRef x "x")]
      term shared =
        let marker ns body = if shared then T.SGivenScope ns body else body
            want ns env@(T.CandidateEnvironment _ values) = if shared then T.SWantedScope "D" env
              else T.SWantedRefs "D" ([(T.GivenEvidence,T.LexicalRef n) | n <- ns] ++ values)
            local n id env = T.SDeclScope [id] (T.SLam n T.Nothing (want ["x"] env))
            inner = marker [] (T.SApp (want [] other) (want [] globals))
        in marker ["x"] (T.SLet "v" (local "left" a globals)
             (T.SCase (want ["x"] globals) [T.SAlternative (T.SDefaultPattern (T.Just "x"))
               (T.SApp (local "right" b globals) (T.SApp inner (want ["x"] globals)))]))
      shape = term True
      old = term False
      label ref = case ref of
        T.LexicalRef n -> (False,0,H.unpack n)
        T.DeclRef i n -> (True,V.toInt i,H.unpack n)
      lastReads = reverse . nub . reverse . map label
      rows expression = [("root",T.Nothing,expression)]
      selected reads expression = map V.toInt (Source.selectedContractIdsWith reads scope [owner] (rows expression))
      ranks reads expression = case CQ.referenceTableReading reads slots (error "unused prepared") (rows expression) of
        CQ.ReferenceTable defs names ranked -> (map H.unpack defs,[(H.unpack k,H.unpack v) | (k,v) <- M.toList names],
          [(V.toInt i,V.toInt rank) | (i,rank) <- M.toList ranked])
  forM_ [False,True] $ \inventory -> do
    let expected = D.valueOccurrences True inventory old
    check "shared wants preserve lexical given reset, declaration masks and encounter order"
      (map label expected) (map label (D.valueOccurrences True inventory shape))
    check "file reads match the raw candidate sequence through scoped branches"
      (map label expected) (map label (D.fileValueOccurrences inventory shape))
    check "deduplicated environment retains the last occurrence under binder and pattern masks"
      (lastReads expected) (lastReads (D.fileLastValueOccurrences inventory shape))
  check "ID-only group reads preserve masked candidates after SCC deduplication"
      (lastReads [ref | ref@(T.DeclRef _ _) <- D.valueOccurrences True False old])
      (lastReads (D.fileLastDeclarationOccurrences shape))
  check "contract dependency winners and output order agree with expanded scopes"
    (selected (D.fileValueOccurrences False) old) (selected (D.fileLastValueOccurrences False) shape)
  check "canonical stable-key winners and declaration ranks agree with expanded scopes"
    (ranks (D.fileValueOccurrences True) old) (ranks (D.fileLastValueOccurrences True) shape)
  let pat = T.SIndexedStringPattern (T.CharString [65]) (T.LexicalRef "x") (T.DeclRef b "pattern")
      childForms body = [T.SLetRec [("x",T.InferRecursive,body)] body,
        T.SDeclScope [b] (T.SLetRec [("x",T.InferRecursive,body)] body),
        T.SSharedBind pat body body body body, T.SEquations [([pat],body)],
        T.SDo [T.SDoThen body] body]
  forM_ (zip (childForms old) (childForms shape)) $ \(expanded,scoped) -> forM_ [False,True] $ \inventory -> do
    let expected = D.valueOccurrences True inventory expanded
    check "recursive, pattern and do observers retain the order of expanded evidence"
      (map label expected) (map label (D.fileValueOccurrences inventory scoped))
    check "recursive, pattern and do queries preserve last-read precedence"
      (lastReads expected) (lastReads (D.fileLastValueOccurrences inventory scoped))
  let hole = T.SWantedScope "D" globals
  check "repeated scope contributes each global once, with every site retaining its own lexical reads"
    [(False,0,"x"),(False,0,"x"),(True,V.toInt a,"first"),(True,V.toInt b,"second")]
    (map label (D.fileLastValueOccurrences False (T.SGivenScope ["x"] (T.SApp hole hole))))

  let nested 0 = hole
      nested n = T.SApp hole (T.SLam (H.literal ("unused" ++ show n)) T.Nothing (nested (n - 1)))
  check "unrelated lexical binders cannot contribute another read of the same candidate environment"
    (map label (D.fileValueOccurrences False hole))
    (map label (D.fileLastValueOccurrences False (nested (256 :: Int))))
  let mixed = T.SWantedScope "D" (T.CandidateEnvironment (T.ModuleScope (V.fromInt 17)) ((T.GivenEvidence,T.LexicalRef "hidden") : entries))
      shadowed = T.SApp mixed (T.SLam "hidden" T.Nothing mixed)
  forM_ [False, True] $ \inventory ->
    check "an earlier free lexical candidate survives a later binder of the same name"
      (lastReads (D.fileValueOccurrences inventory shadowed))
      (lastReads (D.fileLastValueOccurrences inventory shadowed))

-- A visible alias can admit only the method of its own class. Reusing a
-- module's method index must keep distinct owners with the same spellings.
instanceVisibilityChecks = do
  let header = ["-- mlf:syntax shared-haskell-v1",
                "{-# LANGUAGE " ++ intercalate ", " (map H.unpack Lexer.sharedExtensions) ++ " #-}"]
      parsed name rows = case Parser.parseModule (H.literal (name ++ ".hs")) (H.literal (unlines (header ++ rows))) of
        T.Right m -> pure m
        T.Left why -> fail (H.unpack why)
      mangled e = H.literal (H.unpack (Modules.owner e) ++ "." ++ H.unpack (Modules.spelling e))
      klass name = parsed name ["module " ++ name ++ " where {", "class C a where { score :: a -> a };", "}"]
      client imported = parsed "Main" ["module Main where {","import qualified A as First;",
        "import qualified B as Second" ++ imported ++ ";","data Box = Box;",
        "instance First.C Box where { score x = x };","instance Second.C Box where { score x = x };","}"]
      resolve modules = Modules.resolveCrate T.NoImplicitPrelude M.empty mangled modules
  a <- klass "A"
  b <- klass "B"
  both <- client ""
  case resolve [a,b,both] of
    T.Right crate -> check "both qualified class owners keep their methods" 2
      (sum [length (Modules.renamedInstances (Modules.resolvedContents m)) | m <- Modules.resolvedCrateModules crate,
              Modules.moduleIdentity (Modules.resolvedSource m) == "Main"])
    T.Left why -> fail (H.unpack why)
  hidden <- client " (C)"
  case resolve [a,b,hidden] of
    T.Left why -> check "another class cannot make a hidden method visible" True
      ("instance method is not visible: score" `isInfixOf` H.unpack why)
    T.Right _ -> fail "accepted hidden method through a different class"

-- Inspect the resolver's actual numeric edges before any graph is built.
-- Two aliases reach one declaration, an identically spelled import reaches
-- another, and locals do not contribute a crate edge.
resolverChecks = do
  let parsed (file,src) = right (Parser.parseModule (H.literal (file ++ ".emlf")) (H.literal src))
      right (T.Right value) = pure value
      right (T.Left msg) = error (H.unpack msg)
      mangle e = H.literal (H.unpack (Modules.owner e) ++ "." ++ H.unpack (Modules.spelling e))
  let constructor = Modules.Entity "A" "C" (Modules.Constructor "Tree")
      names = Modules.resolveNames (Modules.Names (M.singleton constructor "Tree.C"))
      env = Modules.interface [constructor]
      scopes = S.singleton "C"
      term = T.SApp (T.SConstructor "C") (T.SApp (T.SVar "C") (T.SConstructor "C"))
  resolved <- right (Modules.resolveBound names env scopes term)
  case resolved of
    R.App (R.Constructor first) (R.App (R.Local variable) (R.Constructor lastName)) ->
      check "constructor lookup preserves a same-spelled local in an application"
        ["Tree.C","C","Tree.C"] (map H.unpack [first,T.binderSpelling variable,lastName])
    _ -> error "incorrect constructor or local resolution"
  let project = Modules.resolveApplicationsWith id
        (\a b -> 10:a++b) (\f a b -> 20:f++a++b) (\_ _ b -> 30:b) T.Nothing
        (\t -> case t of T.SIntLit i -> T.Right [i]; _ -> T.Left "unknown leaf")
      wrapped = T.SCallSite "kept" (error "unused location")
  case project (T.SApp (T.SIntLit 1) (wrapped (T.SIntLit 2)))
               (T.SApp (T.SIntLit 3) (T.SIntLit 4)) of
    T.Right values -> check "application resolution honors custom unary, binary and site projections"
      [20,1,30,2,10,3,4] values
    T.Left why -> fail (H.unpack why)
  case project (T.SApp (T.SIntLit 1) (T.SVar "absent")) (error "unused right operand") of
    T.Left why -> check "binary resolution stops after its first argument fails" "unknown leaf" (H.unpack why)
    T.Right _ -> fail "unknown left argument resolved"
  let reject _ = T.Left "unresolved operand"
      seed = T.Just (M.singleton "C" (R.Global (V.fromInt 17)))
      wrap = T.SCallSite "mark" (error "undemanded call-site span")
  case Modules.resolveApplicationIn seed reject (wrap (T.SConstructor "C")) (T.SVar "missing") of
    T.Left reason -> check "application resolution preserves the first operand error" "unresolved operand" (H.unpack reason)
    _ -> error "unresolved application was accepted"
  case Modules.resolveApplicationIn seed reject (T.SVar "missing") (error "later operand was forced") of
    T.Left reason -> check "an unresolved function leaves its argument untouched" "unresolved operand" (H.unpack reason)
    _ -> error "unresolved function was accepted"
  mods <- mapM parsed [("A","module A where\nvalue = 1\n"),("B","module B where\nvalue = 2\n"),
    ("Via","module Via (module A) where\nimport A\n"),
    ("Main",unlines ["module Main where","import qualified A as First","import qualified B as Second",
       "import qualified Via as Again","value = 3","first = First.value","again = Again.value",
       "second = Second.value","shadow value = value","lambda = \\value -> value",
       "local = let value = First.value in value","self x = self x","left = right","right = left","main = first"])]
  crate <- right (Modules.resolveCrate T.NoImplicitPrelude M.empty mangle mods)
  let allModules = Modules.resolvedCrateModules crate
      allBindings@(D.BoundValues symbols bindings) = Modules.boundIn crate allModules
      names = D.symbolNodes symbols
      ids = Map.fromList [(H.unpack (V.at names i),V.toInt i) | D.Bound i _ _ <- bindings]
      uses = Map.fromList [(H.unpack (V.at names i),map V.toInt (R.references rhs)) | D.Bound i _ rhs <- bindings]
      target k = ids Map.! k
  let declaringModule = D.mapScopesWithId (\owner _ -> case owner of
        T.Just i -> V.toInt i; T.Nothing -> error "missing defining module owner")
        (Modules.resolvedCrateValueScopes crate)
      scopeOf name = case D.scopeAt declaringModule (V.fromInt (target name)) of
        T.Just i -> i; T.Nothing -> error ("missing scope for " ++ name)
  check "recursive and nonrecursive SCCs share the defining module scope"
    (scopeOf "Main.self") (scopeOf "Main.first")
  check "a re-export does not merge two defining module scopes" False
    (scopeOf "Main.again" == scopeOf "A.value")
  check "qualified alias" [target "A.value"] (uses Map.! "Main.first")
  check "re-export keeps its defining ID" (uses Map.! "Main.first") (uses Map.! "Main.again")
  check "same spelling, different defining module" [target "B.value"] (uses Map.! "Main.second")
  check "source IDs differ" False (target "A.value" == target "B.value")
  check "local shadow has no top-level edge" [] (uses Map.! "Main.shadow")
  check "lambda shadow has no top-level edge" [] (uses Map.! "Main.lambda")
  check "nonrecursive let resolves RHS outside binder" [target "A.value"] (uses Map.! "Main.local")
  entry <- right (Modules.entryExpr crate (last allModules))
  case entry of
    R.Global i -> check "synthetic entry is a global leaf" (target "Main.main") (V.toInt i)
    _ -> error "main entry lost its declaration ID"
  check "self-edge retains binder ID" [target "Main.self"] (uses Map.! "Main.self")
  forM_ [allBindings, Modules.boundIn crate (filter ((=="Main") . H.unpack . Modules.moduleIdentity . Modules.resolvedSource) allModules)] $
    \b -> do
      expected <- right (D.declarationGroups (D.boundValues b))
      groups <- right (D.resolvedGroups b [] M.empty M.empty)
      check "resolved SCC ordering" (map (map H.unpack) expected) (map (map H.unpack) (D.groupSpellings groups))
  -- Rewrite the actual RHS. The SCC and the projected named syntax must both
  -- follow the new leaf, with no separate edge list to update.
  let same = H.literal "Main.left"
      change row@(D.Bound i a _) | V.at names i == same = D.Bound i a (R.Global i)
                                 | otherwise = row
      edited = D.BoundValues symbols (map change bindings)
  (_,editedGroups) <- right (D.resolvedGroups edited [] M.empty M.empty)
  let leftGroup = [ [(V.toInt i,rec) | (i,rec) <- g] | g <- editedGroups, any ((==target "Main.left") . V.toInt . fst) g ]
  check "replacing a global changes SCC membership and self-edge" [[(target "Main.left",True)]] leftGroup
  case [rhs | (n,_,rhs) <- D.boundValues edited, n == same] of
    [T.SVar printed] -> check "projection reads the same edited ID" "Main.left" (H.unpack printed)
    _ -> error "edited global projected as a different expression"
  clash <- parsed ("Local","module Local where\nimport qualified Remote as R\nf = R.x\n")
  -- An embedding may choose the same printed spelling for an external and
  -- a local. The remote occurrence must retain its own, inactive vertex.
  let remote = M.singleton "Remote" (Modules.interface [Modules.Entity "Foreign" "x" Modules.Value])
  let colliding e | H.unpack (Modules.owner e) `elem` ["Foreign","Local"] = "same"
                  | otherwise = mangle e
  collision <- right (Modules.resolveCrate T.NoImplicitPrelude remote colliding [clash])
  let matching@(D.BoundValues localSymbols entries) = Modules.boundIn collision
        (filter ((=="Local") . H.unpack . Modules.moduleIdentity . Modules.resolvedSource) (Modules.resolvedCrateModules collision))
  case entries of
    [D.Bound owner _ rhs] | [ref] <- R.references rhs -> do
      check "distinct entity despite equal printed name" False (V.toInt owner == V.toInt ref)
      check "printed collision preserves distinct stable identities" False (D.symbolKey localSymbols owner == D.symbolKey localSymbols ref)
      check "same-spelled local diagnostic" "Local.f" (H.unpack (D.symbolDisplay localSymbols owner))
      check "same-spelled imported diagnostic" "Foreign.x" (H.unpack (D.symbolDisplay localSymbols ref))
      check "named diagnostic chooses active definition" "Local.f"
        (H.unpack (Modules.displayNames (Modules.resolvedCrateDisplayNames collision) "same"))
    _ -> error ("missing colliding-name fixture edge " ++ show [(V.toInt i,map V.toInt (R.references rhs)) | D.Bound i _ rhs <- entries])
  (_,active) <- right (D.resolvedGroups matching [] M.empty M.empty)
  check "external reference cannot induce self recursion" [[False]] (map (map snd) active)
  -- The external reference prints as the local declaration. Its distinct
  -- slot still selects the nonrecursive unsigned source path.
  collisionPlan <- right (Source.indexedPlan matching [] M.empty M.empty)
  case collisionPlan of
    T.Just (Source.IndexedPlan table rows _ _ [[(slot,recursive)]]) -> do
      let declaration = snd (Source.namedBinding table rows slot)
      check "projected name alone would misclassify the external" False (Source.eligibleSource [declaration])
      check "resolved edge is authoritative for source eligibility" True (Source.eligibleSourceWith recursive [declaration])
    _ -> error "collision did not produce a singleton source plan"
  lib <- parsed ("ZLib","module ZLib (value) where\nvalue = 41\n")
  client <- parsed ("Client","module Client where\nimport qualified ZLib as L\nanswer = L.value\n")
  let entity = Modules.Entity "ZLib" "value" Modules.Value
      abi e = Artifact.definitionName (if Modules.owner e == "ZLib" then "lib" else "client") e
  producer <- right (Modules.resolveCrateDefinitions T.NoImplicitPrelude M.empty abi [lib])
  iface <- right (Modules.resolvedExports T.NoImplicitPrelude (last (Modules.resolvedCrateModules producer)))
  consumer <- right (Modules.resolveCrateDefinitions T.NoImplicitPrelude (M.singleton "ZLib" iface) abi [client])
  producerId <- right (Modules.termId (Modules.resolvedCrateBindings producer) entity)
  case Modules.boundIn consumer [last (Modules.resolvedCrateModules consumer)] of
    D.BoundValues slots [D.Bound _ _ body] | [importedId] <- R.references body -> do
      check "independent crates may assign different numeric slots" False (V.toInt producerId == V.toInt importedId)
      let producerSlots = Modules.bindingSymbols (Modules.resolvedCrateBindings producer)
      let oldKey = D.symbolKey producerSlots producerId
      check "stable definition remaps between two snapshots" (Just (V.toInt importedId))
        (case M.lookup H.v_compareString oldKey (D.symbolKeyIndex slots) of
          T.Just i -> Just (V.toInt i)
          T.Nothing -> Nothing)
      check "interface import preserves defining crate's ABI spelling" (H.unpack (abi entity))
        (H.unpack (D.symbolName slots importedId))
      check "two tables project the same exported identity" (H.unpack (D.symbolName producerSlots producerId))
        (H.unpack (D.symbolName slots importedId))
    _ -> error "client reference did not resolve to its own imported slot"
  both <- mapM parsed [("X","module X where\nf = 1\n"),("Y","module Y where\ng = 2\n")]
  let duplicated e | H.unpack (Modules.owner e) `elem` ["X","Y"] = "same"
                   | otherwise = mangle e
  duplicate <- right (Modules.resolveCrate T.NoImplicitPrelude M.empty duplicated both)
  case D.resolvedGroups (Modules.boundIn duplicate (Modules.resolvedCrateModules duplicate)) [] M.empty M.empty of
    T.Left reason -> check "duplicate emitted declarations" "duplicate value declaration" (H.unpack reason)
    T.Right _ -> error "two active definitions with equal spelling admitted"
  let eq = Modules.Entity "MLF.Primitive" "==" (Modules.Method "Eq")
      convert = Modules.Entity "MLF.Primitive" "fromString" (Modules.Method "IsString")
      named = Modules.Names (M.fromList Modules.compareEntity [(eq,"eq"),(convert,"convert")])
      terms = Modules.resolveNames named
      pat = T.SOverloadedStringPattern (T.ScalarString "x") "$MLF.Primitive.==" "$MLF.Primitive.fromString"
      expr = T.SCase (T.SIntLit 0) [T.SAlternative pat (T.SIntLit 1)]
  resolved <- right (Modules.resolveExpr terms (Modules.interface []) expr)
  patternIds <- mapM (right . Modules.termId terms) [eq,convert]
  case resolved of
    R.Case _ [(R.OverloadedStringPattern _ i j,_)] ->
      check "pattern stores both method IDs on the node" (map V.toInt patternIds) (map V.toInt [i,j])
    _ -> error "lost resolved string pattern"
  check "implicit edges come from the pattern" (map V.toInt patternIds) (map V.toInt (R.references resolved))
  let badPat = T.SOverloadedStringPattern (T.ScalarString "x") "ignored" "ignored"
  case Modules.resolveExpr terms (Modules.interface []) (T.SCase (T.SIntLit 0) [T.SAlternative badPat (T.SIntLit 1)]) of
    T.Left reason -> check "unbound string pattern hook is rejected" True ("not in scope: ignored" `isInfixOf` H.unpack reason)
    T.Right _ -> error "unbound string pattern hook was silently rebound"
  let slots = D.symbols [("same",False),("same",False),("method",True)]
      [own,external,method] = V.indices (D.symbolNodes slots)
      helper = D.Bound own T.Nothing (R.IntLit 7)
      helpers = Surface.helperScope (D.BoundValues slots [helper])
      close i = right (Surface.closeResolvedInstance helpers (R.Instance [] [] "C" [] [(method,R.Global i)]))
  T.SInstanceDecl _ _ _ _ [(_,remoteBody)] <- close external
  case remoteBody of
    T.SVar n -> check "inactive import stays free in a method" "same" (H.unpack n)
    _ -> error "method captured a local helper with the import's printed name"
  T.SInstanceDecl _ _ _ _ [(_,localBody)] <- close own
  case localBody of
    T.SLet n (T.SSourceDefinition (T.SIntLit 7)) (T.SVar ref) ->
      check "local method dependency copies its source definition" ("same","same") (H.unpack n,H.unpack ref)
    _ -> error "method failed to capture its referenced helper"
  -- Resolve the roots separately: both lambdas start at slot zero.
  -- The method uses its own parameter while calling the copied helper.
  let helperEntity = Modules.Entity "Helper" "fn" Modules.Value
      bindings = Modules.resolveNames (Modules.Names (M.singleton helperEntity "fn"))
      helperTable = Modules.bindingSymbols bindings
      resolveRoot = right . Modules.resolveFileExpr bindings (Modules.interface [helperEntity])
      slot (T.Binder ident _) = V.toInt ident
  helperId <- right (Modules.termId bindings helperEntity)
  helperRoot <- resolveRoot (T.SLam "same" T.Nothing (T.SVar "same"))
  methodRoot <- resolveRoot (T.SLam "same" T.Nothing (T.SApp (T.SVar "fn") (T.SVar "same")))
  case (helperRoot,methodRoot) of
    (R.Lam x _ _,R.Lam y _ _) -> check "roots have independent slot zero" [0,0] [slot x,slot y]
    _ -> fail "missing original method or helper lambda"
  let copyScope = Surface.helperScope (D.BoundValues helperTable [D.Bound helperId T.Nothing helperRoot])
  (closedHelpers,closedMethod) <- right (Surface.closeMethodBindings copyScope methodRoot)
  case (closedHelpers,closedMethod) of
    (D.BoundValues _ [D.Bound origin _ (R.SourceDefinition (R.Lam h _ (R.Local hu)))],
      R.Lam m _ (R.App (R.Global use) (R.Local mu))) -> do
        check "copied helper and method binders remain disjoint" True (slot h /= slot m)
        check "uses still refer to their own binder" [slot h,slot m] [slot hu,slot mu]
        check "copy retains its definition and global reference" [V.toInt helperId,V.toInt helperId]
          [V.toInt origin,V.toInt use]
    _ -> fail "helper closure lost binding provenance"
  -- An unrelated earlier root reaches the independent helper first in the
  -- crate. Inside this method its other dependency must be visited first.
  let orderTable = D.symbols [("aOutside",False),("bUsed",False),("cIndependent",False),
                              ("dLeaf",False),("method",True)]
      [outside,used,independent,leaf,methodSlot] = V.indices (D.symbolNodes orderTable)
      binding i = D.Bound i T.Nothing
      graphInput = D.BoundValues orderTable
        [binding outside (R.Global independent), binding used (R.Global leaf),
         binding independent (R.IntLit 1), binding leaf (R.IntLit 2)]
      spine (T.SDeclScope [i] (T.SLet _ _ body)) = V.toInt i : spine body
      spine _ = []
  globalGroups <- right (Surface.sourceBindingGroups (D.checkedSourceEdges graphInput))
  check "unrelated root changes the full graph's visit order"
    (map V.toInt [independent,outside,leaf,used]) (map (V.toInt . fst) (concat globalGroups))
  T.SInstanceDecl _ _ _ _ [(_,methodBody)] <- right (Surface.closeIndexedInstance
    (Surface.helperScope graphInput) (R.Instance [] [] "C" []
      [(methodSlot,R.App (R.Global used) (R.Global independent))]))
  check "copied graph retains the method's local dependency order"
    (map V.toInt [leaf,used,independent]) (spine methodBody)
  -- A method validates its own closure. A malformed reference in a sibling
  -- must still be reported when that sibling becomes reachable.
  let invalid = R.Global (V.fromInt 99)
      partial = Surface.helperScope (D.BoundValues orderTable
        [binding used (R.Global leaf),binding leaf (R.IntLit 2),binding outside invalid])
      methodUsing slot = Surface.closeIndexedInstance partial
        (R.Instance [] [] "C" [] [(methodSlot,R.Global slot)])
  T.SInstanceDecl _ _ _ _ [(_,validBody)] <- right (methodUsing used)
  check "unreachable malformed sibling stays outside the method"
    (map V.toInt [leaf,used]) (spine validBody)
  case methodUsing outside of
    T.Left reason -> check "reached malformed helper reports its domain error"
      "declaration slot out of bounds" (H.unpack reason)
    T.Right _ -> fail "copied a helper with an invalid global reference"
  projected <- right (Surface.bindIndexedExpr closedHelpers closedMethod)
  case projected of
    T.SDeclScope [origin] (T.SLet _ (T.SSourceDefinition _) _) -> do
      let visibility = D.indexedScopes helperTable [(helperId,"helper instances")]
          selected = D.scopeForBinder (D.nestedScopes visibility) (T.DeclRef origin "wrong hint") True "method instances"
      check "copied code selects the definition's candidate scope by identity" "helper instances" selected
    _ -> fail "indexed method closure lost its original defining slot"
  let visibility = D.indexedScopes slots [(own,"local scope"),(method,"method scope")]
      nested = D.nestedScopes visibility
  check "scope indexed by defining slot" (Just "local scope") (case D.scopeAt visibility own of
    T.Just a -> Just a; T.Nothing -> Nothing)
  check "equal spelling does not grant the external a local scope" True (case D.scopeAt visibility external of
    T.Nothing -> True; _ -> False)
  check "local shadow inherits lexical candidates" "lexical" (D.bindingScope nested "same" False "lexical")
  check "copied global helper keeps its own candidates" "local scope" (D.bindingScope nested "same" True "lexical")
  let shared = D.mapScopesWithId (\owner _ -> case owner of
        T.Just i -> V.toInt i; T.Nothing -> -1)
        (D.indexedScopeGroups slots [([own,method],True),([],False),([external],True)])
      scopeOwner i = case D.scopeAt shared i of { T.Just n -> n; T.Nothing -> -2 }
  check "one owner across declarations in a defining scope" (V.toInt own) (scopeOwner method)
  check "equal masks in separate defining scopes keep their own owners" (V.toInt external) (scopeOwner external)
  let moduleScopes = D.mapDefiningScopes (\owner _ -> case owner of
        T.Just i -> V.toInt i; T.Nothing -> error "missing snapshot module owner")
        (D.indexedModuleScopes slots [("Local",[own,method]),("OnlyInstances",[])]
          ["Imported","OnlyInstances","Local","Imported","OnlyInstances"] (const True))
      moduleOf n = case D.lookupInstanceScope moduleScopes n of
        T.Just i -> Just i; T.Nothing -> Nothing
      declModule i = case D.scopeAt moduleScopes i of { T.Just n -> Just n; T.Nothing -> Nothing }
  check "value and instance methods share their defining module" (declModule method) (moduleOf 2)
  check "staged instances from the same external module share their row" (moduleOf 0) (moduleOf 3)
  check "instance-only modules own a row independently of equal masks"
    (True,True,True) (moduleOf 1 /= Nothing,moduleOf 1 == moduleOf 4,moduleOf 1 /= moduleOf 0)
  check "unnamed positional masks retain the caller's fallback" (Nothing :: Maybe String)
    (case D.lookupInstanceScope visibility 0 of { T.Nothing -> Nothing; T.Just _ -> Just "unexpected owner" })
  let primitive = T.SourceModule "<MLF.Primitive>" (T.Just "MLF.Primitive") T.Nothing [] [] [] [] [] T.Nothing T.MlfHaskellV1 T.emptySourceFrontendDecls
  ownerModules <- mapM parsed
    [("Api","module Api where\nimport MLF.Primitive\nclass Inspect a where { inspect :: a -> Bool }\n"),
     ("Only","module Only () where\nimport MLF.Primitive\nimport Api\ninstance Inspect Int where { inspect x = True }\ninstance Inspect Bool where { inspect x = x }\n"),
     ("Mixed","module Mixed where\nimport MLF.Primitive\nimport Api\ndata Box = Box\ninstance Inspect Box where { inspect x = True }\nuse = inspect Box\n")]
  ownerCrate <- right (Modules.resolveCrate T.NoImplicitPrelude M.empty mangle (primitive:ownerModules))
  let localModules = filter ((=="Mixed") . H.unpack . Modules.moduleIdentity . Modules.resolvedSource)
        (Modules.resolvedCrateModules ownerCrate)
      owned = D.mapDefiningScopes (\owner _ -> case owner of { T.Just i -> V.toInt i; T.Nothing -> error "unowned" })
        (Modules.resolvedModuleScopesIn ownerCrate localModules)
      D.BoundValues _ localBindings = Modules.boundIn ownerCrate localModules
      visibleScopes = [(H.unpack owner,i) | (position,(owner,_)) <- zip [0..] (Modules.resolvedInstanceRows ownerCrate),
                                             T.Just i <- [D.lookupInstanceScope owned position]]
  case ([i | ("Only",i) <- visibleScopes],[i | ("Mixed",i) <- visibleScopes],localBindings) of
    ([i,j],[k],[D.Bound v _ _]) -> do
      check "two instances from one imported instance-only module share one owner" i j
      check "importing a module preserves its distinct instance owner" False (i == k)
      check "resolved local instance and value use the same row" (Just k)
        (case D.scopeAt owned v of { T.Just n -> Just n; T.Nothing -> Nothing })
    _ -> error "instance-owner inventory no longer follows resolved declarations"
  let runScoped imports = do
        modules <- mapM parsed [("Inspect","module Inspect where\nimport MLF.Primitive\nclass Inspect a where { inspect :: a -> Bool }\n"),
          ("Inst","module Inst () where\nimport MLF.Primitive\nimport Inspect\ninstance Inspect Int where { inspect = \\x -> True }\n"),
          ("A","module A (f) where\nimport MLF.Primitive\nimport Inspect\n" ++ imports ++ "f :: Bool\nf = inspect (1 :: Int)\n"),
          ("Main","module Main where\nimport MLF.Primitive\nimport A\nimport Inst ()\nmain = f\n")]
        Compiler.compileLinked T.NoImplicitPrelude (primitive:modules)
  visible <- runScoped "import Inst ()\n"
  case visible of
    T.Right _ -> pure (); T.Left e -> error ("defining module lost its instance: " ++ H.unpack (Compiler.prettyError e))
  hidden <- runScoped ""
  case hidden of
    T.Left _ -> pure (); T.Right _ -> error "importer granted an instance to a different defining module"
  dictSource <- parsed ("DictRec",unlines ["module DictRec where","import MLF.Primitive",
    "class Tag a where { tag :: a -> Int }","instance Tag Int where { tag x = getName x }",
    "getName :: Int -> Int","getName x = tag x","untouched x = x"])
  dictPlan <- right (Crate.prepareFileCrate (\_ _ _ _ plan _ _ -> plan)
    (Crate.CrateSpec "dict-rec" "" T.NoImplicitPrelude [] [] "" "") [] [primitive,dictSource])
  let dictSources = Set.fromList (map (H.unpack . Source.sourceName) (Source.planSources dictPlan))
      dictSupports = Set.fromList (map (H.unpack . Source.sourceName) (Source.planSupports dictPlan))
      dictGroups = map (map H.unpack) (Source.planGroups dictPlan)
      mixedDictGroup group = any (`Set.member` dictSources) group && any (`Set.member` dictSupports) group
  unless (not (null dictGroups) && not (any mixedDictGroup dictGroups) &&
          not (any (Source.isCopied . Source.sourceRhs) (Source.planSources dictPlan)))
    (error "copied helper incorrectly merged a source and dictionary SCC")
  headerLib <- parsed ("HeaderLib","module HeaderLib (value) where\nimport MLF.Primitive\nvalue :: Int\nvalue = 4\nprivate = 8\n")
  headerVia <- parsed ("HeaderVia","module HeaderVia (module L) where\nimport HeaderLib as L\n")
  headerMain <- parsed ("Main","module Main (main) where\nimport HeaderVia\nmain = value\n")
  let preparedInput count = H.v_concatStringList (replicate count "λ😀:0")
  forM_ [(0,4095),(250,4096),(251,16385)] $ \(names,blocks) -> do
    let ns = replicate names "λ"
        original = preparedInput blocks
        fields = W.VNode 421 [W.VText "prepared-declarations-1",Structure.toList W.VText ns,
          W.VText original,W.VText "",Structure.toList W.VText ["界"]]
    typed <- CrateGraph.hashPrepared ns original "" ["界"] >>= right
    wire <- CrateGraph.hashRebuiltValue fields >>= right
    check "large prepared text matches the admitted wire hash" (H.unpack wire) (H.unpack typed)
  let location = T.SourceSpan "pkg" "M" "file" 2 1 2 2
      site = T.SCallSite "x" location
      leaves = [T.SVar "x",T.SVar "x",T.SVar "x",T.SPrimitive T.PAddInt,T.SVar "addInt",T.SVar "x"]
      expression = foldr1 T.SApp (map site leaves)
      encodeSite budget = case CrateGraph.packedOrigin location 0 budget expression "loc" of
        T.Nothing -> Nothing
        T.Just text -> Just (H.unpack text)
      firstSite = "D" ++ [toEnum 127] ++ "1:x" ++ map toEnum [4,2,0,2]
      reuseSite = "d" ++ map toEnum [0,0,2]
      varX = "v" ++ [toEnum 0]
      fields = zipWith (++) (firstSite:repeat reuseSite)
        [varX,varX,varX,"p" ++ [toEnum 127] ++ "6:addInt","v" ++ [toEnum 1],varX]
      ordinaryCost = 5*25 + 6*(29+3+4*3) + 4*(10+3) + (11+8) + (10+8)
  check "a reused source location preserves variable and primitive wire tags"
    (Just ("P3loc" ++ concat (zipWith (++) (replicate 5 "a" ++ [""]) fields))) (encodeSite ordinaryCost)
  check "a combined source location still charges both ordinary nodes" Nothing (encodeSite (ordinaryCost-1))
  let pairs = [T.SApp (site (T.SVar "x")) (T.SIntLit n) | n <- [1..6]]
      withLiterals budget = case CrateGraph.packedOrigin location 0 budget (foldr1 T.SApp pairs) "loc" of
        T.Nothing -> Nothing
        T.Just value -> Just (H.unpack value)
      expectedPairs = zipWith (\prefix loc -> prefix ++ "a" ++ loc ++ varX ++ "+")
        (replicate 5 "a" ++ [""]) (firstSite : replicate 5 reuseSite)
      allCosts = 11*25 + 6*(29+3+4*3 + 10+3 + 12)
  check "a literal after an interned source leaf retains every preorder field"
    (Just ("P5loc" ++ concat expectedPairs)) (withLiterals allCosts)
  check "the final literal still needs its full ordinary byte charge" Nothing (withLiterals (allCosts-1))
  let capture (Crate.CompilationModules table units _) _ _ _ _ entry reach =
        (table,[(Crate.compilationName u,Crate.compilationExports u,Crate.compilationContents u) | u <- units],entry,reach)
      entities iface = [(H.unpack (Modules.owner e),H.unpack (Modules.spelling e),Modules.roleCode (Modules.role e)) |
                          e <- S.toList (Modules.visible iface)]
      reachable reach = [(H.unpack owner,map H.unpack (S.toList names)) | (owner,names) <- M.toList reach]
      bodyView m = [(H.unpack name,H.unpack (CQ.encodeExpression rhs)) | (name,_,rhs) <- Modules.sourceValues m]
      describe table (owner,exports,contents) = do
        iface <- right exports
        let symbols = Modules.bindingSymbols table
            binding (D.Bound slot _ rhs) = (H.unpack (D.symbolKey symbols slot),map V.toInt (R.references rhs))
        pure (H.unpack owner,entities iface,map binding (Modules.renamedBindings contents))
  forM_ [("",[primitive,dictSource]),("Main",[primitive,headerMain,headerVia,headerLib])] $ \(entry,inputs) -> do
    let spec = Crate.CrateSpec "headers" entry T.NoImplicitPrelude [] [] "" ""
    resolution <- right (Modules.resolveCrateDefinitions (Crate.specMode spec) M.empty
      (Artifact.definitionName (Crate.specIdentity spec)) inputs)
    (fullEntry,_) <- right (Crate.entryBindings spec resolution)
    (table,units,entryId,reach) <- right (Crate.prepareFileCrate capture spec [] inputs)
    let modules = Modules.resolvedCrateModules resolution
        fullRows = [(Modules.moduleIdentity (Modules.resolvedSource m),Modules.resolvedExports T.NoImplicitPrelude m,
                     Modules.resolvedContents m) | m <- modules]
    want <- mapM (describe (Modules.resolvedCrateBindings resolution)) fullRows
    got <- mapM (describe table) units
    check "file compilation preserves defining exports, slots and references" want got
    let expressions tbl contents = let
          salt index = H.literal ("other slot " ++ show (V.toInt index))
          variant encode (D.Bound _ _ rhs) = H.unpack (CQ.encodeExpression (encode rhs))
          spell = D.symbolName (Modules.bindingSymbols tbl)
          in [(map (variant (R.namedExpr n)) (Modules.renamedBindings contents),
               map (variant (R.indexedExpr n)) (Modules.renamedBindings contents)) | n <- [spell, salt]]
    check "file application projections preserve declaration IDs, display policies and complete call sites"
      [expressions (Modules.resolvedCrateBindings resolution) c | (_,_,c) <- fullRows]
      [expressions table c | (_,_,c) <- units]
    let operands = [R.fileLeaf (R.Local (fixtureBinder 0 "x")), R.fileLeaf (R.IntLit 5), R.Global (V.fromInt 8),
                    R.Lam (fixtureBinder 0 "x") T.Nothing (R.Global (V.fromInt 13))]
        display i = H.literal ("slot " ++ show (V.toInt i))
        observe rhs = (map V.toInt (R.references rhs), H.unpack (CQ.encodeExpression (R.namedExpr display rhs)),
                       H.unpack (CQ.encodeExpression (R.indexedExpr display rhs)))
        triples apply = [observe (apply f a b) | f <- operands, a <- operands, b <- operands]
    check "saturated file applications preserve partial applications and reference order"
      (triples (\f a b -> R.fileApplication (R.fileApplication f a) b)) (triples R.fileApplicationPair)
    check "file compilation preserves entry ownership and transitive imports"
      (H.unpack (Crate.entryName fullEntry),reachable (Modules.resolvedCrateReach resolution))
      (H.unpack (Crate.entryName entryId),reachable reach)
    forM_ inputs $ \input -> do
      let owner = Modules.moduleIdentity input
          originals = [bodyView source | m <- modules, let source = Modules.resolvedSource m,
                         Modules.moduleIdentity source == owner]
      check "each supplied module retains its original value expressions" [bodyView input] originals
    unless (H.unpack entry == "") $ do
      check "re-export retains its defining module" [("HeaderLib","value",Modules.roleCode Modules.Value)]
        (concat [es | ("HeaderVia",es,_) <- got])
      check "entry includes its transitive import" True
        ("HeaderLib" `elem` concat [ns | ("Main",ns) <- reachable reach])
  let fresh = D.symbols [("a",False),("b",False),("c",True)]
  let (appended, late) = D.appendSymbols fresh ["selector","dictionary"]
  check "generation appends slots in source order" [3,4] (map V.toInt late)
  check "appending preserves existing slot names and keys" [("a","a"),("b","b"),("c","c")]
    [(H.unpack (D.symbolName appended i),H.unpack (D.symbolKey appended i)) | i <- V.indices (D.symbolNodes fresh)]
  forM_ [-1,3] $ \number -> case D.checkedDeclId fresh number of
    T.Left why -> check "reject out-of-table slot" "declaration slot out of bounds" (H.unpack why)
    T.Right _ -> error "invalid serialized slot admitted"
  let forged = D.BoundValues fresh [D.Bound own T.Nothing (R.Global (V.fromInt 3))]
  case D.resolvedGroups forged [] M.empty M.empty of
    T.Left why -> check "reject global from another slot domain" "declaration slot out of bounds" (H.unpack why)
    T.Right _ -> error "out-of-bounds global admitted"
  case R.namedExpr (D.symbolName fresh) (R.Global external) of
    T.SVar n -> check "the same slot projects the updated spelling" "b" (H.unpack n)
    _ -> error "global projected as another kind of expression"
  let nested = R.AsPattern (fixtureBinder 0 "x") (R.LazyPattern (R.NestedPattern "K"
                 [R.OverloadedStringPattern (T.ScalarString "p") method external]))
      exprTree = R.SharedBind nested (R.Global own)
        (R.Equations [([nested],R.LetRec [(fixtureBinder 0 "x",T.InferRecursive,R.Global own)] (R.Local (fixtureBinder 0 "x")))])
        (R.Global method) (R.Global external)
  let display i = H.literal ("hint-" ++ show (V.toInt i))
      annotated = R.CallSite "lookup" (T.SourceSpan "pkg" "M" "source.hs" 2 3 2 9)
        (R.Equations [([R.OverloadedStringPattern (T.ScalarString "α") method external],
                       R.App (R.Global own) (R.Local (fixtureBinder 0 "x")))])
  case R.indexedExpr display annotated of
    T.SCallSite "lookup" _ (T.SEquations [([T.SIndexedStringPattern _ (T.DeclRef eq eqName)
          (T.DeclRef str strName)],T.SApp (T.SGlobal slot slotName) (T.SLocalUse (T.Binder local hint)))]) -> do
      check "an occurrence in a row without binders retains its lexical slot and diagnostic hint"
        (0,"x") (V.toInt local,H.unpack hint)
      check "projected pattern and value slots preserve their identities"
        (map V.toInt [method,external,own]) (map V.toInt [eq,str,slot])
      check "projected display names come from the supplied name function"
        (map (H.unpack . display) [method,external,own]) (map H.unpack [eqName,strName,slotName])
    _ -> fail "resolved nested expression lost its source or overloaded pattern"
  check "nested, recursive and implicit edges read the actual leaves"
    (map V.toInt [method,external,own,method,external,own,method,external])
    (map V.toInt (R.references exprTree))
  let scope = D.symbols [("Z",False),("B",False),("external",False),("method",True)]
      ix n = case [i | i <- V.indices (D.symbolNodes scope), D.symbolName scope i == n] of
               [i] -> i
               _ -> error "bad fixture symbol"
      bound n ns = D.Bound (ix n) T.Nothing (foldr (R.App . R.Global . ix) (R.Constructor "()") ns)
      values = D.BoundValues scope [bound "Z" ["B","method","external"],bound "B" ["B"]]
      generated = [("0selector",["Z"]),("Cdict",["B"])]
      methods = M.singleton "method" ("0selector",[] :: [H.String])
      scopes = M.singleton "B" ["Cdict"]
      oracle = reference [("Z",["B","0selector"]),("B",["B","Cdict"]),("0selector",["Z"]),("Cdict",["B"])]
  let generatedView = D.generatedTable scope (map D.boundId [bound "Z" [],bound "B" []])
        (map fst generated) ["external","imported_dict"] methods
      slotNumber key = case D.generatedNameId generatedView key of
        T.Just i -> V.toInt i; _ -> error "missing generated table entry"
  check "selector, dictionary and imported support extend source slots" [4,5,6]
    (map slotNumber ["0selector","Cdict","imported_dict"])
  check "method redirects to the generated selector slot" (Just 4)
    (case D.selectorId generatedView (ix "method") of { T.Just i -> Just (V.toInt i); _ -> Nothing })
  check "ordinary declaration has no selector redirection" True
    (case D.selectorId generatedView (ix "Z") of { T.Nothing -> True; _ -> False })
  let abiSymbols = D.symbolsWithKeys [("same","own.key",False),("same","import.key",False)]
      [abiOwn,abiImport] = V.indices (D.symbolNodes abiSymbols)
      abiTable = D.generatedTable abiSymbols [abiOwn] [] ["import.key"] M.empty
  check "imported ABI key reuses the resolver slot despite display collision" (Just (V.toInt abiImport))
    (case D.generatedImportId abiTable "import.key" of T.Just i -> Just (V.toInt i); _ -> Nothing)
  check "no duplicate ABI declaration created" 2 (V.count (D.symbolNodes (D.generatedSymbols abiTable)))
  let splitDomain = D.symbolsWithKeys [("Z","local.Z",False),("B","B",False),("external","external",False),("method","method",True)]
      hiddenImport = D.generatedTable splitDomain [ix "Z"] [] ["Z"] M.empty
  check "local spelling and independent imported contract have separate slots" (Just 4,Just 0)
    (case D.generatedImportId hiddenImport "Z" of T.Just i -> Just (V.toInt i); _ -> Nothing,
     case D.generatedNameId hiddenImport "Z" of T.Just i -> Just (V.toInt i); _ -> Nothing)
  let ca = Modules.Entity "A" "AClass" Modules.Class
      cb = Modules.Entity "B" "BClass" Modules.Class
      ma = Modules.Entity "A" "m" (Modules.Method "AClass")
      mb = Modules.Entity "B" "m" (Modules.Method "BClass")
      resolvedMethods = Modules.resolveNames (Modules.Names (M.fromList Modules.compareEntity
          [(ca,"CA"),(cb,"CB"),(ma,"m"),(mb,"m")]))
      activeClass = D.generatedTable (Modules.bindingSymbols resolvedMethods) [] ["select_m"] []
        (M.singleton "m" ("select_m",["CA"]))
  localMethod <- right (Modules.termId resolvedMethods ma)
  inactiveMethod <- right (Modules.termId resolvedMethods mb)
  check "active class owns its selector" (Just 2) (case D.selectorId activeClass localMethod of
    T.Just i -> Just (V.toInt i); _ -> Nothing)
  check "inactive imported method cannot capture another class's same-spelled selector" True
    (case D.selectorId activeClass inactiveMethod of T.Nothing -> True; _ -> False)
  let collisions = D.symbols [("method",False),("method",True)]
      [local,importedMethod] = V.indices (D.symbolNodes collisions)
      redirects = D.generatedTable collisions [local] ["selector"] [] (M.singleton "method" ("selector",[] :: [H.String]))
  check "same-spelling local does not redirect to imported selector" True
    (case D.selectorId redirects local of { T.Nothing -> True; _ -> False })
  check "imported method retains its own selector edge" (Just 2)
    (case D.selectorId redirects importedMethod of { T.Just i -> Just (V.toInt i); _ -> Nothing })
  groups <- right (D.resolvedGroups values generated methods scopes)
  check "late selector and dictionary retain lexical DFS order" oracle (map (map H.unpack) (D.groupSpellings groups))
  let support = [("0selector",T.Nothing,T.SVar "Z"),("Cdict",T.Nothing,T.SVar "B")]
  mixed <- right (Source.indexedPlan values support methods scopes)
  case mixed of
    T.Nothing -> pure ()
    _ -> error "compatibility indexedPlan unexpectedly admitted an unowned mixed generated/source SCC"
  plan <- right (Source.indexedPlan (D.BoundValues scope [bound "Z" ["B"],bound "B" ["Z"]]) [] M.empty M.empty)
  case plan of
    T.Just (Source.IndexedPlan symbols table ids [] [members]) -> do
      check "plan source order" ["Z","B"] (map (H.unpack . D.symbolName symbols) ids)
      check "plan SCC lexical order" ["B","Z"] (map (H.unpack . D.symbolName symbols . fst) members)
      let rows = map (Source.namedBinding symbols table . fst) members
      check "selected rows retain original ordinals" [(1,"B"),(0,"Z")]
        [(ordinal,H.unpack n) | (ordinal,(n,_,_)) <- rows]
    _ -> error "resolved query plan lost its indexed rows"

typedClassChecks = do
  let slots = D.symbolsWithKeys [("same","foreign.same",False),("same","own.same",False),("use","own.use",False)]
      [foreignId,own,use] = V.indices (D.symbolNodes slots)
      term = R.Lam (fixtureBinder 0 "same") T.Nothing (R.Let (fixtureBinder 1 "unused") (R.Global foreignId) (R.Global own))
      members = D.BoundValues slots [D.Bound own T.Nothing (R.IntLit 1),D.Bound use T.Nothing term]
      scope = D.indexedScopes slots [(own,memptyMask),(use,memptyMask)]
      memptyMask = I.empty
  body <- case Surface.bindIndexed members (T.SConstructor "()") of
    T.Left reason -> error (H.unpack reason); T.Right value -> pure value
  let rhsRefs = D.expressionGlobalIds body
  check "only the imported slot is free after the local declaration is bound" [0] (map V.toInt rhsRefs)
  result <- case Classes.lowerSeparateClassesAndSlots (M.singleton "foreign.same" (T.SCon "Int" [])) [] scope []
                 (T.SClassProgram [] [] [] body) of
    T.Left reason -> error (H.unpack reason); T.Right out -> pure out
  case result of
    ((T.SProgram [] (T.SDeclScope [parameter] (T.SLetRec [_] lowered)),_),T.Just generated) -> do
      check "external signature uses its original resolved slot" 0 (V.toInt parameter)
      check "class-free lowering keeps the imported slot despite lexical shadowing" [0] (map V.toInt (D.expressionGlobalIds lowered))
      check "external ABI admission keeps the declaration count" 3 (V.count (D.symbolNodes (D.generatedSymbols generated)))
    _ -> error "typed external wrapper disappeared"
  let methods = D.symbols [("method",True),("root",False)]
      [methodId,sourceId] = V.indices (D.symbolNodes methods)
      root = D.BoundValues methods [D.Bound sourceId T.Nothing (R.Global methodId)]
      klass = T.SClassDecl "C" [("a",T.Star)] [] [("method",T.SArrow (T.STVar "a") (T.STVar "a"))]
      instanceDecl = T.SInstanceDecl [] [] "C" [T.SCon "Int" []] [("method",T.SLam "x" T.Nothing (T.SVar "x"))]
      rootScopes = D.indexedScopes methods [(sourceId,I.singleton 0)]
  rootBody <- case Surface.bindIndexed root (T.SConstructor "()") of
    T.Left reason -> error (H.unpack reason); T.Right value -> pure value
  out <- case Classes.lowerSeparateClassesAndSlots M.empty ["dictionary"] rootScopes [I.singleton 0]
                (T.SClassProgram [] [klass] [instanceDecl] rootBody) of
    T.Left reason -> error (H.unpack reason); T.Right value -> pure value
  case out of
    ((T.SProgram _ (T.SDeclScope support (T.SLetRec _ lowered)),_),T.Just table) -> do
      check "generated selector and dictionary slots are the bound slots" [2,3] (map V.toInt support)
      let refs = D.expressionGlobalIds lowered
      check "lowered method occurrence selects its generated slot" True (2 `elem` map V.toInt refs)
      check "original method marker is not a runtime binding" False (V.toInt methodId `elem` map V.toInt refs)
      check "class candidate identity" (Just 3) (case D.generatedNameId table "dictionary" of
        T.Just i -> Just (V.toInt i); _ -> Nothing)
    _ -> error "class generation did not label support owners"
  do
    let fileRefs expression = [(case r of
          T.LexicalRef n -> (False,0,H.unpack n)
          T.DeclRef i n -> (True,V.toInt i,H.unpack n)) | r <- expression]
        lexicalGroup = T.SLet "+" (T.SVar "$MLF.Infix.+") (T.SApp (T.SVar "$MLF.Infix.+")
          (T.SDeclScope [own] (T.SLet "same" (T.SGlobal own "rhs")
            (T.SApp (T.SGlobal own "hidden") (T.SApp (T.SVar "same") (T.SGlobal foreignId "+"))))))
    forM_ [False,True] $ \inventory -> do
      check "parsed lexical observation preserves every raw slot, hint and occurrence in order"
        (fileRefs (D.valueOccurrences True inventory lexicalGroup))
        (fileRefs (D.fileValueOccurrences inventory lexicalGroup))
  let copied = T.SDeclScope [own] (T.SLet "same" (T.SGlobal own "outer") (T.SApp
        (T.SGlobal own "inner") (T.SApp (T.SVar "same") (T.SGlobal foreignId "same"))))
  check "copied helper hides its own slot only in its body" [1,0] (map V.toInt (D.expressionGlobalIds copied))
  check "scope with typed binder leaves a lexical reference free" ["same"] (map H.unpack (D.expressionNamedReads copied))
  check "prepared syntax also inventories the owned slot and enclosed occurrence"
    [1,1,1,0] [V.toInt i | T.DeclRef i _ <- D.querySyntaxRefs copied]
  do
    let a = V.fromInt 9
        b = V.fromInt 3
        candidate = D.occurrenceGlobalIds (D.fileValueOccurrences False)
        mk i n rhs = (i,(n,T.Nothing,rhs))
        body = T.SDeclScope [a] (T.SLet "same" (T.SGlobal b "same")
          (T.SApp (T.SGlobal a "hidden") (T.SWantedRefs "D"
            [(T.GivenEvidence,T.LexicalRef "same"),(T.GivenEvidence,T.DeclRef b "again")])))
        rows = [mk a "b" body,mk b "a" (T.SLet "b" (T.SConstructor "K") (T.SGlobal a "b"))]
        components result = case result of
          T.Left why -> error (H.unpack why)
          T.Right parts -> [[(V.toInt i,cyclic) | (i,cyclic) <- part] | part <- parts]
    check "file SCC occurrence projection drops lexical and bound slots and retains repeated candidates"
      [3,3] (map V.toInt (candidate body))
    check "file SCC groups use declaration identities through same-spelled lexical bindings"
      [[(3,False),(9,False)]] (components (Surface.indexedMemberComponentsWith candidate rows))
    check "independent ordered SCC reconstruction on file and ordinary inputs"
      (components (Surface.indexedMemberComponents rows)) (components (Surface.indexedMemberComponentsWith candidate rows))
  let annotation = T.SAnnotation [] (T.SQualified [T.SPredicate "C" [T.SCon "Inner" []]] (T.SCon "Body" []))
      bodyWithType = T.SChecked (T.SCon "Head" []) (T.SSignature (T.SApp (T.SGlobal own "outer") (T.SConstructor "K")) annotation)
      observed = D.observeSyntax True True bodyWithType
  check "checked and annotated terms retain references and ordered type, constructor and class fields"
    ([V.toInt own],["Head","Inner","Body"],["K"],["C"])
    ([V.toInt i | T.DeclRef i _ <- D.valueOccurrences True True bodyWithType],
     map H.unpack (D.typeNames observed),map H.unpack (D.constructorNames observed),map H.unpack (D.classNames observed))
  let brokenType = T.SAnnotation [] (T.SArrow (error "annotation domain") (error "annotation codomain"))
      incomplete = T.SApp (T.SSignature (T.SVar "x") brokenType) (error "following expression")
      firstFault refs = do
        outcome <- try (evaluate (null refs)) :: IO (Either ErrorCall Bool)
        case outcome of
          Left err -> pure (takeWhile (/= '\n') (displayException err))
          Right _ -> fail "incomplete application produced a reference list"
  expectedFault <- firstFault (D.valueRefs (D.observeSyntax False False incomplete))
  collectedFault <- firstFault (D.valueOccurrences False False incomplete)
  check "observing an incomplete application preserves the first source diagnostic"
    expectedFault collectedFault
  do
    let typedSccReads = D.occurrenceGlobalIds D.fileDeclarationOccurrences
        typedBody = T.SDeclScope [own] (T.SLet "owner" (T.SGlobal own "rhs")
          (T.SApp (T.SGlobal own "hidden") (T.SApp (T.SVar "lexical-only")
            (T.SWantedRefs "D" [(T.GivenEvidence,T.DeclRef foreignId "first"),
              (T.InstanceEvidence,T.DeclRef foreignId "second")]))))
    check "ID-only SCC and protection reads retain the unmasked RHS and both candidate slots"
      [V.toInt own,V.toInt foreignId,V.toInt foreignId] (map V.toInt (typedSccReads typedBody))
    check "reference-table and contract reads retain the lexical-only import"
      ["lexical-only"] [H.unpack n | T.LexicalRef n <- D.fileValueOccurrences False typedBody]
  let factsBase = D.symbolsWithKeys [("same","A.same",False),("same","B.same",False),
                                     ("method","C.method",True),("root","Root.root",False)]
      [qualified,plain,_,owner] = V.indices (D.symbolNodes factsBase)
      factsScope = D.indexedScopes factsBase [(owner,I.empty)]
      scheme h = if V.toInt h == V.toInt qualified then T.Just (["C"],True)
                 else if V.toInt h == V.toInt plain then T.Just ([],False) else T.Nothing
      rootResult used = Classes.withClassScopes M.empty [] factsScope [] (T.SClassProgram [] [klass] [] (T.SConstructor "()")) $ \inv ->
        Classes.lowerUnsignedRootAt (\_ _ _ _ -> []) (T.Just owner) (Classes.withCheckedClassContracts scheme inv)
          M.empty M.empty "root" (T.SGlobal used "same")
      rootContract used = case rootResult used of
        T.Right (Classes.SourceRootLowering body labels _ protected) -> (map (\(_,c,_) -> H.unpack c) labels,protected)
        T.Left reason -> error (H.unpack reason)
  check "qualified predecessor read by slot despite identical display" (["C"],True) (rootContract qualified)
  check "ordinary predecessor does not inherit its same-spelled peer's scheme" ([],False) (rootContract plain)
  do
    let protectionTable = D.GeneratedTable factsBase [] M.empty M.empty (V.fromList
          [T.Nothing,T.Nothing,T.Just (qualified,[]),T.Nothing])
        protectionScope = D.withScopeContext
          (T.Just (D.ClassContext protectionTable True scheme)) factsScope
        protectionBodies =
          [T.SGlobal qualified "same",T.SGlobal plain "same",T.SGlobal (V.fromInt 2) "selector",
           T.SDeclScope [qualified] (T.SLet "same" (T.SIntLit 1) (T.SGlobal qualified "hidden")),
           T.SLet "same" (T.SIntLit 2) (T.SGlobal qualified "same"),T.SVar "$MLF.Stack.callStack"]
    forM_ (zip protectionBodies [True,False,True,False,True,True]) $ \(expression,expected) -> do
      check "file-owned protection honors the exact slot, selector target, lexical and declaration scopes"
        expected (Classes.protectedReading (D.fileValueOccurrences False) protectionScope M.empty M.empty expression)
  let infer slot = Inference.compileOpenGroupIndexed "answer" [(foreignId,"external",T.XCon "Int" [])] []
        [(use,("answer",T.Nothing,T.SLet "external" (T.SBoolLit True) (T.SGlobal slot "external")))]
  case infer foreignId of
    T.Right fragment -> case Open.bindings fragment of
      [(_,T.XCon n [])] -> check "raw group global import survives local shadow" "Int" (H.unpack n)
      _ -> error "unexpected raw group export type"
    T.Left reason -> error (H.unpack reason)
  let externalType = T.XCon "Int" []
      typedUnit = Inference.compileLoweredGroupIndexed (const "") "answer" [(foreignId,"external",externalType)] []
        [(use,("answer",T.Nothing,T.SGlobal foreignId "different-display"))]
      namedUnit = Inference.compileLoweredGroupUsing (const "") "answer" [CQ.dependencyInterface [("external",externalType)]] []
        [("answer",T.Nothing,T.SVar "external")]
  case (typedUnit,namedUnit) of
    (T.Right t,T.Right n) -> check "unit and named lowering emit identical xMLF"
      (H.unpack (Pretty.prettyTerm (Separate.objectTerm n))) (H.unpack (Pretty.prettyTerm (Separate.objectTerm t)))
    (T.Left reason,_) -> error (H.unpack reason)
    (_,T.Left reason) -> error (H.unpack reason)
  case infer own of
    T.Left _ -> pure (); _ -> error "missing declaration slot was captured by a lexical name"

-- The reference propagates named flags to convergence, independently of
-- reverse edges and the candidate's work queue.

signedLocalChecks = do
  let a = T.STVar "a"; b = T.STVar "b"; c = T.STVar "c"
      ar = T.SArrow; lam ns rhs = foldr (\n -> T.SLam n T.Nothing) rhs ns
      body = lam ["f","g","x"] (T.SApp (T.SVar "f") (T.SApp (T.SVar "g") (T.SVar "x")))
      binder i hint = T.Binder (V.fromInt i) hint
      readSlot i = T.SLocalUse (binder i "use-hint")
      typedBody = foldr (\slot -> T.SLocalLambda slot T.Nothing)
        (T.SApp (readSlot 0) (T.SApp (readSlot 1) (readSlot 2)))
        [binder 0 "f",binder 1 "g",binder 2 "x"]
      arrow = ar (ar b c) (ar (ar a b) (ar a c))
      signature ns = foldr (\n -> T.SForall T.Flexible n T.SBottom) arrow ns
      members ty term = [(V.fromInt 23, ("entry", T.Just (T.SAnnotation [] ty), T.SChecked ty term))]
      checked (T.Right v) = pure v
      checked (T.Left e) = fail (H.unpack e)
      int = T.XCon "Int" []
      plus offset = let n = T.XName 200 "n" in T.XAbs n int
                      (T.XApp (T.XApp (T.XPrimitive T.PAddInt []) (T.XVarTerm n)) (T.XIntTerm offset))
  forM_ [["a","b","c"],["c","b","a"]] $ \ns -> do
    let m = members (signature ns) body
    (extern, lowered) <- checked (Inference.prepareIndexedGroup [] [] m)
    prior <- checked (Inference.finishOpenGroup extern (map snd m) lowered)
    direct <- checked (Inference.signedLocalGroup [] m lowered)
    let typedMembers = members (signature ns) typedBody
    (_, typedLowered) <- checked (Inference.prepareIndexedGroup [] [] typedMembers)
    typedDirect <- checked (Inference.signedLocalGroup [] typedMembers typedLowered)
    check "quantified local specialization retains lexical IDs and the checked proof"
      (H.unpack (Open.fingerprint direct)) (H.unpack (Open.fingerprint typedDirect))
    routed <- checked (Inference.compileOpenGroupIndexed "case" [] [] m)
    check "quantified local scheme uses direct path" (H.unpack (Open.fingerprint direct)) (H.unpack (Open.fingerprint routed))
    let [(_, original)] = Open.bindings prior
    forM_ [routed,prior] $ \fragment -> case Open.body fragment of
      T.XLet name impl _ -> do
        let [(_,actual)] = Open.bindings fragment
            use = foldl (\term t -> T.XTypeApp term (X.typeApplication t)) (T.XVarTerm name) [int,int,int]
            program = T.XLet name impl (foldl T.XApp use [plus 2, plus 3, T.XIntTerm 7])
        check "quantified local scheme preserves canonical binder order" True (XT.alphaEq original actual)
        _ <- checked (Independent.checkClosed program)
        value <- checked (Runtime.integer (Runtime.evaluate (Open.dataEnvironment (Open.context fragment)) (Runtime.REnv M.empty) (X.erase program)))
        check "quantified local composition" 12 value
      _ -> fail "expected nonrecursive local function"
  let unused = members (T.SForall T.Flexible "unused" T.SBottom (signature ["a","b","c"])) body
  (ctx, lowered) <- checked (Inference.prepareIndexedGroup [] [] unused)
  case Inference.signedLocalGroup [] unused lowered of
    T.Left _ -> pure ()
    _ -> fail "unused explicit quantifier took the direct path"
  prior <- checked (Inference.finishOpenGroup ctx (map snd unused) lowered)
  current <- checked (Inference.compileOpenGroupIndexed "case" [] [] unused)
  let [(_,t)] = Open.bindings prior; [(_,u)] = Open.bindings current
  check "unused local quantifier falls back to the graph scheme" True (XT.alphaEq t u)

-- Compare the routed program with ordinary graph inference. The outer
-- argument and the selected field share a spelling, and the other field fails
-- if evaluation demands it.
signedDataChecks = do
  let a = T.STVar "a"
      pair = T.SCon "Pair" [a]
      ds = [T.DataDecl "Pair" ["a"] [T.ConstructorDecl "P" [T.Parameter "a", T.Parameter "a"]]]
      rows from to rhs =
        let sig = T.SForall T.Flexible "a" T.SBottom (T.SArrow from to)
        in [(V.fromInt 27, ("f", T.Just (T.SAnnotation [] sig), T.SChecked sig (T.SLam "x" T.Nothing rhs)))]
      make = T.SApp (T.SApp (T.SConstructor "P") (T.SVar "x")) (T.SVar "x")
      field first second = T.SCase (T.SVar "x")
        [T.SAlternative (T.SConstructorPattern "P" [T.Just first, T.Just second]) (T.SVar "x")]
      int = T.XCon "Int" []
      panicField = T.XApp (T.XPrimitive T.PPanic [int]) (T.XStringTerm "unused field")
      applied value arg = T.XApp (T.XTypeApp value (X.typeApplication int)) arg
      packed = T.XApp (T.XApp (T.XConstructor "P" [int]) panicField) (T.XIntTerm 37)
      checked (T.Right value) = pure value
      checked (T.Left message) = fail (H.unpack message)
  forM_ [(rows a pair make, False), (rows pair a (field "ignored" "x"), True)] $ \(members, projection) -> do
    (externals, lowered) <- checked (Inference.prepareIndexedGroup [] ds members)
    direct <- checked (Inference.signedDataGroup [] members lowered)
    routed <- checked (Inference.compileOpenGroupIndexed "scope" [] ds members)
    ordinary <- checked (Inference.finishOpenGroup externals (map snd members) lowered)
    check "signed data route" (H.unpack (Open.fingerprint direct)) (H.unpack (Open.fingerprint routed))
    let [(_, referenceTy)] = Open.bindings ordinary
    forM_ [routed, ordinary] $ \fragment -> do
      let [(owner, ty)] = Open.bindings fragment
          env = Open.context fragment
      check "signed data export" True (H.unpack (X.nameHint owner) == "f" && XT.alphaEq ty referenceTy)
      _ <- checked (Independent.checkClosed (Open.closedTerm fragment))
      case Open.body fragment of
        T.XLet n impl _ -> do
          let use = applied (T.XVarTerm n) (if projection then packed else panicField)
              term = T.XWithData (Open.declarations env) (T.XLet n impl use)
          _ <- checked (Independent.checkClosed term)
          result <- checked (Runtime.evaluate (Open.dataEnvironment env) (Runtime.REnv M.empty) (X.erase term))
          case (projection, result) of
            (True, Runtime.RInteger value) -> check "select the shadowing field" 37 value
            (False, Runtime.RConstructor name values) -> check "lazy signed constructor" ("P", 2) (H.unpack name, length values)
            _ -> fail "unexpected signed data result"
        _ -> fail "expected a nonrecursive signed data binding"
  -- The graph solver drops an unused quantifier, including shadowed ones.
  -- Preserve the exact exported scheme when this declaration falls back.
  let two = T.SForall T.Flexible "a" T.SBottom
            (T.SForall T.Flexible "unused" T.SBottom (T.SArrow a pair))
      unused = [(V.fromInt 28, ("f", T.Just (T.SAnnotation [] two), T.SChecked two (T.SLam "x" T.Nothing make)))]
  (scope, core) <- checked (Inference.prepareIndexedGroup [] ds unused)
  case Inference.signedDataGroup [] unused core of
    T.Left _ -> pure ()
    T.Right _ -> fail "direct route retained an unused quantifier"
  viaGraph <- checked (Inference.finishOpenGroup scope (map snd unused) core)
  viaPublic <- checked (Inference.compileOpenGroupIndexed "scope" [] ds unused)
  let [(_, expected)] = Open.bindings viaGraph
      [(_, actual)] = Open.bindings viaPublic
  check "unused signed quantifier follows source inference" True (XT.alphaEq expected actual)
  let duplicates = rows pair a (field "x" "x")
  (externals, lowered) <- checked (Inference.prepareIndexedGroup [] ds duplicates)
  case (Inference.compileOpenGroupIndexed "scope" [] ds duplicates,
        Inference.finishOpenGroup externals (map snd duplicates) lowered) of
    (T.Left actual, T.Left reference) -> check "duplicate signed field diagnostic" (H.unpack reference) (H.unpack actual)
    _ -> fail "duplicate signed fields must fail"

-- The outer type variable and the local identity's binder share a
-- spelling. The two fields are used at different instantiations.
polymorphicConstructorChecks = do
  let q name ty = T.SForall T.Flexible name T.SBottom ty
      a = T.STVar "a"
      b = T.STVar "b"
      e = T.STVar "e"
      ar = T.SArrow
      arg = T.Parameter
      field name = T.Quantified name T.Star
      ds = [T.DataDecl "Ops" ["e"] [T.ConstructorDecl "MkOps"
               [ field "a" (T.Function (arg "e") (T.Function (arg "a") (arg "e")))
               , field "b" (T.Function (arg "b") (arg "b")) ]]]
      hint slot = fixtureBinder slot "value"
      var i = T.SLocalUse (hint i)
      lam i = T.SLocalLambda (hint i) T.Nothing
      identity = q "e" (ar e e)
      helper = T.SSignature (T.SChecked identity (lam 0 (var 0))) (T.SAnnotation [] identity)
      keep = q "a" (ar e (ar a e))
      apply slot which = T.SChecked keep (T.SGivenScope [] (T.SDeclScope [V.fromInt 33]
        (T.SLet "helper" helper (lam 1 (lam 2 (T.SApp (T.SGlobal (V.fromInt slot) "helper") (var which)))))))
      second = T.SChecked (q "b" (ar b b)) (lam 3 (var 3))
      op = q "e" (T.SCon "Ops" [e])
      fields first lastField = [(V.fromInt 23, ("ops", T.Just (T.SAnnotation [] op),
        T.SChecked op (T.SApp (T.SApp (T.SConstructor "MkOps") first) lastField)))]
      member use = fields use second
      checked (T.Right x) = pure x
      checked (T.Left err) = fail (H.unpack err)
      source = member (apply 33 1)
  (externals, lowered) <- checked (Inference.prepareIndexedGroup [] ds source)
  direct <- checked (Inference.groundIndexedIn T.Nothing [] source lowered)
  routed <- checked (Inference.compileOpenGroupIndexed "ops" [] ds source)
  prior <- checked (Inference.finishOpenGroup externals (map snd source) lowered)
  check "polymorphic field route" (H.unpack (Open.fingerprint direct)) (H.unpack (Open.fingerprint routed))
  check "checked constructor and parameter coercions survive erasure" True
    (Core.alphaEqCore (X.erase (Open.body prior)) (X.erase (Open.body routed)))
  forM_ [prior,routed] $ \fragment -> do
    let [(_,actual)] = Open.bindings fragment
        v = T.XTyVar 94
        expected = T.XForall v T.XBot (T.XCon "Ops" [T.XVar v])
    check "polymorphic field export" True (XT.alphaEq expected actual)
    case Open.body fragment of
      T.XLet owner impl _ -> do
        let env = Open.context fragment
            int = T.XCon "Int" []
            bool = T.XCon "Bool" []
            keepName = T.XName 200 "keep"
            idName = T.XName 201 "id"
            at n ty = T.XTypeApp (T.XVarTerm n) (X.typeApplication ty)
            value = T.XApp (at idName int) (T.XIntTerm 37)
            use = T.XApp (T.XApp (at keepName bool) value) (T.XBoolTerm False)
            arm = T.XAlternative (T.XConstructorPattern "MkOps" [T.Just keepName,T.Just idName]) use
            term = T.XWithData (Open.declarations env) (T.XLet owner impl (T.XCase (at owner int) int [arm]))
        _ <- checked (Independent.checkClosed term)
        actualValue <- checked (Runtime.evaluate (Open.dataEnvironment env) (Runtime.REnv M.empty) (X.erase term))
        case actualValue of
          Runtime.RInteger n -> check "polymorphic fields preserve shadowed type variables" 37 n
          _ -> fail "unexpected polymorphic constructor result"
      _ -> fail "expected a nonrecursive constructor"
  let keepFirst = lam 1 (lam 2 (var 1))
      withHelper slot rhs = T.SChecked keep (T.SDeclScope [V.fromInt slot] (T.SLet "helper" rhs keepFirst))
      invalidLambda = T.SChecked keep (T.SDeclScope [V.fromInt (-1)]
        (T.SLam "x" T.Nothing (lam 2 (T.SGlobal (V.fromInt (-1)) "x"))))
  forM_ [apply 33 2,apply 34 1,withHelper (-1) helper,invalidLambda] $ \bad -> do
    let input = member bad
    (external, original) <- checked (Inference.prepareIndexedGroup [] ds input)
    case Inference.groundIndexedIn T.Nothing [] input original of
      T.Left _ -> pure ()
      T.Right _ -> fail "admitted ill-typed field or undeclared helper slot"
    case (Inference.compileOpenGroupIndexed "ops" [] ds input,
          Inference.finishOpenGroup external (map snd input) original) of
      (T.Left x,T.Left y) -> check "invalid field preserves graph diagnostics" (H.unpack y) (H.unpack x)
      _ -> fail "invalid field accepted by graph reference or routed inference"
  -- A valid field cannot justify skipping validation of its enclosing
  -- slots. The imported binding need not be used by the declaration.
  let badSlot = V.fromInt (-1)
      invalidRoot = map (\(_,row) -> (badSlot,row)) source
      invalidImport = [(badSlot,"unused",T.XCon "Int" [])]
  forM_ [([],invalidRoot),(invalidImport,source)] $ \(parameters,input) -> do
    (external,original) <- checked (Inference.prepareIndexedGroup parameters ds input)
    case (Inference.compileOpenGroupIndexed "ops" parameters ds input,
          Inference.finishOpenGroup external (map snd input) original) of
      (T.Left x,T.Left y) -> check "invalid enclosing slot preserves graph diagnostics" (H.unpack y) (H.unpack x)
      _ -> fail "accepted invalid enclosing declaration or import slot"
  -- A nested check and a bare monomorphic lambda both need their
  -- original coercions. The ground checker cannot discard these.
  let repeated = T.SSignature (T.SChecked identity (T.SChecked identity (lam 0 (var 0)))) (T.SAnnotation [] identity)
      mixed = [T.DataDecl "Ops" ["e"] [T.ConstructorDecl "MkOps"
                [ field "a" (T.Function (arg "e") (T.Function (arg "a") (arg "e")))
                , T.Function (arg "e") (arg "e") ]]]
      repeatRoot (slot,(name,annotation,rhs)) = (slot,(name,annotation,T.SChecked op rhs))
      cases = [(ds, member (withHelper 33 repeated)), (ds, map repeatRoot source),
               (mixed, fields (apply 33 1) (lam 3 (var 3)))]
  forM_ cases $ \(datatypes,input) -> do
    (external,original) <- checked (Inference.prepareIndexedGroup [] datatypes input)
    reference <- checked (Inference.finishOpenGroup external (map snd input) original)
    actual <- checked (Inference.compileOpenGroupIndexed "ops" [] datatypes input)
    check "preserve checked field boundaries" True
      (Core.alphaEqCore (X.erase (Open.body reference)) (X.erase (Open.body actual)))
  -- Audit-Frontend-1 representation & coercion probes: nested annotations,
  -- unannotated scalar inner lambdas, generalized local lets, and scalar
  -- panic cases must fall back so erased Core RuntimeReps and coercions match
  -- the graph elaborator; clean pointer-rep inner lambdas, monomorphic lets,
  -- and long signed helper chains must stay on the direct path.
  let sInt = T.SCon "Int" []
      sDouble = T.SCon "Double" []
      typed t = T.SAnnotation [] t
      ident v = q v (ar (T.STVar v) (T.STVar v))
      sameBinder i = T.Binder (V.fromInt i) "same"
      sLam i = T.SLocalLambda (sameBinder i) T.Nothing
      sUse i = T.SLocalUse (sameBinder i)
      sLet i = T.SLocalLet (sameBinder i)
      sGlobal i = T.SGlobal (V.fromInt i) "same"
      sHelper i h r = T.SDeclScope [V.fromInt i] (T.SLet "same" h r)
      sSig t x = T.SSignature x (typed t)
      sAs t x = sSig t (T.SChecked t x)
      sAnn t x = T.SAnn x (typed t)
      sOne = T.SIntLit 1
      sBase = sLam 1 (sUse 1)
      sTypedLam t = T.SLocalLambda (sameBinder 2) (T.Just (typed t)) (sUse 1)
      panicExpr = T.SApp (T.SPrimitive T.PPanic) (T.SStringLit "do not force")
      addZero x = T.SApp (T.SApp (T.SPrimitive T.PAddInt) x) (T.SIntLit 0)
      scalarPanicCase = T.SCase (T.SBoolLit True)
        [ T.SAlternative (T.SBoolPattern True) panicExpr
        , T.SAlternative (T.SBoolPattern False) panicExpr ]
      dsSingle = [T.DataDecl "D" [] [T.ConstructorDecl "Mk" [field "a" (T.Function (arg "a") (arg "a"))]]]
      dCon = T.SCon "D" []
      mkSingle expr = [(V.fromInt 21, ("root", T.Just (typed dCon),
        T.SChecked dCon (T.SApp (T.SConstructor "Mk") (T.SChecked (ident "a") expr))))]
      traceProbes =
        [ ("plain", True, sBase)
        , ("let-rhs-double", False, sLet 3 (sAnn sDouble (T.SDoubleLit 1.5)) sBase)
        , ("let-rhs-double-use", False, sLet 3 (sAnn sDouble (T.SDoubleLit 1.5)) (sLam 1 (T.SApp (sLam 2 (sUse 1)) (sUse 3))))
        , ("arg-double", False, sLam 1 (T.SApp (sLam 2 (sUse 1)) (T.SDoubleLit 1.5)))
        , ("helper-unused", True, sHelper 33 (sAs (ar sInt sInt) (sLam 4 (sUse 4))) sBase)
        , ("helper-ann2", False, sHelper 33 (sAs (ar sInt sInt) (sLam 4 (sAnn sInt (sUse 4)))) sBase)
        , ("nested-typed", False, sLam 1 (T.SApp (sTypedLam sDouble) (T.SDoubleLit 1.5)))
        , ("let-rhs-ann", False, sLet 3 (sAnn sInt sOne) sBase)
        , ("let-rhs-checked", False, sLet 3 (T.SChecked sInt sOne) sBase)
        , ("let-rhs-signature", False, sLet 3 (sSig sInt sOne) sBase)
        , ("arg-ann", False, sLam 1 (T.SApp (sLam 2 (sUse 1)) (sAnn sInt sOne)))
        , ("arg-checked", False, sLam 1 (T.SApp (sLam 2 (sUse 1)) (T.SChecked sInt sOne)))
        , ("arg-unchecked", False, sLam 1 (T.SApp (sLam 2 (sUse 1)) sOne))
        , ("arg-lambda-ann", False, sLam 1 (T.SApp (sTypedLam sInt) sOne))
        , ("helper-ann", False, sHelper 33 (sAs (ident "b") (sLam 0 (T.SApp (sLam 2 (sUse 0)) (sAnn sInt sOne)))) sBase)
        , ("helper-checked", False, sHelper 33 (sAs (ar sInt sInt) (T.SChecked (ar sInt sInt) (T.SChecked (ar sInt sInt) sBase))) sBase)
        , ("bind-rhs-ann", False, sLam 1 (sLet 3 (sAnn sInt sOne) (T.SApp (sLam 2 (sUse 1)) (sUse 3))))
        , ("bind-rhs-use", False, sLam 1 (sLet 3 sOne (T.SApp (sLam 2 (sUse 1)) (sUse 3))))
        , ("lambda-local-let", True, sLam 1 (sLet 3 sOne (sUse 1)))
        , ("lambda-let", True, sLam 1 (T.SLet "y" sOne (sUse 1)))
        , ("right-scoped", True, sHelper 21 (sAs (ident "b") sBase) (sLam 1 (T.SApp (sGlobal 21) (sUse 1))))
        , ("single-use-poly-let", False, sLam 1 (sLet 3 (sLam 2 (sUse 1)) (T.SApp (sUse 3) sOne)))
        , ("scalar-case-panic", False, sLam 1 (sLet 3 (addZero scalarPanicCase) (sUse 1)))
        , ("unused-panic-let", True, sLam 1 (sLet 3 (addZero panicExpr) (sUse 1)))
        ]
  forM_ traceProbes $ \(label, expectDirect, expr) -> do
    let input = mkSingle expr
    (ext, low) <- checked (Inference.prepareIndexedGroup [] dsSingle input)
    let isDirect = case Inference.groundIndexedIn T.Nothing [] input low of T.Right _ -> True; T.Left _ -> False
    check ("trace direct route " ++ label) expectDirect isDirect
    actual <- checked (Inference.compileOpenGroupIndexed "root" [] dsSingle input)
    reference <- checked (Inference.finishOpenGroup ext (map snd input) low)
    case (Open.bindings actual, Open.bindings reference) of
      ([(_, a1)], [(_, a2)]) -> check ("trace export " ++ label) True (XT.alphaEq a1 a2)
      _ -> fail ("unexpected bindings for " ++ label)
    check ("trace erased Core " ++ label) True
      (Core.alphaEqCore (X.erase (Open.body reference)) (X.erase (Open.body actual)))
    _ <- checked (Independent.checkClosed (T.XWithData (Open.declarations (Open.context actual)) (Open.body actual)))
    case Open.body actual of
      T.XLet owner impl _ -> do
        let env = Open.context actual
            xInt = T.XCon "Int" []
            fnName = T.XName 300 "fn"
            call = T.XApp (T.XTypeApp (T.XVarTerm fnName) (X.typeApplication xInt)) (T.XIntTerm 37)
            arm = T.XAlternative (T.XConstructorPattern "Mk" [T.Just fnName]) call
            term = T.XWithData (Open.declarations env) (T.XLet owner impl (T.XCase (T.XVarTerm owner) xInt [arm]))
        _ <- checked (Independent.checkClosed term)
        val <- checked (Runtime.evaluate (Open.dataEnvironment env) (Runtime.REnv M.empty) (X.erase term))
        case val of
          Runtime.RInteger n -> check ("trace evaluate " ++ label) 37 n
          _ -> fail ("unexpected runtime result for " ++ label)
      _ -> fail ("expected XLet for " ++ label)
  -- Functor-style inner pointer-rep lambda (as in Std/Regex/Cell instances)
  -- must take the direct path and match the graph path's erased Core.
  let dsCell =
        [ T.DataDecl "Cell" ["a"]
            [ T.ConstructorDecl "Empty" []
            , T.ConstructorDecl "Filled" [arg "a"] ]
        , T.DataDecl "FunctorCell" []
            [ T.ConstructorDecl "MkFunctorCell"
                [ field "a" (field "b"
                    (T.Function (T.Function (arg "a") (arg "b"))
                      (T.Function (T.Applied "Cell" [arg "a"]) (T.Applied "Cell" [arg "b"])))) ] ]
        ]
      vA = T.XTyVar 10
      vB = T.XTyVar 11
      xCell t = T.XCon "Cell" [t]
      chainScheme =
        T.XForall vA T.XBot
          (T.XForall vB T.XBot
            (T.XArrow (xCell (T.XVar vA))
              (T.XArrow (T.XArrow (T.XVar vA) (xCell (T.XVar vB))) (xCell (T.XVar vB)))))
      chainImports = [(V.fromInt 5, "chain", chainScheme)]
      fmapSig = q "a" (q "b" (ar (ar a b) (ar (T.SCon "Cell" [a]) (T.SCon "Cell" [b]))))
      fcCon = T.SCon "FunctorCell" []
      fmapBody =
        sLam 1 (sLam 2
          (T.SApp (T.SApp (T.SGlobal (V.fromInt 5) "chain") (sUse 2))
            (sLam 3 (T.SApp (T.SConstructor "Filled") (T.SApp (sUse 1) (sUse 3))))))
      functorInput = [(V.fromInt 21, ("dictFunctor", T.Just (typed fcCon),
        T.SChecked fcCon (T.SApp (T.SConstructor "MkFunctorCell") (T.SChecked fmapSig fmapBody))))]
  (fExt, fLow) <- checked (Inference.prepareIndexedGroup chainImports dsCell functorInput)
  fDirect <- checked (Inference.groundIndexedIn T.Nothing chainImports functorInput fLow)
  fRouted <- checked (Inference.compileOpenGroupIndexed "dictFunctor" chainImports dsCell functorInput)
  fRef <- checked (Inference.finishOpenGroup fExt (map snd functorInput) fLow)
  let closeFragment frag = foldr (\(n, ty) -> T.XAbs n ty) (Open.body frag) (Open.parameters frag)
  check "functor inner lambda direct fingerprint" (H.unpack (Open.fingerprint fDirect)) (H.unpack (Open.fingerprint fRouted))
  check "functor inner lambda erased Core" True
    (Core.alphaEqCore (X.erase (closeFragment fRef)) (X.erase (closeFragment fRouted)))
  -- Sibling helper slot reuse vs cross-field helper slot escape, same-name
  -- quantifier shadowing (outer 'a', field 'a', helper 'a'), and double-error
  -- slot priority (invalid root/import slot before field type error).
  let siblingReuse = fields (apply 33 1)
        (T.SChecked (q "b" (ar b b))
          (T.SDeclScope [V.fromInt 33] (T.SLet "helper" helper (lam 3 (T.SApp (T.SGlobal (V.fromInt 33) "helper") (var 3))))))
      crossFieldEscape = fields (apply 33 1)
        (T.SChecked (q "b" (ar b b)) (lam 3 (T.SApp (T.SGlobal (V.fromInt 33) "helper") (var 3))))
      dsSameQuant = [T.DataDecl "SameQ" ["a"] [T.ConstructorDecl "MkSameQ"
        [field "a" (T.Function (arg "a") (arg "a"))]]]
      sameQuantTy = q "a" (T.SCon "SameQ" [a])
      sameQuantHelper = sAs (ident "a") (sLam 0 (sUse 0))
      sameQuantInput = [(V.fromInt 25, ("sameQ", T.Just (typed sameQuantTy),
        T.SChecked sameQuantTy (T.SApp (T.SConstructor "MkSameQ")
          (T.SChecked (ident "a") (sHelper 33 sameQuantHelper (sLam 1 (T.SApp (sGlobal 33) (sUse 1))))))))]
  forM_ [(ds, siblingReuse), (dsSameQuant, sameQuantInput)] $ \(dts, inp) -> do
    (extQ, lowQ) <- checked (Inference.prepareIndexedGroup [] dts inp)
    dirQ <- checked (Inference.groundIndexedIn T.Nothing [] inp lowQ)
    viaQ <- checked (Inference.compileOpenGroupIndexed "q" [] dts inp)
    refQ <- checked (Inference.finishOpenGroup extQ (map snd inp) lowQ)
    check "shadowed/sibling direct hit" (H.unpack (Open.fingerprint dirQ)) (H.unpack (Open.fingerprint viaQ))
    check "shadowed/sibling erased Core" True
      (Core.alphaEqCore (X.erase (Open.body refQ)) (X.erase (Open.body viaQ)))
  (extEsc, lowEsc) <- checked (Inference.prepareIndexedGroup [] ds crossFieldEscape)
  case (Inference.groundIndexedIn T.Nothing [] crossFieldEscape lowEsc,
        Inference.compileOpenGroupIndexed "ops" [] ds crossFieldEscape,
        Inference.finishOpenGroup extEsc (map snd crossFieldEscape) lowEsc) of
    (T.Left _, T.Left x, T.Left y) -> check "cross-field helper escape diagnostic" (H.unpack y) (H.unpack x)
    _ -> fail "cross-field helper escape must fail identically"
  let wrongSingle slot = [(V.fromInt slot, ("root", T.Just (typed dCon),
        T.SChecked dCon (T.SApp (T.SConstructor "Mk") (T.SChecked (ident "a") (sLam 1 sOne)))))]
      doubleErrorCases =
        [ ([], wrongSingle (-1))
        , ([(V.fromInt (-1), "unused", T.XCon "Int" [])], wrongSingle 21)
        ]
  forM_ doubleErrorCases $ \(params, inp) -> do
    (extD, lowD) <- checked (Inference.prepareIndexedGroup params dsSingle inp)
    case (Inference.groundIndexedIn T.Nothing params inp lowD,
          Inference.compileOpenGroupIndexed "root" params dsSingle inp,
          Inference.finishOpenGroup extD (map snd inp) lowD) of
      (T.Left _, T.Left x, T.Left y) -> check "double-error slot priority" (H.unpack y) (H.unpack x)
      _ -> fail "double-error slot priority must reject invalid slot first"
  -- Mutual recursive polymorphic-constructor peers (positive direct hit +
  -- groupAlpha CLetRec check, and negative peer/import/collision rejections).
  let recFieldTy = q "a" (ar a dCon)
      dsRec = [T.DataDecl "D" [] [T.ConstructorDecl "Mk"
        [field "a" (T.Function (arg "a") (T.Applied "D" []))]]]
      recMember wrap (i, n) (j, m) =
        (V.fromInt i, (n, T.Just (typed dCon),
          T.SChecked dCon (T.SApp (T.SConstructor "Mk")
            (T.SChecked recFieldTy (wrap (sLam 0 (T.SGlobal (V.fromInt j) m)))))))
      recPairs wrap members = zipWith (recMember wrap) members (tail (cycle members))
      groupAlpha left right = case (left, right) of
        (IR.CLetRec ds1 b1, IR.CLetRec ds2 b2) ->
          let terms defs body = [foldr (\(n, r, _) y -> IR.CLam n r y) rhs defs | rhs <- body : [x | (_, _, x) <- defs]]
              xs = terms ds1 b1
              ys = terms ds2 b2
           in length xs == length ys && and (zipWith Core.alphaEqCore xs ys)
        _ -> False
      validRec = recPairs (sHelper 88 (sAs (ident "a") (sLam 0 (sUse 0)))) [(7, "root"), (11, "peer")]
  (extR, lowR) <- checked (Inference.prepareIndexedGroup [] dsRec validRec)
  dirR <- checked (Inference.groundRecursiveIndexed [] validRec lowR)
  viaR <- checked (Inference.compileOpenGroupIndexed "root" [] dsRec validRec)
  refR <- checked (Inference.finishOpenGroup extR (map snd validRec) lowR)
  check "recursive polymorphic constructor direct hit" (H.unpack (Open.fingerprint dirR)) (H.unpack (Open.fingerprint viaR))
  check "recursive polymorphic constructor erased CLetRec" True
    (groupAlpha (X.erase (Open.body refR)) (X.erase (Open.body viaR)))
  forM_
    [ ([], recPairs id [(7, "root"), (-1, "peer")])
    , ([(V.fromInt (-1), "ext", T.XCon "Int" [])], recPairs id [(7, "root"), (11, "peer")])
    ] $ \(params, badRec) -> do
      (extBR, lowBR) <- checked (Inference.prepareIndexedGroup params dsRec badRec)
      case (Inference.groundRecursiveIndexed params badRec lowBR,
            Inference.compileOpenGroupIndexed "root" params dsRec badRec,
            Inference.finishOpenGroup extBR (map snd badRec) lowBR) of
        (T.Left _, T.Left x, T.Left y) -> check "recursive invalid slot diagnostic" (H.unpack y) (H.unpack x)
        _ -> fail "recursive invalid slot must fail identically"
  -- Helper slot colliding with a recursive peer slot falls back cleanly and
  -- matches the graph elaborator's erased CLetRec output.
  let collideRec =
        [ recMember (sHelper 7 (sAs (ident "a") (sLam 0 (sUse 0)))) (7, "root") (11, "peer")
        , recMember id (11, "peer") (7, "root")
        ]
  (extCR, lowCR) <- checked (Inference.prepareIndexedGroup [] dsRec collideRec)
  case Inference.groundRecursiveIndexed [] collideRec lowCR of
    T.Left _ -> pure ()
    T.Right _ -> fail "recursive helper slot collision must fall back"
  viaCR <- checked (Inference.compileOpenGroupIndexed "root" [] dsRec collideRec)
  refCR <- checked (Inference.finishOpenGroup extCR (map snd collideRec) lowCR)
  check "recursive helper collision fallback erased CLetRec" True
    (groupAlpha (X.erase (Open.body refCR)) (X.erase (Open.body viaCR)))
  -- Deep chain of 256 signed polymorphic helpers inside one checked field:
  -- exercises tail-recursive close and groundCheckedShape reconstruction.
  let chainDepth = 256
      baseSlot = 100
      lastSlot = baseSlot + chainDepth - 1
      chainBody =
        foldr
          (\k rest -> T.SDeclScope [V.fromInt (baseSlot + k)] (T.SLet "h" (sAs (ident "b") (sLam 0 (sUse 0))) rest))
          (sLam 1 (T.SApp (T.SGlobal (V.fromInt lastSlot) "h") (sUse 1)))
          [0 .. chainDepth - 1]
      chainInput = mkSingle chainBody
  (_, lowChain) <- checked (Inference.prepareIndexedGroup [] dsSingle chainInput)
  dirChain <- checked (Inference.groundIndexedIn T.Nothing [] chainInput lowChain)
  viaChain <- checked (Inference.compileOpenGroupIndexed "root" [] dsSingle chainInput)
  check "long helper chain direct hit" (H.unpack (Open.fingerprint dirChain)) (H.unpack (Open.fingerprint viaChain))
  case Open.body viaChain of
    T.XLet owner impl _ -> do
      let env = Open.context viaChain
          xInt = T.XCon "Int" []
          fnName = T.XName 9000 "fn"
          call = T.XApp (T.XTypeApp (T.XVarTerm fnName) (X.typeApplication xInt)) (T.XIntTerm 37)
          arm = T.XAlternative (T.XConstructorPattern "Mk" [T.Just fnName]) call
          term = T.XWithData (Open.declarations env) (T.XLet owner impl (T.XCase (T.XVarTerm owner) xInt [arm]))
      _ <- checked (Independent.checkClosed term)
      val <- checked (Runtime.evaluate (Open.dataEnvironment env) (Runtime.REnv M.empty) (X.erase term))
      case val of
        Runtime.RInteger n -> check "long helper chain evaluation" 37 n
        _ -> fail "unexpected long helper chain result"
    _ -> fail "expected XLet for long helper chain"
  -- Deep chain of distinct-slot, lambda-free constant helpers ending in sBase:
  -- exercises strict serial forcing (seq after) without thunk buildup, and
  -- verifies direct hit, evaluation, and first-error diagnostics.
  let constDepth = 512
      constBaseSlot = 1000
      constChainBody =
        foldr
          (\k rest -> T.SDeclScope [V.fromInt (constBaseSlot + k)] (T.SLet "c" (sAs sInt sOne) rest))
          sBase
          [0 .. constDepth - 1]
      constChainInput = mkSingle constChainBody
  (_, lowConst) <- checked (Inference.prepareIndexedGroup [] dsSingle constChainInput)
  dirConst <- checked (Inference.groundIndexedIn T.Nothing [] constChainInput lowConst)
  viaConst <- checked (Inference.compileOpenGroupIndexed "root" [] dsSingle constChainInput)
  check "constant helper chain direct hit" (H.unpack (Open.fingerprint dirConst)) (H.unpack (Open.fingerprint viaConst))
  case Open.body viaConst of
    T.XLet owner impl _ -> do
      let env = Open.context viaConst
          xInt = T.XCon "Int" []
          fnName = T.XName 9001 "fn"
          call = T.XApp (T.XTypeApp (T.XVarTerm fnName) (X.typeApplication xInt)) (T.XIntTerm 37)
          arm = T.XAlternative (T.XConstructorPattern "Mk" [T.Just fnName]) call
          term = T.XWithData (Open.declarations env) (T.XLet owner impl (T.XCase (T.XVarTerm owner) xInt [arm]))
      _ <- checked (Independent.checkClosed term)
      val <- checked (Runtime.evaluate (Open.dataEnvironment env) (Runtime.REnv M.empty) (X.erase term))
      case val of
        Runtime.RInteger n -> check "constant helper chain evaluation" 37 n
        _ -> fail "unexpected constant helper chain result"
    _ -> fail "expected XLet for constant helper chain"
  let badConstChain slot tailExpr =
        mkSingle
          (foldr
            (\k rest -> T.SDeclScope [V.fromInt (constBaseSlot + k)] (T.SLet "c" (sAs sInt sOne) rest))
            (T.SDeclScope [V.fromInt slot] (T.SLet "bad" (sAs sInt (T.SBoolLit True)) tailExpr))
            [0 .. 31])
  forM_ [badConstChain 2000 sBase, badConstChain (-1) sBase] $ \badConst -> do
    (extBC, lowBC) <- checked (Inference.prepareIndexedGroup [] dsSingle badConst)
    case (Inference.groundIndexedIn T.Nothing [] badConst lowBC,
          Inference.compileOpenGroupIndexed "root" [] dsSingle badConst,
          Inference.finishOpenGroup extBC (map snd badConst) lowBC) of
      (T.Left _, T.Left x, T.Left y) -> check "constant helper chain first-error diagnostic" (H.unpack y) (H.unpack x)
      _ -> fail "invalid constant helper chain must fail identically"
  -- Synthesized local binder names with '$' (such as class default method
  -- parameters "$defaultX" / "$defaultY" or helper "$defaultHelper") must be
  -- encoded via Constraint.targetNameHint so Pretty.prettyTerm -> XParser.parseTerm
  -- roundtrips cleanly without "unexpected $; expected identifier".
  let dollarX = T.Binder (V.fromInt 11) "$defaultX"
      dollarY = T.Binder (V.fromInt 12) "$defaultY"
      dollarExpr =
        T.SDeclScope
          [V.fromInt 77]
          ( T.SLet
              "$defaultHelper"
              (sAs (ar sInt sInt) (T.SLocalLambda (T.Binder (V.fromInt 13) "$defaultArg") T.Nothing (T.SLocalUse (T.Binder (V.fromInt 13) "$defaultArg"))))
              (T.SLocalLambda dollarX T.Nothing (T.SLocalLet dollarY sOne (T.SLocalUse dollarX)))
          )
      dollarInput = mkSingle dollarExpr
  (extDollar, lowDollar) <- checked (Inference.prepareIndexedGroup [] dsSingle dollarInput)
  dirDollar <- checked (Inference.groundIndexedIn T.Nothing [] dollarInput lowDollar)
  viaDollar <- checked (Inference.compileOpenGroupIndexed "root" [] dsSingle dollarInput)
  refDollar <- checked (Inference.finishOpenGroup extDollar (map snd dollarInput) lowDollar)
  check "dollar local binder direct hit" (H.unpack (Open.fingerprint dirDollar)) (H.unpack (Open.fingerprint viaDollar))
  check "dollar local binder erased Core parity" True
    (Core.alphaEqCore (X.erase (Open.body refDollar)) (X.erase (Open.body viaDollar)))
  let renderedDollar = Pretty.prettyTerm (Open.closedTerm viaDollar)
  check "dollar local binder omits raw '$'" False ("$" `isInfixOf` H.unpack renderedDollar)
  parsedDollar <- checked (XParser.parseTerm "<dollar-roundtrip>" renderedDollar)
  _ <- checked (Independent.checkClosed parsedDollar)
  case Open.body viaDollar of
    T.XLet owner impl _ -> do
      let env = Open.context viaDollar
          xInt = T.XCon "Int" []
          fnName = T.XName 9002 "fn"
          call = T.XApp (T.XTypeApp (T.XVarTerm fnName) (X.typeApplication xInt)) (T.XIntTerm 37)
          arm = T.XAlternative (T.XConstructorPattern "Mk" [T.Just fnName]) call
          term = T.XWithData (Open.declarations env) (T.XLet owner impl (T.XCase (T.XVarTerm owner) xInt [arm]))
      val <- checked (Runtime.evaluate (Open.dataEnvironment env) (Runtime.REnv M.empty) (X.erase term))
      case val of
        Runtime.RInteger n -> check "dollar local binder evaluation" 37 n
        _ -> fail "unexpected dollar local binder result"
    _ -> fail "expected XLet for dollar local binder"

-- A signed first-order application may use bare constructors only when
-- the full datatype environment checks it. An omitted polymorphic argument
-- and an invalid child take the ordinary inference and diagnostic paths.
signedConstructorChecks = do
  let int = T.SCon "Int" []
      tree = T.SCon "Tree" []
      box = T.SCon "Box" [int]
      ds = [T.DataDecl "Tree" [] [T.ConstructorDecl "Tip" [T.Applied "Int" []],
                                   T.ConstructorDecl "Fork" [T.Applied "Tree" [], T.Applied "Tree" []]],
            T.DataDecl "Box" ["a"] [T.ConstructorDecl "Box" [T.Parameter "a"]]]
      construct name fields = foldl T.SApp (T.SConstructor name) fields
      tip = construct "Tip" [T.SVar "x"]
      fork = construct "Fork" [tip, tip]
      rows result rhs = let sig = T.SArrow int result
                        in [(V.fromInt 9, ("f", T.Just (T.SAnnotation [] sig), T.SChecked sig (T.SLam "x" T.Nothing rhs)))]
      checked (T.Right x) = pure x
      checked (T.Left why) = fail (H.unpack why)
      accepts result rhs = do
        let members = rows result rhs
        actual <- checked (Inference.compileOpenGroupIndexed "test" [] ds members)
        prior <- checked (Inference.compileElaboratedGroup [] ds members)
        let [(_, ty)] = Open.bindings actual
            [(_, original)] = Open.bindings prior
        check "signed constructor export" True (XT.alphaEq ty original)
        _ <- checked (Independent.checkClosed (Open.closedTerm actual))
        pure ()
  dataEnv <- checked (Data.validateDeclarations ds)
  let xt = T.XCon "Int" []
      leaf = T.XApp (T.XConstructor "Tip" []) (T.XIntTerm 4)
      branch x y = T.XApp (T.XApp (T.XConstructor "Fork" []) x) y
      resultType (T.Left e) = Left (H.unpack e)
      resultType (T.Right ty) = Right (H.unpack (Pretty.prettyType ty))
  forM_ [foldr branch leaf (replicate 129 leaf),branch leaf (T.XIntTerm 4),
         T.XConstructor "Tip" [xt],T.XConstructor "Box" [],T.XConstructor "Box" [xt],
         T.XApp (T.XConstructor "missing" []) (T.XConstructor "Box" [])] $ \expr ->
    check "constructor instantiation agrees with independent xMLF checking"
      (resultType (Independent.inferIn dataEnv XCheck.emptyEnv expr))
      (resultType (XCheck.inferIn dataEnv XCheck.emptyEnv expr))
  let [a,b,c] = map T.XTyVar [60,61,62]
      name = T.XName 8 "poly"
      ty = foldr (\v body -> T.XForall v T.XBot body)
        (T.XArrow (T.XVar a) (T.XArrow (T.XVar b) (T.XVar c))) [a,b,c]
      env = T.XEnv M.empty (M.singleton name ty)
      use p = T.XTypeApp (T.XVarTerm name) p
      apply t = T.XThen (T.XInner (T.XBottom t)) T.XElim
      args = [xt,T.XCon "Bool" [],T.XCon "Tree" [],T.XCon "Box" [],T.XCon "absent" []]
  forM_ [(x,y,z) | x<-args,y<-args,z<-args] $ \(x,y,z) ->
    forM_ [foldl1 T.XThen,foldr1 T.XThen] $ \group -> do
      let term = use (group (map apply [x,y,z]))
      check "successive type arguments retain checked types and the first diagnostic"
        (resultType (Independent.inferIn dataEnv env term)) (resultType (XCheck.inferIn dataEnv env term))
  let openConstructor = T.XCon "absent" []
  check "an unregistered nullary type constructor has kind star" True
    (case resultType (XCheck.inferIn dataEnv env (use (apply openConstructor))) of
       Right _ -> True
       Left _ -> False)
  let failedPrefix = T.XThen (apply xt) (apply (T.XCon "IO" []))
      wanted = resultType (Independent.inferIn dataEnv env (use failedPrefix))
  check "malformed prefix is rejected" True (case wanted of Left _ -> True; Right _ -> False)
  check "failed instantiation leaves its suffix undemanded" wanted
    (resultType (XCheck.inferIn dataEnv env (use (T.XThen failedPrefix (error "forced proof suffix")))))

  forM_ [(tree, fork), (T.SArrow int tree, T.SConstructor "Tip"),
         (T.SArrow tree tree, construct "Fork" [tip])] $ \(result, rhs) -> do
    direct <- checked (Inference.signedApplicationGroup [] ds (rows result rhs))
    _ <- checked (Independent.checkClosed (Open.closedTerm direct))
    accepts result rhs
  let polymorphic = construct "Box" [T.SVar "x"]
  case Inference.signedApplicationGroup [] ds (rows box polymorphic) of
    T.Left _ -> accepts box polymorphic
    _ -> fail "a polymorphic constructor needs its ordinary type argument"
  let bad = rows tree (construct "Fork" [tip, T.SBoolLit True])
  case (Inference.compileOpenGroupIndexed "test" [] ds bad, Inference.compileElaboratedGroup [] ds bad) of
    (T.Left a, T.Left b) -> check "constructor operand diagnostic" (H.unpack b) (H.unpack a)
    _ -> fail "invalid signed constructor operand admitted"

liveDeclarationSpineChecks = do
  let dependency = T.XName 1 "dependency"
      first = T.XName 2 "first"
      second = T.XName 3 "second"
      definitions = [(first, IR.RepPtr, IR.CVar second), (second, IR.RepPtr, IR.CVar dependency)]
      linked entry = IR.CLet dependency IR.RepPtr (IR.CInt 42) (IR.CLetRec definitions entry)
      trim = fst . Optimize.liveDeclarationSpine
      unit = IR.CCon "()"
      entry = linked (IR.CVar first)
  check "dead recursive groups release their outer dependencies" True
    (X.equalErased unit (trim (linked unit)))
  check "a reachable recursive group retains its outer dependencies" True
    (X.equalErased entry (trim entry))

-- Passing a function as a value prevents all calls to that binder from
-- being saturated calls on the same outer arguments. A pipeline of such
-- callbacks should queue each substitution and materialize the spine once.
continuationPipelineChecks = do
  let n i = T.XName i "callback"
      v i = IR.CVar (n i)
      app = IR.mkErasedApp
      prim op = foldl app (IR.CPrim op)
      lambda i = IR.mkLam [(n i, IR.RepPtr)]
      int = IR.CInt
      depth = 12
      field = 100
      finish = 0
      step i = lambda (20+i) (foldl app (v field) [int i,v (i-1),v (20+i)])
      pipeline input = foldr (\i -> IR.CLet (n i) IR.RepPtr (step i)) (app (v depth) (int input)) [1..depth]
      (pending,batchedSeed) = Optimize.runFresh (Optimize.passPendingFor True (pipeline 0)) 200
      Optimize.PendingBody _ replacements _ _ = pending
      (ordinary,ordinarySeed) = Optimize.runFresh (Optimize.passRaw (pipeline 0)) 200
  check "every first-class continuation is queued" depth (M.size replacements)
  check "queued callbacks preserve substitution order and binders" (True,ordinarySeed)
    (X.equalErased (Optimize.useTerm ordinary) (Optimize.useTerm (Optimize.materializePending pending)), batchedSeed)
  env <- case Data.validateDeclarations [] of
    T.Right ok -> pure ok
    T.Left why -> fail (H.unpack why)
  let reader = lambda 101 (lambda 102 (lambda 103 (prim T.PIfThenElse
                 [prim T.PLtInt [v 103,v 101],prim T.PSubInt [int 0,v 101],
                  app (v 102) (prim T.PSubInt [v 103,v 101])])))
      closed input = IR.CLet (n field) IR.RepPtr reader (IR.CLet (n finish) IR.RepPtr (lambda 104 (v 104)) (pipeline input))
  forM_ [(-1,-depth),(depth,1-depth),(depth*(depth+1) `div` 2 + 5,5)] $ \(input,expected) ->
    forM_ [closed input,Optimize.optimizeChecked (closed input)] $ \term ->
      case Runtime.integer (Runtime.evaluate env (Runtime.REnv M.empty) term) of
        T.Right result -> check "callback pipeline exits at first invalid field" expected result
        T.Left why -> fail (H.unpack why)

-- Every dictionary-like constructor value on this spine is used once.
-- Preserve the ordinary pass's tree, counts and fresh names while deferring
-- all substitutions to a single walk of the caller.
constructorSubstitutionChecks = do
  let name i = T.XName i "same hint"
      var i = IR.CVar (name i)
      app = IR.mkErasedApp
      ctor i = app (IR.CCon "Record") (var (100+i))
      pair x y = app (app (IR.CCon "Pair") x) y
      spine size = foldr (\i -> IR.CLet (name i) IR.RepPtr (ctor i))
        (foldr1 pair [var i | i <- [1..size]]) [1..size]
      test term =
        let (pending,seed) = Optimize.runFresh (Optimize.passPendingFor True term) 300
            (ordinary,expectedSeed) = Optimize.runFresh (Optimize.passRaw term) 300
            counts tree = [(Optimize.nameId k,v) | (k,v) <- M.toList (Optimize.useCounts tree)]
            Optimize.PendingBody _ replacements _ _ = pending
            materialized = Optimize.materializePending pending
        in (M.size replacements,seed == expectedSeed &&
             X.equalErased (Optimize.useTerm ordinary) (Optimize.useTerm materialized) &&
             counts materialized == counts ordinary)
  forM_ [1,4,32] $ \size ->
    check "deferred constructors preserve ordinary substitution" (size,True) (test (spine size))
  let linked = foldr (\i -> IR.CLet (name i) IR.RepPtr (app (IR.CCon "Wrap") (var (i-1))))
                 (var 32) [1..32]
  check "deferred RHSs expand earlier constructor values" (32,True) (test linked)
  let value = ctor 1
      unused = IR.CLet (name 1) IR.RepPtr value (IR.CInt 0)
      repeated = IR.CLet (name 1) IR.RepPtr value (pair (var 1) (var 1))
      nonAtom = IR.CLet (name 1) IR.RepPtr (app (IR.CCon "Record") (app (var 100) (var 101))) (var 1)
  forM_ [unused,repeated,nonAtom] $ \term ->
    check "constructor fallback retains ordinary multiplicity and effects" (0,True) (test term)

  -- Dead declarations between queued substitutions still normalize their RHS.
  -- Inlining the RHS callback consumes a fresh identity before the dead let drops.
  let callback = IR.CLam (name 220) IR.RepPtr (var 220)
      deadRhs = IR.CLet (name 221) IR.RepPtr callback (app (var 222) (var 221))
      interrupted = IR.CLet (name 5) IR.RepPtr (ctor 5)
        (IR.CLet (name 210) IR.RepPtr deadRhs (IR.CLet (name 6) IR.RepPtr (ctor 6) (pair (var 5) (var 6))))
  check "unused declarations preserve queued substitutions and fresh order"
    (2,True) (test interrupted)
  -- Losing a pending queue is harmless for an isolated dead let, so verify
  -- both preservation above and the binding's removal when the tail is one variable.
  check "unused normalized RHS leaves a variable continuation"
    (0,True) (test (IR.CLet (name 210) IR.RepPtr deadRhs (var 211)))

-- A bound IO action used by a single continuation keeps its unique binders.
-- Other bind shapes, aliases which could be captured, and multiple uses take
-- the ordinary path.
singleActionChecks = do
  let name i = T.XName i "same hint"
      var = IR.CVar . name
      prim p = foldl IR.mkErasedApp (IR.CPrim p)
      bind p action i body = prim p [action,IR.CLam (name i) IR.RepPtr body]
      readCell i = prim T.PReadIntArray [var i,IR.CInt 0]
      writeCell i x = prim T.PWriteIntArray [var i,IR.CInt 0,x]
      value = bind T.PIOBind (readCell 90) 10 (writeCell 91 (var 10))
      first = writeCell 90 (IR.CInt 3)
      body = bind T.PIOBind first 20 (var 1)
      term = IR.CLet (name 1) IR.RepPtr value body
      normalize input = let (tree,seed) = Optimize.runFresh (Optimize.passPendingFor True input) 300
                        in (Optimize.useTerm (Optimize.materializePending tree),seed)
      (moved,seed) = normalize term
      recognized rhs rest = case Optimize.sequenceSingleAction (name 1)
                                  (Optimize.indexUses rhs) (Optimize.indexUses rest) of
        T.Just _ -> True
        T.Nothing -> False
  check "single-use IO action retains both ordered binds and its original names" True
    (X.equalErased moved (bind T.PIOBind first 20 value))
  check "moving the action consumes no fresh identity" 300 seed
  let shared = bind T.PIOBind (var 1) 20 (var 1)
      (same,actualSeed) = normalize (IR.CLet (name 1) IR.RepPtr value shared)
      (ordinary,wantSeed) = Optimize.runFresh (Optimize.passRaw (IR.CLet (name 1) IR.RepPtr value shared)) 300
  check "repeated execution keeps the ordinary action sharing decision" True
    (X.equalErased same (Optimize.useTerm ordinary) && actualSeed == wantSeed)
  forM_ [(value,bind T.PSTBind first 20 (var 1)),
         (value,bind T.PIOBind first 1 (var 1)),
         (value,bind T.PIOBind first 90 (var 1)),
         (value,bind T.PIOBind first 20 (prim T.PIOReturn [var 1])),
         (prim T.PIOBind [first],body)] $ \(rhs,rest) ->
    check "other bind scopes, partial actions and nested uses keep the fallback" False
      (recognized rhs rest)

-- Compare each emitted callback's capture set to a fresh traversal. Include
-- repeated open-term identities and transitive captures through static workers.
lambdaCaptureChecks = do
  let name i = T.XName i "same hint"
      var = IR.CVar . name
      app = IR.mkErasedApp
      lam i = IR.mkLam [(name i, IR.RepPtr)]
      ids = map Optimize.nameId . S.toList
      fields = T.XConstructorPattern "Pair" [T.Just (name 12),T.Nothing]
      arm = IR.CoreAlt fields
      recursion = IR.CLetRec [(name 7, IR.RepPtr, lam 8 (app (var 7) (var 90)))] (var 7)
      shadowed = IR.CLet (name 9) IR.RepPtr (var 93)
        (IR.CCase (var 9) T.Nothing IR.RepPtr [arm (app (var 12) (lam 2 (app (var 9) (var 91))))])
      tree = lam 1 (app (app recursion shadowed) (lam 2 (app (var 2) (var 94))))
      worker = Analysis.WorkerFunction [name 200] (var 90) [name 1,name 95] S.empty (Analysis.EntryDemand [] False)
      workers = M.singleton (name 90) worker
      summaries = Analysis.lambdaFreeTable tree
      bodies term = case term of
        IR.CLam n _ b -> (n, b) : bodies b
        _ -> concatMap bodies (Analysis.children term)
  forM_ (bodies tree) $ \(binder,body) ->
    check "indexed lexical captures agree with worker expansion and lexical scope"
      (ids (S.delete Optimize.compareName binder (Analysis.needed workers body)))
      (ids (Analysis.lambdaNeeded workers summaries binder body))
  check "two open lambdas sharing an identity fall back to their own bodies" True
    (case M.lookup Optimize.compareName (name 2) summaries of T.Just T.Nothing -> True; _ -> False)
  let depth = 8192
      chain = foldr (\i body -> lam i (app (var i) body)) (var 99999) [1..depth]
      table = Analysis.lambdaFreeTable chain
  check "all deep callback bodies retain a lexical summary" depth (M.size table)
  check "deep lambda captures only the external name" [99999]
    (case chain of IR.CLam n _ b -> ids (Analysis.lambdaNeeded M.empty table n b); _ -> [])

letEntryChecks = do
  let name i = T.XName i "same"
      var = IR.CVar . name
      app = IR.mkErasedApp
      prim p args = foldl app (IR.CPrim p) args
      bind i = IR.CLet (name i) IR.RepPtr
      pair a b = prim T.PAddInt [a,b]
      divide a b = prim T.PQuotInt [a,b]
      worker = Analysis.WorkerFunction [name 7] (var 7) [name 2] S.empty
        (Analysis.EntryDemand [name 2,name 7] False)
      workers = M.singleton (name 99) worker
      rhs = [var 1,var 2,pair (var 4) (var 1),divide (var 1) (var 3),
             app (var 99) (var 1),IR.CLam (name 1) IR.RepPtr (var 1)]
      ends = [pair (var 1) (pair (var 2) (var 4)),pair (var 2) (var 1),
              app (var 99) (var 1),app (var 11) (var 2),
              IR.CCase (var 1) T.Nothing IR.RepPtr [IR.CoreAlt (T.XDefaultPattern (T.Just (name 2))) (var 2)],
              IR.CCase (var 2) T.Nothing IR.RepPtr [],IR.CLetRec [(name 1, IR.RepPtr, var 1)] (var 1)]
      prefix d = (map Optimize.nameId (Analysis.demandNames d), Analysis.demandComplete d)
      verify term (Analysis.LetDemands entry rest) = do
        check "lexical let summary preserves first-force order and barriers"
          (prefix (Analysis.entryDemand workers M.empty term)) (prefix entry)
        case (term,rest) of
          (IR.CLet _ _ _ body,T.Just next) -> verify body next
          (IR.CLet _ _ _ _,_) -> fail "missing lexical let suffix"
          (_,T.Nothing) -> pure ()
          _ -> fail "unexpected lexical let suffix"
  forM_ [bind 1 a (bind inner b end) | a <- rhs, b <- rhs, inner <- [1,2,99], end <- ends] $
    \term -> verify term (Analysis.letBodyDemands workers term)

recursiveArgumentChecks = do
  -- M2 WorkerWrapper supersedes legacy RecursiveArguments by dropping absent
  -- parameters via ParamAbsent on private @mlf.result.* workers while preserving
  -- full evaluation semantics.
  env <- case Data.validateDeclarations [] of
    T.Right ok -> pure ok
    T.Left why -> fail (H.unpack why)
  let name i = T.XName i "same"
      var = IR.CVar . name
      call = foldl IR.mkErasedApp
      choose a b = call (IR.CPrim T.PIfThenElse) [IR.CBool True,a,b]
      first = [10..25]
      second = [30..45]
      binding f args body = (name f, IR.RepPtr, IR.mkLam [(name a, IR.RepPtr) | a <- args] body)
      group passed enter =
        IR.CLetRec [binding 1 first (call (var 2) passed),
                    binding 2 second (choose (call (IR.CPrim T.PSubInt) [var 45,var 30])
                                             (call (var 1) (map var second)))] enter
      external = call (var 1) (replicate 16 (var 3))
      run t = Runtime.integer (Runtime.evaluate env (Runtime.REnv M.empty)
                    (IR.CLet (name 3) IR.RepPtr (IR.CInt 7) (IR.CLet (name 4) IR.RepPtr (IR.CInt 11) t)))
  forM_ [(map var first,external,0),
         (map var (init first) ++ [var 4],external,4)] $
    \(passed,entry,expected) -> do
      let original = group passed entry
      case run original of
        T.Right value -> check "recursive argument evaluation preserves exact values" expected value
        T.Left why -> fail (H.unpack why)

conditionalConstructorChecks = do
  let name = T.XName 17 "flag"
      cond = IR.CVar name
      choose a b = foldl IR.mkErasedApp (IR.CPrim T.PIfThenElse) [cond,a,b]
      term = IR.CCase (choose (IR.CCon "A") (IR.CCon "B")) T.Nothing IR.RepPtr
               [IR.CoreAlt (T.XConstructorPattern n []) (IR.CInt i) | (n,i) <- [("A",1),("B",2)]]
      reduced = Core.optimizeCore IntSet.empty term
  check "CoreLint passes after conditional constructor case-of-case" True
    (case Core.coreLint reduced of { T.Right () -> True; _ -> False })
  check "indexed constructor arms preserve the runtime condition" True
    (X.equalErased reduced (choose (IR.CInt 1) (IR.CInt 2)))

longDemandChainChecks = do
  let n = 4000
      frames = [Demand.Frame 0 T.Nothing 3,Demand.Frame 1 (T.Just 0) 2,Demand.Frame 2 (T.Just 1) 1]
      uses = [Demand.Use 100 2 1,Demand.Use 101 2 1]
      right (T.Right value) = pure value
      right (T.Left message) = fail (H.unpack message)
  let lastNode = 12000
      ordered = IntMap.fromDistinctAscList ((0,Demand.SeedNode 4) :
        [(i,if even i then Demand.Empty else Demand.RefNode (i-1)) | i <- [1..lastNode]])
      seed = [Demand.Seed 4 "Inspect" 0]
      scope = [Demand.Frame 0 T.Nothing 0]
  long <- right (Demand.solve scope seed [] ordered)
  check "ordered traversal retains every node" (lastNode+1) (IntMap.size (Demand.nodeSets long))
  check "ordered traversal counts only nonempty results" 2 (Demand.saturationUpdates long)
  right (Demand.slotsAt long 1) >>= check "the first reference carries the seed slot" [0]
  right (Demand.slotsAt long lastNode) >>= check "the final empty result is present" []
  let invalid = IntMap.insert 5 (Demand.UnionNodes [lastNode+1,lastNode+2]) ordered
  case Demand.solve scope seed [] invalid of
    T.Left message -> check "dependency validation returns the first missing node"
      ("class demand: unknown demand dependency " ++ show (lastNode+1)) (H.unpack message)
    T.Right _ -> fail "accepted a missing demand dependency"
  -- A repeated use can copy one slot, inherit another and converge at
  -- a union. The cycle must neither renumber origins nor lose identities.
  let fs = [Demand.Frame 0 T.Nothing 50,Demand.Frame 1 (T.Just 0) 40,Demand.Frame 2 (T.Just 1) 30]
      ss = [Demand.Seed 10 "A" 2,Demand.Seed 11 "B" 0,Demand.Seed 12 "C" 1]
      us = [Demand.Use 7 2 1,Demand.Use 8 1 0]
      pairs field xs = IntMap.fromList [(field x,x) | x <- xs]
      rows = IntMap.fromList
        [ (0,Demand.SeedNode 10),(1,Demand.SeedNode 11),(2,Demand.SeedNode 12)
        , (3,Demand.UnionNodes [0,1,2,9]),(4,Demand.InstantiateNode 7 3)
        , (5,Demand.InstantiateNode 7 0),(6,Demand.UnionNodes [5,4,5])
        , (7,Demand.InstantiateNode 8 6),(8,Demand.RefNode 3),(9,Demand.RefNode 8)
        ]
      back = Demand.dependentNodes rows
      transitions u = [(k,IntMap.toAscList m) | (k,m) <- IntMap.toAscList (Demand.universeTransitions u)]
  Demand.Discovery u original _ <- right (Demand.discoverUniverse
    (pairs Demand.frameId fs) (pairs Demand.seedId ss) (pairs Demand.useId us) rows back)
  (fixed,steps) <- right (Demand.saturate u (IntMap.keysSet (Demand.universeSlots u)) rows
    back (Demand.seedWork rows) (IntMap.map (const IntSet.empty) rows) 0)
  Demand.Plan copied solved actualSteps <- right (Demand.solve fs ss us rows)
  check "copies keep FIFO transitions and inherited identities" (transitions u) (transitions copied)
  check "one seed can be both inherited and copied" [(0,3),(1,1),(2,2)] (snd (head (transitions copied)))
  check "joined copy cycle preserves discovery" True (IntMap.eqIntMap IntSet.eqIntSet original solved)
  check "joined copy cycle preserves saturation" True (IntMap.eqIntMap IntSet.eqIntSet fixed solved)
  check "joined copy cycle preserves worklist updates" steps actualSteps
  let one = IntMap.fromList [(0,Demand.SeedNode 10),(1,Demand.InstantiateNode 7 0)]
      edges = Demand.dependentNodes one
      frameMap = pairs Demand.frameId fs
      seedMap = pairs Demand.seedId (take 1 ss)
      useMap = pairs Demand.useId (take 1 us)
  case Demand.copySites frameMap seedMap useMap one edges of
    T.Just sites -> check "copy sites retain the node-only interface" [1] sites
    T.Nothing -> fail "unexpected invalid copy"
  single <- right (Demand.solveSingleCopy frameMap seedMap useMap one edges 1)
  direct <- right (Demand.solve fs (take 1 ss) (take 1 us) one)
  forM_ [single,direct] $ \plan -> case Demand.planUniverse plan of
    Demand.SingleCopyUniverse _ _ _ 7 mapping inherited -> do
      check "the sole seed gets one copy" [(0,1)] (IntMap.toAscList mapping)
      check "copy-only uses have no inherited row" True (IntMap.null inherited)
    _ -> fail "expected a single-copy universe"
  let badFrames = fs ++ [Demand.Frame 3 (T.Just 0) 20]
      badSeeds = ss ++ [Demand.Seed 13 "D" 3]
      badNodes = IntMap.insert 0 (Demand.SeedNode 13) rows
  case Demand.solve badFrames badSeeds us badNodes of
    T.Left message -> check "unrelated sibling ownership reports the first escaping interface"
      "class demand: unrelated owner escaped into a binding interface" (H.unpack message)
    T.Right _ -> fail "accepted an unrelated seed owner"
  forM_ [id,(n-)] $ \key -> do
    let nodes = IntMap.fromList $ (key 0,Demand.SeedNode 10):
          [(key i,Demand.RefNode (key (i-1))) | i <- [1..n]] ++
          [(n+1,Demand.InstantiateNode 100 (key n)),(n+2,Demand.InstantiateNode 101 (key n))]
    plan <- right (Demand.solve frames [Demand.Seed 10 "Inspect" 2] uses nodes)
    check "two real copies survive dense alias discovery" 3 (Demand.universeSize plan)
    forM_ [0..n] $ \i -> right (Demand.slotsAt plan (key i)) >>= check "forwarded seed" [0]
    forM_ [1,2] $ \i -> right (Demand.slotsAt plan (n+i)) >>= check "distinct copy slot" [i]

-- Both arms call the previous layer with their own lambda parameters.
-- Duplicating that captured function at each use unfolds a linear graph into
-- a binary tree even when the program takes only one path at run time.
sharedFunctionDiamondChecks = do
  let n i = T.XName i "same"
      v i = IR.CVar (n i)
      app = IR.mkErasedApp
      call f a b = app (app f a) b
      fun i body = IR.mkLam [(n i, IR.RepPtr), (n (i+1), IR.RepPtr)] (body (v i) (v (i+1)))
      root = fun 1 (\_ x -> x)
      layer i = let left = 10*i; right = left+3; join = left+6
                    previous = if i == 1 then 0 else join-10
                    branch op flag x = call (IR.CPrim op) (call (v previous) flag x) (IR.CInt i)
                    choose flag x = app (call (IR.CPrim T.PIfThenElse) flag (call (v left) flag x))
                                        (call (v right) flag x)
                in [(n left,fun (left+1) (branch T.PAddInt)),
                    (n right,fun (right+1) (branch T.PSubInt)),(n join,fun (join+1) choose)]
      depth = 10
      source bind = foldr bind (v (depth*10+6)) ((n 0,root):concatMap layer [1..depth])
  env <- case Data.validateDeclarations [] of
    T.Right ok -> pure ok
    T.Left why -> fail (H.unpack why)
  forM_ [\(nm, rhs) -> IR.CLet nm IR.RepPtr rhs, \(nm, rhs) -> IR.CLetRec [(nm, IR.RepPtr, rhs)]] $ \bind -> do
    let original = source bind
        optimized = Optimize.optimizeChecked original
    check "shared functions retain bounded code size" True (Optimize.remainingSize (depth*100) optimized >= 0)
    forM_ [(True,62),(False,-48)] $ \(flag,expected) -> do
      let run term = Runtime.integer (Runtime.evaluate env (Runtime.REnv M.empty)
                       (call term (IR.CBool flag) (IR.CInt 7)))
      forM_ [original,optimized] $ \term -> case run term of
        T.Right value -> check "shared function branch result" expected value
        T.Left why -> fail (H.unpack why)

ownedDeclarationUseChecks :: IO ()
ownedDeclarationUseChecks = do
  let x = T.XName 3 "x"
      y = T.XName 11 "bound"
      var = IR.CVar x
      unit = Optimize.indexUses var
      base = Optimize.indexUses (IR.CApp var var)
      zero = Optimize.indexUses (IR.CInt 0)
      start = Optimize.beginStats base
  forM_ [0,1,2,3] $ \weight ->
    forM_ [zero,unit,base] $ \rhs ->
      forM_ [x,y] $ \name -> do
        let state = Optimize.updateStats 41 weight rhs start
        check "compiler-owned use classification agrees at both rewrite thresholds"
          (min 2 (Optimize.statsCount state name)) (Optimize.indexedSpineUseClass state name)
  let raw = Optimize.updateStats 41 (-1) unit start
      previous = IntMap.singleton 11 (Optimize.StableRhs var
        (Optimize.IndexedUses var (IntMap.singleton 3 (Optimize.UseCount x (-1))) Optimize.UseLeaf))
      ((hit,cache),seed) = Optimize.runFresh (Optimize.normalizeStableRhs previous IntMap.empty y var) 387
  check "raw signed spine counts contribute to public queries" 1 (Optimize.statsCount raw x)
  check "externally supplied cached declarations keep their original use information"
    (-1,1,387) (Optimize.useCount x hit,IntMap.size cache,seed)

deferredAliasSpineChecks :: IO ()
deferredAliasSpineChecks = do
  let name i = T.XName i "binding"
      other i = T.XName i "shadowed"
      var = IR.CVar . name
      app = IR.mkErasedApp
      roles = M.singleton (name 3) (Optimize.TranslatesBy 1)
      leaf = IR.CCase (var 4) T.Nothing IR.RepPtr
        [IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just (other 3),T.Nothing])
           (app (var 3) (var 4))]
      wrap i rest = case i `mod` 4 of
        0 -> IR.CLet (name 4) IR.RepPtr (var 3) rest
        1 -> IR.CLetRec [(name 3, IR.RepPtr, leaf),(other 3, IR.RepPtr, var 4)] rest
        2 -> IR.CLet (other 3) IR.RepPtr (IR.CLam (name 4) IR.RepPtr (app (var 3) (var 4))) rest
        _ -> IR.CLet (name 4) IR.RepPtr (var 5) rest
      source width end = foldr wrap end [1..width]
      run old = Optimize.runFresh . (if old then Optimize.constructorApplications
                                       else Optimize.ownedConstructorApplications) roles
  forM_ [63,64,97 :: Int] $ \width -> forM_ [var 4,leaf] $ \end ->
    forM_ [0,13,1000] $ \seed -> do
      let term = source width end
          (expected, after) = run True term seed
          (actual, actualAfter) = run False term seed
      check "alias spine retains the fresh supply" after actualAfter
      check "alias spine retains binder hints, scopes and free variables" True
        (Optimize.sameStableInput expected actual)
  let term = source (96 :: Int) leaf
      used = snd (run True term 1000) - 1000
  forM_ [True,False] $ \old -> do
    check "alias spine reaches final legal identity" maxBound
      (snd (run old term (maxBound - used)))
    exhausted <- try (evaluate (snd (run old term (maxBound - used + 1))))
    case exhausted of
      Left (H.HostError message) -> check "alias spine preserves exhaustion" "identity supply exhausted" message
      Right _ -> fail "expected identity exhaustion"


-- Core.hs replaces Optimize.shareFallthrough with 0-arg CJoin (local LLVM block,
-- no separate @mlf.worker.*) and verifies all 4 PLDI-2017 CoreLint invariants.
checkedFallthroughSharingChecks = do
  let name i = T.XName i "local"
      var i = IR.CVar (name i)
      app = IR.mkErasedApp
      lam i = IR.mkLam [(name i, IR.RepPtr)]
      prim op = foldl app (IR.CPrim op)
      choose t y n = prim T.PIfThenElse [t, y, n]
      addOne v = prim T.PAddInt [v, IR.CInt 1]
      pad v = iterate addOne v !! 12
      fallback binder arg =
        IR.CCase (IR.CInt 5) T.Nothing IR.RepPtr
          [IR.CoreAlt (T.XDefaultPattern (T.Just (name binder)))
            (prim T.PAddInt [var binder, pad arg])]
      split outer inner first second = choose outer (choose inner (IR.CInt 42) first) second
      rewrite term = Core.optimizeCore IntSet.empty term
      shared coreExpr = case coreExpr of
        IR.CJoin IR.JoinPure j [] _ body ->
          case IR.applications body of
            (IR.CPrim T.PIfThenElse, [_, yes, IR.CJump j2 []]) ->
              case IR.applications yes of
                (IR.CPrim T.PIfThenElse, [_, _, IR.CJump j1 []]) ->
                  X.equalName j j1 && X.equalName j j2
                _ -> False
            _ -> False
        _ -> False
      yes = var 90
      no = var 91
      same = split yes no (fallback 1 (var 7)) (fallback 2 (var 7))
      different = split yes no (fallback 1 (var 7)) (fallback 2 (var 8))
      sameCore = rewrite same
      diffCore = rewrite different
      negZeroCore = rewrite (split yes no (fallback 1 (prim T.PDoubleToBits [IR.CDouble 0.0]))
                                          (fallback 2 (prim T.PDoubleToBits [IR.CDouble (-0.0)])))
  check "alpha-equivalent case binders share their failure body via CJoin" True (shared sameCore)
  check "CoreLint accepts shared fallthrough CJoin" True
    (case Core.coreLint sameCore of { T.Right () -> True; _ -> False })
  check "distinct free variables retain distinct continuations" False (shared diffCore)
  check "signed zero constants retain their bit identity" False (shared negZeroCore)
  -- Negative CoreLint controls for all 4 PLDI-2017 join-point invariants + context discipline:
  let j = name 900
      p = name 901
      x = name 902
      expectLintErr label needle res =
        case res of
          T.Left err ->
            let msg = H.unpack err
             in check (label ++ " (" ++ msg ++ ")") True (needle `isInfixOf` msg)
          T.Right () -> fail ("expected CoreLint failure for " ++ label)
  expectLintErr "CoreLint rejects escaping join point CVar" "CoreLint: escaping join point 900"
    (Core.coreLint (IR.CJoin IR.JoinPure j [] (IR.CInt 1) (IR.CVar j)))
  expectLintErr "CoreLint rejects non-tail jump under CLam" "CoreLint: non-tail jump to join point 900"
    (Core.coreLint (IR.CJoin IR.JoinPure j [] (IR.CInt 1) (IR.CLam p IR.RepPtr (IR.CJump j []))))
  expectLintErr "CoreLint rejects non-tail jump in scrutinee" "CoreLint: non-tail jump to join point 900"
    (Core.coreLint (IR.CJoin IR.JoinPure j [] (IR.CInt 1)
      (IR.CCase (IR.CJump j []) T.Nothing IR.RepPtr [IR.CoreAlt (T.XDefaultPattern T.Nothing) (IR.CInt 0)])))
  expectLintErr "CoreLint rejects arity mismatch at jump" "CoreLint: unsaturated or oversaturated jump 900"
    (Core.coreLint (IR.CJoin IR.JoinPure j [(IR.RepPtr, p)] (IR.CVar p) (IR.CJump j [])))
  expectLintErr "CoreLint rejects unbound jump" "CoreLint: unbound join point 900"
    (Core.coreLint (IR.CJump j []))
  expectLintErr "CoreLint rejects JoinST in Pure context (P0-4)" "CoreLint: invalid joinrec context"
    (Core.coreLint (IR.CJoinRec IR.JoinST [(j, [(IR.RepPtr, p)], IR.CJump j [IR.CVar p])] (IR.CJump j [IR.CInt 0])))
  expectLintErr "CoreLint rejects JoinST inside unrun PSTBind in Pure context (P0-4)" "CoreLint: invalid joinrec context"
    (Core.coreLint
      (IR.mkApp (IR.CPrim T.PSTBind)
        [ IR.CJoinRec IR.JoinST [(j, [(IR.RepPtr, p)], IR.CJump j [IR.CVar p])] (IR.CJump j [IR.CInt 0]),
          IR.CLam x IR.RepPtr (IR.CApp (IR.CPrim T.PSTReturn) (IR.CVar x))
        ]))
  expectLintErr "CoreLint rejects JoinIO directly in Pure context (P0-3)" "CoreLint: invalid joinrec context"
    (Core.coreLint (IR.CJoinRec IR.JoinIO [(j, [(IR.RepPtr, p)], IR.CJump j [IR.CVar p])] (IR.CJump j [IR.CInt 0])))
  expectLintErr "CoreLint rejects non-direct PIOBind continuation jumping to outer JoinIO (P0-6)" "CoreLint: non-tail jump to join point 900"
    (Core.coreLint
      (IR.mkApp (IR.CPrim T.PIOBind)
        [ IR.mkApp (IR.CPrim T.PNewByteArray) [IR.CInt 1, IR.CInt 0],
          IR.CLam x IR.RepPtr
            (IR.CJoinRec IR.JoinIO
              [(j, [(IR.RepPtr, p)],
                IR.mkApp (IR.CPrim T.PIOBind)
                  [ IR.CJoin IR.JoinPure (name 903) []
                      (IR.mkApp (IR.CPrim T.PNewByteArray) [IR.CInt 1, IR.CInt 0])
                      (IR.CJump (name 903) []),
                    IR.CLam (name 904) IR.RepPtr (IR.CJump j [IR.CVar p])
                  ])]
              (IR.CJump j [IR.CInt 0]))
        ]))
  -- Positive P0-4 / P0-6 / P1-1 CoreLint + Codegen (lint ON and production lint OFF) controls:
  let p04Prog =
        lam 910
          (IR.CLetRec
            [(name 911, IR.RepPtr,
              lam 912
                (choose (prim T.PEqInt [var 912, IR.CInt 0])
                  (prim T.PSTReturn [var 912])
                  (app (var 911) (prim T.PSubInt [var 912, IR.CInt 1]))))]
            (prim T.PSTBind
              [ app (var 911) (var 910),
                lam 913 (prim T.PSTReturn [prim T.PAddInt [var 913, IR.CInt 1]])
              ]))
      p04Core = Core.optimizeCore IntSet.empty p04Prog
  check "P0-4 unrun ST binder passes CoreLint without JoinST leak" True
    (case Core.coreLint p04Core of { T.Right () -> True; _ -> False })
  forM_ [("linted", Codegen.generateCoreLinted), ("prepared", Codegen.generateWorkerProgramWithLint False)] $ \(tag, genFn) ->
    case genFn Build.NoStaticBindings M.empty "" [] False (\_ -> M.empty) True S.empty M.empty M.empty p04Prog of
      T.Left err -> fail ("P0-4 codegen (" ++ tag ++ ") failed: " ++ H.unpack err)
      T.Right (_, chunks, _, _) ->
        let ir = unlines (map H.unpack chunks)
         in check ("P0-4 (" ++ tag ++ ") emits no joinrec.st. outside runST") False ("joinrec.st." `isInfixOf` ir)
  let mkBigByteArr v = prim T.PNewByteArray [IR.CInt 1, iterate addOne v !! 28]
      p06Prog =
        lam 920
          (prim T.PIOBind
            [ prim T.PNewByteArray [IR.CInt 1, IR.CInt 0],
              lam 921
                (IR.CLetRec
                  [(name 922, IR.RepPtr,
                    lam 923
                      (choose (prim T.PEqInt [var 923, IR.CInt 0])
                        (prim T.PIOReturn [IR.CInt 7])
                        (prim T.PSeq
                          [ var 923,
                            prim T.PIOBind
                              [ choose (prim T.PLtInt [var 923, IR.CInt 5])
                                  (choose (prim T.PEqInt [var 923, IR.CInt 3])
                                    (prim T.PNewByteArray [IR.CInt 1, IR.CInt 0])
                                    (mkBigByteArr (var 923)))
                                  (mkBigByteArr (var 923)),
                                lam 924 (app (var 922) (prim T.PSubInt [var 923, IR.CInt 1]))
                              ]
                          ])))]
                  (app (var 922) (var 920)))
            ])
      p06Core = Core.optimizeCore IntSet.empty p06Prog
  check "P0-6 >24-node branching direct IO preserves CoreLint" True
    (case Core.coreLint p06Core of { T.Right () -> True; _ -> False })
  forM_ [("linted", Codegen.generateCoreLinted), ("prepared", Codegen.generateWorkerProgramWithLint False)] $ \(tag, genFn) ->
    case genFn Build.NoStaticBindings M.empty "" [] False (\_ -> M.empty) True S.empty M.empty M.empty p06Prog of
      T.Left err -> fail ("P0-6 codegen (" ++ tag ++ ") failed: " ++ H.unpack err)
      T.Right (_, chunks, _, _) ->
        let ir = unlines (map H.unpack chunks)
         in check ("P0-6 (" ++ tag ++ ") retains joinrec.io. loop") True ("joinrec.io." `isInfixOf` ir)
  let p11Prog =
        IR.CLetRec
          [(name 930, IR.RepPtr,
            lam 931
              (choose (prim T.PEqInt [var 931, IR.CInt 0])
                (IR.CInt 7)
                (app (var 930)
                  (IR.CLetRec
                    [(name 932, IR.RepPtr,
                      lam 933
                        (choose (prim T.PLtInt [var 933, IR.CInt 0])
                          (prim T.PPanic [IR.CString "bad"])
                          (choose (prim T.PEqInt [var 933, IR.CInt 0])
                            (prim T.PSubInt [var 931, IR.CInt 1])
                            (app (var 932) (prim T.PSubInt [var 933, IR.CInt 1])))))]
                    (app (var 932) (IR.CInt 1))))))]
          (app (var 930) (IR.CInt 10))
  forM_ [("linted", Codegen.generateCoreLinted), ("prepared", Codegen.generateWorkerProgramWithLint False)] $ \(tag, genFn) ->
    case genFn Build.NoStaticBindings M.empty "" [] False (\_ -> M.empty) True S.empty M.empty M.empty p11Prog of
      T.Left err -> fail ("P1-1 codegen (" ++ tag ++ ") failed: " ++ H.unpack err)
      T.Right (_, chunks, _, _) ->
        let ir = unlines (map H.unpack chunks)
         in check ("P1-1 (" ++ tag ++ ") preserves musttail on recursive worker with local JoinRec arg") True
              ("musttail call ptr @mlf.worker.930(" `isInfixOf` ir)
  -- P1 #5: CoreTailWW (ParamAbsent ReturnBoxed) and ReturnDouble preserve self musttail when a tail-call arg contains JoinRec.
  let p15BoxedProg =
        IR.CLetRec
          [(name 935, IR.RepPtr,
            lam 936
              (lam 937
                (choose (prim T.PEqInt [var 936, IR.CInt 0])
                  (IR.CInt 7)
                  (app
                    (app (var 935)
                      (IR.CLetRec
                        [(name 938, IR.RepPtr,
                          lam 939
                            (choose (prim T.PLtInt [var 939, IR.CInt 0])
                              (prim T.PPanic [IR.CString "bad"])
                              (choose (prim T.PEqInt [var 939, IR.CInt 0])
                                (prim T.PSubInt [var 936, IR.CInt 1])
                                (app (var 938) (prim T.PSubInt [var 939, IR.CInt 1])))))]
                        (app (var 938) (IR.CInt 1))))
                    (IR.CInt 0)))))]
          (app (app (var 935) (IR.CInt 10)) (IR.CInt 0))
  forM_ [("linted", Codegen.generateCoreLinted), ("prepared", Codegen.generateWorkerProgramWithLint False)] $ \(tag, genFn) ->
    case genFn Build.NoStaticBindings M.empty "" [] False (\_ -> M.empty) True S.empty M.empty M.empty p15BoxedProg of
      T.Left err -> fail ("P1 #5 CoreTailWW codegen (" ++ tag ++ ") failed: " ++ H.unpack err)
      T.Right (_, chunks, _, _) ->
        let ir = unlines (map H.unpack chunks)
         in check ("P1 #5 CoreTailWW (" ++ tag ++ ") preserves musttail on @mlf.result.935 with JoinRec arg") True
              ("musttail call ptr @mlf.result.935(" `isInfixOf` ir)
  let p15DoubleProg =
        IR.CLetRec
          [(name 990, IR.RepPtr,
            lam 991
              (lam 992
                (prim T.PSeq
                  [ var 992,
                    choose (prim T.PEqInt [var 991, IR.CInt 0])
                      (var 992)
                      (app
                        (app (var 990)
                          (IR.CLetRec
                            [(name 993, IR.RepPtr,
                              lam 994
                                (choose (prim T.PLtInt [var 994, IR.CInt 0])
                                  (prim T.PPanic [IR.CString "bad"])
                                  (choose (prim T.PEqInt [var 994, IR.CInt 0])
                                    (prim T.PSubInt [var 991, IR.CInt 1])
                                    (app (var 993) (prim T.PSubInt [var 994, IR.CInt 1])))))]
                            (app (var 993) (IR.CInt 1))))
                        (prim T.PAddDouble [var 992, IR.CDouble 1.0]))
                  ])))]
          (app (app (var 990) (IR.CInt 10)) (IR.CDouble 0.0))
  forM_ [("linted", Codegen.generateCoreLinted), ("prepared", Codegen.generateWorkerProgramWithLint False)] $ \(tag, genFn) ->
    case genFn Build.NoStaticBindings M.empty "" [] False (\_ -> M.empty) True S.empty M.empty M.empty p15DoubleProg of
      T.Left err -> fail ("P1 #5 ReturnDouble codegen (" ++ tag ++ ") failed: " ++ H.unpack err)
      T.Right (_, chunks, _, _) ->
        let ir = unlines (map H.unpack chunks)
         in check ("P1 #5 ReturnDouble (" ++ tag ++ ") preserves musttail on @mlf.result.990 with JoinRec arg") True
              ("musttail call double @mlf.result.990(" `isInfixOf` ir)
  -- Non-CLam bind continuations normalized to CLam via trySink or branch folding
  -- (tested from CoreExpr through CoreLint, linted chains=True, and actual generatePreparedProgram):
  let genBindCases prog =
        [ ( "linted-chains",
            case Codegen.generateCoreLinted Build.NoStaticBindings M.empty "" [] True Codegen.recursiveWorkerAliases True S.empty M.empty M.empty prog of
              T.Left err -> T.Left err
              T.Right (_, chunks, _, _) -> T.Right (unlines (map H.unpack chunks))
          ),
          ( "prepared-chains",
            case Codegen.generatePreparedProgram True S.empty M.empty M.empty prog of
              T.Left err -> T.Left err
              T.Right (_, chunks) -> T.Right (unlines (map H.unpack chunks))
          )
        ]
      bindSinkSTProg =
        lam 940
          (prim T.PRunST
            [ prim T.PSTBind
                [ prim T.PSTReturn [var 940],
                  IR.CLetRec
                    [(name 941, IR.RepPtr,
                      lam 942
                        (choose (prim T.PEqInt [var 942, IR.CInt 0])
                          (prim T.PSTReturn [IR.CInt 7])
                          (app (var 941) (prim T.PSubInt [var 942, IR.CInt 1]))))]
                    (lam 943 (app (var 941) (prim T.PAddInt [var 943, IR.CInt 1])))
                ]
            ])
      bindSinkIOProg =
        lam 950
          (prim T.PIOBind
            [ prim T.PIOReturn [var 950],
              IR.CLetRec
                [(name 951, IR.RepPtr,
                  lam 952
                    (choose (prim T.PEqInt [var 952, IR.CInt 0])
                      (prim T.PSeq [var 952, prim T.PIOReturn [IR.CInt 7]])
                      (app (var 951) (prim T.PSubInt [var 952, IR.CInt 1]))))]
                (lam 953 (app (var 951) (prim T.PAddInt [var 953, IR.CInt 1])))
            ])
      bindIfSTProg =
        lam 960
          (prim T.PRunST
            [ prim T.PSTBind
                [ IR.CLetRec
                    [(name 961, IR.RepPtr,
                      lam 962
                        (choose (prim T.PEqInt [var 962, IR.CInt 0])
                          (prim T.PSTReturn [IR.CInt 7])
                          (app (var 961) (prim T.PSubInt [var 962, IR.CInt 1]))))]
                    (app (var 961) (var 960)),
                  choose (IR.CBool True)
                    (lam 963 (prim T.PSTReturn [var 963]))
                    (lam 964 (prim T.PSTReturn [IR.CInt 9]))
                ]
            ])
  forM_
    [ ("bind-sink-st", bindSinkSTProg, "joinrec.st."),
      ("bind-sink-io", bindSinkIOProg, "joinrec.io."),
      ("bind-if-st", bindIfSTProg, "joinrec.st.")
    ]
    $ \(label, prog, needle) -> do
      let optCore = Core.optimizeCore IntSet.empty prog
      check (label ++ " passes CoreLint") True
        (case Core.coreLint optCore of { T.Right () -> True; _ -> False })
      forM_ (genBindCases prog) $ \(tag, res) ->
        case res of
          T.Left err -> fail (label ++ " codegen (" ++ tag ++ ") failed: " ++ H.unpack err)
          T.Right ir -> check (label ++ " (" ++ tag ++ ") emits " ++ needle) True (needle `isInfixOf` ir)

knownConstructorFoldChecks = do
  let n i = T.XName i "same spelling"
      v i = IR.CVar (n i)
      app = IR.mkErasedApp
      lam i = IR.mkLam [(n i, IR.RepPtr)]
      prim op = foldl app (IR.CPrim op)
      con tag = foldl app (IR.CCon tag)
      poison message = prim T.PPanic [IR.CString message]
      leaf x = con "Tip" [poison "ignored", x]
      pair a b = con "Fork" [a, b]
      present = T.Just . n
      arm tag fields = IR.CoreAlt (T.XConstructorPattern tag fields)
      base = arm "Tip" [T.Nothing, present 4] (v 4)
      step left right = arm "Fork" [present 5, present 6]
        (prim T.PSubInt [app (v 1) (v left), app (v 1) (v right)])
      rule branches = lam 2 (IR.CCase (v 2) T.Nothing IR.RepPtr branches)
      function = rule [base, step 6 5]
      use tree = IR.CLetRec [(n 1, IR.RepPtr, function)] (app (v 1) tree)
      int = T.Applied "Int" []
      tree = T.Applied "Tree" []
      ds = [T.DataDecl "Tree" [] [T.ConstructorDecl "Tip" [int, int], T.ConstructorDecl "Fork" [tree, tree]]]
  env <- case Data.validateDeclarations ds of
    T.Right ok -> pure ok
    T.Left why -> fail (H.unpack why)
  let run expr = case Runtime.integer (Runtime.evaluate env (Runtime.REnv M.empty) expr) of
        T.Left why -> Left (H.unpack why)
        T.Right value -> Right value
  forM_ [(pair (leaf (IR.CInt minBound)) (leaf (IR.CInt 9)), Right (9 - minBound)),
         (pair (leaf (poison "left")) (leaf (poison "right")), Left "right")] $ \(subject, expected) ->
    forM_ [use subject, Optimize.optimizeChecked (use subject)] $ \term -> check "constructor fold demand" expected (run term)
  let identity i = app (lam i (v i))
      consumer alias = identity 30 (lam 2
        (IR.CLet (n alias) IR.RepPtr (identity 31 (v 2)) (IR.CCase (v alias) T.Nothing IR.RepPtr [base, step 6 5])))
      subject = pair (leaf (v 18)) (leaf (v 19))
      bind f body = IR.CLetRec [(n 1, IR.RepPtr, f)] body
      normalized = Optimize.foldScopedFields M.empty
      apply = app (v 1) subject
  check "fold the checked tree before copying its declaration"
    True (X.equalErased (normalized (bind (consumer 3) apply))
      (bind (consumer 3) (prim T.PSubInt [v 19, v 18])))
  let shadowed = bind (consumer 3) (lam 1 apply)
  check "early fold respects a rebound function" True (X.equalErased shadowed (normalized shadowed))
  case Optimize.constructorFold (n 1) (consumer 1) of
    T.Nothing -> pure ()
    _ -> fail "an argument alias shadowed the recursive name"
  case Optimize.constructorFold (n 1) function of
    T.Just rules -> do
      let subject = pair (leaf (v 18)) (leaf (v 19))
      case Optimize.foldKnownConstructor rules subject of
        T.Just reduced -> check "resolved fold operands" True (X.equalErased (prim T.PSubInt [v 19, v 18]) reduced)
        _ -> fail "statically known fold was missed"
      case Optimize.foldKnownConstructor rules (pair (v 8) (leaf (v 19))) of
        T.Nothing -> pure ()
        _ -> fail "unspecified subtree collapsed"
    _ -> fail "missing recursive constructor fold"
  do
    let fn i=T.XName i "operator"
        ref i=IR.CVar (fn i)
        pair h t=app (app (ref 22) (ref h)) t
        table=M.fromList Optimize.compareName [(fn 22,Optimize.ComposesFunctions),
          (fn 30,Optimize.TranslatesBy maxBound),(fn 31,Optimize.TranslatesBy 1)]
        chain=pair 30 (pair 31 (ref 31))
        result=app (app (IR.CPrim T.PAddInt) (ref 45)) (IR.CInt (minBound+1))
        (optimized,seed)=Optimize.runFresh (Optimize.constructorApplications table (app chain (ref 45))) 78
    check "verified composition chain preserves its binder and wrapping offset"
      (True,78) (X.equalErased result optimized,seed)
    check "unknown callback keeps ordinary composition semantics" True
      (case Optimize.translationChain table (pair 99 (ref 31)) of T.Just T.Nothing->True;_->False)
  let select count index values = Optimize.foldKnownConstructor
        (M.singleton "Box" (count,Optimize.ReturnField index))
        (foldl app (IR.CCon "Box") values)
  forM_ [0..4] $ \size -> do
    let values = take size (map IR.CInt [10..])
    forM_ [-1..size] $ \index -> case select (fromIntegral size) (fromIntegral index) values of
      T.Just (IR.CInt value) -> check "constructor field index follows source order"
        True (index >= 0 && index < size && value == fromIntegral (index+10))
      T.Nothing -> check "out-of-range constructor field" True (index < 0 || index >= size)
      _ -> fail "unexpected constructor field"
    case select (fromIntegral size+1) (error "unused index") (replicate size (error "unused field")) of
      T.Nothing -> pure ()
      _ -> fail "wrong constructor arity accepted"
  let hiddenType = error "erasure evaluated a type annotation"
      hidden value = T.XTypeApp (T.XWithData (error "erasure evaluated declarations") value) hiddenType
      ttag name = foldl (\f a -> hidden (T.XApp (hidden f) a)) (T.XConstructor name [])
      keep a = ttag "One" [error "unused constructor field",a]
      foldFields = M.fromList H.v_compareString
        [("One",(2,Optimize.ReturnField 1)),("Both",(2,Optimize.CombineFields T.PSubInt 1 0))]
      tree = ttag "Both" [keep (hidden (T.XIntTerm 17)),keep (T.XIntTerm 39)]
      typedResult = Optimize.foldTypedConstructor foldFields tree
      original = Optimize.foldKnownConstructor foldFields (X.erase tree)
  case (original,typedResult) of
    (T.Just old,T.Just new) -> check "typed constructor fold keeps selected fields and skips type evidence"
      True (X.equalErased old new && X.equalErased new (prim T.PSubInt [IR.CInt 39,IR.CInt 17]))
    _ -> fail "typed constructor field was lost"
  let literalTags = M.fromList H.v_compareString [("End",(40,0)),("Cell",(41,2)),("Row",(42,2))]
      make name fields = foldl app (IR.CCon name) fields
      row i = make "Row" [IR.CInt i, IR.CInt (i*i+3)]
      cell i rest = make "Cell" [row i, rest]
  forM_ [2,127,128,129,257] $ \size -> do
    let term = foldr cell (IR.CCon "End") [1..size]
    case Codegen.generate literalTags term of
      T.Left err -> fail (H.unpack err)
      T.Right (_,chunks) -> do
        let bodies = lines (unlines (map H.unpack chunks))
            prefixes = filter (isInfixOf "define private ptr @mlf.constructor.prefix.") bodies
        check "closed constructor chunks are bounded and pass their tail explicitly"
          (fromIntegral size `div` 128) (length prefixes)
  let columns size = foldr cell (IR.CCon "End") [1..size]
      expectedWords size = concat [[2*i+1, 2*(i*i+3)+1] | i <- reverse [1..size]]
  forM_ [7,8,31] $ \size -> case Codegen.generate literalTags (columns size) of
    T.Left err -> fail (H.unpack err)
    T.Right (_,chunks) -> do
      let linesIR = lines (unlines (map H.unpack chunks))
          tables = filter (isInfixOf " = private unnamed_addr constant [") linesIR
          wordsIR = "[" ++ concat (zipWith (++) ("" : repeat ", ")
                    ["i64 " ++ show word | word <- expectedWords size]) ++ "], align 8"
      check "homogeneous rows use their exact tagged words in construction order"
        (if size < 8 then 0 else 1) (length (filter (isInfixOf wordsIR) tables))
      check "the binary row loop is emitted only when used" (size >= 8)
        (any (isInfixOf "define private ptr @mlf.construct.rows.2(") linesIR)
  let arithmetic i rest = make "Cell" [make "Row" [IR.CInt i,IR.CInt (3*i+1)],rest]
  forM_ [7,8,31,129,513] $ \size -> do
    let term = foldr arithmetic (IR.CCon "End") [1..size]
    case Codegen.generate literalTags term of
      T.Left err -> fail (H.unpack err)
      T.Right (_,chunks) -> do
        let ir = unlines (map H.unpack chunks)
            args = "call ptr @mlf.construct.strides.2(i64 " ++ show (2*size+1) ++
              ", i64 " ++ show (6*size+3) ++ ", i64 -2, i64 -6, i64 " ++ show size ++
              ", i64 42, i64 41, ptr "
        check "arithmetic rows retain tagged tail-to-head strides across chunks"
          (size >= 8) (args `isInfixOf` ir)
        check "an arithmetic run uses no table storage" False (" = private unnamed_addr constant [" `isInfixOf` ir)
  let hi = 4611686018427387903
      lo = -4611686018427387904
      first = Codegen.LiteralRow 42 [2*(hi-1)+1, 1]
      more = foldr (\n rest -> make "Cell" [make "Row" [IR.CInt n,IR.CInt 0],rest])
        (IR.CCon "End") ([hi] ++ [lo..lo+5])
  case Codegen.rowProgression literalTags "Cell" first more of
    T.Just (Codegen.RowProgression count last steps (IR.CCon end)) ->
      check "tagged progressions wrap between the signed compact Int boundaries"
        (8, [2*(lo+5)+1,1], [-2,0], "End") (count,last,steps,H.unpack end)
    _ -> fail "wrapping constructor progression"
  let wordView term = case Codegen.literalRow literalTags term of
        T.Just (Codegen.LiteralRow tag fields) -> Just (tag, fields)
        T.Nothing -> Nothing
  check "mixed compact tags keep their immediate pointer bits" (Just (42,[6,324]))
    (wordView (make "Row" [IR.CBool True,IR.CCon "End"]))
  check "signed compact boundaries encode exactly" (Just (42,[minBound+1,maxBound]))
    (wordView (make "Row" [IR.CInt (-4611686018427387904),IR.CInt 4611686018427387903]))
  let permitted = Codegen.literalConstructorField literalTags
  forM_ [(True,row 1),(True,make "Row" [IR.CCon "End",IR.CBool False]),
         (False,make "Row" [IR.CInt maxBound,IR.CInt 0]),(False,make "Row" [IR.CInt 1]),
         (False,make "Unknown" [IR.CInt 1,IR.CInt 2]),
         (False,make "Row" [v 17, IR.CInt 2])] $ \(expected,term) ->
    check "only closed compact constructor fields can be postponed" expected (permitted term)
  forM_ [0..4::Int] $ \arity -> do
    let dynamicExample = lam 1 (foldl app (IR.CCon "Box") (replicate arity (v 1)))
        staticExample = foldl app (IR.CCon "Box") (replicate arity (IR.CInt 3))
        table = M.singleton "Box" (31,fromIntegral arity)
    case Codegen.generate table dynamicExample of
      T.Left message -> fail (H.unpack message)
      T.Right (_,chunks) -> do
        let ir = unlines (map H.unpack chunks)
            defined symbol = ("define private ptr @" ++ symbol ++ "(") `isInfixOf` ir
        forM_ [("mlf.allocate.constructor",arity > 0),("mlf.construct.1",arity == 1),
               ("mlf.construct.2",arity == 2),("mlf.construct.wide",arity > 2)] $ \(symbol,needed) ->
          check ("LLVM emits " ++ symbol ++ " for dynamic constructor arity") needed (defined symbol)
    case Codegen.generate table staticExample of
      T.Left message -> fail (H.unpack message)
      T.Right (_,chunks) -> do
        let ir = unlines (map H.unpack chunks)
            defined symbol = ("define private ptr @" ++ symbol ++ "(") `isInfixOf` ir
            expectedTag
              | arity == 1 = "{ i64 " ++ show (31 * 65536 + 268 :: Int) ++ ", ptr inttoptr (i64 7 to ptr) }, align 16"
              | arity == 2 = "{ i64 " ++ show (31 * 65536 + 524 :: Int) ++ ", ptr inttoptr (i64 7 to ptr), ptr inttoptr (i64 7 to ptr), i64 0 }, align 16"
              | arity > 2  = "{ i64 " ++ show (31 * 65536 + arity * 256 + 12 :: Int) ++ ", [" ++ show arity ++ " x ptr]"
              | otherwise  = ""
        check "closed constant constructors emit no dynamic allocator" False (defined "mlf.allocate.constructor")
        check "closed non-nullary constructors emit static .rodata globals" (arity > 0)
          ("= private local_unnamed_addr constant " `isInfixOf` ir && "@mlf.ctor.const." `isInfixOf` ir)
        if arity > 0
          then check "closed static constructor uses exact ABI v10 header and align 16" True
                 (expectedTag `isInfixOf` ir && "getelementptr inbounds (i8, ptr @mlf.ctor.const." `isInfixOf` ir)
          else pure ()
  let staticTable = M.fromList H.v_compareString [("Box",(31,1)),("Pair",(32,2))]
      dedupTerm =
        IR.CLet (n 1) IR.RepPtr (make "Box" [IR.CInt 3]) $
        IR.CLet (n 2) IR.RepPtr (make "Box" [IR.CInt 3]) $
        make "Pair" [v 1, v 2]
  case Codegen.generate staticTable dedupTerm of
    T.Left message -> fail (H.unpack message)
    T.Right (_,chunks) -> do
      let ir = unlines (map H.unpack chunks)
          ctorDefs = length (filter (" = private local_unnamed_addr constant " `isInfixOf`) (lines ir))
      check "acyclic static lets deduplicate identical constructors into .rodata" 2 ctorDefs
      check "acyclic static lets emit no dynamic constructor or thunk" False
        ("call ptr @mlf.construct." `isInfixOf` ir || "call ptr @mlf.thunk.inline(" `isInfixOf` ir)
  let cyclicTerm = IR.CLetRec [(n 1, IR.RepPtr, make "Box" [v 1])] (v 1)
  case Codegen.generate staticTable cyclicTerm of
    T.Left message -> fail (H.unpack message)
    T.Right (_,chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "cyclic letrec constructors never promote to .rodata" False ("@mlf.ctor.const." `isInfixOf` ir)
      check "cyclic letrec constructors retain dynamic allocation" True ("call ptr @mlf.construct.1(" `isInfixOf` ir)
  let doubleTerm = make "Pair"
        [make "Pair" [IR.CDouble 0.0, IR.CDouble (-0.0)],
         make "Pair" [IR.CDouble 1.5, IR.CDouble 1.5]]
  case Codegen.generate staticTable doubleTerm of
    T.Left message -> fail (H.unpack message)
    T.Right (_,chunks) -> do
      let ir = unlines (map H.unpack chunks)
          doubleDefs = length (filter (\l -> take 18 l == "@mlf.double.const." && " = private local_unnamed_addr constant { i32, i32, double, i64, i64 } { i32 14, i32 0, double " `isInfixOf` l) (lines ir))
      check "static doubles distinguish +0.0/-0.0 and deduplicate equal bits" 3 doubleDefs
      check "static doubles avoid runtime @mlf_double calls" False ("call ptr @mlf_double(" `isInfixOf` ir)
  let wrappedStr = app (IR.CPrim T.PTextFromChars) (app (IR.CPrim T.PTextToChars) (IR.CString "rodata"))
      strTerm = make "Pair" [IR.CString "rodata", wrappedStr]
  case Codegen.generate staticTable strTerm of
    T.Left message -> fail (H.unpack message)
    T.Right (_,chunks) -> do
      let ir = unlines (map H.unpack chunks)
          strVals = length (filter (".value = private global { i32, i32, i64, ptr, ptr } { i32 8," `isInfixOf`) (lines ir))
      check "OverloadedStrings round-trip folds and deduplicates static strings" 1 strVals
      check "static string constructors promote into .rodata without thunks" True
        ("@mlf.ctor.const." `isInfixOf` ir && not ("call ptr @mlf.thunk.inline(" `isInfixOf` ir))
  let evidence x = T.XWithData (error "unused data") (T.XTypeApp x (error "unused computation"))
      tags h args = foldl (\f a -> evidence (T.XApp f a)) (evidence h) args
      select n at term = Optimize.typedConstructorFields
        (\_ count field -> if count == n then field at else T.Nothing) term
  forM_ [0..5] $ \n -> do
    let args = [T.XIntTerm (i+10) | i <- [0..n-1]]
        term = tags (T.XConstructor "Wrapped" (error "unused type arguments")) args
    forM_ [-1..n] $ \i -> case select n i term of
      T.Just (T.XIntTerm v) -> check "typed constructor fields stay in application order"
        True (i >= 0 && i < n && v == i+10)
      T.Nothing -> check "typed constructor field bounds" True (i < 0 || i >= n)
      _ -> fail "unexpected typed field"
  let lazyPair = tags (T.XConstructor "Pair" []) [error "unused first field",T.XIntTerm 72]
  case select 2 1 lazyPair of
    T.Just (T.XIntTerm v) -> check "typed binary field leaves its neighbor lazy" 72 v
    _ -> fail "missing second typed field"
  let sumRules = M.fromList H.v_compareString
        [("Tip",(2,Optimize.ReturnField 1)),("Fork",(2,Optimize.CombineFields T.PAddInt 0 1))]
      affine coefficient amount = prim T.PAddInt [prim T.PMulInt [v 19,IR.CInt coefficient],IR.CInt amount]
      subjectAt a b = pair (leaf (affine a 13)) (pair (leaf (affine b (-7))) (leaf (v 19)))
  forM_ [(0,0),(2,-3),(maxBound,1),(minBound,-1)] $ \(a,b) -> do
    let scale = a+b+1
        scaled = if scale == 1 then v 19 else prim T.PMulInt [v 19,IR.CInt scale]
    case Optimize.foldKnownConstructor sumRules (subjectAt a b) of
      T.Just value -> check "wrapped affine constructor fold retains the input binder and exact offset"
        True (X.equalErased value (prim T.PAddInt [scaled,IR.CInt 6]))
      _ -> fail "known constructor fold was missed"
  case Optimize.constructorFold (n 1) (rule [base, step 6 6]) of
    T.Nothing -> pure ()
    _ -> fail "duplicate recursive field in constructor fold"

-- Record calls on arbitrary higher-order functions rather than assuming
-- the two polymorphic operations cancel or inspecting their implementations.
data CallTrace = Calls String | TraceFunction (CallTrace -> CallTrace)

segmentedContinuationChecks = do
  let checked (T.Left message) = fail (H.unpack message)
      checked (T.Right value) = pure value
      int = T.XCon "Int" []
      name i = T.XName i "same"
      callback = name 0
      input = name 1
      owner = name 2
      callbackAt value = T.XApp (T.XVarTerm callback) value
      chain count seed = foldr (\i tail -> callbackAt (T.XAbs (name i) int tail)) seed [4..count+3]
      declaration rhs = T.XLet owner (T.XAbs input int rhs) (T.XConstructor "()" [])
      callbackTy = T.XArrow (T.XArrow int int) int
      ps = [(callback,callbackTy)]
      applied body seed = T.XApp
        (T.XAbs callback callbackTy (T.XApp body (T.XIntTerm seed)))
        (T.XAbs (name 3) (T.XArrow int int) (T.XApp (T.XVarTerm (name 3)) (T.XIntTerm 29)))
      -- The last callback reads the first callback's parameter. Its helper
      -- must stay within that first lambda, even when every hint is equal.
      captured = callbackAt (T.XAbs (name 64) int (chain 10 (T.XVarTerm (name 64))))
  env <- checked (Open.environment [])
  original <- checked (Open.check env ps (declaration captured))
  term <- case Source.segmentCheckedContinuations 3 original of
    T.Nothing -> fail "missed checked callback chain"
    T.Just t -> pure t
  compact <- checked (Open.normalize original term)
  let run fragment = case Open.body fragment of
        T.XLet _ rhs _ -> checked (Runtime.integer (Runtime.evaluate (Open.dataEnvironment env)
          (Runtime.REnv M.empty) (X.erase (applied rhs 83))))
        _ -> fail "changed declaration form"
  run original >>= check "ordinary continuation scope" 29
  run compact >>= check "segmentation preserves a captured callback parameter" 29
  rechecked <- checked (Source.canonicalCheckedOpen original)
  check "a previously admitted continuation keeps its fingerprint"
    (H.unpack (Open.fingerprint original)) (H.unpack (Open.fingerprint rechecked))
  deep <- checked (Open.check env ps (declaration (chain 8200 (T.XVarTerm input))))
  case W.planGraph W.defaultLimits [Open.bodyValue deep] of
    T.Left e | H.unpack e == "binary graph depth limit exceeded" -> pure ()
    _ -> fail "unsegmented continuation should exceed the ordinary graph depth"
  bounded <- checked (Source.canonicalCheckedOpen deep)
  _ <- checked (Open.audit bounded)
  graph <- checked (W.planGraph W.defaultLimits [Open.bodyValue bounded])
  stats <- checked (W.graphResourceStats graph)
  unless (W.resourceDepth stats < 1024) (fail "checked continuation still has an unbounded spine")

factoredCallChecks = do
  let checked (T.Left e) = fail (H.unpack e)
      checked (T.Right value) = pure value
      carrier t = T.XCon "Carrier" [t]
      int = T.XCon "Int" []
      xv = T.XTyVar 6
      var = T.XVar xv
      poly x y = T.XForall xv T.XBot (T.XArrow x y)
      wrap = T.XName 2 "mapLayer"
      peel = T.XName 4 "mapLayer"
      arg = T.XName 8 "value"
      owner = T.XName 30 "entry"
      ps = [(wrap,poly var (carrier var)),(peel,poly (carrier var) var)]
      source n m = let tys = iterate carrier int
                       apply f ty t = T.XApp (T.XTypeApp (T.XVarTerm f)
                         (T.XThen (T.XInner (T.XBottom ty)) T.XElim)) t
                       inner = foldl (flip (apply wrap)) (T.XVarTerm arg) (take n tys)
                       rhs = foldr (apply peel) inner (take m (drop (n-m) tys))
                   in T.XLet owner (T.XAbs arg int rhs) (T.XConstructor "()" [])
      apply (TraceFunction f) a = f a
      apply _ _ = error "trace applied a scalar"
      interpret env term = case term of
        IR.CVar x -> env Map.! X.nameId x
        IR.CLam x _ b -> TraceFunction (\v -> interpret (Map.insert (X.nameId x) v env) b)
        IR.CApp f a -> apply (interpret env f) (interpret env a)
        IR.CLet x _ v b -> interpret (Map.insert (X.nameId x) (interpret env v) env) b
        _ -> error "unexpected form in factored call trace"
      marker label = TraceFunction (\v -> case v of
        Calls rest -> Calls (label:rest)
        _ -> error "trace operator received a function")
      order t = case X.erase t of
        IR.CLet _ _ rhs _ -> case apply (interpret (Map.fromList
          [(X.nameId wrap,marker 'h'),(X.nameId peel,marker 'u')]) rhs) (Calls "") of
            Calls result -> result
            _ -> error "trace returned a function"
        _ -> error "expected a declaration"
  env <- checked (Open.environment [T.DataDecl "Carrier" ["a"] [T.ConstructorDecl "MakeCarrier" [T.Parameter "a"]]])
  forM_ [1,2,3,7,8,19,60] $ \n -> do
    original <- checked (Open.check env ps (source n n))
    compact <- case Source.factorCheckedCalls original of
      T.Just term -> checked (Open.normalize original term)
      T.Nothing -> fail "checked unary polymorphic application pair was missed"
    check "factoring preserves the order and multiplicity of unrelated functions"
      (replicate n 'u' ++ replicate n 'h') (order (Open.body compact))
    let exports fragment = [(X.nameId name,H.unpack (Pretty.prettyType ty)) | (name,ty) <- Open.bindings fragment]
    check "factoring keeps the checked declaration interface" (exports original) (exports compact)
    admitted <- checked (Source.canonicalCheckedOpen original)
    check "small previously admissible checked fragments preserve their fingerprints"
      (H.unpack (Open.fingerprint original)) (H.unpack (Open.fingerprint admitted))
  mismatch <- checked (Open.check env ps (source 7 6))
  case Source.factorCheckedCalls mismatch of
    T.Nothing -> pure ()
    _ -> fail "different counts were factored"

checkedOpenProofGeometryChecks :: IO ()
checkedOpenProofGeometryChecks = do
  let checked (T.Left message) = fail (H.unpack message)
      checked (T.Right value) = pure value
      x = T.XTyVar 0
      y = T.XTyVar 1
      outer = T.XTyVar 2
      seed = T.XName 5 "seed"
      int = T.XCon "Int" []
      scheme = T.XForall x T.XBot (T.XForall y T.XBot (T.XArrow (T.XVar x) (T.XVar y)))
      arg ty = T.XThen (T.XInner (T.XBottom ty)) T.XElim
      proof = T.XThen (arg int) (arg (T.XVar outer))
      body = T.XTypeApp (T.XVarTerm seed) proof
      term count = T.XLet (T.XName 6 "owner") (T.XTypeAbs outer T.XBot
        (foldr (\i rhs -> T.XAbs (T.XName (10+i) "ignored") int rhs) body [1..count]))
        (T.XConstructor "()" [])
      bytes fragment = W.encode W.defaultLimits 8 [Open.bodyValue fragment] >>= checked >>= Prim.byteArrayDigest
  let ordinary = T.XVarTerm seed
      rightSpine = foldr T.XApp ordinary (replicate 12000 ordinary)
      geometry depth t = case Source.finalCheckedTreeGeometry depth t of
        T.Nothing -> []
        T.Just v -> [v]
  check "the geometry walk visits a long right spine of short heads" [False]
    (geometry 16384 rightSpine)
  check "a bounded geometry walk rejects a long tail" [] (geometry 256 rightSpine)
  check "the depth rejection leaves the next unchecked term lazy" []
    (geometry 1 (T.XApp ordinary (error "forced over-budget tail")))
  let separated p = T.XThen (T.XInner p) T.XElim
      nested p = foldr (\_ tail -> separated tail) p [1..6000 :: Int]
  check "deep separated proof wrappers have no adjacent composition" False
    (Source.nestedComposition (nested T.XElim))
  check "deep separated proof wrappers retain the innermost composition" True
    (Source.nestedComposition (nested proof))
  check "the proof editor resumes a deep unchanged application" True
    (case Source.editProofs rightSpine of T.Right T.Nothing -> True; _ -> False)
  let edit n = if n == 2 then T.Left "first" else T.Right T.Nothing
  check "direct edits stop at the first failure" "first"
    (case Source.editItems edit [1,2,error "edited after failure" :: Int] of
       T.Left message -> H.unpack message
       _ -> "unexpected success")
  check "resumed edits restore their prefix in input order" [1,2,3 :: Int]
    (case Source.editItemsFrom edit [3] [2,1] True of
       T.Right (T.Just values) -> values
       _ -> [])
  check "direct binding and alternative edits preserve unchanged children" True
    (case (Source.editBinding (seed,int,rightSpine),
           Source.editAlternative (T.XAlternative (T.XDefaultPattern T.Nothing) ordinary)) of
       (T.Right T.Nothing,T.Right T.Nothing) -> True
       _ -> False)
  env <- checked (Open.environment [])
  -- Three equal argument blocks carry the first pair in the binary forest.
  -- A changed case arm and an unchanged sibling must keep their order.
  let first = T.XName 6 "first"
      second = T.XName 7 "second"
      bool = T.XCon "Bool" []
      three = T.XForall x T.XBot (T.XForall y T.XBot (T.XForall outer T.XBot int))
      before = T.XThen (arg int) (T.XThen (arg bool) (arg int))
      after = T.XThen (T.XThen (arg int) (arg bool)) (arg int)
      apply p = T.XTypeApp ordinary p
      wrap i t = T.XLet (T.XName (20+i) "ignored") (T.XIntTerm i) t
      many p = foldr wrap (apply p) [1..300]
      choice p = T.XCase (T.XIntTerm 0) int
        [T.XAlternative (T.XDefaultPattern T.Nothing) (many p)]
      group p = T.XLetRec [(first,int,choice p),(second,int,T.XVarTerm first)] (T.XConstructor "()" [])
      fragment p = checked (Open.check env [(seed,three)] (group p))
  input <- fragment before
  target <- fragment after
  expectedDigest <- bytes target
  reference <- checked (Source.canonicalOpenPlanned input)
  actual <- checked (Source.canonicalCheckedOpen input)
  forM_ [reference,actual] $ \result -> do
    digest <- bytes result
    check "deep recursive and case edits preserve the expected argument grouping"
      (H.unpack expectedDigest) (H.unpack digest)
    check "deep checked replacements preserve the checked fingerprint"
      (H.unpack (Open.fingerprint target)) (H.unpack (Open.fingerprint result))
  forM_ [0,260] $ \count -> do
    fragment <- checked (Open.check env [(seed,scheme)] (term count))
    check "mixed-height proof crosses only the local traversal depth boundary" (if count == 0 then [True] else [])
      (case Source.finalCheckedTreeGeometry 256 (Open.body fragment) of T.Just v -> [v]; T.Nothing -> [])
    expected <- checked (Source.canonicalOpenPlanned fragment)
    actual <- checked (Source.canonicalCheckedOpen fragment)
    expectedBytes <- bytes expected
    actualBytes <- bytes actual
    check "checked open proof keeps canonical bytes" (H.unpack expectedBytes) (H.unpack actualBytes)
    check "checked open proof keeps its logical fingerprint"
      (H.unpack (Open.fingerprint expected)) (H.unpack (Open.fingerprint actual))

-- A checked open fragment with no composable proofs can retain its
-- original body up to the absolute wire depth and work limits.
openGeometryChecks = do
  checkedOpenProofGeometryChecks
  let depth = W.maxDepth W.defaultLimits
      wrap count t = foldr (\_ child -> W.VNode 8 [child]) t [1..count]
      normal = W.VInt 0
      proof = W.VNode 58 [W.VNode 50 [], W.VNode 58 [W.VNode 50 [], W.VNode 50 []]]
      observe = fmapHost . Source.finalTreeGeometry depth False
      fmapHost T.Nothing = []
      fmapHost (T.Just x) = [x]
  check "deep proof-free open body" [False] (observe (wrap 1024 normal))
  check "nested proof below a deep constructor" [True] (observe (wrap 1024 proof))
  check "final geometry honors the wire depth limit" [] (observe (wrap depth normal))
  let shared glyph = wrap 300 (W.VNode 8 (replicate 40 (W.VText (H.literal (replicate 65536 glyph)))))
  check "deep open bodies charge every UTF-8 occurrence" [[False], []]
    (map (observe . shared) ['x', '😀'])
  let charge text remaining = if H.unpack text == "reject" then T.Nothing else T.Just (remaining-1)
      cursor frames n w = fmapHost (Source.finalGeometryUsing False False charge 12 frames n w False)
      frames = [(1,False,[W.VInt 7,W.VNode 4 [W.VText "ok",W.VNode 58 []],W.VInt 1]),
                (3,True,[W.VNode 58 []])]
  check "geometry resumes the remaining root and charges every sibling"
    [[],[True],[]] [cursor frames 5 10,cursor frames 6 7,cursor frames 6 6]
  check "a rejected child precedes its unevaluated sibling list" []
    (cursor [(1,False,W.VNode 4 [W.VText "reject"] : error "premature sibling demand")] 32 32)
  let proofArgument text = T.XThen (T.XInner (T.XBottom (T.XCon text []))) T.XElim
      headTerm = T.XVarTerm (T.XName (error "geometry forced a binder ID") "f")
      application proof = T.XTypeApp headTerm proof
      payment text rest = let size = Prim.stringUtf8Length text in
        if size > rest then T.Nothing else T.Just (rest - size)
      admission term depth nodes work = case Source.finalGeometryWalk True False payment depth
        (Source.GeometryTerm 1 term (Source.GeometryRoots [])) nodes work False of
          T.Nothing -> Nothing
          T.Just changed -> Just changed
      leafProof = proofArgument "λ😀"
  check "ground geometry counts its UTF-8 name and complete argument-list node"
    [Just False,Nothing,Nothing,Nothing]
    [admission (application leafProof) d n w | (d,n,w) <- [(6,12,19),(5,12,19),(6,11,19),(6,12,18)]]
  check "nested ground proof compositions preserve their original grouping flag" (Just True)
    (admission (application (T.XThen leafProof leafProof)) 7 20 33)
  let incomplete = T.XThen (T.XInner (T.XBottom (T.XCon "λ😀" (error "geometry forced type arguments"))))
        (error "geometry forced the right proof")
  check "a UTF-8 budget failure precedes both type arguments and the right proof" Nothing
    (admission (application incomplete) 6 100 14)
  let cursorHint = T.XVarTerm (T.XName (error "cursor forced binding ID") "λ😀")
      cursorPay expected _ available = if available==expected then T.Just available else T.Nothing
      cursorTerm frame budget work depth pay = case Source.finalGeometryWalk True False pay depth
          frame budget work False of { T.Just b -> Just b; T.Nothing -> Nothing }
      done = Source.GeometryRoots []
      varFrame = Source.GeometryTerm 1 cursorHint done
      guardedProof = T.XThen (T.XInner (T.XBottom (T.XCon "other" [])))
          (error "cursor forced a proof after exhausting its work")
  check "checked variable charges its name at the original remaining work"
    [Just False,Nothing,Nothing,Nothing]
    [cursorTerm varFrame 4 13 3 (cursorPay 9),
     cursorTerm varFrame 4 13 3 (cursorPay 8),
     cursorTerm varFrame 3 13 3 (cursorPay 9),
     cursorTerm varFrame 4 13 2 (cursorPay 9)]
  check "ground proof consumes its empty type-list node before the right proof" Nothing
    (cursorTerm (Source.GeometryProof 1 False guardedProof done) 20 20 5
      (\_ w -> if w==15 then T.Just 1 else error "wrong proof text charge"))

protectionChecks = do
  let runBinder hint = T.XVarTerm (T.XName (error "geometry demanded a binder ID") hint)
      runGround text = T.XThen (T.XInner (T.XBottom (T.XCon text []))) T.XElim
      runOperator proof = T.XTypeApp (runBinder "f") proof
      runHead = runOperator (runGround "I")
      runTree heads = foldr T.XApp (runBinder "z") heads
      runCost text budget = let bytes = Prim.stringUtf8Length text
        in if bytes > budget then T.Nothing else T.Just (budget-bytes)
      runAdmits term depth nodes work = case Source.finalGeometryWalkUsing True True False
          runCost depth (Source.GeometryTerm 1 term (Source.GeometryRoots [])) nodes work False of
            T.Just b -> Just b
            T.Nothing -> Nothing
      fourHeads = runTree (replicate 4 runHead)
      changedProof = runOperator (T.XThen (runGround "I") (runGround "J"))
      partialHead = T.XTypeApp (runBinder "f") (T.XThen
        (T.XInner (T.XBottom (T.XCon "longer" (error "geometry demanded the type list after exhausting UTF-8 work"))))
        (error "geometry demanded the right proof after exhausting UTF-8 work"))
  check "each repeated typed head contributes its full depth, nodes and UTF-8 work"
    [Just False,Nothing,Nothing,Nothing]
    [runAdmits fourHeads d n w | (d,n,w) <- [(10,56,65),(9,56,65),(10,55,65),(10,56,64)]]
  check "a changed proof after a repeated run still sets the composition flag" (Just True)
    (runAdmits (runTree [runHead,runHead,changedProof,runHead]) 40 500 800)
  check "a changed head exhausts its text budget before its remaining proof" Nothing
    (runAdmits (runTree [runHead,runHead,partialHead]) 40 500 46)
  let chain = [(show i,[show (i+1)]) | i <- [0..126::Int]] ++ [("127",[])]
      diamond = [("join",["left","right"]),("left",["import"]),("right",["import"]),
                 ("import",[]),("cycleA",["cycleB","join"]),("cycleB",["cycleA"]),("unrelated",[])]
  forM_ [(chain,["127"]),(chain,[]),(diamond,["import"]),(diamond,[])] $ \(edges,seeds) -> do
    let keys = map fst edges
        slots = Map.fromList (zip keys (map V.fromInt [0..]))
        rows = [(slots Map.! n,n `elem` seeds,[slots Map.! ref | ref <- deps]) | (n,deps) <- edges]
        spread flags = [n | (n,deps) <- edges, n `elem` seeds || any (`elem` flags) deps]
        settle flags = let next = spread flags in if next == flags then next else settle next
        flags = Classes.propagateProtection (fromIntegral (length keys)) rows
    check "protection equals independent named fixed point" (settle []) [n | n <- keys,V.at flags (slots Map.! n)]
  let slot = V.fromInt
      repeated = replicate 1024 (slot 2)
      rows = [(slot 0,False,repeated),(slot 1,False,[slot 2]),(slot 0,False,repeated),
              (slot 2,True,[slot 0]),(slot 3,False,[slot 3])]
      flags = Classes.propagateProtection 4 rows
  check "retained readers across repeated rows, a cycle and an unrelated declaration"
    [True,True,True,False] (V.toList flags)
  let dormant = Classes.propagateProtection 1 [(error "unused owner",False,replicate 3 (slot 0))]
  check "an unprotected reverse edge leaves its owner lazy" [False] (V.toList dormant)
  beforeFlags <- try (evaluate (V.at (Classes.propagateProtection 1
    [(slot 0,error "early seed",[]),(slot 0,False,[error "later reference"])]) (slot 0))) :: IO (Either ErrorCall Bool)
  check "all reference bounds are demanded before any protection seed"
    (Left "later reference") (either (Left . takeWhile (/= '\n') . displayException) Right beforeFlags)

-- Recover the calling convention from the checked result path. Do not
-- instantiate or rewrite the type actually imported by the checker.
importConventionChecks = do
  let names = M.fromList H.v_compareString [("DA","A"),("DB","B")]
      a = T.XTyVar 7
      int = T.XCon "Int" []
      dict n = T.XCon n [int]
      prefix n = T.XArrow (dict n)
      observe = map H.unpack . Separate.importClasses names
      bounded = T.XForall a (prefix "DB" (prefix "DB" (T.XArrow int int)))
                  (prefix "DA" (T.XVar a))
      shadowed = T.XForall a (prefix "DA" int) (T.XForall a (T.XVar a) (prefix "DB" (T.XVar a)))
  check "bounded result retains all repeated evidence slots in order" ["A","B","B"] (observe bounded)
  check "shadowing forall captures the outer environment of its bound" ["B","A"] (observe shadowed)
  check "unused forall bound does not contribute evidence" [] (observe (T.XForall a bounded int))
  check "ordinary argument ends the evidence prefix" ["A"] (observe (prefix "DA" (T.XArrow int (prefix "DB" int))))
  check "constraint inside a function argument is local" [] (observe (T.XArrow (prefix "DA" int) int))
  check "a bounded ordinary input remains explicit" [] (observe (T.XForall a (dict "DA") (T.XArrow (T.XVar a) int)))
  check "unbound result variable ends the metadata view" [] (observe (T.XVar a))
  check "managed call stack can follow an ordinary hidden slot" ["B","MLFHasCallStack"]
    (observe (T.XForall a (T.XArrow (T.XCon "MLFStackEvidence" []) int) (prefix "DB" (T.XVar a))))
  let qNames = M.fromList H.v_compareString [("Dict_C","C"),("Dict_D","D"),("Dict_E","E")]
      tvQ = T.XTyVar 11
      tvR = T.XTyVar 12
      qTy = T.XForall tvQ T.XBot (T.XArrow (T.XCon "Dict_C" [T.XVar tvQ]) (T.XCon "Dict_D" [T.XCon "Box" [T.XVar tvQ]]))
      qBound = T.XArrow qTy int
      boundedQ = T.XForall tvR qBound (T.XArrow (T.XCon "Dict_E" [int]) (T.XVar tvR))
      unusedBoundQ = T.XForall tvR qBound (T.XArrow int int)
      shadowedBoundQ = T.XForall tvR qBound (T.XForall tvR int (T.XVar tvR))
      truncatedBoundQ = T.XForall tvR qBound (T.XArrow int (T.XVar tvR))
      obsSlots = map H.unpack . Separate.importClasses qNames
      obsDeps = map H.unpack . Separate.importDependencyClasses qNames
  check "bounded quantified result keeps ABI slot marker unchanged" ["E","$MLF.Quantified"] (obsSlots boundedQ)
  check "bounded quantified result exposes real head and premise dependency classes" ["E","D","C"] (obsDeps boundedQ)
  check "unused quantified bound does not expose dependency classes" [] (obsDeps unusedBoundQ)
  check "shadowed quantified bound does not expose dependency classes" [] (obsDeps shadowedBoundQ)
  check "ordinary argument truncates quantified bound dependency classes" [] (obsDeps truncatedBoundQ)

orderedSyntaxChecks = do
  let marker = "$MLF.Infix."
      suffixes = ["","x","λ","界.with.𐀀",marker,"\0name"]
      negatives = [take k marker ++ [ch] ++ drop (k+1) marker
                  | (k,actual) <- zip [0..] marker, ch <- ['a','.', '界'], ch /= actual]
  forM_ suffixes $ \suffix -> do
    check "infix lexical name projects the complete scalar suffix" suffix
      (H.unpack (D.lexicalValueName (H.literal (marker ++ suffix))))
    forM_ negatives $ \other -> check "non-matching lexical names retain their full spelling" (other ++ suffix)
      (H.unpack (D.lexicalValueName (H.literal (other ++ suffix))))
  let i = V.fromInt 4
      ref (T.LexicalRef n) = (Nothing,H.unpack n)
      ref (T.DeclRef j n) = (Just (V.toInt j),H.unpack n)
      inspect candidates inventory expr = case D.observeSyntax candidates inventory expr of
        D.Observation vs ts cs ks -> (map ref vs,map H.unpack ts,map H.unpack cs,map H.unpack ks)
      ann = T.SAnnotation [] (T.SQualified [T.SPredicate "Class" [T.SCon "Arg" []]] (T.SCon "Result" []))
      span0 = T.SourceSpan "pkg" "M" "M.hs" 1 1 1 2
      value = T.SApp (T.SVar "$MLF.Infix.+") (T.SConstructor "Box")
      scoped = T.SDeclScope [i] (T.SLam "x" (T.Just ann) (T.SGlobal i "hint"))
      wanted = T.SWantedRefs "Dict" [(T.GivenEvidence,T.LexicalRef "dict"),(T.InstanceEvidence,T.DeclRef i "impl")]
      blocks = [value,T.SCallSite "site" span0 scoped,T.SSourceDefinition wanted]
      chain = foldl1 T.SApp; pairs [x] = x
      pairs xs = pairs (combine xs) where
        combine (a:b:rs) = T.SApp a b : combine rs
        combine end = end
      count = 1024::Int
  forM_ [False,True] $ \candidates -> forM_ [False,True] $ \inventory -> do
    let vs = [(Nothing,"+")] ++ (if inventory then [(Just 4,"x"),(Just 4,"hint")] else [])
              ++ (if candidates then [(Nothing,"dict"),(Just 4,"impl")] else [])
        expected = (concat (replicate count vs),concat (replicate count ["Arg","Result","Dict"]),
                    replicate count "Box",replicate count "Class")
        trees = concat (replicate count blocks)
    check "dependency occurrence order on an application spine" expected (inspect candidates inventory (chain trees))
    check "dependency occurrence order on a balanced tree" expected (inspect candidates inventory (pairs trees))
  let vars = ["$MLF.Infix.+","Box","x","hint","Dict","dict","impl"]
  forM_ [chain,pairs] $ \build ->
    check "all names preserve binder and occurrence order" (concat (replicate count vars))
      (map H.unpack (Desugar.allNames (build (concat (replicate count blocks)))))
  let p = T.SAsPattern "outer" (T.SConstructorPattern "C" [T.Just "field",T.Nothing])
      body = T.SDo [T.SDoBind p value,T.SDoThen scoped,T.SDoLet "local" T.Nothing wanted,
               T.SDoLetRec [("rec",T.InferRecursive,T.SVar "rec")]]
             (T.SCase (T.SVar "s") [T.SAlternative p (T.SVar "z")])
  check "names in patterns, statements and recursive definitions"
    ["outer","field","$MLF.Infix.+","Box","x","hint","local","Dict","dict","impl","rec","rec","s","outer","field","z"]
    (map H.unpack (Desugar.allNames body))
  let symbols = D.symbolsWithKeys [("a","key",False),("b","key",False),("root","owner",False)]
      scope = Source.declarationScope symbols (map V.fromInt [0,1,2]) [] []
      slots = Source.GroupSlots scope [V.fromInt 2] [] []
      refs ids = chain [T.SGlobal (V.fromInt n) "label" | n <- ids]
      table ids = let member = [("root",T.Nothing,refs ids)]
                      group = Source.PreparedGroup member [] [] M.empty [] T.Nothing []
                  in case CQ.referenceTable slots group of
                       CQ.ReferenceTable _ _ ranks -> map (V.toInt . fst) (M.toList ranks)
  check "last ID wins a stable-key collision" [0,2] (table [0,1,0])
  check "reversing the last ID changes the representative" [1,2] (table [1,0,1])

layoutTokenChecks = do
  let token col text = Lexer.Token text 3 col 3 (col + H.v_stringLength text)
      view (Lexer.Token t sl sc el ec) = (H.unpack t,sl,sc,el,ec)
      end = Lexer.Token "" 5 1 5 1
      follow = [token 6 "of",token 9 "{",token 10 "y",token 11 "}",token 12 ")"]
  forM_ ["(","[","{"] $ \delimiter -> forM_ [[],[Layout.Layout Layout.LayoutBlock 3],[Layout.Marker Layout.LetMark 1]] $ \outer ->
    forM_ ([H.literal [toEnum i] | i <- [0..127]] ++ ["界","😀","then","else","do","in",":+"]) $ \text -> do
      let frames = Layout.Explicit delimiter:outer
          t = token 3 text
          previous = T.Just (Lexer.Token "first" 2 1 2 6)
      forM_ [T.SharedHaskellV1,T.MlfHaskellV1] $ \shared ->
        check "one-token layout agrees with the ordinary frame rules"
          (map view (Layout.normalLayout shared frames previous t follow end))
          (map view (Layout.normal shared frames previous t follow end))
  forM_ ([0..127] ++ [955,30028,128512]) $ \cp -> do
    let text = H.literal ['α',toEnum cp,'z']
    check "one-scalar spelling, including UTF8" (H.unpack (H.v_stringSlice text 1 1)) (H.unpack (Lexer.tokenSpelling text 1 2 (fromIntegral cp)))
  let text = H.literal "α123"
  check "multi-scalar spelling" "123" (H.unpack (Lexer.tokenSpelling text 1 4 49))

loweringChecks = do
  let x = T.SVar "x"
      def = T.SDefaultPattern T.Nothing
      bind = T.SDefaultPattern (T.Just "x")
      ann = T.SAnnotation [] (T.SCon "Int" [])
      choose arms = T.SCase x [T.SAlternative p e | (p,e) <- arms]
      simple = choose [(T.SConstructorPattern "Box" [T.Just "x"],x),(def,T.SIntLit 4)]
      statements = T.SDo [T.SDoLet "x" T.Nothing x] x
      cases = [(True, simple),(True, choose []),(True, choose [(bind,simple)]),
               (False, choose [(T.SLazyPattern bind,x)]),(False,choose [(T.SAnnotatedPattern "x" ann,x)]),
               (False, choose [(T.SNestedPattern "Box" [bind],x)]),(False,choose [(T.SBoolPattern True,x)]),
               (False,choose [(def,statements)]),(False,T.SCase statements [T.SAlternative def x]),
               (False,T.SEquations [])]
      env = Data.emptyDataEnv
      ordinary e = case Desugar.lowerSharedDo env e of
        T.Left err -> T.Left err
        T.Right shared -> Fresh.runFresh (Desugar.allNames shared) (Surface.lower env shared)
      result (T.Left err) = Left (H.unpack err)
      result (T.Right e) = Right (H.unpack (CQ.encodeExpression e))
  forM_ cases $ \(eligible,e) -> do
    check "surface-core admission" eligible (Surface.surfaceCore e)
    check "surface lowering agrees with the fresh-name traversal" (result (ordinary e))
      (result (Surface.lowerExpressionWithData env e))

  let lit t = T.SOverloadedStringPattern (T.ScalarString t) "==" "fromString"
      cons h t = T.SNestedPattern ":" [h,t]
      arm t = (cons (lit "emit") (cons (lit t) def),T.SIntLit 1)
      ordered = choose (map arm ["one","two","three","four","five","six"] ++ [(def,T.SVar "fallback")])
  case Surface.lowerExpressionWithData env ordered of
    T.Left err -> fail (H.unpack err)
    T.Right tree -> do
      let copies = length (filter (== "fallback") (Surface.freeNamesRaw tree))
      check "overlapping string rows keep a bounded fallthrough" True (copies > 0 && copies <= 2)

  let patterns = [T.SAsPattern "first" (T.SIntPattern 7), T.SLazyPattern bind]
      row = Surface.MatchRow patterns (T.SVar "result") 3
  case Fresh.runFresh [] (Surface.normalizeRow env [T.SVar "left",T.SVar "right"] row) of
    T.Right (Surface.MatchRow [T.SIntPattern 7,T.SDefaultPattern T.Nothing] body 3) ->
      check "row binders keep their column values and left-to-right wrapping order"
        (result (T.Right (T.SLet "x" (T.SVar "right")
          (T.SLet "first" (T.SVar "left") (T.SVar "result"))))) (result (T.Right body))
    _ -> fail "row normalization changed the pattern columns"

lexicalRunChecks = do
  let cursor (Lexer.Cursor i l c) = (i,l,c)
      token (Lexer.Token t sl sc el ec) = (H.unpack t,sl,sc,el,ec)
      scanned result = case result of
        T.Left e -> Left (H.unpack e)
        T.Right (Lexer.Scanned ts eof) -> Right (map token (ts++[eof]))
      spellings = ["able","axon","able","a界on","able","Alpha","Amber","Alpha","name'","name2",
                   replicate 32 'a',replicate 33 'a',"\x10400","=>","++","0xA7","1.5e-2"]
      source = "start\t" ++ unwords spellings ++ "\n{- one {- two -} -}\nend"
      pos (l,c) '\n' = (l+1,1)
      pos (l,c) '\t' = (l,c+8-(c-1) `mod` 8)
      pos (l,c) _ = (l,c+1)
      range spelling start = let finish = foldl pos start spelling
                             in (spelling,fst start,snd start,fst finish,snd finish)
      wantedTokens names point = case names of
        [] -> []
        x:xs -> let item@(_,_,_,l,c) = range x point in item:wantedTokens xs (l,c+1)
      expected = [range "start" (1,1)] ++ wantedTokens spellings (1,9) ++
                 [range "end" (3,1),range "" (3,4)]
      corpus = H.literal ("0x8e☺\n \t" ++ source ++ concatMap (:[]) ['\0'..'\127'])
      size = H.v_stringLength corpus
  forM_ [Lexer.scanTokens,Lexer.scanSourceTokens] $ \scan ->
    check "cached spelling collisions preserve all token extents" (Right expected) (scanned (scan "lex" (H.literal source)))
  let shared text = case Lexer.validateSharedSource "lex" text (Prim.stringLength text) (Lexer.Cursor 0 1 1) 0 of
        T.Left err -> Left (H.unpack err)
        T.Right () -> Right ()
      quotedBody = "λ😀\\65\\&7\\x41\\&B\\o77\\NUL\\SOH\\^Z\\\"\\\\\\n\\\r\n\t\\end"
      quoted = "\"" ++ quotedBody ++ "\""
      after = foldl pos (1,1) quoted
      text = H.literal quoted
  check "valid escapes and gaps pass shared validation" (Right ()) (shared text)
  check "escaped source spelling determines token extent, including tab stops and newlines"
    (Right [range quoted (1,1),range "" after]) (scanned (Lexer.scanSourceTokens "lex" text))
  case Lexer.sourceStringValue text of
    T.Right (T.ScalarString value) ->
      check "numeric, named, control and empty escapes preserve decoded characters"
        "λ😀A7AB?\NUL\SOH\SUB\"\\\nend" (H.unpack value)
    _ -> fail "escaped string lost its scalar representation"
  let partial = "\"" ++ quotedBody
      (line,column) = foldl pos (1,1) partial
      errorAtEnd message = "lex:" ++ show line ++ ":" ++ show column ++ ": " ++ message
  forM_ [("", "unterminated string"), ("\\", "unterminated string escape"),
         ("\\x\"", "empty numeric escape"), ("\\1114112\"", "character escape out of range"),
         ("\\q\" {-", "unknown string escape"), ("\t\"", "unescaped non-printable character in source string"),
         ("\\\tX\"", "string gaps support ASCII whitespace and must end with backslash")] $ \(suffix,message) -> do
    let broken = H.literal (partial ++ suffix)
    check "first string failure retains its source position during shared validation"
      (Left (errorAtEnd message)) (shared broken)
    check "first string failure retains its source position during tokenization"
      (Left (errorAtEnd message)) (scanned (Lexer.scanSourceTokens "lex" broken))
  let names = [replicate n 'a' ++ suffix | n <- [1,2,6,7,8,30,31,32], suffix <- ["b","B","0z","'z"]]
      distinct = ["word" ++ show n | n <- [0..300 :: Int]]
      wordsInFile = unwords (names ++ distinct ++ reverse names ++ reverse distinct)
      checked text = case Lexer.scanSourceTokens "lex" text of
        T.Left e -> T.Left e
        T.Right input@(Lexer.Scanned tokens _) -> case Lexer.validateSharedTokens "lex" tokens of
          T.Left e -> T.Left e
          T.Right () -> T.Right input
  forM_ ["A B.C", "A B .C", "A B. C", "A{- comment -}.C", "A\t.B", "A B.+",
         "A 2bad C.D", "A B . C 2bad", "A B . C {- unclosed", "Ω.A B.", "A where { B.C }"] $ \input -> do
    let sourceText = H.literal input
    check "qualified names retain source-order diagnostics and token extents after capital words"
      (scanned (checked sourceText)) (scanned (Lexer.scanValidatedSharedTokens "lex" sourceText))
  forM_ ["", " a界", " {- note -} again", " 1.bad", " {- open"] $ \suffix -> do
    let text = H.literal (wordsInFile ++ suffix)
    check "shared file scanner preserves prefix collisions, extents and first diagnostics"
      (scanned (checked text)) (scanned (Lexer.scanValidatedSharedTokens "lex" text))
  let section = Prim.stringSlice (H.literal "先😀\0終") 1 2
  let indexed = H.literal (replicate 255 'x' ++ "界😀" ++ replicate 255 'y')
      middle = H.v_stringSlice indexed 255 2
      framed = H.v_packStringFields [middle,section]
  check "hosted slices retain byte and scalar lengths across a Unicode index block"
    (2,7,[30028,128512]) (H.v_stringLength middle,H.v_stringUtf8Length middle,map (H.v_stringCodeAt middle) [0,1])
  check "framing consumes both hosted slices in order" ("2:界😀2:" ++ H.unpack section) (H.unpack framed)
  let rawImage = replicate 1023 65 ++ [0,128,255,127] ++ replicate 33 32 ++ [129]
      patches = replicate 31 'a' ++ ['\64','\65','\1','a','\3']
  raw <- Prim.newByteArray (fromIntegral (length rawImage)) 0
  forM_ (zip [0..] rawImage) $ \(i,v) -> Prim.writeByteArray raw i v
  (low,ops) <- BuiltinLiteral.compilerImageFields raw (fromIntegral (length rawImage))
  check "sparse builtin image patches across a page" patches (H.unpack ops)
  let open = BuiltinLiteral.openCompilerImage (low,ops) >>= \result -> case result of
        T.Right bytes -> pure bytes
        T.Left why -> fail (H.unpack why)
  firstImage <- open
  otherImage <- open
  Prim.writeByteArray firstImage 0 99
  imageLength <- Prim.lengthByteArray otherImage
  octets <- mapM (Prim.readByteArray otherImage) [0..imageLength-1]
  check "each installation owns all expected builtin image octets" rawImage octets
  invalid <- BuiltinLiteral.openCompilerImage ("123","a")
  case invalid of
    T.Left "invalid compiler image" -> pure ()
    _ -> fail "unfinished builtin skip"
  first <- Prim.byteArrayFromString section
  second <- Prim.byteArrayFromString section
  Prim.writeByteArray first 0 17
  check "UTF8 array snapshots preserve a slice and embedded NUL" [240,159,152,128,0]
    =<< mapM (Prim.readByteArray second) [0..4]
  check "mutating a UTF8 array preserves the input string" "😀\0" (H.unpack section)
  let replacements = M.fromList H.v_compareString [("x","inside"),("$MLF.Stack.callStack","hidden")]
      nativeStack = T.SVar "$MLF.Stack.callStack"
      application v = T.SApp (T.SApp v nativeStack) (T.SCallSite "x" span v)
        where span = T.SourceSpan "pkg" "Owner" "source.hs" 1 2 1 3
  check "repeated lexical replacements keep managed references and call sites"
    True (Equality.eqSExprBits (application (T.SVar "inside"))
      (Separate.renameParsedPlain replacements (application (T.SVar "x"))))
  let prefix = "separateLocal"
  forM_ [0,1,7,256] $ \offset ->
    forM_ ["",prefix,prefix ++ "0","separateLoca","separateLocλ","x" ++ prefix] $ \word -> do
      let text = replicate offset 'λ' ++ word ++ replicate offset 'l'
          reference = any (\i -> take (length prefix) (drop i text) == prefix) [0..length text]
      check "parsed source hygiene conservatively detects every binder prefix"
        reference (Separate.sourceHasHygienePrefix (H.literal text))
  forM_ [0..length prefix] $ \offset ->
    forM_ ['s','e','a','l','x','界'] $ \c -> do
      let before = replicate offset c ++ "separateLocas" ++ replicate offset c
      check "a near miss cannot skip the next hygiene prefix" True
        (Separate.sourceHasHygienePrefix (H.literal (before ++ prefix)))
      check "a partial suffix at the end is insufficient" False
        (Separate.sourceHasHygienePrefix (H.literal (before ++ init prefix)))
  let large = replicate 131072 'l'
  check "long shared module without a generated binder" False
    (Separate.sourceHasHygienePrefix (H.literal large))
  check "generated binder at the end of a long shared module" True
    (Separate.sourceHasHygienePrefix (H.literal (large ++ prefix)))
  let captureBlocks _ _ braced = T.Right (Lexer.Scanned [] (Lexer.Token (if braced then "yes" else "no") 0 0 0 0))
  forM_ ["where","let","of","do","otherwise","loop","done","Where"] $ \word ->
    forM_ [" ","\t"," {- a -} "," -- x\n "] $ \space ->
      forM_ ["","{ }","x"] $ \next -> do
        let text = H.literal ("f x " ++ word ++ space ++ next)
            expected = word `notElem` ["where","let","of","do"] || next == "{ }"
        case Lexer.scanSharedWithLayout captureBlocks "blocks" text of
          T.Right (Lexer.Scanned _ end) -> check "shared layout keyword followed by an explicit brace"
            expected (H.unpack (Lexer.tokenText end) == "yes")
          T.Left err -> fail (H.unpack err)
  forM_ [(H.literal "","e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"),
         (H.literal "abc","ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"),
         (H.literal "a\0λ😀","4fe290816c9390f64590f5c084138ccb45e844d36f955f7028682e3b18abbaad"),
         (H.v_stringSlice (H.literal "α界\0λtail") 1 3,"6c47638d59677a2695a1a624c05600dec901583df1cf5b20bcf79ef73090adda"),
         (H.literal (replicate 8193 'z'),"1740af352212ee326525f7bd044275adda2b46eb53128aca7c3e64b268121760")] $ \(text,expected) -> do
    digest <- CQ.sourceInputHash text
    check "immutable source UTF-8 SHA-256" expected (H.unpack digest)
  let mark tag code token xs = (tag,code,H.unpack (Lexer.tokenText token)):xs
      sink = Lexer.TokenOutput (mark 'w') (mark 'n') (mark 'p' 0) (mark 'f' 0)
        (\xs _ -> T.Left (H.literal (show (reverse xs))))
      source = "foo 12,9"
  case Lexer.collectTokensWith sink Lexer.scanSourceQuoted "sink" source (H.v_stringLength source)
         IntMap.empty [] (Lexer.Cursor 0 3 9) of
    T.Left marks -> check "word consumers see the leading scalar and decimal consumers see the following scalar"
      "[('w',102,\"foo\"),('n',44,\"12\"),('p',0,\",\"),('n',-1,\"9\")]" (H.unpack marks)
    T.Right _ -> fail "custom token consumer did not finish"
  let scanEntry entry input cursor = case
            entry sink Lexer.scanSourceQuoted "sink" input (H.v_stringLength input)
              IntMap.empty [('q',0,"prefix")] cursor of
          T.Left marks -> H.unpack marks
          T.Right _ -> error "custom scanner consumer failed to return its tags"
      firstFull = "[('q',0,\"prefix\"),('f',0,\"foo\"),('n',44,\"12\"),('p',0,\",\"),('n',-1,\"9\")]"
      onlyPrefix = "[('q',0,\"prefix\")]"
  check "the full entry visits the first word through the general scanner" firstFull
    (scanEntry Lexer.collectFullTokenWith source (Lexer.Cursor 0 3 9))
  forM_ [Lexer.collectTokensWith,Lexer.collectFullTokenWith] $ \entry ->
    check "resuming at end retains the caller's token prefix" onlyPrefix
      (scanEntry entry source (Lexer.Cursor (H.v_stringLength source) 3 17))
  let nameTree T.MapEmpty = []
      nameTree (T.MapNode n key () l r) = (n,H.unpack key) : nameTree l ++ [(-1,"")] ++ nameTree r
      namesOf (T.Set t) = nameTree t
      app = foldr1 T.SApp (map T.SVar ["a","b","b","c","a","r0","r1","λ"])
      term = T.SLet "a" app (T.SLetRec [("k",T.InferRecursive,app)] (T.SVar "k"))
      method = T.SLam "r2" T.Nothing (T.SVar "r3")
      suffix = T.SInstanceDecl [] [] "K" [] [("method",method)]
      unwrapNames (T.Left why) = fail (H.unpack why)
      unwrapNames (T.Right value) = pure value
      namesAction = do
        next <- Fresh.freshName "r"
        Fresh.Fresh (\n used -> T.Right ((H.unpack next,n,namesOf used),n,used))
  let signedTerm = T.SAnn (T.SSignature (T.SChecked (error "unused checked type") term)
                            (error "unused signature")) (error "unused annotation")
      following = ["r0","r2","尾"]
  check "name reservation traverses signed bodies in ordinary order"
    (namesOf (Fresh.reservedNames (Desugar.allNames signedTerm ++ following)))
    (namesOf (Desugar.reservedExpressionNames signedTerm following))
  expectedNames <- unwrapNames (Fresh.runFresh (Desugar.allNames term ++ Desugar.allNames method) namesAction)
  classNames <- unwrapNames (Classes.withValidatedClasses T.Nothing S.empty M.empty T.Nothing [] [] [suffix] term (\_ _ -> namesAction))
  check "class initialization preserves the reserved tree, spelling collisions and fresh count" expectedNames classNames
  let boundaries = [fromInteger (sign * (10^digits + offset)) |
        sign <- [-1,1], digits <- [0..18 :: Int], offset <- [-1..1]]
  forM_ (minBound:maxBound:boundaries) $ \value -> do
    let signedWidth = fromIntegral (length (show value))
    check "signed decimal render width matches its complete spelling" signedWidth (Storage.v2IntLength value)
    check "unsigned render width preserves the single-digit domain below ten"
      (if value < 0 then 1 else signedWidth) (Storage.v2DecimalLength value)
  let punctuation = "(),;[]{}" :: String
  forM_ punctuation $ \first -> forM_ punctuation $ \second -> do
    let source = H.literal ([first] ++ "{- {- x -} -}" ++ [second])
    case Lexer.scanSourceTokens "delimiters" source of
      T.Left err -> fail (H.unpack err)
      T.Right (Lexer.Scanned ts end) -> check "single punctuation preserves its spelling and span across a nested comment"
        ([([first],1,2),([second],15,16)],16)
        ([(H.unpack (Lexer.tokenText t),Lexer.tokenColumn t,Lexer.tokenEndColumn t) | t <- ts],
         Lexer.tokenColumn end)
  let identityBody a b c = T.XCase (T.XTypeApp (T.XIntTerm 0) (T.XHyp (T.XTyVar a)))
        (T.XForall (T.XTyVar b) T.XBot (T.XVar (T.XTyVar b)))
        [T.XAlternative (T.XConstructorPattern "K" [T.Just (T.XName c "p")]) (T.XBoolTerm True)]
  forM_ [identityBody minBound (-7) 0,identityBody 2 maxBound 91,identityBody 9 8 7,
         T.XWithData (error "unobserved datatype declarations") (T.XIntTerm 3)] $ \typed ->
    forM_ [minBound,-1,0,47,maxBound] $ \lower ->
      check "typed identity maximum includes computations, type binders and pattern binders"
        (foldr max lower (I.toList (Separate.termIdentities typed I.empty)))
        (Separate.maximumTermIdentity lower typed)
  let var ident = T.XTyVar ident
      kindInput = T.XApply (T.XVar (var 9)) (T.XArrow (T.XVar (var 2)) (T.XVar (var 5)))
      kindEnv = M.singleton (var 2) (T.XVar (var 2))
  case XT.kindOf (T.DataEnv M.empty M.empty M.empty) kindEnv kindInput of
    T.Left why -> check "kind resolution reports the first free variable in signed identity order"
      "cyclic type environment" (H.unpack why)
    _ -> fail "cyclic free-variable bound admitted"
  let variable n = T.XVar (T.XTyVar n)
      boundInventory = T.XForall (T.XTyVar 5) (variable 5)
        (T.XForall (T.XTyVar (-2)) (variable 3) (T.XArrow (variable (-2)) (variable 5)))
  check "free type variables include a quantifier's own free bound" [3,5]
    (map XT.tyVarId (S.toList (XT.freeVars boundInventory)))
  check "all type variables include negative binders" [-2,3,5]
    (map XT.tyVarId (S.toList (XT.allVars boundInventory)))
  let higherBottom = T.KArrow T.Star T.Star
      kindData = T.DataEnv M.empty M.empty (M.singleton "F" higherBottom)
      toConstructor = T.XBottom (T.XCon "F" [])
  case XCheck.checkComputationIn kindData M.empty toConstructor (T.XBotKind higherBottom) of
    T.Right (T.XCon name []) -> check "Inst-Bot preserves its higher-kinded target" "F" (H.unpack name)
    _ -> fail "higher-kinded Inst-Bot rejected"
  case XCheck.checkComputationIn kindData M.empty toConstructor (T.XBotKind T.Star) of
    T.Left message -> check "Inst-Bot reports incompatible target kinds" "Inst-Bot kind mismatch" (H.unpack message)
    _ -> fail "incompatible Inst-Bot target kind admitted"
  let ctorEnv = Classes.QualifiedEnv M.empty (const T.Nothing)
      ctor name = T.SConstructor name
      here = T.SourceSpan "P" "M" "file.hs" 1 1 1 2
      op = T.SCallSite (error "constructor function label") (error "function span") (ctor "Branch")
      called = T.SApp (T.SApp op (T.SIntLit 2)) (T.SCallSite "b" here (ctor "Leaf"))
      wanted = T.SApp (T.SApp (ctor "Branch") (T.SIntLit 2)) (ctor "Leaf")
      planCtor (T.SApp f x) fallback = Classes.planApplication ctorEnv (\_ _ _ -> fallback) T.Nothing f x
      planCtor _ _ = error "expected an application"
      lowerCtor = planCtor called (Fresh.freshFail "unexpected fallback")
  case Fresh.runFreshState lowerCtor 9 (Fresh.reservedNames ["old"]) of
    T.Right (Classes.PlainResult node body,next,used) -> do
      check "constructor applications preserve generated identities" (13,14) (node,next)
      check "constructor applications preserve the original reservation" ["old"] (map H.unpack (S.toList used))
      check "constructor application drops function and argument locations" True (Equality.eqSExprBits body wanted)
    _ -> fail "constructor application with source locations"
  let deferred = T.SLet "v" (error "unused binding") (error "unused body")
      primitive = T.SCallSite (error "unused function label") here (T.SPrimitive T.PAddInt)
      partial = T.SApp (T.SApp primitive deferred) (error "second operand before fallback")
  case Fresh.runFreshState (planCtor partial (Fresh.freshFail "ordinary planner"))
                           9 (Fresh.reservedNames []) of
    T.Left why -> check "binary class planning observes an unsupported first operand before the second"
      "ordinary planner" (H.unpack why)
    _ -> fail "unsupported first operand bypassed the ordinary planner"
  let text = H.literal "F (A (B (C x))) y; next"
      result (Parsec.PSuccess tree (Parsec.ParseState _ rest _ _ _ _ _ _) consumed) =
        Right (H.unpack (CQ.encodeExpression tree),map (H.unpack . Lexer.tokenText) rest,consumed)
      result (Parsec.PFailure why _ consumed) = Left (H.unpack why,consumed)
  case Lexer.scanSourceTokens "group.hs" text of
    T.Left why -> fail (H.unpack why)
    T.Right (Lexer.Scanned tokens eof) -> do
      let state=Parsec.initialParseState "group.hs" tokens eof T.SharedHaskellV1 "Owner" "pkg"
          parsed=result (Parsec.pRun (Parser.equationExpressionWith True) state)
      check "nested equation groups preserve the full grammar's application and source spans"
        (result (Parsec.pRun Parser.expr state)) parsed
      check "consecutive closures retain the delimiter for the enclosing declaration"
        (Right ([";","next"],True)) (fmap (\(_,tailTokens,consumed)->(tailTokens,consumed)) parsed)
  let resultType answer = case answer of
        T.Left why -> Left (H.unpack why)
        T.Right ty -> Right (H.unpack (Pretty.prettyType ty))
  forM_ (zip [0..] Primitives.allPrimitives) $ \(slot,p) -> do
    check "primitive registry order agrees with its stable code" slot (Primitives.primitiveCode p)
    case Structure.primitiveFromCode slot of
      T.Right wire -> check "wire reader identifies the indexed primitive"
        (H.unpack (Primitives.primitiveName wire)) (H.unpack (Primitives.primitiveName p))
      T.Left why -> fail (H.unpack why)
    check "indexed closed signature agrees with the independent checker"
      (resultType (Independent.inferIn Data.emptyDataEnv XCheck.emptyEnv (T.XPrimitive p [])))
      (resultType (XCheck.closedPrimitiveType p))
  check "dense primitive table covers the wire registry" True
    (case Structure.primitiveFromCode (fromIntegral (length Primitives.allPrimitives)) of
      T.Left _ -> True
      T.Right _ -> False)
  forM_ [Lexer.isDigit,Lexer.isHexDigit,Lexer.isIdentChar,Lexer.isOperator] $ \predicate ->
    forM_ [0..size] $ \i -> do
      let before = Lexer.Cursor i 12 19
      check "single-line runs retain the reference scanner coordinates"
        (cursor (Lexer.consumeWhile predicate corpus size before))
        (cursor (Lexer.consumeRun predicate corpus size before))
  forM_ [0,1,254,255,256,257,511,512,513] $ \n ->
    forM_ ["a","λ","a界😀"] $ \alphabet -> do
      let scalars = take n (cycle alphabet)
          t = H.literal scalars
          indices = filter (\i -> 0 <= i && i < n) [0,1,253,254,255,256,n-2,n-1]
      check "UTF8 byte length agrees with scalar widths" (fromIntegral (sum (map width scalars))) (H.v_stringUtf8Length t)
      forM_ indices $ \i -> do
        check "scalar offset in a shared or indexed block"
          (fromIntegral (fromEnum (scalars!!i))) (H.v_stringCodeAt t (fromIntegral i))
        forM_ [0,1,min 3 (n-i),n-i] $ \k ->
          check "exact slice across scalar blocks" (take k (drop i scalars))
            (H.unpack (H.v_stringSlice t (fromIntegral i) (fromIntegral k)))
  where
    width ch | fromEnum ch < 128 = 1 :: Int
             | fromEnum ch < 2048 = 2
             | fromEnum ch < 65536 = 3
             | otherwise = 4

projectedBindingChecks = do
  let base = D.symbolsWithKeys [("same","external",False),("same","local",False),("use","consumer",False),("unused","unused",False)]
      changed = D.symbols [("other",False),("local",False),("owner",False),("unused",False)]
      [external,local,owner,_] = V.indices (D.symbolNodes base)
      term = R.Lam (fixtureBinder 0 "same") T.Nothing (R.App (R.Global external) (R.Global local))
      bound i rhs = D.Bound i T.Nothing rhs
      rows expr = [bound owner expr, bound local (R.IntLit 17)]
      scope symbols = D.indexedScopes symbols [(local,I.empty),(owner,I.empty)]
  forM_ [base,changed] $ \symbols -> do
    let bindings = D.BoundValues base (rows term)
    (plan,_) <- right (Source.prepareResolvedSourcePlan bindings M.empty [] [] [] [] (scope symbols) [])
    case plan of
      T.Just p -> case Source.planGraph p of
        Source.IndexedPlan target table ids [] _ -> do
          forM_ (zip ids (map snd3 (rows term))) $ \(i,raw) -> do
            let display = D.symbolName target
                rename _ = "different display"
                get f = let (_,(_,_,rhs)) = f table i in rhs
                shared = case V.at table i of { Source.ProjectedSource {} -> True; _ -> False }
            check "cache restricted to the original display prefix" (D.symbolName base external == display external) shared
            check "authentic indexed view" True (Equality.eqSExprBits (get (Source.planIndexedBinding target)) (R.indexedExpr display raw))
            check "arbitrary display projection" True (Equality.eqSExprBits (get (Source.indexedBindingWith rename)) (R.indexedExpr rename raw))
            check "legacy named projection" True (Equality.eqSExprBits (get (Source.projectBinding rename)) (R.namedExpr rename raw))
          check "projection source ordinal order" (map V.toInt [owner,local]) (map V.toInt ids)
          let views = [rhs | (_,_,rhs) <- Source.planSourceInputs p]
          check "source plan inputs preserve indexed globals" True (and (zipWith Equality.eqSExprBits views (map (R.indexedExpr (D.symbolName target) . snd3) (rows term))))
        _ -> fail "indexed graph expected"
      _ -> fail "source plan expected"
  where
    right (T.Right v) = pure v
    right (T.Left e) = fail (H.unpack e)
    snd3 (D.Bound _ _ rhs) = rhs


fragmentFingerprintChecks = do
  let right (T.Right value) = pure value
      right (T.Left message) = fail (H.unpack message)
  env <- right (Open.environment [])
  let ty = T.XCon "Int" []
      arg = T.XName 0 "arg:λ"
      result = T.XName 1 "結果😀"
      add a b = T.XApp (T.XApp (T.XPrimitive T.PAddInt []) a) b
      tree 0 = T.XVarTerm arg
      tree n = add (tree (n-1)) (tree (n-1))
      parameters = Separate.pack [Separate.pack ["0", "arg:λ", "Int"]]
      exports = Separate.pack [Separate.pack ["結果😀", "Int"]]
  let decl value = T.XLet (T.XName 9 "export") value (T.XConstructor "()" [])
      occurrence i hint = T.XVarTerm (T.XName i hint)
      inputs = [(T.XName 1 "param",ty),(T.XName 2 "param",ty)]
      spelling (T.XName i hint) = (i,H.unpack hint)
  let wide = [(T.XName i "param",ty) | i <- [0..2047]]
      repeated = (T.XName 0 "changed hint", T.XVar (T.XTyVar 9999))
  case Open.check env (wide ++ [repeated]) (occurrence 3000 "unknown") of
    T.Left why -> check "duplicate parameter identity precedes bad types and unbound reads"
      "duplicate open-fragment parameter" (H.unpack why)
    T.Right _ -> fail "accepted a duplicate parameter with a new spelling"
  inputsUsed <- right (Open.check env inputs (decl (add (occurrence 2 "first")
    (add (occurrence 1 "second") (occurrence 2 "again")))))
  check "checked fragment uses retain first occurrence order, identities and display hints"
    [(2,"first"),(1,"second")] (map spelling (Open.usedParameters inputsUsed))
  case Open.check env (take 1 inputs) (decl (add (occurrence 1 "seen") (occurrence 3 "missing"))) of
    T.Left why -> check "a later unbound read still fails independent checking" "unbound term variable missing" (H.unpack why)
    T.Right _ -> fail "accepted an unknown parameter after the last declared input"
  forM_ [0..8 :: Int] $ \depth -> do
    let body = T.XLet result (tree depth) (T.XConstructor "()" [])
        fields = [Separate.pack [], parameters, Pretty.termAt 0 body, exports]
    fragment <- right (Open.check env [(arg,ty)] body)
    check "fragment stamp matches scalar-length-framed pretty text"
      (H.unpack (Separate.fingerprint (Separate.pack fields))) (H.unpack (Open.fingerprint fragment))

  forM_ [31,32,33,4096,4097] $ \width -> do
    let label = H.literal (take width (cycle "λx😀"))
        variable = T.XName 4 label
        leaf = T.XVarTerm variable
        sumOfArgs = foldr1 add (replicate 41 leaf)
        body = T.XLet result sumOfArgs (T.XConstructor "()" [])
        parameter = Separate.pack [Separate.pack ["4", label, "Int"]]
        fields = [Separate.pack [], parameter, Pretty.termAt 0 body, exports]
    fragment <- right (Open.check env [(variable,ty)] body)
    check "repeated Unicode names retain the scalar-framed fingerprint"
      (H.unpack (Separate.fingerprint (Separate.pack fields))) (H.unpack (Open.fingerprint fragment))
  let a = T.XTyVar 16
      b = T.XTyVar 17
      poly = T.XForall a T.XBot (T.XForall b T.XBot (T.XArrow ty ty))
      op = T.XName 19 "変換😀"
      operand = T.XVarTerm arg
      ground t = T.XThen (T.XInner (T.XBottom (T.XCon t []))) T.XElim
      f label first second = T.XTypeApp (T.XVarTerm (T.XName 19 label)) (T.XThen (ground first) (ground second))
      uses = take 131 (cycle [f "変換😀" "Int" "Bool", f "変換😀" "Int" "Bool", f "alias" "Bool" "Int"])
      body = T.XLet result (foldr T.XApp operand uses) (T.XConstructor "()" [])
      ps = Separate.pack [Separate.pack ["19","変換😀",Pretty.prettyType (Separate.normalType poly)],
                          Separate.pack ["0","arg:λ","Int"]]
      expected = Separate.fingerprint (Separate.pack [Separate.pack [], ps, Pretty.termAt 0 body, exports])
  actual <- right (Open.check env [(op,poly),(arg,ty)] body)
  check "repeated operator uses retain proof text, hint spelling and right-child parentheses"
    (H.unpack expected) (H.unpack (Open.fingerprint actual))

nestedInstantiationChecks = do
  let a = T.XTyVar 0
      b = T.XTyVar 1
      int = T.XCon "Int" []
      star = T.Star
      unary = T.KArrow star star
      env = M.singleton b T.XBot
      kinds = Data.withKinds [("Wrap",unary),("Higher",T.KArrow unary star),("Partial",T.KArrow star unary)]
      via name t = T.XCon name [t]
      wrap = via "Wrap"
      scheme = T.XForall a T.XBot (T.XArrow (T.XVar a) (wrap (T.XVar a)))
      instantiate t = T.XThen (T.XInner (T.XBottom t)) T.XElim
      observe result = case result of
        T.Left reason -> Left (H.unpack reason)
        T.Right ty -> Right (H.unpack (Pretty.prettyType ty))
      compareProof source proof = check "kind-preserving instantiation agrees with the independent checker"
        (observe (Independent.checkComputationIn kinds env proof source))
        (observe (XCheck.checkComputationIn kinds env proof source))
  forM_ [int,T.XVar b,iterate wrap int !! 48,via "Unknown" (via "Unknown" int),
         via "Higher" (via "Partial" int),via "Higher" (via "Higher" (T.XCon "Wrap" [])),
         via "Partial" (via "Partial" int),wrap (via "Higher" int),wrap (T.XVar (T.XTyVar 4)),
         wrap (T.XCon "Wrap" [int,int]),T.XArrow (via "Partial" int) int] $ \arg ->
    compareProof scheme (instantiate arg)
  let capture = T.XForall a T.XBot (T.XForall b T.XBot (T.XArrow (T.XVar a) (T.XVar b)))
      higher = T.XForall a (T.XCon "Wrap" []) (T.XApply (T.XVar a) int)
  compareProof capture (instantiate (wrap (T.XVar b)))
  compareProof higher T.XElim
  compareProof scheme (T.XThen (T.XInner (T.XBottom (wrap int))) (T.XOuter a T.XRefl))
  compareProof scheme (T.XThen (T.XInner (T.XBottom (via "Higher" int))) (error "forced later proof"))
  compareProof int (T.XInner (error "forced inner proof of non-quantifier"))

denseGraphPlanChecks :: IO ()
denseGraphPlanChecks = do
  let shared = W.VNode 17 [W.VText "型λ😀",W.VBits (-3),W.VInt 7]
      wide = W.VNode 99 [W.VNode 43 [W.VInt i,shared] | i <- [0..2047]]
      roots = [wide,shared,wide]
      require (T.Left reason) = fail (H.unpack reason)
      require (T.Right value) = pure value
      nodeShape node = case node of
        W.GInt value -> (0,value,"",[])
        W.GBits value -> (1,value,"",[])
        W.GText value -> (2,0,H.unpack value,[])
        W.GNode tag children -> (3,tag,"",children)
      snapshot graph = do
        nodes <- mapM (\i -> do
          shape <- nodeShape <$> require (W.lookupGraphNode graph i)
          depth <- require (W.graphNodeDepth graph i)
          pure (shape,depth)) [0..W.graphNodeCount graph-1]
        stats <- require (W.graphResourceStats graph)
        expanded <- require (W.graphExpandedWork graph)
        admitted <- require (W.graphAdmittedWork graph)
        pure (W.graphRoots graph,nodes,expanded,admitted,
              map ($ stats) [W.resourceBytes,W.resourceNodes,W.resourceEdges,W.resourceSymbols,
                             W.resourceSymbolBytes,W.resourceDepth,W.resourceMaxSymbolBytes,
                             W.resourceExpandedNodes,W.resourceExpandedTextBytes,W.resourceExpandedWork])
  forM_ [W.defaultLimits,W.indexedTextLimits] $ \limits -> do
    plan <- require (W.prepareGraphPlan limits roots)
    planned <- require (W.realizeGraphPlan plan)
    check "the planner shares distinct scalar and constructor entries" 4100 (W.graphNodeCount planned)
    bytes <- W.encode limits 8 roots >>= require
    decoded <- W.decodeGraph limits 8 bytes >>= require
    expected <- snapshot decoded
    actual <- snapshot planned
    check "planned and decoded postorder IDs, values, depths and resource charges" expected actual

  -- The same integer may occur as a tag, a literal and a child ID.
  -- Keep empty constructors distinct even in the long-column planner.
  let tags = [0,1,65535,65536,2147483647]
      cells = concat [[W.VInt t,W.VNode t [],W.VNode t [W.VInt t],W.VNode t [W.VInt t,W.VInt t]] | t <- tags]
      column = W.VNode 0 (take 2048 (cycle (map (\t -> W.VNode t []) (take 3 tags))))
      repeated = cells ++ [column,column] ++ cells
  graph <- require (W.planGraph W.defaultLimits repeated)
  check "empty nodes share only identical tags" 21 (W.graphNodeCount graph)
  check "empty nodes keep their first postorder ID"
    ([0..19] ++ [20,20] ++ [0..19]) (W.graphRoots graph)
  wire <- W.encode W.defaultLimits 8 repeated >>= require
  restored <- W.decodeGraph W.defaultLimits 8 wire >>= require
  expected <- snapshot graph
  actual <- snapshot restored
  check "empty nodes preserve work and ordered edges in the writer and reader" expected actual

applicationPatternChecks = do
  let named text fields = W.VNode 82 [W.VText text,W.VNode 1 fields]
      names = [named "A" [],named "長😀" [],named "A" [],named "長😀" [W.VInt 2],named "A" []]
      encoded action = do
        value <- action
        case value of
          T.Left m -> pure (Left (H.unpack m))
          T.Right b -> do
            n <- Prim.lengthByteArray b
            Right <$> mapM (Prim.readByteArray b) [0..n-1]
  forM_ [W.defaultLimits,W.Limits 1024 8 128 256 32 64 8 19] $ \limits -> do
    expected <- encoded (W.encode limits 8 names)
    actual <- encoded (W.encodeAtoms Structure.termAtomShapes limits 8 names)
    check "named constructor atoms preserve bytes and resource diagnostics" expected actual
  let groundArg name = Structure.toXComputation (T.XThen (T.XInner (T.XBottom (T.XCon name []))) T.XElim)
      composeArgs a b = W.VNode 58 [a,b]
      smallA = groundArg "Int"
      wideB = groundArg "λ😀"
      emptyC = groundArg ""
      leftProof = composeArgs (composeArgs smallA wideB) emptyC
      rightProof = composeArgs smallA (composeArgs wideB emptyC)
      proofRoots = [leftProof,leftProof,rightProof,rightProof]
      partialProof = composeArgs (composeArgs (W.VNode (-1) (error "forced invalid child fields")) wideB)
        (error "forced a later proof")
  forM_ [127,128,130] $ \budget -> do
    expected <- encoded (W.encodeRootBounded W.defaultLimits budget 8 proofRoots)
    actual <- encoded (W.encodeRootsWithAtoms Structure.termAtomShapes W.defaultLimits budget 8 proofRoots)
    check "repeated ground compositions preserve UTF-8 costs, grouping and canonical bytes" expected actual
    check "four mixed-name proof triples cost exactly 128 work units"
      (budget >= 128) (case actual of Right _ -> True; _ -> False)
  rejectedProof <- encoded (W.encodeAtoms Structure.termAtomShapes W.defaultLimits 8 [leftProof,leftProof,partialProof])
  check "a cached composition miss preserves the first invalid tag before the right subtree"
    (Left "binary constructor tag out of range") rejectedProof
  let v n = T.XTyVar n
      ty n = T.XVar (v n)
      groundScheme vars lastBound = foldr (\(i,lower) body -> T.XForall (v i) lower body)
        (T.XArrow (ty 0) (T.XArrow (ty 1) (ty 0))) (zip vars [T.XBot,T.XBot,lastBound])
      observe ty0 = case ty0 of
        Inference.GroundVar i -> Left i
        Inference.GroundArrow _ _ -> Right (0::Int)
        Inference.GroundCon _ _ -> Right 1
        Inference.GroundApply _ _ -> Right 2
      view ground = case ground of
        T.Left why -> Left (H.unpack why)
        T.Right (body,slots,Inference.GroundState next known ranks serial) ->
          Right (observe body,[(XT.tyVarId binder,observe ty0) | (binder,ty0)<-slots],next,IntMap.keys known,IntMap.toList ranks,serial)
  forM_ [groundScheme [0,1,2] T.XBot,groundScheme [1,0,1] (T.XBotKind T.Star),
         groundScheme [0,1,2] (ty 0),T.XVar (v 841)] $ \scheme -> do
    let prepare = Inference.prepareGroundScheme scheme
    forM_ [-3,0,8,4102] $ \start -> do
      let state = Inference.GroundState start (IntMap.singleton 2 (Inference.GroundCon "Int" [])) (IntMap.singleton 2 3) 53
      check "a prepared ground scheme preserves fresh identities and its starting environment"
        (view (Inference.groundScheme M.empty [] state scheme)) (view (prepare state))
  let emptyChild = W.VNode 1 []
      unaryChild = W.VNode 11 [W.VInt 4]
      atomChild = W.VNode 82 [W.VText "A",emptyChild]
      branchChild = W.VNode 72 [atomChild,unaryChild]
      firstRoot = W.VNode 13 [branchChild,unaryChild,emptyChild,atomChild,branchChild]
      testRoots = [firstRoot,branchChild,emptyChild]
      projected = W.encodeMappedRootsWithAtoms
        (maybe firstRoot id) Structure.termAtomShapes W.defaultLimits
      sourceRows = [Nothing,Just branchChild,Just emptyChild]
      expectedTables = W.Tables [W.Symbol "A" 1]
        [W.EText 0,W.ENode 1 [],W.ENode 82 [0,1],W.EInt 4,W.ENode 11 [3],
         W.ENode 72 [2,4],W.ENode 13 [5,4,1,2,5]] [6,5,1] 1 7 3 10
  expectedLayout <- case W.layout W.defaultLimits expectedTables of
    T.Left why -> fail (H.unpack why)
    T.Right layout -> pure layout
  expectedWire <- encoded (W.encodeTables 8 expectedLayout expectedTables)
  case expectedWire of
    Left why -> fail why
    Right _ -> pure ()
  -- Nullary fast path (tag 0/1/127 vs general tag 128), exact 80B CRC32 floor,
  -- symbol varint/zeroChunks boundaries, prefix checksum isolation, and malformed
  -- encodeTables layout/symbol guard controls.
  let sameValue (W.VInt a) (W.VInt b) = a == b
      sameValue (W.VBits a) (W.VBits b) = a == b
      sameValue (W.VText a) (W.VText b) = H.v_eqString a b
      sameValue (W.VNode t1 cs1) (W.VNode t2 cs2) =
        t1 == t2 && length cs1 == length cs2 && and (zipWith sameValue cs1 cs2)
      sameValue _ _ = False
      sameValues xs ys = length xs == length ys && and (zipWith sameValue xs ys)
      nullaryRoots = [W.VNode 0 [], W.VNode 1 [], W.VNode 127 [], W.VNode 128 []]
  nullaryBytes <- W.encode W.defaultLimits 8 nullaryRoots >>= \r -> case r of
    T.Left why -> fail (H.unpack why)
    T.Right bs -> pure bs
  nullaryDecoded <- W.decode W.defaultLimits 8 nullaryBytes
  case nullaryDecoded of
    T.Left why -> fail (H.unpack why)
    T.Right vals -> check "nullary ENode fast-path tags 0/1/127 and general 128 round-trip"
      True (sameValues nullaryRoots vals)
  minBytes <- W.encode W.defaultLimits 8 [] >>= \r -> case r of
    T.Left why -> fail (H.unpack why)
    T.Right bs -> pure bs
  minLen <- Prim.lengthByteArray minBytes
  check "empty wire graph hits exact 80-byte CRC32 minimum" 80 minLen
  minCrcFast <- Prim.byteArrayCRC32 minBytes 76 4
  minCrcRef <- W.checksum minBytes 80
  check "80-byte byteArrayCRC32 matches legacy checksum" minCrcRef minCrcFast
  -- Prefix checksum must ignore trailing bytes past declared size (< 1024 B).
  paddedBytes <- Prim.newByteArray (minLen + 5) 255
  forM_ [0 .. minLen - 1] $ \idx -> Prim.readByteArray minBytes idx >>= Prim.writeByteArray paddedBytes idx
  paddedPrefixCrc <- W.checksum paddedBytes minLen
  check "prefix checksum over padded array matches exact 80-byte CRC" minCrcRef paddedPrefixCrc
  -- Symbol lengths spanning zeroSmall (1/2/3) + node payload crossing 4096B zeroChunks boundary.
  let symBoundaryRoots =
        [ W.VText (H.literal (replicate n 'a')) | n <- [0, 1, 127, 128, 16384] ] ++
        [ W.VNode (fromIntegral (i `mod` 130)) [W.VInt (fromIntegral i)] | i <- [0 .. 1200 :: Int] ]
  symWire <- W.encode W.defaultLimits 8 symBoundaryRoots >>= \r -> case r of
    T.Left why -> fail (H.unpack why)
    T.Right bs -> pure bs
  symDecoded <- W.decode W.defaultLimits 8 symWire
  case symDecoded of
    T.Left why -> fail (H.unpack why)
    T.Right vals -> check "zeroSmall and multi-chunk zeroChunks (>4096B) round-trip cleanly"
      True (sameValues symBoundaryRoots vals)
  -- Malformed Layout/Tables passed directly to exported encodeTables must fall back
  -- cleanly to measured-size mismatch instead of panicking in encodeTablesOwned.
  let W.Layout t0 sc sl nc no0 nl ec rc ro0 rl nw sw = expectedLayout
      badNodeOffsetLayout = W.Layout (t0 + 4) sc sl nc (no0 + 1) nl ec rc (ro0 + 1) rl nw sw
      badTotalLayout = W.Layout (t0 + 4) sc sl nc no0 nl ec rc ro0 rl nw sw
      badSymTables = W.Tables [W.Symbol "AB" 1]
        [W.EText 0,W.ENode 1 [],W.ENode 82 [0,1],W.EInt 4,W.ENode 11 [3],
         W.ENode 72 [2,4],W.ENode 13 [5,4,1,2,5]] [6,5,1] 1 7 3 10
  forM_ [("nodeOffset mismatch", badNodeOffsetLayout, expectedTables),
         ("total > rootEnd", badTotalLayout, expectedTables),
         ("mismatched symbol byte size", expectedLayout, badSymTables)] $ \(label, badLayout, badTables) -> do
    res <- encoded (W.encodeTables 8 badLayout badTables)
    check ("malformed encodeTables rejects safely: " ++ label)
      (Left "binary encoder internal measured-size mismatch") res
  forM_ [W.encode W.defaultLimits 8 testRoots,
         W.encodeRootsWithAtoms Structure.termAtomShapes W.defaultLimits 30 8 testRoots,
         projected 30 8 sourceRows] $ \action -> do
    bytes <- encoded action
    check "binary children retain left-to-right IDs across unary, wide and repeated atom parents"
      expectedWire bytes
  tooSmall <- encoded (W.encodeRootsWithAtoms Structure.termAtomShapes W.defaultLimits 29 8 testRoots)
  check "repeated atoms and root references consume exact expanded work"
    (Left "binary expanded-work limit exceeded") tooSmall
  projectedSmall <- encoded (projected 29 8 sourceRows)
  check "projected roots charge all repeated atoms" tooSmall projectedSmall
  let laterRow = error "unplanned root projected"
  counted <- encoded (projected 1 8 [laterRow,laterRow])
  check "root count precedes projection" (Left "binary list count limit exceeded") counted
  early <- encoded (projected 21 8 [Nothing,laterRow])
  check "failure in the first projected root leaves later rows lazy"
    (Left "binary expanded-work limit exceeded") early
  invalid <- encoded (projected 1 (-1) (error "invalid schema demanded rows"))
  check "schema is checked before counting mapped roots" (Left "binary schema ID out of range") invalid
  let indexedLimits = W.IndexedText (W.Limits 1024 8 32 64 12 12 8 5)
      shortIndexedLimits = W.IndexedText (W.Limits 1024 8 32 64 12 12 8 4)
      smallSymbolLimits = W.IndexedText (W.Limits 1024 8 5 64 12 12 8 5)
      indexedLeaf = W.VNode 1 [W.VText "shared name"]
      indexedRoot = W.VNode 2 [indexedLeaf, indexedLeaf]
  indexed <- W.encode indexedLimits 8 [indexedRoot]
  case indexed of
    T.Left why -> fail (H.unpack why)
    T.Right bytes -> do
      ordinary <- encoded (W.encode W.defaultLimits 8 [indexedRoot])
      actual <- encoded (pure (T.Right bytes))
      check "indexed text preserves the canonical wire bytes" ordinary actual
      graph <- W.decodeGraph indexedLimits 8 bytes
      opened <- case graph of
        T.Left why -> fail (H.unpack why)
        T.Right value -> pure value
      case W.graphRoots opened of
        [root] -> case W.lookupGraphNode opened root of
          T.Right (W.GNode 2 [a, b]) -> check "indexed text retains one child index" a b
          _ -> fail "invalid indexed text test node"
        _ -> fail "invalid indexed text test roots"
      let work answer = case answer of
            T.Left why -> Left (H.unpack why)
            T.Right value -> Right value
      check "indexed text admits by node visits" (Right 5) (work (W.graphAdmittedWork opened))
      check "expanded statistics still cover repeated text" (Right 27) (work (W.graphExpandedWork opened))
      expanded <- W.decode indexedLimits 8 bytes
      check "generic expansion charges text per occurrence" (Left "binary expanded-work limit exceeded")
        (case expanded of T.Left why -> Left (H.unpack why); T.Right _ -> Right ())
  rejectedNodes <- encoded (W.encode shortIndexedLimits 8 [indexedRoot])
  check "indexed text still bounds expanded node visits" (Left "binary expanded-work limit exceeded") rejectedNodes
  rejectedText <- encoded (W.encode smallSymbolLimits 8 [indexedRoot])
  check "indexed text still bounds physical symbol bytes" (Left "binary symbol byte limit exceeded") rejectedText
  let underDepth = W.Limits 1024 8 32 64 12 12 1 8
      underWork = W.Limits 1024 8 32 64 12 12 8 3
      defer = error "forced a field after its limiting failure"
  forM_ [(underDepth,W.VNode 72 [defer,defer],"binary graph depth limit exceeded"),
         (underWork,W.VNode 72 [W.VNode 9 [W.VInt 1],defer],"binary expanded-work limit exceeded"),
         (W.defaultLimits,W.VNode 72 [W.VNode (-1) defer,defer],"binary constructor tag out of range")] $
    \(limits,value,why) -> do
      failed <- encoded (W.encode limits 8 [value])
      check "binary planning returns its leftmost limit before later field demand" (Left why) failed
  let wireVar i hint = W.VNode 70 [W.VNode 31 [W.VInt i,W.VText hint]]
      wireLeaf ty = W.VNode 58 [W.VNode 53 [W.VNode 51 [W.VNode 44 [W.VText ty,W.VNode 1 []]]],W.VNode 55 []]
      wireJoin x y = W.VNode 58 [x,y]
      wireHead i hint pr = W.VNode 72 [W.VNode 74 [wireVar i hint,pr],wireVar 0 "step"]
      wireProof = wireJoin (wireJoin (wireLeaf "λ") (wireLeaf "")) (wireLeaf "Int")
      wireApp h z = W.VNode 72 [h,z]
      wireChain hs = foldr wireApp (wireVar 2 "tail") hs
      wireSame = wireHead 1 "compose" wireProof
      wireOther = wireHead 3 "compose" wireProof
      wireRoots = [wireChain [wireSame,wireSame,wireSame,wireOther,wireSame],
                   wireChain [wireOther,wireOther,wireOther]]
  forM_ [300,600,2000] $ \budget -> do
    expected <- encoded (W.encodeRootBounded W.defaultLimits budget 8 wireRoots)
    actual <- encoded (W.encodeRootsWithAtoms Structure.termAtomShapes W.defaultLimits budget 8 wireRoots)
    check "admitted left subtrees preserve binder IDs, bytes and aggregate work" expected actual
  let groundBinder n = T.XTyVar n
      bottom n body = T.XForall (groundBinder n) T.XBot body
      groundInt = Inference.GroundCon "Int" []
      groundBool = Inference.GroundCon "Bool" []
      arguments = zip (map groundBinder [0,1,2]) [groundInt,groundBool,Inference.GroundArrow groundInt groundBool]
      evidenceState = Inference.GroundState 0 IntMap.empty IntMap.empty 5
      groundResult result = case result of
        T.Left msg -> pure (Left (H.unpack msg))
        T.Right proof -> encoded (W.encode W.defaultLimits 8 [Structure.toXComputation proof])
      ret = T.XArrow (T.XVar (groundBinder 0)) (T.XVar (groundBinder 2))
      sets = [arguments,take 2 arguments,arguments++[(groundBinder 1,groundInt)],
              reverse arguments,[(groundBinder 0, Inference.GroundVar 34)]]
  forM_ [bottom 0 (bottom 1 (bottom 2 ret)),
         bottom 0 (T.XForall (groundBinder 1) (T.XVar (groundBinder 0)) (bottom 2 ret)),
         bottom 0 (bottom 1 (bottom 1 ret))] $ \scheme -> do
    let Inference.GroundEvidence cached = Inference.prepareGroundEvidence scheme
    forM_ sets $ \inventory -> do
      expected <- groundResult (Inference.groundEvidence evidenceState scheme inventory)
      actual <- groundResult (cached evidenceState inventory)
      check "ground binding preserves evidence bytes, shadowing and dependent bounds" expected actual
  let applyArg label = T.XThen (T.XInner (T.XBottom (T.XCon label []))) T.XElim
      balanced [p] = p
      balanced ps = let (a,b) = splitAt (length ps `div` 2) ps in T.XThen (balanced a) (balanced b)
      canonicalBytes phi change = encoded (W.encode W.defaultLimits 8
        [Structure.toXComputation (case change of T.Nothing -> phi; T.Just p -> p)])
      -- Keep the general DAG finalizer as an independent shape oracle.
      compareForest proof = do
        graph <- checkedWire (W.planGraph W.defaultLimits [Structure.toXComputation proof])
        root <- case W.graphRoots graph of
          [identity] -> pure identity
          _ -> fail "expected one proof root"
        result <- checkedWire (Source.finalSyntaxRun graph
          [Source.FinalVisit root (Source.FinalComputation proof)] []
          (Source.FinalSyntaxState M.empty M.empty 0 0 0))
        normalized <- checkedWire (Source.finalSyntaxComputation result)
        change <- checkedWire (Source.rewriteProof proof)
        expected <- canonicalBytes normalized T.Nothing
        actual <- canonicalBytes proof (Edit.canonicalEdit proof)
        public <- canonicalBytes proof change
        check "public proof editing retains the full graph finalizer" expected public
        check "canonical compositions have the graph finalizer's grouping and argument order" expected actual
        let needsEdit p = case Source.finalCheckedTreeGeometry 16384 (T.XTypeApp (T.XIntTerm 0) p) of
              T.Just b -> [b]
              T.Nothing -> []
        check "the checked cursor detects exactly the changed forests"
          [not (Source.finalSyntaxUnchanged root result)] (needsEdit proof)
        check "canonical proof is a fixed point" [False] (needsEdit normalized)
      checkedWire (T.Left why) = fail (H.unpack why)
      checkedWire (T.Right result) = pure result
  forM_ [2,3,4,5,7,16,31,64] $ \n ->
    forM_ [foldl1 T.XThen,foldr1 T.XThen,balanced] $ \group -> do
      compareForest (group (take n (cycle (map applyArg ["Int","型😀","Bool"]))))
      -- Padding raises the suffix to the next rank only for its carry.
      let a = T.XTyVar 7
          mixed = [T.XRefl,T.XHyp a,T.XElim,T.XIntroKind a (T.KArrow T.Star T.Star),
                   T.XInner (T.XThen T.XRefl (T.XThen T.XRefl T.XRefl)),
                   T.XOuter a (T.XBottom (T.XCon "List" [T.XVar a]))]
      compareForest (group (take n (cycle mixed)))
  let proof4 = foldr1 T.XThen (replicate 4 (applyArg "Bool"))
      raised n = iterate T.XInner (T.XThen (T.XThen T.XRefl T.XRefl) T.XRefl) !! n
      tooDeep (T.Left why) = H.unpack why == "binary graph depth limit exceeded"
      tooDeep _ = False
      tower f seed n = iterate f seed !! n
      outer = T.XVarTerm (T.XName 2 "g")
      call = T.XTypeApp (T.XVarTerm (T.XName 1 "f")) proof4
      four = tower (\t -> T.XApp t (T.XBoolTerm True)) call 4
      root n = T.XLet (T.XName 3 "out") (tower (T.XApp outer) four n) (T.XConstructor "()" [])
      admits t = case Source.finalCheckedTreeGeometry 16384 t of T.Just _ -> True; _ -> False
      wide = tower (\t -> T.XCon "P" [t,t]) (T.XCon "Z" []) 14
      row i = (T.XName i "x",T.XTyVar i,if i==40000 then T.Nothing else T.Just (T.XTyVar (i+1)))
      chain = tower (\t -> Inference.GroundTypeUse t groundBool)
        (Inference.GroundLiteral (T.XVarTerm (T.XName 4 "pick"))) 10000
  check "projection columns need no return stack" True
    (admits (T.XProjection (map row [1..40000]) (T.XName 1 "x")))
  check "a shallow branching type has strict wire height" 30 (Edit.wireTypeDepth wide)
  check "admission sees the depth before a height-reducing regrouping"
    [True,False] (map (admits . Inference.groundCheckTerm . root) [16370,16371])
  -- A grouped root moves down 2*(16-1) more levels during restoration.
  -- The ordinary XLet boundary above loses another 16 lambdas and one forall.
  let labels = [H.literal ("d" ++ show i) | i <- [1..16]]
      grouped = [(0::Int,("group"::String,T.Nothing,T.SBindDictionaries labels (T.SConstructor "()")))]
      domain = T.XCon "D" []
      resultVar = T.XTyVar 100
      arrows = foldr T.XArrow (T.XVar resultVar) (replicate 16 domain)
      declaration body = T.XLet (T.XName 3 "group") body (T.XConstructor "()" [])
      restored prepare n = do
        let body = foldr (\(i,hint) -> T.XAbs (T.XName i hint) domain)
              (tower (T.XApp outer) four n) (zip [4..] labels)
        case prepare (declaration (T.XTypeAbs resultVar T.XBot body)) of
          T.XLet _ (T.XTypeAbs _ _ args) _ -> do
            (_,rhs) <- checkedWire (Source.restoreDictionaryArrows resultVar T.XBot (-1)
              [(hint,"C","D") | hint <- labels] arrows args)
            pure (admits (declaration rhs))
          _ -> fail "missing grouped declaration"
  pair <- mapM (restored (Inference.groundCheckGroup grouped)) [16323,16324]
  check "admission uses the restored depth of all sixteen dictionaries" [True,False] pair
  early <- restored Inference.groundCheckTerm 16324
  check "premature balancing would mask the grouped depth error" True early
  let fits frame = case Source.finalGeometryWalkUsing True True False Edit.ignoreText maxBound frame 100 100 False of
        T.Just _ -> True
        _ -> False
      at d t = fits (Source.GeometryTerm d t (Source.GeometryRoots []))
  check "a scalar child may end exactly at maxBound but cannot wrap around"
    [True,False,False,False]
    [at (maxBound-1) (T.XIntTerm 0),at maxBound (T.XIntTerm 0),
     at (maxBound-1) (T.XPrimitive T.PAddInt []),
     fits (Source.GeometryRoots [(maxBound,False,[W.VNode 1 [W.VInt 0]])])]
  check "the public proof editor retains its wire error" True (tooDeep (Source.rewriteProof (raised 16384)))
  check "a long local instantiation is grouped once at its final depth" True
    (case Inference.groundSeal evidenceState (Inference.GroundBoundUse chain) of
       T.Right term -> case Inference.groundCheckTerm term of
         T.XTypeApp _ proof -> Edit.isCanonicalForest proof && Edit.wireComputationDepth proof < 64
         _ -> False
       _ -> False)
  let over d p = case Edit.scanProof False Edit.ignoreText maxBound d p 12 12 of
        T.Nothing -> True
        _ -> False
  check "absolute proof depth has no wrapping successor"
    [False,True,True,True] [over maxBound T.XRefl, over maxBound (T.XInner T.XRefl),
                           over (maxBound-1) (T.XHyp (T.XTyVar 0)),over (maxBound-1) (T.XBottom (T.XVar (T.XTyVar 1)))]
  let argument ty = Structure.toXComputation (T.XThen (T.XInner (T.XBottom (T.XCon ty []))) T.XElim)
      intArg = argument "Int"
      wideArg = argument "型λ😀"
      proofs = [intArg,intArg,W.VNode 58 [intArg,wideArg],wideArg,intArg]
      badProof = W.VNode 58 [W.VNode 53 [W.VNode 51 [W.VNode 44 [W.VText "Int",W.VNode 1 []]]],
                             W.VNode (-1) (error "forced children of invalid proof tag")]
      graphWork plan = case plan of
        T.Left message -> Left (H.unpack message)
        T.Right admitted -> case W.realizeGraphPlan admitted of
          T.Left message -> Left (H.unpack message)
          T.Right graph -> case W.graphExpandedWork graph of
            T.Left message -> Left (H.unpack message)
            T.Right work -> Right (W.graphRoots graph,W.graphNodeCount graph,work)
  forM_ [W.defaultLimits,W.Limits 2048 8 128 256 64 128 16 32,
         W.Limits 2048 8 128 256 64 128 4 1024] $ \limits ->
    forM_ [proofs,proofs ++ [badProof]] $ \roots -> do
      direct <- encoded (W.encode limits 8 roots)
      actual <- encoded (W.encodeAtoms Structure.termAtomShapes limits 8 roots)
      check "ground type proof preserves wire bytes and first failed limit" direct actual
      check "ground type proof preserves DAG roots, distinct nodes and expanded work"
        (graphWork (W.prepareGraphPlan limits roots))
        (graphWork (W.prepareGraphPlanWithAtoms Structure.termAtomShapes limits roots))
  let right (T.Right value) = pure value
      right (T.Left message) = fail (H.unpack message)
      rejected (T.Left _) = True
      rejected _ = False
      add a b = T.XApp (T.XApp (T.XPrimitive T.PAddInt []) a) b
      tree [x] = x
      tree xs = let (l,r) = splitAt (length xs `div` 2) xs in add (tree l) (tree r)
      arg = T.XName 0 "arg:λ"
      result = T.XName 1 "export😀"
      ty = T.XCon "Int" []
      bodies = [take 32 (iterate (+7) (maxBound-4)),replicate 32 minBound,
                take 63 (cycle [maxBound,0,7,7,-1,minBound]),
                take 64 (cycle [-10001,-1000,-101,-100,-99,-10,-9,0,9,10,99,100,101,9999,10000])]
  let var n = T.XVar (T.XTyVar n)
      xarrow = T.XArrow
      scheme = foldr (\i -> T.XForall (T.XTyVar i) T.XBot)
        (xarrow (xarrow (var 4) (var 17)) (xarrow (xarrow (var 20) (var 4)) (xarrow (var 20) (var 17)))) [4,17,20]
      headName = T.XName 55 "λ→"
      argName = T.XName 62 "変換"
      argType = Inference.GroundArrow (Inference.GroundCon "Int" []) (Inference.GroundCon "Bool" [])
      start = Inference.GroundState 19 IntMap.empty IntMap.empty 77
      order a b = if a < b then -1 else if a == b then 0 else 1
      apply bind = Inference.groundInfer
        (M.fromList order [(1,bind headName scheme),(2,Inference.GroundLocal argName argType)])
        M.empty start (T.SApp (T.SGlobal (V.fromInt 1) "ignored") (T.SGlobal (V.fromInt 2) "ignored"))
      close bind expectedSlots = case apply bind of
        T.Left message -> fail (H.unpack message)
        T.Right (term,actual,st@(Inference.GroundState next known _ serial)) -> do
          check "closed-arrow operand preserves reservations" (23,77,expectedSlots) (next,serial,IntMap.size known)
          let from = Inference.GroundCon "String" []
              to = Inference.GroundCon "Bool" []
              wanted = Inference.GroundArrow (Inference.GroundArrow from (Inference.GroundCon "Int" []))
                         (Inference.GroundArrow from to)
          solved <- right (Inference.groundUnify st actual wanted)
          sealed <- right (Inference.groundSeal solved term)
          encoded (W.encode W.defaultLimits 8 [Structure.toXTerm sealed])
  ordinaryOperand <- close Inference.prepareGroundImport 2
  forwardedOperand <- close Inference.prepareGroundApplication 1
  deferredOperand <- close Inference.GroundDeferred 1
  check "deferred function prepares the same closed operand" forwardedOperand deferredOperand
  check "forward closed operands with the ordinary quantified proof bytes" ordinaryOperand forwardedOperand
  do
    let v n=T.XVar(T.XTyVar n)
        arrow=T.XArrow
        forallIds ids body=foldr (\n -> T.XForall (T.XTyVar n) T.XBot) body ids
        i=T.XCon "Int" []
        scheme=forallIds [19,3,8] (arrow (arrow (v 19) (v 3))
          (arrow (arrow (v 8) (v 19)) (arrow (v 8) (v 3))))
        bindings make=M.fromList H.v_compareString
          [("outer",make (T.XName 1 "outer") scheme),("offset",make (T.XName 2 "offset") (arrow i i)),
           ("zero",make (T.XName 3 "zero") (forallIds [54] (arrow (v 54) (v 54))))]
        expr n=T.SApp (foldr (\_ -> T.SApp (T.SApp (T.SVar "outer") (T.SVar "offset")))
          (T.SVar "zero") [1..n]) (T.SIntLit 8)
        infer n make=Inference.groundInfer M.empty (bindings make) (Inference.GroundState 0 IntMap.empty IntMap.empty 3) (expr n)
    forM_ [2,17::Int] $ \n -> do
      (before,_,oldState)<-right (infer n Inference.prepareGroundImport)
      (term,_,st@(Inference.GroundState next known ranks serial))<-right (infer n Inference.prepareGroundApplication)
      check "nested second-operand forwarding retains just the sentinel and the identity instance"
        (fromIntegral(5*n+2),3,1,3) (next,IntMap.size known,IntMap.size ranks,serial)
      oldTerm<-right (Inference.groundSeal oldState before)
      newTerm<-right (Inference.groundSeal st term)
      oldBytes<-encoded (W.encode W.defaultLimits 8 [Structure.toXTerm oldTerm])
      newBytes<-encoded (W.encode W.defaultLimits 8 [Structure.toXTerm newTerm])
      (lazyTerm, _, lazyState) <- right (infer n Inference.GroundDeferred)
      sealed <- right (Inference.groundSeal lazyState lazyTerm)
      deferredBytes <- encoded (W.encode W.defaultLimits 8 [Structure.toXTerm sealed])
      check "deferred values and second operands preserve ground proofs" oldBytes deferredBytes
      check "nested callback inference preserves exact ground evidence bytes" oldBytes newBytes
  env <- right (Open.environment [])
  forM_ bodies $ \xs -> do
    let source = T.XLet result (tree [add (T.XVarTerm arg) (T.XIntTerm n) | n <- xs]) (T.XConstructor "()" [])
    checked <- right (Open.check env [(arg,ty)] source)
    let frame = Separate.pack [Separate.pack [], Separate.pack [Separate.pack ["0", "arg:λ", "Int"]],
          Pretty.termAt 0 source, Separate.pack [Separate.pack ["export😀", "Int"]]]
    check "compact signed-literal fingerprint matches the complete pretty-printed frame"
      (H.unpack (Separate.fingerprint frame)) (H.unpack (Open.fingerprint checked))
    graph <- right (W.planGraph W.defaultLimits [Open.encodeRaw (W.VNode 1 []) "raw" "unit" checked])
    W.GNode 425 [_,record] <- right (W.lookupGraphNode graph (head (W.graphRoots graph)))
    W.GNode 440 [_,_,_,_,body,_,_] <- right (W.lookupGraphNode graph record)
    restored <- right (Structure.storedTerm graph body)
    unless (H.unpack (Pretty.prettyTerm restored) == H.unpack (Pretty.prettyTerm source)) (fail "stored checked application term")
    unless (rejected (Structure.fromGraphXTerm graph body)) (fail "unversioned term reader accepted application pattern")
  -- The compact coder must visit references and the raw header before it
  -- probes the literal stream. The ordinary frame fixes the error order.
  let rawRefs = W.VNode 1 []
      diskError root = do
        outcome <- try (evaluate (case W.planGraph W.defaultLimits [root] of
          T.Left message -> error (H.unpack message)
          T.Right graph -> length (W.graphRoots graph))) :: IO (Either ErrorCall Int)
        pure (either (Just . takeWhile (/= '\n') . displayException) (const Nothing) outcome)
      badValues = error "first literal" : error "later literal" : replicate 16 0
      body = T.XLet result (tree (map T.XIntTerm badValues)) (T.XConstructor "()" [])
  checked <- right (Open.check env [] body)
  forM_ [(rawRefs,"raw","unit","first literal"),(W.VText (error "references"),error "stage","unit","references"),
         (rawRefs,error "stage",error "name","stage"),(rawRefs,"raw",error "name","name")] $
    \(refs,stage,name,expected) -> do
      old <- diskError (W.VNode 425 [refs,Open.encodeBody stage name checked])
      compact <- diskError (Open.encodeRaw refs stage name checked)
      check "ordinary open-body error" (Just expected) old
      check "ordered compact-body error" old compact
  let hole = W.VNode 87 []
      join i j = W.VNode 88 [W.VInt i,W.VInt j]
      run n = W.VNode 89 [W.VInt maxBound,W.VInt 1,W.VInt n]
      pattern rows numbers root = W.VNode 86 [W.VNode 1 rows,W.VNode 1 numbers,W.VInt root]
      rows = [hole,join 0 0,join 1 1,join 2 2]
      good = pattern rows [run 8] 3
      malformed = [pattern [hole,join 1 0] [run 8] 1,pattern rows [run 7] 3,
                   pattern rows [run 9] 3,pattern (hole:[join n n | n <- [0..28]]) [run 8] 29,
                   pattern [hole,join 0 0,join 0 0,join 2 2,join 3 3] [run 8] 4]
  forM_ malformed $ \raw -> do
    graph <- right (W.planGraph W.defaultLimits [raw])
    unless (rejected (Structure.storedTerm graph (head (W.graphRoots graph)))) (fail "malformed application pattern")
  let ctor = T.XConstructor "C:λ" []
      stop = T.XConstructor "end" []
      repeatRow n = W.VNode 88 [W.VInt 2,W.VInt 3,W.VInt n]
      spine n = pattern [hole,Structure.toXTerm ctor,join 1 0,Structure.toXTerm stop,repeatRow n] [run 257] 4
      terms = take 257 (iterate (+1) maxBound)
      original = foldr (\n t -> T.XApp (T.XApp ctor (T.XIntTerm n)) t) stop terms
  graph11 <- right (W.planGraph W.defaultLimits [spine 257])
  raw11 <- right (W.planGraph W.defaultLimits [Structure.toXTerm original])
  logicalWork <- right (W.graphExpandedWork raw11)
  (spinePlans,charged) <- right (Structure.admitPatternsWith True True graph11 logicalWork)
  check "count each constructor, UTF-8 name and signed slot" logicalWork charged
  unless (rejected (Structure.admitPatternsFor True graph11 logicalWork)) (fail "older schema admitted a repeated head")
  unless (rejected (Structure.admitPatternsWith True True graph11 (logicalWork-1))) (fail "undercharged repeated head")
  [restored11] <- right (Structure.decodeStoredManyWith spinePlans graph11 (W.graphRoots graph11))
  restoredBody <- right (Structure.expectXTerm restored11)
  expectedBytes <- encoded (W.encode W.defaultLimits 8 [Structure.toXTerm original])
  restoredBytes <- encoded (W.encode W.defaultLimits 8 [Structure.toXTerm restoredBody])
  check "source order and signed wrapping in repeated application heads" expectedBytes restoredBytes
  forM_ [-1,1,256,16384,maxBound] $ \count -> do
    invalid <- right (W.planGraph W.defaultLimits [spine count])
    unless (rejected (Structure.admitPatternsWith True True invalid logicalWork)) (fail "invalid repeated application count")
  let chargeName text available = let size = H.v_stringUtf8Length text in
          if size <= available then T.Just (available-size) else T.Nothing
      compareGeometry bySpine d nodeBudget workBudget value = case
          Source.finalGeometryUsing bySpine bySpine chargeName d [(1,False,[value])] nodeBudget workBudget False of
            T.Nothing -> Nothing
            T.Just flag -> Just flag
      countNodes = 3 + 7 * 257
      chargeWork = 3 + H.v_stringUtf8Length "end" + 257 * (7 + H.v_stringUtf8Length "C:λ")
  forM_ [(260,countNodes,chargeWork),(259,countNodes,chargeWork),(260,countNodes-1,chargeWork),
         (260,countNodes,chargeWork-1)] $ \(d,n,w) ->
    check "repeated application finalization charges original depth, nodes and UTF-8 work"
      (compareGeometry False d n w (Structure.toXTerm original))
      (compareGeometry True d n w (spine 257))
  let checkedTree = T.XLet result (foldr (add . T.XIntTerm) (T.XIntTerm 0) terms) (T.XConstructor "()" [])
  checkedSpine <- right (Open.check env [] checkedTree)
  let decl = T.DataDeclK "Tree" [] [T.ConstructorDecl "End" [],
             T.ConstructorDecl "Branchλ" [T.Applied "Int" [],T.Applied "Tree" []]]
      leaf = T.XConstructor "End" []
      branch n tail = T.XApp (T.XApp (T.XConstructor "Branchλ" []) (T.XIntTerm n)) tail
      rhs = foldr branch leaf terms
      owner = T.XName 51 "rootλ"
      expression = T.XLet owner rhs (T.XConstructor "()" [])
      expected = Separate.fingerprint (Separate.pack [Separate.pack [Data.prettyDeclaration decl],
                 Separate.pack [],Pretty.termAt 0 expression,Separate.pack [Separate.pack ["rootλ","Tree"]]])
  declared <- right (Open.environment [decl])
  saved <- right (Open.check declared [] expression)
  check "repeated constructor fingerprints include every signed slot and parenthesis"
    (H.unpack expected) (H.unpack (Open.fingerprint saved))
  let wireRaw encode = encode (W.VNode 1 []) "raw" "checked" checkedSpine
  plainQuery <- right (W.planGraph W.defaultLimits [wireRaw Open.encodeRaw])
  compactQuery <- right (W.planGraph W.defaultLimits [wireRaw Open.encodeCheckedRaw])
  let payload graph = do
        W.GNode 425 [_,i] <- right (W.lookupGraphNode graph (head (W.graphRoots graph)))
        W.GNode kind [_,_,_,_,term,_,_] <- right (W.lookupGraphNode graph i)
        pure (kind,term)
  (oldTag,oldBody) <- payload plainQuery
  (newTag,newBody) <- payload compactQuery
  check "versioned private query body" (400,442) (oldTag,newTag)
  let digest encode = W.encode W.indexedTextLimits 6 [wireRaw encode] >>= right >>= Prim.byteArrayDigest
      verify saved = CrateGraph.finishContentHash True "checked" Source.KeepRawBody checkedSpine
        (Q.QueryNode "raw" saved [] (T.Just saved)) [] []
  current <- digest Open.encodeCheckedRaw
  previous <- digest Open.encodeRaw
  actual <- verify current >>= right
  check "ICH reproduces the current checked query payload" (H.unpack current) (H.unpack actual)
  stale <- verify previous
  unless (rejected stale) (fail "ICH accepted a pre-spine hash for a current checked query")
  oldTerm <- right (Structure.fromGraphXTerm plainQuery oldBody)
  newTerm <- right (Structure.storedTermWith True True compactQuery newBody)
  oldBytes <- encoded (W.encode W.defaultLimits 6 [Structure.toXTerm oldTerm])
  newBytes <- encoded (W.encode W.defaultLimits 6 [Structure.toXTerm newTerm])
  check "raw query storage restores exact checked syntax" oldBytes newBytes
  unless (rejected (Structure.storedTermFor True compactQuery newBody)) (fail "old query reader admitted a spine")
  do
    let pubVar = T.XTyVar 713
        pubOp = T.XName (-18) "polymorphic"
        pubOwner = T.XName 108 "result"
        pubLeaf ty = T.XThen (T.XInner (T.XBottom ty)) T.XElim
        pubTy = T.XForall (T.XTyVar 41) T.XBot (T.XCon "Int" [])
        pubRhs ev = T.XTypeAbs pubVar T.XBot (T.XTypeApp (T.XVarTerm pubOp) ev)
        pubDecl ev = T.XLet pubOwner (pubRhs ev) (T.XConstructor "()" [])
    pubEnv <- right (Open.environment [])
    forM_ [pubLeaf (T.XCon "Int" []),pubLeaf (T.XVar pubVar)] $ \ev -> do
      before <- right (Open.check pubEnv [(pubOp,pubTy)] (pubDecl ev))
      packed <- Open.makeCheckedPackage "retained-proof" "owner" [("group",before)] >>= right
      [(_,after)] <- pure (Open.packageFragments packed)
      forM_ [0,461,maxBound-8] $ \serial -> do
        let imports = M.singleton pubOp (T.XName 328 "foreign")
            (a,ab,at) = Open.linkBody serial imports before
            (b,bb,bt) = Open.linkBody serial imports after
            asWire names body = Structure.toXTerm body :
              [W.VNode 301 [Structure.toXName n,Structure.toXType ty] | (n,ty) <- names]
        expected <- encoded (W.encode W.defaultLimits 8 (asWire ab at))
        actual <- encoded (W.encode W.defaultLimits 8 (asWire bb bt))
        check "retained ground and bound-variable proofs preserve fresh serial, export IDs and the linked term" (a,expected) (b,actual)
  -- A type argument is part of the literal template's identity. Count both
  -- UTF-8 strings and all nodes of its original, fully explicit evidence.
  let unary v t = T.XTypeApp (T.XVarTerm v) (T.XThen (T.XInner (T.XBottom t)) T.XElim)
      ground n hint tyName = W.VNode 85 [W.VInt n, W.VText hint, W.VText tyName]
      hints = [(-4,"xλ","型"),(-4,"x😀","型"),(-4,"xλ","Int"),(9,"xλ","型")]
      groundRows = [ground n h t | (n,h,t) <- hints]
      leaves = [T.XApp (unary (T.XName n h) (T.XCon t [])) (T.XIntTerm 11) | (n,h,t) <- hints]
      logical = foldr1 T.XApp leaves
      -- Keep the first-use table order explicit, including collisions in
      -- both the printed hint and the numeric variable identity.
      shared = T.XApp logical logical
      cells = [hole,groundRows!!0,join 1 0,groundRows!!1,join 3 0,groundRows!!2,join 5 0,
               groundRows!!3,join 7 0,join 6 8,join 4 9,join 2 10,join 11 11]
      raw = pattern cells [W.VNode 89 [W.VInt 11,W.VInt 0,W.VInt 8]] 12
      ordinary = Structure.toXTerm shared
      charge txt remain = let size = H.v_stringUtf8Length txt in
          if size > remain then T.Nothing else T.Just (remain - size)
      geom stored nodes work depth value = case Source.finalGeometryWith stored charge depth
          [(1,False,[value])] nodes work False of
        T.Nothing -> Nothing
        T.Just answer -> Just answer
  wire <- right (W.planGraph W.defaultLimits [raw,raw])
  original <- right (W.planGraph W.defaultLimits [ordinary,ordinary])
  expanded <- right (W.graphExpandedWork original)
  _ <- right (Structure.admitPatternsFor True wire expanded)
  unless (rejected (Structure.admitPatternsFor True wire (expanded-1))) (fail "ground occurrence UTF-8 work")
  unless (rejected (Structure.admitPatterns wire expanded)) (fail "ground rows crossed the schema-9 boundary")
  loaded <- right (Structure.storedTermFor True wire (head (W.graphRoots wire)))
  check "ground argument identity, hint, evidence and spelling" (H.unpack (Pretty.prettyTerm shared)) (H.unpack (Pretty.prettyTerm loaded))
  forM_ [1..16] $ \depth ->
    forM_ [10,98,99,104,119,120,121,128,160,240] $ \nodes ->
      forM_ [19,120,160,211,218,224,260,512] $ \work ->
        check "ground finalization geometry" (geom False nodes work depth ordinary) (geom True nodes work depth raw)
  forM_ [W.VNode 85 [],W.VNode 85 [W.VInt 9,W.VInt 0,W.VText "Int"],W.VNode 85 [W.VText "x",W.VText "x",W.VText "Int"]] $ \bad -> do
    fixture <- right (W.planGraph W.defaultLimits [pattern (hole:bad:drop 2 cells) [W.VNode 89 [W.VInt 11,W.VInt 0,W.VInt 8]] 12])
    unless (rejected (Structure.storedTermFor True fixture (head (W.graphRoots fixture)))) (fail "malformed ground atom")
  let f = T.XName 0 "fλ"; variable = T.XTyVar 42
      scheme = T.XForall variable T.XBot (T.XArrow (T.XVar variable) (T.XVar variable))
      xs = [-9..23]
      source = T.XLet result (tree [T.XApp (unary f ty) (T.XIntTerm n) | n <- xs]) (T.XConstructor "()" [])
      parameters = Separate.pack [Separate.pack ["0","fλ",Pretty.prettyType (Separate.normalType scheme)]]
      exported = Separate.pack [Separate.pack ["export😀","Int"]]
  verified <- right (Open.check env [(f,scheme)] source)
  check "checked ground fingerprint" (H.unpack (Separate.fingerprint (Separate.pack [Separate.pack [],parameters,Pretty.termAt 0 source,exported]))) (H.unpack (Open.fingerprint verified))
  persisted <- right (W.planGraph W.defaultLimits [Open.encodeRaw (W.VNode 1 []) "raw" "unit" verified])
  W.GNode 425 [_,record] <- right (W.lookupGraphNode persisted (head (W.graphRoots persisted)))
  W.GNode 441 [_,_,_,_,stored,_,_] <- right (W.lookupGraphNode persisted record)
  got <- right (Structure.storedTermFor True persisted stored)
  check "checked ground application roundtrip" (H.unpack (Pretty.prettyTerm source)) (H.unpack (Pretty.prettyTerm got))
  let unused = T.XName (-74) "unused"; local = T.XName 65 "input"
      linked serial imports fragment = let (end, bindings, term) = Open.linkBody serial imports fragment
        in (end, [(H.unpack (Pretty.name n), H.unpack (Pretty.prettyType t)) | (n,t) <- bindings],
            H.unpack (Pretty.prettyTerm term))
  forM_ [9,10] $ \version -> do
    let qualified = version == 10
        shown i = if even i then f else T.XName 0 "same identity, another hint"
        leaf i n = let ref = shown i
                       value = add (T.XVarTerm local) (T.XIntTerm n)
                   in if qualified then T.XApp (unary ref ty) value else add (T.XVarTerm ref) value
        values = take 33 (iterate (+1) (maxBound-5))
        rhs = T.XAbs local ty (tree (zipWith leaf [0 :: Int ..] values))
        body = T.XLet result rhs (T.XConstructor "()" [])
    logical <- right (Open.check env [(f,if qualified then scheme else ty),(unused,ty)] body)
    package <- Open.makePackage "link-test" "owner" [("group",logical)] >>= right
    let bytes = Open.packageBytes package
        contracts = M.fromList H.v_compareString
          [(hint,Separate.normalType t) | (T.XName _ hint,t) <- Open.parameters logical ++ Open.bindings logical]
    _ <- W.decodeGraph W.defaultLimits version bytes >>= right
    restored <- Open.readPackage bytes (Open.packageHash package) "link-test" "owner" contracts M.empty >>= right
    forM_ [package,restored] $ \actual -> do
      [("group",fragment)] <- pure (Open.packageFragments actual)
      forM_ [0,401,maxBound-8] $ \serial ->
        forM_ [M.empty,M.singleton f (T.XName 200 "imported")] $ \imports ->
          check "linked application rows retain identity allocation, hints and signed literals"
            (linked serial imports logical) (linked serial imports fragment)
  graph <- right (W.planGraph W.defaultLimits [good,good])
  unless (rejected (Structure.admitPatterns graph 45)) (fail "expanded work for repeated application roots")
  _ <- right (Structure.admitPatterns graph 46)
  pure ()

lexicalProofChecks = do
  let declarations = [T.DataDecl "Dict" [] [T.ConstructorDecl "DictValue" []]]
      T.Right datatypes = Data.validateDeclarations declarations
      generator term _ = case C.runGeneration (C.SharedEnvironments T.emptyScopeOwnerTable)
        (C.build datatypes M.empty T.Nothing M.empty term) (C.Generation Graph.emptyGraph [] []) of
          T.Left why -> T.Left why
          T.Right (tree,C.Generation graph equalities steps) ->
            T.Right (T.Constraints graph tree (reverse equalities) (reverse steps))
      compile term = case CompilerCore.finishCompilationWith (generator term) (T.SProgram declarations (T.SIntLit 0),M.empty) of
        T.Left err -> Left (H.unpack (CompilerCore.prettyError err))
        T.Right result -> Right (H.unpack (Pretty.prettyTerm (CompilerCore.compiledTerm result)))
      request = T.CWantedScope "Dict" (T.CandidateEnvironment (T.ModuleScope (V.fromInt 41)) [])
      legacy = T.CWantedRefs "Dict" [(T.GivenEvidence,T.LexicalRef "dictionary")]
      app x = T.CApp (T.CLam "dictionary" (T.CCase (T.CVar "dictionary") [(T.SConstructorPattern "DictValue" [],x)])) (T.CConstructor "DictValue")
      traditional = compile (app legacy)
      scoped = compile (app (T.CGivenScope ["dictionary"] request))
      reset = compile (app (T.CGivenScope ["dictionary"] (T.CGivenScope [] request)))
  case traditional of
    Left msg -> error msg
    Right _ -> check "lexical frame passes production solve, elaboration and independent checking" traditional scoped
  case reset of
    Left msg | "Resolution: no instance or given" `isInfixOf` msg -> pure ()
    other -> error ("scope reset unexpectedly produced " ++ show other)


classQuerySummaryChecks :: IO ()
classQuerySummaryChecks = do
  let ty n = T.XCon n []
      a = ty "A"
      b = ty "B"
      c = ty "C"
      d = ty "D"
      e = ty "E"
      z = ty "Z"
      v = T.XTyVar 17
      poly = T.XForall v T.XBot
      rule role i t = (role,T.XName i (H.literal ("dict" ++ show i)),t)
      inst = rule T.InstanceEvidence
      given = rule T.GivenEvidence
      sel i x y = rule T.SuperclassEvidence i (T.XArrow x y)
      edge = inst 1 (T.XArrow b a)
      decl n = T.DataDecl n [] [T.ConstructorDecl (Prim.concatString "Mk" n) []]
      right (T.Left err) = fail (H.unpack err)
      right (T.Right x) = pure x
      names = map H.unpack . S.toList
      view q = (names (Evidence.classQueryNames q), names (Evidence.classQueryGivenSources q), Evidence.classQueryWildcard q)
      exact label ns gs = check label (sort ns,sort gs,False) . view
      wide label = check label True . Evidence.classQueryWildcard
      query rows = Evidence.queryClassSummary (Evidence.buildClassReachIndex rows) []
      bytes term = W.encode W.defaultLimits 8 [Structure.toXTerm term] >>= right
      same label failure x y = case (x,y) of
        (T.Left l,T.Left r) -> check label (failure l) (failure r)
        (T.Right l,T.Right r) -> do
          p <- bytes l
          q <- bytes r
          Prim.byteArrayEqual p q >>= check label True
        _ -> fail (label ++ " changed resolution outcome")
      reason (Evidence.NoEntailment x) = (False,H.unpack x)
      reason (Evidence.InvalidEvidence x) = (True,H.unpack x)
  ds <- right (Data.validateDeclarations (map decl ["A","B","C","D","E","Z","EmptyCls"]))
  let indexed = Evidence.indexedResolverWithClassSummary ds M.empty
      agree globals locals goal = do
        let rows = locals ++ globals
            (s,qs) = Evidence.scopedResolverWithClassSummary ds globals M.empty locals goal
            (i,qi) = indexed rows goal
            (r,qr) = Evidence.resolveDictionaryDetailedWithClassSummary ds M.empty rows goal
            (t,qt) = Evidence.resolveDictionaryWithClassSummary ds M.empty rows goal
        same "scoped" reason (Evidence.scopedResolver ds globals M.empty locals goal) s
        same "indexed" reason (Evidence.indexedResolver ds M.empty rows goal) i
        same "detailed" reason (Evidence.resolveDictionaryDetailed ds M.empty rows goal) r
        same "plain" H.unpack (Evidence.resolveDictionary ds M.empty rows goal) t
        forM_ [qs,qr,qt] $ \q -> check "same dependencies" (view qi) (view q)
  exact "before adding a premise" ["A"] [] (query [inst 0 a,inst 3 z] a)
  exact "directed premise, unrelated bucket omitted" ["A","B"] [] (query [edge,inst 3 z] a)
  exact "premises are not reversible" ["B"] [] (query [edge] b)
  exact "cyclic premises terminate" ["A","B"] [] (query [edge,inst 2 (T.XArrow a b)] a)
  let applied n = T.XCon n [T.XVar v]
      scheme = poly (T.XArrow (applied "B") (applied "A"))
  exact "outer scheme binders leave a concrete class head" ["A","B"] [] (query [inst 8 scheme] a)
  let root = given 4 d
      dc = sel 5 d c
      ce = sel 6 c e
      project = [dc,ce]
  exact "pin selector source before first edge" ["A","D"] ["D"] (query [root] a)
  exact "pin intermediate and leaf selectors" ["A","D","C","E"] ["D","C","E"]
    (query (root : sel 7 e d : project) a)
  exact "an instance premise is not a given" ["A","B","D"] ["D"]
    (query [root,edge,sel 1 b c,inst 2 (T.XArrow z d)] a)
  exact "canonical owner" ["Mod1.C"] [] (query [inst 1 (T.XArrow z (ty "Mod2.C"))] (ty "Mod1.C"))
  let empty = ty "EmptyCls"
  forM_ [0,1,2] $ \count -> do
    let rows = [inst i empty | i <- [1..count]]
        (result,q) = indexed rows empty
    exact "empty, populated or overlapping bucket" ["EmptyCls"] [] q
    case (count,result) of
      (0,T.Left (Evidence.NoEntailment msg)) -> check "empty miss" True ("no instance" `isInfixOf` H.unpack msg)
      (1,T.Right _) -> pure ()
      (2,T.Left (Evidence.NoEntailment msg)) -> check "overlap" True ("overlapping" `isInfixOf` H.unpack msg)
      _ -> fail "wrong empty bucket transition"
    agree rows [] empty
  let opaque = [T.XVar v,T.XApply (T.XVar v) b,poly a,ty "$MLF.Quantified",ty ""]
  forM_ opaque $ \x -> do
    wide "opaque target" (query [] x)
    wide "opaque given" (query [given 1 x] a)
    wide "opaque premise" (query [edge,inst 3 (T.XArrow x b)] a)
    exact "unreachable opaque premise" ["Z"] [] (query [inst 3 (T.XArrow x b)] z)
    wide "opaque selector" (query [root,sel 1 x c] a)
    wide "opaque selector result" (query [root,sel 1 d x] a)
  forM_ [T.XVar v,T.XApply (T.XVar v) a,T.XArrow b (poly a)] $ \x ->
    wide "unindexable head" (query [inst 2 x] z)
  wide "malformed selector" (query [root,rule T.SuperclassEvidence 1 c] a)
  wide "unusable selector without current projection" (query [sel 1 a (poly c)] z)
  let scoped = Evidence.scopedResolverWithClassSummary ds [dc,inst 2 b] M.empty
  exact "extend module index with all local roles" ["A","B","C","D","E"] ["C","D","E"]
    (snd (scoped [edge,root,ce] a))
  exact "local overlay does not leak" ["A"] [] (snd (scoped [] a))
  wide "opaque local override" (snd (scoped [given 3 (T.XVar v)] a))
  let globals = Evidence.buildClassReachIndex [root,ce]
  exact "query local instance" ["A","B"] []
    (Evidence.queryClassSummary (Evidence.buildClassReachIndex []) [edge] a)
  exact "query local selector joins module chain" ["A","D","C","E"] ["D","C","E"]
    (Evidence.queryClassSummary globals [dc] a)
  exact "query all local roles" ["A","B","D","C","E"] ["D","C","E"]
    (Evidence.queryClassNameSummary (Evidence.buildClassReachIndex [ce]) [root,dc,edge] "A")
  exact "query overlays remain isolated" ["A","D"] ["D"] (Evidence.queryClassSummary globals [] a)
  forM_ [([], [inst 2 b,edge], a), (project,[root],e), ([edge], [given 0 b],a),
         ([inst 1 (poly (T.XVar v))],[],a), ([],[],poly a)] $ \(gs,ls,goal) -> agree gs ls goal
  let level i = ty (H.literal ("L" ++ show i))
      chain = [inst i (T.XArrow (level (i+1)) (level i)) | i <- [0..70::Prim.Int]]
      fan = [inst 1 (foldr T.XArrow a (replicate 100 b)),inst 2 (T.XArrow c (T.XArrow c b)),inst 3 c]
      limited label invalid rows goal = do
        let (result,q) = indexed rows goal
        wide label q
        case result of
          T.Left failure -> do
            check label True (Evidence.isLimitFailure failure)
            check label invalid (fst (reason failure))
            check label True (isInfixOf label (snd (reason failure)))
          _ -> fail ("expected limit: " ++ label)
        agree rows [] goal
  let long = [inst i (T.XArrow (level (i+1)) (level i)) | i <- [0..9999::Prim.Int]]
  check "long reachability worklist" 10001 (length (names (Evidence.classQueryNames (query long (level 0)))))
  exact "non-limit miss still sees the failed premise" ["A","B"] [] (snd (indexed [edge] a))
  limited "non-decreasing depth limit" True chain (level 0)
  limited "resolution depth limit" False chain (poly (level 0))
  limited "search budget" False fan (poly a)
  limited "closure limit" False [given i (level i) | i <- [1..257::Prim.Int]] (poly a)
  limited "evidence work limit" True [] (T.XCon "A" (replicate 8192 a))
  limited "type-size limit" True [] (poly (T.XCon "A" (replicate 512 a)))
  check "a goal label cannot forge a limit" False
    (Evidence.isLimitFailure (Evidence.NoEntailment "no instance for dictionary closure limit exceeded"))
  let slot = V.fromInt
      ps = [(slot 1,"first",T.XArrow b a),(slot 2,"second",T.XArrow z a),
            (slot 3,"dc",T.XArrow d c),(slot 4,"ce",T.XArrow c e)]
      ref role i = (role,T.DeclRef (slot i) "hint")
      scope n refs = T.SWantedScope n (T.CandidateEnvironment T.GlobalScope refs)
      supersFree = scope "A" []
      hole = scope "A" [ref T.InstanceEvidence 1]
      signed ann x = [(slot 5,("f",ann,x))]
      group deps = Inference.summarizeGroupClassQueries deps ps
      scan = group T.NoFunDeps . signed T.Nothing
      plain = T.SApplyDictionaries (T.LexicalRef "f") ["d"]
      deps = T.FunDepEnv ds (M.singleton "A" [([0],[1])]) []
      wrap n x = T.SGivenScope [n] x
      named = T.SWanted "A" [(T.GivenEvidence,"d")]
      local = fixtureBinder 1 "d"
      indexedLocal = T.SWantedRefs "A" [(T.GivenEvidence,T.LocalRef local)]
      supers = scope "A" [ref T.SuperclassEvidence 3,ref T.SuperclassEvidence 4]
      con n = T.SCon n []
      sig t = T.SAnnotation [] t
      bind = T.SBindDictionaries ["d"] (wrap "d" supers)
      arrow = T.SArrow (con "D") (con "A")
      lam n t = T.SLam n (T.Just (sig t))
      lit = T.SIntLit 0
  exact "no implicit evidence query" [] [] (scan plain)
  exact "empty FD table" [] [] (group (T.FunDepEnv ds M.empty []) (signed T.Nothing lit))
  wide "FD before any wanted" (group deps (signed T.Nothing lit))
  wide "FD rows without table or wanted"
    (group (T.FunDepEnv ds M.empty [(T.InstanceEvidence,"i",a)]) (signed T.Nothing lit))
  exact "typed dictionary member" ["A","C","D","E"] ["C","D","E"]
    (group T.NoFunDeps (signed (T.Just (sig arrow)) bind))
  forM_ [T.SChecked arrow bind, T.SAnn bind (sig arrow), T.SSignature bind (sig arrow),
         lam "d" (con "D") (wrap "d" supers)] $ \x ->
    exact "concrete local and transitive selectors" ["A","C","D","E"] ["C","D","E"] (scan x)
  exact "lexical reference" ["A","D"] ["D"] (scan (lam "d" (con "D") named))
  exact "local slot separate from declaration" ["A","D"] ["D"]
    (scan (T.SLocalLambda local (T.Just (sig (con "D"))) indexedLocal))
  exact "signed let and local instance" ["A"] []
    (scan (T.SLet "i" (T.SSignature lit (sig (con "A"))) (T.SWanted "A" [(T.InstanceEvidence,"i")])))
  exact "closed annotation arguments" ["A","D"] ["D"]
    (scan (lam "d" (T.SCon "D" [con "Int"]) named))
  wide "open annotation arguments" (scan (lam "d" (T.SCon "D" [T.STVar "x"]) named))
  wide "annotation binders" (scan (T.SLam "d" (T.Just (T.SAnnotation ["x"] (con "D"))) named))
  exact "replacement of given frame" ["A","C"] ["C"]
    (scan (lam "d" (con "D") (lam "c" (con "C") (wrap "d" (wrap "c" supersFree)))))
  exact "ordered binders and outer restoration" ["A","C","D"] ["C","D"]
    (scan (T.SChecked (T.SArrow (con "D") (T.SArrow (con "C") (con "A")))
      (T.SBindDictionaries ["d","c"] (wrap "d" (T.SApp (wrap "c" supersFree) supersFree)))))
  forM_ [T.SWanted "$MLF.Quantified" [],T.SWantedRefs "" [],scope "A" [ref T.InstanceEvidence 999],
         named,indexedLocal,bind,wrap "missing" hole,T.SLam "d" T.Nothing named,
         T.SLocalLambda local T.Nothing indexedLocal,
         lam "d" (T.SForall T.Flexible "x" T.SBottom (con "D")) named,
         lam "d" (T.SQualified [] (con "D")) named,lam "d" (T.STVar "x") named,
         lam "d" (T.STypeApp (con "D") (con "C")) named,
         lam "d" (con "D") (lam "d" (con "C") named),
         lam "d" (con "D") (T.SLet "d" lit named),
         lam "d" (con "D") (T.SCase lit [T.SAlternative (T.SDefaultPattern (T.Just "d")) named]),
         T.SApp hole (T.SDeclScope [slot 1] hole)] $ \x -> wide "opaque or shadowed" (scan x)
  let moduleHole i j = T.SWantedScope "A" (T.CandidateEnvironment (T.ModuleScope (slot i)) [ref T.InstanceEvidence j])
      other = moduleHole 11 2
      branch = T.SGuard (T.SBoolLit True) (moduleHole 10 1) (T.SWantedRefs "C" [])
      both = T.SCase branch [T.SAlternative (T.SDefaultPattern T.Nothing) other]
  exact "different owners, all branches" ["A","B","C","Z"] [] (scan both)
  wide "same owner, conflicting refs" (scan (T.SApp hole (scope "A" [ref T.InstanceEvidence 2])))
  exact "multiple members and merged trial paths" ["A","B","C","Z"] []
    (group T.NoFunDeps (signed T.Nothing branch ++ [(slot 6,("g",T.Nothing,other))]))
  exact "same owner does not cache lexical givens" ["A","C","D"] ["C","D"]
    (scan (T.SApp (lam "d" (con "D") (wrap "d" supersFree)) (lam "d" (con "C") (wrap "d" supersFree))))
  let deep wrap seed =
        let go 0 x = x
            go n x = let next = wrap x in next `seq` go (n-1) next
        in go (10000 :: Int) seed
      nestedList = deep (\x -> T.SCon "List" [x]) (con "Int")
      leftArrow = deep (\x -> T.SArrow x (con "Int")) (con "Int")
      nestedPattern = deep (\p -> T.SNestedPattern "Just" [p])
      match p rhs = T.SCase lit [T.SAlternative (nestedPattern p) rhs]
      namedPattern = T.SDefaultPattern (T.Just "d")
      slotPattern = T.SLocalVariablePattern local
  exact "10000 nested lists" ["A","List"] ["List"] (scan (lam "d" nestedList named))
  exact "10000 left arrows" ["A","D"] ["D"] (scan (lam "d" (T.SCon "D" [leftArrow]) named))
  exact "10000 nested patterns without wanted" [] [] (scan (match namedPattern lit))
  wide "deep lexical pattern shadows given" (scan (lam "d" (con "D") (match namedPattern named)))
  wide "deep slot pattern shadows binder"
    (scan (T.SLocalLambda local (T.Just (sig (con "D"))) (match slotPattern indexedLocal)))
  exact "deep slot leaves lexical name in scope" ["A","D"] ["D"]
    (scan (lam "d" (con "D") (match slotPattern named)))
  let stmt = T.SDo [T.SDoThen hole,T.SDoBind (T.SDefaultPattern T.Nothing) hole,
                    T.SDoLet "y" T.Nothing hole,T.SDoLetRec [("x",T.InferRecursive,hole)]] hole
      op = T.SInfixItem "+" False T.Nothing
      span0 = T.SourceSpan "" "" "" 1 1 1 2
  forM_ [stmt,T.SEquations [([],hole)],T.SSharedBind (T.SDefaultPattern T.Nothing) lit lit lit hole,
         T.SLocalRec [(local,T.InferRecursive,hole)] lit,T.SInfixChain lit [(op,hole)],
         T.SLeftSection hole op,T.SRightSection op hole,T.SRecordConstruct "R" [("x",hole)],
         T.SRecordUpdate lit [("x",hole)],T.SUnaryNeg hole,T.SFixityScope [] hole,
         T.SSourceDefinition (T.SCallSite "f" span0 hole),
         foldr (\_ x -> T.SApp lit x) hole [1..10000::Int]] $ \x ->
    exact "nested wanted survives traversal" ["A","B"] [] (scan x)

evidenceScopeChecks = do
  lexicalProofChecks
  let T.Right ds = Data.validateDeclarations
        [T.DataDecl "Score" ["a"] [T.ConstructorDecl "MkScore" []],
         T.DataDecl "Base" ["a"] [T.ConstructorDecl "MkBase" []]]
      variable = T.XTyVar 733
      a = T.XVar variable
      int = T.XCon "Int" []
      bool = T.XCon "Bool" []
      score ty = T.XCon "Score" [ty]
      base ty = T.XCon "Base" [ty]
      visible i = T.XName i (H.literal ("dictionary" ++ show i))
      instanceOf i ty = (T.InstanceEvidence, visible i, ty)
      given i ty = (T.GivenEvidence, visible i, ty)
      selector i ty = (T.SuperclassEvidence, visible i, ty)
      polymorphic = T.XForall variable T.XBot
      exact = instanceOf 0 (score int)
      rules = [exact, instanceOf 1 (score bool),
               instanceOf 2 (polymorphic (score a)),
               instanceOf 3 (T.XArrow (base int) (score int)),
               instanceOf 4 (T.XApply (T.XCon "Score" []) int),
               instanceOf 5 (base int), given 6 (score int), given 7 (base int),
               selector 8 (polymorphic (T.XArrow (base a) (score a))),
               instanceOf 0 (score bool), instanceOf 9 a]
      observe outcome = case outcome of
        T.Left (Evidence.NoEntailment why) -> Left ("entailment " ++ H.unpack why)
        T.Left (Evidence.InvalidEvidence why) -> Left ("validation " ++ H.unpack why)
        T.Right proof -> Right (H.unpack (Pretty.prettyTerm proof))
      compareScope rows goal = check "indexed evidence agrees on exact term or first diagnostic"
        (observe (Evidence.resolveDictionaryDetailed ds M.empty rows goal))
        (observe (Evidence.indexedResolver ds M.empty rows goal))
  forM_ ([[]] ++ [[x] | x <- rules] ++ [[x,y] | x <- rules, y <- rules] ++
         [[x,y,z] | x <- rules, y <- rules, z <- rules]) $ \rows ->
    forM_ [score int, score bool, base int, T.XApply (T.XCon "Score" []) int] (compareScope rows)
  -- Splitting the canonical list at any boundary must keep the entire
  -- dictionary proof and the category and order of competing diagnostics.
  forM_ [M.empty, M.singleton variable T.XBot, M.singleton variable a] $ \gamma ->
    forM_ ([[]] ++ [[x] | x <- rules] ++ [[x,y] | x <- rules, y <- rules]) $ \globals -> do
      let resolve = Evidence.scopedResolver ds globals gamma
      forM_ ([] : [[x] | x <- rules]) $ \locals ->
        forM_ [score int, score bool, base int] $ \goal ->
          check "lexical overlay agrees with complete ordered proof environment"
            (observe (Evidence.resolveDictionaryDetailed ds gamma (locals ++ globals) goal))
            (observe (resolve locals goal))
  let decl i = T.DeclRef (V.fromInt i) "printed hint"
      row r i = (r, decl i)
      declared = [row T.InstanceEvidence 11, row T.InstanceEvidence 12]
      root = M.fromList Std.compareInt
        [(11, Inference.GroundImport (visible 1) (score int)),
         (12, Inference.GroundImport (visible 2) (score bool)),
         (13, Inference.GroundLocal (visible 3) (Inference.GroundVar 0))]
      prepared rows =
        case Inference.groundModuleContext ds root (T.SWantedScope "Score" (T.CandidateEnvironment (T.ModuleScope (V.fromInt 7)) rows)) of
          Inference.GroundModuleContext _ _ _ select -> select
          _ -> error "expected a prepared ground context"
      local = [(T.GivenEvidence, visible 10, score int)]
      bindings = [instanceOf 1 (score int), instanceOf 2 (score bool)]
  let binding i = Inference.GroundLocal (visible i) (Inference.GroundVar i)
      newGivens = M.fromList H.v_compareString [("first",binding 1),("second",binding 2)]
      baseContext = Inference.GroundModuleContext Inference.GroundSingleUseLets ds [] (prepared declared)
      withSlots = Inference.GroundLocals (IntMap.singleton 7 (binding 7)) baseContext
  case Inference.groundGivenContext withSlots M.empty newGivens ["second","first"] of
    T.Right (Inference.GroundLocals slots (Inference.GroundModuleContext _ _ givens select)) -> do
      check "given replacement preserves the lexical slot" [7]
        [v | T.Just (Inference.GroundLocal _ (Inference.GroundVar v)) <- [IntMap.lookup 7 slots]]
      check "given replacement follows request order" [2,1]
        [v | (T.GivenEvidence,Inference.GroundLocal _ (Inference.GroundVar v)) <- givens]
      case (select declared, select (reverse declared)) of
        (T.Just _,T.Nothing) -> pure ()
        _ -> fail "given replacement changed the module evidence selection"
    _ -> fail "given replacement discarded the local or module scope"
  case Inference.groundGivenContext withSlots M.empty newGivens ["absent","first"] of
    T.Left err -> check "given replacement preserves the missing-candidate error"
      "ground evidence candidate is out of scope" (H.unpack err)
    _ -> fail "a missing given was accepted"
  case prepared declared [(r,T.DeclRef i "different spelling") | (r,T.DeclRef i _) <- declared] of
    T.Just resolve ->
      forM_ [[],local] $ \givens -> forM_ [M.empty,M.singleton variable a] $ \gamma ->
        forM_ [score int,score bool,base bool] $ \goal ->
          check "ground imports preserve checked proofs and diagnostics"
            (observe (Evidence.scopedResolver ds bindings gamma givens goal))
            (observe (resolve gamma givens goal))
    T.Nothing -> fail "the ordered declaration identities were not recognized"
  forM_ [(declared,reverse declared),(declared,take 1 declared),(declared,declared++take 1 declared),
         (declared,row T.GivenEvidence 11:tail declared)] $ \(original,other) ->
    case prepared original other of
      T.Nothing -> pure ()
      _ -> fail "the resolver accepted a different candidate sequence"
  forM_ [[row T.InstanceEvidence 13],[row T.InstanceEvidence 99],[(T.InstanceEvidence,T.LexicalRef "local")]] $ \rows ->
    case prepared rows rows of
      T.Nothing -> pure ()
      _ -> fail "a local or absent declaration acquired a static ground resolver"
  let param i = T.EvidenceBinding T.GivenEvidence (visible i) i False
      moduleEnv = T.ResolvedCandidateEnvironment 47 []
      request g = T.Typed g (T.FScopedEvidence moduleEnv)
      frame bindings (T.Typed g body) = T.Typed g (T.FWithGivens bindings body)
      pair g left right = T.Typed g (T.FApply left right (error "unused edge") (error "unused edge"))
      tree = frame [param 1] $ pair 0
        (frame [param 2,param 3] $ pair 4 (request 5) (frame [] $ request 6))
        (pair 7 (request 8) (frame [param 9] $ frame [param 10] $ request 11))
      inspect (g,Elaborate.EvidenceContext _ locals,Elaborate.ScopedEvidence (T.ResolvedCandidateEnvironment token _)) =
        (g,token,[n | (_,T.XName n _,_) <- locals])
      inspect _ = error "unexpected explicit evidence node"
  check "nested, reset and sibling givens resolve under their own frame"
    [(5,47,[2,3]),(6,47,[]),(8,47,[1]),(11,47,[10])]
    (map inspect (Elaborate.evidenceRequests (error "unused graph") M.empty [] tree []))
  let node tag = T.Node tag T.Nothing T.Rigid
      graph = T.Graph (IntMap.fromList ((0,node (T.GCon "Score" [])) :
                [(g,node (T.GGen 0)) | g <- [1..5]])) IntMap.empty 6
      types = Elaborate.TypeContext graph (IntMap.singleton 0 (score int))
                (IntMap.fromList [(g,[]) | g <- [1..5]]) I.empty
      binding role i = T.DeclaredEvidenceBinding role (visible i) (score int)
      site g token i = T.Typed g (T.FScopedEvidence
        (T.ResolvedCandidateEnvironment token [binding T.InstanceEvidence i]))
      solved expression = case Elaborate.resolveWithinIn types ds M.empty expression of
        T.Left why -> error (H.unpack why)
        T.Right terms -> [(g,i) | (g,T.XVarTerm (T.XName i _)) <- IntMap.toList terms]
      scopedTree = frame [binding T.GivenEvidence 80] $ pair 1 (site 2 100 60)
        (pair 3 (frame [] $ site 4 101 70) (site 5 100 60))
  check "each solved wanted selects from its lexical terms and its own module"
    [(2,80),(4,70),(5,80)] (solved scopedTree)
  -- A speculative decline has its own constructor. Ordinary proof errors
  -- remain ordinary even when rendered with exactly the decline's message.
  let asTerms terms = [(g,H.unpack (Pretty.prettyTerm term)) | (g,term) <- IntMap.toList terms]
      observed result = case result of
        T.Left why -> Left (Just (H.unpack why))
        T.Right terms -> Right (asTerms terms)
      withGoal goal = Elaborate.TypeContext graph (IntMap.singleton 0 goal)
        (IntMap.fromList [(g,[]) | g <- [1..5]]) I.empty
      attempt render goal expression ground =
        case Elaborate.resolveWithinHandling render ImportedRoot.NonGroundLocalEvidence
          ground (withGoal goal) ds M.empty expression of
          T.Left ImportedRoot.NonGroundLocalEvidence -> Left Nothing
          T.Left (ImportedRoot.FileImportFailure why) -> Left (Just (H.unpack why))
          T.Right terms -> Right (asTerms terms)
      v n = T.XVar (T.XTyVar n)
      goals = [(score int,True),(score bool,True),(T.XArrow int bool,True),
               (T.XApply (T.XCon "Score" []) int,True),(score T.XBot,False)] ++
        [(g,False) | n <- [4,13,47],
         g <- [score (v n),T.XArrow int (v n),T.XApply (T.XCon "Score" []) (v n),
               T.XForall (T.XTyVar n) T.XBot (v n)]]
      noCandidates = T.Typed 1 (T.FScopedEvidence (T.ResolvedCandidateEnvironment 100 []))
      wantedSites = [site 2 100 60,noCandidates,scopedTree]
  forM_ goals $ \(goal,isGround) -> forM_ wantedSites $ \expression ->
    forM_ [False,True] $ \ground -> do
      let ordinary = observed (Elaborate.resolveWithinIn (withGoal goal) ds M.empty expression)
          expected = if ground && not isGround then Left Nothing else ordinary
          legacy = if ground && not isGround then Left (Just (H.unpack Elaborate.nonGroundEvidenceMessage)) else ordinary
      check "a proved non-ground wanted declines only in a ground-only trial" expected
        (attempt ImportedRoot.FileImportFailure goal expression ground)
      check "the public resolver keeps its original proof or exact diagnostic" legacy
        (observed (Elaborate.resolveWithinUsing ground (withGoal goal) ds M.empty expression))
  check "ordinary failures cannot be confused with a local trial decline"
    (Left (Just (H.unpack Elaborate.nonGroundEvidenceMessage)))
    (attempt (\_ -> ImportedRoot.FileImportFailure Elaborate.nonGroundEvidenceMessage) (score int) noCandidates True)
  check "a token from another resolution cannot reuse an earlier authority"
    [(2,90)] (solved (site 2 100 90))
  check "unselected ill-scoped candidate still fails independent proof verification" True
    (case Evidence.indexedResolver ds M.empty [exact, instanceOf 9 a] (score int) of
       T.Left (Evidence.InvalidEvidence _) -> True
       _ -> False)
  let source = T.EvidenceBinding T.InstanceEvidence (T.XName 4 "first") 1 True
  check "identical graph authority" True (Elaborate.sameGraphCandidate source source)
  forM_ [T.EvidenceBinding T.GivenEvidence (T.XName 4 "first") 1 True,
         T.EvidenceBinding T.InstanceEvidence (T.XName 5 "first") 1 True,
         T.EvidenceBinding T.InstanceEvidence (T.XName 4 "second") 1 True,
         T.EvidenceBinding T.InstanceEvidence (T.XName 4 "first") 2 True,
         T.EvidenceBinding T.InstanceEvidence (T.XName 4 "first") 1 False,
         T.DeclaredEvidenceBinding T.InstanceEvidence (T.XName 4 "first") (score int)] $ \other ->
    check "different graph authorities keep separate resolvers" False (Elaborate.sameGraphCandidate source other)

namedScriptImportChecks = do
  let a = T.XTyVar 83
      identity = T.XForall a T.XBot (T.XArrow (T.XVar a) (T.XVar a))
      int = T.XCon "Int" []
      boolean = T.XCon "Bool" []
      imports = [("ident",identity), ("unused",boolean)]
      dependencies = [CQ.dependencyInterface imports]
      member term = [("answer",T.Nothing,term)]
      apply n = T.SApp (T.SVar "ident") (T.SIntLit n)
      members = member (apply 37)
      checked (T.Left reason) = fail (H.unpack reason)
      checked (T.Right value) = pure value
      rejected (T.Left _) = True
      rejected _ = False
      ordinary = Inference.compileOpenGroupWithNewtypes S.empty "group" dependencies []
      script = Inference.compileNamedOpenGroup (T.Just "script") "group" dependencies []
  (schemes,lowered) <- checked (Inference.prepareNamedGroup dependencies [] members)
  (ds,definitions,body,names) <- case lowered of
    (T.SProgram declarations (T.SLetRec defs inner),registry) ->
      pure (declarations,defs,inner,registry)
    _ -> fail "expected the named import prefix"
  triple@(_,parameters,_) <- checked (ImportedRoot.finishNamedImports schemes lowered)
  direct <- checked (Inference.checkGroupBody members triple)
  original <- checked (ordinary members)
  routed <- checked (script members)
  check "named import retains the unused declared type" [("ident",True),("unused",True)]
    [(H.unpack (X.nameHint n),XT.alphaEq ty expected) |
      ((n,ty),(_,expected)) <- zip parameters imports]
  check "named script keeps fixed parameter count" 2 (length parameters)
  forM_ [direct,original,routed] $ \fragment -> do
    check "named identity returns an Int" [("answer",True)]
      [(H.unpack (X.nameHint n),XT.alphaEq ty int) | (n,ty) <- Open.bindings fragment]
    _ <- checked (Independent.checkClosed (Open.closedTerm fragment))
    pure ()
  let choice = member (foldl T.SApp (T.SPrimitive T.PIfThenElse)
                [T.SVar "unused",apply 37,apply 41])
      ordinaryApplication fragment = case Open.body fragment of
        T.XLet _ (T.XApp (T.XApp (T.XTypeApp (T.XTypeAbs _ _ _) _) _) _) _ -> True
        _ -> False
  forM_ [ordinary,script] $ \compile -> do
    result <- checked (compile choice)
    check "named script keeps ordinary type applications" True (ordinaryApplication result)
  check "script compiler selects the checked direct fragment"
    (H.unpack (Open.fingerprint direct)) (H.unpack (Open.fingerprint routed))
  let rebuild x = (T.SProgram ds x,names)
      invalid = case definitions of
        (n,mode,_):rest -> (n,mode,T.SIntLit 42):rest
        [] -> error "missing named import"
      forged = M.fromList H.v_compareString [("ident",identity),("unused",int)]
  forM_ [("reordered",rebuild (T.SLetRec (reverse definitions) body)),
         ("missing",rebuild (T.SLetRec (drop 1 definitions) body)),
         ("indexed",rebuild (T.SDeclScope (map V.fromInt [9,3]) (T.SLetRec definitions body))),
         ("not a placeholder",rebuild (T.SLetRec invalid body))] $ \(label,source) ->
    check ("named import refuses " ++ label) True (rejected (ImportedRoot.finishNamedImports schemes source))
  check "named import verifies unused contracts" True
    (rejected (ImportedRoot.finishNamedImports forged lowered))
  let entry term = Inference.compileNamedOpenGroup (T.Just "answer") "group" dependencies [] (member term)
      lambda = T.SLam "x" T.Nothing (T.SVar "x")
  forM_ [T.SVar "ident",lambda] $ \rhs -> do
    result <- checked (entry rhs)
    check "the final expression stays polymorphic" [("answer",True)]
      [(H.unpack (X.nameHint n),XT.alphaEq ty identity) | (n,ty) <- Open.bindings result]
    check "a returned lambda is not an import" 2 (length (Open.parameters result))
    _ <- checked (Independent.checkClosed (Open.closedTerm result))
    pure ()
  let bad = T.SApp (T.SVar "unused") (T.SIntLit 2)
  (inputs,badProgram) <- checked (Inference.prepareNamedBody dependencies [] (member bad) bad)
  case (Inference.compileGroupBody inputs badProgram,entry bad) of
    (T.Left expected,T.Left actual) ->
      check "script expression keeps ordinary diagnostics" (H.unpack expected) (H.unpack actual)
    _ -> fail "a boolean is not callable at the script entry"
  let broken = member bad
  case (ordinary broken,script broken) of
    (T.Left expected,T.Left actual) ->
      check "named script preserves ordinary type diagnostics" (H.unpack expected) (H.unpack actual)
    _ -> fail "a boolean is not callable"

indexedBoundaryChecks = do
  let slot = V.fromInt
      int = T.XCon "Int" []
      open = T.XVar (T.XTyVar 0)
      row i n = (slot i,n,int)
      a = row 4 "aa"
      b = row 9 "bb"
      literal = T.SIntLit 42
      rejected label result = case result of
        T.Left _ -> pure ()
        T.Right _ -> fail label
      reason label expected result = case result of
        T.Left message -> check label expected (H.unpack message)
        T.Right _ -> fail label
      checked (T.Left message) = fail (H.unpack message)
      checked (T.Right value) = pure value
  env <- checked (Open.environment [])
  let direct ps = ImportedRoot.openIndexed T.NoFunDeps False env ps []
      duplicate = [a,row 4 "bb"]
  rejected "unused duplicate slot" (direct duplicate literal)
  rejected "read duplicate slot" (direct duplicate (T.SGlobal (slot 4) "aa"))
  rejected "duplicate import name" (direct [a,row 9 "aa"] literal)
  rejected "negative slot" (direct [row (-1) "aa"] literal)
  (_,ps,_) <- checked (direct [b,a] (T.SGlobal (slot 4) "aa"))
  check "unordered import names retain their order" ["bb","aa"] (map (H.unpack . X.nameHint . fst) ps)
  let width = 8192
      wide = [row i (Prim.textFromChars ("p" ++ show i)) | i <- [1..width]]
  (_,many,_) <- checked (direct wide (T.SGlobal (slot width) "last"))
  check "wide imported type environment" width (fromIntegral (length many))
  rejected "open type at the end of a wide environment" (direct (wide ++ [(slot 0,"tail",open)]) literal)
  let prepare xs = Inference.prepareIndexedGroupInWithNewtypes S.empty (T.Just env)
        Surface.bindIndexedMembers xs [] [(slot 30,("entry",T.Nothing,literal))]
  reason "open before tail" "inference dependency has an open type: a"
    (prepare ((slot 0,"a",open) : error "tail"))
  rejected "open before name" (prepare [a,(slot 1,error "name",open)])
  reason "earlier conflict" "conflicting inference dependency scheme: b"
    (prepare [row 0 "b",(slot 1,"b",T.XCon "Bool" []),(slot 2,"c",open)])
  reason "equal duplicate scheme" "duplicate inference parameter" (prepare [a,row 9 "aa"])
  forM_ [[a,b],[b,a]] $ \xs -> do
    (types,_) <- checked (prepare xs)
    check "both input orders retain distinct parameters" 2 (M.size types)

dependencyScopeChecks = do
  -- D a b | a -> b. Site 4 uses site 0's result as its determinant,
  -- so it can only improve after the next graph solve.
  let deps = T.FunDepEnv Data.emptyDataEnv (M.singleton "D" [([0],[1])]) []
      site n =
        [(n,T.Node (T.GGen (n+1)) (if n==0 then T.Nothing else T.Just 0) T.Flexible),
         (n+1,T.Node (T.GCon "D" [if n==4 then 3 else n+2,n+3]) (T.Just n) T.Rigid),
         (n+2,T.Node (T.GCon "Int" []) (T.Just n) T.Rigid),
         (n+3,T.Node T.GBot (T.Just n) T.Flexible)]
      graph = T.Graph (IntMap.fromList (concatMap site [0,4..28])) IntMap.empty 32
      solve body = C.solveFileConstraintsWithDeps deps False C.NoFlushCache (T.Constraints graph body [] [])
      pair x y = T.Typed 0 (T.FApply x y (error "edge") (error "edge"))
      scoped token rows = T.FScopedEvidence (T.ResolvedCandidateEnvironment token rows)
      at n token rows = T.Typed n (scoped token rows)
      unused = T.QuantifiedWanted 4 (scoped (error "unused token") [])
      exhausted x = limit (pair x (error "right"))
      limit x = case solve x of
        T.Left msg -> check "charge before scope inspection"
          "functional dependency improvement work limit exceeded" (H.unpack msg)
        T.Right _ -> fail "accepted excess dependency work"
      million = replicate 1000000 (error "unused candidate")
  case solve (pair (at 0 7 []) unused) of
    T.Left msg -> fail (H.unpack msg)
    T.Right _ -> pure ()
  exhausted (at 0 7 million)
  exhausted (at 0 (error "early token") million)
  exhausted (T.Typed 0 (T.FWithGivens [error "unused local"] (scoped 7 million)))
  let rule i from to = T.DeclaredEvidenceBinding T.InstanceEvidence (T.XName i "d")
        (T.XCon "D" [T.XCon from [],T.XCon to []])
      first = at 0 (error "unused first token")
      flipTypes = [rule 1 "Int" "Bool",rule 2 "Bool" "Int"]
      same = [rule 3 "Int" "Int"]
      -- Explicit rows use -1. Local instances must bypass token 9,
      -- without changing the previously observed empty module scope.
      goals = [at 0 7 flipTypes,at 4 7 flipTypes,at 8 8 same,
               T.Typed 12 (T.FEvidence flipTypes),T.Typed 16 (T.FEvidence same),
               at 20 9 [],T.Typed 24 (T.FWithGivens same (scoped 9 [])),at 28 9 []]
  forM_ [first [],pair (first []) unused] $ \body -> case solve body of
    T.Left msg -> fail (H.unpack msg)
    T.Right _ -> pure ()
  limit (pair (first []) (at 8 8 million))
  limit (pair (first [rule 1 "Bool" "Int"]) (at 8 8 million))
  case solve (foldr1 pair goals) of
    T.Left msg -> fail (H.unpack msg)
    T.Right solved -> do
      let result i = case Graph.tag (Graph.nodeAt (Solver.solverGraph solved) i) of
            T.GBot -> "_"
            T.GCon key [] -> H.unpack key
            T.GTyCon key _ -> H.unpack key
            _ -> error "unexpected determinant result"
      check "module, explicit and local rules improve only their own goals"
        ["Bool","Int","Int","Bool","Int","_","Int","_"] (map result [3,7..31])
  generatedDependencyChecks

-- Generate the holes, imports and owner tokens together. The type of
-- chain connects the first output to the next determinant, so that the
-- second instance can only fire after the first equation has been solved.
generatedDependencyChecks = do
  let checked (T.Left msg) = fail (H.unpack msg)
      checked (T.Right result) = pure result
      slot = V.fromInt
      decl = T.DataDecl "D" ["a","b"] [T.ConstructorDecl "MkD" []]
  ds <- checked (Data.validateDeclarations [decl])
  let deps = T.FunDepEnv ds (M.singleton "D" [([0],[1])]) []
      int = T.SCon "Int" []
      bool = T.SCon "Bool" []
      d x y = T.SCon "D" [x,y]
      a = T.STVar "a"
      b = T.STVar "b"
      quantify x = T.SForall T.Flexible x T.SBottom
      chain = quantify "a" (quantify "b" (T.SArrow (d int a) (T.SArrow (d a b) b)))
      pick = quantify "a" (T.SArrow (d int a) a)
      def name ty = (name,T.CheckRecursive (T.SAnnotation [] ty),T.CInt 0)
      defs = [def "chain" chain,def "pick" pick,def "ib" (d int bool),
              def "bi" (d bool int),def "ii" (d int int)]
      ref n = (T.InstanceEvidence,T.DeclRef (slot n) "rule")
      want owner rows = T.CWantedScope "D" (T.CandidateEnvironment (T.ModuleScope (slot owner)) (map ref rows))
      flipD = want 0 [2,3]
      same = want 1 [4]
      explicit = T.CWantedRefs "D" [(T.InstanceEvidence,T.LexicalRef "local")]
      given = T.CGivenScope ["local"] (want 2 [])
      apply = T.CApp (T.CGlobal (slot 1) "pick")
      chainD = T.CApp (T.CApp (T.CGlobal (slot 0) "chain") flipD) flipD
      body = T.CLet "local" (T.CGlobal (slot 4) "ii")
        (foldr (T.CLet "result") (apply flipD)
          [chainD,apply same,apply (T.CWantedRefs "D" [ref 2]),apply explicit,apply given])
      start = C.startAndSolveImportedGenerationWithCacheUsing True deps ds
        (T.Just (map slot [0..4])) (\_ _ -> T.Nothing) defs
      collect t = case C.form t of
        T.FRecursive [] inner _ -> collect inner
        T.FBinding _ x y _ -> collect x ++ collect y
        T.FApply f x _ _ -> collect f ++ collect x
        T.FApplySpine _ xs -> concatMap (collect . fst) xs
        T.FScopedEvidence (T.ResolvedCandidateEnvironment token _) -> [(token,C.generalization t)]
        T.FEvidence _ -> [(-1,C.generalization t)]
        _ -> []
  ((typed,_,_),_,solved) <- checked (start body)
  let sites = collect typed
      graph = Solver.solverGraph solved
      output gen = case Graph.tag (Graph.nodeAt graph (Graph.genRoot graph gen)) of
        T.GTyApp _ x -> case Graph.tag (Graph.nodeAt graph x) of
          T.GCon name [] -> H.unpack name
          T.GTyCon name _ -> H.unpack name
          _ -> error "undetermined dependency output"
        _ -> error "expected a generated dictionary"
  case map fst sites of
    [x,y,z,-1,-1,w,lastToken] -> do
      check "generated token reuse and restoration" [x,x] [y,lastToken]
      check "distinct module owners get distinct tokens" True
        (x >= 0 && z >= 0 && w >= 0 && x/=z && z/=w && x/=w)
    _ -> fail "unexpected generated dictionary scopes"
  check "generated module, explicit, local and given improvements"
    ["Bool","Int","Int","Bool","Int","Int","Bool"] (map (output . snd) sites)
  -- A public memo may already contain a partial environment. Lexical
  -- recursive groups inherit it, including at their intermediate flush.
  let bad = T.ResolvedCandidateEnvironment (error "unused inherited token") []
      memo = C.ImprovingEnvironments deps (T.ScopeOwnerTable IntMap.empty IntMap.empty (T.Just bad))
      local = T.CWantedScope "D" (T.CandidateEnvironment T.GlobalScope [])
      recursive = T.CRec [(T.LexicalRef "f",T.InferRecursive,local)] (T.CInt 0)
  _ <- checked (C.startImportedGenerationWithCacheUsing True memo ds T.Nothing (\_ _ -> T.Nothing) [] recursive)
  pure ()

-- The last class is beyond the first exhausted improvement step. With a
-- short prefix the last row instead determines the second argument of D.
dependencyTailChecks = do
  let decl = T.DataDecl "D" ["a","b"] [T.ConstructorDecl "MkD" []]
      wrap fields arg = T.DataDecl "Wrap" fields [T.ConstructorDecl "MkWrap"
        [T.Applied "D" [T.Applied "Int" [],arg]]]
      rule x y = T.XCon "D" [T.XCon x [],T.XCon y []]
      miss = rule "Bool" "Int"
      hit = rule "Int" "Bool"
      unused = T.XCon (error "unused class") []
      int = T.SCon "Int" []
      slot = V.fromInt
  ds <- case Data.validateDeclarations [decl] of
    T.Left msg -> fail (H.unpack msg)
    T.Right value -> pure value
  let deps rows = T.FunDepEnv ds (M.singleton "D" [([0],[1])]) rows
      rows n lastRow = replicate n miss ++ [lastRow]
      parameter n lastRow =
        let declaration = if n==500000 then wrap [] (T.Applied "Bool" []) else wrap ["a"] (T.Parameter "a")
            program = T.SProgram [decl,declaration]
              (T.SLam "x" T.Nothing (T.SApp (T.SConstructor "MkWrap") (T.SVar "x")))
            binding ty = (T.InstanceEvidence,"r",ty)
            env = deps (replicate n (binding miss) ++ [(T.InstanceEvidence,"z",lastRow)])
        in case C.generateAndSolveFileProgramWithDeps env True program of
          T.Left msg -> T.Left msg
          T.Right (T.Constraints _ typed _ _,solved) -> case C.form typed of
            T.FLambda _ domain _ _ -> T.Right (Solver.solverGraph solved,domain)
            _ -> error "expected a lambda"
      imported scoped n lastRow =
        let a = T.STVar "a"
            pick = T.SForall T.Flexible "a" T.SBottom (T.SArrow (T.SCon "D" [int,a]) a)
            def name ty = (name,T.CheckRecursive (T.SAnnotation [] ty),T.CInt 0)
            defs = [def "pick" pick,def "r" int,def "z" int]
            evidence _ (key,_,_) = case H.unpack key of
              "r" -> T.Just (miss,0,[])
              "z" -> T.Just (lastRow,0,[])
              _ -> T.Nothing
            ref i = (T.InstanceEvidence,T.DeclRef (slot i) "rule")
            refs = replicate n (ref 1) ++ [ref 2]
            hole = if scoped then T.CWantedScope "D" (T.CandidateEnvironment T.GlobalScope refs)
                   else T.CWantedRefs "D" refs
            body = T.CApp (T.CGlobal (slot 0) "pick") hole
            target t = case C.form t of
              T.FRecursive [] x _ -> target x
              T.FApply _ x _ _ -> C.generalization x
              T.FApplySpine _ [(x,_)] -> C.generalization x
              _ -> error "expected a dictionary application"
        in case C.startAndSolveImportedGenerationWithCacheUsing True (deps []) ds
              (T.Just (map slot [0..2])) evidence defs body of
          T.Left msg -> T.Left msg
          T.Right ((typed,_,_),_,solved) ->
            let g = Solver.solverGraph solved in T.Right (g,Graph.genRoot g (target typed))
      -- CGivenScope only creates GivenEvidence. Supply a local instance
      -- explicitly to the public solver, alongside a scoped environment.
      local n lastRow =
        let node tag mode = T.Node tag (T.Just 0) mode
            graph = T.Graph (IntMap.fromList [(0,T.Node (T.GGen 1) T.Nothing T.Flexible),
              (1,node (T.GCon "D" [2,3]) T.Rigid),(2,node (T.GCon "Int" []) T.Rigid),
              (3,node T.GBot T.Flexible)]) IntMap.empty 4
            binding = T.DeclaredEvidenceBinding T.InstanceEvidence (T.XName 1 "r")
            form = T.FScopedEvidence (T.ResolvedCandidateEnvironment 7 [])
            typed = T.Typed 0 (T.FWithGivens (map binding (rows n lastRow)) form)
        in case C.solveFileConstraintsWithDeps (deps []) True C.NoFlushCache (T.Constraints graph typed [] []) of
          T.Left msg -> T.Left msg
          T.Right solved -> T.Right (Solver.solverGraph solved,1)
      exercise (label,solve) = do
        case solve 500000 unused of
          T.Left msg -> check label "functional dependency improvement work limit exceeded" (H.unpack msg)
          T.Right _ -> fail (label ++ " ignored the budget")
        case solve 3 hit of
          T.Left msg -> fail (label ++ " " ++ H.unpack msg)
          T.Right (g,i) -> do
            let tag k = Graph.tag (Graph.nodeAt g k)
                result = case tag i of
                  T.GCon "D" [_,x] -> x
                  T.GTyApp _ x -> x
                  _ -> error "expected D"
            case tag result of
              T.GCon name [] -> check label "Bool" (H.unpack name)
              T.GTyCon name _ -> check label "Bool" (H.unpack name)
              _ -> fail (label ++ " missed the final instance")
  mapM_ exercise [("parameter",parameter),("explicit",imported False),
                  ("local",local),("module",imported True)]

flushCacheChecks = do
  let node = T.Node T.GBot T.Nothing T.Flexible
      graph = Graph.mkGraph (IntMap.fromList [(i,node) | i <- [0..4]]) IntMap.empty 5
      state = C.Generation graph [] []
      initial = C.FlushedSolver (error "unused solver") 4
      run cache action = C.runWithSolver True C.rawFileSolver C.SeparateEnvironments cache action state
      edits 0 = C.generatePure ()
      edits n = do
        C.setNode 4 node
        C.setGraphPreservingFrom 4 graph
        C.setGraphWithExports [] graph
        C.setGraphWithExports [n `mod` 4,0] graph
        edits (n-1)
      exports cache action = case run cache action of
        T.Right (_,_,_,C.FlushedSolver _ 4 xs) -> xs
        _ -> error "unexpected cache invalidation"
      unused = initial (error "unused previous")
  check "flush export order" (concat [[i `mod` 4,0] | i <- [1..40000]] ++ [3,2])
    (exports (initial [3,2]) (edits 40000))
  case run unused (C.setGraphWithExports [] graph) of
    T.Right (_,_,_,C.FlushedSolver _ 4 _) -> pure ()
    _ -> fail "empty exports lost cache"
  check "lazy previous exports" [2] (take 1 (exports unused (C.setGraphWithExports [2] graph)))
  -- External Generate actions can defer a field that the next step ignores.
  let custom = C.WithCandidates (\_ _ memo _ s -> T.Right ((),s,memo,error "unused custom cache"))
  case run C.NoFlushCache (C.generateBind custom (\_ -> C.generatePure ())) of
    T.Right ((),_,_,_) -> pure ()
    _ -> fail "custom cache forced"


fileImportPrefixChecks = do
  let a = T.XTyVar 83
      identity = T.XForall a T.XBot (T.XArrow (T.XVar a) (T.XVar a))
      slot = V.fromInt
      imports = [(slot 9,"aa",identity), (slot 4,"bb",T.XCon "Bool" [])]
      members = [(slot 30,("entry",T.Nothing,
                  T.SLam "x" T.Nothing (T.SApp (T.SGlobal (slot 9) "aa") (T.SVar "x"))))]
      checked (T.Left message) = fail (H.unpack message)
      checked (T.Right value) = pure value
      rejected (T.Left _) = True
      rejected _ = False
  (external,lowered) <- checked (Inference.prepareIndexedGroup imports [] members)
  (declarations,slots,definitions,body,names) <- case lowered of
    (T.SProgram ds (T.SDeclScope ss (T.SLetRec rows inner)), resolved) ->
      pure (ds,ss,rows,inner,resolved)
    _ -> fail "expected a lowered declaration import prefix"
  let rebuild ids rows = (T.SProgram declarations (T.SDeclScope ids (T.SLetRec rows body)),names)
      alter change = case definitions of
        (key,mode,rhs):rest -> (key,mode,change rhs):rest
        [] -> error "missing imported declaration"
      wrongMarker (T.SChecked ty _) =
        T.SChecked ty (T.SApp (T.SPrimitive T.PPanic) (T.SStringLit "user panic"))
      wrongMarker _ = error "missing generated annotation"
  selected <- checked (ImportedRoot.fileImports imports lowered)
  -- Inject the same rendered text through both failure paths. Only the
  -- typed decline may skip the ordinary file pass inside a local trial.
  let diagnostic = "Resolution: local evidence trial requires ground dictionary evidence"
      attempt failure inputs = Inference.finishFileGroupUsing
        (\_ _ _ -> T.Left failure) True T.Nothing imports inputs (map snd members) lowered
  case attempt ImportedRoot.NonGroundLocalEvidence (error "unexpected ordinary replay") of
    T.Left reason -> check "the local decline requests the original group" diagnostic (H.unpack reason)
    T.Right _ -> fail "a declined import trial returned a checked object"
  case attempt (ImportedRoot.FileImportFailure (H.literal diagnostic)) external of
    T.Left reason -> fail ("ordinary file replay failed: " ++ H.unpack reason)
    T.Right _ -> pure ()
  (_,parameters,actual) <- checked (ImportedRoot.finishFileImports selected lowered)
  check "direct file import retains exactly the supplied parameters" (length imports) (length parameters)
  check "direct file import preserves an unused parameter in its original slot"
    [("aa",True),("bb",True)] [(H.unpack (X.nameHint n),XT.alphaEq ty expected) |
      ((n,ty),(_,_,expected)) <- zip parameters imports]
  env <- checked (Open.environment [])
  -- Indexed imports populate declaration slots, never the lexical scope.
  let direct = ImportedRoot.openIndexed T.NoFunDeps False env imports []
      use ref = T.SApp ref (T.SIntLit 42)
  (_, indexed, term) <- checked (direct body)
  check "indexed imports preserve names including the unused slot"
    (map (X.nameId . fst) parameters) (map (X.nameId . fst) indexed)
  check "indexed imports preserve the ordinary checked body"
    (H.unpack (Pretty.prettyTerm actual)) (H.unpack (Pretty.prettyTerm term))
  (_, _, bySlot) <- checked (direct (use (T.SGlobal (slot 9) "aa")))
  (_, _, byHint) <- checked (direct (use (T.SGlobal (slot 9) "bb")))
  check "the slot determines the value even if the hint names another import"
    (H.unpack (Pretty.prettyTerm bySlot)) (H.unpack (Pretty.prettyTerm byHint))
  case direct (use (T.SVar "aa")) of
    T.Left reason -> check "an indexed import has no lexical alias" "unbound variable: aa" (H.unpack reason)
    T.Right _ -> fail "a lexical read captured an indexed import"
  (_, _, shadow) <- checked (direct (T.SLet "aa" (T.SIntLit 42) (T.SVar "aa")))
  _ <- checked (XCheck.checkClosed shadow)
  -- Only pick the Int dictionary. The unused Bool contract stays in the
  -- interface, while the proof has exactly the erasure of a single value read.
  let ds = [T.DataDecl "Dict" ["a"] [T.ConstructorDecl "MkDict" []]]
      row i label ty = (slot i, label, T.XCon "Dict" [T.XCon ty []])
      contracts = [row 4 "spare" "Bool", row 9 "selected" "Int"]
      refs = [(T.InstanceEvidence, T.DeclRef i label) | (i, label, _) <- contracts]
      wanted = T.SWantedScope "Dict" (T.CandidateEnvironment (T.ModuleScope (slot 0)) refs)
      annotated expression = T.SAnn expression (T.SAnnotation [] (T.SCon "Dict" [T.SCon "Int" []]))
  scope <- checked (Open.environment ds)
  let resolve inner = checked (ImportedRoot.openIndexed T.NoFunDeps False scope contracts ds inner)
  (_, ps, proof) <- resolve (annotated wanted)
  (_, _, value) <- resolve (annotated (T.SGlobal (slot 9) "selected"))
  check "the scope retains the unused contract" ["spare", "selected"] (map (H.unpack . X.nameHint . fst) ps)
  check "dictionary search and the ordinary slot read agree" True (X.equalErased (X.erase proof) (X.erase value))
  let selectedOnly = T.XEnv M.empty (M.fromList X.compareName (drop 1 ps))
  _ <- checked (XCheck.inferWithData (Open.dataEnvironment scope) selectedOnly proof)
  fragment <- checked (Open.check env parameters actual)
  _ <- checked (Independent.checkClosed (Open.closedTerm fragment))
  forM_ [("swapped slots",rebuild (reverse slots) definitions),
         ("swapped names",rebuild slots (reverse definitions)),
         ("arbitrary right-hand side",rebuild slots (alter (const (T.SIntLit 0)))),
         ("different panic",rebuild slots (alter wrongMarker))] $ \(label,source) ->
    check ("file import rejects "++label) True (rejected (ImportedRoot.fileImports imports source))
  forged <- checked (ImportedRoot.fileImports [(slot 9,"aa",T.XCon "Int" []),last imports] lowered)
  case ImportedRoot.finishFileImports forged lowered of
    T.Left why -> check "file import checks each solved declared type"
      "Verification: direct import declaration changed its contract: aa" (H.unpack why)
    T.Right _ -> fail "file import accepted a mismatched checked target contract"

declarationStampInventory = do
  let right e = case e of {T.Left message -> fail (H.unpack message); T.Right result -> pure result}
      decl = T.DataDeclK "IndexedΔ" [("originalλ",T.Star)] [T.ConstructorDecl "Wrapλ" [T.Parameter "originalλ"]]
      canonical = T.DataDeclK "IndexedΔ" [("type:0",T.Star)] [T.ConstructorDecl "Wrapλ" [T.Parameter "type:0"]]
      other = T.DataDeclK "Solo" [] [T.ConstructorDecl "One" []]
      rows = [([decl,other],[canonical,other]),([decl,other],[canonical,other]),
              ([other,decl],[other,canonical]),([other],[other]),([],[]),([decl,other],[canonical,other])]
      mk (k,(original,expected)) = do
        env <- right (Open.environment original)
        let hint = H.literal ("binderΔ😀_"++show k)
            name = T.XName (10+k) hint
            rhs = T.XLet name (T.XIntTerm (3+k)) (T.XConstructor "()" [])
            frame = Separate.pack [Separate.pack (map Data.prettyDeclaration expected),
              Separate.pack [], Pretty.termAt 0 rhs, Separate.pack [Separate.pack [hint,"Int"]]]
        f <- right (Open.check env [] rhs)
        let target = H.unpack (Separate.fingerprint frame)
        check "producer stamp matches independent complete framed bytes" target (H.unpack (Open.fingerprint f))
        pure ((H.literal ("group"++show k),f),target)
  settled <- mapM mk (zip [0..] rows)
  let fragments = map fst settled
      available = M.fromList H.v_compareString [(X.nameHint name,ty) | (_,frag) <- fragments, (name,ty) <- Open.bindings frag]
      decls = M.fromList H.v_compareString [(Data.datatypeName v,v) | v <- [decl,other]]
  package <- Open.makePackage "checksum-probe" "declarations" fragments >>= right
  checked <- Open.readPackage (Open.packageBytes package) (Open.packageHash package)
    "checksum-probe" "declarations" available decls >>= right
  check "restored stamps preserve varied declaration order and individual owned fields" (map snd settled)
    (map (H.unpack . Open.fingerprint . snd) (Open.packageFragments checked))

checkedProjectionSpines = do
  let first = T.XName 0 "first"
      chosen = T.XName 1 "chosen"
      lastArg = T.XName 2 "last"
      callee = T.XName 3 "choose"
      rows = [(first,T.XTyVar 0,T.Just (T.XTyVar 3)),
              (chosen,T.XTyVar 1,T.Just (T.XTyVar 4)),
              (lastArg,T.XTyVar 2,T.Nothing)]
      operands = [("Int",True,T.XIntTerm 7),
                  ("Bool",True,T.XBoolTerm True),
                  ("Int",False,T.XIntTerm 12)]
      projection = T.XProjection rows chosen
      invoke = T.XInstantiationSpine callee operands
      packed = T.XLet callee projection invoke
      expanded = T.XLet callee (X.expandProjection rows chosen)
                   (X.expandInstantiationSpine callee operands)
      result checkTerm = case checkTerm of
        T.Right ty -> Right (H.unpack (Pretty.prettyType ty))
        T.Left message -> Left (H.unpack message)
      require value = case value of
        T.Right actual -> pure actual
        T.Left message -> fail (H.unpack message)
  check "packed projection call checks as Bool"
    (Right "Bool") (result (XCheck.checkClosed packed))
  check "expanded reference checker agrees with packed projection"
    (result (Independent.infer Independent.emptyEnv expanded)) (result (XCheck.checkClosed packed))
  check "packed call prints canonical type computations" (H.unpack (Pretty.termAt 0 expanded))
    (H.unpack (Prim.concatStringList (Pretty.termChunks 0 packed [])))
  env <- require (Open.environment [])
  let terminal = T.XConstructor "()" []
      owner = T.XName 4 "owner"
  a <- require (Open.check env [] (T.XLet owner packed terminal))
  b <- require (Open.check env [] (T.XLet owner expanded terminal))
  check "expanded and packed projections have the same fingerprint"
    (H.unpack (Open.fingerprint b)) (H.unpack (Open.fingerprint a))
  decoded <- require (Structure.fromXTerm (Structure.toXTerm packed))
  check "decoded projection retains its type" (Right "Bool") (result (XCheck.checkClosed decoded))
  ty <- require (XCheck.checkClosed projection)
  normal <- require (Fresh.runFresh [] (Separate.normalTypeIn M.empty ty))
  check "projection normalization retains the canonical binder order" True
    (Structure.sameEncodedXType normal (Separate.normalType ty))
  decodedType <- require (Structure.fromXType (Structure.toStoredXType ty))
  check "packed bounded type retains exact binder identities" True
    (Structure.sameEncodedXType ty decodedType)
  let invalid = T.XLet callee projection (T.XInstantiationSpine callee
        (take 2 operands ++ [("Int",False,T.XBoolTerm False)]))
  check "discarded operands still require type checking" (Left "application type mismatch")
    (result (XCheck.checkClosed invalid))

preparedPrefixControls = do
  let span = T.SourceSpan "source" "Projection" "Projection.hs" 2 1 2 20
      scope = CrateGraph.SourceOrigin id M.empty 0 M.empty 0
      encode expression = case CrateGraph.simplePackedOrigin scope span 0 4096 expression "header" of
        T.Just bytes -> H.unpack bytes
        T.Nothing -> error "expected a simple prepared source"
      selector a b chosen = T.SLam a T.Nothing (T.SLam b T.Nothing (T.SVar chosen))
      left = T.SApp (T.SApp (T.SVar "pick") (T.SIntLit 2)) (T.SIntLit 3)
      right = T.SApp (T.SVar "pick") (T.SApp (T.SIntLit 2) (T.SIntLit 3))
  check "prepared projection uses lexical binder positions"
    (encode (selector "first" "second" "first")) (encode (selector "x" "y" "x"))
  check "prepared projection retains selected binder" False
    (encode (selector "x" "y" "x") == encode (selector "x" "y" "y"))
  check "prepared source retains application association" False (encode left == encode right)
  check "prepared locations retain start and end coordinates" False
    (encode (T.SCallSite "arg" span left) ==
     encode (T.SCallSite "arg" (T.SourceSpan "source" "Projection" "Projection.hs" 2 1 2 21) left))

reviewBoundaryChecks :: IO ()
reviewBoundaryChecks = do
  let entry i label action = Case.test i label ["group"] action
      a = entry "first" "First" (Assert.succeed ())
      b = entry "second" "Second" (Assert.succeed ())
      bad label selected message = case Selection.project [a,b] selected of
        T.Right _ -> fail label
        T.Left errorText -> check label message (H.unpack errorText)
  bad "duplicate selection" [a,a] "duplicate test ID"
  bad "empty selection" [] "empty required test selection"
  bad "unknown selection" [entry "unknown" "Unknown" (Assert.succeed ())] "unknown test ID"
  bad "stale descriptor" [entry "second" "Changed" (Assert.succeed ())] "selected test descriptor changed"
  case Selection.rebind [a,b] [entry "second" "Second" (Assert.fail "placeholder"),a] of
    T.Left message -> fail (H.unpack message)
    T.Right plan -> do
      check "selection order" ["second","first"] (map (H.unpack . Case.id) (Selection.cases plan))
      forM_ (Selection.cases plan) $ \c -> do
        r <- Assert.run (Case.action c)
        case r of { T.Right () -> pure (); T.Left _ -> fail "placeholder action escaped planning" }
  let v = T.XName 7 "bound"
      f = T.XName 9 "free"
      body = T.XInstantiationSpine f [("Int",False,T.XVarTerm v)]
      pattern = T.XDefaultPattern (T.Just v)
      tree = T.XLet v (T.XVarTerm v) (T.XCase body T.XBot [T.XAlternative pattern body])
  check "free spine head and shadowed operands" [7,9,9] (map X.nameId (Traversal.freeNames tree))
  check "binder and operand occurrence order" [7,7,9,7,7,9,7] (map X.nameId (Traversal.names tree))
  let name = "@mlf.worker.7"
      policy = H.unpack . Policy.attributes False False False name
      small = Policy.empty name
      withInstructions n f = iterate Policy.instruction f !! n
      withAllocs n f = iterate (Policy.pointerCall "@mlf_closure") f !! n
      tailCall = Policy.markTail (withAllocs 3 small)
  check "worker threshold below 64" "" (policy (withInstructions 63 small))
  check "small pure worker at 64 optimizes with noinline" " noinline" (policy (withInstructions 64 small))
  check "small pure worker at 128 and 2 allocations optimizes with noinline" " noinline"
    (policy (withAllocs 2 (withInstructions 128 small)))
  check "ordinary worker above 128 stays optnone" " noinline optnone" (policy (withInstructions 129 small))
  check "ordinary worker with 3 allocations stays optnone" " noinline optnone"
    (policy (withAllocs 3 (withInstructions 64 small)))
  check "allocating musttail" " noinline optnone" (policy tailCall)
  check "explicit loop" "" (policy (Policy.markLoop tailCall))
  let largePolicy = H.unpack . Policy.attributes True False False name
      keptPolicy = H.unpack . Policy.attributes False True False name
  check "small pure helpers in large modules optimize with noinline" " noinline" (largePolicy small)
  check "small pure helpers at 128 and 2 allocations in large modules optimize with noinline" " noinline"
    (largePolicy (withAllocs 2 (withInstructions 128 small)))
  check "allocating ordinary helpers in large modules stay optnone" " noinline optnone"
    (largePolicy (withAllocs 3 small))
  check "large ordinary helpers in large modules stay optnone" " noinline optnone"
    (largePolicy (withInstructions 129 small))
  check "kept small pure helpers optimize with noinline" " noinline" (keptPolicy small)
  check "kept large ordinary helpers stay optnone" " noinline optnone" (keptPolicy (withInstructions 129 small))
  check "a recursive worker in the same module stays optimizable" "" (largePolicy (Policy.markTail small))
  check "boxed worker calls keep the closure out of the optimizer" " noinline optnone"
    (H.unpack (Policy.attributes False False False "@mlf.code.x" (Policy.pointerCall name small)))

-- The copied arrow shares a surviving grandchild. Its name is demanded by
-- expansion, while a disconnected generalization can carry an unevaluated name.
manualSurvivorDemand = do
  let node tag parent = T.Node tag (T.Just parent) T.Flexible
      base = [(0,T.Node (T.GGen 1) T.Nothing T.Flexible), (1,node (T.GCon "Int" []) 0),
              (2,node (T.GGen 3) 0), (3,node (T.GArr 4 5) 2), (4,node (T.GArr 6 6) 3),
              (5,node T.GBot 3), (7,node (T.GGen 8) 0), (8,node (T.GArr 9 10) 7),
              (9,node T.GBot 8), (10,node T.GBot 8)]
      name = errorWithoutStackTrace "surviving name demanded"
      live = [(6,node (T.GArr 11 11) 4), (11,node (T.GCon name []) 6)]
      unused = [(6,node T.GBot 4), (20,node (T.GGen 21) 0), (21,node (T.GCon name []) 20)]
      observe memo extra = do
        let graph = Graph.mkGraph (IntMap.fromList (base ++ extra)) IntMap.empty (1 + maximum (map fst extra))
            state = C.Generation graph [] [T.Instantiate (T.Edge 2 8)]
        result <- try (evaluate (case C.runGeneration memo C.flushGeneration state of
          T.Left why -> error (H.unpack why)
          T.Right (_, C.Generation solved _ _) -> Graph.nextId solved > 0)) :: IO (Either ErrorCall Bool)
        pure (either (Left . displayException) Right result)
  forM_ [C.SharedEnvironments T.emptyScopeOwnerTable, C.BatchedEnvironments T.emptyScopeOwnerTable] $ \memo -> do
    check "manual graph checks the surviving name" (Left "surviving name demanded") =<< observe memo live
    check "manual graph leaves disconnected names lazy" (Right True) =<< observe memo unused

declarationMergeAndPrettyChecks = do
  let dBox = T.DataDecl "Box" ["a"] [T.ConstructorDecl "Box" [T.Parameter "a"]]
      dBoxStar = T.DataDeclK "Box" [("a", T.Star)] [T.ConstructorDecl "Box" [T.Parameter "a"]]
      dBoxArrow = T.DataDeclK "Box" [("a", T.KArrow T.Star T.Star)] [T.ConstructorDecl "Box" [T.Parameter "a"]]
      dPair = T.DataDecl "Pair" ["a", "b"] [T.ConstructorDecl "Pair" [T.Parameter "a", T.Parameter "b"]]
      dAlpha = T.DataDecl "Alpha" [] [T.ConstructorDecl "Alpha" []]
  check "normalized DataDecl matches DataDeclK Star" True (Separate.sameDeclarationLayout dBox dBoxStar)
  check "DataDecl rejects DataDeclK arrow kind" False (Separate.sameDeclarationLayout dBox dBoxArrow)
  let initState = (Separate.declarationIndex [dPair], [dPair])
  case Separate.mergeDeclarationIndexed initState dBox of
    T.Left why -> fail (H.unpack why)
    T.Right s1 -> case Separate.mergeDeclarationIndexed s1 dBoxStar of
      T.Left why -> fail (H.unpack why)
      T.Right s2 -> case Separate.mergeDeclarationIndexed s2 dAlpha of
        T.Left why -> fail (H.unpack why)
        T.Right (_, revDecls) ->
          check "indexed merge preserves insertion order" ["Pair", "Box", "Alpha"]
            (map (H.unpack . Data.datatypeName) (reverse revDecls))
  case Separate.mergeDeclarationIndexed (Separate.declarationIndex [dBox], [dBox]) dBoxArrow of
    T.Left msg -> check "indexed merge rejects conflicting layout" "conflicting module datatype: Box" (H.unpack msg)
    T.Right _ -> fail "conflicting DataDeclK should fail"
  case Separate.mergeDeclarationIndexed (Separate.declarationIndex [dBox, dBox], [dBox, dBox]) dBox of
    T.Left msg -> check "indexed merge rejects pre-existing duplicate" "conflicting module datatype: Box" (H.unpack msg)
    T.Right _ -> fail "pre-existing duplicate in starting list should fail"
  let escapeRef s = concatMap (\c -> case c of
        '"' -> "\\\""
        '\\' -> "\\\\"
        '\n' -> "\\n"
        '\r' -> "\\r"
        '\t' -> "\\t"
        _ -> let code = fromEnum c in
             if code < 32 || code == 127 then "\\" ++ show code ++ "\\&" else [c]) s
      prettySamples =
        [ "", "plainAscii_123", "\"", "\\", "\n\r\t\0\31\127"
        , "a\"b\\c\nd\re\tf\0g\127h", "αβγ_λ_中文_end", "head\"mid\\tail\n"
        , [toEnum code | code <- [0..256]]
        ]
  forM_ prettySamples $ \raw -> do
    let text = H.literal raw
    check ("prettyString matches reference on " ++ show (take 16 raw))
      ("\"" ++ escapeRef raw ++ "\"") (H.unpack (Pretty.prettyString text))
    check ("escapeFrom 0 matches reference on " ++ show (take 16 raw))
      (escapeRef raw) (H.unpack (Pretty.escapeFrom text 0))
    let mid = length raw `div` 2
    check ("escapeFrom mid matches reference on " ++ show (take 16 raw))
      (escapeRef (drop mid raw)) (H.unpack (Pretty.escapeFrom text (fromIntegral mid)))

listFlattenChecks :: IO ()
listFlattenChecks = do
  let rows = [[], [2], [], [3, 5], [], [7], []] :: [[Int]]
      inputs = [0..24] :: [Int]
      expand x = take (x `mod` 3) [x, 0 - x]
      select x = if x `mod` 3 == 1 then T.Just (x + 7) else T.Nothing
      pick = [x + 7 | x <- inputs, x `mod` 3 == 1]
  check "flatten empty and nonempty rows in order" [2,3,5,7] (Std.concat rows)
  check "concatenate variable-width results" (concatMap expand inputs) (Std.concatMap expand inputs)
  check "select and map matching entries" pick (Std.mapMaybe select inputs)
  check "collect bound pattern fields" pick (Std.catMaybes (map select inputs))
  check "a result prefix skips the outer and inner tails" [7 :: Int]
    (take 1 (Std.concat ([] : (7 : error "inner") : error "outer")))
  check "an infinite first result skips the outer tail" [3,3,3 :: Int]
    (take 3 (Std.concatMap repeat (3 : error "outer")))
  check "a selected result skips subsequent choices" [8]
    (take 1 (Std.mapMaybe select (0 : 1 : error "later choice")))
  check "a retained payload stays lazy" False
    (null (Std.catMaybes [T.Nothing, T.Just (error "payload" :: Int)]))
  check "an empty input skips the function" ([] :: [Int])
    (Std.concatMap (error "f") ([] :: [Int]) ++ Std.mapMaybe (error "f") ([] :: [Int]))
  let expectFirst label xs = do
        result <- try (evaluate (null (xs :: [Int]))) :: IO (Either ErrorCall Bool)
        check label True (either (isInfixOf "first failure" . displayException) (const False) result)
  expectFirst "concatMap inspects the input before the function"
    (Std.concatMap (error "function" :: Int -> [Int]) (error "first failure"))
  expectFirst "mapMaybe inspects a choice before the input tail"
    (Std.mapMaybe (\_ -> error "first failure") ((1 :: Int) : error "tail"))


identifierTailChecks = do
  forM_ [("", True), ("FooBar_0123456789'zA", True), ("a-b", False), ("a b", False),
         ("a\0b", False), ("a\127b", False), ("αβγ_9'", True), ("α·β", False)] $ \(raw, expected) ->
    check ("identifierTail " ++ show raw) expected (Data.identifierTail (H.literal raw) 0)
  check "identifier accepts upper ASCII with tail" True (Data.identifier (const True) (H.literal "Type_1'"))
  check "identifier rejects empty" False (Data.identifier (const True) (H.literal ""))

unsignedParameterSpineChecks :: IO ()
unsignedParameterSpineChecks = do
  let checked r = case r of
        T.Left msg -> fail (H.unpack msg)
        T.Right val -> pure val
      ds =
        [ T.DataDecl "Cell" ["a"]
            [ T.ConstructorDecl "Cell" [T.Parameter "a"]
            , T.ConstructorDecl "Empty" []
            ]
        , T.DataDecl "Pair" ["a", "b"]
            [ T.ConstructorDecl "Pair" [T.Parameter "a", T.Parameter "b"] ]
        , T.DataDecl "Idx" ["a"]
            [ T.ConstructorDecl "Idx" [T.Applied "Int" []] ]
        , T.DataDecl "Dict" ["a"]
            [ T.ConstructorDecl "MkDict" [T.Parameter "a"] ]
        ]
      a0 = T.XTyVar 0
      a1 = T.XTyVar 1
      v0 = T.XVar a0
      v1 = T.XVar a1
      xInt = T.XCon "Int" []
      xBool = T.XCon "Bool" []
      xCell t = T.XCon "Cell" [t]
      xPair a b = T.XCon "Pair" [a, b]
      xIdx t = T.XCon "Idx" [t]
      xDict t = T.XCon "Dict" [t]
      idSlot = V.fromInt 1
      mapSlot = V.fromInt 2
      constSlot = V.fromInt 3
      toIntSlot = V.fromInt 4
      workerSlot = V.fromInt 5
      selectorSlot = V.fromInt 6
      mapSelSlot = V.fromInt 7
      bottomSlot = V.fromInt 8
      rHyp1 = T.XTyVar 2
      rHyp2 = T.XTyVar 3
      rMapHyp = T.XTyVar 4
      curriedSelectorTy =
        T.XForall rHyp1
          ( T.XForall rHyp2
              (T.XForall a0 T.XBot (T.XArrow v0 (xPair xInt v0)))
              (T.XArrow xInt (T.XVar rHyp2))
          )
          (T.XArrow xBool (T.XVar rHyp1))
      curriedMapSelectorTy =
        T.XForall rMapHyp
          ( T.XForall a0 T.XBot
              ( T.XForall a1 T.XBot
                  (T.XArrow (T.XArrow v0 v1) (T.XArrow (xCell v0) (xCell v1)))
              )
          )
          (T.XArrow xBool (T.XVar rMapHyp))
      allParams =
        [ (idSlot, "id", T.XForall a0 T.XBot (T.XArrow v0 v0))
        , (mapSlot, "map", T.XForall a0 T.XBot (T.XForall a1 T.XBot (T.XArrow (T.XArrow v0 v1) (T.XArrow (xCell v0) (xCell v1)))))
        , (constSlot, "const", T.XForall a0 T.XBot (T.XForall a1 T.XBot (T.XArrow v0 (T.XArrow v1 v0))))
        , (toIntSlot, "toInt", T.XForall a0 T.XBot (T.XArrow (xIdx v0) xInt))
        , (workerSlot, "worker", T.XForall a0 T.XBot (T.XArrow (xDict xInt) (T.XArrow (xDict xBool) (T.XArrow xInt (T.XArrow v0 (xPair xInt v0))))))
        , (selectorSlot, "curriedSelector", curriedSelectorTy)
        , (mapSelSlot, "curriedMap", curriedMapSelectorTy)
        , (bottomSlot, "polyBottom", T.XForall a0 T.XBot (T.XArrow xInt v0))
        ]
      gId = T.SGlobal idSlot "id"
      gMap = T.SGlobal mapSlot "map"
      gConst = T.SGlobal constSlot "const"
      gToInt = T.SGlobal toIntSlot "toInt"
      gWorker = T.SGlobal workerSlot "worker"
      gSelector = T.SGlobal selectorSlot "curriedSelector"
      gMapSel = T.SGlobal mapSelSlot "curriedMap"
      gBottom = T.SGlobal bottomSlot "polyBottom"
      lam x b = T.SLam x T.Nothing b
      var x = T.SVar x
      app = T.SApp
      pair a b = app (app (T.SConstructor "Pair") a) b
      cell a = app (T.SConstructor "Cell") a
      emptyCell = T.SConstructor "Empty"
      ifExpr c t e = app (app (app (T.SPrimitive T.PIfThenElse) c) t) e
      addInt a b = app (app (T.SPrimitive T.PAddInt) a) b
      addDouble a b = app (app (T.SPrimitive T.PAddDouble) a) b
      member expr = [(V.fromInt 50, ("target", T.Nothing, expr))]
      verify label expectDirect ps expr = do
        let input = member expr
        (ext, low) <- checked (Inference.prepareIndexedGroup ps ds input)
        let isDirect = case Inference.unsignedGroundIndexedIn T.Nothing ps input low of
              T.Right _ -> True
              T.Left _ -> False
        check ("3C-B direct route " ++ label) expectDirect isDirect
        actual <- checked (Inference.compileOpenGroupIndexed "target" ps ds input)
        reference <- checked (Inference.finishOpenGroup ext (map snd input) low)
        case (Open.bindings actual, Open.bindings reference) of
          ([(_, tA)], [(_, tR)]) -> check ("3C-B export type " ++ label) True (XT.alphaEq tA tR)
          _ -> fail ("3C-B unexpected bindings for " ++ label)
        let closeFragment frag =
              foldr (\(n, ty) -> T.XAbs n ty) (Open.body frag)
                (Map.elems (Map.fromList [(H.unpack (X.nameHint n), (n, ty)) | (n, ty) <- Open.parameters frag]))
            alphaEqCoreRec left right =
              let bindOpt d eL eR m1 m2 k = case (m1, m2) of
                    (T.Nothing, T.Nothing) -> k d eL eR
                    (T.Just x, T.Just y) ->
                      k (d + 1) (Map.insert (X.nameId x) d eL) (Map.insert (X.nameId y) d eR)
                    _ -> False
                  bindOpts d eL eR xs ys k = case (xs, ys) of
                    ([], []) -> k d eL eR
                    (x : xr, y : yr) -> bindOpt d eL eR x y (\d' eL' eR' -> bindOpts d' eL' eR' xr yr k)
                    _ -> False
                  goAlt d eL eR (IR.CoreAlt p1 b1) (IR.CoreAlt p2 b2) = case (p1, p2) of
                    (T.XConstructorPattern c1 fs1, T.XConstructorPattern c2 fs2) ->
                      H.unpack c1 == H.unpack c2 && length fs1 == length fs2 && bindOpts d eL eR fs1 fs2 (\d' eL' eR' -> go d' eL' eR' b1 b2)
                    (T.XDefaultPattern m1, T.XDefaultPattern m2) ->
                      bindOpt d eL eR m1 m2 (\d' eL' eR' -> go d' eL' eR' b1 b2)
                    _ -> False
                  go d eL eR a b = case (a, b) of
                    (IR.CVar x, IR.CVar y) -> case (Map.lookup (X.nameId x) eL, Map.lookup (X.nameId y) eR) of
                      (Just i, Just j) -> i == j
                      (Nothing, Nothing) -> X.equalName x y
                      _ -> False
                    (IR.CInt x, IR.CInt y) -> x == y
                    (IR.CBool x, IR.CBool y) -> x == y
                    (IR.CString x, IR.CString y) -> H.unpack x == H.unpack y
                    (IR.CDouble x, IR.CDouble y) -> x == y
                    (IR.CPrim p, IR.CPrim q) -> Primitives.primitiveCode p == Primitives.primitiveCode q
                    (IR.CCon c1, IR.CCon c2) -> H.unpack c1 == H.unpack c2
                    (IR.CHole x, IR.CHole y) -> x == y
                    (IR.CApp f1 x1, IR.CApp f2 x2) -> go d eL eR f1 f2 && go d eL eR x1 x2
                    (IR.CLam x1 r1 b1, IR.CLam x2 r2 b2) ->
                      IR.eqRuntimeRep r1 r2
                        && go (d + 1) (Map.insert (X.nameId x1) d eL) (Map.insert (X.nameId x2) d eR) b1 b2
                    (IR.CLet x1 r1 rhs1 b1, IR.CLet x2 r2 rhs2 b2) ->
                      IR.eqRuntimeRep r1 r2
                        && go d eL eR rhs1 rhs2
                        && go (d + 1) (Map.insert (X.nameId x1) d eL) (Map.insert (X.nameId x2) d eR) b1 b2
                    (IR.CLetRec ds1 b1, IR.CLetRec ds2 b2) ->
                      length ds1 == length ds2
                        && let bindRec (d', eL', eR') ((n1, _, _), (n2, _, _)) =
                                 (d' + 1, Map.insert (X.nameId n1) d' eL', Map.insert (X.nameId n2) d' eR')
                               (d1, eL1, eR1) = foldl bindRec (d, eL, eR) (zip ds1 ds2)
                            in all (\((_, r1, rhs1), (_, r2, rhs2)) -> IR.eqRuntimeRep r1 r2 && go d1 eL1 eR1 rhs1 rhs2) (zip ds1 ds2)
                                 && go d1 eL1 eR1 b1 b2
                    (IR.CCase s1 mb1 r1 as1, IR.CCase s2 mb2 r2 as2) ->
                      IR.eqRuntimeRep r1 r2
                        && length as1 == length as2
                        && go d eL eR s1 s2
                        && bindOpt d eL eR mb1 mb2 (\d' eL' eR' -> all (uncurry (goAlt d' eL' eR')) (zip as1 as2))
                    _ -> False
               in go (0 :: Int) Map.empty Map.empty left right
        check ("3C-B erased Core " ++ label) True
          (alphaEqCoreRec (X.erase (closeFragment reference)) (X.erase (closeFragment actual)))
        _ <- checked (Independent.checkClosed (Open.closedTerm actual))
        pure (actual, reference)
      evalClosed label (actual, reference) args =
        case (Open.body actual, Open.body reference) of
          (T.XLet _ implA _, T.XLet _ implR _) -> do
            let env = Open.dataEnvironment (Open.context actual)
                run impl = checked (Runtime.evaluate env (Runtime.REnv M.empty) (foldl IR.CApp (X.erase impl) args))
            vA <- run implA
            vR <- run implR
            let shape v = case v of
                  Runtime.RInteger n -> "Int:" ++ show n
                  Runtime.RConstructor c xs ->
                    H.unpack c
                      ++ "("
                      ++ intercalate "," (map (\e -> case e of T.Right r -> shape r; T.Left err -> "Err:" ++ H.unpack err) xs)
                      ++ ")"
                  _ -> "Other"
            check ("3C-B runtime parity " ++ label) (shape vR) (shape vA)
            pure (shape vA)
          _ -> fail ("3C-B expected XLet for " ++ label)
  -- Positive multi-open-variable & curried result-hypothesis cases.
  pairRes <- verify "curried-pair" True [] (lam "x" (lam "y" (pair (var "x") (var "y"))))
  pairVal <- evalClosed "curried-pair" pairRes [IR.CInt 11, IR.CInt 29]
  check "3C-B curried-pair value" "Pair(Int:11,Int:29)" pairVal
  applyRes <- verify "apply-pair" True [] (lam "f" (lam "x" (app (var "f") (var "x"))))
  let incCore = IR.CLam (T.XName 901 "k") IR.RepInt (IR.CApp (IR.CApp (IR.CPrim T.PAddInt) (IR.CVar (T.XName 901 "k"))) (IR.CInt 1))
  applyVal <- evalClosed "apply-pair" applyRes [incCore, IR.CInt 41]
  check "3C-B apply-pair value" "Int:42" applyVal
  _ <- verify "curried-four" True []
    (lam "a" (lam "b" (lam "c" (lam "d" (pair (var "a") (pair (var "b") (pair (var "c") (var "d"))))))))
  -- Nested open variables inside constructors (simulating factorUnaryMember).
  _ <- verify "nested-tuple-index" True allParams
    ( lam "p"
        ( T.SCase (var "p")
            [ T.SAlternative (T.SConstructorPattern "Pair" [T.Just "idx", T.Just "val"])
                (pair (app gToInt (var "idx")) (var "val"))
            ]
        )
    )
  _ <- verify "higher-order-map-nested" True allParams
    ( lam "xs"
        ( app
            ( app gMap
                ( lam "p"
                    ( T.SCase (var "p")
                        [ T.SAlternative (T.SConstructorPattern "Pair" [T.Just "idx", T.Just "val"])
                            (pair (app gToInt (var "idx")) (var "val"))
                        ]
                    )
                )
            )
            (var "xs")
        )
    )
  -- Mixed scalar (Int/Double/Bool) + open pointer parameters.
  mixedRes <- verify "mixed-scalar-open" True []
    ( lam "n"
        ( lam "d"
            ( lam "b"
                ( lam "x"
                    ( lam "y"
                        (pair (ifExpr (var "b") (addInt (var "n") (T.SIntLit 1)) (T.SIntLit 0)) (pair (addDouble (var "d") (T.SDoubleLit 0.0)) (pair (var "x") (var "y"))))
                    )
                )
            )
        )
    )
  mixedVal <- evalClosed "mixed-scalar-open" mixedRes [IR.CInt 41, IR.CDouble 2.5, IR.CBool True, IR.CInt 7, IR.CInt 9]
  check "3C-B mixed-scalar-open value" "Pair(Int:42,Pair(Other,Pair(Int:7,Int:9)))" mixedVal
  -- SBindDictionaries followed by multiple ordinary parameters (open vars at 4th/5th params).
  _ <- verify "batched-dict-multi-arg" True allParams
    ( T.SBindDictionaries ["d1", "d2"]
        ( lam "n"
            ( lam "x"
                ( lam "y"
                    (pair (app (app (app (app gWorker (var "d1")) (var "d2")) (var "n")) (var "x")) (var "y"))
                )
            )
        )
    )
  -- SBindDictionaries partial-application wrapper (simulating runCheckedGroups).
  _ <- verify "batched-dict-partial-app" True allParams
    ( T.SBindDictionaries ["d1", "d2"]
        (app (app (app gWorker (var "d1")) (var "d2")) (T.SIntLit 7))
    )
  -- Deep 32-parameter and 64-parameter curried chains (stack safety + parity).
  forM_ [32, 64 :: Int] $ \depth -> do
    let names = [H.literal ("p" ++ show i) | i <- [0 .. depth - 1]]
        deepExpr = foldr lam (pair (var (head names)) (var (last names))) names
    deepRes <- verify ("deep-curried-" ++ show depth) True [] deepExpr
    deepVal <- evalClosed ("deep-curried-" ++ show depth) deepRes [IR.CInt (fromIntegral i) | i <- [1 .. depth]]
    check ("3C-B deep-curried-" ++ show depth ++ " value") ("Pair(Int:1,Int:" ++ show depth ++ ")") deepVal
  -- Synthesized '$defaultX'/'$defaultY' local binder hints must roundtrip Pretty -> XParser.
  let dollarX = T.Binder (V.fromInt 11) "$defaultX"
      dollarY = T.Binder (V.fromInt 12) "$defaultY"
      dollarExpr =
        T.SLocalLambda dollarX T.Nothing
          (T.SLocalLambda dollarY T.Nothing (pair (T.SLocalUse dollarX) (T.SLocalUse dollarY)))
  dollarRes@(dollarActual, _) <- verify "dollar-binder-roundtrip" True [] dollarExpr
  let renderedDollar = Pretty.prettyTerm (Open.closedTerm dollarActual)
  check "3C-B dollar binder omits raw '$'" False ("$" `isInfixOf` H.unpack renderedDollar)
  parsedDollar <- checked (XParser.parseTerm "<3c-b-dollar-roundtrip>" renderedDollar)
  _ <- checked (Independent.checkClosed parsedDollar)
  dollarVal <- evalClosed "dollar-binder-roundtrip" dollarRes [IR.CInt 5, IR.CInt 8]
  check "3C-B dollar-binder value" "Pair(Int:5,Int:8)" dollarVal
  -- Pure projections (both slot-based SLocalLambda and lexical SLam) with '$'
  -- hints must also sanitize emitted XNames via sourceProjection.
  let slotProjExpr =
        T.SLocalLambda dollarX T.Nothing
          (T.SLocalLambda dollarY T.Nothing (T.SLocalUse dollarX))
      lexProjExpr = lam "$defaultX" (lam "$defaultY" (var "$defaultX"))
  forM_ [("dollar-proj-slot", slotProjExpr), ("dollar-proj-lex", lexProjExpr)] $ \(label, expr) -> do
    projRes@(projActual, _) <- verify label True [] expr
    let renderedProj = Pretty.prettyTerm (Open.closedTerm projActual)
    check ("3C-B " ++ label ++ " omits raw '$'") False ("$" `isInfixOf` H.unpack renderedProj)
    parsedProj <- checked (XParser.parseTerm "<3c-b-proj-roundtrip>" renderedProj)
    _ <- checked (Independent.checkClosed parsedProj)
    projVal <- evalClosed label projRes [IR.CInt 19, IR.CInt 23]
    check ("3C-B " ++ label ++ " value") "Int:19" projVal
  -- Long left-nested application spine (k 0 ... 0) with open return variable.
  let leftAppExpr = lam "k" (foldl (\acc _ -> app acc (T.SIntLit 0)) (var "k") ([1 .. 64] :: [Int]))
  _ <- verify "left-nested-app-64" True [] leftAppExpr
  -- Negative higher-rank argument bound counterexamples: must decline to ordinary
  -- and agree on exact exported MLF bounded type & erased Core.
  forM_
    [ ("hr-f-id", lam "f" (app (var "f") gId))
    , ("hr-f-lam", lam "f" (app (var "f") (lam "z" (var "z"))))
    , ("hr-f-lam-let", lam "f" (app (var "f") (lam "z" (T.SLet "y" (var "z") (var "y")))))
    , ("hr-f-lam-case", lam "f" (app (var "f") (lam "p" (T.SCase (var "p") [T.SAlternative (T.SConstructorPattern "Pair" [T.Just "a", T.Just "b"]) (var "a")]))))
    , ("hr-f-letrec-lam", lam "f" (T.SLetRec [("go", T.InferRecursive, lam "z" (T.SLet "y" (var "z") (var "y")))] (app (var "f") (var "go"))))
    , ("hr-f-map-empty", lam "f" (app (var "f") (app (app gMap (lam "z" (var "z"))) emptyCell)))
    , ("hr-f-case-empty", lam "f" (app (var "f") (T.SCase emptyCell [T.SAlternative (T.SConstructorPattern "Empty" []) emptyCell, T.SAlternative (T.SConstructorPattern "Cell" [T.Just "x"]) (cell (var "x"))])))
    , ("hr-f-let-case-empty", lam "f" (app (var "f") (T.SLet "e" emptyCell (T.SCase (var "e") [T.SAlternative (T.SConstructorPattern "Empty" []) emptyCell, T.SAlternative (T.SConstructorPattern "Cell" [T.Just "x"]) (cell (var "x"))]))))
    , ("hr-cell-map-empty", lam "x" (cell (app (app gMap (lam "z" (var "z"))) emptyCell)))
    , ("hr-id-f-map-empty", lam "f" (app (app gId (var "f")) (app (app gMap (lam "z" (var "z"))) emptyCell)))
    , ("hr-f-empty", lam "f" (app (var "f") emptyCell))
    , ("hr-f-map", lam "f" (app (var "f") gMap))
    , ("hr-f-const", lam "f" (app (var "f") gConst))
    , ("hr-cell-id", lam "f" (lam "x" (lam "y" (cell gId))))
    , ("hr-cell-empty", lam "f" (lam "x" (lam "y" (cell emptyCell))))
    , ("hr-pair-id", lam "f" (lam "x" (lam "y" (pair (var "x") gId))))
    , ("hr-if-id", lam "f" (lam "x" (lam "y" (ifExpr (T.SBoolLit True) (var "x") gId))))
    , ("partial-selector-zero-lam", app gSelector (T.SBoolLit False))
    , ("partial-selector-one-lam", lam "b" (app gSelector (var "b")))
    ]
    $ \(label, expr) -> do
      _ <- verify label False allParams expr
      pure ()
  -- Negative coercion & scalar inner RuntimeRep probes: must decline to ordinary
  -- so erased Core RuntimeReps and coercions match Elaborate exactly.
  forM_
    [ ("coerce-ann", lam "x" (lam "y" (pair (T.SAnn (var "x") (T.SAnnotation [] (T.SCon "Int" []))) (var "y"))))
    , ("inner-scalar-lam", lam "x" (app (lam "y" (var "x")) (T.SIntLit 1)))
    , ("inner-lam-id-scalar", lam "x" (pair (var "x") (app (lam "y" (app gId (var "y"))) (T.SIntLit 1))))
    , ("inner-lam-scalar-case", lam "x" (pair (var "x") (app (lam "p" (T.SCase (var "p") [T.SAlternative (T.SConstructorPattern "Pair" [T.Just "a", T.Nothing]) (var "a")])) (pair (T.SIntLit 1) (T.SIntLit 2)))))
    , ("top-level-poly-case-scalar", lam "c" (lam "x" (pair (addInt (T.SCase (var "c") [T.SAlternative (T.SConstructorPattern "Empty" []) (app gBottom (T.SIntLit 0)), T.SAlternative (T.SConstructorPattern "Cell" [T.Nothing]) (app gBottom (T.SIntLit 0))]) (T.SIntLit 1)) (var "x"))))
    ]
    $ \(label, expr) -> do
      _ <- verify label False allParams expr
      pure ()
  -- Positive upgrades: exact single-use poly let & letrec generalization, monomorphic
  -- local let scalar param, locally-scalar inner lambda, top-level scalar case,
  -- monomorphic & single-use pointer-param local recursion, and curried selector anchoring.
  _ <- verify "single-use-poly-let-exact" True []
    (lam "x" (T.SLet "f" (lam "y" (var "x")) (app (var "f") (T.SIntLit 1))))
  _ <- verify "poly-rec-unused-scalar" True allParams
    (lam "x" (T.SLetRec [("go", T.InferRecursive, lam "i" (lam "z" (var "z")))] (app (app (var "go") (T.SIntLit 1)) (var "x"))))
  _ <- verify "monomorphic-local-let-scalar" True []
    (lam "x" (T.SLet "inc" (lam "i" (addInt (var "i") (T.SIntLit 1))) (pair (app (var "inc") (T.SIntLit 41)) (var "x"))))
  _ <- verify "locally-scalar-inner-lam" True []
    (lam "x" (pair (app (lam "i" (addInt (var "i") (T.SIntLit 1))) (T.SIntLit 41)) (var "x")))
  _ <- verify "single-use-poly-rec-ptr" True []
    (lam "x"
      (T.SLetRec
        [ ("go", T.InferRecursive, lam "i" (lam "z"
            (ifExpr (app (app (T.SPrimitive T.PEqInt) (var "i")) (T.SIntLit 0))
              (var "z")
              (app (app (var "go") (app (app (T.SPrimitive T.PSubInt) (var "i")) (T.SIntLit 1))) (var "z")))))
        ]
        (app (app (var "go") (T.SIntLit 3)) (var "x"))))
  _ <- verify "top-level-scalar-case" True []
    (lam "c" (lam "n" (T.SCase (var "c")
      [ T.SAlternative (T.SConstructorPattern "Empty" []) (T.SBoolLit False)
      , T.SAlternative (T.SConstructorPattern "Cell" [T.Nothing]) (app (app (T.SPrimitive T.PEqInt) (var "n")) (T.SIntLit 0))
      ])))
  _ <- verify "local-rec-scalar-param" True []
    (lam "x"
      (T.SLetRec
        [ ("go", T.InferRecursive, lam "i"
            (ifExpr (app (app (T.SPrimitive T.PEqInt) (var "i")) (T.SIntLit 0))
              (var "x")
              (app (var "go") (app (app (T.SPrimitive T.PSubInt) (var "i")) (T.SIntLit 1)))))
        ]
        (app (var "go") (T.SIntLit 3))))
  _ <- verify "curried-selector-map-nested" True allParams
    (lam "xs"
      (app
        (app (app gMapSel (T.SBoolLit True))
          (lam "p"
            (T.SCase (var "p")
              [ T.SAlternative (T.SConstructorPattern "Pair" [T.Just "idx", T.Just "val"])
                  (pair (app gToInt (var "idx")) (var "val"))
              ])))
        (var "xs")))
  -- Outer-scoped monomorphic inputs passed through unknown consumers stay anchored.
  _ <- verify "unknown-consumer-outer-map-xs" True allParams
    (lam "f" (lam "xs" (app (var "f") (app (app gMap (lam "z" (var "z"))) (var "xs")))))
  _ <- verify "unknown-consumer-outer-case-p" True []
    (lam "f" (lam "p" (app (var "f") (T.SCase (var "p") [T.SAlternative (T.SConstructorPattern "Pair" [T.Just "a", T.Just "b"]) (var "a")]))))
  -- Direct groundLocalEvidenceWith left-to-right short-circuit and lazy generic checks.
  let evState = Inference.GroundState 1 IntMap.empty IntMap.empty 0
      evWanted = Inference.GroundWanted True (Inference.GroundVar 0) (\_ _ -> T.Left "unused")
      evName = T.XName 0 "p"
      evRow t = (Inference.GroundVar 0, False, t)
      evUnit = Inference.GroundLiteral (T.XIntTerm 0)
      evInt = Inference.GroundCon "Int" []
      evExpected = "evidence depends on a quantified local type"
      checkEvFail label generic term = case Inference.groundLocalEvidenceWith False M.empty evState evState generic term of
        T.Left msg -> check ("3C-C groundLocalEvidenceWith " ++ label) evExpected (H.unpack msg)
        T.Right _ -> fail ("3C-C groundLocalEvidenceWith " ++ label ++ " unexpectedly succeeded")
  checkEvFail "proj-late" [0] (Inference.GroundProjectionApplication evName [evRow evWanted, evRow (error "late")])
  checkEvFail "proj-tail" [0] (Inference.GroundProjectionApplication evName (evRow evWanted : error "tail"))
  checkEvFail "case-late" [0]
    (Inference.GroundCase evUnit evInt True evInt
      [(T.XDefaultPattern T.Nothing, evWanted), (T.XDefaultPattern T.Nothing, error "case-late")])
  checkEvFail "case-tail" [0]
    (Inference.GroundCase evUnit evInt True evInt
      ((T.XDefaultPattern T.Nothing, evWanted) : error "case-tail"))
  checkEvFail "case-scrut-short" [0]
    (Inference.GroundCase evWanted evInt True evInt (error "case-branches"))
  checkEvFail "rec-late" [0]
    (Inference.GroundLetRecGroup False [(evName, evInt, evWanted), (evName, evInt, error "rec-late")] (error "rec-body"))
  checkEvFail "rec-tail" [0]
    (Inference.GroundLetRecGroup False ((evName, evInt, evWanted) : error "rec-tail") (error "rec-body"))
  checkEvFail "generic-tail" (0 : error "generic-tail") evWanted
  checkEvFail "deep-app-4096" [0]
    (foldl (\acc _ -> Inference.GroundApplication acc evUnit) evWanted ([1 .. 4096] :: [Int]))
  -- Ill-typed input first-error fidelity: unsignedGroundIndexedIn declines cleanly
  -- and compileOpenGroupIndexed produces the exact same Left diagnostic as finishOpenGroup.
  let badExpr = lam "x" (lam "y" (pair (addInt (var "x") (T.SBoolLit True)) (var "y")))
      badInput = member badExpr
  (extBad, lowBad) <- checked (Inference.prepareIndexedGroup [] ds badInput)
  case ( Inference.unsignedGroundIndexedIn T.Nothing [] badInput lowBad
       , Inference.compileOpenGroupIndexed "target" [] ds badInput
       , Inference.finishOpenGroup extBad (map snd badInput) lowBad
       ) of
    (T.Left _, T.Left actualErr, T.Left refErr) ->
      check "3C-B ill-typed input preserves exact first-error diagnostic" (H.unpack refErr) (H.unpack actualErr)
    _ -> fail "3C-B ill-typed unsigned group must fail with identical diagnostics"

groundSccAndLocalChecks :: IO ()
groundSccAndLocalChecks = do
  let checkedAt ctx (T.Right x) = pure x
      checkedAt ctx (T.Left err) = fail (ctx ++ ": " ++ H.unpack err)
      checked = checkedAt "3C-C"
      ds =
        [ T.DataDecl "Cell" ["a"]
            [ T.ConstructorDecl "Cell" [T.Parameter "a"]
            , T.ConstructorDecl "Empty" []
            ]
        , T.DataDecl "Pair" ["a", "b"]
            [ T.ConstructorDecl "Pair" [T.Parameter "a", T.Parameter "b"] ]
        , T.DataDecl "Build" ["s"]
            [ T.ConstructorDecl "MkBuild" [T.Parameter "s"] ]
        , T.DataDecl "BoxedDict" ["m"]
            [ T.ConstructorDecl "MkBoxedDict" [] ]
        , T.DataDecl "EqDict" ["a"]
            [ T.ConstructorDecl "MkEqDict" [] ]
        ]
      a0 = T.XTyVar 0
      a1 = T.XTyVar 1
      v0 = T.XVar a0
      v1 = T.XVar a1
      xInt = T.XCon "Int" []
      xBool = T.XCon "Bool" []
      xCell t = T.XCon "Cell" [t]
      xPair a b = T.XCon "Pair" [a, b]
      xBuild t = T.XCon "Build" [t]
      xBoxed t = T.XCon "BoxedDict" [t]
      xEq t = T.XCon "EqDict" [t]
      sInt = T.SCon "Int" []
      sBool = T.SCon "Bool" []
      sCell t = T.SCon "Cell" [t]
      sPair a b = T.SCon "Pair" [a, b]
      sBuild t = T.SCon "Build" [t]
      instBuildSlot = V.fromInt 1
      useBoxedSlot = V.fromInt 2
      instEqIntSlot = V.fromInt 3
      useEqSlot = V.fromInt 4
      cgBindSlot = V.fromInt 5
      mapCellSlot = V.fromInt 6
      spinePairSlot = V.fromInt 7
      c1Params =
        [ (instBuildSlot, "instBuild", T.XForall a0 T.XBot (xBoxed (xBuild v0)))
        , (useBoxedSlot, "useBoxed", T.XForall a0 T.XBot (T.XArrow (xBoxed v0) (T.XArrow v0 xInt)))
        , (instEqIntSlot, "instEqInt", xEq xInt)
        , (useEqSlot, "useEq", T.XForall a0 T.XBot (T.XArrow (xEq v0) (T.XArrow v0 xBool)))
        ]
      cgBindParams =
        [ (cgBindSlot, "cgBind", T.XForall a0 T.XBot (T.XForall a1 T.XBot (T.XArrow (xCell v0) (T.XArrow (T.XArrow v0 (xCell v1)) (xCell v1)))))
        , (mapCellSlot, "mapCell", T.XForall a0 T.XBot (T.XForall a1 T.XBot (T.XArrow (T.XArrow v0 v1) (T.XArrow (xCell v0) (xCell v1)))))
        , (spinePairSlot, "spinePair", T.XForall a0 T.XBot (T.XForall a1 T.XBot (T.XArrow v0 (T.XArrow v1 (xPair v0 v1)))))
        ]
      gUseBoxed = T.SGlobal useBoxedSlot "useBoxed"
      gUseEq = T.SGlobal useEqSlot "useEq"
      gCgBind = T.SGlobal cgBindSlot "cgBind"
      gMapCell = T.SGlobal mapCellSlot "mapCell"
      gSpinePair = T.SGlobal spinePairSlot "spinePair"
      lam x b = T.SLam x T.Nothing b
      var x = T.SVar x
      app = T.SApp
      pair a b = app (app (T.SConstructor "Pair") a) b
      cell a = app (T.SConstructor "Cell") a
      emptyCell = T.SConstructor "Empty"
      ifExpr c t e = app (app (app (T.SPrimitive T.PIfThenElse) c) t) e
      eqInt a b = app (app (T.SPrimitive T.PEqInt) a) b
      addInt a b = app (app (T.SPrimitive T.PAddInt) a) b
      subInt a b = app (app (T.SPrimitive T.PSubInt) a) b
      closeFragment frag =
        foldr (\(n, ty) -> T.XAbs n ty) (Open.body frag)
          (Map.elems (Map.fromList [(H.unpack (X.nameHint n), (n, ty)) | (n, ty) <- Open.parameters frag]))
      -- Structural path-scoped Core equivalence: peels ONLY the outer SChecked
      -- boundary of explicitly signed top-level members (and at most one
      -- explicitly indexed CheckRecursive local-rec row directly inside a
      -- signed member's body), verifying outer coercion rep and parameter
      -- coercion/let reps. Unsigned members and all inner bindings (even if
      -- they shadow a top-level signed nameHint) are compared strictly.
      alphaEqCoreAt paramCount topSignedNames checkedLocalRow left right =
        let bindOpt d eL eR m1 m2 k = case (m1, m2) of
              (T.Nothing, T.Nothing) -> k d eL eR
              (T.Just x, T.Just y) ->
                k (d + 1) (Map.insert (X.nameId x) d eL) (Map.insert (X.nameId y) d eR)
              _ -> False
            bindOpts d eL eR xs ys k = case (xs, ys) of
              ([], []) -> k d eL eR
              (x : xr, y : yr) -> bindOpt d eL eR x y (\d' eL' eR' -> bindOpts d' eL' eR' xr yr k)
              _ -> False
            goAlt d eL eR (IR.CoreAlt p1 b1) (IR.CoreAlt p2 b2) = case (p1, p2) of
              (T.XConstructorPattern c1 fs1, T.XConstructorPattern c2 fs2) ->
                H.unpack c1 == H.unpack c2 && length fs1 == length fs2 && bindOpts d eL eR fs1 fs2 (\d' eL' eR' -> goStrict d' eL' eR' b1 b2)
              (T.XDefaultPattern m1, T.XDefaultPattern m2) ->
                bindOpt d eL eR m1 m2 (\d' eL' eR' -> goStrict d' eL' eR' b1 b2)
              _ -> False
            goCheckedBoundary expectedOuterRep localCheckedIdx d eL eR a b =
              let stripOuter expr = case expr of
                    IR.CApp (IR.CLam v rOut (IR.CVar v')) inner
                      | X.equalName v v' && IR.eqRuntimeRep rOut expectedOuterRep -> inner
                    _ -> expr
                  goBody d' eL' eR' a' b' = case (localCheckedIdx, a', b') of
                    (Just rowIdx, IR.CLetRec ds1 body1, IR.CLetRec ds2 body2) ->
                      length ds1 == length ds2
                        && let bindRec (d0, eL0, eR0) ((n1, _, _), (n2, _, _)) =
                                 (d0 + 1, Map.insert (X.nameId n1) d0 eL0, Map.insert (X.nameId n2) d0 eR0)
                               (d1, eL1, eR1) = foldl bindRec (d', eL', eR') (zip ds1 ds2)
                               checkItem (idx, ((_, r1, rhs1), (_, r2, rhs2))) =
                                 IR.eqRuntimeRep r1 r2
                                   && if idx == rowIdx
                                     then goCheckedBoundary r1 Nothing d1 eL1 eR1 rhs1 rhs2
                                     else goStrict d1 eL1 eR1 rhs1 rhs2
                            in all checkItem (zip [0 :: Int ..] (zip ds1 ds2))
                                 && goStrict d1 eL1 eR1 body1 body2
                    _ -> goStrict d' eL' eR' a' b'
                  goSpine d' eL' eR' a' b' = case (a', b') of
                    ( IR.CLam p1 r1 (IR.CLet x1 rX (IR.CApp (IR.CLam v rV (IR.CVar v')) (IR.CVar y)) body1)
                      , IR.CLam p2 r2 body2
                      )
                        | X.equalName v v'
                            && X.equalName y p1
                            && IR.eqRuntimeRep r1 r2
                            && IR.eqRuntimeRep r1 rV
                            && IR.eqRuntimeRep rX IR.RepPtr ->
                          goSpine
                            (d' + 1)
                            (Map.insert (X.nameId x1) d' (Map.insert (X.nameId p1) d' eL'))
                            (Map.insert (X.nameId p2) d' eR')
                            body1
                            body2
                    (IR.CLam p1 r1 body1, IR.CLam p2 r2 body2) | IR.eqRuntimeRep r1 r2 ->
                      goSpine
                        (d' + 1)
                        (Map.insert (X.nameId p1) d' eL')
                        (Map.insert (X.nameId p2) d' eR')
                        body1
                        body2
                    _ -> goBody d' eL' eR' a' b'
               in goSpine d eL eR (stripOuter a) b
            goStrict d eL eR a b = case (a, b) of
              (IR.CVar x, IR.CVar y) -> case (Map.lookup (X.nameId x) eL, Map.lookup (X.nameId y) eR) of
                (Just i, Just j) -> i == j
                (Nothing, Nothing) -> X.equalName x y
                _ -> False
              (IR.CInt x, IR.CInt y) -> x == y
              (IR.CBool x, IR.CBool y) -> x == y
              (IR.CString x, IR.CString y) -> H.unpack x == H.unpack y
              (IR.CDouble x, IR.CDouble y) -> x == y
              (IR.CPrim p, IR.CPrim q) -> Primitives.primitiveCode p == Primitives.primitiveCode q
              (IR.CCon c1, IR.CCon c2) -> H.unpack c1 == H.unpack c2
              (IR.CHole x, IR.CHole y) -> x == y
              (IR.CApp f1 x1, IR.CApp f2 x2) -> goStrict d eL eR f1 f2 && goStrict d eL eR x1 x2
              (IR.CLam x1 r1 b1, IR.CLam x2 r2 b2) ->
                IR.eqRuntimeRep r1 r2
                  && goStrict (d + 1) (Map.insert (X.nameId x1) d eL) (Map.insert (X.nameId x2) d eR) b1 b2
              (IR.CLet x1 r1 rhs1 b1, IR.CLet x2 r2 rhs2 b2) ->
                IR.eqRuntimeRep r1 r2
                  && goStrict d eL eR rhs1 rhs2
                  && goStrict (d + 1) (Map.insert (X.nameId x1) d eL) (Map.insert (X.nameId x2) d eR) b1 b2
              (IR.CLetRec ds1 b1, IR.CLetRec ds2 b2) ->
                length ds1 == length ds2
                  && let bindRec (d', eL', eR') ((n1, _, _), (n2, _, _)) =
                           (d' + 1, Map.insert (X.nameId n1) d' eL', Map.insert (X.nameId n2) d' eR')
                         (d1, eL1, eR1) = foldl bindRec (d, eL, eR) (zip ds1 ds2)
                      in all (\((_, r1, rhs1), (_, r2, rhs2)) -> IR.eqRuntimeRep r1 r2 && goStrict d1 eL1 eR1 rhs1 rhs2) (zip ds1 ds2)
                           && goStrict d1 eL1 eR1 b1 b2
              (IR.CCase s1 mb1 r1 as1, IR.CCase s2 mb2 r2 as2) ->
                IR.eqRuntimeRep r1 r2
                  && length as1 == length as2
                  && goStrict d eL eR s1 s2
                  && bindOpt d eL eR mb1 mb2 (\d' eL' eR' -> all (uncurry (goAlt d' eL' eR')) (zip as1 as2))
              _ -> False
            goTopGroup d eL eR a b = case (a, b) of
              (IR.CLet x1 r1 rhs1 b1, IR.CLet x2 r2 rhs2 b2) ->
                IR.eqRuntimeRep r1 r2
                  && (if Set.member (H.unpack (X.nameHint x1)) topSignedNames
                        then goCheckedBoundary r1 checkedLocalRow d eL eR rhs1 rhs2
                        else goStrict d eL eR rhs1 rhs2)
                  && goStrict (d + 1) (Map.insert (X.nameId x1) d eL) (Map.insert (X.nameId x2) d eR) b1 b2
              (IR.CLetRec ds1 b1, IR.CLetRec ds2 b2) ->
                length ds1 == length ds2
                  && let bindRec (d', eL', eR') ((n1, _, _), (n2, _, _)) =
                           (d' + 1, Map.insert (X.nameId n1) d' eL', Map.insert (X.nameId n2) d' eR')
                         (d1, eL1, eR1) = foldl bindRec (d, eL, eR) (zip ds1 ds2)
                         checkMember ((n1, r1, rhs1), (_, r2, rhs2)) =
                           IR.eqRuntimeRep r1 r2
                             && if Set.member (H.unpack (X.nameHint n1)) topSignedNames
                               then goCheckedBoundary r1 checkedLocalRow d1 eL1 eR1 rhs1 rhs2
                               else goStrict d1 eL1 eR1 rhs1 rhs2
                      in all checkMember (zip ds1 ds2)
                           && goStrict d1 eL1 eR1 b1 b2
              _ -> goStrict d eL eR a b
            goParams remParams d eL eR a b =
              if remParams <= (0 :: Int)
                then goTopGroup d eL eR a b
                else case (a, b) of
                  (IR.CLam x1 r1 b1, IR.CLam x2 r2 b2) ->
                    IR.eqRuntimeRep r1 r2
                      && goParams (remParams - 1) (d + 1) (Map.insert (X.nameId x1) d eL) (Map.insert (X.nameId x2) d eR) b1 b2
                  _ -> False
         in goParams paramCount (0 :: Int) Map.empty Map.empty left right
      verifyUnsigned label expectDirect ps expr = do
        let members = [(V.fromInt 49, ("uTarget", T.Nothing, expr))]
        (ext, low) <- checkedAt (label ++ " prepare") (Inference.prepareIndexedGroup ps ds members)
        let isDirect = case Inference.unsignedGroundIndexedIn T.Nothing ps members low of
              T.Right _ -> True
              T.Left _ -> False
        check ("3C-C unsigned direct " ++ label) expectDirect isDirect
        actual <- checkedAt (label ++ " actual") (Inference.compileOpenGroupIndexed "uTarget" ps ds members)
        reference <- checkedAt (label ++ " reference") (Inference.finishOpenGroup ext (map snd members) low)
        check ("3C-C unsigned export " ++ label) True
          (length (Open.bindings actual) == length (Open.bindings reference)
            && all (\((_, tA), (_, tR)) -> XT.alphaEq tA tR) (zip (Open.bindings actual) (Open.bindings reference)))
        unless (alphaEqCoreAt (length (Open.parameters reference)) Set.empty Nothing (X.erase (closeFragment reference)) (X.erase (closeFragment actual))) $
          fail ("3C-C unsigned erased Core mismatch " ++ label
            ++ "\nREF:\n" ++ H.unpack (Pretty.prettyTerm (Open.body reference))
            ++ "\nACT:\n" ++ H.unpack (Pretty.prettyTerm (Open.body actual)))
        _ <- checkedAt (label ++ " checkClosed") (Independent.checkClosed (Open.closedTerm actual))
        pure ()
      verifySignedUsing allowBoundary checkedLocalIdx label expectDirect ps members = do
        (ext, low) <- checkedAt (label ++ " prepare") (Inference.prepareIndexedGroup ps ds members)
        let isDirect = case Inference.groundIndexedIn T.Nothing ps members low of
              T.Right _ -> True
              T.Left _ -> False
            topSigned =
              if allowBoundary && expectDirect
                then Set.fromList [H.unpack n | (_, (n, T.Just _, _)) <- members]
                else Set.empty
            localIdx = if expectDirect then checkedLocalIdx else Nothing
        check ("3C-C signed direct " ++ label) expectDirect isDirect
        actual <- checkedAt (label ++ " actual") (Inference.compileOpenGroupIndexed "c3" ps ds members)
        reference <- checkedAt (label ++ " reference") (Inference.finishOpenGroup ext (map snd members) low)
        check ("3C-C signed export " ++ label) True
          (length (Open.bindings actual) == length (Open.bindings reference)
            && all (\((_, tA), (_, tR)) -> XT.alphaEq tA tR) (zip (Open.bindings actual) (Open.bindings reference)))
        unless (alphaEqCoreAt (length (Open.parameters reference)) topSigned localIdx (X.erase (closeFragment reference)) (X.erase (closeFragment actual))) $
          fail ("3C-C signed erased Core mismatch " ++ label
            ++ "\nREF:\n" ++ H.unpack (Pretty.prettyTerm (Open.body reference))
            ++ "\nACT:\n" ++ H.unpack (Pretty.prettyTerm (Open.body actual)))
        _ <- checkedAt (label ++ " checkClosed") (Independent.checkClosed (Open.closedTerm actual))
        pure ()
      verifySignedWith = verifySignedUsing True
      verifySigned = verifySignedWith Nothing
      verifyRec label expectDirect ps members = do
        (ext, low) <- checkedAt (label ++ " prepare") (Inference.prepareIndexedGroup ps ds members)
        let isDirect = case Inference.groundRecursiveDispatchIn (\_ fragment -> fragment) T.Nothing ps members low of
              T.Right _ -> True
              T.Left _ -> False
            -- Only explicitly signed top-level members (T.Just _) may peel
            -- their outer SChecked boundary; unsigned members (T.Nothing) and
            -- any inner bindings are compared strictly for Core/RuntimeRep parity.
            topSigned =
              if expectDirect
                then Set.fromList [H.unpack n | (_, (n, T.Just _, _)) <- members]
                else Set.empty
        check ("3C-C rec direct " ++ label) expectDirect isDirect
        actual <- checkedAt (label ++ " actual") (Inference.compileOpenGroupIndexed "c2" ps ds members)
        reference <- checkedAt (label ++ " reference") (Inference.finishOpenGroup ext (map snd members) low)
        check ("3C-C rec export " ++ label) True
          (length (Open.bindings actual) == length (Open.bindings reference)
            && all (\((_, tA), (_, tR)) -> XT.alphaEq tA tR) (zip (Open.bindings actual) (Open.bindings reference)))
        unless (alphaEqCoreAt (length (Open.parameters reference)) topSigned Nothing (X.erase (closeFragment reference)) (X.erase (closeFragment actual))) $
          fail ("3C-C rec erased Core mismatch " ++ label
            ++ "\nREF:\n" ++ H.unpack (Pretty.prettyTerm (Open.body reference))
            ++ "\nACT:\n" ++ H.unpack (Pretty.prettyTerm (Open.body actual)))
        _ <- checkedAt (label ++ " checkClosed") (Independent.checkClosed (Open.closedTerm actual))
        pure ()
  -- P2 comparator self-checks: inner shadowed binding sharing a top-level
  -- signed nameHint must NEVER peel identity coercions or ignore rep mismatches,
  -- and outer coercion lambda rep / directed let rep mismatches must fail.
  do
    let nTop1 = T.XName 1 "goSigned"
        nTop2 = T.XName 2 "goSigned"
        nIn1 = T.XName 3 "goSigned"
        nIn2 = T.XName 4 "goSigned"
        nC = T.XName 5 "coerce"
        nP1 = T.XName 6 "x"
        nP2 = T.XName 7 "x"
        nX1 = T.XName 8 "x"
        shadowRef =
          IR.CLet nTop1 IR.RepPtr
            (IR.CLet nIn1 IR.RepPtr (IR.CApp (IR.CLam nC IR.RepInt (IR.CVar nC)) (IR.CInt 1)) (IR.CVar nIn1))
            (IR.CCon "()")
        shadowAct =
          IR.CLet nTop2 IR.RepPtr
            (IR.CLet nIn2 IR.RepInt (IR.CInt 1) (IR.CVar nIn2))
            (IR.CCon "()")
        badOuterRepRef =
          IR.CLet nTop1 IR.RepPtr
            (IR.CApp (IR.CLam nC IR.RepInt (IR.CVar nC)) (IR.CInt 1))
            (IR.CCon "()")
        badOuterRepAct = IR.CLet nTop2 IR.RepPtr (IR.CInt 1) (IR.CCon "()")
        badLetRepRef =
          IR.CLet nTop1 IR.RepPtr
            (IR.CLam nP1 IR.RepInt (IR.CLet nX1 IR.RepInt (IR.CApp (IR.CLam nC IR.RepInt (IR.CVar nC)) (IR.CVar nP1)) (IR.CVar nX1)))
            (IR.CCon "()")
        badLetRepAct = IR.CLet nTop2 IR.RepPtr (IR.CLam nP2 IR.RepInt (IR.CVar nP2)) (IR.CCon "()")
    check "3C-C P2 alphaEqCoreAt rejects shadowed inner coercion/rep mismatch" False
      (alphaEqCoreAt 0 (Set.singleton "goSigned") Nothing shadowRef shadowAct)
    check "3C-C P2 alphaEqCoreAt rejects outer coercion lambda rep mismatch" False
      (alphaEqCoreAt 0 (Set.singleton "goSigned") Nothing badOuterRepRef badOuterRepAct)
    check "3C-C P2 alphaEqCoreAt rejects directed let rep mismatch" False
      (alphaEqCoreAt 0 (Set.singleton "goSigned") Nothing badLetRepRef badLetRepAct)
  -- C1: Universal rigid evidence inside single-use polymorphic local let with
  -- an outer rigid variable (tests GroundRigids collision-free XTyVar shift).
  let q name ty = T.SForall T.Flexible name T.SBottom ty
      checkBinder = T.Binder (V.fromInt 201) "check"
      bArg = T.Binder (V.fromInt 202) "b"
      wantBoxed = T.SWantedRefs "BoxedDict" [(T.InstanceEvidence, T.DeclRef instBuildSlot "instBuild")]
      wantEq = T.SWantedRefs "EqDict" [(T.InstanceEvidence, T.DeclRef instEqIntSlot "instEqInt")]
      c1Ty = q "r" (T.SArrow (T.STVar "r") (T.SArrow (sBuild sInt) (sPair (T.STVar "r") sInt)))
      c1Sig = T.SAnnotation [] c1Ty
      c1Body =
        T.SChecked c1Ty
          (lam "x" (lam "b0"
            (T.SLocalLet checkBinder
              (T.SLocalLambda bArg T.Nothing
                (T.SCase (T.SLocalUse bArg)
                  [ T.SAlternative (T.SConstructorPattern "MkBuild" [T.Nothing])
                      (app (app gUseBoxed wantBoxed) (T.SLocalUse bArg))
                  ]))
              (pair (var "x") (app (T.SLocalUse checkBinder) (var "b0"))))))
  verifySigned "c1-universal-single-use-rigid-offset" True c1Params
    [(V.fromInt 50, ("target", T.Just c1Sig, c1Body))]
  -- C1 signed non-universal local EqDict a: under SChecked, outer-wanted
  -- variables stay monomorphic at the outer checked boundary and resolve
  -- directly on the ground fast path with exact type & RuntimeRep parity.
  let c1EqDeclineTy = T.SArrow sInt sBool
      c1EqDeclineSig = T.SAnnotation [] c1EqDeclineTy
      c1EqDeclineBody =
        T.SChecked c1EqDeclineTy
          (lam "n"
            (T.SLocalLet checkBinder
              (T.SLocalLambda bArg T.Nothing (app (app gUseEq wantEq) (T.SLocalUse bArg)))
              (app (T.SLocalUse checkBinder) (var "n"))))
  verifySignedUsing False Nothing "c1-nonuniversal-eq-checked-direct" True c1Params
    [(V.fromInt 51, ("eqDecline", T.Just c1EqDeclineSig, c1EqDeclineBody))]
  -- C1 negative 2: genuinely unresolvable multi-use local EqDict a must fail identically.
  let c1BadTy = T.SArrow sInt (sPair sBool sBool)
      c1BadSig = T.SAnnotation [] c1BadTy
      c1BadBody =
        T.SChecked c1BadTy
          (lam "n"
            (T.SLocalLet checkBinder
              (T.SLocalLambda bArg T.Nothing (app (app gUseEq wantEq) (T.SLocalUse bArg)))
              (pair (app (T.SLocalUse checkBinder) (var "n")) (app (T.SLocalUse checkBinder) (T.SBoolLit True)))))
      c1BadMembers = [(V.fromInt 52, ("badEq", T.Just c1BadSig, c1BadBody))]
  (extC1Bad, lowC1Bad) <- checked (Inference.prepareIndexedGroup c1Params ds c1BadMembers)
  case ( Inference.groundIndexedIn T.Nothing c1Params c1BadMembers lowC1Bad
       , Inference.compileOpenGroupIndexed "badEq" c1Params ds c1BadMembers
       , Inference.finishOpenGroup extC1Bad (map snd c1BadMembers) lowC1Bad
       ) of
    (T.Left _, T.Left actualErr, T.Left refErr) ->
      check "3C-C C1 unresolvable local evidence preserves diagnostic" (H.unpack refErr) (H.unpack actualErr)
    _ -> fail "3C-C C1 unresolvable local evidence must fail identically"
  -- C2: Mixed signed + non-self-recursive unsigned SCC (monomorphic, closed
  -- cgBind-shaped scalar lambda regression, polymorphic, and annotation decline).
  let sSigned = V.fromInt 60
      sHelper = V.fromInt 61
      sConst = V.fromInt 62
      gSigned = T.SGlobal sSigned "goSigned"
      gHelper = T.SGlobal sHelper "goHelper"
      gConstS = T.SGlobal sConst "goConst"
      intToIntTy = T.SArrow sInt sInt
      intToInt = T.SAnnotation [] intToIntTy
      polyIdTy = q "a" (T.SArrow (T.STVar "a") (T.STVar "a"))
  verifyRec "c2-mixed-mono-helper" True []
    [ (sSigned, ("goSigned", T.Just intToInt, T.SChecked intToIntTy (lam "x" (ifExpr (eqInt (var "x") (T.SIntLit 0)) (T.SIntLit 7) (app gHelper (var "x"))))))
    , (sHelper, ("goHelper", T.Nothing, lam "x" (addInt (app gSigned (subInt (var "x") (T.SIntLit 1))) (T.SIntLit 1))))
    ]
  -- Closed monomorphic mixed singleton with inner lambda in cgBind (verifies
  -- locally scalar callbacks like optionalFrameCallback/normalForall stay on
  -- the direct path while ungeneralized scalar-lambda and SAnn coercion cases
  -- decline so unsigned RuntimeReps match Elaborate strictly).
  let cellIntTy = sCell sInt
      cellIntAnn = T.SAnnotation [] cellIntTy
      intToCellIntTy = T.SArrow sInt cellIntTy
      intToCellIntSig = T.SAnnotation [] intToCellIntTy
      cellBoolTy = sCell sBool
      intToCellBoolTy = T.SArrow sInt cellBoolTy
      intToCellBoolSig = T.SAnnotation [] intToCellBoolTy
      kAnnB = T.Binder (V.fromInt 229) "k"
  verifyRec "c2-mixed-mono-cgbind-scalar-lam" True cgBindParams
    [ (sSigned, ("goSigned", T.Just intToCellIntSig,
        T.SChecked intToCellIntTy
          (lam "x" (ifExpr (eqInt (var "x") (T.SIntLit 0)) (cell (T.SIntLit 0)) (app gHelper (var "x"))))))
    , (sHelper, ("goHelper", T.Nothing,
        lam "x" (app (app gCgBind (app gSigned (subInt (var "x") (T.SIntLit 1)))) (lam "v" (cell (addInt (var "v") (T.SIntLit 1)))))))
    ]
  verifyRec "c2-mixed-mono-cgbind-bool-if" True cgBindParams
    [ (sSigned, ("goSigned", T.Just intToCellBoolSig,
        T.SChecked intToCellBoolTy
          (lam "x" (ifExpr (eqInt (var "x") (T.SIntLit 0)) (cell (T.SBoolLit False)) (app gHelper (var "x"))))))
    , (sHelper, ("goHelper", T.Nothing,
        lam "x" (app (app gCgBind (app gSigned (subInt (var "x") (T.SIntLit 1)))) (lam "forwarded" (ifExpr (var "forwarded") (cell (T.SBoolLit True)) (cell (T.SBoolLit False)))))))
    ]
  verifyRec "c2-mixed-mono-cgbind-poly-lam-decline" False cgBindParams
    [ (sSigned, ("goSigned", T.Just intToCellIntSig,
        T.SChecked intToCellIntTy
          (lam "x" (ifExpr (eqInt (var "x") (T.SIntLit 0)) (cell (T.SIntLit 0)) (app gHelper (var "x"))))))
    , (sHelper, ("goHelper", T.Nothing,
        lam "x" (app (app gCgBind (app gSigned (subInt (var "x") (T.SIntLit 1)))) (lam "v" (cell (var "v"))))))
    ]
  verifyRec "c2-mixed-mono-sann-coercion-decline" False []
    [ (sSigned, ("goSigned", T.Just intToInt, T.SChecked intToIntTy (lam "x" (ifExpr (eqInt (var "x") (T.SIntLit 0)) (T.SIntLit 7) (app gHelper (var "x"))))))
    , (sHelper, ("goHelper", T.Nothing,
        lam "x" (T.SLocalLet kAnnB (T.SAnn (T.SIntLit 1) (T.SAnnotation [] sInt)) (addInt (app gSigned (subInt (var "x") (T.SIntLit 1))) (T.SLocalUse kAnnB)))))
    ]
  verifyRec "c2-mixed-mono-outer-scalar-lam-decline" False []
    [ (sSigned, ("goSigned", T.Just intToInt, T.SChecked intToIntTy (lam "x" (ifExpr (eqInt (var "x") (T.SIntLit 0)) (T.SIntLit 7) (app gHelper (var "x"))))))
    , (sHelper, ("goHelper", T.Nothing,
        lam "x" (app (lam "y" (app gSigned (var "x"))) (T.SIntLit 1))))
    ]
  let polySignedTy = T.SArrow sInt (sPair (sPair sInt (sPair sInt sInt)) (sPair sInt (sPair sBool sBool)))
      polySignedSig = T.SAnnotation [] polySignedTy
  verifyRec "c2-mixed-poly-helper" True []
    [ (sSigned, ("goSigned", T.Just polySignedSig,
        T.SChecked polySignedTy
          (lam "x"
            (ifExpr (eqInt (var "x") (T.SIntLit 0))
              (pair (pair (T.SIntLit 0) (pair (T.SIntLit 1) (T.SIntLit 2))) (pair (T.SIntLit 0) (pair (T.SBoolLit True) (T.SBoolLit False))))
              (pair (app (app gHelper (var "x")) (var "x")) (app (app gHelper (T.SBoolLit True)) (T.SBoolLit False)))))))
    , (sConst, ("goConst", T.Just intToInt,
        T.SChecked intToIntTy
          (lam "n"
            (ifExpr (eqInt (var "n") (T.SIntLit 0))
              (T.SIntLit 9)
              (T.SCase (app gSigned (subInt (var "n") (T.SIntLit 1)))
                [ T.SAlternative (T.SConstructorPattern "Pair" [T.Just "l", T.Nothing])
                    (T.SCase (var "l") [T.SAlternative (T.SConstructorPattern "Pair" [T.Just "k", T.Nothing]) (var "k")])
                ])))))
    , (sHelper, ("goHelper", T.Nothing, lam "a" (lam "b" (pair (app gConstS (T.SIntLit 0)) (pair (var "a") (var "b"))))))
    ]
  verifyRec "c2-mixed-poly-ann-decline" False []
    [ (sSigned, ("goSigned", T.Just intToInt, T.SChecked intToIntTy (lam "x" (ifExpr (eqInt (var "x") (T.SIntLit 0)) (T.SIntLit 7) (app gHelper (var "x"))))))
    , (sHelper, ("goHelper", T.Nothing,
        lam "x" (app (T.SAnn (lam "y" (var "y")) (T.SAnnotation [] polyIdTy)) (app gSigned (subInt (var "x") (T.SIntLit 1))))))
    ]
  -- Fix A: monomorphic local helper function inside unsigned polymorphic body
  -- anchors outer variables passed to rank-1 imports (cellOperands shape),
  -- while higher-rank unknown-consumer arguments inside monomorphic local
  -- helpers stay strictly isolated and decline.
  let prepB = T.Binder (V.fromInt 230) "prepare"
      availB = T.Binder (V.fromInt 231) "avail"
      hB = T.Binder (V.fromInt 232) "h"
      zB = T.Binder (V.fromInt 233) "z"
  verifyUnsigned "fixA-monomorphic-local-helper-anchors" True cgBindParams
    (lam "f" (lam "xs"
      (T.SLocalLet prepB
        (T.SLocalLambda availB T.Nothing
          (app (app gCgBind (app (var "f") (T.SLocalUse availB))) (lam "v" (cell (pair (var "v") (var "xs"))))))
        (app (T.SLocalUse prepB) (T.SIntLit 1)))))
  verifyUnsigned "fixA-unknown-consumer-id-inside-mono-let-declines" False cgBindParams
    (lam "f" (lam "x"
      (T.SLocalLet hB
        (T.SLocalLambda zB T.Nothing
          (pair (app (var "f") (lam "w" (var "w"))) (addInt (T.SLocalUse zB) (var "x"))))
        (T.SLocalUse hB))))
  verifyUnsigned "fixA-unknown-consumer-map-empty-inside-mono-let-declines" False cgBindParams
    (lam "f" (lam "x"
      (T.SLocalLet hB
        (T.SLocalLambda zB T.Nothing
          (pair (app (var "f") (app (app gMapCell (lam "w" (var "w"))) emptyCell)) (addInt (T.SLocalUse zB) (var "x"))))
        (T.SLocalUse hB))))
  verifyUnsigned "fixA-unknown-consumer-case-lam-inside-mono-let-declines" False cgBindParams
    (lam "f" (lam "x"
      (T.SLocalLet hB
        (T.SLocalLambda zB T.Nothing
          (pair
            (app (var "f") (lam "p" (T.SCase (var "p") [T.SAlternative (T.SConstructorPattern "Pair" [T.Just "a", T.Just "b"]) (var "a")])))
            (addInt (T.SLocalUse zB) (var "x"))))
        (app (T.SLocalUse hB) (T.SIntLit 1)))))
  verifyUnsigned "fixA-mono-eta-wrapper-on-empty-declines" False cgBindParams
    (lam "f"
      (T.SLocalLet hB
        (T.SLocalLambda zB T.Nothing (app (var "f") (T.SLocalUse zB)))
        (app (T.SLocalUse hB) emptyCell)))
  verifyUnsigned "fixA-mono-eta-wrapper-on-id-declines" False cgBindParams
    (lam "f"
      (T.SLocalLet hB
        (T.SLocalLambda zB T.Nothing (app (var "f") (T.SLocalUse zB)))
        (app (T.SLocalUse hB) (lam "w" (var "w")))))
  -- Fix B: Polymorphic multi-use mono-recursive GroundLetRec (addMany shape
  -- from Native.Lower.preparePrivateArgs) in signed & unsigned bodies, with
  -- universal rigid evidence, non-universal Eq decline, nested capture, and
  -- XInstantiationSpine self-call expansion.
  let addManyB = T.Binder (V.fromInt 240) "addMany"
      nArgB = T.Binder (V.fromInt 241) "n"
      xArgB = T.Binder (V.fromInt 242) "x"
      accArgB = T.Binder (V.fromInt 243) "acc"
      outerB = T.Binder (V.fromInt 244) "outer"
      yArgB = T.Binder (V.fromInt 245) "y"
      addManyRhs =
        T.SLocalLambda nArgB T.Nothing
          (T.SLocalLambda xArgB T.Nothing
            (T.SLocalLambda accArgB T.Nothing
              (ifExpr (eqInt (T.SLocalUse nArgB) (T.SIntLit 0))
                (T.SLocalUse accArgB)
                (app (app (app (T.SLocalUse addManyB) (subInt (T.SLocalUse nArgB) (T.SIntLit 1))) (T.SLocalUse xArgB)) (cell (T.SLocalUse xArgB))))))
      fixBSignedTy = T.SArrow sInt (sPair (sCell sInt) (sCell sBool))
      fixBSignedSig = T.SAnnotation [] fixBSignedTy
      fixBSignedBody =
        T.SChecked fixBSignedTy
          (lam "k"
            (T.SLocalRec [(addManyB, T.InferRecursive, addManyRhs)]
              (pair
                (app (app (app (T.SLocalUse addManyB) (var "k")) (T.SIntLit 1)) emptyCell)
                (app (app (app (T.SLocalUse addManyB) (var "k")) (T.SBoolLit True)) emptyCell))))
  verifySigned "fixB-poly-multi-use-letrec-signed" True []
    [(V.fromInt 75, ("prepArgs", T.Just fixBSignedSig, fixBSignedBody))]
  verifyUnsigned "fixB-poly-multi-use-letrec-unsigned" True []
    (lam "k" (lam "a" (lam "b"
      (T.SLocalRec [(addManyB, T.InferRecursive, addManyRhs)]
        (pair
          (app (app (app (T.SLocalUse addManyB) (var "k")) (var "a")) emptyCell)
          (app (app (app (T.SLocalUse addManyB) (var "k")) (var "b")) emptyCell))))))
  -- Fix B + C1: polymorphic GroundLetRec with universal rigid evidence:
  -- (a) inside CChecked (signed), Constraint.hs pins wantedRootGen = outer, so
  -- single-use succeeds directly while conflicting multi-use declines & preserves
  -- exact first-error diagnostic;
  -- (b) inside unsigned body with SWantedScope, Constraint.hs attaches wanted to
  -- the local rec's own gen, so multi-use generalizes cleanly on the direct path.
  let recEvB = T.Binder (V.fromInt 246) "recEv"
      wantBoxedScoped = T.SWantedScope "BoxedDict" (T.CandidateEnvironment (T.ModuleScope (V.fromInt 1)) [(T.InstanceEvidence, T.DeclRef instBuildSlot "instBuild")])
      mkRecEvRhs wantNode =
        T.SLocalLambda nArgB T.Nothing
          (T.SLocalLambda bArg T.Nothing
            (ifExpr (eqInt (T.SLocalUse nArgB) (T.SIntLit 0))
              (T.SCase (T.SLocalUse bArg)
                [ T.SAlternative (T.SConstructorPattern "MkBuild" [T.Nothing])
                    (app (app gUseBoxed wantNode) (T.SLocalUse bArg))
                ])
              (app (app (T.SLocalUse recEvB) (subInt (T.SLocalUse nArgB) (T.SIntLit 1))) (T.SLocalUse bArg))))
      recEvRhs = mkRecEvRhs wantBoxed
      recEvScopedRhs = mkRecEvRhs wantBoxedScoped
      fixBEvMultiTy = T.SArrow (sBuild sInt) (T.SArrow (sBuild sBool) (sPair sInt sInt))
      fixBEvMultiSig = T.SAnnotation [] fixBEvMultiTy
      fixBEvSingleTy = T.SArrow (sBuild sInt) sInt
      fixBEvSingleSig = T.SAnnotation [] fixBEvSingleTy
      fixBEvMultiMembers =
        [ ( V.fromInt 76
          , ( "recEvMulti"
            , T.Just fixBEvMultiSig
            , T.SChecked fixBEvMultiTy
                (lam "b1" (lam "b2"
                  (T.SLocalRec [(recEvB, T.InferRecursive, recEvScopedRhs)]
                    (pair (app (app (T.SLocalUse recEvB) (T.SIntLit 1)) (var "b1"))
                          (app (app (T.SLocalUse recEvB) (T.SIntLit 2)) (var "b2"))))))
            )
          )
        ]
  (extRecEvMulti, lowRecEvMulti) <- checkedAt "recEvMulti prepare" (Inference.prepareIndexedGroup c1Params ds fixBEvMultiMembers)
  case ( Inference.groundIndexedIn T.Nothing c1Params fixBEvMultiMembers lowRecEvMulti
       , Inference.compileOpenGroupIndexed "recEvMulti" c1Params ds fixBEvMultiMembers
       , Inference.finishOpenGroup extRecEvMulti (map snd fixBEvMultiMembers) lowRecEvMulti
       ) of
    (T.Left _, T.Left actualErr, T.Left refErr) ->
      check "3C-C signed multi-use rigid evidence letrec preserves diagnostic" (H.unpack refErr) (H.unpack actualErr)
    _ -> fail "3C-C signed multi-use rigid evidence letrec must decline and match finishOpenGroup"
  verifyUnsigned "fixB-poly-letrec-universal-scoped-evidence-multi-unsigned" True c1Params
    (lam "x"
      (T.SLocalRec [(recEvB, T.InferRecursive, recEvScopedRhs)]
        (pair (var "x")
          (pair (app (app (T.SLocalUse recEvB) (T.SIntLit 1)) (app (T.SConstructor "MkBuild") (T.SIntLit 7)))
                (app (app (T.SLocalUse recEvB) (T.SIntLit 2)) (app (T.SConstructor "MkBuild") (T.SBoolLit True)))))))
  verifySigned "fixB-poly-letrec-universal-evidence-single" True c1Params
    [ ( V.fromInt 77
      , ( "recEvSingle"
        , T.Just fixBEvSingleSig
        , T.SChecked fixBEvSingleTy
            (lam "b1"
              (T.SLocalRec [(recEvB, T.InferRecursive, recEvRhs)]
                (app (app (T.SLocalUse recEvB) (T.SIntLit 1)) (var "b1"))))
        )
      )
    ]
  -- Fix B signed non-universal local EqDict a: under SChecked, outer-wanted
  -- variables stay monomorphic at the outer checked boundary and resolve
  -- directly on the ground fast path with exact type & RuntimeRep parity.
  let recEqB = T.Binder (V.fromInt 247) "recEq"
      recEqRhs =
        T.SLocalLambda nArgB T.Nothing
          (T.SLocalLambda bArg T.Nothing
            (ifExpr (eqInt (T.SLocalUse nArgB) (T.SIntLit 0))
              (app (app gUseEq wantEq) (T.SLocalUse bArg))
              (app (app (T.SLocalUse recEqB) (subInt (T.SLocalUse nArgB) (T.SIntLit 1))) (T.SLocalUse bArg))))
  verifySignedUsing False Nothing "fixB-poly-letrec-nonuniversal-eq-checked-direct" True c1Params
    [ ( V.fromInt 78
      , ( "recEqDecline"
        , T.Just c1EqDeclineSig
        , T.SChecked c1EqDeclineTy
            (lam "n"
              (T.SLocalRec [(recEqB, T.InferRecursive, recEqRhs)]
                (app (app (T.SLocalUse recEqB) (T.SIntLit 1)) (var "n"))))
        )
      )
    ]
  -- Fix B nested capture: polymorphic GroundLetRec inside polymorphic GroundLet
  -- capturing the outer polymorphic variable.
  let nestedRecRhs =
        T.SLocalLambda nArgB T.Nothing
          (T.SLocalLambda xArgB T.Nothing
            (ifExpr (eqInt (T.SLocalUse nArgB) (T.SIntLit 0))
              (pair (T.SLocalUse yArgB) (T.SLocalUse xArgB))
              (app (app (T.SLocalUse addManyB) (subInt (T.SLocalUse nArgB) (T.SIntLit 1))) (T.SLocalUse xArgB))))
      nestedTy = T.SArrow sInt (sPair (sPair (sPair sInt sInt) (sPair sInt sBool)) (sPair (sPair sBool sInt) (sPair sBool sBool)))
      nestedSig = T.SAnnotation [] nestedTy
  verifySigned "fixB-nested-poly-letrec-captures-outer-poly" True []
    [ ( V.fromInt 79
      , ( "nestedRec"
        , T.Just nestedSig
        , T.SChecked nestedTy
            (lam "k"
              (T.SLocalLet outerB
                (T.SLocalLambda yArgB T.Nothing
                  (T.SLocalRec [(addManyB, T.InferRecursive, nestedRecRhs)]
                    (pair
                      (app (app (T.SLocalUse addManyB) (var "k")) (T.SIntLit 1))
                      (app (app (T.SLocalUse addManyB) (var "k")) (T.SBoolLit True)))))
                (pair (app (T.SLocalUse outerB) (T.SIntLit 2)) (app (T.SLocalUse outerB) (T.SBoolLit False)))))
        )
      )
    ]
  -- Fix B XInstantiationSpine expansion: polymorphic GroundLetRec self-call
  -- nested inside an XInstantiationSpine operand (2 nullary Int args to spinePair).
  let spineRecB = T.Binder (V.fromInt 248) "spineRec"
      spineRecRhs =
        T.SLocalLambda nArgB T.Nothing
          (T.SLocalLambda xArgB T.Nothing
            (ifExpr (eqInt (T.SLocalUse nArgB) (T.SIntLit 0))
              (T.SIntLit 0)
              (T.SCase (app (app gSpinePair (app (app (T.SLocalUse spineRecB) (subInt (T.SLocalUse nArgB) (T.SIntLit 1))) (T.SLocalUse xArgB))) (T.SIntLit 1))
                [ T.SAlternative (T.SConstructorPattern "Pair" [T.Just "l", T.Just "r"]) (addInt (var "l") (var "r")) ])))
      spineRecTy = T.SArrow sInt (sPair sInt sInt)
      spineRecSig = T.SAnnotation [] spineRecTy
  verifySigned "fixB-poly-letrec-instantiation-spine-expansion" True cgBindParams
    [ ( V.fromInt 80
      , ( "spineRecTest"
        , T.Just spineRecSig
        , T.SChecked spineRecTy
            (lam "k"
              (T.SLocalRec [(spineRecB, T.InferRecursive, spineRecRhs)]
                (pair
                  (app (app (T.SLocalUse spineRecB) (var "k")) (T.SIntLit 7))
                  (app (app (T.SLocalUse spineRecB) (var "k")) (T.SBoolLit True)))))
        )
      )
    ]
  -- C3: SLocalRec in signed body (mutual unsigned, closed monomorphic CheckRecursive,
  -- mixed InferRecursive+CheckRecursive, and polymorphic CheckRecursive decline).
  let evenB = T.Binder (V.fromInt 210) "even"
      oddB = T.Binder (V.fromInt 211) "odd"
      nB = T.Binder (V.fromInt 212) "n"
      mB = T.Binder (V.fromInt 213) "m"
      resB = T.Binder (V.fromInt 214) "result"
      stepB = T.Binder (V.fromInt 215) "step"
      idB = T.Binder (V.fromInt 216) "idFn"
      c3Mutual =
        T.SChecked intToIntTy
          (lam "x"
            (T.SLocalRec
              [ (evenB, T.InferRecursive, T.SLocalLambda nB T.Nothing
                  (ifExpr (eqInt (T.SLocalUse nB) (T.SIntLit 0)) (T.SIntLit 8) (app (T.SLocalUse oddB) (subInt (T.SLocalUse nB) (T.SIntLit 1)))))
              , (oddB, T.InferRecursive, T.SLocalLambda mB T.Nothing
                  (ifExpr (eqInt (T.SLocalUse mB) (T.SIntLit 0)) (T.SIntLit 9) (app (T.SLocalUse evenB) (subInt (T.SLocalUse mB) (T.SIntLit 1)))))
              ]
              (app (T.SLocalUse evenB) (var "x"))))
  verifySigned "c3-signed-local-rec-mutual" True []
    [(V.fromInt 70, ("paritySum", T.Just intToInt, c3Mutual))]
  let c3CheckedTy = T.SArrow sInt cellIntTy
      c3Checked =
        T.SChecked c3CheckedTy
          (lam "x"
            (T.SLocalRec
              [ (resB, T.CheckRecursive cellIntAnn,
                  T.SChecked cellIntTy
                    (ifExpr (eqInt (var "x") (T.SIntLit 0)) emptyCell
                      (T.SCase (T.SLocalUse resB)
                        [ T.SAlternative (T.SConstructorPattern "Empty" []) (cell (var "x"))
                        , T.SAlternative (T.SConstructorPattern "Cell" [T.Just "v"]) (cell (addInt (var "v") (T.SIntLit 1)))
                        ])))
              ]
              (T.SLocalUse resB)))
  verifySignedWith (Just 0) "c3-signed-local-rec-checked" True []
    [(V.fromInt 71, ("buildCell", T.Just (T.SAnnotation [] c3CheckedTy), c3Checked))]
  -- v15 P1-1: local CheckRecursive containing an explicit inner SAnn coercion
  -- or ungeneralized scalar lambda must decline to preserve exact RuntimeRep.
  let c3CheckedSAnnDecline =
        T.SChecked c3CheckedTy
          (lam "x"
            (T.SLocalRec
              [ (resB, T.CheckRecursive cellIntAnn,
                  T.SChecked cellIntTy
                    (ifExpr (eqInt (var "x") (T.SIntLit 0))
                      (T.SLocalLet kAnnB (T.SAnn (T.SIntLit 1) (T.SAnnotation [] sInt)) (cell (T.SLocalUse kAnnB)))
                      (T.SCase (T.SLocalUse resB)
                        [ T.SAlternative (T.SConstructorPattern "Empty" []) (cell (var "x"))
                        , T.SAlternative (T.SConstructorPattern "Cell" [T.Just "v"]) (cell (addInt (var "v") (T.SIntLit 1)))
                        ])))
              ]
              (T.SLocalUse resB)))
      c3CheckedInnerLamDecline =
        T.SChecked c3CheckedTy
          (lam "x"
            (T.SLocalRec
              [ (resB, T.CheckRecursive cellIntAnn,
                  T.SChecked cellIntTy
                    (ifExpr (eqInt (var "x") (T.SIntLit 0))
                      (app (lam "y" emptyCell) (T.SIntLit 1))
                      (T.SCase (T.SLocalUse resB)
                        [ T.SAlternative (T.SConstructorPattern "Empty" []) (cell (var "x"))
                        , T.SAlternative (T.SConstructorPattern "Cell" [T.Just "v"]) (cell (addInt (var "v") (T.SIntLit 1)))
                        ])))
              ]
              (T.SLocalUse resB)))
  verifySigned "c3-signed-local-rec-checked-sann-decline" False []
    [(V.fromInt 84, ("buildCellSAnn", T.Just (T.SAnnotation [] c3CheckedTy), c3CheckedSAnnDecline))]
  verifySigned "c3-signed-local-rec-checked-inner-lam-decline" False []
    [(V.fromInt 85, ("buildCellInnerLam", T.Just (T.SAnnotation [] c3CheckedTy), c3CheckedInnerLamDecline))]
  let c3CheckedScalarDecline =
        T.SChecked intToIntTy
          (lam "x"
            (T.SLocalRec
              [ (resB, T.CheckRecursive (T.SAnnotation [] sInt),
                  T.SChecked sInt
                    (ifExpr (eqInt (var "x") (T.SIntLit 0)) (T.SIntLit 1) (T.SLocalUse resB)))
              ]
              (T.SLocalUse resB)))
  verifySigned "c3-signed-local-rec-checked-scalar-decline" False []
    [(V.fromInt 87, ("buildScalarRec", T.Just intToInt, c3CheckedScalarDecline))]
  let c3MixedTy = T.SArrow sInt (sPair cellIntTy sInt)
      c3Mixed =
        T.SChecked c3MixedTy
          (lam "x"
            (T.SLocalRec
              [ (resB, T.CheckRecursive cellIntAnn,
                  T.SChecked cellIntTy
                    (ifExpr (eqInt (var "x") (T.SIntLit 0)) emptyCell (cell (app (T.SLocalUse stepB) (subInt (var "x") (T.SIntLit 1))))))
              , (stepB, T.InferRecursive, T.SLocalLambda nB T.Nothing
                  (ifExpr (eqInt (T.SLocalUse nB) (T.SIntLit 0)) (T.SIntLit 1)
                    (T.SCase (T.SLocalUse resB)
                      [ T.SAlternative (T.SConstructorPattern "Empty" []) (T.SIntLit 2)
                      , T.SAlternative (T.SConstructorPattern "Cell" [T.Just "v"]) (var "v")
                      ])))
              ]
              (pair (T.SLocalUse resB) (app (T.SLocalUse stepB) (var "x")))))
  verifySignedWith (Just 0) "c3-signed-local-rec-mixed" True []
    [(V.fromInt 72, ("mixedRec", T.Just (T.SAnnotation [] c3MixedTy), c3Mixed))]
  let c3PolyDecline =
        T.SChecked intToIntTy
          (lam "x"
            (T.SLocalRec
              [ (idB, T.CheckRecursive (T.SAnnotation [] polyIdTy), T.SChecked polyIdTy (lam "y" (var "y"))) ]
              (app (T.SLocalUse idB) (var "x"))))
  verifySigned "c3-signed-local-rec-poly-decline" False []
    [(V.fromInt 73, ("polyDecline", T.Just intToInt, c3PolyDecline))]
  -- C3 negative 2: mixed SLocalRec where an unsigned sub-component is
  -- independently polymorphic (u2 :: forall a. a -> a) and only called at Int by
  -- a later unsigned component u1 must decline so u2 keeps its polymorphic RepPtr.
  let u1B = T.Binder (V.fromInt 217) "u1"
      u2B = T.Binder (V.fromInt 218) "u2"
      yB = T.Binder (V.fromInt 219) "y"
      ignB = T.Binder (V.fromInt 220) "ign"
      c3SubPolyDecline =
        T.SChecked intToIntTy
          (lam "x"
            (T.SLocalRec
              [ (resB, T.CheckRecursive intToInt,
                  T.SChecked intToIntTy
                    (lam "k"
                      (ifExpr (eqInt (var "k") (T.SIntLit 0)) (T.SIntLit 0)
                        (app (T.SLocalUse u1B) (subInt (var "k") (T.SIntLit 1))))))
              , (u1B, T.InferRecursive,
                  T.SLocalLambda nB T.Nothing
                    (app (T.SLocalUse u2B) (T.SLocalUse nB)))
              , (u2B, T.InferRecursive,
                  T.SLocalLambda yB T.Nothing
                    (T.SLocalLet ignB (app (T.SLocalUse resB) (T.SIntLit 0)) (T.SLocalUse yB)))
              ]
              (app (T.SLocalUse resB) (var "x"))))
  verifySigned "c3-signed-local-rec-subpoly-decline" False []
    [(V.fromInt 74, ("subPolyDecline", T.Just intToInt, c3SubPolyDecline))]
  -- P1-1: local CheckRecursive and empty-quantifier SSignature under an
  -- unsigned outer binding must preserve the CChecked root so conflicting
  -- multi-use rigid evidence declines identically to finishOpenGroup.
  let hCheckB = T.Binder (V.fromInt 250) "hChecked"
      hPeerB = T.Binder (V.fromInt 251) "hPeer"
      verifyUnsignedError label ps expr = do
        let ms = [(V.fromInt 81, ("uErrTarget", T.Nothing, expr))]
        (extU, lowU) <- checkedAt (label ++ " prepare") (Inference.prepareIndexedGroup ps ds ms)
        case ( Inference.unsignedGroundIndexedIn T.Nothing ps ms lowU
             , Inference.compileOpenGroupIndexed "uErrTarget" ps ds ms
             , Inference.finishOpenGroup extU (map snd ms) lowU
             ) of
          (T.Left _, T.Left actualErr, T.Left refErr) ->
            check ("3C-C " ++ label ++ " preserves diagnostic") (H.unpack refErr) (H.unpack actualErr)
          _ -> fail ("3C-C " ++ label ++ " must decline and match finishOpenGroup")
  verifyUnsignedError "p1-1-unsigned-top-local-rec-checked-multi-ev" c1Params
    (T.SLocalRec
      [ ( hCheckB
        , T.CheckRecursive fixBEvMultiSig
        , T.SChecked fixBEvMultiTy
            (lam "b1" (lam "b2"
              (T.SLocalRec [(recEvB, T.InferRecursive, recEvScopedRhs)]
                (ifExpr (T.SBoolLit True)
                  (pair (app (app (T.SLocalUse recEvB) (T.SIntLit 1)) (var "b1"))
                        (app (app (T.SLocalUse recEvB) (T.SIntLit 2)) (var "b2")))
                  (app (app (T.SLocalUse hCheckB) (var "b1")) (var "b2"))))))
        )
      ]
      (T.SLocalUse hCheckB))
  verifyUnsignedError "p1-1-unsigned-top-local-rec-mixed-checked-multi-ev" c1Params
    (T.SLocalRec
      [ ( hPeerB
        , T.InferRecursive
        , T.SLocalLambda nArgB T.Nothing
            (ifExpr (eqInt (T.SLocalUse nArgB) (T.SIntLit 0))
              (T.SIntLit 1)
              (T.SCase (app (app (T.SLocalUse hCheckB) (app (T.SConstructor "MkBuild") (T.SIntLit 1))) (app (T.SConstructor "MkBuild") (T.SBoolLit True)))
                [T.SAlternative (T.SConstructorPattern "Pair" [T.Just "a", T.Nothing]) (var "a")]))
        )
      , ( hCheckB
        , T.CheckRecursive fixBEvMultiSig
        , T.SChecked fixBEvMultiTy
            (lam "b1" (lam "b2"
              (T.SLocalRec [(recEvB, T.InferRecursive, recEvScopedRhs)]
                (ifExpr (eqInt (app (T.SLocalUse hPeerB) (T.SIntLit 0)) (T.SIntLit 1))
                  (pair (app (app (T.SLocalUse recEvB) (T.SIntLit 1)) (var "b1"))
                        (app (app (T.SLocalUse recEvB) (T.SIntLit 2)) (var "b2")))
                  (app (app (T.SLocalUse hCheckB) (var "b1")) (var "b2"))))))
        )
      ]
      (T.SLocalUse hCheckB))
  verifyUnsignedError "p1-1-unsigned-top-signature-checked-multi-ev" c1Params
    (T.SSignature
      (lam "b1" (lam "b2"
        (T.SLocalRec [(recEvB, T.InferRecursive, recEvScopedRhs)]
          (pair (app (app (T.SLocalUse recEvB) (T.SIntLit 1)) (var "b1"))
                (app (app (T.SLocalUse recEvB) (T.SIntLit 2)) (var "b2"))))))
      fixBEvMultiSig)
  -- P1-3: deep left-nested XApp operand inside XInstantiationSpine (exercises
  -- iterative groundPlainSpineOperand in sealGroundSpine & instantiateLocalSelf)
  -- and deep nested GroundAbstract/GroundLetRec exit-frame groundTermFreeVars.
  let deepAddChain k acc =
        if k <= (0 :: Int)
          then acc
          else deepAddChain (k - 1) (addInt acc (T.SIntLit 1))
      deepSpineRecB = T.Binder (V.fromInt 252) "deepSpineRec"
      deepSpineRhs =
        T.SLocalLambda nArgB T.Nothing
          (T.SLocalLambda xArgB T.Nothing
            (ifExpr (eqInt (T.SLocalUse nArgB) (T.SIntLit 0))
              (T.SIntLit 0)
              (T.SCase
                (app (app gSpinePair (deepAddChain 256 (app (app (T.SLocalUse deepSpineRecB) (subInt (T.SLocalUse nArgB) (T.SIntLit 1))) (T.SLocalUse xArgB)))) (T.SIntLit 1))
                [ T.SAlternative (T.SConstructorPattern "Pair" [T.Just "l", T.Just "r"]) (addInt (var "l") (var "r")) ])))
  verifySigned "p1-3-deep-spine-operand-plain" True cgBindParams
    [ ( V.fromInt 82
      , ( "deepSpineTest"
        , T.Just spineRecSig
        , T.SChecked spineRecTy
            (lam "k"
              (T.SLocalRec [(deepSpineRecB, T.InferRecursive, deepSpineRhs)]
                (pair
                  (app (app (T.SLocalUse deepSpineRecB) (var "k")) (T.SIntLit 7))
                  (app (app (T.SLocalUse deepSpineRecB) (var "k")) (T.SBoolLit True)))))
        )
      )
    ]
  do
    let st0 = Inference.GroundState 5000 IntMap.empty IntMap.empty 0
        leafVar = Inference.GroundTypeUse (Inference.GroundLiteral (T.XIntTerm 0)) (Inference.GroundVar 0)
        nestFv k inner =
          if k <= (0 :: Int)
            then inner
            else
              let slot = fromIntegral (k + 10)
                  bodyTerm =
                    if even k
                      then Inference.GroundAbstract [(slot, T.Star)] (Inference.GroundApplication inner (Inference.GroundTypeUse (Inference.GroundLiteral (T.XIntTerm 1)) (Inference.GroundVar slot)))
                      else Inference.GroundLetRec (T.XName slot "r") False [(slot, T.Star)] (Inference.GroundVar slot) inner (Inference.GroundLiteral (T.XIntTerm 2))
               in seq bodyTerm (nestFv (k - 1) bodyTerm)
        deepTerm = nestFv (2048 :: Int) leafVar
        fv = Inference.groundTermFreeVars st0 IntSet.empty deepTerm
        expectFvErr label expected term = do
          res <- try (evaluate (IntSet.null (Inference.groundTermFreeVars st0 IntSet.empty term))) :: IO (Either ErrorCall Bool)
          case res of
            Left err -> check label True (expected `isInfixOf` displayException err)
            Right _ -> fail (label ++ ": expected error " ++ expected)
    check "3C-C P1-3 deep nested GroundAbstract/GroundLetRec groundTermFreeVars" [0] (IntSet.toList fv)
    -- v15/v16 P1-2: FreeVarsExit preserves exact lazy evaluation order (rhs -> ty -> slot -> body)
    -- including mid-RHS accumulator demand and outer seed before nested GroundAbstract/GroundLetRec.
    expectFvErr "3C-C v15 P1-2 GroundAbstract rhs before slots" "rhs"
      (Inference.GroundAbstract [(error "slot", T.Star)] (error "rhs"))
    expectFvErr "3C-C v15 P1-2 GroundLetRec rhs before ty/slots" "rhs"
      (Inference.GroundLetRec (T.XName 1 "r") False [(error "slot", T.Star)] (error "ty") (error "rhs") (error "body"))
    expectFvErr "3C-C v15 P1-2 GroundLetRec ty before slots/body" "ty"
      (Inference.GroundLetRec (T.XName 1 "r") False [(error "slot", T.Star)] (error "ty") (Inference.GroundLiteral (T.XIntTerm 0)) (error "body"))
    expectFvErr "3C-C v15 P1-2 GroundLetRec slots before body" "slot"
      (Inference.GroundLetRec (T.XName 1 "r") False [(error "slot", T.Star)] (Inference.GroundVar 7) (Inference.GroundLiteral (T.XIntTerm 0)) (error "body"))
    expectFvErr "3C-C v16 P1-2 letrec seed before inner operand" "ty"
      (Inference.GroundLetRec (T.XName 1 "r") False [(7, T.Star)]
        (error "ty")
        (Inference.GroundTypeUse (error "inner") (Inference.GroundVar 0))
        (Inference.GroundLiteral (T.XIntTerm 0)))
    expectFvErr "3C-C v16 P1-2 outer seed before nested GroundAbstract rhs" "ty"
      (Inference.GroundLetRec (T.XName 1 "r") False [(7, T.Star)]
        (error "ty")
        (Inference.GroundAbstract [(error "slot2", T.Star)] (error "rhs2"))
        (Inference.GroundLiteral (T.XIntTerm 0)))
    expectFvErr "3C-C v16 P1-2 outer seed before nested GroundLetRec rhs" "ty"
      (Inference.GroundLetRec (T.XName 1 "r") False [(7, T.Star)]
        (error "ty")
        (Inference.GroundLetRec (T.XName 2 "r2") False [(8, T.Star)] (error "ty2") (error "rhs2") (error "body2"))
        (Inference.GroundLiteral (T.XIntTerm 0)))
  -- v15 P2: nested result-quantifier import (∀a. Cell a -> ∀b. (a -> Cell b) -> Cell b)
  -- covering groundImportedApplication's inChecked vs not-inChecked branches.
  let nestedBindSlot = V.fromInt 46
      gNestedBind = T.SGlobal nestedBindSlot "nestedBind"
      nbA = T.XTyVar 0
      nbB = T.XTyVar 1
      nestedBindScheme =
        T.XForall nbA T.XBot
          (T.XArrow (T.XCon "Cell" [T.XVar nbA])
            (T.XForall nbB T.XBot
              (T.XArrow (T.XArrow (T.XVar nbA) (T.XCon "Cell" [T.XVar nbB]))
                (T.XCon "Cell" [T.XVar nbB]))))
      nestedBindParams = [(nestedBindSlot, "nestedBind", nestedBindScheme)]
  verifyRec "p2-nested-bind-unsigned-mono-scalar-cb" True nestedBindParams
    [ (sSigned, ("goSigned", T.Just intToCellIntSig,
        T.SChecked intToCellIntTy
          (lam "x" (ifExpr (eqInt (var "x") (T.SIntLit 0)) (cell (T.SIntLit 0)) (app gHelper (var "x"))))))
    , (sHelper, ("goHelper", T.Nothing,
        lam "x" (app (app gNestedBind (app gSigned (subInt (var "x") (T.SIntLit 1)))) (lam "v" (cell (addInt (var "v") (T.SIntLit 1)))))))
    ]
  verifyRec "p2-nested-bind-unsigned-mono-poly-cb-decline" False nestedBindParams
    [ (sSigned, ("goSigned", T.Just intToCellIntSig,
        T.SChecked intToCellIntTy
          (lam "x" (ifExpr (eqInt (var "x") (T.SIntLit 0)) (cell (T.SIntLit 0)) (app gHelper (var "x"))))))
    , (sHelper, ("goHelper", T.Nothing,
        lam "x" (app (app gNestedBind (app gSigned (subInt (var "x") (T.SIntLit 1)))) (lam "v" (cell (var "v"))))))
    ]
  verifyUnsigned "p2-nested-bind-unsigned-poly-scalar-cb" True nestedBindParams
    (lam "x" (app (app gNestedBind (cell (T.SIntLit 1))) (lam "v" (cell (pair (addInt (var "v") (T.SIntLit 1)) (var "x"))))))
  verifyUnsigned "p2-nested-bind-unsigned-poly-unconstrained-cb-decline" False nestedBindParams
    (lam "x" (app (app gNestedBind (cell (T.SIntLit 1))) (lam "v" (cell (pair (var "v") (var "x"))))))
  verifySigned "p2-nested-bind-signed-scalar-cb" True nestedBindParams
    [ (V.fromInt 86, ("signedNestedBind", T.Just intToCellIntSig,
        T.SChecked intToCellIntTy
          (lam "x" (app (app gNestedBind (cell (var "x"))) (lam "v" (cell (addInt (var "v") (T.SIntLit 1))))))))
    ]
  -- P2: polymorphic GroundLetRec whose RHS contains a nested polymorphic
  -- GroundLet (XTypeAbs) calling the enclosing recursive binder; confirms
  -- inner XTypeAbs binders are strictly disjoint from outer GroundLetRec prefix.
  let innerPolyB = T.Binder (V.fromInt 253) "innerPoly"
      zInnerB = T.Binder (V.fromInt 254) "z"
      nestedTypeAbsRecB = T.Binder (V.fromInt 255) "nestedTA"
      nestedTypeAbsRhs =
        T.SLocalLambda nArgB T.Nothing
          (T.SLocalLambda xArgB T.Nothing
            (ifExpr (eqInt (T.SLocalUse nArgB) (T.SIntLit 0))
              (pair (T.SIntLit 1) (T.SBoolLit True))
              (T.SLocalLet innerPolyB
                (T.SLocalLambda zInnerB T.Nothing
                  (T.SCase (app (app (T.SLocalUse nestedTypeAbsRecB) (subInt (T.SLocalUse nArgB) (T.SIntLit 1))) (T.SLocalUse xArgB))
                    [T.SAlternative (T.SConstructorPattern "Pair" [T.Just "a", T.Nothing]) (pair (var "a") (T.SLocalUse zInnerB))]))
                (T.SCase (app (T.SLocalUse innerPolyB) (T.SIntLit 5))
                  [T.SAlternative (T.SConstructorPattern "Pair" [T.Just "p", T.Nothing])
                    (T.SCase (app (T.SLocalUse innerPolyB) (T.SBoolLit False))
                      [T.SAlternative (T.SConstructorPattern "Pair" [T.Nothing, T.Just "q"]) (pair (var "p") (var "q"))])]))))
      nestedTypeAbsTy = T.SArrow sInt (sPair (sPair sInt sBool) (sPair sInt sBool))
      nestedTypeAbsSig = T.SAnnotation [] nestedTypeAbsTy
      nestedTypeAbsMembers =
        [ ( V.fromInt 83
          , ( "nestedTypeAbsTest"
            , T.Just nestedTypeAbsSig
            , T.SChecked nestedTypeAbsTy
                (lam "k"
                  (T.SLocalRec [(nestedTypeAbsRecB, T.InferRecursive, nestedTypeAbsRhs)]
                    (pair
                      (app (app (T.SLocalUse nestedTypeAbsRecB) (var "k")) (T.SIntLit 7))
                      (app (app (T.SLocalUse nestedTypeAbsRecB) (var "k")) (T.SBoolLit True)))))
            )
          )
        ]
  verifySigned "p2-poly-letrec-nested-xtypeabs-freshness" True [] nestedTypeAbsMembers
  do
    fragP2 <- checkedAt "p2 compile" (Inference.compileOpenGroupIndexed "p2" [] ds nestedTypeAbsMembers)
    let collectTypeAbsVars term = case term of
          T.XTypeAbs v _ b -> XT.tyVarId v : collectTypeAbsVars b
          T.XAbs _ _ b -> collectTypeAbsVars b
          T.XApp f a -> collectTypeAbsVars f ++ collectTypeAbsVars a
          T.XTypeApp b _ -> collectTypeAbsVars b
          T.XInstantiationSpine _ rows -> concatMap (\(_, _, o) -> collectTypeAbsVars o) rows
          T.XLet _ r b -> collectTypeAbsVars r ++ collectTypeAbsVars b
          T.XLetRec rs b -> concatMap (\(_, _, r) -> collectTypeAbsVars r) rs ++ collectTypeAbsVars b
          T.XCase s _ as -> collectTypeAbsVars s ++ concatMap (\(T.XAlternative _ b) -> collectTypeAbsVars b) as
          T.XWithData _ b -> collectTypeAbsVars b
          _ -> []
        findLetRecRhs term = case term of
          T.XLetRec ((_, _, rhs) : _) _ -> Just rhs
          T.XLet _ r b -> case findLetRecRhs r of Just x -> Just x; Nothing -> findLetRecRhs b
          T.XAbs _ _ b -> findLetRecRhs b
          T.XTypeAbs _ _ b -> findLetRecRhs b
          _ -> Nothing
    case findLetRecRhs (Open.body fragP2) of
      Just (T.XTypeAbs outerV _ innerBody) -> do
        let innerVs = collectTypeAbsVars innerBody
        check "3C-C P2 nested XTypeAbs exists inside GroundLetRec RHS" True (not (null innerVs))
        check "3C-C P2 nested XTypeAbs binder disjoint from outer proof" True (all (/= XT.tyVarId outerV) innerVs)
      _ -> fail "3C-C P2 expected outer XTypeAbs on polymorphic GroundLetRec RHS"

-- Exercise both file drivers with the same indexed class plan and a cold
-- in-memory query graph. Duplicating p15 through the canonical lowering
-- would demand 32,768 root dictionaries for one ground occurrence.
localTrialChecks :: IO ()
localTrialChecks = do
  let right (T.Left err) = fail (H.unpack err)
      right (T.Right value) = pure value
      primitive = T.SourceModule "<MLF.Primitive>" (T.Just "MLF.Primitive") T.Nothing [] [] [] [] [] T.Nothing T.SharedHaskellV1 T.emptySourceFrontendDecls
      name = Artifact.definitionName "trial" (Modules.Entity "Example" "hot" Modules.Value)
      build rhs = do
        source <- right (Parser.parseModule "Example.hs" (H.literal (unlines
          [ "-- mlf:syntax shared-haskell-v1"
          , "{-# LANGUAGE NoImplicitPrelude, NoMonomorphismRestriction, RankNTypes, KindSignatures, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedStrings #-}"
          , "module Example where"
          , "import MLF.Primitive"
          , "class Score a where { score :: a -> Int }"
          , "instance Score Bool where { score _ = 1 }"
          , "hot = " ++ rhs
          ])))
        right (Crate.prepareFileCrate (\_ _ _ _ plan _ _ -> plan)
          (Crate.CrateSpec "trial" "" T.NoImplicitPrelude [] [] "" "") [] [primitive, source])
      cold = CrateGraph.compileFileQueries Q.beginMemory False "trial" "cold" [] M.empty
      direct = CrateGraph.compileFileDirectWithFiles CrateGraph.noMemberFile "trial" [] M.empty
      twice i = let p = "p" ++ show (i - 1) in "let p" ++ show i ++ " = addInt " ++ p ++ " " ++ p ++ " in "
      hot = "let { ident :: forall a. a -> a; ident z = z } in let p0 = score True in "
        ++ concatMap twice [1..15 :: Int] ++ "addInt (ident 0) p15"
      trial plan contracts = do
        (_, start) <- right (Source.protectedQueryPlanReading D.fileDeclarationOccurrences plan M.empty)
        (_, steps) <- right (start M.empty)
        let scope = Source.checkedScope contracts
        [(owners, prepare)] <- pure [(ids, step) | (ids, step) <- steps, map (H.unpack . Source.declName scope) ids == [H.unpack name]]
        prior <- right (Source.installContracts scope (M.delete Prim.compareString name (Source.checkedNamed contracts)))
        candidate <- right (prepare (Source.LocalEvidenceChecked prior))
        (slots, group) <- right (Source.slotPreparedWith (D.fileLastValueOccurrences False) prior owners candidate)
        T.Just _ <- pure (Source.groupAuthority group)
        members <- right (Source.indexedMembers slots group)
        let ds = Source.planData plan
            ps = Source.expectedParameters slots group
            bind = Surface.bindIndexedMembersWith (D.occurrenceGlobalIds D.fileLastDeclarationOccurrences)
        env <- right (Open.environment ds)
        _ <- right (Inference.compileFileGroupWithNewtypes S.empty False env bind name ps ds members)
        let expected = "Dict_" ++ H.unpack (Artifact.definitionName "trial" (Modules.Entity "Example" "Score" Modules.Class))
            retained q = check "trial keeps the canonical requested class" ([expected],False)
              (map H.unpack (S.toList (Evidence.classQueryNames q)), Evidence.classQueryWildcard q)
            observed = Inference.compileLocalFileTrialWithDepsObserving T.NoFunDeps S.empty env bind name ps ds members
            ordinary = Inference.compileFileGroupWithDepsObserving T.NoFunDeps S.empty False env bind name ps ds members
        (fallback,summary) <- right ordinary
        original <- right (Inference.compileFileGroupWithDeps T.NoFunDeps S.empty False env bind name ps ds members)
        check "ordinary fragment unchanged" (H.unpack (Open.fingerprint original)) (H.unpack (Open.fingerprint fallback))
        retained summary
        case (Inference.compileLocalFileTrialWithDeps T.NoFunDeps S.empty env bind name ps ds members,observed) of
          (T.Left old,T.Left new) -> do
            check "rejected trial diagnostic" (H.unpack old) (H.unpack new)
            let rejected = Inference.summarizeGroupClassQueries T.NoFunDeps ps members
            retained rejected
            retained (Evidence.mergeClassQueries rejected summary)
          (T.Right old,T.Right (new,accepted)) -> do
            check "accepted trial fragment" (H.unpack (Open.fingerprint old)) (H.unpack (Open.fingerprint new))
            retained accepted
          _ -> fail "class observation changed trial selection"
        (_, lowered) <- right (Inference.prepareIndexedGroupInWithNewtypes S.empty (T.Just env) bind ps ds members)
        pure (Inference.unsignedGroundIndexedWith True (T.Just env) ps members lowered,
              Inference.compileLocalFileTrialWithNewtypes S.empty env bind name ps ds members)
  plan <- build hot
  state <- cold plan >>= right
  let (_, report, indexed, _) = CrateGraph.checkedResult state
  check "hot cold inference" True (CQ.inferredCount report > 0 && CQ.reusedCount report == 0)
  CrateGraph.DirectResult _ plain _ _ <- direct plan >>= right
  forM_ [indexed, plain] $ \contracts -> do
    slot <- right (Source.requireDecl (Source.checkedScope contracts) name)
    Source.SourceContract ty classes _ <- right (Source.checkedBinding contracts slot)
    check "hot result" True (XT.alphaEq ty (T.XCon "Int" []))
    check "hot residual constraints" [] (map H.unpack classes)
  (_, hotResult) <- trial plan indexed
  local <- right hotResult
  check "hot ground local trial" True (case Open.bindings local of
    [(_, ty)] -> XT.alphaEq ty (T.XCon "Int" [])
    _ -> False)
  let openRhs = "\\x -> let p0 = score True in addInt p0 p0"
  open <- build openRhs
  openState <- cold open >>= right
  let (_, _, openContracts, _) = CrateGraph.checkedResult openState
  (decision, result) <- trial open openContracts
  case decision of
    T.Right T.Nothing -> pure ()
    T.Right (T.Just _) -> fail "open root specialized"
    T.Left err -> fail ("open root did not reach the typed decline: " ++ H.unpack err)
  case result of
    T.Left e -> check "open argument with local score" "non-ground local evidence" (H.unpack e)
    T.Right _ -> fail "accepted open local trial"
  let score = Artifact.definitionName "trial" (Modules.Entity "Example" "Score" Modules.Class)
      missing = "Resolution: Example.hs:9:9: no instance or given constraint for Dict_"
        ++ H.unpack score ++ " Int; ambiguous uses need a type annotation"
      mismatch = "Inference: Example.hs:7:15: type constructor mismatch: Bool versus Int"
      expectError expected (T.Left msg) = check "canonical first error" expected (H.unpack msg)
      expectError _ (T.Right _) = fail "invalid class program accepted"
  forced <- build (openRhs ++ "\nforce :: Bool -> Bool\nforce = hot")
  let forceError = "Inference: Example.hs:9:9: type constructor mismatch: Int versus Bool"
  cold forced >>= expectError forceError
  direct forced >>= expectError forceError
  forM_ [ ("let p = score (1 :: Int) in addInt p p", missing)
        , ("let p = score True in if True then p else False", mismatch)
        ] $ \(rhs, expected) -> do
    bad <- build (rhs ++ "\nforce :: Int\nforce = hot")
    cold bad >>= expectError expected
    direct bad >>= expectError expected
  -- Keep the input shallow and force every slot and lambda in the result.
  let klass = T.SClassDecl "C" [("a", T.Star)] [] [("method", T.SArrow (T.STVar "a") (T.STVar "a"))]
      tree 0 = T.SVar "method"
      tree n = let half = tree (n - 1) in T.SApp half half
      lower = Classes.withClassScopes M.empty [] (D.NamedScopes (M.singleton "wide" I.empty)) []
        (T.SClassProgram [] [klass] [] (T.SConstructor "()")) $ \inv ->
          Classes.lowerUnsignedSourceRoot inv M.empty "wide" (tree (15 :: Int))
      prefix (T.SLam binder T.Nothing rest) = H.unpack binder : prefix rest
      prefix _ = []
  Classes.SourceRootLowering lowered labels _ _ <- right lower
  let names = [H.unpack b | (b, _, _) <- labels]
  check "deep root width" 32768 (length names)
  check "deep root distinct binders" 32768 (Set.size (Set.fromList names))
  check "deep root labels match lambda order" True (prefix lowered == names)
  -- Exercise the mapper separately. The real label lookup consumes no
  -- fresh names, so matching labels alone cannot detect reversed effects.
  let infos = M.singleton "C" (Classes.Info klass "Dict_C" "MkDict_C" [] [])
      allocate (binder, cls) =
        Fresh.freshBind (Fresh.freshLift (Classes.lookupInfo infos cls)) $ \_ ->
          Fresh.freshName binder
      run mapper xs = case Fresh.runFreshState (mapper allocate xs) 7 (Fresh.reservedNames ["a7"]) of
        T.Left err -> Left (H.unpack err)
        T.Right (labels, count, used) -> Right (map H.unpack labels, count, map H.unpack (S.toList used))
      valid = [("a", "C"), ("b", "C"), ("c", "C")]
      invalid = [("a", "C"), ("b", "Missing"), ("c", "Later")]
  check "fresh order and reservations" (Right (["a8", "b9", "c10"], 11, ["a7", "a8", "b9", "c10"]))
    (run Classes.mapFreshStrict valid)
  check "fresh sequence matches mapM" (run Std.mapM valid) (run Classes.mapFreshStrict valid)
  check "first missing class" (Left "unknown class: Missing") (run Classes.mapFreshStrict invalid)
  check "fresh failure matches mapM" (run Std.mapM invalid) (run Classes.mapFreshStrict invalid)
  check "failed lookup leaves tail unevaluated" (Left "unknown class: Missing")
    (run Classes.mapFreshStrict (take 2 invalid ++ [error "visited a slot after failure"]))

wave3GroundChecks :: IO ()
wave3GroundChecks = do
  let checkedAt ctx (T.Right x) = pure x
      checkedAt ctx (T.Left err) = fail (ctx ++ ": " ++ H.unpack err)
      ds =
        [ T.DataDecl "Cell" ["a"]
            [ T.ConstructorDecl "Cell" [T.Parameter "a"]
            , T.ConstructorDecl "Empty" []
            ]
        , T.DataDecl "Pair" ["a", "b"]
            [ T.ConstructorDecl "Pair" [T.Parameter "a", T.Parameter "b"] ]
        , T.DataDecl "Build" ["s"]
            [ T.ConstructorDecl "MkBuild" [T.Parameter "s"] ]
        , T.DataDecl "BoxedDict" ["m"]
            [ T.ConstructorDecl "MkBoxedDict" [] ]
        , T.DataDecl "EqDict" ["a"]
            [ T.ConstructorDecl "MkEqDict" [] ]
        , T.DataDeclK "HK" [("f", T.KArrow T.Star T.Star)]
            [ T.ConstructorDecl "MkHK" [T.Application (T.Parameter "f") (T.Applied "Int" [])]
            , T.ConstructorDecl "EmptyHK" []
            ]
        ]
      a0 = T.XTyVar 0
      a1 = T.XTyVar 1
      a2 = T.XTyVar 2
      v0 = T.XVar a0
      v1 = T.XVar a1
      v2 = T.XVar a2
      xInt = T.XCon "Int" []
      xBool = T.XCon "Bool" []
      xCell t = T.XCon "Cell" [t]
      xPair a b = T.XCon "Pair" [a, b]
      xBuild t = T.XCon "Build" [t]
      xBoxed t = T.XCon "BoxedDict" [t]
      xEq t = T.XCon "EqDict" [t]
      xHK f = T.XCon "HK" [f]
      sInt = T.SCon "Int" []
      sBool = T.SCon "Bool" []
      sCell t = T.SCon "Cell" [t]
      sPair a b = T.SCon "Pair" [a, b]
      sBuild t = T.SCon "Build" [t]
      instBuildSlot = V.fromInt 1
      useBoxedSlot = V.fromInt 2
      instEqIntSlot = V.fromInt 3
      useEqSlot = V.fromInt 4
      const2Slot = V.fromInt 5
      mapCellSlot = V.fromInt 6
      cellLenSlot = V.fromInt 7
      hkLenSlot = V.fromInt 8
      idSlot = V.fromInt 9
      hkEmptySlot = V.fromInt 10
      baseParams =
        [ (instBuildSlot, "instBuild", T.XForall a0 T.XBot (xBoxed (xBuild v0)))
        , (useBoxedSlot, "useBoxed", T.XForall a0 T.XBot (T.XArrow (xBoxed v0) (T.XArrow v0 xInt)))
        , (instEqIntSlot, "instEqInt", xEq xInt)
        , (useEqSlot, "useEq", T.XForall a0 T.XBot (T.XArrow (xEq v0) (T.XArrow v0 xBool)))
        , (const2Slot, "const2", T.XForall a0 T.XBot (T.XForall a1 T.XBot (T.XForall a2 T.XBot (T.XArrow v0 (T.XArrow v1 (T.XArrow v2 (xPair v0 v2)))))))
        , (mapCellSlot, "mapCell", T.XForall a0 T.XBot (T.XForall a1 T.XBot (T.XArrow (T.XArrow v0 v1) (T.XArrow (xCell v0) (xCell v1)))))
        , (cellLenSlot, "cellLen", T.XForall a0 T.XBot (T.XForall a1 T.XBot (T.XArrow (xCell v0) (T.XArrow (xCell v1) xInt))))
        , (hkLenSlot, "hkLen", T.XForall a0 (T.XBotKind (T.KArrow T.Star T.Star)) (T.XArrow (xHK v0) xInt))
        , (idSlot, "polyId", T.XForall a0 T.XBot (T.XArrow v0 v0))
        , (hkEmptySlot, "hkEmpty", T.XForall a0 (T.XBotKind (T.KArrow T.Star T.Star)) (xHK v0))
        ]
      gUseBoxed = T.SGlobal useBoxedSlot "useBoxed"
      gUseEq = T.SGlobal useEqSlot "useEq"
      gConst2 = T.SGlobal const2Slot "const2"
      gMapCell = T.SGlobal mapCellSlot "mapCell"
      gCellLen = T.SGlobal cellLenSlot "cellLen"
      gHkLen = T.SGlobal hkLenSlot "hkLen"
      gId = T.SGlobal idSlot "polyId"
      gHkEmpty = T.SGlobal hkEmptySlot "hkEmpty"
      lam x b = T.SLam x T.Nothing b
      var x = T.SVar x
      app = T.SApp
      pair a b = app (app (T.SConstructor "Pair") a) b
      cell a = app (T.SConstructor "Cell") a
      emptyCell = T.SConstructor "Empty"
      ifExpr c t e = app (app (app (T.SPrimitive T.PIfThenElse) c) t) e
      eqInt a b = app (app (T.SPrimitive T.PEqInt) a) b
      addInt a b = app (app (T.SPrimitive T.PAddInt) a) b
      subInt a b = app (app (T.SPrimitive T.PSubInt) a) b
      eqScope = T.CandidateEnvironment (T.ModuleScope (V.fromInt 1)) [(T.InstanceEvidence, T.DeclRef instEqIntSlot "instEqInt")]
      boxedScope = T.CandidateEnvironment (T.ModuleScope (V.fromInt 1)) [(T.InstanceEvidence, T.DeclRef instBuildSlot "instBuild")]
      wantEqScope = T.SWantedScope "EqDict" eqScope
      wantBoxedScope = T.SWantedScope "BoxedDict" boxedScope
      closeFragment frag =
        foldr (\(n, ty) -> T.XAbs n ty) (Open.body frag)
          (Map.elems (Map.fromList [(H.unpack (X.nameHint n), (n, ty)) | (n, ty) <- Open.parameters frag]))
      alphaEqCore topSignedReps left right =
        let bindOpt d eL eR m1 m2 k = case (m1, m2) of
              (T.Nothing, T.Nothing) -> k d eL eR
              (T.Just x, T.Just y) ->
                k (d + 1) (Map.insert (X.nameId x) d eL) (Map.insert (X.nameId y) d eR)
              _ -> False
            bindOpts d eL eR xs ys k = case (xs, ys) of
              ([], []) -> k d eL eR
              (x : xr, y : yr) -> bindOpt d eL eR x y (\d' eL' eR' -> bindOpts d' eL' eR' xr yr k)
              _ -> False
            goAlt d eL eR (IR.CoreAlt p1 b1) (IR.CoreAlt p2 b2) = case (p1, p2) of
              (T.XConstructorPattern c1 fs1, T.XConstructorPattern c2 fs2) ->
                H.unpack c1 == H.unpack c2 && length fs1 == length fs2 && bindOpts d eL eR fs1 fs2 (\d' eL' eR' -> goStrict d' eL' eR' b1 b2)
              (T.XDefaultPattern m1, T.XDefaultPattern m2) ->
                bindOpt d eL eR m1 m2 (\d' eL' eR' -> goStrict d' eL' eR' b1 b2)
              _ -> False
            goCheckedBoundary expectedOuterRep d eL eR a b =
              let stripOuter expr = case expr of
                    IR.CApp (IR.CLam v rOut (IR.CVar v')) inner
                      | X.equalName v v' && IR.eqRuntimeRep rOut expectedOuterRep -> inner
                    _ -> expr
                  goSpine d' eL' eR' a' b' = case (a', b') of
                    ( IR.CLam p1 r1 (IR.CLet x1 rX (IR.CApp (IR.CLam v rV (IR.CVar v')) (IR.CVar y)) body1)
                      , IR.CLam p2 r2 body2
                      )
                        | X.equalName v v'
                            && X.equalName y p1
                            && IR.eqRuntimeRep r1 r2
                            && IR.eqRuntimeRep r1 rV
                            && IR.eqRuntimeRep rX IR.RepPtr ->
                          goSpine
                            (d' + 1)
                            (Map.insert (X.nameId x1) d' (Map.insert (X.nameId p1) d' eL'))
                            (Map.insert (X.nameId p2) d' eR')
                            body1
                            body2
                    (IR.CLam p1 r1 body1, IR.CLam p2 r2 body2) | IR.eqRuntimeRep r1 r2 ->
                      goSpine
                        (d' + 1)
                        (Map.insert (X.nameId p1) d' eL')
                        (Map.insert (X.nameId p2) d' eR')
                        body1
                        body2
                    _ -> goStrict d' eL' eR' a' b'
               in goStrict d eL eR a b || goSpine d eL eR (stripOuter a) b
            goStrict d eL eR a b = case (a, b) of
              (IR.CVar x, IR.CVar y) -> case (Map.lookup (X.nameId x) eL, Map.lookup (X.nameId y) eR) of
                (Just i, Just j) -> i == j
                (Nothing, Nothing) -> X.equalName x y
                _ -> False
              (IR.CInt x, IR.CInt y) -> x == y
              (IR.CDouble x, IR.CDouble y) -> x == y
              (IR.CBool x, IR.CBool y) -> x == y
              (IR.CString x, IR.CString y) -> H.unpack x == H.unpack y
              (IR.CCon x, IR.CCon y) -> H.unpack x == H.unpack y
              (IR.CPrim p, IR.CPrim q) -> Primitives.primitiveCode p == Primitives.primitiveCode q
              (IR.CHole x, IR.CHole y) -> x == y
              (IR.CApp f1 a1, IR.CApp f2 a2) -> goStrict d eL eR f1 f2 && goStrict d eL eR a1 a2
              (IR.CLam n1 r1 b1, IR.CLam n2 r2 b2) ->
                IR.eqRuntimeRep r1 r2
                  && goStrict (d + 1) (Map.insert (X.nameId n1) d eL) (Map.insert (X.nameId n2) d eR) b1 b2
              (IR.CLet n1 r1 v1 b1, IR.CLet n2 r2 v2 b2) ->
                IR.eqRuntimeRep r1 r2
                  && goStrict d eL eR v1 v2
                  && goStrict (d + 1) (Map.insert (X.nameId n1) d eL) (Map.insert (X.nameId n2) d eR) b1 b2
              (IR.CLetRec ds1 b1, IR.CLetRec ds2 b2) ->
                length ds1 == length ds2
                  && let bindRec (d', eL', eR') ((n1, _, _), (n2, _, _)) =
                           (d' + 1, Map.insert (X.nameId n1) d' eL', Map.insert (X.nameId n2) d' eR')
                         (d1, eL1, eR1) = foldl bindRec (d, eL, eR) (zip ds1 ds2)
                      in all (\((_, r1, v1), (_, r2, v2)) -> IR.eqRuntimeRep r1 r2 && goStrict d1 eL1 eR1 v1 v2) (zip ds1 ds2)
                           && goStrict d1 eL1 eR1 b1 b2
              (IR.CCase s1 mb1 r1 as1, IR.CCase s2 mb2 r2 as2) ->
                IR.eqRuntimeRep r1 r2
                  && length as1 == length as2
                  && goStrict d eL eR s1 s2
                  && bindOpt d eL eR mb1 mb2 (\d' eL' eR' -> all (uncurry (goAlt d' eL' eR')) (zip as1 as2))
              _ -> False
            goTop d eL eR a b = case (a, b) of
              (IR.CLam p1 r1 b1, IR.CLam p2 r2 b2) ->
                IR.eqRuntimeRep r1 r2
                  && goTop (d + 1) (Map.insert (X.nameId p1) d eL) (Map.insert (X.nameId p2) d eR) b1 b2
              (IR.CLet n1 r1 v1 b1, IR.CLet n2 r2 v2 b2) ->
                IR.eqRuntimeRep r1 r2
                  && ( case Map.lookup (H.unpack (X.nameHint n1)) topSignedReps of
                         Just expectedOuterRep -> goCheckedBoundary expectedOuterRep d eL eR v1 v2
                         Nothing -> goStrict d eL eR v1 v2
                     )
                  && goStrict (d + 1) (Map.insert (X.nameId n1) d eL) (Map.insert (X.nameId n2) d eR) b1 b2
              (IR.CLetRec ds1 b1, IR.CLetRec ds2 b2) ->
                length ds1 == length ds2
                  && let bindRec (d', eL', eR') ((n1, _, _), (n2, _, _)) =
                           (d' + 1, Map.insert (X.nameId n1) d' eL', Map.insert (X.nameId n2) d' eR')
                         (d1, eL1, eR1) = foldl bindRec (d, eL, eR) (zip ds1 ds2)
                         checkRow ((n1, r1, v1), (_, r2, v2)) =
                           IR.eqRuntimeRep r1 r2
                             && case Map.lookup (H.unpack (X.nameHint n1)) topSignedReps of
                               Just expectedOuterRep -> goCheckedBoundary expectedOuterRep d1 eL1 eR1 v1 v2
                               Nothing -> goStrict d1 eL1 eR1 v1 v2
                      in all checkRow (zip ds1 ds2) && goStrict d1 eL1 eR1 b1 b2
              _ -> goStrict d eL eR a b
         in goTop 0 Map.empty Map.empty left right
      verifyWith allowBoundary routeCheck label expectDirect ps members = do
        (ext, low) <- checkedAt (label ++ " prepare") (Inference.prepareIndexedGroup ps ds members)
        let isDirect = routeCheck ps members low
            signedSet =
              if allowBoundary && expectDirect
                then Set.fromList [H.unpack n | (_, (n, T.Just _, _)) <- members]
                else Set.empty
        check ("Wave3 direct " ++ label) expectDirect isDirect
        actual <- checkedAt (label ++ " actual") (Inference.compileOpenGroupIndexed "w3" ps ds members)
        reference <- checkedAt (label ++ " reference") (Inference.finishOpenGroup ext (map snd members) low)
        let topSignedReps =
              Map.fromList
                [ (H.unpack (X.nameHint n), X.typeToRep ty)
                | (n, ty) <- Open.bindings reference
                , Set.member (H.unpack (X.nameHint n)) signedSet
                ]
        check ("Wave3 export " ++ label) True
          (length (Open.bindings actual) == length (Open.bindings reference)
            && all (\((_, tA), (_, tR)) -> XT.alphaEq tA tR) (zip (Open.bindings actual) (Open.bindings reference)))
        unless (alphaEqCore topSignedReps (X.erase (closeFragment reference)) (X.erase (closeFragment actual))) $
          fail ("Wave3 erased Core mismatch " ++ label
            ++ "\nREF:\n" ++ H.unpack (Pretty.prettyTerm (Open.body reference))
            ++ "\nACT:\n" ++ H.unpack (Pretty.prettyTerm (Open.body actual)))
        _ <- checkedAt (label ++ " checkClosed") (Independent.checkClosed (Open.closedTerm actual))
        _ <- checkedAt (label ++ " pretty-parse") (XParser.parseTerm (H.literal label) (Pretty.prettyTerm (Open.body actual)))
        pure actual
      verifySigned = verifyWith True (\ps ms low -> case Inference.groundIndexedIn T.Nothing ps ms low of T.Right _ -> True; T.Left _ -> False)
      verifySignedExact = verifyWith False (\ps ms low -> case Inference.groundIndexedIn T.Nothing ps ms low of T.Right _ -> True; T.Left _ -> False)
      verifyUnsigned = verifyWith True (\ps ms low -> case Inference.unsignedGroundIndexedIn T.Nothing ps ms low of T.Right _ -> True; T.Left _ -> False)
      verifyRec = verifyWith True (\ps ms low -> case Inference.groundRecursiveDispatchIn (\_ f -> f) T.Nothing ps ms low of T.Right _ -> True; T.Left _ -> False)
      verifyReject label directFn ps members = do
        (ext, low) <- checkedAt (label ++ " prepare") (Inference.prepareIndexedGroup ps ds members)
        case ( directFn ps members low
             , Inference.compileOpenGroupIndexed "w3err" ps ds members
             , Inference.finishOpenGroup ext (map snd members) low
             ) of
          (T.Left _, T.Left actualErr, T.Left refErr) ->
            check ("Wave3 error parity " ++ label) (H.unpack refErr) (H.unpack actualErr)
          _ -> fail ("Wave3 " ++ label ++ " must fail identically on direct decline & ordinary")
      checkB = T.Binder (V.fromInt 301) "chk"
      argA = T.Binder (V.fromInt 302) "argA"
      argB = T.Binder (V.fromInt 303) "argB"
      recB = T.Binder (V.fromInt 304) "recChk"
      nArg = T.Binder (V.fromInt 305) "n"
      intToPairBoolTy = T.SArrow sInt (sPair sBool sBool)
      intToPairBoolSig = T.SAnnotation [] intToPairBoolTy
      intToIntTy = T.SArrow sInt sInt
      intToIntSig = T.SAnnotation [] intToIntTy
  -- === W3-A1: groundOuterWantedVars (CChecked local wanted evidence & boundaries) ===
  _ <- verifySigned "w3a1-signed-local-let-multi-same-type" True baseParams
    [ ( V.fromInt 101
      , ( "w3a1MultiLet"
        , T.Just intToPairBoolSig
        , T.SChecked intToPairBoolTy
            (lam "n"
              (T.SLocalLet checkB
                (T.SLocalLambda argB T.Nothing (app (app gUseEq wantEqScope) (T.SLocalUse argB)))
                (pair (app (T.SLocalUse checkB) (var "n")) (app (T.SLocalUse checkB) (T.SIntLit 7)))))
        )
      )
    ]
  _ <- verifySigned "w3a1-signed-local-let-mixed-poly-and-wanted" True baseParams
    [ ( V.fromInt 102
      , ( "w3a1MixedPolyWanted"
        , T.Just intToPairBoolSig
        , T.SChecked intToPairBoolTy
            (lam "n"
              (T.SLocalLet checkB
                (T.SLocalLambda argA T.Nothing
                  (T.SLocalLambda argB T.Nothing
                    (ifExpr (T.SBoolLit True) (app (app gUseEq wantEqScope) (T.SLocalUse argB)) (T.SBoolLit False))))
                (pair
                  (app (app (T.SLocalUse checkB) (T.SIntLit 1)) (var "n"))
                  (app (app (T.SLocalUse checkB) (T.SBoolLit True)) (var "n")))))
        )
      )
    ]
  _ <- verifySigned "w3a1-signed-local-letrec-multi-same-type" True baseParams
    [ ( V.fromInt 103
      , ( "w3a1MultiLetRec"
        , T.Just intToPairBoolSig
        , T.SChecked intToPairBoolTy
            (lam "n"
              (T.SLocalRec
                [ ( recB
                  , T.InferRecursive
                  , T.SLocalLambda nArg T.Nothing
                      (T.SLocalLambda argB T.Nothing
                        (ifExpr (eqInt (T.SLocalUse nArg) (T.SIntLit 0))
                          (app (app gUseEq wantEqScope) (T.SLocalUse argB))
                          (app (app (T.SLocalUse recB) (subInt (T.SLocalUse nArg) (T.SIntLit 1))) (T.SLocalUse argB))))
                  )
                ]
                (pair
                  (app (app (T.SLocalUse recB) (T.SIntLit 1)) (var "n"))
                  (app (app (T.SLocalUse recB) (T.SIntLit 2)) (T.SIntLit 9)))))
        )
      )
    ]
  verifyReject "w3a1-signed-unused-wanted-error" (Inference.groundIndexedIn T.Nothing) baseParams
    [ ( V.fromInt 104
      , ( "w3a1UnusedWanted"
        , T.Just intToIntSig
        , T.SChecked intToIntTy
            (lam "n"
              (T.SLocalLet checkB
                (T.SLocalLambda argB T.Nothing (app (app gUseEq wantEqScope) (T.SLocalUse argB)))
                (var "n")))
        )
      )
    ]
  verifyReject "w3a1-signed-conflicting-uses-error" (Inference.groundIndexedIn T.Nothing) baseParams
    [ ( V.fromInt 105
      , ( "w3a1ConflictingUses"
        , T.Just intToPairBoolSig
        , T.SChecked intToPairBoolTy
            (lam "n"
              (T.SLocalLet checkB
                (T.SLocalLambda argB T.Nothing (app (app gUseEq wantEqScope) (T.SLocalUse argB)))
                (pair (app (T.SLocalUse checkB) (var "n")) (app (T.SLocalUse checkB) (T.SBoolLit True)))))
        )
      )
    ]
  verifyReject "w3a1-unsigned-scoped-wanted-decline" (Inference.unsignedGroundIndexedIn T.Nothing) baseParams
    [ ( V.fromInt 106
      , ( "w3a1UnsignedScoped"
        , T.Nothing
        , lam "n"
            (T.SLocalLet checkB
              (T.SLocalLambda argB T.Nothing (app (app gUseEq wantEqScope) (T.SLocalUse argB)))
              (app (T.SLocalUse checkB) (addInt (var "n") (T.SIntLit 1))))
        )
      )
    ]
  let deepWantedBody =
        foldr
          (\i inner ->
            let b = T.Binder (V.fromInt (500 + i)) "w"
             in T.SLocalLet b (T.SIntLit i) (ifExpr (eqInt (T.SLocalUse b) (T.SIntLit 0)) (T.SBoolLit False) inner))
          (app (app gUseEq wantEqScope) (T.SLocalUse argB))
          [1 .. 64 :: Prim.Int]
  _ <- verifySigned "w3a1-deep-outer-wanted-256" True baseParams
    [ ( V.fromInt 107
      , ( "w3a1DeepWanted"
        , T.Just (T.SAnnotation [] (T.SArrow sInt sBool))
        , T.SChecked (T.SArrow sInt sBool)
            (lam "n"
              (T.SLocalLet checkB
                (T.SLocalLambda argB T.Nothing deepWantedBody)
                (app (T.SLocalUse checkB) (var "n"))))
        )
      )
    ]
  -- === W3-A2: compileLocalFileTrialWithNewtypes short-circuit ===
  openEnv <- checkedAt "w3a2 open env" (Open.environment ds)
  let bindTrial = Surface.bindIndexedMembersWith (D.occurrenceGlobalIds D.fileLastDeclarationOccurrences)
      runTrial name ms = Inference.compileLocalFileTrialWithNewtypes S.empty openEnv bindTrial name baseParams ds ms
  case runTrial "w3a2-short"
        [ ( V.fromInt 110
          , ( "w3a2Short"
            , T.Nothing
            , lam "n"
                (T.SLocalLet checkB
                  (T.SLocalLambda argB T.Nothing (app (app gUseEq wantEqScope) (T.SLocalUse argB)))
                  (app (T.SLocalUse checkB) (addInt (var "n") (T.SIntLit 1))))
            )
          )
        ] of
    T.Left msg -> check "Wave3 W3-A2 unsigned local trial short-circuits" "non-ground local evidence" (H.unpack msg)
    T.Right _ -> fail "Wave3 W3-A2 unsigned non-ground local trial must short-circuit with Left"
  _ <- checkedAt "w3a2 universal ground unsigned trial succeeds"
    (runTrial "w3a2-univ"
      [ ( V.fromInt 111
        , ( "w3a2Univ"
          , T.Nothing
          , lam "n"
              (T.SLocalLet checkB
                (T.SLocalLambda argB T.Nothing
                  (T.SCase (T.SLocalUse argB)
                    [T.SAlternative (T.SConstructorPattern "MkBuild" [T.Nothing]) (app (app gUseBoxed wantBoxedScope) (T.SLocalUse argB))]))
                (addInt (var "n") (app (T.SLocalUse checkB) (app (T.SConstructor "MkBuild") (T.SIntLit 1)))))
          )
        )
      ])
  _ <- checkedAt "w3a2 signed checked trial succeeds"
    (runTrial "w3a2-signed"
      [ ( V.fromInt 112
        , ( "w3a2Signed"
          , T.Just intToPairBoolSig
          , T.SChecked intToPairBoolTy
              (lam "n"
                (T.SLocalLet checkB
                  (T.SLocalLambda argB T.Nothing (app (app gUseEq wantEqScope) (T.SLocalUse argB)))
                  (pair (app (T.SLocalUse checkB) (var "n")) (app (T.SLocalUse checkB) (T.SIntLit 3)))))
          )
        )
      ])
  let expectOpen label ps rhs = do
        let members = [(V.fromInt 113, ("trialOpen", T.Nothing, rhs))]
        (_, low) <- checkedAt label (Inference.prepareIndexedGroupIn (T.Just openEnv) bindTrial ps ds members)
        case Inference.unsignedGroundIndexedWith True (T.Just openEnv) ps members low of
          T.Right T.Nothing -> pure ()
          _ -> fail (label ++ " did not decline the open root")
        case Inference.compileLocalFileTrialWithNewtypes S.empty openEnv bindTrial "open" ps ds members of
          T.Left err -> check label "non-ground local evidence" (H.unpack err)
          T.Right _ -> fail (label ++ " admitted a non-ground local trial")
        _ <- checkedAt label (Inference.compileFileGroupWithNewtypes S.empty False openEnv bindTrial "open" ps ds members)
        pure ()
  expectOpen "open argument" baseParams (lam "x" (app (app gConst2 (var "x")) emptyCell))
  expectOpen "projection" [] (lam "x" (lam "y" (var "x")))
  localTrialChecks
  -- === W3-B1: groundRootHeadSafe with GroundQuantifiedUse partial / eta-reduced apps ===
  _ <- verifyUnsigned "w3b1-eta-reduced-multi-forall-import" True baseParams
    [(V.fromInt 120, ("w3b1Eta", T.Nothing, lam "x" (app gConst2 (var "x"))))]
  _ <- verifyUnsigned "w3b1-zero-arg-quantified-import" True baseParams
    [(V.fromInt 121, ("w3b1Bare", T.Nothing, gMapCell))]
  _ <- verifyUnsigned "w3b1-unanchored-poly-arg-decline" False baseParams
    [(V.fromInt 122, ("w3b1PolyArg", T.Nothing, lam "x" (app (app gConst2 (var "x")) emptyCell)))]
  -- === W3-B2: internal phantom type args closing to XBot -> XElim ===
  _ <- verifySigned "w3b2-signed-phantom-quantified-use" True baseParams
    [ ( V.fromInt 130
      , ( "w3b2SignedPhantom"
        , T.Just intToIntSig
        , T.SChecked intToIntTy (lam "n" (addInt (var "n") (app (app gCellLen emptyCell) emptyCell)))
        )
      )
    ]
  _ <- verifyUnsigned "w3b2-unsigned-closed-phantom" True baseParams
    [(V.fromInt 131, ("w3b2ClosedPhantom", T.Nothing, addInt (app (app gCellLen emptyCell) emptyCell) (T.SIntLit 1)))]
  _ <- verifyUnsigned "w3b2-unsigned-poly-spine-phantom" True baseParams
    [(V.fromInt 132, ("w3b2PolyPhantom", T.Nothing, lam "x" (pair (var "x") (app (app gCellLen emptyCell) emptyCell))))]
  _ <- verifySigned "w3b2-higher-kinded-concrete" True baseParams
    [ ( V.fromInt 133
      , ( "w3b2HkConcrete"
        , T.Just intToIntSig
        , T.SChecked intToIntTy (lam "n" (addInt (var "n") (app gHkLen (app (T.SConstructor "MkHK") (cell (T.SIntLit 1))))))
        )
      )
    ]
  _ <- verifySigned "w3b2-higher-kinded-import-phantom" True baseParams
    [ ( V.fromInt 135
      , ( "w3b2HkImportPhantom"
        , T.Just intToIntSig
        , T.SChecked intToIntTy (lam "n" (addInt (var "n") (app gHkLen gHkEmpty)))
        )
      )
    ]
  _ <- verifySigned "w3b2-higher-kinded-ctor-phantom-decline" False baseParams
    [ ( V.fromInt 136
      , ( "w3b2HkCtorPhantom"
        , T.Just intToIntSig
        , T.SChecked intToIntTy (lam "n" (addInt (var "n") (app gHkLen (T.SConstructor "EmptyHK"))))
        )
      )
    ]
  verifyReject "w3b2-phantom-wanted-decline" (Inference.groundIndexedIn T.Nothing) baseParams
    [ ( V.fromInt 134
      , ( "w3b2PhantomWanted"
        , T.Just (T.SAnnotation [] (T.SArrow sInt sBool))
        , T.SChecked (T.SArrow sInt sBool)
            (lam "n" (T.SLocalLet checkB (app gUseEq wantEqScope) (T.SBoolLit True)))
        )
      )
    ]
  -- Polymorphic mutual components must fall back as a unit.
  let sEntry = V.fromInt 140
      sPeerA = V.fromInt 141
      sPeerB = V.fromInt 142
      gEntry = T.SGlobal sEntry "w3cEntry"
      gPeerA = T.SGlobal sPeerA "peerA"
      gPeerB = T.SGlobal sPeerB "peerB"
      entryTy = T.SArrow sInt (sPair (sCell sInt) (sCell sBool))
      entrySig = T.SAnnotation [] entryTy
      sccGuard body =
        ifExpr (eqInt (var "k") (T.SIntLit (-99)))
          (T.SCase (app gEntry (T.SIntLit 0)) [T.SAlternative (T.SDefaultPattern T.Nothing) body])
          body
  _ <- verifyRec "w3c-mixed-scc-poly-mutual-peers" False baseParams
    [ ( sEntry
      , ( "w3cEntry"
        , T.Just entrySig
        , T.SChecked entryTy
            (lam "n"
              (ifExpr (eqInt (var "n") (T.SIntLit 0))
                (pair (cell (T.SIntLit 0)) (cell (T.SBoolLit False)))
                (pair
                  (app (app gPeerA (var "n")) (cell (T.SIntLit 1)))
                  (app (app gPeerB (var "n")) (cell (T.SBoolLit True))))))
        )
      )
    , ( sPeerA
      , ( "peerA"
        , T.Nothing
        , lam "k" (lam "xs"
            (ifExpr (eqInt (var "k") (T.SIntLit 0))
              (sccGuard (var "xs"))
              (app (app gPeerB (subInt (var "k") (T.SIntLit 1))) (var "xs"))))
        )
      )
    , ( sPeerB
      , ( "peerB"
        , T.Nothing
        , lam "k" (lam "xs"
            (ifExpr (eqInt (var "k") (T.SIntLit 0))
              (var "xs")
              (app (app gPeerA (subInt (var "k") (T.SIntLit 1))) (var "xs"))))
        )
      )
    ]
  -- W3-C shadowing: peerA binds local let/case shadowing peerB's hint while calling real peerB outside,
  -- plus direct instantiateLocalPeers exact-XName-ID shadowing at XAbs, XLet, XLetRec, and XCase patterns.
  let shadB = T.Binder (V.fromInt 320) "peerB"
      gShadowEntry = T.SGlobal sEntry "w3cShadowEntry"
  _ <- verifyRec "w3c-poly-mutual-peers-value-shadowing" False baseParams
    [ ( sEntry
      , ( "w3cShadowEntry"
        , T.Just entrySig
        , T.SChecked entryTy
            (lam "n"
              (ifExpr (eqInt (var "n") (T.SIntLit 0))
                (pair (cell (T.SIntLit 0)) (cell (T.SBoolLit False)))
                (pair
                  (app (app gPeerA (var "n")) (cell (T.SIntLit 2)))
                  (app (app gPeerB (var "n")) (cell (T.SBoolLit False))))))
        )
      )
    , ( sPeerA
      , ( "peerA"
        , T.Nothing
        , lam "k" (lam "xs"
            (T.SLocalLet shadB (var "xs")
              (ifExpr (eqInt (var "k") (T.SIntLit 0))
                (T.SCase (T.SLocalUse shadB)
                  [ T.SAlternative (T.SConstructorPattern "Empty" []) emptyCell
                  , T.SAlternative (T.SConstructorPattern "Cell" [T.Just "peerB"]) (cell (var "peerB"))
                  ])
                (app (app gPeerB (subInt (var "k") (T.SIntLit 1))) (var "xs")))))
        )
      )
    , ( sPeerB
      , ( "peerB"
        , T.Nothing
        , lam "k" (lam "xs"
            (ifExpr (eqInt (var "k") (T.SIntLit 0))
              (ifExpr (eqInt (var "k") (T.SIntLit (-99)))
                (T.SCase (app gShadowEntry (T.SIntLit 0)) [T.SAlternative (T.SDefaultPattern T.Nothing) (var "xs")])
                (var "xs"))
              (app (app gPeerA (subInt (var "k") (T.SIntLit 1))) (var "xs"))))
        )
      )
    ]
  do
    let pA = T.XName 1 "peerA"
        pB = T.XName 2 "peerB"
        proofA = X.typeApplication (T.XVar a0)
        proofB = X.typeApplication (T.XVar a1)
        peers = M.insert X.compareName pB proofB (M.insert X.compareName pA proofA M.empty)
        rew = Inference.instantiateLocalPeers peers
        hasInst t = case t of
          T.XTypeApp (T.XVarTerm _) _ -> True
          _ -> False
    case rew (T.XApp (T.XAbs pA xInt (T.XVarTerm pA)) (T.XVarTerm pA)) of
      T.XApp (T.XAbs _ _ inner) outer -> do
        check "Wave3 instantiateLocalPeers XAbs shadows inner peer" False (hasInst inner)
        check "Wave3 instantiateLocalPeers XAbs instantiates outer peer" True (hasInst outer)
      _ -> fail "Wave3 instantiateLocalPeers XAbs shape changed"
    case rew (T.XLet pA (T.XVarTerm pA) (T.XApp (T.XVarTerm pA) (T.XVarTerm pB))) of
      T.XLet _ rhs (T.XApp b1 b2) -> do
        check "Wave3 instantiateLocalPeers XLet instantiates RHS peer" True (hasInst rhs)
        check "Wave3 instantiateLocalPeers XLet shadows bound peer in body" False (hasInst b1)
        check "Wave3 instantiateLocalPeers XLet instantiates unshadowed peer in body" True (hasInst b2)
      _ -> fail "Wave3 instantiateLocalPeers XLet shape changed"
    case rew (T.XLetRec [(pA, xInt, T.XApp (T.XVarTerm pA) (T.XVarTerm pB))] (T.XApp (T.XVarTerm pA) (T.XVarTerm pB))) of
      T.XLetRec [(_, _, T.XApp r1 r2)] (T.XApp b1 b2) -> do
        check "Wave3 instantiateLocalPeers XLetRec shadows peer in RHS" False (hasInst r1)
        check "Wave3 instantiateLocalPeers XLetRec instantiates other peer in RHS" True (hasInst r2)
        check "Wave3 instantiateLocalPeers XLetRec shadows peer in body" False (hasInst b1)
        check "Wave3 instantiateLocalPeers XLetRec instantiates other peer in body" True (hasInst b2)
      _ -> fail "Wave3 instantiateLocalPeers XLetRec shape changed"
    case rew (T.XCase (T.XVarTerm pA) xInt [T.XAlternative (T.XConstructorPattern "Cell" [T.Just pA]) (T.XApp (T.XVarTerm pA) (T.XVarTerm pB))]) of
      T.XCase scrut _ [T.XAlternative _ (T.XApp a1' a2')] -> do
        check "Wave3 instantiateLocalPeers XCase instantiates scrutinee peer" True (hasInst scrut)
        check "Wave3 instantiateLocalPeers XCase shadows pattern-bound peer" False (hasInst a1')
        check "Wave3 instantiateLocalPeers XCase instantiates unshadowed peer in alt" True (hasInst a2')
      _ -> fail "Wave3 instantiateLocalPeers XCase shape changed"
  -- W3-C nested XTypeAbs inside polymorphic mutual peer + deep 64-chain peer call.
  let innerB = T.Binder (V.fromInt 321) "innerWrap"
      zB = T.Binder (V.fromInt 322) "z"
      gNestedEntry = T.SGlobal sEntry "w3cNestedEntry"
      deepPeerBody =
        foldr
          (\i acc ->
            let lb = T.Binder (V.fromInt (800 + i)) "step"
             in T.SLocalLet lb (T.SIntLit i) (ifExpr (eqInt (T.SLocalUse lb) (T.SIntLit (-1))) (var "xs") acc))
          (app (app gPeerB (subInt (var "k") (T.SIntLit 1))) (var "xs"))
          [1 .. 64 :: Prim.Int]
  _ <- verifyRec "w3c-poly-mutual-peers-nested-xtypeabs-and-deep-64" False baseParams
    [ ( sEntry
      , ( "w3cNestedEntry"
        , T.Just entrySig
        , T.SChecked entryTy
            (lam "n"
              (ifExpr (eqInt (var "n") (T.SIntLit 0))
                (pair (cell (T.SIntLit 0)) (cell (T.SBoolLit False)))
                (pair
                  (app (app gPeerA (var "n")) (cell (T.SIntLit 3)))
                  (app (app gPeerB (var "n")) (cell (T.SBoolLit True))))))
        )
      )
    , ( sPeerA
      , ( "peerA"
        , T.Nothing
        , lam "k" (lam "xs"
            (T.SLocalLet innerB (T.SLocalLambda zB T.Nothing (pair (T.SLocalUse zB) (T.SLocalUse zB)))
              (T.SCase (app (T.SLocalUse innerB) (T.SIntLit 1))
                [ T.SAlternative (T.SConstructorPattern "Pair" [T.Just "p", T.Nothing])
                    (T.SCase (app (T.SLocalUse innerB) (T.SBoolLit True))
                      [ T.SAlternative (T.SConstructorPattern "Pair" [T.Nothing, T.Just "q"])
                          (ifExpr (eqInt (addInt (var "k") (var "p")) (T.SIntLit 0))
                            (ifExpr (var "q") (var "xs") (var "xs"))
                            deepPeerBody)
                      ])
                ])))
        )
      )
    , ( sPeerB
      , ( "peerB"
        , T.Nothing
        , lam "k" (lam "xs"
            (ifExpr (eqInt (var "k") (T.SIntLit 0))
              (ifExpr (eqInt (var "k") (T.SIntLit (-99)))
                (T.SCase (app gNestedEntry (T.SIntLit 0)) [T.SAlternative (T.SDefaultPattern T.Nothing) (var "xs")])
                (var "xs"))
              (app (app gPeerA (subInt (var "k") (T.SIntLit 1))) (var "xs"))))
        )
      )
    ]
  -- A peer calling another with more type variables also falls back.
  let gSubsetEntry = T.SGlobal sEntry "w3cSubsetEntry"
  _ <- verifyRec "w3c-poly-mutual-peer-var-subset-decline" False baseParams
    [ ( sEntry
      , ( "w3cSubsetEntry"
        , T.Just intToIntSig
        , T.SChecked intToIntTy
            (lam "n"
              (ifExpr (eqInt (var "n") (T.SIntLit 0))
                (T.SIntLit 0)
                (T.SCase (app (app gPeerA (T.SIntLit 1)) (cell (T.SBoolLit True)))
                  [T.SAlternative (T.SConstructorPattern "Pair" [T.Just "x", T.Nothing]) (addInt (var "n") (var "x"))])))
        )
      )
    , ( sPeerA
      , ( "peerA"
        , T.Nothing
        , lam "a" (lam "b" (pair (app gPeerB (var "a")) (var "b")))
        )
      )
    , ( sPeerB
      , ( "peerB"
        , T.Nothing
        , lam "a"
            (ifExpr (eqInt (app gSubsetEntry (T.SIntLit 0)) (T.SIntLit (-1)))
              (var "a")
              (T.SCase (app (app gPeerA (var "a")) emptyCell)
                [T.SAlternative (T.SConstructorPattern "Pair" [T.Just "x", T.Nothing]) (var "x")]))
        )
      )
    ]
  -- W3-B1 negative: bare quantified result (f 0 and \x -> f x where f :: forall a b. a -> b)
  -- must decline to ordinary inference so Elaborate produces XBot rather than forall b. b.
  let sDiv = V.fromInt 19
      divScheme = T.XForall a0 T.XBot (T.XForall a1 T.XBot (T.XArrow (T.XVar a0) (T.XVar a1)))
      divParams = (sDiv, "divFun", divScheme) : baseParams
      gDiv = T.SGlobal sDiv "divFun"
  divFrag <- verifyUnsigned "w3b1-bare-quantified-result-decline" False divParams
    [(V.fromInt 55, ("w3b1DivApp", T.Nothing, app gDiv (T.SIntLit 0)))]
  case Open.bindings divFrag of
    [(_, divTy)] -> check "Wave3 w3b1-bare-quantified-result is XBot" True (XT.alphaEq T.XBot divTy)
    _ -> fail "Wave3 w3b1-bare-quantified-result expected singleton binding"
  _ <- verifyUnsigned "w3b1-bare-quantified-lambda-result-decline" False divParams
    [(V.fromInt 55, ("w3b1DivLam", T.Nothing, lam "x" (app gDiv (var "x"))))]
  -- An unanchored polymorphic argument (f polyId) in mutual peers.
  let gUnanchoredEntry = T.SGlobal sEntry "w3cUnanchoredEntry"
  _ <- verifyRec "w3c-poly-mutual-unanchored-decline" False baseParams
    [ ( sEntry
      , ( "w3cUnanchoredEntry"
        , T.Just intToIntSig
        , T.SChecked intToIntTy
            (lam "n"
              (ifExpr (eqInt (var "n") (T.SIntLit 0))
                (T.SIntLit 0)
                (app (app gPeerA (lam "h" (app (var "h") (var "n")))) (T.SIntLit 0))))
        )
      )
    , ( sPeerA
      , ( "peerA"
        , T.Nothing
        , lam "f" (lam "k"
            (ifExpr (eqInt (var "k") (T.SIntLit 0))
              (app (var "f") gId)
              (app (app gPeerB (var "f")) (subInt (var "k") (T.SIntLit 1)))))
        )
      )
    , ( sPeerB
      , ( "peerB"
        , T.Nothing
        , lam "f" (lam "k"
            (ifExpr (eqInt (var "k") (T.SIntLit 0))
              (addInt (app gUnanchoredEntry (T.SIntLit 0)) (app (var "f") gId))
              (app (app gPeerA (var "f")) (subInt (var "k") (T.SIntLit 1)))))
        )
      )
    ]
  -- === Wave-3A R2 regressions (P0-1 nested SChecked owner escape, P0-2 mixed SCC outer wanted,
  --     Bonus-4 top-level outer wanted, P1-3 closed phantom SAnn RepInt/RepPtr, P2-4 lazy shadowing tail) ===
  let hB = T.Binder (V.fromInt 401) "h"
      zOuterB = T.Binder (V.fromInt 402) "zOuter"
      chkOuterB = T.Binder (V.fromInt 403) "chkOuter"
      bOuterB = T.Binder (V.fromInt 404) "bOuter"
      kAnnB = T.Binder (V.fromInt 405) "kAnn"
      mkBuild x = app (T.SConstructor "MkBuild") x
      wBuild bExpr =
        T.SCase bExpr
          [ T.SAlternative (T.SConstructorPattern "MkBuild" [T.Nothing])
              (app (app gUseBoxed wantBoxedScope) bExpr)
          ]
      -- P0-1: nested SChecked pins CWantedScope to outer root across chk AND outer h.
      nestedCheckedBody call2 =
        T.SLocalLet hB
          (T.SLocalLambda zOuterB T.Nothing
            (T.SChecked sInt
              (T.SLocalLet chkOuterB
                (T.SLocalLambda bOuterB T.Nothing (wBuild (T.SLocalUse bOuterB)))
                (addInt (app (T.SLocalUse chkOuterB) (T.SLocalUse zOuterB)) (app (T.SLocalUse chkOuterB) (T.SLocalUse zOuterB))))))
          (addInt (app (T.SLocalUse hB) (mkBuild (T.SIntLit 1))) (app (T.SLocalUse hB) (mkBuild call2)))
      signedOuterWantedBody call2 =
        T.SChecked sInt
          (T.SLocalLet hB
            (T.SLocalLambda zOuterB T.Nothing
              (T.SLocalLet chkOuterB
                (T.SLocalLambda bOuterB T.Nothing (wBuild (T.SLocalUse bOuterB)))
                (addInt (app (T.SLocalUse chkOuterB) (T.SLocalUse zOuterB)) (app (T.SLocalUse chkOuterB) (T.SLocalUse zOuterB)))))
            (addInt (app (T.SLocalUse hB) (mkBuild (T.SIntLit 1))) (app (T.SLocalUse hB) (mkBuild call2))))
      wrapLetK bodyExpr =
        T.SLocalLet kAnnB
          (T.SAnn (T.SIntLit 1) (T.SAnnotation [] sInt))
          (addInt (T.SLocalUse kAnnB) bodyExpr)
  verifyReject "w3a1-nested-schecked-outer-wanted-reject" (Inference.unsignedGroundIndexedIn T.Nothing) baseParams
    [(V.fromInt 201, ("w3a1NestedCheckedBad", T.Nothing, nestedCheckedBody (T.SBoolLit True)))]
  -- Inner SChecked and inner SAnn emit exact GroundCoerce identity coercions
  -- matching Constraint.hs / Elaborate.hs strictly (including RuntimeRep RepPtr vs RepInt).
  _ <- verifyUnsigned "w3a1-nested-schecked-same-parity" True baseParams
    [(V.fromInt 202, ("w3a1NestedCheckedSame", T.Nothing, nestedCheckedBody (T.SIntLit 2)))]
  _ <- verifyUnsigned "w3a1-nested-schecked-sann-parity" True baseParams
    [(V.fromInt 204, ("w3a1NestedCheckedSAnn", T.Nothing, wrapLetK (nestedCheckedBody (T.SIntLit 2))))]
  -- Top-level signed SChecked outer-wanted stays monomorphic on direct path with strict Core parity.
  _ <- verifySigned "w3a1-signed-outer-wanted-same-type" True baseParams
    [(V.fromInt 205, ("w3a1SignedOuterSame", T.Just (T.SAnnotation [] sInt), signedOuterWantedBody (T.SIntLit 2)))]
  verifyReject "w3a1-signed-outer-wanted-reject" (Inference.groundIndexedIn T.Nothing) baseParams
    [(V.fromInt 206, ("w3a1SignedOuterBad", T.Just (T.SAnnotation [] sInt), signedOuterWantedBody (T.SBoolLit True)))]
  -- R3 P1: signed W3-B2 phantom entry with inner SAnn emits GroundCoerce (strict RepPtr parity on direct path),
  -- while undirected inner scalar lambda still declines for strict RepPtr parity.
  _ <- verifySigned "w3b2-signed-phantom-sann-rep-parity" True baseParams
    [ ( V.fromInt 207
      , ( "w3b2SignedPhantomSAnn"
        , T.Just intToIntSig
        , T.SChecked intToIntTy
            (lam "n" (addInt (var "n") (wrapLetK (app (app gCellLen emptyCell) emptyCell))))
        )
      )
    ]
  _ <- verifySigned "w3b2-signed-phantom-inner-scalar-lam-parity" False baseParams
    [ ( V.fromInt 208
      , ( "w3b2SignedPhantomScalarLam"
        , T.Just intToIntSig
        , T.SChecked intToIntTy
            (lam "n" (addInt (app (lam "unusedY" (var "n")) (T.SIntLit 1)) (app (app gCellLen emptyCell) emptyCell)))
        )
      )
    ]
  -- The argument to a checked call is still inferred independently.
  -- A later application or annotation must not specialize its pointer binder.
  let lateAnn = app (T.SAnn (lam "x" (T.SIntLit 1)) intToIntSig) (T.SIntLit 2)
      phantomLen = app (app gCellLen emptyCell) emptyCell
      lateLet = T.SLocalLet hB (lam "x" (T.SIntLit 1)) (addInt phantomLen (app (T.SLocalUse hB) (T.SIntLit 1)))
      signedInt name expr = (name, T.Just (T.SAnnotation [] sInt), T.SChecked sInt expr)
      takeFn = V.fromInt 217
      takeParams = (takeFn, "takeFn", T.XArrow (T.XArrow xInt xInt) xInt) : baseParams
      lateArg = app (T.SGlobal takeFn "takeFn") (lam "x" (var "x"))
  -- A checked local can admit the entire declaration. Its siblings and
  -- the exported binding must retain the graph route's representations.
  let admitted = nestedCheckedBody (T.SIntLit 2)
      sibling = app (lam "unusedY" (T.SIntLit 7)) (T.SIntLit 1)
      selfA1 = V.fromInt 232
      loopA1 branch = lam "n"
        (ifExpr (eqInt (var "n") (T.SIntLit 0))
          (addInt admitted branch)
          (app (T.SGlobal selfA1 "a1Loop") (subInt (var "n") (T.SIntLit 1))))
  -- Directed parameters are let-bound to a coerced value. An ordinary
  -- user alias must therefore see the graph's pointer representation.
  let arrowAlias name e =
        (name, T.Just intToIntSig, T.SChecked intToIntTy
          (lam "n" (T.SLocalLet kAnnB (var "n") (addInt (T.SLocalUse kAnnB) e))))
  _ <- verifySignedExact "a1SignedArrowAlias" True baseParams
    [(V.fromInt 235, arrowAlias "a1Arrow" admitted)]
  _ <- verifySignedExact "b2SignedArrowAlias" True baseParams
    [(V.fromInt 236, arrowAlias "b2Arrow" phantomLen)]
  -- Both directions of a mixed SCC must use the graph. On decline
  -- verifyRec compares every binder and representation with Map.empty.
  let sSlot = V.fromInt 237
      pSlot = V.fromInt 238
      gS = T.SGlobal sSlot "s"
      gP = T.SGlobal pSlot "p"
      recur x peer = lam x
        (ifExpr (eqInt (var x) (T.SIntLit 0)) phantomLen
          (app peer (subInt (var x) (T.SIntLit 1))))
  _ <- verifyRec "mixed-signed-phantom-forwarder" False baseParams
    [ (sSlot, ("s", T.Just intToIntSig, T.SChecked intToIntTy (recur "n" gP)))
    , (pSlot, ("p", T.Nothing, lam "x" (app gS (var "x"))))
    ]
  _ <- verifyRec "mixed-unsigned-phantom-alias" False baseParams
    [ (sSlot, arrowAlias "s" (app gP (var "n")))
    , (pSlot, ("p", T.Nothing, recur "x" gS))
    ]
  _ <- verifySigned "a1StrictScalar" True baseParams
    [(V.fromInt 230, signedInt "a1StrictScalar" (addInt admitted (T.SIntLit 1)))]
  _ <- verifyUnsigned "a1Sibling" False baseParams
    [(V.fromInt 231, ("a1Sibling", T.Nothing, addInt admitted sibling))]
  _ <- verifyRec "a1SiblingRec" False baseParams
    [(selfA1, ("a1Loop", T.Nothing, loopA1 sibling))]
  _ <- verifyRec "a1SafeRec" False baseParams
    [(selfA1, ("a1Loop", T.Nothing, loopA1 (T.SIntLit 7)))]
  _ <- verifySigned "a1SiblingInLet" False baseParams
    [(V.fromInt 233, signedInt "a1Let" (addInt admitted
      (T.SLocalLet kAnnB (lam "unused" (T.SIntLit 7)) (app (T.SLocalUse kAnnB) (T.SIntLit 1)))))]
  _ <- verifySigned "a1SiblingImported" False takeParams
    [(V.fromInt 234, signedInt "a1Imported" (addInt admitted lateArg))]
  _ <- verifyUnsigned "w3a-late-sann-lambda-decline" False baseParams
    [(V.fromInt 213, ("lateAnn", T.Nothing, lateAnn))]
  _ <- verifySigned "w3a-signed-late-sann-lambda-decline" False baseParams
    [(V.fromInt 214, signedInt "lateSigned" lateAnn)]
  _ <- verifySigned "w3b2-late-let-phantom-decline" False baseParams
    [(V.fromInt 215, signedInt "lateLet" lateLet)]
  _ <- verifySigned "w3b2-late-argument-phantom-decline" False takeParams
    [(V.fromInt 216, signedInt "lateArg" (addInt phantomLen lateArg))]
  _ <- verifySigned "w3b2-late-let-in-phantom-function-decline" False baseParams
    [(V.fromInt 219, ("lateLocal", T.Just intToIntSig, T.SChecked intToIntTy (lam "z" lateLet)))]
  _ <- verifySigned "w3b2-phantom-scalar-export-decline" False baseParams
    [(V.fromInt 220, signedInt "scalarExport" (addInt phantomLen (T.SIntLit 1)))]
  _ <- verifySigned "w3b2-late-imported-argument-phantom-decline" False takeParams
    [(V.fromInt 221, ("lateArgFn", T.Just intToIntSig, T.SChecked intToIntTy (lam "z" (addInt phantomLen lateArg))))]
  _ <- verifySigned "w3a-nested-checked-declaration" True baseParams
    [(V.fromInt 218, signedInt "nestedCheck" (T.SChecked sInt (T.SIntLit 1)))]
  -- Inner SChecked function and annotated lambda emit exact directed coercion lets (strict Core parity).
  _ <- verifySigned "w3a-inner-checked-lambda-signed-parity" True baseParams
    [ ( V.fromInt 209
      , ( "w3aInnerCheckedLamSigned"
        , T.Just intToIntSig
        , T.SChecked intToIntTy
            (lam "n"
              (addInt
                (app (T.SChecked intToIntTy (lam "x" (addInt (var "x") (T.SIntLit 1)))) (var "n"))
                (app (T.SLam "y" (T.Just (T.SAnnotation [] sInt)) (addInt (var "y") (T.SIntLit 2))) (var "n"))))
        )
      )
    ]
  _ <- verifyUnsigned "w3a-inner-checked-lambda-unsigned-parity" True baseParams
    [ ( V.fromInt 212
      , ( "w3aInnerCheckedLamUnsigned"
        , T.Nothing
        , addInt
            (app (T.SChecked intToIntTy (lam "x" (addInt (var "x") (T.SIntLit 1)))) (T.SIntLit 3))
            (app (T.SLam "y" (T.Just (T.SAnnotation [] sInt)) (addInt (var "y") (T.SIntLit 2))) (T.SIntLit 4))
        )
      )
    ]
  _ <- verifyUnsigned "w3a1-local-let-without-schecked-poly" True baseParams
    [ ( V.fromInt 203
      , ( "w3a1LocalNoChecked"
        , T.Nothing
        , T.SLocalLet hB
            (T.SLocalLambda zOuterB T.Nothing
              (T.SLocalLet chkOuterB
                (T.SLocalLambda bOuterB T.Nothing (wBuild (T.SLocalUse bOuterB)))
                (addInt (app (T.SLocalUse chkOuterB) (T.SLocalUse zOuterB)) (app (T.SLocalUse chkOuterB) (T.SLocalUse zOuterB)))))
            (addInt (app (T.SLocalUse hB) (mkBuild (T.SIntLit 1))) (app (T.SLocalUse hB) (mkBuild (T.SBoolLit True))))
        )
      )
    ]
  -- P0-2: mixed SCC with top-level DeclRef CWantedScope must NOT generalize outer-owned variable.
  let sOuterEntry = V.fromInt 210
      sOuterPeer = V.fromInt 211
      gOuterEntry = T.SGlobal sOuterEntry "w3cOuterEntry"
      gOuterPeer = T.SGlobal sOuterPeer "w3cOuterPeer"
  verifyReject "w3c-mixed-scc-outer-wanted-reject" (Inference.groundRecursiveDispatchIn (\_ f -> f) T.Nothing) baseParams
    [ ( sOuterEntry
      , ( "w3cOuterEntry"
        , T.Just intToIntSig
        , T.SChecked intToIntTy
            (lam "n" (addInt (app gOuterPeer (mkBuild (var "n"))) (app gOuterPeer (mkBuild (T.SBoolLit True)))))
        )
      )
    , ( sOuterPeer
      , ( "w3cOuterPeer"
        , T.Nothing
        , lam "b"
            (T.SCase (var "b")
              [ T.SAlternative (T.SConstructorPattern "MkBuild" [T.Nothing])
                  (ifExpr (T.SBoolLit True)
                    (app (app gUseBoxed wantBoxedScope) (var "b"))
                    (addInt (app gOuterPeer (var "b")) (app gOuterEntry (T.SIntLit 0))))
              ])
        )
      )
    ]
  -- Bonus-4: top-level unsigned singleton CWantedScope attaches to outer root (Build bot -> Int, not forall s).
  topWantedFrag <- verifyUnsigned "w3a1-top-level-unsigned-outer-wanted-decline" False baseParams
    [(V.fromInt 215, ("w3a1TopWanted", T.Nothing, lam "b" (wBuild (var "b"))))]
  case Open.bindings topWantedFrag of
    [(_, twTy)] -> check "Wave3 top-level outer wanted is Build bot -> Int" True (XT.alphaEq (T.XArrow (xBuild T.XBot) xInt) twTy)
    _ -> fail "Wave3 top-level outer wanted expected singleton binding"
  -- P1-3: closed phantom admission must preserve SAnn identity coercion RuntimeRep (RepPtr vs RepInt).
  _ <- verifyUnsigned "w3b2-closed-phantom-sann-rep-parity" False baseParams
    [ ( V.fromInt 220
      , ( "w3b2ClosedPhantomSAnn"
        , T.Nothing
        , T.SLocalLet kAnnB
            (T.SAnn (T.SIntLit 1) (T.SAnnotation [] sInt))
            (addInt (app (app gCellLen emptyCell) emptyCell) (T.SLocalUse kAnnB))
        )
      )
    ]
  let sSelfSAnn = V.fromInt 221
      gSelfSAnn = T.SGlobal sSelfSAnn "w3b2SccClosedSAnn"
  _ <- verifyRec "w3b2-scc-closed-phantom-sann-rep-parity" False baseParams
    [ ( sSelfSAnn
      , ( "w3b2SccClosedSAnn"
        , T.Nothing
        , lam "n"
            (T.SLocalLet kAnnB
              (T.SAnn (T.SIntLit 1) (T.SAnnotation [] sInt))
              (ifExpr (eqInt (var "n") (T.SIntLit 0))
                (addInt (app (app gCellLen emptyCell) emptyCell) (T.SLocalUse kAnnB))
                (app gSelfSAnn (subInt (var "n") (T.SIntLit 1)))))
        )
      )
    ]
  -- P2-4: instantiateLocalPeers short-circuits once targets become empty without forcing shadowed list tails.
  do
    let selfName = T.XName 99 "selfPeer"
        singlePeer = M.singleton selfName (X.typeApplication (T.XVar a0))
        lazyLetRec = T.XLetRec ((selfName, T.XBot, T.XIntTerm 0) : error "tail") (T.XIntTerm 1)
        lazyPattern = T.XCase (T.XIntTerm 0) T.XBot [T.XAlternative (T.XConstructorPattern "K" (T.Just selfName : error "tail")) (T.XVarTerm selfName)]
    case Inference.instantiateLocalPeers singlePeer lazyLetRec of
      T.XLetRec _ (T.XIntTerm 1) -> pure ()
      _ -> fail "Wave3 instantiateLocalPeers lazy XLetRec tail changed shape"
    case Inference.instantiateLocalPeers singlePeer lazyPattern of
      T.XCase (T.XIntTerm 0) _ [T.XAlternative _ (T.XVarTerm n)] ->
        check "Wave3 instantiateLocalPeers lazy XCase pattern preserves shadowed var" True (X.equalName selfName n)
      _ -> fail "Wave3 instantiateLocalPeers lazy XCase pattern changed shape"
  pure ()

-- Exercise the observable ends of the frontend walks. In particular,
-- neither an unused binder nor a later operand may hide a first error.
frontendSpineChecks :: IO ()
frontendSpineChecks = do
  let lit = T.SIntLit 0
      repeatNode n f z = if n == (0 :: Int) then z else let next = f z in next `seq` repeatNode (n - 1) f next
      chain f z = repeatNode 4096 f z
      lam name = T.SLam name T.Nothing
      unused = error "forced unused binder"
      plus = T.SInfixItem "+" False T.Nothing
      refs e = D.valueRefs (D.observeSyntax True False e)
      infer = Inference.groundInfer M.empty M.empty (Inference.GroundState 0 IntMap.empty IntMap.empty 0)
      left e = case e of
        T.Left err -> H.unpack err
        T.Right _ -> error "expected a frontend diagnostic"
      bad = T.SVar "missing"
  check "shadowed outer name" True (null (refs (lam unused (lam "x" (T.SVar "x")))))
  check "unused let name" True (null (D.fileLastValueOccurrences False (T.SLet unused lit lit)))
  check "right-group operator count" 1024 (length (refs (repeatNode 1024 (\r -> T.SInfixChain lit [(plus, r)]) lit)))
  check "annotation before unused name" "existential monomorphic annotation" (left (infer (lam unused (T.SLam "x" (T.Just (T.SAnnotation ["a"] T.SBottom)) bad))))
  check "function before arguments" "unknown ground variable" (left (infer (chain (\f -> T.SApp f (error "forced argument")) bad)))
  check "nested RHS before body" "unknown ground variable" (left (infer (chain (\r -> T.SLet "x" r (error "forced body")) bad)))
  let cons = T.SInfixItem ":" True T.Nothing
      items = chain ((cons, lit) :) [(T.SInfixItem "???" False T.Nothing, error "forced operand")]
  check "late fixity before operand" "operator is outside shared-haskell-v1: ???" (left (Parser.resolveSharedInfix (T.SInfixChain lit items)))
  let name = T.XName 1 "x"
  check "free name under abstractions" 1 (length (Traversal.freeNames (chain (T.XAbs name T.XBot) (T.XVarTerm (T.XName 2 "y")))))
  case Modules.resolveBound (Modules.Bindings (D.symbols []) M.empty) Modules.emptyInterface S.empty (chain (lam "x") (T.SVar "x")) of
    T.Left reason -> error (H.unpack reason)
    T.Right tree -> do
      let target (R.Lam _ _ body) = target body
          target (R.Local (T.Binder i _)) = V.toInt i
          target _ = -1
      check "nearest resolved binder" 4095 (target tree)
  let arm a b = (R.CustomStringPattern (T.ScalarString "s") (R.PrimitiveHook a) (R.PrimitiveHook b), R.IntLit 0)
      a = arm T.PPutStr T.PGetLine
      b = arm T.PGetLine T.PPutStrLn
      tree = R.Case (R.IntLit 1) (chain (b :) [a, b]) :: R.Expr T.Declaration
  case R.namedExpr (const "global") tree of
    T.SLet _ (T.SPrimitive T.PPutStr) (T.SLet _ (T.SPrimitive T.PGetLine) (T.SLet _ (T.SPrimitive T.PPutStrLn) (T.SCase _ arms))) -> check "last-use alias order" 4098 (length arms)
    _ -> error "primitive hook order"
  check "reference prefix" [7] (map V.toInt (take 1 (R.references (R.Case (R.IntLit 0) ((R.DefaultPattern T.Nothing, R.Global (V.fromInt 7)) : error "forced arms")))))
  let times = T.SInfixItem "*" False T.Nothing
      mul = T.SInfixChain lit [(times, T.SIntLit 1)]
      section = T.SRightSection plus mul
      mixed = T.SInfixChain (T.SIntLit 2) [(plus, lit), (times, T.SIntLit 1)]
  case (Parser.resolveSharedInfix mixed, Parser.resolveSharedInfix section) of
    (T.Right (T.SApp (T.SApp (T.SVar p) (T.SIntLit 2)) product1), T.Right (T.SLam n T.Nothing (T.SApp (T.SApp (T.SVar q) (T.SVar arg)) product2))) -> do
      check "section binder" (H.unpack n) (H.unpack arg)
      let operator (T.SApp (T.SApp (T.SVar op) (T.SIntLit 0)) (T.SIntLit 1)) = H.unpack op
          operator _ = error "mixed operand order"
      check "section and chain precedence" ["$MLF.Infix.+", "$MLF.Infix.+", "$MLF.Infix.*", "$MLF.Infix.*"] [H.unpack p, H.unpack q, operator product1, operator product2]
    _ -> error "mixed operators and section"
  let binder = T.Binder (V.fromInt 0) "outer"
      single = Inference.GroundSingleUseLets
      ctx = Inference.GroundContext single Data.emptyDataEnv []
      direct = slotLet binder
      slotLet slot policy = Inference.groundLetIn (T.Just slot) False ctx policy M.empty M.empty (Inference.GroundState 0 IntMap.empty IntMap.empty 0) T.Nothing "outer"
      ident = lam "x" (T.SVar "x")
      denied = "multiple uses of a generalized local"
  check "nested lexical policy" denied (left (direct (Inference.resolvedLetPolicy single) lit (T.SLet "id" ident lit)))
  check "explicit slot policy" denied (left (direct single ident lit))
  case infer (T.SLet "x" (T.SLet "y" lit (T.SIntLit 1)) (T.SIntLit 2)) of
    T.Right (Inference.GroundLet _ _ (Inference.GroundLet _ _ _ (Inference.GroundLiteral (T.XIntTerm 1))) (Inference.GroundLiteral (T.XIntTerm 2)), _, _) -> pure ()
    _ -> error "nested RHS reconstruction"
  let g = R.Global (V.fromInt 7) :: R.Expr T.Declaration
      wrap e = R.Case g [(R.IntPattern 0, e), (R.DefaultPattern T.Nothing, g)]
      defs = R.references (chain (\e -> R.LetRec [(binder, T.InferRecursive, e)] g) (R.Global (V.fromInt 1)))
      leaf = R.Case g [(R.CustomStringPattern (T.ScalarString "s") (R.PrimitiveHook T.PPutStr) (R.GlobalHook (V.fromInt 1)), g)]
  check "nested case references" (3 * 4096 + 1) (length (R.references (chain (wrap . R.App g) g)))
  check "recursive RHS prefix" [1] (map V.toInt (take 1 defs))
  check "recursive RHS references" 4097 (length defs)
  case R.namedExpr (\i -> if V.toInt i == 1 then "$MLF.PrimHook.0" else "g") (chain wrap leaf) of
    T.SLet alias (T.SPrimitive T.PPutStr) _ -> check "deep reserved spelling" "$MLF.PrimHook.1" (H.unpack alias)
    _ -> error "missing hook alias"
  let negative = T.SUnaryNeg (T.SIntLit 1)
      parse sub start head1 = Parser.resolveInfixChainWith True (const (T.Right (T.InfixLeft 5))) (const (T.SVar "+")) sub (T.InfixLeft start) head1
      partial (T.SIntLit 1) = T.Right (error "forced rhs")
      partial value = T.Right value
  case parse partial (-1) lit [(plus, negative)] of
    T.Right (T.SApp _ _, T.Just (T.InfixLeft 5), []) -> pure ()
    _ -> error "negated right operand"
  case (parse T.Right (-1) negative [], parse T.Right 5 negative [(plus, unused)]) of
    (T.Right (T.SIntLit (-1), T.Just (T.InfixLeft 6), []), T.Right (T.SIntLit (-1), T.Just (T.InfixLeft 6), [_])) -> pure ()
    _ -> error "prefix minus or section boundary"
  let withSlot slot rhs = slotLet slot single rhs (T.SIntLit 2)
      absent = error "binder"
  result <- try (evaluate (withSlot absent (T.SIntLit 1)) >> pure ()) :: IO (Either ErrorCall ())
  case result of
    Left err -> check "slot constructor" "binder" (takeWhile (/= '\n') (displayException err))
    Right _ -> error "unchecked slot constructor"
  case withSlot (T.Binder (error "i") (error "hint")) (T.SIntLit 1) of
    T.Right _ -> pure ()
    _ -> error "unused slot fields"
  check "RHS before slot" "unknown ground variable" (left (withSlot absent bad))
  let root f = R.namedExpr (const "g") (repeatNode 32768 f (R.IntLit 0 :: R.Expr T.Declaration))
      subject e = R.Case e [(R.DefaultPattern T.Nothing, g)]
      recursive e = R.LetRec [(binder, T.InferRecursive, e)] g
  case (root subject, root (\e -> R.Let binder e g), root recursive) of
    (T.SCase _ _, T.SLet _ _ _, T.SLetRec _ _) -> pure ()
    _ -> error "deep primitive hook traversal"

main = do
  frontendSpineChecks
  unsignedParameterSpineChecks
  groundSccAndLocalChecks
  wave3GroundChecks
  listFlattenChecks
  extendedDeclarationRows
  OptimizationCrates.run
  IdentityBoundChecks.run
  OptimizationFrontend.run
  OptimizationInference.run
  NativeEntry.run
  NativeDominance.run
  NativePrepare.run
  OptimizationLLVM.run
  encoderListChecks
  bitstreamDirectReaderChecks
  bitstreamMutablePlannerChecks
  OptimizationMetadata.run
  FingerprintPageChecks.run
  manualSurvivorDemand
  declarationMergeAndPrettyChecks
  prettyTypeEquivalenceChecks
  prettyTermEquivalenceChecks
  intSetStrictInsertChecks
  sourceContractAndReserveChecks
  denseLoadValidationTreeStrictnessChecks
  applySpineChecks
  identifierTailChecks
  reviewBoundaryChecks
  permissionMemoPages
  recursiveArgumentChecks
  conditionalConstructorChecks
  longDemandChainChecks
  preparedPrefixControls
  checkedProjectionSpines
  fileImportPrefixChecks
  indexedBoundaryChecks
  dependencyScopeChecks
  dependencyTailChecks
  flushCacheChecks
  namedScriptImportChecks
  declarationStampInventory
  liveDeclarationSpineChecks
  recursiveExportBatchChecks
  recursiveBatchAdmissionChecks
  rebindingAncestors
  preparedScopeFingerprintChecks
  methodOwnerChecks
  sharedWantedProjectionChecks
  childBytes <- Prim.newByteArray 4 0
  forM_ (zip [0..] [224,134,1,102]) $ \(i,b) -> Prim.writeByteArray childBytes i b
  let readChildren end = case W.getEntry W.defaultLimits 3 1 5 1 3 of
        W.Read action -> do
          outcome <- action (W.Cursor childBytes 5 end)
          pure $ case outcome of
            T.Right (W.ENode tag children,W.Cursor _ after _) -> Right (tag,children,after)
            T.Left msg -> Left (H.unpack msg)
            _ -> error "expected a binary node"
  check "unaligned short node retains child order and consumes each field" (Right (13,[4,1,3],32)) =<< readChildren 32
  check "child section length is checked before its fields" (Left "truncated binary child references") =<< readChildren 31
  Prim.writeByteArray childBytes 3 126
  check "short node rejects its forward second child"
    (Left "binary node has a forward, cyclic, or out-of-range reference") =<< readChildren 32
  -- Corrupt a symbol in a full frame. The integrity error takes precedence
  -- over the invalid UTF-8, including when the caller supplies a text hint.
  forM_ [24,900,1300] $ \width -> do
    let spelling = H.literal (replicate width 'q')
        requireGraph action = action >>= \value -> case value of
          T.Right graph -> pure graph
          T.Left msg -> fail (H.unpack msg)
    bytes <- W.encode W.defaultLimits 7 [W.VText spelling] >>= \encoded -> case encoded of
      T.Right value -> pure value
      T.Left msg -> fail (H.unpack msg)
    let offset = if width < 128 then 81 else 82
    graph <- requireGraph (W.decodeGraphWithText [spelling] W.defaultLimits 7 bytes)
    case W.lookupGraphNode graph (head (W.graphRoots graph)) of
      T.Right (W.GText value) -> check "decoded symbol across integrity threshold" (H.unpack spelling) (H.unpack value)
      _ -> fail "expected decoded symbol"
    Prim.writeByteArray bytes offset 255
    forM_ [[],[spelling]] $ \hints -> do
      result <- W.decodeGraphWithText hints W.defaultLimits 7 bytes
      case result of
        T.Left msg -> check "complete frame checksum precedes symbol decoding" "binary checksum mismatch" (H.unpack msg)
        T.Right _ -> fail "accepted corrupted symbol bytes"
  do
    let localRows = [("late",T.Nothing,T.SVar "M.imported"),
                     ("early",T.Nothing,T.SLam "late" T.Nothing (T.SVar "late"))]
        localUse = T.SGlobal (V.fromInt 7) "continuation"
        localShape = T.SLet "early" (T.SLam "late" T.Nothing (T.SVar "late"))
                   (T.SLet "late" (T.SVar "M.imported") localUse)
    case Surface.bindValues localRows localUse of
      T.Right actual -> check "independent local declarations preserve lexical nesting and external and shadowed references"
                          True (Equality.eqSExprBits localShape actual)
      T.Left why -> fail (H.unpack why)
    let opaque = error "duplicate group forced an opaque RHS"
    case Surface.bindValues [("a",T.Nothing,opaque),("a",T.Nothing,opaque)] (error "opaque continuation") of
      T.Left why -> check "duplicate local declarations take precedence over opaque expressions"
                      "duplicate value declaration" (H.unpack why)
      T.Right _ -> fail "duplicate local declaration accepted"
  let chain = [("v" ++ show i,["v" ++ show (i+1)]) | i <- [0..24 :: Int]]
      wide = [("top",map fst chain)] ++ chain
      duplicate = [("z",["a"]),("a",["missing","a","a"]),("z",["other"])]
  forM_ ([]:duplicate:chain:wide:allGraphs) $ \graph -> do
    testGraph graph
    testGraph (reverse graph)
  -- This path is too large for the all-pairs oracle above.
  let names = [H.literal (show (100000+i :: Int)) | i <- [0..8191]]
      line = zip names (map (:[]) (tail names) ++ [[]])
  let unpackGroups = map (map H.unpack)
  check "deep chain finish order" (unpackGroups (map (:[]) (reverse names))) (unpackGroups (D.components line))
  check "deep ring membership" [map H.unpack names]
    (unpackGroups (D.components (zip names (map (:[]) (tail names ++ [head names])))))
  packageChecks
  candidateSkeletonChecks
  wantedBindingRoots
  denseRaisedAncestors
  sourcePayloadChecks
  denseTypeBinderAncestorChecks
  denseBindingValidationOrderChecks
  solvedTypeBoundsChecks
  scopeProjectionChecks
  localExpansionChecks
  finalSyntaxLeafChecks
  lastFileReadOrderChecks
  capturedGivenChecks
  inferredDictionaryPrefixChecks
  evidenceInventoryChecks
  dictionaryApplicationChecks
  variableApplicationChecks
  integerReductionChecks
  groupedMergePermissions
  queryChecks
  datatypeChecks
  let sourceTuples = ["(" ++ replicate (arity-1) ',' ++ ")" | arity <- [2..64]]
      sourceTypes = "()" : "[]" : sourceTuples
      otherNames = ["(:)", ":", "Leaf", "Prelude.()", "MLFLegacyUnit", "List", "True",
                    "()", "[]", "(" ++ replicate 64 ',' ++ ")", "λ"]
  forM_ (sourceTypes ++ otherNames) $ \name -> do
    let s = H.literal name
    check ("wired source type " ++ name) (name `elem` sourceTypes) (Data.sourceBuiltinType s)
    check ("wired source constructor " ++ name) (name `elem` (":" : sourceTypes)) (Data.sourceBuiltinConstructor s)
  orderedSyntaxChecks
  lexicalRunChecks
  layoutTokenChecks
  loweringChecks
  resolverChecks
  instanceVisibilityChecks
  evidenceReadChecks
  protectionChecks
  projectedBindingChecks
  fragmentFingerprintChecks
  denseGraphPlanChecks
  intTreeUpdateChecks
  orderedVisitChecks
  forM_ [0,1,2,3] $ \mode -> case MapComparisonChecks.run mode 16384 of
    T.Left message -> fail (H.unpack message)
    T.Right actual -> check "ordered IntMap and list comparison" 16384 actual
  forM_ [(0,2048,0),(1,2048,2048),(2,512,512),(3,1024,0),(4,4096,0)] $ \(shape,depth,wanted) ->
    case XCheckerDepthChecks.run shape depth of
      T.Left message -> fail (H.unpack message)
      T.Right actual -> check "nested xMLF term has the expected type" wanted actual
  forM_ [1,31,512,8192] $ \width -> case DemandSaturationChecks.run width of
    T.Left message -> fail (H.unpack message)
    T.Right count -> check "class-demand fixed-point update count" (width + 17) count
  forM_ [4,128,511,2048] $ \width -> case FinalSyntaxChecks.run width of
    T.Left message -> fail (H.unpack message)
    T.Right (total,diagnostic) -> do
      check "finalization preserves every leaf of the addition tree" (div (width * (width - 1)) 2) total
      check "finalization rejects a mismatched term before inspecting children"
        "source finalization paired constructor mismatch" (H.unpack diagnostic)
  applicationPatternChecks
  nestedInstantiationChecks
  importConventionChecks
  typedClassChecks
  classQuerySummaryChecks
  evidenceScopeChecks
  signedDataChecks
  polymorphicConstructorChecks
  signedLocalChecks
  knownConstructorFoldChecks
  deferredAliasSpineChecks
  ownedDeclarationUseChecks
  checkedFallthroughSharingChecks
  sharedFunctionDiamondChecks
  continuationPipelineChecks
  singleActionChecks
  lambdaCaptureChecks
  ScopedCallChecks.checks
  letEntryChecks
  constructorSubstitutionChecks
  openGeometryChecks
  factoredCallChecks
  segmentedContinuationChecks
  signedConstructorChecks
  putStrLn "1032 ordered SCC and reach comparisons, query DAG and package controls passed"

encoderListChecks :: IO ()
encoderListChecks = do
  let right (T.Right value) = pure value
      right (T.Left message) = fail (H.unpack message)
      x = W.VInt 42
      y = W.VInt (-3)
      trio = W.VNode 9 [x,y,x]
  graph <- right (W.planGraph W.defaultLimits [x,trio,y,trio])
  case W.graphRoots graph of
    [a,t,b,u] -> do
      check "binary root order and duplicate interning" (True,True) (a /= b,t == u)
      W.GInt first <- right (W.lookupGraphNode graph a)
      W.GInt second <- right (W.lookupGraphNode graph b)
      check "binary root integer payloads" (42,-3) (first,second)
      W.GNode tag children <- right (W.lookupGraphNode graph t)
      check "multi-element child lists retain order and repeated IDs" (9,[a,b,a]) (tag,children)
    _ -> fail "unexpected number of binary roots"
  let limits depth work = W.Limits 268435456 1048576 16777216 134217728 4194304 16777216 depth work
      failed expected result = case result of
        T.Left message -> check "list planning reports the first limit exceeded" expected (H.unpack message)
        T.Right _ -> fail "expected binary planning to reject an over-budget value"
  failed "binary graph depth limit exceeded" (W.planGraph (limits 1 1000) [W.VNode 9 [trio,x,y]])
  failed "binary expanded-work limit exceeded" (W.planGraph (limits 100 2) [W.VNode 9 [W.VNode 8 [x]]])

bitstreamDirectReaderChecks :: IO ()
bitstreamDirectReaderChecks = do
  let right (T.Right value) = pure value
      right (T.Left message) = fail (H.unpack message)
      leaves =
        [ W.VInt 0, W.VInt 1, W.VInt (-1), W.VInt 63, W.VInt (-64)
        , W.VInt 64, W.VInt 16384, W.VInt 9223372036854775807, W.VInt (-9223372036854775808)
        , W.VBits 0, W.VBits (-1), W.VBits 81985529216486895
        , W.VText (H.literal ""), W.VText (H.literal "ascii_symbol")
        , W.VText (H.literal (concat (replicate 20 "aligned_ascii_0123")))
        , W.VText (H.literal "\1\127")
        , W.VText (H.literal "λβ_utf8_🚀")
        ]
      -- Build >260 distinct nodes so nodeWidth >= 9 (forcing 2-byte & 3-byte spans)
      extras = [W.VInt (fromIntegral i) | i <- [100 :: Int .. 380]]
      n0 = W.VNode 0 []
      n1 = W.VNode 1 [W.VInt 100]
      n2 = W.VNode 2 [W.VInt 101, W.VInt 102]
      n3 = W.VNode 3 [W.VInt 103, W.VInt 104, W.VInt 105]
      n5 = W.VNode 5 [n0, n1, n2, n3, W.VText (H.literal "λβ_utf8_🚀")]
      roots = leaves ++ extras ++ [n0, n1, n2, n3, n5]
  blob <- right =<< W.encode W.defaultLimits 7 roots
  decoded <- right =<< W.decode W.defaultLimits 7 blob
  reencoded <- right =<< W.encode W.defaultLimits 7 decoded
  d1 <- Prim.byteArrayDigest blob
  d2 <- Prim.byteArrayDigest reencoded
  check "direct IO bitstream decode round-trips byte-identically" (H.unpack d1) (H.unpack d2)
  -- Check exact parity against legacy Read-monad decodeTables
  blobLen <- Prim.lengthByteArray blob
  T.Right (W.Header layout _) <- W.runSection blob 8 72 (W.getHeader W.defaultLimits 7 blobLen)
  legacyDecoded <- right =<< W.decodeTables W.defaultLimits blob layout
  reencodedLegacy <- right =<< W.encode W.defaultLimits 7 legacyDecoded
  d3 <- Prim.byteArrayDigest reencodedLegacy
  check "direct IO reader matches legacy Read decodeTables byte-identically" (H.unpack d1) (H.unpack d3)
  -- Flip a padding bit at the end of a 1-node root section (1 bit used, 7 padding bits) and update CRC32
  smallBlob <- right =<< W.encode W.defaultLimits 7 [W.VInt 1]
  smallLen <- Prim.lengthByteArray smallBlob
  let lastIdx = smallLen - 1
  origLast <- Prim.readByteArray smallBlob lastIdx
  Prim.writeByteArray smallBlob lastIdx (Prim.orInt origLast 128)
  crc <- W.checksum smallBlob smallLen
  Prim.writeByteArray smallBlob 76 (Prim.andInt crc 255)
  Prim.writeByteArray smallBlob 77 (Prim.andInt (Prim.unsignedShiftRInt crc 8) 255)
  Prim.writeByteArray smallBlob 78 (Prim.andInt (Prim.unsignedShiftRInt crc 16) 255)
  Prim.writeByteArray smallBlob 79 (Prim.andInt (Prim.unsignedShiftRInt crc 24) 255)
  padResult <- W.decodeGraph W.defaultLimits 7 smallBlob
  case padResult of
    T.Left message -> check "direct IO section padding check rejects nonzero padding"
      "nonzero binary section padding" (H.unpack message)
    T.Right _ -> fail "expected nonzero binary section padding error"

prettyTermEquivalenceChecks :: IO ()
prettyTermEquivalenceChecks = do
  let a = T.XTyVar (-7)
      b = T.XTyVar 4
      x = T.XName 3 "λ"
      y = T.XName 5 "other"
      int = T.XCon "Int" []
      f = T.XVarTerm x
      app = T.XApp f (T.XApp f (T.XIntTerm 3))
      projection = T.XProjection [(x,a,T.Just b),(y,T.XTyVar 7,T.Nothing)] y
      spine = T.XInstantiationSpine x [("A", False, app), ("B", True, projection)]
      proof = T.XThen (T.XOuter b (T.XInner (T.XBottom int)))
                (T.XThen (T.XIntroKind a (T.KArrow T.Star T.Star)) (T.XHyp a))
      samples =
        [ f, app, projection, spine, T.XInstantiationSpine x []
        , T.XAbs x (T.XArrow int int) app
        , T.XTypeAbs a T.XBot (T.XTypeApp f proof)
        , T.XTypeApp (T.XApp spine projection) (T.XThen T.XRefl (T.XThen T.XElim (T.XIntro b)))
        , T.XLet x app (T.XVarTerm y)
        , T.XLetRec [(x,int,f),(y,int,app)] spine
        , T.XLetRec [] f, T.XIntTerm minBound, T.XDoubleTerm (-3.25)
        , T.XBoolTerm True, T.XBoolTerm False, T.XStringTerm "😺\n\t\"\\"
        , T.XPrimitive T.PAddInt [], T.XConstructor "Pair" [int,T.XVar a]
        , T.XCase app int
            [ T.XAlternative (T.XConstructorPattern "Pair" [T.Nothing,T.Just x]) app
            , T.XAlternative (T.XDefaultPattern (T.Just y)) f
            ]
        , T.XCase f int []
        , T.XWithData [T.DataDecl "Unit" [] [T.ConstructorDecl "Unit" []]] app
        ]
  forM_ samples $ \term ->
    forM_ [term,T.XApp term f,T.XApp f term] $ \nested ->
      check "printed xMLF keeps termAt spelling and precedence"
        (H.unpack (Pretty.termAt 0 nested)) (H.unpack (Pretty.prettyTerm nested))
  let nested = foldr (\i -> T.XLet (T.XName i "v") (T.XIntTerm i)) f [1..2048]
      binding i = "let v_" ++ show i ++ " = " ++ show i ++ " in "
  check "deep xMLF let body" (concatMap binding [1..2048 :: Int] ++ "λ_3")
    (H.unpack (Pretty.prettyTerm nested))
  let bad = T.XProjection [] x
      malformed = T.XProjection [(x,a,T.Just b)] x
  forM_ [ (T.XApp bad malformed, "projection does not return one of its parameters")
        , (T.XLet x malformed bad, "malformed projection parameter spine")
        ] $ \(term,expected) ->
    forM_ [Pretty.termAt 0,Pretty.prettyTerm] $ \render -> do
      result <- try (evaluate (length (H.unpack (render term))))
      case result of
        Left (H.HostError message) -> check "first xMLF rendering failure" expected message
        Right _ -> fail "accepted a malformed projection"

  -- The original joins look one list cell ahead, but never force its
  -- payload. A streaming consumer can already see the current row.
  let broken :: [a]
      broken = error "row" : error "tail"
      branch pat = T.XCase f int [T.XAlternative pat app]
      binding = (x,int,f)
      failures =
        [ (T.XLetRec broken f, "tail")
        , (T.XLetRec (binding : broken) f, "tail")
        , (T.XLetRec ((x,int,bad) : error "tail") f, "tail")
        , (T.XCase f int broken, "tail")
        , (T.XPrimitive T.PAddInt broken, "tail")
        , (T.XConstructor "Pair" broken, "tail")
        , (T.XWithData broken f, "tail")
        , (branch (T.XConstructorPattern (error "constructor") (error "fields")), "fields")
        , (branch (T.XConstructorPattern "Pair" broken), "tail")
        , (T.XConstructor "Pair" (error "row" : broken), "row")
        ]
  forM_ failures $ \(term,expected) ->
    forM_ [Pretty.termAt 0,Pretty.prettyTerm] $ \render -> do
      result <- try (evaluate (length (H.unpack (render term)))) :: IO (Either ErrorCall Int)
      case result of
        Left err -> check "whole xMLF rendering preserves list failure order" expected
          (takeWhile (/= '\n') (displayException err))
        Right _ -> fail "accepted a partial rendering list"
  check "binding prefix precedes later bindings" "λ"
    (H.unpack (Pretty.termChunks 0 (T.XLetRec (binding : error "later") f) [] !! 1))
  check "constructor pattern prefix precedes its field list" "Pair"
    (H.unpack (head (Pretty.alternativeChunks
      (T.XAlternative (T.XConstructorPattern "Pair" (error "fields")) app) [])))

  let partial = T.XInstantiationSpine (error "forced name") [error "first row",error "last row"]
  check "chunk prefix does not force instantiation rows" "("
    (H.unpack (head (Pretty.termChunks 0 partial [])))
  forM_ [partial,T.XApp f partial,T.XLetRec [(x,int,partial)] f,
         T.XCase f int [T.XAlternative (T.XDefaultPattern T.Nothing) partial]] $ \term ->
    forM_ [Pretty.termAt 0,Pretty.prettyTerm] $ \render -> do
      result <- try (evaluate (length (H.unpack (render term)))) :: IO (Either ErrorCall Int)
      case result of
        Left err -> check "whole xMLF rendering unpacks the last row first" "last row"
          (takeWhile (/= '\n') (displayException err))
        Right _ -> fail "accepted a partial instantiation row"

prettyTypeEquivalenceChecks :: IO ()
prettyTypeEquivalenceChecks = do
  let v0 = T.XTyVar 0
      vPos = T.XTyVar 42
      vNeg = T.XTyVar (-7)
      vMin = T.XTyVar (-9223372036854775808)
      intT = T.XCon (H.literal "Int") []
      eitherT a b = T.XCon (H.literal "Either") [a, b]
      samples =
        [ T.XVar v0
        , T.XVar vPos
        , T.XVar vNeg
        , T.XVar vMin
        , T.XBot
        , T.XBotKind (T.KArrow T.Star (T.KArrow T.Star T.Star))
        , intT
        , eitherT (T.XVar vPos) (T.XArrow (T.XVar vNeg) intT)
        , T.XApply (T.XApply (T.XVar v0) (T.XArrow intT intT)) (eitherT T.XBot intT)
        , T.XArrow (T.XArrow (T.XVar v0) (T.XVar vPos)) (T.XArrow (T.XVar vNeg) T.XBot)
        , T.XForall v0 T.XBot (T.XArrow (T.XVar v0) (T.XVar v0))
        , T.XForall vPos (T.XArrow intT (T.XVar vNeg))
            (T.XForall vMin T.XBot (eitherT (T.XVar vPos) (T.XVar vMin)))
        , T.XArrow
            (T.XForall v0 (T.XBotKind T.Star) (T.XApply (T.XVar v0) intT))
            (T.XCon (H.literal "Tuple") [T.XArrow intT T.XBot, T.XApply (T.XVar vPos) (T.XVar vNeg)])
        ]
  forM_ samples $ \ty ->
    check "prettyType matches independent typeAt 0 byte oracle across all 9 XType forms"
      (H.unpack (Pretty.typeAt 0 ty)) (H.unpack (Pretty.prettyType ty))

-- Exercise both sides of each Patricia split, including the sign bit
-- and the word boundaries where IntSet changes bitmap tips.
intTreeUpdateChecks :: IO ()
intTreeUpdateChecks = do
  let keys = [base + offset | i <- [0..63 :: Int], base <- [2^i, negate (2^i)],
                             offset <- [-1,0,1]] :: [H.Int]
      entries = zip (keys ++ reverse keys) [1..]
      combine new old = new - old
      tree = IntMap.fromListWith combine entries
      oracle = Map.fromListWith combine entries
      bits = IntSet.fromList keys
      expectedBits = Set.fromList keys
      toggle T.Nothing = T.Just 9
      toggle (T.Just _) = T.Nothing
      swap Nothing = Just 9
      swap (Just _) = Nothing
      verify actual expected = do
        check "signed IntMap update" (Map.toAscList expected) (IntMap.toList actual)
        check "signed IntMap structure" True (IntMap.valid actual)
      verifyBits actual expected = do
        check "signed IntSet update" (Set.toAscList expected) (IntSet.toList actual)
        check "signed IntSet structure" True (IntSet.valid actual)
  verify tree oracle
  verifyBits bits expectedBits
  forM_ [minBound, minBound + 200, -129, -64, -3, 0, 5, 64, 127, 192, maxBound] $ \key -> do
    verify (IntMap.insert key 4 tree) (Map.insert key 4 oracle)
    verify (IntMap.adjust (+3) key tree) (Map.adjust (+3) key oracle)
    verify (IntMap.alter toggle key tree) (Map.alter swap key oracle)
    verify (IntMap.delete key tree) (Map.delete key oracle)
    verifyBits (IntSet.insert key bits) (Set.insert key expectedBits)
    verifyBits (IntSet.delete key bits) (Set.delete key expectedBits)

orderedVisitChecks :: IO ()
orderedVisitChecks = do
  let node t = T.Node t T.Nothing T.Flexible
      graph = Graph.mkGraph (IntMap.fromList
        [(1,node (T.GGen 2)), (2,node (T.GArr 80 4)), (3,node (T.GTyApp (-8) 6)),
         (4,node (T.GCon "Triple" [6,80,2])), (-8,node T.GBot), (6,node T.GBot)])
        (IntMap.fromList [(80,70),(70,3)]) 90
      initial = IntSet.singleton 6
      (visited, forward) = Graph.orderedVisit graph (initial,[101,102]) 1
      (revisited, backward) = Graph.orderedVisitReverse graph (initial,[102,101]) 1
  check "postorder resolves aliases and marks cycles before descent" [-8,6,3,4,2,1]
    (Graph.orderedBelow graph 1)
  check "postorder keeps its supplied forward prefix" [101,102,-8,3,4,2,1] forward
  check "postorder keeps its reverse accumulator" (reverse forward) backward
  check "postorder records only representatives" [-8,1,2,3,4,6] (IntSet.toList visited)
  check "reverse postorder has the same visited set" (IntSet.toList visited) (IntSet.toList revisited)

intSetStrictInsertChecks :: IO ()
intSetStrictInsertChecks = do
  let expectKeyError :: String -> a -> IO ()
      expectKeyError tag val = do
        res <- try (evaluate val >> pure ()) :: IO (Either ErrorCall ())
        case res of
          Left err ->
            unless (tag `isInfixOf` displayException err) $
              fail ("expected key error " ++ tag ++ ", got: " ++ displayException err)
          Right _ -> fail ("expected strict evaluation for " ++ tag)
      badKey = error "strict-intset-key" :: H.Int
  expectKeyError "strict-intset-key" (IntSet.singleton badKey)
  expectKeyError "strict-intset-key" (IntSet.insert badKey IntSet.empty)
  expectKeyError "strict-intset-set" (IntSet.insert badKey (error "strict-intset-set"))
  check "IntSet.member empty stays lazy in key" False (IntSet.member badKey IntSet.empty)
  check "IntSet.delete empty stays lazy in key" True (IntSet.null (IntSet.delete badKey IntSet.empty))

sourceContractAndReserveChecks :: IO ()
sourceContractAndReserveChecks = do
  let contracts = M.fromList H.v_compareString
        [ ("eq", Source.SourceContract (T.XCon "Int" []) ["Eq"] False)
        , ("extra", Source.SourceContract (T.XCon "Bool" []) [] True)
        ]
      methods = M.fromList H.v_compareString
        [ ("eq", ("eq_target", ["Eq"]))
        , ("show", ("show_target", ["Show"]))
        ]
      overloads = Source.contractOverloads contracts
      suffix = ["cand_a", "cand_b"]
      expected = Classes.sourceOwnedEnvironmentNames overloads methods M.empty suffix
      actual = Source.sourceContractEnvironmentNames contracts (error "overloads forced") methods M.empty suffix
  check "sourceContractEnvironmentNames matches sourceOwnedEnvironmentNames without forcing overloads"
    (map H.unpack expected) (map H.unpack actual)
  let initial = Fresh.reservedNames ["alpha", "beta", "gamma"]
      checkReserve xs = case Fresh.runFreshState (Classes.reserveSourceNames xs) 0 initial of
        T.Right ((), _, usedSet) -> map H.unpack (S.toList usedSet)
        T.Left err -> error (H.unpack err)
  check "reserveSourceNames preserves exact set on duplicates and new names"
    ["alpha", "beta", "delta", "gamma"]
    (checkReserve ["beta", "alpha", "delta", "gamma", "delta"])

denseLoadValidationTreeStrictnessChecks :: IO ()
denseLoadValidationTreeStrictnessChecks = do
  let tryErrorCall :: IO a -> IO (Either ErrorCall a)
      tryErrorCall = try
      expectErr :: String -> IO a -> IO ()
      expectErr tag action = do
        res <- tryErrorCall action
        case res of
          Left err ->
            unless (tag `isInfixOf` displayException err) $
              fail ("denseLoadValidationTree expected " ++ tag ++ ", got: " ++ displayException err)
          Right _ -> fail ("denseLoadValidationTree expected error " ++ tag ++ ", got value")
      badTip = T.IntMapTip 0 (T.Node T.GBot (error "BINDER") T.Flexible)
      -- 1. Ignored result must stay lazy and return 7 without forcing binder.
      ignoredVal =
        H.v_runST
          (H.v_stBind (H.v_newSTArray 1 T.IntMapNil) (\t ->
            H.v_stBind (Graph.denseLoadValidationTree 0 t Graph.DenseNoRoot badTip) (\_ ->
              H.v_stReturn (7 :: H.Int))))
      -- 2. Continuation error must fire before lazy binder error.
      contErrVal =
        H.v_runST
          (H.v_stBind (H.v_newSTArray 1 T.IntMapNil) (\t ->
            H.v_stBind (Graph.denseLoadValidationTree 0 t Graph.DenseNoRoot badTip) (\_ ->
              error "CONT" :: H.ST s H.Int)))
      -- 3. Forcing returned roots (and validateDense path) must trigger BINDER.
      forcedRootsVal =
        H.v_runST
          (H.v_stBind (H.v_newSTArray 1 T.IntMapNil) (\t ->
            H.v_stBind (Graph.denseLoadValidationTree 0 t Graph.DenseNoRoot badTip) (\r ->
              H.v_seq r (H.v_stReturn (7 :: H.Int)))))
      validateDenseVal =
        Graph.validateDense (T.Graph (T.IntMap badTip) IntMap.empty 1) 0 0
  check "public denseLoadValidationTree stays lazy when roots result is ignored" (7 :: H.Int) ignoredVal
  expectErr "CONT" (evaluate contErrVal)
  expectErr "BINDER" (evaluate forcedRootsVal)
  expectErr "BINDER" (evaluate validateDenseVal)

bitstreamMutablePlannerChecks :: IO ()
bitstreamMutablePlannerChecks = do
  let tryErrorCall :: IO a -> IO (Either ErrorCall a)
      tryErrorCall = try
      expectErrorTag :: String -> String -> IO a -> IO ()
      expectErrorTag label tag action = do
        res <- tryErrorCall action
        case res of
          Left err ->
            unless (tag `isInfixOf` displayException err) $
              fail (label ++ ": expected error containing " ++ show tag ++ ", got: " ++ displayException err)
          Right _ -> fail (label ++ ": expected error " ++ show tag ++ ", got value")
      readBytes :: Prim.ByteArray -> IO [H.Int]
      readBytes arr = do
        n <- Prim.lengthByteArray arr
        mapM (Prim.readByteArray arr) [0 .. n - 1]
      encodeBytes :: IO (T.Either H.String Prim.ByteArray) -> IO (Either String [H.Int])
      encodeBytes action = do
        res <- action
        case res of
          T.Left why -> pure (Left (H.unpack why))
          T.Right arr -> Right <$> readBytes arr
      parityCheck :: String -> W.Limits -> H.Int -> [W.Value] -> IO ()
      parityCheck label limits schema roots = do
        direct <- encodeBytes (W.encode limits schema roots)
        viaTables <- case W.plan limits roots of
          T.Left why -> pure (Left (H.unpack why))
          T.Right tbl -> case W.layout limits tbl of
            T.Left why -> pure (Left (H.unpack why))
            T.Right geo -> encodeBytes (W.encodeTables schema geo tbl)
        check (label ++ " (encode == plan+layout+encodeTables)") viaTables direct
      sameVal (W.VInt a) (W.VInt b) = a == b
      sameVal (W.VBits a) (W.VBits b) = a == b
      sameVal (W.VText a) (W.VText b) = H.v_eqString a b
      sameVal (W.VNode t1 cs1) (W.VNode t2 cs2) =
        t1 == t2 && length cs1 == length cs2 && and (zipWith sameVal cs1 cs2)
      sameVal _ _ = False
      sameVals xs ys = length xs == length ys && and (zipWith sameVal xs ys)
      roundTrip :: String -> W.Limits -> [W.Value] -> IO ()
      roundTrip label limits roots = do
        parityCheck label limits 8 roots
        res <- W.encode limits 8 roots
        case res of
          T.Left why -> fail (label ++ ": encode failed: " ++ H.unpack why)
          T.Right bs -> do
            dec <- W.decode limits 8 bs
            case dec of
              T.Left why -> fail (label ++ ": decode failed: " ++ H.unpack why)
              T.Right out -> check (label ++ " round-trip") True (sameVals roots out)
      planSummary :: T.Either H.String W.Tables -> Either String (H.Int, H.Int, H.Int, H.Int, [H.Int])
      planSummary res = case res of
        T.Left why -> Left (H.unpack why)
        T.Right (W.Tables _ _ rs sc nc rc ec) -> Right (sc, nc, rc, ec, rs)
      forcePlan :: T.Either H.String W.Tables -> IO (Either String (H.Int, H.Int, H.Int, H.Int, [H.Int]))
      forcePlan res = evaluate (case planSummary res of
        Left s -> length s `seq` Left s
        Right t@(sc, nc, rc, ec, rs) -> sc `seq` nc `seq` rc `seq` ec `seq` length rs `seq` Right t)

  -- [P0-1] Column 1024 long-run empty-int forcing, exact budget boundary 1028 vs 1027,
  -- short-run 1023 laziness, direct-slot vs HT short index, width-32 bomb, width/tag edges.
  let column k lastValue = W.VNode 7 (replicate (k + 1) (W.VNode 5 []) ++ [lastValue])
      colBomb = error "P0-1-COL-BOMB" :: H.Int
  expectErrorTag "column 1024 (VInt bomb) forces bomb under defaultLimits" "P0-1-COL-BOMB"
    (forcePlan (W.plan W.defaultLimits [column 1024 (W.VInt colBomb)]))
  expectErrorTag "column 1024 (VNode 6 [VInt bomb]) forces bomb under defaultLimits" "P0-1-COL-BOMB"
    (forcePlan (W.plan W.defaultLimits [column 1024 (W.VNode 6 [W.VInt colBomb])]))
  expectErrorTag "column 1024 (VInt bomb) forces bomb at tight work=1028" "P0-1-COL-BOMB"
    (forcePlan (W.plan (W.Limits 4096 0 0 0 1 1026 4 1028) [column 1024 (W.VInt colBomb)]))
  col1027 <- forcePlan (W.plan (W.Limits 4096 0 0 0 1 1026 4 1027) [column 1024 (W.VInt colBomb)])
  check "column 1024 (VInt bomb) stays lazy at work=1027 and hits node count"
    (Left "binary node count limit exceeded") col1027
  col1023a <- forcePlan (W.plan W.defaultLimits [column 1023 (W.VInt colBomb)])
  check "column 1023 (VInt bomb) stays lazy in empty int index" (Right (0, 3, 1, 1025, [2])) col1023a
  col1023b <- forcePlan (W.plan W.defaultLimits [column 1023 (W.VNode 6 [W.VInt colBomb])])
  check "column 1023 (VNode 6 [VInt bomb]) stays lazy in empty int index" (Right (0, 4, 1, 1026, [3])) col1023b
  let limW32 = W.Limits 4096 0 0 0 32 32 8 1024
      width32EntryBomb = W.VNode 7 (W.VNode 17 (error "R1-WIDTH32-BOMB" : replicate 32 (W.VInt 0)) : replicate 31 (W.VInt 0))
      width32EntryPayload = W.VNode 7 (W.VNode 17 (W.VInt (error "R1-WIDTH32-PAYLOAD") : replicate 32 (W.VInt 0)) : replicate 31 (W.VInt 0))
      width32InColBomb = W.VNode 7 ([W.VNode 5 [], W.VNode 5 [], W.VNode 17 (error "P0-1-IN-COL-BOMB" : replicate 32 (W.VInt 0))] ++ replicate 29 (W.VInt 0))
      width32InColPayload = W.VNode 7 ([W.VNode 5 [], W.VNode 5 [], W.VNode 17 (W.VInt (error "P0-1-IN-COL-PAYLOAD") : replicate 32 (W.VInt 0))] ++ replicate 29 (W.VInt 0))
  expectErrorTag "P0-1 width-32 entry forces head before tail" "R1-WIDTH32-BOMB"
    (forcePlan (W.plan limW32 [width32EntryBomb]))
  w32EntryPay <- forcePlan (W.plan limW32 [width32EntryPayload])
  check "P0-1 width-32 entry VInt payload stays lazy and fails list count limit"
    (Left "binary list count limit exceeded") w32EntryPay
  expectErrorTag "P0-1 width-32 inside-column forces head before tail" "P0-1-IN-COL-BOMB"
    (forcePlan (W.plan limW32 [width32InColBomb]))
  w32InColPay <- forcePlan (W.plan limW32 [width32InColPayload])
  check "P0-1 width-32 inside-column VInt payload stays lazy and fails list count limit"
    (Left "binary list count limit exceeded") w32InColPay
  -- Direct-slot vs HT-admitted unary int parent inside column, plus exact width 31/32/33, runs 1023/1024/1025, tags 65535/65536, nullary 0/1/127/128.
  roundTrip "column direct-slot unary int parent" W.defaultLimits
    [W.VNode 6 [W.VInt 0], W.VNode 7 (replicate 64 (W.VNode 6 [W.VInt 0]))]
  roundTrip "column HT-admitted unary int parent" W.defaultLimits
    [W.VInt 0, W.VNode 5 [], W.VNode 6 [W.VInt 0], W.VNode 7 (replicate 64 (W.VNode 6 [W.VInt 0]))]
  forM_ [31, 32, 33] $ \w -> do
    let colChildren = replicate (w - 4) (W.VNode 5 []) ++ [W.VNode 65535 [], W.VNode 65536 [], W.VNode 65535 [W.VInt 9], W.VNode 65536 [W.VInt 9]]
    check ("column exact width " ++ show w) w (length colChildren)
    roundTrip ("column width " ++ show w) W.defaultLimits [W.VNode 7 colChildren]
  forM_ [1023, 1024, 1025] $ \rlen ->
    roundTrip ("column run length " ++ show rlen) W.defaultLimits
      [W.VNode 7 (replicate rlen (W.VNode 5 []) ++ [W.VInt 11, W.VNode 6 [W.VInt 11]])]
  roundTrip "nullarySmall boundary tags 0/1/127/128/65535/65536" W.defaultLimits
    [W.VNode 0 [], W.VNode 1 [], W.VNode 127 [], W.VNode 128 [], W.VNode 65535 [], W.VNode 65536 [],
     W.VNode 127 [], W.VNode 128 [], W.VNode 0 []]

  -- [P0-2] Deferred-scalar forcing order (old before new) + all 5 R1 counterexamples
  -- + cross-kind resize survival + migration across HT resize + equal hit at maxNodes.
  expectErrorTag "VInt deferred old key forced before new key" "OLD-INT-BOMB"
    (forcePlan (W.plan W.defaultLimits [W.VInt (error "OLD-INT-BOMB"), W.VInt (error "NEW-INT-BOMB")]))
  expectErrorTag "VBits deferred old key forced before new key" "OLD-BITS-BOMB"
    (forcePlan (W.plan W.defaultLimits [W.VBits (error "OLD-BITS-BOMB"), W.VBits (error "NEW-BITS-BOMB")]))
  let lim80 = W.Limits 80 0 0 0 1 1 1 1
  r1Plan <- forcePlan (W.plan lim80 [W.VInt 0])
  check "R1-1: maxBytes=80 plan [VInt 0] succeeds" (Right (0, 1, 1, 0, [0])) r1Plan
  r1Layout <- case W.plan lim80 [W.VInt 0] of
    T.Right tbl -> pure (case W.layout lim80 tbl of T.Left why -> Left (H.unpack why); T.Right _ -> Right ())
    T.Left why -> fail ("R1-1 unexpected plan failure: " ++ H.unpack why)
  check "R1-1: maxBytes=80 layout [VInt 0] fails byte limit" (Left "binary file byte limit exceeded") r1Layout
  r1Enc <- encodeBytes (W.encode lim80 8 [W.VInt 0])
  check "R1-1: maxBytes=80 encode [VInt 0] fails byte limit" (Left "binary file byte limit exceeded") r1Enc
  let limZeroNodes = W.Limits 4096 0 0 0 0 10 4 10
  r2Int <- forcePlan (W.plan limZeroNodes [W.VInt (error "R1-2-INT")])
  check "R1-2: maxNodes=0 VInt bomb stays lazy" (Left "binary node count limit exceeded") r2Int
  r2Bits <- forcePlan (W.plan limZeroNodes [W.VBits (error "R1-2-BITS")])
  check "R1-2: maxNodes=0 VBits bomb stays lazy" (Left "binary node count limit exceeded") r2Bits
  r3Res <- forcePlan (W.plan W.defaultLimits [W.VInt (error "R1-3-INT"), W.VNode (-1) (error "R1-3-CHILDREN")])
  check "R1-3: invalid tag fires without forcing deferred VInt" (Left "binary constructor tag out of range") r3Res
  r4Res <- case W.plan W.defaultLimits [W.VBits (error "R1-4-BITS")] of
    T.Left why -> fail ("R1-4 plan failed: " ++ H.unpack why)
    T.Right tbl -> case W.layout W.defaultLimits tbl of
      T.Left why -> fail ("R1-4 layout failed: " ++ H.unpack why)
      T.Right (W.Layout total sc sl nc no nl ec rc ro rl nw sw) ->
        evaluate (total `seq` sc `seq` sl `seq` nc `seq` no `seq` nl `seq` ec `seq` rc `seq` ro `seq` rl `seq` nw `seq` sw `seq` total)
  check "R1-4: single VBits bomb stays lazy through plan and layout" (90 :: H.Int) r4Res
  let limSym0 = W.Limits 4096 0 1 1 8 8 4 64
  r5Res <- forcePlan (W.plan limSym0 [W.VText "λ"])
  check "R1-5: symbol count checked before UTF-8 byte length" (Left "binary symbol count limit exceeded") r5Res
  -- Deferred first scalar surviving multiple cross-kind resizes without forcing.
  let crossResizeRoots =
        W.VInt (error "SURVIVE-RESIZE-INT")
          : [W.VNode (fromIntegral (200 + i)) [] | i <- [0 .. 120 :: Int]]
          ++ [W.VText (H.literal ("sym_" ++ show i)) | i <- [0 .. 40 :: Int]]
  crossRes <- forcePlan (W.plan W.defaultLimits crossResizeRoots)
  check "deferred first VInt survives cross-kind resizes without forcing"
    (Right (41, 163, 163, 0, [0 .. 162])) crossRes
  -- Deferred first scalar migrating across HT resize on 2nd distinct scalar (64 -> 128 HT boundary at htUsed=31).
  let migrateRoots =
        W.VInt 42
          : [W.VNode (fromIntegral (200 + i)) [] | i <- [0 .. 30 :: Int]]
          ++ [W.VInt 99, W.VInt 42, W.VInt 99]
  roundTrip "deferred VInt promotion crossing HT resize" W.defaultLimits migrateRoots
  let migrateBitsRoots =
        W.VBits 42
          : [W.VNode (fromIntegral (200 + i)) [] | i <- [0 .. 30 :: Int]]
          ++ [W.VBits 99, W.VBits 42, W.VBits 99]
  roundTrip "deferred VBits promotion crossing HT resize" W.defaultLimits migrateBitsRoots
  -- Equal-value scalar hit at exact maxNodes=1 capacity.
  eqCapInt <- forcePlan (W.plan (W.Limits 4096 0 0 0 1 10 4 10) [W.VInt 7, W.VInt 7])
  check "equal VInt hit succeeds at exact maxNodes=1" (Right (0, 1, 2, 0, [0, 0])) eqCapInt
  eqCapBits <- forcePlan (W.plan (W.Limits 4096 0 0 0 1 10 4 10) [W.VBits 7, W.VBits 7])
  check "equal VBits hit succeeds at exact maxNodes=1" (Right (0, 1, 2, 0, [0, 0])) eqCapBits

  -- [P0-3] Repeated-left independent parent-frozen golden controls (origin/main@9a26333c):
  -- 8/32/96/256 right-spine chains, last-field mutation, LastProof switch, invalid/partial/bottom tail,
  -- and 2000-deep left-spine.
  let mkVar i hint = W.VNode 70 [W.VNode 31 [W.VInt i, W.VText hint]]
      mkLeaf ty = W.VNode 58 [W.VNode 53 [W.VNode 51 [W.VNode 44 [W.VText ty, W.VNode 1 []]]], W.VNode 55 []]
      mkHead i hint pr = W.VNode 72 [W.VNode 74 [mkVar i hint, pr], mkVar 0 "step"]
      prA = W.VNode 58 [W.VNode 58 [mkLeaf "λ", mkLeaf ""], mkLeaf "Int"]
      prB = W.VNode 58 [W.VNode 58 [mkLeaf "Bool", mkLeaf ""], mkLeaf "String"]
      headA = mkHead 1 "compose" prA
      headB = mkHead 1 "compose" prB
      headMut = W.VNode 72 [W.VNode 74 [mkVar 1 "compose", prA], mkVar 0 "step2"]
      mkChain tailNode hs = foldr (\h z -> W.VNode 72 [h, z]) tailNode hs
      hashBytes62 :: [H.Int] -> H.Int
      hashBytes62 =
        Std.foldlStrict
          (\h b -> Prim.andInt (Prim.xorInt (h * 1099511628211) b) 4611686018427387903)
          1469598103934665603
      checkGoldenCase lbl rs expectedMeta expectedLen expectedHash = do
        let ordPlan = case W.planRootBounded W.defaultLimits 100000 rs of
              T.Left why -> Left (H.unpack why)
              T.Right (W.Tables _ _ roots sc nc rc ec, ow) -> Right (sc, nc, rc, ec, roots, ow)
            idxWork = case W.planRootBounded (W.IndexedText W.defaultLimits) 100000 rs of
              T.Left why -> Left (H.unpack why)
              T.Right (_, iw) -> Right iw
        check (lbl ++ " golden plan & ordinary work") (Right (fst expectedMeta)) ordPlan
        check (lbl ++ " golden indexed work") (Right (snd expectedMeta)) idxWork
        plain <- encodeBytes (W.encodeRootBounded W.defaultLimits 100000 8 rs)
        atoms <- encodeBytes (W.encodeRootsWithAtoms Structure.termAtomShapes W.defaultLimits 100000 8 rs)
        viaTables <- case W.planRootBounded W.defaultLimits 100000 rs of
          T.Left why -> fail (lbl ++ " plan failed: " ++ H.unpack why)
          T.Right (tbl, _) -> case W.layout W.defaultLimits tbl of
            T.Left why -> fail (lbl ++ " layout failed: " ++ H.unpack why)
            T.Right geo -> encodeBytes (W.encodeTables 8 geo tbl)
        check (lbl ++ " plain == atoms") plain atoms
        check (lbl ++ " plain == tables") plain viaTables
        case plain of
          Left why -> fail (lbl ++ " unexpected encode error: " ++ why)
          Right bs -> do
            check (lbl ++ " golden wire byte length") expectedLen (length bs)
            check (lbl ++ " golden wire hash62") expectedHash (hashBytes62 bs)
  forM_
    [ (8 :: Int, 225 :: Int, 2444805870921217532 :: H.Int)
    , (32, 328, 2128167647124598833)
    , (96, 612, 1615370663673119009)
    , (256, 1361, 3299342026209057606)
    ]
    $ \(len, gLen, gHash) -> do
      let n = fromIntegral len :: H.Int
          rs = [mkChain (mkVar 2 "tail") (replicate len headA)]
      checkGoldenCase
        ("P0-3 right-spine len=" ++ show len)
        rs
        ((6, n + 33, 1, 2 * n + 35, [n + 32], 50 * n + 8), 34 * n + 4)
        gLen
        gHash
  checkGoldenCase
    "P0-3 last-field mutation"
    [mkChain (mkVar 2 "tail") (replicate 12 headA ++ [headMut, headA])]
    ((7, 51, 1, 68, [50], 709), 480)
    265
    3321482670374664564
  checkGoldenCase
    "P0-3 LastProof switch mid-chain"
    [mkChain (mkVar 2 "tail") (replicate 10 headA ++ replicate 10 headB ++ replicate 5 headA)]
    ((8, 72, 1, 105, [71], 1308), 854)
    357
    3743386617724082882
  checkGoldenCase
    "P0-3 partial tail node"
    [mkChain (W.VNode 70 [W.VInt 9]) (replicate 10 headA)]
    ((5, 41, 1, 53, [40], 502), 342)
    223
    4012017729374379307
  -- Invalid tail tag must return the exact tag error on both plain and atoms paths.
  let invalidTailRs = [mkChain (W.VNode (-1) []) (replicate 10 headA)]
  invPlain <- encodeBytes (W.encodeRootBounded W.defaultLimits 100000 8 invalidTailRs)
  invAtoms <- encodeBytes (W.encodeRootsWithAtoms Structure.termAtomShapes W.defaultLimits 100000 8 invalidTailRs)
  check "P0-3 invalid tail tag plain exact error" (Left "binary constructor tag out of range") invPlain
  check "P0-3 invalid tail tag atoms exact error" (Left "binary constructor tag out of range") invAtoms
  -- Bottom tail: tight expanded-work limit (499 < 500) must reject before forcing tail;
  -- generous limit must force tail on both plain and atoms paths.
  let bottomTailRs = [mkChain (error "P0-3-TAIL-BOMB") (replicate 10 headA)]
  btTightPlain <- encodeBytes (W.encodeRootBounded W.defaultLimits 499 8 bottomTailRs)
  btTightAtoms <- encodeBytes (W.encodeRootsWithAtoms Structure.termAtomShapes W.defaultLimits 499 8 bottomTailRs)
  check "P0-3 bottom tail tight work=499 plain fails before tail" (Left "binary expanded-work limit exceeded") btTightPlain
  check "P0-3 bottom tail tight work=499 atoms fails before tail" (Left "binary expanded-work limit exceeded") btTightAtoms
  expectErrorTag "P0-3 bottom tail generous plain forces tail" "P0-3-TAIL-BOMB"
    (encodeBytes (W.encodeRootBounded W.defaultLimits 100000 8 bottomTailRs))
  expectErrorTag "P0-3 bottom tail generous atoms forces tail" "P0-3-TAIL-BOMB"
    (encodeBytes (W.encodeRootsWithAtoms Structure.termAtomShapes W.defaultLimits 100000 8 bottomTailRs))
  -- 2000-deep left-spine chain (within defaultLimits maxDepth=4096), locked to parent-frozen golden bytes.
  let leftSpine2000 = Std.foldlStrict (\acc i -> W.VNode 72 [acc, W.VInt (fromIntegral (i `mod` 17))]) (W.VInt 0) [1 .. 2000 :: Int]
  checkGoldenCase
    "P0-3 2000-deep left-spine chain"
    [leftSpine2000]
    ((0, 2017, 1, 4000, [2016], 4001), 4001)
    10104
    1067878127487913236
  roundTrip "P0-3 2000-deep left-spine chain" W.defaultLimits [leftSpine2000]

  -- [P1-1] Independent hand-computed 7-node anchor (G:4341-4352):
  -- Layout 101 1 2 7 82 17 10 3 99 2 3 1, 30 ordinary / 26 indexed work, 101/100 maxBytes.
  let aEmpty = W.VNode 1 []
      aUnary = W.VNode 11 [W.VInt 4]
      aAtom = W.VNode 82 [W.VText "A", aEmpty]
      aBranch = W.VNode 72 [aAtom, aUnary]
      aRoots = [W.VNode 13 [aBranch, aUnary, aEmpty, aAtom, aBranch], aBranch, aEmpty]
      aTables = W.Tables [W.Symbol "A" 1]
        [W.EText 0, W.ENode 1 [], W.ENode 82 [0, 1], W.EInt 4, W.ENode 11 [3],
         W.ENode 72 [2, 4], W.ENode 13 [5, 4, 1, 2, 5]] [6, 5, 1] 1 7 3 10
      unpackLayout (W.Layout a b c d e f g h i j k l) = (a, b, c, d, e, f, g, h, i, j, k, l)
  case W.layout W.defaultLimits aTables of
    T.Left why -> fail ("P1-1 anchor layout failed: " ++ H.unpack why)
    T.Right geo ->
      check "P1-1 exact hand-computed 12-field Layout"
        (101, 1, 2, 7, 82, 17, 10, 3, 99, 2, 3, 1 :: H.Int)
        (unpackLayout geo)
  check "P1-1 planRootBounded ordinary work == 30"
    (Right (1, 7, 3, 10, [6, 5, 1], 30 :: H.Int))
    (case W.planRootBounded W.defaultLimits 30 aRoots of
      T.Left why -> Left (H.unpack why)
      T.Right (W.Tables _ _ rs sc nc rc ec, w) -> Right (sc, nc, rc, ec, rs, w))
  check "P1-1 planRootBounded ordinary work 29 fails"
    (Left "binary expanded-work limit exceeded")
    (case W.planRootBounded W.defaultLimits 29 aRoots of
      T.Left why -> Left (H.unpack why)
      T.Right (_, w) -> Right w)
  check "P1-1 planRootBounded indexed work == 26"
    (Right (26 :: H.Int))
    (case W.planRootBounded (W.IndexedText W.defaultLimits) 26 aRoots of
      T.Left why -> Left (H.unpack why)
      T.Right (_, w) -> Right w)
  check "P1-1 planRootBounded indexed work 25 fails"
    (Left "binary expanded-work limit exceeded")
    (case W.planRootBounded (W.IndexedText W.defaultLimits) 25 aRoots of
      T.Left why -> Left (H.unpack why)
      T.Right (_, w) -> Right w)
  parityCheck "P1-1 anchor exact maxBytes=101 passes" (W.Limits 101 8 32 64 16 16 16 64) 8 aRoots
  lim100Enc <- encodeBytes (W.encode (W.Limits 100 8 32 64 16 16 16 64) 8 aRoots)
  check "P1-1 anchor maxBytes=100 fails byte limit" (Left "binary file byte limit exceeded") lim100Enc
  -- planRootBounded empty roots, remaining=0, repeated roots, per-root vs aggregate limit.
  check "planRootBounded empty roots -> (empty, 0)"
    (Right (0, 0, 0, 0, [], 0 :: H.Int))
    (case W.planRootBounded W.defaultLimits 10 [] of
      T.Left why -> Left (H.unpack why)
      T.Right (W.Tables _ _ rs sc nc rc ec, w) -> Right (sc, nc, rc, ec, rs, w))
  check "planRootBounded remaining=0 with nonempty roots fails"
    (Left "binary list count limit exceeded")
    (case W.planRootBounded W.defaultLimits 0 [W.VInt 1] of
      T.Left why -> Left (H.unpack why)
      T.Right (_, w) -> Right w)
  check "planRootBounded repeated roots charge each occurrence"
    (Right ([0, 0, 0], 3 :: H.Int))
    (case W.planRootBounded W.defaultLimits 3 [W.VInt 1, W.VInt 1, W.VInt 1] of
      T.Left why -> Left (H.unpack why)
      T.Right (W.Tables _ _ rs _ _ _ _, w) -> Right (rs, w))
  check "planRootBounded cap=mWork-1=1 rejects 2-child root via list count"
    (Left "binary list count limit exceeded")
    (case W.planRootBounded (W.Limits 4096 8 32 64 16 16 8 2) 100 [W.VNode 1 [W.VInt 1, W.VInt 2]] of
      T.Left why -> Left (H.unpack why)
      T.Right (_, w) -> Right w)
  check "planRootBounded per-root limit rejects single large root under large aggregate"
    (Left "binary expanded-work limit exceeded")
    (case W.planRootBounded (W.Limits 4096 8 32 64 16 16 8 3) 100 [W.VNode 1 [W.VNode 2 [W.VInt 1], W.VInt 2]] of
      T.Left why -> Left (H.unpack why)
      T.Right (_, w) -> Right w)
  check "planRootBounded aggregate limit rejects sum across roots within per-root limit"
    (Left "binary expanded-work limit exceeded")
    (case W.planRootBounded (W.Limits 4096 8 32 64 16 16 8 5) 5 [W.VNode 1 [W.VNode 2 [W.VInt 1]], W.VNode 1 [W.VNode 2 [W.VInt 1]]] of
      T.Left why -> Left (H.unpack why)
      T.Right (_, w) -> Right w)
  -- [VInt 9, VText "x", VText "x"] -> roots [0, 1, 1], EText 0 (symId != nodeId).
  case W.plan W.defaultLimits [W.VInt 9, W.VText "x", W.VText "x"] of
    T.Left why -> fail ("symId != nodeId test failed: " ++ H.unpack why)
    T.Right (W.Tables syms entries rs sc nc rc ec) -> do
      check "symId != nodeId counts and roots" (1, 2, 3, 0, [0, 1, 1] :: [H.Int]) (sc, nc, rc, ec, rs)
      check "symId != nodeId symbol count" 1 (length syms)
      check "symId != nodeId entries [EInt 9, EText 0]" [0, 0 :: H.Int]
        [case e of W.EInt 9 -> 0; W.EText 0 -> 0; _ -> 1 | e <- entries]
  -- Empty roots, pure scalars, and bad schema must not force AtomShapes.
  let bombShapes = error "LAZY-ATOM-SHAPES" :: W.AtomShapes
  badSchemaRes <- encodeBytes (W.encodeAtoms bombShapes W.defaultLimits (-1) [W.VNode 1 []])
  check "bad schema does not force AtomShapes" (Left "binary schema ID out of range") badSchemaRes
  emptyAtomRes <- encodeBytes (W.encodeAtoms bombShapes W.defaultLimits 8 [])
  check "empty roots do not force AtomShapes" True (either (const False) (\bs -> length bs == 80) emptyAtomRes)
  scalarAtomRes <- encodeBytes (W.encodeAtoms bombShapes W.defaultLimits 8 [W.VInt 42, W.VBits 99])
  check "pure scalars do not force AtomShapes" True (either (const False) (not . null) scalarAtomRes)

  -- [P1-2] Adversarial HT collisions, >= 5 consecutive resizes, probe 15/16/17+ overflow,
  -- post-resize early-empty overflow Map hit, direct-slot [1,0] vs [0,1] & revisit,
  -- Int64 extremes, -0.0/+0.0/NaN VBits, long-arity last-child diff, sampled string lengths & NUL/UTF-8.
  -- True post-resize early-empty symOv probe:
  -- 1-char codepoints 65+64*i (i=0..16) all hash to bucket 45 mod 64, so item 16 overflows into symOv
  -- at cap=64; 16 items 97+64*i (bucket 13 mod 64) trigger 64->128 resize, splitting the 16 resident
  -- items into 8 at slot 45 and 8 at slot 109; revisiting item 16 hits an early empty slot at probe 8
  -- (< 16) and must still look up symOv to reuse ID 16 under tight maxSymbols=33.
  let ovStrs1 = [H.literal [toEnum (65 + 64 * i)] | i <- [0 .. 16 :: Int]]
      ovStrs2 = [H.literal [toEnum (97 + 64 * i)] | i <- [0 .. 15 :: Int]]
      symOvEarlyRoots = map W.VText (ovStrs1 ++ ovStrs2 ++ [ovStrs1 !! 16])
      limSym33 = W.Limits 65536 33 4096 4096 33 64 8 4096
  symOvEarlyRes <- forcePlan (W.plan limSym33 symOvEarlyRoots)
  check "P1-2 post-resize early-empty symOv lookup hits ID 16 under maxSymbols=33"
    (Right (33, 33, 34, 0, [0 .. 32] ++ [16])) symOvEarlyRes
  roundTrip "P1-2 post-resize early-empty symOv round-trip" limSym33 symOvEarlyRoots
  -- 24 strings identical at all 8 sampled indices (0,1,16,32,48,61,62,63) of a 64-char string,
  -- differing only at index 7 => guaranteed identical 62-bit hash => exercises probe 0..15 + >=5 resizes!
  let mkCollidingStr i =
        H.literal (replicate 7 'A' ++ [toEnum (65 + i)] ++ replicate 56 'A')
      collidingStrs = [mkCollidingStr i | i <- [0 .. 23 :: Int]]
      symStressRoots =
        map W.VText collidingStrs
          ++ [W.VText (H.literal ("resize_sym_" ++ show i)) | i <- [0 .. 1200 :: Int]]
          ++ map W.VText (reverse collidingStrs)
  roundTrip "P1-2 adversarial same-hash string overflow + >=5 resizes + symOv hit" W.defaultLimits symStressRoots
  -- Multi-resize nodeHT (>= 6 resizes: 64->128->256->512->1024->2048->4096->8192) + direct-slot [1,0] vs [0,1] & revisit.
  let directOrderRoots =
        [ W.VInt 10, W.VInt 20
        , W.VNode 9 [W.VInt 20, W.VInt 10]
        , W.VNode 9 [W.VInt 10, W.VInt 20]
        , W.VNode 9 [W.VInt 20, W.VInt 10]
        , W.VNode 9 [W.VInt 10, W.VInt 20]
        ]
          ++ [W.VNode (fromIntegral (200 + i)) [] | i <- [0 .. 4200 :: Int]]
          ++ [W.VNode 9 [W.VInt 20, W.VInt 10], W.VNode 9 [W.VInt 10, W.VInt 20]]
  roundTrip "P1-2 >=6 node resizes + direct-slot [1,0]/[0,1] order & post-resize revisit" W.defaultLimits directOrderRoots
  -- Node HT overflow stress: craft 24 distinct nodes whose hashes collide mod 64 (and mod 128),
  -- then trigger resizes and re-query to verify nodeOv preservation and post-resize lookup.
  let hashMix h w = Prim.andInt (Prim.xorInt (h * 1099511628211) w) 4611686018427387903
      tagColliders = take 24 [t | t <- [200 .. 50000 :: H.Int], Prim.andInt (hashMix 4 t) 63 == 63]
      nodeOvRoots =
        [W.VNode t [] | t <- tagColliders]
          ++ [W.VNode (fromIntegral (60000 + i)) [] | i <- [0 .. 300 :: Int]]
          ++ [W.VNode t [] | t <- reverse tagColliders]
  roundTrip "P1-2 nodeHT tail-wraparound probe 15/16/17+ overflow + resize + post-resize nodeOv hit" W.defaultLimits nodeOvRoots
  -- Cross-kind, Int64 extremes, -0.0/+0.0/NaN VBits, long-arity last-child diff, sampled string lengths/NUL/UTF-8.
  let edgeValues =
        [ W.VInt 0, W.VBits 0, W.VInt (-1), W.VBits (-1)
        , W.VInt minBound, W.VInt (minBound + 1), W.VInt maxBound, W.VInt (maxBound - 1)
        , W.VBits minBound, W.VBits 0, W.VBits 9221120237041090561, W.VBits 9221120237041090562
        , W.VNode 50 [W.VInt 0, W.VInt 1, W.VInt 2, W.VInt 3, W.VInt 4, W.VInt 5, W.VInt 6, W.VInt 7]
        , W.VNode 50 [W.VInt 0, W.VInt 1, W.VInt 2, W.VInt 3, W.VInt 4, W.VInt 5, W.VInt 6, W.VInt 8]
        , W.VNode 50 [W.VInt 0, W.VInt 1, W.VInt 2, W.VInt 3, W.VInt 4, W.VInt 5, W.VInt 6, W.VInt 7]
        , W.VText (H.literal "\0a"), W.VText (H.literal "\0b"), W.VText (H.literal "\0a")
        , W.VText "λ", W.VText "型😀", W.VText "λ"
        ]
          ++ [W.VText (H.literal (replicate n 'x')) | n <- [0, 1, 2, 3, 4, 5, 6, 7, 31, 32, 33]]
          ++ [W.VText (H.literal (replicate 80 'p' ++ show i)) | i <- [0 .. 30 :: Int]]
  roundTrip "P1-2 cross-kind, Int64 extremes, -0/NaN VBits, long-arity last-child, sampled strings & NUL/UTF-8" W.defaultLimits edgeValues

  -- [P1-3] encode byte parity across all FlatEntry variants, nodeWidth 12->13 boundary,
  -- varint 127/128/16383/16384 boundaries, and exact 4 MiB +/- 1 bulk/non-bulk boundary!
  let width13Roots =
        [W.VNode (fromIntegral (128 + i)) [] | i <- [0 .. 4110 :: Int]]
          ++ [ W.VNode 1 []
             , W.VNode 2 [W.VInt 0]
             , W.VNode 3 [W.VInt 0, W.VInt 1]
             , W.VNode 4 [W.VInt 0, W.VInt 1, W.VInt 2]
             , W.VNode 5 [W.VInt 0, W.VInt 1, W.VInt 2, W.VInt 3]
             , W.VNode 127 [W.VInt 0, W.VInt 1, W.VInt 2]
             , W.VNode 128 [W.VInt 0, W.VInt 1, W.VInt 2]
             , W.VInt 63, W.VInt (-64), W.VInt 64, W.VInt (-65)
             , W.VInt 8191, W.VInt (-8192), W.VInt 8192, W.VInt (-8193)
             , W.VInt minBound, W.VInt maxBound
             , W.VBits 0x123456789abcdef
             , W.VText (H.literal (replicate 127 's'))
             , W.VText (H.literal (replicate 128 's'))
             , W.VText (H.literal (replicate 16383 't'))
             , W.VText (H.literal (replicate 16384 't'))
             ]
  roundTrip "P1-3 nodeWidth=13 + all FlatEntry variants + varint/symbol boundaries" W.defaultLimits width13Roots
  -- Exact 4 MiB +/- 1 bulk/non-bulk boundary (4194303, 4194304, 4194305 total wire bytes):
  -- For [VText s] with len(s) = L (2^21 <= L < 2^28 -> varBytes(L) = 4):
  -- header=80, symbol=4+L, node=ceil((2+1)/8)=1, root=ceil(1/8)=1 => total = 86 + L!
  let lim5MiB = W.Limits 5000000 4 5000000 5000000 16 16 8 5000000
      chunk1024 = replicate 1024 'z'
      mkBigStr targetLen =
        let (q, r) = targetLen `divMod` 1024
         in H.literal (concat (replicate q chunk1024) ++ replicate r 'z')
  forM_ [4194303, 4194304, 4194305 :: Int] $ \targetTotal -> do
    let s = mkBigStr (targetTotal - 86)
        roots = [W.VText s]
    direct <- W.encode lim5MiB 8 roots
    viaTbl <- case W.plan lim5MiB roots of
      T.Left why -> fail ("4MiB plan failed: " ++ H.unpack why)
      T.Right tbl -> case W.layout lim5MiB tbl of
        T.Left why -> fail ("4MiB layout failed: " ++ H.unpack why)
        T.Right geo@(W.Layout tot _ _ _ _ _ _ _ _ _ _ _) -> do
          check ("4MiB boundary exact total=" ++ show targetTotal) (fromIntegral targetTotal) tot
          W.encodeTables 8 geo tbl
    case (direct, viaTbl) of
      (T.Right b1, T.Right b2) -> do
        eq <- Prim.byteArrayEqual b1 b2
        check ("4MiB boundary encode == encodeTables total=" ++ show targetTotal) True eq
      _ -> fail ("4MiB boundary encode failed at total=" ++ show targetTotal)
    -- Exact maxBytes = targetTotal - 1 rejects cleanly!
    let tightCap = fromIntegral (targetTotal - 1)
        limTight = W.Limits tightCap 4 tightCap tightCap 16 16 8 5000000
    tightRes <- W.encode limTight 8 roots
    check ("4MiB boundary maxBytes=" ++ show (targetTotal - 1) ++ " fails")
      (Left "binary file byte limit exceeded")
      (case tightRes of T.Left why -> Left (H.unpack why); T.Right _ -> Right ())

spineEqRep r1 r2 = case (r1, r2) of
  (IR.RepPtr, IR.RepPtr) -> True
  (IR.RepInt, IR.RepInt) -> True
  (IR.RepDouble, IR.RepDouble) -> True
  (IR.RepBool, IR.RepBool) -> True
  _ -> False

spineAlphaEqIR :: Map.Map H.Int H.Int -> Map.Map H.Int H.Int -> IR.CoreExpr -> IR.CoreExpr -> Bool
spineAlphaEqIR l2r r2l a b = case (a, b) of
  (IR.CVar (T.XName i s1), IR.CVar (T.XName j s2)) ->
    case (Map.lookup i l2r, Map.lookup j r2l) of
      (Just j', Just i') -> j' == j && i' == i
      (Nothing, Nothing) -> i == j && H.unpack s1 == H.unpack s2
      _ -> False
  (IR.CCon c1, IR.CCon c2) -> H.unpack c1 == H.unpack c2
  (IR.CPrim p1, IR.CPrim p2) -> H.unpack (Primitives.primitiveName p1) == H.unpack (Primitives.primitiveName p2)
  (IR.CInt n1, IR.CInt n2) -> n1 == n2
  (IR.CDouble d1, IR.CDouble d2) -> d1 == d2
  (IR.CBool b1, IR.CBool b2) -> b1 == b2
  (IR.CString s1, IR.CString s2) -> H.unpack s1 == H.unpack s2
  (IR.CApp f1 x1, IR.CApp f2 x2) -> spineAlphaEqIR l2r r2l f1 f2 && spineAlphaEqIR l2r r2l x1 x2
  (IR.CLam (T.XName i _) rep1 e1, IR.CLam (T.XName j _) rep2 e2) ->
    spineEqRep rep1 rep2 && spineAlphaEqIR (Map.insert i j l2r) (Map.insert j i r2l) e1 e2
  (IR.CLet (T.XName i _) rep1 rhs1 e1, IR.CLet (T.XName j _) rep2 rhs2 e2) ->
    spineEqRep rep1 rep2 && spineAlphaEqIR l2r r2l rhs1 rhs2 && spineAlphaEqIR (Map.insert i j l2r) (Map.insert j i r2l) e1 e2
  (IR.CLetRec bs1 e1, IR.CLetRec bs2 e2) ->
    length bs1 == length bs2
      && let l2r' = Std.foldlStrict (\m ((T.XName i _, _, _), (T.XName j _, _, _)) -> Map.insert i j m) l2r (zip bs1 bs2)
             r2l' = Std.foldlStrict (\m ((T.XName i _, _, _), (T.XName j _, _, _)) -> Map.insert j i m) r2l (zip bs1 bs2)
          in all (\((_, rep1, r1), (_, rep2, r2)) -> spineEqRep rep1 rep2 && spineAlphaEqIR l2r' r2l' r1 r2) (zip bs1 bs2)
               && spineAlphaEqIR l2r' r2l' e1 e2
  (IR.CCase s1 mb1 rep1 alts1, IR.CCase s2 mb2 rep2 alts2) ->
    spineEqRep rep1 rep2 && spineAlphaEqIR l2r r2l s1 s2 && length alts1 == length alts2
      && let bindMb = case (mb1, mb2) of
               (T.Nothing, T.Nothing) -> Just (l2r, r2l)
               (T.Just (T.XName i _), T.Just (T.XName j _)) -> Just (Map.insert i j l2r, Map.insert j i r2l)
               _ -> Nothing
          in case bindMb of
               Just (l2r', r2l') -> all (uncurry (spineAlphaEqAlt l2r' r2l')) (zip alts1 alts2)
               Nothing -> False
  (IR.CHole i, IR.CHole j) -> i == j
  _ -> False

spineAlphaEqAlt :: Map.Map H.Int H.Int -> Map.Map H.Int H.Int -> IR.CoreAlt -> IR.CoreAlt -> Bool
spineAlphaEqAlt l2r r2l (IR.CoreAlt p1 e1) (IR.CoreAlt p2 e2) = case (p1, p2) of
  (T.XConstructorPattern c1 bs1, T.XConstructorPattern c2 bs2) ->
    H.unpack c1 == H.unpack c2 && length bs1 == length bs2
      && let bindOpt (m1, m2) (mb1, mb2) = case (mb1, mb2) of
               (T.Nothing, T.Nothing) -> Just (m1, m2)
               (T.Just (T.XName i _), T.Just (T.XName j _)) -> Just (Map.insert i j m1, Map.insert j i m2)
               _ -> Nothing
          in case Std.foldlStrict (\acc pair -> acc >>= \st -> bindOpt st pair) (Just (l2r, r2l)) (zip bs1 bs2) of
               Just (l2r', r2l') -> spineAlphaEqIR l2r' r2l' e1 e2
               Nothing -> False
  (T.XDefaultPattern T.Nothing, T.XDefaultPattern T.Nothing) -> spineAlphaEqIR l2r r2l e1 e2
  (T.XDefaultPattern (T.Just (T.XName i _)), T.XDefaultPattern (T.Just (T.XName j _))) ->
    spineAlphaEqIR (Map.insert i j l2r) (Map.insert j i r2l) e1 e2
  _ -> False

spineCollectSpines :: T.Typed -> [(T.SpineHead, Int)]
spineCollectSpines (T.Typed _ form) = go form
  where
    go f = case f of
      T.FWithGivens _ inner -> go inner
      T.FLambda _ _ b _ -> spineCollectSpines b
      T.FBindDictionaries _ b _ -> spineCollectSpines b
      T.FApply a b _ _ -> spineCollectSpines a ++ spineCollectSpines b
      T.FApplySpine hd args -> (hd, length args) : concatMap (spineCollectSpines . fst) args
      T.FApplyPrimitive _ _ ops -> concatMap (\op -> case op of T.PrimitiveUse t _ -> spineCollectSpines t; T.ClosedPrimitiveForm c -> go c) ops
      T.FPrimitiveStringConversion _ _ _ d _ _ -> spineCollectSpines d
      T.FIntStringCalls _ w v _ _ arms fb _ -> spineCollectSpines w ++ spineCollectSpines v ++ concatMap (\(T.StringCallArm _ _ t _ _) -> spineCollectSpines t) arms ++ spineCollectSpines fb
      T.FBinding _ a b _ -> spineCollectSpines a ++ spineCollectSpines b
      T.FMatch s _ bs -> spineCollectSpines s ++ concatMap (\(T.Branch _ b _) -> spineCollectSpines b) bs
      T.FRecursive defs b _ -> concatMap (\(T.RecursiveDefinition _ _ rhs _ _) -> spineCollectSpines rhs) defs ++ spineCollectSpines b
      T.FChecked _ b _ -> spineCollectSpines b
      _ -> []

spineIsVar :: (T.SpineHead, Int) -> Bool
spineIsVar (T.SpineVariable _ _, _) = True
spineIsVar _ = False

spineIsCtor :: String -> (T.SpineHead, Int) -> Bool
spineIsCtor nm (T.SpineConstructor c _, _) = H.unpack c == nm
spineIsCtor _ _ = False

-- O(1)-stack strict traversal to force an entire erased CoreExpr under 8 MiB stack.
spineCountCoreNodes :: IR.CoreExpr -> Int
spineCountCoreNodes root = go 0 [root]
  where
    go acc [] = acc
    go acc (e : rest) =
      let acc1 = acc + 1
       in seq acc1 $ case e of
            IR.CApp f x -> go acc1 (f : x : rest)
            IR.CLam _ _ body -> go acc1 (body : rest)
            IR.CLet _ _ rhs body -> go acc1 (rhs : body : rest)
            IR.CLetRec bs body -> go acc1 (map (\(_, _, rhs) -> rhs) bs ++ (body : rest))
            IR.CCase s _ _ alts -> go acc1 (s : map (\(IR.CoreAlt _ body) -> body) alts ++ rest)
            _ -> go acc1 rest

spineSolveAndElaborate :: String -> C.FlushCache -> C.Generation -> T.Typed -> IO (T.XType, IR.CoreExpr, Int)
spineSolveAndElaborate label cache (C.Generation g eqs steps) typed = do
  let cs = T.Constraints g typed (reverse eqs) (reverse steps)
  s <- case C.solveFileConstraintsWithCacheUsing False cache cs of
    T.Left e -> fail (label ++ ": solve failed: " ++ H.unpack e)
    T.Right v -> pure v
  n <- case Solver.finishNormalized s of
    T.Left e -> fail (label ++ ": finishNormalized failed: " ++ H.unpack e)
    T.Right v -> pure v
  let ctx = Elaborate.prepareValidatedSolvedTypes n
  term <- case Elaborate.elaboratePreparedIn ctx n IntMap.empty typed of
    T.Left e -> fail (label ++ ": elaborate failed: " ++ H.unpack e)
    T.Right v -> pure v
  let ty = Elaborate.schemeTypeIn ctx (C.generalization typed)
      erased = X.erase term
  cnt <- evaluate (spineCountCoreNodes erased)
  pure (ty, erased, cnt)

applySpineChecks :: IO ()
applySpineChecks = do
  let node tag parent flag = T.Node tag parent flag
      genNode r parent = node (T.GGen r) parent T.Flexible
      sharedMemo = C.SharedEnvironments T.emptyScopeOwnerTable
      batchedMemo = C.BatchedEnvironments T.emptyScopeOwnerTable
      -- Helper: parse class-free program and run BOTH file (generateAndSolveFileProgramPretty)
      -- and reference SeparateEnvironments (finishCompilation), verifying alphaEq types and
      -- capture-safe alpha-equivalent erased CoreExpr.
      parseProg src = case Parser.parseProgram "spine-test.emlf" (H.literal src) of
        T.Left err -> fail ("parse failed: " ++ H.unpack err ++ "\nsource:\n" ++ src)
        T.Right raw -> case Standalone.normalizeDemanded T.ImplicitPrelude raw of
          T.Left err -> fail ("normalizeDemanded failed: " ++ H.unpack err ++ "\nsource:\n" ++ src)
          T.Right norm ->
            let (imports, prog) = case norm of
                  T.Nothing -> (S.empty, raw)
                  T.Just (imps, p, _) -> (imps, p)
             in case Classes.canonicalSourceProgram imports prog of
                  T.Left err -> fail ("canonicalSourceProgram failed: " ++ H.unpack err ++ "\nsource:\n" ++ src)
                  T.Right canon -> case Classes.lowerClassesWithImports imports canon of
                    T.Left err -> fail ("lowerClasses failed: " ++ H.unpack err ++ "\nsource:\n" ++ src)
                    T.Right lowered -> pure lowered
      generateAndSolveSeparateRaw program = case C.generateProgram program of
        T.Left e -> T.Left e
        T.Right cs -> case C.solvePrepared cs of
          T.Left e -> T.Left e
          T.Right s -> T.Right (cs, s)
      generateAndSolveBatched pretty program = case C.generateUncheckedProgramWithCacheUsing pretty batchedMemo program of
        T.Left e -> T.Left e
        T.Right (cs, cache) -> case C.solveFileConstraintsWithCacheUsing pretty cache cs of
          T.Left e -> T.Left e
          T.Right s -> T.Right (cs, s)
      compareFileAndRef label src = do
        (prog, names) <- parseProg src
        let refRes = CompilerCore.finishCompilation (prog, names)
            fileRes = CompilerCore.finishFileCompilation (prog, names)
            batchedRes = CompilerCore.finishCompilationUsing (generateAndSolveBatched True) (prog, names)
            rawRefRes = CompilerCore.finishCompilationUsing generateAndSolveSeparateRaw (prog, names)
            rawSharedRes = CompilerCore.finishCompilationUsing (C.generateAndSolveFileProgramUsing False) (prog, names)
            rawBatchedRes = CompilerCore.finishCompilationUsing (generateAndSolveBatched False) (prog, names)
        case (refRes, fileRes, batchedRes, rawRefRes, rawSharedRes, rawBatchedRes) of
          (T.Right r, T.Right f, T.Right b, T.Right rr, T.Right rf, T.Right rb) -> do
            check (label ++ ": pretty shared file alphaEq ref") True (XT.alphaEq (CompilerCore.inferredType r) (CompilerCore.inferredType f))
            check (label ++ ": pretty batched alphaEq ref") True (XT.alphaEq (CompilerCore.inferredType r) (CompilerCore.inferredType b))
            check (label ++ ": raw ref alphaEq pretty ref") True (XT.alphaEq (CompilerCore.inferredType r) (CompilerCore.inferredType rr))
            check (label ++ ": raw shared alphaEq raw ref") True (XT.alphaEq (CompilerCore.inferredType rr) (CompilerCore.inferredType rf))
            check (label ++ ": raw batched alphaEq raw ref") True (XT.alphaEq (CompilerCore.inferredType rr) (CompilerCore.inferredType rb))
            check (label ++ ": capture-safe alpha-bijection erased IR (batched vs ref)") True
              (spineAlphaEqIR Map.empty Map.empty (X.erase (CompilerCore.compiledTerm r)) (X.erase (CompilerCore.compiledTerm b)))
            pure (Right (r, b))
          (T.Left re, T.Left fe, T.Left be, T.Left rre, T.Left rfe, T.Left rbe) -> do
            let ph = H.unpack . CompilerCore.prettyPhase . CompilerCore.phase
                diag = H.unpack . CompilerCore.diagnostic
            check (label ++ ": shared error phase matches ref") (ph re) (ph fe)
            check (label ++ ": batched error phase matches ref") (ph re) (ph be)
            check (label ++ ": pretty shared error text matches ref") (diag re) (diag fe)
            check (label ++ ": pretty batched error text matches ref") (diag re) (diag be)
            check (label ++ ": raw shared error phase matches raw ref") (ph rre) (ph rfe)
            check (label ++ ": raw shared error text matches raw ref") (diag rre) (diag rfe)
            check (label ++ ": raw batched error phase matches raw ref") (ph rre) (ph rbe)
            check (label ++ ": raw batched error text matches raw ref") (diag rre) (diag rbe)
            pure (Left (ph be, diag be))
          _ -> fail (label ++ ": ref/shared/batched/raw divergence")
      collectSpines = spineCollectSpines
      isVarSpine = spineIsVar
      isCtorSpine = spineIsCtor

  -- === 1. P0-2 Source Stability Counterexamples (ALL 5 variants) ===
  let p02Graph57 = Graph.mkGraph (IntMap.fromList
        [ (0, genNode 1 T.Nothing)
        , (1, node T.GBot (T.Just 0) T.Flexible)
        , (2, genNode 3 (T.Just 0))
        , (3, node (T.GArr 4 5) (T.Just 2) T.Flexible)
        , (4, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
        , (5, node (T.GArr 6 9) (T.Just 2) T.Flexible)
        , (6, node T.GBot (T.Just 5) T.Flexible)
        , (9, node (T.GCon "Int" []) (T.Just 5) T.Rigid)
        , (7, node (T.GArr 8 10) (T.Just 2) T.Rigid)
        , (8, node T.GBot (T.Just 7) T.Flexible)
        , (10, node (T.GCon "Int" []) (T.Just 7) T.Rigid)
        ]) IntMap.empty 11
      p02SameRet = Graph.mkGraph (IntMap.fromList
        [ (0, genNode 1 T.Nothing)
        , (1, node T.GBot (T.Just 0) T.Flexible)
        , (2, genNode 3 (T.Just 0))
        , (3, node (T.GArr 4 5) (T.Just 2) T.Flexible)
        , (4, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
        , (5, node (T.GArr 6 6) (T.Just 2) T.Flexible)
        , (6, node T.GBot (T.Just 5) T.Flexible)
        , (7, node (T.GArr 8 8) (T.Just 2) T.Rigid)
        , (8, node T.GBot (T.Just 7) T.Flexible)
        ]) IntMap.empty 9
      p02EarlierInst = Graph.mkGraph (IntMap.fromList
        [ (0, genNode 1 T.Nothing)
        , (1, node T.GBot (T.Just 0) T.Flexible)
        , (2, genNode 3 (T.Just 0))
        , (3, node (T.GArr 4 5) (T.Just 2) T.Flexible)
        , (4, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
        , (5, node (T.GArr 6 9) (T.Just 2) T.Flexible)
        , (6, node T.GBot (T.Just 5) T.Flexible)
        , (9, node (T.GCon "Int" []) (T.Just 5) T.Rigid)
        , (7, genNode 8 (T.Just 0))
        , (8, node (T.GArr 10 11) (T.Just 7) T.Rigid)
        , (10, node T.GBot (T.Just 8) T.Flexible)
        , (11, node (T.GCon "Int" []) (T.Just 8) T.Rigid)
        ]) IntMap.empty 12
      fEnv = C.BindingEnv (M.fromList H.v_compareString [("f", T.Poly (T.XName 100 "f") 2)]) M.empty
      appF12 = T.CApp (T.CApp (T.CVar "f") (T.CInt 1)) (T.CInt 2)
      appFTrue2 = T.CApp (T.CApp (T.CVar "f") (T.CBool True)) (T.CInt 2)
      solveManual memo initState term = case C.runWithCandidates memo (C.buildIn Data.emptyDataEnv M.empty (T.Just 0) fEnv term) initState of
        T.Left e -> Left ("gen:" ++ H.unpack e)
        T.Right (typed, C.Generation g eqs steps, _) ->
          let outerIsBinary = case C.form typed of T.FApply _ _ _ _ -> True; _ -> False
           in case Solver.solveGenerated g (reverse eqs) (reverse steps) of
                T.Left e -> Left ("solve:" ++ H.unpack e)
                T.Right s -> case Solver.finishNormalized s of
                  T.Left e -> Left ("finish:" ++ H.unpack e)
                  T.Right _ -> Right outerIsBinary
  -- (a) Original 5~7 initial equality
  check "P0-2a: manual 5~7 keeps binary outer FApply and solves" (Right True)
    (solveManual sharedMemo (C.Generation p02Graph57 [(5, 7)] []) appF12)
  check "P0-2a: batched manual 5~7 keeps binary outer FApply and solves" (Right True)
    (solveManual batchedMemo (C.Generation p02Graph57 [(5, 7)] []) appF12)
  -- (b) First arg True -> must report Bool/Int mismatch, NOT protected raise
  case (solveManual C.SeparateEnvironments (C.Generation p02Graph57 [(5, 7)] []) appFTrue2,
        solveManual sharedMemo (C.Generation p02Graph57 [(5, 7)] []) appFTrue2) of
    (Left eRef, Left eFile) -> do
      check "P0-2b: first arg True matches Separate error" eRef eFile
      check "P0-2b: does not fail with protected raise" False ("protected" `isInfixOf` eFile)
    other -> fail ("P0-2b unexpected: " ++ show other)
  -- (c) Same-return variant 5=Arr 6 6, 7=Arr 8 8
  check "P0-2c: same-return 5~7 keeps binary outer FApply and solves" (Right True)
    (solveManual sharedMemo (C.Generation p02SameRet [(5, 7)] []) appF12)
  -- (d) Earlier Instantiate constraining 5 before use
  check "P0-2d: earlier Instantiate constraining source solves cleanly" (Right True)
    (solveManual sharedMemo (C.Generation p02EarlierInst [] [T.Instantiate (T.Edge 7 5)]) appF12)
  -- (e) R2 post-append equality 5 7 under startGeneration (both sharedMemo and batchedMemo) + appFTrue2 first error
  let runPostAppend memo term = case C.startGeneration memo (do
        C.setGraph p02Graph57
        t <- C.buildIn Data.emptyDataEnv M.empty (T.Just 0) fEnv term
        C.equality 5 7
        pure t) of
        T.Left e -> Left ("gen:" ++ H.unpack e)
        T.Right (typed, C.Generation g eqs steps) ->
          let outerIsBinary = case C.form typed of T.FApply _ _ _ _ -> True; _ -> False
              solveFn = case memo of C.SeparateEnvironments -> Solver.solveGenerated; _ -> Solver.solveFileGraph
           in case solveFn g (reverse eqs) (reverse steps) of
                T.Left e -> Left ("solve:" ++ H.unpack e)
                T.Right s -> case Solver.finishNormalized s of
                  T.Left e -> Left ("finish:" ++ H.unpack e)
                  T.Right _ -> Right outerIsBinary
  check "P0-2e: startGeneration shared + buildIn + post-append equality 5 7 stays binary and solves" (Right True)
    (runPostAppend sharedMemo appF12)
  check "P0-2e: startGeneration batched + buildIn + post-append equality 5 7 stays binary and solves" (Right True)
    (runPostAppend batchedMemo appF12)
  case (runPostAppend C.SeparateEnvironments appFTrue2, runPostAppend batchedMemo appFTrue2) of
    (Left eRef, Left eBatched) -> do
      check "P0-2e: startGeneration batched post-append appFTrue2 matches Separate error" eRef eBatched
      check "P0-2e: startGeneration batched post-append appFTrue2 avoids protected raise" False ("protected" `isInfixOf` eBatched)
    other -> fail ("P0-2e batched appFTrue2 unexpected: " ++ show other)

  -- === 2. P1-1 Three-state ownedIn, per-slot in-degree, cycle safety, budget 256 ===
  -- (a) True Rank-2 Rigid return: Int -> (forall b. b -> b)
  let rank2Graph = Graph.mkGraph (IntMap.fromList
        [ (0, genNode 1 T.Nothing)
        , (1, node (T.GArr 2 3) (T.Just 0) T.Flexible)
        , (2, node (T.GCon "Int" []) (T.Just 1) T.Rigid)
        , (3, node (T.GArr 4 4) (T.Just 1) T.Rigid)
        , (4, node T.GBot (T.Just 3) T.Flexible)
        ]) IntMap.empty 5
  check "P1-1: rank-2 Rigid return admitted for k=1" True (C.flatArrowSpine rank2Graph 0 1)
  check "P1-1: rank-2 Rigid return rejected for k=2" False (C.flatArrowSpine rank2Graph 0 2)
  -- (b) Double-slot GArr r r (same parent pointing twice to intermediate r1)
  let dblSlotGraph = Graph.mkGraph (IntMap.fromList
        [ (0, genNode 1 T.Nothing)
        , (1, node (T.GArr 2 3) (T.Just 0) T.Flexible)
        , (2, node (T.GArr 3 3) (T.Just 1) T.Rigid)
        , (3, node (T.GArr 4 5) (T.Just 1) T.Flexible)
        , (4, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
        , (5, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
        ]) IntMap.empty 6
  check "P1-1: GArr r r double-slot rejected for k=2" False (C.flatArrowSpine dblSlotGraph 0 2)
  -- (c) Two distinct links resolving to same intermediate representative r1
  let aliasedTailGraph = Graph.mkGraph (IntMap.fromList
        [ (0, genNode 1 T.Nothing)
        , (1, node (T.GArr 6 3) (T.Just 0) T.Flexible)
        , (3, node (T.GArr 4 5) (T.Just 1) T.Flexible)
        , (4, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
        , (5, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
        ]) (IntMap.fromList [(6, 3)]) 7
  check "P1-1: aliased link to intermediate arrow rejected" False (C.flatArrowSpine aliasedTailGraph 0 2)
  -- (d) Cyclic links, missing nodes, structural Gen, binder cycle -> Unknown -> False (no loop/panic!)
  let cycLinks = Graph.mkGraph (IntMap.fromList [(0, genNode 1 T.Nothing), (1, node (T.GArr 2 3) (T.Just 0) T.Flexible), (2, node T.GBot (T.Just 1) T.Flexible), (3, node (T.GArr 4 5) (T.Just 1) T.Flexible)])
        (IntMap.fromList [(4, 5), (5, 4)]) 6
      binderCyc = Graph.mkGraph (IntMap.fromList
        [ (0, genNode 1 T.Nothing)
        , (1, node (T.GArr 2 3) (T.Just 0) T.Flexible)
        , (2, node T.GBot (T.Just 4) T.Flexible)
        , (4, node T.GBot (T.Just 2) T.Flexible)
        , (3, node (T.GArr 5 5) (T.Just 1) T.Flexible)
        , (5, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
        ]) IntMap.empty 6
      genChild = Graph.mkGraph (IntMap.fromList
        [ (0, genNode 1 T.Nothing)
        , (1, node (T.GArr 6 3) (T.Just 0) T.Flexible)
        , (3, node (T.GArr 4 5) (T.Just 1) T.Flexible)
        , (4, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
        , (5, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
        , (6, genNode 5 (T.Just 0))
        ]) IntMap.empty 7
  check "P1-1: cyclic links fail closed" False (C.flatArrowSpine cycLinks 0 2)
  check "P1-1: binder cycle Unknown fails closed" False (C.flatArrowSpine binderCyc 0 2)
  check "P1-1: structural Gen child Unknown fails closed" False (C.flatArrowSpine genChild 0 2)
  -- (d2) P1-2 Structural cycles vs legitimate DAG sharing in flatArrowSpine
  let k1TailSelfLoop = Graph.mkGraph (IntMap.fromList
        [ (0, genNode 1 T.Nothing)
        , (1, node (T.GArr 2 1) (T.Just 0) T.Flexible)
        , (2, node (T.GCon "Int" []) (T.Just 1) T.Rigid)
        ]) IntMap.empty 3
      k1DomSelfLoop = Graph.mkGraph (IntMap.fromList
        [ (0, genNode 1 T.Nothing)
        , (1, node (T.GArr 1 2) (T.Just 0) T.Flexible)
        , (2, node (T.GCon "Int" []) (T.Just 1) T.Rigid)
        ]) IntMap.empty 3
      k2BackEdge131 = Graph.mkGraph (IntMap.fromList
        [ (0, genNode 1 T.Nothing)
        , (1, node (T.GArr 2 3) (T.Just 0) T.Flexible)
        , (2, node (T.GCon "Int" []) (T.Just 1) T.Rigid)
        , (3, node (T.GArr 4 1) (T.Just 0) T.Flexible)
        , (4, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
        ]) IntMap.empty 5
      k2HiddenOwnedCycle = Graph.mkGraph (IntMap.fromList
        [ (0, genNode 1 T.Nothing)
        , (1, node (T.GArr 2 3) (T.Just 0) T.Flexible)
        , (2, node (T.GCon "Box" [5]) (T.Just 1) T.Rigid)
        , (5, node (T.GCon "Box" [2]) (T.Just 1) T.Rigid)
        , (3, node (T.GArr 4 6) (T.Just 0) T.Flexible)
        , (4, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
        , (6, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
        ]) IntMap.empty 7
      k2DagSharing = Graph.mkGraph (IntMap.fromList
        [ (0, genNode 1 T.Nothing)
        , (1, node (T.GArr 2 3) (T.Just 0) T.Flexible)
        , (2, node T.GBot (T.Just 0) T.Flexible)
        , (3, node (T.GArr 2 4) (T.Just 0) T.Flexible)
        , (4, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
        ]) IntMap.empty 5
      k2FlexBoundedPolyRet = Graph.mkGraph (IntMap.fromList
        [ (0, genNode 1 T.Nothing)
        , (1, node (T.GArr 2 3) (T.Just 0) T.Flexible)
        , (2, node (T.GCon "Int" []) (T.Just 1) T.Rigid)
        , (3, node (T.GArr 4 4) (T.Just 1) T.Flexible)
        , (4, node T.GBot (T.Just 3) T.Flexible)
        ]) IntMap.empty 5
  check "P1-2: k=1 tail self-loop rejected" False (C.flatArrowSpine k1TailSelfLoop 0 1)
  check "P1-2: k=1 domain self-loop rejected" False (C.flatArrowSpine k1DomSelfLoop 0 1)
  check "P1-2: k=2 back-edge 1->3->1 rejected" False (C.flatArrowSpine k2BackEdge131 0 2)
  check "P1-2: k=2 hidden owned non-spine cycle rejected" False (C.flatArrowSpine k2HiddenOwnedCycle 0 2)
  check "P1-2: k=2 flexible bounded polymorphic return (b >= forall a. a -> a) rejected" False (C.flatArrowSpine k2FlexBoundedPolyRet 0 2)
  check "P1-2: k=2 legitimate DAG sharing (forall a. a -> a -> Int) admitted" True (C.flatArrowSpine k2DagSharing 0 2)
  -- (e) External frontier chain (>300 nodes under outer Gen) truncates at KnownExternal!
  let extChainNodes =
        [ (0, genNode 1 T.Nothing)
        , (1, node (T.GCon "Outer" []) (T.Just 0) T.Rigid)
        , (2, genNode 3 (T.Just 0))
        , (3, node (T.GArr 10 4) (T.Just 2) T.Flexible)
        , (4, node (T.GArr 5 6) (T.Just 2) T.Rigid)
        , (5, node (T.GCon "Int" []) (T.Just 4) T.Rigid)
        , (6, node (T.GCon "Int" []) (T.Just 4) T.Rigid)
        ] ++ [(i, node (T.GArr (i + 1) (i + 1)) (T.Just (if i == 10 then 0 else i - 1)) T.Rigid) | i <- [10..320]]
          ++ [(321, node (T.GCon "Int" []) (T.Just 320) T.Rigid)]
      extChainGraph = Graph.mkGraph (IntMap.fromList extChainNodes) IntMap.empty 322
  check "P1-1: KnownExternal frontier truncates >300-node external chain" True (C.flatArrowSpine extChainGraph 2 2)
  -- (f) 64-arg Int -> ... -> Int (128 structural slots <= 256) passes; wide >256-slot node fails cleanly
  let mkIntSpine n =
        let arrId i = 1 + 2 * i
            domId i = 2 + 2 * i
            retId = 1 + 2 * n
            rows = (0, genNode (arrId 0) T.Nothing)
              : (retId, node (T.GCon "Int" []) (T.Just (arrId (n - 1))) T.Rigid)
              : concat [[ (arrId i, node (T.GArr (domId i) (if i == n - 1 then retId else arrId (i + 1))) (T.Just (if i == 0 then 0 else arrId (i - 1))) (if i == 0 then T.Flexible else T.Rigid))
                        , (domId i, node (T.GCon "Int" []) (T.Just (arrId i)) T.Rigid)
                        ] | i <- [0..n - 1]]
         in Graph.mkGraph (IntMap.fromList rows) IntMap.empty (retId + 1)
      wideGraph = Graph.mkGraph (IntMap.fromList
        ([ (0, genNode 1 T.Nothing)
         , (1, node (T.GArr 2 3) (T.Just 0) T.Flexible)
         , (2, node (T.GCon "Wide" [10..270]) (T.Just 1) T.Rigid)
         , (3, node (T.GArr 4 5) (T.Just 1) T.Rigid)
         , (4, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
         , (5, node (T.GCon "Int" []) (T.Just 3) T.Rigid)
         ] ++ [(i, node (T.GCon "Int" []) (T.Just 2) T.Rigid) | i <- [10..270]])) IntMap.empty 271
  check "P1-1: 64-arg Int spine (128 slots <= 256) admitted" True (C.flatArrowSpine (mkIntSpine 64) 0 64)
  check "P1-1: 65-arg spine rejected by k<=64 cap" False (C.flatArrowSpine (mkIntSpine 65) 0 65)
  check "P1-1: wide >256-slot node rejected by slot budget" False (C.flatArrowSpine wideGraph 0 2)

  -- === 3. P1-2 Zero Premature-Bottom Pre-Scan & All 26 Core Constructors ===
  let T.Right kDs = Data.validateDeclarations
        [ T.DataDecl "F" [] [T.ConstructorDecl "K" [T.Applied "Int" []]]
        , T.DataDecl "Pair2" [] [T.ConstructorDecl "P2" [T.Applied "Int" [], T.Applied "Int" []]]
        , T.DataDecl "Trip3" [] [T.ConstructorDecl "T3" [T.Applied "Int" [], T.Applied "Int" [], T.Applied "Int" []]]
        , T.DataDecl "Two" [] [T.ConstructorDecl "A1" [T.Applied "Int" [], T.Applied "Int" []], T.ConstructorDecl "B1" [T.Applied "Int" [], T.Applied "Int" []]]
        ]
      runStartCore memo term = do
        res <- try (evaluate (case C.startGeneration memo (C.build kDs M.empty T.Nothing M.empty term) of
          T.Left e -> Left (H.unpack e)
          T.Right _ -> Right ())) :: IO (Either ErrorCall (Either String ()))
        case res of
          Left err -> fail ("premature bottom forced: " ++ displayException err)
          Right r -> pure r
      expectGenErr label sub term =
        forM_ [("batched", batchedMemo), ("shared", sharedMemo)] $ \(mName, memo) -> do
          r <- runStartCore memo term
          case r of
            Left msg | sub `isInfixOf` msg -> pure ()
            other -> fail (label ++ " (" ++ mName ++ "): expected error containing " ++ show sub ++ ", got " ++ show other)
  expectGenErr "P1-2: empty CCase does not force scrut" "case has no alternatives"
    (T.CApp (T.CConstructor "K") (T.CCase (error "forced scrut") []))
  expectGenErr "P1-2: wrong-arity CCase does not force scrut" "constructor pattern arity mismatch"
    (T.CApp (T.CConstructor "K") (T.CCase (error "forced scrut") [(T.SConstructorPattern "K" [], T.CInt 1)]))
  expectGenErr "P1-2: duplicate pattern binder in alt 2 does not force alt 1 body" "duplicate pattern variable"
    (T.CApp (T.CConstructor "K") (T.CCase (T.CInt 1)
      [ (T.SConstructorPattern "A1" [T.Just "a", T.Just "b"], error "forced body1")
      , (T.SConstructorPattern "B1" [T.Just "x", T.Just "x"], T.CInt 2)
      ]))
  expectGenErr "P1-2: CGivenScope missing does not force body" "dictionary candidate is out of scope: missing"
    (T.CApp (T.CConstructor "K") (T.CGivenScope ["missing"] (error "forced body")))
  expectGenErr "P1-2: CBindDictionaries [] does not force body" "missing inferred dictionary binders"
    (T.CApp (T.CConstructor "K") (T.CBindDictionaries [] (error "forced body")))
  expectGenErr "P1-2: CWanted Missing does not force later arg" "unknown data type: Missing"
    (T.CApp (T.CApp (T.CConstructor "P2") (T.CWanted "Missing" [])) (error "later"))
  expectGenErr "P1-2: CWantedRefs invalid candidate does not force later arg" "dictionary candidate is out of scope"
    (T.CApp (T.CApp (T.CConstructor "P2") (T.CWantedRefs "F" [(T.GivenEvidence, T.LexicalRef "nope")])) (error "later"))
  expectGenErr "P1-2: CWantedScope lexical ref does not force later arg" "lexical binding in module evidence environment"
    (T.CApp (T.CApp (T.CConstructor "P2") (T.CWantedScope "F" (T.CandidateEnvironment (T.ModuleScope (V.fromInt 0)) [(T.InstanceEvidence, T.LexicalRef "bad")]))) (error "later"))
  expectGenErr "P1-2: invalid CDeclScope does not force later arg" "declaration scope requires a matching top-level binder"
    (T.CApp (T.CApp (T.CConstructor "P2") (T.CDeclScope [] (T.CInt 1))) (error "later"))
  expectGenErr "P1-2: CLam scope restores on exit before later arg" "unbound variable: x"
    (T.CApp (T.CApp (T.CApp (T.CConstructor "T3") (T.CLam "x" (T.CVar "x"))) (T.CVar "x")) (error "later"))
  expectGenErr "P1-2: CChecked does not force inner SExpr" "unbound variable: nope"
    (T.CApp (T.CApp (T.CConstructor "P2") (T.CVar "nope")) (T.CChecked (T.SCon "Int" []) (error "forced sexpr")))
  expectGenErr "CChecked embeds a forall before inspecting the expression" "unbound annotation type variable: missing"
    (T.CChecked (T.SForall T.Flexible "t" T.SBottom (T.STVar "missing")) (error "forced sexpr"))
  let badEnv = T.CandidateEnvironment (T.ModuleScope (V.fromInt 0)) [(T.InstanceEvidence, T.LexicalRef "bad")]
  expectGenErr "CChecked validates scoped candidates before the dictionary name" "lexical binding in module evidence environment"
    (T.CChecked (T.SForall T.Flexible "t" T.SBottom (T.STVar "t")) (T.SWantedScope (error "dict") badEnv))
  -- P1-1: preserve original Left validation order before touching lazy pattern fields / dict name
  expectGenErr "P1-1: CCase missing ctor does not force lazy SConstructorPattern fields" "unknown data constructor: Missing"
    (T.CApp (T.CConstructor "K") (T.CCase (T.CInt 0) [(T.SConstructorPattern "Missing" (error "fields"), T.CInt 1)]))
  expectGenErr "P1-1: CCase missing ctor does not force lazy SLocalConstructorPattern fields" "unknown data constructor: Missing"
    (T.CApp (T.CConstructor "K") (T.CCase (T.CInt 0) [(T.SLocalConstructorPattern "Missing" (error "fields"), T.CInt 1)]))
  expectGenErr "P1-1: CCase duplicate ctor does not force lazy fields" "duplicate constructor alternative"
    (T.CApp (T.CConstructor "K") (T.CCase (T.CInt 0) [(T.SConstructorPattern "K" (error "fields"), T.CInt 1), (T.SConstructorPattern "K" [], T.CInt 2)]))
  expectGenErr "P1-1: CWantedScope lexical ref does not force lazy dict name" "lexical binding in module evidence environment"
    (T.CApp (T.CConstructor "K") (T.CWantedScope (error "dict") (T.CandidateEnvironment (T.ModuleScope (V.fromInt 0)) [(T.InstanceEvidence, T.LexicalRef "bad")])))
  -- R3 P1-1a: CWantedScope validates all ref forms before touching first DeclRef slot
  expectGenErr "R3 P1-1a: CWantedScope checks all isDeclarationRef before first DeclRef slot" "lexical binding in module evidence environment"
    (T.CApp (T.CConstructor "K")
      (T.CDeclScope [V.fromInt 0]
        (T.CLam "x"
          (T.CWantedScope "F"
            (T.CandidateEnvironment T.GlobalScope
              [ (T.InstanceEvidence, T.DeclRef (error "slot") "x")
              , (T.InstanceEvidence, T.LexicalRef "bad")
              ])))))
  -- R3 P1-1b: SLocalConstructorPattern validates all hints before touching any slot
  expectGenErr "R3 P1-1b: SLocalConstructorPattern checks all hints before first slot" "duplicate pattern variable"
    (T.CApp (T.CConstructor "K")
      (T.CCase (T.CInt 0)
        [ ( T.SLocalConstructorPattern "T3"
              [ T.Just (T.Binder (error "slot") "a")
              , T.Just (T.Binder (V.fromInt 1) "b")
              , T.Just (T.Binder (V.fromInt 2) "b")
              ]
          , T.CInt 1
          )
        ]))
  -- R3 P1-1c: current BindingEnv RecursiveMono takes precedence over imported evidence table
  forM_ [("batched", batchedMemo), ("shared", sharedMemo)] $ \(mName, memo) -> do
    let impEv = M.fromList C.compareRefSlot [(V.fromInt 0, (T.XName 777 "imp", T.XCon "F" []))]
        recEnv = C.BindingEnv M.empty (M.fromList C.compareRefSlot [(V.fromInt 0, T.RecursiveMono (T.XName 778 "rec") 0 0)])
        term = T.CApp
          (T.CApp (T.CConstructor "P2")
            (T.CWantedScope "F" (T.CandidateEnvironment (T.ModuleScope (V.fromInt 0)) [(T.InstanceEvidence, T.DeclRef (V.fromInt 0) "d")])))
          (error "later")
    res <- try (evaluate (case C.startGeneration memo (C.buildInWithEvidence impEv kDs M.empty T.Nothing recEnv term) of
      T.Left e -> Left (H.unpack e)
      T.Right _ -> Right ())) :: IO (Either ErrorCall (Either String ()))
    case res of
      Left err -> fail ("R3 P1-1c (" ++ mName ++ "): premature bottom forced: " ++ displayException err)
      Right (Left msg) | "recursive dictionary interfaces require an explicit signature" `isInfixOf` msg -> pure ()
      other -> fail ("R3 P1-1c (" ++ mName ++ "): expected RecursiveMono error, got " ++ show other)
  -- R4 P1-1d/e/f: CDeclScope / CWantedScope immediate fallback + lazy addScanLocal (all 3 R3 counterexamples + bonus)
  expectGenErr "R4 P1-1d: CDeclScope [error slot] with missing wanted falls back without forcing slot" "unknown data type: Missing"
    (T.CApp (T.CConstructor "K")
      (T.CDeclScope [error "slot"]
        (T.CLam "x" (T.CWantedScope "Missing" (T.CandidateEnvironment T.GlobalScope [])))))
  expectGenErr "R4 P1-1e: CLocalLambda (error binder) with invalid CWantedScope falls back without forcing binder" "lexical binding in module evidence environment"
    (T.CApp (T.CConstructor "K")
      (T.CLocalLambda (error "binder")
        (T.CWantedScope "F" (T.CandidateEnvironment T.GlobalScope [(T.InstanceEvidence, T.LexicalRef "bad")]))))
  expectGenErr "R4 P1-1f: CLocalLambda (error binder) with unknown constructor does not force binder" "unknown data constructor: Missing"
    (T.CApp (T.CConstructor "K")
      (T.CLocalLambda (error "binder") (T.CConstructor "Missing")))
  let i0 = V.fromInt 0
      w d i = T.CWantedScope d (T.CandidateEnvironment T.GlobalScope
                [(T.InstanceEvidence, T.DeclRef i "x")])
  expectGenErr "R4 P1-1g: owner filled by preceding operand" "unknown data type: Missing"
    (T.CDeclScope [i0] (T.CLam "x"
      (T.CApp (T.CApp (T.CConstructor "P2") (w "F" i0))
              (w "Missing" (error "cached slot")))))
  -- R5 P1: non-frozen caller-supplied Poly source stays lazy in both empty and non-empty frozen scopes
  forM_ [("batched", batchedMemo), ("shared", sharedMemo)] $ \(mName, memo) -> do
    let badPolyLocals = M.fromList H.v_compareString [("f", T.Poly (T.XName 901 "f") (error "source"))]
        runBadPoly term = try (evaluate (case C.startGeneration memo (C.build kDs M.empty T.Nothing badPolyLocals term) of
          T.Left e -> Left (H.unpack e)
          T.Right _ -> Right ())) :: IO (Either ErrorCall (Either String ()))
    -- (a) Exact R4 audit counterexample (empty frozen inventory)
    resEmpty <- runBadPoly (T.CApp (T.CVar "f") (T.CCase (T.CInt 0) []))
    case resEmpty of
      Left err -> fail ("R5 P1-a (" ++ mName ++ "): premature bottom forced: " ++ displayException err)
      Right (Left msg) | "case has no alternatives" `isInfixOf` msg -> pure ()
      other -> fail ("R5 P1-a (" ++ mName ++ "): expected empty-case error, got " ++ show other)
    -- (b) Non-empty frozen inventory (via preceding CRec) + failing CCase operand
    resNonEmptyFail <- runBadPoly
      (T.CRec [(T.LexicalRef "g", T.InferRecursive, T.CLam "x" (T.CVar "x"))]
        (T.CApp (T.CVar "f") (T.CCase (T.CInt 0) [])))
    case resNonEmptyFail of
      Left err -> fail ("R5 P1-b (" ++ mName ++ "): premature bottom forced: " ++ displayException err)
      Right (Left msg) | "case has no alternatives" `isInfixOf` msg -> pure ()
      other -> fail ("R5 P1-b (" ++ mName ++ "): expected empty-case error, got " ++ show other)
    -- (c) Non-empty frozen inventory (via preceding CRec) + flush-free non-simpleOperand CLam arg
    resNonEmptyOk <- runBadPoly
      (T.CRec [(T.LexicalRef "g", T.InferRecursive, T.CLam "x" (T.CVar "x"))]
        (T.CApp (T.CVar "f") (T.CLam "y" (T.CInt 0))))
    case resNonEmptyOk of
      Left err -> fail ("R5 P1-c (" ++ mName ++ "): premature bottom forced: " ++ displayException err)
      Right (Right ()) -> pure ()
      other -> fail ("R5 P1-c (" ++ mName ++ "): expected Right without forcing source, got " ++ show other)
  -- (d) Shadowing a frozen CRec binding (by CLam / CLet / CCase) must clear its frozen entry
  forM_
    [ ("CLam", T.CLam "g" (T.CApp (T.CApp (T.CVar "g") (T.CBool H.True)) (T.CBool H.False)))
    , ("CLet", T.CLet "g" (T.CLam "x" (T.CLam "y" (T.CVar "x")))
        (T.CApp (T.CApp (T.CVar "g") (T.CBool H.True)) (T.CBool H.False)))
    , ("CCase", T.CCase (T.CLam "x" (T.CLam "y" (T.CVar "x")))
        [(T.SDefaultPattern (T.Just "g"), T.CApp (T.CApp (T.CVar "g") (T.CBool H.True)) (T.CBool H.False))])
    ] $ \(shName, shBody) -> do
      let shadowTerm =
            T.CRec
              [(T.LexicalRef "g", T.InferRecursive, T.CLam "a" (T.CLam "b" (T.CApp (T.CApp (T.CPrimitive T.PAddInt) (T.CVar "a")) (T.CVar "b"))))]
              shBody
      case ( C.startGenerationWithCache batchedMemo (C.build Data.emptyDataEnv M.empty T.Nothing M.empty shadowTerm)
           , C.startGenerationWithCache sharedMemo (C.build Data.emptyDataEnv M.empty T.Nothing M.empty shadowTerm)
           ) of
        (T.Right (tB, genB, cacheB), T.Right (tS, genS, cacheS)) -> do
          check ("R5 P1-d (" ++ shName ++ "): shadowed frozen CRec g does not fire k>=2 SpineVariable") True
            (null [() | (T.SpineVariable _ _, n) <- spineCollectSpines tB, n >= 2])
          (_, irB, _) <- spineSolveAndElaborate ("R5 P1-d (" ++ shName ++ ", batched)") cacheB genB tB
          (_, irS, _) <- spineSolveAndElaborate ("R5 P1-d (" ++ shName ++ ", shared)") cacheS genS tS
          check ("R5 P1-d (" ++ shName ++ "): Batched vs Shared alpha-equivalent erased IR") True
            (spineAlphaEqIR Map.empty Map.empty irB irS)
        (bRes, sRes) -> fail ("R5 P1-d (" ++ shName ++ "): generation failed: batched=" ++ show (case bRes of T.Left e -> Left (H.unpack e); T.Right _ -> Right ()) ++ ", shared=" ++ show (case sRes of T.Left e -> Left (H.unpack e); T.Right _ -> Right ()))
  -- R6 P1-1: Frozen insertion stays namespace-lazy (never forces unrelated shadowed lexical name)
  forM_ [("batched", batchedMemo), ("shared", sharedMemo)] $ \(mName, memo) -> do
    let p11Term =
          T.CRec [(T.LexicalRef "g", T.InferRecursive, T.CInt 0)]
            (T.CLam (error "name")
              (T.CRec [(T.LexicalRef "h", T.InferRecursive, T.CInt 0)]
                (T.CApp (T.CGlobal (V.fromInt 0) "missing") (T.CInt 0))))
    res11 <- try (evaluate (case C.startGeneration memo (C.build Data.emptyDataEnv M.empty T.Nothing M.empty p11Term) of
      T.Left e -> Left (H.unpack e)
      T.Right _ -> Right ())) :: IO (Either ErrorCall (Either String ()))
    case res11 of
      Left err -> fail ("R6 P1-1 (" ++ mName ++ "): premature bottom forced: " ++ displayException err)
      Right (Left msg) | "unbound variable: missing" `isInfixOf` msg -> pure ()
      other -> fail ("R6 P1-1 (" ++ mName ++ "): expected unbound variable missing, got " ++ show other)
  -- R6 P1-2: Frozen polySpine hit preserves original BindingEnv lookup demand (bindLocal bottom)
  forM_ [("batched", batchedMemo), ("shared", sharedMemo)] $ \(mName, memo) -> do
    let p12Term =
          T.CRec [(T.LexicalRef "g", T.InferRecursive, T.CLam "x" (T.CVar "x"))]
            (T.CLocalLambda (error "binder")
              (T.CApp (T.CVar "g") (T.CInt 0)))
    res12 <- try (evaluate (case C.startGeneration memo (C.build Data.emptyDataEnv M.empty T.Nothing M.empty p12Term) of
      T.Left e -> Left (H.unpack e)
      T.Right _ -> Right ())) :: IO (Either ErrorCall (Either String ()))
    case res12 of
      Left err | "binder" `isInfixOf` displayException err -> pure ()
      other -> fail ("R6 P1-2 (" ++ mName ++ "): expected binder error matching base, got " ++ show other)
  -- R6 P1-3: Unvalidated DataEnv constructor fields validated before flushFreeOperands scans later args
  do
    let badDecls =
          [ T.DataDecl "BadT" [] [T.ConstructorDecl "BadK" [T.Parameter "a"]]
          , T.DataDecl "BadT2" [] [T.ConstructorDecl "BadK2" [T.Parameter "a", error "later field"]]
          , T.DataDecl "BadTQ" [] [T.ConstructorDecl "BadKQ" [T.Quantified "b" T.Star (T.Parameter "a"), error "later field"]]
          , T.DataDecl "GoodP" ["x", "y"] [T.ConstructorDecl "GoodP2" [T.Parameter "x", T.Parameter "y"]]
          ]
        badDs =
          T.DataEnv
            (Data.extendDatatypes Data.builtinDatatypes badDecls)
            (Data.extendConstructors Data.builtinConstructors badDecls)
            Data.primitiveKinds
        checkBadCtor lbl expected term =
          forM_ [("batched", batchedMemo), ("shared", sharedMemo)] $ \(mName, memo) -> do
            res <- try (evaluate (case C.startGeneration memo (C.build badDs M.empty T.Nothing M.empty term) of
              T.Left e -> Left (H.unpack e)
              T.Right _ -> Right ())) :: IO (Either ErrorCall (Either String ()))
            case res of
              Left err -> fail (lbl ++ " (" ++ mName ++ "): premature bottom forced: " ++ displayException err)
              Right (Left msg) | expected `isInfixOf` msg -> pure ()
              other -> fail (lbl ++ " (" ++ mName ++ "): expected " ++ show expected ++ ", got " ++ show other)
    checkBadCtor "R6 P1-3a: head CConstructor field error before later arg" "unbound annotation type variable: a"
      (T.CApp (T.CConstructor "BadK") (error "later"))
    checkBadCtor "R6 P1-3b: embedded CConstructor arg field error before later arg" "unbound annotation type variable: a"
      (T.CApp (T.CApp (T.CConstructor "GoodP2") (T.CConstructor "BadK")) (error "later"))
    checkBadCtor "R6 P1-3c: embedded CCase constructor field error before later arg" "unbound data type parameter: a"
      (T.CApp (T.CApp (T.CConstructor "GoodP2")
        (T.CCase (T.CInt 0) [(T.SConstructorPattern "BadK" [T.Just "x"], T.CInt 1)]))
        (error "later"))
    -- R7 P1: CCase constructor-pattern pre-scan validates fields sequentially (matches patternField)
    checkBadCtor "R7 P1-a: SConstructorPattern Parameter field 1 error before field 2 bottom" "unbound data type parameter: a"
      (T.CApp (T.CApp (T.CConstructor "GoodP2")
        (T.CCase (T.CInt 0) [(T.SConstructorPattern "BadK2" [T.Just "x", T.Just "y"], T.CInt 1)]))
        (T.CInt 0))
    checkBadCtor "R7 P1-b: SLocalConstructorPattern Parameter field 1 error before field 2 bottom" "unbound data type parameter: a"
      (T.CApp (T.CApp (T.CConstructor "GoodP2")
        (T.CCase (T.CInt 0)
          [(T.SLocalConstructorPattern "BadK2"
              [T.Just (T.Binder (V.fromInt 0) "x"), T.Just (T.Binder (V.fromInt 1) "y")],
            T.CInt 1)]))
        (T.CInt 0))
    checkBadCtor "R7 P1-c: SConstructorPattern Quantified field 1 error before field 2 bottom" "unbound data type parameter: a"
      (T.CApp (T.CApp (T.CConstructor "GoodP2")
        (T.CCase (T.CInt 0) [(T.SConstructorPattern "BadKQ" [T.Just "x", T.Just "y"], T.CInt 1)]))
        (T.CInt 0))
    checkBadCtor "R7 P1-d: SLocalConstructorPattern Quantified field 1 error before field 2 bottom" "unbound data type parameter: a"
      (T.CApp (T.CApp (T.CConstructor "GoodP2")
        (T.CCase (T.CInt 0)
          [(T.SLocalConstructorPattern "BadKQ"
              [T.Just (T.Binder (V.fromInt 0) "x"), T.Just (T.Binder (V.fromInt 1) "y")],
            T.CInt 1)]))
        (T.CInt 0))
    -- R8 P1: CCase shares first owner's parameter scope across conflicting unvalidated DataDecls
    let conflictDecls =
          [ T.DataDecl "BadT" [] [T.ConstructorDecl "K1" []]
          , T.DataDecl "BadT" ["a"] [T.ConstructorDecl "K2" [T.Parameter "a", error "later field"]]
          , T.DataDecl "GoodP" ["x", "y"] [T.ConstructorDecl "GoodP2" [T.Parameter "x", T.Parameter "y"]]
          ]
        conflictDs =
          T.DataEnv
            (Data.extendDatatypes Data.builtinDatatypes conflictDecls)
            (Data.extendConstructors Data.builtinConstructors conflictDecls)
            Data.primitiveKinds
        checkConflict lbl expected term =
          forM_ [("batched", batchedMemo), ("shared", sharedMemo)] $ \(mName, memo) -> do
            res <- try (evaluate (case C.startGeneration memo (C.build conflictDs M.empty T.Nothing M.empty term) of
              T.Left e -> Left (H.unpack e)
              T.Right _ -> Right ())) :: IO (Either ErrorCall (Either String ()))
            case res of
              Left err -> fail (lbl ++ " (" ++ mName ++ "): premature bottom forced: " ++ displayException err)
              Right (Left msg) | expected `isInfixOf` msg -> pure ()
              other -> fail (lbl ++ " (" ++ mName ++ "): expected " ++ show expected ++ ", got " ++ show other)
    checkConflict "R8 P1-a: SConstructorPattern uses shared first owner scope before field 2 bottom" "unbound data type parameter: a"
      (T.CApp (T.CApp (T.CConstructor "GoodP2")
        (T.CCase (T.CInt 0)
          [ (T.SConstructorPattern "K1" [], T.CInt 1)
          , (T.SConstructorPattern "K2" [T.Just "x", T.Just "y"], T.CInt 2)
          ]))
        (T.CInt 0))
    checkConflict "R8 P1-b: SLocalConstructorPattern uses shared first owner scope before field 2 bottom" "unbound data type parameter: a"
      (T.CApp (T.CApp (T.CConstructor "GoodP2")
        (T.CCase (T.CInt 0)
          [ (T.SLocalConstructorPattern "K1" [], T.CInt 1)
          , (T.SLocalConstructorPattern "K2"
              [T.Just (T.Binder (V.fromInt 0) "x"), T.Just (T.Binder (V.fromInt 1) "y")],
            T.CInt 2)
          ]))
        (T.CInt 0))
  -- Exact 63 / 64 / 65 atomic-arg boundary on a 65-field constructor (plus poison arg 65!)
  let T.Right bigDs = Data.validateDeclarations
        [T.DataDecl "Big65" [] [T.ConstructorDecl "MkBig65" (replicate 65 (T.Applied "Int" []))]]
      mkBigCall n = Std.foldlStrict T.CApp (T.CConstructor "MkBig65") (replicate n (T.CInt 1))
      checkBigSpine n expectSpine = case C.startGeneration batchedMemo (C.build bigDs M.empty T.Nothing M.empty (mkBigCall n)) of
        T.Left e -> fail ("big65(" ++ show n ++ ") failed: " ++ H.unpack e)
        T.Right (typed, _) ->
          let hit = case C.form typed of T.FApplySpine (T.SpineConstructor _ _) args -> length args == n; _ -> False
           in check ("P1-2: exact atomic-arg boundary (batched) n=" ++ show n) expectSpine hit
  checkBigSpine 63 True
  checkBigSpine 64 True
  checkBigSpine 65 False
  -- SharedEnvironments (error-replay fallback) stays on exact legacy binary FApply for CConstructor
  case C.startGeneration sharedMemo (C.build bigDs M.empty T.Nothing M.empty (mkBigCall 3)) of
    T.Left e -> fail ("shared big65(3) failed: " ++ H.unpack e)
    T.Right (typed, _) ->
      check "P1-3: SharedEnvironments replay keeps binary FApply for CConstructor" True
        (case C.form typed of T.FApply _ _ _ _ -> True; _ -> False)
  -- Poison arg 65 must not be forced when arg 1 is unbound (early error) or budget exceeded at 65
  do
    res <- try (evaluate (case C.startGeneration batchedMemo (C.build bigDs M.empty T.Nothing M.empty
      (Std.foldlStrict T.CApp (T.CConstructor "MkBig65") (T.CVar "miss" : replicate 63 (T.CInt 1) ++ [error "forced arg65"]))) of
        T.Left e -> Left (H.unpack e)
        T.Right _ -> Right ())) :: IO (Either ErrorCall (Either String ()))
    case res of
      Left err -> fail ("premature bottom forced on arg65: " ++ displayException err)
      Right (Left msg) | "unbound variable: miss" `isInfixOf` msg -> pure ()
      other -> fail ("P1-2: 65-arg overflow unexpected: " ++ show other)

  -- === 4. P1-3 Legacy k=1, ProjectCase P0-SPINE-ORDER, Frozen Flexible Multi-Arg, First Error ===
  -- Legacy k=1 manual runGeneration Shared still produces FApplySpine (SpineVariable _ _) [_]
  let T.Right (legacyTyped, _) = C.runGeneration sharedMemo
        (C.build Data.emptyDataEnv M.empty T.Nothing M.empty (T.CLet "f" (T.CLam "x" (T.CVar "x")) (T.CApp (T.CVar "f") (T.CInt 3))))
        (C.Generation Graph.emptyGraph [] [])
      legacyHit = case C.form legacyTyped of
        T.FBinding _ _ (T.Typed _ (T.FApplySpine (T.SpineVariable _ _) [_])) _ -> True
        _ -> False
  check "P1-3: legacy k=1 manual runGeneration Shared emits unary FApplySpine" True legacyHit
  -- Corrected P0-SPINE-ORDER positive & negative controls (incl. preceding recursive flush -> ContinueFileGraph!)
  let p0OrderPos = unlines
        [ "data Foo a = MkFoo a"
        , "pre x = x"
        , "f :: Foo (forall a. a -> a) -> Int -> Int"
        , "f _ n = n"
        , "\\x -> f x (case x of { MkFoo h -> let n = h 1 in if h True then n else 0 })"
        ]
      p0OrderNeg = unlines
        [ "data Foo a = MkFoo a"
        , "pre x = x"
        , "fSwapped :: Int -> Foo (forall a. a -> a) -> Int"
        , "fSwapped n _ = n"
        , "\\x -> fSwapped (case x of { MkFoo h -> let n = h 1 in if h True then n else 0 }) x"
        ]
  _ <- compareFileAndRef "P1-3: P0-SPINE-ORDER positive (ContinueFileGraph)" p0OrderPos >>= \r -> case r of
    Right _ -> pure ()
    Left err -> fail ("P0-SPINE-ORDER positive should succeed, got: " ++ show err)
  _ <- compareFileAndRef "P1-3: P0-SPINE-ORDER swapped negative" p0OrderNeg >>= \r -> case r of
    Left _ -> pure ()
    Right _ -> fail "P0-SPINE-ORDER swapped negative should fail"
  -- Real frozen-head ContinueFileGraph test: preceding recursive group yields FlushedSolver
  -- with >=256 prior nodes, trailing frozen k=2 call adds <=1/4 nodes, prepareContinuation succeeds,
  -- and continueFileGraph matches SeparateEnvironments!
  let continueSrc = unlines
        ( ["h" ++ show i ++ " x = if eqInt x 0 then " ++ show i ++ " else h" ++ show i ++ " (subInt x 1)" | i <- [1..35 :: Int]]
          ++ [ "f2 x y = if eqInt x 0 then y else f2 (subInt x 1) (addInt y 1)"
             , "f2 0 7"
             ]
        )
  (contProg, _) <- parseProg continueSrc
  _ <- compareFileAndRef "P1-3: real frozen-head ContinueFileGraph" continueSrc >>= \r -> case r of
    Right _ -> pure ()
    Left err -> fail ("continueSrc failed: " ++ show err)
  case C.generateUncheckedProgramWithCacheUsing False batchedMemo contProg of
    T.Left e -> fail ("continueSrc gen failed: " ++ H.unpack e)
    T.Right (csCont, cacheCont) -> do
      check "P1-3 ContinueFileGraph: frozen f2 0 7 emits FApplySpine k=2" True
        (any (\x -> isVarSpine x && snd x == 2) (collectSpines (C.skeleton csCont)))
      case cacheCont of
        C.FlushedSolver prev _ exps -> do
          let prevCount = IntMap.size (Graph.nodes (Solver.solverGraph prev))
              addedCount = IntMap.size (Graph.nodes (C.initialGraph csCont)) - prevCount
          check "P1-3 ContinueFileGraph: FlushedSolver prior node count >= 256" True (prevCount >= 256)
          check "P1-3 ContinueFileGraph: added nodes >= 0 and <= prior / 4" True (addedCount >= 0 && addedCount * 4 <= prevCount)
          case Solver.prepareContinuation prev exps (C.initialGraph csCont) of
            T.Left e -> fail ("P1-3 ContinueFileGraph: prepareContinuation failed: " ++ H.unpack e)
            T.Right _ -> pure ()
          case Solver.continueFileGraph prev exps (C.initialGraph csCont) (C.equalities csCont) (C.solveSteps csCont) of
            T.Left e -> fail ("P1-3 ContinueFileGraph: continueFileGraph failed: " ++ H.unpack e)
            T.Right s -> case Solver.finishNormalized s of
              T.Left e -> fail ("P1-3 ContinueFileGraph: finishNormalized failed: " ++ H.unpack e)
              T.Right _ -> pure ()
        C.NoFlushCache -> fail "P1-3 ContinueFileGraph: expected non-empty FlushedSolver cache"
  -- Real frozen multi-arg Flexible curried positive control (post-flush recursive EXPORT!) + ContinueFileGraph
  let flexCurriedSrc = unlines
        [ "data Tag = TagA"
        , "data Triple a b c = MkTriple a b c"
        , "g n x y z = if eqInt n 0 then MkTriple x y z else g (subInt n 1) x y z"
        , "part = g 0 1 True"
        , "full = g 0 1 True TagA"
        , "full"
        ]
  (flexProg, _) <- parseProg flexCurriedSrc
  _ <- compareFileAndRef "Acceptance-1: frozen post-flush Flexible curried spine" flexCurriedSrc >>= \r -> case r of
    Right _ -> pure ()
    Left err -> fail ("flexCurriedSrc failed: " ++ show err)
  case C.generateProgramWith batchedMemo flexProg of
    T.Left e -> fail (H.unpack e)
    T.Right cs -> do
      let sp = collectSpines (C.skeleton cs)
      check "Acceptance-1: frozen EXPORT curried 4-arg call hits FApplySpine k=4 (batched)" True
        (any (\x -> isVarSpine x && snd x == 4) sp)
      check "Acceptance-1: frozen EXPORT curried 3-arg partial call hits FApplySpine k=3 (batched)" True
        (any (\x -> isVarSpine x && snd x == 3) sp)
      check "Acceptance-1: saturated MkTriple 3-arg hits SpineConstructor k=3 (batched)" True
        (any (\x -> isCtorSpine "MkTriple" x && snd x == 3) sp)
  -- SharedEnvironments error-replay path keeps exact original binary FApply (zero k>=2)
  case C.generateFileProgram flexProg of
    T.Left e -> fail (H.unpack e)
    T.Right cs ->
      check "P1-3: SharedEnvironments replay keeps zero k>=2 FApplySpine" False
        (any (\x -> snd x >= 2) (collectSpines (C.skeleton cs)))
  -- Non-recursive local let (LOCAL_LET) must NOT be promoted to frozen k>=2 even under batchedMemo
  let localLetSrc = unlines
        [ "data Triple a b c = MkTriple a b c"
        , "let g = \\x -> \\y -> \\z -> MkTriple x y z in g 1 2 3"
        ]
  (localProg, _) <- parseProg localLetSrc
  _ <- compareFileAndRef "P0-2: LOCAL_LET stays non-frozen" localLetSrc
  case C.generateProgramWith batchedMemo localProg of
    T.Left e -> fail (H.unpack e)
    T.Right cs ->
      check "P0-2: LOCAL_LET does not fire FApplySpine k>=2" False
        (any (\x -> isVarSpine x && snd x >= 2) (collectSpines (C.skeleton cs)))
  -- Frozen 8-nested in-budget positive control vs >64-node overflow negative control (recursive EXPORT!)
  let frozenNestSrc n = unlines
        [ "idF x = if eqInt 1 1 then x else idF x"
        , iterate (\s -> "idF (" ++ s ++ ")") "3" !! n
        ]
  forM_ [(8, True), (70, False)] $ \(depth, expectHit) -> do
    (p, _) <- parseProg (frozenNestSrc depth)
    _ <- compareFileAndRef ("Acceptance-1: frozen nest depth=" ++ show depth) (frozenNestSrc depth)
    case C.generateProgramWith batchedMemo p of
      T.Left e -> fail (H.unpack e)
      T.Right cs -> do
        let outermostMain (T.Typed _ form) = case form of
              T.FRecursive _ body _ -> outermostMain body
              T.FBinding _ _ body _ -> outermostMain body
              other -> other
            hit = case outermostMain (C.skeleton cs) of
              T.FApplySpine (T.SpineVariable _ _) [_] -> True
              _ -> False
        check ("Acceptance-1: frozen nest outer call depth=" ++ show depth) expectHit hit
  -- True rank-2 Rigid return end-to-end program (must typecheck and match ref)
  let rank2ProgSrc = unlines
        [ "f :: Int -> (forall b. b -> b)"
        , "f _ = \\x -> x"
        , "f 1 2"
        ]
  _ <- compareFileAndRef "P1-1: rank-2 Rigid return end-to-end" rank2ProgSrc >>= \r -> case r of
    Right _ -> pure ()
    Left err -> fail ("rank2ProgSrc failed: " ++ show err)
  -- First-error parity across file pretty, file raw, and Separate reference
  forM_
    [ ("first-error arg1 mismatch", "data Box a = MkBox a\nf :: Int -> Int -> Int\nf x y = addInt x y\nf True (addInt 1 (MkBox 1))")
    , ("first-error arg1 nested mismatch", "data Box a = MkBox a\nf :: Int -> Int -> Int\nf x y = addInt x y\nf (addInt 1 (MkBox 1)) True")
    , ("first-error over-applied", "data Box a = MkBox a\nf :: Int -> Int\nf x = x\nf (addInt 1 (MkBox 1)) True")
    , ("first-error arg1 nested case mismatch", "data Box a = MkBox a\nf :: Int -> Int -> Int\nf x y = addInt x y\nf (case MkBox 1 of { MkBox n -> addInt n (MkBox 2) }) True")
    ] $ \(lbl, src) -> do
      res <- compareFileAndRef ("P1-3: " ++ lbl) src
      case res of
        Left _ -> pure ()
        Right _ -> fail (lbl ++ " should fail")

  -- === 5. P1-2 & P1-4 Constructor Matrix (Pre-Normalization Rigid Flag + Rank-2 Fields) ===
  -- (a) data F = K Int Int: partial K 1 and saturated K 1 2 MUST have Rigid root BEFORE normalization!
  forM_ [("partial K 1", "data F = K Int Int\nK 1", 1), ("saturated K 1 2", "data F = K Int Int\nK 1 2", 2)] $ \(lbl, src, k) -> do
    (prog, _) <- parseProg src
    _ <- compareFileAndRef ("P1-2: " ++ lbl) src
    T.Right (csFile, cache) <- pure (C.generateUncheckedProgramWithCacheUsing False batchedMemo prog)
    T.Right csRef <- pure (C.generateProgram prog)
    check ("P1-2: " ++ lbl ++ " hits SpineConstructor k=" ++ show k) True
      (any (\x -> isCtorSpine "K" x && snd x == k) (collectSpines (C.skeleton csFile)))
    -- Solve WITHOUT calling finishNormalized to inspect pre-normalization root flag!
    let solveRaw cacheIn cs = case cacheIn of
          C.NoFlushCache -> Solver.solveFileGraph (C.initialGraph cs) (C.equalities cs) (C.solveSteps cs)
          C.FlushedSolver prev _ exps -> Solver.continueFileGraph prev exps (C.initialGraph cs) (C.equalities cs) (C.solveSteps cs)
    T.Right sFile <- pure (solveRaw cache csFile)
    T.Right sRef <- pure (Solver.solveGenerated (C.initialGraph csRef) (C.equalities csRef) (C.solveSteps csRef))
    let rootFlag s cs =
          let g = Solver.solverGraph s
              r = Graph.resolve g (Graph.genRoot g (Graph.resolve g (C.generalization (C.skeleton cs))))
           in Graph.flag (Graph.nodeAt g r)
    check ("P1-2: " ++ lbl ++ " pre-normalization root flag is Rigid") True (Graph.equalFlag T.Rigid (rootFlag sFile csFile))
    check ("P1-2: " ++ lbl ++ " pre-normalization root flag matches ref") True (Graph.equalFlag (rootFlag sRef csRef) (rootFlag sFile csFile))
  -- (b) Full constructor field matrix (supplied & remaining positions)
  forM_
    [ ("PolyBox pos", "data PolyBox = MkPolyBox (forall a. a -> a)\nMkPolyBox (\\x -> x)", Just True)
    , ("PolyBox neg", "data PolyBox = MkPolyBox (forall a. a -> a)\nMkPolyBox (\\x -> addInt x 1)", Just False)
    , ("PolyBox partial pos", "data Poly2 = MkPoly2 Int (forall a. a -> a)\n(MkPoly2 1) (\\x -> x)", Just True)
    , ("PolyBox partial neg", "data Poly2 = MkPoly2 Int (forall a. a -> a)\n(MkPoly2 1) (\\x -> addInt x 1)", Just False)
    , ("Pair a a shared pos", "data Same a = MkSame a a\nMkSame 1 2", Just True)
    , ("Pair a a shared neg", "data Same a = MkSame a a\nMkSame 1 True", Just False)
    , ("quantifier shadowing", "data Shad a = MkShad (forall a. a -> a) a\nMkShad (\\x -> x) 42", Just True)
    , ("swapped forall supplied (must match ref rejection, no extra admission)", "data Swap = MkSwap (forall a b. b -> a -> b) Int\nMkSwap (\\x y -> x) 1", Just False)
    , ("swapped forall remaining (must match ref)", "data Swap2 = MkSwap2 Int (forall a b. b -> a -> b)\n(MkSwap2 1) (\\x y -> x)", Just False)
    , ("vacuous forall supplied (must match ref)", "data Vac = MkVac (forall a. Int) Int\nMkVac 1 2", Nothing)
    , ("vacuous forall remaining (must match ref)", "data Vac2 = MkVac2 Int (forall a. Int)\n(MkVac2 1) 2", Nothing)
    , ("forall a. a partial (must match ref)", "data EmptyF = MkEmptyF Int (forall a. a)\nMkEmptyF 1", Nothing)
    , ("higher-kind Wrap supplied (must match ref)", "data Wrap (f :: * -> *) = MkWrap (forall a. f a -> f a) Int\ndata Box a = MkBox a\nMkWrap (\\x -> x) 1", Nothing)
    , ("higher-kind Wrap remaining (must match ref)", "data Wrap2 (f :: * -> *) = MkWrap2 Int (forall a. f a -> f a)\ndata Box a = MkBox a\n(MkWrap2 1) (\\x -> x)", Nothing)
    ] $ \(lbl, src, expectOk) -> do
      res <- compareFileAndRef ("P1-2: " ++ lbl) src
      case (expectOk, res) of
        (Nothing, _) -> pure ()
        (Just True, Right _) -> pure ()
        (Just False, Left (_, msg)) ->
          if lbl == "PolyBox neg" || lbl == "PolyBox partial neg"
            then check (lbl ++ " reports rigid/protected") True ("rigid or protected" `isInfixOf` msg)
            else pure ()
        (Just True, Left err) -> fail ("P1-2 " ++ lbl ++ " expected success, got: " ++ show err)
        (Just False, Right _) -> fail ("P1-2 " ++ lbl ++ " expected failure, got success")

  -- === 6. P1-4 Elaborate evidenceRequests first-request laziness ===
  let dummyGraph = Graph.mkGraph (IntMap.fromList [(0, genNode 1 T.Nothing), (1, node T.GBot (T.Just 0) T.Flexible)]) IntMap.empty 2
      dummyCtx = Elaborate.prepareTypes dummyGraph
      firstReq = T.Typed 0 (T.FEvidence [])
      poisonTail = error "forced tail after first evidence request" :: (T.Typed, T.Edge)
      spineLazy = T.Typed 0 (T.FApplySpine (T.SpineConstructor "Lazy" []) ((firstReq, T.Edge 0 1) : poisonTail : []))
      reqs = Elaborate.evidenceRequests dummyCtx M.empty [] spineLazy []
  check "P1-4: evidenceRequests on FApplySpine preserves first-request laziness" 1 (length (take 1 reqs))
  applySpineR2ExtendedChecks

applySpineR2ExtendedChecks :: IO ()
applySpineR2ExtendedChecks = do
  let node tag parent flag = T.Node tag parent flag
      genNode r parent = node (T.GGen r) parent T.Flexible
      batchedMemo = C.BatchedEnvironments T.emptyScopeOwnerTable
      sharedMemo = C.SharedEnvironments T.emptyScopeOwnerTable
      slot n = V.fromInt n
      checked (T.Left message) = fail (H.unpack message)
      checked (T.Right value) = pure value

  -- === 7. P0-1 & P1-3 Sealed startImportedGenerationWithCacheUsing Frozen-Head CWantedScope + FWithGivens ===
  -- Exercises the sealed atomic imported-root runner directly (zero bare IntSet or WantedRoot channel),
  -- asserting actual FApplySpine, distinct proof targets per arg, candidate token reuse/shadow/restore,
  -- FWithGivens enter + [] clear, 64-arg boundary + full elaboration, and rejection of non-closed imports.
  dictDs <- checked (Data.validateDeclarations [T.DataDecl "Dict" [] [T.ConstructorDecl "DictValue" []]])
  let global i = (T.InstanceEvidence, T.DeclRef (slot i) "candidate")
      baseEnv owner is = T.CandidateEnvironment (T.ModuleScope (slot owner)) (map global is)
      hole owner is = T.CWantedScope "Dict" (baseEnv owner is)
      request = hole 0 [0]
      localArg = T.CLam "d" (T.CGivenScope ["d"] (T.CApp request (T.CGivenScope [] request)))
      shadowArg = T.CDeclScope [slot 0] (T.CLet "candidate" (T.CInt 8) request)
      bindingName (T.EvidenceBinding _ (T.XName i _) _ _) = i
      bindingName (T.DeclaredEvidenceBinding _ (T.XName i _) _) = i
      wanted active (T.Typed _ form) = walk active form
      walk active form = case form of
        T.FWithGivens bindings body -> walk (map bindingName bindings) body
        T.FScopedEvidence (T.ResolvedCandidateEnvironment token rows) -> [(token, map bindingName rows, active)]
        T.FBinding _ a b _ -> wanted active a ++ wanted active b
        T.FLambda _ _ b _ -> wanted active b
        T.FApply a b _ _ -> wanted active a ++ wanted active b
        T.FApplySpine _ arguments -> concatMap (wanted active . fst) arguments
        T.FRecursive _ b _ -> wanted active b
        _ -> []
      fnSType n = foldr (\_ acc -> T.SArrow (T.SCon "Int" []) acc) (T.SCon "Int" []) [1..n]
      runFrozenWantedWith memo n args =
        let defs =
              [ ("fn", T.CheckRecursive (T.SAnnotation [] (fnSType n)), T.CInt 0)
              , ("import0", T.CheckRecursive (T.SAnnotation [] (T.SCon "Dict" [])), T.CInt 0)
              , ("import1", T.CheckRecursive (T.SAnnotation [] (T.SCon "Dict" [])), T.CInt 0)
              ]
            ids = T.Just [slot 900, slot 0, slot 1]
            call = Std.foldlStrict T.CApp (T.CGlobal (slot 900) "fn") args
         in C.startImportedGenerationWithCacheUsing True memo dictDs ids (\_ _ -> T.Nothing) defs call
      unwrapImportTop top = case C.form top of
        T.FRecursive [] inner _ -> inner
        _ -> error "P0-1: expected FRecursive [] wrapper from startImportedGenerationWithCacheUsing"
      importNameId (C.ImportedGraph _ (T.XName i _) _) = i
      importNameId (C.ImportedEvidence _ (T.XName i _) _) = i
  -- The graph starts at 2. Each compact import reserves two leading IDs
  -- and its width. A graph import (including negative width) consumes three.
  let policy _ (key, _, _) = case H.unpack key of
        "graph" -> T.Nothing
        "fallback" -> T.Just (T.XCon "Int" [], -1, [])
        "zero" -> T.Just (T.XCon "Int" [], 0, [])
        _ -> T.Just (T.XCon "Int" [], 2, [])
      keys = ["zero", "two", "graph", "more", "fallback", "last"]
      row key = (key, T.CheckRecursive (T.SAnnotation [] (T.SCon "Int" [])), T.CInt 0)
      describe d = (importNameId d, case d of C.ImportedGraph _ _ i -> Just i; _ -> Nothing)
  ((_, mixed, _), C.Generation mixedGraph _ _, _) <-
    checked (C.startImportedGenerationWithCacheUsing True batchedMemo dictDs
      (T.Just (map slot [0..5])) policy (map row keys) (T.CInt 42))
  check "compact import batches flush before graph rows and the final body"
    ([(2,Nothing),(4,Nothing),(8,Just 9),(11,Nothing),(15,Just 16),(18,Nothing)],24)
    (map describe mixed, Graph.nextId mixedGraph)
  -- Negative guards on sealed runner: reject InferRecursive and open SAnnotation
  case C.startImportedGenerationWithCacheUsing True batchedMemo dictDs (T.Just [slot 900]) (\_ _ -> T.Nothing)
        [("bad", T.InferRecursive, T.CInt 0)] (T.CInt 0) of
    T.Left _ -> pure ()
    T.Right _ -> fail "P0-1: startImportedGenerationWithCacheUsing must reject InferRecursive"
  case C.startImportedGenerationWithCacheUsing True batchedMemo dictDs (T.Just [slot 900]) (\_ _ -> T.Nothing)
        [("bad", T.CheckRecursive (T.SAnnotation ["a"] (T.SCon "Int" [])), T.CInt 0)] (T.CInt 0) of
    T.Left _ -> pure ()
    T.Right _ -> fail "P0-1: startImportedGenerationWithCacheUsing must reject open SAnnotation"
  -- Case A: 24-arg frozen Poly containing CWantedScope + FWithGivens + CDeclScope shadow + restore
  -- safely falls back to binary FApply while preserving exact candidate token sharing & FWithGivens reset
  let inBudgetArgs = replicate 20 request ++ [localArg, shadowArg, request, hole 1 [1, 0]]
  ((topIn, importsIn, _), _, _) <- checked (runFrozenWantedWith batchedMemo 24 inBudgetArgs)
  let tIn = unwrapImportTop topIn
      [_, imp0In, imp1In] = importsIn
      imp0Id = importNameId imp0In
      imp1Id = importNameId imp1In
  check "P1-3: CWantedScope/CDeclScope operands safely fall back to binary FApply" True
    (case C.form tIn of T.FApply _ _ _ _ -> True; _ -> False)
  let rowsIn = wanted [] tIn
      toksIn = [tk | (tk, _, _) <- rowsIn]
      idsIn = [ns | (_, ns, _) <- rowsIn]
      givsIn = [gv | (_, _, gv) <- rowsIn]
      outerTok = head toksIn
  check "P1-3: 22 outer+local CWantedScope entries share one token on safe fallback" (replicate 22 outerTok) (take 22 toksIn)
  check "P1-3: shadowed CDeclScope gets separate token on safe fallback" True (toksIn !! 22 /= outerTok)
  check "P1-3: sibling after shadowed CDeclScope restores outer token on safe fallback" outerTok (toksIn !! 23)
  check "P1-3: distinct defining module has independent inventory on safe fallback" [imp1Id, imp0Id] (last idsIn)
  check "P1-3: FWithGivens enters on CGivenScope [d] and clears on CGivenScope [] on safe fallback"
    (1, []) (length (givsIn !! 20), givsIn !! 21)
  -- Case A2: Clean 24-arg frozen Poly (no CWantedScope/CDeclScope) hits actual FApplySpine k=24 with 24 distinct proof targets
  let clean24Args = replicate 20 (T.CInt 1) ++ [T.CLet "a" (T.CInt 2) (T.CVar "a"), T.CApp (T.CLam "d" (T.CGivenScope ["d"] (T.CInt 3))) (T.CInt 0), T.CInt 4, T.CInt 5]
  ((topClean24, _, _), _, _) <- checked (runFrozenWantedWith batchedMemo 24 clean24Args)
  let tClean24 = unwrapImportTop topClean24
  case C.form tClean24 of
    T.FApplySpine (T.SpineVariable _ _) spArgs -> do
      check "P1-3: sealed imported runner emits actual FApplySpine k=24 on flush-free args" 24 (length spArgs)
      let proofTargets = map (\(_, T.Edge _ tgt) -> tgt) spArgs
      check "P1-3: each of 24 spine arguments has a distinct proof target" 24 (IntSet.size (IntSet.fromList proofTargets))
    _ -> fail "P1-3: expected actual FApplySpine on clean 24-arg frozen Poly call"
  -- Case B: 64-item CWantedScope + [local, shadow, request, hole] (68 args, exceeds k<=64 / budget 64)
  -- cleanly falls back to binary FApply while preserving identical candidate tokens & FWithGivens reset
  let overArgs = replicate 64 request ++ [localArg, shadowArg, request, hole 1 [1, 0]]
  ((topOver, _, _), _, _) <- checked (runFrozenWantedWith batchedMemo 64 overArgs)
  let tOver = unwrapImportTop topOver
  check "P1-3: 68-arg CWantedScope falls back cleanly to binary FApply" True
    (case C.form tOver of T.FApply _ _ _ _ -> True; _ -> False)
  let rowsOver = wanted [] tOver
      toksOver = [tk | (tk, _, _) <- rowsOver]
      givsOver = [gv | (_, _, gv) <- rowsOver]
  check "P1-3: 68-arg fallback preserves 66-item outer token sharing" (replicate 66 (head toksOver)) (take 66 toksOver)
  check "P1-3: 68-arg fallback preserves shadow/restore & FWithGivens clear"
    (True, head toksOver, 1, []) (toksOver !! 66 /= head toksOver, toksOver !! 67, length (givsOver !! 64), givsOver !! 65)
  -- Case C: Full 64-arg frozen Poly FApplySpine with 64 atomic args, 64 distinct proof targets,
  -- AND full solve + finishNormalized + elaboratePreparedIn + X.erase under 8 MiB stack!
  ((top64, _, _), gen64, cache64) <- checked (runFrozenWantedWith batchedMemo 64 (replicate 64 (T.CInt 1)))
  let t64 = unwrapImportTop top64
  case C.form t64 of
    T.FApplySpine (T.SpineVariable _ _) spArgs -> do
      check "P1-3: 64-arg frozen Poly emits FApplySpine k=64" 64 (length spArgs)
      check "P1-3: 64-arg frozen Poly has 64 distinct proof targets" 64 (IntSet.size (IntSet.fromList (map (\(_, T.Edge _ tgt) -> tgt) spArgs)))
    _ -> fail "P1-3: expected FApplySpine k=64 on 64-arg frozen Poly"
  (_, _, cnt64) <- spineSolveAndElaborate "P1-4 stack: 64-arg frozen Poly full elaboration" cache64 gen64 top64
  check "P1-4 stack: 64-arg frozen Poly elaborated & erased non-empty" True (cnt64 >= 65)

  -- === 8. P1-3 Same-Input ImportedRoot Multi-Arg Frozen Hit + Shared Replay + Unused Contract ===
  let intTy = T.XCon "Int" []
      boolTy = T.XCon "Bool" []
      f2Ty = T.XArrow intTy (T.XArrow intTy intTy)
      imp2 = [(slot 9, "f2", f2Ty), (slot 4, "spare", boolTy)]
      okMembers = [(slot 30, ("entry", T.Nothing, T.SApp (T.SApp (T.SGlobal (slot 9) "f2") (T.SIntLit 1)) (T.SIntLit 2)))]
      badMembers = [(slot 30, ("entry", T.Nothing, T.SApp (T.SApp (T.SGlobal (slot 9) "f2") (T.SBoolLit True)) (T.SIntLit 2)))]
  (_, okLowered) <- checked (Inference.prepareIndexedGroup imp2 [] okMembers)
  okSel <- checked (ImportedRoot.fileImports imp2 okLowered)
  (_, okParams, _) <- checked (ImportedRoot.finishFileImports okSel okLowered)
  check "P1-3: ImportedRoot multi-arg frozen call preserves unused spare import" 2 (length okParams)
  -- On the EXACT SAME okLowered input consumed by finishFileImports:
  -- BatchedEnvironments emits FApplySpine k=2 while SharedEnvironments replay keeps binary FApply!
  (okIds, okDefs, okInner, okDs) <- case fst okLowered of
    T.SProgram decls expr -> do
      ds <- checked (Data.validateDeclarations decls)
      lw <- checked (Surface.lowerExpression expr)
      case Parameters.prefix lw of
        T.Just (ids, ps, inner) ->
          pure (ids, map (\(nm, mode, rhs) -> (nm, mode, C.desugar rhs)) ps, C.desugar inner, ds)
        T.Nothing -> fail "P1-3: okLowered missing direct import prefix"
    _ -> fail "P1-3: okLowered unexpected program form"
  ((topSameB, _, _), genSameB, cacheSameB) <-
    checked (C.startImportedGenerationWithCacheUsing True batchedMemo okDs okIds (\_ _ -> T.Nothing) okDefs okInner)
  ((topSameS, _, _), genSameS, cacheSameS) <-
    checked (C.startImportedGenerationWithCacheUsing True sharedMemo okDs okIds (\_ _ -> T.Nothing) okDefs okInner)
  check "P1-3: same okLowered BatchedEnvironments emits FApplySpine k=2" True
    (any (\x -> spineIsVar x && snd x == 2) (spineCollectSpines topSameB))
  check "P1-3: same okLowered SharedEnvironments error-replay keeps binary FApply (zero k>=2)" False
    (any (\x -> snd x >= 2) (spineCollectSpines topSameS))
  (tySameB, irSameB, _) <- spineSolveAndElaborate "P1-3 same okLowered batched" cacheSameB genSameB topSameB
  (tySameS, irSameS, _) <- spineSolveAndElaborate "P1-3 same okLowered shared" cacheSameS genSameS topSameS
  check "P1-3: same okLowered Batched vs Shared inferred types alphaEq" True (XT.alphaEq tySameB tySameS)
  check "P1-3: same okLowered Batched vs Shared erased IR alpha-bijection" True
    (spineAlphaEqIR Map.empty Map.empty irSameB irSameS)
  -- Verify error replay parity on mismatched ImportedRoot multi-arg call
  (_, badLowered) <- checked (Inference.prepareIndexedGroup imp2 [] badMembers)
  badSel <- checked (ImportedRoot.fileImports imp2 badLowered)
  case (ImportedRoot.finishFileImports badSel badLowered,
        CompilerCore.finishCompilation badLowered) of
    (T.Left fileErr, T.Left sepErr) ->
      check "P1-3: ImportedRoot error replay matches SeparateEnvironments diagnostic" (H.unpack fileErr) (H.unpack (CompilerCore.prettyError sepErr))
    _ -> fail "P1-3: mismatched ImportedRoot multi-arg call must fail on both routes"

  -- === 9. P1-3 CDeclScope Declaration Shell Safe Fallback & Semantics Preservation ===
  let T.Right pairDs = Data.validateDeclarations [T.DataDecl "P" [] [T.ConstructorDecl "MkP" [T.Applied "Int" [], T.Applied "Int" []]]]
      declShellCore =
        T.CApp
          (T.CApp (T.CConstructor "MkP")
            (T.CDeclScope [slot 0] (T.CLet "v" (T.CInt 10) (T.CGlobal (slot 0) "v"))))
          (T.CApp (T.CDeclScope [slot 1] (T.CLam "y" (T.CGlobal (slot 1) "y"))) (T.CInt 20))
  (tDecl, genDecl, cacheDecl) <- checked (C.startGenerationWithCacheUsing False batchedMemo (C.build pairDs M.empty T.Nothing M.empty declShellCore))
  _ <- spineSolveAndElaborate "P1-3 CDeclScope shell" cacheDecl genDecl tDecl
  check "P1-3: CDeclScope operands safely fall back to binary FApply and elaborate cleanly" True
    (case C.form tDecl of T.FApply _ _ _ _ -> True; _ -> False)

  -- === 10. P1-4 8 MiB Stack Stress Suite (All 7+1 Shapes, Full End-to-End Elaboration) ===
  let dummyGraph = Graph.mkGraph (IntMap.fromList [(0, genNode 1 T.Nothing), (1, node T.GBot (T.Just 0) T.Flexible)]) IntMap.empty 2
      dummyCtx = Elaborate.prepareTypes dummyGraph
      noEvLeaf = T.Typed 0 (T.FIntegerLiteral 1)
      evLeaf = T.Typed 0 (T.FEvidence [])
  -- (a) Long no-request prefix (1500 nested FApply of FApplySpine leaves, trailing evidence at end)
  let longNoReq = Std.foldlStrict (\acc _ -> T.Typed 0 (T.FApply acc (T.Typed 0 (T.FApplySpine (T.SpineConstructor "P" []) (replicate 8 (noEvLeaf, T.Edge 0 1)))) (T.Edge 0 1) (T.Edge 0 1)))
        (T.Typed 0 (T.FApplySpine (T.SpineConstructor "P" []) (replicate 63 (noEvLeaf, T.Edge 0 1) ++ [(evLeaf, T.Edge 0 1)])))
        [1..1500 :: Int]
  check "P1-4 stack: long no-request prefix finds trailing evidence under 8 MiB stack" 1
    (length (Elaborate.evidenceRequests dummyCtx M.empty [] longNoReq []))
  -- (b) Long dictionary call (1000-arg SpineVariable ground-dictionary spine: both evidenceRequests AND full Elaborate.applyAll + X.erase under 8 MiB stack)
  let longDictSpine = T.Typed 0 (T.FApplySpine (T.SpineVariable (T.XName 1 "d") (T.Edge 0 1)) (replicate 1000 (noEvLeaf, T.Edge 0 1)))
  check "P1-4 stack: 1000-arg SpineVariable ground-dict scans cleanly under 8 MiB stack" 0
    (length (Elaborate.evidenceRequests dummyCtx M.empty [] longDictSpine []))
  dict1Ds <- checked (Data.validateDeclarations [T.DataDecl "Dict1" ["a"] [T.ConstructorDecl "Dict1Val" []]])
  let dict1Int = T.SCon "Dict1" [T.SCon "Int" []]
      fn1000Ty = foldr (\_ acc -> T.SArrow dict1Int acc) (T.SCon "Int" []) [1..1000 :: Int]
      defs1000 =
        [ ("fn1000", T.CheckRecursive (T.SAnnotation [] fn1000Ty), T.CInt 0)
        , ("dictInt", T.CheckRecursive (T.SAnnotation [] dict1Int), T.CInt 0)
        ]
      ids1000 = T.Just [slot 900, slot 0]
      call1000 = T.CApplyScopedDictionaries (T.DeclRef (slot 900) "fn1000")
        (replicate 1000 ("Dict1", T.CandidateEnvironment (T.ModuleScope (slot 0)) [(T.InstanceEvidence, T.DeclRef (slot 0) "dictInt")]))
  ((top1000, imps1000, _), C.Generation g1000 eq1000 st1000, cache1000) <-
    checked (C.startImportedGenerationWithCacheUsing True batchedMemo dict1Ds ids1000 (\_ _ -> T.Nothing) defs1000 call1000)
  let inner1000 = unwrapImportTop top1000
      dictIntName = case imps1000 of
        [_, C.ImportedGraph _ nm _] -> nm
        [_, C.ImportedEvidence _ nm _] -> nm
        _ -> error "P2: expected dictInt import"
  check "P2 stack: 1000-arg CApplyScopedDictionaries emits FApplySpine k=1000" True
    (case C.form inner1000 of T.FApplySpine (T.SpineVariable _ _) as -> length as == 1000; _ -> False)
  s1000 <- checked (C.solveFileConstraintsWithCacheUsing False cache1000 (T.Constraints g1000 top1000 (reverse eq1000) (reverse st1000)))
  n1000 <- checked (Solver.finishNormalized s1000)
  let ctx1000 = Elaborate.prepareValidatedSolvedTypes n1000
      reqs1000 = Elaborate.evidenceRequests ctx1000 M.empty [] top1000 []
      evMap1000 = IntMap.fromList [(g, T.XVarTerm dictIntName) | (g, _, _) <- reqs1000]
  term1000 <- checked (Elaborate.elaboratePreparedIn ctx1000 n1000 evMap1000 top1000)
  cnt1000 <- evaluate (spineCountCoreNodes (X.erase term1000))
  check "P2 stack: 1000-arg SpineVariable ground-dict full Elaborate.applyAll + erase under 8 MiB stack" True (cnt1000 >= 2000)
  -- (c) Deep narrow tree (1500-deep nested S (S (... Z))) with full solve + elaborate + erase
  natDs <- checked (Data.validateDeclarations [T.DataDecl "Nat" [] [T.ConstructorDecl "Z" [], T.ConstructorDecl "S" [T.Applied "Nat" []]]])
  let deepNarrow = foldr (\_ acc -> T.CApp (T.CConstructor "S") acc) (T.CConstructor "Z") [1..1500 :: Int]
  (tDeep, genDeep, cacheDeep) <- checked (C.startGenerationWithCacheUsing False batchedMemo (C.build natDs M.empty T.Nothing M.empty deepNarrow))
  (_, _, cntDeep) <- spineSolveAndElaborate "P1-4 stack: 1500-deep narrow constructor tree" cacheDeep genDeep tDeep
  check "P1-4 stack: 1500-deep narrow tree elaborated & erased cleanly" True (cntDeep >= 1500)
  -- (d) Wide shallow tree (300 chained CLet of 64-arg constructor calls) with full solve + elaborate + erase
  big64Ds <- checked (Data.validateDeclarations [T.DataDecl "W64" [] [T.ConstructorDecl "MkW64" (replicate 64 (T.Applied "Int" []))]])
  let oneW64 = Std.foldlStrict T.CApp (T.CConstructor "MkW64") (replicate 64 (T.CInt 1))
      wideShallow = foldr (\i acc -> T.CLet (H.literal ("w" ++ show i)) oneW64 acc) (T.CInt 0) [1..300 :: Int]
  (tWide, genWide, cacheWide) <- checked (C.startGenerationWithCacheUsing False batchedMemo (C.build big64Ds M.empty T.Nothing M.empty wideShallow))
  (_, _, cntWide) <- spineSolveAndElaborate "P1-4 stack: 300x64-arg wide shallow tree" cacheWide genWide tWide
  check "P1-4 stack: 300x64-arg wide shallow tree elaborated & erased cleanly" True (cntWide >= 300 * 64)
  -- (e) Consecutive rejected prefix (500 chained apps on over-arity 1-arg constructor)
  k1Ds <- checked (Data.validateDeclarations [T.DataDecl "K1T" [] [T.ConstructorDecl "K1" [T.Applied "Int" []]]])
  let rejChain = Std.foldlStrict T.CApp (T.CConstructor "K1") (replicate 500 (T.CInt 1))
  (_, C.Generation gRej eqRej stRej, cacheRej) <-
    checked (C.startGenerationWithCacheUsing False batchedMemo (C.build k1Ds M.empty T.Nothing M.empty rejChain))
  case C.solveFileConstraintsWithCacheUsing False cacheRej (T.Constraints gRej (T.Typed 0 (T.FIntegerLiteral 0)) (reverse eqRej) (reverse stRej)) of
    T.Left _ -> pure ()
    T.Right _ -> fail "P1-4 stack: 500-chain over-arity K1 must fail solving"
  -- (f) Long remaining constructor fields (120-field constructor partially applied to 1 arg and 64 args), full solve + elaborate + erase
  big120Ds <- checked (Data.validateDeclarations [T.DataDecl "W120" [] [T.ConstructorDecl "MkW120" (replicate 120 (T.Applied "Int" []))]])
  forM_ [1, 64] $ \supplied -> do
    (tRem, genRem, cacheRem) <- checked
      (C.startGenerationWithCacheUsing False batchedMemo (C.build big120Ds M.empty T.Nothing M.empty (Std.foldlStrict T.CApp (T.CConstructor "MkW120") (replicate supplied (T.CInt 1)))))
    (_, _, cntRem) <- spineSolveAndElaborate ("P1-4 stack: 120-field ctor partial k=" ++ show supplied) cacheRem genRem tRem
    check ("P1-4 stack: 120-field ctor partial k=" ++ show supplied ++ " emits SpineConstructor") True
      (case C.form tRem of T.FApplySpine (T.SpineConstructor _ _) as -> length as == supplied; _ -> False)
    check ("P1-4 stack: 120-field ctor partial k=" ++ show supplied ++ " elaborated & erased") True (cntRem >= supplied)
  -- (g) Multi-SCC first frozen lookup (300 chained CRec SCCs, calling first SCC's 2-arg function), full solve + elaborate + erase
  let firstScc = T.CRec [(T.LexicalRef "f0", T.InferRecursive, T.CLam "a" (T.CLam "b" (T.CApp (T.CApp (T.CPrimitive T.PAddInt) (T.CVar "a")) (T.CVar "b"))))]
      chainSccs = foldr (\i acc -> T.CRec [(T.LexicalRef (H.literal ("g" ++ show i)), T.InferRecursive, T.CLam "x" (T.CVar "x"))] acc)
        (T.CApp (T.CApp (T.CVar "f0") (T.CInt 1)) (T.CInt 2))
        [1..300 :: Int]
  (tScc, genScc, cacheScc) <- checked (C.startGenerationWithCacheUsing False batchedMemo (C.build Data.emptyDataEnv M.empty T.Nothing M.empty (firstScc chainSccs)))
  let deepestBody (T.Typed _ form) = case form of
        T.FRecursive _ body _ -> deepestBody body
        other -> other
  check "P1-4 stack: 300-SCC chain looks up first frozen SCC and emits FApplySpine k=2" True
    (case deepestBody tScc of T.FApplySpine (T.SpineVariable _ _) [_, _] -> True; _ -> False)
  (_, _, cntScc) <- spineSolveAndElaborate "P1-4 stack: 300-SCC chain full elaboration" cacheScc genScc tScc
  check "P1-4 stack: 300-SCC chain elaborated & erased cleanly" True (cntScc >= 300)
