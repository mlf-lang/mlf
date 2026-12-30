{-# LANGUAGE OverloadedStrings #-}
module OptimizationLLVM (run, main) where

import Control.Monad (forM_, unless, when)
import Control.Exception (ErrorCall, bracket, displayException, evaluate, try)
import System.Directory (createDirectory, doesDirectoryExist, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.IO (hClose, openBinaryTempFile)
import qualified Bootstrap.Bitstream as Bitstream
import qualified Bootstrap.Classes as Classes
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateCodegen as CrateCodegen
import qualified Bootstrap.LLVM.Library as Lib
import qualified Bootstrap.LLVM.StrictFields as Fields
import qualified Bootstrap.LLVM.StrictWrappers as Wrappers
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.NativeCrate as NativeCrate
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.Separate as Separate
import Data.List (find, findIndex, isInfixOf, isPrefixOf, isSuffixOf, stripPrefix, tails)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import qualified Data.Map.Lazy as Map
import qualified Data.Set as Set
import qualified Bootstrap.LLVM as LLVM
import qualified Bootstrap.LLVM.Build as B
import qualified Bootstrap.LLVM.Codegen as Codegen
import qualified Bootstrap.LLVM.Core as Core
import qualified Bootstrap.LLVM.FunctionPolicy as Policy
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.Demand as D
import qualified Bootstrap.LLVM.Kernel as K
import qualified Bootstrap.LLVM.Optimize as O
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.LLVM.NewtypeErasure as NE
import qualified Bootstrap.Native.Prepare as N
import qualified Bootstrap.LLVM.ScalarHint as SH
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Types as T
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Traversal as Traversal
import qualified MLF.Host.Base as H
import qualified MLF.Primitive as Prim
import qualified Package.OS as OS

check :: (Eq a, Show a) => String -> a -> a -> IO ()
check label expected actual = unless (expected == actual) $
  fail (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

name :: H.Int -> T.XName
name i = T.XName i "same spelling"

var :: H.Int -> IR.CoreExpr
var = IR.CVar . name

intLit :: H.Int -> IR.CoreExpr
intLit = IR.CInt

dblLit :: Double -> IR.CoreExpr
dblLit = IR.CDouble

boolLit :: Bool -> IR.CoreExpr
boolLit = IR.CBool

strLit :: H.String -> IR.CoreExpr
strLit = IR.CString

lamE :: T.XName -> IR.CoreExpr -> IR.CoreExpr
lamE n = IR.CLam n IR.RepPtr

appE :: IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
appE = IR.CApp

letE :: T.XName -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
letE n = IR.CLet n IR.RepPtr

letRecE :: [(T.XName, IR.CoreExpr)] -> IR.CoreExpr -> IR.CoreExpr
letRecE ds = IR.CLetRec [(n, IR.RepPtr, rhs) | (n, rhs) <- ds]

caseE :: IR.CoreExpr -> [IR.CoreAlt] -> IR.CoreExpr
caseE s = IR.CCase s T.Nothing IR.RepPtr

prim :: T.Primitive -> [IR.CoreExpr] -> IR.CoreExpr
prim p = IR.mkApp (IR.CPrim p)

type Prefix = ([T.XName], Bool)

observe :: Prefix -> ([(H.Int, String)], Bool)
observe (names, complete) = (map (\(T.XName i hint) -> (i, H.unpack hint)) names, complete)

actual :: A.EntryDemand -> Prefix
actual d = (A.demandNames d, A.demandComplete d)

-- The simple list model deliberately retains the previous merge rule. Its
-- identity test does not use the production IntSet or demand representation.
merge :: Prefix -> Prefix -> Prefix
merge first@(names, complete) next
  | complete = (names ++ filter (\n -> O.nameId n `notElem` map O.nameId names) (fst next), snd next)
  | otherwise = first

barrier :: Prefix -> Prefix
barrier (names, _) = (names, False)

branchMerge :: Prefix -> [Prefix] -> Prefix
branchMerge head@(hNames, hComplete) branches
  | not hComplete = head
  | null branches = barrier head
  | otherwise =
      let already = Set.fromList (map O.nameId hNames)
          rems = map (\(ns, _) -> filter (\n -> not (Set.member (O.nameId n) already)) ns) branches
          commonTwo (x:xr) (y:yr) | O.nameId x == O.nameId y = x : commonTwo xr yr
          commonTwo _ _ = []
          prefix = case rems of
            [] -> []
            r:rs -> foldl commonTwo r rs
          sameIds xs ys = map O.nameId xs == map O.nameId ys
          allComplete = all (\(r, (_, c)) -> sameIds r prefix && c) (zip rems branches)
      in merge head (prefix, allComplete)

reference :: Map.Map H.Int A.WorkerFunction -> Map.Map H.Int Prefix -> IR.CoreExpr -> Prefix
reference = referenceWith M.empty

referenceWith :: T.Map H.String (H.Int, H.Int) -> Map.Map H.Int A.WorkerFunction -> Map.Map H.Int Prefix -> IR.CoreExpr -> Prefix
referenceWith families fs local term = case term of
  IR.CVar n | Map.member (O.nameId n) fs -> ([], True)
            | otherwise -> Map.findWithDefault ([n], True) (O.nameId n) local
  IR.CLam _ _ _ -> ([], True)
  IR.CInt _ -> ([], True)
  IR.CDouble _ -> ([], True)
  IR.CBool _ -> ([], True)
  IR.CString _ -> ([], True)
  IR.CPrim _ -> ([], True)
  IR.CCon _ -> ([], True)
  IR.CHole _ -> ([], False)
  IR.CJoin _ _ _ _ _ -> ([], False)
  IR.CJoinRec _ _ _ -> ([], False)
  IR.CJump _ _ -> ([], False)
  IR.CLet n _ rhs body -> referenceWith families fs (Map.insert (O.nameId n) (go rhs) local) body
  IR.CLetRec bindings body -> referenceWith families fs
    (foldr (\(n, _, _) -> Map.insert (O.nameId n) ([], False)) local bindings) body
  IR.CCase subject mb _ alts ->
    case IR.isSeqCore term of
      T.Just (first, second) -> merge (go first) (go second)
      T.Nothing ->
        let headP = go subject
            local1 = case mb of
              T.Nothing -> local
              T.Just n -> Map.insert (O.nameId n) ([], True) local
        in case alts of
          [] -> barrier headP
          [IR.CoreAlt (T.XDefaultPattern binder) body] ->
            let local2 = case binder of
                  T.Nothing -> local1
                  T.Just n -> Map.insert (O.nameId n) ([], True) local1
            in merge headP (referenceWith families fs local2 body)
          _ ->
            let armPrefix (IR.CoreAlt pat body) =
                  let local' = case pat of
                        T.XConstructorPattern _ fields ->
                          foldl (\m f -> case f of { T.Just n -> Map.insert (O.nameId n) ([], False) m; T.Nothing -> m }) local1 fields
                        T.XDefaultPattern (T.Just n) -> Map.insert (O.nameId n) ([], True) local1
                        T.XDefaultPattern T.Nothing -> local1
                  in referenceWith families fs local' body
            in if A.isExhaustiveCase families alts
               then branchMerge headP (map armPrefix alts)
               else barrier headP
  IR.CApp _ _ -> application term []
  where
    go = referenceWith families fs local
    application (IR.CApp f a) args = application f (a : args)
    application (IR.CPrim T.PIfThenElse) [condition, yes, no] =
      branchMerge (go condition) [go yes, go no]
    application (IR.CPrim T.PSeq) [first, next] = merge (go first) (go next)
    application (IR.CPrim p) args
      | fromIntegral (length args) < P.primitiveArity p = ([], True)
      | fromIntegral (length args) /= P.primitiveArity p || not (P.primitiveStrict p) = ([], False)
      | otherwise = let prefix = foldr (merge . go) ([], True) args in
          if total p then prefix else barrier prefix
    application (IR.CCon _) _ = ([], True)
    application (IR.CVar n) args = case Map.lookup (O.nameId n) fs of
      Nothing -> barrier (go (IR.CVar n))
      Just worker
        | length args < length (A.parameters worker) -> ([], True)
        | length args /= length (A.parameters worker) -> ([], False)
        | otherwise -> foldr (merge . selected worker args)
            ([], A.demandComplete (A.entrySummary worker)) (A.entryOrder worker)
    application f _ = barrier (go f)
    selected worker args n = case find ((== O.nameId n) . O.nameId . fst) (zip (A.parameters worker) args) of
      Just (_, arg) -> go arg
      Nothing | O.nameId n `elem` map O.nameId (A.captures worker) -> go (IR.CVar n)
              | otherwise -> ([], False)
    total p = case p of
      T.PAddInt -> True
      T.PSubInt -> True
      T.PAndInt -> True
      T.PEqInt -> True
      T.PLtInt -> True
      _ -> False

-- The arithmetic oracle uses host maps. Check spelling separately against
-- the public index, whose tie breaking depends on merge sizes.
useBitsChecks :: IO ()
useBitsChecks = do
  let edges = [minBound,minBound + 63,-129,-65,-64,-1,0,1,63,64,127,128,maxBound]
      make = foldr (O.mergeUseBits . O.oneUseBit) O.UseNil
      keys bits = reverse (O.foldUseKeys (:) [] bits)
      verify xs bits = do
        let ref = Map.fromListWith (+) [(k,1 :: H.Int) | k <- xs]
            order = filter (>= 0) (Map.keys ref) ++ filter (< 0) (Map.keys ref)
            sample = Set.toList (Set.fromList (xs ++ edges))
        check "packed keys in raw trie order, one entry per name" order (keys bits)
        check "packed saturated counts"
          [min 2 (Map.findWithDefault 0 k ref) | k <- sample]
          [O.lookupUseBit k bits | k <- sample]
        check "packed membership" (map (flip Map.member ref) sample)
          [O.memberUseBit k bits | k <- sample]
        let tree = O.PackedUses (error "keys forced term") bits (error "keys forced children")
        check "insert complete blocks into a nonempty signed set"
          (Set.toList (Set.fromList (11 : (-32) : xs)))
          (IS.toList (O.addUseKeys tree (IS.fromList [11,-32])))
      groups = [[],[0],[64],[-1],[-65],[1,63],[65,127],[-128,-65],
                [0..63],[-64..(-1)],edges,[minBound,1,2,3,128,192,maxBound]]
  forM_ edges $ \k -> forM_ [0..2] $ \x -> forM_ [0..2] $ \y -> do
    let a = replicate x k
        b = replicate y k
    verify (a ++ b) (O.mergeUseBits (make a) (make b))
  forM_ groups $ \xs -> forM_ groups $ \ys -> do
    let both = O.mergeUseBits (make xs) (make ys)
        tree = O.PackedUses (error "intersection forced term") (make xs) O.UseLeaf
        right = IM.fromList [(k,()) | k <- ys]
        apart = null [k | k <- xs, elem k ys]
    verify (xs ++ ys) both
    check "mixed radix intersection checks block addresses" apart (O.disjointUses right tree)
    check "free of recursive group" apart (O.freeOfUses (IS.fromList ys) tree)
    verify (filter (flip notElem ys) xs) (O.dropUseBits (map name ys) both)
  forM_ edges $ \k -> do
    let rest = filter (/= k) edges
        trimmed = O.deleteUseBit k (make (k:edges))
    verify rest trimmed
    verify edges (O.mergeUseBits trimmed (O.oneUseBit k))
    case O.deleteUseBit k (make [k,k]) of
      O.UseNil -> pure ()
      _ -> fail "deleting the final multiple occurrence left an empty tip"
  let old = O.indexUses
      new = O.indexUsesPacked
      rows t = [(k,H.unpack h,n) | (k,O.UseCount (T.XName _ h) n) <- IM.toList (O.countIndex t)]
      names t = [(k,H.unpack h,n) | (T.XName k h,n) <- M.toList (O.useCounts t)]
      args = [(IR.RepPtr,name 65)]
      first = IR.CVar (T.XName (-1) "first")
      later = IR.CVar (T.XName (-1) "later")
      pat = T.XConstructorPattern "Pair" [T.Just (name 9),T.Nothing]
      scoped = IR.CCase (var 7) (T.Just (name 7)) IR.RepPtr
        [IR.CoreAlt pat (appE (var 9) (appE first (var 7))),
         IR.CoreAlt (T.XDefaultPattern T.Nothing) (appE later (var 9))]
      mutual = letRecE [(name 10,appE (var 11) first),(name 11,appE (var 10) (var 8))]
        (appE later (var 10))
      joins = IR.CJoin IR.JoinPure (name 64) args (appE (var 65) first)
        (IR.CJoinRec IR.JoinPure
          [(name 66,args,IR.CJump (name 67) [var 65,later]),
           (name 67,[],IR.CJump (name 64) [var 66])]
          (IR.CJump (name 67) [var 65]))
  forM_ [scoped,mutual,joins,letE (name 9) scoped joins,
         appE (appE first (var 2)) later,appE first (appE (var 2) later)] $ \term ->
    forM_ [new term,O.indexDeep True term] $ \tree -> do
      check "packed free identifiers" (free term) (Set.fromList (keys (O.useBits tree)))
      check "packed replay retains count representatives" (rows (old term)) (rows tree)
      check "packed replay retains map representatives" (names (old term)) (names tree)
      check "packed Core reconstruction" True (O.sameStableInput term (O.useTerm tree))
      let ks = map (\(k,_,_) -> k) (rows (old term))
      check "packed scope counts" (map (\k -> O.useCount (name k) (old term)) ks)
        (map (\k -> O.useCount (name k) tree) ks)
  forM_ [(var 2,False),(var 3,False),(appE (var 3) (var 3),True),
         (appE (var 3) (var 4),True),(appE first (var 4),True)] $ \(body,expected) -> do
    check "only lambdas branch" False (O.branchesToFreeValues (new body))
    check "two free occurrences branch" expected (O.branchesToFreeValues (new (lamE (name 2) body)))
  let value = new (appE (var 63) (appE (var 63) (var 63)))
      start = O.beginStats (new (var (-1)))
      stats = O.updateStats 11 4 value start
      rec = O.updateStatsRec [(name 63,IR.RepPtr,value),(name 12,IR.RepPtr,new mutual)] start
  check "multi contributes one weighted row" 12 (O.statsExactCount stats (name 63))
  check "recursive stats omit group members" 0 (O.statsExactCount rec (name 63))
  check "recursive stats keep nonmembers" 3 (O.statsExactCount rec (name (-1)))
  let many = new (IR.CJump (name 64) (map var (edges ++ reverse edges)))
      weighted = O.updateStats 18 3 many (O.beginStats (new (intLit 0)))
  forM_ edges $ \k -> do
    let expected = if k == 64 then 9 else 6
    check "one weighted contribution per key across the sign branch"
      expected (O.statsExactCount weighted (name k))
    check "saturation after weighting" 2 (O.indexedSpineUseClass weighted (name k))
  -- A scoped replacement can share a suffix with another block. Only
  -- overlapping replacements should be consumed, including under a join.
  let replacements = IM.fromList
        [(i,O.QueuedReplacements [new (intLit i)]) | i <- [-65,-1,63,127]]
      target = IR.CJoin IR.JoinPure (name 1) [] first (var 63)
      expected = IR.CJoin IR.JoinPure (name 1) [] (intLit (-1)) (intLit 63)
      (result,left,blocked) = O.materializeSpineTreeIn True IS.empty replacements (new target)
  check "materialized cross-block replacements" True (O.sameStableInput expected (O.useTerm result))
  check "untouched queues retain their order" [-65,127] (map fst (IM.toList left))
  check "materialized constants have no free identifiers" True (O.noUses result)
  check "materializing constants leaves blockers alone" [] (IS.toList blocked)
  -- External caches can carry impossible counts and lazy children.
  forM_ [-1,0] $ \n -> do
    let cached = O.IndexedUses (var 3) (IM.singleton 3 (O.UseCount (name 3) n)) O.UseLeaf
        previous = IM.singleton 11 (O.StableRhs (var 3) cached)
        ((hit,_),seed) = O.runFresh (O.normalizeStableRhs previous IM.empty (name 11) (var 3)) 387
    check "external cache is never reindexed" (n,True,387)
      (O.useCount (name 3) hit,O.usesName (name 3) hit,seed)
  case O.useApp (error "early") (error "late") of
    O.IndexedUses _ _ (O.UseApp _ _) -> pure ()
    _ -> fail "public useApp changed representation"
  let late = appE (appE (IR.CCon "Pair") (intLit 1)) (error "late")
      (kept,_) = O.contractSubstCase IS.empty (old late) T.Nothing IR.RepPtr [(pat,old (var 9))]
  check "public index leaves discarded fields lazy" True (X.equalErased (intLit 1) (O.useTerm kept))
  let snapshot packed term =
        let (t,(end,st)) = O.passCheckedStepIn packed (387,O.emptyTailState) term
        in (t,(end,O.tailBudget st,IS.toList (O.tailBlocked st)))
  forM_ [scoped,mutual,joins,appE (lamE (name 1) (var 1)) first] $ \term -> do
    let (x,s) = snapshot False term
        (y,t) = snapshot True term
    case (x,y) of
      (O.IndexedUses _ _ _, O.PackedUses _ _ _) -> pure ()
      _ -> fail "checked mode must follow the caller"
    check "checked fresh and blocked" s t
    check "checked rewrite" True (O.sameStableInput (O.useTerm x) (O.useTerm y))
  -- Query the root directly, without warming any child summaries first.
  let ids = [1..35000]
      deep wrap = foldr wrap (var (-1)) ids
      arm = IR.CoreAlt (T.XDefaultPattern T.Nothing)
      group = [(name i,IR.RepPtr,intLit i) | i <- ids]
      joinsWide = [(name i,[],intLit i) | i <- ids]
      shapes = [deep (\i b -> appE b (intLit i)), deep (\i b -> appE (intLit i) b),
                deep (\i -> letE (name i) (intLit i)),deep (\i -> lamE (name i)),
                deep (\i b -> caseE b [arm (intLit i)]),
                deep (\i b -> IR.CJoin IR.JoinPure (name i) [] b (intLit i)),
                IR.CLetRec group (var (-1)),IR.CJoinRec IR.JoinPure joinsWide (var (-1)),
                IR.CJump (name (-1)) (map intLit ids),caseE (var (-1)) (map (arm . intLit) ids)]
  forM_ shapes $ \term -> do
    let root = new term
    check "35k packed cold root" 1 (O.useCount (name (-1)) root)
    check "35k representative replay" [(-1,"same spelling",1)] (rows root)

  -- The old API inspects the accumulator constructor before the tree.
  let good = old (intLit 1)
      badCache = O.CheckedStats good IS.empty (error "cache")
      cacheFirst label expr = do
        result <- try (evaluate expr >> pure ()) :: IO (Either ErrorCall ())
        case result of
          Left err -> check label "cache" (takeWhile (/= '\n') (displayException err))
          Right () -> fail (label ++ " did not inspect the cache")
  cacheFirst "stats before counts"
    (O.addStatsFromCounts (const False) (1,good) (error "cache") (error "counts"))
  cacheFirst "stats before syntax" (O.updateStats 1 1 (old (error "AST")) badCache)

  -- One old-style map serves all fields, including zero and negative
  -- weights. Reindexing it at every dead field would be quadratic.
  let width = 4096
      fields = [T.Just (name i) | i <- [1..width]]
      subject = old (IR.mkApp (IR.CCon "Wide") (replicate (fromIntegral width) (intLit 0)))
      table = M.fromList O.compareName [(name (-i),1 - i) | i <- [1..width]]
      legacy = O.UseTree (var (-1)) table O.UseLeaf
      select body = O.selectKnownConstructorWithMbBlocked IS.empty subject T.Nothing
        [(T.XConstructorPattern "Wide" fields,body)]
  forM_ [legacy, O.IndexedUses (var (-1)) (O.countIndex legacy) O.UseLeaf] $ \body ->
    case select body of
      T.Just (t,_) -> check "wide selector retains external counts" (True,0,1-width)
        (O.usesName (name (-1)) t,O.useCount (name (-1)) t,O.useCount (name (-width)) t)
      _ -> fail "wide selector rejected all-dead fields"

  -- Capture checks apply to the arm/let body, but never to the subject
  -- or nonrecursive RHS. Test those boundaries past the direct budget.
  let z = name (-1)
      wrap t = foldr (lamE . name) t [1..160]
      capture t = case O.substituteAtomUsedIn True z (var 0) (new (wrap t)) of
        T.Nothing -> True
        T.Just _ -> False
      binds = IR.CoreAlt (T.XDefaultPattern (T.Just (name 0)))
  forM_ [lamE (name 0) first, letE (name 0) (intLit 1) first,
         letRecE [(name 0,first)] (intLit 0), caseE (intLit 0) [binds first],
         IR.CJoin IR.JoinPure (name 161) [(IR.RepPtr,name 0)] first (intLit 0)] $ \term ->
    check "deep atomic rename refuses capture" True (capture term)
  check "let RHS precedes binder" False (capture (letE (name 0) first (intLit 1)))
  check "subject precedes binder" False (capture (caseE first [binds (intLit 0)]))
  let queue = IM.singleton (-1) (O.QueuedReplacements (map (new . intLit) [1,2,3]))
      ordered = appE first (letE (name 0) first first)
      orderedResult = appE (intLit 1) (letE (name 0) (intLit 2) (intLit 3))
  forM_ [0,1,128] $ \fuel -> do
    let (out,remains,_) = O.replaceUsesIn True fuel IS.empty queue (new ordered)
    check "replacement queue in source order" True
      (IM.null remains && O.sameStableInput orderedResult (O.useTerm out))

  -- Force only the root after each complete rewrite. Do not inspect the
  -- source index or any child before reading the term and its summary.
  let seed = 500000
      single = IM.singleton (-1) (O.RepeatReplacement (new (intLit 0)))
      readRoot label count tree = O.useTerm tree `seq` check label count (O.useCount z tree)
      paths = [("lambda", \i -> lamE (name i)),
               ("app", \i b -> appE b (intLit i)),
               ("case", \i b -> caseE b [arm (intLit i)]),
               ("let", \i -> letE (name i) (intLit i)),
               ("recursive RHS", \i b -> letRecE [(name i,b)] (var i))]
  forM_ [35000,105000] $ \depth -> forM_ paths $ \(shape,step) -> do
    let term = foldr step first [1..depth]
        label op = op ++ " " ++ shape ++ " " ++ show depth
        (out,(next,_)) = O.passCheckedStepIn True (seed,O.emptyTailState) term
        (mat,_,_) = O.materializeSpineTreeIn True IS.empty single (new term)
        (sub,_,_) = O.replaceUsesIn True 1 IS.empty single (new term)
    readRoot (label "checked") 1 out
    check (label "fresh") seed next
    readRoot (label "materialize") 0 mat
    readRoot (label "replace") 0 sub
    case O.substituteAtomUsedIn True z (intLit 0) (new term) of
      T.Just t -> readRoot (label "atomic") 0 t
      _ -> fail (label "unexpected capture")
    let ((copied,blk),end) = O.runFresh
          (O.substituteUsedWithBlockedForIn True True (IS.singleton 0) z (intLit 0) (new term)) seed
    readRoot (label "copy") 0 copied
    check (label "blocked copy") (seed,[0]) (end,IS.toList blk)

  -- Both the checked step and the bounded contraction itself must finish
  -- the summaries before the first root read. The SAT suffix contains
  -- a second call, and its arguments must not change order.
  let f = name 2
      call = appE (var 2) (var 1)
      wrapper v = letRecE [(name 4,lamE (name 5) (appE v (appE (var 4) (var 5))))] (var 4)
      suffix h = appE (appE h (appE h (intLit 7))) (intLit 8)
      cases = [("common",T.Nothing,id,id),("SAT",T.Just 1,wrapper,suffix)]
      start = (seed,O.emptyTailState)
      nest depth t = foldr (lamE . name) t [11..10+depth]
  forM_ [35000,105000] $ \depth -> forM_ cases $ \(kind,prefix,rhs,apply) -> do
    let outer v = lamE (name 1) . letE f v
        body = nest depth (apply call)
        input = outer (lamE (name 3) (rhs (var 3))) body
        stripped = nest depth (apply (var 2))
        expected = outer (rhs (var 1)) stripped
        label = kind ++ " " ++ show depth
        verify (t,(end,st)) = do
          seq (O.useTerm t) $ check (label ++ " closed root") True (O.noUses t)
          check (label ++ " specialized RHS and calls") True (O.sameStableInput expected (O.useTerm t))
          check (label ++ " supply") (seed,[]) (end,IS.toList (O.tailBlocked st))
    verify (O.passCheckedStepIn True start input)
    forM_ [0,1,128] $ \fuel -> do
      verify (O.checkedUnder True fuel start input)
      let (t,end) = O.runFresh (O.contractCallsUnder fuel f prefix (new body)) seed
      seq (O.useTerm t) $ check (label ++ " removed static argument") 0 (O.useCount (name 1) t)
      check (label ++ " contracted calls") True (O.sameStableInput stripped (O.useTerm t))
      check (label ++ " contraction supply") seed end

  -- The static prefix is discarded. Only the first extra argument is
  -- demanded before it fails, including at the explicit stack boundary.
  let headTree = new (var 2)
      push fn arg = O.PackedUses (error "whole call") (O.useBits headTree) (O.UseApp fn arg)
      partial = foldl push headTree [error "static",error "first",error "last"]
  forM_ [0,1,128] $ \fuel -> do
    result <- try (evaluate (O.runFresh (O.contractCallsUnder fuel f (T.Just 1) partial) seed))
    case result of
      Left err -> check "SAT extra argument order" "first"
        (takeWhile (/= '\n') (displayException (err :: ErrorCall)))
      Right _ -> fail "SAT skipped extra arguments"

  -- A repeated alias must also visit its replacement. Consume queued
  -- copies once each, both on a leaf and across the depth bound.
  let queued = IM.fromList [(2,O.RepeatReplacement (new (var 3))),
                            (3,O.QueuedReplacements [new (intLit 7),new (intLit 8)])]
      rewrite fuel t = O.editUnder O.KeepEdits fuel [] (O.SpineEdit queued (IS.singleton 1)) (new t)
  forM_ [0,1,128] $ \fuel -> do
    case rewrite fuel (var 2) of
      (t,O.SpineEdit rems blk) -> case IM.lookup 3 rems of
        T.Just (O.QueuedReplacements [u]) ->
          check "spine leaf consumes one queued copy" (True,True,[1])
            (O.sameStableInput (intLit 7) (O.useTerm t),O.sameStableInput (intLit 8) (O.useTerm u),IS.toList blk)
        _ -> fail "spine leaf lost its queue"
      _ -> fail "spine leaf changed edit mode"
    case rewrite fuel (appE (var 2) (nest 160 (var 2))) of
      (t,O.SpineEdit rems blk) ->
        check "spine queue across the direct budget" (True,[2],[1])
          (O.sameStableInput (appE (intLit 7) (nest 160 (intLit 8))) (O.useTerm t),map fst (IM.toList rems),IS.toList blk)
      _ -> fail "spine tree changed edit mode"

mergeChecks :: IO ()
mergeChecks = do
  let keys = [minBound, maxBound] ++ [-80 .. 79]
      rows hint stride salt = IM.fromList
        [(i, O.UseCount (T.XName i hint) (1 + (i + salt) `mod` 2)) |
         i <- keys, i `mod` stride == 0]
      inputs = [rows hint stride salt | hint <- ["same", "other"],
                stride <- [1, 2, 3, 17, 101], salt <- [0, 1]] ++
               [IM.fromList [(i, O.UseCount (name i) 2) | i <- take n keys] |
                n <- [0, 1, 63, 64, 65, 100, 162]]
      add (O.UseCount x a) (O.UseCount _ b) = O.UseCount x (min 2 (a + b))
      snapshot index = [(key, i, H.unpack hint, count) |
                        (key, O.UseCount (T.XName i hint) count) <- IM.toList index]
  forM_ [(x,y) | x <- inputs, y <- inputs] $ \(x,y) -> do
    let reference = if IM.size x <= IM.size y then IM.unionWith add x y else IM.unionWith add y x
    check "use counts preserve saturation and the smaller map's name hint"
      (snapshot reference) (snapshot (O.mergeCountIndex x y))
  -- P1 #3 regression: mergeCountIndex must never force XName hint strings while
  -- preserving the smaller map's representative XName at 1, 63, 64, and 65 keys.
  do
    let bad7 = T.XName 7 (error "hint")
        x7 = T.XName 7 "x"
        pairBad =
          appE
            (appE (IR.CCon "Pair") (IR.CVar bad7))
            (appE (appE (IR.CCon "Pair") (IR.CVar x7)) (IR.CVar x7))
    check "mergeCountIndex lazy hint on Pair bad (Pair x x)" 2 (O.useCount x7 (O.indexUses pairBad))
    forM_ [1, 63, 64, 65] $ \n -> do
      let otherKeys = take (n - 1) [1000 ..]
          mkLarge h =
            IM.fromList
              ((7, O.UseCount (T.XName 7 h) 2) : [(k, O.UseCount (name k) 2) | k <- otherKeys])
          smallBad1 = IM.singleton 7 (O.UseCount (T.XName 7 (error "small-hint-1")) 1)
          smallBad2 = IM.singleton 7 (O.UseCount (T.XName 7 (error "small-hint-2")) 2)
          largeGood = mkLarge "large-hint"
          largeBad = mkLarge (error "large-hint-bot")
          smallNamed = IM.singleton 7 (O.UseCount (T.XName 7 "small-hint") 1)
          smallNamed2 = IM.singleton 7 (O.UseCount (T.XName 7 "small-hint-2") 2)
          checkIdAndCount label m = case IM.lookup 7 m of
            T.Just (O.UseCount (T.XName i _) c) -> check label (7, 2) (i, c)
            T.Nothing -> fail (label ++ ": missing key 7")
          checkHint label expected m = case IM.lookup 7 m of
            T.Just (O.UseCount (T.XName i h) c) -> check label (7, expected, 2) (i, H.unpack h, c)
            T.Nothing -> fail (label ++ ": missing key 7")
      checkIdAndCount ("mergeCountIndex lazy small-1 vs large-" ++ show n) (O.mergeCountIndex smallBad1 largeGood)
      checkIdAndCount ("mergeCountIndex lazy small-2 vs large-" ++ show n) (O.mergeCountIndex smallBad2 largeGood)
      checkIdAndCount ("mergeCountIndex lazy small-1 vs bad-large-" ++ show n) (O.mergeCountIndex smallBad1 largeBad)
      checkIdAndCount ("mergeCountIndex lazy small-2 vs bad-large-" ++ show n) (O.mergeCountIndex smallBad2 largeBad)
      checkHint ("mergeCountIndex smaller hint preserved (count 1, n=" ++ show n ++ ")") "small-hint" (O.mergeCountIndex smallNamed largeGood)
      checkHint ("mergeCountIndex smaller hint preserved (count 2, n=" ++ show n ++ ")") "small-hint-2" (O.mergeCountIndex smallNamed2 largeGood)
    -- P2 #2 regression: mergeTreeCountIndex on {0,1} vs {0,4,5} keeps exact keys/counts,
    -- never forces hints on either side, and documents the addInto representative XName contract.
    let small01 h = IM.fromList [(0, O.UseCount (T.XName 0 h) 1), (1, O.UseCount (name 1) 1)]
        large045 h = IM.fromList [(0, O.UseCount (T.XName 0 h) 2), (4, O.UseCount (name 4) 1), (5, O.UseCount (name 5) 2)]
        treeNamed = O.mergeTreeCountIndex (small01 "small-0") (large045 "large-0")
        treeBot = O.mergeTreeCountIndex (small01 (error "small-0-bot")) (large045 (error "large-0-bot"))
        keyCounts m = [(k, c) | (k, O.UseCount _ c) <- IM.toList m]
    check "mergeTreeCountIndex {0,1} vs {0,4,5} exact keys & saturated counts" [(0, 2), (1, 1), (4, 1), (5, 2)] (keyCounts treeNamed)
    check "mergeTreeCountIndex {0,1} vs {0,4,5} bottom hints stay lazy" [(0, 2), (1, 1), (4, 1), (5, 2)] (keyCounts treeBot)
    case IM.lookup 0 treeNamed of
      T.Just (O.UseCount (T.XName i h) c) ->
        check "mergeTreeCountIndex {0,1} vs {0,4,5} addInto keeps left branch tip representative" (0, "small-0", 2) (i, H.unpack h, c)
      T.Nothing -> fail "mergeTreeCountIndex {0,1} vs {0,4,5}: missing key 0"
  let a = T.XName 1 "first hint"
      b = T.XName 1 "second hint"
      leaves = [(xs, complete) | xs <- [[], [a], [b, name 2], [name 2, a, b],
                      [name minBound, name maxBound, name (-1), name 0]], complete <- [True, False]]
      demand (xs, complete) = A.EntryDemand xs complete
  forM_ [(x,y,z) | x <- leaves, y <- leaves, z <- leaves] $ \(x,y,z) -> do
    check "demand merge keeps order, hints, raw duplicates and barriers"
      (observe (merge (merge x y) z))
      (observe (actual (A.appendDemand (A.appendDemand (demand x) (demand y)) (demand z))))
    check "right-associated demand merge has the same ordered result"
      (observe (merge x (merge y z)))
      (observe (actual (A.appendDemand (demand x) (A.appendDemand (demand y) (demand z)))))
  check "an incomplete prefix never inspects the next summary"
    (observe ([a], False))
    (observe (actual (A.appendDemand (A.EntryDemand [a] False) (error "unreachable demand"))))
  check "the first demand does not inspect the following summary" [1]
    (take 1 (map O.nameId (A.demandNames (A.appendDemand (A.EntryDemand [a] True)
      (error "following summary is not needed for the first name")))))
  check "a later concatenation does not inspect summaries past its requested prefix" [1,2]
    (take 2 (map O.nameId (A.demandNames (A.appendDemand (A.EntryDemand [a] True)
      (A.appendDemand (A.EntryDemand [name 2] True) (error "past requested prefix"))))))
  check "a partial following leaf exposes its new name before its tail" [1,2]
    (take 2 (map O.nameId (A.demandNames (A.appendDemand (A.EntryDemand [a] True)
      (A.EntryDemand (name 2 : error "past following leaf prefix") True)))))
  forM_ [True, False] $ \complete ->
    check "an empty legacy prefix preserves the next completeness flag"
      (observe ([], complete))
      (observe (actual (A.appendDemand (A.EntryDemand [] True) (A.EntryDemand [] complete))))
  check "barrier preserves an indexed prefix and suppresses following work"
    (observe ([a, name 2], False))
    (observe (actual (A.appendDemand (A.barrierAfter (A.appendDemand
      (A.EntryDemand [a] True) (A.EntryDemand [b, name 2] True))) (error "past barrier"))))
  forM_ leaves $ \(xs, _) -> forM_ leaves $ \(ys, _) ->
    check "standalone appendNames retains the legacy identity rule"
      (observe (fst (merge (xs, True) (ys, True)), True))
      (observe (A.appendNames xs ys, True))

entryChecks :: IO ()
entryChecks = do
  let worker = A.WorkerFunction [name 7, name 8] (var 7) [name 2] S.empty
        (A.EntryDemand [name 8, name 2, name 7] False)
      completeWorker = A.WorkerFunction [name 7] (var 7) [] S.empty (A.EntryDemand [name 7] True)
      fs = M.fromList O.compareName [(name 99, worker), (name 100, completeWorker)]
      hostFs = Map.fromList [(99, worker), (100, completeWorker)]
      add a b = prim T.PAddInt [a,b]
      divide a b = prim T.PQuotInt [a,b]
      defaultCase n rhs body = caseE rhs [IR.CoreAlt (T.XDefaultPattern n) body]
      atoms = [var 1, var 2, var 99, intLit 0, dblLit 1, boolLit True, strLit "text",
               IR.CPrim T.PSeq, IR.CCon "Pair", IR.CHole 1, lamE (name 1) (var 2)]
      forms = atoms ++ concat
        [[add a b, divide a b, prim T.PSeq [a,b], prim T.PIfThenElse [a,b,var 4],
          letE (name 1) a b, letRecE [(name 1,a)] b,
          defaultCase T.Nothing a b, defaultCase (T.Just (name 1)) a b,
          caseE a [], caseE a [IR.CoreAlt (T.XConstructorPattern "Pair" []) b],
          appE (var 11) a, appE a b, IR.mkApp (var 99) [a,b],
          appE (var 99) a, IR.mkApp (var 99) [a,b,var 4], appE (var 100) a,
          prim T.PAddInt [a], prim T.PAddInt [a,b,var 4], prim T.PIOReturn [a],
          appE (IR.CCon "Pair") a] | a <- atoms, b <- atoms]
      verify term = do
        check "general entry-demand agrees with the list contract"
          (observe (reference hostFs Map.empty term)) (observe (actual (A.entryDemand fs M.empty term)))
        verifySuffix term (A.letBodyDemands fs term)
      verifySuffix term (A.LetDemands demand rest) = do
        check "every cached lexical suffix agrees with the independent contract"
          (observe (reference hostFs Map.empty term)) (observe (actual demand))
        case (term,rest) of
          (IR.CLet _ _ _ body,T.Just next) -> verifySuffix body next
          (IR.CLet _ _ _ _,_) -> fail "cached let suffix is missing"
          (_,T.Nothing) -> pure ()
          _ -> fail "cached let suffix extends past the spine"
      wrappers term = [term, add term (var 4), add (var 4) term,
                       letE (name 1) term (add (var 1) (add (var 2) (var 1))),
                       letE (name 1) term (letE (name 2) (var 1) (add (var 2) (var 1)))]
  mapM_ verify (concatMap wrappers forms)
  let ids d = map O.nameId (A.demandNames d)
      variables = map var [1..4096]
      balanced [] = intLit 0
      balanced [x] = x
      balanced xs = let (left,right) = splitAt (length xs `div` 2) xs in add (balanced left) (balanced right)
  forM_ [balanced variables, foldl add (intLit 0) variables, foldr add (intLit 0) variables] $ \term ->
    check "large balanced and skewed demands retain source order" [1..4096] (ids (A.entryDemand M.empty M.empty term))
  -- Each alias has two references to the preceding summary. Expanding the
  -- summary as a plain tree would require 2^256 leaves for two final names.
  let depth = 256
      chain bind first = foldr (\i body -> bind (name (1000+i))
          (if i == 1 then first else add (var (999+i)) (var (999+i))) body)
        (var (1000+depth)) [1..depth]
      bindDefault n rhs body = defaultCase (T.Just n) rhs body
  forM_ [letE, bindDefault] $ \bind -> do
    check "shared let and default-case alias summaries stay finite and ordered" [1,2]
      (ids (A.entryDemand M.empty M.empty (chain bind (add (var 1) (var 2)))))
    forM_ [(add (intLit 1) (intLit 2), True), (divide (intLit 1) (intLit 0), False)] $ \(first, complete) ->
      check "closed shared aliases retain empty prefixes without expanding the DAG"
        (observe ([], complete))
        (observe (actual (A.entryDemand M.empty M.empty (chain bind first))))

-- A deliberately unindexed capture fixed point: recompute every lexical
-- free set and every worker on every round. The oracle uses host Set/Map and
-- does not rely on captureIndexed, neededFree or the production worklist.
free :: IR.CoreExpr -> Set.Set H.Int
free term = case term of
  IR.CVar n -> Set.singleton (O.nameId n)
  IR.CLam n _ body -> Set.delete (O.nameId n) (free body)
  IR.CApp f a -> Set.union (free f) (free a)
  IR.CLet n _ rhs body -> Set.union (free rhs) (Set.delete (O.nameId n) (free body))
  IR.CLetRec bindings body -> Set.difference (Set.unions (free body : [free rhs | (_, _, rhs) <- bindings]))
    (Set.fromList [O.nameId n | (n, _, _) <- bindings])
  IR.CJoin _ j ps rhs body -> Set.union
    (Set.difference (free rhs) (Set.fromList (map (O.nameId . snd) ps)))
    (Set.delete (O.nameId j) (free body))
  IR.CJoinRec _ defs body -> Set.difference
    (Set.unions (free body : [Set.difference (free rhs) (Set.fromList (map (O.nameId . snd) ps)) | (_, ps, rhs) <- defs]))
    (Set.fromList [O.nameId j | (j, _, _) <- defs])
  IR.CJump j args -> Set.unions (Set.singleton (O.nameId j) : map free args)
  IR.CCase subject mb _ alternatives ->
    let altFree = Set.unions (map arm alternatives)
        scoped = case mb of { T.Nothing -> altFree; T.Just n -> Set.delete (O.nameId n) altFree }
    in Set.union (free subject) scoped
  _ -> Set.empty
  where
    arm (IR.CoreAlt pattern body) = Set.difference (free body) (Set.fromList (bound pattern))
    bound (T.XDefaultPattern n) = optional n
    bound (T.XConstructorPattern _ ns) = concatMap optional ns
    optional T.Nothing = []
    optional (T.Just n) = [O.nameId n]

captureReference :: [(T.XName, A.WorkerFunction)] -> Map.Map H.Int (Set.Set H.Int)
captureReference workers = fixed (Map.fromList [(O.nameId n, Set.fromList (map O.nameId (A.captures f))) | (n,f) <- workers])
  where
    fixed previous =
      let current = Map.fromList [(O.nameId n, Set.difference
            (Set.unions [Map.findWithDefault (Set.singleton v) v previous | v <- Set.toList (free (A.functionBody f))])
            (Set.fromList (map O.nameId (A.parameters f)))) | (n,f) <- workers]
      in if current == previous then current else fixed current

captureChecks :: IO ()
captureChecks = do
  let worker i args body = (name i, A.WorkerFunction (map name args) body []
          (S.singleton (name 555)) (A.EntryDemand [name 556] False))
      pair a b = appE a b
      fixtures =
        [[worker i [] (var (if i == 64 then 1000 else i+1)) | i <- [1..64]],
         [worker 1 [] (pair (var 2) (var 3)), worker 2 [] (var 4), worker 3 [] (var 4), worker 4 [] (var 1000)],
         [worker 1 [] (pair (var 2) (var 1000)), worker 2 [] (pair (var 3) (var 1001)), worker 3 [] (var 1)],
         [worker 1 [] (var 2), worker 2 [1000] (pair (var 1) (var 1000)), worker 3 [] (var 1001)],
         [worker 1 [10] (letE (name 12) (var 11) (pair (var 12) (var 10))),
          worker 2 [] (caseE (var 1) [IR.CoreAlt
            (T.XConstructorPattern "Pair" [T.Just (name 30),T.Nothing]) (pair (var 30) (var 31))])]]
  forM_ fixtures $ \workers -> do
    let result = A.captureFixed (M.fromList O.compareName workers)
        captured = Map.fromList [(O.nameId n, Set.fromList (map O.nameId (A.captures f))) | (n,f) <- M.toList result]
    check "capture worklist agrees with whole-table fixed point" (captureReference workers) captured
    forM_ workers $ \(n, original) -> case M.lookup O.compareName n result of
      T.Nothing -> fail "capture propagation lost a worker"
      T.Just updated -> do
        check "capture propagation retains parameters" (map O.nameId (A.parameters original)) (map O.nameId (A.parameters updated))
        check "capture propagation retains bodies" True (X.equalErased (A.functionBody original) (A.functionBody updated))
        check "capture propagation retains strict facts" (map O.nameId (S.toList (A.strict original))) (map O.nameId (S.toList (A.strict updated)))
        check "capture propagation retains entry order and completeness" (observe (actual (A.entrySummary original))) (observe (actual (A.entrySummary updated)))

  let outer = T.XName 11 "first"
      duplicate = T.XName 11 "other"
      defs = [(outer, lamE (name 20) (var 20)),
              (duplicate, lamE (name 21) (var 21))]
      nested = letE duplicate (lamE (name 22) (var 22)) (var 11)
      collect term = [(O.nameId n, H.unpack hint, map O.nameId (A.parameters f))
                      | (n@(T.XName _ hint),f) <- M.toList (A.collect term)]
  check "worker collection keeps the first binder and spelling of a repeated identity"
    [(11,"first",[20])] (collect (letRecE defs nested))
  check "worker collection visits application operands left to right"
    [(11,"first",[20])] (collect (appE (letRecE defs (var 11)) nested))
  let graph = [worker 1 [] (pair (var 2) (var 3)),
               worker 2 [900] (pair (var 4) (var 901)),
               worker 3 [901] (var 4),
               worker 4 [] (pair (var 1) (pair (var 900) (var 902)))]
      observed excluded workers =
        [(O.nameId n, map O.nameId (A.captures f)) |
          (n,f) <- M.toList (A.captureFixedExcluding excluded (M.fromList O.compareName workers))]
  check "capture deltas respect parameter boundaries, exclusions and cyclic re-entry"
    [(1,[900,901]), (2,[901]), (3,[900]), (4,[900,901])] (observed (IS.singleton 902) graph)
  let seeded = (name 1, A.WorkerFunction [] (var 2) [name 999] S.empty (A.EntryDemand [] False))
  check "pre-seeded capture sets can shrink"
    [(1,[900]), (2,[900])] (observed IS.empty [seeded, worker 2 [] (var 900)])

-- Evaluate each body against the preceding host Map until the whole table
-- stops changing. Prefixes, strict sets and hints all come from the list
-- interpreter above, independently of the production propagation and index.
demandReference :: Map.Map H.Int A.WorkerFunction -> Map.Map H.Int A.WorkerFunction
demandReference previous =
  let step f =
        let allowed = map O.nameId (A.parameters f ++ A.captures f)
            (names,complete) = reference previous Map.empty (A.functionBody f)
            kept = filter ((`elem` allowed) . O.nameId) names
        in A.WorkerFunction (A.parameters f) (A.functionBody f) (A.captures f)
             (S.fromList O.compareName kept) (A.EntryDemand kept complete)
      key f = (map O.nameId (A.entryOrder f), A.demandComplete (A.entrySummary f))
      next = Map.map step previous
  in if Map.map key previous == Map.map key next then previous else demandReference next

demandFixedChecks :: IO ()
demandFixedChecks = do
  let worker i args body = (name i, A.WorkerFunction (map name args) body [] S.empty (A.EntryDemand [] False))
      call i = IR.mkApp (var i)
      chain n = [worker i [-i] (if i == n then var (-i) else call (i+1) [var (-i)]) | i <- [1..n]]
      -- g is bound inside the caller, so a free-variable index misses its edge.
      nested = letE (name 2) (lamE (name 102) (var 102)) (call 2 [var 101])
      subject term = caseE term [IR.CoreAlt (T.XDefaultPattern (T.Just (name 800))) (var 800)]
      cap hint = T.XName 900 hint
      seeded i body captured = (name i, A.WorkerFunction [name (-i)] body captured
                                 (S.singleton (name 555)) (A.EntryDemand [cap "old"] True))
      captures = [seeded 3 (IR.CVar (cap "new")) [cap "new"],
                  seeded 2 (call 3 [var (-2)]) [cap "outer"],
                  seeded 1 (call 2 [var (-1)]) [cap "outer"]]
      unused = error "worker demand forced an unused AST subtree"
      lazyWorkers =
        [worker 1 [101] (letE (name 801) unused (var 101)),
         worker 2 [] (call 3 [unused]), worker 3 [301] (intLit 0),
         worker 4 [] (prim T.PSeq [IR.CHole 1,unused]),
         worker 5 [] (prim T.PIfThenElse [IR.CHole 1,unused,unused]),
         worker 6 [] (appE (IR.CCon "Box") unused),
         worker 7 [] (prim T.PAddInt [unused]),
         worker 8 [] (IR.mkCaseFromAlts unused IR.RepPtr [IR.CoreAlt (T.XDefaultPattern T.Nothing) (intLit 0)]),
         worker 9 [] (call 9000 [unused])]
      fixtures =
        [[], chain 1, chain 48, lazyWorkers, [worker 1 [101] nested, worker 2 [102] (var 102)],
         [worker 1 [101,102] (letE (name 801) (call 3 [var 101]) (call 2 [var 801, var 102])),
          worker 2 [201,202] (call 4 [var 202,var 201]),
          worker 3 [301] (subject (call 5 [var 301])),
          worker 4 [401,402] (prim T.PAddInt [var 401,var 402]), worker 5 [501] (var 501)],
         [worker 1 [101,102] (prim T.PSeq [var 101,call 2 [var 102,var 101]]),
          worker 2 [201,202] (prim T.PSeq [var 201,call 1 [var 202,var 201]])],
         [worker 1 [101] (call 2 [var 101]), worker 2 [201] (call 3 [var 201]),
          worker 3 [301] (intLit 1), worker 4 [] (call 1 []),
          worker 5 [] (call 1 [intLit 0,intLit 0])],
         captures, captures ++ [(name (i+10), f) | (i, rhs) <- zip [1..5] [12,13,14,15,0],
           let (_,f) = worker (i+10) [-i] (if rhs == 0 then var (-i) else call rhs [var (-i)])]]
      facts f = (observe (actual (A.entrySummary f)), observe (S.toList (A.strict f), True))
  forM_ fixtures $ \workers -> do
    let expected = demandReference (Map.fromList [(O.nameId k, f) | (k, f) <- workers])
        result = M.toList (A.demandFixed (M.fromList O.compareName workers))
    check "demand worklist preserves each worker's ordered prefix, hints, completeness and strict set"
      (Map.toList (Map.map facts expected)) [(O.nameId k, facts f) | (k,f) <- result]

-- Single-capture private thunks and single-capture reusable closures pass their
-- one capture directly in %env. Two or more captures still use an MlfEnv.
privateCaptureChecks :: IO ()
privateCaptureChecks = do
  let boxed t = appE (IR.CCon "Box") t
      multiply a b = prim T.PMulInt [a,b]
      ir term = case Codegen.generate (M.fromList H.v_compareString [("Box",(17,1))]) term of
        T.Left why -> fail (H.unpack why)
        T.Right (_,chunks) -> pure (unlines (map H.unpack chunks))
      one = lamE (name 1) (boxed (multiply (var 1) (var 1)))
      two = lamE (name 1) (lamE (name 2) (boxed (multiply (var 1) (var 2))))
      reusableOne = lamE (name 1) (lamE (name 2) (multiply (var 1) (var 2)))
      reusableTwo = lamE (name 1) (lamE (name 2) (lamE (name 3) (multiply (multiply (var 1) (var 2)) (var 3))))
      directThunk line = "call ptr @mlf.thunk.inline(ptr @mlf.code." `isInfixOf` line &&
                         ", ptr %" `isInfixOf` line
      directClosure line = "call ptr @mlf.closure.inline(ptr @mlf.code." `isInfixOf` line &&
                           ", ptr %" `isInfixOf` line
  a <- ir one
  b <- ir two
  c1 <- ir reusableOne
  c2 <- ir reusableTwo
  check "one private capture can be the callback argument" True (any directThunk (lines a))
  check "two private captures use separate slots" True
    ("call ptr @mlf.allocate.thunk.fill.2(ptr @mlf.code." `isInfixOf` b)
  check "one-capture reusable closure passes capture directly without MlfEnv" True
    (any directClosure (lines c1) &&
     not ("call ptr @mlf_env_new(i64 1)" `isInfixOf` c1) &&
     not ("getelementptr i8, ptr %env, i64 8" `isInfixOf` c1))
  check "reusable function does not use the private thunk convention" False (any directThunk (lines c1))
  check "two-capture reusable closure reads capture slots from MlfEnv" True
    ("getelementptr i8, ptr %env, i64 8" `isInfixOf` c2 &&
     "getelementptr i8, ptr %env, i64 16" `isInfixOf` c2)

fieldRecordChecks :: IO ()
fieldRecordChecks = do
  let arities = M.fromList H.v_compareString
        [("K",1),("P",2),("Z",0),("Bad1",error "first arity"),("Bad2",error "second arity")]
      initial = M.singleton "Base" [True]
      ev = Fields.Evaluate S.empty
      bare c = ev (IR.CCon c)
      app c arg = ev (appE (IR.CCon c) arg)
      facts = Fields.run True arities M.empty
      rows m = [(H.unpack k,vs) | (k,vs) <- M.toAscList m]
      failed label expected m = do
        result <- try (evaluate (M.size m)) :: IO (Either ErrorCall H.Int)
        case result of
          Left e -> check label expected (takeWhile (/= '\n') (displayException e))
          Right _ -> fail (label ++ ": expected a failure")
  check "strict fields meet across saturated sites and escape at partial applications"
    [("Base",[True]),("K",[False]),("P",[False,False]),("Z",[])]
    (rows (facts initial [app "K" (intLit 1),app "K" (var 4),app "P" (intLit 7),bare "Z"]))
  check "long streams of identical constructor escapes preserve incoming fields"
    [("Base",[True]),("K",[False])] (rows (facts initial (replicate 400000 (bare "K"))))
  failed "the outer bare constructor inspects its arity first" "second arity"
    (facts (error "incoming facts") [bare "Bad1",bare "Bad2"])
  failed "a remaining work item is demanded before collecting bare arities" "work tail"
    (facts (error "incoming facts") (bare "Bad1" : error "work tail"))
  failed "a saturated site's arity is checked before the work tail" "first arity"
    (facts (error "incoming facts") (app "Bad1" (intLit 1) : error "work tail"))

fieldListChecks :: IO ()
fieldListChecks = do
  let finite = [[],[False],[True],[True,False],[False,True],[True,True,False]]
      reference [] = []
      reference rows = foldr1 Fields.meet rows
      observe f value = do
        answer <- try (evaluate (f value)) :: IO (Either ErrorCall Int)
        pure (either (Left . takeWhile (/= '\n') . displayException) Right answer)
      first [] = -1
      first (x:_) = fromEnum x
      partial = [ [[False],error "older row"],
                  [[],error "unused row"],
                  [[False],[error "unused older bit"]],
                  [[error "new bit"],[error "old bit"]],
                  [True:error "new tail",False:error "old tail"],
                  [error "new row",[],error "old row"] ]
  forM_ ([[]] ++ [[a,b,c] | a <- finite,b <- finite,c <- finite]) $ \rows ->
    check "field columns meet from newest to oldest" (reference rows) (Fields.meetFieldRows rows)
  forM_ partial $ \rows ->
    forM_ [length,first,first . drop 1] $ \f -> do
      expected <- observe f (reference rows)
      actualValue <- observe f (Fields.meetFieldRows rows)
      check "field-list demand and error order" expected actualValue

checkedWitnessChecks :: IO ()
checkedWitnessChecks = do
  let application a b = appE (var a) (var b)
      leaf = intLit 0
      alternative i = IR.CoreAlt (T.XDefaultPattern (T.Just (name i)))
      samples = [appE (application 1 2) (application 3 4),
                 lamE (name 1) (appE (application 1 2) (var 3)),
                 letE (name 1) (application 1 2) (application 1 3),
                 letRecE [(name 1,application 2 3),(name 2,application 1 4)] (application 1 5),
                 caseE (application 3 4) [alternative 3 (application 3 5),alternative 5 leaf],
                 IR.mkApp (var 1) (replicate 80 leaf ++ [application 3 4]),
                 foldr IR.CApp (application 3 4) (replicate 80 leaf)]
  forM_ samples $ \term -> do
    let tree = O.indexUses term
    forM_ [O.useCounts tree, M.empty, M.fromList O.compareName [(name 2,1),(name 5,1)]] $ \outer -> do
      let allWitnesses = O.negativeCallsIn outer tree
          isOuter n = M.member O.compareName n outer
      forM_ [0..6] $ \i ->
        check "checked call witnesses agree with the complete scope-aware set"
          (S.member O.compareName (name i) allWitnesses)
          (O.negativeMemberWith True isOuter (name i) tree)

  -- Inspect the checked spine before materialization. Each use of y contributes
  -- three free x occurrences, but the inlining decision counts only up to four.
  let x = -17
      y = 2^50 + 3
      (u,v) = (1,2)
      pair a b = appE (application 3 a) (var b)
      triple = IR.mkApp (IR.CCon "K") (replicate 3 (var x))
      queued = letE (name y) triple (pair y y)
      mutual = letRecE [(name u,application v x),(name v,application u x)] (pair u v)
      cases =
        [ ("two queued triples", queued, [(x,(6,4,True))])
        , ("replaced free variable", letE (name x) leaf queued, [(x,(0,0,False))])
        , ("outer argument", application x y, [(x,(1,1,False))])
        , ("bound argument", lamE (name y) (application x y), [(x,(1,1,True))])
        , ("recursive group", mutual, [(u,(0,0,False)),(v,(0,0,False)),(x,(2,2,True))])
        ]
  forM_ cases $ \(label,term,expected) -> do
    let (O.CheckedSpine _ _ _ stats _ _,_) = O.runFresh (O.passSpineChecked term) 100
    forM_ expected $ \(i,want) -> do
      let query = T.XName i "different hint"
      check (label ++ " at " ++ show i) want
        (O.statsExactCount stats query, O.statsCount stats query, O.statsWitness stats query)

freeNameChecks :: IO ()
freeNameChecks = do
  let far = 2^50 + 3
      v i = T.XVarTerm (T.XName i "occurrence")
      inst = T.XInstantiationSpine (name 14) [("first", False, v 7), ("second", True, v 15)]
      projected = T.XProjection [(name 16,T.XTyVar 9,T.Nothing)] (name 17)
      branches = T.XCase (v 12) T.XBot
        [T.XAlternative (T.XConstructorPattern "K" [T.Just (name 13),T.Nothing])
           (T.XApp (v 13) inst),
         T.XAlternative (T.XDefaultPattern T.Nothing) (T.XApp (v 13) projected)]
      scope = T.XLet (name 7) (v 7) (T.XAbs (name 8) T.XBot (T.XLetRec
        [(name (-3),T.XBot,T.XApp (v far) (v 12)),
         (name far,T.XBot,T.XApp (v (-3)) (v 8))] branches))
      allowed n = case X.nameId n of
        7 -> True
        12 -> True
        13 -> False
        14 -> False
        15 -> True
        _ -> error "external predicate received a bound name"
  check "lexical names retain their order and packed spine head"
    [7,7,8,-3,far,12,far,-3,8,12,13,13,14,7,15,13,16,17] (map X.nameId (Traversal.names scope))
  check "lexical scopes use numeric identity and retain free duplicates"
    [7,12,12,14,15,13] (map X.nameId (Traversal.freeNames scope))
  check "outer predicate applies only to free occurrences before the suffix"
    [7,12,12,15,99] (map X.nameId (Traversal.freeNamesOnto allowed scope [name 99]))
  let deep = foldr (\i rest -> T.XAbs (name i) T.XBot rest)
        (T.XApp (v 0) (T.XApp (v 4000) (v 4001))) [1..4000]
  check "deeply nested scopes distinguish bound and free names"
    [0,4001] (map X.nameId (Traversal.freeNames deep))
  let first = IR.CVar (T.XName 7 "first")
      later = IR.CVar (T.XName 7 "later")
      rows names = [(key,H.unpack hint) | (key,T.XName _ hint) <- IM.toList names]
      names = O.applicationFree IS.empty IM.empty
      left = foldl IR.CApp first (replicate 80000 later)
      right = foldr IR.CApp first (replicate 80000 later)
      scoped = letE (name 7) first (caseE later
        [IR.CoreAlt (T.XDefaultPattern (T.Just (name 8))) (appE (var 8) (var (-5)))])
      recursive = letRecE [(name 2,appE later (var 2))] first
  check "a deep left application keeps its first free representative" [(7,"first")] (rows (names left))
  check "a deep right application keeps its first free representative" [(7,"later")] (rows (names right))
  check "let and pattern scopes retain the free names outside them" [(-5,"same spelling"),(7,"first")]
    (rows (names scoped))
  check "a recursive let visits its body before collecting binding names" [(7,"first")] (rows (names recursive))
  check "an incoming representative survives duplicate names" [(7,"incoming")]
    (rows (O.applicationFree IS.empty (IM.singleton 7 (T.XName 7 "incoming")) recursive))
  let joined = IR.CJoin IR.JoinPure (name 4) [(IR.RepPtr, name 5)] (appE (var 5) first)
        (IR.CJoinRec IR.JoinPure [(name 8, [(IR.RepPtr, name 6)], IR.CJump (name 4) [var 6, later])]
          (IR.CJump (name 8) [IR.CJump (name (-2)) [var 5]]))
      representatives names = [(i, H.unpack hint) | T.XName i hint <- names]
  forM_ [left,right,scoped,recursive,joined] $ \term ->
    check "capture inputs preserve the scoped free list, signed order and first spelling"
      (representatives (S.toList (IR.free term))) (representatives (A.freeNames term))
  let bad = IR.CApp (error "earlier shape") (error "later shape")
  result <- try (evaluate (IM.size (O.applicationFree (error "scope") (error "seed") bad)))
    :: IO (Either ErrorCall H.Int)
  case result of
    Left e -> check "the outer application asks for its right operand first" "later shape"
      (takeWhile (/= '\n') (displayException e))
    Right _ -> fail "accepted an undefined right operand"

-- A checked pass has already assigned globally unique identities. Exercise
-- colliding display names, and also compare repeated numeric identities in
-- nested scopes against the independent, uncached traversal.
factoryCacheChecks :: IO ()
factoryCacheChecks = do
  let refs = IR.mkApp (var 901)
      named (T.XName i hint) = (i, H.unpack hint)
      maybeList T.Nothing = []
      maybeList (T.Just n) = [n]
      children tree = case O.useChildren tree of
        O.UseLeaf -> ([], [])
        O.UseAbs n _ b -> ([n], [b])
        O.UseApp f a -> ([], [f,a])
        O.UseLet n _ v b -> ([n], [v,b])
        O.UseRec vs b -> ([n | (n,_,_) <- vs], [v | (_,_,v) <- vs] ++ [b])
        O.UseCase x mb _ as -> (maybeList mb ++ concatMap (X.patternNames . fst) as, x : map snd as)
        O.UseJoin _ j ps rhs b -> (j : map snd ps, [rhs, b])
        O.UseJoinRec _ defs b -> ([j | (j,_,_) <- defs] ++ concatMap (\(_,ps,_) -> map snd ps) defs, [rhs | (_,_,rhs) <- defs] ++ [b])
        O.UseJump j args -> ([j], args)
      inventory tree =
        let (ns,cs) = children tree
            counts = [(named n, k) | (n,k) <- M.toList (O.useCounts tree)]
            (vs,bits) = case O.useTerm tree of
              IR.CDouble d -> ([], [castDoubleToWord64 d])
              IR.CVar n -> ([n], [])
              _ -> ([], [])
        in (map named (ns ++ vs), bits, counts) : concatMap inventory cs
      volatile = letRecE [(name 71,lamE (name 72) (var 72))]
                   (refs (replicate 20 (var 71)))
      shape width hint bits =
        let outer = T.XName 51 "outer"
            inner = T.XName 51 hint
            payload = dblLit (castWord64ToDouble bits)
            rhs i = lamE outer (caseE (var 900)
              [IR.CoreAlt (T.XConstructorPattern "K" [T.Just inner])
                 (refs (replicate 40 (IR.CVar inner) ++ [intLit i, payload])),
               IR.CoreAlt (T.XDefaultPattern T.Nothing) (IR.CVar outer)])
            row i b | i == 0 = letE (name i) volatile b
                    | odd i = letRecE [(name i, rhs i)] b
                    | otherwise = letE (name i) (rhs i) b
            body = foldr row (refs (concat [[var i,var i] | i <- [0..width-1]])) [0..width-1]
        in lamE (name 800) (lamE (name 801) body)
      comparePass prev seed t = do
        let (expected,end) = O.runFresh (O.passOwnedFor True t) seed
            ((actualTree,cache),end') = O.runFresh (O.cachedDeclarationPass prev IM.empty t) seed
        check "factory cache preserves fresh allocation" end end'
        check "factory cache preserves erased terms" True (O.sameStableInput (O.useTerm expected) (O.useTerm actualTree))
        check "factory cache preserves names, float bits and use counts" (inventory expected) (inventory actualTree)
        pure cache
      atom n = appE (IR.CCon "Box") n
      wrappers = [id, atom, \f -> letE (name 999) f (atom (var 999))]
  forM_ [15,16,17] $ \width -> forM_ wrappers $ \wrap -> do
    let t = shape width
        go _ [] = pure ()
        go prev ((seed,h,b):rest) = do
          cache <- comparePass prev seed (wrap (t h b))
          check "only a qualifying factory caches its stable declarations" (width >= 16) (IM.member 1 cache)
          check "a fresh-consuming declaration is never cached" False (IM.member 0 cache)
          go cache rest
    go IM.empty [(1000,"inner",0), (2000,"renamed",0x8000000000000000),
                 (3000,"renamed",0x7ff8000000000001), (4000,"renamed",0x7ff8000000000002),
                 (5000,"inner",0x7ff8000000000002), (6000,"inner",0x7ff8000000000002)]
  let ((_,cache),end) = O.runFresh (O.normalizeStableRhs IM.empty IM.empty (name 0) volatile) 7000
  check "the uncached copy actually consumes identities" True (end > 7000 && IM.null cache)


demandedApplicationChecks :: IO ()
demandedApplicationChecks = do
  let apply = appE
      bind body = lamE (name 0) (lamE (name 1) body)
      unknown = apply (var 0) (var 1)
      boxed = apply (IR.CCon "Box") unknown
      ir term = case Codegen.generate (M.fromList H.v_compareString [("Box",(17,1))]) term of
        T.Left why -> fail (H.unpack why)
        T.Right (_,chunks) -> pure (unlines (map H.unpack chunks))
      demanded = "call ptr @mlf.force.application("
      allocated = "call ptr @mlf.application.inline("
  single <- ir (bind unknown)
  double <- ir (bind (apply unknown (var 1)))
  suspended <- ir (bind boxed)
  literal <- ir (intLit 42)
  branch <- ir (bind (caseE (var 0)
    [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just (name 2)]) (apply (var 1) (var 2))]))
  check "a selected callback can return its next application to the forcing loop" True
    (isInfixOf allocated branch && not (isInfixOf demanded branch))
  check "a demanded unknown call uses the closure entry" True (isInfixOf demanded single)
  check "demanded application fast-paths CLOSURE_MULTI (tag 41) alongside CLOSURE (tag 5)" True
    ("icmp eq i8 %tag, 5" `isInfixOf` single && "icmp eq i8 %tag, 41" `isInfixOf` single)
  check "each demanded operand in a curried spine is applied" 2
    (length (filter (isInfixOf demanded) (lines double)))
  check "a suspended application still has its sharing cell" True (isInfixOf allocated suspended)
  check "a lazy constructor does not enter its argument" False (isInfixOf demanded suspended)
  check "a program without application omits the helper" False
    (isInfixOf "define private ptr @mlf.force.application" literal)

multiApplyChecks :: IO ()
multiApplyChecks = do
  let add a b = prim T.PAddInt [a,b]
      sumVars (x:xs) = foldl add (var x) (map var xs)
      sumVars [] = intLit 0
      lams ids body = IR.mkLam [(name i, IR.RepPtr) | i <- ids] body
      apps f xs = IR.mkApp f xs
      ir term = case Codegen.generatePreparedProgram True S.empty M.empty M.empty term of
        T.Left why -> fail (H.unpack why)
        T.Right (_,chunks) -> pure (unlines (map H.unpack chunks))
      irBox term = case Codegen.generatePreparedProgram True S.empty (M.fromList H.v_compareString [("Box",(17,1))]) M.empty term of
        T.Left why -> fail (H.unpack why)
        T.Right (_,chunks) -> pure (unlines (map H.unpack chunks))
      -- 1. Escaping 2/3/4-arg workers emit CLOSURE_MULTI with { i64, ptr } descriptor and register trampoline.
      worker2 = lams [1] (letE (name 20) (lams [30,31] (var 1)) (var 20))
      worker4 = lams [1,2]
        (letE (name 20) (lams [30,31,32,33] (var 32)) (var 20))
      -- 2. 1-arg and 5-arg workers stay on @mlf_closure without @mlf_closure_multi.
      worker1 = lams [1] (letE (name 20) (lams [30] (sumVars [1,30])) (var 20))
      worker5 = lams [1] (letE (name 20) (lams [30,31,32,33,34] (sumVars [1,30,31,32,33,34])) (var 20))
      -- 3. Anonymous multi-arg CLam within arity 2..4 and width <= 1 emits CLOSURE_MULTI;
      -- wider captures (width >= 2) or arity >= 5 stay on @mlf_closure.
      anon2 = lams [1,2] (add (var 1) (var 2))
      anon2Cap1 = lamE (name 1) (appE (IR.CCon "Box") (lams [2,3] (sumVars [1,2,3])))
      anon2Cap2 = lamE (name 1) (letE (name 2) (add (var 1) (intLit 1)) (lams [3,4] (sumVars [1,2,3,4])))
      anon5 = lams [1,2,3,4,5] (sumVars [1,2,3,4,5])
      -- 4. Demanded 1/2/3/4/6-arg generic calls use register mlf_apply1..4 (no alloca / mlf_apply_n).
      call1 = lams [1,2] (apps (var 1) [var 2])
      call2 = lams [1,2,3] (apps (var 1) [var 2, var 3])
      call3 = lams [1,2,3,4] (apps (var 1) [var 2, var 3, var 4])
      call4 = lams [1,2,3,4,5] (apps (var 1) [var 2, var 3, var 4, var 5])
      call6 = lams [1..7] (apps (var 1) (map var [2..7]))
      -- 5. Suspended multi-arg call in a constructor field stays lazy via @mlf_application.
      suspended2 = lams [1,2,3] (appE (IR.CCon "Box") (apps (var 1) [var 2, var 3]))
  wide <- ir (lamE (name 1) (letE (name 2) (add (var 1) (intLit 1)) (letE (name 20) (lams [30,31] (prim T.PIfThenElse [prim T.PEqInt [var 30,intLit 0],var 1,var 2])) (var 20))))
  wide3 <- ir (lamE (name 1) (letE (name 2) (add (var 1) (intLit 1)) (letE (name 20) (lams [30,31,32] (prim T.PIfThenElse [prim T.PEqInt [var 30,intLit 0],var 1,var 2])) (var 20))))
  w2 <- ir worker2
  w4 <- ir worker4
  w1 <- ir worker1
  w5 <- ir worker5
  a2 <- ir anon2
  a2c1 <- irBox anon2Cap1
  a2c2 <- ir anon2Cap2
  a5 <- ir anon5
  c1 <- ir call1
  c2 <- ir call2
  c3 <- ir call3
  c4 <- ir call4
  c6 <- ir call6
  susp <- irBox suspended2
  check "2-arg escaping worker emits @mlf.closure.multi.inline with register trampoline and direct single capture" True
    ("call ptr @mlf.closure.multi.inline(" `isInfixOf` w2 &&
     not ("call ptr @mlf_env_new(i64 1)" `isInfixOf` w2) &&
     "private unnamed_addr constant { i64, ptr } { i64 2, ptr @mlf.multi." `isInfixOf` w2 &&
     "(ptr %env, ptr %a0, ptr %a1) noinline {" `isInfixOf` w2)
  check "4-arg capture-free escaping worker emits static .rodata CLOSURE_MULTI constant with align 16 and shared curry step0" True
    ("private local_unnamed_addr constant { i32, i32, ptr, ptr, ptr } { i32 41, i32 0, ptr @mlf.curry.step0.compact, ptr @mlf.curry.desc." `isInfixOf` w4 &&
     ", ptr @mlf.multi.desc." `isInfixOf` w4 &&
     "}, align 16" `isInfixOf` w4 &&
     not ("call ptr @mlf_closure_multi(" `isInfixOf` w4) &&
     not ("call ptr @mlf.closure.multi.inline(" `isInfixOf` w4) &&
     "private unnamed_addr constant { i64, ptr } { i64 4, ptr @mlf.multi." `isInfixOf` w4 &&
     "(ptr %env, ptr %a0, ptr %a1, ptr %a2, ptr %a3) noinline {" `isInfixOf` w4 &&
     not ("{ i64 3, ptr @mlf.multi." `isInfixOf` w4) &&
     not ("{ i64 2, ptr @mlf.multi." `isInfixOf` w4))
  let entries output = [takeWhile (/= "}") body | body@(start:_) <- tails (lines output),
                        "define private ptr @mlf.multi." `isPrefixOf` start]
  let chooseLast = prim T.PIfThenElse [prim T.PEqInt [var 33,intLit 0],var 1,intLit 7]
      forceStackArg = lams [1] (letE (name 20) (lams [30,31,32,33] chooseLast) (var 20))
  win4 <- ir forceStackArg
  check "one capture and four arguments transfer the forced fifth pointer with musttail" True
    (case entries win4 of
       [body] -> any ("@mlf.force(ptr %a3)" `isInfixOf`) body &&
                 any ("musttail call ptr @mlf.worker." `isInfixOf`) body
       _ -> False)
  check "capture-free entry keeps the unequal-arity tail call legal" True
    (case entries w4 of
       [body] -> any ("= tail call ptr @mlf.worker." `isInfixOf`) body
       _ -> False)
  forM_ [w2,w4] $ \output -> do
    check "one bounded entry" 1 (length (entries output))
    forM_ (entries output) $ \body -> do
      let ops = drop 2 body
      check "bounded entry instruction budget" True (length ops <= 5)
      check "last instruction returns direct worker result" True
        (case reverse ops of
          ret:transfer:_ -> "tail call ptr @mlf.worker." `isInfixOf` transfer &&
                            words ret == ["ret","ptr",head (words transfer)]
          _ -> False)
  check "2-capture 2-arg escaping worker fits Win64 register budget and emits @mlf.closure.multi.inline" True
    ("call ptr @mlf.closure.multi.inline(" `isInfixOf` wide &&
     case entries wide of
       [body] -> any ("= tail call ptr @mlf.worker." `isInfixOf`) body
       _ -> False)
  check "wide captures exceeding 4 total args fall back to ordinary closure" False
    ("call ptr @mlf_closure_multi(" `isInfixOf` wide3 || "call ptr @mlf.closure.multi.inline(" `isInfixOf` wide3)
  check "1-arg 1-capture escaping worker uses compact shared curry without @mlf_env_new(1)" True
    (not ("call ptr @mlf_closure_multi(" `isInfixOf` w1) &&
     not ("call ptr @mlf.closure.multi.inline(" `isInfixOf` w1) &&
     "call ptr @mlf.closure.capture.2(ptr @mlf.curry.term.2." `isInfixOf` w1 &&
     not ("call ptr @mlf_env_new(i64 1)" `isInfixOf` w1))
  check "5-arg 1-capture escaping worker uses shared compact curry chain without @mlf_env_new(1)" True
    (not ("call ptr @mlf_closure_multi(" `isInfixOf` w5) &&
     not ("call ptr @mlf.closure.multi.inline(" `isInfixOf` w5) &&
     not ("call ptr @mlf_env_new(i64 1)" `isInfixOf` w5) &&
     "call ptr @mlf.closure.capture.2(ptr @mlf.curry.compact.step.2, ptr @mlf.curry.desc." `isInfixOf` w5)
  check "0-capture 2-arg anonymous CLam emits static .rodata CLOSURE_MULTI constant with align 16 and shared curry step0" True
    ("private local_unnamed_addr constant { i32, i32, ptr, ptr, ptr } { i32 41, i32 0, ptr @mlf.curry.step0.2, ptr @mlf.curry.desc." `isInfixOf` a2 &&
     ", ptr @mlf.multi.desc." `isInfixOf` a2 &&
     "}, align 16" `isInfixOf` a2 &&
     not ("call ptr @mlf_closure_multi(" `isInfixOf` a2) &&
     not ("call ptr @mlf.closure.multi.inline(" `isInfixOf` a2) &&
     not ("call ptr @mlf_env_new(i64 1)" `isInfixOf` a2) &&
     "private unnamed_addr constant { i64, ptr } { i64 2, ptr @mlf.code." `isInfixOf` a2)
  check "1-capture 2-arg anonymous CLam emits direct-env @mlf.closure.multi.inline with direct bodySym entry and zero @mlf.multi trampoline" True
    ("call ptr @mlf.closure.multi.inline(" `isInfixOf` a2c1 &&
     not ("call ptr @mlf_env_new(i64 1)" `isInfixOf` a2c1) &&
     null (entries a2c1) &&
     "private unnamed_addr constant { i64, ptr } { i64 2, ptr @mlf.code." `isInfixOf` a2c1)
  check "2-capture anonymous CLam stays on ordinary/compact closure" False
    ("call ptr @mlf_closure_multi(" `isInfixOf` a2c2 || "call ptr @mlf.closure.multi.inline(" `isInfixOf` a2c2)
  check "5-arg 0-capture anonymous CLam emits static .rodata CLOSURE constant and preserves width=0 closure chain" True
    ("private local_unnamed_addr constant { i32, i32, ptr, ptr, i64 } { i32 5, i32 0, ptr @mlf.code." `isInfixOf` a5 &&
     ", ptr null, i64 0 }, align 16" `isInfixOf` a5 &&
     "@mlf.closure.chain(ptr %env, ptr %arg, i64 0," `isInfixOf` a5 &&
     not ("call ptr @mlf_closure_multi(" `isInfixOf` a5) &&
     not ("call ptr @mlf.closure.multi.inline(" `isInfixOf` a5))
  anon5Cap1 <- irBox (lamE (name 1) (appE (IR.CCon "Box") (lams [2,3,4,5,6] (sumVars [1,2,3,4,5,6]))))
  check "5-arg 1-capture anonymous CLam uses unambiguous direct1 (-1) @mlf.closure.chain and skips @mlf_env_new(1)" True
    ("@mlf.closure.chain(ptr %env, ptr %arg, i64 -1," `isInfixOf` anon5Cap1 &&
     "copy1:" `isInfixOf` anon5Cap1 &&
     "%direct1 = icmp slt i64 %width, 0" `isInfixOf` anon5Cap1 &&
     not ("call ptr @mlf_env_new(i64 1)" `isInfixOf` anon5Cap1))
  anon1Zero <- ir (lamE (name 1) (add (var 1) (intLit 1)))
  check "1-arg 0-capture anonymous CLam emits static .rodata CLOSURE constant without @mlf.closure.inline" True
    ("private local_unnamed_addr constant { i32, i32, ptr, ptr, i64 } { i32 5, i32 0, ptr @mlf.code." `isInfixOf` anon1Zero &&
     ", ptr null, i64 0 }, align 16" `isInfixOf` anon1Zero &&
     not ("call ptr @mlf_closure(" `isInfixOf` anon1Zero) &&
     not ("call ptr @mlf.closure.inline(" `isInfixOf` anon1Zero))
  worker2Zero <- ir (letE (name 20) (lams [30,31] (add (var 30) (var 31))) (var 20))
  check "0-capture 2-arg worker emits static .rodata CLOSURE_MULTI and shared @mlf.curry.step0.2 without per-worker @mlf.curry.N or @mlf_env_new(1)" True
    ("private local_unnamed_addr constant { i32, i32, ptr, ptr, ptr } { i32 41, i32 0, ptr @mlf.curry.step0.2, ptr @mlf.curry.desc." `isInfixOf` worker2Zero &&
     ", ptr @mlf.multi.desc." `isInfixOf` worker2Zero &&
     "}, align 16" `isInfixOf` worker2Zero &&
     "define private ptr @mlf.curry.step0.2(ptr %env, ptr %arg) noinline {" `isInfixOf` worker2Zero &&
     "define private ptr @mlf.curry.term.2." `isInfixOf` worker2Zero &&
     not ("define private ptr @mlf.curry.0(" `isInfixOf` worker2Zero) &&
     not ("call ptr @mlf_env_new(i64 1)" `isInfixOf` worker2Zero))
  check "demanded 1-arg generic call emits @mlf_apply1 without @mlf_application" True
    ("call ptr @mlf_apply1(" `isInfixOf` c1 && not ("call ptr @mlf_application(" `isInfixOf` c1) && not ("call ptr @mlf.application.inline(" `isInfixOf` c1))
  check "demanded 2-arg generic call emits @mlf_apply2 without @mlf_application" True
    ("call ptr @mlf_apply2(" `isInfixOf` c2 && not ("call ptr @mlf_application(" `isInfixOf` c2) && not ("call ptr @mlf.application.inline(" `isInfixOf` c2))
  check "demanded 3-arg generic call emits @mlf_apply3 without @mlf_application" True
    ("call ptr @mlf_apply3(" `isInfixOf` c3 && not ("call ptr @mlf_application(" `isInfixOf` c3) && not ("call ptr @mlf.application.inline(" `isInfixOf` c3))
  check "demanded 4-arg generic call emits @mlf_apply4 without @mlf_application" True
    ("call ptr @mlf_apply4(" `isInfixOf` c4 && not ("call ptr @mlf_application(" `isInfixOf` c4) && not ("call ptr @mlf.application.inline(" `isInfixOf` c4))
  check "demanded 6-arg generic call splits into @mlf_apply4 and @mlf_apply2 without alloca or @mlf_apply_n" True
    ("call ptr @mlf_apply4(" `isInfixOf` c6 &&
     "call ptr @mlf_apply2(" `isInfixOf` c6 &&
     not ("alloca [" `isInfixOf` c6) &&
     not ("mlf_apply_n" `isInfixOf` c6))
  check "suspended multi-arg constructor field preserves lazy @mlf.application.inline and omits @mlf_apply2" True
    ("call ptr @mlf.application.inline(" `isInfixOf` susp && not ("call ptr @mlf_apply2(" `isInfixOf` susp))

checkedSpineChecks :: IO ()
checkedSpineChecks = do
  let refs = IR.mkApp (var 901)
      named (T.XName i hint) = (i, H.unpack hint)
      maybeList T.Nothing = []
      maybeList (T.Just n) = [n]
      children tree = case O.useChildren tree of
        O.UseLeaf -> ([], [])
        O.UseAbs n _ b -> ([n], [b])
        O.UseApp f a -> ([], [f, a])
        O.UseLet n _ v b -> ([n], [v, b])
        O.UseRec vs b -> ([n | (n, _, _) <- vs], [v | (_, _, v) <- vs] ++ [b])
        O.UseCase x mb _ as -> (maybeList mb ++ concatMap (X.patternNames . fst) as, x : map snd as)
        O.UseJoin _ j ps rhs b -> (j : map snd ps, [rhs, b])
        O.UseJoinRec _ defs b -> ([j | (j, _, _) <- defs] ++ concatMap (\(_, ps, _) -> map snd ps) defs, [rhs | (_, _, rhs) <- defs] ++ [b])
        O.UseJump j args -> ([j], args)
      inventory tree =
        let (ns, cs) = children tree
            counts = [(named n, k) | (n, k) <- M.toList (O.useCounts tree)]
            (vs, bits) = case O.useTerm tree of
              IR.CDouble d -> ([], [castDoubleToWord64 d])
              IR.CVar n -> ([n], [])
              _ -> ([], [])
        in (map named (ns ++ vs), bits, counts) : concatMap inventory cs
      compareSpine label seed term = do
        let (pending, endLegacy) = O.runFresh (O.passPendingFor True term) seed
            legacyTree = O.materializePendingWith True pending
            (expected, end) = O.runFresh (O.passOwnedFor True term) seed
            ((actualTree, _), end') = O.runFresh (O.cachedDeclarationPass IM.empty IM.empty term) seed
            ((actualTerm, _), end'') = O.runFresh (O.cachedDeclarationTerm IM.empty IM.empty term) seed
        check (label ++ ": passOwnedFor matches legacy passPendingFor fresh seed") endLegacy end
        check (label ++ ": passOwnedFor matches legacy passPendingFor erased term") True
          (O.sameStableInput (O.useTerm legacyTree) (O.useTerm expected))
        check (label ++ ": passOwnedFor matches legacy passPendingFor inventory")
          (inventory legacyTree) (inventory expected)
        check (label ++ ": cachedDeclarationPass preserves fresh allocation") endLegacy end'
        check (label ++ ": cachedDeclarationTerm preserves fresh allocation") endLegacy end''
        check (label ++ ": cachedDeclarationPass preserves erased term") True
          (O.sameStableInput (O.useTerm legacyTree) (O.useTerm actualTree))
        check (label ++ ": cachedDeclarationTerm preserves erased term") True
          (O.sameStableInput (O.useTerm legacyTree) actualTerm)
        check (label ++ ": cachedDeclarationPass preserves names, float bits and use counts")
          (inventory legacyTree) (inventory actualTree)
      -- 1. Small lambda with branchesToFreeValues used twice must NOT be inlined.
      smallBranchingLam = lamE (name 301) (caseE (var 900)
        [IR.CoreAlt (T.XConstructorPattern "K" []) (var 901),
         IR.CoreAlt (T.XDefaultPattern T.Nothing) (var 301)])
      -- 2. Shared lambda hitting specializeSharedValue Nothing (ordinary) and Just (constant arg).
      ordinarySharedLam = lamE (name 302) (prim T.PAddInt [var 302, prim T.PMulInt [var 302, intLit 3]])
      specializableLam = lamE (name 303) (lamE (name 304)
        (prim T.PAddInt [appE (var 303) (var 304), appE (var 303) (intLit 5)]))
      -- 3. Let-floated RHS (UseLet) + singleton CLetRec + mutually recursive CLetRec + single-use IO/branch/pure.
      floatedRhs = letE (name 401) (prim T.PAddInt [var 900, intLit 1])
                     (prim T.PMulInt [var 401, var 401])
      ioVal = prim T.PIOReturn [prim T.PAddInt [var 900, intLit 2]]
      branchOnlyVal = prim T.PAddInt [var 900, intLit 3]
      sinkableVal = prim T.PAddInt [var 900, intLit 4]
      interleaved =
        letE (name 1) smallBranchingLam $
        letE (name 2) floatedRhs $
        letRecE [(name 3, lamE (name 31) (appE (var 3) (var 31)))] $
        letE (name 4) ordinarySharedLam $
        letE (name 5) specializableLam $
        letRecE [(name 6, lamE (name 61) (appE (var 7) (var 61))),
                 (name 7, lamE (name 71) (appE (var 6) (var 71)))] $
        letE (name 8) ioVal $
        letE (name 9) branchOnlyVal $
        letE (name 10) sinkableVal $
        letE (name 11) (lamE (name 111) (prim T.PAddInt [var 111, intLit 7])) $
        refs [appE (var 1) (intLit 1), appE (var 1) (intLit 2),
              var 2, var 2,
              appE (var 3) (intLit 0),
              appE (var 4) (intLit 10), appE (var 4) (intLit 20),
              appE (appE (var 5) (var 11)) (intLit 1),
              appE (appE (var 5) (var 11)) (intLit 2),
              appE (var 6) (intLit 3),
              prim T.PIOBind [var 8, lamE (name 81) (var 81)],
              prim T.PIfThenElse [var 900, var 9, intLit 0],
              prim T.PAddInt [var 10, intLit 9]]
  compareSpine "interleaved CheckedSpine" 5000 interleaved
  compareSpine "wrapped factory CheckedSpine" 6000 (lamE (name 800) interleaved)
  -- Queued single-use lambda & constructor contractions must match across all four paths
  -- (passPendingFor True, passOwnedFor True, cachedDeclarationPass, cachedDeclarationTerm).
  let queuedBetaSpine =
        letE (name 150) (lamE (name 151) (prim T.PAddInt [var 151, intLit 1])) $
          appE (var 150) (intLit 42)
      queuedPipelineSpine =
        foldr
          (\i -> letE (name (160 + i)) (lamE (name (180 + i)) (IR.mkApp (var 900) [intLit i, var (160 + i - 1), var (180 + i)])))
          (appE (var 164) (intLit 0))
          [1 .. 4]
      queuedCtorCaseSpine =
        letE (name 190) (appE (IR.CCon "Box") (var 901)) $
          caseE (var 190) [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just (name 191)]) (prim T.PAddInt [var 191, intLit 7])]
  compareSpine "queued single-use beta contraction CheckedSpine" 6100 queuedBetaSpine
  compareSpine "queued continuation pipeline CheckedSpine" 6200 queuedPipelineSpine
  compareSpine "queued known-constructor case CheckedSpine" 6300 queuedCtorCaseSpine
  -- Rewriting either child consumes fresh lambda names. Verify both
  -- traversal order and the use counts attached to the rebuilt nodes.
  let callback i = letE (name i) (lamE (name (i+1)) (var (i+1))) $
        refs [appE (var i) (var 903), appE (var i) (var 904)]
      joined = IR.CJoin IR.JoinPure (name 700) [(IR.RepPtr, name 701)] (callback 710)
        (IR.CJoinRec IR.JoinPure
          [(name 702, [(IR.RepPtr, name 703)], IR.CJump (name 700) [callback 720])]
          (caseE (var 905) [IR.CoreAlt (T.XDefaultPattern T.Nothing)
             (IR.CJump (name 702) [appE (callback 730) (callback 740)])]))
      (plain, next) = O.runFresh (O.passOwnedFor False joined) 6500
      (indexed, after) = O.runFresh (O.passUsed (O.indexUses joined)) 6500
  check "direct pass allocates identities in child order" after next
  check "direct pass covers freshening through joins and jumps" True (after > 6500)
  check "direct pass agrees with indexed traversal across joins and jumps"
    (inventory indexed) (inventory plain)
  compareSpine "checked pass across joins and jumps" 6500 joined
  -- P0 regression: moveSingleUse (case + sequenceSingleAction) preceded by atomic let k = 10 or letrec k = 10.
  let moveCaseAtomic =
        letE (name 1) (prim T.PIfThenElse [var 900, IR.CCon "True", IR.CCon "False"]) $
        letE (name 2) (intLit 10) $
        caseE (var 1)
          [IR.CoreAlt (T.XConstructorPattern "True" []) (var 2),
           IR.CoreAlt (T.XConstructorPattern "False" []) (intLit 0)]
      moveCaseRecAtomic =
        letE (name 1) (prim T.PIfThenElse [var 900, IR.CCon "True", IR.CCon "False"]) $
        letRecE [(name 2, intLit 10)] $
        caseE (var 1)
          [IR.CoreAlt (T.XConstructorPattern "True" []) (var 2),
           IR.CoreAlt (T.XConstructorPattern "False" []) (intLit 0)]
      moveSeqAtomic =
        letE (name 1) (prim T.PIOBind [var 900, lamE (name 10) (appE (var 901) (var 10))]) $
        letE (name 2) (intLit 10) $
        prim T.PIOBind [appE (var 902) (var 2), lamE (name 20) (var 1)]
  compareSpine "moveSingleUse case after atomic let" 7000 moveCaseAtomic
  compareSpine "moveSingleUse case after atomic letrec" 7100 moveCaseRecAtomic
  compareSpine "sequenceSingleAction after atomic let" 7200 moveSeqAtomic
  let ((seqTerm, _), seqEnd) = O.runFresh (O.cachedDeclarationTerm IM.empty IM.empty moveSeqAtomic) 7200
  check "sequenceSingleAction after atomic let consumes zero fresh seeds" 7200 seqEnd
  let movedCase = fst (fst (O.runFresh (O.cachedDeclarationTerm IM.empty IM.empty moveCaseAtomic) 7000))
      foldedCaseCore = Core.optimizeCore IS.empty movedCase
  check "Core.optimizeCore folds single-use conditional let-case after atomic let with passing CoreLint" True
    (case Core.coreLint foldedCaseCore of
      T.Right () -> X.equalErased (prim T.PIfThenElse [var 900, intLit 10, intLit 0]) foldedCaseCore
      T.Left _ -> False)
  check "sequenceSingleAction folds into direct bind continuation" True
    (X.equalErased
      (prim T.PIOBind [appE (var 902) (intLit 10),
        lamE (name 20) (prim T.PIOBind [var 900, lamE (name 10) (appE (var 901) (var 10))])])
      seqTerm)
  -- P1-1 + shadowing regressions: duplicate binder IDs and self-referencing non-recursive lets.
  let shadowSingleUse =
        letE (name 1) (intLit 10) $
        letE (name 2) (prim T.PAddInt [var 1, var 1]) $
        letE (name 1) (intLit 20) $
        prim T.PAddInt [var 2, var 1]
      shadowRetained =
        letE (name 1) (intLit 10) $
        letE (name 2) (prim T.PAddInt [var 1, var 1]) $
        letE (name 1) (intLit 20) $
        prim T.PAddInt [prim T.PAddInt [var 2, var 2], var 1]
      selfRefPair =
        letE (name 1) (appE (IR.CCon "Box") (var 1)) $
        appE (appE (IR.CCon "Pair") (var 1)) (var 1)
      selfRefSingleCall =
        letE (name 1) (appE (IR.CCon "Box") (var 1)) $
        appE (var 900) (var 1)
      selfRefSingleCase =
        letE (name 1) (appE (IR.CCon "Box") (var 1)) $
        caseE (var 1) [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just (name 2)]) (var 2)]
  compareSpine "shadowed binder with single-use middle let" 7300 shadowSingleUse
  compareSpine "shadowed binder with retained multi-use middle let" 7400 shadowRetained
  compareSpine "self-referencing small constructor used twice" 7500 selfRefPair
  compareSpine "self-referencing small constructor used once in call" 7600 selfRefSingleCall
  compareSpine "self-referencing small constructor used once in case" 7700 selfRefSingleCase
  -- P1-2 regression: empty CLetRec [] body must be eliminated.
  let emptyRecStandalone = IR.CLetRec [] (var 900)
      emptyRecInSpine = letE (name 1) (intLit 5) (IR.CLetRec [] (prim T.PAddInt [var 1, var 900]))
  compareSpine "empty CLetRec standalone" 7800 emptyRecStandalone
  compareSpine "empty CLetRec in declaration spine" 7900 emptyRecInSpine
  check "empty CLetRec standalone eliminates wrapper" True
    (X.equalErased (var 900)
      (fst (fst (O.runFresh (O.cachedDeclarationTerm IM.empty IM.empty emptyRecStandalone) 7800))))
  -- CLetRec with branchesToFreeValues == True (uses == 1 expandable vs uses == 2 retained).
  let recBranch1 =
        letRecE [(name 1, smallBranchingLam),
                 (name 2, lamE (name 21) (appE (var 2) (var 21)))] $
        prim T.PAddInt [appE (var 1) (intLit 1), appE (var 2) (intLit 2)]
      recBranch2 =
        letRecE [(name 1, smallBranchingLam),
                 (name 2, lamE (name 21) (appE (var 2) (var 21)))] $
        prim T.PAddInt [prim T.PAddInt [appE (var 1) (intLit 1), appE (var 1) (intLit 2)],
                        appE (var 2) (intLit 3)]
  compareSpine "CLetRec expandable branchesToFreeValues (1 use)" 8000 recBranch1
  compareSpine "CLetRec retained branchesToFreeValues (2 uses)" 8100 recBranch2
  -- 4. StableRhs reuse & invalidation across specializeHigherOrder agrees with fresh cold cache.
  let stableRow i b = letE (name i)
        (lamE (name (2000 + i)) (refs (replicate 35 (var (2000 + i)) ++ [intLit i]))) b
      -- Binding 19 is > 31 nodes (so it is cached in StableRhs) AND contains a higher-order call
      -- rewritten by specializeHigherOrder, exercising StableRhs cache invalidation.
      hoCallerRhs = lamE (name 2019)
        (refs (replicate 35 (var 2019) ++
               [appE (appE (var 102) (lamE (name 2020) (prim T.PAddInt [var 2020, intLit 1]))) (var 2019),
                appE (appE (var 102) (lamE (name 2021) (prim T.PAddInt [var 2021, intLit 2]))) (intLit 9)]))
      hoWorker = lamE (name 103) (lamE (name 104)
        (prim T.PIfThenElse
          [prim T.PEqInt [var 104, intLit 0],
           intLit 0,
           prim T.PAddInt
             [appE (var 103) (var 104),
              appE (appE (var 102) (var 103)) (prim T.PSubInt [var 104, intLit 1])]]))
      hoBody =
        letRecE [(name 102, hoWorker)] $
        letE (name 19) hoCallerRhs $
        refs (concat [[appE (var i) (intLit i), appE (var i) (intLit (i + 1))] | i <- [1..18]] ++
              [appE (var 19) (intLit 8), appE (var 19) (intLit 11)])
      hoProgram = foldr stableRow hoBody [1..18]
      ((simple, cached, _), seed1) = O.runFresh (O.stableDeclarationIterationsCached M.empty 16 IM.empty hoProgram) 9000
      (specialized, seed2) = O.runFresh (O.specializeHigherOrder simple) seed1
      ((warmFinal, _, _), seedWarm) = O.runFresh (O.stableDeclarationIterationsCached M.empty 16 cached specialized) seed2
      (coldFinal, seedCold) = O.runFresh (O.stableDeclarationIterations M.empty 16 IM.empty specialized) seed2
  check "hoCallerRhs (>31 nodes) is cached in StableRhs before specializeHigherOrder" True (IM.member 19 cached)
  check "specializeHigherOrder actually rewrites the program containing the cached RHS" False
    (O.sameStableInput simple specialized)
  check "reused StableRhs cache matches cold cache after specializeHigherOrder (seed)" seedCold seedWarm
  check "reused StableRhs cache matches cold cache after specializeHigherOrder (term)" True
    (O.sameStableInput coldFinal warmFinal)
  let worker = lamE (name 1) (lamE (name 2) (prim T.PAddInt [var 1, var 2]))
      useAlias rhs = letE (name 4) rhs (appE (var 4) (var 5))
      partial = appE (var 0) (var 3)
      rewrite rhs value = O.runFresh (O.specializeHigherOrder (letE (name 0) rhs (useAlias value))) 100
      (actual, next) = rewrite worker partial
      expected = letE (name 0) worker (appE partial (var 5))
      mixed call = letE (name 0) worker (letE (name 4) partial
        (IR.mkApp (IR.CCon "Pair") [var 4, appE call (var 5)]))
      (escaped, end) = O.runFresh (O.specializeHigherOrder (mixed (var 4))) 100
  check "partial worker forwards the existing captured variable" True
    (next == 100 && O.sameStableInput actual expected)
  check "escaping partial worker retains its shared binding" True
    (end == 100 && O.sameStableInput escaped (mixed partial))
  let three = lamE (name 1) (lamE (name 2) (lamE (name 3) (var 1)))
      captured = appE (var 0) (var 8)
      calls fn = letE (name 0) three (letE (name 4) captured
        (IR.mkApp (IR.CCon "Pair") [appE (var 4) (var 5), IR.mkApp fn [var 6, var 7]]))
      (split, splitEnd) = O.runFresh (O.specializeHigherOrder (calls (var 4))) 100
  check "only saturated uses of a two-argument alias are forwarded" True
    (splitEnd == 100 && O.sameStableInput split (calls captured))
  forM_ [ ("unknown function", worker, appE (var 9) (var 3))
        , ("already saturated", worker, appE partial (var 6))
        , ("shared computation", worker, appE (var 0) (appE (var 9) (var 3)))
        , ("computed function", lamE (name 1) (appE (var 9) (var 1)), partial)
        , ("unboxed parameter", lamE (name 1) (IR.CLam (name 2) IR.RepDouble (var 2)), partial)
        ] $ \(label, rhs, value) -> do
    let (kept, after) = rewrite rhs value
    check ("partial worker preserves " ++ label) True
      (after == 100 && O.sameStableInput kept (letE (name 0) rhs (useAlias value)))

ownedWrapperChecks :: IO ()
ownedWrapperChecks = do
  let unary c = T.DataDecl c ["a"] [T.ConstructorDecl c [T.Parameter "a"]]
      ds = map unary ["Box", "Wrap"]
      tags = M.fromList H.v_compareString [("Box", (80, 1)), ("Wrap", (81, 1)), ("Pair", (82, 2))]
      box = appE (IR.CCon "Box")
      wrap = appE (IR.CCon "Wrap")
      both a b = appE (appE (IR.CCon "Pair") a) b
      seqCore = IR.mkSeqCore IR.RepPtr
      branch body = caseE (var 7) [IR.CoreAlt (T.XConstructorPattern "Wrap" [T.Just (name 8)]) body]
      workerCall = letE (name 1) (lamE (name 2) (var 2)) (box (var 1))
      samples =
        [ ("no sites", intLit 1)
        , ("nested constructors", box (wrap (intLit 1)))
        , ("lazy callback", lamE (name 2) (appE (var 3) (box (var 2))))
        , ("forced callback", lamE (name 2) (seqCore (var 2) (box (var 2))))
        , ("forced worker", letE (name 1) (lamE (name 2) (seqCore (var 2) (box (var 2)))) (var 1))
        , ("worker as field", workerCall)
        , ("lazy worker parameter", letRecE [(name 1, lamE (name 2) (box (var 2)))] (var 1))
        , ("lazy field", branch (box (var 8)))
        , ("forced field", branch (seqCore (var 8) (box (var 8))))
        , ("different forced name", branch (seqCore (var 7) (box (var 8))))
        , ("primitive seq", prim T.PSeq [var 9, box (var 9)])
        , ("mixed immediates", both (box (IR.CCon "Pair")) (box (IR.CPrim T.PAddInt)))
        , ("partial payload", box (appE (IR.CCon "Pair") (intLit 4)))
        , ("escape before unresolved", both (IR.CCon "Box") workerCall)
        , ("escape after unresolved", both workerCall (IR.CCon "Box"))
        , ("oversaturated", appE (box (intLit 1)) (intLit 2))
        , ("case default binder", caseE (var 4) [IR.CoreAlt (T.XDefaultPattern (T.Just (name 5))) (box (var 5))])
        ]
  forM_ samples $ \(label, term) -> do
    let old = Wrappers.candidates ds tags term
        new = Wrappers.ownedCandidates ds tags term
    check ("owned wrapper facts " ++ label) (map H.unpack (S.toList old)) (map H.unpack (S.toList new))
    check ("owned wrapper rewrite " ++ label) True
      (O.sameStableInput (Wrappers.optimize ds tags term) (Wrappers.optimizeOwned ds tags term))

intMapProjectionChecks :: IO ()
intMapProjectionChecks = do
  let tagChild child = do
        v <- O.freshName
        O.freshPure (appE (IR.CVar v) child)
      numbered term = O.runFresh (O.children tagChild term) 100
      ordered n child = appE (IR.CVar (T.XName n "native")) child
      samples =
        [var 1, appE (var 1) (var 2), lamE (name 1) (var 1), letE (name 1) (var 2) (var 3),
         letRecE [(name 1,var 2),(name 3,var 4)] (var 5),
         IR.CJoin IR.JoinPure (name 1) [] (var 2) (var 3),
         IR.CJoinRec IR.JoinPure [(name 1,[],var 2),(name 3,[],var 4)] (var 5),
         IR.CJump (name 1) [var 2,var 3,var 4],
         caseE (var 1) [IR.CoreAlt (T.XConstructorPattern "Box" []) (var 2),
                        IR.CoreAlt (T.XDefaultPattern T.Nothing) (var 3)]]
  forM_ samples $ \term -> do
    let (result,end) = numbered term
        expected = zipWith ordered [100..] (IR.subterms term)
    check "children consumes one name for each child" (100 + fromIntegral (length expected)) end
    check "children visits in source order" True (O.sameStableInput (IR.CJump (name 0) expected)
      (IR.CJump (name 0) (IR.subterms result)))
  -- Keep a simple full traversal as an oracle for the sparse projector.
  -- Include changed children on both sides and in discarded case arms.
  let slot n = IR.CoreAlt (T.XConstructorPattern "Box" [T.Just (name n)]) (var n)
      proj x = caseE x [slot 31]
      identity = lamE (name 32) (var 32)
      terms = [var 33, proj (var 40), proj (var 41), proj (proj (var 42)),
               IR.CCase (var 40) (T.Just (name 50)) IR.RepPtr [slot 51],
               caseE (var 40) [slot 52, IR.CoreAlt (T.XDefaultPattern T.Nothing) (proj (var 41))]]
      facts = IM.fromList [(40, O.SmallConstructor "Box" [identity]),
                           (41, O.CallableFields "Box" [T.Just identity]),
                           (42, O.CallableFields "Box" [T.Just (var 40)])]
      reference term = do
        node <- O.children reference term
        let selected = case node of
              IR.CCase (IR.CVar n) mb _ alts | T.Nothing <- IR.isSeqCore node ->
                case IM.lookup (O.nameId n) facts of
                  T.Just (O.SmallConstructor c args) -> O.selectConstructorWithMb mb c args alts
                  T.Just (O.CallableFields c slots) | T.Nothing <- mb ->
                    case O.selectedField c slots alts of
                      T.Just field -> field
                      T.Nothing -> T.Nothing
                  _ -> T.Nothing
              _ -> T.Nothing
        case selected of
          T.Just field -> O.copyInt IM.empty field
          T.Nothing -> O.freshPure node
  forM_ [(a,b) | a <- terms, b <- terms] $ \(a,b) ->
    forM_ [appE a b, lamE (name 1) a, letE (name 1) a b, letRecE [(name 1,a)] b,
           IR.CJoin IR.JoinPure (name 2) [] a b, IR.CJoinRec IR.JoinPure [(name 2,[],a)] b,
           IR.CJump (name 2) [a,b], caseE a [IR.CoreAlt (T.XDefaultPattern T.Nothing) b]] $ \term -> do
      let (expected, seed) = O.runFresh (reference term) 1000
          (actual, end) = O.runFresh (O.projectDeclarationSpineInt facts term) 1000
      check "projection preserves the order of fresh names" seed end
      check "projection preserves the projected term and binder identities" True (O.sameStableInput expected actual)
  ownedWrapperChecks
  let lazyEnv = IM.singleton 1 (error "copy forced the replacement")
      (_, trackedSeed, _) = O.copyIntTracked True IS.empty lazyEnv 42 IM.empty (var 1)
      (_, plainSeed) = O.runFresh (O.copyInt lazyEnv (var 1)) 42
      (freeCopy, _, _) = O.copyIntTracked False IS.empty lazyEnv 42 IM.empty (var 2)
  check "plain copy preserves a lazy substitution payload" 42 plainSeed
  check "tracked copy preserves a lazy substitution payload" 42 trackedSeed
  check "unbound variables retain their original name" True (O.sameStableInput (var 2) freeCopy)
  let scoped =
        letE (name 1) (var 1) $
        letRecE [(name 2, lamE (name 3) (appE (var 2) (var 3)))] $
        IR.CJoin IR.JoinPure (name 4) [(IR.RepPtr, name 5)] (appE (var 2) (var 5)) $
        IR.CJoinRec IR.JoinPure
          [(name 6, [(IR.RepPtr, name 7)], IR.CJump (name 4) [var 7])] $
        IR.CCase (var 1) (T.Just (name 8)) IR.RepPtr
          [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just (name 1)]) (IR.CJump (name 6) [var 1]),
           IR.CoreAlt (T.XDefaultPattern T.Nothing) (IR.CJump (name 4) [var 8])]
      env = IM.singleton 1 (intLit 71)
      (copied, end) = O.runFresh (O.copyInt env scoped) 800
      (trackedCopy, trackedEnd, _) = O.copyIntTracked True IS.empty env 800 IM.empty scoped
  check "plain copy consumes one identity per binder" 809 end
  check "plain copy preserves tracked identity order" trackedEnd end
  check "plain copy agrees with tracked copy across jumps and shadowing" True
    (O.sameStableInput copied trackedCopy)
  let arities = M.fromList H.v_compareString [("Wrap", T.Just 1), ("Pair", T.Just 2)]
      box x = appE (IR.CCon "Wrap") x
      pair x y = appE (appE (IR.CCon "Pair") x) y
      -- Constructor alias + projection + shadowing by identical nameId in inner let.
      projProgram =
        letE (name 1) (pair (intLit 10) (intLit 20)) $
        letE (name 2) (box (var 1)) $
        letE (name 3) (lamE (name 30) (box (var 30))) $
        letE (name 4) (appE (var 3) (intLit 7)) $
        caseE (var 2)
          [IR.CoreAlt (T.XConstructorPattern "Wrap" [T.Just (name 5)])
             (caseE (var 5)
                [IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just (name 6), T.Just (name 7)])
                   (letE (name 1) (intLit 99) (prim T.PAddInt [var 6, prim T.PAddInt [var 7, var 1]]))])]
      factsInt = O.collectConstructorFactsInt True arities IM.empty projProgram
      factsMap = M.fromList O.compareName [(name k, v) | (k, v) <- IM.toList factsInt]
      (projected, end1) = O.runFresh (O.projectDeclarationSpine factsMap projProgram) 100
      (projectedInt, end2) = O.runFresh (O.projectDeclarationSpineInt factsInt projProgram) 100
      (directProj, dEnd1) = O.runFresh (O.projectConstructors factsMap projProgram) 150
      (directProjInt, dEnd2) = O.runFresh (O.projectConstructorsInt factsInt projProgram) 150
      (owned1, oEnd1) = O.runFresh (O.ownedConstructorApplications M.empty projProgram) 200
      (owned2, oEnd2) = O.runFresh (O.ownedConstructorApplicationsInt IM.empty projProgram) 200
      (ident1, iEnd1) = O.runFresh (O.checkedIdentities M.empty projProgram) 300
      (ident2, iEnd2) = O.runFresh (O.checkedIdentitiesInt IM.empty projProgram) 300
      optimized = O.optimizeChecked projProgram
      expectedFolded = prim T.PAddInt [intLit 10, prim T.PAddInt [intLit 20, intLit 99]]
  check "collectConstructorFactsInt discovers both Pair and Wrap facts" 2 (IM.size factsInt)
  check "projectDeclarationSpine Map wrapper matches IntMap core (seed)" end1 end2
  check "projectDeclarationSpine Map wrapper matches IntMap core (term)" True (O.sameStableInput projected projectedInt)
  check "projectConstructors Map wrapper matches IntMap core (seed)" dEnd1 dEnd2
  check "projectConstructors Map wrapper matches IntMap core (term)" True (O.sameStableInput directProj directProjInt)
  check "ownedConstructorApplications Map wrapper matches IntMap core (seed)" oEnd1 oEnd2
  check "ownedConstructorApplications Map wrapper matches IntMap core (term)" True (O.sameStableInput owned1 owned2)
  check "checkedIdentities Map wrapper matches IntMap core (seed)" iEnd1 iEnd2
  check "checkedIdentities Map wrapper matches IntMap core (term)" True (O.sameStableInput ident1 ident2)
  check "hasConstructorProjection detects projected constructor case" True (O.hasConstructorProjection factsMap projProgram)
  check "optimizeChecked eliminates projected Wrap/Pair cases without clobbering shadowed inner binder" True
    (X.equalErased expectedFolded optimized)
  check "stableDeclarationIterations eliminates projected Wrap/Pair cases" True
    (X.equalErased expectedFolded
      (fst (O.runFresh (O.stableDeclarationIterations arities 4 IM.empty projProgram) 400)))
  -- Losing the set of recognized constructor roles at a recursive group
  -- must preserve the plain identity pass, including its exact fresh supply.
  let aliasPrefix tailTerm =
        foldr (\i rest ->
            if i `mod` 7 == 0
              then letRecE [(name i, lamE (name (100 + i)) (appE (var (i-1)) (var i)))] rest
              else letE (name i) (var (i-1)) rest)
          tailTerm [1..75]
      aliasBody = IR.CLet (name 79) IR.RepDouble (dblLit 4) $
        letE (name 80) (var 75) $
        IR.CCase (var 80) (T.Just (name 81)) IR.RepPtr
          [IR.CoreAlt (T.XConstructorPattern "Wrap" [T.Just (name 13)])
            (prim T.PAddInt [var 13, var 13])]
  forM_ [("nested", aliasBody), ("return", var 75), ("unrelated", var 78)] $ \(label, tailTerm) ->
    forM_ [20, 1000] $ \start -> do
      let term = aliasPrefix tailTerm
          (plain, plainEnd) = O.runFresh (O.identitiesWith O.reduceCheckedIdentity term) start
          (batched, batchedEnd) = O.runFresh (O.constructorIdentitiesInt IM.empty term) start
      check ("empty role aliases seed " ++ label) plainEnd batchedEnd
      check ("empty role aliases term " ++ label) True (O.sameStableInput plain batched)
  -- Deep declaration spine strictness regression (prevents thunk-chain stack/mark-stack blowup on native emlf).
  let deepN = 2000 :: H.Int
      deepSpine =
        foldr
          (\i rest ->
             letE (name i)
               (if i == 1 then pair (intLit 1) (intLit 2)
                else if i `mod` 10 == 0 then box (var (i - 1))
                else prim T.PAddInt [var (i - 1), intLit 1])
               rest)
          (var deepN)
          [1 .. deepN]
      deepFacts = O.collectConstructorFactsInt True arities IM.empty deepSpine
      deepSpecs = O.collectSpecializationDefinitions IM.empty deepSpine
      deepFree = O.freeIds IS.empty IS.empty deepSpine
      (deepLiveTerm, deepLiveIds) = O.liveDeclarationSpineIds deepSpine
      deepChecked = O.optimizeChecked (letE (name 1) (intLit 40) (letE (name 2) (intLit 2) (prim T.PAddInt [var 1, var 2])))
      deepRecSpine =
        foldr
          (\i rest ->
             letRecE
               [(name i, prim T.PAddInt [if i == 1 then var 9001 else var (i - 1), var 9002])]
               rest)
          (var 1000)
          [1 .. 1000 :: H.Int]
      deepRecFree = O.freeIds IS.empty IS.empty deepRecSpine
      deepMaterializeFrames =
        map
          (\i ->
             O.FrameLet
               (name i)
               IR.RepPtr
               (O.indexUses
                  (if i == 1
                     then prim T.PAddInt [var 9001, var 9002]
                     else prim T.PAddInt [var (i - 1), if i `mod` 2 == 0 then var 9003 else var 9002])))
          [1 .. deepN]
      deepMaterializeSpine =
        case O.beginSpine (O.indexUses (prim T.PAddInt [var deepN, var 9001])) of
          O.CheckedSpine base _ reps stats legacy tailSt ->
            O.CheckedSpine base deepMaterializeFrames reps stats legacy tailSt
      deepMaterialized = O.materializeSpine deepMaterializeSpine
      deepMaterializedCounts = O.countIndex deepMaterialized
      deepCheckedMatProgram =
        letE
          (name 9000)
          (lamE (name 9010) (prim T.PAddInt [var 9010, var 9001]))
          (foldr
             (\i rest ->
                letE (name i)
                  (if i == 1 then appE (var 9000) (var 9002)
                   else if i == deepN then appE (var 9000) (prim T.PAddInt [var (i - 1), var 9003])
                   else prim T.PAddInt [var (i - 1), intLit 1])
                  rest)
             (var deepN)
             [1 .. deepN])
      deepCheckedMat = O.optimizeChecked deepCheckedMatProgram
      deepCheckedMatFree = O.freeIds IS.empty IS.empty deepCheckedMat
  check "deep spine collectConstructorFactsInt finds all boxed facts" 201 (IM.size deepFacts)
  check "deep spine collectSpecializationDefinitions indexes every let" deepN (IM.size deepSpecs)
  check "deep spine freeIds finds no free names on closed spine" True (IS.null deepFree)
  check "deep CLetRec spine freeIds preserves external free ids" True
    (IS.size deepRecFree == 2 && IS.member 9001 deepRecFree && IS.member 9002 deepRecFree)
  check "deep spine liveDeclarationSpineIds keeps closed spine live" True (IS.null deepLiveIds && O.sameStableInput deepSpine deepLiveTerm)
  check "checked spine folds atomic lets with forced exactUses" True
    (X.equalErased (prim T.PAddInt [intLit 40, intLit 2]) deepChecked)
  check "deep materializeSpine forces non-empty countIndex across all frames" True
    (IM.size deepMaterializedCounts == 3
       && IM.member 9001 deepMaterializedCounts
       && IM.member 9002 deepMaterializedCounts
       && IM.member 9003 deepMaterializedCounts)
  check "optimizeChecked materializes deep shared-lambda spine with non-empty free counts" True
    (IS.size deepCheckedMatFree == 3
       && IS.member 9001 deepCheckedMatFree
       && IS.member 9002 deepCheckedMatFree
       && IS.member 9003 deepCheckedMatFree)
  let curriedN = 64
      curriedLam = foldr (\i body -> lamE (name (1000 + i)) body)
                         (prim T.PAddInt [var (1000 + 1), var (1000 + curriedN)])
                         [1 .. curriedN]
      curriedApp = IR.mkApp curriedLam [intLit i | i <- [1 .. curriedN]]
      ((curriedRes, _, curriedConv), _) =
        O.runFresh (O.stableDeclarationIterationsCached M.empty 6 IM.empty curriedApp) 5000
      nestedLetRhs = foldr (\i body ->
                             letE (name (2000 + i))
                               (if i == 1 then prim T.PAddInt [var 2000, intLit 1]
                                else prim T.PAddInt [var (2000 + i - 1), intLit 1])
                               body)
                           (prim T.PAddInt [var (2000 + curriedN), intLit 1])
                           [1 .. curriedN]
      nestedLetProg = letE (name 2999) nestedLetRhs (prim T.PAddInt [var 2999, var 2999])
      ((nestedRes, _, nestedConv), _) =
        O.runFresh (O.stableDeclarationIterationsCached M.empty 4 IM.empty nestedLetProg) 6000
      topLetCount t = case t of { IR.CLet _ _ _ rest -> 1 + topLetCount rest; _ -> 0 :: H.Int }
      recAddApplied = O.useTerm (O.applyCheckedApp
        (O.useRec [(name 3001, O.indexUses (intLit 7))]
          (O.indexUses (appE (IR.CPrim T.PAddInt) (prim T.PMulInt [var 3002, intLit 2]))))
        (O.indexUses (var 3002)))
      captureBlocked = O.useTerm (O.applyCheckedApp
        (O.useLet (name 4001) (O.indexUses (intLit 1))
          (O.indexUses (lamE (name 4002) (prim T.PAddInt [var 4001, var 4002]))))
        (O.indexUses (var 4001)))
  check "64-arg curried beta application converges within 6 iterations" True
    (curriedConv && X.equalErased (prim T.PAddInt [intLit 1, intLit curriedN]) curriedRes)
  check "64-deep nested UseLet RHS floats all bindings and converges within 4 iterations" True
    (nestedConv && topLetCount nestedRes == curriedN + 1)
  check "applyCheckedApp preserves combineIntSummands through UseRec" True
    (case recAddApplied of
       IR.CLetRec [_] (IR.CApp (IR.CApp (IR.CPrim T.PMulInt) (IR.CVar v)) (IR.CInt 3)) ->
         O.nameId v == 3002
       _ -> False)
  check "applyCheckedApp refuses capture when let binder is free in argument" True
    (case captureBlocked of
       IR.CApp (IR.CLet _ _ _ _) (IR.CVar v) -> O.nameId v == 4001
       _ -> False)

buildHelperChecks :: IO ()
buildHelperChecks = do
  let toMaybe T.Nothing = Nothing
      toMaybe (T.Just x) = Just x
      validIds :: [(String, H.Int)]
      validIds = [("0", 0), ("42", 42), ("-1", -1), ("-7", -7),
                  (show (maxBound :: H.Int), maxBound),
                  (show (minBound :: H.Int), minBound)]
      invalidIds = ["", "-", "-0", "01", "-01", "+1", "12a", "abc",
                    "9223372036854775808", "-9223372036854775809",
                    "18446744073709551616", "99999999999999999999999"]
  forM_ validIds $ \(s, expected) ->
    check ("parseIdentity valid " ++ s) (Just expected) (toMaybe (B.parseIdentity (H.literal s)))
  forM_ invalidIds $ \s ->
    check ("parseIdentity invalid " ++ s) Nothing (toMaybe (B.parseIdentity (H.literal s)))
  let collectors = S.fromList O.compareName [name 42, name (-7), name (minBound :: H.Int)]
      emptyC = S.empty
  check "isCollectingWorker empty collectors" False (B.isCollectingWorker emptyC "@mlf.numeric.42")
  check "isCollectingWorker exact id" True (B.isCollectingWorker collectors "@mlf.numeric.42")
  check "isCollectingWorker suffixed worker" True (B.isCollectingWorker collectors "@mlf.numeric.42.loop")
  check "isCollectingWorker negative id" True (B.isCollectingWorker collectors "@mlf.numeric.-7.step")
  check "isCollectingWorker minBound id" True
    (B.isCollectingWorker collectors (H.literal ("@mlf.numeric." ++ show (minBound :: H.Int) ++ ".loop")))
  check "isCollectingWorker excludes numeric entry" False (B.isCollectingWorker collectors "@mlf.numeric.entry.42")
  check "isCollectingWorker excludes non-numeric worker" False (B.isCollectingWorker collectors "@mlf.worker.42")
  check "isCollectingWorker rejects non-member id" False (B.isCollectingWorker collectors "@mlf.numeric.99")
  check "isCollectingWorker rejects leading zero" False (B.isCollectingWorker collectors "@mlf.numeric.042")
  check "isCollectingWorker rejects non-integer" False (B.isCollectingWorker collectors "@mlf.numeric.abc")
  let hexDigit d = "0123456789abcdef" !! fromIntegral d
      refHex n = ['\\', hexDigit (n `div` 16), hexDigit (n `mod` 16)]
  forM_ [0..255 :: H.Int] $ \b ->
    check ("hexByte " ++ show b) (refHex b) (H.unpack (B.hexByte b))
  let encode s = case B.encodeStringHex (H.literal s) 0 (fromIntegral (length s)) 0 [] of
        T.Left why -> Left (H.unpack why)
        T.Right (len, chunks) -> Right (len, concatMap H.unpack chunks)
  check "encodeStringHex empty" (Right (0, "\\00\", align 1")) (encode "")
  check "encodeStringHex ASCII + NUL" (Right (3, "\\41\\00\\0a\\00\", align 1")) (encode "A\0\n")
  check "encodeStringHex 2-byte UTF-8" (Right (2, "\\c3\\a9\\00\", align 1")) (encode "\x00e9")
  check "encodeStringHex 3-byte UTF-8" (Right (3, "\\e4\\b8\\ad\\00\", align 1")) (encode "\x4e2d")
  check "encodeStringHex 4-byte UTF-8" (Right (4, "\\f0\\9f\\98\\80\\00\", align 1")) (encode "\x1f600")
  case Codegen.generate M.empty (strLit (H.literal "A\x00e9\x4e2d\x1f600")) of
    T.Left why -> fail (H.unpack why)
    T.Right (_, chunks) ->
      let ir = unlines (map H.unpack chunks) in
      check "stringConstant emits exact UTF-8 hex array" True
        ("= private unnamed_addr constant [11 x i8] c\"\\41\\c3\\a9\\e4\\b8\\ad\\f0\\9f\\98\\80\\00\", align 1" `isInfixOf` ir)

cprResultChecks :: IO ()
cprResultChecks = do
  let cs =
        M.fromList
          H.v_compareString
          [ ("Nothing", (0, 0)),
            ("Just", (1, 1)),
            ("Left", (2, 1)),
            ("Right", (3, 1)),
            ("Pair", (4, 2)),
            ("Triple", (5, 3)),
            ("Box", (6, 1))
          ]
      gen term = case Codegen.generate cs term of
        T.Left why -> fail ("cprResultChecks codegen failed: " ++ H.unpack why)
        T.Right (_, chunks) -> pure (unlines (map H.unpack chunks))
      functionBlock headerPrefix ir =
        case find (headerPrefix `isPrefixOf`) (lines ir) of
          Nothing -> Nothing
          Just hdr ->
            let rest = drop 1 (dropWhile (/= hdr) (lines ir))
             in Just (unlines (hdr : takeWhile (/= "}") rest))
      -- 1. FunctionPolicy: @mlf.result.* always gets " noinline" and never "optnone" (both small and large).
      smallFacts = Policy.instruction (Policy.empty "@mlf.result.42")
      largeFacts = iterate Policy.instruction (Policy.empty "@mlf.result.42") !! 120
  check "FunctionPolicy small @mlf.result.* gets noinline without optnone"
    " noinline"
    (H.unpack (Policy.attributes True False False "@mlf.result.42" smallFacts))
  check "FunctionPolicy large @mlf.result.* gets noinline without optnone"
    " noinline"
    (H.unpack (Policy.attributes True False False "@mlf.result.42" largeFacts))
  -- 2. 0+1 Maybe via CLet tmp (f x) (CCase (CVar tmp) alts) with dead tmp.
  let maybeWorker =
        lamE (name 11)
          (prim T.PIfThenElse
            [ prim T.PEqInt [var 11, intLit 0],
              IR.CCon "Nothing",
              appE (IR.CCon "Just") (prim T.PAddInt [var 11, intLit 1])
            ])
      letDeadMaybe =
        letE (name 10) maybeWorker
          (lamE (name 12)
            (letE (name 13) (appE (var 10) (var 12))
              (caseE (var 13)
                [ IR.CoreAlt (T.XConstructorPattern "Nothing" []) (intLit 0),
                  IR.CoreAlt (T.XConstructorPattern "Just" [T.Just (name 14)]) (var 14)
                ])))
  irLetDeadMaybe <- gen letDeadMaybe
  check "0+1 CLet+CCase dead tmp emits { i64, ptr } @mlf.result.10" True
    ("define private { i64, ptr } @mlf.result.10(" `isInfixOf` irLetDeadMaybe)
  check "0+1 CLet+CCase dead tmp invokes @mlf.result.10" True
    ("call { i64, ptr } @mlf.result.10(" `isInfixOf` irLetDeadMaybe)
  case functionBlock "define private { i64, ptr } @mlf.result.10(" irLetDeadMaybe of
    Nothing -> fail "missing @mlf.result.10 definition"
    Just body -> do
      check "@mlf.result.10 carries noinline" True (" noinline {" `isInfixOf` body)
      check "@mlf.result.10 omits optnone" False ("optnone" `isInfixOf` body)
      check "@mlf.result.10 avoids boxed @mlf.construct.1" False ("@mlf.construct.1(" `isInfixOf` body)
  -- 3. Live tmp in CLet+CCase rejects CPR; shadowed tmp in pattern accepts CPR.
  let letLiveMaybe =
        letE (name 10) maybeWorker
          (lamE (name 12)
            (letE (name 13) (appE (var 10) (var 12))
              (caseE (var 13)
                [ IR.CoreAlt (T.XConstructorPattern "Nothing" []) (var 13),
                  IR.CoreAlt (T.XConstructorPattern "Just" [T.Just (name 14)]) (var 14)
                ])))
      letShadowedMaybe =
        letE (name 10) maybeWorker
          (lamE (name 12)
            (letE (name 13) (appE (var 10) (var 12))
              (caseE (var 13)
                [ IR.CoreAlt (T.XConstructorPattern "Nothing" []) (intLit 0),
                  IR.CoreAlt (T.XConstructorPattern "Just" [T.Just (name 13)]) (var 13)
                ])))
  irLetLive <- gen letLiveMaybe
  irLetShadowed <- gen letShadowedMaybe
  check "CLet+CCase rejects live tmp binder" False ("@mlf.result.10(" `isInfixOf` irLetLive)
  check "CLet+CCase accepts shadowed tmp binder" True ("call { i64, ptr } @mlf.result.10(" `isInfixOf` irLetShadowed)
  -- 4. Single-branch XDefaultPattern never triggers CPR.
  let singleDefaultDirect =
        letE (name 10) maybeWorker
          (lamE (name 12)
            (caseE (appE (var 10) (var 12))
              [IR.CoreAlt (T.XDefaultPattern T.Nothing) (intLit 7)]))
      singleDefaultLet =
        letE (name 10) maybeWorker
          (lamE (name 12)
            (letE (name 13) (appE (var 10) (var 12))
              (caseE (var 13)
                [IR.CoreAlt (T.XDefaultPattern (T.Just (name 14))) (intLit 7)])))
  irSingleDefDir <- gen singleDefaultDirect
  irSingleDefLet <- gen singleDefaultLet
  check "single-branch XDefaultPattern direct case rejects CPR" False ("@mlf.result.10(" `isInfixOf` irSingleDefDir)
  check "single-branch XDefaultPattern CLet+CCase rejects CPR" False ("@mlf.result.10(" `isInfixOf` irSingleDefLet)
  -- 5. 1+1 Either with 2-branch XDefaultPattern (Just v): dead v accepts, live v rejects.
  let eitherWorker =
        lamE (name 21)
          (prim T.PIfThenElse
            [ prim T.PEqInt [var 21, intLit 0],
              appE (IR.CCon "Left") (intLit 9),
              appE (IR.CCon "Right") (prim T.PAddInt [var 21, intLit 1])
            ])
      eitherDeadDef =
        letE (name 20) eitherWorker
          (lamE (name 22)
            (letE (name 23) (appE (var 20) (var 22))
              (caseE (var 23)
                [ IR.CoreAlt (T.XConstructorPattern "Right" [T.Just (name 24)]) (var 24),
                  IR.CoreAlt (T.XDefaultPattern (T.Just (name 25))) (intLit 0)
                ])))
      eitherLiveDef =
        letE (name 20) eitherWorker
          (lamE (name 22)
            (letE (name 23) (appE (var 20) (var 22))
              (caseE (var 23)
                [ IR.CoreAlt (T.XConstructorPattern "Right" [T.Just (name 24)]) (var 24),
                  IR.CoreAlt (T.XDefaultPattern (T.Just (name 25))) (var 25)
                ])))
  irEitherDeadDef <- gen eitherDeadDef
  irEitherLiveDef <- gen eitherLiveDef
  check "1+1 Either dead XDefaultPattern (Just v) triggers CPR" True
    ("call { i64, ptr } @mlf.result.20(" `isInfixOf` irEitherDeadDef)
  check "1+1 Either live XDefaultPattern (Just v) rejects CPR" False
    ("@mlf.result.20(" `isInfixOf` irEitherLiveDef)
  -- 6. Prod2 ({ ptr, ptr }) via CLet+CCase + lazy thunk packing (no eager force/construct.2).
  let pairWorker =
        lamE (name 31)
          (appE
            (appE (IR.CCon "Pair") (prim T.PAddInt [var 31, intLit 1]))
            (prim T.PAddInt [var 31, intLit 2]))
      letPair =
        letE (name 30) pairWorker
          (lamE (name 32)
            (letE (name 33) (appE (var 30) (var 32))
              (caseE (var 33)
                [IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just (name 34), T.Just (name 35)]) (var 35)])))
  irPair <- gen letPair
  check "Prod2 emits { ptr, ptr } @mlf.result.30" True
    ("define private { ptr, ptr } @mlf.result.30(" `isInfixOf` irPair)
  check "Prod2 invokes call { ptr, ptr } @mlf.result.30" True
    ("call { ptr, ptr } @mlf.result.30(" `isInfixOf` irPair)
  case functionBlock "define private { ptr, ptr } @mlf.result.30(" irPair of
    Nothing -> fail "missing @mlf.result.30 definition"
    Just body -> do
      check "Prod2 @mlf.result.30 carries noinline" True (" noinline {" `isInfixOf` body)
      check "Prod2 @mlf.result.30 omits optnone" False ("optnone" `isInfixOf` body)
      check "Prod2 avoids @mlf.construct.2" False ("@mlf.construct.2(" `isInfixOf` body)
      check "Prod2 packs fields lazily via thunk (never forces inside worker)" False ("@mlf.force" `isInfixOf` body)
  -- 7. Strict ReturnLowering mutual exclusion (0+2, 1+2, prod3 all rejected by WorkerWrapper).
  let mixed02 =
        letE (name 40)
          (lamE (name 41)
            (prim T.PIfThenElse
              [ prim T.PEqInt [var 41, intLit 0],
                IR.CCon "Nothing",
                appE (appE (IR.CCon "Pair") (var 41)) (intLit 1)
              ]))
          (lamE (name 42)
            (caseE (appE (var 40) (var 42))
              [ IR.CoreAlt (T.XConstructorPattern "Nothing" []) (intLit 0),
                IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just (name 43), T.Just (name 44)]) (var 43)
              ]))
      mixed12 =
        letE (name 45)
          (lamE (name 46)
            (prim T.PIfThenElse
              [ prim T.PEqInt [var 46, intLit 0],
                appE (IR.CCon "Just") (var 46),
                appE (appE (IR.CCon "Pair") (var 46)) (intLit 1)
              ]))
          (lamE (name 47)
            (caseE (appE (var 45) (var 47))
              [ IR.CoreAlt (T.XConstructorPattern "Just" [T.Just (name 48)]) (var 48),
                IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just (name 49), T.Just (name 50)]) (var 49)
              ]))
      prod3 =
        letE (name 51)
          (lamE (name 52)
            (appE (appE (appE (IR.CCon "Triple") (var 52)) (intLit 1)) (intLit 2)))
          (lamE (name 53)
            (caseE (appE (var 51) (var 53))
              [IR.CoreAlt (T.XConstructorPattern "Triple" [T.Just (name 54), T.Nothing, T.Nothing]) (var 54)]))
      hasCprPlan prog wid =
        let plan = WW.planWorkerWrapperWithFacts WW.emptyCodegenFacts cs M.empty IM.empty
                     IS.empty IS.empty IS.empty IS.empty (A.analyze prog) prog
         in case WW.lookupWorkerSpec plan wid of
              T.Just spec -> WW.hasCprReturn spec
              T.Nothing -> False
  check "ReturnLowering rejects 0+2 mixed sum/product" False (hasCprPlan mixed02 (name 40))
  check "ReturnLowering rejects 1+2 mixed sum/product" False (hasCprPlan mixed12 (name 45))
  check "ReturnLowering rejects prod3" False (hasCprPlan prod3 (name 51))
  -- 8. Nested mixed { i64, ptr } inside { ptr, ptr } CPR chaining.
  let nestedMixed =
        letE (name 60) maybeWorker
          (letE (name 61)
            (lamE (name 62)
              (letE (name 63) (appE (var 60) (var 62))
                (caseE (var 63)
                  [ IR.CoreAlt (T.XConstructorPattern "Nothing" [])
                      (appE (appE (IR.CCon "Pair") (intLit 0)) (intLit 0)),
                    IR.CoreAlt (T.XConstructorPattern "Just" [T.Just (name 64)])
                      (appE (appE (IR.CCon "Pair") (var 64)) (intLit 1))
                  ])))
            (lamE (name 65)
              (caseE (appE (var 61) (var 65))
                [IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just (name 66), T.Just (name 67)]) (var 66)])))
  irNested <- gen nestedMixed
  case functionBlock "define private { ptr, ptr } @mlf.result.61(" irNested of
    Nothing -> fail "missing nested { ptr, ptr } @mlf.result.61"
    Just body ->
      check "nested { ptr, ptr } worker directly calls { i64, ptr } @mlf.result.60" True
        ("call { i64, ptr } @mlf.result.60(" `isInfixOf` body)
  -- 9. Exact-signature musttail vs mismatched-arity tail call in finishResult.
  let tailArityProgram =
        letRecE
          [ ( name 70,
              lamE (name 71)
                (lamE (name 72)
                  (prim T.PIfThenElse
                    [ prim T.PEqInt [var 71, intLit 0],
                      appE (appE (IR.CCon "Pair") (var 72)) (intLit 0),
                      appE (appE (var 70) (prim T.PSubInt [var 71, intLit 1])) (prim T.PAddInt [var 72, intLit 1])
                    ]))
            ),
            ( name 73,
              lamE (name 74)
                (appE (appE (var 70) (var 74)) (intLit 0))
            )
          ]
          (lamE (name 75)
            (caseE (appE (var 73) (var 75))
              [IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just (name 76), T.Just (name 77)]) (var 76)]))
  irTailArity <- gen tailArityProgram
  case functionBlock "define private { ptr, ptr } @mlf.result.70(" irTailArity of
    Nothing -> fail "missing recursive { ptr, ptr } @mlf.result.70"
    Just body ->
      check "same-arity recursive CPR worker emits musttail call { ptr, ptr }" True
        ("musttail call { ptr, ptr } @mlf.result.70(" `isInfixOf` body)
  case functionBlock "define private { ptr, ptr } @mlf.result.73(" irTailArity of
    Nothing -> fail "missing 1-arg wrapper { ptr, ptr } @mlf.result.73"
    Just body -> do
      check "mismatched-arity CPR tail call emits tail call (not musttail)" True
        ("tail call { ptr, ptr } @mlf.result.70(" `isInfixOf` body)
      check "mismatched-arity CPR tail call never emits illegal musttail" False
        ("musttail call { ptr, ptr } @mlf.result.70(" `isInfixOf` body)
  -- 10. ABI v9 direct crate export stays boxed under @_w_0 (Iron Law 1), while
  --     private CPR helper inside finishTransfer invokes @mlf.result.89 and preserves musttail.
  let directExportAndLoop =
        letE (name 80) maybeWorker
          (letE (name 89) maybeWorker
            (letRecE
              [ ( name 81,
                  lamE (name 82)
                    (letE (name 83) (appE (var 89) (var 82))
                      (caseE (var 83)
                        [ IR.CoreAlt (T.XConstructorPattern "Nothing" []) (intLit 0),
                          IR.CoreAlt (T.XConstructorPattern "Just" [T.Just (name 84)])
                            (appE (var 81) (prim T.PSubInt [var 84, intLit 2]))
                        ]))
                )
              ]
              (lamE (name 85) (appE (var 81) (var 85)))))
  case Codegen.generateWorkerProgramWithDirect B.NoStaticBindings "mlf_crate_cpr" [(0, name 80)] False (\_ -> M.empty) True S.empty cs M.empty directExportAndLoop of
    T.Left why -> fail ("direct export CPR codegen failed: " ++ H.unpack why)
    T.Right (_, chunks, _, _) ->
      let ir = unlines (map H.unpack chunks)
       in do
            case functionBlock "define dso_local ptr @mlf_crate_cpr_w_0(" ir of
              Nothing -> fail "missing direct crate export @mlf_crate_cpr_w_0"
              Just body -> do
                check "direct export emits worker directly under @_w_0 with sideeffect" True
                  ("call void @llvm.sideeffect()" `isInfixOf` body)
                check "direct export eliminates redundant private @mlf.worker.80 trampoline" False
                  ("define private ptr @mlf.worker.80(" `isInfixOf` ir ||
                   "musttail call ptr @mlf.worker.80(" `isInfixOf` body)
                check "direct export respects Iron Law 1 (no @mlf.result.80)" False
                  ("@mlf.result.80(" `isInfixOf` ir)
            case functionBlock "define private ptr @mlf.worker.81(" ir of
              Nothing -> fail "missing ordinary recursive worker @mlf.worker.81"
              Just body -> do
                check "finishResultCase inside finishTransfer invokes @mlf.result.89" True
                  ("call { i64, ptr } @mlf.result.89(" `isInfixOf` body)
                check "finishResultCase inside finishTransfer preserves musttail to @mlf.worker.81" True
                  ("musttail call ptr @mlf.worker.81(" `isInfixOf` body)
  -- 11. Scrutinee-side wrapper peeling (single-ctor Box + CLet + PSeq + CLetRec) in both tail and non-tail positions.
  let scrutineeWrappedProgram =
        letE (name 90) maybeWorker
          (letE (name 91) (lamE (name 92) (prim T.PAddInt [var 92, intLit 1]))
            (lamE (name 93)
              (prim T.PAddInt
                [ caseE
                    (caseE (appE (IR.CCon "Box") (var 93))
                      [ IR.CoreAlt (T.XConstructorPattern "Box" [T.Just (name 94)])
                          (letE (name 95) (appE (var 91) (var 94))
                            (prim T.PSeq [var 95, appE (var 90) (var 95)]))
                      ])
                    [ IR.CoreAlt (T.XConstructorPattern "Nothing" []) (intLit 0),
                      IR.CoreAlt (T.XConstructorPattern "Just" [T.Just (name 96)]) (var 96)
                    ],
                  intLit 7
                ])))
  irScrutWrap <- gen scrutineeWrappedProgram
  check "scrutinee-side Box+CLet+PSeq wrapper peeling emits @mlf.result.90" True
    ("define private { i64, ptr } @mlf.result.90(" `isInfixOf` irScrutWrap)
  check "scrutinee-side non-tail wrapper peeling invokes @mlf.result.90" True
    ("call { i64, ptr } @mlf.result.90(" `isInfixOf` irScrutWrap)
  -- 12. Scrutinee-side capture guard: CLet binder free in outerAlts must NOT be peeled.
  let outerAltsUsingX =
        [ IR.CoreAlt (T.XConstructorPattern "Nothing" []) (var 97),
          IR.CoreAlt (T.XConstructorPattern "Just" [T.Just (name 98)]) (var 98)
        ]
      capturingScrutinee = letE (name 97) (intLit 1) (appE (var 90) (var 97))
      (peeledCaptureFrames, _) = Codegen.unwrapCprScrutinee outerAltsUsingX capturingScrutinee
  check "unwrapCprScrutinee refuses to peel binder free in outer alternatives" True
    (null peeledCaptureFrames)
  -- 13. Consumer-side sinking (Red Line #1): sink invokeResult down through PSeq + Box (with shadowing!) + lazy CLet; never hoist.
  let sinkProgram =
        letE (name 100) maybeWorker
          (letE (name 101) (lamE (name 102) (prim T.PAddInt [var 102, intLit 3]))
            (lamE (name 103)
              (letE (name 104) (appE (var 100) (var 103))
                (prim T.PSeq
                  [ appE (var 101) (var 103),
                    caseE (appE (IR.CCon "Box") (intLit 99))
                      [ IR.CoreAlt (T.XConstructorPattern "Box" [T.Just (name 103)])
                          (letE (name 105) (prim T.PAddInt [var 103, intLit 1])
                            (caseE (var 104)
                              [ IR.CoreAlt (T.XConstructorPattern "Nothing" []) (var 105),
                                IR.CoreAlt (T.XConstructorPattern "Just" [T.Just (name 106)])
                                  (prim T.PAddInt [var 103, var 106])
                              ]))
                      ]
                  ]))))
  irSink <- gen sinkProgram
  check "consumer-side sinking emits @mlf.result.100" True
    ("define private { i64, ptr } @mlf.result.100(" `isInfixOf` irSink)
  let sinkLines = lines irSink
      idxOf needle = findIndex (needle `isInfixOf`) sinkLines
      firstSideIdx = idxOf "call ptr @mlf.worker.101("
      firstResIdx = idxOf "call { i64, ptr } @mlf.result.100("
  check "consumer-side sinking evaluates PSeq side-step strictly BEFORE invokeResult (never hoisted)" True
    (case (firstSideIdx, firstResIdx) of
      (Just sIdx, Just rIdx) -> sIdx < rIdx
      _ -> False)
  -- 14. Consumer-side rejection guards: free use in spine, shadowing, lambda, and multi-branch case all reject.
  let simpleAlts =
        [ IR.CoreAlt (T.XConstructorPattern "Nothing" []) (intLit 0),
          IR.CoreAlt (T.XConstructorPattern "Just" [T.Just (name 110)]) (var 110)
        ]
      rejFreeInLet = letE (name 111) (prim T.PAddInt [var 112, intLit 1]) (caseE (var 112) simpleAlts)
      rejFreeInSeq = prim T.PSeq [var 112, caseE (var 112) simpleAlts]
      rejShadowed = letE (name 112) (intLit 5) (caseE (var 112) simpleAlts)
      rejLambda = lamE (name 113) (caseE (var 112) simpleAlts)
      rejMultiCase =
        caseE (var 114)
          [ IR.CoreAlt (T.XConstructorPattern "Nothing" []) (caseE (var 112) simpleAlts),
            IR.CoreAlt (T.XConstructorPattern "Just" [T.Nothing]) (intLit 0)
          ]
  check "unwrapCprConsumerCase rejects binder free in intermediate CLet RHS" True
    (case Codegen.unwrapCprConsumerCase (name 112) rejFreeInLet of { T.Nothing -> True; T.Just _ -> False })
  check "unwrapCprConsumerCase rejects binder free in intermediate PSeq first" True
    (case Codegen.unwrapCprConsumerCase (name 112) rejFreeInSeq of { T.Nothing -> True; T.Just _ -> False })
  check "unwrapCprConsumerCase rejects binder shadowed in intermediate CLet" True
    (case Codegen.unwrapCprConsumerCase (name 112) rejShadowed of { T.Nothing -> True; T.Just _ -> False })
  check "unwrapCprConsumerCase rejects crossing CLam" True
    (case Codegen.unwrapCprConsumerCase (name 112) rejLambda of { T.Nothing -> True; T.Just _ -> False })
  check "unwrapCprConsumerCase rejects crossing multi-branch CCase" True
    (case Codegen.unwrapCprConsumerCase (name 112) rejMultiCase of { T.Nothing -> True; T.Just _ -> False })
  -- 15. Production-side CLetRec (non-worker value binding) + PSeq fidelity (Red Line #2).
  let prodRecSeqWorker =
        lamE (name 120)
          (prim T.PIfThenElse
            [ prim T.PEqInt [var 120, intLit 0],
              IR.CCon "Nothing",
              prim T.PSeq
                [ appE (var 121) (var 120),
                  letRecE
                    [ (name 122, appE (IR.CCon "Box") (var 122)) ]
                    (appE (IR.CCon "Just") (var 122))
                ]
            ])
      prodRecSeqProg =
        letE (name 121) (lamE (name 123) (prim T.PAddInt [var 123, intLit 1]))
          (letE (name 124) prodRecSeqWorker
            (lamE (name 125)
              (caseE (appE (var 124) (var 125))
                [ IR.CoreAlt (T.XConstructorPattern "Nothing" []) (intLit 0),
                  IR.CoreAlt (T.XConstructorPattern "Just" [T.Just (name 126)]) (var 126)
                ])))
  irProdRecSeq <- gen prodRecSeqProg
  case functionBlock "define private { i64, ptr } @mlf.result.124(" irProdRecSeq of
    Nothing -> fail "missing production-side PSeq+CLetRec @mlf.result.124"
    Just body -> do
      check "production-side PSeq evaluates first operand in @mlf.result.124" True
        ("call ptr @mlf.worker.121(" `isInfixOf` body)
      check "production-side CLetRec emits hole/fill for non-worker binding in @mlf.result.124" True
        ("@mlf_hole" `isInfixOf` body && "@mlf_fill" `isInfixOf` body)
  -- 16. On-demand @mlf.result.* emission: zero-call worker emits zero dead @mlf.result.* definitions.
  let zeroCallProg = letE (name 130) maybeWorker (intLit 0)
  irZeroCall <- gen zeroCallProg
  check "zero-call worker emits no dead @mlf.result.*" False
    ("@mlf.result.130(" `isInfixOf` irZeroCall)

staticWhnfLookupChecks :: IO ()
staticWhnfLookupChecks = do
  let initial = B.Output 0 (B.emptyInstructions "") "entry" [] []
        (B.ConstructorLayout M.empty M.empty) (B.FunctionScope M.empty M.empty T.Nothing)
        S.empty M.empty S.empty S.empty S.empty M.empty True
        M.empty M.empty M.empty M.empty M.empty S.empty WW.emptyPlan M.empty
      imports = B.staticBindingsWithDirect (IM.singleton 2 "@global") (IM.singleton 3 ("@factory", 1))
        (IM.singleton 4 (B.DirectWorker "@worker" 1 [0])) IM.empty
      strings = IM.fromList [(1, "outer"), (-1, error "forced static string payload")]
      mixed = B.withStaticBindings (B.addStaticStrings strings imports) initial
      inner = B.withStaticBindings
        (B.addStaticStrings (IM.singleton 2 "inner") (B.staticBindingsFrom (IM.singleton 1 "@shadow") IM.empty))
        mixed
      lazyValue = B.CGBinding "%lazy" False
      scope = M.fromList O.compareName [(name 5, lazyValue), (name 6, B.CGBinding "%rhs" False)]
      binder = name 7
      ids = [-1, 1, 2, 3, 4, 5]
  forM_ [("empty", initial, []), ("mixed", mixed, [-1, 1]), ("nested", inner, [2])] $ \(label, state, expected) -> do
    let whnf = B.staticWhnf state
        ready = Codegen.readyNameBy (Codegen.isStaticString state) scope M.empty
        select f = filter (f . name) ids
    check (label ++ " static string identities") expected (select (Codegen.isStaticString state))
    check (label ++ " ready names") (select (Codegen.readyName whnf scope M.empty)) (select ready)
    check (label ++ " erased WHNF") expected (filter (Codegen.isProvenWhnfErased state scope M.empty . var) ids)
    check (label ++ " nursery exemptions") expected (filter (Codegen.isNurseryExemptErased state scope . var) ids)
    forM_ ids $ \i -> do
      let expr = prim T.PIfThenElse [boolLit True, var i, strLit ""]
      check (label ++ " total expression " ++ show i)
        (Codegen.readyTotal M.empty whnf scope M.empty expr) (Codegen.readyTotalBy M.empty ready expr)

  -- Compare the emitted let, including force order, with the IntSet API.
  let observeBuild :: B.Build (H.String, Bool) -> IO (String, Bool, [String])
      observeBuild action = case B.runBuild action mixed of
        T.Left err -> fail (H.unpack err)
        T.Right ((value, ready), out) -> pure (H.unpack value, ready, reverse (map H.unpack (B.instructions out)))
      emitLet pending body = Codegen.emitDemandedLet pending M.empty scope binder (var 6) body
        (\_ local _ -> Codegen.thunkWithReady local (IR.CVar binder))
      whnf = B.staticWhnf mixed
      reference names = case Codegen.demandForcePrefix whnf scope M.empty binder names of
        T.Nothing -> B.cgPure ("%rhs", Codegen.readyName whnf scope M.empty (name 6))
        T.Just prefix -> B.cgBind (Codegen.forcePrefixInScope scope prefix) $ \local ->
          B.cgBind (Codegen.evaluate local (var 6)) $ \value -> B.cgPure (value, True)
  forM_ [(1, True), (2, False)] $ \(i, expected) -> do
    (_, ready, _) <- observeBuild (Codegen.thunkWithReady scope (var i))
    check ("static string vs global slot " ++ show i) expected ready
  forM_ [-1, 1, 2, 3, 4] $ \i -> do
    let names = [name i, name 5, binder]
        pending = A.LetDemands (A.EntryDemand names True) T.Nothing
    expected <- observeBuild (reference names)
    emitted@(_, ready, instructions) <- observeBuild (emitLet (T.Just pending) (IR.CVar binder))
    check ("static prefix IR " ++ show i) expected emitted
    -- Only a string can be skipped here, allowing both %lazy and %rhs to be forced.
    check ("static prefix forces " ++ show i)
      (if i == 1 || i == (-1) then (True, 2) else (False, 0)) (ready, length instructions)

  -- The join parameter shares the outer string's ID. Its demand belongs
  -- to the jump argument, so the let must force its RHS.
  let joinBody = IR.CJoin IR.JoinPure (name 8) [(IR.RepPtr, name 1)] (var 1)
        (IR.CJump (name 8) [IR.CVar binder])
  expectedJoin <- observeBuild (reference [binder])
  emittedJoin <- observeBuild (emitLet T.Nothing joinBody)
  check "join parameter shadows static string" expectedJoin emittedJoin

  -- A force dominates the rest of its arm only.
  let probe expected = B.cgBind (Codegen.thunkWithReady scope (var 5)) $ \(value, ready) ->
        if ready == expected then B.cgPure value else B.failure "branch readiness escaped its scope"
      yes = B.cgBind (B.forceBinding lazyValue) (\_ -> probe True)
      branch = B.choose "ptr" "%cond" yes (probe False)
  (operand, ready, _) <- observeBuild (B.cgBind branch (\_ -> Codegen.thunkWithReady scope (var 5)))
  check "branch-local WHNF expires at join" ("%lazy", False) (operand, ready)

staticStringExportChecks :: IO ()
staticStringExportChecks = do
  staticWhnfLookupChecks
  let sName = name 900
      fName = name 901
      xName = name 902
      -- Worker forces static string s BEFORE parameter x via PSeq (tests P0-1 NoStaticBindings upgrade + P0-2 staticWhnf non-truncation).
      fBody = lamE xName (prim T.PSeq [IR.CVar sName, IR.CVar xName])
      prog = letE sName (strLit "abcdef") (letE fName fBody (IR.CVar fName))
      cs = M.empty
      plans = M.empty
  case Codegen.generatePreparedProgramWithDirect B.NoStaticBindings "mlf_crate_test" [(0, fName)] False S.empty cs plans prog of
    T.Left err -> fail ("staticStringExportChecks failed: " ++ H.unpack err)
    T.Right (_, llvm, exported, _) -> do
      let ir = unlines (map H.unpack llvm)
      check "NoStaticBindings upgrades for top-level static strings and exports DirectWorkerExport with strict_order=[0]"
        [(0, 1, [0])]
        (map (\e -> (Codegen.directExportSlot e, Codegen.directExportArity e, Codegen.directExportStrictOrder e)) exported)
      check "static string direct worker emits public wrapper without closure capture" True
        ("define dso_local ptr @mlf_crate_test_w_0(" `isInfixOf` ir &&
         not ("call ptr @mlf_closure(" `isInfixOf` ir) &&
         not ("call ptr @mlf.closure.inline(" `isInfixOf` ir))
  -- Top-level CLetRec static string skips mlf_hole / mlf_fill (P1-3).
  let recProg = letRecE [(sName, strLit "rec-lit"), (fName, fBody)] (IR.CVar fName)
  case Codegen.generatePreparedProgramWithDirect B.NoStaticBindings "mlf_crate_rec" [(0, fName)] False S.empty cs plans recProg of
    T.Left err -> fail ("staticStringExportChecks CLetRec failed: " ++ H.unpack err)
    T.Right (_, llvm, exported, _) -> do
      let ir = unlines (map H.unpack llvm)
      check "CLetRec top-level static string exports direct worker with strict_order=[0]"
        [(0, 1, [0])]
        (map (\e -> (Codegen.directExportSlot e, Codegen.directExportArity e, Codegen.directExportStrictOrder e)) exported)
      check "CLetRec top-level static string skips mlf_hole and mlf_fill" False
        ("call ptr @mlf_hole(" `isInfixOf` ir || "call void @mlf_fill(" `isInfixOf` ir)
  -- Shadowed binder in CLam / XConstructorPattern must NOT be treated as unique top-level static string (P1-3).
  let shadowAbs = letE sName (strLit "outer") (appE (lamE sName (IR.CVar sName)) (strLit "inner"))
      shadowPat = letE sName (strLit "outer")
        (caseE (appE (IR.CCon "Just") (strLit "inner"))
          [IR.CoreAlt (T.XConstructorPattern "Just" [T.Just sName]) (IR.CVar sName)])
  check "topLevelStaticStrings excludes binder shadowed by CLam" True
    (IM.null (Codegen.topLevelStaticStrings IS.empty shadowAbs))
  check "topLevelStaticStrings excludes binder shadowed by XConstructorPattern" True
    (IM.null (Codegen.topLevelStaticStrings IS.empty shadowPat))
  let duplicates = letE sName (strLit "first")
        (letRecE [(fName, strLit "keep"), (sName, strLit "second"), (xName, strLit "blocked")]
          (letE sName (strLit "third") (IR.CVar fName)))
      strings = Codegen.topLevelStaticStrings (IS.singleton (IR.xNameId xName)) duplicates
  check "topLevelStaticStrings retains only unique, unexcluded candidates"
    [(IR.xNameId fName, "keep")] (map (\(i, s) -> (i, H.unpack s)) (IM.toList strings))
  check "topLevelStaticStrings skips nested scopes when no candidate exists" True
    (IM.null (Codegen.topLevelStaticStrings IS.empty (letE fName (lamE xName (error "unused body")) (IR.CVar fName))))

branchDemandChecks :: IO ()
branchDemandChecks = do
  -- 0. Laziness short-circuit: incomplete head never touches branch list.
  let a = T.XName 1 "a"
  check "branchEntry never inspects branches when head is incomplete"
    (observe ([a], False))
    (observe (actual (A.branchEntry (A.EntryDemand [a] False) (error "unreachable branches"))))
  let familiesEither = Codegen.familyExhaustiveness [["Left", "Right"], ["A", "B"], ["Nothing", "Just"]]
      familiesMixed3 = Codegen.familyExhaustiveness [["IntMapNil", "IntMapTip", "IntMapBin"]]
      x = name 910; y = name 911; p = name 912; q = name 913; b = name 914; n = name 915
      f1 = name 920; f2 = name 921; f3 = name 922; f4 = name 923; f5 = name 924; f6 = name 925
      g1 = name 926; h1 = name 927; outer = name 928; inner = name 929
      orderIds fs fn = map O.nameId (A.entryOrder (M.get O.compareName fn fs))
      isComp fs fn = A.demandComplete (A.entrySummary (M.get O.compareName fn fs))
  -- 1. Negative 1: constructor pattern field y blocks lifting outer p (panic-order safety).
  let neg1 = letE f1 (lamE x (lamE p
        (caseE (IR.CVar x)
          [ IR.CoreAlt (T.XConstructorPattern "A" [T.Just y]) (prim T.PSeq [IR.CVar y, IR.CVar p]),
            IR.CoreAlt (T.XConstructorPattern "B" []) (IR.CVar p)
          ]))) (IR.CVar f1)
      fs1 = A.analyzeWithDirect IS.empty IS.empty familiesEither IM.empty neg1
  check "neg1: constructor field y blocks lifting p" [910] (orderIds fs1 f1)
  check "neg1: complete is False" False (isComp fs1 f1)
  -- 2. Negative 2: ordered common prefix rejects unordered {p, q} intersection.
  let neg2 = letE f2 (lamE b (lamE p (lamE q
        (prim T.PIfThenElse [IR.CVar b, prim T.PSeq [IR.CVar p, IR.CVar q], prim T.PSeq [IR.CVar q, IR.CVar p]])))) (IR.CVar f2)
      fs2 = A.analyzeWithDirect IS.empty IS.empty familiesEither IM.empty neg2
  check "neg2: if b then seq p q else seq q p keeps only [b]" [914] (orderIds fs2 f2)
  check "neg2: complete is False" False (isComp fs2 f2)
  -- 3. Negative 3: non-exhaustive CCase does not lift p.
  let neg3 = letE f3 (lamE x (lamE p
        (caseE (IR.CVar x)
          [IR.CoreAlt (T.XConstructorPattern "Just" [T.Nothing]) (IR.CVar p)]))) (IR.CVar f3)
      fs3 = A.analyzeWithDirect IS.empty IS.empty familiesEither IM.empty neg3
  check "neg3: non-exhaustive case keeps only [x]" [910] (orderIds fs3 f3)
  check "neg3: complete is False" False (isComp fs3 f3)
  -- 4. Negative 4: incomplete scrutinee (quotInt) does not penetrate into branches.
  let neg4 = letE f4 (lamE n (lamE p
        (prim T.PIfThenElse [prim T.PEqInt [prim T.PQuotInt [intLit 1, IR.CVar n], intLit 0], IR.CVar p, IR.CVar p]))) (IR.CVar f4)
      fs4 = A.analyzeWithDirect IS.empty IS.empty familiesEither IM.empty neg4
  check "neg4: incomplete quotInt condition keeps only [n]" [915] (orderIds fs4 f4)
  check "neg4: complete is False" False (isComp fs4 f4)
  -- 5a. Positive 5a + Expert 2C: ordered common prefix + complete propagation across (if b then p+1 else p+2) + q.
  let posIf = letE f5 (lamE b (lamE p (lamE q
        (prim T.PAddInt [prim T.PIfThenElse [IR.CVar b, prim T.PAddInt [IR.CVar p, intLit 1], prim T.PAddInt [IR.CVar p, intLit 2]], IR.CVar q])))) (IR.CVar f5)
      fs5 = A.analyzeWithDirect IS.empty IS.empty familiesEither IM.empty posIf
  check "pos5a: (if b then p+1 else p+2) + q lifts [b, p, q]" [914, 912, 913] (orderIds fs5 f5)
  check "pos5a: complete is True (Expert 2C)" True (isComp fs5 f5)
  -- 5b. Demand intersection and dispatch both use the complete mixed family.
  let csMixed = M.fromList H.v_compareString [("IntMapNil",(0,0)), ("IntMapTip",(1,2)), ("IntMapBin",(2,4))]
      posMixed = letE f6 (lamE x (lamE p
        (caseE (IR.CVar x)
          [ IR.CoreAlt (T.XConstructorPattern "IntMapNil" []) (prim T.PAddInt [IR.CVar p, intLit 1]),
            IR.CoreAlt (T.XConstructorPattern "IntMapTip" [T.Nothing, T.Nothing]) (prim T.PAddInt [IR.CVar p, intLit 2]),
            IR.CoreAlt (T.XConstructorPattern "IntMapBin" [T.Nothing, T.Nothing, T.Nothing, T.Nothing]) (prim T.PAddInt [IR.CVar p, intLit 3])
          ]))) (IR.CVar f6)
      fs6 = A.analyzeWithDirect IS.empty IS.empty familiesMixed3 IM.empty posMixed
      mixedFamily = [["IntMapNil", "IntMapTip", "IntMapBin"]]
      renderCase cs families prog = case Codegen.generateCheckedFamilies cs families prog of
        T.Left err -> fail ("constructor dispatch failed: " ++ H.unpack err)
        T.Right (_, chunks) -> pure (unlines (map H.unpack chunks))
      singleAlt = IR.CoreAlt (T.XConstructorPattern "IntMapTip" [T.Just p, T.Nothing]) (IR.CVar p)
      oneArm = lamE x (caseE (IR.CVar x) [singleAlt])
  mixedIR <- renderCase csMixed mixedFamily posMixed
  check "dispatch the sole immediate before loading a heap tag" True ("case.heap." `isInfixOf` mixedIR)
  check "checked complete family needs no failure block" False ("case.missing." `isInfixOf` mixedIR)
  partialIR <- renderCase csMixed mixedFamily oneArm
  check "a partial family must test the tag and retain match failure" True
    ("case.missing." `isInfixOf` partialIR && "call void @mlf_match_failure()" `isInfixOf` partialIR)
  let fallback = IR.CoreAlt (T.XDefaultPattern T.Nothing) (intLit 0)
      nilAlt = IR.CoreAlt (T.XConstructorPattern "IntMapNil" []) (intLit 1)
      withDefault alt = lamE x (caseE (IR.CVar x) [alt, fallback])
  tipIR <- renderCase csMixed mixedFamily (withDefault singleAlt)
  check "a boxed arm with a default still excludes the immediate before a field load" True
    ("case.heap." `isInfixOf` tipIR && not ("case.missing." `isInfixOf` tipIR))
  nilIR <- renderCase csMixed mixedFamily (withDefault nilAlt)
  check "a singleton immediate with a default requires no heap dispatch" False
    ("case.heap." `isInfixOf` nilIR || "switch i64 " `isInfixOf` nilIR)
  binaryIR <- renderCase csMixed [["IntMapNil", "IntMapTip"]] (withDefault singleAlt)
  check "the implicit other binary constructor goes directly to the default" False
    ("case.heap." `isInfixOf` binaryIR || "switch i64 " `isInfixOf` binaryIR)
  productIR <- renderCase csMixed [["IntMapTip"]] oneArm
  check "a checked product binds fields directly" False ("case." `isInfixOf` productIR)
  check "a checked product still forces its subject" True ("call ptr @mlf.force" `isInfixOf` productIR)
  check "pos5b: familyExhaustiveness lifts [x, p] on mixed >=3 ADT" [910, 912] (orderIds fs6 f6)
  check "pos5b: mixed >=3 ADT complete is True" True (isComp fs6 f6)
  -- 5c. Positive 5c: ObservedDemand multi-round fixed-point convergence across branches (D5 P0-3).
  let fixedProg =
        letE inner (lamE x (prim T.PAddInt [IR.CVar x, intLit 1]))
        (letE g1 (lamE x (appE (IR.CVar inner) (IR.CVar x)))
        (letE h1 (lamE x (appE (IR.CVar inner) (IR.CVar x)))
        (letE outer (lamE b (lamE p
          (prim T.PIfThenElse [IR.CVar b, appE (IR.CVar g1) (IR.CVar p), appE (IR.CVar h1) (IR.CVar p)])))
          (IR.CVar outer))))
      fsFixed = A.analyzeWithDirect IS.empty IS.empty familiesEither IM.empty fixedProg
  check "pos5c: ObservedDemand re-wakes outer worker across multi-round branch convergence" [914, 912] (orderIds fsFixed outer)
  -- 5d. Positive 5d: emitDemandedLet + generatePreparedProgramWithFamilies emits zero thunk for strict common branch arg.
  let csEither = M.fromList H.v_compareString [("Left",(0,1)), ("Right",(1,1))]
      callProg = letE f5 (lamE b (lamE p
        (caseE (IR.CVar b)
          [ IR.CoreAlt (T.XConstructorPattern "Left" [T.Nothing]) (prim T.PAddInt [IR.CVar p, intLit 1]),
            IR.CoreAlt (T.XConstructorPattern "Right" [T.Nothing]) (prim T.PAddInt [IR.CVar p, intLit 2])
          ])))
        (lamE y (letE q (prim T.PAddInt [IR.CVar y, intLit 1])
          (appE (appE (IR.CVar f5) (appE (IR.CCon "Left") (intLit 0))) (IR.CVar q))))
      letCaseProg = lamE x (lamE y (prim T.PSeq [IR.CVar x,
        letE q (prim T.PAddInt [IR.CVar y, intLit 1])
          (caseE (IR.CVar x)
            [ IR.CoreAlt (T.XConstructorPattern "Left" [T.Nothing]) (prim T.PAddInt [IR.CVar q, intLit 1]),
              IR.CoreAlt (T.XConstructorPattern "Right" [T.Nothing]) (prim T.PAddInt [IR.CVar q, intLit 2])
            ])]))
  case Codegen.generatePreparedProgramWithFamilies familiesEither True S.empty csEither M.empty callProg of
    T.Left err -> fail ("branchDemandChecks codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "pos5d: strict branch demand eliminates @mlf.thunk.inline for demanded worker call arg" False
        ("call ptr @mlf.thunk.inline(" `isInfixOf` ir)
  case Codegen.generatePreparedProgramWithFamilies familiesEither True S.empty csEither M.empty letCaseProg of
    T.Left err -> fail ("branchDemandChecks letCaseProg codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "pos5d: emitDemandedLet + families eliminates @mlf.thunk.inline in let-before-exhaustive-case" False
        ("call ptr @mlf.thunk.inline(" `isInfixOf` ir)

directExportWorkerPromotionChecks :: IO ()
directExportWorkerPromotionChecks = do
  let functionBlock header text =
        case dropWhile (not . (header `isPrefixOf`)) (lines text) of
          [] -> Nothing
          (_ : rest) -> Just (unlines (takeWhile (/= "}") rest))
      cs = M.fromList H.v_compareString [("Pair", (1, 2)), ("Nil", (2, 0))]
      -- 1. Direct-exported recursive worker emits directly under @_w_0 with self musttail and no trampoline.
      recFn = name 950
      argN = name 951
      recBody =
        lamE argN
          (prim T.PIfThenElse
            [ prim T.PEqInt [var 951, intLit 0],
              intLit 0,
              appE (var 950) (prim T.PSubInt [var 951, intLit 1])
            ])
      recProg = letRecE [(recFn, recBody)] (var 950)
  case Codegen.generateWorkerProgramWithDirect B.NoStaticBindings "mlf_crate_promo" [(0, recFn)] False (\_ -> M.empty) True S.empty cs M.empty recProg of
    T.Left err -> fail ("directExportWorkerPromotionChecks rec failed: " ++ H.unpack err)
    T.Right (_, chunks, _, _) -> do
      let ir = unlines (map H.unpack chunks)
      check "promoted recursive export has no @mlf.worker.950 definition" False
        ("define private ptr @mlf.worker.950(" `isInfixOf` ir)
      case functionBlock "define dso_local ptr @mlf_crate_promo_w_0(" ir of
        Nothing -> fail "missing promoted worker @mlf_crate_promo_w_0"
        Just body -> do
          check "promoted recursive export retains @llvm.sideeffect()" True
            ("call void @llvm.sideeffect()" `isInfixOf` body)
          check "promoted recursive export self-tail-calls @_w_0" True
            ("musttail call ptr @mlf_crate_promo_w_0(" `isInfixOf` body)
  -- 2. Two exported slots aliased to the same canonical worker emit slot 0 directly and slot 1 as musttail trampoline.
  let fA = name 960
      fB = name 962
      mkLoop fn p =
        lamE p
          (prim T.PIfThenElse
            [ prim T.PEqInt [IR.CVar p, intLit 0],
              intLit 1,
              appE (IR.CVar fn) (prim T.PSubInt [IR.CVar p, intLit 1])
            ])
      aliasProg =
        letRecE [(fA, mkLoop fA (name 961))]
          (letRecE [(fB, mkLoop fB (name 963))]
            (appE (appE (IR.CCon "Pair") (IR.CVar fA)) (IR.CVar fB)))
  case Codegen.generateWorkerProgramWithDirect B.NoStaticBindings "mlf_crate_alias" [(0, fA), (1, fB)] False Codegen.recursiveWorkerAliases True S.empty cs M.empty aliasProg of
    T.Left err -> fail ("directExportWorkerPromotionChecks alias failed: " ++ H.unpack err)
    T.Right (_, chunks, _, _) -> do
      let ir = unlines (map H.unpack chunks)
      check "aliased slot 0 emitted directly with no private @mlf.worker.960" False
        ("define private ptr @mlf.worker.960(" `isInfixOf` ir)
      check "aliased slot 1 has no private @mlf.worker.962" False
        ("define private ptr @mlf.worker.962(" `isInfixOf` ir)
      case functionBlock "define dso_local ptr @mlf_crate_alias_w_1(" ir of
        Nothing -> fail "missing aliased trampoline @mlf_crate_alias_w_1"
        Just body ->
          check "aliased slot 1 musttail-forwards directly to @_w_0" True
            ("musttail call ptr @mlf_crate_alias_w_0(" `isInfixOf` body)
  -- 3. Promoted LazyTailWorker retains worker FunctionPolicy attributes (noinline optnone).
  let lazyFn = name 970
      lazyArg = name 971
      mkPair a b = appE (appE (IR.CCon "Pair") a) b
      lazyBody =
        lamE lazyArg
          (prim T.PIfThenElse
            [ prim T.PEqInt [var 971, intLit 0],
              IR.CCon "Nil",
              letE (name 972) (mkPair (var 971) (intLit 1))
                (letE (name 973) (mkPair (var 972) (intLit 2))
                  (letE (name 974) (mkPair (var 973) (intLit 3))
                    (appE (var 970) (prim T.PSubInt [var 971, intLit 1]))))
            ])
      lazyProg = letRecE [(lazyFn, lazyBody)] (var 970)
  case Codegen.generateWorkerProgramWithDirect B.NoStaticBindings "mlf_crate_lazy" [(0, lazyFn)] False (\_ -> M.empty) True S.empty cs M.empty lazyProg of
    T.Left err -> fail ("directExportWorkerPromotionChecks lazy failed: " ++ H.unpack err)
    T.Right (_, chunks, _, _) -> do
      let ir = unlines (map H.unpack chunks)
      check "promoted LazyTailWorker preserves noinline optnone policy" True
        ("define dso_local ptr @mlf_crate_lazy_w_0(ptr %a0) noinline optnone {" `isInfixOf` ir)

writeIntArrayZeroWbChecks :: IO ()
writeIntArrayZeroWbChecks = do
  let loopFn = name 980
      arr = name 981
      n = name 982
      i = name 983
      ignored = name 984
      cs = M.fromList H.v_compareString [("()", (1, 0))]
      -- Numeric IO loop writing Int elements into IntArray (same shape as fannkuch-redux).
      loopBody =
        lamE arr
          (lamE n
            (lamE i
              (prim T.PIfThenElse
                [ prim T.PEqInt [var 983, var 982],
                  prim T.PIOReturn [IR.CCon "()"],
                  prim T.PIOBind
                    [ prim T.PWriteIntArray [var 981, var 983, prim T.PAddInt [var 983, intLit 1]],
                      lamE ignored
                        (appE (appE (appE (var 980) (var 981)) (var 982))
                          (prim T.PAddInt [var 983, intLit 1]))
                    ]
                ])))
      prog =
        letRecE [(loopFn, loopBody)]
          (prim T.PIOBind
            [ prim T.PNewIntArray [intLit 8, intLit 0],
              lamE arr (appE (appE (appE (var 980) (var 981)) (intLit 8)) (intLit 0))
            ])
  case Codegen.generate cs prog of
    T.Left err -> fail ("writeIntArrayZeroWbChecks failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          numericBlocks =
            let go [] = []
                go (l : ls)
                  | "define private ptr @mlf.numeric." `isPrefixOf` l && not ("@mlf.numeric.entry." `isInfixOf` l) =
                      let body = unlines (l : takeWhile (/= "}") ls)
                      in body : go (dropWhile (/= "}") ls)
                  | otherwise = go ls
            in go (lines ir)
      check "PWriteIntArray numeric kernel emitted" True (not (null numericBlocks))
      check "PWriteIntArray numeric kernel stores ptr cell" True
        (any ("store ptr " `isInfixOf`) numericBlocks)
      check "PWriteIntArray numeric kernel emits zero @mlf.wb.slot calls" False
        (any ("@mlf.wb.slot" `isInfixOf`) numericBlocks)

strictProductChecks :: IO ()
strictProductChecks = do
  let pair a b = IR.mkApp (IR.CCon "Step") [a, b]
      force rep n label rest =
        letE (name n) (prim T.PPanic [strLit label]) (IR.mkSeqCore rep (var n) rest)
      fields rep = force rep 1 "first" . force rep 2 "second"
      subject = fields IR.RepPtr (pair (var 1) (var 2))
      arm slots = IR.CoreAlt (T.XConstructorPattern "Step" slots)
      both = [T.Just (name 3), T.Just (name 4)]
      useFields = prim T.PSubInt [var 4, var 3]
      consume = arm both useFields
      simplify kind = snd . Core.simplifyCore kind 100
      expected = fields IR.RepInt (letE (name 3) (var 1) (letE (name 4) (var 2) useFields))
  forM_ [IR.JoinPure, IR.JoinST, IR.JoinIO] $ \kind -> do
    let result = simplify kind (IR.CCase subject T.Nothing IR.RepInt [consume])
    check "strict product removes only the box and carries the result representation"
      True (Core.alphaEqCore expected result)
    check "strict product retains both forces in declaration order even when unused"
      True (Core.alphaEqCore (fields IR.RepPtr (intLit 7))
        (simplify kind (caseE subject [arm [T.Nothing, T.Nothing] (intLit 7)])))
  let unchanged label expr =
        check ("strict product preserves " ++ label) True (Core.alphaEqCore expr (simplify IR.JoinPure expr))
  unchanged "escaping case binder"
    (IR.CCase subject (T.Just (name 5)) IR.RepPtr [arm both (var 5)])
  unchanged "free outer identity" (caseE subject [arm both (var 1)])
  unchanged "field alias shadowing" (caseE subject [arm [T.Just (name 2), T.Just (name 4)] (var 4)])
  unchanged "unforced second field"
    (caseE (force IR.RepPtr 1 "first" (pair (var 1) (var 2))) [consume])
  unchanged "reordered fields" (caseE (fields IR.RepPtr (pair (var 2) (var 1))) [consume])
  unchanged "constructor mismatch"
    (caseE subject [IR.CoreAlt (T.XConstructorPattern "Other" both) useFields])

m2CodegenChecks :: IO ()
m2CodegenChecks = do
  strictProductChecks
  let cs = M.fromList H.v_compareString
        [ ("Nothing", (0, 0)),
          ("Just", (1, 1)),
          ("Pair", (2, 2)),
          ("SPair", (3, 2)),
          ("Unit", (4, 0))
        ]
      functionBlock headerPrefix ir =
        case find (headerPrefix `isPrefixOf`) (lines ir) of
          Nothing -> Nothing
          Just hdr ->
            let rest = drop 1 (dropWhile (/= hdr) (lines ir))
             in Just (unlines (hdr : takeWhile (/= "}") rest))
  -- 1. Multi-rep JoinTarget + patchJoinPhis supports double, i64, and ptr phi nodes.
  let jState =
        B.JoinState
          (IM.singleton 7 (B.JoinTarget "joinrec.7" [("ptr", "%jp.0"), ("double", "%jp.1"), ("i64", "%jp.2")] [0, 1, 2]))
          (IM.singleton 7 [("back", ["%p1", "%d1", "%i1"]), ("entry", ["%p0", "%d0", "%i0"])])
      patched = map H.unpack (B.patchJoinPhis jState [H.literal ";;JOIN_PHI:7"])
  check "patchJoinPhis emits ptr phi" True ("  %jp.0 = phi ptr [ %p0, %entry ], [ %p1, %back ]" `elem` patched)
  check "patchJoinPhis emits double phi" True ("  %jp.1 = phi double [ %d0, %entry ], [ %d1, %back ]" `elem` patched)
  check "patchJoinPhis emits i64 phi" True ("  %jp.2 = phi i64 [ %i0, %entry ], [ %i1, %back ]" `elem` patched)
  -- 2. Unboxed Double worker via ScalarHint (monomorphic HintDouble): zero @mlf_double inside loop + musttail call double.
  let dblLoopFn = name 1010
      dblN = name 1011
      dblAcc = name 1012
      dblLoopBody =
        lamE dblN
          (lamE dblAcc
            (prim T.PSeq
              [ var 1012,
                prim T.PIfThenElse
                  [ prim T.PEqInt [var 1011, intLit 0],
                    var 1012,
                    appE (appE (var 1010) (prim T.PSubInt [var 1011, intLit 1]))
                      (prim T.PAddDouble [var 1012, dblLit 1.0])
                  ]
              ]))
      dblProg =
        letRecE [(dblLoopFn, dblLoopBody)]
          (prim T.PAddDouble
            [ appE (appE (var 1010) (intLit 10)) (dblLit 0.0),
              appE (appE (var 1010) (intLit 5)) (dblLit 1.0)
            ])
      dblHints = IM.fromList [(1011, SH.HintInt), (1012, SH.HintDouble)]
      dblFacts = WW.CodegenFacts CF.emptyFacts IM.empty dblHints
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts dblFacts B.NoStaticBindings M.empty True S.empty cs M.empty dblProg of
    T.Left err -> fail ("m2CodegenChecks unboxed double failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case functionBlock "define private double @mlf.result.1010(" ir of
        Nothing -> fail ("missing unboxed double worker @mlf.result.1010 in:\n" ++ take 600 ir)
        Just body -> do
          check "unboxed double worker takes double parameter" True ("double %d1" `isInfixOf` body)
          check "unboxed double worker uses fadd double directly" True ("fadd double " `isInfixOf` body)
          check "unboxed double worker avoids @mlf_double inside loop" False ("@mlf_double(" `isInfixOf` body)
          check "unboxed double worker emits musttail call double" True ("musttail call double @mlf.result.1010(" `isInfixOf` body)
  -- 3. Saturated strict constructor inlining via wrapperIds (arbitrary binder name, zero "$strict$" heuristic).
  let strictWrapperId = T.XName 1020 "custom_strict_ctor_fn"
      strictArgA = name 1021
      strictArgB = name 1022
      strictWrapperBody =
        lamE strictArgA
          (lamE strictArgB
            (prim T.PSeq [var 1021, appE (appE (IR.CCon "SPair") (var 1021)) (var 1022)]))
      strictCaller = name 1023
      strictX = name 1024
      strictY = name 1025
      strictProg =
        letE strictWrapperId strictWrapperBody
          (letE strictCaller
            (lamE strictX
              (lamE strictY
                (appE (appE (IR.CVar strictWrapperId) (var 1024)) (var 1025))))
            (appE (appE (IR.CCon "Pair")
              (appE (appE (var 1023) (intLit 1)) (intLit 2)))
              (appE (appE (var 1023) (intLit 3)) (intLit 4))))
      strictFacts = WW.CodegenFacts CF.emptyFacts (IM.singleton 1020 (H.literal "SPair", [True, False])) IM.empty
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts strictFacts B.NoStaticBindings M.empty True S.empty cs M.empty strictProg of
    T.Left err -> fail ("m2CodegenChecks strict wrapper failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case functionBlock "define private ptr @mlf.worker.1023(" ir of
        Nothing -> fail "missing @mlf.worker.1023"
        Just body -> do
          check "strict wrapper call inlines constructor directly without calling wrapper worker" False
            ("@mlf.worker.1020(" `isInfixOf` body)
          check "strict wrapper call emits inline @mlf.construct.2" True
            ("@mlf.construct.2(" `isInfixOf` body)
  -- 4. PWriteSTArray conditional zero write barrier: proven WHNF + HintInt elides @mlf.wb.slot; unforced thunk retains it.
  let arrP = name 1030
      idxP = name 1031
      valP = name 1032
      wbElideProg =
        letE (name 1033)
          (lamE arrP
            (lamE idxP
              (lamE valP
                (prim T.PRunST
                  [ prim T.PSeq
                      [ var 1032,
                        prim T.PWriteSTArray [var 1030, var 1031, var 1032]
                      ]
                  ]))))
          (var 1033)
      wbRetainProg =
        letE (name 1034)
          (lamE arrP
            (lamE idxP
              (lamE valP
                (prim T.PRunST
                  [ prim T.PWriteSTArray [var 1030, var 1031, var 1032]
                  ]))))
          (var 1034)
      wbFacts = WW.CodegenFacts CF.emptyFacts IM.empty (IM.singleton 1032 SH.HintInt)
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts wbFacts B.NoStaticBindings M.empty True S.empty cs M.empty wbElideProg of
    T.Left err -> fail ("m2CodegenChecks wbElide failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case functionBlock "define private ptr @mlf.worker.1033(" ir of
        Nothing -> fail "missing @mlf.worker.1033"
        Just body ->
          check "proven WHNF + HintInt PWriteSTArray elides @mlf.wb.slot" False
            ("@mlf.wb.slot(" `isInfixOf` body)
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts wbFacts B.NoStaticBindings M.empty True S.empty cs M.empty wbRetainProg of
    T.Left err -> fail ("m2CodegenChecks wbRetain failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case functionBlock "define private ptr @mlf.worker.1034(" ir of
        Nothing -> fail "missing @mlf.worker.1034"
        Just body ->
          check "unforced lazy thunk PWriteSTArray retains @mlf.wb.slot even with HintInt" True
            ("@mlf.wb.slot(" `isInfixOf` body)
  -- 5. Exported functions keep public ABI v9 boxed @_w_0 while emitting private @mlf.result.<id>
  --    for intra-crate CPR consumers and direct $w / ReturnDouble internal callers.
  let expCprFn = name 1040
      expCprArg = name 1049
      expCprBody =
        lamE expCprArg
          (prim T.PIfThenElse
            [ prim T.PEqInt [var 1049, intLit 0],
              IR.CCon "Nothing",
              appE (IR.CCon "Just") (prim T.PAddInt [var 1049, intLit 1])
            ])
      expCprProg =
        letE expCprFn expCprBody
          (letRecE
            [ ( name 1041,
                lamE (name 1042)
                  (letE (name 1043) (appE (var 1040) (var 1042))
                    (caseE (var 1043)
                      [ IR.CoreAlt (T.XConstructorPattern "Nothing" []) (intLit 0),
                        IR.CoreAlt (T.XConstructorPattern "Just" [T.Just (name 1044)])
                          (appE (var 1041) (prim T.PSubInt [var 1044, intLit 2]))
                      ]))
              )
            ]
            (appE (appE (IR.CCon "Pair") (var 1040)) (var 1041)))
  case Codegen.generatePreparedProgramWithDirectFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty "mlf_crate_m2_cpr" [(0, expCprFn)] True S.empty cs M.empty expCprProg of
    T.Left err -> fail ("m2CodegenChecks exported CPR failed: " ++ H.unpack err)
    T.Right (_, chunks, _, _) -> do
      let ir = unlines (map H.unpack chunks)
      case functionBlock "define dso_local ptr @mlf_crate_m2_cpr_w_0(" ir of
        Nothing -> fail "missing public boxed export @mlf_crate_m2_cpr_w_0"
        Just body -> do
          check "exported CPR keeps public @_w_0 with sideeffect" True
            ("call void @llvm.sideeffect()" `isInfixOf` body)
          check "exported CPR public @_w_0 never musttails into @mlf.result.1040" False
            ("musttail call { i64, ptr } @mlf.result.1040(" `isInfixOf` body)
      case functionBlock "define private { i64, ptr } @mlf.result.1040(" ir of
        Nothing -> fail "missing private CPR worker @mlf.result.1040 for exported function"
        Just body -> do
          check "exported CPR private @mlf.result.1040 carries noinline" True (" noinline {" `isInfixOf` body)
          check "exported CPR private @mlf.result.1040 omits optnone" False ("optnone" `isInfixOf` body)
          check "exported CPR private @mlf.result.1040 avoids boxed @mlf.construct.1" False
            ("@mlf.construct.1(" `isInfixOf` body)
      case functionBlock "define private ptr @mlf.worker.1041(" ir of
        Nothing -> fail "missing intra-crate CPR consumer @mlf.worker.1041"
        Just body -> do
          check "intra-crate CPR consumer calls exported function's private @mlf.result.1040" True
            ("call { i64, ptr } @mlf.result.1040(" `isInfixOf` body)
          check "intra-crate CPR consumer preserves self musttail" True
            ("musttail call ptr @mlf.worker.1041(" `isInfixOf` body)
  let expDblFn = name 1050
      expDblN = name 1051
      expDblAcc = name 1052
      expDblBody =
        lamE expDblN
          (lamE expDblAcc
            (prim T.PSeq
              [ var 1052,
                prim T.PIfThenElse
                  [ prim T.PEqInt [var 1051, intLit 0],
                    var 1052,
                    appE (appE (var 1050) (prim T.PSubInt [var 1051, intLit 1]))
                      (prim T.PAddDouble [var 1052, dblLit 1.0])
                  ]
              ]))
      expDblProg = letRecE [(expDblFn, expDblBody)] (var 1050)
      expDblHints = IM.fromList [(1051, SH.HintInt), (1052, SH.HintDouble)]
      expDblFacts = WW.CodegenFacts CF.emptyFacts IM.empty expDblHints
  case Codegen.generatePreparedProgramWithDirectFamiliesFacts expDblFacts B.NoStaticBindings M.empty "mlf_crate_m2_ww" [(0, expDblFn)] True S.empty cs M.empty expDblProg of
    T.Left err -> fail ("m2CodegenChecks exported ReturnDouble failed: " ++ H.unpack err)
    T.Right (_, chunks, _, _) -> do
      let ir = unlines (map H.unpack chunks)
      case functionBlock "define dso_local ptr @mlf_crate_m2_ww_w_0(" ir of
        Nothing -> fail "missing public boxed export @mlf_crate_m2_ww_w_0"
        Just body -> do
          check "exported ReturnDouble keeps public @_w_0 with sideeffect" True
            ("call void @llvm.sideeffect()" `isInfixOf` body)
          check "exported ReturnDouble @_w_0 calls private @mlf.result.1050 via non-musttail call" True
            ("call double @mlf.result.1050(" `isInfixOf` body)
          check "exported ReturnDouble @_w_0 never musttails into @mlf.result.1050" False
            ("musttail call double @mlf.result.1050(" `isInfixOf` body)
          check "exported ReturnDouble @_w_0 boxes double return for ABI v9" True
            ("@mlf_double(" `isInfixOf` body)
      case functionBlock "define private double @mlf.result.1050(" ir of
        Nothing -> fail "missing private ReturnDouble worker @mlf.result.1050 for exported function"
        Just body -> do
          check "exported ReturnDouble @mlf.result.1050 takes unboxed double parameter" True
            ("double %d1" `isInfixOf` body)
          check "exported ReturnDouble @mlf.result.1050 emits self musttail call double" True
            ("musttail call double @mlf.result.1050(" `isInfixOf` body)
          check "exported ReturnDouble @mlf.result.1050 avoids @mlf_double inside loop" False
            ("@mlf_double(" `isInfixOf` body)
  let substrPos needle hay = findIndex (needle `isPrefixOf`) (tails hay)
      countSubstr needle hay = length (filter (needle `isPrefixOf`) (tails hay))
      allBlocks prefix ir =
        let ls = lines ir
            go [] = []
            go (l : rest)
              | prefix `isPrefixOf` l =
                  let body = unlines (l : takeWhile (/= "}") rest)
                      after = drop 1 (dropWhile (/= "}") rest)
                   in body : go after
              | otherwise = go rest
         in go ls
  -- 6. P0 #1: ProdUnpack lazy field evaluation preserves consumer order (`case Pair a r -> r + a` evaluates `r` before `a`).
  let prodOrderFn = name 1060
      prodOrderP = name 1061
      prodOrderA = name 1062
      prodOrderR = name 1063
      prodOrderBody =
        lamE prodOrderP
          (caseE (var 1061)
            [ IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just prodOrderA, T.Just prodOrderR])
                (prim T.PAddInt [var 1063, var 1062])
            ])
      prodOrderProg =
        letE prodOrderFn prodOrderBody
          (appE (var 1060)
            (appE (appE (IR.CCon "Pair") (prim T.PPanic [strLit "P01_A"]))
              (prim T.PPanic [strLit "P01_R"])))
      prodOrderFacts = WW.CodegenFacts CF.emptyFacts IM.empty (IM.singleton 1061 (SH.HintSingleProd "Pair" 2))
      pairFamilies = M.fromList H.v_compareString [("Pair", (0, 1))]
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts prodOrderFacts B.NoStaticBindings pairFamilies True S.empty cs M.empty prodOrderProg of
    T.Left err -> fail ("m2CodegenChecks P0 #1 prod field order failed: " ++ H.unpack err)
    T.Right (entry, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "P0 #1 emits ProdUnpack worker @mlf.result.1060" True ("define private ptr @mlf.result.1060(" `isInfixOf` ir)
      case functionBlock ("define private ptr " ++ H.unpack entry ++ "(") ir of
        Nothing -> fail ("missing entry " ++ H.unpack entry ++ " in P0 #1 test")
        Just body -> do
          -- Find string global for P01_R vs P01_A in module header and verify P01_R panic precedes P01_A in entry.
          let hexDigit :: Int -> Char
              hexDigit d = ("0123456789abcdef" :: String) !! d
              encodeHex :: String -> String
              encodeHex = concatMap (\c -> let n = fromEnum c in ['\\', hexDigit (n `div` 16), hexDigit (n `mod` 16)])
              findStrSym :: String -> Maybe String
              findStrSym tag =
                case find (\l -> ("c\"" ++ encodeHex tag) `isInfixOf` l) (lines ir) of
                  Nothing -> Nothing
                  Just l -> Just (takeWhile (/= ' ') l)
          case (findStrSym "P01_R", findStrSym "P01_A") of
            (Just symR, Just symA) ->
              case (substrPos symR body, substrPos symA body) of
                (Just posR, Just posA) ->
                  check "P0 #1 ProdUnpack evaluates field r before field a" True (posR < posA)
                _ -> fail ("P0 #1 missing panic string refs in " ++ H.unpack entry ++ ": " ++ show (symR, symA))
            _ -> fail "P0 #1 missing P01_R / P01_A string constants"
  -- 7. P0 #2: Capture forcing does not preempt earlier parameter forcing (`let y = panic "Y"; f x dead = x + y in 1 + f (panic "X") 0`).
  let capOrdY = name 1070
      capOrdF = name 1071
      capOrdX = name 1072
      capOrdDead = name 1073
      capOrdProg =
        letE capOrdY (prim T.PPanic [strLit "P02_Y"])
          (letE capOrdF
            (lamE capOrdX (lamE capOrdDead (prim T.PAddInt [var 1072, var 1070])))
            (prim T.PAddInt [intLit 1, appE (appE (var 1071) (prim T.PPanic [strLit "P02_X"])) (intLit 0)]))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty capOrdProg of
    T.Left err -> fail ("m2CodegenChecks P0 #2 capture order failed: " ++ H.unpack err)
    T.Right (entry, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "P0 #2 emits WW worker @mlf.result.1071" True ("define private ptr @mlf.result.1071(" `isInfixOf` ir)
      case functionBlock ("define private ptr " ++ H.unpack entry ++ "(") ir of
        Nothing -> fail ("missing entry " ++ H.unpack entry ++ " in P0 #2 test")
        Just body -> do
          let hexDigit :: Int -> Char
              hexDigit d = ("0123456789abcdef" :: String) !! d
              encodeHex :: String -> String
              encodeHex = concatMap (\c -> let n = fromEnum c in ['\\', hexDigit (n `div` 16), hexDigit (n `mod` 16)])
              findStrSym :: String -> Maybe String
              findStrSym tag =
                case find (\l -> ("c\"" ++ encodeHex tag) `isInfixOf` l) (lines ir) of
                  Nothing -> Nothing
                  Just l -> Just (takeWhile (/= ' ') l)
          case findStrSym "P02_X" of
            Nothing -> fail "P0 #2 missing P02_X string constant"
            Just symX ->
              case (substrPos symX body, substrPos "call ptr @mlf.force(" body) of
                (Just posX, Just posForceY) ->
                  check "P0 #2 forces param X before forcing captured thunk Y" True (posX < posForceY)
                (Just _, Nothing) -> pure ()
                _ -> fail ("P0 #2 missing P02_X reference in " ++ H.unpack entry)
  -- 8. P1 #3: Mixed tail-recursive SCC (`f n dead <-> g n`) demotes out of WW so both edges emit O(1)-stack musttail.
  let mutF = name 1080
      mutG = name 1081
      mutN1 = name 1082
      mutDead = name 1083
      mutN2 = name 1084
      mutProg =
        letRecE
          [ ( mutF,
              lamE mutN1
                (lamE mutDead
                  (prim T.PIfThenElse
                    [ prim T.PEqInt [var 1082, intLit 0],
                      intLit 1,
                      appE (var 1081) (prim T.PSubInt [var 1082, intLit 1])
                    ]))
            ),
            ( mutG,
              lamE mutN2
                (prim T.PIfThenElse
                  [ prim T.PEqInt [var 1084, intLit 0],
                    intLit 2,
                    appE (appE (var 1080) (prim T.PSubInt [var 1084, intLit 1])) (intLit 0)
                  ])
            )
          ]
          (appE (appE (var 1080) (intLit 100)) (intLit 0))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty mutProg of
    T.Left err -> fail ("m2CodegenChecks P1 #3 mixed SCC failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "P1 #3 mixed SCC demotes f out of @mlf.result.1080" False ("define private ptr @mlf.result.1080(" `isInfixOf` ir)
      case functionBlock "define private ptr @mlf.worker.1080(" ir of
        Nothing -> fail "P1 #3 missing demoted boxed @mlf.worker.1080"
        Just bodyF ->
          check "P1 #3 f -> g emits musttail call ptr @mlf.worker.1081" True
            ("musttail call ptr @mlf.worker.1081(" `isInfixOf` bodyF)
      case functionBlock "define private ptr @mlf.worker.1081(" ir of
        Nothing -> fail "P1 #3 missing padded boxed @mlf.worker.1081"
        Just bodyG ->
          check "P1 #3 g -> f emits musttail call ptr @mlf.worker.1080" True
            ("musttail call ptr @mlf.worker.1080(" `isInfixOf` bodyG)
  -- 9. P0 #7: `unboxedDoubles` cache resets across `evaluateCaseTyped` arms and join (zero non-dominating SSA refs).
  let csAB = M.fromList H.v_compareString [("A", (0, 0)), ("B", (1, 0))]
      dblCaseFn = name 1090
      dblCaseS = name 1091
      dblCaseX = name 1092
      dblCaseProg =
        letE dblCaseFn
          (lamE dblCaseS
            (letE dblCaseX (dblLit 1.25)
              (prim T.PEqDouble
                [ caseE (var 1091)
                    [ IR.CoreAlt (T.XConstructorPattern "A" []) (prim T.PAddDouble [var 1092, dblLit 1.0]),
                      IR.CoreAlt (T.XConstructorPattern "B" []) (prim T.PSubDouble [var 1092, dblLit 1.0])
                    ],
                  var 1092
                ])))
          (appE (var 1090) (IR.CCon "A"))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty csAB M.empty dblCaseProg of
    T.Left err -> fail ("m2CodegenChecks P0 #7 unboxedDoubles case failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case functionBlock "define private ptr @mlf.worker.1090(" ir of
        Nothing -> fail "P0 #7 missing @mlf.worker.1090"
        Just body ->
          check "P0 #7 emits independent load double in arm A, arm B, and post-join (>= 3 loads)" True
            (countSubstr "load double, ptr " body >= 3)
  -- 10. P0 #8: `callbackKey` and `recursiveWorkerKey` encode `ScalarHint` so HintInt WB-elided closures never alias unhinted closures (both emission orders).
  let mkWriteClosure xId aId dId =
        lamE (name xId)
          (prim T.PRunST
            [ prim T.PSTBind
                [ prim T.PNewSTArray [intLit 1, var dId],
                  lamE (name aId)
                    (prim T.PSeq [var xId, prim T.PWriteSTArray [var aId, intLit 0, var xId]])
                ]
            ])
      wbPairProg fwd =
        let c1 = mkWriteClosure 1101 1102 1100
            c2 = mkWriteClosure 1103 1104 1100
         in letE (name 1100) (intLit 0)
              (if fwd
               then appE (appE (IR.CCon "Pair") c1) c2
               else appE (appE (IR.CCon "Pair") c2) c1)
      wbPairFacts = WW.CodegenFacts CF.emptyFacts IM.empty (IM.singleton 1101 SH.HintInt)
  forM_ [("int-then-poly", True), ("poly-then-int", False)] $ \(tag, fwd) ->
    case Codegen.generatePreparedProgramWithStaticFamiliesFacts wbPairFacts B.NoStaticBindings M.empty True S.empty cs M.empty (wbPairProg fwd) of
      T.Left err -> fail ("m2CodegenChecks P0 #8 callback (" ++ tag ++ ") failed: " ++ H.unpack err)
      T.Right (_, chunks) -> do
        let ir = unlines (map H.unpack chunks)
            writeCallbacks =
              filter
                (\b -> "store ptr " `isInfixOf` b && ", align 8, !tbaa !4" `isInfixOf` b)
                (allBlocks "define private ptr @mlf.code." ir)
            withoutWb = filter (not . ("@mlf.wb.slot(" `isInfixOf`)) writeCallbacks
            withWb = filter ("@mlf.wb.slot(" `isInfixOf`) writeCallbacks
        check ("P0 #8 callback (" ++ tag ++ ") emits distinct HintInt and unhinted closures") True
          (length writeCallbacks >= 2 && not (null withoutWb) && not (null withWb))
  let mkRecWriteWorker fnId xId aId dId =
        ( name fnId,
          lamE (name xId)
            (prim T.PRunST
              [ prim T.PSTBind
                  [ prim T.PNewSTArray [intLit 1, var dId],
                    lamE (name aId)
                      (prim T.PSeq
                        [ var xId,
                          prim T.PSeq
                            [ prim T.PWriteSTArray [var aId, intLit 0, var xId],
                              appE (var fnId) (var xId)
                            ]
                        ])
                  ]
              ])
        )
      recWbProg =
        letE (name 1110) (intLit 0)
          (letRecE [mkRecWriteWorker 1111 1112 1113 1110]
            (letRecE [mkRecWriteWorker 1114 1115 1116 1110]
              (appE (appE (IR.CCon "Pair") (var 1111)) (var 1114))))
      recWbFacts = WW.CodegenFacts CF.emptyFacts IM.empty (IM.singleton 1112 SH.HintInt)
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts recWbFacts B.NoStaticBindings M.empty True S.empty cs M.empty recWbProg of
    T.Left err -> fail ("m2CodegenChecks P0 #8 recursiveWorkerKey failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "P0 #8 recursiveWorkerKey keeps @mlf.worker.1111 distinct from @mlf.worker.1114" True
        ("define private ptr @mlf.worker.1111(" `isInfixOf` ir && "define private ptr @mlf.worker.1114(" `isInfixOf` ir)
  -- 11. Astra R2 P0a: JoinRec worker (`f x dead = letrec loop m = if m then Pair x 2 else loop True in loop (eqInt dead 0)`)
  -- leaves `x` genuinely ParamBoxedLazy in WW (while `dead` is strict); `StrictFields.infer` MUST NOT mark lazy
  -- `Pair[0]` WHNF, so consumer `case f (eqInt (quotInt 1 1) 1) 0 of Pair b _ -> if b then 7 else 9` keeps `@mlf.force(` on `b`.
  let mkJoinRecPairProgWith jumpArg consumer =
        let fName = name 1120
            xName = name 1121
            deadName = name 1122
            loopName = name 1123
            mName = name 1124
            bName = name 1125
            thunkBool = prim T.PEqInt [prim T.PQuotInt [intLit 1, intLit 1], intLit 1]
         in letE fName
              (lamE xName
                (lamE deadName
                  (letRecE
                    [ ( loopName,
                        lamE mName
                          (prim T.PIfThenElse
                            [ var 1124,
                              appE (appE (IR.CCon "Pair") (var 1121)) (intLit 2),
                              appE (var 1123) (boolLit True)
                            ])
                      )
                    ]
                    (appE (var 1123) jumpArg))))
              (caseE (appE (appE (var 1120) thunkBool) (intLit 0))
                [ IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just bName, T.Nothing]) consumer ])
      mkJoinRecPairProg = mkJoinRecPairProgWith (prim T.PEqInt [var 1122, intLit 0])
      p0aProg = mkJoinRecPairProg (prim T.PIfThenElse [var 1125, intLit 7, intLit 9])
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty p0aProg of
    T.Left err -> fail ("m2CodegenChecks Astra R2 P0a failed: " ++ H.unpack err)
    T.Right (entry, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case functionBlock ("define private ptr " ++ H.unpack entry ++ "(") ir of
        Nothing -> fail ("Astra R2 P0a missing entry " ++ H.unpack entry)
        Just body ->
          check "Astra R2 P0a consumer forces lazy Pair[0] field b before branch" True
            ("call ptr @mlf.force(" `isInfixOf` body)
  -- 11b. #460 Step 2 positive control: when `loop` is entered with `x` (`loop x`), JoinRec/Jump demand propagation
  -- proves `x` strictly demanded (ParamBoxedStrict), so `Pair[0]` IS WHNF and consumer drops `@mlf.force(` on `b`.
  let strictJoinRecProg = mkJoinRecPairProgWith (var 1121) (prim T.PIfThenElse [var 1125, intLit 7, intLit 9])
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty strictJoinRecProg of
    T.Left err -> fail ("m2CodegenChecks #460 Step 2 JoinRec strictness failed: " ++ H.unpack err)
    T.Right (entry, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case functionBlock ("define private ptr " ++ H.unpack entry ++ "(") ir of
        Nothing -> fail ("#460 Step 2 missing entry " ++ H.unpack entry)
        Just body ->
          check "#460 Step 2 JoinRec `loop x` proves x strict and elides consumer @mlf.force(" False
            ("call ptr @mlf.force(" `isInfixOf` body)
  -- 11c. #460 Step 2 negative controls NC-1..NC-3 and 35k sequential CLet/CJoin demand check:
  do
    let xN = name 1180
        yN = name 1181
        outerN = name 1182
        jN = name 1183
        p0N = name 1184
        p1N = name 1185
        dNames d = map IR.xNameId (A.demandNames d)
        runD = D.orderedDemandInWithFacts CF.emptyFacts IM.empty D.PureValue IS.empty M.empty IM.empty M.empty M.empty
        runA = A.entryDemand M.empty M.empty
        -- NC-1a: reverse parameter evaluation order (`addInt p1 p0`)
        nc1Order = IR.CJoin IR.JoinPure jN [(IR.RepPtr, p0N), (IR.RepPtr, p1N)] (prim T.PAddInt [var 1185, var 1184]) (IR.CJump jN [var 1180, var 1181])
        -- NC-1b: JOuter before JParam (`seq outer p0`); joinStrictOrderWithFacts returns [] when outer is not WHNF
        nc1Outer = IR.CJoin IR.JoinPure jN [(IR.RepPtr, p0N)] (prim T.PSeq [var 1182, var 1184]) (IR.CJump jN [var 1180])
        nc1Orders = D.joinStrictOrderWithFacts CF.emptyFacts IM.empty D.PureValue IS.empty (const T.Nothing) IM.empty M.empty False [(jN, [(IR.RepPtr, p0N)], prim T.PSeq [var 1182, var 1184])]
        -- NC-1c: arg0 hits barrier (`complete == False`) -> must truncate subsequent JOuter and JParam
        nc1Trunc = IR.CJoin IR.JoinPure jN [(IR.RepPtr, p0N), (IR.RepPtr, p1N)] (prim T.PSeq [var 1184, prim T.PSeq [var 1182, var 1185]]) (IR.CJump jN [prim T.PPanic [IR.CString "boom"], var 1181])
        -- NC-2: divergent CJoinRec (`loop a b = loop a b`) must NOT force args
        nc2Div = IR.CJoinRec IR.JoinPure [(jN, [(IR.RepPtr, p0N), (IR.RepPtr, p1N)], IR.CJump jN [var 1184, var 1185])] (IR.CJump jN [var 1180, var 1181])
        -- NC-3a: inner `let outer = panic` must NOT hijack join's JOuter outer
        nc3Shadow = IR.CJoin IR.JoinPure jN [(IR.RepPtr, p0N)] (prim T.PSeq [var 1182, var 1184]) (letE outerN (prim T.PPanic [IR.CString "shadow"]) (IR.CJump jN [var 1181]))
        -- NC-3b: join param shadowing outer name binds JParam 0 -> y, NOT JOuter outer
        nc3Param = IR.CJoin IR.JoinPure jN [(IR.RepPtr, outerN)] (var 1182) (IR.CJump jN [var 1181])
        -- NC-6a: nested CJoin (`join j1 p0 = (join j2 q0 = addInt p0 1 in jump j2 y) in jump j1 x`):
        -- inner j2's sentinel window MUST NOT collide with outer j1's p0; y MUST remain lazy!
        j2N = name 1186
        q0N = name 1187
        nc6NestedIgnore =
          IR.CJoin
            IR.JoinPure
            jN
            [(IR.RepPtr, p0N)]
            (IR.CJoin IR.JoinPure j2N [(IR.RepPtr, q0N)] (prim T.PAddInt [var 1184, intLit 1]) (IR.CJump j2N [var 1181]))
            (IR.CJump jN [var 1180])
        -- NC-6b: nested CJoin inside primitive arg + both params demanded (`[x, y]` order preserved!)
        nc6NestedBoth =
          IR.CJoin
            IR.JoinPure
            jN
            [(IR.RepPtr, p0N)]
            (prim T.PAddInt [IR.CJoin IR.JoinPure j2N [(IR.RepPtr, q0N)] (prim T.PAddInt [var 1184, var 1187]) (IR.CJump j2N [var 1181]), intLit 1])
            (IR.CJump jN [var 1180])
        -- NC-7a/b: non-empty outer knownWhnf MUST NOT bypass inner CLet / CCase pattern shadowing barrier
        nc7Whnf = IS.singleton 1180
        nc7LetRhs = letE xN (prim T.PPanic [IR.CString "first"]) (prim T.PSeq [var 1180, var 1184])
        nc7LetJoin = IR.CJoin IR.JoinPure jN [(IR.RepPtr, p0N)] nc7LetRhs (IR.CJump jN [var 1181])
        nc7LetOrders = D.joinStrictOrderWithFacts CF.emptyFacts IM.empty D.PureValue nc7Whnf (const T.Nothing) IM.empty M.empty False [(jN, [(IR.RepPtr, p0N)], nc7LetRhs)]
        nc7PatRhs =
          caseE
            (var 1182)
            [IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just xN, T.Nothing]) (prim T.PSeq [var 1180, var 1184])]
        nc7PatOrders = D.joinStrictOrderWithFacts CF.emptyFacts IM.empty D.PureValue nc7Whnf (\c -> if H.v_eqString c "Pair" then T.Just (1, 1) else T.Nothing) IM.empty M.empty False [(jN, [(IR.RepPtr, p0N)], nc7PatRhs)]
        nc7PatJoin = IR.CJoin IR.JoinPure jN [(IR.RepPtr, p0N)] nc7PatRhs (IR.CJump jN [var 1181])
        pairFam = M.singleton "Pair" (1, 1)
        -- NC-8: ImmediateIO JoinIO new*Array / write*Array MUST NOT force value arg before length/bounds validation
        nc8NewOrders =
          D.joinStrictOrderWithFacts
            CF.emptyFacts
            IM.empty
            D.ImmediateIO
            IS.empty
            (const T.Nothing)
            IM.empty
            M.empty
            False
            [(jN, [(IR.RepPtr, p0N)], prim T.PNewIntArray [intLit (-1), var 1184])]
        nc8WriteOrders =
          D.joinStrictOrderWithFacts
            CF.emptyFacts
            IM.empty
            D.ImmediateIO
            (IS.singleton 1182)
            (const T.Nothing)
            IM.empty
            M.empty
            False
            [(jN, [(IR.RepPtr, p0N)], prim T.PWriteIntArray [var 1182, intLit 1, var 1184])]
        -- 35k sequential CLet + CJoin spine (O(1) stack proof in both Demand & Analysis)
        mkDeepSpine k acc = if k <= 0 then acc else mkDeepSpine (k - 1) (letE (name (20000 + k)) (intLit k) acc)
        deepExpr = mkDeepSpine 35000 (IR.CJoin IR.JoinPure jN [(IR.RepPtr, p0N)] (var 1184) (IR.CJump jN [var 1180]))
        -- NC-9a: unused CJoin RHS MUST stay lazy (never evaluated if body does not jump to j)
        nc9UnusedJoin = IR.CJoin IR.JoinPure jN [(IR.RepPtr, p0N)] (error "unused join rhs") (intLit 1)
        -- NC-9b: 256-deep nested unused CJoinRec MUST NOT cause 2^n evaluation
        mkNestedUnusedJoinRec k rhs =
          if k <= 0
            then rhs
            else
              mkNestedUnusedJoinRec
                (k - 1)
                (IR.CJoinRec IR.JoinPure [(name (5000 + k), [(IR.RepPtr, name (6000 + k))], rhs)] (intLit 1))
        nc9NestedJoinRec = mkNestedUnusedJoinRec 256 (intLit 0)
        -- NC-9c: 35k sequential unused CJoin/CJoinRec body spine (strict IntMap spine, lazy RHS)
        mkUnusedJoinSpine k acc =
          if k <= 0
            then acc
            else
              let jK = name (70000 + k)
                  pK = name (110000 + k)
                  step =
                    if k `rem` 2 == 0
                      then IR.CJoin IR.JoinPure jK [(IR.RepPtr, pK)] (error "unused spine join") acc
                      else IR.CJoinRec IR.JoinPure [(jK, [(IR.RepPtr, pK)], error "unused spine joinrec")] acc
               in mkUnusedJoinSpine (k - 1) step
        nc9UnusedSpine = mkUnusedJoinSpine 35000 (intLit 1)
        -- NC-11: 131,072 pure sequential PSeq (CInt 0) followed by CVar x
        mkPureSeqSpine k acc =
          if k <= (0 :: Int)
            then acc
            else
              let step = prim T.PSeq [intLit 0, acc]
                  k' = k - 1
               in seq step (seq k' (mkPureSeqSpine k' step))
        nc11PureSeq = mkPureSeqSpine 131072 (var 1180)
        -- NC-12: LocalEnv across multi-carry binary blocks from M.empty (> 200
        -- bindings, rank-1 + rank-0 + inline buffer): newest-wins shadowing at
        -- every level + lazy unused CLet RHSs inside carried chunks, plus
        -- NC-12b 2048-deep CLet spine where every RHS queries depth-0 var,
        -- plus NC-13 partial XName strictness & double-error parity with Map.
        mkPadLets base count body =
          if count <= 0
            then body
            else
              let wrapped = IR.CLet (name (base + count)) IR.RepPtr (intLit count) body
                  nextCount = count - 1
               in seq wrapped (seq nextCount (mkPadLets base nextCount wrapped))
        nc12LocalSnap =
          IR.CLet (name 21001) IR.RepPtr (var 1180)
            ( IR.CLet (name 21002) IR.RepPtr (var 1181)
                ( IR.CLet (name 21003) IR.RepPtr (var 1182)
                    ( IR.CLet (name 21004) IR.RepPtr (error "unused localenv rhs")
                        ( mkPadLets 22000 70
                            ( IR.CLet (name 21002) IR.RepPtr (var 1184)
                                ( mkPadLets 23000 70
                                    ( IR.CLet (name 21001) IR.RepPtr (var 1185)
                                        ( mkPadLets 24000 70
                                            ( prim T.PSeq
                                                [ var 21001,
                                                  prim T.PSeq [var 21002, var 21003]
                                                ]
                                            )
                                        )
                                    )
                                )
                            )
                        )
                    )
                )
            )
        mkQueryAllLets k acc =
          if k <= 0
            then acc
            else
              let prevExpr = if k == 1 then var 1181 else var (25000 + k - 1)
                  rhs = prim T.PSeq [var 21000, prevExpr]
                  wrapped = IR.CLet (name (25000 + k)) IR.RepPtr rhs acc
                  k' = k - 1
               in seq wrapped (seq k' (mkQueryAllLets k' wrapped))
        nc12bQueryAll =
          IR.CLet (name 21000) IR.RepPtr (var 1180) (mkQueryAllLets 2048 (var 27048))
        expectErr label expected expr = do
          result <- try (evaluate expr) :: IO (Either ErrorCall Bool)
          case result of
            Left e -> check label expected (takeWhile (/= '\n') (displayException e))
            Right v -> fail (label ++ ": expected failure " ++ expected ++ ", got " ++ show v)
        runDWith local = D.orderedDemandInWithFacts CF.emptyFacts IM.empty D.PureValue IS.empty M.empty IM.empty M.empty local
        runAWith local = A.entryDemand M.empty local
        nc13BadIdLet body = IR.CLet (T.XName (error "id") "x") IR.RepPtr (error "rhs") body
        nc13OuterBotLet = IR.CLet (error "outer") IR.RepPtr (error "rhs") (error "body")
        nc13BaseLocal = M.singleton (T.XName (error "base-id") "old") (A.EntryDemand [] True)
        nc13NormalLet = IR.CLet (name 28001) IR.RepPtr (error "rhs") (IR.CInt 0)
        nc13NewIdLet = IR.CLet (T.XName (error "new-id") "new") IR.RepPtr (error "rhs") (IR.CInt 0)
        nc13TwoBotLet =
          IR.CLet (T.XName (error "id1") "a") IR.RepPtr (error "r1")
            (IR.CLet (T.XName (error "id2") "b") IR.RepPtr (error "r2") (IR.CInt 0))
        nc13TwoMixedLet =
          IR.CLet (T.XName (error "id1") "a") IR.RepPtr (error "r1")
            (IR.CLet (name 28002) IR.RepPtr (error "r2") (IR.CInt 0))
        nc13QueryBothBot =
          IR.CLet (T.XName (error "id1") "a") IR.RepPtr (error "r1") (IR.CVar (T.XName (error "q-id") "q"))
        nc13QueryOldBot =
          IR.CLet (T.XName (error "id1") "a") IR.RepPtr (error "r1") (IR.CVar (name 28099))
    check "NC-1a Demand reverse param order" ([1181, 1180], True) (dNames (runD nc1Order), A.demandComplete (runD nc1Order))
    check "NC-1a Analysis reverse param order" ([1181, 1180], True) (dNames (runA nc1Order), A.demandComplete (runA nc1Order))
    check "NC-1b Demand JOuter before JParam" ([1182, 1180], True) (dNames (runD nc1Outer), A.demandComplete (runD nc1Outer))
    check "NC-1b joinStrictOrderWithFacts stops at non-WHNF JOuter" [] (IM.findWithDefault [99] 1183 nc1Orders)
    check "NC-1c Demand arg0 barrier truncates JOuter & JParam" ([], False) (dNames (runD nc1Trunc), A.demandComplete (runD nc1Trunc))
    check "NC-1c Analysis arg0 barrier truncates JOuter & JParam" ([], False) (dNames (runA nc1Trunc), A.demandComplete (runA nc1Trunc))
    check "NC-2 Demand divergent CJoinRec keeps args lazy" ([], False) (dNames (runD nc2Div), A.demandComplete (runD nc2Div))
    check "NC-2 Analysis divergent CJoinRec keeps args lazy" ([], False) (dNames (runA nc2Div), A.demandComplete (runA nc2Div))
    check "NC-3a Demand inner let shadowing does not hijack JOuter" ([1182, 1181], True) (dNames (runD nc3Shadow), A.demandComplete (runD nc3Shadow))
    check "NC-3a Analysis inner let shadowing does not hijack JOuter" ([1182, 1181], True) (dNames (runA nc3Shadow), A.demandComplete (runA nc3Shadow))
    check "NC-3b Demand join param shadows outer var" ([1181], True) (dNames (runD nc3Param), A.demandComplete (runD nc3Param))
    check "NC-3b Analysis join param shadows outer var" ([1181], True) (dNames (runA nc3Param), A.demandComplete (runA nc3Param))
    check "NC-6a Demand nested CJoin keeps ignored inner arg lazy" ([1180], True) (dNames (runD nc6NestedIgnore), A.demandComplete (runD nc6NestedIgnore))
    check "NC-6a Analysis nested CJoin keeps ignored inner arg lazy" ([1180], True) (dNames (runA nc6NestedIgnore), A.demandComplete (runA nc6NestedIgnore))
    check "NC-6b Demand nested CJoin inside prim arg preserves order" ([1180, 1181], True) (dNames (runD nc6NestedBoth), A.demandComplete (runD nc6NestedBoth))
    check "NC-6b Analysis nested CJoin inside prim arg preserves order" ([1180, 1181], True) (dNames (runA nc6NestedBoth), A.demandComplete (runA nc6NestedBoth))
    check "NC-7a joinStrictOrderWithFacts CLet shadows outer knownWhnf" [] (IM.findWithDefault [99] 1183 nc7LetOrders)
    check "NC-7a Demand CLet shadows outer knownWhnf" ([], False)
      (let d = D.orderedDemandInWithFacts CF.emptyFacts IM.empty D.PureValue nc7Whnf M.empty IM.empty M.empty M.empty nc7LetJoin in (dNames d, A.demandComplete d))
    check "NC-7a Analysis CLet shadows outer staticWhnf" ([], False)
      (let d = A.entryDemandWith nc7Whnf M.empty IM.empty M.empty M.empty nc7LetJoin in (dNames d, A.demandComplete d))
    check "NC-7b joinStrictOrderWithFacts pattern shadows outer knownWhnf" [] (IM.findWithDefault [99] 1183 nc7PatOrders)
    check "NC-7b Demand pattern shadows outer knownWhnf" ([1182], False)
      (let d = D.orderedDemandInWithFacts CF.emptyFacts IM.empty D.PureValue nc7Whnf pairFam IM.empty M.empty M.empty nc7PatJoin in (dNames d, A.demandComplete d))
    check "NC-7b Analysis pattern shadows outer staticWhnf" ([1182], False)
      (let d = A.entryDemandWith nc7Whnf pairFam IM.empty M.empty M.empty nc7PatJoin in (dNames d, A.demandComplete d))
    check "NC-8 JoinIO newIntArray keeps initial value lazy" [] (IM.findWithDefault [99] 1183 nc8NewOrders)
    check "NC-8 JoinIO writeIntArray keeps written value lazy" [] (IM.findWithDefault [99] 1183 nc8WriteOrders)
    check "5C 35k CLet+CJoin Demand spine" ([1180], True) (dNames (runD deepExpr), A.demandComplete (runD deepExpr))
    check "5C 35k CLet+CJoin Analysis spine" ([1180], True) (dNames (runA deepExpr), A.demandComplete (runA deepExpr))
    check "NC-9a Demand unused CJoin RHS stays lazy" ([], True) (dNames (runD nc9UnusedJoin), A.demandComplete (runD nc9UnusedJoin))
    check "NC-9a Analysis unused CJoin RHS stays lazy" ([], True) (dNames (runA nc9UnusedJoin), A.demandComplete (runA nc9UnusedJoin))
    check "NC-9b Demand 256-deep nested unused CJoinRec avoids 2^n" ([], True) (dNames (runD nc9NestedJoinRec), A.demandComplete (runD nc9NestedJoinRec))
    check "NC-9b Analysis 256-deep nested unused CJoinRec avoids 2^n" ([], True) (dNames (runA nc9NestedJoinRec), A.demandComplete (runA nc9NestedJoinRec))
    check "NC-9c Demand 35k unused CJoin/CJoinRec spine" ([], True) (dNames (runD nc9UnusedSpine), A.demandComplete (runD nc9UnusedSpine))
    check "NC-9c Analysis 35k unused CJoin/CJoinRec spine" ([], True) (dNames (runA nc9UnusedSpine), A.demandComplete (runA nc9UnusedSpine))
    check "NC-10a appendDemand completeness does not force left names (False)" False
      (A.demandComplete (A.appendDemand (A.EntryDemand (error "left names") True) (A.EntryDemand [] False)))
    check "NC-10b appendDemand completeness does not force left/right names (True)" True
      (A.demandComplete (A.appendDemand (A.EntryDemand (error "left names") True) (A.EntryDemand (error "right names") True)))
    check "NC-10c appendDemand completeness on sharedDemand does not force left names" False
      (A.demandComplete (A.appendDemand (A.sharedDemand (A.EntryDemand (error "shared left") True)) (A.EntryDemand [] False)))
    check "NC-11 Demand 131072 pure PSeq spine" ([1180], True) (dNames (runD nc11PureSeq), A.demandComplete (runD nc11PureSeq))
    check "NC-11 Analysis 131072 pure PSeq spine" ([1180], True) (dNames (runA nc11PureSeq), A.demandComplete (runA nc11PureSeq))
    check "NC-12a Demand LocalEnv multi-carry shadowing & lazy unused RHS" ([1185, 1184, 1182], True) (dNames (runD nc12LocalSnap), A.demandComplete (runD nc12LocalSnap))
    check "NC-12a Analysis LocalEnv multi-carry shadowing & lazy unused RHS" ([1185, 1184, 1182], True) (dNames (runA nc12LocalSnap), A.demandComplete (runA nc12LocalSnap))
    check "NC-12b Demand 2048-deep CLet spine all querying depth-0 var" ([1180, 1181], True) (dNames (runD nc12bQueryAll), A.demandComplete (runD nc12bQueryAll))
    check "NC-12b Analysis 2048-deep CLet spine all querying depth-0 var" ([1180, 1181], True) (dNames (runA nc12bQueryAll), A.demandComplete (runA nc12bQueryAll))
    check "NC-13a Demand empty single insert keeps XName ID lazy (CInt 0)" True (A.demandComplete (runD (nc13BadIdLet (IR.CInt 0))))
    check "NC-13a Analysis empty single insert keeps XName ID lazy (CInt 0)" True (A.demandComplete (runA (nc13BadIdLet (IR.CInt 0))))
    expectErr "NC-13a Demand empty single insert throws body before id" "body" (A.demandComplete (runD (nc13BadIdLet (error "body"))))
    expectErr "NC-13a Analysis empty single insert throws body before id" "body" (A.demandComplete (runA (nc13BadIdLet (error "body"))))
    expectErr "NC-13a Demand empty single insert forces outer XName before body" "outer" (A.demandComplete (runD nc13OuterBotLet))
    expectErr "NC-13a Analysis empty single insert forces outer XName before body" "outer" (A.demandComplete (runA nc13OuterBotLet))
    check "NC-13b Demand non-empty base Map stays lazy without insert/lookup" True (A.demandComplete (runDWith nc13BaseLocal (IR.CInt 0)))
    check "NC-13b Analysis non-empty base Map stays lazy without insert/lookup" True (A.demandComplete (runAWith nc13BaseLocal (IR.CInt 0)))
    expectErr "NC-13b Demand non-empty base Map forces base-id on normal insert" "base-id" (A.demandComplete (runDWith nc13BaseLocal nc13NormalLet))
    expectErr "NC-13b Analysis non-empty base Map forces base-id on normal insert" "base-id" (A.demandComplete (runAWith nc13BaseLocal nc13NormalLet))
    expectErr "NC-13b Demand non-empty base Map forces new-id before base-id" "new-id" (A.demandComplete (runDWith nc13BaseLocal nc13NewIdLet))
    expectErr "NC-13b Analysis non-empty base Map forces new-id before base-id" "new-id" (A.demandComplete (runAWith nc13BaseLocal nc13NewIdLet))
    expectErr "NC-13c Demand 2nd insert forces new id2 before old id1" "id2" (A.demandComplete (runD nc13TwoBotLet))
    expectErr "NC-13c Analysis 2nd insert forces new id2 before old id1" "id2" (A.demandComplete (runA nc13TwoBotLet))
    expectErr "NC-13c Demand 2nd insert forces old id1 when new id is valid" "id1" (A.demandComplete (runD nc13TwoMixedLet))
    expectErr "NC-13c Analysis 2nd insert forces old id1 when new id is valid" "id1" (A.demandComplete (runA nc13TwoMixedLet))
    expectErr "NC-13d Demand 1st query forces query q-id before stored id1" "q-id" (A.demandComplete (runD nc13QueryBothBot))
    expectErr "NC-13d Analysis 1st query forces query q-id before stored id1" "q-id" (A.demandComplete (runA nc13QueryBothBot))
    expectErr "NC-13d Demand 1st query forces stored id1 when query id is valid" "id1" (A.demandComplete (runD nc13QueryOldBot))
    expectErr "NC-13d Analysis 1st query forces stored id1 when query id is valid" "id1" (A.demandComplete (runA nc13QueryOldBot))
  -- 12. Astra R2 P0b: Same JoinRec -> Pair producer with `writeSTArray a 0 b` and `HintBool b` MUST preserve
  -- same-slot same-value `call void @mlf.wb.slot(ptr ..., ptr <S>, ptr <V>)` right after `store ptr <V>, ptr <S>`
  -- inside `state.valid.*` of the target function (plus negative control verifying module helper/thunk WB never satisfies it).
  let parseStateStore :: String -> Maybe (String, String)
      parseStateStore line = do
        afterStore <- stripPrefix "  store ptr " line
        let (val, rest) = break (== ',') afterStore
        afterComma <- stripPrefix ", ptr " rest
        let (slot, tailStr) = break (== ',') afterComma
        if tailStr == ", align 8, !tbaa !4" && not (null val) && not (null slot)
          then Just (val, slot)
          else Nothing
      matchesStateWb :: String -> String -> String -> Bool
      matchesStateWb slot val line =
        "  call void @mlf.wb.slot(ptr " `isPrefixOf` line
          && (", ptr " ++ slot ++ ", ptr " ++ val ++ ")") `isSuffixOf` line
      isBlockLabel :: String -> Bool
      isBlockLabel line = not (null line) && not (" " `isPrefixOf` line) && last line == ':'
      hasStateValidWriteBarrier :: String -> Bool
      hasStateValidWriteBarrier text = go False (lines text)
        where
          go _ [] = False
          go inValid (l : ls)
            | "state.valid." `isPrefixOf` l = go True ls
            | isBlockLabel l = go False ls
            | inValid =
                case (parseStateStore l, ls) of
                  (Just (val, slot), l2 : _) | matchesStateWb slot val l2 -> True
                  _ -> go True ls
            | otherwise = go False ls
      stripStateValidWriteBarrier :: String -> String
      stripStateValidWriteBarrier text = unlines (go False (lines text))
        where
          go _ [] = []
          go inValid (l : ls)
            | "state.valid." `isPrefixOf` l = l : go True ls
            | isBlockLabel l = l : go False ls
            | inValid =
                case (parseStateStore l, ls) of
                  (Just (val, slot), l2 : rest)
                    | matchesStateWb slot val l2 -> l : go True rest
                  _ -> l : go True ls
            | otherwise = l : go False ls
      p0bArr = name 1126
      p0bProg =
        mkJoinRecPairProg
          (prim T.PRunST
            [ prim T.PSTBind
                [ prim T.PNewSTArray [intLit 1, boolLit False],
                  lamE p0bArr
                    (prim T.PSTBind
                      [ prim T.PWriteSTArray [var 1126, intLit 0, var 1125],
                        lamE (name 1127) (prim T.PReadSTArray [var 1126, intLit 0])
                      ])
                ]
            ])
      p0bFacts = WW.CodegenFacts CF.emptyFacts IM.empty (IM.singleton 1125 SH.HintBool)
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts p0bFacts B.NoStaticBindings M.empty True S.empty cs M.empty p0bProg of
    T.Left err -> fail ("m2CodegenChecks Astra R2 P0b failed: " ++ H.unpack err)
    T.Right (entry, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case functionBlock ("define private ptr " ++ H.unpack entry ++ "(") ir of
        Nothing -> fail ("Astra R2 P0b missing entry " ++ H.unpack entry)
        Just body -> do
          check "Astra R2 P0b target entry state.valid preserves same-slot/same-value @mlf.wb.slot(" True
            (hasStateValidWriteBarrier body)
          check "Astra R2 P0b negative control: stripping state.valid WB fails predicate even with helper/thunk WB in module" False
            (hasStateValidWriteBarrier (stripStateValidWriteBarrier ir))
  -- 13. Astra R2 P1 #1: WW direct return alias `let r = f (n - 1) 0 in r` preserves O(1)-stack `musttail` on `@mlf.result.*`.
  let aliasF = name 1130
      aliasN = name 1131
      aliasDead = name 1132
      aliasR = name 1133
      aliasProg =
        letRecE
          [ ( aliasF,
              lamE aliasN
                (lamE aliasDead
                  (prim T.PIfThenElse
                    [ prim T.PEqInt [var 1131, intLit 0],
                      intLit 1,
                      letE aliasR
                        (appE (appE (var 1130) (prim T.PSubInt [var 1131, intLit 1])) (intLit 0))
                        (var 1133)
                    ]))
            )
          ]
          (appE (appE (var 1130) (intLit 100)) (intLit 0))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty aliasProg of
    T.Left err -> fail ("m2CodegenChecks Astra R2 P1 #1 failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case functionBlock "define private ptr @mlf.result.1130(" ir of
        Nothing -> fail "Astra R2 P1 #1 missing @mlf.result.1130"
        Just body ->
          check "Astra R2 P1 #1 WW return alias emits musttail call ptr @mlf.result.1130" True
            ("musttail call ptr @mlf.result.1130(" `isInfixOf` body)
  -- 14. Astra R2 P1 #2: `callbackHintTagFor` aligns with `LLVM.checkedInputKey`:
  -- `Pair (\x:Int -> x) (\y:Int -> y)` and `Pair (\x:Int -> x) (\y:Bool -> y)` have identical
  -- `checkedInputKey`, identical emitted IR, and share one identity callback.
  let pairDecl = T.DataDecl "Pair" ["a", "b"] [T.ConstructorDecl "Pair" [T.Parameter "a", T.Parameter "b"]]
      tInt = T.XCon "Int" []
      tBool = T.XCon "Bool" []
      tIntFn = T.XArrow tInt tInt
      mkIdPairTerm t2 =
        let xN = name 1140
            yN = name 1141
         in T.XWithData [pairDecl]
              (T.XApp
                (T.XApp (T.XConstructor "Pair" [tIntFn, T.XArrow t2 t2])
                  (T.XAbs xN tInt (T.XVarTerm xN)))
                (T.XAbs yN t2 (T.XVarTerm yN)))
  case (Checked.check (mkIdPairTerm tInt), Checked.check (mkIdPairTerm tBool)) of
    (T.Right cII, T.Right cIB) -> do
      case (LLVM.checkedInputKey False cII, LLVM.checkedInputKey False cIB) of
        (T.Right kII, T.Right kIB) ->
          check "Astra R2 P1 #2 Pair (id::Int->Int) (id::Int->Int) and (id::Bool->Bool) share checkedInputKey"
            (H.unpack kII) (H.unpack kIB)
        _ -> fail "Astra R2 P1 #2 checkedInputKey failed"
      case (LLVM.emitCheckedChunks False cII, LLVM.emitCheckedChunks False cIB) of
        (T.Right irII, T.Right irIB) -> do
          let sII = unlines (map H.unpack irII)
              sIB = unlines (map H.unpack irIB)
          check "Astra R2 P1 #2 emitted LLVM IR is byte-identical across Int/Bool identity annotations" sII sIB
          check "Astra R2 P1 #2 shares one identity callback across Int and Bool lambdas (1 entry + 1 shared id)" 2
            (length (allBlocks "define private ptr @mlf.code." sIB))
        _ -> fail "Astra R2 P1 #2 emitCheckedChunks failed"
    (T.Left err, _) -> fail ("Astra R2 P1 #2 Checked.check Int/Int failed: " ++ H.unpack err)
    (_, T.Left err) -> fail ("Astra R2 P1 #2 Checked.check Int/Bool failed: " ++ H.unpack err)
  -- 15. Astra R2 pre-review P0a: Local `let y / let q = Pair y 2` in `JoinRec` body MUST NOT be marked WHNF
  -- by synthetic `CJump` `PSeq` in `StrictFields.infer`; consumer `if b then 7 else 9` keeps the bound field's
  -- `load -> force -> cmp` chain (tightened per Astra follow-up so forcing `m` alone cannot pass).
  let parseAssign :: String -> Maybe (String, String)
      parseAssign line = do
        rest <- stripPrefix "  " line
        let (lhs, afterLhs) = break (== ' ') rest
        rhs <- stripPrefix " = " afterLhs
        if "%" `isPrefixOf` lhs && not (null rhs) then Just (lhs, rhs) else Nothing
      hasFieldLoadForceCmp :: String -> Bool
      hasFieldLoadForceCmp text =
        let assigns = [p | Just p <- map parseAssign (lines text)]
            gepAddrs = Set.fromList
              [ lhs
              | (lhs, rhs) <- assigns
              , "getelementptr inbounds i8, ptr " `isPrefixOf` rhs
              ]
            loadedFields = Set.fromList
              [ lhs
              | (lhs, rhs) <- assigns
              , Just afterLoad <- [stripPrefix "load ptr, ptr " rhs]
              , let (addr, tailStr) = break (== ',') afterLoad
              , tailStr == ", align 8, !tbaa !3"
              , not (Set.member addr gepAddrs)
              ]
            forcedFields = Set.fromList
              [ lhs
              | (lhs, rhs) <- assigns
              , Just afterForce <- [stripPrefix "call ptr @mlf.force(ptr " rhs]
              , let (arg, tailStr) = break (== ')') afterForce
              , tailStr == ")"
              , Set.member arg loadedFields
              ]
         in any
              (\(_, rhs) ->
                 case stripPrefix "icmp eq ptr " rhs of
                   Just rest ->
                     let (val, tailStr) = break (== ',') rest
                      in tailStr == ", inttoptr (i64 6 to ptr)" && Set.member val forcedFields
                   Nothing -> False)
              assigns
      stripFieldForces :: String -> String
      stripFieldForces text =
        let ls = lines text
            assigns = [p | Just p <- map parseAssign ls]
            gepAddrs = Set.fromList
              [ lhs
              | (lhs, rhs) <- assigns
              , "getelementptr inbounds i8, ptr " `isPrefixOf` rhs
              ]
            loadedFields = Set.fromList
              [ lhs
              | (lhs, rhs) <- assigns
              , Just afterLoad <- [stripPrefix "load ptr, ptr " rhs]
              , let (addr, tailStr) = break (== ',') afterLoad
              , tailStr == ", align 8, !tbaa !3"
              , not (Set.member addr gepAddrs)
              ]
            isFieldForce line =
              case parseAssign line of
                Just (_, rhs) ->
                  case stripPrefix "call ptr @mlf.force(ptr " rhs of
                    Just afterForce ->
                      let (arg, tailStr) = break (== ')') afterForce
                       in tailStr == ")" && Set.member arg loadedFields
                    Nothing -> False
                Nothing -> False
         in unlines (filter (not . isFieldForce) ls)
      mkLocalJoinRecPairProg consumer =
        let fName = name 1150
            deadName = name 1151
            loopName = name 1152
            mName = name 1153
            pName = name 1154
            bName = name 1155
            yName = name 1156
            qName = name 1157
            thunkBool = prim T.PEqInt [prim T.PQuotInt [intLit 1, intLit 1], intLit 1]
         in letE fName
              (lamE deadName
                (letRecE
                  [ ( loopName,
                      lamE mName
                        (lamE pName
                          (prim T.PIfThenElse
                            [ var 1153,
                              caseE (var 1154)
                                [ IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just bName, T.Nothing]) consumer ],
                              appE (appE (var 1152) (boolLit True)) (var 1154)
                            ]))
                    )
                  ]
                  (letE yName thunkBool
                    (letE qName (appE (appE (IR.CCon "Pair") (var 1156)) (intLit 2))
                      (appE (appE (var 1152) (var 1156)) (var 1157))))))
              (appE (var 1150) (intLit 0))
      localP0aProg = mkLocalJoinRecPairProg (prim T.PIfThenElse [var 1155, intLit 7, intLit 9])
      findWorkerBlock fnId ir =
        case functionBlock ("define private ptr @mlf.result." ++ show fnId ++ "(") ir of
          Just b -> Just b
          Nothing -> functionBlock ("define private ptr @mlf.worker." ++ show fnId ++ "(") ir
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty localP0aProg of
    T.Left err -> fail ("m2CodegenChecks Astra R2 local-let JoinRec P0a failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case findWorkerBlock (1150 :: Int) ir of
        Nothing -> fail "Astra R2 local-let JoinRec P0a missing worker 1150"
        Just body -> do
          check "Astra R2 local-let JoinRec P0a keeps Pair[0] field load -> @mlf.force -> cmp chain" True
            (hasFieldLoadForceCmp body)
          check "Astra R2 local-let JoinRec P0a negative control: stripping field force fails predicate even with m force present" False
            (hasFieldLoadForceCmp (stripFieldForces body))
  -- 16. Astra R2 pre-review P0b: Same local `let y / let q = Pair y 2` in `JoinRec` body with `writeSTArray a 0 b`
  -- + `HintBool b` MUST preserve same-slot/same-value `@mlf.wb.slot(` in target worker's `state.valid.*`.
  let localP0bArr = name 1158
      localP0bProg =
        mkLocalJoinRecPairProg
          (prim T.PRunST
            [ prim T.PSTBind
                [ prim T.PNewSTArray [intLit 1, boolLit False],
                  lamE localP0bArr
                    (prim T.PSTBind
                      [ prim T.PWriteSTArray [var 1158, intLit 0, var 1155],
                        lamE (name 1159) (prim T.PReadSTArray [var 1158, intLit 0])
                      ])
                ]
            ])
      localP0bFacts = WW.CodegenFacts CF.emptyFacts IM.empty (IM.singleton 1155 SH.HintBool)
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts localP0bFacts B.NoStaticBindings M.empty True S.empty cs M.empty localP0bProg of
    T.Left err -> fail ("m2CodegenChecks Astra R2 local-let JoinRec P0b failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case findWorkerBlock (1150 :: Int) ir of
        Nothing -> fail "Astra R2 local-let JoinRec P0b missing worker 1150"
        Just body -> do
          check "Astra R2 local-let JoinRec P0b target worker state.valid preserves same-slot/same-value @mlf.wb.slot(" True
            (hasStateValidWriteBarrier body)
          check "Astra R2 local-let JoinRec P0b negative control fails when state.valid WB is stripped" False
            (hasStateValidWriteBarrier (stripStateValidWriteBarrier ir))
  -- 17a. Astra R2 pre-review P1 #1a: Mixed-arity mutual tail SCC where `f n dead` calls `let r = g (n - 1) in r`
  -- must pad `g` in `workerTailPadding` so BOTH `f -> g` and `g -> f` emit `musttail`.
  let mutAF = name 1160
      mutAG = name 1161
      mutAN1 = name 1162
      mutADead = name 1163
      mutAR = name 1164
      mutAN2 = name 1165
      mutAliasProg =
        letRecE
          [ ( mutAF,
              lamE mutAN1
                (lamE mutADead
                  (prim T.PIfThenElse
                    [ prim T.PEqInt [var 1162, intLit 0],
                      intLit 1,
                      letE mutAR (appE (var 1161) (prim T.PSubInt [var 1162, intLit 1])) (var 1164)
                    ]))
            ),
            ( mutAG,
              lamE mutAN2
                (prim T.PIfThenElse
                  [ prim T.PEqInt [var 1165, intLit 0],
                    intLit 2,
                    appE (appE (var 1160) (prim T.PSubInt [var 1165, intLit 1])) (intLit 0)
                  ])
            )
          ]
          (appE (appE (var 1160) (intLit 100)) (intLit 0))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty mutAliasProg of
    T.Left err -> fail ("m2CodegenChecks Astra R2 P1 #1a mutAliasProg failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "Astra R2 P1 #1a mutAliasProg demotes f out of @mlf.result.1160" False ("define private ptr @mlf.result.1160(" `isInfixOf` ir)
      case functionBlock "define private ptr @mlf.worker.1160(" ir of
        Nothing -> fail "Astra R2 P1 #1a missing @mlf.worker.1160"
        Just bodyF ->
          check "Astra R2 P1 #1a f -> (let r = g (n-1) in r) emits musttail call ptr @mlf.worker.1161" True
            ("musttail call ptr @mlf.worker.1161(" `isInfixOf` bodyF)
      case functionBlock "define private ptr @mlf.worker.1161(" ir of
        Nothing -> fail "Astra R2 P1 #1a missing padded @mlf.worker.1161"
        Just bodyG ->
          check "Astra R2 P1 #1a g -> f emits musttail call ptr @mlf.worker.1160" True
            ("musttail call ptr @mlf.worker.1160(" `isInfixOf` bodyG)
  -- 17b. Astra R2 pre-review P1 #1b: Mixed-arity mutual tail SCC where `f n dead` calls `g (n - 1)` inside a `JoinRec` body
  -- must pad `g` via `workerTailEdges` so BOTH `f -> g` and `g -> f` emit `musttail`.
  let mutJF = name 1170
      mutJG = name 1171
      mutJN1 = name 1172
      mutJDead = name 1173
      mutJLoop = name 1174
      mutJK = name 1175
      mutJN2 = name 1176
      mutJoinProg =
        letRecE
          [ ( mutJF,
              lamE mutJN1
                (lamE mutJDead
                  (letRecE
                    [ ( mutJLoop,
                        lamE mutJK
                          (prim T.PIfThenElse
                            [ prim T.PEqInt [var 1175, intLit 0],
                              intLit 1,
                              appE (var 1174) (prim T.PSubInt [var 1175, intLit 1])
                            ])
                      )
                    ]
                    (prim T.PIfThenElse
                      [ prim T.PEqInt [var 1172, intLit 0],
                        appE (var 1174) (intLit 1),
                        appE (var 1171) (prim T.PSubInt [var 1172, intLit 1])
                      ])))
            ),
            ( mutJG,
              lamE mutJN2
                (prim T.PIfThenElse
                  [ prim T.PEqInt [var 1176, intLit 0],
                    intLit 2,
                    appE (appE (var 1170) (prim T.PSubInt [var 1176, intLit 1])) (intLit 0)
                  ])
            )
          ]
          (appE (appE (var 1170) (intLit 100)) (intLit 0))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty mutJoinProg of
    T.Left err -> fail ("m2CodegenChecks Astra R2 P1 #1b mutJoinProg failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "Astra R2 P1 #1b mutJoinProg demotes f out of @mlf.result.1170" False ("define private ptr @mlf.result.1170(" `isInfixOf` ir)
      case functionBlock "define private ptr @mlf.worker.1170(" ir of
        Nothing -> fail "Astra R2 P1 #1b missing @mlf.worker.1170"
        Just bodyF ->
          check "Astra R2 P1 #1b f (JoinRec) -> g emits musttail call ptr @mlf.worker.1171" True
            ("musttail call ptr @mlf.worker.1171(" `isInfixOf` bodyF)
      case functionBlock "define private ptr @mlf.worker.1171(" ir of
        Nothing -> fail "Astra R2 P1 #1b missing padded @mlf.worker.1171"
        Just bodyG ->
          check "Astra R2 P1 #1b g -> f emits musttail call ptr @mlf.worker.1170" True
            ("musttail call ptr @mlf.worker.1170(" `isInfixOf` bodyG)

-- Wave 4B-1 unified executeSTCore: stToIO action with local JoinPure loop/recursion
-- executes directly inside @mlf.st.io.* via executeSTVal/executeSTCoreCont (preserving
-- JoinPure loop branches without aborting to @mlf_execute_st_lazy), while still
-- preserving all 4 scenarios: (1) lazy construction, (2) ignored bottom return,
-- (3) direct recursive loop, (4) stBind nesting.
stToIOJoinPureChecks :: IO ()
stToIOJoinPureChecks = do
  let cs = M.fromList H.v_compareString [("Unit", (0, 0))]
      stToIOApp act = appE (IR.CPrim T.PSTToIO) act
      stRet v = appE (IR.CPrim T.PSTReturn) v
      stBind a k = appE (appE (IR.CPrim T.PSTBind) a) k
      ioBind a k = appE (appE (IR.CPrim T.PIOBind) a) k
      hasStToIOCallbackDef ir = "define private ptr @mlf.st.io." `isInfixOf` ir
      hasNativeIOCallbackCall ir = "call ptr @mlf_native_io_value(ptr @mlf.st.io." `isInfixOf` ir
      hasExecuteStLazyCall ir = "call ptr @mlf_execute_st_lazy(" `isInfixOf` ir
      hasJoinRecBranch ir = "br label %joinrec." `isInfixOf` ir
      dropMatchingLines needle ir = unlines (filter (not . (needle `isInfixOf`)) (lines ir))
      checkStToIO label prog expectJoinRec = do
        let coreOpt = Core.optimizeCore IS.empty prog
        case Core.coreLint coreOpt of
          T.Left err -> fail (label ++ ": CoreLint failed: " ++ H.unpack err)
          T.Right () -> pure ()
        case Codegen.generateCoreLinted B.NoStaticBindings M.empty "" [] True Codegen.recursiveWorkerAliases True S.empty cs M.empty coreOpt of
          T.Left err -> fail (label ++ ": generateCoreLinted failed: " ++ H.unpack err)
          T.Right (_, chunks, _, _) -> do
            let ir = unlines (map H.unpack chunks)
            check (label ++ ": defines @mlf.st.io. callback") True (hasStToIOCallbackDef ir)
            check (label ++ ": calls @mlf_native_io_value with @mlf.st.io. callback") True (hasNativeIOCallbackCall ir)
            when expectJoinRec $ do
              check (label ++ ": emits joinrec. loop branch") True (hasJoinRecBranch ir)
              check (label ++ ": eliminates @mlf_execute_st_lazy fallback in unified executeSTCore") False (hasExecuteStLazyCall ir)
        case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty prog of
          T.Left err -> fail (label ++ ": generatePreparedProgramWithStaticFamiliesFacts failed: " ++ H.unpack err)
          T.Right (_, chunks) -> do
            let ir = unlines (map H.unpack chunks)
            check (label ++ " (prepared): defines @mlf.st.io. callback") True (hasStToIOCallbackDef ir)
            check (label ++ " (prepared): calls @mlf_native_io_value with @mlf.st.io. callback") True (hasNativeIOCallbackCall ir)
            when expectJoinRec $ do
              check (label ++ " (prepared): emits joinrec. loop branch") True (hasJoinRecBranch ir)
              check (label ++ " (prepared): eliminates @mlf_execute_st_lazy fallback in unified executeSTCore") False (hasExecuteStLazyCall ir)
              -- Negative control: dropping call sites while preserving declare lines must fail the checks.
              let noIoCall = dropMatchingLines "call ptr @mlf_native_io_value(" ir
              check (label ++ " (neg-ctrl): declare alone retains @mlf_native_io_value") True ("declare dso_local ptr @mlf_native_io_value(" `isInfixOf` noIoCall)
              check (label ++ " (neg-ctrl): declare alone rejected by hasNativeIOCallbackCall") False (hasNativeIOCallbackCall noIoCall)
      -- (1) Lazy construction: let act = stToIO (panic "never") in seq act 42
      actName = T.XName 2001 "act"
      lazyConstructProg =
        IR.CLet actName IR.RepPtr (stToIOApp (prim T.PPanic [strLit "never"]))
          (IR.mkSeqCore IR.RepPtr (IR.CVar actName) (intLit 42))
      -- (2) Ignored bottom return: stToIO (letrec loop n = if n == 0 then stReturn (panic "boom") else loop (n-1) in loop 2) >>= \_ -> printInt 99
      mkLoop fId nId baseExpr =
        let fN = T.XName fId "loop"
            nN = T.XName nId "n"
        in IR.CLetRec
             [ ( fN,
                 IR.RepPtr,
                 lamE nN
                   (prim T.PIfThenElse
                     [ prim T.PEqInt [IR.CVar nN, intLit 0],
                       baseExpr,
                       appE (IR.CVar fN) (prim T.PSubInt [IR.CVar nN, intLit 1])
                     ])
               )
             ]
             (appE (IR.CVar fN) (intLit 2))
      ignArg = T.XName 2012 "ignored"
      ignoredBottomProg =
        ioBind
          (stToIOApp (mkLoop 2010 2011 (stRet (prim T.PPanic [strLit "boom"]))))
          (lamE ignArg (appE (IR.CPrim T.PPrintInt) (intLit 99)))
      -- (3) Direct recursive loop: stToIO (letrec loop n = if n == 0 then stReturn 7 else loop (n-1) in loop 2) >>= printInt
      printArg = T.XName 2022 "res"
      directLoopProg =
        ioBind
          (stToIOApp (mkLoop 2020 2021 (stRet (intLit 7))))
          (lamE printArg (appE (IR.CPrim T.PPrintInt) (IR.CVar printArg)))
      -- (4) Nested stBind with JoinPure loop inside stToIO
      xBind = T.XName 2032 "x"
      yBind = T.XName 2033 "y"
      nestedBindProg =
        ioBind
          (stToIOApp
            (stBind
              (mkLoop 2030 2031 (stRet (intLit 3)))
              (lamE xBind (stBind (stRet (prim T.PAddInt [IR.CVar xBind, intLit 4])) (lamE yBind (stRet (IR.CVar yBind)))))))
          (lamE printArg (appE (IR.CPrim T.PPrintInt) (IR.CVar printArg)))
  -- Scenario (1): lazy construction must wrap panic inside @mlf.st.io. callback
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty lazyConstructProg of
    T.Left err -> fail ("stToIO lazyConstructProg failed: " ++ H.unpack err)
    T.Right (entry, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          noIoCall = dropMatchingLines "call ptr @mlf_native_io_value(" ir
      check "stToIO lazyConstructProg emits non-empty entry" False (null (H.unpack entry))
      check "stToIO lazyConstructProg defines @mlf.st.io. callback" True (hasStToIOCallbackDef ir)
      check "stToIO lazyConstructProg calls @mlf_native_io_value with @mlf.st.io. callback" True (hasNativeIOCallbackCall ir)
      check "stToIO lazyConstructProg (neg-ctrl): declare alone rejected by hasNativeIOCallbackCall" False (hasNativeIOCallbackCall noIoCall)
  checkStToIO "stToIO ignored-bottom-return" ignoredBottomProg True
  checkStToIO "stToIO direct-recursive-loop" directLoopProg True
  checkStToIO "stToIO nested-stBind-loop" nestedBindProg True

withTempCache :: String -> (FilePath -> IO a) -> IO a
withTempCache tag action =
  bracket
    (do base <- getTemporaryDirectory
        (stamp, handle) <- openBinaryTempFile base ("mlf-llvm-cache-" ++ tag ++ "-")
        hClose handle
        pure stamp)
    (\stamp -> do
       stampExists <- doesFileExist stamp
       when stampExists (removeFile stamp))
    (\stamp ->
       bracket
         (let dir = stamp ++ ".d" in createDirectory dir >> pure dir)
         (\dir -> do
            dirExists <- doesDirectoryExist dir
            when dirExists (removeDirectoryRecursive dir))
         action)

m25bV2AstraAuditChecks :: IO ()
m25bV2AstraAuditChecks = do
  -- Helpers matching #12 state.valid.* same-slot/same-value write-barrier audit.
  let parseStateStore :: String -> Maybe (String, String)
      parseStateStore line = do
        afterStore <- stripPrefix "  store ptr " line
        let (val, rest) = break (== ',') afterStore
        afterComma <- stripPrefix ", ptr " rest
        let (slot, tailStr) = break (== ',') afterComma
        if tailStr == ", align 8, !tbaa !4" && not (null val) && not (null slot)
          then Just (val, slot)
          else Nothing
      matchesStateWb :: String -> String -> String -> Bool
      matchesStateWb slot val line =
        "  call void @mlf.wb.slot(ptr " `isPrefixOf` line
          && (", ptr " ++ slot ++ ", ptr " ++ val ++ ")") `isSuffixOf` line
      isBlockLabel :: String -> Bool
      isBlockLabel line = not (null line) && not (" " `isPrefixOf` line) && last line == ':'
      llvmFunctionBlocks :: String -> [String]
      llvmFunctionBlocks text = go (lines text)
        where
          go [] = []
          go (l : ls)
            | "define " `isPrefixOf` l =
                let (body, rest) = break (== "}") ls
                 in case rest of
                      ("}" : after) -> unlines (l : body ++ ["}"]) : go after
                      _ -> [unlines (l : body)]
            | otherwise = go ls
      findStateValidFn :: String -> Maybe String
      findStateValidFn ir = find ("state.valid." `isInfixOf`) (llvmFunctionBlocks ir)
      hasStateValidStore :: String -> Bool
      hasStateValidStore text = go False (lines text)
        where
          go _ [] = False
          go inValid (l : ls)
            | "state.valid." `isPrefixOf` l = go True ls
            | isBlockLabel l = go False ls
            | inValid =
                case parseStateStore l of
                  Just _ -> True
                  Nothing -> go True ls
            | otherwise = go False ls
      hasStateValidWriteBarrier :: String -> Bool
      hasStateValidWriteBarrier text = go False (lines text)
        where
          go _ [] = False
          go inValid (l : ls)
            | "state.valid." `isPrefixOf` l = go True ls
            | isBlockLabel l = go False ls
            | inValid =
                case (parseStateStore l, ls) of
                  (Just (val, slot), l2 : _) | matchesStateWb slot val l2 -> True
                  _ -> go True ls
            | otherwise = go False ls
      stripStateValidWriteBarrier :: String -> String
      stripStateValidWriteBarrier text = unlines (go False (lines text))
        where
          go _ [] = []
          go inValid (l : ls)
            | "state.valid." `isPrefixOf` l = l : go True ls
            | isBlockLabel l = l : go False ls
            | inValid =
                case (parseStateStore l, ls) of
                  (Just (val, slot), l2 : rest)
                    | matchesStateWb slot val l2 -> l : go True rest
                  _ -> l : go True ls
            | otherwise = l : go False ls
      isJoinEntryLabel :: String -> Bool
      isJoinEntryLabel line =
        case stripPrefix "join." line of
          Just rest
            | not (null rest) && last rest == ':' ->
                let digits = init rest
                 in not (null digits) && all (\c -> c >= '0' && c <= '9') digits
          _ -> False
      hasJoinBlockPhi :: String -> Bool
      hasJoinBlockPhi text = go False (lines text)
        where
          go _ [] = False
          go inJoin (l : ls)
            | isJoinEntryLabel l = go True ls
            | isBlockLabel l = go False ls
            | inJoin && ("  %jp." `isPrefixOf` l) && (" = phi ptr " `isInfixOf` l) = True
            | otherwise = go inJoin ls

      -- 1. P0: ScalarHint.exprHintExit on CJoin / CJoinRec (N | S Int) + 2 positive controls.
      mCs = M.fromList H.v_compareString [("N", (0, 0)), ("S", (1, 1)), ("Pair", (2, 2))]
      mFam = Codegen.familyExhaustiveness [["N", "S"], ["Pair"]]
      flagN = name 3101
      flag2N = name 3108
      argN = name 3102
      joinN = name 3103
      joinParam = name 3104
      valBind = name 3105
      arrBind = name 3106
      ignBind = name 3107
      wrapWrite valExpr =
        lamE flagN
          (lamE flag2N
            (lamE argN
              (prim T.PRunST
                [ prim T.PSTBind
                    [ prim T.PNewSTArray [intLit 1, IR.CCon "N"],
                      lamE arrBind
                        (letE valBind valExpr
                          (IR.mkSeqCore IR.RepPtr (IR.CVar valBind)
                            (prim T.PSTBind
                              [ prim T.PWriteSTArray [IR.CVar arrBind, intLit 0, IR.CVar valBind],
                                lamE ignBind (prim T.PReadSTArray [IR.CVar arrBind, intLit 0])
                              ])))
                    ]
                ])))
      -- Two jump sites + live joinParam prevent Core.hs:1781-84 single-use join inlining,
      -- guaranteeing a real join phi alongside the dynamic S bypass.
      cjoinMixedVal =
        IR.CJoin IR.JoinPure joinN [(IR.RepPtr, joinParam)]
          (IR.mkSeqCore IR.RepPtr (IR.CVar joinParam) (IR.CCon "N"))
          (prim T.PIfThenElse
            [ IR.CVar flagN,
              IR.CJump joinN [IR.CVar argN],
              prim T.PIfThenElse
                [ IR.CVar flag2N,
                  IR.CJump joinN [intLit 0],
                  appE (IR.CCon "S") (IR.CVar argN)
                ]
            ])
      cjoinRecMixedVal =
        IR.CJoinRec IR.JoinPure
          [ ( joinN,
              [(IR.RepPtr, joinParam)],
              prim T.PIfThenElse
                [ prim T.PEqInt [IR.CVar joinParam, intLit 0],
                  IR.CCon "N",
                  IR.CJump joinN [prim T.PSubInt [IR.CVar joinParam, intLit 1]]
                ]
            )
          ]
          (prim T.PIfThenElse
            [ IR.CVar flagN,
              IR.CJump joinN [IR.CVar argN],
              appE (IR.CCon "S") (IR.CVar argN)
            ])
      cjoinAllNVal =
        IR.CJoin IR.JoinPure joinN [(IR.RepPtr, joinParam)]
          (IR.mkSeqCore IR.RepPtr (IR.CVar joinParam) (IR.CCon "N"))
          (prim T.PIfThenElse
            [ IR.CVar flagN,
              IR.CJump joinN [IR.CVar argN],
              prim T.PIfThenElse
                [ IR.CVar flag2N,
                  IR.CJump joinN [intLit 0],
                  IR.CCon "N"
                ]
            ])
      emitWriteProg prog =
        let hints = SH.inferErasedHints mCs mFam IM.empty prog
            facts = WW.CodegenFacts CF.emptyFacts IM.empty hints
         in Codegen.generatePreparedProgramWithStaticFamiliesFacts facts B.NoStaticBindings M.empty True S.empty mCs M.empty prog

  check "M2.5b v3 P0a exprHint rejects CJoin N|S with direct S exit" True
    (case SH.exprHint mCs mFam IM.empty cjoinMixedVal of { T.Nothing -> True; T.Just _ -> False })
  case emitWriteProg (wrapWrite cjoinMixedVal) of
    T.Left err -> fail ("M2.5b v3 P0a CJoin codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case findStateValidFn ir of
        Nothing -> fail "M2.5b v3 P0a CJoin missing state.valid.* function block"
        Just fnIr -> do
          check "M2.5b v5 P0a CJoin N|S keeps %jp. phi ptr inside join.<n>: block of same function" True
            (hasJoinBlockPhi fnIr)
          check "M2.5b v5 neg-ctrl: hasJoinBlockPhi rejects join.exit.7 %jout.8 phi ptr" False
            (hasJoinBlockPhi "join.exit.7:\n  %jout.8 = phi ptr [ %a, %b ]\n")
          check "M2.5b v3 P0a CJoin N|S emits state.valid target slot store" True
            (hasStateValidStore fnIr)
          check "M2.5b v3 P0a CJoin N|S direct S exit preserves state.valid @mlf.wb.slot(" True
            (hasStateValidWriteBarrier fnIr)
          check "M2.5b v3 P0a negative control: stripping state.valid WB fails predicate" False
            (hasStateValidWriteBarrier (stripStateValidWriteBarrier fnIr))

  check "M2.5b v3 P0b exprHint rejects CJoinRec N|S with non-recursive direct S exit" True
    (case SH.exprHint mCs mFam IM.empty cjoinRecMixedVal of { T.Nothing -> True; T.Just _ -> False })
  case emitWriteProg (wrapWrite cjoinRecMixedVal) of
    T.Left err -> fail ("M2.5b v3 P0b CJoinRec codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case findStateValidFn ir of
        Nothing -> fail "M2.5b v3 P0b CJoinRec missing state.valid.* function block"
        Just fnIr -> do
          check "M2.5b v3 P0b CJoinRec N|S keeps joinrec. block in same function" True
            ("joinrec." `isInfixOf` fnIr)
          check "M2.5b v3 P0b CJoinRec N|S emits state.valid target slot store" True
            (hasStateValidStore fnIr)
          check "M2.5b v3 P0b CJoinRec N|S direct S exit preserves state.valid @mlf.wb.slot(" True
            (hasStateValidWriteBarrier fnIr)
          check "M2.5b v3 P0b negative control: stripping state.valid WB fails predicate" False
            (hasStateValidWriteBarrier (stripStateValidWriteBarrier fnIr))

  check "M2.5b v3 P0 pos-ctrl: all-N CJoin retains HintImmCtor" True
    (case SH.exprHint mCs mFam IM.empty cjoinAllNVal of
       T.Just SH.HintImmCtor -> True
       _ -> False)
  case emitWriteProg (wrapWrite cjoinAllNVal) of
    T.Left err -> fail ("M2.5b v3 P0 all-N CJoin codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case findStateValidFn ir of
        Nothing -> fail "M2.5b v3 P0 all-N CJoin missing state.valid.* function block"
        Just fnIr -> do
          check "M2.5b v5 P0 pos-ctrl: all-N CJoin keeps %jp. phi ptr inside join.<n>: block of same function" True
            (hasJoinBlockPhi fnIr)
          check "M2.5b v3 P0 pos-ctrl: all-N CJoin emits state.valid target slot store" True
            (hasStateValidStore fnIr)
          check "M2.5b v3 P0 pos-ctrl: all-N CJoin still elides state.valid @mlf.wb.slot(" False
            (hasStateValidWriteBarrier fnIr)

  -- Positive control 2: contified Double loop CJoinRec placed directly inside loopFn
  -- preserves ReturnDouble unboxing (`define private double @mlf.result.` + `joinrec.` in same function).
  let loopFn = name 3120
      loopN = name 3121
      loopAcc = name 3122
      loopJoin = name 3123
      loopK = name 3124
      loopD = name 3125
      contifiedDoubleBody =
        IR.CJoinRec IR.JoinPure
          [ ( loopJoin,
              [(IR.RepInt, loopK), (IR.RepDouble, loopD)],
              prim T.PIfThenElse
                [ prim T.PEqInt [IR.CVar loopK, intLit 0],
                  IR.CVar loopD,
                  IR.CJump loopJoin
                    [ prim T.PSubInt [IR.CVar loopK, intLit 1],
                      prim T.PAddDouble [IR.CVar loopD, dblLit 1.0]
                    ]
                ]
            )
          ]
          (IR.CJump loopJoin [IR.CVar loopN, IR.CVar loopAcc])
      doubleLoopHints = IM.singleton 3125 SH.HintDouble
      doubleLoopProg =
        IR.CLetRec
          [ ( loopFn,
              IR.RepPtr,
              IR.CLam loopN IR.RepInt
                (IR.CLam loopAcc IR.RepDouble contifiedDoubleBody)
            )
          ]
          (appE (appE (IR.CCon "Pair") (IR.CVar loopFn)) (IR.CVar loopFn))
      dlHints = SH.inferErasedHints mCs mFam IM.empty doubleLoopProg
      dlFacts = WW.CodegenFacts CF.emptyFacts IM.empty dlHints
  check "M2.5b v3 P0 pos-ctrl: contified Double CJoinRec retains HintDouble" True
    (case SH.exprHint mCs mFam doubleLoopHints contifiedDoubleBody of
       T.Just SH.HintDouble -> True
       _ -> False)
  check "M2.5b v3 P0 pos-ctrl: contified Double CJoinRec retains canUnboxDoubleReturn" True
    (SH.canUnboxDoubleReturn mCs mFam doubleLoopHints contifiedDoubleBody)
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts dlFacts B.NoStaticBindings M.empty True S.empty mCs M.empty doubleLoopProg of
    T.Left err -> fail ("M2.5b v3 P0 Double loop codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case find ("define private double @mlf.result." `isPrefixOf`) (llvmFunctionBlocks ir) of
        Nothing -> fail "M2.5b v3 P0 pos-ctrl: missing define private double @mlf.result. for contified Double CJoinRec"
        Just fnIr ->
          check "M2.5b v3 P0 pos-ctrl: same double @mlf.result. function contains joinrec." True
            ("joinrec." `isInfixOf` fnIr)

  let runEmitChecked dir checked = do
        res <- CrateCodegen.emitChecked (H.literal dir) False checked
        case res of
          T.Left err -> fail ("emitChecked failed: " ++ H.unpack err)
          T.Right ok -> pure ok
      runEmitCrateChecked dir checked = do
        res <- CrateCodegen.emitCrateChecked (H.literal dir) False checked
        case res of
          T.Left err -> fail ("emitCrateChecked failed: " ++ H.unpack err)
          T.Right ok -> pure ok
      joinChunks = concatMap H.unpack

  -- P1 #1 regression: unique directories per invocation + never touches pre-existing sibling dir.
  withTempCache "p1-sentinel" $ \sentinelDir -> do
    let sentinelFile = sentinelDir ++ "/keep.txt"
    writeFile sentinelFile "untouched"
    withTempCache "p1-sentinel" $ \dir1 ->
      withTempCache "p1-sentinel" $ \dir2 -> do
        check "M2.5b v3 P1 #1 concurrent withTempCache creates distinct dirs (dir1 /= dir2)" False (dir1 == dir2)
        check "M2.5b v3 P1 #1 concurrent withTempCache does not collide with sentinel" False (dir1 == sentinelDir || dir2 == sentinelDir)
    stillThere <- doesFileExist sentinelFile
    check "M2.5b v3 P1 #1 pre-existing sentinel file remains untouched" True stillThere

  -- 2. P1 #1: Generic `data Chain a = Done a | More (Chain a)`, T = Double vs T = Int
  --    with Pair f f escape keeping recursive worker; check checkedInputKey, crateInputKey,
  --    preparedKey separation AND bidirectional cold/warm emitChecked & emitCrateChecked!
  let pairDecl = T.DataDecl "Pair" ["a", "b"] [T.ConstructorDecl "Pair" [T.Parameter "a", T.Parameter "b"]]
      chainDecl =
        T.DataDecl "Chain" ["a"]
          [ T.ConstructorDecl "Done" [T.Parameter "a"],
            T.ConstructorDecl "More" [T.Applied "Chain" [T.Parameter "a"]]
          ]
      tInt = T.XCon "Int" []
      tDouble = T.XCon "Double" []
      mkChainTerm elemTy =
        let fN = name 3201
            cN = name 3202
            xN = name 3203
            nextN = name 3204
            chainTy = T.XCon "Chain" [elemTy]
            fnTy = T.XArrow chainTy elemTy
         in T.XWithData [chainDecl, pairDecl]
              (T.XLetRec
                [ ( fN,
                    fnTy,
                    T.XAbs cN chainTy
                      (T.XCase (T.XVarTerm cN) elemTy
                        [ T.XAlternative (T.XConstructorPattern "Done" [T.Just xN]) (T.XVarTerm xN),
                          T.XAlternative (T.XConstructorPattern "More" [T.Just nextN])
                            (T.XApp (T.XVarTerm fN) (T.XVarTerm nextN))
                        ])
                  )
                ]
                (T.XApp (T.XApp (T.XConstructor "Pair" [fnTy, fnTy]) (T.XVarTerm fN)) (T.XVarTerm fN)))
  case (Checked.check (mkChainTerm tDouble), Checked.check (mkChainTerm tInt)) of
    (T.Right cD, T.Right cI) -> do
      case (LLVM.checkedInputKey False cD, LLVM.checkedInputKey False cI) of
        (T.Right kD, T.Right kI) ->
          check "M2.5b v2 P1 #1 Chain Double vs Int separates checkedInputKey" False (kD == kI)
        _ -> fail "M2.5b v2 P1 #1 checkedInputKey failed"
      case (LLVM.crateInputKey False cD, LLVM.crateInputKey False cI) of
        (T.Right kD, T.Right kI) ->
          check "M2.5b v2 P1 #1 Chain Double vs Int separates crateInputKey" False (kD == kI)
        _ -> fail "M2.5b v2 P1 #1 crateInputKey failed"
      case (LLVM.prepareChecked False cD, LLVM.prepareChecked False cI) of
        (T.Right pD, T.Right pI) ->
          check "M2.5b v2 P1 #1 Chain Double vs Int separates preparedKey" False
            (LLVM.preparedKey pD == LLVM.preparedKey pI)
        _ -> fail "M2.5b v2 P1 #1 prepareChecked failed"
      (coldD, coldI) <-
        case (LLVM.emitCheckedChunks False cD, LLVM.emitCheckedChunks False cI) of
          (T.Right irD, T.Right irI) -> pure (joinChunks irD, joinChunks irI)
          _ -> fail "M2.5b v2 P1 #1 cold emitCheckedChunks failed"
      check "M2.5b v2 P1 #1 cold Chain Double emits double @mlf.result" True
        ("define private double @mlf.result." `isInfixOf` coldD)
      check "M2.5b v2 P1 #1 cold Chain Int does not emit double @mlf.result" False
        ("define private double @mlf.result." `isInfixOf` coldI)
      check "M2.5b v2 P1 #1 cold Chain Int defines boxed ptr @mlf.worker" True
        ("define private ptr @mlf.worker." `isInfixOf` coldI)
      check "M2.5b v2 P1 #1 cold Chain Double vs Int emitted LLVM differs" False (coldD == coldI)
      withTempCache "p1-chain-d-then-i" $ \dir -> do
        r1 <- runEmitChecked dir cD
        r2 <- runEmitChecked dir cI
        check "M2.5b v2 P1 #1 emitChecked Double->Int: Double matches cold" coldD (joinChunks (CrateCodegen.codeChunks r1))
        check "M2.5b v2 P1 #1 emitChecked Double->Int: Int not inputReused" False (CrateCodegen.inputReused r2)
        check "M2.5b v2 P1 #1 emitChecked Double->Int: Int not optimizedReused" False (CrateCodegen.optimizedReused r2)
        check "M2.5b v2 P1 #1 emitChecked Double->Int: Int matches cold" coldI (joinChunks (CrateCodegen.codeChunks r2))
      withTempCache "p1-chain-i-then-d" $ \dir -> do
        r1 <- runEmitChecked dir cI
        r2 <- runEmitChecked dir cD
        check "M2.5b v2 P1 #1 emitChecked Int->Double: Int matches cold" coldI (joinChunks (CrateCodegen.codeChunks r1))
        check "M2.5b v2 P1 #1 emitChecked Int->Double: Double not inputReused" False (CrateCodegen.inputReused r2)
        check "M2.5b v2 P1 #1 emitChecked Int->Double: Double not optimizedReused" False (CrateCodegen.optimizedReused r2)
        check "M2.5b v2 P1 #1 emitChecked Int->Double: Double matches cold" coldD (joinChunks (CrateCodegen.codeChunks r2))
      withTempCache "p1-crate-d-then-i" $ \dir -> do
        r1 <- runEmitCrateChecked dir cD
        r2 <- runEmitCrateChecked dir cI
        check "M2.5b v2 P1 #1 emitCrateChecked Double->Int: Double matches cold" coldD (joinChunks (CrateCodegen.codeChunks r1))
        check "M2.5b v2 P1 #1 emitCrateChecked Double->Int: Int not inputReused" False (CrateCodegen.inputReused r2)
        check "M2.5b v2 P1 #1 emitCrateChecked Double->Int: Int matches cold" coldI (joinChunks (CrateCodegen.codeChunks r2))
      withTempCache "p1-crate-i-then-d" $ \dir -> do
        r1 <- runEmitCrateChecked dir cI
        r2 <- runEmitCrateChecked dir cD
        check "M2.5b v2 P1 #1 emitCrateChecked Int->Double: Int matches cold" coldI (joinChunks (CrateCodegen.codeChunks r1))
        check "M2.5b v2 P1 #1 emitCrateChecked Int->Double: Double not inputReused" False (CrateCodegen.inputReused r2)
        check "M2.5b v2 P1 #1 emitCrateChecked Int->Double: Double matches cold" coldD (joinChunks (CrateCodegen.codeChunks r2))
    (T.Left err, _) -> fail ("M2.5b v2 P1 #1 Checked.check Chain Double failed: " ++ H.unpack err)
    (_, T.Left err) -> fail ("M2.5b v2 P1 #1 Checked.check Chain Int failed: " ++ H.unpack err)

  -- 3. P1 #2: Sibling binder ID collision (`yN = xN = name 1140`) Int vs Double + alpha-equiv `yN = 1141`.
  let tIntFn = T.XArrow tInt tInt
      mkIdPairTermWith yId t2 =
        let xN = name 1140
            yN = name yId
         in T.XWithData [pairDecl]
              (T.XApp
                (T.XApp (T.XConstructor "Pair" [tIntFn, T.XArrow t2 t2])
                  (T.XAbs xN tInt (T.XVarTerm xN)))
                (T.XAbs yN t2 (T.XVarTerm yN)))
  case (Checked.check (mkIdPairTermWith 1140 tInt), Checked.check (mkIdPairTermWith 1140 tDouble), Checked.check (mkIdPairTermWith 1141 tDouble)) of
    (T.Right cSameI, T.Right cSameD, T.Right cAlphaD) -> do
      case (LLVM.checkedInputKey False cSameI, LLVM.checkedInputKey False cSameD, LLVM.checkedInputKey False cAlphaD) of
        (T.Right kSameI, T.Right kSameD, T.Right kAlphaD) -> do
          check "M2.5b v2 P1 #2 colliding ID 1140 Int vs Double separates checkedInputKey" False (kSameI == kSameD)
          check "M2.5b v2 P1 #2 colliding ID 1140 Double == alpha-equiv ID 1141 Double checkedInputKey"
            (H.unpack kSameD) (H.unpack kAlphaD)
        _ -> fail "M2.5b v2 P1 #2 checkedInputKey failed"
      (coldI, coldD) <-
        case (LLVM.emitCheckedChunks False cSameI, LLVM.emitCheckedChunks False cSameD) of
          (T.Right irI, T.Right irD) -> pure (joinChunks irI, joinChunks irD)
          _ -> fail "M2.5b v2 P1 #2 cold emitCheckedChunks failed"
      withTempCache "p1-id-i-then-d" $ \dir -> do
        r1 <- runEmitChecked dir cSameI
        r2 <- runEmitChecked dir cSameD
        r3 <- runEmitChecked dir cAlphaD
        check "M2.5b v2 P1 #2 Int->Double: Int matches cold" coldI (joinChunks (CrateCodegen.codeChunks r1))
        check "M2.5b v2 P1 #2 Int->Double: Double not inputReused" False (CrateCodegen.inputReused r2)
        check "M2.5b v2 P1 #2 Int->Double: Double matches cold" coldD (joinChunks (CrateCodegen.codeChunks r2))
        check "M2.5b v2 P1 #2 alpha-equiv yN=1141 Double hits inputReused" True (CrateCodegen.inputReused r3)
        check "M2.5b v2 P1 #2 alpha-equiv yN=1141 Double matches cold" coldD (joinChunks (CrateCodegen.codeChunks r3))
      withTempCache "p1-id-d-then-i" $ \dir -> do
        r1 <- runEmitChecked dir cSameD
        r2 <- runEmitChecked dir cSameI
        check "M2.5b v2 P1 #2 Double->Int: Double matches cold" coldD (joinChunks (CrateCodegen.codeChunks r1))
        check "M2.5b v2 P1 #2 Double->Int: Int not inputReused" False (CrateCodegen.inputReused r2)
        check "M2.5b v2 P1 #2 Double->Int: Int matches cold" coldI (joinChunks (CrateCodegen.codeChunks r2))
    (T.Left err, _, _) -> fail ("M2.5b v2 P1 #2 Checked.check cSameI failed: " ++ H.unpack err)
    (_, T.Left err, _) -> fail ("M2.5b v2 P1 #2 Checked.check cSameD failed: " ++ H.unpack err)
    (_, _, T.Left err) -> fail ("M2.5b v2 P1 #2 Checked.check cAlphaD failed: " ++ H.unpack err)

  -- 4. v3 P1 #2: 30-node fallthrough sharing (Int vs Bool without WriteSTArray/Double)
  --    matches LLVM.hs cache key symmetry: E_Int and E_Bool both share join.fail,
  --    emit byte-identical cold LLVM IR, and warm emitChecked/emitCrateChecked equal cold.
  let tBool = T.XCon "Bool" []
      tvA = T.XTyVar 3300
      tyA = T.XVar tvA
      tPolyF = T.XForall tvA T.XBot (T.XArrow (T.XArrow tyA tyA) tInt)
      hasJoinFailCore :: IR.CoreExpr -> Bool
      hasJoinFailCore expr =
        case expr of
          IR.CJoin _ (T.XName _ label) _ rhs body ->
            H.unpack label == "join.fail" || hasJoinFailCore rhs || hasJoinFailCore body
          IR.CJoinRec _ defs body ->
            any (\(_, _, rhs) -> hasJoinFailCore rhs) defs || hasJoinFailCore body
          IR.CLam _ _ body -> hasJoinFailCore body
          IR.CApp f a -> hasJoinFailCore f || hasJoinFailCore a
          IR.CLet _ _ rhs body -> hasJoinFailCore rhs || hasJoinFailCore body
          IR.CLetRec defs body ->
            any (\(_, _, rhs) -> hasJoinFailCore rhs) defs || hasJoinFailCore body
          IR.CJump _ args -> any hasJoinFailCore args
          IR.CCase scrut _ _ alts ->
            hasJoinFailCore scrut || any (\(IR.CoreAlt _ b) -> hasJoinFailCore b) alts
          _ -> False
      mkFallthroughTerm tySecond =
        let pN = name 3301
            qN = name 3302
            gN = name 3303
            fN = name 3304
            x1N = name 3305
            x2N = name 3306
            applyG13 e = iterate (T.XApp (T.XVarTerm gN)) e !! 13
            mkBranch xN ty =
              applyG13
                (T.XApp
                  (T.XTypeApp (T.XVarTerm fN) (T.XThen (T.XInner (T.XBottom ty)) T.XElim))
                  (T.XAbs xN ty (T.XVarTerm xN)))
            ifInt cond yes no =
              T.XApp (T.XApp (T.XApp (T.XPrimitive T.PIfThenElse [tInt]) cond) yes) no
         in T.XAbs pN tBool
              (T.XAbs qN tBool
                (T.XAbs gN tIntFn
                  (T.XAbs fN tPolyF
                    (ifInt (T.XVarTerm pN)
                      (ifInt (T.XVarTerm qN) (T.XIntTerm 0) (mkBranch x1N tInt))
                      (mkBranch x2N tySecond)))))
      ftIntTerm = mkFallthroughTerm tInt
      ftBoolTerm = mkFallthroughTerm tBool
      ftDoubleTerm = mkFallthroughTerm tDouble
  check "M2.5b v3 P1 #2 Core.optimizeCore shares join.fail on E_Int/E_Int" True
    (hasJoinFailCore (Core.optimizeCore IS.empty (X.erase ftIntTerm)))
  check "M2.5b v3 P1 #2 Core.optimizeCore shares join.fail on E_Int/E_Bool (no WriteSTArray)" True
    (hasJoinFailCore (Core.optimizeCore IS.empty (X.erase ftBoolTerm)))
  case (Checked.check ftIntTerm, Checked.check ftBoolTerm, Checked.check ftDoubleTerm) of
    (T.Right cFtI, T.Right cFtB, T.Right cFtD) -> do
      case (LLVM.checkedInputKey False cFtI, LLVM.checkedInputKey False cFtB, LLVM.checkedInputKey False cFtD) of
        (T.Right kI, T.Right kB, T.Right kD) -> do
          check "M2.5b v3 P1 #2 fallthrough E_Int == E_Bool checkedInputKey (preserves annotationReuse)"
            (H.unpack kI) (H.unpack kB)
          check "M2.5b v3 P1 #2 fallthrough E_Int /= E_Double checkedInputKey (Double positive control)"
            False (kI == kD)
        _ -> fail "M2.5b v3 P1 #2 checkedInputKey failed"
      case (LLVM.crateInputKey False cFtI, LLVM.crateInputKey False cFtB) of
        (T.Right kI, T.Right kB) ->
          check "M2.5b v3 P1 #2 fallthrough E_Int == E_Bool crateInputKey"
            (H.unpack kI) (H.unpack kB)
        _ -> fail "M2.5b v3 P1 #2 crateInputKey failed"
      (coldFtI, coldFtB) <-
        case (LLVM.emitCheckedChunks False cFtI, LLVM.emitCheckedChunks False cFtB) of
          (T.Right irI, T.Right irB) -> pure (joinChunks irI, joinChunks irB)
          _ -> fail "M2.5b v3 P1 #2 cold emitCheckedChunks failed"
      check "M2.5b v3 P1 #2 cold E_Int LLVM contains join. block" True ("\njoin." `isInfixOf` coldFtI)
      check "M2.5b v3 P1 #2 cold E_Bool LLVM contains join. block" True ("\njoin." `isInfixOf` coldFtB)
      check "M2.5b v3 P1 #2 cold E_Int == cold E_Bool LLVM byte-for-byte" coldFtI coldFtB
      withTempCache "p1-ft-i-then-b" $ \dir -> do
        r1 <- runEmitChecked dir cFtI
        r2 <- runEmitChecked dir cFtB
        check "M2.5b v3 P1 #2 emitChecked Int->Bool: Int matches cold" coldFtI (joinChunks (CrateCodegen.codeChunks r1))
        check "M2.5b v3 P1 #2 emitChecked Int->Bool: Bool hits inputReused" True (CrateCodegen.inputReused r2)
        check "M2.5b v3 P1 #2 emitChecked Int->Bool: Bool matches own cold" coldFtB (joinChunks (CrateCodegen.codeChunks r2))
      withTempCache "p1-ft-b-then-i" $ \dir -> do
        r1 <- runEmitChecked dir cFtB
        r2 <- runEmitChecked dir cFtI
        check "M2.5b v3 P1 #2 emitChecked Bool->Int: Bool matches cold" coldFtB (joinChunks (CrateCodegen.codeChunks r1))
        check "M2.5b v3 P1 #2 emitChecked Bool->Int: Int hits inputReused" True (CrateCodegen.inputReused r2)
        check "M2.5b v3 P1 #2 emitChecked Bool->Int: Int matches own cold" coldFtI (joinChunks (CrateCodegen.codeChunks r2))
      withTempCache "p1-ft-crate-i-then-b" $ \dir -> do
        r1 <- runEmitCrateChecked dir cFtI
        r2 <- runEmitCrateChecked dir cFtB
        check "M2.5b v3 P1 #2 emitCrateChecked Int->Bool: Int matches cold" coldFtI (joinChunks (CrateCodegen.codeChunks r1))
        check "M2.5b v3 P1 #2 emitCrateChecked Int->Bool: Bool hits inputReused" True (CrateCodegen.inputReused r2)
        check "M2.5b v3 P1 #2 emitCrateChecked Int->Bool: Bool matches own cold" coldFtB (joinChunks (CrateCodegen.codeChunks r2))
      withTempCache "p1-ft-crate-b-then-i" $ \dir -> do
        r1 <- runEmitCrateChecked dir cFtB
        r2 <- runEmitCrateChecked dir cFtI
        check "M2.5b v3 P1 #2 emitCrateChecked Bool->Int: Bool matches cold" coldFtB (joinChunks (CrateCodegen.codeChunks r1))
        check "M2.5b v3 P1 #2 emitCrateChecked Bool->Int: Int hits inputReused" True (CrateCodegen.inputReused r2)
        check "M2.5b v3 P1 #2 emitCrateChecked Bool->Int: Int matches own cold" coldFtI (joinChunks (CrateCodegen.codeChunks r2))
    (T.Left err, _, _) -> fail ("M2.5b v3 P1 #2 Checked.check ftIntTerm failed: " ++ H.unpack err)
    (_, T.Left err, _) -> fail ("M2.5b v3 P1 #2 Checked.check ftBoolTerm failed: " ++ H.unpack err)
    (_, _, T.Left err) -> fail ("M2.5b v3 P1 #2 Checked.check ftDoubleTerm failed: " ++ H.unpack err)

wave4aChecks :: IO ()
wave4aChecks = do
  -- 1. DirectImportUse over-application + A.barrierAfter + shadowing + arity<=0
  let imp = name 9001
      a = name 9002
      b = name 9003
      c = name 9004
      fName = name 9005
      gName = name 9006
      hName = name 9007
      overAppBody = IR.mkApp (IR.CVar imp) [IR.CVar a, IR.CVar b, IR.CVar c]
      overAppProg = letE fName (lamE a (lamE b (lamE c overAppBody))) (IR.CVar fName)
      directOver = IM.singleton (O.nameId imp) (2, [1, 0])
      fsOver = A.demandFixedWith IS.empty M.empty directOver (A.collect overAppProg)
  case M.lookup O.compareName fName fsOver of
    T.Nothing -> fail "Wave4A direct over-app worker missing"
    T.Just wf -> do
      check "Wave4A Analysis over-app direct demandNames preserves [b, a]"
        [O.nameId b, O.nameId a] (map O.nameId (A.demandNames (A.entrySummary wf)))
      check "Wave4A Analysis over-app direct preserves barrier (complete=False)"
        False (A.demandComplete (A.entrySummary wf))
  let wdOver = D.analyzeWorkerDemands D.PureValue IS.empty M.empty M.empty directOver CF.emptyFacts IM.empty fsOver
      argTag arg =
        case arg of
          D.Abs -> ("Abs" :: String)
          D.Lazy -> "Lazy"
          D.HeadStrict -> "HeadStrict"
          D.ProdUnpack _ _ _ -> "ProdUnpack"
  case M.lookup O.compareName fName wdOver of
    T.Nothing -> fail "Wave4A Demand over-app worker missing"
    T.Just wd -> do
      check "Wave4A Demand over-app wdArgs marks first arity strict and extra arg Lazy"
        ["HeadStrict", "HeadStrict", "Lazy"] (map argTag (D.wdArgs wd))
      check "Wave4A Demand over-app wdOrderedPrefix preserves [b, a]"
        [O.nameId b, O.nameId a] (map O.nameId (D.wdOrderedPrefix wd))
      check "Wave4A Demand over-app wdComplete is False (barrierAfter)"
        False (D.wdComplete wd)
  -- Shadowing: parameter with same xNameId as direct import must not inherit direct strictness
  let shadowBody = IR.mkApp (IR.CVar imp) [IR.CVar a, IR.CVar b]
      shadowProg = letE gName (lamE imp (lamE a (lamE b shadowBody))) (IR.CVar gName)
      fsShadow = A.demandFixedWith IS.empty M.empty directOver (A.collect shadowProg)
      wdShadow = D.analyzeWorkerDemands D.PureValue IS.empty M.empty M.empty directOver CF.emptyFacts IM.empty fsShadow
  case M.lookup O.compareName gName wdShadow of
    T.Nothing -> fail "Wave4A Demand shadowed worker missing"
    T.Just wd ->
      check "Wave4A Demand shadowed param does not inherit direct strictness"
        ["HeadStrict", "Lazy", "Lazy"] (map argTag (D.wdArgs wd))
  -- arity <= 0 fail-closed
  let badDirect = IM.singleton (O.nameId imp) (0, [0])
      zeroProg = letE hName (lamE a (IR.mkApp (IR.CVar imp) [IR.CVar a])) (IR.CVar hName)
      fsZero = A.demandFixedWith IS.empty M.empty badDirect (A.collect zeroProg)
      wdZero = D.analyzeWorkerDemands D.PureValue IS.empty M.empty M.empty badDirect CF.emptyFacts IM.empty fsZero
  case M.lookup O.compareName hName wdZero of
    T.Nothing -> fail "Wave4A Demand arity<=0 worker missing"
    T.Just wd ->
      check "Wave4A Demand arity<=0 fail-closed leaves arg Lazy"
        ["Lazy"] (map argTag (D.wdArgs wd))

  -- 2. readyTotal / totalReadyPrimitive positive & negative soundness IR checks
  let csBox = M.fromList H.v_compareString [("Box", (17, 1)), ("None", (18, 0)), ("Unit", (19, 0))]
      genBox expr =
        case Codegen.generate csBox expr of
          T.Left err -> fail ("Wave4A Codegen.generate failed: " ++ H.unpack err)
          T.Right (_, ls) -> pure (unlines (map H.unpack ls))
      hasThunk irTxt =
        "call ptr @mlf.allocate.thunk.fill." `isInfixOf` irTxt || "call ptr @mlf.thunk.inline(" `isInfixOf` irTxt
      x = name 9101
      y = name 9102
      s1 = name 9103
      s2 = name 9104
      t1 = name 9105
      t2 = name 9106
      wName = name 9107
      boxWithForcedX rhs =
        letE wName (lamE x (prim T.PSeq [var 9101, IR.CApp (IR.CCon "Box") rhs])) (IR.CVar wName)
      boxWithForcedXY rhs =
        letE wName (lamE x (lamE y (prim T.PSeq [var 9101, prim T.PSeq [var 9102, IR.CApp (IR.CCon "Box") rhs]]))) (IR.CVar wName)
      boxWithForcedStrings rhs =
        letE wName (lamE s1 (lamE s2 (prim T.PSeq [var 9103, prim T.PSeq [var 9104, IR.CApp (IR.CCon "Box") rhs]]))) (IR.CVar wName)
      positiveCases =
        [ ("PMulInt", boxWithForcedX (prim T.PMulInt [var 9101, intLit 7]))
        , ("PShiftLInt const 3", boxWithForcedX (prim T.PShiftLInt [var 9101, intLit 3]))
        , ("PShiftRInt const 2", boxWithForcedX (prim T.PShiftRInt [var 9101, intLit 2]))
        , ("PUnsignedShiftRInt const 4", boxWithForcedX (prim T.PUnsignedShiftRInt [var 9101, intLit 4]))
        , ("PQuotInt const 2", boxWithForcedX (prim T.PQuotInt [var 9101, intLit 2]))
        , ("PRemInt const 16", boxWithForcedX (prim T.PRemInt [var 9101, intLit 16]))
        , ("PIfThenElse CString branches", boxWithForcedX (prim T.PIfThenElse [prim T.PLtInt [var 9101, intLit 0], strLit "neg", strLit "pos"]))
        , ("PIfThenElse nullary CCon branches", boxWithForcedX (prim T.PIfThenElse [prim T.PEqInt [var 9101, intLit 0], IR.CCon "None", IR.CCon "Unit"]))
        , ("emitDemandedLet ready propagation", letE wName (lamE x (prim T.PSeq [var 9101, letE t1 (prim T.PAddInt [var 9101, intLit 1]) (letE t2 (prim T.PSubInt [var 9105, intLit 1]) (IR.CApp (IR.CCon "Box") (var 9106)))])) (IR.CVar wName))
        ]
  forM_ positiveCases $ \(lbl, term) -> do
    irTxt <- genBox term
    check ("Wave4A readyTotal eliminates thunk for " ++ lbl) False (hasThunk irTxt)
  let negativeCases =
        [ ("PCharFromCode (-1)", boxWithForcedX (prim T.PCharFromCode [intLit (-1)]))
        , ("PCharFromCode 0x110000", boxWithForcedX (prim T.PCharFromCode [intLit 1114112]))
        , ("PStringFromCode 0xD800", boxWithForcedX (prim T.PStringFromCode [intLit 55296]))
        , ("readyStaticConstant boxed CInt", boxWithForcedX (prim T.PIfThenElse [prim T.PEqInt [var 9101, intLit 0], IR.CApp (IR.CCon "Box") (intLit 4611686018427387904), IR.CCon "None"]))
        , ("PQuotInt div 0", boxWithForcedX (prim T.PQuotInt [var 9101, intLit 0]))
        , ("PRemInt div 0", boxWithForcedX (prim T.PRemInt [var 9101, intLit 0]))
        , ("PQuotInt INT64_MIN (-1)", boxWithForcedX (prim T.PQuotInt [intLit minBound, intLit (-1)]))
        , ("PRemInt INT64_MIN (-1)", boxWithForcedX (prim T.PRemInt [intLit minBound, intLit (-1)]))
        , ("PQuotInt var divisor", boxWithForcedXY (prim T.PQuotInt [var 9101, var 9102]))
        , ("PShiftLInt neg shift", boxWithForcedX (prim T.PShiftLInt [var 9101, intLit (-1)]))
        , ("PShiftRInt shift 64", boxWithForcedX (prim T.PShiftRInt [var 9101, intLit 64]))
        , ("PUnsignedShiftRInt var shift", boxWithForcedXY (prim T.PUnsignedShiftRInt [var 9101, var 9102]))
        , ("PEqString non-demanded", boxWithForcedStrings (prim T.PEqString [var 9103, var 9104]))
        , ("PCompareString non-demanded", boxWithForcedStrings (prim T.PCompareString [var 9103, var 9104]))
        , ("PConcatString non-demanded", boxWithForcedStrings (prim T.PConcatString [var 9103, var 9104]))
        ]
  forM_ negativeCases $ \(lbl, term) -> do
    irTxt <- genBox term
    check ("Wave4A readyTotal keeps thunk (soundness guard) for " ++ lbl) True (hasThunk irTxt)

  -- 3. Demand-site LLVM inline primitives IR checks (scoped strictly to target worker body)
  let requireWorker wid irTxt =
        let prefix = "define private ptr @mlf.worker." ++ show wid ++ "("
         in case find (prefix `isPrefixOf`) (lines irTxt) of
              Nothing -> fail ("Wave4A missing target worker " ++ prefix)
              Just hdr ->
                let rest = drop 1 (dropWhile (/= hdr) (lines irTxt))
                 in pure (unlines (hdr : takeWhile (/= "}") rest))

  -- Negative control: trivial worker body contains none of the target fast-path patterns
  irTrivial <- genBox (letE wName (lamE x (var 9101)) (IR.CVar wName))
  bodyTrivial <- requireWorker (9107 :: Int) irTrivial
  check "Wave4A negative control trivial worker lacks @mlf_ascii_string_indices" False ("@mlf_ascii_string_indices" `isInfixOf` bodyTrivial)
  check "Wave4A negative control trivial worker lacks load i64, ptr" False ("load i64, ptr" `isInfixOf` bodyTrivial)
  check "Wave4A negative control trivial worker lacks @mlf_string_length" False ("@mlf_string_length" `isInfixOf` bodyTrivial)

  irEqStr <- genBox (letE wName (lamE s1 (lamE s2 (prim T.PEqString [var 9103, var 9104]))) (IR.CVar wName))
  bodyEqStr <- requireWorker (9107 :: Int) irEqStr
  check "Wave4A PEqString worker calls @mlf.eq.string" True ("call ptr @mlf.eq.string(" `isInfixOf` bodyEqStr)
  check "Wave4A PEqString defines @mlf.eq.string" True ("define private ptr @mlf.eq.string(" `isInfixOf` irEqStr)
  check "Wave4A PEqString declares @memcmp" True ("declare i32 @memcmp(ptr, ptr, i64)" `isInfixOf` irEqStr)
  check "Wave4A PEqString worker avoids @mlf_prim2(12)" False ("@mlf_prim2(i64 12," `isInfixOf` bodyEqStr)

  irCmpStr <- genBox (letE wName (lamE s1 (lamE s2 (prim T.PCompareString [var 9103, var 9104]))) (IR.CVar wName))
  bodyCmpStr <- requireWorker (9107 :: Int) irCmpStr
  check "Wave4A PCompareString worker calls @mlf.compare.string" True ("call ptr @mlf.compare.string(" `isInfixOf` bodyCmpStr)
  check "Wave4A PCompareString defines @mlf.compare.string" True ("define private ptr @mlf.compare.string(" `isInfixOf` irCmpStr)
  check "Wave4A PCompareString declares @memcmp" True ("declare i32 @memcmp(ptr, ptr, i64)" `isInfixOf` irCmpStr)
  check "Wave4A PCompareString worker avoids @mlf_prim2(50)" False ("@mlf_prim2(i64 50," `isInfixOf` bodyCmpStr)

  irCharCode <- genBox (letE wName (lamE x (prim T.PCharCode [var 9101])) (IR.CVar wName))
  bodyCharCode <- requireWorker (9107 :: Int) irCharCode
  check "Wave4A PCharCode worker emits ASCII <= 127 fast path" True ("icmp ule i64" `isInfixOf` bodyCharCode && ", 127" `isInfixOf` bodyCharCode)
  check "Wave4A PCharCode worker retains @mlf_prim1(97) cold fallback" True ("@mlf_prim1(i64 97," `isInfixOf` bodyCharCode)

  irCharFromCode <- genBox (letE wName (lamE x (prim T.PCharFromCode [var 9101])) (IR.CVar wName))
  bodyCharFromCode <- requireWorker (9107 :: Int) irCharFromCode
  check "Wave4A PCharFromCode worker emits ASCII <= 127 fast path" True ("icmp ule i64" `isInfixOf` bodyCharFromCode && ", 127" `isInfixOf` bodyCharFromCode)
  check "Wave4A PCharFromCode worker retains @mlf_prim1(98) cold fallback" True ("@mlf_prim1(i64 98," `isInfixOf` bodyCharFromCode)

  irStrLen <- genBox (letE wName (lamE s1 (prim T.PStringLength [var 9103])) (IR.CVar wName))
  bodyStrLen <- requireWorker (9107 :: Int) irStrLen
  check "Wave4A PStringLength worker emits icmp eq @mlf_ascii_string_indices + branch + cold helper" True ("icmp eq ptr" `isInfixOf` bodyStrLen && "@mlf_ascii_string_indices" `isInfixOf` bodyStrLen && "br i1" `isInfixOf` bodyStrLen && "@mlf_string_length" `isInfixOf` bodyStrLen)

  irStrUtf8 <- genBox (letE wName (lamE s1 (prim T.PStringUtf8Length [var 9103])) (IR.CVar wName))
  bodyStrUtf8 <- requireWorker (9107 :: Int) irStrUtf8
  check "Wave4A PStringUtf8Length worker emits icmp ne ptr null + branch + cold helper" True ("icmp ne ptr" `isInfixOf` bodyStrUtf8 && ", null" `isInfixOf` bodyStrUtf8 && "br i1" `isInfixOf` bodyStrUtf8 && "@mlf_string_utf8_length" `isInfixOf` bodyStrUtf8)

  irUShift <- genBox (letE wName (lamE x (prim T.PUnsignedShiftRInt [intLit minBound, var 9101])) (IR.CVar wName))
  bodyUShift <- requireWorker (9107 :: Int) irUShift
  check "Wave4A PUnsignedShiftRInt worker loads boxed i64 and emits lshr i64" True ("load i64, ptr" `isInfixOf` bodyUShift && "lshr i64" `isInfixOf` bodyUShift)

  irULt <- genBox (letE wName (lamE x (lamE y (prim T.PUnsignedLtInt [var 9101, var 9102]))) (IR.CVar wName))
  bodyULt <- requireWorker (9107 :: Int) irULt
  check "Wave4A PUnsignedLtInt worker avoids @mlf_prim2(128)" False ("@mlf_prim2(i64 128," `isInfixOf` bodyULt)
  check "Wave4A PUnsignedLtInt worker loads boxed i64 and emits icmp ult i64" True ("load i64, ptr" `isInfixOf` bodyULt && "icmp ult i64" `isInfixOf` bodyULt)

  irClz <- genBox (letE wName (lamE x (prim T.PCountLeadingZerosInt [var 9101])) (IR.CVar wName))
  bodyClz <- requireWorker (9107 :: Int) irClz
  check "Wave4A PCountLeadingZerosInt worker avoids @mlf_prim1(113)" False ("@mlf_prim1(i64 113," `isInfixOf` bodyClz)
  check "Wave4A PCountLeadingZerosInt worker loads boxed i64 and emits @llvm.ctlz.i64" True ("load i64, ptr" `isInfixOf` bodyClz && "@llvm.ctlz.i64" `isInfixOf` bodyClz)

  -- 4. Kernel.safeQuotient / strict-vs-lazy P0 regression checks:
  --    reject PQuotInt (-1) in lazy positions (ioReturn, let, CCon, call arg),
  --    retain PQuotInt (-1) in strict positions (writeIntArray), and keep PRemInt (-1) & positive PQuotInt everywhere.
  check "Wave4A Kernel.safeQuotient (lazy) rejects PQuotInt 0" False (K.safeQuotient T.PQuotInt [var 9101, intLit 0])
  check "Wave4A Kernel.safeQuotient (lazy) rejects PQuotInt (-1)" False (K.safeQuotient T.PQuotInt [var 9101, intLit (-1)])
  check "Wave4A Kernel.safeQuotient (lazy) admits PQuotInt 3" True (K.safeQuotient T.PQuotInt [var 9101, intLit 3])
  check "Wave4A Kernel.safeQuotientWith True (strict) rejects PQuotInt 0" False (K.safeQuotientWith True T.PQuotInt [var 9101, intLit 0])
  check "Wave4A Kernel.safeQuotientWith True (strict) admits PQuotInt (-1)" True (K.safeQuotientWith True T.PQuotInt [var 9101, intLit (-1)])
  check "Wave4A Kernel.safeQuotient (lazy) rejects PRemInt 0" False (K.safeQuotient T.PRemInt [var 9101, intLit 0])
  check "Wave4A Kernel.safeQuotient (lazy) admits PRemInt (-1)" True (K.safeQuotient T.PRemInt [var 9101, intLit (-1)])
  check "Wave4A Kernel.safeQuotient (lazy) admits PRemInt 3" True (K.safeQuotient T.PRemInt [var 9101, intLit 3])
  let kLoopName = name 9120
      kX = name 9121
      kN = name 9122
      kArr = name 9123
      kDead = name 9124
      mkDivLoop p d =
        IR.CLetRec
          [ ( kLoopName
            , IR.RepPtr
            , lamE kX
                ( lamE kN
                    ( prim T.PIfThenElse
                        [ prim T.PEqInt [IR.CVar kN, intLit 0]
                        , prim T.PIOReturn [prim p [IR.CVar kX, intLit d]]
                        , IR.mkApp (IR.CVar kLoopName) [IR.CVar kX, prim T.PSubInt [IR.CVar kN, intLit 1]]
                        ]
                    )
                )
            )
          ]
          (IR.CVar kLoopName)
      mkDeadLetLoop =
        IR.CLetRec
          [ ( kLoopName
            , IR.RepPtr
            , lamE kX
                ( lamE kN
                    ( letE kDead (prim T.PQuotInt [IR.CVar kX, intLit (-1)])
                        ( prim T.PIfThenElse
                            [ prim T.PEqInt [IR.CVar kN, intLit 0]
                            , prim T.PIOReturn [intLit 0]
                            , IR.mkApp (IR.CVar kLoopName) [IR.CVar kX, prim T.PSubInt [IR.CVar kN, intLit 1]]
                            ]
                        )
                    )
                )
            )
          ]
          (IR.CVar kLoopName)
      mkStrictWriteLoop p d =
        IR.CLetRec
          [ ( kLoopName
            , IR.RepPtr
            , lamE kArr
                ( lamE kX
                    ( lamE kN
                        ( prim T.PIfThenElse
                            [ prim T.PLtInt [IR.CVar kN, intLit 2]
                            , prim T.PIOBind
                                [ prim T.PWriteIntArray [IR.CVar kArr, IR.CVar kN, prim p [IR.CVar kX, intLit d]]
                                , lamE (name 9125) (IR.mkApp (IR.CVar kLoopName) [IR.CVar kArr, IR.CVar kX, prim T.PAddInt [IR.CVar kN, intLit 1]])
                                ]
                            , prim T.PIOReturn [intLit 0]
                            ]
                        )
                    )
                )
            )
          ]
          (IR.CVar kLoopName)
  check "Wave4A Kernel.kernels excludes lazy ioReturn PQuotInt (-1) IO loop" False (S.member IR.compareXName kLoopName (K.kernels (A.collect (mkDivLoop T.PQuotInt (-1)))))
  check "Wave4A Kernel.kernels excludes lazy let PQuotInt (-1) IO loop" False (S.member IR.compareXName kLoopName (K.kernels (A.collect mkDeadLetLoop)))
  check "Wave4A Kernel.kernels retains strict writeIntArray PQuotInt (-1) IO loop" True (S.member IR.compareXName kLoopName (K.kernels (A.collect (mkStrictWriteLoop T.PQuotInt (-1)))))
  check "Wave4A Kernel.kernels retains lazy ioReturn PQuotInt 3 IO loop" True (S.member IR.compareXName kLoopName (K.kernels (A.collect (mkDivLoop T.PQuotInt 3))))
  check "Wave4A Kernel.kernels retains lazy ioReturn PRemInt (-1) IO loop" True (S.member IR.compareXName kLoopName (K.kernels (A.collect (mkDivLoop T.PRemInt (-1)))))
  check "Wave4A Kernel.kernels retains strict writeIntArray PRemInt (-1) IO loop" True (S.member IR.compareXName kLoopName (K.kernels (A.collect (mkStrictWriteLoop T.PRemInt (-1)))))
  let mkAllocOpLoop p opArgs =
        IR.CLetRec
          [ ( kLoopName
            , IR.RepPtr
            , lamE kArr
                ( lamE kX
                    ( lamE kN
                        ( prim T.PIfThenElse
                            [ prim T.PLtInt [IR.CVar kN, intLit 2]
                            , prim T.PIOBind
                                [ prim p opArgs
                                , lamE (name 9126) (IR.mkApp (IR.CVar kLoopName) [IR.CVar kArr, IR.CVar kX, prim T.PAddInt [IR.CVar kN, intLit 1]])
                                ]
                            , prim T.PIOReturn [intLit 0]
                            ]
                        )
                    )
                )
            )
          ]
          (IR.CVar kLoopName)
  check "Wave4A Kernel.kernels excludes newIntArray (-1) (quotInt x (-1)) first-error loop" False (S.member IR.compareXName kLoopName (K.kernels (A.collect (mkAllocOpLoop T.PNewIntArray [intLit (-1), prim T.PQuotInt [IR.CVar kX, intLit (-1)]]))))
  check "Wave4A Kernel.kernels excludes putBytes a (-1) (quotInt x (-1)) first-error loop" False (S.member IR.compareXName kLoopName (K.kernels (A.collect (mkAllocOpLoop T.PPutBytes [IR.CVar kArr, intLit (-1), prim T.PQuotInt [IR.CVar kX, intLit (-1)]]))))
  check "Wave4A Kernel.kernels retains readIntArray a (quotInt x (-1)) loop" True (S.member IR.compareXName kLoopName (K.kernels (A.collect (mkAllocOpLoop T.PReadIntArray [IR.CVar kArr, prim T.PQuotInt [IR.CVar kX, intLit (-1)]]))))

wave4b1DirectIOAndSTJoinChecks :: IO ()
wave4b1DirectIOAndSTJoinChecks = do
  let cs = M.fromList H.v_compareString [("Unit", (0, 0)), ("Pair", (1, 2))]
      appsE = foldl appE
      ioBind a k = appE (appE (IR.CPrim T.PIOBind) a) k
      ioRet v = appE (IR.CPrim T.PIOReturn) v
      stBind a k = appE (appE (IR.CPrim T.PSTBind) a) k
      stRet v = appE (IR.CPrim T.PSTReturn) v
      runSTApp a = appE (IR.CPrim T.PRunST) a
      readByte arr idx = prim T.PReadByteArray [arr, idx]
      writeByte arr idx val = prim T.PWriteByteArray [arr, idx, val]
      readST arr idx = prim T.PReadSTArray [arr, idx]
      writeST arr idx val = prim T.PWriteSTArray [arr, idx, val]
      ifE c y n = prim T.PIfThenElse [c, y, n]
      -- 1. Core.analyzeDirectIOWorkers classification checks:
      --    (a) tail-recursive DirectIOVal (readByteArray sum loop)
      --    (b) pure infinite loop (must NOT be classified)
      --    (c) non-tail recursive IO (must NOT be DirectIOVal for #184 stack safety)
      --    (d) Bitstream.packedField-style CPS DirectIOAct
      --    (e) packedVar tail-calling packedField -> propagated DirectIOAct
      --    (f) pure add -> NOT classified
      --    (g) IOError branch + writeByteArray -> DirectIOAct (NOT DirectIOVal)
      sumArr = name 4101
      sumIdx = name 4102
      sumAcc = name 4103
      sumB = name 4104
      sumBody =
        ifE (prim T.PLtInt [IR.CVar sumIdx, intLit 0])
          (ioRet (IR.CVar sumAcc))
          (ioBind (readByte (IR.CVar sumArr) (IR.CVar sumIdx))
            (lamE sumB
              (appsE (IR.CVar (name 4100))
                [IR.CVar sumArr, prim T.PSubInt [IR.CVar sumIdx, intLit 1],
                 prim T.POrInt [prim T.PShiftLInt [IR.CVar sumAcc, intLit 8], IR.CVar sumB]])))
      infX = name 4111
      infBody = appE (IR.CVar (name 4110)) (IR.CVar infX)
      ntN = name 4121
      ntR = name 4122
      ntBody =
        ifE (prim T.PEqInt [IR.CVar ntN, intLit 0])
          (ioRet (intLit 0))
          (ioBind (appE (IR.CVar (name 4120)) (prim T.PSubInt [IR.CVar ntN, intLit 1]))
            (lamE ntR (ioRet (prim T.PAddInt [IR.CVar ntR, intLit 1]))))
      pfArr = name 4131
      pfIdx = name 4132
      pfW = name 4133
      pfBits = name 4134
      pfNext = name 4135
      pfU1 = name 4136
      pfU2 = name 4137
      pfBody =
        ifE (prim T.PLtInt [IR.CVar pfW, intLit 8])
          (appsE (IR.CVar pfNext) [IR.CVar pfIdx, IR.CVar pfW, IR.CVar pfBits])
          (ioBind (writeByte (IR.CVar pfArr) (IR.CVar pfIdx) (prim T.PAndInt [IR.CVar pfBits, intLit 255]))
            (lamE pfU1
              (ioBind (writeByte (IR.CVar pfArr) (prim T.PAddInt [IR.CVar pfIdx, intLit 1]) (intLit 0))
                (lamE pfU2
                  (appsE (IR.CVar (name 4130))
                    [IR.CVar pfArr, prim T.PAddInt [IR.CVar pfIdx, intLit 2],
                     prim T.PSubInt [IR.CVar pfW, intLit 8], prim T.PUnsignedShiftRInt [IR.CVar pfBits, intLit 8],
                     IR.CVar pfNext])))))
      pvArr = name 4141
      pvIdx = name 4142
      pvW = name 4143
      pvBits = name 4144
      pvNext = name 4145
      pvBody = appsE (IR.CVar (name 4130)) [IR.CVar pvArr, IR.CVar pvIdx, IR.CVar pvW, IR.CVar pvBits, IR.CVar pvNext]
      addA = name 4151
      addB = name 4152
      addBody = prim T.PAddInt [IR.CVar addA, IR.CVar addB]
      errArr = name 4161
      errFlag = name 4162
      errU = name 4163
      errBody =
        ifE (prim T.PEqInt [IR.CVar errFlag, intLit 0])
          (appE (IR.CPrim T.PIOError) (appE (IR.CPrim T.PUserError) (strLit "boom")))
          (ioBind (writeByte (IR.CVar errArr) (intLit 0) (intLit 7))
            (lamE errU (ioRet (intLit 7))))
      classified =
        Core.analyzeDirectIOWorkers
          [ (4100, 3, 3, sumBody),
            (4110, 1, 1, infBody),
            (4120, 1, 1, ntBody),
            (4130, 5, 5, pfBody),
            (4140, 5, 5, pvBody),
            (4150, 2, 2, addBody),
            (4160, 2, 2, errBody)
          ]
      modeTag m = case m of
        T.Nothing -> "none"
        T.Just Core.DirectIOVal -> "val"
        T.Just Core.DirectIOAct -> "act"
      extractFn prefix txt =
        let ls = lines txt
            go [] = []
            go (l:rest)
              | prefix `isInfixOf` l = l : takeWhile (/= "}") rest
              | otherwise = go rest
         in unlines (go ls)
  check "Wave 4B-1 analyzeDirectIOWorkers: tail-rec readByteArray sum -> DirectIOVal"
    "val" (modeTag (IM.lookup 4100 classified))
  check "Wave 4B-1 analyzeDirectIOWorkers: pure infinite loop -> excluded"
    "none" (modeTag (IM.lookup 4110 classified))
  check "Wave 4B-1 analyzeDirectIOWorkers: non-tail recursive IO -> excluded from DirectIOVal (#184)"
    "none" (modeTag (IM.lookup 4120 classified))
  check "Wave 4B-1 analyzeDirectIOWorkers: Bitstream.packedField CPS -> DirectIOAct"
    "act" (modeTag (IM.lookup 4130 classified))
  check "Wave 4B-1 analyzeDirectIOWorkers: packedVar -> packedField propagated DirectIOAct"
    "act" (modeTag (IM.lookup 4140 classified))
  check "Wave 4B-1 analyzeDirectIOWorkers: pure add -> excluded"
    "none" (modeTag (IM.lookup 4150 classified))
  check "Wave 4B-1 analyzeDirectIOWorkers: writeByteArray + IOError -> DirectIOAct (not Val)"
    "act" (modeTag (IM.lookup 4160 classified))

  -- 1b. Negative controls: unequal-arity mutual recursion cycle & non-direct prefix
  let ua1Arr = name 4171; ua1I = name 4172; ua1B = name 4173
      ua1Body =
        ifE (prim T.PEqInt [IR.CVar ua1I, intLit 0])
          (ioRet (intLit 0))
          (ioBind (readByte (IR.CVar ua1Arr) (IR.CVar ua1I))
            (lamE ua1B (appsE (IR.CVar (name 4175)) [IR.CVar ua1Arr, prim T.PSubInt [IR.CVar ua1I, intLit 1], IR.CVar ua1B])))
      ua2Arr = name 4176; ua2I = name 4177; ua2Acc = name 4178; ua2B = name 4179
      ua2Body =
        ioBind (readByte (IR.CVar ua2Arr) (IR.CVar ua2I))
          (lamE ua2B (appsE (IR.CVar (name 4170)) [IR.CVar ua2Arr, prim T.PAddInt [IR.CVar ua2Acc, IR.CVar ua2B]]))
      ndPath = name 4181; ndArr = name 4182; ndS = name 4183
      ndBody =
        ioBind (appE (IR.CPrim T.PReadFile) (IR.CVar ndPath))
          (lamE ndS (writeByte (IR.CVar ndArr) (intLit 0) (intLit 1)))
      negClassified =
        Core.analyzeDirectIOWorkers
          [ (4170, 2, 2, ua1Body),
            (4175, 3, 3, ua2Body),
            (4180, 2, 2, ndBody)
          ]
  check "Wave 4B-1 unequal-arity mutual cycle 4170 excluded from DirectIOVal (#184)"
    False (modeTag (IM.lookup 4170 negClassified) == "val")
  check "Wave 4B-1 unequal-arity mutual cycle 4175 excluded from DirectIOVal (#184)"
    False (modeTag (IM.lookup 4175 negClassified) == "val")
  check "Wave 4B-1 non-direct readFile prefix blocks DirectIO classification"
    "none" (modeTag (IM.lookup 4180 negClassified))

  -- 1c. Astra P1 #2: large independent Val (N=2000) and Act (N=2000) families (strict folds)
  let largeValWorkers =
        [ (fromIntegral (10000 + i), 1, 1, ioRet (intLit (fromIntegral i)))
        | i <- [1 .. 2000 :: Int]
        ]
      largeValClassified = Core.analyzeDirectIOWorkers largeValWorkers
      largeActWorkers =
        [ let a = name (fromIntegral (20000 + i * 3))
              k = name (fromIntegral (20000 + i * 3 + 1))
              u = name (fromIntegral (20000 + i * 3 + 2))
           in (fromIntegral (30000 + i), 2, 2, ioBind (writeByte (IR.CVar a) (intLit 0) (intLit 1)) (lamE u (IR.CVar k)))
        | i <- [1 .. 2000 :: Int]
        ]
      largeActClassified = Core.analyzeDirectIOWorkers largeActWorkers
  check "Wave 4B-1 P1 #2 strict fold classifies 2000 independent DirectIOVal workers"
    2000 (IM.size largeValClassified)
  check "Wave 4B-1 P1 #2 strict fold classifies 2000 independent DirectIOAct workers"
    2000 (IM.size largeActClassified)

  -- 2. Codegen IR checks scoped strictly to target function bodies
  let sumFn = name 4100
      pfFn = name 4130
      exportProg =
        IR.CLetRec
          [ (sumFn, IR.RepPtr, lamE sumArr (lamE sumIdx (lamE sumAcc sumBody))),
            (pfFn, IR.RepPtr, lamE pfArr (lamE pfIdx (lamE pfW (lamE pfBits (lamE pfNext pfBody)))))
          ]
          (appsE (IR.CCon "Pair") [IR.CVar sumFn, IR.CVar pfFn])
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty
         False S.empty cs M.empty exportProg of
    T.Left err -> fail ("Wave 4B-1 DirectIO codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          val4100IR = extractFn "define private ptr @mlf.io.val.4100(" ir
          act4130IR = extractFn "define private ptr @mlf.io.act.4130(" ir
          valEntryIR = extractFn "define private ptr @mlf.io.val.entry." ir
          actEntryIR = extractFn "define private ptr @mlf.io.act.entry." ir
      check "Wave 4B-1 @mlf.io.val.4100 emits self musttail and inline load i8" True
        (not (null val4100IR) &&
         "musttail call ptr @mlf.io.val.4100(" `isInfixOf` val4100IR &&
         "load i8, ptr " `isInfixOf` val4100IR)
      check "Wave 4B-1 @mlf.io.act.4130 emits self musttail and inline store i8" True
        (not (null act4130IR) &&
         "musttail call ptr @mlf.io.act.4130(" `isInfixOf` act4130IR &&
         "store i8 " `isInfixOf` act4130IR)
      check "Wave 4B-1 boxed entries use @mlf_native_io_value / @mlf_native_io and target entries have 0 memset" True
        ("call ptr @mlf_native_io_value(" `isInfixOf` ir &&
         "call ptr @mlf_native_io(" `isInfixOf` ir &&
         not (null valEntryIR) && not ("@llvm.memset" `isInfixOf` valEntryIR) &&
         not (null actEntryIR) && not ("@llvm.memset" `isInfixOf` actEntryIR))

  -- 3. Guardrail A: PIOReturn laziness in DirectIOVal (non-empty body + thunked panic vs forced control)
  let uIgn = name 4201
      lazyRetProg =
        ioBind (ioRet (prim T.PPanic [strLit "unused"]))
          (lamE uIgn (ioRet (intLit 42)))
      uUsed = name 4202
      forcedRetProg =
        ioBind (ioRet (prim T.PPanic [strLit "used"]))
          (lamE uUsed (prim T.PSeq [IR.CVar uUsed, ioRet (intLit 42)]))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty lazyRetProg of
    T.Left err -> fail ("Wave 4B-1 Guardrail A codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          valEntryBody = extractFn "define private ptr @mlf.io.val.entry." ir
      check "Wave 4B-1 Guardrail A emits non-empty @mlf.io.val.entry.* via NATIVE_IO_VALUE" True
        ("call ptr @mlf_native_io_value(" `isInfixOf` ir && not (null valEntryBody))
      check "Wave 4B-1 Guardrail A defers unused panic into a thunk and does NOT eagerly call panic" True
        (not ("call ptr @mlf_prim1(i64 55," `isInfixOf` valEntryBody) &&
         ("@mlf.thunk.inline" `isInfixOf` valEntryBody ||
          "@mlf.allocate.thunk" `isInfixOf` valEntryBody ||
          "@mlf_thunk" `isInfixOf` valEntryBody))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty forcedRetProg of
    T.Left err -> fail ("Wave 4B-1 Guardrail A forced control codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          forcedEntryBody = extractFn "define private ptr @mlf.io.val.entry." ir
      check "Wave 4B-1 Guardrail A forced control DOES force the bound value inside @mlf.io.val.entry.*" True
        (not (null forcedEntryBody) &&
         ("call ptr @mlf.force(" `isInfixOf` forcedEntryBody ||
          "call ptr @mlf_prim1(i64 55," `isInfixOf` forcedEntryBody))

  -- 3b. Astra P1 #1: unfolded long join-free ST & IO bind chains (linear, no Theta(n^2) IR.hasJoin rescan)
  let mkUnfoldedSTChain :: Int -> IR.CoreExpr -> IR.CoreExpr
      mkUnfoldedSTChain 0 arr = stRet (intLit 0)
      mkUnfoldedSTChain k arr =
        let v = name (fromIntegral (44000 + k))
         in stBind (readST arr (intLit 0)) (lamE v (mkUnfoldedSTChain (k - 1) arr))
      stChainArr = name 44000
      stChainProg =
        runSTApp
          (stBind (prim T.PNewSTArray [intLit 4, intLit 1])
            (lamE stChainArr (mkUnfoldedSTChain 500 (IR.CVar stChainArr))))
      mkUnfoldedIOChain :: Int -> IR.CoreExpr -> IR.CoreExpr
      mkUnfoldedIOChain 0 arr = ioRet (intLit 42)
      mkUnfoldedIOChain k arr =
        let v = name (fromIntegral (45000 + k))
         in ioBind (readByte arr (intLit 0)) (lamE v (mkUnfoldedIOChain (k - 1) arr))
      ioChainArr = name 45000
      ioChainProg =
        ioBind (appsE (IR.CPrim T.PNewByteArray) [intLit 4, intLit 1])
          (lamE ioChainArr (mkUnfoldedIOChain 500 (IR.CVar ioChainArr)))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty False S.empty cs M.empty stChainProg of
    T.Left err -> fail ("Wave 4B-1 P1 #1 unfolded ST bind chain failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          joinExitCount = length [l | l <- lines ir, "join.exit." `isPrefixOf` l]
      check "Wave 4B-1 P1 #1 unfolded 500-step ST bind chain emits inline state.valid. with <= 1 join.exit (direct CPS, O(N))" True
        ("state.valid." `isInfixOf` ir && joinExitCount <= 1)
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty ioChainProg of
    T.Left err -> fail ("Wave 4B-1 P1 #1 unfolded IO bind chain failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "Wave 4B-1 P1 #1 unfolded 500-step IO bind chain emits NATIVE_IO_VALUE + inline load i8" True
        ("call ptr @mlf_native_io_value(" `isInfixOf` ir && "load i8, ptr " `isInfixOf` ir)

  -- 4. Unified executeSTCore: stateWorker whose body has IR.hasJoin == True
  --    (via a contified JoinPure loop + branching-if join.fail) alongside
  --    PReadSTArray + PWriteSTArray of a lazy nursery Pair -> MUST NOT abort to
  --    @mlf_execute_st_lazy, MUST emit inline state.valid and preserve @mlf.wb.slot!
  let stFn = name 4300
      stArr = name 4301
      stIdx = name 4302
      stFlag = name 4303
      stVal = name 4304
      stReadV = name 4309
      stW = name 4311
      stJoin = name 4312
      stJoinArg = name 4313
      stWorkerBody =
        IR.CJoin IR.JoinPure stJoin [(IR.RepPtr, stJoinArg)]
          (stBind (readST (IR.CVar stArr) (IR.CVar stIdx))
            (lamE stReadV
              (stBind (writeST (IR.CVar stArr) (IR.CVar stIdx) (appsE (IR.CCon "Pair") [IR.CVar stReadV, IR.CVar stJoinArg]))
                (lamE stW (stRet (IR.CVar stJoinArg))))))
          (ifE (prim T.PEqInt [IR.CVar stFlag, intLit 0])
            (IR.CJump stJoin [prim T.PAddInt [IR.CVar stVal, intLit 1]])
            (ifE (prim T.PEqInt [IR.CVar stFlag, intLit 1])
              (IR.CJump stJoin [prim T.PSubInt [IR.CVar stVal, intLit 1]])
              (stRet (intLit 1))))
      stProg =
        IR.CLetRec
          [ (stFn, IR.RepPtr, lamE stArr (lamE stIdx (lamE stFlag (lamE stVal stWorkerBody)))) ]
          (runSTApp
            (stBind (prim T.PNewSTArray [intLit 4, intLit 0])
              (lamE (name 4310)
                (appsE (IR.CVar stFn) [IR.CVar (name 4310), intLit 3, intLit 0, intLit 9]))))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty stProg of
    T.Left err -> fail ("Wave 4B-1 unified executeSTCore stateWorker codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          extractFn prefix txt =
            let ls = lines txt
                go [] = []
                go (l:rest)
                  | prefix `isInfixOf` l = l : takeWhile (/= "}") rest
                  | otherwise = go rest
             in unlines (go ls)
          stWorkerIR = extractFn "define private ptr @mlf.st.worker.4300(" ir
      check "Wave 4B-1 stateWorker with JoinPure emits @mlf.st.worker.4300" True
        (not (null stWorkerIR))
      check "Wave 4B-1 stateWorker with JoinPure emits inline state.valid and preserves @mlf.wb.slot" True
        ("state.valid." `isInfixOf` stWorkerIR && "call void @mlf.wb.slot(" `isInfixOf` stWorkerIR)
      check "Wave 4B-1 stateWorker with JoinPure retains fuel check (not aborted on IR.hasJoin)" True
        ("icmp eq i64 %st.fuel, 0" `isInfixOf` stWorkerIR)
      let jpDefs =
            [ takeWhile (/= ' ') (drop 2 l)
            | l <- lines stWorkerIR,
              "  %jp." `isPrefixOf` l,
              " = phi " `isInfixOf` l
            ]
      check "Wave 4B-1 stateWorker with parameterized JoinPure emits unique %jp. phi defs (no double-emit in exhausted branch)" True
        (not (null jpDefs) && length jpDefs == Set.size (Set.fromList jpDefs))
      check "Wave 4B-1 stateWorker exhausted branch delegates via @mlf.worker.4300 (single body emit)" True
        ("call ptr @mlf.worker.4300(" `isInfixOf` stWorkerIR &&
         "call ptr @mlf_execute_st_lazy(" `isInfixOf` stWorkerIR)

  -- 4b. State# RFC Step 2: CLet/CLetRec-floated stBind continuation peeling, branching LHS
  --     PHI predecessor verification, forced-vs-lazy CLet RHS control, bounded single-use alias
  --     chain + true-capture negative control, and deep literal CLet continuation stack check.
  let peelFn = name 4320
      peelArr = name 4321
      peelK = name 4322
      peelC = name 4323
      peelX = name 4324
      peelY = name 4325
      peelDead = name 4326
      mkPeelBody forceDead =
        stBind (readST (IR.CVar peelArr) (intLit 0))
          (IR.CLet peelC IR.RepPtr (prim T.PAddInt [IR.CVar peelK, intLit 1])
            (lamE peelX
              (stBind (ifE (prim T.PEqInt [IR.CVar peelX, intLit 0])
                        (readST (IR.CVar peelArr) (IR.CVar peelC))
                        (readST (IR.CVar peelArr) (intLit 1)))
                (IR.CLet peelDead IR.RepPtr (appE (IR.CPrim T.PPanic) (prim T.PShowInt [IR.CVar peelK]))
                  (lamE peelY
                    (let res = prim T.PAddInt [IR.CVar peelX, IR.CVar peelY]
                      in stRet (if forceDead then prim T.PSeq [IR.CVar peelDead, res] else res)))))))
      peelProg =
        IR.CLetRec
          [ (peelFn, IR.RepPtr, lamE peelArr (lamE peelK (mkPeelBody False))) ]
          (runSTApp
            (stBind (prim T.PNewSTArray [intLit 4, intLit 7])
              (lamE (name 4329) (appsE (IR.CVar peelFn) [IR.CVar (name 4329), intLit 2]))))
      peelForcedFn = name 4327
      peelForcedProg =
        IR.CLetRec
          [ (peelForcedFn, IR.RepPtr, lamE peelArr (lamE peelK (mkPeelBody True))) ]
          (runSTApp
            (stBind (prim T.PNewSTArray [intLit 4, intLit 7])
              (lamE (name 4328) (appsE (IR.CVar peelForcedFn) [IR.CVar (name 4328), intLit 2]))))
      extractFnBody prefix txt =
        let ls = lines txt
            go [] = []
            go (l:rest)
              | prefix `isInfixOf` l = l : takeWhile (/= "}") rest
              | otherwise = go rest
         in unlines (go ls)
      extractPhiPreds phiLine =
        let go [] = []
            go s = case dropWhile (/= '%') s of
              [] -> []
              (_:rest) ->
                let tok = takeWhile (\c -> c /= ' ' && c /= ']' && c /= ',') rest
                 in tok : go (drop (length tok) rest)
            -- Drop the LHS result register, keep every second %tok after '[' (i.e. %val, %pred)
            afterEq = drop 1 (dropWhile (/= '=') phiLine)
            bracketed [] = []
            bracketed s = case dropWhile (/= '[') s of
              [] -> []
              (_:rest) ->
                let seg = takeWhile (/= ']') rest
                    rem' = drop (length seg) rest
                    toks = go seg
                 in case reverse toks of
                      (predLbl:_) -> predLbl : bracketed rem'
                      [] -> bracketed rem'
         in bracketed afterEq
      blockLastInstr lbl fnLines =
        let after = drop 1 (dropWhile (\l -> l /= (lbl ++ ":")) fnLines)
            body = takeWhile (\l -> case l of { "" -> True; (' ':_) -> True; _ -> False }) after
         in case reverse (filter (not . null) body) of
              (lastL:_) -> lastL
              [] -> ""
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty peelProg of
    T.Left err -> fail ("State# Step 2 CLet-floated stBind continuation peeling failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          peelIR = extractFnBody "define private ptr @mlf.st.worker.4320(" ir
          peelLines = lines peelIR
          execLazyCount = length [l | l <- peelLines, "call ptr @mlf_execute_st_lazy(" `isInfixOf` l]
          joinExits = [takeWhile (/= ':') l | l <- peelLines, "join.exit." `isPrefixOf` l]
          postJoinLines = drop 1 (dropWhile (\l -> not ("join.exit." `isPrefixOf` l)) peelLines)
          deadThunkRegs =
            [ takeWhile (/= ' ') (drop 2 l)
            | l <- postJoinLines,
              " = call ptr @mlf.thunk.inline(" `isInfixOf` l ||
              " = call ptr @mlf.allocate.thunk" `isInfixOf` l ||
              " = call ptr @mlf_thunk(" `isInfixOf` l
            ]
          deadForced = any (\r -> any (\l -> ("call ptr @mlf.force(ptr " ++ r ++ ")") `isInfixOf` l) peelLines) deadThunkRegs
      check "State# Step 2 CLet-floated stBind emits @mlf.st.worker.4320 with inline state.valid." True
        (not (null peelIR) && "state.valid." `isInfixOf` peelIR)
      check "State# Step 2 CLet-floated stBind avoids @mlf.application.inline and extra @mlf_execute_st_lazy" True
        (not ("@mlf.application.inline" `isInfixOf` peelIR) && execLazyCount == 1)
      check "State# Step 2 unused CLet panic RHS is deferred (no @mlf_prim1(i64 55,), dead thunk not eagerly forced)" True
        (not ("call ptr @mlf_prim1(i64 55," `isInfixOf` peelIR) && not (null deadThunkRegs) && not deadForced)
      case joinExits of
        [exitLbl] -> do
          let exitPhiLines = take 1 [l | l <- drop 1 (dropWhile (\x -> x /= (exitLbl ++ ":")) peelLines), " = phi ptr " `isInfixOf` l]
              preds = concatMap extractPhiPreds exitPhiLines
              distinctPreds = Set.toList (Set.fromList preds)
              predsValid =
                length distinctPreds == 2 &&
                all (\p -> any (== (p ++ ":")) peelLines &&
                           (("br label %" ++ exitLbl) `isInfixOf` blockLastInstr p peelLines)) distinctPreds
          check "State# Step 2 branching stBind LHS merges once via join.exit. with 2 real predecessor blocks" True predsValid
        _ -> check "State# Step 2 branching stBind LHS emits exactly one join.exit. block" True False
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty peelForcedProg of
    T.Left err -> fail ("State# Step 2 forced CLet RHS positive control failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          forcedIR = extractFnBody "define private ptr @mlf.st.worker.4327(" ir
      check "State# Step 2 forced CLet panic RHS positive control DOES emit @mlf_prim1(i64 55, or @mlf.force" True
        (not (null forcedIR) &&
         ("call ptr @mlf_prim1(i64 55," `isInfixOf` forcedIR || "call ptr @mlf.force(" `isInfixOf` forcedIR))

  -- 4c. State# Step 2: CLetRec-wrapped continuation with outer capture
  let peelRecFn = name 4330
      peelRecArr = name 4331
      peelRecCap = name 4332
      peelRecHelper = name 4333
      peelRecP = name 4334
      peelRecX = name 4335
      peelRecBody =
        stBind (readST (IR.CVar peelRecArr) (intLit 0))
          (IR.CLetRec
            [ (peelRecHelper, IR.RepPtr,
                lamE peelRecP
                  (ifE (prim T.PEqInt [IR.CVar peelRecP, intLit 0])
                    (IR.CVar peelRecCap)
                    (prim T.PAddInt
                      [ intLit 1
                      , appE (IR.CVar peelRecHelper) (prim T.PSubInt [IR.CVar peelRecP, intLit 1])
                      ])))
            ]
            (lamE peelRecX
              (stRet (prim T.PAddInt [IR.CVar peelRecX, appE (IR.CVar peelRecHelper) (intLit 3)]))))
      peelRecProg =
        IR.CLetRec
          [ (peelRecFn, IR.RepPtr, lamE peelRecArr (lamE peelRecCap peelRecBody)) ]
          (runSTApp
            (stBind (prim T.PNewSTArray [intLit 2, intLit 5])
              (lamE (name 4336) (appsE (IR.CVar peelRecFn) [IR.CVar (name 4336), intLit 10]))))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty peelRecProg of
    T.Left err -> fail ("State# Step 2 CLetRec-wrapped continuation with capture failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          recIR = extractFnBody "define private ptr @mlf.st.worker.4330(" ir
          recExecLazy = length [l | l <- lines recIR, "call ptr @mlf_execute_st_lazy(" `isInfixOf` l]
      check "State# Step 2 CLetRec-wrapped continuation with capture emits direct ST worker without @mlf.application.inline" True
        (not (null recIR) && "state.valid." `isInfixOf` recIR &&
         not ("@mlf.application.inline" `isInfixOf` recIR) && recExecLazy == 1)

  -- 4d. State# Step 2 Astra P1-a/P1-b: bounded single-use alias chain + true-capture negative control
  --     + deep literal CLet-wrapped continuation stack test.
  let mkAliasChain :: Int -> IR.CoreExpr -> IR.CoreExpr -> IR.CoreExpr
      mkAliasChain 0 _ s = stRet s
      mkAliasChain k arr s =
        let ak = name (fromIntegral (46000 + 3 * k))
            bk = name (fromIntegral (46001 + 3 * k))
            xk = name (fromIntegral (46002 + 3 * k))
         in IR.CLet ak IR.RepPtr (readST arr (intLit 0))
              (stBind (IR.CVar ak)
                (IR.CLet bk IR.RepPtr (prim T.PQuotInt [prim T.PAddInt [s, intLit 1], intLit 2])
                  (lamE xk (mkAliasChain (k - 1) arr (prim T.PAddInt [IR.CVar xk, IR.CVar bk])))))
      aliasArr = name 46000
      aliasChainProg =
        runSTApp
          (stBind (prim T.PNewSTArray [intLit 2, intLit 3])
            (lamE aliasArr (mkAliasChain 500 (IR.CVar aliasArr) (intLit 1))))
      capAct = name 47990
      capA1 = name 47991
      capA2 = name 47992
      capAliasProg =
        runSTApp
          (IR.CLet capAct IR.RepPtr (prim T.PNewSTArray [intLit 1, intLit 7])
            (stBind (IR.CVar capAct)
              (lamE capA1
                (stBind (IR.CVar capAct)
                  (lamE capA2 (readST (IR.CVar capA2) (intLit 0)))))))
      mkDeepLitLets :: Int -> IR.CoreExpr -> IR.CoreExpr
      mkDeepLitLets 0 inner = inner
      mkDeepLitLets k inner =
        IR.CLet (name (fromIntegral (50000 + k))) IR.RepPtr (intLit (fromIntegral k)) (mkDeepLitLets (k - 1) inner)
      deepX = name 50000
      deepLetProg =
        runSTApp
          (stBind (stRet (intLit 7))
            (mkDeepLitLets 8192 (lamE deepX (stRet (IR.CVar deepX)))))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty False S.empty cs M.empty aliasChainProg of
    T.Left err -> fail ("State# Step 2 P1-a bounded alias chain failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "State# Step 2 P1-a 500-step single-use alias chain compiles cleanly with inline state.valid." True
        ("state.valid." `isInfixOf` ir)
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty False S.empty cs M.empty capAliasProg of
    T.Left err -> fail ("State# Step 2 P1-a true-capture alias negative control failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          newArrCount = length [l | l <- lines ir, "call ptr @mlf_st_new_array(" `isInfixOf` l]
      check "State# Step 2 P1-a true-capture alias does NOT inline/duplicate newSTArray action" True
        (newArrCount == 0 && "call ptr @mlf_execute_st_lazy(" `isInfixOf` ir)
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty False S.empty cs M.empty deepLetProg of
    T.Left err -> fail ("State# Step 2 P1-b 8192-deep literal CLet-wrapped continuation failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "State# Step 2 P1-b 8192-deep literal CLet-wrapped continuation peels cleanly with 0 @mlf.application.inline" True
        (not ("@mlf.application.inline" `isInfixOf` ir) && not ("call ptr @mlf_execute_st_lazy(" `isInfixOf` ir))

wave4cChecks :: IO ()
wave4cChecks = do
  let intLit = IR.CInt
      strLit s = IR.CString (H.literal s)
      lamE p b = IR.CLam p IR.RepPtr b
      letE n r b = IR.CLet n IR.RepPtr r b
      letRecE ds b = IR.CLetRec [(n, IR.RepPtr, r) | (n, r) <- ds] b
      appE = IR.CApp
      appsE = foldl appE
      prim p = appsE (IR.CPrim p)
      seqE a b = prim T.PSeq [a, b]
      ifE c y n = prim T.PIfThenElse [c, y, n]
      caseE s alts = IR.CCase s T.Nothing IR.RepPtr alts
      errE msg = prim T.PPanic [strLit msg]
      cs =
        M.fromList
          H.v_compareString
          [ (H.literal "Pair", (1, 2)),
            (H.literal "Box", (2, 1)),
            (H.literal "Empty", (3, 0))
          ]
      extractFn prefix txt =
        let ls = lines txt
            go [] = []
            go (l : rest)
              | prefix `isInfixOf` l = l : takeWhile (/= "}") rest
              | otherwise = go rest
         in unlines (go ls)
      extractWorker nId txt =
        let ww = extractFn ("define private ptr @mlf.worker.$w." ++ show nId ++ "(") txt
         in if null ww then extractFn ("define private ptr @mlf.worker." ++ show nId ++ "(") txt else ww
      hasThunk txt =
        "@mlf.thunk.inline" `isInfixOf` txt || "@mlf_thunk" `isInfixOf` txt
      hasZeroArgJoin term =
        case term of
          IR.CJoin IR.JoinPure _ [] _ _ -> True
          IR.CJoin _ _ _ r b -> hasZeroArgJoin r || hasZeroArgJoin b
          IR.CJoinRec _ ds b -> any (\(_, _, r) -> hasZeroArgJoin r) ds || hasZeroArgJoin b
          IR.CLam _ _ b -> hasZeroArgJoin b
          IR.CLet _ _ r b -> hasZeroArgJoin r || hasZeroArgJoin b
          IR.CLetRec ds b -> any (\(_, _, r) -> hasZeroArgJoin r) ds || hasZeroArgJoin b
          IR.CCase s _ _ alts -> hasZeroArgJoin s || any (\(IR.CoreAlt _ b) -> hasZeroArgJoin b) alts
          IR.CApp f a -> hasZeroArgJoin f || hasZeroArgJoin a
          _ -> False
      containsLet nId term =
        case term of
          IR.CLet n _ r b -> X.nameId n == nId || containsLet nId r || containsLet nId b
          IR.CLam _ _ b -> containsLet nId b
          IR.CLetRec ds b -> any (\(_, _, r) -> containsLet nId r) ds || containsLet nId b
          IR.CJoin _ _ _ r b -> containsLet nId r || containsLet nId b
          IR.CJoinRec _ ds b -> any (\(_, _, r) -> containsLet nId r) ds || containsLet nId b
          IR.CCase s _ _ alts -> containsLet nId s || any (\(IR.CoreAlt _ b) -> containsLet nId b) alts
          IR.CApp f a -> containsLet nId f || containsLet nId a
          _ -> False

  -- 1. Wave 4C-1: Prefix-Force-Then-Strict-Let eliminates blocked-order thunk
  --    while forcing prefix names in exact semantic order before evaluating rhs.
  let fHelp = name 4400
      pArg = name 4401
      fMain = name 4402
      nArg = name 4403
      kArg = name 4404
      xArg = name 4405
      lBind = name 4406
      prog4c1 =
        letE fHelp (lamE pArg (prim T.PQuotInt [IR.CVar pArg, intLit 3])) $
          letE fMain
            ( lamE nArg $
                lamE kArg $
                  lamE xArg $
                    letE lBind (appE (IR.CVar fHelp) (IR.CVar xArg)) $
                      seqE (IR.CVar nArg) $
                        seqE (IR.CVar kArg) $
                          seqE (IR.CVar lBind) $
                            appsE (IR.CCon (H.literal "Pair")) [IR.CVar lBind, IR.CVar nArg]
            )
            (appsE (IR.CVar fMain) [intLit 10, intLit 20, intLit 30])
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty prog4c1 of
    T.Left err -> fail ("Wave 4C-1 prefix-force codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          mainWorker = extractFn "define private ptr @mlf.worker.4402(" ir
      check "Wave 4C-1 emits @mlf.worker.4402" True (not (null mainWorker))
      check "Wave 4C-1 eliminates blocked-order thunk for lBind" False (hasThunk mainWorker)
      check "Wave 4C-1 directly calls @mlf.worker.4400" True ("@mlf.worker.4400(" `isInfixOf` mainWorker)

  -- 1b. Wave 4C-1 Astra D5 Guardrail: CGSlot (recursive hole) in demand prefix
  --     forces slot cleanly, stores canonical WHNF back to slot, and directly calls fHelp for yBind.
  let rHole = name 4410
      yBind = name 4411
      fSlot = name 4412
      aSlot = name 4413
      prog4c1Slot =
        letE fHelp (lamE pArg (prim T.PQuotInt [IR.CVar pArg, intLit 3])) $
          letE fSlot
            ( lamE aSlot $
                letRecE
                  ( [(name (60000 + i), intLit i) | i <- [1 .. 129]]
                      ++ [(rHole, ifE (prim T.PEqInt [IR.CVar aSlot, intLit 0]) (intLit 0) (IR.CVar rHole))]
                  ) $
                  letE yBind (appE (IR.CVar fHelp) (IR.CVar aSlot)) $
                    seqE (IR.CVar rHole) $
                      seqE (IR.CVar yBind) $
                        appsE (IR.CCon (H.literal "Pair")) [IR.CVar rHole, IR.CVar yBind]
            )
            (appE (IR.CVar fSlot) (intLit 9))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty prog4c1Slot of
    T.Left err -> fail ("Wave 4C-1 CGSlot prefix-force codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          slotWorker = extractWorker (4412 :: Int) ir
          trim = dropWhile (== ' ')
          stripComma s = takeWhile (/= ',') s
          parseSlotLoad l =
            case words (trim l) of
              (v : "=" : "load" : "volatile" : "ptr," : "ptr" : slotTok : _) ->
                Just (v, stripComma slotTok)
              _ -> Nothing
          parseForceCall l =
            case words (trim l) of
              (f : "=" : "call" : "ptr" : "@mlf.force(ptr" : argTok : _) ->
                Just (f, takeWhile (/= ')') argTok)
              _ -> Nothing
          parseSlotStore l =
            case words (trim l) of
              ("store" : "volatile" : "ptr" : valTok : "ptr" : slotTok : _) ->
                Just (stripComma valTok, stripComma slotTok)
              _ -> Nothing
          hasSameSlotForceStoreThenCall ls =
            any
              ( \sub ->
                  case sub of
                    (l1 : rest1) ->
                      case parseSlotLoad l1 of
                        Just (vReg, slotPtr) ->
                          let afterForce = dropWhile (\l -> maybe True (\(_, arg) -> arg /= vReg) (parseForceCall l)) rest1
                           in case afterForce of
                                (l2 : rest2) ->
                                  case parseForceCall l2 of
                                    Just (fReg, argReg)
                                      | argReg == vReg ->
                                          let afterStore = dropWhile (\l -> parseSlotStore l /= Just (fReg, slotPtr)) rest2
                                           in case afterStore of
                                                (_ : rest3) -> any ("@mlf.worker.4400(" `isInfixOf`) rest3
                                                [] -> False
                                    _ -> False
                                [] -> False
                        Nothing -> False
                    [] -> False
              )
              (tails ls)
      check "Wave 4C-1 CGSlot prefix-force pins same slot across volatile load -> @mlf.force -> volatile store -> @mlf.worker.4400" True
        (hasSameSlotForceStoreThenCall (lines slotWorker))

  -- 1c. Wave 4C-1 Astra D5 Guardrail: first-error order `let b = quotInt u 0 in let a = error "A" in seq a b`
  --     MUST keep `b` behind barrier (never evaluate quot-by-zero before panic "A").
  let bErr = name 4415
      aErr = name 4416
      fErr = name 4417
      uErr = name 4418
      progFirstErr =
        letE fErr
          ( lamE uErr $
              letE bErr (prim T.PQuotInt [IR.CVar uErr, intLit 0]) $
                letE aErr (errE "A") $
                  seqE (IR.CVar aErr) (IR.CVar bErr)
          )
          (appE (IR.CVar fErr) (intLit 0))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty progFirstErr of
    T.Left err -> fail ("Wave 4C-1 first-error codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          errWorker = extractWorker (4417 :: Int) ir
      check "Wave 4C-1 first-error order suspends bErr behind error A barrier" True
        (hasThunk errWorker && "@mlf_prim1(i64 55," `isInfixOf` errWorker && not ("@mlf_quot_int(" `isInfixOf` errWorker))

  -- 2. Wave 4C-2a: 0-arg pure tail-let contification lifts multi-branch tail let
  --    to `CJoin JoinPure j []` with CoreLint pass, zero empty PHI, and zero thunk.
  let fTail = name 4420
      tagArg = name 4421
      valArg = name 4422
      resumeLet = name 4423
      tailProg =
        letE fHelp (lamE pArg (prim T.PQuotInt [IR.CVar pArg, intLit 3])) $
          letE fTail
            ( lamE tagArg $
                lamE valArg $
                  letE resumeLet (appE (IR.CVar fHelp) (IR.CVar valArg)) $
                    caseE (IR.CVar tagArg)
                      [ IR.CoreAlt (T.XConstructorPattern (H.literal "Pair") [T.Nothing, T.Nothing]) (IR.CVar resumeLet),
                        IR.CoreAlt (T.XConstructorPattern (H.literal "Box") [T.Nothing]) (IR.CVar resumeLet),
                        IR.CoreAlt (T.XConstructorPattern (H.literal "Empty") []) (intLit 0)
                      ]
            )
            (appsE (IR.CVar fTail) [IR.CCon (H.literal "Empty"), intLit 9])
  case Core.optimizeProgramCore True IS.empty tailProg of
    T.Left err -> fail ("Wave 4C-2a CoreLint failed: " ++ H.unpack err)
    T.Right optTail -> do
      check "Wave 4C-2a lifts multi-branch 0-arg tail let into CJoin JoinPure _ []" True (hasZeroArgJoin optTail)
      case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty optTail of
        T.Left err -> fail ("Wave 4C-2a codegen failed: " ++ H.unpack err)
        T.Right (_, chunks) -> do
          let ir = unlines (map H.unpack chunks)
              tailWorker = extractWorker (4420 :: Int) ir
          check "Wave 4C-2a emits direct join label with zero thunk and zero join-param phi" True
            ("join." `isInfixOf` tailWorker && not (hasThunk tailWorker) && not ("%jp." `isInfixOf` tailWorker))

  -- 2b. Wave 4C-2a Astra D5 Guardrail: 0-arg CJoin single-use capture avoidance
  --     `let x = addInt y 1 in case scrut of { Box y -> x; Empty -> 0 }`
  --     MUST NOT inline `addInt y 1` under shadowed `Box y`!
  let yOuter = name 4430
      scrutArg = name 4431
      xCap = name 4432
      capProg =
        lamE yOuter $
          lamE scrutArg $
            letE xCap (prim T.PAddInt [IR.CVar yOuter, intLit 1]) $
              caseE (IR.CVar scrutArg)
                [ IR.CoreAlt (T.XConstructorPattern (H.literal "Box") [T.Just yOuter]) (IR.CVar xCap),
                  IR.CoreAlt (T.XConstructorPattern (H.literal "Empty") []) (intLit 0)
                ]
  case Core.optimizeProgramCore True IS.empty capProg of
    T.Left err -> fail ("Wave 4C-2a capture-avoidance CoreLint failed: " ++ H.unpack err)
    T.Right optCap -> do
      check "Wave 4C-2a keeps CJoin JoinPure [] rather than capturing shadowed Box y" True (hasZeroArgJoin optCap)
      check "Wave 4C-2b-i refuses to sink xCap under shadowed Box y" False
        (case Core.sinkSingleBranchLets True IS.empty capProg of
          IR.CLam _ _ (IR.CLam _ _ (IR.CCase _ _ _ _)) -> True
          _ -> False)

  -- A unique call below a lambda can move its recursive group there only
  -- if the lambda does not capture an otherwise free name in a definition.
  let rec = name 4433
      arg = name 4434
      nested = name 4435
      sinkable rhs callBody = Core.contifyCore True IR.JoinPure IS.empty $
        letRecE [(rec, lamE arg rhs)] (lamE nested callBody)
      soleCall = appE (IR.CVar rec) (IR.CVar nested)
      joined t = case t of
        IR.CLam _ _ (IR.CJoinRec IR.JoinPure _ _) -> True
        _ -> False
      held t = case t of
        IR.CLetRec _ (IR.CLam _ _ _) -> True
        _ -> False
  check "unique recursive call permits locally shadowed captures" True
    (joined (sinkable (letE nested (IR.CVar arg) (IR.CVar nested)) soleCall))
  check "unique recursive call retains group outside capturing lambda" True
    (held (sinkable (IR.CVar nested) soleCall))
  check "multiple recursive calls block unique-site sinking" False
    (joined (sinkable (IR.CVar arg) (prim T.PAddInt [soleCall, soleCall])))
  -- 3. Wave 4C-2b-i: Loop-safe single-branch CLet sinking positive + negative guardrails.
  let cFlag = name 4440
      cA = name 4441
      cB = name 4442
      cCold = name 4443
      cLamArg = name 4444
      ifSinkTerm =
        lamE cFlag $
          lamE cA $
            lamE cB $
              letE cCold (prim T.PAddInt [IR.CVar cA, IR.CVar cB]) $
                ifE (IR.CVar cFlag) (intLit 1) (IR.CVar cCold)
      sunkIf = Core.sinkSingleBranchLets True IS.empty ifSinkTerm
  check "Wave 4C-2b-i sinks single-branch CLet into PIfThenElse else branch" True
    (case sunkIf of
      IR.CLam _ _ (IR.CLam _ _ (IR.CLam _ _ (IR.CApp (IR.CApp (IR.CApp (IR.CPrim T.PIfThenElse) _) (IR.CInt 1)) elseArm))) ->
        containsLet 4443 elseArm
      _ -> False)

  let lamNoSinkTerm =
        lamE cA $
          lamE cB $
            letE cCold (prim T.PAddInt [IR.CVar cA, IR.CVar cB]) $
              lamE cLamArg (prim T.PAddInt [IR.CVar cCold, IR.CVar cLamArg])
      sunkLam = Core.sinkSingleBranchLets True IS.empty lamNoSinkTerm
  check "Wave 4C-2b-i refuses to sink CLet under CLam (preserves call-by-need sharing)" True
    (case sunkLam of
      IR.CLam _ _ (IR.CLam _ _ (IR.CLet n _ _ (IR.CLam _ _ _))) -> X.nameId n == 4443
      _ -> False)

  let joinNoSinkTerm =
        lamE cA $
          lamE cB $
            letE cCold (prim T.PAddInt [IR.CVar cA, IR.CVar cB]) $
              IR.CJoin IR.JoinPure (name 4445) [] (IR.CVar cCold) (IR.CJump (name 4445) [])
      sunkJoin = Core.sinkSingleBranchLets True IS.empty joinNoSinkTerm
  check "Wave 4C-2b-i refuses to sink CLet into CJoin (micro-check #2)" True
    (case sunkJoin of
      IR.CLam _ _ (IR.CLam _ _ (IR.CLet n _ _ (IR.CJoin _ _ _ _ _))) -> X.nameId n == 4443
      _ -> False)

  -- 3b. Wave 4C-2b-i + 4C-2a M2.5b & #184 Deep CLet Spine O(N) & 8 MiB stack guard (4096 + 32768).
  let mkDeepLetChain nDepth =
        let go i acc
              | i <= 0 = acc
              | otherwise =
                  let cur = name (50000 + i)
                      prev = if i == 1 then intLit 1 else IR.CVar (name (50000 + i - 1))
                   in go (i - 1) (letE cur (prim T.PAddInt [prev, intLit 1]) acc)
            leaf =
              caseE (IR.CVar (name (50000 + nDepth)))
                [ IR.CoreAlt (T.XConstructorPattern (H.literal "Empty") []) (intLit 0),
                  IR.CoreAlt (T.XDefaultPattern T.Nothing) (IR.CVar (name (50000 + nDepth)))
                ]
         in go nDepth leaf
      deep4096 = mkDeepLetChain 4096
      deep32768 = mkDeepLetChain 32768
      sunkDeep4096 = Core.sinkSingleBranchLets True IS.empty deep4096
      sunkDeep32768 = Core.sinkSingleBranchLets True IS.empty deep32768
      contifiedDeep4096 = Core.contifyCore True IR.JoinPure IS.empty sunkDeep4096
  check "Wave 4C-2b-i handles 4096-deep CLet spine in O(N)/O(1) stack" True
    (Core.maxCoreIdentity sunkDeep4096 >= 54096)
  check "Wave 4C-2b-i handles 32768-deep CLet spine in O(N)/O(1) stack" True
    (Core.maxCoreIdentity sunkDeep32768 >= 82768)
  check "Wave 4C-2a handles 4096-deep CLet spine cleanly without O(N^2)" True
    (Core.maxCoreIdentity contifiedDeep4096 >= 54096)

  -- 4. Wave 4C-2b-ii: StrictFields.infer safe local PSeq + recHole/global/L149 guardrails.
  let boxArities = M.fromList H.v_compareString [(H.literal "Box", 1)]
      lookupBox m = case M.lookup H.v_compareString (H.literal "Box") m of
        T.Nothing -> Nothing
        T.Just xs -> Just xs
      mkBoxFn = name 4460
      mkBoxX = name 4461
      mkBoxTerm =
        letE mkBoxFn (lamE mkBoxX (seqE (IR.CVar mkBoxX) (appE (IR.CCon (H.literal "Box")) (IR.CVar mkBoxX)))) $
          appE (IR.CVar mkBoxFn) (intLit 1)
      mkBoxFacts = Fields.infer boxArities (A.analyze mkBoxTerm) mkBoxTerm
  check "Wave 4C-2b-ii StrictFields.infer marks local PSeq worker param Box field WHNF"
    (Just [True])
    (lookupBox mkBoxFacts)

  let recHoleX = name 4462
      recHoleTerm = letRecE [(recHoleX, intLit 7)] (seqE (IR.CVar recHoleX) (appE (IR.CCon (H.literal "Box")) (IR.CVar recHoleX)))
      recHoleFacts = Fields.infer boxArities (A.analyze recHoleTerm) recHoleTerm
  check "Wave 4C-2b-ii StrictFields.infer keeps recHole PSeq Box field False"
    (Just [False])
    (lookupBox recHoleFacts)

  let globalG = name 4463
      globalTerm = seqE (IR.CVar globalG) (appE (IR.CCon (H.literal "Box")) (IR.CVar globalG))
      globalFacts = Fields.infer boxArities (A.analyze globalTerm) globalTerm
  check "Wave 4C-2b-ii StrictFields.infer keeps out-of-scope global PSeq Box field False"
    (Just [False])
    (lookupBox globalFacts)

  let l149Flag = name 4464
      l149P = name 4465
      l149X = name 4466
      l149Q = name 4467
      l149Fn = name 4468
      l149Term =
        letE l149Fn
          ( lamE l149Flag $
              lamE l149P $
                ifE (IR.CVar l149Flag)
                  ( letE l149X (prim T.PQuotInt [IR.CVar l149P, intLit 3]) $
                      letE l149Q (appE (IR.CCon (H.literal "Box")) (IR.CVar l149X)) $
                        seqE (IR.CVar l149P) (seqE (IR.CVar l149X) (IR.CVar l149Q))
                  )
                  (appE (IR.CCon (H.literal "Box")) (intLit 0))
          )
          (appsE (IR.CVar l149Fn) [IR.CBool True, intLit 9])
      l149Facts = Fields.infer boxArities (A.analyze l149Term) l149Term
  check "Wave 4C-2b-ii StrictFields.infer L149 tightening keeps blocked-prefix CLet Box field False"
    (Just [False])
    (lookupBox l149Facts)

  -- 4b. Wave 4C v2 regressions: inferEvaluated (locals skipped), occursFreeId shadowing,
  --     intervening CLet sinking/capture-refusal, and checkTailCall0 shadowing/non-tail guard.
  check "Wave 4C-2b-ii StrictFields.inferEvaluated still marks recHole PSeq Box field True"
    (Just [True])
    (lookupBox (Fields.inferEvaluated boxArities (A.analyze recHoleTerm) recHoleTerm))
  check "Wave 4C-2b-ii StrictFields.inferEvaluated still marks global PSeq Box field True"
    (Just [True])
    (lookupBox (Fields.inferEvaluated boxArities (A.analyze globalTerm) globalTerm))

  let shOuter = name 4470
      shInter = name 4471
      shScrut = name 4472
      shSinkPastLet =
        lamE shScrut $
          letE shOuter (prim T.PAddInt [IR.CVar shScrut, intLit 1]) $
            letE shInter (prim T.PAddInt [IR.CVar shScrut, intLit 2]) $
              caseE (IR.CVar shInter)
                [ IR.CoreAlt (T.XConstructorPattern (H.literal "Box") [T.Nothing]) (IR.CVar shOuter),
                  IR.CoreAlt (T.XConstructorPattern (H.literal "Empty") []) (intLit 0)
                ]
      sunkPastLet = Core.sinkSingleBranchLets True IS.empty shSinkPastLet
  check "Wave 4C-2b-i sinks CLet past independent intervening CLet into unique CCase arm" True
    (case sunkPastLet of
      IR.CLam _ _ (IR.CLet b _ _ (IR.CCase _ _ _ [IR.CoreAlt _ arm0, _])) ->
        X.nameId b == 4471 && containsLet 4470 arm0
      _ -> False)

  let shCapRefuse =
        lamE shScrut $
          lamE shInter $
            letE shOuter (prim T.PAddInt [IR.CVar shInter, intLit 1]) $
              letE shInter (prim T.PAddInt [IR.CVar shScrut, intLit 2]) $
                caseE (IR.CVar shScrut)
                  [ IR.CoreAlt (T.XConstructorPattern (H.literal "Box") [T.Nothing]) (IR.CVar shOuter),
                    IR.CoreAlt (T.XConstructorPattern (H.literal "Empty") []) (intLit 0)
                  ]
      sunkCapRefuse = Core.sinkSingleBranchLets True IS.empty shCapRefuse
  check "Wave 4C-2b-i refuses to sink CLet past intervening CLet that captures rhs free var" True
    (case sunkCapRefuse of
      IR.CLam _ _ (IR.CLam _ _ (IR.CLet n _ _ (IR.CLet b _ _ _))) ->
        X.nameId n == 4470 && X.nameId b == 4471
      _ -> False)

  let ctFlag = name 4473
      ctArg = name 4474
      ctLet = name 4475
      ctShadowedNonTail =
        lamE ctFlag $
          lamE ctArg $
            letE ctLet (prim T.PQuotInt [IR.CVar ctArg, intLit 3]) $
              ifE (IR.CVar ctFlag)
                (IR.CVar ctLet)
                (appE (lamE ctLet (prim T.PAddInt [IR.CVar ctLet, intLit 1])) (intLit 9))
      ctShadowedOpt = Core.contifyCore True IR.JoinPure IS.empty ctShadowedNonTail
  check "Wave 4C-2a checkTailCall0 respects CLam shadowing and contifies outer 0-arg tail let" True
    (hasZeroArgJoin ctShadowedOpt)

  let ctEscapes =
        lamE ctFlag $
          lamE ctArg $
            letE ctLet (prim T.PQuotInt [IR.CVar ctArg, intLit 3]) $
              ifE (IR.CVar ctFlag)
                (IR.CVar ctLet)
                (prim T.PAddInt [IR.CVar ctLet, intLit 1])
      ctEscapesOpt = Core.contifyCore True IR.JoinPure IS.empty ctEscapes
  check "Wave 4C-2a checkTailCall0 rejects non-tail use in sibling branch" False
    (hasZeroArgJoin ctEscapesOpt)

  let target = name 4480
      value = IR.CVar target
      singleUse arg = letE target (lamE ctArg (IR.CVar ctArg)) (appE value arg)
      becomesJoin arg = case Core.contifyCore True IR.JoinPure IS.empty (singleUse arg) of
        IR.CJoin _ j _ _ _ -> X.nameId j == X.nameId target
        _ -> False
      args = [value, appE (var 33) value, lamE target value, letE target value value,
              letRecE [(target,value)] value,
              IR.CJoin IR.JoinPure target [] value (IR.CJump target []),
              IR.CJoinRec IR.JoinPure [(target,[],value)] (IR.CJump target []),
              IR.CJoin IR.JoinPure ctLet [(IR.RepPtr,target)] value (IR.CJump ctLet [var 33]),
              IR.CCase value (T.Just target) IR.RepPtr [IR.CoreAlt (T.XDefaultPattern T.Nothing) value],
              caseE (var 33) [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just target]) value]]
  forM_ args $ \arg ->
    check "tail-call argument escape follows the independent lexical free-name set"
      (Set.notMember (X.nameId target) (free arg)) (becomesJoin arg)
  let targets = IS.singleton (X.nameId target)
  check "jump-only search ignores ordinary variables" False (Core.hasJumpTo targets value)
  check "jump-only search sees a free jump target" True (Core.hasJumpTo targets (IR.CJump target []))

  -- 5. Wave 4C v2 Astra Max HOLD Closure Regressions:
  -- 5a. P0: StrictFields.readyBeforeLet across 4097-instruction outline boundary (0-skip soundness).
  let p0Xs = [name (fromIntegral (70000 + i)) | i <- [1 .. 9 :: Int]]
      p0Pad = IR.CLetRec [(name (fromIntegral (71000 + i)), IR.RepPtr, intLit 1) | i <- [1 .. 2500 :: Int]] (intLit 0)
      p0Y = name 70100
      p0Z = name 70101
      p0B = name 70102
      p0SeqCore a b = IR.mkSeqCore IR.RepPtr a b
      p0InnerCase =
        caseE (IR.CVar p0Z)
          [ IR.CoreAlt
              (T.XConstructorPattern (H.literal "Box") [T.Just p0B])
              (ifE (IR.CVar p0B) (intLit 7) (intLit 9))
          ]
      p0Seq70 = iterate (p0SeqCore (intLit 0)) p0InnerCase !! 70
      p0R =
        letE p0Y (prim T.PEqInt [IR.CVar (name 70001), intLit 1]) $
          letE p0Z (appE (IR.CCon (H.literal "Box")) (IR.CVar p0Y)) $
            foldr (\x acc -> p0SeqCore (IR.CVar x) acc) (p0SeqCore (IR.CVar p0Y) p0Seq70) p0Xs
      p0Outer = foldr (\x acc -> p0SeqCore (IR.CVar x) acc) (p0SeqCore p0Pad p0R) p0Xs
      p0Prog = foldr (\(i, x) acc -> letE x (intLit (fromIntegral i)) acc) p0Outer (zip [1 :: Int ..] p0Xs)
  check "Wave 4C P0 StrictFields.infer rejects non-first readyBeforeLet across outline boundary"
    (Just [False])
    (lookupBox (Fields.infer boxArities (A.analyze p0Prog) p0Prog))
  check "Wave 4C P0 StrictFields.inferEvaluated also rejects non-first readyBeforeLet"
    (Just [False])
    (lookupBox (Fields.inferEvaluated boxArities (A.analyze p0Prog) p0Prog))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty p0Prog of
    T.Left err -> fail ("Wave 4C P0 outline-boundary codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          splitFns [] = []
          splitFns (l : rest)
            | "define private ptr @mlf.code." `isPrefixOf` l =
                let (body, after) = span (/= "}") rest
                 in unlines (l : body) : splitFns after
            | otherwise = splitFns rest
          outlinedFns =
            filter
              (\fn -> "inttoptr (i64 6 to ptr)" `isInfixOf` fn && "inttoptr (i64 15 to ptr)" `isInfixOf` fn)
              (splitFns (lines ir))
          hasForceBetweenLoadAndCmp fn =
            let ls = lines fn
                afterCase = dropWhile (not . ("case." `isPrefixOf`)) ls
                beforeCmp = takeWhile (not . ("icmp eq ptr " `isInfixOf`)) afterCase
             in any ("load ptr, ptr " `isInfixOf`) beforeCmp && any ("call ptr @mlf.force(" `isInfixOf`) beforeCmp
      check "Wave 4C P0 outlines R and forces Box field before Bool icmp" True
        (not (null outlinedFns) && all hasForceBetweenLoadAndCmp outlinedFns)

  -- 5b. Test Hardening: conditional-branch-only-demanded worker param PSeq + bare lambda Fields.infer.
  let condBoxFn = name 70200
      condBoxFlag = name 70201
      condBoxX = name 70202
      condBoxTerm =
        letE condBoxFn
          ( lamE condBoxFlag $
              lamE condBoxX $
                ifE (IR.CVar condBoxFlag)
                  (seqE (IR.CVar condBoxX) (appE (IR.CCon (H.literal "Box")) (IR.CVar condBoxX)))
                  (appE (IR.CCon (H.literal "Box")) (intLit 0))
          )
          (appsE (IR.CVar condBoxFn) [IR.CBool True, intLit 1])
      bareLamX = name 70203
      bareLamTerm = lamE bareLamX (seqE (IR.CVar bareLamX) (appE (IR.CCon (H.literal "Box")) (IR.CVar bareLamX)))
  check "Wave 4C StrictFields.infer marks conditional-branch-only-demanded worker param PSeq Box field True"
    (Just [True])
    (lookupBox (Fields.infer boxArities (A.analyze condBoxTerm) condBoxTerm))
  check "Wave 4C StrictFields.infer marks bare lambda (fs = empty) local PSeq Box field True"
    (Just [True])
    (lookupBox (Fields.infer boxArities M.empty bareLamTerm))

  -- 5c. P1 #1: contifyCore avoids forcing body' on deep branchless CLet chains (O(1) stack).
  let mkBranchlessLets nDepth =
        let go i acc
              | i <= 0 = acc
              | otherwise =
                  let cur = name (fromIntegral (80000 + i))
                      prev = if i == 1 then intLit 0 else IR.CVar (name (fromIntegral (80000 + i - 1)))
                   in go (i - 1) (letE cur (prim T.PAddInt [prev, intLit 1]) acc)
         in go nDepth (IR.CVar (name (fromIntegral (80000 + nDepth))))
      branchlessContified = Core.contifyCore True IR.JoinPure IS.empty (mkBranchlessLets (65536 :: Int))
      isHeadLet (IR.CLet _ _ _ _) = True
      isHeadLet _ = False
  check "Wave 4C P1 #1 contifyCore handles 65536 branchless CLets cleanly" True
    (isHeadLet branchlessContified && Core.maxCoreIdentity branchlessContified >= 145536)

  -- 5d. P1 #2: bounded node budgets refuse oversized sinkSingleBranchLets and 0-arg contifyCore conservatively.
  let mkBigExpr depth
        | depth <= 0 = intLit 1
        | otherwise =
            let sub = mkBigExpr (depth - 1)
             in prim T.PAddInt [sub, sub]
      bigArm = mkBigExpr (11 :: Int) -- 2048+ nodes (> 2048 sink budget)
      bigFlag = name 70300
      bigLet = name 70301
      bigSinkIf =
        lamE bigFlag $
          letE bigLet (prim T.PAddInt [IR.CVar bigFlag, intLit 1]) $
            ifE (IR.CVar bigFlag) (prim T.PAddInt [bigArm, IR.CVar bigLet]) (intLit 0)
      bigSinkCase =
        lamE bigFlag $
          letE bigLet (prim T.PAddInt [IR.CVar bigFlag, intLit 1]) $
            caseE (IR.CVar bigFlag)
              [ IR.CoreAlt (T.XConstructorPattern (H.literal "Box") [T.Nothing]) (prim T.PAddInt [bigArm, IR.CVar bigLet]),
                IR.CoreAlt (T.XConstructorPattern (H.literal "Empty") []) (intLit 0)
              ]
      bigContifyArm = mkBigExpr (12 :: Int) -- 4096+ nodes (> 4096 contify budget)
      bigContifyTerm =
        lamE bigFlag $
          letE bigLet (prim T.PQuotInt [IR.CVar bigFlag, intLit 3]) $
            ifE (IR.CVar bigFlag) bigContifyArm (IR.CVar bigLet)
      keepsOuterLet term =
        case term of
          IR.CLam _ _ (IR.CLet n _ _ _) -> X.nameId n == 70301
          _ -> False
  check "Wave 4C P1 #2 sinkSingleBranchLets conservatively refuses oversized PIfThenElse arm" True
    (keepsOuterLet (Core.sinkSingleBranchLets True IS.empty bigSinkIf))
  check "Wave 4C P1 #2 sinkSingleBranchLets conservatively refuses oversized CCase arm" True
    (keepsOuterLet (Core.sinkSingleBranchLets True IS.empty bigSinkCase))
  check "Wave 4C P1 #2 contifyCore conservatively refuses oversized 0-arg branch" False
    (hasZeroArgJoin (Core.contifyCore True IR.JoinPure IS.empty bigContifyTerm))

  -- 5e. P1 #3: StrictFields.infer evaluates locals strictly across deep CLam chains.
  let mkDeepLams nDepth =
        let p1 = name 90001
            body = seqE (IR.CVar p1) (appE (IR.CCon (H.literal "Box")) (IR.CVar p1))
            go i acc
              | i <= 0 = acc
              | otherwise = go (i - 1) (lamE (name (fromIntegral (90000 + i))) acc)
         in go nDepth body
  check "Wave 4C P1 #3 StrictFields.infer handles 32768 nested CLams without locals thunk blowup"
    (Just [True])
    (lookupBox (Fields.infer boxArities M.empty (mkDeepLams (32768 :: Int))))

wave5bChecks :: IO ()
wave5bChecks = do
  let strLit s = IR.CString (H.literal s)
      lamE p b = IR.CLam p IR.RepPtr b
      appE = IR.CApp
      appsE = foldl appE
      prim p = appsE (IR.CPrim p)
      ifE c t e = prim T.PIfThenElse [c, t, e]
      extractWorker :: Int -> String -> String
      extractWorker wid ir =
        let hdr = "define private ptr @mlf.worker." ++ show wid ++ "("
         in case dropWhile (not . (hdr `isPrefixOf`)) (lines ir) of
              [] -> ""
              (l : rest) -> unlines (l : takeWhile (/= "}") rest)
      consE h t = appsE (IR.CCon (H.literal ":")) [h, t]
      nilE = IR.CCon (H.literal "[]")
      mkList = foldr consE nilE
      ovStr s = prim T.PTextFromChars [prim T.PTextToChars [strLit s]]
      concatLit xs = prim T.PConcatStringList [mkList xs]
      asCString e = case e of { IR.CString s -> Just (H.unpack s); _ -> Nothing }
      containsPrim target expr = case expr of
        IR.CPrim p -> P.primitiveCode p == P.primitiveCode target
        IR.CApp f a -> containsPrim target f || containsPrim target a
        IR.CLam _ _ b -> containsPrim target b
        IR.CLet _ _ r b -> containsPrim target r || containsPrim target b
        IR.CLetRec ds b -> any (\(_, _, r) -> containsPrim target r) ds || containsPrim target b
        IR.CCase s _ _ alts -> containsPrim target s || any (\(IR.CoreAlt _ r) -> containsPrim target r) alts
        _ -> False

  -- The early projection uses constructor and binder identity. A recursive
  -- declaration group can contain the dictionary, selector, and their caller.
  let selector c = lamE (name 2) (caseE (var 2)
        [IR.CoreAlt (T.XConstructorPattern c [T.Just (name 3)]) (var 3)])
      dict field = appE (IR.CCon "Op") field
      declarations target payload body =
        letRecE [(name 1, selector target), (name 4, dict payload)] body
      call = appE (var 1) (var 4)
      project decls term = fst (O.runFresh (O.fixedPointsWithFields (O.closedFields decls) term) 800)
      known = declarations "Op" (IR.CPrim T.PAddInt) call
      other = declarations "Other" (IR.CPrim T.PAddInt) call
      dynamic = declarations "Op" (var 5) call
      shadow = declarations "Op" (IR.CPrim T.PAddInt) (lamE (name 4) call)
      expectedShadow = lamE (name 0) (appE (selector "Op") (var 0))
  check "resolve a known unary field before inlining" True
    (X.equalErased (IR.CPrim T.PAddInt) (project known call))
  check "different constructor preserves the case" True (X.equalErased call (project other call))
  check "unknown field keeps the selector" True (X.equalErased call (project dynamic call))
  check "freshening keeps a shadowed dictionary dynamic" True
    (X.equalErased (O.optimizeChecked expectedShadow) (O.optimizeChecked shadow))

  -- 1. PTextFromChars (PTextToChars (CString s)) -> CString s, positive & non-literal negative control
  check "Wave 5B folds PTextFromChars (PTextToChars (CString s)) to bare CString"
    (Just "hello-mlf")
    (asCString (O.optimizeChecked (ovStr "hello-mlf")))
  let dynX = name 91001
      dynFromChars = lamE dynX (prim T.PTextFromChars [IR.CVar dynX])
  check "Wave 5B preserves PTextFromChars on non-literal argument"
    True
    (containsPrim T.PTextFromChars (O.optimizeChecked dynFromChars))

  -- 2. PConcatStringList constant list folding (empty, multi-chunk, OverloadedStrings-wrapped, dynamic negative, 10k O(1)-stack)
  check "Wave 5B folds empty PConcatStringList [] to empty CString"
    (Just "")
    (asCString (O.optimizeChecked (concatLit [])))
  check "Wave 5B folds multi-chunk PConcatStringList to single CString"
    (Just "alpha-beta-gamma")
    (asCString (O.optimizeChecked (concatLit [strLit "alpha-", strLit "beta-", strLit "gamma"])))
  check "Wave 5B folds OverloadedStrings-wrapped PConcatStringList to single CString"
    (Just "hi mlf rodata")
    (asCString (O.optimizeChecked (concatLit [ovStr "hi ", ovStr "mlf ", ovStr "rodata"])))
  let dynElem = name 91002
      dynConcat = lamE dynElem (concatLit [strLit "a", IR.CVar dynElem, strLit "c"])
  check "Wave 5B does NOT fold PConcatStringList containing dynamic variable"
    True
    (containsPrim T.PConcatStringList (O.optimizeChecked dynConcat))
  let panicConcat = concatLit [strLit "a", prim T.PPanic [strLit "boom"]]
  check "Wave 5B does NOT fold PConcatStringList containing non-static panic"
    True
    (containsPrim T.PConcatStringList (O.optimizeChecked panicConcat))
  let longList =
        let go 0 acc = acc
            go k acc = let next = consE (ovStr "x") acc in next `seq` go (k - 1) next
         in go (10000 :: Int) nilE
      longFolded = O.optimizeChecked (prim T.PConcatStringList [longList])
  check "Wave 5B folds 10000-element OverloadedStrings PConcatStringList in O(1) stack"
    (Just (10000 :: Int))
    (fmap length (asCString longFolded))

  -- 3. CLetRec closedNestedFields keeps static OverloadedStrings constructor list unlifted (0 thunk_inline)
  let recDataName = name 91010
      recHead = name 91011
      recTail = name 91012
      csList =
        M.fromList H.v_compareString
          [ (H.literal "[]", (0, 0)),
            (H.literal ":", (1, 2)),
            (H.literal "Pair", (2, 2))
          ]
      recDataExpr =
        IR.CLetRec
          [ (recDataName, IR.RepPtr,
              mkList [appsE (IR.CCon (H.literal "Pair")) [ovStr "k1", ovStr "v1"],
                      appsE (IR.CCon (H.literal "Pair")) [ovStr "k2", ovStr "v2"]])
          ]
          (IR.CCase (IR.CVar recDataName) T.Nothing IR.RepPtr
            [ IR.CoreAlt (T.XConstructorPattern (H.literal ":") [T.Just recHead, T.Just recTail])
                (IR.CVar recHead),
              IR.CoreAlt (T.XConstructorPattern (H.literal "[]") [])
                (appsE (IR.CCon (H.literal "Pair")) [ovStr "e", ovStr "e"])
            ])
      recOptimized = O.optimizeChecked recDataExpr
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty False S.empty csList M.empty recOptimized of
    T.Left err -> fail ("Wave 5B CLetRec static rodata codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "Wave 5B CLetRec static OverloadedStrings list folds to static .rodata constants with 0 thunk_inline/construct"
        True
        ("@mlf.ctor.const." `isInfixOf` ir &&
         not ("@mlf_prim1(i64 96," `isInfixOf` ir) &&
         not ("call ptr @mlf.thunk.inline(" `isInfixOf` ir) &&
         not ("call ptr @mlf.construct." `isInfixOf` ir) &&
         not ("call ptr @mlf_concat_string_list(" `isInfixOf` ir))

  let primitivePair a b = appsE (IR.CCon (H.literal "Pair")) [IR.CPrim a, IR.CPrim b]
      compilePair a b =
        case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty False S.empty csList M.empty (primitivePair a b) of
          T.Left err -> fail ("primitive pair codegen failed: " ++ H.unpack err)
          T.Right (_, chunks) -> pure (unlines (map H.unpack chunks))
  purePair <- compilePair T.PAddInt T.PAddInt
  check "closed primitive dictionaries have static fields and no primitive factory calls"
    True
    ("@mlf.primitive.const.8 = " `isInfixOf` purePair &&
     "@mlf.ctor.const." `isInfixOf` purePair &&
     not ("call ptr @mlf_primitive(" `isInfixOf` purePair))
  effectPair <- compilePair T.PGetLine T.PEmptyCallStack
  check "nullary actions and call stacks keep runtime construction"
    True
    (not ("@mlf.primitive.const." `isInfixOf` effectPair) &&
     "call ptr @mlf_primitive(i64 4)" `isInfixOf` effectPair &&
     "call ptr @mlf_primitive(i64 103)" `isInfixOf` effectPair)

  let charsIr text =
        case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty False S.empty csList M.empty
               (prim T.PTextToChars [strLit text]) of
          T.Left err -> fail ("literal characters codegen failed: " ++ H.unpack err)
          T.Right (_, chunks) -> pure (unlines (map H.unpack chunks))
  shortChars <- charsIr (replicate 31 'λ' ++ "𐀀")
  longChars <- charsIr (replicate 33 'a')
  check "literal character spines use scalar count and preserve the long lazy path"
    True
    ("@mlf.ctor.const." `isInfixOf` shortChars &&
     not ("call ptr @mlf_prim1(i64 95," `isInfixOf` shortChars) &&
     "call ptr @mlf_prim1(i64 95," `isInfixOf` longChars)

  -- 4. PSeq on trivial WHNF collapses so nested strict constructors fold into .rodata;
  --    non-WHNF PSeq preserves strictness (negative control).
  let seqPosExpr =
        IR.CLetRec
          [ (recDataName, IR.RepPtr,
              appsE (IR.CCon (H.literal "Pair"))
                [prim T.PSeq [IR.CInt 7, appsE (IR.CCon (H.literal "Pair")) [IR.CInt 7, ovStr "ok"]],
                 ovStr "tail"])
          ]
          (IR.CCase (IR.CVar recDataName) T.Nothing IR.RepPtr
            [ IR.CoreAlt (T.XConstructorPattern (H.literal "Pair") [T.Just recHead, T.Just recTail])
                (IR.CVar recHead)
            ])
      seqPosOpt = O.optimizeChecked seqPosExpr
      seqNegVar = name 91015
      seqNegExpr = lamE seqNegVar (prim T.PSeq [IR.CVar seqNegVar, appsE (IR.CCon (H.literal "Pair")) [IR.CInt 7, ovStr "ok"]])
  check "Wave 5B eliminates PSeq on trivial WHNF literal" False (containsPrim T.PSeq seqPosOpt)
  check "Wave 5B preserves PSeq on non-WHNF variable (negative control)" True (containsPrim T.PSeq (O.optimizeChecked seqNegExpr))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty False S.empty csList M.empty seqPosOpt of
    T.Left err -> fail ("Wave 5B PSeq WHNF rodata codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "Wave 5B nested PSeq-on-WHNF constructor folds to .rodata with 0 thunk_inline/construct"
        True
        ("@mlf.ctor.const." `isInfixOf` ir &&
         not ("call ptr @mlf.thunk.inline(" `isInfixOf` ir) &&
         not ("call ptr @mlf.construct." `isInfixOf` ir))

  -- 5. Root-executable directMap (without globals slot): saturated call (including case branch
  --    in continuationClosure via dynamicResult) invokes direct worker cleanly.
  let impFn = name 91020
      flagArg = name 91021
      rootDirectMap = IM.singleton 91020 (B.DirectWorker (H.literal "@mlf_crate_test_w_0") 2 [0, 1])
      rootStatic = B.staticBindingsWithDirect IM.empty IM.empty rootDirectMap IM.empty
      rootExpr =
        IR.CLet impFn IR.RepPtr (IR.CCon (H.literal "[]"))
          (lamE flagArg
            (IR.CCase (IR.CVar flagArg) T.Nothing IR.RepPtr
              [ IR.CoreAlt (T.XConstructorPattern (H.literal "[]") [])
                  (appsE (IR.CVar impFn) [IR.CInt 1, IR.CInt 2]),
                IR.CoreAlt (T.XConstructorPattern (H.literal ":") [T.Just recHead, T.Just recTail])
                  (appsE (IR.CVar impFn) [IR.CVar recHead, IR.CVar recTail])
              ]))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts rootStatic M.empty False S.empty csList M.empty rootExpr of
    T.Left err -> fail ("Wave 5B root directMap case-branch codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "Wave 5B root directMap invokes @mlf_crate_test_w_0 directly in case branch without application.inline"
        True
        ("declare dso_local ptr @mlf_crate_test_w_0(ptr, ptr)" `isInfixOf` ir &&
         "call ptr @mlf_crate_test_w_0(" `isInfixOf` ir &&
         not ("call ptr @mlf.application.inline(" `isInfixOf` ir))

  -- 6. Wave 5B v2 P0: numeric kernels MUST reject unforced external crate globals (direct,
  --    panic/first-error, unused lazy ioReturn/let payload, and transitive via scalar helper),
  --    while still admitting provably WHNF top-level staticStrings.
  let extFlag = name 92000
      extLazy = name 92001
      p0Static = B.staticBindingsFrom
        (IM.fromList [(92000, H.literal "@mlf_crate_dep_globals"), (92001, H.literal "@mlf_crate_dep_globals_lazy")])
        IM.empty
      p0NonWhnf = IS.difference (B.staticExcludedSet p0Static) (B.staticWhnfSet p0Static)
      p0Fn = name 92010
      p0Arg = name 92011
      p0Helper = name 92012
      p0HelperArg = name 92013
      p0Dead = name 92014
      p0Ignored = name 92015
      p0IfExpr =
        letE p0Fn
          (lamE p0Arg
            (ifE (IR.CVar extFlag) (prim T.PIOReturn [IR.CVar p0Arg]) (prim T.PIOReturn [intLit 9])))
          (appE (IR.CVar p0Fn) (intLit 7))
      p0IfFs = A.analyzeWithDirect (B.staticExcludedSet p0Static) (B.staticWhnfSet p0Static) M.empty IM.empty p0IfExpr
  check "Wave 5B v2 P0 Case 1/2: K.kernelsExcluding rejects direct unforced external global flag"
    True
    (S.null (K.kernelsExcluding p0NonWhnf p0IfFs))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts p0Static M.empty True S.empty csList M.empty p0IfExpr of
    T.Left err -> fail ("Wave 5B v2 P0 Case 1/2 codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          w = extractWorker (92010 :: Int) ir
      check "Wave 5B v2 P0 Case 1/2: emits ordinary worker forcing @mlf_crate_dep_globals without numeric.entry"
        True
        (not ("@mlf.numeric.entry." `isInfixOf` ir) &&
         "@mlf_crate_dep_globals" `isInfixOf` w &&
         "call ptr @mlf.force(" `isInfixOf` w)

  -- A strict field over a crate import is lowered to seq imported (Pair imported y).
  -- The slot may still point to an updated thunk after force. The reader
  -- is allowed to inspect that field without another force.
  let strictImport = prim T.PSeq
        [IR.CVar extFlag, appsE (IR.CCon (H.literal "Pair")) [IR.CVar extFlag, IR.CVar extLazy]]
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts p0Static M.empty True S.empty csList M.empty strictImport of
    T.Left err -> fail ("strict imported field codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let body = lines (unlines (map H.unpack chunks))
          results text = [reg | row <- body, text `isInfixOf` row, reg : _ <- [words row]]
          loaded = results "load ptr, ptr @mlf_crate_dep_globals,"
          lazy = results "load ptr, ptr @mlf_crate_dep_globals_lazy,"
          forced = concatMap (\reg -> results ("call ptr @mlf.force(ptr " ++ reg ++ ")")) loaded
      check "strict imported field does not reload an indirection" 1 (length loaded)
      case (forced, lazy) of
        ([ready], [other]) -> check "constructor uses the forced handle and leaves its lazy field untouched" True
          (any (\row -> "call ptr @mlf.construct.2(" `isInfixOf` row &&
                       ("ptr " ++ ready ++ ", ptr " ++ other ++ ")") `isInfixOf` row) body)
        _ -> fail "missing forced import or lazy import"

  let p0UnusedLetExpr =
        letE p0Fn
          (lamE p0Arg
            (letE p0Dead (appsE (IR.CCon (H.literal "Pair")) [IR.CVar extLazy, IR.CVar p0Arg])
              (prim T.PIOReturn [IR.CVar p0Dead])))
          (appE (IR.CVar p0Fn) (intLit 7))
      p0UnusedLetFs = A.analyzeWithDirect (B.staticExcludedSet p0Static) (B.staticWhnfSet p0Static) M.empty IM.empty p0UnusedLetExpr
  check "Wave 5B v2 P0 Case 3a: K.kernelsExcluding rejects live lazy let payload referencing external global"
    True
    (S.null (K.kernelsExcluding p0NonWhnf p0UnusedLetFs))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts p0Static M.empty True S.empty csList M.empty p0UnusedLetExpr of
    T.Left err -> fail ("Wave 5B v2 P0 Case 3a codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          w = extractWorker (92010 :: Int) ir
      check "Wave 5B v2 P0 Case 3a: ordinary worker packs lazy external global into Pair without @mlf.force or numeric.entry"
        True
        (not ("@mlf.numeric.entry." `isInfixOf` ir) &&
         "@mlf_crate_dep_globals_lazy" `isInfixOf` w &&
         not ("call ptr @mlf.force(" `isInfixOf` w))

  let p0UnusedIoRetExpr =
        letE p0Fn
          (lamE p0Arg
            (prim T.PIOBind
              [ prim T.PIOReturn [IR.CVar extLazy],
                lamE p0Ignored (prim T.PIOReturn [prim T.PAddInt [IR.CVar p0Arg, intLit 2]])
              ]))
          (appE (IR.CVar p0Fn) (intLit 7))
      p0UnusedIoRetFs = A.analyzeWithDirect (B.staticExcludedSet p0Static) (B.staticWhnfSet p0Static) M.empty IM.empty p0UnusedIoRetExpr
  check "Wave 5B v2 P0 Case 3b: K.kernelsExcluding rejects unused ioReturn payload referencing external global"
    True
    (S.null (K.kernelsExcluding p0NonWhnf p0UnusedIoRetFs))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts p0Static M.empty True S.empty csList M.empty p0UnusedIoRetExpr of
    T.Left err -> fail ("Wave 5B v2 P0 Case 3b codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          w = extractWorker (92010 :: Int) ir
      check "Wave 5B v2 P0 Case 3b: ordinary worker does NOT force unused ioReturn external global payload"
        True
        (not ("@mlf.numeric.entry." `isInfixOf` ir) &&
         not ("call ptr @mlf.force(" `isInfixOf` w))

  let p0IndirectExpr =
        letE p0Helper
          (lamE p0HelperArg (ifE (IR.CVar extFlag) (IR.CVar p0HelperArg) (intLit 99)))
          (letE p0Fn
            (lamE p0Arg (prim T.PIOReturn [appE (IR.CVar p0Helper) (IR.CVar p0Arg)]))
            (appE (IR.CVar p0Fn) (intLit 7)))
      p0IndirectFs = A.analyzeWithDirect (B.staticExcludedSet p0Static) (B.staticWhnfSet p0Static) M.empty IM.empty p0IndirectExpr
  check "Wave 5B v2 P0 Case 4: K.kernelsExcluding transitively rejects external global via scalar helper"
    True
    (S.null (K.kernelsExcluding p0NonWhnf p0IndirectFs))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts p0Static M.empty True S.empty csList M.empty p0IndirectExpr of
    T.Left err -> fail ("Wave 5B v2 P0 Case 4 codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
          hWorker = extractWorker (92012 :: Int) ir
      check "Wave 5B v2 P0 Case 4: indirect scalar helper falls back to ordinary worker and forces @mlf_crate_dep_globals"
        True
        (not ("@mlf.numeric.entry." `isInfixOf` ir) &&
         "@mlf_crate_dep_globals" `isInfixOf` hWorker &&
         "call ptr @mlf.force(" `isInfixOf` hWorker)

  -- Positive control: top-level staticString literal (WHNF) IS still admitted by numeric kernels.
  let p0Str = name 92020
      p0StrFn = name 92021
      p0StrArg = name 92022
      p0StrExpr =
        letE p0Str (strLit "hello-static")
          (letE p0StrFn
            (lamE p0StrArg
              (prim T.PIOBind
                [ prim T.PByteArrayFromString [IR.CVar p0Str],
                  lamE p0Ignored (prim T.PIOReturn [prim T.PAddInt [IR.CVar p0StrArg, intLit 1]])
                ]))
            (appE (IR.CVar p0StrFn) (intLit 7)))
      p0StaticWithStr = B.addStaticStrings (IM.singleton 92020 (H.literal "hello-static")) B.NoStaticBindings
      p0StrNonWhnf = IS.difference (B.staticExcludedSet p0StaticWithStr) (B.staticWhnfSet p0StaticWithStr)
      p0StrFs = A.analyzeWithDirect (B.staticExcludedSet p0StaticWithStr) (B.staticWhnfSet p0StaticWithStr) M.empty IM.empty p0StrExpr
  check "Wave 5B v2 P0 Positive: staticString literal remains admitted in K.kernelsExcluding"
    False
    (S.null (K.kernelsExcluding p0StrNonWhnf p0StrFs))
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty csList M.empty p0StrExpr of
    T.Left err -> fail ("Wave 5B v2 P0 staticString positive codegen failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "Wave 5B v2 P0 Positive: staticString numeric kernel compiles cleanly with @mlf.numeric.entry"
        True
        ("@mlf.numeric.entry." `isInfixOf` ir)

  -- 7. Wave 5B v2 P1: O(1) matchSeq on left-nested app chains + under/over-applied PSeq + IR.mkSeqCore.
  let p1F = name 92100
      p1Chain nDepth =
        let go 0 acc = acc
            go k acc = let next = appE acc (intLit 0) in next `seq` go (k - 1) next
         in lamE p1F (go nDepth (IR.CVar p1F))
      (p1ChainOut, _) = O.runFresh (O.identities (p1Chain (4000 :: Int))) 10
  check "Wave 5B v2 P1: 4000-deep left-nested application chain finishes cleanly via O(1) matchSeq"
    (991998 :: H.Int)
    (O.remainingSize 1000000 p1ChainOut)

  let p1Under = appE (IR.CPrim T.PSeq) (intLit 7)
      p1Fn = name 92101
      p1X = name 92102
      p1OverWhnf = lamE p1Fn (appsE (IR.CPrim T.PSeq) [intLit 7, IR.CVar p1Fn, intLit 9])
      p1OverDyn = lamE p1X (lamE p1Fn (appsE (IR.CPrim T.PSeq) [IR.CVar p1X, IR.CVar p1Fn, intLit 9]))
      p1MkSeqWhnf = IR.mkSeqCore IR.RepPtr (intLit 7) (intLit 42)
      p1MkSeqDyn = lamE p1X (IR.mkSeqCore IR.RepPtr (IR.CVar p1X) (intLit 42))
  check "Wave 5B v2 P1: under-applied PSeq is preserved"
    True
    (containsPrim T.PSeq (O.optimizeChecked p1Under))
  check "Wave 5B v2 P1: over-applied PSeq on WHNF reduces to f 9"
    False
    (containsPrim T.PSeq (O.optimizeChecked p1OverWhnf))
  check "Wave 5B v2 P1: over-applied PSeq on non-WHNF variable is preserved"
    True
    (containsPrim T.PSeq (O.optimizeChecked p1OverDyn))
  check "Wave 5B v2 P1: IR.mkSeqCore on WHNF collapses to RHS"
    True
    (case O.optimizeChecked p1MkSeqWhnf of { IR.CInt 42 -> True; _ -> False })
  check "Wave 5B v2 P1: IR.mkSeqCore on non-WHNF variable preserves seq case"
    True
    (case O.optimizeChecked p1MkSeqDyn of
      IR.CLam _ _ body -> case IR.isSeqCore body of { T.Just _ -> True; T.Nothing -> False }
      _ -> False)

  -- 8. Wave 5B v2 Hardening:
  -- 8a. Library-level mixed saturated + escaping/unsaturated use of the same direct-worker symbol
  --     via Lib.emitCrateExecutableWithDirectWorkersAndFacts (positive saturated vs negative mixed).
  let intTy = T.XCon (H.literal "Int") []
      unitTy = T.XCon (H.literal "()") []
      binIntTy = T.XArrow intTy (T.XArrow intTy intTy)
      ioUnitTy = T.XCon (H.literal "IO") [unitTy]
      returnUnitAfter expr =
        T.XApp (T.XApp (T.XPrimitive T.PSeq [intTy, ioUnitTy]) expr)
          (T.XApp (T.XPrimitive T.PIOReturn [unitTy]) (T.XConstructor (H.literal "()") []))
      libImpName = T.XName 93000 (H.literal "addPair")
      libImpKey = H.literal "prov.addPair"
      provSha = H.literal (replicate 64 'a')
      provSym = "@mlf_crate_" ++ replicate 64 'a' ++ "_w_0"
  provLayout <- case Lib.prepareLayout provSha [(libImpKey, H.literal "addPair", binIntTy)] [] of
    T.Left err -> fail ("Wave 5B v2 8a prepareLayout failed: " ++ H.unpack err)
    T.Right l -> pure l
  let libDirectMap = IM.singleton 93000 (B.DirectWorker (H.literal provSym) 2 [0, 1])
      satBody =
        T.XAbs libImpName binIntTy
          (returnUnitAfter (T.XApp (T.XApp (T.XVarTerm libImpName) (T.XIntTerm 1)) (T.XIntTerm 2)))
      partialName = T.XName 93001 (H.literal "partial")
      mixedBody =
        T.XAbs libImpName binIntTy
          (T.XLet partialName (T.XApp (T.XVarTerm libImpName) (T.XIntTerm 1))
            (returnUnitAfter
              (T.XApp (T.XApp (T.XPrimitive T.PAddInt [])
                (T.XApp (T.XApp (T.XVarTerm libImpName) (T.XIntTerm 2)) (T.XIntTerm 3)))
                (T.XApp (T.XVarTerm partialName) (T.XIntTerm 4)))))
  satChecked <- case Checked.check satBody of
    T.Left err -> fail ("Wave 5B v2 8a sat check failed: " ++ H.unpack err)
    T.Right c -> pure c
  mixedChecked <- case Checked.check mixedBody of
    T.Left err -> fail ("Wave 5B v2 8a mixed check failed: " ++ H.unpack err)
    T.Right c -> pure c
  case Lib.emitCrateExecutableWithDirectWorkersAndFacts [] [] [] libDirectMap [(provLayout, libImpKey, 0)] [] M.empty satChecked of
    T.Left err -> fail ("Wave 5B v2 8a saturated emitCrateExecutable failed: " ++ H.unpack err)
    T.Right chunks -> do
      let ir = unlines (map H.unpack chunks)
      check "Wave 5B v2 8a: all-saturated root call emits direct @mlf_crate_prov_w_0"
        True
        (("declare dso_local ptr " ++ provSym ++ "(ptr, ptr)") `isInfixOf` ir &&
         ("call ptr " ++ provSym ++ "(") `isInfixOf` ir)
  case Lib.emitCrateExecutableWithDirectWorkersAndFacts [] [] [] libDirectMap [(provLayout, libImpKey, 0)] [] M.empty mixedChecked of
    T.Left err -> fail ("Wave 5B v2 8a mixed emitCrateExecutable failed: " ++ H.unpack err)
    T.Right chunks -> do
      let ir = unlines (map H.unpack chunks)
      check "Wave 5B v2 8a: mixed saturated + unsaturated use drops @mlf_crate_prov_w_0 cleanly"
        False
        (provSym `isInfixOf` ir)

  -- 8b. NativeCrate OverloadedStrings lowering: builtin IsString String lowers to PTextFromChars
  --     (folding to .rodata), while custom IsString MyText dict and local shadowing do NOT lower.
  let digest64 = H.literal (replicate 64 'b')
      strTy = T.XCon (H.literal "String") []
      charsTy = T.XCon (H.literal "[]") [T.XCon (H.literal "Char") []]
      isStrClass = Artifact.definitionName Artifact.builtinCrateIdentity
        (Modules.Entity (H.literal "MLF.Primitive") (H.literal "IsString") Modules.Class)
      fromStrKey = H.literal ("select_" ++ H.unpack
        (Artifact.definitionName Artifact.builtinCrateIdentity
          (Modules.Entity (H.literal "MLF.Primitive") (H.literal "fromString") (Modules.Method (H.literal "IsString")))))
      dictConName = H.literal ("Dict_" ++ H.unpack isStrClass)
      dummyMethod = [(H.literal "fromString", T.SVar (H.literal "fromString"))]
      strInstDecl = T.SInstanceDecl [] [] isStrClass [T.SCon (H.literal "String") []] dummyMethod
      strInstKey = Artifact.instanceName Artifact.builtinCrateIdentity (H.literal "MLF.Primitive") strInstDecl
      customProvId = H.literal "custom-isstring-prov"
      myTextInstDecl = T.SInstanceDecl [] [] isStrClass [T.SCon (H.literal "MyText") []] dummyMethod
      myTextInstKey = Artifact.instanceName customProvId (H.literal "Custom") myTextInstDecl
      myTextDecl = T.DataDecl (H.literal "MyText") [] [T.ConstructorDecl (H.literal "MyText") [T.Applied (H.literal "[]") [T.Applied (H.literal "Char") []]]]
      dictDecl = T.DataDecl dictConName [H.literal "a"] [T.ConstructorDecl dictConName [T.Function (T.Applied (H.literal "[]") [T.Applied (H.literal "Char") []]) (T.Parameter (H.literal "a"))]]
      fromStrTy = T.XForall (T.XTyVar 0) T.XBot
        (T.XArrow (T.XCon dictConName [T.XVar (T.XTyVar 0)])
          (T.XArrow charsTy (T.XVar (T.XTyVar 0))))
      strDictTy = T.XCon dictConName [strTy]
      myTextTy = T.XCon (H.literal "MyText") []
      myTextDictTy = T.XCon dictConName [myTextTy]
      isStrClassDecl = T.SClassDecl isStrClass [(H.literal "a", T.Star)] []
        [(H.literal "fromString", T.SArrow (T.SCon (H.literal "[]") [T.SCon (H.literal "Char") []]) (T.STVar (H.literal "a")))]
      mkCrateIface cid deps mods ds cls insts loweredDs bs entry objFp =
        Artifact.CrateInterface cid deps mods
          (map (\m -> (m, [])) mods)
          (map (\m -> (m, [])) mods)
          ds cls insts loweredDs bs entry objFp
          (map (\(k, _) -> (k, False)) bs)
          Modules.emptyFrontendMetadata
      depOf iface = (Artifact.crateId iface, H.literal (H.unpack (Artifact.crateId iface) ++ ".mlfci"), Artifact.semanticFingerprint iface)
  loweredDecls <- case Classes.lowerSeparateClasses M.empty [strInstKey, myTextInstKey]
      (T.SClassProgram [myTextDecl] [isStrClassDecl] [strInstDecl, myTextInstDecl] (T.SConstructor (H.literal "()"))) of
    T.Left err -> fail ("Wave 5B v2 8b lowerSeparateClasses failed: " ++ H.unpack err)
    T.Right (T.SProgram ds _, _) -> pure ds
    T.Right _ -> fail "Wave 5B v2 8b lowerSeparateClasses unexpected result"
  let builtinIface = mkCrateIface Artifact.builtinCrateIdentity []
        [H.literal "MLF.Primitive"] [] [isStrClassDecl]
        [(strInstKey, strInstDecl)] loweredDecls
        [(fromStrKey, fromStrTy), (strInstKey, strDictTy)]
        (H.literal "") digest64
      customProvIface = mkCrateIface customProvId [depOf builtinIface]
        [H.literal "Custom"] [myTextDecl] []
        [(myTextInstKey, myTextInstDecl)] []
        [(myTextInstKey, myTextDictTy)]
        (H.literal "") digest64
      fsParam = T.XName 94000 fromStrKey
      strDictParam = T.XName 94001 strInstKey
      myDictParam = T.XName 94002 myTextInstKey
      ovConsumerId = H.literal "ov-consumer"
      okStrKey = Artifact.definitionName ovConsumerId (Modules.Entity (H.literal "Consumer") (H.literal "okStr") Modules.Value)
      customStrKey = Artifact.definitionName ovConsumerId (Modules.Entity (H.literal "Consumer") (H.literal "customStr") Modules.Value)
      shadowedStrKey = Artifact.definitionName ovConsumerId (Modules.Entity (H.literal "Consumer") (H.literal "shadowedStr") Modules.Value)
      okStrName = T.XName 94010 okStrKey
      customStrName = T.XName 94011 customStrKey
      shadowedStrName = T.XName 94012 shadowedStrKey
      shadowFsName = T.XName 94013 (H.literal "fromString")
      shadowDArg = T.XName 94014 (H.literal "d")
      shadowCsArg = T.XName 94015 (H.literal "cs")
      -- Use a long custom input to preserve the dynamic decoder control.
      -- Short constant character spines are independently tested above.
      customInput = "custom-kept-" ++ replicate 32 'a'
      charsOf s = T.XApp (T.XPrimitive T.PTextToChars []) (T.XStringTerm (H.literal s))
      consumerBody =
        T.XLet okStrName
          (T.XApp (T.XApp (T.XTypeApp (T.XVarTerm fsParam) (X.typeApplication strTy)) (T.XVarTerm strDictParam)) (charsOf "builtin-folded"))
        (T.XLet customStrName
          (T.XApp (T.XApp (T.XTypeApp (T.XVarTerm fsParam) (X.typeApplication myTextTy)) (T.XVarTerm myDictParam)) (charsOf customInput))
        (T.XLet shadowedStrName
          (T.XLet shadowFsName
            (T.XAbs shadowDArg strDictTy (T.XAbs shadowCsArg charsTy (T.XStringTerm (H.literal "shadowed-result"))))
            (T.XApp (T.XApp (T.XVarTerm shadowFsName) (T.XVarTerm strDictParam)) (charsOf "shadow-kept")))
          (T.XConstructor (H.literal "()") [])))
  ovEnv <- case Open.environment loweredDecls of
    T.Left err -> fail ("Wave 5B v2 8b Open.environment failed: " ++ H.unpack err)
    T.Right e -> pure e
  ovFrag <- case Open.check ovEnv [(fsParam, fromStrTy), (strDictParam, strDictTy), (myDictParam, myTextDictTy)] consumerBody of
    T.Left err -> fail ("Wave 5B v2 8b Open.check failed: " ++ H.unpack err)
    T.Right f -> pure f
  ovPkgRes <- Open.makePackage ovConsumerId (H.literal "") [(H.literal "Consumer", ovFrag)]
  ovPkg <- case ovPkgRes of
    T.Left err -> fail ("Wave 5B v2 8b Open.makePackage failed: " ++ H.unpack err)
    T.Right p -> pure p
  let ovConsumerIface = mkCrateIface ovConsumerId
        [depOf builtinIface, depOf customProvIface]
        [H.literal "Consumer"] [] [] [] []
        [(okStrKey, strTy), (customStrKey, myTextTy), (shadowedStrKey, strTy)]
        (H.literal "") (Open.packageHash ovPkg)
      ovObj = Artifact.OpenCrateObject ovConsumerIface ovPkg
  case NativeCrate.emitLibrary (H.literal (replicate 64 'c')) [builtinIface, customProvIface, ovConsumerIface] ovObj of
    T.Left err -> fail ("Wave 5B v2 8b emitLibrary failed: " ++ H.unpack err)
    T.Right (T.Left why) -> fail ("Wave 5B v2 8b emitLibrary rejected: " ++ H.unpack why)
    T.Right (T.Right (chunks, _)) -> do
      let ir = unlines (map H.unpack chunks)
          hexStr :: String -> String
          hexStr s = concatMap (\c -> H.unpack (B.hexByte (fromIntegral (fromEnum c)))) s
          toCharsCalls = length (filter ("@mlf_prim1(i64 95," `isInfixOf`) (lines ir))
      check "Wave 5B v2 8b: builtin IsString String lowers and folds to .rodata with 0 PTextFromChars and only 1 PTextToChars (for custom MyText)"
        True
        (hexStr "builtin-folded" `isInfixOf` ir &&
         not ("@mlf_prim1(i64 96," `isInfixOf` ir) &&
         toCharsCalls == 1)
      check "Wave 5B v2 8b: custom IsString MyText and shadowed binder are NOT lowered to PTextFromChars"
        True
        (hexStr customInput `isInfixOf` ir &&
         hexStr "shadowed-result" `isInfixOf` ir &&
         not (hexStr "shadow-kept" `isInfixOf` ir))

  -- 8c. NativeCrate actual `selected` crate-set filtering: only crates reachable from root
  --     have their direct workers declared/called; unreachable provider crates are omitted.
  let mkSimpleProv cid shaStr modName valName fnId arg1Id arg2Id = do
        env <- case Open.environment [] of
          T.Left err -> fail ("Wave 5B v2 8c env failed: " ++ H.unpack err)
          T.Right e -> pure e
        let keyName = Artifact.definitionName cid (Modules.Entity modName valName Modules.Value)
            auxKey = Artifact.definitionName cid (Modules.Entity modName (H.literal "aux") Modules.Value)
            fN = T.XName fnId keyName
            auxN = T.XName (arg2Id + 1) auxKey
            a1 = T.XName arg1Id (H.literal "a")
            a2 = T.XName arg2Id (H.literal "b")
            body = T.XLetRec
              [(fN, binIntTy,
                T.XAbs a1 intTy
                  (T.XAbs a2 intTy
                    (T.XApp (T.XApp (T.XApp (T.XPrimitive T.PIfThenElse [intTy])
                      (T.XApp (T.XApp (T.XPrimitive T.PEqInt []) (T.XVarTerm a1)) (T.XIntTerm 0)))
                      (T.XVarTerm a2))
                      (T.XApp (T.XApp (T.XVarTerm fN)
                        (T.XApp (T.XApp (T.XPrimitive T.PSubInt []) (T.XVarTerm a1)) (T.XIntTerm 1)))
                        (T.XApp (T.XApp (T.XPrimitive T.PAddInt []) (T.XVarTerm a2)) (T.XIntTerm 1))))))]
              (T.XLet auxN (T.XIntTerm 0) (T.XConstructor (H.literal "()") []))
        frag <- case Open.check env [] body of
          T.Left err -> fail ("Wave 5B v2 8c prov check failed: " ++ H.unpack err)
          T.Right f -> pure f
        pkgRes <- Open.makePackage cid (H.literal "") [(modName, frag)]
        pkg <- case pkgRes of
          T.Left err -> fail ("Wave 5B v2 8c prov pkg failed: " ++ H.unpack err)
          T.Right p -> pure p
        let iface = mkCrateIface cid [] [modName] [] [] [] [] [(keyName, binIntTy), (auxKey, intTy)] (H.literal "") (Open.packageHash pkg)
            obj = Artifact.OpenCrateObject iface pkg
        case NativeCrate.emitLibrary (H.literal shaStr) [iface] obj of
          T.Left err -> fail ("Wave 5B v2 8c prov emitLibrary failed: " ++ H.unpack err)
          T.Right (T.Left why) -> fail ("Wave 5B v2 8c prov emitLibrary rejected: " ++ H.unpack why)
          T.Right (T.Right (_, contract)) -> pure (keyName, iface, obj, contract)
  (usedKey, usedIface, usedObj, usedContract) <- mkSimpleProv (H.literal "prov-used") (replicate 64 'd') (H.literal "Used") (H.literal "usedAdd") 95001 95002 95003
  (_, unusedIface, unusedObj, unusedContract) <- mkSimpleProv (H.literal "prov-unused") (replicate 64 'e') (H.literal "Unused") (H.literal "unusedAdd") 95011 95012 95013
  check "Wave 5B v2 8c: both provider contracts export direct workers"
    True
    (not (null (NativeCrate.contractDirectWorkers usedContract)) &&
     not (null (NativeCrate.contractDirectWorkers unusedContract)))
  let selRootId = H.literal "sel-root"
      rootEntryKey = Artifact.definitionName selRootId (Modules.Entity (H.literal "Main") (H.literal "<crate-entry>") Modules.Value)
      rootUsedParam = T.XName 95020 usedKey
      rootMainName = T.XName 95021 rootEntryKey
      rootGoName = T.XName 95022 (H.literal "go")
      rootNArg = T.XName 95023 (H.literal "n")
      rootBody = T.XLet rootMainName
        (T.XLetRec
          [(rootGoName, T.XArrow intTy intTy,
            T.XAbs rootNArg intTy
              (T.XApp (T.XApp (T.XApp (T.XPrimitive T.PIfThenElse [intTy])
                (T.XApp (T.XApp (T.XPrimitive T.PEqInt []) (T.XVarTerm rootNArg)) (T.XIntTerm 0)))
                (T.XIntTerm 0))
                (T.XApp (T.XApp (T.XVarTerm rootUsedParam) (T.XVarTerm rootNArg))
                  (T.XApp (T.XVarTerm rootGoName) (T.XApp (T.XApp (T.XPrimitive T.PSubInt []) (T.XVarTerm rootNArg)) (T.XIntTerm 1))))))]
          (returnUnitAfter (T.XApp (T.XVarTerm rootGoName) (T.XIntTerm 5))))
        (T.XConstructor (H.literal "()") [])
  rootEnv <- case Open.environment [] of
    T.Left err -> fail ("Wave 5B v2 8c root env failed: " ++ H.unpack err)
    T.Right e -> pure e
  rootFrag <- case Open.check rootEnv [(rootUsedParam, binIntTy)] rootBody of
    T.Left err -> fail ("Wave 5B v2 8c root check failed: " ++ H.unpack err)
    T.Right f -> pure f
  rootPkgRes <- Open.makePackage selRootId rootEntryKey [(H.literal "Main", rootFrag)]
  rootPkg <- case rootPkgRes of
    T.Left err -> fail ("Wave 5B v2 8c root pkg failed: " ++ H.unpack err)
    T.Right p -> pure p
  let rootIface = mkCrateIface selRootId
        [depOf usedIface, depOf unusedIface]
        [H.literal "Main"] [] [] [] [] [(rootEntryKey, ioUnitTy)] rootEntryKey (Open.packageHash rootPkg)
      rootObj = Artifact.OpenCrateObject rootIface rootPkg
      mkReq c = (NativeCrate.contractCrate c, NativeCrate.contractIdentity c, map fst (NativeCrate.contractImports c),
        (NativeCrate.contractDirectWorkers c, NativeCrate.contractDirectImports c))
      usedSlot = case NativeCrate.contractDirectWorkers usedContract of { (dw : _) -> Codegen.directExportSlot dw; [] -> -1 }
      unusedSlot = case NativeCrate.contractDirectWorkers unusedContract of { (dw : _) -> Codegen.directExportSlot dw; [] -> -1 }
      usedSym = "@mlf_crate_" ++ H.unpack (NativeCrate.contractIdentity usedContract) ++ "_w_" ++ show usedSlot
      unusedSym = "@mlf_crate_" ++ H.unpack (NativeCrate.contractIdentity unusedContract) ++ "_w_" ++ show unusedSlot
  case NativeCrate.emitProgramFromInterfacesWithDirect M.empty (\_ -> T.Right ())
      [mkReq usedContract, mkReq unusedContract]
      [usedIface, unusedIface, rootIface]
      [usedObj, unusedObj, rootObj]
      (H.literal "sel-root") of
    T.Left err -> fail ("Wave 5B v2 8c emitProgramFromInterfacesWithDirect failed: " ++ H.unpack err)
    T.Right (T.Left missing) -> fail ("Wave 5B v2 8c missing bodies: " ++ show (length missing))
    T.Right (T.Right (chunks, decisions)) -> do
      let ir = unlines (map H.unpack chunks)
          usedNative = any (\(c, m, _) -> H.unpack c == "prov-used" && H.unpack m == "native") decisions
          unusedOmitted = any (\(c, m, _) -> H.unpack c == "prov-unused" && H.unpack m == "unused") decisions
      check "Wave 5B v2 8c: selected marks prov-used native and prov-unused unused"
        True
        (usedNative && unusedOmitted)
      check "Wave 5B v2 8c: selected provider direct worker is declared and called"
        True
        (("declare dso_local ptr " ++ usedSym ++ "(ptr, ptr)") `isInfixOf` ir &&
         ("call ptr " ++ usedSym ++ "(") `isInfixOf` ir)
      check "Wave 5B v2 8c: unselected provider direct worker is NOT declared in root IR"
        False
        (unusedSym `isInfixOf` ir)

wave6aChecks :: IO ()
wave6aChecks = do
  let lamE p b = IR.CLam p IR.RepPtr b
      letE n r b = IR.CLet n IR.RepPtr r b
      appsE = foldl IR.CApp
      prim p = appsE (IR.CPrim p)
      stBind a k = prim T.PSTBind [a, k]
      ioBind a k = prim T.PIOBind [a, k]
      stRet v = prim T.PSTReturn [v]
      runSTApp a = prim T.PRunST [a]

  -- 1. Positive control: scopeSharedCalls must NOT float saturated ST worker calls out of
  --    one-shot PSTBind continuation lambdas (preserving direct @mlf.st.worker. lowering).
  do
    let envP = name 96001
        helperF = name 96002
        hArr = name 96003
        hIdx = name 96004
        hVal = name 96005
        arrN = name 96006
        ignN = name 96007
        helperRhs =
          lamE hArr (lamE hIdx
            (stBind (prim T.PReadSTArray [IR.CVar hArr, IR.CVar hIdx])
              (lamE hVal (stRet (prim T.PAddInt [IR.CVar hVal, intLit 1])))))
        crateBody =
          lamE envP
            (letE helperF helperRhs
              (runSTApp
                (stBind (prim T.PNewSTArray [intLit 2, intLit 10])
                  (lamE arrN
                    (stBind (prim T.PWriteSTArray [IR.CVar arrN, intLit 0, intLit 41])
                      (lamE ignN (appsE (IR.CVar helperF) [IR.CVar arrN, IR.CVar envP])))))))
        (scoped, _) = O.runFresh (O.scopeSharedCalls False IM.empty crateBody) 97000
    check "Wave 6A 1 PSTBind continuation lambda does not float helperF call"
      True
      (X.equalErased crateBody scoped)
    case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty False S.empty M.empty M.empty (IR.CApp scoped (intLit 0)) of
      T.Left err -> fail ("Wave 6A 1 end-to-end ST codegen failed: " ++ H.unpack err)
      T.Right (_, chunks) -> do
        let ir = unlines (map H.unpack chunks)
            workerSym = "@mlf.st.worker." ++ show (O.nameId helperF)
            splitDefs [] = []
            splitDefs (l : ls)
              | "define " `isPrefixOf` l =
                  let (body, rest) = break (== "}") ls
                   in (l : body) : splitDefs (drop 1 rest)
              | otherwise = splitDefs ls
            defs = splitDefs (lines ir)
            callerDefs = [d | d <- defs, any ("@mlf_st_new_array" `isInfixOf`) d]
            callerCallsWorker =
              not (null callerDefs)
                && all (\d -> any (("call ptr " ++ workerSym ++ "(") `isInfixOf`) d) callerDefs
                && all (\d -> not (any ("call ptr @mlf_execute_st_lazy(" `isInfixOf`) d)) callerDefs
            hasWorkerDef = any (\d -> case d of { hdr : _ -> ("define private ptr " ++ workerSym ++ "(") `isPrefixOf` hdr; [] -> False }) defs
        check "Wave 6A 1 caller directly calls helperF @mlf.st.worker. with 0 @mlf_execute_st_lazy"
          True
          (hasWorkerDef && callerCallsWorker)

  -- 2. Positive control: scopeSharedCalls must NOT float calls out of one-shot PIOBind continuation lambdas.
  do
    let ioFn = name 96100
        aVar = name 96101
        bVar = name 96102
        actV = name 96103
        ignV = name 96104
        arities = IM.fromList [(96100, 2)]
        term = ioBind (IR.CVar actV) (lamE ignV (appsE (IR.CVar ioFn) [IR.CVar aVar, IR.CVar bVar]))
        (scoped, nextId) = O.runFresh (O.scopeSharedCalls True arities term) 97100
    check "Wave 6A 2 PIOBind continuation lambda does not float ioFn call"
      True
      (X.equalErased term scoped && nextId == 97100)

  -- 3. Negative/sharing control: nested multi-shot CLam inside PSTBind continuation MUST float
  --    strictly outside inner CLam and strictly inside outer PSTBind continuation.
  do
    let pureFn = name 96200
        aVar = name 96201
        bVar = name 96202
        actV = name 96203
        ignV = name 96204
        cbArg = name 96205
        mapV = name 96206
        xsV = name 96207
        arities = IM.fromList [(96200, 2)]
        pureCall = appsE (IR.CVar pureFn) [IR.CVar aVar, IR.CVar bVar]
        innerCb = lamE cbArg (prim T.PAddInt [pureCall, IR.CVar cbArg])
        term = stBind (IR.CVar actV) (lamE ignV (stRet (appsE (IR.CVar mapV) [innerCb, IR.CVar xsV])))
        (scoped, nextId) = O.runFresh (O.scopeSharedCalls True arities term) 97200
        placedCorrectly = case scoped of
          IR.CApp (IR.CApp (IR.CPrim T.PSTBind) (IR.CVar aOut))
            (IR.CLam iOut _
              (IR.CApp (IR.CPrim T.PSTReturn)
                (IR.CApp (IR.CApp (IR.CVar mOut)
                  (IR.CLet fOut _ rhsOut
                    (IR.CLam cOut _
                      (IR.CApp (IR.CApp (IR.CPrim T.PAddInt) (IR.CVar fUse)) (IR.CVar cUse)))))
                  (IR.CVar xsOut)))) ->
            O.eqName actV aOut
              && O.eqName ignV iOut
              && O.eqName mapV mOut
              && O.eqName xsV xsOut
              && O.eqName cbArg cOut
              && O.eqName cbArg cUse
              && O.nameId fOut == 97200
              && O.eqName fOut fUse
              && X.equalErased pureCall rhsOut
          _ -> False
    check "Wave 6A 3 floated CLet sits outside inner multi-shot CLam and inside outer PSTBind continuation"
      True
      (placedCorrectly && nextId == 97201)

  -- 4. Shadowing control: PSTBind binder shadowing a worker in arities must NOT float inside nested CLam.
  do
    let shadFn = name 96300
        aVar = name 96301
        bVar = name 96302
        actV = name 96303
        cbArg = name 96304
        arities = IM.fromList [(96300, 2)]
        term = stBind (IR.CVar actV) (lamE shadFn (stRet (lamE cbArg (appsE (IR.CVar shadFn) [IR.CVar aVar, IR.CVar bVar]))))
        (scoped, nextId) = O.runFresh (O.scopeSharedCalls True arities term) 97300
    check "Wave 6A 4 PSTBind binder shadowing worker in arities prevents invalid float"
      True
      (X.equalErased term scoped && nextId == 97300)

  -- 4b. Deep PSTBind chain stack-safety control for strict `seq bodyArities` deletion.
  do
    let pureFn = name 96400
        aVar = name 96401
        bVar = name 96402
        cbArg = name 96403
        arities = IM.fromList [(96400, 2)]
        tailExpr = stRet (lamE cbArg (appsE (IR.CVar pureFn) [IR.CVar aVar, IR.CVar bVar]))
        deepTerm =
          foldr
            (\i acc -> stBind (stRet (intLit 0)) (lamE (name (98000 + i)) acc))
            tailExpr
            [1 .. 2500]
        (scoped, nextId) = O.runFresh (O.scopeSharedCalls True arities deepTerm) 200000
    _ <- evaluate scoped
    check "Wave 6A 4b 2500-deep PSTBind chain forces bodyArities without stack overflow and floats tail callback"
      200001
      nextId

  -- 4c. Runtime ST side-effect & lazy-panic semantics control (re-running same ST action across mutation).
  do
    let (r1, r2) =
          H.v_runST
            (H.v_stBind (H.v_newSTArray 1 (10 :: H.Int)) (\arr ->
              let act = H.v_readSTArray arr 0
                  unusedLazy :: H.Int
                  unusedLazy = error "unused-lazy-st-value"
               in H.v_stBind act (\first ->
                    H.v_stBind (H.v_writeSTArray arr 0 99) (\_ ->
                      H.v_stBind (H.v_stReturn unusedLazy) (\_ ->
                        H.v_stBind act (\second ->
                          H.v_stReturn (first, second)))))))
    check "Wave 6A 4c re-running same ST action across mutation preserves distinct effects and keeps unused lazy panic unforced"
      (10 :: H.Int, 99 :: H.Int)
      (r1, r2)

  -- 5. Separate.fingerprintFrom / fingerprintStateFrom 4-way parity:
  --    canonical seeds vs negative/large non-canonical seeds vs non-ASCII Unicode vs nonzero start index.
  do
    let longAscii = concat (replicate 300 "abcdEFGH0123")
        mixedUnicode = concat (replicate 150 "ascii_") ++ "αβγ-漢字-🚀" ++ concat (replicate 150 "_tail")
        samples =
          [ "",
            "a",
            "abc",
            "abcd",
            "hello world 1234567890",
            "αβγ-漢字-🚀",
            longAscii,
            mixedUnicode
          ]
        seeds :: [(H.Int, H.Int)]
        seeds =
          [ (0, 1),
            (12345, 67890),
            (2147483646, 2147483628),
            (-1, 1),
            (-999999, -42),
            (2147483647, 1),
            (1, 2147483629),
            (5000000000, 3000000000)
          ]
    forM_ samples $ \s -> do
      let txt = H.literal s
          chars = H.v_textToChars txt
      forM_ seeds $ \(a, b) -> do
        check ("Wave 6A 5 fingerprintFrom i=0 parity (" ++ take 16 s ++ "," ++ show (a, b) ++ ")")
          (Separate.fingerprintChars chars a b)
          (Separate.fingerprintFrom txt 0 a b)
        check ("Wave 6A 5 fingerprintStateFrom i=0 parity (" ++ take 16 s ++ "," ++ show (a, b) ++ ")")
          (Separate.fingerprintStateChars chars a b)
          (Separate.fingerprintStateFrom txt 0 a b)
      let startIdx = if length s > 3 then 3 else 1
      check ("Wave 6A 5 fingerprintFrom nonzero i parity (" ++ take 16 s ++ ")")
        (Separate.fingerprintIndexedFrom txt startIdx 0 1)
        (Separate.fingerprintFrom txt startIdx 0 1)
      check ("Wave 6A 5 fingerprintStateFrom nonzero i parity (" ++ take 16 s ++ ")")
        (Separate.fingerprintIndexedStateFrom txt startIdx 0 1)
        (Separate.fingerprintStateFrom txt startIdx 0 1)

  -- 6. Bitstream UTF-8 round-trip (ASCII + 2/3/4-byte Unicode + >4096B + direct getUtf8At).
  do
    let utf8Samples =
          [ "",
            "plain ascii identifier 0123456789",
            "café-αβγ-漢字-🚀-end",
            concat (replicate 600 "longAsciiChunk_")
          ]
        vals = map (Bitstream.VText . H.literal) utf8Samples
    encRes <- Bitstream.encode Bitstream.defaultLimits 1 vals
    case encRes of
      T.Left err -> fail ("Wave 6A 6 Bitstream.encode failed: " ++ H.unpack err)
      T.Right bytes -> do
        decRes <- Bitstream.decode Bitstream.defaultLimits 1 bytes
        case decRes of
          T.Left err -> fail ("Wave 6A 6 Bitstream.decode failed: " ++ H.unpack err)
          T.Right decoded -> do
            let got = [H.unpack t | Bitstream.VText t <- decoded]
            check "Wave 6A 6 Bitstream encode/decode UTF-8 round-trip" utf8Samples got
    forM_ utf8Samples $ \s -> do
      let txt = H.literal s
          nBytes = H.v_stringUtf8Length txt
          Bitstream.Read parse = Bitstream.getUtf8At nBytes []
      raw <- Prim.byteArrayFromString txt
      res <- parse (Bitstream.Cursor raw 0 (nBytes * 8))
      case res of
        T.Left err -> fail ("Wave 6A 6 Bitstream.getUtf8At failed: " ++ H.unpack err)
        T.Right (got, _) ->
          check ("Wave 6A 6 Bitstream.getUtf8At parity (" ++ take 16 s ++ ")") s (H.unpack got)

p2aChecks :: IO ()
p2aChecks = do
  -- 1. Whole-program IR dso_local positive & negative controls (including @memcmp & @llvm.* exclusions).
  let eqProg =
        T.XApp
          (T.XApp (T.XPrimitive T.PEqString []) (T.XStringTerm (H.literal "alpha")))
          (T.XStringTerm (H.literal "beta"))
  eqChecked <- case Checked.check eqProg of
    T.Left err -> fail ("P2-A eqProg check failed: " ++ H.unpack err)
    T.Right c -> pure c
  wholeIR <- case LLVM.emitCheckedChunks False eqChecked of
    T.Left err -> fail ("P2-A emitCheckedChunks failed: " ++ H.unpack err)
    T.Right chunks -> pure (unlines (map H.unpack chunks))
  let wholeLines = lines wholeIR
  forM_
    [ "@mlf_ascii_string_indices = external dso_local global i64",
      "@mlf_nursery_base = external dso_local global i64",
      "@mlf_nursery_span = external dso_local global i64",
      "@mlf_nursery_fast = external dso_local global { ptr, ptr, ptr, ptr }",
      "declare dso_local void @mlf_require_runtime_v10_abi()",
      "declare dso_local ptr @mlf_force(ptr)",
      "declare dso_local ptr @mlf_thunk_new(ptr, i64)",
      "declare dso_local ptr @mlf_closure_new(ptr, i64)",
      "declare dso_local ptr @mlf_native_io(ptr, ptr)",
      "declare dso_local ptr @mlf_native_io_value(ptr, ptr)",
      "define dso_local ptr @mlf_entry() {",
      "define dso_local i32 @main(i32 %argc, ptr %argv) {"
    ]
    (\needle -> check ("P2-A whole-program positive: " ++ needle) True (needle `elem` wholeLines))
  check "P2-A negative: @memcmp stays non-dso_local" True ("declare i32 @memcmp(ptr, ptr, i64)" `elem` wholeLines)
  check "P2-A negative: no dso_local on @memcmp" False ("declare dso_local i32 @memcmp" `isInfixOf` wholeIR)
  check "P2-A negative: @llvm.sideeffect stays non-dso_local" True ("declare void @llvm.sideeffect()" `elem` wholeLines)
  check "P2-A negative: no dso_local on any @llvm.* intrinsic"
    []
    [l | l <- wholeLines, "dso_local" `isInfixOf` l, "@llvm." `isInfixOf` l]
  check "P2-A invariant: every @mlf_* declare has dso_local"
    []
    [l | l <- wholeLines, "declare " `isPrefixOf` l, "@mlf_" `isInfixOf` l, not ("declare dso_local " `isPrefixOf` l)]
  check "P2-A invariant: every external global has dso_local"
    []
    [l | l <- wholeLines, "external global" `isInfixOf` l]

  -- 2. Crate library & root adapter dso_local positive & negative controls.
  let intTy = T.XCon (H.literal "Int") []
      unitTy = T.XCon (H.literal "()") []
      idTy = T.XArrow intTy intTy
      ioUnitTy = T.XCon (H.literal "IO") [unitTy]
      idName = T.XName 94000 (H.literal "idInt")
      idArg = T.XName 94001 (H.literal "x")
      libSha = H.literal (replicate 64 'c')
      libKey = H.literal "p2a.idInt"
      libPrefix = "mlf_crate_" ++ replicate 64 'c'
      libTerm = T.XAbs idArg intTy (T.XVarTerm idArg)
  libLayout <- case Lib.prepareLayout libSha [(libKey, H.literal "idInt", idTy)] [] of
    T.Left err -> fail ("P2-A prepareLayout failed: " ++ H.unpack err)
    T.Right l -> pure l
  libProd <- case Lib.exportProduct libLayout (M.singleton libKey (idName, idTy)) of
    T.Left err -> fail ("P2-A exportProduct failed: " ++ H.unpack err)
    T.Right p -> pure p
  libChecked <- case Checked.check (T.XLet idName libTerm libProd) of
    T.Left err -> fail ("P2-A libTerm check failed: " ++ H.unpack err)
    T.Right c -> pure c
  libIR <- case Lib.emitCrateLibrary libLayout libChecked of
    T.Left err -> fail ("P2-A emitCrateLibrary failed: " ++ H.unpack err)
    T.Right chunks -> pure (unlines (map H.unpack chunks))
  let libLines = lines libIR
  forM_
    [ "declare dso_local void @mlf_require_runtime_v10_abi()",
      "declare dso_local void @mlf_register_roots(ptr, ptr)",
      "define dso_local ptr @" ++ libPrefix ++ "_init(ptr %imports) {",
      "define dso_local ptr @" ++ libPrefix ++ "_get(i64 %index) {",
      "declare void @llvm.trap()"
    ]
    (\needle -> check ("P2-A crate library: " ++ needle) True (needle `elem` libLines))
  check "P2-A crate library negative: no dso_local on @llvm.*"
    []
    [l | l <- libLines, "dso_local" `isInfixOf` l, "@llvm." `isInfixOf` l]
  let impVar = T.XName 94002 (H.literal "idInt")
      facVar = T.XName 94003 (H.literal "facInt")
      facSha = H.literal (replicate 64 'd')
      facKey = H.literal "p2a.facInt"
      facPrefix = "mlf_crate_" ++ replicate 64 'd'
  facLayout <- case Lib.prepareLayout facSha [(facKey, H.literal "facInt", idTy)] [] of
    T.Left err -> fail ("P2-A fac prepareLayout failed: " ++ H.unpack err)
    T.Right l -> pure l
  let exeTerm =
        T.XAbs impVar idTy
          (T.XAbs facVar idTy
            (T.XApp
              (T.XApp (T.XPrimitive T.PSeq [intTy, ioUnitTy])
                (T.XApp (T.XVarTerm facVar) (T.XApp (T.XVarTerm impVar) (T.XIntTerm 7))))
              (T.XApp (T.XPrimitive T.PIOReturn [unitTy]) (T.XConstructor (H.literal "()") []))))
  exeChecked <- case Checked.check exeTerm of
    T.Left err -> fail ("P2-A exeTerm check failed: " ++ H.unpack err)
    T.Right c -> pure c
  exeIR <- case Lib.emitCrateExecutableWithDirectFallbacks [(libLayout, libKey, 0), (facLayout, facKey, 1)] [(H.literal ("@" ++ libPrefix ++ "_w_0"), 1)] M.empty exeChecked of
    T.Left err -> fail ("P2-A emitCrateExecutableWithDirectFallbacks failed: " ++ H.unpack err)
    T.Right chunks -> pure (unlines (map H.unpack chunks))
  let exeLines = lines exeIR
  forM_
    [ "declare dso_local ptr @" ++ libPrefix ++ "_get(i64)",
      "declare dso_local ptr @" ++ facPrefix ++ "_init(ptr)",
      "define dso_local ptr @" ++ libPrefix ++ "_w_0(ptr %p0) {",
      "define dso_local ptr @mlf_entry() {",
      "define dso_local i32 @main(i32 %argc, ptr %argv) {"
    ]
    (\needle -> check ("P2-A crate executable: " ++ needle) True (needle `elem` exeLines))

  -- 3. Package.OS.nativeTargetFlags 4-way platform triple matrix.
  forM_
    [ ("x86_64-unknown-linux-gnu", ["-fno-plt", "-march=x86-64-v3"]),
      ("x86_64-pc-linux-gnu", ["-fno-plt", "-march=x86-64-v3"]),
      ("x86_64-linux-gnu", ["-fno-plt", "-march=x86-64-v3"]),
      ("x86_64-unknown-linux", ["-fno-plt", "-march=x86-64-v3"]),
      ("x86_64-pc-linux", ["-fno-plt", "-march=x86-64-v3"]),
      ("amd64-unknown-linux-musl", ["-fno-plt", "-march=x86-64-v3"]),
      ("arm64-apple-darwin25.6.0", ["-mno-outline"]),
      ("aarch64-apple-macos15", ["-mno-outline"]),
      ("aarch64-unknown-linux-gnu", []),
      ("aarch64-unknown-linux", []),
      ("x86_64-pc-windows-gnu", []),
      ("x86_64-windows-linux", []),
      ("x86_64-pc-windows-linux", []),
      ("x86_64-apple-darwin24.0.0", []),
      ("", [])
    ]
    (\(triple, expected) ->
      check ("P2-A nativeTargetFlags " ++ triple) expected (map H.unpack (OS.nativeTargetFlags (H.literal triple))))

step3a1aCurryCollapseChecks :: IO ()
step3a1aCurryCollapseChecks = do
  let add a b = prim T.PAddInt [a, b]
      appsE = foldl appE
      extractAllDefs output = go (lines output)
        where
          go [] = []
          go (l : rest)
            | "define " `isPrefixOf` l =
                let (body, after) = break (== "}") rest
                 in (l, body) : go (drop 1 after)
            | otherwise = go rest
      trimSpaces = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')
      splitByChar sep = foldr step [""]
        where
          step c acc
            | c == sep = "" : acc
            | otherwise = case acc of
                [] -> [[c]]
                x : xs -> (c : x) : xs
      parseAssign line =
        let s = trimSpaces line
         in case break (== '=') s of
              (lhs, '=' : rhs) -> Just (trimSpaces lhs, trimSpaces rhs)
              _ -> Nothing
      verifySharedCurryTerminal termSym totalArity expectedOrder output =
        let header = "define private ptr " ++ termSym ++ "(ptr %env, ptr %arg)"
            bodyLines = case find (\(h, _) -> header `isPrefixOf` h) (extractAllDefs output) of
              Just (_, ls) -> ls
              Nothing -> []
            assigns = [(lhs, rhs) | Just (lhs, rhs) <- map parseAssign bodyLines]
            gepEnvOffsets =
              Map.fromList
                [ (lhs, read offStr :: Int)
                  | (lhs, rhs) <- assigns,
                    Just offStr <-
                      [ case stripPrefix "getelementptr i8, ptr %env, i64 " rhs of
                          Just s -> Just s
                          Nothing -> stripPrefix "getelementptr inbounds i8, ptr %env, i64 " rhs
                      ]
                ]
            slotLoads =
              Map.fromList
                [ (off `div` 8 - 1, lhs)
                  | (lhs, rhs) <- assigns,
                    Just rest <- [stripPrefix "load ptr, ptr " rhs],
                    let ptrReg = takeWhile (/= ',') rest,
                    Just off <- [Map.lookup ptrReg gepEnvOffsets],
                    off >= 8,
                    off `mod` 8 == 0
                ]
            forcedCalls =
              [ (argReg, lhs)
                | (lhs, rhs) <- assigns,
                  Just rest <- [stripPrefix "call ptr @mlf.force(ptr " rhs],
                  let argReg = takeWhile (/= ')') rest
              ]
            forcedMap = Map.fromList forcedCalls
            tailCalls =
              [ (lhs, targetReg, map trimSpaces (splitByChar ',' argsPart))
                | (lhs, rhs) <- assigns,
                  Just rest <- [stripPrefix "tail call ptr " rhs],
                  let (targetReg, parenRest) = break (== '(') rest,
                  '(' : afterOpen <- [parenRest],
                  let argsPart = takeWhile (/= ')') afterOpen
              ]
            retRegs =
              [ trimSpaces r
                | l <- bodyLines,
                  Just r <- [stripPrefix "ret ptr " (trimSpaces l)]
              ]
            matchesUniqueTailRet expectedTarget expectedArgs =
              case tailCalls of
                [(callRes, targetReg, args)] ->
                  targetReg == expectedTarget && args == expectedArgs && retRegs == [callRes]
                _ -> False
         in if null bodyLines
              then False
              else
                if totalArity == 1
                  then
                    let targetRegs = [lhs | (lhs, rhs) <- assigns, rhs == "load ptr, ptr %env, align 8"]
                        noForceEnv = not (any (\(a, _) -> a == "%env") forcedCalls)
                     in case (targetRegs, expectedOrder) of
                          ([targetReg], []) ->
                            noForceEnv
                              && null forcedCalls
                              && matchesUniqueTailRet targetReg ["ptr %arg"]
                          ([targetReg], [0]) ->
                            noForceEnv
                              && case forcedCalls of
                                [("%arg", forcedArg)] -> matchesUniqueTailRet targetReg ["ptr " ++ forcedArg]
                                _ -> False
                          _ -> False
                  else
                    case Map.lookup 0 slotLoads of
                      Nothing -> False
                      Just descReg ->
                        let savedMaybes = [Map.lookup s slotLoads | s <- [1 .. totalArity - 1]]
                            rawRegs = [r | Just r <- savedMaybes] ++ ["%arg"]
                            allSlotsLoaded = length rawRegs == totalArity
                            noForceSlot0 = not (any (\(a, _) -> a == descReg || a == "%env") forcedCalls)
                            expectedForceInputs = [rawRegs !! idx | idx <- expectedOrder]
                            exactForceOrder = map fst forcedCalls == expectedForceInputs
                            targetLoadMatch =
                              [ lhs
                                | (lhs, rhs) <- assigns,
                                  rhs == "load ptr, ptr " ++ descReg ++ ", align 8"
                              ]
                            expectedArgs =
                              [ "ptr " ++ maybe r id (Map.lookup r forcedMap)
                                | (idx, r) <- zip [0 ..] rawRegs,
                                  let _ = idx
                              ]
                            forcedOnlyOrdered =
                              all (\(a, _) -> a `elem` expectedForceInputs) forcedCalls
                            descNeverPassed = not (("ptr " ++ descReg) `elem` expectedArgs)
                         in allSlotsLoaded
                              && noForceSlot0
                              && exactForceOrder
                              && forcedOnlyOrdered
                              && descNeverPassed
                              && case targetLoadMatch of
                                [targetReg] -> matchesUniqueTailRet targetReg expectedArgs
                                _ -> False
      sumVars (x : xs) = foldl add (var x) (map var xs)
      sumVars [] = intLit 0
      seqChain [] body = body
      seqChain (x : xs) body = prim T.PSeq [var x, seqChain xs body]
      lams ids body = IR.mkLam [(name i, IR.RepPtr) | i <- ids] body
      cs = M.fromList H.v_compareString [("Box", (17, 1)), ("Pair", (18, 2))]
      ir term = case Codegen.generatePreparedProgram True S.empty cs M.empty term of
        T.Left why -> fail (H.unpack why)
        T.Right (_, chunks) -> pure (unlines (map H.unpack chunks))
      perWorkerCurries output =
        [ l
          | l <- lines output,
            "define private ptr @mlf.curry." `isPrefixOf` l,
            not ("define private ptr @mlf.curry.step0." `isPrefixOf` l),
            not ("define private ptr @mlf.curry.compact.step." `isPrefixOf` l),
            not ("define private ptr @mlf.curry.env.step(" `isPrefixOf` l),
            not ("define private ptr @mlf.curry.term." `isPrefixOf` l)
        ]
      multiTrampolines output =
        [l | l <- lines output, "define private ptr @mlf.multi." `isPrefixOf` l]
      curryDescLines output =
        [l | l <- lines output, "@mlf.curry.desc." `isPrefixOf` l]
      hasCallTo sym output =
        any (\(_, body) -> any ((sym ++ "(") `isInfixOf`) body) (extractAllDefs output)

  -- 1. width == 0, arity = 1, 2, 3, 4, 7, 9: per-definition trace of slot 0 -> target,
  --    slot 1..k -> force (never forcing slot 0), final tail-call args, align 16 desc, 0 per-worker curry.
  ir1Lazy <- ir (letE (name 7001) (lams [7101] (appE (IR.CCon "Box") (var 7101))) (var 7001))
  ir1Strict <- ir (letE (name 7002) (lams [7102] (add (var 7102) (intLit 1))) (var 7002))
  ir2 <- ir (letE (name 7003) (lams [7103, 7104] (add (var 7103) (var 7104))) (var 7003))
  ir3 <- ir (letE (name 7004) (lams [7105, 7106, 7107] (sumVars [7105, 7106, 7107])) (var 7004))
  ir4 <- ir (letE (name 7005) (lams [7108, 7109, 7110, 7111] (sumVars [7108, 7109, 7110, 7111])) (var 7005))
  ir7 <- ir (letE (name 7006) (lams [7112 .. 7118] (sumVars [7112 .. 7118])) (var 7006))
  ir9 <- ir (letE (name 7007) (lams [7120 .. 7128] (sumVars [7120 .. 7128])) (var 7007))
  check "Step 3A-1a width=0 arity=1 lazy traces @mlf.curry.term.1.lazy (no force, slot 0 -> target) with align 16 desc" True
    ( null (perWorkerCurries ir1Lazy)
        && verifySharedCurryTerminal "@mlf.curry.term.1.lazy" 1 [] ir1Lazy
        && any (\l -> "{ ptr @mlf.worker.7001, ptr @mlf.curry.term.1.lazy, i64 1 }, align 16" `isInfixOf` l) (curryDescLines ir1Lazy)
    )
  check "Step 3A-1a width=0 arity=1 strict traces @mlf.curry.term.1.0 (forces %arg, never %env)" True
    ( null (perWorkerCurries ir1Strict)
        && verifySharedCurryTerminal "@mlf.curry.term.1.0" 1 [0] ir1Strict
    )
  check "Step 3A-1a width=0 arity=2 traces @mlf.curry.term.2.0_1 (slot 0 -> target, slot 1 -> force, 0 per-worker curry)" True
    ( null (perWorkerCurries ir2)
        && "define private ptr @mlf.curry.step0.2(" `isInfixOf` ir2
        && verifySharedCurryTerminal "@mlf.curry.term.2.0_1" 2 [0, 1] ir2
        && "call ptr @mlf.closure.capture.2(" `isInfixOf` ir2
    )
  check "Step 3A-1a width=0 arity=3 traces @mlf.curry.term.3.0_1_2 + compact step.2 with 0 per-worker curry" True
    ( null (perWorkerCurries ir3)
        && "define private ptr @mlf.curry.step0.compact(" `isInfixOf` ir3
        && "define private ptr @mlf.curry.compact.step.2(" `isInfixOf` ir3
        && verifySharedCurryTerminal "@mlf.curry.term.3.0_1_2" 3 [0, 1, 2] ir3
    )
  check "Step 3A-1a width=0 arity=4 traces @mlf.curry.term.4.0_1_2_3 + compact step.3 with 0 per-worker curry" True
    ( null (perWorkerCurries ir4)
        && "define private ptr @mlf.curry.compact.step.3(" `isInfixOf` ir4
        && verifySharedCurryTerminal "@mlf.curry.term.4.0_1_2_3" 4 [0, 1, 2, 3] ir4
    )
  check "Step 3A-1a width=0 arity=7 fits compactClosureWidth=7 with 0 @mlf_env_new calls, 0 env.step, and exact term.7 trace" True
    ( null (perWorkerCurries ir7)
        && "define private ptr @mlf.curry.compact.step.6(" `isInfixOf` ir7
        && verifySharedCurryTerminal "@mlf.curry.term.7.0_1_2_3_4_5_6" 7 [0 .. 6] ir7
        && not ("@mlf.curry.env.step" `isInfixOf` ir7)
        && not (hasCallTo "@mlf_env_new" ir7)
    )
  check "Step 3A-1a width=0 arity=9 uses @mlf.curry.step0.env + env.step + exact term.9 trace with 0 per-worker curry" True
    ( null (perWorkerCurries ir9)
        && "define private ptr @mlf.curry.step0.env(" `isInfixOf` ir9
        && "define private ptr @mlf.curry.env.step(" `isInfixOf` ir9
        && "call ptr @mlf.closure.capture.2(ptr @mlf.curry.env.step," `isInfixOf` ir9
        && "call ptr @mlf.allocate.closure(ptr %code, i64 %count)" `isInfixOf` ir9
        && not (hasCallTo "@mlf_env_new" ir9)
        && verifySharedCurryTerminal "@mlf.curry.term.9.0_1_2_3_4_5_6_7_8" 9 [0 .. 8] ir9
    )

  let wideCurry n =
        let args = take n [72000 ..]
         in ir (letE (name 71000) (lams args (sumVars args)) (var 71000))
  ir62 <- wideCurry 62
  ir63 <- wideCurry 63
  check "Shared variable-width currying fits the smallest nursery block at 62 slots" True
    ( null (perWorkerCurries ir62)
        && hasCallTo "@mlf.allocate.closure" ir62
        && not (hasCallTo "@mlf_env_new" ir62)
    )
  check "Larger workers use unrestricted currying with no truncated capture count" True
    ( not (null (perWorkerCurries ir63))
        && null (curryDescLines ir63)
        && not ("@mlf.curry.env.step" `isInfixOf` ir63)
    )

  -- 2. entryOrder preservation: forcing second parameter BEFORE first parameter (exact slot trace).
  irRevOrder <-
    ir
      ( letE
          (name 7008)
          (lams [7130, 7131] (prim T.PSeq [var 7131, prim T.PSeq [var 7130, add (var 7130) (var 7131)]]))
          (var 7008)
      )
  check "Step 3A-1a reverse entryOrder traces @mlf.curry.term.2.1_0 (forces %arg before slot 1, passes [slot1, %arg], never forces slot 0)" True
    ( null (perWorkerCurries irRevOrder)
        && verifySharedCurryTerminal "@mlf.curry.term.2.1_0" 2 [1, 0] irRevOrder
    )

  -- 3. width == 1 workerMultiDesc: all-lazy points directly to @mlf.worker (0 @mlf.multi.*); strict keeps @mlf.multi.*.
  irCap1Lazy <-
    ir
      ( lams [7201]
          ( letE
              (name 7009)
              (lams [7202, 7203] (appE (appE (IR.CCon "Pair") (var 7201)) (var 7202)))
              (var 7009)
          )
      )
  irCap1Strict <-
    ir
      ( lams [7210]
          ( letE
              (name 7010)
              (lams [7211, 7212] (add (var 7210) (var 7211)))
              (var 7010)
          )
      )
  check "Step 3A-1a width=1 all-lazy workerMultiDesc links @mlf.worker directly with 0 @mlf.multi.*" True
    ( null (multiTrampolines irCap1Lazy)
        && "private unnamed_addr constant { i64, ptr } { i64 2, ptr @mlf.worker.7009 }" `isInfixOf` irCap1Lazy
    )
  check "Step 3A-1a width=1 strict workerMultiDesc retains @mlf.multi.* with musttail" True
    ( length (multiTrampolines irCap1Strict) == 1
        && "musttail call ptr @mlf.worker.7010(" `isInfixOf` irCap1Strict
    )

  -- 4. Negative controls: numericKernel and workerPadding > 0 (bound to exact function 7012).
  let kernelLoop =
        letRecE
          [ ( name 7011,
              lams [7220, 7221]
                ( prim T.PIfThenElse
                    [ prim T.PEqInt [var 7220, intLit 0],
                      prim T.PIOReturn [var 7221],
                      appsE (var 7011) [prim T.PSubInt [var 7220, intLit 1], add (var 7221) (var 7220)]
                    ]
                )
            )
          ]
          (var 7011)
  irKernel <- ir kernelLoop
  check "Step 3A-1a numericKernel negative control keeps ordinary per-worker wrapper" True
    ("@mlf.numeric." `isInfixOf` irKernel && not (null (perWorkerCurries irKernel)) && not ("@mlf.curry.desc." `isInfixOf` irKernel))
  let paddedScc =
        letRecE
          [ ( name 7012,
              lams [7230]
                ( prim T.PIfThenElse
                    [ prim T.PEqInt [var 7230, intLit 0],
                      intLit 1,
                      appsE (var 7013) [prim T.PSubInt [var 7230, intLit 1], intLit 2, intLit 3]
                    ]
                )
            ),
            ( name 7013,
              lams [7231, 7232, 7233]
                ( prim T.PIfThenElse
                    [ prim T.PEqInt [var 7231, intLit 0],
                      add (var 7232) (var 7233),
                      appE (var 7012) (prim T.PSubInt [var 7231, intLit 1])
                    ]
                )
            )
          ]
          (appE (appE (IR.CCon "Pair") (var 7012)) (var 7013))
  irPadded <- ir paddedScc
  let padded7012Wrappers =
        [ (h, body)
          | (h, body) <- extractAllDefs irPadded,
            "define private ptr @mlf.curry." `isPrefixOf` h,
            not ("define private ptr @mlf.curry.term." `isPrefixOf` h),
            any (\l -> "call ptr @mlf.worker.7012(" `isInfixOf` l && "ptr null, ptr null)" `isInfixOf` l) body
        ]
      descMentions7012 = any ("@mlf.worker.7012" `isInfixOf`) (curryDescLines irPadded)
  check "Step 3A-1a workerPadding > 0 negative control binds padded null args and per-worker wrapper to exact worker 7012" True
    (length padded7012Wrappers == 1 && not descMentions7012)

  -- 5. Regression (a): same-shape different-target interleaving shares one dispatcher via distinct descriptors.
  irInterleave <-
    ir
      ( letE
          (name 7020)
          (lams [7301, 7302, 7303] (add (add (var 7301) (var 7302)) (var 7303)))
          ( letE
              (name 7021)
              (lams [7304, 7305, 7306] (prim T.PSubInt [prim T.PSubInt [var 7304, var 7305], var 7306]))
              (appE (appE (IR.CCon "Pair") (var 7020)) (var 7021))
          )
      )
  let interleaveDescs = curryDescLines irInterleave
      descFor target = [takeWhile (/= ' ') l | l <- interleaveDescs, ("{ ptr " ++ target ++ ", ptr @mlf.curry.term.3.0_1_2, i64 3 }, align 16") `isInfixOf` l]
      desc7020 = descFor "@mlf.worker.7020"
      desc7021 = descFor "@mlf.worker.7021"
      countDefs prefix output = length [h | (h, _) <- extractAllDefs output, prefix `isPrefixOf` h]
      closureConstFor descSym output =
        [ takeWhile (/= ' ') l
          | l <- lines output,
            "@mlf.closure.const." `isPrefixOf` l,
            ("ptr @mlf.curry.step0.compact, ptr " ++ descSym ++ ",") `isInfixOf` l
        ]
      cc7020 = if length desc7020 == 1 then closureConstFor (head desc7020) irInterleave else []
      cc7021 = if length desc7021 == 1 then closureConstFor (head desc7021) irInterleave else []
      pairBindsOrdered leftCC rightCC output =
        let leftRef = "ptr getelementptr inbounds (i8, ptr " ++ leftCC ++ ", i64 8)"
            rightRef = "ptr getelementptr inbounds (i8, ptr " ++ rightCC ++ ", i64 8)"
            staticPair = "{ i64 1180172, " ++ leftRef ++ ", " ++ rightRef ++ ", i64 0 }"
            dynPair = "call ptr @mlf.construct.2(i64 18, " ++ leftRef ++ ", " ++ rightRef ++ ")"
         in staticPair `isInfixOf` output || dynPair `isInfixOf` output
  check "Step 3A-1a same-shape different-target workers share one dispatcher with Pair left=7020 and right=7021 bound to distinct descriptors" True
    ( null (perWorkerCurries irInterleave)
        && length desc7020 == 1
        && length desc7021 == 1
        && desc7020 /= desc7021
        && length cc7020 == 1
        && length cc7021 == 1
        && cc7020 /= cc7021
        && pairBindsOrdered (head cc7020) (head cc7021) irInterleave
        && not (pairBindsOrdered (head cc7021) (head cc7020) irInterleave)
        && countDefs "define private ptr @mlf.curry.step0.compact(" irInterleave == 1
        && countDefs "define private ptr @mlf.curry.compact.step.2(" irInterleave == 1
        && countDefs "define private ptr @mlf.curry.term.3.0_1_2(" irInterleave == 1
        && verifySharedCurryTerminal "@mlf.curry.term.3.0_1_2" 3 [0, 1, 2] irInterleave
    )

  -- 6. Regression (b): boundary total width T=7 (compact) vs T=8 (env) + width >= 16 zero dead desc/term.
  let bindCaps srcId ids inner =
        foldr (\i acc -> letE (name i) (appE (var srcId) (intLit i)) acc) inner ids
  irCapT7 <-
    ir
      ( lams [7497]
          ( bindCaps 7497 [7401, 7402, 7403]
              ( letE
                  (name 7022)
                  (lams [7404, 7405, 7406, 7407] (sumVars [7401 .. 7407]))
                  (var 7022)
              )
          )
      )
  irCapT8 <-
    ir
      ( lams [7498]
          ( bindCaps 7498 [7411, 7412, 7413]
              ( letE
                  (name 7023)
                  (lams [7414, 7415, 7416, 7417, 7418] (sumVars [7411 .. 7418]))
                  (var 7023)
              )
          )
      )
  irWidth16 <-
    ir
      ( lams [7499]
          ( bindCaps 7499 [7501 .. 7516]
              ( letE
                  (name 7024)
                  (lams [7520, 7521] (sumVars ([7501 .. 7516] ++ [7520, 7521])))
                  (var 7024)
              )
          )
      )
  check "Step 3A-1a captured T=7 (width=3, arity=4) stays compact with 0 @mlf_env_new calls and exact term.7 trace" True
    ( null (perWorkerCurries irCapT7)
        && "call ptr @mlf.closure.capture.4(" `isInfixOf` irCapT7
        && "define private ptr @mlf.curry.compact.step.4(" `isInfixOf` irCapT7
        && "define private ptr @mlf.curry.compact.step.6(" `isInfixOf` irCapT7
        && verifySharedCurryTerminal "@mlf.curry.term.7.0_1_2_3_4_5_6" 7 [0 .. 6] irCapT7
        && not (hasCallTo "@mlf_env_new" irCapT7)
        && not ("@mlf.curry.env.step" `isInfixOf` irCapT7)
    )
  check "Step 3A-1a captured T=8 (width=3, arity=5) uses inline variable-width captures with exact term.8 trace" True
    ( null (perWorkerCurries irCapT8)
        && "call ptr @mlf.allocate.closure(ptr @mlf.curry.env.step, i64 4)" `isInfixOf` irCapT8
        && not (hasCallTo "@mlf_env_new" irCapT8)
        && "%size = and i64 %aux, 65535" `isInfixOf` irCapT8
        && "define private ptr @mlf.curry.env.step(" `isInfixOf` irCapT8
        && verifySharedCurryTerminal "@mlf.curry.term.8.0_1_2_3_4_5_6_7" 8 [0 .. 7] irCapT8
        && not ("define private ptr @mlf.curry.compact.step." `isInfixOf` irCapT8)
    )
  check "Step 3A-1a width=16 negative control falls back to per-worker wrapper with 0 dead desc and 0 dead term" True
    ( not (null (perWorkerCurries irWidth16))
        && null (curryDescLines irWidth16)
        && not ("@mlf.curry.term." `isInfixOf` irWidth16)
    )

  -- 7. Regression (c): interleaved capture/param first-error order + wide forward & reverse strict order (IntMap lookup).
  irCapInterleave <-
    ir
      ( lams [7601, 7602]
          ( letE
              (name 7025)
              (lams [7603, 7604] (seqChain [7604, 7602, 7603, 7601] (sumVars [7601, 7602, 7603, 7604])))
              (var 7025)
          )
      )
  irWideFwd <-
    ir
      ( letE
          (name 7026)
          (lams [7610 .. 7619] (seqChain [7610 .. 7619] (sumVars [7610 .. 7619])))
          (var 7026)
      )
  irWideRev <-
    ir
      ( letE
          (name 7027)
          (lams [7620 .. 7629] (seqChain (reverse [7620 .. 7629]) (sumVars [7620 .. 7629])))
          (var 7027)
      )
  check "Step 3A-1a capture/param interleaved order traces @mlf.curry.term.4.3_1_2_0 (exact force sequence, never forces slot 0)" True
    ( verifySharedCurryTerminal "@mlf.curry.term.4.3_1_2_0" 4 [3, 1, 2, 0] irCapInterleave
    )
  check "Step 3A-1a wide arity=10 forward strict order traces @mlf.curry.term.10.0_1_2_3_4_5_6_7_8_9" True
    ( null (perWorkerCurries irWideFwd)
        && verifySharedCurryTerminal "@mlf.curry.term.10.0_1_2_3_4_5_6_7_8_9" 10 [0 .. 9] irWideFwd
    )
  check "Step 3A-1a wide arity=10 reverse strict order traces @mlf.curry.term.10.9_8_7_6_5_4_3_2_1_0 (IntMap preserves entryOrder)" True
    ( null (perWorkerCurries irWideRev)
        && verifySharedCurryTerminal "@mlf.curry.term.10.9_8_7_6_5_4_3_2_1_0" 10 (reverse [0 .. 9]) irWideRev
    )

  -- 8. Regression (d): PAP reuse (same partial application saturated twice with all remaining args on compact & env paths).
  let opaqueApply fn arg = appE (appE (var 7700) fn) arg
      opaqueApplyAll = foldl opaqueApply
  irPapReuse <-
    ir
      ( lams [7700]
          ( letE
              (name 7028)
              (lams [7701, 7702, 7703, 7704] (sumVars [7701, 7702, 7703, 7704]))
              ( letE
                  (name 7029)
                  (lams [7711 .. 7718] (sumVars [7711 .. 7718]))
                  ( letE
                      (name 7730)
                      (opaqueApplyAll (var 7028) [intLit 10, intLit 20])
                      ( letE
                          (name 7731)
                          (opaqueApplyAll (var 7029) [intLit 100, intLit 200, intLit 300])
                          ( appE
                              ( appE (IR.CCon "Pair")
                                  ( appE
                                      (appE (IR.CCon "Pair") (opaqueApplyAll (var 7730) [intLit 1, intLit 2]))
                                      (opaqueApplyAll (var 7730) [intLit 3, intLit 4])
                                  )
                              )
                              ( appE
                                  (appE (IR.CCon "Pair") (opaqueApplyAll (var 7731) [intLit 1, intLit 2, intLit 3, intLit 4, intLit 5]))
                                  (opaqueApplyAll (var 7731) [intLit 6, intLit 7, intLit 8, intLit 9, intLit 10])
                              )
                          )
                      )
                  )
              )
          )
      )
  check "Step 3A-1a PAP reuse emits shared compact term.4 and env term.8 with 0 per-worker curry" True
    ( null (perWorkerCurries irPapReuse)
        && "define private ptr @mlf.curry.step0.compact(" `isInfixOf` irPapReuse
        && "define private ptr @mlf.curry.step0.env(" `isInfixOf` irPapReuse
        && verifySharedCurryTerminal "@mlf.curry.term.4.0_1_2_3" 4 [0 .. 3] irPapReuse
        && verifySharedCurryTerminal "@mlf.curry.term.8.0_1_2_3_4_5_6_7" 8 [0 .. 7] irPapReuse
    )

  -- 9. Cache key bump -P2A-1-STEP3A1A-1-STEP3B1A-1 verification.
  case Checked.check (T.XIntTerm 42) of
    T.Left err -> fail ("Step 3A-1a check failed: " ++ H.unpack err)
    T.Right checked -> do
      case (LLVM.checkedInputKey False checked, LLVM.crateInputKey False checked, LLVM.prepareChecked False checked) of
        (T.Right ck, T.Right crk, T.Right prep) -> do
          check "Step 3A-1a checkedInputKey carries -P2A-1-STEP3A1A-1-STEP3B1A-1" True ("-P2A-1-STEP3A1A-1-STEP3B1A-1" `isInfixOf` H.unpack ck)
          check "Step 3A-1a crateInputKey carries -P2A-1-STEP3A1A-1-STEP3B1A-1" True ("-P2A-1-STEP3A1A-1-STEP3B1A-1" `isInfixOf` H.unpack crk)
          check "Step 3A-1a preparedKey carries -P2A-1-STEP3A1A-1-STEP3B1A-1" True ("-P2A-1-STEP3A1A-1-STEP3B1A-1" `isInfixOf` H.unpack (LLVM.preparedKey prep))
        _ -> fail "Step 3A-1a cache key check failed"

step3b1aNewtypeErasureChecks :: IO ()
step3b1aNewtypeErasureChecks = do
  let name i = T.XName i (H.literal ("n" ++ show i))
      named i s = T.XName i (H.literal s)
      var i = IR.CVar (name i)
      intLit = IR.CInt
      dblLit = IR.CDouble
      appE = IR.CApp
      lamE n = IR.CLam n IR.RepPtr
      letE n rhs body = IR.CLet n IR.RepPtr rhs body
      wrapper x ctor = lamE (name x) (IR.mkSeqCore IR.RepPtr (var x) (appE (IR.CCon ctor) (var x)))
      cs =
        M.fromList
          H.v_compareString
          [ ("MkN", (500, 1)),
            ("Meter", (501, 1)),
            ("Fix", (502, 1)),
            ("Loop", (503, 1)),
            ("BoxInt", (504, 1)),
            ("StrictBox", (505, 1)),
            ("Pair", (506, 2))
          ]
      decls =
        [ T.DataDecl "MkN" [] [T.ConstructorDecl "MkN" [T.Applied "Int" []]],
          T.DataDecl "Meter" [] [T.ConstructorDecl "Meter" [T.Applied "Double" []]],
          T.DataDecl "Fix" ["f"] [T.ConstructorDecl "Fix" [T.Application (T.Parameter "f") (T.Applied "Fix" [T.Parameter "f"])]],
          T.DataDecl "Loop" [] [T.ConstructorDecl "Loop" [T.Applied "Loop" []]],
          T.DataDecl "BoxInt" [] [T.ConstructorDecl "BoxInt" [T.Applied "Int" []]],
          T.DataDecl "StrictBox" [] [T.ConstructorDecl "StrictBox" [T.Applied "BoxInt" []]],
          T.DataDecl "Pair" ["a", "b"] [T.ConstructorDecl "Pair" [T.Parameter "a", T.Parameter "b"]]
        ]
      strictRows = [("StrictBox", [True], "Mod:$strict$StrictBox")]
      newtypeRows =
        [ ("MkNTy", "MkN", "Mod:$newtype$MkN"),
          ("MeterTy", "Meter", "Mod:$newtype$Meter"),
          ("FixTy", "Fix", "Mod:$newtype$Fix"),
          ("LoopTy", "Loop", "Mod:$newtype$Loop"),
          ("BoxIntTy", "BoxInt", "Mod:$newtype$BoxInt")
        ]
      ctorFacts = CF.fromDeclarations decls cs strictRows newtypeRows
      families = M.fromList H.v_compareString [("MkN", (0, 1)), ("Meter", (1, 1)), ("BoxInt", (2, 1)), ("StrictBox", (3, 1)), ("Pair", (4, 2))]
      plans = Codegen.familyPlans cs [["MkN"], ["Meter"], ["BoxInt"], ["StrictBox"], ["Pair"]]
      irWithFacts term =
        let opt = O.optimizeChecked term
            cgFacts = WW.CodegenFacts ctorFacts (CF.resolveWrapperIds ctorFacts [("Mod:$strict$StrictBox", 8005)]) IM.empty
         in case Codegen.generatePreparedProgramWithFamiliesFacts cgFacts families False S.empty cs plans opt of
              T.Left err -> fail ("Step 3B-1a codegen failed: " ++ H.unpack err)
              T.Right (entry, ls) -> pure (H.unpack entry, unlines (map H.unpack ls))
      requireFnBody fnName irText =
        let needle = (if "@" `isPrefixOf` fnName then fnName else "@" ++ fnName) ++ "("
            matches (hdr : _) = "define " `isPrefixOf` hdr && needle `isInfixOf` hdr
            matches [] = False
         in case filter matches (tails (lines irText)) of
              [hdr : rest] -> case break (== "}") rest of
                (body, "}" : _) -> pure (unlines (hdr : body))
                _ -> fail ("unterminated LLVM function " ++ fnName)
              _ -> fail ("expected exactly one LLVM definition for " ++ fnName)
      entryBody label ir = do
        adapter <- requireFnBody "mlf_entry" ir
        case [takeWhile (/= '(') target | ln <- lines adapter, Just target <- [stripPrefix ("  %" ++ label ++ " = call ptr ") ln]] of
          [symbol] -> requireFnBody symbol ir
          _ -> fail ("missing or ambiguous entry target " ++ label)
      pure42 body =
        [ln | ln <- lines body, "  ret " `isPrefixOf` ln] == ["  ret ptr inttoptr (i64 85 to ptr)"]
          && all (\ln -> not ("call " `isInfixOf` ln) || "call void @llvm.sideeffect()" `isInfixOf` ln) (lines body)
      joinChunks xs = concatMap H.unpack xs

  -- 1. Separation contract + ScalarHint 0 HintSingleProd + negative control on un-erased wrapper.
  check "Step 3B-1a separation: strict wrapper present, newtype wrappers absent from strictWrappers" True
    ( case CF.lookupWrapper ctorFacts "Mod:$strict$StrictBox" of { T.Just _ -> True; T.Nothing -> False }
        && case CF.lookupWrapper ctorFacts "Mod:$newtype$MkN" of { T.Nothing -> True; T.Just _ -> False }
        && CF.isNewtypeCtor ctorFacts "MkN"
        && CF.isNewtypeCtor ctorFacts "Meter"
        && not (CF.isNewtypeCtor ctorFacts "StrictBox")
    )
  let rawBoxTerm =
        letE
          (named 8000 "Mod:$newtype$MkN")
          (wrapper 8001 "MkN")
          (letE (name 8002) (appE (IR.CVar (named 8000 "Mod:$newtype$MkN")) (intLit 42)) (var 8002))
      erasedBoxTerm = NE.eraseNewtypesSpine ctorFacts rawBoxTerm
      hintsAfter = SH.inferErasedHintsWithConTable (CF.conTable ctorFacts) cs families IM.empty erasedBoxTerm
      hasNewtypeSingleProd =
        any
          ( \(_, h) -> case h of
              SH.HintSingleProd c _ -> H.unpack c == "MkN"
              _ -> False
          )
          (IM.toList hintsAfter)
  check "Step 3B-1a ScalarHint produces 0 HintSingleProd for erased newtype" False hasNewtypeSingleProd
  (satEntry, irSat) <- irWithFacts erasedBoxTerm
  satBody <- requireFnBody satEntry irSat
  check "Step 3B-1a saturated newtype entry returns 42 (tagged 85) with 0 @mlf.construct.* and 0 wrapper call" True
    (pure42 satBody)
  -- Negative control: un-erased rawBoxDyn (taking runtime arg) DOES emit MkN construction (tag 500)!
  let rawBoxDyn =
        letE
          (named 8000 "Mod:$newtype$MkN")
          (wrapper 8001 "MkN")
          (lamE (name 8003) (appE (IR.CVar (named 8000 "Mod:$newtype$MkN")) (var 8003)))
  (_, irRaw) <- irWithFacts rawBoxDyn
  (_, irErasedDyn) <- irWithFacts (NE.eraseNewtypesSpine ctorFacts rawBoxDyn)
  check "Step 3B-1a negative control: un-erased rawBoxDyn DOES emit @mlf.construct.1(i64 500, while erased emits 0" True
    ("@mlf.construct.1(i64 500," `isInfixOf` irRaw && not ("@mlf.construct." `isInfixOf` irErasedDyn) && not ("i64 500" `isInfixOf` irErasedDyn))

  -- 2. Saturated priority over unsaturated + imported unsaturated vs local bound.
  let impW = named 8010 "Dep:$newtype$MkN"
      satAndUnsat =
        appE
          (appE (IR.CCon "Pair") (appE (IR.CVar impW) (intLit 7)))
          (appE (appE (IR.CCon "Pair") (appE (IR.CCon "MkN") (intLit 9))) (IR.CVar impW))
      erasedSatUnsat = NE.eraseNewtypesWithDefs ctorFacts IS.empty (IS.singleton 8010) satAndUnsat
  check "Step 3B-1a saturated CApp (CVar impW) 7 and CApp (CCon MkN) 9 erase directly with 0 redundant (\\x -> x) arg" True
    ( case erasedSatUnsat of
        IR.CApp (IR.CApp (IR.CCon "Pair") (IR.CInt 7)) (IR.CApp (IR.CApp (IR.CCon "Pair") (IR.CInt 9)) (IR.CLam p IR.RepPtr (IR.CVar v))) ->
          IR.eqXName p v
        _ -> False
    )

  -- 3. P1-1 Astra counterexample: disjoint-scope ID reuse, same-hint inner shadowing, CLetRec shadowing, & cache parity.
  let buildDisjointTerm kId =
        letE
          (name 1)
          (letE (name kId) (lamE (name 2) (intLit 42)) (appE (var kId) (intLit 41)))
          ( letE
              (named 7 "Mod:$newtype$MkN")
              (wrapper 3 "MkN")
              (var 1)
          )
      erasedDisjoint7 = NE.eraseNewtypesSpine ctorFacts (buildDisjointTerm 7)
      erasedDisjoint8 = NE.eraseNewtypesSpine ctorFacts (buildDisjointTerm 8)
  (d7Entry, irD7) <- irWithFacts erasedDisjoint7
  d7Body <- requireFnBody d7Entry irD7
  (d8Entry, irD8) <- irWithFacts erasedDisjoint8
  d8Body <- requireFnBody d8Entry irD8
  check "Step 3B-1a P1-1 disjoint-scope ID reuse k#7 vs W#7 preserves k#7 41 == 42 (tagged 85, NOT 83)" True
    ("ret ptr inttoptr (i64 85 to ptr)" `isInfixOf` d7Body && not ("ret ptr inttoptr (i64 83 to ptr)" `isInfixOf` d7Body))
  check "Step 3B-1a P1-1 disjoint-scope k#8 matches k#7 (both return 42)" True
    ("ret ptr inttoptr (i64 85 to ptr)" `isInfixOf` d8Body)

  let sameHintInnerShadow =
        letE
          (named 7 "Mod:$newtype$MkN")
          (wrapper 3 "MkN")
          ( appE
              ( lamE
                  (name 10)
                  (letE (named 7 "Mod:$newtype$MkN") (lamE (name 11) (intLit 42)) (appE (IR.CVar (named 7 "Mod:$newtype$MkN")) (intLit 41)))
              )
              (intLit 0)
          )
      erasedSameHint = NE.eraseNewtypesSpine ctorFacts sameHintInnerShadow
  (shEntry, irSH) <- irWithFacts erasedSameHint
  shBody <- requireFnBody shEntry irSH
  check "Step 3B-1a P1-1 inner non-spine CLet with same hint+ID shadows outer wrapper and returns 42" True
    ("ret ptr inttoptr (i64 85 to ptr)" `isInfixOf` shBody)

  let recShadowTerm =
        IR.CLetRec
          [ (named 7 "Mod:$newtype$MkN", IR.RepPtr, wrapper 3 "MkN"),
            (name 12, IR.RepPtr, lamE (name 13) (appE (IR.CVar (named 7 "Mod:$newtype$MkN")) (var 13)))
          ]
          ( appE
              (lamE (name 7) (appE (var 7) (intLit 41)))
              (lamE (name 14) (intLit 42))
          )
      erasedRecShadow = NE.eraseNewtypesSpine ctorFacts recShadowTerm
  check "Step 3B-1a recursive sibling RHS uses the active wrapper" True
    (case erasedRecShadow of
       IR.CLetRec [(_, _, IR.CLam x _ (IR.CVar y)), (_, _, IR.CLam u _ (IR.CVar v))] _ ->
         IR.eqXName x y && IR.eqXName u v
       _ -> False)
  (rsEntry, irRS) <- irWithFacts erasedRecShadow
  rsBody <- requireFnBody rsEntry irRS
  check "Step 3B-1a P1-1 CLetRec wrapper active in sibling RHS and shadowed by inner CLam returns 42" True
    ("ret ptr inttoptr (i64 85 to ptr)" `isInfixOf` rsBody)

  -- 4. Lazy CCase: 0 @mlf.force in extracted entry + eager negative control + p@(MkN x) + trailing/leading Default + isSeqCore.
  let botExpr = appE (IR.CPrim T.PPanic) (IR.CString "bot")
      caseWild =
        IR.CCase botExpr T.Nothing IR.RepPtr
          [ IR.CoreAlt (T.XConstructorPattern "MkN" [T.Nothing]) (intLit 42),
            IR.CoreAlt (T.XDefaultPattern T.Nothing) (intLit 99)
          ]
      erasedWild = NE.eraseNewtypesSpine ctorFacts caseWild
  check "Step 3B-1a lazy CCase drops trailing dead Default and returns 42 without forcing bot" True
    (case erasedWild of IR.CInt 42 -> True; _ -> False)
  (wildEntry, irWild) <- irWithFacts erasedWild
  wildBody <- requireFnBody wildEntry irWild
  check "Step 3B-1a lazy CCase extracted entry has 0 @mlf.force calls, 0 panic, and returns 42 (tagged 85)" True
    (pure42 wildBody)
  forM_ ["  %f = call ptr @mlf.force(ptr %arg)", "  %w = call ptr @mlf.worker.9(ptr %arg)", "  ret ptr inttoptr (i64 83 to ptr)"] $ \bad ->
    check ("Step 3B-1a reject extra force, wrapper or wrong return: " ++ bad) False (pure42 (unlines [bad, wildBody]))
  -- Negative control: non-newtype StrictBox CCase on bot DOES emit panic/force in extracted entry!
  let eagerStrictCase =
        IR.CCase botExpr T.Nothing IR.RepPtr
          [IR.CoreAlt (T.XConstructorPattern "StrictBox" [T.Nothing]) (intLit 42)]
  (eagerEntry, irEager) <- irWithFacts (NE.eraseNewtypesSpine ctorFacts eagerStrictCase)
  eagerBody <- requireFnBody eagerEntry irEager
  check "Step 3B-1a negative control: ordinary StrictBox CCase on bot DOES emit panic in extracted entry" True
    ("@mlf_prim1(i64 55," `isInfixOf` eagerBody)

  let caseAs =
        lamE
          (name 8020)
          ( IR.CCase (var 8020) (T.Just (name 8021)) IR.RepPtr
              [IR.CoreAlt (T.XConstructorPattern "MkN" [T.Just (name 8022)]) (appE (appE (IR.CCon "Pair") (var 8021)) (var 8022))]
          )
      erasedAs = NE.eraseNewtypesSpine ctorFacts caseAs
  check "Step 3B-1a p@(MkN x) binds both p and x lazily with IR.RepPtr and 0 mkSeqCore" True
    ( case erasedAs of
        IR.CLam _ _ (IR.CLet s IR.RepPtr (IR.CVar _) (IR.CLet f IR.RepPtr (IR.CVar sRef) _)) ->
          IR.eqXName s sRef && IR.eqXName s (name 8021) && IR.eqXName f (name 8022)
        _ -> False
    )

  let caseLeadDefault =
        IR.CCase botExpr T.Nothing IR.RepPtr
          [ IR.CoreAlt (T.XDefaultPattern T.Nothing) (intLit 77),
            IR.CoreAlt (T.XConstructorPattern "MkN" [T.Nothing]) (intLit 42)
          ]
      erasedLead = NE.eraseNewtypesSpine ctorFacts caseLeadDefault
  check "Step 3B-1a leading XDefaultPattern before newtype alt selects default arm" True
    (case erasedLead of IR.CInt 77 -> True; _ -> False)

  let seqTerm = IR.mkSeqCore IR.RepPtr (var 8020) (intLit 1)
      erasedSeq = NE.eraseNewtypesSpine ctorFacts seqTerm
  check "Step 3B-1a IR.isSeqCore is never swallowed by newtype erasure" True
    (case IR.isSeqCore erasedSeq of T.Just _ -> True; T.Nothing -> False)

  -- 5. Technical-expert Pitfall #1: newtype Meter = Meter Double uses IR.RepPtr on CLet and unboxes cleanly to fadd double.
  let meterTerm =
        letE
          (named 8030 "Mod:$newtype$Meter")
          (wrapper 8031 "Meter")
          ( letE
              (name 8032)
              ( lamE (name 8033)
                  ( lamE (name 8034)
                      ( IR.CCase (var 8033) T.Nothing IR.RepPtr
                          [ IR.CoreAlt (T.XConstructorPattern "Meter" [T.Just (name 8035)])
                              ( IR.CCase (var 8034) T.Nothing IR.RepPtr
                                  [ IR.CoreAlt (T.XConstructorPattern "Meter" [T.Just (name 8036)])
                                      (appE (IR.CVar (named 8030 "Mod:$newtype$Meter")) (appE (appE (IR.CPrim T.PAddDouble) (var 8035)) (var 8036)))
                                  ]
                              )
                          ]
                      )
                  )
              )
              (appE (appE (var 8032) (appE (IR.CVar (named 8030 "Mod:$newtype$Meter")) (dblLit 1.5))) (appE (IR.CVar (named 8030 "Mod:$newtype$Meter")) (dblLit 2.5)))
          )
      erasedMeter = NE.eraseNewtypesSpine ctorFacts meterTerm
  (meterEntry, irMeter) <- irWithFacts erasedMeter
  meterBody <- requireFnBody meterEntry irMeter
  check "Step 3B-1a Meter Double erases with 0 @mlf.construct.* and emits valid fadd double" True
    (not ("@mlf.construct." `isInfixOf` irMeter) && "fadd double" `isInfixOf` irMeter && not (null meterBody))

  -- 6. Recursive newtype Fix / Loop + StrictBox !BoxInt interaction.
  let recNT =
        IR.CLetRec
          [(name 8040, IR.RepPtr, appE (IR.CCon "Loop") (var 8040))]
          ( IR.CCase (var 8040) T.Nothing IR.RepPtr
              [IR.CoreAlt (T.XConstructorPattern "Loop" [T.Nothing]) (appE (IR.CCon "Fix") (intLit 11))]
          )
      erasedRecNT = NE.eraseNewtypesSpine ctorFacts recNT
  check "Step 3B-1a recursive Loop/Fix newtypes terminate cleanly and erase to 11" True
    ( case erasedRecNT of
        IR.CLetRec [(_, _, IR.CVar v)] (IR.CInt 11) -> IR.eqXName v (name 8040)
        _ -> False
    )

  let strictBoxTerm =
        letE
          (named 8005 "Mod:$strict$StrictBox")
          (wrapper 8050 "StrictBox")
          ( letE
              (named 8051 "Mod:$newtype$BoxInt")
              (wrapper 8052 "BoxInt")
              ( lamE
                  (name 8053)
                  (appE (IR.CVar (named 8005 "Mod:$strict$StrictBox")) (appE (IR.CVar (named 8051 "Mod:$newtype$BoxInt")) (var 8053)))
              )
          )
      erasedStrictBox = NE.eraseNewtypesSpine ctorFacts strictBoxTerm
  (_, irStrictBox) <- irWithFacts erasedStrictBox
  check "Step 3B-1a StrictBox !BoxInt allocates StrictBox (tag 505) with 0 BoxInt (tag 504) construction" True
    ("i64 505" `isInfixOf` irStrictBox && not ("i64 504" `isInfixOf` irStrictBox))

  -- 7. Warning #4: deep spine (8192 CLets) + wide CLetRec (2048 defs) stack stress test.
  let wideDefs =
        (named 90000 "Mod:$newtype$MkN", IR.RepPtr, wrapper 90001 "MkN")
          : [(name (90100 + i), IR.RepPtr, intLit i) | i <- [0 .. 2046]]
      deepBody =
        foldr
          (\i acc -> letE (name (10000 + i)) (intLit i) acc)
          (IR.CLetRec wideDefs (appE (IR.CVar (named 90000 "Mod:$newtype$MkN")) (intLit 777)))
          [0 .. 8191]
      erasedDeep = NE.eraseNewtypesSpine ctorFacts deepBody
      walkToLeaf e = case e of
        IR.CLet _ _ _ b -> walkToLeaf b
        IR.CLetRec _ b -> b
        other -> other
  check "Step 3B-1a deep spine (8192) + wide CLetRec (2048) completes without stack overflow and erases leaf to 777" True
    (case walkToLeaf erasedDeep of IR.CInt 777 -> True; _ -> False)

  -- 8. Real checked + crate cache key & same-directory bidirectional warm cache test (incl. P1-1 disjoint k#7/k#8).
  let tyInt = T.XCon "Int" []
      tyMkN = T.XCon "MkN" []
      mkNDecl = T.DataDecl "MkN" [] [T.ConstructorDecl "MkN" [T.Applied "Int" []]]
      mkDisjointChecked kId wHint =
        Checked.check
          ( T.XWithData
              [mkNDecl]
              ( T.XLet
                  (name 1)
                  ( T.XLet
                      (name kId)
                      (T.XAbs (name 2) tyInt (T.XIntTerm 42))
                      (T.XApp (T.XVarTerm (name kId)) (T.XIntTerm 41))
                  )
                  ( T.XLet
                      (named 7 wHint)
                      ( T.XAbs
                          (name 3)
                          tyInt
                          (T.XApp (T.XApp (T.XPrimitive T.PSeq [tyInt, tyMkN]) (T.XVarTerm (name 3))) (T.XApp (T.XConstructor "MkN" []) (T.XVarTerm (name 3))))
                      )
                      (T.XVarTerm (name 1))
                  )
              )
          )
      ntRowsReal = [("MkN", "MkN", "Mod:$newtype$MkN")]
      -- Hints are not binding identities. The second function even has
      -- the wrapper's type and strictness, but returns a different field.
      w = named 8 "Mod:$newtype$MkN"
      k = named 7 "Mod:$newtype$MkN"
      fnTy = T.XArrow tyInt tyMkN
      maker x field = T.XAbs x tyInt
        (T.XApp (T.XApp (T.XPrimitive T.PSeq [tyInt, tyMkN]) (T.XVarTerm x)) (T.XApp (T.XConstructor "MkN" []) field))
      wrapperRhs = maker (name 2) (T.XVarTerm (name 2))
      constantRhs = maker (name 3) (T.XIntTerm 42)
      consume = T.XCase (T.XApp (T.XVarTerm k) (T.XIntTerm 41)) tyInt
        [T.XAlternative (T.XConstructorPattern "MkN" [T.Just (name 4)]) (T.XVarTerm (name 4))]
      collisions =
        [ ("k before wrapper", T.XLet k constantRhs (T.XLet w wrapperRhs consume)),
          ("wrapper before k", T.XLet w wrapperRhs (T.XLet k constantRhs consume)),
          ("recursive group", T.XLetRec [(k, fnTy, constantRhs), (w, fnTy, wrapperRhs)] consume)
        ]
  forM_ collisions $ \(label, expr) -> do
    T.Right checked <- pure (Checked.check (T.XWithData [mkNDecl] expr))
    T.Right chunks <- pure (LLVM.emitCheckedChunksWithNewtypes ntRowsReal False checked)
    body <- entryBody "root" (joinChunks chunks)
    check ("Step 3B-1a same outer hint, " ++ label ++ " returns 42") True (pure42 body)
  case (mkDisjointChecked 7 "Mod:$newtype$MkN", mkDisjointChecked 8 "Mod:$newtype$MkN") of
    (T.Right chk7, T.Right chk8) -> do
      let emitters = [("checked", CrateCodegen.emitCheckedWithNewtypes), ("crate", CrateCodegen.emitCrateCheckedWithNewtypes)]
      forM_ emitters $ \(kind, emit) -> do
        forM_ [("7-8", chk7, chk8), ("8-7", chk8, chk7)] $ \(order, first, second) ->
          withTempCache (kind ++ order) $ \dir -> do
            T.Right cold <- emit ntRowsReal (H.literal dir) False first
            T.Right warm <- emit ntRowsReal (H.literal dir) False second
            let ir = joinChunks (CrateCodegen.codeChunks cold)
            body <- entryBody "root" ir
            check ("Step 3B-1a " ++ kind ++ " " ++ order ++ " cold and warm entry return 42") True
              (not (CrateCodegen.inputReused cold) && CrateCodegen.inputReused warm
                && CrateCodegen.inputDigest cold == CrateCodegen.inputDigest warm
                && ir == joinChunks (CrateCodegen.codeChunks warm) && pure42 body)
      let mkSpineUseTerm wHint =
            Checked.check
              ( T.XWithData
                  [mkNDecl]
                  ( T.XLet
                      (named 70 wHint)
                      ( T.XAbs
                          (name 71)
                          tyInt
                          (T.XApp (T.XApp (T.XPrimitive T.PSeq [tyInt, tyMkN]) (T.XVarTerm (name 71))) (T.XApp (T.XConstructor "MkN" []) (T.XVarTerm (name 71))))
                      )
                      (T.XCase (T.XApp (T.XVarTerm (named 70 wHint)) (T.XIntTerm 9)) tyInt [T.XAlternative (T.XConstructorPattern "MkN" [T.Just (name 72)]) (T.XVarTerm (name 72))])
                  )
              )
      case (mkSpineUseTerm "Mod:$newtype$MkN", mkSpineUseTerm "ordinary") of
        (T.Right useChk, T.Right ordChk) -> do
          forM_ emitters $ \(kind, emit) -> do
            let ordinary = (ntRowsReal, ordChk)
                wrapped = (ntRowsReal, useChk)
                noFacts = ([], useChk)
                runEmit dir (rows, term) = do
                  T.Right result <- emit rows (H.literal dir) False term
                  pure result
            forM_ [("hint", ordinary, wrapped), ("facts", noFacts, wrapped)] $ \(label, left, right) -> do
              let tag = kind ++ "-" ++ label
              withTempCache tag $ \dir1 -> withTempCache tag $ \dir2 -> do
                a <- runEmit dir1 left
                b <- runEmit dir2 right
                bAfterA <- runEmit dir1 right
                aAfterB <- runEmit dir2 left
                let ir = joinChunks . CrateCodegen.codeChunks
                check ("Step 3B-1a " ++ tag ++ " distinct input keys, both orders agree with cold output") True
                  (all (not . CrateCodegen.inputReused) [a, b, bAfterA, aAfterB]
                    && CrateCodegen.inputDigest a /= CrateCodegen.inputDigest b
                    && ir a == ir aAfterB && ir b == ir bAfterA && not ("@mlf.construct." `isInfixOf` ir b))
        _ -> fail "Step 3B-1a useChk/ordChk failed"
    _ -> fail "Step 3B-1a P1-1 disjoint checked term construction failed"

  -- 9. Direct unit tests on BOTH Library.hs root paths:
  --    (a) direct `plain` import of a `$newtype$` wrapper (arity 0);
  --    (b) factory-projected `localKeyIds` root (arity > 0) projecting `$newtype$` wrapper from factory.
  let unitTy = T.XCon "()" []
      ioUnitTy = T.XCon "IO" [unitTy]
      ntFnTy = T.XArrow tyInt tyMkN
      ntKey = H.literal "Mod:$newtype$MkN"
      rootProvSha = H.literal (replicate 64 'c')
      returnUnitAfter expr =
        T.XApp (T.XApp (T.XPrimitive T.PSeq [tyInt, ioUnitTy]) expr)
          (T.XApp (T.XPrimitive T.PIOReturn [unitTy]) (T.XConstructor "()" []))
  plainRootLayout <- case Lib.prepareLayout rootProvSha [(ntKey, H.literal "$newtype$MkN", ntFnTy)] [mkNDecl] of
    T.Left err -> fail ("Step 3B-1a root plain prepareLayout failed: " ++ H.unpack err)
    T.Right l -> pure l
  let plainRootImp = named 95000 "$newtype$MkN"
      plainRootBody =
        T.XWithData [mkNDecl]
          ( T.XAbs plainRootImp ntFnTy
              ( returnUnitAfter
                  ( T.XCase
                      (T.XApp (T.XVarTerm plainRootImp) (T.XIntTerm 17))
                      tyInt
                      [T.XAlternative (T.XConstructorPattern "MkN" [T.Just (name 95001)]) (T.XVarTerm (name 95001))]
                  )
              )
          )
  plainRootChecked <- case Checked.check plainRootBody of
    T.Left err -> fail ("Step 3B-1a root plain check failed: " ++ H.unpack err)
    T.Right c -> pure c
  let mlfUserBodies irText =
        let go [] = []
            go (ln : rest)
              | "define " `isPrefixOf` ln && ("@mlf.code." `isInfixOf` ln || "@mlf.worker." `isInfixOf` ln) =
                  let (body, after) = span (/= "}") rest
                   in unlines (ln : body) : go after
              | otherwise = go rest
         in unlines (go (lines irText))
  case Lib.emitCrateExecutableWithDirectWorkersAndFacts [] ntRowsReal [] IM.empty [(plainRootLayout, ntKey, 0)] [] M.empty plainRootChecked of
    T.Left err -> fail ("Step 3B-1a root plain emit failed: " ++ H.unpack err)
    T.Right chunks -> do
      let ir = unlines (map H.unpack chunks)
          bodies = mlfUserBodies ir
      rootBody <- entryBody "wrapper" ir
      check "Step 3B-1a Library.hs plain-import root erases imported $newtype$ wrapper with 0 @mlf.construct.1( and 0 wrapper apply" True
        ("  ret ptr " `isInfixOf` rootBody && not (null bodies) && not ("@mlf.construct.1(" `isInfixOf` bodies) && not ("@mlf_apply1(" `isInfixOf` bodies))
  -- Negative control: without ntRowsReal, the same plain-import root calls the imported wrapper via @mlf_apply1.
  case Lib.emitCrateExecutableWithDirectWorkersAndFacts [] [] [] IM.empty [(plainRootLayout, ntKey, 0)] [] M.empty plainRootChecked of
    T.Left err -> fail ("Step 3B-1a root plain negative control failed: " ++ H.unpack err)
    T.Right chunks -> do
      let ir = unlines (map H.unpack chunks)
          bodies = mlfUserBodies ir
      check "Step 3B-1a negative control: plain-import root without newtypeRows retains imported wrapper apply" True
        ("@mlf_apply1(" `isInfixOf` bodies)

  let facKey = H.literal ("mlf_crate_factory_" ++ replicate 64 'd')
      facSha = H.literal (replicate 64 'd')
      facTy = T.XArrow tyInt ntFnTy
  facLayout <- case Lib.prepareLayout facSha [(facKey, facKey, facTy)] [mkNDecl] of
    T.Left err -> fail ("Step 3B-1a root factory prepareLayout failed: " ++ H.unpack err)
    T.Right l -> pure l
  let facBinder = T.XName 95100 facKey
      projWrapper = named 95101 "Mod:$newtype$MkN"
      facRootBody =
        T.XWithData [mkNDecl]
          ( T.XAbs facBinder facTy
              ( T.XLet projWrapper (T.XApp (T.XVarTerm facBinder) (T.XIntTerm 0))
                  ( returnUnitAfter
                      ( T.XCase
                          (T.XApp (T.XVarTerm projWrapper) (T.XIntTerm 23))
                          tyInt
                          [T.XAlternative (T.XConstructorPattern "MkN" [T.Just (name 95102)]) (T.XVarTerm (name 95102))]
                      )
                  )
              )
          )
  facRootChecked <- case Checked.check facRootBody of
    T.Left err -> fail ("Step 3B-1a root factory check failed: " ++ H.unpack err)
    T.Right c -> pure c
  case Lib.emitCrateExecutableWithDirectWorkersAndFacts [] ntRowsReal [(ntKey, 95101)] IM.empty [(facLayout, facKey, 1)] [] M.empty facRootChecked of
    T.Left err -> fail ("Step 3B-1a root factory emit failed: " ++ H.unpack err)
    T.Right chunks -> do
      let ir = unlines (map H.unpack chunks)
          bodies = mlfUserBodies ir
      rootBody <- entryBody "wrapper" ir
      check "Step 3B-1a Library.hs factory-projected localKeyIds root erases $newtype$ wrapper with 0 @mlf.construct.1( and 0 wrapper apply" True
        ("  ret ptr " `isInfixOf` rootBody && not (null bodies) && not ("@mlf.construct.1(" `isInfixOf` bodies) && not ("@mlf_apply1(" `isInfixOf` bodies))
  -- Negative control: without ntRowsReal/localKeyIds, factory-projected root retains wrapper apply.
  case Lib.emitCrateExecutableWithDirectWorkersAndFacts [] [] [] IM.empty [(facLayout, facKey, 1)] [] M.empty facRootChecked of
    T.Left err -> fail ("Step 3B-1a root factory negative control failed: " ++ H.unpack err)
    T.Right chunks -> do
      let ir = unlines (map H.unpack chunks)
          bodies = mlfUserBodies ir
      check "Step 3B-1a negative control: factory-projected root without newtypeRows retains wrapper apply" True
        ("@mlf_apply1(" `isInfixOf` bodies)

prB3b1StrictDemandFusedChecks :: IO ()
prB3b1StrictDemandFusedChecks = do
  let tyInt = T.XCon "Int" []
      tySPair = T.XCon "SPair" []
      tySBox = T.XCon "SBox" []
      sPairDecl = T.DataDecl "SPair" [] [T.ConstructorDecl "SPair" [T.Applied "Int" [], T.Applied "Int" []]]
      sBoxDecl = T.DataDecl "SBox" [] [T.ConstructorDecl "SBox" [T.Applied "Int" []]]
      named i s = T.XName i (H.literal s)
      addE l r = T.XApp (T.XApp (T.XPrimitive T.PAddInt []) l) r
      mulE l r = T.XApp (T.XApp (T.XPrimitive T.PMulInt []) l) r
      seqE ty1 ty2 a b = T.XApp (T.XApp (T.XPrimitive T.PSeq [ty1, ty2]) a) b
      wKeyPair = H.literal "Mod:$strict$SPair"
      wKeyBox = H.literal "Mod:$strict$SBox"
      rowsStrict0 = [("SPair", [True, False], wKeyPair)]
      rowsStrict1 = [("SPair", [False, True], wKeyPair)]
      rowsBox = [("SBox", [True], wKeyBox)]

      -- Build checked program using canonical $strict$SPair wrapper and a non-trivial worker
      -- `f pair y = case pair of SPair a _ -> addInt (mulInt a 3) y`.
      mkSPairCheckedWithSeqIdx baseId wHint seqFirst =
        let w = named baseId wHint
            p0 = named (baseId + 1) "p0"
            p1 = named (baseId + 2) "p1"
            f = named (baseId + 3) "f"
            pairArg = named (baseId + 4) "pair"
            yArg = named (baseId + 5) "y"
            aBind = named (baseId + 6) "a"
            bBind = named (baseId + 7) "b"
            forcedVar = if seqFirst then p0 else p1
            wRhs =
              T.XAbs p0 tyInt
                ( T.XAbs p1 tyInt
                    (seqE tyInt tySPair (T.XVarTerm forcedVar) (T.XApp (T.XApp (T.XConstructor "SPair" []) (T.XVarTerm p0)) (T.XVarTerm p1)))
                )
            fRhs =
              T.XAbs pairArg tySPair
                ( T.XAbs yArg tyInt
                    ( T.XCase (T.XVarTerm pairArg) tyInt
                        [ T.XAlternative
                            (T.XConstructorPattern "SPair" [T.Just aBind, T.Just bBind])
                            (addE (mulE (T.XVarTerm aBind) (T.XIntTerm 3)) (T.XVarTerm yArg))
                        ]
                    )
                )
            built = T.XApp (T.XApp (T.XVarTerm w) (T.XIntTerm 11)) (T.XIntTerm 99)
            body = T.XApp (T.XApp (T.XVarTerm f) built) (T.XIntTerm 9)
         in Checked.check (T.XWithData [sPairDecl] (T.XLet w wRhs (T.XLet f fRhs body)))
      mkSPairChecked baseId wHint = mkSPairCheckedWithSeqIdx baseId wHint True

      -- Unary `!` constructor erased by StrictWrappers.optimizeOwned (XTyVar pattern):
      -- verifyStrictWrappersSpine must drop the erased wrapper cleanly without crashing.
      mkUnaryBoxChecked baseId =
        let w = named baseId "Mod:$strict$SBox"
            p0 = named (baseId + 1) "p0"
            u = named (baseId + 2) "u"
            wRhs = T.XAbs p0 tyInt (seqE tyInt tySBox (T.XVarTerm p0) (T.XApp (T.XConstructor "SBox" []) (T.XVarTerm p0)))
            body =
              T.XCase (T.XApp (T.XVarTerm w) (T.XIntTerm 42)) tyInt
                [T.XAlternative (T.XConstructorPattern "SBox" [T.Just u]) (T.XVarTerm u)]
         in Checked.check (T.XWithData [sBoxDecl] (T.XLet w wRhs body))

  T.Right chkA <- pure (mkSPairChecked 81000 "Mod:$strict$SPair")
  T.Right chkB <- pure (mkSPairChecked 82000 "Mod:$strict$SPair")
  T.Right chkFlip <- pure (mkSPairCheckedWithSeqIdx 82500 "Mod:$strict$SPair" False)
  T.Right chkOrd <- pure (mkSPairChecked 83000 "ordinary")
  T.Right chkBox <- pure (mkUnaryBoxChecked 84000)

  -- 1. Unary `!` erased by StrictWrappers.optimizeOwned does not crash LLVM emission.
  T.Right boxChunks <- pure (LLVM.emitCheckedChunksWithFacts rowsBox [] False chkBox)
  check "B3b-1 P1-2: unary ! constructor erased by StrictWrappers emits valid LLVM without crash" True
    (not (null boxChunks) && ("@mlf_entry" `isInfixOf` concatMap H.unpack boxChunks))

  -- 1b. R2 P1-1a & R3 P1-1/P1-2: contradicted strictRow ([False, True] against w forcing slot 0),
  --     misbound wrapper key ("f" / "fShell"), and homomorphic ordinary binding ("ordinary" with
  --     identical RHS `seq p0 (SPair p0 p1)`) must ALL purge SPair completely from all 4 tables
  --     (declaredStrictBits, effective strictBits, wrapperMap, cgfStrictWrappers), and a shell-only
  --     observation with `panic` in slot 1 must NEVER emit `@mlf_prim1(i64 55,` in entry/worker IR,
  --     whereas an explicit slot-1 evaluation positive control MUST emit `@mlf_prim1(i64 55,`.
  T.Right prepContra <- pure (LLVM.prepareCheckedWithFacts rowsStrict1 [] False chkA)
  let N.PreparedNativeUnit (N.NativeBody _ _ _ _ contraFacts _) _ = LLVM.preparedNativeUnit prepContra
      contraCtorFacts = WW.cgfConstructorFacts contraFacts
  check "B3b-1 R2 P1-1a: contradicted strictRow purges declared/effective/wrapper/cgfStrictWrappers" True
    ( null (CF.declaredStrictBits contraCtorFacts "SPair")
        && not (CF.hasStrictField contraCtorFacts "SPair")
        && (case CF.lookupWrapper contraCtorFacts wKeyPair of T.Nothing -> True; _ -> False)
        && IM.null (WW.cgfStrictWrappers contraFacts)
    )
  T.Right prepMisbound <- pure (LLVM.prepareCheckedWithFacts [("SPair", [True, False], H.literal "f")] [] False chkA)
  let N.PreparedNativeUnit (N.NativeBody _ _ _ _ misFacts _) _ = LLVM.preparedNativeUnit prepMisbound
      misCtorFacts = WW.cgfConstructorFacts misFacts
  check "B3b-1 R2 P1-1a: misbound wrapper key purges declared/effective/wrapper/cgfStrictWrappers" True
    ( null (CF.declaredStrictBits misCtorFacts "SPair")
        && not (CF.hasStrictField misCtorFacts "SPair")
        && (case CF.lookupWrapper misCtorFacts (H.literal "f") of T.Nothing -> True; _ -> False)
        && IM.null (WW.cgfStrictWrappers misFacts)
    )
  T.Right prepHomOrd <- pure (LLVM.prepareCheckedWithFacts [("SPair", [True, False], H.literal "ordinary")] [] False chkOrd)
  let N.PreparedNativeUnit (N.NativeBody _ _ _ _ homOrdFacts _) _ = LLVM.preparedNativeUnit prepHomOrd
      homOrdCtorFacts = WW.cgfConstructorFacts homOrdFacts
  check "B3b-1 R3 P1-1: homomorphic ordinary binding purges declared/effective/wrapper/cgfStrictWrappers" True
    ( null (CF.declaredStrictBits homOrdCtorFacts "SPair")
        && not (CF.hasStrictField homOrdCtorFacts "SPair")
        && (case CF.lookupWrapper homOrdCtorFacts (H.literal "ordinary") of T.Nothing -> True; _ -> False)
        && IM.null (WW.cgfStrictWrappers homOrdFacts)
    )
  let panicE msg = T.XApp (T.XPrimitive T.PPanic [tyInt]) (T.XStringTerm msg)
      mkShellOrForceChecked baseId wHint forceSecond =
        let w = named baseId wHint
            p0 = named (baseId + 1) "p0"
            p1 = named (baseId + 2) "p1"
            fs = named (baseId + 3) "fShell"
            sx = named (baseId + 4) "sx"
            sy = named (baseId + 5) "sy"
            sb = named (baseId + 6) "sb"
            wRhs =
              T.XAbs p0 tyInt
                ( T.XAbs p1 tyInt
                    (seqE tyInt tySPair (T.XVarTerm p0) (T.XApp (T.XApp (T.XConstructor "SPair" []) (T.XVarTerm p0)) (T.XVarTerm p1)))
                )
            altPat =
              if forceSecond
                then T.XConstructorPattern "SPair" [T.Nothing, T.Just sb]
                else T.XConstructorPattern "SPair" [T.Nothing, T.Nothing]
            altBody =
              if forceSecond
                then addE (T.XVarTerm sx) (T.XVarTerm sb)
                else addE (T.XVarTerm sx) (T.XIntTerm 7)
            fRhs =
              T.XAbs sx tyInt
                ( T.XAbs sy tyInt
                    ( T.XCase (T.XApp (T.XApp (T.XVarTerm w) (T.XVarTerm sx)) (T.XVarTerm sy)) tyInt
                        [T.XAlternative altPat altBody]
                    )
                )
            body = T.XApp (T.XApp (T.XVarTerm fs) (T.XIntTerm 1)) (panicE "contra-slot1-must-stay-lazy")
         in Checked.check (T.XWithData [sPairDecl] (T.XLet w wRhs (T.XLet fs fRhs body)))
      -- Parse LLVM definitions and trace ONLY the root function from `@mlf_entry`
      -- plus direct `call`/`tail call` worker targets (reusing entryBody "root"
      -- style from line 6655). Function pointers passed as arguments to
      -- `@mlf.thunk.inline` / `@mlf_thunk` / constructors are NEVER counted as
      -- directly executed calls.
      parseDefinedFns irText =
        let extractHeaderSym hdr =
              let beforeParen = takeWhile (/= '(') hdr
               in case reverse (words beforeParen) of
                    (sym : _) | "@" `isPrefixOf` sym -> Just sym
                    _ -> Nothing
            go [] = []
            go (l : rest)
              | "define " `isPrefixOf` l =
                  case break (== "}") rest of
                    (body, "}" : after) ->
                      case extractHeaderSym l of
                        Just sym -> (sym, unlines (l : body)) : go after
                        Nothing -> go after
                    _ -> []
              | otherwise = go rest
         in Map.fromList (go (lines irText))
      directCallCallee ln =
        case find ("call " `isPrefixOf`) (tails ln) of
          Nothing -> Nothing
          Just after ->
            let beforeParen = takeWhile (/= '(') (drop 5 after)
             in case reverse (words beforeParen) of
                  (sym : _) | "@" `isPrefixOf` sym -> Just sym
                  _ -> Nothing
      isHelperRuntimeSym sym =
        any
          (`isPrefixOf` sym)
          ["@mlf.thunk.", "@mlf.force", "@mlf.allocate.", "@mlf.construct.", "@mlf.apply.", "@mlf.closure.", "@mlf.wb.", "@mlf_"]
      entryRootSymbol irText =
        case Map.lookup "@mlf_entry" (parseDefinedFns irText) of
          Nothing -> fail "missing @mlf_entry definition in LLVM IR"
          Just adapter ->
            case [takeWhile (/= '(') target | ln <- lines adapter, Just target <- [stripPrefix "  %root = call ptr " ln]] of
              [sym] -> pure sym
              _ -> fail "missing or ambiguous %root call target in @mlf_entry"
      reachableDirectBodies irText = do
        let defs = parseDefinedFns irText
        rootSym <- entryRootSymbol irText
        let bfs seen acc [] = pure (reverse acc)
            bfs seen acc (sym : queue)
              | Set.member sym seen = bfs seen acc queue
              | otherwise =
                  case Map.lookup sym defs of
                    Nothing -> bfs (Set.insert sym seen) acc queue
                    Just body ->
                      let callees =
                            [ c
                              | ln <- lines body,
                                Just c <- [directCallCallee ln],
                                not (isHelperRuntimeSym c),
                                Map.member c defs
                            ]
                       in bfs (Set.insert sym seen) ((sym, body) : acc) (queue ++ callees)
        bfs Set.empty [] [rootSym]
      isForceCallee sym =
        "@mlf.force" `isPrefixOf` sym || sym == "@mlf_force"
      lineHasPanic55 ln =
        directCallCallee ln == Just "@mlf_prim1" && "@mlf_prim1(i64 55," `isInfixOf` ln
      directlyExecutesPanic55 irText = do
        bodies <- reachableDirectBodies irText
        pure (any (\(_, body) -> any lineHasPanic55 (lines body)) bodies)
      directlyCallsForce irText = do
        bodies <- reachableDirectBodies irText
        pure (any (\(_, body) -> any (\ln -> maybe False isForceCallee (directCallCallee ln)) (lines body)) bodies)
      -- Self-tests for the direct-execution predicate itself (R4 P1):
      -- (A) `@mlf.code.7` containing `@mlf_prim1(i64 55,` passed ONLY as a function pointer
      --     to `@mlf.thunk.inline` must NOT be counted as directly executed (nor forced);
      -- (B) forcing that thunk via `@mlf.force` IS flagged by `directlyCallsForce`;
      -- (C) the same `@mlf.code.7` directly called from root or a directly-called worker MUST be counted.
      mockThunkOnlyIR =
        unlines
          [ "define dso_local ptr @mlf_entry() {",
            "  %root = call ptr @mlf.code.0(ptr null, ptr null)",
            "  ret ptr %root",
            "}",
            "define private ptr @mlf.code.0(ptr %e, ptr %a) {",
            "  %t = call ptr @mlf.thunk.inline(ptr @mlf.code.7, ptr null)",
            "  ret ptr inttoptr (i64 17 to ptr)",
            "}",
            "define private ptr @mlf.code.7(ptr %e, ptr %a) {",
            "  %p = call ptr @mlf_prim1(i64 55, ptr null)",
            "  ret ptr %p",
            "}"
          ]
      mockThunkForcedIR =
        unlines
          [ "define dso_local ptr @mlf_entry() {",
            "  %root = call ptr @mlf.code.0(ptr null, ptr null)",
            "  ret ptr %root",
            "}",
            "define private ptr @mlf.code.0(ptr %e, ptr %a) {",
            "  %t = call ptr @mlf.thunk.inline(ptr @mlf.code.7, ptr null)",
            "  %v = call ptr @mlf.force(ptr %t)",
            "  ret ptr %v",
            "}",
            "define private ptr @mlf.code.7(ptr %e, ptr %a) {",
            "  %p = call ptr @mlf_prim1(i64 55, ptr null)",
            "  ret ptr %p",
            "}"
          ]
      mockDirectRootIR =
        unlines
          [ "define dso_local ptr @mlf_entry() {",
            "  %root = call ptr @mlf.code.0(ptr null, ptr null)",
            "  ret ptr %root",
            "}",
            "define private ptr @mlf.code.0(ptr %e, ptr %a) {",
            "  %r = call ptr @mlf.code.7(ptr null, ptr null)",
            "  ret ptr %r",
            "}",
            "define private ptr @mlf.code.7(ptr %e, ptr %a) {",
            "  %p = call ptr @mlf_prim1(i64 55, ptr null)",
            "  ret ptr %p",
            "}"
          ]
      mockDirectWorkerIR =
        unlines
          [ "define dso_local ptr @mlf_entry() {",
            "  %root = call ptr @mlf.code.0(ptr null, ptr null)",
            "  ret ptr %root",
            "}",
            "define private ptr @mlf.code.0(ptr %e, ptr %a) {",
            "  %r = tail call fastcc ptr @mlf.worker.9(ptr inttoptr (i64 3 to ptr))",
            "  ret ptr %r",
            "}",
            "define private fastcc ptr @mlf.worker.9(ptr %x) {",
            "  %p = call ptr @mlf_prim1(i64 55, ptr null)",
            "  ret ptr %p",
            "}"
          ]
  mockLazyHit <- directlyExecutesPanic55 mockThunkOnlyIR
  mockLazyForce <- directlyCallsForce mockThunkOnlyIR
  mockForcedHit <- directlyExecutesPanic55 mockThunkForcedIR
  mockForcedForce <- directlyCallsForce mockThunkForcedIR
  mockRootHit <- directlyExecutesPanic55 mockDirectRootIR
  mockWorkerHit <- directlyExecutesPanic55 mockDirectWorkerIR
  check "B3b-1 R4 P1 self-test (neg): @mlf.code.7 passed only to @mlf.thunk.inline is NOT counted as direct panic or force"
    (False, False) (mockLazyHit, mockLazyForce)
  check "B3b-1 R4 P1 self-test (pos): @mlf.code.7 thunk forced via @mlf.force IS flagged as force"
    (False, True) (mockForcedHit, mockForcedForce)
  check "B3b-1 R4 P1 self-test (pos): @mlf.code.7 directly called by root IS counted as direct panic" True mockRootHit
  check "B3b-1 R4 P1 self-test (pos): @mlf_prim1(55) inside directly-called worker IS counted as direct panic" True mockWorkerHit

  T.Right chkShell <- pure (mkShellOrForceChecked 85000 "Mod:$strict$SPair" False)
  T.Right chkShellOrd <- pure (mkShellOrForceChecked 85100 "ordinary" False)
  T.Right chkForce1 <- pure (mkShellOrForceChecked 85200 "Mod:$strict$SPair" True)
  T.Right shellContraChunks <- pure (LLVM.emitCheckedChunksWithFacts rowsStrict1 [] False chkShell)
  T.Right shellMisChunks <- pure (LLVM.emitCheckedChunksWithFacts [("SPair", [True, False], H.literal "fShell")] [] False chkShell)
  T.Right shellHomOrdChunks <- pure (LLVM.emitCheckedChunksWithFacts [("SPair", [True, False], H.literal "ordinary")] [] False chkShellOrd)
  T.Right force1Chunks <- pure (LLVM.emitCheckedChunksWithFacts rowsStrict0 [] False chkForce1)
  let irTextOf = concatMap H.unpack
  contraPanic <- directlyExecutesPanic55 (irTextOf shellContraChunks)
  contraForce <- directlyCallsForce (irTextOf shellContraChunks)
  misPanic <- directlyExecutesPanic55 (irTextOf shellMisChunks)
  misForce <- directlyCallsForce (irTextOf shellMisChunks)
  homOrdPanic <- directlyExecutesPanic55 (irTextOf shellHomOrdChunks)
  homOrdForce <- directlyCallsForce (irTextOf shellHomOrdChunks)
  force1Panic <- directlyExecutesPanic55 (irTextOf force1Chunks)
  check "B3b-1 R4 P1: LLVM contradicted shell-only observation has 0 direct @mlf_prim1(i64 55,) and 0 @mlf.force"
    (False, False) (contraPanic, contraForce)
  check "B3b-1 R4 P1: LLVM misbound shell-only observation has 0 direct @mlf_prim1(i64 55,) and 0 @mlf.force"
    (False, False) (misPanic, misForce)
  check "B3b-1 R4 P1: LLVM homomorphic ordinary shell-only observation has 0 direct @mlf_prim1(i64 55,) and 0 @mlf.force"
    (False, False) (homOrdPanic, homOrdForce)
  check "B3b-1 R4 P1 positive control: LLVM explicit slot-1 read directly executes @mlf_prim1(i64 55,)" True force1Panic

  -- 2. All 3 cache keys: alpha-renaming invariance (chkA == chkB) + strictness/bit/wrapper differentiation.
  T.Right kCheckA <- pure (LLVM.checkedInputKeyWithFacts rowsStrict0 [] False chkA)
  T.Right kCheckB <- pure (LLVM.checkedInputKeyWithFacts rowsStrict0 [] False chkB)
  T.Right kCheckEmpty <- pure (LLVM.checkedInputKeyWithFacts [] [] False chkA)
  T.Right kCheckFlip <- pure (LLVM.checkedInputKeyWithFacts rowsStrict1 [] False chkFlip)
  T.Right kCheckContra <- pure (LLVM.checkedInputKeyWithFacts rowsStrict1 [] False chkA)
  T.Right kCheckOrd <- pure (LLVM.checkedInputKeyWithFacts rowsStrict0 [] False chkOrd)
  check "B3b-1 P1-3: checkedInputKeyWithFacts is alpha-invariant across disjoint binder IDs" True (kCheckA == kCheckB)
  check "B3b-1 P1-3: checkedInputKeyWithFacts distinguishes strict vs empty" True (kCheckA /= kCheckEmpty)
  check "B3b-1 P1-3: checkedInputKeyWithFacts distinguishes [True,False] vs [False,True]" True (kCheckA /= kCheckFlip)
  check "B3b-1 P1-3: checkedInputKeyWithFacts distinguishes proven vs contradicted" True (kCheckA /= kCheckContra)
  check "B3b-1 P1-3: checkedInputKeyWithFacts distinguishes canonical wrapper hint vs ordinary hint" True (kCheckA /= kCheckOrd)

  T.Right kCrateA <- pure (LLVM.crateInputKeyWithFacts rowsStrict0 [] False chkA)
  T.Right kCrateB <- pure (LLVM.crateInputKeyWithFacts rowsStrict0 [] False chkB)
  T.Right kCrateEmpty <- pure (LLVM.crateInputKeyWithFacts [] [] False chkA)
  T.Right kCrateFlip <- pure (LLVM.crateInputKeyWithFacts rowsStrict1 [] False chkFlip)
  T.Right kCrateOrd <- pure (LLVM.crateInputKeyWithFacts rowsStrict0 [] False chkOrd)
  check "B3b-1 P1-3: crateInputKeyWithFacts is alpha-invariant across disjoint binder IDs" True (kCrateA == kCrateB)
  check "B3b-1 P1-3: crateInputKeyWithFacts distinguishes strict vs empty" True (kCrateA /= kCrateEmpty)
  check "B3b-1 P1-3: crateInputKeyWithFacts distinguishes [True,False] vs [False,True]" True (kCrateA /= kCrateFlip)
  check "B3b-1 P1-3: crateInputKeyWithFacts distinguishes canonical wrapper hint vs ordinary hint" True (kCrateA /= kCrateOrd)

  T.Right prepA <- pure (LLVM.prepareCheckedWithFacts rowsStrict0 [] False chkA)
  T.Right prepB <- pure (LLVM.prepareCheckedWithFacts rowsStrict0 [] False chkB)
  T.Right prepEmpty <- pure (LLVM.prepareCheckedWithFacts [] [] False chkA)
  T.Right prepFlip <- pure (LLVM.prepareCheckedWithFacts rowsStrict1 [] False chkFlip)
  check "B3b-1 P1-3: preparedKey is alpha-invariant across disjoint binder IDs" True (LLVM.preparedKey prepA == LLVM.preparedKey prepB)
  check "B3b-1 P1-3: preparedKey distinguishes strict vs empty" True (LLVM.preparedKey prepA /= LLVM.preparedKey prepEmpty)
  check "B3b-1 P1-3: preparedKey distinguishes [True,False] vs [False,True]" True (LLVM.preparedKey prepA /= LLVM.preparedKey prepFlip)
  T.Right prepEmptyOrd <- pure (LLVM.prepareCheckedWithFacts [] [] False chkOrd)
  check "B3b-1 R2 P1-1a: contradicted preparedKey matches empty (no half-facts leaked into preparedKey)" True (LLVM.preparedKey prepContra == LLVM.preparedKey prepEmpty)
  check "B3b-1 R3 P1-1: homomorphic ordinary preparedKey matches empty (no half-facts leaked)" True (LLVM.preparedKey prepHomOrd == LLVM.preparedKey prepEmptyOrd)
  check "B3b-1 R2 P2-1: 0-! preparedKey omits prepared-strict-facts-v1 trailer" False
    ("prepared-strict-facts-v1" `isInfixOf` H.unpack (LLVM.preparedKey prepEmpty))

  -- 3. Disk cache cold/warm round-trip & invalidation on BOTH emitCheckedWithFacts & emitCrateCheckedWithFacts.
  let withTempDir tag action =
        bracket
          ( do
              tmp <- getTemporaryDirectory
              (path, h) <- openBinaryTempFile tmp ("mlf-b3b1-" ++ tag ++ "-")
              hClose h
              removeFile path
              createDirectory path
              pure path
          )
          ( \dir -> do
              exists <- doesDirectoryExist dir
              when exists (removeDirectoryRecursive dir)
          )
          action
      emitters =
        [ ("checked", CrateCodegen.emitCheckedWithFacts),
          ("crate", CrateCodegen.emitCrateCheckedWithFacts)
        ]
  forM_ emitters $ \(kind, emit) -> do
    withTempDir (kind ++ "-alpha") $ \dir -> do
      T.Right cold <- emit rowsStrict0 [] (H.literal dir) False chkA
      T.Right warm <- emit rowsStrict0 [] (H.literal dir) False chkB
      check ("B3b-1 P1-3 " ++ kind ++ " alpha-renamed warm hit") True
        (not (CrateCodegen.inputReused cold) && CrateCodegen.inputReused warm
          && CrateCodegen.inputDigest cold == CrateCodegen.inputDigest warm)
    withTempDir (kind ++ "-invalidate-1") $ \dir1 ->
      withTempDir (kind ++ "-invalidate-2") $ \dir2 -> do
        T.Right c0 <- emit rowsStrict0 [] (H.literal dir1) False chkA
        T.Right c1 <- emit rowsStrict1 [] (H.literal dir2) False chkA
        T.Right c1After0 <- emit rowsStrict1 [] (H.literal dir1) False chkA
        T.Right c0After1 <- emit rowsStrict0 [] (H.literal dir2) False chkA
        let ir = concatMap H.unpack . CrateCodegen.codeChunks
        check ("B3b-1 P1-3 " ++ kind ++ " bit flip invalidates disk cache in both orders") True
          (all (not . CrateCodegen.inputReused) [c0, c1, c1After0, c0After1]
            && CrateCodegen.inputDigest c0 /= CrateCodegen.inputDigest c1
            && ir c0 == ir c0After1 && ir c1 == ir c1After0)

  -- 4. P1-1 & R3 P1-1: CrateCodegen.closureStrictRows validates structured canonical `$strict$`
  --    wrapper identity per crate/module, poisons forged/misbound wrappers (e.g. ordinary fn),
  --    deduplicates ONLY exact triples, and NEVER first-wins masks conflicting bitmasks.
  let mkIfaceWithStrict cid rows loweredDecls =
        Artifact.CrateInterface
          (H.literal cid)
          []
          [H.literal "M"]
          []
          []
          []
          []
          []
          loweredDecls
          []
          (H.literal "")
          (H.literal (replicate 64 'a'))
          []
          (Modules.FrontendMetadata [] [] [] [] [] rows [])
      defCrate cid ent = Artifact.definitionName (H.literal cid) ent
      ctorSPairA = defCrate "crate-a" (Modules.Entity (H.literal "M") (H.literal "SPair") (Modules.Constructor (H.literal "SPair")))
      wrapSPairA = defCrate "crate-a" (Modules.Entity (H.literal "M") (H.literal "$strict$SPair") Modules.Value)
      ctorCleanA = defCrate "crate-a" (Modules.Entity (H.literal "M") (H.literal "CleanCtor") (Modules.Constructor (H.literal "CleanCtor")))
      wrapCleanA = defCrate "crate-a" (Modules.Entity (H.literal "M") (H.literal "$strict$CleanCtor") Modules.Value)
      ctorForgedA = defCrate "crate-a" (Modules.Entity (H.literal "M") (H.literal "ForgedCtor") (Modules.Constructor (H.literal "ForgedCtor")))
      wrapOrdinaryA = defCrate "crate-a" (Modules.Entity (H.literal "M") (H.literal "ordinary") Modules.Value)
      ifaceA =
        mkIfaceWithStrict
          "crate-a"
          [ (ctorSPairA, [True, False], wrapSPairA),
            (ctorCleanA, [True], wrapCleanA),
            (ctorForgedA, [True], wrapOrdinaryA)
          ]
          [sBoxDecl]
      ifaceB =
        mkIfaceWithStrict
          "crate-a"
          [ (ctorSPairA, [False, True], wrapSPairA),
            (ctorCleanA, [True], wrapCleanA)
          ]
          []
      mergedRows = CrateCodegen.closureStrictRows [ifaceA, ifaceB]
      csMap = M.fromList H.v_compareString [(ctorSPairA, (70, 2)), (ctorCleanA, (71, 1)), (ctorForgedA, (72, 1)), ("SBox", (73, 1))]
      mergedFacts = CF.fromFrontendMetadata csMap mergedRows []
  check "B3b-1 R3 P1-1: closureStrictRows keeps both conflicting SPair triples, dedups CleanCtor, rejects forged ordinary wrapper, and never guesses lowered SBox" 3 (length mergedRows)
  check "B3b-1 P1-1: conflicting SPair across interfaces is poisoned (zero half-facts)" True
    (not (CF.hasStrictField mergedFacts ctorSPairA) && null (CF.declaredStrictBits mergedFacts ctorSPairA)
      && case CF.lookupWrapper mergedFacts wrapSPairA of T.Nothing -> True; _ -> False)
  check "B3b-1 R3 P1-1: forged ordinary wrapper row is rejected at closureStrictRows (zero half-facts)" True
    (not (CF.hasStrictField mergedFacts ctorForgedA) && null (CF.declaredStrictBits mergedFacts ctorForgedA)
      && case CF.lookupWrapper mergedFacts wrapOrdinaryA of T.Nothing -> True; _ -> False)
  check "B3b-1 P1-1: exact duplicate CleanCtor survives cleanly" [True] (CF.declaredStrictBits mergedFacts ctorCleanA)
  check "B3b-1 P1-1: private lowered SBox absent from frontendStrictFields stays unknown" False (CF.hasStrictField mergedFacts "SBox")

  -- 5. Interprocedural callee (Analysis.hs:777) -> caller (Demand.hs) propagation &
  --    strict vs lazy field panic-order preservation:
  --    - With SPair !Int Int, callee's strictness on `y` propagates through Analysis into caller's Demand;
  --    - With LazyPair Int Int (empty facts), both callee and caller keep the barrier before `y`.
  let mkInterprocCore ctorName =
        let h = named 86000 "helper"
            c = named 86001 "caller"
            p = named 86002 "p"
            y = named 86003 "y"
            a = named 86004 "a"
            b = named 86005 "b"
            p2 = named 86006 "p2"
            y2 = named 86007 "y2"
            hRhs =
              IR.CLam p IR.RepPtr
                ( IR.CLam y IR.RepPtr
                    ( IR.CCase (IR.CVar p) T.Nothing IR.RepPtr
                        [ IR.CoreAlt
                            (T.XConstructorPattern (H.literal ctorName) [T.Just a, T.Just b])
                            (IR.CApp (IR.CApp (IR.CPrim T.PAddInt) (IR.CVar a)) (IR.CVar y))
                        ]
                    )
                )
            cRhs =
              IR.CLam p2 IR.RepPtr
                (IR.CLam y2 IR.RepPtr (IR.CApp (IR.CApp (IR.CVar h) (IR.CVar p2)) (IR.CVar y2)))
         in (h, c, IR.CLet h IR.RepPtr hRhs (IR.CLet c IR.RepPtr cRhs (IR.CVar c)))
      (_, callerStrict, progStrict) = mkInterprocCore "SPair"
      (_, callerLazy, progLazy) = mkInterprocCore "LazyPair"
      csInter = M.fromList H.v_compareString [("SPair", (70, 2)), ("LazyPair", (71, 2))]
      famInter = Codegen.familyExhaustiveness [["SPair"], ["LazyPair"]]
      strictFactsInter = CF.fromFrontendMetadata csInter rowsStrict0 []
      fsStrictInter = A.analyzeWithDirectFacts strictFactsInter IS.empty IS.empty famInter IM.empty progStrict
      fsLazyInter = A.analyzeWithDirectFacts strictFactsInter IS.empty IS.empty famInter IM.empty progLazy
      dStrictInter = D.analyzeWorkerDemandsWithWrappers D.PureValue IS.empty csInter famInter IM.empty strictFactsInter IM.empty IM.empty fsStrictInter
      dLazyInter = D.analyzeWorkerDemandsWithWrappers D.PureValue IS.empty csInter famInter IM.empty strictFactsInter IM.empty IM.empty fsLazyInter
      wdCallerStrict = M.get O.compareName callerStrict dStrictInter
      wdCallerLazy = M.get O.compareName callerLazy dLazyInter
  check "B3b-1 interproc: SPair !Int Int propagates through Analysis -> caller Demand [p2, y2]"
    [86006, 86007] (map O.nameId (D.wdOrderedPrefix wdCallerStrict))
  check "B3b-1 interproc: SPair !Int Int caller Demand complete=True" True (D.wdComplete wdCallerStrict)
  check "B3b-1 interproc: LazyPair Int Int keeps barrier in callee & caller [p2]"
    [86006] (map O.nameId (D.wdOrderedPrefix wdCallerLazy))
  check "B3b-1 interproc: LazyPair Int Int caller Demand complete=False" False (D.wdComplete wdCallerLazy)

pr460TailWrapperChecks :: IO ()
pr460TailWrapperChecks = do
  let ifE c y n = IR.CApp (IR.CApp (IR.CApp (IR.CPrim T.PIfThenElse) c) y) n
      appsE = IR.mkApp
      nodeCount :: IR.CoreExpr -> H.Int
      nodeCount e =
        let go term = case term of
              IR.CLam _ _ b -> 1 + go b
              IR.CApp f a -> 1 + go f + go a
              IR.CLet _ _ r b -> 1 + go r + go b
              IR.CLetRec ds b -> 1 + sum [go r | (_, _, r) <- ds] + go b
              IR.CJoin _ _ _ r b -> 1 + go r + go b
              IR.CJoinRec _ ds b -> 1 + sum [go r | (_, _, r) <- ds] + go b
              IR.CJump _ as -> 1 + sum (map go as)
              IR.CCase s _ _ alts -> 1 + go s + sum [go b | IR.CoreAlt _ b <- alts]
              _ -> 1
         in go e
      -- Build an opaque non-atom expression with exact node count `k` (k >= 3, odd or even).
      -- PAddInt x y has 5 nodes: App (App (Prim PAddInt) x) y.
      -- Each nested (+ 1) adds 4 nodes: App (App (Prim PAddInt) acc) (CInt 1).
      -- Each unary App (CVar f) acc adds 2 nodes.
      mkExactExpr :: H.Int -> IR.CoreExpr -> IR.CoreExpr
      mkExactExpr target base
        | target <= nodeCount base = base
        | otherwise =
            let diff = target - nodeCount base
                step cur d
                  | d <= 0 = cur
                  | d == 2 = appE (var 99001) cur
                  | d == 3 =
                      caseE
                        (intLit 0)
                        [ IR.CoreAlt (T.XConstructorPattern "A" []) cur,
                          IR.CoreAlt (T.XDefaultPattern T.Nothing) (intLit 0)
                        ]
                  | odd d =
                      step
                        ( caseE
                            (intLit 0)
                            [ IR.CoreAlt (T.XConstructorPattern "A" []) cur,
                              IR.CoreAlt (T.XDefaultPattern T.Nothing) (intLit 0)
                            ]
                        )
                        (d - 3)
                  | otherwise = step (appE (var 99001) cur) (d - 2)
             in step base diff
      hasJoinNamed :: H.Int -> IR.CoreExpr -> Bool
      hasJoinNamed jid term = case term of
        IR.CJoin _ j _ r b -> O.nameId j == jid || hasJoinNamed jid r || hasJoinNamed jid b
        IR.CJoinRec _ ds b -> any (\(j, _, r) -> O.nameId j == jid || hasJoinNamed jid r) ds || hasJoinNamed jid b
        IR.CLam _ _ b -> hasJoinNamed jid b
        IR.CApp f a -> hasJoinNamed jid f || hasJoinNamed jid a
        IR.CLet _ _ r b -> hasJoinNamed jid r || hasJoinNamed jid b
        IR.CLetRec ds b -> any (\(_, _, r) -> hasJoinNamed jid r) ds || hasJoinNamed jid b
        IR.CCase s _ _ alts -> hasJoinNamed jid s || any (\(IR.CoreAlt _ b) -> hasJoinNamed jid b) alts
        IR.CJump _ as -> any (hasJoinNamed jid) as
        _ -> False
      hasLetNamed :: H.Int -> IR.CoreExpr -> Bool
      hasLetNamed lid term = case term of
        IR.CLet n _ r b -> O.nameId n == lid || hasLetNamed lid r || hasLetNamed lid b
        IR.CLetRec ds b -> any (\(n, _, r) -> O.nameId n == lid || hasLetNamed lid r) ds || hasLetNamed lid b
        IR.CLam _ _ b -> hasLetNamed lid b
        IR.CApp f a -> hasLetNamed lid f || hasLetNamed lid a
        IR.CJoin _ _ _ r b -> hasLetNamed lid r || hasLetNamed lid b
        IR.CJoinRec _ ds b -> any (\(_, _, r) -> hasLetNamed lid r) ds || hasLetNamed lid b
        IR.CCase s _ _ alts -> hasLetNamed lid s || any (\(IR.CoreAlt _ b) -> hasLetNamed lid b) alts
        IR.CJump _ as -> any (hasLetNamed lid) as
        _ -> False
      countLamWith :: (IR.CoreExpr -> Bool) -> IR.CoreExpr -> Int
      countLamWith p term =
        let here = if p term then 1 else 0
         in here + case term of
              IR.CLam _ _ b -> countLamWith p b
              IR.CApp f a -> countLamWith p f + countLamWith p a
              IR.CLet _ _ r b -> countLamWith p r + countLamWith p b
              IR.CLetRec ds b -> sum [countLamWith p r | (_, _, r) <- ds] + countLamWith p b
              IR.CJoin _ _ _ r b -> countLamWith p r + countLamWith p b
              IR.CJoinRec _ ds b -> sum [countLamWith p r | (_, _, r) <- ds] + countLamWith p b
              IR.CCase s _ _ alts -> countLamWith p s + sum [countLamWith p b | IR.CoreAlt _ b <- alts]
              IR.CJump _ as -> sum (map (countLamWith p) as)
              _ -> 0
      -- Build a multi-free-var tail-forwarding wrapper of EXACT CoreExpr node count `k` (>= 11).
      -- Base shape: \b -> if cond then errExpr else b
      --   CLam(1) + CApp*3(3) + PIf(1) + cond(1) + errExpr(m) + b(1) = 7 + m.
      --   To ensure branchesToFreeValues = True, use `cond = CVar cId` and `errExpr` mentioning `errId` (>= 2 free vars).
      --   Base errExpr = CApp (CVar errId) (CInt 1) has 3 nodes -> total 10 nodes.
      --   With `mkExactExpr (k - 7) (appE (var errId) (intLit 1))` we hit any exact k >= 10!
      mkTailWrapper :: H.Int -> H.Int -> H.Int -> H.Int -> IR.CoreExpr
      mkTailWrapper targetNodes paramId condId errId =
        let errBase = appE (var errId) (intLit 1)
            errBody = mkExactExpr (targetNodes - 7) errBase
         in lamE (name paramId) (ifE (var condId) errBody (var paramId))
      -- Helper to build a local function containing a wrapper `w` called `nUses` times
      -- inside a multi-branch body (without triggering shareLocalConditional's exact 2-arm collapse).
      mkUseChain :: H.Int -> Int -> IR.CoreExpr
      mkUseChain wId nUses =
        let mkCall idx = appE (var wId) (appE (var 98000) (intLit (fromIntegral idx)))
            go i
              | i >= nUses = mkCall i
              | otherwise = ifE (appE (var 98001) (intLit (fromIntegral i))) (mkCall i) (go (i + 1))
         in if nUses == 2
              then
                ifE
                  (appE (var 98001) (intLit 1))
                  (ifE (appE (var 98001) (intLit 2)) (mkCall 1) (intLit 0))
                  (mkCall 2)
              else go 1

  -- =========================================================================
  -- T1 (P1-1): Core.hs:1955 16384 relaxation & bounds (|body'| <= 256, |rhs| <= 16384)
  -- =========================================================================
  let t1Rhs2600 = mkExactExpr 2600 (appE (var 91001) (var 91002))
      t1Rhs16385 = mkExactExpr 16385 (appE (var 91001) (var 91002))
      t1BodySmall = ifE (var 91003) (var 91010) (ifE (var 91004) (intLit 0) (var 91010))
      -- Exact 256-node and 257-node guard bodies with 2 tail uses of 91010:
      -- ifE cond errBranch (var 91010): 6 + nodeCount cond + nodeCount errBranch
      -- Choose cond = mkExactExpr (N - 10) (var 91003), errBranch = ifE (var 91004) (intLit 0) (var 91010) (7 nodes):
      -- wait: ifE (cond) (ifE c2 0 v) v -> 4 + nodeCount cond + 7 + 1 = 12 + nodeCount cond.
      mkGuardBody exactN =
        let condExpr = mkExactExpr (exactN - 12) (var 91003)
         in ifE condExpr (ifE (var 91004) (intLit 0) (var 91010)) (var 91010)
      t1Body256 = mkGuardBody 256
      t1Body257 = mkGuardBody 257
      t1Wrap rhs b = lamE (name 91000) (letE (name 91010) rhs b)
      t1OutPass = Core.contifyCore False IR.JoinPure IS.empty (t1Wrap t1Rhs2600 t1Body256)
      t1OutBody257 = Core.contifyCore False IR.JoinPure IS.empty (t1Wrap t1Rhs2600 t1Body257)
      t1OutRhs16385 = Core.contifyCore False IR.JoinPure IS.empty (t1Wrap t1Rhs16385 t1BodySmall)
  check "T1 exact nodeCount t1Rhs2600" 2600 (nodeCount t1Rhs2600)
  check "T1 exact nodeCount t1Rhs16385" 16385 (nodeCount t1Rhs16385)
  check "T1 exact nodeCount t1Body256" 256 (nodeCount t1Body256)
  check "T1 exact nodeCount t1Body257" 257 (nodeCount t1Body257)
  check "T1 Core.hs:1955 contifies |rhs|=2600 (>2048) with |body'|=256 (<=256)" True (hasJoinNamed 91010 t1OutPass)
  check "T1 Core.hs:1955 rejects |rhs|=2600 when |body'|=257 (>256)" False (hasJoinNamed 91010 t1OutBody257)
  check "T1 Core.hs:1955 rejects |rhs|=16385 (>16384) even with small body'" False (hasJoinNamed 91010 t1OutRhs16385)

  -- =========================================================================
  -- T2 (P1-1): Exact 4096 vs 4097 boundary on surviving Core.hs:1950/1955 limits
  -- =========================================================================
  -- Outer 0-arg CLet (id 91100) whose body contains an inner contified CJoin (id 91101)
  -- whose RHS + body combined has exact node count 4096 vs 4097.
  -- Inner join: CJoin JoinPure 91101 [] innerRhs (ifE c2 (CJump 91101 []) (CJump 91101 []))
  --   innerBody (ifE c2 (var 91101) (var 91101)) = 4 + 1 + 1 + 1 = 7 nodes (becomes 7 nodes with CJump [] too).
  --   Wait: outer CLet 91100 checks `hasTailBranch 8 body` on raw body `CLet 91101 innerRhs (ifE c2 (var 91101) (var 91101))` -> depth 1 <= 7 -> True!
  --   Then `body' = visit body` turns inner CLet 91101 into CJoin JoinPure 91101 [] innerRhs' (ifE c2 (CJump 91101 []) (CJump 91101 [])).
  --   Node count of `body'` = 1 (CJoin) + nodeCount innerRhs' + 7 = 8 + nodeCount innerRhs'.
  --   Inside innerRhs', place `ifE cond (var 91100) (var 91100)` padded to exact total `target - 8`.
  --   Note: `checkTailCall0Bounded 4096` traverses every node of `body'` (costing 1 per AST node, except `PIfThenElse` matches `CApp (CApp (CApp (CPrim PIfThenElse) cond) y) n` in ONE step, so it consumes slightly FEWER fuel steps than `remainingCoreSize`!).
  --   Therefore at nodeCount(body') == 4096, BOTH `checkTailCall0Bounded 4096` AND `remainingCoreSize 4096 body'` succeed;
  --   at nodeCount(body') == 4097, `remainingCoreSize 4096 body' == -1` rejects!
  let mkOuter4096 targetBodyNodes =
        let innerCond = mkExactExpr (targetBodyNodes - 8 - 6) (var 91105)
            innerRhs = ifE innerCond (var 91100) (var 91100)
            innerLet = letE (name 91101) innerRhs (ifE (var 91106) (var 91101) (var 91101))
            outerRhs = appE (var 91107) (var 91108)
         in lamE (name 91109) (letE (name 91100) outerRhs innerLet)
      t2Prog4096 = mkOuter4096 4096
      t2Prog4097 = mkOuter4096 4097
      t2Out4096 = Core.contifyCore False IR.JoinPure IS.empty t2Prog4096
      t2Out4097 = Core.contifyCore False IR.JoinPure IS.empty t2Prog4097
      -- Verify exact body' size for 4096 and 4097 cases
      innerBody4096 = case t2Prog4096 of IR.CLam _ _ (IR.CLet _ _ _ b) -> Core.contifyCore True IR.JoinPure IS.empty b; _ -> intLit 0
      innerBody4097 = case t2Prog4097 of IR.CLam _ _ (IR.CLet _ _ _ b) -> Core.contifyCore True IR.JoinPure IS.empty b; _ -> intLit 0
  check "T2 exact body' nodeCount 4096" 4096 (nodeCount innerBody4096)
  check "T2 exact body' nodeCount 4097" 4097 (nodeCount innerBody4097)
  check "T2 remainingCoreSize 4096 on 4096 == 0" 0 (Core.remainingCoreSize 4096 innerBody4096)
  check "T2 remainingCoreSize 4096 on 4097 == -1" (-1) (Core.remainingCoreSize 4096 innerBody4097)
  check "T2 outer 0-arg CLet contifies at exact 4096 boundary" True (hasJoinNamed 91100 t2Out4096)
  check "T2 outer 0-arg CLet stays CLet at exact 4097 boundary" False (hasJoinNamed 91100 t2Out4097)
  check "T2 inner join 91101 still contified in 4097 case" True (hasJoinNamed 91101 t2Out4097)

  -- =========================================================================
  -- T3 (P1-2): Queued saturation, shadowing, and multiplicity checks
  -- =========================================================================
  let t3W = name 91200
      t3Q = name 91201
      t3SatTree = O.indexUses (ifE (var 91202) (appE (var 91200) (intLit 1)) (appE (var 91200) (intLit 2)))
      t3EscTree = O.indexUses (ifE (var 91202) (appE (var 91200) (intLit 1)) (appE (var 91203) (var 91200)))
      t3UnsatTree = O.indexUses (appE (var 91200) (intLit 1)) -- arity-2 called with 1 arg
      -- Shadowing tree: 1 real saturated call + 4 shadowed occurrences (CLam, CLet, CCase pat, CJoin param)
      t3ShadowTree =
        O.indexUses
          ( appsE
              (var 91205)
              [ appE (var 91200) (intLit 1),
                lamE t3W (var 91200),
                letE t3W (intLit 9) (var 91200),
                caseE (var 91206) [IR.CoreAlt (T.XConstructorPattern "K" [T.Just t3W]) (var 91200)],
                IR.CJoin IR.JoinPure (name 91207) [(IR.RepPtr, t3W)] (var 91200) (IR.CJump (name 91207) [intLit 0])
              ]
          )
      t3BaseEmpty = O.indexUses (intLit 0)
      t3StatsMult3Sat = O.updateStats (O.nameId t3Q) 3 t3SatTree (O.beginStats t3BaseEmpty)
      t3StatsMult3Esc = O.updateStats (O.nameId t3Q) 3 t3EscTree (O.beginStats t3BaseEmpty)
      t3StatsMult3Unsat = O.updateStats (O.nameId t3Q) 3 t3UnsatTree (O.beginStats t3BaseEmpty)
      t3StatsMult2Shadow = O.updateStats (O.nameId t3Q) 2 t3ShadowTree (O.beginStats t3BaseEmpty)
      toMaybe m = case m of
        T.Nothing -> Nothing
        T.Just v -> Just v
  check "T3 queued mult=3 x 2 saturated calls: statsExactCount == 6" 6 (O.statsExactCount t3StatsMult3Sat t3W)
  check
    "T3 queued mult=3 x 2 saturated calls: statsSaturatedCount == Just 6"
    (Just 6)
    (toMaybe (O.statsSaturatedCount t3StatsMult3Sat t3W 1))
  check
    "T3 queued mult=3 with 1 escaped bare use: statsSaturatedCount == Nothing"
    Nothing
    (toMaybe (O.statsSaturatedCount t3StatsMult3Esc t3W 1))
  check
    "T3 queued mult=3 with 1 unsaturated arity-2 call: statsSaturatedCount == Nothing"
    Nothing
    (toMaybe (O.statsSaturatedCount t3StatsMult3Unsat t3W 2))
  check
    "T3 queued mult=2 with CLam/CLet/CCase/CJoin shadowing: statsExactCount == 2"
    2
    (O.statsExactCount t3StatsMult2Shadow t3W)
  check
    "T3 queued mult=2 with CLam/CLet/CCase/CJoin shadowing: statsSaturatedCount == Just 2"
    (Just 2)
    (toMaybe (O.statsSaturatedCount t3StatsMult2Shadow t3W 1))
  -- End-to-end spine check: wrapper with escaped occurrence hidden inside a queued replacement is NOT inlined.
  let t3EndToEndEsc =
        lamE
          (name 91220)
          ( letE
              (name 91221)
              (mkTailWrapper 16 91222 91220 91229)
              ( letE
                  (name 91223)
                  (appsE (IR.CCon "Pair") [var 91221, var 91220])
                  (ifE (var 91220) (appE (var 91221) (var 91223)) (appE (var 91221) (intLit 0)))
              )
          )
      t3OptEsc = O.optimizeChecked t3EndToEndEsc
  check
    "T3 end-to-end queued escape prevents tail-wrapper inlining"
    1
    (countLamWith (\e -> case e of IR.CLam _ _ (IR.CApp (IR.CApp (IR.CApp (IR.CPrim T.PIfThenElse) _) _) (IR.CVar _)) -> True; _ -> False) t3OptEsc)

  -- =========================================================================
  -- T4 (P1-3): isSmall mixed chain, CVar alias laundering, outer/module spine blocking
  -- =========================================================================
  -- Small closed lambda `f` (12 nodes, <= 24, 0 free vars => passes isSmall & branchesToFreeValues=False)
  let mkClosedSmallLam pId =
        lamE
          (name pId)
          (ifE (prim T.PEqInt [var pId, intLit 7]) (intLit 11) (intLit 13))
      t4SmallF = mkClosedSmallLam 91301
      -- w calls f twice in its error branch: w b = if c then f (f 1) else b
      t4W fId = lamE (name 91302) (ifE (var 91303) (appE (var fId) (appE (var fId) (intLit 1))) (var 91302))
      -- (a) Same spine: f then w (3 uses so shareLocalConditional does not collapse w to 1 use)
      t4SameSpine =
        lamE
          (name 91303)
          ( letE
              (name 91304)
              t4SmallF
              ( letE
                  (name 91305)
                  (t4W 91304)
                  (mkUseChain 91305 3)
              )
          )
      t4SameOpt = O.optimizeChecked t4SameSpine
      -- (b) Alias laundering: f -> a -> w
      t4Alias =
        lamE
          (name 91303)
          ( letE
              (name 91304)
              t4SmallF
              ( letE
                  (name 91306)
                  (var 91304)
                  ( letE
                      (name 91305)
                      (t4W 91306)
                      (mkUseChain 91305 3)
                  )
              )
          )
      t4AliasOpt = O.optimizeChecked t4Alias
      -- (c) Module top-level f referenced by local w inside CCase
      t4TopLevel =
        letE
          (name 91304)
          t4SmallF
          ( letE
              (name 91307)
              ( lamE
                  (name 91303)
                  ( caseE
                      (var 91303)
                      [ IR.CoreAlt
                          (T.XConstructorPattern "True" [])
                          ( letE
                              (name 91305)
                              (t4W 91304)
                              (mkUseChain 91305 3)
                          ),
                        IR.CoreAlt (T.XDefaultPattern T.Nothing) (appE (var 91304) (intLit 7))
                      ]
                  )
              )
              (var 91307)
          )
      t4TopOpt = O.optimizeChecked t4TopLevel
      isClosedSmallBody e = case e of
        IR.CLam _ _ (IR.CApp (IR.CApp (IR.CApp (IR.CPrim T.PIfThenElse) _) (IR.CInt 11)) (IR.CInt 13)) -> True
        _ -> False
  check "T4-a same-spine isSmall closed lambda f stays unexpanded (1 lambda, not duplicated into w)" 1 (countLamWith isClosedSmallBody t4SameOpt)
  check "T4-b CVar alias laundering keeps f unexpanded (1 lambda)" 1 (countLamWith isClosedSmallBody t4AliasOpt)
  check "T4-c top-level module f referenced by inner CCase tail wrapper stays unexpanded (1 lambda)" 1 (countLamWith isClosedSmallBody t4TopOpt)

  -- =========================================================================
  -- T5 (P1-3): Nested CLam/CCase shared 384 declaration budget + deep chain & DAG <= 768
  -- =========================================================================
  -- Each wrapper has 30 nodes * 8 uses = 240 cost (<= 256 & <= 384).
  -- (a) Single round (TailState 384 IS.empty): 2 sibling CCase arms share 384 -> first spends 240 (144 left),
  --     second needs 240 > 144 so MUST stay uninlined (1 of 2 survives).
  -- (b) Full optimizeChecked (tailRounds = 2 => <= 2 * 384 = 768): 4 sibling 240-cost wrappers across
  --     CCase arms and nested CLam -> round 1 expands 1, round 2 expands 1, remaining 2 MUST survive!
  let t5W1 = mkTailWrapper 30 91401 91400 91491
      t5W2 = mkTailWrapper 30 91402 91400 91492
      t5W3 = mkTailWrapper 30 91403 91400 91493
      t5W4 = mkTailWrapper 30 91404 91400 91494
      t5SharedTwo =
        lamE
          (name 91400)
          ( caseE
              (var 91400)
              [ IR.CoreAlt (T.XConstructorPattern "A" []) (letE (name 91411) t5W1 (mkUseChain 91411 8)),
                IR.CoreAlt (T.XConstructorPattern "B" []) (letE (name 91412) t5W2 (mkUseChain 91412 8))
              ]
          )
      (t5SingleRound, _, t5SingleSt) = O.passCheckedAt (O.TailState 384 IS.empty IM.empty) t5SharedTwo 91900
      t5SharedFour =
        lamE
          (name 91400)
          ( caseE
              (var 91400)
              [ IR.CoreAlt (T.XConstructorPattern "A" []) (letE (name 91411) t5W1 (mkUseChain 91411 8)),
                IR.CoreAlt (T.XConstructorPattern "B" []) (letE (name 91412) t5W2 (mkUseChain 91412 8)),
                IR.CoreAlt (T.XConstructorPattern "C" []) (lamE (name 91415) (letE (name 91413) t5W3 (mkUseChain 91413 8))),
                IR.CoreAlt (T.XConstructorPattern "D" []) (lamE (name 91416) (letE (name 91414) t5W4 (mkUseChain 91414 8)))
              ]
          )
      t5FourOpt = O.optimizeChecked t5SharedFour
      isTailWrapLam e = case e of
        IR.CLam _ _ (IR.CApp (IR.CApp (IR.CApp (IR.CPrim T.PIfThenElse) _) _) (IR.CVar _)) -> True
        _ -> False
  check "T5 single round (384 budget) across sibling CCase arms: remaining budget == 144" 144 (O.tailBudget t5SingleSt)
  check "T5 single round (384 budget) across sibling CCase arms: first wrapper let 91411 eliminated" False (hasLetNamed 91411 (O.useTerm t5SingleRound))
  check "T5 single round (384 budget) across sibling CCase arms: second wrapper let 91412 retained" True (hasLetNamed 91412 (O.useTerm t5SingleRound))
  check "T5 full optimizeChecked (2 rounds <= 768) across 4 CCase/CLam wrappers: 2 of 4 survive" 2 (countLamWith isTailWrapLam t5FourOpt)

  -- Deep chain w1 -> w2 -> w3 -> w4 -> w5 -> w6 (each calls next twice)
  let mkChainLink nextId paramId condId =
        lamE
          (name paramId)
          (ifE (var condId) (appE (var nextId) (appE (var nextId) (intLit 1))) (var paramId))
      t5Chain =
        lamE
          (name 91420)
          ( letE
              (name 91421)
              (mkTailWrapper 16 91431 91420 91499)
              ( letE
                  (name 91422)
                  (mkChainLink 91421 91432 91420)
                  ( letE
                      (name 91423)
                      (mkChainLink 91422 91433 91420)
                      ( letE
                          (name 91424)
                          (mkChainLink 91423 91434 91420)
                          ( letE
                              (name 91425)
                              (mkChainLink 91424 91435 91420)
                              ( letE
                                  (name 91426)
                                  (mkChainLink 91425 91436 91420)
                                  (mkUseChain 91426 3)
                              )
                          )
                      )
                  )
              )
          )
      t5ChainOpt = O.optimizeChecked t5Chain
      t5ChainGrowth = nodeCount t5ChainOpt - nodeCount t5Chain
  check "T5 deep chain w1..w6 growth bounded <= 768 (no exponential blowup)" True (t5ChainGrowth <= 768)

  -- Branching DAG: d1/d2 call a/b, a/b call c
  let mkDagNode lId rId paramId condId =
        lamE (name paramId) (ifE (var condId) (appE (var lId) (appE (var rId) (intLit 1))) (var paramId))
      t5Dag =
        lamE
          (name 91450)
          ( letE
              (name 91451)
              (mkTailWrapper 16 91461 91450 91499)
              ( letE
                  (name 91452)
                  (mkChainLink 91451 91462 91450)
                  ( letE
                      (name 91453)
                      (mkChainLink 91451 91463 91450)
                      ( letE
                          (name 91454)
                          (mkDagNode 91452 91453 91464 91450)
                          ( letE
                              (name 91455)
                              (mkDagNode 91452 91453 91465 91450)
                              (ifE (var 91450) (appE (var 91454) (appE (var 91455) (intLit 1))) (appE (var 91455) (appE (var 91454) (intLit 2))))
                          )
                      )
                  )
              )
          )
      t5DagOpt = O.optimizeChecked t5Dag
      t5DagGrowth = nodeCount t5DagOpt - nodeCount t5Dag
  check "T5 branching DAG growth bounded <= 768" True (t5DagGrowth <= 768)

  -- =========================================================================
  -- T6 (P1-3): CLetRec shadowed restart (:4351) & disabled round (tailRounds=0)
  -- =========================================================================
  let t6BlockedId = 91501
      t6RecSpine0 = O.beginSpineWith (O.TailState 120 (IS.singleton t6BlockedId) IM.empty) (O.indexUses (ifE (var 91500) (appE (var t6BlockedId) (intLit 1)) (appE (var t6BlockedId) (intLit 2))))
      -- Force shadowed = True by inserting t6BlockedId into statsRemoved or using a binding referencing a replacement
      t6RecSpine1 =
        case t6RecSpine0 of
          O.CheckedSpine b fs reps st leg ts ->
            O.CheckedSpine b fs (IM.insert 91599 (O.RepeatReplacement (O.indexUses (intLit 0))) reps) st leg ts
      t6RecBindings = [(name t6BlockedId, IR.RepPtr, O.indexUses (lamE (name 91502) (prim T.PAddInt [var 91502, var 91599])))]
      (t6AfterRec, _) = O.runFresh (O.delayCheckedRecSpineWith O.indexedSpineUseClass t6RecBindings t6RecSpine1) 92000
      t6RecMat = O.useTerm (O.materializeSpine t6AfterRec)
  check "T6 CLetRec shadowed restart preserves declBudget=120" 120 (O.tailBudget (O.spineTailState t6AfterRec))
  check "T6 CLetRec shadowed restart preserves blockedIds" True (IS.member t6BlockedId (O.tailBlocked (O.spineTailState t6AfterRec)))
  check "T6 CLetRec shadowed restart does not expand blocked non-atom smallValue" True (hasLetNamed t6BlockedId t6RecMat)

  -- Disabled rounds (tailRounds = 0) across normal fn, CApp, CCase, nested CLam, longDeclarationFunction, stableBindingGroup, legacy entries
  let t6Eligible21 = mkTailWrapper 21 91511 91510 91590
      t6NormalFn = lamE (name 91510) (letE (name 91512) t6Eligible21 (mkUseChain 91512 4))
      t6LongFn =
        lamE
          (name 91510)
          ( foldr
              (\k acc -> letE (name (91520 + k)) (appE (var 91591) (intLit k)) acc)
              (letE (name 91512) t6Eligible21 (mkUseChain 91512 4))
              [1 .. 18 :: H.Int]
          )
      t6RecGroup = letRecE [(name 91550, t6NormalFn), (name 91551, t6LongFn)] (appE (var 91550) (var 91551))
      ((t6DisIter, _, _, _), _) = O.runFresh (O.stableDeclarationIterationsCachedWithTail O.indexedSpineUseClass M.empty 4 0 IS.empty IM.empty t6RecGroup) 93000
      (t6LegacyPass, _) = O.runFresh (O.passOwnedUsing True t6NormalFn) 93000
      (t6LegacyIter, _) = O.runFresh (O.iterationsOwnedFor True M.empty 4 t6NormalFn) 93000
  check "T6 longDeclarationFunction shape confirmed" True (O.longDeclarationFunction t6LongFn)
  check "T6 tailRounds=0 preserves both normal & longDeclarationFunction wrappers in stableBindingGroup" 2 (countLamWith isTailWrapLam t6DisIter)
  check "T6 legacy passOwnedUsing True is fail-closed (0 tail expansion)" 1 (countLamWith isTailWrapLam t6LegacyPass)
  check "T6 legacy iterationsOwnedFor True is fail-closed (0 tail expansion)" 1 (countLamWith isTailWrapLam t6LegacyIter)

  -- =========================================================================
  -- T7: Exact 24 / 25 / 32 / 33 node boundaries & laziness / sharing
  -- =========================================================================
  let runBoundary nodes uses =
        let w = mkTailWrapper nodes 91601 91600 91690
            prog = lamE (name 91600) (letE (name 91602) w (mkUseChain 91602 uses))
         in (nodeCount w, countLamWith isTailWrapLam (O.optimizeChecked prog))
      (n24a, r24_13) = runBoundary 24 13 -- 24*13 = 312 <= 320 -> inlined (0 surviving lam)
      (_, r24_14) = runBoundary 24 14 -- 24*14 = 336 > 320  -> rejected (1 surviving lam)
      (n25a, r25_8) = runBoundary 25 8 -- 25*8  = 200 <= 256 -> inlined
      (_, r25_9) = runBoundary 25 9 -- uses 9 > 8         -> rejected
      (n32a, r32_8) = runBoundary 32 8 -- 32*8  = 256 <= 256 -> inlined
      (_, r32_9) = runBoundary 32 9 -- uses 9 > 8         -> rejected
      (n33a, r33_2) = runBoundary 33 2 -- 33 > 32            -> rejected
      -- Top-level module wrapper (21 nodes, 4 uses) must stay rejected
      t7TopWrap = letE (name 91610) (mkTailWrapper 21 91611 91612 91691) (mkUseChain 91610 4)
  check "T7 exact wrapper sizes (24,25,32,33)" (24, 25, 32, 33) (n24a, n25a, n32a, n33a)
  check "T7 size=24 uses=13 (cost 312<=320) inlines" 0 r24_13
  check "T7 size=24 uses=14 (cost 336>320) rejects" 1 r24_14
  check "T7 size=25 uses=8 (cost 200<=256) inlines" 0 r25_8
  check "T7 size=25 uses=9 (>8) rejects" 1 r25_9
  check "T7 size=32 uses=8 (cost 256<=256) inlines" 0 r32_8
  check "T7 size=32 uses=9 (>8) rejects" 1 r32_9
  check "T7 size=33 uses=2 (>32) rejects" 1 r33_2
  check "T7 top-level module 21-node wrapper stays rejected" 1 (countLamWith isTailWrapLam (O.optimizeChecked t7TopWrap))

  -- Both captured values are essential: one free occurrence would send the
  -- wrapper through the ordinary small-lambda path, bypassing the budget.
  -- VerifyStackProbe also executes this shape with a failing fallback.
  let t7LazyW =
        lamE
          (name 91620)
          ( lamE
              (name 91621)
              (ifE (prim T.PEqInt [var 91620, var 91695]) (prim T.PAddInt [var 91620, var 91692]) (var 91621))
          )
      t7Expensive = appE (var 91693) (intLit 42)
      t7Bot = appE (var 91694) (strLit "must-not-force")
      t7LazyProg =
        lamE
          (name 91622)
          ( letE
              (name 91623)
              t7LazyW
              (ifE (var 91622) (appsE (var 91623) [t7Expensive, t7Bot]) (appsE (var 91623) [t7Expensive, intLit 9]))
          )
      t7LazyOpt = O.optimizeChecked t7LazyProg
      t7Check body =
        let prog = lamE (name 91622) (letE (name 91623) t7LazyW body)
            (tree, _, st) = O.passCheckedAt (O.TailState 34 IS.empty IM.empty) prog 94000
         in (hasLetNamed 91623 (O.useTerm tree), O.tailBudget st)
      t7Use rhs = appsE (var 91623) [t7Expensive, rhs]
      t7A = t7Use t7Bot
      t7B = t7Use (intLit 9)
      t7Other = t7Use (intLit 7)
      t7Case = caseE (var 91622) [IR.CoreAlt (T.XConstructorPattern "A" []) t7A, IR.CoreAlt (T.XDefaultPattern T.Nothing) t7B]
      -- A let-bound worker has its own tail positions. An ordinary
      -- argument in an unevaluated let RHS does not.
      t7Nested =
        let worker = lamE (name 91625) (appsE (var 91623) [var 91625, t7Bot])
            call n = appE (var 91624) (intLit n)
         in ifE (var 91622) (letE (name 91624) worker (appsE (IR.CCon "Pair") [call 1, call 2])) t7B
      t7Pending =
        ifE (var 91622) (letE (name 91624) t7A (appsE (IR.CCon "Pair") [var 91624, var 91624])) t7B
      -- A conditional wrapper such as save code = if skip then code
      -- else append code suffix still needs a thunk on the second path.
      t7Mixed = lamE (name 91626) (ifE (var 91695) (var 91626) (appE (var 91692) (var 91626)))
      t7MixedProg = letE (name 91627) t7Mixed (mkUseChain 91627 2)
      (mixedTree, _, mixedState) = O.passCheckedAt (O.TailState 34 IS.empty IM.empty) t7MixedProg 94000
      t7Pass budget =
        let (tree, _, st) = O.passCheckedAt (O.TailState budget IS.empty IM.empty) t7LazyProg 94000
         in (hasLetNamed 91623 (O.useTerm tree), O.tailBudget st)
      countSentinelCall sId e = case e of
        IR.CApp (IR.CVar n) a -> (if O.nameId n == sId then 1 else 0) + countSentinelCall sId a
        IR.CLam _ _ b -> countSentinelCall sId b
        IR.CApp f a -> countSentinelCall sId f + countSentinelCall sId a
        IR.CLet _ _ r b -> countSentinelCall sId r + countSentinelCall sId b
        IR.CLetRec ds b -> sum [countSentinelCall sId r | (_, _, r) <- ds] + countSentinelCall sId b
        IR.CJoin _ _ _ r b -> countSentinelCall sId r + countSentinelCall sId b
        IR.CJoinRec _ ds b -> sum [countSentinelCall sId r | (_, _, r) <- ds] + countSentinelCall sId b
        IR.CCase s _ _ alts -> countSentinelCall sId s + sum [countSentinelCall sId b | IR.CoreAlt _ b <- alts]
        IR.CJump _ as -> sum (map (countSentinelCall sId) as)
        _ -> 0
  check "T7 two 17-node copies consume exactly 34" (False, 0) (t7Pass 34)
  check "T7 one unit short retains the wrapper" (True, 33) (t7Pass 33)
  check "T7 a case arm can expose the forwarded call" (False, 0) (t7Check t7Case)
  check "T7 a nested worker has a tail position of its own" (False, 0) (t7Check t7Nested)
  check "T7 an ordinary let RHS has no corresponding tail position" (True, 34) (t7Check t7Pending)
  check "T7 a mixed tail and non-tail parameter must stay shared" (True, 34) (hasLetNamed 91627 (O.useTerm mixedTree), O.tailBudget mixedState)
  check "T7 non-tail uses cannot justify expansion" (True, 34) (t7Check (appsE (IR.CCon "Pair") [t7A, t7B]))
  check "T7 a call in an unforwarded argument cannot justify expansion" (True, 34) (t7Check (ifE (var 91622) t7Other t7B))
  check "T7 an over-applied wrapper cannot expose its argument in tail position" (True, 34) (t7Check (ifE (var 91622) (appE t7A (intLit 1)) t7B))
  check
    "T7 lazy beta keeps multi-use non-tail arg shared (2 call sites -> 2 total expensive calls, not 4)"
    2
    (countSentinelCall 91693 t7LazyOpt)
  check
    "T7 lazy beta retains one fallback call"
    1
    (countSentinelCall 91694 t7LazyOpt)

  -- A local forwarding wrapper and a separate comparison worker share an
  -- accessor. Blocking the accessor or the constructor prevents ordinary
  -- specialization of every call to it, including in unrelated workers.
  let slot = name 92202
      arm = IR.CoreAlt (T.XConstructorPattern "Ops" [T.Just slot, T.Nothing]) (var 92202)
      select = lamE (name 92201) (caseE (var 92201) [arm])
      ops field other = IR.mkApp (IR.CCon "Ops") [field, other]
      bad = prim T.PPanic [strLit "unused method"]
      methods = ops (IR.CPrim T.PEqInt) bad
      access = appE (var 92203) (var 92204)
      projection = caseE (var 92204) [arm]
      next op = lamE (name 92210) (lamE (name 92211) (ifE (IR.mkApp op [var 92210, var 92212]) (prim T.PAddInt [var 92210, var 92213]) (var 92211)))
      forward i = IR.mkApp (var 92209) [var 92212, appE (var 92214) (intLit i)]
      wrapper op = letE (name 92209) (next op) (ifE (var 92215) (forward 3) (forward 7))
      arities = M.fromList H.v_compareString [("Ops", T.Just 2)]
      known i rhs = O.collectConstructorFactsForTail True True arities IM.empty (letE (name i) rhs (intLit 0))
      oneRound facts op =
        let (tree, _, st) = O.passCheckedAt (O.TailState 384 IS.empty facts) (wrapper op) 94000
         in (hasLetNamed 92209 (O.useTerm tree), O.tailBudget st, IS.null (O.tailBlocked st))
      retained = (True, 384, True)
      accepted = (False, 346, False)
      other = lamE (name 92216) (IR.mkApp access [var 92216, intLit 0])
      worker = lamE (name 92212) (lamE (name 92213) (wrapper access))
      program = letE (name 92203) select (letE (name 92204) methods (IR.mkApp (IR.CCon "Pair") [worker, other]))
      pairBody term = case term of
        IR.CLet _ _ _ rest -> pairBody rest
        IR.CLetRec _ rest -> pairBody rest
        _ -> IR.applications term
  case pairBody (O.optimizeChecked program) of
    (IR.CCon _, [_, IR.CLam arg _ body]) ->
      check "T7 keep independent primitive comparison" True (O.sameStableInput (prim T.PEqInt [IR.CVar arg, intLit 0]) body)
    _ -> fail "expected a pair of independent workers"
  check "T7 unrelated constructor allows expansion" accepted (oneRound (known 92220 methods) access)
  check "T7 a known selector protects dynamic owners" retained (oneRound (known 92203 select) access)
  let applied = IR.CoreAlt (T.XConstructorPattern "Ops" [T.Just slot, T.Nothing]) (appE (var 92202) (var 92223))
      alt = IR.CoreAlt (T.XConstructorPattern "Other" [T.Just (name 92224)]) (var 92224)
      eta = lamE (name 92201) (lamE (name 92223) (caseE (var 92201) [applied]))
      nested = lamE (name 92201) (lamE (name 92223) (appE (caseE (var 92201) [arm]) (var 92223)))
      multiple = lamE (name 92201) (caseE (var 92201) [arm, alt])
      inactive = O.collectConstructorFactsInt True arities IM.empty (letE (name 92203) select (intLit 0))
  check "T7 inactive rounds collect no selector markers" True (IM.null inactive)
  forM_ [eta, nested, multiple] $ \method ->
    check "T7 preserve a shared selector under application or alternative branches" retained (oneRound (known 92203 method) access)
  check "T7 a known owner protects a dynamic selector" retained (oneRound (known 92204 methods) access)
  check "T7 exposed field selection waits for ordinary projection" retained (oneRound IM.empty projection)
  check "T7 a lambda field remains available to other workers" retained (oneRound (known 92204 (ops (lamE (name 92218) (var 92218)) bad)) access)
  check "T7 leave an IO method shared" retained (oneRound (known 92204 (ops (IR.CPrim T.PPrintInt) bad)) access)
  let loop = letRecE [(name 92221, var 92221)] (var 92221)
      nonSelector = lamE (name 92201) (caseE (var 92201) [IR.CoreAlt (T.XConstructorPattern "Ops" [T.Just slot, T.Nothing]) (var 92222)])
  check "T7 leave an owner with a divergent sibling shared" retained (oneRound (known 92204 (ops (IR.CPrim T.PEqInt) loop)) access)
  check "T7 returning an outer value is not field selection" accepted (oneRound (known 92203 nonSelector) access)
  check "T7 explicit demand does not establish a constructor" accepted (oneRound (known 92204 (IR.mkSeqCore IR.RepPtr bad methods)) access)

  -- Beta contraction creates a fresh let *after* normalizing the argument.
  -- The argument spends 16 nodes on two copies, but still fits smallValue.
  -- Without protecting the new binder the next pass duplicates all copies.
  let betaWith captured =
        lamE
          (name 91820)
          ( lamE
              (name 91825)
              ( letE
                  (name 91821)
                  (lamE (name 91822) (ifE (var captured) (var captured) (var 91822)))
                  (appE (var 91821) (appE (var 91825) (appE (var 91821) (boolLit True))))
              )
          )
      betaArg = betaWith 91820
      betaFn = lamE (name 91823) (mkUseChain 91823 50)
      betaStart = O.TailState 384 IS.empty IM.empty
      (betaRhs, _, betaSpent) = O.passCheckedAt betaStart betaArg 98010
      (betaTree, betaSeed, betaState) = O.passCheckedAt betaStart (appE betaFn betaArg) 98010
      (betaNext, _, _) = O.passCheckedAt betaState (O.useTerm betaTree) betaSeed
      betaProtected fn st =
        let (_, out) = O.rewriteCheckedApplication betaStart st (O.indexUses fn) betaRhs
         in IS.member 91823 (O.tailBlocked out)
      betaLongArg = case betaArg of
        IR.CLam param rep body ->
          IR.CLam param rep (foldr (\i -> letE (name i) (intLit 0)) body [91830 .. 91845])
        _ -> error "expected a lambda"
      ((_, _, betaCached), _) =
        O.runFresh (O.cachedDeclarationPassWithTail O.indexedSpineUseClass True False betaStart IM.empty IM.empty (appE betaFn betaLongArg)) 98010
  check "T8 beta argument is still small" True (O.smallValue (O.useTerm betaRhs))
  check "T8 beta charged twice for the inner wrapper" 368 (O.tailBudget betaState)
  check "T8 beta protects a newly created binder" True (IS.member 91823 (O.tailBlocked betaState))
  check "T8 next pass keeps the expanded argument shared" True (hasLetNamed 91823 (O.useTerm betaNext))
  check "T8 beta across let protects the exposed binder" True (betaProtected (letE (name 91824) (intLit 1) betaFn) betaSpent)
  check "T8 beta across letrec protects the exposed binder" True (betaProtected (letRecE [(name 91824, var 91824)] betaFn) betaSpent)
  check "T8 beta without expansion leaves the binder eligible" False (betaProtected betaFn betaStart)
  check "T8 long argument follows the cached path" True (O.longDeclarationFunction betaLongArg)
  check "T8 cached beta protects a newly created binder" True (IS.member 91823 (O.tailBlocked betaCached))

  -- Selection, like beta reduction, introduces lets after the subject has
  -- been traversed. Only the subject's charge protects its projected values.
  let box = appE (IR.CCon "Box") betaArg
      fieldPat = T.XConstructorPattern "Box" [T.Just (name 91823)]
      useField subject = caseE subject [IR.CoreAlt fieldPat (mkUseChain 91823 50)]
      useBox = appsE (IR.CCon "Pair") [var 91823, var 91823]
      bindBox = IR.CCase box (T.Just (name 91823)) IR.RepPtr [IR.CoreAlt (T.XConstructorPattern "Box" [T.Nothing]) useBox]
      defaultBox = caseE box [IR.CoreAlt (T.XDefaultPattern (T.Just (name 91823))) useBox]
      both = IR.CCase box (T.Just (name 91824)) IR.RepPtr [IR.CoreAlt fieldPat (appsE (IR.CCon "Pair") [var 91824, var 91823])]
      runChecked (tree, seed, st) = O.passCheckedAt st (O.useTerm tree) seed
      firstChecked expr = O.passCheckedAt betaStart expr 98010
      stillCase tree = case O.useTerm tree of
        IR.CCase _ _ _ _ -> True
        _ -> False
      mixedCase@(whole, _, mixedSt) = firstChecked both
      (wholeNext, _, _) = runChecked mixedCase
      protectedCase expr =
        let first@(tree, _, st) = firstChecked expr
            (next, _, _) = runChecked first
         in (O.tailBudget st, IS.member 91823 (O.tailBlocked st), hasLetNamed 91823 (O.useTerm tree), hasLetNamed 91823 (O.useTerm next))
      onlyArm = caseE (appE (IR.CCon "Box") (mkClosedSmallLam 91828)) [IR.CoreAlt fieldPat (appsE (IR.CCon "Pair") [var 91823, betaArg])]
      (_, _, armState) = firstChecked onlyArm
      -- A live non-atomic beta/case inside the subject leaves the outer case unresolved until the following pass.
      delayedCase@(unselected, _, waiting) =
        firstChecked
          ( useField
              ( caseE
                  ( appE
                      (lamE (name 91847) (caseE (var 91847) [IR.CoreAlt (T.XConstructorPattern "Tag" [T.Nothing]) (IR.CCon "A")]))
                      (appE (IR.CCon "Tag") (intLit 0))
                  )
                  [IR.CoreAlt (T.XConstructorPattern "A" []) box]
              )
          )
      selectedCase@(selected, _, _) = runChecked delayedCase
      (shared, _, _) = runChecked selectedCase
      -- The first pass only sees a variable in function position. Inlining
      -- its lambda can rename the eventual beta binder.
      behindVar arg = letE (name 91846) betaFn (appE (var 91846) arg)
      delayedBeta expr =
        let delayedApp@(_, _, pending) = firstChecked expr
            contracted@(now, _, later) = runChecked delayedApp
            (resumed, _, _) = runChecked contracted
            actualId = case O.useTerm now of
              IR.CLet n _ _ _ -> O.nameId n
              _ -> -1
         in (O.tailBudget pending, O.tailBudget later, actualId >= 0 && IS.member actualId (O.tailBlocked later), hasLetNamed actualId (O.useTerm resumed))
      -- The captured flag disappears before beta reduction. Its former
      -- occurrences cannot identify the expanded argument on the next pass.
      closedArg = letE (name 91848) (boolLit True) (behindVar (betaWith 91848))
      wrappedArg = letE (name 91848) (boolLit True) (behindVar (appE (lamE (name 91847) (betaWith 91848)) (intLit 0)))
      hiddenArm = caseE (appE (lamE (name 91847) (IR.CCon "A")) (intLit 0)) [IR.CoreAlt (T.XConstructorPattern "A" []) (betaWith 91848)]
      fromArm = letE (name 91848) (boolLit True) (behindVar hiddenArm)
      -- Here beta happens first. The hidden arm only reaches the RHS of
      -- that let on the following pass, when the inner let/case resolves.
      laterArm = caseE (appE (var 91849) (appE (IR.CCon "Tag") (intLit 0))) [IR.CoreAlt (T.XConstructorPattern "A" []) betaArg]
      pendingArm = firstChecked (letE (name 91849) (lamE (name 91847) (caseE (var 91847) [IR.CoreAlt (T.XConstructorPattern "Tag" [T.Nothing]) (IR.CCon "A")])) (behindVar laterArm))
      pendingLet@(waitingLet, _, _) = runChecked pendingArm
      selectedArm@(selectedLet, _, _) = runChecked pendingLet
      (afterSharing, _, _) = runChecked selectedArm
      keptSelected = case (O.useTerm waitingLet, O.useTerm selectedLet) of
        (IR.CLet n _ (IR.CCase _ _ _ _) _, IR.CLet n' _ (IR.CLam _ _ _) _) ->
          O.nameId n == O.nameId n' && hasLetNamed (O.nameId n) (O.useTerm afterSharing)
        _ -> False
      blockedArg arg =
        let st = O.TailState 0 (IS.singleton 91820) IM.empty
            (_, out) = O.rewriteCheckedApplication st st (O.indexUses betaFn) (O.indexUses arg)
         in IS.member 91823 (O.tailBlocked out)
  check "T8 case field keeps all 50 uses shared" (368, True, True, True) (protectedCase (useField box))
  check "T8 case subject binder stays shared" (368, True, True, True) (protectedCase bindBox)
  check "T8 default binder stays shared" (368, True, True, True) (protectedCase defaultBox)
  check "T8 arm alone spends budget without blocking the field" (368, False) (O.tailBudget armState, IS.member 91823 (O.tailBlocked armState))
  check "T8 binding both a field and its subject must not duplicate the field" True (stillCase whole && stillCase wholeNext)
  check "T8 protects both potential bindings" True (all (\i -> IS.member i (O.tailBlocked mixedSt)) [91823, 91824])
  check "T8 case is still unresolved" True (stillCase unselected)
  check "T8 delayed case blocks before selection" (368, True) (O.tailBudget waiting, IS.member 91823 (O.tailBlocked waiting))
  check "T8 delayed selection creates and keeps a shared field" True (hasLetNamed 91823 (O.useTerm selected) && hasLetNamed 91823 (O.useTerm shared))
  check "T8 delayed beta keeps all 50 uses shared" (368, 368, True, True) (delayedBeta (behindVar betaArg))
  check "T8 delayed beta survives replacing the captured flag" (368, 368, True, True) (delayedBeta closedArg)
  check "T8 delayed beta survives a leading let on the argument" (368, 368, True, True) (delayedBeta wrappedArg)
  check "T8 delayed beta survives a previously unknown case arm" (368, 368, True, True) (delayedBeta fromArm)
  check "T8 an arm selected after beta still shares the lambda" True keptSelected
  check "T8 delayed beta recognizes a charged lambda under let" True (blockedArg (letE (name 91847) (var 91848) betaArg))
  check "T8 delayed beta recognizes a charged lambda under letrec" True (blockedArg (letRecE [(name 91847, var 91847)] betaArg))

  -- =========================================================================
  -- T8-a (P1-3 Layer A): Outer binding whose RHS consumes tail budget self-blocks
  -- =========================================================================
  -- g = \p -> let w b = if p then err1 else b in if p then w e1 else w e2
  -- Even though g itself is small after w expands or before, g's RHS consumed tailBudget,
  -- so Layer A inserts g into blockedIds and g is NOT cloned across call sites.
  let t8aG =
        lamE
          (name 91701)
          ( letE
              (name 91702)
              (lamE (name 91703) (ifE (var 91701) (appE (var 91790) (var 91701)) (var 91703)))
              ( ifE
                  (appE (var 91792) (intLit 1))
                  (appE (var 91702) (appE (var 91791) (intLit 1)))
                  ( ifE
                      (appE (var 91792) (intLit 2))
                      (appE (var 91702) (appE (var 91791) (intLit 2)))
                      (appE (var 91702) (appE (var 91791) (intLit 3)))
                  )
              )
          )
      t8aProg =
        lamE
          (name 91700)
          ( letE
              (name 91704)
              t8aG
              ( ifE
                  (appE (var 91793) (intLit 1))
                  (appE (var 91704) (mkClosedSmallLam 91710))
                  ( ifE
                      (appE (var 91793) (intLit 2))
                      (appE (var 91704) (mkClosedSmallLam 91711))
                      (appE (var 91704) (mkClosedSmallLam 91712))
                  )
              )
          )
      t8aOpt = O.optimizeChecked t8aProg
  -- g's body calls 91791 three times; if g were cloned across its 3 call sites, 91791 calls would jump to 9.
  check
    "T8-a Layer A self-blocking prevents outer g from cloning (3 calls to 91791, not 9)"
    3
    (countSentinelCall 91791 t8aOpt)

  -- =========================================================================
  -- T8-b1 (P1-3 R4 Note 2): projectConstructorsWithBlocked rejects blocked fields
  -- =========================================================================
  let t8bField = lamE (name 91721) (prim T.PAddInt [var 91721, var 91722])
      t8bBox = name 91723
      t8bCase =
        letE
          t8bBox
          (appsE (IR.CCon "Box") [t8bField])
          (caseE (IR.CVar t8bBox) [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just (name 91724)]) (var 91724)])
      t8bArities = M.singleton "Box" (T.Just 1)
      t8bFacts = O.collectConstructorFactsInt True t8bArities IM.empty t8bCase
      ((t8bBlockedRes, _), _) = O.runFresh (O.projectConstructorsWithBlocked (IS.singleton 91722) t8bFacts t8bCase) 94000
      ((t8bUnblockedRes, _), end0) = O.runFresh (O.projectConstructorsWithBlocked IS.empty t8bFacts t8bCase) 94000
      ((t8bUnrelated, kept), end1) = O.runFresh (O.projectConstructorsWithBlocked (IS.singleton 91888) t8bFacts t8bCase) 94000
      ((t8bBinder, _), end2) = O.runFresh (O.projectConstructorsWithBlocked (IS.singleton 91721) t8bFacts t8bCase) 94000
      ((t8bSubject, _), end3) = O.runFresh (O.projectConstructorsWithBlocked (IS.singleton 91723) t8bFacts t8bCase) 94000
      hasCase e = case e of
        IR.CCase _ _ _ _ -> True
        IR.CLet _ _ r b -> hasCase r || hasCase b
        IR.CLam _ _ b -> hasCase b
        IR.CApp f a -> hasCase f || hasCase a
        _ -> False
  check "T8-b1 projectConstructorsWithBlocked rejects projecting field containing blocked id" True (hasCase t8bBlockedRes)
  check "T8-b1 unblocked projection positive control eliminates case" False (hasCase t8bUnblockedRes)
  check "T8-b1 unrelated blocks preserve projection" True (X.equalErased t8bUnblockedRes t8bUnrelated)
  check "T8-b1 unrelated blocks preserve fresh IDs" True (end1 == end0 && end1 > 94000)
  check "T8-b1 projection cannot extend unrelated blocks" True (IS.toList kept == [91888])
  check "T8-b1 blocked bound name rejects copy without allocating" True (end2 == 94000 && hasCase t8bBinder)
  check "T8-b1 blocked subject forbids projecting even an unblocked field" True (end3 == 94000 && hasCase t8bSubject)

  -- =========================================================================
  -- T8-b2 (P1-3 R4 Note 2): Reachable clone (substituteUsedWithBlocked) propagates
  -- alpha-renamed p -> p' & x -> x' into blockedIds, blocking subsequent beta isSmall
  -- =========================================================================
  let t8b2P = name 91730
      t8b2X = name 91731
      t8b2Lam = lamE t8b2P (letE t8b2X (appE (var 91735) (var 91730)) (prim T.PAddInt [var 91730, var 91731]))
      t8b2Blocked0 = IS.fromList [91730, 91731]
      t8b2Target = name 91732
      t8b2CallSite = O.indexUses (appE (IR.CVar t8b2Target) (mkClosedSmallLam 91736))
      ((t8b2SubTree, t8b2Blk1), t8b2Seed1) =
        O.runFresh (O.substituteUsedWithBlocked t8b2Blocked0 t8b2Target t8b2Lam t8b2CallSite) 95000
      -- Apply beta reduction (`rewriteApplicationFor True`), producing CLet p' nonAtomicSmallArg body
      t8b2Beta = case O.useChildren t8b2SubTree of
        O.UseApp fn arg -> O.rewriteApplicationFor True t8b2SubTree fn arg
        _ -> t8b2SubTree
      t8b2FreshPId = case O.useTerm t8b2Beta of
        IR.CLet p' _ _ _ -> O.nameId p'
        _ -> -1
      -- Run post-beta checked pass with t8b2Blk1 and zero tailBudget: p' MUST NOT expand non-atom small lambda!
      (t8b2PostBeta, _, _) = O.passCheckedAt (O.TailState 0 t8b2Blk1 IM.empty) (O.useTerm t8b2Beta) t8b2Seed1
  check "T8-b2 alpha-renamed p' is distinct fresh ID" True (t8b2FreshPId >= 95000 && t8b2FreshPId /= 91730)
  check "T8-b2 copyIntBlockedAt propagated fresh p' into blockedIds" True (IS.member t8b2FreshPId t8b2Blk1)
  check
    "T8-b2 copyIntBlockedAt propagated fresh x' into blockedIds (size increased by 2)"
    (IS.size t8b2Blocked0 + 2)
    (IS.size t8b2Blk1)
  check
    "T8-b2 subsequent beta CLet p' nonAtomicSmallArg stays unexpanded by isSmall"
    True
    (hasLetNamed t8b2FreshPId (O.useTerm t8b2PostBeta))

  -- =========================================================================
  -- T9 (R4 P1-3 Addendum): exposeWorkerAlias guard in specializeHigherOrderWithBlocked
  -- =========================================================================
  -- let worker = \cap a -> cap + a
  --     f = worker captured
  -- in if flag then f 1 else f 2
  let t9Worker = name 91800
      t9Cap = name 91801
      t9F = name 91802
      t9Flag = name 91803
      t9Prog =
        letE
          t9Worker
          (lamE (name 91804) (lamE (name 91805) (prim T.PAddInt [var 91804, var 91805])))
          ( letE
              t9F
              (appE (IR.CVar t9Worker) (IR.CVar t9Cap))
              (ifE (IR.CVar t9Flag) (appE (IR.CVar t9F) (intLit 1)) (appE (IR.CVar t9F) (intLit 2)))
          )
      ((t9Unblocked, _), _) = O.runFresh (O.specializeHigherOrderWithBlocked IS.empty t9Prog) 96000
      ((t9BlockedF, blk9F), _) = O.runFresh (O.specializeHigherOrderWithBlocked (IS.singleton 91802) t9Prog) 96000
      ((t9BlockedCap, _), _) = O.runFresh (O.specializeHigherOrderWithBlocked (IS.singleton 91801) t9Prog) 96000
      -- Also verify blocked `f` survives post-spec iterations (tailRounds=0, blockedIds=blk9F)
      ((t9PostSpec, _, _, _), _) =
        O.runFresh (O.stableDeclarationIterationsCachedWithTail O.indexedSpineUseClass M.empty 4 0 blk9F IM.empty t9BlockedF) 97000
  check "T9 positive control: unblocked exposeWorkerAlias eliminates CLet f" False (hasLetNamed 91802 t9Unblocked)
  check "T9 blocked f in blockedIds prevents exposeWorkerAlias duplication" True (hasLetNamed 91802 t9BlockedF)
  check "T9 blocked captured var in value prevents exposeWorkerAlias duplication" True (hasLetNamed 91802 t9BlockedCap)
  check "T9 blocked f remains intact across post-spec iterations" True (hasLetNamed 91802 t9PostSpec)

  -- =========================================================================
  -- T10 (5B-3 audit): Capture-avoiding substituteAtomUsed/Core, O(1)-stack CLet spine & blocked parity
  -- =========================================================================
  let t10X = name 91900
      t10Y = name 91901
      t10Z = name 91902
      t10S = name 91903
      t10J = name 91904
      t10Cap term = O.substituteAtomUsed t10X (IR.CVar t10Y) (O.indexUses term)
      t10CapCore term = O.substituteAtomCore t10X (IR.CVar t10Y) term
      t10IsNothing res = case res of
        T.Nothing -> True
        T.Just _ -> False
      t10IsJust res = not (t10IsNothing res)
      t10CheckBoth label expectJust term = do
        check ("T10 UseTree " ++ label) expectJust (t10IsJust (t10Cap term))
        check ("T10 CoreExpr " ++ label) expectJust (t10IsJust (t10CapCore term))
  t10CheckBoth "UseAbs capture refused" False (lamE t10Y (IR.CVar t10X))
  t10CheckBoth "UseLet capture refused" False (letE t10Y (intLit 1) (prim T.PAddInt [IR.CVar t10X, IR.CVar t10Y]))
  t10CheckBoth "UseRec capture refused" False (letRecE [(t10Y, IR.CVar t10Y)] (prim T.PAddInt [IR.CVar t10X, IR.CVar t10Y]))
  t10CheckBoth "UseCase field capture refused" False (caseE (IR.CVar t10S) [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just t10Y]) (prim T.PAddInt [IR.CVar t10X, IR.CVar t10Y])])
  t10CheckBoth "UseCase subject binder capture refused" False (IR.CCase (IR.CVar t10S) (T.Just t10Y) IR.RepPtr [IR.CoreAlt (T.XConstructorPattern "Box" [T.Nothing]) (prim T.PAddInt [IR.CVar t10X, IR.CVar t10Y])])
  t10CheckBoth "UseCase subject binder non-capture when pattern shadows target" True (IR.CCase (IR.CVar t10S) (T.Just t10Y) IR.RepPtr [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just t10X]) (prim T.PAddInt [IR.CVar t10X, IR.CVar t10Y])])
  t10CheckBoth "UseJoin param capture refused" False (IR.CJoin IR.JoinPure t10J [(IR.RepPtr, t10Y)] (prim T.PAddInt [IR.CVar t10X, IR.CVar t10Y]) (IR.CJump t10J [intLit 1]))
  t10CheckBoth "UseJoin label capture refused" False (IR.CJoin IR.JoinPure t10Y [(IR.RepPtr, t10Z)] (intLit 1) (IR.CVar t10X))
  t10CheckBoth "UseJoinRec param capture refused" False (IR.CJoinRec IR.JoinPure [(t10J, [(IR.RepPtr, t10Y)], prim T.PAddInt [IR.CVar t10X, IR.CVar t10Y])] (IR.CJump t10J [intLit 1]))
  t10CheckBoth "UseJoinRec label capture refused" False (IR.CJoinRec IR.JoinPure [(t10Y, [(IR.RepPtr, t10Z)], intLit 1)] (IR.CVar t10X))
  t10CheckBoth "positive control non-capturing UseAbs substitutes" True (lamE t10Z (IR.CVar t10X))
  let (t10BetaKept, _) = O.rewriteApplicationWithBlocked IS.empty True (O.indexUses (appE (lamE t10X (lamE t10Y (IR.CVar t10X))) (IR.CVar t10Y))) (O.indexUses (lamE t10X (lamE t10Y (IR.CVar t10X)))) (O.indexUses (IR.CVar t10Y))
  check "T10 rewriteApplicationWithBlocked preserves let on capture" True (hasLetNamed 91900 (O.useTerm t10BetaKept))
  let t10BlkSt = O.TailState 0 (IS.singleton 91900) IM.empty
      (_, t10CheckedAppSt) =
        O.rewriteCheckedApplication
          t10BlkSt
          t10BlkSt
          (O.indexUses (lamE t10X (prim T.PAddInt [IR.CVar t10X, intLit 1])))
          (O.indexUses (IR.CVar t10Y))
  check "T10 rewriteCheckedApplication propagates blocked to target var" True (IS.member 91901 (O.tailBlocked t10CheckedAppSt))
  let t10W = name 91905
      t10QueuedBlockedProg =
        letE t10Z (lamE t10W (lamE t10X (prim T.PAddInt [IR.CVar t10W, IR.CVar t10X]))) (appE (appE (IR.CVar t10Z) (intLit 0)) (IR.CVar t10Y))
      (t10SpineSt, _) = O.runFresh (O.passSpineCheckedWith (O.TailState 0 (IS.singleton 91900) IM.empty) t10QueuedBlockedProg) 98500
      (_, t10MatTreeSt) = O.materializeSpineWithState t10SpineSt
      (_, t10MatTermSt) = O.materializeSpineTermWithState t10SpineSt
  check "T10 materializeSpineWithState propagates blocked across nested queued beta" True (IS.member 91901 (O.tailBlocked t10MatTreeSt))
  check "T10 materializeSpineTermWithState propagates blocked across nested queued beta" True (IS.member 91901 (O.tailBlocked t10MatTermSt))
  let t10Deep = foldl (\acc i -> letE (name i) (intLit 0) acc) (IR.CVar t10X) [100000 .. 134999]
      t10DeepUse =
        foldl
          (\acc i -> let next = O.useLetRep (name i) IR.RepPtr (O.indexUses (intLit 0)) acc in seq (O.countIndex next) next)
          (O.indexUses (IR.CVar t10X))
          [100000 .. 134999]
      t10DeepRes = O.substituteAtomUsed t10X (IR.CVar t10Y) t10DeepUse
      t10DeepCoreRes = t10CapCore t10Deep
      t10DeepLeaf (IR.CLet _ _ _ body) = t10DeepLeaf body
      t10DeepLeaf e = e
  check "T10 35000-deep CLet spine substitutes cleanly and forces countIndex" True $ case t10DeepRes of
    T.Just tr ->
      O.useCount t10Y tr == 1
        && O.useCount t10X tr == 0
        && case t10DeepLeaf (O.useTerm tr) of
          IR.CVar n -> O.nameId n == 91901
          _ -> False
    T.Nothing -> False
  check "T10 35000-deep CLet spine CoreExpr substitutes cleanly" True $ case t10DeepCoreRes of
    T.Just e -> case t10DeepLeaf e of
      IR.CVar n -> O.nameId n == 91901
      _ -> False
    T.Nothing -> False

  -- =========================================================================
  -- T10b (PR #505 R2 Astra Max audit):
  --   P1 #1 moveSingleUseWithBlocked (direct + queued + mixed-binding guard),
  --   P1 #2 constructor field simultaneous scoping & binder uniqueness (UseTree + CoreExpr),
  --   P1 #4 dead-arg first-error parity (UseTree + CoreExpr),
  --   P2 disjoint-subtree & raw-vs-checked contraction scope.
  -- =========================================================================
  let collectBinderIds :: IR.CoreExpr -> [H.Int]
      collectBinderIds expr = case expr of
        IR.CLam b _ body -> O.nameId b : collectBinderIds body
        IR.CApp f a -> collectBinderIds f ++ collectBinderIds a
        IR.CLet b _ rhs body -> O.nameId b : collectBinderIds rhs ++ collectBinderIds body
        IR.CLetRec ds body -> concatMap (\(b, _, r) -> O.nameId b : collectBinderIds r) ds ++ collectBinderIds body
        IR.CCase s mb _ alts ->
          collectBinderIds s
            ++ (case mb of T.Nothing -> []; T.Just m -> [O.nameId m])
            ++ concatMap (\(IR.CoreAlt pat b) -> map O.nameId (X.patternNames pat) ++ collectBinderIds b) alts
        IR.CJoin _ j ps rhs body ->
          O.nameId j : map (O.nameId . snd) ps ++ collectBinderIds rhs ++ collectBinderIds body
        IR.CJoinRec _ defs body ->
          concatMap (\(j, ps, r) -> O.nameId j : map (O.nameId . snd) ps ++ collectBinderIds r) defs ++ collectBinderIds body
        IR.CJump _ args -> concatMap collectBinderIds args
        _ -> []
      hasDuplicateBinders :: IR.CoreExpr -> Bool
      hasDuplicateBinders expr =
        let bs = collectBinderIds expr
         in length bs /= Set.size (Set.fromList bs)
      freeVarIdSet :: IR.CoreExpr -> Set.Set H.Int
      freeVarIdSet expr = case expr of
        IR.CVar n -> Set.singleton (O.nameId n)
        IR.CLam b _ body -> Set.delete (O.nameId b) (freeVarIdSet body)
        IR.CApp f a -> Set.union (freeVarIdSet f) (freeVarIdSet a)
        IR.CLet b _ rhs body -> Set.union (freeVarIdSet rhs) (Set.delete (O.nameId b) (freeVarIdSet body))
        IR.CLetRec ds body ->
          let bound = Set.fromList (map (\(b, _, _) -> O.nameId b) ds)
           in Set.difference (Set.unions (freeVarIdSet body : map (\(_, _, r) -> freeVarIdSet r) ds)) bound
        IR.CCase s mb _ alts ->
          let mbDel = case mb of T.Nothing -> id; T.Just m -> Set.delete (O.nameId m)
              altFree (IR.CoreAlt pat b) = Set.difference (freeVarIdSet b) (Set.fromList (map O.nameId (X.patternNames pat)))
           in Set.union (freeVarIdSet s) (mbDel (Set.unions (map altFree alts)))
        IR.CJoin _ j ps rhs body ->
          Set.union
            (Set.difference (freeVarIdSet rhs) (Set.fromList (map (O.nameId . snd) ps)))
            (Set.delete (O.nameId j) (freeVarIdSet body))
        IR.CJoinRec _ defs body ->
          let jBound = Set.fromList (map (\(j, _, _) -> O.nameId j) defs)
              defFree (_, ps, r) = Set.difference (freeVarIdSet r) (Set.fromList (map (O.nameId . snd) ps))
           in Set.difference (Set.unions (freeVarIdSet body : map defFree defs)) jBound
        IR.CJump j args -> Set.unions (Set.singleton (O.nameId j) : map freeVarIdSet args)
        _ -> Set.empty
      containsCase :: IR.CoreExpr -> Bool
      containsCase expr = case expr of
        IR.CCase _ _ _ _ -> True
        IR.CLam _ _ b -> containsCase b
        IR.CApp f a -> containsCase f || containsCase a
        IR.CLet _ _ r b -> containsCase r || containsCase b
        IR.CLetRec ds b -> any (\(_, _, r) -> containsCase r) ds || containsCase b
        IR.CJoin _ _ _ r b -> containsCase r || containsCase b
        IR.CJoinRec _ ds b -> any (\(_, _, r) -> containsCase r) ds || containsCase b
        IR.CJump _ args -> any containsCase args
        _ -> False
  -- P1 #1: moveSingleUseWithBlocked direct & queued paths preserve blocked y and keep outer let y shared.
  let msuY = name 91910
      msuZ = name 91911
      msuB = name 91912
      msuX = name 91913
      msuG = name 91914
      msuQ = name 91915
      msuW = name 91916
      msuM = name 91917
      msuInnerDirect =
        letE msuB (appsE (IR.CCon "Pair") [IR.CVar msuY, appE (IR.CVar msuG) (intLit 0)]) $
          caseE (IR.CVar msuB)
            [IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just msuX, T.Nothing]) (appsE (IR.CCon "Pair") [IR.CVar msuX, IR.CVar msuX])]
      msuDirectWrapped = letE msuY (lamE msuZ (IR.CVar msuZ)) msuInnerDirect
      -- Queued path (`legacy == False`, `not (IM.null replacements)`):
      -- inner `let q = 7` queues `RepeatReplacement 7` with `legacy = False`,
      -- forcing `delayCheckedSpineWith` into the queued `moveSingleUseWithBlocked` branch.
      msuQueuedWrapped =
        letE msuY (lamE msuZ (IR.CVar msuZ)) $
          letE msuB (appsE (IR.CCon "Pair") [IR.CVar msuY, appE (IR.CVar msuG) (intLit 0)]) $
            letE msuQ (intLit 7) $
              caseE (IR.CVar msuB)
                [IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just msuX, T.Nothing])
                  (appsE (IR.CCon "Pair") [IR.CVar msuX, appsE (IR.CCon "Pair") [IR.CVar msuX, IR.CVar msuQ]])]
      msuInitSt = O.TailState 0 (IS.singleton 91913) IM.empty
      (msuSpD, _) = O.runFresh (O.passSpineCheckedWith msuInitSt msuInnerDirect) 98600
      (msuTreeD, msuStTreeD) = O.materializeSpineWithState msuSpD
      (msuTermD, msuStTermD) = O.materializeSpineTermWithState msuSpD
      (msuSpDW, _) = O.runFresh (O.passSpineCheckedWith msuInitSt msuDirectWrapped) 98620
      (msuTreeDW, msuStTreeDW) = O.materializeSpineWithState msuSpDW
      (msuTermDW, msuStTermDW) = O.materializeSpineTermWithState msuSpDW
      (msuSpQW, _) = O.runFresh (O.passSpineCheckedWith msuInitSt msuQueuedWrapped) 98640
      (msuTreeQW, msuStTreeQW) = O.materializeSpineWithState msuSpQW
      (msuTermQW, msuStTermQW) = O.materializeSpineTermWithState msuSpQW
      msuMixedCase =
        IR.CCase (IR.CVar msuB) (T.Just msuM) IR.RepPtr
          [IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just msuX, T.Nothing]) (appsE (IR.CCon "Pair") [IR.CVar msuM, IR.CVar msuX])]
      msuMixedRes =
        O.moveSingleUseWithBlocked
          (IS.singleton 91917)
          msuB
          (O.indexUses (appsE (IR.CCon "Pair") [IR.CVar msuY, appE (IR.CVar msuG) (intLit 0)]))
          (O.indexUses msuMixedCase)
  check "T10b P1#1 direct moveSingleUse marks y blocked (UseTree)" True (IS.member 91910 (O.tailBlocked msuStTreeD))
  check "T10b P1#1 direct moveSingleUse marks y blocked (CoreExpr)" True (IS.member 91910 (O.tailBlocked msuStTermD))
  check "T10b P1#1 direct moveSingleUse yields Pair y y" True
    (X.equalErased (appsE (IR.CCon "Pair") [IR.CVar msuY, IR.CVar msuY]) (O.useTerm msuTreeD)
      && X.equalErased (O.useTerm msuTreeD) msuTermD)
  check "T10b P1#1 direct outer let y stays shared and blocked (UseTree)" True
    (IS.member 91910 (O.tailBlocked msuStTreeDW) && hasLetNamed 91910 (O.useTerm msuTreeDW) && not (containsCase (O.useTerm msuTreeDW)) && not (hasDuplicateBinders (O.useTerm msuTreeDW)))
  check "T10b P1#1 direct outer let y stays shared and blocked (CoreExpr)" True
    (IS.member 91910 (O.tailBlocked msuStTermDW) && hasLetNamed 91910 msuTermDW && not (containsCase msuTermDW) && not (hasDuplicateBinders msuTermDW))
  check "T10b P1#1 queued outer let y stays shared and blocked (UseTree)" True
    (IS.member 91910 (O.tailBlocked msuStTreeQW) && hasLetNamed 91910 (O.useTerm msuTreeQW) && not (containsCase (O.useTerm msuTreeQW)) && not (hasDuplicateBinders (O.useTerm msuTreeQW)))
  check "T10b P1#1 queued outer let y stays shared and blocked (CoreExpr)" True
    (IS.member 91910 (O.tailBlocked msuStTermQW) && hasLetNamed 91910 msuTermQW && not (containsCase msuTermQW) && not (hasDuplicateBinders msuTermQW))
  check "T10b P1#1 moveSingleUseWithBlocked enforces mixed-binding guard" True
    (case msuMixedRes of T.Nothing -> True; T.Just _ -> False)

  -- P1 #2: constructor field simultaneous scoping, no fallthrough on refusal, and binder uniqueness.
  let scF = name 91920
      scX = name 91921
      scY = name 91922
      -- Shadowing #1: `case f 1 x of Pair x y -> y; _ -> 999` with `f := CCon "Pair"`
      scShadowCase =
        caseE
          (appsE (IR.CVar scF) [intLit 1, IR.CVar scX])
          [ IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just scX, T.Just scY]) (IR.CVar scY),
            IR.CoreAlt (T.XDefaultPattern T.Nothing) (intLit 999)
          ]
      (scSubChecked, _) = O.runFresh (O.substituteUsedFor True scF (IR.CCon "Pair") (O.indexUses scShadowCase)) 98700
      scPairSubj = appsE (IR.CCon "Pair") [intLit 1, IR.CVar scX]
      scPairAlts =
        [ IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just scX, T.Just scY]) (IR.CVar scY),
          IR.CoreAlt (T.XDefaultPattern T.Nothing) (intLit 999)
        ]
      (scCoreShadow, _) = O.contractSubstCoreCase IS.empty scPairSubj T.Nothing IR.RepPtr scPairAlts
      -- Shadowing #2: `case Box x as x of Box y -> y`
      scMbSubj = appE (IR.CCon "Box") (IR.CVar scX)
      scMbAlts = [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just scY]) (IR.CVar scY)]
      scMbTreeAlts = [(T.XConstructorPattern "Box" [T.Just scY], O.indexUses (IR.CVar scY))]
      (scTreeMbShadow, _) = O.contractSubstCase IS.empty (O.indexUses scMbSubj) (T.Just scX) IR.RepPtr scMbTreeAlts
      (scCoreMbShadow, _) = O.contractSubstCoreCase IS.empty scMbSubj (T.Just scX) IR.RepPtr scMbAlts
      -- All-distinct IDs binder uniqueness: `let f = \u -> Box (\k -> k) in case f 0 as w of Box a -> Pair w a`
      buF = name 91930
      buU = name 91931
      buK = name 91932
      buW = name 91933
      buA = name 91934
      buProg =
        letE buF (lamE buU (appE (IR.CCon "Box") (lamE buK (IR.CVar buK)))) $
          IR.CCase (appE (IR.CVar buF) (intLit 0)) (T.Just buW) IR.RepPtr
            [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just buA]) (appsE (IR.CCon "Pair") [IR.CVar buW, IR.CVar buA])]
      (buSpine, _) = O.runFresh (O.passSpineCheckedWith (O.TailState 0 IS.empty IM.empty) buProg) 98750
      (buTree, _) = O.materializeSpineWithState buSpine
      (buTerm, _) = O.materializeSpineTermWithState buSpine
      -- All-distinct IDs default binder + live subject binder on non-atomic subject:
      buD = name 91935
      buDefSubj = appE (IR.CCon "Box") (lamE buK (IR.CVar buK))
      buDefAlts = [IR.CoreAlt (T.XDefaultPattern (T.Just buD)) (appsE (IR.CCon "Pair") [IR.CVar buW, IR.CVar buD])]
      buDefTreeAlts = [(T.XDefaultPattern (T.Just buD), O.indexUses (appsE (IR.CCon "Pair") [IR.CVar buW, IR.CVar buD]))]
      (buDefTree, _) = O.contractSubstCase IS.empty (O.indexUses buDefSubj) (T.Just buW) IR.RepPtr buDefTreeAlts
      (buDefCore, _) = O.contractSubstCoreCase IS.empty buDefSubj (T.Just buW) IR.RepPtr buDefAlts
      -- Positive controls: dead mb contracts cleanly; live mb + atomic field contracts cleanly.
      buDeadMbAlts = [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just buA]) (IR.CVar buA)]
      buDeadMbTreeAlts = [(T.XConstructorPattern "Box" [T.Just buA], O.indexUses (IR.CVar buA))]
      (buDeadMbTree, _) = O.contractSubstCase IS.empty (O.indexUses buDefSubj) (T.Just buW) IR.RepPtr buDeadMbTreeAlts
      (buDeadMbCore, _) = O.contractSubstCoreCase IS.empty buDefSubj (T.Just buW) IR.RepPtr buDeadMbAlts
      buV = name 91936
      buAtomSubj = appE (IR.CCon "Box") (IR.CVar buV)
      buAtomAlts = [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just buA]) (appsE (IR.CCon "Pair") [IR.CVar buW, IR.CVar buA])]
      buAtomTreeAlts = [(T.XConstructorPattern "Box" [T.Just buA], O.indexUses (appsE (IR.CCon "Pair") [IR.CVar buW, IR.CVar buA]))]
      (buAtomTree, _) = O.contractSubstCase IS.empty (O.indexUses buAtomSubj) (T.Just buW) IR.RepPtr buAtomTreeAlts
      (buAtomCore, _) = O.contractSubstCoreCase IS.empty buAtomSubj (T.Just buW) IR.RepPtr buAtomAlts
  check "T10b P1#2 Pair x y shadowing preserves CCase, outer x, and does not fall through (UseTree)" True
    (containsCase (O.useTerm scSubChecked) && freeVarIdSet (O.useTerm scSubChecked) == Set.singleton 91921)
  check "T10b P1#2 Pair x y shadowing preserves CCase, outer x, and does not fall through (CoreExpr)" True
    (containsCase scCoreShadow && freeVarIdSet scCoreShadow == Set.singleton 91921)
  check "T10b P1#2 Box x as x subject capture preserves CCase and outer x (UseTree)" True
    (containsCase (O.useTerm scTreeMbShadow) && freeVarIdSet (O.useTerm scTreeMbShadow) == Set.singleton 91921)
  check "T10b P1#2 Box x as x subject capture preserves CCase and outer x (CoreExpr)" True
    (containsCase scCoreMbShadow && freeVarIdSet scCoreMbShadow == Set.singleton 91921)
  check "T10b P1#2 distinct-ID live mb + non-atomic field keeps CCase, unique binders, closed free vars (UseTree)" True
    (containsCase (O.useTerm buTree) && not (hasDuplicateBinders (O.useTerm buTree)) && Set.null (freeVarIdSet (O.useTerm buTree)))
  check "T10b P1#2 distinct-ID live mb + non-atomic field keeps CCase, unique binders, closed free vars (CoreExpr)" True
    (containsCase buTerm && not (hasDuplicateBinders buTerm) && Set.null (freeVarIdSet buTerm))
  check "T10b P1#2 distinct-ID live mb + live default binder on non-atomic subject keeps CCase & unique binders" True
    (containsCase (O.useTerm buDefTree) && containsCase buDefCore && not (hasDuplicateBinders (O.useTerm buDefTree)) && not (hasDuplicateBinders buDefCore))
  check "T10b P1#2 positive control: dead mb contracts single copy with unique binders" True
    (not (containsCase (O.useTerm buDeadMbTree)) && not (containsCase buDeadMbCore) && not (hasDuplicateBinders (O.useTerm buDeadMbTree)) && not (hasDuplicateBinders buDeadMbCore))
  check "T10b P1#2 positive control: live mb + atomic field contracts cleanly with exact free var v" True
    (not (containsCase (O.useTerm buAtomTree))
      && not (containsCase buAtomCore)
      && not (hasDuplicateBinders (O.useTerm buAtomTree))
      && not (hasDuplicateBinders buAtomCore)
      && freeVarIdSet (O.useTerm buAtomTree) == Set.singleton 91936
      && freeVarIdSet buAtomCore == Set.singleton 91936)

  -- P1 #4: dead-arg first-error order parity between UseTree and CoreExpr.
  do
    let dF = name 91940
        dX = name 91941
        deadLam = O.indexUses (lamE dX (intLit 1))
        liveLam = O.indexUses (lamE dX (IR.CVar dX))
        lateArg = O.UseTree (error "late") M.empty O.UseLeaf
        callTree = O.useApp (O.indexUses (IR.CVar dF)) lateArg
        deadRep = IM.singleton 91940 (O.QueuedReplacements [deadLam])
        liveRep = IM.singleton 91940 (O.QueuedReplacements [liveLam])
        (deadResTree, _, _) = O.materializeSpineTree IS.empty deadRep callTree
        (deadResTerm, _, _) = O.materializeTreeToTerm IS.empty deadRep callTree
    check "T10b P1#4 dead-arg does not force late CoreExpr (UseTree)" True (X.equalErased (intLit 1) (O.useTerm deadResTree))
    check "T10b P1#4 dead-arg does not force late CoreExpr (CoreExpr)" True (X.equalErased (intLit 1) deadResTerm)
    liveTreeErr <- try (evaluate (O.useTerm ((\(t, _, _) -> t) (O.materializeSpineTree IS.empty liveRep callTree)))) :: IO (Either ErrorCall IR.CoreExpr)
    liveTermErr <- try (evaluate ((\(t, _, _) -> t) (O.materializeTreeToTerm IS.empty liveRep callTree))) :: IO (Either ErrorCall IR.CoreExpr)
    check "T10b P1#4 live-arg forces late error (UseTree)" True (either (("late" `isInfixOf`) . displayException) (const False) liveTreeErr)
    check "T10b P1#4 live-arg forces late error (CoreExpr)" True (either (("late" `isInfixOf`) . displayException) (const False) liveTermErr)

  -- P2: disjoint subtree preservation across raw and checked materialization / substitution.
  let p2F = name 91950
      p2Z = name 91951
      p2W = name 91952
      p2BetaRight = appE (lamE p2Z (IR.CVar p2Z)) (intLit 1)
      p2DisjointExpr = appsE (IR.CCon "Pair") [IR.CVar p2F, p2BetaRight]
      p2ExpectedDisjoint = appsE (IR.CCon "Pair") [intLit 7, p2BetaRight]
      p2DisjointTree = O.indexUses p2DisjointExpr
      p2MapRep = M.singleton p2F [O.indexUses (intLit 7)]
      p2IntRep = IM.singleton 91950 [O.indexUses (intLit 7)]
      p2SpineRep = IM.singleton 91950 (O.QueuedReplacements [O.indexUses (intLit 7)])
      p2RawMat = O.useTerm (fst (O.materializeBodyWith False p2MapRep p2DisjointTree))
      p2ChkMat = O.useTerm (fst (O.materializeBodyWith True p2MapRep p2DisjointTree))
      p2IntMat = O.useTerm (fst (O.materializeBodyInt p2IntRep p2DisjointTree))
      (p2SpTree, _, _) = O.materializeSpineTree IS.empty p2SpineRep p2DisjointTree
      (p2SpTerm, _, _) = O.materializeTreeToTerm IS.empty p2SpineRep p2DisjointTree
      (p2SubRaw, _) = O.runFresh (O.substituteUsed p2F (intLit 7) p2DisjointTree) 98800
      (p2SubChk, _) = O.runFresh (O.substituteUsedFor True p2F (intLit 7) p2DisjointTree) 98800
      -- Contrast: rewritten left redex contracts on checked paths, stays uncontracted on raw paths,
      -- while disjoint right beta redex stays untouched on ALL paths.
      p2MixedExpr = appsE (IR.CCon "Pair") [appE (lamE p2W (IR.CVar p2W)) (IR.CVar p2F), p2BetaRight]
      p2MixedRawExpected = appsE (IR.CCon "Pair") [appE (lamE p2W (IR.CVar p2W)) (intLit 7), p2BetaRight]
      p2MixedTree = O.indexUses p2MixedExpr
      p2MixedRawMat = O.useTerm (fst (O.materializeBodyWith False p2MapRep p2MixedTree))
      p2MixedChkMat = O.useTerm (fst (O.materializeBodyWith True p2MapRep p2MixedTree))
      p2MixedIntMat = O.useTerm (fst (O.materializeBodyInt p2IntRep p2MixedTree))
      (p2MixedSpTree, _, _) = O.materializeSpineTree IS.empty p2SpineRep p2MixedTree
      (p2MixedSpTerm, _, _) = O.materializeTreeToTerm IS.empty p2SpineRep p2MixedTree
      (p2MixedSubRaw, _) = O.runFresh (O.substituteUsed p2F (intLit 7) p2MixedTree) 98810
      (p2MixedSubChk, _) = O.runFresh (O.substituteUsedFor True p2F (intLit 7) p2MixedTree) 98810
  check "T10b P2 disjoint right beta preserved by raw materializeBodyWith False" True (X.equalErased p2ExpectedDisjoint p2RawMat)
  check "T10b P2 disjoint right beta preserved by checked materializeBodyWith True" True (X.equalErased p2ExpectedDisjoint p2ChkMat)
  check "T10b P2 disjoint right beta preserved by materializeBodyInt" True (X.equalErased p2ExpectedDisjoint p2IntMat)
  check "T10b P2 disjoint right beta preserved by materializeSpineTree" True (X.equalErased p2ExpectedDisjoint (O.useTerm p2SpTree))
  check "T10b P2 disjoint right beta preserved by materializeTreeToTerm" True (X.equalErased p2ExpectedDisjoint p2SpTerm)
  check "T10b P2 disjoint right beta preserved by raw substituteUsed" True (X.equalErased p2ExpectedDisjoint (O.useTerm p2SubRaw))
  check "T10b P2 disjoint right beta preserved by checked substituteUsedFor True" True (X.equalErased p2ExpectedDisjoint (O.useTerm p2SubChk))
  check "T10b P2 raw paths leave rewritten left beta uncontracted" True
    (X.equalErased p2MixedRawExpected p2MixedRawMat && X.equalErased p2MixedRawExpected (O.useTerm p2MixedSubRaw))
  check "T10b P2 checked paths contract rewritten left beta while preserving disjoint right beta" True
    (X.equalErased p2ExpectedDisjoint p2MixedChkMat
      && X.equalErased p2ExpectedDisjoint p2MixedIntMat
      && X.equalErased p2ExpectedDisjoint (O.useTerm p2MixedSpTree)
      && X.equalErased p2ExpectedDisjoint p2MixedSpTerm
      && X.equalErased p2ExpectedDisjoint (O.useTerm p2MixedSubChk))

  -- =========================================================================
  -- T10c (PR #505 R3/R5 Astra Max closure):
  --   P0 closed distinct-ID queued-materialization count re-entry (CLet 3/4/5 uses,
  --      single-member CLetRec, count 1->0/2/3+, newly blocked y),
  --   P1 #2 constructor selector dead-field argument laziness (2-field & 3-field, UseTree & CoreExpr),
  --   P1 #3a/b unified coreFreeIdsStrict dead-binder laziness, CJump UseTree parity,
  --      and 3-field Core selector left-to-right CApp first-error parity (preserving applicationFree),
  --   P2 #1 rewriteUsedForWithBlocked {unrelated} False never contracts.
  -- =========================================================================
  -- P0: Closed all-distinct-ID inputs through passSpineCheckedWith -> BOTH materializeSpine*WithState
  let checkClosedUnique label initSt prog checkRes = do
        let (sp, _) = O.runFresh (O.passSpineCheckedWith initSt prog) 99000
            (tr, stTr) = O.materializeSpineWithState sp
            (tm, stTm) = O.materializeSpineTermWithState sp
        check (label ++ " UseTree closed (freeVarIdSet == empty)") Set.empty (freeVarIdSet (O.useTerm tr))
        check (label ++ " CoreExpr closed (freeVarIdSet == empty)") Set.empty (freeVarIdSet tm)
        check (label ++ " UseTree unique binders") False (hasDuplicateBinders (O.useTerm tr))
        check (label ++ " CoreExpr unique binders") False (hasDuplicateBinders tm)
        check (label ++ " UseTree/CoreExpr parity") True (X.equalErased (O.useTerm tr) tm)
        checkRes (O.useTerm tr, stTr) (tm, stTm)
      p0Y = name 92500
      p0Z = name 92501
      p0F = name 92502
      p0X = name 92503
      mkIdLam i = lamE (name i) (var i)
      mkUseTuple fName yName extraCount =
        foldl
          (\acc k -> appsE (IR.CCon "Pair") [acc, appE (IR.CVar fName) (mkIdLam (92520 + k))])
          (appE (IR.CVar fName) (IR.CVar yName))
          [1 .. extraCount]
      -- Ordinary CLet with 3, 4, 5 uses of f (f = \x -> Pair x x raises y count 1 -> 2)
      mkP0Let fBody extraCount =
        letE p0Y (lamE p0Z (IR.CVar p0Z)) $
          letE p0F (lamE p0X fBody) $
            mkUseTuple p0F p0Y extraCount
      -- Single-member CLetRec (legacy = False when keep == [])
      mkP0Rec fBody =
        letE p0Y (lamE p0Z (IR.CVar p0Z)) $
          letRecE [(p0F, lamE p0X fBody)] $
            appE (IR.CVar p0F) (IR.CVar p0Y)
      p0Dup2 = appsE (IR.CCon "Pair") [IR.CVar p0X, IR.CVar p0X]
      p0Dup3 = appsE (IR.CCon "Triple") [IR.CVar p0X, IR.CVar p0X, IR.CVar p0X]
      p0Drop0 = intLit 1
  checkClosedUnique "T10c P0 CLet 3-use (1->2)" O.emptyTailState (mkP0Let p0Dup2 2) (\_ _ -> pure ())
  checkClosedUnique "T10c P0 CLet 4-use (1->2)" O.emptyTailState (mkP0Let p0Dup2 3) (\_ _ -> pure ())
  checkClosedUnique "T10c P0 CLet 5-use (1->2)" O.emptyTailState (mkP0Let p0Dup2 4) (\_ _ -> pure ())
  checkClosedUnique "T10c P0 CLet 4-use (1->0 dead)" O.emptyTailState (mkP0Let p0Drop0 3) $ \(tr, _) (tm, _) -> do
    check "T10c P0 CLet 4-use (1->0) drops y (UseTree)" False (hasLetNamed 92500 tr)
    check "T10c P0 CLet 4-use (1->0) drops y (CoreExpr)" False (hasLetNamed 92500 tm)
  checkClosedUnique "T10c P0 CLet 4-use (1->3 multi)" O.emptyTailState (mkP0Let p0Dup3 3) (\_ _ -> pure ())
  checkClosedUnique "T10c P0 single-member CLetRec (1->2)" O.emptyTailState (mkP0Rec p0Dup2) (\_ _ -> pure ())
  checkClosedUnique "T10c P0 single-member CLetRec (1->0)" O.emptyTailState (mkP0Rec p0Drop0) $ \(tr, _) (tm, _) -> do
    check "T10c P0 CLetRec (1->0) yields 1 (UseTree)" True (X.equalErased (intLit 1) tr)
    check "T10c P0 CLetRec (1->0) yields 1 (CoreExpr)" True (X.equalErased (intLit 1) tm)
  checkClosedUnique "T10c P0 single-member CLetRec (1->3)" O.emptyTailState (mkP0Rec p0Dup3) (\_ _ -> pure ())
  -- Newly blocked y during materialization: outer param u is unblocked so f expands,
  -- while inner param x is blocked -> copyIntBlockedMany blocks x' -> beta on `f 0 y`
  -- newly marks y blocked -> re-entry sees blockedSelf and keeps outer `let y` shared
  -- (both when y's count rises 1->2 AND when y's count stays 1->1!).
  let p0U = name 92504
      p0Keep1 = appsE (IR.CCon "Pair") [IR.CVar p0X, intLit 1]
      mkP0BlkRec fBody =
        letE p0Y (lamE p0Z (IR.CVar p0Z)) $
          letRecE [(p0F, lamE p0U (lamE p0X fBody))] $
            appsE (IR.CVar p0F) [intLit 0, IR.CVar p0Y]
      mkP0BlkLet fBody extraCount =
        letE p0Y (lamE p0Z (IR.CVar p0Z)) $
          letE p0F (lamE p0U (lamE p0X fBody)) $
            foldl
              (\acc k -> appsE (IR.CCon "Pair") [acc, appsE (IR.CVar p0F) [intLit 0, mkIdLam (92540 + k)]])
              (appsE (IR.CVar p0F) [intLit 0, IR.CVar p0Y])
              [1 .. extraCount]
  checkClosedUnique "T10c P0 newly blocked y via CLetRec (1->2)" (O.TailState 0 (IS.singleton 92503) IM.empty) (mkP0BlkRec p0Dup2) $ \(tr, stTr) (tm, stTm) -> do
    check "T10c P0 CLetRec (1->2) newly blocked y marked blocked (UseTree)" True (IS.member 92500 (O.tailBlocked stTr))
    check "T10c P0 CLetRec (1->2) newly blocked y marked blocked (CoreExpr)" True (IS.member 92500 (O.tailBlocked stTm))
    check "T10c P0 CLetRec (1->2) newly blocked y keeps outer let y shared (UseTree)" True (hasLetNamed 92500 tr)
    check "T10c P0 CLetRec (1->2) newly blocked y keeps outer let y shared (CoreExpr)" True (hasLetNamed 92500 tm)
  checkClosedUnique "T10c P0 newly blocked y via CLetRec (1->1)" (O.TailState 0 (IS.singleton 92503) IM.empty) (mkP0BlkRec p0Keep1) $ \(tr, stTr) (tm, stTm) -> do
    check "T10c P0 CLetRec (1->1) newly blocked y marked blocked (UseTree)" True (IS.member 92500 (O.tailBlocked stTr))
    check "T10c P0 CLetRec (1->1) newly blocked y marked blocked (CoreExpr)" True (IS.member 92500 (O.tailBlocked stTm))
    check "T10c P0 CLetRec (1->1) newly blocked y keeps outer let y shared (UseTree)" True (hasLetNamed 92500 tr)
    check "T10c P0 CLetRec (1->1) newly blocked y keeps outer let y shared (CoreExpr)" True (hasLetNamed 92500 tm)
  checkClosedUnique "T10c P0 newly blocked y via CLet 4-use (1->2)" (O.TailState 0 (IS.singleton 92503) IM.empty) (mkP0BlkLet p0Dup2 3) $ \(tr, stTr) (tm, stTm) -> do
    check "T10c P0 CLet 4-use newly blocked y marked blocked (UseTree)" True (IS.member 92500 (O.tailBlocked stTr))
    check "T10c P0 CLet 4-use newly blocked y marked blocked (CoreExpr)" True (IS.member 92500 (O.tailBlocked stTm))
    check "T10c P0 CLet 4-use newly blocked y keeps outer let y shared (UseTree)" True (hasLetNamed 92500 tr)
    check "T10c P0 CLet 4-use newly blocked y keeps outer let y shared (CoreExpr)" True (hasLetNamed 92500 tm)

  -- P1 #2: Constructor selector dead-field laziness (2-field & 3-field, UseTree & CoreExpr)
  do
    let dfX = name 92700
        dfY = name 92701
        dfW = name 92702
        dfPairSubj = appsE (IR.CCon "Pair") [intLit 1, error "late"]
        dfPairAlts = [IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just dfX, T.Just dfY]) (IR.CVar dfX)]
        dfPairTreeAlts = [(T.XConstructorPattern "Pair" [T.Just dfX, T.Just dfY], O.indexUses (IR.CVar dfX))]
        (dfPairTree, _) = O.contractSubstCase IS.empty (O.indexUses dfPairSubj) T.Nothing IR.RepPtr dfPairTreeAlts
        (dfPairCore, _) = O.contractSubstCoreCase IS.empty dfPairSubj T.Nothing IR.RepPtr dfPairAlts
        dfTriSubj = appsE (IR.CCon "Triple") [intLit 1, error "late", intLit 3]
        dfTriBody = appsE (IR.CCon "Pair") [IR.CVar dfX, IR.CVar dfW]
        dfTriAlts = [IR.CoreAlt (T.XConstructorPattern "Triple" [T.Just dfX, T.Just dfY, T.Just dfW]) dfTriBody]
        dfTriTreeAlts = [(T.XConstructorPattern "Triple" [T.Just dfX, T.Just dfY, T.Just dfW], O.indexUses dfTriBody)]
        (dfTriTree, _) = O.contractSubstCase IS.empty (O.indexUses dfTriSubj) T.Nothing IR.RepPtr dfTriTreeAlts
        (dfTriCore, _) = O.contractSubstCoreCase IS.empty dfTriSubj T.Nothing IR.RepPtr dfTriAlts
        -- Negative control: dead field ID y STILL blocks capture by a later live field w referencing outer y!
        dfTriCapSubj = appsE (IR.CCon "Triple") [intLit 1, error "late", IR.CVar dfY]
        (dfTriCapTree, _) = O.contractSubstCase IS.empty (O.indexUses dfTriCapSubj) T.Nothing IR.RepPtr dfTriTreeAlts
        (dfTriCapCore, _) = O.contractSubstCoreCase IS.empty dfTriCapSubj T.Nothing IR.RepPtr dfTriAlts
    check "T10c P1#2 2-field dead arg lazy (UseTree)" True (X.equalErased (intLit 1) (O.useTerm dfPairTree))
    check "T10c P1#2 2-field dead arg lazy (CoreExpr)" True (X.equalErased (intLit 1) dfPairCore)
    check "T10c P1#2 3-field dead arg lazy (UseTree)" True (X.equalErased (appsE (IR.CCon "Pair") [intLit 1, intLit 3]) (O.useTerm dfTriTree))
    check "T10c P1#2 3-field dead arg lazy (CoreExpr)" True (X.equalErased (appsE (IR.CCon "Pair") [intLit 1, intLit 3]) dfTriCore)
    check "T10c P1#2 3-field dead field still blocks later capture (UseTree)" True (containsCase (O.useTerm dfTriCapTree))
    check "T10c P1#2 3-field dead field still blocks later capture (CoreExpr)" True (containsCase dfTriCapCore)

  -- P1 #3a & #3b: unified coreFreeIdsStrict dead beta param laziness, CJump UseTree parity,
  -- and 3-field Core selector left-to-right CApp first-error parity (preserving applicationFree).
  do
    let badParam = T.XName (error "id") "x"
        deadBetaLam = lamE badParam (intLit 1)
        deadBetaNestedLam = lamE badParam (lamE (name 92710) (var 92710))
        (dbTree1, _) = O.contractSubstApp IS.empty (O.indexUses deadBetaLam) (O.indexUses (intLit 0))
        (dbCore1, _) = O.contractSubstCoreApp IS.empty deadBetaLam (intLit 0)
        (dbTree2, _) = O.contractSubstApp IS.empty (O.indexUses deadBetaNestedLam) (O.indexUses (intLit 0))
        (dbCore2, _) = O.contractSubstCoreApp IS.empty deadBetaNestedLam (intLit 0)
        cjX = name 92711
        cjJ = name 92712
        cjExpr = IR.CJump cjJ [IR.CVar cjX, error "late"]
        lrK = appsE (IR.CCon "K") [intLit 1, intLit 2, intLit 3]
        lrPat = T.XConstructorPattern "K" [T.Just cjX, T.Nothing, T.Nothing]
        lrBody = appE (error "L") (error "R")
        lrTreeSel = O.selectKnownConstructorWithMbBlocked IS.empty (O.indexUses lrK) T.Nothing [(lrPat, O.indexUses lrBody)]
        lrCoreSel = O.contractSubstCoreCase IS.empty lrK T.Nothing IR.RepPtr [IR.CoreAlt lrPat lrBody]
        expectErrStr label expected thunk = do
          res <- try (evaluate thunk) :: IO (Either ErrorCall Bool)
          case res of
            Left e -> check label expected (takeWhile (/= '\n') (displayException e))
            Right v -> fail (label ++ ": expected error " ++ expected ++ ", got " ++ show v)
    check "T10c P1#3a dead beta bad param ID stays lazy (UseTree)" True (X.equalErased (intLit 1) (O.useTerm dbTree1))
    check "T10c P1#3a dead beta bad param ID stays lazy (CoreExpr)" True (X.equalErased (intLit 1) dbCore1)
    check "T10c P1#3a dead beta nested closed lam bad param ID stays lazy (UseTree)" True (X.equalErased (lamE (name 92710) (var 92710)) (O.useTerm dbTree2))
    check "T10c P1#3a dead beta nested closed lam bad param ID stays lazy (CoreExpr)" True (X.equalErased (lamE (name 92710) (var 92710)) dbCore2)
    expectErrStr "T10c P1#3a CJump UseTree forces late arg" "late"
      (O.usesName cjX (O.indexUses cjExpr))
    expectErrStr "T10c P1#3a CJump coreFreeIdsStrict matches UseTree late error" "late"
      (O.freeIdsHas cjX (O.coreFreeIdsStrict cjExpr))
    expectErrStr "T10c P1#3b 3-field UseTree selector forces L before R" "L"
      (case lrTreeSel of T.Just (t, _) -> O.useCount cjX t == 0; T.Nothing -> False)
    expectErrStr "T10c P1#3b 3-field CoreExpr selector forces L before R" "L"
      (case lrCoreSel of (e, _) -> containsCase e)
    expectErrStr "T10c P1#3b existing applicationFree right-first contract unchanged" "R"
      (IM.null (O.applicationFree IS.empty IM.empty lrBody))

  -- P2 #1: rewriteUsedForWithBlocked {unrelated} False never contracts (matches IS.empty False)
  let p2RawF = name 92720
      p2RawX = name 92721
      p2RawLet = O.indexUses (letE p2RawF (lamE p2RawX (IR.CVar p2RawX)) (appE (IR.CVar p2RawF) (intLit 7)))
      ((p2RawEmpty, _), _) = O.runFresh (O.rewriteUsedForWithBlocked IS.empty False p2RawLet) 99500
      ((p2RawUnrel, _), _) = O.runFresh (O.rewriteUsedForWithBlocked (IS.singleton 99999) False p2RawLet) 99500
      p2RawExpected = appE (lamE (name 99500) (var 99500)) (intLit 7)
  check "T10c P2#1 rewriteUsedForWithBlocked IS.empty False leaves beta uncontracted" True (X.equalErased p2RawExpected (O.useTerm p2RawEmpty))
  check "T10c P2#1 rewriteUsedForWithBlocked {unrelated} False leaves beta uncontracted" True (X.equalErased (O.useTerm p2RawEmpty) (O.useTerm p2RawUnrel))

  -- =========================================================================
  -- T10d (PR #505 R5 unified coreFreeIdsStrict closure):
  --   1. Dead inner binder laziness including closed nested lambdas
  --      (`(λp. λbad. λz. z) 0`, `(λp. λbad. 1) 0`, mid-list `Pair x bad -> x`,
  --      and 3-field `K x _ _` body `CLet bad 0 (error "body")` / `CInt 7`);
  --   2. O(N) time + O(1) C stack on 35k dependent `let z0=0; z1=z0; ...; zn=z(n-1) in zn`
  --      chain (proves zero Θ(n^2) scope flush) and 35k nested single-alt CCase /
  --      single-def CLetRec / single-def CJoinRec to miss leaf under 2 MiB stack.
  -- =========================================================================
  do
    let expectErrStr label expected thunk = do
          res <- try (evaluate thunk) :: IO (Either ErrorCall Bool)
          case res of
            Left e -> check label expected (takeWhile (/= '\n') (displayException e))
            Right v -> fail (label ++ ": expected error " ++ expected ++ ", got " ++ show v)
        t10dX = name 92800
        t10dZ = name 92802
        badBinder = T.XName (error "id") "x"
        badParamP = T.XName (error "p-id") "p"
        innerBadLam = lamE t10dX (lamE badBinder (intLit 1))
        bothBadLam = lamE badParamP (lamE badBinder (intLit 1))
        nestedClosedBadLam = lamE badParamP (lamE badBinder (lamE t10dZ (IR.CVar t10dZ)))
        midListBadCase =
          lamE badParamP $
            caseE (intLit 0) [IR.CoreAlt (T.XConstructorPattern "Pair" [T.Just t10dZ, T.Just badBinder]) (IR.CVar t10dZ)]
        isLam e = case e of IR.CLam _ _ _ -> True; _ -> False
        (ibTree1, _) = O.contractSubstApp IS.empty (O.indexUses innerBadLam) (O.indexUses (intLit 0))
        (ibCore1, _) = O.contractSubstCoreApp IS.empty innerBadLam (intLit 0)
        (ibTree2, _) = O.contractSubstApp IS.empty (O.indexUses bothBadLam) (O.indexUses (intLit 0))
        (ibCore2, _) = O.contractSubstCoreApp IS.empty bothBadLam (intLit 0)
        (ibTree3, _) = O.contractSubstApp IS.empty (O.indexUses nestedClosedBadLam) (O.indexUses (intLit 0))
        (ibCore3, _) = O.contractSubstCoreApp IS.empty nestedClosedBadLam (intLit 0)
        (ibTree4, _) = O.contractSubstApp IS.empty (O.indexUses midListBadCase) (O.indexUses (intLit 0))
        (ibCore4, _) = O.contractSubstCoreApp IS.empty midListBadCase (intLit 0)
        k3Subj = appsE (IR.CCon "K") [intLit 1, intLit 2, intLit 3]
        k3Pat = T.XConstructorPattern "K" [T.Just t10dX, T.Nothing, T.Nothing]
        k3BadErrBody = letE badBinder (intLit 0) (error "body")
        k3BadConstBody = letE badBinder (intLit 0) (intLit 7)
        k3TreeErr = O.selectKnownConstructorWithMbBlocked IS.empty (O.indexUses k3Subj) T.Nothing [(k3Pat, O.indexUses k3BadErrBody)]
        k3CoreErr = O.contractSubstCoreCase IS.empty k3Subj T.Nothing IR.RepPtr [IR.CoreAlt k3Pat k3BadErrBody]
        (k3TreeConst, _) = O.contractSubstCase IS.empty (O.indexUses k3Subj) T.Nothing IR.RepPtr [(k3Pat, O.indexUses k3BadConstBody)]
        (k3CoreConst, _) = O.contractSubstCoreCase IS.empty k3Subj T.Nothing IR.RepPtr [IR.CoreAlt k3Pat k3BadConstBody]
    check "T10d P1#2 (\\p -> \\bad -> 1) 0 returns CLam without forcing bad (UseTree)" True (isLam (O.useTerm ibTree1))
    check "T10d P1#2 (\\p -> \\bad -> 1) 0 returns CLam without forcing bad (CoreExpr)" True (isLam ibCore1)
    check "T10d P1#2 (\\badP -> \\bad -> 1) 0 returns CLam without forcing either (UseTree)" True (isLam (O.useTerm ibTree2))
    check "T10d P1#2 (\\badP -> \\bad -> 1) 0 returns CLam without forcing either (CoreExpr)" True (isLam ibCore2)
    check "T10d P1#2 (\\badP -> \\bad -> \\z -> z) 0 returns CLam without forcing bad/badP (UseTree)" True (isLam (O.useTerm ibTree3))
    check "T10d P1#2 (\\badP -> \\bad -> \\z -> z) 0 returns CLam without forcing bad/badP (CoreExpr)" True (isLam ibCore3)
    check "T10d P1#2 (\\badP -> case 0 of Pair z bad -> z) 0 keeps mid-list bad lazy (UseTree)" True (containsCase (O.useTerm ibTree4))
    check "T10d P1#2 (\\badP -> case 0 of Pair z bad -> z) 0 keeps mid-list bad lazy (CoreExpr)" True (containsCase ibCore4)
    expectErrStr "T10d P1#2 3-field UseTree CLet bad 0 (error body) throws body before id" "body"
      (case k3TreeErr of T.Just (t, _) -> O.useCount t10dX t == 0; T.Nothing -> False)
    expectErrStr "T10d P1#2 3-field CoreExpr CLet bad 0 (error body) throws body before id" "body"
      (case k3CoreErr of (e, _) -> containsCase e)
    check "T10d P1#2 3-field CLet bad 0 7 returns CLet without forcing bad (UseTree)" True (not (containsCase (O.useTerm k3TreeConst)))
    check "T10d P1#2 3-field CLet bad 0 7 returns CLet without forcing bad (CoreExpr)" True (not (containsCase k3CoreConst))
    expectErrStr "T10d P1#2 coreFreeIdsStrict CLet bad 0 (error body) throws body before id" "body"
      (IS.null (O.coreFreeIdsStrict k3BadErrBody))

    -- 35k dependent chain `let z0=0; z1=z0; ...; z35000=z34999 in z35000` (O(N), closed)
    -- and 35k nested single-alt CCase / single-def CLetRec / single-def CJoinRec to miss leaf
    let mkDepChain k acc =
          if k <= (0 :: H.Int)
            then letE (name 140000) (intLit 0) acc
            else
              let rhs = var (140000 + k - 1)
                  step = letE (name (140000 + k)) rhs acc
                  k' = k - 1
               in seq step (seq k' (mkDepChain k' step))
        depChain35k = mkDepChain 35000 (var 175000)
        mk35kCase k acc =
          if k <= (0 :: H.Int)
            then acc
            else
              let step = caseE (intLit 0) [IR.CoreAlt (T.XDefaultPattern T.Nothing) acc]
                  k' = k - 1
               in seq step (seq k' (mk35kCase k' step))
        mk35kRec k acc =
          if k <= (0 :: H.Int)
            then acc
            else
              let step = letRecE [(name (180000 + k), intLit 0)] acc
                  k' = k - 1
               in seq step (seq k' (mk35kRec k' step))
        mk35kJoinRec k acc =
          if k <= (0 :: H.Int)
            then acc
            else
              let step = IR.CJoinRec IR.JoinPure [(name (220000 + k), [], intLit 0)] acc
                  k' = k - 1
               in seq step (seq k' (mk35kJoinRec k' step))
        nested35kCase = mk35kCase 35000 (intLit 1)
        nested35kRec = mk35kRec 35000 (intLit 1)
        nested35kJoinRec = mk35kJoinRec 35000 (intLit 1)
    check "T10d O(N) 35k dependent let chain coreFreeIdsStrict empty" True (IS.null (O.coreFreeIdsStrict depChain35k))
    check "T10d P2 35k single-alt CCase coreFreeIdsStrict empty" True (IS.null (O.coreFreeIdsStrict nested35kCase))
    check "T10d P2 35k single-def CLetRec coreFreeIdsStrict empty" True (IS.null (O.coreFreeIdsStrict nested35kRec))
    check "T10d P2 35k single-def CJoinRec coreFreeIdsStrict empty" True (IS.null (O.coreFreeIdsStrict nested35kJoinRec))

    -- R6 list-spine first-error parity between contractSubstApp (UseTree) and
    -- contractSubstCoreApp (CoreFreeWork) on normal, head-bottom, tail-bottom,
    -- and dual-error inputs for CJoin, XConstructorPattern, CJump, CLetRec, CJoinRec.
    let runDeadBetaTree b =
          let (res, _) = O.contractSubstApp IS.empty (O.indexUses (lamE t10dX b)) (O.indexUses (intLit 0))
           in case O.useTerm res of IR.CApp _ _ -> True; _ -> False
        runDeadBetaCore b =
          let (res, _) = O.contractSubstCoreApp IS.empty (lamE t10dX b) (intLit 0)
           in case res of IR.CApp _ _ -> True; _ -> False
        checkSpineErr label expected b = do
          expectErrStr (label ++ " (UseTree)") expected (runDeadBetaTree b)
          expectErrStr (label ++ " (CoreExpr)") expected (runDeadBetaCore b)
        checkSpineOk label b = do
          check (label ++ " contracts (UseTree)") False (runDeadBetaTree b)
          check (label ++ " contracts (CoreExpr)") False (runDeadBetaCore b)
        spJ = name 92850
        spF = name 92851
        spBadJ = T.XName (error "jid") "j"
    -- 1. CJoin: normal, bad-ID preserved, head-bottom, tail-bottom, dual-error (params before rhs)
    checkSpineOk "T10d R6 CJoin normal" (IR.CJoin IR.JoinPure spJ [(IR.RepPtr, t10dZ)] (IR.CVar t10dZ) (intLit 1))
    checkSpineOk "T10d R6 CJoin bad-ID lazy on const rhs" (IR.CJoin IR.JoinPure spJ [(IR.RepPtr, badBinder)] (intLit 0) (intLit 1))
    checkSpineErr "T10d R6 CJoin params error before rhs" "params" (IR.CJoin IR.JoinPure spJ (error "params") (error "rhs") (intLit 1))
    checkSpineErr "T10d R6 CJoin tail error with bad head ID lazy" "tail" (IR.CJoin IR.JoinPure spJ ((IR.RepPtr, badBinder) : error "tail") (intLit 0) (intLit 1))
    checkSpineErr "T10d R6 CJoin rhs error before param tail" "rhs" (IR.CJoin IR.JoinPure spJ ((IR.RepPtr, badBinder) : error "tail") (error "rhs") (intLit 1))
    -- 2. XConstructorPattern: normal, bad-ID preserved, head-bottom, tail-bottom, dual-error
    checkSpineOk "T10d R6 XConstructorPattern normal" (caseE (intLit 0) [IR.CoreAlt (T.XConstructorPattern "K" [T.Just t10dZ]) (IR.CVar t10dZ)])
    checkSpineOk "T10d R6 XConstructorPattern bad-ID lazy on const body" (caseE (intLit 0) [IR.CoreAlt (T.XConstructorPattern "K" [T.Just badBinder]) (intLit 1)])
    checkSpineErr "T10d R6 XConstructorPattern fields error before body" "fields" (caseE (intLit 0) [IR.CoreAlt (T.XConstructorPattern "K" (error "fields")) (error "body")])
    checkSpineErr "T10d R6 XConstructorPattern fields tail error with bad head ID lazy" "ftail" (caseE (intLit 0) [IR.CoreAlt (T.XConstructorPattern "K" (T.Just badBinder : error "ftail")) (intLit 1)])
    checkSpineErr "T10d R6 XConstructorPattern body error before fields tail" "body" (caseE (intLit 0) [IR.CoreAlt (T.XConstructorPattern "K" (T.Just badBinder : error "ftail")) (error "body")])
    -- 3. CJump: normal, args error before jid, jid error before arg0
    checkSpineOk "T10d R6 CJump normal" (IR.CJoin IR.JoinPure spJ [(IR.RepPtr, t10dZ)] (IR.CVar t10dZ) (IR.CJump spJ [intLit 1]))
    checkSpineErr "T10d R6 CJump args error before jid" "args" (IR.CJump spBadJ (error "args"))
    checkSpineErr "T10d R6 CJump jid error on empty args" "jid" (IR.CJump spBadJ [])
    checkSpineErr "T10d R6 CJump jid error before arg0" "jid" (IR.CJump spBadJ (error "arg0" : error "atail"))
    -- 4. CLetRec: normal, bad-ID preserved, defs error before body, row0 error, body error before rhs0/tail, rhs0 before tail
    checkSpineOk "T10d R6 CLetRec normal" (letRecE [(spF, intLit 1)] (IR.CVar spF))
    checkSpineOk "T10d R6 CLetRec bad-ID lazy on closed" (letRecE [(badBinder, intLit 1)] (intLit 0))
    checkSpineErr "T10d R6 CLetRec defs error before body" "defs" (IR.CLetRec (error "defs") (error "body"))
    checkSpineErr "T10d R6 CLetRec empty defs forces body" "body" (IR.CLetRec [] (error "body"))
    checkSpineErr "T10d R6 CLetRec row0 error on const body" "row0" (IR.CLetRec (error "row0" : error "dtail") (intLit 0))
    checkSpineErr "T10d R7 rec row vs body" "row0" (IR.CLetRec [error "row0"] (error "body"))
    checkSpineErr "T10d R6 CLetRec body error before rhs0 and tail" "body" (IR.CLetRec ((spF, IR.RepPtr, error "rhs0") : error "dtail") (error "body"))
    checkSpineErr "T10d R6 CLetRec rhs0 error before tail" "rhs0" (IR.CLetRec ((spF, IR.RepPtr, error "rhs0") : error "dtail") (intLit 0))
    checkSpineErr "T10d R6 CLetRec tail error after const row0" "dtail" (IR.CLetRec ((badBinder, IR.RepPtr, intLit 1) : error "dtail") (intLit 0))
    -- 5. CJoinRec: normal, bad-ID preserved, defs error before body, row0 error, body before ps0/rhs0, ps0 before rhs0, ptail before dtail
    checkSpineOk "T10d R6 CJoinRec normal" (IR.CJoinRec IR.JoinPure [(spJ, [(IR.RepPtr, t10dZ)], IR.CVar t10dZ)] (IR.CJump spJ [intLit 1]))
    checkSpineOk "T10d R6 CJoinRec bad-ID lazy on closed" (IR.CJoinRec IR.JoinPure [(badBinder, [(IR.RepPtr, badParamP)], intLit 1)] (intLit 0))
    checkSpineErr "T10d R6 CJoinRec defs error before body" "jdefs" (IR.CJoinRec IR.JoinPure (error "jdefs") (error "body"))
    checkSpineErr "T10d R6 CJoinRec empty defs forces body" "body" (IR.CJoinRec IR.JoinPure [] (error "body"))
    checkSpineErr "T10d R6 CJoinRec row0 error on const body" "jrow0" (IR.CJoinRec IR.JoinPure (error "jrow0" : error "jtail") (intLit 0))
    checkSpineErr "T10d R7 join row vs body" "jrow0" (IR.CJoinRec IR.JoinPure [error "jrow0"] (error "body"))
    checkSpineErr "T10d R6 CJoinRec body error before ps0 and rhs0" "body" (IR.CJoinRec IR.JoinPure ((spJ, error "ps0", error "rhs0") : error "jtail") (error "body"))
    checkSpineErr "T10d R6 CJoinRec ps0 error before rhs0 and tail" "ps0" (IR.CJoinRec IR.JoinPure ((spJ, error "ps0", error "rhs0") : error "jtail") (intLit 0))
    checkSpineErr "T10d R6 CJoinRec ptail error with bad param head lazy" "ptail" (IR.CJoinRec IR.JoinPure ((spJ, (IR.RepPtr, badBinder) : error "ptail", intLit 1) : error "jtail") (intLit 0))
    checkSpineErr "T10d R6 CJoinRec tail error after const row0" "jtail" (IR.CJoinRec IR.JoinPure ((badBinder, [(IR.RepPtr, badParamP)], intLit 1) : error "jtail") (intLit 0))

sparseDemandChecks :: IO ()
sparseDemandChecks = do
  let box = appE (IR.CCon "Box")
      high = name (maxBound - 2)
  check "checked copy may consume the last available name" True $
    case O.optimizeChecked (lamE high (box (IR.CVar high))) of
      IR.CLam n IR.RepPtr body -> O.nameId n == 0 && O.sameStableInput body (box (IR.CVar n))
      _ -> False
  let partial = appE (lamE (name 2) (error "L")) (error "R")
  first <- try (evaluate (O.scanDeclarations (\n _ -> n + 1) (0 :: H.Int) partial))
    :: IO (Either ErrorCall H.Int)
  check "declaration scan finishes function before argument" "L"
    (either (takeWhile (/= '\n') . displayException) (const "no error") first)
  let bad = name (error "unused worker identity")
      worker = lamE (name 3) (intLit 1)
      scoped body = letE bad worker body
  forM_ [intLit 0, letE (name 4) (intLit 1) (intLit 0)] $ \body -> do
    let (result, end) = O.runFresh (O.scopeSharedCalls True IM.empty (scoped body)) 500
    check "unused scope entry leaves the binder ID lazy" True $
      case result of
        IR.CLet _ IR.RepPtr rhs b -> end == 500 && O.sameStableInput worker rhs && O.sameStableInput body b
        _ -> False

constructorArityChecks :: IO ()
constructorArityChecks = do
  let box fields = IR.CoreAlt (T.XConstructorPattern "Box" fields)
      leaf = intLit 0
      one = box [T.Nothing]
      other = IR.CoreAlt (T.XConstructorPattern "Empty" []) leaf
      fallback = IR.CoreAlt (T.XDefaultPattern T.Nothing) leaf
      -- Literal patterns have already lowered to a comparison in Core.
      literal = prim T.PIfThenElse [prim T.PEqInt [var 2, leaf], intLit 1, leaf]
      same = caseE (var 1) [one (caseE (var 3) [one literal, fallback]), other]
      clash = caseE (var 4) [box [] same]
      value T.Nothing = Nothing
      value (T.Just k) = Just k
      rows table = [(H.unpack c, value k) | (c, k) <- M.toAscList table]
      compareArities label expected term = do
        check (label ++ " public") expected (rows (O.constructorArities term))
        check (label ++ " owned") expected (rows (O.ownedConstructorArities term))
      partial = box (error "names") leaf
  compareArities "repeated arity" [("Box", Just 1), ("Empty", Just 0)] same
  compareArities "conflict stays unknown" [("Box", Nothing), ("Empty", Just 0)] clash
  check "public arity map size leaves duplicate fields lazy" 1 $
    M.size (O.constructorArities (caseE (var 1) [partial, partial]))

-- Only inspect the parent after visiting its children.
sparseOrderChecks :: IO ()
sparseOrderChecks = do
  let firstError label expected value = do
        result <- try (evaluate value) :: IO (Either ErrorCall H.Int)
        check label expected (either (takeWhile (/= '\n') . displayException) show result)
      x = name 7
      leaf = intLit 0
      arities = M.singleton "Box" (T.Just 1)
      liftPass = O.LiftFields True arities
      bad = IR.CCon (error "ctor")
      bind rhs = letE x rhs
      group rhs = letRecE [(x,rhs)]
      env = O.ProjectionEnv IS.empty (IM.singleton 1 (O.CallableFields "Box" [T.Just (var 18)]))
      chosen = caseE (var 1) [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just x]) (IR.CVar x)]
      noncase = bind (intLit 1) leaf
      miss = O.Project (error "env")
      partialCase = caseE (error "subject") [IR.CoreAlt (error "pattern") leaf]
      outer (O.Fresh _) = 1 :: H.Int
  forM_ [0,128] $ \depth -> do
    let term = iterate (\f -> appE f leaf) partialCase !! depth
    firstError ("arity subject before pattern at depth " ++ show depth) "subject"
      (M.size (O.constructorArities term))
  check "constructing a declaration round leaves the RHS lazy" 1 $
    outer (O.stableDeclarationIterationsCachedWithTail O.indexedSpineUseClass M.empty 1 0
      IS.empty IM.empty (bind (error "rhs") leaf))
  firstError "constructing a lift checks the constructor" "ctor"
    (outer (O.liftConstructorValue arities bad))
  let partialBox = appE (IR.CCon "Box") (error "field")
  check "constructing an unchecked lift leaves fields lazy" 1 $
    outer (O.liftConstructorValue arities partialBox)
  firstError "constructing a checked lift checks for closed fields" "field"
    (outer (O.liftConstructorValueFor True arities partialBox))
  forM_ [0,1,128] $ \fuel -> do
    let label s = s ++ " at fuel " ++ show fuel
        walk pass t = O.directWalk fuel pass t 500
        end pass t = O.changeSeed 500 (walk pass t)
    forM_ [("let",bind),("letrec",group)] $ \(kind,decl) -> do
      firstError (label (kind ++ " checks bare constructor")) "ctor" $
        end liftPass (decl bad leaf)
      firstError (label (kind ++ " visits body before checking constructor")) "body" $
        end liftPass (decl (appE bad leaf) (error "body"))
      check (label (kind ++ " atomic fields need no replacement")) True $
        case walk liftPass (decl (appE (IR.CCon "Box") leaf) leaf) of
          O.NoChange -> True
          _ -> False
    check (label "non-case leaves projection environment lazy") True $
      case walk miss noncase of O.NoChange -> True; _ -> False
    firstError (label "subject before projection environment") "subject"
      (end miss (caseE (error "subject") []))
    firstError (label "alternatives before projection environment") "arm"
      (end miss (caseE leaf [IR.CoreAlt (T.XDefaultPattern T.Nothing) (error "arm")]))
  let underLams = foldr (\i -> lamE (name i)) noncase [100..227]
  check "public projector crosses the stack boundary without a case" True $
    case O.projectChanges (error "env") underLams 500 of O.NoProjection -> True; _ -> False
  check "zero-name projection leaves the supply lazy" True $
    case O.projectCase env chosen (error "prior") (error "seed") of
      O.Projected _ _ -> True
      _ -> False

-- Compare the checked partition with both the full projector and an
-- independent spelling of the surviving binders. The first case below
-- becomes eligible only after projecting its subject.
sparseOptimizeChecks :: IO ()
sparseOptimizeChecks = do
  constructorArityChecks
  sparseDemandChecks
  sparseOrderChecks
  let arities = M.fromList H.v_compareString [("Box", T.Just 1), ("Pack", T.Just 2)]
      box x = appE (IR.CCon "Box") x
      slot n = IR.CoreAlt (T.XConstructorPattern "Box" [T.Just (name n)]) (var n)
      fallback = IR.CoreAlt (T.XDefaultPattern T.Nothing)
      select x n = caseE x [slot n]
      exposed = caseE (var 4)
        [IR.CoreAlt (T.XConstructorPattern "Pack" [T.Just (name 30), T.Nothing]) (var 30)]
      branch = caseE exposed [slot 31, fallback (select (var 1) 32)]
      -- Binding 3 uses a later member of its own group. Its second
      -- field makes 4 callable-only, and its first field exposes 1.
      group rhs tailTerm = letE (name 1) (box (intLit 6)) $
        letRecE [(name 3,rhs),(name 4,IR.mkApp (IR.CCon "Pack") [var 1,appE (var 80) (var 3)])] $
        letE (name 5) (caseE (var 1) [fallback (var 3)]) $
        letE (name 6) (lamE (name 33) (select (var 33) 34)) $
        letE (name 7) (select (var 6) 35) tailTerm
      term = group branch (select (var 1) 36)
      copied i = let n = T.XName i "native" in letE n (intLit 6) (IR.CVar n)
      expected = group (copied 501) (copied 502)
      compareWalk label input output end marked = do
        let O.ProjectionFacts facts candidates = O.projectionFacts True True True arities IM.empty input
            pass = O.ProjectSpine (O.ProjectionEnv IS.empty facts) candidates
            (actual, after) = O.runFresh (O.sparseFresh pass input) 500
            (full, fullEnd) = O.runFresh (O.projectConstructorsInt facts input) 500
        check (label ++ " marks only positive direct RHSs") marked (IS.toAscList candidates)
        check (label ++ " preserves discarded arm and tail supply") (end,end) (after,fullEnd)
        check (label ++ " inner before outer and exact identities") True
          (O.sameStableInput actual full && O.sameStableInput actual output)
  compareWalk "recursive group" term expected 503 [3]
  let factory x = appE (var 81) (lamE (name 82)
        (foldr (\i -> letE (name i) (intLit i)) x [100..120]))
      O.ProjectionFacts snapshot _ = O.projectionFacts True True True arities IM.empty term
  compareWalk "factory" (factory term) (factory expected) 503 [3]
  -- Exercise the original open-module API, including arbitrary row metadata
  -- and the prior projection that projectCase must leave lazy on a hit.
  let env = O.ProjectionEnv IS.empty snapshot
      chosen = select (var 1) 42
      hit p = case p of
        O.Projected value 501 -> O.sameStableInput value (copied 500)
        _ -> False
  check "public projection miss" True $
    case O.projectChanges env (intLit 0) 500 of O.NoProjection -> True; _ -> False
  check "public projection miss leaves the fresh supply lazy" True $
    case O.projectChanges env (intLit 0) (error "seed") of O.NoProjection -> True; _ -> False
  forM_ [0,1,128] $ \fuel ->
    check "projection miss across app and join keeps the supply lazy" True $
      case O.directWalk fuel (O.Project env)
             (appE (intLit 1) (IR.CJoin IR.JoinPure (name 43) [] (intLit 2) (intLit 0))) (error "seed") of
        O.NoChange -> True
        _ -> False
  check "public projection hit" True (hit (O.projectChanges env chosen 500))
  check "public case ignores superseded result" True
    (hit (O.projectCase env chosen (error "discarded projection") 500))
  check "public case keeps the previous lazy result on a miss" True $
    case O.projectCase env (intLit 0) (O.Projected (error "unused payload") 499) 500 of
      O.Projected _ 499 -> True
      _ -> False
  check "public generic binding rows" True $
    case O.projectBindingsDirect env [(True, (), chosen)] 500 of
      O.Projected [(True, (), v)] 501 -> O.sameStableInput v (copied 500)
      _ -> False
  check "public argument rows preserve order" True $
    case O.projectArgsDirect env [chosen, intLit 3, chosen] 500 of
      O.Projected [a, IR.CInt 3, b] 502 -> O.sameStableInput a (copied 500) && O.sameStableInput b (copied 501)
      _ -> False
  check "public alternative rows" True $
    case O.projectAltsDirect env [fallback chosen] 500 of
      O.Projected [IR.CoreAlt (T.XDefaultPattern T.Nothing) v] 501 -> O.sameStableInput v (copied 500)
      _ -> False
  check "selector is a tail ban only" True
    (case IM.lookup 6 snapshot of T.Just O.FieldSelector -> True; _ -> False)
  let nested x = letE (name 10) (letE (name 11) (box (intLit 6)) x) (var 10)
  compareWalk "nested binding belongs to outer region"
    (nested (select (var 11) 12)) (nested (copied 500)) 501 [10]
  let original x = letE (name 13) (IR.mkApp (IR.CCon "Pack") [box (intLit 6),intLit 0])
        (letE (name 14) x (select (var 14) 15))
      extract = caseE (var 13)
        [IR.CoreAlt (T.XConstructorPattern "Pack" [T.Just (name 16),T.Nothing]) (var 16)]
      newName = T.XName 500 "native"
  compareWalk "projection keeps the original snapshot" (original extract)
    (original (letE newName (box (intLit 6)) (IR.CVar newName))) 501 [14]
  -- No scan is required for a certified miss. An unowned full traversal
  -- must still handle a reference whose fact occurs later in the tree.
  let noChange pass x = case O.sparseChanges pass x 500 of
        O.NoChange -> True
        O.Changed _ _ -> False
      project = O.Project (O.ProjectionEnv IS.empty IM.empty)
      skip = O.ProjectSpine (O.ProjectionEnv IS.empty snapshot) IS.empty
      late x = letE (name 20) x (letE (name 21) (box (intLit 6)) (var 20))
      raw = late (select (var 21) 22)
      allFacts = O.collectConstructorFactsInt True arities IM.empty raw
      (unowned, lastId) = O.runFresh (O.projectConstructorsInt allFacts raw) 500
  check "skip does not enter the RHS" True
    (noChange skip (letE (name 9) (error "negative RHS forced") (intLit 0)))
  check "unowned projector retains late facts" True
    (lastId == 501 && O.sameStableInput unowned (late (copied 500)))
  let parity label pass input expectedEnd = do
        let slow = O.directWalk 0 pass input 500
        forM_ [1,2,127,128] $ \fuel ->
          check (label ++ " at fuel " ++ show fuel) True $
            case (slow, O.directWalk fuel pass input 500) of
              (O.Changed x s,O.Changed y t) ->
                s == expectedEnd && s == t && O.sameStableInput x y
              _ -> False
      markPass = O.ProjectSpine (O.ProjectionEnv IS.empty snapshot) (IS.singleton 3)
      fullPass = O.Project (O.ProjectionEnv IS.empty snapshot)
      nest depth x = foldr (\i body -> caseE (intLit i) [fallback body]) x [1..depth]
      chain x = foldr (\i body -> if even i then letE (name i) (intLit i) body
                                  else letRecE [(name i,intLit i)] body) x [1000..15999]
      call i = appE (var 60) (var i)
      lifted = letE (name 66) (box (call 67)) $
        letRecE [(name 68,box (call 69)),(name 70,intLit 0)] (var 66)
      twoFields = IR.mkApp (IR.CCon "Pack") [call 61,call 62]
      ordered a b = O.sameStableInput a (call 61) && O.sameStableInput b (call 62)
  check "public liftField" True $
    case O.runFresh (O.liftField (call 61)) 500 of
      (([(n, v)],IR.CVar use),501) -> O.nameId n == 500 && O.eqName n use && O.sameStableInput v (call 61)
      _ -> False
  forM_ [O.liftConstructorValue arities, O.liftConstructorValueFor True arities] $ \liftValue ->
    check "public lifted field order" True $
      case O.runFresh (liftValue twoFields) 500 of
        (([(x,a),(y,b)],_),502) -> O.nameId x == 500 && O.nameId y == 501 && ordered a b
        _ -> False
  check "public lifted binding order" True $
    case O.runFresh (O.liftConstructorBindingFor False arities (name 72,IR.RepPtr,twoFields)) 500 of
      (((n,IR.RepPtr,_),[(_,IR.RepPtr,a),(_,IR.RepPtr,b)]),502) -> O.nameId n == 72 && ordered a b
      _ -> False
  check "public collection returns calls in traversal order" True $
    case O.runFresh (O.collectScopeCalls (IM.singleton 60 1) IS.empty twoFields) 500 of
      (([(x,a),(y,b)],_),502) -> O.nameId x == 500 && O.nameId y == 501 && ordered a b
      _ -> False
  parity "factory and discarded arm" markPass (factory term) 503
  parity "first change in final RHS" markPass (chain term) 503
  parity "tail starts replay" fullPass (chain (select (var 1) 40)) 501
  parity "nested lift in reverse binding order" (O.LiftFields True arities) (chain lifted) 502
  forM_ [127,128,129] $ \depth ->
    parity "crossing into a case subject" fullPass (nest depth (select (var 1) 40)) 501
  let events acc node = case node of
        IR.CLet n _ _ _ -> O.nameId n : acc
        IR.CLetRec _ _ -> -1 : acc
        IR.CCase _ _ _ _ -> -2 : acc
        _ -> error "unexpected scan event"
      scanTree = IR.CJoinRec IR.JoinPure [(name 80,[],term)] $
        IR.CJump (name 80) [nested branch,appE lifted (nest 130 chosen)]
  forM_ [1,2,127,128] $ \fuel ->
    check "bounded scans preserve declaration order across siblings"
      (O.scanDirect 0 events [] scanTree) (O.scanDirect fuel events [] scanTree)
  let deep f = foldl (\body i -> f i body) (intLit 0) [1..35000]
      wide = [1..35000]
      jump xs = IR.CJump (name 0) xs
      passes = [O.LiftFields True arities, project, skip]
      shapes = [ deep (\i b -> appE b (intLit i))
               , deep (\i b -> letE (name i) (intLit i) b)
               , deep (\i b -> IR.CJoin IR.JoinPure (name i) [] b (intLit i))
               , deep (\i b -> caseE b [fallback (intLit i)])
               , jump (map intLit wide)
               , letRecE [(name i,intLit i) | i <- wide] (intLit 0)
               , IR.CJoinRec IR.JoinPure [(name i,[],intLit i) | i <- wide] (intLit 0)
               , caseE (intLit 0) (map (fallback . intLit) wide) ]
  forM_ passes $ \pass -> forM_ shapes $ \shape ->
    check "deep and wide no-op returns no replacement" True (noChange pass shape)
  let right = foldl (\b i -> appE (intLit i) b) (select (var 1) 40) [1..35000]
  parity "late case in a right-nested application" fullPass right 501
  let prefix = map intLit wide
      changed = jump (prefix ++ [select (var 1) 40, intLit 7, select (var 1) 41])
      (rebuilt, end) = O.runFresh (O.projectConstructorsInt snapshot changed) 500
  check "late list edits retain the prefix and intervening entries" True
    (end == 502 && O.sameStableInput rebuilt (jump (prefix ++ [copied 500, intLit 7, copied 501])))

wave3OptimizeChecks :: IO ()
wave3OptimizeChecks = do
  -- 1. unwrapSingleUseFactory + split-library optimizeCheckedWithTrackedOrigins parity & surviving origins
  let imp0 = name 95001
      imp1 = name 95002
      factoryName = name 95003
      otherName = name 95004
      deadId = 95010
      trackedId = 95025
      aliasA = 95026
      aliasB = 95027
      selId = 95028
      fldId = 95029
      mkPad k acc =
        if k <= (0 :: H.Int)
          then acc
          else letE (name (95030 + k)) (appE (IR.CVar imp0) (intLit k)) (mkPad (k - 1) acc)
      ctorSel = lamE (name 95090) (caseE (var 95090) [IR.CoreAlt (T.XConstructorPattern "Wrap" [T.Just (name 95091)]) (var 95091)])
      ctorFld = appE (IR.CCon "Wrap") (IR.CPrim T.PAddInt)
      trackedFn =
        lamE
          (name 95092)
          ( lamE
              (name 95093)
              ( caseE
                  (prim T.PEqInt [var 95092, intLit 0])
                  [ IR.CoreAlt (T.XConstructorPattern "True" []) (IR.mkApp (IR.CCon "Pair") [IR.mkApp (var selId) [var fldId, var 95092, var 95093], var aliasB]),
                    IR.CoreAlt (T.XConstructorPattern "False" []) (IR.mkApp (var trackedId) [prim T.PSubInt [var 95092, intLit 1], var 95093])
                  ]
              )
          )
      exportBody =
        letE
          (name deadId)
          (appE (IR.CVar imp1) (intLit 999))
          ( letE
              (name selId)
              ctorSel
              ( letE
                  (name fldId)
                  ctorFld
                  ( letE
                      (name aliasA)
                      (IR.CVar imp1)
                      ( letE
                          (name aliasB)
                          (var aliasA)
                          ( letRecE
                              [(name trackedId, trackedFn)]
                              (mkPad 16 (IR.mkApp (IR.CCon "Pair") [var trackedId, var 95031]))
                          )
                      )
                  )
              )
          )
      factoryLam = lamE imp0 (lamE imp1 exportBody)
      pairWrap body = IR.mkApp (IR.CCon "(,)") [IR.CCon "()", body]
      wrappedFactory = letE factoryName factoryLam (pairWrap (IR.CVar factoryName))
      unwrappedFactory = pairWrap factoryLam
      mismatchFactory = letE factoryName factoryLam (pairWrap (IR.CVar otherName))
      shortFactory = letE factoryName (lamE imp0 (IR.CVar imp0)) (pairWrap (IR.CVar factoryName))
  check "W3 unwrapSingleUseFactory unwraps long library factory" True (O.sameStableInput unwrappedFactory (O.unwrapSingleUseFactory wrappedFactory))
  check "W3 unwrapSingleUseFactory preserves mismatched factory binder" True (O.sameStableInput mismatchFactory (O.unwrapSingleUseFactory mismatchFactory))
  check "W3 unwrapSingleUseFactory preserves short non-factory lambda" True (O.sameStableInput shortFactory (O.unwrapSingleUseFactory shortFactory))
  let optPlain = O.optimizeChecked wrappedFactory
      (optTracked, originsTracked) = O.optimizeCheckedWithTrackedOrigins (IS.singleton trackedId) wrappedFactory
      (optUnwrapped, originsUnwrapped) = O.optimizeCheckedWithTrackedOrigins (IS.singleton trackedId) unwrappedFactory
      originHas id0 origMap = IM.foldlWithKey (\acc _ orig -> acc || orig == id0) False origMap
  check "W3 optimizeCheckedWithTrackedOrigins matches optimizeChecked on factory" True (O.sameStableInput optPlain optTracked)
  check "W3 wrapped and unwrapped factory optimize identically" True (O.sameStableInput optTracked optUnwrapped)
  check "W3 wrapped and unwrapped factory preserve identical origins" True (IM.toList originsTracked == IM.toList originsUnwrapped)
  check "W3 tracked local binder inside factory survives optimize origins" True (originHas trackedId originsTracked)

  -- 2. liveDeclarationSpineIds & closedFields peel outer ((), CLam ...)
  let outerFree = name 95150
      liveWrapper = IR.mkApp (IR.CCon "(,)") [IR.CVar outerFree, factoryLam]
      (prunedLive, liveIds) = O.liveDeclarationSpineIds liveWrapper
      hasBinderId target e = case e of
        IR.CLam _ _ b -> hasBinderId target b
        IR.CApp f a -> hasBinderId target f || hasBinderId target a
        IR.CLet n _ r b -> O.nameId n == target || hasBinderId target r || hasBinderId target b
        IR.CLetRec ds b -> any (\(n, _, r) -> O.nameId n == target || hasBinderId target r) ds || hasBinderId target b
        _ -> False
  check "W3 liveDeclarationSpineIds prunes dead binding inside factory" False (hasBinderId deadId prunedLive)
  check "W3 liveDeclarationSpineIds retains live tracked binding inside factory" True (hasBinderId trackedId prunedLive)
  check "W3 liveDeclarationSpineIds excludes bound import lambdas from free set" False (IS.member (O.nameId imp0) liveIds || IS.member (O.nameId imp1) liveIds)
  check "W3 liveDeclarationSpineIds retains outer free variable" True (IS.member (O.nameId outerFree) liveIds)
  let cfMap = O.closedFields unwrappedFactory
      (cfFolded, _) = O.runFresh (O.fixedPointsWithFields cfMap (appE (var selId) (var fldId))) 95200
  check "W3 closedFields peels outer library wrapper and folds primitive field" True (O.sameStableInput (IR.CPrim T.PAddInt) cfFolded)

  -- 3. checkedIdentitiesUnique parity vs checkedIdentitiesInt + 35k-deep 2 MiB C-stack safety
  let idSample =
        letE
          (name 95301)
          (lamE (name 95302) (appE (IR.CCon "Box") (var 95302)))
          ( letE
              (name 95303)
              (lamE (name 95304) (caseE (var 95304) [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just (name 95305)]) (var 95305)]))
              ( letE
                  (name 95306)
                  (lamE (name 95307) (lamE (name 95308) (lamE (name 95309) (appE (var 95307) (appE (var 95308) (var 95309))))))
                  ( letE
                      (name 95310)
                      (lamE (name 95311) (prim T.PAddInt [var 95311, intLit 3]))
                      ( letE
                          (name 95312)
                          (var 95310)
                          ( letE
                              (name 95313)
                              (var 95312)
                              ( letE
                                  (name 95314)
                                  (appE (var 95303) (appE (var 95301) (intLit 7)))
                                  ( letE
                                      (name 95315)
                                      (IR.mkApp (var 95306) [var 95313, var 95310, var 95314])
                                      (IR.mkSeqCore IR.RepPtr (intLit 0) (appE (lamE (name 95316) (var 95316)) (var 95315)))
                                  )
                              )
                          )
                      )
                  )
              )
          )
      (idBaseline, _) = O.runFresh (O.checkedIdentitiesInt IM.empty idSample) 95400
      idFast = O.checkedIdentitiesUnique idSample
      (idBaselineNorm, _) = O.runFresh (O.copyInt IM.empty idBaseline) 0
      (idFastNorm, _) = O.runFresh (O.copyInt IM.empty idFast) 0
      idBetaLong = appE (lamE (name 95390) (var 95390)) factoryLam
      idBetaLongRes = O.checkedIdentitiesUnique idBetaLong
  check "W3 checkedIdentitiesUnique matches checkedIdentitiesInt (alpha-normal)" True (O.sameStableInput idBaselineNorm idFastNorm)
  check "W3 checkedIdentitiesUnique reduces (\\x -> x) longLam at top" True (case idBetaLongRes of IR.CLam _ _ _ -> True; _ -> False)

  let mkAliasChain35k k acc =
        if k <= (0 :: H.Int)
          then letE (name 260000) (intLit 42) acc
          else
            let step = letE (name (260000 + k)) (var (260000 + k - 1)) acc
                k' = k - 1
             in seq step (seq k' (mkAliasChain35k k' step))
      aliasChain35k = mkAliasChain35k 35000 (var 295000)
      aliasCollapsed = O.checkedIdentitiesUnique aliasChain35k
      mkNonAlias35k k acc =
        if k <= (0 :: H.Int)
          then acc
          else
            let step = letE (name (300000 + k)) (prim T.PAddInt [var (300000 + k - 1), intLit 1]) acc
                k' = k - 1
             in seq step (seq k' (mkNonAlias35k k' step))
      nonAlias35k = letE (name 300000) (intLit 1) (mkNonAlias35k 35000 (var 335000))
      nonAliasOut = O.checkedIdentitiesUnique nonAlias35k
      spineLen e =
        let go acc cur = seq acc (case cur of IR.CLet _ _ _ b -> go (acc + (1 :: H.Int)) b; _ -> acc)
         in go 0 e
  check "W3 checkedIdentitiesUnique collapses 35k alias chain to CInt 42" True (O.sameStableInput (intLit 42) aliasCollapsed)
  check "W3 checkedIdentitiesUnique preserves 35k non-alias spine (O(1) stack)" 35000 (spineLen nonAliasOut)

  -- 4. projectChanges (projectConstructorsInt) 35k-deep CLet spine O(1)-stack safety
  let projCtor = name 340000
      projLeaf = caseE (IR.CVar projCtor) [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just (name 340001)]) (var 340001)]
      mkProjSpine35k k acc =
        if k <= (0 :: H.Int)
          then acc
          else
            let step = letE (name (340010 + k)) (intLit k) acc
                k' = k - 1
             in seq step (seq k' (mkProjSpine35k k' step))
      projDeep = letE projCtor (appE (IR.CCon "Box") (intLit 77)) (mkProjSpine35k 35000 projLeaf)
      projArities = M.fromList H.v_compareString [("Box", T.Just 1)]
      projFacts = O.collectConstructorFactsInt True projArities IM.empty projDeep
      (projOut, _) = O.runFresh (O.projectConstructorsInt projFacts projDeep) 380000
      lastLetMatch cur = case cur of
        IR.CLet n _ r (IR.CVar ret) -> O.nameId n == O.nameId ret && O.sameStableInput (intLit 77) r
        IR.CLet _ _ _ b -> lastLetMatch b
        _ -> False
  check "W3 projectChanges projects bottom of 35k CLet spine (O(1) stack)" (35002, True) (spineLen projOut, lastLetMatch projOut)

  -- 5. spineCanSpecializeWith parity vs spineCanSpecialize (True/False branches + letrec self-use P1 regression)
  let spFn = name 95501
      spA = name 95502
      spB = name 95503
      spRec = name 95520
      spLam = O.indexUses (lamE (name 95510) (prim T.PAddInt [var 95510, intLit 1]))
      spBase = O.indexUses (IR.mkApp (IR.CCon "S") [appE (IR.CVar spFn) (IR.CVar spA), IR.CVar spRec, IR.CVar spA, IR.CVar spB])
      spRecCommon = O.indexUses (IR.mkApp (IR.CCon "S") [appE (IR.CVar spFn) (IR.CVar spA), IR.CVar spRec])
      spRecDiff = O.indexUses (IR.mkApp (IR.CCon "S") [appE (IR.CVar spFn) (IR.CVar spB), IR.CVar spRec])
      sp0 = O.beginSpine spBase
      (sp1, _) = O.runFresh (O.delayCheckedRecSpine [(spRec, IR.RepPtr, spRecCommon)] sp0) 95600
      (sp2, _) = O.runFresh (O.delayCheckedRecSpine [(spRec, IR.RepPtr, spRecDiff)] sp0) 95650
      spSelf = name 95530
      spSelfVal = O.indexUses (lamE (name 95531) (appE (IR.CVar spSelf) (var 95531)))
      (spSelfSpine, _) = O.runFresh (O.delayCheckedRecSpine [(spSelf, IR.RepPtr, spSelfVal)] (O.beginSpine (O.indexUses (IR.CVar spSelf)))) 95700
  check "W3 spineCanSpecialize True on retained common-call recursive frame" True (O.spineCanSpecialize spFn spLam sp1)
  check "W3 spineCanSpecializeWith True on common calls (indexed)" True (O.spineCanSpecializeWith IS.empty spFn spLam sp1)
  check "W3 spineCanSpecializeWith True on common calls (repFree fallback)" True (O.spineCanSpecializeWith (IS.singleton 95501) spFn spLam sp1)
  check "W3 spineCanSpecialize False on retained differing-call recursive frame" False (O.spineCanSpecialize spFn spLam sp2)
  check "W3 spineCanSpecializeWith False on differing calls (indexed)" False (O.spineCanSpecializeWith IS.empty spFn spLam sp2)
  check "W3 spineCanSpecializeWith False on differing calls (repFree fallback)" False (O.spineCanSpecializeWith (IS.singleton 95501) spFn spLam sp2)
  check "W3 spineCanSpecialize False on letrec self-use bare base (P1 regression)" False (O.spineCanSpecialize spSelf spSelfVal spSelfSpine)
  check "W3 spineCanSpecializeWith False on letrec self-use bare base (P1 regression)" False (O.spineCanSpecializeWith IS.empty spSelf spSelfVal spSelfSpine)

localSlotChecks :: IO ()
localSlotChecks = do
  let optimize = O.compactLocalCalls IS.empty
      fun ns t = foldr (lamE . name) t ns
      call = IR.mkApp (var 20)
      pack = IR.mkApp (IR.CCon "Row")
      wrap entry = fun [1, 2, 3, 4] entry
      local f b = wrap (letE (name 20) f b)
      recur f b = wrap (letRecE [(name 20, f)] b)
      exact label expected input = do
        let result = optimize input
        check label True (O.sameStableInput expected result)
        check (label ++ " free identifiers") (IS.toList (O.coreFreeIdsStrict input)) (IS.toList (O.coreFreeIdsStrict result))
        check (label ++ " stable on a second visit") True (O.sameStableInput result (optimize result))
      same label t = exact ("reject " ++ label) t t
      pair = fun [21, 22] (pack [var 22, var 21])
      first = call [var 1, var 1]
      second = call [var 2, var 2]
      latter = call [var 2, var 3]
      worker args = fun [21, 22, 23] (pack [var 22, call args])
      args = [var 21, var 22, prim T.PSubInt [var 23, intLit 1]]
      entry = call [var 1, var 1, var 2]
  exact
    "intersect independent entries"
    (local (fun [21] (pack [var 21, var 21])) (pack [call [var 1], call [var 2]]))
    (local pair (pack [first, second]))
  exact
    "independent third column"
    (local (fun [21, 23] (pack [var 21, var 21, var 23])) (pack [call [var 1, var 1], call [var 2, var 3]]))
    (local (fun [21, 22, 23] (pack (map var [21, 22, 23]))) (pack [call (map var [1, 1, 1]), call (map var [2, 2, 3])]))
  exact
    "preserve changing suffix and recursion"
    (recur (fun [21, 23] (pack [var 21, call [var 21, last args]])) (call [var 1, var 2]))
    (recur (worker args) entry)
  exact
    "delete a pointer slot without combining actions"
    (local (fun [21] (prim T.PIOBind [var 21, lamE (name 23) (var 21)])) (pack [call [var 1], call [var 2]]))
    (local (fun [21, 22] (prim T.PIOBind [var 21, lamE (name 23) (var 22)])) (pack [first, second]))
  same "same spelling distinct variables" (local pair latter)
  same "one conflicting entry" (local pair (pack [first, latter]))
  same "PAP" (local pair (pack [first, call [var 1]]))
  same "escape" (local pair (pack [first, var 20]))
  same "overapplication" (local pair entry)
  same "unproven expressions" (local pair (call [intLit 1, intLit 1]))
  same "non-pointer slot" (local (IR.CLam (name 21) IR.RepInt (fun [22] (var 22))) first)
  same "public binding" (letE (name 20) pair first)
  same "mutual recursion" (wrap (letRecE [(name 20, fun [21, 22] (appE (var 25) (var 22))), (name 25, fun [26] (call [var 26, var 26]))] first))
  same "recursive permutation" (recur (worker (map var [22, 21, 23])) entry)
  same "recursive alias" (recur (worker (map var [21, 21, 23])) entry)
  same "dynamic representative" (recur (worker [intLit 1, var 22, var 23]) entry)
  same "missing entry" (recur (worker args) (intLit 0))
  same "join" (local pair (IR.CJoin IR.JoinPure (name 23) [] first (IR.CJump (name 23) [])))
  same "edge budget" (local pair (pack (replicate 65 first)))
  let ids = [100 .. 1496]
      extra = [1500, 1501, 1502]
      groups = take 1397 (cycle [1 .. 7])
      wide vs xs refs = fun [1 .. 7] (letRecE [(name 20, fun (vs ++ extra) (pack [pack (map var refs), call (map var (vs ++ extra))]))] (call (map var xs ++ map intLit [10, 11, 12])))
      wideInput = wide ids groups ids
      compressed = wide [100 .. 106] [1 .. 7] (map (+ 99) groups)
  exact "1397 repeated arguments plus three dynamic parameters" compressed wideInput
  same "argument budget" (local (fun ids (var 100)) (pack (replicate 24 (call (map var groups)))))
  let protected = local pair first
  check "protect private worker" True (O.sameStableInput protected (O.compactLocalCalls (IS.singleton 20) protected))
  let deep = foldr (\i -> letE (name i) (var 50)) protected [100 .. 20099]
      strip i (IR.CLet n IR.RepPtr (IR.CVar x) body)
        | i < 20100 && O.eqName n (name i) && O.eqName x (name 50) = strip (i + 1) body
      strip 20100 body = body
      strip _ _ = error "changed deep let prefix"
      result = optimize deep
      expected = local (fun [21] (pack [var 21, var 21])) (call [var 1])
  check "compact below 20000 lets" True (O.sameStableInput expected (strip 100 result))
  check "deep let free identifiers" (IS.toList (O.coreFreeIdsStrict deep)) (IS.toList (O.coreFreeIdsStrict result))
  check "deep let second visit" True (O.sameStableInput expected (strip 100 (optimize result)))

  -- Keep the row use at the very bottom of the RHS chain. Looking up f
  -- there forces every intervening recursion scope, even for non-lambdas.
  let rhsChain = foldr (\i rhs -> letRecE [(name i, rhs)] (var i)) first [100 .. 20099]
      bottom i (IR.CLetRec [(n, IR.RepPtr, rhs)] (IR.CVar m))
        | i < 20100 && O.eqName n (name i) && O.eqName m n = bottom (i + 1) rhs
      bottom 20100 leaf = leaf
      bottom _ _ = error "changed recursive RHS chain"
      smaller = fun [21] (pack [var 21, var 21])
  case snd (IR.lambdasWithRep (optimize (local pair rhsChain))) of
    IR.CLet n IR.RepPtr rhs body -> do
      check "compact outer worker across 20000 recursive RHSs" True (O.eqName n (name 20) && O.sameStableInput smaller rhs)
      check "compact deepest RHS call" True (O.sameStableInput (call [var 1]) (bottom 100 body))
    _ -> fail "missing outer binding for recursive RHS chain"

  -- The opaque region both invalidates f through its free identifiers and
  -- closes any candidate that encloses it. A disjoint sibling still shrinks.
  let sibling reduced =
        let params = if reduced then [31] else [31, 32]
            use = if reduced then [var 2] else [var 2, var 2]
         in letE (name 30) (fun params (var (last params))) (IR.mkApp (var 30) use)
      join rhs = IR.CJoin IR.JoinPure (name 40) [] rhs (IR.CJump (name 40) [])
      wideJoin = join (pack (latter : map var [100 .. 5099]))
      conflict reduced = local pair (pack [first, wideJoin, sibling reduced])
  exact "5000 free join names reject f and retain the sibling edit" (conflict True) (conflict False)

  let -- Each inner declaration occurs in the previous worker's RHS.
      -- The entry in its own continuation must not count as a self call.
      nest reduced i inner =
        let f = 100 + 3 * i
            a = f + 1
            b = f + 2
            params = if reduced then [a] else [a, b]
            loop = IR.mkApp (var f) (map var params)
            branch tag = IR.CoreAlt (T.XConstructorPattern tag [])
            rhs = fun params (caseE (var (last params)) [branch "True" loop, branch "False" inner])
         in letRecE [(name f, rhs)] (IR.mkApp (var f) (map (const (var 1)) params))
      deepWorkers reduced = wrap (foldr (nest reduced) (var 1) [1 .. 2000])
      withJoin reduced =
        -- Arguments are pushed in reverse order. Visit the join before
        -- the inner chain so these workers start at a nonzero count.
        let mid = pack [foldr (nest reduced) (var 1) [1001 .. 2000], join (var 1)]
         in wrap (pack [sibling reduced, foldr (nest False) mid [1 .. 1000]])
  exact "2000 nested workers all compact" (deepWorkers True) (deepWorkers False)
  exact "only enclosing RHSs reject a middle join" (withJoin True) (withJoin False)

  let budget edges width shouldCompact =
        let params = take width [100 ..]
            uses n = pack (replicate edges (call (replicate n (var 1))))
            input = local (fun params (var (last params))) (uses width)
            output = local (fun [100] (var 100)) (uses 1)
         in exact ("slot budget " ++ show edges ++ " x " ++ show width) (if shouldCompact then output else input) input
  budget 64 512 True
  budget 8 4096 True
  budget 1 4097 False
  let mixed = IR.mkLam [(name 21, IR.RepPtr), (name 22, IR.RepInt), (name 23, IR.RepPtr)] (pack (map var [23, 22, 21]))
      mixedCall = call [var 1, intLit 7, var 1]
  case snd (IR.lambdasWithRep (optimize (local mixed mixedCall))) of
    IR.CLet _ IR.RepPtr rhs body -> do
      let expectedParams = [(name 21, IR.RepPtr), (name 22, IR.RepInt)]
          equalParam (n, r) (m, s) = O.sameOwnedName n m && IR.eqRuntimeRep r s
      check "mixed representation retains the exact formal list" True (IR.equalList equalParam expectedParams (fst (IR.lambdasWithRep rhs)))
      check "mixed representation aliases only pointers" True (O.sameStableInput (IR.mkLam expectedParams (pack (map var [21, 22, 21]))) rhs)
      check "mixed representation call" True (O.sameStableInput (call [var 1, intLit 7]) body)
    _ -> fail "missing mixed representation worker"

  let cons a b = IR.mkApp (IR.CCon ":") [a, b]
      stream = fun [21, 22] (cons (var 21) (cons (var 22) (call [var 21, var 22])))
      program = fun [1, 2] (letRecE [(name 20, stream)] (IR.mkApp (IR.CCon "(,)") [first, second]))
      plain = O.optimizeChecked program
      (allCore, allOrigins) = O.optimizeCheckedWithOrigins program
      (trackedCore, trackedOrigins) = O.optimizeCheckedWithTrackedOrigins (IS.singleton 20) program
      (keptCore, keptOrigins) = O.optimizeCheckedWithProtectedOrigins (IS.singleton 20) program
      arity label expectedArity core origins = case snd (IR.lambdasWithRep core) of
        IR.CLetRec [(n, IR.RepPtr, rhs)] _ -> do
          check (label ++ " arity") expectedArity (length (fst (IR.lambdasWithRep rhs)))
          check (label ++ " surviving origin") True (case IM.lookup (O.nameId n) origins of T.Just old -> old == 20; _ -> False)
        _ -> fail (label ++ " missing recursive stream")
  check "all origins preserve identical Core" True (O.sameStableInput plain allCore)
  check "tracking f preserves identical Core" True (O.sameStableInput plain trackedCore)
  arity "all origins" 1 allCore allOrigins
  arity "track f" 1 trackedCore trackedOrigins
  arity "protect f" 2 keptCore keptOrigins
  check "track only f" [20] (IM.elems trackedOrigins)
  check "protect only f" [20] (IM.elems keptOrigins)

data ScopeEvalVal
  = ScopeEvalInt H.Int
  | ScopeEvalFn (ScopeEvalVal -> ScopeEvalVal)
  | ScopeEvalCon String [ScopeEvalVal]

earlyScopeSharedCallsChecks :: IO ()
earlyScopeSharedCallsChecks = do
  let countVar target expr = case expr of
        IR.CVar n -> if O.nameId n == target then (1 :: H.Int) else 0
        IR.CApp f a -> countVar target f + countVar target a
        IR.CLam n _ b -> if O.nameId n == target then 0 else countVar target b
        IR.CLet n _ r b -> countVar target r + (if O.nameId n == target then 0 else countVar target b)
        IR.CLetRec ds b ->
          if any (\(n, _, _) -> O.nameId n == target) ds
            then 0
            else sum [countVar target r | (_, _, r) <- ds] + countVar target b
        IR.CJoin _ j ps r b ->
          (if any (\(_, p) -> O.nameId p == target) ps then 0 else countVar target r)
            + (if O.nameId j == target then 0 else countVar target b)
        IR.CJoinRec _ ds b ->
          if any (\(j, _, _) -> O.nameId j == target) ds
            then 0
            else
              sum [if any (\(_, p) -> O.nameId p == target) ps then 0 else countVar target r | (_, ps, r) <- ds]
                + countVar target b
        IR.CJump j args -> (if O.nameId j == target then 1 else 0) + sum (map (countVar target) args)
        IR.CCase s mb _ alts ->
          let shadowed = case mb of T.Just n -> O.nameId n == target; T.Nothing -> False
              altCount (IR.CoreAlt pat rhs) =
                if shadowed || any (\n -> O.nameId n == target) (X.patternNames pat)
                  then 0
                  else countVar target rhs
           in countVar target s + sum (map altCount alts)
        _ -> 0
      insideAnyLam target expr = case expr of
        IR.CLam n _ b -> if O.nameId n == target then 0 else countVar target b
        IR.CApp f a -> insideAnyLam target f + insideAnyLam target a
        IR.CLet n _ r b -> insideAnyLam target r + (if O.nameId n == target then 0 else insideAnyLam target b)
        IR.CLetRec ds b ->
          if any (\(n, _, _) -> O.nameId n == target) ds
            then 0
            else sum [insideAnyLam target r | (_, _, r) <- ds] + insideAnyLam target b
        IR.CJoin _ j ps r b ->
          (if any (\(_, p) -> O.nameId p == target) ps then 0 else insideAnyLam target r)
            + (if O.nameId j == target then 0 else insideAnyLam target b)
        IR.CJoinRec _ ds b ->
          if any (\(j, _, _) -> O.nameId j == target) ds
            then 0
            else
              sum [if any (\(_, p) -> O.nameId p == target) ps then 0 else insideAnyLam target r | (_, ps, r) <- ds]
                + insideAnyLam target b
        IR.CJump _ args -> sum (map (insideAnyLam target) args)
        IR.CCase s mb _ alts ->
          let shadowed = case mb of T.Just n -> O.nameId n == target; T.Nothing -> False
              altCount (IR.CoreAlt pat rhs) =
                if shadowed || any (\n -> O.nameId n == target) (X.patternNames pat)
                  then 0
                  else insideAnyLam target rhs
           in insideAnyLam target s + sum (map altCount alts)
        _ -> 0
      hasAnySeq expr =
        case IR.isSeqCore expr of
          T.Just _ -> True
          T.Nothing -> case expr of
            IR.CPrim T.PSeq -> True
            IR.CApp f a -> hasAnySeq f || hasAnySeq a
            IR.CLam _ _ b -> hasAnySeq b
            IR.CLet _ _ r b -> hasAnySeq r || hasAnySeq b
            IR.CLetRec ds b -> any (\(_, _, r) -> hasAnySeq r) ds || hasAnySeq b
            IR.CJoin _ _ _ r b -> hasAnySeq r || hasAnySeq b
            IR.CJoinRec _ ds b -> any (\(_, _, r) -> hasAnySeq r) ds || hasAnySeq b
            IR.CJump _ args -> any hasAnySeq args
            IR.CCase s _ _ alts -> hasAnySeq s || any (\(IR.CoreAlt _ rhs) -> hasAnySeq rhs) alts
            _ -> False
      -- Find a hoisted CLet binding `v = rhsTarget` outside any lambda and return (bound ID, let body).
      findHoistedLets rhsTarget expr = case expr of
        IR.CLet n IR.RepPtr r b ->
          (if O.sameStableInput rhsTarget r then [(O.nameId n, b)] else []) ++ findHoistedLets rhsTarget r ++ findHoistedLets rhsTarget b
        IR.CApp f a -> findHoistedLets rhsTarget f ++ findHoistedLets rhsTarget a
        IR.CLetRec ds b -> concatMap (\(_, _, r) -> findHoistedLets rhsTarget r) ds ++ findHoistedLets rhsTarget b
        IR.CJoin _ _ _ r b -> findHoistedLets rhsTarget r ++ findHoistedLets rhsTarget b
        IR.CJoinRec _ ds b -> concatMap (\(_, _, r) -> findHoistedLets rhsTarget r) ds ++ findHoistedLets rhsTarget b
        IR.CJump _ args -> concatMap (findHoistedLets rhsTarget) args
        IR.CCase s _ _ alts -> findHoistedLets rhsTarget s ++ concatMap (\(IR.CoreAlt _ rhs) -> findHoistedLets rhsTarget rhs) alts
        _ -> []
      -- Independent lazy Core evaluator supporting CCase (including strict isSeqCore), CLet, CLetRec, CLam, CApp, PAddInt/PMulInt.
      evalCore env term =
        let applyV fnVal argVal = case fnVal of
              ScopeEvalFn fn -> fn argVal
              _ -> error "expected function value"
            asI v = case v of
              ScopeEvalInt i -> i
              _ -> error "expected int value"
            matchCon v = case v of
              ScopeEvalCon tag fields -> (tag, fields)
              _ -> error "expected constructor value"
            eval e t = case t of
              IR.CInt i -> ScopeEvalInt i
              IR.CVar n -> e Map.! O.nameId n
              IR.CLam n _ b -> ScopeEvalFn (\arg -> eval (Map.insert (O.nameId n) arg e) b)
              IR.CApp f a -> applyV (eval e f) (eval e a)
              IR.CLet n _ r b -> eval (Map.insert (O.nameId n) (eval e r) e) b
              IR.CLetRec ds b ->
                let inside = Map.union (Map.fromList [(O.nameId n, eval inside r) | (n, _, r) <- ds]) e
                 in eval inside b
              IR.CPrim T.PAddInt -> ScopeEvalFn (\a -> ScopeEvalFn (\b -> ScopeEvalInt (asI a + asI b)))
              IR.CPrim T.PMulInt -> ScopeEvalFn (\a -> ScopeEvalFn (\b -> ScopeEvalInt (asI a * asI b)))
              IR.CCase s mb _ alts ->
                let sv = eval e s
                    eBase = case mb of T.Nothing -> e; T.Just n -> Map.insert (O.nameId n) sv e
                    step [] = error "non-exhaustive case in evaluator"
                    step (IR.CoreAlt (T.XDefaultPattern mp) rhs : _) =
                      let e' = case mp of T.Nothing -> eBase; T.Just n -> Map.insert (O.nameId n) sv eBase
                       in seq sv (eval e' rhs)
                    step (IR.CoreAlt (T.XConstructorPattern tag ps) rhs : rest) =
                      let (actualTag, fs) = matchCon sv
                       in if actualTag == H.unpack tag
                            then
                              let e' = foldl (\m (mp, fv) -> case mp of T.Just n -> Map.insert (O.nameId n) fv m; T.Nothing -> m) eBase (zip ps fs)
                               in eval e' rhs
                            else step rest
                 in step alts
              _ -> error "unsupported evaluator CoreExpr"
         in eval env term
      applyList fnVal vals = foldl (\f a -> case f of ScopeEvalFn g -> g a; _ -> error "apply non-fn") fnVal vals
      asIntVal v = case v of ScopeEvalInt i -> i; _ -> error "not int"

  -- 1a. Pre-inlining sharing through full optimizeChecked (higher-order callback shape):
  --     locks exact hoisted call `expensive d1 d2`, callback use of hoisted var, absence of
  --     both PSeq and CCase seq (isSeqCore), and lazy-panic semantics when callback is unused.
  do
    let expensive = name 99001
        d1 = name 99002
        d2 = name 99003
        mapFn = name 99004
        rows = name 99005
        sel = name 99006
        aP = name 99007
        bP = name 99008
        row = name 99009
        selRhs = lamE aP (lamE bP (IR.mkApp (IR.CVar expensive) [IR.CVar aP, IR.CVar bP]))
        prog =
          lamE expensive
            ( lamE d1
                ( lamE d2
                    ( lamE mapFn
                        ( lamE rows
                            ( letE sel selRhs
                                ( IR.mkApp
                                    (IR.CVar mapFn)
                                    [ lamE row (prim T.PAddInt [IR.mkApp (IR.CVar sel) [IR.CVar d1, IR.CVar d2], IR.CVar row]),
                                      IR.CVar rows
                                    ]
                                )
                            )
                        )
                    )
                )
            )
        opt = O.optimizeChecked prog
        (outerParams, optBody) = IR.lambdasWithRep opt
        (expN, d1N, d2N) = case outerParams of
          (p0, _) : (p1, _) : (p2, _) : _ -> (p0, p1, p2)
          _ -> error "Route B 1a missing outer params"
        expectedCall = IR.mkApp (IR.CVar expN) [IR.CVar d1N, IR.CVar d2N]
        hoistedIds = findHoistedLets expectedCall optBody
        hoistedUsedInCallback = case hoistedIds of
          [(hid, scopeBody)] -> insideAnyLam hid scopeBody == 1
          _ -> False
    check "Route B 1a optimizeChecked preserves outer params" 5 (length outerParams)
    check "Route B 1a exact expensive d1 d2 call is hoisted once outside callback and used inside it"
      (1, 0, True)
      (countVar (O.nameId expN) optBody, insideAnyLam (O.nameId expN) optBody, hoistedUsedInCallback)
    check "Route B 1a hoisted call stays lazy (no PSeq or CCase seq)" False (hasAnySeq optBody)
    let optVal = evalCore Map.empty opt
        panicExp = ScopeEvalFn (\_ -> ScopeEvalFn (\_ -> error "unused-callback-expensive"))
        ignoreMap = ScopeEvalFn (\_ -> ScopeEvalFn (\_ -> ScopeEvalInt (0 :: H.Int)))
        twiceMap = ScopeEvalFn (\cb -> ScopeEvalFn (\_ -> ScopeEvalInt (asIntVal (applyList cb [ScopeEvalInt 10]) + asIntVal (applyList cb [ScopeEvalInt 20]))))
        realExp = ScopeEvalFn (\a -> ScopeEvalFn (\b -> ScopeEvalInt (asIntVal a * 100 + asIntVal b)))
    unusedRes <- try (evaluate (asIntVal (applyList optVal [panicExp, ScopeEvalInt 3, ScopeEvalInt 5, ignoreMap, ScopeEvalInt 0]))) :: IO (Either ErrorCall H.Int)
    usedRes <- evaluate (asIntVal (applyList optVal [realExp, ScopeEvalInt 3, ScopeEvalInt 5, twiceMap, ScopeEvalInt 0]))
    check "Route B 1a unused callback keeps hoisted expensive call unforced" (Right (0 :: H.Int)) (either (Left . displayException) Right unusedRes)
    check "Route B 1a active callback computes exact shared value" (640 :: H.Int) usedRes

  -- 1b. Pre-inlining sharing through full optimizeChecked (recursive loop shape):
  --     locks exact hoisted call `expensive d1 d2`, loop-body use, no PSeq/CCase seq,
  --     and lazy-panic preservation on empty list Nil.
  do
    let expensive = name 99021
        d1 = name 99022
        d2 = name 99023
        xs = name 99024
        sel = name 99025
        aP = name 99026
        bP = name 99027
        loop = name 99028
        ys = name 99029
        y = name 99030
        ys' = name 99031
        selRhs = lamE aP (lamE bP (IR.mkApp (IR.CVar expensive) [IR.CVar aP, IR.CVar bP]))
        loopRhs =
          lamE ys
            ( caseE
                (IR.CVar ys)
                [ IR.CoreAlt (T.XConstructorPattern "Nil" []) (intLit 0),
                  IR.CoreAlt
                    (T.XConstructorPattern "Cons" [T.Just y, T.Just ys'])
                    ( prim
                        T.PAddInt
                        [ IR.mkApp (IR.CVar sel) [IR.CVar d1, IR.CVar d2],
                          appE (IR.CVar loop) (IR.CVar ys')
                        ]
                    )
                ]
            )
        prog =
          lamE expensive
            ( lamE d1
                ( lamE d2
                    ( lamE xs
                        ( letE sel selRhs
                            ( letRecE [(loop, loopRhs)]
                                (appE (IR.CVar loop) (IR.CVar xs))
                            )
                        )
                    )
                )
            )
        opt = O.optimizeChecked prog
        (outerParams, optBody) = IR.lambdasWithRep opt
        (expN, d1N, d2N) = case outerParams of
          (p0, _) : (p1, _) : (p2, _) : _ -> (p0, p1, p2)
          _ -> error "Route B 1b missing outer params"
        expectedCall = IR.mkApp (IR.CVar expN) [IR.CVar d1N, IR.CVar d2N]
        hoistedIds = findHoistedLets expectedCall optBody
        hoistedUsedInLoop = case hoistedIds of
          [(hid, scopeBody)] -> insideAnyLam hid scopeBody == 1
          _ -> False
    check "Route B 1b optimizeChecked preserves outer params" 4 (length outerParams)
    check "Route B 1b exact expensive d1 d2 call is hoisted once outside loop and used inside it"
      (1, 0, True)
      (countVar (O.nameId expN) optBody, insideAnyLam (O.nameId expN) optBody, hoistedUsedInLoop)
    check "Route B 1b hoisted call stays lazy (no PSeq or CCase seq)" False (hasAnySeq optBody)
    let optVal = evalCore Map.empty opt
        panicExp = ScopeEvalFn (\_ -> ScopeEvalFn (\_ -> error "unused-loop-expensive"))
        realExp = ScopeEvalFn (\a -> ScopeEvalFn (\b -> ScopeEvalInt (asIntVal a * 100 + asIntVal b)))
        nilV = ScopeEvalCon "Nil" []
        consV h t = ScopeEvalCon "Cons" [h, t]
    emptyRes <- try (evaluate (asIntVal (applyList optVal [panicExp, ScopeEvalInt 3, ScopeEvalInt 5, nilV]))) :: IO (Either ErrorCall H.Int)
    nonEmptyRes <- evaluate (asIntVal (applyList optVal [realExp, ScopeEvalInt 3, ScopeEvalInt 5, consV (ScopeEvalInt 1) (consV (ScopeEvalInt 2) nilV)]))
    check "Route B 1b empty list keeps hoisted expensive call unforced" (Right (0 :: H.Int)) (either (Left . displayException) Right emptyRes)
    check "Route B 1b two-element list computes exact shared value" (610 :: H.Int) nonEmptyRes

  -- 2. Factory isolation across BOTH real factory shells `((), \imp -> ...)` and
  --    `let f = \imp -> ... in ((), f)` for short (1, 15) and long (16) spines,
  --    plus standalone 15 vs 16 declaration / CLetRec-row boundary controls.
  do
    let expTop = name 99100
        expLoc = name 99101
        d1 = name 99102
        d2 = name 99103
        mapFn = name 99104
        rows = name 99105
        topW = name 99106
        localW = name 99107
        p1 = name 99108
        p2 = name 99109
        q1 = name 99110
        q2 = name 99111
        cbArg = name 99112
        topWRhs = lamE p1 (lamE p2 (IR.mkApp (IR.CVar expTop) [IR.CVar p1, IR.CVar p2]))
        localWRhs = lamE q1 (lamE q2 (IR.mkApp (IR.CVar expLoc) [IR.CVar q1, IR.CVar q2]))
        callerBody useVar =
          lamE d1
            ( lamE d2
                ( letE localW localWRhs
                    ( IR.mkApp
                        (IR.CVar mapFn)
                        [ lamE cbArg (prim T.PAddInt [prim T.PAddInt [IR.mkApp (IR.CVar topW) [IR.CVar d1, IR.CVar d2], IR.mkApp (IR.CVar localW) [IR.CVar d1, IR.CVar d2]], useVar]),
                          IR.CVar rows
                        ]
                    )
                )
            )
        -- Live non-constant declarations so checkedIdentitiesUnique preserves exact count into scopeTop.
        mkSpineLets extraCount =
          let build 0 prev = callerBody prev
              build k prev =
                let n = name (99200 + k)
                 in letE n (appE (IR.CVar mapFn) prev) (build (k - 1) (IR.CVar n))
           in letE topW topWRhs (build extraCount (IR.CVar rows))
        mkSpineRecRows recRows =
          let rName i = name (99250 + i)
              defs =
                [ (rName i, appE (IR.CVar mapFn) (IR.CVar (rName (if i == 1 then recRows else i - 1))))
                | i <- [1 .. recRows]
                ]
           in letE topW topWRhs (letRecE defs (callerBody (IR.CVar (rName recRows))))
        mkLamWithSpine spine =
          lamE expTop (lamE expLoc (lamE mapFn (lamE rows spine)))
        -- Observe whether topW (expTop) was isolated (stays inside inner callback = 1) vs hoisted (0),
        -- while localW (expLoc) is always hoisted outside inner callback (0).
        stripSpine expr = case expr of
          IR.CLet _ _ _ b -> stripSpine b
          IR.CLetRec _ b -> stripSpine b
          _ -> expr
        observeLam lamBody =
          let (ps, body) = IR.lambdasWithRep lamBody
              (_, callerInner) = IR.lambdasWithRep (stripSpine body)
           in case ps of
                (tN, _) : (lN, _) : _ -> (insideAnyLam (O.nameId tN) callerInner, insideAnyLam (O.nameId lN) callerInner)
                _ -> (-1, -1)
        observeFactory optTerm = case optTerm of
          IR.CApp (IR.CApp (IR.CCon "(,)") (IR.CCon "()")) lamBody -> observeLam lamBody
          IR.CLet _ _ lamBody (IR.CApp (IR.CApp (IR.CCon "(,)") (IR.CCon "()")) _) -> observeLam lamBody
          _ -> observeLam optTerm
        pairWrap e = IR.mkApp (IR.CCon "(,)") [IR.CCon "()", e]
        letPairWrap e = letE (name 99150) e (IR.mkApp (IR.CCon "(,)") [IR.CCon "()", var 99150])
    check "Route B 2a short ((), lam) factory (1 decl) isolates topW and hoists localW"
      (1, 0) (observeFactory (O.optimizeChecked (pairWrap (mkLamWithSpine (mkSpineLets 0)))))
    check "Route B 2b short let-wrapped factory (1 decl) isolates topW and hoists localW"
      (1, 0) (observeFactory (O.optimizeChecked (letPairWrap (mkLamWithSpine (mkSpineLets 0)))))
    check "Route B 2c ((), lam) factory at 15 decls isolates topW and hoists localW"
      (1, 0) (observeFactory (O.optimizeChecked (pairWrap (mkLamWithSpine (mkSpineLets 14)))))
    check "Route B 2d ((), lam) factory at 16 decls isolates topW and hoists localW"
      (1, 0) (observeFactory (O.optimizeChecked (pairWrap (mkLamWithSpine (mkSpineLets 15)))))
    check "Route B 2e standalone short lambda (15 decls) stays local and hoists both"
      (0, 0) (observeFactory (O.optimizeChecked (mkLamWithSpine (mkSpineLets 14))))
    check "Route B 2f standalone long lambda (16 decls) isolates topW and hoists localW"
      (1, 0) (observeFactory (O.optimizeChecked (mkLamWithSpine (mkSpineLets 15))))
    check "Route B 2g standalone lambda with 1+14 CLetRec rows (15 total) stays local"
      (0, 0) (observeFactory (O.optimizeChecked (mkLamWithSpine (mkSpineRecRows 14))))
    check "Route B 2h standalone lambda with 1+15 CLetRec rows (16 total) isolates topW"
      (1, 0) (observeFactory (O.optimizeChecked (mkLamWithSpine (mkSpineRecRows 15))))

  -- 3. Partial immediate beta-redex sharing and shadowing through full optimizeChecked.
  do
    let expensive = name 99160
        otherFn = name 99161
        d1 = name 99162
        d2 = name 99163
        mapFn = name 99164
        rows = name 99165
        sel = name 99166
        aP = name 99167
        bP = name 99168
        xP = name 99169
        row = name 99170
        selRhs = lamE aP (lamE bP (IR.mkApp (IR.CVar expensive) [IR.CVar aP, IR.CVar bP]))
        -- Partial beta-redex `(\x row -> sel x d2 + row) d1` applied to mapFn:
        partialProg =
          lamE expensive
            ( lamE d1
                ( lamE d2
                    ( lamE mapFn
                        ( lamE rows
                            ( letE sel selRhs
                                ( IR.mkApp
                                    (IR.CVar mapFn)
                                    [ appE (lamE xP (lamE row (prim T.PAddInt [IR.mkApp (IR.CVar sel) [IR.CVar xP, IR.CVar d2], IR.CVar row]))) (IR.CVar d1),
                                      IR.CVar rows
                                    ]
                                )
                            )
                        )
                    )
                )
            )
        partialOpt = O.optimizeChecked partialProg
        (pParams, pBody) = IR.lambdasWithRep partialOpt
        pExpId = case pParams of (p0, _) : _ -> O.nameId p0; [] -> -1
        -- Shadowing beta-redex `(\sel row -> sel d1 d2 + row) otherFn`:
        shadowProg =
          lamE expensive
            ( lamE otherFn
                ( lamE d1
                    ( lamE d2
                        ( lamE row
                            ( letE sel selRhs
                                ( IR.mkApp
                                    (lamE sel (lamE xP (prim T.PAddInt [IR.mkApp (IR.CVar sel) [IR.CVar d1, IR.CVar d2], IR.CVar xP])))
                                    [IR.CVar otherFn, IR.CVar row]
                                )
                            )
                        )
                    )
                )
            )
        shadowOpt = O.optimizeChecked shadowProg
        realExp = ScopeEvalFn (\a -> ScopeEvalFn (\b -> ScopeEvalInt (asIntVal a * 100 + asIntVal b)))
        realOther = ScopeEvalFn (\a -> ScopeEvalFn (\b -> ScopeEvalInt (asIntVal a + asIntVal b)))
        shadowRes = asIntVal (applyList (evalCore Map.empty shadowOpt) [realExp, realOther, ScopeEvalInt 3, ScopeEvalInt 5, ScopeEvalInt 10])
    check "Route B 3a partial beta-redex hoists call depending on applied param outside remaining lambda"
      (1, 0, False)
      (countVar pExpId pBody, insideAnyLam pExpId pBody, hasAnySeq pBody)
    check "Route B 3b beta-redex shadowing local worker preserves shadowed semantics"
      (18 :: H.Int)
      shadowRes

  -- 4. End-to-end optimizeChecked preserves Wave 6A direct @mlf.st.worker. lowering
  --    with 2 direct calls and 0 @mlf_execute_st_lazy in caller.
  do
    let stBind a k = prim T.PSTBind [a, k]
        stRet v = prim T.PSTReturn [v]
        runSTApp a = prim T.PRunST [a]
        envP = name 99301
        helperF = name 99302
        hArr = name 99303
        hIdx = name 99304
        hVal = name 99305
        arrN = name 99306
        ignN = name 99307
        stepReadWrite k next =
          stBind
            (prim T.PReadSTArray [IR.CVar hArr, IR.CVar hIdx])
            ( lamE (name (99310 + k))
                ( stBind
                    (prim T.PWriteSTArray [IR.CVar hArr, IR.CVar hIdx, prim T.PAddInt [var (99310 + k), intLit k]])
                    (lamE (name (99320 + k)) next)
                )
            )
        helperRhs =
          lamE hArr
            ( lamE hIdx
                ( stepReadWrite 1
                    ( stepReadWrite 2
                        ( stepReadWrite 3
                            ( stBind
                                (prim T.PReadSTArray [IR.CVar hArr, IR.CVar hIdx])
                                (lamE hVal (stRet (prim T.PAddInt [IR.CVar hVal, intLit 1])))
                            )
                        )
                    )
                )
            )
        crateBody =
          lamE envP
            ( letE helperF helperRhs
                ( runSTApp
                    ( stBind
                        (prim T.PNewSTArray [intLit 2, intLit 10])
                        ( lamE arrN
                            ( stBind
                                (prim T.PWriteSTArray [IR.CVar arrN, intLit 0, intLit 41])
                                ( lamE ignN
                                    ( stBind
                                        (IR.mkApp (IR.CVar helperF) [IR.CVar arrN, IR.CVar envP])
                                        (lamE (name 99308) (IR.mkApp (IR.CVar helperF) [IR.CVar arrN, IR.CVar envP]))
                                    )
                                )
                            )
                        )
                    )
                )
            )
        optimized = O.optimizeChecked crateBody
    case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty False S.empty M.empty M.empty (IR.CApp optimized (intLit 0)) of
      T.Left err -> fail ("Route B 4 end-to-end optimizeChecked ST codegen failed: " ++ H.unpack err)
      T.Right (_, chunks) -> do
        let ir = unlines (map H.unpack chunks)
            splitDefs [] = []
            splitDefs (l : ls)
              | "define " `isPrefixOf` l =
                  let (body, rest) = break (== "}") ls
                   in (l : body) : splitDefs (drop 1 rest)
              | otherwise = splitDefs ls
            defs = splitDefs (lines ir)
            hasWorkerDef = any (\d -> case d of { hdr : _ -> "define private ptr @mlf.st.worker." `isPrefixOf` hdr; [] -> False }) defs
            callerDefs = [d | d <- defs, any ("@mlf_st_new_array" `isInfixOf`) d]
            directWorkerCalls = length [l | d <- callerDefs, l <- d, "call ptr @mlf.st.worker." `isInfixOf` l]
            callerHasLazyExec = any (\d -> any ("call ptr @mlf_execute_st_lazy(" `isInfixOf`) d) callerDefs
        check "Route B 4 full optimizeChecked ST helper keeps 2 direct @mlf.st.worker. calls and 0 @mlf_execute_st_lazy in caller"
          (True, 2, False)
          (hasWorkerDef && not (null callerDefs), directWorkerCalls, callerHasLazyExec)

  -- 5. Identity supply threshold & float budget rollback regressions (P0-1 & P2-1):
  --    (a) maxBound-6 dead worker does not exhaust identity supply;
  --    (b) exact threshold L = 2^62 - 1 boundary observability via optimizeCheckedUnique;
  --    (c) balanced tree T_6 (64 leaves) and 32 vs 33 per-worker / 512 vs 513 per-pass budget rollback.
  do
    let hiA = name (maxBound - 6)
        fN = name 10
        xN = name 11
        gN = name 12
        yN = name 13
        deadTight =
          lamE hiA
            ( letE fN (lamE xN (intLit 1))
                ( letE gN (lamE yN (appE (IR.CVar fN) (IR.CVar hiA)))
                    (intLit 0)
                )
            )
        tightOut = O.optimizeChecked deadTight
    check "Route B 5a maxBound-6 dead worker does not exhaust identity supply" True $
      case tightOut of
        IR.CLam n IR.RepPtr (IR.CInt 0) -> O.nameId n == 0
        _ -> False

    -- 5b: Direct supply threshold L = 4611686018427387903 observability on unique Core.
    let limitL :: H.Int
        limitL = 4611686018427387903
        uA = name 1
        uF = name 2
        uX = name 3
        uG = name 4
        uY = name 5
        deadOne = lamE uA (letE uF (lamE uX (intLit 1)) (letE uG (lamE uY (appE (IR.CVar uF) (IR.CVar uA))) (intLit 0)))
        deadTwo = lamE uA (letE uF (lamE uX (intLit 1)) (letE uG (lamE uY (prim T.PAddInt [appE (IR.CVar uF) (IR.CVar uA), appE (IR.CVar uF) (IR.CVar uA)])) (intLit 0)))
        (_, endAtLm1) = O.runFresh (O.optimizeCheckedUnique deadOne) (limitL - 1)
        (_, endAtL) = O.runFresh (O.optimizeCheckedUnique deadOne) limitL
        (_, endTwoAtLm1) = O.runFresh (O.optimizeCheckedUnique deadTwo) (limitL - 1)
        (_, endTwoAtLm2) = O.runFresh (O.optimizeCheckedUnique deadTwo) (limitL - 2)
    check "Route B 5b supply threshold L: L-1->L (1 float), L->L (skip), L-1 rollback on 2 floats, L-2->L (2 floats)"
      (limitL, limitL, limitL - 1, limitL)
      (endAtLm1, endAtL, endTwoAtLm1, endTwoAtLm2)

    -- 5c: Balanced tree T_6 (64 leaves > 32 worker budget) rolls back cleanly on both live & dead shapes,
    --     and distinct-arg 32 vs 33 per-worker + 512 vs 513 per-pass boundaries are exact.
    let mkBalanced :: H.Int -> IR.CoreExpr -> IR.CoreExpr
        mkBalanced 0 leaf = leaf
        mkBalanced h leaf = prim T.PAddInt [mkBalanced (h - 1) leaf, mkBalanced (h - 1) leaf]
        btE = name 101
        btD = name 102
        btK = name 103
        btW = name 104
        btP = name 105
        btR = name 106
        btLive =
          lamE btE
            ( lamE btD
                ( lamE btK
                    ( letE btW (lamE btP (appE (IR.CVar btE) (IR.CVar btP)))
                        (appE (IR.CVar btK) (lamE btR (mkBalanced 6 (appE (IR.CVar btW) (IR.CVar btD)))))
                    )
                )
            )
        btDead =
          lamE btE
            ( lamE btD
                ( letE btW (lamE btP (appE (IR.CVar btE) (IR.CVar btP)))
                    (letE btK (lamE btR (mkBalanced 6 (appE (IR.CVar btW) (IR.CVar btD)))) (intLit 0))
                )
            )
        (_, btDeadEnd) = O.runFresh (O.optimizeCheckedUnique btDead) 500
        btLiveOpt = O.optimizeChecked btLive
        btVal = evalCore Map.empty btLiveOpt
        btFn = ScopeEvalFn (\x -> ScopeEvalInt (asIntVal x + 1))
        btCall = ScopeEvalFn (\cb -> applyList cb [ScopeEvalInt 0])
        btRes = asIntVal (applyList btVal [btFn, ScopeEvalInt 2, btCall])
    check "Route B 5c balanced T_6 (64 leaves) aborts pre-pass cleanly (0 seed consumed on dead) and preserves live value 192"
      (500 :: H.Int, 192 :: H.Int)
      (btDeadEnd, btRes)

    let mkDistinctSum :: H.Int -> IR.CoreExpr
        mkDistinctSum k =
          let calls = [appE (IR.CVar uF) (var (200 + i)) | i <- [1 .. k]]
           in foldr1 (\a b -> prim T.PAddInt [a, b]) calls
        wrapArgs nArgs body = foldr (\i acc -> lamE (name (200 + i)) acc) body [1 .. nArgs]
        deadDistinct k =
          wrapArgs k (letE uF (lamE uX (intLit 1)) (letE uG (lamE uY (mkDistinctSum k)) (intLit 0)))
        (_, end32) = O.runFresh (O.optimizeCheckedUnique (deadDistinct 32)) 500
        (_, end33) = O.runFresh (O.optimizeCheckedUnique (deadDistinct 33)) 500
    check "Route B 5d per-worker float budget: 32 distinct floats -> 532, 33 -> rollback 500"
      (532 :: H.Int, 500 :: H.Int)
      (end32, end33)

    let mkDeadCallbacks nCbs perCb extra =
          let cbBody i c = lamE (name (700 + i)) (mkDistinctSum c)
              cbs = [cbBody i perCb | i <- [1 .. nCbs]] ++ (if extra > 0 then [cbBody 99 extra] else [])
              deadTree = foldr1 (\a b -> prim T.PAddInt [a, b]) cbs
           in wrapArgs 32 (letE uF (lamE uX (intLit 1)) (letE (name 899) deadTree (intLit 0)))
        (_, end512) = O.runFresh (O.optimizeCheckedUnique (mkDeadCallbacks 16 32 0)) 500
        (_, end513) = O.runFresh (O.optimizeCheckedUnique (mkDeadCallbacks 16 32 1)) 500
    check "Route B 5e per-pass float budget: 512 total floats -> 1012, 513 -> rollback 500"
      (1012 :: H.Int, 500 :: H.Int)
      (end512, end513)

  -- 6. Legacy public entrypoint laziness & demand preservation (P1-1):
  --    scopeSharedCalls, collectScopeCalls, and unowned optimizeLetSharing keep original behavior.
  do
    let bad = name (error "unused public scope binder identity")
        worker = lamE (name 3) (intLit 1)
    check "Route B 6a public scopeSharedCalls leaves bad worker lazy before PAddInt 1 2" 500 $
      snd (O.runFresh (O.scopeSharedCalls True IM.empty (letE bad worker (prim T.PAddInt [intLit 1, intLit 2]))) 500)
    check "Route B 6b public collectScopeCalls leaves bad let binder lazy before leaf" 500 $
      snd (O.runFresh (O.collectScopeCalls (IM.singleton 60 1) IS.empty (letE bad (intLit 1) (intLit 0))) 500)
    patErr <- try (evaluate (snd (O.runFresh (O.scopeSharedCalls True IM.empty (caseE (intLit 0) [IR.CoreAlt (error "pat") (lamE (name 5) (intLit 1))])) 500)))
      :: IO (Either ErrorCall H.Int)
    check "Route B 6c public scopeSharedCalls preserves empty-map case pattern demand" "pat"
      (either (takeWhile (/= '\n') . displayException) show patErr)
    let outer (O.Fresh _) = (1 :: H.Int)
    termErr1 <- try (evaluate (outer (O.scopeSharedCalls True IM.empty (error "term")))) :: IO (Either ErrorCall H.Int)
    termErr2 <- try (evaluate (outer (O.collectScopeCalls IM.empty IS.empty (error "term")))) :: IO (Either ErrorCall H.Int)
    check "Route B 6d public scopeSharedCalls/collectScopeCalls preserve immediate term demand on Fresh match" ("term", "term")
      (either (takeWhile (/= '\n') . displayException) show termErr1, either (takeWhile (/= '\n') . displayException) show termErr2)
    let unownedTerm =
          lamE (name 10)
            ( letE (name 11) (lamE (name 12) (intLit 1))
                (letE (name 13) (lamE bad (intLit 2)) (intLit 0))
            )
    check "Route B 6e unowned optimizeLetSharing leaves unused lambda param ID lazy" 500 $
      snd (O.runFresh (O.optimizeLetSharing True (\_ -> O.freshPure unownedTerm) (intLit 0)) 500)

  -- 7. Deep mixed CLet/CLetRec spines and wide structures (P0-2/P0-3/P0-4 & P1-2):
  --    (a) 2000 live interleaved CLet/CLetRec inside callback;
  --    (b) 300-arity worker with distinct endpoints + 1000-def live CLetRec & 1000-alt CCase INSIDE callback;
  --    (c) direct optimizeCheckedUnique 300-arity vs 299-arity dead-callback seed observability.
  do
    let expensive = name 99600
        d1 = name 99601
        d2 = name 99602
        mapFn = name 99603
        rows = name 99604
        sel = name 99605
        aP = name 99606
        bP = name 99607
        row = name 99608
        selRhs = lamE aP (lamE bP (IR.mkApp (IR.CVar expensive) [IR.CVar aP, IR.CVar bP]))
        leafUse tailV = prim T.PAddInt [IR.mkApp (IR.CVar sel) [IR.CVar d1, IR.CVar d2], tailV]
        -- 7a: 2000 live non-constant interleaved CLet + single-member CLetRec inside callback body
        mkMixed k prev =
          if k <= (0 :: H.Int)
            then leafUse prev
            else
              let n = name (600000 + k)
                  rhs = prim T.PAddInt [prev, intLit 1]
                  k' = k - 1
                  rest = seq k' (mkMixed k' (IR.CVar n))
               in if k `mod` 2 == 0
                    then letRecE [(n, rhs)] rest
                    else letE n rhs rest
        mixedProg =
          lamE expensive
            ( lamE d1
                ( lamE d2
                    ( lamE mapFn
                        ( lamE rows
                            ( letE sel selRhs
                                (IR.mkApp (IR.CVar mapFn) [lamE row (mkMixed 2000 (IR.CVar row)), IR.CVar rows])
                            )
                        )
                    )
                )
            )
        mixedOpt = O.optimizeChecked mixedProg
        (mPs, mBody) = IR.lambdasWithRep mixedOpt
        mExpId = case mPs of (p0, _) : _ -> O.nameId p0; [] -> -1
    check "Route B 7a 2000 live interleaved CLet/CLetRec inside callback hoists sel cleanly"
      (5, 1, 0, False)
      (length mPs, countVar mExpId mBody, insideAnyLam mExpId mBody, hasAnySeq mBody)

    -- 7b: Outer spine has only `sel` (1 < 16 -> registered in arities!), while the 1000-def
    --     live CLetRec and 1000-alt CCase sit INSIDE `\row -> ...`, with distinct endpoints d1/d2.
    let wideParams = [name (610000 + i) | i <- [1 .. 300]]
        wideWorkerRhs = foldr lamE (IR.mkApp (IR.CVar expensive) [IR.CVar (head wideParams), IR.CVar (last wideParams)]) wideParams
        wideArgs300 = IR.CVar d1 : replicate 298 (IR.CVar d1) ++ [IR.CVar d2]
        wideCall = IR.mkApp (IR.CVar sel) wideArgs300
        wRecName i = name (620000 + i)
        wideRecDefs =
          [ (wRecName i, appE (IR.CVar mapFn) (IR.CVar (wRecName (if i == 1 then 1000 else i - 1))))
          | i <- [1 .. 1000]
          ]
        wideAlts =
          [ IR.CoreAlt
              (T.XConstructorPattern (H.literal ("C" ++ show i)) [])
              (if i == 1000 then prim T.PAddInt [wideCall, IR.CVar (wRecName 1000)] else IR.CVar (wRecName 1000))
          | i <- [1 .. 1000]
          ]
        wideProg =
          lamE expensive
            ( lamE d1
                ( lamE d2
                    ( lamE mapFn
                        ( lamE rows
                            ( letE sel wideWorkerRhs
                                (IR.mkApp (IR.CVar mapFn) [lamE row (letRecE wideRecDefs (caseE (IR.CVar row) wideAlts)), IR.CVar rows])
                            )
                        )
                    )
                )
            )
        wideOpt = O.optimizeChecked wideProg
        (wPs, wBody) = IR.lambdasWithRep wideOpt
        (wExpN, wD1N, wD2N) = case wPs of
          (p0, _) : (p1, _) : (p2, _) : _ -> (p0, p1, p2)
          _ -> error "Route B 7b missing outer params"
        wExpectedCall = IR.mkApp (IR.CVar wExpN) [IR.CVar wD1N, IR.CVar wD2N]
        wHoisted = findHoistedLets wExpectedCall wBody
        wHoistedUsed = case wHoisted of
          [(hid, scopeBody)] -> insideAnyLam hid scopeBody == 1
          _ -> False
    check "Route B 7b 300-arity worker (distinct d1/d2) + inner 1000-def CLetRec + 1000-alt CCase hoists exact call"
      (5, 1, 0, True, False)
      (length wPs, countVar (O.nameId wExpN) wBody, insideAnyLam (O.nameId wExpN) wBody, wHoistedUsed, hasAnySeq wBody)

    -- 7c: Direct optimizeCheckedUnique 300-arity vs 299-arity dead-callback proof (no false green from commonCalls/DCE).
    let wDeadParams = [name (1000 + i) | i <- [1 .. 300]]
        wDeadWorker = foldr lamE (IR.mkApp (var 1) [IR.CVar (head wDeadParams), IR.CVar (last wDeadParams)]) wDeadParams
        wDeadFullArgs = var 2 : replicate 298 (var 2) ++ [var 3]
        wDeadUnderArgs = var 2 : replicate 297 (var 2) ++ [var 3]
        mkDeadWide args =
          lamE (name 1)
            ( lamE (name 2)
                ( lamE (name 3)
                    ( letE (name 4) wDeadWorker
                        (letE (name 5) (lamE (name 6) (IR.mkApp (var 4) args)) (intLit 0))
                    )
                )
            )
        (_, endWide300) = O.runFresh (O.optimizeCheckedUnique (mkDeadWide wDeadFullArgs)) 5000
        (_, endWide299) = O.runFresh (O.optimizeCheckedUnique (mkDeadWide wDeadUnderArgs)) 5000
    check "Route B 7c direct optimizeCheckedUnique 300-arity dead call consumes 1 seed, 299-arity consumes 0"
      (5001 :: H.Int, 5000 :: H.Int)
      (endWide300, endWide299)

run :: IO ()
run = earlyScopeSharedCallsChecks >> localSlotChecks >> useBitsChecks >> sparseOptimizeChecks >> wave3OptimizeChecks >> pr460TailWrapperChecks >> prB3b1StrictDemandFusedChecks >> step3b1aNewtypeErasureChecks >> step3a1aCurryCollapseChecks >> p2aChecks >> wave6aChecks >> wave5bChecks >> wave4cChecks >> wave4b1DirectIOAndSTJoinChecks >> wave4aChecks >> m25bV2AstraAuditChecks >> stToIOJoinPureChecks >> m2CodegenChecks >> writeIntArrayZeroWbChecks >> directExportWorkerPromotionChecks >> branchDemandChecks >> staticStringExportChecks >> cprResultChecks >> checkedSpineChecks >> intMapProjectionChecks >> buildHelperChecks >> demandedApplicationChecks >> multiApplyChecks >> factoryCacheChecks >> freeNameChecks >> checkedWitnessChecks >> fieldListChecks >> fieldRecordChecks >> privateCaptureChecks >> mergeChecks >> entryChecks >> captureChecks >> demandFixedChecks

main :: IO ()
main = run >> putStrLn "LLVM ordered demand and capture controls passed"
