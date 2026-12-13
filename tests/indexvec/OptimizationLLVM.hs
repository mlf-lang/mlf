{-# LANGUAGE OverloadedStrings #-}
module OptimizationLLVM (run, main) where

import Control.Monad (forM_, unless)
import Control.Exception (ErrorCall, displayException, evaluate, try)
import qualified Bootstrap.LLVM.StrictFields as Fields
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
import qualified Bootstrap.LLVM.Optimize as O
import qualified Bootstrap.LLVM.ConstructorFacts as CF
import qualified Bootstrap.LLVM.ScalarHint as SH
import qualified Bootstrap.LLVM.WorkerWrapper as WW
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.Set as S
import qualified Bootstrap.Types as T
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Syntax as X
import qualified MLF.Host.Base as H

check :: (Eq a, Show a) => String -> a -> a -> IO ()
check label expected actual = unless (expected == actual) $
  fail (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

name :: H.Int -> T.XName
name i = T.XName i "same spelling"

var :: H.Int -> T.XErased
var = T.XEVar . name

prim :: T.Primitive -> [T.XErased] -> T.XErased
prim p = foldl T.XEApp (T.XEPrimitive p)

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

reference :: Map.Map H.Int A.WorkerFunction -> Map.Map H.Int Prefix -> T.XErased -> Prefix
reference = referenceWith M.empty

referenceWith :: T.Map H.String (H.Int, H.Int) -> Map.Map H.Int A.WorkerFunction -> Map.Map H.Int Prefix -> T.XErased -> Prefix
referenceWith families fs local term = case term of
  T.XEVar n | Map.member (O.nameId n) fs -> ([], True)
            | otherwise -> Map.findWithDefault ([n], True) (O.nameId n) local
  T.XEAbs _ _ -> ([], True)
  T.XEInt _ -> ([], True)
  T.XEDouble _ -> ([], True)
  T.XEBool _ -> ([], True)
  T.XEString _ -> ([], True)
  T.XEPrimitive _ -> ([], True)
  T.XEConstructor _ -> ([], True)
  T.XEEvidenceHole _ -> ([], False)
  T.XELet n rhs body -> referenceWith families fs (Map.insert (O.nameId n) (go rhs) local) body
  T.XELetRec bindings body -> referenceWith families fs
    (foldr (\(n, _) -> Map.insert (O.nameId n) ([], False)) local bindings) body
  T.XECase subject [] -> barrier (go subject)
  T.XECase subject [T.XErasedAlternative (T.XDefaultPattern binder) body] -> case binder of
    T.Nothing -> go body
    T.Just n -> referenceWith families fs (Map.insert (O.nameId n) (go subject) local) body
  T.XECase subject alts ->
    let headP = go subject
        armPrefix (T.XErasedAlternative pat body) =
          let local' = case pat of
                T.XConstructorPattern _ fields ->
                  foldl (\m f -> case f of { T.Just n -> Map.insert (O.nameId n) ([], False) m; T.Nothing -> m }) local fields
                T.XDefaultPattern (T.Just n) -> Map.insert (O.nameId n) ([], True) local
                T.XDefaultPattern T.Nothing -> local
          in referenceWith families fs local' body
    in if A.isExhaustiveCase families alts
       then branchMerge headP (map armPrefix alts)
       else barrier headP
  T.XEApp _ _ -> application term []
  where
    go = referenceWith families fs local
    application (T.XEApp f arg) args = application f (arg:args)
    application (T.XEPrimitive T.PIfThenElse) [condition, yes, no] =
      branchMerge (go condition) [go yes, go no]
    application (T.XEPrimitive T.PSeq) [first, next] = merge (go first) (go next)
    application (T.XEPrimitive p) args
      | fromIntegral (length args) < P.primitiveArity p = ([], True)
      | fromIntegral (length args) /= P.primitiveArity p || not (P.primitiveStrict p) = ([], False)
      | otherwise = let prefix = foldr (merge . go) ([], True) args in
          if total p then prefix else barrier prefix
    application (T.XEConstructor _) _ = ([], True)
    application (T.XEVar n) args = case Map.lookup (O.nameId n) fs of
      Nothing -> barrier (go (T.XEVar n))
      Just worker
        | length args < length (A.parameters worker) -> ([], True)
        | length args /= length (A.parameters worker) -> ([], False)
        | otherwise -> foldr (merge . selected worker args)
            ([], A.demandComplete (A.entrySummary worker)) (A.entryOrder worker)
    application f _ = barrier (go f)
    selected worker args n = case find ((== O.nameId n) . O.nameId . fst) (zip (A.parameters worker) args) of
      Just (_, arg) -> go arg
      Nothing | O.nameId n `elem` map O.nameId (A.captures worker) -> go (T.XEVar n)
              | otherwise -> ([], False)
    total p = case p of
      T.PAddInt -> True
      T.PSubInt -> True
      T.PAndInt -> True
      T.PEqInt -> True
      T.PLtInt -> True
      _ -> False

mergeChecks :: IO ()
mergeChecks = do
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
      defaultCase n rhs body = T.XECase rhs [T.XErasedAlternative (T.XDefaultPattern n) body]
      atoms = [var 1, var 2, var 99, T.XEInt 0, T.XEDouble 1, T.XEBool True, T.XEString "text",
               T.XEPrimitive T.PSeq, T.XEConstructor "Pair", T.XEEvidenceHole 1, T.XEAbs (name 1) (var 2)]
      forms = atoms ++ concat
        [[add a b, divide a b, prim T.PSeq [a,b], prim T.PIfThenElse [a,b,var 4],
          T.XELet (name 1) a b, T.XELetRec [(name 1,a)] b,
          defaultCase T.Nothing a b, defaultCase (T.Just (name 1)) a b,
          T.XECase a [], T.XECase a [T.XErasedAlternative (T.XConstructorPattern "Pair" []) b],
          T.XEApp (var 11) a, T.XEApp a b, foldl T.XEApp (var 99) [a,b],
          T.XEApp (var 99) a, foldl T.XEApp (var 99) [a,b,var 4], T.XEApp (var 100) a,
          prim T.PAddInt [a], prim T.PAddInt [a,b,var 4], prim T.PIOReturn [a],
          T.XEApp (T.XEConstructor "Pair") a] | a <- atoms, b <- atoms]
      verify term = do
        check "general entry-demand agrees with the list contract"
          (observe (reference hostFs Map.empty term)) (observe (actual (A.entryDemand fs M.empty term)))
        verifySuffix term (A.letBodyDemands fs term)
      verifySuffix term (A.LetDemands demand rest) = do
        check "every cached lexical suffix agrees with the independent contract"
          (observe (reference hostFs Map.empty term)) (observe (actual demand))
        case (term,rest) of
          (T.XELet _ _ body,T.Just next) -> verifySuffix body next
          (T.XELet _ _ _,_) -> fail "cached let suffix is missing"
          (_,T.Nothing) -> pure ()
          _ -> fail "cached let suffix extends past the spine"
      wrappers term = [term, add term (var 4), add (var 4) term,
                       T.XELet (name 1) term (add (var 1) (add (var 2) (var 1))),
                       T.XELet (name 1) term (T.XELet (name 2) (var 1) (add (var 2) (var 1)))]
  mapM_ verify (concatMap wrappers forms)
  let ids d = map O.nameId (A.demandNames d)
      variables = map var [1..4096]
      balanced [] = T.XEInt 0
      balanced [x] = x
      balanced xs = let (left,right) = splitAt (length xs `div` 2) xs in add (balanced left) (balanced right)
  forM_ [balanced variables, foldl add (T.XEInt 0) variables, foldr add (T.XEInt 0) variables] $ \term ->
    check "large balanced and skewed demands retain source order" [1..4096] (ids (A.entryDemand M.empty M.empty term))
  -- Each alias has two references to the preceding summary. Expanding the
  -- summary as a plain tree would require 2^256 leaves for two final names.
  let depth = 256
      chain bind first = foldr (\i body -> bind (name (1000+i))
          (if i == 1 then first else add (var (999+i)) (var (999+i))) body)
        (var (1000+depth)) [1..depth]
      bindDefault n rhs body = defaultCase (T.Just n) rhs body
  forM_ [T.XELet, bindDefault] $ \bind -> do
    check "shared let and default-case alias summaries stay finite and ordered" [1,2]
      (ids (A.entryDemand M.empty M.empty (chain bind (add (var 1) (var 2)))))
    forM_ [(add (T.XEInt 1) (T.XEInt 2), True), (divide (T.XEInt 1) (T.XEInt 0), False)] $ \(first, complete) ->
      check "closed shared aliases retain empty prefixes without expanding the DAG"
        (observe ([], complete))
        (observe (actual (A.entryDemand M.empty M.empty (chain bind first))))

-- A deliberately unindexed capture fixed point: recompute every lexical
-- free set and every worker on every round. The oracle uses host Set/Map and
-- does not rely on captureIndexed, neededFree or the production worklist.
free :: T.XErased -> Set.Set H.Int
free term = case term of
  T.XEVar n -> Set.singleton (O.nameId n)
  T.XEAbs n body -> Set.delete (O.nameId n) (free body)
  T.XEApp f arg -> Set.union (free f) (free arg)
  T.XELet n rhs body -> Set.union (free rhs) (Set.delete (O.nameId n) (free body))
  T.XELetRec bindings body -> Set.difference (Set.unions (free body:map (free . snd) bindings))
    (Set.fromList (map (O.nameId . fst) bindings))
  T.XECase subject alternatives -> Set.unions (free subject:map arm alternatives)
  _ -> Set.empty
  where
    arm (T.XErasedAlternative pattern body) = Set.difference (free body) (Set.fromList (bound pattern))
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
      pair a b = T.XEApp a b
      fixtures =
        [[worker i [] (var (if i == 64 then 1000 else i+1)) | i <- [1..64]],
         [worker 1 [] (pair (var 2) (var 3)), worker 2 [] (var 4), worker 3 [] (var 4), worker 4 [] (var 1000)],
         [worker 1 [] (pair (var 2) (var 1000)), worker 2 [] (pair (var 3) (var 1001)), worker 3 [] (var 1)],
         [worker 1 [] (var 2), worker 2 [1000] (pair (var 1) (var 1000)), worker 3 [] (var 1001)],
         [worker 1 [10] (T.XELet (name 12) (var 11) (pair (var 12) (var 10))),
          worker 2 [] (T.XECase (var 1) [T.XErasedAlternative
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
      call i = foldl T.XEApp (var i)
      chain n = [worker i [-i] (if i == n then var (-i) else call (i+1) [var (-i)]) | i <- [1..n]]
      -- g is bound inside the caller, so a free-variable index misses its edge.
      nested = T.XELet (name 2) (T.XEAbs (name 102) (var 102)) (call 2 [var 101])
      subject term = T.XECase term [T.XErasedAlternative (T.XDefaultPattern (T.Just (name 800))) (var 800)]
      cap hint = T.XName 900 hint
      seeded i body captured = (name i, A.WorkerFunction [name (-i)] body captured
                                 (S.singleton (name 555)) (A.EntryDemand [cap "old"] True))
      captures = [seeded 3 (T.XEVar (cap "new")) [cap "new"],
                  seeded 2 (call 3 [var (-2)]) [cap "outer"],
                  seeded 1 (call 2 [var (-1)]) [cap "outer"]]
      unused = error "worker demand forced an unused AST subtree"
      lazyWorkers =
        [worker 1 [101] (T.XELet (name 801) unused (var 101)),
         worker 2 [] (call 3 [unused]), worker 3 [301] (T.XEInt 0),
         worker 4 [] (prim T.PSeq [T.XEEvidenceHole 1,unused]),
         worker 5 [] (prim T.PIfThenElse [T.XEEvidenceHole 1,unused,unused]),
         worker 6 [] (T.XEApp (T.XEConstructor "Box") unused),
         worker 7 [] (prim T.PAddInt [unused]),
         worker 8 [] (T.XECase unused [T.XErasedAlternative (T.XDefaultPattern T.Nothing) (T.XEInt 0)]),
         worker 9 [] (call 9000 [unused])]
      fixtures =
        [[], chain 1, chain 48, lazyWorkers, [worker 1 [101] nested, worker 2 [102] (var 102)],
         [worker 1 [101,102] (T.XELet (name 801) (call 3 [var 101]) (call 2 [var 801, var 102])),
          worker 2 [201,202] (call 4 [var 202,var 201]),
          worker 3 [301] (subject (call 5 [var 301])),
          worker 4 [401,402] (prim T.PAddInt [var 401,var 402]), worker 5 [501] (var 501)],
         [worker 1 [101,102] (prim T.PSeq [var 101,call 2 [var 102,var 101]]),
          worker 2 [201,202] (prim T.PSeq [var 201,call 1 [var 202,var 201]])],
         [worker 1 [101] (call 2 [var 101]), worker 2 [201] (call 3 [var 201]),
          worker 3 [301] (T.XEInt 1), worker 4 [] (call 1 []),
          worker 5 [] (call 1 [T.XEInt 0,T.XEInt 0])],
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
  let boxed t = T.XEApp (T.XEConstructor "Box") t
      multiply a b = prim T.PMulInt [a,b]
      ir term = case Codegen.generate (M.fromList H.v_compareString [("Box",(17,1))]) term of
        T.Left why -> fail (H.unpack why)
        T.Right (_,chunks) -> pure (unlines (map H.unpack chunks))
      one = T.XEAbs (name 1) (boxed (multiply (var 1) (var 1)))
      two = T.XEAbs (name 1) (T.XEAbs (name 2) (boxed (multiply (var 1) (var 2))))
      reusableOne = T.XEAbs (name 1) (T.XEAbs (name 2) (multiply (var 1) (var 2)))
      reusableTwo = T.XEAbs (name 1) (T.XEAbs (name 2) (T.XEAbs (name 3) (multiply (multiply (var 1) (var 2)) (var 3))))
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
      bare c = ev (T.XEConstructor c)
      app c arg = ev (T.XEApp (T.XEConstructor c) arg)
      facts = Fields.run True arities M.empty
      rows m = [(H.unpack k,vs) | (k,vs) <- M.toAscList m]
      failed label expected m = do
        result <- try (evaluate (M.size m)) :: IO (Either ErrorCall H.Int)
        case result of
          Left e -> check label expected (takeWhile (/= '\n') (displayException e))
          Right _ -> fail (label ++ ": expected a failure")
  check "strict fields meet across saturated sites and escape at partial applications"
    [("Base",[True]),("K",[False]),("P",[False,False]),("Z",[])]
    (rows (facts initial [app "K" (T.XEInt 1),app "K" (var 4),app "P" (T.XEInt 7),bare "Z"]))
  check "long streams of identical constructor escapes preserve incoming fields"
    [("Base",[True]),("K",[False])] (rows (facts initial (replicate 400000 (bare "K"))))
  failed "the outer bare constructor inspects its arity first" "second arity"
    (facts (error "incoming facts") [bare "Bad1",bare "Bad2"])
  failed "a remaining work item is demanded before collecting bare arities" "work tail"
    (facts (error "incoming facts") (bare "Bad1" : error "work tail"))
  failed "a saturated site's arity is checked before the work tail" "first arity"
    (facts (error "incoming facts") (app "Bad1" (T.XEInt 1) : error "work tail"))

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
  let application a b = T.XEApp (var a) (var b)
      leaf = T.XEInt 0
      alternative i = T.XErasedAlternative (T.XDefaultPattern (T.Just (name i)))
      samples = [T.XEApp (application 1 2) (application 3 4),
                 T.XEAbs (name 1) (T.XEApp (application 1 2) (var 3)),
                 T.XELet (name 1) (application 1 2) (application 1 3),
                 T.XELetRec [(name 1,application 2 3),(name 2,application 1 4)] (application 1 5),
                 T.XECase (application 3 4) [alternative 3 (application 3 5),alternative 5 leaf],
                 foldl T.XEApp (var 1) (replicate 80 leaf ++ [application 3 4]),
                 foldr T.XEApp (application 3 4) (replicate 80 leaf)]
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
      pair a b = T.XEApp (application 3 a) (var b)
      triple = foldl T.XEApp (T.XEConstructor "K") (replicate 3 (var x))
      queued = T.XELet (name y) triple (pair y y)
      mutual = T.XELetRec [(name u,application v x),(name v,application u x)] (pair u v)
      cases =
        [ ("two queued triples", queued, [(x,(6,4,True))])
        , ("replaced free variable", T.XELet (name x) leaf queued, [(x,(0,0,False))])
        , ("outer argument", application x y, [(x,(1,1,False))])
        , ("bound argument", T.XEAbs (name y) (application x y), [(x,(1,1,True))])
        , ("recursive group", mutual, [(u,(0,0,False)),(v,(0,0,False)),(x,(2,2,True))])
        ]
  forM_ cases $ \(label,term,expected) -> do
    let (O.CheckedSpine _ _ _ stats _,_) = O.runFresh (O.passSpineChecked term) 100
    forM_ expected $ \(i,want) -> do
      let query = T.XName i "different hint"
      check (label ++ " at " ++ show i) want
        (O.statsExactCount stats query, O.statsCount stats query, O.statsWitness stats query)

freeNameChecks :: IO ()
freeNameChecks = do
  let first = T.XEVar (T.XName 7 "first")
      later = T.XEVar (T.XName 7 "later")
      rows names = [(key,H.unpack hint) | (key,T.XName _ hint) <- IM.toList names]
      names = O.applicationFree IS.empty IM.empty
      left = foldl T.XEApp first (replicate 80000 later)
      right = foldr T.XEApp first (replicate 80000 later)
      scoped = T.XELet (name 7) first (T.XECase later
        [T.XErasedAlternative (T.XDefaultPattern (T.Just (name 8))) (T.XEApp (var 8) (var (-5)))])
      recursive = T.XELetRec [(name 2,T.XEApp later (var 2))] first
  check "a deep left application keeps its first free representative" [(7,"first")] (rows (names left))
  check "a deep right application keeps its first free representative" [(7,"later")] (rows (names right))
  check "let and pattern scopes retain the free names outside them" [(-5,"same spelling"),(7,"first")]
    (rows (names scoped))
  check "a recursive let visits its body before collecting binding names" [(7,"first")] (rows (names recursive))
  check "an incoming representative survives duplicate names" [(7,"incoming")]
    (rows (O.applicationFree IS.empty (IM.singleton 7 (T.XName 7 "incoming")) recursive))
  let bad = T.XEApp (error "earlier shape") (error "later shape")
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
  let refs = foldl T.XEApp (var 901)
      named (T.XName i hint) = (i, H.unpack hint)
      children tree = case O.useChildren tree of
        O.UseLeaf -> ([], [])
        O.UseAbs n b -> ([n], [b])
        O.UseApp f a -> ([], [f,a])
        O.UseLet n v b -> ([n], [v,b])
        O.UseRec vs b -> (map fst vs, map snd vs ++ [b])
        O.UseCase x as -> (concatMap (X.patternNames . fst) as, x : map snd as)
      inventory tree =
        let (ns,cs) = children tree
            counts = [(named n, k) | (n,k) <- M.toList (O.useCounts tree)]
            (vs,bits) = case O.useTerm tree of
              T.XEDouble d -> ([], [castDoubleToWord64 d])
              T.XEVar n -> ([n], [])
              _ -> ([], [])
        in (map named (ns ++ vs), bits, counts) : concatMap inventory cs
      volatile = T.XELetRec [(name 71,T.XEAbs (name 72) (var 72))]
                   (refs (replicate 20 (var 71)))
      shape width hint bits =
        let outer = T.XName 51 "outer"
            inner = T.XName 51 hint
            payload = T.XEDouble (castWord64ToDouble bits)
            rhs i = T.XEAbs outer (T.XECase (var 900)
              [T.XErasedAlternative (T.XConstructorPattern "K" [T.Just inner])
                 (refs (replicate 40 (T.XEVar inner) ++ [T.XEInt i, payload])),
               T.XErasedAlternative (T.XDefaultPattern T.Nothing) (T.XEVar outer)])
            row i b | i == 0 = T.XELet (name i) volatile b
                    | odd i = T.XELetRec [(name i, rhs i)] b
                    | otherwise = T.XELet (name i) (rhs i) b
            body = foldr row (refs (concat [[var i,var i] | i <- [0..width-1]])) [0..width-1]
        in T.XEAbs (name 800) (T.XEAbs (name 801) body)
      comparePass prev seed t = do
        let (expected,end) = O.runFresh (O.passOwnedFor True t) seed
            ((actualTree,cache),end') = O.runFresh (O.cachedDeclarationPass prev IM.empty t) seed
        check "factory cache preserves fresh allocation" end end'
        check "factory cache preserves erased terms" True (O.sameStableInput (O.useTerm expected) (O.useTerm actualTree))
        check "factory cache preserves names, float bits and use counts" (inventory expected) (inventory actualTree)
        pure cache
      atom n = T.XEApp (T.XEConstructor "Box") n
      wrappers = [id, atom, \f -> T.XELet (name 999) f (atom (var 999))]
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
  let apply = T.XEApp
      bind body = T.XEAbs (name 0) (T.XEAbs (name 1) body)
      unknown = apply (var 0) (var 1)
      boxed = apply (T.XEConstructor "Box") unknown
      ir term = case Codegen.generate (M.fromList H.v_compareString [("Box",(17,1))]) term of
        T.Left why -> fail (H.unpack why)
        T.Right (_,chunks) -> pure (unlines (map H.unpack chunks))
      demanded = "call ptr @mlf.force.application("
      allocated = "call ptr @mlf.application.inline("
  single <- ir (bind unknown)
  double <- ir (bind (apply unknown (var 1)))
  suspended <- ir (bind boxed)
  literal <- ir (T.XEInt 42)
  branch <- ir (bind (T.XECase (var 0)
    [T.XErasedAlternative (T.XConstructorPattern "Box" [T.Just (name 2)]) (apply (var 1) (var 2))]))
  check "a selected callback can return its next application to the forcing loop" True
    (isInfixOf allocated branch && not (isInfixOf demanded branch))
  check "a demanded unknown call uses the closure entry" True (isInfixOf demanded single)
  check "demanded application fast-paths CLOSURE_MULTI (tag 41) alongside CLOSURE (tag 5)" True
    ("icmp eq i32 %tag, 5" `isInfixOf` single && "icmp eq i32 %tag, 41" `isInfixOf` single)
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
      sumVars [] = T.XEInt 0
      lams ids body = foldr (T.XEAbs . name) body ids
      apps f xs = foldl T.XEApp f xs
      ir term = case Codegen.generatePreparedProgram True S.empty M.empty M.empty term of
        T.Left why -> fail (H.unpack why)
        T.Right (_,chunks) -> pure (unlines (map H.unpack chunks))
      irBox term = case Codegen.generatePreparedProgram True S.empty (M.fromList H.v_compareString [("Box",(17,1))]) M.empty term of
        T.Left why -> fail (H.unpack why)
        T.Right (_,chunks) -> pure (unlines (map H.unpack chunks))
      -- 1. Escaping 2/3/4-arg workers emit CLOSURE_MULTI with { i64, ptr } descriptor and register trampoline.
      worker2 = lams [1] (T.XELet (name 20) (lams [30,31] (var 1)) (var 20))
      worker4 = lams [1,2]
        (T.XELet (name 20) (lams [30,31,32,33] (var 32)) (var 20))
      -- 2. 1-arg and 5-arg workers stay on @mlf_closure without @mlf_closure_multi.
      worker1 = lams [1] (T.XELet (name 20) (lams [30] (sumVars [1,30])) (var 20))
      worker5 = lams [1] (T.XELet (name 20) (lams [30,31,32,33,34] (sumVars [1,30,31,32,33,34])) (var 20))
      -- 3. Anonymous multi-arg XEAbs within arity 2..4 and width <= 1 emits CLOSURE_MULTI;
      -- wider captures (width >= 2) or arity >= 5 stay on @mlf_closure.
      anon2 = lams [1,2] (add (var 1) (var 2))
      anon2Cap1 = T.XEAbs (name 1) (T.XEApp (T.XEConstructor "Box") (lams [2,3] (sumVars [1,2,3])))
      anon2Cap2 = T.XEAbs (name 1) (T.XELet (name 2) (add (var 1) (T.XEInt 1)) (lams [3,4] (sumVars [1,2,3,4])))
      anon5 = lams [1,2,3,4,5] (sumVars [1,2,3,4,5])
      -- 4. Demanded 1/2/3/4/6-arg generic calls use register mlf_apply1..4 (no alloca / mlf_apply_n).
      call1 = lams [1,2] (apps (var 1) [var 2])
      call2 = lams [1,2,3] (apps (var 1) [var 2, var 3])
      call3 = lams [1,2,3,4] (apps (var 1) [var 2, var 3, var 4])
      call4 = lams [1,2,3,4,5] (apps (var 1) [var 2, var 3, var 4, var 5])
      call6 = lams [1..7] (apps (var 1) (map var [2..7]))
      -- 5. Suspended multi-arg call in a constructor field stays lazy via @mlf_application.
      suspended2 = lams [1,2,3] (T.XEApp (T.XEConstructor "Box") (apps (var 1) [var 2, var 3]))
  wide <- ir (T.XEAbs (name 1) (T.XELet (name 2) (add (var 1) (T.XEInt 1)) (T.XELet (name 20) (lams [30,31] (prim T.PIfThenElse [prim T.PEqInt [var 30,T.XEInt 0],var 1,var 2])) (var 20))))
  wide3 <- ir (T.XEAbs (name 1) (T.XELet (name 2) (add (var 1) (T.XEInt 1)) (T.XELet (name 20) (lams [30,31,32] (prim T.PIfThenElse [prim T.PEqInt [var 30,T.XEInt 0],var 1,var 2])) (var 20))))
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
  check "4-arg capture-free escaping worker emits static .rodata CLOSURE_MULTI constant with align 16" True
    ("private local_unnamed_addr constant { i32, i32, ptr, ptr, ptr } { i32 41, i32 0, ptr @mlf.curry." `isInfixOf` w4 &&
     ", ptr null, ptr @mlf.multi.desc." `isInfixOf` w4 &&
     "}, align 16" `isInfixOf` w4 &&
     not ("call ptr @mlf_closure_multi(" `isInfixOf` w4) &&
     not ("call ptr @mlf.closure.multi.inline(" `isInfixOf` w4) &&
     "private unnamed_addr constant { i64, ptr } { i64 4, ptr @mlf.multi." `isInfixOf` w4 &&
     "(ptr %env, ptr %a0, ptr %a1, ptr %a2, ptr %a3) noinline {" `isInfixOf` w4 &&
     not ("{ i64 3, ptr @mlf.multi." `isInfixOf` w4) &&
     not ("{ i64 2, ptr @mlf.multi." `isInfixOf` w4))
  let entries output = [takeWhile (/= "}") body | body@(start:_) <- tails (lines output),
                        "define private ptr @mlf.multi." `isPrefixOf` start]
  let chooseLast = prim T.PIfThenElse [prim T.PEqInt [var 33,T.XEInt 0],var 1,T.XEInt 7]
      forceStackArg = lams [1] (T.XELet (name 20) (lams [30,31,32,33] chooseLast) (var 20))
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
  check "1-arg 1-capture escaping worker stays on direct-env @mlf.closure.inline without @mlf_env_new(1)" True
    (not ("call ptr @mlf_closure_multi(" `isInfixOf` w1) &&
     not ("call ptr @mlf.closure.multi.inline(" `isInfixOf` w1) &&
     "call ptr @mlf.closure.inline(" `isInfixOf` w1 &&
     not ("call ptr @mlf_env_new(i64 1)" `isInfixOf` w1))
  check "5-arg 1-capture escaping worker avoids @mlf.closure.chain on width=1 direct env" True
    (not ("call ptr @mlf_closure_multi(" `isInfixOf` w5) &&
     not ("call ptr @mlf.closure.multi.inline(" `isInfixOf` w5) &&
     not ("call ptr @mlf_env_new(i64 1)" `isInfixOf` w5) &&
     not ("@mlf.closure.chain(ptr %env, ptr %arg, i64 1," `isInfixOf` w5))
  check "0-capture 2-arg anonymous XEAbs emits static .rodata CLOSURE_MULTI constant with align 16" True
    ("private local_unnamed_addr constant { i32, i32, ptr, ptr, ptr } { i32 41, i32 0, ptr @mlf.code." `isInfixOf` a2 &&
     ", ptr null, ptr @mlf.multi.desc." `isInfixOf` a2 &&
     "}, align 16" `isInfixOf` a2 &&
     not ("call ptr @mlf_closure_multi(" `isInfixOf` a2) &&
     not ("call ptr @mlf.closure.multi.inline(" `isInfixOf` a2) &&
     not ("call ptr @mlf_env_new(i64 1)" `isInfixOf` a2) &&
     "private unnamed_addr constant { i64, ptr } { i64 2, ptr @mlf.code." `isInfixOf` a2)
  check "1-capture 2-arg anonymous XEAbs emits direct-env @mlf.closure.multi.inline with musttail entry and zero load from %env" True
    ("call ptr @mlf.closure.multi.inline(" `isInfixOf` a2c1 &&
     not ("call ptr @mlf_env_new(i64 1)" `isInfixOf` a2c1) &&
     case entries a2c1 of
       [body] -> any ("musttail call ptr @mlf.code." `isInfixOf`) body &&
                 not (any ("getelementptr i8, ptr %env" `isInfixOf`) body)
       _ -> False)
  check "2-capture anonymous XEAbs stays on ordinary/compact closure" False
    ("call ptr @mlf_closure_multi(" `isInfixOf` a2c2 || "call ptr @mlf.closure.multi.inline(" `isInfixOf` a2c2)
  check "5-arg 0-capture anonymous XEAbs emits static .rodata CLOSURE constant and preserves width=0 closure chain" True
    ("private local_unnamed_addr constant { i32, i32, ptr, ptr, i64 } { i32 5, i32 0, ptr @mlf.code." `isInfixOf` a5 &&
     ", ptr null, i64 0 }, align 16" `isInfixOf` a5 &&
     "@mlf.closure.chain(ptr %env, ptr %arg, i64 0," `isInfixOf` a5 &&
     not ("call ptr @mlf_closure_multi(" `isInfixOf` a5) &&
     not ("call ptr @mlf.closure.multi.inline(" `isInfixOf` a5))
  anon5Cap1 <- irBox (T.XEAbs (name 1) (T.XEApp (T.XEConstructor "Box") (lams [2,3,4,5,6] (sumVars [1,2,3,4,5,6]))))
  check "5-arg 1-capture anonymous XEAbs excludes width=1 from @mlf.closure.chain and skips @mlf_env_new(1)" True
    (not ("@mlf.closure.chain(ptr %env, ptr %arg, i64 1," `isInfixOf` anon5Cap1) &&
     not ("call ptr @mlf_env_new(i64 1)" `isInfixOf` anon5Cap1))
  anon1Zero <- ir (T.XEAbs (name 1) (add (var 1) (T.XEInt 1)))
  check "1-arg 0-capture anonymous XEAbs emits static .rodata CLOSURE constant without @mlf.closure.inline" True
    ("private local_unnamed_addr constant { i32, i32, ptr, ptr, i64 } { i32 5, i32 0, ptr @mlf.code." `isInfixOf` anon1Zero &&
     ", ptr null, i64 0 }, align 16" `isInfixOf` anon1Zero &&
     not ("call ptr @mlf_closure(" `isInfixOf` anon1Zero) &&
     not ("call ptr @mlf.closure.inline(" `isInfixOf` anon1Zero))
  worker2Zero <- ir (T.XELet (name 20) (lams [30,31] (add (var 30) (var 31))) (var 20))
  check "0-capture 2-arg worker emits static .rodata CLOSURE_MULTI and direct 0->1 curry without @mlf_env_new(1)" True
    ("private local_unnamed_addr constant { i32, i32, ptr, ptr, ptr } { i32 41, i32 0, ptr @mlf.curry." `isInfixOf` worker2Zero &&
     ", ptr null, ptr @mlf.multi.desc." `isInfixOf` worker2Zero &&
     "}, align 16" `isInfixOf` worker2Zero &&
     "call ptr @mlf.closure.inline(ptr @mlf.curry." `isInfixOf` worker2Zero &&
     ", ptr %arg)" `isInfixOf` worker2Zero &&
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
  let refs = foldl T.XEApp (var 901)
      named (T.XName i hint) = (i, H.unpack hint)
      children tree = case O.useChildren tree of
        O.UseLeaf -> ([], [])
        O.UseAbs n b -> ([n], [b])
        O.UseApp f a -> ([], [f, a])
        O.UseLet n v b -> ([n], [v, b])
        O.UseRec vs b -> (map fst vs, map snd vs ++ [b])
        O.UseCase x as -> (concatMap (X.patternNames . fst) as, x : map snd as)
      inventory tree =
        let (ns, cs) = children tree
            counts = [(named n, k) | (n, k) <- M.toList (O.useCounts tree)]
            (vs, bits) = case O.useTerm tree of
              T.XEDouble d -> ([], [castDoubleToWord64 d])
              T.XEVar n -> ([n], [])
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
      smallBranchingLam = T.XEAbs (name 301) (T.XECase (var 900)
        [T.XErasedAlternative (T.XConstructorPattern "K" []) (var 901),
         T.XErasedAlternative (T.XDefaultPattern T.Nothing) (var 301)])
      -- 2. Shared lambda hitting specializeSharedValue Nothing (ordinary) and Just (constant arg).
      ordinarySharedLam = T.XEAbs (name 302) (prim T.PAddInt [var 302, prim T.PMulInt [var 302, T.XEInt 3]])
      specializableLam = T.XEAbs (name 303) (T.XEAbs (name 304)
        (prim T.PAddInt [T.XEApp (var 303) (var 304), T.XEApp (var 303) (T.XEInt 5)]))
      -- 3. Let-floated RHS (UseLet) + singleton XELetRec + mutually recursive XELetRec + single-use IO/branch/pure.
      floatedRhs = T.XELet (name 401) (prim T.PAddInt [var 900, T.XEInt 1])
                     (prim T.PMulInt [var 401, var 401])
      ioVal = prim T.PIOReturn [prim T.PAddInt [var 900, T.XEInt 2]]
      branchOnlyVal = prim T.PAddInt [var 900, T.XEInt 3]
      sinkableVal = prim T.PAddInt [var 900, T.XEInt 4]
      interleaved =
        T.XELet (name 1) smallBranchingLam $
        T.XELet (name 2) floatedRhs $
        T.XELetRec [(name 3, T.XEAbs (name 31) (T.XEApp (var 3) (var 31)))] $
        T.XELet (name 4) ordinarySharedLam $
        T.XELet (name 5) specializableLam $
        T.XELetRec [(name 6, T.XEAbs (name 61) (T.XEApp (var 7) (var 61))),
                    (name 7, T.XEAbs (name 71) (T.XEApp (var 6) (var 71)))] $
        T.XELet (name 8) ioVal $
        T.XELet (name 9) branchOnlyVal $
        T.XELet (name 10) sinkableVal $
        T.XELet (name 11) (T.XEAbs (name 111) (prim T.PAddInt [var 111, T.XEInt 7])) $
        refs [T.XEApp (var 1) (T.XEInt 1), T.XEApp (var 1) (T.XEInt 2),
              var 2, var 2,
              T.XEApp (var 3) (T.XEInt 0),
              T.XEApp (var 4) (T.XEInt 10), T.XEApp (var 4) (T.XEInt 20),
              T.XEApp (T.XEApp (var 5) (var 11)) (T.XEInt 1),
              T.XEApp (T.XEApp (var 5) (var 11)) (T.XEInt 2),
              T.XEApp (var 6) (T.XEInt 3),
              prim T.PIOBind [var 8, T.XEAbs (name 81) (var 81)],
              prim T.PIfThenElse [var 900, var 9, T.XEInt 0],
              prim T.PAddInt [var 10, T.XEInt 9]]
  compareSpine "interleaved CheckedSpine" 5000 interleaved
  compareSpine "wrapped factory CheckedSpine" 6000 (T.XEAbs (name 800) interleaved)
  -- P0 regression: moveSingleUse (case + sequenceSingleAction) preceded by atomic let k = 10 or letrec k = 10.
  let moveCaseAtomic =
        T.XELet (name 1) (prim T.PIfThenElse [var 900, T.XEConstructor "True", T.XEConstructor "False"]) $
        T.XELet (name 2) (T.XEInt 10) $
        T.XECase (var 1)
          [T.XErasedAlternative (T.XConstructorPattern "True" []) (var 2),
           T.XErasedAlternative (T.XConstructorPattern "False" []) (T.XEInt 0)]
      moveCaseRecAtomic =
        T.XELet (name 1) (prim T.PIfThenElse [var 900, T.XEConstructor "True", T.XEConstructor "False"]) $
        T.XELetRec [(name 2, T.XEInt 10)] $
        T.XECase (var 1)
          [T.XErasedAlternative (T.XConstructorPattern "True" []) (var 2),
           T.XErasedAlternative (T.XConstructorPattern "False" []) (T.XEInt 0)]
      moveSeqAtomic =
        T.XELet (name 1) (prim T.PIOBind [var 900, T.XEAbs (name 10) (T.XEApp (var 901) (var 10))]) $
        T.XELet (name 2) (T.XEInt 10) $
        prim T.PIOBind [T.XEApp (var 902) (var 2), T.XEAbs (name 20) (var 1)]
  compareSpine "moveSingleUse case after atomic let" 7000 moveCaseAtomic
  compareSpine "moveSingleUse case after atomic letrec" 7100 moveCaseRecAtomic
  compareSpine "sequenceSingleAction after atomic let" 7200 moveSeqAtomic
  let ((seqTerm, _), seqEnd) = O.runFresh (O.cachedDeclarationTerm IM.empty IM.empty moveSeqAtomic) 7200
  check "sequenceSingleAction after atomic let consumes zero fresh seeds" 7200 seqEnd
  let movedCase = fst (fst (O.runFresh (O.cachedDeclarationTerm IM.empty IM.empty moveCaseAtomic) 7000))
      foldedCaseCore = Core.optimizeCore IS.empty (Core.fromErased movedCase)
  check "Core.optimizeCore folds single-use conditional let-case after atomic let with passing CoreLint" True
    (case (Core.coreLint foldedCaseCore, Core.toErasedMaybe foldedCaseCore) of
      (T.Right (), T.Just folded) -> X.equalErased (prim T.PIfThenElse [var 900, T.XEInt 10, T.XEInt 0]) folded
      _ -> False)
  check "sequenceSingleAction folds into direct bind continuation" True
    (X.equalErased
      (prim T.PIOBind [T.XEApp (var 902) (T.XEInt 10),
        T.XEAbs (name 20) (prim T.PIOBind [var 900, T.XEAbs (name 10) (T.XEApp (var 901) (var 10))])])
      seqTerm)
  -- P1-1 + shadowing regressions: duplicate binder IDs and self-referencing non-recursive lets.
  let shadowSingleUse =
        T.XELet (name 1) (T.XEInt 10) $
        T.XELet (name 2) (prim T.PAddInt [var 1, var 1]) $
        T.XELet (name 1) (T.XEInt 20) $
        prim T.PAddInt [var 2, var 1]
      shadowRetained =
        T.XELet (name 1) (T.XEInt 10) $
        T.XELet (name 2) (prim T.PAddInt [var 1, var 1]) $
        T.XELet (name 1) (T.XEInt 20) $
        prim T.PAddInt [prim T.PAddInt [var 2, var 2], var 1]
      selfRefPair =
        T.XELet (name 1) (T.XEApp (T.XEConstructor "Box") (var 1)) $
        T.XEApp (T.XEApp (T.XEConstructor "Pair") (var 1)) (var 1)
      selfRefSingleCall =
        T.XELet (name 1) (T.XEApp (T.XEConstructor "Box") (var 1)) $
        T.XEApp (var 900) (var 1)
      selfRefSingleCase =
        T.XELet (name 1) (T.XEApp (T.XEConstructor "Box") (var 1)) $
        T.XECase (var 1) [T.XErasedAlternative (T.XConstructorPattern "Box" [T.Just (name 2)]) (var 2)]
  compareSpine "shadowed binder with single-use middle let" 7300 shadowSingleUse
  compareSpine "shadowed binder with retained multi-use middle let" 7400 shadowRetained
  compareSpine "self-referencing small constructor used twice" 7500 selfRefPair
  compareSpine "self-referencing small constructor used once in call" 7600 selfRefSingleCall
  compareSpine "self-referencing small constructor used once in case" 7700 selfRefSingleCase
  -- P1-2 regression: empty XELetRec [] body must be eliminated.
  let emptyRecStandalone = T.XELetRec [] (var 900)
      emptyRecInSpine = T.XELet (name 1) (T.XEInt 5) (T.XELetRec [] (prim T.PAddInt [var 1, var 900]))
  compareSpine "empty XELetRec standalone" 7800 emptyRecStandalone
  compareSpine "empty XELetRec in declaration spine" 7900 emptyRecInSpine
  check "empty XELetRec standalone eliminates wrapper" True
    (X.equalErased (var 900)
      (fst (fst (O.runFresh (O.cachedDeclarationTerm IM.empty IM.empty emptyRecStandalone) 7800))))
  -- XELetRec with branchesToFreeValues == True (uses == 1 expandable vs uses == 2 retained).
  let recBranch1 =
        T.XELetRec [(name 1, smallBranchingLam),
                    (name 2, T.XEAbs (name 21) (T.XEApp (var 2) (var 21)))] $
        prim T.PAddInt [T.XEApp (var 1) (T.XEInt 1), T.XEApp (var 2) (T.XEInt 2)]
      recBranch2 =
        T.XELetRec [(name 1, smallBranchingLam),
                    (name 2, T.XEAbs (name 21) (T.XEApp (var 2) (var 21)))] $
        prim T.PAddInt [prim T.PAddInt [T.XEApp (var 1) (T.XEInt 1), T.XEApp (var 1) (T.XEInt 2)],
                        T.XEApp (var 2) (T.XEInt 3)]
  compareSpine "XELetRec expandable branchesToFreeValues (1 use)" 8000 recBranch1
  compareSpine "XELetRec retained branchesToFreeValues (2 uses)" 8100 recBranch2
  -- 4. StableRhs reuse & invalidation across specializeHigherOrder agrees with fresh cold cache.
  let stableRow i b = T.XELet (name i)
        (T.XEAbs (name (2000 + i)) (refs (replicate 35 (var (2000 + i)) ++ [T.XEInt i]))) b
      -- Binding 19 is > 31 nodes (so it is cached in StableRhs) AND contains a higher-order call
      -- rewritten by specializeHigherOrder, exercising StableRhs cache invalidation.
      hoCallerRhs = T.XEAbs (name 2019)
        (refs (replicate 35 (var 2019) ++
               [T.XEApp (T.XEApp (var 102) (T.XEAbs (name 2020) (prim T.PAddInt [var 2020, T.XEInt 1]))) (var 2019),
                T.XEApp (T.XEApp (var 102) (T.XEAbs (name 2021) (prim T.PAddInt [var 2021, T.XEInt 2]))) (T.XEInt 9)]))
      hoWorker = T.XEAbs (name 103) (T.XEAbs (name 104)
        (prim T.PIfThenElse
          [prim T.PEqInt [var 104, T.XEInt 0],
           T.XEInt 0,
           prim T.PAddInt
             [T.XEApp (var 103) (var 104),
              T.XEApp (T.XEApp (var 102) (var 103)) (prim T.PSubInt [var 104, T.XEInt 1])]]))
      hoBody =
        T.XELetRec [(name 102, hoWorker)] $
        T.XELet (name 19) hoCallerRhs $
        refs (concat [[T.XEApp (var i) (T.XEInt i), T.XEApp (var i) (T.XEInt (i + 1))] | i <- [1..18]] ++
              [T.XEApp (var 19) (T.XEInt 8), T.XEApp (var 19) (T.XEInt 11)])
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

intMapProjectionChecks :: IO ()
intMapProjectionChecks = do
  let arities = M.fromList H.v_compareString [("Wrap", T.Just 1), ("Pair", T.Just 2)]
      box x = T.XEApp (T.XEConstructor "Wrap") x
      pair x y = T.XEApp (T.XEApp (T.XEConstructor "Pair") x) y
      -- Constructor alias + projection + shadowing by identical nameId in inner let.
      projProgram =
        T.XELet (name 1) (pair (T.XEInt 10) (T.XEInt 20)) $
        T.XELet (name 2) (box (var 1)) $
        T.XELet (name 3) (T.XEAbs (name 30) (box (var 30))) $
        T.XELet (name 4) (T.XEApp (var 3) (T.XEInt 7)) $
        T.XECase (var 2)
          [T.XErasedAlternative (T.XConstructorPattern "Wrap" [T.Just (name 5)])
             (T.XECase (var 5)
                [T.XErasedAlternative (T.XConstructorPattern "Pair" [T.Just (name 6), T.Just (name 7)])
                   (T.XELet (name 1) (T.XEInt 99) (prim T.PAddInt [var 6, prim T.PAddInt [var 7, var 1]]))])]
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
      expectedFolded = prim T.PAddInt [T.XEInt 10, prim T.PAddInt [T.XEInt 20, T.XEInt 99]]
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
  -- Deep declaration spine strictness regression (prevents thunk-chain stack/mark-stack blowup on native emlf).
  let deepN = 2000 :: H.Int
      deepSpine =
        foldr
          (\i rest ->
             T.XELet (name i)
               (if i == 1 then pair (T.XEInt 1) (T.XEInt 2)
                else if i `mod` 10 == 0 then box (var (i - 1))
                else prim T.PAddInt [var (i - 1), T.XEInt 1])
               rest)
          (var deepN)
          [1 .. deepN]
      deepFacts = O.collectConstructorFactsInt True arities IM.empty deepSpine
      deepSpecs = O.collectSpecializationDefinitions IM.empty deepSpine
      deepFree = O.freeIds IS.empty IS.empty deepSpine
      (deepLiveTerm, deepLiveIds) = O.liveDeclarationSpineIds deepSpine
      deepChecked = O.optimizeChecked (T.XELet (name 1) (T.XEInt 40) (T.XELet (name 2) (T.XEInt 2) (prim T.PAddInt [var 1, var 2])))
      deepRecSpine =
        foldr
          (\i rest ->
             T.XELetRec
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
               (O.indexUses
                  (if i == 1
                     then prim T.PAddInt [var 9001, var 9002]
                     else prim T.PAddInt [var (i - 1), if i `mod` 2 == 0 then var 9003 else var 9002])))
          [1 .. deepN]
      deepMaterializeSpine =
        case O.beginSpine (O.indexUses (prim T.PAddInt [var deepN, var 9001])) of
          O.CheckedSpine base _ reps stats legacy ->
            O.CheckedSpine base deepMaterializeFrames reps stats legacy
      deepMaterialized = O.materializeSpine deepMaterializeSpine
      deepMaterializedCounts = O.countIndex deepMaterialized
      deepCheckedMatProgram =
        T.XELet
          (name 9000)
          (T.XEAbs (name 9010) (prim T.PAddInt [var 9010, var 9001]))
          (foldr
             (\i rest ->
                T.XELet (name i)
                  (if i == 1 then T.XEApp (var 9000) (var 9002)
                   else if i == deepN then T.XEApp (var 9000) (prim T.PAddInt [var (i - 1), var 9003])
                   else prim T.PAddInt [var (i - 1), T.XEInt 1])
                  rest)
             (var deepN)
             [1 .. deepN])
      deepCheckedMat = O.optimizeChecked deepCheckedMatProgram
      deepCheckedMatFree = O.freeIds IS.empty IS.empty deepCheckedMat
  check "deep spine collectConstructorFactsInt finds all boxed facts" 201 (IM.size deepFacts)
  check "deep spine collectSpecializationDefinitions indexes every let" deepN (IM.size deepSpecs)
  check "deep spine freeIds finds no free names on closed spine" True (IS.null deepFree)
  check "deep XELetRec spine freeIds preserves external free ids" True
    (IS.size deepRecFree == 2 && IS.member 9001 deepRecFree && IS.member 9002 deepRecFree)
  check "deep spine liveDeclarationSpineIds keeps closed spine live" True (IS.null deepLiveIds && O.sameStableInput deepSpine deepLiveTerm)
  check "checked spine folds atomic lets with forced exactUses" True
    (X.equalErased (prim T.PAddInt [T.XEInt 40, T.XEInt 2]) deepChecked)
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
      curriedLam = foldr (\i body -> T.XEAbs (name (1000 + i)) body)
                         (prim T.PAddInt [var (1000 + 1), var (1000 + curriedN)])
                         [1 .. curriedN]
      curriedApp = foldl (\fn i -> T.XEApp fn (T.XEInt i)) curriedLam [1 .. curriedN]
      ((curriedRes, _, curriedConv), _) =
        O.runFresh (O.stableDeclarationIterationsCached M.empty 6 IM.empty curriedApp) 5000
      nestedLetRhs = foldr (\i body ->
                             T.XELet (name (2000 + i))
                               (if i == 1 then prim T.PAddInt [var 2000, T.XEInt 1]
                                else prim T.PAddInt [var (2000 + i - 1), T.XEInt 1])
                               body)
                           (prim T.PAddInt [var (2000 + curriedN), T.XEInt 1])
                           [1 .. curriedN]
      nestedLetProg = T.XELet (name 2999) nestedLetRhs (prim T.PAddInt [var 2999, var 2999])
      ((nestedRes, _, nestedConv), _) =
        O.runFresh (O.stableDeclarationIterationsCached M.empty 4 IM.empty nestedLetProg) 6000
      topLetCount t = case t of { T.XELet _ _ rest -> 1 + topLetCount rest; _ -> 0 :: H.Int }
      recAddApplied = O.useTerm (O.applyCheckedApp
        (O.useRec [(name 3001, O.indexUses (T.XEInt 7))]
          (O.indexUses (T.XEApp (T.XEPrimitive T.PAddInt) (prim T.PMulInt [var 3002, T.XEInt 2]))))
        (O.indexUses (var 3002)))
      captureBlocked = O.useTerm (O.applyCheckedApp
        (O.useLet (name 4001) (O.indexUses (T.XEInt 1))
          (O.indexUses (T.XEAbs (name 4002) (prim T.PAddInt [var 4001, var 4002]))))
        (O.indexUses (var 4001)))
  check "64-arg curried beta application converges within 6 iterations" True
    (curriedConv && X.equalErased (prim T.PAddInt [T.XEInt 1, T.XEInt curriedN]) curriedRes)
  check "64-deep nested UseLet RHS floats all bindings and converges within 4 iterations" True
    (nestedConv && topLetCount nestedRes == curriedN + 1)
  check "applyCheckedApp preserves combineIntSummands through UseRec" True
    (case recAddApplied of
       T.XELetRec [_] (T.XEApp (T.XEApp (T.XEPrimitive T.PMulInt) (T.XEVar v)) (T.XEInt 3)) ->
         O.nameId v == 3002
       _ -> False)
  check "applyCheckedApp refuses capture when let binder is free in argument" True
    (case captureBlocked of
       T.XEApp (T.XELet _ _ _) (T.XEVar v) -> O.nameId v == 4001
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
  case Codegen.generate M.empty (T.XEString (H.literal "A\x00e9\x4e2d\x1f600")) of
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
  -- 2. 0+1 Maybe via XELet tmp (f x) (XECase (XEVar tmp) alts) with dead tmp.
  let maybeWorker =
        T.XEAbs (name 11)
          (prim T.PIfThenElse
            [ prim T.PEqInt [var 11, T.XEInt 0],
              T.XEConstructor "Nothing",
              T.XEApp (T.XEConstructor "Just") (prim T.PAddInt [var 11, T.XEInt 1])
            ])
      letDeadMaybe =
        T.XELet (name 10) maybeWorker
          (T.XEAbs (name 12)
            (T.XELet (name 13) (T.XEApp (var 10) (var 12))
              (T.XECase (var 13)
                [ T.XErasedAlternative (T.XConstructorPattern "Nothing" []) (T.XEInt 0),
                  T.XErasedAlternative (T.XConstructorPattern "Just" [T.Just (name 14)]) (var 14)
                ])))
  irLetDeadMaybe <- gen letDeadMaybe
  check "0+1 XELet+XECase dead tmp emits { i64, ptr } @mlf.result.10" True
    ("define private { i64, ptr } @mlf.result.10(" `isInfixOf` irLetDeadMaybe)
  check "0+1 XELet+XECase dead tmp invokes @mlf.result.10" True
    ("call { i64, ptr } @mlf.result.10(" `isInfixOf` irLetDeadMaybe)
  case functionBlock "define private { i64, ptr } @mlf.result.10(" irLetDeadMaybe of
    Nothing -> fail "missing @mlf.result.10 definition"
    Just body -> do
      check "@mlf.result.10 carries noinline" True (" noinline {" `isInfixOf` body)
      check "@mlf.result.10 omits optnone" False ("optnone" `isInfixOf` body)
      check "@mlf.result.10 avoids boxed @mlf.construct.1" False ("@mlf.construct.1(" `isInfixOf` body)
  -- 3. Live tmp in XELet+XECase rejects CPR; shadowed tmp in pattern accepts CPR.
  let letLiveMaybe =
        T.XELet (name 10) maybeWorker
          (T.XEAbs (name 12)
            (T.XELet (name 13) (T.XEApp (var 10) (var 12))
              (T.XECase (var 13)
                [ T.XErasedAlternative (T.XConstructorPattern "Nothing" []) (var 13),
                  T.XErasedAlternative (T.XConstructorPattern "Just" [T.Just (name 14)]) (var 14)
                ])))
      letShadowedMaybe =
        T.XELet (name 10) maybeWorker
          (T.XEAbs (name 12)
            (T.XELet (name 13) (T.XEApp (var 10) (var 12))
              (T.XECase (var 13)
                [ T.XErasedAlternative (T.XConstructorPattern "Nothing" []) (T.XEInt 0),
                  T.XErasedAlternative (T.XConstructorPattern "Just" [T.Just (name 13)]) (var 13)
                ])))
  irLetLive <- gen letLiveMaybe
  irLetShadowed <- gen letShadowedMaybe
  check "XELet+XECase rejects live tmp binder" False ("@mlf.result.10(" `isInfixOf` irLetLive)
  check "XELet+XECase accepts shadowed tmp binder" True ("call { i64, ptr } @mlf.result.10(" `isInfixOf` irLetShadowed)
  -- 4. Single-branch non-strict XDefaultPattern never triggers CPR.
  let singleDefaultDirect =
        T.XELet (name 10) maybeWorker
          (T.XEAbs (name 12)
            (T.XECase (T.XEApp (var 10) (var 12))
              [T.XErasedAlternative (T.XDefaultPattern T.Nothing) (T.XEInt 7)]))
      singleDefaultLet =
        T.XELet (name 10) maybeWorker
          (T.XEAbs (name 12)
            (T.XELet (name 13) (T.XEApp (var 10) (var 12))
              (T.XECase (var 13)
                [T.XErasedAlternative (T.XDefaultPattern (T.Just (name 14))) (T.XEInt 7)])))
  irSingleDefDir <- gen singleDefaultDirect
  irSingleDefLet <- gen singleDefaultLet
  check "single-branch XDefaultPattern direct case rejects CPR" False ("@mlf.result.10(" `isInfixOf` irSingleDefDir)
  check "single-branch XDefaultPattern XELet+XECase rejects CPR" False ("@mlf.result.10(" `isInfixOf` irSingleDefLet)
  -- 5. 1+1 Either with 2-branch XDefaultPattern (Just v): dead v accepts, live v rejects.
  let eitherWorker =
        T.XEAbs (name 21)
          (prim T.PIfThenElse
            [ prim T.PEqInt [var 21, T.XEInt 0],
              T.XEApp (T.XEConstructor "Left") (T.XEInt 9),
              T.XEApp (T.XEConstructor "Right") (prim T.PAddInt [var 21, T.XEInt 1])
            ])
      eitherDeadDef =
        T.XELet (name 20) eitherWorker
          (T.XEAbs (name 22)
            (T.XELet (name 23) (T.XEApp (var 20) (var 22))
              (T.XECase (var 23)
                [ T.XErasedAlternative (T.XConstructorPattern "Right" [T.Just (name 24)]) (var 24),
                  T.XErasedAlternative (T.XDefaultPattern (T.Just (name 25))) (T.XEInt 0)
                ])))
      eitherLiveDef =
        T.XELet (name 20) eitherWorker
          (T.XEAbs (name 22)
            (T.XELet (name 23) (T.XEApp (var 20) (var 22))
              (T.XECase (var 23)
                [ T.XErasedAlternative (T.XConstructorPattern "Right" [T.Just (name 24)]) (var 24),
                  T.XErasedAlternative (T.XDefaultPattern (T.Just (name 25))) (var 25)
                ])))
  irEitherDeadDef <- gen eitherDeadDef
  irEitherLiveDef <- gen eitherLiveDef
  check "1+1 Either dead XDefaultPattern (Just v) triggers CPR" True
    ("call { i64, ptr } @mlf.result.20(" `isInfixOf` irEitherDeadDef)
  check "1+1 Either live XDefaultPattern (Just v) rejects CPR" False
    ("@mlf.result.20(" `isInfixOf` irEitherLiveDef)
  -- 6. Prod2 ({ ptr, ptr }) via XELet+XECase + lazy thunk packing (no eager force/construct.2).
  let pairWorker =
        T.XEAbs (name 31)
          (T.XEApp
            (T.XEApp (T.XEConstructor "Pair") (prim T.PAddInt [var 31, T.XEInt 1]))
            (prim T.PAddInt [var 31, T.XEInt 2]))
      letPair =
        T.XELet (name 30) pairWorker
          (T.XEAbs (name 32)
            (T.XELet (name 33) (T.XEApp (var 30) (var 32))
              (T.XECase (var 33)
                [T.XErasedAlternative (T.XConstructorPattern "Pair" [T.Just (name 34), T.Just (name 35)]) (var 35)])))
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
        T.XELet (name 40)
          (T.XEAbs (name 41)
            (prim T.PIfThenElse
              [ prim T.PEqInt [var 41, T.XEInt 0],
                T.XEConstructor "Nothing",
                T.XEApp (T.XEApp (T.XEConstructor "Pair") (var 41)) (T.XEInt 1)
              ]))
          (T.XEAbs (name 42)
            (T.XECase (T.XEApp (var 40) (var 42))
              [ T.XErasedAlternative (T.XConstructorPattern "Nothing" []) (T.XEInt 0),
                T.XErasedAlternative (T.XConstructorPattern "Pair" [T.Just (name 43), T.Just (name 44)]) (var 43)
              ]))
      mixed12 =
        T.XELet (name 45)
          (T.XEAbs (name 46)
            (prim T.PIfThenElse
              [ prim T.PEqInt [var 46, T.XEInt 0],
                T.XEApp (T.XEConstructor "Just") (var 46),
                T.XEApp (T.XEApp (T.XEConstructor "Pair") (var 46)) (T.XEInt 1)
              ]))
          (T.XEAbs (name 47)
            (T.XECase (T.XEApp (var 45) (var 47))
              [ T.XErasedAlternative (T.XConstructorPattern "Just" [T.Just (name 48)]) (var 48),
                T.XErasedAlternative (T.XConstructorPattern "Pair" [T.Just (name 49), T.Just (name 50)]) (var 49)
              ]))
      prod3 =
        T.XELet (name 51)
          (T.XEAbs (name 52)
            (T.XEApp (T.XEApp (T.XEApp (T.XEConstructor "Triple") (var 52)) (T.XEInt 1)) (T.XEInt 2)))
          (T.XEAbs (name 53)
            (T.XECase (T.XEApp (var 51) (var 53))
              [T.XErasedAlternative (T.XConstructorPattern "Triple" [T.Just (name 54), T.Nothing, T.Nothing]) (var 54)]))
      hasCprPlan prog wid =
        let plan = WW.planWorkerWrapperWithFacts WW.emptyCodegenFacts cs M.empty IM.empty
                     IS.empty IS.empty IS.empty IS.empty IM.empty (A.analyze prog) prog
         in case WW.lookupWorkerSpec plan wid of
              T.Just spec -> WW.hasCprReturn spec
              T.Nothing -> False
  check "ReturnLowering rejects 0+2 mixed sum/product" False (hasCprPlan mixed02 (name 40))
  check "ReturnLowering rejects 1+2 mixed sum/product" False (hasCprPlan mixed12 (name 45))
  check "ReturnLowering rejects prod3" False (hasCprPlan prod3 (name 51))
  -- 8. Nested mixed { i64, ptr } inside { ptr, ptr } CPR chaining.
  let nestedMixed =
        T.XELet (name 60) maybeWorker
          (T.XELet (name 61)
            (T.XEAbs (name 62)
              (T.XELet (name 63) (T.XEApp (var 60) (var 62))
                (T.XECase (var 63)
                  [ T.XErasedAlternative (T.XConstructorPattern "Nothing" [])
                      (T.XEApp (T.XEApp (T.XEConstructor "Pair") (T.XEInt 0)) (T.XEInt 0)),
                    T.XErasedAlternative (T.XConstructorPattern "Just" [T.Just (name 64)])
                      (T.XEApp (T.XEApp (T.XEConstructor "Pair") (var 64)) (T.XEInt 1))
                  ])))
            (T.XEAbs (name 65)
              (T.XECase (T.XEApp (var 61) (var 65))
                [T.XErasedAlternative (T.XConstructorPattern "Pair" [T.Just (name 66), T.Just (name 67)]) (var 66)])))
  irNested <- gen nestedMixed
  case functionBlock "define private { ptr, ptr } @mlf.result.61(" irNested of
    Nothing -> fail "missing nested { ptr, ptr } @mlf.result.61"
    Just body ->
      check "nested { ptr, ptr } worker directly calls { i64, ptr } @mlf.result.60" True
        ("call { i64, ptr } @mlf.result.60(" `isInfixOf` body)
  -- 9. Exact-signature musttail vs mismatched-arity tail call in finishResult.
  let tailArityProgram =
        T.XELetRec
          [ ( name 70,
              T.XEAbs (name 71)
                (T.XEAbs (name 72)
                  (prim T.PIfThenElse
                    [ prim T.PEqInt [var 71, T.XEInt 0],
                      T.XEApp (T.XEApp (T.XEConstructor "Pair") (var 72)) (T.XEInt 0),
                      T.XEApp (T.XEApp (var 70) (prim T.PSubInt [var 71, T.XEInt 1])) (prim T.PAddInt [var 72, T.XEInt 1])
                    ]))
            ),
            ( name 73,
              T.XEAbs (name 74)
                (T.XEApp (T.XEApp (var 70) (var 74)) (T.XEInt 0))
            )
          ]
          (T.XEAbs (name 75)
            (T.XECase (T.XEApp (var 73) (var 75))
              [T.XErasedAlternative (T.XConstructorPattern "Pair" [T.Just (name 76), T.Just (name 77)]) (var 76)]))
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
        T.XELet (name 80) maybeWorker
          (T.XELet (name 89) maybeWorker
            (T.XELetRec
              [ ( name 81,
                  T.XEAbs (name 82)
                    (T.XELet (name 83) (T.XEApp (var 89) (var 82))
                      (T.XECase (var 83)
                        [ T.XErasedAlternative (T.XConstructorPattern "Nothing" []) (T.XEInt 0),
                          T.XErasedAlternative (T.XConstructorPattern "Just" [T.Just (name 84)])
                            (T.XEApp (var 81) (prim T.PSubInt [var 84, T.XEInt 2]))
                        ]))
                )
              ]
              (T.XEAbs (name 85) (T.XEApp (var 81) (var 85)))))
  case Codegen.generateWorkerProgramWithDirect B.NoStaticBindings "mlf_crate_cpr" [(0, name 80)] False (\_ -> M.empty) True S.empty cs M.empty directExportAndLoop of
    T.Left why -> fail ("direct export CPR codegen failed: " ++ H.unpack why)
    T.Right (_, chunks, _, _) ->
      let ir = unlines (map H.unpack chunks)
       in do
            case functionBlock "define ptr @mlf_crate_cpr_w_0(" ir of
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
  -- 11. Scrutinee-side wrapper peeling (single-ctor Box + XELet + PSeq + XELetRec) in both tail and non-tail positions.
  let scrutineeWrappedProgram =
        T.XELet (name 90) maybeWorker
          (T.XELet (name 91) (T.XEAbs (name 92) (prim T.PAddInt [var 92, T.XEInt 1]))
            (T.XEAbs (name 93)
              (prim T.PAddInt
                [ T.XECase
                    (T.XECase (T.XEApp (T.XEConstructor "Box") (var 93))
                      [ T.XErasedAlternative (T.XConstructorPattern "Box" [T.Just (name 94)])
                          (T.XELet (name 95) (T.XEApp (var 91) (var 94))
                            (prim T.PSeq [var 95, T.XEApp (var 90) (var 95)]))
                      ])
                    [ T.XErasedAlternative (T.XConstructorPattern "Nothing" []) (T.XEInt 0),
                      T.XErasedAlternative (T.XConstructorPattern "Just" [T.Just (name 96)]) (var 96)
                    ],
                  T.XEInt 7
                ])))
  irScrutWrap <- gen scrutineeWrappedProgram
  check "scrutinee-side Box+XELet+PSeq wrapper peeling emits @mlf.result.90" True
    ("define private { i64, ptr } @mlf.result.90(" `isInfixOf` irScrutWrap)
  check "scrutinee-side non-tail wrapper peeling invokes @mlf.result.90" True
    ("call { i64, ptr } @mlf.result.90(" `isInfixOf` irScrutWrap)
  -- 12. Scrutinee-side capture guard: XELet binder free in outerAlts must NOT be peeled.
  let outerAltsUsingX =
        [ T.XErasedAlternative (T.XConstructorPattern "Nothing" []) (var 97),
          T.XErasedAlternative (T.XConstructorPattern "Just" [T.Just (name 98)]) (var 98)
        ]
      capturingScrutinee = T.XELet (name 97) (T.XEInt 1) (T.XEApp (var 90) (var 97))
      (peeledCaptureFrames, _) = Codegen.unwrapCprScrutinee outerAltsUsingX capturingScrutinee
  check "unwrapCprScrutinee refuses to peel binder free in outer alternatives" True
    (null peeledCaptureFrames)
  -- 13. Consumer-side sinking (Red Line #1): sink invokeResult down through PSeq + Box (with shadowing!) + lazy XELet; never hoist.
  let sinkProgram =
        T.XELet (name 100) maybeWorker
          (T.XELet (name 101) (T.XEAbs (name 102) (prim T.PAddInt [var 102, T.XEInt 3]))
            (T.XEAbs (name 103)
              (T.XELet (name 104) (T.XEApp (var 100) (var 103))
                (prim T.PSeq
                  [ T.XEApp (var 101) (var 103),
                    T.XECase (T.XEApp (T.XEConstructor "Box") (T.XEInt 99))
                      [ T.XErasedAlternative (T.XConstructorPattern "Box" [T.Just (name 103)])
                          (T.XELet (name 105) (prim T.PAddInt [var 103, T.XEInt 1])
                            (T.XECase (var 104)
                              [ T.XErasedAlternative (T.XConstructorPattern "Nothing" []) (var 105),
                                T.XErasedAlternative (T.XConstructorPattern "Just" [T.Just (name 106)])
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
        [ T.XErasedAlternative (T.XConstructorPattern "Nothing" []) (T.XEInt 0),
          T.XErasedAlternative (T.XConstructorPattern "Just" [T.Just (name 110)]) (var 110)
        ]
      rejFreeInLet = T.XELet (name 111) (prim T.PAddInt [var 112, T.XEInt 1]) (T.XECase (var 112) simpleAlts)
      rejFreeInSeq = prim T.PSeq [var 112, T.XECase (var 112) simpleAlts]
      rejShadowed = T.XELet (name 112) (T.XEInt 5) (T.XECase (var 112) simpleAlts)
      rejLambda = T.XEAbs (name 113) (T.XECase (var 112) simpleAlts)
      rejMultiCase =
        T.XECase (var 114)
          [ T.XErasedAlternative (T.XConstructorPattern "Nothing" []) (T.XECase (var 112) simpleAlts),
            T.XErasedAlternative (T.XConstructorPattern "Just" [T.Nothing]) (T.XEInt 0)
          ]
  check "unwrapCprConsumerCase rejects binder free in intermediate XELet RHS" True
    (case Codegen.unwrapCprConsumerCase (name 112) rejFreeInLet of { T.Nothing -> True; T.Just _ -> False })
  check "unwrapCprConsumerCase rejects binder free in intermediate PSeq first" True
    (case Codegen.unwrapCprConsumerCase (name 112) rejFreeInSeq of { T.Nothing -> True; T.Just _ -> False })
  check "unwrapCprConsumerCase rejects binder shadowed in intermediate XELet" True
    (case Codegen.unwrapCprConsumerCase (name 112) rejShadowed of { T.Nothing -> True; T.Just _ -> False })
  check "unwrapCprConsumerCase rejects crossing XEAbs" True
    (case Codegen.unwrapCprConsumerCase (name 112) rejLambda of { T.Nothing -> True; T.Just _ -> False })
  check "unwrapCprConsumerCase rejects crossing multi-branch XECase" True
    (case Codegen.unwrapCprConsumerCase (name 112) rejMultiCase of { T.Nothing -> True; T.Just _ -> False })
  -- 15. Production-side XELetRec (non-worker value binding) + PSeq fidelity (Red Line #2).
  let prodRecSeqWorker =
        T.XEAbs (name 120)
          (prim T.PIfThenElse
            [ prim T.PEqInt [var 120, T.XEInt 0],
              T.XEConstructor "Nothing",
              prim T.PSeq
                [ T.XEApp (var 121) (var 120),
                  T.XELetRec
                    [ (name 122, T.XEApp (T.XEConstructor "Box") (var 122)) ]
                    (T.XEApp (T.XEConstructor "Just") (var 122))
                ]
            ])
      prodRecSeqProg =
        T.XELet (name 121) (T.XEAbs (name 123) (prim T.PAddInt [var 123, T.XEInt 1]))
          (T.XELet (name 124) prodRecSeqWorker
            (T.XEAbs (name 125)
              (T.XECase (T.XEApp (var 124) (var 125))
                [ T.XErasedAlternative (T.XConstructorPattern "Nothing" []) (T.XEInt 0),
                  T.XErasedAlternative (T.XConstructorPattern "Just" [T.Just (name 126)]) (var 126)
                ])))
  irProdRecSeq <- gen prodRecSeqProg
  case functionBlock "define private { i64, ptr } @mlf.result.124(" irProdRecSeq of
    Nothing -> fail "missing production-side PSeq+XELetRec @mlf.result.124"
    Just body -> do
      check "production-side PSeq evaluates first operand in @mlf.result.124" True
        ("call ptr @mlf.worker.121(" `isInfixOf` body)
      check "production-side XELetRec emits hole/fill for non-worker binding in @mlf.result.124" True
        ("@mlf_hole" `isInfixOf` body && "@mlf_fill" `isInfixOf` body)
  -- 16. On-demand @mlf.result.* emission: zero-call worker emits zero dead @mlf.result.* definitions.
  let zeroCallProg = T.XELet (name 130) maybeWorker (T.XEInt 0)
  irZeroCall <- gen zeroCallProg
  check "zero-call worker emits no dead @mlf.result.*" False
    ("@mlf.result.130(" `isInfixOf` irZeroCall)

staticStringExportChecks :: IO ()
staticStringExportChecks = do
  let sName = name 900
      fName = name 901
      xName = name 902
      -- Worker forces static string s BEFORE parameter x via PSeq (tests P0-1 NoStaticBindings upgrade + P0-2 staticWhnf non-truncation).
      fBody = T.XEAbs xName (prim T.PSeq [T.XEVar sName, T.XEVar xName])
      prog = T.XELet sName (T.XEString "abcdef") (T.XELet fName fBody (T.XEVar fName))
      cs = M.empty
      plans = M.empty
  case Codegen.generatePreparedProgramWithDirect B.NoStaticBindings "mlf_crate_test" [(0, fName)] False S.empty cs plans prog of
    T.Left err -> fail ("staticStringExportChecks failed: " ++ H.unpack err)
    T.Right ((,,,) _ llvm exported _) -> do
      let ir = unlines (map H.unpack llvm)
      check "NoStaticBindings upgrades for top-level static strings and exports DirectWorkerExport with strict_order=[0]"
        [(0, 1, [0])]
        (map (\e -> (Codegen.directExportSlot e, Codegen.directExportArity e, Codegen.directExportStrictOrder e)) exported)
      check "static string direct worker emits public wrapper without closure capture" True
        ("define ptr @mlf_crate_test_w_0(" `isInfixOf` ir &&
         not ("call ptr @mlf_closure(" `isInfixOf` ir) &&
         not ("call ptr @mlf.closure.inline(" `isInfixOf` ir))
  -- Top-level XELetRec static string skips mlf_hole / mlf_fill (P1-3).
  let recProg = T.XELetRec [(sName, T.XEString "rec-lit"), (fName, fBody)] (T.XEVar fName)
  case Codegen.generatePreparedProgramWithDirect B.NoStaticBindings "mlf_crate_rec" [(0, fName)] False S.empty cs plans recProg of
    T.Left err -> fail ("staticStringExportChecks XELetRec failed: " ++ H.unpack err)
    T.Right ((,,,) _ llvm exported _) -> do
      let ir = unlines (map H.unpack llvm)
      check "XELetRec top-level static string exports direct worker with strict_order=[0]"
        [(0, 1, [0])]
        (map (\e -> (Codegen.directExportSlot e, Codegen.directExportArity e, Codegen.directExportStrictOrder e)) exported)
      check "XELetRec top-level static string skips mlf_hole and mlf_fill" False
        ("call ptr @mlf_hole(" `isInfixOf` ir || "call void @mlf_fill(" `isInfixOf` ir)
  -- Shadowed binder in XEAbs / XConstructorPattern must NOT be treated as unique top-level static string (P1-3).
  let shadowAbs = T.XELet sName (T.XEString "outer") (T.XEApp (T.XEAbs sName (T.XEVar sName)) (T.XEString "inner"))
      shadowPat = T.XELet sName (T.XEString "outer")
        (T.XECase (T.XEApp (T.XEConstructor "Just") (T.XEString "inner"))
          [T.XErasedAlternative (T.XConstructorPattern "Just" [T.Just sName]) (T.XEVar sName)])
  check "topLevelStaticStrings excludes binder shadowed by XEAbs" True
    (IM.null (Codegen.topLevelStaticStrings IS.empty shadowAbs))
  check "topLevelStaticStrings excludes binder shadowed by XConstructorPattern" True
    (IM.null (Codegen.topLevelStaticStrings IS.empty shadowPat))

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
  let neg1 = T.XELet f1 (T.XEAbs x (T.XEAbs p
        (T.XECase (T.XEVar x)
          [ T.XErasedAlternative (T.XConstructorPattern "A" [T.Just y]) (prim T.PSeq [T.XEVar y, T.XEVar p]),
            T.XErasedAlternative (T.XConstructorPattern "B" []) (T.XEVar p)
          ]))) (T.XEVar f1)
      fs1 = A.analyzeWithDirect IS.empty IS.empty familiesEither IM.empty neg1
  check "neg1: constructor field y blocks lifting p" [910] (orderIds fs1 f1)
  check "neg1: complete is False" False (isComp fs1 f1)
  -- 2. Negative 2: ordered common prefix rejects unordered {p, q} intersection.
  let neg2 = T.XELet f2 (T.XEAbs b (T.XEAbs p (T.XEAbs q
        (prim T.PIfThenElse [T.XEVar b, prim T.PSeq [T.XEVar p, T.XEVar q], prim T.PSeq [T.XEVar q, T.XEVar p]])))) (T.XEVar f2)
      fs2 = A.analyzeWithDirect IS.empty IS.empty familiesEither IM.empty neg2
  check "neg2: if b then seq p q else seq q p keeps only [b]" [914] (orderIds fs2 f2)
  check "neg2: complete is False" False (isComp fs2 f2)
  -- 3. Negative 3: non-exhaustive XECase does not lift p.
  let neg3 = T.XELet f3 (T.XEAbs x (T.XEAbs p
        (T.XECase (T.XEVar x)
          [T.XErasedAlternative (T.XConstructorPattern "Just" [T.Nothing]) (T.XEVar p)]))) (T.XEVar f3)
      fs3 = A.analyzeWithDirect IS.empty IS.empty familiesEither IM.empty neg3
  check "neg3: non-exhaustive case keeps only [x]" [910] (orderIds fs3 f3)
  check "neg3: complete is False" False (isComp fs3 f3)
  -- 4. Negative 4: incomplete scrutinee (quotInt) does not penetrate into branches.
  let neg4 = T.XELet f4 (T.XEAbs n (T.XEAbs p
        (prim T.PIfThenElse [prim T.PEqInt [prim T.PQuotInt [T.XEInt 1, T.XEVar n], T.XEInt 0], T.XEVar p, T.XEVar p]))) (T.XEVar f4)
      fs4 = A.analyzeWithDirect IS.empty IS.empty familiesEither IM.empty neg4
  check "neg4: incomplete quotInt condition keeps only [n]" [915] (orderIds fs4 f4)
  check "neg4: complete is False" False (isComp fs4 f4)
  -- 5a. Positive 5a + Expert 2C: ordered common prefix + complete propagation across (if b then p+1 else p+2) + q.
  let posIf = T.XELet f5 (T.XEAbs b (T.XEAbs p (T.XEAbs q
        (prim T.PAddInt [prim T.PIfThenElse [T.XEVar b, prim T.PAddInt [T.XEVar p, T.XEInt 1], prim T.PAddInt [T.XEVar p, T.XEInt 2]], T.XEVar q])))) (T.XEVar f5)
      fs5 = A.analyzeWithDirect IS.empty IS.empty familiesEither IM.empty posIf
  check "pos5a: (if b then p+1 else p+2) + q lifts [b, p, q]" [914, 912, 913] (orderIds fs5 f5)
  check "pos5a: complete is True (Expert 2C)" True (isComp fs5 f5)
  -- 5b. Positive 5b: mixed >=3-constructor ADT (IntMapTree) where familyPlans is empty still gets exhaustive intersection (D5 P0-4).
  let csMixed = M.fromList H.v_compareString [("IntMapNil",(0,0)), ("IntMapTip",(1,2)), ("IntMapBin",(2,4))]
      posMixed = T.XELet f6 (T.XEAbs x (T.XEAbs p
        (T.XECase (T.XEVar x)
          [ T.XErasedAlternative (T.XConstructorPattern "IntMapNil" []) (prim T.PAddInt [T.XEVar p, T.XEInt 1]),
            T.XErasedAlternative (T.XConstructorPattern "IntMapTip" [T.Nothing, T.Nothing]) (prim T.PAddInt [T.XEVar p, T.XEInt 2]),
            T.XErasedAlternative (T.XConstructorPattern "IntMapBin" [T.Nothing, T.Nothing, T.Nothing, T.Nothing]) (prim T.PAddInt [T.XEVar p, T.XEInt 3])
          ]))) (T.XEVar f6)
      fs6 = A.analyzeWithDirect IS.empty IS.empty familiesMixed3 IM.empty posMixed
  check "pos5b: familyPlans drops mixed >=3 ADT" True (M.null (Codegen.familyPlans csMixed [["IntMapNil", "IntMapTip", "IntMapBin"]]))
  check "pos5b: familyExhaustiveness lifts [x, p] on mixed >=3 ADT" [910, 912] (orderIds fs6 f6)
  check "pos5b: mixed >=3 ADT complete is True" True (isComp fs6 f6)
  -- 5c. Positive 5c: ObservedDemand multi-round fixed-point convergence across branches (D5 P0-3).
  let fixedProg =
        T.XELet inner (T.XEAbs x (prim T.PAddInt [T.XEVar x, T.XEInt 1]))
        (T.XELet g1 (T.XEAbs x (T.XEApp (T.XEVar inner) (T.XEVar x)))
        (T.XELet h1 (T.XEAbs x (T.XEApp (T.XEVar inner) (T.XEVar x)))
        (T.XELet outer (T.XEAbs b (T.XEAbs p
          (prim T.PIfThenElse [T.XEVar b, T.XEApp (T.XEVar g1) (T.XEVar p), T.XEApp (T.XEVar h1) (T.XEVar p)])))
          (T.XEVar outer))))
      fsFixed = A.analyzeWithDirect IS.empty IS.empty familiesEither IM.empty fixedProg
  check "pos5c: ObservedDemand re-wakes outer worker across multi-round branch convergence" [914, 912] (orderIds fsFixed outer)
  -- 5d. Positive 5d: emitDemandedLet + generatePreparedProgramWithFamilies emits zero thunk for strict common branch arg.
  let csEither = M.fromList H.v_compareString [("Left",(0,1)), ("Right",(1,1))]
      callProg = T.XELet f5 (T.XEAbs b (T.XEAbs p
        (T.XECase (T.XEVar b)
          [ T.XErasedAlternative (T.XConstructorPattern "Left" [T.Nothing]) (prim T.PAddInt [T.XEVar p, T.XEInt 1]),
            T.XErasedAlternative (T.XConstructorPattern "Right" [T.Nothing]) (prim T.PAddInt [T.XEVar p, T.XEInt 2])
          ])))
        (T.XEAbs y (T.XELet q (prim T.PAddInt [T.XEVar y, T.XEInt 1])
          (T.XEApp (T.XEApp (T.XEVar f5) (T.XEApp (T.XEConstructor "Left") (T.XEInt 0))) (T.XEVar q))))
      letCaseProg = T.XEAbs x (T.XEAbs y (prim T.PSeq [T.XEVar x,
        T.XELet q (prim T.PAddInt [T.XEVar y, T.XEInt 1])
          (T.XECase (T.XEVar x)
            [ T.XErasedAlternative (T.XConstructorPattern "Left" [T.Nothing]) (prim T.PAddInt [T.XEVar q, T.XEInt 1]),
              T.XErasedAlternative (T.XConstructorPattern "Right" [T.Nothing]) (prim T.PAddInt [T.XEVar q, T.XEInt 2])
            ])]))
  case Codegen.generatePreparedProgramWithFamilies familiesEither True S.empty csEither M.empty callProg of
    T.Left err -> fail ("branchDemandChecks codegen failed: " ++ H.unpack err)
    T.Right ((,) _ chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "pos5d: strict branch demand eliminates @mlf.thunk.inline for demanded worker call arg" False
        ("call ptr @mlf.thunk.inline(" `isInfixOf` ir)
  case Codegen.generatePreparedProgramWithFamilies familiesEither True S.empty csEither M.empty letCaseProg of
    T.Left err -> fail ("branchDemandChecks letCaseProg codegen failed: " ++ H.unpack err)
    T.Right ((,) _ chunks) -> do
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
        T.XEAbs argN
          (prim T.PIfThenElse
            [ prim T.PEqInt [var 951, T.XEInt 0],
              T.XEInt 0,
              T.XEApp (var 950) (prim T.PSubInt [var 951, T.XEInt 1])
            ])
      recProg = T.XELetRec [(recFn, recBody)] (var 950)
  case Codegen.generateWorkerProgramWithDirect B.NoStaticBindings "mlf_crate_promo" [(0, recFn)] False (\_ -> M.empty) True S.empty cs M.empty recProg of
    T.Left err -> fail ("directExportWorkerPromotionChecks rec failed: " ++ H.unpack err)
    T.Right ((,,,) _ chunks _ _) -> do
      let ir = unlines (map H.unpack chunks)
      check "promoted recursive export has no @mlf.worker.950 definition" False
        ("define private ptr @mlf.worker.950(" `isInfixOf` ir)
      case functionBlock "define ptr @mlf_crate_promo_w_0(" ir of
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
        T.XEAbs p
          (prim T.PIfThenElse
            [ prim T.PEqInt [T.XEVar p, T.XEInt 0],
              T.XEInt 1,
              T.XEApp (T.XEVar fn) (prim T.PSubInt [T.XEVar p, T.XEInt 1])
            ])
      aliasProg =
        T.XELetRec [(fA, mkLoop fA (name 961))]
          (T.XELetRec [(fB, mkLoop fB (name 963))]
            (T.XEApp (T.XEApp (T.XEConstructor "Pair") (T.XEVar fA)) (T.XEVar fB)))
  case Codegen.generateWorkerProgramWithDirect B.NoStaticBindings "mlf_crate_alias" [(0, fA), (1, fB)] False Codegen.recursiveWorkerAliases True S.empty cs M.empty aliasProg of
    T.Left err -> fail ("directExportWorkerPromotionChecks alias failed: " ++ H.unpack err)
    T.Right ((,,,) _ chunks _ _) -> do
      let ir = unlines (map H.unpack chunks)
      check "aliased slot 0 emitted directly with no private @mlf.worker.960" False
        ("define private ptr @mlf.worker.960(" `isInfixOf` ir)
      check "aliased slot 1 has no private @mlf.worker.962" False
        ("define private ptr @mlf.worker.962(" `isInfixOf` ir)
      case functionBlock "define ptr @mlf_crate_alias_w_1(" ir of
        Nothing -> fail "missing aliased trampoline @mlf_crate_alias_w_1"
        Just body ->
          check "aliased slot 1 musttail-forwards directly to @_w_0" True
            ("musttail call ptr @mlf_crate_alias_w_0(" `isInfixOf` body)
  -- 3. Promoted LazyTailWorker retains worker FunctionPolicy attributes (noinline optnone).
  let lazyFn = name 970
      lazyArg = name 971
      mkPair a b = T.XEApp (T.XEApp (T.XEConstructor "Pair") a) b
      lazyBody =
        T.XEAbs lazyArg
          (prim T.PIfThenElse
            [ prim T.PEqInt [var 971, T.XEInt 0],
              T.XEConstructor "Nil",
              T.XELet (name 972) (mkPair (var 971) (T.XEInt 1))
                (T.XELet (name 973) (mkPair (var 972) (T.XEInt 2))
                  (T.XELet (name 974) (mkPair (var 973) (T.XEInt 3))
                    (T.XEApp (var 970) (prim T.PSubInt [var 971, T.XEInt 1]))))
            ])
      lazyProg = T.XELetRec [(lazyFn, lazyBody)] (var 970)
  case Codegen.generateWorkerProgramWithDirect B.NoStaticBindings "mlf_crate_lazy" [(0, lazyFn)] False (\_ -> M.empty) True S.empty cs M.empty lazyProg of
    T.Left err -> fail ("directExportWorkerPromotionChecks lazy failed: " ++ H.unpack err)
    T.Right ((,,,) _ chunks _ _) -> do
      let ir = unlines (map H.unpack chunks)
      check "promoted LazyTailWorker preserves noinline optnone policy" True
        ("define ptr @mlf_crate_lazy_w_0(ptr %a0) noinline optnone {" `isInfixOf` ir)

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
        T.XEAbs arr
          (T.XEAbs n
            (T.XEAbs i
              (prim T.PIfThenElse
                [ prim T.PEqInt [var 983, var 982],
                  prim T.PIOReturn [T.XEConstructor "()"],
                  prim T.PIOBind
                    [ prim T.PWriteIntArray [var 981, var 983, prim T.PAddInt [var 983, T.XEInt 1]],
                      T.XEAbs ignored
                        (T.XEApp (T.XEApp (T.XEApp (var 980) (var 981)) (var 982))
                          (prim T.PAddInt [var 983, T.XEInt 1]))
                    ]
                ])))
      prog =
        T.XELetRec [(loopFn, loopBody)]
          (prim T.PIOBind
            [ prim T.PNewIntArray [T.XEInt 8, T.XEInt 0],
              T.XEAbs arr (T.XEApp (T.XEApp (T.XEApp (var 980) (var 981)) (T.XEInt 8)) (T.XEInt 0))
            ])
  case Codegen.generate cs prog of
    T.Left err -> fail ("writeIntArrayZeroWbChecks failed: " ++ H.unpack err)
    T.Right ((,) _ chunks) -> do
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

m2CodegenChecks :: IO ()
m2CodegenChecks = do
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
        T.XEAbs dblN
          (T.XEAbs dblAcc
            (prim T.PSeq
              [ var 1012,
                prim T.PIfThenElse
                  [ prim T.PEqInt [var 1011, T.XEInt 0],
                    var 1012,
                    T.XEApp (T.XEApp (var 1010) (prim T.PSubInt [var 1011, T.XEInt 1]))
                      (prim T.PAddDouble [var 1012, T.XEDouble 1.0])
                  ]
              ]))
      dblProg =
        T.XELetRec [(dblLoopFn, dblLoopBody)]
          (prim T.PAddDouble
            [ T.XEApp (T.XEApp (var 1010) (T.XEInt 10)) (T.XEDouble 0.0),
              T.XEApp (T.XEApp (var 1010) (T.XEInt 5)) (T.XEDouble 1.0)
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
        T.XEAbs strictArgA
          (T.XEAbs strictArgB
            (prim T.PSeq [var 1021, T.XEApp (T.XEApp (T.XEConstructor "SPair") (var 1021)) (var 1022)]))
      strictCaller = name 1023
      strictX = name 1024
      strictY = name 1025
      strictProg =
        T.XELet strictWrapperId strictWrapperBody
          (T.XELet strictCaller
            (T.XEAbs strictX
              (T.XEAbs strictY
                (T.XEApp (T.XEApp (T.XEVar strictWrapperId) (var 1024)) (var 1025))))
            (T.XEApp (T.XEApp (T.XEConstructor "Pair")
              (T.XEApp (T.XEApp (var 1023) (T.XEInt 1)) (T.XEInt 2)))
              (T.XEApp (T.XEApp (var 1023) (T.XEInt 3)) (T.XEInt 4))))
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
        T.XELet (name 1033)
          (T.XEAbs arrP
            (T.XEAbs idxP
              (T.XEAbs valP
                (prim T.PRunST
                  [ prim T.PSeq
                      [ var 1032,
                        prim T.PWriteSTArray [var 1030, var 1031, var 1032]
                      ]
                  ]))))
          (var 1033)
      wbRetainProg =
        T.XELet (name 1034)
          (T.XEAbs arrP
            (T.XEAbs idxP
              (T.XEAbs valP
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
        T.XEAbs expCprArg
          (prim T.PIfThenElse
            [ prim T.PEqInt [var 1049, T.XEInt 0],
              T.XEConstructor "Nothing",
              T.XEApp (T.XEConstructor "Just") (prim T.PAddInt [var 1049, T.XEInt 1])
            ])
      expCprProg =
        T.XELet expCprFn expCprBody
          (T.XELetRec
            [ ( name 1041,
                T.XEAbs (name 1042)
                  (T.XELet (name 1043) (T.XEApp (var 1040) (var 1042))
                    (T.XECase (var 1043)
                      [ T.XErasedAlternative (T.XConstructorPattern "Nothing" []) (T.XEInt 0),
                        T.XErasedAlternative (T.XConstructorPattern "Just" [T.Just (name 1044)])
                          (T.XEApp (var 1041) (prim T.PSubInt [var 1044, T.XEInt 2]))
                      ]))
              )
            ]
            (T.XEApp (T.XEApp (T.XEConstructor "Pair") (var 1040)) (var 1041)))
  case Codegen.generatePreparedProgramWithDirectFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty "mlf_crate_m2_cpr" [(0, expCprFn)] True S.empty cs M.empty expCprProg of
    T.Left err -> fail ("m2CodegenChecks exported CPR failed: " ++ H.unpack err)
    T.Right (_, chunks, _, _) -> do
      let ir = unlines (map H.unpack chunks)
      case functionBlock "define ptr @mlf_crate_m2_cpr_w_0(" ir of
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
        T.XEAbs expDblN
          (T.XEAbs expDblAcc
            (prim T.PSeq
              [ var 1052,
                prim T.PIfThenElse
                  [ prim T.PEqInt [var 1051, T.XEInt 0],
                    var 1052,
                    T.XEApp (T.XEApp (var 1050) (prim T.PSubInt [var 1051, T.XEInt 1]))
                      (prim T.PAddDouble [var 1052, T.XEDouble 1.0])
                  ]
              ]))
      expDblProg = T.XELetRec [(expDblFn, expDblBody)] (var 1050)
      expDblHints = IM.fromList [(1051, SH.HintInt), (1052, SH.HintDouble)]
      expDblFacts = WW.CodegenFacts CF.emptyFacts IM.empty expDblHints
  case Codegen.generatePreparedProgramWithDirectFamiliesFacts expDblFacts B.NoStaticBindings M.empty "mlf_crate_m2_ww" [(0, expDblFn)] True S.empty cs M.empty expDblProg of
    T.Left err -> fail ("m2CodegenChecks exported ReturnDouble failed: " ++ H.unpack err)
    T.Right (_, chunks, _, _) -> do
      let ir = unlines (map H.unpack chunks)
      case functionBlock "define ptr @mlf_crate_m2_ww_w_0(" ir of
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
        T.XEAbs prodOrderP
          (T.XECase (var 1061)
            [ T.XErasedAlternative (T.XConstructorPattern "Pair" [T.Just prodOrderA, T.Just prodOrderR])
                (prim T.PAddInt [var 1063, var 1062])
            ])
      prodOrderProg =
        T.XELet prodOrderFn prodOrderBody
          (T.XEApp (var 1060)
            (T.XEApp (T.XEApp (T.XEConstructor "Pair") (prim T.PPanic [T.XEString "P01_A"]))
              (prim T.PPanic [T.XEString "P01_R"])))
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
        T.XELet capOrdY (prim T.PPanic [T.XEString "P02_Y"])
          (T.XELet capOrdF
            (T.XEAbs capOrdX (T.XEAbs capOrdDead (prim T.PAddInt [var 1072, var 1070])))
            (prim T.PAddInt [T.XEInt 1, T.XEApp (T.XEApp (var 1071) (prim T.PPanic [T.XEString "P02_X"])) (T.XEInt 0)]))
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
        T.XELetRec
          [ ( mutF,
              T.XEAbs mutN1
                (T.XEAbs mutDead
                  (prim T.PIfThenElse
                    [ prim T.PEqInt [var 1082, T.XEInt 0],
                      T.XEInt 1,
                      T.XEApp (var 1081) (prim T.PSubInt [var 1082, T.XEInt 1])
                    ]))
            ),
            ( mutG,
              T.XEAbs mutN2
                (prim T.PIfThenElse
                  [ prim T.PEqInt [var 1084, T.XEInt 0],
                    T.XEInt 2,
                    T.XEApp (T.XEApp (var 1080) (prim T.PSubInt [var 1084, T.XEInt 1])) (T.XEInt 0)
                  ])
            )
          ]
          (T.XEApp (T.XEApp (var 1080) (T.XEInt 100)) (T.XEInt 0))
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
        T.XELet dblCaseFn
          (T.XEAbs dblCaseS
            (T.XELet dblCaseX (T.XEDouble 1.25)
              (prim T.PEqDouble
                [ T.XECase (var 1091)
                    [ T.XErasedAlternative (T.XConstructorPattern "A" []) (prim T.PAddDouble [var 1092, T.XEDouble 1.0]),
                      T.XErasedAlternative (T.XConstructorPattern "B" []) (prim T.PSubDouble [var 1092, T.XEDouble 1.0])
                    ],
                  var 1092
                ])))
          (T.XEApp (var 1090) (T.XEConstructor "A"))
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
        T.XEAbs (name xId)
          (prim T.PRunST
            [ prim T.PSTBind
                [ prim T.PNewSTArray [T.XEInt 1, var dId],
                  T.XEAbs (name aId)
                    (prim T.PSeq [var xId, prim T.PWriteSTArray [var aId, T.XEInt 0, var xId]])
                ]
            ])
      wbPairProg fwd =
        let c1 = mkWriteClosure 1101 1102 1100
            c2 = mkWriteClosure 1103 1104 1100
         in T.XELet (name 1100) (T.XEInt 0)
              (if fwd
               then T.XEApp (T.XEApp (T.XEConstructor "Pair") c1) c2
               else T.XEApp (T.XEApp (T.XEConstructor "Pair") c2) c1)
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
          T.XEAbs (name xId)
            (prim T.PRunST
              [ prim T.PSTBind
                  [ prim T.PNewSTArray [T.XEInt 1, var dId],
                    T.XEAbs (name aId)
                      (prim T.PSeq
                        [ var xId,
                          prim T.PSeq
                            [ prim T.PWriteSTArray [var aId, T.XEInt 0, var xId],
                              T.XEApp (var fnId) (var xId)
                            ]
                        ])
                  ]
              ])
        )
      recWbProg =
        T.XELet (name 1110) (T.XEInt 0)
          (T.XELetRec [mkRecWriteWorker 1111 1112 1113 1110]
            (T.XELetRec [mkRecWriteWorker 1114 1115 1116 1110]
              (T.XEApp (T.XEApp (T.XEConstructor "Pair") (var 1111)) (var 1114))))
      recWbFacts = WW.CodegenFacts CF.emptyFacts IM.empty (IM.singleton 1112 SH.HintInt)
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts recWbFacts B.NoStaticBindings M.empty True S.empty cs M.empty recWbProg of
    T.Left err -> fail ("m2CodegenChecks P0 #8 recursiveWorkerKey failed: " ++ H.unpack err)
    T.Right (_, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      check "P0 #8 recursiveWorkerKey keeps @mlf.worker.1111 distinct from @mlf.worker.1114" True
        ("define private ptr @mlf.worker.1111(" `isInfixOf` ir && "define private ptr @mlf.worker.1114(" `isInfixOf` ir)
  -- 11. Astra R2 P0a: JoinRec worker (`f x dead = letrec loop m = if m then Pair x 2 else loop True in loop x`)
  -- leaves `x` ParamBoxedLazy in WW; `StrictFields.infer` MUST NOT trust synthetic `eraseJoinsForAnalysis` seq
  -- to mark lazy `Pair[0]` WHNF, so consumer `case f (eqInt (quotInt 1 1) 1) 0 of Pair b _ -> if b then 7 else 9`
  -- keeps `@mlf.force(` on `b`.
  let mkJoinRecPairProg consumer =
        let fName = name 1120
            xName = name 1121
            deadName = name 1122
            loopName = name 1123
            mName = name 1124
            bName = name 1125
            thunkBool = prim T.PEqInt [prim T.PQuotInt [T.XEInt 1, T.XEInt 1], T.XEInt 1]
         in T.XELet fName
              (T.XEAbs xName
                (T.XEAbs deadName
                  (T.XELetRec
                    [ ( loopName,
                        T.XEAbs mName
                          (prim T.PIfThenElse
                            [ var 1124,
                              T.XEApp (T.XEApp (T.XEConstructor "Pair") (var 1121)) (T.XEInt 2),
                              T.XEApp (var 1123) (T.XEBool True)
                            ])
                      )
                    ]
                    (T.XEApp (var 1123) (var 1121)))))
              (T.XECase (T.XEApp (T.XEApp (var 1120) thunkBool) (T.XEInt 0))
                [ T.XErasedAlternative (T.XConstructorPattern "Pair" [T.Just bName, T.Nothing]) consumer ])
      p0aProg = mkJoinRecPairProg (prim T.PIfThenElse [var 1125, T.XEInt 7, T.XEInt 9])
  case Codegen.generatePreparedProgramWithStaticFamiliesFacts WW.emptyCodegenFacts B.NoStaticBindings M.empty True S.empty cs M.empty p0aProg of
    T.Left err -> fail ("m2CodegenChecks Astra R2 P0a failed: " ++ H.unpack err)
    T.Right (entry, chunks) -> do
      let ir = unlines (map H.unpack chunks)
      case functionBlock ("define private ptr " ++ H.unpack entry ++ "(") ir of
        Nothing -> fail ("Astra R2 P0a missing entry " ++ H.unpack entry)
        Just body ->
          check "Astra R2 P0a consumer forces lazy Pair[0] field b before branch" True
            ("call ptr @mlf.force(" `isInfixOf` body)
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
                [ prim T.PNewSTArray [T.XEInt 1, T.XEBool False],
                  T.XEAbs p0bArr
                    (prim T.PSTBind
                      [ prim T.PWriteSTArray [var 1126, T.XEInt 0, var 1125],
                        T.XEAbs (name 1127) (prim T.PReadSTArray [var 1126, T.XEInt 0])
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
        T.XELetRec
          [ ( aliasF,
              T.XEAbs aliasN
                (T.XEAbs aliasDead
                  (prim T.PIfThenElse
                    [ prim T.PEqInt [var 1131, T.XEInt 0],
                      T.XEInt 1,
                      T.XELet aliasR
                        (T.XEApp (T.XEApp (var 1130) (prim T.PSubInt [var 1131, T.XEInt 1])) (T.XEInt 0))
                        (var 1133)
                    ]))
            )
          ]
          (T.XEApp (T.XEApp (var 1130) (T.XEInt 100)) (T.XEInt 0))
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
      tBoolFn = T.XArrow tBool tBool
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
  -- by synthetic `CJump` `PSeq` in `StrictFields.infer`; consumer `if b then 7 else 9` keeps `@mlf.force(`.
  let mkLocalJoinRecPairProg consumer =
        let fName = name 1150
            deadName = name 1151
            loopName = name 1152
            mName = name 1153
            pName = name 1154
            bName = name 1155
            yName = name 1156
            qName = name 1157
            thunkBool = prim T.PEqInt [prim T.PQuotInt [T.XEInt 1, T.XEInt 1], T.XEInt 1]
         in T.XELet fName
              (T.XEAbs deadName
                (T.XELetRec
                  [ ( loopName,
                      T.XEAbs mName
                        (T.XEAbs pName
                          (prim T.PIfThenElse
                            [ var 1153,
                              T.XECase (var 1154)
                                [ T.XErasedAlternative (T.XConstructorPattern "Pair" [T.Just bName, T.Nothing]) consumer ],
                              T.XEApp (T.XEApp (var 1152) (T.XEBool True)) (var 1154)
                            ]))
                    )
                  ]
                  (T.XELet yName thunkBool
                    (T.XELet qName (T.XEApp (T.XEApp (T.XEConstructor "Pair") (var 1156)) (T.XEInt 2))
                      (T.XEApp (T.XEApp (var 1152) (var 1156)) (var 1157))))))
              (T.XEApp (var 1150) (T.XEInt 0))
      localP0aProg = mkLocalJoinRecPairProg (prim T.PIfThenElse [var 1155, T.XEInt 7, T.XEInt 9])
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
        Just body ->
          check "Astra R2 local-let JoinRec P0a keeps @mlf.force( on Pair[0] field b" True
            ("call ptr @mlf.force(" `isInfixOf` body)
  -- 16. Astra R2 pre-review P0b: Same local `let y / let q = Pair y 2` in `JoinRec` body with `writeSTArray a 0 b`
  -- + `HintBool b` MUST preserve same-slot/same-value `@mlf.wb.slot(` in target worker's `state.valid.*`.
  let localP0bArr = name 1158
      localP0bProg =
        mkLocalJoinRecPairProg
          (prim T.PRunST
            [ prim T.PSTBind
                [ prim T.PNewSTArray [T.XEInt 1, T.XEBool False],
                  T.XEAbs localP0bArr
                    (prim T.PSTBind
                      [ prim T.PWriteSTArray [var 1158, T.XEInt 0, var 1155],
                        T.XEAbs (name 1159) (prim T.PReadSTArray [var 1158, T.XEInt 0])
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
        T.XELetRec
          [ ( mutAF,
              T.XEAbs mutAN1
                (T.XEAbs mutADead
                  (prim T.PIfThenElse
                    [ prim T.PEqInt [var 1162, T.XEInt 0],
                      T.XEInt 1,
                      T.XELet mutAR (T.XEApp (var 1161) (prim T.PSubInt [var 1162, T.XEInt 1])) (var 1164)
                    ]))
            ),
            ( mutAG,
              T.XEAbs mutAN2
                (prim T.PIfThenElse
                  [ prim T.PEqInt [var 1165, T.XEInt 0],
                    T.XEInt 2,
                    T.XEApp (T.XEApp (var 1160) (prim T.PSubInt [var 1165, T.XEInt 1])) (T.XEInt 0)
                  ])
            )
          ]
          (T.XEApp (T.XEApp (var 1160) (T.XEInt 100)) (T.XEInt 0))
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
  -- must pad `g` via `workerTailEdgesCore` so BOTH `f -> g` and `g -> f` emit `musttail`.
  let mutJF = name 1170
      mutJG = name 1171
      mutJN1 = name 1172
      mutJDead = name 1173
      mutJLoop = name 1174
      mutJK = name 1175
      mutJN2 = name 1176
      mutJoinProg =
        T.XELetRec
          [ ( mutJF,
              T.XEAbs mutJN1
                (T.XEAbs mutJDead
                  (T.XELetRec
                    [ ( mutJLoop,
                        T.XEAbs mutJK
                          (prim T.PIfThenElse
                            [ prim T.PEqInt [var 1175, T.XEInt 0],
                              T.XEInt 1,
                              T.XEApp (var 1174) (prim T.PSubInt [var 1175, T.XEInt 1])
                            ])
                      )
                    ]
                    (prim T.PIfThenElse
                      [ prim T.PEqInt [var 1172, T.XEInt 0],
                        T.XEApp (var 1174) (T.XEInt 1),
                        T.XEApp (var 1171) (prim T.PSubInt [var 1172, T.XEInt 1])
                      ])))
            ),
            ( mutJG,
              T.XEAbs mutJN2
                (prim T.PIfThenElse
                  [ prim T.PEqInt [var 1176, T.XEInt 0],
                    T.XEInt 2,
                    T.XEApp (T.XEApp (var 1170) (prim T.PSubInt [var 1176, T.XEInt 1])) (T.XEInt 0)
                  ])
            )
          ]
          (T.XEApp (T.XEApp (var 1170) (T.XEInt 100)) (T.XEInt 0))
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

run :: IO ()
run = m2CodegenChecks >> writeIntArrayZeroWbChecks >> directExportWorkerPromotionChecks >> branchDemandChecks >> staticStringExportChecks >> cprResultChecks >> checkedSpineChecks >> intMapProjectionChecks >> buildHelperChecks >> demandedApplicationChecks >> multiApplyChecks >> factoryCacheChecks >> freeNameChecks >> checkedWitnessChecks >> fieldListChecks >> fieldRecordChecks >> privateCaptureChecks >> mergeChecks >> entryChecks >> captureChecks >> demandFixedChecks

main :: IO ()
main = run >> putStrLn "LLVM ordered demand and capture controls passed"
