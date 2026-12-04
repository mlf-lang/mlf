{-# LANGUAGE OverloadedStrings #-}
module OptimizationLLVM (run, main) where

import Control.Monad (forM_, unless)
import Control.Exception (ErrorCall, displayException, evaluate, try)
import qualified Bootstrap.LLVM.StrictFields as Fields
import Data.List (find, isInfixOf)
import qualified Data.Map.Lazy as Map
import qualified Data.Set as Set
import qualified Bootstrap.LLVM.Codegen as Codegen
import qualified Bootstrap.LLVM.Analysis as A
import qualified Bootstrap.LLVM.Kernel as K
import qualified Bootstrap.LLVM.Optimize as O
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.Set as S
import qualified Bootstrap.Types as T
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

-- Independent host interpreter of the entry-prefix contract. All expression
-- forms go through it, including unknown calls, recursive lets and branches.
reference :: Map.Map H.Int A.WorkerFunction -> Map.Map H.Int Prefix -> T.XErased -> Prefix
reference fs local term = case term of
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
  T.XELet n rhs body -> reference fs (Map.insert (O.nameId n) (go rhs) local) body
  T.XELetRec bindings body -> reference fs
    (foldr (\(n, _) -> Map.insert (O.nameId n) ([], False)) local bindings) body
  T.XECase subject [T.XErasedAlternative (T.XDefaultPattern binder) body] -> case binder of
    T.Nothing -> go body
    T.Just n -> reference fs (Map.insert (O.nameId n) (go subject) local) body
  T.XECase subject _ -> barrier (go subject)
  T.XEApp _ _ -> application term []
  where
    go = reference fs local
    application (T.XEApp f arg) args = application f (arg:args)
    application (T.XEPrimitive T.PIfThenElse) [condition, _, _] = barrier (go condition)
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
         worker 5 [] (prim T.PIfThenElse [T.XEBool False,unused,unused]),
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

-- The raw argument is a value only for the single-entry, one-capture case.
-- Repeated occurrences use one capture. A second capture and a re-enterable
-- callback still need their normal environments.
privateCaptureChecks :: IO ()
privateCaptureChecks = do
  let boxed t = T.XEApp (T.XEConstructor "Box") t
      multiply a b = prim T.PMulInt [a,b]
      ir term = case Codegen.generate (M.fromList H.v_compareString [("Box",(17,1))]) term of
        T.Left why -> fail (H.unpack why)
        T.Right (_,chunks) -> pure (unlines (map H.unpack chunks))
      one = T.XEAbs (name 1) (boxed (multiply (var 1) (var 1)))
      two = T.XEAbs (name 1) (T.XEAbs (name 2) (boxed (multiply (var 1) (var 2))))
      reusable = T.XEAbs (name 1) (T.XEAbs (name 2) (multiply (var 1) (var 2)))
      direct line = "call ptr @mlf_thunk(ptr @mlf.code." `isInfixOf` line &&
                    ", ptr %" `isInfixOf` line
  a <- ir one
  b <- ir two
  c <- ir reusable
  check "one private capture can be the callback argument" True (any direct (lines a))
  check "two private captures use separate slots" True
    ("call ptr @mlf.allocate.thunk.fill.2(ptr @mlf.code." `isInfixOf` b)
  check "reusable function reads a capture slot" True
    ("getelementptr i8, ptr %env, i64 8" `isInfixOf` c)
  check "reusable function does not use the private thunk convention" False (any direct (lines c))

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

intBitwiseTotalChecks :: IO ()
intBitwiseTotalChecks = do
  let mix63Body = prim T.PAndInt
        [ prim T.PXorInt
            [ prim T.PAddInt [prim T.PMulInt [var 1, T.XEInt 1103515245], prim T.PAddInt [var 2, T.XEInt 12345]]
            , prim T.PUnsignedShiftRInt [var 1, T.XEInt 11]
            ]
        , T.XEInt 1073741823
        ]
      mix63Demand = A.entryDemand M.empty M.empty mix63Body
      negShiftDemand = A.entryDemand M.empty M.empty
        (prim T.PAddInt [prim T.PShiftLInt [var 1, T.XEInt (-1)], var 2])
      varShiftDemand = A.entryDemand M.empty M.empty
        (prim T.PAddInt [prim T.PUnsignedShiftRInt [var 1, var 3], var 2])
      bitCountDemand = A.entryDemand M.empty M.empty
        (prim T.PAddInt [prim T.PPopCountInt [var 1], prim T.PCountLeadingZerosInt [var 2]])
      unsignedLtDemand = A.entryDemand M.empty M.empty
        (prim T.PSeq [prim T.PUnsignedLtInt [var 1, var 2], var 3])
      ir term = case Codegen.generatePreparedProgram True S.empty M.empty M.empty term of
        T.Left why -> fail (H.unpack why)
        T.Right (_,chunks) -> pure (unlines (map H.unpack chunks))
      -- Caller passes non-trivial xorInt expression as second arg to mix63 -> zero thunk!
      mix63Prog = T.XELet (name 10) (T.XEAbs (name 1) (T.XEAbs (name 2) mix63Body))
        (T.XEAbs (name 3) (T.XEAbs (name 4)
          (T.XEApp (T.XEApp (var 10) (var 3)) (prim T.PXorInt [var 3, var 4]))))
      bitwiseProg = T.XEAbs (name 1) (T.XEAbs (name 2)
        (prim T.PAddInt
          [ prim T.POrInt [prim T.PAndInt [var 1, var 2], prim T.PXorInt [var 1, var 2]]
          , prim T.PAddInt
              [ prim T.PShiftRInt [prim T.PShiftLInt [var 1, T.XEInt 3], T.XEInt 2]
              , prim T.PAddInt
                  [ prim T.PCountLeadingZerosInt [var 1]
                  , prim T.PAddInt [prim T.PCountTrailingZerosInt [var 1], prim T.PPopCountInt [var 2]]
                  ]
              ]
          ]))
      ultProg = T.XEAbs (name 1) (T.XEAbs (name 2) (prim T.PUnsignedLtInt [var 1, var 2]))
      -- Negative shift in lazy constructor field must stay suspended (not readyTotal)!
      irBox term = case Codegen.generatePreparedProgram True S.empty (M.fromList H.v_compareString [("Box",(17,1))]) M.empty term of
        T.Left why -> fail (H.unpack why)
        T.Right (_,chunks) -> pure (unlines (map H.unpack chunks))
      lazyNegShift = T.XEAbs (name 1) (T.XEApp (T.XEConstructor "Box") (prim T.PShiftLInt [var 1, T.XEInt (-1)]))
  check "mix63 body demands both a and k completely" ([1, 2], True)
    (map O.nameId (A.demandNames mix63Demand), A.demandComplete mix63Demand)
  check "negative literal shift sets a demand barrier before later args" ([1], False)
    (map O.nameId (A.demandNames negShiftDemand), A.demandComplete negShiftDemand)
  check "variable shift sets a demand barrier before later args" ([1, 3], False)
    (map O.nameId (A.demandNames varShiftDemand), A.demandComplete varShiftDemand)
  check "bit-count primitives are total and demand both args" ([1, 2], True)
    (map O.nameId (A.demandNames bitCountDemand), A.demandComplete bitCountDemand)
  check "unsignedLtInt is total and preserves later seq demand" ([1, 2, 3], True)
    (map O.nameId (A.demandNames unsignedLtDemand), A.demandComplete unsignedLtDemand)
  mixIr <- ir mix63Prog
  bwIr <- ir bitwiseProg
  ultIr <- ir ultProg
  negIr <- irBox lazyNegShift
  check "mix63 caller allocates zero thunks for xorInt argument" False
    ("call ptr @mlf.allocate.thunk" `isInfixOf` mixIr || "call ptr @mlf_thunk(" `isInfixOf` mixIr)
  check "mix63 body inlines lshr and xor fast paths" True
    ("lshr i64 " `isInfixOf` mixIr && "xor i64 " `isInfixOf` mixIr)
  check "bitwise and bit-count primitives emit inline LLVM ops and intrinsics" True
    ("or i64 " `isInfixOf` bwIr &&
     "xor i64 " `isInfixOf` bwIr &&
     "shl i64 " `isInfixOf` bwIr &&
     "ashr i64 " `isInfixOf` bwIr &&
     "@llvm.ctlz.i64(" `isInfixOf` bwIr &&
     "@llvm.cttz.i64(" `isInfixOf` bwIr &&
     "@llvm.ctpop.i64(" `isInfixOf` bwIr)
  check "unsignedLtInt emits inline icmp ult i64 fast path" True
    ("icmp ult i64 " `isInfixOf` ultIr)
  check "negative literal shift inside constructor field stays suspended" True
    ("call ptr @mlf_thunk(" `isInfixOf` negIr || "call ptr @mlf.allocate.thunk" `isInfixOf` negIr)

unboxedInt64Checks :: IO ()
unboxedInt64Checks = do
  let ir term = case Codegen.generatePreparedProgram True S.empty M.empty M.empty term of
        T.Left why -> fail (H.unpack why)
        T.Right (_,chunks) -> pure (unlines (map H.unpack chunks))
      mix64Body = prim T.PXorInt
        [ prim T.PAddInt
            [ prim T.PMulInt [var 1, T.XEInt 6364136223846793005]
            , prim T.PAddInt [var 2, T.XEInt 1442695040888963407]
            ]
        , prim T.PUnsignedShiftRInt [var 1, T.XEInt 17]
        ]
      goInt64 = T.XELet (name 10) (T.XEAbs (name 1) (T.XEAbs (name 2) mix64Body))
        (T.XELetRec
          [ ( name 11
            , T.XEAbs (name 3) (T.XEAbs (name 4)
                (prim T.PIfThenElse
                  [ prim T.PEqInt [var 3, T.XEInt 0]
                  , var 4
                  , T.XELet (name 5) (T.XEApp (T.XEApp (var 10) (var 4)) (var 3))
                      (prim T.PSeq [var 5, T.XEApp (T.XEApp (var 11) (prim T.PSubInt [var 3, T.XEInt 1])) (var 5)])
                  ]))
            )
          ]
          (T.XEAbs (name 6) (T.XEAbs (name 7) (T.XEApp (T.XEApp (var 11) (var 6)) (var 7)))))
      goLazy = T.XELet (name 10) (T.XEAbs (name 1) (T.XEAbs (name 2) mix64Body))
        (T.XELetRec
          [ ( name 12
            , T.XEAbs (name 8) (T.XEAbs (name 3) (T.XEAbs (name 4)
                (prim T.PIfThenElse
                  [ prim T.PEqInt [var 3, T.XEInt 0]
                  , var 4
                  , T.XELet (name 5) (T.XEApp (T.XEApp (var 10) (var 4)) (var 3))
                      (prim T.PSeq [var 5, T.XEApp (T.XEApp (T.XEApp (var 12) (var 8)) (prim T.PSubInt [var 3, T.XEInt 1])) (var 5)])
                  ])))
            )
          ]
          (T.XEAbs (name 9) (T.XEAbs (name 6) (T.XEAbs (name 7) (T.XEApp (T.XEApp (T.XEApp (var 12) (var 9)) (var 6)) (var 7))))))
      -- Non-terminating loop where acc is NOT demanded before recursing -> must NOT unbox acc!
      infLoop = T.XELetRec
        [ ( name 13
          , T.XEAbs (name 3) (T.XEAbs (name 4)
              (prim T.PIfThenElse
                [ prim T.PEqInt [var 3, T.XEInt 0]
                , var 4
                , T.XEApp (T.XEApp (var 13) (prim T.PSubInt [var 3, T.XEInt 1])) (var 4)
                ]))
          )
        ]
        (T.XEAbs (name 6) (T.XEAbs (name 7) (T.XEApp (T.XEApp (var 13) (var 6)) (var 7))))
      -- Polymorphic identity -> must NOT be admitted!
      polyId = T.XELet (name 14) (T.XEAbs (name 1) (var 1)) (T.XEAbs (name 2) (T.XEApp (var 14) (var 2)))
      -- Lazy dead quotInt 1 0 in let -> must NOT be admitted!
      lazyDeadDiv = T.XELet (name 15)
        (T.XEAbs (name 1)
          (T.XELet (name 2) (prim T.PQuotInt [T.XEInt 1, T.XEInt 0])
            (prim T.PIfThenElse [prim T.PEqInt [var 1, T.XEInt 0], T.XEInt 42, var 2])))
        (T.XEAbs (name 3) (T.XEApp (var 15) (var 3)))
      -- Strict partial quotInt -> admitted with [True, True] and guards /0 & INT64_MIN / -1!
      strictQuot = T.XELet (name 16)
        (T.XEAbs (name 1) (T.XEAbs (name 2) (prim T.PQuotInt [var 1, var 2])))
        (T.XEAbs (name 3) (T.XEAbs (name 4) (T.XEApp (T.XEApp (var 16) (var 3)) (var 4))))
      -- Edge case 1: branch cross-parameter evaluation order mismatch
      -- g flag a b = if eqInt flag 0 then addInt a b else addInt b a
      branchReorder = T.XELet (name 17)
        (T.XEAbs (name 1) (T.XEAbs (name 2) (T.XEAbs (name 3)
          (prim T.PIfThenElse [prim T.PEqInt [var 1, T.XEInt 0],
            prim T.PAddInt [var 2, var 3],
            prim T.PAddInt [var 3, var 2]]))))
        (T.XEAbs (name 4) (T.XEAbs (name 5) (T.XEAbs (name 6)
          (T.XEApp (T.XEApp (T.XEApp (var 17) (var 4)) (var 5)) (var 6)))))
      -- Edge case 2a: bool ptr param forced BEFORE i64 param: h2 flag x = if flag then x else addInt x 1
      boolBeforeInt = T.XELet (name 18)
        (T.XEAbs (name 1) (T.XEAbs (name 2)
          (prim T.PIfThenElse [var 1, var 2, prim T.PAddInt [var 2, T.XEInt 1]])))
        (T.XEAbs (name 3) (T.XEAbs (name 4) (T.XEApp (T.XEApp (var 18) (var 3)) (var 4))))
      -- Edge case 2b: bool ptr param NOT in A.strict (guarded by eqInt a 0):
      -- h3 a flag x = if eqInt a 0 then (if flag then x else addInt x 1) else (if flag then addInt x 2 else addInt x 3)
      -- Wrapper MUST force a -> flag -> x (including @mlf.force.worker on flag!)
      boolNotEntryStrict = T.XELet (name 19)
        (T.XEAbs (name 1) (T.XEAbs (name 2) (T.XEAbs (name 3)
          (prim T.PIfThenElse [prim T.PEqInt [var 1, T.XEInt 0],
            prim T.PIfThenElse [var 2, var 3, prim T.PAddInt [var 3, T.XEInt 1]],
            prim T.PIfThenElse [var 2, prim T.PAddInt [var 3, T.XEInt 2], prim T.PAddInt [var 3, T.XEInt 3]]]))))
        (T.XEAbs (name 4) (T.XEAbs (name 5) (T.XEAbs (name 6)
          (T.XEApp (T.XEApp (T.XEApp (var 19) (var 4)) (var 5)) (var 6)))))
      -- Edge case 3: partial let RHS preceded by another partial expression before use:
      -- f x = let a = shiftLInt 1 (-1) in addInt (quotInt x 0) a
      -- MUST NOT eagerly evaluate a before quotInt x 0!
      partialBeforeLet = T.XELet (name 20)
        (T.XEAbs (name 1)
          (T.XELet (name 2) (prim T.PShiftLInt [T.XEInt 1, T.XEInt (-1)])
            (prim T.PAddInt [prim T.PQuotInt [var 1, T.XEInt 0], var 2])))
        (T.XEAbs (name 3) (T.XEApp (var 20) (var 3)))
      -- Edge case 4: caller passes unforced ptr Bool to callee expecting forced ptr Bool
      -- g flag x = if flag then x else addInt x 1
      -- f n flag x = if eqInt n 0 then x else g flag x
      unforcedPtrCall = T.XELet (name 21)
        (T.XEAbs (name 1) (T.XEAbs (name 2)
          (prim T.PIfThenElse [var 1, var 2, prim T.PAddInt [var 2, T.XEInt 1]])))
        (T.XELet (name 22)
          (T.XEAbs (name 3) (T.XEAbs (name 4) (T.XEAbs (name 5)
            (prim T.PIfThenElse [prim T.PEqInt [var 3, T.XEInt 0], var 5,
              T.XEApp (T.XEApp (var 21) (var 4)) (var 5)]))))
          (T.XEAbs (name 6) (T.XEAbs (name 7) (T.XEAbs (name 8)
            (T.XEApp (T.XEApp (T.XEApp (var 22) (var 6)) (var 7)) (var 8))))))
      -- Edge case 5 (Auditor IntRec dead): nested lazy let chain before branch
      -- f n = let u = quotInt 1 0; v = addInt u u in if eqInt n 0 then 7 else addInt v v
      nestedDeadLet = T.XELet (name 23)
        (T.XEAbs (name 1)
          (T.XELet (name 2) (prim T.PQuotInt [T.XEInt 1, T.XEInt 0])
            (T.XELet (name 3) (prim T.PAddInt [var 2, var 2])
              (prim T.PIfThenElse [prim T.PEqInt [var 1, T.XEInt 0], T.XEInt 7, prim T.PAddInt [var 3, var 3]]))))
        (T.XEAbs (name 4) (T.XEApp (var 23) (var 4)))
      -- Edge case 6 (Auditor IntOrder quotInt (-1) barrier):
      -- g x y n = seq (quotInt x (-1)) (seq (addInt x y) (if eqInt n 0 then addInt x y else g x y (subInt n 1)))
      -- MUST NOT force y or n before quotInt x (-1) runs!
      quotNeg1Order = T.XELetRec
        [(name 24, T.XEAbs (name 1) (T.XEAbs (name 2) (T.XEAbs (name 3)
          (prim T.PSeq [prim T.PQuotInt [var 1, T.XEInt (-1)],
            prim T.PSeq [prim T.PAddInt [var 1, var 2],
              prim T.PIfThenElse [prim T.PEqInt [var 3, T.XEInt 0], prim T.PAddInt [var 1, var 2],
                T.XEApp (T.XEApp (T.XEApp (var 24) (var 1)) (var 2)) (prim T.PSubInt [var 3, T.XEInt 1])]]]))))]
        (T.XEAbs (name 4) (T.XEAbs (name 5) (T.XEAbs (name 6)
          (T.XEApp (T.XEApp (T.XEApp (var 24) (var 4)) (var 5)) (var 6)))))
      -- Edge case 7 (Auditor intrecurtotal): recursive callee can diverge, MUST NOT be hoisted before branch!
      -- spin x = if eqInt x 0 then spin x else addInt x 1
      -- h n = let u = spin n in if eqInt n 0 then 7 else addInt u u
      divergingCalleeLet = T.XELetRec
        [(name 25, T.XEAbs (name 1)
          (prim T.PIfThenElse [prim T.PEqInt [var 1, T.XEInt 0], T.XEApp (var 25) (var 1), prim T.PAddInt [var 1, T.XEInt 1]]))]
        (T.XELet (name 26)
          (T.XEAbs (name 2)
            (T.XELet (name 3) (T.XEApp (var 25) (var 2))
              (prim T.PIfThenElse [prim T.PEqInt [var 2, T.XEInt 0], T.XEInt 7, prim T.PAddInt [var 3, var 3]])))
          (T.XEAbs (name 4) (T.XEApp (var 26) (var 4))))
      plansOf term = K.int64Workers (A.analyze term) S.empty
      planOf n term = case M.lookup O.compareName (name n) (plansOf term) of
        T.Nothing -> Nothing
        T.Just (mask, order) -> Just (mask, map O.nameId order)
  check "mix64 and recursive int64 loop both get [True, True] i64 plans with ordered forcing"
    (Just ([True, True], [1, 2]), Just ([True, True], [3, 4]))
    (planOf 10 goInt64, planOf 11 goInt64)
  check "goLazy gets mixed [False, True, True] i64 plan preserving lazy unused param"
    (Just ([False, True, True], [3, 4]))
    (planOf 12 goLazy)
  check "infinite loop without pre-recursion acc demand is rejected from i64 workers"
    Nothing
    (planOf 13 infLoop)
  check "polymorphic identity is rejected from i64 workers"
    Nothing
    (planOf 14 polyId)
  check "lazy dead quotInt 1 0 in let is rejected from i64 workers"
    Nothing
    (planOf 15 lazyDeadDiv)
  check "strict quotInt worker gets [True, True] i64 plan"
    (Just ([True, True], [1, 2]))
    (planOf 16 strictQuot)
  check "branch cross-parameter demand reorder (a+b vs b+a) is rejected from i64 workers"
    Nothing
    (planOf 17 branchReorder)
  check "bool-before-int worker preserves exact forceOrder [flag, x] with mask [False, True]"
    (Just ([False, True], [1, 2]))
    (planOf 18 boolBeforeInt)
  check "non-entry-strict bool worker preserves forceOrder [a, flag, x] with mask [True, False, True]"
    (Just ([True, False, True], [1, 2, 3]))
    (planOf 19 boolNotEntryStrict)
  check "partial let RHS after earlier partial operand is rejected from i64 workers"
    Nothing
    (planOf 20 partialBeforeLet)
  check "caller passing unforced ptr Bool to callee expecting forced ptr Bool is rejected"
    (Just ([False, True], [1, 2]), Nothing)
    (planOf 21 unforcedPtrCall, planOf 22 unforcedPtrCall)
  check "nested lazy dead let chain (u = quotInt 1 0; v = u + u) is rejected from i64 workers"
    Nothing
    (planOf 23 nestedDeadLet)
  check "seq (quotInt x (-1)) acts as partial barrier preventing forcing y/n ahead of overflow"
    Nothing
    (planOf 24 quotNeg1Order)
  check "lazy let calling recursive worker (spin n) before branch is rejected from i64 workers"
    Nothing
    (planOf 26 divergingCalleeLet)
  goIr <- ir goInt64
  quotIr <- ir strictQuot
  h3Ir <- ir boolNotEntryStrict
  check "goInt64 emits @mlf.i64 workers with raw i64 ops and musttail call i64" True
    ("define private i64 @mlf.i64.10(i64 %a0, i64 %a1)" `isInfixOf` goIr &&
     "define private i64 @mlf.i64.11(i64 %a0, i64 %a1)" `isInfixOf` goIr &&
     "musttail call i64 @mlf.i64.11(" `isInfixOf` goIr &&
     "mul i64 " `isInfixOf` goIr &&
     "lshr i64 " `isInfixOf` goIr)
  check "strict quotInt i64 worker emits sdiv i64 with zero and INT64_MIN/-1 guards" True
    ("define private i64 @mlf.i64.16(i64 %a0, i64 %a1)" `isInfixOf` quotIr &&
     "sdiv i64 " `isInfixOf` quotIr &&
     "icmp eq i64 " `isInfixOf` quotIr &&
     "-9223372036854775808" `isInfixOf` quotIr)
  check "non-entry-strict bool i64 wrapper forces ptr flag via @mlf.force.worker before unbox" True
    ("define private i64 @mlf.i64.19(i64 %a0, ptr %a1, i64 %a2)" `isInfixOf` h3Ir &&
     "call ptr @mlf.force.worker(ptr %a1)" `isInfixOf` h3Ir)

run :: IO ()
run = unboxedInt64Checks >> intBitwiseTotalChecks >> freeNameChecks >> fieldListChecks >> fieldRecordChecks >> privateCaptureChecks >> mergeChecks >> entryChecks >> captureChecks >> demandFixedChecks

main :: IO ()
main = run >> putStrLn "LLVM ordered demand and capture controls passed"
