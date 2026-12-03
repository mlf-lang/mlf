{-# LANGUAGE CPP, OverloadedStrings #-}
module Main where

import Prelude
import Control.Monad (unless, forM_, when)
import System.Environment (getArgs)
import Data.List (sort, group)
import qualified Bootstrap.Types as T
import qualified Bootstrap.Map as M
import qualified Bootstrap.Set as S
import qualified Bootstrap.X.Check as Check
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as Type
import qualified Bootstrap.Data as D
import qualified Bootstrap.Runtime as R
import qualified Bootstrap.Compiler as Compiler
import qualified MLF.Host.Base as B
import qualified CandidateOptimize as C
#ifdef AUTHORED_IO_REFERENCE
import qualified LegacyOptimize as L
#endif
import BatchExpectations
import qualified IOFixture as IOFixture

ensure :: String -> Bool -> IO ()
ensure label result = unless result (fail label)
nameId :: T.XName -> B.Int
nameId (T.XName i _) = i
patternNames :: T.XPattern -> [T.XName]
patternNames (T.XDefaultPattern T.Nothing) = []
patternNames (T.XDefaultPattern (T.Just a)) = [a]
patternNames (T.XConstructorPattern _ xs) = [a | T.Just a <- xs]

-- Independent occurrence scan: no optimizer traversal, free/count helper or
-- cached child projection is used to derive this oracle.
freeIds :: T.XErased -> [B.Int]
freeIds term = case term of
 T.XEVar a -> [nameId a]
 T.XEAbs a b -> filter (/= nameId a) (freeIds b)
 T.XEApp a b -> freeIds a ++ freeIds b
 T.XELet a x b -> freeIds x ++ filter (/= nameId a) (freeIds b)
 T.XELetRec ds b -> filter (`notElem` map (nameId . fst) ds) (concatMap (freeIds . snd) ds ++ freeIds b)
 T.XECase a bs -> freeIds a ++ concat [filter (`notElem` map nameId (patternNames pat)) (freeIds b) | T.XErasedAlternative pat b <- bs]
 _ -> []
counts :: T.XErased -> [(B.Int,B.Int)]
counts term = [(head xs,fromIntegral (min 2 (length xs))) | xs <- group (sort (freeIds term))]
mapCounts :: T.Map T.XName B.Int -> [(B.Int,B.Int)]
mapCounts = sort . map (\(a,b) -> (nameId a,b)) . M.toList
names :: T.XErased -> [(B.Int,String)]
names term = case term of
 T.XEVar a -> [one a]
 T.XEAbs a b -> one a : names b
 T.XEApp a b -> names a ++ names b
 T.XELet a x b -> one a : names x ++ names b
 T.XELetRec ds b -> concat [one a : names x | (a,x) <- ds] ++ names b
 T.XECase a bs -> names a ++ concat [map one (patternNames pat) ++ names b | T.XErasedAlternative pat b <- bs]
 _ -> []
 where one (T.XName i hint) = (i,B.unpack hint)
exact :: T.XErased -> T.XErased -> Bool
exact a b = X.equalErased a b && names a == names b
auditTree :: C.UseTree -> IO ()
auditTree tree = do
 ensure "independently recomputed node counts" (mapCounts (C.useCounts tree) == counts (C.useTerm tree))
 mapM_ auditTree $ case C.useChildren tree of
  C.UseLeaf -> []
  C.UseAbs _ b -> [b]
  C.UseApp a b -> [a,b]
  C.UseLet _ a b -> [a,b]
  C.UseRec ds b -> map snd ds ++ [b]
  C.UseCase a bs -> a : map snd bs

startSeed :: T.XErased -> B.Int
startSeed term = 1000 + maximum (0 : map fst (names term))

-- These inputs include the frontend's current Prelude and generated bindings.
-- Compare exactly on that input even when translation or binder IDs change.
authoredStages :: T.XErased -> B.Int -> Stages
#ifdef AUTHORED_IO_REFERENCE
authoredStages term seed =
 let (tree,next) = L.runFresh (L.passRaw term) seed
 in Stages (L.useTerm tree,next) (L.runFresh (L.optimizeWork term) seed) (L.optimize term)
#else
authoredStages _ _ = errorWithoutStackTrace "authored IO exact check needs the reference optimizer"
#endif

checkTerm :: String -> T.XErased -> (B.Int -> Stages) -> IO ()
checkTerm = checkTermParts True True
checkTermParts :: Bool -> Bool -> String -> T.XErased -> (B.Int -> Stages) -> IO ()
checkTermParts checkExact checkCounts label term expected = do
 let seed = startSeed term
     (owned,ownedSeed) = C.runFresh (C.passOwnedRaw term) seed
 when checkCounts (auditTree owned)
 when checkExact $ do
  let Stages (passTree,passSeed) (workTree,workSeed) finalTree = expected seed
      (public,publicSeed) = C.runFresh (C.passRaw term) seed
      (work,next) = C.runFresh (C.optimizeOwnedWork term) seed
  ensure (label ++ ": owned pass tree/hints/seed") (exact passTree (C.useTerm owned) && passSeed == ownedSeed)
  ensure (label ++ ": public pass tree/hints/seed") (exact passTree (C.useTerm public) && passSeed == publicSeed)
  ensure (label ++ ": optimizeWork tree/hints/seed") (exact workTree work && workSeed == next)
  ensure (label ++ ": optimize tree/hints") (exact finalTree (C.optimizeOwned term))

-- All generated binders are globally distinct. Leaves deliberately reuse one
-- spelling with several identities; structural equality cannot hide capture.
generated :: [T.XErased]
generated = concat [family k | k <- [0..39]] where
 family k = let base = 100 + k*20
                f = n base
                rhs = ident (base+1)
                call = app (T.XEVar f) [T.XEInt k]
                wrapped body = T.XELet f rhs body
            in [ wrapped call
               , wrapped (pair call (v 9))
               , wrapped (T.XEAbs (n (base+2)) (pair call (v (base+2))))
               , wrapped (T.XELet (n (base+3)) (pair (v 8) call) (v (base+3)))
               , wrapped (T.XELetRec [(n (base+4),pair call (v (base+4)))] (v (base+4)))
               , wrapped (T.XECase (v 7) [T.XErasedAlternative (T.XConstructorPattern "Box" [T.Just (n (base+5))]) (pair call (v (base+5))),T.XErasedAlternative (T.XDefaultPattern T.Nothing) (v 8)])
               , wrapped (pair call call)
               , wrapped (app (T.XEVar f) [v 8])
               , wrapped (app (T.XEVar f) [v 8,T.XEInt k])
               , wrapped (pair (T.XEVar f) (v 8))
               ]

independentChain :: B.Int -> T.XErased
independentChain size = foldr make body [1..size] where
 make i = T.XELet (n i) (ident (10000+i))
 body = foldr pair (T.XEInt 0) [app (v i) [T.XEInt i] | i <- [1..size]]
dependencyChain :: B.Int -> T.XErased
dependencyChain size = foldr make (app (v size) [T.XEInt 0]) [1..size] where
 make i = T.XELet (n i) (T.XEAbs (n (10000+i))
             (if i == 1 then pair (v (10000+i)) (T.XEInt 0)
              else app (v (i-1)) [pair (v (10000+i)) (T.XEInt i)]))

polymorphicChain :: B.Int -> B.Int -> T.XErased
polymorphicChain size copies = foldr definition calls [1..size] where
 definition i body =
  let step = 10000 + i*2; arg = step+1
      previous = if i == 1 then v arg else app (v (i-1)) [v step,v arg]
  in T.XELet (n i) (T.XEAbs (n step) (T.XEAbs (n arg) (app (v step) [previous]))) body
 calls = foldr1 pair [app (v size) [ident (40000+i),T.XEInt i] | i <- [1..copies]]

iterator size callback input = foldr definition (app (v size) [callback,input]) [1..size] where
 definition i body = let step = 10000+i*2; arg = step+1
                         previous = if i == 1 then v arg else app (v (i-1)) [v step,v arg]
                     in T.XELet (n i) (T.XEAbs (n step) (T.XEAbs (n arg) (app (v step) [previous]))) body
lastBody (T.XELet _ _ body) = lastBody body
lastBody body = body

iterationChecks = do
 env <- case D.validateDeclarations [] of
  T.Right result -> pure result
  T.Left message -> fail (B.unpack message)
 let eval = R.evaluate env (R.REnv M.empty)
     integer value = case R.integer (eval value) of
      T.Right result -> pure result
      T.Left message -> fail (B.unpack message)
     boolean value = case R.boolean (eval value) of
      T.Right result -> pure result
      T.Left message -> fail (B.unpack message)
     translate op amount = T.XEAbs (n 40000) (p op [v 40000,T.XEInt amount])
 forM_ [1,2,3,17] $ \count -> forM_ [minBound,maxBound,-3,0,1] $ \amount ->
  forM_ [minBound,maxBound,-1,0,7] $ \input -> forM_ [T.PAddInt,T.PSubInt] $ \op -> do
   let callback = translate op amount
       original = iterator count callback (T.XEInt input)
       folded = C.simplifyIterations M.empty original
       operation = case op of T.PAddInt -> (+); _ -> (-)
       expected = foldl operation input (replicate (fromIntegral count) amount)
   a <- integer original; b <- integer folded; c <- integer (C.optimizeChecked original)
   ensure "iteration arithmetic agrees with repeated wrapped operations" (a == expected && b == expected && c == expected)
   ensure "iteration reduction is actually exercised" (not (exact (lastBody original) (lastBody folded)))
 forM_ [1,2,3,16,129] $ \count -> forM_ [False,True] $ \input -> do
  let callback = T.XEAbs (n 40000) (p T.PIfThenElse [v 40000,T.XEBool False,T.XEBool True])
      original = iterator count callback (T.XEBool input)
      expected = iterate not input !! fromIntegral count
  a <- boolean original; b <- boolean (C.optimizeChecked original)
  ensure "iteration Boolean parity" (a == expected && b == expected)
 let unsupported = [ident 40000,
       T.XEAbs (n 40000) (p T.PQuotInt [v 40000,T.XEInt 2]),
       T.XEAbs (n 40000) (p T.PAddInt [v 40001,T.XEInt 1]),
       T.XEAbs (n 40000) (p T.PNewIntArray [T.XEInt 1,v 40000])]
 forM_ unsupported $ \callback -> do
  let term = iterator 3 callback (T.XEInt 7)
  ensure "unknown, captured and effectful callbacks retain ordinary code" (exact term (C.simplifyIterations M.empty term))
 let summary = M.singleton (n 1) 3
     call = app (v 1) [translate T.PAddInt 1,T.XEInt 7]
     shadowed = [T.XEAbs (n 1) call,T.XELet (n 1) (v 9000) call,
                 T.XELetRec [(n 1,v 9000)] call,
                 T.XECase (v 9000) [T.XErasedAlternative (T.XDefaultPattern (T.Just (n 1))) call]]
 forM_ shadowed $ \term -> ensure "every binding form masks iterator identities"
   (exact term (C.simplifyIterations summary term))
 let over = app (v 2) [app (v 1) [v 2,v 3]]
 case C.iterationBody (M.singleton (n 1) 2147483647) (n 2) (n 3) over of
  T.Nothing -> pure ()
  _ -> fail "iteration count overflow was admitted"
 let poison = iterator 3 (translate T.PAddInt 1) (p T.PPanic [T.XEString "iteration input"])
 forM_ [poison,C.optimizeChecked poison] $ \term -> case R.integer (eval term) of
  T.Left message -> ensure "iteration retains input failure" (message == "iteration input")
  _ -> fail "iteration erased a demanded input failure"
 let lazy = p T.PIfThenElse [T.XEBool False,poison,T.XEInt 42]
 result <- integer (C.optimizeChecked lazy)
 ensure "iteration retains undemanded branch laziness" (result == 42)

-- List the argument spines of the target's unshadowed occurrences in the
-- materialized term. A common call needs the same ordered outer variables at
-- every occurrence, including the exact arity. No optimizer use index enters
-- this calculation.
callArguments :: B.Int -> T.XErased -> [[T.XErased]]
callArguments target = visit where
 visit term = case term of
  T.XEApp _ _ -> spine [] term
  T.XEVar a | nameId a == target -> [[]]
  T.XEAbs a b -> scoped [a] b
  T.XELet a x b -> visit x ++ scoped [a] b
  T.XELetRec ds b -> concatMap (scoped (map fst ds)) (b:map snd ds)
  T.XECase x bs -> visit x ++ concat [scoped (patternNames pat) b | T.XErasedAlternative pat b <- bs]
  _ -> []
 scoped bound body | target `elem` map nameId bound = []
                   | otherwise = visit body
 spine args (T.XEApp f x) = spine (x:args) f
 spine args (T.XEVar a) | nameId a == target = [args]
 spine args headTerm = visit headTerm ++ concatMap visit args

differentCalls :: T.XErased -> T.XName -> Int -> Bool
differentCalls term target arity =
 let outer = freeIds term
     argument (T.XEVar a) | nameId a /= nameId target && nameId a `elem` outer = Just (nameId a)
     argument _ = Nothing
     arguments xs | length xs == arity = mapM argument xs
                  | otherwise = Nothing
 in case map arguments (callArguments (nameId target) term) of
     [] -> False
     Just first:rest -> any (/= Just first) rest
     Nothing:_ -> True

checkPending :: B.Int -> T.XErased -> (B.Int -> Stages) -> IO ()
checkPending expected term stages = do
 let seed = 50000
     (pending,after) = C.runFresh (C.passPendingRaw term) seed
     Stages (wanted,wantedAfter) _ _ = stages seed
     materialized = C.materializePending pending
     C.PendingBody _ replacements _ _ = pending
 ensure "long contiguous chain must accumulate delayed replacements" (M.size replacements == expected)
 ensure "pending materialization exact tree/hints/seed" (exact (C.useTerm materialized) wanted && after == wantedAfter)
 ensure "effective pending counts independently recomputed" (mapCounts (C.pendingCounts pending) == counts (C.useTerm materialized))
 auditTree materialized
 forM_ (S.toList (C.pendingCalls pending)) $ \target ->
  forM_ [1..4] $ \arity -> ensure "effective pending witness rules out a common call"
    (differentCalls wanted target arity)

-- All sixteen keys have the same low 32 bits. Each is called twice, with
-- distinct occurrence spellings. Copies are allocated from the inner let out
-- and consumed in the body's order, even when the second row is reversed.
wideSignedChecks :: IO ()
wideSignedChecks = do
 let width = 16
     slots = [0..width-1]
     occurrences = [(i,0) | i <- slots] ++ [(i,1) | i <- reverse slots]
     key i = 7 + (if even i then 1 else -1) * (i+1) * 2^40
     binder i = T.XName (key i) "definition"
     captured i = T.XEVar (T.XName 89 (B.literal ("capture-" ++ show i)))
     value i param = T.XEAbs param (pair (T.XEVar param) (captured i))
     define i = T.XELet (binder i) (value i (n (100+i)))
     row f = foldr pair (T.XEInt 0) (map f occurrences)
     call fn (i,j) = T.XEApp fn (T.XEInt (10*i+j))
     use (i,j) = T.XEVar (T.XName (key i) (if j == 0 then "first use" else "second use"))
     term = foldr define (row (\ij -> call (use ij) ij)) slots
     seed = 2^50
     fresh i j = native (seed + 2*(width-1-i) + j)
     wanted = row (\ij@(i,j) -> call (value i (fresh i j)) ij)
     final = row (\(i,j) -> pair (T.XEInt (10*i+j)) (captured i))
 forM_ [False,True] $ \checked -> do
  let (pending,after) = C.runFresh (C.passPendingFor checked term) seed
      materialized = C.materializePendingWith checked pending
      C.PendingBody _ replacements _ _ = pending
  ensure "wide queued binders retain their definition hints and both copies"
    ([(nameParts k,length copies) | (k,copies) <- M.toList replacements] ==
       sort [(nameParts (binder i),2) | i <- slots])
  -- The innermost replacement introduces the free key. Subsequent
  -- substitutions add occurrences to the existing public representative.
  let representative = (89,"capture-15")
      summary view = [(nameParts k,c) | (k,c) <- M.toList (view pending)]
  ensure "queued substitutions update public count and witness representatives"
    (summary C.pendingCounts == [(representative,2)] &&
     summary C.pendingLimitedCounts == [(representative,4)] &&
     map nameParts (S.toList (C.pendingCalls pending)) == [representative])
  ensure "wide signed substitutions retain capture hints and fresh order"
    (exact wanted (C.useTerm materialized) && after == seed+2*width)
  auditTree materialized
 let (owned,after) = C.runFresh (C.passOwnedFor True term) seed
 ensure "checked owned materialization preserves the wide tree, hints and fresh order"
   (exact wanted (C.useTerm owned) && after == seed+2*width)
 auditTree owned
 ensure "checked wide result retains each free occurrence spelling" (exact final (C.optimizeChecked term))

nameParts :: T.XName -> (B.Int,String)
nameParts (T.XName i hint) = (i,B.unpack hint)

-- These are exported named views. Equality on XName ignores the spelling.
-- The count for f f takes the left operand's name while the negative witness
-- comes from passing the right operand as a value.
namedSummaryChecks :: IO ()
namedSummaryChecks = do
 let pos = 2^44+17
     neg = 17-2^44
     named i spelling = T.XEVar (T.XName i spelling)
     term = pair (T.XEApp (named pos "callee") (named pos "argument"))
                 (T.XEApp (named neg "single") (T.XEInt 0))
     pending = C.beginPending (C.indexUses term)
 ensure "public pending counts retain signed order and representative hints"
   ([(nameParts k,c) | (k,c) <- M.toList (C.pendingCounts pending)] ==
      [((neg,"single"),1),((pos,"callee"),2)])
 ensure "public witness retains the value occurrence's hint"
   (map nameParts (S.toList (C.pendingCalls pending)) == [(neg,"single"),(pos,"argument")])

 forM_ [0..5] $ \uses -> do
  let body = foldr pair (T.XEInt 0) (replicate uses (named neg "counted"))
      summary = C.beginPending (C.indexUses body)
      expect limit = [((neg,"counted"),fromIntegral (min limit uses)) | uses > 0]
      rows view = [(nameParts k,c) | (k,c) <- M.toList (view summary)]
  ensure "pending public and admission counts have distinct saturation limits"
    (rows C.pendingCounts == expect 2 && rows C.pendingLimitedCounts == expect 4)

-- A raw queue may be partially consumed. Its returned key records the last
-- matched occurrence, including when its final copy leaves an empty queue.
rawQueueChecks :: IO ()
rawQueueChecks = do
 let key = 3-2^41
     other = T.XName (3+2^41) "untouched"
     entries = M.fromList C.compareName [(T.XName key "queued",map (C.indexUses . T.XEInt) [11,22]),
                                          (other,[C.indexUses (T.XEInt 33)])]
     occurrence hint = T.XEVar (T.XName key hint)
     test body wanted spelling remaining = do
       let (out,rest) = C.materializeBody entries (C.indexUses body)
       ensure "raw materialization consumes the next copy in occurrence order" (exact wanted (C.useTerm out))
       case M.toList rest of
        [(first,copies),(second,[untouched])] -> do
         ensure "raw residual keys retain the last occurrence and the untouched hint"
           (nameParts first == (key,spelling) && nameParts second == nameParts other)
         ensure "raw residual queues retain unused copies, including an empty list"
           (length copies == length remaining && and (zipWith exact (map C.useTerm copies) remaining)
            && exact (C.useTerm untouched) (T.XEInt 33))
        _ -> fail "raw residual queue keys changed"
 test (occurrence "first") (T.XEInt 11) "first" [T.XEInt 22]
 test (pair (occurrence "first") (occurrence "last")) (pair (T.XEInt 11) (T.XEInt 22)) "last" []

-- Raw erasure can reuse an outer identity. Checked targets require a distinct
-- inner ID, even if its binder has the same spelling. Resolving the forward
-- reference to the outer value gives 82; capturing the inner value gives 2.
checkedShadowChecks :: IO ()
checkedShadowChecks = do
 let int = T.XCon "Int" []
     shadow = 13-2^42
     outer = T.XName shadow "outer"
     inner i = T.XName i "outer"
     function = T.XName (13+2^42) "readOuter"
     parameter = n 71
     answer = n 72
     captured = T.XName shadow "captured reference"
     forward i = T.XName i "forward reference"
     rhs i = T.XApp (T.XApp (T.XPrimitive T.PAddInt []) (T.XApp (T.XVarTerm function) (T.XIntTerm 0))) (T.XVarTerm (forward i))
     term i = T.XLet outer (T.XIntTerm 41) (T.XLet function (T.XAbs parameter int (T.XVarTerm captured))
              (T.XLetRec [(answer,int,rhs i),(inner i,int,T.XIntTerm 1)] (T.XVarTerm answer)))
     erasedRhs i = p T.PAddInt [T.XEApp (T.XEVar function) (T.XEInt 0),T.XEVar (forward i)]
     erased i = T.XELet outer (T.XEInt 41) (T.XELet function (T.XEAbs parameter (T.XEVar captured))
                (T.XELetRec [(answer,erasedRhs i),(inner i,T.XEInt 1)] (T.XEVar answer)))
     distinct = shadow + 1
 case Check.checkClosed (term shadow) of
  T.Left message -> ensure "recursive binder reusing a live identity is rejected" (message == "recursive binder already in scope")
  _ -> fail "checked target admitted a repeated recursive identity"
 case Check.checkClosed (term distinct) of
  T.Left message -> fail (B.unpack message)
  T.Right ty -> ensure "recursive closure checks as Int" (Type.alphaEq ty int)
 ensure "checked erasure preserves both references and their spelling" (exact (erased distinct) (C.eraseScopedFields M.empty (term distinct)))
 env <- case D.validateDeclarations [] of
  T.Left message -> fail (B.unpack message)
  T.Right value -> pure value
 forM_ [erased shadow,C.optimize (erased shadow),erased distinct,C.optimizeChecked (erased distinct),C.optimizeCheckedTerm (term distinct)] $ \variant ->
  case R.integer (R.evaluate env (R.REnv M.empty) variant) of
   T.Right 42 -> pure ()
   _ -> fail "recursive group shadowed an outer capture or lost a forward reference"

witnessChecks :: Bool -> Bool -> IO ()
witnessChecks implication nonvacuity = do
 let target = n 1
     direct = app (v 1) [T.XEInt 0]
     cases = [direct,app direct [v 2],app direct [T.XEInt 3],app (v 1) [v 2,T.XEInt 3],
              pair direct (app (v 1) [v 2]),pair (v 1) direct,
              T.XEAbs target direct,T.XELet target direct direct,
              T.XELet target (T.XEInt 0) direct,
              T.XELetRec [(target,direct)] direct,
              T.XECase direct [T.XErasedAlternative (T.XDefaultPattern (T.Just target)) direct],
              T.XECase (v 2) [T.XErasedAlternative (T.XConstructorPattern "Box" [T.Just target]) direct]]
     trees = cases ++ generated
 when implication $ do
  forM_ trees $ \term -> do
   let owned = C.indexUses term
   forM_ (S.toList (C.negativeCalls owned)) $ \name ->
    forM_ [1..5] $ \arity -> ensure "negative witness implication" (differentCalls term name arity)
 when nonvacuity $ do
  ensure "positive direct witness required" (S.member C.compareName target (C.negativeCalls (C.indexUses direct)))
  ensure "later-only nonvariable remains conservative" (not (S.member C.compareName target (C.negativeCalls (C.indexUses (app (v 1) [v 2,T.XEInt 3])))))
  ensure "lambda witness masking" (S.null (C.negativeCalls (C.indexUses (T.XEAbs target direct))))
  ensure "let witness masking" (S.null (C.negativeCalls (C.indexUses (T.XELet target (T.XEInt 0) direct))))
  ensure "recursive witness masking" (S.null (C.negativeCalls (C.indexUses (T.XELetRec [(target,direct)] direct))))
  let term = app (v 1) [v 2]
      success = C.indexUses term
  ensure "variable-argument call has no negative witness"
    (not (differentCalls term target 1) && not (S.member C.compareName target (C.negativeCalls success)))
  case C.commonCalls target 1 (C.useCounts success) success of
   C.CommonCalls [arg] -> ensure "common argument identity" (nameId arg == 2)
   _ -> fail "variable-argument call should specialize"

rawLaziness :: IO ()
rawLaziness = do
 let target = n 20
     absentC = C.UseTree (error "candidate absent term") M.empty (error "candidate absent children")
     (ct,cs) = C.runFresh (C.substituteUsed target (error "candidate absent value") absentC) 17
 ensure "raw absent substitute is non-demanding" (M.null (C.useCounts ct) && cs == 17)
 case C.commonCalls target 1 M.empty absentC of
  C.NoCommonCalls -> pure ()
  _ -> fail "raw absent common call"
 let poisonC = C.UseTree (error "candidate poisoned argument") (M.singleton (n 21) 1) (error "candidate poisoned children")
     chead = C.indexUses (T.XEVar target)
     ccases = [C.useApp chead poisonC,C.useApp (C.useApp chead (C.indexUses (T.XEInt 0))) poisonC,
               C.useLet (n 22) chead (C.UseTree (error "late candidate term") (M.singleton target 1) (error "late candidate children"))]
 forM_ ccases $ \c -> case C.commonCalls target 2 M.empty c of
   C.DifferentCalls -> pure ()
   _ -> fail "raw common-call short-circuit demand changed"

ioSemantics :: IO ()
ioSemantics = do
 env <- case D.validateDeclarations [] of
  T.Right result -> pure result
  T.Left message -> fail (B.unpack message)
 let plusOne = T.XEAbs (n 1) (p T.PAddInt [v 1,T.XEInt 1])
     repeated = p T.PAddInt [app (v 0) [v 10],app (v 0) [v 10]]
     wrap initial value body = T.XELet (n 10) initial (T.XELet (n 0) value body)
     unused = wrap (p T.PPanic [T.XEString "unused argument"]) plusOne
                 (p T.PIfThenElse [T.XEBool False,ret repeated,ret (T.XEInt 0)])
     failure = wrap (p T.PPanic [T.XEString "late argument"]) plusOne
                 (bind (p T.PPanic [T.XEString "first failure"]) 20 (ret repeated))
     arrays = wrap (T.XEInt 0) (T.XEAbs (n 1) (p T.PNewIntArray [T.XEInt 1,v 1]))
                (bind (app (v 0) [v 10]) 20 (bind (app (v 0) [v 10]) 21
                  (bind (p T.PWriteIntArray [v 20,T.XEInt 0,T.XEInt 42]) 22 (p T.PReadIntArray [v 21,T.XEInt 0]))))
     -- This pair of eligible bindings forces the owned delayed route in a
     -- branch whose panic must remain unobserved. The interpreter returns 0.
     admitted = T.XELet (n 31) (ident 41) (T.XELet (n 32) (ident 42)
                  (p T.PIfThenElse [T.XEBool False,ret (p T.PAddInt [app (v 31) [p T.PPanic [T.XEString "hidden"]],app (v 32) [T.XEInt 7]]),ret (T.XEInt 0)]))
 checkPending 2 admitted admittedStages
 forM_ [(unused,Nothing,ioStages "unused argument" False),
        (failure,Just "first failure",ioStages "late argument" True),
        (arrays,Nothing,arrayStages),(admitted,Nothing,admittedStages)] $ \(term,wanted,stages) -> do
  checkTerm "IO exact" term stages
  forM_ [term,fst (C.runFresh (C.passOwned term) 1000),C.optimizeOwned term] $ \variant -> do
   result <- R.runAction [] env (R.evaluate env (R.REnv M.empty) variant)
   case (result,wanted) of
    (T.Left actual,Just expected) -> ensure "IO exact failure order" (B.unpack actual == expected)
    (T.Right value,Nothing) -> case R.integer value of
     T.Right 0 -> pure ()
     _ -> fail "IO value or fresh execution changed"
    _ -> fail "IO outcome changed"

main :: IO ()
main = do
 selected <- getArgs
 let wanted label = null selected || label `elem` selected
     announce label = when (wanted label) (putStrLn ("PASS " ++ label))
     check label action = when (wanted label) (action >> announce label)
     exactLabel = "exact-pass-optimize-seeds"
     countsLabel = "independent-counts"
     implication = "witness-implication"
     nonvacuity = "witness-nonvacuity"
     term = checkTermParts (wanted exactLabel) (wanted countsLabel)
 check "checked-iteration-algebra-and-scopes" iterationChecks
 when (wanted exactLabel || wanted countsLabel) $ do
  let expected = [\seed -> generatedStages k seed !! shape | k <- [0..39], shape <- [0..9]]
  ensure "generated shape inventory" (length expected == length generated)
  forM_ (zip3 [0::Int ..] generated expected) $ \(i,t,stages) -> term ("generated " ++ show i) t stages
  -- The authored input is shared; the frozen baseline remains the oracle.
  forM_ IOFixture.cases $ \(IOFixture.Case label body _ _) -> do
   outcome <- Compiler.compile (B.literal (label ++ ".hs")) (IOFixture.source body)
   case outcome of
    T.Left err -> fail (B.unpack (Compiler.prettyError err))
    T.Right result -> let t = X.erase (Compiler.compiledTerm result)
                      in term ("authored IO " ++ label) t (authoredStages t)
  announce exactLabel
  announce countsLabel
 when (wanted implication || wanted nonvacuity) $ do
  witnessChecks (wanted implication) (wanted nonvacuity)
  announce implication
  announce nonvacuity
 check "long-chain-admission" $ do
  forM_ [2,16,128] $ \size -> do
   forM_ [(False,independentChain size),(True,dependencyChain size)] $ \(dependent,t) -> do
    let stages = chainStages dependent size
    checkPending size t stages
    checkTerm "let chain" t stages
 check "pending-materialization" $ do
  wideSignedChecks
  namedSummaryChecks
  checkedShadowChecks
  let binder = n 7
      pending = C.beginPending (C.indexUses (T.XEVar binder))
      partial = C.ClosedCheckedPending pending (error "removed forced") (const False) (const 1)
      box = C.indexUses (T.XEApp (T.XEConstructor "Box") (T.XEInt 0))
      (result,_) = C.runFresh (C.delayCheckedPending binder box partial) 100
      C.PendingBody _ queued _ _ = C.checkedBody result
  ensure "observing a closed replacement queue leaves the removed identities lazy" (M.size queued == 1)
  forM_ [2,3] $ \copies -> forM_ [2,16,128] $ \size -> do
   let t = polymorphicChain size copies
       stages = polyStages size copies
   checkPending size t stages
   checkTerm "polymorphic dependent chain with several instantiations" t stages
  forM_ [4,7] $ \copies -> checkTerm "bounded multiple-copy fallback" (polymorphicChain 16 copies) (polyStages 16 copies)
 check "fresh-order" $ do
  let ordered = T.XELet (n 1) (ident 11) (T.XELet (n 2) (ident 12)
                   (pair (app (v 1) [T.XEInt 1]) (app (v 2) [T.XEInt 2])))
      (out,after) = C.runFresh (C.passOwned ordered) 100
      expected = pair (app (ident 101) [T.XEInt 1]) (app (ident 100) [T.XEInt 2])
      nativeHints t = case t of
       T.XEAbs a b -> let T.XName i _ = a in T.XEAbs (T.XName i "native") (case b of T.XEVar _ -> T.XEVar (T.XName i "native"); _ -> b)
       T.XEApp a b -> T.XEApp (nativeHints a) (nativeHints b)
       _ -> t
  ensure "inner-before-outer explicit Fresh order" (exact out (nativeHints expected) && after == 102)
 check "unsupported-contexts" $ do
  let large = T.XEAbs (n 40) (foldr pair (v 40) (replicate 50 (v 9)))
      sparse rhs body = T.XELet (n 1) (ident 11) (T.XELet (n 2) rhs (T.XELet (n 3) (ident 13)
                       (pair (app (v 1) [T.XEInt 0]) (pair body (app (v 3) [T.XEInt 0])))))
  forM_ (zip [RepeatedSmall,LargeLambda,SharedAddition] [sparse (ident 12) (pair (app (v 2) [T.XEInt 0]) (app (v 2) [T.XEInt 1])),
         sparse large (app (v 2) [T.XEInt 0]),
         sparse (p T.PAddInt [T.XEInt 1,T.XEInt 2]) (v 2)]) $ \(shape,t) -> checkTerm "sparse unsupported flush" t (sparseStages shape)
 check "common-call-success-fallback" $ do
  let common = T.XELet (n 1) (T.XEAbs (n 11) (pair (v 11) (v 9))) (pair (app (v 1) [v 8]) (app (v 1) [v 8]))
  let value = pair (v 8) (v 9)
      shared = T.XELet (n 1) value (pair (v 1) (v 1))
      result = pair value value
  checkTerm "common success fallback" common (\seed -> Stages (shared,seed) (result,seed+2) result)
  let (cp,_) = C.runFresh (C.passPendingRaw common) 100
      C.PendingBody _ replacements _ _ = cp
  ensure "common success uses unchanged immediate specialization" (M.null replacements)
  case C.useTerm (C.materializePending cp) of
   T.XELet _ _ _ -> pure ()
   _ -> fail "common success lost lazy let"
 check "public-raw-laziness" $ do
  rawLaziness
  rawQueueChecks
 check "io-lazy-semantics" $ do
  ioSemantics
