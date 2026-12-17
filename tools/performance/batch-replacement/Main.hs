{-# LANGUAGE CPP, OverloadedStrings #-}
module Main where

import Prelude
import Control.Monad (unless, forM_, when)
import System.Environment (getArgs)
import Data.List (sort, group)
import qualified Bootstrap.Types as T
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Map as M
import qualified Bootstrap.Set as S
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.Data as D
import qualified Bootstrap.Runtime as R
import qualified Bootstrap.Compiler as Compiler
import qualified MLF.Host.Base as B
import qualified CandidateOptimize as C
#ifdef AUTHORED_IO_REFERENCE
import qualified AuthoredStages as Model
import qualified LegacyErasedAdapter as LA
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
freeIds :: IR.CoreExpr -> [B.Int]
freeIds term = case term of
 IR.CVar a -> [nameId a]
 IR.CLam a _ b -> filter (/= nameId a) (freeIds b)
 IR.CApp a b -> freeIds a ++ freeIds b
 IR.CLet a _ x b -> freeIds x ++ filter (/= nameId a) (freeIds b)
 IR.CLetRec ds b -> filter (`notElem` map (\(a,_,_) -> nameId a) ds) (concatMap (\(_,_,x) -> freeIds x) ds ++ freeIds b)
 IR.CCase a mb _ bs -> freeIds a ++ filter (`notElem` maybeIds mb) (concat [filter (`notElem` map nameId (patternNames pat)) (freeIds b) | IR.CoreAlt pat b <- bs])
 IR.CJoin _ j ps rhs body ->
   filter (/= nameId j) (filter (`notElem` map (nameId . snd) ps) (freeIds rhs) ++ freeIds body)
 IR.CJoinRec _ defs body ->
   let jIds = map (\(j,_,_) -> nameId j) defs
   in filter (`notElem` jIds) (concat [filter (`notElem` map (nameId . snd) ps) (freeIds rhs) | (_,ps,rhs) <- defs] ++ freeIds body)
 IR.CJump j args -> nameId j : concatMap freeIds args
 _ -> []
 where maybeIds T.Nothing = []; maybeIds (T.Just m) = [nameId m]
counts :: IR.CoreExpr -> [(B.Int,B.Int)]
counts term = [(head xs,fromIntegral (min 2 (length xs))) | xs <- group (sort (freeIds term))]
mapCounts :: T.Map T.XName B.Int -> [(B.Int,B.Int)]
mapCounts = sort . map (\(a,b) -> (nameId a,b)) . M.toList
names :: IR.CoreExpr -> [(B.Int,String)]
names term = case term of
 IR.CVar a -> [one a]
 IR.CLam a _ b -> one a : names b
 IR.CApp a b -> names a ++ names b
 IR.CLet a _ x b -> one a : names x ++ names b
 IR.CLetRec ds b -> concat [one a : names x | (a,_,x) <- ds] ++ names b
 IR.CCase a mb _ bs -> names a ++ maybeOne mb ++ concat [map one (patternNames pat) ++ names b | IR.CoreAlt pat b <- bs]
 IR.CJoin _ j ps rhs body -> one j : map (one . snd) ps ++ names rhs ++ names body
 IR.CJoinRec _ defs body -> concat [one j : map (one . snd) ps ++ names rhs | (j,ps,rhs) <- defs] ++ names body
 IR.CJump j args -> one j : concatMap names args
 _ -> []
 where one (T.XName i hint) = (i,B.unpack hint)
       maybeOne T.Nothing = []
       maybeOne (T.Just m) = [one m]
exact :: IR.CoreExpr -> IR.CoreExpr -> Bool
exact a b = X.equalCore a b && names a == names b
-- The frozen untyped oracle (oracles/Optimize.hs) runs on XErased without
-- RuntimeRep annotations, while CandidateOptimize runs on M2.5b typed-rep
-- CoreExpr from X.erase. Compare authored IO cases modulo RuntimeRep while
-- keeping strict exact (including RuntimeRep) for all other checks.
exactIgnoringRep :: IR.CoreExpr -> IR.CoreExpr -> Bool
exactIgnoringRep a b = X.equalCoreIgnoringRep a b && names a == names b
auditTree :: C.UseTree -> IO ()
auditTree tree = do
 ensure "independently recomputed node counts" (mapCounts (C.useCounts tree) == counts (C.useTerm tree))
 mapM_ auditTree $ case C.useChildren tree of
  C.UseLeaf -> []
  C.UseAbs _ _ b -> [b]
  C.UseApp a b -> [a,b]
  C.UseLet _ _ a b -> [a,b]
  C.UseRec ds b -> map (\(_,_,x) -> x) ds ++ [b]
  C.UseCase a _ _ bs -> a : map snd bs
  C.UseJoin _ _ _ rhs body -> [rhs,body]
  C.UseJoinRec _ defs body -> map (\(_,_,rhs) -> rhs) defs ++ [body]
  C.UseJump _ args -> args

startSeed :: IR.CoreExpr -> B.Int
startSeed term = 1000 + maximum (0 : map fst (names term))

-- These inputs include the frontend's current Prelude and generated bindings.
-- Compare exactly on that input even when translation or binder IDs change.
authoredStages :: IR.CoreExpr -> B.Int -> Stages
#ifdef AUTHORED_IO_REFERENCE
authoredStages term seed =
 let legacyTerm = LA.coreToLegacy term
     (tree,next) = L.runFresh (L.passRaw legacyTerm) seed
     (work,workNext) = L.runFresh (L.optimizeWork legacyTerm) seed
 in Stages (LA.legacyToCore (L.useTerm tree),next) (LA.legacyToCore work,workNext) (LA.legacyToCore (L.optimize legacyTerm))
#else
authoredStages _ _ = errorWithoutStackTrace "authored IO exact check needs the reference optimizer"
#endif

-- During the independent cross-check, retain the authenticated answer for
-- every candidate comparison. Compare models at each dynamic probe seed,
-- including the canonical final tree (which uses a different starting ID).
authoredCrossCheck :: String -> IR.CoreExpr -> B.Int -> Stages
#ifdef AUTHORED_IO_REFERENCE
authoredCrossCheck label input seed =
 let old@(Stages (p,pNext) (w,wNext) t) = authoredStages input seed
     ((mp,mpNext),(mw,mwNext),mt) = Model.stages input seed
     changed phase = errorWithoutStackTrace (label ++ ": independent IO " ++ phase)
 in if not (exactIgnoringRep p mp) then changed "pass tree/hints"
    else if pNext /= mpNext then changed "pass next identity"
    else if not (exactIgnoringRep w mw) then changed "work tree/hints"
    else if wNext /= mwNext then changed "work next identity"
    else if not (exactIgnoringRep t mt) then changed "final numbered tree/hints"
    else old
#else
authoredCrossCheck _ = authoredStages
#endif

checkTerm :: String -> IR.CoreExpr -> (B.Int -> Stages) -> IO ()
checkTerm = checkTermParts True True
checkTermParts :: Bool -> Bool -> String -> IR.CoreExpr -> (B.Int -> Stages) -> IO ()
checkTermParts = checkTermPartsWith exact
checkTermPartsWith :: (IR.CoreExpr -> IR.CoreExpr -> Bool) -> Bool -> Bool -> String -> IR.CoreExpr -> (B.Int -> Stages) -> IO ()
checkTermPartsWith eq checkExact checkCounts label term expected = do
 let seed = startSeed term
     (owned,ownedSeed) = C.runFresh (C.passOwnedRaw term) seed
 when checkCounts (auditTree owned)
 when checkExact $ do
  let Stages (passTree,passSeed) (workTree,workSeed) finalTree = expected seed
      (public,publicSeed) = C.runFresh (C.passRaw term) seed
      (work,next) = C.runFresh (C.optimizeOwnedWork term) seed
  ensure (label ++ ": owned pass tree/hints/seed") (eq passTree (C.useTerm owned) && passSeed == ownedSeed)
  ensure (label ++ ": public pass tree/hints/seed") (eq passTree (C.useTerm public) && passSeed == publicSeed)
  ensure (label ++ ": optimizeWork tree/hints/seed") (eq workTree work && workSeed == next)
  ensure (label ++ ": optimize tree/hints") (eq finalTree (C.optimizeOwned term))

-- All generated binders are globally distinct. Leaves deliberately reuse one
-- spelling with several identities; structural equality cannot hide capture.
generated :: [IR.CoreExpr]
generated = concat [family k | k <- [0..39]] where
 family k = let base = 100 + k*20
                f = n base
                rhs = ident (base+1)
                call = app (IR.CVar f) [IR.CInt k]
                wrapped body = IR.CLet f IR.RepPtr rhs body
            in [ wrapped call
               , wrapped (pair call (v 9))
               , wrapped (IR.CLam (n (base+2)) IR.RepPtr (pair call (v (base+2))))
               , wrapped (IR.CLet (n (base+3)) IR.RepPtr (pair (v 8) call) (v (base+3)))
               , wrapped (IR.CLetRec [(n (base+4),IR.RepPtr,pair call (v (base+4)))] (v (base+4)))
               , wrapped (IR.CCase (v 7) T.Nothing IR.RepPtr [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just (n (base+5))]) (pair call (v (base+5))),IR.CoreAlt (T.XDefaultPattern T.Nothing) (v 8)])
               , wrapped (pair call call)
               , wrapped (app (IR.CVar f) [v 8])
               , wrapped (app (IR.CVar f) [v 8,IR.CInt k])
               , wrapped (pair (IR.CVar f) (v 8))
               ]

independentChain :: B.Int -> IR.CoreExpr
independentChain size = foldr make body [1..size] where
 make i = IR.CLet (n i) IR.RepPtr (ident (10000+i))
 body = foldr pair (IR.CInt 0) [app (v i) [IR.CInt i] | i <- [1..size]]
dependencyChain :: B.Int -> IR.CoreExpr
dependencyChain size = foldr make (app (v size) [IR.CInt 0]) [1..size] where
 make i = IR.CLet (n i) IR.RepPtr (IR.CLam (n (10000+i)) IR.RepPtr
             (if i == 1 then pair (v (10000+i)) (IR.CInt 0)
              else app (v (i-1)) [pair (v (10000+i)) (IR.CInt i)]))

polymorphicChain :: B.Int -> B.Int -> IR.CoreExpr
polymorphicChain size copies = foldr definition calls [1..size] where
 definition i body =
  let step = 10000 + i*2; arg = step+1
      previous = if i == 1 then v arg else app (v (i-1)) [v step,v arg]
  in IR.CLet (n i) IR.RepPtr (IR.CLam (n step) IR.RepPtr (IR.CLam (n arg) IR.RepPtr (app (v step) [previous]))) body
 calls = foldr1 pair [app (v size) [ident (40000+i),IR.CInt i] | i <- [1..copies]]

iterator size callback input = foldr definition (app (v size) [callback,input]) [1..size] where
 definition i body = let step = 10000+i*2; arg = step+1
                         previous = if i == 1 then v arg else app (v (i-1)) [v step,v arg]
                     in IR.CLet (n i) IR.RepPtr (IR.CLam (n step) IR.RepPtr (IR.CLam (n arg) IR.RepPtr (app (v step) [previous]))) body
lastBody (IR.CLet _ _ _ body) = lastBody body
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
     translate op amount = IR.CLam (n 40000) IR.RepPtr (p op [v 40000,IR.CInt amount])
 forM_ [1,2,3,17] $ \count -> forM_ [minBound,maxBound,-3,0,1] $ \amount ->
  forM_ [minBound,maxBound,-1,0,7] $ \input -> forM_ [T.PAddInt,T.PSubInt] $ \op -> do
   let callback = translate op amount
       original = iterator count callback (IR.CInt input)
       folded = C.simplifyIterations M.empty original
       operation = case op of T.PAddInt -> (+); _ -> (-)
       expected = foldl operation input (replicate (fromIntegral count) amount)
   a <- integer original; b <- integer folded; c <- integer (C.optimizeChecked original)
   ensure "iteration arithmetic agrees with repeated wrapped operations" (a == expected && b == expected && c == expected)
   ensure "iteration reduction is actually exercised" (not (exact (lastBody original) (lastBody folded)))
 forM_ [1,2,3,16,129] $ \count -> forM_ [False,True] $ \input -> do
  let callback = IR.CLam (n 40000) IR.RepPtr (p T.PIfThenElse [v 40000,IR.CBool False,IR.CBool True])
      original = iterator count callback (IR.CBool input)
      expected = iterate not input !! fromIntegral count
  a <- boolean original; b <- boolean (C.optimizeChecked original)
  ensure "iteration Boolean parity" (a == expected && b == expected)
 let unsupported = [ident 40000,
       IR.CLam (n 40000) IR.RepPtr (p T.PQuotInt [v 40000,IR.CInt 2]),
       IR.CLam (n 40000) IR.RepPtr (p T.PAddInt [v 40001,IR.CInt 1]),
       IR.CLam (n 40000) IR.RepPtr (p T.PNewIntArray [IR.CInt 1,v 40000])]
 forM_ unsupported $ \callback -> do
  let term = iterator 3 callback (IR.CInt 7)
  ensure "unknown, captured and effectful callbacks retain ordinary code" (exact term (C.simplifyIterations M.empty term))
 let summary = M.singleton (n 1) 3
     call = app (v 1) [translate T.PAddInt 1,IR.CInt 7]
     shadowed = [IR.CLam (n 1) IR.RepPtr call,IR.CLet (n 1) IR.RepPtr (v 9000) call,
                 IR.CLetRec [(n 1,IR.RepPtr,v 9000)] call,
                 IR.CCase (v 9000) T.Nothing IR.RepPtr [IR.CoreAlt (T.XDefaultPattern (T.Just (n 1))) call]]
 forM_ shadowed $ \term -> ensure "every binding form masks iterator identities"
   (exact term (C.simplifyIterations summary term))
 let over = app (v 2) [app (v 1) [v 2,v 3]]
 case C.iterationBody (M.singleton (n 1) 2147483647) (n 2) (n 3) over of
  T.Nothing -> pure ()
  _ -> fail "iteration count overflow was admitted"
 let poison = iterator 3 (translate T.PAddInt 1) (p T.PPanic [IR.CString "iteration input"])
 forM_ [poison,C.optimizeChecked poison] $ \term -> case R.integer (eval term) of
  T.Left message -> ensure "iteration retains input failure" (message == "iteration input")
  _ -> fail "iteration erased a demanded input failure"
 let lazy = p T.PIfThenElse [IR.CBool False,poison,IR.CInt 42]
 result <- integer (C.optimizeChecked lazy)
 ensure "iteration retains undemanded branch laziness" (result == 42)

-- List the argument spines of the target's unshadowed occurrences in the
-- materialized term. A common call needs the same ordered outer variables at
-- every occurrence, including the exact arity. No optimizer use index enters
-- this calculation.
callArguments :: B.Int -> IR.CoreExpr -> [[IR.CoreExpr]]
callArguments target = visit where
 visit term = case term of
  IR.CApp _ _ -> spine [] term
  IR.CVar a | nameId a == target -> [[]]
  IR.CLam a _ b -> scoped [a] b
  IR.CLet a _ x b -> visit x ++ scoped [a] b
  IR.CLetRec ds b -> concatMap (scoped (map (\(a,_,_) -> a) ds)) (b:map (\(_,_,x) -> x) ds)
  IR.CCase x mb _ bs -> visit x ++ concat [scoped (maybeList mb ++ patternNames pat) b | IR.CoreAlt pat b <- bs]
  _ -> []
 maybeList T.Nothing = []
 maybeList (T.Just m) = [m]
 scoped bound body | target `elem` map nameId bound = []
                   | otherwise = visit body
 spine args (IR.CApp f x) = spine (x:args) f
 spine args (IR.CVar a) | nameId a == target = [args]
 spine args headTerm = visit headTerm ++ concatMap visit args

differentCalls :: IR.CoreExpr -> T.XName -> Int -> Bool
differentCalls term target arity =
 let outer = freeIds term
     argument (IR.CVar a) | nameId a /= nameId target && nameId a `elem` outer = Just (nameId a)
     argument _ = Nothing
     arguments xs | length xs == arity = mapM argument xs
                  | otherwise = Nothing
 in case map arguments (callArguments (nameId target) term) of
     [] -> False
     Just first:rest -> any (/= Just first) rest
     Nothing:_ -> True

checkPending :: B.Int -> IR.CoreExpr -> (B.Int -> Stages) -> IO ()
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

witnessChecks :: Bool -> Bool -> IO ()
witnessChecks implication nonvacuity = do
 let target = n 1
     direct = app (v 1) [IR.CInt 0]
     cases = [direct,app direct [v 2],app direct [IR.CInt 3],app (v 1) [v 2,IR.CInt 3],
              pair direct (app (v 1) [v 2]),pair (v 1) direct,
              IR.CLam target IR.RepPtr direct,IR.CLet target IR.RepPtr direct direct,
              IR.CLet target IR.RepPtr (IR.CInt 0) direct,
              IR.CLetRec [(target,IR.RepPtr,direct)] direct,
              IR.CCase direct T.Nothing IR.RepPtr [IR.CoreAlt (T.XDefaultPattern (T.Just target)) direct],
              IR.CCase (v 2) T.Nothing IR.RepPtr [IR.CoreAlt (T.XConstructorPattern "Box" [T.Just target]) direct]]
     trees = cases ++ generated
 when implication $ do
  forM_ trees $ \term -> do
   let owned = C.indexUses term
   forM_ (S.toList (C.negativeCalls owned)) $ \name ->
    forM_ [1..5] $ \arity -> ensure "negative witness implication" (differentCalls term name arity)
 when nonvacuity $ do
  ensure "positive direct witness required" (S.member C.compareName target (C.negativeCalls (C.indexUses direct)))
  ensure "later-only nonvariable remains conservative" (not (S.member C.compareName target (C.negativeCalls (C.indexUses (app (v 1) [v 2,IR.CInt 3])))))
  ensure "lambda witness masking" (S.null (C.negativeCalls (C.indexUses (IR.CLam target IR.RepPtr direct))))
  ensure "let witness masking" (S.null (C.negativeCalls (C.indexUses (IR.CLet target IR.RepPtr (IR.CInt 0) direct))))
  ensure "recursive witness masking" (S.null (C.negativeCalls (C.indexUses (IR.CLetRec [(target,IR.RepPtr,direct)] direct))))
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
     chead = C.indexUses (IR.CVar target)
     ccases = [C.useApp chead poisonC,C.useApp (C.useApp chead (C.indexUses (IR.CInt 0))) poisonC,
               C.useLet (n 22) chead (C.UseTree (error "late candidate term") (M.singleton target 1) (error "late candidate children"))]
 forM_ ccases $ \c -> case C.commonCalls target 2 M.empty c of
   C.DifferentCalls -> pure ()
   _ -> fail "raw common-call short-circuit demand changed"

ioSemantics :: IO ()
ioSemantics = do
 env <- case D.validateDeclarations [] of
  T.Right result -> pure result
  T.Left message -> fail (B.unpack message)
 let plusOne = IR.CLam (n 1) IR.RepPtr (p T.PAddInt [v 1,IR.CInt 1])
     repeated = p T.PAddInt [app (v 0) [v 10],app (v 0) [v 10]]
     wrap initial value body = IR.CLet (n 10) IR.RepPtr initial (IR.CLet (n 0) IR.RepPtr value body)
     unused = wrap (p T.PPanic [IR.CString "unused argument"]) plusOne
                 (p T.PIfThenElse [IR.CBool False,ret repeated,ret (IR.CInt 0)])
     failure = wrap (p T.PPanic [IR.CString "late argument"]) plusOne
                 (bind (p T.PPanic [IR.CString "first failure"]) 20 (ret repeated))
     arrays = wrap (IR.CInt 0) (IR.CLam (n 1) IR.RepPtr (p T.PNewIntArray [IR.CInt 1,v 1]))
                (bind (app (v 0) [v 10]) 20 (bind (app (v 0) [v 10]) 21
                  (bind (p T.PWriteIntArray [v 20,IR.CInt 0,IR.CInt 42]) 22 (p T.PReadIntArray [v 21,IR.CInt 0]))))
     -- This pair of eligible bindings forces the owned delayed route in a
     -- branch whose panic must remain unobserved. The interpreter returns 0.
     admitted = IR.CLet (n 31) IR.RepPtr (ident 41) (IR.CLet (n 32) IR.RepPtr (ident 42)
                  (p T.PIfThenElse [IR.CBool False,ret (p T.PAddInt [app (v 31) [p T.PPanic [IR.CString "hidden"]],app (v 32) [IR.CInt 7]]),ret (IR.CInt 0)]))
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
     authoredTerm = checkTermPartsWith exactIgnoringRep (wanted exactLabel) (wanted countsLabel)
 check "checked-iteration-algebra-and-scopes" iterationChecks
 when (wanted exactLabel || wanted countsLabel) $ do
  let expected = [\seed -> generatedStages k seed !! shape | k <- [0..39], shape <- [0..9]]
  ensure "generated shape inventory" (length expected == length generated)
  forM_ (zip3 [0::Int ..] generated expected) $ \(i,t,stages) -> term ("generated " ++ show i) t stages
  -- The original answers and the new model consume the very same erased terms.
  when (wanted exactLabel) $ ensure "authored IO case inventory"
    ([label | IOFixture.Case label _ _ _ <- IOFixture.cases] ==
     ["ground-string-sharing",
      "different-class-instances",
      "common-call-unused-bottom",
      "common-call-fresh-arrays",
      "bare-do-loop",
      "explicit-bind-loop",
      "shared-action-twice",
      "pure-construction-sharing",
      "unused-bottom",
      "early-failure-before-late-bottom",
      "late-bottom-after-effect",
      "seq-action-does-not-execute",
      "partial-bind-stays-lazy",
      "partial-sequence-stays-lazy",
      "capture-avoiding-substitution",
      "ignored-return-payload",
      "custom-sequence-override",
      "custom-sequence-ignores-first"])
  forM_ IOFixture.cases $ \(IOFixture.Case label body _ _) -> do
   outcome <- Compiler.compile (B.literal (label ++ ".hs")) (IOFixture.source body)
   case outcome of
    T.Left err -> fail (B.unpack (Compiler.prettyError err))
    T.Right result -> let t = X.erase (Compiler.compiledTerm result)
                      in authoredTerm ("authored IO " ++ label) t (authoredCrossCheck label t)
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
  forM_ [2,3] $ \copies -> forM_ [2,16,128] $ \size -> do
   let t = polymorphicChain size copies
       stages = polyStages size copies
   checkPending size t stages
   checkTerm "polymorphic dependent chain with several instantiations" t stages
  forM_ [4,7] $ \copies -> checkTerm "bounded multiple-copy fallback" (polymorphicChain 16 copies) (polyStages 16 copies)
 check "fresh-order" $ do
  let ordered = IR.CLet (n 1) IR.RepPtr (ident 11) (IR.CLet (n 2) IR.RepPtr (ident 12)
                   (pair (app (v 1) [IR.CInt 1]) (app (v 2) [IR.CInt 2])))
      (out,after) = C.runFresh (C.passOwned ordered) 100
      expected = pair (app (ident 101) [IR.CInt 1]) (app (ident 100) [IR.CInt 2])
      nativeHints t = case t of
       IR.CLam a rep b -> let T.XName i _ = a in IR.CLam (T.XName i "native") rep (case b of IR.CVar _ -> IR.CVar (T.XName i "native"); _ -> b)
       IR.CApp a b -> IR.CApp (nativeHints a) (nativeHints b)
       _ -> t
  ensure "inner-before-outer explicit Fresh order" (exact out (nativeHints expected) && after == 102)
 check "unsupported-contexts" $ do
  let large = IR.CLam (n 40) IR.RepPtr (foldr pair (v 40) (replicate 50 (v 9)))
      sparse rhs body = IR.CLet (n 1) IR.RepPtr (ident 11) (IR.CLet (n 2) IR.RepPtr rhs (IR.CLet (n 3) IR.RepPtr (ident 13)
                       (pair (app (v 1) [IR.CInt 0]) (pair body (app (v 3) [IR.CInt 0])))))
  forM_ (zip [RepeatedSmall,LargeLambda,SharedAddition] [sparse (ident 12) (pair (app (v 2) [IR.CInt 0]) (app (v 2) [IR.CInt 1])),
         sparse large (app (v 2) [IR.CInt 0]),
         sparse (p T.PAddInt [IR.CInt 1,IR.CInt 2]) (v 2)]) $ \(shape,t) -> checkTerm "sparse unsupported flush" t (sparseStages shape)
 check "common-call-success-fallback" $ do
  let common = IR.CLet (n 1) IR.RepPtr (IR.CLam (n 11) IR.RepPtr (pair (v 11) (v 9))) (pair (app (v 1) [v 8]) (app (v 1) [v 8]))
  let value = pair (v 8) (v 9)
      shared = IR.CLet (n 1) IR.RepPtr value (pair (v 1) (v 1))
      result = pair value value
  checkTerm "common success fallback" common (\seed -> Stages (shared,seed) (result,seed+2) result)
  let (cp,_) = C.runFresh (C.passPendingRaw common) 100
      C.PendingBody _ replacements _ _ = cp
  ensure "common success uses unchanged immediate specialization" (M.null replacements)
  case C.useTerm (C.materializePending cp) of
   IR.CLet _ _ _ _ -> pure ()
   _ -> fail "common success lost lazy let"
 check "public-raw-laziness" $ do
  rawLaziness
 check "io-lazy-semantics" $ do
  ioSemantics
