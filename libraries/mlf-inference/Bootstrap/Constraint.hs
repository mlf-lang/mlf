-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Constraint
  ( Generation (..),
    CandidateMemo (..),
    candidateTable,
    withFunDeps,
    memoFunDeps,
    generateAndSolveFileProgramWithDeps,
    generateAndSolveProgramWithDeps,
    solveFileConstraintsWithDeps,
    replaceCandidateTable,
    FlushCache (..),
    GraphSolver (..),
    rawGeneratedSolver,
    rawFileSolver,
    prettyGeneratedSolver,
    prettyFileSolver,
    Generate (..),
    runWithSolver,
    runWithCandidates,
    runGeneration,
    startGeneration,
    startGenerationWithCache,
    startGenerationWithCacheUsing,
    runUsing,
    runGenerate,
    generatePure,
    generateBind,
    withDeclarationScope,
    failGenerate,
    liftResult,
    getGraph,
    strictGraph,
    setGraph,
    setGraphPreserving,
    setGraphPreservingFrom,
    setGraphWithExports,
    newNode,
    setNode,
    targetHintTail,
    encodedHintTail,
    targetNameHint,
    freshName,
    reserveIdentity,
    flushGeneration,
    equality,
    edge,
    projectCase,
    evaluateStep,
    evaluateSteps,
    evaluatePreparedStep,
    evaluatePreparedSteps,
    generalization,
    rawForm,
    form,
    stripGivenScope,
    fromGen,
    toNode,
    initialGraph,
    skeleton,
    equalities,
    solveSteps,
    instances,
    sameFlag,
    sameType,
    sameTypes,
    samePredicates,
    recursiveRHS,
    desugar,
    generate,
    generateProgram,
    generateProgramPretty,
    generateFileProgram,
    generateProgramWith,
    generateProgramWithUsing,
    generateAndSolveFileProgram,
    generateAndSolveFileProgramPretty,
    generateAndSolveFileProgramUsing,
    generateUncheckedProgramWith,
    generateUncheckedProgramWithUsing,
    generateUncheckedProgramWithCache,
    generateUncheckedProgramWithCacheUsing,
    BindingEnv (..),
    compareRefSlot,
    lookupTerm,
    bindTerm,
    lookupLocal,
    bindLocal,
    bindTerms,
    isDeclarationRef,
    withBoundRef,
    evidenceBinding,
    evidenceBindingIn,
    resolveCandidateEnvironment,
    resolveCandidateEnvironmentIn,
    build,
    buildIn,
    buildInWithEvidence,
    ImportedDeclaration (..),
    startImportedGenerationWithCacheUsing,
    startAndSolveImportedGenerationWithCacheUsing,
    generalize,
    withBindingRoot,
    buildUnder,
    buildCore,
    buildCoreUnder,
    buildDictionaryPrefix,
    flatArrowSpine,
    checkedRecursive,
    recursiveRefs,
    recursiveGroups,
    recursiveAnchor,
    buildRecursive,
    buildRecursiveUnder,
    inferRecursiveGroups,
    recursiveDeclarations,
    recursiveMentioned,
    recursiveDeclarationReads,
    independentRecursiveBatches,
    closedRecursiveBatch,
    closedRecursiveBatchIn,
    hasLambdaPrefix,
    closedDictionaryLambdas,
    closedDictionaryLambdasWithDomain,
    buildRecursiveGroup,
    buildRecursiveGroupUnder,
    PendingRecursive (..),
    planRecursiveGroup,
    finishRecursiveGroups,
    finishRecursiveGroupsUsing,
    finishRecursiveGroupsWithExports,
    declareRecursive,
    outermost,
    leadingVariables,
    directed,
    freshOptional,
    patternBindings,
    PreparedBranch (..),
    preparedProjections,
    prepareBranch,
    patternProjection,
    buildPreparedBranch,
    buildPreparedBranchUnder,
    patternField,
    embedDeclaredField,
    sourceField,
    patternShape,
    validateAnnotations,
    validateAnnotation,
    validateBinders,
    validateLambda,
    validateIn,
    validateRecursiveMode,
    attach,
    embed,
    pruneEmbedding,
    pruneFreshNodes,
    isScoped,
    attachUnscoped,
    embedType,
    embedApplication,
    solve,
    solvePrepared,
    solvePreparedPretty,
    solveFileConstraints,
    solveFileConstraintsWithCache,
    solveFileConstraintsWithCachePretty,
    solveFileConstraintsWithCacheUsing,
    solveConstraintsUsing,
    eraseEvidence,
    eraseSource,
    eraseSourceWith,
  )
where

import qualified Bootstrap.Data as D
import qualified Bootstrap.Dependency as Dependency
import qualified Bootstrap.Desugar as Desugar
import qualified Bootstrap.Graph as G
import qualified Bootstrap.Graph.Solver as Solver
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Kind as Kind
import qualified Bootstrap.Kinding as K
import qualified Bootstrap.Lexer as Lexer
import qualified Bootstrap.Map as M
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.RuntimeIR as IR
import Bootstrap.Std
import qualified Bootstrap.Surface as Surface
import Bootstrap.Types
import qualified Bootstrap.Unicode as Unicode
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as T
import MLF.Primitive

-- The writer keeps solver work in reverse dependency order. A case barrier
-- carries a sealed descriptor list before any alternative body is generated.
data Generation = Generation Graph [(Int, Int)] [SolveStep]

-- The file compiler owns one resolver snapshot. Its module handles remain
-- meaningful only inside the current declaration binding environment.
-- Public/manual inputs may combine snapshots and resolve their exact rows.
data CandidateMemo
  = SeparateEnvironments
  | SharedEnvironments (ScopeOwnerTable ResolvedCandidateEnvironment)
  | BatchedEnvironments (ScopeOwnerTable ResolvedCandidateEnvironment)
  | ImprovingEnvironments FunDepEnv (ScopeOwnerTable ResolvedCandidateEnvironment)

withFunDeps deps memo = case deps of
  NoFunDeps -> memo
  FunDepEnv _ _ _ -> ImprovingEnvironments deps (candidateTable memo)

memoFunDeps memo = case memo of
  ImprovingEnvironments env _ -> env
  _ -> NoFunDeps

candidateTable memo = case memo of
  ImprovingEnvironments _ table -> table
  SharedEnvironments table -> table
  BatchedEnvironments table -> table
  SeparateEnvironments -> emptyScopeOwnerTable

replaceCandidateTable memo table = case memo of
  ImprovingEnvironments deps _ -> ImprovingEnvironments deps table
  SharedEnvironments _ -> SharedEnvironments table
  BatchedEnvironments _ -> BatchedEnvironments table
  SeparateEnvironments -> SeparateEnvironments

-- Force each cache update where it is produced. Deferring the fourth
-- field of a Generate result retains one test per graph edit until flush.
data FlushCache = NoFlushCache | FlushedSolver Solver Int [Int]

data GraphSolver
  = GraphSolver
      (Graph -> [(Int, Int)] -> [SolveStep] -> Either String Solver)
      (Solver -> [Int] -> Graph -> [(Int, Int)] -> [SolveStep] -> Either String Solver)

rawGeneratedSolver = GraphSolver Solver.solveGenerated Solver.continueFileGraph

rawFileSolver = GraphSolver Solver.solveFileGraph Solver.continueFileGraph

prettyGeneratedSolver = GraphSolver Solver.solveGeneratedPretty Solver.continueFileGraphPretty

prettyFileSolver = GraphSolver Solver.solveFileGraphPretty Solver.continueFileGraphPretty

data Generate a
  = Generate (Generation -> Either String (a, Generation))
  | WithCandidates
      ( Bool ->
        GraphSolver ->
        CandidateMemo ->
        FlushCache ->
        Generation ->
        Either String (a, Generation, CandidateMemo, FlushCache)
      )

runWithSolver incremental solveGraph memo cache action state = case action of
  Generate f -> case f state of
    Left message -> Left message
    Right (value, after) -> Right (value, after, memo, cache)
  WithCandidates f -> f incremental solveGraph memo cache state

runWithCandidates memo action state = case runWithSolver False rawGeneratedSolver memo NoFlushCache action state of
  Left message -> Left message
  Right (value, after, memo2, _) -> Right (value, after, memo2)

runGeneration = runUsing False Solver.solveGenerated

-- Only a file builder starting with an empty graph owns every node payload.
-- Callers supplying a Generation retain the ordinary survivor demand order.
startGeneration memo action = case startGenerationWithCache memo action of
  Left message -> Left message
  Right (value, after, _) -> Right (value, after)

startGenerationWithCache = startGenerationWithCacheUsing False

startGenerationWithCacheUsing pretty memo action =
  let incremental = case memo of
        SeparateEnvironments -> False
        SharedEnvironments _ -> True
        BatchedEnvironments _ -> True
        ImprovingEnvironments _ _ -> True
      solveGraph =
        if incremental
          then (if pretty then prettyFileSolver else rawFileSolver)
          else (if pretty then prettyGeneratedSolver else rawGeneratedSolver)
   in case runWithSolver incremental solveGraph memo NoFlushCache action (Generation G.emptyGraph [] []) of
        Left message -> Left message
        Right (value, after, _, cache) -> Right (value, after, cache)

runUsing incremental solveGraph memo action state =
  case runWithSolver incremental (GraphSolver solveGraph Solver.continueFileGraph) memo NoFlushCache action state of
    Left message -> Left message
    Right (value, after, _, _) -> Right (value, after)

runGenerate action state = runGeneration SeparateEnvironments action state

generatePure :: forall a. a -> Generate a
generatePure value = Generate (\state -> Right (value, state))

generateBind :: forall a b. Generate a -> (a -> Generate b) -> Generate b
generateBind action next =
  WithCandidates
    ( \incremental solveGraph memo cache state ->
        case runWithSolver incremental solveGraph memo cache action state of
          Left message -> Left message
          Right (value, after, memo2, cache2) ->
            seq after (runWithSolver incremental solveGraph memo2 cache2 (next value) after)
    )

-- Lexical binders cannot change a declaration slot. A declaration binder
-- installs a different slot table, whose memo lives only inside its body.
withDeclarationScope action =
  WithCandidates
    ( \incremental solveGraph memo cache state -> case memo of
        SeparateEnvironments -> runWithSolver incremental solveGraph SeparateEnvironments cache action state
        _ -> case runWithSolver incremental solveGraph (replaceCandidateTable memo emptyScopeOwnerTable) cache action state of
          Left message -> Left message
          Right (value, after, _, cache2) -> Right (value, after, memo, cache2)
    )

instance Functor Generate where
  fmap function action = generateBind action (\value -> generatePure (function value))

instance Applicative Generate where
  pure = generatePure
  (<*>) action argument =
    generateBind
      action
      (\function -> generateBind argument (\value -> generatePure (function value)))

instance Monad Generate where
  (>>=) = generateBind

failGenerate :: forall a. String -> Generate a
failGenerate message = Generate (\_ -> Left message)

liftResult :: forall a. Either String a -> Generate a
liftResult result =
  case result of
    Left message -> failGenerate message
    Right value -> return value

getGraph =
  Generate
    ( \state ->
        case state of
          Generation g _ _ -> Right (g, state)
    )

strictGraph :: Graph -> Graph
strictGraph graph = G.strictGraph graph

setGraph graph =
  WithCandidates
    ( \_ _ memo _ state ->
        case state of
          Generation _ eqs es ->
            let strict = strictGraph graph
             in seq strict (Right ((), Generation strict eqs es, memo, NoFlushCache))
    )

setGraphPreserving graph =
  Generate
    ( \state ->
        case state of
          Generation _ eqs es ->
            let strict = strictGraph graph
             in seq strict (Right ((), Generation strict eqs es))
    )

setGraphPreservingFrom start graph =
  WithCandidates
    ( \_ _ memo cache state ->
        case state of
          Generation _ eqs es ->
            let strict = strictGraph graph
                nextCache = case cache of
                  NoFlushCache -> NoFlushCache
                  FlushedSolver _ base _ -> if start >= base then cache else NoFlushCache
             in seq strict (seq nextCache (Right ((), Generation strict eqs es, memo, nextCache)))
    )

setGraphWithExports :: [Int] -> Graph -> Generate ()
setGraphWithExports exports graph =
  WithCandidates
    ( \_ _ memo cache state ->
        case state of
          Generation _ eqs es ->
            let strict = strictGraph graph
                nextCache = case cache of
                  NoFlushCache -> NoFlushCache
                  FlushedSolver solved base previous ->
                    if all (\k -> k < base) exports
                      then case exports of
                        [] -> cache
                        _ ->
                          -- Construct only the new prefix, in order. The
                          -- previous export list may still be unevaluated.
                          let merged = foldlStrict (\acc x -> x : acc) previous (reverse exports)
                           in seq merged (FlushedSolver solved base merged)
                      else NoFlushCache
             in seq strict (seq nextCache (Right ((), Generation strict eqs es, memo, nextCache)))
    )

newNode tag parent flag =
  do
    graph <- getGraph
    case G.newNode tag parent flag graph of
      (identity, next) ->
        do
          setGraphPreserving next
          seq identity (return identity)

setNode identity node =
  WithCandidates
    ( \_ _ memo cache state ->
        case state of
          Generation graph eqs es ->
            let strict = strictGraph (G.setNode identity node graph)
                nextCache = case cache of
                  NoFlushCache -> NoFlushCache
                  FlushedSolver _ base _ -> if identity >= base then cache else NoFlushCache
             in seq strict (seq nextCache (Right ((), Generation strict eqs es, memo, nextCache)))
    )

-- Source names remain hygienic environment keys. Only the target display
-- hint is encoded; fresh numeric identities still determine binding.
targetHintTail :: String -> Int -> Bool
targetHintTail hint i =
  if i >= stringLength hint
    then True
    else Lexer.isIdentChar (stringCodeAt hint i) && targetHintTail hint (i + 1)

encodedHintTail :: String -> Int -> String
encodedHintTail hint i =
  if i >= stringLength hint
    then ""
    else "_" ++ (showInt (stringCodeAt hint i) ++ encodedHintTail hint (i + 1))

targetNameHint :: String -> String
targetNameHint hint =
  if stringLength hint > 0 && Unicode.isAlpha (stringCodeAt hint 0) && targetHintTail hint 1
    then hint
    else "mlfInternal" ++ encodedHintTail hint 0

freshName hint =
  do
    graph <- getGraph
    case G.freshId graph of
      (identity, next) ->
        do
          setGraphPreserving next
          seq identity (return (XName identity (targetNameHint hint)))

reserveIdentity =
  do
    graph <- getGraph
    case G.freshId graph of
      (identity, next) -> do setGraphPreserving next; return identity

-- All pending instance sources are completed children, closed declarations,
-- or frozen exports. Recursive assumptions contribute equalities only.
-- Keep the surrounding unfinished graph unnormalized across this boundary.
flushGeneration :: Generate ()
flushGeneration = flushGenerationFor False []

flushGenerationFor useCatalog pending =
  let roots = concatMap (\(PendingRecursive _ _ bodies) -> map fst bodies) pending
   in WithCandidates
        ( \incremental (GraphSolver solveGraph continueGraph) memo cache state -> case state of
            Generation graph eqs es ->
              if incremental
                then do
                  initial <- case cache of
                    NoFlushCache -> solveGraph graph (reverse eqs) (reverse es)
                    FlushedSolver previous _ exports ->
                      continueGraph previous exports graph (reverse eqs) (reverse es)
                  solved <- improveGraph useCatalog continueGraph (memoFunDeps memo) roots (reverse es) initial
                  let nextGraph = Solver.solverGraph solved
                      nextId = G.nextId nextGraph
                      nextCache =
                        if IM.size (G.nodes nextGraph) >= 256
                          then seq nextId (FlushedSolver solved nextId [])
                          else NoFlushCache
                  seq nextGraph (seq nextCache (Right ((), Generation nextGraph [] [], memo, nextCache)))
                else do
                  initial <- solveGraph graph (reverse eqs) (reverse es)
                  solved <- improveGraph useCatalog continueGraph (memoFunDeps memo) roots (reverse es) initial
                  finished <- Solver.finish solved
                  seq finished (Right ((), Generation finished [] [], memo, NoFlushCache))
        )

equality a b =
  Generate
    ( \state ->
        case state of
          Generation graph eqs es -> Right ((), Generation graph ((a, b) : eqs) es)
    )

edge gen target =
  Generate
    ( \state ->
        case state of
          Generation graph eqs es ->
            let e = Edge gen target
             in Right (e, Generation graph eqs (Instantiate e : es))
    )

projectCase fields =
  Generate
    ( \state ->
        case state of
          Generation graph eqs steps ->
            Right ((), Generation graph eqs (ProjectCase fields : steps))
    )

evaluateStep :: Solver -> SolveStep -> Either String Solver
evaluateStep solver step =
  case step of
    Instantiate e -> Solver.instantiateClosed (fromGen e) (toNode e) solver
    ProjectCase fields -> Solver.projectCaseFields fields solver

evaluateSteps :: Solver -> [SolveStep] -> Either String Solver
evaluateSteps initial steps = foldM evaluateStep initial steps

-- These entry points accept an externally supplied prepared solver.
evaluatePreparedStep :: Solver -> SolveStep -> Either String Solver
evaluatePreparedStep solver step =
  case step of
    Instantiate e -> Solver.instantiateClosedPrepared (fromGen e) (toNode e) solver
    ProjectCase fields -> Solver.projectCaseFields fields solver

evaluatePreparedSteps :: Solver -> [SolveStep] -> Either String Solver
evaluatePreparedSteps initial steps =
  let advance (solver, cache) step = case step of
        Instantiate e -> Solver.instantiateClosedWith cache (fromGen e) (toNode e) solver
        ProjectCase fields -> mapEither (\result -> (result, cache)) (Solver.projectCaseFields fields solver)
   in mapEither fst (foldM advance (initial, Solver.emptyUnificationCache) steps)

generalization (Typed gen _) = gen
generalization (QuantifiedWanted gen _) = gen

rawForm (Typed _ f) = f
rawForm (QuantifiedWanted _ f) = f

form typed = stripGivenScope (rawForm typed)

stripGivenScope f = case f of FWithGivens _ body -> stripGivenScope body; _ -> f

fromGen (Edge gen _) = gen

toNode (Edge _ target) = target

initialGraph (Constraints graph _ _ _) = graph

skeleton (Constraints _ typed _ _) = typed

equalities (Constraints _ _ eqs _) = eqs

solveSteps (Constraints _ _ _ steps) = steps

-- Edge-only inspection/evidence view. Solver drivers must use solveSteps.
instances constraints =
  concatMap
    ( \step -> case step of
        Instantiate e -> [e]
        ProjectCase _ -> []
    )
    (solveSteps constraints)

sameFlag :: Flag -> Flag -> Bool
sameFlag Flexible Flexible = True
sameFlag Rigid Rigid = True
sameFlag _ _ = False

sameType :: SType -> SType -> Bool
sameType (STVar a) (STVar b) = eqString a b
sameType SBottom SBottom = True
sameType (SBottomKind a) (SBottomKind b) = Kind.eqKind a b
sameType (SArrow a b) (SArrow c d) = (sameType a c && sameType b d)
sameType (SCon a xs) (SCon b ys) = (eqString a b && sameTypes xs ys)
sameType (STypeApp f a) (STypeApp g b) = (sameType f g && sameType a b)
sameType (SForall f a b t) (SForall g x y u) =
  (sameFlag f g && (eqString a x && (sameType b y && sameType t u)))
sameType (SQualified ps a) (SQualified qs b) = (samePredicates ps qs && sameType a b)
sameType _ _ = False

sameTypes :: [SType] -> [SType] -> Bool
sameTypes [] [] = True
sameTypes (a : rest) (b : remaining) = (sameType a b && sameTypes rest remaining)
sameTypes _ _ = False

samePredicate :: SPredicate -> SPredicate -> Bool
samePredicate (SPredicate n xs) (SPredicate m ys) =
  eqString n m && sameTypes xs ys
samePredicate (SQuantifiedPredicate vs1 ctx1 n xs) (SQuantifiedPredicate vs2 ctx2 m ys) =
  eqList (eqPair eqString (eqMaybe eqKind)) vs1 vs2
    && samePredicates ctx1 ctx2
    && eqString n m
    && sameTypes xs ys
samePredicate _ _ = False

samePredicates :: [SPredicate] -> [SPredicate] -> Bool
samePredicates [] [] = True
samePredicates (p : ps) (q : qs) =
  (samePredicate p q && samePredicates ps qs)
samePredicates _ _ = False

recursiveRHS :: RecursiveMode -> SExpr -> Core
recursiveRHS mode expression =
  case mode of
    CheckRecursive (SAnnotation [] ty) ->
      case expression of
        SChecked other _ ->
          if sameType ty other then desugar expression else CChecked ty expression
        _ -> CChecked ty expression
    _ -> desugar expression

desugar :: SExpr -> Core
desugar expression =
  case expression of
    SLocalLambda binder Nothing body -> CLocalLambda binder (desugar body)
    SLocalLambda binder (Just annotation) body ->
      CLocalLambda
        binder
        (CLocalLet binder (CApp (CCoerce annotation) (CLocalUse binder)) (desugar body))
    SLocalUse binder -> CLocalUse binder
    SLocalLet binder value body -> CLocalLet binder (desugar value) (desugar body)
    SVar n -> CVar n
    SGlobal i hint -> CGlobal i hint
    SDeclScope [i] (SLam n (Just annotation) body) ->
      CDeclScope [i] (CLam n (CDeclScope [i] (CLet n (CApp (CCoerce annotation) (CGlobal i n)) (desugar body))))
    SDeclScope ids body -> CDeclScope ids (desugar body)
    SWantedRefs dictionary candidates -> CWantedRefs dictionary candidates
    SWantedScope dictionary environment -> CWantedScope dictionary environment
    SGivenScope names body -> CGivenScope names (desugar body)
    SConstructor n -> CConstructor n
    SLam x Nothing body -> CLam x (desugar body)
    SLam x (Just annotation) body ->
      CLam x (CLet x (CApp (CCoerce annotation) (CVar x)) (desugar body))
    SApp a (SWantedScope dictionary candidates) -> scopedDictionaryApplications a [(dictionary, candidates)]
    SApp a b -> CApp (desugar a) (desugar b)
    SApplyDictionaries function arguments -> CApplyDictionaries function arguments
    SBindDictionaries names body -> CBindDictionaries names (desugar body)
    SLet x a b -> CLet x (desugar a) (desugar b)
    SAnn a annotation -> CApp (CCoerce annotation) (desugar a)
    SSignature a annotation ->
      case annotation of
        SAnnotation [] _ -> recursiveRHS (CheckRecursive annotation) a
        _ -> CApp (CCoerce annotation) (desugar a)
    SIntLit n -> CInt n
    SDoubleLit n -> CDouble n
    SBoolLit b -> CBool b
    SStringLit text -> CString text
    SPrimitive p -> CPrimitive p
    SCase a alternatives ->
      CCase
        (desugar a)
        ( map
            ( \branch ->
                case branch of
                  SAlternative pattern body -> (pattern, desugar body)
            )
            alternatives
        )
    SDo _ _ -> desugar (Desugar.desugarDo expression)
    SLocalRec definitions body ->
      CRec
        (map (\(binder, mode, rhs) -> (LocalRef binder, mode, recursiveRHS mode rhs)) definitions)
        (desugar body)
    SLetRec definitions body ->
      CRec
        ( map
            ( \definition ->
                case definition of
                  (n, annotation, rhs) -> (LexicalRef n, annotation, recursiveRHS annotation rhs)
            )
            definitions
        )
        (desugar body)
    SEquations _ -> panic "surface equations escaped lowering"
    SSourceDefinition _ -> panic "source definition provenance escaped class lowering"
    SCallSite _ _ _ -> panic "source call site escaped class lowering"
    SSharedBind _ _ _ _ _ -> panic "shared pattern bind escaped surface lowering"
    SInfixChain _ _ -> panic "infix chain escaped frontend lowering"
    SLeftSection _ _ -> panic "left operator section escaped frontend lowering"
    SRightSection _ _ -> panic "right operator section escaped frontend lowering"
    SUnaryNeg _ -> panic "unary negation escaped frontend lowering"
    SRecordConstruct _ _ -> panic "record construction escaped frontend lowering"
    SRecordUpdate _ _ -> panic "record update escaped frontend lowering"
    SGuard _ _ _ -> panic "guard expression escaped surface lowering"
    SGuardFail -> panic "guard failure escaped surface lowering"
    SFixityScope _ _ -> panic "local fixity scope escaped frontend lowering"
    SWanted dictionary candidates -> CWanted dictionary candidates
    SChecked ty body -> CChecked ty body

generate expression = generateProgram (SProgram [] expression)

generateProgram :: SProgram -> Either String Constraints
generateProgram = generateProgramWith SeparateEnvironments

generateProgramPretty :: SProgram -> Either String Constraints
generateProgramPretty = generateProgramWithUsing True SeparateEnvironments

generateFileProgram = generateProgramWith (SharedEnvironments emptyScopeOwnerTable)

generateProgramWith memo program = generateProgramWithUsing False memo program

generateProgramWithUsing pretty memo program = do
  constraints <- generateUncheckedProgramWithUsing pretty memo program
  G.validateGraph (initialGraph constraints)
  Right constraints

-- This entry point immediately solves the generated constraints. The
-- solver prepares and validates the same initial graph before using it.
generateAndSolveFileProgram :: SProgram -> Either String (Constraints, Solver)
generateAndSolveFileProgram = generateAndSolveFileProgramUsing False

generateAndSolveFileProgramPretty :: SProgram -> Either String (Constraints, Solver)
generateAndSolveFileProgramPretty = generateAndSolveFileProgramUsing True

generateAndSolveFileProgramUsing = generateAndSolveFileProgramWithDeps NoFunDeps

generateAndSolveProgramWithDeps deps program = do
  constraints <- generateProgramWithUsing True (withFunDeps deps SeparateEnvironments) program
  solved <- solveConstraintsWithDeps True deps Solver.continueFileGraphPretty Solver.solveGeneratedPretty constraints
  Right (constraints, solved)

generateAndSolveFileProgramWithDeps deps pretty program = do
  (constraints, cache) <- generateUncheckedProgramWithCacheUsing pretty (withFunDeps deps (SharedEnvironments emptyScopeOwnerTable)) program
  solved <- solveFileConstraintsWithDepsUsing True deps pretty cache constraints
  Right (constraints, solved)

generateUncheckedProgramWith memo program = generateUncheckedProgramWithUsing False memo program

generateUncheckedProgramWithUsing pretty memo program =
  mapEither fst (generateUncheckedProgramWithCacheUsing pretty memo program)

generateUncheckedProgramWithCache = generateUncheckedProgramWithCacheUsing False

generateUncheckedProgramWithCacheUsing pretty memo program =
  case program of
    SClassProgram _ _ _ _ ->
      Left "class declarations must be translated before constraint generation"
    SProgram declarations expression ->
      do
        datatypes <- D.validateDeclarations declarations
        lowered <- Surface.lowerExpression expression
        validateAnnotations datatypes lowered
        result <-
          startGenerationWithCacheUsing pretty memo (build datatypes M.empty Nothing M.empty (desugar lowered))
        case result of
          (typed, Generation graph eqs es, cache) ->
            Right (Constraints graph typed (reverse eqs) (reverse es), cache)

data BindingEnv
  = BindingEnv (Map String Binding) (Map (V.Index Declaration) Binding)
  | LocalSlots (IntMap Binding) BindingEnv
  | ClosedPrimitiveScope BindingEnv

compareRefSlot a b = compareInt (V.toInt a) (V.toInt b)

lookupTerm (LocalSlots slots inner) ref = case ref of
  LocalRef (Binder i _) -> IM.lookup (V.toInt i) slots
  _ -> lookupTerm inner ref
lookupTerm (ClosedPrimitiveScope env) ref = lookupTerm env ref
lookupTerm (BindingEnv locals globals) ref = case ref of
  LocalRef _ -> Nothing
  LexicalRef n -> M.lookup compareString n locals
  DeclRef i _ -> M.lookup compareRefSlot i globals

bindTerm outer@(LocalSlots slots inner) ref value = case ref of
  LocalRef binder -> bindLocal binder value outer
  _ -> LocalSlots slots (bindTerm inner ref value)
bindTerm (ClosedPrimitiveScope env) ref value = ClosedPrimitiveScope (bindTerm env ref value)
bindTerm outer@(BindingEnv locals globals) ref value = case ref of
  LocalRef binder -> bindLocal binder value outer
  LexicalRef n -> BindingEnv (M.insert compareString n value locals) globals
  DeclRef i _ -> BindingEnv locals (M.insert compareRefSlot i value globals)

lookupLocal binder@(Binder i _) env = case env of
  LocalSlots slots _ -> IM.lookup (V.toInt i) slots
  ClosedPrimitiveScope inner -> lookupLocal binder inner
  BindingEnv _ _ -> Nothing

bindLocal binder@(Binder i _) value env = case env of
  LocalSlots slots base -> LocalSlots (IM.insert (V.toInt i) value slots) base
  ClosedPrimitiveScope inner -> ClosedPrimitiveScope (bindLocal binder value inner)
  BindingEnv _ _ -> LocalSlots (IM.insert (V.toInt i) value IM.empty) env

bindTerms env entries = foldlStrict (\scope (ref, value) -> bindTerm scope ref value) env entries

isDeclarationRef ref = case ref of DeclRef _ _ -> True; _ -> False

withBoundRef ref action = if isDeclarationRef ref then withDeclarationScope action else action

evidenceBinding = evidenceBindingIn M.empty

evidenceBindingIn imported env (role, ref) = case lookupTerm env ref of
  Just (Mono name identity) -> Right (EvidenceBinding role name identity False)
  Just (Poly name source) -> Right (EvidenceBinding role name source True)
  Just (DeclaredPoly name _ declared) -> Right (DeclaredEvidenceBinding role name declared)
  Just (RecursiveMono _ _ _) -> Left "recursive dictionary interfaces require an explicit signature"
  Just (RecursiveDictionaryMono _ _ _ _) -> Left "recursive dictionary interfaces require an explicit signature"
  Nothing ->
    let missing = Left ("dictionary candidate is out of scope: " ++ termRefName ref)
     in case ref of
          DeclRef i _ -> case M.lookup compareRefSlot i imported of
            Just (name, declared) -> Right (DeclaredEvidenceBinding role name declared)
            Nothing -> missing
          _ -> missing

resolveCandidateEnvironment = resolveCandidateEnvironmentIn M.empty

resolveCandidateEnvironmentIn imported env gen (CandidateEnvironment owner refs) =
  WithCandidates
    ( \_ _ memo cache state -> do
        -- Only declaration references belong to a module's immutable base.
        ensure (all (compose isDeclarationRef snd) refs) "lexical binding in module evidence environment"
        let resolve = traverseEither (evidenceBindingIn imported env) refs
            fresh rows = ResolvedCandidateEnvironment gen rows
        case memo of
          SeparateEnvironments -> mapEither (\rows -> (fresh rows, state, memo, cache)) resolve
          _ ->
            let table = candidateTable memo
             in case Dependency.lookupScopeOwner owner table of
                  Just shared -> Right (shared, state, memo, cache)
                  Nothing -> do
                    rows <- resolve
                    let shared = fresh rows; next = Dependency.insertScopeOwner owner shared table
                    seq next (Right (shared, state, replaceCandidateTable memo next, cache))
    )

build :: DataEnv -> Map String Int -> Maybe Int -> Map String Binding -> Core -> Generate Typed
build datatypes typeScope parent locals = buildIn datatypes typeScope parent (BindingEnv locals M.empty)

buildIn :: DataEnv -> Map String Int -> Maybe Int -> BindingEnv -> Core -> Generate Typed
buildIn = buildInWithEvidence M.empty

-- Checked file imports that occur only in wanted inventories belong to the
-- evidence namespace. Frozen sources are strictly internal Poly bindings proven
-- immutable until solving (closed ImportedRoot schemes and post-flush
-- materialized exports), indexed by the exact TermRef under which they were
-- bound so caller-supplied or shadowed bindings never have their source ID
-- demanded prematurely. All public builders begin with emptyFrozenSources.
data FrozenSources
  = FrozenSources
      (Maybe (Map String (XName, Int)))
      (Maybe (Map (V.Index Declaration) (XName, Int)))
      (Maybe (IntMap (XName, Int)))

emptyFrozenSources :: FrozenSources
emptyFrozenSources = FrozenSources Nothing Nothing Nothing

lookupFrozenSource :: TermRef -> FrozenSources -> Maybe (XName, Int)
lookupFrozenSource ref (FrozenSources lexM declM localM) = case ref of
  LexicalRef name -> case lexM of
    Nothing -> Nothing
    Just m -> M.lookup compareString name m
  DeclRef i _ -> case declM of
    Nothing -> Nothing
    Just m -> M.lookup compareRefSlot i m
  LocalRef binder -> case localM of
    Nothing -> Nothing
    Just m -> case binder of Binder i _ -> IM.lookup (V.toInt i) m

insertFrozenSource :: FrozenSources -> (TermRef, (XName, Int)) -> FrozenSources
insertFrozenSource (FrozenSources lexM declM localM) (ref, entry) = case ref of
  LexicalRef name ->
    FrozenSources (Just (M.insert compareString name entry (fromMaybe M.empty lexM))) declM localM
  DeclRef i _ ->
    FrozenSources lexM (Just (M.insert compareRefSlot i entry (fromMaybe M.empty declM))) localM
  LocalRef binder ->
    FrozenSources lexM declM (Just (case binder of Binder i _ -> IM.insert (V.toInt i) entry (fromMaybe IM.empty localM)))

deleteFrozenSource :: FrozenSources -> TermRef -> FrozenSources
deleteFrozenSource frozen@(FrozenSources lexM declM localM) ref = case ref of
  LexicalRef name -> case lexM of
    Nothing -> frozen
    Just m -> FrozenSources (Just (M.delete compareString name m)) declM localM
  DeclRef i _ -> case declM of
    Nothing -> frozen
    Just m -> FrozenSources lexM (Just (M.delete compareRefSlot i m)) localM
  LocalRef binder -> case localM of
    Nothing -> frozen
    Just m -> FrozenSources lexM declM (Just (case binder of Binder i _ -> IM.delete (V.toInt i) m))

data WantedRoot a = WantedRoot Int Int Bool a FrozenSources

wantedRootOuter (WantedRoot outer _ _ _ _) = outer

wantedRootGen (WantedRoot _ local _ _ _) = local

wantedRootImported (WantedRoot _ _ _ m _) = m

wantedRootFrozen (WantedRoot _ _ _ _ f) = f

withCheckedRoot (WantedRoot outer _ _ m f) = WantedRoot outer outer True m f

withLocalRoot next (WantedRoot outer _ checked m f) =
  if checked then WantedRoot outer outer True m f else WantedRoot outer next False m f

withFrozenSources extra (WantedRoot outer local checked m f) =
  WantedRoot outer local checked m (foldlStrict insertFrozenSource f extra)

withHiddenFrozen ref root@(WantedRoot outer local checked m f) = case f of
  FrozenSources Nothing Nothing Nothing -> root
  _ -> WantedRoot outer local checked m (deleteFrozenSource f ref)

withHiddenFrozens refs root@(WantedRoot outer local checked m f) = case f of
  FrozenSources Nothing Nothing Nothing -> root
  _ -> WantedRoot outer local checked m (foldlStrict deleteFrozenSource f refs)

buildInWithEvidence imported datatypes typeScope parent env core =
  generalizeCore core
    parent
    ( \gen root ->
        withBindingRoot
          gen
          ( \scopeRoot ->
              buildCoreUnderIn True (WantedRoot scopeRoot scopeRoot False imported emptyFrozenSources) datatypes typeScope env gen root core
          )
    )

data ImportedDeclaration = ImportedGraph String XName Int | ImportedEvidence String XName XType

-- Sealed atomic runner for authenticated closed imports (exclusively used by
-- Bootstrap.ImportedRoot). Starts from emptyGraph with zero pending equalities
-- or steps, allocates only closed CheckRecursive (SAnnotation [] _) imports
-- (or pure evidence templates with non-negative width), grants frozen-source
-- permission exclusively to the freshly allocated ImportedGraph Gen IDs under
-- (True, BatchedEnvironments _), builds the continuation, and seals the
-- Generate monad before returning. No bare IntSet or WantedRoot crosses out.
startImportedGenerationWithCacheUsing ::
  Bool ->
  CandidateMemo ->
  DataEnv ->
  Maybe [V.Index Declaration] ->
  (Int -> (String, RecursiveMode, Core) -> Maybe (XType, Int, [(String, Kind)])) ->
  [(String, RecursiveMode, Core)] ->
  Core ->
  Either String ((Typed, [ImportedDeclaration], [(String, Kind)]), Generation, FlushCache)
startImportedGenerationWithCacheUsing pretty memo datatypes ids tryEvidence definitions inner =
  startGenerationWithCacheUsing
    pretty
    memo
    ( do
        gen <- newNode (GGen (-1)) Nothing Flexible
        root <- newNode GBot (Just gen) Flexible
        setNode gen (Node (GGen root) Nothing Flexible)
        -- An evidence-only declaration allocates no graph nodes. Reserve
        -- the same fresh name, two leading IDs and template width in order.
        -- Flush the cursor before any graph declaration or continuation.
        let reserve graph pending serial =
              if pending
                then setGraph (G.mkGraph (G.nodes graph) (G.links graph) serial)
                else return ()
            allocate graph pending serial acc remaining = case remaining of
              [] -> do
                reserve graph pending serial
                return (reverse acc)
              d@(key, mode, _) : rest -> case mode of
                CheckRecursive (SAnnotation [] _) ->
                  let first = advanceIdentity serial 2
                      ordinary = do
                        reserve graph pending serial
                        (n, binder, source, _) <- declareRecursive datatypes gen d
                        next <- getGraph
                        allocate next False (G.nextId next) ((ImportedGraph n binder source, []) : acc) rest
                   in case tryEvidence first d of
                        Just (rebuilt, width, kinds) ->
                          if width >= 0
                            then
                              let next = advanceIdentity first width
                                  name = XName serial (targetNameHint key)
                                  row = (ImportedEvidence key name rebuilt, kinds)
                               in seq next (allocate graph True next (row : acc) rest)
                            else ordinary
                        Nothing -> ordinary
                _ -> failGenerate "imported declaration requires closed annotation"
        initial <- getGraph
        rows <- allocate initial False (G.nextId initial) [] definitions
        let imports = map fst rows
            kinds = concatMap snd rows
            graphBinding imported = case imported of
              ImportedGraph key name source -> Just (key, Poly name source)
              _ -> Nothing
            evidenceBinding imported = case imported of
              ImportedEvidence _ name ty -> Just (name, ty)
              _ -> Nothing
            indexed slots project =
              M.fromList
                compareRefSlot
                ( mapMaybe
                    (\(i, row) -> mapOptional (\value -> (i, value)) (project row))
                    (zip slots imports)
                )
            scope = case ids of
              Nothing -> BindingEnv (M.fromList compareString (mapMaybe graphBinding imports)) M.empty
              Just slots -> BindingEnv M.empty (indexed slots (\row -> mapOptional snd (graphBinding row)))
            evidence = case ids of
              Nothing -> M.empty
              Just slots -> indexed slots evidenceBinding
            frozenEntry imported = case imported of
              ImportedGraph key name source -> Just (key, (name, source))
              _ -> Nothing
            frozen = case ids of
              Nothing ->
                let lexFrozen = M.fromList compareString (mapMaybe frozenEntry imports)
                 in if M.null lexFrozen then emptyFrozenSources else FrozenSources (Just lexFrozen) Nothing Nothing
              Just slots ->
                let declFrozen = indexed slots (\row -> mapOptional snd (frozenEntry row))
                 in if M.null declFrozen then emptyFrozenSources else FrozenSources Nothing (Just declFrozen) Nothing
        continuation <-
          WithCandidates
            ( \incremental solveGraph activeMemo cache state ->
                let admitted = case (incremental, activeMemo) of
                      (True, BatchedEnvironments _) -> frozen
                      _ -> emptyFrozenSources
                 in seq
                      admitted
                      ( runWithSolver
                          incremental
                          solveGraph
                          activeMemo
                          cache
                          ( generalizeCore inner
                              (Just gen)
                              ( \cGen cRoot ->
                                  withBindingRoot
                                    cGen
                                    ( \scopeRoot ->
                                        buildCoreUnderIn
                                          True
                                          (WantedRoot scopeRoot scopeRoot False evidence admitted)
                                          datatypes
                                          M.empty
                                          scope
                                          cGen
                                          cRoot
                                          inner
                                    )
                              )
                          )
                          state
                      )
            )
        proof <- edge (generalization continuation) root
        return (Typed gen (FRecursive [] continuation proof), imports, kinds)
    )

-- Generate and solve in one scope. In particular, do not accept a memo
-- here: a prefilled owner table can contain arbitrary tokens and rows.
startAndSolveImportedGenerationWithCacheUsing pretty deps datatypes ids tryEvidence definitions inner = do
  let memo = withFunDeps deps (BatchedEnvironments emptyScopeOwnerTable)
  (result@(typed, _, _), Generation graph eqs es, cache) <-
    startImportedGenerationWithCacheUsing pretty memo datatypes ids tryEvidence definitions inner
  let constraints = Constraints graph typed (reverse eqs) (reverse es)
  solved <- solveFileConstraintsWithDepsUsing True deps pretty cache constraints
  Right (result, constraints, solved)

generalize :: Maybe Int -> (Int -> Int -> Generate Form) -> Generate Typed
generalize = generalizeWith Typed

-- Only inspect the request after its candidates have resolved. A checked
-- body normally has a separate Gen. The only exception is quantifiedWitness,
-- which returns the evidence form itself, possibly under a lexical frame.
generalizeCore :: Core -> Maybe Int -> (Int -> Int -> Generate Form) -> Generate Typed
generalizeCore core =
  let wrap current gen f =
        let request dictionary =
              if quantifiedDictionary dictionary then QuantifiedWanted gen f else Typed gen f
         in case current of
              CGivenScope _ body -> wrap body gen f
              CWanted dictionary _ -> request dictionary
              CWantedRefs dictionary _ -> request dictionary
              CWantedScope dictionary _ -> request dictionary
              CChecked _ _ -> case stripGivenScope f of
                FEvidence _ -> QuantifiedWanted gen f
                FScopedEvidence _ -> QuantifiedWanted gen f
                _ -> Typed gen f
              _ -> Typed gen f
   in generalizeWith (wrap core)

generalizeWith :: (Int -> Form -> Typed) -> Maybe Int -> (Int -> Int -> Generate Form) -> Generate Typed
generalizeWith wrap parent makeForm = do
  gen <- newNode (GGen (-1)) parent Flexible
  root <- newNode GBot (Just gen) Flexible
  setNode gen (Node (GGen root) parent Flexible)
  f <- makeForm gen root
  return (wrap gen f)

-- Descendants are generated under the same binding root. An entry may
-- start inside an existing graph, including the crate import wrappers.
-- Derive its root from that graph once, only if a wanted type needs it.
withBindingRoot :: forall a. Int -> (Int -> Generate a) -> Generate a
withBindingRoot gen action = do
  graph <- getGraph
  action (outermost graph gen)

buildUnder :: Int -> DataEnv -> Map String Int -> Int -> BindingEnv -> Core -> Generate Typed
buildUnder root = buildUnderIn (WantedRoot root root False M.empty emptyFrozenSources)

buildUnderIn scopeRoot datatypes typeScope parent env core =
  generalizeCore core (Just parent) (\gen root -> buildCoreUnderIn True scopeRoot datatypes typeScope env gen root core)

buildCore ::
  DataEnv ->
  Map String Int ->
  BindingEnv ->
  Int ->
  Int ->
  Core ->
  Generate Form
buildCore datatypes typeScope env gen root core =
  withBindingRoot
    gen
    (\scopeRoot -> buildCoreUnder scopeRoot datatypes typeScope env gen root core)

-- The authenticated imported scheme has the precise rank-one shape
-- forall a. D a -> [Char] -> a. Every constructor in its checked
-- embedding is rigid, and the unique flexible hole belongs to the
-- outer arrow. Other converters keep ordinary application inference.
caseConverter :: BindingEnv -> Graph -> TermRef -> Bool
caseConverter env graph ref =
  let node = G.nodeAt graph
      nominal parent name ty = case node ty of
        Node (GCon actual []) (Just owner) Rigid -> owner == parent && eqString actual name
        _ -> False
      list parent ty = case node ty of
        Node (GTyApp head element) (Just owner) Rigid ->
          owner
            == parent
            && ( case node head of
                   Node (GTyCon name (KArrow Star Star)) (Just holder) Rigid ->
                     holder == ty && eqString name "[]" && nominal ty "Char" element
                   _ -> False
               )
        _ -> False
      dictionary parent parameter ty = case node ty of
        Node (GTyApp head argument) (Just owner) Rigid ->
          owner
            == parent
            && argument
            == parameter
            && (case node head of Node (GTyCon _ (KArrow Star Star)) (Just holder) Rigid -> holder == ty; _ -> False)
        _ -> False
      scheme source =
        let root = G.genRoot graph source
         in case node root of
              Node (GArr domain range) (Just owner) Flexible ->
                owner
                  == source
                  && ( case node range of
                         Node (GArr chars parameter) (Just holder) Rigid ->
                           holder
                             == root
                             && dictionary root parameter domain
                             && list range chars
                             && ( case node parameter of
                                    Node GBot (Just binding) Flexible -> binding == root
                                    _ -> False
                                )
                         _ -> False
                     )
              _ -> False
   in case ref of
        DeclRef _ _ -> case lookupTerm env ref of Just (Poly _ source) -> scheme source; _ -> False
        _ -> False

checkedStringConverterName env graph ref =
  if not (caseConverter env graph ref)
    then Nothing
    else case lookupTerm env ref of
      Just (Poly name source) -> case G.tag (G.nodeAt graph (G.genRoot graph source)) of
        GArr domain _ -> case G.tag (G.nodeAt graph domain) of
          GTyApp head _ -> case G.tag (G.nodeAt graph head) of
            GTyCon dictionary _ -> Just (name, dictionary)
            _ -> Nothing
          _ -> Nothing
        _ -> Nothing
      _ -> Nothing

caseCoreRef :: Core -> Maybe TermRef
caseCoreRef expr = case expr of
  CVar name -> Just (LexicalRef name)
  CGlobal i name -> Just (DeclRef i name)
  _ -> Nothing

caseRefTerm :: TermRef -> Core
caseRefTerm ref = case ref of
  LocalRef b -> CLocalUse b
  LexicalRef name -> CVar name
  DeclRef i name -> CGlobal i name

stringArm :: Core -> Maybe (TermRef, TermRef, String, String)
stringArm expr = case expr of
  CApp function (CApp (CApp conversion (CVar dictionary)) (CApp (CPrimitive PTextToChars) (CString text))) -> do
    f <- caseCoreRef function
    c <- caseCoreRef conversion
    Just (f, c, dictionary, text)
  _ -> Nothing

integerTest :: Core -> Maybe (TermRef, Int)
integerTest condition = case condition of
  CApp (CApp (CPrimitive PEqInt) subject) (CInt key) -> mapOptional (\name -> (name, key)) (caseCoreRef subject)
  _ -> Nothing

-- Arms stay in source order, including repeated keys. No later literal
-- forces its function, evidence, payload or the otherwise branch.
stringCallRun ::
  BindingEnv ->
  (TermRef, Int) ->
  (TermRef, TermRef, String, String) ->
  Core ->
  Maybe ([(Int, String, String)], Core)
stringCallRun env (subject, key) (f, convert, evidence, first) no =
  let collect rows expr = case expr of
        CApp (CApp (CApp (CPrimitive PIfThenElse) test) arm) rest ->
          let next = do
                (s, k) <- integerTest test
                (g, c, d, text) <- stringArm arm
                if compareTermRef s subject /= 0 || compareTermRef g f /= 0 || compareTermRef c convert /= 0
                  then Nothing
                  else case lookupTerm env (LexicalRef d) of
                    Just (Mono _ _) -> Just (k, d, text)
                    _ -> Nothing
           in case next of
                Just row -> collect (row : rows) rest
                Nothing -> (rows, expr)
        _ -> (rows, expr)
   in case lookupTerm env (LexicalRef evidence) of
        Just (Mono _ _) -> case collect [(key, evidence, first)] no of
          (rows, rest) -> if null (drop 7 rows) then Nothing else Just (reverse rows, rest)
        _ -> Nothing

-- This surface form can only be issued by the class planner. Collect a
-- contiguous prefix once, including when a callee fails admission.
scopedDictionaryApplications expression arguments = case expression of
  SApp inner (SWantedScope dictionary candidates) ->
    scopedDictionaryApplications inner ((dictionary, candidates) : arguments)
  SGlobal slot hint ->
    if null (drop 7 arguments)
      then ordinaryScopedDictionaries (CGlobal slot hint) arguments
      else CApplyScopedDictionaries (DeclRef slot hint) arguments
  _ -> ordinaryScopedDictionaries (desugar expression) arguments

ordinaryScopedDictionaries callee arguments =
  foldl
    ( \f (dictionary, candidates) ->
        CApp f (CWantedScope dictionary candidates)
    )
    callee
    arguments

-- Only the scheme root may be flexible. Every structural child of the
-- saved arrow is rigid, closed and owned by this scheme. No intermediate
-- function can generalize a free type or introduce another type argument.
groundDictionaryDomains graph source operands =
  let root = G.resolve graph (G.genRoot graph source)
      reached = G.reachable graph root
      owns n owner =
        if n == root
          then owner == source
          else owner == source || IS.member (G.resolve graph owner) reached
      fixed n = case G.nodeAt graph n of
        Node tag (Just owner) flag ->
          owns n owner
            && (n == root || G.equalFlag flag Rigid)
            && ( case tag of
                   GArr _ _ -> True
                   GCon _ _ -> True
                   GTyCon _ _ -> True
                   GTyApp _ _ -> True
                   _ -> False
               )
        _ -> False
      named label n = case G.tag (G.nodeAt graph n) of
        GCon name _ -> eqString label name
        GTyCon name _ -> eqString label name
        GTyApp f _ -> named label f
        _ -> False
      walk n pending = case pending of
        [] -> True
        (label, _) : rest -> case G.tag (G.nodeAt graph n) of
          GArr domain tail -> named label domain && walk tail rest
          _ -> False
   in walk root operands && all fixed (IS.toList reached)

-- Read a complete, monomorphic checked arrow prefix. A first-order tail
-- is embedded under the caller; no node of the saved scheme is mutated.
repeatedDictionaryCall graph source operands alreadyGround =
  let root = G.genRoot graph source
      atom n = case G.tag (G.nodeAt graph n) of
        GTyApp f a -> case (G.tag (G.nodeAt graph f), G.tag (G.nodeAt graph a)) of
          (GTyCon c (KArrow Star Star), GCon t []) -> Just (c, t)
          _ -> Nothing
        _ -> Nothing
      nominal n = case G.tag (G.nodeAt graph n) of GCon c [] -> Just (SCon c []); _ -> Nothing
      tail n = case G.tag (G.nodeAt graph n) of
        GArr a b -> do x <- nominal a; y <- nominal b; Just (SArrow x y)
        _ -> nominal n
      walk c t first n remaining = case remaining of
        [] -> tail n
        _ : more -> case G.tag (G.nodeAt graph n) of
          GArr domain result ->
            if domain == first
              then walk c t first result more
              else do
                (other, actual) <- atom domain
                if eqString c other && eqString t actual then walk c t first result more else Nothing
          _ -> Nothing
   in case (operands, G.tag (G.nodeAt graph root)) of
        (_ : _ : _, GArr first _) -> do
          (c, t) <- atom first
          result <- walk c t first root operands
          if alreadyGround || groundDictionaryDomains graph source (map (\_ -> (c, ())) operands)
            then Just (c, t, result)
            else Nothing
        _ -> Nothing

fileApplication specialized ordinary =
  WithCandidates
    ( \incremental solveGraph memo cache state ->
        runWithSolver
          incremental
          solveGraph
          memo
          cache
          ( case memo of
              SeparateEnvironments -> ordinary
              _ -> specialized
          )
          state
    )

incrementalFileApplication specialized ordinary =
  WithCandidates
    ( \incremental solveGraph memo cache state ->
        runWithSolver
          incremental
          solveGraph
          memo
          cache
          ( case (incremental, memo) of
              (True, BatchedEnvironments _) -> specialized
              _ -> ordinary
          )
          state
    )

-- Three-state bounded ownership check for frozen Poly spines. Only KnownExternal
-- may truncate traversal; Unknown (budget exhausted, cycle, missing node, broken
-- link, or structural Gen) fails closed and rejects specialization.
data SpineOwnership = KnownOwned | KnownExternal | Unknown

safeResolveBounded :: Graph -> Int -> Int -> Maybe Int
safeResolveBounded graph fuel n =
  if fuel <= 0
    then Nothing
    else case IM.lookup n (G.links graph) of
      Nothing -> if IM.member n (G.nodes graph) then Just n else Nothing
      Just next -> if next == n then Nothing else safeResolveBounded graph (fuel - 1) next

ownedInBounded :: Graph -> Int -> Int -> Int -> SpineOwnership
ownedInBounded graph s fuel n =
  if fuel <= 0
    then Unknown
    else case IM.lookup n (G.nodes graph) of
      Nothing -> Unknown
      Just nd ->
        if G.isGen (G.tag nd)
          then Unknown
          else case G.binder nd of
            Nothing -> Unknown
            Just rawP -> case safeResolveBounded graph 128 rawP of
              Nothing -> Unknown
              Just p ->
                if p == s
                  then KnownOwned
                  else case IM.lookup p (G.nodes graph) of
                    Nothing -> Unknown
                    Just pNode ->
                      if G.isGen (G.tag pNode)
                        then KnownExternal
                        else ownedInBounded graph s (fuel - 1) p

-- Check that a frozen Poly source Gen has a k-step owned right-nested arrow spine
-- where the owned subgraph reachable from r0 is acyclic (three-color Gray/Black
-- bounded DFS rejecting active-path back-edges while permitting legitimate DAG
-- sharing), every intermediate arrow r_1..r_{k-1} has exact per-slot structural
-- in-degree 1, and no intermediate arrow binds a Flexible or bottom child (neither
-- a Rigid rank-2 return scheme nor a Flexible bounded polymorphic return scheme).
-- Charges 1 per structural slot (budget 256).
flatArrowSpine :: Graph -> Int -> Int -> Bool
flatArrowSpine graph source k =
  if k < 1 || k > 64
    then False
    else case safeResolveBounded graph 128 source of
      Nothing -> False
      Just s -> case IM.lookup s (G.nodes graph) of
        Just (Node (GGen rawR0) _ _) -> case safeResolveBounded graph 128 rawR0 of
          Nothing -> False
          Just r0 ->
            let walk remN cur spineSeen inters =
                  if remN <= 0
                    then
                      if IS.member cur spineSeen
                        then Nothing
                        else Just inters
                    else
                      if IS.member cur spineSeen
                        then Nothing
                        else case ownedInBounded graph s 128 cur of
                          KnownOwned -> case IM.lookup cur (G.nodes graph) of
                            Just nd -> case G.tag nd of
                              GArr rawDom rawTail -> case safeResolveBounded graph 128 rawDom of
                                Nothing -> Nothing
                                Just _ -> case safeResolveBounded graph 128 rawTail of
                                  Nothing -> Nothing
                                  Just tail ->
                                    let spineSeen' = IS.insert cur spineSeen
                                        inters' = if cur /= r0 then IS.insert cur inters else inters
                                     in walk (remN - 1) tail spineSeen' inters'
                              _ -> Nothing
                            Nothing -> Nothing
                          _ -> Nothing
             in case walk k r0 IS.empty IS.empty of
                  Nothing -> False
                  Just inters ->
                    case IM.lookup r0 (G.nodes graph) of
                      Nothing -> False
                      Just r0Node ->
                        let dfs fuel active done counts frames = case frames of
                              [] -> all (\r -> IM.findWithDefault 0 r counts == 1) (IS.toList inters)
                              (u, []) : rest ->
                                dfs fuel (IS.delete u active) (IS.insert u done) counts rest
                              (u, rawCh : more) : rest ->
                                if fuel <= 0
                                  then False
                                  else case safeResolveBounded graph 128 rawCh of
                                    Nothing -> False
                                    Just ch ->
                                      let fuel1 = fuel - 1
                                          nextCount =
                                            if IS.member ch inters
                                              then IM.findWithDefault 0 ch counts + 1
                                              else 0
                                       in if nextCount > 1
                                            then False
                                            else
                                              let counts1 =
                                                    if nextCount == 1
                                                      then IM.insert ch 1 counts
                                                      else counts
                                               in if IS.member ch active
                                                    then False
                                                    else
                                                      if IS.member ch done
                                                        then dfs fuel1 active done counts1 ((u, more) : rest)
                                                        else case ownedInBounded graph s 128 ch of
                                                          KnownExternal ->
                                                            dfs fuel1 active (IS.insert ch done) counts1 ((u, more) : rest)
                                                          KnownOwned -> case IM.lookup ch (G.nodes graph) of
                                                            Nothing -> False
                                                            Just nd -> case G.binder nd of
                                                              Nothing -> False
                                                              Just rawB -> case safeResolveBounded graph 128 rawB of
                                                                Nothing -> False
                                                                Just b ->
                                                                  if IS.member b inters && (G.isBottom (G.tag nd) || G.equalFlag (G.flag nd) Flexible)
                                                                    then False
                                                                    else dfs fuel1 (IS.insert ch active) done counts1 ((ch, G.children (G.tag nd)) : (u, more) : rest)
                                                          Unknown -> False
                         in dfs 256 (IS.singleton r0) IS.empty IM.empty [(r0, G.children (G.tag r0Node))]
        _ -> False

data ScanScope = ScanScope (Map String ()) IntSet

data ScanWork
  = ScanArgs [Core]
  | ScanCore ScanScope Core
  | ScanCaseAlts ScanScope (Maybe DataDecl) [(SPattern, Core)]

emptyScanScope :: ScanScope
emptyScanScope = ScanScope M.empty IS.empty

addScanLex :: String -> ScanScope -> ScanScope
addScanLex name (ScanScope lex locals) = ScanScope (M.insert compareString name () lex) locals

addScanLocal :: Binder -> ScanScope -> ScanScope
addScanLocal binder (ScanScope lex locals) =
  ScanScope lex (case binder of Binder i _ -> IS.insert (V.toInt i) locals)

validEmbeddedType :: Map String () -> SType -> Bool
validEmbeddedType scope0 ty0 =
  let go work = case work of
        [] -> True
        (scope, ty) : rest -> case ty of
          STVar name -> M.member compareString name scope && go rest
          SBottom -> go rest
          SBottomKind _ -> go rest
          SArrow a b -> go ((scope, a) : (scope, b) : rest)
          SCon _ args -> go (append (map (\a -> (scope, a)) args) rest)
          STypeApp f a -> go ((scope, f) : (scope, a) : rest)
          SForall _ name bound body ->
            go ((scope, bound) : (M.insert compareString name () scope, body) : rest)
          SQualified _ _ -> False
   in go [(scope0, ty0)]

constructorFieldsValid :: DataDecl -> ConstructorDecl -> Bool
constructorFieldsValid d ctor =
  let scope =
        foldlStrict
          (\acc (name, _) -> M.insert compareString name () acc)
          M.empty
          (zip (D.datatypeParameters d) (D.datatypeBinders d))
   in case mapM sourceField (D.constructorFields ctor) of
        Left _ -> False
        Right fields -> all (validEmbeddedType scope) fields

validDeclaredField :: Map String () -> Field -> Bool
validDeclaredField scope0 field0 =
  let go work = case work of
        [] -> True
        (scope, field) : rest -> case field of
          Parameter name -> M.member compareString name scope && go rest
          Function a b -> go ((scope, a) : (scope, b) : rest)
          Applied _ args -> go (append (map (\a -> (scope, a)) args) rest)
          Application f a -> go ((scope, f) : (scope, a) : rest)
          Quantified name _ body ->
            go ((M.insert compareString name () scope, body) : rest)
   in go [(scope0, field0)]

patternFieldsValid :: DataDecl -> ConstructorDecl -> Bool
patternFieldsValid d ctor =
  let scope =
        foldlStrict
          (\acc name -> M.insert compareString name () acc)
          M.empty
          (D.datatypeParameters d)
      validField field = case field of
        Parameter name -> M.member compareString name scope
        Quantified _ _ _ -> validDeclaredField scope field
        _ -> case sourceField field of
          Left _ -> False
          Right ty -> validEmbeddedType scope ty
   in all validField (D.constructorFields ctor)

-- Strictly bounded, zero-premature-bottom pre-scan over all 26 Core constructors.
-- Verifies operands cannot flush, checks early generation errors before touching
-- subsequent arguments or bodies, and falls back to ordinary binary FApply on
-- declaration-scope / wanted-scope forms (CDeclScope, CWantedScope,
-- CApplyScopedDictionaries, CWanted, CWantedRefs, CCoerce, CRec, CChecked).
flushFreeOperands ::
  DataEnv ->
  BindingEnv ->
  Int ->
  [Core] ->
  Bool
flushFreeOperands datatypes env budget0 args0 =
  let hasLex (ScanScope lex _) x =
        M.member compareString x lex
          || ( case lookupTerm env (LexicalRef x) of
                 Just _ -> True
                 Nothing -> case P.lookupPrimitive x of Just _ -> True; Nothing -> False
             )
      hasLocal (ScanScope _ locals) binder@(Binder i _) =
        IS.member (V.toInt i) locals
          || (case lookupLocal binder env of Just _ -> True; Nothing -> False)
      hasDecl i = case lookupTerm env (DeclRef i "") of
        Just _ -> True
        Nothing -> False
      hasRef scope ref = case ref of
        LocalRef b -> hasLocal scope b
        LexicalRef x -> hasLex scope x
        DeclRef i _ -> hasDecl i
      validGivenLex (ScanScope lex _) x =
        M.member compareString x lex
          || ( case lookupTerm env (LexicalRef x) of
                 Just (Mono _ _) -> True
                 Just (Poly _ _) -> True
                 Just (DeclaredPoly _ _ _) -> True
                 _ -> False
             )
      checkBoundedList f b xs = case xs of
        [] -> Just b
        x : more ->
          if b <= 0
            then Nothing
            else if f x then checkBoundedList f (b - 1) more else Nothing
      bindLexNames b scope xs = case xs of
        [] -> Just (b, scope)
        x : more ->
          if b <= 0
            then Nothing
            else bindLexNames (b - 1) (addScanLex x scope) more
      checkExactArity b expected xs = case xs of
        [] -> if expected == 0 then Just b else Nothing
        _ : more ->
          if b <= 0 || expected <= 0
            then Nothing
            else checkExactArity (b - 1) (expected - 1) more
      -- Match Data.checkAlternatives exact evaluation order:
      -- Phase 1: non-empty, distinct constructor names, unique trailing default
      -- (never touches pattern field lists before checking tags/defaults).
      -- Phase 2: per alternative, lookupConstructor BEFORE inspecting fields,
      -- then verify same datatype owner and exact arity.
      -- Phase 3: exhaustiveness when no default alternative is present.
      checkCaseAlternatives b alts =
        if null alts
          then Nothing
          else
            let phase1 remB seenNames hasDef remaining = case remaining of
                  [] -> Just (remB, seenNames, hasDef)
                  (pat, _) : more ->
                    if remB <= 0
                      then Nothing
                      else case pat of
                        SConstructorPattern c _ ->
                          if M.member compareString c seenNames
                            then Nothing
                            else phase1 (remB - 1) (M.insert compareString c () seenNames) hasDef more
                        SLocalConstructorPattern c _ ->
                          if M.member compareString c seenNames
                            then Nothing
                            else phase1 (remB - 1) (M.insert compareString c () seenNames) hasDef more
                        SDefaultPattern _ ->
                          if hasDef || not (null more)
                            then Nothing
                            else phase1 (remB - 1) seenNames True more
                        SLocalVariablePattern _ ->
                          if hasDef || not (null more)
                            then Nothing
                            else phase1 (remB - 1) seenNames True more
                        _ -> Nothing
                phase2 remB revOwners remaining = case remaining of
                  [] -> Just (remB, reverse revOwners)
                  (pat, _) : more -> case pat of
                    SConstructorPattern c names -> case D.lookupConstructor datatypes c of
                      Left _ -> Nothing
                      Right (d, ctor) -> case checkExactArity remB (length (D.constructorFields ctor)) names of
                        Nothing -> Nothing
                        Just nextB -> phase2 nextB (d : revOwners) more
                    SLocalConstructorPattern c fields -> case D.lookupConstructor datatypes c of
                      Left _ -> Nothing
                      Right (d, ctor) -> case checkExactArity remB (length (D.constructorFields ctor)) fields of
                        Nothing -> Nothing
                        Just nextB -> phase2 nextB (d : revOwners) more
                    _ -> phase2 remB revOwners more
             in case phase1 b M.empty False alts of
                  Nothing -> Nothing
                  Just (b1, seenNames, hasDef) -> case phase2 b1 [] alts of
                    Nothing -> Nothing
                    Just (b2, owners) -> case owners of
                      [] -> Just (b2, Nothing)
                      d : rest ->
                        if all (\other -> eqString (D.datatypeName d) (D.datatypeName other)) rest
                          && (hasDef || all (\c -> M.member compareString (D.constructorName c) seenNames) (D.datatypeConstructors d))
                          then Just (b2, Just d)
                          else Nothing
      prepareAltScope owner scope pat = case pat of
        SDefaultPattern Nothing -> Just scope
        SDefaultPattern (Just name) -> Just (addScanLex name scope)
        SLocalVariablePattern binder -> Just (addScanLocal binder scope)
        SConstructorPattern c names ->
          let step seen sc remaining = case remaining of
                [] -> Just sc
                Nothing : more -> step seen sc more
                Just n : more ->
                  if M.member compareString n seen
                    then Nothing
                    else step (M.insert compareString n () seen) (addScanLex n sc) more
           in case D.lookupConstructor datatypes c of
                Right (_, ctor) ->
                  if case owner of Just ownerD -> patternFieldsValid ownerD ctor; Nothing -> False
                    then step M.empty scope names
                    else Nothing
                Left _ -> Nothing
        SLocalConstructorPattern c fields ->
          let checkHints seenHints remaining = case remaining of
                [] -> True
                Nothing : more -> checkHints seenHints more
                Just binder : more ->
                  let hint = binderSpelling binder
                   in if M.member compareString hint seenHints
                        then False
                        else checkHints (M.insert compareString hint () seenHints) more
              checkSlots seenSlots sc remaining = case remaining of
                [] -> Just sc
                Nothing : more -> checkSlots seenSlots sc more
                Just binder@(Binder i _) : more ->
                  let slot = V.toInt i
                   in if IS.member slot seenSlots
                        then Nothing
                        else checkSlots (IS.insert slot seenSlots) (addScanLocal binder sc) more
           in case D.lookupConstructor datatypes c of
                Right (_, ctor) ->
                  if (case owner of Just ownerD -> patternFieldsValid ownerD ctor; Nothing -> False)
                    && checkHints M.empty fields
                    then checkSlots IS.empty scope fields
                    else Nothing
                Left _ -> Nothing
        _ -> Nothing
      prepareAlts owner scope acc alts = case alts of
        [] -> Just (reverse acc)
        (pat, body) : more -> case prepareAltScope owner scope pat of
          Nothing -> Nothing
          Just nextScope -> prepareAlts owner scope (ScanCore nextScope body : acc) more
      go b stack = case stack of
        [] -> True
        ScanArgs remaining : rest -> case remaining of
          [] -> go b rest
          arg : more -> go b (ScanCore emptyScanScope arg : ScanArgs more : rest)
        ScanCaseAlts scope owner alts : rest -> case prepareAlts owner scope [] alts of
          Nothing -> False
          Just branchWork -> go b (append branchWork rest)
        ScanCore scope expr : rest ->
          if b <= 0
            then False
            else
              let b1 = b - 1
               in case expr of
                    CGlobal i _ -> hasDecl i && go b1 rest
                    CDeclScope _ _ -> False
                    CWantedRefs _ _ -> False
                    CWantedScope _ _ -> False
                    CGivenScope names body -> case checkBoundedList (validGivenLex scope) b1 names of
                      Nothing -> False
                      Just bNext -> go bNext (ScanCore scope body : rest)
                    CLocalLambda binder body -> go b1 (ScanCore (addScanLocal binder scope) body : rest)
                    CLocalLet binder a body -> go b1 (ScanCore scope a : ScanCore (addScanLocal binder scope) body : rest)
                    CLocalUse binder -> hasLocal scope binder && go b1 rest
                    CVar x -> hasLex scope x && go b1 rest
                    CLam x body -> go b1 (ScanCore (addScanLex x scope) body : rest)
                    CBindDictionaries names body ->
                      if null names
                        then False
                        else case bindLexNames b1 scope names of
                          Nothing -> False
                          Just (bNext, nextScope) -> go bNext (ScanCore nextScope body : rest)
                    CApp f x -> go b1 (ScanCore scope f : ScanCore scope x : rest)
                    CApplyDictionaries fn arguments ->
                      if not (hasRef scope fn)
                        then False
                        else case checkBoundedList (hasLex scope) b1 arguments of
                          Nothing -> False
                          Just bNext -> go bNext rest
                    CApplyScopedDictionaries _ _ -> False
                    CLet x a body -> go b1 (ScanCore scope a : ScanCore (addScanLex x scope) body : rest)
                    CCoerce _ -> False
                    CInt _ -> go b1 rest
                    CDouble _ -> go b1 rest
                    CBool _ -> go b1 rest
                    CString _ -> go b1 rest
                    CPrimitive _ -> go b1 rest
                    CConstructor c -> case D.lookupConstructor datatypes c of
                      Right (d, ctor) -> constructorFieldsValid d ctor && go b1 rest
                      Left _ -> False
                    CCase scrut alts -> case checkCaseAlternatives b1 alts of
                      Nothing -> False
                      Just (bAfterAlts, owner) -> go bAfterAlts (ScanCore scope scrut : ScanCaseAlts scope owner alts : rest)
                    CRec _ _ -> False
                    CWanted _ _ -> False
                    CChecked _ _ -> False
   in go budget0 [ScanArgs args0]

-- A complete first-order producer can prove that all of these distinct
-- binders have one closed nominal predicate. Only their type is shared.
buildDictionaryPrefix common root = buildDictionaryPrefixIn common (WantedRoot root root False M.empty emptyFrozenSources)

buildDictionaryPrefixIn common scopeRoot datatypes typeScope env gen root names body =
  let bottom = newNode GBot (Just gen) Flexible
      setTag tag = setNode root (Node tag (Just gen) Flexible)
   in do
        shared <- case common of
          Nothing -> return Nothing
          Just (constructor, argument) -> do
            known <- embed datatypes M.empty (SCon constructor [SCon argument []])
            attach gen Rigid known
            return (Just known)
        parameters <-
          mapM
            ( \n -> do
                name <- freshName n
                domain <- case shared of Nothing -> bottom; Just known -> return known
                return (LexicalRef n, name, domain)
            )
            names
        result <- bottom
        case parameters of
          (_, _, first) : rest -> do
            tail <-
              foldM
                (\to (_, _, from) -> newNode (GArr from to) (Just gen) Flexible)
                result
                (reverse rest)
            setTag (GArr first tail)
          _ -> failGenerate "missing inferred dictionary binders"
        let bindings = map (\(ref, name, domain) -> (ref, Mono name domain)) parameters
        let scope = bindTerms env bindings
        let bodyRoot = case wantedRootFrozen scopeRoot of
              FrozenSources Nothing _ _ -> scopeRoot
              _ -> withHiddenFrozens (map fst bindings) scopeRoot
        value <- buildUnderIn bodyRoot datatypes typeScope gen (case common of Just _ -> ClosedPrimitiveScope scope; _ -> scope) body
        proof <- edge (generalization value) result
        return (FBindDictionaries (map (\(_, name, domain) -> (name, domain)) parameters) value proof)

quantifiedDictionary :: String -> Bool
quantifiedDictionary dictionary = eqString dictionary "$MLF.Quantified"

-- A generated quantified superclass is itself an evidence request. Its
-- type binders belong to the dictionary, not to a checked source body.
-- Preserve the whole scheme at this Gen root for all candidate stores.
quantifiedWitness ::
  ([(EvidenceRole, TermRef)] -> Generate Form) ->
  (CandidateEnvironment -> Generate Form) ->
  SType ->
  SExpr ->
  Generate (Maybe Form)
quantifiedWitness explicit scoped signature expression =
  -- Resolve candidates before inspecting the dictionary name, just as
  -- for an ordinary wanted. Only a quantified witness owns this Gen.
  -- Leave the memo untouched when the checked body needs its own Gen.
  let hole dictionary request =
        WithCandidates
          ( \incremental solveGraph memo cache state ->
              case runWithSolver incremental solveGraph memo cache request state of
                Left message -> Left message
                Right (resolved, after, nextMemo, nextCache) ->
                  if quantifiedDictionary dictionary
                    then Right (Just resolved, after, nextMemo, nextCache)
                    else Right (Nothing, state, memo, cache)
          )
   in case signature of
        SForall Flexible _ _ _ -> case expression of
          SWanted dictionary choices -> hole dictionary (explicit (map (\(role, n) -> (role, LexicalRef n)) choices))
          SWantedRefs dictionary refs -> hole dictionary (explicit refs)
          SWantedScope dictionary environment -> hole dictionary (scoped environment)
          _ -> return Nothing
        _ -> return Nothing

buildCoreUnder :: Int -> DataEnv -> Map String Int -> BindingEnv -> Int -> Int -> Core -> Generate Form
buildCoreUnder root = buildCoreUnderIn False (WantedRoot root root False M.empty emptyFrozenSources)

buildCoreUnderIn freshRoot scopeRoot datatypes typeScope env gen root core =
  let child = buildUnderIn scopeRoot datatypes typeScope gen
   in let bottom = newNode GBot (Just gen) Flexible
       in let setTag = \tag -> setNode root (Node tag (Just gen) Flexible)
           in let recursiveVariable name shared export = do
                    equality root shared
                    -- The export does not exist until this group has finished solving.
                    return (FVariable name (Just (Edge export root)))
                  variable ref =
                    readBinding
                      (lookupTerm env ref)
                      ( case ref of
                          LocalRef b -> failGenerate ("unbound variable: " ++ binderSpelling b)
                          LexicalRef x -> case P.lookupPrimitive x of
                            Just primitive -> buildCoreUnderIn freshRoot scopeRoot datatypes typeScope env gen root (CPrimitive primitive)
                            Nothing -> failGenerate ("unbound variable: " ++ x)
                          DeclRef _ hint -> failGenerate ("unbound variable: " ++ hint)
                      )
                  readBinding binding missing = case binding of
                    Nothing -> missing
                    Just (Mono name identity) ->
                      do
                        equality root identity
                        return (FVariable name Nothing)
                    Just (Poly name source) ->
                      do
                        e <- edge source root
                        return (FVariable name (Just e))
                    Just (DeclaredPoly name source declared) ->
                      do
                        e <- edge source root
                        return (FDeclaredVariable name declared e)
                    Just (RecursiveMono name shared export) -> recursiveVariable name shared export
                    Just (RecursiveDictionaryMono name shared export _) -> recursiveVariable name shared export
                  lambda ref = lambdaWith (termRefName ref) (bindTerm env ref) (withHiddenFrozen ref scopeRoot) (withBoundRef ref)
                  lambdaWith hint extend bodyRoot within body =
                    do
                      name <- freshName hint
                      domain <- bottom
                      result <- bottom
                      setTag (GArr domain result)
                      body' <- within (buildUnderIn bodyRoot datatypes typeScope gen (extend (Mono name domain)) body)
                      e <- edge (generalization body') result
                      return (FLambda name domain body' e)
                  binding isLocal ref = bindingWith isLocal (termRefName ref) (bindTerm env ref) (withHiddenFrozen ref scopeRoot) (withBoundRef ref)
                  bindingWith isLocal hint extend bodyRoot within a b =
                    do
                      name <- freshName hint
                      a' <-
                        if isLocal
                          then
                            generalizeCore a
                              (Just gen)
                              ( \aGen aRoot ->
                                  buildCoreUnderIn True (withLocalRoot aGen scopeRoot) datatypes typeScope env aGen aRoot a
                              )
                          else child env a
                      b' <- within (buildUnderIn bodyRoot datatypes typeScope gen (extend (Poly name (generalization a'))) b)
                      e <- edge (generalization b') root
                      return (FBinding name a' b' e)
                  application a b = do
                    a' <- child env a
                    b' <- child env b
                    domain <- bottom
                    arrow <- newNode (GArr domain root) (Just gen) Flexible
                    ea <- edge (generalization a') arrow
                    eb <- edge (generalization b') domain
                    return (FApply a' b' ea eb)
                  -- These operands cannot flush the graph or issue a pattern projection.
                  -- Bound the lookahead so nested calls take linear time to classify.
                  simpleOperand depth operand = case operand of
                    CLocalUse _ -> True
                    CVar _ -> True
                    CGlobal _ _ -> True
                    CPrimitive _ -> True
                    CConstructor _ -> True
                    CInt _ -> True
                    CString _ -> True
                    CBool _ -> True
                    CDouble _ -> True
                    CApplyDictionaries _ _ -> True
                    CApp f x -> depth > 0 && simpleOperand (depth - 1) f && simpleOperand (depth - 1) x
                    _ -> False
                  -- An ordinary Poly binding already has its generalization. At a known
                  -- arrow head, instantiate it once at this use's own fresh unary arrow.
                  -- A later argument still instantiates the resulting expression normally.
                  variableApplication binding operand ordinary =
                    fileApplication
                      ( case binding of
                          Just (Poly name source) ->
                            if not (simpleOperand 3 operand)
                              then ordinary
                              else do
                                graph <- getGraph
                                case G.tag (G.nodeAt graph (G.genRoot graph source)) of
                                  GArr _ _ -> do
                                    domain <- bottom
                                    arrow <- newNode (GArr domain root) (Just gen) Flexible
                                    use <- edge source arrow
                                    argument <- child env operand
                                    proof <- edge (generalization argument) domain
                                    return (FApplySpine (SpineVariable name use) [(argument, proof)])
                                  _ -> ordinary
                          _ -> ordinary
                      )
                      ordinary
                  spineApplication fnExpr lastArg fallback =
                    let collect remN e count acc =
                          if remN <= 0
                            then Nothing
                            else case e of
                              CApp inner arg -> collect (remN - 1) inner (count + 1) (arg : acc)
                              _ -> Just (e, count, acc)
                        emitOperands args domains =
                          mapM
                            ( \(arg, dom) -> do
                                argument <- child env arg
                                proof <- edge (generalization argument) dom
                                return (argument, proof)
                            )
                            (zip args domains)
                        polySpine ref k args = case lookupFrozenSource ref (wantedRootFrozen scopeRoot) of
                          Nothing -> fallback
                          Just (name, source) -> case lookupTerm env ref of
                            Just (Poly _ _) ->
                              if not (flushFreeOperands datatypes env 64 args)
                                then fallback
                                else do
                                  graph <- getGraph
                                  if not (flatArrowSpine graph source k)
                                    then fallback
                                    else do
                                      domains <- mapM (\_ -> bottom) args
                                      arrow <- foldM (\res dom -> newNode (GArr dom res) (Just gen) Flexible) root (reverse domains)
                                      use <- edge source arrow
                                      operands <- emitOperands args domains
                                      return (FApplySpine (SpineVariable name use) operands)
                            _ -> fallback
                        constructorSpine constructor k args =
                          case D.lookupConstructor datatypes constructor of
                            Left _ -> fallback
                            Right (d, ctor) ->
                              if k
                                > length (D.constructorFields ctor)
                                || not (constructorFieldsValid d ctor)
                                || not (flushFreeOperands datatypes env 64 args)
                                then fallback
                                else do
                                  identities <-
                                    mapM
                                      (\parameter -> newNode (G.bottomTag (snd parameter)) (Just gen) Flexible)
                                      (D.datatypeBinders d)
                                  let variables = M.fromList compareString (zip (D.datatypeParameters d) identities)
                                  let result = SCon (D.datatypeName d) (map STVar (D.datatypeParameters d))
                                  fields <- liftResult (mapM sourceField (D.constructorFields ctor))
                                  let (supplied, remaining) = splitAt k fields
                                  domains <-
                                    mapM
                                      ( \field -> do
                                          dom <- embed datatypes variables field
                                          attachUnscoped gen variables dom
                                          return dom
                                      )
                                      supplied
                                  resNode <- embed datatypes variables (foldr SArrow result remaining)
                                  attach gen Rigid resNode
                                  equality root resNode
                                  operands <- emitOperands args domains
                                  return (FApplySpine (SpineConstructor constructor identities) operands)
                     in case collect 64 fnExpr 1 [lastArg] of
                          Nothing -> fallback
                          Just (headExpr, k, args) -> case headExpr of
                            CLocalUse binder -> polySpine (LocalRef binder) k args
                            CVar name -> polySpine (LexicalRef name) k args
                            CGlobal i hint -> polySpine (DeclRef i hint) k args
                            CConstructor constructor -> constructorSpine constructor k args
                            _ -> fallback
                  verifiedCall source ref count alreadyGround =
                    WithCandidates
                      ( \incremental solveGraph memo cache state ->
                          runWithSolver
                            incremental
                            solveGraph
                            memo
                            cache
                            ( case (memo, ref) of
                                (BatchedEnvironments _, DeclRef _ _) -> do
                                  graph <- getGraph
                                  case repeatedDictionaryCall graph source count alreadyGround of
                                    Just (dictionary, argument, tail) -> do
                                      wanted <- embed datatypes M.empty (SCon dictionary [SCon argument []])
                                      attach gen Rigid wanted
                                      result <- embed datatypes M.empty tail
                                      attach gen Flexible result
                                      equality root result
                                      return (Just (wanted, Edge source (G.genRoot graph source)))
                                    _ -> return Nothing
                                _ -> return Nothing
                            )
                            state
                      )
                  primitiveApplication primitive types operands =
                    let ordinary expression target = do
                          argument <- child env expression
                          proof <- edge (generalization argument) target
                          return (PrimitiveUse argument proof)
                        result arity p =
                          let fixed n ty = case (n, ty) of
                                (0, Applied name []) -> Just name
                                (count, Function (Applied _ []) tail) -> if count > 0 then fixed (count - 1) tail else Nothing
                                _ -> Nothing
                           in case P.primitiveSignature p of ([], ty) -> fixed arity ty; _ -> Nothing
                        targetResult expression = case expression of
                          CApp (CPrimitive p) _ -> result 1 p
                          CApp (CApp (CPrimitive p) _) _ -> result 2 p
                          CApp (CApp (CApp (CPrimitive p) _) _) _ -> result 3 p
                          _ -> Nothing
                        operand (expression, target) = case env of
                          ClosedPrimitiveScope _ -> case targetResult expression of
                            Just output -> do
                              graph <- getGraph
                              case G.nodeAt graph target of
                                Node (GCon required []) (Just owner) Flexible ->
                                  if owner == gen && G.resolve graph target == target && eqString output required
                                    then
                                      fmap ClosedPrimitiveForm (buildCoreUnderIn False scopeRoot datatypes typeScope env gen target expression)
                                    else ordinary expression target
                                _ -> ordinary expression target
                            _ -> ordinary expression target
                          _ -> ordinary expression target
                     in do
                          arguments <- mapM operand operands
                          return (FApplyPrimitive primitive types arguments)
                  -- A complete primitive call with closed nominal operands and result
                  -- has no intermediate scheme to instantiate. Keep one proof for each
                  -- operand, with types taken from the primitive's declared signature.
                  convertedPrimitive primitive operand ordinary = case operand of
                    CApp (CApp converter (CVar dictionary)) (CApp (CPrimitive PTextToChars) (CString text)) ->
                      case (P.primitiveSignature primitive, caseCoreRef converter, lookupTerm env (LexicalRef dictionary)) of
                        (([], Function (Applied input []) (Applied output [])), Just ref, Just (Mono _ supplied)) ->
                          fileApplication
                            ( do
                                graph <- getGraph
                                case checkedStringConverterName env graph ref of
                                  Just (name, constructor) -> do
                                    -- The selector has precisely forall a. D a -> [Char] -> a.
                                    -- This saturated primitive fixes a. The actual dictionary
                                    -- retains its own ordinary instantiation at D a.
                                    setTag (GCon output [])
                                    let closed = case G.nodeAt graph supplied of
                                          Node (GTyApp h a) _ Rigid -> case (G.nodeAt graph h, G.nodeAt graph a) of
                                            (Node (GTyCon c (KArrow Star Star)) (Just p) Rigid, Node (GCon t []) (Just q) Rigid) ->
                                              p == supplied && q == supplied && eqString c constructor && eqString t input
                                            _ -> False
                                          _ -> False
                                    expected <-
                                      if closed
                                        then return supplied
                                        else do
                                          known <- embed datatypes M.empty (SCon constructor [SCon input []])
                                          attach gen Flexible known
                                          return known
                                    value <- child env (CVar dictionary)
                                    use <- edge (generalization value) expected
                                    return (FPrimitiveStringConversion primitive name (XCon input []) value use text)
                                  Nothing -> ordinary
                            )
                            ordinary
                        _ -> ordinary
                    _ -> ordinary
                  closedPrimitive primitive operands ordinary =
                    fileApplication
                      ( let nominal field = case field of
                              Applied _ fields -> all nominal fields
                              _ -> False
                            signature remaining field = case (remaining, field) of
                              (expression : rest, Function domain range) ->
                                if nominal domain
                                  then
                                    mapOptional
                                      ( \(arguments, result) ->
                                          ((expression, domain) : arguments, result)
                                      )
                                      (signature rest range)
                                  else Nothing
                              ([], result) -> if nominal result then Just ([], result) else Nothing
                              _ -> Nothing
                            owned field = do
                              source <- liftResult (sourceField field)
                              identity <- embed datatypes M.empty source
                              attach gen Flexible identity
                              return identity
                         in case P.primitiveSignature primitive of
                              ([], fields) -> case signature operands fields of
                                Just (arguments, result) ->
                                  let normal = do
                                        targets <-
                                          mapM
                                            ( \(term, field) -> do
                                                identity <- owned field
                                                return (term, identity)
                                            )
                                            arguments
                                        resultType <- owned result
                                        equality root resultType
                                        primitiveApplication primitive [] targets
                                   in case (env, result) of
                                        (ClosedPrimitiveScope _, Applied output []) -> do
                                          -- These primitives have a concrete result. Repeated operands of
                                          -- that same nominal type keep separate use proofs against it.
                                          setTag (GCon output [])
                                          targets <-
                                            mapM
                                              ( \(term, field) -> do
                                                  identity <- case field of
                                                    Applied input [] -> if eqString input output then return root else owned field
                                                    _ -> owned field
                                                  return (term, identity)
                                              )
                                              arguments
                                          primitiveApplication primitive [] targets
                                        _ -> normal
                                Nothing -> ordinary
                              _ -> ordinary
                      )
                      ordinary
                  -- Each site instantiates a shared lexical function at its own argument
                  -- type. A standard argument edge retains the original dictionary's
                  -- independent subsumption proof, including inside a polymorphic scope.
                  stringCalls subject function convert rows fallback = do
                    operator <- freshName "stringLiteralBranch"
                    let dict = "$mlf.case.dictionary"
                        str = "$mlf.case.text"
                        body =
                          CApp
                            (caseRefTerm function)
                            (CApp (CApp (caseRefTerm convert) (CVar dict)) (CApp (CPrimitive PTextToChars) (CVar str)))
                        worker = CLam dict (CLam str body)
                    worker' <- child env worker
                    value <- child env (caseRefTerm subject)
                    integer <- newNode (GCon "Int" []) (Just gen) Flexible
                    valueProof <- edge (generalization value) integer
                    string <- newNode (GCon "String" []) (Just gen) Flexible
                    target <- newNode (GArr string root) (Just gen) Flexible
                    arms <-
                      mapM
                        ( \(key, dictionary, text) -> do
                            domain <- bottom
                            arrow <- newNode (GArr domain target) (Just gen) Flexible
                            proof <- edge (generalization worker') arrow
                            argument <- child env (CVar dictionary)
                            operand <- edge (generalization argument) domain
                            return (StringCallArm key text argument operand proof)
                        )
                        rows
                    remaining <- child env fallback
                    rest <- edge (generalization remaining) root
                    return (FIntStringCalls operator worker' value valueProof root arms remaining rest)
                  explicit refs = liftResult (mapEither FEvidence (traverseEither (evidenceBindingIn (wantedRootImported scopeRoot) env) refs))
                  scoped environment =
                    fmap FScopedEvidence (resolveCandidateEnvironmentIn (wantedRootImported scopeRoot) env gen environment)
                  wanted owner dictionary evidence = do
                    resolved <- evidence
                    if quantifiedDictionary dictionary
                      then do
                        hole <- newNode GBot (Just owner) Flexible
                        equality root hole
                        return resolved
                      else do
                        declaration <- liftResult (D.lookupDatatype datatypes dictionary)
                        parameters <-
                          mapM
                            (\parameter -> newNode (G.bottomTag (snd parameter)) (Just owner) Flexible)
                            (D.datatypeBinders declaration)
                        let ps = M.fromList compareString (zip (D.datatypeParameters declaration) parameters)
                        embedded <-
                          embed datatypes ps (SCon dictionary (map STVar (D.datatypeParameters declaration)))
                        attach gen Flexible embedded
                        equality root embedded
                        return resolved
               in case core of
                    CLocalLambda binder body -> lambdaWith (binderSpelling binder) (\value -> bindLocal binder value env) (withHiddenFrozen (LocalRef binder) scopeRoot) (\work -> work) body
                    CLocalLet binder a b -> bindingWith True (binderSpelling binder) (\value -> bindLocal binder value env) (withHiddenFrozen (LocalRef binder) scopeRoot) (\work -> work) a b
                    CLocalUse binder -> readBinding (lookupLocal binder env) (failGenerate ("unbound variable: " ++ binderSpelling binder))
                    CVar x -> variable (LexicalRef x)
                    CGivenScope names body -> do
                      givens <- liftResult (traverseEither (\name -> evidenceBinding env (GivenEvidence, LexicalRef name)) names)
                      enclosed <- buildCoreUnderIn freshRoot scopeRoot datatypes typeScope env gen root body
                      return (FWithGivens givens enclosed)
                    CGlobal i hint -> variable (DeclRef i hint)
                    CLam x body -> lambda (LexicalRef x) body
                    CBindDictionaries names body -> buildDictionaryPrefixIn Nothing scopeRoot datatypes typeScope env gen root names body
                    CDeclScope ids enclosed -> case (ids, enclosed) of
                      ([i], CLam x body) -> lambda (DeclRef i x) body
                      ([i], CLet x a b) -> binding False (DeclRef i x) a b
                      (slots, CRec defs body) ->
                        if length slots == length defs
                          then
                            withDeclarationScope
                              ( buildRecursiveUnderIn
                                  scopeRoot
                                  datatypes
                                  typeScope
                                  env
                                  gen
                                  root
                                  (zipWith (\i (n, mode, rhs) -> (DeclRef i (termRefName n), mode, rhs)) slots defs)
                                  body
                              )
                          else failGenerate "recursive declaration slot inventory mismatch"
                      _ -> failGenerate "declaration scope requires a matching top-level binder"
                    CApp a b ->
                      let ordinary = application a b
                       in case a of
                            -- A saturated conditional constrains both branches to its result.
                            -- The operands still get individual instantiation proofs.
                            CApp (CApp (CPrimitive PIfThenElse) condition) yes ->
                              let simple = do
                                    boolean <- newNode (GCon "Bool" []) (Just gen) Flexible
                                    primitiveApplication PIfThenElse [root] [(condition, boolean), (yes, root), (b, root)]
                                  safeName ref = case ref of
                                    LexicalRef n -> not (eqString n "$mlf.case.dictionary" || eqString n "$mlf.case.text")
                                    _ -> True
                                  candidate = case (integerTest condition, stringArm yes) of
                                    (Just header@(subject, _), Just shape@(function, convert, _, _)) ->
                                      if not (safeName function && safeName convert)
                                        then simple
                                        else do
                                          graph <- getGraph
                                          -- Reject an unsupported converter before inspecting the suffix.
                                          if not (caseConverter env graph convert)
                                            then simple
                                            else case stringCallRun env header shape b of
                                              Just (arms, fallback) -> stringCalls subject function convert arms fallback
                                              Nothing -> simple
                                    _ -> simple
                               in fileApplication candidate ordinary
                            -- Integer patterns lower to this primitive. Constrain the operands
                            -- directly to Int and record the primitive's known Bool result.
                            CApp (CPrimitive PEqInt) left ->
                              fileApplication
                                ( do
                                    setTag (GCon "Bool" [])
                                    integer <- newNode (GCon "Int" []) (Just gen) Flexible
                                    primitiveApplication PEqInt [] [(left, integer), (b, integer)]
                                )
                                ordinary
                            CPrimitive primitive -> convertedPrimitive primitive b (closedPrimitive primitive [b] ordinary)
                            CApp (CPrimitive primitive) x -> closedPrimitive primitive [x, b] ordinary
                            CApp (CApp (CPrimitive primitive) x) y -> closedPrimitive primitive [x, y, b] ordinary
                            _ ->
                              let legacy = case a of
                                    CLocalUse binder -> variableApplication (lookupLocal binder env) b ordinary
                                    CVar name -> variableApplication (lookupTerm env (LexicalRef name)) b ordinary
                                    CGlobal i hint -> variableApplication (lookupTerm env (DeclRef i hint)) b ordinary
                                    _ -> ordinary
                               in if not freshRoot
                                    then legacy
                                    else incrementalFileApplication (spineApplication a b legacy) legacy
                    CApplyScopedDictionaries function arguments ->
                      let ordinary =
                            buildCoreUnderIn
                              freshRoot
                              scopeRoot
                              datatypes
                              typeScope
                              env
                              gen
                              root
                              (ordinaryScopedDictionaries (caseRefTerm function) arguments)
                          -- The whole source scheme was checked by groundDictionaryDomains.
                          -- Adjacent wants for the same fully ground nominal argument in the
                          -- same lexical frame and immutable module scope have the same proof.
                          -- Distinct application positions keep separate instantiation edges.
                          atom graph n = case G.tag (G.nodeAt graph n) of
                            GTyApp h a -> case (G.tag (G.nodeAt graph h), G.tag (G.nodeAt graph a)) of
                              (GTyCon c (KArrow Star Star), GCon t []) -> Just (c, t)
                              _ -> Nothing
                            _ -> Nothing
                          values graph n remaining previous = case remaining of
                            [] -> return []
                            ((dictionary, candidates@(CandidateEnvironment owner _)), domain) : tail ->
                              case G.tag (G.nodeAt graph n) of
                                GArr arg rest -> do
                                  let key = atom graph arg
                                      fresh = child env (CWantedScope dictionary candidates)
                                  value <- case (key, previous) of
                                    (Just (c, t), Just (pc, pt, po, old)) ->
                                      if not (sameScopeOwner owner po) || not (eqString c pc && eqString t pt)
                                        then fresh
                                        else do
                                          resolved <- resolveCandidateEnvironmentIn (wantedRootImported scopeRoot) env gen candidates
                                          case (old, resolved) of
                                            (Typed _ (FScopedEvidence (ResolvedCandidateEnvironment previous _)), ResolvedCandidateEnvironment actual _) ->
                                              if previous == actual then return old else fresh
                                            _ -> fresh
                                    _ -> fresh
                                  use <- edge (generalization value) domain
                                  let next = mapOptional (\(c, t) -> (c, t, owner, value)) key
                                  more <- values graph rest tail next
                                  return ((value, use) : more)
                                _ -> failGenerate "checked dictionary arrow inventory mismatch"
                       in fileApplication
                            ( case lookupTerm env function of
                                Just (Poly name source) -> do
                                  graph <- getGraph
                                  if not (groundDictionaryDomains graph source arguments)
                                    then ordinary
                                    else do
                                      -- Each wanted keeps its lexical environment, source order and
                                      -- independent instantiation edge, as in the ordinary application.
                                      known <- verifiedCall source function arguments True
                                      (proof, domains) <- case known of
                                        Just (target, use) -> return (use, map (\_ -> target) arguments)
                                        Nothing -> do
                                          pending <- mapM (\_ -> bottom) arguments
                                          arrow <-
                                            foldM
                                              (\result domain -> newNode (GArr domain result) (Just gen) Flexible)
                                              root
                                              (reverse pending)
                                          use <- edge source arrow
                                          return (use, pending)
                                      operands <-
                                        WithCandidates
                                          ( \incremental solveGraph memo cache state ->
                                              runWithSolver
                                                incremental
                                                solveGraph
                                                memo
                                                cache
                                                ( case memo of
                                                    BatchedEnvironments _ -> values graph (G.genRoot graph source) (zip arguments domains) Nothing
                                                    _ ->
                                                      mapM
                                                        ( \((dictionary, candidates), domain) -> do
                                                            value <- child env (CWantedScope dictionary candidates)
                                                            use <- edge (generalization value) domain
                                                            return (value, use)
                                                        )
                                                        (zip arguments domains)
                                                )
                                                state
                                          )
                                      return (FApplySpine (SpineVariable name proof) operands)
                                _ -> ordinary
                            )
                            ordinary
                    CApplyDictionaries function arguments ->
                      let callee = caseRefTerm function
                          dictionary name = case lookupTerm env (LexicalRef name) of
                            Just (Mono resolved domain) -> Right (resolved, domain)
                            _ -> Left ()
                          prefixType parameters =
                            foldM
                              (\result (_, domain) -> newNode (GArr domain result) (Just gen) Flexible)
                              root
                              (reverse parameters)
                          ordinary =
                            buildCoreUnderIn
                              freshRoot
                              scopeRoot
                              datatypes
                              typeScope
                              env
                              gen
                              root
                              (foldl CApp callee (map CVar arguments))
                       in case (lookupTerm env function, traverseEither dictionary arguments) of
                            (Just (Poly name source), Right parameters) -> do
                              -- The callee's binding already owns its scheme. Instantiate it
                              -- at the complete arrow using the caller's monomorphic domains.
                              known <- verifiedCall source function parameters False
                              proof <- case known of
                                Just (target, use) -> do
                                  mapM (\(_, actual) -> equality target actual) parameters
                                  return use
                                Nothing -> do
                                  arrow <- prefixType parameters
                                  use <- edge source arrow
                                  return use
                              return (FApplyDictionaries name proof (map fst parameters))
                            (Just (RecursiveDictionaryMono name shared export arity), Right parameters) ->
                              if arity /= length parameters
                                then ordinary
                                else
                                  fileApplication
                                    ( do
                                        -- The compiler's complete dictionary prefix is monomorphic
                                        -- inside this group. Equate it once and retain the export edge
                                        -- only for elaborating the eventually checked recursive call.
                                        arrow <- prefixType parameters
                                        equality shared arrow
                                        return (FApplyDictionaries name (Edge export arrow) (map fst parameters))
                                    )
                                    ordinary
                            _ -> ordinary
                    CLet x a b -> binding True (LexicalRef x) a b
                    CRec defs body -> buildRecursiveUnderIn scopeRoot datatypes typeScope env gen root defs body
                    CWanted dictionary candidates ->
                      wanted
                        (wantedRootOuter scopeRoot)
                        dictionary
                        (explicit (map (\(role, n) -> (role, LexicalRef n)) candidates))
                    CWantedRefs dictionary candidates -> wanted (wantedRootOuter scopeRoot) dictionary (explicit candidates)
                    CWantedScope dictionary environment ->
                      wanted
                        (wantedRootGen scopeRoot)
                        dictionary
                        (scoped environment)
                    CChecked signature expression -> do
                      embedded <- embed datatypes typeScope signature
                      witness <- quantifiedWitness explicit scoped signature expression
                      case witness of
                        Just resolved -> do
                          attach gen Rigid embedded
                          equality root embedded
                          return resolved
                        Nothing -> do
                          attach gen Flexible embedded
                          equality root embedded
                          let leading = leadingVariables signature
                          let variables = fst leading
                          let expected = snd leading
                          skolems <-
                            mapM
                              ( \variable ->
                                  case variable of
                                    (a, k) ->
                                      do
                                        identity <- newNode (G.bottomTag k) (Just gen) Rigid
                                        setNode identity (Node (GSkolem identity k) (Just gen) Rigid)
                                        return (a, identity, k)
                              )
                              variables
                          let local =
                                M.union
                                  compareString
                                  ( M.fromList
                                      compareString
                                      ( map
                                          ( \skolem ->
                                              case skolem of
                                                (a, identity, _) -> (a, identity)
                                          )
                                          skolems
                                      )
                                  )
                                  typeScope
                          target <- embed datatypes local expected
                          attach gen Rigid target
                          checked <-
                            buildUnderIn
                              (withCheckedRoot scopeRoot)
                              datatypes
                              local
                              gen
                              env
                              (desugar (SAnn (directed expected expression) (SAnnotation [] expected)))
                          e <- edge (generalization checked) target
                          return
                            ( FChecked
                                ( map
                                    ( \skolem ->
                                        case skolem of
                                          (_, identity, k) -> (XTyVar identity, k)
                                    )
                                    skolems
                                )
                                checked
                                e
                            )
                    CCoerce (SAnnotation existentials ty) ->
                      do
                        existentialBindings <-
                          mapM
                            ( \x ->
                                do
                                  identity <- newNode GBot (Just gen) Flexible
                                  return (x, identity)
                            )
                            existentials
                        let scope = M.union compareString (M.fromList compareString existentialBindings) typeScope
                        domain <- embed datatypes scope ty
                        result <- embed datatypes scope ty
                        attach root Rigid domain
                        attach root Flexible result
                        setTag (GArr domain result)
                        name <- freshName "coerce"
                        return (FCoercion name domain result)
                    CInt n ->
                      do
                        setTag (GCon "Int" [])
                        return (FIntegerLiteral n)
                    CDouble n ->
                      do
                        setTag (GCon "Double" [])
                        return (FDoubleLiteral n)
                    CBool b ->
                      do
                        setTag (GCon "Bool" [])
                        return (FBooleanLiteral b)
                    CString text ->
                      do
                        setTag (GCon "String" [])
                        return (FStringLiteral text)
                    CPrimitive primitive ->
                      do
                        let signature = P.primitiveSignature primitive
                        let parameters = fst signature
                        identities <-
                          mapM
                            (\parameter -> newNode (G.bottomTag (snd parameter)) (Just gen) Flexible)
                            parameters
                        ty <- liftResult (sourceField (snd signature))
                        embedded <-
                          embed datatypes (M.fromList compareString (zip (map fst parameters) identities)) ty
                        attach gen Flexible embedded
                        equality root embedded
                        return (FPrimitive primitive identities)
                    CConstructor constructor ->
                      do
                        declaration <- liftResult (D.lookupConstructor datatypes constructor)
                        let d = fst declaration
                        let ctor = snd declaration
                        identities <-
                          mapM
                            (\parameter -> newNode (G.bottomTag (snd parameter)) (Just gen) Flexible)
                            (D.datatypeBinders d)
                        let variables = M.fromList compareString (zip (D.datatypeParameters d) identities)
                        let result = SCon (D.datatypeName d) (map STVar (D.datatypeParameters d))
                        fields <- liftResult (mapM sourceField (D.constructorFields ctor))
                        embedded <- embed datatypes variables (foldr SArrow result fields)
                        attach gen Flexible embedded
                        equality root embedded
                        return (FConstructor constructor identities)
                    CCase scrutinee alternatives ->
                      do
                        owner <-
                          liftResult
                            ( D.checkAlternatives
                                datatypes
                                (map (\alternative -> patternShape (fst alternative)) alternatives)
                            )
                        domain <- bottom
                        parameters <-
                          case owner of
                            Nothing -> return M.empty
                            Just d ->
                              do
                                identities <-
                                  mapM
                                    (\parameter -> newNode (G.bottomTag (snd parameter)) (Just gen) Flexible)
                                    (D.datatypeBinders d)
                                let ps = M.fromList compareString (zip (D.datatypeParameters d) identities)
                                embedded <-
                                  embed
                                    datatypes
                                    ps
                                    (SCon (D.datatypeName d) (map STVar (D.datatypeParameters d)))
                                attach gen Flexible embedded
                                equality domain embedded
                                return ps
                        a <- child env scrutinee
                        ea <- edge (generalization a) domain
                        -- An unsigned recursive group can flush while generating the first
                        -- branch. Allocate and seal EVERY alternative before any body work.
                        prepared <- mapM (prepareBranch datatypes gen domain parameters) alternatives
                        let projections = concatMap preparedProjections prepared
                        unless (null projections) (projectCase projections)
                        branches <- mapM (buildPreparedBranchUnderIn scopeRoot datatypes typeScope env gen root) prepared
                        return (FMatch a ea branches)

checkedRecursive (_, mode, _) = case mode of CheckRecursive _ -> True; InferRecursive -> False

recursiveRefs core =
  let hide bound = filter (\ref -> not (any (\b -> compareTermRef ref b == 0) bound))
      recursive refs defs body =
        hide
          refs
          ( append
              (recursiveRefs body)
              (concatMap (\(_, _, rhs) -> recursiveRefs rhs) defs)
          )
   in case core of
        CLocalLet binder rhs body -> append (recursiveRefs rhs) (hide [LocalRef binder] (recursiveRefs body))
        CLocalLambda binder body -> hide [LocalRef binder] (recursiveRefs body)
        CLocalUse binder -> [LocalRef binder]
        CVar n -> [LexicalRef n]
        CGlobal i n -> [DeclRef i n]
        CLam n body -> hide [LexicalRef n] (recursiveRefs body)
        CBindDictionaries ns body -> hide (map LexicalRef ns) (recursiveRefs body)
        CApp a b -> append (recursiveRefs a) (recursiveRefs b)
        CApplyDictionaries function arguments -> function : map LexicalRef arguments
        CApplyScopedDictionaries function arguments -> function : concatMap (\(_, CandidateEnvironment _ refs) -> map snd refs) arguments
        CLet n a b -> append (recursiveRefs a) (hide [LexicalRef n] (recursiveRefs b))
        CCase a branches ->
          append
            (recursiveRefs a)
            ( concatMap
                ( \(pat, b) ->
                    hide (Desugar.patternTermRefs pat) (recursiveRefs b)
                )
                branches
            )
        CRec defs b -> recursive (map (\(ref, _, _) -> ref) defs) defs b
        CDeclScope ids enclosed -> case (ids, enclosed) of
          ([i], CLam n b) -> hide [DeclRef i n] (recursiveRefs b)
          ([i], CLet n a b) -> append (recursiveRefs a) (hide [DeclRef i n] (recursiveRefs b))
          (slots, CRec defs b) -> recursive (zipWith (\i (n, _, _) -> DeclRef i (termRefName n)) slots defs) defs b
          _ -> []
        CWanted _ candidates -> map (compose LexicalRef snd) candidates
        CWantedRefs _ candidates -> map snd candidates
        CWantedScope _ (CandidateEnvironment _ refs) -> map snd refs
        CGivenScope names body -> append (map LexicalRef names) (recursiveRefs body)
        CChecked _ expression -> recursiveRefs (desugar expression)
        _ -> []

recursiveGroups = Dependency.recursiveMemberGroups recursiveRefs

-- The spine is only a multi-root reachability anchor. It has no fresh leaf,
-- and none of these arrows is used by an instance/equality constraint.
recursiveAnchor :: Int -> [Int] -> Generate Int
recursiveAnchor group roots =
  case roots of
    [] -> failGenerate "empty recursive inference component"
    [root] -> newNode (GArr root root) (Just group) Flexible
    [first, second] -> newNode (GArr first second) (Just group) Flexible
    first : rest ->
      do
        tail <- recursiveAnchor group rest
        newNode (GArr first tail) (Just group) Flexible

buildRecursive ::
  DataEnv ->
  Map String Int ->
  BindingEnv ->
  Int ->
  Int ->
  [(TermRef, RecursiveMode, Core)] ->
  Core ->
  Generate Form
buildRecursive datatypes typeScope env gen root definitions body =
  withBindingRoot
    gen
    (\scopeRoot -> buildRecursiveUnder scopeRoot datatypes typeScope env gen root definitions body)

buildRecursiveUnder root = buildRecursiveUnderIn (WantedRoot root root False M.empty emptyFrozenSources)

buildRecursiveUnderIn scopeRoot datatypes typeScope env gen root definitions body =
  do
    let signed = filter checkedRecursive definitions
    declarations <-
      mapM
        ( \(ref, mode, rhs) -> do
            (_, name, source, target) <- declareRecursive datatypes gen (termRefName ref, mode, rhs)
            return (ref, name, source, target)
        )
        signed
    let signedScope =
          bindTerms env (map (\(ref, name, source, _) -> (ref, Poly name source)) declarations)
    let signedRoot = withHiddenFrozens (map (\(ref, _, _, _) -> ref) declarations) scopeRoot
    let unsigned = filter (\definition -> not (checkedRecursive definition)) definitions
    let groups = recursiveGroups unsigned
    inferred <- inferRecursiveGroupsTracking signedRoot datatypes typeScope gen signedScope groups
    case inferred of
      (afterRoot, scope, inferredDefinitions) ->
        do
          checkedDefinitions <-
            mapM
              ( \((n, name, source, target), (_, _, rhs)) ->
                  do
                    value <- buildUnderIn afterRoot datatypes typeScope gen scope rhs
                    proof <- edge (generalization value) target
                    return (n, RecursiveDefinition name source value proof Nothing)
              )
              (zip declarations signed)
          let values = M.fromList compareTermRef (append inferredDefinitions checkedDefinitions)
          ordered <-
            mapM
              ( \(n, _, _) -> case M.lookup compareTermRef n values of
                  Nothing -> failGenerate "recursive component lost a declaration"
                  Just value -> return value
              )
              definitions
          continuation <- buildUnderIn afterRoot datatypes typeScope gen scope body
          proof <- edge (generalization continuation) root
          return (FRecursive ordered continuation proof)

-- A batch contains only declaration SCCs with no dependency between
-- members of distinct SCCs. Their pre-existing references must be closed
-- declarations. Scope and type errors use the established per-SCC order.
inferRecursiveGroups root = inferRecursiveGroupsIn (WantedRoot root root False M.empty emptyFrozenSources)

inferRecursiveGroupsIn scopeRoot datatypes typeScope parent signedScope groups = do
  (_, scope, definitions) <- inferRecursiveGroupsTracking scopeRoot datatypes typeScope parent signedScope groups
  return (scope, definitions)

inferRecursiveGroupsTracking scopeRoot datatypes typeScope parent signedScope groups =
  let plan curRoot scope group = planRecursiveGroupIn curRoot datatypes typeScope scope parent group
      -- Only a fresh declaration scope excludes caller-supplied memo entries.
      single curRoot scope group =
        let build useCatalog = buildRecursiveGroupTracking useCatalog curRoot datatypes typeScope scope parent group
         in if any (\(ref, _, _) -> isDeclarationRef ref) group
              then withDeclarationScope (build True)
              else build False
      step run (curRoot, scope, done) members = do
        (nextRoot, next, additions) <- run curRoot scope members
        return (nextRoot, next, append done additions)
      ordinary = foldM (step single) (scopeRoot, signedScope, []) groups
      -- The memo owns the parsed declaration environment. An artificial
      -- standalone Core environment keeps the original staging.
      candidate = foldM (step runBatch) (scopeRoot, signedScope, []) (independentRecursiveBatches groups)
      runBatch curRoot scope batch =
        let sequential = foldM (step single) (curRoot, scope, []) batch
            together = do
              -- closedRecursiveBatchIn admits only declaration groups.
              pending <- mapM (\group -> withDeclarationScope (plan curRoot scope group)) batch
              flushGenerationFor True pending
              (nextScope, results, exportEntries) <- finishRecursiveGroupsWithExports G.materializeSolvedExportBatch scope parent pending
              return (withFrozenSources exportEntries curRoot, nextScope, results)
         in case batch of
              _ : _ : _ ->
                WithCandidates
                  ( \incremental solveGraph memo cache state -> case state of
                      Generation graph [] [] ->
                        if not (closedRecursiveBatchIn (wantedRootImported curRoot) graph scope batch)
                          then runWithSolver incremental solveGraph memo cache sequential state
                          else runWithSolver incremental solveGraph memo cache together state
                      _ -> runWithSolver incremental solveGraph memo cache sequential state
                  )
              _ -> sequential
   in WithCandidates
        ( \incremental solveGraph memo cache state -> case memo of
            BatchedEnvironments _ -> runWithSolver incremental solveGraph memo cache candidate state
            _ -> runWithSolver incremental solveGraph memo cache ordinary state
        )

recursiveDeclarations group =
  IS.fromList
    ( mapMaybe
        ( \(ref, _, _) -> case ref of
            DeclRef i _ -> Just (V.toInt i)
            _ -> Nothing
        )
        group
    )

recursiveMentioned group = concatMap (\(_, _, rhs) -> recursiveRefs rhs) group

recursiveDeclarationReads group =
  IS.fromList
    ( mapMaybe
        ( \ref -> case ref of
            DeclRef i _ -> Just (V.toInt i)
            _ -> Nothing
        )
        (recursiveMentioned group)
    )

independentRecursiveBatches groups =
  let batch owners reads ordered remaining = case remaining of
        [] -> [reverse ordered]
        group : rest ->
          let next = recursiveDeclarations group
              needed = recursiveDeclarationReads group
              separate = IS.null (IS.intersection owners needed) && IS.null (IS.intersection next reads)
           in if separate
                then batch (IS.union owners next) (IS.union reads needed) (group : ordered) rest
                else reverse ordered : batch next needed [group] rest
   in case groups of
        [] -> []
        first : rest -> batch (recursiveDeclarations first) (recursiveDeclarationReads first) [first] rest

closedRecursiveBatch = closedRecursiveBatchIn M.empty

closedRecursiveBatchIn imported graph scope groups =
  let declarations = foldlStrict IS.union IS.empty (map recursiveDeclarations groups)
      refs = concatMap recursiveMentioned groups
      declared group = IS.size (recursiveDeclarations group) == length group
      external ref = case ref of
        DeclRef i _ -> IS.notMember (V.toInt i) declarations
        _ -> True
      admit sources ref = case ref of
        LocalRef _ -> Left "batch requires closed declarations"
        LexicalRef name -> case (lookupTerm scope ref, P.lookupPrimitive name) of
          (Nothing, Just _) -> Right sources
          _ -> Left "batch requires closed declarations"
        DeclRef i _ -> case lookupTerm scope ref of
          Just (Poly _ gen) -> Right (IS.insert gen sources)
          Nothing ->
            if M.member compareRefSlot i imported
              then Right sources
              else Left "batch requires closed declarations"
          _ -> Left "batch requires closed declarations"
      closed gen = case G.expansionVisitCached graph gen IM.empty (IS.empty, IM.empty) [G.genRoot graph gen] of
        (visited, scopes) -> all (\n -> IM.findWithDefault False n scopes) (IS.toList visited)
   in all declared groups
        && IS.size declarations
        == sum (map length groups)
        && ( case G.foldE admit IS.empty (filter external refs) of
               Left _ -> False
               Right sources -> all closed (IS.toList sources)
           )

hasLambdaPrefix :: Int -> Core -> Bool
hasLambdaPrefix count term =
  if count == 0
    then True
    else case term of
      CLam _ body -> hasLambdaPrefix (count - 1) body
      _ -> False

-- Each admitted parameter has a use at a closed nominal type. Every call
-- in the body is saturated, and its result is closed. Only the contiguous
-- leading parameters used exclusively as an authenticated selector's
-- dictionary operand can share a binder group. Their actual values and
-- operand order remain distinct, and ordinary user lambdas keep their
-- own generation scopes.
closedDictionaryLambdas :: Graph -> BindingEnv -> Core -> Maybe Core
closedDictionaryLambdas graph env original =
  mapOptional
    (\(names, body, _) -> CBindDictionaries names body)
    (closedDictionaryLambdasWithDomain graph env original)

closedDictionaryLambdasWithDomain graph env original =
  let nominal ty = case ty of XCon _ xs -> all nominal xs; XApply f x -> nominal f && nominal x; _ -> False
      field f = case f of
        Applied c xs -> mapOptional (XCon c) (mapM field xs)
        Function a b -> do x <- field a; y <- field b; Just (XArrow x y)
        _ -> Nothing
      checked ref = case (ref, lookupTerm env ref) of
        (DeclRef _ _, Just (Poly _ source)) ->
          let domain parent id = case G.nodeAt graph id of
                Node (GCon c []) (Just owner) Rigid -> if owner == parent then Just (XCon c []) else Nothing
                _ -> Nothing
              read parent root id = case G.nodeAt graph id of
                Node tag (Just owner) flag ->
                  if owner /= parent || not (root || G.equalFlag flag Rigid)
                    then Nothing
                    else case tag of
                      GArr a b -> do x <- domain id a; y <- read id False b; Just (XArrow x y)
                      GCon c [] -> Just (XCon c [])
                      _ -> Nothing
                _ -> Nothing
           in read source True (G.genRoot graph source)
        _ -> Nothing
      headType expr = case expr of
        CPrimitive primitive -> case P.primitiveSignature primitive of
          ([], signature) -> field signature
          _ -> Nothing
        _ -> case caseCoreRef expr of Just ref -> checked ref; _ -> Nothing
      spine expression args = case expression of
        CApp f a -> spine f (a : args)
        _ -> (expression, args)
      result ty args = case (ty, args) of
        (XArrow domain tail, _ : more) -> if nominal domain then result tail more else Nothing
        (end, []) -> if nominal end then Just end else Nothing
        _ -> Nothing
      known expr = case expr of
        CInt _ -> Just (XCon "Int" [])
        CBool _ -> Just (XCon "Bool" [])
        CString _ -> Just (XCon "String" [])
        CApp (CApp (CApp (CPrimitive PIfThenElse) _) y) n -> case known y of Just t -> Just t; _ -> known n
        _ -> case spine expr [] of (f, args) -> do t <- headType f; result t args
      converter ref =
        if not (caseConverter env graph ref)
          then Nothing
          else case lookupTerm env ref of
            Just (Poly _ source) -> case G.tag (G.nodeAt graph (G.genRoot graph source)) of
              GArr domain _ -> case G.tag (G.nodeAt graph domain) of
                GTyApp constructor _ -> case G.tag (G.nodeAt graph constructor) of GTyCon name _ -> Just name; _ -> Nothing
                _ -> Nothing
              _ -> Nothing
            _ -> Nothing
      check binders expect expr used =
        let bind evidence n ty =
              if not (M.member compareString n binders)
                then Nothing
                else case M.lookup compareString n used of
                  Nothing -> Just (M.insert compareString n (ty, evidence) used)
                  Just (previous, onlyEvidence) ->
                    if not (T.alphaEq previous ty)
                      then Nothing
                      else
                        if onlyEvidence && not evidence
                          then Just (M.insert compareString n (ty, False) used)
                          else Just used
            args signature values previous = case (signature, values) of
              (XArrow domain tail, v : rest) ->
                if not (nominal domain)
                  then Nothing
                  else do
                    now <- check binders domain v previous
                    args tail rest now
              (end, []) -> if nominal end && T.alphaEq expect end then Just previous else Nothing
              _ -> Nothing
            application = case spine expr [] of (f, values) -> do ty <- headType f; args ty values used
            literal typ = if T.alphaEq expect (XCon typ []) then Just used else Nothing
         in case expr of
              CVar n -> bind False n expect
              CInt _ -> literal "Int"
              CBool _ -> literal "Bool"
              CString _ -> literal "String"
              CApp (CApp (CApp (CPrimitive PIfThenElse) condition) yes) no -> do
                a <- check binders (XCon "Bool" []) condition used
                b <- check binders expect yes a
                check binders expect no b
              CApp (CApp callee (CVar d)) (CApp (CPrimitive PTextToChars) (CString _)) -> case caseCoreRef callee of
                Just ref -> case converter ref of Just c -> bind True d (XCon c [expect]); Nothing -> application
                _ -> application
              CApp _ _ -> application
              _ -> Nothing
      lambdas expression names = case expression of
        CLam name body -> lambdas body (name : names)
        _ -> (reverse names, expression)
   in case original of
        CLam _ (CLam _ _) -> case lambdas original [] of
          (names, body) -> do
            let binders = M.fromList compareString (map (\n -> (n, ())) names)
            if M.size binders /= length names
              then Nothing
              else do
                end <- known body
                used <- check binders end body M.empty
                let isEvidence n = case M.lookup compareString n used of
                      Just (_, True) -> True
                      _ -> False
                if M.size used /= length names
                  then Nothing
                  else case span isEvidence names of
                    (leading@(first : _ : _), trailing) ->
                      let common = case M.lookup compareString first used of
                            Just (XCon constructor [XCon argument []], True) ->
                              if all
                                ( \n -> case M.lookup compareString n used of
                                    Just (XCon other [XCon actual []], True) ->
                                      eqString constructor other && eqString argument actual
                                    _ -> False
                                )
                                leading
                                then Just (constructor, argument)
                                else Nothing
                            _ -> Nothing
                       in Just (leading, foldr CLam body trailing, common)
                    _ -> Nothing
        _ -> Nothing

buildRecursiveGroup ::
  DataEnv ->
  Map String Int ->
  BindingEnv ->
  Int ->
  [(TermRef, RecursiveMode, Core)] ->
  Generate (BindingEnv, [(TermRef, RecursiveDefinition)])
buildRecursiveGroup datatypes typeScope env parent definitions =
  withBindingRoot
    parent
    (\scopeRoot -> buildRecursiveGroupUnder scopeRoot datatypes typeScope env parent definitions)

buildRecursiveGroupUnder root = buildRecursiveGroupUnderIn (WantedRoot root root False M.empty emptyFrozenSources)

buildRecursiveGroupUnderIn scopeRoot datatypes typeScope env parent definitions = do
  (_, scope, results) <- buildRecursiveGroupTracking False scopeRoot datatypes typeScope env parent definitions
  return (scope, results)

buildRecursiveGroupTracking useCatalog scopeRoot datatypes typeScope env parent definitions = do
  pending <- planRecursiveGroupIn scopeRoot datatypes typeScope env parent definitions
  flushGenerationFor useCatalog [pending]
  (scope, results, exportEntries) <- finishRecursiveGroupsWithExports G.materializeSolvedExportBatch env parent [pending]
  return (withFrozenSources exportEntries scopeRoot, scope, results)

data PendingRecursive = PendingRecursive Int [(TermRef, XName, Int, Int)] [(Typed, Edge)]

planRecursiveGroup root = planRecursiveGroupIn (WantedRoot root root False M.empty emptyFrozenSources)

planRecursiveGroupIn scopeRoot datatypes typeScope env parent definitions =
  do
    group <- newNode (GGen (-1)) (Just parent) Flexible
    declarations <-
      mapM
        ( \(n, _, _) -> do
            name <- freshName (termRefName n)
            shared <- newNode GBot (Just group) Flexible
            export <- reserveIdentity
            return (n, name, shared, export)
        )
        definitions
    anchor <- recursiveAnchor group (map (\(_, _, shared, _) -> shared) declarations)
    setNode group (Node (GGen anchor) (Just parent) Flexible)
    let assumption (n, name, shared, export) (_, _, rhs) =
          ( n,
            case rhs of
              CBindDictionaries slots _ ->
                if null slots
                  then RecursiveMono name shared export
                  else RecursiveDictionaryMono name shared export (length slots)
              _ -> RecursiveMono name shared export
          )
        scope = bindTerms env (zipWith assumption declarations definitions)
        planRoot = withHiddenFrozens (map (\(n, _, _, _) -> n) declarations) scopeRoot
    bodies <-
      mapM
        ( \((declaration, _, shared, _), (_, _, rhs)) -> do
            let rhsRoot = case declaration of DeclRef _ _ -> planRoot; _ -> withLocalRoot group planRoot
                buildBody = buildUnderIn rhsRoot datatypes typeScope group scope
                ordinary = buildBody rhs
            value <- case declaration of
              DeclRef _ _ ->
                if not (hasLambdaPrefix 8 rhs)
                  then ordinary
                  else
                    fileApplication
                      ( do
                          graph <- getGraph
                          case closedDictionaryLambdasWithDomain graph scope rhs of
                            Nothing -> ordinary
                            Just (names, body, common) ->
                              let compact = CBindDictionaries names body
                               in case common of
                                    Nothing -> buildBody compact
                                    Just _ ->
                                      WithCandidates
                                        ( \incremental solveGraph memo cache state ->
                                            runWithSolver
                                              incremental
                                              solveGraph
                                              memo
                                              cache
                                              ( case memo of
                                                  BatchedEnvironments _ ->
                                                    generalize
                                                      (Just group)
                                                      ( \gen root ->
                                                          buildDictionaryPrefixIn common planRoot datatypes typeScope scope gen root names body
                                                      )
                                                  _ -> buildBody compact
                                              )
                                              state
                                        )
                      )
                      ordinary
              _ -> ordinary
            proof <- edge (generalization value) shared
            return (value, proof)
        )
        (zip declarations definitions)
    return (PendingRecursive group declarations bodies)

finishRecursiveGroups = finishRecursiveGroupsUsing G.materializeCheckedExportBatch

finishRecursiveGroupsUsing materialize env parent pending = do
  (exportedScope, results, _) <- finishRecursiveGroupsWithExports materialize env parent pending
  return (exportedScope, results)

finishRecursiveGroupsWithExports materialize env parent pending = do
  graph <- getGraph
  let items (PendingRecursive group declarations bodies) =
        map
          (\(declaration, body) -> (group, declaration, body))
          (zip declarations bodies)
      members = concatMap items pending
      request (group, (_, _, shared, export), _) = (group, shared, export)
      freeze (group, (n, name, _, export), (value, proof)) (_, copies) =
        (n, RecursiveDefinition name export value proof (Just (RecursiveClosure group copies)))
      exportEntries = map (\(_, (n, name, _, export), _) -> (n, (name, export))) members
      exportIds = map (\(_, (_, export)) -> export) exportEntries
      exportedScope = bindTerms env (map (\(n, (name, export)) -> (n, Poly name export)) exportEntries)
  (completed, next) <- liftResult (materialize parent (map request members) graph)
  setGraphWithExports exportIds next
  return (exportedScope, zipWith freeze members completed, exportEntries)

declareRecursive ::
  DataEnv ->
  Int ->
  (String, RecursiveMode, Core) ->
  Generate (String, XName, Int, Int)
declareRecursive datatypes gen definition =
  case definition of
    (x, CheckRecursive (SAnnotation [] ty), _) ->
      do
        name <- freshName x
        declarationGen <- newNode (GGen (-1)) (Just gen) Flexible
        root <- embed datatypes M.empty ty
        attach declarationGen Flexible root
        setNode declarationGen (Node (GGen root) (Just gen) Flexible)
        return (x, name, declarationGen, root)
    (_, InferRecursive, _) -> failGenerate "unsigned recursive inference is not implemented"
    _ -> failGenerate "recursive definitions require a closed signature"

outermost :: Graph -> Int -> Int
outermost graph identity =
  case G.binder (G.nodeAt graph identity) of
    Nothing -> identity
    Just parent -> outermost graph parent

leadingVariables :: SType -> ([(String, Kind)], SType)
leadingVariables signature =
  case signature of
    SForall Flexible name SBottom body ->
      let result = leadingVariables body
       in ((name, Star) : fst result, snd result)
    SForall Flexible name (SBottomKind kind) body ->
      let result = leadingVariables body
       in ((name, kind) : fst result, snd result)
    _ -> ([], signature)

directed :: SType -> SExpr -> SExpr
directed (SArrow domain result) (SLocalLambda binder annotation body) =
  SLocalLambda binder (Just (fromMaybe (SAnnotation [] domain) annotation)) (directed result body)
directed (SArrow domain result) (SLam x annotation body) =
  SLam x (Just (fromMaybe (SAnnotation [] domain) annotation)) (directed result body)
-- Ordinary let infers/generalizes its RHS as before. Only its continuation
-- is checked under the same expected type, including scoped skolems.
directed expected (SLocalLet binder rhs body) = SLocalLet binder rhs (directed expected body)
directed expected (SLet name rhs body) = SLet name rhs (directed expected body)
directed expected (SGivenScope names expression) = SGivenScope names (directed expected expression)
directed expected (SDeclScope ids expression) = SDeclScope ids (directed expected expression)
directed _ expression = expression

freshOptional :: Maybe String -> Generate (Maybe XName)
freshOptional Nothing = return Nothing
freshOptional (Just hint) =
  do
    name <- freshName hint
    return (Just name)

patternBindings ::
  forall a.
  [Maybe a] ->
  [Maybe XName] ->
  [(Int, Maybe XType)] ->
  [(a, Binding)]
patternBindings (Just original : originals) (Just resolved : names) ((identity, declared) : identities) =
  ( original,
    case declared of
      Nothing -> Mono resolved identity
      Just ty -> DeclaredPoly resolved identity ty
  )
    : patternBindings originals names identities
patternBindings (_ : originals) (_ : names) (_ : identities) =
  patternBindings originals names identities
patternBindings _ _ _ = []

data PreparedBranch = PreparedBranch XPattern [(Either String Binder, Binding)] Core [(Int, Int)]

preparedProjections (PreparedBranch _ _ _ fields) = fields

prepareBranch ::
  DataEnv ->
  Int ->
  Int ->
  Map String Int ->
  (SPattern, Core) ->
  Generate PreparedBranch
prepareBranch datatypes gen domain parameters alternative =
  case alternative of
    (pattern, body) ->
      let spelling ref = case ref of Left n -> n; Right binder -> binderSpelling binder
          withSubject ref = do
            name <- freshName (spelling ref)
            return (PreparedBranch (XDefaultPattern (Just name)) [(ref, Mono name domain)] body [])
          withFields constructor names = do
            declaration <- liftResult (D.lookupConstructor datatypes constructor)
            let declared = D.constructorFields (snd declaration)
            fields <- mapM (patternField datatypes parameters gen) declared
            let hints = map (mapOptional spelling) names
                used = catMaybes hints
                localSlots = mapMaybe (\entry -> case entry of Just (Right (Binder i _)) -> Just (V.toInt i); _ -> Nothing) names
            unless
              (length used == length (nubBy eqString used) && length localSlots == IS.size (IS.fromList localSlots))
              (failGenerate "duplicate pattern variable")
            names' <- mapM freshOptional hints
            projections <- liftResult (mapM patternProjection (zip declared fields))
            return
              ( PreparedBranch
                  (XConstructorPattern constructor names')
                  (patternBindings names names' fields)
                  body
                  (catMaybes projections)
              )
       in case pattern of
            SLocalConstructorPattern constructor fields -> withFields constructor (map (mapOptional Right) fields)
            SConstructorPattern constructor names -> withFields constructor (map (mapOptional Left) names)
            SLocalVariablePattern binder -> withSubject (Right binder)
            SDefaultPattern (Just hint) -> withSubject (Left hint)
            SDefaultPattern Nothing -> return (PreparedBranch (XDefaultPattern Nothing) [] body [])
            _ -> failGenerate "surface pattern escaped lowering"

patternProjection ::
  (Field, (Int, Maybe XType)) ->
  Either String (Maybe (Int, Int))
patternProjection (field, prepared) =
  case field of
    Parameter _ -> case snd prepared of
      Just (XVar (XTyVar original)) -> Right (Just (original, fst prepared))
      _ -> Left "pattern parameter lost its exact projection identity"
    _ -> Right Nothing

buildPreparedBranch ::
  DataEnv ->
  Map String Int ->
  BindingEnv ->
  Int ->
  Int ->
  PreparedBranch ->
  Generate Branch
buildPreparedBranch datatypes typeScope env gen root prepared =
  withBindingRoot
    gen
    (\scopeRoot -> buildPreparedBranchUnder scopeRoot datatypes typeScope env gen root prepared)

buildPreparedBranchUnder root = buildPreparedBranchUnderIn (WantedRoot root root False M.empty emptyFrozenSources)

buildPreparedBranchUnderIn scopeRoot datatypes typeScope env gen root prepared =
  case prepared of
    PreparedBranch pattern bindings body _ -> do
      let branchRoot = case wantedRootFrozen scopeRoot of
            FrozenSources Nothing _ Nothing -> scopeRoot
            _ ->
              withHiddenFrozens
                (map (\(ref, _) -> case ref of Left name -> LexicalRef name; Right binder -> LocalRef binder) bindings)
                scopeRoot
      body' <-
        buildUnderIn
          branchRoot
          datatypes
          typeScope
          gen
          ( foldlStrict
              ( \scope (ref, value) -> case ref of
                  Left name -> bindTerm scope (LexicalRef name) value
                  Right binder -> bindLocal binder value scope
              )
              env
              bindings
          )
          body
      e <- edge (generalization body') root
      return (Branch pattern body' e)

-- Declared foralls keep their existing evidence path. Bare parameters use
-- external-root proxies until the case's one-shot barrier either copies a
-- known polymorphic interface or permanently leaves the field shared.
patternField :: DataEnv -> Map String Int -> Int -> Field -> Generate (Int, Maybe XType)
patternField datatypes parameters parent field =
  case field of
    Parameter name -> do
      embedded <- embedDeclaredField datatypes parameters field
      gen <- newNode (GGen (fst embedded)) (Just parent) Flexible
      return (gen, Just (snd embedded))
    Quantified _ _ _ -> do
      gen <- newNode (GGen (-1)) (Just parent) Flexible
      before <- getGraph
      embedded <- embedDeclaredField datatypes parameters field
      after <- getGraph
      setGraphPreservingFrom (G.nextId before) (pruneEmbedding (G.nextId before) (fst embedded) after)
      -- An external parameter can itself be the entire field root. attach
      -- deliberately leaves its original owner unchanged in that case.
      attach gen Flexible (fst embedded)
      setNode gen (Node (GGen (fst embedded)) (Just parent) Flexible)
      return (gen, Just (snd embedded))
    _ -> do
      ty <- liftResult (sourceField field)
      identity <- embed datatypes parameters ty
      attach parent Rigid identity
      return (identity, Nothing)

-- Keep the exact declaration alongside its graph view. Its bound IDs are
-- distinct from free datatype-parameter IDs, including under shadowing;
-- unused binders survive in the evidence type even when graph pruning drops
-- them. This metadata never introduces an inferred/generalized field type.
embedDeclaredField :: DataEnv -> Map String Int -> Field -> Generate (Int, XType)
embedDeclaredField datatypes scope field =
  case field of
    Parameter name ->
      case M.lookup compareString name scope of
        Nothing -> failGenerate ("unbound data type parameter: " ++ name)
        Just identity -> return (identity, XVar (XTyVar identity))
    Function a b -> do
      root <- newNode GBot Nothing Rigid
      x <- embedDeclaredField datatypes scope a
      y <- embedDeclaredField datatypes scope b
      attachUnscoped root scope (fst x)
      attachUnscoped root scope (fst y)
      setNode root (Node (GArr (fst x) (fst y)) Nothing Rigid)
      return (root, XArrow (snd x) (snd y))
    Applied constructor arguments -> do
      let kind = D.constructorKind datatypes constructor (length arguments)
      head <-
        newNode
          (if Kind.eqKind kind Star then GCon constructor [] else GTyCon constructor kind)
          Nothing
          Rigid
      foldM
        ( \f argument -> do
            a <- embedDeclaredField datatypes scope argument
            root <- embedApplication scope (fst f) (fst a)
            return (root, T.apply (snd f) (snd a))
        )
        (head, XCon constructor [])
        arguments
    Application f a -> do
      x <- embedDeclaredField datatypes scope f
      y <- embedDeclaredField datatypes scope a
      root <- embedApplication scope (fst x) (fst y)
      return (root, T.apply (snd x) (snd y))
    Quantified name kind body -> do
      bound <- newNode (G.bottomTag kind) Nothing Flexible
      result <- embedDeclaredField datatypes (M.insert compareString name bound scope) body
      graph <- getGraph
      when
        ((bound /= fst result) && IS.member bound (G.reachable graph (fst result)))
        (setNode bound (Node (G.tag (G.nodeAt graph bound)) (Just (fst result)) Flexible))
      return (fst result, XForall (XTyVar bound) (T.bottomKind kind) (snd result))

sourceField :: Field -> Either String SType
sourceField field =
  case field of
    Parameter parameter -> Right (STVar parameter)
    Function a b ->
      do
        x <- sourceField a
        y <- sourceField b
        Right (SArrow x y)
    Applied constructor types ->
      do
        fields <- mapM sourceField types
        Right (SCon constructor fields)
    Application f a ->
      do
        x <- sourceField f
        y <- sourceField a
        Right (STypeApp x y)
    Quantified name kind body ->
      do
        ty <- sourceField body
        Right
          (SForall Flexible name (if Kind.eqKind kind Star then SBottom else SBottomKind kind) ty)

patternShape :: SPattern -> (Maybe String, Int)
patternShape (SConstructorPattern constructor names) = (Just constructor, length names)
patternShape (SLocalConstructorPattern constructor names) = (Just constructor, length names)
patternShape (SLocalVariablePattern _) = (Nothing, 0)
patternShape (SDefaultPattern _) = (Nothing, 0)
patternShape _ = panic "surface pattern escaped lowering"

validateAnnotations datatypes expression = validateIn datatypes M.empty expression

validateAnnotation datatypes scope annotation =
  case annotation of
    SAnnotation variables ty ->
      K.annotationType
        datatypes
        ( M.union
            compareString
            (M.fromList compareString (map (\name -> (name, Star)) variables))
            scope
        )
        ty

validateBinders :: DataEnv -> Map String Kind -> SType -> Either String (Map String Kind)
validateBinders datatypes scope ty =
  case ty of
    SForall _ name bound body ->
      do
        kind <- K.kindOf datatypes scope bound
        validateBinders datatypes (M.insert compareString name kind scope) body
    _ -> Right scope

validateLambda datatypes scope annotation body = do
  case annotation of { Nothing -> Right (); Just value -> validateAnnotation datatypes scope value }
  validateIn datatypes scope body

validateIn :: DataEnv -> Map String Kind -> SExpr -> Either String ()
validateIn datatypes scope expression =
  case expression of
    SLocalLambda _ annotation body -> validateLambda datatypes scope annotation body
    SLocalUse _ -> Right ()
    SLocalLet _ rhs body -> do validateIn datatypes scope rhs; validateIn datatypes scope body
    SVar _ -> Right ()
    SGlobal _ _ -> Right ()
    SApplyDictionaries _ _ -> Right ()
    SBindDictionaries names body -> do
      ensure (not (null names)) "missing inferred dictionary binders"
      validateIn datatypes scope body
    SDeclScope ids b -> do
      let slots = map V.toInt ids
      ensure
        (all (\i -> i >= 0) slots && IS.size (IS.fromList slots) == length slots)
        "invalid declaration binder slots"
      validateIn datatypes scope b
    SWantedScope _ _ -> Right ()
    SGivenScope _ body -> validateIn datatypes scope body
    SWantedRefs dictionary candidates ->
      validateIn datatypes scope (SWanted dictionary (map (\(role, ref) -> (role, termRefName ref)) candidates))
    SConstructor _ -> Right ()
    SLam _ annotation body -> validateLambda datatypes scope annotation body
    SApp a b ->
      do
        validateIn datatypes scope a
        validateIn datatypes scope b
    SLet _ a b ->
      do
        validateIn datatypes scope a
        validateIn datatypes scope b
    SAnn a annotation ->
      do
        validateIn datatypes scope a
        validateAnnotation datatypes scope annotation
    SSignature a annotation ->
      case annotation of
        SAnnotation [] ty -> validateIn datatypes scope (SChecked ty a)
        _ -> validateIn datatypes scope (SAnn a annotation)
    SIntLit _ -> Right ()
    SDoubleLit n ->
      unless
        (andInt (doubleToBits n) 9218868437227405312 /= 9218868437227405312)
        (Left "non-finite Double literal")
    SBoolLit _ -> Right ()
    SStringLit _ -> Right ()
    SPrimitive _ -> Right ()
    SCase a branches ->
      do
        validateIn datatypes scope a
        mapM_
          ( \branch ->
              case branch of
                SAlternative _ b -> validateIn datatypes scope b
          )
          branches
    SDo _ _ -> validateIn datatypes scope (Desugar.desugarDo expression)
    SEquations _ -> Left "surface equations escaped lowering"
    SSourceDefinition _ -> Left "source definition provenance escaped class lowering"
    SCallSite _ _ _ -> Left "source call site escaped class lowering"
    SSharedBind _ _ _ _ _ -> Left "shared pattern bind escaped surface lowering"
    SInfixChain _ _ -> Left "infix chain escaped frontend lowering"
    SLeftSection _ _ -> Left "left operator section escaped frontend lowering"
    SRightSection _ _ -> Left "right operator section escaped frontend lowering"
    SUnaryNeg _ -> Left "unary negation escaped frontend lowering"
    SRecordConstruct _ _ -> Left "record construction escaped frontend lowering"
    SRecordUpdate _ _ -> Left "record update escaped frontend lowering"
    SGuard _ _ _ -> Left "guard expression escaped surface lowering"
    SGuardFail -> Left "guard failure escaped surface lowering"
    SFixityScope _ _ -> Left "local fixity scope escaped frontend lowering"
    SLocalRec defs body ->
      validateIn
        datatypes
        scope
        ( SLetRec
            (map (\(b, mode, value) -> (binderSpelling b, mode, value)) defs)
            body
        )
    SLetRec definitions body ->
      do
        mapM_
          ( \definition ->
              case definition of
                (_, annotation, value) ->
                  do
                    validateRecursiveMode datatypes scope annotation
                    case annotation of
                      InferRecursive -> validateIn datatypes scope value
                      CheckRecursive signature ->
                        validateIn datatypes scope (SSignature value signature)
          )
          definitions
        validateIn datatypes scope body
    SWanted _ _ -> Right ()
    SChecked ty body ->
      do
        K.annotationType datatypes scope ty
        local <- validateBinders datatypes scope ty
        validateIn datatypes local body

validateRecursiveMode :: DataEnv -> Map String Kind -> RecursiveMode -> Either String ()
validateRecursiveMode datatypes scope mode =
  case mode of
    InferRecursive -> Right ()
    CheckRecursive annotation -> validateAnnotation datatypes scope annotation

attach parent flag identity =
  do
    graph <- getGraph
    let node = G.nodeAt graph identity
    case G.binder node of
      Nothing -> setNode identity (Node (G.tag node) (Just parent) flag)
      Just _ -> return ()

-- Source aliases share identities. Only reachable nodes survive embedding;
-- unused, alias and forall-a.a bounds never become target quantifiers.
embed :: DataEnv -> Map String Int -> SType -> Generate Int
embed datatypes scope ty =
  do
    before <- getGraph
    let start = G.nextId before
    root <- embedType datatypes scope ty
    after <- getGraph
    setGraphPreservingFrom start (pruneEmbedding start root after)
    return root

-- Every allocated identity is below nextId. Preserve the final values of old
-- nodes and visit only this embedding's fresh interval, including any gaps.
-- Rebuilding the whole persistent map here makes generation quadratic.
pruneEmbedding :: Int -> Int -> Graph -> Graph
pruneEmbedding start root graph =
  let retained = pruneFreshNodes start (G.nextId graph) (G.reachable graph root) (G.nodes graph)
   in G.mkGraph retained (G.links graph) (G.nextId graph)

pruneFreshNodes :: Int -> Int -> IntSet -> IntMap Node -> IntMap Node
pruneFreshNodes identity stop keep retained =
  if (identity >= stop)
    then retained
    else
      if IS.member identity keep
        then pruneFreshNodes (identity + 1) stop keep retained
        else
          let remaining = IM.delete identity retained
           in seq remaining (pruneFreshNodes (identity + 1) stop keep remaining)

isScoped scope identity = any (\entry -> (entry == identity)) (M.elems scope)

attachUnscoped parent scope identity =
  unless (isScoped scope identity) (attach parent Rigid identity)

embedType :: DataEnv -> Map String Int -> SType -> Generate Int
embedType datatypes scope ty =
  case ty of
    STVar name ->
      case M.lookup compareString name scope of
        Nothing -> failGenerate ("unbound annotation type variable: " ++ name)
        Just identity -> return identity
    SBottom -> newNode GBot Nothing Flexible
    SBottomKind kind -> newNode (G.bottomTag kind) Nothing Flexible
    SArrow a b ->
      do
        root <- newNode GBot Nothing Rigid
        x <- embedType datatypes scope a
        y <- embedType datatypes scope b
        attachUnscoped root scope x
        attachUnscoped root scope y
        setNode root (Node (GArr x y) Nothing Rigid)
        return root
    SCon constructor arguments ->
      do
        let kind = D.constructorKind datatypes constructor (length arguments)
        head <-
          newNode
            (if Kind.eqKind kind Star then GCon constructor [] else GTyCon constructor kind)
            Nothing
            Rigid
        foldM
          ( \f argument ->
              do
                a <- embedType datatypes scope argument
                embedApplication scope f a
          )
          head
          arguments
    STypeApp f a ->
      do
        x <- embedType datatypes scope f
        y <- embedType datatypes scope a
        embedApplication scope x y
    SForall flag name bound body ->
      do
        b <- embedType datatypes scope bound
        result <- embedType datatypes (M.insert compareString name b scope) body
        graph <- getGraph
        when
          ((b /= result) && (IS.member b (G.reachable graph result) && not (isScoped scope b)))
          (setNode b (Node (G.tag (G.nodeAt graph b)) (Just result) flag))
        return result
    SQualified _ _ -> failGenerate "untranslated class constraint"

embedApplication scope f a =
  do
    root <- newNode (GTyApp f a) Nothing Rigid
    attachUnscoped root scope f
    attachUnscoped root scope a
    return root

-- Actuals and templates keep graph sharing. Only a template can bind a
-- parameter. A bottom in the actual graph is never a wildcard.
data DepTerm
  = DepRef Int
  | DepTemplate Int
  | DepParam Int Kind
  | DepCon String Kind
  | DepApp DepTerm DepTerm
  | DepShared Int DepTerm DepTerm

data DepScope = DepScope Int Int [EvidenceBinding] [EvidenceBinding]

-- A prefix is a batch of inferred parameters. Unlike an arbitrary lambda
-- it always needs the dictionary volume check, even without a local FD.
data DepOrigin = DepParameter | DepPrefix | DepDictionary | DepQuantified

data DepGoal = DepGoal Int DepScope String [DepTerm]

-- The same counters follow every branch and every solver continuation.
data DepWork = DepWork Graph [(Int, Int)] Int Int

depGraph (DepWork g _ _ _) = g

depCharge :: Int -> DepWork -> Either String DepWork
depCharge amount (DepWork g eqs fuel nodes) =
  if amount > fuel
    then Left "functional dependency improvement work limit exceeded"
    else let next = fuel - amount in seq next (Right (DepWork g eqs next nodes))

depAllocate :: Int -> GTag -> DepWork -> Either String (DepWork, Int)
depAllocate gen tag (DepWork g eqs fuel nodes) =
  if nodes <= 0
    then Left "functional dependency materialization limit exceeded"
    else case G.newNode tag (Just gen) Flexible g of
      (i, next) -> let remaining = nodes - 1 in seq remaining (Right (DepWork next eqs fuel remaining, i))

depArrow x y = DepApp (DepApp (DepCon "->" G.arrowKind) x) y

depView ds g term =
  let view ref template i = case G.tag (G.nodeAt g i) of
        GGen root -> view ref template root
        GCon c args -> foldlStrict DepApp (DepCon c (D.constructorKind ds c (length args))) (map ref args)
        GTyCon c k -> DepCon c k
        GTyApp f x -> DepApp (ref f) (ref x)
        GArr x y -> depArrow (ref x) (ref y)
        GBot -> if template then DepParam (G.resolve g i) Star else DepRef (G.resolve g i)
        GBotK k -> if template then DepParam (G.resolve g i) k else DepRef (G.resolve g i)
        _ -> DepRef (G.resolve g i)
   in case term of
        DepRef i -> view DepRef False i
        DepTemplate i -> view DepTemplate True i
        DepShared _ f x -> DepApp f x
        _ -> term

depKind ds g term =
  let spine count t = case depView ds g t of
        DepApp f _ -> let next = count + 1 in seq next (spine next f)
        DepCon _ k -> G.dropKindArrows count k
        DepParam _ k -> G.dropKindArrows count k
        DepRef i -> G.nodeKindSpine g IS.empty count i
        _ -> Nothing
   in spine 0 term

depPredicate ds g t =
  let collect term args = case depView ds g term of
        DepApp f x -> collect f (x : args)
        DepCon c _ -> Just (c, args)
        _ -> Nothing
   in collect t []

depBindingType ds binding =
  let declared vars ty = case ty of
        XForall (XTyVar i) bound body ->
          let k = case bound of XBotKind kind -> kind; _ -> Star
              next = IM.insert i k vars
           in seq next (declared next body)
        XVar (XTyVar i) -> case IM.lookup i vars of
          Just k -> DepParam i k
          Nothing -> DepRef i
        XCon c args -> foldlStrict DepApp (DepCon c (D.constructorKind ds c (length args))) (map (declared vars) args)
        XApply f x -> DepApp (declared vars f) (declared vars x)
        XArrow x y -> depArrow (declared vars x) (declared vars y)
        _ -> DepCon "" Star
   in case binding of
        EvidenceBinding role _ i _ -> case role of
          GivenEvidence -> DepRef i
          _ -> DepTemplate i
        DeclaredEvidenceBinding _ _ ty -> declared IM.empty ty

depRole binding = case binding of
  EvidenceBinding role _ _ _ -> role
  DeclaredEvidenceBinding role _ _ -> role

depIdentity binding = case binding of
  EvidenceBinding _ (XName i _) _ _ -> i
  DeclaredEvidenceBinding _ (XName i _) _ -> i

depScopeEq (DepScope frame i locals xs) (DepScope otherFrame j others ys) =
  let same x y = depIdentity x == depIdentity y
   in frame == otherFrame && i == j && eqList same locals others && eqList same xs ys

-- Matching and equality share one explicit work list. A repeated variable
-- schedules an equality of actuals. Distinguish template and actual pairs
-- in the memo even when they refer to the same underlying graph nodes.
depMatch ds initial known pairs =
  let g = depGraph initial
      visit work subst seen queue = case queue of
        [] -> Right (work, Just subst)
        (pattern, actual) : rest -> do
          next <- depCharge 1 work
          let mismatch = Right (next, Nothing)
              skip = visit next subst seen rest
              compareWith memo = case depView ds g pattern of
                DepParam i k -> case IM.lookup i subst of
                  Just value -> visit next subst memo ((value, actual) : rest)
                  Nothing -> case depKind ds g actual of
                    Just kind ->
                      if Kind.eqKind k kind
                        then let updated = IM.insert i actual subst in seq updated (visit next updated memo rest)
                        else mismatch
                    Nothing -> mismatch
                left -> case (left, depView ds g actual) of
                  (DepRef x, DepRef y) ->
                    if x == y
                      then skip
                      else case (G.tag (G.nodeAt g x), G.tag (G.nodeAt g y)) of
                        (GSkolem i k, GSkolem j l) -> if i == j && Kind.eqKind k l then skip else mismatch
                        _ -> mismatch
                  (DepCon c k, DepCon d l) -> if eqString c d && Kind.eqKind k l then skip else mismatch
                  (DepApp f x, DepApp h y) -> visit next subst memo ((f, h) : (x, y) : rest)
                  _ -> mismatch
              memoized i j =
                let others = IM.findWithDefault IS.empty i seen
                    more = IM.insert i (IS.insert j others) seen
                 in if IS.member j others then skip else seq more (compareWith more)
              key term = case term of
                DepRef x -> Just (3 * G.resolve g x)
                DepTemplate x -> Just (3 * G.resolve g x + 1)
                DepShared i _ _ -> Just (3 * i + 2)
                _ -> Nothing
          case (key pattern, key actual) of
            (Just x, Just y) -> if x == y then skip else memoized x y
            _ -> compareWith seen
   in visit initial known IM.empty pairs

depSame ds work pairs = do
  (next, result) <- depMatch ds work IM.empty pairs
  Right (next, isJust result)

-- Temporary applications must stay outside the solved graph: an unused
-- prerequisite has no dominator there. Number them from the shared node
-- allowance. Only the endpoints of a real equation become graph nodes.
data DepBuild = DepBuild DepTerm | DepJoin | DepRemember Int

depBuild materialize ds gen initial known terms =
  let visit work subst memo values tasks = case tasks of
        [] -> Right (work, subst, reverse values)
        task : rest -> do
          next <- depCharge 1 work
          let push value pending = visit next subst memo (value : values) pending
              build tag tail pending = do
                (updated, i) <- depAllocate gen tag next
                visit updated subst memo (DepRef i : tail) pending
              expand t pending = case depView ds (depGraph next) t of
                DepApp f a -> visit next subst memo values (DepBuild f : DepBuild a : DepJoin : pending)
                DepParam i k -> case IM.lookup i subst of
                  Just actual -> visit next subst memo values (DepBuild actual : pending)
                  Nothing -> do
                    (updated, x) <- depAllocate gen (G.bottomTag k) next
                    let bound = IM.insert i (DepRef x) subst
                    seq bound (visit updated bound memo (DepRef x : values) pending)
                con@(DepCon c k) ->
                  if materialize
                    then build (if Kind.eqKind k Star then GCon c [] else GTyCon c k) values pending
                    else push con pending
                DepRef i -> push (DepRef i) pending
                _ -> Left "invalid functional dependency template"
              shared i t = case IM.lookup i memo of
                Just x -> push x rest
                Nothing -> expand t (DepRemember i : rest)
          case task of
            DepBuild (DepRef i) -> push (DepRef (G.resolve (depGraph next) i)) rest
            DepBuild t@(DepTemplate i) -> shared i t
            DepBuild t@(DepShared i _ _) -> if materialize then shared i t else push t rest
            DepBuild t -> expand t rest
            DepRemember i -> case values of
              x : _ -> let more = IM.insert i x memo in seq more (visit next subst more values rest)
              _ -> Left "missing functional dependency node"
            DepJoin -> case values of
              x : f : tail ->
                if materialize
                  then case (f, x) of
                    (DepRef a, DepRef b) -> build (GTyApp a b) tail rest
                    _ -> Left "invalid functional dependency endpoint"
                  else case next of
                    DepWork g eqs fuel nodes ->
                      if nodes <= 0
                        then Left "functional dependency materialization limit exceeded"
                        else
                          let remaining = nodes - 1
                           in seq remaining (visit (DepWork g eqs fuel remaining) subst memo (DepShared nodes f x : tail) rest)
              _ -> Left "missing functional dependency application"
   in visit initial known IM.empty [] (map DepBuild terms)

depEqual ds gen work (a, b) = do
  (checked, equal) <- depSame ds work [(a, b)]
  if equal
    then Right checked
    else do
      (updated, _, ids) <- depBuild True ds gen checked IM.empty [a, b]
      case (updated, ids) of
        (DepWork g equations fuel nodes, [DepRef x, DepRef y]) ->
          Right (DepWork g ((x, y) : equations) fuel nodes)
        _ -> Left "missing functional dependency endpoints"

depArrowView ds g term = case depView ds g term of
  DepApp f to -> case depView ds g f of
    DepApp c from -> case depView ds g c of
      DepCon name _ -> if eqString name "->" then Just (from, to) else Nothing
      _ -> Nothing
    _ -> Nothing
  _ -> Nothing

depInstance ds g term =
  let peel args t = case depArrowView ds g t of
        Just (arg, result) -> peel (arg : args) result
        Nothing -> mapOptional (\(cls, head) -> (cls, head, reverse args)) (depPredicate ds g t)
   in peel [] term

depPair ds gen rules args work other =
  let pair i = (index args i, index other i)
      improve state (left, right) = do
        (next, equal) <- depSame ds state (map pair left)
        if equal then foldEither (depEqual ds gen) next (map pair right) else Right next
   in foldEither improve work rules

depFromInstance ds gen rules args work (_, heads, _) =
  let pair i = (index heads i, index args i)
      bind (state, subst) row = do
        (next, result) <- depMatch ds state subst [row]
        Right (next, fromMaybe subst result)
      apply state (left, right) = do
        (checked, initial) <- depMatch ds state IM.empty (map pair left)
        case initial of
          Nothing -> Right checked
          Just found -> do
            let endpoints = map pair right
            (bound, known) <- foldEither bind (checked, found) endpoints
            (next, _, ids) <- depBuild False ds gen bound known (map fst endpoints)
            foldEither (depEqual ds gen) next (zip (map snd endpoints) ids)
   in foldEither apply work rules

-- Stop on the first equal row. Even unsuccessful comparisons consume
-- the shared allowance, including searches of earlier expansion tables.
depFind ds work pairs rows =
  let visit state remaining = case remaining of
        [] -> Right (state, Nothing)
        row : rest -> do
          next <- depCharge 1 state
          case pairs row of
            Nothing -> visit next rest
            Just comparisons -> do
              (checked, equal) <- depSame ds next comparisons
              if equal then Right (checked, Just row) else visit checked rest
   in visit work rows

depGivenClosure ds gen initial selectors givens =
  let visit state seen pending = case pending of
        [] -> Right (state, mapMaybe (depPredicate ds (depGraph state)) seen)
        (term, path) : rest -> do
          (checked, found) <- depFind ds state (\t -> Just [(term, t)]) seen
          case found of
            Just _ -> visit checked seen rest
            Nothing -> do
              let project (work, queue) (i, selector) =
                    if IS.member i path
                      then Right (work, queue)
                      else case depArrowView ds (depGraph work) selector of
                        Nothing -> Right (work, queue)
                        Just (from, to) -> do
                          (next, matched) <- depMatch ds work IM.empty [(from, term)]
                          case matched of
                            Nothing -> Right (next, queue)
                            Just subst -> do
                              (updated, _, ids) <- depBuild False ds gen next subst [to]
                              case ids of
                                [x] -> Right (updated, (x, IS.insert i path) : queue)
                                _ -> Left "missing superclass projection"
              (after, more) <- foldEither project (checked, rest) (reverse selectors)
              visit after (term : seen) more
   in visit initial [] (map (\t -> (t, IS.empty)) givens)

-- Reverse reachability includes an instance of a plain wrapper class
-- whenever one of its premises can (transitively) reach a dependency.
depReach ds g deps instances =
  let name t = mapOptional fst (depPredicate ds g t)
      add table (cls, _, context) =
        foldlStrict (\m parent -> M.insertWith compareString append parent [cls] m) table (mapMaybe name context)
      edges = foldlStrict add M.empty instances
      visit seen queue = case queue of
        [] -> seen
        cls : rest ->
          if M.member compareString cls seen
            then visit seen rest
            else
              let next = M.insert compareString cls () seen
               in seq next (visit next (append (M.findWithDefault compareString [] cls edges) rest))
      reachable = visit M.empty (M.keys deps)
   in \cls -> M.member compareString cls reachable

depChildren ds gen scope relevant args instances initial =
  let match (work, found) (_, heads, context) = do
        (next, result) <- depMatch ds work IM.empty (zip heads args)
        case result of
          Nothing -> Right (next, found)
          Just subst -> Right (next, (subst, context) : found)
      wanted t = case depPredicate ds (depGraph initial) t of
        Just (name, _) -> relevant name
        Nothing -> False
   in do
        (checked, matches) <- foldEither match (initial, []) instances
        case matches of
          [(subst, context)] -> do
            (next, _, ids) <- depBuild False ds gen checked subst (filter wanted context)
            let goal i = mapOptional (\(cls, xs) -> DepGoal gen scope cls xs) (depPredicate ds (depGraph next) i)
            Right (next, mapMaybe goal ids)
          _ -> Right (checked, [])

-- Classes.dictionary puts a covered forall's bottom binders on the
-- dictionary domain itself. Ordinary parameters belong to an enclosing
-- arrow or scope. Instantiation copies local binders with the domain.
-- Do not apply this test to holes: an ordinary wanted may own its output.
depQuantifiedDomain :: Graph -> IntMap IntSet -> Int -> Bool
depQuantifiedDomain graph children identity =
  let variable i = case G.nodeAt graph i of
        Node tag _ Flexible -> G.isBottom tag
        _ -> False
      owned i = IS.toList (IM.findWithDefault IS.empty (G.resolve graph i) children)
   in case G.tag (G.nodeAt graph identity) of
        -- A Poly given denotes the whole scheme, including reachable
        -- Gen-bound variables. Before finishNormalized, unrelated children
        -- and the structure of the predicate itself can still be flexible.
        GGen root ->
          let reachable = G.reachable graph root
           in any variable (owned root) || any (\i -> variable i && IS.member i reachable) (owned identity)
        _ -> any variable (owned identity)

-- A selector's outer variables are templates. A forall in its result is
-- instead a local rule. Never erase it to a first-order improvement fact.
depOrdinaryBinding :: Graph -> IntMap IntSet -> EvidenceBinding -> Bool
depOrdinaryBinding graph children binding =
  let atom ty = case ty of XForall _ _ _ -> False; _ -> True
      selector ty = case ty of
        XForall _ _ rest -> selector rest
        XArrow _ result -> atom result
        XApply _ result -> atom result
        XCon "->" [_, result] -> atom result
        _ -> False
      projection i = case G.tag (G.nodeAt graph i) of
        GGen root -> projection root
        GArr _ result -> not (depQuantifiedDomain graph children result)
        GTyApp _ result -> not (depQuantifiedDomain graph children result)
        GCon "->" [_, result] -> not (depQuantifiedDomain graph children result)
        _ -> False
   in case binding of
        DeclaredEvidenceBinding GivenEvidence _ ty -> atom ty
        DeclaredEvidenceBinding SuperclassEvidence _ ty -> selector ty
        EvidenceBinding GivenEvidence _ i _ -> not (depQuantifiedDomain graph children i)
        EvidenceBinding SuperclassEvidence _ i _ -> projection i
        _ -> True

-- Retain a unique expansion's context-only variables across solver rounds.
-- There is no truncation: either drain the queue or report the exhausted
-- allowance, even when the last batch did not emit any equations.
depRound useCatalog ds deps children initial holes previous =
  let graph = depGraph initial
      makeGoal (origin, gen, target, scope) =
        let goal = mapOptional (\(cls, args) -> DepGoal gen scope cls args) (depPredicate ds graph (DepRef target))
            parameter = if depQuantifiedDomain graph children target then Nothing else goal
         in case origin of
              DepDictionary -> goal
              DepQuantified -> Nothing
              DepParameter -> parameter
              DepPrefix -> parameter
      index source bindings =
        let instanceRow b = case depRole b of
              InstanceEvidence -> depInstance ds source (depBindingType ds b)
              _ -> Nothing
            rows = mapMaybe instanceRow bindings
            relevant = depReach ds source deps rows
         in (relevant, rows, M.empty)
      localInstance b = case depRole b of InstanceEvidence -> True; _ -> False
      -- Only reached module scopes can share an index in this round.
      -- Explicit rows and local instances never use the directory.
      visit directory seen expansions work queue = case queue of
        [] -> Right (work, expansions)
        goal@(DepGoal gen scope@(DepScope _ token locals candidates) cls args) : rest -> do
          -- Charge the list spines before looking at any row or token.
          charged <- depCharge (1 + length locals + length candidates) work
          let same (DepGoal _ other c _) = eqString cls c && depScopeEq scope other
              compareGoal other@(DepGoal _ _ _ ys) =
                if same other && length args == length ys then Just (zip args ys) else Nothing
              rules = M.findWithDefault compareString [] cls deps
              allBindings = append locals candidates
              select role =
                map (depBindingType ds) (filter (\b -> role (depRole b) && depOrdinaryBinding graph children b) allBindings)
              given = select (\r -> case r of GivenEvidence -> True; _ -> False)
              supers = mapIndexed (\i s -> (i, s)) (select (\r -> case r of SuperclassEvidence -> True; _ -> False))
              -- Public constraints need not define a token until depScopeEq.
              sharedScope = useCatalog && token /= (-1) && not (any localInstance locals)
              scopeIndex =
                if sharedScope
                  then case IM.lookup token directory of
                    Just cached -> (directory, cached)
                    Nothing ->
                      let entry = index graph candidates
                       in (IM.insert token entry directory, entry)
                  else (directory, index (depGraph work) allBindings)
              combine = depPair ds gen rules args
          case scopeIndex of
            (nextDirectory, (relevant, rows, perClass)) ->
              if not (relevant cls)
                then visit nextDirectory seen expansions charged rest
                else do
                  (checked, duplicate) <- depFind ds charged compareGoal seen
                  if isJust duplicate
                    then visit nextDirectory seen expansions checked rest
                    else do
                      -- Cache the lazy selection, never a pre-scan. An earlier
                      -- row can exhaust the budget before a later class is read.
                      let matched = filter (\(c, _, _) -> eqString c cls) rows
                          selectClass =
                            if sharedScope
                              then case M.lookup compareString cls perClass of
                                Just saved -> (nextDirectory, saved)
                                Nothing ->
                                  let classes = M.insert compareString cls matched perClass
                                   in (IM.insert token (relevant, rows, classes) nextDirectory, matched)
                              else (nextDirectory, matched)
                      case selectClass of
                        (updated, selected) -> do
                          let insts = filter (\(_, xs, _) -> length xs == length args) selected
                          (projected, givens) <- depGivenClosure ds gen checked supers given
                          let local = map snd (filter (\(c, ys) -> eqString c cls && length ys == length args) givens)
                          (tested, supplied) <- depFind ds projected (\ys -> Just (zip args ys)) local
                          improved <-
                            if null rules
                              then Right tested
                              else do
                                withGivens <- foldEither combine tested local
                                withInstances <- foldEither (depFromInstance ds gen rules args) withGivens insts
                                foldEither (\acc (DepGoal _ _ _ ys) -> combine acc ys) withInstances (filter same seen)
                          -- A local proof wins over a global instance, even when
                          -- only the latter's prerequisites have dependencies.
                          (next, children) <- case supplied of
                            Just _ -> Right (improved, [])
                            Nothing -> do
                              (searched, cached) <- depFind ds improved (compose compareGoal fst) previous
                              case cached of
                                Just (_, saved) -> Right (searched, saved)
                                Nothing -> depChildren ds gen scope relevant args insts searched
                          let remembered = if null children then expansions else (goal, children) : expansions
                          visit updated (goal : seen) remembered next (append children rest)
   in visit IM.empty [] [] initial (mapMaybe makeGoal holes)

-- Explicit frames replace, rather than extend, the current lexical givens.
depHoles abstracted frame locals typed rest =
  let gen = generalization typed
      request = case typed of
        QuantifiedWanted _ _ -> DepQuantified
        Typed _ _ -> DepDictionary
      visit givens current tail =
        let child = depHoles abstracted frame givens
            parameter domain more =
              (DepParameter, gen, domain, DepScope frame (-2) givens abstracted) : more
         in case current of
              FWithGivens rows inner -> visit rows inner tail
              FEvidence rows -> (request, gen, gen, DepScope frame (-1) givens rows) : tail
              FScopedEvidence (ResolvedCandidateEnvironment owner rows) -> (request, gen, gen, DepScope frame owner givens rows) : tail
              -- The directed signature rebinds an explicit parameter
              -- through its annotation. Its occurrences are Givens, not
              -- additional abstracted wanteds in the module environment.
              FLambda name domain body _ ->
                let more = child body tail
                 in case rawForm body of
                      FBinding _ (Typed _ (FApply (Typed _ (FCoercion _ _ _)) (Typed _ (FVariable x _)) _ _)) _ _ ->
                        if X.equalName x name then more else parameter domain more
                      _ -> parameter domain more
              FBindDictionaries args body _ ->
                let binding (_, domain) more = (DepPrefix, gen, domain, DepScope gen (-2) givens abstracted) : more
                 in foldr binding (depHoles abstracted gen givens body tail) args
              FApply f x _ _ -> child f (child x tail)
              FApplySpine _ xs -> foldr (\(x, _) -> child x) tail xs
              FApplyPrimitive _ _ operands ->
                foldr
                  ( \operand next -> case operand of
                      PrimitiveUse x _ -> child x next
                      ClosedPrimitiveForm inner -> visit givens inner next
                  )
                  tail
                  operands
              FPrimitiveStringConversion _ _ _ x _ _ -> child x tail
              FIntStringCalls _ worker x _ _ arms fallback _ ->
                child worker (child x (foldr (\(StringCallArm _ _ a _ _) -> child a) (child fallback tail) arms))
              FBinding _ x y _ -> child x (child y tail)
              FMatch x _ arms -> child x (foldr (\(Branch _ a _) -> child a) tail arms)
              FRecursive defs body _ -> foldr (\(RecursiveDefinition _ _ rhs _ _) -> child rhs) (child body tail) defs
              FChecked _ body _ -> depHoles abstracted gen givens body tail
              _ -> tail
   in visit locals (rawForm typed) rest

-- Elaboration exposes the graph as XType. Charge each occurrence of a
-- child, but compute its size only once per representative. Constructor
-- applications fold into XCon (or XArrow) as in X.Type.apply.
data DepSizeTask = DepSize Int | DepTotal Int GTag

checkDepVolumes ::
  DataEnv ->
  Map String [([Int], [Int])] ->
  [EvidenceBinding] ->
  Graph ->
  [(DepOrigin, Int, Int, DepScope)] ->
  Either String ()
checkDepVolumes ds deps declared graph holes =
  let instanceRow binding = case depRole binding of
        InstanceEvidence -> depInstance ds graph (depBindingType ds binding)
        _ -> Nothing
      instances = mapMaybe instanceRow declared
      relevant = depReach ds graph deps instances
      -- Even a rule can share outer variables improved by an ordinary
      -- dictionary. Charge its DAG without interpreting it as a predicate.
      root (origin, _, target, _) = case origin of
        DepDictionary -> Just (DepSize target)
        DepQuantified -> Just (DepSize target)
        DepPrefix -> Just (DepSize target)
        DepParameter -> case depPredicate ds graph (DepRef target) of
          Just (cls, _) -> if relevant cls then Just (DepSize target) else Nothing
          Nothing -> Nothing
      visit memo pending = case pending of
        [] -> Right ()
        DepSize n : rest ->
          let rep = G.resolve graph n
           in case IM.lookup rep memo of
                Just _ -> visit memo rest
                Nothing ->
                  let tag = G.tag (G.nodeAtRepresentative graph n rep)
                   in visit memo (append (map DepSize (G.children tag)) (DepTotal rep tag : rest))
        DepTotal rep tag : rest ->
          let row i = IM.get (G.resolve graph i) memo
              con = case tag of
                GCon _ _ -> True
                GTyCon _ _ -> True
                GTyApp f _ -> snd (row f)
                _ -> False
              own = case tag of
                GGen _ -> 0
                GTyApp _ _ -> if con then 0 else 1
                _ -> 1
              size = foldlStrict (\n i -> min 8193 (n + fst (row i))) own (G.children tag)
              next = IM.insert rep (size, con) memo
           in if size > 8192
                then Left "functional dependency dictionary expansion limit exceeded"
                else seq con (seq next (visit next rest))
   in visit IM.empty (mapMaybe root holes)

improveGraph useCatalog continueGraph env roots steps solved = case env of
  NoFunDeps -> Right solved
  FunDepEnv ds deps candidates ->
    let declared = mapIndexed (\i (role, name, ty) -> DeclaredEvidenceBinding role (XName i name) ty) candidates
        holes = foldr (depHoles declared (-1) []) [] roots
        loop rounds fuel nodes expansions previous = do
          let initial = DepWork (Solver.solverGraph previous) [] fuel nodes
          (DepWork graph equations remaining capacity, remembered) <- depRound useCatalog ds deps (Solver.bindingChildren previous) initial holes expansions
          case equations of
            [] -> do
              when (rounds > 0) (checkDepVolumes ds deps declared (Solver.solverGraph previous) holes)
              Right previous
            _ ->
              if rounds >= 64
                then Left "functional dependency improvement did not converge"
                else do
                  -- Instantiate edges may have copied the previous scheme.
                  next <- continueGraph previous [] graph (reverse equations) steps
                  loop (rounds + 1) remaining capacity remembered next
     in loop 0 1000000 32768 [] solved

solve :: Constraints -> Either String Graph
solve constraints =
  do
    solved <- solvePrepared constraints
    Right (Solver.solverGraph solved)

-- Normalization only changes flags: structural indexes depend on tags,
-- binding indexes on binders, and scope indexes on Gen tags/binders.
-- finishNormalized checks the whole graph and indexes before this
-- validity-preserving transformation, then shares the finished indexes.
solvePrepared :: Constraints -> Either String Solver
solvePrepared = solveConstraintsUsing Solver.solveGenerated

solvePreparedPretty :: Constraints -> Either String Solver
solvePreparedPretty = solveConstraintsUsing Solver.solveGeneratedPretty

solveFileConstraints = solveConstraintsUsing Solver.solveFileGraph

solveFileConstraintsWithCache :: FlushCache -> Constraints -> Either String Solver
solveFileConstraintsWithCache = solveFileConstraintsWithCacheUsing False

solveFileConstraintsWithCachePretty :: FlushCache -> Constraints -> Either String Solver
solveFileConstraintsWithCachePretty = solveFileConstraintsWithCacheUsing True

solveFileConstraintsWithCacheUsing :: Bool -> FlushCache -> Constraints -> Either String Solver
solveFileConstraintsWithCacheUsing = solveFileConstraintsWithDeps NoFunDeps

solveFileConstraintsWithDeps = solveFileConstraintsWithDepsUsing False

solveFileConstraintsWithDepsUsing useCatalog deps pretty cache constraints = do
  solved <- case cache of
    NoFlushCache ->
      (if pretty then Solver.solveFileGraphPretty else Solver.solveFileGraph)
        (initialGraph constraints)
        (equalities constraints)
        (solveSteps constraints)
    FlushedSolver previous _ exports ->
      (if pretty then Solver.continueFileGraphPretty else Solver.continueFileGraph)
        previous
        exports
        (initialGraph constraints)
        (equalities constraints)
        (solveSteps constraints)
  finishImproved useCatalog (if pretty then Solver.continueFileGraphPretty else Solver.continueFileGraph) deps constraints solved

finishImproved useCatalog continueGraph deps constraints solved = do
  improved <- improveGraph useCatalog continueGraph deps [skeleton constraints] (solveSteps constraints) solved
  Solver.finishNormalized improved

solveConstraintsUsing = solveConstraintsWithDeps False NoFunDeps Solver.continueFileGraph

solveConstraintsWithDeps useCatalog deps continueGraph solveGraph constraints =
  do
    solved <- solveGraph (initialGraph constraints) (equalities constraints) (solveSteps constraints)
    finishImproved useCatalog continueGraph deps constraints solved

eraseEvidence evidence typed = case IM.lookup (generalization typed) evidence of
  Nothing -> IR.CHole (generalization typed)
  Just proof -> X.erase proof

eraseSource typed = eraseSourceWith IM.empty typed

eraseSourceWith :: IntMap XTerm -> Typed -> IR.CoreExpr
eraseSourceWith evidence typed =
  let erase current = case current of
        FWithGivens _ body -> erase body
        FVariable name _ -> IR.CVar name
        FDeclaredVariable name _ _ -> IR.CVar name
        FLambda name _ body _ -> IR.CLam name IR.RepPtr (eraseSourceWith evidence body)
        FBindDictionaries args body _ ->
          foldr (\(n, _) acc -> IR.CLam n IR.RepPtr acc) (eraseSourceWith evidence body) args
        FApply a b _ _ -> IR.mkErasedApp (eraseSourceWith evidence a) (eraseSourceWith evidence b)
        FApplySpine head arguments ->
          let fn = case head of
                SpineVariable f _ -> IR.CVar f
                SpineConstructor c _ -> IR.CCon c
           in foldlStrict (\acc (argument, _) -> IR.mkErasedApp acc (eraseSourceWith evidence argument)) fn arguments
        FApplyDictionaries f _ arguments -> IR.mkApp (IR.CVar f) (map IR.CVar arguments)
        FApplyPrimitive primitive _ arguments ->
          foldl
            ( \function operand ->
                IR.mkErasedApp
                  function
                  ( case operand of
                      PrimitiveUse argument _ -> eraseSourceWith evidence argument
                      ClosedPrimitiveForm current -> erase current
                  )
            )
            (IR.CPrim primitive)
            arguments
        FPrimitiveStringConversion primitive selector _ dictionary _ text ->
          IR.mkErasedApp
            (IR.CPrim primitive)
            ( IR.CApp
                (IR.CApp (IR.CVar selector) (eraseSourceWith evidence dictionary))
                (IR.CApp (IR.CPrim PTextToChars) (IR.CString text))
            )
        FIntStringCalls operator worker value _ _ arms fallback _ ->
          let use = eraseSourceWith evidence value
              arm (StringCallArm key text argument _ _) rest =
                IR.CApp
                  ( IR.CApp
                      ( IR.CApp
                          (IR.CPrim PIfThenElse)
                          (IR.CApp (IR.CApp (IR.CPrim PEqInt) use) (IR.CInt key))
                      )
                      (IR.CApp (IR.CApp (IR.CVar operator) (eraseSourceWith evidence argument)) (IR.CString text))
                  )
                  rest
           in IR.CLet operator IR.RepPtr (eraseSourceWith evidence worker) (foldr arm (eraseSourceWith evidence fallback) arms)
        FBinding name a b _ -> IR.CLet name IR.RepPtr (eraseSourceWith evidence a) (eraseSourceWith evidence b)
        FCoercion name _ _ -> IR.CLam name IR.RepPtr (IR.CVar name)
        FIntegerLiteral n -> IR.CInt n
        FDoubleLiteral n -> IR.CDouble n
        FBooleanLiteral b -> IR.CBool b
        FStringLiteral text -> IR.CString text
        FPrimitive p _ -> IR.CPrim p
        FConstructor constructor _ -> IR.CCon constructor
        FMatch scrutinee _ branches ->
          IR.mkCaseFromAlts
            (eraseSourceWith evidence scrutinee)
            IR.RepPtr
            ( map
                ( \branch ->
                    case branch of
                      Branch pattern body _ ->
                        IR.CoreAlt pattern (eraseSourceWith evidence body)
                )
                branches
            )
        FRecursive definitions body _ ->
          IR.mkLetRec
            ( map
                ( \definition ->
                    case definition of
                      RecursiveDefinition name _ rhs _ _ -> (name, IR.RepPtr, eraseSourceWith evidence rhs)
                )
                definitions
            )
            (eraseSourceWith evidence body)
        FEvidence _ -> eraseEvidence evidence typed
        FScopedEvidence _ -> eraseEvidence evidence typed
        FChecked _ body _ -> eraseSourceWith evidence body
   in erase (rawForm typed)
