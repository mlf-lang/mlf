-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.X.Check where

import qualified Bootstrap.Data as D
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import Bootstrap.Kind
import qualified Bootstrap.Map as M
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.Set as S
import qualified Bootstrap.Std as L
import Bootstrap.Types
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as T
import MLF.Primitive

emptyEnv = XEnv M.empty M.empty

typeEnv (XEnv ts _) = ts

termEnv (XEnv _ es) = es

ensure :: Bool -> String -> Either String ()
ensure condition message = if condition then Right () else Left message

wellFormed :: Map XTyVar XType -> XType -> Either String ()
wellFormed env ty = wellFormedIn D.emptyDataEnv env ty

wellFormedIn :: DataEnv -> Map XTyVar XType -> XType -> Either String ()
wellFormedIn ds env ty =
  do
    k <- T.kindOf ds env ty
    return ()

termType :: DataEnv -> Map XTyVar XType -> XType -> Either String ()
termType ds env ty =
  do
    k <- T.kindOf ds env ty
    if eqKind k Star
      then Right ()
      else case ty of
        XCon c args ->
          do
            D.checkArity ds c (L.length args)
            Left "term type must have kind *"
        _ -> Left "term type must have kind *"

fresh :: Map XTyVar XType -> XTyVar -> Either String ()
fresh env a =
  ensure
    (L.not (M.member T.compareTyVar a env))
    ("type binder already in scope: " ++ showInt (T.tyVarId a))

checkComputation :: Map XTyVar XType -> XComputation -> XType -> Either String XType
checkComputation env p source = checkComputationIn D.emptyDataEnv env p source

checkComputationIn :: DataEnv -> Map XTyVar XType -> XComputation -> XType -> Either String XType
checkComputationIn ds env p source =
  do
    validateTypeEnv ds env
    checkComputationScoped ds env p source

checkComputationScoped ::
  DataEnv ->
  Map XTyVar XType ->
  XComputation ->
  XType ->
  Either String XType
checkComputationScoped ds env p source =
  do
    wellFormedIn ds env source
    checkedComputationResult ds env p source

-- The source has passed kind checking in this exact environment. Each
-- composition passes its checked result to the next computation.
checkedComputationResult ds env p source =
  let checkedResult = do
        result <- computeResult ds env p source
        wellFormedIn ds env result
        Right result
   in case p of
        XRefl -> Right source
        -- Inst-Bot already checks the target kind against its bottom source.
        XBottom _ -> computeResult ds env p source
        -- Substituting the admitted bound for its binder preserves the
        -- kind of the body. XElim performs the capture-avoiding substitution.
        XElim -> computeResult ds env p source
        XInner inner -> case source of
          XForall binder XBot body -> case inner of
            XBottom argument -> do
              termType ds env argument
              -- The admitted binder and its new bound both have kind *.
              Right (XForall binder argument body)
            _ -> checkedResult
          _ -> checkedResult
        XThen first second -> case first of
          XThen _ _ -> checkSequence ds env first source [second]
          _ -> case checkedComputationResult ds env first source of
            Left err -> Left err
            Right middle -> checkedComputationResult ds env second middle
        _ -> checkedResult

-- Defer right operands only along a left spine. Each atomic result has
-- passed the same checks as a direct application before the next step.
checkSequence ::
  DataEnv -> Map XTyVar XType -> XComputation -> XType -> [XComputation] -> Either String XType
checkSequence ds env proof source pending = case proof of
  XThen first second -> checkSequence ds env first source (second : pending)
  _ -> case checkedComputationResult ds env proof source of
    Left err -> Left err
    Right result -> case pending of
      [] -> Right result
      next : rest -> checkSequence ds env next result rest

computeResult :: DataEnv -> Map XTyVar XType -> XComputation -> XType -> Either String XType
computeResult ds env p source =
  case p of
    XRefl -> Right source
    XBottom t ->
      case source of
        XBot ->
          do
            termType ds env t
            return t
        XBotKind k ->
          do
            actual <- T.kindOf ds env t
            ensure (eqKind actual k) "Inst-Bot kind mismatch"
            return t
        _ -> Left "Inst-Bot requires a bottom source"
    XHyp a ->
      case M.lookup T.compareTyVar a env of
        Just bound ->
          if T.alphaEq bound source then Right (XVar a) else Left "Inst-Hyp bound mismatch"
        Nothing -> Left "Inst-Hyp unbound variable"
    XThen p1 p2 ->
      do
        t <- checkComputationScoped ds env p1 source
        checkComputationScoped ds env p2 t
    XInner q ->
      case source of
        XForall a bound body ->
          do
            newBound <- checkComputationScoped ds env q bound
            return (XForall a newBound body)
        _ -> Left "Inst-Inner requires a forall source"
    XOuter a q ->
      case source of
        XForall b bound body ->
          do
            fresh env a
            ensure
              (T.equalTyVar a b || L.not (S.member T.compareTyVar a (T.freeVars body)))
              "Inst-Outer would capture a variable"
            result <-
              checkComputationScoped
                ds
                (M.insert T.compareTyVar a bound env)
                q
                (T.substitute b (XVar a) body)
            return (XForall a bound result)
        _ -> Left "Inst-Outer requires a forall source"
    XElim ->
      case source of
        XForall a bound body -> Right (T.substituteBound a bound body)
        _ -> Left "Inst-Elim requires a forall source"
    XIntro a -> introduce ds env a XBot source
    XIntroKind a k -> introduce ds env a (T.bottomKind k) source

introduce :: DataEnv -> Map XTyVar XType -> XTyVar -> XType -> XType -> Either String XType
introduce ds env a bound source =
  do
    fresh env a
    ensure
      (L.not (S.member T.compareTyVar a (T.freeVars source)))
      "Inst-Quant-Intro would capture a variable"
    return (XForall a bound source)

infer :: XEnv -> XTerm -> Either String XType
infer env term =
  case term of
    XWithData declarations body ->
      do
        ds <- D.validateDeclarations declarations
        inferWithData ds env body
    _ -> inferWithData D.emptyDataEnv env term

inferWithData :: DataEnv -> XEnv -> XTerm -> Either String XType
inferWithData ds env body = do
  check <- checkerIn ds env
  check body

-- Several independent proofs may have exactly the same complete scope.
checkerIn :: DataEnv -> XEnv -> Either String (XTerm -> Either String XType)
checkerIn ds env = do
  validateTypeEnv ds (typeEnv env)
  L.mapM (termType ds (typeEnv env)) (M.elems (termEnv env))
  Right (inferIn ds env)

-- Lexical evidence precedes module evidence in the original binding list,
-- so a duplicate name retains the later module type. When the base is
-- valid, only surviving new types require validation. When it is invalid,
-- the combined map preserves the original first-error order.
checkerWithEarlierBindings ds base =
  let checked = checkerIn ds base
      types = typeEnv base
      globals = termEnv base
   in \earlier ->
        if M.null earlier
          then checked
          else
            let env = XEnv types (M.union X.compareName globals earlier)
             in case checked of
                  Left _ -> checkerIn ds env
                  Right _ -> do
                    L.mapM
                      (\(n, ty) -> if M.member X.compareName n globals then Right () else termType ds types ty)
                      (M.toList earlier)
                    Right (inferIn ds env)

-- A successful check under an empty type scope certifies that all module
-- term types are closed. Validate each new type scope and its surviving
-- lexical bindings in the same order before checking evidence there.
checkerWithModuleBindings ds globals =
  let closed = checkerWithEarlierBindings ds (XEnv M.empty globals)
      certificate = closed M.empty
   in \types ->
        if M.null types
          then closed
          else case certificate of
            Left _ -> checkerWithEarlierBindings ds (XEnv types globals)
            Right _ ->
              let valid = validateTypeEnv ds types
               in \earlier -> do
                    valid
                    L.mapM
                      (\(n, ty) -> if M.member X.compareName n globals then Right () else termType ds types ty)
                      (M.toList earlier)
                    Right (inferIn ds (XEnv types (M.union X.compareName globals earlier)))

-- With no type arguments a primitive's result depends only on its ABI
-- identity. Share that instantiation across checks in every term scope.
instantiateClosedPrimitive :: Primitive -> Either String XType
instantiateClosedPrimitive p = case P.primitiveSignature p of
  ([], field) -> T.instantiateField M.empty field
  _ -> Left "primitive type argument arity mismatch"

closedPrimitiveTypes :: IntMap (Either String XType)
closedPrimitiveTypes =
  IM.fromList
    ( L.map
        ( \p ->
            (P.primitiveCode p, closedPrimitiveType p)
        )
        P.allPrimitives
    )

-- The primitive registry is in wire-code order. Compute each closed
-- signature on first demand and index it directly on subsequent checks.
closedPrimitiveType :: Primitive -> Either String XType
closedPrimitiveType =
  let results :: V.IndexVec Primitive (Either String XType)
      results = V.fromList (L.map instantiateClosedPrimitive P.allPrimitives)
   in \p -> V.at results (V.fromInt (P.primitiveCode p))

inferIn :: DataEnv -> XEnv -> XTerm -> Either String XType
inferIn ds env term =
  checkSteps ds (localStep ds env term Complete)

checkedLookup :: forall k a b. (k -> k -> Int) -> (k -> a -> b) -> Map k a -> k -> Maybe b
checkedLookup = M.lookupProjected

data VariableInstantiation
  = InstantiatedType XType
  | TypeApplications XType (String -> Maybe (Either String XType, Either String VariableInstantiation))

instantiationType state = case state of
  InstantiatedType ty -> ty
  TypeApplications ty _ -> ty

scopeApplications ds env =
  let types = typeEnv env
      cached ty =
        let check name _ =
              let first = checkedComputationResult ds types (XInner (XBottom (XCon name []))) ty
                  eliminated = do
                    middle <- first
                    result <- checkedComputationResult ds types XElim middle
                    Right (cached result)
               in (first, eliminated)
            primitive = checkedLookup compareString check D.primitiveKinds
            named = case ds of DataEnv _ _ declared -> checkedLookup compareString check declared
            arguments name = case primitive name of Nothing -> named name; found -> found
         in case ty of
              XForall _ XBot _ -> TypeApplications ty arguments
              _ -> InstantiatedType ty
      scheme _ ty = (wellFormedIn ds types ty, cached ty)
   in checkedLookup X.compareName scheme (termEnv env)

-- Each completed type application has its own lazy table for the next
-- argument. A composed proof checks its left side before examining its
-- right side, including when the first side fails. Each table belongs to
-- one variable, datatype environment and sequence of checked arguments.
checkedVariableApplication ds env admitted origin proof = do
  admitted
  result <- variableInstantiation ds env origin proof
  Right (instantiationType result)

variableInstantiation ds env state proof =
  let ordinary source computation = fmap InstantiatedType (checkedComputationResult ds env computation source)
   in case state of
        InstantiatedType ty -> ordinary ty proof
        TypeApplications ty arguments -> case proof of
          XThen first following -> case first of
            XThen _ _ -> instantiateSequence ds env state first [following]
            XInner (XBottom (XCon name [])) -> case arguments name of
              Nothing -> ordinary ty proof
              Just (firstChecked, eliminated) -> do
                middle <- firstChecked
                case following of { XElim -> eliminated; _ -> ordinary middle following }
            _ -> ordinary ty proof
          _ -> ordinary ty proof

-- Split only the compositions that recurse through the variable cache.
-- In particular keep a cached argument and its elimination together.
instantiateSequence ::
  DataEnv -> Map XTyVar XType -> VariableInstantiation -> XComputation -> [XComputation] -> Either String VariableInstantiation
instantiateSequence ds env state proof pending = case (state, proof) of
  (TypeApplications _ _, XThen first@(XThen _ _) following) ->
    instantiateSequence ds env state first (following : pending)
  _ -> case variableInstantiation ds env state proof of
    Left err -> Left err
    Right result -> case pending of
      [] -> Right result
      next : rest -> instantiateSequence ds env result next rest

-- For a constructor with no supplied type arguments, the declaration and
-- result are fixed throughout this checking scope. Keep its ordinary checks
-- and share the result selected by the exact constructor key.
constructorApplication ds env name (d, ctor) =
  let instantiate arguments = do
        ensure
          (L.length arguments == L.length (D.datatypeParameters d))
          ("constructor type argument arity mismatch: " ++ name)
        actualKinds <- L.mapM (T.kindOf ds env) arguments
        ensure
          (X.equalList eqKind actualKinds (L.map L.snd (D.datatypeBinders d)))
          "constructor type argument kind mismatch"
        let parameters = M.fromList compareString (L.zip (D.datatypeParameters d) arguments)
        fields <- L.mapM (T.instantiateField parameters) (D.constructorFields ctor)
        return (L.foldr XArrow (XCon (D.datatypeName d) arguments) fields)
      bare = instantiate []
   in \arguments -> case arguments of [] -> bare; _ -> instantiate arguments

scopeConstructors ds env = case ds of
  DataEnv _ cs _ ->
    checkedLookup compareString (constructorApplication ds (typeEnv env)) cs

inferApplications ds env applications =
  inferWithConstructors ds env applications (scopeConstructors ds env)

-- Preserve the two public row entry points, including their fallback.
-- The term checker schedules each operand on its own pending stack.
data ApplicationRows a
  = RowsEnd (Either String (Maybe XType))
  | Operand a XType (ApplicationRows a)

runRows :: forall a. (a -> Either String XType) -> ApplicationRows a -> Either String (Maybe XType)
runRows infer rows = case rows of
  RowsEnd result -> result
  Operand value expected rest -> case infer value of
    Left err -> Left err
    Right actual ->
      if T.alphaEq expected actual then runRows infer rest else Left "application type mismatch"

directApplicationRows ds env infer scheme rows = runRows infer (directRows ds env scheme rows)

applicationSpineUsing ownScope ds env infer expression =
  runRows infer (applicationRows ownScope ds env expression)

checkApplicationRows ds env infer scheme rows = runRows infer (checkedRows ds env scheme rows)

noRows = RowsEnd (Right Nothing)

rowOperand ds env value actual expected rest = case termType ds (typeEnv env) actual of
  Left err -> RowsEnd (Left err)
  Right _ -> Operand value expected rest

-- In the checker's own scope, XInner (XBottom actual) followed
-- by XElim substitutes the checked type into an existing arrow. Use the
-- usual capture-avoiding substitution on both sides. Compound domains
-- and results then need no second pass through the argument.
directRows ds env scheme rows = case (scheme, rows) of
  (XForall a XBot (XArrow domain range), [(actual, False, value)]) ->
    case wellFormedIn ds (typeEnv env) scheme of
      Left err -> RowsEnd (Left err)
      Right _ ->
        rowOperand ds env value actual (T.substitute a actual domain)
          (RowsEnd (Right (Just (T.substitute a actual range))))
  _ -> checkedRows ds env scheme rows

-- Instantiate the bottom and result binders of a direct application
-- together. Keep closed arguments in a substitution table while walking
-- the shared suffix. Only domain leaves and the final result are read.
checkedApplicationSpine ds env infer expression = applicationSpineUsing False ds env infer expression

applicationRows ownScope ds env expression =
  let parts term pending = case term of
        XApp (XTypeApp fn proof) arg -> case argument proof of
          Just (ty, bound) -> parts fn ((ty, bound, arg) : pending)
          Nothing -> Nothing
        XVarTerm name -> case pending of
          [] -> Nothing
          _ -> L.mapOptional (\scheme -> (scheme, pending)) (M.lookup X.compareName name (termEnv env))
        _ -> Nothing
      argument proof = case proof of
        XThen (XInner (XBottom ty@(XCon _ []))) XElim -> Just (ty, False)
        XThen (XThen (XInner (XBottom ty@(XCon _ []))) XElim) XElim -> Just (ty, True)
        XThen (XInner (XBottom ty@(XCon _ []))) (XThen XElim XElim) -> Just (ty, True)
        _ -> Nothing
   in case parts expression [] of
        Just (scheme, pending) ->
          if ownScope
            then directRows ds env scheme pending
            else checkedRows ds env scheme pending
        Nothing -> noRows

checkedRows ds env scheme rows =
  let complete count pending = case pending of
        [] -> count == 0
        (_, eliminate, _) : remaining ->
          count > 0 && eliminate == (count > 1) && complete (count - 1) remaining
      -- In a closed projection every argument binds its own type. The
      -- selected argument is the only substitution needed by the result.
      project selected index result pending = case pending of
        [] -> RowsEnd (Right result)
        (actual, _, value) : rest ->
          rowOperand ds env value actual actual
            (project selected (index + 1) (if index == selected then Just actual else result) rest)
      atom substitutions ty = case ty of
        XVar a -> Just (M.findWithDefault T.compareTyVar ty a substitutions)
        XCon _ [] -> Just ty
        _ -> Nothing
      arrow binder ty = case (binder, ty) of
        (False, XArrow domain range) -> Just (domain, range)
        (True, XForall r bound (XArrow domain (XVar selected))) ->
          let independent = case domain of XVar input -> L.not (T.equalTyVar r input); _ -> True
           in if T.equalTyVar r selected && independent then Just (domain, bound) else Nothing
        _ -> Nothing
      check substitutions ty pending = case pending of
        [] -> RowsEnd (Right (atom substitutions ty))
        (actual, bound, value) : rest -> case ty of
          XForall a XBot body -> case arrow bound body of
            Just (domain, range) ->
              let current = M.insert T.compareTyVar a actual substitutions
               in case atom current domain of
                    Nothing -> noRows
                    Just expected -> rowOperand ds env value actual expected (check current range rest)
            Nothing -> noRows
          _ -> noRows
      ordinary = case wellFormedIn ds (typeEnv env) scheme of
        Left err -> RowsEnd (Left err)
        Right _ -> check M.empty scheme rows
   in case T.projectionTypeLayout scheme of
        Just (width, selected) -> if complete width rows then project selected 0 Nothing rows else ordinary
        Nothing -> ordinary

inferWithConstructors ::
  forall a.
  DataEnv ->
  XEnv ->
  (XName -> Maybe (Either String a, VariableInstantiation)) ->
  (String -> Maybe ([XType] -> Either String XType)) ->
  XTerm ->
  Either String XType
inferWithConstructors ds env applications constructors term =
  inferWithSpineMode False ds env applications constructors term

-- Callers that supply their own variable admissions retain the original
-- fallback to those admissions when the generic row check does not apply.
inferWithSpineMode ::
  forall a.
  Bool ->
  DataEnv ->
  XEnv ->
  (XName -> Maybe (Either String a, VariableInstantiation)) ->
  (String -> Maybe ([XType] -> Either String XType)) ->
  XTerm ->
  Either String XType
inferWithSpineMode ownScope ds env applications constructors term =
  let admit name = case applications name of
        Nothing -> Nothing
        Just (valid, choices) -> Just (fmap (\_ -> ()) valid, choices)
   in checkSteps ds (Visit (Scope env ownScope admit constructors) term Complete)

-- The lookup tables are lazy and shared within one scope. A caller's
-- admissions are retained across applications, never across a binder.
data Scope = Scope XEnv Bool
    (XName -> Maybe (Either String (), VariableInstantiation))
    (String -> Maybe ([XType] -> Either String XType))

localScope :: DataEnv -> XEnv -> Scope
localScope ds env = Scope env True (scopeApplications ds env) (scopeConstructors ds env)

-- Store only the state needed after a child succeeds. The argument
-- must be checked before inspecting the function type, even for an
-- apparent non-function. A failure returns without touching the suffix.
data Pending
  = Complete
  | Argument Scope XTerm Pending
  | Apply XType Pending
  | InstantiateType XEnv XComputation Pending
  | Arrow XType Pending
  | Quantify XTyVar XType Pending
  | Bind XEnv XName XTerm Pending
  | Recur XEnv XType [(XName, XType, XTerm)] XTerm Pending
  | Scrutinee XEnv XType [XAlternative] Pending
  | Alternative XEnv XType XType (Map String XType) [XAlternative] Pending
  | CheckRow Scope XType (ApplicationRows XTerm) Step Pending

data Step
  = Visit Scope XTerm Pending
  | ReturnType XType Pending
  | Failure String

fromResult :: Pending -> Either String XType -> Step
fromResult pending result = case result of
  Left err -> Failure err
  Right ty -> ReturnType ty pending

nextRow :: DataEnv -> Scope -> ApplicationRows XTerm -> Step -> Pending -> Step
nextRow ds scope rows fallback pending = case rows of
  RowsEnd result -> case result of
    Left err -> Failure err
    Right Nothing -> fallback
    Right (Just ty) -> ReturnType ty pending
  Operand value expected rest ->
    childStep ds scope value (CheckRow scope expected rest fallback pending)

nextBinding :: DataEnv -> XEnv -> [(XName, XType, XTerm)] -> XTerm -> Pending -> Step
nextBinding ds env bindings body pending = case bindings of
  [] -> localStep ds env body pending
  (_, expected, rhs) : rest -> localStep ds env rhs (Recur env expected rest body pending)

caseScope :: DataEnv -> XEnv -> XType -> XType -> [XAlternative] -> Either String (Map String XType)
caseScope ds env st result alternatives = do
  termType ds (typeEnv env) result
  owner <- D.checkAlternatives ds (L.map shape alternatives)
  caseParameters ds st owner

nextAlternative ::
  DataEnv -> XEnv -> XType -> XType -> Map String XType -> [XAlternative] -> Pending -> Step
nextAlternative ds env st result parameters alternatives pending = case alternatives of
  [] -> ReturnType result pending
  XAlternative pat body : rest -> case alternativeScope ds env st parameters pat of
    Left err -> Failure err
    Right inner ->
      localStep ds inner body (Alternative env st result parameters rest pending)

-- Consecutive binders need only the environment. Construct the two
-- lookup tables only for a term that might actually use them.
localStep :: DataEnv -> XEnv -> XTerm -> Pending -> Step
localStep ds env term pending = case term of
  XAbs name ty body -> case termType ds (typeEnv env) ty of
    Left err -> Failure err
    Right _ ->
      if M.member X.compareName name (termEnv env)
        then Failure "term binder already in scope"
        else
          let terms = M.insert X.compareName name ty (termEnv env)
           in seq terms (localStep ds (XEnv (typeEnv env) terms) body (Arrow ty pending))
  XTypeAbs a bound body -> case fresh (typeEnv env) a of
    Left err -> Failure err
    Right _ -> case wellFormedIn ds (typeEnv env) bound of
      Left err -> Failure err
      Right _ ->
        let types = M.insert T.compareTyVar a bound (typeEnv env)
         in seq types (localStep ds (XEnv types (termEnv env)) body (Quantify a bound pending))
  XLet name rhs body ->
    if M.member X.compareName name (termEnv env)
      then Failure "term binder already in scope"
      else localStep ds env rhs (Bind env name body pending)
  XVarTerm x -> variableStep env x pending
  XIntTerm _ -> ReturnType (XCon "Int" []) pending
  _ -> Visit (localScope ds env) term pending

variableStep :: XEnv -> XName -> Pending -> Step
variableStep env x pending = case M.lookup X.compareName x (termEnv env) of
  Nothing -> Failure ("unbound term variable " ++ X.nameHint x)
  Just t -> ReturnType t pending

-- Atomic children can immediately return a type. A binder starts
-- a local scope even if its parent used caller-provided admissions.
childStep :: DataEnv -> Scope -> XTerm -> Pending -> Step
childStep ds scope@(Scope env _ _ _) term pending = case term of
  XVarTerm name -> variableStep env name pending
  XIntTerm _ -> ReturnType (XCon "Int" []) pending
  XBoolTerm _ -> ReturnType (XCon "Bool" []) pending
  XAbs _ _ _ -> localStep ds env term pending
  XTypeAbs _ _ _ -> localStep ds env term pending
  XLet _ _ _ -> localStep ds env term pending
  _ -> Visit scope term pending

checkSteps :: DataEnv -> Step -> Either String XType
checkSteps ds step = case step of
  Failure err -> Left err
  ReturnType ty pending -> case pending of
    Complete -> Right ty
    Argument scope a rest -> checkSteps ds (childStep ds scope a (Apply ty rest))
    Apply ft rest -> case ft of
      XArrow domain result ->
        if T.alphaEq domain ty
          then checkSteps ds (ReturnType result rest)
          else Left "application type mismatch"
      _ -> Left "application of a non-function"
    InstantiateType env p rest -> checkSteps ds (fromResult rest (checkComputationScoped ds (typeEnv env) p ty))
    Arrow arg rest ->
      let result = XArrow arg ty in seq result (checkSteps ds (ReturnType result rest))
    Quantify a bound rest ->
      let result = XForall a bound ty in seq result (checkSteps ds (ReturnType result rest))
    Bind env name body rest ->
      let terms = M.insert X.compareName name ty (termEnv env)
       in seq terms (checkSteps ds (localStep ds (XEnv (typeEnv env) terms) body rest))
    Recur env expected bindings body rest ->
      if T.alphaEq expected ty
        then checkSteps ds (nextBinding ds env bindings body rest)
        else Left "recursive definition does not have its declared type"
    Scrutinee env result alternatives rest -> case caseScope ds env ty result alternatives of
      Left err -> Left err
      Right parameters -> checkSteps ds (nextAlternative ds env ty result parameters alternatives rest)
    Alternative env st result parameters alternatives rest ->
      if T.alphaEq ty result
        then checkSteps ds (nextAlternative ds env st result parameters alternatives rest)
        else Left "case alternative result type mismatch"
    CheckRow scope expected rows fallback rest ->
      if T.alphaEq expected ty
        then checkSteps ds (nextRow ds scope rows fallback rest)
        else Left "application type mismatch"
  Visit scope@(Scope env ownScope applications constructors) term pending -> case term of
    XVarTerm x -> checkSteps ds (variableStep env x pending)
    XAbs _ _ _ -> checkSteps ds (localStep ds env term pending)
    XApp f a ->
      let ordinary = childStep ds scope f (Argument scope a pending)
       in case f of
            XTypeApp _ _ -> checkSteps ds (nextRow ds scope (applicationRows ownScope ds env term) ordinary pending)
            _ -> checkSteps ds ordinary
    XInstantiationSpine name rows -> case M.lookup X.compareName name (termEnv env) of
      Nothing -> Left ("unbound term variable " ++ X.nameHint name)
      Just scheme ->
        if L.all (\(_, _, operand) -> X.plainSpineOperand operand) rows
          then
            let inputs = L.map (\(tag, result, operand) -> (XCon tag [], result, operand)) rows
                expanded = Visit scope (X.expandInstantiationSpine name rows) pending
             in checkSteps ds (nextRow ds scope (checkedRows ds env scheme inputs) expanded pending)
          else Left "instantiation spine operand contains a proof"
    XTypeAbs _ _ _ -> checkSteps ds (localStep ds env term pending)
    XTypeApp t p -> case t of
      XVarTerm name -> case applications name of
        Nothing -> Left ("unbound term variable " ++ X.nameHint name)
        Just (valid, choices) ->
          checkSteps ds (fromResult pending (checkedVariableApplication ds (typeEnv env) valid choices p))
      _ -> checkSteps ds (childStep ds scope t (InstantiateType env p pending))
    XLet _ _ _ -> checkSteps ds (localStep ds env term pending)
    XLetRec bindings body -> case recursiveScope ds env bindings of
      Left err -> Left err
      Right inner -> checkSteps ds (nextBinding ds inner bindings body pending)
    XCase scrutinee result alternatives ->
      checkSteps ds (childStep ds scope scrutinee (Scrutinee env result alternatives pending))
    XIntTerm _ -> checkSteps ds (ReturnType (XCon "Int" []) pending)
    XBoolTerm _ -> checkSteps ds (ReturnType (XCon "Bool" []) pending)
    XProjection rows selected ->
      checkSteps ds (fromResult pending (inferProjection env rows selected))
    XDoubleTerm n ->
      if andInt (doubleToBits n) 9218868437227405312 /= 9218868437227405312
        then checkSteps ds (ReturnType (XCon "Double" []) pending)
        else Left "non-finite Double literal"
    XStringTerm value ->
      if validScalars value 0
        then checkSteps ds (ReturnType (XCon "String" []) pending)
        else Left "invalid Unicode scalar in string literal"
    XPrimitive p arguments ->
      checkSteps ds (fromResult pending (inferPrimitive ds env p arguments))
    XConstructor c arguments -> case D.requireConstructor c (constructors c) of
      Left err -> Left err
      Right instantiate -> checkSteps ds (fromResult pending (instantiate arguments))
    XWithData _ _ -> Left "data declarations must be at the outermost level"

inferProjection :: XEnv -> [(XName, XTyVar, Maybe XTyVar)] -> XName -> Either String XType
inferProjection env rows selected = do
  let binder (names, types) (n, a, result) = do
        ensure (L.not (M.member X.compareName n names)) "term binder already in scope"
        fresh types a
        let domain = M.insert T.compareTyVar a XBot types
        scope <- case result of
          Nothing -> Right domain
          Just r -> do fresh domain r; Right (M.insert T.compareTyVar r XBot domain)
        Right (M.insert X.compareName n XBot names, scope)
  _ <- L.foldM binder (termEnv env, typeEnv env) rows
  fmap L.fst (X.projectionParts rows selected)

inferPrimitive :: DataEnv -> XEnv -> Primitive -> [XType] -> Either String XType
inferPrimitive ds env p arguments =
  case P.primitiveSignature p of
    (parameters, signature) -> case arguments of
      [] -> closedPrimitiveType p
      _ -> do
        ensure
          (L.length arguments == L.length parameters)
          "primitive type argument arity mismatch"
        actualKinds <- L.mapM (T.kindOf ds (typeEnv env)) arguments
        ensure
          (X.equalList eqKind actualKinds (L.map L.snd parameters))
          "primitive type argument kind mismatch"
        T.instantiateField
          (M.fromList compareString (L.zip (L.map L.fst parameters) arguments))
          signature

inferLetBinding :: DataEnv -> XEnv -> XName -> XTerm -> Either String XType
inferLetBinding ds env name rhs = do
  ensure (L.not (M.member X.compareName name (termEnv env))) "term binder already in scope"
  inferIn ds env rhs

data SpineFrame = ArrowFrame XType | ForallFrame XTyVar XType

wrapSpineFrames :: [SpineFrame] -> XType -> XType
wrapSpineFrames revFrames result = case revFrames of
  [] -> result
  frame : rest ->
    let wrapped = case frame of
          ArrowFrame arg -> XArrow arg result
          ForallFrame a bound -> XForall a bound result
     in seq wrapped (wrapSpineFrames rest wrapped)

inferSpine :: DataEnv -> XEnv -> [SpineFrame] -> XTerm -> Either String XType
inferSpine ds env revFrames source =
  case inferIn ds env source of
    Left err -> Left err
    Right ty -> case revFrames of
      [] -> Right ty
      _ -> let wrapped = wrapSpineFrames revFrames ty in seq wrapped (Right wrapped)

inferRecursiveScope :: DataEnv -> XEnv -> [(XName, XType, XTerm)] -> Either String XEnv
inferRecursiveScope ds env bindings = do
  scope <- recursiveScope ds env bindings
  L.mapM (checkBinding ds scope) bindings
  Right scope

recursiveScope :: DataEnv -> XEnv -> [(XName, XType, XTerm)] -> Either String XEnv
recursiveScope ds env bindings =
  case bindings of
    [] -> Right env
    _ -> do
      let names = L.map bindingName bindings
      ensure (uniqueNames names) "duplicate recursive binder"
      ensure
        (L.not (L.any (\n -> M.member X.compareName n (termEnv env)) names))
        "recursive binder already in scope"
      L.mapM (\b -> termType ds (typeEnv env) (bindingType b)) bindings
      let nextTerms = M.union X.compareName (M.fromList X.compareName (L.map bindingPair bindings)) (termEnv env)
      let scope = XEnv (typeEnv env) nextTerms
      seq nextTerms (Right scope)

-- Capture only the outer declaration spine during its independent check.
-- RHS checks use inferIn, so their local bindings never become exports.
-- Fragment-shape/closed-export requirements remain a separate result: an
-- arbitrary valid closed term must not be rejected by Checked.check merely
-- because it is not a linkable declaration fragment.
-- Walk both outer spines with direct tail recursion (no Either.(>>=)) so
-- arbitrarily deep checked declaration spines run in O(1) native stack.
reverseAppendEntries :: [(XName, XType)] -> [(XName, XType)] -> [(XName, XType)]
reverseAppendEntries entries rev = case entries of
  [] -> rev
  entry : rest -> reverseAppendEntries rest (entry : rev)

prependEntry ::
  XName ->
  XType ->
  Either String [(XName, XType)] ->
  Either String [(XName, XType)]
prependEntry name ty acc = case acc of
  Left err -> Left err
  Right rev ->
    if S.null (T.freeVars ty)
      then Right ((name, ty) : rev)
      else Left "inference binding has an open type"

prependReversedEntries ::
  [(XName, XType)] ->
  Either String [(XName, XType)] ->
  Either String [(XName, XType)]
prependReversedEntries entries acc = case acc of
  Left err -> Left err
  Right rev ->
    if L.all (\entry -> S.null (T.freeVars (L.snd entry))) entries
      then let nextRev = reverseAppendEntries entries rev in seq nextRev (Right nextRev)
      else Left "inference binding has an open type"

inferDeclarationSpineLoop ::
  DataEnv ->
  XEnv ->
  Either String [(XName, XType)] ->
  XTerm ->
  Either String (XType, Either String [(XName, XType)])
inferDeclarationSpineLoop ds env acc source = case source of
  XLet name rhs body ->
    case inferLetBinding ds env name rhs of
      Left err -> Left err
      Right ty ->
        let nextTerms = M.insert X.compareName name ty (termEnv env)
            nextAcc = prependEntry name ty acc
         in seq
              nextTerms
              ( seq
                  nextAcc
                  (inferDeclarationSpineLoop ds (XEnv (typeEnv env) nextTerms) nextAcc body)
              )
  XLetRec bindings body ->
    case inferRecursiveScope ds env bindings of
      Left err -> Left err
      Right scope ->
        case bindings of
          [] -> inferDeclarationSpineLoop ds scope acc body
          _ ->
            let nextAcc = prependReversedEntries (L.map bindingPair bindings) acc
             in seq nextAcc (inferDeclarationSpineLoop ds scope nextAcc body)
  _ ->
    case inferIn ds env source of
      Left err -> Left err
      Right ty ->
        let inventory = case acc of
              Left err -> Left err
              Right rev -> case source of
                XConstructor name [] ->
                  if eqString name "()"
                    then Right (L.reverse rev)
                    else Left "invalid inference fragment: expected declarations ending in ()"
                _ -> Left "invalid inference fragment: expected declarations ending in ()"
         in Right (ty, inventory)

inferDeclarationSpine ::
  DataEnv ->
  XEnv ->
  XTerm ->
  Either String (XType, Either String [(XName, XType)])
inferDeclarationSpine ds env source = inferDeclarationSpineLoop ds env (Right []) source

wrapParameterTypes :: [XType] -> XType -> XType
wrapParameterTypes revParams result = case revParams of
  [] -> result
  arg : rest -> wrapParameterTypes rest (XArrow arg result)

inferParameterSpineLoop ::
  DataEnv ->
  XEnv ->
  [XType] ->
  XTerm ->
  Either String (XType, Either String [(XName, XType)])
inferParameterSpineLoop ds env revParams source = case source of
  XAbs name ty body ->
    case termType ds (typeEnv env) ty of
      Left err -> Left err
      Right _ ->
        if M.member X.compareName name (termEnv env)
          then Left "term binder already in scope"
          else
            let nextTerms = M.insert X.compareName name ty (termEnv env)
                nextParams = ty : revParams
             in seq
                  nextTerms
                  (inferParameterSpineLoop ds (XEnv (typeEnv env) nextTerms) nextParams body)
  _ ->
    case inferDeclarationSpine ds env source of
      Left err -> Left err
      Right (ty, inventory) -> Right (wrapParameterTypes revParams ty, inventory)

inferParameterSpine ::
  DataEnv ->
  XEnv ->
  XTerm ->
  Either String (XType, Either String [(XName, XType)])
inferParameterSpine ds env source = inferParameterSpineLoop ds env [] source

checkClosedWithBindings ::
  XTerm ->
  Either String (XType, Either String [(XName, XType)])
checkClosedWithBindings source = case source of
  XWithData declarations body -> do
    ds <- D.validateDeclarations declarations
    inferParameterSpine ds emptyEnv body
  _ -> inferParameterSpine D.emptyDataEnv emptyEnv source

validScalars :: String -> Int -> Bool
validScalars text i =
  if (i >= stringLength text)
    then True
    else
      let c = stringCodeAt text i
       in (((c < 55296) || (c > 57343)) && validScalars text (i + 1))

bindingName (n, _, _) = n

bindingType (_, t, _) = t

bindingPair (n, t, _) = (n, t)

uniqueNames :: [XName] -> Bool
uniqueNames ns = (L.length ns == S.size (S.fromList X.compareName ns))

checkBinding :: DataEnv -> XEnv -> (XName, XType, XTerm) -> Either String ()
checkBinding ds env (_, expected, rhs) =
  do
    actual <- inferIn ds env rhs
    ensure (T.alphaEq expected actual) "recursive definition does not have its declared type"

shape (XAlternative (XConstructorPattern c ns) _) = (Just c, L.length ns)
shape (XAlternative (XDefaultPattern _) _) = (Nothing, 0)

caseParameters :: DataEnv -> XType -> Maybe DataDecl -> Either String (Map String XType)
caseParameters ds st Nothing = Right M.empty
caseParameters ds st (Just d) =
  case st of
    XCon c args ->
      if eqString c (D.datatypeName d)
        then do
          D.checkArity ds c (L.length args)
          return (M.fromList compareString (L.zip (D.datatypeParameters d) args))
        else Left "case scrutinee has the wrong data type"
    _ -> Left "case scrutinee has the wrong data type"

checkAlternative ::
  DataEnv ->
  XEnv ->
  XType ->
  XType ->
  Map String XType ->
  XAlternative ->
  Either String ()
checkAlternative ds env st result parameters (XAlternative pat body) = do
  scope <- alternativeScope ds env st parameters pat
  bt <- inferIn ds scope body
  ensure (T.alphaEq bt result) "case alternative result type mismatch"

-- A wildcard extends neither the term scope nor the type scope.
alternativeScope :: DataEnv -> XEnv -> XType -> Map String XType -> XPattern -> Either String XEnv
alternativeScope ds env st parameters pat = case pat of
  XDefaultPattern Nothing -> Right env
  _ -> do
    let names = X.patternNames pat
    ensure (uniqueNames names) "duplicate pattern variable"
    ensure
      (L.not (L.any (\n -> M.member X.compareName n (termEnv env)) names))
      "pattern binder already in scope"
    bindings <- patternBindings ds st parameters pat
    Right (XEnv (typeEnv env) (M.union X.compareName (M.fromList X.compareName bindings) (termEnv env)))

patternBindings ::
  DataEnv ->
  XType ->
  Map String XType ->
  XPattern ->
  Either String [(XName, XType)]
patternBindings ds st parameters (XDefaultPattern n) =
  Right (L.map (\x -> (x, st)) (L.maybeToList n))
patternBindings ds st parameters (XConstructorPattern c ns) =
  do
    boundValueShared2 <- D.lookupConstructor ds c
    case boundValueShared2 of
      (d, ctor) ->
        do
          fields <- L.mapM (T.instantiateField parameters) (D.constructorFields ctor)
          return (L.concatMap namedBinding (L.zip ns fields))

namedBinding (Nothing, t) = []
namedBinding (Just n, t) = [(n, t)]

checkClosed :: XTerm -> Either String XType
checkClosed term = infer emptyEnv term

validateTypeEnv :: DataEnv -> Map XTyVar XType -> Either String ()
validateTypeEnv ds env =
  do
    L.mapM (visitTypeEnv ds env S.empty) (M.keys env)
    return ()

visitTypeEnv :: DataEnv -> Map XTyVar XType -> Set XTyVar -> XTyVar -> Either String ()
visitTypeEnv ds env path a =
  if S.member T.compareTyVar a path
    then Left "cyclic type environment"
    else case M.lookup T.compareTyVar a env of
      Nothing -> Left ("unbound variable in type environment: " ++ showInt (T.tyVarId a))
      Just bound ->
        do
          wellFormedIn ds (M.delete T.compareTyVar a env) bound
          L.mapM
            (visitTypeEnv ds env (S.insert T.compareTyVar a path))
            (S.toList (T.freeVars bound))
          return ()
