-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}
{-# LANGUAGE TupleSections #-}

module Bootstrap.ImportedRoot
  ( Compilation,
    fromCheckedWrapper,
    finishCompilation,
    finishSelected,
    fileImports,
    placeholder,
    openIndexed,
    finishNamedImports,
    finishFileImports,
    finishFileImportsIn,
    finishFileImportsWith,
    finishFileImportsWithDeps,
    finishLocalFileImportsWithDeps,
    finishLocalFileImportsAttempt,
    FileImportFailure (..),
    fileImportDiagnostic,
    checkedWrapper,
    inferredType,
    sourceType,
    remove,
    finishLinked,
    materializeImports,
    materializeLinked,
    usedImportSignatures,
  )
where

import qualified Bootstrap.Classes as Classes
import qualified Bootstrap.CompilerCore as Core
import qualified Bootstrap.Constraint as C
import qualified Bootstrap.Data as D
import qualified Bootstrap.Dependency as Dependency
import qualified Bootstrap.Elaborate as E
import qualified Bootstrap.Graph as G
import qualified Bootstrap.Graph.Solver as Solver
import qualified Bootstrap.ImportParameters as Parameters
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Kind as K
import qualified Bootstrap.Map as M
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as S
import Bootstrap.Std
import qualified Bootstrap.Surface as Surface
import Bootstrap.Types
import qualified Bootstrap.X.Check as Check
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as T
import MLF.Primitive

-- The independently checked wrapper has import arrows. Its user result type
-- is stored separately; it is never passed off as an ordinary Compilation.
data Compilation = Compilation Checked.CheckedTerm XType String

checkedWrapper (Compilation checked _ _) = checked

inferredType (Compilation _ ty _) = ty

sourceType (Compilation _ _ rendered) = rendered

-- A grouped crate already carries checked declaration bodies. Its user
-- type is the codomain after exactly the authenticated external binders.
fromCheckedWrapper :: Map String XType -> Checked.CheckedTerm -> Either String Compilation
fromCheckedWrapper signatures checked = do
  let expression = case Checked.term checked of XWithData _ body -> body; body -> body
      consume ty row = case ty of
        XArrow argument answer -> do
          ensure (T.alphaEq argument (snd row)) "checked crate import arrow type mismatch"
          Right answer
        _ -> Left "checked crate import arrow missing"
  _ <- takeParameters (M.toList signatures) expression
  answer <- foldEither consume (Checked.typeOf checked) (M.toList signatures)
  Right (Compilation checked answer (Classes.prettyQualified M.empty answer))

-- The composition constructor accepts actual checked terms only. Requested
-- imports select a verified prefix; they never supply a claimed result type.
finishLinked linked signatures compiled = do
  checked <-
    Checked.finishSpine
      linked
      (map (\key -> (key, C.targetNameHint key)) (M.keys signatures))
      (checkedWrapper compiled)
  ensure
    (T.alphaEq (Checked.typeOf checked) (inferredType compiled))
    "prepared library graft changed the user root type"
  Right checked

importVariableReads source =
  let child = importVariableReads
      join = S.unions X.compareName
   in case source of
        XVarTerm name -> S.singleton name
        XInstantiationSpine n rows -> join (S.singleton n : map (\(_, _, val) -> child val) rows)
        XAbs _ _ body -> child body
        XApp a b -> join [child a, child b]
        XTypeAbs _ _ body -> child body
        XTypeApp body _ -> child body
        XLet _ rhs body -> join [child rhs, child body]
        XLetRec definitions body -> join (child body : map (\(_, _, rhs) -> child rhs) definitions)
        XCase subject _ alternatives -> join (child subject : map (\(XAlternative _ body) -> child body) alternatives)
        XWithData _ body -> child body
        _ -> S.empty

usedImportSignatures signatures compiled = do
  let term = case Checked.term (checkedWrapper compiled) of XWithData _ body -> body; body -> body
  split <- takeParameters (M.toList signatures) term
  let identities = importVariableReads (snd split)
      used =
        S.fromList
          compareString
          ( map
              (\(key, _, _) -> key)
              (filter (\(_, name, _) -> S.member X.compareName name identities) (fst split))
          )
  Right (M.filterWithKey (\key _ -> S.member compareString key used) signatures)

materializeLinked linked signatures compiled = do
  result <-
    Checked.materializeSpine
      linked
      (map (\key -> (key, C.targetNameHint key)) (M.keys signatures))
      (checkedWrapper compiled)
  let remaining = M.filterWithKey (\key _ -> elem eqString key (snd result)) signatures
      expected = foldr (\(_, ty) result -> XArrow ty result) (inferredType compiled) (M.toList remaining)
  ensure (T.alphaEq (Checked.typeOf (fst result)) expected) "materialized import wrapper changed its checked type"
  Right (fst result, remaining)

-- Materialize an independently admitted declaration spine while retaining
-- the exact remaining native import abstraction. All new identities are
-- disjoint, and the resulting wrapper crosses the independent checker again.
materializeImports signatures compiled serial available bodies = do
  let remaining = M.filterWithKey (\key _ -> not (M.member compareString key available)) signatures
  if M.size remaining == M.size signatures
    then Right (checkedWrapper compiled, signatures)
    else do
      let fresh = Separate.freshObject serial (Checked.term (checkedWrapper compiled))
          expression = snd fresh
          declarations = case expression of XWithData ds _ -> ds; _ -> []
          parameters =
            map
              ( \(index, (key, ty)) ->
                  (key, XName index (C.targetNameHint key), ty)
              )
              (zip (range (fst fresh) (advanceIdentity (fst fresh) (M.size remaining) - 1)) (M.toList remaining))
          external = M.fromList compareString (map (\(key, name, ty) -> (key, (name, ty))) parameters)
      inner <- remove signatures (M.union compareString available external) expression
      grafted <- foldEither (\rest spine -> Separate.graft spine rest) inner bodies
      let wrapped = foldr (\(_, name, ty) body -> XAbs name ty body) grafted parameters
          expected = foldr (\(_, ty) result -> XArrow ty result) (inferredType compiled) (M.toList remaining)
      checked <- Checked.check (XWithData declarations wrapped)
      ensure (T.alphaEq (Checked.typeOf checked) expected) "materialized import wrapper changed its checked type"
      Right (checked, remaining)

-- Only the exact prefix emitted by complete class lowering is eligible. In
-- particular a caller cannot turn an arbitrary checked RHS into an import.
parameter (name, mode, rhs) = case (mode, rhs) of
  (CheckRecursive (SAnnotation [] annotation), SChecked checked (SApp (SPrimitive PPanic) (SStringLit message))) -> do
    ensure
      (C.sameType annotation checked && eqString message "unlinked module parameter")
      "direct import parameter is not an authenticated placeholder"
    Right (name, mode, C.desugar rhs)
  _ -> Left "direct import parameter is not an authenticated placeholder"

-- Only prenex bottom-bound schemes with a compound body and all binders
-- present in the canonical traversal order have this direct embedding.
evidenceTemplate datatypes first scheme =
  let nominalRoot body = case body of XCon _ _ -> True; XArrow _ _ -> True; _ -> False
      -- Compare first occurrences in traversal order. Membership is indexed,
      -- but order is still authenticated against the entire quantified prefix.
      canonicalOrder expected seen occurrences = case occurrences of
        [] -> null expected
        v : rest ->
          if IS.member v seen
            then canonicalOrder expected seen rest
            else case expected of
              [] -> False
              next : remaining ->
                v
                  == next
                  && canonicalOrder remaining (IS.insert v seen) rest
      -- Unknown raw type symbols use occurrence arity as a fallback. Only the
      -- authenticated schema can supply one invariant kind for all occurrences.
      kindOf name = case datatypes of DataEnv _ _ kinds -> M.lookup compareString name kinds
      visit names body = case body of
        XVar v -> do
          w <- IM.lookup (T.tyVarId v) names
          Just (XVar w, 0, [], [T.tyVarId v])
        XArrow a b -> do
          (left, n, ks, u) <- visit names a
          (right, m, js, v) <- visit names b
          Just (XArrow left right, 1 + n + m, append ks js, append u v)
        XApply f a -> do
          (x, n, ks, u) <- visit names f
          (y, m, js, v) <- visit names a
          case x of
            XCon _ _ -> Nothing
            _ -> Just (XApply x y, 1 + n + m, append ks js, append u v)
        XCon key xs -> do
          kind <- kindOf key
          rows <- mapM (visit names) xs
          Just (XCon key (map (\(x, _, _, _) -> x) rows), 1 + length xs + sum (map (\(_, n, _, _) -> n) rows), append (if K.eqKind kind Star then [] else [(key, kind)]) (concatMap (\(_, _, ks, _) -> ks) rows), concatMap (\(_, _, _, vs) -> vs) rows)
        _ -> Nothing
      prefix ordinal names order bound t = case t of
        XForall v b body ->
          let id = T.tyVarId v
              w = XTyVar (advanceIdentity first ordinal)
              next = prefix (ordinal + 1) (IM.insert id w names) (id : order) ((w, b) : bound) body
           in if IM.member id names
                then Nothing
                else case b of
                  XBot -> next
                  XBotKind k -> if K.eqKind k Star then Nothing else next
                  _ -> Nothing
        _ ->
          if not (nominalRoot t)
            then Nothing
            else do
              (body, n, kinds, seen) <- visit names t
              if not (canonicalOrder (reverse order) IS.empty seen)
                then Nothing
                else
                  Just (foldl (\ty (v, b) -> XForall v b ty) body bound, ordinal + n, kinds)
   in prefix 0 IM.empty [] [] scheme

tryEvidenceImport admitted datatypes first (key, mode, _) =
  case (M.lookup compareString key admitted, mode) of
    (Just checked, CheckRecursive (SAnnotation [] written)) ->
      if not (C.sameType written (Separate.sourceSchemeIn M.empty False checked))
        then Nothing
        else evidenceTemplate datatypes first checked
    _ -> Nothing

evidenceOnly slots signatures inner =
  let declared refs = IS.fromList (map V.toInt (Dependency.occurrenceGlobalIds (\_ -> refs) inner))
      allReads = Dependency.valueOccurrences True False inner
      values = Dependency.valueOccurrences False False inner
      candidates = IS.difference (declared allReads) (declared values)
      names =
        S.fromList
          compareString
          ( mapMaybe
              ( \ref -> case ref of
                  LexicalRef name -> Just name
                  _ -> Nothing
              )
              values
          )
   in M.fromList
        compareString
        ( mapMaybe
            ( \(slot, p@(name, _)) ->
                if IS.member (V.toInt slot) candidates && not (S.member compareString name names)
                  then Just p
                  else Nothing
            )
            (zip slots signatures)
        )

generate selected =
  generateWith
    C.SeparateEnvironments
    True
    (Parameters.entries selected)
    (Parameters.namedEntries selected)

generateWith = generateIn Nothing

generateIn = generateUsing False

generateUsing compact known memo validateInput slots signatures program =
  mapEither
    (\(constraints, imports, kinds, _) -> (constraints, imports, kinds))
    (generateUsingWithCache compact known memo validateInput slots signatures program)

generateUsingWithCache compact known memo validateInput slots signatures program =
  let validate graph = if validateInput then G.validateGraph graph else Right ()
   in case program of
        SClassProgram _ _ _ _ -> Left "class declarations must be translated before constraint generation"
        SProgram declarations expression -> do
          -- Keep validation before inspection, including every unused user RHS.
          datatypes <- case known of
            Nothing -> D.validateDeclarations declarations
            Just _ -> mapEither Open.dataEnvironment (Open.environmentUsing known declarations)
          lowered <- Surface.lowerExpression expression
          C.validateAnnotations datatypes lowered
          if null signatures
            then do
              result <- C.startGenerationWithCacheUsing True memo (C.build datatypes M.empty Nothing M.empty (C.desugar lowered))
              case result of
                (typed, C.Generation graph equalities steps, cache) -> do
                  validate graph
                  Right (Constraints graph typed (reverse equalities) (reverse steps), [], [], cache)
            else case Parameters.prefix lowered of
              Just (ids, parameters, inner) -> do
                ensure
                  (case ids of Nothing -> True; Just actual -> Parameters.matchesPrefix actual slots)
                  "direct import declaration inventory mismatch"
                ensure
                  (eqList eqString (map (\(name, _, _) -> name) parameters) (map fst signatures))
                  "direct import parameter inventory mismatch"
                traverseEither
                  ( \(_, ty) ->
                      ensure
                        (S.null (T.freeVars ty))
                        "direct import contract is not closed"
                  )
                  signatures
                definitions <- traverseEither parameter parameters
                let admitted = case (compact, ids) of (True, Just actual) -> evidenceOnly actual signatures inner; _ -> M.empty
                result <- C.startImportedGenerationWithCacheUsing True memo datatypes ids (tryEvidenceImport admitted datatypes) definitions (C.desugar inner)
                case result of
                  ((typed, imports, allocated), C.Generation graph equalities steps, cache) -> do
                    validate graph
                    Right (Constraints graph typed (reverse equalities) (reverse steps), imports, allocated, cache)
              _ -> Left "direct import parameters are missing from lowered root"

finishCompilation ::
  Map String XType ->
  (SProgram, Map String String) ->
  Either CompileError Compilation
finishCompilation signatures = finishSelected (Parameters.namedImports signatures)

finishSelected selected = finishUsing (generate selected) (Parameters.namedEntries selected)

verifyImportedParameter types (imported, (stable, expected)) =
  let verify key name actual = do
        ensure (eqString key stable) "direct import contract disappeared"
        ensure (T.alphaEq actual expected) ("direct import declaration changed its contract: " ++ key)
        Right (name, expected)
   in case imported of
        C.ImportedGraph key name source -> verify key name (E.schemeTypeIn types source)
        C.ImportedEvidence key name actual -> verify key name actual

finishUsing = finishUsingChecked Checked.check

finishUsingChecked = finishUsingSolver C.solvePreparedPretty

finishUsingSolver solveConstraints check generateInputs signatures lowered =
  finishUsingCachedSolver
    (\_ -> solveConstraints)
    check
    (\program -> mapEither (\(c, i, k) -> (c, i, k, C.NoFlushCache)) (generateInputs program))
    signatures
    lowered

finishUsingCachedSolver = finishUsingCachedSolverHandling CompileError (CompileError Resolution E.nonGroundEvidenceMessage) False

finishUsingCachedSolverHandling issue nonGround groundOnly solveConstraints check generateInputs signatures (program, names) = case program of
  SClassProgram _ _ _ _ -> Left (issue Inference "class translation did not produce a core program")
  SProgram declarations _ -> do
    generated <- mapLeft (issue Inference) (generateInputs program)
    let constraints = case generated of (value, _, _, _) -> value
        imports = case generated of (_, value, _, _) -> value
        kinds = case generated of (_, _, value, _) -> value
        cache = case generated of (_, _, _, value) -> value
    solved <- mapLeft (issue Inference) (solveConstraints cache constraints)
    let graph = Solver.solverGraph solved; types = E.prepareValidatedSolvedTypes solved
    -- Check each declaration, including unused parameters, against the exact
    -- authenticated target contract after solving. Poly is intentionally the
    -- same binding form as buildRecursive, not declared-field provenance.
    parameters <-
      mapLeft
        (issue Verification)
        ( do
            ensure (length imports == length signatures) "direct import contract disappeared"
            traverseEither (verifyImportedParameter types) (zip imports signatures)
        )
    let datatypes =
          if null kinds
            then E.graphDatatypes graph
            else
              D.withKinds (append kinds (mapMaybe E.nodeConstructorKind (IM.elems (G.nodes graph))))
    (checked, userType) <-
      Core.finishCheckedRootHandling
        issue
        nonGround
        groundOnly
        types
        datatypes
        constraints
        solved
        declarations
        parameters
        check
        "direct import elaboration changed the inferred type"
        "direct import elaboration changed source erasure"
    Right (Compilation checked userType (Classes.prettyQualified names userType))

-- The file-unit caller has the consumer-local slots along with each independent
-- certificate. Only the exact lowering-owned group is eligible.
fileImports rows (program, _) = case program of
  SProgram _ expression -> case Parameters.prefix expression of
    Just (Just ids, definitions, _) ->
      let ordered = sortBy (\(_, a, _) (_, b, _) -> compareString a b) rows
          signatures = map (\(_, name, ty) -> (name, ty)) ordered
          slots = map (\(i, _, ty) -> (i, ty)) ordered
       in do
            ensure
              ( not (null rows)
                  && Parameters.matchesPrefix ids slots
                  && eqList eqString (map (\(n, _, _) -> n) definitions) (map fst signatures)
              )
              "file import prefix inventory mismatch"
            traverseEither parameter definitions
            Right (slots, signatures)
    _ -> Left "file import prefix is not indexed"
  _ -> Left "file import prefix needs a class-lowered program"

-- Only constructed by the indexed lowering branch. Never reinterpret a
-- user-supplied letrec as evidence, even if its binder names look right.
placeholder name scheme =
  let ty = Separate.sourceSchemeIn M.empty False scheme
   in (name, CheckRecursive (SAnnotation [] ty), SChecked ty (SApp (SPrimitive PPanic) (SStringLit "unlinked module parameter")))

-- A plain indexed body has no managed class translation. All its binders
-- are freshly constructed from the ordered contracts. The independent
-- checker sees the same complete environment, including unused imports.
openIndexed deps groundOnly environment parameters declarations inner = do
  env <- Open.environmentUsing (Just environment) declarations
  let ds = Open.dataEnvironment env
      ids = map (\(slot, _, _) -> slot) parameters
      signatures = map (\(_, key, ty) -> (key, ty)) parameters
      -- These contracts already passed indexed selection. Only a value
      -- read needs a graph binder. Exclude both reference forms without
      -- expanding the candidate environments at every wanted again.
      values = Dependency.valueOccurrences False False inner
      slots = IS.fromList (map V.toInt (Dependency.occurrenceGlobalIds (\_ -> values) inner))
      lexical ref = case ref of
        LexicalRef name -> Just name
        _ -> Nothing
      names = S.fromList compareString (mapMaybe lexical values)
      -- Index all names, including ordinary value reads. A collision
      -- must not silently discard either contract before generation.
      contracts = M.fromList compareString (map (\row@(_, key, _) -> (key, row)) parameters)
      valid seen rows = case rows of
        [] -> True
        (slot, _, ty) : rest ->
          let i = V.toInt slot
           in if i < 0 || IS.member i seen
                then False
                else case T.closedKindIn ds M.empty ty of
                  Just Star ->
                    let next = IS.insert i seen
                     in seq next (valid next rest)
                  _ -> False
      definition (_, key, scheme) = case placeholder key scheme of
        (_, mode, rhs) -> (key, mode, C.desugar rhs)
      select first (key, _, _) = case M.lookup compareString key contracts of
        Nothing -> Nothing
        Just (slot, _, checked) ->
          if IS.member (V.toInt slot) slots || S.member compareString key names
            then Nothing
            else evidenceTemplate ds first checked
      issue _ reason = reason
  ensure (Surface.surfaceCore inner && valid IS.empty parameters) "indexed import requires ordinary validation"
  ensure (M.size contracts == length parameters) "duplicate indexed import name"
  C.validateAnnotations ds inner
  ((_, imports, kinds), constraints, solved) <-
    C.startAndSolveImportedGenerationWithCacheUsing True deps ds (Just ids) select (map definition parameters) (C.desugar inner)
  let types = E.prepareValidatedSolvedTypes solved
      final = Solver.solverGraph solved
      datatypes =
        if null kinds
          then E.graphDatatypes final
          else D.withKinds (append kinds (mapMaybe E.nodeConstructorKind (IM.elems (G.nodes final))))
  checked <- traverseEither (verifyImportedParameter types) (zip imports signatures)
  ensure (length checked == length signatures) "incomplete indexed imports"
  (body, expected, source) <- Core.elaborateRootHandling issue E.nonGroundEvidenceMessage groundOnly types datatypes constraints solved checked
  -- Check before removing the empty recursive scope. The closed wrapper
  -- would add identical outer arrows, CLams and names to both sides.
  let globals = M.fromList X.compareName checked
  ensure (M.size globals == length checked) "overlapping indexed parameters"
  -- The type environment is empty. Validate globals in checker order
  -- without retaining a pending Either continuation for each import.
  let checkGlobals types' = case types' of
        [] -> Right ()
        ty : rest -> case Check.termType ds M.empty ty of
          Left reason -> Left reason
          Right () -> checkGlobals rest
  checkGlobals (M.elems globals)
  actual <- Check.inferIn ds (XEnv M.empty globals) body
  ensure (T.alphaEq actual expected) "direct import elaboration changed the inferred type"
  ensure (X.equalErased (X.erase body) source) "direct import elaboration changed source erasure"
  implementation <- removeEmptyGroup body
  Right (declarations, checked, implementation)

-- Named scripts use the same checked external schemes but carry no
-- declaration slots. Only the lowering-owned, unindexed prefix is eligible.
-- Generation checks every name, closed scheme and parameter definition.
finishNamedImports signatures lowered = case lowered of
  (SProgram _ (SLetRec _ _), _) ->
    if M.null signatures
      then Left "named imports require a nonempty prefix"
      else
        -- Keep the ordinary application rules. File-specific shortcuts can
        -- change the type applications printed by the script CLI.
        mapLeft fileImportDiagnostic (finishFileImportsUsing False False Nothing C.SeparateEnvironments ([], M.toList signatures) lowered)
  _ -> Left "named imports require an unindexed parameter prefix"

finishFileImports = finishFileImportsIn Nothing

-- Graph allocation order can occur in a later type or evidence error. Replay
-- the entire checked file wrapper on rejection, through its original order.
finishFileImportsIn = finishFileImportsWith False

data FileImportFailure = FileImportFailure String | NonGroundLocalEvidence

fileImportDiagnostic reason = case reason of
  FileImportFailure diagnostic -> diagnostic
  NonGroundLocalEvidence -> Core.prettyError (CompileError Resolution E.nonGroundEvidenceMessage)

finishFileImportsWith = finishFileImportsWithDeps NoFunDeps

finishFileImportsWithDeps deps groundOnly known inputs lowered =
  let retry attempt next = case attempt of Right result -> Right result; Left _ -> next
   in mapLeft fileImportDiagnostic (selectFileImports deps retry groundOnly known inputs lowered)

-- Only a ground-only local trial can decline after its authenticated
-- imports have been checked. The caller replays the original source.
-- All other errors still retry in the original graph allocation order.
retryFileImport attempt next = case attempt of
  Right result -> Right result
  Left NonGroundLocalEvidence -> Left NonGroundLocalEvidence
  Left (FileImportFailure _) -> next

finishLocalFileImportsAttempt = finishLocalFileImportsWithDeps NoFunDeps

finishLocalFileImportsWithDeps deps = selectFileImports deps retryFileImport True

selectFileImports deps retry groundOnly known inputs lowered =
  let run compact memo = finishFileImportsUsing groundOnly compact known (C.withFunDeps deps memo) inputs lowered
      batches = C.BatchedEnvironments emptyScopeOwnerTable
      original = retry (run False batches) (run False (C.SharedEnvironments emptyScopeOwnerTable))
   in case known of
        Nothing -> original
        Just _ -> retry (run True batches) original

finishFileImportsUsing groundOnly compact known memo (slots, signatures) lowered = do
  let check = case known of Nothing -> Checked.check; Just env -> Open.checkClosedIn env
      issue phase reason = FileImportFailure (Core.prettyError (CompileError phase reason))
  result <-
    finishUsingCachedSolverHandling
      issue
      NonGroundLocalEvidence
      groundOnly
      (C.solveFileConstraintsWithDeps (C.memoFunDeps memo) True)
      check
      (generateUsingWithCache compact known memo False slots signatures)
      signatures
      lowered
  let parts = case Checked.term (checkedWrapper result) of
        XWithData ds body -> (ds, body)
        body -> ([], body)
  (parameters, inner) <- mapLeft FileImportFailure (takeParameters signatures (snd parts))
  implementation <- mapLeft FileImportFailure (removeEmptyGroup inner)
  Right (fst parts, map (\(_, name, ty) -> (name, ty)) parameters, implementation)

-- Strip exactly the authenticated prefix. splitParameters would also consume
-- a user's returned lambda. Zero imports preserve every user-owned binder.
takeParameters signatures term = case signatures of
  [] -> Right ([], term)
  (key, expected) : rest -> case term of
    XAbs name actual body -> do
      ensure
        (eqString (X.nameHint name) (C.targetNameHint key) && T.alphaEq expected actual)
        ("direct import wrapper mismatch: " ++ key)
      next <- takeParameters rest body
      Right ((key, name, actual) : fst next, snd next)
    _ -> Left "direct import wrapper lost a parameter"

removeEmptyGroup :: XTerm -> Either String XTerm
removeEmptyGroup term = case term of
  XTypeAbs variable bound body -> mapEither (XTypeAbs variable bound) (removeEmptyGroup body)
  XTypeApp body proof -> mapEither (\value -> XTypeApp value proof) (removeEmptyGroup body)
  XLetRec [] body -> Right body
  _ -> Left "direct import elaboration lost its empty scope wrapper"

bindsImport parameters term =
  let member = \name -> IS.member (X.nameId name) parameters
      child = bindsImport parameters
   in case term of
        XAbs name _ body -> member name || child body
        XApp a b -> child a || child b
        XTypeAbs _ _ body -> child body
        XTypeApp body _ -> child body
        XLet name rhs body -> member name || child rhs || child body
        XLetRec definitions body -> any (\(name, _, rhs) -> member name || child rhs) definitions || child body
        XCase subject _ alternatives ->
          child subject
            || any
              (\(XAlternative pattern body) -> any member (X.patternNames pattern) || child body)
              alternatives
        XWithData _ body -> child body
        _ -> False

remove :: Map String XType -> Map String (XName, XType) -> XTerm -> Either String XTerm
remove signatures available expression = do
  let term = case expression of XWithData _ body -> body; _ -> expression
  let hints = map C.targetNameHint (M.keys signatures)
  ensure (length hints == length (nubBy eqString hints)) "direct import source hints are ambiguous"
  split <- takeParameters (M.toList signatures) term
  let parameters = fst split
      parameterNames = map (\(_, name, _) -> name) parameters
      identities = Separate.termIdentities expression IS.empty
  ensure
    (length parameterNames == length (nubBy X.equalName parameterNames))
    "direct import wrapper reused a binder identity"
  replacements <-
    traverseEither
      ( \(key, name, actual) ->
          case M.lookup compareString key available of
            Nothing -> Left ("missing direct import symbol: " ++ key)
            Just (exported, expected) -> do
              ensure (T.alphaEq actual expected) ("direct import symbol type mismatch: " ++ key)
              ensure
                (not (IS.member (X.nameId exported) identities))
                ("direct import substitution would capture an identity: " ++ key)
              Right (name, exported)
      )
      parameters
  body <- if M.null signatures then Right (snd split) else removeEmptyGroup (snd split)
  ensure
    (not (bindsImport (IS.fromList (map X.nameId parameterNames)) body))
    "direct import body rebinds a parameter identity"
  let substitution = M.fromList X.compareName replacements
  Right (Separate.mapTerm (\name -> M.findWithDefault X.compareName name name substitution) (\a -> a) body)
