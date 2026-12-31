-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.InferenceUnit where

import qualified Bootstrap.BinaryCodec as Wire
import qualified Bootstrap.Classes as Classes
import qualified Bootstrap.CompilerCore as Compiler
import qualified Bootstrap.Constraint as Constraint
import qualified Bootstrap.Data as Data
import qualified Bootstrap.Dependency as Dependency
import qualified Bootstrap.Desugar as Desugar
import qualified Bootstrap.Elaborate as Elaborate
import qualified Bootstrap.Evidence as Evidence
import qualified Bootstrap.Graph as Graph
import qualified Bootstrap.GroundProofEdit as Edit
import qualified Bootstrap.ImportedRoot as Imported
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Kinding as Kinding
import qualified Bootstrap.Map as M
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.Primitive as Primitive
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as S
import qualified Bootstrap.SourceEquality as SourceEquality
import Bootstrap.Std
import qualified Bootstrap.Surface as Surface
import Bootstrap.Types
import qualified Bootstrap.X.Check as Check
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as T
import MLF.Primitive

-- Class translation is a crate query, before the value dependency graph is
-- built. Its generated selectors/dictionaries become ordinary signed graph
-- vertices. Inference queries consume this lowered representation directly.
data LoweredDeclarations
  = ScriptDeclarations String LoweredDeclarations
  | LoweredDeclarations [DataDecl] [(String, Maybe SAnnotation, SExpr)] (Map String String)
  | IndexedDeclarations
      [DataDecl]
      Dependency.GeneratedTable
      [(V.Index Declaration, (String, Maybe SAnnotation, SExpr))]
      (Map String String)

loweredData lowered = case lowered of
  ScriptDeclarations _ declarations -> loweredData declarations
  LoweredDeclarations ds _ _ -> ds
  IndexedDeclarations ds _ _ _ -> ds

loweredValues lowered = case lowered of
  ScriptDeclarations _ declarations -> loweredValues declarations
  LoweredDeclarations _ values _ -> values
  IndexedDeclarations _ _ values _ -> map snd values

loweredNames lowered = case lowered of
  ScriptDeclarations _ declarations -> loweredNames declarations
  LoweredDeclarations _ _ names -> names
  IndexedDeclarations _ _ _ names -> names

loweredDeclarationTable lowered = case lowered of
  ScriptDeclarations _ declarations -> loweredDeclarationTable declarations
  LoweredDeclarations _ _ _ -> Nothing
  IndexedDeclarations _ table _ _ -> Just table

loweredIdValues lowered = case lowered of
  ScriptDeclarations _ declarations -> loweredIdValues declarations
  LoweredDeclarations _ _ _ -> []
  IndexedDeclarations _ _ rows _ -> rows

recursiveAnnotation :: RecursiveMode -> Maybe SAnnotation
recursiveAnnotation mode =
  case mode of
    InferRecursive -> Nothing
    CheckRecursive annotation -> Just annotation

extractLoweredDeclarations ::
  SExpr ->
  Either String [(String, Maybe SAnnotation, SExpr)]
extractLoweredDeclarations expression = extractDeclarations expression []

extractDeclarations ::
  SExpr ->
  [(String, Maybe SAnnotation, SExpr)] ->
  Either String [(String, Maybe SAnnotation, SExpr)]
extractDeclarations expression reversed =
  let matchValueShared1 = expression
   in case matchValueShared1 of
        SDeclScope _ group -> extractDeclarations group reversed
        SLet matchValueShared2 matchValueShared3 matchValueShared4 ->
          let n = matchValueShared2
           in let rhs = matchValueShared3
               in let body = matchValueShared4
                   in let -- A checked expression can come from a qualified SAnn too. Only
                          -- declaration provenance may restore a declaration signature here.
                          declaration =
                            case rhs of
                              SSignature value annotation -> (n, Just annotation, value)
                              _ -> (n, Nothing, rhs)
                       in extractDeclarations body (declaration : reversed)
        SLetRec matchValueShared5 matchValueShared6 ->
          let definitions = matchValueShared5
           in let body = matchValueShared6
               in extractDeclarations
                    body
                    ( foldlStrict
                        (\acc (n, mode, rhs) -> (n, recursiveAnnotation mode, rhs) : acc)
                        reversed
                        definitions
                    )
        SConstructor matchValueShared7 ->
          if MLF.Primitive.eqString matchValueShared7 "()"
            then Right (reverse reversed)
            else Left "lowered crate declarations must end in ()"
        _ -> Left "lowered crate declarations must end in ()"

lowerDeclarations ::
  [DataDecl] ->
  [SClassDecl] ->
  [(String, SInstanceDecl)] ->
  Map String IntSet ->
  [IntSet] ->
  [(String, Maybe SAnnotation, SExpr)] ->
  Either String LoweredDeclarations
lowerDeclarations datatypes classes instances valueScopes instanceScopes members =
  lowerDeclarationsWithImports
    M.empty
    datatypes
    classes
    instances
    valueScopes
    instanceScopes
    members

lowerDeclarationsWithImports ::
  Map String SType ->
  [DataDecl] ->
  [SClassDecl] ->
  [(String, SInstanceDecl)] ->
  Map String IntSet ->
  [IntSet] ->
  [(String, Maybe SAnnotation, SExpr)] ->
  Either String LoweredDeclarations
-- Helper closures retain the existing dictionary translation of unsigned
-- and qualified helpers used inside instance methods. Their local lets keep
-- the helper's defining-module instance scope through valueScopes.
lowerDeclarationsWithImports externals datatypes classes instances valueScopes instanceScopes members =
  do
    closedInstances <-
      traverseEither
        (\(n, inst) -> mapEither (n,) (Separate.closeInstance members inst))
        instances
    body <- Surface.bindValues members (SConstructor "()")
    lowerBoundDeclarations externals datatypes classes closedInstances valueScopes instanceScopes body

lowerBoundDeclarations externals datatypes classes closedInstances valueScopes =
  lowerBoundInScopes externals datatypes classes closedInstances (Dependency.NamedScopes valueScopes)

lowerBoundInScopes = lowerBoundWithImports M.empty

lowerBoundWithImports conventions externals datatypes classes closedInstances valueScopes instanceScopes body = do
  (lowered, generation) <-
    Classes.lowerSeparateClassesAndSlotsWithImports
      conventions
      externals
      (map fst closedInstances)
      valueScopes
      instanceScopes
      (SClassProgram datatypes classes (map snd closedInstances) body)
  collectLoweredDeclarations externals generation lowered

collectLoweredDeclarations externals generation lowered =
  case lowered of
    (SProgram ds expression, names) -> case generation of
      Nothing -> do
        declarations <- extractLoweredDeclarations expression
        Right (LoweredDeclarations ds (filter (\(n, _, _) -> not (M.member compareString n externals)) declarations) names)
      Just table -> do
        imported <-
          traverseEither
            ( \key -> case Dependency.generatedImportId table key of
                Nothing -> Left ("lowered import lacks a declaration slot: " ++ key)
                Just i -> Right (V.toInt i)
            )
            (M.keys externals)
        let external = IS.fromList imported
        rows <- extractIndexedDeclarations (Dependency.generatedSymbols table) expression []
        ensure
          (IS.size (IS.fromList (map (compose V.toInt fst) rows)) == length rows)
          "duplicate lowered declaration owner"
        Right (IndexedDeclarations ds table (filter (\entry -> not (IS.member (V.toInt (fst entry)) external)) rows) names)
    _ -> Left "class lowering did not produce core crate declarations"

extractIndexedDeclarations symbols expression result = case expression of
  SConstructor n -> if eqString n "()" then Right (reverse result) else Left "invalid lowered declaration terminator"
  SDeclScope ids group ->
    let owned i row = do
          Dependency.checkedDeclId symbols (V.toInt i)
          let name = Surface.valueName row
          ensure
            (eqString name (Dependency.symbolName symbols i) || eqString name (Dependency.symbolKey symbols i))
            "lowered declaration owner does not match its binding"
          Right (i, row)
     in case group of
          SLet n rhs rest -> case ids of
            [i] -> do
              row <-
                owned
                  i
                  ( case rhs of
                      SSignature value annotation -> (n, Just annotation, value)
                      _ -> (n, Nothing, rhs)
                  )
              extractIndexedDeclarations symbols rest (row : result)
            _ -> Left "lowered declaration scope arity mismatch"
          SLetRec defs rest -> do
            ensure (length ids == length defs) "lowered declaration scope arity mismatch"
            rows <- sequenceEither (zipWith (\i (n, mode, rhs) -> owned i (n, recursiveAnnotation mode, rhs)) ids defs)
            extractIndexedDeclarations symbols rest (foldl (\acc row -> row : acc) result rows)
          _ -> Left "invalid lowered declaration group"
  _ -> Left "lowered declaration is missing its owner"

-- Dependency closure for crate queries is indexed and works equally for
-- source values and generated dictionary declarations. Unknown names are
-- external semantic inputs, not vertices owned by this crate.
declarationClosure ::
  [(String, Maybe SAnnotation, SExpr)] ->
  [String] ->
  [(String, Maybe SAnnotation, SExpr)]
declarationClosure declarations roots =
  let values =
        M.fromList
          compareString
          ( map
              ( \v ->
                  case v of
                    (n, _, _) -> (n, v)
              )
              declarations
          )
   in let edges = M.fromList compareString (Dependency.declarationEdges declarations)
       in let wanted = closeDependencies edges S.empty roots
           in map snd (filter (\entry -> S.member compareString (fst entry) wanted) (M.toList values))

closeDependencies :: Map String [String] -> Set String -> [String] -> Set String
closeDependencies edges seen pending =
  case pending of
    [] -> seen
    n : rest ->
      if S.member compareString n seen
        then closeDependencies edges seen rest
        else
          closeDependencies
            edges
            (S.insert compareString n seen)
            (append (M.findWithDefault compareString [] n edges) rest)

mergeExternal :: Map String XType -> (String, XType) -> Either String (Map String XType)
mergeExternal types entry =
  case entry of
    (n, ty) ->
      do
        ensure (S.null (T.freeVars ty)) ("inference dependency has an open type: " ++ n)
        case M.lookup compareString n types of
          Nothing -> Right (M.insert compareString n ty types)
          Just other ->
            if T.alphaEq other ty
              then Right types
              else Left ("conflicting inference dependency scheme: " ++ n)

-- Only dependency bindings actually observed by this SCC belong in the
-- argument interfaces. The caller owns datatype/class/instance closure and
-- persistent query keys; this function always performs the complete checked
-- inference, elaboration, type-agreement and erasure-agreement pipeline.
compileLoweredGroup ::
  String ->
  [Separate.UnitInterface] ->
  [DataDecl] ->
  [(String, Maybe SAnnotation, SExpr)] ->
  Either String Separate.UnitObject
-- SCC fragments are parameters, not independently imported modules. The
-- crate artifact validates the selected schemes and owns the crate DAG;
-- module interface dependency hashes would cause transitive invalidation.
compileLoweredGroup name dependencies datatypes members =
  compileLoweredGroupUsing
    (\term -> Separate.fingerprint (Pretty.prettyTerm term))
    name
    dependencies
    datatypes
    members

compileLoweredGroupWithDatatypes ::
  Separate.DatatypeEncodings ->
  String ->
  [Separate.UnitInterface] ->
  [DataDecl] ->
  [(String, Maybe SAnnotation, SExpr)] ->
  Either String Separate.UnitObject
compileLoweredGroupWithDatatypes pool name dependencies datatypes members =
  compileLoweredGroupUsing
    (Separate.fingerprintTermWithDatatypes pool)
    name
    dependencies
    datatypes
    members

compileLoweredGroupUsing ::
  (XTerm -> String) ->
  String ->
  [Separate.UnitInterface] ->
  [DataDecl] ->
  [(String, Maybe SAnnotation, SExpr)] ->
  Either String Separate.UnitObject
compileLoweredGroupUsing payloadFingerprint name dependencies datatypes members =
  do
    (externalTypes, lowered) <- prepareNamedGroup dependencies datatypes members
    finishLoweredGroup payloadFingerprint name externalTypes members lowered

compileLoweredGroupIndexed payloadFingerprint name parameters datatypes members = do
  (externalTypes, lowered) <- prepareIndexedGroup parameters datatypes members
  finishLoweredGroup payloadFingerprint name externalTypes (map snd members) lowered

finishLoweredGroup payloadFingerprint name externalTypes members lowered = do
  (declarations, parameters, implementation) <- compileGroupBody externalTypes lowered
  -- Only the named external parameters may precede the declaration
  -- spine. The checker peels leading lambdas when collecting its
  -- inventory, so an extra lambda here must still be rejected.
  case implementation of
    XAbs _ _ _ -> Left "invalid inference fragment: expected declarations ending in ()"
    _ -> Right ()
  let payload =
        XWithData
          declarations
          (foldr (\(n, ty) term -> XAbs n ty term) implementation parameters)
  checked <- Checked.check payload
  bindings <- Checked.declarationBindings checked
  ensure
    ( eqList
        eqString
        (sortBy compareString (map (\(n, _) -> X.nameHint n) bindings))
        (sortBy compareString (map (\(n, _, _) -> n) members))
    )
    "inference fragment changed declaration ownership"
  let iface =
        Separate.UnitInterface
          name
          []
          []
          declarations
          []
          []
          ( Separate.sortBindings
              (map (\(n, ty) -> (X.nameHint n, Separate.normalType ty)) bindings)
          )
          (payloadFingerprint payload)
  Right (Separate.CheckedUnitObject iface checked)

compileOpenGroup = compileOpenGroupUsing (\_ -> "")

compileOpenGroupUsing ::
  (XTerm -> String) ->
  String ->
  [Separate.UnitInterface] ->
  [DataDecl] ->
  [(String, Maybe SAnnotation, SExpr)] ->
  Either String Open.Fragment
compileOpenGroupUsing payloadFingerprint name dependencies datatypes members =
  do
    (externalTypes, lowered) <- prepareNamedGroup dependencies datatypes members
    finishOpenGroup externalTypes members lowered

-- A script exports the type of its final expression at its use site.
-- Inferring it inside an unused let can default an otherwise free
-- instance argument to bot before the expression is generalized.
compileNamedOpenGroup = compileNamedOpenGroupWithNewtypes S.empty

compileNamedOpenGroupWithNewtypes = compileNamedOpenGroupWithDeps NoFunDeps

compileNamedOpenGroupWithDeps deps newtypes scriptEntry name dependencies datatypes members = case (scriptEntry, members) of
  (Just entry, [(n, Nothing, rhs)]) ->
    if eqString n entry
      then do
        (externalTypes, lowered) <- prepareNamedBodyWithNewtypes newtypes dependencies datatypes members rhs
        finishScriptBodyWithDeps deps (checkEntryBody entry members) externalTypes lowered
      else compileScriptGroupWithDeps deps newtypes dependencies datatypes members
  (Just _, _) -> compileScriptGroupWithDeps deps newtypes dependencies datatypes members
  _ -> do
    (externalTypes, lowered) <- prepareNamedGroupWithNewtypes newtypes dependencies datatypes members
    finishOpenGroupWith (Compiler.finishCompilationWithDeps deps) externalTypes members lowered

checkEntryBody entry members (declarations, parameters, body) =
  let fresh =
        1
          + Separate.maximumTermIdentity
            (foldl (\largest pair -> max largest (X.nameId (fst pair))) 0 parameters)
            body
   in checkGroupBody members (declarations, parameters, XLet (XName fresh entry) body (XConstructor "()" []))

compileScriptGroupWithNewtypes = compileScriptGroupWithDeps NoFunDeps

compileScriptGroupWithDeps deps newtypes dependencies datatypes members = do
  (externalTypes, lowered) <- prepareNamedGroupWithNewtypes newtypes dependencies datatypes members
  finishScriptBodyWithDeps deps (checkGroupBody members) externalTypes lowered

-- Solve a named script's unindexed import prefix without adding a recursive
-- group. Check the resulting fragment, including the final expression's
-- wrapper, before accepting it. Replay the original route on any failure.
finishScriptBodyWithDeps deps check externalTypes lowered = case deps of
  NoFunDeps -> finishScriptBody check externalTypes lowered
  FunDepEnv _ _ _ -> bindEither (compileGroupBodyWith (Compiler.finishCompilationWithDeps deps) externalTypes lowered) check

finishScriptBody check externalTypes lowered =
  let finish compile = do
        compiled <- compile externalTypes lowered
        check compiled
      ordinary = finish compileGroupBody
   in if M.null externalTypes
        then ordinary
        else case finish Imported.finishNamedImports of
          Right checked -> Right checked
          Left _ -> ordinary

compileOpenGroupWithNewtypes newtypes name dependencies datatypes members = do
  (externalTypes, lowered) <- prepareNamedGroupWithNewtypes newtypes dependencies datatypes members
  finishOpenGroup externalTypes members lowered

prepareNamedGroup = prepareNamedGroupWithNewtypes S.empty

prepareNamedGroupWithNewtypes newtypes dependencies datatypes members = do
  body <- Surface.bindValues members (SConstructor "()")
  prepareNamedBodyWithNewtypes newtypes dependencies datatypes members body

prepareNamedBody = prepareNamedBodyWithNewtypes S.empty

prepareNamedBodyWithNewtypes newtypes dependencies datatypes members body = do
  ensure (not (null members)) "cannot infer an empty declaration group"
  externalTypes <- foldM mergeExternal M.empty (concatMap Separate.unitBindings dependencies)
  traverseEither
    ( \(n, _, _) ->
        ensure
          (not (M.member compareString n externalTypes))
          ("inference group also imports its own binding: " ++ n)
    )
    members
  let -- Members already contain explicit evidence applications. Recovering
      -- source qualifications here would insert the managed argument twice.
      externals = M.map (Separate.sourceSchemeIn M.empty False) externalTypes
  dataEnv <- Data.validateDeclarations datatypes
  lowered <-
    Classes.lowerSeparateClassesInEnv
      dataEnv
      (Surface.lowerSurfaceInWithNewtypes newtypes dataEnv)
      M.empty
      externals
      []
      (SProgram datatypes body)
  Right (externalTypes, lowered)

compileOpenGroupIndexed = compileOpenGroupIndexedWith Surface.bindIndexedMembers

compileOpenGroupIndexedWith = compileOpenGroupIndexedWithNewtypes S.empty

compileOpenGroupIndexedWithNewtypes = compileOpenGroupIndexedWithDeps NoFunDeps

compileOpenGroupIndexedWithDeps deps newtypes = case deps of
  NoFunDeps -> compileIndexedUsingWithNewtypes newtypes (\_ -> finishOpenGroupWith Compiler.finishCompilation)
  FunDepEnv _ _ _ -> compileIndexedWithDeps deps False newtypes (\_ value -> value) Nothing (\_ -> finishOpenGroupWith (Compiler.finishCompilationWithDeps deps))

-- The file pass supplies members lowered against one resolver snapshot.
compileFileGroupIndexedWith = compileIndexedUsing finishFileGroup

finishFileGroup = finishFileGroupIn Nothing

finishFileGroupIn = finishFileGroupWith False

finishFileGroupWith = finishFileGroupWithDeps NoFunDeps

finishFileGroupWithDeps deps groundOnly =
  finishFileGroupUsingDeps
    deps
    ( \known authenticated lowered ->
        mapLeft
          Imported.FileImportFailure
          (Imported.finishFileImportsWithDeps deps groundOnly known authenticated lowered)
    )
    groundOnly

finishFileGroupUsing = finishFileGroupUsingDeps NoFunDeps

finishFileGroupUsingDeps deps finishImports groundOnly known parameters externalTypes members lowered =
  let ordinary = do
        compiled <- compileGroupBodyWith (Compiler.finishFileCompilationWithDeps deps groundOnly) externalTypes lowered
        checkGroupBodyIn known members compiled
      imported authenticated = do
        compiled <- finishImports known authenticated lowered
        mapLeft Imported.FileImportFailure (checkGroupBodyIn known members compiled)
   in case Imported.fileImports parameters lowered of
        Left _ -> ordinary
        Right authenticated -> case imported authenticated of
          Right checked -> Right checked
          Left Imported.NonGroundLocalEvidence -> Left (Imported.fileImportDiagnostic Imported.NonGroundLocalEvidence)
          -- Preserve the source diagnostic, including graph identities, if any
          -- declaration or target fails to check on the direct route.
          Left (Imported.FileImportFailure _) -> ordinary

-- Route evidence is projected from the branch that actually returned a
-- checked fragment, not from a second attempt against the same source.
data IndexedInferenceRoute
  = IndexedSpecialized
  | IndexedSignedGround
  | IndexedSignedRecursion
  | IndexedMixedForwarder
  | IndexedOrdinary

compileIndexedUsing = compileIndexedUsingWithNewtypes S.empty

compileIndexedUsingWithNewtypes newtypes = compileIndexedInWithNewtypes newtypes Nothing

compileFileGroupIn = compileFileGroupWith False

compileFileGroupWith groundOnly = compileFileGroupWithNewtypes S.empty groundOnly

compileFileGroupWithNewtypes newtypes groundOnly = compileFileGroupRoutingWithNewtypes newtypes groundOnly (\_ fragment -> fragment)

-- Only the crate runner's speculative local-evidence transaction uses
-- this callback. Public file checking retains its full diagnostic replay.
compileLocalFileTrialWithNewtypes = compileLocalFileTrialWithDeps NoFunDeps

compileLocalFileTrialWithDeps deps newtypes env =
  compileIndexedPlanWithDeps
    deps
    True
    newtypes
    (\_ fragment -> fragment)
    (Just env)
    (finishIndexedFile deps True env (finishFileGroupUsingDeps deps (Imported.finishLocalFileImportsWithDeps deps) True (Just env)))

compileFileGroupRoutingIn = compileFileGroupRoutingWith False

compileFileGroupRoutingWith groundOnly = compileFileGroupRoutingWithNewtypes S.empty groundOnly

compileFileGroupRoutingWithNewtypes = compileFileGroupRoutingWithDeps NoFunDeps

compileFileGroupWithDeps deps newtypes groundOnly = compileFileGroupRoutingWithDeps deps newtypes groundOnly (\_ fragment -> fragment)

compileFileGroupRoutingWithDeps deps newtypes groundOnly report env =
  compileIndexedPlanWithDeps deps False newtypes report (Just env) (finishIndexedFile deps groundOnly env (finishFileGroupWithDeps deps groundOnly (Just env)))

-- A failed shortcut must replay the original authenticated wrapper, including
-- the local trial's special handling of non-ground evidence.
finishIndexedFile deps groundOnly env finish direct parameters externalTypes members lowered =
  let replay = finish parameters externalTypes members lowered
   in case direct of
        Nothing -> replay
        Just (ds, body) -> case Imported.openIndexed deps groundOnly env parameters ds body of
          Left _ -> replay
          Right compiled -> case checkGroupBodyIn (Just env) members compiled of
            Left _ -> replay
            Right fragment -> Right fragment

-- Ground shortcuts can commit an unsolved dictionary domain before
-- another wanted determines it. Only dependency-bearing environments
-- need the graph route, including speculative local evidence trials.
compileIndexedWithDeps deps trial newtypes report known finish =
  compileIndexedPlanWithDeps deps trial newtypes report known (\_ -> finish)

compileIndexedPlanWithDeps deps trial newtypes report known finish bindMembers name parameters datatypes members =
  case deps of
    NoFunDeps -> compileIndexedPlanRouting trial newtypes report known finish bindMembers name parameters datatypes members
    FunDepEnv _ _ _ -> do
      (externalTypes, lowered, direct) <- prepareIndexedPlan newtypes known bindMembers parameters datatypes members
      mapEither (report IndexedOrdinary) (finish direct parameters externalTypes (map snd members) lowered)

compileIndexedIn = compileIndexedInWithNewtypes S.empty

compileIndexedInWithNewtypes newtypes = compileIndexedRoutingInWithNewtypes newtypes (\_ fragment -> fragment)

compileIndexedRoutingIn = compileIndexedRoutingInWithNewtypes S.empty

compileIndexedRoutingInWithNewtypes = compileIndexedRoutingWithLocalTrial False

compileIndexedRoutingWithLocalTrial shortCircuitLocal newtypes report known finish =
  compileIndexedPlanRouting shortCircuitLocal newtypes report known (\_ -> finish)

compileIndexedPlanRouting shortCircuitLocal newtypes report known finish bindMembers name parameters datatypes members =
  case signedApplicationGroupIn known parameters datatypes members of
    Right fragment -> Right (report IndexedSpecialized fragment)
    Left _ -> compileElaboratedPlan shortCircuitLocal newtypes report known finish bindMembers parameters datatypes members

compileElaboratedGroup = compileElaboratedGroupWith Surface.bindIndexedMembers

compileElaboratedGroupWith = compileElaboratedUsing (\_ -> finishOpenGroupWith Compiler.finishCompilation)

compileElaboratedUsing = compileElaboratedIn Nothing

compileElaboratedIn = compileElaboratedRoutingIn (\_ fragment -> fragment)

compileElaboratedRoutingIn = compileElaboratedRoutingInWithNewtypes S.empty

compileElaboratedRoutingInWithNewtypes = compileElaboratedRoutingWithLocalTrial False

compileElaboratedRoutingWithLocalTrial shortCircuitLocal newtypes report known finish =
  compileElaboratedPlan shortCircuitLocal newtypes report known (\_ -> finish)

compileElaboratedPlan shortCircuitLocal newtypes report known finish bindMembers parameters datatypes members = do
  (externalTypes, lowered, direct) <- prepareIndexedPlan newtypes known bindMembers parameters datatypes members
  case monomorphicIndexedIn known parameters members lowered of
    Right fragment -> Right (report IndexedSpecialized fragment)
    Left _ -> case signedDataGroupIn known parameters members lowered of
      Right fragment -> Right (report IndexedSpecialized fragment)
      Left _ -> case signedLocalGroupIn known parameters members lowered of
        Right fragment -> Right (report IndexedSpecialized fragment)
        Left _ -> case groundIndexedIn known parameters members lowered of
          Right fragment -> Right (report IndexedSignedGround fragment)
          Left _ -> case groundRecursiveDispatchIn report known parameters members lowered of
            Right result -> Right result
            Left recErr ->
              if shortCircuitLocal && eqString recErr "evidence depends on a quantified local type"
                then Left "non-ground local evidence"
                else case unsignedGroundIndexedWith shortCircuitLocal known parameters members lowered of
                  Right (Just fragment) -> Right (report IndexedSpecialized fragment)
                  Right Nothing -> Left "non-ground local evidence"
                  Left ugErr ->
                    if shortCircuitLocal && eqString ugErr "evidence depends on a quantified local type"
                      then Left "non-ground local evidence"
                      else mapEither (report IndexedOrdinary) (finish direct parameters externalTypes (map snd members) lowered)

-- A closed simply typed lambda spine checks against its declared arrows.
-- Obtain the export's forall order from the signature graph itself: flexible
-- bottom leaves occur in graph traversal order, regardless of their spelling.
signedLocalGroup = signedLocalGroupIn Nothing

signedLocalGroupIn known parameters members lowered = case (parameters, members, lowered) of
  ( [],
    [(owner, (exported, Just declared, _))],
    ( SProgram
        datatypes
        ( SDeclScope
            [slot]
            ( SLet
                name
                (SSignature source written)
                (SConstructor "()")
              )
          ),
      _
      )
    ) -> do
      ensure
        ( V.toInt owner
            == V.toInt slot
            && eqString exported name
            && SourceEquality.eqSAnnotation declared written
        )
        "signed local declaration mismatch"
      signature <- case written of
        SAnnotation [] ty@(SForall Flexible _ SBottom _) -> Right ty
        _ -> Left "signed local declaration needs an explicit universal type"
      implementation <- case source of
        SChecked ty value -> do
          ensure (SourceEquality.eqSType ty signature) "signed local body annotation mismatch"
          Right value
        _ -> Right source
      let vars names ty = case ty of
            STVar n -> Right (S.insert compareString n names)
            SArrow a b -> do found <- vars names a; vars found b
            _ -> Left "signed local declaration needs a type made of arrows and variables"
          prefix names ty = case ty of
            SForall Flexible n SBottom b -> do
              ensure (not (S.member compareString n names)) "signed local quantifiers overlap"
              prefix (S.insert compareString n names) b
            SArrow _ _ -> do
              used <- vars S.empty ty
              ensure (eqList eqString (S.toList used) (S.toList names)) "signed local quantifier inventory mismatch"
            _ -> Left "signed local declaration needs a quantified arrow type"
      prefix S.empty signature
      env <- Open.environmentUsing known datatypes
      Kinding.annotationType (Open.dataEnvironment env) M.empty signature
      (root, Constraint.Generation graph _ _) <-
        Constraint.runGenerate
          (Constraint.embed (Open.dataEnvironment env) M.empty signature)
          (Constraint.Generation Graph.emptyGraph [] [])
      let expected = Elaborate.typeAt graph root
          compile ty = case ty of
            XForall variable XBot body -> mapEither (XTypeAbs variable XBot) (compile body)
            _ ->
              signedApplicationSpineUsing
                (\n _ -> XVarTerm n)
                signedLocalBodyReading
                (V.toInt owner)
                M.empty
                M.empty
                1
                ty
                implementation
      term <- compile expected
      result <- Open.check env [] (XLet (XName 0 name) term (XConstructor "()" []))
      ensure
        ( case Open.bindings result of
            [(actual, ty)] -> eqString (X.nameHint actual) name && T.alphaEq expected ty
            _ -> False
        )
        "signed local export type mismatch"
      Right result
  _ -> Left "ordinary local elaboration required"

signedLocalBody :: Map Int XTerm -> Map String XTerm -> SExpr -> Either String XTerm
signedLocalBody = signedLocalBodyReading IM.empty

signedLocalBodyReading :: IntMap XTerm -> Map Int XTerm -> Map String XTerm -> SExpr -> Either String XTerm
signedLocalBodyReading locals globals names expression =
  let child = signedLocalBodyReading locals globals names
      use binding = case binding of Just term -> Right term; Nothing -> Left "unknown signed local variable"
   in case expression of
        SApp f a -> do x <- child f; y <- child a; Right (XApp x y)
        SLocalUse (Binder i _) -> use (IM.lookup (V.toInt i) locals)
        SGlobal i _ -> use (M.lookup compareInt (V.toInt i) globals)
        SVar name ->
          if eqString name "$MLF.Stack.callStack"
            then Left "managed call stack requires evidence"
            else use (M.lookup compareString name names)
        SCallSite _ _ body -> child body
        SSourceDefinition body -> child body
        _ -> Left "signed local declaration needs a local variable or application"

-- A closed, explicitly quantified constructor or case projection has its
-- type arguments in the declaration. The ordinary xMLF checker verifies
-- constructor arity, coverage, branch types and the complete exported type.
signedDataGroup = signedDataGroupIn Nothing

signedDataGroupIn known parameters members lowered = case (parameters, members, lowered) of
  ( [],
    [(owner, (exported, Just declared, _))],
    ( SProgram
        datatypes
        ( SDeclScope
            [slot]
            ( SLet
                name
                (SSignature source written)
                (SConstructor "()")
              )
          ),
      _
      )
    ) -> do
      ensure
        ( V.toInt owner
            == V.toInt slot
            && eqString exported name
            && SourceEquality.eqSAnnotation declared written
        )
        "signed data declaration mismatch"
      signature <- case written of
        SAnnotation [] scheme@(SForall Flexible _ _ _) -> Right scheme
        _ -> Left "signed data declaration needs an explicit universal type"
      implementation <- case source of
        SChecked ty value -> do
          ensure (SourceEquality.eqSType ty signature) "signed data body annotation mismatch"
          Right value
        _ -> Right source
      env <- Open.environmentUsing known datatypes
      Kinding.annotationType (Open.dataEnvironment env) M.empty signature
      field <- Classes.fieldType signature
      expected <- T.instantiateField M.empty field
      term <- signedDataValue expected implementation
      result <- Open.check env [] (XLet (XName 0 name) term (XConstructor "()" []))
      ensure
        ( case Open.bindings result of
            [(actual, ty)] -> eqString (X.nameHint actual) name && T.alphaEq expected ty
            _ -> False
        )
        "signed data result type mismatch"
      Right result
  _ -> Left "ordinary data elaboration required"

dataMonotype ty = case ty of
  XVar _ -> True
  XArrow a b -> dataMonotype a && dataMonotype b
  XCon _ arguments -> all dataMonotype arguments
  XApply f a -> dataMonotype f && dataMonotype a
  _ -> False

-- Source inference can remove vacuous quantifiers and reorder a prefix.
-- With one used star-kinded variable the declared prefix is canonical.
signedDataValue expected value =
  let lambda slot argument expression = case expected of
        XForall variable XBot body@(XArrow input output) -> do
          ensure
            ( dataMonotype input
                && dataMonotype output
                && S.member T.compareTyVar variable (T.freeVars body)
            )
            "data declaration needs one used type parameter"
          let binder = XName 1 argument
          term <- signedDataBody slot binder output expression
          Right (XTypeAbs variable XBot (XAbs binder input term))
        _ -> Left "signed data declaration needs a singly quantified function"
   in case value of
        SLocalLambda (Binder i argument) Nothing expression -> lambda (Just (V.toInt i)) argument expression
        SLam argument Nothing expression -> lambda Nothing argument expression
        _ -> Left "signed data declaration needs a singly quantified function"

signedDataBody slot binder expected expression =
  let localNode node = case (slot, node) of
        (Just i, SLocalUse (Binder j _)) -> i == V.toInt j
        (Nothing, SVar name) -> eqString name (X.nameHint binder)
        _ -> False
      constructor arguments node = case node of
        SConstructor name -> case expected of
          XCon _ types -> Right (foldlStrict XApp (XConstructor name types) arguments)
          _ -> Left "constructor result requires a datatype"
        SApp function argument ->
          if localNode argument
            then constructor (XVarTerm binder : arguments) function
            else Left "unknown constructor argument"
        _ -> Left "ordinary constructor elaboration required"
      branch (reversed, serial) alternative = case alternative of
        SAlternative (SLocalConstructorPattern name bindings) (SLocalUse (Binder selected _)) ->
          let make i item = case item of
                Nothing -> Nothing
                Just (Binder j hint) -> Just (V.toInt j, XName (advanceIdentity serial i) hint)
              entries = mapIndexed make bindings
              fields = map (mapOptional snd) entries
              named = concatMap maybeToList entries
           in do
                ensure
                  ( IS.size (IS.fromList (map fst named))
                      == length named
                      && S.size (S.fromList compareString (map (compose X.nameHint snd) named))
                      == length named
                  )
                  "duplicate data pattern variable"
                case filter (\entry -> fst entry == V.toInt selected) named of
                  [(_, found)] -> Right (XAlternative (XConstructorPattern name fields) (XVarTerm found) : reversed, advanceIdentity serial (length bindings))
                  _ -> Left "data projection needs a bound field"
        SAlternative (SConstructorPattern name bindings) (SVar selected) ->
          let make i item = case item of Nothing -> Nothing; Just hint -> Just (XName (advanceIdentity serial i) hint)
              fields = mapIndexed make bindings
              named = concatMap maybeToList fields
           in do
                ensure
                  (S.size (S.fromList compareString (map X.nameHint named)) == length named)
                  "duplicate data pattern variable"
                case filter (compose (eqString selected) X.nameHint) named of
                  [found] -> Right (XAlternative (XConstructorPattern name fields) (XVarTerm found) : reversed, advanceIdentity serial (length bindings))
                  _ -> Left "data projection needs a bound field"
        _ -> Left "ordinary case elaboration required"
   in case expression of
        SCase subject alternatives -> do
          ensure (localNode subject && not (null alternatives)) "data case requires its argument"
          (reversed, _) <- foldM branch ([], 2) alternatives
          Right (XCase (XVarTerm binder) expected (reverse reversed))
        _ -> constructor [] expression

-- In a signed first-order body, applications introduce neither a type
-- annotation nor a binder. Build the resolved term once and let the
-- independent checker establish every intermediate type in its environment.
signedApplicationGroup = signedApplicationGroupIn Nothing

signedApplicationGroupIn known parameters declarations members = case members of
  [(owner, (exported, Just annotation, expression))] -> do
    expected <- monomorphicAnnotation annotation
    let numbered = zip parameters (range 0 (length parameters - 1))
        bindings = map (\((_, hint, ty), number) -> (XName number hint, ty)) numbered
        globals =
          M.fromList
            compareInt
            ( zipWith
                ( \(id, _, _) binding ->
                    (V.toInt id, binding)
                )
                parameters
                bindings
            )
        names = M.fromList compareString (map (\binding -> (X.nameHint (fst binding), binding)) bindings)
        count = length parameters
        identity = V.toInt owner
        serial = advanceIdentity count 1
        term binding = XVarTerm (fst binding)
        scoped binding = signedBinding (fst binding) (snd binding)
    ensure
      ( M.size globals
          == count
          && M.size names
          == count
          && not (M.member compareInt identity globals)
          && not (M.member compareString exported names)
      )
      "signed application needs distinct parameters"
    result <-
      if all (compose monomorphicTarget snd) bindings
        then signedApplicationSpine identity (M.map term globals) M.empty serial expected expression
        else do
          ensure
            (all (\binding -> case scoped binding of SignedUnsupported -> False; _ -> True) bindings)
            "signed application needs ground or unary parameters"
          signedApplicationSpineUsing
            (\n ty -> SignedValue (XVarTerm n) ty)
            signedInstanceTermReading
            identity
            (M.map scoped globals)
            M.empty
            serial
            expected
            expression
    env <- Open.environmentUsing known declarations
    fragment <- Open.check env bindings (XLet (XName count exported) result (XConstructor "()" []))
    ensure
      ( case Open.bindings fragment of
          [(actual, ty)] -> eqString (X.nameHint actual) exported && T.alphaEq ty expected
          _ -> False
      )
      "signed application result type mismatch"
    Right fragment
  _ -> Left "signed application needs one signature"

signedApplicationSpine owner globals names serial expected expression =
  signedApplicationSpineUsing
    (\name _ -> XVarTerm name)
    signedApplicationBodyReading
    owner
    globals
    names
    serial
    expected
    expression

signedApplicationSpineUsing ::
  forall a.
  (XName -> XType -> a) ->
  (IntMap a -> Map Int a -> Map String a -> SExpr -> Either String XTerm) ->
  Int ->
  Map Int a ->
  Map String a ->
  Int ->
  XType ->
  SExpr ->
  Either String XTerm
signedApplicationSpineUsing bind finish owner globals names serial expected expression =
  signedSpineReading IM.empty bind finish owner globals names serial expected expression

signedSpineReading ::
  forall a.
  IntMap a ->
  (XName -> XType -> a) ->
  (IntMap a -> Map Int a -> Map String a -> SExpr -> Either String XTerm) ->
  Int ->
  Map Int a ->
  Map String a ->
  Int ->
  XType ->
  SExpr ->
  Either String XTerm
signedSpineReading locals bind finish owner globals names serial expected expression =
  let annotated written body = do
        actual <- monomorphicAnnotation written
        ensure (T.alphaEq expected actual) "signed application annotation mismatch"
        again body
      again = signedSpineReading locals bind finish owner globals names serial expected
      lambda local slot name written body = case expected of
        XArrow domain result -> do
          case written of
            Just ty -> do
              actual <- monomorphicAnnotation ty
              ensure (T.alphaEq domain actual) "signed application binder annotation mismatch"
            Nothing -> Right ()
          let binder = XName serial name; variable = bind binder domain
          scope <- case slot of
            Nothing -> Right globals
            Just i -> do
              ensure (i /= owner && not (M.member compareInt i globals)) "signed application binder identity collision"
              Right (M.insert compareInt i variable globals)
          let bound = case local of Nothing -> locals; Just i -> IM.insert (V.toInt i) variable locals
              lexical = case (local, slot) of (Nothing, Nothing) -> M.insert compareString name variable names; _ -> names
          value <-
            signedSpineReading
              bound
              bind
              finish
              owner
              scope
              lexical
              (advanceIdentity serial 1)
              result
              body
          Right (XAbs binder domain value)
        _ -> Left "signed application binder requires an arrow"
   in case expression of
        SLocalLambda (Binder i hint) ty body -> lambda (Just i) Nothing hint ty body
        SDeclScope [i] (SLam name ty body) -> lambda Nothing (Just (V.toInt i)) name ty body
        SLam name ty body -> lambda Nothing Nothing name ty body
        SChecked ty body -> annotated (SAnnotation [] ty) body
        SSignature body ty -> annotated ty body
        SAnn body ty -> annotated ty body
        SCallSite _ _ body -> again body
        SSourceDefinition body -> again body
        _ -> finish locals globals names expression

signedApplicationBodyReading :: IntMap XTerm -> Map Int XTerm -> Map String XTerm -> SExpr -> Either String XTerm
signedApplicationBodyReading locals globals names expression =
  let sub = signedApplicationBodyReading locals globals names
      variable binding = case binding of Just term -> Right term; Nothing -> Left "unknown signed application variable"
   in case expression of
        SApp f a -> do x <- sub f; y <- sub a; Right (XApp x y)
        SLocalUse (Binder i _) -> variable (IM.lookup (V.toInt i) locals)
        SGlobal i _ -> variable (M.lookup compareInt (V.toInt i) globals)
        SVar name ->
          if eqString name "$MLF.Stack.callStack"
            then Left "managed call stack requires evidence"
            else variable (M.lookup compareString name names)
        -- A constructor with no type arguments is checked in the declaration's
        -- datatype environment along with the rest of the application.
        SConstructor name -> Right (XConstructor name [])
        SPrimitive p -> case Primitive.primitiveSignature p of
          ([], signature) -> do
            ty <- T.instantiateField M.empty signature
            ensure (monomorphicTarget ty) "nonmonomorphic primitive"
            Right (XPrimitive p [])
          _ -> Left "primitive needs type arguments"
        SIntLit n -> Right (XIntTerm n)
        SBoolLit b -> Right (XBoolTerm b)
        SDoubleLit n -> Right (XDoubleTerm n)
        SStringLit text -> Right (XStringTerm text)
        SCallSite _ _ body -> sub body
        SSourceDefinition body -> sub body
        _ -> Left "ordinary elaboration required"

-- The operand of a unary scheme determines its only type argument. Keep
-- that evidence on the variable occurrence and check the constructed term
-- in the complete datatype and parameter environment before accepting it.
data SignedValue = SignedValue XTerm XType | SignedUnary GroundParameter (XType -> (XTerm, XType)) | SignedUnsupported

-- A variable's type application and its result can be shared for each
-- atomic argument in the primitive kind table. Wider arguments use the
-- same construction with their original type.
signedInstantiation name shape =
  let instantiate ty =
        let proof = XThen (XInner (XBottom ty)) XElim
            result = case shape of GroundBare -> ty; GroundWrapped wrapper -> XCon wrapper [ty]
         in (XTypeApp (XVarTerm name) proof, result)
      atoms = Check.checkedLookup compareString (\tag _ -> instantiate (XCon tag [])) Data.primitiveKinds
   in \actual -> case actual of
        XCon tag [] -> fromMaybe (instantiate actual) (atoms tag)
        _ -> instantiate actual

signedBinding name ty = case groundImport name ty of
  GroundUnaryImport _ _ _ input output -> SignedUnary input (signedInstantiation name output)
  _ -> if monomorphicTarget ty then SignedValue (XVarTerm name) ty else SignedUnsupported

-- A primitive with a closed monomorphic signature has the same typed
-- occurrence in every scope. Preserve its ordinary admission and error.
signedPrimitive p = do
  ty <- Check.closedPrimitiveType p
  ensure (monomorphicTarget ty) "nonmonomorphic primitive"
  Right (SignedValue (XPrimitive p []) ty)

signedPrimitives :: IntMap (Either String SignedValue)
signedPrimitives = IM.fromList (map (\p -> (Primitive.primitiveCode p, signedPrimitive p)) Primitive.allPrimitives)

signedInstanceTermReading :: IntMap SignedValue -> Map Int SignedValue -> Map String SignedValue -> SExpr -> Either String XTerm
signedInstanceTermReading locals globals names expression =
  let variable key = case key of Just value -> Right value; Nothing -> Left "unknown signed application variable"
      operand shape actual = case shape of
        GroundBare -> Just actual
        GroundWrapped wrapper -> case actual of
          XCon name [ty] -> if eqString name wrapper then Just ty else Nothing
          _ -> Nothing
      visit term = case term of
        SApp f a -> do
          function <- visit f
          argument <- visit a
          case argument of
            SignedValue value ty -> case function of
              SignedValue operator (XArrow _ out) -> Right (SignedValue (XApp operator value) out)
              SignedUnary input instantiate -> case operand input ty of
                Just actual ->
                  let instanceTerm = instantiate actual
                   in Right (SignedValue (XApp (fst instanceTerm) value) (snd instanceTerm))
                Nothing -> Left "signed application operand requires inference"
              _ -> Left "signed application requires a function"
            _ -> Left "signed application operand requires a monotype"
        SLocalUse (Binder i _) -> variable (IM.lookup (V.toInt i) locals)
        SGlobal i _ -> variable (M.lookup compareInt (V.toInt i) globals)
        SVar name ->
          if eqString name "$MLF.Stack.callStack"
            then Left "managed call stack requires evidence"
            else variable (M.lookup compareString name names)
        SPrimitive p -> IM.findWithDefault (signedPrimitive p) (Primitive.primitiveCode p) signedPrimitives
        SIntLit n -> Right (SignedValue (XIntTerm n) (XCon "Int" []))
        SBoolLit b -> Right (SignedValue (XBoolTerm b) (XCon "Bool" []))
        SDoubleLit n -> Right (SignedValue (XDoubleTerm n) (XCon "Double" []))
        SStringLit s -> Right (SignedValue (XStringTerm s) (XCon "String" []))
        SCallSite _ _ body -> visit body
        SSourceDefinition body -> visit body
        _ -> Left "ordinary elaboration required"
   in do
        value <- visit expression
        case value of { SignedValue term _ -> Right term; _ -> Left "signed application result requires a monotype" }

-- A signed declaration can specialize imported schemes without building a
-- generalization graph. Its explicit type parameters stay rigid, and all
-- temporary variables must resolve in that scope. The general solver handles
-- ambiguous uses, other syntax and any term rejected by the xMLF checker.
data GroundType
  = GroundVar Int
  | GroundRigid XTyVar
  | GroundArrow GroundType GroundType
  | GroundCon String [GroundType]
  | GroundApply GroundType GroundType

data GroundState = GroundState Int (IntMap GroundType) (IntMap Int) Int

-- A unary scheme can pass its fresh type argument straight from an operand
-- to the result. The wrapper, if present, must contain exactly that variable.
data GroundParameter = GroundBare | GroundWrapped String

data GroundEvidence
  = GroundEvidence
      ( GroundState ->
        [(XTyVar, GroundType)] ->
        Either String XComputation
      )

data GroundEvidencePlan
  = GroundEvidencePlan
      ( (GroundState -> GroundType -> Either String XType) ->
        GroundState ->
        [(XTyVar, GroundType)] ->
        Either String XComputation
      )

data GroundLetPolicy
  = GroundMonomorphicLets
  | GroundSingleUseLets
  | GroundGeneralizeLets
  | GroundExactGeneralizeLets

data GroundContext
  = GroundLocals (IntMap GroundBinding) GroundContext
  | GroundRigids Bool (Map XTyVar XType) GroundContext
  | GroundLocalScopeRoot GroundContext
  | GroundContext GroundLetPolicy DataEnv [(EvidenceRole, GroundBinding)]
  | GroundModuleContext
      GroundLetPolicy
      DataEnv
      [(EvidenceRole, GroundBinding)]
      ( [(EvidenceRole, TermRef)] ->
        Maybe
          ( Map XTyVar XType ->
            [(EvidenceRole, XName, XType)] ->
            XType ->
            Either Evidence.EvidenceFailure XTerm
          )
      )

data GroundArrowHead = GroundArrowHead Bool Int GroundType GroundType (GroundType -> GroundTerm)

data GroundBinding
  = GroundLocal XName GroundType
  | GroundGeneric XName [Int] GroundType
  | GroundImport XName XType
  | GroundQuantifiedImport XName XType GroundEvidencePlan
  | GroundDeferred XName XType
  | GroundArrowOperand GroundBinding (GroundState -> GroundState -> GroundType -> Maybe (GroundArrowHead, GroundState))
  | GroundPreparedImport XName XType (GroundState -> Either String (GroundTerm, GroundType, GroundState))
  | GroundUnaryImport XName XType XTyVar GroundParameter GroundParameter
  | GroundPrincipalSelector XName XType Int

groundImport name scheme =
  let general = GroundImport name scheme
      shape variable ty = case ty of
        XVar other -> if T.tyVarId variable == T.tyVarId other then Just GroundBare else Nothing
        XCon wrapper [XVar other] -> if T.tyVarId variable == T.tyVarId other then Just (GroundWrapped wrapper) else Nothing
        _ -> Nothing
   in case scheme of
        XForall variable XBot (XArrow domain result) -> case (shape variable domain, shape variable result) of
          (Just input, Just output) -> GroundUnaryImport name scheme variable input output
          _ -> general
        XForall _ XBot (XForall _ _ _) -> GroundQuantifiedImport name scheme (prepareGroundEvidencePlan scheme)
        _ -> general

groundParameter shape value = case shape of
  GroundBare -> value
  GroundWrapped wrapper -> GroundCon wrapper [value]

groundOperand state shape actual = case shape of
  GroundBare -> Just actual
  GroundWrapped wrapper -> case groundDeref state actual of
    GroundCon name [value] -> if eqString wrapper name then Just value else Nothing
    _ -> Nothing

data GroundTerm
  = GroundLiteral XTerm
  | GroundAbstract [(Int, Kind)] GroundTerm
  | GroundVariable XName XType [(XTyVar, GroundType)]
  | GroundQuantifiedUse XName GroundEvidencePlan [(XTyVar, GroundType)]
  | GroundPrimitive Primitive [GroundType]
  | GroundLambda XName Bool GroundType GroundTerm
  | GroundApplication GroundTerm GroundTerm
  | GroundTypeUse GroundTerm GroundType
  | GroundBoundUse GroundTerm
  | GroundCoerce XName GroundType GroundTerm
  | GroundProjectionApplication XName [(GroundType, Bool, GroundTerm)]
  | GroundConstructor String [GroundType]
  | GroundCase GroundTerm GroundType Bool GroundType [(XPattern, GroundTerm)]
  | GroundLet XName GroundType GroundTerm GroundTerm
  | GroundLetRec XName Bool [(Int, Kind)] GroundType GroundTerm GroundTerm
  | GroundLetRecGroup Bool [(XName, GroundType, GroundTerm)] GroundTerm
  | GroundWanted Bool GroundType (Map XTyVar XType -> GroundState -> Either String XTerm)

data GroundSelfFrame
  = SelfAbs XName XType
  | SelfAppLeft (Map XName XComputation) XTerm
  | SelfAppRight XTerm
  | SelfTypeAbs XTyVar XType
  | SelfTypeApp XComputation
  | SelfLetRhs (Map XName XComputation) XName XTerm
  | SelfLetBody XName XTerm
  | SelfSpine (Map XName XComputation) XName [(String, Bool, XTerm)] String Bool [(String, Bool, XTerm)]
  | SelfLetRecRhs (Map XName XComputation) [(XName, XType, XTerm)] XName XType [(XName, XType, XTerm)] XTerm
  | SelfLetRecBody [(XName, XType, XTerm)]
  | SelfCaseScrut (Map XName XComputation) XType [XAlternative]
  | SelfCaseAlts (Map XName XComputation) XTerm XType [XAlternative] XPattern [XAlternative]
  | SelfWithData [DataDecl]

data GroundEvidenceWork
  = EvTerm GroundTerm
  | EvProjRows [(GroundType, Bool, GroundTerm)]
  | EvCaseBranches [(XPattern, GroundTerm)]
  | EvLetRecRows [(XName, GroundType, GroundTerm)]

data GroundFreeVarsWork
  = FreeVarsTerm GroundTerm
  | FreeVarsExit IntSet [(Int, Kind)]

groundFresh (GroundState next known ranks serial) =
  let after = advanceIdentity next 1
   in seq after (GroundVar next, GroundState after known ranks serial)

groundDeref state ty = case (state, ty) of
  (GroundState _ known _ _, GroundVar i) -> case IM.lookup i known of
    Nothing -> ty
    Just value -> groundDeref state value
  _ -> ty

groundOccurs state identity ty = case groundDeref state ty of
  GroundVar i -> i == identity
  GroundRigid _ -> False
  GroundArrow a b -> groundOccurs state identity a || groundOccurs state identity b
  GroundCon _ args -> any (groundOccurs state identity) args
  GroundApply f a -> groundOccurs state identity f || groundOccurs state identity a

groundUnify :: GroundState -> GroundType -> GroundType -> Either String GroundState
groundUnify state left right = case (groundDeref state left, groundDeref state right) of
  (GroundVar i, GroundVar j) -> Right (if i == j then state else groundUnion state i j)
  (GroundVar i, value) -> groundBind state i value
  (value, GroundVar i) -> groundBind state i value
  (GroundRigid a, GroundRigid b) -> do
    ensure (T.equalTyVar a b) "ground rigid variable mismatch"
    Right state
  (GroundArrow a b, GroundArrow c d) -> do next <- groundUnify state a c; groundUnify next b d
  (GroundCon a xs, GroundCon b ys) -> do
    ensure (eqString a b && length xs == length ys) "ground constructor mismatch"
    foldM (\next (x, y) -> groundUnify next x y) state (zip xs ys)
  (GroundApply f a, GroundApply g b) -> do next <- groundUnify state f g; groundUnify next a b
  (GroundApply f a, GroundCon name arguments) -> groundUnifyApplication state f a name arguments
  (GroundCon name arguments, GroundApply f a) -> groundUnifyApplication state f a name arguments
  _ -> Left "ground type mismatch"

groundUnifyApplication state f a name arguments = case reverse arguments of
  [] -> Left "ground type mismatch"
  last : prefix -> do
    next <- groundUnify state f (GroundCon name (reverse prefix))
    groundUnify next a last

-- Both arguments are unbound roots after dereferencing. Rank bounds alias
-- depth even when a nested polymorphic call spine joins them in reverse order.
groundUnion (GroundState next known ranks serial) left right =
  let a = IM.findWithDefault 0 left ranks
      b = IM.findWithDefault 0 right ranks
   in if a < b
        then GroundState next (IM.insert left (GroundVar right) known) ranks serial
        else
          GroundState
            next
            (IM.insert right (GroundVar left) known)
            (if a == b then IM.insert left (a + 1) ranks else ranks)
            serial

groundBind state identity value = case state of
  GroundState next known ranks serial -> do
    ensure (not (groundOccurs state identity value)) "recursive ground type"
    Right (GroundState next (IM.insert identity value known) ranks serial)

data GroundTypeFrame
  = GroundArrowLeft XType
  | GroundArrowRight GroundType
  | GroundApplyLeft XType
  | GroundApplyRight GroundType
  | GroundConArgs String [GroundType] [XType]

groundType :: Map XTyVar GroundType -> XType -> Either String GroundType
groundType variables root =
  let descend frames ty = case ty of
        XVar v -> case M.lookup T.compareTyVar v variables of
          Just value -> ascend frames value
          Nothing -> Left "free ground type variable"
        XArrow a b ->
          let frame = GroundArrowLeft b
              next = frame : frames
           in seq frame (seq next (descend next a))
        XCon n args -> case args of
          [] -> ascend frames (GroundCon n [])
          first : rest ->
            let frame = GroundConArgs n [] rest
                next = frame : frames
             in seq frame (seq next (descend next first))
        XApply f a ->
          let frame = GroundApplyLeft a
              next = frame : frames
           in seq frame (seq next (descend next f))
        _ -> Left "ground specialization needs a monotype body"
      ascend frames value =
        seq
          value
          ( case frames of
              [] -> Right value
              frame : rest -> case frame of
                GroundArrowLeft right ->
                  let nextFrame = GroundArrowRight value
                      next = nextFrame : rest
                   in seq nextFrame (seq next (descend next right))
                GroundArrowRight left ->
                  ascend rest (GroundArrow left value)
                GroundApplyLeft right ->
                  let nextFrame = GroundApplyRight value
                      next = nextFrame : rest
                   in seq nextFrame (seq next (descend next right))
                GroundApplyRight left ->
                  ascend rest (GroundApply left value)
                GroundConArgs name reversed pending ->
                  let done = value : reversed
                   in seq
                        done
                        ( case pending of
                            [] -> ascend rest (GroundCon name (reverse done))
                            nextArg : more ->
                              let nextFrame = GroundConArgs name done more
                                  next = nextFrame : rest
                               in seq nextFrame (seq next (descend next nextArg))
                        )
          )
   in descend [] root

groundClosed :: GroundState -> GroundType -> Either String XType
groundClosed = groundResult (Left "ground specialization is ambiguous")

-- If a recursive contract is already closed, a type parameter used only
-- inside the implementation can remain at its bottom bound. This applies
-- to explicit proof and constructor arguments only. Evidence requests and
-- all value types still require ordinary closure. The target checker
-- validates the final instantiation and its kind.
groundResult :: Either String XType -> GroundState -> GroundType -> Either String XType
groundResult missing state ty = case groundDeref state ty of
  GroundVar _ -> missing
  GroundRigid variable -> Right (XVar variable)
  GroundArrow a b -> do x <- groundResult missing state a; y <- groundResult missing state b; Right (XArrow x y)
  GroundCon n args -> mapEither (XCon n) (traverseEither (groundResult missing state) args)
  GroundApply f a -> do x <- groundResult missing state f; y <- groundResult missing state a; Right (T.apply x y)

groundScheme variables reversed state ty = case ty of
  XForall v bound body ->
    let fresh = groundFresh state; value = fst fresh; next = snd fresh
     in do
          following <- groundBound variables next bound value
          groundScheme (M.insert T.compareTyVar v value variables) ((v, value) : reversed) following body
  _ -> mapEither (\body -> (body, reverse reversed, state)) (groundType variables ty)

-- Resolve the local type-variable slots once for an imported scheme.
-- Within a bounded prefix (count < 32) of bottom bounds, instantiation only
-- reserves successive identities lazily; groundFresh itself advances the
-- identity supply strictly so deep spines cannot build an advanceIdentity thunk.
prepareGroundScheme :: XType -> GroundState -> Either String (GroundType, [(XTyVar, GroundType)], GroundState)
prepareGroundScheme source =
  let ordinary state = groundScheme M.empty [] state source
      collect count variables reversed ty = case ty of
        XForall variable bound body ->
          let next =
                collect
                  (count + 1)
                  (M.insert T.compareTyVar variable (GroundVar count) variables)
                  ((variable, count) : reversed)
                  body
           in if count >= 32
                then ordinary
                else case bound of
                  XBot -> next
                  XBotKind _ -> next
                  _ -> ordinary
        _ ->
          let checked = groundType variables ty
              slots = reverse reversed
           in if count == 0
                then \state -> mapEither (\body -> (body, [], state)) checked
                else \state ->
                  mapEither
                    ( \body ->
                        let fresh slot = case state of
                              GroundState start _ _ _ -> GroundVar (advanceIdentity start slot)
                            rebase shape = case shape of
                              GroundVar slot -> fresh slot
                              GroundRigid _ -> shape
                              GroundArrow a b -> GroundArrow (rebase a) (rebase b)
                              GroundCon n [] -> shape
                              GroundCon n args -> GroundCon n (map rebase args)
                              GroundApply f a -> GroundApply (rebase f) (rebase a)
                            arguments = map (\(v, slot) -> (v, fresh slot)) slots
                            next = case state of
                              GroundState start known ranks serial ->
                                GroundState (advanceIdentity start count) known ranks serial
                         in (rebase body, arguments, next)
                    )
                    checked
   in collect 0 M.empty [] source

prepareGroundImport name ty =
  let prepare term =
        let instantiate = prepareGroundScheme ty
         in GroundPreparedImport
              name
              ty
              ( \state ->
                  mapEither (\(actual, arguments, next) -> (term arguments, actual, next)) (instantiate state)
              )
   in case groundImport name ty of
        GroundQuantifiedImport _ _ evidence -> prepare (GroundQuantifiedUse name evidence)
        GroundImport _ _ -> prepare (GroundVariable name ty)
        other -> other

-- Within a signed group, this import owns three fresh slots. A closed
-- first operand determines two of them outright. Keep the third slot
-- available to the ordinary unifier and retain the source telescope order.
prepareGroundApplication name scheme =
  let ordinary = prepareGroundImport name scheme
   in case groundImport name scheme of
        GroundQuantifiedImport _ _ evidence -> GroundArrowOperand ordinary (groundArrowOperand name scheme evidence)
        _ -> ordinary

groundArrowOperand :: XName -> XType -> GroundEvidencePlan -> GroundState -> GroundState -> GroundType -> Maybe (GroundArrowHead, GroundState)
groundArrowOperand name scheme evidence =
  let fallback _ _ _ = Nothing
      same x y = T.tyVarId x == T.tyVarId y
   in case scheme of
        XForall
          x
          XBot
          ( XForall
              y
              XBot
              ( XForall
                  z
                  XBot
                  ( XArrow
                      (XArrow (XVar b) (XVar c))
                      (XArrow (XArrow (XVar a) (XVar b2)) (XArrow (XVar a2) (XVar c2)))
                    )
                )
            ) ->
            let member v = same v x || same v y || same v z
                slot v = if same v x then 0 else if same v y then 1 else 2
                bSlot = slot b
                cSlot = slot c
                aSlot = slot a
                forward state following actual = case following of
                  GroundState next known ranks serial -> case actual of
                    GroundArrow domain codomain -> case state of
                      GroundState start _ _ _ ->
                        let holeId = advanceIdentity start aSlot
                            domainId = advanceIdentity start bSlot
                            codomainId = advanceIdentity start cSlot
                            term parameter =
                              let value v = if same v b then domain else if same v c then codomain else parameter
                               in GroundQuantifiedUse name evidence [(x, value x), (y, value y), (z, value z)]
                            -- Do not inspect the last private slot early at the exhaustion
                            -- boundary. The first operand has already demanded start.
                            safe = start <= 9223372036854775807 - aSlot
                            head = GroundArrowHead safe holeId domain codomain term
                            -- An empty map avoids demanding a missing lookup key. Retain one
                            -- solved slot on that transition so later unbound lookups still
                            -- demand their identity, including the checked overflow boundary.
                            saved = if IM.null known then IM.singleton domainId domain else known
                            fresh = GroundState (advanceIdentity next 1) saved ranks serial
                            forwarded = case domain of
                              GroundCon _ [] ->
                                seq
                                  domainId
                                  ( seq
                                      codomainId
                                      ( case codomain of
                                          GroundCon _ [] -> Just (head, fresh)
                                          _ -> Nothing
                                      )
                                  )
                              _ -> Nothing
                         in if IM.null known then forwarded else seq domainId forwarded
                    _ -> Nothing
             in if same a a2
                  && same b b2
                  && same c c2
                  && not (same a b || same b c || same a c)
                  && member a
                  && member b
                  && member c
                  then forward
                  else fallback
        _ -> fallback

-- A non-bottom bound can connect earlier quantifiers to a later argument.
-- Project one possible closed instance with fresh variables now; sealing
-- reconstructs the bound's actual instance proof after all uses agree.
groundBound variables state bound expected = case bound of
  XBot -> Right state
  XBotKind _ -> Right state
  _ -> do
    (actual, _, next) <- groundScheme variables [] state bound
    groundUnify next expected actual

groundEvidence :: GroundState -> XType -> [(XTyVar, GroundType)] -> Either String XComputation
groundEvidence = groundEvidenceWith groundClosed

groundEvidenceWith ::
  (GroundState -> GroundType -> Either String XType) ->
  GroundState ->
  XType ->
  [(XTyVar, GroundType)] ->
  Either String XComputation
groundEvidenceWith closeArgument state source arguments = case (source, arguments) of
  (XForall v bound body, (expected, variable) : rest) -> do
    ensure (T.tyVarId v == T.tyVarId expected) "ground quantifier identity changed"
    argument <- case bound of
      XBot -> closeArgument state variable
      XBotKind _ -> case groundClosed state variable of
        Right closed -> Right closed
        Left _ -> case closeArgument state variable of
          Right XBot -> Right bound
          other -> other
      _ -> groundClosed state variable
    let general = do
          first <- groundClosedProof bound argument
          later <- groundEvidenceWith closeArgument state (T.substitute v argument body) rest
          Right (X.compose (X.compose (case first of XRefl -> XRefl; _ -> XInner first) XElim) later)
    -- With a single bottom-bounded quantifier and an arrow body, substitution
    -- leaves the outer arrow intact and the remaining evidence is reflexive.
    case bound of
      XBot -> case body of
        XArrow _ _ -> case rest of
          [] ->
            Right
              ( case argument of
                  XBot -> XElim
                  _ -> XThen (XInner (XBottom argument)) XElim
              )
          _ -> general
        _ -> general
      _ -> general
  (_, []) -> Right XRefl
  _ -> Left "ground quantifier inventory changed"

-- The prefix of an imported scheme belongs to the binding. A closed
-- argument cannot capture or rename any of its later binders. Substitute
-- a closed non-bottom constructor once per prefix to expose the same
-- quantifiers and bottom bounds, including the original free-variable
-- checks. A dependent bound still needs the actual substitutions.
prepareGroundEvidencePlan :: XType -> GroundEvidencePlan
prepareGroundEvidencePlan scheme =
  let specialize argument source = case source of
        XForall v _ body -> T.substitute v argument body
        _ -> source
      prepare shape = case shape of
        XForall v bound body ->
          let next = prepare (T.substitute v (XCon "" []) body)
           in \closeArgument source state arguments -> case arguments of
                [] -> Right XRefl
                (expected, variable) : rest -> case bound of
                  XBot -> do
                    ensure (T.tyVarId v == T.tyVarId expected) "ground quantifier identity changed"
                    argument <- closeArgument state variable
                    let ordinary = groundEvidenceWith closeArgument state source arguments
                        first = case argument of
                          XBot -> XElim
                          _ -> XThen (XInner (XBottom argument)) XElim
                    case body of
                      XForall _ _ _ -> mapEither (X.compose first) (next closeArgument (specialize argument source) state rest)
                      XArrow _ _ -> case rest of [] -> Right first; _ -> ordinary
                      _ -> ordinary
                  _ -> groundEvidenceWith closeArgument state source arguments
        _ -> \closeArgument source state arguments -> groundEvidenceWith closeArgument state source arguments
   in GroundEvidencePlan (\closeArgument -> prepare scheme closeArgument scheme)

prepareGroundEvidence :: XType -> GroundEvidence
prepareGroundEvidence scheme =
  let GroundEvidencePlan plan = prepareGroundEvidencePlan scheme
   in GroundEvidence (plan groundClosed)

groundClosedProof :: XType -> XType -> Either String XComputation
groundClosedProof source target =
  if T.alphaEq source target
    then Right XRefl
    else case source of
      XBot -> Right (XBottom target)
      XBotKind _ -> Right (XBottom target)
      _ -> do
        -- Inside an explicit local type abstraction, open variables denote
        -- rigid parameters. Only the source's own telescope can instantiate.
        let variables = S.union T.compareTyVar (T.freeVars source) (T.freeVars target)
            rigids = M.fromList T.compareTyVar (map (\v -> (v, GroundRigid v)) (S.toList variables))
        (proposed, arguments, initial) <- groundScheme rigids [] (GroundState 0 IM.empty IM.empty 0) source
        wanted <- groundType rigids target
        solved <- groundUnify initial proposed wanted
        groundEvidence solved source arguments

-- Iterative O(1)-stack equivalent of X.plainSpineOperand: traverses left
-- application spines strictly left-to-right with an explicit heap worklist
-- so deeply nested XApp operands never consume native C stack.
groundPlainSpineOperand :: XTerm -> Bool
groundPlainSpineOperand root =
  let visit stack = case stack of
        [] -> True
        term : rest -> case term of
          XApp f a ->
            let tail1 = a : rest
                next = f : tail1
             in seq tail1 (seq next (visit next))
          XVarTerm _ -> visit rest
          XIntTerm _ -> visit rest
          XDoubleTerm _ -> visit rest
          XBoolTerm _ -> visit rest
          XStringTerm _ -> visit rest
          XPrimitive _ _ -> visit rest
          XConstructor _ _ -> visit rest
          _ -> False
      start = [root]
   in seq start (visit start)

-- Restoration may wrap every nonfinal dictionary in a type abstraction
-- and application after the first check. Reserve those levels even when
-- the grouped root will keep its original binder placement.
groundCheckGroup members = case members of
  [(_, (_, Nothing, SBindDictionaries labels _))] ->
    let count = length labels
     in if count > Wire.maxDepth Wire.defaultLimits / 2
          then id
          else groundCheckTermFrom (1 + 2 * max 0 (count - 1))
  _ -> groundCheckTerm

groundCheckTerm = groundCheckTermFrom 1

-- At this point the declaration, binders and all compact forms have
-- their final shape. Map lazily so the checker demands a single node
-- at a time. The strict depth cursor retains no chain of ancestors.
-- Each proof starts one level below its XTypeApp. Check the raw height
-- before regrouping and the conservative forest height afterwards.
groundCheckTermFrom start root =
  let limit = Wire.maxDepth Wire.defaultLimits
      proof d p =
        if not (Edit.nestedComposition p)
          then p
          else case Edit.scanProof True Edit.ignoreText limit d p Edit.unbounded Edit.unbounded of
            Just (_, _, Edit.Block high 0 result) -> if high - 1 <= limit - d then result else p
            _ -> p
      visit depth term =
        if depth >= limit
          then term
          else
            let d = depth + 1
                binding (name, ty, rhs) = (name, ty, visit (d + 2) rhs)
                branch (XAlternative pat rhs) = XAlternative pat (visit (d + 2) rhs)
             in seq
                  d
                  ( case term of
                      XAbs name ty body -> XAbs name ty (visit d body)
                      XTypeAbs v ty body -> XTypeAbs v ty (visit d body)
                      XTypeApp value p -> XTypeApp (visit d value) (proof d p)
                      XApp a b -> XApp (visit d a) (visit d b)
                      XLet name a b -> XLet name (visit d a) (visit d b)
                      XLetRec rows body -> XLetRec (map binding rows) (visit d body)
                      XCase a ty rows -> XCase (visit d a) ty (map branch rows)
                      XWithData decls body -> XWithData decls (visit d body)
                      _ -> term
                  )
   in visit start root

-- Recover the whole instantiation spine before building individual
-- XTypeApps. A compact call still carries each operand and its exact proof.
sealGroundSpine allowPhantomEvidence gamma state root =
  let collect term pending = case term of
        GroundApplication (GroundBoundUse (GroundTypeUse head ty)) operand ->
          collect head ((ty, True, operand) : pending)
        GroundApplication (GroundTypeUse head ty) operand ->
          collect head ((ty, False, operand) : pending)
        GroundLiteral (XVarTerm name) -> case pending of
          _ : _ : _ -> do
            let prepare (ty, eliminate, operand) = case groundClosed state ty of
                  Right (XCon tag []) -> case groundSealStandalone allowPhantomEvidence gamma state operand of
                    Right arg -> if groundPlainSpineOperand arg then Just (tag, eliminate, arg) else Nothing
                    _ -> Nothing
                  _ -> Nothing
            mapOptional (XInstantiationSpine name) (mapM prepare pending)
          _ -> Nothing
        _ -> Nothing
   in collect root []

-- The saturated route already has the instantiation rows. Keep their
-- operands in source order and expand only when a row needs general proof.
sealGroundProjection allowPhantomEvidence gamma state name rows =
  let applyRow result ty eliminate operand =
        let proof = case ty of
              XBot -> XElim
              _ -> X.typeApplication ty
            witness = X.instantiate result proof
         in XApp (if eliminate then X.instantiate witness XElim else witness) operand
      close (ty, eliminate, operand) = do
        actual <- groundEvidenceClosure allowPhantomEvidence state ty
        sealed <- groundSealStandalone allowPhantomEvidence gamma state operand
        Right (actual, eliminate, sealed)
      expanded result pending = case pending of
        [] -> Right result
        row : rest -> do
          (ty, eliminate, operand) <- close row
          expanded (applyRow result ty eliminate operand) rest
      collect packed pending = case pending of
        [] -> Right (XInstantiationSpine name (reverse packed))
        row : rest -> do
          (ty, eliminate, operand) <- close row
          let prefix = case packed of
                [] -> XVarTerm name
                [(tag, drops, value)] -> applyRow (XVarTerm name) (XCon tag []) drops value
                _ -> XInstantiationSpine name (reverse packed)
              ordinary = expanded (applyRow prefix ty eliminate operand) rest
          case ty of
            XCon tag [] ->
              if groundPlainSpineOperand operand
                then collect ((tag, eliminate, operand) : packed) rest
                else ordinary
            _ -> ordinary
   in collect [] rows

-- Iterative O(1)-stack substitution of polymorphic recursive peer references
-- with their type-application proofs. Safe without renaming whenever the
-- sealed term's nested XTypeAbs binders were allocated strictly above all
-- type variables occurring in the peer proofs.
instantiateLocalPeers :: Map XName XComputation -> XTerm -> XTerm
instantiateLocalPeers initialTargets root =
  if M.null initialTargets
    then root
    else
      let finishSpine targets fn revRows =
            let finalRows = reverse revRows
             in case M.lookup X.compareName fn targets of
                  Nothing ->
                    if all (\(_, _, op) -> groundPlainSpineOperand op) finalRows
                      then XInstantiationSpine fn finalRows
                      else
                        let step acc (tag, elim, arg) =
                              let first = XInner (XBottom (XCon tag []))
                                  comp = XThen first (if elim then XThen XElim XElim else XElim)
                               in XApp (XTypeApp acc comp) arg
                         in foldlStrict step (XVarTerm fn) finalRows
                  Just proof ->
                    let headTerm = X.instantiate (XVarTerm fn) proof
                        step acc (tag, elim, arg) =
                          let first = XInner (XBottom (XCon tag []))
                              comp = XThen first (if elim then XThen XElim XElim else XElim)
                           in XApp (XTypeApp acc comp) arg
                     in foldlStrict step headTerm finalRows
          dropPattern targets pat = case pat of
            XDefaultPattern Nothing -> targets
            XDefaultPattern (Just n) -> M.delete X.compareName n targets
            XConstructorPattern _ fields ->
              let go m xs =
                    if M.null m
                      then m
                      else case xs of
                        [] -> m
                        Nothing : rest -> go m rest
                        Just n : rest ->
                          let next = M.delete X.compareName n m
                           in seq next (go next rest)
               in go targets fields
          dropDefs targets defs =
            if M.null targets
              then targets
              else case defs of
                [] -> targets
                (n, _, _) : rest ->
                  let next = M.delete X.compareName n targets
                   in seq next (dropDefs next rest)
          stepAlts targets rest scrut ty done pending = case pending of
            [] ->
              let res = XCase scrut ty (reverse done)
               in seq res (ascend rest res)
            alt@(XAlternative pat rhsAlt) : more ->
              let inner = dropPattern targets pat
               in if M.null inner
                    then
                      let nextDone = alt : done
                       in seq nextDone (stepAlts targets rest scrut ty nextDone more)
                    else
                      let fr = SelfCaseAlts targets scrut ty done pat more
                          next = fr : rest
                       in seq inner (seq fr (seq next (descend inner next rhsAlt)))
          descend targets frames node = case node of
            XVarTerm n -> case M.lookup X.compareName n targets of
              Just proof ->
                let res = X.instantiate node proof
                 in seq res (ascend frames res)
              Nothing -> ascend frames node
            XAbs binder ty bodyTerm ->
              let inner = M.delete X.compareName binder targets
               in if M.null inner
                    then ascend frames node
                    else
                      let fr = SelfAbs binder ty
                          next = fr : frames
                       in seq inner (seq fr (seq next (descend inner next bodyTerm)))
            XApp f a ->
              let fr = SelfAppLeft targets a
                  next = fr : frames
               in seq fr (seq next (descend targets next f))
            XTypeAbs v bound bodyTerm ->
              let fr = SelfTypeAbs v bound
                  next = fr : frames
               in seq fr (seq next (descend targets next bodyTerm))
            XInstantiationSpine fn rows -> case rows of
              [] -> ascend frames (finishSpine targets fn [])
              (tag, elim, op) : more ->
                let fr = SelfSpine targets fn [] tag elim more
                    next = fr : frames
                 in seq fr (seq next (descend targets next op))
            XTypeApp bodyTerm comp ->
              let fr = SelfTypeApp comp
                  next = fr : frames
               in seq fr (seq next (descend targets next bodyTerm))
            XLet binder rhsTerm bodyTerm ->
              let fr = SelfLetRhs targets binder bodyTerm
                  next = fr : frames
               in seq fr (seq next (descend targets next rhsTerm))
            XLetRec defs bodyTerm ->
              let inner = dropDefs targets defs
               in if M.null inner
                    then ascend frames node
                    else case defs of
                      [] ->
                        let fr = SelfLetRecBody []
                            next = fr : frames
                         in seq inner (seq fr (seq next (descend inner next bodyTerm)))
                      (n, ty, rhsTerm) : more ->
                        let fr = SelfLetRecRhs inner [] n ty more bodyTerm
                            next = fr : frames
                         in seq inner (seq fr (seq next (descend inner next rhsTerm)))
            XCase scrut ty alts ->
              let fr = SelfCaseScrut targets ty alts
                  next = fr : frames
               in seq fr (seq next (descend targets next scrut))
            XWithData ds bodyTerm ->
              let fr = SelfWithData ds
                  next = fr : frames
               in seq fr (seq next (descend targets next bodyTerm))
            _ -> ascend frames node
          ascend frames val = case frames of
            [] -> val
            fr : rest -> case fr of
              SelfAbs binder ty ->
                let res = XAbs binder ty val
                 in seq res (ascend rest res)
              SelfAppLeft targets a ->
                let nextFr = SelfAppRight val
                    next = nextFr : rest
                 in seq nextFr (seq next (descend targets next a))
              SelfAppRight f ->
                let res = XApp f val
                 in seq res (ascend rest res)
              SelfTypeAbs v bound ->
                let res = XTypeAbs v bound val
                 in seq res (ascend rest res)
              SelfTypeApp comp ->
                let res = XTypeApp val comp
                 in seq res (ascend rest res)
              SelfLetRhs targets binder bodyTerm ->
                let inner = M.delete X.compareName binder targets
                 in if M.null inner
                      then
                        let res = XLet binder val bodyTerm
                         in seq res (ascend rest res)
                      else
                        let nextFr = SelfLetBody binder val
                            next = nextFr : rest
                         in seq inner (seq nextFr (seq next (descend inner next bodyTerm)))
              SelfLetBody binder rhsTerm ->
                let res = XLet binder rhsTerm val
                 in seq res (ascend rest res)
              SelfSpine targets fn done tag elim pending ->
                let nextDone = (tag, elim, val) : done
                 in seq
                      nextDone
                      ( case pending of
                          [] ->
                            let res = finishSpine targets fn nextDone
                             in seq res (ascend rest res)
                          (t2, e2, o2) : more ->
                            let nextFr = SelfSpine targets fn nextDone t2 e2 more
                                next = nextFr : rest
                             in seq nextFr (seq next (descend targets next o2))
                      )
              SelfLetRecRhs inner done n ty pending bodyTerm ->
                let nextDone = (n, ty, val) : done
                 in seq
                      nextDone
                      ( case pending of
                          [] ->
                            let nextFr = SelfLetRecBody (reverse nextDone)
                                next = nextFr : rest
                             in seq nextFr (seq next (descend inner next bodyTerm))
                          (n2, ty2, rhs2) : more ->
                            let nextFr = SelfLetRecRhs inner nextDone n2 ty2 more bodyTerm
                                next = nextFr : rest
                             in seq nextFr (seq next (descend inner next rhs2))
                      )
              SelfLetRecBody defs ->
                let res = XLetRec defs val
                 in seq res (ascend rest res)
              SelfCaseScrut targets ty alts -> stepAlts targets rest val ty [] alts
              SelfCaseAlts targets scrut ty done pat pending ->
                let nextDone = XAlternative pat val : done
                 in seq nextDone (stepAlts targets rest scrut ty nextDone pending)
              SelfWithData ds ->
                let res = XWithData ds val
                 in seq res (ascend rest res)
       in descend initialTargets [] root

groundSeal = groundSealIn M.empty

-- In recursive groups only constructor and explicit type arguments may
-- default to bottom. Imported evidence and compact projections must close
-- exactly. The standalone fallback also permits phantom evidence.
groundSealIn = groundSealUsing groundClosed False

groundSealRecursive = groundSealUsing (groundResult (Right XBot)) False M.empty

groundEvidenceClosure allowPhantomEvidence =
  if allowPhantomEvidence then groundResult (Right XBot) else groundClosed

groundSealStandalone allowPhantomEvidence =
  groundSealUsing (groundEvidenceClosure allowPhantomEvidence) allowPhantomEvidence

groundSealUsing closeArgument allowPhantomEvidence gamma state term = case term of
  GroundLiteral value -> Right value
  -- Scope the rigid images to this RHS. Each use was inferred against a
  -- separate fresh instance, and sealing requires all its arguments.
  GroundAbstract slots rhs -> do
    let GroundState count known ranks serial = state
        first = foldlStrict (\n v -> max n (advanceIdentity (T.tyVarId v) 1)) 0 (M.keys gamma)
        variable i = XTyVar (advanceIdentity first i)
        prefix = map (\(i, k) -> (variable i, T.bottomKind k)) slots
        scope = foldlStrict (\current (v, bound) -> M.insert T.compareTyVar v bound current) gamma prefix
        installed = foldlStrict (\current (i, _) -> IM.insert i (GroundRigid (variable i)) current) known slots
    mapEither (groundAbstract prefix) (groundSealUsing closeArgument allowPhantomEvidence scope (GroundState count installed ranks serial) rhs)
  GroundVariable name scheme arguments ->
    mapEither
      (X.instantiate (XVarTerm name))
      (groundEvidenceWith (groundEvidenceClosure allowPhantomEvidence) state scheme arguments)
  GroundQuantifiedUse name (GroundEvidencePlan evidence) arguments -> mapEither (X.instantiate (XVarTerm name)) (evidence (groundEvidenceClosure allowPhantomEvidence) state arguments)
  GroundPrimitive primitive arguments -> mapEither (XPrimitive primitive) (traverseEither (groundClosed state) arguments)
  GroundLambda name _ ty body -> do actual <- groundClosed state ty; value <- groundSealUsing closeArgument allowPhantomEvidence gamma state body; Right (XAbs name actual value)
  GroundApplication f a -> case sealGroundSpine allowPhantomEvidence gamma state term of
    Just compact -> Right compact
    Nothing -> case f of
      GroundApplication f0 a0 -> case f0 of
        GroundApplication f1 a1 -> case f1 of
          GroundApplication _ _ ->
            let peelSpine args node = case node of
                  GroundApplication fun arg ->
                    let nextArgs = arg : args
                     in seq nextArgs (peelSpine nextArgs fun)
                  _ -> (node, args)
                applyArgs acc args = case args of
                  [] -> Right acc
                  arg : rest -> do
                    sealedArg <- groundSealUsing closeArgument allowPhantomEvidence gamma state arg
                    let nextAcc = XApp acc sealedArg
                     in seq nextAcc (applyArgs nextAcc rest)
             in case peelSpine [a1, a0, a] f1 of
                  (headNode, args) -> do
                    sealedHead <- groundSealUsing closeArgument allowPhantomEvidence gamma state headNode
                    applyArgs sealedHead args
          _ -> do x <- groundSealUsing closeArgument allowPhantomEvidence gamma state f; y <- groundSealUsing closeArgument allowPhantomEvidence gamma state a; Right (XApp x y)
        _ -> do x <- groundSealUsing closeArgument allowPhantomEvidence gamma state f; y <- groundSealUsing closeArgument allowPhantomEvidence gamma state a; Right (XApp x y)
      _ -> do x <- groundSealUsing closeArgument allowPhantomEvidence gamma state f; y <- groundSealUsing closeArgument allowPhantomEvidence gamma state a; Right (XApp x y)
  GroundProjectionApplication name rows -> sealGroundProjection allowPhantomEvidence gamma state name rows
  GroundBoundUse _ -> sealGroundUses closeArgument allowPhantomEvidence gamma state term
  GroundCoerce name ty body ->
    let peel acc node = case node of
          GroundCoerce cName cTy inner -> do
            dom <- groundClosed state cTy
            let next = (cName, dom) : acc
             in seq next (peel next inner)
          _ -> Right (acc, node)
        wrap inner (cName, dom) =
          let next = XApp (XAbs cName dom (XVarTerm cName)) inner
           in seq next next
     in do
          dom0 <- groundClosed state ty
          (frames, leaf) <- peel [(name, dom0)] body
          -- An undirected abstraction can be specialized by the coercion
          -- after inference. Preserve its erased pointer parameter.
          ensure (groundInnerRepFrom True state leaf) "ground coercion inner representation"
          sealedLeaf <- groundSealUsing closeArgument allowPhantomEvidence gamma state leaf
          Right (foldlStrict wrap sealedLeaf frames)
  GroundTypeUse _ _ -> sealGroundUses closeArgument allowPhantomEvidence gamma state term
  GroundConstructor name arguments -> mapEither (XConstructor name) (traverseEither (closeArgument state) arguments)
  GroundCase scrutinee _ _ result alternatives -> do
    subject <- groundSealUsing closeArgument allowPhantomEvidence gamma state scrutinee
    ty <- groundClosed state result
    branches <- traverseEither (\(pattern, body) -> mapEither (XAlternative pattern) (groundSealUsing closeArgument allowPhantomEvidence gamma state body)) alternatives
    Right (XCase subject ty branches)
  GroundLet name _ rhs body -> do
    value <- groundSealUsing closeArgument allowPhantomEvidence gamma state rhs
    result <- groundSealUsing closeArgument allowPhantomEvidence gamma state body
    Right (XLet name value result)
  GroundLetRec name _ slots bindingType rhs body ->
    if null slots
      then do
        actual <- groundClosed state bindingType
        value <- groundSealUsing closeArgument allowPhantomEvidence gamma state rhs
        result <- groundSealUsing closeArgument allowPhantomEvidence gamma state body
        Right (XLetRec [(name, actual, value)] result)
      else do
        let GroundState count known ranks serial = state
            first = foldlStrict (\n v -> max n (advanceIdentity (T.tyVarId v) 1)) 0 (M.keys gamma)
            variable i = XTyVar (advanceIdentity first i)
            prefix = map (\(i, k) -> (variable i, T.bottomKind k)) slots
            scope = foldlStrict (\current (v, bound) -> M.insert T.compareTyVar v bound current) gamma prefix
            installed = foldlStrict (\current (i, _) -> IM.insert i (GroundRigid (variable i)) current) known slots
            rigidState = GroundState count installed ranks serial
            proof = foldlStrict (\acc (v, _) -> X.compose acc (X.typeApplication (XVar v))) XRefl prefix
        monoTy <- groundClosed rigidState bindingType
        let scheme = foldr (\(v, bound) -> XForall v bound) monoTy prefix
        rawRhs <- groundSealUsing closeArgument allowPhantomEvidence scope rigidState rhs
        let value = groundAbstract prefix (instantiateLocalPeers (M.singleton name proof) rawRhs)
        result <- groundSealUsing closeArgument allowPhantomEvidence gamma state body
        Right (XLetRec [(name, scheme, value)] result)
  GroundLetRecGroup _ rows body -> do
    members <-
      traverseEither
        ( \(name, wanted, rhs) -> do
            ty <- groundClosed state wanted
            value <- groundSealUsing closeArgument allowPhantomEvidence gamma state rhs
            Right (name, ty, value)
        )
        rows
    result <- groundSealUsing closeArgument allowPhantomEvidence gamma state body
    Right (XLetRec members result)
  GroundWanted _ _ resolve -> resolve gamma state

-- Close the head first, then the type arguments from inside out. Keep
-- the original association until the surrounding wire depth is known.
sealGroundUses closeArgument allow gamma state root =
  let collect term pending = case term of
        GroundTypeUse body arg -> let more = Just arg : pending in seq more (collect body more)
        GroundBoundUse body -> let more = Nothing : pending in seq more (collect body more)
        _ -> case groundSealUsing closeArgument allow gamma state term of
          Left why -> Left why
          Right value -> case value of
            XTypeApp body previous -> apply body previous pending
            _ -> apply value XRefl pending
      apply body previous pending = case pending of
        [] -> Right (XTypeApp body previous)
        step : rest ->
          let push proof = let joined = X.compose previous proof in seq joined (apply body joined rest)
           in case step of
                Nothing -> push XElim
                Just argument -> case closeArgument state argument of
                  Left why -> Left why
                  Right ty -> case ty of
                    XBot -> push (if allow then XElim else X.typeApplication ty)
                    _ -> push (X.typeApplication ty)
   in collect root []

groundApply f a = case f of
  GroundCon name args -> GroundCon name (append args [a])
  _ -> GroundApply f a

groundField :: Map String GroundType -> Field -> Either String GroundType
groundField scope field = case field of
  Parameter name -> case M.lookup compareString name scope of
    Nothing -> Left "unbound ground constructor parameter"
    Just ty -> Right ty
  Function a b -> do x <- groundField scope a; y <- groundField scope b; Right (GroundArrow x y)
  Applied name types -> mapEither (GroundCon name) (traverseEither (groundField scope) types)
  Application f a -> do x <- groundField scope f; y <- groundField scope a; Right (groundApply x y)
  Quantified _ _ _ -> Left "polymorphic constructor field requires general inference"

groundParameters state parameters = do
  (arguments, next) <-
    foldM
      ( \(reversed, current) _ ->
          case groundFresh current of (ty, following) -> Right (ty : reversed, following)
      )
      ([], state)
      parameters
  Right (reverse arguments, next)

groundConstructorTypes datatypes state name = do
  (declaration, constructor) <- Data.lookupConstructor datatypes name
  let parameters = Data.datatypeParameters declaration
  (actual, next) <- groundParameters state parameters
  let scope = M.fromList compareString (zip parameters actual)
  fields <- traverseEither (groundField scope) (Data.constructorFields constructor)
  Right (Data.datatypeName declaration, actual, fields, next)

groundCandidateReference ::
  Map Int GroundBinding ->
  Map String GroundBinding ->
  (EvidenceRole, TermRef) ->
  Either String (EvidenceRole, GroundBinding)
groundCandidateReference globals names (role, ref) = case ( case ref of
                                                              LocalRef _ -> Nothing
                                                              LexicalRef name -> M.lookup compareString name names
                                                              DeclRef identity _ -> M.lookup compareInt (V.toInt identity) globals
                                                          ) of
  Just (GroundGeneric _ _ _) -> Left "polymorphic local evidence requires general inference"
  Just binding -> Right (role, binding)
  Nothing -> Left "ground evidence candidate is out of scope"

groundCandidateWith local imported binding = case binding of
  GroundLocal name ty -> local name ty
  GroundGeneric name _ ty -> local name ty
  GroundDeferred name scheme -> imported name scheme
  GroundImport name scheme -> imported name scheme
  GroundQuantifiedImport name scheme _ -> imported name scheme
  GroundPreparedImport name scheme _ -> imported name scheme
  GroundUnaryImport name scheme _ _ _ -> imported name scheme
  GroundPrincipalSelector name scheme _ -> imported name scheme
  GroundArrowOperand original _ -> groundCandidateWith local imported original

groundCandidateType state =
  groundCandidateWith
    (\name ty -> mapEither (name,) (groundClosed state ty))
    (\name scheme -> Right (name, scheme))

-- Declaration slots in the initial environment cannot be rebound by
-- groundBindLocal. Share only their immutable schemes, in request order.
groundModuleContext = groundModuleContextWith GroundSingleUseLets

groundModuleContextWith localLets datatypes globals expression =
  let first =
        Dependency.fileOccurrencesUsing
          False
          True
          (\_ rest -> rest)
          (\_ _ _ (CandidateEnvironment _ refs) _ -> Just refs)
          Nothing
          expression
      declared (role, ref) = case ref of
        DeclRef slot _ -> case M.lookup compareInt (V.toInt slot) globals of
          Just binding ->
            groundCandidateWith
              (\_ _ -> Nothing)
              (\name ty -> Just (role, name, ty))
              binding
          Nothing -> Nothing
        _ -> Nothing
      same (a, lhs) (b, rhs) =
        Evidence.sameRole a b
          && ( case (lhs, rhs) of
                 (DeclRef i _, DeclRef j _) -> V.toInt i == V.toInt j
                 _ -> False
             )
      prepared = case first of
        Just refs -> mapOptional (\rows -> (refs, Evidence.scopedResolver datatypes rows)) (mapM declared refs)
        Nothing -> Nothing
      select refs = case prepared of
        Just (expected, resolve) -> if eqList same expected refs then Just resolve else Nothing
        Nothing -> Nothing
   in GroundModuleContext localLets datatypes [] select

groundLocalSlots context = case context of
  GroundLocals slots _ -> slots
  GroundRigids _ _ outer -> groundLocalSlots outer
  GroundLocalScopeRoot outer -> groundLocalSlots outer
  _ -> IM.empty

groundRigidKinds context = case context of
  GroundLocals _ outer -> groundRigidKinds outer
  GroundRigids _ kinds outer -> M.union T.compareTyVar kinds (groundRigidKinds outer)
  GroundLocalScopeRoot outer -> groundRigidKinds outer
  _ -> M.empty

groundCheckedContext context = case context of
  GroundLocals _ outer -> groundCheckedContext outer
  GroundRigids checked _ outer -> checked || groundCheckedContext outer
  GroundLocalScopeRoot outer -> groundCheckedContext outer
  _ -> False

-- Mirrors Constraint.WantedRoot: non-checked local bindings attach
-- CWantedScope parameters to their own generalization node (True), while
-- top-level declarations and checked bodies pin them to wantedRootOuter (False).
groundLocalWantedContext context = case context of
  GroundLocals _ outer -> groundLocalWantedContext outer
  GroundRigids checked _ outer -> not checked && groundLocalWantedContext outer
  GroundLocalScopeRoot outer -> not (groundCheckedContext outer)
  _ -> False

groundEnterLocalWanted context = case context of
  GroundLocalScopeRoot _ -> context
  GroundLocals _ (GroundLocalScopeRoot _) -> context
  GroundLocals slots outer ->
    if groundCheckedContext outer || groundLocalWantedContext outer
      then context
      else GroundLocals slots (GroundLocalScopeRoot outer)
  _ ->
    if groundCheckedContext context || groundLocalWantedContext context
      then context
      else GroundLocalScopeRoot context

groundLocalScope context (Binder i _) value =
  let base = case context of
        GroundLocals _ outer -> outer
        _ -> context
   in GroundLocals (IM.insert (V.toInt i) value (groundLocalSlots context)) base

groundGivenContext context globals names bindings =
  let replace scope givens = case scope of
        GroundLocals slots outer -> GroundLocals slots (replace outer givens)
        GroundRigids checked kinds outer -> GroundRigids checked kinds (replace outer givens)
        GroundLocalScopeRoot outer -> GroundLocalScopeRoot (replace outer givens)
        GroundContext policy datatypes _ -> GroundContext policy datatypes givens
        GroundModuleContext policy datatypes _ select -> GroundModuleContext policy datatypes givens select
   in mapEither
        (replace context)
        (traverseEither (\name -> groundCandidateReference globals names (GivenEvidence, LexicalRef name)) bindings)

-- Evidence is selected after the ordinary argument constraints determine
-- the wanted type. Use the same ordered inventories and proof checker as
-- the graph elaborator, including replacement of a lexical given frame.
groundWanted = groundWantedUsing (\_ -> Nothing)

groundWantedUsing select datatypes scoped localScoped givens globals names refs dictionary state = do
  let matched = if scoped then select refs else Nothing
  case matched of
    Just _ -> Right ()
    Nothing -> ensure (not scoped || all (\(_, ref) -> hasDeclRef ref) refs) "lexical binding in module evidence environment"
  declaration <- Data.lookupDatatype datatypes dictionary
  candidates <- case matched of
    Just _ -> Right []
    Nothing -> traverseEither (groundCandidateReference globals names) refs
  (arguments, next) <- groundParameters state (Data.datatypeParameters declaration)
  let wanted = GroundCon dictionary arguments
      resolve gamma solved = do
        ty <- groundClosed solved wanted
        let types =
              traverseEither
                ( \(role, binding) -> do
                    (name, scheme) <- groundCandidateType solved binding
                    Right (role, name, scheme)
                )
        let inScope resolveFrom = do
              locals <- types givens
              mapLeft Evidence.evidenceFailureMessage (resolveFrom gamma locals ty)
        case matched of
          Just prepared -> inScope prepared
          Nothing -> do
            authorized <- types candidates
            if scoped
              then inScope (Evidence.scopedResolver datatypes authorized)
              else Evidence.resolveDictionary datatypes gamma authorized ty
  Right (GroundWanted localScoped wanted resolve, wanted, next)

groundName (GroundState count known ranks serial) hint =
  let nextSerial = advanceIdentity serial 1
   in seq nextSerial (XName serial (Constraint.targetNameHint hint), GroundState count known ranks nextSerial)

groundBindLocal globals names state identity hint ty = do
  let named = groundName state hint; name = fst named; binding = GroundLocal name ty
  case identity of
    Nothing -> Right (name, globals, M.insert compareString hint binding names, snd named)
    Just slot -> do
      let i = V.toInt slot
      ensure (not (M.member compareInt i globals)) "ground binder identity already in scope"
      Right (name, M.insert compareInt i binding globals, names, snd named)

data GroundBound = GroundBound XName GroundContext (Map Int GroundBinding) (Map String GroundBinding) GroundState

groundBindSlot ::
  GroundContext ->
  Map Int GroundBinding ->
  Map String GroundBinding ->
  GroundState ->
  Maybe Binder ->
  Maybe (V.Index Declaration) ->
  String ->
  GroundType ->
  Either String GroundBound
groundBindSlot context globals names state slot identity hint ty = case slot of
  Nothing -> do
    (name, scope, locals, next) <- groundBindLocal globals names state identity hint ty
    Right (GroundBound name context scope locals next)
  Just binder -> case groundName state hint of
    (name, next) -> Right (GroundBound name (groundLocalScope context binder (GroundLocal name ty)) globals names next)

groundPattern context datatypes names state subject pattern =
  let constructor name hints slots = do
        (owner, arguments, fields, next) <- groundConstructorTypes datatypes state name
        ensure (length fields == length hints) "ground pattern arity mismatch"
        solved <- groundUnify next subject (GroundCon owner arguments)
        let named = catMaybes hints; boundSlots = catMaybes slots
        ensure
          ( length named
              == S.size (S.fromList compareString named)
              && length boundSlots
              == IS.size (IS.fromList (map (\(Binder i _) -> V.toInt i) boundSlots))
          )
          "duplicate ground pattern variable"
        (reversed, within, scope, current) <-
          foldM
            ( \(rs, within, scope, current) ((hint, slot), ty) -> case hint of
                Nothing -> Right (Nothing : rs, within, scope, current)
                Just n ->
                  let fresh = groundName current n
                      field = fst fresh
                      value = GroundLocal field ty
                      enter c e = Right (Just field : rs, c, e, snd fresh)
                   in case slot of
                        Nothing -> enter within (M.insert compareString n value scope)
                        Just binder -> enter (groundLocalScope within binder value) scope
            )
            ([], context, names, solved)
            (zip (zip hints slots) fields)
        Right (XConstructorPattern name (reverse reversed), within, scope, current)
   in case pattern of
        SDefaultPattern Nothing -> Right (XDefaultPattern Nothing, context, names, state)
        SLocalVariablePattern binder -> case groundName state (binderSpelling binder) of
          (name, next) -> Right (XDefaultPattern (Just name), groundLocalScope context binder (GroundLocal name subject), names, next)
        SDefaultPattern (Just hint) -> case groundName state hint of
          (name, next) -> Right (XDefaultPattern (Just name), context, M.insert compareString hint (GroundLocal name subject) names, next)
        SConstructorPattern name hints -> constructor name hints (map (const Nothing) hints)
        SLocalConstructorPattern name fields -> constructor name (map (mapOptional binderSpelling) fields) fields
        _ -> Left "ground case requires a lowered pattern"

groundUse state binding = case binding of
  Nothing -> Left "unknown ground variable"
  -- Freshen just the variables generalized at the local binding. Other
  -- slots keep their links to the surrounding monomorphic environment.
  Just (GroundGeneric name slots ty) ->
    let fresh (found, term, before) i =
          case groundFresh before of
            (hole, next) ->
              let updated = IM.insert i hole found; applied = GroundTypeUse term hole
               in seq updated (seq applied (updated, applied, next))
        (images, term, after) = foldlStrict fresh (IM.empty, GroundLiteral (XVarTerm name), state) slots
        image t = case groundDeref state t of
          v@(GroundVar i) -> IM.findWithDefault v i images
          v@(GroundRigid _) -> v
          GroundCon n children -> GroundCon n (map image children)
          GroundArrow a b -> GroundArrow (image a) (image b)
          GroundApply f a -> GroundApply (image f) (image a)
     in Right (term, image ty, after)
  Just (GroundLocal name ty) -> Right (GroundLiteral (XVarTerm name), ty, state)
  -- A higher-order consumer can determine the selector's whole monotype.
  -- The ordinary import instantiation must account for every result bound
  -- and produce a closed proof. A polymorphic remainder still falls back.
  Just (GroundPrincipalSelector name ty _) -> groundUse state (Just (GroundImport name ty))
  Just (GroundDeferred n ty) -> groundUse state (Just (prepareGroundApplication n ty))
  Just (GroundArrowOperand ordinary _) -> groundUse state (Just ordinary)
  Just (GroundPreparedImport _ _ instantiate) -> instantiate state
  Just (GroundUnaryImport name ty _ _ _) -> groundUse state (Just (GroundImport name ty))
  Just (GroundQuantifiedImport name ty evidence) -> do
    (actual, arguments, next) <- groundScheme M.empty [] state ty
    Right (GroundQuantifiedUse name evidence arguments, actual, next)
  Just (GroundImport name ty) -> do
    (actual, arguments, next) <- groundScheme M.empty [] state ty
    Right (GroundVariable name ty arguments, actual, next)

-- A closed primitive does not consume the group's type-variable supply.
-- Its signature and its sealed term depend only on the primitive ABI.
closedGroundPrimitive primitive = do
  ty <- Check.closedPrimitiveType primitive
  actual <- groundType M.empty ty
  Right (GroundLiteral (XPrimitive primitive []), actual)

closedGroundPrimitives :: IntMap (Either String (GroundTerm, GroundType))
closedGroundPrimitives = IM.fromList (map (\p -> (Primitive.primitiveCode p, closedGroundPrimitive p)) Primitive.allPrimitives)

groundPrimitive state primitive = case Primitive.primitiveSignature primitive of
  ([], _) ->
    mapEither
      (\(term, ty) -> (term, ty, state))
      (IM.findWithDefault (closedGroundPrimitive primitive) (Primitive.primitiveCode primitive) closedGroundPrimitives)
  (variables, signature) -> do
    ensure
      (all (\(_, kind) -> case kind of Star -> True; _ -> False) variables)
      "higher-kinded primitive requires general inference"
    let entries = zip (map fst variables) (map XTyVar (range 0 (length variables - 1)))
    ty <- T.instantiateField (M.fromList compareString (map (\(n, v) -> (n, XVar v)) entries)) signature
    (known, reversed, next) <-
      foldM
        ( \(known, reversed, current) (_, v) ->
            let fresh = groundFresh current; hole = fst fresh; following = snd fresh
             in Right (M.insert T.compareTyVar v hole known, hole : reversed, following)
        )
        (M.empty, [], state)
        entries
    actual <- groundType known ty
    Right (GroundPrimitive primitive (reverse reversed), actual, next)

groundInfer = groundInferIn (GroundContext GroundSingleUseLets Data.emptyDataEnv [])

-- A declared selector can bind types after receiving its dictionary.
-- Admit only a direct, resolved call with bottom bounds along the result
-- spine. Its operands keep their own constraints and final xMLF checks.
-- A result binder may be eliminated at its exact bound when its only
-- occurrence is the final result. Its argument domains can mention any
-- outer type variable, but never this binder. Each domain is still checked
-- as a monotype when the actual arguments are consumed.
groundPushStrict items stack = case items of
  [] -> stack
  item : more ->
    let next = item : stack
     in seq next (groundPushStrict more next)

tyVarFreeIn variable root =
  let worklist stack = case stack of
        [] -> False
        ty : rest -> case ty of
          XVar other ->
            if T.equalTyVar variable other
              then True
              else worklist rest
          XBot -> worklist rest
          XBotKind _ -> worklist rest
          XArrow a b ->
            let tail1 = b : rest
                next = a : tail1
             in seq tail1 (seq next (worklist next))
          XCon _ args -> worklist (groundPushStrict args rest)
          XApply f a ->
            let tail1 = a : rest
                next = f : tail1
             in seq tail1 (seq next (worklist next))
          XForall binder bound body ->
            if T.equalTyVar variable binder
              then
                let next = bound : rest
                 in seq next (worklist next)
              else
                let tail1 = body : rest
                    next = bound : tail1
                 in seq tail1 (seq next (worklist next))
      start = [root]
   in seq start (worklist start)

groundBoundArrow variable bound body =
  let visit domains ty = case ty of
        XArrow domain rest ->
          if tyVarFreeIn variable domain
            then Nothing
            else
              let nextDomains = domain : domains
               in seq nextDomains (visit nextDomains rest)
        XVar result ->
          if T.equalTyVar variable result
            then
              let erased = foldlStrict (\acc domain -> XArrow domain acc) bound domains
               in seq erased (Just erased)
            else Nothing
        _ -> Nothing
   in case body of
        XArrow _ _ -> visit [] body
        _ -> Nothing

groundProjectionLayout ty =
  let findSelected target index binders = case binders of
        [] -> 0 - 1
        a : rest ->
          if T.equalTyVar a target
            then index
            else
              let prev = index - 1
               in seq prev (findSelected target prev rest)
      walk index binders source = case source of
        XForall a XBot (XForall r bound (XArrow (XVar input) (XVar output))) ->
          if T.equalTyVar a input && T.equalTyVar r output && not (T.equalTyVar a r)
            then
              let nextIndex = index + 1
                  nextBinders = a : binders
               in seq nextIndex (seq nextBinders (walk nextIndex nextBinders bound))
            else Nothing
        XForall a XBot (XArrow (XVar input) (XVar output)) ->
          if T.equalTyVar a input
            then
              let width = index + 1
                  selected =
                    if T.equalTyVar a output
                      then index
                      else
                        let prev = index - 1
                         in seq prev (findSelected output prev binders)
               in if width >= 2 && selected >= 0 then seq width (seq selected (Just (width, selected))) else Nothing
            else Nothing
        _ -> Nothing
   in walk 0 [] ty

groundApplyCall function functionType argument argumentType following =
  case groundFresh following of
    (allocated, fresh) ->
      let applied = GroundApplication function argument
       in seq
            applied
            ( case groundDeref following functionType of
                GroundArrow domain result ->
                  -- The result already belongs to this type. Preserve the identity
                  -- supply but avoid storing an alias for a new result variable.
                  case groundUnify fresh domain argumentType of
                    Left message -> Left message
                    Right solved -> Right (applied, result, solved)
                unknown ->
                  case groundUnify fresh unknown (GroundArrow argumentType allocated) of
                    Left message -> Left message
                    Right solved -> Right (applied, allocated, solved)
            )

groundImportedApplication context globals names state expression =
  let inChecked = groundCheckedContext context
      prependVars vars tail = case vars of
        [] -> tail
        v : rest ->
          let next = SVar v : tail
           in seq next (prependVars rest next)
      spine term arguments = case term of
        SApp f a ->
          let next = a : arguments
           in seq next (spine f next)
        SApplyDictionaries function dictionaries ->
          spine (referenceExpr function) (prependVars (reverse dictionaries) arguments)
        SCallSite _ _ body -> spine body arguments
        SSourceDefinition body -> spine body arguments
        SGlobal i _ -> (M.lookup compareInt (V.toInt i) globals, arguments)
        SVar n -> (M.lookup compareString n names, arguments)
        _ -> (Nothing, arguments)
      imported binding = case binding of
        GroundGeneric _ _ _ -> Left "direct selector needs an imported scheme"
        GroundLocal _ _ -> Left "direct selector needs an imported scheme"
        GroundArrowOperand original _ -> imported original
        _ -> groundCandidateType state binding
      nested seen ty = case ty of
        XForall _ _ body -> if seen then True else nested False body
        XArrow _ body -> nested True body
        _ -> False
      instantiateArgument eliminate actual ty =
        let prepared = GroundTypeUse actual ty
         in if eliminate then GroundBoundUse prepared else prepared
      argumentType independent variables actual tail rest following =
        case rest of
          [] -> Left "direct selector needs a saturated argument"
          argument : remaining ->
            case groundInferIn context globals names following argument of
              Left message -> Left message
              Right (operand, ty, solved) ->
                let fn = instantiateArgument (snd independent) actual ty
                    bindings = M.insert T.compareTyVar (fst independent) ty variables
                    applied = GroundApplication fn operand
                 in seq fn (seq bindings (seq applied (apply bindings applied tail remaining solved)))
      apply variables actual ty arguments following =
        let ordinary = applyOrdinary variables actual ty arguments following
            solved a result tail = argumentType (a, result) variables actual tail arguments following
         in if null arguments
              then ordinary
              else case ty of
                XForall a XBot (XForall r bound (XArrow (XVar input) (XVar output))) ->
                  if T.equalTyVar a input && T.equalTyVar r output && not (T.equalTyVar a r)
                    then solved a True bound
                    else ordinary
                XForall a XBot (XArrow (XVar input) result) ->
                  if T.equalTyVar a input then solved a False result else ordinary
                _ -> ordinary
      monotypeWorklist boundVars stack = case stack of
        [] -> True
        ty : rest -> case ty of
          XVar v -> if S.member T.compareTyVar v boundVars then monotypeWorklist boundVars rest else False
          XArrow a b ->
            let tail1 = b : rest
                next = a : tail1
             in seq tail1 (seq next (monotypeWorklist boundVars next))
          XCon _ args -> monotypeWorklist boundVars (groundPushStrict args rest)
          XApply f a ->
            let tail1 = a : rest
                next = f : tail1
             in seq tail1 (seq next (monotypeWorklist boundVars next))
          _ -> False
      monotypeIn boundVars ty =
        let start = [ty]
         in seq start (monotypeWorklist boundVars start)
      directSchemeEligible boundVars ty remaining =
        let checkOrdinary = case ty of
              XForall v bound result -> case bound of
                XBot ->
                  let nextBound = S.insert T.compareTyVar v boundVars
                   in seq nextBound (directSchemeEligible nextBound result remaining)
                XBotKind _ ->
                  let nextBound = S.insert T.compareTyVar v boundVars
                   in seq nextBound (directSchemeEligible nextBound result remaining)
                _ -> case groundBoundArrow v bound result of
                  Just erased -> directSchemeEligible boundVars erased remaining
                  Nothing -> False
              _ ->
                if remaining == 0
                  then monotypeIn boundVars ty
                  else case ty of
                    XArrow from to ->
                      if monotypeIn boundVars from
                        then
                          let nextRemaining = remaining - 1
                           in seq nextRemaining (directSchemeEligible boundVars to nextRemaining)
                        else False
                    _ -> monotypeIn boundVars ty
         in if remaining == 0
              then checkOrdinary
              else case ty of
                XForall a XBot (XForall r bound (XArrow (XVar input) (XVar output))) ->
                  if T.equalTyVar a input && T.equalTyVar r output && not (T.equalTyVar a r)
                    then
                      let nextBound = S.insert T.compareTyVar a boundVars
                          nextRemaining = remaining - 1
                       in seq nextBound (seq nextRemaining (directSchemeEligible nextBound bound nextRemaining))
                    else checkOrdinary
                XForall a XBot (XArrow (XVar input) result) ->
                  if T.equalTyVar a input
                    then
                      let nextBound = S.insert T.compareTyVar a boundVars
                          nextRemaining = remaining - 1
                       in seq nextBound (seq nextRemaining (directSchemeEligible nextBound result nextRemaining))
                    else checkOrdinary
                _ -> checkOrdinary
      splitExact allArgs count reversed xs =
        if count <= 0
          then case xs of
            [] -> Just (allArgs, [])
            _ -> Just (reverse reversed, xs)
          else case xs of
            [] -> Nothing
            x : rest ->
              let next = count - 1
                  acc = x : reversed
               in seq next (seq acc (splitExact allArgs next acc rest))
      applyExcess fn fnType remaining following = case remaining of
        [] -> Right (fn, fnType, following)
        argument : rest ->
          case groundInferIn context globals names following argument of
            Left message -> Left message
            Right (operand, argumentType, next) ->
              case groundApplyCall fn fnType operand argumentType next of
                Left message -> Left message
                Right (applied, resultType, solved) ->
                  seq applied (seq resultType (seq solved (applyExcess applied resultType rest solved)))
      applyOrdinary variables actual ty arguments following = case ty of
        XForall v bound result -> case bound of
          XBot -> instantiate variables actual v result arguments following
          XBotKind _ -> instantiate variables actual v result arguments following
          _ -> case groundBoundArrow v bound result of
            Just erased ->
              let nextActual = GroundBoundUse actual
               in seq nextActual (apply variables nextActual erased arguments following)
            Nothing -> Left "direct selector needs bottom or result-only bounds"
        _ -> case arguments of
          [] -> case groundType variables ty of
            Left message -> Left message
            Right answer -> Right (actual, answer, following)
          argument : rest -> case ty of
            XArrow from to ->
              case groundType variables from of
                Left message -> Left message
                Right wanted ->
                  let checked =
                        if inChecked
                          then groundCheckBody context globals names following wanted argument
                          else case groundInferIn context globals names following argument of
                            Left message -> Left message
                            Right (operand, actualType, next) ->
                              case groundUnify next wanted actualType of
                                Left message -> Left message
                                Right solved -> Right (operand, solved)
                   in case checked of
                        Left message -> Left message
                        Right (operand, solved) ->
                          let applied = GroundApplication actual operand
                           in seq applied (seq solved (apply variables applied to rest solved))
            _ ->
              case groundType variables ty of
                Left message -> Left message
                Right headType -> applyExcess actual headType arguments following
      instantiate variables actual variable result arguments following =
        case groundFresh following of
          (argument, next) ->
            let nextVars = M.insert T.compareTyVar variable argument variables
                nextActual = GroundTypeUse actual argument
             in seq nextVars (seq nextActual (seq next (apply nextVars nextActual result arguments next)))
      direct name scheme arguments =
        let root = GroundLiteral (XVarTerm name)
            ordinary = apply M.empty root scheme arguments state
            project selected index answer reversed pending following = case pending of
              [] -> case answer of
                Just ty -> Right (GroundProjectionApplication name (reverse reversed), ty, following)
                Nothing -> Left "projection does not select an argument"
              argument : rest ->
                case groundInferIn context globals names following argument of
                  Left message -> Left message
                  Right (operand, ty, solved) ->
                    let next = (ty, not (null rest), operand) : reversed
                        result = if index == selected then Just ty else answer
                        nextIndex = index + 1
                     in seq next (seq result (seq nextIndex (project selected nextIndex result next rest solved)))
         in case groundProjectionLayout scheme of
              Just (width, selected) ->
                if width == length arguments
                  then project selected 0 Nothing [] arguments state
                  else ordinary
              Nothing -> ordinary
   in case spine expression [] of
        (Just (GroundPrincipalSelector name ty width), arguments) ->
          case splitExact arguments width [] arguments of
            Nothing -> Nothing
            Just (prefix, []) -> Just (direct name ty prefix)
            Just (prefix, extra) ->
              Just
                ( case direct name ty prefix of
                    Left message -> Left message
                    Right (fn, fnType, after) -> applyExcess fn fnType extra after
                )
        (Just binding, arguments) -> case imported binding of
          Right (name, ty) ->
            let argCount = length arguments
             in seq
                  argCount
                  ( if nested False ty && directSchemeEligible S.empty ty argCount
                      then Just (direct name ty arguments)
                      else Nothing
                  )
          Left _ -> Nothing
        _ -> Nothing

groundInferIn = groundInferApplication True

groundInferApplication inspect context =
  let infer visible = case visible of
        GroundLocals _ base -> infer base
        GroundRigids _ _ base -> infer base
        GroundLocalScopeRoot base -> infer base
        GroundContext localLets datatypes givens -> groundInferWith inspect context localLets datatypes givens (\_ -> Nothing)
        GroundModuleContext localLets datatypes givens select -> groundInferWith inspect context localLets datatypes givens select
   in infer context

-- A resolved local has an unambiguous slot for every explicit occurrence.
-- Reuse its own quantified scheme at each use, including in signed bodies.
-- Keep the strict direct checker and the lexical single-use policy intact.
resolvedLetPolicy policy = case policy of
  GroundSingleUseLets -> GroundGeneralizeLets
  _ -> policy

-- The first two operands own specialized binding paths. Peel only
-- later operands and consume them in their original order.
groundApplicationPrefix rescan context globals names state term pending = case term of
  SApp op@(SApp (SApp _ _) _) operand ->
    let rest = operand : pending
     in seq rest (groundApplicationPrefix rescan context globals names state op rest)
  _ -> groundMoreOperands context globals names (groundInferApplication rescan context globals names state term) pending

groundMoreOperands context globals names result pending = case pending of
  [] -> result
  operand : rest -> case result of
    Left message -> Left message
    Right (function, functionType, next) ->
      case groundInferIn context globals names next operand of
        Left message -> Left message
        Right (argument, argumentType, following) ->
          groundMoreOperands context globals names (groundApplyCall function functionType argument argumentType following) rest

groundInferWith inspect context localLets datatypes givens select globals names state expression = case expression of
  SLocalUse (Binder i _) -> groundUse state (IM.lookup (V.toInt i) (groundLocalSlots context))
  SLocalLambda binder annotation body ->
    groundLambdaIn
      (Just binder)
      context
      globals
      names
      state
      Nothing
      (binderSpelling binder)
      annotation
      body
  SVar name -> groundUse state (M.lookup compareString name names)
  SGlobal identity _ -> groundUse state (M.lookup compareInt (V.toInt identity) globals)
  SDeclScope [identity] (SLam name annotation body) -> groundLambda context globals names state (Just identity) name annotation body
  SLam name annotation body -> groundLambda context globals names state Nothing name annotation body
  SLocalLet binder rhs body ->
    groundResolvedLet GroundLetEnd context localLets (groundLocalLets context) globals names state binder rhs body
  SDeclScope [identity] (SLet name rhs body) -> groundLet context localLets globals names state (Just identity) name rhs body
  SLet name rhs body -> groundLet context localLets globals names state Nothing name rhs body
  SLocalRec [(binder, InferRecursive, value)] body ->
    groundLetRecursiveIn (Just binder) context globals names state Nothing (binderSpelling binder) value body
  SDeclScope [identity] (SLetRec [(name, InferRecursive, value)] body) ->
    groundLetRecursive context globals names state (Just identity) name value body
  SLetRec [(name, InferRecursive, value)] body ->
    groundLetRecursive context globals names state Nothing name value body
  SBindDictionaries parameters body -> do
    ensure (not (null parameters)) "missing inferred dictionary binders"
    groundInferIn context globals names state (foldr (\name -> SLam name Nothing) body parameters)
  SApplyDictionaries function arguments -> let head = referenceExpr function in groundInferApplication inspect context globals names state (foldlStrict (\fn n -> SApp fn (SVar n)) head arguments)
  SApp f a ->
    let apply = groundApplyCall
        ordinary = ordinaryOn a
        ordinaryOn operand operator = do
          (function, functionType, next) <- operator
          (argument, argumentType, following) <- groundInferIn context globals names next operand
          apply function functionType argument argumentType following
        firstOperand original forward operand accept fallback = do
          (function, functionType, next) <- groundUse state (Just original)
          (first, actual, following) <- groundInferIn context globals names next operand
          case forward state following actual of
            Just (head, fresh) -> accept head first fresh
            Nothing -> fallback (apply function functionType first actual following)
        partial (GroundArrowHead _ identity domain codomain term) first after =
          let hole = GroundVar identity
           in Right (GroundApplication (term hole) first, GroundArrow (GroundArrow hole domain) (GroundArrow hole codomain), after)
        second head@(GroundArrowHead safe identity domain codomain term) first after = do
          (argument, actual, following) <- groundInferIn context globals names after a
          let fresh = snd (groundFresh following)
              fallback = do
                (operator, ty, _) <- partial head first after
                apply operator ty argument actual following
          if not safe
            then fallback
            else case groundDeref following actual of
              GroundArrow input output -> case following of
                GroundState _ known _ _ ->
                  case IM.lookup identity known of
                    Just _ -> fallback
                    Nothing -> case groundDeref following input of
                      closed@(GroundCon _ []) -> case groundDeref following output of
                        -- The prior first operand made domain a nullary constructor.
                        -- Keep the ordinary name/arity comparison and its errors.
                        GroundCon _ _ -> do
                          solved <- groundUnify fresh domain output
                          Right (GroundApplication (GroundApplication (term closed) first) argument, GroundArrow closed codomain, solved)
                        _ -> fallback
                      _ -> fallback
              _ -> fallback
        pair binding operand = case binding of
          Just (GroundDeferred n ty) -> pair (Just (prepareGroundApplication n ty)) operand
          Just (GroundArrowOperand original forward) -> firstOperand original forward operand second ordinary
          _ -> ordinary (bound operand binding)
        bound operand binding = case binding of
          Just (GroundDeferred n ty) -> bound operand (Just (prepareGroundApplication n ty))
          Just (GroundArrowOperand original forward) -> firstOperand original forward operand partial (\answer -> answer)
          Just (GroundUnaryImport name scheme variable input output) ->
            let allocated = groundFresh state; hole = fst allocated; next = snd allocated
             in do
                  (argument, actual, following) <- groundInferIn context globals names next operand
                  let fresh = snd (groundFresh following)
                      applied value = GroundApplication (GroundVariable name scheme [(variable, value)]) argument
                  case groundOperand following input actual of
                    -- Only this use owns the fresh parameter. Forwarding the actual
                    -- type also preserves constraints imposed later on that operand.
                    Just value -> Right (applied value, groundParameter output value, fresh)
                    Nothing -> do
                      solved <- groundUnify fresh (groundParameter input hole) actual
                      Right (applied hole, groundParameter output hole, solved)
          _ -> ordinaryOn operand (groundUse state binding)
        solveOrdinary rescan = case f of
          SGlobal i _ -> bound a (M.lookup compareInt (V.toInt i) globals)
          SVar name -> bound a (M.lookup compareString name names)
          SApp operator operand -> case operator of
            SGlobal i _ -> pair (M.lookup compareInt (V.toInt i) globals) operand
            SVar name -> pair (M.lookup compareString name names) operand
            SApp _ _ -> groundApplicationPrefix rescan context globals names state f [a]
            _ -> ordinary (groundInferApplication rescan context globals names state f)
          _ -> ordinary (groundInferApplication rescan context globals names state f)
        -- The complete source application owns this selector attempt. Head/shape
        -- mismatches decline with Nothing before inferring any argument; once
        -- direct inference commits to arguments, propagate its result directly
        -- instead of re-inferring nested continuations through solveOrdinary.
        direct = if inspect then groundImportedApplication context globals names state expression else Nothing
     in case direct of
          Nothing -> solveOrdinary False
          Just result -> result
  SConstructor name -> do
    (owner, arguments, fields, next) <- groundConstructorTypes datatypes state name
    Right (GroundConstructor name arguments, foldr GroundArrow (GroundCon owner arguments) fields, next)
  SCase subject alternatives -> do
    ensure (not (null alternatives)) "ground case has no alternatives"
    (scrutinee, subjectType, next) <- groundInferIn context globals names state subject
    let fresh = groundFresh next; result = fst fresh; begin = snd fresh
    (branches, done) <-
      foldM
        ( \(reversed, following) (SAlternative pattern body) -> do
            (checked, within, scope, entered) <- groundPattern context datatypes names following subjectType pattern
            (value, actual, finish) <- groundInferIn within globals scope entered body
            solved <- groundUnify finish result actual
            Right ((checked, value) : reversed, solved)
        )
        ([], begin)
        alternatives
    let knownScalar = groundIsScalar done result
     in seq knownScalar (Right (GroundCase scrutinee subjectType knownScalar result (reverse branches), result, done))
  SWantedScope dictionary (CandidateEnvironment _ refs) ->
    groundWantedUsing select datatypes True (groundLocalWantedContext context) givens globals names refs dictionary state
  SWantedRefs dictionary refs -> groundWanted datatypes False False [] globals names refs dictionary state
  SWanted dictionary bindings ->
    groundWanted
      datatypes
      False
      False
      []
      globals
      names
      (map (\(role, name) -> (role, LexicalRef name)) bindings)
      dictionary
      state
  SGivenScope bindings body -> do
    local <- groundGivenContext context globals names bindings
    groundInferIn local globals names state body
  SCallSite _ _ body -> groundInferApplication inspect context globals names state body
  SSourceDefinition body -> groundInferApplication inspect context globals names state body
  SPrimitive primitive -> groundPrimitive state primitive
  SIntLit n -> Right (GroundLiteral (XIntTerm n), GroundCon "Int" [], state)
  SDoubleLit n -> Right (GroundLiteral (XDoubleTerm n), GroundCon "Double" [], state)
  SBoolLit b -> Right (GroundLiteral (XBoolTerm b), GroundCon "Bool" [], state)
  SStringLit s -> Right (GroundLiteral (XStringTerm s), GroundCon "String" [], state)
  SSignature body annotation -> case annotation of
    SAnnotation [] ty ->
      let checkSigned = do
            _ <- monomorphicAnnotation annotation
            groundAnnotated (GroundRigids True M.empty context) globals names state (Constraint.directed ty body) annotation
       in case body of
            SChecked other _ ->
              if Constraint.sameType ty other
                then groundInferIn context globals names state body
                else checkSigned
            _ -> checkSigned
    _ -> groundAnnotated context globals names state body annotation
  SAnn body annotation -> groundAnnotated context globals names state body annotation
  SChecked ty body ->
    let annotation = SAnnotation [] ty
     in do
          _ <- monomorphicAnnotation annotation
          groundAnnotated (GroundRigids True M.empty context) globals names state (Constraint.directed ty body) annotation
  SLocalRec rows body -> do
    case resolvedLetPolicy localLets of
      GroundGeneralizeLets -> Right ()
      GroundExactGeneralizeLets -> Right ()
      _ -> Left "local group requires general inference"
    let core = map (\(binder, mode, rhs) -> (LocalRef binder, mode, rhs)) rows
        prepare (ordinal, known, seen, current) (binder, mode, rhs) = do
          let Binder i _ = binder
              slot = V.toInt i
          ensure (IM.notMember slot (groundLocalSlots context) && not (IS.member slot seen)) "duplicate local recursion binder"
          (isChecked, wanted, fresh, source) <- case mode of
            InferRecursive ->
              let (tySlot, nextState) = groundFresh current
               in Right (False, tySlot, nextState, rhs)
            CheckRecursive annotation@(SAnnotation [] _) -> do
              expected <- monomorphicAnnotation annotation >>= groundType M.empty
              inner <- groundDeclaredBody annotation rhs
              Right (True, expected, current, inner)
            _ -> Left "signed local group"
          ensure (groundPlainUnsignedBody source) "local recursive group requires plain body"
          let (name, next) = groundName fresh (binderSpelling binder)
              nextSeen = IS.insert slot seen
              nextOrd = advanceIdentity ordinal 1
          seq nextSeen (seq nextOrd (Right (nextOrd, (ordinal, binder, isChecked, name, wanted, source) : known, nextSeen, next)))
    ensure (length (Dependency.recursiveMemberGroups (Dependency.recursiveLocalReadsUsing True) core) == 1) "multiple local SCCs"
    (_, preparedRev, _, start) <- foldM prepare (0, [], IS.empty, state) rows
    let prepared = reverse preparedRev
        enterLocal scope (_, binder, _, name, wanted, _) =
          groundLocalScope scope binder (GroundLocal name wanted)
        inferredRows = filter (\(_, _, isChecked, _, _, _) -> not isChecked) prepared
        checkedRows = filter (\(_, _, isChecked, _, _, _) -> isChecked) prepared
        signedScope = foldlStrict enterLocal context checkedRows
        inferredBySlot =
          IM.fromList (map (\row@(_, Binder i _, _, _, _, _) -> (V.toInt i, row)) inferredRows)
        inferredCore =
          map (\(_, binder, _, _, _, rhs) -> (LocalRef binder, InferRecursive, rhs)) inferredRows
        inferredGroups =
          Dependency.recursiveMemberGroups (Dependency.recursiveLocalReadsUsing True) inferredCore
        findLocalRow (ref, _, _) = case ref of
          LocalRef (Binder i _) -> case IM.lookup (V.toInt i) inferredBySlot of
            Just row -> Right row
            Nothing -> Left "missing local recursion member"
          _ -> Left "missing local recursion member"
        checkRow scope (done, current) (ordinal, _, isChecked, n, wanted, rhs) = do
          let rowScope = if isChecked then GroundRigids True M.empty scope else groundEnterLocalWanted scope
          (actual, solved) <- groundCheckBody rowScope globals names current wanted rhs
          let updated = IM.insert ordinal (n, wanted, actual) done
           in seq updated (Right (updated, solved))
        stageLocal (scope, done, current) component = do
          group <- traverseEither findLocalRow component
          let active = foldlStrict enterLocal scope group
          (nextDone, nextState) <- foldM (checkRow active) (done, current) group
          ensure (all (\(_, _, _, _, wanted, _) -> null (groundLocalVariables context globals names nextState wanted)) group) "unresolved recursive group"
          Right (active, nextDone, nextState)
    (within, afterInferred, midState) <- foldM stageLocal (signedScope, IM.empty, start) inferredGroups
    (allDone, solved) <- foldM (checkRow within) (afterInferred, midState) checkedRows
    completed <-
      traverseEither
        ( \(ordinal, _, _, _, _, _) -> case IM.lookup ordinal allDone of
            Just entry -> Right entry
            Nothing -> Left "missing recursive local binding"
        )
        prepared
    (enclosed, result, done) <- groundInferIn within globals names solved body
    let peelTop node = case node of
          GroundLambda _ _ _ bodyTerm -> peelTop bodyTerm
          _ -> node
        rowRepSafe (_, _, isChecked, _, wanted, _) (_, _, actual) =
          (not isChecked || not (groundIsScalar done wanted))
            && groundUnsignedInnerRep done (peelTop actual)
    ensure (all (uncurry rowRepSafe) (zip prepared completed)) "local recursive group inner representation"
    Right (GroundLetRecGroup (not (null checkedRows)) completed enclosed, result, done)
  _ -> Left "expression requires general inference"

groundAnnotated context globals names state body annotation = do
  expected <- monomorphicAnnotation annotation >>= groundType M.empty
  (term, actual, next) <- groundInferIn context globals names state body
  solved <- groundUnify next actual expected
  let (coerceName, final) = groundName solved "coerce"
  Right (GroundCoerce coerceName expected term, expected, final)

groundLambda context globals names state identity name annotation body =
  groundLambdaIn Nothing context globals names state identity name annotation body

-- Solve the body once. Keep only the data needed to restore each
-- parameter with its final scalar flag, never the enclosing scopes.
data GroundLambdaFrames
  = GroundEnd
  | GroundPlainLambda XName GroundType GroundLambdaFrames
  | GroundWrittenLambda XName XName XName GroundType GroundLambdaFrames

-- Parameter allocation advances only the two identity supplies. Keeping
-- offsets from the entry state avoids both a chain of deferred states
-- and forcing an unused supply before a later annotation fails.
groundParameterState start variables names = case start of
  GroundState count known ranks serial ->
    let after = advanceIdentity serial names
        result n = seq after (GroundState n known ranks after)
     in if eqInt variables 0 then result count else let n = advanceIdentity count variables in seq n (result n)

groundLambdaIn slot context globals names state identity name annotation body =
  groundLambdaSpine GroundEnd context globals names state 0 0 [] [] slot identity name annotation body

groundLambdaSpine pending context globals names start variables serial lexical slots slot identity name annotation body =
  let state = if eqInt serial 0 then start else groundParameterState start variables serial
      descend frame scope vars ids named local following =
        let more nextSlot nextId hint ann inner =
              seq frame (seq vars (seq ids (groundLambdaSpine frame context scope names start vars ids named local nextSlot nextId hint ann inner)))
         in case body of
              SLam hint ann inner -> more Nothing Nothing hint ann inner
              SLocalLambda binder ann inner -> more (Just binder) Nothing (binderSpelling binder) ann inner
              SDeclScope [i] (SLam hint ann inner) -> more Nothing (Just i) hint ann inner
              _ ->
                -- Unused keys remain lazy. Construct each requested
                -- environment once, in the original shadowing order.
                let locals = foldlStrict (\env (key, value) -> M.insert compareString key value env) names (reverse named)
                    within = case local of
                      [] -> context
                      _ ->
                        let active = foldlStrict (\env (Binder i _, value) -> IM.insert (V.toInt i) value env) (groundLocalSlots context) (reverse local)
                            outer = case context of GroundLocals _ base -> base; _ -> context
                         in GroundLocals active outer
                 in case groundInferIn within scope locals following body of
                      Left message -> Left message
                      Right (value, result, final) -> groundFinishParameters final frame value result
      bind ty next vars ids wrap = case groundBindSlot context globals names next slot identity name ty of
        Left message -> Left message
        Right (GroundBound binder _ scope _ following) ->
          let value = GroundLocal binder ty
              frame = wrap binder
           in case slot of
                Just local@(Binder _ _) -> descend frame scope vars ids lexical ((local, value) : slots) following
                Nothing -> case identity of
                  Just _ -> descend frame scope vars ids lexical slots following
                  Nothing -> descend frame scope vars ids ((name, value) : lexical) slots following
   in case annotation of
        Nothing ->
          let (ty, next) = groundFresh state
           in bind ty next (variables + 1) (serial + 1) (\binder -> GroundPlainLambda binder ty pending)
        Just written -> case monomorphicAnnotation written >>= groundType M.empty of
          Left message -> Left message
          Right ty ->
            let (param, afterParam) = groundName state name
                (coerceName, afterCoerce) = groundName afterParam "coerce"
             in bind ty afterCoerce variables (serial + 3) (\coerced -> GroundWrittenLambda param coerceName coerced ty pending)

groundFinishParameters final pending value result =
  let wrap param ty enclosed rest =
        let knownScalar = groundIsScalar final ty
            term = GroundLambda param knownScalar ty enclosed
            answer = GroundArrow ty result
         in seq knownScalar (seq term (seq answer (groundFinishParameters final rest term answer)))
   in case pending of
        GroundEnd -> Right (value, result, final)
        GroundPlainLambda param ty rest -> wrap param ty value rest
        GroundWrittenLambda param coerceName coerced ty rest ->
          let enclosed = GroundLet coerced ty (GroundCoerce coerceName ty (GroundLiteral (XVarTerm param))) value
           in seq enclosed (wrap param ty enclosed rest)

groundIsScalar state ty = case groundDeref state ty of
  GroundCon name [] -> eqString name "Int" || eqString name "Double" || eqString name "Bool"
  _ -> False

groundFreeVariables state found value = case groundDeref state value of
  GroundVar i -> IS.insert i found
  GroundRigid _ -> found
  GroundArrow a b -> groundFreeVariables state (groundFreeVariables state found a) b
  GroundCon _ arguments -> foldlStrict (groundFreeVariables state) found arguments
  GroundApply f a -> groundFreeVariables state (groundFreeVariables state found f) a

-- Variables free in the surrounding monomorphic environment cannot be
-- generalized here. Let the body refine them as it would a lambda's input.
groundLocalVariables context globals names state ty = case groundClosed state ty of
  Right _ -> []
  Left _ ->
    let missing = groundFreeVariables state IS.empty ty
        remove found binding = case binding of
          GroundGeneric _ slots value -> IS.difference found (IS.difference (groundFreeVariables state IS.empty value) (IS.fromList slots))
          GroundLocal _ value -> IS.difference found (groundFreeVariables state IS.empty value)
          _ -> found
        -- Each binding can only shrink the set. Look for lexical captures
        -- before expanding types shared by an entire recursive group.
        exclude found bindings =
          if IS.null found
            then found
            else case bindings of
              [] -> found
              binding : rest -> exclude (remove found binding) rest
        named = exclude missing (M.elems names)
        local = exclude named (IM.elems (groundLocalSlots context))
     in IS.toList (exclude local (M.elems globals))

-- A locally generalized variable would be instantiated at only this use.
-- Leave its slots live until that use has supplied the remaining equations.
-- An implicit evidence reference may instantiate it separately, so only
-- admit one explicit use with no further candidates.
groundSingleUse identity hint body =
  let owns ref = case (identity, ref) of
        (Nothing, LexicalRef n) -> eqString n hint
        (Just bound, DeclRef slot _) -> V.toInt slot == V.toInt bound
        _ -> False
   in case take 2 (filter owns (Dependency.valueOccurrences True False body)) of
        [_] -> any owns (Dependency.valueOccurrences False False body)
        _ -> False

-- Propose binder kinds from the surrounding constructor domains and
-- application spines. The independent target checker validates all such
-- choices. Unsupported higher-order kinds replay ordinary inference.
groundGenericKinds context state value generic =
  let env c = case c of
        GroundLocals _ within -> env within
        GroundRigids _ _ within -> env within
        GroundLocalScopeRoot within -> env within
        GroundContext _ ds _ -> ds
        GroundModuleContext _ ds _ _ -> ds
      datatypes = env context
      visit known k ty = case groundDeref state ty of
        GroundVar i -> IM.insert i k known
        GroundRigid _ -> known
        GroundArrow a b -> visit (visit known Star a) Star b
        GroundApply f a -> visit (visit known (KArrow Star k) f) Star a
        GroundCon n xs -> arguments known (Data.constructorKind datatypes n (length xs)) xs
      arguments known k xs = case xs of
        [] -> known
        x : rest -> case k of
          KArrow input output -> arguments (visit known input x) output rest
          _ -> known
      found = visit IM.empty Star value
   in map (\i -> (i, IM.findWithDefault Star i found)) generic

-- The graph solver resolves an RHS's evidence at its own generalization
-- boundary. Even a single explicit use cannot choose an instance for a
-- variable quantified there. If a wanted dictionary mentions a locally
-- quantified variable, admit it only when it was created inside a non-checked
-- local scope (localScoped == True) and resolves uniquely with the quantified
-- variables installed as rigid (e.g. a universal instance such as
-- Monad (Build s)). Outer-owned wanted dictionaries (unscoped CWanted/CWantedRefs,
-- CChecked scopes, or top-level DeclRef bodies) carry localScoped == False
-- because Constraint.hs attaches them to wantedRootOuter.
groundLocalEvidenceWith :: Bool -> Map XTyVar XType -> GroundState -> GroundState -> [Int] -> GroundTerm -> Either String Bool
groundLocalEvidenceWith allowUnscoped gamma state rigidState generic term =
  if null generic
    then Right False
    else
      let push item stack =
            let next = item : stack
             in seq next next
          pop saw stack = case stack of
            [] -> Right saw
            item : rest -> case item of
              EvTerm node -> work saw node rest
              EvProjRows rows -> case rows of
                [] -> pop saw rest
                (_, _, body) : more -> work saw body (push (EvProjRows more) rest)
              EvCaseBranches branches -> case branches of
                [] -> pop saw rest
                (_, body) : more -> work saw body (push (EvCaseBranches more) rest)
              EvLetRecRows rows -> case rows of
                [] -> pop saw rest
                (_, _, rhs) : more -> work saw rhs (push (EvLetRecRows more) rest)
          work saw node rest = case node of
            GroundWanted localScoped request resolve ->
              let variables = groundFreeVariables state IS.empty request
               in if not (any (\i -> IS.member i variables) generic)
                    then pop saw rest
                    else
                      if not (localScoped || allowUnscoped)
                        then Left "evidence depends on a quantified local type"
                        else case resolve gamma rigidState of
                          Right _ -> pop True rest
                          Left _ -> Left "evidence depends on a quantified local type"
            GroundAbstract _ rhs -> work saw rhs rest
            GroundLambda _ _ _ body -> work saw body rest
            GroundApplication f x -> work saw f (push (EvTerm x) rest)
            GroundTypeUse body _ -> work saw body rest
            GroundBoundUse body -> work saw body rest
            GroundCoerce _ _ body -> work saw body rest
            GroundProjectionApplication _ rows -> case rows of
              [] -> pop saw rest
              (_, _, body) : more -> work saw body (push (EvProjRows more) rest)
            GroundCase test _ _ _ rows -> work saw test (push (EvCaseBranches rows) rest)
            GroundLet _ _ rhs body -> work saw rhs (push (EvTerm body) rest)
            GroundLetRec _ _ _ _ rhs body -> work saw rhs (push (EvTerm body) rest)
            GroundLetRecGroup _ rows body -> case rows of
              [] -> work saw body rest
              (_, _, rhs) : more -> work saw rhs (push (EvLetRecRows more) (push (EvTerm body) rest))
            _ -> pop saw rest
       in work False term []

groundLocalEvidenceIn :: GroundContext -> GroundState -> GroundType -> [Int] -> GroundTerm -> Either String Bool
groundLocalEvidenceIn = groundLocalEvidenceAllowing False

groundLocalEvidenceAllowing allow context state@(GroundState next known ranks serial) ty generic root =
  if null generic
    then Right False
    else
      let parameters = groundGenericKinds context state ty generic
          outerGamma = groundRigidKinds context
          first = foldlStrict (\n v -> max n (advanceIdentity (T.tyVarId v) 1)) 0 (M.keys outerGamma)
          variable i = XTyVar (advanceIdentity first i)
          install acc (i, _) =
            let updated = IM.insert i (GroundRigid (variable i)) acc
             in seq updated updated
          rigidState = GroundState next (foldlStrict install known parameters) ranks serial
          localGamma = M.fromList T.compareTyVar (map (\(i, k) -> (variable i, T.bottomKind k)) parameters)
          gamma = M.union T.compareTyVar localGamma outerGamma
       in groundLocalEvidenceWith allow gamma state rigidState generic root

-- Every GroundWanted stamped with localScoped == False attached its dictionary
-- parameters to wantedRootOuter in Constraint.hs (unscoped CWanted/CWantedRefs,
-- any CWantedScope created under CChecked even across nested local lets, or
-- top-level DeclRef bodies). Type variables unified with those parameters stay
-- raised to outer (lca(localGen, outer) = outer) across enclosing local lets
-- and therefore must stay monomorphic rather than being generalized here.
groundOuterWantedVars :: GroundState -> GroundTerm -> IntSet
groundOuterWantedVars state root =
  let push item stack =
        let next = item : stack
         in seq next next
      pop acc stack = case stack of
        [] -> acc
        item : rest -> case item of
          EvTerm node -> work acc node rest
          EvProjRows rows -> case rows of
            [] -> pop acc rest
            (_, _, body) : more -> work acc body (push (EvProjRows more) rest)
          EvCaseBranches branches -> case branches of
            [] -> pop acc rest
            (_, body) : more -> work acc body (push (EvCaseBranches more) rest)
          EvLetRecRows rows -> case rows of
            [] -> pop acc rest
            (_, _, rhs) : more -> work acc rhs (push (EvLetRecRows more) rest)
      work acc node rest = case node of
        GroundWanted localScoped request _ ->
          if not localScoped
            then
              let nextAcc = groundFreeVariables state acc request
               in seq nextAcc (pop nextAcc rest)
            else pop acc rest
        GroundAbstract _ rhs -> work acc rhs rest
        GroundLambda _ _ _ body -> work acc body rest
        GroundApplication f x -> work acc f (push (EvTerm x) rest)
        GroundTypeUse body _ -> work acc body rest
        GroundBoundUse body -> work acc body rest
        GroundCoerce _ _ body -> work acc body rest
        GroundProjectionApplication _ rows -> case rows of
          [] -> pop acc rest
          (_, _, body) : more -> work acc body (push (EvProjRows more) rest)
        GroundCase test _ _ _ rows -> work acc test (push (EvCaseBranches rows) rest)
        GroundLet _ _ rhs body -> work acc rhs (push (EvTerm body) rest)
        GroundLetRec _ _ _ _ rhs body -> work acc rhs (push (EvTerm body) rest)
        GroundLetRecGroup _ rows body -> case rows of
          [] -> work acc body rest
          (_, _, rhs) : more -> work acc rhs (push (EvLetRecRows more) (push (EvTerm body) rest))
        _ -> pop acc rest
   in work IS.empty root []

-- GroundVar identities start at zero. The rank map follows every state
-- update (including nested scopes), and resets between recursive components.
-- Reserve one disjoint key for the declaration's admission bit. A failed
-- speculative branch discards it along with that branch's substitutions.
groundAdmissionKey :: Int
groundAdmissionKey = 0 - 1

a1NewlyAdmitted :: GroundState -> Bool
a1NewlyAdmitted (GroundState _ _ ranks _) = IM.member groundAdmissionKey ranks

groundLocalAdmission context state@(GroundState next known ranks serial) ty term raw canSpecialize =
  let outer = if null raw then IS.empty else groundOuterWantedVars state term
      owned i = IS.member i outer
      -- Only the leading parameters whose own slot is raised to the
      -- outer wanted root are monomorphic by construction. A sibling
      -- lambda or an unrelated parameter gets no such guarantee.
      commit value = case value of
        GroundLambda name fixed domain body ->
          let raised = case groundDeref state domain of
                GroundVar i -> owned i
                _ -> False
              determined = fixed || raised
           in seq determined (GroundLambda name determined domain (commit body))
        _ -> value
      -- Checked, rigidly resolvable single uses could specialize already.
      existing =
        canSpecialize
          && groundCheckedContext context
          && case groundLocalEvidenceAllowing True context state ty raw term of
            Right True -> True
            _ -> False
   in if IS.null outer || not (any owned raw)
        then (raw, state, term)
        else
          ( filter (\i -> not (owned i)) raw,
            if a1NewlyAdmitted state || existing
              then state
              else GroundState next known (IM.insert groundAdmissionKey 1 ranks) serial,
            commit term
          )

groundLet context localLets globals names state identity hint rhs body =
  groundLetIn Nothing (groundSingleUse identity hint body) context localLets globals names state identity hint rhs body

-- Each RHS is checked before its binder enters scope. The body determines
-- the final state. Only the let nodes need rebuilding on the return path.
data GroundPendingLets
  = GroundLetEnd
  | GroundPendingLet XName GroundType GroundTerm GroundPendingLets
  | GroundPendingRhs
      (Maybe Binder)
      Bool
      GroundContext
      GroundLetPolicy
      (Map Int GroundBinding)
      (Map String GroundBinding)
      (Maybe (V.Index Declaration))
      String
      SExpr
      GroundPendingLets

groundLocalLets context = case context of
  GroundLocals _ outer -> groundLocalLets outer
  GroundRigids _ _ outer -> groundLocalLets outer
  GroundLocalScopeRoot outer -> groundLocalLets outer
  GroundContext policy _ _ -> policy
  GroundModuleContext policy _ _ _ -> policy

-- The public entry point already receives the current binder's policy.
-- Children inherit the context even when the caller supplied an override.
groundLetIn slot singleUse context currentPolicy globals names state identity hint rhs body =
  groundLetSpine GroundLetEnd slot singleUse context currentPolicy (groundLocalLets context) globals names state identity hint rhs body

groundResolvedLet pending context currentPolicy childPolicy globals names state binder@(Binder i hint) rhs body =
  let once = case Desugar.localUsesWith True (V.toInt i) body of
        [_] -> not (null (Desugar.localUsesWith False (V.toInt i) body))
        _ -> False
   in groundLetSpine pending (Just binder) once context (resolvedLetPolicy currentPolicy) childPolicy globals names state Nothing hint rhs body

groundLetBody frame within childPolicy scope locals next body =
  let more key name value inner =
        let once = groundSingleUse key name inner
         in seq frame (groundLetSpine frame Nothing once within childPolicy childPolicy scope locals next key name value inner)
      finish rest term ty final = case rest of
        GroundLetEnd -> Right (term, ty, final)
        GroundPendingLet name binding value previous ->
          let wrapped = GroundLet name binding value term
           in seq wrapped (finish previous wrapped ty final)
        GroundPendingRhs slot once outer currentPolicy global names key hint inner previous ->
          groundLetResult previous slot once outer currentPolicy childPolicy global names key hint inner term ty final
   in seq
        within
        ( case body of
            SLet n value inner -> more Nothing n value inner
            SDeclScope [i] (SLet n value inner) -> more (Just i) n value inner
            SLocalLet binder value inner ->
              seq frame (groundResolvedLet frame within childPolicy childPolicy scope locals next binder value inner)
            SIntLit n -> finish frame (GroundLiteral (XIntTerm n)) (GroundCon "Int" []) next
            _ -> case groundInferIn within scope locals next body of
              Left message -> Left message
              Right (value, result, final) -> finish frame value result final
        )

-- Only nested right-hand sides require a saved scope. Finish the
-- inner expression, including its body, before admitting the outer name.
groundLetSpine pending slot singleUse context currentPolicy childPolicy globals names state identity hint rhs body =
  let within = case identity of
        Nothing -> groundEnterLocalWanted context
        Just _ -> context
      saved = GroundPendingRhs slot singleUse context currentPolicy globals names identity hint body pending
      descend key n value inner =
        seq within (groundLetSpine saved Nothing (groundSingleUse key n inner) within childPolicy childPolicy globals names state key n value inner)
   in case rhs of
        SLet n value inner -> descend Nothing n value inner
        SDeclScope [i] (SLet n value inner) -> descend (Just i) n value inner
        SLocalLet binder value inner ->
          seq within (groundResolvedLet saved within childPolicy childPolicy globals names state binder value inner)
        _ -> case groundInferIn within globals names state rhs of
          Left message -> Left message
          Right (term, ty, next) ->
            groundLetResult pending slot singleUse context currentPolicy childPolicy globals names identity hint body term ty next

groundLetResult pending slot singleUse context currentPolicy childPolicy globals names identity hint body rhsTerm ty inferred = do
  let rawGeneric = case ty of
        GroundCon _ [] -> []
        _ -> groundLocalVariables context globals names inferred ty
      canSpecialize = case currentPolicy of GroundMonomorphicLets -> False; _ -> singleUse
      (generic, following, value) = groundLocalAdmission context inferred ty rhsTerm rawGeneric canSpecialize
      enterLocal active binding =
        case groundBindSlot context globals names active slot identity hint ty of
          Left message -> Left message
          Right (GroundBound name within scope locals next) ->
            groundLetBody (GroundPendingLet name ty binding pending) within childPolicy scope locals next body
      ordinary = enterLocal following value
      generalize = do
        let (name, next) = groundName following hint
            binding = GroundGeneric name generic ty
            enter within scope locals =
              let parameters = groundGenericKinds context following ty generic
                  frame = GroundPendingLet name ty (GroundAbstract parameters value) pending
               in groundLetBody frame within childPolicy scope locals next body
        case slot of
          Just binder -> enter (groundLocalScope context binder binding) globals names
          Nothing -> case identity of
            Nothing -> enter context globals (M.insert compareString hint binding names)
            Just i -> do
              ensure (not (M.member compareInt (V.toInt i) globals)) "ground binder identity already in scope"
              enter context (M.insert compareInt (V.toInt i) binding globals) names
  -- The empty inventory cannot admit a type variable or depend on
  -- quantified evidence. Enter the unchanged binding directly.
  if null rawGeneric
    then seq inferred (enterLocal inferred rhsTerm)
    else do
      needsRigid <- groundLocalEvidenceIn context following ty generic value
      if null generic
        then ordinary
        else case currentPolicy of
          GroundMonomorphicLets -> Left "generalized ground local"
          GroundSingleUseLets ->
            if singleUse && not needsRigid
              then ordinary
              else
                if needsRigid
                  then Left "evidence depends on a quantified local type"
                  else Left "multiple uses of a generalized local"
          GroundGeneralizeLets ->
            if singleUse && not needsRigid
              then ordinary
              else generalize
          GroundExactGeneralizeLets -> generalize

-- A singleton recursive function has a monotype in its own body. When
-- generalizing locals, a variable captured from outside may stay open,
-- and a polymorphic mono-recursive helper can generalize its own local
-- type variables at its binding boundary for multi-use or rigid evidence.
groundLetRecursive context globals names state identity hint rhs body =
  groundLetRecursiveIn Nothing context globals names state identity hint rhs body

groundLetRecursiveIn slot context globals names state identity hint rhs body = do
  let generalizing scope = case scope of
        GroundLocals _ outer -> generalizing outer
        GroundRigids _ _ outer -> generalizing outer
        GroundLocalScopeRoot outer -> generalizing outer
        GroundContext GroundGeneralizeLets _ _ -> True
        GroundContext GroundExactGeneralizeLets _ _ -> True
        GroundModuleContext GroundGeneralizeLets _ _ _ -> True
        GroundModuleContext GroundExactGeneralizeLets _ _ _ -> True
        GroundModuleContext GroundSingleUseLets _ _ _ -> case slot of Just _ -> True; Nothing -> False
        _ -> False
      policy = case slot of
        Just _ -> resolvedLetPolicy (groundLocalLets context)
        Nothing -> groundLocalLets context
      extended = generalizing context
      function value = case value of
        SLam _ _ _ -> True
        SDeclScope [_] (SLam _ _ _) -> True
        SLocalLambda _ _ _ -> True
        SSourceDefinition nested -> extended && function nested
        SCallSite _ _ nested -> extended && function nested
        SBindDictionaries parameters _ -> extended && not (null parameters)
        _ -> False
  ensure (function rhs) "ground local recursion requires a function"
  let allocated = groundFresh state; wanted = fst allocated; next = snd allocated
  GroundBound name within scope locals declared <-
    groundBindSlot context globals names next slot identity hint wanted
  let rhsContext = case identity of
        Nothing -> groundEnterLocalWanted within
        Just _ -> within
  (rhsTerm, inferred) <- groundCheckBody rhsContext scope locals declared wanted rhs
  let singleUse = case slot of
        Nothing -> groundSingleUse identity hint body
        Just (Binder i _) -> case Desugar.localUsesWith True (V.toInt i) body of
          [_] -> not (null (Desugar.localUsesWith False (V.toInt i) body))
          _ -> False
      rawGeneric = groundLocalVariables context globals names inferred wanted
      (generic, solved, value) = if extended then groundLocalAdmission context inferred wanted rhsTerm rawGeneric singleUse else ([], inferred, rhsTerm)
      generalize generic = do
        let binding = GroundGeneric name generic wanted
            parameters = groundGenericKinds context solved wanted generic
            enter bodyContext bodyGlobals bodyNames = do
              (enclosed, result, done) <- groundInferIn bodyContext bodyGlobals bodyNames solved body
              Right (GroundLetRec name False parameters wanted value enclosed, result, done)
        case slot of
          Just binder -> enter (groundLocalScope context binder binding) globals names
          Nothing -> case identity of
            Nothing -> enter context globals (M.insert compareString hint binding names)
            Just i -> enter context (M.insert compareInt (V.toInt i) binding globals) names
  if extended
    then do
      needsRigid <- groundLocalEvidenceIn context solved wanted generic value
      if null generic
        then do
          (enclosed, result, done) <- groundInferIn within scope locals solved body
          Right (GroundLetRec name True [] wanted value enclosed, result, done)
        else case policy of
          GroundSingleUseLets ->
            if singleUse && not needsRigid
              then do
                (enclosed, result, done) <- groundInferIn within scope locals solved body
                Right (GroundLetRec name False [] wanted value enclosed, result, done)
              else
                if needsRigid
                  then Left "evidence depends on a quantified local type"
                  else Left "recursive local generalization"
          GroundGeneralizeLets ->
            if singleUse && not needsRigid
              then do
                (enclosed, result, done) <- groundInferIn within scope locals solved body
                Right (GroundLetRec name False [] wanted value enclosed, result, done)
              else generalize generic
          GroundExactGeneralizeLets -> generalize generic
          GroundMonomorphicLets -> Left "recursive local generalization"
    else do
      mapEither (\_ -> ()) (groundClosed solved wanted)
      (enclosed, result, done) <- groundInferIn within scope locals solved body
      Right (GroundLetRec name True [] wanted value enclosed, result, done)

-- A signed function's argument types are available before visiting its
-- body. Carry them into the lambda instead of solving for them afterwards.
groundCheckBody context globals names state wanted expression =
  let ordinary = do
        (term, actual, next) <- groundInferIn context globals names state expression
        solved <- groundUnify next wanted actual
        Right (term, solved)
      lambda slot identity name annotation body = case groundDeref state wanted of
        GroundArrow domain result -> case annotation of
          Nothing -> do
            let knownScalar = groundIsScalar state domain
            GroundBound binder within scope locals next <-
              groundBindSlot context globals names state slot identity name domain
            (term, solved) <- groundCheckBody within scope locals next result body
            seq knownScalar (Right (GroundLambda binder knownScalar domain term, solved))
          Just written -> do
            declared <- monomorphicAnnotation written >>= groundType M.empty
            unified <- groundUnify state domain declared
            let (param, afterParam) = groundName unified name
                (coerceName, afterCoerce) = groundName afterParam "coerce"
            GroundBound coerced within scope locals next <-
              groundBindSlot context globals names afterCoerce slot identity name declared
            (term, solved) <- groundCheckBody within scope locals next result body
            let knownScalar = groundIsScalar solved declared
                coercedTerm = GroundCoerce coerceName declared (GroundLiteral (XVarTerm param))
             in seq knownScalar (Right (GroundLambda param knownScalar declared (GroundLet coerced declared coercedTerm term), solved))
        _ -> ordinary
   in case expression of
        SLocalLambda binder annotation body -> lambda (Just binder) Nothing (binderSpelling binder) annotation body
        SDeclScope [identity] (SLam name annotation body) -> lambda Nothing (Just identity) name annotation body
        SLam name annotation body -> lambda Nothing Nothing name annotation body
        SGivenScope bindings body -> do
          local <- groundGivenContext context globals names bindings
          groundCheckBody local globals names state wanted body
        SCallSite _ _ body -> groundCheckBody context globals names state wanted body
        SSourceDefinition body -> groundCheckBody context globals names state wanted body
        _ -> ordinary

groundRigidVariables ty =
  let visit current node = case node of
        GroundRigid variable -> case current of
          (seen, reversed) ->
            if IS.member (T.tyVarId variable) seen
              then current
              else (IS.insert (T.tyVarId variable) seen, variable : reversed)
        GroundArrow a b -> visit (visit current a) b
        GroundCon _ args -> foldlStrict visit current args
        GroundApply f a -> visit (visit current f) a
        GroundVar _ -> current
   in reverse (snd (visit (IS.empty, []) ty))

-- The slots of the enclosing declaration stay rigid inside a polymorphic
-- constructor field. Preserve their ordinal identities even when a local
-- quantifier shadows the spelling of an outer one.
groundRigidSlots offset variables =
  mapIndexed (\i (name, kind) -> (name, XTyVar (0 - 1 - offset - i), T.bottomKind kind)) variables

groundSignedBody single policy datatypes globals names serial ty variables body =
  let context = groundModuleContextWith policy datatypes globals body
   in groundClosedBody single context globals names serial [] ty variables body

-- All declaration exits share one representation check. New checked
-- scopes affect both sides of an application, not just the wanted's RHS.
-- A recursive component shares one inference state until every row seals.
data GroundRepCheck = ExistingDeclaration | CheckedDeclaration | InferredDeclaration

groundDeclarationRep route state root inner =
  let whole = ensure (groundInnerRepFrom True state root) "ground declaration inner representation"
   in if a1NewlyAdmitted state
        then whole
        else case route of
          ExistingDeclaration -> Right ()
          CheckedDeclaration -> whole
          InferredDeclaration -> ensure (groundUnsignedInnerRep state inner) "ground parameter spine inner representation"

-- Recursive rows and constructor fields must close strictly. Only a
-- standalone signed declaration can restore its own directed boundary.
groundClosedBody single context globals names serial outer wanted variables body = do
  let kinds = M.fromList T.compareTyVar (append outer variables)
      scoped = GroundRigids True kinds context
  (term, solved@(GroundState _ _ _ next)) <- groundCheckBody scoped globals names (GroundState 0 IM.empty IM.empty serial) wanted body
  if single
    then do
      let directed value = do
            domain <- groundClosed solved wanted
            groundDirectedShape False [] variables domain body value next
      case groundSealIn kinds solved term of
        Right sealed -> do
          groundDeclarationRep ExistingDeclaration solved term term
          if a1NewlyAdmitted solved then directed sealed else Right (groundAbstract variables sealed, next)
        Left _ -> do
          ensure (not (groundIsScalar solved wanted)) "phantom scalar declaration"
          groundDeclarationRep CheckedDeclaration solved term term
          sealed <- groundSealStandalone True kinds solved term
          directed sealed
    else do
      groundStrictAdmission solved
      sealed <- groundSealIn kinds solved term
      Right (groundAbstract variables sealed, next)

groundStrictAdmission state = ensure (not (a1NewlyAdmitted state)) "ground checked local requires general inference"

-- A checked field has the same typed coercion and parameter let
-- boundaries as Constraint.desugar under a checked root.
groundCoerceChecked serial domain value =
  let name = XName serial "coerce"
   in XApp (XAbs name domain (XVarTerm name)) value

data GroundShapeFrame
  = GroundLambdaFrame XName XType XName XTerm
  | GroundLetFrame XName XTerm

groundPointerRep ty = case ty of
  XCon name [] -> not (eqString name "Int" || eqString name "Double" || eqString name "Bool")
  _ -> True

-- Undirected lambdas and cases whose inferred type specializes to a scalar
-- monotype erase differently from their polymorphic graph counterparts.
groundInnerPtrTerm root =
  let pushSpine acc (_, _, arg) =
        let next = arg : acc
         in seq next next
      pushAlt acc (XAlternative _ rhs) =
        let next = rhs : acc
         in seq next next
      worklist stack = case stack of
        [] -> True
        term : rest -> case term of
          XAbs _ ty body ->
            if groundPointerRep ty
              then worklist (body : rest)
              else False
          XCase subject ty branches ->
            if groundPointerRep ty
              then
                let withAlts = foldlStrict pushAlt rest branches
                    next = subject : withAlts
                 in seq withAlts (seq next (worklist next))
              else False
          XApp f a ->
            let tail1 = a : rest
                next = f : tail1
             in seq tail1 (seq next (worklist next))
          XLet _ rhs body ->
            let tail1 = body : rest
                next = rhs : tail1
             in seq tail1 (seq next (worklist next))
          XLetRec _ _ -> False
          XTypeAbs _ _ body -> worklist (body : rest)
          XTypeApp body _ -> worklist (body : rest)
          XInstantiationSpine _ rows ->
            let next = foldlStrict pushSpine rest rows
             in seq next (worklist next)
          XWithData _ body -> worklist (body : rest)
          _ -> worklist rest
      start = [root]
   in seq start (worklist start)

-- Nested type annotations, explicit binder annotations and local recursive
-- groups introduce graph coercions or generalizations not modeled here.
groundPlainFieldBody root =
  let pushAlt acc (SAlternative _ rhs) =
        let next = rhs : acc
         in seq next next
      worklist stack = case stack of
        [] -> True
        expr : rest -> case expr of
          SLocalLambda _ Nothing body -> worklist (body : rest)
          SLam _ Nothing body -> worklist (body : rest)
          SDeclScope [_] (SLam _ Nothing body) -> worklist (body : rest)
          SLocalLet _ rhs body ->
            let tail1 = body : rest
                next = rhs : tail1
             in seq tail1 (seq next (worklist next))
          SLet _ rhs body ->
            let tail1 = body : rest
                next = rhs : tail1
             in seq tail1 (seq next (worklist next))
          SDeclScope [_] (SLet _ rhs body) ->
            let tail1 = body : rest
                next = rhs : tail1
             in seq tail1 (seq next (worklist next))
          SGivenScope _ body -> worklist (body : rest)
          SApp f a ->
            let tail1 = a : rest
                next = f : tail1
             in seq tail1 (seq next (worklist next))
          SApplyDictionaries _ _ -> worklist rest
          SLocalUse _ -> worklist rest
          SVar _ -> worklist rest
          SGlobal _ _ -> worklist rest
          SConstructor _ -> worklist rest
          SIntLit _ -> worklist rest
          SDoubleLit _ -> worklist rest
          SBoolLit _ -> worklist rest
          SStringLit _ -> worklist rest
          SPrimitive p -> case p of
            PIfThenElse -> False
            _ -> worklist rest
          SCase subject alternatives ->
            let withAlts = foldlStrict pushAlt rest alternatives
                next = subject : withAlts
             in seq withAlts (seq next (worklist next))
          SWanted _ _ -> worklist rest
          SWantedRefs _ _ -> worklist rest
          SWantedScope _ _ -> worklist rest
          _ -> False
      start = [root]
   in seq start (worklist start)

groundCheckedShape helpers _ variables domain source sealed serial = do
  ty <- groundClosed (GroundState 0 IM.empty IM.empty 0) domain
  groundDirectedShape True helpers variables ty source sealed serial

-- Follow Constraint.directed through the source and the sealed term in
-- lockstep. Reuse the original binder as the coerced local, so every use,
-- including captures and aliases, observes the same let as on the graph.
groundDirectedShape field helpers variables ty source sealed serial = do
  let applyFrame acc frame =
        let term = case frame of
              GroundLambdaFrame arg ty binder checked -> XAbs arg ty (XLet binder checked acc)
              GroundLetFrame binder rhs -> XLet binder rhs acc
         in seq term term
      applyHelper acc (name, impl) =
        let term = XLet name impl acc
         in seq term term
      finish value count frames = do
        ensure (not field || groundInnerPtrTerm value) "ground checked inner representation"
        let directed = foldlStrict applyFrame value frames
            wrapped = foldlStrict applyHelper directed helpers
         in seq directed (seq wrapped (Right (wrapped, count)))
      shape expected body value count frames =
        let lambda written nextExpected nextBody = case (written, value) of
              (Just _, XAbs arg domain (XLet binder checked rest)) ->
                let frame = GroundLambdaFrame arg domain binder checked
                    nextFrames = frame : frames
                 in seq frame (seq nextFrames (shape nextExpected nextBody rest count nextFrames))
              (Nothing, XAbs binder ty rest) ->
                let arg = XName count (Constraint.targetNameHint (X.nameHint binder))
                    checked = groundCoerceChecked (advanceIdentity count 1) ty (XVarTerm arg)
                    frame = GroundLambdaFrame arg ty binder checked
                    nextFrames = frame : frames
                    nextCount = advanceIdentity count 2
                 in seq arg (seq checked (seq frame (seq nextFrames (seq nextCount (shape nextExpected nextBody rest nextCount nextFrames)))))
              _ -> Left "ground checked lambda shape"
            local nextBody = case value of
              XLet binder rhs rest -> do
                ensure (not field || groundInnerPtrTerm rhs) "ground checked let representation"
                let frame = GroundLetFrame binder rhs
                    nextFrames = frame : frames
                 in seq frame (seq nextFrames (shape expected nextBody rest count nextFrames))
              _ -> Left "ground checked let shape"
         in case body of
              SDeclScope _ nested -> shape expected nested value count frames
              SGivenScope _ nested -> shape expected nested value count frames
              SLocalLet _ _ nested -> local nested
              SLet _ _ nested -> local nested
              SLocalLambda _ written nested -> case expected of
                XArrow _ result -> lambda written result nested
                _ -> finish value count frames
              SLam _ written nested -> case expected of
                XArrow _ result -> lambda written result nested
                _ -> finish value count frames
              SCallSite _ _ _ -> opaque expected value count frames
              SSourceDefinition _ -> opaque expected value count frames
              _ -> finish value count frames
      -- These wrappers stop directed checking on the source side.
      opaque expected value count frames = case expected of
        XArrow _ _ -> Left "ground checked arrow under source wrapper"
        _ -> finish value count frames
  (directed, next) <- shape ty source sealed serial []
  let endCount = advanceIdentity next 1
   in seq endCount (Right (groundAbstract variables (groundCoerceChecked next ty directed), endCount))

-- Only the declaration boundary can lose its outer annotation. Repeated
-- checks on a constructor need their own coercions in the graph elaborator.
groundConstructorAnnotation validation annotation original =
  let checked = case validation of Right () -> annotation; Left _ -> Nothing
   in case original of
        SChecked _ (SApp _ _) -> checked
        SApp _ _ -> checked
        _ -> Nothing

-- GroundType describes monotypes. A fully applied constructor may also
-- have explicitly checked polymorphic fields. Check each such value in a
-- fresh state against exactly the instantiated field type. Only closed
-- xMLF terms and the term-name supply cross field boundaries. Open.check
-- still checks the assembled group, including evidence and export types.
groundConstructorBody single datatypes globals names serial annotation expected wanted prefix source =
  let ordinary = groundSignedBody single GroundSingleUseLets datatypes globals names serial wanted prefix source
      pieces expr args = case expr of
        SApp op arg -> pieces op (arg : args)
        SConstructor constructor -> Just (constructor, args)
        _ -> Nothing
      result ty = case ty of XForall _ _ body -> result body; _ -> ty
      trial = case (source, annotation) of
        (SApp _ _, Just (SAnnotation [] signature)) -> case (result expected, pieces source []) of
          (XCon owner types, Just (constructor, args)) -> do
            (decl, ctor) <- Data.lookupConstructor datatypes constructor
            let fields = Data.constructorFields ctor
                parameters = Data.datatypeParameters decl
                quantified field = case field of Quantified _ _ _ -> True; _ -> False
            ensure
              ( any quantified fields
                  && eqString owner (Data.datatypeName decl)
                  && length types
                  == length parameters
                  && length fields
                  == length args
              )
              "ground polymorphic constructor requires a complete application"
            let substitutions = M.fromList compareString (zip parameters types)
            actual <- traverseEither (T.instantiateField substitutions) fields
            let context = groundModuleContextWith GroundMonomorphicLets datatypes globals source
                enclosing = fst (Constraint.leadingVariables signature)
                argument = groundConstructorArgument datatypes context globals names enclosing prefix
            (term, next) <- foldM argument (XConstructor constructor types, serial) (zip actual args)
            Right (groundAbstract prefix (groundCoerceChecked next (result expected) term), advanceIdentity next 1)
          _ -> Left "ground constructor requires a closed result"
        _ -> Left "ground constructor requires a signed application"
   in case ordinary of
        Right _ -> ordinary
        Left _ -> case trial of Right value -> Right value; Left _ -> ordinary

groundConstructorArgument datatypes context globals names enclosing prefix (term, count) (field, value) =
  let namesOf slots = M.fromList compareString (map (\(name, v, _) -> (name, GroundRigid v)) slots)
      outer = namesOf (groundRigidSlots 0 enclosing)
      declared offset kinds ty = do
        Kinding.annotationType datatypes kinds ty
        let lead = Constraint.leadingVariables ty
            rows = groundRigidSlots (length enclosing + offset) (fst lead)
            local = namesOf rows
            variables = map (\(_, v, bound) -> (v, bound)) rows
        ensure (M.size local == length rows) "repeated ground field variable"
        shape <- Classes.fieldType (snd lead)
        domain <- groundField (M.union compareString local outer) shape
        mono <- groundClosed (GroundState 0 IM.empty IM.empty 0) domain
        let contract = foldr (\(v, bound) -> XForall v bound) mono variables
        Right (contract, domain, variables, snd lead)
      close local scope serial domain variables rowType helpers body = case body of
        SGivenScope bindings rest -> do
          within <- groundGivenContext local scope names bindings
          close within scope serial domain variables rowType helpers rest
        -- A signed helper can be used at multiple types. Its lexical
        -- declaration slot belongs only to the rest of this field.
        SDeclScope [i] (SLet hint (SSignature rhs annotation) rest) -> do
          (contract, required, binders, helperRowType) <- case annotation of
            SAnnotation [] sig -> declared (length variables) M.empty sig
            _ -> Left "ground field helper needs a closed signature"
          original <- case rhs of
            SChecked ty termBody -> do
              ensure (SourceEquality.eqSAnnotation annotation (SAnnotation [] ty)) "ground helper signature mismatch"
              Right termBody
            _ -> Right rhs
          ensure (groundPlainFieldBody original) "ground checked helper expression"
          let name = XName serial (Constraint.targetNameHint hint)
              binding = prepareGroundImport name contract
              slot = V.toInt i
              nextSerial = advanceIdentity serial 1
          ensure (not (M.member compareInt slot scope)) "repeated ground helper slot"
          (raw, end) <- seq nextSerial (groundClosedBody False local scope names nextSerial (append prefix binders) required [] original)
          (implementation, after) <- groundCheckedShape [] helperRowType binders required original raw end
          let nextScope = M.insert compareInt slot binding scope
              entry = (name, implementation)
              nextHelpers = entry : helpers
           in seq after (seq nextScope (seq entry (seq nextHelpers (close local nextScope after domain variables rowType nextHelpers rest))))
        _ -> do
          ensure (groundPlainFieldBody body) "ground checked field expression"
          (raw, end) <- groundClosedBody False local scope names serial (append prefix variables) domain [] body
          groundCheckedShape helpers rowType variables domain body raw end
   in do
        (argument, next) <- case value of
          SChecked ty body -> do
            (contract, domain, variables, rowType) <- declared 0 (M.fromList compareString enclosing) ty
            ensure (T.alphaEq field contract) "ground constructor field signature mismatch"
            close context globals count domain variables rowType [] body
          -- A direct evidence request binds no local arguments.
          -- Delegate other unannotated operands to graph inference.
          _ -> do
            ensure (Classes.isDirectWantedExpr value) "unchecked constructor field needs general inference"
            let rigid = M.fromList T.compareTyVar (map (\(v, _) -> (v, GroundRigid v)) prefix)
            domain <- groundType rigid field
            groundClosedBody False context globals names count prefix domain [] value
        let applied = XApp term argument
         in seq applied (seq next (Right (applied, next)))

groundDeclarationType datatypes annotation = case annotation of
  SAnnotation [] signature ->
    let leading = Constraint.leadingVariables signature; variables = fst leading
     in if null variables
          then do
            ty <- monomorphicAnnotation annotation
            wanted <- groundType M.empty ty
            Right (ty, wanted, [])
          else do
            Kinding.annotationType datatypes M.empty signature
            let slots = groundRigidSlots 0 variables
                names = M.fromList compareString (map (\(name, v, _) -> (name, GroundRigid v)) slots)
                bounds = M.fromList T.compareTyVar (map (\(_, v, bound) -> (v, bound)) slots)
            ensure (M.size names == length variables) "ground declaration repeats a quantified variable"
            field <- Classes.fieldType (snd leading)
            wanted <- groundField names field
            case wanted of { GroundRigid _ -> Left "bare quantified result requires general inference"; _ -> Right () }
            let ordered = groundRigidVariables wanted
            ensure (length ordered == length variables) "unused quantified variable requires general inference"
            mono <- groundClosed (GroundState 0 IM.empty IM.empty 0) wanted
            let prefix = map (\v -> (v, M.get T.compareTyVar v bounds)) ordered
            Right (foldr (\(v, bound) -> XForall v bound) mono prefix, wanted, prefix)
  _ -> Left "ground declaration needs a closed ordinary signature"

groundDeclaredBody annotation expression =
  let checked source = case source of
        SChecked ty body -> do
          ensure (SourceEquality.eqSAnnotation annotation (SAnnotation [] ty)) "ground declaration body annotation mismatch"
          Right body
        _ -> Right source
   in case expression of
        SSignature body written -> do
          ensure (SourceEquality.eqSAnnotation annotation written) "ground declaration signature mismatch"
          checked body
        _ -> checked expression

groundAbstract prefix term = foldr (\(v, bound) -> XTypeAbs v bound) term prefix

-- The conservative signed checker admits only already-monomorphic local
-- lets. Dispatch may also specialize one explicit use or instantiate a
-- resolved local. All such uses must seal and pass the target checker.
groundIndexed = groundIndexedUsing GroundMonomorphicLets Nothing

groundIndexedIn = groundIndexedUsing GroundSingleUseLets

groundIndexedUsing localLets known parameters members lowered = case (members, lowered) of
  ([(identity, (name, Just annotation, original))], (SProgram declarations expression, _)) -> do
    let entries = zip parameters (range 0 (length parameters - 1))
        -- Dictionary lookup only needs the closed scheme. Prepare the
        -- application plan at a value use, without a thunk per import.
        binding ((i, hint, ty), serial) = (V.toInt i, GroundDeferred (XName serial hint) ty)
        globals = M.fromList compareInt (map binding entries)
        ps = map (\((_, hint, ty), serial) -> (XName serial hint, ty)) entries
        core =
          if null parameters
            then expression
            else case expression of
              SDeclScope _ (SLetRec _ body) -> body
              _ -> expression
    rhs <- case core of
      SDeclScope [i] (SLet n value (SConstructor "()")) -> do
        ensure (V.toInt i == V.toInt identity && eqString n name) "ground group identity"
        Right value
      _ -> Left "not a single signed nonrecursive monotype"
    env <- Open.environmentUsing known declarations
    let datatypes = Open.dataEnvironment env
    (expected, wanted, prefix) <- groundDeclarationType datatypes annotation
    source <- groundDeclaredBody annotation rhs
    -- Check the enclosing declaration and import slots as well as the
    -- field bodies. Only the polymorphic constructor fallback needs this.
    let first = length parameters + 1
        validation = Constraint.validateIn datatypes M.empty expression
        written = groundConstructorAnnotation validation (Just annotation) original
    (implementation, _) <- case localLets of
      GroundSingleUseLets -> groundConstructorBody True datatypes globals M.empty first written expected wanted prefix source
      _ -> groundSignedBody True localLets datatypes globals M.empty first wanted prefix source
    fragment <- Open.check env ps (groundCheckTerm (XLet (XName (length parameters) name) implementation (XConstructor "()" [])))
    ensure
      ( case Open.bindings fragment of
          [(actual, ty)] -> eqString (X.nameHint actual) name && T.alphaEq expected ty
          _ -> False
      )
      "ground fragment export mismatch"
    Right fragment
  _ -> Left "ground specialization requires a signed monotype"

principalSelectorArity ty =
  let monoWorklist stack = case stack of
        [] -> True
        t : rest -> case t of
          XVar _ -> monoWorklist rest
          XArrow from to ->
            let tail1 = to : rest
                next = from : tail1
             in seq tail1 (seq next (monoWorklist next))
          XApply f a ->
            let tail1 = a : rest
                next = f : tail1
             in seq tail1 (seq next (monoWorklist next))
          XCon _ fields -> monoWorklist (groundPushStrict fields rest)
          _ -> False
      mono t =
        let start = [t]
         in seq start (monoWorklist start)
      visit count afterArrow t = case t of
        XForall variable bound body -> case bound of
          XBot ->
            let nextAfter = if afterArrow then True else count > 0
             in seq nextAfter (visit count nextAfter body)
          XBotKind _ ->
            let nextAfter = if afterArrow then True else count > 0
             in seq nextAfter (visit count nextAfter body)
          _ -> case groundBoundArrow variable bound body of
            Just substituted -> visit count True substituted
            Nothing -> Nothing
        XArrow from to ->
          if mono from
            then
              let next = count + 1
               in seq next (visit next afterArrow to)
            else Nothing
        _ -> if afterArrow && mono t then Just count else Nothing
   in visit 0 False ty

-- An inferred lambda spine returning one of its own parameters has no
-- equations between distinct parameter types. Give each lambda the same
-- independent bottom bound and bounded result as ordinary elaboration.
groundProjection :: GroundState -> GroundTerm -> Either String (XType, XTerm)
groundProjection (GroundState next _ _ _) term =
  let collect reversed expression = case expression of
        GroundLambda name _ (GroundVar slot) body ->
          let result = case body of GroundLambda _ _ _ _ -> Just (XTyVar (advanceIdentity next slot)); _ -> Nothing
           in collect ((name, XTyVar slot, result) : reversed) body
        GroundLiteral (XVarTerm name) -> do
          let rows = reverse reversed
          ensure
            (case rows of _ : _ : _ -> True; _ -> False)
            "projection has no bounded result binder"
          (ty, _) <- X.projectionParts rows name
          Right (ty, XProjection rows name)
        _ -> Left "projection requires an unannotated lambda spine"
   in collect [] term

-- The resolved lambda spine supplies all identities needed for this proof.
-- Delay construction of the bounded result rows until its width is known.
sourceProjection start expression =
  let finish count reversed selected = case selected of
        Nothing -> Nothing
        Just (_, _, name, _) ->
          if count < 2
            then Nothing
            else
              let binders pending = case pending of
                    [] -> []
                    (_, _, binder, arg) : rest ->
                      let result = case rest of [] -> Nothing; _ -> Just (XTyVar (advanceIdentity count arg))
                       in (binder, XTyVar arg, result) : binders rest
                  rows = binders (reverse reversed)
               in case X.projectionParts rows name of
                    Right (ty, _) -> Just (ty, XProjection rows name)
                    Left _ -> Nothing
      walk count serial seen reversed term =
        let enter identity hint body ids =
              let safeName = XName serial (Constraint.targetNameHint hint)
                  nextCount = advanceIdentity count 1
                  nextSerial = advanceIdentity serial 1
                  nextReversed = (identity, hint, safeName, count) : reversed
               in seq
                    safeName
                    ( seq
                        nextCount
                        ( seq
                            nextSerial
                            (seq nextReversed (walk nextCount nextSerial ids nextReversed body))
                        )
                    )
         in case term of
              SDeclScope [slot] (SLam hint Nothing body) ->
                let i = V.toInt slot
                 in if IS.member i seen then Nothing else enter (Just (Left i)) hint body (IS.insert i seen)
              SLocalLambda (Binder i hint) Nothing body -> enter (Just (Right (V.toInt i))) hint body seen
              SLam hint Nothing body -> enter Nothing hint body seen
              SCallSite _ _ body -> walk count serial seen reversed body
              SSourceDefinition body -> walk count serial seen reversed body
              SVar hint ->
                finish
                  count
                  reversed
                  ( find
                      ( \(i, rawHint, _, _) -> case i of
                          Nothing -> eqString hint rawHint
                          _ -> False
                      )
                      reversed
                  )
              SLocalUse (Binder slot _) ->
                finish
                  count
                  reversed
                  ( find
                      ( \(i, _, _, _) -> case i of
                          Just (Right identity) -> identity == V.toInt slot
                          _ -> False
                      )
                      reversed
                  )
              SGlobal slot _ ->
                finish
                  count
                  reversed
                  ( find
                      ( \(i, _, _, _) -> case i of
                          Just (Left identity) -> identity == V.toInt slot
                          _ -> False
                      )
                      reversed
                  )
              _ -> Nothing
   in walk 0 start IS.empty [] expression

data GroundSpineFrame = GroundSpineFrame Int [Int] [(XName, XType)]

-- Reject nested annotations, explicit binder annotations and local recursive
-- groups whose desugaring emits coercions or local letrec shapes not modeled
-- by groundParameterSpineIn.
groundPlainUnsignedBody :: SExpr -> Bool
groundPlainUnsignedBody root =
  let pushAlt acc (SAlternative _ rhs) =
        let next = rhs : acc
         in seq next next
      worklist stack = case stack of
        [] -> True
        expr : rest -> case expr of
          SLocalLambda _ Nothing body -> worklist (body : rest)
          SLam _ Nothing body -> worklist (body : rest)
          SDeclScope _ body -> worklist (body : rest)
          SGivenScope _ body -> worklist (body : rest)
          SSourceDefinition body -> worklist (body : rest)
          SCallSite _ _ body -> worklist (body : rest)
          SBindDictionaries _ body -> worklist (body : rest)
          SLocalLet _ rhs body ->
            let tail1 = body : rest
                next = rhs : tail1
             in seq tail1 (seq next (worklist next))
          SLet _ rhs body ->
            let tail1 = body : rest
                next = rhs : tail1
             in seq tail1 (seq next (worklist next))
          SLocalRec rows body ->
            let pushRec acc (_, mode, rhs) = case mode of
                  InferRecursive -> case acc of
                    Nothing -> Nothing
                    Just stackAcc ->
                      let next = rhs : stackAcc
                       in seq next (Just next)
                  _ -> Nothing
                tail1 = body : rest
             in case seq tail1 (foldlStrict pushRec (Just tail1) rows) of
                  Nothing -> False
                  Just next -> seq next (worklist next)
          SLetRec [(_, InferRecursive, rhs)] body ->
            let tail1 = body : rest
                next = rhs : tail1
             in seq tail1 (seq next (worklist next))
          SApp f a ->
            let tail1 = a : rest
                next = f : tail1
             in seq tail1 (seq next (worklist next))
          SCase subject alternatives ->
            let withAlts = foldlStrict pushAlt rest alternatives
                next = subject : withAlts
             in seq withAlts (seq next (worklist next))
          SApplyDictionaries _ _ -> worklist rest
          SLocalUse _ -> worklist rest
          SVar _ -> worklist rest
          SGlobal _ _ -> worklist rest
          SConstructor _ -> worklist rest
          SIntLit _ -> worklist rest
          SDoubleLit _ -> worklist rest
          SBoolLit _ -> worklist rest
          SStringLit _ -> worklist rest
          SPrimitive _ -> worklist rest
          SWanted _ _ -> worklist rest
          SWantedRefs _ _ -> worklist rest
          SWantedScope _ _ -> worklist rest
          _ -> False
      start = [root]
   in seq start (worklist start)

groundOrderedFreeVars :: GroundState -> (IntSet, [Int]) -> GroundType -> (IntSet, [Int])
groundOrderedFreeVars state initial root =
  let pushArgs rest args =
        foldlStrict (\acc a -> let next = a : acc in seq next next) rest (reverse args)
      visit acc@(seen, reversed) stack = case stack of
        [] -> acc
        current : rest -> case groundDeref state current of
          GroundVar i ->
            if IS.member i seen
              then visit acc rest
              else
                let nextSeen = IS.insert i seen
                    nextRev = i : reversed
                 in seq nextSeen (seq nextRev (visit (nextSeen, nextRev) rest))
          GroundRigid _ -> visit acc rest
          GroundArrow f a ->
            let tail1 = a : rest
                next = f : tail1
             in seq tail1 (seq next (visit acc next))
          GroundApply f a ->
            let tail1 = a : rest
                next = f : tail1
             in seq tail1 (seq next (visit acc next))
          GroundCon _ args ->
            let next = pushArgs rest args
             in seq next (visit acc next)
   in visit initial [root]

groundStarOnly :: GroundState -> GroundType -> Bool
groundStarOnly state ty =
  let pushArgs rest args =
        foldlStrict (\acc a -> let next = a : acc in seq next next) rest args
      visit stack = case stack of
        [] -> True
        current : rest -> case groundDeref state current of
          GroundVar _ -> visit rest
          GroundRigid _ -> visit rest
          GroundArrow a b ->
            let tail1 = b : rest
                next = a : tail1
             in seq tail1 (seq next (visit next))
          GroundCon _ args ->
            let next = pushArgs rest args
             in seq next (visit next)
          GroundApply f a ->
            if IS.null (groundFreeVariables state IS.empty f)
              then
                let next = a : rest
                 in seq next (visit next)
              else False
   in visit [ty]

groundTermFreeVars :: GroundState -> IntSet -> GroundTerm -> IntSet
groundTermFreeVars state initial root =
  let addTy acc ty =
        let next = groundFreeVariables state acc ty
         in seq next next
      pushTerm acc term =
        let next = FreeVarsTerm term : acc
         in seq next next
      collectBound slots =
        foldlStrict (\s (i, _) -> let next = IS.insert i s in seq next next) IS.empty slots
      visit seen stack = case stack of
        [] -> seen
        item : rest -> case item of
          FreeVarsExit outer slots ->
            let merged = IS.union outer (IS.difference seen (collectBound slots))
             in seq merged (visit merged rest)
          FreeVarsTerm node -> case node of
            GroundLiteral _ -> visit seen rest
            GroundAbstract slots rhs ->
              let exit = FreeVarsExit seen slots
                  tail1 = exit : rest
                  next = FreeVarsTerm rhs : tail1
               in seq seen (seq exit (seq tail1 (seq next (visit IS.empty next))))
            GroundVariable _ _ args ->
              let next = foldlStrict (\acc (_, ty) -> addTy acc ty) seen args
               in seq next (visit next rest)
            GroundQuantifiedUse _ _ args ->
              let next = foldlStrict (\acc (_, ty) -> addTy acc ty) seen args
               in seq next (visit next rest)
            GroundPrimitive _ args ->
              let next = foldlStrict addTy seen args
               in seq next (visit next rest)
            GroundLambda _ _ dom body ->
              let nextSeen = addTy seen dom
                  nextStack = pushTerm rest body
               in seq nextSeen (seq nextStack (visit nextSeen nextStack))
            GroundApplication f a ->
              let tail1 = pushTerm rest a
                  next = pushTerm tail1 f
               in seq tail1 (seq next (visit seen next))
            GroundTypeUse body arg ->
              let nextSeen = addTy seen arg
                  nextStack = pushTerm rest body
               in seq nextSeen (seq nextStack (visit nextSeen nextStack))
            GroundBoundUse body ->
              let nextStack = pushTerm rest body
               in seq nextStack (visit seen nextStack)
            GroundCoerce _ ty body ->
              let nextSeen = addTy seen ty
                  nextStack = pushTerm rest body
               in seq nextSeen (seq nextStack (visit nextSeen nextStack))
            GroundProjectionApplication _ rows ->
              let nextSeen = foldlStrict (\acc (ty, _, _) -> addTy acc ty) seen rows
                  nextStack = foldlStrict (\acc (_, _, body) -> pushTerm acc body) rest rows
               in seq nextSeen (seq nextStack (visit nextSeen nextStack))
            GroundConstructor _ args ->
              let next = foldlStrict addTy seen args
               in seq next (visit next rest)
            GroundCase test _ _ res rows ->
              let nextSeen = addTy seen res
                  withRows = foldlStrict (\acc (_, body) -> pushTerm acc body) rest rows
                  nextStack = pushTerm withRows test
               in seq nextSeen (seq withRows (seq nextStack (visit nextSeen nextStack)))
            GroundLet _ _ rhs body ->
              let tail1 = pushTerm rest body
                  next = pushTerm tail1 rhs
               in seq tail1 (seq next (visit seen next))
            GroundLetRec _ _ slots ty rhs body ->
              if null slots
                then
                  let nextSeen = addTy seen ty
                      tail1 = pushTerm rest body
                      nextStack = pushTerm tail1 rhs
                   in seq nextSeen (seq tail1 (seq nextStack (visit nextSeen nextStack)))
                else
                  let tail1 = pushTerm rest body
                      exit = FreeVarsExit seen slots
                      tail2 = exit : tail1
                      nextStack = pushTerm tail2 rhs
                   in seq
                        seen
                        ( seq
                            tail1
                            (seq exit (seq tail2 (seq nextStack (visit (addTy IS.empty ty) nextStack))))
                        )
            GroundLetRecGroup _ rows body ->
              let nextSeen = foldlStrict (\acc (_, ty, _) -> addTy acc ty) seen rows
                  tail1 = pushTerm rest body
                  nextStack = foldlStrict (\acc (_, _, rhs) -> pushTerm acc rhs) tail1 rows
               in seq nextSeen (seq tail1 (seq nextStack (visit nextSeen nextStack)))
            GroundWanted _ req _ ->
              let next = addTy seen req
               in seq next (visit next rest)
      start = [FreeVarsTerm root]
   in seq start (visit initial start)

-- Collect open type variables anchored in monomorphic positions (leading
-- bare lambda binders, applied parameter slots, destructured constructor
-- pattern fields, and rank-1 import parameter positions). Any open variable
-- only introduced by an unanchored polymorphic argument (e.g. \f -> f id,
-- \f -> f Empty, \f x y -> Cell id) stays absent and forces fallback to
-- general MLF graph inference so non-bottom bounds are never lost.
groundAnchoredVariables :: DataEnv -> Map XName XType -> GroundState -> GroundTerm -> IntSet
groundAnchoredVariables datatypes imports state root =
  let direct v before = case groundDeref state v of
        GroundVar i ->
          let next = IS.insert i before
           in seq next next
        _ -> before
      ports n result current =
        let now = direct result current
         in seq
              now
              ( if n == 0
                  then now
                  else case groundDeref state result of
                    GroundArrow arg rest -> ports (n - 1) rest (direct arg now)
                    _ -> now
              )
      argument found (scheme, actual) = case (scheme, groundDeref state actual) of
        (XArrow a b, GroundArrow x y) ->
          let mid = argument found (a, x)
           in seq mid (argument mid (b, y))
        (XCon c xs, GroundCon d ys) ->
          if eqString c d && length xs == length ys
            then foldlStrict argument found (zip xs ys)
            else found
        (XApply a b, GroundApply x y) ->
          let mid = argument found (a, x)
           in seq mid (argument mid (b, y))
        (_, GroundVar i) ->
          let next = IS.insert i found
           in seq next next
        _ -> found
      -- Crossing into an argument of an unknown consumer (local binding in
      -- scope, constructor, bare type-variable domain, or non-import head)
      -- enters a separate MLF generalization node. Isolate newly introduced
      -- local binders and only propagate monomorphic structure grounded in
      -- outerScope so nested polymorphic arguments never leak outer anchors.
      visitIsolatedArgs outerScope found args = foldlStrict (visitIsolated outerScope) found args
      consumeIsolated outerScope pending found scheme = case (pending, scheme) of
        ([], _) -> found
        (_, XForall _ XBot body) -> consumeIsolated outerScope pending found body
        (_, XForall _ (XBotKind _) body) -> consumeIsolated outerScope pending found body
        (_, XForall v bound body) -> case groundBoundArrow v bound body of
          Just substituted -> consumeIsolated outerScope pending found substituted
          Nothing -> visitIsolatedArgs outerScope found pending
        (arg : more, XArrow domain rest) ->
          let next = case arg of
                GroundLiteral (XVarTerm vName) -> case M.lookup X.compareName vName outerScope of
                  Nothing -> found
                  Just actual -> argument found (domain, actual)
                _ -> visitIsolated outerScope found arg
           in seq next (consumeIsolated outerScope more next rest)
        (remaining, _) -> visitIsolatedArgs outerScope found remaining
      visitIsolatedNamed outerScope found name args = case M.lookup X.compareName name outerScope of
        Just operand ->
          let afterHead = ports (length args) operand found
           in seq afterHead (visitIsolatedArgs outerScope afterHead args)
        Nothing -> case M.lookup X.compareName name imports of
          Just scheme -> consumeIsolated outerScope args found scheme
          Nothing -> visitIsolatedArgs outerScope found args
      visitIsolated outerScope found node = case node of
        GroundApplication _ _ -> case collectSpine [] node of
          (headNode, args) -> case headNode of
            GroundLiteral (XVarTerm name) -> visitIsolatedNamed outerScope found name args
            GroundVariable name _ _ -> visitIsolatedNamed outerScope found name args
            GroundQuantifiedUse name _ _ -> visitIsolatedNamed outerScope found name args
            _ ->
              let afterHead = visitIsolated outerScope found headNode
               in seq afterHead (visitIsolatedArgs outerScope afterHead args)
        GroundTypeUse body _ -> visitIsolated outerScope found body
        GroundBoundUse body -> visitIsolated outerScope found body
        GroundCoerce _ _ body -> visitIsolated outerScope found body
        GroundProjectionApplication _ rows ->
          foldlStrict (\s (_, _, body) -> visitIsolated outerScope s body) found rows
        GroundCase test scrutTy _ _ rows ->
          let afterTest = visitIsolated outerScope found test
              fromOuter = case test of
                GroundLiteral (XVarTerm vName) -> M.member X.compareName vName outerScope
                _ -> False
              relevant (XConstructorPattern _ _, _) = True
              relevant _ = False
              dArgs = case groundDeref state scrutTy of
                GroundCon _ fields -> fields
                _ -> []
              marked =
                if fromOuter && any relevant rows
                  then foldlStrict (\s field -> direct field s) afterTest dArgs
                  else afterTest
           in foldlStrict (\s (_, body) -> visitIsolated outerScope s body) marked rows
        GroundLet _ _ rhs body ->
          let afterRhs = visitIsolated outerScope found rhs
           in seq afterRhs (visitIsolated outerScope afterRhs body)
        GroundLetRec _ _ _ _ rhs body ->
          let afterRhs = visitIsolated outerScope found rhs
           in seq afterRhs (visitIsolated outerScope afterRhs body)
        GroundLetRecGroup _ rows body ->
          let afterBody = visitIsolated outerScope found body
           in seq afterBody (foldlStrict (\s (_, _, rhs) -> visitIsolated outerScope s rhs) afterBody rows)
        _ -> found
      visitLambdaArg scope found scheme node = case (scheme, node) of
        (XArrow domScheme restScheme, GroundLambda binder _ dom body) ->
          let nextFound = argument found (domScheme, dom)
              nextScope = M.insert X.compareName binder dom scope
           in seq nextFound (seq nextScope (visitLambdaArg nextScope nextFound restScheme body))
        _ -> visit scope found node
      collectSpine args node = case node of
        GroundApplication f a ->
          let nextArgs = a : args
           in seq nextArgs (collectSpine nextArgs f)
        GroundTypeUse body _ -> collectSpine args body
        GroundBoundUse body -> collectSpine args body
        _ -> (node, args)
      consumeArgs scope pending found scheme = case (pending, scheme) of
        ([], _) -> found
        (_, XForall _ XBot body) -> consumeArgs scope pending found body
        (_, XForall _ (XBotKind _) body) -> consumeArgs scope pending found body
        (_, XForall v bound body) -> case groundBoundArrow v bound body of
          Just substituted -> consumeArgs scope pending found substituted
          Nothing -> visitIsolatedArgs scope found pending
        (arg : more, XArrow domain rest) ->
          let next = case arg of
                GroundLiteral (XVarTerm vName) -> case M.lookup X.compareName vName scope of
                  Nothing -> found
                  Just actual -> argument found (domain, actual)
                GroundLambda _ _ _ _ -> case domain of
                  XArrow _ _ -> visitLambdaArg scope found domain arg
                  _ -> found
                _ -> case domain of
                  XVar _ -> visitIsolated scope found arg
                  _ -> visit scope found arg
           in seq next (consumeArgs scope more next rest)
        (remaining, _) -> visitIsolatedArgs scope found remaining
      visitNamedSpine scope found name args = case M.lookup X.compareName name scope of
        Just operand ->
          let afterHead = ports (length args) operand found
           in seq afterHead (visitIsolatedArgs scope afterHead args)
        Nothing -> case M.lookup X.compareName name imports of
          Just scheme -> consumeArgs scope args found scheme
          Nothing -> visitIsolatedArgs scope found args
      visitSpine scope found headNode args = case headNode of
        GroundLiteral (XVarTerm name) -> visitNamedSpine scope found name args
        GroundVariable name _ _ -> visitNamedSpine scope found name args
        GroundQuantifiedUse name _ _ -> visitNamedSpine scope found name args
        _ ->
          let afterHead = visit scope found headNode
           in seq afterHead (visitIsolatedArgs scope afterHead args)
      visitCaseBranch scope scrutTy dArgs found (pat, body) = case pat of
        XConstructorPattern ctor patBinders ->
          case Data.lookupConstructor datatypes ctor of
            Right (decl, ctorDecl) ->
              let params = Data.datatypeParameters decl
               in if length params == length dArgs
                    then case traverseEither (groundField (M.fromList compareString (zip params dArgs))) (Data.constructorFields ctorDecl) of
                      Right fieldTys ->
                        if length fieldTys == length patBinders
                          then
                            let bindField (accFound, accScope) (mBinder, fTy) =
                                  let nextFound = direct fTy accFound
                                      nextScope = case mBinder of
                                        Nothing -> accScope
                                        Just bName -> M.insert X.compareName bName fTy accScope
                                   in seq nextFound (seq nextScope (nextFound, nextScope))
                                (branchFound, branchScope) =
                                  foldlStrict bindField (found, scope) (zip patBinders fieldTys)
                             in visit branchScope branchFound body
                          else visit scope found body
                      Left _ -> visit scope found body
                    else visit scope found body
            Left _ -> visit scope found body
        XDefaultPattern (Just bName) ->
          let nextScope = M.insert X.compareName bName scrutTy scope
           in seq nextScope (visit nextScope found body)
        XDefaultPattern Nothing -> visit scope found body
      visitLocalFun scope found node = case node of
        GroundLambda binder _ dom body ->
          let nextScope = M.insert X.compareName binder dom scope
           in seq nextScope (visitLocalFun nextScope found body)
        _ -> visit scope found node
      visit scope found node =
        let sub = visit scope
         in case node of
              GroundLiteral (XVarTerm name) -> visitNamedSpine scope found name []
              GroundVariable name _ _ -> visitNamedSpine scope found name []
              GroundQuantifiedUse name _ _ -> visitNamedSpine scope found name []
              GroundAbstract _ rhs -> sub found rhs
              GroundLambda _ _ _ _ -> found
              GroundApplication _ _ -> case collectSpine [] node of
                (headNode, args) -> visitSpine scope found headNode args
              GroundTypeUse body _ -> sub found body
              GroundBoundUse body -> sub found body
              GroundCoerce _ _ body -> sub found body
              GroundProjectionApplication _ rows ->
                foldlStrict (\s (_, _, body) -> sub s body) found rows
              GroundCase test scrutTy _ _ rows ->
                let relevant (XConstructorPattern _ _, _) = True
                    relevant _ = False
                    dArgs = case groundDeref state scrutTy of
                      GroundCon _ fields -> fields
                      _ -> []
                    marked =
                      let afterTest = sub found test
                       in if any relevant rows
                            then foldlStrict (\s field -> direct field s) afterTest dArgs
                            else afterTest
                 in foldlStrict (visitCaseBranch scope scrutTy dArgs) marked rows
              GroundLet name rhsTy rhs body -> case rhs of
                GroundAbstract _ _ ->
                  let afterRhs = sub found rhs
                   in seq afterRhs (visit scope afterRhs body)
                _ ->
                  let afterRhs = visitLocalFun scope found rhs
                      nextScope = M.insert X.compareName name rhsTy scope
                   in seq afterRhs (seq nextScope (visit nextScope afterRhs body))
              GroundLetRec name mono _ recTy rhs body ->
                if mono
                  then
                    let nextScope = M.insert X.compareName name recTy scope
                        afterRhs = seq nextScope (visitLocalFun nextScope found rhs)
                     in seq afterRhs (visit nextScope afterRhs body)
                  else sub found body
              GroundLetRecGroup _ rows body ->
                let nextScope =
                      foldlStrict
                        (\s (name, recTy, _) -> let updated = M.insert X.compareName name recTy s in seq updated updated)
                        scope
                        rows
                    afterBody = seq nextScope (visit nextScope found body)
                 in seq afterBody (foldlStrict (\s (_, _, rhs) -> visitLocalFun nextScope s rhs) afterBody rows)
              _ -> found
      gather scope found node = case node of
        GroundLambda name _ domain body ->
          let nextScope = M.insert X.compareName name domain scope
              nextFound = direct domain found
           in seq nextScope (seq nextFound (gather nextScope nextFound body))
        _ -> visit scope found node
   in gather M.empty IS.empty root

-- A terminal body that is a direct application spine whose head is a
-- rank-1 principal import or constructor (never a curried GroundPrincipalSelector
-- whose partial application would retain inner result-hypothesis bounds) and
-- whose arguments introduce no unanchored open variable binds all remaining
-- result variables directly at the body's generalization node.
groundRootHeadSafe :: Map XName XType -> GroundState -> IntSet -> GroundTerm -> Bool
groundRootHeadSafe imports state fixed value =
  let walk args node = case node of
        GroundApplication f a ->
          let nextArgs = a : args
           in seq nextArgs (walk nextArgs f)
        GroundTypeUse body _ -> walk args body
        GroundVariable _ scheme _ -> groundPrincipalScheme scheme && allArgSafe args
        GroundQuantifiedUse name _ _ ->
          ( case M.lookup X.compareName name imports of
              Just scheme -> groundPrincipalScheme scheme
              Nothing -> False
          )
            && allArgSafe args
        GroundConstructor _ _ -> allArgSafe args
        GroundLiteral _ -> allArgSafe args
        _ -> False
      allArgSafe pending = case pending of
        [] -> True
        arg : rest ->
          if IS.isSubsetOf (groundTermFreeVars state IS.empty arg) fixed
            then allArgSafe rest
            else False
   in walk [] value

-- Verify exact RuntimeRep parity with Elaborate before sealing.
-- Under GroundExactGeneralizeLets every polymorphic let generalizes via
-- XTypeAbs; for inner lambdas and cases, a scalar final type matches
-- Elaborate iff it was already scalar when the lambda/case itself finished
-- inferring (before any outer call site could monomorphize an ungeneralized
-- variable). Monomorphic local recursive helpers (mono == True) safely allow
-- scalar parameter lambdas at top level, while single-use polymorphic
-- recursive helpers (mono == False) require pointer or locally-scalar params.
groundUnsignedInnerRep :: GroundState -> GroundTerm -> Bool
groundUnsignedInnerRep state root = groundInnerRepFrom False state root

groundInnerRepFrom nested state root =
  let pointer ty = not (groundIsScalar state ty)
      pushAlt inLam acc (_, rhs) =
        let next = (inLam, rhs) : acc
         in seq next next
      pushProj inLam acc (_, _, rhs) =
        let next = (inLam, rhs) : acc
         in seq next next
      peelDefLam term = case term of
        GroundAbstract _ body -> peelDefLam body
        GroundLambda _ _ _ body -> peelDefLam body
        _ -> term
      pushRecGroup inLam acc (_, ty, rhs) = case acc of
        Nothing -> Nothing
        Just stack ->
          if pointer ty
            then
              let inner = if inLam then rhs else peelDefLam rhs
                  next = (inLam, inner) : stack
               in seq next (Just next)
            else Nothing
      worklist stack = case stack of
        [] -> True
        (inLam, term) : rest -> case term of
          GroundLambda _ knownScalar ty body ->
            if knownScalar || pointer ty
              then
                let next = (True, body) : rest
                 in seq next (worklist next)
              else False
          GroundCase subject _ knownScalar ty branches ->
            if knownScalar || pointer ty
              then
                let withAlts = foldlStrict (pushAlt inLam) rest branches
                    next = (inLam, subject) : withAlts
                 in seq withAlts (seq next (worklist next))
              else False
          GroundApplication f a ->
            -- An imported arrow can supply its scalar domain before its
            -- argument is inferred. In a new checked path this is not
            -- evidence that the graph's parameter is scalar.
            let unsafeOperand = case a of
                  GroundLambda _ _ ty _ -> nested && not (pointer ty)
                  _ -> False
                tail1 = (inLam, a) : rest
                next = (inLam, f) : tail1
             in if unsafeOperand then False else seq tail1 (seq next (worklist next))
          GroundLet _ _ rhs body ->
            let innerRhs = if inLam then rhs else peelDefLam rhs
                tail1 = (inLam, body) : rest
                next = (inLam, innerRhs) : tail1
             in seq tail1 (seq next (worklist next))
          GroundLetRec _ mono _ ty rhs body ->
            if pointer ty
              then
                let rhsEntry = if not inLam && mono then (False, peelDefLam rhs) else (True, rhs)
                    tail1 = (inLam, body) : rest
                    next = rhsEntry : tail1
                 in seq rhsEntry (seq tail1 (seq next (worklist next)))
              else False
          GroundLetRecGroup True _ _ -> False
          GroundLetRecGroup False defs body ->
            let tail1 = (inLam, body) : rest
             in case seq tail1 (foldlStrict (pushRecGroup inLam) (Just tail1) defs) of
                  Nothing -> False
                  Just next -> seq next (worklist next)
          GroundAbstract _ body ->
            let next = (inLam, body) : rest
             in seq next (worklist next)
          GroundTypeUse body _ ->
            let next = (inLam, body) : rest
             in seq next (worklist next)
          GroundBoundUse body ->
            let next = (inLam, body) : rest
             in seq next (worklist next)
          GroundCoerce _ _ body ->
            -- Sealing checks each coercion chain at its own boundary.
            -- Do not scan nested subtrees twice.
            if nested then worklist rest else worklist ((inLam, body) : rest)
          GroundProjectionApplication _ rows ->
            let next = foldlStrict (pushProj inLam) rest rows
             in seq next (worklist next)
          _ -> worklist rest
      start = [(nested, root)]
   in seq start (worklist start)

groundParameterSpine :: GroundState -> SExpr -> GroundType -> GroundTerm -> Either String (XType, XTerm)
groundParameterSpine = groundParameterSpineIn True Data.emptyDataEnv []

groundParameterSpineIn ::
  Bool ->
  DataEnv ->
  [(XName, XType)] ->
  GroundState ->
  SExpr ->
  GroundType ->
  GroundTerm ->
  Either String (XType, XTerm)
groundParameterSpineIn allowPhantomEvidence datatypes parameters state@(GroundState next known ranks serial) expression ty term = do
  ensure (groundPlainUnsignedBody expression) "ground parameter spine requires plain body"
  ensure (groundStarOnly state ty) "ground parameter spine requires star-kinded variables"
  let vars = reverse (snd (groundOrderedFreeVars state (IS.empty, []) ty))
  ensure (not (null vars)) "ground parameter spine requires an open variable"
  let imports = M.fromList X.compareName parameters
      fixed = groundAnchoredVariables datatypes imports state term
      insertRigid current i =
        let updated = IM.insert i (GroundRigid (XTyVar i)) current
         in seq updated updated
      rigid = GroundState next (foldlStrict insertRigid known vars) ranks serial
      scope = M.fromList T.compareTyVar (map (\i -> (XTyVar i, XBot)) vars)
      outerWanted = groundOuterWantedVars state term
  ensure (not (any (\i -> IS.member i outerWanted) vars)) "outer wanted variable"
  _ <- groundLocalEvidenceWith False scope state rigid vars term
  -- Batched dictionary abstractions have a single shared graph scope.
  -- Only use the one-scope-per-lambda rule for explicit abstractions.
  let explicit source = case source of
        SLocalLambda _ _ body -> explicit body
        SDeclScope [_] (SLam _ _ body) -> explicit body
        SLam _ _ body -> explicit body
        SCallSite _ _ body -> explicit body
        SSourceDefinition body -> explicit body
        SGivenScope _ body -> explicit body
        SBindDictionaries _ _ -> False
        _ -> True
      quantify vs pair =
        foldlStrict
          ( \(scheme, body) i ->
              let v = XTyVar i
                  nextTy = XForall v XBot scheme
                  nextTerm = XTypeAbs v XBot body
               in seq nextTy (seq nextTerm (nextTy, nextTerm))
          )
          pair
          (reverse vs)
      wrap pair reversedBinders =
        foldlStrict
          ( \(scheme, body) (n, arg) ->
              let nextTy = XArrow arg scheme
                  nextTerm = XAbs n arg body
               in seq nextTy (seq nextTerm (nextTy, nextTerm))
          )
          pair
          reversedBinders
      applyFrame (bound, body) (GroundSpineFrame rId sources reversedBinders) =
        let wrapped = case bound of
              XForall _ _ _ ->
                let r = XTyVar rId
                    (scheme, arguments) = wrap (XVar r, X.instantiate body (XHyp r)) reversedBinders
                    nextTy = XForall r bound scheme
                    nextTerm = XTypeAbs r bound arguments
                 in seq nextTy (seq nextTerm (nextTy, nextTerm))
              _ -> wrap (bound, body) reversedBinders
            result = quantify sources wrapped
         in seq (fst result) (seq (snd result) result)
      finishLeaf seen frames result value = do
        let resultOnly = reverse (snd (groundOrderedFreeVars state (seen, []) result))
            unanchoredSeen = not (IS.isSubsetOf seen fixed)
            unanchoredResult = any (\i -> not (IS.member i fixed)) resultOnly
        ensure
          ( case groundDeref state result of
              GroundVar v -> IS.member v seen
              _ -> True
          )
          "bare quantified result requires general inference"
        ensure (not unanchoredSeen) "ground specialization is ambiguous"
        ensure (not unanchoredResult || groundRootHeadSafe imports state fixed value) "ground specialization is ambiguous"
        groundDeclarationRep InferredDeclaration rigid term value
        output <- groundClosed rigid result
        body <- groundSealStandalone allowPhantomEvidence scope rigid value
        let leaf = quantify resultOnly (output, body)
         in seq (fst leaf) (seq (snd leaf) (Right (foldlStrict applyFrame leaf frames)))
      peel fresh seen frames result value = case (groundDeref state result, value) of
        (GroundArrow input rest, GroundLambda binder _ _ rhs) -> do
          arg <- groundClosed rigid input
          let (nextSeen, newVars) = groundOrderedFreeVars state (seen, []) input
              frame = GroundSpineFrame fresh (reverse newVars) [(binder, arg)]
              nextFrames = frame : frames
              nextFresh = advanceIdentity fresh 1
           in seq
                nextSeen
                ( seq
                    frame
                    ( seq
                        nextFrames
                        (seq nextFresh (peel nextFresh nextSeen nextFrames rest rhs))
                    )
                )
        _ -> finishLeaf seen frames result value
      -- buildDictionaryPrefixIn introduces one graph generalization for
      -- the complete dictionary telescope. Use one result hypothesis for
      -- that whole prefix and collect all open variables in its domains.
      batch labels inputs reversed result value = case (labels, groundDeref state result, value) of
        ([], _, _) ->
          let (seen, newVars) = foldlStrict (groundOrderedFreeVars state) (IS.empty, []) (reverse inputs)
              frame = GroundSpineFrame next (reverse newVars) reversed
              nextFresh = advanceIdentity next 1
           in seq seen (seq frame (seq nextFresh (peel nextFresh seen [frame] result value)))
        (label : more, GroundArrow domain tail, GroundLambda binder _ _ body) -> do
          ensure (eqString (Constraint.targetNameHint label) (X.nameHint binder)) "dictionary name changed"
          arg <- groundClosed rigid domain
          let nextInputs = domain : inputs
              nextReversed = (binder, arg) : reversed
           in seq nextInputs (seq nextReversed (batch more nextInputs nextReversed tail body))
        _ -> Left "dictionary spine shape"
      enter source = case source of
        SCallSite _ _ body -> enter body
        SSourceDefinition body -> enter body
        SGivenScope _ body -> enter body
        SBindDictionaries labels body -> do
          ensure (not (null labels) && explicit body) "batched lambda parameters"
          batch labels [] [] ty term
        _ -> do
          ensure (explicit source) "batched lambda parameters"
          peel next IS.empty [] ty term
  enter expression

groundPrincipalImport name ty =
  if groundPrincipalScheme ty
    then Just (prepareGroundImport name ty)
    else mapOptional (GroundPrincipalSelector name ty) (principalSelectorArity ty)

-- Keep the declared source binding and all use sites; the root is
-- admitted only if its result and its complete checked term are solved
-- without any expected type. Every admitted import has rank one.
unsignedGroundIndexedIn known parameters members lowered = do
  result <- unsignedGroundIndexedWith False known parameters members lowered
  case result of
    Just fragment -> Right fragment
    Nothing -> Left "non-ground local evidence"

-- Only the speculative local trial can decline a proven open root.
-- Failure to infer it here still permits ordinary inference to solve it.
unsignedGroundIndexedWith ::
  forall a b c d.
  Bool ->
  Maybe Open.Environment ->
  [(V.Index a, String, XType)] ->
  [(V.Index b, (String, Maybe c, SExpr))] ->
  (SProgram, d) ->
  Either String (Maybe Open.Fragment)
unsignedGroundIndexedWith groundOnly known parameters members lowered = case (members, lowered) of
  ([(identity, (name, Nothing, _))], (SProgram declarations expression, _)) -> do
    let indexed = zip parameters (range 0 (length parameters - 1))
        admitted =
          mapMaybe
            ( \((slot, hint, ty), serial) ->
                mapOptional (\value -> (V.toInt slot, hint, value)) (groundPrincipalImport (XName serial hint) ty)
            )
            indexed
        globals = M.fromList compareInt (map (\(slot, _, value) -> (slot, value)) admitted)
        names = M.fromList compareString (map (\(_, hint, value) -> (hint, value)) admitted)
        ps = map (\((_, hint, ty), serial) -> (XName serial hint, ty)) indexed
        core =
          if null parameters
            then expression
            else case expression of
              SDeclScope _ (SLetRec _ body) -> body
              _ -> expression
    rhs <- case core of
      SDeclScope [i] (SLet hint value (SConstructor "()")) -> do
        ensure (V.toInt i == V.toInt identity && eqString hint name) "unsigned ground binding identity"
        Right value
      _ -> Left "unsigned ground requires a singleton nonrecursive binding"
    env <- Open.environmentUsing known declarations
    let datatypes = Open.dataEnvironment env; count = length parameters
    let checked (expected, implementation) = do
          fragment <- Open.check env ps (groundCheckGroup members (XLet (XName count name) implementation (XConstructor "()" [])))
          ensure
            ( case Open.bindings fragment of
                [(actual, ty)] -> eqString (X.nameHint actual) name && T.alphaEq expected ty
                _ -> False
            )
            "unsigned ground export mismatch"
          Right (Just fragment)
        infer = do
          (template, ty, solved) <-
            groundInferIn
              (groundModuleContextWith GroundExactGeneralizeLets datatypes globals rhs)
              globals
              M.empty
              (GroundState 0 IM.empty IM.empty (count + 1))
              rhs
          case groundClosed solved ty of
            Right closed -> case groundSeal solved template of
              Right sealed -> do
                groundDeclarationRep ExistingDeclaration solved template template
                checked (closed, sealed)
              Left _ ->
                let peelTop node = case node of
                      GroundLambda _ _ _ body -> peelTop body
                      _ -> node
                 in do
                      ensure (groundPlainUnsignedBody rhs) "ground specialization requires plain body"
                      groundDeclarationRep InferredDeclaration solved template (peelTop template)
                      sealed <- groundSealStandalone True M.empty solved template
                      checked (closed, sealed)
            Left _ ->
              if groundOnly
                then Right Nothing
                else
                  let parameterized = groundParameterSpineIn True datatypes ps solved rhs ty template
                   in do
                        proof <-
                          if null parameters
                            then case groundProjection solved template of
                              Right projection -> Right projection
                              Left _ -> parameterized
                            else parameterized
                        checked proof
    case (if null parameters then sourceProjection 1 rhs else Nothing) of
      Just proof -> if groundOnly then Right Nothing else checked proof
      Nothing -> infer
  _ -> Left "unsigned ground requires an inferred binding"

-- Each member of a fully signed recursive group can be checked against the
-- common declared environment. Its local unification variables cannot occur
-- in a peer's closed signature. Only the term identity supply crosses RHSs.
data GroundMember = GroundMember Int XName XType GroundType [(XTyVar, XType)] SExpr

groundRecursiveIndexed = groundRecursiveIndexedIn Nothing

groundRecursiveIndexedIn = groundRecursiveIndexedUsing groundRecursiveGroupIn

groundRecursiveDispatchIn report =
  groundRecursiveIndexedUsing
    (groundRecursiveGroupUsing (groundRecursiveRoutes report))

groundRecursiveIndexedUsing ::
  forall a b c d e.
  (a -> b -> c -> [DataDecl] -> SExpr -> Either String d) ->
  a ->
  b ->
  c ->
  (SProgram, e) ->
  Either String d
groundRecursiveIndexedUsing group known parameters members lowered = case lowered of
  (SProgram declarations expression, _) -> group known parameters members declarations expression
  _ -> Left "ground recursive group requires lowered declarations"

groundRecursiveGroup = groundRecursiveGroupIn Nothing

groundRecursiveGroupIn =
  groundRecursiveGroupUsing
    ( \datatypes declared count _ definitions complete -> do
        rows <- groundSignedRecursiveRows datatypes declared count definitions
        complete Nothing rows
    )

-- The signed and mixed routes share inventory validation and target checking.
-- Share the signed attempt too: a signed RHS failure must not retry as mixed.
groundRecursiveRoutes report datatypes declared count imported definitions complete =
  case groundSignedRecursiveRows datatypes declared count definitions of
    Right rows -> mapEither (report IndexedSignedRecursion) (complete Nothing rows)
    Left reason -> case groundMixedForwarderRows datatypes declared count imported definitions reason of
      Right rows -> mapEither (report IndexedMixedForwarder) (complete Nothing rows)
      Left _ -> do
        (rows, prepared) <- groundInferredRows datatypes declared count imported definitions reason
        mapEither (report IndexedSpecialized) (complete (Just prepared) rows)

groundSignedRecursiveRows datatypes declared count = traverseEither (groundMember datatypes declared count)

groundRecursiveGroupUsing selectRows known parameters members declarations expression = do
  let sorted = sortBy (\(_, n, _) (_, m, _) -> compareString n m) parameters
      imported = mapIndexed (\serial (i, name, ty) -> (V.toInt i, XName serial name, ty)) sorted
      count = length imported
      declared = M.fromList compareInt (map (\(i, value) -> (V.toInt i, value)) members)
  core <- case (sorted, expression) of
    ([], _) -> Right expression
    (_, SDeclScope ids (SLetRec stubs body)) -> do
      ensure
        ( eqList eqInt (map V.toInt ids) (map (\(id, _, _) -> id) imported)
            && eqList eqString (map (\(n, _, _) -> n) stubs) (map (\(_, n, _) -> X.nameHint n) imported)
        )
        "ground recursive import scope"
      Right body
    _ -> Left "ground recursive import boundary"
  env <- Open.environmentUsing known declarations
  let datatypes = Open.dataEnvironment env
  definitions <- case core of
    SDeclScope ids (SLetRec definitions (SConstructor "()")) -> do
      ensure
        ( not (null definitions)
            && length ids
            == length definitions
            && length ids
            == length members
            && length members
            == M.size declared
        )
        "ground recursive declaration inventory"
      Right (mapIndexed (,) (zip ids definitions))
    _ -> Left "ground specialization requires a recursive group"
  let importedBindings = map (\(i, n, ty) -> (i, n, prepareGroundImport n ty)) imported
      validation = Constraint.validateIn datatypes M.empty expression
      complete prepared rows = do
        let bindings = append importedBindings (map groundRecursiveMemberBinding rows)
            globals = groundRecursiveSlots bindings
            names = groundRecursiveNames bindings
            ps = map (\(_, n, ty) -> (n, ty)) imported
            memberTypes = map (\(GroundMember _ n ty _ _ _) -> (n, ty)) rows
        ensure (M.size globals == length bindings && M.size names == length bindings) "duplicate ground recursive binding"
        let (terms, first) = case prepared of
              Nothing -> (IM.empty, advanceIdentity count (length rows))
              Just result -> result
            checkRow (done, serial) (GroundMember i binder ty wanted prefix rhs) = case IM.lookup i terms of
              Just term -> Right ((binder, ty, term) : done, serial)
              Nothing -> do
                let annotation = case M.lookup compareInt i declared of
                      Just (_, ann, original) -> groundConstructorAnnotation validation ann original
                      _ -> Nothing
                (sealed, next) <- groundConstructorBody False datatypes globals M.empty serial annotation ty wanted prefix rhs
                Right ((binder, ty, sealed) : done, next)
        (reversed, _) <- foldM checkRow ([], first) rows
        fragment <- Open.check env ps (groundCheckGroup members (XLetRec (reverse reversed) (XConstructor "()" [])))
        ensure
          ( eqList
              (\(n, ty) (m, other) -> X.equalName n m && T.alphaEq ty other)
              memberTypes
              (Open.bindings fragment)
          )
          "ground recursive export mismatch"
        Right fragment
  selectRows datatypes declared count imported definitions complete

groundRecursiveMemberBinding (GroundMember i n scheme ty prefix _) =
  ( i,
    n,
    if null prefix && monomorphicTarget scheme
      then GroundLocal n ty
      else case groundPrincipalImport n scheme of
        Just binding -> binding
        Nothing -> prepareGroundImport n scheme
  )

groundRecursiveSlots rows = M.fromList compareInt (map (\(i, _, value) -> (i, value)) rows)

groundRecursiveNames rows = M.fromList compareString (map (\(_, n, value) -> (X.nameHint n, value)) rows)

-- Only unsigned definitions within one recursive component may place
-- equations on one another. In particular, a signed caller must not
-- specialize another member's inferred contract. Use the same rank-one
-- imports as a nonrecursive unsigned declaration. Every exported type has
-- to close before any signed body is inspected.
groundInferredRows datatypes declared count imported definitions reason = do
  let pending = filter groundUnsignedMember definitions
      unsigned = map (\(_, (i, (n, mode, rhs))) -> (DeclRef i n, mode, rhs)) pending
      components = Dependency.recursiveMemberGroups (Dependency.valueOccurrences False False) unsigned
  ensure (not (null pending)) reason
  let fresh (reversed, state) row@(ordinal, (i, (name, mode, rhs))) = case mode of
        InferRecursive -> do
          case M.lookup compareInt (V.toInt i) declared of
            Just (hint, Nothing, _) -> ensure (eqString name hint) reason
            _ -> Left reason
          let (slot, next) = groundFresh state
              member = GroundMember (V.toInt i) (XName (advanceIdentity count ordinal) name) XBot slot [] rhs
          Right ((True, member) : reversed, next)
        _ -> do
          signed <- groundMember datatypes declared count row
          Right ((False, signed) : reversed, state)
  (reversed, state) <- foldM fresh ([], GroundState 0 IM.empty IM.empty (advanceIdentity count (length definitions))) definitions
  let rows = reverse reversed
      principal (slot, binder, ty) = mapOptional (\binding -> (slot, binder, binding)) (groundPrincipalImport binder ty)
      signed (inferred, GroundMember slot name ty _ _ _) =
        if inferred then Nothing else principal (slot, name, ty)
      bindings = append (mapMaybe principal imported) (mapMaybe signed rows)
      initialSchemes =
        append
          (map (\(_, binder, ty) -> (binder, ty)) imported)
          (mapMaybe (\(inferred, GroundMember _ name ty _ _ _) -> if inferred then Nothing else Just (name, ty)) rows)
      globals = groundRecursiveSlots bindings
      names = groundRecursiveNames bindings
      waiting = IM.fromList (map (\(_, row@(GroundMember slot _ _ _ _ _)) -> (slot, row)) (filter fst rows))
      findRow (ref, _, _) = case ref of
        DeclRef i _ -> case IM.lookup (V.toInt i) waiting of
          Just row -> Right row
          Nothing -> Left reason
        _ -> Left reason
      enter scope (GroundMember slot name _ ty _ _) = M.insert compareInt slot (GroundLocal name ty) scope
      isSelfRecursive i rhs =
        let owns ref = case ref of
              DeclRef j _ -> V.toInt j == i
              _ -> False
         in any owns (Dependency.valueOccurrences False False rhs)
      constrain scope (terms, current) row@(GroundMember i _ _ wanted _ rhs) = do
        let context = groundModuleContextWith GroundGeneralizeLets datatypes scope rhs
        (term, solved) <- groundCheckBody context scope M.empty current wanted rhs
        Right ((row, term) : terms, solved)
      seal solved (known, schemes, ready) (GroundMember i n _ wanted _ rhs, term) = do
        scheme <- groundClosed solved wanted
        ty <- groundType M.empty scheme
        value <- groundSealRecursive solved term
        let row = GroundMember i n scheme ty [] rhs
            nextSchemes = (n, scheme) : schemes
         in seq nextSchemes (Right (enter known row, nextSchemes, IM.insert i (row, value) ready))
      -- No recursive row may open the checked-local or phantom evidence fallback.
      -- A signed edge can connect otherwise independent unsigned components.
      -- Enter just the current knot alongside imports and closed predecessors.
      -- Seal its contracts and proofs before any dependent body is visited.
      -- A non-self-recursive unsigned singleton may generalize open parameter
      -- variables directly through groundParameterSpineIn.
      stage (known, schemes, ready, first) component = do
        group <- traverseEither findRow component
        let GroundState start _ _ _ = state
            mutual = do
              let scope = foldlStrict enter known group
              ensure (M.size scope == M.size known + length group) reason
              (templates, solved) <- foldM (constrain scope) ([], first) group
              -- Only the term supply crosses components. The original type slot
              -- supply reserves all member roots without inheriting substitutions.
              let GroundState _ _ _ supply = solved
              groundStrictAdmission solved
              (next, nextSchemes, checked) <- foldM (seal solved) (known, schemes, ready) templates
              Right (next, nextSchemes, checked, GroundState start IM.empty IM.empty supply)
        case group of
          [GroundMember i n _ _ _ rhs] ->
            if isSelfRecursive i rhs
              then mutual
              else do
                let context = groundModuleContextWith GroundExactGeneralizeLets datatypes known rhs
                (template, ty, solved) <- groundInferIn context known M.empty first rhs
                let GroundState _ _ _ supply = solved
                groundStrictAdmission solved
                case groundClosed solved ty of
                  Right scheme -> do
                    let peelTop node = case node of
                          GroundLambda _ _ _ body -> peelTop body
                          _ -> node
                    ensure (groundPlainUnsignedBody rhs) "ground specialization requires plain body"
                    groundDeclarationRep InferredDeclaration solved template (peelTop template)
                    monoTy <- groundType M.empty scheme
                    value <- groundSealRecursive solved template
                    let row = GroundMember i n scheme monoTy [] rhs
                        nextSchemes = (n, scheme) : schemes
                     in seq nextSchemes (Right (enter known row, nextSchemes, IM.insert i (row, value) ready, GroundState start IM.empty IM.empty supply))
                  Left _ -> do
                    (scheme, value) <- groundParameterSpineIn False datatypes schemes solved rhs ty template
                    binding <- case groundPrincipalImport n scheme of
                      Just found -> Right found
                      Nothing -> Left reason
                    let row = GroundMember i n scheme (GroundCon "()" []) [] rhs
                        nextKnown = M.insert compareInt i binding known
                        nextSchemes = (n, scheme) : schemes
                     in seq nextKnown (seq nextSchemes (Right (nextKnown, nextSchemes, IM.insert i (row, value) ready, GroundState start IM.empty IM.empty supply)))
          _ -> mutual
      result ready (inferred, row@(GroundMember i _ _ _ _ _)) =
        if inferred
          then case IM.lookup i ready of
            Just (v, _) -> Right v
            Nothing -> Left reason
          else Right row
  ensure (M.size globals == length bindings && M.size names == length bindings) reason
  (_, _, ready, final) <- foldM stage (globals, initialSchemes, IM.empty, state) components
  checked <- traverseEither (result ready) rows
  case final of { GroundState _ _ _ next -> Right (checked, (IM.map snd ready, next)) }

-- The unknown member may use its signed peers but receives no constraints
-- from the rest of the SCC. Reject local generalization and class evidence.
groundMixedForwarderRows datatypes declared count imported definitions reason = do
  let pending = filter groundUnsignedMember definitions
      signed = filter (\value -> not (groundUnsignedMember value)) definitions
  case pending of
    [(ordinal, (i, (name, InferRecursive, rhs)))] -> do
      ensure (not (null signed) && groundForwardingBody rhs) reason
      case M.lookup compareInt (V.toInt i) declared of
        Just (hint, Nothing, _) -> ensure (eqString name hint) reason
        _ -> Left reason
      checked <- groundSignedRecursiveRows datatypes declared count signed
      ensure
        ( all
            (\(GroundMember _ _ scheme _ prefix _) -> null prefix && monomorphicTarget scheme)
            checked
        )
        reason
      let principalImports =
            mapMaybe
              ( \(slot, binder, scheme) ->
                  if groundPrincipalScheme scheme
                    then Just (slot, binder, prepareGroundImport binder scheme)
                    else Nothing
              )
              imported
          bindings = append principalImports (map groundRecursiveMemberBinding checked)
          globals = groundRecursiveSlots bindings
          names = groundRecursiveNames bindings
      ensure (M.size globals == length bindings && M.size names == length bindings) reason
      (_, wanted, solved) <-
        groundInferIn
          (GroundContext GroundSingleUseLets datatypes [])
          globals
          M.empty
          (GroundState 0 IM.empty IM.empty (advanceIdentity count (length definitions)))
          rhs
      scheme <- groundClosed solved wanted
      ty <- groundType M.empty scheme
      let member = GroundMember (V.toInt i) (XName (advanceIdentity count ordinal) name) scheme ty [] rhs
          pair = splitAt ordinal checked
      Right (append (fst pair) (member : snd pair))
    _ -> Left reason

groundUnsignedMember declaration = case declaration of
  (_, (_, (_, InferRecursive, _))) -> True
  _ -> False

-- Rank-one inputs provide only equations here. Dependent bounds or a
-- result quantifier can choose a more specific instance and stay on the
-- general path when an unannotated member references them.
-- Higher-kinded bottom parameters are unconstrained too. An application
-- in a monotype adds a structural equation, handled by groundUnifyApplication.
-- The target checker still verifies every inferred type argument's kind.
groundPrincipalScheme scheme =
  let prefix ty = case ty of
        XForall _ XBot body -> prefix body
        XForall _ (XBotKind _) body -> prefix body
        _ -> monotype ty
      monotype ty = case ty of
        XVar _ -> True
        XArrow from to -> monotype from && monotype to
        XCon _ fields -> all monotype fields
        XApply f a -> monotype f && monotype a
        _ -> False
   in prefix scheme

groundForwardingBody expression = case expression of
  SLocalLambda _ Nothing body -> groundForwardingBody body
  SLocalUse _ -> True
  SDeclScope [_] (SLam _ Nothing body) -> groundForwardingBody body
  SLam _ Nothing body -> groundForwardingBody body
  SApp f a -> groundForwardingBody f && groundForwardingBody a
  SCallSite _ _ body -> groundForwardingBody body
  SSourceDefinition body -> groundForwardingBody body
  SVar _ -> True
  SGlobal _ _ -> True
  SConstructor _ -> True
  _ -> False

groundMember datatypes declared count (ordinal, (i, (name, mode, rhs))) = case (mode, M.lookup compareInt (V.toInt i) declared) of
  (CheckRecursive annotation, Just (hint, Just declaredType, _)) -> do
    ensure (eqString name hint && SourceEquality.eqSAnnotation declaredType annotation) "ground recursive signature mismatch"
    (expected, ty, prefix) <- groundDeclarationType datatypes annotation
    source <- groundDeclaredBody annotation rhs
    Right (GroundMember (V.toInt i) (XName (advanceIdentity count ordinal) name) expected ty prefix source)
  _ -> Left "ground recursive member requires a closed monotype"

-- Closed nonrecursive monotypes need no generalization. This deliberately
-- partial elaborator accepts only exact monomorphic uses and
-- still obtains the opaque fragment proof from the independent xMLF checker.
-- Unsupported syntax/types and all failed checks take the ordinary path.
monomorphicType :: SType -> Either String XType
monomorphicType ty = case ty of
  SArrow a b -> do x <- monomorphicType a; y <- monomorphicType b; Right (XArrow x y)
  SCon n args -> mapEither (XCon n) (traverseEither monomorphicType args)
  STypeApp f a -> do x <- monomorphicType f; y <- monomorphicType a; Right (T.apply x y)
  _ -> Left "not a closed monotype"

monomorphicAnnotation (SAnnotation variables ty) = do
  ensure (null variables) "existential monomorphic annotation"
  monomorphicType ty

monomorphicTarget ty = case ty of
  XArrow a b -> monomorphicTarget a && monomorphicTarget b
  XCon _ args -> all monomorphicTarget args
  XApply f a -> monomorphicTarget f && monomorphicTarget a
  _ -> False

monomorphicIndexed = monomorphicIndexedIn Nothing

monomorphicIndexedIn known parameters members lowered = case (members, lowered) of
  ([(identity, (name, annotation, _))], (SProgram declarations expression, _)) -> do
    ensure
      (all (\(_, _, ty) -> monomorphicTarget ty) parameters)
      "polymorphic import requires ordinary adaptation"
    let entries = zip parameters (range 0 (length parameters - 1))
        pair = \(_, hint, ty) serial -> (XName serial hint, ty)
        globals =
          M.fromList
            compareInt
            ( map
                ( \(row@(i, _, _), serial) ->
                    (V.toInt i, pair row serial)
                )
                entries
            )
        names =
          M.fromList
            compareString
            ( map
                ( \(row@(_, n, _), serial) ->
                    (n, pair row serial)
                )
                entries
            )
        ps = map (\(row, serial) -> pair row serial) entries
        core =
          if null parameters
            then expression
            else case expression of
              SDeclScope _ (SLetRec _ body) -> body
              _ -> expression
    rhs <- case core of
      SDeclScope [i] (SLet n value (SConstructor "()")) -> do
        ensure (V.toInt i == V.toInt identity && eqString n name) "monomorphic group identity"
        Right value
      _ -> Left "not a single nonrecursive binding"
    expected <- case annotation of
      Just written -> monomorphicAnnotation written
      Nothing ->
        mapEither
          fst
          ( monoSynthesize
              (M.map (\binding -> MonoType (snd binding)) globals)
              M.empty
              (MonoState 0 M.empty)
              rhs
          )
    result <- monomorphicCheck globals M.empty (length parameters + 1) expected rhs
    env <- Open.environmentUsing known declarations
    fragment <-
      Open.check
        env
        ps
        (XLet (XName (length parameters) name) (fst result) (XConstructor "()" []))
    ensure
      ( case Open.bindings fragment of
          [(actual, ty)] -> eqString (X.nameHint actual) name && T.alphaEq expected ty
          _ -> False
      )
      "monomorphic fragment export mismatch"
    Right fragment
  _ -> Left "not a single nonrecursive monotype"

-- A small synthesis pass discovers only fully determined monotypes. Holes
-- are lambda parameters, filled solely by a known closed argument type.
-- There is no defaulting, polymorphic instantiation or local generalization;
-- an unconstrained parameter or unknown callee falls back to the solver.
-- The resulting type is only a proposal for the ordinary monotype checker
-- above; no temporary hole can enter an xMLF term or checked fragment.
data MonoBinding = MonoType XType | MonoParameter Int

data MonoState = MonoState Int (Map Int XType)

monoResolve :: MonoState -> Maybe MonoBinding -> Either String XType
monoResolve state binding = case binding of
  Nothing -> Left "unknown monomorphic variable"
  Just (MonoType ty) -> Right ty
  Just (MonoParameter i) -> case state of
    MonoState _ known ->
      case M.lookup compareInt i known of
        Nothing -> Left "monomorphic parameter is not determined"
        Just ty -> Right ty

monoDemand :: MonoState -> XType -> Maybe MonoBinding -> Either String MonoState
monoDemand state expected binding = case (state, binding) of
  (MonoState next known, Just (MonoParameter i)) -> case M.lookup compareInt i known of
    Nothing -> do
      ensure (monomorphicTarget expected) "monomorphic demand is not closed"
      Right (MonoState next (M.insert compareInt i expected known))
    Just ty -> do ensure (T.alphaEq ty expected) "conflicting monomorphic parameter uses"; Right state
  _ -> do ty <- monoResolve state binding; ensure (T.alphaEq ty expected) "monomorphic use mismatch"; Right state

monoSynthesize ::
  Map Int MonoBinding ->
  Map String MonoBinding ->
  MonoState ->
  SExpr ->
  Either String (XType, MonoState)
monoSynthesize = monoSynthesizeReading IM.empty

monoSynthesizeReading ::
  IntMap MonoBinding ->
  Map Int MonoBinding ->
  Map String MonoBinding ->
  MonoState ->
  SExpr ->
  Either String (XType, MonoState)
monoSynthesizeReading locals globals names state expression = case expression of
  SLocalLambda (Binder i name) annotation body -> monoLambdaReading locals globals names state (Just i) Nothing name annotation body
  SDeclScope [identity] (SLam name annotation body) -> monoLambdaReading locals globals names state Nothing (Just identity) name annotation body
  SLam name annotation body -> monoLambdaReading locals globals names state Nothing Nothing name annotation body
  SLocalUse (Binder i _) -> mapEither (\ty -> (ty, state)) (monoResolve state (IM.lookup (V.toInt i) locals))
  SVar name -> mapEither (\ty -> (ty, state)) (monoResolve state (M.lookup compareString name names))
  SGlobal identity _ -> mapEither (\ty -> (ty, state)) (monoResolve state (M.lookup compareInt (V.toInt identity) globals))
  SApp function argument -> do
    (functionType, next) <- monoSynthesizeReading locals globals names state function
    case functionType of
      XArrow domain result -> mapEither (result,) (monoCheckReading locals globals names next domain argument)
      _ -> Left "monomorphic application requires known arrow"
  SSignature body annotation -> monoAnnotatedReading locals globals names state body annotation
  SAnn body annotation -> monoAnnotatedReading locals globals names state body annotation
  SChecked ty body -> monoAnnotatedReading locals globals names state body (SAnnotation [] ty)
  -- The existing exact inference cases cover literals and monomorphic
  -- primitives. Empty environments cannot synthesize any additional binding.
  _ -> mapEither (\(_, ty, _) -> (ty, state)) (monomorphicInferReading IM.empty M.empty M.empty 0 expression)

monoCheckReading ::
  IntMap MonoBinding ->
  Map Int MonoBinding ->
  Map String MonoBinding ->
  MonoState ->
  XType ->
  SExpr ->
  Either String MonoState
monoCheckReading locals globals names state expected expression = case expression of
  SLocalUse (Binder i _) -> monoDemand state expected (IM.lookup (V.toInt i) locals)
  SVar name -> monoDemand state expected (M.lookup compareString name names)
  SGlobal identity _ -> monoDemand state expected (M.lookup compareInt (V.toInt identity) globals)
  _ -> do
    (actual, next) <- monoSynthesizeReading locals globals names state expression
    ensure (T.alphaEq actual expected) "monomorphic argument mismatch"
    Right next

monoAnnotatedReading ::
  IntMap MonoBinding ->
  Map Int MonoBinding ->
  Map String MonoBinding ->
  MonoState ->
  SExpr ->
  SAnnotation ->
  Either String (XType, MonoState)
monoAnnotatedReading locals globals names state body annotation = do
  expected <- monomorphicAnnotation annotation
  next <- monoCheckReading locals globals names state expected body
  Right (expected, next)

monoLambdaReading ::
  IntMap MonoBinding ->
  Map Int MonoBinding ->
  Map String MonoBinding ->
  MonoState ->
  Maybe (V.Index LocalBinder) ->
  Maybe (V.Index Declaration) ->
  String ->
  Maybe SAnnotation ->
  SExpr ->
  Either String (XType, MonoState)
monoLambdaReading locals globals names state local identity name annotation body = case state of
  MonoState serial known -> do
    binding <- case annotation of
      Just written -> mapEither MonoType (monomorphicAnnotation written)
      Nothing -> Right (MonoParameter serial)
    scope <- case identity of
      Nothing -> Right globals
      Just i -> do
        ensure (not (M.member compareInt (V.toInt i) globals)) "monomorphic parameter identity already bound"
        Right (M.insert compareInt (V.toInt i) binding globals)
    let bound = case local of Nothing -> locals; Just i -> IM.insert (V.toInt i) binding locals
        lexical = case (local, identity) of (Nothing, Nothing) -> M.insert compareString name binding names; _ -> names
    (result, next) <-
      monoSynthesizeReading
        bound
        scope
        lexical
        (MonoState (advanceIdentity serial 1) known)
        body
    argument <- monoResolve next (Just binding)
    Right (XArrow argument result, next)

monomorphicCheck ::
  Map Int (XName, XType) ->
  Map String (XName, XType) ->
  Int ->
  XType ->
  SExpr ->
  Either String (XTerm, Int)
monomorphicCheck globals names serial expected expression =
  monomorphicCheckReading IM.empty globals names serial expected expression

monomorphicCheckReading ::
  IntMap (XName, XType) ->
  Map Int (XName, XType) ->
  Map String (XName, XType) ->
  Int ->
  XType ->
  SExpr ->
  Either String (XTerm, Int)
monomorphicCheckReading locals globals names serial expected expression = case expression of
  SLocalLambda (Binder i name) annotation body ->
    monomorphicLambdaReading locals globals names serial expected (Just i) Nothing name annotation body
  SDeclScope [identity] (SLam name annotation body) ->
    monomorphicLambdaReading locals globals names serial expected Nothing (Just identity) name annotation body
  SLam name annotation body ->
    monomorphicLambdaReading locals globals names serial expected Nothing Nothing name annotation body
  SSignature body annotation -> monomorphicAnnotatedReading locals globals names serial expected body annotation
  SAnn body annotation -> monomorphicAnnotatedReading locals globals names serial expected body annotation
  SChecked ty body -> monomorphicAnnotatedReading locals globals names serial expected body (SAnnotation [] ty)
  SLocalLet (Binder i name) rhs body -> do
    (value, ty, next) <- monomorphicInferReading locals globals names serial rhs
    let binder = XName next name
    result <-
      monomorphicCheckReading
        (IM.insert (V.toInt i) (binder, ty) locals)
        globals
        names
        (advanceIdentity next 1)
        expected
        body
    Right (XLet binder value (fst result), snd result)
  SLet name rhs body -> do
    (value, ty, next) <- monomorphicInferReading locals globals names serial rhs
    let binder = XName next name
    result <-
      monomorphicCheckReading
        locals
        globals
        (M.insert compareString name (binder, ty) names)
        (advanceIdentity next 1)
        expected
        body
    Right (XLet binder value (fst result), snd result)
  _ -> do
    (term, actual, next) <- monomorphicInferReading locals globals names serial expression
    ensure (T.alphaEq actual expected) "monomorphic type mismatch"
    Right (term, next)

monomorphicAnnotatedReading ::
  IntMap (XName, XType) ->
  Map Int (XName, XType) ->
  Map String (XName, XType) ->
  Int ->
  XType ->
  SExpr ->
  SAnnotation ->
  Either String (XTerm, Int)
monomorphicAnnotatedReading locals globals names serial expected body annotation = do
  actual <- monomorphicAnnotation annotation
  ensure (T.alphaEq actual expected) "monomorphic annotation mismatch"
  monomorphicCheckReading locals globals names serial expected body

monomorphicLambdaReading ::
  IntMap (XName, XType) ->
  Map Int (XName, XType) ->
  Map String (XName, XType) ->
  Int ->
  XType ->
  Maybe (V.Index LocalBinder) ->
  Maybe (V.Index Declaration) ->
  String ->
  Maybe SAnnotation ->
  SExpr ->
  Either String (XTerm, Int)
monomorphicLambdaReading locals globals names serial expected local identity name annotation body = case expected of
  XArrow argument result -> do
    _ <- case identity of
      Nothing -> Right ()
      Just i ->
        ensure (not (M.member compareInt (V.toInt i) globals)) "monomorphic declaration identity already bound"
    _ <- case annotation of
      Nothing -> Right ()
      Just written -> do
        actual <- monomorphicAnnotation written
        ensure (T.alphaEq actual argument) "monomorphic lambda annotation mismatch"
    let binder = XName serial name
        binding = (binder, argument)
        scope = case identity of Nothing -> globals; Just i -> M.insert compareInt (V.toInt i) binding globals
        bound = case local of Nothing -> locals; Just i -> IM.insert (V.toInt i) binding locals
        lexical = case (local, identity) of (Nothing, Nothing) -> M.insert compareString name binding names; _ -> names
    compiled <-
      monomorphicCheckReading
        bound
        scope
        lexical
        (advanceIdentity serial 1)
        result
        body
    Right (XAbs binder argument (fst compiled), snd compiled)
  _ -> Left "monomorphic lambda requires an arrow"

monomorphicUse serial binding = case binding of
  Nothing -> Left "unknown monomorphic variable"
  Just (name, ty) -> do
    ensure (monomorphicTarget ty) "polymorphic variable requires instantiation"
    Right (XVarTerm name, ty, serial)

monomorphicInferReading ::
  IntMap (XName, XType) ->
  Map Int (XName, XType) ->
  Map String (XName, XType) ->
  Int ->
  SExpr ->
  Either String (XTerm, XType, Int)
monomorphicInferReading locals globals names serial expression = case expression of
  SLocalUse (Binder i _) -> monomorphicUse serial (IM.lookup (V.toInt i) locals)
  SVar name -> monomorphicUse serial (M.lookup compareString name names)
  SGlobal identity _ -> monomorphicUse serial (M.lookup compareInt (V.toInt identity) globals)
  SIntLit value -> Right (XIntTerm value, XCon "Int" [], serial)
  SDoubleLit value -> Right (XDoubleTerm value, XCon "Double" [], serial)
  SBoolLit value -> Right (XBoolTerm value, XCon "Bool" [], serial)
  SStringLit value -> Right (XStringTerm value, XCon "String" [], serial)
  SPrimitive primitive -> case Primitive.primitiveSignature primitive of
    ([], signature) -> do
      ty <- T.instantiateField M.empty signature
      ensure (monomorphicTarget ty) "polymorphic primitive"
      Right (XPrimitive primitive [], ty, serial)
    _ -> Left "polymorphic primitive requires instantiation"
  SApp function argument -> do
    (compiled, ty, next) <- monomorphicInferReading locals globals names serial function
    case ty of
      XArrow domain result -> do
        value <- monomorphicCheckReading locals globals names next domain argument
        Right (XApp compiled (fst value), result, snd value)
      _ -> Left "monomorphic application requires an arrow"
  SSignature body annotation -> monomorphicInferAnnotatedReading locals globals names serial body annotation
  SAnn body annotation -> monomorphicInferAnnotatedReading locals globals names serial body annotation
  SChecked ty body -> monomorphicInferAnnotatedReading locals globals names serial body (SAnnotation [] ty)
  _ -> Left "expression requires ordinary inference"

monomorphicInferAnnotatedReading ::
  IntMap (XName, XType) ->
  Map Int (XName, XType) ->
  Map String (XName, XType) ->
  Int ->
  SExpr ->
  SAnnotation ->
  Either String (XTerm, XType, Int)
monomorphicInferAnnotatedReading locals globals names serial body annotation = do
  ty <- monomorphicAnnotation annotation
  result <- monomorphicCheckReading locals globals names serial ty body
  Right (fst result, ty, snd result)

-- Factor nested rank-one applications when each inner call duplicates its
-- argument type and each outer call projects that type back. Every call
-- remains in order. Local polymorphic helpers check each pair at a fresh
-- type, so its proof can be shared across larger enclosing argument types.
factorUnaryMember parameters original@(owner, (name, annotation, rhs)) =
  let strip term = case term of
        SCallSite _ _ body -> strip body
        SSourceDefinition body -> strip body
        _ -> term
      global term = case strip term of
        SGlobal slot _ -> Just (V.toInt slot)
        _ -> Nothing
      collect term calls = case term of
        SApp f a -> case global f of
          Just i -> collect a ((i, f) : calls)
          Nothing -> Nothing
        leaf -> Just (calls, leaf)
      scheme slot =
        mapOptional
          (\(_, _, ty) -> ty)
          (find (\(i, _, _) -> V.toInt i == slot) parameters)
      argument v ty = case ty of XVar w -> T.equalTyVar v w; _ -> False
      accepts tag width vars ty = case ty of
        XForall v XBot body -> accepts tag width (v : vars) body
        XArrow (XCon other fields) (XVar result) ->
          eqString tag other
            && length fields
            == width
            && length vars
            == width
            && S.size (S.fromList T.compareTyVar vars)
            == width
            && and (zipWith argument (reverse vars) fields)
            && elem T.equalTyVar result vars
        _ -> False
      paired inner outer = case (scheme inner, scheme outer) of
        (Just (XForall v XBot (XArrow (XVar arg) (XCon tag fields))), Just consume) ->
          T.equalTyVar arg v
            && length fields
            >= 2
            && all (argument v) fields
            && accepts tag (length fields) [] consume
        _ -> False
      build source calls leaf =
        let half = length calls / 2
            parts = splitAt half calls
            inner = fst parts
            outer = snd parts
            -- All operators here are resolved globals. Pick a spelling distinct
            -- from the source argument for the innermost generated reference.
            local = case strip leaf of SVar n -> n; SLocalUse b -> binderSpelling b; _ -> source
            prefix = local ++ "$unary"
            parameter = prefix ++ "Arg"
            helper i = prefix ++ showInt i
            -- Ten nested binary applications already contain 1,024 type leaves.
            -- Balance the sections and keep the last one inline; each local scheme
            -- then bounds type growth without producing a lambda per source call.
            sections = (half + 9) / 10
            width = (half + sections - 1) / sections
            go i previous rows =
              let block = splitAt width rows
                  applySection base =
                    let input = foldr (\row arg -> SApp (snd (fst row)) arg) base (fst block)
                        middle = case previous of Just ref -> SApp ref input; Nothing -> input
                     in foldlStrict (\arg row -> SApp (snd (snd row)) arg) middle (fst block)
               in case snd block of
                    [] -> applySection leaf
                    rest ->
                      let next = helper i
                       in SLet
                            next
                            (SLam parameter Nothing (applySection (SVar parameter)))
                            (go (i + 1) (Just (SVar next)) rest)
         in case (inner, outer) of
              (f : _, g : _) ->
                if half
                  > 10
                  && length outer
                  == half
                  && all (\row -> fst row == fst f) inner
                  && all (\row -> fst row == fst g) outer
                  && paired (fst f) (fst g)
                  then Just (go 0 Nothing (zip (reverse inner) outer))
                  else Nothing
              _ -> Nothing
      lambda localSlot slot hint body = do
        (calls, leaf) <- collect body []
        let bound = case (localSlot, strip leaf) of
              (Just j, SLocalUse (Binder i _)) -> V.toInt i == V.toInt j
              (Nothing, SVar n) -> eqString n hint
              (Nothing, SGlobal i _) -> case slot of Just j -> V.toInt i == V.toInt j; Nothing -> False
              _ -> False
        if bound then build hint calls leaf else Nothing
      visit term = case term of
        SSourceDefinition body -> mapOptional SSourceDefinition (visit body)
        SCallSite label span body -> mapOptional (SCallSite label span) (visit body)
        SLocalLambda binder@(Binder i hint) Nothing body ->
          mapOptional (SLocalLambda binder Nothing) (lambda (Just i) Nothing hint body)
        SDeclScope [slot] (SLam hint Nothing body) ->
          mapOptional (\next -> SDeclScope [slot] (SLam hint Nothing next)) (lambda Nothing (Just slot) hint body)
        SLam hint Nothing body -> mapOptional (SLam hint Nothing) (lambda Nothing Nothing hint body)
        _ -> Nothing
   in case visit rhs of
        Just body -> (owner, (name, annotation, body))
        Nothing -> original

prepareIndexedGroup = prepareIndexedGroupWith Surface.bindIndexedMembers

prepareIndexedGroupWith = prepareIndexedGroupIn Nothing

prepareIndexedGroupIn = prepareIndexedGroupInWithNewtypes S.empty

prepareIndexedGroupInWithNewtypes newtypes known bindMembers parameters datatypes members =
  mapEither (\(types, lowered, _) -> (types, lowered)) (prepareIndexedPlan newtypes known bindMembers parameters datatypes members)

-- selectedContractIdsWith already emits the final winners in spelling order.
-- Other callers can still supply unordered or conflicting declarations.
prepareIndexedPlan newtypes known bindMembers parameters datatypes members = do
  ensure (not (null members)) "cannot infer an empty declaration group"
  -- Check the current type before inspecting its name or the tail.
  -- On disorder, resume the ordinary merge at the first offending row.
  let scanExternal acc rows = case rows of
        [] -> Right (True, M.fromDistinctAscList (reverse acc))
        (_, n, ty) : rest ->
          if not (S.null (T.freeVars ty))
            then Left ("inference dependency has an open type: " ++ n)
            else case acc of
              [] -> scanExternal [(n, ty)] rest
              (lastName, _) : _ ->
                if compareString lastName n < 0
                  then scanExternal ((n, ty) : acc) rest
                  else do
                    let initial = M.fromDistinctAscList (reverse acc)
                    bindings <- foldM mergeExternal initial (map (\(_, key, t) -> (key, t)) rows)
                    Right (False, bindings)
  (ascending, externalTypes) <- scanExternal [] parameters
  let parameterIds = M.fromList compareString (map (\(i, n, _) -> (n, i)) parameters)
  if ascending
    then Right ()
    else ensure (length parameters == M.size parameterIds) "duplicate inference parameter"
  let externalIds = map (\(i, _, _) -> V.toInt i) parameters
  ensure (length externalIds == IS.size (IS.fromList externalIds)) "duplicate inference parameter slot"
  ensure
    (not (any (\(i, _) -> elem eqInt (V.toInt i) externalIds) members))
    "inference group also imports its own binding"
  body <- bindMembers (map (factorUnaryMember parameters) members) (SConstructor "()")
  dataEnv <- case known of
    Nothing -> Data.validateDeclarations datatypes
    Just _ -> mapEither Open.dataEnvironment (Open.environmentUsing known datatypes)
  surface <- Surface.lowerSurfaceInWithNewtypes newtypes dataEnv (SClassProgram datatypes [] [] body)
  let lower imports = Classes.lowerSeparateClassesInEnv dataEnv (\_ -> Right surface) M.empty imports [] surface
      ordinary = do
        lowered <- lower (M.map (Separate.sourceSchemeIn M.empty False) externalTypes)
        let attached = case lowered of
              (SProgram ds (SLetRec defs rest), registry) ->
                if M.null externalTypes
                  then lowered
                  else (SProgram ds (SDeclScope (map (\(n, _, _) -> M.get compareString n parameterIds) defs) (SLetRec defs rest)), registry)
              _ -> lowered
        Right (externalTypes, attached, Nothing)
  -- sourceSchemeIn with qualification disabled cannot emit SQualified.
  -- With empty conventions managedImports is therefore always false. On
  -- the plain branch no external is consulted before prefix construction.
  case surface of
    SClassProgram _ [] [] core ->
      if not ascending || null parameters || Classes.needsClassTranslation core
        then ordinary
        else do
          (program, names) <- lower M.empty
          case program of
            SProgram ds inner ->
              let defer (_, n, ty) = Imported.placeholder n ty
                  wrapper = SDeclScope (map (\(i, _, _) -> i) parameters) (SLetRec (map defer parameters) inner)
               in Right (externalTypes, (SProgram ds wrapper, names), Just (ds, inner))
            _ -> ordinary
    _ -> ordinary

compileGroupBody = compileGroupBodyWith Compiler.finishCompilation

compileGroupBodyWith finish externalTypes lowered = do
  compiled <- mapLeft Compiler.prettyError (finish lowered)
  let coreAndData =
        case Compiler.compiledTerm compiled of
          XWithData ds term -> (ds, term)
          term -> ([], term)
  (parameters, body) <- detachGroupParameters externalTypes (snd coreAndData)
  Right (fst coreAndData, parameters, body)

detachGroupParameters externalTypes core =
  if M.null externalTypes
    then Right ([], core)
    else
      let under wrap inner = mapEither (\(ps, body) -> (ps, wrap body)) (detachGroupParameters externalTypes inner)
       in case core of
            XTypeAbs v bound body -> under (XTypeAbs v bound) body
            XTypeApp body proof -> under (\term -> XTypeApp term proof) body
            XLetRec bindings rest ->
              do
                ensure
                  ( eqList
                      eqString
                      (map (\(n, _, _) -> X.nameHint n) bindings)
                      (M.keys externalTypes)
                  )
                  "inference parameter order mismatch"
                traverseEither
                  ( \(n, ty, _) ->
                      ensure
                        ( case M.lookup compareString (X.nameHint n) externalTypes of
                            Nothing -> False
                            Just expected -> T.alphaEq ty expected
                        )
                        ("dependency scheme changed during inference: " ++ X.nameHint n)
                  )
                  bindings
                Right (map (\(n, ty, _) -> (n, ty)) bindings, rest)
            _ -> Left "inference did not retain external parameters"

finishOpenGroup = finishOpenGroupWith Compiler.finishCompilation

finishOpenGroupWith finish externalTypes members lowered = do
  compiled <- compileGroupBodyWith finish externalTypes lowered
  checkGroupBody members compiled

checkGroupBody = checkGroupBodyIn Nothing

checkGroupBodyIn known members (declarations, parameters, implementation) = do
  env <- Open.environmentUsing known declarations
  checked <- Open.check env parameters implementation
  ensure
    ( eqList
        eqString
        (sortBy compareString (map (\(n, _) -> X.nameHint n) (Open.bindings checked)))
        (sortBy compareString (map (\(n, _, _) -> n) members))
    )
    "inference fragment changed declaration ownership"
  Right checked

-- The scan sees the lowered members before any speculative route can
-- discard a branch. Declaration slots, local slots and names are distinct.
data ClassQueryScope = ClassQueryScope !(Map String (Maybe XType)) !(IntMap (Maybe XType)) !IntSet [String]

summarizeGroupClassQueries ::
  forall b.
  FunDepEnv ->
  [(V.Index Declaration, String, XType)] ->
  [(V.Index b, (String, Maybe SAnnotation, SExpr))] ->
  Evidence.ClassQuerySummary
summarizeGroupClassQueries deps parameters members =
  let active = case deps of NoFunDeps -> False; FunDepEnv _ table rows -> not (M.null table) || not (null rows)
      declTypes = foldlStrict (\m (i, _, ty) -> IM.insertWith (\_ _ -> XBot) (V.toInt i) ty m) IM.empty parameters
      written annotation = case annotation of Just (SAnnotation [] ty) -> Just ty; _ -> Nothing
      annotated rhs = case rhs of
        SAnn _ ann -> written (Just ann)
        SSignature _ ann -> written (Just ann)
        SChecked ty _ -> Just ty
        _ -> Nothing
      concrete root =
        let check pending = case pending of
              [] -> True
              SCon _ args : rest -> check (foldlStrict (\xs x -> x : xs) rest args)
              SArrow a b : rest -> check (a : b : rest)
              _ -> False
         in check [root]
      dictionary ty = case ty of
        Just t@(SCon name _) -> if concrete t then Just (XCon name []) else Nothing
        _ -> Nothing
      bind (ClassQueryScope names slots hidden givens) ref ty = case ref of
        LexicalRef n ->
          let value = if M.member compareString n names || elem eqString n givens then Nothing else dictionary ty
           in ClassQueryScope (M.insert compareString n value names) slots hidden givens
        LocalRef (Binder i _) ->
          ClassQueryScope names (IM.insertWith (\_ _ -> Nothing) (V.toInt i) (dictionary ty) slots) hidden givens
        DeclRef i _ ->
          let key = V.toInt i
           in ClassQueryScope names slots (if IM.member key declTypes then IS.insert key hidden else hidden) givens
      patternScope env pat =
        let shadow scope binder = case binder of
              Left n -> bind scope (LexicalRef n) Nothing
              Right b -> bind scope (LocalRef b) Nothing
         in foldlStrict shadow env (Surface.patternBindersInOrder pat)
      row (ClassQueryScope names slots hidden _) (role, ref) =
        let resolved = case ref of
              LexicalRef n -> M.findWithDefault compareString Nothing n names
              LocalRef (Binder i _) -> fromMaybe Nothing (IM.lookup (V.toInt i) slots)
              DeclRef i _ -> if IS.member (V.toInt i) hidden then Nothing else IM.lookup (V.toInt i) declTypes
         in maybe (Left ()) (\ty -> Right (role, XName 0 (termRefName ref), ty)) resolved
      -- Only declaration environments can outlive a lexical frame.
      indexFor env@(ClassQueryScope _ _ hidden _) cache owner refs =
        let build save = mapEither (\rows -> let index = Evidence.buildClassReachIndex rows in (index, save index)) (traverseEither (row env) refs)
            fresh = build (\_ -> cache)
         in case owner of
              Nothing -> fresh
              Just current ->
                let scope = CandidateEnvironment current refs
                 in case Dependency.lookupScopeOwner current cache of
                      Just (prior, index) ->
                        if not (SourceEquality.eqCandidateEnvironment prior scope)
                          then Left ()
                          else if IS.null hidden then Right (index, cache) else fresh
                      Nothing ->
                        if IS.null hidden && validModuleEvidence scope
                          then build (\index -> Dependency.insertScopeOwner current (scope, index) cache)
                          else fresh
      prefix env expected ref annotation =
        let enter domain result =
              let inner = bind env ref (case annotation of Nothing -> domain; Just _ -> written annotation)
               in seq inner (inner, result)
         in case expected of
              Just (SArrow a b) -> enter (Just a) (Just b)
              _ -> enter Nothing Nothing
      walk acc cache pending = case pending of
        [] -> acc
        (env@(ClassQueryScope names slots hidden givens), expected, expr) : rest ->
          let more = walk acc cache
              push stack x = (env, Nothing, x) : stack
              one x = more (push rest x)
              keep x = more ((env, expected, x) : rest)
              typed ty x = more ((env, ty, x) : rest)
              lambda ref ann x = case prefix env expected ref ann of
                (inner, ty) -> more ((inner, ty, x) : rest)
              binding ref rhs body = more (push ((bind env ref (annotated rhs), expected, body) : rest) rhs)
              recursive rows body =
                let ann mode = written (recursiveAnnotation mode)
                    inner = foldlStrict (\s (ref, mode, _) -> bind s ref (ann mode)) env rows
                 in more (foldlStrict (\xs (_, mode, x) -> (inner, ann mode, x) : xs) ((inner, expected, body) : rest) rows)
              wanted cls owner refs =
                let add next summary = let total = Evidence.mergeClassQueries acc summary in seq total (seq next (walk total next rest))
                    local n = row env (GivenEvidence, LexicalRef n)
                 in case indexFor env cache owner refs of
                      Left _ -> add cache Evidence.wildcardClassQueries
                      Right (index, next) -> case traverseEither local givens of
                        Left _ -> add next Evidence.wildcardClassQueries
                        Right extras -> add next (Evidence.queryClassNameSummary index extras cls)
           in case expr of
                SWantedScope cls (CandidateEnvironment owner refs) -> wanted cls (Just owner) refs
                SWantedRefs cls refs -> wanted cls Nothing refs
                SWanted cls rows -> wanted cls Nothing (map (\(role, n) -> (role, LexicalRef n)) rows)
                SGivenScope ns x -> more ((ClassQueryScope names slots hidden ns, expected, x) : rest)
                SBindDictionaries ns x -> case foldlStrict (\(s, ty) n -> prefix s ty (LexicalRef n) Nothing) (env, expected) ns of
                  (inner, ty) -> more ((inner, ty, x) : rest)
                SLam n ann x -> lambda (LexicalRef n) ann x
                SLocalLambda b ann x -> lambda (LocalRef b) ann x
                SDeclScope ids x -> more ((foldlStrict (\s i -> bind s (DeclRef i "") Nothing) env ids, expected, x) : rest)
                SChecked ty x -> typed (Just ty) x
                SAnn x ann -> typed (written (Just ann)) x
                SSignature x ann -> typed (written (Just ann)) x
                SLet n a b -> binding (LexicalRef n) a b
                SLocalLet n a b -> binding (LocalRef n) a b
                SLetRec rows x -> recursive (map (\(n, mode, rhs) -> (LexicalRef n, mode, rhs)) rows) x
                SLocalRec rows x -> recursive (map (\(n, mode, rhs) -> (LocalRef n, mode, rhs)) rows) x
                SApp a b -> more (push (push rest b) a)
                SCase x arms -> more (push (foldlStrict (\xs (SAlternative p y) -> (patternScope env p, Nothing, y) : xs) rest arms) x)
                SEquations rows -> more (foldlStrict (\xs (ps, x) -> (foldlStrict patternScope env ps, Nothing, x) : xs) rest rows)
                SDo [] x -> one x
                SDo (stmt : stmts) x ->
                  let body = SDo stmts x
                   in case stmt of
                        SDoThen rhs -> more (push (push rest body) rhs)
                        SDoBind p rhs -> more (push ((patternScope env p, Nothing, body) : rest) rhs)
                        SDoLet n ann rhs -> one (SLet n (maybe rhs (SAnn rhs) ann) body)
                        SDoLetRec rows -> one (SLetRec rows body)
                SSharedBind p a b c d -> more ((patternScope env p, Nothing, b) : push (push (push rest d) c) a)
                SGuard a b c -> more (push (push (push rest c) b) a)
                SInfixChain x xs -> more (push (foldlStrict push rest (map snd xs)) x)
                SLeftSection x _ -> one x
                SRightSection _ x -> one x
                SUnaryNeg x -> one x
                SRecordConstruct _ xs -> more (foldlStrict push rest (map snd xs))
                SRecordUpdate x xs -> more (push (foldlStrict push rest (map snd xs)) x)
                SFixityScope _ x -> keep x
                SSourceDefinition x -> keep x
                SCallSite _ _ x -> keep x
                SApplyDictionaries _ _ -> more rest
                SLocalUse _ -> more rest
                SGlobal _ _ -> more rest
                SVar _ -> more rest
                SConstructor _ -> more rest
                SIntLit _ -> more rest
                SDoubleLit _ -> more rest
                SBoolLit _ -> more rest
                SStringLit _ -> more rest
                SPrimitive _ -> more rest
                SGuardFail -> more rest
      initial = ClassQueryScope M.empty IM.empty IS.empty []
      member (_, (_, ann, rhs)) = (initial, written ann, rhs)
   in if active then Evidence.wildcardClassQueries else walk Evidence.emptyClassQueries emptyScopeOwnerTable (map member members)

compileFileGroupWithDepsObserving deps newtypes groundOnly env bindMembers name parameters datatypes members =
  mapEither
    (\fragment -> (fragment, summarizeGroupClassQueries deps parameters members))
    (compileFileGroupWithDeps deps newtypes groundOnly env bindMembers name parameters datatypes members)

compileLocalFileTrialWithDepsObserving deps newtypes env bindMembers name parameters datatypes members =
  mapEither
    (\fragment -> (fragment, summarizeGroupClassQueries deps parameters members))
    (compileLocalFileTrialWithDeps deps newtypes env bindMembers name parameters datatypes members)
