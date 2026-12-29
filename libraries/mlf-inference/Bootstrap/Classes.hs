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

module Bootstrap.Classes where

import qualified Bootstrap.ClassDemand as Q
import qualified Bootstrap.Data as D
import qualified Bootstrap.Dependency as Dependency
import qualified Bootstrap.Desugar as Desugar
import qualified Bootstrap.Evidence as Evidence
import Bootstrap.Fresh
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as I
import qualified Bootstrap.Kind as Kind
import qualified Bootstrap.Kinding as K
import qualified Bootstrap.Map as M
import qualified Bootstrap.ST as ST
import qualified Bootstrap.Set as S
import Bootstrap.Std
import qualified Bootstrap.Surface as Surface
import Bootstrap.Types
import qualified Bootstrap.X.Pretty as Pretty
import MLF.Primitive

data Info = Info SClassDecl String String [(String, String)] [String]

data InstanceHead = HVar String | HCon String [InstanceHead]

-- Managed implicit evidence is deliberately not a class or an instance.
callStackPredicate :: String
callStackPredicate = stackPredicateName

callStackEvidenceType :: SType
callStackEvidenceType = SCon "MLFStackEvidence" []

callStackScopeKey :: String
callStackScopeKey = "$managedCallStack"

quantifiedClassToken :: String
quantifiedClassToken = "$MLF.Quantified"

predicateClassTag :: SPredicate -> String
predicateClassTag pred = case pred of
  SPredicate c _ -> c
  SQuantifiedPredicate _ _ _ _ -> quantifiedClassToken

predicateHeadClass :: SPredicate -> String
predicateHeadClass pred = case pred of
  SPredicate c _ -> c
  SQuantifiedPredicate _ _ c _ -> c

isCallStackPredicate :: SPredicate -> Bool
isCallStackPredicate pred = case pred of
  SPredicate name _ -> eqString name callStackPredicate
  SQuantifiedPredicate _ ctx name _ ->
    eqString name callStackPredicate || any isCallStackPredicate ctx

data MethodPrefixFrame
  = MPForall Flag String SType
  | MPDicts [SType]

data CanonForallFrame
  = CFArrowLeft SType
  | CFArrowRight SType
  | CFAppLeft SType
  | CFAppRight SType
  | CFConArg String [SType] [SType]
  | CFForalls [(Flag, String, SType)]

isFlexibleBottom :: Flag -> SType -> Bool
isFlexibleBottom flag bound =
  case flag of
    Flexible ->
      case bound of
        SBottom -> True
        SBottomKind _ -> True
        _ -> False
    Rigid -> False

-- Order flexible bottom quantifiers within each maximal contiguous `SForall`
-- cluster to match `Constraint.embedType` + `Elaborate.localBoundOrder`
-- (left-to-right first-occurrence order in the cluster body). Any shadowed or
-- unused binders stay outside the live binders in their original order so raw
-- imported layouts and `methodEvidenceSegments` binder counts remain intact.
reorderForallCluster :: [(Flag, String, SType)] -> SType -> SType
reorderForallCluster binders body =
  let wrapRev bs inner =
        foldlStrict
          (\acc (flag, name, bound) -> SForall flag name bound acc)
          inner
          bs
   in case binders of
        [] -> body
        [(flag, name, bound)] -> SForall flag name bound body
        _ ->
          if all (\(flag, _, bound) -> isFlexibleBottom flag bound) binders
            then
              let collect i revIndexed innermost remaining =
                    case remaining of
                      [] -> (revIndexed, innermost)
                      b : rest ->
                        case b of
                          (_, name, _) ->
                            let nextI = i + 1
                                innermost1 = M.insert compareString name i innermost
                             in seq nextI (seq innermost1 (collect nextI ((i, b) : revIndexed) innermost1 rest))
               in case collect 0 [] M.empty binders of
                    (revIndexed, innermost) ->
                      let usedOrder = K.freeSTypeNamesInOrder body
                          liveIndices =
                            foldlStrict
                              ( \acc name ->
                                  case M.lookup compareString name innermost of
                                    Just idx -> I.insert idx acc
                                    Nothing -> acc
                              )
                              I.empty
                              usedOrder
                          revDead =
                            foldlStrict
                              (\acc (idx, b) -> if I.member idx liveIndices then acc else b : acc)
                              []
                              (reverse revIndexed)
                          byIndex = IM.fromList revIndexed
                          revLive =
                            foldlStrict
                              ( \acc name ->
                                  case M.lookup compareString name innermost of
                                    Just idx ->
                                      case IM.lookup idx byIndex of
                                        Just b -> b : acc
                                        Nothing -> acc
                                    Nothing -> acc
                              )
                              []
                              usedOrder
                       in wrapRev revDead (wrapRev revLive body)
            else wrapRev (reverse binders) body

canonicalizeForallClusters :: SType -> SType
canonicalizeForallClusters root =
  let peel revAcc ty =
        case ty of
          SForall flag name bound body ->
            peel ((flag, name, bound) : revAcc) body
          _ -> (reverse revAcc, ty)
      down frames ty =
        case ty of
          SForall _ _ _ _ ->
            case peel [] ty of
              (binders, body) -> down (CFForalls binders : frames) body
          SArrow a b -> down (CFArrowLeft b : frames) a
          STypeApp f a -> down (CFAppLeft a : frames) f
          SCon c args ->
            case args of
              [] -> up frames ty
              firstArg : moreArgs -> down (CFConArg c [] moreArgs : frames) firstArg
          _ -> up frames ty
      up frames val =
        case frames of
          [] -> val
          frame : rest ->
            case frame of
              CFArrowLeft b -> down (CFArrowRight val : rest) b
              CFArrowRight a ->
                let next = SArrow a val
                 in seq next (up rest next)
              CFAppLeft a -> down (CFAppRight val : rest) a
              CFAppRight f ->
                let next = STypeApp f val
                 in seq next (up rest next)
              CFConArg c revArgs remaining ->
                let revArgs1 = val : revArgs
                 in case remaining of
                      [] ->
                        let next = SCon c (reverse revArgs1)
                         in seq next (up rest next)
                      nextArg : moreArgs -> down (CFConArg c revArgs1 moreArgs : rest) nextArg
              CFForalls binders ->
                let next = reorderForallCluster binders val
                 in seq next (up rest next)
   in down [] root

methodEvidenceType :: SType -> Either String SType
methodEvidenceType = methodEvidenceTypeIn M.empty

-- Iterative translation of class method constraints (both managed
-- `HasCallStack` and prenex ordinary typeclass predicates) into
-- dictionary-arrow parameters inside the nominal dictionary field / selector.
methodEvidenceTypeIn :: Map String Info -> SType -> Either String SType
methodEvidenceTypeIn infos root =
  let checkBody frames ty =
        case K.findQualifiedIn ty of
          Nothing -> Right (canonicalizeForallClusters (rebuild frames ty))
          Just True -> Left "managed method constraints must occur outside the method body type"
          Just False -> Left "method constraints must occur outside the method body type"
      peel seenQual count frames ty =
        case ty of
          SForall flag name bound body ->
            peel seenQual count (MPForall flag name bound : frames) body
          SQualified predicates body ->
            case K.addMethodConstraintCount count predicates of
              Left err -> Left err
              Right count1 ->
                let managed = K.isManagedOnlyPreds predicates
                 in if K.methodGroupAllowed managed seenQual body
                      then do
                        K.validateMethodPredicates predicates
                        dictTypes <- traverseEither (dictionary infos) predicates
                        let more = MPDicts dictTypes : frames
                        if managed then peel True count1 more body else checkBody more body
                      else Left "class constraints must occur at the outside of a type scheme"
          _ -> checkBody frames ty
      rebuild frames body =
        foldlStrict
          ( \acc frame ->
              case frame of
                MPForall flag name bound -> SForall flag name bound acc
                MPDicts dictTypes -> foldlStrict (\rest d -> SArrow d rest) acc (reverse dictTypes)
          )
          body
          frames
   in peel False 0 [] root

data MethodEvidenceSegment
  = MethodEvidenceSegment [SPredicate] SType

-- Walk a validated method and its translation together. Each predicate
-- consumes exactly one evidence arrow. Only a forall after actual evidence
-- starts another check, including a final polymorphic result. Empty groups
-- leave both the pending binders and the current segment intact.
methodEvidenceSegments :: SType -> SType -> Either String [MethodEvidenceSegment]
methodEvidenceSegments source translated =
  let go done start revPreds ty cursor =
        case ty of
          SQualified preds body -> consume done start revPreds preds body cursor
          SForall _ _ _ body ->
            case cursor of
              SForall _ _ _ rest ->
                case revPreds of
                  [] -> go done start [] body rest
                  _ ->
                    let segment = MethodEvidenceSegment (reverse revPreds) start
                     in go (segment : done) cursor [] body rest
              _ -> Left "missing forall in translated method type"
          _ -> Right (reverse (MethodEvidenceSegment (reverse revPreds) start : done))
      consume done start revPreds preds body cursor =
        case preds of
          [] -> go done start revPreds body cursor
          p : more ->
            case cursor of
              SArrow _ rest -> consume done start (p : revPreds) more body rest
              _ -> Left "missing evidence arrow in translated method type"
   in go [] translated [] source translated

methodPredicates :: SType -> [SPredicate]
methodPredicates root =
  let go revAcc ty =
        case ty of
          SForall _ _ _ body -> go revAcc body
          SQualified predicates body ->
            let revAcc1 = foldlStrict (\rs p -> p : rs) revAcc predicates
             in seq revAcc1 (go revAcc1 body)
          _ -> reverse revAcc
   in go [] root

-- Preserve the existing class-free MLF path unless managed evidence is used.
managedType :: SType -> Bool
managedType root =
  let go work =
        case work of
          [] -> False
          ty : rest ->
            case ty of
              SQualified predicates body ->
                any isCallStackPredicate predicates || go (body : rest)
              SForall _ _ bound body -> go (bound : body : rest)
              SArrow a b -> go (a : b : rest)
              STypeApp a b -> go (a : b : rest)
              SCon _ args -> go (append args rest)
              _ -> go rest
   in go [root]

-- An explicit top-level signature without managed call-stack evidence fixes
-- the exported calling convention: callers cannot observe the body's call
-- sites, even while the body itself keeps protection for inner managed uses.
explicitUnmanagedSignature :: Maybe SAnnotation -> Bool
explicitUnmanagedSignature annotation = case annotation of
  Just (SAnnotation [] ty) -> not (managedType ty)
  _ -> False

managedPattern :: SPattern -> Bool
managedPattern = evidencePattern managedType

managedExpression :: SExpr -> Bool
managedExpression = evidenceExpression managedType

managedLambda annotation body = evidenceAnnotation managedType annotation || managedExpression body

needsClassTranslation :: SExpr -> Bool
needsClassTranslation = evidenceExpression qualified

-- Locations are observable only through managed evidence. The class-free
-- path removes them without changing annotations or ordinary MLF inference.
eraseCallSites :: SExpr -> SExpr
eraseCallSites expression = case expression of
  SDeclScope ids body -> SDeclScope ids (eraseCallSites body)
  SSourceDefinition body -> eraseCallSites body
  SCallSite _ _ body -> eraseCallSites body
  SBindDictionaries names body -> SBindDictionaries names (eraseCallSites body)
  SGivenScope names body -> SGivenScope names (eraseCallSites body)
  SLocalLet binder rhs body -> SLocalLet binder (eraseCallSites rhs) (eraseCallSites body)
  SLocalLambda binder annotation body -> SLocalLambda binder annotation (eraseCallSites body)
  SLam name annotation body -> SLam name annotation (eraseCallSites body)
  SApp a b -> SApp (eraseCallSites a) (eraseCallSites b)
  SLet name a b -> SLet name (eraseCallSites a) (eraseCallSites b)
  SAnn body annotation -> SAnn (eraseCallSites body) annotation
  SSignature body annotation -> SSignature (eraseCallSites body) annotation
  SCase body branches ->
    SCase
      (eraseCallSites body)
      (map (\(SAlternative pattern rhs) -> SAlternative pattern (eraseCallSites rhs)) branches)
  SLocalRec defs body -> SLocalRec (map (\(b, mode, rhs) -> (b, mode, eraseCallSites rhs)) defs) (eraseCallSites body)
  SLetRec definitions body ->
    SLetRec
      (map (\(name, annotation, rhs) -> (name, annotation, eraseCallSites rhs)) definitions)
      (eraseCallSites body)
  SChecked ty body -> SChecked ty (eraseCallSites body)
  SDo statements body -> SDo (map eraseStatementCallSites statements) (eraseCallSites body)
  SSharedBind pattern action continuation bindExpression failure ->
    SSharedBind
      pattern
      (eraseCallSites action)
      (eraseCallSites continuation)
      (eraseCallSites bindExpression)
      (eraseCallSites failure)
  SEquations rows -> SEquations (map (\(patterns, body) -> (patterns, eraseCallSites body)) rows)
  SInfixChain first items -> SInfixChain (eraseCallSites first) (map (\(op, rhs) -> (op, eraseCallSites rhs)) items)
  SLeftSection e op -> SLeftSection (eraseCallSites e) op
  SRightSection op e -> SRightSection op (eraseCallSites e)
  SUnaryNeg e -> SUnaryNeg (eraseCallSites e)
  SRecordConstruct con fields -> SRecordConstruct con (map (\(f, e) -> (f, eraseCallSites e)) fields)
  SRecordUpdate e fields -> SRecordUpdate (eraseCallSites e) (map (\(f, v) -> (f, eraseCallSites v)) fields)
  SGuard cond body fallback -> SGuard (eraseCallSites cond) (eraseCallSites body) (eraseCallSites fallback)
  SGuardFail -> SGuardFail
  SFixityScope fixities body -> SFixityScope fixities (eraseCallSites body)
  _ -> expression

eraseStatementCallSites :: SStatement -> SStatement
eraseStatementCallSites statement = case statement of
  SDoBind pattern value -> SDoBind pattern (eraseCallSites value)
  SDoThen value -> SDoThen (eraseCallSites value)
  SDoLet name annotation value -> SDoLet name annotation (eraseCallSites value)
  SDoLetRec definitions ->
    SDoLetRec
      (map (\(name, annotation, rhs) -> (name, annotation, eraseCallSites rhs)) definitions)

className :: SClassDecl -> String
className (SClassDecl n _ _ _) = n

classParameters :: SClassDecl -> [(String, Kind)]
classParameters (SClassDecl _ ps _ _) = ps

superclasses :: SClassDecl -> [SPredicate]
superclasses (SClassDecl _ _ ps _) = ps

classMethods :: SClassDecl -> [(String, SType)]
classMethods (SClassDecl _ _ _ ms) = ms

instanceVariables :: SInstanceDecl -> [(String, Kind)]
instanceVariables (SInstanceDecl vs _ _ _ _) = vs

instanceContext :: SInstanceDecl -> [SPredicate]
instanceContext (SInstanceDecl _ ps _ _ _) = Surface.realContext ps

instanceVia :: SInstanceDecl -> Maybe SType
instanceVia (SInstanceDecl _ ps _ _ _) = Surface.viaType ps

instanceClass :: SInstanceDecl -> String
instanceClass (SInstanceDecl _ _ c _ _) = c

instanceHead :: SInstanceDecl -> [SType]
instanceHead (SInstanceDecl _ _ _ ts _) = ts

instanceMethods :: SInstanceDecl -> [(String, SExpr)]
instanceMethods (SInstanceDecl _ _ _ _ ms) = ms

lookupInfo :: Map String Info -> String -> Either String Info
lookupInfo infos name =
  case M.lookup compareString name infos of
    Nothing -> Left ("unknown class: " ++ name)
    Just info -> Right info

quantifiedSolvedVars :: [(String, Maybe Kind)] -> Either String [(String, Kind)]
quantifiedSolvedVars vars =
  traverseEither
    ( \(v, mk) -> case mk of
        Nothing -> Left ("unresolved kind for quantified constraint variable: " ++ v)
        Just k -> Right (v, k)
    )
    vars

dictionary :: Map String Info -> SPredicate -> Either String SType
dictionary infos pred = case pred of
  SPredicate name arguments ->
    if eqString name callStackPredicate
      then do
        ensure (null arguments) "HasCallStack takes no type arguments"
        Right callStackEvidenceType
      else do
        boundValueShared1 <- lookupInfo infos name
        case boundValueShared1 of
          Info declaration ty _ _ _ ->
            do
              let parameters = classParameters declaration
              ensure
                (length arguments == length parameters)
                ( "class argument arity mismatch: "
                    ++ ( name
                           ++ ( " expects "
                                  ++ (showInt (length parameters) ++ (", got " ++ showInt (length arguments)))
                              )
                       )
                )
              Right (SCon ty arguments)
  SQuantifiedPredicate vars ctx name arguments -> do
    ensure (not (null vars)) "quantified constraint requires at least one type variable"
    solved <- quantifiedSolvedVars vars
    premises <-
      traverseEither
        ( \p -> case p of
            SPredicate pName _ -> do
              ensure
                (not (eqString pName callStackPredicate || eqString pName "HasCallStack"))
                "HasCallStack is not permitted in a quantified constraint"
              dictionary infos p
            SQuantifiedPredicate _ _ _ _ ->
              Left "nested quantified constraints are not supported"
        )
        ctx
    ensure
      (not (eqString name callStackPredicate || eqString name "HasCallStack"))
      "HasCallStack is not permitted in a quantified constraint"
    headTy <- dictionary infos (SPredicate name arguments)
    Right (quantify solved (foldr SArrow headTy premises))

-- A constructor consumes the nominal Field verbatim. Its checked witness
-- instead gets the graph's structural binder order. For covered bottom
-- binders in monotypes this is first occurrence, premises before head.
-- Order only the generated superclass ABI, never the source or import.
superclassBinders :: [(String, Maybe Kind)] -> [SPredicate] -> String -> [SType] -> [(String, Maybe Kind)]
superclassBinders vars ctx cls args = case vars of
  _ : _ : _ ->
    let byName = M.fromList compareString (map (\p -> (fst p, p)) vars)
        names = K.freeSTypeNamesInOrder (SQualified ctx (SCon cls args))
     in mapMaybe (\v -> M.lookup compareString v byName) names
  _ -> vars

superclassDictionary :: Map String Info -> SPredicate -> Either String SType
superclassDictionary infos pred = case pred of
  SQuantifiedPredicate vars@(_ : _ : _) ctx cls args -> do
    let ordered = superclassBinders vars ctx cls args
    ensure (length ordered == length vars) "invalid quantified superclass binder coverage"
    dictionary infos (SQuantifiedPredicate ordered ctx cls args)
  _ -> dictionary infos pred

maxQuantifiedBinders :: Int
maxQuantifiedBinders = quantifiedBinderLimit

maxQuantifiedPremises :: Int
maxQuantifiedPremises = quantifiedPremiseLimit

maxQuantifiedKindNodes :: Int
maxQuantifiedKindNodes = K.maxQuantifiedKindNodes

maxQuantifiedKindUnifySteps :: Int
maxQuantifiedKindUnifySteps = 4096

missingMonotypeBinders :: Set String -> [SType] -> Maybe (Set String)
missingMonotypeBinders = K.missingMonotypeBinders

monotypeArguments :: [SType] -> Bool
monotypeArguments args = isJust (missingMonotypeBinders S.empty args)

hasHigherRankType :: SType -> Bool
hasHigherRankType ty = not (monotypeArguments [ty])

data QKindTerm = QKStar | QKArr QKindTerm QKindTerm | QKVar !Int

data QKindState = QKindState !Int (IntMap QKindTerm)

qFromKind :: Kind -> QKindTerm
qFromKind k = case k of
  Star -> QKStar
  KArrow a b -> QKArr (qFromKind a) (qFromKind b)

qResolve :: IntMap QKindTerm -> QKindTerm -> QKindTerm
qResolve subst term = case term of
  QKVar i -> case IM.lookup i subst of
    Just next -> qResolve subst next
    Nothing -> QKVar i
  _ -> term

qOccurs :: IntMap QKindTerm -> Int -> QKindTerm -> Bool
qOccurs subst target root =
  let loop visited stack = case stack of
        [] -> False
        term : rest -> case term of
          QKStar -> loop visited rest
          QKVar j ->
            if target == j
              then True
              else
                if I.member j visited
                  then loop visited rest
                  else
                    let visited' = I.insert j visited
                     in seq
                          visited'
                          ( case IM.lookup j subst of
                              Nothing -> loop visited' rest
                              Just next -> loop visited' (next : rest)
                          )
          QKArr a b -> loop visited (a : b : rest)
   in loop I.empty [root]

qUnify :: QKindState -> QKindTerm -> QKindTerm -> Either String QKindState
qUnify st0 rawA0 rawB0 =
  let loop steps st@(QKindState next subst) work = case work of
        [] -> Right st
        (rawA, rawB) : rest ->
          if steps <= 0
            then Left "quantified constraint kind unification limit exceeded"
            else
              let steps1 = steps - 1
               in seq
                    steps1
                    ( case (qResolve subst rawA, qResolve subst rawB) of
                        (QKStar, QKStar) -> loop steps1 st rest
                        (QKVar i, QKVar j) ->
                          if i == j
                            then loop steps1 st rest
                            else
                              let subst' = IM.insert i (QKVar j) subst
                               in seq subst' (loop steps1 (QKindState next subst') rest)
                        (QKVar i, t) ->
                          if qOccurs subst i t
                            then Left "infinite kind in quantified constraint"
                            else
                              let subst' = IM.insert i t subst
                               in seq subst' (loop steps1 (QKindState next subst') rest)
                        (t, QKVar i) ->
                          if qOccurs subst i t
                            then Left "infinite kind in quantified constraint"
                            else
                              let subst' = IM.insert i t subst
                               in seq subst' (loop steps1 (QKindState next subst') rest)
                        (QKArr a1 b1, QKArr a2 b2) ->
                          loop steps1 st ((a1, a2) : (b1, b2) : rest)
                        _ -> Left "kind mismatch in quantified constraint"
                    )
   in loop maxQuantifiedKindUnifySteps st0 [(rawA0, rawB0)]

data QKindSizeTask = QSizeVisit QKindTerm | QSizeStore !Int | QSizeCombine

qKindExpandedSize :: Int -> IntMap QKindTerm -> QKindTerm -> Int
qKindExpandedSize limit subst root =
  let cap = limit + 1
      loop memo vals tasks = case tasks of
        [] -> case vals of
          sz : _ -> sz
          [] -> 0
        task : rest -> case task of
          QSizeVisit term -> case term of
            QKStar -> loop memo (1 : vals) rest
            QKVar j -> case IM.lookup j memo of
              Just sz -> loop memo (sz : vals) rest
              Nothing -> case IM.lookup j subst of
                Nothing ->
                  let memo' = IM.insert j 1 memo
                   in seq memo' (loop memo' (1 : vals) rest)
                Just next -> loop memo vals (QSizeVisit next : QSizeStore j : rest)
            QKArr a b -> loop memo vals (QSizeVisit a : QSizeVisit b : QSizeCombine : rest)
          QSizeStore j -> case vals of
            sz : moreVals ->
              let memo' = IM.insert j sz memo
               in seq memo' (loop memo' (sz : moreVals) rest)
            [] -> cap
          QSizeCombine -> case vals of
            sb : sa : moreVals ->
              let combined =
                    if sa >= cap || sb >= cap || sa + sb + 1 >= cap
                      then cap
                      else sa + sb + 1
               in seq combined (loop memo (combined : moreVals) rest)
            _ -> cap
   in loop IM.empty [] [QSizeVisit root]

qZonk :: IntMap QKindTerm -> QKindTerm -> Either String Kind
qZonk subst root =
  if qKindExpandedSize maxQuantifiedKindNodes subst root > maxQuantifiedKindNodes
    then Left "quantified constraint kind exceeds size limit"
    else
      let build term = case qResolve subst term of
            QKStar -> Star
            QKVar _ -> Star
            QKArr a b -> KArrow (build a) (build b)
       in Right (build root)

data QInferFrame
  = QInferArrR SType
  | QInferArrDone
  | QInferApply QKindTerm [SType]
  | QInferApplyArg QKindTerm [SType]

qInferType :: DataEnv -> Map String QKindTerm -> QKindState -> SType -> Either String (QKindTerm, QKindState)
qInferType ds env st0 root =
  let peelApp acc ty = case ty of
        STypeApp f a -> peelApp (a : acc) f
        _ -> (ty, acc)
      descend st ty frames = case ty of
        STVar name -> case M.lookup compareString name env of
          Nothing -> Left ("unbound annotation type variable: " ++ name)
          Just kt -> resume kt st frames
        SBottom -> resume QKStar st frames
        SBottomKind k -> resume (qFromKind k) st frames
        SArrow a b -> descend st a (QInferArrR b : frames)
        SCon c args ->
          let k0 = qFromKind (D.constructorKind ds c (length args))
           in applyNext k0 st args frames
        STypeApp _ _ -> case peelApp [] ty of
          (hd, args) -> descend st hd (QInferApply QKStar args : frames)
        SForall _ _ _ _ -> Left "higher-rank type inside quantified constraint argument is not supported"
        SQualified _ _ -> Left "class constraints must be translated before kind checking"
      applyNext curK st remaining frames = case remaining of
        [] -> resume curK st frames
        arg : more -> descend st arg (QInferApplyArg curK more : frames)
      resume kt st frames = case frames of
        [] -> Right (kt, st)
        frame : rest -> case frame of
          QInferArrR b -> do
            st1 <- qUnify st kt QKStar
            descend st1 b (QInferArrDone : rest)
          QInferArrDone -> do
            st1 <- qUnify st kt QKStar
            resume QKStar st1 rest
          QInferApply _ args -> applyNext kt st args rest
          QInferApplyArg fnK more -> case st of
            QKindState next subst ->
              let resVar = QKVar next
                  nextIdx = next + 1
               in seq
                    nextIdx
                    ( do
                        st1 <- qUnify (QKindState nextIdx subst) fnK (QKArr kt resVar)
                        applyNext resVar st1 more rest
                    )
   in descend st0 root []

qCheckAtomicPred ::
  DataEnv ->
  Map String [Kind] ->
  Map String QKindTerm ->
  QKindState ->
  SPredicate ->
  Either String QKindState
qCheckAtomicPred ds classKinds env st pred = case pred of
  SQuantifiedPredicate _ _ _ _ -> Left "nested quantified constraints are not supported"
  SPredicate pName pArgs ->
    if eqString pName callStackPredicate || eqString pName "HasCallStack"
      then Left "HasCallStack is not permitted in a quantified constraint"
      else case M.lookup compareString pName classKinds of
        Nothing -> Left ("unknown class: " ++ pName)
        Just expectedKinds -> do
          ensure
            (length pArgs == length expectedKinds)
            ( "class argument arity mismatch: "
                ++ ( pName
                       ++ ( " expects "
                              ++ (showInt (length expectedKinds) ++ (", got " ++ showInt (length pArgs)))
                          )
                   )
            )
          foldEither
            ( \curSt (arg, expK) -> do
                r <- qInferType ds env curSt arg
                case r of
                  (kArg, st1) -> qUnify st1 kArg (qFromKind expK)
            )
            st
            (zip pArgs expectedKinds)

resolveQuantifiedPredicate ::
  DataEnv ->
  Map String [Kind] ->
  Map String Kind ->
  SPredicate ->
  Either String SPredicate
resolveQuantifiedPredicate ds classKinds outerScope pred = case pred of
  SPredicate _ _ -> Right pred
  SQuantifiedPredicate qVars qCtx qCls qArgs -> do
    ensure (not (null qVars)) "quantified constraint requires at least one type variable"
    checkQuantifiedWidth qVars qCtx
    unique "quantified constraint variable" (map fst qVars)
    let initScope = M.map qFromKind outerScope
        bindVars next scope revBindings remaining = case remaining of
          [] -> (next, scope, reverse revBindings)
          (v, mk) : more -> case mk of
            Nothing ->
              let kt = QKVar next
                  next1 = next + 1
                  scope1 = M.insert compareString v kt scope
                  rev1 = (v, kt) : revBindings
               in seq next1 (seq scope1 (seq rev1 (bindVars next1 scope1 rev1 more)))
            Just k ->
              let kt = qFromKind k
                  scope1 = M.insert compareString v kt scope
                  rev1 = (v, kt) : revBindings
               in seq scope1 (seq rev1 (bindVars next scope1 rev1 more))
    case bindVars 0 initScope [] qVars of
      (nextId, localScope, bindings) -> do
        st1 <- foldEither (qCheckAtomicPred ds classKinds localScope) (QKindState nextId IM.empty) qCtx
        st2 <- qCheckAtomicPred ds classKinds localScope st1 (SPredicate qCls qArgs)
        case st2 of
          QKindState _ subst -> do
            solvedVars <-
              traverseEither
                ( \(v, kt) -> do
                    k <- qZonk subst kt
                    Right (v, Just k)
                )
                bindings
            Right (SQuantifiedPredicate solvedVars qCtx qCls qArgs)

resolveClassQuantifiedSuperclasses ::
  DataEnv ->
  [SClassDecl] ->
  Either String [SClassDecl]
resolveClassQuantifiedSuperclasses ds declarations =
  let hasQuantified (SClassDecl _ _ supers _) =
        any K.isQuantifiedPredicate supers
   in if not (any hasQuantified declarations)
        then Right declarations
        else
          let classKinds =
                M.fromList compareString (map (\d -> (className d, map snd (classParameters d))) declarations)
           in traverseEither
                ( \decl@(SClassDecl cname cparams supers methods) ->
                    if not (hasQuantified decl)
                      then Right decl
                      else do
                        let scope = M.fromList compareString cparams
                        supers' <- traverseEither (resolveQuantifiedPredicate ds classKinds scope) supers
                        Right (SClassDecl cname cparams supers' methods)
                )
                declarations

bottom :: Kind -> SType
bottom k =
  case k of
    Star -> SBottom
    _ -> SBottomKind k

quantify :: [(String, Kind)] -> SType -> SType
quantify variables ty =
  foldlStrict
    ( \b (n, k) ->
        let bound = bottom k
         in seq bound (SForall Flexible n bound b)
    )
    ty
    (reverse variables)

freeType :: SType -> [String]
freeType = K.freeSTypeNames

freePredicateRaw :: SPredicate -> [String]
freePredicateRaw pred = freeTypeWork [([], ActivePredicates [pred])]

freeTypeRaw :: SType -> [String]
freeTypeRaw ty = freeTypeWork [([], ActiveTypes [ty])]

-- Each pending batch carries its lexical scope. Yield names on demand
-- in the original order, including duplicates. Visit the lower bound
-- before the body, the qualified body before its context, and quantified
-- premises before head arguments.
freeTypeWork :: [([String], ActiveTypeWork)] -> [String]
freeTypeWork pending = case pending of
  [] -> []
  (_, ActiveTypes []) : rest -> freeTypeWork rest
  (_, ActivePredicates []) : rest -> freeTypeWork rest
  (bound, ActiveTypes (ty : more)) : rest ->
    let next = (bound, ActiveTypes more) : rest
     in case ty of
          STVar a ->
            if elem eqString a bound then freeTypeWork next else a : freeTypeWork next
          SArrow a b -> freeTypeWork ((bound, ActiveTypes [a, b]) : next)
          STypeApp f x -> freeTypeWork ((bound, ActiveTypes [f, x]) : next)
          SCon _ args -> freeTypeWork ((bound, ActiveTypes args) : next)
          SForall _ a lower body ->
            freeTypeWork ((bound, ActiveTypes [lower]) : (a : bound, ActiveTypes [body]) : next)
          SQualified predicates body ->
            freeTypeWork ((bound, ActiveTypes [body]) : (bound, ActivePredicates predicates) : next)
          _ -> freeTypeWork next
  (bound, ActivePredicates (pred : more)) : rest ->
    let next = (bound, ActivePredicates more) : rest
     in case pred of
          SPredicate _ args -> freeTypeWork ((bound, ActiveTypes args) : next)
          SQuantifiedPredicate vars ctx _ args ->
            let inner = foldlStrict (\names v -> fst v : names) bound vars
             in seq inner (freeTypeWork ((inner, ActivePredicates ctx) : (inner, ActiveTypes args) : next))

-- Source-owned class headers share the same canonical Field view as source
-- datatypes. This is not a type equality rule: checked imported headers and
-- dictionary reconstruction keep their original contracts byte-for-byte.
canonicalSourceType :: SType -> SType
canonicalSourceType ty =
  case ty of
    SArrow a b -> SArrow (canonicalSourceType a) (canonicalSourceType b)
    STypeApp _ _ ->
      case D.collectSTypeSpine ty [] of
        (hd, spine) -> D.applyArrowSTypeArgs (canonicalSourceType hd) (map canonicalSourceType spine)
    SCon name arguments -> D.applySTypeCon name (map canonicalSourceType arguments)
    SQualified predicates body ->
      SQualified (map canonicalSourcePredicate predicates) (canonicalSourceType body)
    SForall flag name bound body ->
      let a = canonicalSourceType bound; b = canonicalSourceType body
       in if ( case (flag, a) of
                 (Flexible, SBottom) -> True
                 (Flexible, SBottomKind _) -> True
                 _ -> False
             )
            && not (elem eqString name (freeTypeRaw b))
            then b
            else SForall flag name a b
    _ -> ty

canonicalSourcePredicate :: SPredicate -> SPredicate
canonicalSourcePredicate pred = case pred of
  SPredicate name arguments ->
    SPredicate name (map canonicalSourceType arguments)
  SQuantifiedPredicate vars ctx name arguments ->
    SQuantifiedPredicate
      vars
      (map canonicalSourcePredicate ctx)
      name
      (map canonicalSourceType arguments)

canonicalSourceClass :: SClassDecl -> SClassDecl
canonicalSourceClass (SClassDecl name parameters supers methods) =
  SClassDecl
    name
    parameters
    (map canonicalSourcePredicate supers)
    (map (\(method, ty) -> (method, canonicalSourceType ty)) methods)

validateDatatypeHeaders :: [DataDecl] -> Either String ()
validateDatatypeHeaders ds =
  mapEither
    (\_ -> ())
    ( D.validateDeclarationGroup
        ds
        ( \_ ->
            mapM_
              ( \d -> do
                  D.validateDeclarationHeader d
                  mapM_ D.validateConstructorHeader (D.datatypeConstructors d)
              )
              ds
        )
    )

-- Shared iterative, 2 MiB stack-safe superclass cycle check (`O(V + E)` graph
-- visits; `O((V + E) log V)` with balanced Map/Set) used by both header
-- pre-validation and post-inference class validation.
checkSuperclassCycles :: [SClassDecl] -> Either String ()
checkSuperclassCycles declarations =
  let classMap = M.fromList compareString (map (\d -> (className d, d)) declarations)
      step done active stack =
        case stack of
          [] -> Right done
          (name, []) : rest ->
            let done1 = S.insert compareString name done
                active1 = S.delete compareString name active
             in seq done1 (seq active1 (step done1 active1 rest))
          (name, next : more) : rest ->
            if S.member compareString next active
              then Left ("cyclic superclass hierarchy: " ++ next)
              else
                if S.member compareString next done
                  then step done active ((name, more) : rest)
                  else case M.lookup compareString next classMap of
                    Nothing -> step done active ((name, more) : rest)
                    Just decl ->
                      let active1 = S.insert compareString next active
                          supers = map predicateHeadClass (superclasses decl)
                       in seq active1 (step done active1 ((next, supers) : (name, more) : rest))
      drive done remaining =
        case remaining of
          [] -> Right ()
          name : rest ->
            if S.member compareString name done
              then drive done rest
              else case M.lookup compareString name classMap of
                Nothing -> drive done rest
                Just decl ->
                  let active0 = S.singleton name
                      supers = map predicateHeadClass (superclasses decl)
                   in case step done active0 [(name, supers)] of
                        Left err -> Left err
                        Right done1 -> drive done1 rest
   in drive S.empty (map className declarations)

validateClassHeaders :: Set String -> [SClassDecl] -> Either String ()
validateClassHeaders imported declarations = do
  unique "class" (map className declarations)
  unique
    "class method"
    ( concatMap
        ( \d ->
            if S.member compareString (className d) imported
              then []
              else map fst (classMethods d)
        )
        declarations
    )
  unique
    "class method"
    ( concatMap
        ( \d ->
            if S.member compareString (className d) imported
              then map fst (classMethods d)
              else []
        )
        declarations
    )
  traverseEither
    ( \d -> do
        ensure
          (not (eqString (className d) callStackPredicate))
          "HasCallStack is a compiler-managed constraint, not a class"
        unique "class method" (map fst (classMethods d))
        unique "class parameter" (map fst (classParameters d))
        ensure (not (null (classParameters d))) "class must have at least one parameter"
        ensure
          (not (any (\p -> eqString (predicateClassTag p) callStackPredicate) (superclasses d)))
          "HasCallStack is not permitted as a superclass"
    )
    declarations
  checkSuperclassCycles declarations

infoClassKinds :: Map String Info -> Map String [Kind]
infoClassKinds infos =
  M.map (\(Info declaration _ _ _ _) -> map snd (classParameters declaration)) infos

canonicalSourceClasses ::
  Set String ->
  [DataDecl] ->
  [SClassDecl] ->
  [SClassDecl] ->
  Either String [SClassDecl]
canonicalSourceClasses = canonicalSourceClassesIn False

canonicalSourceClassesIn ::
  Bool ->
  Set String ->
  [DataDecl] ->
  [SClassDecl] ->
  [SClassDecl] ->
  Either String [SClassDecl]
canonicalSourceClassesIn = canonicalSourceClassesInWithFunDeps M.empty

canonicalSourceClassesWithFunDeps deps = canonicalSourceClassesInWithFunDeps deps False

canonicalSourceClassesInWithFunDeps deps inferred importedNames datatypes checkedHeaders ownHeaders = do
  inferredOwn <-
    if inferred
      then Right ownHeaders
      else do
        _ <- D.validateDeclarations datatypes
        validateClassHeaders importedNames (append checkedHeaders ownHeaders)
        (_, cls) <- K.inferHeaderKinds datatypes checkedHeaders [] ownHeaders
        Right cls
  withValidatedClassesIn
    True
    Nothing
    importedNames
    M.empty
    Nothing
    datatypes
    (append checkedHeaders inferredOwn)
    []
    (SConstructor "()")
    ( \base declarations -> do
        -- Validation needs only class identities/parameters, not generated
        -- selector names. The temporary dictionary names are never exported.
        let infos =
              M.fromList
                compareString
                ( map
                    ( \declaration ->
                        ( className declaration,
                          Info
                            declaration
                            ("Dict_" ++ className declaration)
                            ("Make_" ++ className declaration)
                            []
                            []
                        )
                    )
                    declarations
                )
        freshLift (validateClassesWith deps base infos)
        -- Superclass argument kinds are checked above, while this additional
        -- conversion retains the original generated-Field admissibility check.
        freshLift
          ( traverseEither
              ( \declaration ->
                  traverseEither
                    (\predicate -> do ty <- superclassDictionary infos predicate; fieldIn infos ty; Right ())
                    (superclasses declaration)
              )
              declarations
          )
        let updatedOwn =
              zipWith
                (\(SClassDecl n ps _ ms) resolved -> SClassDecl n ps (superclasses resolved) ms)
                inferredOwn
                (drop (length checkedHeaders) declarations)
        freshPure (map canonicalSourceClass updatedOwn)
    )

-- Only declarations owned by this compilation unit are normalized. Checked
-- dependency declarations supply the layout and class context for validation.
canonicalSourceHeaders ::
  Set String ->
  [DataDecl] ->
  [SClassDecl] ->
  [DataDecl] ->
  [SClassDecl] ->
  Either String ([DataDecl], [SClassDecl])
canonicalSourceHeaders = canonicalSourceHeadersWithFunDeps M.empty

canonicalSourceHeadersWithFunDeps deps importedNames checkedData checkedClasses datatypes classes = do
  _ <- D.validateDeclarations checkedData
  validateDatatypeHeaders (append checkedData datatypes)
  validateClassHeaders importedNames (append checkedClasses classes)
  -- Within a failing method, a missing class parameter takes precedence over
  -- an invalid method kind without masking data, superclass, or earlier errors.
  let onMethodError decl method _ =
        checkMethodParameters deps decl (M.fromList compareString (classParameters decl)) method
  (inferredData, inferredClasses) <-
    K.inferHeaderKindsWith onMethodError checkedData checkedClasses datatypes classes
  ownData <- D.canonicalSourceDeclarations checkedData inferredData
  ownClasses <-
    canonicalSourceClassesInWithFunDeps
      deps
      True
      importedNames
      (append checkedData ownData)
      checkedClasses
      inferredClasses
  Right (ownData, ownClasses)

canonicalSourceProgram :: Set String -> SProgram -> Either String SProgram
canonicalSourceProgram importedNames original = case original of
  SProgram datatypes body -> do
    (ownData, _) <- canonicalSourceHeaders importedNames [] [] datatypes []
    Right (SProgram ownData body)
  SClassProgram datatypes classes instances body -> do
    (ownData, ownClasses) <- canonicalSourceHeaders importedNames [] [] datatypes classes
    Right (SClassProgram ownData ownClasses instances body)

unique :: String -> [String] -> Either String ()
unique label names =
  ensure (length names == S.size (S.fromList compareString names)) ("duplicate " ++ label)

scheme :: SType -> ([(Flag, String, SType)], [SPredicate], SType)
scheme root =
  let go revVars ty =
        case ty of
          SForall flag name bound body -> go ((flag, name, bound) : revVars) body
          SQualified predicates body -> (reverse revVars, predicates, body)
          _ -> (reverse revVars, [], ty)
   in go [] root

qualified :: SType -> Bool
qualified = K.hasQualifiedIn

translateScheme :: DataEnv -> Map String Info -> SType -> Either String SType
translateScheme = translateSchemeIn True

-- Rigid translation for imported/checked external schemes: never infers or
-- widens recorded flexible SBottom quantifiers.
translateRigidScheme :: DataEnv -> Map String Info -> SType -> Either String SType
translateRigidScheme = translateSchemeIn False

translateSchemeIn :: Bool -> DataEnv -> Map String Info -> SType -> Either String SType
translateSchemeIn inferKinds ds infos =
  translateSchemeWithTypeScope inferKinds ds infos M.empty

translateSchemeWithTypeScope :: Bool -> DataEnv -> Map String Info -> Map String Kind -> SType -> Either String SType
translateSchemeWithTypeScope inferKinds ds infos outerTypeScope rawTy =
  case scheme rawTy of
    (rawVars, _, rawBody) -> do
      ensure
        (not (qualified rawBody || any (\(_, _, bound) -> qualified bound) rawVars))
        "class constraints must occur at the outside of a type scheme"
      let classKinds = infoClassKinds infos
      ty <-
        if inferKinds
          then K.inferSchemeKinds ds classKinds outerTypeScope True rawTy
          else Right rawTy
      case scheme ty of
        (variables, predicates, body) -> do
          scope <-
            foldEither
              ( \env (_, a, bound) -> do
                  kind <- K.kindOf ds env bound
                  let next = M.insert compareString a kind env
                  seq kind (seq next (Right next))
              )
              outerTypeScope
              variables
          resolved <- traverseEither (resolveQuantifiedPredicate ds classKinds scope) predicates
          traverseEither (checkAllowedPredicate ds infos scope) resolved
          args <- traverseEither (dictionary infos) resolved
          let result =
                foldlStrict
                  (\rest (flag, a, bound) -> SForall flag a bound rest)
                  (foldlStrict (\rest arg -> SArrow arg rest) body (reverse args))
                  (reverse variables)
          K.annotationType ds outerTypeScope result
          Right result

-- Unqualified local types need no dictionary translation. Their variables
-- may be scoped by an enclosing checked declaration, so retain that scope
-- for Constraint.validateIn rather than checking them here in an empty one.
translateLocalScheme :: DataEnv -> Map String Info -> SType -> Either String SType
translateLocalScheme ds infos = translateLocalSchemeIn ds infos M.empty

translateLocalSchemeIn :: DataEnv -> Map String Info -> Map String Kind -> SType -> Either String SType
translateLocalSchemeIn ds infos outerTypeScope ty =
  if qualified ty then translateSchemeWithTypeScope True ds infos outerTypeScope ty else Right ty

checkPredicate ::
  DataEnv ->
  Map String Info ->
  Map String Kind ->
  SPredicate ->
  Either String ()
checkPredicate ds infos scope pred = case pred of
  SPredicate name arguments ->
    if eqString name callStackPredicate
      then ensure (null arguments) "HasCallStack takes no type arguments"
      else do
        boundValueShared2 <- lookupInfo infos name
        case boundValueShared2 of
          Info declaration _ _ _ _ ->
            do
              let parameters = classParameters declaration
              ensure
                (length arguments == length parameters)
                ( "class argument arity mismatch: "
                    ++ ( name
                           ++ ( " expects "
                                  ++ (showInt (length parameters) ++ (", got " ++ showInt (length arguments)))
                              )
                       )
                )
              actual <- traverseEither (K.kindOf ds scope) arguments
              ensure
                (eqList eqKind actual (map snd parameters))
                ("class parameter kind mismatch: " ++ name)
  SQuantifiedPredicate _ _ _ _ ->
    Left "quantified constraints are not permitted in this position"

checkAllowedPredicate ::
  DataEnv ->
  Map String Info ->
  Map String Kind ->
  SPredicate ->
  Either String ()
checkAllowedPredicate ds infos scope pred = case pred of
  SPredicate _ _ -> checkPredicate ds infos scope pred
  SQuantifiedPredicate vars ctx name arguments -> do
    K.validateQuantifiedHead vars ctx name arguments
    solved <- quantifiedSolvedVars vars
    let localScope =
          foldlStrict (\m (v, k) -> M.insert compareString v k m) scope solved
    traverseEither
      ( \p -> case p of
          SPredicate pName pArgs -> do
            ensure
              (not (eqString pName callStackPredicate || eqString pName "HasCallStack"))
              "HasCallStack is not permitted in a quantified constraint"
            ensure
              (monotypeArguments pArgs)
              "higher-rank type inside quantified constraint argument is not supported"
            checkPredicate ds infos localScope p
          SQuantifiedPredicate _ _ _ _ ->
            Left "nested quantified constraints are not supported"
      )
      ctx
    checkPredicate ds infos localScope (SPredicate name arguments)

fieldIn :: Map String Info -> SType -> Either String Field
fieldIn infos ty = do translated <- methodEvidenceTypeIn infos ty; fieldType translated

field :: SType -> Either String Field
field = fieldIn M.empty

data FieldTypeFrame
  = FTArrowLeft SType
  | FTArrowRight Field
  | FTAppLeft SType
  | FTAppRight Field
  | FTConArg String [Field] [SType]
  | FTQuant String Kind

-- Iterative, stack-safe lowering from translated `SType` to nominal `Field`.
fieldType :: SType -> Either String Field
fieldType root =
  let down frames ty =
        case ty of
          STVar a -> up frames (Parameter a)
          SArrow a b -> down (FTArrowLeft b : frames) a
          STypeApp f a -> down (FTAppLeft a : frames) f
          SCon c args ->
            case args of
              [] ->
                let next = D.applyFieldCon c []
                 in seq next (up frames next)
              firstArg : moreArgs -> down (FTConArg c [] moreArgs : frames) firstArg
          SForall Flexible a SBottom body -> down (FTQuant a Star : frames) body
          SForall Flexible a (SBottomKind k) body -> down (FTQuant a k : frames) body
          _ ->
            Left
              "class methods require ordinary forall signatures without bounded or nested class constraints"
      up frames val =
        case frames of
          [] -> Right val
          frame : rest ->
            case frame of
              FTArrowLeft b -> down (FTArrowRight val : rest) b
              FTArrowRight x -> up rest (Function x val)
              FTAppLeft a -> down (FTAppRight val : rest) a
              FTAppRight x ->
                let next = D.applyArrowFieldArgs x [val]
                 in seq next (up rest next)
              FTConArg c revArgs remaining ->
                let revArgs1 = val : revArgs
                 in case remaining of
                      [] ->
                        let next = D.applyFieldCon c (reverse revArgs1)
                         in seq next (up rest next)
                      nextArg : moreArgs -> down (FTConArg c revArgs1 moreArgs : rest) nextArg
              FTQuant a k -> up rest (Quantified a k val)
   in down [] root

-- Standalone whole-program entrypoints infer kinds on raw source headers
-- before `Surface.lowerSurface` validates datatype declarations.
inferProgramHeaders :: Set String -> SProgram -> Either String SProgram
inferProgramHeaders imported original =
  case original of
    SProgram ds body -> do
      validateDatatypeHeaders ds
      inferredDs <- K.inferDataDeclarations [] ds
      Right (SProgram inferredDs body)
    SClassProgram ds declarations instances body -> do
      validateDatatypeHeaders ds
      validateClassHeaders imported declarations
      (inferredDs, inferredDecls) <- K.inferHeaderKinds [] [] ds declarations
      Right (SClassProgram inferredDs inferredDecls instances body)

lowerClasses :: SProgram -> Either String (SProgram, Map String String)
lowerClasses original = lowerClassesWithImports S.empty original

lowerClassesWithImports ::
  Set String ->
  SProgram ->
  Either String (SProgram, Map String String)
lowerClassesWithImports imported original =
  do
    inferred <- inferProgramHeaders imported original
    program <- Surface.lowerSurface inferred
    lowerCoreClassesIn True M.empty Nothing imported (Dependency.NamedScopes M.empty) Nothing program

lowerClassesWithScopes ::
  Map String IntSet ->
  [IntSet] ->
  SProgram ->
  Either String (SProgram, Map String String)
lowerClassesWithScopes values = lowerClassesInScopes (Dependency.NamedScopes values)

lowerClassesInScopes values instances original =
  do
    inferred <- inferProgramHeaders S.empty original
    program <- Surface.lowerSurface inferred
    lowerCoreClassesIn True M.empty Nothing S.empty values (Just instances) program

lowerCoreClasses ::
  Set String ->
  Map String IntSet ->
  Maybe [IntSet] ->
  SProgram ->
  Either String (SProgram, Map String String)
lowerCoreClasses imported valueIndices instanceIndices program =
  lowerCoreClassesWith Nothing imported (Dependency.NamedScopes valueIndices) instanceIndices program

managedImports conventions externals =
  any managedType (M.elems externals)
    || any (elem eqString callStackPredicate) (M.elems conventions)

-- Separate/checked entrypoints (`lowerSeparateClasses*`, `withClassScopes*`,
-- and `lowerCoreClassesWithImports` with `config = Just _`) operate on
-- already-canonicalized or checked crate headers: they never re-infer or widen
-- declared datatype/class parameter kinds (preserving `CrateArtifact` layout
-- authenticity verification).
lowerSeparateClasses = lowerSeparateClassesWithImports M.empty

lowerSeparateClassesWithImports = lowerSeparateImportsWithChecks M.empty StrictInstances

lowerSeparateImportsWithChecks deps checks conventions externals instanceNames original = do
  dataEnv <-
    D.validateDeclarations
      ( case original of
          SProgram ds _ -> ds
          SClassProgram ds _ _ _ -> ds
      )
  lowerSeparateWithChecksIn
    (Just dataEnv)
    deps
    checks
    (Surface.lowerSurfaceIn dataEnv)
    conventions
    externals
    instanceNames
    original

-- Separate lowering when the caller already validated `ds` into `dataEnv` and
-- `lower` preserves `ds` unchanged (e.g. `Surface.lowerSurfaceInWithNewtypes`).
lowerSeparateClassesInEnv dataEnv lower conventions externals instanceNames original =
  lowerSeparateClassesCore (Just dataEnv) lower conventions externals instanceNames original

lowerSeparateClassesUsing lower conventions externals instanceNames original =
  lowerSeparateClassesCore Nothing lower conventions externals instanceNames original

lowerSeparateClassesCore knownEnv = lowerSeparateWithChecksIn knownEnv M.empty StrictInstances

-- Checked producers may relax termination, but still have to satisfy coverage.
lowerCheckedClasses deps = lowerSeparateImportsWithChecks deps CheckedInstances

lowerSeparateWithChecks = lowerSeparateWithChecksIn Nothing

lowerSeparateWithChecksIn knownEnv deps checks lower conventions externals instanceNames original =
  do
    program <-
      lower
        ( case original of
            SProgram ds b -> SClassProgram ds [] [] b
            _ -> original
        )
    case program of
      SClassProgram ds [] [] body ->
        if needsClassTranslation body || managedImports conventions externals
          then lowerCoreClassesWithChecks deps checks conventions (Just (externals, instanceNames)) S.empty (Dependency.NamedScopes M.empty) Nothing program
          else
            let erased = eraseCallSites body
             in do
                  inferredBody <-
                    if K.hasInferableExprSignature erased
                      then do
                        dsEnv <-
                          case knownEnv of
                            Just env -> Right env
                            Nothing -> D.validateDeclarations ds
                        K.inferExpressionAnnotations dsEnv M.empty M.empty erased
                      else Right erased
                  let parameters =
                        map
                          ( \(n, ty) ->
                              ( n,
                                CheckRecursive (SAnnotation [] ty),
                                SChecked
                                  ty
                                  (SApp (SPrimitive PPanic) (SStringLit "unlinked module parameter"))
                              )
                          )
                          (M.toList externals)
                  Right
                    ( SProgram
                        ds
                        ( if null parameters
                            then inferredBody
                            else SLetRec parameters inferredBody
                        ),
                      M.empty
                    )
      _ ->
        lowerCoreClassesWithChecks deps checks conventions (Just (externals, instanceNames)) S.empty (Dependency.NamedScopes M.empty) Nothing program

-- Crate lowering has a complete declaration/instance inventory, but candidate
-- visibility remains that of each declaration's defining module. Stable
-- dictionary names make the lowered declarations reusable inference queries.
-- Headers must already be canonicalized (`Classes.canonicalSourceHeaders`).
lowerSeparateClassesWithScopes ::
  Map String SType ->
  [String] ->
  Map String IntSet ->
  [IntSet] ->
  SProgram ->
  Either String (SProgram, Map String String)
lowerSeparateClassesWithScopes externals instanceNames valueScopes =
  lowerSeparateClassesInScopes externals instanceNames (Dependency.NamedScopes valueScopes)

lowerSeparateClassesInScopes externals names scopes masks original =
  mapEither fst (lowerSeparateClassesAndSlots externals names scopes masks original)

lowerSeparateClassesAndSlots = lowerSeparateClassesAndSlotsWithImports M.empty

lowerSeparateClassesAndSlotsWithImports conventions externals names scopes masks original = do
  let normalized =
        case original of
          SProgram datatypes body -> SClassProgram datatypes [] [] body
          _ -> original
  dataEnv <-
    D.validateDeclarations
      ( case normalized of
          SProgram datatypes _ -> datatypes
          SClassProgram datatypes _ _ _ -> datatypes
      )
  surface <- Surface.lowerSurfaceIn dataEnv normalized
  case surface of
    SProgram _ _ -> Left "expected a class program"
    SClassProgram datatypes classes instances body ->
      if plainSeparateBody conventions externals classes instances body
        then do
          inferredBody <- K.inferExpressionAnnotations dataEnv M.empty M.empty body
          let generation = classSlots scopes [] externals M.empty M.empty
          Right (finishPlainSeparate datatypes externals generation inferredBody, generation)
        else
          withValidatedClassesIn
            True
            (Just (externals, names))
            S.empty
            M.empty
            (Just masks)
            datatypes
            classes
            instances
            body
            ( \base validated -> do
                inventory <-
                  prepareClassesInBody
                    S.empty
                    (Just body)
                    (declaredHeaders body)
                    conventions
                    (Just (externals, names))
                    S.empty
                    scopes
                    (Just masks)
                    datatypes
                    instances
                    base
                    validated
                lowered <- finishClassesBody inventory body
                freshPure (lowered, inventoryDeclarations inventory)
            )

plainSeparateBody conventions externals classes instances body =
  null classes
    && null instances
    && not (needsClassTranslation body)
    && not (managedImports conventions externals)

finishPlainSeparate datatypes externals generation body =
  let parameters = map (\(n, ty) -> (n, CheckRecursive (SAnnotation [] ty), SChecked ty (SApp (SPrimitive PPanic) (SStringLit "unlinked crate parameter")))) (M.toList externals)
   in (SProgram datatypes (wrapImports generation parameters (eraseCallSites body)), M.empty)

wrapImports generation parameters inner =
  if null parameters
    then inner
    else
      let group = SLetRec parameters inner
       in case generation of
            Nothing -> group
            Just table ->
              SDeclScope
                ( map
                    ( \(n, _, _) -> case Dependency.generatedImportId table n of
                        Just i -> i
                        Nothing -> panic "unbound interface parameter"
                    )
                    parameters
                )
                group

classSlots scopes localBindings externals methods ownedMethods = case scopes of
  Dependency.NamedScopes _ -> Nothing
  Dependency.IndexedScopes _ _ symbols members _ ->
    Just
      ( Dependency.generatedTableFor
          symbols
          (M.elems members)
          localBindings
          (M.keys externals)
          methods
          ownedMethods
      )

lowerCoreClassesWith ::
  Maybe (Map String SType, [String]) ->
  Set String ->
  Dependency.ValueScopes IntSet ->
  Maybe [IntSet] ->
  SProgram ->
  Either String (SProgram, Map String String)
lowerCoreClassesWith = lowerCoreClassesWithImports M.empty

lowerCoreClassesWithImports = lowerCoreClassesWithChecks M.empty StrictInstances

lowerCoreClassesWithChecks deps checks conventions config imported valueIndices instanceIndices program =
  let rigidHeaders =
        case config of
          Just _ -> True
          Nothing -> False
   in lowerCoreClassesInWithChecks deps checks rigidHeaders conventions config imported valueIndices instanceIndices program

lowerCoreClassesIn = lowerCoreClassesInWithChecks M.empty StrictInstances

lowerCoreClassesInWithChecks deps checks rigidHeaders conventions config imported valueIndices instanceIndices program =
  case program of
    SProgram ds body ->
      case config of
        Nothing ->
          if needsClassTranslation body
            then
              lowerCoreClassesInWithChecks
                deps
                checks
                rigidHeaders
                conventions
                config
                imported
                valueIndices
                instanceIndices
                (SClassProgram ds [] [] body)
            else do
              inferredDs <-
                if rigidHeaders
                  then Right ds
                  else do
                    validateDatatypeHeaders ds
                    K.inferDataDeclarations [] ds
              dsEnv <- D.validateDeclarations inferredDs
              inferredBody <- K.inferExpressionAnnotations dsEnv M.empty M.empty (eraseCallSites body)
              Right (SProgram inferredDs inferredBody, M.empty)
        Just _ ->
          lowerCoreClassesInWithChecks
            deps
            checks
            True
            conventions
            config
            imported
            valueIndices
            instanceIndices
            (SClassProgram ds [] [] body)
    SClassProgram datatypes declarations instances body -> do
      (inferredDs, inferredDecls) <-
        if rigidHeaders
          then Right (datatypes, declarations)
          else do
            validateDatatypeHeaders datatypes
            validateClassHeaders imported declarations
            K.inferHeaderKinds [] [] datatypes declarations
      withValidatedClassesIn
        True
        config
        imported
        M.empty
        instanceIndices
        inferredDs
        inferredDecls
        instances
        body
        ( \base classes ->
            lowerClassesBodyWithChecks
              deps
              checks
              conventions
              config
              imported
              valueIndices
              instanceIndices
              inferredDs
              instances
              body
              base
              classes
        )

withValidatedClasses ::
  forall a.
  Maybe (Map String SType, [String]) ->
  Set String ->
  Map String IntSet ->
  Maybe [IntSet] ->
  [DataDecl] ->
  [SClassDecl] ->
  [SInstanceDecl] ->
  SExpr ->
  (DataEnv -> [SClassDecl] -> Fresh a) ->
  Either String a
withValidatedClasses config =
  let rigidHeaders =
        case config of
          Just _ -> True
          Nothing -> False
   in withValidatedClassesIn rigidHeaders config

withValidatedClassesIn ::
  forall a.
  Bool ->
  Maybe (Map String SType, [String]) ->
  Set String ->
  Map String IntSet ->
  Maybe [IntSet] ->
  [DataDecl] ->
  [SClassDecl] ->
  [SInstanceDecl] ->
  SExpr ->
  (DataEnv -> [SClassDecl] -> Fresh a) ->
  Either String a
withValidatedClassesIn inferred config imported valueIndices instanceIndices rawDatatypes rawDeclarations instances body action =
  do
    case instanceIndices of
      Nothing -> Right ()
      Just scopes ->
        ensure (length scopes == length instances) "module instance scope count mismatch"
    (datatypes, declarations) <-
      if inferred
        then Right (rawDatatypes, rawDeclarations)
        else do
          validateDatatypeHeaders rawDatatypes
          validateClassHeaders imported rawDeclarations
          K.inferHeaderKinds [] [] rawDatatypes rawDeclarations
    base <- D.validateDeclarations datatypes
    unique "class" (map className declarations)
    unique
      "class method"
      ( concatMap
          ( \d ->
              if S.member compareString (className d) imported
                then []
                else map fst (classMethods d)
          )
          declarations
      )
    unique
      "class method"
      ( concatMap
          ( \d ->
              if S.member compareString (className d) imported
                then map fst (classMethods d)
                else []
          )
          declarations
      )
    traverseEither
      ( \d ->
          do
            ensure
              (not (eqString (className d) callStackPredicate))
              "HasCallStack is a compiler-managed constraint, not a class"
            unique "class method" (map fst (classMethods d))
            unique "class parameter" (map fst (classParameters d))
            ensure (not (null (classParameters d))) "class must have at least one parameter"
      )
      declarations
    let classParamKinds =
          M.fromList compareString (map (\d -> (className d, map snd (classParameters d))) declarations)
    classes0 <- traverseEither (K.inferMethodImplicitKinds base classParamKinds) declarations
    classes <- resolveClassQuantifiedSuperclasses base classes0
    let used =
          Desugar.reservedExpressionNames
            body
            ( append
                ( concatMap
                    (\i -> concatMap (\(_, e) -> Desugar.allNames e) (instanceMethods i))
                    instances
                )
                ( append
                    ( concatMap
                        ( \d ->
                            D.datatypeName d : map D.constructorName (D.datatypeConstructors d)
                        )
                        datatypes
                    )
                    ( concatMap
                        ( \d ->
                            className d
                              : append
                                (map fst (classParameters d))
                                ( append
                                    (concatMap predicateTypeNames (superclasses d))
                                    ( concatMap
                                        (\(n, ty) -> n : typeNames ty)
                                        (classMethods d)
                                    )
                                )
                        )
                        declarations
                    )
                )
            )
    runFreshFrom used (action base classes)

-- Same class/instance validation and Fresh reservation as the existing whole
-- program route, but stop before source evidence applications are expanded.
prepareScopedClassInventory ::
  Map String SType ->
  [String] ->
  Map String IntSet ->
  [IntSet] ->
  SProgram ->
  Either String ClassInventory
prepareScopedClassInventory externals instanceNames valueScopes instanceScopes original =
  withScopedClassInventory externals instanceNames valueScopes instanceScopes original freshPure

withScopedClassInventory ::
  forall a.
  Map String SType ->
  [String] ->
  Map String IntSet ->
  [IntSet] ->
  SProgram ->
  (ClassInventory -> Fresh a) ->
  Either String a
withScopedClassInventory externals instanceNames valueScopes =
  withClassScopes externals instanceNames (Dependency.NamedScopes valueScopes)

withClassScopes externals instanceNames valueScopes instanceScopes original action =
  withClassScopesAndImports
    M.empty
    externals
    instanceNames
    valueScopes
    instanceScopes
    original
    (\_ inventory -> action inventory)

withClassScopesAndImports conventions externals instanceNames valueScopes instanceScopes original action =
  withClassScopesAndImportsWithNewtypes S.empty conventions externals instanceNames valueScopes instanceScopes original action

withClassScopesAndImportsWithNewtypes = withClassScopesBy unrestrictedSupers

withClassScopesBy scopeOf = withClassFrontendBy scopeOf M.empty StrictInstances

withClassFrontend = withClassFrontendBy unrestrictedSupers

withClassFrontendBy scopeOf deps localFlags newtypes conventions externals instanceNames valueScopes instanceScopes original action =
  do
    surface <-
      Surface.lowerSurfaceWithNewtypes
        newtypes
        ( case original of
            SProgram ds body -> SClassProgram ds [] [] body
            _ -> original
        )
    case surface of
      SClassProgram ds declarations instances body ->
        withValidatedClassesIn
          True
          (Just (externals, instanceNames))
          S.empty
          M.empty
          (Just instanceScopes)
          ds
          declarations
          instances
          body
          ( \base classes -> do
              inventory <-
                prepareClassesInScopeWith
                  scopeOf
                  deps
                  localFlags
                  newtypes
                  (Just body)
                  (declaredHeaders body)
                  conventions
                  (Just (externals, instanceNames))
                  S.empty
                  valueScopes
                  (Just instanceScopes)
                  ds
                  instances
                  base
                  classes
              action body inventory
          )
      _ -> Left "source class inventory requires a class program"

implicitParameters :: SClassDecl -> SClassDecl
implicitParameters (SClassDecl name parameters supers methods) =
  SClassDecl
    name
    parameters
    supers
    ( map
        ( \(n, ty) ->
            ( n,
              quantify
                (map (\a -> (a, Star)) (K.withoutNames (freeType ty) (map fst parameters)))
                ty
            )
        )
        methods
    )

predicateTypeNames :: SPredicate -> [String]
predicateTypeNames pred = case pred of
  SPredicate n ts -> n : concatMap typeNames ts
  SQuantifiedPredicate vars ctx n ts ->
    append
      (map fst vars)
      (n : append (concatMap predicateTypeNames ctx) (concatMap typeNames ts))

typeNames :: SType -> [String]
typeNames root =
  let go revAcc work =
        case work of
          [] -> reverse revAcc
          ty : rest ->
            case ty of
              STVar n -> go (n : revAcc) rest
              SCon n ts -> go (n : revAcc) (append ts rest)
              SForall _ n a b -> go (n : revAcc) (a : b : rest)
              SArrow a b -> go revAcc (a : b : rest)
              STypeApp a b -> go revAcc (a : b : rest)
              SQualified ps t ->
                let pushPred pred stk = case pred of
                      SPredicate n ts -> STVar n : append ts stk
                      SQuantifiedPredicate _ _ _ _ -> append (map STVar (predicateTypeNames pred)) stk
                 in go revAcc (foldr pushPred (t : rest) ps)
              _ -> go revAcc rest
   in go [] [root]

separateName config stable prefix =
  case config of
    Nothing -> freshName prefix
    Just _ -> freshPure stable

-- Prepared class support is immutable; source bodies have not been lowered.
data ClassInventory
  = ClassInventory
      [DataDecl]
      DataEnv
      (Map String Info)
      (Dependency.ValueScopes [(EvidenceRole, String)])
      [(EvidenceRole, String)]
      (Map String (String, [String]))
      ClassSupports
      (Map String String)
      (Map String SType)

data ClassSupports
  = ClassSupports
      [(String, SAnnotation, SExpr)]
      (Maybe Dependency.GeneratedTable)
      (Dependency.ValueScopes [(EvidenceRole, V.Index Declaration)])
      (Map String [String])
      (Dependency.ValueScopes WantedScope)
      (IntMap DeferredMethod)
      (Set String)
      (Map String [([Int], [Int])])

data DeferredMethod
  = DeferredMethod
      [V.Index Declaration]
      [TermRef]
      (IntMap [String] -> Fresh (String, SAnnotation, SExpr))

hasDeferredMethod (ClassInventory _ _ _ _ _ _ (ClassSupports _ _ _ _ _ methods _ _) _ _) i = IM.member (V.toInt i) methods

deferredEdges (ClassInventory _ _ _ _ _ _ (ClassSupports _ _ _ _ _ methods _ _) _ _) i =
  case IM.lookup (V.toInt i) methods of
    Just (DeferredMethod peers candidates _) -> (I.fromList (map V.toInt peers), candidates)
    Nothing -> (I.empty, [])

supportDefinitions (ClassSupports defs _ _ _ _ _ _ _) = defs

inventoryDeclarations (ClassInventory _ _ _ _ _ _ (ClassSupports _ table _ _ _ _ _ _) _ _) = table

inventoryFunDeps (ClassInventory _ ds _ _ _ _ (ClassSupports _ _ _ _ _ _ _ deps) _ _) =
  if M.null deps then NoFunDeps else FunDepEnv ds deps []

inventoryNewtypes :: ClassInventory -> Set String
inventoryNewtypes (ClassInventory _ _ _ _ _ _ (ClassSupports _ _ _ _ _ _ newtypes _) _ _) = newtypes

withCheckedClassContracts read inventory = attachClassContracts True (\_ -> read) inventory

attachClassContracts checked reader inventory@(ClassInventory ds env infos scopes candidates methods supports names externals) =
  case Dependency.scopeContext scopes of
    Nothing -> inventory
    Just (Dependency.ClassContext table typed _) ->
      if typed && not checked
        then inventory
        else
          let context = Just (Dependency.ClassContext table checked (reader table))
           in ClassInventory ds env infos (Dependency.withScopeContext context scopes) candidates methods supports names externals

inventoryWantedScopes (ClassInventory _ _ _ scopes _ _ (ClassSupports _ _ _ _ wanted _ _ _) _ _) =
  Dependency.withScopeContext (Dependency.scopeContext scopes) wanted

-- Compatibility callers supply named schemes. Admit their finite map once.
withNamedClassContracts overloads protected =
  attachClassContracts
    False
    ( \table ->
        let bind acc key (_, classes) = case Dependency.generatedNameId table key of
              Nothing -> acc
              Just i ->
                IM.insert
                  (V.toInt i)
                  (classes, M.findWithDefault compareString False key protected)
                  acc
            facts = M.foldlWithKeyStrict bind IM.empty overloads
         in \i -> IM.lookup (V.toInt i) facts
    )

inventoryCandidateScopes (ClassInventory _ _ _ _ _ _ (ClassSupports _ _ scopes _ _ _ _ _) _ _) = scopes

inventoryCandidateIds inventory i = fromMaybe [] (Dependency.scopeAt (inventoryCandidateScopes inventory) i)

prepareClassesBody ::
  Maybe (Map String SType, [String]) ->
  Set String ->
  Map String IntSet ->
  Maybe [IntSet] ->
  [DataDecl] ->
  [SInstanceDecl] ->
  DataEnv ->
  [SClassDecl] ->
  Fresh ClassInventory
prepareClassesBody config imported indices = prepareClassesInScopes config imported (Dependency.NamedScopes indices)

prepareClassesInScopes = prepareClassesWithImports M.empty

-- Source and explicitly bound inputs share this declaration spine. Only
-- inspect top-level signatures. Nested copies, RHSs and display names do
-- not define a peer's calling convention.
declaredHeaders :: SExpr -> V.Index Declaration -> Maybe SType
declaredHeaders = sourceHeaders (\_ -> Nothing)

sourceHeaders expressionType expression =
  let add headers i (SAnnotation [] ty) = IM.insert (V.toInt i) ty headers
      add headers _ _ = headers
      expressionHeader headers i rhs = case expressionType rhs of
        Just ty -> if null (qualifiedClasses ty) then headers else IM.insert (V.toInt i) ty headers
        Nothing -> headers
      member headers (i, (_, mode, rhs)) = case mode of
        CheckRecursive annotation -> add headers i annotation
        InferRecursive -> expressionHeader headers i rhs
      visit headers term = case term of
        SDeclScope [i] (SLet _ rhs body) ->
          visit
            ( case rhs of
                SSignature _ annotation -> add headers i annotation
                _ -> expressionHeader headers i rhs
            )
            body
        SDeclScope ids (SLetRec members body) ->
          visit
            ( if length ids == length members
                then foldlStrict member headers (zip ids members)
                else headers
            )
            body
        _ -> headers
      headers = visit IM.empty expression
   in seq headers (\i -> IM.lookup (V.toInt i) headers)

prepareClassesWithImports = prepareClassesWithHeaders (\_ -> Nothing)

prepareClassesWithHeaders = prepareClassesWithHeadersAndNewtypes S.empty

prepareClassesWithHeadersAndNewtypes newtypes = prepareClassesInBody newtypes Nothing

-- Callers without a module graph retain the complete superclass tail.
unrestrictedSupers mask = (mask, \_ -> True)

prepareClassesInBody = prepareClassesInScope unrestrictedSupers

prepareClassesInScope scopeOf = prepareClassesInScopeWith scopeOf M.empty StrictInstances

prepareClassesInBodyWith = prepareClassesInScopeWith unrestrictedSupers

prepareClassesInScopeWith scopeOf deps localFlags newtypes bodyOpt signature conventions config imported valueIndices instanceIndices datatypes instances base classes =
  seq
    signature
    ( do
        entries <-
          mapM
            ( \declaration ->
                do
                  dict <-
                    separateName
                      config
                      ("Dict_" ++ className declaration)
                      ("Dict" ++ className declaration)
                  ctor <-
                    separateName
                      config
                      ("Make_" ++ className declaration)
                      ("Make" ++ className declaration)
                  methods <-
                    mapM
                      ( \(n, _) ->
                          do
                            selector <-
                              separateName config ("select_" ++ n) ("select" ++ className declaration)
                            freshPure (n, selector)
                      )
                      (classMethods declaration)
                  supers <-
                    mapM
                      ( \i ->
                          separateName
                            config
                            ("super_" ++ (className declaration ++ ("_" ++ showInt i)))
                            "superclass"
                      )
                      (range 0 (length (superclasses declaration) - 1))
                  freshPure (className declaration, Info declaration dict ctor methods supers)
            )
            classes
        let infos = M.fromList compareString entries
        freshLift (validateClassesWith deps base infos)
        dictionaries <-
          freshLift (traverseEither (\entry -> dictionaryDecl infos (snd entry)) entries)
        ds <- freshLift (D.validateDeclarations (append datatypes dictionaries))
        checkedInstances <- freshLift (validateOrigins ds infos deps config localFlags instances)
        freshLift (checkFunDepConsistency ds deps checkedInstances)
        freshLift (checkValidatedOverlapWith (Just ds) checkedInstances)
        names <-
          case config of
            Nothing -> mapM (\inst -> freshName "instanceDictionary") checkedInstances
            Just (_, ns) ->
              do
                freshLift
                  ( ensure
                      (length ns == length checkedInstances)
                      "separate instance identity count mismatch"
                  )
                freshPure ns
        let selectors =
              concatMap
                (\(cls, Info _ _ _ _ ns) -> map (\n -> (cls, (SuperclassEvidence, n))) ns)
                entries
            supers = map snd selectors
        let dictDeps =
              if M.null deps
                then M.empty
                else
                  M.fromList
                    compareString
                    (mapMaybe (\(cls, Info _ dict _ _ _) -> mapOptional (\fds -> (dict, fds)) (M.lookup compareString cls deps)) entries)
        let globalCandidates = append (map (\n -> (InstanceEvidence, n)) names) supers
        let externalSchemes =
              case config of
                Nothing -> M.empty
                Just (es, _) -> es
        let baseMethodEnv =
              M.union
                compareString
                (methodBindings imported False entries)
                (methodBindings imported True entries)
        let methodEnv = withImportedOverloads conventions externalSchemes baseMethodEnv
        selectorGroups <- mapFreshStrict (\entry -> selectorDefinitions infos (snd entry)) entries
        let ownedMethods =
              M.fromList
                Dependency.methodKeyCompare
                ( concatMap
                    ( \entry ->
                        map (\(n, spec) -> ((fst entry, n), spec)) (methodEntries entry)
                    )
                    entries
                )
            generation =
              classSlots
                valueIndices
                ( filter
                    (\n -> not (M.member compareString n externalSchemes))
                    (append (map (\(n, _, _) -> n) (concat selectorGroups)) names)
                )
                externalSchemes
                baseMethodEnv
                ownedMethods
        let context =
              mapOptional
                ( \table ->
                    let remember acc key ty = case Dependency.generatedImportId table key of
                          Nothing -> acc
                          Just i ->
                            let classes = importedClasses conventions key ty
                             in IM.insert (V.toInt i) (classes, managedType ty || elem eqString callStackPredicate classes) acc
                        facts = M.foldlWithKeyStrict remember IM.empty externalSchemes
                     in Dependency.ClassContext table False (\i -> IM.lookup (V.toInt i) facts)
                )
                generation
            restrict = case bodyOpt of
              Nothing -> \mask -> mask
              Just rootBody ->
                if null checkedInstances
                  then \mask -> mask
                  else
                    let activeMask = activeInstanceMaskWith externalSchemes entries checkedInstances names externalSchemes methodEnv generation context rootBody
                     in \mask -> I.intersection activeMask mask
            -- Use the defining module for all three views. Keep reachable
            -- selectors in declaration order, including unused parameters.
            select row =
              let (mask, visible) = scopeOf row
                  allowed = compose visible fst
                  tail = if all allowed selectors then Nothing else Just (map snd (filter allowed selectors))
               in (restrict mask, tail)
            selected = Dependency.mapScopes select valueIndices
            named (indices, tail) = selectCandidates names (fromMaybe supers tail) indices
            instanceScopes =
              case instanceIndices of
                Nothing -> replicate (length instances) globalCandidates
                Just scopes -> map (\mask -> selectCandidates names supers (restrict mask)) scopes
            -- Import contracts and declared source headers are available on
            -- the first pass. A deferred method adds solved source arities
            -- before its definition-site evidence is elaborated.
            methodContext inferred =
              mapOptional
                ( \(Dependency.ClassContext table _ imported) ->
                    Dependency.ClassContext
                      table
                      False
                      ( \i -> case imported i of
                          Just entry -> Just entry
                          Nothing -> case Dependency.lookupSourceScope valueIndices i of
                            Nothing -> Nothing
                            Just _ -> case signature i of
                              Just ty ->
                                let classes = qualifiedClasses ty
                                 in if null classes
                                      then Nothing
                                      else Just (classes, managedType ty)
                              Nothing ->
                                mapOptional
                                  (\classes -> (classes, elem eqString callStackPredicate classes))
                                  (IM.lookup (V.toInt i) inferred)
                      )
                )
                context
            valueScopes = Dependency.withScopeContext context (Dependency.mapScopes named selected)
            wantedScopes =
              Dependency.withScopeContext
                context
                ( Dependency.mapDefiningScopes
                    (\identity available -> wantedIn generation (mapOptional ModuleScope identity) available)
                    valueScopes
                )
        let instancesWithScopes = zip (range 0 (length names - 1)) (zip (zip names checkedInstances) instanceScopes)
            localInstancesWithScopes = filter (\(_, ((name, _), _)) -> not (M.member compareString name externalSchemes)) instancesWithScopes
            availableAt offset available =
              fromMaybe
                (wantedIn generation (Just (InstanceScope (V.fromInt offset))) available)
                (case instanceIndices of Nothing -> Nothing; Just _ -> Dependency.lookupInstanceScope wantedScopes offset)
            definition (offset, ((name, inst), available)) inferred =
              instanceDefinitionWithNewtypes
                newtypes
                (Dependency.withScopeContext (methodContext inferred) wantedScopes)
                ds
                infos
                methodEnv
                name
                inst
                (availableAt offset available)
            pending table entry@(offset, ((name, inst), available)) =
              let unknown i = isJust (Dependency.lookupSourceScope valueIndices i) && not (isJust (signature i))
                  bodies = map snd (instanceMethods inst)
                  peers = I.toAscList (I.fromList (map V.toInt (filter unknown (concatMap Dependency.expressionGlobalIds bodies))))
                  candidates = methodScopeReads wantedScopes (availableAt offset available) bodies
               in if null peers || M.member compareString name externalSchemes
                    then Nothing
                    else
                      mapOptional
                        (\i -> (V.toInt i, DeferredMethod (map V.fromInt peers) candidates (definition entry)))
                        (Dependency.generatedNameId table name)
            deferred = case generation of
              Nothing -> IM.empty
              Just table -> IM.fromList (mapMaybe (pending table) localInstancesWithScopes)
        freshLift (checkViaCycles newtypes ds classes (\name -> M.member compareString name externalSchemes) (map snd instancesWithScopes))
        definitions <- mapM (\entry -> definition entry IM.empty) localInstancesWithScopes
        let bindings =
              map
                ( \(n, annotation, rhs) ->
                    case annotation of
                      SAnnotation _ ty -> (n, annotation, SChecked ty rhs)
                )
                (append (concat selectorGroups) definitions)
        let localBindings =
              filter (\(n, _, _) -> not (M.member compareString n externalSchemes)) bindings
        let display =
              M.insert
                compareString
                "MLFStackEvidence"
                callStackPredicate
                ( M.fromList
                    compareString
                    (map (\(name, Info _ dict _ _ _) -> (dict, name)) entries)
                )
        candidateIds <- case generation of
          Nothing -> freshPure (Dependency.NamedScopes M.empty)
          Just table -> do
            pairs <-
              freshLift
                ( traverseEither
                    ( \(role, name) -> case Dependency.generatedNameId table name of
                        Nothing -> Left ("unbound class candidate: " ++ name)
                        Just i -> Right (name, (role, i))
                    )
                    globalCandidates
                )
            -- Resolve each candidate name once, retaining the same last-name
            -- role mapping. Every scope selects from these shared ID values.
            let ids = M.fromList compareString pairs
                instanceIds = map (\name -> M.get compareString name ids) names
                superId (_, name) = M.get compareString name ids
                selectValues = selectCandidateValues instanceIds (map superId supers)
                indexed (indices, tail) = case tail of
                  Nothing -> selectValues indices
                  Just chosen -> selectValueOrdinals 0 instanceIds (I.toList indices) (map superId chosen)
            freshPure
              ( Dependency.withScopeContext
                  context
                  (Dependency.mapScopes indexed selected)
              )
        freshPure
          ( ClassInventory
              (append datatypes dictionaries)
              ds
              infos
              valueScopes
              globalCandidates
              baseMethodEnv
              (ClassSupports localBindings generation candidateIds conventions wantedScopes deferred newtypes dictDeps)
              display
              externalSchemes
          )
    )

-- Pending sibling lists keep constructor depth and predicate width off
-- the host stack. Preserve head / premises / arguments source order.
data ActiveTypeWork = ActiveTypes [SType] | ActivePredicates [SPredicate]

activeTypeClasses :: [ActiveTypeWork] -> [String]
activeTypeClasses work =
  let walk acc pending = case pending of
        [] -> reverse acc
        ActiveTypes [] : rest -> walk acc rest
        ActivePredicates [] : rest -> walk acc rest
        ActiveTypes (ty : more) : rest ->
          let next = ActiveTypes more : rest
           in case ty of
                SArrow a b -> walk acc (ActiveTypes [a, b] : next)
                SCon _ ts -> walk acc (ActiveTypes ts : next)
                STypeApp f x -> walk acc (ActiveTypes [f, x] : next)
                SForall _ _ b t -> walk acc (ActiveTypes [b, t] : next)
                SQualified ps t -> walk acc (ActivePredicates ps : ActiveTypes [t] : next)
                _ -> walk acc next
        ActivePredicates (p : more) : rest ->
          let next = ActivePredicates more : rest
           in case p of
                SPredicate c ts -> walk (c : acc) (ActiveTypes ts : next)
                SQuantifiedPredicate _ ctx c ts ->
                  walk (c : acc) (ActivePredicates ctx : ActiveTypes ts : next)
   in walk [] work

predicateClasses :: SPredicate -> [String]
predicateClasses pred = activeTypeClasses [ActivePredicates [pred]]

typePredicates :: SType -> [String]
typePredicates ty = activeTypeClasses [ActiveTypes [ty]]

-- Imported schemes expose only their dictionary prefix. The arguments
-- of admitted predicates are ordinary types, never further contexts.
prefixPredicateClasses :: SPredicate -> [String]
prefixPredicateClasses predicate = case predicate of
  SPredicate c _ -> [c]
  SQuantifiedPredicate _ ctx c _ -> c : map predicateClassTag ctx

coversQuantifiedBinders :: Set String -> SType -> Bool
coversQuantifiedBinders vars root = case missingMonotypeBinders vars [root] of
  Nothing -> False
  Just missing -> S.null missing

quantifiedDictClasses :: Map String String -> SType -> Maybe [String]
quantifiedDictClasses dictToClass ty =
  let peelVars acc t = case t of
        SForall _ v SBottom b ->
          let acc' = v : acc
           in seq acc' (peelVars acc' b)
        SForall _ v (SBottomKind _) b ->
          let acc' = v : acc
           in seq acc' (peelVars acc' b)
        _ -> (reverse acc, t)
      peelArrows acc t = case t of
        SArrow a b ->
          let acc' = a : acc
           in seq acc' (peelArrows acc' b)
        _ -> (reverse acc, t)
      dictClassOf required t = case t of
        SCon d ts -> case M.lookup compareString d dictToClass of
          Nothing -> Nothing
          Just c ->
            if eqString d "MLFCallStack"
              || eqString d "MLFStackEvidence"
              || eqString c callStackPredicate
              || eqString c "HasCallStack"
              || null ts
              || not (coversQuantifiedBinders required t)
              then Nothing
              else Just c
        _ -> Nothing
      collectDicts revAcc xs = case xs of
        [] -> Just (reverse revAcc)
        x : more -> case dictClassOf S.empty x of
          Nothing -> Nothing
          Just c ->
            let acc' = c : revAcc
             in seq acc' (collectDicts acc' more)
      peeled = peelVars [] ty
      vars = fst peeled
      body = snd peeled
      varSet = S.fromList compareString vars
   in if null vars || not (null (drop maxQuantifiedBinders vars)) || S.size varSet /= length vars
        then Nothing
        else case peelArrows [] body of
          (premises, headTy) ->
            if not (null (drop maxQuantifiedPremises premises))
              then Nothing
              else case dictClassOf varSet headTy of
                Nothing -> Nothing
                Just headCls -> case collectDicts [] premises of
                  Nothing -> Nothing
                  Just premClss -> Just (headCls : premClss)

-- Follow a result variable in its defining scope, just as the import ABI does.
boundedPrefixClasses :: Map String String -> SType -> [String]
boundedPrefixClasses dictToClass root =
  let go bounds ty = case ty of
        SForall _ v bound body ->
          let bounds' = M.insert compareString v (SPrefixBound bound bounds) bounds
           in seq bounds' (go bounds' body)
        STVar v -> case M.lookup compareString v bounds of
          Nothing -> []
          Just (SPrefixBound definition outer) -> go outer definition
        SQualified ps body -> append (concatMap prefixPredicateClasses ps) (go bounds body)
        SArrow domain result -> case domain of
          SCon d [] -> if eqString d "MLFStackEvidence" then callStackPredicate : go bounds result else []
          SCon d ts ->
            if eqString d "MLFCallStack" || eqString d "MLFStackEvidence"
              then []
              else case M.lookup compareString d dictToClass of
                Just c -> c : go bounds result
                Nothing -> []
          SForall _ _ _ _ -> case quantifiedDictClasses dictToClass domain of
            Just clss -> append clss (go bounds result)
            Nothing -> []
          _ -> []
        _ -> []
   in go M.empty root

addActiveClasses :: Set String -> [String] -> Set String
addActiveClasses acc xs = seq acc (foldlStrict (\set item -> S.insert compareString item set) acc xs)

annPredicates :: SAnnotation -> [String]
annPredicates (SAnnotation _ ty) = typePredicates ty

maybeAnnPredicates :: Maybe SAnnotation -> [String]
maybeAnnPredicates ann = case ann of Nothing -> []; Just a -> annPredicates a

modePredicates :: RecursiveMode -> [String]
modePredicates mode = case mode of InferRecursive -> []; CheckRecursive a -> annPredicates a

activePatternClasses :: (String -> [String]) -> (TermRef -> [String]) -> SPattern -> [String]
activePatternClasses varClasses refClasses =
  let patternClasses pat = case pat of
        SOverloadedStringPattern _ eqName fromName -> append (varClasses eqName) (varClasses fromName)
        SIndexedStringPattern _ eqRef fromRef -> append (refClasses eqRef) (refClasses fromRef)
        SAnnotatedPattern _ a -> annPredicates a
        SLocalAnnotatedPattern _ a -> annPredicates a
        SAsPattern _ inner -> patternClasses inner
        SLocalAsPattern _ inner -> patternClasses inner
        SLazyPattern inner -> patternClasses inner
        SNestedPattern _ ps -> concatMap patternClasses ps
        SInfixPatternChain first items -> append (patternClasses first) (concatMap (\(_, p) -> patternClasses p) items)
        SRecordPattern _ fields -> concatMap (\(_, p) -> patternClasses p) fields
        _ -> []
   in patternClasses

closeActiveClasses :: [(String, Info)] -> [SInstanceDecl] -> Set String -> Set String
closeActiveClasses entries checkedInstances =
  let closeStep current =
        let afterSupers =
              foldlStrict
                ( \acc (cls, Info decl _ _ _ _) ->
                    if S.member compareString cls acc
                      then
                        let acc1 = foldlStrict (\s p -> addActiveClasses s (predicateClasses p)) acc (superclasses decl)
                         in addActiveClasses acc1 (concatMap (\(_, ty) -> typePredicates ty) (classMethods decl))
                      else acc
                )
                current
                entries
            afterInsts =
              foldlStrict
                ( \acc inst ->
                    if S.member compareString (instanceClass inst) acc
                      then foldlStrict (\s p -> addActiveClasses s (predicateClasses p)) acc (instanceContext inst)
                      else acc
                )
                afterSupers
                checkedInstances
         in if S.size afterInsts == S.size current then current else closeStep afterInsts
   in closeStep

walkActiveClasses ::
  Map String String ->
  (String -> [String]) ->
  (V.Index Declaration -> String -> [String]) ->
  Set String ->
  [SExpr] ->
  Set String
walkActiveClasses dictToClass varClasses slotClasses =
  let refClasses ref = case ref of
        LexicalRef n -> varClasses n
        DeclRef i n -> slotClasses i n
        LocalRef _ -> []
      patternClasses = activePatternClasses varClasses refClasses
      walk acc pending =
        seq
          acc
          ( case pending of
              [] -> acc
              expr : rest -> case expr of
                SVar n -> walk (addActiveClasses acc (varClasses n)) rest
                SGlobal i n -> walk (addActiveClasses acc (slotClasses i n)) rest
                SApp a b -> walk acc (a : b : rest)
                SLet _ a b -> walk acc (a : b : rest)
                SLocalLet _ a b -> walk acc (a : b : rest)
                SLam _ ann b -> walk (addActiveClasses acc (maybeAnnPredicates ann)) (b : rest)
                SLocalLambda _ ann b -> walk (addActiveClasses acc (maybeAnnPredicates ann)) (b : rest)
                SAnn b ann -> walk (addActiveClasses acc (annPredicates ann)) (b : rest)
                SSignature b ann -> walk (addActiveClasses acc (annPredicates ann)) (b : rest)
                SChecked ty b -> walk (addActiveClasses acc (typePredicates ty)) (b : rest)
                SLetRec defs b ->
                  let acc1 = foldlStrict (\s (_, mode, _) -> addActiveClasses s (modePredicates mode)) acc defs
                      next = foldr (\(_, _, rhs) tl -> rhs : tl) (b : rest) defs
                   in walk acc1 next
                SLocalRec defs b ->
                  let acc1 = foldlStrict (\s (_, mode, _) -> addActiveClasses s (modePredicates mode)) acc defs
                      next = foldr (\(_, _, rhs) tl -> rhs : tl) (b : rest) defs
                   in walk acc1 next
                SCase subj alts ->
                  let acc1 = foldlStrict (\s (SAlternative p _) -> addActiveClasses s (patternClasses p)) acc alts
                      next = foldr (\(SAlternative _ b) tl -> b : tl) rest alts
                   in walk acc1 (subj : next)
                SEquations rows ->
                  let acc1 = foldlStrict (\s (ps, _) -> addActiveClasses s (concatMap patternClasses ps)) acc rows
                      next = foldr (\(_, b) tl -> b : tl) rest rows
                   in walk acc1 next
                SWanted dict _ -> walk (case M.lookup compareString dict dictToClass of Just c -> S.insert compareString c acc; Nothing -> acc) rest
                SWantedRefs dict _ -> walk (case M.lookup compareString dict dictToClass of Just c -> S.insert compareString c acc; Nothing -> acc) rest
                SWantedScope dict _ -> walk (case M.lookup compareString dict dictToClass of Just c -> S.insert compareString c acc; Nothing -> acc) rest
                SApplyDictionaries fn dicts ->
                  let acc1 = addActiveClasses acc (refClasses fn)
                      acc2 = foldlStrict (\s d -> case M.lookup compareString d dictToClass of Just c -> S.insert compareString c s; Nothing -> s) acc1 dicts
                   in walk acc2 rest
                SSharedBind pat a c m f -> walk (addActiveClasses acc (patternClasses pat)) (a : c : m : f : rest)
                SDo stmts b ->
                  let acc0 = if null stmts then acc else addActiveClasses acc (append (varClasses ">>=") (append (varClasses ">>") (append (varClasses "return") (varClasses "fail"))))
                      step (s, stk) stmt = case stmt of
                        SDoBind pat e ->
                          let s' = addActiveClasses s (patternClasses pat)
                           in seq s' (s', e : stk)
                        SDoThen e -> seq s (s, e : stk)
                        SDoLet _ ann e ->
                          let s' = addActiveClasses s (maybeAnnPredicates ann)
                           in seq s' (s', e : stk)
                        SDoLetRec defs ->
                          let s' = foldlStrict (\t (_, mode, _) -> addActiveClasses t (modePredicates mode)) s defs
                           in seq s' (s', foldr (\(_, _, rhs) tl -> rhs : tl) stk defs)
                   in seq acc0 (case foldlStrict step (acc0, b : rest) stmts of (nextAcc, nextPending) -> walk nextAcc nextPending)
                SInfixChain a items ->
                  let acc1 = foldlStrict (\s (SInfixItem op _ _, _) -> addActiveClasses s (varClasses op)) acc items
                   in walk acc1 (a : foldr (\(_, rhs) tl -> rhs : tl) rest items)
                SLeftSection a (SInfixItem op _ _) -> walk (addActiveClasses acc (varClasses op)) (a : rest)
                SRightSection (SInfixItem op _ _) a -> walk (addActiveClasses acc (varClasses op)) (a : rest)
                SUnaryNeg a -> walk acc (a : rest)
                SRecordConstruct _ fields -> walk acc (foldr (\(_, e) tl -> e : tl) rest fields)
                SRecordUpdate a fields -> walk acc (a : foldr (\(_, e) tl -> e : tl) rest fields)
                SGuard c b f -> walk acc (c : b : f : rest)
                SBindDictionaries _ b -> walk acc (b : rest)
                SGivenScope _ b -> walk acc (b : rest)
                SDeclScope _ b -> walk acc (b : rest)
                SSourceDefinition b -> walk acc (b : rest)
                SCallSite _ _ b -> walk acc (b : rest)
                SFixityScope _ b -> walk acc (b : rest)
                _ -> walk acc rest
          )
   in walk

-- Sound over-approximation of classes reachable from this crate's body and
-- local instances. Dropping instances of unreferenced classes prevents
-- stdlib growth from inflating every group's candidate environment.
activeInstanceMask ::
  forall a b.
  [(String, Info)] ->
  [SInstanceDecl] ->
  [String] ->
  Map String a ->
  Map String (b, [String]) ->
  Maybe Dependency.GeneratedTable ->
  Maybe Dependency.ClassContext ->
  SExpr ->
  IntSet
activeInstanceMask entries checkedInstances names externalSchemes methodEnv generation context rootBody =
  activeInstanceMaskWith
    M.empty
    entries
    checkedInstances
    names
    (M.map (\_ -> SBottom) externalSchemes)
    (M.map (\pair -> ("", snd pair)) methodEnv)
    generation
    context
    rootBody

activeInstanceMaskWith ::
  Map String SType ->
  [(String, Info)] ->
  [SInstanceDecl] ->
  [String] ->
  Map String SType ->
  Map String (String, [String]) ->
  Maybe Dependency.GeneratedTable ->
  Maybe Dependency.ClassContext ->
  SExpr ->
  IntSet
activeInstanceMaskWith externalTypeMap entries checkedInstances names externalSchemes methodEnv generation context rootBody =
  let dictToClass = M.fromList compareString (map (\(cls, Info _ dict _ _ _) -> (dict, cls)) entries)
      extClassMap = M.map (boundedPrefixClasses dictToClass) externalTypeMap
      varClasses name =
        let fromMethod = case M.lookup compareString name methodEnv of
              Just (_, cs) -> cs
              Nothing -> []
            fromExt = M.findWithDefault compareString [] name extClassMap
         in if null fromExt then fromMethod else append fromMethod fromExt
      slotClasses i name =
        let fromName = varClasses name
            fromSym = case generation of
              Just table ->
                let bySym = varClasses (Dependency.symbolName (Dependency.generatedSymbols table) i)
                    bySel = case Dependency.selectorEntry table i of
                      Just (_, cs) -> cs
                      Nothing -> []
                 in append bySym bySel
              Nothing -> []
            fromCtx = case context of
              Just (Dependency.ClassContext _ _ read) -> case read i of
                Just (cs, _) -> cs
                Nothing -> []
              Nothing -> []
         in append fromName (append fromSym fromCtx)
      walk = walkActiveClasses dictToClass varClasses slotClasses
      localSeeds =
        foldlStrict
          ( \acc (name, inst) ->
              if M.member compareString name externalSchemes
                then acc
                else
                  let acc1 = addActiveClasses (S.insert compareString (instanceClass inst) acc) (concatMap typePredicates (instanceHead inst))
                      acc2 = foldlStrict (\s p -> addActiveClasses s (predicateClasses p)) acc1 (instanceContext inst)
                   in walk acc2 (map snd (instanceMethods inst))
          )
          S.empty
          (zip names checkedInstances)
      initialActive = walk localSeeds [rootBody]
      active = closeActiveClasses entries checkedInstances initialActive
   in I.fromList
        ( mapMaybe
            ( \(idx, inst) ->
                if S.member compareString (instanceClass inst) active then Just idx else Nothing
            )
            (zip (range 0 (length checkedInstances - 1)) checkedInstances)
        )

lowerClassesBody ::
  Maybe (Map String SType, [String]) ->
  Set String ->
  Dependency.ValueScopes IntSet ->
  Maybe [IntSet] ->
  [DataDecl] ->
  [SInstanceDecl] ->
  SExpr ->
  DataEnv ->
  [SClassDecl] ->
  Fresh (SProgram, Map String String)
lowerClassesBody = lowerClassesBodyWithImports M.empty

lowerClassesBodyWithImports = lowerClassesBodyWithChecks M.empty StrictInstances

lowerClassesBodyWithChecks deps checks conventions config imported valueIndices instanceIndices datatypes instances body base classes =
  do
    inventory <-
      prepareClassesInBodyWith
        deps
        checks
        S.empty
        (Just body)
        (declaredHeaders body)
        conventions
        config
        imported
        valueIndices
        instanceIndices
        datatypes
        instances
        base
        classes
    finishClassesBody inventory body

finishClassesBody ::
  ClassInventory ->
  SExpr ->
  Fresh (SProgram, Map String String)
finishClassesBody
  ( ClassInventory
      datatypes
      ds
      infos
      valueScopes
      globalCandidates
      baseMethodEnv
      (ClassSupports originalBindings generation _ conventions wantedScopes deferred _ _)
      display
      externalSchemes
    )
  body =
    do
      let methodEnv = withImportedOverloads conventions externalSchemes baseMethodEnv
      let available = wantedIn generation (Just GlobalScope) globalCandidates
      (planned, plan, frames) <- prepareQualified Nothing wantedScopes ds infos methodEnv available body
      (expression, wants) <- renderWithWants False infos planned plan frames
      let top = qualifiedTopBindings planned
          headers = sourceHeaders (sourceDeclaredType Nothing) body
          learn i = case headers i of
            Just ty ->
              let classes = qualifiedClasses ty
               in if null classes then inferred i else Right classes
            Nothing -> inferred i
          inferred i = do
            rhs <- case M.lookup compareRef (DeclRef i "") top of
              Nothing -> Left "inferred method peer lacks a source binding"
              Just value -> Right value
            slots <- Q.slotsAt plan (qualifiedNode rhs)
            classes <- traverseEither (Q.slotClass plan) slots
            Right classes
      localBindings <- case generation of
        Just table ->
          if IM.size deferred == 0
            then freshPure originalBindings
            else
              mapM (\(i, row) -> finishMethod deferred learn i row) (zip (Dependency.generatedSlots table) originalBindings)
        Nothing -> freshPure originalBindings
      let result = closePlannedWants infos (wantedIn generation (Just GlobalScope) globalCandidates) wants expression
      let inner =
            if null localBindings
              then result
              else
                let group = SLetRec (map (\(name, annotation, rhs) -> (name, CheckRecursive annotation, rhs)) localBindings) result
                 in case generation of
                      Nothing -> group
                      Just table -> SDeclScope (Dependency.generatedSlots table) group
      externalBindings <-
        mapM
          ( \(n, ty) ->
              do
                translated <- freshLift (translateRigidScheme ds infos ty)
                freshPure
                  ( n,
                    CheckRecursive (SAnnotation [] translated),
                    SChecked
                      translated
                      (SApp (SPrimitive PPanic) (SStringLit "unlinked module parameter"))
                  )
          )
          (M.toList externalSchemes)
      let output = wrapImports generation externalBindings inner
      freshPure (SProgram datatypes output, display)

-- A demand can be abstracted in one copied helper and instantiated at a
-- different binding. Retain the candidates of the instance and its actual
-- binding scopes until class lowering supplies the concrete evidence reads.
methodScopeReads scopes initial bodies =
  let choices scope = Dependency.valueOccurrences True False (wantedHole scope "")
      visit ids term =
        let nested = visit []
            binding ref rhs = case ref of
              LocalRef _ -> Nothing
              DeclRef i _ -> mapOptional choices (Dependency.lookupSourceScope scopes i)
              LexicalRef name -> if copiedBinding rhs then mapOptional choices (Dependency.lookupScope name scopes) else Nothing
            definition ref rhs = append (fromMaybe [] (binding ref rhs)) (nested rhs)
         in case term of
              SDeclScope slots body -> visit slots body
              SLet n rhs body -> append (definition (scopedBinder ids n) rhs) (nested body)
              SLocalLet binder rhs body ->
                append
                  ( definition
                      ( case ids of
                          [i] -> DeclRef i (binderSpelling binder)
                          _ -> LocalRef binder
                      )
                      rhs
                  )
                  (nested body)
              SLetRec members body ->
                let refs =
                      if null ids
                        then map (\(n, _, _) -> LexicalRef n) members
                        else
                          zipWith (\i (n, _, _) -> DeclRef i n) ids members
                 in append (concat (zipWith (\ref (_, _, rhs) -> definition ref rhs) refs members)) (nested body)
              SLocalRec members body ->
                let refs =
                      if null ids
                        then map (\(b, _, _) -> LocalRef b) members
                        else
                          zipWith (\i (b, _, _) -> DeclRef i (binderSpelling b)) ids members
                 in append (concat (zipWith (\ref (_, _, rhs) -> definition ref rhs) refs members)) (nested body)
              SSourceDefinition body -> nested body
              SCallSite _ _ body -> nested body
              SLam _ _ body -> nested body
              SLocalLambda _ _ body -> nested body
              SBindDictionaries _ body -> nested body
              SGivenScope _ body -> nested body
              SChecked _ body -> nested body
              SApp f x -> append (nested f) (nested x)
              SAnn body _ -> nested body
              SSignature body _ -> nested body
              SCase value arms -> append (nested value) (concatMap (\(SAlternative _ rhs) -> nested rhs) arms)
              SEquations rows -> concatMap (\(_, rhs) -> nested rhs) rows
              SSharedBind _ action body method failure -> concatMap nested [action, body, method, failure]
              SInfixChain first items -> append (nested first) (concatMap (\(_, rhs) -> nested rhs) items)
              SLeftSection e _ -> nested e
              SRightSection _ e -> nested e
              SUnaryNeg e -> nested e
              SRecordConstruct _ fields -> concatMap (\(_, e) -> nested e) fields
              SRecordUpdate e fields -> append (nested e) (concatMap (\(_, v) -> nested v) fields)
              SGuard cond body fallback -> concatMap nested [cond, body, fallback]
              SGuardFail -> []
              SFixityScope _ body -> nested body
              SDo _ _ -> nested (Desugar.desugarDo term)
              _ -> []
   in append (choices initial) (concatMap (visit []) bodies)

finishMethod deferred read owner row@(spelling, _, _) = case IM.lookup (V.toInt owner) deferred of
  Just (DeferredMethod peers _ build) -> do
    entries <- freshLift (traverseEither (\i -> mapEither (V.toInt i,) (read i)) peers)
    if any (\entry -> not (null (snd entry))) entries
      then do
        (_, annotation@(SAnnotation _ ty), rhs) <- build (IM.fromList entries)
        freshPure (spelling, annotation, SChecked ty rhs)
      else freshPure row
  Nothing -> freshPure row

prepareMethodRows inventory local rows = case inventory of
  ClassInventory _ _ _ scopes _ _ (ClassSupports _ _ _ _ _ deferred _ _) _ _ ->
    let read i = case IM.lookup (V.toInt i) local of
          Just classes -> Right classes
          Nothing -> case Dependency.scopeContract scopes i of
            Just entry -> Right (fst entry)
            Nothing -> Left "inferred method peer lacks a source convention"
        prepare (owner, row@(name, annotation, body)) =
          if not (IM.member (V.toInt owner) deferred)
            then freshPure row
            else case annotation of
              Just signature -> do
                (n, a, rhs) <- finishMethod deferred read owner (name, signature, body)
                freshPure (n, Just a, rhs)
              Nothing -> freshFail "generated method lacks a signature"
     in mapM prepare rows

-- Narrow source-root seam. Eligibility/SCC ownership is supplied separately
-- by the source scheduler; this function records rather than guesses slots.
data SourceRootLowering
  = SourceRootLowering
      SExpr
      [(String, String, String)]
      [(EvidenceRole, String)]
      Bool

lowerUnsignedSourceRoot ::
  ClassInventory ->
  Map String SType ->
  String ->
  SExpr ->
  Fresh SourceRootLowering
lowerUnsignedSourceRoot inventory externals name original =
  lowerUnsignedSourceRootWithOverloads
    inventory
    (withExternalOverloads externals M.empty)
    name
    original

-- Explicit finalized overload order and checked target types travel together
-- in the scheduler. This stage needs only the former; inference consumes the
-- latter directly without guessing qualifications from dictionary arrows.
lowerUnsignedSourceRootWithOverloads ::
  ClassInventory ->
  Map String (String, [String]) ->
  String ->
  SExpr ->
  Fresh SourceRootLowering
lowerUnsignedSourceRootWithOverloads inventory overloads name original =
  lowerUnsignedSourceRootProtected inventory overloads M.empty name original

lowerUnsignedSourceRootProtected ::
  ClassInventory ->
  Map String (String, [String]) ->
  Map String Bool ->
  String ->
  SExpr ->
  Fresh SourceRootLowering
lowerUnsignedSourceRootProtected =
  lowerUnsignedSourceRootUsingNames
    (\_ _ environment suffix -> sourceEnvironmentNames environment suffix)

-- File-owned callers start Fresh with the original plan reservation plus
-- every current contract key. Their overload targets are exactly those keys.
lowerUnsignedSourceRootProtectedOwned ::
  ClassInventory ->
  Map String (String, [String]) ->
  Map String Bool ->
  String ->
  SExpr ->
  Fresh SourceRootLowering
lowerUnsignedSourceRootProtectedOwned = lowerUnsignedSourceRootUsingNames sourceOwnedEnvironmentNames

lowerUnsignedSourceRootUsingNames environmentNames = lowerUnsignedRootAt environmentNames Nothing

lowerUnsignedRootAt = lowerUnsignedRootReading (Dependency.valueOccurrences True False)

lowerUnsignedRootReading = lowerUnsignedRootWithDuplicates (\_ -> Nothing)

lowerUnsignedRootDirect = lowerUnsignedRootUsing True (\_ -> Nothing)

lowerUnsignedRootWithDuplicates = lowerUnsignedRootUsing False

-- Lower a standalone source RHS once, in its own surface name supply.
-- Attaching checked contracts changes the scopes but neither the data
-- environment nor the set of newtypes.
lowerSourceRhs :: ClassInventory -> SExpr -> Either String SExpr
lowerSourceRhs inventory@(ClassInventory _ ds _ _ _ _ _ _ _) =
  Surface.lowerExpressionWithNewtypes (inventoryNewtypes inventory) ds

lowerUnsignedRootUsing directLocal duplicates references environmentNames owner inventory overloads protected name original =
  lowerPreparedRoot directLocal duplicates references environmentNames owner inventory overloads protected name (lowerSourceRhs inventory original)

lowerPreparedRoot
  directLocal
  duplicates
  references
  environmentNames
  owner
  inventory@(ClassInventory _ ds infos valueScopes _ baseMethodEnv _ _ _)
  overloads
  protected
  name
  normalized =
    do
      body <- freshLift normalized
      candidates <-
        freshLift
          ( case (case owner of Nothing -> Dependency.lookupScope name valueScopes; Just i -> Dependency.scopeAt valueScopes i) of
              Nothing -> Left "source root has no authenticated definition scope"
              Just available -> Right available
          )
      let environment = M.union compareString overloads baseMethodEnv
      reserveSourceNames
        ( name
            : append
              (Desugar.allNames body)
              (environmentNames overloads baseMethodEnv environment (map snd candidates))
        )
      let usesManaged = protectedReading references valueScopes environment protected body
      when (directLocal && usesManaged) (freshFail "local evidence trial skips managed roots")
      let wanted = inventoryWantedScopes inventory
          available = case owner of Nothing -> Dependency.lookupScope name wanted; Just i -> Dependency.scopeAt wanted i
      let ordinary = not usesManaged && ordinaryRecursiveSource (name, Nothing, body)
          groups = if ordinary then duplicates else (\_ -> Nothing)
          -- A file-issued definition scope owns the lexical bindings in
          -- this unsigned body. Their planner checks each retained slot
          -- before rendering a grouped dictionary prefix.
          owned = isJust owner && ordinary
      lowered <-
        lowerExprUsing
          directLocal
          owned
          groups
          Nothing
          (Dependency.nestedScopes wanted)
          ds
          infos
          environment
          (fromMaybe (wantedScope valueScopes candidates) available)
          body
      case lowered of
        (rhs, wanted) -> do
          labels <-
            mapFreshStrict
              ( \(binder, classIdentity) ->
                  if eqString classIdentity quantifiedClassToken
                    then freshPure (binder, classIdentity, quantifiedClassToken)
                    else do
                      info <- freshLift (lookupInfo infos classIdentity)
                      case info of
                        Info _ dictionaryIdentity _ _ _ ->
                          freshPure (binder, classIdentity, dictionaryIdentity)
              )
              wanted
          freshPure
            ( SourceRootLowering
                (foldlStrict (\rest (binder, _) -> SLam binder Nothing rest) rhs (reverse wanted))
                labels
                candidates
                usesManaged
            )

-- Every fallback keeps the real lexical value-SCC structure. Source contract
-- slots come from this exact solved planner, not dictionary-arrow inspection.
lowerSourceGroupUnchanged ::
  ClassInventory ->
  Map String (String, [String]) ->
  Map String Bool ->
  [(String, Maybe SAnnotation, SExpr)] ->
  Fresh (SExpr, [(String, [String], Bool)])
lowerSourceGroupUnchanged =
  lowerSourceGroupUsingNames
    (\_ _ environment suffix -> sourceEnvironmentNames environment suffix)

lowerSourceGroupUnchangedOwned ::
  ClassInventory ->
  Map String (String, [String]) ->
  Map String Bool ->
  [(String, Maybe SAnnotation, SExpr)] ->
  Fresh (SExpr, [(String, [String], Bool)])
lowerSourceGroupUnchangedOwned = lowerSourceGroupUsingNames sourceOwnedEnvironmentNames

lowerSourceGroupUsingNames environmentNames = lowerSourceGroupUsingSlots environmentNames Nothing

lowerSourceGroupDirect = lowerSourceGroupWithMode True

lowerSourceGroupUsingSlots = lowerSourceGroupWithMode False

lowerSourceGroupWithMode directLocal environmentNames declaredSlots inventory overloads protected members =
  lowerPreparedGroup directLocal environmentNames declaredSlots inventory overloads protected (map (\member@(_, _, rhs) -> (member, lowerSourceRhs inventory rhs)) members)

lowerPreparedGroup directLocal environmentNames declaredSlots inventory overloads protected inputs =
  case inventory of
    ClassInventory _ ds infos valueScopes candidates methods _ _ _ -> do
      let members = map fst inputs
      (owners, original) <-
        freshLift
          ( case Dependency.scopeGeneration valueScopes of
              Nothing -> do
                original <- Surface.bindValues members (SConstructor "()")
                traverseEither
                  ( \(name, _, _) ->
                      ensure
                        (isJust (Dependency.lookupScope name valueScopes))
                        "source group member has no authenticated definition scope"
                  )
                  members
                Right (map (compose LexicalRef Surface.valueName) members, original)
              Just table -> do
                slots <- case declaredSlots of
                  Just ids -> do
                    ensure (length ids == length members) "source group declaration count mismatch"
                    Right ids
                  Nothing ->
                    traverseEither
                      ( \member -> case Dependency.generatedNameId table (Surface.valueName member) of
                          Nothing -> Left "source group member has no authenticated definition scope"
                          Just i -> Right i
                      )
                      members
                traverseEither
                  ( \i ->
                      ensure
                        (isJust (Dependency.lookupSourceScope valueScopes i))
                        "source group member has no authenticated definition scope"
                  )
                  slots
                let owned = zip slots members
                original <- Surface.bindIndexedMembers owned (SConstructor "()")
                Right (map (\(i, m) -> DeclRef i (Surface.valueName m)) owned, original)
          )
      surface <- freshLift (Surface.lowerExpressionWithNewtypes (inventoryNewtypes inventory) ds original)
      let environment = M.union compareString overloads methods
      let declared =
            M.fromList
              compareString
              ( map
                  ( \(name, annotation, rhs) ->
                      (name, (name, sourceDeclaredClasses annotation rhs))
                  )
                  members
              )
      protection <-
        freshLift
          ( traverseEither
              ( \((_, annotation, _), standalone) -> do
                  normalized <- standalone
                  Right
                    ( ( case annotation of
                          Just (SAnnotation _ ty) -> managedType ty
                          Nothing -> False
                      )
                        || protectedInScopes valueScopes (M.union compareString declared environment) protected normalized
                    )
              )
              inputs
          )
      let groupProtected = any (\flag -> flag) protection
      when (directLocal && groupProtected) (freshFail "local evidence trial skips managed groups")
      reserveSourceNames
        ( append
            (Desugar.allNames surface)
            (environmentNames overloads methods environment (map snd candidates))
        )
      planned <-
        prepareForLowering
          True
          directLocal
          (\_ -> Nothing)
          Nothing
          (inventoryWantedScopes inventory)
          ds
          infos
          environment
          (wantedIn (Dependency.scopeGeneration valueScopes) (Just GlobalScope) candidates)
          surface
      let expression = case planned of
            NoOrdinaryEvidence e -> e
            PlannedEvidence e _ _ -> e
      wants <- freshLift (case planned of NoOrdinaryEvidence _ -> Right []; PlannedEvidence _ plan _ -> Q.slotsAt plan (qualifiedNode expression))
      freshLift (ensure (null wants) "source group leaked ordinary obligations")
      let bindings = qualifiedTopBindings expression
      contracts <-
        mapFreshStrict
          ( \(owner, (name, annotation, rhs)) -> do
              value <-
                freshLift
                  ( case M.lookup compareRef owner bindings of
                      Nothing -> Left ("source planner lost top-level binding: " ++ name)
                      Just result -> Right result
                  )
              let explicit = sourceDeclaredClasses annotation rhs
              classes <-
                if null explicit
                  then case planned of
                    NoOrdinaryEvidence _ -> freshPure []
                    PlannedEvidence _ plan _ -> do
                      slots <- freshLift (Q.slotsAt plan (qualifiedNode value))
                      freshLift (traverseEither (Q.slotClass plan) slots)
                  else freshPure explicit
              freshPure (name, classes, if explicitUnmanagedSignature annotation then False else groupProtected)
          )
          (zip owners members)
      case planned of
        NoOrdinaryEvidence _ -> freshPure (collapseZeroSeedExpr expression, contracts)
        PlannedEvidence _ plan frames -> do
          let eligible = case (declaredSlots, members) of
                (Just [slot], [(_, Nothing, rhs)]) -> if groupProtected || copiedBinding rhs then Nothing else Just slot
                _ -> Nothing
              ordinaryOwners = case declaredSlots of
                Just _ -> not groupProtected && all ordinaryRecursiveSource members
                Nothing -> False
          body <- renderFileQualifiedWith ordinaryOwners plan frames infos eligible expression
          marked <- case declaredSlots of
            Just slots ->
              if length slots < 2 || not ordinaryOwners
                then freshPure body
                else freshLift (markFileRecursiveEvidence plan slots expression body)
            Nothing -> freshPure body
          freshPure (marked, contracts)

-- Declaration and qualified expression interfaces are source-issued facts.
-- Only provenance/location wrappers are peeled; no target type is inspected.
sourceDeclaredClasses :: Maybe SAnnotation -> SExpr -> [String]
sourceDeclaredClasses annotation rhs = case sourceDeclaredType annotation rhs of
  Just ty -> qualifiedClasses ty
  Nothing -> []

sourceDeclaredType :: Maybe SAnnotation -> SExpr -> Maybe SType
sourceDeclaredType annotation rhs = case annotation of
  Just (SAnnotation [] ty) -> Just ty
  Just _ -> Nothing
  Nothing -> case rhs of
    SSourceDefinition body -> sourceDeclaredType Nothing body
    SCallSite name _ body ->
      -- A managed expression signature is a use: its managed argument is
      -- supplied at this location and ordinary demands still propagate.
      if eqString name "an expression type signature" && managedAnnotation body
        then Nothing
        else sourceDeclaredType Nothing body
    SAnn _ (SAnnotation [] ty) -> Just ty
    SSignature _ (SAnnotation [] ty) -> Just ty
    _ -> Nothing

qualifiedTopBindings :: QualifiedExpr -> Map TermRef QualifiedExpr
qualifiedTopBindings (QualifiedExpr _ form) = case form of
  QualifiedLet owner _ rhs body -> M.insert compareRef owner rhs (qualifiedTopBindings body)
  QualifiedRec _ definitions body ->
    let entry (QualifiedDefinition ref _ _ rhs) = (ref, rhs)
     in M.union compareRef (M.fromList compareRef (map entry definitions)) (qualifiedTopBindings body)
  _ -> M.empty

sourceEnvironmentNames environment suffix =
  append (M.keys environment) (append (map fst (M.elems environment)) suffix)

-- Method keys are always in the union. Only unshadowed method targets occur
-- there: retaining a target after a contract shadows it could change Fresh.
-- Scan the fixed method table, never the growing predecessor environment.
sourceOwnedEnvironmentNames overloads methods _ suffix =
  append
    (M.keys methods)
    ( append
        ( concatMap
            ( \(name, entry) ->
                if M.member compareString name overloads then [] else [fst entry]
            )
            (M.toList methods)
        )
        suffix
    )

reserveSourceNames :: [String] -> Fresh ()
reserveSourceNames names =
  Fresh
    ( \count used ->
        Right ((), count, case used of Set tree -> reserveNamesFrom tree names)
    )

protectedSourceBody :: Map String (String, [String]) -> Map String Bool -> SExpr -> Bool
protectedSourceBody environment protected body =
  managedExpression body
    || any
      ( \reference ->
          M.findWithDefault compareString False reference protected
            || case M.lookup compareString reference environment of
              Nothing -> False
              Just (_, predicates) -> any (\predicate -> eqString predicate callStackPredicate) predicates
      )
      (Surface.freeNames body)

protectedInScopes = protectedReading (Dependency.valueOccurrences True False)

protectedReading references scopes environment protected body = case Dependency.scopeGeneration scopes of
  Nothing -> protectedSourceBody environment protected body
  Just table ->
    let flag i = case Dependency.scopeContract scopes i of
          Just (classes, protected) -> protected || elem eqString callStackPredicate classes
          Nothing -> False
        reads ref = case ref of
          LocalRef _ -> False
          LexicalRef _ -> False
          DeclRef i _ ->
            flag i
              || ( case Dependency.selectorEntry table i of
                     Nothing -> False
                     Just (target, classes) -> flag target || elem eqString callStackPredicate classes
                 )
     in managedExpression body || any reads (references body)

-- Metadata is derived before class expansion, including original instance
-- methods. It cannot be recovered from a plain result target type.
inventorySourceProtection ::
  ClassInventory ->
  [(String, SInstanceDecl)] ->
  [(String, Maybe SAnnotation, SExpr)] ->
  Either String (Map String Bool)
inventorySourceProtection
  inventory@(ClassInventory _ _ _ _ _ _ _ _ externals)
  instances
  members = do
    ensure
      (M.size externals == 0)
      "builtin protection analysis requires a closed inventory"
    inventoryProtection inventory M.empty instances members

-- Imported protection is explicit metadata, never inferred false from a
-- plain target result type. Extra flags do not grant additional names.
inventoryProtection ::
  ClassInventory ->
  Map String Bool ->
  [(String, SInstanceDecl)] ->
  [(String, Maybe SAnnotation, SExpr)] ->
  Either String (Map String Bool)
inventoryProtection = inventoryProtectionWith Nothing

inventoryProtectionWith resolvedRefs inventory importedProtection instances members =
  inventoryProtectionFrom resolvedRefs inventory importedProtection instances (map (\(n, ann, rhs) -> (n, ann, lowerSourceRhs inventory rhs)) members)

inventoryProtectionFrom
  resolvedRefs
  ( ClassInventory
      _
      ds
      infos
      _
      _
      methods
      (ClassSupports supports assigned _ _ _ _ newtypes _)
      _
      externals
    )
  importedProtection
  instances
  members = do
    ensure
      (all (\name -> M.member compareString name importedProtection) (M.keys externals))
      "imported source protection inventory is incomplete"
    let names = map (\(name, _, _) -> name) members
    let supportNames = map (\(name, _, _) -> name) supports
    ensure
      (length names == S.size (S.fromList compareString names))
      "duplicate source protection binding"
    ensure
      (not (any (\name -> elem eqString name supportNames) names))
      "source protection binding overlaps generated support"
    sourceNodes <-
      traverseEither
        ( \(name, annotation, lowered) -> do
            body <- lowered
            let canPropagate = not (explicitUnmanagedSignature annotation)
            Right
              ( name,
                case annotation of
                  Nothing -> False
                  Just (SAnnotation _ ty) -> managedType ty,
                canPropagate,
                [body]
              )
        )
        members
    instanceNodes <-
      traverseEither
        ( \(name, instanceDecl) -> do
            info <- lookupInfo infos (instanceClass instanceDecl)
            bodies <-
              traverseEither
                (\method -> Surface.lowerExpressionWithNewtypes newtypes ds (snd method))
                (instanceMethods instanceDecl)
            let direct = case info of
                  Info declaration _ _ _ _ ->
                    any
                      (\method -> managedType (snd method))
                      (classMethods declaration)
            Right (name, direct, True, bodies)
        )
        (filter (\instancePair -> elem eqString (fst instancePair) supportNames) instances)
    let selectors =
          map
            (\(target, predicates) -> (target, any (\predicate -> eqString predicate callStackPredicate) predicates, True, []))
            (M.elems methods)
    let supers =
          concatMap
            ( \info -> case info of
                Info _ _ _ _ namesOfSupers -> map (\name -> (name, False, True, [])) namesOfSupers
            )
            (M.elems infos)
    let supportNodes =
          filter
            (\(name, _, _, _) -> elem eqString name supportNames)
            (append selectors (append supers instanceNodes))
    let recorded = map (\(name, _, _, _) -> name) supportNodes
    ensure
      ( length recorded
          == length supportNames
          && length recorded
          == S.size (S.fromList compareString recorded)
          && all (\name -> elem eqString name recorded) supportNames
      )
      "generated support protection inventory mismatch"
    let nodes = append sourceNodes supportNodes
        -- Raw named callers enter through a private declaration domain.
        -- Their free names were already resolved in this named scope.
        generation = case assigned of
          Just table -> table
          Nothing ->
            let keys =
                  append
                    (map (\name -> (name, False)) names)
                    (map (\name -> (name, True)) (M.keys methods))
                symbols = Dependency.symbols keys
                sourceIds = map V.fromInt (range 0 (length names - 1))
             in Dependency.generatedTable symbols sourceIds supportNames (M.keys externals) methods
        symbols = Dependency.generatedSymbols generation
        refsIn i ref = case ref of
          LocalRef _ -> []
          DeclRef r _ -> [r]
          LexicalRef reference ->
            let original = case resolvedRefs of
                  Nothing -> []
                  Just resolve -> filter (\r -> eqString reference (Dependency.symbolName symbols r)) (resolve i)
             in if null original
                  then case Dependency.generatedNameId generation reference of
                    Nothing -> []
                    Just r -> [r]
                  else original
        redirected r = case Dependency.selectorId generation r of
          Just selector -> [r, selector]
          Nothing -> [r]
        references body = Dependency.valueOccurrences True False body
        required name = case Dependency.generatedNameId generation name of
          Just i -> Right i
          Nothing -> Left ("missing protection declaration: " ++ name)
        -- Direct references in a generated RHS can name a selector or hidden
        -- dictionary. A SWanted candidate list describes possible evidence,
        -- before the solver selects any of those implementations.
        supportBodies = M.fromList compareString (map (\(name, _, body) -> (name, body)) supports)
    rows <-
      traverseEither
        ( \(name, direct, canPropagate, bodies) -> do
            i <- required name
            let supportRefs = case M.lookup compareString name supportBodies of
                  Nothing -> []
                  Just rhs ->
                    filter
                      (\ref -> elem eqString (termRefName ref) supportNames)
                      (Dependency.valueOccurrences False False rhs)
                namesRead = append (concatMap references bodies) supportRefs
                refs = concatMap (refsIn i) namesRead
                hasProtectedMethod r = case Dependency.selectorEntry generation r of
                  Nothing -> False
                  Just (_, classes) -> elem eqString callStackPredicate classes
            Right (i, direct || (canPropagate && (any managedExpression bodies || any hasProtectedMethod refs)), if canPropagate then concatMap redirected refs else [])
        )
        nodes
    imported <-
      traverseEither
        ( \(name, ty) -> case Dependency.generatedImportId generation name of
            Nothing -> Left ("missing imported protection declaration: " ++ name)
            Just i -> Right (i, managedType ty || M.findWithDefault compareString False name importedProtection, [])
        )
        (M.toList externals)
    let flags = propagateProtection (V.count (Dependency.symbolNodes symbols)) (append imported rows)
    Right
      ( M.fromList
          compareString
          ( map
              ( \(i, _, _) ->
                  (Dependency.symbolName symbols i, V.at flags i)
              )
              rows
          )
      )

-- Adjacent inputs of one source row each add its owner at most once to a
-- target's reverse list. Its generation number leaves the owner slot lazy.
data ProtectionReaders = NoProtectionReaders | ProtectionReaders Integer [V.Index Declaration]

propagateProtection count rows =
  runST
    ( stBind
        (V.filled count NoProtectionReaders)
        ( \users ->
            let add serial owner target =
                  stBind
                    (V.get users target)
                    ( \old ->
                        let save tail = V.set users target (ProtectionReaders serial (owner : tail))
                         in case old of
                              NoProtectionReaders -> save []
                              ProtectionReaders last owners -> if eqInteger last serial then stReturn () else save owners
                    )
                build serial saved remaining = case remaining of
                  [] -> stReturn saved
                  (owner, direct, refs) : rest ->
                    stBind
                      (ST.map_ (add serial owner) refs)
                      ( \_ ->
                          let next = addInteger serial (intToInteger 1) in seq next (build next ((owner, direct) : saved) rest)
                      )
                children i =
                  stBind
                    (V.get users i)
                    ( \entry ->
                        stReturn
                          ( case entry of
                              NoProtectionReaders -> []
                              ProtectionReaders _ owners -> owners
                          )
                    )
             in stBind
                  (build (intToInteger 0) [] rows)
                  ( \saved ->
                      stBind
                        (V.filled count False)
                        ( \flags ->
                            stBind (spreadProtectionWith children flags (protectionSeeds saved)) (\_ -> V.freeze flags)
                        )
                  )
        )
    )

protectionSeeds reversed = foldl (\tail (owner, direct) -> if direct then owner : tail else tail) [] reversed

spreadProtection users = spreadProtectionWith (V.get users)

spreadProtectionWith children flags pending = case pending of
  [] -> stReturn ()
  i : rest ->
    stBind
      (V.get flags i)
      ( \marked ->
          if marked
            then spreadProtectionWith children flags rest
            else
              stBind
                (V.set flags i True)
                ( \_ ->
                    stBind
                      (children i)
                      ( \next ->
                          spreadProtectionWith children flags (append next rest)
                      )
                )
      )

inventoryOrdinaryRegistry :: ClassInventory -> Map String String
inventoryOrdinaryRegistry (ClassInventory _ _ infos _ _ _ _ _ _) =
  M.map (\(Info _ dictionaryIdentity _ _ _) -> dictionaryIdentity) infos

-- Rebuild imported calling conventions from finalized predecessor contracts.
-- The fixed selector environment never retains a predecessor occurrence count.
withExternalOverloads ::
  Map String SType ->
  Map String (String, [String]) ->
  Map String (String, [String])
withExternalOverloads = withImportedOverloads M.empty

withImportedOverloads conventions externals methods =
  M.union compareString (M.mapWithKey (\n ty -> (n, importedClasses conventions n ty)) externals) methods

importedClasses conventions name ty = case M.lookup compareString name conventions of
  Just classes -> classes
  Nothing -> case scheme ty of (_, ps, _) -> map predicateClassTag ps

inventoryImportedClasses (ClassInventory _ _ _ _ _ _ (ClassSupports _ _ _ conventions _ _ _ _) _ _) =
  importedClasses conventions

selectCandidates ::
  [String] ->
  [(EvidenceRole, String)] ->
  IntSet ->
  [(EvidenceRole, String)]
selectCandidates names supers indices = selectCandidateOrdinals 0 names (I.toList indices) supers

-- The inventory and set both use ascending ordinals. Keep repeated spellings
-- and append the complete superclass/given tail unchanged.
selectCandidateOrdinals ordinal names indices supers = case names of
  [] -> supers
  _ : _ -> case indices of
    [] -> supers
    wanted : more ->
      if wanted < ordinal
        then selectCandidateOrdinals ordinal names more supers
        else case dropCandidateNames (wanted - ordinal) names of
          [] -> supers
          name : rest -> (InstanceEvidence, name) : selectCandidateOrdinals (wanted + 1) rest more supers

-- A native O0 evaluator cannot rely on tail-call elimination. Split long
-- gaps so skipping a sparse ordinal needs bounded local recursion plus a
-- logarithmic call stack, without allocating a range or temporary pairs.
dropCandidateNames count names =
  if count <= 256
    then drop count names
    else
      let half = count / 2
       in case dropCandidateNames half names of
            [] -> []
            rest@(_ : _) -> dropCandidateNames (count - half) rest

-- The caller has validated the finite candidate inventory. Share a complete
-- selection only for a bounded inventory; larger inventories retain the
-- ordinal walk with bounded gap recursion. The subset check also admits
-- irrelevant negative/out-of-range indices, as the original selector does.
selectCandidateValues :: forall a. [a] -> [a] -> IntSet -> [a]
selectCandidateValues values tail =
  let full = case candidateInventoryCount 256 0 values of
        Nothing -> Nothing
        Just count -> Just (I.fromDistinctAscList (range 0 (count - 1)))
      complete = append values tail
      selected indices = selectValueOrdinals 0 values (I.toList indices) tail
   in \indices -> case values of
        [] -> tail
        _ : _ ->
          if I.null indices
            then tail
            else case full of
              Just scope -> if I.isSubsetOf scope indices then complete else selected indices
              Nothing -> selected indices

candidateInventoryCount :: forall a. Int -> Int -> [a] -> Maybe Int
candidateInventoryCount remaining count values = case values of
  [] -> Just count
  _ : rest ->
    if remaining == 0
      then Nothing
      else candidateInventoryCount (remaining - 1) (count + 1) rest

selectValueOrdinals ordinal values indices tail = case values of
  [] -> tail
  _ : _ -> case indices of
    [] -> tail
    wanted : more ->
      if wanted < ordinal
        then selectValueOrdinals ordinal values more tail
        else case dropCandidateNames (wanted - ordinal) values of
          [] -> tail
          value : rest -> value : selectValueOrdinals (wanted + 1) rest more tail

methodBindings ::
  Set String ->
  Bool ->
  [(String, Info)] ->
  Map String (String, [String])
methodBindings imported isImported entries =
  M.fromList
    compareString
    ( concatMap
        methodEntries
        ( filter
            ( \entry ->
                let belongs = S.member compareString (fst entry) imported
                 in if isImported then belongs else not belongs
            )
            entries
        )
    )

methodEntries (name, Info declaration _ _ methods _) =
  map
    ( \(method, selector) ->
        let local = case lookup eqString method (classMethods declaration) of
              Nothing -> []
              Just ty -> map predicateClassTag (methodPredicates ty)
         in (method, (selector, name : local))
    )
    methods

instanceDefinition ::
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Map String (String, [String]) ->
  String ->
  SInstanceDecl ->
  WantedScope ->
  Fresh (String, SAnnotation, SExpr)
instanceDefinition = instanceDefinitionWithNewtypes S.empty

instanceDefinitionWithNewtypes ::
  Set String ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Map String (String, [String]) ->
  String ->
  SInstanceDecl ->
  WantedScope ->
  Fresh (String, SAnnotation, SExpr)
instanceDefinitionWithNewtypes newtypes valueScopes ds infos methodEnv name inst available =
  do
    boundValueShared6 <- freshLift (lookupInfo infos (instanceClass inst))
    case boundValueShared6 of
      Info declaration dict ctor _ _ ->
        do
          givenNames <- mapFreshStrict (\_ -> freshName "givenDictionary") (instanceContext inst)
          let candidates = addGivens givenNames available
          let classSubst =
                M.fromList
                  compareString
                  (zip (map fst (classParameters declaration)) (instanceHead inst))
          methodBodies <- case instanceVia inst of
            Just _ -> freshPure []
            Nothing ->
              mapFreshStrict
                ( \(method, methodType) ->
                    do
                      original <-
                        freshLift
                          ( case lookup eqString method (instanceMethods inst) of
                              Nothing -> Left ("missing instance method: " ++ method)
                              Just e -> Right e
                          )
                      expected <-
                        instantiateMethod
                          classSubst
                          methodType
                      translatedType <- freshLift (methodEvidenceTypeIn infos expected)
                      segments <- freshLift (methodEvidenceSegments expected translatedType)
                      lowerSignedBodySegmentsWithTypeScope
                        (M.fromList compareString (instanceVariables inst))
                        (Dependency.nestedScopes valueScopes)
                        ds
                        infos
                        candidates
                        methodEnv
                        original
                        segments
                )
                (classMethods declaration)
          supers <-
            mapFreshStrict
              ( \sup -> case sup of
                  SPredicate c _ -> do
                    boundValueShared5 <- freshLift (lookupInfo infos c)
                    case boundValueShared5 of
                      Info _ dict _ _ _ ->
                        do
                          let body = withGivenScope candidates (wantedHole candidates dict)
                          ty <- freshLift (superclassDictionary infos (Surface.substSPredBasic classSubst sup))
                          freshPure (body, ty)
                  SQuantifiedPredicate qVars qCtx headCls headArgs -> do
                    solved <- freshLift (quantifiedSolvedVars qVars)
                    let baseForbidden =
                          append
                            (concatMap typeNames (M.elems classSubst))
                            ( append
                                (map fst (instanceVariables inst))
                                ( append
                                    (map fst solved)
                                    (append (concatMap predicateTypeNames qCtx) (concatMap typeNames headArgs))
                                )
                            )
                        freshBinders forbidden acc remaining = case remaining of
                          [] -> freshPure (reverse acc)
                          (v, k) : more -> do
                            v' <- freshAvoid v forbidden
                            freshBinders (v' : forbidden) ((v, v', k) : acc) more
                    renamed <- freshBinders baseForbidden [] solved
                    let fullSubst =
                          M.union
                            compareString
                            (M.fromList compareString (map (\(v, v', _) -> (v, STVar v')) renamed))
                            classSubst
                    qCtx' <-
                      mapFreshStrict
                        ( \p -> case p of
                            SPredicate pc pargs -> do
                              pargs' <- mapFreshStrict (instantiateMethod fullSubst) pargs
                              freshPure (SPredicate pc pargs')
                            SQuantifiedPredicate _ _ _ _ ->
                              freshFail "nested quantified constraints are not supported"
                        )
                        qCtx
                    headArgs' <- mapFreshStrict (instantiateMethod fullSubst) headArgs
                    let instPred =
                          SQuantifiedPredicate
                            (map (\(_, v', k) -> (v', Just k)) renamed)
                            qCtx'
                            headCls
                            headArgs'
                    witnessType <- freshLift (superclassDictionary infos instPred)
                    -- Keep the entire implication on the hole. Evidence owns
                    -- both introduction and the budget of its premise closure.
                    let hole = wantedHole candidates quantifiedClassToken
                    freshPure (withGivenScope candidates (SChecked witnessType hole), witnessType)
              )
              (superclasses declaration)
          let superBodies = map fst supers
          contextTypes <- freshLift (traverseEither (dictionary infos) (instanceContext inst))
          resultType <-
            freshLift (dictionary infos (SPredicate (instanceClass inst) (instanceHead inst)))
          let ty =
                quantify
                  (instanceVariables inst)
                  (foldlStrict (\rest arg -> SArrow arg rest) resultType (reverse contextTypes))
          body <- case instanceVia inst of
            Nothing ->
              freshPure (foldlStrict SApp (SConstructor ctor) (append superBodies methodBodies))
            Just via -> do
              -- Reuse the very same instantiated witnesses, including the
              -- post-substitution order of quantified superclass binders.
              helper <- viaHelper newtypes ds infos declaration dict ctor inst via resultType (map snd supers)
              let evidence = withGivenScope candidates (wantedHole candidates dict)
              freshPure (foldlStrict SApp helper (evidence : superBodies))
          let rhs = foldlStrict (\b n -> SLam n Nothing b) body (reverse givenNames)
          freshPure (name, SAnnotation [] ty, rhs)

-- A rule records its root given, the physical path to the head and the
-- binders and premises introduced at each step. Ordinary steps introduce
-- neither. Flattening the head alone would lose where to apply arguments.
data ViaRule = ViaRule Int SPredicate [(Int, [String], [SPredicate])] [(String, Maybe Kind)] [SPredicate] SPredicate

-- A quantified field is a function. Its arguments are proofs in the
-- caller's scope. Only a selection from one of the witness's own givens
-- forces that argument, with the requested suffix of projections.
-- Keep the selected callee live while its requests pass back to the
-- lexical caller. Its frame may already have left the expansion stack.
data ViaRequest = ViaRequest String SPredicate [Int] (Maybe (String, Int))

-- All branches spend from the same budget, including failed alternatives,
-- returned arguments, quantified proofs and later roots in the worklist.
data ViaCheck a = ViaCheck (Int -> Either String (a, Int))

runViaCheck :: forall a. ViaCheck a -> Int -> Either String (a, Int)
runViaCheck (ViaCheck action) = action

viaPure :: forall a. a -> ViaCheck a
viaPure x = ViaCheck (\fuel -> Right (x, fuel))

viaBind :: forall a b. ViaCheck a -> (a -> ViaCheck b) -> ViaCheck b
viaBind action next =
  ViaCheck
    ( \fuel -> do
        (value, left) <- runViaCheck action fuel
        runViaCheck (next value) left
    )

instance Functor ViaCheck where
  fmap f m = viaBind m (\x -> viaPure (f x))

instance Applicative ViaCheck where
  pure = viaPure
  (<*>) f x = viaBind f (\g -> fmap g x)

instance Monad ViaCheck where
  (>>=) = viaBind

viaFailure :: forall a. String -> ViaCheck a
viaFailure message = ViaCheck (\_ -> Left message)

viaLimit :: String
viaLimit = "deriving via dictionary check exceeded evidence size/work limit"

viaVolume :: Int -> Map String SType -> ActiveTypeWork -> Either String Int
viaVolume limit subst batch =
  Surface.expandedVolume
    viaLimit
    limit
    subst
    ( case batch of
        ActiveTypes ts -> Surface.ExpandedTypes ts
        ActivePredicates ps -> Surface.ExpandedPredicates ps
    )

viaTypeSize :: Int -> Map String SType -> [SType] -> Either String Int
viaTypeSize limit s ts = viaVolume limit s (ActiveTypes ts)

viaCharge :: (Int -> Either String Int) -> ViaCheck Int
viaCharge measure =
  ViaCheck
    ( \fuel -> do
        size <- measure (if fuel < Evidence.maxEvidenceNodes then fuel else Evidence.maxEvidenceNodes)
        let left = fuel - size
        seq left (Right (size, left))
    )

viaTypes :: Map String SType -> [SType] -> ViaCheck Int
viaTypes s ts = viaCharge (\limit -> viaTypeSize limit s ts)

viaPredicate :: Map String SType -> SPredicate -> ViaCheck Int
viaPredicate s p = viaCharge (\limit -> viaVolume limit s (ActivePredicates [p]))

viaSubstitute :: Map String SType -> SPredicate -> ViaCheck SPredicate
viaSubstitute s p = do
  viaPredicate s p
  pure (Surface.substSPredBasic s p)

viaSame :: SPredicate -> SPredicate -> ViaCheck Bool
viaSame a b = do
  viaPredicate M.empty a
  viaPredicate M.empty b
  pure (Surface.eqSPredBasic a b)

viaFind :: forall a. (a -> ViaCheck Bool) -> [a] -> ViaCheck (Maybe a)
viaFind test xs = case xs of
  [] -> pure Nothing
  x : more -> do
    ok <- test x
    if ok then pure (Just x) else viaFind test more

-- As in Evidence.contextArgumentsUsing, keep a private substitution on
-- each side. A name in a replacement belongs to the caller. Matching a
-- partially substituted predicate would accidentally bind it again.
viaCompleteContext :: [SPredicate] -> (String -> [SInstanceDecl]) -> SInstanceDecl -> Map String SType -> ViaCheck (Map String SType)
viaCompleteContext givens instances def initial =
  let determined s t = all (\v -> M.member compareString v s) (freeTypeRaw t)
      apply s ts = do
        viaTypes s ts
        pure (map (Surface.substSTypeBasic s) ts)
      -- A variable head may absorb a prefix of the opposite spine.
      compatible a b = case (a, b) of
        (STVar _, _) -> True
        (_, STVar _) -> True
        (STypeApp f x, STypeApp g y) -> compatible f g && compatible x y
        (SCon c _, SCon d _) -> eqString c d
        _ -> False
      possible xs ys = do
        viaTypes M.empty xs
        viaTypes M.empty ys
        pure (eqList compatible (map Surface.viaSpine xs) (map Surface.viaSpine ys))
      matchColumns known patterns actual = do
        viaTypes M.empty patterns
        viaTypes M.empty (M.elems known)
        viaTypes M.empty actual
        let spine = Surface.viaSpine
        case Surface.matchHeadTypes (M.map spine known) (map spine patterns) (map spine actual) of
          Nothing -> pure Nothing
          Just result -> do
            viaTypes M.empty (M.elems result)
            pure (Just (M.map (Surface.substSTypeBasic M.empty) result))
      columns known patterns s terms = do
        let pairs = filter (\(_, t) -> determined s t) (zip patterns terms)
        actual <- apply s (map snd pairs)
        matchColumns known (map fst pairs) actual
      candidate args known target rows inst =
        let head = instanceHead inst
            refine s result actual = do
              left <- columns s head result args
              case left of
                Nothing -> pure rows
                Just more -> do
                  expanded <- apply more head
                  ok <- possible expanded actual
                  if not ok
                    then pure rows
                    else do
                      right <- columns result args more head
                      case right of
                        Nothing -> pure rows
                        Just proposal ->
                          if M.size proposal > M.size result
                            then do
                              next <- apply proposal args
                              refine more proposal next
                            else pure ((inst, more, proposal) : rows)
         in do
              ok <- possible head target
              if ok then refine M.empty known target else pure rows
      -- Keep only equal bindings present in every proposal, including
      -- partial proposals. An ambiguous column stays unknown.
      common known kept option = do
        let retain acc (v, t) =
              if M.member compareString v known
                then pure acc
                else case M.lookup compareString v option of
                  Nothing -> pure acc
                  Just u -> do
                    viaTypes M.empty [t]
                    viaTypes M.empty [u]
                    pure (if Surface.eqSTypeBasic t u then M.insert compareString v t acc else acc)
        foldM retain known (M.toList kept)
      improve depth parent known predicate = case predicate of
        SQuantifiedPredicate _ _ _ _ -> pure known
        SPredicate cls args -> do
          size <- viaPredicate known predicate
          if all (determined known) args
            then pure known
            else do
              target <- apply known args
              let propose options p = case p of
                    SPredicate name terms ->
                      if eqString cls name
                        then do
                          viaPredicate M.empty p
                          result <- matchColumns known args terms
                          pure (case result of Nothing -> options; Just more -> more : options)
                        else pure options
                    _ -> pure options
              seeds <- foldM propose [] givens
              rows <- foldM (candidate args known target) [] (instances cls)
              let recover options (inst, s, result) =
                    if all (determined s) (instanceHead inst)
                      then do
                        terms <- apply s (instanceHead inst)
                        propose options (SPredicate cls terms)
                      else
                        if M.size result > M.size known
                          then pure (result : options)
                          else
                            if null (instanceContext inst) || length rows /= 1
                              then pure options
                              else do
                                let next = if size < parent then depth else addInt depth 1
                                if next > Evidence.maxResolutionDepth
                                  then viaFailure viaLimit
                                  else do
                                    solved <- close next size inst s
                                    more <- columns known args solved (instanceHead inst)
                                    case more of
                                      Just proposal -> if M.size proposal > M.size known then pure (proposal : options) else pure options
                                      Nothing -> pure options
              options <- foldM recover seeds rows
              case options of
                [] -> pure known
                x : xs -> foldM (common known) x xs
      close depth parent inst known =
        if viaComplete inst known
          then pure known
          else do
            next <- foldM (improve depth parent) known (instanceContext inst)
            if M.size next > M.size known then close depth parent inst next else pure known
   in close 0 0 def initial

viaComplete :: SInstanceDecl -> Map String SType -> Bool
viaComplete def s = all (\(v, _) -> M.member compareString v s) (instanceVariables def)

data ViaSlot = ViaSlot Int String [(SType, SType)] [([ViaRequest] -> [ViaSlot] -> ViaCheck [ViaInput])]

data ViaInput = ViaInput SPredicate [ViaSlot]

-- The tail runs with the fuel left by the consumer of this item.
data ViaStream = ViaEnd | ViaItem ViaRule (ViaCheck ViaStream)

-- A via adapter must inspect its representation dictionary. Follow the
-- selected evidence in each definition's own scope after overlap checking.
checkViaCycles :: Set String -> DataEnv -> [SClassDecl] -> (String -> Bool) -> [((String, SInstanceDecl), [(EvidenceRole, String)])] -> Either String ()
checkViaCycles = checkViaCyclesWithFuel Evidence.evidenceFuel

checkViaCyclesWithFuel :: Int -> Set String -> DataEnv -> [SClassDecl] -> (String -> Bool) -> [((String, SInstanceDecl), [(EvidenceRole, String)])] -> Either String ()
checkViaCyclesWithFuel fuel _ _ classes imported scoped =
  let classMap = M.fromList compareString (map (\d -> (className d, d)) classes)
      normalize predicate = do
        viaPredicate M.empty predicate
        let spine p = case p of
              SPredicate c args -> SPredicate c (map Surface.viaSpine args)
              SQuantifiedPredicate vs ctx c args -> SQuantifiedPredicate vs (map spine ctx) c (map Surface.viaSpine args)
        pure (spine predicate)
      superSlots predicate = case predicate of
        SQuantifiedPredicate _ _ _ _ -> (M.empty, [])
        SPredicate cls args -> case M.lookup compareString cls classMap of
          Nothing -> (M.empty, [])
          Just declaration ->
            let params = map fst (classParameters declaration)
             in (M.fromList compareString (zip params args), superclasses declaration)
      -- Reserved names distinguish rule variables, rigid witness skolems
      -- and caller variables, even when two selectors bind the same name.
      open prefix offset vars ctx cls args = do
        let vs = superclassBinders vars ctx cls args
            fresh = mapIndexed (\i (_, k) -> (prefix ++ showInt (offset + i), k)) vs
            s = M.fromList compareString (zip (map fst vs) (map (\(v, _) -> STVar v) fresh))
        ps <- mapM (viaSubstitute s) ctx
        body <- viaSubstitute s (SPredicate cls args)
        pure (fresh, ps, body)
      project (ViaRule j source path vars prems _) (i, predicate) = case predicate of
        SPredicate _ _ -> pure (ViaRule j source ((i, [], []) : path) vars prems predicate)
        SQuantifiedPredicate vs ctx cls args -> do
          (fresh, ps, body) <- open "$viaRule$" (length vars) vs ctx cls args
          pure (ViaRule j source ((i, map fst fresh, ps) : path) (append vars fresh) (append prems ps) body)
      ordinary (ViaRule _ _ _ vars _ _) = null vars
      scheme (ViaRule _ _ _ vars prems p) = case p of
        SPredicate cls args -> normalize (SQuantifiedPredicate vars prems cls args)
        SQuantifiedPredicate _ _ _ _ -> pure p
      -- Admit direct givens first. Keep raw siblings at the front and
      -- enqueue the new proof's selectors at the back. No substitution
      -- for the next slot takes place until the consumer asks for it.
      -- As in expandRootRules, each quantified root starts a fresh FIFO
      -- with the remaining rule budget and the same per-given history.
      closure quantified roots =
        let step budget seen seeds ready pending later =
              if budget <= 0
                then pure ViaEnd
                else case seeds of
                  rule : rest -> admit budget seen rule rest ready pending later
                  [] -> case ready of
                    [] -> case pending of
                      [] -> case later of
                        [] -> pure ViaEnd
                        root : more -> step budget seen [root] [] [] more
                      _ -> step budget seen [] (reverse pending) [] later
                    (_, _, _, []) : rest -> step budget seen [] rest pending later
                    (rule, subst, i, raw : siblings) : rest -> do
                      p <- viaSubstitute subst raw
                      child <- project rule (i, p)
                      let queue = (rule, subst, i + 1, siblings) : rest
                      admit budget seen child [] queue pending later
            admit budget seen rule@(ViaRule j _ _ _ _ p) seeds ready pending later = do
              key <- scheme rule
              prior <- viaFind (\(k, q) -> if j == k then viaSame key q else pure False) seen
              if isJust prior
                then step budget seen seeds ready pending later
                else do
                  let next = if quantified then budget - 1 else budget
                      queue =
                        if quantified || ordinary rule
                          then case superSlots p of
                            (_, []) -> pending
                            (s, ps) -> (rule, s, 0, ps) : pending
                          else pending
                      more = step next ((j, key) : seen) seeds ready queue later
                  pure (ViaItem rule more)
         in if quantified
              then step Evidence.maxClosureSteps [] [] [] [] roots
              else step Evidence.maxClosureSteps [] roots [] [] []
      -- Only a complete miss may use the accumulated ordinary proofs for
      -- instance selection or try the collected quantified roots.
      findPath test givens roots stream = do
        item <- stream
        case item of
          ViaEnd -> pure (Nothing, reverse givens, reverse roots)
          ViaItem rule@(ViaRule _ _ _ _ _ p) more -> do
            hit <- test rule
            if hit
              then pure (Just rule, [], [])
              else
                if ordinary rule
                  then findPath test (p : givens) roots more
                  else findPath test givens (rule : roots) more
      -- One-way matching allows substitution only for the fresh binders.
      -- The outer instance variables stay rigid.
      matchRule goal rule@(ViaRule _ _ _ vars _ p) = case (p, goal) of
        (SPredicate c ps, SPredicate d ts) ->
          if eqString c d
            then do
              viaPredicate M.empty p
              viaPredicate M.empty goal
              case Surface.matchViaHead ps ts of
                Just s ->
                  let flexible v = elem eqString v (map fst vars)
                      rigid (v, t) = flexible v || Surface.eqSTypeBasic (STVar v) t
                      complete = all (\(v, _) -> M.member compareString v s) vars
                   in pure (if complete && all rigid (M.toList s) then Just (rule, s) else Nothing)
                Nothing -> pure Nothing
            else pure Nothing
        _ -> pure Nothing
      cyclic inst = viaFailure ("cyclic deriving via dictionary for " ++ instanceClass inst)
      goalSize predicate = case predicate of
        SPredicate _ args -> 1 + sumCounts (map typeSize args)
        SQuantifiedPredicate _ _ _ _ -> 1
      indices fields = map (\(ViaSlot i _ _ _) -> i) fields
      collect _ source fields = pure [ViaInput source fields]
      visit stack path actual row@((name, inst), _) fields supply =
        -- A generic expansion repeats even if its type arguments grow.
        if any (\(n, slots) -> eqString n name && eqList eqInt slots (indices fields)) stack
          then cyclic inst
          else expand stack path actual row fields supply
      expand stack path actual ((name, inst), available) fields supply = do
        let visible n = any (\entry -> case entry of (InstanceEvidence, key) -> eqString n key; _ -> False) available
            candidates cls = filter (\((n, def), _) -> eqString cls (instanceClass def) && visible n && (not (imported name) || imported n)) scoped
            -- A witness's local assumptions precede the instance context.
            -- They are indexed separately and cannot escape this body.
            environment current locals =
              let ctx = append (map fst locals) (instanceContext inst)
                  seeds = mapIndexed (\j p -> ViaRule j p [] [] [] p) ctx
                  findGiven quantified key =
                    let matches rule@(ViaRule _ _ _ _ _ p) =
                          if ordinary rule
                            then if quantified then pure False else normalize p >>= viaSame key
                            else if quantified then scheme rule >>= viaSame key else pure False
                     in findPath matches [] [] (closure False seeds)
                  -- Resolution and tentative premise search must agree on
                  -- all arguments, including those absent from the head.
                  select givens goal = case goal of
                    SQuantifiedPredicate _ _ _ _ -> pure Nothing
                    SPredicate cls args ->
                      let try rows = case rows of
                            [] -> pure Nothing
                            row@((_, def), _) : rest -> do
                              viaPredicate M.empty goal
                              viaTypes M.empty (instanceHead def)
                              case Surface.matchViaHead (instanceHead def) args of
                                Nothing -> try rest
                                Just known ->
                                  if viaComplete def known
                                    then pure (Just (row, known))
                                    else do
                                      let instances c = map (\((_, d), _) -> d) (candidates c)
                                      viaTypes M.empty (M.elems known)
                                      solved <- viaCompleteContext givens instances def known
                                      if viaComplete def solved then pure (Just (row, solved)) else try rest
                       in try (candidates cls)
                  -- Match Evidence's fallback when a rule matches the head
                  -- but a premise is unavailable. This only checks existence;
                  -- it does not force any dictionary field.
                  proveAll facts steps seen s ps = case ps of
                    [] -> pure (steps, True)
                    p : more -> do
                      goal <- viaSubstitute s p
                      (left, ok) <- prove facts steps seen goal
                      if ok then proveAll facts left seen s more else pure (left, False)
                  prove facts@(givens, rules) steps seen p =
                    if steps <= 0 || length seen >= Evidence.maxResolutionDepth
                      then pure (steps, False)
                      else do
                        key <- normalize p
                        prior <- viaFind (viaSame key) seen
                        if isJust prior
                          then pure (steps, False)
                          else do
                            found <- viaFind (\q -> normalize q >>= viaSame key) givens
                            if isJust found
                              then pure (steps - 1, True)
                              else do
                                let next = key : seen
                                (left, choice) <- choose facts (steps - 1) next p rules
                                case choice of
                                  Just _ -> pure (left, True)
                                  Nothing -> do
                                    selected <- select givens p
                                    case selected of
                                      Nothing -> pure (left, False)
                                      Just (((_, def), _), s) -> proveAll facts left next s (instanceContext def)
                  choose facts steps seen goal options =
                    if steps <= 0
                      then pure (0, Nothing)
                      else do
                        item <- options
                        case item of
                          ViaEnd -> pure (steps, Nothing)
                          ViaItem rule@(ViaRule _ _ _ _ prems _) more -> do
                            matched <- matchRule goal rule
                            case matched of
                              Nothing -> choose facts steps seen goal more
                              Just (_, s) -> do
                                (left, ok) <- proveAll facts steps seen s prems
                                if ok then pure (left, matched) else choose facts left seen goal more
                  -- Store the caller's lexical proof of each instantiated
                  -- premise, not a skolemized goal in the supplier's scope.
                  demand active slots (ViaRule j source steps _ _ _, s) = do
                    let build (i, vars, ps) = do
                          let formal = map STVar vars
                              proof p pending rest = do
                                goal <- viaSubstitute s p
                                resolve pending goal rest
                          viaTypes s formal
                          let ts = map (Surface.substSTypeBasic s) formal
                          viaTypes current ts
                          pure (ViaSlot i (if null vars then "" else name) (zip ts (map (Surface.substSTypeBasic current) ts)) (map proof ps))
                    pathSlots <- mapM build (reverse steps)
                    let projections = append pathSlots slots
                    case lookup eqInt j (mapIndexed (\k pair -> (k, snd pair)) locals) of
                      Just argument -> argument active projections
                      Nothing -> supply active source projections
                  resolve active goal slots = case goal of
                    SQuantifiedPredicate _ _ _ _ -> viaFailure "invalid deriving via superclass projection"
                    SPredicate _ _ -> resolveOrdinary active goal slots
                  resolveOrdinary active goal slots = do
                    key <- viaSubstitute current goal >>= normalize
                    let fieldsHere = indices slots
                        repeats (ViaRequest n p rest _) = if eqString name n && eqList eqInt fieldsHere rest then viaSame key p else pure False
                        requests callee = ViaRequest name key fieldsHere callee : active
                        -- A returned given may reuse a polymorphic adapter
                        -- at a different type. Charge non-decreasing reentries
                        -- to the resolution depth budget for this supplier and
                        -- path. Strict descent is bounded by the goal size.
                        grows callee size (ViaRequest _ _ rest selected) = case selected of
                          Just (previous, old) -> eqString previous callee && eqList eqInt fieldsHere rest && size >= old
                          Nothing -> False
                    prior <- viaFind repeats active
                    if isJust prior
                      then cyclic inst
                      else do
                        normalized <- normalize goal
                        (found, givens, roots) <- findGiven False normalized
                        case found of
                          Just rule -> demand (requests Nothing) slots (rule, M.empty)
                          Nothing -> do
                            let rules = closure True roots
                            (_, proof) <- choose (givens, rules) Evidence.maxSearchSteps [normalized] goal rules
                            case proof of
                              Just pair -> demand (requests Nothing) slots pair
                              Nothing -> do
                                selected <- select givens goal
                                case selected of
                                  Nothing -> pure []
                                  Just (row@((callee, _), _), s) -> do
                                    viaTypes current (M.elems s)
                                    viaPredicate M.empty key
                                    let arguments = M.map (Surface.substSTypeBasic current) s
                                        pass pending source rest = do
                                          premise <- viaSubstitute s source
                                          resolve pending premise rest
                                        size = goalSize key
                                    if length (filter (grows callee size) active) >= Evidence.maxResolutionDepth
                                      then cyclic inst
                                      else visit ((name, indices fields) : stack) (requests (Just (callee, size))) arguments row slots pass
               in (resolve, findGiven True)
        let (resolveHere, witness) = environment actual []
        -- Interfaces retain the exact via type, even for private wrappers.
        -- Only adapters force another dictionary to reach WHNF.
        required <- case instanceVia inst of
          Just via ->
            let args = append (init (instanceHead inst)) [via]
             in resolveHere path (SPredicate (instanceClass inst) args) []
          Nothing -> pure []
        -- Introduce a quantified witness only for a selected physical
        -- slot. Its skolems are rigid in resolution; only the request
        -- identity and outgoing arguments see their actual instantiations.
        case fields of
          [] -> pure required
          ViaSlot i owner arguments proofs : rest -> do
            let headPred = SPredicate (instanceClass inst) (instanceHead inst)
                (s, supers) = superSlots headPred
            selected <- case drop i supers of
              raw : _ -> viaSubstitute s raw
              [] -> viaFailure "invalid deriving via superclass projection"
            case selected of
              p@(SPredicate _ _) -> fmap (append required) (resolveHere path p rest)
              q@(SQuantifiedPredicate vs ctx cls args) -> do
                target <- project (ViaRule 0 headPred [] [] [] headPred) (i, q) >>= scheme
                (same, _, _) <- witness target
                case same of
                  -- An exact quantified projection supplies the whole
                  -- function, before any skolem introduction.
                  Just (ViaRule _ source ((index, _, _) : prefix) _ _ _) ->
                    let field (k, _, _) = ViaSlot k "" [] []
                        forwarded = ViaSlot index owner arguments proofs : rest
                     in fmap (append required) (supply path source (append (map field (reverse prefix)) forwarded))
                  _ -> do
                    (fresh, ps, body) <- open "$viaSkolem$" 0 vs ctx cls args
                    unless (length fresh == length arguments && length ps == length proofs) (viaFailure "invalid deriving via witness application")
                    let bind m (v, t) = M.insert compareString v t m
                        current = foldlStrict bind actual (zip (map fst fresh) (map snd arguments))
                    let (resolveWitness, _) = environment current (zip ps proofs)
                    fmap (append required) (resolveWitness path body rest)
      -- A projected given can pass through several imported suppliers
      -- before reaching a local instance. Follow all compatible heads.
      -- The variables of the caller and callee are independent. The
      -- existing overlap test conservatively retains undecided pairs.
      local = filter (\((name, _), _) -> not (imported name)) scoped
      callers (ViaInput source slots) = case source of
        SQuantifiedPredicate _ _ _ _ -> []
        SPredicate cls args ->
          let left = traverseEither (headType "source:") args
              -- Imported adapters already have their own empty seed.
              supplies ((name, inst), _) =
                eqString cls (instanceClass inst)
                  && (not (null slots) || not (imported name))
                  && case (left, traverseEither (headType "supplier:") (instanceHead inst)) of
                    (Right xs, Right ys) -> overlap M.empty (zip xs ys)
                    _ -> True
           in map (\row -> (row, slots)) (filter supplies scoped)
      seeds = map (\row -> (row, [])) (filter (\((_, inst), _) -> isJust (instanceVia inst)) scoped)
      -- Keep the physical arm and the definition supplying a quantified
      -- argument. Repeated expansion is bounded by the acyclic superclass
      -- graph. The first component of each argument is in the fixed
      -- formal scope of its owner. Actual arguments can grow across
      -- calls but never enter this finite key.
      slotKey (ViaSlot i owner args _) = (i, (owner, map fst args))
      compareSlot = comparePair compareInt (comparePair compareString (compareList (Surface.compareSTypeBasic M.empty)))
      compareRoot = comparePair compareString (compareList compareSlot)
      check seen work = case work of
        [] -> pure ()
        (row@((name, inst), _), slots) : rest -> do
          viaPredicate M.empty (SPredicate (instanceClass inst) (instanceHead inst))
          mapM_ (\(ViaSlot _ _ args _) -> viaTypes M.empty (map fst args)) slots
          let key = (name, map slotKey slots)
          if S.member compareRoot key seen
            then check seen rest
            else do
              inputs <- visit [] [] M.empty row slots collect
              let more = concatMap callers inputs
                  next = S.insert compareRoot key seen
              seq next (check next (append more rest))
   in if null local
        then Right ()
        else mapEither fst (runViaCheck (check S.empty seeds) fuel)

-- Keep the adapter closed and polymorphic. Its result fixes every head
-- variable at the call site, so the ordinary solver can fill the via hole
-- and the *target's* superclass holes under the instance's actual givens.
viaHelper :: Set String -> DataEnv -> Map String Info -> SClassDecl -> String -> String -> SInstanceDecl -> SType -> SType -> [SType] -> Fresh SExpr
viaHelper newtypes (DataEnv types _ _) infos decl dict ctor inst via resultType superTypes = do
  let args = instanceHead inst
      viaArgs = append (init args) [via]
      parameter = fst (last (classParameters decl))
  (wrapper, forward) <- freshLift (Surface.viaConstructor types newtypes (last args) via)
  dictionaryName <- freshName "viaDict"
  superNames <- mapM (\_ -> freshName "viaSuper") superTypes
  methods <- mapM (\_ -> freshName "viaMethod") (classMethods decl)
  fields <- mapFreshStrict (\(name, (_, ty)) -> adaptVia infos wrapper forward parameter ty (SVar name)) (zip methods (classMethods decl))
  -- One case forces exactly the requested representation dictionary and
  -- shares its fields, even for a method that omits a class parameter.
  let input = SCon dict viaArgs
      ty = quantify (instanceVariables inst) (foldr SArrow resultType (input : superTypes))
      pattern = SConstructorPattern ctor (append (map (\_ -> Nothing) superTypes) (map Just methods))
      output = foldl SApp (SConstructor ctor) (append (map SVar superNames) fields)
      body = SCase (SVar dictionaryName) [SAlternative pattern output]
  freshPure (SChecked ty (foldr (\n b -> SLam n Nothing b) body (dictionaryName : superNames)))

-- Work on the class method before substitution: only occurrences of its
-- last parameter change. Arrow domains reverse the direction at each level.
adaptVia :: Map String Info -> String -> Bool -> String -> SType -> SExpr -> Fresh SExpr
adaptVia infos ctor forward parameter ty method = do
  -- Use the same field layout as the selector. Ordinary method dictionaries
  -- are unchanged arrow arguments. A dictionary mentioning the last class
  -- parameter is a nested use, never evidence for the representation.
  freshLift (ensure (not (any isCallStackPredicate (methodPredicates ty))) "deriving via does not support qualified methods with HasCallStack")
  translated <- freshLift (methodEvidenceTypeIn infos ty)
  let mentions t = elem eqString parameter (freeType t)
      -- A constructor or eta-expanded function would otherwise turn bottom
      -- into WHNF. Share the original thunk and force it only on demand.
      strict value build = do
        name <- freshName "viaValue"
        body <- build (SVar name)
        freshPure (SLet name value (SApp (SApp (SPrimitive PSeq) (SVar name)) body))
      convert wrap t value =
        if not (mentions t)
          then freshPure value
          else case t of
            SArrow a b ->
              strict
                value
                ( \fn -> do
                    arg <- freshName "viaArg"
                    input <- convert (not wrap) a (SVar arg)
                    result <- convert wrap b (SApp fn input)
                    freshPure (SLam arg Nothing result)
                )
            _ -> case D.collectSTypeSpine t [] of
              (STVar n, args) ->
                if eqString n parameter && not (any mentions args)
                  then
                    if wrap
                      then strict value (\fieldValue -> freshPure (SApp (SConstructor ctor) fieldValue))
                      else do
                        fieldName <- freshName "viaField"
                        freshPure (SCase value [SAlternative (SConstructorPattern ctor [Just fieldName]) (SVar fieldName)])
                  else freshFail "deriving via does not support nested class parameters"
              _ -> freshFail "deriving via does not support nested class parameters"
  -- Inspect free variables before dropping the forall prefix. A method
  -- binder may shadow a class parameter determined by a dependency.
  if mentions ty
    then case scheme translated of
      (_, _, body) -> convert forward body method
    else freshPure method

data MethodPrefixStep
  = MethodPrefixForall !Flag String SType
  | MethodPrefixQual [SPredicate]

validateMethodSignature ::
  DataEnv ->
  Map String Info ->
  Map String Kind ->
  String ->
  SType ->
  Either String SType
validateMethodSignature = validateMethodSignatureWith (\_ -> False, \_ -> False)

validateMethodSignatureWith determined ds infos scope methodName ty =
  let peel revSteps cur =
        case cur of
          SForall flag v bound body -> peel (MethodPrefixForall flag v bound : revSteps) body
          SQualified preds body -> peel (MethodPrefixQual preds : revSteps) body
          _ -> (revSteps, cur)
      annotate revSteps visible annotated =
        case revSteps of
          [] -> (visible, annotated)
          step : rest ->
            case step of
              MethodPrefixForall flag v bound ->
                let visible0 = S.delete compareString v visible
                    visible1 =
                      case bound of
                        SBottom -> visible0
                        SBottomKind _ -> visible0
                        _ -> foldlStrict (\s n -> S.insert compareString n s) visible0 (K.freeUnconstrainedBodyNames bound)
                 in seq visible1 (annotate rest visible1 (Left (flag, v, bound) : annotated))
              MethodPrefixQual preds ->
                annotate rest visible (Right (preds, visible) : annotated)
      checkPred _ _ (SQuantifiedPredicate _ _ _ _) = Left K.quantifiedMethodError
      checkPred env bodyVarSet pred@(SPredicate cls args) = do
        checkPredicate ds infos env pred
        let unreachable =
              filter
                (\v -> not (S.member compareString v bodyVarSet || snd determined v))
                (K.freeSTypeNamesInOrder (SCon "" args))
        ensure
          (null unreachable)
          ( "ambiguous class method: "
              ++ ( methodName
                     ++ ( " constraint "
                            ++ ( cls
                                   ++ ( " mentions variables unreachable from method type: "
                                          ++ intercalate ", " unreachable
                                      )
                               )
                        )
                 )
          )
      walk env innerBody steps =
        case steps of
          [] -> K.annotationType ds env innerBody
          step : rest ->
            case step of
              Left (_, v, bound) -> do
                k <-
                  case bound of
                    SBottom -> Right Star
                    SBottomKind kind -> Right kind
                    _ -> K.kindOf ds env bound
                let env1 = M.insert compareString v k env
                 in seq k (seq env1 (walk env1 innerBody rest))
              Right (preds, bodyVarSet) -> do
                traverseEither (checkPred env bodyVarSet) preds
                walk env innerBody rest
   in case peel [] ty of
        (revPrefix, innerBody) ->
          let innerVisible = S.fromList compareString (K.freeUnconstrainedBodyNames innerBody)
           in case annotate revPrefix innerVisible [] of
                (outerVisible, forwardSteps) -> do
                  let missing =
                        filter
                          (\v -> not (S.member compareString v outerVisible || fst determined v))
                          (M.keys scope)
                  ensure
                    (null missing)
                    ( "ambiguous class method: "
                        ++ ( methodName
                               ++ (" does not mention class parameters " ++ intercalate ", " missing)
                           )
                    )
                  translated <- methodEvidenceTypeIn infos ty
                  walk scope innerBody forwardSteps
                  fieldType translated
                  Right translated

validateClasses :: DataEnv -> Map String Info -> Either String ()
validateClasses = validateClassesWith M.empty

-- A dependency can fire only when *all* variables on its left are known.
-- Each successful step adds a variable from a finite class or context.
funDepClosure rules known =
  let extend acc (left, right) =
        if null (Surface.without left acc) then append (Surface.without right acc) acc else acc
      next = foldlStrict extend known rules
   in if length next == length known then known else funDepClosure rules next

projectDeps params deps =
  let select positions = nubBy eqString (concatMap (index params) positions)
   in map (\(xs, ys) -> (select xs, select ys)) deps

predicateDeps deps predicate = case predicate of
  SPredicate name args -> projectDeps (map freeType args) (M.findWithDefault compareString [] name deps)
  SQuantifiedPredicate _ _ _ _ -> []

-- Class and method predicates improve one another. Only the unconstrained
-- type seeds the closure. A shadowing forall must not inherit the owner's
-- dependencies, even when both variables have the same spelling. The two
-- lookups (owner, predicate) are demanded only for missing variables.
methodDetermination :: Map String [([Int], [Int])] -> SClassDecl -> SType -> (String -> Bool, String -> Bool)
methodDetermination deps declaration ty =
  let owner v = "c" ++ v
      ownerRules = projectDeps (map (\p -> [owner (fst p)]) (classParameters declaration)) (M.findWithDefault compareString [] (className declaration) deps)
      outer = map owner (K.freeUnconstrainedBodyNames ty)
      close local rules names =
        let seeds = append outer names
            improved = K.withoutNames (funDepClosure (append ownerRules rules) seeds) seeds
            known = S.fromList compareString improved
         in (\v -> S.member compareString (owner v) known, \v -> S.member compareString (local v) known)
      -- Only a single prenex group may contain ordinary predicates. The
      -- interleaved HasCallStack groups have no arguments or dependencies.
      walk bound cur =
        case cur of
          SForall _ v _ body ->
            let bound1 = S.insert compareString v bound
             in seq bound1 (walk bound1 body)
          SQualified preds body ->
            if K.isManagedOnlyPreds preds
              then walk bound body
              else
                let local v = if S.member compareString v bound then "m" ++ v else owner v
                    -- The kind-error callback can see a partially applied class.
                    rules (SQuantifiedPredicate _ _ _ _) = []
                    rules (SPredicate cls args) =
                      let positions = M.findWithDefault compareString [] cls deps
                          arity = length args
                          valid i = i >= 0 && i < arity
                       in if all (\(xs, ys) -> all valid xs && all valid ys) positions
                            then projectDeps (map (\arg -> map local (freeType arg)) args) positions
                            else []
                 in close local (concatMap rules preds) (map local (K.freeUnconstrainedBodyNames body))
          _ -> close owner [] []
   in if M.null deps then (\_ -> False, \_ -> False) else walk S.empty ty

checkMethodParameters deps declaration scope (name, ty) = do
  let (determined, _) = methodDetermination deps declaration ty
      missing = filter (\v -> not (determined v)) (K.withoutNames (M.keys scope) (K.freeUnconstrainedBodyNames ty))
  ensure
    (null missing)
    ( "ambiguous class method: "
        ++ ( name
               ++ (" does not mention class parameters " ++ intercalate ", " missing)
           )
    )

validateClassesWith deps ds infos =
  do
    traverseEither
      ( \(Info declaration _ _ _ _) ->
          do
            ensure
              (not (eqString (className declaration) callStackPredicate))
              "HasCallStack is a compiler-managed constraint, not a class"
            let scope = M.fromList compareString (classParameters declaration)
            ensure
              (not (any isCallStackPredicate (superclasses declaration)))
              "HasCallStack is not permitted as a superclass"
            traverseEither (checkAllowedPredicate ds infos scope) (superclasses declaration)
            traverseEither
              ( \(name, ty) -> do
                  _ <- validateMethodSignatureWith (methodDetermination deps declaration ty) ds infos scope name ty
                  Right ()
              )
              (classMethods declaration)
            Right ()
      )
      (M.elems infos)
    checkSuperclassCycles (map (\(Info declaration _ _ _ _) -> declaration) (M.elems infos))

dictionaryDecl :: Map String Info -> Info -> Either String DataDecl
dictionaryDecl infos (Info declaration name ctor _ _) =
  do
    supers <- traverseEither (superclassDictionary infos) (superclasses declaration)
    fields <- traverseEither (fieldIn infos) (append supers (map snd (classMethods declaration)))
    Right (DataDeclK name (classParameters declaration) [ConstructorDecl ctor fields])

selectorDefinitions :: Map String Info -> Info -> Fresh [(String, SAnnotation, SExpr)]
selectorDefinitions infos (Info declaration dict ctor methods supers) =
  do
    superTypes <- freshLift (traverseEither (superclassDictionary infos) (superclasses declaration))
    let signatures =
          append
            (zip supers superTypes)
            (zip (map snd methods) (map snd (classMethods declaration)))
    let parameters = classParameters declaration
    mapFreshStrict
      ( \(selected, (name, ty)) ->
          do
            d <- freshName "dictionary"
            value <- freshName "methodValue"
            let fields =
                  map
                    (\i -> if (i == selected) then Just value else Nothing)
                    (range 0 (length signatures - 1))
            let rhs =
                  SLam
                    d
                    Nothing
                    ( SCase
                        (SVar d)
                        [SAlternative (SConstructorPattern ctor fields) (SVar value)]
                    )
            resultType <- freshLift (methodEvidenceTypeIn infos ty)
            let signature =
                  quantify
                    parameters
                    (SArrow (SCon dict (map (\(n, _) -> STVar n) parameters)) resultType)
            freshPure (name, SAnnotation [] signature, rhs)
      )
      (zip (range 0 (length signatures - 1)) signatures)

methodNames :: [String] -> String
methodNames names =
  ("[" ++ (intercalate "," (map Pretty.prettyString (sortBy compareString names)) ++ "]"))

data InstanceChecks = StrictInstances | SourceInstances [Bool] | CheckedInstances

data InstanceOrigin = InstanceOriginExternal | InstanceOriginLocal Bool

validateOrigins ds infos deps config localFlags instances =
  let check origin inst = validateInstanceFrom ds infos deps origin inst
   in case (localFlags, config) of
        (SourceInstances flags, Just (external, names)) -> do
          let inherited = length instances - length flags
              origins = append (replicate inherited InstanceOriginExternal) (map InstanceOriginLocal flags)
              supplied origin = case origin of InstanceOriginExternal -> True; _ -> False
          ensure (inherited >= 0 && length names == length instances) "instance origin count mismatch"
          traverseEither
            ( \(origin, (name, inst)) -> do
                ensure (if supplied origin then M.member compareString name external else not (M.member compareString name external)) "instance origin mismatch"
                check origin inst
            )
            (zip origins (zip names instances))
        -- Layout replay has only the interface method stubs. Check the
        -- representation's kind, then lower the stubs without constructing
        -- source adapters or requiring their owner's private constructors.
        -- SourceInstances above retains the origin on all imported rows.
        (CheckedInstances, _) ->
          let stub (SInstanceDecl vs ps cls args methods) = SInstanceDecl vs (Surface.realContext ps) cls args methods
              replay inst@(SInstanceDecl _ ps _ _ _) = do
                let context = if isJust (Surface.viaType ps) then drop 1 ps else ps
                ensure (not (any (compose Surface.reservedInstanceOrigin predicateClassTag) context)) "invalid interface instance origin"
                mapEither stub (check InstanceOriginExternal inst)
           in traverseEither replay instances
        (StrictInstances, _) -> traverseEither (check (InstanceOriginLocal False)) instances
        _ -> Left "missing source instance inventory"

validateInstance :: DataEnv -> Map String Info -> SInstanceDecl -> Either String SInstanceDecl
validateInstance ds infos = validateInstanceFrom ds infos M.empty (InstanceOriginLocal False)

validateInstanceFrom ds infos deps origin inst@(SInstanceDecl _ rawContext _ _ _) =
  do
    ensure
      (not (any isCallStackPredicate (instanceContext inst)))
      "HasCallStack is not permitted in an instance context"
    boundValueShared8 <- lookupInfo infos (instanceClass inst)
    case boundValueShared8 of
      Info declaration _ _ _ _ ->
        do
          unique "instance method" (map fst (instanceMethods inst))
          let required = map fst (classMethods declaration)
          let methods = case (origin, instanceVia inst) of
                (InstanceOriginLocal _, Just _) -> Surface.viaMethods declaration
                _ -> instanceMethods inst
          let supplied = map fst methods
          ensure
            (null (Surface.without required supplied) && null (Surface.without supplied required))
            ( "instance methods do not match class "
                ++ ( instanceClass inst
                       ++ ( "; missing "
                              ++ ( methodNames (Surface.without required supplied)
                                     ++ ("; unexpected " ++ methodNames (Surface.without supplied required))
                                 )
                          )
                   )
            )
          unique "instance type variable" (map fst (instanceVariables inst))
          let arguments = instanceHead inst
          let free = S.toList (S.fromList compareString (concatMap K.freeSTypeNamesInOrder arguments))
              strict = case origin of InstanceOriginLocal False -> True; _ -> False
              context = instanceContext inst
              contextVars = S.toList (S.fromList compareString (K.freeSTypeNamesInOrder (SQualified context SBottom)))
              variables = if strict then free else append free contextVars
              explicit = instanceVariables inst
          ensure
            (null (K.withoutNames (map fst explicit) variables))
            "instance variables must occur in the instance head"
          ensure
            (length arguments == length (classParameters declaration))
            ( "class argument arity mismatch: "
                ++ ( instanceClass inst
                       ++ ( " expects "
                              ++ ( showInt (length (classParameters declaration))
                                     ++ (", got " ++ showInt (length arguments))
                                 )
                          )
                   )
            )
          (headVars, headState) <-
            K.inferInstanceHeadKinds
              ds
              (infoClassKinds infos)
              explicit
              (instanceClass inst)
              arguments
          case arguments of
            [SCon _ _] -> Right ()
            [SArrow _ _] -> Right ()
            [_] -> ensure (not strict) "instance head must start with a named type constructor"
            _ -> Right ()
          traverseEither (headType "") arguments
          -- Liberal coverage permits context-only variables, never a quantified premise.
          traverseEither
            ( \predicate -> case predicate of
                SPredicate _ _ -> Right ()
                SQuantifiedPredicate _ _ _ _ -> Left "quantified constraints are not permitted in an instance context"
            )
            context
          ensure
            (not strict || null (K.withoutNames contextVars free))
            "instance context has a variable absent from the head"
          -- Infer context-only variables in the same kind state as the head.
          -- Their admissibility still depends on the closure check below.
          let extra = if strict then [] else K.withoutNames contextVars (map fst headVars)
              (contextKinds, contextState) = K.allocFreshNames extra headState
          -- Infer the representation in the head scope before defaulting. It
          -- demands a dictionary, but is not a given or a termination premise.
          viaPredicates <- case instanceVia inst of
            Nothing -> Right []
            Just via -> do
              ensure (null (K.withoutNames (K.freeSTypeNamesInOrder via) free)) "unbound type variable in deriving via"
              headType "" via
              Right [SPredicate (instanceClass inst) (append (init arguments) [via])]
          vars <-
            K.finishInstanceKinds
              ds
              (infoClassKinds infos)
              (append headVars contextKinds)
              contextState
              (append context viaPredicates)
          let scope = M.fromList compareString vars
          checkPredicate ds infos scope (SPredicate (instanceClass inst) arguments)
          traverseEither (checkPredicate ds infos scope) viaPredicates
          traverseEither
            ( \predicate ->
                case predicate of
                  SPredicate _ args ->
                    do
                      checkPredicate ds infos scope predicate
                      ensure
                        ( not strict
                            || (sumCounts (map typeSize args) < sumCounts (map typeSize arguments))
                            && all
                              ( \a ->
                                  ( sumCounts (map (occurrences a) args)
                                      <= sumCounts (map (occurrences a) arguments)
                                  )
                              )
                              free
                        )
                        "instance context must be structurally smaller than its head"
                  SQuantifiedPredicate _ _ _ _ ->
                    Left "quantified constraints are not permitted in an instance context"
            )
            context
          let rules = if strict then [] else concatMap (predicateDeps deps) context
              close = funDepClosure rules
          ensure (null (Surface.without contextVars (close free))) "instance context has a variable absent from the head"
          traverseEither
            (\(left, right) -> ensure (null (Surface.without right (close left))) "functional dependency coverage condition fails")
            (predicateDeps deps (SPredicate (instanceClass inst) arguments))

          Right
            ( SInstanceDecl
                vars
                rawContext
                (instanceClass inst)
                arguments
                methods
            )

headType :: String -> SType -> Either String InstanceHead
headType prefix ty =
  case ty of
    STVar a -> Right (HVar (prefix ++ a))
    SCon c ts ->
      foldEither
        ( \f a ->
            do
              value <- headType prefix a
              Right (HCon "@" [f, value])
        )
        (HCon c [])
        ts
    STypeApp f a ->
      do
        x <- headType prefix f
        y <- headType prefix a
        Right (HCon "@" [x, y])
    SArrow a b ->
      do
        x <- headType prefix a
        y <- headType prefix b
        Right (HCon "@" [HCon "@" [HCon "->" [], x], y])
    _ -> Left "instance heads must be monotypes"

checkOverlapPair name left right = do
  xs <- left
  ys <- right
  result <- compareHeads headBudget (zip (numberHeads Nothing M.empty True xs) (numberHeads Nothing M.empty False ys)) []
  ensure (case result of HeadsApart _ -> True; _ -> False) ("overlapping instances for " ++ name)

-- The raw entry point checks a prefix on demand. An overlap can precede
-- an invalid or undefined remainder supplied by a caller.
checkOverlap :: [SInstanceDecl] -> Either String ()
checkOverlap instances = case instances of
  [] -> Right ()
  a : rest -> do
    let name = instanceClass a
    traverseEither
      ( \b ->
          if eqString name (instanceClass b)
            then
              checkOverlapPair
                name
                (traverseEither (headType "left:") (instanceHead a))
                (traverseEither (headType "right:") (instanceHead b))
            else Right ()
      )
      rest
    checkOverlap rest

-- Distinct rigid constructors at the left end of an application spine
-- cannot unify. A variable there can absorb an application of any arity.
overlapRoot :: InstanceHead -> Maybe String
overlapRoot ty = case ty of
  HVar _ -> Nothing
  HCon name args -> case args of
    [f, _] -> if eqString name "@" then overlapRoot f else Just name
    _ -> Just name

-- All later rows, rows with a flexible first head, and rigid rows by root.
data OverlapClass a = OverlapClass [a] [a] (Map String [a])

checkValidatedOverlap :: [SInstanceDecl] -> Either String ()
checkValidatedOverlap = checkValidatedOverlapWith Nothing

checkValidatedOverlapWith env instances =
  let emptyClass = OverlapClass [] [] M.empty
      check name left alternatives = case alternatives of
        [] -> Right ()
        (_, right) : rest -> do
          xs <- left
          ys <- right
          result <- compareHeads headBudget (zip xs ys) []
          ensure (case result of HeadsApart _ -> True; _ -> False) ("overlapping instances for " ++ name)
          check name left rest
      -- Build the suffix index backwards, then execute checks in the original
      -- left-to-right order. Merge rigid and wildcard rows by declaration order
      -- so that an overlap and a malformed head retain their original priority.
      build order index checks remaining = case remaining of
        [] -> foldEither (\_ result -> result) () checks
        inst : rest ->
          let name = instanceClass inst
              left = numberedInstance env True inst
              right = numberedInstance env False inst
              row = (order, right)
              root = case traverseEither (headType "") (instanceHead inst) of
                Right (first : _) -> overlapRoot first
                _ -> Nothing
              next candidates updated =
                let newIndex = M.insert compareString name updated index
                 in seq
                      order
                      ( seq
                          candidates
                          ( seq
                              newIndex
                              ( build
                                  (order - 1)
                                  newIndex
                                  (check name left candidates : checks)
                                  rest
                              )
                          )
                      )
           in case M.findWithDefault compareString emptyClass name index of
                OverlapClass allRows wild rigid -> case root of
                  Nothing -> next allRows (OverlapClass (row : allRows) (row : wild) rigid)
                  Just key ->
                    let matching = M.findWithDefault compareString [] key rigid
                        candidates = mergeBy (\a b -> compareInt (fst a) (fst b)) matching wild
                     in next
                          candidates
                          ( OverlapClass
                              (row : allRows)
                              wild
                              (M.insert compareString key (row : matching) rigid)
                          )
   in build 0 M.empty [] (reverse instances)

eqHead :: InstanceHead -> InstanceHead -> Bool
eqHead a b =
  case a of
    HVar x ->
      case b of
        HVar y -> eqString x y
        _ -> False
    HCon x xs ->
      case b of
        HCon y ys -> (eqString x y && eqList eqHead xs ys)
        _ -> False

walkHead :: Map String InstanceHead -> InstanceHead -> InstanceHead
walkHead substitution ty =
  case ty of
    HVar a ->
      case M.lookup compareString a substitution of
        Nothing -> ty
        Just t -> walkHead substitution t
    HCon c ts -> HCon c (map (walkHead substitution) ts)

occursHead :: String -> InstanceHead -> Bool
occursHead a ty =
  case ty of
    HVar b -> eqString a b
    HCon _ ts -> any (occursHead a) ts

overlap :: Map String InstanceHead -> [(InstanceHead, InstanceHead)] -> Bool
overlap substitution equations =
  let rows = append (map (\(name, t) -> (HVar name, t)) (M.toList substitution)) equations
      xs = numberHeads Nothing M.empty True (map fst rows)
      ys = numberHeads Nothing M.empty False (map snd rows)
   in case compareHeads headBudget (zip xs ys) [] of
        Right (HeadsApart _) -> False
        _ -> True

-- Number the original occurrences once, using disjoint ranges on the two
-- sides. Substitutions only point to existing nodes. In particular, binding
-- x to Pair y y never copies the current or future binding of y.
data HeadNode = HeadVariable Int Kind String | HeadConstructor Int Kind String [HeadNode]

data HeadWork = NumberHead InstanceHead | FinishHead String Int

headKind node = case node of
  HeadVariable _ k _ -> k
  HeadConstructor _ k _ _ -> k

headKey node = case node of
  HeadVariable i _ _ -> i
  HeadConstructor i _ _ _ -> i

numberedInstance env left inst = do
  let prefix = if left then "left:" else "right:"
      scope = M.fromList compareString (map (\(n, k) -> (prefix ++ n, k)) (instanceVariables inst))
  heads <- traverseEither (headType prefix) (instanceHead inst)
  Right (numberHeads env scope left heads)

numberHeads env scope left heads =
  let visit i work values = case work of
        [] -> reverse values
        task : rest ->
          let push node =
                let next = i + 2
                 in seq next (seq node (visit next rest (node : values)))
           in case task of
                NumberHead (HVar x) -> push (HeadVariable i (M.findWithDefault compareString Star x scope) x)
                NumberHead (HCon c xs) ->
                  visit i (append (map NumberHead xs) (FinishHead c (length xs) : rest)) values
                FinishHead c count ->
                  let args = reverse (take count values)
                      kind = case env of
                        Nothing -> Star
                        Just ds -> case args of
                          f : _ -> case headKind f of KArrow _ result -> result; _ -> Star
                          [] -> D.constructorKind ds c 0
                      next = i + 2
                      node = HeadConstructor i kind c args
                   in seq kind (seq next (seq node (visit next rest (node : drop count values))))
   in visit (if left then 0 else 1) (map NumberHead heads) []

data HeadResult = HeadsApart Int | HeadsAgree Int | HeadsConflict

headBudget :: Int
headBudget = 1000000

-- Unify only determinants, then compare dependents without making bindings.
-- Check for cycles once, on the completed substitution DAG. This avoids
-- walking an increasingly long chain on every variable binding.
compareHeads :: Int -> [(HeadNode, HeadNode)] -> [(HeadNode, HeadNode)] -> Either String HeadResult
compareHeads fuel determinants dependents =
  let exhausted = Left "instance head comparison work limit exceeded"
      -- Compress variable chains, without ever rewriting the children
      -- of a constructor. Constructor identity remains a stable memo key.
      root remaining subst path t =
        let done = Right (remaining, foldlStrict (\m x -> M.insert compareString x t m) subst path, t)
         in if remaining <= 0
              then exhausted
              else case t of
                HeadVariable _ _ x -> case M.lookup compareString x subst of
                  Nothing -> done
                  Just next -> case next of
                    HeadVariable _ _ _ -> root (remaining - 1) subst (x : path) next
                    _ -> root (remaining - 1) subst path next
                _ -> done
      acyclic count subst active done pending =
        if count <= 0
          then exhausted
          else case pending of
            [] -> compareWork (count - 1) False subst S.empty dependents
            (leaving, node) : rest ->
              let i = headKey node
                  next = count - 1
                  children = case node of
                    HeadVariable _ _ x -> case M.lookup compareString x subst of Just v -> [v]; Nothing -> []
                    HeadConstructor _ _ _ args -> args
               in if leaving
                    then
                      let complete = I.insert i done
                          path = I.delete i active
                       in seq complete (seq path (acyclic next subst path complete rest))
                    else
                      if I.member i done
                        then acyclic next subst active done rest
                        else
                          if I.member i active
                            then Right (HeadsApart next)
                            else
                              let path = I.insert i active
                               in seq path (acyclic next subst path done (append (map (\x -> (False, x)) children) ((True, node) : rest)))
      compareWork count binding bindings seen work =
        if count <= 0
          then exhausted
          else case work of
            [] ->
              if binding
                then acyclic (count - 1) bindings I.empty I.empty (map (\x -> (False, x)) (M.elems bindings))
                else Right (HeadsAgree count)
            (x, y) : rest -> do
              (n, afterLeft, a) <- root (count - 1) bindings [] x
              (next, subst, b) <- root n afterLeft [] y
              let pair = (headKey a, headKey b)
                  order = comparePair compareInt compareInt
                  skip = compareWork next binding subst seen rest
                  different = if binding then Right (HeadsApart next) else Right HeadsConflict
                  bind name target =
                    if binding
                      then
                        let updated = M.insert compareString name target subst
                         in seq updated (compareWork next binding updated seen rest)
                      else different
              if headKey a == headKey b || S.member order pair seen
                then skip
                else
                  if not (Kind.eqKind (headKind a) (headKind b))
                    then different
                    else case (a, b) of
                      (HeadVariable _ _ u, HeadVariable _ _ v) -> if eqString u v then skip else bind u b
                      (HeadVariable _ _ u, _) -> bind u b
                      (_, HeadVariable _ _ v) -> bind v a
                      (HeadConstructor _ _ c xs, HeadConstructor _ _ d ys) ->
                        if eqString c d && length xs == length ys
                          then
                            let visited = S.insert order pair seen
                             in seq visited (compareWork next binding subst visited (append (zip xs ys) rest))
                          else different
   in compareWork fuel True M.empty S.empty determinants

checkFunDepConsistency ds deps instances =
  if M.null deps
    then Right ()
    else do
      let visit (seen, budget) inst =
            let name = instanceClass inst
             in case M.lookup compareString name deps of
                  Nothing -> Right (seen, budget)
                  Just rules -> do
                    left <- numberedInstance (Just ds) True inst
                    let prior = M.findWithDefault compareString [] name seen
                        check right count (xs, ys) = do
                          let pair i = (index left i, index right i)
                          result <- compareHeads count (map pair xs) (map pair ys)
                          case result of
                            HeadsApart n -> Right n
                            HeadsAgree n -> Right n
                            HeadsConflict -> Left "functional dependencies conflict between instance declarations"
                    remaining <- foldEither (\n right -> foldEither (check right) n rules) budget prior
                    renamed <- numberedInstance (Just ds) False inst
                    Right (M.insert compareString name (renamed : prior) seen, remaining)
      foldEither visit (M.empty, headBudget) instances
      Right ()

-- Structural size and occurrence counts are total integer accumulations.
-- Force each update so wide types do not leave a deferred arithmetic chain.
sumCounts :: [Int] -> Int
sumCounts counts = foldlStrict addInt 0 counts

typeSize :: SType -> Int
typeSize ty =
  case ty of
    STVar _ -> 1
    SCon _ xs -> (1 + sumCounts (map typeSize xs))
    STypeApp f a -> (typeSize f + typeSize a)
    SArrow a b -> ((1 + typeSize a) + typeSize b)
    _ -> 1

occurrences :: String -> SType -> Int
occurrences a ty =
  case ty of
    STVar b -> if eqString a b then 1 else 0
    SCon _ xs -> sumCounts (map (occurrences a) xs)
    STypeApp f x -> (occurrences a f + occurrences a x)
    SArrow x y -> (occurrences a x + occurrences a y)
    _ -> 0

-- Planning fixes dictionary arity/provenance, never predicate argument types.
-- Those remain ordinary dictionary-arrow constraints in the existing solver.
data QualifiedBinding
  = QualifiedKnown TermRef [String]
  | QualifiedRepeats TermRef [String] Bool [Int]
  | QualifiedTemplate TermRef Int Int
  | QualifiedRecursive TermRef Int

data SPrefixBound = SPrefixBound SType (Map String SPrefixBound)

-- Per-expression extensions are lexical or explicitly owned by a slot.
-- An unextended predecessor consults its scheme lazily, so lowering a
-- singleton does not traverse every declaration in its crate.
data QualifiedEnv
  = QualifiedEnv
      (Map TermRef (Maybe QualifiedBinding))
      (TermRef -> Maybe QualifiedBinding)

lookupQualified ref (QualifiedEnv bound external) = case M.lookup compareRef ref bound of
  Nothing -> external ref
  Just binding -> binding

putQualified :: TermRef -> QualifiedBinding -> QualifiedEnv -> QualifiedEnv
putQualified ref binding (QualifiedEnv bound external) =
  let next = M.insert compareRef ref (Just binding) bound
   in seq next (QualifiedEnv next external)

putQualifiedMany :: [(TermRef, QualifiedBinding)] -> QualifiedEnv -> QualifiedEnv
putQualifiedMany entries env = case entries of
  [] -> env
  _ ->
    foldlStrict
      (\current (ref, binding) -> putQualified ref binding current)
      env
      (reverse entries)

putQualifiedKnownMany :: [TermRef] -> QualifiedEnv -> QualifiedEnv
putQualifiedKnownMany refs env = case refs of
  [] -> env
  _ ->
    foldlStrict
      (\current ref -> putQualified ref (QualifiedKnown ref []) current)
      env
      (reverse refs)

forgetQualified :: TermRef -> QualifiedEnv -> QualifiedEnv
forgetQualified ref (QualifiedEnv bound external) =
  let next = M.insert compareRef ref Nothing bound
   in seq next (QualifiedEnv next external)

mapFreshStrict :: forall a b. (a -> Fresh b) -> [a] -> Fresh [b]
mapFreshStrict f items =
  Fresh
    ( \start used ->
        let go done count reserved remaining = case remaining of
              [] -> Right (reverse done, count, reserved)
              item : rest -> case runFreshState (f item) count reserved of
                Left err -> Left err
                Right (value, next, names) -> seq next (go (value : done) next names rest)
         in go [] start used items
    )

compareRef = compareTermRef

scopedBinder slots name = case slots of
  [] -> LexicalRef name
  [i] -> DeclRef i name
  _ -> panic "declaration binder arity mismatch"

scopeBinding ref expression = case ref of
  DeclRef i _ -> SDeclScope [i] expression
  _ -> expression

-- Managed evidence is synthesized at each use, never a demand seed.
data WantedScope
  = NamedEvidence [(EvidenceRole, String)]
  | DeclEvidence [(EvidenceRole, TermRef)]
  | SharedEvidence [String] CandidateEnvironment

wantedScope scopes = wantedIn (Dependency.scopeGeneration scopes) Nothing

wantedIn generation owner candidates = case generation of
  Nothing -> NamedEvidence candidates
  Just table ->
    let bind (role, name) =
          ( role,
            case role of
              GivenEvidence -> LexicalRef name
              _ -> case Dependency.generatedNameId table name of
                Just i -> DeclRef i name
                Nothing -> panic "unbound generated evidence candidate"
          )
        refs = map bind candidates
     in case owner of
          Nothing -> DeclEvidence refs
          Just i -> SharedEvidence [] (CandidateEnvironment i refs)

addGivens names scope = case scope of
  NamedEvidence previous -> NamedEvidence (append (map (\n -> (GivenEvidence, n)) names) previous)
  DeclEvidence previous -> DeclEvidence (append (map (\n -> (GivenEvidence, LexicalRef n)) names) previous)
  SharedEvidence previous base -> SharedEvidence (append names previous) base

wantedHole scopes dict = case scopes of
  NamedEvidence choices -> SWanted dict choices
  DeclEvidence choices -> SWantedRefs dict choices
  SharedEvidence _ base -> SWantedScope dict base

-- The lexical evidence frame belongs to the whole closed body. Inner
-- definitions replace it, including an empty reset for a copied binding.
withGivenScope scope body = case scope of
  SharedEvidence givens _ -> SGivenScope givens body
  _ -> body

data QualifiedArgument = OrdinaryArgument Int | ManagedArgument SExpr

data QualifiedExpr = QualifiedExpr Int QualifiedForm

data QualifiedDefinition = QualifiedDefinition TermRef RecursiveMode (Maybe (Int, Int)) QualifiedExpr

data QualifiedForm
  = QualifiedPlain SExpr
  | QualifiedVariable TermRef Int (Maybe Int)
  | QualifiedApply QualifiedExpr QualifiedExpr
  | QualifiedContext (Maybe TermRef) QualifiedExpr [QualifiedArgument]
  | QualifiedLocalLet Binder SExpr QualifiedExpr
  | QualifiedLocalLambda Binder (Maybe SAnnotation) QualifiedExpr
  | QualifiedBindDictionaries [String] QualifiedExpr
  | QualifiedGivenScope [String] QualifiedExpr
  | QualifiedLambda TermRef (Maybe SAnnotation) QualifiedExpr
  | QualifiedLet TermRef (Maybe Int) QualifiedExpr QualifiedExpr
  | QualifiedAnnotation QualifiedExpr SAnnotation
  | QualifiedSignature QualifiedExpr SAnnotation
  | QualifiedCase QualifiedExpr [(SPattern, QualifiedExpr)]
  | QualifiedChecked SType [String] WantedScope QualifiedExpr
  | QualifiedRec [V.Index Declaration] [QualifiedDefinition] QualifiedExpr

-- A first-order concatenation tree. Joining two plans never copies the
-- left operand. Only the observer of a complete plan chooses a projection.
data QualifiedBuild
  = QualifiedBuild [Q.Frame] [Q.Seed] [Q.Use] [(Int, Q.Demand)]
  | BothBuilds QualifiedBuild QualifiedBuild
  | IssueDemand Int Q.Demand QualifiedBuild
  | EndRegion Q.Frame QualifiedBuild
  | ValueRegion Int QualifiedBuild
  | MixedOperand Int QualifiedBuild
  | RecursiveRegion QualifiedBuild

data QualifiedResult = QualifiedResult QualifiedExpr QualifiedBuild | PlainResult Int SExpr

qualifiedEmpty :: QualifiedBuild
qualifiedEmpty = QualifiedBuild [] [] [] []

qualifiedMerge :: QualifiedBuild -> QualifiedBuild -> QualifiedBuild
qualifiedMerge = BothBuilds

qualifiedBuilds :: [QualifiedBuild] -> QualifiedBuild
qualifiedBuilds builds = case builds of
  [] -> qualifiedEmpty
  [one] -> one
  [left, right] -> BothBuilds left right
  _ -> foldlStrict (\rest build -> BothBuilds build rest) qualifiedEmpty (reverse builds)

qualifiedNode :: QualifiedExpr -> Int
qualifiedNode (QualifiedExpr n _) = n

qualifiedExpression :: QualifiedResult -> QualifiedExpr
qualifiedExpression result = case result of
  QualifiedResult expression _ -> expression
  PlainResult node source -> QualifiedExpr node (QualifiedPlain source)

pendingBuild :: QualifiedResult -> QualifiedBuild
pendingBuild result = case result of
  QualifiedResult _ build -> build
  PlainResult node _ -> QualifiedBuild [] [] [] [(node, Q.Empty)]

-- The public builder exposes even disconnected and mixed empty keys.
qualifiedBuild :: QualifiedResult -> QualifiedBuild
qualifiedBuild result = allEquations False (pendingBuild result)

-- A mixed plain operand belongs only to its application. The private
-- closed-plan solver omits that key and gives its parent a forward edge
-- of exactly the same length. The public path restores the original list order.
allEquations :: Bool -> QualifiedBuild -> QualifiedBuild
allEquations compact build =
  let prepend xs ys = case xs of
        [] -> ys
        [x] -> x : ys
        _ -> foldlStrict (\rest x -> x : rest) ys xs
      ordered xs = if compact then xs else reverse xs
      go frames seeds uses nodes job todo =
        case job of
          BothBuilds left right -> go frames seeds uses nodes left (right : todo)
          EndRegion frame next -> go (frame : frames) seeds uses nodes next todo
          IssueDemand node demand next -> case next of
            MixedOperand empty inner ->
              if compact
                then case demand of
                  Q.UnionNodes [l, r] -> go frames seeds uses ((node, Q.RefNode (if empty == l then r else l)) : nodes) inner todo
                  _ -> go frames seeds uses ((node, demand) : nodes) next todo
                else go frames seeds uses ((node, demand) : nodes) next todo
            _ -> go frames seeds uses ((node, demand) : nodes) next todo
          ValueRegion _ next -> go frames seeds uses nodes next todo
          RecursiveRegion next -> go frames seeds uses nodes next todo
          MixedOperand n next -> go frames seeds uses ((n, Q.Empty) : nodes) next todo
          QualifiedBuild a b c d ->
            let fs = prepend a frames
                ss = prepend b seeds
                us = prepend c uses
                ns = prepend d nodes
             in case todo of
                  [] -> QualifiedBuild (ordered fs) (ordered ss) (ordered us) (ordered ns)
                  more : rest -> seq fs (seq ss (seq us (seq ns (go fs ss us ns more rest))))
   in go [] [] [] [] build []

-- Only the private, closed planner makes this distinction. A template
-- use or a recursive link requires the full ordered discovery graph.
data EvidenceShape = NoSeeds | Independent | Linked

evidenceShape :: QualifiedBuild -> EvidenceShape
evidenceShape build =
  let inspect seeded linked todo =
        if seeded && linked
          then Linked
          else case todo of
            [] -> if seeded then Independent else NoSeeds
            job : rest -> case job of
              BothBuilds left right -> inspect seeded linked (left : right : rest)
              IssueDemand _ _ next -> inspect seeded linked (next : rest)
              EndRegion _ next -> inspect seeded linked (next : rest)
              MixedOperand _ next -> inspect seeded linked (next : rest)
              ValueRegion _ next -> inspect seeded linked (next : rest)
              RecursiveRegion next -> inspect seeded True (next : rest)
              QualifiedBuild _ seeds uses _ ->
                let seen = seeded || not (null seeds)
                    edges = linked || not (null uses)
                 in seq seen (seq edges (inspect seen edges rest))
   in inspect False False [build]

-- With no use and no recursive link (closed planner graphs only),
-- forwarders and unions simply propagate each seed to its nearest RHS,
-- checked body or root. Never cross that boundary. Keep each original
-- seed node and owner, including those of closed, dead and signed
-- bindings. No order-sensitive copies exist in this case. Only these
-- boundary sets are read by rendering.
data PendingValues = LastValue | OuterValue Int [Int] [QualifiedBuild] PendingValues

independentEquations :: Int -> QualifiedBuild -> QualifiedBuild
independentEquations root build =
  let gather frames seeds nodes value inputs todo outer =
        case todo of
          [] ->
            let more = (value, Q.UnionNodes inputs) : nodes
             in case outer of
                  LastValue -> QualifiedBuild frames seeds [] more
                  OuterValue id row work earlier -> gather frames seeds more id row work earlier
          job : rest -> case job of
            BothBuilds left right -> gather frames seeds nodes value inputs (right : left : rest) outer
            EndRegion frame next -> gather (frame : frames) seeds nodes value inputs (next : rest) outer
            IssueDemand _ _ next -> gather frames seeds nodes value inputs (next : rest) outer
            MixedOperand _ next -> gather frames seeds nodes value inputs (next : rest) outer
            ValueRegion id next ->
              gather frames seeds nodes id [] [next] (OuterValue value inputs rest outer)
            QualifiedBuild [] [seed] [] [entry] ->
              gather frames (seed : seeds) (entry : nodes) value (fst entry : inputs) rest outer
            QualifiedBuild [] [] [] _ -> gather frames seeds nodes value inputs rest outer
            _ -> allEquations True build
   in gather [] [] [] root [] [build] LastValue

qualifiedId :: Fresh Int
qualifiedId = Fresh (\count used -> Right (count, count + 1, used))

qualifiedFinish :: Int -> Maybe Int -> QualifiedBuild -> Fresh QualifiedBuild
qualifiedFinish owner parent build =
  Fresh (\rank used -> let next = rank + 1 in seq next (Right (EndRegion (Q.Frame owner parent rank) build, next, used)))

qualifiedMake :: QualifiedForm -> Q.Demand -> QualifiedBuild -> Fresh QualifiedResult
qualifiedMake form demand build =
  Fresh (\node used -> let next = node + 1 in seq next (Right (qualifiedAt node form demand build, next, used)))

qualifiedAt :: Int -> QualifiedForm -> Q.Demand -> QualifiedBuild -> QualifiedResult
qualifiedAt node form demand build =
  QualifiedResult (QualifiedExpr node form) (IssueDemand node demand build)

-- Keep Fresh's exact node numbers. A known class-free use has an extra
-- identity for its empty context, even though the context renders nothing.
qualifiedLeaf cost source =
  Fresh (\first used -> let next = first + cost in Right (PlainResult (next - 1) source, next, used))

qualifiedPlain :: SExpr -> Fresh QualifiedResult
qualifiedPlain = qualifiedLeaf 1

qualifiedApplication :: QualifiedResult -> QualifiedResult -> Fresh QualifiedResult
qualifiedApplication left right =
  Fresh (\node used -> Right (applicationAt node left right, node + 1, used))

-- Demand identities, dependencies and order are fixed by Fresh. In the
-- mixed case prepend the one empty equation instead of copying the entire
-- function graph once per plain argument. Its node remains observable.
applicationAt node left right =
  let apply f x build =
        qualifiedAt node (QualifiedApply f x) (Q.UnionNodes [qualifiedNode f, qualifiedNode x]) build
      addEmpty = MixedOperand
   in case (left, right) of
        (PlainResult _ f, PlainResult _ x) -> PlainResult node (SApp f x)
        (PlainResult n _, QualifiedResult x build) -> apply (qualifiedExpression left) x (addEmpty n build)
        (QualifiedResult f build, PlainResult n _) -> apply f (qualifiedExpression right) (addEmpty n build)
        (QualifiedResult f a, QualifiedResult x b) -> apply f x (qualifiedMerge a b)

qualifiedJoin :: QualifiedForm -> [QualifiedResult] -> Fresh QualifiedResult
qualifiedJoin form results = case results of
  [result] -> qualifiedMake form (Q.RefNode (qualifiedNode (qualifiedExpression result))) (pendingBuild result)
  _ -> qualifiedMake form (Q.UnionNodes (map (\result -> qualifiedNode (qualifiedExpression result)) results)) (qualifiedBuilds (map pendingBuild results))

qualifiedClasses :: SType -> [String]
qualifiedClasses ty =
  case scheme ty of (_, ps, _) -> map predicateClassTag ps

qualifiedSeeds :: Int -> [String] -> Fresh QualifiedBuild
qualifiedSeeds owner classes =
  do
    seeds <- mapM (\c -> do n <- qualifiedId; freshPure (Q.Seed n c owner)) classes
    nodes <-
      mapM
        ( \seed -> case seed of
            Q.Seed n _ _ -> do node <- qualifiedId; freshPure (node, Q.SeedNode n)
        )
        seeds
    freshPure (QualifiedBuild [] seeds [] nodes)

qualifiedManagedScope :: QualifiedEnv -> Map String (String, [String])
qualifiedManagedScope env = case lookupQualified (LexicalRef callStackScopeKey) env of
  Just (QualifiedKnown name _) -> M.singleton callStackScopeKey (termRefName name, [])
  _ -> M.empty

-- Conservative pre-lowering filter. Even a class-free predecessor can
-- admit a trial whose operator is only exposed by surface lowering.
hasUnsignedLocalEvidence :: forall a. ClassInventory -> Map String a -> SExpr -> Bool
hasUnsignedLocalEvidence (ClassInventory _ _ _ valueScopes _ methods _ _ _) overloads expression =
  let unsignedMode mode = case mode of InferRecursive -> True; CheckRecursive _ -> False
      unsignedRhs rhs = case rhs of
        SSignature _ (SAnnotation [] _) -> False
        SCallSite _ _ inner -> unsignedRhs inner
        _ -> True
      signedQualified annotation = case annotation of
        SAnnotation [] ty -> not (null (qualifiedClasses ty))
        _ -> False
      rhsQualified rhs = case rhs of
        SSignature _ annotation -> signedQualified annotation
        SCallSite _ _ inner -> rhsQualified inner
        _ -> False
      modeQualified mode = case mode of
        CheckRecursive annotation -> signedQualified annotation
        InferRecursive -> False
      overloadedName name = M.member compareString name methods || M.member compareString name overloads
      overloadedGlobal i name =
        overloadedName name || case Dependency.scopeContext valueScopes of
          Just (Dependency.ClassContext _ _ read) -> case read i of
            Just (classes, _) -> not (null classes)
            Nothing -> False
          Nothing -> False
      patternSeed pat = case pat of
        SStringPattern _ -> True
        SOverloadedStringPattern _ _ _ -> True
        SIndexedStringPattern _ _ _ -> True
        SNestedPattern _ ps -> any patternSeed ps
        SAsPattern _ inner -> patternSeed inner
        SLocalAsPattern _ inner -> patternSeed inner
        SLazyPattern inner -> patternSeed inner
        SInfixPatternChain first items -> patternSeed first || any (\(_, p) -> patternSeed p) items
        SRecordPattern _ fields -> any (\(_, p) -> patternSeed p) fields
        _ -> False
      walk inLocal localQual expr =
        let statement item = case item of
              SDoBind pat e -> (inLocal && patternSeed pat) || walk inLocal localQual e
              SDoThen e -> walk inLocal localQual e
              SDoLet _ Nothing e -> localQual || walk True localQual e
              SDoLet _ (Just annotation) e -> walk False (localQual || signedQualified annotation) e
              SDoLetRec defs ->
                let nextQual = localQual || any (\(_, mode, _) -> modeQualified mode) defs
                 in any
                      ( \(_, mode, e) ->
                          if unsignedMode mode then nextQual || walk True nextQual e else walk False nextQual e
                      )
                      defs
         in case expr of
              SVar name -> inLocal && overloadedName name
              SGlobal i name -> inLocal && overloadedGlobal i name
              SLocalLet _ rhs body ->
                let nextQual = localQual || rhsQualified rhs
                    rhsHit = if unsignedRhs rhs then nextQual || walk True nextQual rhs else walk False nextQual rhs
                 in rhsHit || walk inLocal nextQual body
              SLet _ rhs body ->
                let nextQual = localQual || rhsQualified rhs
                    rhsHit = if unsignedRhs rhs then nextQual || walk True nextQual rhs else walk False nextQual rhs
                 in rhsHit || walk inLocal nextQual body
              SLocalRec defs body ->
                let nextQual = localQual || any (\(_, mode, _) -> modeQualified mode) defs
                    defsHit =
                      any
                        ( \(_, mode, rhs) ->
                            if unsignedMode mode then nextQual || walk True nextQual rhs else walk False nextQual rhs
                        )
                        defs
                 in defsHit || walk inLocal nextQual body
              SLetRec defs body ->
                let nextQual = localQual || any (\(_, mode, _) -> modeQualified mode) defs
                    defsHit =
                      any
                        ( \(_, mode, rhs) ->
                            if unsignedMode mode then nextQual || walk True nextQual rhs else walk False nextQual rhs
                        )
                        defs
                 in defsHit || walk inLocal nextQual body
              SDeclScope _ body -> walk inLocal localQual body
              SSourceDefinition body -> walk inLocal localQual body
              SCallSite _ _ body -> walk inLocal localQual body
              SGivenScope _ body -> walk inLocal localQual body
              SBindDictionaries _ body -> walk inLocal localQual body
              SLocalLambda _ _ body -> walk inLocal localQual body
              SLam _ _ body -> walk inLocal localQual body
              SApp a b -> walk inLocal localQual a || walk inLocal localQual b
              SAnn a _ -> walk inLocal localQual a
              SSignature a _ -> walk inLocal localQual a
              SChecked _ a -> walk False localQual a
              SCase scrutinee branches ->
                walk inLocal localQual scrutinee
                  || any (\(SAlternative pat body) -> (inLocal && patternSeed pat) || walk inLocal localQual body) branches
              SDo statements body -> inLocal || any statement statements || walk inLocal localQual body
              SEquations rows ->
                any
                  ( \(pats, body) ->
                      (inLocal && any patternSeed pats) || walk inLocal localQual body
                  )
                  rows
              SSharedBind pat a b c d ->
                (inLocal && patternSeed pat)
                  || walk inLocal localQual a
                  || walk inLocal localQual b
                  || walk inLocal localQual c
                  || walk inLocal localQual d
              SInfixChain first items -> walk inLocal localQual first || any (\(_, rhs) -> walk inLocal localQual rhs) items
              SLeftSection e _ -> walk inLocal localQual e
              SRightSection _ e -> walk inLocal localQual e
              SUnaryNeg e -> walk inLocal localQual e
              SRecordConstruct _ fields -> any (\(_, e) -> walk inLocal localQual e) fields
              SRecordUpdate e fields -> walk inLocal localQual e || any (\(_, v) -> walk inLocal localQual v) fields
              SGuard cond body fallback -> walk inLocal localQual cond || walk inLocal localQual body || walk inLocal localQual fallback
              SGuardFail -> False
              SFixityScope _ body -> walk inLocal localQual body
              _ -> False
   in walk False False expression

isDirectWantedExpr :: SExpr -> Bool
isDirectWantedExpr expr = case expr of
  SWanted _ _ -> True
  SWantedRefs _ _ -> True
  SWantedScope _ _ -> True
  SGivenScope _ body -> isDirectWantedExpr body
  _ -> False

data DirectEvidenceWork
  = DirectExpr QualifiedExpr
  | DirectArgs [QualifiedArgument]
  | DirectBranches [(SPattern, QualifiedExpr)]
  | DirectDefs [QualifiedDefinition]

hasDirectEvidence :: QualifiedExpr -> Bool
hasDirectEvidence root =
  let go todo = case todo of
        [] -> False
        DirectExpr (QualifiedExpr _ form) : rest -> case form of
          QualifiedContext _ source arguments ->
            go (DirectExpr source : DirectArgs arguments : rest)
          QualifiedApply a b -> go (DirectExpr a : DirectExpr b : rest)
          QualifiedLocalLet _ _ body -> go (DirectExpr body : rest)
          QualifiedLocalLambda _ _ body -> go (DirectExpr body : rest)
          QualifiedBindDictionaries _ body -> go (DirectExpr body : rest)
          QualifiedGivenScope _ body -> go (DirectExpr body : rest)
          QualifiedLambda _ _ body -> go (DirectExpr body : rest)
          QualifiedLet _ _ rhs body -> go (DirectExpr rhs : DirectExpr body : rest)
          QualifiedAnnotation source _ -> go (DirectExpr source : rest)
          QualifiedSignature source _ -> go (DirectExpr source : rest)
          QualifiedCase source branches -> go (DirectExpr source : DirectBranches branches : rest)
          QualifiedChecked _ _ _ source -> go (DirectExpr source : rest)
          QualifiedRec _ definitions body -> go (DirectExpr body : DirectDefs definitions : rest)
          _ -> go rest
        DirectArgs args : rest -> case args of
          [] -> go rest
          ManagedArgument expr : more ->
            if isDirectWantedExpr expr then True else go (DirectArgs more : rest)
          OrdinaryArgument _ : more -> go (DirectArgs more : rest)
        DirectBranches branches : rest -> case branches of
          [] -> go rest
          (_, body) : more -> go (DirectExpr body : DirectBranches more : rest)
        DirectDefs defs : rest -> case defs of
          [] -> go rest
          QualifiedDefinition _ _ _ rhs : more -> go (DirectExpr rhs : DirectDefs more : rest)
   in go [DirectExpr root]

directWantedHole :: WantedScope -> String -> SExpr
directWantedHole candidates dict = case candidates of
  SharedEvidence givens base ->
    let hole = SWantedScope dict base
     in if null givens then hole else SGivenScope givens hole
  _ -> wantedHole candidates dict

qualifiedEvidence ::
  Maybe (String, SourceSpan) ->
  Int ->
  QualifiedEnv ->
  String ->
  QualifiedResult ->
  [String] ->
  Fresh QualifiedResult
qualifiedEvidence = qualifiedEvidenceWith Nothing

qualifiedEvidenceWith = qualifiedEvidenceIn Nothing

qualifiedEvidenceIn direct grouped site owner env hint source classes = do
  original <-
    mapFreshStrict
      ( \classId ->
          if eqString classId callStackPredicate
            then do
              evidence <- callSiteEvidence site hint (qualifiedManagedScope env)
              freshPure (ManagedArgument evidence, qualifiedEmpty)
            else case direct of
              Just (infos, candidates) ->
                if eqString classId quantifiedClassToken
                  then freshPure (ManagedArgument (directWantedHole candidates quantifiedClassToken), qualifiedEmpty)
                  else do
                    info <- freshLift (lookupInfo infos classId)
                    case info of
                      Info _ dict _ _ _ ->
                        freshPure (ManagedArgument (directWantedHole candidates dict), qualifiedEmpty)
              Nothing -> do
                seed <- qualifiedId
                node <- qualifiedId
                freshPure
                  ( OrdinaryArgument seed,
                    QualifiedBuild
                      []
                      [Q.Seed seed classId owner]
                      []
                      [(node, Q.SeedNode seed)]
                  )
      )
      classes
  let select done position previous ordinals values = case (ordinals, values) of
        (parent : more, entry : rest) ->
          let nextPos = position + 1
           in if parent == position
                then
                  let nextPrev = IM.insert position (fst entry) previous
                   in seq nextPos (seq nextPrev (select (entry : done) nextPos nextPrev more rest))
                else case IM.lookup parent previous of
                  Nothing -> append (reverse done) values
                  Just old -> seq nextPos (select ((old, qualifiedEmpty) : done) nextPos previous more rest)
        _ -> append (reverse done) values
      arguments = case grouped of Nothing -> original; Just (_, ordinals) -> select [] 0 IM.empty ordinals original
      build = qualifiedBuilds (map snd arguments)
  case allEquations False build of
    QualifiedBuild _ _ _ nodes ->
      qualifiedMake
        ( QualifiedContext
            ( case grouped of
                Nothing -> Nothing
                Just (callee, _) -> callee
            )
            (qualifiedExpression source)
            (map fst arguments)
        )
        (Q.UnionNodes (map fst nodes))
        (qualifiedMerge (pendingBuild source) build)
    _ -> freshFail "unfinished evidence context"

qualifiedKnown ::
  Maybe (String, SourceSpan) ->
  Int ->
  QualifiedEnv ->
  String ->
  TermRef ->
  [String] ->
  Fresh QualifiedResult
qualifiedKnown = qualifiedKnownIn Nothing

qualifiedKnownIn direct site owner env hint name classes = case classes of
  [] -> qualifiedLeaf 2 (referenceExpr name)
  _ -> do
    source <- qualifiedPlain (referenceExpr name)
    qualifiedEvidenceIn direct Nothing site owner env hint source classes

-- Visit an application tree in function/argument order, including mixed
-- calls. Only a leaf that needs the general planner enters a new Fresh
-- action. A site attached to the operator does not extend to its argument.
data ApplicationWork
  = FinishApplication
  | PlanOperand (Maybe (String, SourceSpan)) SExpr ApplicationWork
  | ApplyOperator QualifiedResult ApplicationWork

planApplication = planApplicationUsing True

-- The public plain-lambda helper declines local uses and restarts the
-- fallback with the original supply if any leaf needs evidence.
plainLambdaApplication env body fallback = case body of
  SApp operator operand ->
    let decline _ _ _ = freshFail "not a plain application"
        attempt = planApplicationUsing False env decline Nothing operator operand
     in Fresh
          ( \count used -> case runFreshState attempt count used of
              Left _ -> runFreshState fallback count used
              Right result -> Right result
          )
  _ -> fallback

planApplicationUsing allowLocal env other site operator operand =
  Fresh (applicationStep allowLocal env (\fn at term -> runFreshState (other fn at term)) site operator operand)

applicationStep ::
  Bool ->
  QualifiedEnv ->
  (Bool -> Maybe (String, SourceSpan) -> SExpr -> Int -> Set String -> Either String (QualifiedResult, Int, Set String)) ->
  Maybe (String, SourceSpan) ->
  SExpr ->
  SExpr ->
  Int ->
  Set String ->
  Either String (QualifiedResult, Int, Set String)
applicationStep allowLocal env other site operator operand first reserved =
  let resume result next used work = case work of
        FinishApplication -> Right (result, next, used)
        PlanOperand at x rest -> visit False at x next used (ApplyOperator result rest)
        ApplyOperator f rest ->
          let applied = applicationAt next f result
              after = next + 1
           in seq after (seq applied (resume applied after used rest))
      visit function at expr count used work =
        let emit value cost =
              let after = count + cost
               in seq after (resume (PlainResult (after - 1) value) after used work)
            ordinary = case other function at expr count used of
              Left e -> Left e
              Right (result, next, reserved) -> seq next (resume result next reserved work)
            reference ref cost = case lookupQualified ref env of
              Nothing -> emit expr cost
              Just (QualifiedKnown name []) -> emit (referenceExpr name) 2
              _ -> ordinary
         in case expr of
              SApp f x -> visit True at f count used (PlanOperand at x work)
              SCallSite name location body ->
                let asFunction = function || (eqString name "an expression type signature" && managedAnnotation body)
                 in seq asFunction (visit asFunction (Just (name, location)) body count used work)
              SLocalUse binder -> if allowLocal then reference (LocalRef binder) 2 else ordinary
              SGlobal i hint -> reference (DeclRef i hint) 1
              SVar name -> if eqString name stackIntrinsic then ordinary else reference (LexicalRef name) 1
              SIntLit _ -> emit expr 1
              SDoubleLit _ -> emit expr 1
              SStringLit _ -> emit expr 1
              SBoolLit _ -> emit expr 1
              SPrimitive _ -> emit expr 1
              SConstructor _ -> emit expr 1
              _ -> ordinary
   in visit True site operator first reserved (PlanOperand site operand FinishApplication)

planQualifiedFunction ::
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Int ->
  QualifiedEnv ->
  WantedScope ->
  SExpr ->
  Fresh QualifiedResult
planQualifiedFunction = planQualifiedFunctionUsing False False

data PlanUnaryFrame
  = WrapLocalLambda Binder (Maybe SAnnotation)
  | WrapGivenScope [String]

wrapPlanUnary ::
  QualifiedResult ->
  Int ->
  Set String ->
  [PlanUnaryFrame] ->
  Either String (QualifiedResult, Int, Set String)
wrapPlanUnary result n reserved pending = case pending of
  [] -> seq result (seq n (Right (result, n, reserved)))
  frame : more ->
    let after = n + 1
        wrapped = case frame of
          WrapLocalLambda binder annotation -> case result of
            PlainResult _ e -> PlainResult n (SLocalLambda binder annotation e)
            QualifiedResult e build -> qualifiedAt n (QualifiedLocalLambda binder annotation e) (Q.RefNode (qualifiedNode e)) build
          WrapGivenScope names -> case result of
            PlainResult _ e -> PlainResult n (SGivenScope names e)
            QualifiedResult e build -> qualifiedAt n (QualifiedGivenScope names e) (Q.RefNode (qualifiedNode e)) build
     in seq wrapped (seq after (wrapPlanUnary wrapped after reserved more))

planQualifiedFunctionUsing = planQualifiedFunctionWithKinds M.empty

planQualifiedFunctionWithKinds outerTypeScope directLocal inLocal site valueScopes ds infos owner env candidates expression =
  Fresh (planFunctionStepWithKinds outerTypeScope directLocal inLocal site valueScopes ds infos owner env candidates expression)

planFunctionStep ::
  Bool ->
  Bool ->
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Int ->
  QualifiedEnv ->
  WantedScope ->
  SExpr ->
  Int ->
  Set String ->
  Either String (QualifiedResult, Int, Set String)
planFunctionStep = planFunctionStepWithKinds M.empty

planFunctionStepWithKinds ::
  Map String Kind ->
  Bool ->
  Bool ->
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Int ->
  QualifiedEnv ->
  WantedScope ->
  SExpr ->
  Int ->
  Set String ->
  Either String (QualifiedResult, Int, Set String)
planFunctionStepWithKinds outerTypeScope directLocal inLocal site valueScopes ds infos owner env candidates expression count used =
  let finish outcome frames = case outcome of
        Left err -> Left err
        Right (result, n, reserved) -> wrapPlanUnary result n reserved frames
      descend curKinds curSite curScopes curEnv curExpr frames = case curExpr of
        SSourceDefinition body ->
          let nextEnv = forgetQualified (LexicalRef callStackScopeKey) curEnv
           in seq nextEnv (descend M.empty curSite curScopes nextEnv body frames)
        SGivenScope names body ->
          let nextScopes = Dependency.nestedScopes curScopes
           in seq nextScopes (descend curKinds curSite nextScopes curEnv body (WrapGivenScope names : frames))
        SCallSite name location body ->
          descend curKinds (Just (name, location)) curScopes curEnv body frames
        SAnn rhs (SAnnotation [] ty) ->
          if null (qualifiedClasses ty)
            then finish (planAtCountWithKinds curKinds directLocal inLocal [] curSite curScopes ds infos owner curEnv candidates curExpr count used) frames
            else
              let action = do
                    source <- planQualifiedSignedWithKinds curKinds directLocal curSite curScopes ds infos owner curEnv candidates rhs ty
                    let direct = if directLocal && inLocal then Just (infos, candidates) else Nothing
                    qualifiedEvidenceIn direct Nothing curSite owner curEnv "an expression type signature" source (qualifiedClasses ty)
               in finish (runFreshState action count used) frames
        _ -> finish (planAtCountWithKinds curKinds directLocal inLocal [] curSite curScopes ds infos owner curEnv candidates curExpr count used) frames
   in descend outerTypeScope site valueScopes env expression []

copiedBinding rhs = case rhs of
  SSourceDefinition _ -> True
  SSignature inner _ -> copiedBinding inner
  SAnn inner _ -> copiedBinding inner
  SCallSite _ _ inner -> copiedBinding inner
  _ -> False

-- A resolved closed local has the same empty demand as its named plan.
-- Keep Fresh aligned with qualifiedKnown, qualifiedJoin and qualifiedApplication.
reserveLocalNodes :: Int -> SExpr -> Fresh Int
reserveLocalNodes extra expression =
  let next acc todo = seq acc (case todo of [] -> acc; more : rest -> go acc more rest)
      go acc term todo = case term of
        SLocalUse _ -> next (acc + 2) todo
        -- The unsigned let allocates a frame, a frame rank and the let node.
        SLocalLet _ rhs body ->
          let acc' = acc + 3
           in seq acc' (go acc' rhs (body : todo))
        SLocalLambda _ _ body ->
          let acc' = acc + 1
           in seq acc' (go acc' body todo)
        SApp a b ->
          let acc' = acc + 1
           in seq acc' (go acc' a (b : todo))
        SCallSite _ _ body -> go acc body todo
        _ -> next (acc + 1) todo
   in Fresh
        ( \first used ->
            let start = first + extra
                total = seq start (go start expression [])
             in seq total (Right (total - 1, total, used))
        )

qualifiedLocal expression = do
  node <- reserveLocalNodes 0 expression
  freshPure (PlainResult node (eraseCallSites expression))

planQualified ::
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Int ->
  QualifiedEnv ->
  WantedScope ->
  SExpr ->
  Fresh QualifiedResult
planQualified = planQualifiedUsing False False

planQualifiedUsing = planQualifiedWithKinds M.empty

planQualifiedWithKinds outerTypeScope directLocal inLocal = planQualifiedAtWithKinds outerTypeScope directLocal inLocal []

planQualifiedAt = planQualifiedAtUsing False False

planQualifiedAtUsing = planQualifiedAtWithKinds M.empty

planQualifiedAtWithKinds outerTypeScope directLocal inLocal slots site valueScopes ds infos owner env candidates expression =
  Fresh (planAtCountWithKinds outerTypeScope directLocal inLocal slots site valueScopes ds infos owner env candidates expression)

-- The name set is deliberately lazy. Only a name allocation (not a
-- fresh node number) needs to inspect the reservations.
planAtCount ::
  Bool ->
  Bool ->
  [V.Index Declaration] ->
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Int ->
  QualifiedEnv ->
  WantedScope ->
  SExpr ->
  Int ->
  Set String ->
  Either String (QualifiedResult, Int, Set String)
planAtCount = planAtCountWithKinds M.empty

planAtCountWithKinds ::
  Map String Kind ->
  Bool ->
  Bool ->
  [V.Index Declaration] ->
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Int ->
  QualifiedEnv ->
  WantedScope ->
  SExpr ->
  Int ->
  Set String ->
  Either String (QualifiedResult, Int, Set String)
planAtCountWithKinds outerTypeScope directLocal inLocal slots site valueScopes ds infos owner env candidates expression count used =
  let finish outcome frames = case outcome of
        Left err -> Left err
        Right (result, n, reserved) -> wrapPlanUnary result n reserved frames
      descend curKinds curSlots curSite curScopes curEnv curExpr frames =
        let emit cost term =
              let after = count + cost
                  result = PlainResult (after - 1) term
               in seq after (wrapPlanUnary result after used frames)
            general =
              finish
                (runFreshState (planEvidenceBoundaryWithKinds curKinds directLocal inLocal curSlots curSite curScopes ds infos owner curEnv candidates curExpr) count used)
                frames
            reference ref cost = case lookupQualified ref curEnv of
              Nothing -> emit cost curExpr
              Just (QualifiedKnown name []) -> emit 2 (referenceExpr name)
              Just (QualifiedRecursive name source) ->
                let next = count + 1
                    result = qualifiedAt count (QualifiedVariable name source Nothing) (Q.RefNode source) qualifiedEmpty
                 in seq next (wrapPlanUnary result next used frames)
              Just (QualifiedTemplate name frame source) ->
                let next = count + 2
                    result = qualifiedAt (count + 1) (QualifiedVariable name source (Just count)) (Q.InstantiateNode count source) (QualifiedBuild [] [] [Q.Use count frame owner] [])
                 in seq next (wrapPlanUnary result next used frames)
              _ -> general
         in case curExpr of
              SDeclScope ids body -> descend curKinds ids curSite curScopes curEnv body frames
              SLocalLambda binder annotation body ->
                if (case annotation of Just (SAnnotation _ ty) -> qualified ty; Nothing -> False)
                  then general
                  else
                    let nextEnv = if isJust (lookupQualified (LocalRef binder) curEnv) then forgetQualified (LocalRef binder) curEnv else curEnv
                        nextScopes = Dependency.nestedScopes curScopes
                     in seq nextEnv (seq nextScopes (descend curKinds [] curSite nextScopes nextEnv body (WrapLocalLambda binder annotation : frames)))
              SLocalUse binder -> reference (LocalRef binder) 2
              SGlobal i hint -> reference (DeclRef i hint) 1
              SVar name -> if eqString name stackIntrinsic then general else reference (LexicalRef name) 1
              SSourceDefinition body ->
                let nextEnv = forgetQualified (LexicalRef callStackScopeKey) curEnv
                 in seq nextEnv (descend M.empty [] curSite curScopes nextEnv body frames)
              SCallSite name location value ->
                if eqString name "an expression type signature" && managedAnnotation value
                  then general
                  else descend curKinds [] (Just (name, location)) curScopes curEnv value frames
              SGivenScope names body ->
                let nextScopes = Dependency.nestedScopes curScopes
                 in seq nextScopes (descend curKinds [] curSite nextScopes curEnv body (WrapGivenScope names : frames))
              SApp a b ->
                let nested = Dependency.nestedScopes curScopes
                    other function at term i u =
                      if function
                        then planFunctionStepWithKinds curKinds directLocal inLocal at nested ds infos owner curEnv candidates term i u
                        else planAtCountWithKinds curKinds directLocal inLocal [] at nested ds infos owner curEnv candidates term i u
                 in seq nested (finish (applicationStep True curEnv other curSite a b count used) frames)
              SIntLit _ -> emit 1 curExpr
              SDoubleLit _ -> emit 1 curExpr
              SStringLit _ -> emit 1 curExpr
              SBoolLit _ -> emit 1 curExpr
              SPrimitive _ -> emit 1 curExpr
              SConstructor _ -> emit 1 curExpr
              _ -> general
   in descend outerTypeScope slots site valueScopes env expression []

planEvidenceBoundary ::
  Bool ->
  Bool ->
  [V.Index Declaration] ->
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Int ->
  QualifiedEnv ->
  WantedScope ->
  SExpr ->
  Fresh QualifiedResult
planEvidenceBoundary = planEvidenceBoundaryWithKinds M.empty

planEvidenceBoundaryWithKinds ::
  Map String Kind ->
  Bool ->
  Bool ->
  [V.Index Declaration] ->
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Int ->
  QualifiedEnv ->
  WantedScope ->
  SExpr ->
  Fresh QualifiedResult
planEvidenceBoundaryWithKinds outerTypeScope directLocal inLocal slots site valueScopes ds infos owner env candidates expression =
  let direct = if directLocal && inLocal then Just (infos, candidates) else Nothing
      recur = planQualifiedWithKinds outerTypeScope directLocal inLocal
   in case expression of
        SLocalLambda binder annotation body ->
          planQualifiedLambdaWithKinds outerTypeScope directLocal inLocal site valueScopes ds infos owner env candidates (LocalRef binder) annotation body
        SLocalLet binder (SSignature rhs (SAnnotation [] ty)) body ->
          planSignedLetWithKinds outerTypeScope directLocal inLocal site valueScopes ds infos owner env candidates (LocalRef binder) rhs ty body
        -- Pattern lowering can bind the scrutinee by a generated name. An
        -- indexed alias must use that binding's demand plan, including the
        -- identities consumed when its evidence context is empty.
        SLocalLet binder rhs body ->
          if needsClassTranslation rhs
            || any
              ( \ref -> case ref of
                  DeclRef _ _ -> True
                  _ -> isJust (lookupQualified ref env)
              )
              (Dependency.valueOccurrences True False rhs)
            || any (\ref -> isJust (lookupQualified ref env)) (Dependency.recursiveLocalReads rhs)
            then planQualifiedLetWithKinds outerTypeScope directLocal True inLocal site valueScopes ds infos owner env candidates (LocalRef binder) rhs body
            else do
              -- The RHS has no declaration or enclosing evidence binding to instantiate.
              _ <- reserveLocalNodes 2 rhs
              let value = eraseCallSites rhs
                  scope = if isJust (lookupQualified (LocalRef binder) env) then forgetQualified (LocalRef binder) env else env
              right <- recur site valueScopes ds infos owner scope candidates body
              qualifiedLocalLet binder value right
        SLocalUse binder -> planReferenceIn direct site owner env (LocalRef binder)
        SGlobal i hint -> planReferenceIn direct site owner env (DeclRef i hint)
        SCallSite name location value -> planQualifiedFunctionWithKinds outerTypeScope directLocal inLocal (Just (name, location)) valueScopes ds infos owner env candidates value
        SVar x ->
          if eqString x stackIntrinsic
            then do
              stack <- currentCallStack (qualifiedManagedScope env)
              qualifiedPlain stack
            else planReferenceIn direct site owner env (LexicalRef x)
        SLam x annotation body -> planQualifiedLambdaWithKinds outerTypeScope directLocal inLocal site valueScopes ds infos owner env candidates (scopedBinder slots x) annotation body
        SBindDictionaries names body -> do
          let scope = putQualifiedKnownMany (map LexicalRef names) env
          result <- recur site (Dependency.nestedScopes valueScopes) ds infos owner scope candidates body
          case result of
            PlainResult _ value -> qualifiedPlain (SBindDictionaries names value)
            _ -> qualifiedJoin (QualifiedBindDictionaries names (qualifiedExpression result)) [result]
        SLet x (SSignature rhs (SAnnotation [] ty)) body ->
          planSignedLetWithKinds outerTypeScope directLocal inLocal site valueScopes ds infos owner env candidates (scopedBinder slots x) rhs ty body
        SLet x rhs body ->
          planQualifiedLetWithKinds
            outerTypeScope
            directLocal
            (inLocal || null slots)
            inLocal
            site
            valueScopes
            ds
            infos
            owner
            env
            candidates
            (scopedBinder slots x)
            rhs
            body
        SSignature rhs (SAnnotation existential ty) ->
          if null existential
            then do
              translated <- freshLift (translateLocalSchemeIn ds infos outerTypeScope ty)
              result <- planQualifiedSignedWithKinds outerTypeScope directLocal site valueScopes ds infos owner env candidates rhs ty
              qualifiedJoin
                (QualifiedSignature (qualifiedExpression result) (SAnnotation [] translated))
                [result]
            else do
              freshLift (ensure (null (qualifiedClasses ty)) "qualified annotations cannot bind existentials")
              result <- recur site valueScopes ds infos owner env candidates rhs
              qualifiedJoin
                (QualifiedSignature (qualifiedExpression result) (SAnnotation existential ty))
                [result]
        SAnn rhs (SAnnotation existential ty) ->
          if not (null (qualifiedClasses ty))
            then do
              freshLift (ensure (null existential) "qualified annotations cannot bind existentials")
              planQualifiedSignedWithKinds outerTypeScope directLocal site valueScopes ds infos owner env candidates rhs ty
            else do
              result <- recur site valueScopes ds infos owner env candidates rhs
              ty2 <- if null existential then freshLift (translateLocalSchemeIn ds infos outerTypeScope ty) else freshPure ty
              qualifiedJoin
                (QualifiedAnnotation (qualifiedExpression result) (SAnnotation existential ty2))
                [result]
        SCase rhs branches ->
          do
            result <- recur site valueScopes ds infos owner env candidates rhs
            let planBranches done count used remaining = case remaining of
                  [] -> Right (done, count, used)
                  SAlternative pattern body : rest ->
                    let scope = putQualifiedKnownMany (Desugar.patternTermRefs pattern) env
                        action = recur site (Dependency.nestedScopes valueScopes) ds infos owner scope candidates body
                     in case runFreshState action count used of
                          Left message -> Left message
                          Right (branch, next, reserved) -> seq next (planBranches ((pattern, branch) : done) next reserved rest)
            reversed <- Fresh (\count used -> planBranches [] count used branches)
            let plain done remaining = case remaining of
                  [] -> Just done
                  (p, PlainResult _ body) : rest -> plain (SAlternative p body : done) rest
                  _ -> Nothing
                planned = reverse reversed
                joinCase =
                  qualifiedJoin
                    ( QualifiedCase
                        (qualifiedExpression result)
                        (map (\(p, r) -> (p, qualifiedExpression r)) planned)
                    )
                    (result : map snd planned)
            case result of
              PlainResult _ source -> case plain [] reversed of
                Just alternatives -> qualifiedPlain (SCase source alternatives)
                Nothing -> joinCase
              _ -> joinCase
        SDo _ _ -> recur site valueScopes ds infos owner env candidates (Desugar.desugarDo expression)
        SLetRec definitions body ->
          let member make (name, mode, rhs) = (make name, mode, rhs)
              refs =
                if null slots
                  then map (member LexicalRef) definitions
                  else zipWith (\i -> member (DeclRef i)) slots definitions
           in planQualifiedRecursiveWithKinds outerTypeScope directLocal inLocal slots site valueScopes ds infos owner env candidates refs body
        SLocalRec definitions body ->
          planQualifiedRecursiveWithKinds
            outerTypeScope
            directLocal
            inLocal
            []
            site
            valueScopes
            ds
            infos
            owner
            env
            candidates
            (map (\(b, mode, rhs) -> (LocalRef b, mode, rhs)) definitions)
            body
        SSharedBind _ _ _ _ _ -> freshFail "shared do bind escaped surface lowering"
        SInfixChain _ _ -> freshFail "infix chain escaped frontend lowering"
        SLeftSection _ _ -> freshFail "left operator section escaped frontend lowering"
        SRightSection _ _ -> freshFail "right operator section escaped frontend lowering"
        SUnaryNeg _ -> freshFail "unary negation escaped frontend lowering"
        SRecordConstruct _ _ -> freshFail "record construction escaped frontend lowering"
        SRecordUpdate _ _ -> freshFail "record update escaped frontend lowering"
        SGuard _ _ _ -> freshFail "guard expression escaped surface lowering"
        SGuardFail -> freshFail "guard failure escaped surface lowering"
        SFixityScope _ _ -> freshFail "local fixity scope escaped frontend lowering"
        SEquations _ -> freshFail "surface equations escaped lowering"
        SWanted _ _ -> freshFail "dictionary holes are reserved for dictionary translation"
        SChecked _ _ -> freshFail "checked source forms are reserved for dictionary translation"
        _ -> qualifiedPlain expression

planQualifiedLambda = planQualifiedLambdaUsing False False

planQualifiedLambdaUsing = planQualifiedLambdaWithKinds M.empty

planQualifiedLambdaWithKinds outerTypeScope directLocal inLocal site valueScopes ds infos owner env candidates ref annotation body =
  do
    translated <- case annotation of
      Nothing -> freshPure Nothing
      Just (SAnnotation existential ty) ->
        do
          ty2 <-
            if null existential
              then freshLift (translateLocalSchemeIn ds infos outerTypeScope ty)
              else freshPure ty
          freshPure (Just (SAnnotation existential ty2))
    let classes = case annotation of
          Nothing -> []
          Just (SAnnotation _ ty) -> qualifiedClasses ty
    let scope = putQualified ref (QualifiedKnown ref classes) env
    result <- planQualifiedWithKinds outerTypeScope directLocal inLocal site (Dependency.nestedScopes valueScopes) ds infos owner scope candidates body
    qualifiedJoin
      ( case ref of
          LocalRef binder -> QualifiedLocalLambda binder translated (qualifiedExpression result)
          _ -> QualifiedLambda ref translated (qualifiedExpression result)
      )
      [result]

planSignedLet = planSignedLetUsing False False

planSignedLetUsing = planSignedLetWithKinds M.empty

planSignedLetWithKinds outerTypeScope directLocal inLocal site valueScopes ds infos owner env candidates ref rhs ty body = do
  left <-
    planQualifiedWithKinds
      outerTypeScope
      directLocal
      inLocal
      site
      (Dependency.nestedScopes valueScopes)
      ds
      infos
      owner
      env
      (Dependency.scopeForBinder valueScopes ref (copiedBinding rhs) candidates)
      (SSignature rhs (SAnnotation [] ty))
  right <-
    planQualifiedWithKinds
      outerTypeScope
      directLocal
      inLocal
      site
      valueScopes
      ds
      infos
      owner
      (putQualified ref (QualifiedKnown ref (qualifiedClasses ty)) env)
      candidates
      body
  qualifiedMake
    (QualifiedLet ref Nothing (qualifiedExpression left) (qualifiedExpression right))
    (Q.RefNode (qualifiedNode (qualifiedExpression right)))
    (qualifiedMerge (ValueRegion (qualifiedNode (qualifiedExpression left)) (pendingBuild left)) (pendingBuild right))

qualifiedLocalLet binder value right = case right of
  PlainResult _ result -> qualifiedPlain (SLocalLet binder value result)
  _ ->
    let continuation = qualifiedExpression right
     in qualifiedMake
          (QualifiedLocalLet binder value continuation)
          (Q.RefNode (qualifiedNode continuation))
          (pendingBuild right)

planQualifiedLet = planQualifiedLetUsing False False False

planQualifiedLetUsing = planQualifiedLetWithKinds M.empty

planQualifiedLetWithKinds outerTypeScope directLocal rhsLocal bodyLocal site valueScopes ds infos owner env candidates ref rhs body =
  do
    frame <- qualifiedId
    left <-
      planQualifiedWithKinds
        outerTypeScope
        directLocal
        rhsLocal
        site
        (Dependency.nestedScopes valueScopes)
        ds
        infos
        frame
        env
        (Dependency.scopeForBinder valueScopes ref (copiedBinding rhs) candidates)
        rhs
    let explicit = sourceDeclaredClasses Nothing rhs
        continue binding =
          planQualifiedWithKinds
            outerTypeScope
            directLocal
            bodyLocal
            site
            valueScopes
            ds
            infos
            owner
            (putQualified ref binding env)
            candidates
            body
        template = do
          build <- qualifiedFinish frame (Just owner) (ValueRegion (qualifiedNode (qualifiedExpression left)) (pendingBuild left))
          let inferred = QualifiedTemplate ref frame (qualifiedNode (qualifiedExpression left))
              binding = if null explicit then inferred else QualifiedKnown ref explicit
          right <- continue binding
          qualifiedMake
            ( QualifiedLet
                ref
                (if null explicit then Just frame else Nothing)
                (qualifiedExpression left)
                (qualifiedExpression right)
            )
            (Q.RefNode (qualifiedNode (qualifiedExpression right)))
            (qualifiedMerge build (pendingBuild right))
    case (ref, left, explicit) of
      -- PlainResult has no demands or captures. Keep the finish rank and
      -- the two identities per use, but omit the empty local template.
      (LocalRef binder, PlainResult _ value, []) -> do
        _ <- qualifiedId
        right <- continue (QualifiedKnown ref [])
        qualifiedLocalLet binder value right
      _ -> template

planReference = planReferenceIn Nothing

planReferenceIn direct site owner env ref = case lookupQualified ref env of
  Nothing -> qualifiedPlain (referenceExpr ref)
  Just (QualifiedKnown name classes) -> qualifiedKnownIn direct site owner env (termRefName ref) name classes
  Just (QualifiedRepeats name classes ground grouping) -> do
    source <- qualifiedPlain (referenceExpr name)
    let checked = if ground then Just name else Nothing
    qualifiedEvidenceIn direct (Just (checked, grouping)) site owner env (termRefName ref) source classes
  Just (QualifiedRecursive name source) ->
    qualifiedMake (QualifiedVariable name source Nothing) (Q.RefNode source) qualifiedEmpty
  Just (QualifiedTemplate name frame source) -> do
    use <- qualifiedId
    qualifiedMake
      (QualifiedVariable name source (Just use))
      (Q.InstantiateNode use source)
      (QualifiedBuild [] [] [(Q.Use use frame owner)] [])

planQualifiedSigned ::
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Int ->
  QualifiedEnv ->
  WantedScope ->
  SExpr ->
  SType ->
  Fresh QualifiedResult
planQualifiedSigned = planQualifiedSignedUsing False

planQualifiedSignedUsing ::
  Bool ->
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Int ->
  QualifiedEnv ->
  WantedScope ->
  SExpr ->
  SType ->
  Fresh QualifiedResult
planQualifiedSignedUsing = planQualifiedSignedWithKinds M.empty

planQualifiedSignedWithKinds ::
  Map String Kind ->
  Bool ->
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Int ->
  QualifiedEnv ->
  WantedScope ->
  SExpr ->
  SType ->
  Fresh QualifiedResult
planQualifiedSignedWithKinds outerTypeScope directLocal site valueScopes ds infos owner env available expression ty =
  case expression of
    -- Reset copied definition scope before installing its own explicit givens.
    SSourceDefinition body ->
      planQualifiedSignedWithKinds
        M.empty
        directLocal
        site
        valueScopes
        ds
        infos
        owner
        (forgetQualified (LexicalRef callStackScopeKey) env)
        available
        body
        ty
    SCallSite name location body ->
      planQualifiedSignedWithKinds
        outerTypeScope
        directLocal
        (Just (name, location))
        valueScopes
        ds
        infos
        owner
        env
        available
        body
        ty
    _ -> do
      translated <- freshLift (translateLocalSchemeIn ds infos outerTypeScope ty)
      let extendedKinds = K.extendTypeScope ds outerTypeScope translated
          classes = qualifiedClasses ty
      names <- mapFreshStrict (\_ -> freshName "givenDictionary") classes
      let ordinary =
            filter
              (\(classId, _) -> not (eqString classId callStackPredicate))
              (zip classes names)
          local = addGivens (map snd ordinary) available
          scope =
            foldlStrict
              ( \current (classId, name) ->
                  if eqString classId callStackPredicate
                    then putQualified (LexicalRef callStackScopeKey) (QualifiedKnown (LexicalRef name) []) current
                    else current
              )
              env
              (zip classes names)
      frame <- qualifiedId
      result <- planQualifiedWithKinds extendedKinds directLocal False site valueScopes ds infos frame scope local expression
      build <- qualifiedFinish frame (Just owner) (ValueRegion (qualifiedNode (qualifiedExpression result)) (pendingBuild result))
      qualifiedMake (QualifiedChecked translated names local (qualifiedExpression result)) Q.Empty build

planQualifiedRecursive ::
  [V.Index Declaration] ->
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Int ->
  QualifiedEnv ->
  WantedScope ->
  [(TermRef, RecursiveMode, SExpr)] ->
  SExpr ->
  Fresh QualifiedResult
planQualifiedRecursive = planQualifiedRecursiveUsing False False

planQualifiedRecursiveUsing = planQualifiedRecursiveWithKinds M.empty

planQualifiedRecursiveWithKinds outerTypeScope directLocal inLocal slots site valueScopes ds infos owner env candidates definitions body =
  do
    freshLift
      ( traverseEither
          ( \(n, mode, _) -> case mode of
              InferRecursive -> Right ()
              CheckRecursive (SAnnotation [] _) -> Right ()
              _ -> Left ("recursive definition " ++ termRefName n ++ " requires an explicit closed signature")
          )
          definitions
      )
    let unsigned =
          filter
            ( \(_, mode, _) -> case mode of
                InferRecursive -> True
                _ -> False
            )
            definitions
        signed =
          filter
            ( \(_, mode, _) -> case mode of
                InferRecursive -> False
                _ -> True
            )
            definitions
        fixed =
          putQualifiedMany
            ( concatMap
                ( \(n, mode, _) -> case mode of
                    CheckRecursive (SAnnotation [] ty) -> [(n, QualifiedKnown n (qualifiedClasses ty))]
                    _ -> []
                )
                signed
            )
            env
        dependencies = case definitions of
          (LocalRef _, _, _) : _ -> Dependency.recursiveLocalReads
          _ -> Dependency.valueOccurrences True False
        groups = Dependency.recursiveMemberGroups dependencies unsigned
        rhsLocal = inLocal || null slots
    accumulated <-
      foldM
        ( \(scope, previous, build) group -> do
            frame <- qualifiedId
            entries <- mapFreshStrict (\(ref, _, rhs) -> do node <- qualifiedId; freshPure (ref, node, rhs)) group
            let shared =
                  putQualifiedMany
                    (map (\(n, node, _) -> (n, QualifiedRecursive n node)) entries)
                    scope
            planned <-
              mapFreshStrict
                ( \(n, node, rhs) -> do
                    result <-
                      planQualifiedWithKinds
                        outerTypeScope
                        directLocal
                        rhsLocal
                        site
                        (Dependency.nestedScopes valueScopes)
                        ds
                        infos
                        frame
                        shared
                        (Dependency.scopeForBinder valueScopes n (copiedBinding rhs) candidates)
                        rhs
                    let link =
                          QualifiedBuild
                            []
                            []
                            []
                            [(node, Q.RefNode (qualifiedNode (qualifiedExpression result)))]
                    freshPure (QualifiedDefinition n InferRecursive (Just (frame, node)) (qualifiedExpression result), qualifiedMerge (pendingBuild result) link)
                )
                entries
            completed <- qualifiedFinish frame (Just owner) (qualifiedBuilds (map snd planned))
            let exported =
                  putQualifiedMany
                    (map (\(n, node, _) -> (n, QualifiedTemplate n frame node)) entries)
                    scope
            seq exported (freshPure (exported, foldlStrict (\done entry -> fst entry : done) previous planned, qualifiedMerge build completed))
        )
        (fixed, [], qualifiedEmpty)
        groups
    case accumulated of
      (scope, inferred, build) -> do
        checked <-
          mapFreshStrict
            ( \(n, mode, rhs) -> case mode of
                CheckRecursive (SAnnotation [] ty) -> do
                  translated <- freshLift (translateLocalSchemeIn ds infos outerTypeScope ty)
                  result <-
                    planQualifiedSignedWithKinds
                      outerTypeScope
                      directLocal
                      site
                      (Dependency.nestedScopes valueScopes)
                      ds
                      infos
                      owner
                      scope
                      (Dependency.scopeForBinder valueScopes n (copiedBinding rhs) candidates)
                      rhs
                      ty
                  freshPure
                    ( QualifiedDefinition
                        n
                        (CheckRecursive (SAnnotation [] translated))
                        Nothing
                        (qualifiedExpression result),
                      pendingBuild result
                    )
                _ -> freshFail "invalid signed recursive plan"
            )
            signed
        let allDefinitions = append (reverse inferred) (map fst checked)
        ordered <-
          freshLift
            ( traverseEither
                ( \(n, _, _) ->
                    case find (\(QualifiedDefinition name _ _ _) -> eqTermRef name n) allDefinitions of
                      Nothing -> Left "qualified recursive plan lost a declaration"
                      Just definition -> Right definition
                )
                definitions
            )
        continuation <- planQualifiedWithKinds outerTypeScope directLocal inLocal site valueScopes ds infos owner scope candidates body
        qualifiedMake
          (QualifiedRec slots ordered (qualifiedExpression continuation))
          (Q.RefNode (qualifiedNode (qualifiedExpression continuation)))
          (RecursiveRegion (qualifiedBuilds (build : pendingBuild continuation : map snd checked)))

qualifiedParameters :: Q.Plan -> QualifiedExpr -> Fresh [(Int, String, String)]
qualifiedParameters plan expression =
  do
    slots <- freshLift (Q.slotsAt plan (qualifiedNode expression))
    mapFreshStrict
      ( \slot -> do
          name <- freshName "wantedDictionary"
          classId <- freshLift (Q.slotClass plan slot)
          freshPure (slot, name, classId)
      )
      slots

qualifiedParameterMap :: [(Int, String, String)] -> IntMap String
qualifiedParameterMap parameters = IM.fromList (map (\(slot, name, _) -> (slot, name)) parameters)

qualifiedWants :: [(Int, String, String)] -> [(String, String)]
qualifiedWants parameters = map (\(_, name, classId) -> (name, classId)) parameters

-- A demand from a strict ancestor keeps its slot identity at every use of
-- this binding. If the enclosing body supplies it, use that lexical given.
captureQualified :: Q.Plan -> IntMap Q.Frame -> IntMap String -> Maybe Int -> QualifiedExpr -> Fresh (IntMap String)
captureQualified plan frames bindings frame expression = case frame of
  Nothing -> freshPure IM.empty
  Just owner ->
    if IM.null bindings
      then freshPure IM.empty
      else
        freshLift
          ( do
              slots <- Q.slotsAt plan (qualifiedNode expression)
              foldM
                ( \captured slot -> case IM.lookup slot bindings of
                    Nothing -> Right captured
                    Just name -> do
                      enclosing <- Q.slotOwner plan slot
                      Right
                        ( if enclosing /= owner && Q.beneath frames owner enclosing
                            then IM.insert slot name captured
                            else captured
                        )
                )
                IM.empty
                slots
          )

-- A file query gives a singleton recursive definition its own checked
-- boundary. Keep that public binding's evidence and move its ordinary
-- recursion under the outer evidence lambdas. A private worker keeps the
-- same evidence references for every recursive call.
renderFileQualifiedWorker = renderFileQualifiedWith False

renderFileQualifiedWith ordinaryOwners plan frames infos selected expression =
  let render = renderQualifiedFileEvidence ordinaryOwners plan frames infos
      ordinary = render IM.empty IM.empty IM.empty expression
   in case (selected, expression) of
        ( Just expected,
          QualifiedExpr
            _
            ( QualifiedRec
                [slot]
                [(QualifiedDefinition name InferRecursive (Just (owner, source)) rhs)]
                (QualifiedExpr _ (QualifiedPlain (SConstructor unit)))
              )
          ) ->
            if V.toInt expected
              /= V.toInt slot
              || not (eqString unit "()")
              || not (qualifiedWorkerLambda rhs && qualifiedWorkerUses slot source rhs)
              then ordinary
              else do
                slots <- freshLift (Q.slotsAt plan source)
                rhsSlots <- freshLift (Q.slotsAt plan (qualifiedNode rhs))
                owners <- freshLift (traverseEither (Q.slotOwner plan) slots)
                if null slots || not (eqList eqInt slots rhsSlots && all (eqInt owner) owners)
                  then ordinary
                  else do
                    parameters <- qualifiedParameters plan rhs
                    worker <- freshName "deferredEvidenceWorker"
                    let given = qualifiedParameterMap parameters
                        redirect = IM.insert source (worker, given) IM.empty
                    body <- render redirect IM.empty given rhs
                    let local = SLetRec [(worker, InferRecursive, body)] (SVar worker)
                        wrapper = SBindDictionaries (map (\(_, name, _) -> name) parameters) local
                    freshPure (SDeclScope [slot] (SLet (termRefName name) wrapper (SConstructor unit)))
        _ -> ordinary

-- Only source-owned unsigned definitions may put a ground ordinary
-- dictionary in their definition scope. Copies and explicit scopes keep
-- their own givens and definition boundaries.
ordinaryRecursiveSource (_, annotation, rhs) =
  let patternAllowed pat = case pat of
        SAnnotatedPattern _ (SAnnotation _ ty) -> null (qualifiedClasses ty)
        SLocalAnnotatedPattern _ (SAnnotation _ ty) -> null (qualifiedClasses ty)
        SAsPattern _ inner -> patternAllowed inner
        SLocalAsPattern _ inner -> patternAllowed inner
        SLazyPattern inner -> patternAllowed inner
        SNestedPattern _ fields -> all patternAllowed fields
        SInfixPatternChain _ _ -> False
        SRecordPattern _ _ -> False
        _ -> True
      visit expression = case expression of
        SSourceDefinition _ -> False
        SDeclScope _ _ -> False
        SSignature _ _ -> False
        SChecked _ _ -> False
        SGivenScope _ _ -> False
        SWanted _ _ -> False
        SWantedRefs _ _ -> False
        SWantedScope _ _ -> False
        SBindDictionaries _ _ -> False
        SCallSite _ _ body -> visit body
        SAnn body (SAnnotation _ ty) -> null (qualifiedClasses ty) && visit body
        SLam _ annotation body -> case annotation of
          Nothing -> visit body
          Just (SAnnotation _ ty) -> null (qualifiedClasses ty) && visit body
        SLocalLambda _ annotation body -> case annotation of
          Nothing -> visit body
          Just (SAnnotation _ ty) -> null (qualifiedClasses ty) && visit body
        SApp f x -> visit f && visit x
        SLet _ value body -> visit value && visit body
        SLocalLet _ value body -> visit value && visit body
        SLetRec definitions body -> all unsigned definitions && visit body
        SLocalRec definitions body -> all unsignedLocal definitions && visit body
        SCase value clauses -> visit value && all (\(SAlternative pat body) -> patternAllowed pat && visit body) clauses
        SEquations clauses -> all (\(pats, body) -> all patternAllowed pats && visit body) clauses
        SDo _ _ -> visit (Desugar.desugarDo expression)
        SSharedBind pat value success failure body -> patternAllowed pat && all visit [value, success, failure, body]
        SInfixChain _ _ -> False
        SLeftSection _ _ -> False
        SRightSection _ _ -> False
        SUnaryNeg _ -> False
        SRecordConstruct _ _ -> False
        SRecordUpdate _ _ -> False
        SGuard _ _ _ -> False
        SGuardFail -> False
        SFixityScope _ _ -> False
        _ -> True
      unsigned (_, mode, body) = case mode of
        InferRecursive -> visit body
        CheckRecursive _ -> False
      unsignedLocal (_, mode, body) = case mode of
        InferRecursive -> visit body
        CheckRecursive _ -> False
   in case annotation of
        Nothing -> visit rhs
        Just _ -> False

-- Mark exactly the outer evidence binders issued by the planner, without
-- changing their order or allocating new names. A common planner frame
-- identifies peers in one recursive component, not neighboring groups.
markFileRecursiveEvidence plan expected (QualifiedExpr _ expression) lowered =
  let sameId a b = V.toInt a == V.toInt b
      ownerSet = I.fromList (map V.toInt expected)
      -- A peer applied to fewer literal operands than its source lambdas is
      -- still a function. Its definition forwards the planner's same slots.
      arity (QualifiedExpr _ (QualifiedLambda (LexicalRef _) Nothing body)) = 1 + arity body
      arity (QualifiedExpr _ (QualifiedLocalLambda _ Nothing body)) = 1 + arity body
      arity _ = 0
      memberArity (slot, QualifiedDefinition _ _ _ rhs) = (V.toInt slot, arity rhs)
      partial functions count (QualifiedExpr _ form) = case form of
        QualifiedApply function (QualifiedExpr _ (QualifiedPlain (SBoolLit _))) -> partial functions (count + 1) function
        QualifiedApply function (QualifiedExpr _ (QualifiedPlain (SIntLit _))) -> partial functions (count + 1) function
        QualifiedVariable (DeclRef slot _) _ Nothing -> count > 0 && IM.findWithDefault 0 (V.toInt slot) functions > count
        _ -> False
      describe functions definition = case definition of
        QualifiedDefinition _ InferRecursive (Just (frame, source)) rhs ->
          if not (qualifiedWorkerLambda rhs || partial functions 0 rhs)
            then Right Nothing
            else do
              slots <- Q.slotsAt plan source
              bound <- Q.slotsAt plan (qualifiedNode rhs)
              ownership <- traverseEither (Q.slotOwner plan) slots
              Right
                ( if null slots || not (eqList eqInt slots bound && all (eqInt frame) ownership)
                    then Nothing
                    else Just (frame, length slots)
                )
        _ -> Right Nothing
      mark ((_, count), (name, mode, rhs)) = mapEither (\value -> (name, mode, value)) (prefix count [] rhs)
      prefix count binders body =
        if count == 0
          then Right (SBindDictionaries (reverse binders) body)
          else case body of
            SLam name Nothing inner -> prefix (count - 1) (name : binders) inner
            _ -> Left "qualified recursive dictionary prefix is incomplete"
   in case (expression, lowered) of
        (QualifiedRec owners definitions _, SDeclScope slots (SLetRec values unit@(SConstructor "()"))) ->
          if length expected
            /= length owners
            || not
              ( I.eqIntSet ownerSet (I.fromList (map V.toInt owners))
                  && eqList sameId owners slots
              )
            || length owners
            /= length definitions
            || length definitions
            /= length values
            then Right lowered
            else do
              let functions = IM.fromList (map memberArity (zip owners definitions))
              rows <- traverseEither (describe functions) definitions
              case mapM (\entry -> entry) rows of
                Just rows@((first, _) : _) ->
                  if not (all (\entry -> fst entry == first) rows)
                    then Right lowered
                    else do
                      marked <- traverseEither mark (zip rows values)
                      Right (SDeclScope slots (SLetRec marked unit))
                _ -> Right lowered
        _ -> Right lowered

qualifiedWorkerLambda (QualifiedExpr _ form) = case form of
  QualifiedLocalLambda _ _ _ -> True
  QualifiedLambda (LexicalRef _) _ _ -> True
  _ -> False

recursiveWorkerEvidenceLabels :: SExpr -> Maybe [String]
recursiveWorkerEvidenceLabels expression = case expression of
  SBindDictionaries labels (SLetRec [(worker, InferRecursive, _)] (SVar returned)) ->
    if eqString worker returned then Just labels else Nothing
  _ -> Nothing

data WorkerUsesWork
  = WorkerExpr QualifiedExpr
  | WorkerBranches [(SPattern, QualifiedExpr)]
  | WorkerDefs [QualifiedDefinition]

-- An explicit checked body installs its own evidence frame. Keep it out
-- of this route, together with any unplanned occurrence of the public ID.
qualifiedWorkerUses :: forall d. V.Index d -> Int -> QualifiedExpr -> Bool
qualifiedWorkerUses owner source root =
  let plain expr = not (any (\i -> V.toInt i == V.toInt owner) (Dependency.expressionGlobalIds expr))
      ordinary argument = case argument of OrdinaryArgument _ -> True; _ -> False
      go todo = case todo of
        [] -> True
        WorkerExpr (QualifiedExpr _ form) : rest -> case form of
          QualifiedPlain expr -> plain expr && go rest
          QualifiedVariable ref node use ->
            let ok = case ref of
                  DeclRef i _ -> if V.toInt i == V.toInt owner then node == source && not (isJust use) else node /= source
                  _ -> node /= source
             in ok && go rest
          QualifiedApply f x -> go (WorkerExpr f : WorkerExpr x : rest)
          QualifiedContext _ f arguments -> all ordinary arguments && go (WorkerExpr f : rest)
          QualifiedLocalLet _ rhs body -> plain rhs && go (WorkerExpr body : rest)
          QualifiedLocalLambda _ _ body -> go (WorkerExpr body : rest)
          QualifiedBindDictionaries _ body -> go (WorkerExpr body : rest)
          QualifiedGivenScope _ body -> go (WorkerExpr body : rest)
          QualifiedLambda (LexicalRef _) _ body -> go (WorkerExpr body : rest)
          QualifiedLambda _ _ _ -> False
          QualifiedLet (LexicalRef _) _ rhs body -> go (WorkerExpr rhs : WorkerExpr body : rest)
          QualifiedLet (LocalRef _) _ rhs body -> go (WorkerExpr rhs : WorkerExpr body : rest)
          QualifiedLet _ _ _ _ -> False
          QualifiedAnnotation expr _ -> go (WorkerExpr expr : rest)
          QualifiedSignature _ _ -> False
          QualifiedCase expr branches -> go (WorkerExpr expr : WorkerBranches branches : rest)
          QualifiedChecked _ _ _ _ -> False
          QualifiedRec slots definitions body ->
            null slots && go (WorkerExpr body : WorkerDefs definitions : rest)
        WorkerBranches branches : rest -> case branches of
          [] -> go rest
          (_, body) : more -> go (WorkerExpr body : WorkerBranches more : rest)
        WorkerDefs defs : rest -> case defs of
          [] -> go rest
          QualifiedDefinition _ InferRecursive _ value : more -> go (WorkerExpr value : WorkerDefs more : rest)
          _ -> False
   in go [WorkerExpr root]

renderQualified :: Q.Plan -> IntMap Q.Frame -> Map String Info -> IntMap String -> QualifiedExpr -> Fresh SExpr
renderQualified plan frames infos = renderQualifiedUsing plan frames infos IM.empty

renderQualifiedUsing ::
  Q.Plan ->
  IntMap Q.Frame ->
  Map String Info ->
  IntMap IntSet ->
  IntMap String ->
  QualifiedExpr ->
  Fresh SExpr
renderQualifiedUsing plan frames infos = renderQualifiedRedirecting plan frames infos IM.empty

renderQualifiedRedirecting ::
  Q.Plan ->
  IntMap Q.Frame ->
  Map String Info ->
  IntMap (String, IntMap String) ->
  IntMap IntSet ->
  IntMap String ->
  QualifiedExpr ->
  Fresh SExpr
renderQualifiedRedirecting = renderQualifiedFileEvidence False

-- These plans are local to lowering. Only public preparation exposes
-- all node identities, including disconnected empty ones.
data PreparedEvidence
  = NoOrdinaryEvidence QualifiedExpr
  | PlannedEvidence QualifiedExpr Q.Plan (IntMap Q.Frame)

data CollapseFrame
  = CollapseApplyArg QualifiedExpr
  | CollapseApplyFun SExpr
  | CollapseContext (Maybe TermRef) [SExpr]
  | CollapseLocalLet Binder SExpr
  | CollapseLocalLambda Binder (Maybe SAnnotation)
  | CollapseBindDictionaries [String]
  | CollapseGivenScope [String]
  | CollapseLambda TermRef (Maybe SAnnotation)
  | CollapseLetRhs TermRef QualifiedExpr
  | CollapseLetBody TermRef SExpr
  | CollapseAnnotation SAnnotation
  | CollapseSignature SAnnotation
  | CollapseCaseBranches [(SPattern, QualifiedExpr)]
  | CollapseCaseAlt SExpr [SAlternative] SPattern [(SPattern, QualifiedExpr)]
  | CollapseChecked SType [String] WantedScope Bool
  | CollapseRecLocalDone [(Binder, RecursiveMode, SExpr)] Binder RecursiveMode [QualifiedDefinition] QualifiedExpr
  | CollapseRecLocalBody [(Binder, RecursiveMode, SExpr)]
  | CollapseRecNamedDone [V.Index Declaration] [(String, RecursiveMode, SExpr)] String RecursiveMode [QualifiedDefinition] QualifiedExpr
  | CollapseRecNamedBody [V.Index Declaration] [(String, RecursiveMode, SExpr)]

-- Only generated, closed plans can enter here. No seed implies no
-- ordinary parameter and no worker redirect. A managed argument can
-- still introduce a call-site stack, checked body or direct wanted hole.
collapseZeroSeedExpr :: QualifiedExpr -> SExpr
collapseZeroSeedExpr root =
  let managedArgs done args = case args of
        [] -> reverse done
        ManagedArgument e : rest -> managedArgs (e : done) rest
        OrdinaryArgument _ : _ -> panic "ordinary argument in a seedless plan"
      eval (QualifiedExpr _ form) stack = case form of
        QualifiedPlain e -> resume e stack
        QualifiedVariable name _ _ -> resume (referenceExpr name) stack
        QualifiedApply f x -> eval f (CollapseApplyArg x : stack)
        QualifiedContext checked source arguments ->
          let values = managedArgs [] arguments
           in eval source (CollapseContext checked values : stack)
        QualifiedLocalLet b rhs body -> eval body (CollapseLocalLet b rhs : stack)
        QualifiedLocalLambda b ty body -> eval body (CollapseLocalLambda b ty : stack)
        QualifiedBindDictionaries ns body -> eval body (CollapseBindDictionaries ns : stack)
        QualifiedGivenScope ns body -> eval body (CollapseGivenScope ns : stack)
        QualifiedLambda name ty body -> eval body (CollapseLambda name ty : stack)
        QualifiedLet name _ rhs body -> eval rhs (CollapseLetRhs name body : stack)
        QualifiedAnnotation e ty -> eval e (CollapseAnnotation ty : stack)
        QualifiedSignature e ty -> eval e (CollapseSignature ty : stack)
        QualifiedCase e bs -> eval e (CollapseCaseBranches bs : stack)
        QualifiedChecked ty names scope e ->
          let direct = hasDirectEvidence e
           in seq direct (eval e (CollapseChecked ty names scope direct : stack))
        QualifiedRec slots defs body -> case defs of
          [] -> eval body (CollapseRecNamedBody slots [] : stack)
          QualifiedDefinition (LocalRef b) mode _ rhs : more ->
            eval rhs (CollapseRecLocalDone [] b mode more body : stack)
          QualifiedDefinition ref mode _ rhs : more ->
            eval rhs (CollapseRecNamedDone slots [] (termRefName ref) mode more body : stack)
      resume value stack = case stack of
        [] -> value
        CollapseApplyArg x : rest -> eval x (CollapseApplyFun value : rest)
        CollapseApplyFun left : rest ->
          let app = SApp left value
           in seq app (resume app rest)
        CollapseContext checked values : rest ->
          let applied = applyQualifiedContext checked value values
           in seq applied (resume applied rest)
        CollapseLocalLet b rhs : rest ->
          let e = SLocalLet b rhs value
           in seq e (resume e rest)
        CollapseLocalLambda b ty : rest ->
          let e = SLocalLambda b ty value
           in seq e (resume e rest)
        CollapseBindDictionaries ns : rest ->
          let e = SBindDictionaries ns value
           in seq e (resume e rest)
        CollapseGivenScope ns : rest ->
          let e = SGivenScope ns value
           in seq e (resume e rest)
        CollapseLambda name ty : rest ->
          let e = scopeBinding name (SLam (termRefName name) ty value)
           in seq e (resume e rest)
        CollapseLetRhs name body : rest -> eval body (CollapseLetBody name value : rest)
        CollapseLetBody name rhs : rest ->
          let e = case name of
                LocalRef b -> SLocalLet b rhs value
                _ -> scopeBinding name (SLet (termRefName name) rhs value)
           in seq e (resume e rest)
        CollapseAnnotation ty : rest ->
          let e = SAnn value ty
           in seq e (resume e rest)
        CollapseSignature ty : rest ->
          let e = SSignature value ty
           in seq e (resume e rest)
        CollapseCaseBranches bs : rest -> case bs of
          [] ->
            let e = SCase value []
             in seq e (resume e rest)
          (pat, body) : more -> eval body (CollapseCaseAlt value [] pat more : rest)
        CollapseCaseAlt scrut done pat more : rest ->
          let nextDone = SAlternative pat value : done
           in case more of
                [] ->
                  let e = SCase scrut (reverse nextDone)
                   in seq e (resume e rest)
                (nextPat, nextBody) : tailBs ->
                  eval nextBody (CollapseCaseAlt scrut nextDone nextPat tailBs : rest)
        CollapseChecked ty names scope direct : rest ->
          let closed = if direct then withGivenScope scope value else value
              e = SChecked ty (wrapDictLambdas names closed)
           in seq e (resume e rest)
        CollapseRecLocalDone done b mode more body : rest ->
          let nextDone = (b, mode, value) : done
           in case more of
                [] -> eval body (CollapseRecLocalBody (reverse nextDone) : rest)
                QualifiedDefinition (LocalRef nextB) nextMode _ nextRhs : tailDefs ->
                  eval nextRhs (CollapseRecLocalDone nextDone nextB nextMode tailDefs body : rest)
                _ -> panic "mixed recursive member identities"
        CollapseRecLocalBody defs : rest ->
          let e = SLocalRec defs value
           in seq e (resume e rest)
        CollapseRecNamedDone slots done name mode more body : rest ->
          let nextDone = (name, mode, value) : done
           in case more of
                [] -> eval body (CollapseRecNamedBody slots (reverse nextDone) : rest)
                QualifiedDefinition nextRef nextMode _ nextRhs : tailDefs ->
                  eval nextRhs (CollapseRecNamedDone slots nextDone (termRefName nextRef) nextMode tailDefs body : rest)
        CollapseRecNamedBody slots defs : rest ->
          let group = SLetRec defs value
              e = if null slots then group else SDeclScope slots group
           in seq e (resume e rest)
   in eval root []

applyQualifiedContext :: Maybe TermRef -> SExpr -> [SExpr] -> SExpr
applyQualifiedContext checked result values =
  let ordinary = foldlStrict SApp result values
      collect count done remaining = case remaining of
        [] -> if count >= 8 then Just (reverse done) else Nothing
        SVar name : rest ->
          let nextCount = count + 1
           in seq nextCount (collect nextCount (name : done) rest)
        _ -> Nothing
   in case checked of
        Nothing -> ordinary
        Just callee -> case collect 0 [] values of
          Just names -> SApplyDictionaries callee names
          Nothing -> ordinary

renderQualifiedFileEvidence ::
  Bool ->
  Q.Plan ->
  IntMap Q.Frame ->
  Map String Info ->
  IntMap (String, IntMap String) ->
  IntMap IntSet ->
  IntMap String ->
  QualifiedExpr ->
  Fresh SExpr
renderQualifiedFileEvidence ordinaryOwners plan frames infos redirects captures bindings expression =
  Fresh (renderQualifiedStep ordinaryOwners plan frames infos redirects captures bindings expression)

data RenderFrame
  = RenderApplyArg QualifiedExpr
  | RenderApplyFun SExpr
  | RenderContext (Maybe TermRef) [QualifiedArgument]
  | RenderLocalLet Binder SExpr
  | RenderLocalLambda Binder (Maybe SAnnotation)
  | RenderBindDictionaries [String]
  | RenderGivenScope [String]
  | RenderLambda TermRef (Maybe SAnnotation)
  | RenderAnnotation SAnnotation
  | RenderSignature SAnnotation
  | RenderCaseBranches [(SPattern, QualifiedExpr)]
  | RenderCaseAlt SExpr [SAlternative] SPattern [(SPattern, QualifiedExpr)]

-- Keep the counter strict and the reserved names lazy. A plain subtree
-- passes straight through. Evaluate operator before operand and branches
-- left-to-right on an explicit continuation stack without per-child Fresh.
renderQualifiedStep ::
  Bool ->
  Q.Plan ->
  IntMap Q.Frame ->
  Map String Info ->
  IntMap (String, IntMap String) ->
  IntMap IntSet ->
  IntMap String ->
  QualifiedExpr ->
  Int ->
  Set String ->
  Either String (SExpr, Int, Set String)
renderQualifiedStep ordinaryOwners plan frames infos redirects captures bindings expression count used =
  let arguments done remaining = case remaining of
        [] -> Right (reverse done)
        ManagedArgument e : rest -> arguments (e : done) rest
        OrdinaryArgument seed : rest -> case Q.seedSlot plan seed of
          Left err -> Left err
          Right slot -> case IM.lookup slot bindings of
            Nothing -> Left "ordinary evidence escaped its lexical abstraction"
            Just name -> arguments (SVar name : done) rest
      eval expr i u stack = case expr of
        QualifiedExpr _ form -> case form of
          QualifiedPlain source -> resume source i u stack
          QualifiedApply a b -> eval a i u (RenderApplyArg b : stack)
          QualifiedContext checked source args -> eval source i u (RenderContext checked args : stack)
          QualifiedLocalLet b rhs body -> eval body i u (RenderLocalLet b rhs : stack)
          QualifiedLocalLambda b ty body -> eval body i u (RenderLocalLambda b ty : stack)
          QualifiedBindDictionaries names body -> eval body i u (RenderBindDictionaries names : stack)
          QualifiedGivenScope names body -> eval body i u (RenderGivenScope names : stack)
          QualifiedLambda name ty body -> eval body i u (RenderLambda name ty : stack)
          QualifiedAnnotation body ty -> eval body i u (RenderAnnotation ty : stack)
          QualifiedSignature body ty -> eval body i u (RenderSignature ty : stack)
          QualifiedCase source branches -> eval source i u (RenderCaseBranches branches : stack)
          _ -> case runFreshState (renderEvidenceBoundary ordinaryOwners plan frames infos redirects captures bindings expr) i u of
            Left err -> Left err
            Right (e, j, v) -> seq j (resume e j v stack)
      resume value i u stack = case stack of
        [] -> seq value (seq i (Right (value, i, u)))
        RenderApplyArg b : rest -> eval b i u (RenderApplyFun value : rest)
        RenderApplyFun left : rest ->
          let app = SApp left value
           in seq app (resume app i u rest)
        RenderContext checked args : rest -> case arguments [] args of
          Left err -> Left err
          Right values ->
            let applied = applyQualifiedContext checked value values
             in seq applied (resume applied i u rest)
        RenderLocalLet b rhs : rest ->
          let e = SLocalLet b rhs value
           in seq e (resume e i u rest)
        RenderLocalLambda b ty : rest ->
          let e = SLocalLambda b ty value
           in seq e (resume e i u rest)
        RenderBindDictionaries names : rest ->
          let e = SBindDictionaries names value
           in seq e (resume e i u rest)
        RenderGivenScope names : rest ->
          let e = SGivenScope names value
           in seq e (resume e i u rest)
        RenderLambda name ty : rest ->
          let e = scopeBinding name (SLam (termRefName name) ty value)
           in seq e (resume e i u rest)
        RenderAnnotation ty : rest ->
          let e = SAnn value ty
           in seq e (resume e i u rest)
        RenderSignature ty : rest ->
          let e = SSignature value ty
           in seq e (resume e i u rest)
        RenderCaseBranches branches : rest -> case branches of
          [] ->
            let e = SCase value []
             in seq e (resume e i u rest)
          (pat, body) : more -> eval body i u (RenderCaseAlt value [] pat more : rest)
        RenderCaseAlt scrut done pat more : rest ->
          let nextDone = SAlternative pat value : done
           in case more of
                [] ->
                  let e = SCase scrut (reverse nextDone)
                   in seq e (resume e i u rest)
                (nextPat, nextBody) : tailBranches ->
                  eval nextBody i u (RenderCaseAlt scrut nextDone nextPat tailBranches : rest)
   in eval expression count used []

wrapDictLambdas :: [String] -> SExpr -> SExpr
wrapDictLambdas names body = foldlStrict (\rest name -> SLam name Nothing rest) body (reverse names)

renderEvidenceBoundary ::
  Bool ->
  Q.Plan ->
  IntMap Q.Frame ->
  Map String Info ->
  IntMap (String, IntMap String) ->
  IntMap IntSet ->
  IntMap String ->
  QualifiedExpr ->
  Fresh SExpr
renderEvidenceBoundary ordinaryOwners plan frames infos redirects captures bindings expression =
  let renderWith = renderQualifiedFileEvidence ordinaryOwners plan frames infos redirects
      render = renderWith captures
      supplied source inherited scope =
        if IM.null inherited
          then scope
          else IM.insert source (IM.keysSet inherited) scope
      retainedParameters inherited = filter (\(slot, _, _) -> IM.notMember slot inherited)
   in case expression of
        QualifiedExpr _ form ->
          case form of
            QualifiedVariable name source use -> case (use, IM.lookup source redirects) of
              (Nothing, Just (worker, given)) -> do
                freshLift
                  ( ensure
                      ( all
                          ( \(slot, formal) -> case IM.lookup slot bindings of
                              Nothing -> False
                              Just current -> eqString current formal
                          )
                          (IM.toList given)
                      )
                      "recursive worker escaped its evidence frame"
                  )
                freshPure (SVar worker)
              _ -> renderQualifiedArguments plan bindings (IM.findWithDefault I.empty source captures) source use name
            QualifiedLet name frame rhs body -> do
              inherited <-
                captureQualified
                  plan
                  frames
                  bindings
                  (case name of DeclRef _ _ -> Nothing; _ -> frame)
                  rhs
              parameters <- qualifiedParameters plan rhs
              let retained = retainedParameters inherited parameters
              left <- render (IM.union inherited (qualifiedParameterMap retained)) rhs
              right <-
                renderWith
                  (supplied (qualifiedNode rhs) inherited captures)
                  bindings
                  body
              let labels = map (\(_, n, _) -> n) retained
                  ordinary = wrapDictLambdas labels left
                  batch owned =
                    if length labels < 8 || not ordinaryOwners
                      then freshPure ordinary
                      else do
                        owners <-
                          freshLift
                            ( traverseEither
                                (Q.slotOwner plan)
                                (map (\(slot, _, _) -> slot) retained)
                            )
                        freshPure
                          ( if all (eqInt owned) owners
                              then SBindDictionaries labels left
                              else ordinary
                          )
              abstracted <- case (name, frame) of
                (LexicalRef _, Just owned) -> batch owned
                (LocalRef _, Just owned) -> batch owned
                _ -> freshPure ordinary
              freshPure
                ( case name of
                    LocalRef binder -> SLocalLet binder abstracted right
                    _ -> scopeBinding name (SLet (termRefName name) abstracted right)
                )
            QualifiedChecked ty names candidates source -> do
              parameters <- qualifiedParameters plan source
              result <- render (qualifiedParameterMap parameters) source
              let wants = qualifiedWants parameters
                  closed =
                    if null wants && hasDirectEvidence source
                      then withGivenScope candidates result
                      else closePlannedWants infos candidates wants result
              freshPure (SChecked ty (wrapDictLambdas names closed))
            QualifiedRec slots definitions body -> do
              planned <-
                mapFreshStrict
                  ( \definition@(QualifiedDefinition _ _ template rhs) -> do
                      inherited <-
                        captureQualified
                          plan
                          frames
                          bindings
                          (if null slots then mapOptional fst template else Nothing)
                          rhs
                      freshPure (definition, inherited)
                  )
                  definitions
              let scope =
                    foldlStrict
                      ( \current (QualifiedDefinition _ _ template _, inherited) -> case template of
                          Nothing -> current
                          Just (_, source) -> supplied source inherited current
                      )
                      captures
                      planned
                  renderGroup = renderWith scope
              lowered <-
                mapFreshStrict
                  ( \(QualifiedDefinition name mode template rhs, inherited) -> do
                      parameters <- qualifiedParameters plan rhs
                      let retained = retainedParameters inherited parameters
                      result <- renderGroup (IM.union inherited (qualifiedParameterMap retained)) rhs
                      let labels = map (\(_, n, _) -> n) retained
                          ordinary = wrapDictLambdas labels result
                      -- Only a file-owned lexical worker may combine the ordinary
                      -- dictionary binders supplied by its own recursive demand frame.
                      -- The retained names keep their slot order and the inherited
                      -- names stay in the enclosing lexical environment.
                      abstracted <- case (mode, template) of
                        (InferRecursive, Just (frame, source)) ->
                          if not (null slots && qualifiedWorkerLambda rhs && not (null retained) && ordinaryOwners)
                            then freshPure ordinary
                            else do
                              demanded <- freshLift (Q.slotsAt plan source)
                              let proofSlots = map (\(slot, _, _) -> slot) retained
                              owners <- freshLift (traverseEither (Q.slotOwner plan) proofSlots)
                              freshPure
                                ( if eqList eqInt demanded (map (\(slot, _, _) -> slot) parameters) && all (eqInt frame) owners
                                    then SBindDictionaries labels result
                                    else ordinary
                                )
                        _ -> freshPure ordinary
                      freshPure (name, mode, abstracted)
                  )
                  planned
              result <- renderGroup bindings body
              case lowered of
                (LocalRef _, _, _) : _ -> do
                  local <-
                    freshLift
                      ( traverseEither
                          ( \(ref, mode, rhs) -> case ref of
                              LocalRef b -> Right (b, mode, rhs)
                              _ -> Left "mixed recursive member identities"
                          )
                          lowered
                      )
                  freshPure (SLocalRec local result)
                _ ->
                  let group = SLetRec (map (\(ref, mode, rhs) -> (termRefName ref, mode, rhs)) lowered) result
                   in freshPure (if null slots then group else SDeclScope slots group)
            _ -> freshFail "invalid evidence boundary"

renderQualifiedArguments :: Q.Plan -> IntMap String -> IntSet -> Int -> Maybe Int -> TermRef -> Fresh SExpr
renderQualifiedArguments plan bindings captured source use function =
  do
    original <- freshLift (Q.slotsAt plan source)
    -- Captured slots are invariant under instantiation. Preserve order and
    -- multiplicity among the parameters the binding still declares.
    let remaining = filter (\slot -> I.notMember slot captured) original
    slots <-
      freshLift
        ( case use of
            Nothing -> Right remaining
            Just site -> traverseEither (Q.instantiateSlot plan site) remaining
        )
    names <-
      freshLift
        ( traverseEither
            ( \slot -> case IM.lookup slot bindings of
                Nothing -> Left "qualified dictionary slot escaped its lexical abstraction"
                Just name -> Right name
            )
            slots
        )
    -- Ordinary template and recursive uses both supply a generated
    -- prefix. Inference checks the callee and lexical arguments again.
    freshPure
      ( if length names >= 8
          then SApplyDictionaries function names
          else dictionaryApplication function names
      )

lowerExpr ::
  Dependency.ValueScopes [(EvidenceRole, String)] ->
  DataEnv ->
  Map String Info ->
  Map String (String, [String]) ->
  [(EvidenceRole, String)] ->
  SExpr ->
  Fresh (SExpr, [(String, String)])
lowerExpr valueScopes ds infos env candidates = lowerExprAt Nothing valueScopes ds infos env candidates

lowerExprIn = lowerExprInAt Nothing

lowerExprAt ::
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes [(EvidenceRole, String)] ->
  DataEnv ->
  Map String Info ->
  Map String (String, [String]) ->
  [(EvidenceRole, String)] ->
  SExpr ->
  Fresh (SExpr, [(String, String)])
lowerExprAt site valueScopes ds infos env candidates =
  lowerExprInAt
    site
    (Dependency.mapScopes (wantedScope valueScopes) valueScopes)
    ds
    infos
    env
    (wantedScope valueScopes candidates)

lowerExprInAt = lowerExprInAtWith (\_ -> Nothing)

lowerExprInAtWith = lowerExprInAtWithOwner False

lowerExprInAtWithOwner = lowerExprUsing False

lowerExprUsing = lowerExprUsingWithTypeScope M.empty

lowerExprUsingWithTypeScope ::
  Map String Kind ->
  Bool ->
  Bool ->
  (V.Index Declaration -> Maybe (Bool, [Int])) ->
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Map String (String, [String]) ->
  WantedScope ->
  SExpr ->
  Fresh (SExpr, [(String, String)])
lowerExprUsingWithTypeScope typeScope directLocal ordinaryOwners duplicates site valueScopes ds infos env candidates expression = do
  result <- prepareForLoweringWithTypeScope typeScope True directLocal duplicates site valueScopes ds infos env candidates expression
  case result of
    NoOrdinaryEvidence planned -> freshPure (collapseZeroSeedExpr planned, [])
    PlannedEvidence planned plan frames -> renderWithWants ordinaryOwners infos planned plan frames

renderWithWants ordinaryOwners infos planned plan frames = do
  parameters <- qualifiedParameters plan planned
  lowered <-
    renderQualifiedFileEvidence
      ordinaryOwners
      plan
      frames
      infos
      IM.empty
      IM.empty
      (qualifiedParameterMap parameters)
      planned
  freshPure (lowered, qualifiedWants parameters)

prepareQualified ::
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Map String (String, [String]) ->
  WantedScope ->
  SExpr ->
  Fresh (QualifiedExpr, Q.Plan, IntMap Q.Frame)
prepareQualified = prepareQualifiedWith (\_ -> Nothing)

prepareQualifiedWith = prepareQualifiedUsing False

prepareQualifiedUsing directLocal duplicates site valueScopes ds infos env candidates expression = do
  result <- prepareForLowering False directLocal duplicates site valueScopes ds infos env candidates expression
  case result of
    PlannedEvidence e plan frames -> freshPure (e, plan, frames)
    NoOrdinaryEvidence _ -> freshFail "public preparation requires the complete plan"

-- Only planner-issued identities are eligible. All frame owners precede
-- their children and finish after them. A template is installed only
-- after its finish, so every use has a later receiver finish. External
-- lookup cannot produce a recursive reference or a template. Retain
-- ordinary validation and diagnostics for arbitrary public graphs, a
-- negative supply or a wrapped counter.
prepareForLowering ::
  Bool ->
  Bool ->
  (V.Index Declaration -> Maybe (Bool, [Int])) ->
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Map String (String, [String]) ->
  WantedScope ->
  SExpr ->
  Fresh PreparedEvidence
prepareForLowering = prepareForLoweringWithTypeScope M.empty

prepareForLoweringWithTypeScope ::
  Map String Kind ->
  Bool ->
  Bool ->
  (V.Index Declaration -> Maybe (Bool, [Int])) ->
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  Map String (String, [String]) ->
  WantedScope ->
  SExpr ->
  Fresh PreparedEvidence
prepareForLoweringWithTypeScope typeScope compact directLocal duplicates site valueScopes ds infos env candidates rawExpression =
  Fresh
    ( \owner used ->
        case K.inferExpressionAnnotations ds (infoClassKinds infos) typeScope rawExpression of
          Left err -> Left err
          Right expression ->
            let start = owner + 1
                env' = qualifiedEnvironmentWith duplicates valueScopes env
             in case seq start (planAtCountWithKinds typeScope directLocal False [] site valueScopes ds infos owner env' candidates expression start used) of
                  Left err -> Left err
                  Right (result, rank, reserved) ->
                    let planned = qualifiedExpression result
                        build = EndRegion (Q.Frame owner Nothing rank) (pendingBuild result)
                        next = rank + 1
                        finish answer = seq next (Right (answer, next, reserved))
                        solve complete = case complete of
                          QualifiedBuild frames seeds uses nodes ->
                            case Q.solve frames seeds uses (IM.fromList nodes) of
                              Left err -> Left err
                              Right plan -> finish (PlannedEvidence planned plan (IM.fromList (map (\frame -> (Q.frameId frame, frame)) frames)))
                          _ -> Left "unfinished evidence equations"
                     in if directLocal && not (hasDirectEvidence planned)
                          then Left "local evidence trial rewrote no local class seeds"
                          else
                            if compact && owner >= 0 && next > owner
                              then case evidenceShape build of
                                NoSeeds -> finish (NoOrdinaryEvidence planned)
                                Independent -> solve (independentEquations (qualifiedNode planned) build)
                                Linked -> solve (allEquations True build)
                              else solve (allEquations False build)
    )

qualifiedEnvironment = qualifiedEnvironmentWith (\_ -> Nothing)

qualifiedEnvironmentWith duplicates scopes entries =
  QualifiedEnv
    M.empty
    ( \ref -> case ref of
        LocalRef _ -> Nothing
        LexicalRef n ->
          mapOptional
            ( \(name, classes) ->
                let target = case Dependency.scopeGeneration scopes of
                      Nothing -> LexicalRef name
                      Just table -> case Dependency.generatedNameId table name of
                        Just slot -> DeclRef slot name
                        Nothing -> LexicalRef name
                 in QualifiedKnown target classes
            )
            (M.lookup compareString n entries)
        DeclRef i _ -> case Dependency.scopeGeneration scopes of
          Nothing -> Nothing
          Just table -> case Dependency.selectorEntry table i of
            Just (target, classes) ->
              Just
                ( QualifiedKnown
                    (DeclRef target (Dependency.symbolName (Dependency.generatedSymbols table) target))
                    classes
                )
            Nothing ->
              mapOptional
                ( \(classes, _) -> case duplicates i of
                    Just (ground, ordinals) -> QualifiedRepeats ref classes ground ordinals
                    Nothing -> QualifiedKnown ref classes
                )
                (Dependency.scopeContract scopes i)
    )

managedAnnotation :: SExpr -> Bool
managedAnnotation expression = case expression of
  SAnn _ (SAnnotation _ ty) -> managedType ty
  _ -> False

-- Expression signatures are uses, not binding signatures: solve their
-- managed evidence at this location rather than infer it on an unsigned let.
lowerFunctionAt ::
  Maybe (String, SourceSpan) ->
  Dependency.ValueScopes [(EvidenceRole, String)] ->
  DataEnv ->
  Map String Info ->
  Map String (String, [String]) ->
  [(EvidenceRole, String)] ->
  SExpr ->
  Fresh (SExpr, [(String, String)])
lowerFunctionAt site valueScopes ds infos env candidates expression =
  case expression of
    SSourceDefinition body ->
      lowerFunctionAt site valueScopes ds infos (M.delete compareString callStackScopeKey env) candidates body
    SCallSite name location value ->
      lowerFunctionAt (Just (name, location)) valueScopes ds infos env candidates value
    SAnn rhs (SAnnotation [] ty) ->
      case scheme ty of
        (_, predicates, _) ->
          if null predicates
            then lowerExprAt site valueScopes ds infos env candidates expression
            else do
              function <- signedIn valueScopes ds infos candidates env rhs ty
              applyEvidence
                site
                "an expression type signature"
                env
                function
                (map predicateClassTag predicates)
    _ -> lowerExprAt site valueScopes ds infos env candidates expression

-- Call-stack evidence is synthesized at each use, never generalized as a wanted.
currentCallStack :: Map String (String, [String]) -> Fresh SExpr
currentCallStack scope =
  case M.lookup compareString callStackScopeKey scope of
    Nothing -> freshPure (SPrimitive PEmptyCallStack)
    Just (evidence, _) ->
      do
        stack <- freshName "callStackValue"
        freshPure
          ( SCase
              (SVar evidence)
              [ SAlternative
                  (SConstructorPattern "MLFStackEvidence" [Just stack])
                  (SVar stack)
              ]
          )

callSiteEvidence ::
  Maybe (String, SourceSpan) ->
  String ->
  Map String (String, [String]) ->
  Fresh SExpr
callSiteEvidence site fallback scope =
  do
    stack <- currentCallStack scope
    let origin = case site of
          Just value -> value
          Nothing -> (fallback, fallbackSpan)
    case origin of
      (display, SourceSpan packageName moduleName file startLine startColumn endLine endColumn) ->
        let args = [SStringLit display, SStringLit packageName, SStringLit moduleName, SStringLit file, SIntLit startLine, SIntLit startColumn, SIntLit endLine, SIntLit endColumn]
            frame = foldl SApp (SConstructor "MLFStackFrame") args
            pushed = SApp (SApp (SPrimitive PPushCallStack) frame) stack
         in freshPure (SApp (SConstructor "MLFStackEvidence") pushed)

applyEvidence ::
  Maybe (String, SourceSpan) ->
  String ->
  Map String (String, [String]) ->
  SExpr ->
  [String] ->
  Fresh (SExpr, [(String, String)])
applyEvidence site name scope initExpr initClasses =
  Fresh
    ( \startCount startUsed ->
        let go expr revWants count used remaining =
              case remaining of
                [] -> Right ((expr, reverse revWants), count, used)
                predicate : rest ->
                  if eqString predicate callStackPredicate
                    then case runFreshState (callSiteEvidence site name scope) count used of
                      Left err -> Left err
                      Right (evidence, count1, used1) ->
                        let expr1 = SApp expr evidence
                         in seq count1 (seq expr1 (go expr1 revWants count1 used1 rest))
                    else case runFreshState (freshName "wantedDictionary") count used of
                      Left err -> Left err
                      Right (wanted, count1, used1) ->
                        let expr1 = SApp expr (SVar wanted)
                            revWants1 = (wanted, predicate) : revWants
                         in seq count1 (seq expr1 (go expr1 revWants1 count1 used1 rest))
         in go initExpr [] startCount startUsed initClasses
    )

wantedNames :: [String] -> Fresh [(String, String)]
wantedNames classes =
  mapFreshStrict
    ( \c ->
        do
          name <- freshName "wantedDictionary"
          freshPure (name, c)
    )
    classes

signedIn ::
  Dependency.ValueScopes [(EvidenceRole, String)] ->
  DataEnv ->
  Map String Info ->
  [(EvidenceRole, String)] ->
  Map String (String, [String]) ->
  SExpr ->
  SType ->
  Fresh SExpr
signedIn valueScopes ds infos available scope expression ty =
  do
    translated <- freshLift (translateScheme ds infos ty)
    lowerSignedBody valueScopes ds infos available scope expression ty translated

lowerSignedBody ::
  Dependency.ValueScopes [(EvidenceRole, String)] ->
  DataEnv ->
  Map String Info ->
  [(EvidenceRole, String)] ->
  Map String (String, [String]) ->
  SExpr ->
  SType ->
  SType ->
  Fresh SExpr
lowerSignedBody valueScopes ds infos available =
  lowerSignedBodyIn (Dependency.mapScopes (wantedScope valueScopes) valueScopes) ds infos (wantedScope valueScopes available)

lowerSignedBodyIn ::
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  WantedScope ->
  Map String (String, [String]) ->
  SExpr ->
  SType ->
  SType ->
  Fresh SExpr
lowerSignedBodyIn = lowerSignedBodyInWithTypeScope M.empty

lowerSignedBodyInWithTypeScope ::
  Map String Kind ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  WantedScope ->
  Map String (String, [String]) ->
  SExpr ->
  SType ->
  SType ->
  Fresh SExpr
lowerSignedBodyInWithTypeScope outerTypeScope valueScopes ds infos available scope expression ty translated =
  lowerSignedBodySegmentsWithTypeScope
    outerTypeScope
    valueScopes
    ds
    infos
    available
    scope
    expression
    [MethodEvidenceSegment (case scheme ty of (_, ps, _) -> ps) translated]

lowerSignedBodySegmentsWithTypeScope ::
  Map String Kind ->
  Dependency.ValueScopes WantedScope ->
  DataEnv ->
  Map String Info ->
  WantedScope ->
  Map String (String, [String]) ->
  SExpr ->
  [MethodEvidenceSegment] ->
  Fresh SExpr
lowerSignedBodySegmentsWithTypeScope outerTypeScope valueScopes ds infos available scope expression segments =
  case expression of
    -- A copied top-level definition keeps its original managed lexical scope.
    -- Peel provenance before installing this definition's own explicit givens.
    SSourceDefinition body ->
      lowerSignedBodySegmentsWithTypeScope
        M.empty
        valueScopes
        ds
        infos
        available
        (M.delete compareString callStackScopeKey scope)
        body
        segments
    _ -> do
      segBindings <-
        mapFreshStrict
          ( \(MethodEvidenceSegment preds segTy) -> do
              ns <- mapFreshStrict (\_ -> freshName "givenDictionary") preds
              freshPure (segTy, zip preds ns)
          )
          segments
      let allPairs = concatMap snd segBindings
          ordinary = filter (\(p, _) -> not (isCallStackPredicate p)) allPairs
          local = addGivens (map snd ordinary) available
          stackScope =
            foldlStrict
              ( \env (predicate, name) ->
                  if isCallStackPredicate predicate
                    then M.insert compareString callStackScopeKey (name, []) env
                    else env
              )
              scope
              allPairs
          bodyTypeScope =
            foldlStrict
              (\acc (segTy, _) -> K.extendTypeScope ds acc segTy)
              outerTypeScope
              segBindings
      boundValueShared20 <-
        lowerExprUsingWithTypeScope
          bodyTypeScope
          False
          False
          (\_ -> Nothing)
          Nothing
          valueScopes
          ds
          infos
          stackScope
          local
          expression
      case boundValueShared20 of
        (body, wants) ->
          do
            let closed = closePlannedWants infos local wants body
                wrapped =
                  foldlStrict
                    ( \inner (segTy, pairs) ->
                        SChecked
                          segTy
                          (foldlStrict (\b (_, n) -> SLam n Nothing b) inner (reverse pairs))
                    )
                    closed
                    (reverse segBindings)
            freshPure wrapped

-- These wants come from qualifiedParameters after its fresh-name traversal.
-- An empty plan substitutes no lexical variables and preserves the source.
closePlannedWants infos candidates wants expression = case wants of
  [] -> expression
  _ -> closeWantsIn infos candidates wants expression

closeWants ::
  Map String Info ->
  [(EvidenceRole, String)] ->
  [(String, String)] ->
  SExpr ->
  SExpr
closeWants infos candidates = closeWantsIn infos (NamedEvidence candidates)

closeWantsIn infos candidates wants expression =
  let replacements =
        M.fromList
          compareString
          ( concatMap
              ( \(n, c) ->
                  if eqString c quantifiedClassToken
                    then [(n, quantifiedClassToken)]
                    else case M.lookup compareString c infos of
                      Nothing -> []
                      Just (Info _ dict _ _ _) -> [(n, dict)]
              )
              wants
          )
   in withGivenScope candidates (closeWantedIn replacements candidates expression)

closeWanted :: Map String String -> [(EvidenceRole, String)] -> SExpr -> SExpr
closeWanted replacements candidates = closeWantedIn replacements (NamedEvidence candidates)

closeWantedIn = closeWantedReading False

closeWantedReading nested replacements candidates expression =
  case expression of
    SGivenScope names body -> SGivenScope names (closeWantedReading True replacements candidates body)
    SSourceDefinition body -> SSourceDefinition (closeWantedReading nested replacements candidates body)
    SDeclScope ids body -> SDeclScope ids (closeWantedReading nested replacements candidates body)
    SCallSite name location body ->
      SCallSite name location (closeWantedReading nested replacements candidates body)
    SVar n ->
      case M.lookup compareString n replacements of
        Nothing -> expression
        Just d ->
          let hole = wantedHole candidates d
           in if nested then withGivenScope candidates hole else hole
    SLocalLambda binder a b -> SLocalLambda binder a (closeWantedReading nested replacements candidates b)
    SLam n a b -> SLam n a (closeWantedReading nested replacements candidates b)
    SBindDictionaries names body ->
      SBindDictionaries names (closeWantedReading nested replacements candidates body)
    SApp a b ->
      SApp (closeWantedReading nested replacements candidates a) (closeWantedReading nested replacements candidates b)
    SApplyDictionaries function names ->
      let receivesEvidence n = M.member compareString n replacements
          functionReceivesEvidence = case function of
            LexicalRef n -> receivesEvidence n
            _ -> False
       in if functionReceivesEvidence || any receivesEvidence names
            then closeWantedReading nested replacements candidates (dictionaryApplication function names)
            else expression
    SLocalLet binder a b ->
      SLocalLet binder (closeWantedReading nested replacements candidates a) (closeWantedReading nested replacements candidates b)
    SLet n a b ->
      SLet n (closeWantedReading nested replacements candidates a) (closeWantedReading nested replacements candidates b)
    SAnn a ty -> SAnn (closeWantedReading nested replacements candidates a) ty
    SSignature a ty -> SSignature (closeWantedReading nested replacements candidates a) ty
    SCase a branches ->
      SCase
        (closeWantedReading nested replacements candidates a)
        ( map
            (\(SAlternative p b) -> SAlternative p (closeWantedReading nested replacements candidates b))
            branches
        )
    SChecked ty a -> SChecked ty (closeWantedReading nested replacements candidates a)
    SLocalRec definitions body ->
      SLocalRec
        (map (\(b, mode, rhs) -> (b, mode, closeWantedReading nested replacements candidates rhs)) definitions)
        (closeWantedReading nested replacements candidates body)
    SLetRec definitions body ->
      SLetRec
        (map (\(n, t, a) -> (n, t, closeWantedReading nested replacements candidates a)) definitions)
        (closeWantedReading nested replacements candidates body)
    _ -> expression

data InstMethodFrame
  = IMArrowLeft SType
  | IMArrowRight SType
  | IMAppLeft SType
  | IMAppRight SType
  | IMConArg String [SType] [SType]
  | IMQualPredArg String [SType] [SType] [SPredicate] [SPredicate] SType
  | IMQualBody [SPredicate]
  | IMForallBound Flag String String SType (Map String SType)
  | IMForallBody Flag String SType (Map String SType)

-- Iterative, capture-avoiding method type instantiation (`O(N log N)` time and
-- `O(1)` call stack even on wide/deep constrained method signatures).
instantiateMethod :: Map String SType -> SType -> Fresh SType
instantiateMethod arguments root =
  Fresh
    ( \startCount startUsed ->
        let forbidden0 =
              foldlStrict
                (\s n -> S.insert compareString n s)
                (S.fromList compareString (typeNames root))
                (concatMap typeNames (M.elems arguments))
            allocFresh count used forbidden =
              case runFreshState (freshName "methodType") count used of
                Left err -> Left err
                Right (name, nextCount, used1) ->
                  if S.member compareString name forbidden
                    then seq nextCount (seq used1 (allocFresh nextCount used1 forbidden))
                    else
                      let forb1 = S.insert compareString name forbidden
                       in seq nextCount (seq used1 (seq forb1 (Right (name, nextCount, used1, forb1))))
            drivePreds env frames count used forb revPreds remaining body =
              case remaining of
                [] -> down env (IMQualBody (reverse revPreds) : frames) count used forb body
                pred@(SQuantifiedPredicate _ _ _ _) : morePreds ->
                  case runFreshState (instantiatePredicate env pred) count used of
                    Left err -> Left err
                    Right (p, count1, used1) -> drivePreds env frames count1 used1 forb (p : revPreds) morePreds body
                SPredicate c ts : morePreds ->
                  case ts of
                    [] -> drivePreds env frames count used forb (SPredicate c [] : revPreds) morePreds body
                    firstArg : moreArgs ->
                      down env (IMQualPredArg c [] moreArgs revPreds morePreds body : frames) count used forb firstArg
            down env frames count used forb ty =
              case ty of
                STVar n -> up env frames count used forb (M.findWithDefault compareString ty n env)
                SForall flag n bound body ->
                  case allocFresh count used forb of
                    Left err -> Left err
                    Right (fresh, count1, used1, forb1) ->
                      down env (IMForallBound flag n fresh body env : frames) count1 used1 forb1 bound
                SArrow a b -> down env (IMArrowLeft b : frames) count used forb a
                STypeApp f a -> down env (IMAppLeft a : frames) count used forb f
                SCon c types ->
                  case types of
                    [] ->
                      let next = D.applySTypeCon c []
                       in seq next (up env frames count used forb next)
                    firstArg : moreArgs ->
                      down env (IMConArg c [] moreArgs : frames) count used forb firstArg
                SQualified predicates body ->
                  drivePreds env frames count used forb [] predicates body
                _ -> up env frames count used forb ty
            up env frames count used forb val =
              case frames of
                [] -> Right (val, count, used)
                frame : rest ->
                  case frame of
                    IMArrowLeft b -> down env (IMArrowRight val : rest) count used forb b
                    IMArrowRight x -> up env rest count used forb (SArrow x val)
                    IMAppLeft a -> down env (IMAppRight val : rest) count used forb a
                    IMAppRight x ->
                      let next = D.applyArrowSTypeArgs x [val]
                       in seq next (up env rest count used forb next)
                    IMConArg c revArgs remaining ->
                      let revArgs1 = val : revArgs
                       in case remaining of
                            [] ->
                              let next = D.applySTypeCon c (reverse revArgs1)
                               in seq next (up env rest count used forb next)
                            nextArg : moreArgs ->
                              down env (IMConArg c revArgs1 moreArgs : rest) count used forb nextArg
                    IMQualPredArg c revArgs moreArgs revPreds morePreds body ->
                      let revArgs1 = val : revArgs
                       in case moreArgs of
                            [] -> drivePreds env rest count used forb (SPredicate c (reverse revArgs1) : revPreds) morePreds body
                            nextArg : restArgs ->
                              down env (IMQualPredArg c revArgs1 restArgs revPreds morePreds body : rest) count used forb nextArg
                    IMQualBody ps -> up env rest count used forb (SQualified ps val)
                    IMForallBound flag n fresh body oldEnv ->
                      let env1 = M.insert compareString n (STVar fresh) oldEnv
                       in seq env1 (down env1 (IMForallBody flag fresh val oldEnv : rest) count used forb body)
                    IMForallBody flag fresh bound2 oldEnv ->
                      up oldEnv rest count used forb (SForall flag fresh bound2 val)
         in down arguments [] startCount startUsed forbidden0 root
    )

instantiatePredicate :: Map String SType -> SPredicate -> Fresh SPredicate
instantiatePredicate arguments pred =
  case pred of
    SPredicate c ts -> do
      args <- mapFreshStrict (instantiateMethod arguments) ts
      freshPure (SPredicate c args)
    SQuantifiedPredicate vars ctx c ts -> do
      let baseForbidden =
            append
              (concatMap typeNames (M.elems arguments))
              (predicateTypeNames pred)
          renameVars forbidden acc remaining = case remaining of
            [] -> freshPure (reverse acc)
            (v, mk) : more -> do
              v' <- freshAvoid v forbidden
              renameVars (v' : forbidden) ((v, v', mk) : acc) more
      renamed <- renameVars baseForbidden [] vars
      let innerArgs =
            M.union
              compareString
              (M.fromList compareString (map (\(v, v', _) -> (v, STVar v')) renamed))
              arguments
      ctx' <- mapFreshStrict (instantiatePredicate innerArgs) ctx
      ts' <- mapFreshStrict (instantiateMethod innerArgs) ts
      freshPure (SQuantifiedPredicate (map (\(_, v', mk) -> (v', mk)) renamed) ctx' c ts')

freshAvoid :: String -> [String] -> Fresh String
freshAvoid prefix forbidden =
  let forbiddenSet = S.fromList compareString forbidden
   in Fresh
        ( \startCount startUsed ->
            let loop count used =
                  case runFreshState (freshName prefix) count used of
                    Left err -> Left err
                    Right (name, nextCount, used1) ->
                      if S.member compareString name forbiddenSet
                        then seq nextCount (seq used1 (loop nextCount used1))
                        else Right (name, nextCount, used1)
             in loop startCount startUsed
        )

substitutePredicate :: String -> SType -> SPredicate -> SPredicate
substitutePredicate name replacement =
  Surface.substSPredUsing D.applyArrowSTypeArgs (M.singleton name replacement)

data SubSTypeFrame
  = SubArrowLeft SType
  | SubArrowRight SType
  | SubAppLeft SType
  | SubAppRight SType
  | SubConArg String [SType] [SType]
  | SubQualPredArg String [SType] [SType] [SPredicate] [SPredicate] SType
  | SubQualBody [SPredicate]
  | SubForallBound Flag String SType
  | SubForallBody Flag String SType

-- Iterative, 2 MiB stack-safe `SType` variable substitution.
substitute :: String -> SType -> SType -> SType
substitute name replacement root =
  let freeReplacement = S.fromList compareString (K.freeSTypeNamesInOrder replacement)
      drivePreds frames revPreds remaining body =
        case remaining of
          [] -> down (SubQualBody (reverse revPreds) : frames) body
          p@(SQuantifiedPredicate _ _ _ _) : morePreds ->
            drivePreds frames (substitutePredicate name replacement p : revPreds) morePreds body
          SPredicate c ts : morePreds ->
            case ts of
              [] -> drivePreds frames (SPredicate c [] : revPreds) morePreds body
              firstArg : moreArgs ->
                down (SubQualPredArg c [] moreArgs revPreds morePreds body : frames) firstArg
      down frames ty =
        case ty of
          STVar a -> up frames (if eqString name a then replacement else ty)
          SForall flag a bound body ->
            if not (eqString a name) && S.member compareString a freeReplacement
              then up frames (Surface.substSTypeUsing D.applyArrowSTypeArgs (M.singleton name replacement) ty)
              else down (SubForallBound flag a body : frames) bound
          SArrow a b -> down (SubArrowLeft b : frames) a
          STypeApp f a -> down (SubAppLeft a : frames) f
          SCon c types ->
            case types of
              [] ->
                let next = D.applySTypeCon c []
                 in seq next (up frames next)
              firstArg : moreArgs -> down (SubConArg c [] moreArgs : frames) firstArg
          SQualified predicates body -> drivePreds frames [] predicates body
          _ -> up frames ty
      up frames val =
        case frames of
          [] -> val
          frame : rest ->
            case frame of
              SubArrowLeft b -> down (SubArrowRight val : rest) b
              SubArrowRight x -> up rest (SArrow x val)
              SubAppLeft a -> down (SubAppRight val : rest) a
              SubAppRight x ->
                let next = D.applyArrowSTypeArgs x [val]
                 in seq next (up rest next)
              SubConArg c revArgs remaining ->
                let revArgs1 = val : revArgs
                 in case remaining of
                      [] ->
                        let next = D.applySTypeCon c (reverse revArgs1)
                         in seq next (up rest next)
                      nextArg : moreArgs -> down (SubConArg c revArgs1 moreArgs : rest) nextArg
              SubQualPredArg c revArgs moreArgs revPreds morePreds body ->
                let revArgs1 = val : revArgs
                 in case moreArgs of
                      [] -> drivePreds rest (SPredicate c (reverse revArgs1) : revPreds) morePreds body
                      nextArg : restArgs ->
                        down (SubQualPredArg c revArgs1 restArgs revPreds morePreds body : rest) nextArg
              SubQualBody ps -> up rest (SQualified ps val)
              SubForallBound flag a body ->
                if eqString a name
                  then up rest (SForall flag a val body)
                  else down (SubForallBody flag a val : rest) body
              SubForallBody flag a bound2 -> up rest (SForall flag a bound2 val)
   in down [] root

prettyQualified :: Map String String -> XType -> String
prettyQualified names ty =
  case ty of
    XForall a bound body ->
      ("forall " ++ (prettyBinder a bound ++ (". " ++ prettyQualified names body)))
    _ ->
      case constraints names ty of
        ([], _) -> Pretty.prettyType ty
        (predicates, body) ->
          ( ( if (length predicates == 1)
                then head predicates
                else ("(" ++ (intercalate ", " predicates ++ ")"))
            )
              ++ (" => " ++ prettyQualified names body)
          )

prettyBinder :: XTyVar -> XType -> String
prettyBinder a bound =
  case bound of
    XBot -> Pretty.prettyType (XVar a)
    XBotKind kind ->
      ("(" ++ (Pretty.prettyType (XVar a) ++ (" : " ++ (prettyKindLocal kind ++ ")"))))
    _ -> ("(" ++ (Pretty.prettyType (XVar a) ++ (" >= " ++ (Pretty.prettyType bound ++ ")"))))

prettyKindLocal :: Kind -> String
prettyKindLocal kind =
  case kind of
    Star -> "*"
    KArrow a b ->
      ( ( case a of
            Star -> "*"
            _ -> ("(" ++ (prettyKindLocal a ++ ")"))
        )
          ++ (" -> " ++ prettyKindLocal b)
      )

constraints :: Map String String -> XType -> ([String], XType)
constraints names ty =
  case ty of
    XArrow (XCon dictionary args) body ->
      case M.lookup compareString dictionary names of
        Nothing -> ([], ty)
        Just name ->
          case constraints names body of
            (predicates, result) ->
              (unwords (name : map prettyArgument args) : predicates, result)
    _ -> ([], ty)

prettyArgument :: XType -> String
prettyArgument ty =
  case ty of
    XVar _ -> Pretty.prettyType ty
    XCon _ [] -> Pretty.prettyType ty
    _ -> ("(" ++ (Pretty.prettyType ty ++ ")"))
