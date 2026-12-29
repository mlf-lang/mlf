-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Kinding where

import qualified Bootstrap.Data as D
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Kind as K
import qualified Bootstrap.Map as M
import qualified Bootstrap.Set as Set
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

data KindOfFrame
  = KOArrowLeft SType SType
  | KOArrowRight SType
  | KOConArg String [Kind] [SType]
  | KOTypeAppLeft SType
  | KOTypeAppRight Kind
  | KOForallBound String SType (Map String Kind)
  | KOForallBody (Map String Kind)

checkStarKind :: DataEnv -> SType -> Kind -> Either String ()
checkStarKind ds ty k =
  if K.eqKind k Star
    then Right ()
    else case ty of
      SCon c args ->
        do
          D.checkArity ds c (length args)
          Left "term annotation must have kind *"
      _ -> Left "term annotation must have kind *"

-- Iterative, stack-safe kind checking for fixed-kind `SType`s.
-- Evaluates all `SCon` arguments before applying `K.applyKind` so argument
-- errors take precedence over constructor arity/kind errors, matching the
-- original `mapM` semantics.
kindOf :: DataEnv -> Map String Kind -> SType -> Either String Kind
kindOf ds initEnv root =
  let down env frames ty =
        case ty of
          STVar name ->
            case M.lookup compareString name env of
              Nothing -> Left ("unbound annotation type variable: " ++ name)
              Just k -> up env frames k
          SBottom -> up env frames Star
          SBottomKind k -> up env frames k
          SArrow a b -> down env (KOArrowLeft a b : frames) a
          SCon c args ->
            case args of
              [] -> up env frames (D.constructorKind ds c 0)
              firstArg : moreArgs -> down env (KOConArg c [] moreArgs : frames) firstArg
          STypeApp f a -> down env (KOTypeAppLeft a : frames) f
          SForall _ a bound body -> down env (KOForallBound a body env : frames) bound
          SQualified _ _ -> Left "class constraints must be translated before kind checking"
      up env frames k =
        case frames of
          [] -> Right k
          frame : rest ->
            case frame of
              KOArrowLeft origA b ->
                case checkStarKind ds origA k of
                  Left err -> Left err
                  Right () -> down env (KOArrowRight b : rest) b
              KOArrowRight origB ->
                case checkStarKind ds origB k of
                  Left err -> Left err
                  Right () -> up env rest Star
              KOConArg c revKs remaining ->
                let revKs1 = k : revKs
                 in case remaining of
                      [] ->
                        let ks = reverse revKs1
                         in case foldM K.applyKind (D.constructorKind ds c (length ks)) ks of
                              Left err -> Left err
                              Right resKind -> up env rest resKind
                      nextArg : moreArgs -> down env (KOConArg c revKs1 moreArgs : rest) nextArg
              KOTypeAppLeft a -> down env (KOTypeAppRight k : rest) a
              KOTypeAppRight kf ->
                case K.applyKind kf k of
                  Left err -> Left err
                  Right resKind -> up env rest resKind
              KOForallBound a body oldEnv ->
                let env1 = M.insert compareString a k oldEnv
                 in seq k (seq env1 (down env1 (KOForallBody oldEnv : rest) body))
              KOForallBody oldEnv -> up oldEnv rest k
   in down initEnv [] root

annotationType :: DataEnv -> Map String Kind -> SType -> Either String ()
annotationType ds env ty =
  do
    k <- kindOf ds env ty
    checkStarKind ds ty k

-- First-order declaration-group kind inference.
-- Keeps persistent `Kind = Star | KArrow Kind Kind` unchanged: unannotated
-- owned declaration parameters (`Star`) and flexible `SBottom` quantifiers
-- start as inference kind variables, unify across each declaration SCC, and
-- default any unconstrained residual kind variables to `Star`.
-- Checked/imported headers remain rigid: neither their declared parameter kinds
-- nor their recorded `SForall` binders are widened during reconstruction.

data TyConKind
  = FixedDataKind !Int !Kind
  | InferDataKind !Int K.InferKind
  | FixedSynKind !Int !Kind
  | InferSynKind !Int K.InferKind

data ClassKind
  = FixedClassKind [Kind]
  | InferClassKind [K.InferKind]

data QualMode
  = QualDisallowed
  | QualMethodOnly
  | QualAllowed

data InferField
  = IFParameter String
  | IFFunction InferField InferField
  | IFApplied String [InferField]
  | IFApplication InferField InferField
  | IFQuantified String K.InferKind InferField

-- Quantified arguments are checked monotypes. Only their binder kinds need
-- zonking after the enclosing declaration group has been constrained.
data InferSPredicate
  = InferSPredicate String [InferSType]
  | InferSQuantifiedPredicate [(String, K.InferKind)] [SPredicate] String [SType]

data InferSType
  = ISTVar String
  | ISBottom
  | ISBottomKind Kind
  | ISArrow InferSType InferSType
  | ISCon String [InferSType]
  | ISTypeApp InferSType InferSType
  | ISForallInferred Flag String K.InferKind InferSType
  | ISForallFixed Flag String InferSType InferSType
  | ISQualified [InferSPredicate] InferSType

data DeclNode
  = DeclData !Int DataDecl
  | DeclSyn !Int TypeSynonymDecl
  | DeclClass !Int SClassDecl

data SccWork
  = SccVisit !Int [Int]
  | SccReturn !Int !Int [Int]

data TarjanState
  = TarjanState
      !Int
      (IntMap Int)
      (IntMap Int)
      IntSet
      [Int]
      [[Int]]

-- Iterative Tarjan SCC over node ids `0 .. count - 1`.
-- Emits components in reverse topological order (dependencies before dependents).
sccComponents :: Int -> IntMap [Int] -> [[Int]]
sccComponents count adj =
  let popComponent root onStk stk acc =
        case stk of
          [] -> (onStk, [], acc)
          top : rest ->
            let onStk1 = IS.delete top onStk
                acc1 = top : acc
             in seq
                  onStk1
                  ( if top == root
                      then (onStk1, rest, acc1)
                      else popComponent root onStk1 rest acc1
                  )
      startNode v callStack (TarjanState nextIdx idxMap lowMap onStk stk revSccs) =
        let nextIdx1 = nextIdx + 1
            idxMap1 = IM.insert v nextIdx idxMap
            lowMap1 = IM.insert v nextIdx lowMap
            onStk1 = IS.insert v onStk
            stk1 = v : stk
            neighbors = IM.findWithDefault [] v adj
            st1 = TarjanState nextIdx1 idxMap1 lowMap1 onStk1 stk1 revSccs
         in seq nextIdx1 (seq idxMap1 (seq lowMap1 (seq onStk1 (step (SccVisit v neighbors : callStack) st1))))
      step callStack st@(TarjanState nextIdx idxMap lowMap onStk stk revSccs) =
        case callStack of
          [] -> st
          frame : rest ->
            case frame of
              SccVisit v neighbors ->
                case neighbors of
                  [] ->
                    let iv = IM.findWithDefault 0 v idxMap
                        lv = IM.findWithDefault 0 v lowMap
                     in if lv == iv
                          then case popComponent v onStk stk [] of
                            (onStk1, stk1, comp) ->
                              step rest (TarjanState nextIdx idxMap lowMap onStk1 stk1 (comp : revSccs))
                          else step rest st
                  w : ws ->
                    case IM.lookup w idxMap of
                      Nothing -> startNode w (SccReturn v w ws : rest) st
                      Just iw ->
                        if IS.member w onStk
                          then
                            let lv = IM.findWithDefault 0 v lowMap
                                lowMap1 = if iw < lv then IM.insert v iw lowMap else lowMap
                             in seq lowMap1 (step (SccVisit v ws : rest) (TarjanState nextIdx idxMap lowMap1 onStk stk revSccs))
                          else step (SccVisit v ws : rest) st
              SccReturn v w ws ->
                let lv = IM.findWithDefault 0 v lowMap
                    lw = IM.findWithDefault 0 w lowMap
                    lowMap1 = if lw < lv then IM.insert v lw lowMap else lowMap
                 in seq lowMap1 (step (SccVisit v ws : rest) (TarjanState nextIdx idxMap lowMap1 onStk stk revSccs))
      drive i st@(TarjanState _ idxMap _ _ _ _) =
        if i >= count
          then st
          else
            if IM.member i idxMap
              then drive (i + 1) st
              else drive (i + 1) (startNode i [] st)
   in case drive 0 (TarjanState 0 IM.empty IM.empty IS.empty [] []) of
        TarjanState _ _ _ _ _ revSccs -> reverse revSccs

zipIndices :: forall a b. Int -> (Int -> a -> b) -> [a] -> [b]
zipIndices start f items =
  let go acc idx remaining =
        case remaining of
          [] -> reverse acc
          x : rest ->
            let next = idx + 1
             in seq next (go (f idx x : acc) next rest)
   in go [] start items

collectIndexed :: forall a. IntMap a -> Int -> [a]
collectIndexed table count =
  let go acc i =
        if i < 0
          then acc
          else go (IM.get i table : acc) (i - 1)
   in go [] (count - 1)

allocParamKind :: Kind -> K.KindState -> (K.InferKind, K.KindState)
allocParamKind k st =
  case k of
    Star -> K.freshKindVar st
    _ -> (K.fromKind k, st)

allocParamKinds :: [(String, Kind)] -> K.KindState -> ([(String, K.InferKind)], K.KindState)
allocParamKinds params st0 =
  let go acc st remaining =
        case remaining of
          [] -> (reverse acc, st)
          (name, k) : rest ->
            case allocParamKind k st of
              (ik, st1) -> seq st1 (go ((name, ik) : acc) st1 rest)
   in go [] st0 params

allocFreshNames :: [String] -> K.KindState -> ([(String, K.InferKind)], K.KindState)
allocFreshNames names st0 =
  let go acc st remaining =
        case remaining of
          [] -> (reverse acc, st)
          name : rest ->
            case K.freshKindVar st of
              (ik, st1) -> seq st1 (go ((name, ik) : acc) st1 rest)
   in go [] st0 names

collectFieldTypeNames :: Field -> [String]
collectFieldTypeNames root =
  let go acc work =
        case work of
          [] -> acc
          f : rest ->
            case f of
              Parameter _ -> go acc rest
              Function a b -> go acc (a : b : rest)
              Applied c args -> go (c : acc) (append args rest)
              Application a b -> go acc (a : b : rest)
              Quantified _ _ b -> go acc (b : rest)
   in go [] [root]

data STypeWork = VisitTypes [SType] | VisitPredicates [SPredicate]

collectSTypeRefs :: SType -> ([String], [String])
collectSTypeRefs root = collectKindRefs [VisitTypes [root]]

collectPredicateRefs :: [SPredicate] -> ([String], [String])
collectPredicateRefs preds = collectKindRefs [VisitPredicates preds]

-- Both the head and the premises can add edges to the declaration SCC.
collectKindRefs :: [STypeWork] -> ([String], [String])
collectKindRefs =
  let go tys classes work = case work of
        [] -> (tys, classes)
        VisitTypes [] : rest -> go tys classes rest
        VisitPredicates [] : rest -> go tys classes rest
        VisitTypes (ty : more) : rest ->
          let next = VisitTypes more : rest
           in case ty of
                SArrow a b -> go tys classes (VisitTypes [a, b] : next)
                SCon c args -> go (c : tys) classes (VisitTypes args : next)
                STypeApp a b -> go tys classes (VisitTypes [a, b] : next)
                SForall _ _ bound body -> go tys classes (VisitTypes [bound, body] : next)
                SQualified preds body -> go tys classes (VisitPredicates preds : VisitTypes [body] : next)
                _ -> go tys classes next
        VisitPredicates (pred : more) : rest ->
          let next = VisitPredicates more : rest
           in case pred of
                SPredicate c args -> go tys (c : classes) (VisitTypes args : next)
                SQuantifiedPredicate _ ctx c args ->
                  go tys (c : classes) (VisitPredicates ctx : VisitTypes args : next)
   in go [] []

data FreeSTypeWork
  = FreeVisit (Set String) SType
  | FreePredicate (Set String) SPredicate

freeSTypeNamesInOrder :: SType -> [String]
freeSTypeNamesInOrder = freeSTypeNamesInOrderFrom Set.empty

-- Shared with implicit outer quantification in the parser. Restore the
-- surrounding bound set for the next predicate and the qualified body.
freeSTypeNamesInOrderFrom :: Set String -> SType -> [String]
freeSTypeNamesInOrderFrom = collectFreeSTypeNames True

-- The parser's legacy freeTypeNames needs all occurrences in lexical order.
-- Only implicit quantification and method inference deduplicate them.
collectFreeSTypeNames :: Bool -> Set String -> SType -> [String]
collectFreeSTypeNames distinct outerBound root =
  let pushTypes bound args rest =
        foldlStrict (\acc arg -> FreeVisit bound arg : acc) rest (reverse args)
      pushPreds bound preds rest =
        foldlStrict (\acc pred -> FreePredicate bound pred : acc) rest (reverse preds)
      go seen revAcc work =
        case work of
          [] -> reverse revAcc
          FreePredicate bound pred : rest ->
            case pred of
              SPredicate _ args -> go seen revAcc (pushTypes bound args rest)
              SQuantifiedPredicate vars ctx _ args ->
                let inner = foldlStrict (\env (v, _) -> Set.insert compareString v env) bound vars
                    next = pushTypes inner args rest
                 in seq inner (seq next (go seen revAcc (pushPreds inner ctx next)))
          FreeVisit bound ty : rest ->
            case ty of
              STVar a ->
                if Set.member compareString a bound || (distinct && Set.member compareString a seen)
                  then go seen revAcc rest
                  else
                    let seen1 = if distinct then Set.insert compareString a seen else seen
                        revAcc1 = a : revAcc
                     in seq seen1 (seq revAcc1 (go seen1 revAcc1 rest))
              SArrow a b -> go seen revAcc (FreeVisit bound a : FreeVisit bound b : rest)
              STypeApp a b -> go seen revAcc (FreeVisit bound a : FreeVisit bound b : rest)
              SCon _ args -> go seen revAcc (pushTypes bound args rest)
              SForall _ a bnd body ->
                let bound1 = Set.insert compareString a bound
                 in seq bound1 (go seen revAcc (FreeVisit bound bnd : FreeVisit bound1 body : rest))
              SQualified preds body -> go seen revAcc (pushPreds bound preds (FreeVisit bound body : rest))
              _ -> go seen revAcc rest
   in go Set.empty [] [FreeVisit outerBound root]

freeSTypeNames :: SType -> [String]
freeSTypeNames ty = Set.toList (Set.fromList compareString (freeSTypeNamesInOrder ty))

-- Iterative free type variables occurring in the unconstrained body of a type
-- (ignoring `SQualified` predicate arguments while respecting `SForall`
-- binders), used to verify class method ambiguity.
freeUnconstrainedBodyNames :: SType -> [String]
freeUnconstrainedBodyNames root =
  let go seen revAcc work =
        case work of
          [] -> reverse revAcc
          FreePredicate _ _ : rest -> go seen revAcc rest
          FreeVisit bound ty : rest ->
            case ty of
              STVar a ->
                if Set.member compareString a bound || Set.member compareString a seen
                  then go seen revAcc rest
                  else
                    let seen1 = Set.insert compareString a seen
                     in seq seen1 (go seen1 (a : revAcc) rest)
              SArrow a b -> go seen revAcc (FreeVisit bound a : FreeVisit bound b : rest)
              STypeApp a b -> go seen revAcc (FreeVisit bound a : FreeVisit bound b : rest)
              SCon _ args -> go seen revAcc (append (map (FreeVisit bound) args) rest)
              SForall _ a bnd body ->
                let bound1 = Set.insert compareString a bound
                 in seq bound1 (go seen revAcc (FreeVisit bound bnd : FreeVisit bound1 body : rest))
              SQualified _ body -> go seen revAcc (FreeVisit bound body : rest)
              _ -> go seen revAcc rest
   in go Set.empty [] [FreeVisit Set.empty root]

withoutNames :: [String] -> [String] -> [String]
withoutNames names excluded =
  let hidden = Set.fromList compareString excluded
   in filter (\n -> not (Set.member compareString n hidden)) names

isManagedOnlyPreds :: [SPredicate] -> Bool
isManagedOnlyPreds preds =
  let managed pred = case pred of
        SPredicate name _ -> eqString name stackPredicateName
        SQuantifiedPredicate _ _ _ _ -> False
   in all managed preds

quantifiedMethodError :: String
quantifiedMethodError = "quantified constraints are not permitted in class method contexts"

-- Iterative scan returning `Just True` if the first nested `SQualified` uses
-- only managed `HasCallStack` predicates (including an empty predicate list,
-- preserving M1-A legacy parity), `Just False` if it includes any ordinary
-- class constraint, or `Nothing` if no `SQualified` occurs.
findQualifiedIn :: SType -> Maybe Bool
findQualifiedIn root =
  let go work =
        case work of
          [] -> Nothing
          t : rest ->
            case t of
              SQualified preds _ -> Just (isManagedOnlyPreds preds)
              SForall _ _ a b -> go (a : b : rest)
              SArrow a b -> go (a : b : rest)
              STypeApp a b -> go (a : b : rest)
              SCon _ ts -> go (append ts rest)
              _ -> go rest
   in go [root]

hasQualifiedIn :: SType -> Bool
hasQualifiedIn root = isJust (findQualifiedIn root)

maxMethodConstraints :: Int
maxMethodConstraints = 32

-- Bounded predicate counter stopping at `maxMethodConstraints + 1` so both
-- `validateMethodConstraints` and `Classes.methodEvidenceTypeIn` reject
-- oversized constraint lists in O(1) without scanning arbitrarily long tails.
addMethodConstraintCount :: Int -> [SPredicate] -> Either String Int
addMethodConstraintCount count0 preds0 =
  let go n xs =
        case xs of
          [] -> Right n
          _ : rest ->
            let n1 = n + 1
             in if n1 > maxMethodConstraints
                  then Left ("class method constraint count exceeds limit of " ++ showInt maxMethodConstraints)
                  else seq n1 (go n1 rest)
   in go count0 preds0

maxMethodConstraintArgDepth :: Int
maxMethodConstraintArgDepth = 32

maxMethodConstraintArgNodes :: Int
maxMethodConstraintArgNodes = 256

data MethodArgWork
  = MAType !Int SType
  | MATypeList !Int [SType]
  | MAPredList !Int [SPredicate]

-- One budget per dictionary, shared across all its type arguments. Keep
-- list tails as cursors so rejecting a wide application never forces its tail.
validateMethodPredicateArgs :: [SType] -> Either String ()
validateMethodPredicateArgs args =
  let tooLarge = Left ("class method constraint argument size exceeds limit of " ++ showInt maxMethodConstraintArgNodes)
      go count work =
        case work of
          [] -> Right ()
          MATypeList depth ts : rest ->
            case ts of
              [] -> go count rest
              t : more -> go count (MAType depth t : MATypeList depth more : rest)
          MAPredList depth ps : rest ->
            case ps of
              [] -> go count rest
              SQuantifiedPredicate _ _ _ _ : _ -> Left quantifiedMethodError
              -- A nested context can contain arbitrarily many nullary
              -- predicates. Charge each node even when it has no children.
              SPredicate _ ts : more ->
                if count >= maxMethodConstraintArgNodes
                  then tooLarge
                  else
                    let next = count + 1
                     in seq next (go next (MATypeList depth ts : MAPredList depth more : rest))
          MAType depth ty : rest ->
            if depth > maxMethodConstraintArgDepth
              then Left ("class method constraint argument depth exceeds limit of " ++ showInt maxMethodConstraintArgDepth)
              else
                if count >= maxMethodConstraintArgNodes
                  then tooLarge
                  else
                    let next = count + 1
                        child = depth + 1
                        pair a b = MAType child a : MAType child b : rest
                        more = case ty of
                          SArrow a b -> pair a b
                          STypeApp f a -> pair f a
                          SCon _ ts -> MATypeList child ts : rest
                          SForall _ _ lower body -> pair lower body
                          SQualified ps body -> MAPredList child ps : MAType child body : rest
                          _ -> rest
                     in seq next (go next more)
   in go 0 [MATypeList 0 args]

validateMethodPredicates :: [SPredicate] -> Either String ()
validateMethodPredicates preds =
  case preds of
    [] -> Right ()
    SQuantifiedPredicate _ _ _ _ : _ -> Left quantifiedMethodError
    SPredicate name args : more ->
      if eqString name stackPredicateName
        then
          if null args
            then validateMethodPredicates more
            else Left "HasCallStack takes no type arguments"
        else case validateMethodPredicateArgs args of
          Left err -> Left err
          Right () -> validateMethodPredicates more

-- Preserve the shape diagnostic for a misplaced ordinary context, even
-- when a predicate in that context also has the wrong arity.
methodGroupAllowed :: Bool -> Bool -> SType -> Bool
methodGroupAllowed managed seenQual body =
  managed
    || ( not seenQual
           && case body of
             SForall _ _ _ _ -> False
             SQualified _ _ -> False
             _ -> True
       )

-- Iterative pre-pass matching `Classes.methodEvidenceTypeIn` before kinding a
-- class method: ordinary (or mixed) method constraints follow MLF's prenex
-- scheme form `forall vars. (C1, ..., Cm) => Body` (matching `Module.hs`
-- default methods, `Constraint.CChecked`, and canonical `Field` rendering),
-- while pure managed `HasCallStack`-only prefixes preserve legacy M1-A parity.
validatedMethodBody :: SType -> Either String SType
validatedMethodBody root =
  let go seenQual count ty =
        case ty of
          SForall _ _ _ body -> go seenQual count body
          SQualified preds body ->
            case addMethodConstraintCount count preds of
              Left err -> Left err
              Right count1 ->
                let managed = isManagedOnlyPreds preds
                 in if methodGroupAllowed managed seenQual body
                      then case validateMethodPredicates preds of
                        Left err -> Left err
                        Right () -> if managed then go True count1 body else Right body
                      else Left "class constraints must occur at the outside of a type scheme"
          _ -> Right ty
   in go False 0 root

validateMethodConstraints :: SType -> Either String ()
validateMethodConstraints root = do
  body <- validatedMethodBody root
  case findQualifiedIn body of
    Nothing -> Right ()
    Just True -> Left "managed method constraints must occur outside the method body type"
    Just False -> Left "method constraints must occur outside the method body type"

primitiveTyConKinds :: Map String TyConKind
primitiveTyConKinds = M.map (\k -> FixedDataKind (K.kindArity k) k) D.primitiveKinds

dataDeclFullKind :: DataDecl -> Kind
dataDeclFullKind d = K.arrowsKind (map snd (D.datatypeBinders d)) Star

dataEnvTyConKinds :: DataEnv -> Map String TyConKind
dataEnvTyConKinds (DataEnv _ _ ks) = M.map (\k -> FixedDataKind (K.kindArity k) k) ks

data DataFieldFrame
  = DFFnLeft Field
  | DFFnRight InferField
  | DFAppLeft Field
  | DFAppRight InferField K.InferKind
  | DFAppliedArg String [InferField] K.InferKind [Field]
  | DFQuant String K.InferKind (Map String K.InferKind)

-- Iterative, stack-safe kind inference for datatype constructor fields.
inferDataField ::
  Map String TyConKind ->
  Map String K.InferKind ->
  Field ->
  K.KindState ->
  Either String (InferField, K.InferKind, K.KindState)
inferDataField tyConEnv initScope root initSt =
  let down scope frames field st =
        case field of
          Parameter p ->
            case M.lookup compareString p scope of
              Nothing -> Left ("unbound data type parameter: " ++ p)
              Just k -> up scope frames (IFParameter p) k st
          Function a b -> down scope (DFFnLeft b : frames) a st
          Applied c args ->
            case M.lookup compareString c tyConEnv of
              Nothing -> Left ("unknown field type: " ++ c)
              Just entry ->
                let actual = length args
                    checkAndStart =
                      case entry of
                        FixedDataKind arity k ->
                          if actual > arity
                            then
                              Left
                                ( "invalid type constructor arity: "
                                    ++ (c ++ (" expects " ++ (showInt arity ++ (", got " ++ showInt actual))))
                                )
                            else Right (K.fromKind k)
                        InferDataKind arity ik ->
                          if actual > arity
                            then
                              Left
                                ( "invalid type constructor arity: "
                                    ++ (c ++ (" expects " ++ (showInt arity ++ (", got " ++ showInt actual))))
                                )
                            else Right ik
                        FixedSynKind arity k ->
                          if actual < arity
                            then
                              Left
                                ( "partially applied type synonym "
                                    ++ (c ++ (": expects " ++ (showInt arity ++ (" arguments, got " ++ showInt actual))))
                                )
                            else Right (K.fromKind k)
                        InferSynKind arity ik ->
                          if actual < arity
                            then
                              Left
                                ( "partially applied type synonym "
                                    ++ (c ++ (": expects " ++ (showInt arity ++ (" arguments, got " ++ showInt actual))))
                                )
                            else Right ik
                 in case checkAndStart of
                      Left err -> Left err
                      Right startKind ->
                        case args of
                          [] -> up scope frames (IFApplied c []) startKind st
                          firstArg : moreArgs ->
                            down scope (DFAppliedArg c [] startKind moreArgs : frames) firstArg st
          Application a b -> down scope (DFAppLeft b : frames) a st
          Quantified v k body ->
            case allocParamKind k st of
              (kv, st1) ->
                let scope1 = M.insert compareString v kv scope
                 in seq st1 (seq scope1 (down scope1 (DFQuant v kv scope : frames) body st1))
      up scope frames val kVal st =
        case frames of
          [] -> Right (val, kVal, st)
          frame : rest ->
            case frame of
              DFFnLeft b ->
                case K.unifyKind K.IKStar kVal st of
                  Left err -> Left ("kind mismatch: function fields require kind * arguments (" ++ (err ++ ")"))
                  Right st1 -> seq st1 (down scope (DFFnRight val : rest) b st1)
              DFFnRight a' ->
                case K.unifyKind K.IKStar kVal st of
                  Left err -> Left ("kind mismatch: function fields require kind * arguments (" ++ (err ++ ")"))
                  Right st1 -> seq st1 (up scope rest (IFFunction a' val) K.IKStar st1)
              DFAppLeft b -> down scope (DFAppRight val kVal : rest) b st
              DFAppRight a' ka ->
                case K.applyInferKind ka kVal st of
                  Left err -> Left err
                  Right (resKind, st1) -> seq st1 (up scope rest (IFApplication a' val) resKind st1)
              DFAppliedArg c revArgs curKind remaining ->
                case K.applyInferKind curKind kVal st of
                  Left err -> Left err
                  Right (resKind, st1) ->
                    let revArgs1 = val : revArgs
                     in seq
                          st1
                          ( case remaining of
                              [] -> up scope rest (IFApplied c (reverse revArgs1)) resKind st1
                              nextArg : moreArgs ->
                                down scope (DFAppliedArg c revArgs1 resKind moreArgs : rest) nextArg st1
                          )
              DFQuant v kv oldScope ->
                up oldScope rest (IFQuantified v kv val) kVal st
   in down initScope [] root initSt

data ZonkFieldFrame
  = ZFFnLeft InferField
  | ZFFnRight Field
  | ZFAppLeft InferField
  | ZFAppRight Field
  | ZFAppliedArg String [Field] [InferField]
  | ZFQuant String Kind

zonkInferFieldChecked :: IntMap K.InferKind -> InferField -> Either String Field
zonkInferFieldChecked subst root =
  let down frames field =
        case field of
          IFParameter p -> up frames (Parameter p)
          IFFunction a b -> down (ZFFnLeft b : frames) a
          IFApplied c args ->
            case args of
              [] -> up frames (Applied c [])
              firstArg : moreArgs -> down (ZFAppliedArg c [] moreArgs : frames) firstArg
          IFApplication a b -> down (ZFAppLeft b : frames) a
          IFQuantified v ik body ->
            case K.defaultKindChecked subst ik of
              Left err -> Left err
              Right k -> seq k (down (ZFQuant v k : frames) body)
      up frames val =
        case frames of
          [] -> Right val
          frame : rest ->
            case frame of
              ZFFnLeft b -> down (ZFFnRight val : rest) b
              ZFFnRight a' -> up rest (Function a' val)
              ZFAppLeft b -> down (ZFAppRight val : rest) b
              ZFAppRight a' -> up rest (Application a' val)
              ZFAppliedArg c revArgs remaining ->
                let revArgs1 = val : revArgs
                 in case remaining of
                      [] -> up rest (Applied c (reverse revArgs1))
                      nextArg : moreArgs -> down (ZFAppliedArg c revArgs1 moreArgs : rest) nextArg
              ZFQuant v k -> up rest (Quantified v k val)
   in down [] root

data InferTypeState
  = InferTypeState
      K.KindState
      (Map String K.InferKind)

inferSTypeState :: InferTypeState -> K.KindState
inferSTypeState (InferTypeState st _) = st

requireStarSType ::
  Map String TyConKind ->
  DataEnv ->
  SType ->
  K.InferKind ->
  InferTypeState ->
  Either String InferTypeState
requireStarSType tyConEnv fallbackEnv original tyKind (InferTypeState st ambient) =
  let headKind = K.zonkHead (K.kindSubst st) tyKind
   in case headKind of
        K.IKStar -> Right (InferTypeState st ambient)
        K.IKVar _ ->
          case K.unifyKind K.IKStar headKind st of
            Left err -> Left ("kind mismatch: term annotation must have kind * (" ++ (err ++ ")"))
            Right st1 -> seq st1 (Right (InferTypeState st1 ambient))
        K.IKArrow _ _ _ ->
          case original of
            SCon c args ->
              case M.lookup compareString c tyConEnv of
                Just (FixedDataKind arity _) ->
                  if length args /= arity
                    then
                      Left
                        ( "invalid type constructor arity: "
                            ++ (c ++ (" expects " ++ (showInt arity ++ (", got " ++ showInt (length args)))))
                        )
                    else Left ("kind mismatch: term annotation must have kind *, got " ++ K.prettyInferKind (K.kindSubst st) headKind)
                Just (InferDataKind arity _) ->
                  if length args /= arity
                    then
                      Left
                        ( "invalid type constructor arity: "
                            ++ (c ++ (" expects " ++ (showInt arity ++ (", got " ++ showInt (length args)))))
                        )
                    else Left ("kind mismatch: term annotation must have kind *, got " ++ K.prettyInferKind (K.kindSubst st) headKind)
                _ ->
                  case D.checkArity fallbackEnv c (length args) of
                    Left err -> Left err
                    Right () ->
                      Left ("kind mismatch: term annotation must have kind *, got " ++ K.prettyInferKind (K.kindSubst st) headKind)
            _ ->
              Left ("kind mismatch: term annotation must have kind *, got " ++ K.prettyInferKind (K.kindSubst st) headKind)

applyConInferKind :: K.InferKind -> K.InferKind -> K.KindState -> Either String (K.InferKind, K.KindState)
applyConInferKind fnKind argKind st =
  case K.zonkHead (K.kindSubst st) fnKind of
    K.IKStar -> Left "invalid type constructor arity: a type of kind * cannot be applied"
    _ -> K.applyInferKind fnKind argKind st

isConcreteStarHead :: SType -> Bool
isConcreteStarHead ty =
  case ty of
    SCon _ _ -> True
    SBottom -> True
    SBottomKind _ -> True
    SArrow _ _ -> True
    _ -> False

data InferSTypeFrame
  = ISTArrowLeft SType SType
  | ISTArrowRight InferSType SType
  | ISTConArg String [InferSType] K.InferKind [SType]
  | ISTTypeAppLeft SType SType
  | ISTTypeAppRight InferSType K.InferKind SType
  | ISTForallInferred Flag String K.InferKind (Map String K.InferKind) QualMode
  | ISTForallBound Flag String SType (Map String K.InferKind) QualMode
  | ISTForallFixedBody Flag String InferSType (Map String K.InferKind) QualMode
  | ISTQualMethodBody [InferSPredicate] SType
  | ISTQualAllowedBody [SPredicate] SType
  | ISTQualPredArg String [InferSType] K.InferKind [(SType, K.InferKind)] [InferSPredicate] [SPredicate] InferSType

-- Iterative, stack-safe kind inference over `SType`.
-- When `inferForalls` is `True`, unannotated `SForall Flexible v SBottom`
-- binders become inference kind variables; when `False` (checked headers and
-- `inferMethodImplicitKinds`), recorded `SForall` binders stay rigidly `Star`.
inferSType ::
  Map String TyConKind ->
  DataEnv ->
  Map String ClassKind ->
  Bool ->
  QualMode ->
  Bool ->
  Map String K.InferKind ->
  SType ->
  InferTypeState ->
  Either String (InferSType, K.InferKind, InferTypeState)
inferSType tyConEnv fallbackEnv classEnv inferForalls initQualMode allowAmbient initScope root initIts =
  -- Ordinary predicates are legal only in the leading context. Leading
  -- foralls preserve the initial mode, even when arguments require
  -- QualDisallowed while descending into the predicate.
  let drivePreds scope frames revPreds remainingPreds body' its =
        case remainingPreds of
          [] -> up initQualMode scope frames (ISQualified (reverse revPreds) body') K.IKStar its
          pred@(SQuantifiedPredicate _ _ _ _) : morePreds ->
            case inferSPredicate tyConEnv fallbackEnv classEnv inferForalls allowAmbient scope pred its of
              Left err -> Left err
              Right (checked, next) -> drivePreds scope frames (checked : revPreds) morePreds body' next
          SPredicate cls args : morePreds ->
            if eqString cls stackPredicateName
              then
                if null args
                  then drivePreds scope frames (InferSPredicate cls [] : revPreds) morePreds body' its
                  else Left "HasCallStack takes no type arguments"
              else case M.lookup compareString cls classEnv of
                Nothing -> Left ("unknown class: " ++ cls)
                Just clsEntry ->
                  let paramKinds =
                        case clsEntry of
                          FixedClassKind ks -> map K.fromKind ks
                          InferClassKind iks -> iks
                   in if length args /= length paramKinds
                        then
                          Left
                            ( "class argument arity mismatch: "
                                ++ ( cls
                                       ++ ( " expects "
                                              ++ (showInt (length paramKinds) ++ (", got " ++ showInt (length args)))
                                          )
                                   )
                            )
                        else case zip args paramKinds of
                          [] -> drivePreds scope frames (InferSPredicate cls [] : revPreds) morePreds body' its
                          (firstArg, firstExpected) : morePairs ->
                            down
                              QualDisallowed
                              scope
                              (ISTQualPredArg cls [] firstExpected morePairs revPreds morePreds body' : frames)
                              firstArg
                              its
      down qualMode scope frames ty its@(InferTypeState st ambient) =
        seq
          qualMode
          ( case ty of
              STVar name ->
                case M.lookup compareString name scope of
                  Just k -> up qualMode scope frames (ISTVar name) k its
                  Nothing ->
                    if allowAmbient
                      then case M.lookup compareString name ambient of
                        Just k -> up qualMode scope frames (ISTVar name) k its
                        Nothing ->
                          case K.freshKindVar st of
                            (kv, st1) ->
                              let amb1 = M.insert compareString name kv ambient
                               in seq st1 (seq amb1 (up qualMode scope frames (ISTVar name) kv (InferTypeState st1 amb1)))
                      else Left ("unbound annotation type variable: " ++ name)
              SBottom -> up qualMode scope frames ISBottom K.IKStar its
              SBottomKind k -> up qualMode scope frames (ISBottomKind k) (K.fromKind k) its
              SArrow a b -> down QualDisallowed scope (ISTArrowLeft a b : frames) a its
              SCon c args ->
                let startKindResult =
                      case M.lookup compareString c tyConEnv of
                        Just (FixedDataKind _ k) -> Right (K.fromKind k)
                        Just (InferDataKind _ ik) -> Right ik
                        Just (FixedSynKind arity k) ->
                          if length args < arity
                            then
                              Left
                                ( "partially applied type synonym "
                                    ++ (c ++ (": expects " ++ (showInt arity ++ (" arguments, got " ++ showInt (length args)))))
                                )
                            else Right (K.fromKind k)
                        Just (InferSynKind arity ik) ->
                          if length args < arity
                            then
                              Left
                                ( "partially applied type synonym "
                                    ++ (c ++ (": expects " ++ (showInt arity ++ (" arguments, got " ++ showInt (length args)))))
                                )
                            else Right ik
                        Nothing -> Right (K.fromKind (D.constructorKind fallbackEnv c (length args)))
                 in case startKindResult of
                      Left err -> Left err
                      Right startKind ->
                        case args of
                          [] -> up qualMode scope frames (ISCon c []) startKind its
                          firstArg : moreArgs ->
                            down QualDisallowed scope (ISTConArg c [] startKind moreArgs : frames) firstArg its
              STypeApp f a -> down QualDisallowed scope (ISTTypeAppLeft f a : frames) f its
              SForall flag v bound body ->
                case (flag, bound) of
                  (Flexible, SBottom) ->
                    if inferForalls
                      then case K.freshKindVar st of
                        (kv, st1) ->
                          let scope1 = M.insert compareString v kv scope
                           in seq
                                st1
                                ( seq
                                    scope1
                                    ( down
                                        qualMode
                                        scope1
                                        (ISTForallInferred Flexible v kv scope qualMode : frames)
                                        body
                                        (InferTypeState st1 ambient)
                                    )
                                )
                      else
                        let scope1 = M.insert compareString v K.IKStar scope
                         in seq
                              scope1
                              ( down
                                  qualMode
                                  scope1
                                  (ISTForallFixedBody Flexible v ISBottom scope qualMode : frames)
                                  body
                                  its
                              )
                  (Flexible, SBottomKind k) ->
                    let rk = K.fromKind k
                        scope1 = M.insert compareString v rk scope
                     in seq
                          scope1
                          ( down
                              qualMode
                              scope1
                              (ISTForallFixedBody Flexible v (ISBottomKind k) scope qualMode : frames)
                              body
                              its
                          )
                  _ -> down QualDisallowed scope (ISTForallBound flag v body scope qualMode : frames) bound its
              SQualified preds body ->
                case qualMode of
                  QualDisallowed ->
                    -- A local annotation can reach this pre-pass before
                    -- Classes.translateScheme checks its outer context.
                    if any isQuantifiedPredicate preds
                      then Left "class constraints must occur at the outside of a type scheme"
                      else Left "class constraints must be translated before kind checking"
                  QualMethodOnly ->
                    if isManagedOnlyPreds preds
                      then
                        let preds' = map (\_ -> InferSPredicate stackPredicateName []) preds
                         in down QualMethodOnly scope (ISTQualMethodBody preds' body : frames) body its
                      else down QualDisallowed scope (ISTQualAllowedBody preds body : frames) body its
                  QualAllowed ->
                    if hasQualifiedIn body
                      then Left "class constraints must occur at the outside of a type scheme"
                      else down QualDisallowed scope (ISTQualAllowedBody preds body : frames) body its
          )
      up qualMode scope frames val kVal its@(InferTypeState st ambient) =
        case frames of
          [] -> Right (val, kVal, its)
          frame : rest ->
            case frame of
              ISTArrowLeft origA b ->
                case requireStarSType tyConEnv fallbackEnv origA kVal its of
                  Left err -> Left err
                  Right its1 -> down QualDisallowed scope (ISTArrowRight val b : rest) b its1
              ISTArrowRight a' origB ->
                case requireStarSType tyConEnv fallbackEnv origB kVal its of
                  Left err -> Left err
                  Right its1 -> up qualMode scope rest (ISArrow a' val) K.IKStar its1
              ISTConArg c revArgs curKind remaining ->
                case applyConInferKind curKind kVal st of
                  Left err -> Left err
                  Right (resKind, st1) ->
                    let revArgs1 = val : revArgs
                        its1 = InferTypeState st1 ambient
                     in seq
                          st1
                          ( case remaining of
                              [] -> up qualMode scope rest (ISCon c (reverse revArgs1)) resKind its1
                              nextArg : moreArgs ->
                                down QualDisallowed scope (ISTConArg c revArgs1 resKind moreArgs : rest) nextArg its1
                          )
              ISTTypeAppLeft origF a -> down QualDisallowed scope (ISTTypeAppRight val kVal origF : rest) a its
              ISTTypeAppRight f' kf origF ->
                let applyRes =
                      case K.zonkHead (K.kindSubst st) kf of
                        K.IKStar ->
                          if isConcreteStarHead origF
                            then Left "invalid type constructor arity: a type of kind * cannot be applied"
                            else
                              Left
                                ( "kind mismatch: expected "
                                    ++ ( K.prettyInferKind (K.kindSubst st) (K.IKArrow 0 kVal K.IKStar)
                                           ++ ", got * (a type of kind * cannot be applied)"
                                       )
                                )
                        _ -> K.applyInferKind kf kVal st
                 in case applyRes of
                      Left err -> Left err
                      Right (resKind, st1) ->
                        seq st1 (up qualMode scope rest (ISTypeApp f' val) resKind (InferTypeState st1 ambient))
              ISTForallInferred flag v kv oldScope oldQual ->
                up oldQual oldScope rest (ISForallInferred flag v kv val) kVal its
              ISTForallBound flag v body oldScope oldQual ->
                let scope1 = M.insert compareString v kVal oldScope
                 in seq
                      scope1
                      ( down
                          oldQual
                          scope1
                          (ISTForallFixedBody flag v val oldScope oldQual : rest)
                          body
                          its
                      )
              ISTForallFixedBody flag v bound' oldScope oldQual ->
                up oldQual oldScope rest (ISForallFixed flag v bound' val) kVal its
              ISTQualMethodBody preds' origBody ->
                case requireStarSType tyConEnv fallbackEnv origBody kVal its of
                  Left err -> Left err
                  Right its1 -> up QualMethodOnly scope rest (ISQualified preds' val) K.IKStar its1
              ISTQualAllowedBody preds origBody ->
                case requireStarSType tyConEnv fallbackEnv origBody kVal its of
                  Left err -> Left err
                  Right its1 -> drivePreds scope rest [] preds val its1
              ISTQualPredArg cls revArgs expectedKind remainingPairs revPreds morePreds body' ->
                case K.unifyKind expectedKind kVal st of
                  Left err -> Left ("class parameter kind mismatch: " ++ (cls ++ (" (" ++ (err ++ ")"))))
                  Right st1 ->
                    let its1 = InferTypeState st1 ambient
                        revArgs1 = val : revArgs
                     in seq
                          st1
                          ( case remainingPairs of
                              [] ->
                                drivePreds
                                  scope
                                  rest
                                  (InferSPredicate cls (reverse revArgs1) : revPreds)
                                  morePreds
                                  body'
                                  its1
                              (nextArg, nextExpected) : morePairs ->
                                down
                                  QualDisallowed
                                  scope
                                  (ISTQualPredArg cls revArgs1 nextExpected morePairs revPreds morePreds body' : rest)
                                  nextArg
                                  its1
                          )
   in case initQualMode of
        QualMethodOnly ->
          case validateMethodConstraints root of
            Left err -> Left err
            Right () -> down initQualMode initScope [] root initIts
        _ -> down initQualMode initScope [] root initIts

-- A missing-binder set is meaningful only for monotypes. Continue
-- scanning after the set empties so later higher-rank arguments fail.
missingMonotypeBinders :: Set String -> [SType] -> Maybe (Set String)
missingMonotypeBinders required arguments =
  let walk missing pending = case pending of
        [] -> Just missing
        [] : rest -> walk missing rest
        (ty : more) : rest -> case ty of
          SForall _ _ _ _ -> Nothing
          SQualified _ _ -> Nothing
          STVar v ->
            let next = Set.delete compareString v missing
             in seq next (walk next (more : rest))
          SCon _ args -> walk missing (args : more : rest)
          STypeApp f x -> walk missing ([f, x] : more : rest)
          SArrow a b -> walk missing ([a, b] : more : rest)
          _ -> walk missing (more : rest)
   in walk required [arguments]

isQuantifiedPredicate :: SPredicate -> Bool
isQuantifiedPredicate pred = case pred of
  SPredicate _ _ -> False
  SQuantifiedPredicate _ _ _ _ -> True

maxQuantifiedKindNodes :: Int
maxQuantifiedKindNodes = 512

-- Check the monotype boundary before re-entering inferSType. In particular
-- no argument can re-enter the qualified predicate driver.
validateQuantifiedHead :: [(String, Maybe Kind)] -> [SPredicate] -> String -> [SType] -> Either String ()
validateQuantifiedHead vars ctx name args = do
  ensure (not (null vars)) "quantified constraint requires at least one type variable"
  checkQuantifiedWidth vars ctx
  let names = map fst vars
      required = Set.fromList compareString names
  ensure (Set.size required == length names) "duplicate quantified constraint variable"
  checkQuantifiedClass name
  case missingMonotypeBinders required args of
    Nothing -> Left "higher-rank type inside quantified constraint argument is not supported"
    Just missing ->
      let absent = filter (\v -> Set.member compareString v missing) names
       in ensure
            (null absent)
            ("quantified constraint variables must occur free in head: " ++ intercalate ", " absent)

checkQuantifiedClass :: String -> Either String ()
checkQuantifiedClass name =
  ensure
    (not (eqString name stackPredicateName || eqString name "HasCallStack"))
    "HasCallStack is not permitted in a quantified constraint"

bindQuantifiedKinds ::
  [(String, Maybe Kind)] ->
  Map String K.InferKind ->
  K.KindState ->
  ([(String, K.InferKind)], Map String K.InferKind, K.KindState)
bindQuantifiedKinds vars scope st =
  let go rev env current remaining = case remaining of
        [] -> (reverse rev, env, current)
        (name, annotation) : more ->
          let allocated = case annotation of
                Nothing -> K.freshKindVar current
                Just kind -> (K.fromKind kind, current)
           in case allocated of
                (ik, next) ->
                  let local = M.insert compareString name ik env
                   in seq ik (seq local (seq next (go ((name, ik) : rev) local next more)))
   in go [] scope st vars

quantifiedKindError :: String -> String
quantifiedKindError err =
  let starts prefix =
        let n = stringLength prefix
         in n <= stringLength err && eqString (stringSlice err 0 n) prefix
   in if starts "kind mismatch: infinite kind"
        then "infinite kind in quantified constraint"
        else
          if starts "kind mismatch" || starts "class parameter kind mismatch" || starts "invalid type constructor arity"
            then "kind mismatch in quantified constraint"
            else err

inferSPredicate ::
  Map String TyConKind ->
  DataEnv ->
  Map String ClassKind ->
  Bool ->
  Bool ->
  Map String K.InferKind ->
  SPredicate ->
  InferTypeState ->
  Either String (InferSPredicate, InferTypeState)
inferSPredicate tyConEnv fallbackEnv classEnv inferForalls allowAmbient scope pred its =
  case pred of
    SPredicate cls args ->
      inferAtomicPredicate tyConEnv fallbackEnv classEnv inferForalls allowAmbient scope cls args its
    SQuantifiedPredicate vars ctx cls args -> do
      validateQuantifiedHead vars ctx cls args
      case its of
        InferTypeState st ambient ->
          case bindQuantifiedKinds vars scope st of
            (bindings, local, next) -> do
              let checkAtom current name arguments =
                    case inferAtomicPredicate tyConEnv fallbackEnv classEnv False allowAmbient local name arguments current of
                      Left err -> Left (quantifiedKindError err)
                      Right (_, state) -> Right state
                  premise current item = case item of
                    SQuantifiedPredicate _ _ _ _ -> Left "nested quantified constraints are not supported"
                    SPredicate name arguments -> do
                      checkQuantifiedClass name
                      ensure
                        (isJust (missingMonotypeBinders Set.empty arguments))
                        "higher-rank type inside quantified constraint argument is not supported"
                      checkAtom current name arguments
              afterCtx <- foldEither premise (InferTypeState next ambient) ctx
              final <- checkAtom afterCtx cls args
              Right (InferSQuantifiedPredicate bindings ctx cls args, final)

inferAtomicPredicate ::
  Map String TyConKind ->
  DataEnv ->
  Map String ClassKind ->
  Bool ->
  Bool ->
  Map String K.InferKind ->
  String ->
  [SType] ->
  InferTypeState ->
  Either String (InferSPredicate, InferTypeState)
inferAtomicPredicate tyConEnv fallbackEnv classEnv inferForalls allowAmbient scope cls args its =
  if eqString cls stackPredicateName
    then
      if null args
        then Right (InferSPredicate cls [], its)
        else Left "HasCallStack takes no type arguments"
    else case M.lookup compareString cls classEnv of
      Nothing -> Left ("unknown class: " ++ cls)
      Just clsEntry ->
        let paramKinds =
              case clsEntry of
                FixedClassKind ks -> map K.fromKind ks
                InferClassKind iks -> iks
         in if length args /= length paramKinds
              then
                Left
                  ( "class argument arity mismatch: "
                      ++ ( cls
                             ++ ( " expects "
                                    ++ (showInt (length paramKinds) ++ (", got " ++ showInt (length args)))
                                )
                         )
                  )
              else
                let step (revArgs, curIts) (arg, expectedKind) =
                      case inferSType tyConEnv fallbackEnv classEnv inferForalls QualDisallowed allowAmbient scope arg curIts of
                        Left err -> Left err
                        Right (arg', actualKind, InferTypeState st1 amb1) ->
                          case K.unifyKind expectedKind actualKind st1 of
                            Left err ->
                              Left ("class parameter kind mismatch: " ++ (cls ++ (" (" ++ (err ++ ")"))))
                            Right st2 -> seq st2 (Right (arg' : revArgs, InferTypeState st2 amb1))
                 in case foldEither step ([], its) (zip args paramKinds) of
                      Left err -> Left err
                      Right (revArgs, itsEnd) -> Right (InferSPredicate cls (reverse revArgs), itsEnd)

data ZonkSTypeFrame
  = ZSTArrowLeft InferSType
  | ZSTArrowRight SType
  | ZSTConArg String [SType] [InferSType]
  | ZSTTypeAppLeft InferSType
  | ZSTTypeAppRight SType
  | ZSTForallInferred Flag String SType
  | ZSTForallFixedBound Flag String InferSType
  | ZSTForallFixedBody Flag String SType
  | ZSTQualPredArg String [SType] [InferSType] [SPredicate] [InferSPredicate] InferSType
  | ZSTQualBody [SPredicate]

zonkInferSTypeChecked :: IntMap K.InferKind -> InferSType -> Either String SType
zonkInferSTypeChecked subst root =
  let driveQualPreds frames revPreds remainingPreds body =
        case remainingPreds of
          [] -> down (ZSTQualBody (reverse revPreds) : frames) body
          pred@(InferSQuantifiedPredicate _ _ _ _) : morePreds ->
            case zonkInferSPredicateChecked subst pred of
              Left err -> Left err
              Right checked -> driveQualPreds frames (checked : revPreds) morePreds body
          InferSPredicate cls args : morePreds ->
            case args of
              [] -> driveQualPreds frames (SPredicate cls [] : revPreds) morePreds body
              firstArg : moreArgs ->
                down (ZSTQualPredArg cls [] moreArgs revPreds morePreds body : frames) firstArg
      down frames ty =
        case ty of
          ISTVar name -> up frames (STVar name)
          ISBottom -> up frames SBottom
          ISBottomKind k -> up frames (SBottomKind k)
          ISArrow a b -> down (ZSTArrowLeft b : frames) a
          ISCon c args ->
            case args of
              [] -> up frames (SCon c [])
              firstArg : moreArgs -> down (ZSTConArg c [] moreArgs : frames) firstArg
          ISTypeApp f a -> down (ZSTTypeAppLeft a : frames) f
          ISForallInferred flag v ik body ->
            case K.defaultKindChecked subst ik of
              Left err -> Left err
              Right k ->
                let bound = if K.eqKind k Star then SBottom else SBottomKind k
                 in seq bound (down (ZSTForallInferred flag v bound : frames) body)
          ISForallFixed flag v bound body ->
            down (ZSTForallFixedBound flag v body : frames) bound
          ISQualified preds body -> driveQualPreds frames [] preds body
      up frames val =
        case frames of
          [] -> Right val
          frame : rest ->
            case frame of
              ZSTArrowLeft b -> down (ZSTArrowRight val : rest) b
              ZSTArrowRight a' -> up rest (SArrow a' val)
              ZSTConArg c revArgs remaining ->
                let revArgs1 = val : revArgs
                 in case remaining of
                      [] -> up rest (SCon c (reverse revArgs1))
                      nextArg : moreArgs -> down (ZSTConArg c revArgs1 moreArgs : rest) nextArg
              ZSTTypeAppLeft a -> down (ZSTTypeAppRight val : rest) a
              ZSTTypeAppRight f' -> up rest (STypeApp f' val)
              ZSTForallInferred flag v bound -> up rest (SForall flag v bound val)
              ZSTForallFixedBound flag v body -> down (ZSTForallFixedBody flag v val : rest) body
              ZSTForallFixedBody flag v bound' -> up rest (SForall flag v bound' val)
              ZSTQualPredArg cls revArgs moreArgs revPreds morePreds body ->
                let revArgs1 = val : revArgs
                 in case moreArgs of
                      [] -> driveQualPreds rest (SPredicate cls (reverse revArgs1) : revPreds) morePreds body
                      nextArg : restArgs ->
                        down (ZSTQualPredArg cls revArgs1 restArgs revPreds morePreds body : rest) nextArg
              ZSTQualBody preds' -> up rest (SQualified preds' val)
   in down [] root

zonkInferSPredicateChecked :: IntMap K.InferKind -> InferSPredicate -> Either String SPredicate
zonkInferSPredicateChecked subst pred = case pred of
  InferSPredicate cls args ->
    mapEither (SPredicate cls) (traverseEither (zonkInferSTypeChecked subst) args)
  InferSQuantifiedPredicate vars ctx cls args -> do
    let solve (name, ik) =
          if K.inferredKindSizeWithin maxQuantifiedKindNodes subst ik
            then
              let kind = K.defaultKind subst ik
               in seq kind (Right (name, Just kind))
            else Left "quantified constraint kind exceeds size limit"
    solved <- traverseEither solve vars
    Right (SQuantifiedPredicate solved ctx cls args)

data PendingData
  = PendingData
      !Int
      Bool
      String
      [(String, K.InferKind)]
      K.InferKind
      [(String, [InferField])]

data PendingSyn
  = PendingSyn
      !Int
      String
      [(String, K.InferKind)]
      K.InferKind
      K.InferKind
      InferSType

data PendingClass
  = PendingClass
      !Int
      String
      [(String, K.InferKind)]
      K.InferKind
      [InferSPredicate]
      [(String, InferSType)]

isPlainDataDecl :: DataDecl -> Bool
isPlainDataDecl decl =
  case decl of
    DataDecl _ _ _ -> True
    DataDeclK _ _ _ -> False

-- Recover fixed kinds of checked type synonyms in dependency order, allowing
-- checked synonyms to refer to earlier/sibling checked synonyms and
-- propagating any kind/cycle error cleanly instead of falling back to `Star`.
resolveCheckedSynonyms ::
  Map String TyConKind ->
  DataEnv ->
  [TypeSynonymDecl] ->
  Either String (Map String TyConKind)
resolveCheckedSynonyms baseTyEnv fallbackEnv checkedSyns =
  if null checkedSyns
    then Right baseTyEnv
    else
      let count = length checkedSyns
          indexed = zipIndices 0 (\i s -> (i, s)) checkedSyns
          synTable = IM.fromList indexed
          synByName =
            M.fromList
              compareString
              (map (\(i, TypeSynonymDecl name _ _) -> (name, i)) indexed)
          edgesFor (i, TypeSynonymDecl _ _ rhs) =
            case collectSTypeRefs rhs of
              (tyRefs, _) ->
                (i, IS.toList (IS.fromList (mapMaybe (\n -> M.lookup compareString n synByName) tyRefs)))
          adj = IM.fromList (map edgesFor indexed)
          components = sccComponents count adj
          step tyEnv comp =
            case comp of
              [nid] ->
                let s@(TypeSynonymDecl name params rhs) = IM.get nid synTable
                    deps = IM.findWithDefault [] nid adj
                 in if elem (==) nid deps
                      then Left ("cyclic type synonym: " ++ name)
                      else
                        let scope = M.fromList compareString (map (\(p, k) -> (p, K.fromKind k)) params)
                         in case inferSType tyEnv fallbackEnv M.empty False QualDisallowed False scope rhs (InferTypeState K.emptyKindState M.empty) of
                              Left err -> Left err
                              Right (_, kRhs, InferTypeState st1 _) ->
                                case K.defaultKindChecked (K.kindSubst st1) kRhs of
                                  Left err -> Left err
                                  Right resK ->
                                    let fullKind = K.arrowsKind (map snd params) resK
                                        entry = FixedSynKind (length params) fullKind
                                        tyEnv1 =
                                          if M.member compareString name primitiveTyConKinds
                                            then tyEnv
                                            else M.insert compareString name entry tyEnv
                                     in seq s (seq resK (seq fullKind (seq entry (seq tyEnv1 (Right tyEnv1)))))
              nid : _ ->
                let TypeSynonymDecl name _ _ = IM.get nid synTable
                 in Left ("cyclic type synonym: " ++ name)
              [] -> Right tyEnv
       in foldM step baseTyEnv components

-- Infer kinds across a declaration group of datatypes, type synonyms, and classes.
-- Checked declarations contribute fixed rigid kinds; owned declarations are
-- partitioned into SCCs in reverse topological order and solved one SCC at a
-- time, defaulting unconstrained residual kind variables to `Star` at each SCC
-- boundary.
inferDeclarationGroup ::
  [DataDecl] ->
  [TypeSynonymDecl] ->
  [SClassDecl] ->
  [DataDecl] ->
  [TypeSynonymDecl] ->
  [SClassDecl] ->
  Either String ([DataDecl], [TypeSynonymDecl], [SClassDecl])
inferDeclarationGroup = inferDeclarationGroupWith (\_ _ _ -> Right ())

inferDeclarationGroupWith ::
  (SClassDecl -> (String, SType) -> String -> Either String ()) ->
  [DataDecl] ->
  [TypeSynonymDecl] ->
  [SClassDecl] ->
  [DataDecl] ->
  [TypeSynonymDecl] ->
  [SClassDecl] ->
  Either String ([DataDecl], [TypeSynonymDecl], [SClassDecl])
inferDeclarationGroupWith onMethodError checkedData checkedSyns checkedClasses ownData ownSyns ownClasses =
  if null ownData && null ownSyns && null ownClasses
    then Right ([], [], [])
    else
      let nData = length ownData
          nSyn = length ownSyns
          nClass = length ownClasses
          total = nData + nSyn + nClass
          dataNodes = zipIndices 0 (\i d -> (i, DeclData i d)) ownData
          synNodes = zipIndices 0 (\i s -> (nData + i, DeclSyn i s)) ownSyns
          classNodes = zipIndices 0 (\i c -> (nData + nSyn + i, DeclClass i c)) ownClasses
          nodeTable = IM.fromList (append dataNodes (append synNodes classNodes))
          ownTyNodeByName =
            M.union
              compareString
              (M.fromList compareString (map (\(nid, node) -> case node of DeclData _ d -> (D.datatypeName d, nid); _ -> ("", nid)) dataNodes))
              (M.fromList compareString (map (\(nid, node) -> case node of DeclSyn _ (TypeSynonymDecl name _ _) -> (name, nid); _ -> ("", nid)) synNodes))
          ownClassNodeByName =
            M.fromList
              compareString
              (map (\(nid, node) -> case node of DeclClass _ (SClassDecl name _ _ _) -> (name, nid); _ -> ("", nid)) classNodes)
          addTyEdges names =
            mapMaybe (\n -> M.lookup compareString n ownTyNodeByName) names
          addClsEdges names =
            mapMaybe (\n -> M.lookup compareString n ownClassNodeByName) names
          nodeEdges (_, node) =
            case node of
              DeclData _ d ->
                addTyEdges (concatMap (\c -> concatMap collectFieldTypeNames (D.constructorFields c)) (D.datatypeConstructors d))
              DeclSyn _ (TypeSynonymDecl _ _ rhs) ->
                case collectSTypeRefs rhs of
                  (tyRefs, _) -> addTyEdges tyRefs
              DeclClass _ (SClassDecl _ _ supers methods) ->
                case collectPredicateRefs supers of
                  (supTys, supCls) ->
                    let addMethod (ta, ca) (_, ty) =
                          case collectSTypeRefs ty of
                            (ta1, ca1) -> (append ta1 ta, append ca1 ca)
                     in case foldlStrict addMethod (supTys, supCls) methods of
                          (allTys, allCls) -> append (addTyEdges allTys) (addClsEdges allCls)
          adj =
            IM.fromList
              ( map
                  (\entry -> (fst entry, IS.toList (IS.fromList (nodeEdges entry))))
                  (append dataNodes (append synNodes classNodes))
              )
          components = sccComponents total adj
          fallbackEnv = D.withKinds (map (\d -> (D.datatypeName d, dataDeclFullKind d)) checkedData)
          checkedDataKinds =
            foldlStrict
              (\acc d -> M.insert compareString (D.datatypeName d) (FixedDataKind (length (D.datatypeParameters d)) (dataDeclFullKind d)) acc)
              M.empty
              checkedData
          baseTyConEnv0 = M.union compareString primitiveTyConKinds checkedDataKinds
          baseClassEnv =
            M.fromList
              compareString
              (map (\(SClassDecl name params _ _) -> (name, FixedClassKind (map snd params))) checkedClasses)
          solveComponent (tyEnv, clsEnv, outData, outSyns, outClasses) comp =
            let nodes = mapMaybe (\nid -> IM.lookup nid nodeTable) comp
                allocDecl (st, tyAcc, clsAcc, dAllocs, sAllocs, cAllocs) node =
                  case node of
                    DeclData idx d ->
                      case allocParamKinds (D.datatypeBinders d) st of
                        (pKinds, st1) ->
                          case K.mkArrows (map snd pKinds) K.IKStar st1 of
                            (fullKind, st2) ->
                              let dName = D.datatypeName d
                                  tyAcc1 =
                                    if M.member compareString dName primitiveTyConKinds
                                      then tyAcc
                                      else M.insert compareString dName (InferDataKind (length pKinds) fullKind) tyAcc
                               in seq st2 (seq tyAcc1 (st2, tyAcc1, clsAcc, (idx, d, pKinds, fullKind) : dAllocs, sAllocs, cAllocs))
                    DeclSyn idx s@(TypeSynonymDecl name params _) ->
                      case allocParamKinds params st of
                        (pKinds, st1) ->
                          case K.freshKindVar st1 of
                            (resKind, st2) ->
                              case K.mkArrows (map snd pKinds) resKind st2 of
                                (fullKind, st3) ->
                                  let tyAcc1 =
                                        if M.member compareString name primitiveTyConKinds
                                          then tyAcc
                                          else M.insert compareString name (InferSynKind (length pKinds) fullKind) tyAcc
                                   in seq st3 (seq tyAcc1 (st3, tyAcc1, clsAcc, dAllocs, (idx, s, pKinds, resKind, fullKind) : sAllocs, cAllocs))
                    DeclClass idx c@(SClassDecl name params _ _) ->
                      case allocParamKinds params st of
                        (pKinds, st1) ->
                          case K.mkArrows (map snd pKinds) K.IKStar st1 of
                            (clsFullKind, st2) ->
                              let clsAcc1 = M.insert compareString name (InferClassKind (map snd pKinds)) clsAcc
                               in seq st2 (seq clsAcc1 (st2, tyAcc, clsAcc1, dAllocs, sAllocs, (idx, c, pKinds, clsFullKind) : cAllocs))
             in case foldlStrict allocDecl (K.emptyKindState, tyEnv, clsEnv, [], [], []) nodes of
                  (st0, sccTyEnv, sccClsEnv, revDataAllocs, revSynAllocs, revClassAllocs) ->
                    let dataAllocs = reverse revDataAllocs
                        synAllocs = reverse revSynAllocs
                        classAllocs = reverse revClassAllocs
                        constrainData (st, pending) (idx, d, pKinds, fullInferKind) =
                          let scope = M.fromList compareString pKinds
                              checkCtor (curSt, revCtors) (ConstructorDecl cname fields) =
                                let checkField (fSt, revFields) field =
                                      case inferDataField sccTyEnv scope field fSt of
                                        Left err -> Left err
                                        Right (field', kField, fSt1) ->
                                          case K.unifyKind K.IKStar kField fSt1 of
                                            Left err ->
                                              Left
                                                ( "kind mismatch: constructor field must have kind * ("
                                                    ++ (err ++ ")")
                                                )
                                            Right fSt2 -> seq fSt2 (Right (fSt2, field' : revFields))
                                 in case foldM checkField (curSt, []) fields of
                                      Left err -> Left err
                                      Right (nextSt, revFields) ->
                                        Right (nextSt, (cname, reverse revFields) : revCtors)
                           in case foldM checkCtor (st, []) (D.datatypeConstructors d) of
                                Left err -> Left err
                                Right (st1, revCtors) ->
                                  Right
                                    ( st1,
                                      PendingData idx (isPlainDataDecl d) (D.datatypeName d) pKinds fullInferKind (reverse revCtors) : pending
                                    )
                        constrainSyn (st, pending) (idx, TypeSynonymDecl name _ rhs, pKinds, resKind, fullInferKind) =
                          let scope = M.fromList compareString pKinds
                           in case inferSType sccTyEnv fallbackEnv sccClsEnv True QualDisallowed False scope rhs (InferTypeState st M.empty) of
                                Left err -> Left err
                                Right (rhs', kRhs, InferTypeState st1 _) ->
                                  case K.unifyKind resKind kRhs st1 of
                                    Left err -> Left err
                                    Right st2 ->
                                      seq st2 (Right (st2, PendingSyn idx name pKinds resKind fullInferKind rhs' : pending))
                        constrainClass (st, pending) (idx, c@(SClassDecl name _ supers methods), pKinds, clsFullKind) =
                          let classScope = M.fromList compareString pKinds
                              classParamNames = map fst pKinds
                              failMethod method err =
                                case onMethodError c method err of
                                  Left override -> Left override
                                  Right () -> Left err
                              checkSuper (curSt, revSupers) pred =
                                case inferSPredicate sccTyEnv fallbackEnv sccClsEnv True False classScope pred (InferTypeState curSt M.empty) of
                                  Left err -> Left err
                                  Right (pred', InferTypeState nextSt _) -> Right (nextSt, pred' : revSupers)
                              checkMethod (curSt, revMethods) method@(mname, mty) =
                                let freeExtra = withoutNames (freeSTypeNamesInOrder mty) classParamNames
                                 in case allocFreshNames freeExtra curSt of
                                      (extraKinds, curSt1) ->
                                        let mScope = M.union compareString (M.fromList compareString extraKinds) classScope
                                         in case inferSType sccTyEnv fallbackEnv sccClsEnv True QualMethodOnly False mScope mty (InferTypeState curSt1 M.empty) of
                                              Left err -> failMethod method err
                                              Right (mty', kMeth, its1) ->
                                                case requireStarSType sccTyEnv fallbackEnv mty kMeth its1 of
                                                  Left err -> failMethod method err
                                                  Right (InferTypeState curSt2 _) ->
                                                    Right (curSt2, (mname, mty') : revMethods)
                           in case foldM checkSuper (st, []) supers of
                                Left err -> Left err
                                Right (st1, revSupers) ->
                                  case foldM checkMethod (st1, []) methods of
                                    Left err -> Left err
                                    Right (st2, revMethods) ->
                                      Right
                                        ( st2,
                                          PendingClass idx name pKinds clsFullKind (reverse revSupers) (reverse revMethods) : pending
                                        )
                     in case foldM constrainData (st0, []) dataAllocs of
                          Left err -> Left err
                          Right (st1, revPendingData) ->
                            case foldM constrainSyn (st1, []) synAllocs of
                              Left err -> Left err
                              Right (st2, revPendingSyns) ->
                                case foldM constrainClass (st2, []) classAllocs of
                                  Left err -> Left err
                                  Right (st3, revPendingClasses) ->
                                    let subst = K.kindSubst st3
                                        defaultParam (p, ik) =
                                          case K.defaultKindChecked subst ik of
                                            Left err -> Left err
                                            Right k -> seq k (Right (p, k))
                                        finishData (tyAcc, dAcc) (PendingData idx wasPlain name pKinds fullInferKind ctors) =
                                          do
                                            fullKind <- K.defaultKindChecked subst fullInferKind
                                            finalParams <- traverseEither defaultParam pKinds
                                            finalCtors <-
                                              traverseEither
                                                (\(cn, fs) -> mapEither (ConstructorDecl cn) (traverseEither (zonkInferFieldChecked subst) fs))
                                                ctors
                                            let decl =
                                                  if wasPlain && all (\(_, k) -> K.eqKind k Star) finalParams
                                                    then DataDecl name (map fst finalParams) finalCtors
                                                    else DataDeclK name finalParams finalCtors
                                                entry = FixedDataKind (length finalParams) fullKind
                                                tyAcc1 =
                                                  if M.member compareString name primitiveTyConKinds
                                                    then tyAcc
                                                    else M.insert compareString name entry tyAcc
                                                dAcc1 = IM.insert idx decl dAcc
                                             in seq fullKind (seq entry (seq tyAcc1 (seq dAcc1 (Right (tyAcc1, dAcc1)))))
                                        finishSyn (tyAcc, sAcc) (PendingSyn idx name pKinds resKind fullInferKind rhs') =
                                          do
                                            fullKind <- K.defaultKindChecked subst fullInferKind
                                            finalParams <- traverseEither defaultParam pKinds
                                            finalRes <- K.defaultKindChecked subst resKind
                                            finalRhs <- zonkInferSTypeChecked subst rhs'
                                            let synDecl = TypeSynonymDecl name finalParams finalRhs
                                                entry = FixedSynKind (length finalParams) fullKind
                                                tyAcc1 =
                                                  if M.member compareString name primitiveTyConKinds
                                                    then tyAcc
                                                    else M.insert compareString name entry tyAcc
                                                sAcc1 = IM.insert idx synDecl sAcc
                                             in seq finalRes (seq fullKind (seq entry (seq tyAcc1 (seq sAcc1 (Right (tyAcc1, sAcc1))))))
                                        finishClass (clsAcc, cAcc) (PendingClass idx name pKinds clsFullKind supers' methods') =
                                          do
                                            _ <- K.defaultKindChecked subst clsFullKind
                                            finalParams <- traverseEither defaultParam pKinds
                                            finalSupers <- traverseEither (zonkInferSPredicateChecked subst) supers'
                                            finalMethods <-
                                              traverseEither
                                                (\(mname, mty') -> mapEither (\t -> (mname, t)) (zonkInferSTypeChecked subst mty'))
                                                methods'
                                            let clsDecl = SClassDecl name finalParams finalSupers finalMethods
                                                clsAcc1 = M.insert compareString name (FixedClassKind (map snd finalParams)) clsAcc
                                                cAcc1 = IM.insert idx clsDecl cAcc
                                             in seq clsAcc1 (seq cAcc1 (Right (clsAcc1, cAcc1)))
                                     in case foldM finishData (tyEnv, outData) (reverse revPendingData) of
                                          Left err -> Left err
                                          Right (tyEnv1, outData1) ->
                                            case foldM finishSyn (tyEnv1, outSyns) (reverse revPendingSyns) of
                                              Left err -> Left err
                                              Right (tyEnv2, outSyns1) ->
                                                case foldM finishClass (clsEnv, outClasses) (reverse revPendingClasses) of
                                                  Left err -> Left err
                                                  Right (clsEnv1, outClasses1) ->
                                                    Right (tyEnv2, clsEnv1, outData1, outSyns1, outClasses1)
       in case resolveCheckedSynonyms baseTyConEnv0 fallbackEnv checkedSyns of
            Left err -> Left err
            Right baseTyConEnv -> do
              -- Validate method constraint prefixes and bodies before SCC edges inspect their types.
              mapM_ (\(SClassDecl _ _ _ methods) -> mapM_ (\(_, ty) -> validateMethodConstraints ty) methods) ownClasses
              case foldM solveComponent (baseTyConEnv, baseClassEnv, IM.empty, IM.empty, IM.empty) components of
                Left err -> Left err
                Right (_, _, outData, outSyns, outClasses) ->
                  Right (collectIndexed outData nData, collectIndexed outSyns nSyn, collectIndexed outClasses nClass)

inferHeaderKinds ::
  [DataDecl] ->
  [SClassDecl] ->
  [DataDecl] ->
  [SClassDecl] ->
  Either String ([DataDecl], [SClassDecl])
inferHeaderKinds = inferHeaderKindsWith (\_ _ _ -> Right ())

inferHeaderKindsWith ::
  (SClassDecl -> (String, SType) -> String -> Either String ()) ->
  [DataDecl] ->
  [SClassDecl] ->
  [DataDecl] ->
  [SClassDecl] ->
  Either String ([DataDecl], [SClassDecl])
inferHeaderKindsWith onMethodError checkedData checkedClasses ownData ownClasses =
  case inferDeclarationGroupWith onMethodError checkedData [] checkedClasses ownData [] ownClasses of
    Left err -> Left err
    Right (ds, _, cs) -> Right (ds, cs)

inferDataDeclarations :: [DataDecl] -> [DataDecl] -> Either String [DataDecl]
inferDataDeclarations checkedData ownData =
  case inferDeclarationGroup checkedData [] [] ownData [] [] of
    Left err -> Left err
    Right (ds, _, _) -> Right ds

inferTypeSynonyms ::
  [DataDecl] ->
  [TypeSynonymDecl] ->
  [TypeSynonymDecl] ->
  Either String [TypeSynonymDecl]
inferTypeSynonyms checkedData checkedSyns ownSyns =
  case inferDeclarationGroup checkedData checkedSyns [] [] ownSyns [] of
    Left err -> Left err
    Right (_, syns, _) -> Right syns

-- Phase 1 of instance kind inference: constrain head predicate kinds first so
-- head kind errors retain original precedence over head-shape / context errors.
inferInstanceHeadKinds ::
  DataEnv ->
  Map String [Kind] ->
  [(String, Kind)] ->
  String ->
  [SType] ->
  Either String ([(String, K.InferKind)], K.KindState)
inferInstanceHeadKinds ds classParamKinds explicit cls arguments =
  let tyConEnv = dataEnvTyConKinds ds
      classEnv = M.map FixedClassKind classParamKinds
      free = Set.toList (Set.fromList compareString (concatMap freeSTypeNamesInOrder arguments))
      implicitNames = withoutNames free (map fst explicit)
   in case allocParamKinds explicit K.emptyKindState of
        (explicitKinds, st1) ->
          case allocFreshNames implicitNames st1 of
            (implicitKinds, st2) ->
              let allVarKinds = append explicitKinds implicitKinds
                  scope = M.fromList compareString allVarKinds
               in case inferSPredicate tyConEnv ds classEnv False False scope (SPredicate cls arguments) (InferTypeState st2 M.empty) of
                    Left err -> Left err
                    Right (_, InferTypeState stHead _) -> Right (allVarKinds, stHead)

-- Phase 2 of instance kind inference: constrain context predicates and default
-- unconstrained residual kind variables to `Star`.
finishInstanceKinds ::
  DataEnv ->
  Map String [Kind] ->
  [(String, K.InferKind)] ->
  K.KindState ->
  [SPredicate] ->
  Either String [(String, Kind)]
finishInstanceKinds ds classParamKinds allVarKinds stHead context =
  let tyConEnv = dataEnvTyConKinds ds
      classEnv = M.map FixedClassKind classParamKinds
      scope = M.fromList compareString allVarKinds
      checkCtx curIts pred = case pred of
        SQuantifiedPredicate _ _ _ _ -> Left "quantified constraints are not permitted in an instance context"
        SPredicate _ _ ->
          case inferSPredicate tyConEnv ds classEnv False False scope pred curIts of
            Left err -> Left err
            Right (_, nextIts) -> Right nextIts
   in case foldM checkCtx (InferTypeState stHead M.empty) context of
        Left err -> Left err
        Right (InferTypeState stEnd _) ->
          let subst = K.kindSubst stEnd
           in traverseEither
                ( \(v, ik) ->
                    case K.defaultKindChecked subst ik of
                      Left err -> Left err
                      Right k -> seq k (Right (v, k))
                )
                allVarKinds

inferInstanceKinds ::
  DataEnv ->
  Map String [Kind] ->
  [(String, Kind)] ->
  [SPredicate] ->
  String ->
  [SType] ->
  Either String [(String, Kind)]
inferInstanceKinds ds classParamKinds explicit context cls arguments =
  case inferInstanceHeadKinds ds classParamKinds explicit cls arguments of
    Left err -> Left err
    Right (allVarKinds, stHead) ->
      finishInstanceKinds ds classParamKinds allVarKinds stHead context

-- Infer kinds of implicit (unquantified) method type variables on a class whose
-- parameter kinds are already known. Recorded `SForall` binders stay rigid
-- (`inferForalls = False`) so checked headers cannot be widened on reload.
-- When every implicit variable resolves to `Star`, binders stay alphabetically
-- sorted to preserve byte-identical legacy dictionary layouts; when any
-- implicit variable is higher-kinded, first-occurrence order is used so
-- constructor/selector quantification matches graph DFS order.
inferMethodImplicitKinds ::
  DataEnv ->
  Map String [Kind] ->
  SClassDecl ->
  Either String SClassDecl
inferMethodImplicitKinds ds classParamKinds (SClassDecl name params supers methods) =
  let tyConEnv = dataEnvTyConKinds ds
      classEnv = M.map FixedClassKind classParamKinds
      classScope = M.fromList compareString (map (\(p, k) -> (p, K.fromKind k)) params)
      classParamNames = map fst params
      inferMethod (mname, mty) = do
        -- Rigid headers bypass the source SCC pass. Validate before free names.
        validateMethodConstraints mty
        inferCheckedMethod mname mty
      inferCheckedMethod mname mty =
        let freeExtra = withoutNames (freeSTypeNamesInOrder mty) classParamNames
         in case allocFreshNames freeExtra K.emptyKindState of
              (extraKinds, st0) ->
                let mScope = M.union compareString (M.fromList compareString extraKinds) classScope
                 in case inferSType tyConEnv ds classEnv False QualMethodOnly False mScope mty (InferTypeState st0 M.empty) of
                      Left err -> Left err
                      Right (mty', kMeth, its1) ->
                        case requireStarSType tyConEnv ds mty kMeth its1 of
                          Left err -> Left err
                          Right (InferTypeState stEnd _) ->
                            let subst = K.kindSubst stEnd
                             in do
                                  baseTy <- zonkInferSTypeChecked subst mty'
                                  finalExtras <-
                                    traverseEither
                                      ( \(v, ik) ->
                                          case K.defaultKindChecked subst ik of
                                            Left err -> Left err
                                            Right k -> seq k (Right (v, k))
                                      )
                                      extraKinds
                                  let orderedExtras =
                                        if all (\(_, k) -> K.eqKind k Star) finalExtras
                                          then M.toList (M.fromList compareString finalExtras)
                                          else finalExtras
                                      quantified =
                                        foldlStrict
                                          ( \rest (v, k) ->
                                              let bound = if K.eqKind k Star then SBottom else SBottomKind k
                                               in seq bound (SForall Flexible v bound rest)
                                          )
                                          baseTy
                                          (reverse orderedExtras)
                                   in Right (mname, quantified)
   in case traverseEither inferMethod methods of
        Left err -> Left err
        Right methods' -> Right (SClassDecl name params supers methods')

hasFlexibleBottomQuantifier :: SType -> Bool
hasFlexibleBottomQuantifier root =
  let go work = case work of
        [] -> False
        VisitTypes [] : rest -> go rest
        VisitPredicates [] : rest -> go rest
        VisitTypes (ty : more) : rest ->
          let next = VisitTypes more : rest
           in case ty of
                SForall Flexible _ SBottom _ -> True
                SForall _ _ bound body -> go (VisitTypes [bound, body] : next)
                SArrow a b -> go (VisitTypes [a, b] : next)
                SCon _ args -> go (VisitTypes args : next)
                STypeApp a b -> go (VisitTypes [a, b] : next)
                SQualified preds body -> go (VisitPredicates preds : VisitTypes [body] : next)
                _ -> go next
        VisitPredicates (pred : more) : rest ->
          let next = VisitPredicates more : rest
           in case pred of
                SPredicate _ args -> go (VisitTypes args : next)
                SQuantifiedPredicate vars ctx _ args ->
                  if any (\(_, kind) -> not (isJust kind)) vars
                    then True
                    else go (VisitPredicates ctx : VisitTypes args : next)
   in go [VisitTypes [root]]

-- Infer kinds of unannotated flexible `SBottom` quantifiers in a type scheme
-- (top-level/local declaration signature or closed qualified scheme).
inferSchemeKinds ::
  DataEnv ->
  Map String [Kind] ->
  Map String Kind ->
  Bool ->
  SType ->
  Either String SType
inferSchemeKinds ds classParamKinds outerScope requireClosed ty =
  if not requireClosed && not (hasFlexibleBottomQuantifier ty) && not (hasQualifiedIn ty)
    then Right ty
    else
      let tyConEnv = dataEnvTyConKinds ds
          classEnv = M.map FixedClassKind classParamKinds
          scope = M.map K.fromKind outerScope
          qualMode = if hasQualifiedIn ty then QualAllowed else QualDisallowed
       in case inferSType tyConEnv ds classEnv True qualMode (not requireClosed) scope ty (InferTypeState K.emptyKindState M.empty) of
            Left err -> Left err
            Right (ty', kTy, its1) ->
              case requireStarSType tyConEnv ds ty kTy its1 of
                Left err -> Left err
                Right (InferTypeState stEnd _) -> zonkInferSTypeChecked (K.kindSubst stEnd) ty'

extendTypeScope :: DataEnv -> Map String Kind -> SType -> Map String Kind
extendTypeScope ds scope ty =
  case ty of
    SForall _ name bound body ->
      let kRes =
            case bound of
              SBottom -> Right Star
              SBottomKind k -> Right k
              _ -> kindOf ds scope bound
       in case kRes of
            Left _ -> scope
            Right k ->
              let scope1 = M.insert compareString name k scope
               in seq k (seq scope1 (extendTypeScope ds scope1 body))
    _ -> scope

hasInferableExprSignature :: SExpr -> Bool
hasInferableExprSignature root =
  let checkAnn (SAnnotation existential ty) =
        null existential && hasFlexibleBottomQuantifier ty
      go work =
        case work of
          [] -> False
          expr : rest ->
            case expr of
              SSignature body ann ->
                if checkAnn ann then True else go (body : rest)
              SChecked ty body ->
                if hasFlexibleBottomQuantifier ty then True else go (body : rest)
              SLetRec defs body ->
                let hasSig =
                      any
                        ( \(_, mode, _) ->
                            case mode of
                              CheckRecursive ann -> checkAnn ann
                              InferRecursive -> False
                        )
                        defs
                 in if hasSig
                      then True
                      else go (append (map (\(_, _, rhs) -> rhs) defs) (body : rest))
              SLocalRec defs body ->
                let hasSig =
                      any
                        ( \(_, mode, _) ->
                            case mode of
                              CheckRecursive ann -> checkAnn ann
                              InferRecursive -> False
                        )
                        defs
                 in if hasSig
                      then True
                      else go (append (map (\(_, _, rhs) -> rhs) defs) (body : rest))
              SApp a b -> go (a : b : rest)
              SLet _ a b -> go (a : b : rest)
              SLocalLet _ a b -> go (a : b : rest)
              SLam _ _ b -> go (b : rest)
              SLocalLambda _ _ b -> go (b : rest)
              SAnn b _ -> go (b : rest)
              SCase subj alts ->
                go (subj : append (map (\(SAlternative _ b) -> b) alts) rest)
              SEquations rows ->
                go (append (map snd rows) rest)
              SDo stmts b ->
                let stmtHasSig stmt =
                      case stmt of
                        SDoLet _ (Just ann) _ -> checkAnn ann
                        SDoLetRec defs ->
                          any
                            ( \(_, mode, _) ->
                                case mode of
                                  CheckRecursive ann -> checkAnn ann
                                  InferRecursive -> False
                            )
                            defs
                        _ -> False
                    stmtExprs stmt =
                      case stmt of
                        SDoBind _ e -> [e]
                        SDoThen e -> [e]
                        SDoLet _ _ e -> [e]
                        SDoLetRec defs -> map (\(_, _, e) -> e) defs
                 in if any stmtHasSig stmts
                      then True
                      else go (append (concatMap stmtExprs stmts) (b : rest))
              SSharedBind _ a b c d -> go (a : b : c : d : rest)
              SInfixChain a items -> go (a : append (map snd items) rest)
              SLeftSection a _ -> go (a : rest)
              SRightSection _ a -> go (a : rest)
              SUnaryNeg a -> go (a : rest)
              SRecordConstruct _ fields -> go (append (map snd fields) rest)
              SRecordUpdate a fields -> go (a : append (map snd fields) rest)
              SGuard c b f -> go (c : b : f : rest)
              SBindDictionaries _ b -> go (b : rest)
              SGivenScope _ b -> go (b : rest)
              SDeclScope _ b -> go (b : rest)
              SSourceDefinition b -> go (b : rest)
              SCallSite _ _ b -> go (b : rest)
              SFixityScope _ b -> go (b : rest)
              _ -> go rest
   in go [root]

data ExprWalkFrame
  = EWLet String SExpr (Map String Kind)
  | EWLetBody String SExpr
  | EWLocalLet Binder SExpr (Map String Kind)
  | EWLocalLetBody Binder SExpr
  | EWDeclScope [V.Index Declaration]
  | EWSourceDef (Map String Kind)
  | EWCallSite String SourceSpan
  | EWSig SAnnotation (Map String Kind)
  | EWChecked SType (Map String Kind)
  | EWAppLeft SExpr (Map String Kind)
  | EWAppRight SExpr
  | EWLam String (Maybe SAnnotation)
  | EWLocalLam Binder (Maybe SAnnotation)
  | EWAnn SAnnotation
  | EWLetRecRhs [(String, RecursiveMode, SExpr)] String RecursiveMode [(String, RecursiveMode, SExpr)] SExpr (Map String Kind)
  | EWLetRecBody [(String, RecursiveMode, SExpr)]
  | EWLocalRecRhs [(Binder, RecursiveMode, SExpr)] Binder RecursiveMode [(Binder, RecursiveMode, SExpr)] SExpr (Map String Kind)
  | EWLocalRecBody [(Binder, RecursiveMode, SExpr)]
  | EWCaseSubj [SAlternative] (Map String Kind)
  | EWCaseAlt SExpr [SAlternative] SPattern [SAlternative] (Map String Kind)
  | EWEqRow [([SPattern], SExpr)] [SPattern] [([SPattern], SExpr)] (Map String Kind)
  | EWDoStmt [SStatement] (SExpr -> SStatement) [SStatement] SExpr (Map String Kind)
  | EWDoLetRec [SStatement] [(String, RecursiveMode, SExpr)] String RecursiveMode [(String, RecursiveMode, SExpr)] [SStatement] SExpr (Map String Kind)
  | EWDoBody [SStatement]
  | EWSharedBind1 SPattern SExpr SExpr SExpr (Map String Kind)
  | EWSharedBind2 SPattern SExpr SExpr SExpr (Map String Kind)
  | EWSharedBind3 SPattern SExpr SExpr SExpr (Map String Kind)
  | EWSharedBind4 SPattern SExpr SExpr SExpr
  | EWInfixFirst [(SInfixItem, SExpr)] (Map String Kind)
  | EWInfixItem SExpr [(SInfixItem, SExpr)] SInfixItem [(SInfixItem, SExpr)] (Map String Kind)
  | EWLeftSec SInfixItem
  | EWRightSec SInfixItem
  | EWUnaryNeg
  | EWRecConField String [(String, SExpr)] String [(String, SExpr)] (Map String Kind)
  | EWRecUpdBase [(String, SExpr)] (Map String Kind)
  | EWRecUpdField SExpr [(String, SExpr)] String [(String, SExpr)] (Map String Kind)
  | EWGuardCond SExpr SExpr (Map String Kind)
  | EWGuardBody SExpr SExpr (Map String Kind)
  | EWGuardFall SExpr SExpr
  | EWBindDicts [String]
  | EWGivenScope [String]
  | EWFixityScope [FixityDecl]

-- Fully iterative, stack-safe kind inference for declaration signatures
-- (`SSignature`, `CheckRecursive`, `SChecked`, `SDoLet`, `SDoLetRec`) inside
-- an expression. Unqualified expression coercions (`SAnn`) remain strictly
-- checked; closed qualified `SAnn` forms are handled separately by
-- `Classes.translateScheme`.
inferExpressionAnnotations ::
  DataEnv ->
  Map String [Kind] ->
  Map String Kind ->
  SExpr ->
  Either String SExpr
inferExpressionAnnotations ds classParamKinds outerScope root =
  if not (hasInferableExprSignature root)
    then Right root
    else
      let inferSig scope (SAnnotation existential ty) =
            if null existential
              then case inferSchemeKinds ds classParamKinds scope False ty of
                Left err -> Left err
                Right ty' ->
                  let innerScope = extendTypeScope ds scope ty'
                   in seq innerScope (Right (SAnnotation [] ty', innerScope))
              else Right (SAnnotation existential ty, scope)
          stepLetRec frames scope revDefs remaining body =
            case remaining of
              [] -> down scope (EWLetRecBody (reverse revDefs) : frames) body
              (n, mode, rhs) : more ->
                case mode of
                  InferRecursive ->
                    down scope (EWLetRecRhs revDefs n InferRecursive more body scope : frames) rhs
                  CheckRecursive ann ->
                    case inferSig scope ann of
                      Left err -> Left err
                      Right (ann', innerScope) ->
                        down innerScope (EWLetRecRhs revDefs n (CheckRecursive ann') more body scope : frames) rhs
          stepLocalRec frames scope revDefs remaining body =
            case remaining of
              [] -> down scope (EWLocalRecBody (reverse revDefs) : frames) body
              (b, mode, rhs) : more ->
                case mode of
                  InferRecursive ->
                    down scope (EWLocalRecRhs revDefs b InferRecursive more body scope : frames) rhs
                  CheckRecursive ann ->
                    case inferSig scope ann of
                      Left err -> Left err
                      Right (ann', innerScope) ->
                        down innerScope (EWLocalRecRhs revDefs b (CheckRecursive ann') more body scope : frames) rhs
          stepDoLetRec frames scope revStmts revDefs remaining moreStmts body =
            case remaining of
              [] -> stepDo frames scope (SDoLetRec (reverse revDefs) : revStmts) moreStmts body
              (n, mode, rhs) : moreDefs ->
                case mode of
                  InferRecursive ->
                    down scope (EWDoLetRec revStmts revDefs n InferRecursive moreDefs moreStmts body scope : frames) rhs
                  CheckRecursive ann ->
                    case inferSig scope ann of
                      Left err -> Left err
                      Right (ann', innerScope) ->
                        down innerScope (EWDoLetRec revStmts revDefs n (CheckRecursive ann') moreDefs moreStmts body scope : frames) rhs
          stepDo frames scope revStmts remaining body =
            case remaining of
              [] -> down scope (EWDoBody (reverse revStmts) : frames) body
              stmt : more ->
                case stmt of
                  SDoBind p e -> down scope (EWDoStmt revStmts (SDoBind p) more body scope : frames) e
                  SDoThen e -> down scope (EWDoStmt revStmts SDoThen more body scope : frames) e
                  SDoLet n ann e ->
                    case ann of
                      Nothing -> down scope (EWDoStmt revStmts (SDoLet n Nothing) more body scope : frames) e
                      Just a ->
                        case inferSig scope a of
                          Left err -> Left err
                          Right (a', innerScope) ->
                            down innerScope (EWDoStmt revStmts (SDoLet n (Just a')) more body scope : frames) e
                  SDoLetRec defs -> stepDoLetRec frames scope revStmts [] defs more body
          down scope frames expr =
            case expr of
              SLet n a b -> down scope (EWLet n b scope : frames) a
              SLocalLet binder a b -> down scope (EWLocalLet binder b scope : frames) a
              SDeclScope ids b -> down scope (EWDeclScope ids : frames) b
              SSourceDefinition b -> down M.empty (EWSourceDef scope : frames) b
              SCallSite n sp b -> down scope (EWCallSite n sp : frames) b
              SSignature body ann ->
                case inferSig scope ann of
                  Left err -> Left err
                  Right (ann', innerScope) -> down innerScope (EWSig ann' scope : frames) body
              SChecked ty body ->
                case inferSchemeKinds ds classParamKinds scope False ty of
                  Left err -> Left err
                  Right ty' ->
                    let innerScope = extendTypeScope ds scope ty'
                     in seq innerScope (down innerScope (EWChecked ty' scope : frames) body)
              SLetRec defs body -> stepLetRec frames scope [] defs body
              SLocalRec defs body -> stepLocalRec frames scope [] defs body
              SApp a b -> down scope (EWAppLeft b scope : frames) a
              SLam n ann b -> down scope (EWLam n ann : frames) b
              SLocalLambda binder ann b -> down scope (EWLocalLam binder ann : frames) b
              SAnn b ann -> down scope (EWAnn ann : frames) b
              SCase subj alts -> down scope (EWCaseSubj alts scope : frames) subj
              SEquations rows ->
                case rows of
                  [] -> up scope frames (SEquations [])
                  (ps, b) : more -> down scope (EWEqRow [] ps more scope : frames) b
              SDo stmts b -> stepDo frames scope [] stmts b
              SSharedBind p a b c d -> down scope (EWSharedBind1 p b c d scope : frames) a
              SInfixChain a items -> down scope (EWInfixFirst items scope : frames) a
              SLeftSection a op -> down scope (EWLeftSec op : frames) a
              SRightSection op a -> down scope (EWRightSec op : frames) a
              SUnaryNeg a -> down scope (EWUnaryNeg : frames) a
              SRecordConstruct c fields ->
                case fields of
                  [] -> up scope frames (SRecordConstruct c [])
                  (f, e) : more -> down scope (EWRecConField c [] f more scope : frames) e
              SRecordUpdate a fields -> down scope (EWRecUpdBase fields scope : frames) a
              SGuard c b f -> down scope (EWGuardCond b f scope : frames) c
              SBindDictionaries ns b -> down scope (EWBindDicts ns : frames) b
              SGivenScope ns b -> down scope (EWGivenScope ns : frames) b
              SFixityScope fs b -> down scope (EWFixityScope fs : frames) b
              _ -> up scope frames expr
          up scope frames val =
            case frames of
              [] -> Right val
              frame : rest ->
                case frame of
                  EWLet n b outer -> down outer (EWLetBody n val : rest) b
                  EWLetBody n a' -> up scope rest (SLet n a' val)
                  EWLocalLet binder b outer -> down outer (EWLocalLetBody binder val : rest) b
                  EWLocalLetBody binder a' -> up scope rest (SLocalLet binder a' val)
                  EWDeclScope ids -> up scope rest (SDeclScope ids val)
                  EWSourceDef outer -> up outer rest (SSourceDefinition val)
                  EWCallSite n sp -> up scope rest (SCallSite n sp val)
                  EWSig ann' outer -> up outer rest (SSignature val ann')
                  EWChecked ty' outer -> up outer rest (SChecked ty' val)
                  EWAppLeft b outer -> down outer (EWAppRight val : rest) b
                  EWAppRight a' -> up scope rest (SApp a' val)
                  EWLam n ann -> up scope rest (SLam n ann val)
                  EWLocalLam binder ann -> up scope rest (SLocalLambda binder ann val)
                  EWAnn ann -> up scope rest (SAnn val ann)
                  EWLetRecRhs revDefs n mode more body outer ->
                    stepLetRec rest outer ((n, mode, val) : revDefs) more body
                  EWLetRecBody defs' -> up scope rest (SLetRec defs' val)
                  EWLocalRecRhs revDefs b mode more body outer ->
                    stepLocalRec rest outer ((b, mode, val) : revDefs) more body
                  EWLocalRecBody defs' -> up scope rest (SLocalRec defs' val)
                  EWCaseSubj alts outer ->
                    case alts of
                      [] -> up outer rest (SCase val [])
                      SAlternative p b : more -> down outer (EWCaseAlt val [] p more outer : rest) b
                  EWCaseAlt subj' revAlts p more outer ->
                    let revAlts1 = SAlternative p val : revAlts
                     in case more of
                          [] -> up outer rest (SCase subj' (reverse revAlts1))
                          SAlternative pNext bNext : restAlts ->
                            down outer (EWCaseAlt subj' revAlts1 pNext restAlts outer : rest) bNext
                  EWEqRow revRows ps more outer ->
                    let revRows1 = (ps, val) : revRows
                     in case more of
                          [] -> up outer rest (SEquations (reverse revRows1))
                          (psNext, bNext) : restRows ->
                            down outer (EWEqRow revRows1 psNext restRows outer : rest) bNext
                  EWDoStmt revStmts ctor more body outer ->
                    stepDo rest outer (ctor val : revStmts) more body
                  EWDoLetRec revStmts revDefs n mode moreDefs moreStmts body outer ->
                    stepDoLetRec rest outer revStmts ((n, mode, val) : revDefs) moreDefs moreStmts body
                  EWDoBody stmts' -> up scope rest (SDo stmts' val)
                  EWSharedBind1 p b c d outer -> down outer (EWSharedBind2 p val c d outer : rest) b
                  EWSharedBind2 p a' c d outer -> down outer (EWSharedBind3 p a' val d outer : rest) c
                  EWSharedBind3 p a' b' d outer -> down outer (EWSharedBind4 p a' b' val : rest) d
                  EWSharedBind4 p a' b' c' -> up scope rest (SSharedBind p a' b' c' val)
                  EWInfixFirst items outer ->
                    case items of
                      [] -> up outer rest (SInfixChain val [])
                      (op, e) : more -> down outer (EWInfixItem val [] op more outer : rest) e
                  EWInfixItem a' revItems op more outer ->
                    let revItems1 = (op, val) : revItems
                     in case more of
                          [] -> up outer rest (SInfixChain a' (reverse revItems1))
                          (opNext, eNext) : restItems ->
                            down outer (EWInfixItem a' revItems1 opNext restItems outer : rest) eNext
                  EWLeftSec op -> up scope rest (SLeftSection val op)
                  EWRightSec op -> up scope rest (SRightSection op val)
                  EWUnaryNeg -> up scope rest (SUnaryNeg val)
                  EWRecConField c revFields f more outer ->
                    let revFields1 = (f, val) : revFields
                     in case more of
                          [] -> up outer rest (SRecordConstruct c (reverse revFields1))
                          (fNext, eNext) : restFields ->
                            down outer (EWRecConField c revFields1 fNext restFields outer : rest) eNext
                  EWRecUpdBase fields outer ->
                    case fields of
                      [] -> up outer rest (SRecordUpdate val [])
                      (f, e) : more -> down outer (EWRecUpdField val [] f more outer : rest) e
                  EWRecUpdField a' revFields f more outer ->
                    let revFields1 = (f, val) : revFields
                     in case more of
                          [] -> up outer rest (SRecordUpdate a' (reverse revFields1))
                          (fNext, eNext) : restFields ->
                            down outer (EWRecUpdField a' revFields1 fNext restFields outer : rest) eNext
                  EWGuardCond b f outer -> down outer (EWGuardBody val f outer : rest) b
                  EWGuardBody c' f outer -> down outer (EWGuardFall c' val : rest) f
                  EWGuardFall c' b' -> up scope rest (SGuard c' b' val)
                  EWBindDicts ns -> up scope rest (SBindDictionaries ns val)
                  EWGivenScope ns -> up scope rest (SGivenScope ns val)
                  EWFixityScope fs -> up scope rest (SFixityScope fs val)
       in down outerScope [] root
