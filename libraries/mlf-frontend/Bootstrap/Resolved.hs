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

module Bootstrap.Resolved
  ( Expr
      ( Global,
        Local,
        CallStack,
        Constructor,
        Prim,
        IntLit,
        DoubleLit,
        BoolLit,
        StringLit,
        Lam,
        App,
        Let,
        Ann,
        Signature,
        Case,
        Equations,
        LetRec,
        SourceDefinition,
        CallSite,
        SharedBind,
        Guard,
        GuardFail
      ),
    Pattern (..),
    StringHook (..),
    patternBinders,
    Class (..),
    Instance (..),
    references,
    exprRefs,
    patternRefs,
    namedExpr,
    indexedExpr,
    indexedMember,
    projectExpr,
    namedPattern,
    indexedPattern,
    projectPattern,
    namedClass,
    namedInstance,
    relocateLocals,
    fileLeaf,
    fileApplication,
    fileApplicationPair,
    fileCallSite,
  )
where

import qualified Bootstrap.Fresh as Fresh
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Primitive as Primitive
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

-- Syntax between module resolution and named class/xMLF lowering. Do has
-- already been desugared. Compiler-generated dictionary forms arise later.
data Expr d
  = Global (V.Index d)
  | Local Binder
  | CallStack
  | Constructor String
  | Prim Primitive
  | IntLit Int
  | DoubleLit Double
  | BoolLit Bool
  | StringLit String
  | Lam Binder (Maybe SAnnotation) (Expr d)
  | App (Expr d) (Expr d)
  | Let Binder (Expr d) (Expr d)
  | Ann (Expr d) SAnnotation
  | Signature (Expr d) SAnnotation
  | Case (Expr d) [(Pattern d, Expr d)]
  | Equations [([Pattern d], Expr d)]
  | LetRec [(Binder, RecursiveMode, Expr d)] (Expr d)
  | SourceDefinition (Expr d)
  | CallSite String SourceSpan (Expr d)
  | SharedBind (Pattern d) (Expr d) (Expr d) (Expr d) (Expr d)
  | Guard (Expr d) (Expr d) (Expr d)
  | GuardFail
  | SlotFree SExpr

data StringHook d = GlobalHook (V.Index d) | LocalHook Binder | PrimitiveHook Primitive

data Pattern d
  = ConstructorPattern String [Maybe Binder]
  | DefaultPattern (Maybe Binder)
  | NestedPattern String [Pattern d]
  | AnnotatedPattern Binder SAnnotation
  | IntPattern Int
  | StringPattern String
  | BoolPattern Bool
  | OverloadedStringPattern SourceString (V.Index d) (V.Index d)
  | CustomStringPattern SourceString (StringHook d) (StringHook d)
  | AsPattern Binder (Pattern d)
  | LazyPattern (Pattern d)

data Class d = Class String [(String, Kind)] [SPredicate] [(V.Index d, SType)]

data Instance d = Instance [(String, Kind)] [SPredicate] String [SType] [(V.Index d, Expr d)]

-- File resolution can retain one projection when both operands are
-- independent of declaration slots, local slots and contextual evidence.
-- CallStack stays explicit so class lowering can supply the calling context.
fileLeaf term = case term of
  Constructor name -> SlotFree (SConstructor name)
  Prim p -> SlotFree (SPrimitive p)
  IntLit n -> SlotFree (SIntLit n)
  DoubleLit n -> SlotFree (SDoubleLit n)
  BoolLit b -> SlotFree (SBoolLit b)
  StringLit text -> SlotFree (SStringLit text)
  _ -> term

fileApplication f a = case f of
  SlotFree left -> case a of SlotFree right -> SlotFree (SApp left right); _ -> App f a
  _ -> App f a

-- A saturated binary application needs just the outer closed projection.
-- Preserve the inner App when either of its operands carries a declaration.
fileApplicationPair f a b = case f of
  SlotFree operator -> case a of
    SlotFree first ->
      let partial = SApp operator first
       in case b of
            SlotFree second -> SlotFree (SApp partial second)
            _ -> App (SlotFree partial) b
    _ -> App (App f a) b
  _ -> App (App f a) b

fileCallSite name span value = case value of
  SlotFree body -> SlotFree (SCallSite name span body)
  _ -> CallSite name span value

-- Only global leaves (including implicit pattern operations) contribute
-- declaration edges. Thread the tail to avoid copying application spines.
references :: forall d. Expr d -> [V.Index d]
references term = exprRefs term []

exprRefs :: forall d. Expr d -> [V.Index d] -> [V.Index d]
exprRefs term rest = case term of
  SlotFree _ -> rest
  Global i -> i : rest
  Local _ -> rest
  CallStack -> rest
  Constructor _ -> rest
  Prim _ -> rest
  IntLit _ -> rest
  DoubleLit _ -> rest
  BoolLit _ -> rest
  StringLit _ -> rest
  Lam _ _ body -> exprRefs body rest
  App a b -> exprRefs a (exprRefs b rest)
  Let _ a b -> exprRefs a (exprRefs b rest)
  Ann a _ -> exprRefs a rest
  Signature a _ -> exprRefs a rest
  Case a arms -> exprRefs a (foldr (\(p, b) more -> patternRefs p (exprRefs b more)) rest arms)
  Equations rows -> foldr (\(ps, b) more -> foldr patternRefs (exprRefs b more) ps) rest rows
  LetRec defs b -> foldr (\(_, _, x) more -> exprRefs x more) (exprRefs b rest) defs
  SourceDefinition b -> exprRefs b rest
  CallSite _ _ b -> exprRefs b rest
  SharedBind p a b bind fail -> patternRefs p (exprRefs a (exprRefs b (exprRefs bind (exprRefs fail rest))))
  Guard cond body fallback -> exprRefs cond (exprRefs body (exprRefs fallback rest))
  GuardFail -> rest

patternBinders pattern = case pattern of
  AsPattern binder p -> binder : patternBinders p
  LazyPattern p -> patternBinders p
  NestedPattern _ ps -> concatMap patternBinders ps
  ConstructorPattern _ fields -> concatMap maybeToList fields
  DefaultPattern field -> maybeToList field
  AnnotatedPattern binder _ -> [binder]
  _ -> []

hookRefs :: forall d. StringHook d -> [V.Index d] -> [V.Index d]
hookRefs hook rest = case hook of GlobalHook i -> i : rest; LocalHook _ -> rest; PrimitiveHook _ -> rest

patternRefs :: forall d. Pattern d -> [V.Index d] -> [V.Index d]
patternRefs pattern rest = case pattern of
  OverloadedStringPattern _ eq from -> eq : from : rest
  CustomStringPattern _ eq from -> hookRefs eq (hookRefs from rest)
  AsPattern _ p -> patternRefs p rest
  LazyPattern p -> patternRefs p rest
  NestedPattern _ ps -> foldr patternRefs rest ps
  ConstructorPattern _ _ -> rest
  DefaultPattern _ -> rest
  AnnotatedPattern _ _ -> rest
  IntPattern _ -> rest
  StringPattern _ -> rest
  BoolPattern _ -> rest

-- The caller combines independently resolved roots in one lexical domain.
-- Translate each root's slots by a single offset, retaining aliasing even
-- when a recursive use precedes its binder. A root with no slots costs no
-- space in the destination domain. No name lookup occurs during copying.
relocateLocals :: forall d. Expr d -> Fresh.Fresh (Expr d)
relocateLocals term =
  Fresh.Fresh
    ( \base used ->
        Fresh.runFreshState (relocateExpr base term) base used
    )

relocateBinder base (Binder original spelling) =
  Fresh.Fresh
    ( \limit used ->
        let slot = advanceIdentity base (V.toInt original)
            next = max limit (advanceIdentity slot 1)
         in seq next (Right (Binder (V.fromInt slot) spelling, next, used))
    )

relocateOptional bind value = case value of
  Nothing -> Fresh.freshPure Nothing
  Just original -> fmap Just (bind original)

relocateHook bind hook = case hook of
  GlobalHook i -> Fresh.freshPure (GlobalHook i)
  LocalHook binder -> fmap LocalHook (bind binder)
  PrimitiveHook p -> Fresh.freshPure (PrimitiveHook p)

relocatePattern base pattern =
  let bind = relocateBinder base; visit = relocatePattern base
   in case pattern of
        ConstructorPattern tag fields -> fmap (ConstructorPattern tag) (mapM (relocateOptional bind) fields)
        DefaultPattern field -> fmap DefaultPattern (relocateOptional bind field)
        NestedPattern tag fields -> fmap (NestedPattern tag) (mapM visit fields)
        AnnotatedPattern field ty -> fmap (\binder -> AnnotatedPattern binder ty) (bind field)
        CustomStringPattern text eq from -> do
          eq' <- relocateHook bind eq
          fmap (CustomStringPattern text eq') (relocateHook bind from)
        AsPattern field inner -> do binder <- bind field; fmap (AsPattern binder) (visit inner)
        LazyPattern inner -> fmap LazyPattern (visit inner)
        _ -> Fresh.freshPure pattern

relocateExpr base term =
  let visit = relocateExpr base
      bind = relocateBinder base
      pattern = relocatePattern base
      arm (p, body) = do q <- pattern p; fmap (q,) (visit body)
      equation (patterns, body) = do ps <- mapM pattern patterns; fmap (ps,) (visit body)
      definition (n, mode, rhs) = do binder <- bind n; fmap (binder, mode,) (visit rhs)
   in case term of
        Local n -> fmap Local (bind n)
        Lam n ty body -> do binder <- bind n; fmap (Lam binder ty) (visit body)
        Let n rhs body -> do binder <- bind n; value <- visit rhs; fmap (Let binder value) (visit body)
        LetRec members body -> do ds <- mapM definition members; fmap (LetRec ds) (visit body)
        App a b -> do f <- visit a; fmap (App f) (visit b)
        Ann value ty -> fmap (\v -> Ann v ty) (visit value)
        Signature value ty -> fmap (\v -> Signature v ty) (visit value)
        Case value arms -> do v <- visit value; fmap (Case v) (mapM arm arms)
        Equations rows -> fmap Equations (mapM equation rows)
        SourceDefinition value -> fmap SourceDefinition (visit value)
        CallSite label loc value -> fmap (CallSite label loc) (visit value)
        SharedBind p a b binding failure -> do
          q <- pattern p
          x <- visit a
          y <- visit b
          z <- visit binding
          fmap (SharedBind q x y z) (visit failure)
        Guard cond body fallback -> do
          c <- visit cond
          b <- visit body
          fmap (Guard c b) (visit fallback)
        GuardFail -> Fresh.freshPure GuardFail
        _ -> Fresh.freshPure term

samePrimitive :: Primitive -> Primitive -> Bool
samePrimitive a b = eqInt (Primitive.primitiveCode a) (Primitive.primitiveCode b)

addPrimitiveHook :: forall d. StringHook d -> [Primitive] -> [Primitive]
addPrimitiveHook hook acc = case hook of
  PrimitiveHook p -> if elem samePrimitive p acc then acc else p : acc
  _ -> acc

patternPrimitiveHooks :: forall d. Pattern d -> [Primitive] -> [Primitive]
patternPrimitiveHooks pattern acc = case pattern of
  CustomStringPattern _ eq from -> addPrimitiveHook eq (addPrimitiveHook from acc)
  AsPattern _ inner -> patternPrimitiveHooks inner acc
  LazyPattern inner -> patternPrimitiveHooks inner acc
  NestedPattern _ fields -> foldr patternPrimitiveHooks acc fields
  _ -> acc

exprPrimitiveHooks :: forall d. Expr d -> [Primitive] -> [Primitive]
exprPrimitiveHooks term acc = case term of
  Lam _ _ body -> exprPrimitiveHooks body acc
  App f x -> exprPrimitiveHooks f (exprPrimitiveHooks x acc)
  Let _ rhs body -> exprPrimitiveHooks rhs (exprPrimitiveHooks body acc)
  Ann body _ -> exprPrimitiveHooks body acc
  Signature body _ -> exprPrimitiveHooks body acc
  Case subject arms ->
    exprPrimitiveHooks
      subject
      (foldr (\(p, body) rest -> patternPrimitiveHooks p (exprPrimitiveHooks body rest)) acc arms)
  Equations rows ->
    foldr
      ( \(ps, body) rest ->
          foldr patternPrimitiveHooks (exprPrimitiveHooks body rest) ps
      )
      acc
      rows
  LetRec defs body ->
    foldr
      (\(_, _, rhs) rest -> exprPrimitiveHooks rhs rest)
      (exprPrimitiveHooks body acc)
      defs
  SourceDefinition body -> exprPrimitiveHooks body acc
  CallSite _ _ body -> exprPrimitiveHooks body acc
  SharedBind p a b bind fail ->
    patternPrimitiveHooks
      p
      (exprPrimitiveHooks a (exprPrimitiveHooks b (exprPrimitiveHooks bind (exprPrimitiveHooks fail acc))))
  Guard cond body fallback -> exprPrimitiveHooks cond (exprPrimitiveHooks body (exprPrimitiveHooks fallback acc))
  GuardFail -> acc
  _ -> acc

hookSpellings :: forall d. (V.Index d -> String) -> StringHook d -> [String] -> [String]
hookSpellings name hook acc = case hook of
  GlobalHook i -> name i : acc
  LocalHook binder -> binderSpelling binder : acc
  PrimitiveHook p -> Primitive.primitiveName p : acc

patternSpellings :: forall d. (V.Index d -> String) -> Pattern d -> [String] -> [String]
patternSpellings name pattern acc = case pattern of
  ConstructorPattern _ fields -> foldr (\entry rest -> maybe rest (\b -> binderSpelling b : rest) entry) acc fields
  DefaultPattern entry -> maybe acc (\b -> binderSpelling b : acc) entry
  NestedPattern _ fields -> foldr (patternSpellings name) acc fields
  AnnotatedPattern binder _ -> binderSpelling binder : acc
  OverloadedStringPattern _ eq from -> name eq : name from : acc
  CustomStringPattern _ eq from -> hookSpellings name eq (hookSpellings name from acc)
  AsPattern binder inner -> binderSpelling binder : patternSpellings name inner acc
  LazyPattern inner -> patternSpellings name inner acc
  _ -> acc

exprSpellings :: forall d. (V.Index d -> String) -> Expr d -> [String] -> [String]
exprSpellings name term acc = case term of
  SlotFree value -> scopeExprNames value acc
  Global i -> name i : acc
  Local binder -> binderSpelling binder : acc
  CallStack -> "$MLF.Stack.callStack" : acc
  Lam binder _ body -> binderSpelling binder : exprSpellings name body acc
  App f x -> exprSpellings name f (exprSpellings name x acc)
  Let binder rhs body -> binderSpelling binder : exprSpellings name rhs (exprSpellings name body acc)
  Ann body _ -> exprSpellings name body acc
  Signature body _ -> exprSpellings name body acc
  Case subject arms ->
    exprSpellings
      name
      subject
      (foldr (\(p, body) rest -> patternSpellings name p (exprSpellings name body rest)) acc arms)
  Equations rows ->
    foldr
      ( \(ps, body) rest ->
          foldr (patternSpellings name) (exprSpellings name body rest) ps
      )
      acc
      rows
  LetRec defs body ->
    foldr
      ( \(binder, _, rhs) rest ->
          binderSpelling binder : exprSpellings name rhs rest
      )
      (exprSpellings name body acc)
      defs
  SourceDefinition body -> exprSpellings name body acc
  CallSite _ _ body -> exprSpellings name body acc
  SharedBind p a b bind fail ->
    patternSpellings
      name
      p
      (exprSpellings name a (exprSpellings name b (exprSpellings name bind (exprSpellings name fail acc))))
  Guard cond body fallback -> exprSpellings name cond (exprSpellings name body (exprSpellings name fallback acc))
  GuardFail -> acc
  _ -> acc

binderSlot :: Binder -> Int
binderSlot (Binder i _) = V.toInt i

hookUsedSlots :: forall d. StringHook d -> IntSet -> IntSet
hookUsedSlots hook acc = case hook of
  LocalHook binder -> IS.insert (binderSlot binder) acc
  _ -> acc

patternUsedSlots :: forall d. Pattern d -> IntSet -> IntSet
patternUsedSlots pattern acc = case pattern of
  ConstructorPattern _ fields -> foldr (\entry rest -> maybe rest (\b -> IS.insert (binderSlot b) rest) entry) acc fields
  DefaultPattern entry -> maybe acc (\b -> IS.insert (binderSlot b) acc) entry
  NestedPattern _ fields -> foldr patternUsedSlots acc fields
  AnnotatedPattern binder _ -> IS.insert (binderSlot binder) acc
  CustomStringPattern _ eq from -> hookUsedSlots eq (hookUsedSlots from acc)
  AsPattern binder inner -> IS.insert (binderSlot binder) (patternUsedSlots inner acc)
  LazyPattern inner -> patternUsedSlots inner acc
  _ -> acc

exprUsedSlots :: forall d. Expr d -> IntSet -> IntSet
exprUsedSlots term acc = case term of
  Local binder -> IS.insert (binderSlot binder) acc
  Lam binder _ body -> IS.insert (binderSlot binder) (exprUsedSlots body acc)
  App f x -> exprUsedSlots f (exprUsedSlots x acc)
  Let binder rhs body -> IS.insert (binderSlot binder) (exprUsedSlots rhs (exprUsedSlots body acc))
  Ann body _ -> exprUsedSlots body acc
  Signature body _ -> exprUsedSlots body acc
  Case subject arms ->
    exprUsedSlots
      subject
      (foldr (\(p, body) rest -> patternUsedSlots p (exprUsedSlots body rest)) acc arms)
  Equations rows ->
    foldr
      ( \(ps, body) rest ->
          foldr patternUsedSlots (exprUsedSlots body rest) ps
      )
      acc
      rows
  LetRec defs body ->
    foldr
      ( \(binder, _, rhs) rest ->
          IS.insert (binderSlot binder) (exprUsedSlots rhs rest)
      )
      (exprUsedSlots body acc)
      defs
  SourceDefinition body -> exprUsedSlots body acc
  CallSite _ _ body -> exprUsedSlots body acc
  SharedBind p a b bind fail ->
    patternUsedSlots
      p
      (exprUsedSlots a (exprUsedSlots b (exprUsedSlots bind (exprUsedSlots fail acc))))
  Guard cond body fallback -> exprUsedSlots cond (exprUsedSlots body (exprUsedSlots fallback acc))
  GuardFail -> acc
  _ -> acc

assignPrimitiveAliases :: [String] -> [Primitive] -> Int -> [(Primitive, String)]
assignPrimitiveAliases reserved primitives index = case primitives of
  [] -> []
  p : more ->
    let pick n =
          let candidate = "$MLF.PrimHook." ++ showInt n
           in if elem eqString candidate reserved then pick (n + 1) else (candidate, n + 1)
     in case pick index of
          (alias, next) -> (p, alias) : assignPrimitiveAliases (alias : reserved) more next

nextFreeSlot :: IntSet -> Int -> Maybe Int
nextFreeSlot used candidate =
  if IS.notMember candidate used
    then Just candidate
    else
      if candidate == 9223372036854775807
        then Nothing
        else nextFreeSlot used (candidate + 1)

assignPrimitiveBinders :: IntSet -> Int -> [Primitive] -> Int -> Maybe [(Primitive, Binder)]
assignPrimitiveBinders used start primitives index = case primitives of
  [] -> Just []
  p : more -> case nextFreeSlot used start of
    Nothing -> Nothing
    Just slot ->
      let entry = (p, Binder (V.fromInt slot) ("$MLF.PrimHook." ++ showInt index))
       in case more of
            [] -> Just [entry]
            _ ->
              if slot == 9223372036854775807
                then Nothing
                else fmap (entry :) (assignPrimitiveBinders used (slot + 1) more (index + 1))

namedExpr :: forall d. (V.Index d -> String) -> Expr d -> SExpr
namedExpr name term = case term of
  CallSite n position body -> SCallSite n position (namedExpr name body)
  SourceDefinition body -> SSourceDefinition (namedExpr name body)
  Signature body annotation -> SSignature (namedExpr name body) annotation
  _ ->
    let hooks = exprPrimitiveHooks term []
     in if null hooks
          then projectExpr (compose SVar name) (namedPattern name) term
          else
            let reserved = "$MLF.Stack.callStack" : exprSpellings name term []
                assigned = assignPrimitiveAliases reserved hooks 0
                aliasFor p = fromMaybe (Primitive.primitiveName p) (lookup samePrimitive p assigned)
                pat =
                  projectPattern
                    ( \text eq from ->
                        SOverloadedStringPattern text (hookNameWith name aliasFor eq) (hookNameWith name aliasFor from)
                    )
             in foldr
                  (\(p, alias) rest -> SLet alias (SPrimitive p) rest)
                  (projectExpr (compose SVar name) pat term)
                  assigned

indexedExpr name = indexedMember name Nothing

indexedMember name annotation = indexedIn name (memberScope annotation [])

memberScope annotation enclosing = case annotation of
  Just (SAnnotation [] ty) -> append (leadingSignatureVariables ty) enclosing
  _ -> enclosing

indexedIn name types term = case term of
  CallSite n position body -> SCallSite n position (indexedIn name types body)
  SourceDefinition body -> SSourceDefinition (indexedIn name types body)
  Signature body annotation -> SSignature (indexedIn name (memberScope (Just annotation) types) body) annotation
  _ -> case indexedLocal name types term of
    Just value -> value
    Nothing -> indexedFallback name term

-- Fallback named projection for resolved subtrees that cannot stay in slot syntax
-- (e.g. open type annotations). Keep binders, local uses and custom string hooks in
-- one capture-avoiding lexical namespace, reject missing local slots cleanly, and
-- preserve duplicate-slot / duplicate-spelling collisions within a binding group.
indexedFallback :: (V.Index Declaration -> String) -> Expr Declaration -> SExpr
indexedFallback name root =
  let hooks = exprPrimitiveHooks root []
      allUsed = "$MLF.Stack.callStack" : exprSpellings name root []
      assigned = if null hooks then [] else assignPrimitiveAliases allUsed hooks 0
      used0 = append (map snd assigned) ["$MLF.Stack.callStack"]
      pick used (groupHints, groupSlots) (Binder i hint) =
        let slot = V.toInt i
         in case lookup eqInt slot groupSlots of
              Just previous -> (previous, used, (groupHints, groupSlots), slot)
              Nothing -> case lookup eqString hint groupHints of
                Just previous -> (previous, used, (groupHints, (slot, previous) : groupSlots), slot)
                Nothing ->
                  let choose candidate = if elem eqString candidate used then choose (candidate ++ "'") else candidate
                      chosen = choose hint
                   in (chosen, chosen : used, ((hint, chosen) : groupHints, (slot, chosen) : groupSlots), slot)
      bindOne used env binder = case pick used ([], []) binder of
        (chosen, nextUsed, _, slot) -> (chosen, nextUsed, (slot, chosen) : env)
      bindOptional used env groupSeen optional = case optional of
        Nothing -> (Nothing, used, env, groupSeen)
        Just binder -> case pick used groupSeen binder of
          (chosen, nextUsed, nextGroup, slot) -> (Just chosen, nextUsed, (slot, chosen) : env, nextGroup)
      fallbackHook outerEnv hook = case hook of
        GlobalHook i -> DeclRef i (name i)
        LocalHook binder -> case lookup eqInt (binderSlot binder) outerEnv of
          Just resolved -> LexicalRef resolved
          Nothing -> LocalRef binder
        PrimitiveHook p -> LexicalRef (fromMaybe (Primitive.primitiveName p) (lookup samePrimitive p assigned))
      projectPat outerEnv used env groupSeen pattern = case pattern of
        OverloadedStringPattern text eq from ->
          (SIndexedStringPattern text (DeclRef eq (name eq)) (DeclRef from (name from)), used, env, groupSeen)
        CustomStringPattern text eq from ->
          (SIndexedStringPattern text (fallbackHook outerEnv eq) (fallbackHook outerEnv from), used, env, groupSeen)
        AsPattern binder inner -> case pick used groupSeen binder of
          (chosen, u1, g1, slot) -> case projectPat outerEnv u1 ((slot, chosen) : env) g1 inner of
            (inner', u2, e2, g2) -> (SAsPattern chosen inner', u2, e2, g2)
        LazyPattern inner -> case projectPat outerEnv used env groupSeen inner of
          (inner', u1, e1, g1) -> (SLazyPattern inner', u1, e1, g1)
        NestedPattern tag fields -> case projectPats outerEnv used env groupSeen fields of
          (fields', u1, e1, g1) -> (SNestedPattern tag fields', u1, e1, g1)
        ConstructorPattern tag fields ->
          let walkFields u e g remaining acc = case remaining of
                [] -> (SConstructorPattern tag (reverse acc), u, e, g)
                item : more -> case bindOptional u e g item of
                  (item', u1, e1, g1) -> walkFields u1 e1 g1 more (item' : acc)
           in walkFields used env groupSeen fields []
        DefaultPattern field -> case bindOptional used env groupSeen field of
          (field', u1, e1, g1) -> (SDefaultPattern field', u1, e1, g1)
        AnnotatedPattern binder ann -> case pick used groupSeen binder of
          (chosen, u1, g1, slot) -> (SAnnotatedPattern chosen ann, u1, (slot, chosen) : env, g1)
        IntPattern n -> (SIntPattern n, used, env, groupSeen)
        StringPattern s -> (SStringPattern s, used, env, groupSeen)
        BoolPattern b -> (SBoolPattern b, used, env, groupSeen)
      projectPats outerEnv used env groupSeen patterns = case patterns of
        [] -> ([], used, env, groupSeen)
        p : more -> case projectPat outerEnv used env groupSeen p of
          (p', u1, e1, g1) -> case projectPats outerEnv u1 e1 g1 more of
            (more', u2, e2, g2) -> (p' : more', u2, e2, g2)
      walk used env term =
        let child = walk used env
         in case term of
              SlotFree value -> value
              Global i -> SGlobal i (name i)
              Local binder -> case lookup eqInt (binderSlot binder) env of
                Just resolved -> SVar resolved
                Nothing -> SLocalUse binder
              CallStack -> SVar "$MLF.Stack.callStack"
              Constructor n -> SConstructor n
              Prim p -> SPrimitive p
              IntLit n -> SIntLit n
              DoubleLit n -> SDoubleLit n
              BoolLit b -> SBoolLit b
              StringLit s -> SStringLit s
              Lam binder ann body -> case bindOne used env binder of
                (chosen, nextUsed, nextEnv) -> SLam chosen ann (walk nextUsed nextEnv body)
              App a b -> SApp (child a) (child b)
              Let binder rhs body -> case bindOne used env binder of
                (chosen, nextUsed, nextEnv) -> SLet chosen (child rhs) (walk nextUsed nextEnv body)
              Ann a t -> SAnn (child a) t
              Signature a t -> SSignature (child a) t
              Case a arms ->
                SCase
                  (child a)
                  ( map
                      ( \(p, body) ->
                          case projectPat env used env ([], []) p of
                            (p', nextUsed, nextEnv, _) -> SAlternative p' (walk nextUsed nextEnv body)
                      )
                      arms
                  )
              Equations rows ->
                SEquations
                  ( map
                      ( \(ps, body) ->
                          case projectPats env used env ([], []) ps of
                            (ps', nextUsed, nextEnv, _) -> (ps', walk nextUsed nextEnv body)
                      )
                      rows
                  )
              LetRec defs body ->
                let bindAll u e g remaining acc = case remaining of
                      [] -> (reverse acc, u, e)
                      (binder, mode, rhs) : more -> case pick u g binder of
                        (chosen, u1, g1, slot) -> bindAll u1 ((slot, chosen) : e) g1 more ((chosen, mode, rhs) : acc)
                 in case bindAll used env ([], []) defs [] of
                      (bound, nextUsed, nextEnv) ->
                        SLetRec
                          (map (\(chosen, mode, rhs) -> (chosen, mode, walk nextUsed nextEnv rhs)) bound)
                          (walk nextUsed nextEnv body)
              SourceDefinition body -> SSourceDefinition (child body)
              CallSite n loc body -> SCallSite n loc (child body)
              SharedBind p a b bind fail -> case projectPat env used env ([], []) p of
                (p', nextUsed, nextEnv, _) -> SSharedBind p' (child a) (walk nextUsed nextEnv b) (child bind) (child fail)
              Guard cond body fallback -> SGuard (child cond) (child body) (child fallback)
              GuardFail -> SGuardFail
   in foldr (\(p, alias) rest -> SLet alias (SPrimitive p) rest) (walk used0 [] root) assigned

indexedLocal name types term =
  let hooks = exprPrimitiveHooks term []
   in if null hooks
        then indexedLocalWith (hookRef name) name types term
        else case assignPrimitiveBinders (exprUsedSlots term IS.empty) 0 hooks 0 of
          Nothing -> Nothing
          Just assigned ->
            let refFor hook = case hook of
                  PrimitiveHook p -> maybe (LexicalRef (Primitive.primitiveName p)) LocalRef (lookup samePrimitive p assigned)
                  _ -> hookRef name hook
             in fmap
                  (\inner -> foldr (\(p, binder) rest -> SLocalLet binder (SPrimitive p) rest) inner assigned)
                  (indexedLocalWith refFor name types term)

indexedLocalWith refFor name types term =
  let -- Resolved occurrences carry their binding identity through every child.
      -- The pattern and annotation conversions determine the supported syntax.
      stringPat = projectPattern (\text eq from -> SIndexedStringPattern text (refFor eq) (refFor from))
      matrixPattern p = case p of
        AsPattern binder inner -> fmap (SLocalAsPattern binder) (matrixPattern inner)
        LazyPattern inner -> fmap SLazyPattern (matrixPattern inner)
        ConstructorPattern tag fields ->
          Just
            ( if any isJust fields
                then SLocalConstructorPattern tag fields
                else SConstructorPattern tag (map (mapOptional binderSpelling) fields)
            )
        DefaultPattern optional -> Just (maybe (SDefaultPattern Nothing) SLocalVariablePattern optional)
        NestedPattern tag fields -> fmap (SNestedPattern tag) (mapM matrixPattern fields)
        OverloadedStringPattern _ _ _ -> Just (stringPat p)
        CustomStringPattern _ _ _ -> Just (stringPat p)
        AnnotatedPattern binder ann -> if annotationInScope (Just ann) then Just (SLocalAnnotatedPattern binder ann) else Nothing
        IntPattern n -> Just (SIntPattern n)
        StringPattern s -> Just (SStringPattern s)
        BoolPattern b -> Just (SBoolPattern b)
      -- Resolution assigns local slots. Inference checks which slots a binder
      -- installed, including for malformed occurrences in otherwise indexed syntax.
      equation (ps, body) = do
        patterns <- mapM matrixPattern ps
        fmap (patterns,) (local body)
      branch (p, body) = do
        pattern <- matrixPattern p
        fmap (SAlternative pattern) (local body)
      annotationInScope = localLambdaAnnotationIn (\variable -> elem eqString variable types)
      local expression = case fileLeaf expression of
        SlotFree value -> Just value
        Global i -> Just (SGlobal i (name i))
        Local binder -> Just (SLocalUse binder)
        CallStack -> Just (SVar "$MLF.Stack.callStack")
        Lam binder annotation body ->
          if annotationInScope annotation
            then mapOptional (SLocalLambda binder annotation) (local body)
            else Nothing
        Ann body annotation ->
          if annotationInScope (Just annotation)
            then mapOptional (\value -> SAnn value annotation) (local body)
            else Nothing
        Signature body annotation ->
          fmap
            (\value -> SSignature value annotation)
            (indexedLocalWith refFor name (memberScope (Just annotation) types) body)
        LetRec defs body ->
          if null defs
            then mapOptional (SLetRec []) (local body)
            else
              let member (b, mode, rhs) =
                    fmap
                      (\v -> (b, mode, v))
                      ( case mode of
                          InferRecursive -> local rhs
                          CheckRecursive annotation ->
                            if annotationInScope (Just annotation)
                              then indexedLocalWith refFor name (memberScope (Just annotation) types) rhs
                              else Nothing
                      )
               in do values <- mapM member defs; fmap (SLocalRec values) (local body)
        Let binder rhs body -> case local rhs of
          Nothing -> Nothing
          Just value -> mapOptional (SLocalLet binder value) (local body)
        Equations rows -> fmap SEquations (mapM equation rows)
        Case subject arms -> do
          value <- local subject
          alternatives <- mapM branch arms
          return (SCase value alternatives)
        SharedBind p action body method failure -> do
          pattern <- matrixPattern p
          a <- local action
          b <- local body
          f <- local method
          e <- local failure
          return (SSharedBind pattern a b f e)
        Guard cond body fallback -> do
          c <- local cond
          b <- local body
          f <- local fallback
          return (SGuard c b f)
        GuardFail -> Just SGuardFail
        SourceDefinition body -> mapOptional SSourceDefinition (local body)
        CallSite n position body -> mapOptional (SCallSite n position) (local body)
        App f x -> case local f of Nothing -> Nothing; Just fun -> mapOptional (SApp fun) (local x)
        _ -> Nothing
   in local term

-- The global and pattern projections are fixed for the entire traversal.
projectExpr global pattern =
  let child term = case term of
        SlotFree value -> value
        Global i -> global i
        Local n -> SVar (binderSpelling n)
        CallStack -> SVar "$MLF.Stack.callStack"
        Constructor n -> SConstructor n
        Prim p -> SPrimitive p
        IntLit n -> SIntLit n
        DoubleLit n -> SDoubleLit n
        BoolLit b -> SBoolLit b
        StringLit s -> SStringLit s
        Lam n annotation b -> SLam (binderSpelling n) annotation (child b)
        App a b -> SApp (child a) (child b)
        Let n a b -> SLet (binderSpelling n) (child a) (child b)
        Ann a t -> SAnn (child a) t
        Signature a t -> SSignature (child a) t
        Case a arms -> SCase (child a) (map (\(p, b) -> SAlternative (pattern p) (child b)) arms)
        Equations rows -> SEquations (map (\(ps, b) -> (map pattern ps, child b)) rows)
        LetRec defs b -> SLetRec (map (\(n, mode, x) -> (binderSpelling n, mode, child x)) defs) (child b)
        SourceDefinition b -> SSourceDefinition (child b)
        CallSite n loc b -> SCallSite n loc (child b)
        SharedBind p a b bind fail -> SSharedBind (pattern p) (child a) (child b) (child bind) (child fail)
        Guard cond body fallback -> SGuard (child cond) (child body) (child fallback)
        GuardFail -> SGuardFail
   in child

hookNameWith :: forall d. (V.Index d -> String) -> (Primitive -> String) -> StringHook d -> String
hookNameWith name primName hook = case hook of
  GlobalHook i -> name i
  LocalHook binder -> binderSpelling binder
  PrimitiveHook p -> primName p

hookName :: forall d. (V.Index d -> String) -> StringHook d -> String
hookName name = hookNameWith name Primitive.primitiveName

hookRef :: (V.Index Declaration -> String) -> StringHook Declaration -> TermRef
hookRef name hook = case hook of
  GlobalHook i -> DeclRef i (name i)
  LocalHook binder -> LocalRef binder
  PrimitiveHook p -> LexicalRef (Primitive.primitiveName p)

namedPattern :: forall d. (V.Index d -> String) -> Pattern d -> SPattern
namedPattern name = projectPattern (\text eq from -> SOverloadedStringPattern text (hookName name eq) (hookName name from))

indexedPattern name = projectPattern (\text eq from -> SIndexedStringPattern text (hookRef name eq) (hookRef name from))

projectPattern overloaded pattern = case pattern of
  OverloadedStringPattern text eq from -> overloaded text (GlobalHook eq) (GlobalHook from)
  CustomStringPattern text eq from -> overloaded text eq from
  AsPattern n p -> SAsPattern (binderSpelling n) (projectPattern overloaded p)
  LazyPattern p -> SLazyPattern (projectPattern overloaded p)
  NestedPattern n ps -> SNestedPattern n (map (projectPattern overloaded) ps)
  ConstructorPattern n fields -> SConstructorPattern n (map (mapOptional binderSpelling) fields)
  DefaultPattern n -> SDefaultPattern (mapOptional binderSpelling n)
  AnnotatedPattern n a -> SAnnotatedPattern (binderSpelling n) a
  IntPattern n -> SIntPattern n
  StringPattern s -> SStringPattern s
  BoolPattern b -> SBoolPattern b

namedClass name (Class n parameters supers methods) =
  SClassDecl n parameters supers (map (\(i, ty) -> (name i, ty)) methods)

namedInstance name (Instance vars context n ty methods) =
  SInstanceDecl
    vars
    context
    n
    ty
    (map (\(i, body) -> (name i, namedExpr name body)) methods)
