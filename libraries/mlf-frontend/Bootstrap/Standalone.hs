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

module Bootstrap.Standalone where

import qualified Bootstrap.Data as D
import qualified Bootstrap.Dependency as Dependency
import qualified Bootstrap.Desugar as Desugar
import qualified Bootstrap.Lexer as Lexer
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.Prelude as Prelude
import qualified Bootstrap.Resolved as R
import qualified Bootstrap.Set as Set
import Bootstrap.Std
import qualified Bootstrap.Surface as Surface
import Bootstrap.Types
import qualified Bootstrap.Unicode as U
import MLF.Primitive

-- A small writer records whether a genuine facade reference was used. A
-- marker-free ordinary program keeps the original class-free MLF path.
data Rewrite a = Rewrite (Either String (Bool, a))

rewriteBind :: forall a b. Rewrite a -> (a -> Rewrite b) -> Rewrite b
rewriteBind (Rewrite result) function =
  Rewrite
    ( do
        (changed, value) <- result
        case function value of
          Rewrite next -> do (changedNext, answer) <- next; Right (changed || changedNext, answer)
    )

instance Functor Rewrite where
  fmap function action = rewriteBind action (\value -> Rewrite (Right (False, function value)))

instance Applicative Rewrite where
  pure value = Rewrite (Right (False, value))
  (<*>) action argument = rewriteBind action (\function -> rewriteBind argument (\value -> pure (function value)))

instance Monad Rewrite where (>>=) = rewriteBind

unchanged :: forall a. a -> Rewrite a
unchanged value = Rewrite (Right (False, value))

changed :: forall a. a -> Rewrite a
changed value = Rewrite (Right (True, value))

checked :: forall a. Either String a -> Rewrite a
checked result = Rewrite (mapEither (False,) result)

reject :: forall a. String -> Rewrite a
reject message = checked (Left message)

data Scope = Scope SourceSyntax PreludeMode Modules.Bindings Modules.Interface (Set String) (Set String) (Map String String) (Map String String)

mlfScope (Scope syntax _ _ _ _ _ _ _) = Lexer.isMlfHaskellSyntax syntax

scopeNames (Scope _ _ names _ _ _ _ _) = names

scopeInterface (Scope _ _ _ env _ _ _ _) = env

localTypes (Scope _ _ _ _ types _ _ _) = types

localTerms (Scope _ _ _ _ _ terms _ _) = terms

implicitScope (Scope _ mode _ _ _ _ _ _) = case mode of ImplicitPrelude -> True; NoImplicitPrelude -> False

addBound bound names = Set.union compareString bound (Set.fromList compareString names)

hasName name names = Set.member compareString name names

-- SProgram carries neither the class dependency table nor a module's
-- instance permissions. Such scripts use the ordinary module resolver.
canLowerAsProgram :: SourceFrontendDecls -> Bool
canLowerAsProgram = isEmptySourceFrontendDecls

normalize :: PreludeMode -> SProgram -> Either String (Maybe (Set String, SProgram, Map String String))
normalize = normalizeWithProfile MlfHaskellV1

normalizeWithProfile syntax = normalizeRoot syntax True

normalizeDemanded :: PreludeMode -> SProgram -> Either String (Maybe (Set String, SProgram, Map String String))
normalizeDemanded = normalizeWithScope False

normalizeDemandedWithProfile syntax = normalizeRoot syntax False

-- Additive opt-in seam: the ordinary path still supplies its original names
-- and binds the original builtin values below. No checked result is invented.
data RewrittenRoot = RewrittenRoot Scope SProgram Bool SProgram

rewrittenScope (RewrittenRoot scope _ _ _) = scope

rewrittenOriginal (RewrittenRoot _ original _ _) = original

rewrittenNeeded (RewrittenRoot _ _ needed _) = needed

rewrittenProgram (RewrittenRoot _ _ _ program) = program

rewrittenDisplay root = case rewrittenScope root of
  Scope _ _ names _ _ _ types constructors -> displayMap names types constructors

rewriteRootWithNames :: PreludeMode -> Modules.Names -> Modules.Interface -> SProgram -> Either String RewrittenRoot
rewriteRootWithNames mode names = rewriteRootWithBindings mode (Modules.resolveNames names)

rewriteRootWithBindings = rewriteRootForProfile MlfHaskellV1

rewriteRootForProfile syntax mode names env original = do
  let parts = Prelude.programParts original
      datatypes = case parts of (value, _, _, _) -> value
      classes = case parts of (_, value, _, _) -> value
      types = Set.fromList compareString (append (map D.datatypeName datatypes) (map Modules.className classes))
      terms =
        Set.fromList
          compareString
          ( append
              (concatMap (\declaration -> map D.constructorName (D.datatypeConstructors declaration)) datatypes)
              (concatMap (\declaration -> map fst (Modules.classMethods declaration)) classes)
          )
      privateNames = ["MLFHasCallStack", "MLFCallStack", "MLFStackEvidence", "MLFStackFrame", "MLFLegacyUnit"]
      used =
        Set.fromList
          compareString
          ( append
              (programNames original)
              (M.elems (Modules.canonicalEntries names))
          )
      typeRenames = collisionNames used "StandaloneType" (filter (\name -> elem eqString name privateNames) (Set.toList types))
      constructorNames = concatMap (\declaration -> map D.constructorName (D.datatypeConstructors declaration)) datatypes
      constructorRenames = collisionNames used "StandaloneConstructor" (filter (\name -> elem eqString name ("True" : "False" : privateNames)) constructorNames)
      scope = Scope syntax mode names (Modules.interfaceForSyntax syntax env) types terms typeRenames constructorRenames
  when (mlfScope scope) (Modules.validateLocalDatatypes Modules.scriptOwner datatypes)
  case rewriteProgram scope original of
    Rewrite result -> do
      (needed, rewritten) <- result
      Right (RewrittenRoot scope original needed rewritten)

patternHasDeferredFixity :: SPattern -> Bool
patternHasDeferredFixity pattern = case pattern of
  SInfixPatternChain _ _ -> True
  SNestedPattern _ ps -> any patternHasDeferredFixity ps
  SAsPattern _ p -> patternHasDeferredFixity p
  SLazyPattern p -> patternHasDeferredFixity p
  SLocalAsPattern _ p -> patternHasDeferredFixity p
  SRecordPattern _ fields -> any (\(_, p) -> patternHasDeferredFixity p) fields
  _ -> False

exprHasDeferredFixity :: SExpr -> Bool
exprHasDeferredFixity expr = case expr of
  SInfixChain _ _ -> True
  SLeftSection _ _ -> True
  SRightSection _ _ -> True
  SUnaryNeg _ -> True
  SFixityScope _ _ -> True
  SLam _ _ body -> exprHasDeferredFixity body
  SLocalLambda _ _ body -> exprHasDeferredFixity body
  SBindDictionaries _ body -> exprHasDeferredFixity body
  SApp f a -> exprHasDeferredFixity f || exprHasDeferredFixity a
  SLet _ rhs body -> exprHasDeferredFixity rhs || exprHasDeferredFixity body
  SLocalLet _ rhs body -> exprHasDeferredFixity rhs || exprHasDeferredFixity body
  SAnn v _ -> exprHasDeferredFixity v
  SSignature v _ -> exprHasDeferredFixity v
  SCase scrut alts ->
    exprHasDeferredFixity scrut
      || any (\(SAlternative p b) -> patternHasDeferredFixity p || exprHasDeferredFixity b) alts
  SEquations rows ->
    any (\(ps, b) -> any patternHasDeferredFixity ps || exprHasDeferredFixity b) rows
  SLetRec defs body ->
    any (\(_, _, rhs) -> exprHasDeferredFixity rhs) defs || exprHasDeferredFixity body
  SLocalRec defs body ->
    any (\(_, _, rhs) -> exprHasDeferredFixity rhs) defs || exprHasDeferredFixity body
  SDo stmts result ->
    any stmtHasDeferredFixity stmts || exprHasDeferredFixity result
  SChecked _ v -> exprHasDeferredFixity v
  SSourceDefinition v -> exprHasDeferredFixity v
  SCallSite _ _ v -> exprHasDeferredFixity v
  SDeclScope _ v -> exprHasDeferredFixity v
  SGivenScope _ v -> exprHasDeferredFixity v
  SSharedBind p a c b f ->
    patternHasDeferredFixity p
      || exprHasDeferredFixity a
      || exprHasDeferredFixity c
      || exprHasDeferredFixity b
      || exprHasDeferredFixity f
  SGuard c b f ->
    exprHasDeferredFixity c || exprHasDeferredFixity b || exprHasDeferredFixity f
  SRecordConstruct _ fields -> any (\(_, e) -> exprHasDeferredFixity e) fields
  SRecordUpdate target fields ->
    exprHasDeferredFixity target || any (\(_, e) -> exprHasDeferredFixity e) fields
  _ -> False

stmtHasDeferredFixity :: SStatement -> Bool
stmtHasDeferredFixity stmt = case stmt of
  SDoBind p rhs -> patternHasDeferredFixity p || exprHasDeferredFixity rhs
  SDoThen rhs -> exprHasDeferredFixity rhs
  SDoLet _ _ rhs -> exprHasDeferredFixity rhs
  SDoLetRec defs -> any (\(_, _, rhs) -> exprHasDeferredFixity rhs) defs

programHasDeferredFixity :: SProgram -> Bool
programHasDeferredFixity program = case program of
  SProgram _ body -> exprHasDeferredFixity body
  SClassProgram _ _ instances body ->
    any (\(SInstanceDecl _ _ _ _ methods) -> any (\(_, rhs) -> exprHasDeferredFixity rhs) methods) instances
      || exprHasDeferredFixity body

resolveStandaloneFixity :: PreludeMode -> Modules.Interface -> SProgram -> Either String SProgram
resolveStandaloneFixity mode env program =
  let parts = Prelude.programParts program
      datatypes = case parts of (value, _, _, _) -> value
      classes = case parts of (_, value, _, _) -> value
      localEntities =
        append
          ( concatMap
              ( \decl ->
                  map
                    ( \ctor ->
                        Modules.Entity Modules.scriptOwner (D.constructorName ctor) (Modules.Constructor (D.datatypeName decl))
                    )
                    (D.datatypeConstructors decl)
              )
              datatypes
          )
          ( concatMap
              ( \cls ->
                  map
                    ( \(method, _) ->
                        Modules.Entity Modules.scriptOwner method (Modules.Method (Modules.className cls))
                    )
                    (Modules.classMethods cls)
              )
              classes
          )
      localEnv = Modules.interface localEntities
      baseEnv = case mode of
        ImplicitPrelude -> Modules.union env (Modules.qualify "MLF.Primitive" env)
        NoImplicitPrelude -> Modules.emptyInterface
      fixityEnv =
        Modules.Interface
          (M.union Modules.compareKey (Modules.interfaceMap localEnv) (Modules.interfaceMap baseEnv))
      fixExpr = Modules.resolveFixityExpr fixityEnv Modules.builtinEntityFixities
      fixInstance (SInstanceDecl vars ctx cls headTy methods) =
        mapEither
          (SInstanceDecl vars ctx cls headTy)
          ( mapM
              ( \(name, rhs) ->
                  do
                    let methodCore = Modules.peelClosedInstanceMethod rhs
                    when
                      (Modules.hasLeadingEquationsInfixHead methodCore)
                      ( do
                          opFixity <- Modules.lookupOpFixity fixityEnv Modules.builtinEntityFixities M.empty (SInfixItem name False Nothing)
                          Modules.validateEquationsInfixHead fixityEnv Modules.builtinEntityFixities opFixity name methodCore
                      )
                    mapEither (name,) (fixExpr rhs)
              )
              methods
          )
   in case program of
        SProgram datatypes' body -> mapEither (SProgram datatypes') (fixExpr body)
        SClassProgram datatypes' classes' instances body -> do
          instances' <- mapM fixInstance instances
          body' <- fixExpr body
          Right (SClassProgram datatypes' classes' instances' body')

simplifyPreparedInstances :: [SClassDecl] -> [SInstanceDecl] -> [SInstanceDecl] -> Either String [SInstanceDecl]
simplifyPreparedInstances classes builtinInstances localInstances =
  mapEither
    (map snd)
    ( Surface.simplifyDerivedInstances
        classes
        (map (\i -> ("", i)) builtinInstances)
        M.empty
        (map (\i -> ("", i)) localInstances)
    )

normalizeWithScope = normalizeRoot MlfHaskellV1

normalizeRoot :: SourceSyntax -> Bool -> PreludeMode -> SProgram -> Either String (Maybe (Set String, SProgram, Map String String))
normalizeRoot syntax wholeScope mode original = do
  (names, env, builtin) <- Modules.standaloneBuiltinScopeFor syntax (programNames original)
  let resolveFixity = Lexer.isMlfHaskellSyntax syntax || programHasDeferredFixity original
  prepared <-
    if resolveFixity
      then resolveStandaloneFixity mode env original
      else Right original
  root <- rewriteRootForProfile syntax mode names env prepared
  if not (rewrittenNeeded root)
    then
      Right
        ( if resolveFixity
            then Just (Set.empty, rewrittenProgram root, M.empty)
            else Nothing
        )
    else do
      let rewritten = rewrittenProgram root
          parts = Prelude.programParts rewritten
          ds = case parts of (value, _, _, _) -> value
          cs = case parts of (_, value, _, _) -> value
          ins = case parts of (_, _, value, _) -> value
          expression = case parts of (_, _, _, value) -> value
          selected = if wholeScope then builtin else demandedBuiltin builtin (Set.fromList compareString (programNames rewritten))
          symbols = Modules.renamedSymbols selected
          values =
            filter
              (\b -> not (eqString (Dependency.symbolName symbols (Dependency.boundId b)) "mlfCallStack"))
              (Modules.renamedBindings selected)
          bindings = Dependency.BoundValues symbols values
      bound <- Surface.bindResolved bindings expression
      builtinInstances <-
        mapM
          (Surface.closeResolvedInstance (Surface.helperScope bindings))
          (Modules.resolvedInstances selected)
      let allClasses = append (Modules.renamedClasses selected) cs
      simplifiedIns <- simplifyPreparedInstances allClasses builtinInstances ins
      Right
        ( Just
            ( Set.fromList compareString (map Modules.className (Modules.renamedClasses selected)),
              SClassProgram
                (append (Modules.renamedDatatypes selected) ds)
                allClasses
                (append builtinInstances simplifiedIns)
                bound,
              rewrittenDisplay root
            )
        )

displayMap bindings typeRenames constructorRenames =
  let names = Modules.canonicalEntries bindings
   in M.union
        compareString
        ( M.fromList
            compareString
            ( map
                (\(original, renamed) -> (renamed, original))
                (append (M.toList typeRenames) (M.toList constructorRenames))
            )
        )
        ( M.fromList
            compareString
            ( map
                (\(entity, name) -> (name, if eqString (Modules.owner entity) "Prelude" then Modules.spelling entity else Modules.label entity))
                (M.toList names)
            )
        )

-- Select by resolved declaration identity, never by an inferred/guessed
-- instance head. Every instance of a demanded class remains available; the
-- fixed point also includes superclass, context and implementation needs.
demandedBuiltin :: Modules.Renamed -> Set String -> Modules.Renamed
demandedBuiltin builtin needed =
  let symbols = Modules.renamedSymbols builtin
      name = Dependency.symbolName symbols
      classes =
        filter
          ( \(R.Class c _ _ methods) ->
              hasName c needed
                || any (\method -> hasName (name (fst method)) needed) methods
          )
          (Modules.resolvedClasses builtin)
      classSet = Set.fromList compareString (map (\(R.Class c _ _ _) -> c) classes)
      instances = filter (\(R.Instance _ _ c _ _) -> hasName c classSet) (Modules.resolvedInstances builtin)
      bindings = filter (\b -> hasName (name (Dependency.boundId b)) needed) (Modules.renamedBindings builtin)
      values = map (Dependency.boundValue symbols) bindings
      references =
        append
          (concatMap (compose classNames (R.namedClass name)) classes)
          ( append
              (concatMap (compose instanceNames (R.namedInstance name)) instances)
              (concatMap (\(name, annotation, body) -> name : append (maybe [] annotationNames annotation) (expressionNames body)) values)
          )
      expanded = addBound needed references
   in if Set.size needed == Set.size expanded
        then Modules.Renamed symbols (Modules.renamedDatatypes builtin) classes instances bindings Nothing
        else demandedBuiltin builtin expanded

-- Only declarations, not unknown nominal annotations or arbitrary basenames,
-- receive these local identities. Their references use the same explicit map.
collisionNames :: Set String -> String -> [String] -> Map String String
collisionNames used prefix originals =
  fst
    ( foldl
        ( \(mapping, index) original -> case Modules.chooseName used prefix index of
            (fresh, next) -> (M.insert compareString original fresh mapping, next)
        )
        (M.empty, 0)
        originals
    )

localTypeName (Scope _ _ _ _ _ _ renames _) name = renamedLocal renames name

localConstructorName (Scope _ _ _ _ _ _ _ renames) name = do
  source <- sourceReference name
  renamedLocal renames source

-- These parser markers preserve source constructor lookup rather than the
-- direct-AST Boolean literal identity. They are not trusted builtin hooks.
sourceReference name =
  if eqString name "$MLF.Source.True"
    then changed "True"
    else
      if eqString name "$MLF.Source.False"
        then changed "False"
        else unchanged name

renamedLocal renames name = case M.lookup compareString name renames of
  Nothing -> unchanged name
  Just renamed -> changed renamed

facadeName _ name =
  let prefix = "MLF.Primitive."
      width = stringLength prefix
   in if Lexer.textStartsAt name 0 prefix
        then stringSlice name width (stringLength name - width)
        else name

facadeEntity scope space name =
  if implicitScope scope
    then case Set.toList (Modules.lookupEntities space (facadeName scope name) (scopeInterface scope)) of
      [entity] -> Just entity
      _ -> Nothing
    else Nothing

trustedMethod scope name =
  case Modules.trustedPrimitiveTerm name of
    Just entity -> do expression <- checked (Modules.resolveVariable (scopeNames scope) entity); changed expression
    Nothing -> do
      -- A host can expose Show only through a qualifier. Its generated
      -- showsPrec default still calls the exact Show.show method.
      let env = scopeInterface scope
          showMethod = Modules.Entity "MLF.Primitive" "show" (Modules.Method "Show")
      entity <-
        if eqString name "show" && Set.null (Modules.lookupEntities Modules.Terms name env) && Set.member Modules.compareEntity showMethod (Modules.sourceMethodVisible env)
          then unchanged showMethod
          else checked (Modules.lookupEntity Modules.Terms name env)
      case Modules.role entity of
        Modules.Method _ ->
          if eqString (Modules.owner entity) "MLF.Primitive"
            then do expression <- checked (Modules.resolveVariable (scopeNames scope) entity); changed expression
            else reject ("unrecognized compiler-generated method: " ++ name)
        _ -> reject ("unrecognized compiler-generated method: " ++ name)

variable :: Scope -> Set String -> String -> Rewrite SExpr
variable scope bound name =
  if eqString name "$MLF.Stack.callStack"
    then changed (SVar name)
    else
      if Lexer.textStartsAt name 0 "$MLF.Primitive."
        then trustedMethod scope (stringSlice name 15 (stringLength name - 15))
        else
          if Lexer.textStartsAt name 0 "$MLF.Infix."
            then do value <- variable scope bound (stringSlice name 11 (stringLength name - 11)); changed value
            else
              if hasName name bound
                then unchanged (SVar name)
                else case facadeEntity scope Modules.Terms name of
                  Nothing ->
                    -- A hidden selector must not fall through as a raw primitive.
                    if mlfScope scope || eqString name "showsPrec"
                      then reject ("name is not in scope: " ++ name)
                      else
                        -- Keep the intentional low-level primitive fallback of direct ASTs.
                        -- Ordinary facade values/methods must not reach that fallback merely
                        -- because a primitive happens to share their spelling (pure/bind).
                        case Set.toList (Modules.lookupEntities Modules.Terms (facadeName scope name) (scopeInterface scope)) of
                          [entity] -> case Modules.role entity of
                            Modules.Value -> reject ("standalone facade value is not in scope without implicit Prelude: " ++ name)
                            Modules.Method _ -> reject ("standalone facade method is not in scope without implicit Prelude: " ++ name)
                            _ -> unchanged (SVar name)
                          _ -> case Modules.components name of
                            qualifier : _ : _ ->
                              if D.identifier U.isUpper qualifier
                                then reject ("name is not in scope: " ++ name)
                                else unchanged (SVar name)
                            _ -> unchanged (SVar name)
                  Just entity -> case Modules.role entity of
                    Modules.Primitive _ ->
                      if eqString name (Modules.spelling entity)
                        then unchanged (SVar name)
                        else do value <- checked (Modules.resolveVariable (scopeNames scope) entity); changed value
                    _ -> do value <- checked (Modules.resolveVariable (scopeNames scope) entity); changed value

constructor scope input = do
  name <- sourceReference input
  constructorName scope name

constructorName scope name =
  case Modules.trustedPrimitiveConstructor name of
    Just entity -> do value <- checked (Modules.resolveConstructor (scopeNames scope) entity); changed value
    Nothing ->
      if hasName name (localTerms scope)
        then do renamed <- localConstructorName scope name; unchanged (SConstructor renamed)
        else
          if D.sourceBuiltinConstructor name
            then unchanged (SConstructor name)
            else case facadeEntity scope Modules.Terms name of
              Nothing -> if mlfScope scope then reject ("constructor is not in scope: " ++ name) else unchanged (SConstructor name)
              Just entity -> do value <- checked (Modules.resolveConstructor (scopeNames scope) entity); changed value

typeName scope input = do
  name <- sourceReference input
  resolvedTypeName scope name

resolvedTypeName scope name =
  case Modules.trustedPrimitiveType name of
    Just entity -> do renamed <- checked (Modules.bindingSpelling (scopeNames scope) entity); changed renamed
    Nothing ->
      if hasName name (localTypes scope)
        then localTypeName scope name
        else
          if D.sourceBuiltinType name
            then unchanged name
            else case facadeEntity scope Modules.Types name of
              Nothing -> unavailableType scope name
              Just entity ->
                if Modules.isRole Modules.Class entity || Modules.isRole Modules.ManagedConstraint entity
                  then reject ("class used as a type constructor: " ++ name)
                  else do
                    renamed <- checked (Modules.bindingSpelling (scopeNames scope) entity)
                    if eqString name renamed then unchanged name else changed renamed

unavailableType scope name =
  if mlfScope scope then reject ("name is not in scope: " ++ name) else unchanged name

predicateName scope name =
  case Modules.trustedPrimitiveClass name of
    Just entity -> do
      renamed <- checked (Modules.bindingSpelling (scopeNames scope) entity)
      changed renamed
    Nothing ->
      case Modules.derivingClassName name of
        Just raw ->
          case facadeEntity scope Modules.Types raw of
            Nothing -> unavailableType scope raw
            Just entity ->
              if Modules.isRole Modules.Class entity
                && eqString (Modules.owner entity) "MLF.Primitive"
                && elem eqString (Modules.spelling entity) ["Eq", "Ord", "Show"]
                then do renamed <- checked (Modules.bindingSpelling (scopeNames scope) entity); changed renamed
                else reject ("deriving only supports MLF.Primitive Eq, Ord, and Show: " ++ raw)
        Nothing ->
          if hasName name (localTypes scope)
            then localTypeName scope name
            else case facadeEntity scope Modules.Types name of
              Nothing -> unavailableType scope name
              Just entity ->
                if Modules.isRole Modules.Class entity || Modules.isRole Modules.ManagedConstraint entity
                  then do renamed <- checked (Modules.bindingSpelling (scopeNames scope) entity); changed renamed
                  else reject ("not a class: " ++ name)

rewriteList :: forall a b. (a -> Rewrite b) -> [a] -> Rewrite [b]
rewriteList rewrite items =
  let loop used acc remaining = case remaining of
        [] -> Right (used, reverse acc)
        x : more -> case rewrite x of
          Rewrite result -> do
            (usedHere, value) <- result
            let used' = used || usedHere
                acc' = value : acc
            seq used' (seq acc' (loop used' acc' more))
   in Rewrite (loop False [] items)

rewriteType :: Scope -> SType -> Rewrite SType
rewriteType scope ty = case ty of
  SCon name arguments -> do name' <- typeName scope name; arguments' <- rewriteList (rewriteType scope) arguments; unchanged (SCon name' arguments')
  SArrow a b -> do a' <- rewriteType scope a; b' <- rewriteType scope b; unchanged (SArrow a' b')
  STypeApp _ _ -> case D.collectSTypeSpine ty [] of
    (hd, args) -> do
      hd' <- rewriteType scope hd
      args' <- rewriteList (rewriteType scope) args
      unchanged (foldlStrict STypeApp hd' args')
  SForall flag name bound body -> do bound' <- rewriteType scope bound; body' <- rewriteType scope body; unchanged (SForall flag name bound' body')
  SQualified predicates body -> do predicates' <- rewriteList (rewritePredicate scope) predicates; body' <- rewriteType scope body; unchanged (SQualified predicates' body')
  _ -> unchanged ty

rewritePredicate :: Scope -> SPredicate -> Rewrite SPredicate
rewritePredicate scope pred = case pred of
  SPredicate name arguments ->
    if Modules.isDerivedMarker pred
      then do args <- rewriteList (rewriteType scope) arguments; changed (SPredicate name args)
      else do
        name' <- predicateName scope name
        arguments' <- rewriteList (rewriteType scope) arguments
        unchanged (SPredicate name' arguments')
  SQuantifiedPredicate vars ctx name arguments -> do
    checked (checkQuantifiedWidth vars ctx)
    ctx' <- rewriteList (rewritePredicate scope) ctx
    name' <- predicateName scope name
    arguments' <- rewriteList (rewriteType scope) arguments
    unchanged (SQuantifiedPredicate vars ctx' name' arguments')

rewriteAnnotation :: Scope -> SAnnotation -> Rewrite SAnnotation
rewriteAnnotation scope (SAnnotation variables ty) = do ty' <- rewriteType scope ty; unchanged (SAnnotation variables ty')

rewriteOptionalAnnotation :: Scope -> Maybe SAnnotation -> Rewrite (Maybe SAnnotation)
rewriteOptionalAnnotation scope annotation = case annotation of
  Nothing -> unchanged Nothing
  Just value -> do value' <- rewriteAnnotation scope value; unchanged (Just value')

rewriteField :: Scope -> Field -> Rewrite Field
rewriteField scope field = case field of
  Applied name arguments -> do name' <- typeName scope name; arguments' <- mapM (rewriteField scope) arguments; unchanged (Applied name' arguments')
  Function a b -> do a' <- rewriteField scope a; b' <- rewriteField scope b; unchanged (Function a' b')
  Application f a -> do f' <- rewriteField scope f; a' <- rewriteField scope a; unchanged (Application f' a')
  Quantified name kind body -> do body' <- rewriteField scope body; unchanged (Quantified name kind body')
  _ -> unchanged field

rewriteDatatype :: Scope -> DataDecl -> Rewrite DataDecl
rewriteDatatype scope declaration = do
  constructors <-
    mapM
      ( \(ConstructorDecl name fields) -> do
          fields' <- mapM (rewriteField scope) fields
          name' <- localConstructorName scope name
          unchanged (ConstructorDecl name' fields')
      )
      (D.datatypeConstructors declaration)
  case declaration of
    DataDecl name variables _ -> do name' <- localTypeName scope name; unchanged (DataDecl name' variables constructors)
    DataDeclK name variables _ -> do name' <- localTypeName scope name; unchanged (DataDeclK name' variables constructors)

rewriteClass :: Scope -> SClassDecl -> Rewrite SClassDecl
rewriteClass scope (SClassDecl name variables supers methods) = do
  supers' <- rewriteList (rewritePredicate scope) supers
  methods' <- mapM (\(method, ty) -> do ty' <- rewriteType scope ty; unchanged (method, ty')) methods
  name' <- localTypeName scope name
  unchanged (SClassDecl name' variables supers' methods')

rewriteInstance :: Scope -> SInstanceDecl -> Rewrite SInstanceDecl
rewriteInstance scope (SInstanceDecl variables context name head methods) = do
  context' <- rewriteList (rewritePredicate scope) context
  name' <- predicateName scope name
  head' <- rewriteList (rewriteType scope) head
  let derivedPrimitive = isJust (Modules.trustedPrimitiveClass name) || isJust (Modules.derivingClassName name)
  methods' <- case case Modules.trustedPrimitiveClass name of
    Just entity -> Just entity
    Nothing -> case Modules.derivingClassName name of
      Just raw -> facadeEntity scope Modules.Types raw
      Nothing -> if hasName name (localTypes scope) then Nothing else facadeEntity scope Modules.Types name of
    Just entity ->
      if Modules.isRole Modules.Class entity
        then do
          when
            ( not derivedPrimitive
                && eqString (Modules.owner entity) "MLF.Primitive"
                && eqString (Modules.spelling entity) "Show"
                && any (\m -> eqString (fst m) "showsPrec") methods
                && not (Set.member Modules.compareEntity Modules.showsPrecEntity (Modules.sourceMethodVisible (scopeInterface scope)))
            )
            (reject "instance method is not visible: showsPrec")
          defaults <- if isJust (Surface.viaType context) then unchanged [] else checked (Prelude.standardDefaults (Modules.spelling entity) methods)
          mapM
            ( \(method, body) -> do
                method' <-
                  checked
                    ( Modules.bindingSpelling
                        (scopeNames scope)
                        (Modules.Entity (Modules.owner entity) method (Modules.Method (Modules.spelling entity)))
                    )
                body' <- rewriteExpr scope (localTerms scope) body
                unchanged (method', body')
            )
            defaults
        else reject ("not a class: " ++ name)
    Nothing -> mapM (\(method, body) -> do body' <- rewriteExpr scope (localTerms scope) body; unchanged (method, body')) methods
  unchanged (SInstanceDecl variables context' name' head' methods')

rewriteProgram :: Scope -> SProgram -> Rewrite SProgram
rewriteProgram scope program = case Prelude.programParts program of
  (datatypes, classes, instances, body) -> do
    datatypes' <- mapM (rewriteDatatype scope) datatypes
    classes' <- mapM (rewriteClass scope) classes
    instances' <- mapM (rewriteInstance scope) instances
    body' <- rewriteExpr scope (localTerms scope) body
    case program of
      SProgram _ _ -> unchanged (SProgram datatypes' body')
      SClassProgram _ _ _ _ -> unchanged (SClassProgram datatypes' classes' instances' body')

rewriteExpr :: Scope -> Set String -> SExpr -> Rewrite SExpr
rewriteExpr scope bound expression = case expression of
  SVar name -> variable scope bound name
  SDeclScope ids b -> case (ids, b) of
    ([_], SLam name annotation body) -> do
      annotation' <- rewriteOptionalAnnotation scope annotation
      body' <- rewriteExpr scope bound body
      unchanged (SDeclScope ids (SLam name annotation' body'))
    ([_], SLet name value body) -> do
      value' <- rewriteExpr scope bound value
      body' <- rewriteExpr scope bound body
      unchanged (SDeclScope ids (SLet name value' body'))
    (_, SLetRec definitions body) ->
      if length ids == length definitions
        then do
          definitions' <- mapM (rewriteDefinition scope bound) definitions
          body' <- rewriteExpr scope bound body
          unchanged (SDeclScope ids (SLetRec definitions' body'))
        else do next <- rewriteExpr scope bound b; unchanged (SDeclScope ids next)
    _ -> do next <- rewriteExpr scope bound b; unchanged (SDeclScope ids next)
  SGivenScope names b -> do next <- rewriteExpr scope bound b; unchanged (SGivenScope names next)
  SConstructor name -> constructor scope name
  SLam name annotation body -> do
    annotation' <- rewriteOptionalAnnotation scope annotation
    body' <- rewriteExpr scope (Set.insert compareString name bound) body
    unchanged (SLam name annotation' body')
  SLocalLambda binder annotation body -> do
    annotation' <- rewriteOptionalAnnotation scope annotation
    body' <- rewriteExpr scope bound body
    unchanged (SLocalLambda binder annotation' body')
  SBindDictionaries names body -> do
    rewritten <- rewriteExpr scope (addBound bound names) body
    unchanged (SBindDictionaries names rewritten)
  SApp f a -> do f' <- rewriteExpr scope bound f; a' <- rewriteExpr scope bound a; unchanged (SApp f' a')
  SLet name value body -> do
    value' <- rewriteExpr scope bound value
    body' <- rewriteExpr scope (Set.insert compareString name bound) body
    unchanged (SLet name value' body')
  SLocalLet binder value body -> do
    value' <- rewriteExpr scope bound value
    body' <- rewriteExpr scope bound body
    unchanged (SLocalLet binder value' body')
  SLocalRec definitions body -> do
    definitions' <-
      mapM
        ( \(binder, mode, rhs) -> do
            mode' <- rewriteRecursiveMode scope mode
            rhs' <- rewriteExpr scope bound rhs
            unchanged (binder, mode', rhs')
        )
        definitions
    body' <- rewriteExpr scope bound body
    unchanged (SLocalRec definitions' body')
  SAnn value annotation -> do value' <- rewriteExpr scope bound value; annotation' <- rewriteAnnotation scope annotation; unchanged (SAnn value' annotation')
  SSignature value annotation -> do value' <- rewriteExpr scope bound value; annotation' <- rewriteAnnotation scope annotation; unchanged (SSignature value' annotation')
  SCase value alternatives -> do
    value' <- rewriteExpr scope bound value
    alternatives' <-
      mapM
        ( \(SAlternative pattern body) -> do
            pattern' <- rewritePattern scope bound pattern
            body' <- rewriteExpr scope (addBound bound (Surface.lexicalPatternVariables pattern)) body
            unchanged (SAlternative pattern' body')
        )
        alternatives
    unchanged (SCase value' alternatives')
  SEquations rows -> do
    rows' <-
      mapM
        ( \(patterns, body) -> do
            patterns' <- mapM (rewritePattern scope bound) patterns
            body' <- rewriteExpr scope (addBound bound (concatMap Surface.lexicalPatternVariables patterns)) body
            unchanged (patterns', body')
        )
        rows
    unchanged (SEquations rows')
  SLetRec definitions body -> do
    let bound' = addBound bound (map (\(name, _, _) -> name) definitions)
    definitions' <- mapM (rewriteDefinition scope bound') definitions
    body' <- rewriteExpr scope bound' body
    unchanged (SLetRec definitions' body')
  SDo _ _ -> rewriteExpr scope bound (Desugar.desugarDo expression)
  SChecked ty value -> do ty' <- rewriteType scope ty; value' <- rewriteExpr scope bound value; unchanged (SChecked ty' value')
  SSourceDefinition body -> do
    body' <- rewriteExpr scope bound body
    unchanged (SSourceDefinition body')
  SCallSite display location body -> do
    body' <- rewriteExpr scope bound body
    unchanged
      ( if eqString display "an expression type signature" && not (Modules.managedAnnotation body')
          then body'
          else SCallSite display location body'
      )
  SSharedBind pattern action continuation binding failure -> do
    pattern' <- rewritePattern scope bound pattern
    action' <- rewriteExpr scope bound action
    continuation' <- rewriteExpr scope (addBound bound (Surface.lexicalPatternVariables pattern)) continuation
    binding' <- rewriteExpr scope bound binding
    failure' <- rewriteExpr scope bound failure
    unchanged (SSharedBind pattern' action' continuation' binding' failure')
  SGuard cond body fallback -> do
    cond' <-
      if isUnshadowedPrimitiveOtherwise scope bound cond
        then changed (SBoolLit True)
        else rewriteExpr scope bound cond
    body' <- rewriteExpr scope bound body
    fallback' <- rewriteExpr scope bound fallback
    unchanged (SGuard cond' body' fallback')
  SGuardFail -> unchanged SGuardFail
  SInfixChain _ _ -> reject "infix chains must be resolved before standalone compilation"
  SLeftSection _ _ -> reject "operator sections must be resolved before standalone compilation"
  SRightSection _ _ -> reject "operator sections must be resolved before standalone compilation"
  SUnaryNeg _ -> reject "unary negation must be resolved before standalone compilation"
  SRecordConstruct _ _ -> reject "record construction must be lowered before standalone compilation"
  SRecordUpdate _ _ -> reject "record update must be lowered before standalone compilation"
  SFixityScope _ _ -> reject "local fixity scopes must be resolved before standalone compilation"
  _ -> unchanged expression

stripGuardCallSite :: SExpr -> SExpr
stripGuardCallSite expr = case expr of
  SCallSite _ _ inner -> stripGuardCallSite inner
  _ -> expr

isUnshadowedPrimitiveOtherwise :: Scope -> Set String -> SExpr -> Bool
isUnshadowedPrimitiveOtherwise scope bound cond = case stripGuardCallSite cond of
  SVar name ->
    if hasName name bound || hasName name (localTerms scope)
      then False
      else case facadeEntity scope Modules.Terms name of
        Just entity ->
          eqString (Modules.owner entity) "MLF.Primitive"
            && eqString (Modules.spelling entity) "otherwise"
            && Modules.isRole Modules.Value entity
        Nothing -> False
  _ -> False

rewriteRecursiveMode :: Scope -> RecursiveMode -> Rewrite RecursiveMode
rewriteRecursiveMode scope mode = case mode of
  InferRecursive -> unchanged InferRecursive
  CheckRecursive annotation -> do
    annotation' <- rewriteAnnotation scope annotation
    unchanged (CheckRecursive annotation')

rewriteDefinition :: Scope -> Set String -> (String, RecursiveMode, SExpr) -> Rewrite (String, RecursiveMode, SExpr)
rewriteDefinition scope bound (name, mode, body) = do
  mode' <- rewriteRecursiveMode scope mode
  body' <- rewriteExpr scope bound body
  unchanged (name, mode', body')

rewritePattern :: Scope -> Set String -> SPattern -> Rewrite SPattern
rewritePattern scope bound pattern = case pattern of
  SConstructorPattern name variables -> do
    value <- constructor scope name
    case value of
      SConstructor name' -> unchanged (SConstructorPattern name' variables)
      SBoolLit boolean ->
        if null variables
          then unchanged (SBoolPattern boolean)
          else reject ("not a constructor pattern: " ++ name)
      _ -> reject ("not a constructor pattern: " ++ name)
  SAnnotatedPattern name annotation -> do annotation' <- rewriteAnnotation scope annotation; unchanged (SAnnotatedPattern name annotation')
  SNestedPattern name patterns -> do
    patterns' <- mapM (rewritePattern scope bound) patterns
    value <- constructor scope name
    case value of
      SConstructor name' -> unchanged (SNestedPattern name' patterns')
      _ -> reject ("not a constructor pattern: " ++ name)
  SLocalConstructorPattern name variables -> do
    value <- constructor scope name
    case value of
      SConstructor name' -> unchanged (SLocalConstructorPattern name' variables)
      SBoolLit boolean ->
        if null variables
          then unchanged (SBoolPattern boolean)
          else reject ("not a constructor pattern: " ++ name)
      _ -> reject ("not a constructor pattern: " ++ name)
  SLocalAnnotatedPattern binder annotation -> do annotation' <- rewriteAnnotation scope annotation; unchanged (SLocalAnnotatedPattern binder annotation')
  SLocalAsPattern binder inner -> do inner' <- rewritePattern scope bound inner; unchanged (SLocalAsPattern binder inner')
  SAsPattern name inner -> do inner' <- rewritePattern scope bound inner; unchanged (SAsPattern name inner')
  SLazyPattern inner -> do inner' <- rewritePattern scope bound inner; unchanged (SLazyPattern inner')
  SOverloadedStringPattern text equality conversion -> do
    equality' <- patternMethod scope bound equality
    conversion' <- patternMethod scope bound conversion
    unchanged (SOverloadedStringPattern text equality' conversion')
  SInfixPatternChain _ _ -> reject "infix pattern chains must be resolved before standalone compilation"
  SRecordPattern _ _ -> reject "record patterns must be lowered before standalone compilation"
  _ -> unchanged pattern

patternMethod :: Scope -> Set String -> String -> Rewrite String
patternMethod scope bound name = do
  value <- variable scope bound name
  case value of { SVar renamed -> unchanged renamed; _ -> reject "string-pattern evidence must be a named class method" }

-- Allocation sees names in every namespace, including bound/abstract type
-- annotations. Expression-only free-name inventories are insufficient here.
programNames :: SProgram -> [String]
programNames program = case Prelude.programParts program of
  (datatypes, classes, instances, body) ->
    concat
      [concatMap datatypeNames datatypes, concatMap classNames classes, concatMap instanceNames instances, expressionNames body]

typeNames :: SType -> [String]
typeNames ty = case ty of
  STVar name -> [name]
  SCon name arguments -> name : concatMap typeNames arguments
  SArrow a b -> append (typeNames a) (typeNames b)
  STypeApp _ _ -> case D.collectSTypeSpine ty [] of
    (hd, args) -> append (typeNames hd) (concatMap typeNames args)
  SForall _ name bound body -> name : append (typeNames bound) (typeNames body)
  SQualified predicates body -> append (concatMap predicateNames predicates) (typeNames body)
  _ -> []

predicateNames :: SPredicate -> [String]
predicateNames pred = case pred of
  SPredicate name arguments -> name : concatMap typeNames arguments
  SQuantifiedPredicate vars ctx name arguments ->
    append
      (map fst vars)
      (name : append (concatMap predicateNames ctx) (concatMap typeNames arguments))

annotationNames :: SAnnotation -> [String]
annotationNames (SAnnotation variables ty) = append variables (typeNames ty)

fieldNames :: Field -> [String]
fieldNames field = case field of
  Parameter name -> [name]
  Applied name fields -> name : concatMap fieldNames fields
  Function a b -> append (fieldNames a) (fieldNames b)
  Application f a -> append (fieldNames f) (fieldNames a)
  Quantified name _ body -> name : fieldNames body

datatypeNames :: DataDecl -> [String]
datatypeNames declaration =
  D.datatypeName declaration
    : append
      (map fst (D.datatypeBinders declaration))
      (concatMap (\(ConstructorDecl name fields) -> name : concatMap fieldNames fields) (D.datatypeConstructors declaration))

classNames :: SClassDecl -> [String]
classNames (SClassDecl name variables supers methods) =
  name
    : append
      (map fst variables)
      ( append
          (concatMap predicateNames supers)
          (concatMap (\(method, ty) -> method : typeNames ty) methods)
      )

instanceNames :: SInstanceDecl -> [String]
instanceNames (SInstanceDecl variables context name head methods) =
  name
    : append
      (map fst variables)
      ( append
          (concatMap predicateNames context)
          (append (concatMap typeNames head) (concatMap (\(method, body) -> method : expressionNames body) methods))
      )

patternNames :: SPattern -> [String]
patternNames pattern = case pattern of
  SLocalConstructorPattern name variables -> name : map binderSpelling (catMaybes variables)
  SLocalVariablePattern binder -> [binderSpelling binder]
  SLocalAnnotatedPattern binder annotation -> binderSpelling binder : annotationNames annotation
  SLocalAsPattern binder inner -> binderSpelling binder : patternNames inner
  SConstructorPattern name variables -> name : concatMap (maybe [] (\n -> [n])) variables
  SDefaultPattern variable -> maybe [] (\n -> [n]) variable
  SNestedPattern name patterns -> name : concatMap patternNames patterns
  SAnnotatedPattern name annotation -> name : annotationNames annotation
  SOverloadedStringPattern _ equality conversion -> [equality, conversion]
  SIndexedStringPattern _ eq from -> [termRefName eq, termRefName from]
  SAsPattern name inner -> name : patternNames inner
  SLazyPattern inner -> patternNames inner
  SInfixPatternChain first rest ->
    append (patternNames first) (concatMap (\(op, p) -> op : patternNames p) rest)
  SRecordPattern con fields ->
    con : concatMap (\(f, p) -> f : patternNames p) fields
  _ -> []

expressionNames :: SExpr -> [String]
expressionNames expression = case expression of
  SVar name -> [name]
  SLocalLambda binder annotation body -> binderSpelling binder : append (maybe [] annotationNames annotation) (expressionNames body)
  SLocalLet binder rhs body -> binderSpelling binder : append (expressionNames rhs) (expressionNames body)
  SLocalRec definitions body -> append (concatMap (\(binder, mode, rhs) -> binderSpelling binder : append (recursiveModeNames mode) (expressionNames rhs)) definitions) (expressionNames body)
  SLocalUse binder -> [binderSpelling binder]
  SGlobal _ name -> [name]
  SDeclScope _ b -> expressionNames b
  SGivenScope names body -> append names (expressionNames body)
  SWantedScope n env -> expressionNames (SWantedRefs n (wantedScopeRefs [] env))
  SWantedRefs n candidates -> n : map (compose termRefName snd) candidates
  SConstructor name -> [name]
  SLam name annotation body -> name : append (maybe [] annotationNames annotation) (expressionNames body)
  SBindDictionaries names body -> append names (expressionNames body)
  SApp f a -> append (expressionNames f) (expressionNames a)
  SLet name value body -> name : append (expressionNames value) (expressionNames body)
  SAnn value annotation -> append (expressionNames value) (annotationNames annotation)
  SSignature value annotation -> append (expressionNames value) (annotationNames annotation)
  SCase value alternatives ->
    append
      (expressionNames value)
      (concatMap (\(SAlternative pattern body) -> append (patternNames pattern) (expressionNames body)) alternatives)
  SEquations rows -> concatMap (\(patterns, body) -> append (concatMap patternNames patterns) (expressionNames body)) rows
  SLetRec definitions body -> append (concatMap definitionNames definitions) (expressionNames body)
  SDo statements result -> append (concatMap statementNames statements) (expressionNames result)
  SWanted dictionary candidates -> dictionary : map snd candidates
  SChecked ty value -> append (typeNames ty) (expressionNames value)
  SSourceDefinition body -> expressionNames body
  SCallSite _ _ body -> expressionNames body
  SSharedBind pattern action continuation binding failure ->
    append
      (patternNames pattern)
      (concatMap expressionNames [action, continuation, binding, failure])
  SInfixChain first items ->
    append (expressionNames first) (concatMap (\(SInfixItem op _ _, rhs) -> op : expressionNames rhs) items)
  SLeftSection e (SInfixItem op _ _) -> op : expressionNames e
  SRightSection (SInfixItem op _ _) e -> op : expressionNames e
  SUnaryNeg e -> expressionNames e
  SRecordConstruct con fields ->
    con : concatMap (\(f, e) -> f : expressionNames e) fields
  SRecordUpdate e fields ->
    append (expressionNames e) (concatMap (\(f, v) -> f : expressionNames v) fields)
  SGuard cond body fallback -> append (expressionNames cond) (append (expressionNames body) (expressionNames fallback))
  SGuardFail -> []
  SFixityScope _ body -> expressionNames body
  _ -> []

recursiveModeNames :: RecursiveMode -> [String]
recursiveModeNames mode = case mode of
  InferRecursive -> []
  CheckRecursive annotation -> annotationNames annotation

definitionNames :: (String, RecursiveMode, SExpr) -> [String]
definitionNames (name, mode, body) = name : append (recursiveModeNames mode) (expressionNames body)

statementNames :: SStatement -> [String]
statementNames statement = case statement of
  SDoBind pattern value -> append (patternNames pattern) (expressionNames value)
  SDoThen value -> expressionNames value
  SDoLet name annotation value -> name : append (maybe [] annotationNames annotation) (expressionNames value)
  SDoLetRec definitions -> concatMap definitionNames definitions
