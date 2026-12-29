-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.BuiltinPreludeContext
  ( RawPrelude (..),
    PreparedPrelude,
    prepareFresh,
    checkCompilerPrelude,
    inputIdentity,
    rawTerm,
    preparedRaw,
    prepareObject,
    interface,
    linked,
    finishLinked,
    names,
    environment,
    sourceValues,
    protectedNames,
    contracts,
    sourceExternals,
  )
where

import qualified Bootstrap.Classes as Classes
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.Data as D
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as S
import qualified Bootstrap.SourceEquality as SourceEquality
import qualified Bootstrap.SourceInference as Source
import Bootstrap.Std
import Bootstrap.Types
import qualified Bootstrap.X.Checked as Checked
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as T
import MLF.Primitive

-- RawPrelude is compiler-owned generated source data, not a serialized object
-- format. Ordinary .mlfco loading still uses the complete Artifact admission.
-- Its source identity is verified against fresh preparation by the build;
-- the running compiler additionally checks its entire closed target term.
data RawPrelude
  = RawPrelude
      String
      Int
      Artifact.CrateInterface
      XTerm
      (Map String (XName, XType))
      Int
      Modules.Names
      Modules.Interface
      (Set String)
      (Set String)
      (Map String Source.SourceContract)
      [SourceModule]

data PreparedPrelude = PreparedPrelude RawPrelude Checked.CheckedTerm Artifact.FragmentState

inputIdentity (RawPrelude identity _ _ _ _ _ _ _ _ _ _ _) = identity

rawTerm (RawPrelude _ _ _ term _ _ _ _ _ _ _ _) = term

preparedRaw (PreparedPrelude raw _ _) = raw

interface (PreparedPrelude (RawPrelude _ _ iface _ _ _ _ _ _ _ _ _) _ _) = iface

linked (PreparedPrelude _ _ state) = state

-- All Prelude declarations have already passed the independent check above.
-- Retain only the transitive dependencies used by this linked continuation,
-- then independently check the complete retained term. Untrusted objects
-- never enter this fixed-literal path, and their ordinary admission is intact.
finishLinked (PreparedPrelude _ _ initial) state entry =
  case finishSelectedPrelude initial state entry of
    Right result -> Right result
    Left _ -> Artifact.finishLinkedState state entry

finishSelectedPrelude initial state entry = do
  let count = length (Artifact.fragmentBodies state) - length (Artifact.fragmentBodies initial)
  ensure (count >= 0) "prepared link lost its initial spine"
  body <-
    foldEither
      (\rest declarations -> Separate.graft declarations rest)
      entry
      (take count (Artifact.fragmentBodies state))
  -- checkCompilerPrelude established that every Prelude binder is below
  -- this serial. Higher identities in the user continuation cannot select
  -- a declaration from the prepared spine.
  let serial = Artifact.fragmentSerial initial
      preludeRead name = if X.nameId name < serial then S.singleton name else S.empty
  selected <-
    foldEither
      ( \rest declarations -> do
          chosen <- selectPreludeSpine (Artifact.variableReadsWith preludeRead rest) declarations
          Separate.graft (snd chosen) rest
      )
      body
      (Artifact.fragmentBodies initial)
  Checked.check (XWithData (Artifact.fragmentData state) selected)

selectPreludeSpine :: Set XName -> XTerm -> Either String (Set XName, XTerm)
selectPreludeSpine needed source = case source of
  XLet name rhs rest -> do
    tail <- selectPreludeSpine needed rest
    if S.member X.compareName name (fst tail)
      then
        Right
          ( S.union
              X.compareName
              (S.delete X.compareName name (fst tail))
              (Artifact.declarationVariableReads rhs),
            XLet name rhs (snd tail)
          )
      else Right tail
  XLetRec definitions rest -> do
    tail <- selectPreludeSpine needed rest
    let names = map (\(name, _, _) -> name) definitions
    if any (\name -> S.member X.compareName name (fst tail)) names
      then
        Right
          ( S.difference
              X.compareName
              (S.unions X.compareName (fst tail : map (\(_, _, rhs) -> Artifact.declarationVariableReads rhs) definitions))
              (S.fromList X.compareName names),
            XLetRec definitions (snd tail)
          )
      else Right tail
  XConstructor "()" [] -> Right (needed, source)
  _ -> Left "prepared Prelude is not a declaration spine"

names (PreparedPrelude (RawPrelude _ _ _ _ _ _ value _ _ _ _ _) _ _) = value

environment (PreparedPrelude (RawPrelude _ _ _ _ _ _ _ value _ _ _ _) _ _) = value

sourceValues (PreparedPrelude (RawPrelude _ _ _ _ _ _ _ _ value _ _ _) _ _) = value

protectedNames (PreparedPrelude (RawPrelude _ _ _ _ _ _ _ _ _ value _ _) _ _) = value

contracts (PreparedPrelude (RawPrelude _ _ _ _ _ _ _ _ _ _ value _) _ _) = value

-- This entry is for the fixed compiler literal only. It creates no unchecked
-- CheckedTerm and does not replace the untrusted artifact loading APIs.
checkCompilerPrelude raw = case raw of
  RawPrelude identity primitiveCount iface term available serial storedNames storedEnv storedValues storedProtected storedContracts witnesses -> do
    ensure (stringLength identity > 0) "prepared Prelude lacks a source identity"
    ensure (primitiveCount == length P.allPrimitives) "prepared Prelude primitive ABI is stale"
    ensure
      (eqString (Artifact.crateId iface) Artifact.builtinCrateIdentity)
      "prepared Prelude builtin interface is stale"
    ensure
      (eqList SourceEquality.eqSourceModule witnesses canonicalSources)
      "prepared Prelude canonical source witness is stale"
    metadata <- prepareMetadata iface
    case metadata of
      Metadata expectedNames expectedEnv expectedValues expectedProtected expectedContracts -> do
        ensure (sameNames storedNames expectedNames) "prepared Prelude source names are inconsistent"
        ensure (sameEnvironment storedEnv expectedEnv) "prepared Prelude source environment is inconsistent"
        ensure (sameSet eqString storedValues expectedValues) "prepared Prelude source value inventory is inconsistent"
        ensure (sameSet eqString storedProtected expectedProtected) "prepared Prelude protected inventory is inconsistent"
        ensure
          (sameMap eqString sameContract storedContracts expectedContracts)
          "prepared Prelude source contracts are inconsistent"
    checked <- Checked.check term
    ensure
      (T.alphaEq (Checked.typeOf checked) (XCon "()" []))
      "prepared Prelude is not a closed declaration spine"
    inventory <- Checked.declarationBindings checked
    let inferred = M.fromList X.compareName inventory
        signatures = M.fromList compareString (Artifact.crateBindings iface)
    ensure
      (eqList eqString (M.keys available) (M.keys signatures))
      "prepared Prelude exported inventory mismatch"
    traverseEither
      ( \(key, (name, expected)) -> do
          declared <- case M.lookup X.compareName name inferred of
            Nothing -> Left ("prepared Prelude export is not a checked binder: " ++ key)
            Just ty -> Right ty
          target <- case M.lookup compareString key signatures of
            Nothing -> Left "prepared Prelude lost an exported contract"
            Just ty -> Right ty
          ensure
            (T.alphaEq declared expected && T.alphaEq declared target)
            ("prepared Prelude export contract mismatch: " ++ key)
      )
      (M.toList available)
    ensure
      (serial >= 0 && Separate.maximumTermIdentity (-1) term < serial)
      "prepared Prelude fresh serial overlaps its checked term"
    case term of
      XWithData declarations body ->
        Right
          ( PreparedPrelude
              raw
              checked
              (Artifact.FragmentState serial available [body] declarations S.empty)
          )
      _ -> Left "prepared Prelude is missing its datatype context"

sameEntity a b = Modules.compareEntity a b == 0

intrinsic entity = elem sameEntity entity Modules.sharedPrimitiveEntities

callStackEntity = Modules.Entity "MLF.Primitive" "callStack" Modules.Value

-- Generation always takes the ordinary fresh builtin route. This module
-- imports no generated constants, so regeneration cannot bootstrap from them.
prepareFresh identity = do
  object <- Artifact.builtinPrelude
  prepareObject identity object

prepareObjectV1 :: String -> Artifact.CrateObject -> Either String RawPrelude
prepareObjectV1 identity object = do
  let iface = Artifact.objectInterface object
  Artifact.validateInterface iface
  ensure
    (eqString (Artifact.crateId iface) Artifact.builtinCrateIdentity)
    "prepared Prelude is not the builtin crate"
  ensure
    (null (Artifact.crateDependencies iface) && eqString (Artifact.crateEntry iface) "")
    "prepared Prelude must have no dependencies or executable entry"
  let byName = Artifact.interfaceMap [iface]
  Artifact.validateDependencies byName iface
  Artifact.validateExportBoundary byName iface
  Artifact.validateLayouts [iface]
  let layouts =
        M.fromList
          compareString
          ( map
              (\d -> (D.datatypeName d, Artifact.datatypePart d))
              (Artifact.crateLoweredData iface)
          )
  linked <- Artifact.linkCrate byName layouts (Artifact.FragmentState 0 M.empty [] [] S.empty) object
  metadata <- prepareMetadata iface
  case metadata of
    Metadata names env sourceValues protectedNames contracts -> do
      body <-
        foldEither
          (\continuation declarations -> Separate.graft declarations continuation)
          (XConstructor "()" [])
          (Artifact.fragmentBodies linked)
      let raw =
            RawPrelude
              identity
              (length P.allPrimitives)
              iface
              (XWithData (Artifact.fragmentData linked) body)
              (Artifact.fragmentBindings linked)
              (Artifact.fragmentSerial linked)
              names
              env
              sourceValues
              protectedNames
              contracts
              canonicalSources
      checkCompilerPrelude raw
      Right raw

canonicalSources = [Modules.primitiveSource]

data Metadata
  = Metadata
      Modules.Names
      Modules.Interface
      (Set String)
      (Set String)
      (Map String Source.SourceContract)

prepareMetadata iface = do
  -- EXACT original standalone visible environment, not full crate exports.
  declared <- Modules.locals Modules.primitiveSource
  let env = Modules.union declared (Modules.interface Modules.sharedPrimitiveEntities)
      entities = S.toList (Modules.visible env)
      exports = concatMap snd (Artifact.crateExports iface)
      nameOf = Artifact.definitionName Artifact.builtinCrateIdentity
      names = Modules.Names (M.fromList Modules.compareEntity (map (\e -> (e, nameOf e)) entities))
      sourceValues =
        S.fromList
          compareString
          (map nameOf (filter (\e -> Modules.isRole Modules.Value e && not (sameEntity e callStackEntity)) entities))
      sourceData = Artifact.crateData iface
      loweredData = Artifact.crateLoweredData iface
      classes = Artifact.crateClasses iface
      protectedNames =
        S.fromList
          compareString
          ( append
              (map fst (Artifact.crateBindings iface))
              ( append
                  (map fst (Artifact.crateInstances iface))
                  ( append
                      ( concatMap
                          (\d -> D.datatypeName d : map D.constructorName (D.datatypeConstructors d))
                          (append sourceData loweredData)
                      )
                      (append (map Modules.className classes) (concatMap (\c -> map fst (Modules.classMethods c)) classes))
                  )
              )
          )
  -- Names follow the existing separate-lowering rule, never a displayed
  -- class spelling. Exact root-generated layout equality is checked again
  -- by mergeDeclaration after lowering, before the final independent check.
  traverseEither
    ( \klass ->
        ensure
          (elem eqString ("Dict_" ++ Modules.className klass) (map D.datatypeName loweredData))
          ("installed Prelude missing authenticated dictionary layout: " ++ Modules.className klass)
    )
    classes
  traverseEither
    ( \entity -> do
        ensure
          (intrinsic entity || Modules.isHiddenPrimitiveEntity entity || elem sameEntity entity exports)
          ("installed Prelude lacks exact visible Entity: " ++ Modules.label entity)
        case Modules.role entity of
          Modules.Value ->
            ensure
              ( sameEntity entity callStackEntity
                  || elem eqString (nameOf entity) (map fst (Artifact.crateBindings iface))
              )
              ("installed Prelude missing value signature: " ++ Modules.label entity)
          Modules.Class ->
            ensure
              (elem eqString (nameOf entity) (map Modules.className classes))
              ("installed Prelude missing class identity: " ++ Modules.label entity)
          Modules.Method _ ->
            ensure
              (elem eqString (nameOf entity) (concatMap (\c -> map fst (Modules.classMethods c)) classes))
              ("installed Prelude missing method identity: " ++ Modules.label entity)
          Modules.Datatype ->
            ensure
              (elem eqString (nameOf entity) (map D.datatypeName sourceData))
              ("installed Prelude missing datatype identity: " ++ Modules.label entity)
          Modules.Constructor _ ->
            ensure
              (elem eqString (nameOf entity) (concatMap (\d -> map D.constructorName (D.datatypeConstructors d)) sourceData))
              ("installed Prelude missing constructor identity: " ++ Modules.label entity)
          _ -> ensure (intrinsic entity) "unsupported installed Prelude intrinsic Entity"
    )
    entities
  contracts <- sourceContracts iface sourceValues
  Right (Metadata names (Modules.publicPrimitiveInterface env) sourceValues protectedNames contracts)

-- Preserve the canonical persistent-map shape as well as its entries. A
-- stale size field must not affect later union/balance operations.
sameMap eqKey eqValue first second = case (first, second) of
  (MapEmpty, MapEmpty) -> True
  (MapNode a k v l r, MapNode b k2 v2 l2 r2) ->
    a
      == b
      && eqKey k k2
      && eqValue v v2
      && sameMap eqKey eqValue l l2
      && sameMap eqKey eqValue r r2
  _ -> False

sameSet equal (Set first) (Set second) = sameMap equal (\_ _ -> True) first second

sameNames (Modules.Names first) (Modules.Names second) = sameMap sameEntity eqString first second

sameEnvironment (Modules.Interface first) (Modules.Interface second) =
  sameMap (\a b -> Modules.compareKey a b == 0) (sameSet sameEntity) first second

sameContract (Source.SourceContract ty classes protected) (Source.SourceContract other others flag) =
  T.alphaEq ty other && eqList eqString classes others && protected == flag

interfaceDictionaries iface =
  M.fromList
    compareString
    (map (\c -> ("Dict_" ++ Classes.className c, Classes.className c)) (Artifact.crateClasses iface))

sourceExternals iface sourceValues =
  let dictionaries = interfaceDictionaries iface
   in M.mapWithKey
        ( \name ty ->
            if S.member compareString name sourceValues
              then Separate.sourceScheme dictionaries ty
              else Separate.sourceSchemeIn M.empty False ty
        )
        (M.fromList compareString (Artifact.crateBindings iface))

-- These flags govern managed evidence contraction, not graph quantifier
-- rigidity. Carry complete source authority without invoking module-root
-- compaction or replacing ordinary whole-root wanted closure.
sourceContracts :: Artifact.CrateInterface -> Set String -> Either String (Map String Source.SourceContract)
sourceContracts iface sourceValues =
  let externals = sourceExternals iface sourceValues
      dictionaries = interfaceDictionaries iface
      protection = M.fromList compareString (Artifact.crateProtection iface)
   in mapEither
        (M.fromList compareString)
        ( traverseEither
            ( \(name, ty) -> do
                source <- case M.lookup compareString name externals of
                  Nothing -> Left "prepared source dependency lacks an import contract"
                  Just value -> Right value
                flag <- case M.lookup compareString name protection of
                  Nothing -> Left "prepared source dependency lacks protection authority"
                  Just value -> Right value
                classes <- if S.member compareString name sourceValues then Separate.checkedImportClasses dictionaries ty else Right []
                Right
                  ( name,
                    Source.SourceContract
                      ty
                      classes
                      (flag || Classes.managedType source || elem eqString Classes.callStackPredicate classes)
                  )
            )
            (Artifact.crateBindings iface)
        )

-- N7 marked Prelude preparation owns one actual-object admission operation.
-- Artifact's dedicated helper reserves BOTH prepareMetadata calls below:
-- the direct call and the independent checkCompilerPrelude reconstruction.
-- The marker is not carried as a semantic receipt or attached to RawPrelude.
prepareObject :: String -> Artifact.CrateObject -> Either String RawPrelude
prepareObject identity object =
  if Artifact.envelopeMarked object
    then prepareKnownPreludeObject identity object
    else prepareObjectV1 identity object

prepareKnownPreludeObject identity object = do
  let iface = Artifact.objectInterface object
  ensure
    (eqString (Artifact.crateId iface) Artifact.builtinCrateIdentity)
    "prepared Prelude is not the builtin crate"
  ensure
    (null (Artifact.crateDependencies iface) && eqString (Artifact.crateEntry iface) "")
    "prepared Prelude must have no dependencies or executable entry"
  linkedWithProof <-
    Artifact.linkKnownPreludeObjectWithSpine
      object
      (Artifact.FragmentState 0 M.empty [] [] S.empty, Left "ordinary crate linking has no composition receipt")
  let linked = fst linkedWithProof
  metadata <- prepareMetadata iface
  case metadata of
    Metadata names env sourceValues protectedNames contracts -> do
      body <-
        foldEither
          (\continuation declarations -> Separate.graft declarations continuation)
          (XConstructor "()" [])
          (Artifact.fragmentBodies linked)
      let raw =
            RawPrelude
              identity
              (length P.allPrimitives)
              iface
              (XWithData (Artifact.fragmentData linked) body)
              (Artifact.fragmentBindings linked)
              (Artifact.fragmentSerial linked)
              names
              env
              sourceValues
              protectedNames
              contracts
              canonicalSources
      checkCompilerPrelude raw
      Right raw
