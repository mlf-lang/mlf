-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.Crate where

import qualified Bootstrap.BuiltinPreludeContext as Builtin
import qualified Bootstrap.BuiltinPreludeLiteral as Literal
import qualified Bootstrap.Classes as Classes
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateQuery as Query
import qualified Bootstrap.Data as D
import qualified Bootstrap.Dependency as Dependency
import qualified Bootstrap.Host as Host
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.InferenceUnit as Inference
import qualified Bootstrap.Lexer as Lexer
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.NameEncoding as NameEncoding
import qualified Bootstrap.Parser as Parser
import qualified Bootstrap.Resolved as R
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as Set
import qualified Bootstrap.SourceInference as Source
import Bootstrap.Std
import qualified Bootstrap.Surface as Surface
import Bootstrap.Types
import MLF.Primitive

-- The package driver supplies the source inventory for exactly one crate.
-- Dependency paths designate generated metadata, never upstream sources.
data CrateSpec
  = CrateSpec String String PreludeMode [(String, String)] [String] String String

specIdentity (CrateSpec identity _ _ _ _ _ _) = identity

specEntry (CrateSpec _ entry _ _ _ _ _) = entry

specMode (CrateSpec _ _ mode _ _ _ _) = mode

specSources (CrateSpec _ _ _ sources _ _ _) = sources

specDependencies (CrateSpec _ _ _ _ dependencies _ _) = dependencies

specCache (CrateSpec _ _ _ _ _ cache _) = cache

specPrelude (CrateSpec _ _ _ _ _ _ prelude) = prelude

-- Manifests use Main as the public default for an unnamed entry. Bind
-- that entry to the source owner without assigning the script a header.
bindSourceEntry spec@(CrateSpec identity entry mode paths dependencies cache prelude) sources =
  case find (\source -> eqString (Modules.moduleIdentity source) Modules.scriptOwner) sources of
    Nothing -> Right spec
    Just source -> do
      ensure
        ( eqString entry Modules.scriptOwner
            || ( eqString entry (Parser.moduleIdentity source)
                   && not (any (\candidate -> eqMaybe eqString (Modules.sourceModuleName candidate) (Just entry)) sources)
               )
        )
        "an unnamed module must be the crate entry"
      Right (CrateSpec identity Modules.scriptOwner mode paths dependencies cache prelude)

withDependencies (CrateSpec identity entry mode sources _ cache prelude) dependencies =
  CrateSpec identity entry mode sources dependencies cache prelude

decodeSpec text =
  do
    fields <- Separate.unpack text
    let matchValueShared2 = fields
     in case matchValueShared2 of
          matchValueShared3 : matchValueShared4 ->
            if MLF.Primitive.eqString matchValueShared3 "MLF-CRATE-1"
              then case matchValueShared4 of
                matchValueShared5 : matchValueShared6 ->
                  case matchValueShared6 of
                    matchValueShared7 : matchValueShared8 ->
                      case matchValueShared8 of
                        matchValueShared9 : matchValueShared10 ->
                          case matchValueShared10 of
                            matchValueShared11 : matchValueShared12 ->
                              case matchValueShared12 of
                                matchValueShared13 : matchValueShared14 ->
                                  case matchValueShared14 of
                                    matchValueShared15 : matchValueShared16 ->
                                      case matchValueShared16 of
                                        matchValueShared17 : matchValueShared18 ->
                                          case matchValueShared18 of
                                            [] ->
                                              let identity = matchValueShared5
                                               in let entry = matchValueShared7
                                                   in let noPrelude = matchValueShared9
                                                       in let sources = matchValueShared11
                                                           in let dependencies = matchValueShared13
                                                               in let cache = matchValueShared15
                                                                   in let prelude = matchValueShared17
                                                                       in do
                                                                            ensure
                                                                              (stringLength identity > 0)
                                                                              "crate identity is empty"
                                                                            mode <-
                                                                              let matchValueShared1 = noPrelude
                                                                               in if MLF.Primitive.eqString
                                                                                    matchValueShared1
                                                                                    "true"
                                                                                    then Right NoImplicitPrelude
                                                                                    else
                                                                                      if MLF.Primitive.eqString
                                                                                        matchValueShared1
                                                                                        "false"
                                                                                        then Right ImplicitPrelude
                                                                                        else Left "invalid crate prelude mode"
                                                                            sourceFields <- Separate.unpack sources
                                                                            paths <-
                                                                              traverseEither Separate.decodePair sourceFields
                                                                            deps <- Separate.unpack dependencies
                                                                            ensure
                                                                              (not (null paths))
                                                                              "crate has no source modules"
                                                                            ensure
                                                                              ( length paths
                                                                                  == length
                                                                                    ( nubBy
                                                                                        (\a b -> eqString (fst a) (fst b))
                                                                                        paths
                                                                                    )
                                                                              )
                                                                              "duplicate crate source module"
                                                                            traverseEither
                                                                              ( \(name, path) ->
                                                                                  do
                                                                                    Separate.validModuleName name
                                                                                    ensure
                                                                                      (Host.absolutePath path)
                                                                                      "crate source path must be absolute"
                                                                              )
                                                                              paths
                                                                            ensure
                                                                              ( eqString entry ""
                                                                                  || any (\p -> eqString (fst p) entry) paths
                                                                              )
                                                                              "crate entry module is outside its source inventory"
                                                                            ensure
                                                                              (Host.absolutePath cache)
                                                                              "crate query cache path must be absolute"
                                                                            ensure
                                                                              (Host.absolutePath prelude)
                                                                              "shared prelude artifact prefix must be absolute"
                                                                            Right
                                                                              ( CrateSpec
                                                                                  identity
                                                                                  entry
                                                                                  mode
                                                                                  ( sortBy
                                                                                      (\a b -> compareString (fst a) (fst b))
                                                                                      paths
                                                                                  )
                                                                                  deps
                                                                                  cache
                                                                                  prelude
                                                                              )
                                            _ ->
                                              Left
                                                "unsupported or malformed crate specification (expected MLF-CRATE-1)"
                                        _ ->
                                          Left
                                            "unsupported or malformed crate specification (expected MLF-CRATE-1)"
                                    _ ->
                                      Left
                                        "unsupported or malformed crate specification (expected MLF-CRATE-1)"
                                _ ->
                                  Left
                                    "unsupported or malformed crate specification (expected MLF-CRATE-1)"
                            _ ->
                              Left
                                "unsupported or malformed crate specification (expected MLF-CRATE-1)"
                        _ ->
                          Left
                            "unsupported or malformed crate specification (expected MLF-CRATE-1)"
                    _ -> Left "unsupported or malformed crate specification (expected MLF-CRATE-1)"
                _ -> Left "unsupported or malformed crate specification (expected MLF-CRATE-1)"
              else Left "unsupported or malformed crate specification (expected MLF-CRATE-1)"
          _ -> Left "unsupported or malformed crate specification (expected MLF-CRATE-1)"

loadSources :: [(String, String)] -> IO (Either String [SourceModule])
loadSources = loadSourcesInPackage "main"

loadSourcesInPackage :: String -> [(String, String)] -> IO (Either String [SourceModule])
loadSourcesInPackage sourcePackage paths =
  case paths of
    [] -> ioReturn (Right [])
    (name, path) : rest ->
      do
        present <- fileExists path
        if not present
          then ioReturn (Left ("crate source does not exist: " ++ path))
          else do
            text <- readFile path
            case Parser.parseModuleInPackage sourcePackage path text of
              Left message -> ioReturn (Left message)
              Right source ->
                case do
                  ensure
                    (eqString name (Parser.moduleIdentity source))
                    ( "crate source declares "
                        ++ (Parser.moduleIdentity source ++ (", expected " ++ name))
                    )
                  Separate.cleanParsedReserving
                    ( not (Lexer.isSharedSyntax (Modules.sourceSyntax source))
                        || stringLength text
                        /= stringUtf8Length text
                        || Separate.sourceHasHygienePrefix text
                    )
                    source of
                  Left message -> ioReturn (Left message)
                  Right clean ->
                    do
                      remaining <- loadSourcesInPackage sourcePackage rest
                      ioReturn (mapEither ((:) clean) remaining)

-- Only direct dependency namespaces are source-visible. The transitive
-- metadata closure supplies their nominal identities and implementation ABI.
externalNamespaces direct interfaces =
  do
    let accessible = filter (\(path, iface) -> elem eqString path direct) interfaces
    let exports =
          append
            (concatMap (\p -> Artifact.crateExports (snd p)) accessible)
            ( concatMap
                ( \(_, iface) ->
                    filter (\p -> Modules.isBuiltinModule (fst p)) (Artifact.crateExports iface)
                )
                interfaces
            )
    foldM
      ( \acc (name, entities) ->
          case M.lookup compareString name acc of
            Nothing -> Right (M.insert compareString name (Modules.interface entities) acc)
            Just prior ->
              do
                ensure
                  ( Set.eqSet
                      (\a b -> (Modules.compareEntity a b == 0))
                      (Modules.visible prior)
                      (Set.fromList Modules.compareEntity entities)
                  )
                  ("conflicting dependency module: " ++ name)
                Right acc
      )
      M.empty
      exports

moduleOwners identity sources interfaces =
  foldM
    ( \acc (name, owner) ->
        case M.lookup compareString name acc of
          Nothing -> Right (M.insert compareString name owner acc)
          Just earlier ->
            if eqString earlier owner
              then Right acc
              else Left ("module belongs to multiple crates: " ++ name)
    )
    M.empty
    ( append
        (map (\source -> (Modules.moduleIdentity source, identity)) sources)
        ( concatMap
            ( \(_, iface) ->
                map (\name -> (name, Artifact.crateId iface)) (Artifact.crateModules iface)
            )
            interfaces
        )
    )

data CrateEntry = NoEntry | CrateEntry Dependency.Symbols (V.Index Declaration)

entryName NoEntry = ""
entryName (CrateEntry symbols i) = Dependency.symbolName symbols i

data PreparedCrate
  = PreparedCrate
      Modules.ResolvedCrate
      [DataDecl]
      [SClassDecl]
      [(String, SInstanceDecl)]
      Inference.LoweredDeclarations
      CrateEntry
      (Map String (Set String))
      (Maybe Source.SourcePlan)

preparedResolution (PreparedCrate r _ _ _ _ _ _ _) = r

preparedData (PreparedCrate _ ds _ _ _ _ _ _) = ds

preparedClasses (PreparedCrate _ _ cs _ _ _ _ _) = cs

preparedInstances (PreparedCrate _ _ _ instances _ _ _ _) = instances

preparedLowered (PreparedCrate _ _ _ _ lowered _ _ _) = lowered

preparedEntryId (PreparedCrate _ _ _ _ _ entry _ _) = entry

preparedEntry prepared = entryName (preparedEntryId prepared)

preparedReach (PreparedCrate _ _ _ _ _ _ reach _) = reach

preparedSourcePlan (PreparedCrate _ _ _ _ _ _ _ plan) = plan

preparedLayouts prepared = case preparedSourcePlan prepared of
  Just plan -> Source.planData plan
  Nothing -> Inference.loweredData (preparedLowered prepared)

preparedNames prepared = case preparedSourcePlan prepared of
  Just plan -> Source.planNames plan
  Nothing -> Inference.loweredNames (preparedLowered prepared)

entryBindings spec resolution =
  let modules = Modules.resolvedCrateModules resolution
      expression = case find (\r -> eqString (Modules.moduleIdentity (Modules.resolvedSource r)) (specEntry spec)) modules of
        Nothing -> Left "crate entry module was not resolved"
        Just r -> Modules.entryExpr resolution r
   in entryBindingsFor spec (Modules.boundIn resolution modules) expression

entryBindingsFor spec bindings expression =
  if eqString (specEntry spec) ""
    then Right (NoEntry, bindings)
    else do
      body <- expression
      let symbol =
            Artifact.definitionName
              (specIdentity spec)
              (Modules.Entity (specEntry spec) "<crate-entry>" Modules.Value)
      case Dependency.appendBoundWithId bindings symbol body of
        (slot, allocated@(Dependency.BoundValues symbols _)) -> Right (CrateEntry symbols slot, allocated)

externalInstanceOwners interfaces =
  concatMap
    ( \(_, iface) ->
        map
          ( \(name, inst) ->
              mapEither (\owner -> (owner, (name, inst))) (Artifact.instanceOwner iface name)
          )
          (Artifact.crateInstances iface)
    )
    interfaces

-- File compilation needs the checked export namespace and renamed
-- declarations. The public prepared-crate API also retains its source
-- modules for inspection.
data CompilationModule
  = CompilationModule
      String
      Modules.Renamed
      (Either String (R.Expr Declaration))
      (Either String Modules.Interface)
      Modules.FrontendMetadata

data CompilationModules = CompilationModules Modules.Bindings [CompilationModule] (Map String (Set String))

compilationName (CompilationModule name _ _ _ _) = name

compilationContents (CompilationModule _ contents _ _ _) = contents

compilationEntry (CompilationModule _ _ entry _ _) = entry

compilationExports (CompilationModule _ _ _ exports _) = exports

compilationFrontend (CompilationModule _ _ _ _ frontend) = frontend

compilationBindings = compose Modules.renamedBindings compilationContents

compilationNames (CompilationModules table rows _) =
  Modules.displayBindingNames
    table
    (concatMap (compose (map Dependency.boundId) compilationBindings) rows)

readFramedField :: String -> Int -> Int -> Maybe (String, Int)
readFramedField text limit start =
  let digits pos n =
        if pos >= limit
          then Nothing
          else
            let c = stringCodeAt text pos
             in if c == 58 && pos > start
                  then
                    if (pos - start > 1 && stringCodeAt text start == 48) || n > limit - pos - 1
                      then Nothing
                      else Just (stringSlice text (pos + 1) n, pos + 1 + n)
                  else
                    if c < 48 || c > 57 || pos - start >= 9
                      then Nothing
                      else
                        let nextPos = pos + 1; nextN = 10 * n + (c - 48)
                         in seq nextPos (seq nextN (digits nextPos nextN))
   in digits start 0

unpackEntityQuad :: String -> Maybe (String, String, String, String)
unpackEntityQuad text =
  let limit = stringLength text
   in case readFramedField text limit 0 of
        Nothing -> Nothing
        Just (owner, pos1) ->
          case readFramedField text limit pos1 of
            Nothing -> Nothing
            Just (name, pos2) ->
              case readFramedField text limit pos2 of
                Nothing -> Nothing
                Just (tag, pos3) ->
                  case readFramedField text limit pos3 of
                    Nothing -> Nothing
                    Just (arg, pos4) ->
                      if pos4 == limit then Just (owner, name, tag, arg) else Nothing

-- Recover display labels for unexported datatypes, constructors, and classes
-- solely from admitted dependency interfaces. Local and imported bindings
-- always take precedence so user identifiers are never rewritten by shape.
hiddenInterfaceDisplayNames :: [(String, Artifact.CrateInterface)] -> Map String String
hiddenInterfaceDisplayNames interfaces =
  let interfaceEntries (_, iface) =
        let encodedId = Separate.compactName (Artifact.crateId iface)
            typePrefix = "Module_c1_" ++ encodedId ++ "_"
            typePrefixLen = stringLength typePrefix
            modules = Set.fromList compareString (Artifact.crateModules iface)
            decodeScoped mangled =
              if stringLength mangled
                <= typePrefixLen
                || not (eqString typePrefix (stringSlice mangled 0 typePrefixLen))
                then Nothing
                else case NameEncoding.decodeCompactName
                  (stringSlice mangled typePrefixLen (stringLength mangled - typePrefixLen)) of
                  Nothing -> Nothing
                  Just packed -> unpackEntityQuad packed
            datatypeEntries decl =
              let dtName = D.datatypeName decl
               in case decodeScoped dtName of
                    Just (dtOwner, dtSpelling, tag, arg) ->
                      if eqString tag "data"
                        && eqString arg ""
                        && stringLength dtOwner
                        > 0
                        && stringLength dtSpelling
                        > 0
                        && Set.member compareString dtOwner modules
                        then
                          let dtEntity = Modules.Entity dtOwner dtSpelling Modules.Datatype
                           in if eqString (Artifact.definitionNameEncoded encodedId dtEntity) dtName
                                then
                                  let ctorEntries =
                                        concatMap
                                          ( \ctor ->
                                              let ctorName = D.constructorName ctor
                                               in case decodeScoped ctorName of
                                                    Just (cOwner, cSpelling, cTag, cArg) ->
                                                      if eqString cTag "constructor"
                                                        && eqString cOwner dtOwner
                                                        && eqString cArg dtSpelling
                                                        && stringLength cSpelling
                                                        > 0
                                                        then
                                                          let ctorEntity = Modules.Entity cOwner cSpelling (Modules.Constructor cArg)
                                                           in if eqString (Artifact.definitionNameEncoded encodedId ctorEntity) ctorName
                                                                then [(ctorName, Modules.displayEntity ctorEntity)]
                                                                else []
                                                        else []
                                                    Nothing -> []
                                          )
                                          (D.datatypeConstructors decl)
                                   in (dtName, Modules.displayEntity dtEntity) : ctorEntries
                                else []
                        else []
                    Nothing -> []
            classEntries klass =
              let clsName = Classes.className klass
               in case decodeScoped clsName of
                    Just (clsOwner, clsSpelling, tag, arg) ->
                      if eqString tag "class"
                        && eqString arg ""
                        && stringLength clsOwner
                        > 0
                        && stringLength clsSpelling
                        > 0
                        && Set.member compareString clsOwner modules
                        then
                          let clsEntity = Modules.Entity clsOwner clsSpelling Modules.Class
                           in if eqString (Artifact.definitionNameEncoded encodedId clsEntity) clsName
                                then [(clsName, Modules.displayEntity clsEntity)]
                                else []
                        else []
                    Nothing -> []
         in append
              (concatMap datatypeEntries (Artifact.crateData iface))
              (concatMap classEntries (Artifact.crateClasses iface))
   in M.fromList compareString (concatMap interfaceEntries interfaces)

sourceCompilationNames entry sources modules@(CompilationModules table _ _) =
  let display = compilationNames modules
   in case find (\source -> eqString (Modules.moduleIdentity source) entry) sources of
        Just root -> Modules.rootDisplayNames root (Modules.bindingNames table) display
        Nothing -> display

sourceCompilationNamesWithInterfaces entry interfaces sources modules =
  M.union
    compareString
    (sourceCompilationNames entry sources modules)
    (hiddenInterfaceDisplayNames interfaces)

prepareCrate =
  prepareCrateUsing
    (Source.resolvedPlanParts Source.indexedRoute)
    compatibilityPlan
    ( \mode external externalFrontend externalData definition sources -> do
        full <- Modules.resolveCrateDefinitionsWithFrontendData mode external externalFrontend externalData definition sources
        let row (isFirst, item) =
              CompilationModule
                (Modules.moduleIdentity (Modules.resolvedSource item))
                (Modules.resolvedContents item)
                (Modules.entryExpr full item)
                (Modules.resolvedExports mode item)
                (if isFirst then Modules.resolvedCrateFrontend full else Modules.emptyFrontendMetadata)
            resolvedRows = Modules.resolvedCrateModules full
            inputs =
              CompilationModules
                (Modules.resolvedCrateBindings full)
                (map row (zip (True : replicate (length resolvedRows) False) resolvedRows))
                (Modules.resolvedCrateReach full)
        Right
          ( inputs,
            Modules.resolvedCrateNewtypes full,
            \ds cs instances (lowered, route) entry reach ->
              PreparedCrate full ds cs instances lowered entry reach (Source.routePlan route)
          )
    )

compatibilityPlan newtypes conventions body graph imported ds cs instances closed scopes visibility = do
  (route, legacy) <- Source.sourcePlanFromBodyWithNewtypes newtypes conventions body graph imported ds cs instances closed scopes visibility
  case route of
    Source.LoweredRoute _ -> mapEither (\lowered -> (lowered, route)) legacy
    Source.SourceRoute _ -> Right (case legacy of Right lowered -> lowered; Left message -> panic message, route)

prepareFileCrate finish = prepareCrateUsing Source.fileEdgePlanParts Source.filePlanFromBodyWithNewtypes (resolveFileCrate finish)

prepareFileCratePhased finish = prepareCratePhasedUsing Source.fileEdgePlanParts Source.filePlanFromBodyWithNewtypes (resolveFileCrate finish)

resolveFileCrate finish mode external externalFrontend externalData definition sources =
  let capture bindings source env exported renamed frontend =
        let owner = Modules.moduleIdentity source
            hasMain = any (\v -> eqString (Modules.valueName v) "main") (Modules.sourceValues source)
            entry = Modules.moduleEntryExpr bindings owner hasMain env renamed
         in seq owner (seq hasMain (Right (CompilationModule owner renamed entry (Right exported) frontend)))
      collect selected original bindings units _ newtypes =
        let reach = Modules.crateReach selected original
            result = CompilationModules bindings units reach
         in seq (M.foldlWithKeyStrict (\_ name reachable -> seq name (seq (Set.size reachable) ())) () reach) (result, newtypes, finish result)
      run = Modules.resolveModuleRowsWithFrontendData externalFrontend externalData (Modules.resolveFileModuleUsingWithFrontend capture) collect
   in Modules.resolveWithTermKeyUsing run mode external definition definition sources

prepareCrateUsing partsFor buildPlan resolve spec interfaces sources =
  mapLeft
    (\(CompileError _ message) -> message)
    (prepareCratePhasedUsing partsFor buildPlan resolve spec interfaces sources)

prepareCratePhasedUsing partsFor buildPlan resolve spec interfaces sources = do
  (inputs@(CompilationModules table resolved ownedReach), allNewtypes, complete) <-
    mapLeft
      (CompileError ModuleResolution)
      ( do
          traverseEither
            ( \source ->
                ensure
                  ( eqString (Modules.moduleIdentity source) (specEntry spec)
                      || ( case Modules.sourceBody source of
                             Nothing -> True
                             Just _ -> False
                         )
                  )
                  ("imported module contains a top-level expression: " ++ Modules.moduleIdentity source)
            )
            sources
          external <- externalNamespaces (specDependencies spec) interfaces
          let externalFrontend = Modules.mergeFrontendMetadata (map (compose Artifact.crateFrontend snd) interfaces)
              externalData = concatMap (compose Artifact.crateData snd) interfaces
          owners <- moduleOwners (specIdentity spec) sources interfaces
          let -- All names owned by a crate share this exact encoded prefix.
              encodedOwners = M.map Separate.compactName owners
              encodedDefault = Separate.compactName (specIdentity spec)
              mangle =
                \entity ->
                  Artifact.definitionNameEncoded
                    (M.findWithDefault compareString encodedDefault (Modules.owner entity) encodedOwners)
                    entity
          resolve (specMode spec) external externalFrontend externalData mangle sources
      )
  let symbols = Modules.bindingSymbols table
      ownBindings = Dependency.BoundValues symbols (concatMap compilationBindings resolved)
  (ownData, ownClasses) <-
    mapLeft
      (CompileError Inference)
      ( Classes.canonicalSourceHeaders
          Set.empty
          (concatMap (compose Artifact.crateData snd) interfaces)
          (concatMap (compose Artifact.crateClasses snd) interfaces)
          (concatMap (compose Modules.renamedDatatypes compilationContents) resolved)
          (concatMap (compose Modules.renamedClasses compilationContents) resolved)
      )
  let expression = case find (\unit -> eqString (compilationName unit) (specEntry spec)) resolved of
        Nothing -> Left "crate entry module was not resolved"
        Just unit -> compilationEntry unit
  (entry, bindings) <- mapLeft (CompileError ModuleResolution) (entryBindingsFor spec ownBindings expression)
  let edges = Dependency.checkedSourceEdges bindings; parts = partsFor edges
  let sourceNames = sourceCompilationNamesWithInterfaces (specEntry spec) interfaces sources inputs
  body <- mapLeft (\message -> CompileError ModuleResolution (Modules.displayNames sourceNames message)) (fst parts)
  mapLeft
    (CompileError Inference)
    ( do
        let externalReach =
              M.fromList
                compareString
                ( concatMap
                    ( \(_, iface) ->
                        map
                          (\(name, reach) -> (name, Set.fromList compareString reach))
                          (Artifact.crateImports iface)
                    )
                    interfaces
                )
        let direct = M.union compareString ownedReach externalReach
        let reach = Modules.moduleReach direct
        let allData = append (concatMap (\p -> Artifact.crateData (snd p)) interfaces) ownData
        let allClasses =
              append (concatMap (\p -> Artifact.crateClasses (snd p)) interfaces) ownClasses
        inheritedInstances <- sequenceEither (externalInstanceOwners interfaces)
        let localRows =
              concatMap
                ( \unit ->
                    map
                      (\inst -> (compilationName unit, inst))
                      (Modules.resolvedInstances (compilationContents unit))
                )
                resolved
            localNamed = map (\(owner, row) -> (owner, R.namedInstance (Dependency.symbolName symbols) row)) localRows
        localSimplified <-
          Surface.simplifyDerivedInstances
            allClasses
            (map (\(owner, (_, inst)) -> (owner, inst)) inheritedInstances)
            reach
            localNamed
        let localInstances =
              map
                (\(owner, inst) -> (owner, (Artifact.instanceName (specIdentity spec) owner inst, inst)))
                localSimplified
            instances = append inheritedInstances localInstances
        let candidates =
              Modules.candidateScope
                reach
                (map (\(owner, value) -> (owner, snd value)) instances)
        let valueScopes = case bindings of
              Dependency.BoundValues symbols _ ->
                let group unit =
                      let name = compilationName unit
                          extra = case entry of
                            CrateEntry _ i -> if eqString name (specEntry spec) then [i] else []
                            NoEntry -> []
                       in (name, append (map Dependency.boundId (compilationBindings unit)) extra)
                 in Dependency.indexedModuleScopes symbols (map group resolved) (map fst instances) candidates
        let dictionaries =
              M.fromList
                compareString
                ( map
                    (\c -> ("Dict_" ++ Classes.className c, Classes.className c))
                    allClasses
                )
        let importedTypes =
              M.fromList
                compareString
                (concatMap (\p -> Artifact.crateBindings (snd p)) interfaces)
        let importDictionaries name =
              if eqString (stringSlice name 0 7) "module_" then dictionaries else M.empty
            conventions = M.mapWithKey (\name ty -> Separate.importClasses (importDictionaries name) ty) importedTypes
            imported =
              M.mapWithKey
                ( \name ty ->
                    Separate.sourceScheme (importDictionaries name) ty
                )
                importedTypes
        let diagnosticNames =
              M.union
                compareString
                (M.map (Modules.displayNames sourceNames) dictionaries)
                sourceNames
        plan <-
          mapLeft
            (Modules.displayNames diagnosticNames)
            ( do
                let members = Dependency.boundValues bindings
                    memberMap = M.fromList compareString (map (\m -> (Modules.valueName m, m)) members)
                importedInstances <-
                  traverseEither
                    ( \(_, (name, inst)) ->
                        mapEither ((,) name) (Surface.closeSourceInstance members memberMap inst)
                    )
                    inheritedInstances
                let closeLocal = Surface.closeIndexedInstance (Surface.helperEdgeScope edges)
                    replaceContext (SInstanceDecl _ ctx _ _ _) (R.Instance vs _ c h ms) = R.Instance vs ctx c h ms
                local <-
                  traverseEither
                    ( \(metadata, row) ->
                        mapEither ((,) (fst (snd metadata))) (closeLocal (replaceContext (snd (snd metadata)) (snd row)))
                    )
                    (zip localInstances localRows)
                buildPlan
                  allNewtypes
                  conventions
                  body
                  (snd parts)
                  imported
                  allData
                  allClasses
                  (map snd instances)
                  (append importedInstances local)
                  valueScopes
                  (map (\(owner, _) -> candidates owner) instances)
            )
        Right
          ( complete
              ownData
              ownClasses
              ( map
                  (\(_, (name, inst)) -> (name, Separate.stripInstance inst))
                  localInstances
              )
              plan
              entry
              reach
          )
    )

-- Retained low-level artifact-format oracles use this closed-fragment
-- compiler. Production source/file producers belong to CrateSession and
-- publish checked open groups. Upstream bodies never enter an inference key.
compilePrepared spec interfaces prepared =
  compilePreparedWith (\object _ report -> (object, report)) spec interfaces prepared

-- Preserve compilePrepared's public result while allowing the file producer
-- to carry the exact finalized pooled payload through its result builder.
-- The builder runs only after the same interface validation as before.
compilePreparedWith ::
  forall a.
  (Artifact.CrateObject -> String -> Query.QueryReport -> a) ->
  CrateSpec ->
  [(String, Artifact.CrateInterface)] ->
  PreparedCrate ->
  IO (Either String a)
compilePreparedWith complete spec interfaces prepared =
  compilePreparedWithEncoding False complete spec interfaces prepared

memberFileLookupFrom :: String -> [(String, String)] -> [(String, Modules.Renamed)] -> String -> Maybe String
memberFileLookupFrom identity sources units =
  let sourceMap = M.fromList compareString sources
      symbolMap =
        M.fromList
          compareString
          ( concatMap
              ( \(modName, renamed) ->
                  case M.lookup compareString modName sourceMap of
                    Just path ->
                      if Query.isRealSourceFile path
                        then map (\name -> (name, path)) (Modules.renamedValueNames renamed)
                        else []
                    Nothing -> []
              )
              units
          )
      instancePrefixes =
        mapMaybe
          ( \(modName, path) ->
              if Query.isRealSourceFile path
                then Just ("instance_" ++ (Separate.encoded identity ++ ("z_" ++ (Separate.encoded modName ++ "z_"))), path)
                else Nothing
          )
          sources
      fallback = case sources of
        [(_, path)] -> if Query.isRealSourceFile path then Just path else Nothing
        _ -> Nothing
   in \name -> case M.lookup compareString name symbolMap of
        Just path -> Just path
        Nothing -> case find (\(prefix, _) -> Query.startsWithText prefix name) instancePrefixes of
          Just (_, path) -> Just path
          Nothing -> fallback

-- Historical encoding oracles explicitly select this parsed-source path.
-- Both modes retain their original payload and demand behavior.
compilePreparedWithEncoding ::
  forall a.
  Bool ->
  (Artifact.CrateObject -> String -> Query.QueryReport -> a) ->
  CrateSpec ->
  [(String, Artifact.CrateInterface)] ->
  PreparedCrate ->
  IO (Either String a)
compilePreparedWithEncoding shareEncoding complete spec interfaces prepared =
  let units =
        map
          (\r -> (Modules.moduleIdentity (Modules.resolvedSource r), Modules.resolvedContents r))
          (Modules.resolvedCrateModules (preparedResolution prepared))
      memberFile = memberFileLookupFrom (specIdentity spec) (specSources spec) units
      compileGroups =
        if shareEncoding
          then Query.compileParsedSourceGroupsWithFiles memberFile
          else Query.compileSourceGroupsWithFiles memberFile
   in compilePreparedUsing compileGroups complete spec interfaces prepared

compilePreparedUsing compileGroups complete spec interfaces prepared =
  do
    let lowered = preparedLowered prepared
    let imported =
          map
            ( \(_, iface) ->
                Separate.UnitInterface
                  (Artifact.crateId iface)
                  []
                  []
                  []
                  []
                  []
                  (Artifact.crateBindings iface)
                  "metadata"
            )
            interfaces
    let protected =
          foldl
            ( \acc entry ->
                M.insert
                  compareString
                  (fst entry)
                  (snd entry || M.findWithDefault compareString False (fst entry) acc)
                  acc
            )
            M.empty
            (concatMap (\p -> Artifact.crateProtection (snd p)) interfaces)
    compiled <- case preparedSourcePlan prepared of
      Just plan -> compileGroups (specIdentity spec) (specCache spec) imported protected plan
      Nothing -> do
        result <- Query.compileLoweredFileGroups (specIdentity spec) (specCache spec) imported lowered
        ioReturn
          ( mapEither
              ( \(fragments, report) ->
                  ( fragments,
                    report,
                    M.fromList
                      compareString
                      ( map
                          (\(name, ty) -> (name, Source.SourceContract ty [] True))
                          (concatMap (\f -> Separate.unitBindings (Separate.objectInterface f)) fragments)
                      )
                  )
              )
              result
          )
    case compiled of
      Left message -> ioReturn (Left message)
      Right (fragments, report, contracts) ->
        ioReturn
          ( do
              let resolved = Modules.resolvedCrateModules (preparedResolution prepared)
              exports <-
                traverseEither
                  ( \r ->
                      mapEither
                        ( \scope ->
                            (Modules.moduleIdentity (Modules.resolvedSource r), Set.toList (Modules.visible scope))
                        )
                        (Modules.resolvedExports (specMode spec) r)
                  )
                  resolved
              let dependencies =
                    map
                      ( \path ->
                          case find (\p -> eqString (fst p) path) interfaces of
                            Nothing -> panic "missing direct crate metadata"
                            Just (_, iface) ->
                              (Artifact.crateId iface, path, Artifact.semanticFingerprint iface)
                      )
                      (specDependencies spec)
              let externalLayouts =
                    Set.fromList
                      compareString
                      ( concatMap
                          (\(_, iface) -> map D.datatypeName (Artifact.crateLoweredData iface))
                          interfaces
                      )
              let layouts =
                    filter
                      (\d -> not (Set.member compareString (D.datatypeName d) externalLayouts))
                      (preparedLayouts prepared)
              let modules = map (\r -> Modules.moduleIdentity (Modules.resolvedSource r)) resolved
              let reach =
                    map
                      ( \name ->
                          ( name,
                            Set.toList
                              ( M.findWithDefault
                                  compareString
                                  Set.empty
                                  name
                                  (preparedReach prepared)
                              )
                          )
                      )
                      modules
              let bindings =
                    concatMap (\f -> Separate.unitBindings (Separate.objectInterface f)) fragments
              protection <-
                traverseEither
                  ( \(name, _) -> case M.lookup compareString name contracts of
                      Just contract -> Right (name, Source.contractProtected contract)
                      Nothing -> Left ("final source binding lacks a protection contract: " ++ name)
                  )
                  bindings
              let iface =
                    Artifact.CrateInterface
                      (specIdentity spec)
                      dependencies
                      modules
                      exports
                      reach
                      (preparedData prepared)
                      (preparedClasses prepared)
                      (preparedInstances prepared)
                      layouts
                      bindings
                      (preparedEntry prepared)
                      "pending"
                      protection
                      (Modules.resolvedCrateFrontend (preparedResolution prepared))
              case Artifact.makeObjectWithPayload iface fragments of
                (object, payload) -> do
                  Artifact.validateInterface (Artifact.objectInterface object)
                  Right (complete object payload report)
          )

parentDirectory path = Host.parentDirectory path

ensureBuiltin = ensureBuiltinWith Nothing

-- Both formal readers and exact interface equality guard disk hits. A
-- miss can install the split object generated with the checked compiler
-- witness. Any failure in the embedded object's admission takes the fresh path.
ensureBuiltinWith witness prefix =
  case ( case witness of
           Nothing -> mapEither Artifact.objectInterface Artifact.builtinPrelude
           Just (checked, _) -> Right (Builtin.interface checked)
       ) of
    Left message -> ioReturn (Left message)
    Right expected ->
      do
        let metadata = (prefix ++ ".mlfci")
        code <-
          Query.cacheCommand ["/bin/mkdir", "-p", parentDirectory prefix]
        if (code /= 0)
          then ioReturn (Left "cannot create shared Prelude directory")
          else do
            lock <- acquireFileLock (prefix ++ ".lock")
            existing <- Artifact.readInterface metadata
            object <-
              case existing of
                Left message -> ioReturn (Left message)
                Right iface -> Artifact.readObject (prefix ++ ".mlfco") iface
            let valid =
                  case object of
                    Left _ -> False
                    Right prior ->
                      Artifact.sameAdmittedInterface expected (Artifact.objectInterface prior)
            result <-
              if valid
                then ioReturn (Right ())
                else case builtinForInstall witness of
                  Left message -> ioReturn (Left message)
                  Right builtin -> Artifact.writeObjectAtomicEither prefix builtin
            releaseFileLock lock
            ioReturn (mapEither (\_ -> metadata) result)

builtinForInstall witness = case witness of
  Just (checked, encoded) -> case Literal.checkedCrateObject checked encoded of
    Right object -> Right object
    Left _ -> Artifact.builtinPrelude
  Nothing -> Artifact.builtinPrelude

withPrelude = withPreludeUsing ensureBuiltin

withPreludeUsing = withPreludeLoading Artifact.loadInterfaces

withPreludeLoading =
  withPreludeMetadata
    ( \(path, iface) ->
        mapEither (\_ -> path) (Artifact.validateInterface iface)
    )

needsBuiltin :: PreludeMode -> [SourceModule] -> Bool
needsBuiltin mode =
  any
    ( \source ->
        Lexer.isSharedSyntax (Modules.sourceSyntax source)
          || any (\entry -> Modules.isBuiltinModule (Modules.importedModule entry)) (Modules.importsFor mode source)
    )

withPreludeMetadata existing load install spec sources interfaces =
  if needsBuiltin (specMode spec) sources
    then do
      builtin <-
        case find
          ( \(_, iface) ->
              (elem eqString "MLF.Primitive" (Artifact.crateModules iface))
          )
          interfaces of
          Just entry -> ioReturn (existing entry)
          Nothing -> install (specPrelude spec)
      case builtin of
        Left message -> ioReturn (Left message)
        Right metadata ->
          do
            let updated =
                  withDependencies spec (nubBy eqString (metadata : specDependencies spec))
            loaded <- load (specDependencies updated)
            ioReturn (mapEither ((,) updated) loaded)
    else ioReturn (Right (spec, interfaces))

loadSpecFile load file = do
  present <- fileExists file
  if not present
    then ioReturn (Left ("crate specification does not exist: " ++ file))
    else do
      text <- readFile file
      case decodeSpec text of
        Left message -> ioReturn (Left message)
        Right spec -> do
          sourceResult <- loadSourcesInPackage (specIdentity spec) (specSources spec)
          paths <- mapM canonicalPath (specDependencies spec)
          dependencies <- load paths
          ioReturn
            ( do
                sources <- sourceResult
                interfaces <- dependencies
                Right (withDependencies spec paths, sources, interfaces)
            )
