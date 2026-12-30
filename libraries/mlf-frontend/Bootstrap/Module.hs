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

module Bootstrap.Module where

import qualified Bootstrap.Data as D
import qualified Bootstrap.Dependency as Dependency
import qualified Bootstrap.Desugar as Desugar
import qualified Bootstrap.Fresh as Fresh
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Kind as Kind
import qualified Bootstrap.Lexer as Lexer
import qualified Bootstrap.Map as M
import qualified Bootstrap.Parser as Parser
import qualified Bootstrap.Prelude as Prelude
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.Resolved as R
import qualified Bootstrap.Set as Set
import Bootstrap.Std
import qualified Bootstrap.Surface as Surface
import Bootstrap.Types
import qualified Bootstrap.Unicode as U
import MLF.Primitive

sourcePath (SourceModule path _ _ _ _ _ _ _ _ _ _) = path

sourceModuleName (SourceModule _ name _ _ _ _ _ _ _ _ _) = name

sourceExports (SourceModule _ _ exports _ _ _ _ _ _ _ _) = exports

sourceImports (SourceModule _ _ _ imports _ _ _ _ _ _ _) = imports

sourceDatatypes (SourceModule _ _ _ _ ds _ _ _ _ _ _) = ds

sourceClasses (SourceModule _ _ _ _ _ cs _ _ _ _ _) = cs

sourceInstances (SourceModule _ _ _ _ _ _ instances _ _ _ _) = instances

sourceValues (SourceModule _ _ _ _ _ _ _ values _ _ _) = values

sourceBody (SourceModule _ _ _ _ _ _ _ _ body _ _) = body

sourceSyntax (SourceModule _ _ _ _ _ _ _ _ _ syntax _) = syntax

sourceFrontendDecls (SourceModule _ _ _ _ _ _ _ _ _ _ decls) = decls

sourceFixities :: SourceFrontendDecls -> [FixityDecl]
sourceFixities (SourceFrontendDecls xs _ _ _ _ _ _ _) = xs

sourceTypeSynonyms :: SourceFrontendDecls -> [TypeSynonymDecl]
sourceTypeSynonyms (SourceFrontendDecls _ xs _ _ _ _ _ _) =
  filter (\(TypeSynonymDecl n _ _) -> not (eqString n Parser.kindCheckMarker)) xs

validateKindNames env (SourceFrontendDecls _ xs _ _ _ _ _ _) =
  let check (TypeSynonymDecl name _ rhs) =
        if eqString name Parser.kindCheckMarker
          then case rhs of
            SCon raw [] -> do
              entity <- lookupEntity Types raw env
              unless
                (compareEntity entity (Entity "Data.Kind" "Type" Datatype) == 0)
                (Left ("expected Data.Kind.Type in kind annotation: " ++ raw))
            _ -> Left "invalid kind annotation"
          else Right ()
   in mapM_ check xs

sourceNewtypes :: SourceFrontendDecls -> [(String, String)]
sourceNewtypes (SourceFrontendDecls _ _ xs _ _ _ _ _) = xs

sourceStrictFields :: SourceFrontendDecls -> [(String, [Bool])]
sourceStrictFields (SourceFrontendDecls _ _ _ xs _ _ _ _) = xs

sourceRecordFields :: SourceFrontendDecls -> [RecordFieldDecl]
sourceRecordFields (SourceFrontendDecls _ _ _ _ xs _ _ _) = xs

sourceClassFunDeps :: SourceFrontendDecls -> [(String, [([Int], [Int])])]
sourceClassFunDeps (SourceFrontendDecls _ _ _ _ _ _ fds _) = fds

sourceAllowUndecidableInstances :: SourceFrontendDecls -> Bool
sourceAllowUndecidableInstances (SourceFrontendDecls _ _ _ _ _ _ _ allow) = allow

sourceClassDefaults :: SourceFrontendDecls -> [(String, String, SExpr)]
sourceClassDefaults (SourceFrontendDecls _ _ _ _ _ xs _ _) = xs

isBuiltinModule name = eqString name "MLF.Primitive"

-- A script is an entry, never a named import. This owner cannot be spelled
-- by the source module grammar. Public source spans still use Main.
scriptOwner :: String
scriptOwner = "<script>"

moduleIdentity m = case sourceModuleName m of
  Just name -> name
  Nothing -> if Lexer.isMlfHaskellSyntax (sourceSyntax m) then scriptOwner else "Main"

isCanonicalBasePreludeSource :: SourceModule -> Bool
isCanonicalBasePreludeSource source =
  Lexer.isMlfHaskellSyntax (sourceSyntax source)
    && eqString (moduleIdentity source) "Prelude"
    && null (sourceDatatypes source)
    && null (sourceClasses source)
    && null (sourceInstances source)
    && null (sourceValues source)
    && isEmptySourceFrontendDecls (sourceFrontendDecls source)
    && ( case sourceBody source of
           Nothing -> True
           Just _ -> False
       )

checkBuiltinDefinitions :: [SourceModule] -> Either String ()
checkBuiltinDefinitions = checkBuiltinDefinitionsWith False

checkBuiltinDefinitionsWith :: Bool -> [SourceModule] -> Either String ()
checkBuiltinDefinitionsWith allowed sources =
  when
    ( any
        ( \source ->
            let name = moduleIdentity source
             in (isBuiltinModule name && not (eqString (sourcePath source) "<MLF.Primitive>"))
                  || (eqString name "Prelude" && not (allowed && isCanonicalBasePreludeSource source))
        )
        sources
    )
    (Left "Prelude and MLF.Primitive are built-in modules and cannot be redefined")

standaloneProgram m = Parser.standaloneProgram m

importedModule (Import name _ _ _) = name

importQualified (Import _ qualified _ _) = qualified

importAlias (Import _ _ alias _) = alias

importSelection (Import _ _ _ selection) = selection

className (SClassDecl name _ _ _) = name

classParameters (SClassDecl _ parameters _ _) = parameters

superclasses (SClassDecl _ _ supers _) = supers

classMethods (SClassDecl _ _ _ methods) = methods

instanceVariables (SInstanceDecl variables _ _ _ _) = variables

instanceContext (SInstanceDecl _ context _ _ _) = context

instanceClass (SInstanceDecl _ _ name _ _) = name

instanceHead (SInstanceDecl _ _ _ head _) = head

instanceMethods (SInstanceDecl _ _ _ _ methods) = methods

valueName (name, _, _) = name

linkedProgram (LinkedModule program _ _ _) = program

linkedNames (LinkedModule _ names _ _) = names

linkedValueScopes (LinkedModule _ _ scopes _) = scopes

linkedInstanceScopes (LinkedModule _ _ _ scopes) = scopes

-- Loading threads explicit visited/order state through the caller's monad.
-- The same traversal serves in-memory tests and file-backed compilation.
loadGraph ::
  forall (m :: (* -> *)).
  (Monad m) =>
  (String -> m (Either String SourceModule)) ->
  SourceModule ->
  m (Either String [SourceModule])
loadGraph fetch root =
  loadGraphBy (\source -> source) fetch root

-- Payloads travel with the exact parser read. Consumers that authenticate
-- fixed implementations must not reopen a path and mistake a later read for
-- the bytes whose syntax and namespace were checked here.
data LoadedModule = LoadedModule SourceModule String

data LoadedModules = LoadedModules [LoadedModule]

loadedSource (LoadedModule source _) = source

loadedText (LoadedModule _ text) = text

loadedEntries (LoadedModules entries) = entries

loadedSources (LoadedModules entries) = map loadedSource entries

loadGraphBy ::
  forall (m :: (* -> *)) a.
  (Monad m) =>
  (a -> SourceModule) -> (String -> m (Either String a)) -> a -> m (Either String [a])
loadGraphBy sourceOf fetch root =
  do
    result <- visitBy sourceOf fetch root Set.empty []
    return (mapEither (\state -> reverse (snd state)) result)

visit ::
  forall (m :: (* -> *)).
  (Monad m) =>
  (String -> m (Either String SourceModule)) ->
  SourceModule ->
  Set String ->
  [SourceModule] ->
  m
    ( Either
        String
        (Set String, [SourceModule])
    )
-- Discovery and namespace dependencies are not a compilation order. Mark
-- before descending so a reference back into this crate needs no boot file.
visit fetch source done order =
  visitBy (\value -> value) fetch source done order

visitBy ::
  forall (m :: (* -> *)) a.
  (Monad m) =>
  (a -> SourceModule) ->
  (String -> m (Either String a)) ->
  a ->
  Set String ->
  [a] ->
  m (Either String (Set String, [a]))
visitBy sourceOf fetch payload done order =
  let source = sourceOf payload
      name = moduleIdentity source
   in if Set.member compareString name done
        then return (Right (done, order))
        else do
          let dependencies = nubBy eqString (map importedModule (sourceImports source))
          result <-
            visitDependenciesBy sourceOf fetch dependencies (Set.insert compareString name done) order
          return (mapEither (\state -> (fst state, payload : snd state)) result)

visitDependencies ::
  forall (m :: (* -> *)).
  (Monad m) =>
  ( String ->
    m (Either String SourceModule)
  ) ->
  [String] ->
  Set String ->
  [SourceModule] ->
  m
    ( Either
        String
        (Set String, [SourceModule])
    )
visitDependencies fetch dependencies done order =
  visitDependenciesBy (\source -> source) fetch dependencies done order

visitDependenciesBy ::
  forall (m :: (* -> *)) a.
  (Monad m) =>
  (a -> SourceModule) ->
  (String -> m (Either String a)) ->
  [String] ->
  Set String ->
  [a] ->
  m (Either String (Set String, [a]))
visitDependenciesBy sourceOf fetch dependencies done order =
  case dependencies of
    [] -> return (Right (done, order))
    dependency : rest ->
      if isBuiltinModule dependency
        then visitDependenciesBy sourceOf fetch rest done order
        else
          if Set.member compareString dependency done
            then visitDependenciesBy sourceOf fetch rest done order
            else do
              loaded <- fetch dependency
              case loaded of
                Left message -> return (Left message)
                Right payload ->
                  let child = sourceOf payload
                   in if not (eqMaybe eqString (sourceModuleName child) (Just dependency))
                        then
                          return
                            ( Left
                                ( sourcePath child
                                    ++ ( ": expected module "
                                           ++ ( dependency
                                                  ++ ( ", found "
                                                         ++ fromMaybe "an unnamed script" (sourceModuleName child)
                                                     )
                                              )
                                       )
                                )
                            )
                        else
                          if isJust (sourceBody child)
                            then
                              return
                                ( Left
                                    ( sourcePath child
                                        ++ ": imported modules must contain declarations only"
                                    )
                                )
                            else do
                              result <- visitBy sourceOf fetch payload done order
                              case result of
                                Left message -> return (Left message)
                                Right state ->
                                  visitDependenciesBy sourceOf fetch rest (fst state) (snd state)

data ModuleIdentity a = ModuleIdentity a

runIdentity (ModuleIdentity a) = a

identityBind (ModuleIdentity a) f = f a

instance Functor ModuleIdentity where
  fmap function action = identityBind action (\value -> ModuleIdentity (function value))

instance Applicative ModuleIdentity where
  pure = ModuleIdentity
  (<*>) action argument =
    identityBind
      action
      (\function -> identityBind argument (\value -> ModuleIdentity (function value)))

instance Monad ModuleIdentity where
  (>>=) = identityBind

loadModuleMap ::
  Map String (String, String) ->
  SourceModule ->
  Either String [SourceModule]
loadModuleMap sources root =
  runIdentity
    ( loadGraph
        ( \name ->
            ModuleIdentity
              ( case M.lookup compareString name sources of
                  Nothing -> Left ("cannot find module " ++ name)
                  Just (file, source) -> Parser.parseModule file source
              )
        )
        root
    )

splitComponents :: String -> Int -> Int -> [String]
splitComponents text start position =
  if (position >= stringLength text)
    then [stringSlice text start (position - start)]
    else
      if (stringCodeAt text position == 46)
        then stringSlice text start (position - start) : splitComponents text (position + 1) (position + 1)
        else splitComponents text start (position + 1)

components name = splitComponents name 0 0

lastSlash :: String -> Int -> Int
lastSlash text position =
  if (position < 0)
    then (-1)
    else
      if ((stringCodeAt text position == 47) || (stringCodeAt text position == 92))
        then position
        else lastSlash text (position - 1)

trimSlash :: String -> Int -> Int
trimSlash path n =
  if ((n > 1) && ((stringCodeAt path (n - 1) == 47) || (stringCodeAt path (n - 1) == 92)))
    then trimSlash path (n - 1)
    else n

takeDirectory path =
  let end = trimSlash path (stringLength path)
   in let position = lastSlash path (end - 1)
       in if (position < 0) then "." else if (position == 0) then "/" else stringSlice path 0 position

parentDirectory :: Int -> String -> String
parentDirectory count path =
  if (count <= 0) then path else parentDirectory (count - 1) (takeDirectory path)

joinPath a b =
  if (stringLength a == 0)
    then b
    else if (stringCodeAt a (stringLength a - 1) == 47) then (a ++ b) else (a ++ ("/" ++ b))

findFiles :: [String] -> IO [String]
findFiles [] = ioReturn []
findFiles (file : rest) =
  do
    present <- fileExists file
    remaining <- findFiles rest
    ioReturn (if present then file : remaining else remaining)

fetchFile paths name =
  do
    result <- fetchFileWithEvidence paths name
    ioReturn (mapEither loadedSource result)

fetchFileWithEvidence paths name = fetchFileWithEvidenceUsing Parser.parseModule paths name

-- The callback returns raw syntax, not authenticated evidence. Graph and
-- compiler checks remain mandatory, including for caller-supplied parsers.
moduleCandidates paths name =
  let stem = intercalate "/" (components name)
   in concatMap (\path -> [joinPath path (stem ++ ".emlf"), joinPath path (stem ++ ".hs")]) paths

fetchFileWithEvidenceUsing parseSource paths name = do
  let files = moduleCandidates paths name
  found <- findFiles files
  readModuleCandidate parseSource name files found

readModuleCandidate parseSource name files found =
  if any (\file -> Lexer.sourceHasSuffix file ".emlf") found
    && any (\file -> Lexer.sourceHasSuffix file ".hs") found
    then
      ioReturn
        ( Left
            ( "ambiguous source module "
                ++ name
                ++ ": both .emlf and .hs candidates exist: "
                ++ intercalate ", " found
                ++ "; use an explicit manifest mapping"
            )
        )
    else case found of
      [] -> ioReturn (Left ("cannot find module " ++ name ++ "; searched " ++ intercalate ", " files))
      file : _ -> do
        source <- readFile file
        ioReturn (mapEither (\parsed -> LoadedModule parsed source) (parseSource file source))

loadModuleFiles :: [String] -> SourceModule -> IO (Either String [SourceModule])
-- Search roots need not exist: an unused -i path must not abort loading.
-- fileExists/readFile resolve relative paths, dot segments and symlinks
-- through the filesystem; no canonicalPath precondition is needed here.
loadModuleFiles includes root =
  loadGraph (fetchFile (moduleSearchPaths includes root)) root

moduleSearchPaths includes root =
  let directory = takeDirectory (sourcePath root)
      hierarchy = parentDirectory (length (components (moduleIdentity root)) - 1) directory
   in nubBy eqString (directory : append includes [hierarchy, "."])

loadModuleFilesWithEvidence ::
  [String] ->
  SourceModule ->
  String ->
  IO (Either String LoadedModules)
loadModuleFilesWithEvidence includes root input =
  loadModuleFilesWithEvidenceUsing Parser.parseModule includes root input

loadModuleFilesWithEvidenceUsing parseSource includes root input = do
  result <-
    loadGraphBy
      loadedSource
      (fetchFileWithEvidenceUsing parseSource (moduleSearchPaths includes root))
      (LoadedModule root input)
  ioReturn (mapEither LoadedModules result)

-- Installed defaults have lower precedence than actual user search roots.
-- Presence is decided before parsing, so an explicit malformed or ambiguous
-- source never silently falls through to a different installed definition.
fetchFileWithEvidenceUsingFallback parseSource paths defaults name = do
  let files = moduleCandidates paths name
  found <- findFiles files
  if null found
    then fetchFileWithEvidenceUsing parseSource defaults name
    else readModuleCandidate parseSource name files found

loadModuleFilesWithEvidenceUsingFallback parseSource includes defaults root input = do
  result <-
    loadGraphBy
      loadedSource
      (fetchFileWithEvidenceUsingFallback parseSource (moduleSearchPaths includes root) defaults)
      (LoadedModule root input)
  ioReturn (mapEither LoadedModules result)

-- Interfaces retain original entity identity across diamonds and re-exports.
data ModuleSpace = Terms | Types

data Role
  = Value
  | Datatype
  | Class
  | Constructor String
  | Method String
  | BuiltinType
  | Primitive Primitive
  | Boolean Bool
  | ManagedConstraint
  | TypeSynonym
  | FieldSelector String

data Entity = Entity String String Role

data FrontendMetadata
  = FrontendMetadata
      [(Entity, Fixity)]
      [TypeSynonymDecl]
      [(String, String, String)]
      [(String, String, [String])]
      [(String, String, String)]
      [(String, [Bool], String)]
      [(String, [([Int], [Int])])]

emptyFrontendMetadata :: FrontendMetadata
emptyFrontendMetadata = FrontendMetadata [] [] [] [] [] [] []

isEmptyFrontendMetadata :: FrontendMetadata -> Bool
isEmptyFrontendMetadata meta = case meta of
  FrontendMetadata [] [] [] [] [] [] [] -> True
  _ -> False

frontendFixities :: FrontendMetadata -> [(Entity, Fixity)]
frontendFixities (FrontendMetadata xs _ _ _ _ _ _) = xs

frontendTypeSynonyms :: FrontendMetadata -> [TypeSynonymDecl]
frontendTypeSynonyms (FrontendMetadata _ xs _ _ _ _ _) = xs

frontendNewtypes :: FrontendMetadata -> [(String, String, String)]
frontendNewtypes (FrontendMetadata _ _ xs _ _ _ _) = xs

frontendRecords :: FrontendMetadata -> [(String, String, [String])]
frontendRecords (FrontendMetadata _ _ _ xs _ _ _) = xs

frontendClassDefaults :: FrontendMetadata -> [(String, String, String)]
frontendClassDefaults (FrontendMetadata _ _ _ _ xs _ _) = xs

frontendStrictFields :: FrontendMetadata -> [(String, [Bool], String)]
frontendStrictFields (FrontendMetadata _ _ _ _ _ xs _) = xs

frontendClassFunDeps :: FrontendMetadata -> [(String, [([Int], [Int])])]
frontendClassFunDeps (FrontendMetadata _ _ _ _ _ _ fds) = fds

sortClassFunDeps = sortBy (\x y -> compareString (fst x) (fst y))

-- Check the received order, including duplicates, before building any
-- lookup table for inference. Each block must declare its own classes.
validateClassFunDeps :: [SClassDecl] -> [(String, [([Int], [Int])])] -> Either String ()
validateClassFunDeps classes rows = do
  let arities = M.fromList compareString (map (\(SClassDecl cls params _ _) -> (cls, length params)) classes)
      check (cls, deps) = case M.lookup compareString cls arities of
        Nothing -> Left "functional dependency for undeclared class"
        Just arity -> do
          let indices xs = orderedBy compareInt xs && all (\i -> i >= 0 && i < arity) xs
          ensure (not (null deps) && orderedBy (comparePair (compareList compareInt) (compareList compareInt)) deps) "invalid functional dependency order"
          ensure (all (\(xs, ys) -> not (null ys) && indices xs && indices ys) deps) "invalid functional dependency indices"
  ensure (M.size arities == length classes) "duplicate class declaration"
  ensure (orderedBy compareString (map fst rows)) "invalid functional dependency class order"
  traverseEither check rows
  Right ()

orderedBy cmp xs = case xs of
  first : rest@(second : _) -> cmp first second < 0 && orderedBy cmp rest
  _ -> True

mergeFrontendMetadata :: [FrontendMetadata] -> FrontendMetadata
mergeFrontendMetadata items =
  let nonEmpty = filter (\m -> not (isEmptyFrontendMetadata m)) items
   in case nonEmpty of
        [] -> emptyFrontendMetadata
        [single] -> single
        _ ->
          FrontendMetadata
            (concatMap frontendFixities nonEmpty)
            (concatMap frontendTypeSynonyms nonEmpty)
            (concatMap frontendNewtypes nonEmpty)
            (concatMap frontendRecords nonEmpty)
            (concatMap frontendClassDefaults nonEmpty)
            (concatMap frontendStrictFields nonEmpty)
            (sortClassFunDeps (concatMap frontendClassFunDeps nonEmpty))

data FrontendContext
  = FrontendContext
      (Map Entity Fixity)
      (Map String TypeSynonymDecl)
      (Map String (V.Index Declaration))
      (Set String)
      (Map String (String, [String]))
      (Map String (Int, [(String, [String])]))
      (Map String [Bool])
      (Map String Int)
      (Map String [(String, V.Index Declaration, V.Index Declaration)])

data OwnFrontendTables
  = OwnFrontendTables
      (Map String [(Entity, Fixity)])
      (Map String [(Entity, TypeSynonymDecl)])
      (Map String [(Entity, [Entity], (String, String, String))])
      (Map String [(Entity, [Entity], (String, String, [String]))])
      (Map String [(Entity, (String, String, String))])
      (Map String [(Entity, [Entity], (String, [Bool], String))])
      (Map String [(String, [([Int], [Int])])])

emptyOwnFrontendTables :: OwnFrontendTables
emptyOwnFrontendTables = OwnFrontendTables M.empty M.empty M.empty M.empty M.empty M.empty M.empty

builtinEntityFixities :: Map Entity Fixity
builtinEntityFixities =
  let entry name entityRole =
        (Entity "MLF.Primitive" name entityRole, M.findWithDefault compareString (InfixLeft 9) name Parser.sharedOperatorFixities)
   in M.fromList
        compareEntity
        [ entry "*" Value,
          entry "/" Value,
          entry "%" Value,
          entry "+" Value,
          entry "-" Value,
          entry "++" Value,
          entry "==" (Method "Eq"),
          entry "/=" (Method "Eq"),
          entry "<" Value,
          entry "<=" Value,
          entry ">" Value,
          entry ">=" Value,
          entry "<$" (Method "Functor"),
          entry "<*>" (Method "Applicative"),
          entry "*>" (Method "Applicative"),
          entry "<*" (Method "Applicative"),
          entry "&&" Value,
          entry "||" Value,
          entry ">>=" (Method "Monad"),
          entry ">>" (Method "Monad"),
          entry "$" Value
        ]

emptyFrontendContext :: FrontendContext
emptyFrontendContext =
  FrontendContext builtinEntityFixities M.empty M.empty Set.empty M.empty M.empty M.empty M.empty M.empty

contextFixities :: FrontendContext -> Map Entity Fixity
contextFixities (FrontendContext fs _ _ _ _ _ _ _ _) = fs

contextSynonyms :: FrontendContext -> Map String TypeSynonymDecl
contextSynonyms (FrontendContext _ ss _ _ _ _ _ _ _) = ss

contextWrappers :: FrontendContext -> Map String (V.Index Declaration)
contextWrappers (FrontendContext _ _ ws _ _ _ _ _ _) = ws

contextNewtypes :: FrontendContext -> Set String
contextNewtypes (FrontendContext _ _ _ ns _ _ _ _ _) = ns

contextRecordCtors :: FrontendContext -> Map String (String, [String])
contextRecordCtors (FrontendContext _ _ _ _ rs _ _ _ _) = rs

contextTypeRecords :: FrontendContext -> Map String (Int, [(String, [String])])
contextTypeRecords (FrontendContext _ _ _ _ _ trs _ _ _) = trs

contextStrictFields :: FrontendContext -> Map String [Bool]
contextStrictFields (FrontendContext _ _ _ _ _ _ sfs _ _) = sfs

contextCtorArities :: FrontendContext -> Map String Int
contextCtorArities (FrontendContext _ _ _ _ _ _ _ cas _) = cas

contextClassDefaults :: FrontendContext -> Map String [(String, V.Index Declaration, V.Index Declaration)]
contextClassDefaults (FrontendContext _ _ _ _ _ _ _ _ cds) = cds

data Interface = Interface (Map (ModuleSpace, String) (Set Entity))

data Names = Names (Map Entity String)

data Renamed
  = Renamed
      Dependency.Symbols
      [DataDecl]
      [R.Class Declaration]
      [R.Instance Declaration]
      [Dependency.Bound]
      (Maybe (R.Expr Declaration))

data Resolved = Resolved SourceModule Interface Renamed

-- Instance flags follow exactly the local suffix of the inference input.
-- Imported declarations have already passed their own module's checks.
data FrontendInferenceExtras = FrontendInferenceExtras (Set String) (Map String [([Int], [Int])]) [Bool]

emptyFrontendInferenceExtras = FrontendInferenceExtras Set.empty M.empty []

newtypeCtors (FrontendInferenceExtras ctors _ _) = ctors

allClassFunDeps (FrontendInferenceExtras _ deps _) = deps

localInstanceUndecidableFlags (FrontendInferenceExtras _ _ flags) = flags

inferenceExtras ctors external local modules =
  let flags source = replicate (length (sourceInstances source)) (sourceAllowUndecidableInstances (sourceFrontendDecls source))
      rows = append (frontendClassFunDeps external) (frontendClassFunDeps local)
   in FrontendInferenceExtras ctors (M.fromList compareString rows) (concatMap flags modules)

data ResolvedCrate = ResolvedCrate Bindings [Resolved] (Map String IntSet) (Map String (Set String)) FrontendMetadata FrontendInferenceExtras

resolvedCrateBindings (ResolvedCrate bindings _ _ _ _ _) = bindings

resolvedCrateFrontend (ResolvedCrate _ _ _ _ frontend _) = frontend

resolvedCrateExtras (ResolvedCrate _ _ _ _ _ extras) = extras

resolvedCrateNewtypes = compose newtypeCtors resolvedCrateExtras

resolvedCrateNames crate = bindingNames (resolvedCrateBindings crate)

displayEntity entity = if eqString (owner entity) "Prelude" then spelling entity else label entity

-- Named consumers (including type and dictionary errors) format their
-- messages at this boundary. Both the emitted spelling and stable key may
-- appear in serialized/query diagnostics. An identified term has its own
-- display label independent of either spelling.
resolvedCrateDisplayNames crate =
  displayBindingNames
    (resolvedCrateBindings crate)
    (concatMap (compose (map Dependency.boundId) (compose renamedBindings resolvedContents)) (resolvedCrateModules crate))

displayBindingNames (Bindings symbols table) ids =
  let entries (entity, binding) = case binding of
        OtherName name -> [(name, displayEntity entity)]
        TermSlot i ->
          let display = Dependency.symbolDisplay symbols i
              key = Dependency.symbolKey symbols i
              name = Dependency.symbolName symbols i
           in if eqString key name then [(name, display)] else [(name, display), (key, display)]
      local =
        M.fromList
          compareString
          ( map
              ( \i ->
                  (Dependency.symbolName symbols i, Dependency.symbolDisplay symbols i)
              )
              ids
          )
   in M.union compareString local (M.fromList compareString (concatMap entries (M.toList table)))

-- Module identities stay qualified in artifacts. Only the anonymous source
-- root's own nominal declarations have lexical names in source diagnostics.
rootDisplayNames root (Names names) display = case root of
  SourceModule _ Nothing _ _ _ _ _ _ _ MlfHaskellV1 _ ->
    let local (entity, canonical) =
          if eqString (owner entity) (moduleIdentity root)
            then case role entity of
              Datatype -> [(canonical, spelling entity)]
              Constructor _ -> [(canonical, spelling entity)]
              _ -> []
            else []
     in M.union compareString (M.fromList compareString (concatMap local (M.toList names))) display
  _ -> display

resolvedCrateModules (ResolvedCrate _ modules _ _ _ _) = modules

resolvedInstanceRows crate =
  concatMap
    ( \entry ->
        map (\inst -> (moduleIdentity (resolvedSource entry), inst)) (resolvedInstances (resolvedContents entry))
    )
    (resolvedCrateModules crate)

instanceValue crate = R.namedInstance (Dependency.symbolName (bindingSymbols (resolvedCrateBindings crate)))

resolvedCrateInstances crate = map (\(owner, inst) -> (owner, instanceValue crate inst)) (resolvedInstanceRows crate)

resolvedScopeGroups modules scopeOf = map (\entry -> (map Dependency.boundId (renamedBindings (resolvedContents entry)), scopeOf (moduleIdentity (resolvedSource entry)))) modules

resolvedScopeRows modules scopeOf =
  concatMap
    (\(ids, scope) -> map (\i -> (i, scope)) ids)
    (resolvedScopeGroups modules scopeOf)

resolvedValueScopesIn (ResolvedCrate bindings _ masks _ _ _) modules =
  Dependency.indexedScopeGroups
    (bindingSymbols bindings)
    (resolvedScopeGroups modules (\name -> M.get compareString name masks))

resolvedModuleScopesIn crate@(ResolvedCrate bindings _ masks _ _ _) modules =
  Dependency.indexedModuleScopes
    (bindingSymbols bindings)
    (map (\entry -> (moduleIdentity (resolvedSource entry), map Dependency.boundId (renamedBindings (resolvedContents entry)))) modules)
    (map fst (resolvedInstanceRows crate))
    (\name -> M.get compareString name masks)

resolvedCrateValueScopes crate = resolvedValueScopesIn crate (resolvedCrateModules crate)

resolvedCrateInstanceScopes (ResolvedCrate _ modules masks _ _ _) =
  concatMap
    ( \entry ->
        map
          (\_ -> M.get compareString (moduleIdentity (resolvedSource entry)) masks)
          (resolvedInstances (resolvedContents entry))
    )
    modules

resolvedCrateReach (ResolvedCrate _ _ _ reach _ _) = reach

boundIn crate modules =
  Dependency.BoundValues
    (bindingSymbols (resolvedCrateBindings crate))
    (concatMap (compose renamedBindings resolvedContents) modules)

owner (Entity name _ _) = name

spelling (Entity _ name _) = name

role (Entity _ _ category) = category

space entity =
  case role entity of
    Datatype -> Types
    Class -> Types
    BuiltinType -> Types
    ManagedConstraint -> Types
    TypeSynonym -> Types
    _ -> Terms

spaceCode :: ModuleSpace -> Int
spaceCode Terms = 0
spaceCode Types = 1

compareSpace a b = compareInt (spaceCode a) (spaceCode b)

compareKey a b = comparePair compareSpace compareString a b

roleCode :: Role -> Int
roleCode Value = 0
roleCode Datatype = 1
roleCode Class = 2
roleCode (Constructor _) = 3
roleCode (Method _) = 4
roleCode BuiltinType = 5
roleCode (Primitive _) = 6
roleCode (Boolean _) = 7
roleCode ManagedConstraint = 8
roleCode TypeSynonym = 9
roleCode (FieldSelector _) = 10

compareRole a b =
  let first = compareInt (roleCode a) (roleCode b)
   in if (first /= 0)
        then first
        else case a of
          Constructor name ->
            case b of
              Constructor other -> compareString name other
              _ -> 0
          Method name ->
            case b of
              Method other -> compareString name other
              _ -> 0
          FieldSelector name ->
            case b of
              FieldSelector other -> compareString name other
              _ -> 0
          Primitive p ->
            case b of
              Primitive q -> P.comparePrimitive p q
              _ -> 0
          Boolean x ->
            case b of
              Boolean y -> compareInt (if x then 1 else 0) (if y then 1 else 0)
              _ -> 0
          _ -> 0

compareEntity a b =
  let ownerOrder = compareString (owner a) (owner b)
   in let name = compareString (spelling a) (spelling b)
       in if (ownerOrder /= 0)
            then ownerOrder
            else if (name /= 0) then name else compareRole (role a) (role b)

isRole category entity = (compareRole category (role entity) == 0)

parent entity =
  case role entity of
    Constructor name -> Just (owner entity, name)
    Method name -> Just (owner entity, name)
    FieldSelector name -> Just (owner entity, name)
    Boolean _ -> Just ("Prelude", "Bool")
    _ -> Nothing

emptyInterface = Interface M.empty

interface entities =
  Interface
    ( M.fromListWith
        compareKey
        (Set.union compareEntity)
        ( map
            (\entity -> ((space entity, spelling entity), Set.singleton entity))
            entities
        )
    )

interfaceMap (Interface entries) = entries

interfaceEntries (Interface entries) = M.toList entries

union (Interface a) (Interface b) =
  Interface (M.unionWith compareKey (Set.union compareEntity) a b)

lookupEntities namespace name (Interface entries) =
  M.findWithDefault compareKey Set.empty (namespace, name) entries

visible (Interface entries) = Set.unions compareEntity (M.elems entries)

-- Selector predicates depend only on entity identity. Filtering each alias
-- set first preserves the ordered, deduplicated result without rebuilding a
-- global set containing every unrelated visible entity for each parent.
visibleMatching :: (Entity -> Bool) -> Interface -> Set Entity
visibleMatching predicate (Interface entries) =
  Set.unions compareEntity (map (Set.filter predicate) (M.elems entries))

-- Compiler-only intrinsic reach supplies generated evidence, not source method visibility.
-- Ordinary qualified imports remain visible for instance method declarations.
sourceMethodVisible (Interface entries) =
  visible
    ( Interface
        ( M.filterWithKey
            (\key _ -> not (Lexer.textStartsAt (snd key) 0 "$MLF.Intrinsics."))
            entries
        )
    )

uniqueInterface context env =
  do
    mapM_
      ( \entry ->
          unless
            (Set.size (snd entry) == 1)
            (Left (context ++ (": conflicting declarations or exports for " ++ snd (fst entry))))
      )
      (interfaceEntries env)
    Right env

primitiveTypeNames :: [String]
primitiveTypeNames =
  [ "Char",
    "IOError",
    "AsyncScope",
    "Completion",
    "AsyncSubscription",
    "ST",
    "STArray",
    "Int",
    "Integer",
    "Double",
    "Bool",
    "String",
    "IO",
    "IntArray",
    "DoubleArray",
    "ByteArray",
    "IntTable",
    "IOWorld"
  ]

-- Primitive nominal types, primitive operations, and True/False retain their
-- stable cross-artifact canonical owner "Prelude" and are re-exported by MLF.Primitive.
primitiveEntities =
  append
    (map (\p -> Entity "Prelude" (P.primitiveName p) (Primitive p)) P.allPrimitives)
    ( append
        (map (\name -> Entity "Prelude" name BuiltinType) primitiveTypeNames)
        [Entity "Prelude" "True" (Boolean True), Entity "Prelude" "False" (Boolean False)]
    )

-- These are ordinary bindings with the same fixities and class identities as
-- the GHC facade. Primitive nominal types retain their stable runtime identity.
sharedPrimitiveEntities =
  append
    [Entity "MLF.Primitive" "HasCallStack" ManagedConstraint, Entity "MLF.Primitive" "CallStack" BuiltinType, Entity "MLF.Primitive" "callStack" Value]
    (filter (\entity -> not (eqString (spelling entity) "pure" || eqString (spelling entity) "ioError")) primitiveEntities)

-- Entity owners are stable wire names. A re-export must point back to
-- the module which supplies the entity, even when a user facade is in scope.
builtinPrimitiveEntities :: Set Entity
builtinPrimitiveEntities = Set.fromList compareEntity (append primitiveEntities sharedPrimitiveEntities)

isBuiltinPrimitiveEntity :: Entity -> Bool
isBuiltinPrimitiveEntity entity = Set.member compareEntity entity builtinPrimitiveEntities

supplyingModule :: Entity -> String
supplyingModule entity = if isBuiltinPrimitiveEntity entity then "MLF.Primitive" else owner entity

builtinEntities source = if eqString (moduleIdentity source) "MLF.Primitive" then sharedPrimitiveEntities else []

primitiveSource =
  let apply =
        SLam
          "$function"
          Nothing
          ( SLam
              "$argument"
              Nothing
              (SApp (SVar "$function") (SVar "$argument"))
          )
   in SourceModule
        "<MLF.Primitive>"
        (Just "MLF.Primitive")
        Nothing
        []
        [Prelude.orderingData]
        Prelude.sharedClasses
        Prelude.sharedInstances
        ( append
            (("$", Nothing, apply) : append Prelude.stackFacadeValues Prelude.internalFacadeValues)
            ( filter
                (\(name, _, _) -> not (eqString name "==" || eqString name "/="))
                [("otherwise", Nothing, SBoolLit True), ("implementationHost", Nothing, SStringLit "native-MLF"), ("bind", Nothing, SVar "$MLF.Primitive.>>="), ("negate", Nothing, SLam "$x" Nothing (SApp (SApp (SPrimitive PSubInt) (SIntLit 0)) (SVar "$x"))), ("+", Nothing, SPrimitive PAddInt), ("-", Nothing, SPrimitive PSubInt), ("*", Nothing, SPrimitive PMulInt), ("/", Nothing, SPrimitive PQuotInt), ("%", Nothing, SPrimitive PRemInt), ("==", Nothing, SPrimitive PEqInt), ("<", Nothing, SPrimitive PLtInt), ("++", Nothing, SPrimitive PConcatString), ("/=", Nothing, SLam "$a" Nothing (SLam "$b" Nothing (Parser.notValue (SApp (SApp (SPrimitive PEqInt) (SVar "$a")) (SVar "$b"))))), ("<=", Nothing, SLam "$a" Nothing (SLam "$b" Nothing (Parser.notValue (SApp (SApp (SPrimitive PLtInt) (SVar "$b")) (SVar "$a"))))), (">", Nothing, SLam "$a" Nothing (SLam "$b" Nothing (SApp (SApp (SPrimitive PLtInt) (SVar "$b")) (SVar "$a")))), (">=", Nothing, SLam "$a" Nothing (SLam "$b" Nothing (Parser.notValue (SApp (SApp (SPrimitive PLtInt) (SVar "$a")) (SVar "$b"))))), ("&&", Nothing, SLam "$a" Nothing (SLam "$b" Nothing (Parser.conditional (SVar "$a") (SVar "$b") (SBoolLit False)))), ("||", Nothing, SLam "$a" Nothing (SLam "$b" Nothing (Parser.conditional (SVar "$a") (SBoolLit True) (SVar "$b"))))]
            )
        )
        Nothing
        MlfHaskellV1
        emptySourceFrontendDecls

validateLocalDatatypes :: String -> [DataDecl] -> Either String ()
validateLocalDatatypes owner =
  mapM_
    ( \declaration -> do
        let name = D.datatypeName declaration; booleans = ["True", "False"]
        when (elem eqString name primitiveTypeNames) (Left (owner ++ ": cannot redefine a primitive type: " ++ name))
        when (elem eqString name booleans) (Left (owner ++ ": reserved data type name"))
        mapM_
          ( \constructor ->
              let n = D.constructorName constructor
               in when (elem eqString n booleans) (Left (owner ++ ": cannot redefine a primitive constructor: " ++ n))
          )
          (D.datatypeConstructors declaration)
    )

validateSynonymRhs :: String -> SType -> Either String ()
validateSynonymRhs name ty =
  case ty of
    STVar _ -> Right ()
    SBottom -> Left ("bottom type (bot) is not allowed in type synonym " ++ name)
    SBottomKind _ -> Left ("bottom type (bot) is not allowed in type synonym " ++ name)
    SArrow a b ->
      do
        validateSynonymRhs name a
        validateSynonymRhs name b
    SCon _ args -> mapM_ (validateSynonymRhs name) args
    STypeApp _ _ -> case D.collectSTypeSpine ty [] of
      (hd, args) -> do
        validateSynonymRhs name hd
        mapM_ (validateSynonymRhs name) args
    SQualified _ _ -> Left ("qualified types (=>) are not allowed in type synonym " ++ name)
    SForall flag _ bound body ->
      do
        case (flag, bound) of
          (Flexible, SBottom) -> Right ()
          (Flexible, SBottomKind _) -> Right ()
          _ -> validateSynonymRhs name bound
        validateSynonymRhs name body

validateLocalTypeSynonyms :: String -> [TypeSynonymDecl] -> Either String ()
validateLocalTypeSynonyms = validateLocalTypeSynonymsWith False

validateLocalTypeSynonymsWith allowed owner =
  mapM_
    ( \(TypeSynonymDecl name params rhs) ->
        do
          let booleans = ["True", "False"]
              paramNames = map fst params
          when
            ( elem eqString name primitiveTypeNames
                && not
                  ( allowed
                      && eqString owner "MLF.Base.Internal"
                      && eqString name "String"
                      && null params
                      && case rhs of
                        SCon list [SCon ch []] -> eqString list "[]" && (eqString ch "Prim.Char" || eqString ch "Char")
                        _ -> False
                  )
            )
            (Left (owner ++ ": cannot redefine a primitive type: " ++ name))
          when
            (elem eqString name booleans)
            (Left (owner ++ ": reserved type synonym name"))
          unless
            (length paramNames == Set.size (Set.fromList compareString paramNames))
            (Left (owner ++ ": duplicate type synonym parameter in " ++ name))
          case Parser.freeTypeNames paramNames rhs of
            [] -> Right ()
            v : _ -> Left (owner ++ ": unbound type variable in type synonym " ++ (name ++ (": " ++ v)))
          validateSynonymRhs name rhs
    )

locals :: SourceModule -> Either String Interface
locals = localsWith False

localsWith allowed source =
  do
    validateLocalDatatypes (moduleIdentity source) (sourceDatatypes source)
    let synonyms = sourceTypeSynonyms (sourceFrontendDecls source)
    when (not (null synonyms)) (validateLocalTypeSynonymsWith (allowed && Lexer.isMlfHaskellSyntax (sourceSyntax source)) (moduleIdentity source) synonyms)
    let entity = Entity (moduleIdentity source)
    let values = map (\value -> entity (valueName value) Value) (sourceValues source)
    let datatypes =
          concatMap
            ( \declaration ->
                entity (D.datatypeName declaration) Datatype
                  : map
                    ( \constructor ->
                        entity
                          (D.constructorName constructor)
                          (Constructor (D.datatypeName declaration))
                    )
                    (D.datatypeConstructors declaration)
            )
            (sourceDatatypes source)
    let classes =
          concatMap
            ( \klass ->
                entity (className klass) Class
                  : map
                    (\method -> entity (fst method) (Method (className klass)))
                    (classMethods klass)
            )
            (sourceClasses source)
    let synonymEntities = map (\(TypeSynonymDecl n _ _) -> entity n TypeSynonym) synonyms
        recordDecls = sourceRecordFields (sourceFrontendDecls source)
        recordFieldEntities =
          if null recordDecls
            then []
            else
              map
                (\(tyName, fname) -> entity fname (FieldSelector tyName))
                ( nubBy
                    (eqPair eqString eqString)
                    ( concatMap
                        (\(RecordFieldDecl tyName _ fnames) -> map (\f -> (tyName, f)) fnames)
                        recordDecls
                    )
                )
    let entries = append values (append datatypes (append classes (append synonymEntities recordFieldEntities)))
    -- The interface map uses the exact namespace/spelling key needed by
    -- duplicate admission. Reuse it instead of a second inventory scan.
    let declared = interface entries
    unless
      (length entries == M.size (interfaceMap declared))
      (Left (moduleIdentity source ++ ": duplicate declaration"))
    uniqueInterface (moduleIdentity source) declared

implicitMode :: PreludeMode -> Bool
implicitMode ImplicitPrelude = True
implicitMode NoImplicitPrelude = False

hasExternalPrelude :: Map String Interface -> Map String Interface -> Bool
hasExternalPrelude localMap exports =
  M.member compareString "Prelude" exports
    && not (M.member compareString "Prelude" localMap)

implicitMlfFacade mode source =
  implicitMlfFacadeWith False mode source

implicitMlfFacadeWith customPrelude mode source =
  Lexer.isMlfHaskellSyntax (sourceSyntax source)
    && implicitMode mode
    && not customPrelude
    && not (any (\entry -> eqString (importedModule entry) "MLF.Primitive") (sourceImports source))

implicitBasePrelude customPrelude mode source =
  Lexer.isMlfHaskellSyntax (sourceSyntax source)
    && implicitMode mode
    && customPrelude
    && not (eqString (moduleIdentity source) "Prelude")
    && not (any (\entry -> eqString (importedModule entry) "Prelude" || eqString (importedModule entry) "MLF.Primitive") (sourceImports source))

implicitFacadeFor customPrelude mode source =
  implicitMlfFacadeWith customPrelude mode source
    || implicitBasePrelude customPrelude mode source

importsFor mode source = importsForWith False mode source

importsForWith customPrelude mode source =
  if isBuiltinModule (moduleIdentity source)
    then sourceImports source
    else
      let imports = sourceImports source
          -- Only compiler-generated references can use this unlexable alias.
          -- Its dependency edge supplies genuine builtin instances even with
          -- NoImplicitPrelude, without exposing ordinary facade names.
          intrinsic = Import "MLF.Primitive" True (Just "$MLF.Intrinsics") Everything
          withIntrinsic = intrinsic : imports
       in if implicitBasePrelude customPrelude mode source
            then Import "Prelude" False Nothing Everything : withIntrinsic
            else
              if implicitMlfFacadeWith customPrelude mode source
                then Import "MLF.Primitive" False Nothing Everything : withIntrinsic
                else withIntrinsic

qualify name (Interface entries) =
  Interface
    ( M.fromList
        compareKey
        ( map
            ( \entry ->
                case entry of
                  ((namespace, spelling), entities) ->
                    ((namespace, name ++ ("." ++ spelling)), entities)
            )
            (M.toList entries)
        )
    )

-- Local names shadow only the ordinary, synthetic facade import. Explicit
-- imports (including competing unqualified selections) retain their entities.
importedScope implicit local entry selected =
  let qualified = qualify (fromMaybe (importedModule entry) (importAlias entry)) selected
      ordinary =
        if implicit && (eqString (importedModule entry) "MLF.Primitive" || eqString (importedModule entry) "Prelude")
          then
            Interface
              ( M.filterWithKey
                  (\key _ -> not (M.member compareKey key (interfaceMap local)))
                  (interfaceMap selected)
              )
          else selected
   in if importQualified entry then qualified else union ordinary qualified

scope ::
  PreludeMode ->
  Map String Interface ->
  SourceModule ->
  Interface ->
  Either String Interface
scope = scopeWith False

scopeWith ::
  Bool ->
  PreludeMode ->
  Map String Interface ->
  SourceModule ->
  Interface ->
  Either String Interface
scopeWith customPrelude mode exports source local =
  do
    imported <-
      mapM
        ( \entry ->
            do
              provided <-
                case M.lookup compareString (importedModule entry) exports of
                  Nothing -> Left ("unknown imported module " ++ importedModule entry)
                  Just env -> Right env
              let available = importInterface source entry provided
              selected <-
                if isBuiltinModule (moduleIdentity source)
                  then Right (partialImport available (importSelection entry))
                  else selectImport available (importSelection entry)
              Right (importedScope (implicitFacadeFor customPrelude mode source) local entry selected)
        )
        (importsForWith customPrelude mode source)
    Right (foldr union (union local (qualify (moduleIdentity source) local)) imported)

sourceReference name = if Lexer.textStartsAt name 0 "$MLF.Source." then stringSlice name 12 (stringLength name - 12) else name

label entity = (owner entity ++ ("." ++ spelling entity))

lookupEntity namespace name env =
  case Set.toList (lookupEntities namespace (sourceReference name) env) of
    [] -> Left ("name is not in scope: " ++ name)
    [entity] -> Right entity
    entities ->
      Left ("ambiguous name " ++ (name ++ (": " ++ intercalate ", " (map label entities))))

isConstructor entity =
  case role entity of
    Constructor _ -> True
    Boolean _ -> True
    _ -> False

selectItem :: Bool -> Interface -> Export -> Either String Interface
selectItem hiding env item =
  case item of
    ExportValue name ->
      do
        entity <- lookupEntity Terms name env
        Right (interface [entity])
    ExportType name Abstract ->
      if hiding
        then do
          let matches =
                Set.union
                  compareEntity
                  (lookupEntities Types name env)
                  (Set.filter isConstructor (lookupEntities Terms name env))
          when (Set.null matches) (Left ("name is not exported: " ++ name))
          Right (interface (Set.toList matches))
        else selectType env name Abstract
    ExportType name members -> selectType env name members
    ExportModule _ -> Left "module re-exports are only allowed in export lists"

selectType env name members =
  do
    ty <- lookupEntity Types name env
    when
      (isRole TypeSynonym ty && case members of Abstract -> False; _ -> True)
      (Left ("type synonym cannot use a member list: " ++ name))
    let children =
          Set.toList
            ( visibleMatching
                ( \entity ->
                    eqMaybe
                      (eqPair eqString eqString)
                      (parent entity)
                      (Just (owner ty, spelling ty))
                )
                env
            )
    chosen <-
      case members of
        Abstract -> Right []
        AllMembers -> Right children
        Members names ->
          mapM
            ( \child ->
                case filter (\entity -> eqString child (spelling entity)) children of
                  [entity] -> Right entity
                  _ -> Left (child ++ (" is not a visible member of " ++ name))
            )
            names
    Right (interface (ty : chosen))

selectImport :: Interface -> Selection -> Either String Interface
selectImport env selection =
  case selection of
    Everything -> Right env
    Only items ->
      foldM
        ( \acc item ->
            do
              selected <- selectItem False env item
              Right (union acc selected)
        )
        emptyInterface
        items
    Hiding items ->
      do
        hidden <-
          foldM
            ( \acc item ->
                do
                  selected <- selectItem True env item
                  Right (union acc selected)
            )
            emptyInterface
            items
        let omitted = visible hidden
        Right
          ( Interface
              ( M.mapMaybe
                  ( \entities ->
                      let remaining = Set.difference compareEntity entities omitted
                       in if Set.null remaining then Nothing else Just remaining
                  )
                  (interfaceMap env)
              )
          )

hasDot :: String -> Int -> Bool
hasDot name index =
  ((index < stringLength name) && ((stringCodeAt name index == 46) || hasDot name (index + 1)))

showsPrecEntity :: Entity
showsPrecEntity = Entity "MLF.Primitive" "showsPrec" (Method "Show")

isHiddenPrimitiveEntity :: Entity -> Bool
isHiddenPrimitiveEntity e = compareEntity e showsPrecEntity == 0

-- A host may supply an already qualified environment. Filter by entity
-- under every key so aliases cannot expose the hidden method.
publicPrimitiveInterface :: Interface -> Interface
publicPrimitiveInterface (Interface entries) =
  Interface
    ( M.mapMaybe
        ( \entities ->
            let kept = Set.filter (\e -> not (isHiddenPrimitiveEntity e)) entities
             in if Set.null kept then Nothing else Just kept
        )
        entries
    )

interfaceForSyntax :: SourceSyntax -> Interface -> Interface
interfaceForSyntax syntax env =
  if Lexer.isMlfHaskellSyntax syntax then env else publicPrimitiveInterface env

intrinsicImport entry =
  importQualified entry
    && eqString (importedModule entry) "MLF.Primitive"
    && eqMaybe eqString (importAlias entry) (Just "$MLF.Intrinsics")

importInterface source entry env =
  if intrinsicImport entry
    then publicPrimitiveInterface env
    else interfaceForSyntax (sourceSyntax source) env

exportsFor mode source local env = exportsForWith False mode source local env

exportsForWith customPrelude mode source local env =
  case sourceExports source of
    Nothing -> Right local
    Just items ->
      do
        let aliases =
              moduleIdentity source
                : map
                  (\entry -> fromMaybe (importedModule entry) (importAlias entry))
                  (importsForWith customPrelude mode source)
        exported <- foldM (exportItem aliases env) emptyInterface items
        uniqueInterface (moduleIdentity source) exported

exportItem aliases env acc item =
  case item of
    ExportModule name ->
      do
        unless
          (elem eqString name aliases)
          (Left ("cannot re-export unimported module " ++ name))
        let entries =
              concatMap
                ( \entry ->
                    case entry of
                      ((namespace, spelling), entities) ->
                        if hasDot spelling 0
                          then []
                          else
                            filter
                              ( \entity ->
                                  Set.member
                                    compareEntity
                                    entity
                                    (lookupEntities namespace (name ++ ("." ++ spelling)) env)
                              )
                              (Set.toList entities)
                )
                (interfaceEntries env)
        Right (union acc (interface entries))
    _ ->
      do
        selected <- selectItem False env item
        Right (union acc selected)

namespacePart namespace (Interface entries) =
  Interface (M.filterWithKey (\key _ -> (compareSpace (fst key) namespace == 0)) entries)

eqInterface a b =
  M.eqMap
    (\x y -> (compareKey x y == 0))
    (Set.eqSet (\x y -> (compareEntity x y == 0)))
    (interfaceMap a)
    (interfaceMap b)

-- During namespace discovery a selector denotes all currently known candidate
-- identities. Missing names and ambiguity are diagnosed only after convergence.
-- Types are solved first: member hiding then has fixed parent identities and
-- the term equations are monotone even through cyclic re-exports.
partialSelectItem hiding env item =
  case item of
    ExportModule _ -> emptyInterface
    ExportValue name -> interface (Set.toList (lookupEntities Terms name env))
    ExportType name Abstract ->
      if hiding
        then
          interface
            ( Set.toList
                ( Set.union
                    compareEntity
                    (lookupEntities Types name env)
                    (Set.filter isConstructor (lookupEntities Terms name env))
                )
            )
        else interface (Set.toList (lookupEntities Types name env))
    ExportType name members ->
      let types = lookupEntities Types name env
       in let parents = map (\entity -> (owner entity, spelling entity)) (Set.toList types)
           in let children =
                    Set.toList
                      ( visibleMatching
                          ( \entity ->
                              case parent entity of
                                Nothing -> False
                                Just identity -> elem (eqPair eqString eqString) identity parents
                          )
                          env
                      )
               in let chosen =
                        case members of
                          Abstract -> []
                          AllMembers -> children
                          Members names -> filter (\entity -> elem eqString (spelling entity) names) children
                   in interface (append (Set.toList types) chosen)

partialImport env selection =
  case selection of
    Everything -> env
    Only items ->
      foldl (\acc item -> union acc (partialSelectItem False env item)) emptyInterface items
    Hiding items ->
      let omitted =
            visible
              ( foldl
                  (\acc item -> union acc (partialSelectItem True env item))
                  emptyInterface
                  items
              )
       in Interface
            ( M.mapMaybe
                ( \entities ->
                    let remaining = Set.difference compareEntity entities omitted
                     in if Set.null remaining then Nothing else Just remaining
                )
                (interfaceMap env)
            )

partialScope mode exports source local = partialScopeWith False mode exports source local

partialScopeWith customPrelude mode exports source local =
  let imported =
        map
          ( \entry ->
              let provided = M.findWithDefault compareString emptyInterface (importedModule entry) exports
                  selected = partialImport (importInterface source entry provided) (importSelection entry)
               in importedScope (implicitFacadeFor customPrelude mode source) local entry selected
          )
          (importsForWith customPrelude mode source)
   in foldr union (union local (qualify (moduleIdentity source) local)) imported

partialExports mode source local env = partialExportsWith False mode source local env

partialExportsWith customPrelude mode source local env =
  case sourceExports source of
    Nothing -> local
    Just items ->
      foldl
        ( \acc item ->
            case item of
              ExportModule name ->
                let aliases =
                      moduleIdentity source
                        : map
                          (\entry -> fromMaybe (importedModule entry) (importAlias entry))
                          (importsForWith customPrelude mode source)
                 in if elem eqString name aliases
                      then case exportItem aliases env acc item of
                        Left _ -> acc
                        Right selected -> selected
                      else acc
              _ -> union acc (partialSelectItem False env item)
        )
        emptyInterface
        items

settleExports ::
  PreludeMode ->
  Bool ->
  Map String Interface ->
  Map String Interface ->
  Map String Interface ->
  [SourceModule] ->
  Map String Interface ->
  Map String Interface
settleExports mode typePhase external typeExports localMap modules current =
  let customPrelude = hasExternalPrelude localMap external
      entries =
        map
          ( \source ->
              let name = moduleIdentity source
               in let local = M.findWithDefault compareString emptyInterface name localMap
                   in let env =
                            partialScopeWith customPrelude mode current source local
                       in let exported = partialExportsWith customPrelude mode source local env
                           in ( name,
                                if typePhase
                                  then namespacePart Types exported
                                  else
                                    union
                                      (M.findWithDefault compareString emptyInterface name typeExports)
                                      (namespacePart Terms exported)
                              )
          )
          modules
   in let next = M.union compareString (M.fromList compareString entries) external
       in if M.eqMap eqString eqInterface current next
            then next
            else settleExports mode typePhase external typeExports localMap modules next

crateExports mode external localMap modules =
  let types = settleExports mode True external M.empty localMap modules external
   in settleExports mode False external types localMap modules types

sourceUsed source =
  let datatypes =
        concatMap
          ( \declaration ->
              D.datatypeName declaration : map D.constructorName (D.datatypeConstructors declaration)
          )
          (sourceDatatypes source)
   in let classes =
            concatMap
              (\klass -> className klass : map fst (classMethods klass))
              (sourceClasses source)
       in let values =
                concatMap
                  ( \value ->
                      case value of
                        (name, _, body) -> name : Desugar.allNames body
                  )
                  (sourceValues source)
           in let methods =
                    concatMap
                      ( \inst ->
                          concatMap
                            (\method -> fst method : Desugar.allNames (snd method))
                            (instanceMethods inst)
                      )
                      (sourceInstances source)
               in let decls = sourceFrontendDecls source
                      synonyms = map (\(TypeSynonymDecl n _ _) -> n) (sourceTypeSynonyms decls)
                      recFields = concatMap (\(RecordFieldDecl _ _ fs) -> fs) (sourceRecordFields decls)
                      defBodies = concatMap (\(_, _, e) -> Desugar.allNames e) (sourceClassDefaults decls)
                   in append
                        datatypes
                        ( append
                            classes
                            ( append
                                synonyms
                                ( append
                                    recFields
                                    ( append
                                        defBodies
                                        (append values (append methods (maybe [] Desugar.allNames (sourceBody source))))
                                    )
                                )
                            )
                        )

chooseName :: Set String -> String -> Int -> (String, Int)
chooseName used prefix index =
  let name = (prefix ++ showInt index)
   in if Set.member compareString name used
        then chooseName used prefix (index + 1)
        else (name, index + 1)

allocateName used state entity =
  case state of
    (entries, index) ->
      if ( eqString (owner entity) "MLF.Primitive"
             && ( (eqString (spelling entity) "HasCallStack" && isRole ManagedConstraint entity)
                    || (eqString (spelling entity) "CallStack" && isRole BuiltinType entity)
                    || (eqString (spelling entity) "callStack" && isRole Value entity)
                )
         )
        then
          ( M.insert
              compareEntity
              entity
              ( if eqString (spelling entity) "HasCallStack"
                  then "MLFHasCallStack"
                  else if eqString (spelling entity) "CallStack" then "MLFCallStack" else "mlfCallStack"
              )
              entries,
            index
          )
        else
          if isRole BuiltinType entity
            then (M.insert compareEntity entity (spelling entity) entries, index)
            else
              let constructor =
                    case role entity of
                      Constructor _ -> True
                      _ -> False
               in let prefix =
                        if ((spaceCode (space entity) == spaceCode Types) || constructor)
                          then "ModuleEntity"
                          else "moduleEntity"
                   in let chosen = chooseName used prefix index
                       in (M.insert compareEntity entity (fst chosen) entries, snd chosen)

-- Preserve the standalone names assigned with the original 132-entry ABI.
-- Appended primitives still receive collision-checked names, after every
-- entity that was present in an older compilation of the same source.
allocateEntities :: Set String -> Set Entity -> Names
allocateEntities used entities =
  let appended entity = case role entity of
        Primitive p -> P.primitiveCode p >= 132
        BuiltinType -> eqString (spelling entity) "IOWorld"
        _ -> False
   in case partition appended (Set.toList entities) of
        (extra, established) ->
          Names
            ( fst
                ( foldl
                    (allocateName used)
                    (M.empty, 0)
                    (append established extra)
                )
            )

freshNames modules entities =
  allocateEntities (Set.fromList compareString (concatMap sourceUsed modules)) entities

-- Resolve the genuine facade alone, without subjecting standalone abstract
-- nominal annotations to module lookup. The caller supplies every user name.
standaloneBuiltinScope :: [String] -> Either String (Bindings, Interface, Renamed)
standaloneBuiltinScope = standaloneBuiltinScopeFor SharedHaskellV1

standaloneBuiltinScopeFor :: SourceSyntax -> [String] -> Either String (Bindings, Interface, Renamed)
standaloneBuiltinScopeFor syntax userNames = do
  declared <- locals primitiveSource
  let env = union declared (interface sharedPrimitiveEntities)
  let used = Set.fromList compareString (append userNames (sourceUsed primitiveSource))
  let names = resolveNames (allocateEntities used (visible env))
  renamed <- renameModule names env env primitiveSource
  Right (names, interfaceForSyntax syntax env, renamed)

resolvedName (Names names) entity =
  case M.lookup compareEntity entity names of
    Nothing -> Left ("missing module identity: " ++ label entity)
    Just name -> Right name

collectTypeAppSpine :: SType -> (SType, [SType])
collectTypeAppSpine ty = collectTypeAppSpineInto ty []

collectTypeAppSpineInto :: SType -> [SType] -> (SType, [SType])
collectTypeAppSpineInto ty args =
  case ty of
    STypeApp f a -> collectTypeAppSpineInto f (a : args)
    SCon name inner -> (SCon name [], append inner args)
    _ -> (ty, args)

stypeFreeVars :: SType -> Set String
stypeFreeVars ty = Set.fromList compareString (Parser.freeTypeNames [] ty)

freshTypeVar :: Set String -> String -> String
freshTypeVar avoid base = freshTypeVarAt avoid base 0

freshTypeVarAt :: Set String -> String -> Int -> String
freshTypeVarAt avoid base index =
  let candidate = (base ++ showInt index)
   in if Set.member compareString candidate avoid
        then freshTypeVarAt avoid base (index + 1)
        else candidate

substSType :: Set String -> Map String SType -> SType -> SType
substSType avoid subst ty =
  if (M.null subst && Set.null avoid)
    then ty
    else case ty of
      STVar n -> M.findWithDefault compareString ty n subst
      SBottom -> SBottom
      SBottomKind k -> SBottomKind k
      SArrow a b -> SArrow (substSType avoid subst a) (substSType avoid subst b)
      SCon c args -> D.applySTypeCon c (map (substSType avoid subst) args)
      STypeApp _ _ ->
        case D.collectSTypeSpine ty [] of
          (hd, spine) -> D.applySTypeArgs (substSType avoid subst hd) (map (substSType avoid subst) spine)
      SQualified ps body ->
        SQualified
          (map (substSPredicate avoid subst) ps)
          (substSType avoid subst body)
      SForall flag v bound body ->
        let bound' = substSType avoid subst bound
            substBody = M.delete compareString v subst
            substFree = Set.unions compareString (map stypeFreeVars (M.elems substBody))
            needsRename = (Set.member compareString v substFree || Set.member compareString v avoid)
         in if needsRename
              then
                let allAvoid =
                      Set.union
                        compareString
                        avoid
                        ( Set.union
                            compareString
                            substFree
                            ( Set.union
                                compareString
                                (stypeFreeVars body)
                                (Set.fromList compareString (M.keys subst))
                            )
                        )
                    v' = freshTypeVar allAvoid v
                    avoid' = Set.insert compareString v' allAvoid
                    body' = substSType avoid' (M.insert compareString v (STVar v') substBody) body
                 in SForall flag v' bound' body'
              else SForall flag v bound' (substSType (Set.insert compareString v avoid) substBody body)

substSPredicate :: Set String -> Map String SType -> SPredicate -> SPredicate
substSPredicate avoid subst pred =
  case pred of
    SPredicate c args -> SPredicate c (map (substSType avoid subst) args)
    SQuantifiedPredicate vars ctx c args ->
      let freeInPred =
            Set.union
              compareString
              (Set.fromList compareString (Parser.freePredicateNames [] pred))
              (Set.fromList compareString (map fst vars))
          go curAvoid curSubst revVars remaining =
            case remaining of
              [] ->
                SQuantifiedPredicate
                  (reverse revVars)
                  (map (substSPredicate curAvoid curSubst) ctx)
                  c
                  (map (substSType curAvoid curSubst) args)
              (v, mk) : more ->
                let substBody = M.delete compareString v curSubst
                    substFree = Set.unions compareString (map stypeFreeVars (M.elems substBody))
                    needsRename = Set.member compareString v substFree || Set.member compareString v curAvoid
                 in if needsRename
                      then
                        let allAvoid =
                              Set.union
                                compareString
                                curAvoid
                                ( Set.union
                                    compareString
                                    substFree
                                    ( Set.union
                                        compareString
                                        freeInPred
                                        (Set.fromList compareString (M.keys curSubst))
                                    )
                                )
                            v' = freshTypeVar allAvoid v
                            avoid' = Set.insert compareString v' allAvoid
                            subst' = M.insert compareString v (STVar v') substBody
                         in go avoid' subst' ((v', mk) : revVars) more
                      else go (Set.insert compareString v curAvoid) substBody ((v, mk) : revVars) more
       in go avoid subst [] vars

-- Resolution threads the synonym cache left-to-right. Do not retain a
-- continuation for every argument in a type application or premise list.
resolveDfsList ::
  forall a.
  (Map String TypeSynonymDecl -> a -> Either String (a, Map String TypeSynonymDecl)) ->
  Map String TypeSynonymDecl ->
  [a] ->
  Either String ([a], Map String TypeSynonymDecl)
resolveDfsList resolve initial items =
  let loop cache acc pending = case pending of
        [] -> Right (reverse acc, cache)
        x : rest -> do
          (value, next) <- resolve cache x
          let acc' = value : acc
          seq next (seq acc' (loop next acc' rest))
   in loop initial [] items

resolveTypeDfsList ::
  Bindings ->
  Map String (String, Interface, TypeSynonymDecl) ->
  Interface ->
  Set String ->
  Set String ->
  Map String TypeSynonymDecl ->
  [SType] ->
  Either String ([SType], Map String TypeSynonymDecl)
resolveTypeDfsList bindings rawLocals env avoid visiting =
  resolveDfsList (resolveTypeDfs bindings rawLocals env avoid visiting)

resolvePredicateDfsList ::
  Bindings ->
  Map String (String, Interface, TypeSynonymDecl) ->
  Interface ->
  Set String ->
  Set String ->
  Map String TypeSynonymDecl ->
  [SPredicate] ->
  Either String ([SPredicate], Map String TypeSynonymDecl)
resolvePredicateDfsList bindings rawLocals env avoid visiting =
  resolveDfsList (resolvePredicateDfs bindings rawLocals env avoid visiting)

resolvePredicateDfs ::
  Bindings ->
  Map String (String, Interface, TypeSynonymDecl) ->
  Interface ->
  Set String ->
  Set String ->
  Map String TypeSynonymDecl ->
  SPredicate ->
  Either String (SPredicate, Map String TypeSynonymDecl)
resolvePredicateDfs bindings rawLocals env avoid visiting expanded pred =
  case pred of
    SPredicate name arguments ->
      do
        entity <- lookupClassEntity name env
        unless (isRole Class entity || isRole ManagedConstraint entity) (Left ("not a class: " ++ name))
        when
          (isRole ManagedConstraint entity && not (null arguments))
          (Left "HasCallStack does not take type arguments")
        name' <- bindingSpelling bindings entity
        (arguments', exp1) <- resolveTypeDfsList bindings rawLocals env avoid visiting expanded arguments
        Right (SPredicate name' arguments', exp1)
    SQuantifiedPredicate vars ctx name arguments ->
      do
        checkQuantifiedWidth vars ctx
        entity <- lookupClassEntity name env
        when (isRole ManagedConstraint entity) (Left "HasCallStack is not allowed in quantified constraints")
        unless (isRole Class entity) (Left ("not a class: " ++ name))
        name' <- bindingSpelling bindings entity
        let avoid' = Set.union compareString avoid (Set.fromList compareString (map fst vars))
        (ctx', exp1) <- resolvePredicateDfsList bindings rawLocals env avoid' visiting expanded ctx
        (arguments', exp2) <- resolveTypeDfsList bindings rawLocals env avoid' visiting exp1 arguments
        Right (SQuantifiedPredicate vars ctx' name' arguments', exp2)

resolveTypeDfs ::
  Bindings ->
  Map String (String, Interface, TypeSynonymDecl) ->
  Interface ->
  Set String ->
  Set String ->
  Map String TypeSynonymDecl ->
  SType ->
  Either String (SType, Map String TypeSynonymDecl)
resolveTypeDfs bindings rawLocals env avoid visiting expanded ty =
  case ty of
    SArrow a b ->
      do
        (a', exp1) <- resolveTypeDfs bindings rawLocals env avoid visiting expanded a
        (b', exp2) <- resolveTypeDfs bindings rawLocals env avoid visiting exp1 b
        Right (SArrow a' b', exp2)
    SForall flag variable bound body ->
      do
        (bound', exp1) <- resolveTypeDfs bindings rawLocals env avoid visiting expanded bound
        (body', exp2) <-
          resolveTypeDfs
            bindings
            rawLocals
            env
            (Set.insert compareString variable avoid)
            visiting
            exp1
            body
        Right (SForall flag variable bound' body', exp2)
    SQualified predicates body ->
      do
        (resolved, exp1) <- resolvePredicateDfsList bindings rawLocals env avoid visiting expanded predicates
        (body', exp2) <- resolveTypeDfs bindings rawLocals env avoid visiting exp1 body
        Right (SQualified resolved body', exp2)
    SCon _ _ -> resolveTypeAppDfs bindings rawLocals env avoid visiting expanded ty
    STypeApp _ _ -> resolveTypeAppDfs bindings rawLocals env avoid visiting expanded ty
    _ -> Right (ty, expanded)

resolveTypeAppDfs ::
  Bindings ->
  Map String (String, Interface, TypeSynonymDecl) ->
  Interface ->
  Set String ->
  Set String ->
  Map String TypeSynonymDecl ->
  SType ->
  Either String (SType, Map String TypeSynonymDecl)
resolveTypeAppDfs bindings rawLocals env avoid visiting expanded ty =
  case collectTypeAppSpine ty of
    (headTy, spineArgs) ->
      do
        (args', exp1) <- resolveTypeDfsList bindings rawLocals env avoid visiting expanded spineArgs
        case headTy of
          SCon constructor [] ->
            if D.sourceBuiltinType constructor
              then Right (D.applySTypeCon constructor args', exp1)
              else case trustedPrimitiveType constructor of
                Just entity -> do
                  renamed <- bindingSpelling bindings entity
                  Right (SCon renamed args', exp1)
                Nothing -> do
                  entity <- lookupEntity Types constructor env
                  if (isRole Class entity || isRole ManagedConstraint entity)
                    then Left ("class used as a type constructor: " ++ constructor)
                    else
                      if isRole TypeSynonym entity
                        then do
                          target <- bindingSpelling bindings entity
                          when
                            (Set.member compareString target visiting)
                            (Left ("cyclic type synonym: " ++ constructor))
                          (decl, exp2) <-
                            case M.lookup compareString target exp1 of
                              Just found -> Right (found, exp1)
                              Nothing ->
                                case M.lookup compareString target rawLocals of
                                  Nothing -> Left ("missing type synonym definition: " ++ label entity)
                                  Just (modPath, synEnv, TypeSynonymDecl _ synParams synRhs) ->
                                    do
                                      (expandedRhs, expInner) <-
                                        mapLeft
                                          (\message -> (modPath ++ (": " ++ message)))
                                          ( resolveTypeDfs
                                              bindings
                                              rawLocals
                                              synEnv
                                              (Set.fromList compareString (map fst synParams))
                                              (Set.insert compareString target visiting)
                                              exp1
                                              synRhs
                                          )
                                      let finished = TypeSynonymDecl target synParams expandedRhs
                                      Right (finished, M.insert compareString target finished expInner)
                          case decl of
                            TypeSynonymDecl _ params rhs ->
                              let arity = length params
                               in if length args' < arity
                                    then
                                      Left
                                        ( "partially applied type synonym "
                                            ++ ( constructor
                                                   ++ ( ": expects "
                                                          ++ ( showInt arity
                                                                 ++ (" arguments, got " ++ showInt (length args'))
                                                             )
                                                      )
                                               )
                                        )
                                    else case splitAt arity args' of
                                      (usedArgs, extraArgs) ->
                                        let subst =
                                              M.fromList
                                                compareString
                                                (zip (map fst params) usedArgs)
                                            substituted = substSType avoid subst rhs
                                         in Right (D.applySTypeArgs substituted extraArgs, exp2)
                        else do
                          renamed <- bindingSpelling bindings entity
                          Right (SCon renamed args', exp1)
          _ ->
            do
              (head', exp2) <- resolveTypeDfs bindings rawLocals env avoid visiting exp1 headTy
              Right (D.applySTypeArgs head' args', exp2)

resolveType :: Bindings -> Interface -> SType -> Either String SType
resolveType names env ty =
  case ty of
    SArrow a b ->
      do
        a' <- resolveType names env a
        b' <- resolveType names env b
        Right (SArrow a' b')
    SCon constructor arguments ->
      do
        name <-
          if D.sourceBuiltinType constructor
            then Right constructor
            else case trustedPrimitiveType constructor of
              Just entity -> bindingSpelling names entity
              Nothing -> do
                entity <- lookupEntity Types constructor env
                if (isRole Class entity || isRole ManagedConstraint entity)
                  then Left ("class used as a type constructor: " ++ constructor)
                  else bindingSpelling names entity
        arguments' <- traverseEither (resolveType names env) arguments
        Right (D.applySTypeCon name arguments')
    STypeApp _ _ ->
      case D.collectSTypeSpine ty [] of
        (hd, spine) ->
          do
            hd' <- resolveType names env hd
            spine' <- traverseEither (resolveType names env) spine
            Right (D.applyArrowSTypeArgs hd' spine')
    SForall flag variable bound body ->
      do
        bound' <- resolveType names env bound
        body' <- resolveType names env body
        Right (SForall flag variable bound' body')
    SQualified predicates body ->
      do
        predicates' <- traverseEither (resolvePredicate names env) predicates
        body' <- resolveType names env body
        Right (SQualified predicates' body')
    _ -> Right ty

resolveTypeIn :: FrontendContext -> Set String -> Bindings -> Interface -> SType -> Either String SType
resolveTypeIn ctx avoid names env ty =
  if M.null (contextSynonyms ctx)
    then resolveType names env ty
    else
      mapEither
        fst
        (resolveTypeDfs names M.empty env avoid Set.empty (contextSynonyms ctx) ty)

trustedPrimitiveClass :: String -> Maybe Entity
trustedPrimitiveClass name =
  if eqString name "$MLF.Primitive.Eq"
    then Just (Entity "MLF.Primitive" "Eq" Class)
    else
      if eqString name "$MLF.Primitive.Ord"
        then Just (Entity "MLF.Primitive" "Ord" Class)
        else
          if eqString name "$MLF.Primitive.Show"
            then Just (Entity "MLF.Primitive" "Show" Class)
            else Nothing

derivingClassName :: String -> Maybe String
derivingClassName name =
  if Lexer.textStartsAt name 0 "$MLF.Deriving."
    then Just (stringSlice name 14 (stringLength name - 14))
    else Nothing

trustedPrimitiveType :: String -> Maybe Entity
trustedPrimitiveType name =
  if eqString name "$MLF.Primitive.Ordering"
    then Just (Entity "MLF.Primitive" "Ordering" Datatype)
    else
      if eqString name "$MLF.Primitive.Char"
        then Just (Entity "Prelude" "Char" BuiltinType)
        else Nothing

trustedPrimitiveConstructor :: String -> Maybe Entity
trustedPrimitiveConstructor name =
  if eqString name "$MLF.Primitive.LT"
    then Just (Entity "MLF.Primitive" "LT" (Constructor "Ordering"))
    else
      if eqString name "$MLF.Primitive.EQ"
        then Just (Entity "MLF.Primitive" "EQ" (Constructor "Ordering"))
        else
          if eqString name "$MLF.Primitive.GT"
            then Just (Entity "MLF.Primitive" "GT" (Constructor "Ordering"))
            else Nothing

trustedPrimitiveTerm :: String -> Maybe Entity
trustedPrimitiveTerm name =
  if eqString name "$showAppend" || eqString name "$showListWith" || eqString name "$showLitChar" || eqString name "$showSigned" || eqString name "$showDouble" || eqString name "$collectionMap" || eqString name "$collectionBind" || eqString name "$collectionEq"
    then Just (Entity "MLF.Primitive" name Value)
    else
      if eqString name "showsPrec"
        then Just showsPrecEntity
        else Nothing

lookupClassEntity :: String -> Interface -> Either String Entity
lookupClassEntity name env =
  case trustedPrimitiveClass name of
    Just entity -> Right entity
    Nothing ->
      case derivingClassName name of
        Just raw -> do
          entity <- lookupEntity Types raw env
          ensure
            ( isRole Class entity
                && eqString (owner entity) "MLF.Primitive"
                && elem eqString (spelling entity) ["Eq", "Ord", "Show"]
            )
            ("deriving only supports MLF.Primitive Eq, Ord, and Show: " ++ raw)
          Right entity
        Nothing -> lookupEntity Types name env

isDerivedMarker :: SPredicate -> Bool
isDerivedMarker predicate@(SPredicate name args) =
  (eqString name "$MLF.Derived" && null args) || isJust (Surface.viaType [predicate])
isDerivedMarker (SQuantifiedPredicate _ _ _ _) = False

resolvePredicate :: Bindings -> Interface -> SPredicate -> Either String SPredicate
resolvePredicate names env predicate =
  case predicate of
    SPredicate name arguments ->
      if isDerivedMarker predicate
        then mapEither (SPredicate name) (mapM (resolveType names env) arguments)
        else do
          entity <- lookupClassEntity name env
          unless (isRole Class entity || isRole ManagedConstraint entity) (Left ("not a class: " ++ name))
          when
            (isRole ManagedConstraint entity && not (null arguments))
            (Left "HasCallStack does not take type arguments")
          name' <- bindingSpelling names entity
          arguments' <- traverseEither (resolveType names env) arguments
          Right (SPredicate name' arguments')
    SQuantifiedPredicate vars ctx name arguments ->
      do
        checkQuantifiedWidth vars ctx
        entity <- lookupClassEntity name env
        when (isRole ManagedConstraint entity) (Left "HasCallStack is not allowed in quantified constraints")
        unless (isRole Class entity) (Left ("not a class: " ++ name))
        name' <- bindingSpelling names entity
        ctx' <- traverseEither (resolvePredicate names env) ctx
        arguments' <- traverseEither (resolveType names env) arguments
        Right (SQuantifiedPredicate vars ctx' name' arguments')

resolvePredicateIn :: FrontendContext -> Set String -> Bindings -> Interface -> SPredicate -> Either String SPredicate
resolvePredicateIn ctx avoid names env predicate =
  if M.null (contextSynonyms ctx)
    then resolvePredicate names env predicate
    else case predicate of
      SPredicate name arguments ->
        if isDerivedMarker predicate
          then mapEither (SPredicate name) (mapM (resolveTypeIn ctx avoid names env) arguments)
          else do
            entity <- lookupClassEntity name env
            unless (isRole Class entity || isRole ManagedConstraint entity) (Left ("not a class: " ++ name))
            when
              (isRole ManagedConstraint entity && not (null arguments))
              (Left "HasCallStack does not take type arguments")
            name' <- bindingSpelling names entity
            arguments' <- traverseEither (resolveTypeIn ctx avoid names env) arguments
            Right (SPredicate name' arguments')
      SQuantifiedPredicate vars premises name arguments ->
        do
          checkQuantifiedWidth vars premises
          entity <- lookupClassEntity name env
          when (isRole ManagedConstraint entity) (Left "HasCallStack is not allowed in quantified constraints")
          unless (isRole Class entity) (Left ("not a class: " ++ name))
          name' <- bindingSpelling names entity
          let avoid' = Set.union compareString avoid (Set.fromList compareString (map fst vars))
          premises' <- traverseEither (resolvePredicateIn ctx avoid' names env) premises
          arguments' <- traverseEither (resolveTypeIn ctx avoid' names env) arguments
          Right (SQuantifiedPredicate vars premises' name' arguments')

freshSynonymHiddenVar :: Set String -> Map String Int -> String -> (String, Set String, Map String Int)
freshSynonymHiddenVar used counters base =
  let stem = Parser.implicitTypeVarPrefix ++ ("syn$" ++ base)
      findFrom i =
        let candidate = stem ++ showInt i
         in if Set.member compareString candidate used
              then findFrom (i + 1)
              else
                let used' = Set.insert compareString candidate used
                    counters' = M.insert compareString base (i + 1) counters
                 in seq used' (seq counters' (candidate, used', counters'))
   in case M.lookup compareString base counters of
        Nothing ->
          if Set.member compareString stem used
            then findFrom 0
            else
              let used' = Set.insert compareString stem used
                  counters' = M.insert compareString base 0 counters
               in seq used' (seq counters' (stem, used', counters'))
        Just start -> findFrom start

-- Leading quantifiers that only appear after type-synonym expansion (from the
-- synonym RHS or brought to the head via a synonym argument) must not capture
-- source-level annotations in the definition RHS.
hideLeadingForalls :: Set String -> SType -> SType
hideLeadingForalls avoid ty =
  case ty of
    SForall _ _ _ _ ->
      let initialUsed =
            foldlStrict
              (\acc v -> Set.insert compareString v acc)
              avoid
              (Parser.freeTypeVarsInOrder Set.empty ty)
          go used counters renames revBinders cur =
            case cur of
              SForall flag name bound body ->
                let bound' = Parser.renameFreeTypeVars renames bound
                 in case freshSynonymHiddenVar used counters name of
                      (hidden, used', counters') ->
                        let renames' = M.insert compareString name hidden renames
                         in seq
                              renames'
                              (go used' counters' renames' ((flag, hidden, bound') : revBinders) body)
              _ ->
                let body' = Parser.renameFreeTypeVars renames cur
                 in foldlStrict
                      (\rest (flag, hidden, bound') -> SForall flag hidden bound' rest)
                      body'
                      revBinders
       in go initialUsed M.empty M.empty [] ty
    _ -> ty

resolveAnnotationTypeWithSynonyms ::
  FrontendContext ->
  Set String ->
  Bindings ->
  Interface ->
  SType ->
  Either String SType
resolveAnnotationTypeWithSynonyms ctx avoid names env rootTy =
  let peel revPrefix curAvoid cur =
        case cur of
          SForall flag name bound body ->
            do
              bound' <- resolveTypeIn ctx curAvoid names env bound
              let nextAvoid = Set.insert compareString name curAvoid
              seq nextAvoid (peel ((flag, name, bound') : revPrefix) nextAvoid body)
          _ ->
            do
              -- A bare synonym must be nullary and closed. Reuse its expanded
              -- RHS without first renaming each binder against the outer scope.
              -- The hiding pass below still avoids the entire visible prefix.
              core <- case cur of
                SCon _ [] -> resolveTypeIn ctx Set.empty names env cur
                _ -> resolveTypeIn ctx curAvoid names env cur
              let hiddenCore = hideLeadingForalls curAvoid core
              Right
                ( foldlStrict
                    (\rest (flag, name, bound') -> SForall flag name bound' rest)
                    hiddenCore
                    revPrefix
                )
   in peel [] avoid rootTy

data MethodPrefixStep
  = MPSForall Flag String SType
  | MPSManaged [SPredicate]

isZeroArgManagedStack :: SPredicate -> Bool
isZeroArgManagedStack (SPredicate c args) = eqString c stackPredicateName && null args
isZeroArgManagedStack (SQuantifiedPredicate _ _ _ _) = False

-- Hide leading quantifiers introduced after the type-synonym expansion
-- boundary in a class method signature, stepping across any pure zero-arg
-- managed context segments that synonym expansion brought to the head (e.g.
-- `Id (HasCallStack => forall a. ...)` or `Id (HasCallStack => Alias p)`).
-- Stops before ordinary or non-zero-arg constraints (matching peelMethodScheme).
hideMethodLeadingForalls :: Set String -> SType -> SType
hideMethodLeadingForalls avoid ty =
  let hasExposedForall cur =
        case cur of
          SForall _ _ _ _ -> True
          SQualified ps body -> all isZeroArgManagedStack ps && hasExposedForall body
          _ -> False
   in if not (hasExposedForall ty)
        then ty
        else
          let initialUsed =
                methodBinderNames
                  ( foldlStrict
                      (\acc v -> Set.insert compareString v acc)
                      avoid
                      (Parser.freeTypeVarsInOrder Set.empty ty)
                  )
                  ty
              rebuild revSteps body =
                foldlStrict
                  ( \rest step -> case step of
                      MPSForall flag hidden bound' -> SForall flag hidden bound' rest
                      MPSManaged ps' -> SQualified ps' rest
                  )
                  body
                  revSteps
              go used counters renames revSteps cur =
                case cur of
                  SForall flag name bound body ->
                    let bound' = Parser.renameFreeTypeVars renames bound
                     in case freshSynonymHiddenVar used counters name of
                          (hidden, used', counters') ->
                            let renames' = M.insert compareString name hidden renames
                             in seq
                                  renames'
                                  (go used' counters' renames' (MPSForall flag hidden bound' : revSteps) body)
                  SQualified ps body ->
                    if all isZeroArgManagedStack ps
                      then go used counters renames (MPSManaged ps : revSteps) body
                      else rebuild revSteps (Parser.renameFreeTypeVars renames cur)
                  _ -> rebuild revSteps (Parser.renameFreeTypeVars renames cur)
           in go initialUsed M.empty M.empty [] ty

-- Peel source-level leading foralls and pure zero-arg managed contexts before
-- hiding any synonym-introduced leading foralls across pure zero-arg managed
-- segments brought to the head by synonym expansion.
resolveMethodDefaultTypeWithSynonyms ::
  FrontendContext ->
  Set String ->
  Bindings ->
  Interface ->
  SType ->
  Either String SType
resolveMethodDefaultTypeWithSynonyms ctx avoid names env rootTy =
  let rebuild revSteps core =
        foldlStrict
          ( \rest step -> case step of
              MPSForall flag name bound' -> SForall flag name bound' rest
              MPSManaged preds' -> SQualified preds' rest
          )
          core
          revSteps
      peel revSteps curAvoid cur =
        case cur of
          SForall flag name bound body ->
            do
              bound' <- resolveTypeIn ctx curAvoid names env bound
              let nextAvoid = Set.insert compareString name curAvoid
              seq nextAvoid (peel (MPSForall flag name bound' : revSteps) nextAvoid body)
          SQualified preds body ->
            do
              preds' <- mapM (resolvePredicateIn ctx curAvoid names env) preds
              if all isZeroArgManagedStack preds'
                then peel (MPSManaged preds' : revSteps) curAvoid body
                else do
                  body' <- resolveTypeIn ctx curAvoid names env body
                  Right (rebuild revSteps (SQualified preds' body'))
          _ ->
            do
              core <- case cur of
                SCon _ [] -> resolveTypeIn ctx Set.empty names env cur
                _ -> resolveTypeIn ctx curAvoid names env cur
              let hiddenCore = hideMethodLeadingForalls curAvoid core
              Right (rebuild revSteps hiddenCore)
   in peel [] avoid rootTy

startsWithExplicitForall :: SType -> Bool
startsWithExplicitForall ty =
  case ty of
    SForall _ _ _ _ -> True
    _ -> False

-- Resolve a value signature and compute the source-visible RHS type-variable
-- scope after type-synonym expansion. In mlf-haskell-v1, signatures without an
-- explicit outermost forall or exists implicitly quantify remaining free type
-- variables outside the enclosing resolved scope using unspellable $implicit$
-- names so they cannot leak into the RHS.
resolveValueAnnotationIn ::
  Bool ->
  FrontendContext ->
  Set String ->
  Bindings ->
  Interface ->
  SAnnotation ->
  Either String (SAnnotation, Set String)
resolveValueAnnotationIn isMlf ctx typeScope names env annotation =
  let resolveWithSynonyms avoid ty =
        if M.null (contextSynonyms ctx)
          then resolveType names env ty
          else resolveAnnotationTypeWithSynonyms ctx avoid names env ty
   in case annotation of
        SAnnotation variables ty ->
          if not (null variables)
            then do
              let avoid = Set.union compareString typeScope (Set.fromList compareString variables)
              ty' <- resolveWithSynonyms avoid ty
              seq typeScope (Right (SAnnotation variables ty', typeScope))
            else
              if not isMlf || startsWithExplicitForall ty
                then do
                  ty' <- resolveWithSynonyms typeScope ty
                  let rhsScope =
                        if isMlf
                          then Parser.explicitBoundVars typeScope ty'
                          else typeScope
                  seq rhsScope (Right (SAnnotation [] ty', rhsScope))
                else
                  let freeVars = Parser.freeTypeVarsInOrder typeScope ty
                   in if null freeVars
                        then do
                          ty' <- resolveWithSynonyms typeScope ty
                          seq typeScope (Right (SAnnotation [] ty', typeScope))
                        else do
                          let renames =
                                foldlStrict
                                  (\acc v -> M.insert compareString v (Parser.implicitTypeVarName v) acc)
                                  M.empty
                                  freeVars
                              renamedTy = Parser.renameFreeTypeVars renames ty
                              avoid =
                                foldlStrict
                                  (\acc v -> Set.insert compareString (Parser.implicitTypeVarName v) acc)
                                  typeScope
                                  freeVars
                          core <- resolveWithSynonyms avoid renamedTy
                          let wrapped =
                                foldr
                                  (\v rest -> SForall Flexible (Parser.implicitTypeVarName v) SBottom rest)
                                  core
                                  freeVars
                          seq typeScope (Right (SAnnotation [] wrapped, typeScope))

resolveOptionalValueAnnotationIn ::
  Bool ->
  FrontendContext ->
  Set String ->
  Bindings ->
  Interface ->
  Maybe SAnnotation ->
  Either String (Maybe SAnnotation, Set String)
resolveOptionalValueAnnotationIn isMlf ctx typeScope names env annotation =
  case annotation of
    Nothing -> seq typeScope (Right (Nothing, typeScope))
    Just value ->
      do
        (value', rhsScope) <- resolveValueAnnotationIn isMlf ctx typeScope names env value
        seq rhsScope (Right (Just value', rhsScope))

resolveRecursiveModeScopedIn ::
  Bool ->
  FrontendContext ->
  Set String ->
  Bindings ->
  Interface ->
  RecursiveMode ->
  Either String (RecursiveMode, Set String)
resolveRecursiveModeScopedIn isMlf ctx typeScope names env mode =
  case mode of
    InferRecursive -> seq typeScope (Right (InferRecursive, typeScope))
    CheckRecursive annotation ->
      do
        (annotation', rhsScope) <- resolveValueAnnotationIn isMlf ctx typeScope names env annotation
        seq rhsScope (Right (CheckRecursive annotation', rhsScope))

resolveAnnotation names env annotation =
  resolveAnnotationIn emptyFrontendContext Set.empty names env annotation

resolveAnnotationIn :: FrontendContext -> Set String -> Bindings -> Interface -> SAnnotation -> Either String SAnnotation
resolveAnnotationIn ctx avoid names env annotation =
  case annotation of
    SAnnotation variables ty ->
      do
        let avoid' =
              if null variables
                then avoid
                else Set.union compareString avoid (Set.fromList compareString variables)
        ty' <-
          if M.null (contextSynonyms ctx)
            then resolveType names env ty
            else resolveAnnotationTypeWithSynonyms ctx avoid' names env ty
        Right (SAnnotation variables ty')

resolveOptionalAnnotation names env annotation =
  resolveOptionalAnnotationIn emptyFrontendContext Set.empty names env annotation

resolveOptionalAnnotationIn :: FrontendContext -> Set String -> Bindings -> Interface -> Maybe SAnnotation -> Either String (Maybe SAnnotation)
resolveOptionalAnnotationIn ctx avoid names env annotation =
  case annotation of
    Nothing -> Right Nothing
    Just value ->
      do
        value' <- resolveAnnotationIn ctx avoid names env value
        Right (Just value')

resolveRecursiveMode :: Bindings -> Interface -> RecursiveMode -> Either String RecursiveMode
resolveRecursiveMode names env mode =
  resolveRecursiveModeIn emptyFrontendContext Set.empty names env mode

resolveRecursiveModeIn :: FrontendContext -> Set String -> Bindings -> Interface -> RecursiveMode -> Either String RecursiveMode
resolveRecursiveModeIn ctx avoid names env mode =
  case mode of
    InferRecursive -> Right InferRecursive
    CheckRecursive annotation ->
      mapEither CheckRecursive (resolveAnnotationIn ctx avoid names env annotation)

-- Names is the name-based allocator/ABI interface. Only Bindings is retained
-- by resolution. A term entity owns a slot; its spelling lives in Symbols.
data BindingName = TermSlot (V.Index Declaration) | OtherName String

data Bindings = Bindings Dependency.Symbols (Map Entity BindingName)

-- Standalone source has no crate ABI. Use the defining module, spelling
-- and method owner regardless of allocation order or display spelling.
termIdentity entity =
  let field n = showInt (stringLength n) ++ (":" ++ n)
      member = case role entity of Method klass -> "m" ++ field klass; FieldSelector dtype -> "f" ++ field dtype; _ -> "v"
   in member ++ (field (owner entity) ++ field (spelling entity))

resolveNames = resolveNamesWithKey termIdentity

resolveNamesWithKey stable (Names allocated) =
  let isTerm entry = case role (fst entry) of Value -> True; Method _ -> True; FieldSelector _ -> True; _ -> False
      parts = partition isTerm (M.toList allocated)
      terms = fst parts
      base = Dependency.symbolsWithLabels (map (\(e, n) -> (n, stable e, displayEntity e, case role e of Method _ -> True; _ -> False)) terms)
      methodOwner ((entity, _), i) = case role entity of
        Method className ->
          let klass = Entity (owner entity) className Class
           in Just (i, M.findWithDefault compareEntity (stable klass) klass allocated)
        _ -> Nothing
      symbols = Dependency.withMethodOwners base (mapMaybe methodOwner (zip terms (V.indices (Dependency.symbolNodes base))))
      slots =
        M.fromDistinctAscList
          ( zipWith
              (\entry i -> (fst entry, TermSlot i))
              terms
              (V.indices (Dependency.symbolNodes symbols))
          )
      others = M.fromDistinctAscList (map (\(e, n) -> (e, OtherName n)) (snd parts))
   in Bindings symbols (M.union compareEntity slots others)

resolveNamesWithKeyAndExternals ::
  (Entity -> String) ->
  Names ->
  [String] ->
  [(String, String)] ->
  (Bindings, Map String (V.Index Declaration))
resolveNamesWithKeyAndExternals stable allocated@(Names entries) externalWrappers externalMethods =
  if (null externalWrappers && null externalMethods)
    then (resolveNamesWithKey stable allocated, M.empty)
    else
      let isTerm entry = case role (fst entry) of Value -> True; Method _ -> True; FieldSelector _ -> True; _ -> False
          parts = partition isTerm (M.toList entries)
          terms = fst parts
          localNames = Set.fromList compareString (map snd terms)
          uniqueWrappers =
            filter
              (\w -> not (Set.member compareString w localNames))
              (Set.toList (Set.fromList compareString externalWrappers))
          wrapperSet = Set.fromList compareString uniqueWrappers
          uniqueMethods =
            filter
              (\(m, _) -> not (Set.member compareString m localNames || Set.member compareString m wrapperSet))
              (nubBy (\a b -> eqString (fst a) (fst b)) externalMethods)
          termRows = map (\(e, n) -> (n, stable e, displayEntity e, case role e of Method _ -> True; _ -> False)) terms
          wrapperRows = map (\w -> (w, w, w, False)) uniqueWrappers
          methodRows = map (\(m, _) -> (m, m, m, True)) uniqueMethods
          base = Dependency.symbolsWithLabels (append termRows (append wrapperRows methodRows))
          allIndices = V.indices (Dependency.symbolNodes base)
          termCount = length terms
          wrapperCount = length uniqueWrappers
          termIndices = take termCount allIndices
          wrapperIndices = take wrapperCount (drop termCount allIndices)
          extMethodIndices = drop (termCount + wrapperCount) allIndices
          methodOwner ((entity, _), i) = case role entity of
            Method className ->
              let klass = Entity (owner entity) className Class
               in Just (i, M.findWithDefault compareEntity (stable klass) klass entries)
            _ -> Nothing
          extMethodOwners = zipWith (\i (_, cls) -> (i, cls)) extMethodIndices uniqueMethods
          symbols = Dependency.withMethodOwners base (append (mapMaybe methodOwner (zip terms termIndices)) extMethodOwners)
          slots = M.fromDistinctAscList (zipWith (\entry i -> (fst entry, TermSlot i)) terms termIndices)
          others = M.fromDistinctAscList (map (\(e, n) -> (e, OtherName n)) (snd parts))
          localSlotMap = M.fromList compareString (zip (map snd terms) termIndices)
          wrapperSlotMap = M.fromList compareString (zip uniqueWrappers wrapperIndices)
          methodSlotMap = M.fromList compareString (zip (map fst uniqueMethods) extMethodIndices)
          allSlotMap = M.union compareString localSlotMap (M.union compareString wrapperSlotMap methodSlotMap)
       in (Bindings symbols (M.union compareEntity slots others), allSlotMap)

bindingSymbols (Bindings symbols _) = symbols

bindingText symbols binding = case binding of
  TermSlot i -> Dependency.symbolName symbols i
  OtherName name -> name

canonicalEntries (Bindings symbols table) = M.map (bindingText symbols) table

bindingNames bindings = Names (canonicalEntries bindings)

lookupBinding (Bindings _ table) entity = case M.lookup compareEntity entity table of
  Nothing -> Left ("missing module identity: " ++ label entity)
  Just binding -> Right binding

bindingSpelling bindings entity = mapEither (bindingText (bindingSymbols bindings)) (lookupBinding bindings entity)

termId bindings entity = do
  binding <- lookupBinding bindings entity
  case binding of { TermSlot i -> Right i; OtherName _ -> Left ("not a declaration: " ++ label entity) }

variable bindings entity = case role entity of
  Primitive p -> Right (R.Prim p)
  Value ->
    if eqString (owner entity) "MLF.Primitive" && eqString (spelling entity) "callStack"
      then Right R.CallStack
      else mapEither R.Global (termId bindings entity)
  Method _ -> mapEither R.Global (termId bindings entity)
  FieldSelector _ -> mapEither R.Global (termId bindings entity)
  _ -> Left ("not a function or value: " ++ label entity)

constructor bindings entity = case role entity of
  Constructor _ -> mapEither R.Constructor (bindingSpelling bindings entity)
  Boolean b -> Right (R.BoolLit b)
  _ -> Left ("not a data constructor: " ++ label entity)

constructorByCanonical :: FrontendContext -> String -> R.Expr Declaration
constructorByCanonical ctx cname =
  case M.lookup compareString cname (contextWrappers ctx) of
    Just slot -> R.Global slot
    Nothing -> R.Constructor cname

constructorIn :: FrontendContext -> Bindings -> Entity -> Either String (R.Expr Declaration)
constructorIn ctx bindings entity = case role entity of
  Constructor _ -> do
    cname <- bindingSpelling bindings entity
    Right (constructorByCanonical ctx cname)
  Boolean b -> Right (R.BoolLit b)
  _ -> Left ("not a data constructor: " ++ label entity)

namedTerm bindings = R.namedExpr (Dependency.symbolName (bindingSymbols bindings))

resolveVariable names entity = mapEither (namedTerm names) (variable names entity)

resolveConstructor names entity = mapEither (namedTerm names) (constructor names entity)

newBinder :: String -> Fresh.Fresh Binder
newBinder name =
  Fresh.Fresh
    ( \slot used ->
        let next = advanceIdentity slot 1
         in seq next (Right (Binder (V.fromInt slot) name, next, used))
    )

extendBinders = foldlStrict (\scope binder -> M.insert compareString (binderSpelling binder) binder scope)

optionalBinder name = case name of Nothing -> return Nothing; Just n -> fmap Just (newBinder n)

hookVariable bindings entity = case role entity of
  Primitive p -> Right (R.PrimitiveHook p)
  Value ->
    if eqString (owner entity) "MLF.Primitive" && eqString (spelling entity) "callStack"
      then Left ("not a string pattern hook: " ++ label entity)
      else mapEither R.GlobalHook (termId bindings entity)
  Method _ -> mapEither R.GlobalHook (termId bindings entity)
  FieldSelector _ -> mapEither R.GlobalHook (termId bindings entity)
  _ -> Left ("not a function or value: " ++ label entity)

resolveHook bindings env bound name =
  if eqString name "$MLF.Stack.callStack"
    then Left ("not a string pattern hook: " ++ name)
    else
      if Lexer.textStartsAt name 0 "$MLF.Primitive."
        then
          let method = stringSlice name 15 (stringLength name - 15)
           in case trustedPrimitiveTerm method of
                Just entity -> hookVariable bindings entity
                Nothing -> hookVariable bindings (Entity "MLF.Primitive" method (Method (Prelude.standardMethodClass method)))
        else
          if Lexer.textStartsAt name 0 "$MLF.Infix."
            then do
              let op = stringSlice name 11 (stringLength name - 11)
                  invalid = "shared infix use requires a canonical MLF.Primitive binding; use the symbolic binding in prefix form"
              when (M.member compareString op bound) (Left invalid)
              entity <- lookupEntity Terms op env
              unless (eqString (owner entity) "MLF.Primitive") (Left invalid)
              hookVariable bindings entity
            else case M.lookup compareString name bound of
              Just binder -> Right (R.LocalHook binder)
              Nothing -> bindEither (lookupEntity Terms name env) (hookVariable bindings)

builtinConstructorArity :: String -> Maybe Int
builtinConstructorArity name =
  if (eqString name "()" || eqString name "[]")
    then Just 0
    else
      if eqString name ":"
        then Just 2
        else
          let len = stringLength name
           in if (len >= 3 && (stringCodeAt name 0 == 40 && stringCodeAt name (len - 1) == 41))
                then
                  if all (\i -> stringCodeAt name i == 44) (range 1 (len - 2))
                    then Just (len - 1)
                    else Nothing
                else Nothing

validateRecordFieldFor :: Interface -> String -> String -> String -> [String] -> String -> Either String String
validateRecordFieldFor env ctorOwner tySpelling con declaredFields fieldRef =
  do
    fEntity <- lookupEntity Terms fieldRef env
    case role fEntity of
      FieldSelector parentTy ->
        if (eqString (owner fEntity) ctorOwner && eqString parentTy tySpelling)
          then
            let fname = spelling fEntity
             in if elem eqString fname declaredFields
                  then Right fname
                  else Left ("field " ++ (fieldRef ++ (" does not belong to constructor " ++ con)))
          else Left ("field " ++ (fieldRef ++ (" does not belong to constructor " ++ con)))
      _ -> Left ("not a record field: " ++ fieldRef)

resolvePattern = resolvePatternWith emptyFrontendContext Set.empty

resolvePatternWith ctx avoid bindings env bound pattern =
  let child = resolvePatternWith ctx avoid bindings env bound
      constructorName name =
        if D.sourceBuiltinConstructor name
          then Right name
          else case trustedPrimitiveConstructor name of
            Just entity -> bindingSpelling bindings entity
            Nothing -> do
              entity <- lookupEntity Terms name env
              case role entity of { Constructor _ -> bindingSpelling bindings entity; _ -> Left ("not a constructor pattern: " ++ name) }
   in case pattern of
        SAsPattern name inner -> do binder <- newBinder name; fmap (R.AsPattern binder) (child inner)
        SLazyPattern inner -> fmap R.LazyPattern (child inner)
        SLocalAsPattern _ _ -> Fresh.freshFail "resolved pattern cannot enter source name resolution"
        SLocalAnnotatedPattern _ _ -> Fresh.freshFail "resolved pattern cannot enter source name resolution"
        SLocalVariablePattern _ -> Fresh.freshFail "resolved pattern cannot enter source name resolution"
        SLocalConstructorPattern _ _ -> Fresh.freshFail "resolved pattern cannot enter source name resolution"
        SIndexedStringPattern _ _ _ -> Fresh.freshFail "resolved pattern cannot enter source name resolution"
        SOverloadedStringPattern text equality conversion ->
          Fresh.freshLift
            ( do
                eq <- resolveHook bindings env bound equality
                from <- resolveHook bindings env bound conversion
                case (eq, from) of
                  (R.GlobalHook eqId, R.GlobalHook fromId) -> Right (R.OverloadedStringPattern text eqId fromId)
                  _ -> Right (R.CustomStringPattern text eq from)
            )
        SConstructorPattern name fields ->
          let withFields n = fmap (R.ConstructorPattern n) (mapM optionalBinder fields)
           in if D.sourceBuiltinConstructor name
                then withFields name
                else case trustedPrimitiveConstructor name of
                  Just entity -> do n <- Fresh.freshLift (bindingSpelling bindings entity); withFields n
                  Nothing -> do
                    entity <- Fresh.freshLift (lookupEntity Terms name env)
                    case role entity of
                      Constructor _ -> do n <- Fresh.freshLift (bindingSpelling bindings entity); withFields n
                      Boolean b -> if null fields then return (R.BoolPattern b) else Fresh.freshFail ("not a constructor pattern: " ++ name)
                      _ -> Fresh.freshFail ("not a constructor pattern: " ++ name)
        SNestedPattern name patterns -> do
          n <- Fresh.freshLift (constructorName name)
          fmap (R.NestedPattern n) (mapM child patterns)
        SAnnotatedPattern n ty -> do
          binder <- newBinder n
          fmap (R.AnnotatedPattern binder) (Fresh.freshLift (resolveAnnotationIn ctx avoid bindings env ty))
        SDefaultPattern n -> fmap R.DefaultPattern (optionalBinder n)
        SIntPattern n -> return (R.IntPattern n)
        SStringPattern t -> return (R.StringPattern t)
        SBoolPattern b -> return (R.BoolPattern b)
        SInfixPatternChain _ _ -> Fresh.freshFail "infix pattern chains must be resolved before name resolution"
        SRecordPattern con fields ->
          if D.sourceBuiltinConstructor con
            then
              if not (null fields)
                then Fresh.freshFail ("constructor " ++ (con ++ " has no record fields"))
                else case builtinConstructorArity con of
                  Just arity -> return (R.ConstructorPattern con (replicate arity Nothing))
                  Nothing -> Fresh.freshFail ("unknown constructor in record pattern: " ++ con)
            else do
              ctorEntity <- Fresh.freshLift (lookupEntity Terms con env)
              case role ctorEntity of
                Boolean b ->
                  if null fields
                    then return (R.BoolPattern b)
                    else Fresh.freshFail ("constructor " ++ (con ++ " has no record fields"))
                Constructor tySpelling ->
                  do
                    canonicalCtor <- Fresh.freshLift (bindingSpelling bindings ctorEntity)
                    case M.lookup compareString canonicalCtor (contextRecordCtors ctx) of
                      Just (_, declaredFields) ->
                        do
                          resolvedFields <-
                            mapM
                              ( \(f, patExpr) ->
                                  do
                                    fname <- Fresh.freshLift (validateRecordFieldFor env (owner ctorEntity) tySpelling con declaredFields f)
                                    p' <- child patExpr
                                    return (fname, p')
                              )
                              fields
                          if length resolvedFields /= Set.size (Set.fromList compareString (map fst resolvedFields))
                            then Fresh.freshFail ("duplicate field in record pattern for " ++ con)
                            else
                              let patMap = M.fromList compareString resolvedFields
                                  orderedPats = map (\fn -> M.findWithDefault compareString (R.DefaultPattern Nothing) fn patMap) declaredFields
                               in if null orderedPats
                                    then return (R.ConstructorPattern canonicalCtor [])
                                    else return (R.NestedPattern canonicalCtor orderedPats)
                      Nothing ->
                        if not (null fields)
                          then Fresh.freshFail ("constructor " ++ (con ++ " has no record fields"))
                          else case M.lookup compareString canonicalCtor (contextCtorArities ctx) of
                            Just arity -> return (R.ConstructorPattern canonicalCtor (replicate arity Nothing))
                            Nothing -> Fresh.freshFail ("unknown constructor arity in record pattern: " ++ con)
                _ -> Fresh.freshFail ("not a constructor pattern: " ++ con)

lookupOpFixity :: Interface -> Map Entity Fixity -> Map String Fixity -> SInfixItem -> Either String Fixity
lookupOpFixity env entityFixities localFixities (SInfixItem op isCon _) =
  if isCon
    then
      if eqString op ":"
        then Right (InfixRight 5)
        else do
          entity <- lookupEntity Terms op env
          Right (M.findWithDefault compareEntity (InfixLeft 9) entity entityFixities)
    else case M.lookup compareString op localFixities of
      Just f -> Right f
      Nothing ->
        do
          entity <- lookupEntity Terms op env
          Right (M.findWithDefault compareEntity (InfixLeft 9) entity entityFixities)

data PatPending
  = PatDone
  | PatBinary Fixity String SPattern PatPending

lookupPatternOpFixity :: Interface -> Map Entity Fixity -> String -> Either String Fixity
lookupPatternOpFixity env entityFixities op =
  if eqString op ":"
    then Right (InfixRight 5)
    else do
      entity <- lookupEntity Terms op env
      Right (M.findWithDefault compareEntity (InfixLeft 9) entity entityFixities)

isClosedHelperDef :: SExpr -> Bool
isClosedHelperDef expr =
  case expr of
    SSourceDefinition _ -> True
    SSignature (SSourceDefinition _) _ -> True
    _ -> False

peelClosedInstanceMethod :: SExpr -> SExpr
peelClosedInstanceMethod expr =
  case expr of
    SLet _ rhs body ->
      if isClosedHelperDef rhs
        then peelClosedInstanceMethod body
        else expr
    SLetRec defs body ->
      if not (null defs) && all (\(_, _, rhs) -> isClosedHelperDef rhs) defs
        then peelClosedInstanceMethod body
        else expr
    _ -> expr

hasLeadingEquationsInfixHead :: SExpr -> Bool
hasLeadingEquationsInfixHead expr =
  let hasRowInfix (ps, _) =
        case ps of
          leftPat : rightPat : _ ->
            (case leftPat of SInfixPatternChain _ (_ : _) -> True; _ -> False)
              || (case rightPat of SInfixPatternChain _ (_ : _) -> True; _ -> False)
          _ -> False
   in case expr of
        SSourceDefinition inner -> hasLeadingEquationsInfixHead inner
        SSignature inner _ -> hasLeadingEquationsInfixHead inner
        SEquations rows -> any hasRowInfix rows
        _ -> False

validateEquationsInfixHead ::
  Interface ->
  Map Entity Fixity ->
  Fixity ->
  String ->
  SExpr ->
  Either String ()
validateEquationsInfixHead env entityFixities opFixity op expr =
  let checkLeft c =
        do
          cFix <- lookupPatternOpFixity env entityFixities c
          shift <- Parser.bindsToRight cFix opFixity
          if shift
            then Left ("infix binding head for " ++ (op ++ (" is not the outermost operator with left constructor " ++ (c ++ "; add parentheses around the left operand"))))
            else Right ()
      checkRight d =
        do
          dFix <- lookupPatternOpFixity env entityFixities d
          shift <- Parser.bindsToRight opFixity dFix
          if shift
            then Right ()
            else Left ("infix binding head for " ++ (op ++ (" is not the outermost operator with right constructor " ++ (d ++ "; add parentheses around the right operand"))))
      checkRow (ps, _) =
        case ps of
          leftPat : rightPat : _ ->
            do
              case leftPat of
                SInfixPatternChain _ items@(_ : _) -> mapM_ (\(c, _) -> checkLeft c) items
                _ -> Right ()
              case rightPat of
                SInfixPatternChain _ items@(_ : _) -> mapM_ (\(d, _) -> checkRight d) items
                _ -> Right ()
          _ -> Right ()
      peel e =
        case e of
          SSourceDefinition inner -> peel inner
          SSignature inner _ -> peel inner
          SEquations rows -> mapM_ checkRow rows
          _ -> Right ()
   in peel expr

validateDefiningInfixHead ::
  FrontendContext ->
  Interface ->
  Entity ->
  String ->
  SExpr ->
  Either String ()
validateDefiningInfixHead ctx env defEntity defName expr =
  if not (hasLeadingEquationsInfixHead expr)
    then Right ()
    else
      let entityFixities = contextFixities ctx
          defFix =
            M.findWithDefault
              compareEntity
              (M.findWithDefault compareEntity (InfixLeft 9) defEntity builtinEntityFixities)
              defEntity
              entityFixities
       in validateEquationsInfixHead env entityFixities defFix defName expr

resolveFixityPattern :: Interface -> Map Entity Fixity -> SPattern -> Either String SPattern
resolveFixityPattern env entityFixities pattern =
  let walk = resolveFixityPattern env entityFixities
      lookupPat = lookupPatternOpFixity env entityFixities
      headStep pending enclosing first rest =
        case walk first of
          Left err -> Left err
          Right value ->
            case rest of
              [] -> finish pending value
              (op, nextHead) : more ->
                case lookupPat op of
                  Left err -> Left err
                  Right fixity -> shift pending enclosing value op fixity nextHead more
      shift pending enclosing left op fixity nextHead more =
        case Parser.bindsToRight enclosing fixity of
          Left err -> Left err
          Right True ->
            let frame = PatBinary enclosing op left pending
             in seq frame (headStep frame fixity nextHead more)
          Right False ->
            case pending of
              PatDone -> Left "malformed infix pattern chain"
              PatBinary outer prevOp prevLeft prior ->
                let combined = Parser.constructorPattern prevOp [prevLeft, left]
                 in seq combined (shift prior outer combined op fixity nextHead more)
      finish pending value =
        case pending of
          PatDone -> Right value
          PatBinary _ prevOp prevLeft prior ->
            let combined = Parser.constructorPattern prevOp [prevLeft, value]
             in seq combined (finish prior combined)
   in case pattern of
        SNestedPattern name patterns -> mapEither (SNestedPattern name) (mapM walk patterns)
        SAsPattern name inner -> mapEither (SAsPattern name) (walk inner)
        SLazyPattern inner -> mapEither SLazyPattern (walk inner)
        SInfixPatternChain first [] -> walk first
        SInfixPatternChain first items -> headStep PatDone (InfixLeft (-1)) first items
        SRecordPattern con fields ->
          mapEither (SRecordPattern con) (mapM (\(f, p) -> mapEither (f,) (walk p)) fields)
        _ -> Right pattern

makeSection :: Bool -> SExpr -> SExpr -> Either String SExpr
makeSection = Parser.makeSection

resolveMlfInfixExpr :: Interface -> Map Entity Fixity -> SExpr -> Either String SExpr
resolveMlfInfixExpr = resolveFixityExpr

resolveFixityExpr :: Interface -> Map Entity Fixity -> SExpr -> Either String SExpr
resolveFixityExpr env entityFixities expression =
  let pat = resolveFixityPattern env entityFixities
      insertDefault m n = M.insert compareString n (InfixLeft 9) m
      insertDefaults m ns = foldlStrict insertDefault m ns
      consumePending pending local names =
        foldlStrict
          ( \(loc, rem) n ->
              case M.lookup compareString n rem of
                Just f -> (M.insert compareString n f loc, M.delete compareString n rem)
                Nothing -> (M.insert compareString n (InfixLeft 9) loc, rem)
          )
          (local, pending)
          names
      -- A lambda resets pending declarations. Defer building the local
      -- fixity map until an operator actually inspects it, then extend it
      -- strictly in lexical order. Reuse the input on unchanged leaves.
      parameterScope local expr = case expr of
        SLam n _ b ->
          -- An immediately shadowed default cannot affect the body.
          let shadowed = case b of
                SLam m _ _ -> eqString n m
                _ -> False
           in if shadowed
                then parameterScope local b
                else let next = insertDefault local n in seq next (parameterScope next b)
        _ -> local
      restore expr value = case expr of
        SLam n a b -> SLam n a (restore b value)
        _ -> value
      parameters local root expr = case expr of
        SLam _ _ b -> parameters local root b
        SVar _ -> Right root
        SIntLit _ -> Right root
        SConstructor _ -> Right root
        _ -> case walk (parameterScope local root) M.empty expr of
          Left message -> Left message
          Right value -> Right (restore root value)
      walk local pending expr =
        let sub = walk local M.empty
            parseInfixHead =
              Parser.resolveInfixChainWith True (lookupOpFixity env entityFixities local) Parser.infixItemExpr sub
            checkLeftSectionTop = Parser.checkLeftSectionTop
         in case expr of
              SFixityScope decls body ->
                let newPending =
                      M.fromList
                        compareString
                        (concatMap (\(FixityDecl f ops) -> map (\op -> (op, f)) ops) decls)
                 in walk local newPending body
              SLet name rhs body ->
                case consumePending pending local [name] of
                  (local', pending') ->
                    do
                      when
                        (hasLeadingEquationsInfixHead rhs)
                        (validateEquationsInfixHead env entityFixities (M.findWithDefault compareString (InfixLeft 9) name local') name rhs)
                      rhs' <- sub rhs
                      body' <- walk local' pending' body
                      Right (SLet name rhs' body')
              SLetRec defs body ->
                case consumePending pending local (map (\(n, _, _) -> n) defs) of
                  (local', pending') ->
                    do
                      defs' <-
                        mapM
                          ( \(n, mode, rhs) ->
                              do
                                when
                                  (hasLeadingEquationsInfixHead rhs)
                                  (validateEquationsInfixHead env entityFixities (M.findWithDefault compareString (InfixLeft 9) n local') n rhs)
                                rhs' <- walk local' M.empty rhs
                                Right (n, mode, rhs')
                          )
                          defs
                      body' <- walk local' pending' body
                      Right (SLetRec defs' body')
              SLam n a b -> case b of
                SLam _ _ _ -> parameters local expr b
                SVar _ -> Right expr
                SIntLit _ -> Right expr
                SConstructor _ -> Right expr
                _ -> mapEither (SLam n a) (walk (insertDefault local n) M.empty b)
              SApp f a ->
                do
                  f' <- sub f
                  a' <- sub a
                  Right (SApp f' a')
              SAnn a t -> mapEither (\v -> SAnn v t) (sub a)
              SSignature a t -> mapEither (\v -> SSignature v t) (sub a)
              SCase scrut arms ->
                do
                  scrut' <- sub scrut
                  arms' <-
                    mapM
                      ( \(SAlternative p b) ->
                          do
                            p' <- pat p
                            b' <- walk (insertDefaults local (Surface.lexicalPatternVariables p')) M.empty b
                            Right (SAlternative p' b')
                      )
                      arms
                  Right (SCase scrut' arms')
              SEquations rows ->
                mapEither
                  SEquations
                  ( mapM
                      ( \(ps, b) ->
                          do
                            ps' <- mapM pat ps
                            b' <- walk (insertDefaults local (concatMap Surface.lexicalPatternVariables ps')) M.empty b
                            Right (ps', b')
                      )
                      rows
                  )
              SSharedBind p action cont bind fail ->
                do
                  p' <- pat p
                  action' <- sub action
                  cont' <- walk (insertDefaults local (Surface.lexicalPatternVariables p')) M.empty cont
                  bind' <- sub bind
                  fail' <- sub fail
                  Right (SSharedBind p' action' cont' bind' fail')
              SGuard cond body fallback ->
                do
                  cond' <- sub cond
                  body' <- sub body
                  fallback' <- sub fallback
                  Right (SGuard cond' body' fallback')
              SGuardFail -> Right SGuardFail
              SInfixChain inner [] -> sub inner
              SInfixChain first items ->
                do
                  (result, _, leftover) <- parseInfixHead (InfixLeft (-1)) first items
                  unless (null leftover) (Left "malformed infix expression")
                  Right result
              SUnaryNeg inner ->
                do
                  (result, _, leftover) <- parseInfixHead (InfixLeft (-1)) (SUnaryNeg inner) []
                  unless (null leftover) (Left "malformed unary negation expression")
                  Right result
              SLeftSection lhs item ->
                do
                  secFixity <- lookupOpFixity env entityFixities local item
                  let opExpr = Parser.infixItemExpr item
                  leftExpr <-
                    case lhs of
                      SInfixChain inner (firstItem : more) ->
                        do
                          (resolved, topFixity, leftover) <- parseInfixHead (InfixLeft (-1)) inner (firstItem : more)
                          unless (null leftover) (Left "malformed infix expression in left section")
                          checkLeftSectionTop secFixity topFixity
                          Right resolved
                      SUnaryNeg inner ->
                        do
                          (resolved, topFixity, _) <- parseInfixHead (InfixLeft (-1)) (SUnaryNeg inner) []
                          checkLeftSectionTop secFixity topFixity
                          Right resolved
                      _ -> sub lhs
                  makeSection True leftExpr opExpr
              SRightSection item rhs ->
                do
                  secFixity <- lookupOpFixity env entityFixities local item
                  let opExpr = Parser.infixItemExpr item
                  rightExpr <-
                    case rhs of
                      SInfixChain inner (firstItem : more) ->
                        do
                          (resolved, _, leftover) <- parseInfixHead secFixity inner (firstItem : more)
                          if null leftover
                            then Right resolved
                            else Left "ambiguous or lower-precedence operator in right section; add parentheses"
                      SUnaryNeg inner ->
                        do
                          (resolved, _, _) <- parseInfixHead secFixity (SUnaryNeg inner) []
                          Right resolved
                      _ -> sub rhs
                  makeSection False rightExpr opExpr
              SRecordConstruct con fields ->
                mapEither (SRecordConstruct con) (mapM (\(f, e) -> mapEither (f,) (sub e)) fields)
              SRecordUpdate target fields ->
                do
                  target' <- sub target
                  fields' <- mapM (\(f, e) -> mapEither (f,) (sub e)) fields
                  Right (SRecordUpdate target' fields')
              SDeclScope ids b -> mapEither (SDeclScope ids) (sub b)
              SGivenScope gs b -> mapEither (SGivenScope gs) (sub b)
              SBindDictionaries ds b -> mapEither (SBindDictionaries ds) (sub b)
              SSourceDefinition b -> mapEither SSourceDefinition (sub b)
              SCallSite display loc b -> mapEither (SCallSite display loc) (sub b)
              SChecked ty b -> mapEither (SChecked ty) (sub b)
              SDo _ _ -> sub (Desugar.desugarDo expr)
              _ -> Right expr
   in walk M.empty M.empty expression

resolveExpr = resolveExprIn emptyFrontendContext False

resolveFileExpr = resolveFileExprIn emptyFrontendContext False

resolveExprIn ctx mlfFixity = resolveExprInScoped ctx mlfFixity Set.empty

resolveFileExprIn ctx mlfFixity = resolveFileExprInScoped ctx mlfFixity Set.empty

resolveExprInScoped ctx isMlf typeScope =
  resolveExprUsingWithScoped isMlf ctx typeScope (resolveApplicationIn (Just M.empty))

resolveFileExprInScoped ctx isMlf typeScope =
  resolveExprUsingWithScoped
    isMlf
    ctx
    typeScope
    (resolveApplicationsWith R.fileLeaf R.fileApplication R.fileApplicationPair (resolvedSiteWith R.fileCallSite) (Just M.empty))

resolveExprUsing application = resolveExprUsingWith emptyFrontendContext False application

resolveExprUsingWith ctx mlfFixity = resolveExprUsingWithScoped mlfFixity ctx Set.empty

resolveExprUsingWithScoped isMlf ctx typeScope application bindings env expression =
  let normalized = if Surface.readyFor Surface.ParsedDo expression then expression else Desugar.desugarDo expression
   in do
        fixed <- if isMlf then resolveFixityExpr env (contextFixities ctx) normalized else Right normalized
        Fresh.runFreshFrom Set.empty (resolveBoundUsingScopedWith isMlf ctx typeScope application bindings env M.empty fixed)

entryExpr crate entry =
  let source = resolvedSource entry
   in moduleEntryExpr
        (resolvedCrateBindings crate)
        (moduleIdentity source)
        (any (\value -> eqString (valueName value) "main") (sourceValues source))
        (resolvedScope entry)
        (resolvedContents entry)

moduleEntryExpr bindings ownerName hasMain env contents = case resolvedBody contents of
  Just body -> Right body
  Nothing ->
    if hasMain
      then mapEither R.Global (termId bindings (Entity ownerName "main" Value))
      else resolveExpr bindings env (SVar "main")

managedAnnotation :: SExpr -> Bool
managedAnnotation expression = case expression of
  SAnn _ (SAnnotation _ ty) -> managedAnnotationType ty
  _ -> False

managedResolved :: R.Expr Declaration -> Bool
managedResolved expression = case expression of
  R.Ann _ (SAnnotation _ ty) -> managedAnnotationType ty
  _ -> False

managedAnnotationType ty = case ty of
  SForall _ _ _ body -> managedAnnotationType body
  SQualified predicates body -> any isStackPredicate predicates || managedAnnotationType body
  _ -> False

-- All operands in an application share a lexical environment. The
-- ordinary resolver admits constructor spellings as well as variables.
-- Keep their namespaces separate, and start fresh under every binder.
resolveApplication = resolveApplicationIn Nothing

resolveApplicationIn = resolveApplicationWith id R.App resolvedCallSite

resolveApplicationWith leaf apply = resolveApplicationsWith leaf apply (\f a b -> apply (apply f a) b)

data ApplicationContext a
  = ApplicationDone
  | ApplySite String SourceSpan (ApplicationContext a)
  | ResolveArgument SExpr (ApplicationContext a)
  | ApplyArgument a (ApplicationContext a)
  | ResolvePairLeft SExpr SExpr (ApplicationContext a)
  | ResolvePairRight a SExpr (ApplicationContext a)
  | ApplyPair a a (ApplicationContext a)

resolveApplicationsWith leaf apply applyPair site constructorNames child function argument =
  let -- Pass the updated spelling tables to the next operand. A failing child
      -- returns immediately, before its enclosing call site or later operand.
      operand cache@(variables, constructors) value =
        let ordinary = fmap (\result -> (leaf result, cache)) (child value)
            remember name table replace = case M.lookup compareString name table of
              Just resolved -> return (resolved, cache)
              Nothing -> do
                result <- child value
                let resolved = leaf result; next = if M.size table < 64 then replace (M.insert compareString name resolved table) else cache
                return (resolved, next)
         in case value of
              SVar n -> remember n variables (\names -> (names, constructors))
              SConstructor n -> case constructors of
                Just names -> remember n names (\next -> (variables, Just next))
                Nothing -> ordinary
              _ -> ordinary
      -- Finish resolving one operand before entering the next context frame.
      term cache value context = case value of
        SApp f a -> both cache f a context
        SCallSite display loc b -> term cache b (ApplySite display loc context)
        _ -> do state <- operand cache value; resume context (fst state) (snd state)
      both cache f a context = case f of
        SApp operator left -> term cache operator (ResolvePairLeft left a context)
        _ -> term cache f (ResolveArgument a context)
      -- A frame holds the operands still needed in this scope. The same
      -- resolver supplies the projection and child functions at every step.
      resume context value cache = case context of
        ApplicationDone -> return value
        ApplySite display loc outer -> resume outer (site display loc value) cache
        ResolveArgument a outer -> term cache a (ApplyArgument value outer)
        ApplyArgument f outer -> resume outer (apply f value) cache
        ResolvePairLeft left right outer -> term cache left (ResolvePairRight value right outer)
        ResolvePairRight f right outer -> term cache right (ApplyPair f value outer)
        ApplyPair f left outer -> resume outer (applyPair f left value) cache
   in both (M.empty, constructorNames) function argument ApplicationDone

resolvedCallSite = resolvedSiteWith R.CallSite

resolvedSiteWith wrap display loc value =
  if eqString display "an expression type signature" && not (managedResolved value)
    then value
    else wrap display loc value

resolveBound :: Bindings -> Interface -> Set String -> SExpr -> Either String (R.Expr Declaration)
resolveBound bindings env names expression =
  Fresh.runFreshFrom
    Set.empty
    ( do
        supplied <- mapM newBinder (Set.toList names)
        resolveBoundUsing (resolveApplicationIn (Just M.empty)) bindings env (extendBinders M.empty supplied) expression
    )

resolveBoundUsing = resolveBoundUsingWith emptyFrontendContext

resolveBoundUsingWith ctx = resolveBoundUsingScopedWith False ctx Set.empty

-- Allocate slots in source order. Pending parameters only carry the
-- resolved annotation and binder. Materialize a lexical environment on
-- demand, so an unused prefix never forces its keys or the outer scope.
data ResolvedParameters = NoParameters | MoreParameters Binder (Maybe SAnnotation) ResolvedParameters

resolveParameters ctx avoid bindings env walk bound root =
  Fresh.Fresh
    ( \start used ->
        let scope index local term = case term of
              SLam n _ body ->
                let next = M.insert compareString n (Binder (V.fromInt index) n) local
                    following = index + 1
                 in seq next (seq following (scope following next body))
              _ -> local
            restore frames body = case frames of
              NoParameters -> body
              MoreParameters b a rest ->
                let value = R.Lam b a body in seq value (restore rest value)
            loop frames index term = case term of
              SLam n a body -> case resolveOptionalAnnotationIn ctx avoid bindings env a of
                Left message -> Left message
                Right ann ->
                  let next = advanceIdentity index 1
                      more = MoreParameters (Binder (V.fromInt index) n) ann frames
                   in seq next (loop more next body)
              _ -> case Fresh.runFreshState (walk (scope start bound root) term) index used of
                Left message -> Left message
                Right (value, next, names) -> Right (restore frames value, next, names)
         in loop NoParameters start root
    )

resolveBoundUsingScopedWith isMlf ctx typeScope application bindings env bound expression =
  let walkWith nextTypeScope = resolveBoundUsingScopedWith isMlf ctx nextTypeScope application bindings env
      walk = walkWith typeScope
      child = walk bound
      pat = resolvePatternWith ctx typeScope bindings env bound
      under ps = extendBinders bound (concatMap R.patternBinders ps)
   in case expression of
        SVar name ->
          Fresh.freshLift
            ( if eqString name "$MLF.Stack.callStack"
                then Right R.CallStack
                else
                  if Lexer.textStartsAt name 0 "$MLF.Primitive."
                    then
                      let method = stringSlice name 15 (stringLength name - 15)
                       in case trustedPrimitiveTerm method of
                            Just entity -> variable bindings entity
                            Nothing -> variable bindings (Entity "MLF.Primitive" method (Method (Prelude.standardMethodClass method)))
                    else
                      if Lexer.textStartsAt name 0 "$MLF.Infix."
                        then do
                          let op = stringSlice name 11 (stringLength name - 11)
                              invalid = "shared infix use requires a canonical MLF.Primitive binding; use the symbolic binding in prefix form"
                          when (M.member compareString op bound) (Left invalid)
                          entity <- lookupEntity Terms op env
                          unless (eqString (owner entity) "MLF.Primitive") (Left invalid)
                          variable bindings entity
                        else case M.lookup compareString name bound of
                          Just binder -> Right (R.Local binder)
                          Nothing -> bindEither (lookupEntity Terms name env) (variable bindings)
            )
        SConstructor name ->
          if D.sourceBuiltinConstructor name
            then return (R.Constructor name)
            else case trustedPrimitiveConstructor name of
              Just entity -> Fresh.freshLift (constructorIn ctx bindings entity)
              Nothing -> Fresh.freshLift (bindEither (lookupEntity Terms name env) (constructorIn ctx bindings))
        SIntLit n -> return (R.IntLit n)
        SDoubleLit n -> return (R.DoubleLit n)
        SStringLit s -> return (R.StringLit s)
        SBoolLit b -> return (R.BoolLit b)
        SPrimitive p -> return (R.Prim p)
        SLam _ _ _ -> resolveParameters ctx typeScope bindings env walk bound expression
        SApp a b -> application child a b
        SApplyDictionaries _ _ -> Fresh.freshFail "dictionary applications are reserved for class translation"
        SBindDictionaries _ _ -> Fresh.freshFail "dictionary binders are reserved for class translation"
        SLet n a b -> do v <- child a; binder <- newBinder n; fmap (R.Let binder v) (walk (extendBinders bound [binder]) b)
        SAnn a t ->
          if isMlf
            then case resolveAnnotationIn ctx typeScope bindings env t of
              Left err -> do
                -- Keep expression errors ahead of annotation errors.
                _ <- child a
                Fresh.freshFail err
              Right t' -> do
                let innerScope = Parser.qualifiedAnnBoundVars typeScope t'
                v <- seq innerScope (walkWith innerScope bound a)
                return (R.Ann v t')
            else do
              v <- child a
              fmap (R.Ann v) (Fresh.freshLift (resolveAnnotationIn ctx typeScope bindings env t))
        SSignature a t ->
          if isMlf
            then case resolveValueAnnotationIn True ctx typeScope bindings env t of
              Left err -> do
                _ <- child a
                Fresh.freshFail err
              Right (t', rhsScope) -> do
                v <- walkWith rhsScope bound a
                return (R.Signature v t')
            else do
              v <- child a
              fmap (R.Signature v) (Fresh.freshLift (resolveAnnotationIn ctx typeScope bindings env t))
        SLetRec defs b -> do
          binders <- mapM (\(n, _, _) -> newBinder n) defs
          let local = extendBinders bound binders
          ds <-
            mapM
              ( \(binder, (_, mode, value)) -> do
                  (m, rhsScope) <- Fresh.freshLift (resolveRecursiveModeScopedIn isMlf ctx typeScope bindings env mode)
                  fmap (binder,m,) (walkWith rhsScope local value)
              )
              (zip binders defs)
          fmap (R.LetRec ds) (walk local b)
        SCase a arms -> do
          scrut <- child a
          fmap
            (R.Case scrut)
            ( mapM
                ( \(SAlternative p b) -> do
                    q <- pat p
                    fmap (q,) (walk (under [q]) b)
                )
                arms
            )
        SEquations rows ->
          fmap
            R.Equations
            ( mapM
                ( \(ps, b) -> do
                    qs <- mapM pat ps
                    fmap (qs,) (walk (under qs) b)
                )
                rows
            )
        SSharedBind p a b bind fail -> do
          q <- pat p
          x <- child a
          y <- walk (under [q]) b
          z <- child bind
          f <- child fail
          return (R.SharedBind q x y z f)
        SGuard cond body fallback -> do
          c <- if isUnshadowedPrimitiveOtherwise bound env cond then return (R.BoolLit True) else child cond
          b <- child body
          fmap (R.Guard c b) (child fallback)
        SGuardFail -> return R.GuardFail
        SInfixChain _ _ -> Fresh.freshFail "infix chains must be resolved before name resolution"
        SLeftSection _ _ -> Fresh.freshFail "operator sections must be resolved before name resolution"
        SRightSection _ _ -> Fresh.freshFail "operator sections must be resolved before name resolution"
        SUnaryNeg _ -> Fresh.freshFail "unary negation must be resolved before name resolution"
        SRecordConstruct con fields ->
          if D.sourceBuiltinConstructor con
            then
              if not (null fields)
                then Fresh.freshFail ("constructor " ++ (con ++ " has no record fields"))
                else case builtinConstructorArity con of
                  Just arity ->
                    let panics = replicate arity (R.App (R.Prim PPanic) (R.StringLit ("uninitialized field in " ++ con)))
                     in return (foldl R.App (R.Constructor con) panics)
                  Nothing -> Fresh.freshFail ("unknown constructor in record construction: " ++ con)
            else do
              ctorEntity <- Fresh.freshLift (lookupEntity Terms con env)
              case role ctorEntity of
                Boolean b ->
                  if null fields
                    then return (R.BoolLit b)
                    else Fresh.freshFail ("constructor " ++ (con ++ " has no record fields"))
                Constructor tySpelling ->
                  do
                    canonicalCtor <- Fresh.freshLift (bindingSpelling bindings ctorEntity)
                    ctorExpr <- Fresh.freshLift (constructorIn ctx bindings ctorEntity)
                    case M.lookup compareString canonicalCtor (contextRecordCtors ctx) of
                      Just (_, declaredFields) ->
                        do
                          resolvedFields <-
                            mapM
                              ( \(f, rhsExpr) ->
                                  do
                                    fname <- Fresh.freshLift (validateRecordFieldFor env (owner ctorEntity) tySpelling con declaredFields f)
                                    e' <- child rhsExpr
                                    return (fname, e')
                              )
                              fields
                          if length resolvedFields /= Set.size (Set.fromList compareString (map fst resolvedFields))
                            then Fresh.freshFail ("duplicate field in record construction for " ++ con)
                            else do
                              let valMap = M.fromList compareString resolvedFields
                                  strictBits =
                                    M.findWithDefault
                                      compareString
                                      (replicate (length declaredFields) False)
                                      canonicalCtor
                                      (contextStrictFields ctx)
                              args <-
                                mapM
                                  ( \(fn, isStrict) ->
                                      case M.lookup compareString fn valMap of
                                        Just e' -> return e'
                                        Nothing ->
                                          if isStrict
                                            then Fresh.freshFail ("missing strict record field " ++ (fn ++ (" in constructor " ++ con)))
                                            else return (R.App (R.Prim PPanic) (R.StringLit ("uninitialized record field: " ++ fn)))
                                  )
                                  (zip declaredFields strictBits)
                              return (foldl R.App ctorExpr args)
                      Nothing ->
                        if not (null fields)
                          then Fresh.freshFail ("constructor " ++ (con ++ " has no record fields"))
                          else case M.lookup compareString canonicalCtor (contextCtorArities ctx) of
                            Just arity ->
                              let strictBits =
                                    M.findWithDefault
                                      compareString
                                      (replicate arity False)
                                      canonicalCtor
                                      (contextStrictFields ctx)
                               in if any (\b -> b) strictBits
                                    then Fresh.freshFail ("missing strict field in constructor " ++ con)
                                    else return (foldl R.App ctorExpr (replicate arity (R.App (R.Prim PPanic) (R.StringLit ("uninitialized field in " ++ con)))))
                            Nothing -> Fresh.freshFail ("unknown constructor arity in record construction: " ++ con)
                _ -> Fresh.freshFail ("not a data constructor: " ++ con)
        SRecordUpdate target fields ->
          if null fields
            then Fresh.freshFail "record update requires at least one field"
            else do
              resolvedUpdates <-
                mapM
                  ( \(f, rhsExpr) ->
                      do
                        fEntity <- Fresh.freshLift (lookupEntity Terms f env)
                        ownerPair <-
                          case role fEntity of
                            FieldSelector parentTy -> return (owner fEntity, parentTy)
                            _ -> Fresh.freshFail ("not a record field: " ++ f)
                        let fname = spelling fEntity
                        e' <- child rhsExpr
                        valBinder <- newBinder ("recVal_" ++ fname)
                        return (ownerPair, (fname, valBinder, e'))
                  )
                  fields
              case resolvedUpdates of
                [] -> Fresh.freshFail "record update requires at least one field"
                (firstOwnerPair, _) : _ ->
                  if any (\(op, _) -> not (eqPair eqString eqString op firstOwnerPair)) resolvedUpdates
                    then Fresh.freshFail "record update mixes fields from different datatypes"
                    else
                      let updatedRows = map snd resolvedUpdates
                          updatedNames = map (\(fn, _, _) -> fn) updatedRows
                       in if length updatedNames /= Set.size (Set.fromList compareString updatedNames)
                            then Fresh.freshFail "duplicate field in record update"
                            else do
                              let firstOwner = fst firstOwnerPair; firstTy = snd firstOwnerPair
                              canonicalTy <- Fresh.freshLift (bindingSpelling bindings (Entity firstOwner firstTy Datatype))
                              (totalCtors, ctorRecords) <-
                                case M.lookup compareString canonicalTy (contextTypeRecords ctx) of
                                  Just info -> return info
                                  Nothing -> Fresh.freshFail ("not a record datatype: " ++ firstTy)
                              let matching =
                                    filter
                                      (\(_, declFields) -> all (\fn -> elem eqString fn declFields) updatedNames)
                                      ctorRecords
                              if null matching
                                then Fresh.freshFail ("no constructor of " ++ (firstTy ++ " contains all updated fields"))
                                else do
                                  target' <- child target
                                  let updatedBinderMap =
                                        M.fromList compareString (map (\(fn, b, _) -> (fn, b)) updatedRows)
                                  arms <-
                                    mapM
                                      ( \(canonicalCtor, declFields) ->
                                          do
                                            slotPairs <-
                                              mapM
                                                ( \fn ->
                                                    case M.lookup compareString fn updatedBinderMap of
                                                      Just newB -> return (Nothing, R.Local newB)
                                                      Nothing ->
                                                        do
                                                          oldB <- newBinder ("rec_" ++ fn)
                                                          return (Just oldB, R.Local oldB)
                                                )
                                                declFields
                                            let armPat = R.ConstructorPattern canonicalCtor (map fst slotPairs)
                                                armBody = foldl R.App (constructorByCanonical ctx canonicalCtor) (map snd slotPairs)
                                            return (armPat, armBody)
                                      )
                                      matching
                                  let finalArms =
                                        if length matching < totalCtors
                                          then
                                            append
                                              arms
                                              [(R.DefaultPattern Nothing, R.App (R.Prim PPanic) (R.StringLit ("record update failed for " ++ firstTy)))]
                                          else arms
                                  return
                                    ( foldr
                                        (\(_, b, rhs') body -> R.Let b rhs' body)
                                        (R.Case target' finalArms)
                                        updatedRows
                                    )
        SFixityScope _ _ -> Fresh.freshFail "local fixity scopes must be resolved before name resolution"
        SSourceDefinition b -> fmap R.SourceDefinition (child b)
        SCallSite display loc b -> fmap (resolvedCallSite display loc) (child b)
        SDo _ _ -> child (Desugar.desugarDo expression)
        SChecked _ _ -> Fresh.freshFail "checked source forms are reserved for dictionary translation"
        SLocalLambda _ _ _ -> Fresh.freshFail "resolved lambda cannot enter source name resolution"
        SLocalRec _ _ -> Fresh.freshFail "resolved recursive group cannot enter source name resolution"
        SLocalLet _ _ _ -> Fresh.freshFail "resolved let cannot enter source name resolution"
        SLocalUse _ -> Fresh.freshFail "resolved local cannot enter source name resolution"
        SGlobal _ _ -> Fresh.freshFail "resolved global cannot enter source name resolution"
        SDeclScope _ _ -> Fresh.freshFail "resolved binder cannot enter source name resolution"
        SGivenScope _ _ -> Fresh.freshFail "dictionary scopes are reserved for dictionary translation"
        SWantedScope _ _ -> Fresh.freshFail "dictionary holes are reserved for dictionary translation"
        SWantedRefs _ _ -> Fresh.freshFail "dictionary holes are reserved for dictionary translation"
        SWanted _ _ -> Fresh.freshFail "dictionary holes are reserved for dictionary translation"

stripGuardCallSite :: SExpr -> SExpr
stripGuardCallSite expr = case expr of
  SCallSite _ _ inner -> stripGuardCallSite inner
  _ -> expr

isUnshadowedPrimitiveOtherwise :: Map String Binder -> Interface -> SExpr -> Bool
isUnshadowedPrimitiveOtherwise bound env cond = case stripGuardCallSite cond of
  SVar name ->
    if M.member compareString name bound
      then False
      else case lookupEntity Terms name env of
        Right entity -> eqString (owner entity) "MLF.Primitive" && eqString (spelling entity) "otherwise" && isRole Value entity
        Left _ -> False
  _ -> False

ownName names local namespace name =
  do
    entity <- lookupEntity namespace name local
    bindingSpelling names entity

fieldToSType :: Field -> SType
fieldToSType = Surface.fieldToSType

stypeToField :: SType -> Either String Field
stypeToField ty =
  case ty of
    STVar n -> Right (Parameter n)
    SArrow a b ->
      do
        a' <- stypeToField a
        b' <- stypeToField b
        Right (Function a' b')
    SCon c args -> mapEither (D.applyFieldCon c) (mapM stypeToField args)
    STypeApp _ _ ->
      case D.collectSTypeSpine ty [] of
        (hd, spine) ->
          do
            hd' <- stypeToField hd
            spine' <- mapM stypeToField spine
            Right (D.applyArrowFieldArgs hd' spine')
    SForall Flexible v SBottom body -> mapEither (Quantified v Star) (stypeToField body)
    SForall Flexible v (SBottomKind k) body -> mapEither (Quantified v k) (stypeToField body)
    SForall Rigid _ _ _ -> Left "rigid quantifier from type synonym is not allowed in datatype field"
    SForall Flexible _ _ _ -> Left "bounded quantifier from type synonym is not allowed in datatype field"
    SQualified _ _ -> Left "qualified type is not allowed in datatype field"
    SBottom -> Left "bottom type is not allowed in datatype field"
    SBottomKind _ -> Left "bottom type is not allowed in datatype field"

resolveField :: Bindings -> Interface -> Field -> Either String Field
resolveField names env field =
  case field of
    Parameter _ -> Right field
    Applied constructor fields ->
      do
        ty <- resolveType names env (SCon constructor [])
        case ty of
          SCon renamed _ ->
            do
              fields' <- mapM (resolveField names env) fields
              Right (D.applyFieldCon renamed fields')
          _ -> Left "invalid field type"
    Function a b ->
      do
        a' <- resolveField names env a
        b' <- resolveField names env b
        Right (Function a' b')
    Application _ _ ->
      case D.collectFieldSpine field [] of
        (hd, spine) ->
          do
            hd' <- resolveField names env hd
            spine' <- mapM (resolveField names env) spine
            Right (D.applyArrowFieldArgs hd' spine')
    Quantified variable kind body ->
      do
        body' <- resolveField names env body
        Right (Quantified variable kind body')

resolveFieldIn :: FrontendContext -> Set String -> Bindings -> Interface -> Field -> Either String Field
resolveFieldIn ctx avoid names env field =
  if M.null (contextSynonyms ctx)
    then resolveField names env field
    else do
      resolved <- resolveTypeIn ctx avoid names env (fieldToSType field)
      stypeToField resolved

renameDatatype = renameDatatypeIn emptyFrontendContext

renameDatatypeIn ctx names local env declaration =
  do
    name <- ownName names local Types (D.datatypeName declaration)
    let avoid = Set.fromList compareString (map fst (D.datatypeBinders declaration))
    constructors <-
      mapM
        ( \constructor ->
            do
              name' <- ownName names local Terms (D.constructorName constructor)
              fields <- mapM (resolveFieldIn ctx avoid names env) (D.constructorFields constructor)
              Right (ConstructorDecl name' fields)
        )
        (D.datatypeConstructors declaration)
    Right (DataDeclK name (D.datatypeBinders declaration) constructors)

renameClass = renameClassIn emptyFrontendContext

renameClassIn ctx names local env klass =
  do
    name <- ownName names local Types (className klass)
    let avoid = Set.fromList compareString (map fst (classParameters klass))
    supers <- traverseEither (resolvePredicateIn ctx avoid names env) (superclasses klass)
    methods <-
      mapM
        ( \method ->
            do
              entity <- lookupEntity Terms (fst method) local
              name' <- termId names entity
              ty <- resolveTypeIn ctx avoid names env (snd method)
              Right (name', ty)
        )
        (classMethods klass)
    Right (R.Class name (classParameters klass) supers methods)

checkInstanceHeadNotSynonym :: Interface -> SType -> Either String ()
checkInstanceHeadNotSynonym = checkInstanceHeadWith (\name _ -> Left ("type synonym is not allowed as outermost instance head: " ++ name))

-- Check all outer names before visiting any arguments. In particular the
-- empty-context resolver would otherwise treat an imported alias as nominal.
checkInstanceHeadWith :: (String -> Entity -> Either String ()) -> Interface -> SType -> Either String ()
checkInstanceHeadWith checkSynonym env headTy =
  case fst (collectTypeAppSpine headTy) of
    SCon headName _ ->
      if D.sourceBuiltinType headName
        then Right ()
        else do
          entity <- lookupEntity Types headName env
          when (isRole TypeSynonym entity) (checkSynonym headName entity)
    _ -> Right ()

checkInstanceHeadOuter :: Bool -> FrontendContext -> Bindings -> Interface -> SType -> Either String ()
checkInstanceHeadOuter isMlf ctx names env =
  let requireSynonym _ entity = do
        target <- bindingSpelling names entity
        unless
          (M.member compareString target (contextSynonyms ctx))
          (Left ("missing type synonym definition: " ++ label entity))
   in if isMlf
        then checkInstanceHeadWith requireSynonym env
        else checkInstanceHeadNotSynonym env

renameInstance shared names env =
  renameInstanceWithMethods
    (if shared then Just (sourceMethodVisible env) else Nothing)
    names
    env

renameInstanceWithMethods visibleMethods names env inst =
  renameInstanceWithMethodsIn False emptyFrontendContext (\_ -> resolveExpr) visibleMethods names env inst

renameInstanceWithMethodsIn isMlf ctx readExprWithScope visibleMethods names env inst =
  do
    let derivedPrimitive = isJust (trustedPrimitiveClass (instanceClass inst)) || isJust (derivingClassName (instanceClass inst))
    klass <- lookupClassEntity (instanceClass inst) env
    unless (isRole Class klass) (Left ("not a class: " ++ instanceClass inst))
    when
      ( not derivedPrimitive
          && eqString (owner klass) "MLF.Primitive"
          && eqString (spelling klass) "Show"
          && not (Set.member compareEntity showsPrecEntity (sourceMethodVisible env))
          && any (\m -> eqString (fst m) "showsPrec") (instanceMethods inst)
      )
      (Left "instance method is not visible: showsPrec")
    case if derivedPrimitive then Nothing else visibleMethods of
      Nothing -> Right ()
      Just methods ->
        mapM_
          ( \method ->
              unless
                (Set.member compareEntity (Entity (owner klass) (fst method) (Method (spelling klass))) methods)
                (Left ("instance method is not visible: " ++ fst method))
          )
          (instanceMethods inst)
    let vars = instanceVariables inst
        avoid = Set.fromList compareString (map fst vars)
        resolveInstanceContext =
          traverseEither (resolvePredicateIn ctx avoid names env) (instanceContext inst)
        resolveInstanceHead = do
          mapM_ (checkInstanceHeadOuter isMlf ctx names env) (instanceHead inst)
          traverseEither (resolveTypeIn ctx avoid names env) (instanceHead inst)
    -- Share the expanded context and head, but report their errors only after
    -- methods. A failed head supplies no scope to the diagnostic traversal.
    let methodTypeScope =
          if isMlf
            then case resolveInstanceHead of
              Left _ -> Set.empty
              Right resolvedHead ->
                let contextVars = case resolveInstanceContext of
                      Left _ -> []
                      Right resolvedContext ->
                        Parser.freeTypeVarsInOrder Set.empty (SQualified resolvedContext SBottom)
                    headVars = concatMap (Parser.freeTypeVarsInOrder Set.empty) resolvedHead
                 in foldlStrict
                      (\acc v -> Set.insert compareString v acc)
                      avoid
                      (append contextVars headVars)
            else Set.empty
    let via = isJust (Surface.viaType (instanceContext inst))
    originals <- if not via && eqString (owner klass) "MLF.Primitive" then Prelude.standardDefaults (spelling klass) (instanceMethods inst) else Right (instanceMethods inst)
    methods <-
      mapM
        ( \method ->
            do
              let methodEntity = Entity (owner klass) (fst method) (Method (spelling klass))
              name <- termId names methodEntity
              validateDefiningInfixHead ctx env methodEntity (fst method) (snd method)
              body <- seq methodTypeScope (readExprWithScope methodTypeScope names env (snd method))
              Right (name, body)
        )
        originals
    context <- resolveInstanceContext
    name <- bindingSpelling names klass
    head <- resolveInstanceHead
    let suppliedIds = Set.fromList compareInt (map (\(i, _) -> V.toInt i) methods)
        filledDefaults =
          if via || eqString (owner klass) "MLF.Primitive"
            then []
            else
              mapMaybe
                ( \(_, methodSlot, defaultSlot) ->
                    if Set.member compareInt (V.toInt methodSlot) suppliedIds
                      then Nothing
                      else Just (methodSlot, R.Global defaultSlot)
                )
                (M.findWithDefault compareString [] name (contextClassDefaults ctx))
    Right (R.Instance vars context name head (append methods filledDefaults))

-- Resolve the extra binders while the crate's datatype table is available.
-- Only via declarations need this step. The file and in-memory resolvers
-- accept the same source form and the original nine-field FrontendContext.
prepareViaSource types ctx names env (SourceModule path name exports imports ds cs instances vs body syntax frontend) = do
  let isMlf = Lexer.isMlfHaskellSyntax syntax
      prepare inst@(SInstanceDecl vars ps cls args methods) =
        case Surface.viaType ps of
          Nothing -> Right inst
          Just raw -> do
            let avoid = Set.fromList compareString (map fst vars)
                resolve = resolveTypeIn ctx avoid names env
                checkVars heads ty =
                  let bound = append (map fst vars) (concatMap (Parser.freeTypeNames []) heads)
                   in unless (null (Parser.freeTypeNames bound ty)) (Left "unbound type variable in deriving via")
            -- Expansion can erase arguments, including unbound variables.
            checkVars args raw
            ty <- resolve raw
            mapM_ (checkInstanceHeadOuter isMlf ctx names env) args
            heads <- traverseEither resolve args
            checkVars heads ty
            when (null heads) (Left "deriving via requires an instance argument")
            (ctor, _) <- Surface.viaConstructor types (contextNewtypes ctx) (last heads) ty
            let matches entity = case role entity of
                  Constructor _ -> case bindingSpelling names entity of
                    Right visibleName -> eqString ctor visibleName
                    Left _ -> False
                  _ -> False
                implicit = nubBy eqString (concatMap (Parser.freeTypeNames (map fst vars)) heads)
                hints = concatMap (viaBinderKinds types) (ty : heads)
                parameters = append vars (map (\v -> (v, fromMaybe Star (lookup eqString v hints))) implicit)
            unless (any matches (Set.toList (visible env))) (Left "deriving via requires the newtype constructor in scope")
            Right (SInstanceDecl parameters ps cls args methods)
  prepared <- traverseEither prepare instances
  Right (SourceModule path name exports imports ds cs prepared vs body syntax frontend)

viaBinderKinds :: Map String DataDecl -> SType -> [(String, Kind)]
viaBinderKinds types ty = case Surface.substSTypeBasic M.empty ty of
  SCon name args ->
    let parameter (_, k) arg = case arg of
          STVar a -> [(a, k)]
          _ -> viaBinderKinds types arg
     in case M.lookup compareString name types of
          Just decl -> concat (zipWith parameter (D.datatypeBinders decl) args)
          Nothing -> concatMap (viaBinderKinds types) args
  _ -> []

buildWrapperAnnotation :: DataDecl -> ConstructorDecl -> SAnnotation
buildWrapperAnnotation decl (ConstructorDecl _ fields) =
  let binders = D.datatypeBinders decl
      resultTy = SCon (D.datatypeName decl) (map (\(v, _) -> STVar v) binders)
      fieldTys = map (\f -> fieldToSType (D.canonicalSourceField f)) fields
      arrowTy = foldr SArrow resultTy fieldTys
      polyTy =
        foldr
          ( \(v, k) body ->
              SForall Flexible v (case k of Star -> SBottom; _ -> SBottomKind k) body
          )
          arrowTy
          binders
   in SAnnotation [] polyTy

buildWrapperBody :: String -> [Bool] -> Either String (R.Expr Declaration)
buildWrapperBody canonicalCtor bits =
  Fresh.runFreshFrom
    Set.empty
    ( do
        binders <- mapM (\i -> newBinder ("field" ++ showInt i)) (range 0 (length bits - 1))
        let applied = foldl R.App (R.Constructor canonicalCtor) (map R.Local binders)
            forced =
              foldr
                ( \(binder, isStrict) rest ->
                    if isStrict
                      then R.App (R.App (R.Prim PSeq) (R.Local binder)) rest
                      else rest
                )
                applied
                (zip binders bits)
        return (foldr (\b body -> R.Lam b Nothing body) forced binders)
    )

buildModuleWrappers :: Bindings -> SourceModule -> [DataDecl] -> Either String [Dependency.Bound]
buildModuleWrappers names source resolvedDatatypes =
  let decls = sourceFrontendDecls source
      newtypes = sourceNewtypes decls
      stricts = sourceStrictFields decls
   in if (null newtypes && null stricts)
        then Right []
        else
          let modName = moduleIdentity source
              ctorMap =
                M.fromList
                  compareString
                  ( concatMap
                      ( \(origDecl, resDecl) ->
                          zipWith
                            (\origCtor resCtor -> (D.constructorName origCtor, (resDecl, resCtor)))
                            (D.datatypeConstructors origDecl)
                            (D.datatypeConstructors resDecl)
                      )
                      (zip (sourceDatatypes source) resolvedDatatypes)
                  )
              buildOne prefix ctorName bits =
                case M.lookup compareString ctorName ctorMap of
                  Nothing -> Left ("missing constructor declaration for wrapper: " ++ ctorName)
                  Just (resDecl, resCtor) ->
                    do
                      slot <- termId names (Entity modName (prefix ++ ctorName) Value)
                      body <- buildWrapperBody (D.constructorName resCtor) bits
                      Right (Dependency.Bound slot (Just (buildWrapperAnnotation resDecl resCtor)) body)
           in do
                ntBindings <- mapM (\(_, ctorName) -> buildOne "$newtype$" ctorName [True]) newtypes
                stBindings <- mapM (\(ctorName, bits) -> buildOne "$strict$" ctorName bits) stricts
                Right (append ntBindings stBindings)

fieldAlphaEqAt :: Int -> Map String Int -> Map String Int -> Field -> Field -> Bool
fieldAlphaEqAt depth env1 env2 f1 f2 =
  case (f1, f2) of
    (Parameter x, Parameter y) ->
      case (M.lookup compareString x env1, M.lookup compareString y env2) of
        (Just i, Just j) -> i == j
        (Nothing, Nothing) -> eqString x y
        _ -> False
    (Function a1 b1, Function a2 b2) ->
      (fieldAlphaEqAt depth env1 env2 a1 a2 && fieldAlphaEqAt depth env1 env2 b1 b2)
    (Applied c1 fs1, Applied c2 fs2) ->
      (eqString c1 c2 && (length fs1 == length fs2 && all (\(a, b) -> fieldAlphaEqAt depth env1 env2 a b) (zip fs1 fs2)))
    (Application a1 b1, Application a2 b2) ->
      (fieldAlphaEqAt depth env1 env2 a1 a2 && fieldAlphaEqAt depth env1 env2 b1 b2)
    (Quantified v1 k1 b1, Quantified v2 k2 b2) ->
      ( Kind.eqKind k1 k2
          && fieldAlphaEqAt
            (depth + 1)
            (M.insert compareString v1 depth env1)
            (M.insert compareString v2 depth env2)
            b1
            b2
      )
    _ -> False

fieldAlphaEq :: Field -> Field -> Bool
fieldAlphaEq = fieldAlphaEqAt 0 M.empty M.empty

findFieldIndex :: String -> Int -> [String] -> Maybe Int
findFieldIndex wanted index names =
  case names of
    [] -> Nothing
    n : rest -> if eqString wanted n then Just index else findFieldIndex wanted (index + 1) rest

buildSelectorAnnotation :: DataDecl -> Field -> SAnnotation
buildSelectorAnnotation decl fieldTy =
  let binders = D.datatypeBinders decl
      avoid = Set.fromList compareString (map fst binders)
      dataTy = SCon (D.datatypeName decl) (map (\(v, _) -> STVar v) binders)
      retTy = substSType avoid M.empty (fieldToSType fieldTy)
      polyTy =
        foldr
          ( \(v, k) body ->
              SForall Flexible v (if Kind.eqKind k Star then SBottom else SBottomKind k) body
          )
          (SArrow dataTy retTy)
          binders
   in SAnnotation [] polyTy

buildSelectorBody :: String -> [(String, Int, [String])] -> Either String (R.Expr Declaration)
buildSelectorBody fname ctors =
  Fresh.runFreshFrom
    Set.empty
    ( do
        recBinder <- newBinder "record"
        arms <-
          mapM
            ( \(canonicalCtor, arity, ctorFields) ->
                case findFieldIndex fname 0 ctorFields of
                  Just idx ->
                    do
                      valBinder <- newBinder "field"
                      let slots =
                            if arity == 0
                              then []
                              else map (\i -> if i == idx then Just valBinder else Nothing) (range 0 (arity - 1))
                      return (R.ConstructorPattern canonicalCtor slots, R.Local valBinder)
                  Nothing ->
                    return
                      (R.ConstructorPattern canonicalCtor (replicate arity Nothing), R.App (R.Prim PPanic) (R.StringLit ("record field " ++ (fname ++ " is not present in constructor"))))
            )
            ctors
        return (R.Lam recBinder Nothing (R.Case (R.Local recBinder) arms))
    )

buildModuleSelectors :: Bindings -> SourceModule -> [DataDecl] -> Either String [Dependency.Bound]
buildModuleSelectors names source resolvedDatatypes =
  let recs = sourceRecordFields (sourceFrontendDecls source)
   in if null recs
        then Right []
        else
          let modName = moduleIdentity source
              recByCtor = M.fromList compareString (map (\(RecordFieldDecl _ c fs) -> (c, fs)) recs)
              buildDatatypeSelectors (origDecl, resDecl) =
                let origTyName = D.datatypeName origDecl
                    ctorPairs = zip (D.datatypeConstructors origDecl) (D.datatypeConstructors resDecl)
                    ctorInfos =
                      map
                        ( \(origCtor, resCtor) ->
                            let origCtorName = D.constructorName origCtor
                                resCtorName = D.constructorName resCtor
                                resFields = map D.canonicalSourceField (D.constructorFields resCtor)
                                fnames = M.findWithDefault compareString [] origCtorName recByCtor
                             in (resCtorName, length resFields, fnames, zip fnames resFields)
                        )
                        ctorPairs
                    uniqueFields = nubBy eqString (concatMap (\(_, _, fnames, _) -> fnames) ctorInfos)
                    armMeta = map (\(cname, arity, fnames, _) -> (cname, arity, fnames)) ctorInfos
                 in if null uniqueFields
                      then Right []
                      else
                        mapM
                          ( \fname ->
                              let fieldTypes =
                                    concatMap
                                      ( \(_, _, _, pairs) ->
                                          mapMaybe (\(fn, fty) -> if eqString fn fname then Just fty else Nothing) pairs
                                      )
                                      ctorInfos
                               in case fieldTypes of
                                    [] -> Left ("missing field type for record selector: " ++ fname)
                                    firstTy : restTys ->
                                      if not (all (fieldAlphaEq firstTy) restTys)
                                        then Left ("conflicting types for record field " ++ (fname ++ (" in datatype " ++ origTyName)))
                                        else do
                                          slot <- termId names (Entity modName fname (FieldSelector origTyName))
                                          body <- buildSelectorBody fname armMeta
                                          Right (Dependency.Bound slot (Just (buildSelectorAnnotation resDecl firstTy)) body)
                          )
                          uniqueFields
           in mapEither concat (mapM buildDatatypeSelectors (zip (sourceDatatypes source) resolvedDatatypes))

-- Only a pure, interleaved managed context can move across a forall.
-- Ordinary, mixed and ill-formed contexts retain the original first group.
peelMethodScheme :: SType -> ([(Flag, String, SType)], [SPredicate], SType)
peelMethodScheme ty =
  let outer vs t = case t of
        SForall f n b rest -> outer ((f, n, b) : vs) rest
        SQualified ps body ->
          let original = (reverse vs, ps, body)
              flattenPureManaged vars preds cur = case cur of
                SForall f n b rest -> flattenPureManaged ((f, n, b) : vars) preds rest
                SQualified qs rest ->
                  if all isZeroArgManagedStack qs
                    then
                      let preds1 = foldlStrict (\acc p -> p : acc) preds qs
                       in seq preds1 (flattenPureManaged vars preds1 rest)
                    else original
                _ -> (reverse vars, reverse preds, cur)
           in case body of
                SForall _ _ _ _ -> flattenPureManaged vs [] t
                SQualified _ _ -> flattenPureManaged vs [] t
                _ -> original
        _ -> (reverse vs, [], t)
   in outer [] ty

-- Reserve binders even in lower bounds and nested types. Synthetic input
-- may already contain names that the source lexer cannot spell.
methodBinderNames :: Set String -> SType -> Set String
methodBinderNames initial root =
  let push ts pred = case pred of
        SPredicate _ args -> append args ts
        -- Method contexts reject rules during kind checking. Keep the
        -- default-method renamer total until that diagnostic is issued.
        SQuantifiedPredicate _ _ _ _ -> ts
      go used work =
        case work of
          [] -> used
          ty : rest ->
            case ty of
              SForall _ v lower body ->
                let used1 = Set.insert compareString v used
                 in seq used1 (go used1 (lower : body : rest))
              SArrow a b -> go used (a : b : rest)
              STypeApp f a -> go used (f : a : rest)
              SCon _ args -> go used (append args rest)
              SQualified ps body -> go used (foldlStrict push (body : rest) ps)
              _ -> go used rest
   in go initial [root]

-- Only the $dm copy is renamed. Position zero denotes a class parameter.
-- The last *visible* method binder owns its spelling in the RHS (across any
-- peeled pure zero-arg managed prefix). In particular, validateBinders sees
-- even the quantifiers past the point where leadingVariables stops, so those
-- must not overwrite this owner. Names found only past that boundary keep
-- their last spelling in the signature without entering the scope of the
-- method body.
buildClassDefaultAnnotation :: String -> [(String, Kind)] -> Set String -> SType -> (SAnnotation, Set String)
buildClassDefaultAnnotation canonicalCls clsParams clsParamSet methodTy =
  let classPositions = M.fromList compareString (map (\(v, _) -> (v, 0)) clsParams)
      collect i inPrefix scope positions vars =
        case vars of
          [] -> (scope, positions)
          (flag, v, lower) : rest ->
            let next = i + 1
                visible = inPrefix && Parser.isExplicitRhsBinder flag v lower
                scope' = if visible then Set.insert compareString v scope else scope
                positions' =
                  if visible || Set.notMember compareString v scope
                    then M.insert compareString v i positions
                    else positions
             in seq next (seq scope' (seq positions' (collect next visible scope' positions' rest)))
   in case peelMethodScheme methodTy of
        (methodVars, methodPreds, bodyTy) ->
          case collect 1 True clsParamSet classPositions methodVars of
            (scope, owners) ->
              let extras = Parser.freeTypeVarsInOrder clsParamSet methodTy
                  initialUsed =
                    methodBinderNames
                      (foldlStrict (\acc v -> Set.insert compareString v acc) clsParamSet extras)
                      methodTy
                  allocHidden used preferred fallbackPrefix =
                    let candidate =
                          if Set.member compareString preferred used
                            then fst (chooseName used fallbackPrefix 0)
                            else preferred
                        used' = Set.insert compareString candidate used
                     in seq used' (candidate, used')
                  hideClass (renames, used) (v, _) =
                    if M.get compareString v owners == 0
                      then (renames, used)
                      else
                        let (hidden, used') =
                              allocHidden
                                used
                                (Parser.implicitTypeVarName ("dm$class$" ++ v))
                                (Parser.implicitTypeVarName ("dm$fresh$class$" ++ (v ++ "$")))
                            renames' = M.insert compareString v hidden renames
                         in seq renames' (seq used' (renames', used'))
                  (classRenames, used1) = foldlStrict hideClass (M.empty, initialUsed) clsParams
                  classVar v = M.findWithDefault compareString v v classRenames
                  clsPred = SPredicate canonicalCls (map (\(v, _) -> STVar (classVar v)) clsParams)
                  revClass =
                    foldlStrict
                      (\acc (v, k) -> (Flexible, classVar v, if Kind.eqKind k Star then SBottom else SBottomKind k) : acc)
                      []
                      clsParams
                  hideExtra (renames, revPref, used) v =
                    let preferred =
                          if Lexer.textStartsAt v 0 "dm$"
                            then Parser.implicitTypeVarName ("dm$extra$" ++ v)
                            else Parser.implicitTypeVarName v
                        (hidden, used') =
                          allocHidden
                            used
                            preferred
                            (Parser.implicitTypeVarName ("dm$fresh$extra$" ++ (v ++ "$")))
                        renames' = M.insert compareString v hidden renames
                        revPref' = (Flexible, hidden, SBottom) : revPref
                     in seq renames' (seq revPref' (seq used' (renames', revPref', used')))
                  (initialRenames, revPrefix, used2) =
                    foldlStrict hideExtra (classRenames, revClass, used1) extras
                  -- A quantifier scopes over its body, never its own lower bound.
                  -- Walk the peeled prefix once, then rebuild from the inside out.
                  go i used renames revBinders vars =
                    case vars of
                      (flag, v, bound) : rest ->
                        let bound' = Parser.renameFreeTypeVars renames bound
                            keep = M.get compareString v owners == i
                            (name, used') =
                              if keep
                                then (v, used)
                                else
                                  allocHidden
                                    used
                                    (Parser.implicitTypeVarName ("dm$" ++ showInt i))
                                    (Parser.implicitTypeVarName ("dm$fresh$" ++ (showInt i ++ "$")))
                            renames' =
                              if keep
                                then M.delete compareString v renames
                                else M.insert compareString v name renames
                            next = i + 1
                            more = (flag, name, bound') : revBinders
                         in seq bound' (seq name (seq used' (seq renames' (seq next (go next used' renames' more rest)))))
                      [] ->
                        let qualified = case Parser.renameFreeTypeVars renames (SQualified methodPreds bodyTy) of
                              SQualified preds body -> SQualified (clsPred : preds) body
                              body -> SQualified [clsPred] body
                         in foldlStrict
                              (\rest (flag, v, bound) -> SForall flag v bound rest)
                              qualified
                              revBinders
                  dmTy = go 1 used2 initialRenames revPrefix methodVars
               in seq scope (seq dmTy (SAnnotation [] dmTy, scope))

buildModuleClassDefaults ::
  (Bindings -> Interface -> SExpr -> Either String (R.Expr Declaration)) ->
  Bindings ->
  Interface ->
  SourceModule ->
  [R.Class Declaration] ->
  Either String [Dependency.Bound]
buildModuleClassDefaults readExpr = buildModuleClassDefaultsIn False emptyFrontendContext (\_ -> readExpr)

buildModuleClassDefaultsIn ::
  Bool ->
  FrontendContext ->
  (Set String -> Bindings -> Interface -> SExpr -> Either String (R.Expr Declaration)) ->
  Bindings ->
  Interface ->
  SourceModule ->
  [R.Class Declaration] ->
  Either String [Dependency.Bound]
buildModuleClassDefaultsIn isMlf ctx readExprWithScope names env source resolvedClasses =
  let defs = sourceClassDefaults (sourceFrontendDecls source)
   in if null defs
        then Right []
        else
          let modName = moduleIdentity source
              methodMap =
                M.fromList
                  (comparePair compareString compareString)
                  ( concatMap
                      ( \(origCls, R.Class canonicalCls clsParams _ resMethods) ->
                          zipWith
                            ( \(origMethodName, origMethodTy) (_, resMethodTy) ->
                                ((className origCls, origMethodName), (canonicalCls, clsParams, origMethodTy, resMethodTy))
                            )
                            (classMethods origCls)
                            resMethods
                      )
                      (zip (sourceClasses source) resolvedClasses)
                  )
           in mapM
                ( \(origClsName, origMethodName, defaultExpr) ->
                    case M.lookup (comparePair compareString compareString) (origClsName, origMethodName) methodMap of
                      Nothing -> Left ("default method for undeclared class method: " ++ (origClsName ++ ("." ++ origMethodName)))
                      Just (canonicalCls, clsParams, origMethodTy, resolvedMethodTy) ->
                        do
                          let methodEntity = Entity modName origMethodName (Method origClsName)
                              clsParamSet = Set.fromList compareString (map fst clsParams)
                          dmSlot <- termId names (Entity modName ("$dm$" ++ (origClsName ++ ("$" ++ origMethodName))) Value)
                          validateDefiningInfixHead ctx env methodEntity origMethodName defaultExpr
                          dmMethodTy <-
                            if M.null (contextSynonyms ctx)
                              then Right resolvedMethodTy
                              else resolveMethodDefaultTypeWithSynonyms ctx clsParamSet names env origMethodTy
                          case buildClassDefaultAnnotation canonicalCls clsParams clsParamSet dmMethodTy of
                            (dmAnn, scope) -> do
                              let dmTypeScope = if isMlf then scope else Set.empty
                              dmBody <- seq dmTypeScope (readExprWithScope dmTypeScope names env defaultExpr)
                              Right (Dependency.Bound dmSlot (Just dmAnn) dmBody)
                )
                defs

renameModule = renameModuleIn emptyFrontendContext resolveExprInScoped

renameModuleWith readExpr = renameModuleIn emptyFrontendContext (\_ _ _ -> readExpr)

renameModuleIn ctx readExprFor names local env source = do
  let isMlf = Lexer.isMlfHaskellSyntax (sourceSyntax source)
      readExprWithScope = readExprFor ctx isMlf
  ds <- mapM (renameDatatypeIn ctx names local env) (sourceDatatypes source)
  cs <- mapM (renameClassIn ctx names local env) (sourceClasses source)
  -- Every instance in this module sees the same imports and local declarations.
  let methods = if Lexer.isHaskellSurfaceSyntax (sourceSyntax source) then Just (sourceMethodVisible env) else Nothing
  let rename inst = do
        result <- renameInstanceWithMethodsIn isMlf ctx readExprWithScope methods names env inst
        -- UndecidableInstances permits a directly written variable head. Only
        -- here can we still distinguish it from an expanded single alias.
        when
          (isMlf && sourceAllowUndecidableInstances (sourceFrontendDecls source))
          ( case (instanceHead inst, result) of
              ([raw], R.Instance _ _ _ [ty] _) ->
                case (fst (collectTypeAppSpine raw), fst (collectTypeAppSpine ty)) of
                  (SCon _ _, STVar _) -> Left "instance head must start with a named type constructor"
                  _ -> Right ()
              _ -> Right ()
          )
        Right result
  instances <- mapM rename (sourceInstances source)
  values <-
    mapM
      ( \(original, annotation, expression) -> do
          entity <- lookupEntity Terms original local
          i <- termId names entity
          (a, rhsScope) <- resolveOptionalValueAnnotationIn isMlf ctx Set.empty names env annotation
          validateDefiningInfixHead ctx env entity original expression
          mapEither (Dependency.Bound i a) (readExprWithScope rhsScope names env expression)
      )
      (sourceValues source)
  wrappers <- buildModuleWrappers names source ds
  selectors <- buildModuleSelectors names source ds
  defaults <- buildModuleClassDefaultsIn isMlf ctx readExprWithScope names env source cs
  body <- case sourceBody source of
    Nothing -> Right Nothing
    Just expression -> mapEither Just (readExprWithScope Set.empty names env expression)
  let allBindings =
        if (null wrappers && (null selectors && null defaults))
          then values
          else append values (append wrappers (append selectors defaults))
  Right (Renamed (bindingSymbols names) ds cs instances allBindings body)

renamedSymbols (Renamed symbols _ _ _ _ _) = symbols

renamedDatatypes (Renamed _ ds _ _ _ _) = ds

resolvedClasses (Renamed _ _ cs _ _ _) = cs

resolvedInstances (Renamed _ _ _ instances _ _) = instances

renamedBindings (Renamed _ _ _ _ bindings _) = bindings

resolvedBody (Renamed _ _ _ _ _ body) = body

renamedClasses r = map (R.namedClass (Dependency.symbolName (renamedSymbols r))) (resolvedClasses r)

renamedInstances r = map (R.namedInstance (Dependency.symbolName (renamedSymbols r))) (resolvedInstances r)

renamedValueNames r = map (compose (Dependency.symbolName (renamedSymbols r)) Dependency.boundId) (renamedBindings r)

renamedValues r = map (Dependency.boundValue (renamedSymbols r)) (renamedBindings r)

renamedBody r = mapOptional (R.namedExpr (Dependency.symbolName (renamedSymbols r))) (resolvedBody r)

resolvedSource (Resolved source _ _) = source

resolvedScope (Resolved _ env _) = env

resolvedContents (Resolved _ _ content) = content

resolvedExports mode entry =
  do
    let source = resolvedSource entry
    declared <- locals source
    let local =
          if isBuiltinModule (moduleIdentity source)
            then union declared (interface (builtinEntities source))
            else declared
    exportsFor mode source local (resolvedScope entry)

-- Run the original strict selectors after the namespace fixed point. This
-- preserves private-name, missing-member and conflicting-export diagnostics.
resolveOneWith = resolveModuleUsingWithFrontend (\_ source env _ renamed _ -> Right (Resolved source env renamed))

-- These legacy wrappers have no synonym table. Use the WithFrontend entries
-- to resolve instance heads that depend on frontend metadata.
resolveModuleUsing complete =
  resolveModuleUsingWithFrontend
    (\names source env exported renamed _ -> complete names source env exported renamed)
    emptyFrontendContext
    emptyOwnFrontendTables

resolveModuleUsingWithFrontend = resolveModuleWithIn (\ctx -> renameModuleIn ctx resolveExprInScoped)

resolveFileModuleUsing complete =
  resolveFileModuleUsingWithFrontend
    (\names source env exported renamed _ -> complete names source env exported renamed)
    emptyFrontendContext
    emptyOwnFrontendTables

resolveFileModuleUsingWithFrontend = resolveModuleWithIn (\ctx -> renameModuleIn ctx resolveFileExprInScoped)

resolveModuleWith rename complete =
  resolveModuleWithIn
    (\_ -> rename)
    (\b s e ex r _ -> complete b s e ex r)
    emptyFrontendContext
    emptyOwnFrontendTables

moduleFrontendFor :: OwnFrontendTables -> String -> Set Entity -> FrontendMetadata
moduleFrontendFor (OwnFrontendTables ownFixities ownSynonyms ownNewtypes ownRecords ownClassDefaults ownStricts ownFunDeps) modName exportedSet =
  let modFixities =
        filter
          (\(entity, _) -> Set.member compareEntity entity exportedSet)
          (M.findWithDefault compareString [] modName ownFixities)
      modSynonyms =
        mapMaybe
          ( \(entity, decl) ->
              if Set.member compareEntity entity exportedSet then Just decl else Nothing
          )
          (M.findWithDefault compareString [] modName ownSynonyms)
      ctorVisible ctorEntity fieldEntities =
        Set.member compareEntity ctorEntity exportedSet
          || any (\fe -> Set.member compareEntity fe exportedSet) fieldEntities
      modNewtypes =
        mapMaybe
          ( \(entity, fieldEntities, entry) ->
              if ctorVisible entity fieldEntities then Just entry else Nothing
          )
          (M.findWithDefault compareString [] modName ownNewtypes)
      modRecords =
        mapMaybe
          ( \(entity, fieldEntities, entry) ->
              if ctorVisible entity fieldEntities then Just entry else Nothing
          )
          (M.findWithDefault compareString [] modName ownRecords)
      modClassDefaults =
        mapMaybe
          ( \(entity, entry) ->
              if Set.member compareEntity entity exportedSet then Just entry else Nothing
          )
          (M.findWithDefault compareString [] modName ownClassDefaults)
      modStricts =
        mapMaybe
          ( \(entity, fieldEntities, entry) ->
              if ctorVisible entity fieldEntities then Just entry else Nothing
          )
          (M.findWithDefault compareString [] modName ownStricts)
      -- A hidden class can occur in the context of an exported value.
      modFunDeps = M.findWithDefault compareString [] modName ownFunDeps
   in if null modFunDeps && (null modFixities && (null modSynonyms && (null modNewtypes && (null modRecords && (null modClassDefaults && null modStricts)))))
        then emptyFrontendMetadata
        else FrontendMetadata modFixities modSynonyms modNewtypes modRecords modClassDefaults modStricts modFunDeps

resolveModuleWithIn renameIn complete ctx ownTables mode names localMap exports source =
  do
    let modName = moduleIdentity source
        customPrelude = hasExternalPrelude localMap exports
    local <-
      case M.lookup compareString modName localMap of
        Nothing -> Left "missing module declarations"
        Just env -> Right env
    env <-
      if eqString modName "MLF.Primitive"
        then Right local
        else scopeWith customPrelude mode exports source local
    exported <- exportsForWith customPrelude mode source local env
    validateSharedIdentities source env exported
    renamed <-
      mapLeft
        (\message -> (sourcePath source ++ (": " ++ message)))
        (renameIn ctx names local env source)
    let modFrontend = moduleFrontendFor ownTables modName (visible exported)
    complete names source env exported renamed modFrontend

prepareCrateFrontend ::
  PreludeMode ->
  FrontendMetadata ->
  [DataDecl] ->
  Map String (V.Index Declaration) ->
  Bindings ->
  Map String Interface ->
  Map String Interface ->
  [SourceModule] ->
  Either String (FrontendContext, OwnFrontendTables, FrontendMetadata)
prepareCrateFrontend mode externalFrontend externalData slotByName bindings localMap exports modules =
  mapEither fst (prepareCrateFrontendWithVia mode externalFrontend externalData slotByName bindings localMap exports modules)

prepareCrateFrontendWithVia mode externalFrontend externalData slotByName bindings localMap exports modules =
  let hasLocalFrontend =
        any (\source -> not (isEmptySourceFrontendDecls (sourceFrontendDecls source))) modules
      hasMlfSyntax =
        any (\source -> Lexer.isMlfHaskellSyntax (sourceSyntax source)) modules
   in if (not hasLocalFrontend && (not hasMlfSyntax && isEmptyFrontendMetadata externalFrontend))
        then Right ((emptyFrontendContext, emptyOwnFrontendTables, emptyFrontendMetadata), M.empty)
        else do
          let collectModuleFixities source =
                let modName = moduleIdentity source
                    fixDecls = sourceFixities (sourceFrontendDecls source)
                 in if null fixDecls
                      then Right (modName, [])
                      else do
                        local <-
                          case M.lookup compareString modName localMap of
                            Nothing -> Left "missing module declarations"
                            Just env -> Right env
                        let addOp acc fixity op =
                              do
                                let prec = Parser.precedence fixity
                                when (prec < 0 || prec > 9) (Left "fixity precedence must be between 0 and 9")
                                entity <-
                                  mapLeft
                                    (\_ -> ("fixity declaration for undeclared operator: " ++ op))
                                    (lookupEntity Terms op local)
                                when
                                  (M.member compareEntity entity acc)
                                  (Left ("duplicate fixity declaration for " ++ op))
                                Right (M.insert compareEntity entity fixity acc)
                            addDecl acc (FixityDecl fixity ops) = foldM (\m op -> addOp m fixity op) acc ops
                        entries <-
                          mapLeft
                            (\message -> (sourcePath source ++ (": " ++ message)))
                            (foldM addDecl M.empty fixDecls)
                        Right (modName, M.toList entries)
          fixityRows <- mapM collectModuleFixities modules
          let ownFixitiesByModule = M.fromList compareString (filter (\p -> not (null (snd p))) fixityRows)
              ownFixityEntries = concatMap snd fixityRows
              externalFixityMap = M.fromList compareEntity (frontendFixities externalFrontend)
              ownFixityMap = M.fromList compareEntity ownFixityEntries
              allFixities =
                M.union
                  compareEntity
                  ownFixityMap
                  (M.union compareEntity externalFixityMap builtinEntityFixities)
              externalSynonyms =
                M.fromList
                  compareString
                  (map (\d@(TypeSynonymDecl n _ _) -> (n, d)) (frontendTypeSynonyms externalFrontend))
          rawSynonymRows <-
            let customPrelude = hasExternalPrelude localMap exports
             in mapM
                  ( \source ->
                      let modName = moduleIdentity source
                          syns = sourceTypeSynonyms (sourceFrontendDecls source)
                       in if null syns
                            then Right []
                            else do
                              local <-
                                case M.lookup compareString modName localMap of
                                  Nothing -> Left "missing module declarations"
                                  Just env -> Right env
                              env <-
                                if eqString modName "MLF.Primitive"
                                  then Right local
                                  else scopeWith customPrelude mode exports source local
                              mapM
                                ( \decl@(TypeSynonymDecl name _ _) ->
                                    do
                                      let entity = Entity modName name TypeSynonym
                                      canonical <- bindingSpelling bindings entity
                                      Right (canonical, (modName, entity, sourcePath source, (env, decl)))
                                )
                                syns
                  )
                  modules
          let flatRaw = concat rawSynonymRows
              rawLocals =
                M.fromList
                  compareString
                  (map (\(canonical, (_, _, path, (env, decl))) -> (canonical, (path, env, decl))) flatRaw)
          expandedSynonyms <-
            if M.null rawLocals
              then Right externalSynonyms
              else
                foldM
                  ( \acc (canonical, (path, synEnv, TypeSynonymDecl _ synParams synRhs)) ->
                      if M.member compareString canonical acc
                        then Right acc
                        else do
                          (expandedRhs, expInner) <-
                            mapLeft
                              (\message -> (path ++ (": " ++ message)))
                              ( resolveTypeDfs
                                  bindings
                                  rawLocals
                                  synEnv
                                  (Set.fromList compareString (map fst synParams))
                                  (Set.singleton canonical)
                                  acc
                                  synRhs
                              )
                          Right (M.insert compareString canonical (TypeSynonymDecl canonical synParams expandedRhs) expInner)
                  )
                  externalSynonyms
                  (M.toList rawLocals)
          let typeFieldEntitiesFor source =
                M.fromListWith
                  compareString
                  append
                  ( map
                      ( \(RecordFieldDecl tyName _ fnames) ->
                          (tyName, map (\f -> Entity (moduleIdentity source) f (FieldSelector tyName)) fnames)
                      )
                      (sourceRecordFields (sourceFrontendDecls source))
                  )
          ownNewtypeRows <-
            mapM
              ( \source ->
                  let modName = moduleIdentity source
                      nts = sourceNewtypes (sourceFrontendDecls source)
                      fieldEntitiesByType = typeFieldEntitiesFor source
                   in if null nts
                        then Right (modName, [])
                        else do
                          entries <-
                            mapM
                              ( \(tyName, ctorName) ->
                                  do
                                    let tyEntity = Entity modName tyName Datatype
                                        ctorEntity = Entity modName ctorName (Constructor tyName)
                                        wrapperEntity = Entity modName ("$newtype$" ++ ctorName) Value
                                        typeFields = M.findWithDefault compareString [] tyName fieldEntitiesByType
                                    canonicalTy <- bindingSpelling bindings tyEntity
                                    canonicalCtor <- bindingSpelling bindings ctorEntity
                                    wrapperName <- bindingSpelling bindings wrapperEntity
                                    wrapperSlot <- termId bindings wrapperEntity
                                    Right (ctorEntity, typeFields, (canonicalTy, canonicalCtor, wrapperName), (canonicalCtor, wrapperSlot))
                              )
                              nts
                          Right (modName, entries)
              )
              modules
          ownStrictRows <-
            mapM
              ( \source ->
                  let modName = moduleIdentity source
                      sts = sourceStrictFields (sourceFrontendDecls source)
                      fieldEntitiesByType = typeFieldEntitiesFor source
                   in if null sts
                        then Right (modName, [])
                        else do
                          local <-
                            case M.lookup compareString modName localMap of
                              Nothing -> Left "missing module declarations"
                              Just env -> Right env
                          entries <-
                            mapM
                              ( \(ctorName, bits) ->
                                  do
                                    ctorEntity <- lookupEntity Terms ctorName local
                                    let wrapperEntity = Entity modName ("$strict$" ++ ctorName) Value
                                        typeFields =
                                          case role ctorEntity of
                                            Constructor tyName -> M.findWithDefault compareString [] tyName fieldEntitiesByType
                                            _ -> []
                                    canonicalCtor <- bindingSpelling bindings ctorEntity
                                    wrapperName <- bindingSpelling bindings wrapperEntity
                                    wrapperSlot <- termId bindings wrapperEntity
                                    Right (ctorEntity, typeFields, (canonicalCtor, bits, wrapperName), (canonicalCtor, wrapperSlot))
                              )
                              sts
                          Right (modName, entries)
              )
              modules
          ownRecordRows <-
            mapM
              ( \source ->
                  let modName = moduleIdentity source
                      recs = sourceRecordFields (sourceFrontendDecls source)
                      fieldEntitiesByType = typeFieldEntitiesFor source
                   in if null recs
                        then Right (modName, [])
                        else do
                          entries <-
                            mapM
                              ( \(RecordFieldDecl tyName ctorName fnames) ->
                                  do
                                    let tyEntity = Entity modName tyName Datatype
                                        ctorEntity = Entity modName ctorName (Constructor tyName)
                                        typeFields = M.findWithDefault compareString [] tyName fieldEntitiesByType
                                    canonicalTy <- bindingSpelling bindings tyEntity
                                    canonicalCtor <- bindingSpelling bindings ctorEntity
                                    Right (ctorEntity, typeFields, (canonicalTy, canonicalCtor, fnames))
                              )
                              recs
                          Right (modName, entries)
              )
              modules
          ownClassDefaultRows <-
            mapM
              ( \source ->
                  let modName = moduleIdentity source
                      defs = sourceClassDefaults (sourceFrontendDecls source)
                   in if null defs
                        then Right (modName, [])
                        else do
                          entries <-
                            mapM
                              ( \(clsName, methodName, _) ->
                                  do
                                    let clsEntity = Entity modName clsName Class
                                        methodEntity = Entity modName methodName (Method clsName)
                                        dmEntity = Entity modName ("$dm$" ++ (clsName ++ ("$" ++ methodName))) Value
                                    canonicalCls <- bindingSpelling bindings clsEntity
                                    canonicalMethod <- bindingSpelling bindings methodEntity
                                    methodSlot <- termId bindings methodEntity
                                    dmName <- bindingSpelling bindings dmEntity
                                    dmSlot <- termId bindings dmEntity
                                    Right (clsEntity, (canonicalCls, canonicalMethod, dmName), (canonicalCls, (canonicalMethod, methodSlot, dmSlot)))
                              )
                              defs
                          Right (modName, entries)
              )
              modules
          ownFunDeps <-
            traverseEither
              ( \source -> do
                  let ownerName = moduleIdentity source
                  rows <-
                    traverseEither
                      ( \(cls, deps) -> do
                          key <- bindingSpelling bindings (Entity ownerName cls Class)
                          Right (key, deps)
                      )
                      (sourceClassFunDeps (sourceFrontendDecls source))
                  Right (ownerName, sortClassFunDeps rows)
              )
              modules
          localDataMetaRows <-
            mapM
              ( \source ->
                  let modName = moduleIdentity source
                   in mapM
                        ( \decl ->
                            do
                              let tyName = D.datatypeName decl
                              canonicalTy <- bindingSpelling bindings (Entity modName tyName Datatype)
                              ctors <-
                                mapM
                                  ( \ctor ->
                                      do
                                        canonicalCtor <- bindingSpelling bindings (Entity modName (D.constructorName ctor) (Constructor tyName))
                                        Right (canonicalCtor, length (D.constructorFields ctor))
                                  )
                                  (D.datatypeConstructors decl)
                              Right ((canonicalTy, length ctors), ctors)
                        )
                        (sourceDatatypes source)
              )
              modules
          let lookupExternalSlot slotName =
                case M.lookup compareString slotName slotByName of
                  Just slot -> Right slot
                  Nothing -> Left ("missing external frontend slot: " ++ slotName)
          extNewtypeWrappers <-
            mapM
              ( \(_, canonicalCtor, wrapperName) ->
                  mapEither (canonicalCtor,) (lookupExternalSlot wrapperName)
              )
              (frontendNewtypes externalFrontend)
          extStrictWrappers <-
            mapM
              ( \(canonicalCtor, _, wrapperName) ->
                  mapEither (canonicalCtor,) (lookupExternalSlot wrapperName)
              )
              (frontendStrictFields externalFrontend)
          extClassDefaultEntries <-
            mapM
              ( \(canonicalCls, canonicalMethod, dmName) ->
                  do
                    methodSlot <- lookupExternalSlot canonicalMethod
                    dmSlot <- lookupExternalSlot dmName
                    Right (canonicalCls, (canonicalMethod, methodSlot, dmSlot))
              )
              (frontendClassDefaults externalFrontend)
          let ownNewtypesByModule =
                M.fromList
                  compareString
                  ( map
                      (\(m, rows) -> (m, map (\(e, fs, entry, _) -> (e, fs, entry)) rows))
                      (filter (\p -> not (null (snd p))) ownNewtypeRows)
                  )
              ownStrictsByModule =
                M.fromList
                  compareString
                  ( map
                      (\(m, rows) -> (m, map (\(e, fs, entry, _) -> (e, fs, entry)) rows))
                      (filter (\p -> not (null (snd p))) ownStrictRows)
                  )
              ownRecordsByModule =
                M.fromList compareString (filter (\p -> not (null (snd p))) ownRecordRows)
              ownClassDefaultsByModule =
                M.fromList
                  compareString
                  ( map
                      (\(m, rows) -> (m, map (\(e, entry, _) -> (e, entry)) rows))
                      (filter (\p -> not (null (snd p))) ownClassDefaultRows)
                  )
              localWrapperPairs =
                append
                  (concatMap (\(_, rows) -> map (\(_, _, _, pair) -> pair) rows) ownNewtypeRows)
                  (concatMap (\(_, rows) -> map (\(_, _, _, pair) -> pair) rows) ownStrictRows)
              allWrappers =
                M.union
                  compareString
                  (M.fromList compareString localWrapperPairs)
                  (M.fromList compareString (append extNewtypeWrappers extStrictWrappers))
              allNewtypeCtors =
                Set.fromList
                  compareString
                  ( append
                      (concatMap (\(_, rows) -> map (\(_, _, (_, c, _), _) -> c) rows) ownNewtypeRows)
                      (map (\(_, c, _) -> c) (frontendNewtypes externalFrontend))
                  )
              allStrictMap =
                M.union
                  compareString
                  ( M.fromList
                      compareString
                      (concatMap (\(_, rows) -> map (\(_, _, (c, bits, _), _) -> (c, bits)) rows) ownStrictRows)
                  )
                  ( M.fromList
                      compareString
                      (map (\(c, bits, _) -> (c, bits)) (frontendStrictFields externalFrontend))
                  )
              allRecordEntries =
                append
                  (concatMap (\(_, rows) -> map (\(_, _, entry) -> entry) rows) ownRecordRows)
                  (frontendRecords externalFrontend)
              allRecordCtors =
                M.fromList
                  compareString
                  (map (\(ty, ctor, fs) -> (ctor, (ty, fs))) allRecordEntries)
              recordsByType =
                M.fromListWith
                  compareString
                  append
                  (map (\(ty, ctor, fs) -> (ty, [(ctor, fs)])) allRecordEntries)
              flatLocalData = concat localDataMetaRows
              localTypeCtorCounts = map fst flatLocalData
              externalTypeCtorCounts =
                map (\d -> (D.datatypeName d, length (D.datatypeConstructors d))) externalData
              allTypeCtorCounts =
                M.union
                  compareString
                  (M.fromList compareString localTypeCtorCounts)
                  (M.fromList compareString externalTypeCtorCounts)
              allTypeRecords =
                M.mapWithKey
                  ( \ty recCtors ->
                      let total = M.findWithDefault compareString (length recCtors) ty allTypeCtorCounts
                       in (total, recCtors)
                  )
                  recordsByType
              localCtorArities = concatMap snd flatLocalData
              externalCtorArities =
                concatMap
                  (\d -> map (\c -> (D.constructorName c, length (D.constructorFields c))) (D.datatypeConstructors d))
                  externalData
              allCtorArities =
                M.union
                  compareString
                  (M.fromList compareString localCtorArities)
                  (M.fromList compareString externalCtorArities)
              localClassDefaultEntries =
                concatMap (\(_, rows) -> map (\(_, _, entry) -> entry) rows) ownClassDefaultRows
              allClassDefaults =
                M.fromListWith
                  compareString
                  append
                  ( map
                      (\(cls, item) -> (cls, [item]))
                      (append localClassDefaultEntries extClassDefaultEntries)
                  )
              ownSynonymsByModule =
                M.fromListWith
                  compareString
                  append
                  ( map
                      ( \(canonical, (modName, entity, _, _)) ->
                          case M.lookup compareString canonical expandedSynonyms of
                            Nothing -> panic "missing expanded local type synonym"
                            Just decl -> (modName, [(entity, decl)])
                      )
                      flatRaw
                  )
              ownTables =
                OwnFrontendTables
                  ownFixitiesByModule
                  ownSynonymsByModule
                  ownNewtypesByModule
                  ownRecordsByModule
                  ownClassDefaultsByModule
                  ownStrictsByModule
                  (M.fromList compareString (filter (\row -> not (null (snd row))) ownFunDeps))
              exportedByModule source =
                let modName = moduleIdentity source
                    customPrelude = hasExternalPrelude localMap exports
                 in do
                      local <-
                        case M.lookup compareString modName localMap of
                          Nothing -> Left "missing module declarations"
                          Just env -> Right env
                      env <-
                        if eqString modName "MLF.Primitive"
                          then Right local
                          else scopeWith customPrelude mode exports source local
                      exported <- exportsForWith customPrelude mode source local env
                      Right (moduleFrontendFor ownTables modName (visible exported))
          exportedFrontends <- mapM exportedByModule modules
          let context = FrontendContext allFixities expandedSynonyms allWrappers allNewtypeCtors allRecordCtors allTypeRecords allStrictMap allCtorArities allClassDefaults
              needsVia source = any (\i -> isJust (Surface.viaType (instanceContext i))) (sourceInstances source)
              -- Resolve fields once, before instances. A via wrapper may be
              -- declared later or in another module in this same crate.
              resolveData source = do
                let name = moduleIdentity source
                    local = M.findWithDefault compareString emptyInterface name localMap
                env <- if isBuiltinModule name then Right local else scopeWith (hasExternalPrelude localMap exports) mode exports source local
                mapM (renameDatatypeIn context bindings local env) (sourceDatatypes source)
          types <-
            if any needsVia modules
              then do
                localData <- mapM resolveData modules
                Right (M.fromList compareString (map (\d -> (D.datatypeName d, d)) (append externalData (concat localData))))
              else Right M.empty
          Right ((context, ownTables, mergeFrontendMetadata exportedFrontends), types)

-- External-only modules are leaf vertices. Publish only owners from the
-- input table, using the existing name sets required by crate interfaces.
moduleReach :: Map String (Set String) -> Map String (Set String)
moduleReach direct =
  let entries = M.toList (M.map Set.toList direct)
      leaves = concatMap (\entry -> map (\name -> (name, [])) (snd entry)) entries
      graph = Dependency.moduleGraph (append leaves entries)
      nodes = Dependency.graphNodes graph
      closed = Dependency.reachTable (Dependency.graphRows graph)
      reach name = case Dependency.graphId graph name of
        Nothing -> panic "missing module reach owner"
        Just i ->
          Set.fromDistinctAscList
            (map (\j -> fst (V.at nodes (V.fromInt j))) (IS.toAscList (V.at closed i)))
   in M.mapWithKey (\name _ -> reach name) direct

crateReach mode modules = crateReachWith False mode modules

crateReachWith customPrelude mode modules =
  let direct =
        M.fromList
          compareString
          ( map
              ( \source ->
                  ( moduleIdentity source,
                    Set.fromList
                      compareString
                      ( append
                          (if Lexer.isSharedSyntax (sourceSyntax source) then ["MLF.Primitive"] else [])
                          (map importedModule (importsForWith customPrelude mode source))
                      )
                  )
              )
              modules
          )
   in moduleReach direct

candidateScope reach instances ownerName =
  let reachable = M.findWithDefault compareString Set.empty ownerName reach
   in IS.fromList
        ( catMaybes
            ( mapIndexed
                ( \index inst ->
                    if Set.member compareString (fst inst) reachable then Just index else Nothing
                )
                instances
            )
        )

bindValues publicNames values expression =
  mapLeft (displayNames publicNames) (Surface.bindValues values expression)

closeInstance publicNames values valueMap inst =
  mapLeft (displayNames publicNames) (Surface.closeSourceInstance values valueMap inst)

resolveCrate ::
  PreludeMode ->
  Map String Interface ->
  (Entity -> String) ->
  [SourceModule] ->
  Either String ResolvedCrate
resolveCrate mode external mangle supplied =
  resolveWithTermKey mode external mangle termIdentity supplied

-- The artifact producer supplies the defining crate/module/role encoding.
-- Source-only clients can choose colliding display names independently.
-- Imported aliases require resolveCrateDefinitionsWithFrontend.
resolveCrateDefinitions mode external definition supplied =
  resolveCrateDefinitionsWithFrontend mode external emptyFrontendMetadata definition supplied

resolveCrateDefinitionsWithFrontend ::
  PreludeMode ->
  Map String Interface ->
  FrontendMetadata ->
  (Entity -> String) ->
  [SourceModule] ->
  Either String ResolvedCrate
resolveCrateDefinitionsWithFrontend mode external externalFrontend =
  resolveCrateDefinitionsWithFrontendData mode external externalFrontend []

resolveCrateDefinitionsWithFrontendData ::
  PreludeMode ->
  Map String Interface ->
  FrontendMetadata ->
  [DataDecl] ->
  (Entity -> String) ->
  [SourceModule] ->
  Either String ResolvedCrate
resolveCrateDefinitionsWithFrontendData mode external externalFrontend externalData definition supplied =
  resolveWithTermKeyUsing (resolvePlanWithKeyWithFrontendData externalFrontend externalData) mode external definition definition supplied

resolveWithTermKey = resolveWithTermKeyUsing resolvePlanWithKey

resolveWithTermKeyUsing = resolveWithTermKeyUsingWith False

resolveWithTermKeyUsingWith allowed finish mode external mangle stable supplied = do
  plan <- prepareCrateResolutionWith allowed mode external supplied
  finish
    ( \_ entities ->
        Names
          ( M.fromList
              compareEntity
              (map (\entity -> (entity, mangle entity)) (Set.toList entities))
          )
    )
    stable
    plan

data CrateResolution
  = CrateResolution
      PreludeMode
      [SourceModule]
      (Map String Interface)
      (Map String Interface)
      (Set Entity)

resolveCrateWithAllocator ::
  PreludeMode ->
  Map String Interface ->
  ([SourceModule] -> Set Entity -> Names) ->
  [SourceModule] ->
  Either String ResolvedCrate
-- An instance implements its class's methods even when those method names
-- are intentionally omitted from the class's imported source namespace.
resolveCrateWithAllocator mode external allocate supplied = do
  plan <- prepareCrateResolution mode external supplied
  resolveCratePlan allocate plan

prepareCrateResolution = prepareCrateResolutionWith False

prepareCrateResolutionWith allowed mode external supplied =
  if null supplied
    then Left "no entry module"
    else do
      checkBuiltinDefinitionsWith allowed supplied
      validateSharedModuleCycles supplied
      let identities = map moduleIdentity supplied
      unless
        (length identities == length (nubBy eqString identities))
        (Left "duplicate source module")
      mapM_
        ( \name ->
            when
              (M.member compareString name external)
              (Left ("source module conflicts with external module: " ++ name))
        )
        identities
      let useFacade =
            any
              ( \source ->
                  ( Lexer.isSharedSyntax (sourceSyntax source)
                      || any
                        (\entry -> eqString (importedModule entry) "MLF.Primitive")
                        (importsFor mode source)
                  )
              )
              supplied
      let modules =
            if ( useFacade
                   && ( not (M.member compareString "MLF.Primitive" external)
                          && not (elem eqString "MLF.Primitive" identities)
                      )
               )
              then primitiveSource : supplied
              else supplied
      localEntries <-
        mapM
          ( \source ->
              do
                local <- localsWith allowed source
                Right
                  ( moduleIdentity source,
                    if isBuiltinModule (moduleIdentity source)
                      then union local (interface (builtinEntities source))
                      else local
                  )
          )
          modules
      let localMap = M.fromList compareString localEntries
          customPrelude = hasExternalPrelude localMap external
      let exports = crateExports mode external localMap modules
      methodEntities <-
        mapM
          ( \source ->
              do
                let local =
                      M.findWithDefault
                        compareString
                        emptyInterface
                        (moduleIdentity source)
                        localMap
                env <-
                  if isBuiltinModule (moduleIdentity source)
                    then Right local
                    else scopeWith customPrelude mode exports source local
                validateKindNames env (sourceFrontendDecls source)
                methods <-
                  mapM
                    ( \inst ->
                        do
                          klass <- lookupClassEntity (instanceClass inst) env
                          Right
                            ( map
                                ( \method ->
                                    Entity (owner klass) (fst method) (Method (spelling klass))
                                )
                                (instanceMethods inst)
                            )
                    )
                    (sourceInstances source)
                Right (concat methods)
          )
          modules
      let baseEntities =
            Set.unions
              compareEntity
              ( Set.fromList compareEntity primitiveEntities
                  : append
                    (map (\entry -> visible (snd entry)) localEntries)
                    ( append
                        (map visible (M.elems external))
                        [Set.fromList compareEntity (concat methodEntities)]
                    )
              )
          selectorParents =
            mapMaybe
              ( \entity ->
                  case role entity of
                    FieldSelector tyName -> Just (Entity (owner entity) tyName Datatype)
                    _ -> Nothing
              )
              (Set.toList baseEntities)
          allEntities =
            if null selectorParents
              then baseEntities
              else Set.union compareEntity baseEntities (Set.fromList compareEntity selectorParents)
      Right (CrateResolution mode modules localMap exports allEntities)

resolveCratePlan allocate = resolvePlanWithKey allocate termIdentity

resolvePlanWithKey = resolvePlanWithKeyWithFrontend emptyFrontendMetadata

resolvePlanWithKeyWithFrontend externalFrontend =
  resolvePlanWithKeyWithFrontendData externalFrontend []

resolvePlanWithKeyWithFrontendData externalFrontend externalData =
  resolveModuleRowsWithFrontendExtrasWithReach externalFrontend externalData resolveOneWith fullResolutionWithExtras

fullResolution mode modules bindings resolved =
  fullResolutionWithFrontend mode modules bindings resolved emptyFrontendMetadata Set.empty

fullResolutionWithFrontend mode modules bindings resolved frontend newtypes =
  fullResolutionWithFrontendWith False mode modules bindings resolved frontend newtypes

fullResolutionWithFrontendWith customPrelude mode modules bindings resolved frontend newtypes =
  fullResolutionWithExtras customPrelude mode modules bindings resolved frontend (inferenceExtras newtypes emptyFrontendMetadata frontend modules)

fullResolutionWithExtras customPrelude mode modules bindings resolved frontend extras =
  let instances =
        concatMap
          ( \entry ->
              map
                (\inst -> (moduleIdentity (resolvedSource entry), inst))
                (resolvedInstances (resolvedContents entry))
          )
          resolved
      reach = crateReachWith customPrelude mode modules
      scopes =
        M.fromList
          compareString
          ( map
              ( \source ->
                  let name = moduleIdentity source
                   in (name, candidateScope reach instances name)
              )
              modules
          )
   in ResolvedCrate bindings resolved scopes reach frontend extras

resolveModuleRows resolve complete =
  resolveModuleRowsWithFrontend
    emptyFrontendMetadata
    (\_ _ mode bindings localMap exports source -> resolve mode bindings localMap exports source)
    (\mode modules bindings resolved _ _ -> complete mode modules bindings resolved)

localWrapperEntities :: [SourceModule] -> [Entity]
localWrapperEntities modules =
  concatMap
    ( \source ->
        let modName = moduleIdentity source
            decls = sourceFrontendDecls source
            ntEntities = map (\(_, ctor) -> Entity modName ("$newtype$" ++ ctor) Value) (sourceNewtypes decls)
            stEntities = map (\(ctor, _) -> Entity modName ("$strict$" ++ ctor) Value) (sourceStrictFields decls)
            dmEntities = map (\(cls, m, _) -> Entity modName ("$dm$" ++ (cls ++ ("$" ++ m))) Value) (sourceClassDefaults decls)
         in append ntEntities (append stEntities dmEntities)
    )
    modules

externalWrapperNames :: FrontendMetadata -> [String]
externalWrapperNames meta =
  if isEmptyFrontendMetadata meta
    then []
    else
      append
        (map (\(_, _, w) -> w) (frontendNewtypes meta))
        ( append
            (map (\(_, _, w) -> w) (frontendStrictFields meta))
            (map (\(_, _, w) -> w) (frontendClassDefaults meta))
        )

externalDefaultMethods :: FrontendMetadata -> [(String, String)]
externalDefaultMethods meta =
  if isEmptyFrontendMetadata meta
    then []
    else map (\(cls, m, _) -> (m, cls)) (frontendClassDefaults meta)

resolveModuleRowsWithFrontend externalFrontend =
  resolveModuleRowsWithFrontendData externalFrontend []

resolveModuleRowsWithFrontendData externalFrontend externalData resolve complete =
  resolveModuleRowsWithFrontendDataWithReach
    externalFrontend
    externalData
    resolve
    (\_ -> complete)

resolveModuleRowsWithFrontendDataWithReach externalFrontend externalData resolve complete =
  resolveModuleRowsWithFrontendExtrasWithReach
    externalFrontend
    externalData
    resolve
    ( \selected mode modules bindings resolved frontend extras ->
        complete selected mode modules bindings resolved frontend (newtypeCtors extras)
    )

resolveModuleRowsWithFrontendExtras externalFrontend externalData resolve complete =
  resolveModuleRowsWithFrontendExtrasWithReach externalFrontend externalData resolve (\_ -> complete)

resolveModuleRowsWithFrontendExtrasWithReach externalFrontend externalData resolve complete allocate stable (CrateResolution mode modules localMap exports allEntities) = do
  let customPrelude = hasExternalPrelude localMap exports
      extraLocal = localWrapperEntities modules
      entities =
        if null extraLocal
          then allEntities
          else Set.union compareEntity allEntities (Set.fromList compareEntity extraLocal)
      extWrappers = externalWrapperNames externalFrontend
      extMethods = externalDefaultMethods externalFrontend
  case resolveNamesWithKeyAndExternals stable (allocate modules entities) extWrappers extMethods of
    (bindings, slotByName) -> do
      let symbols = bindingSymbols bindings
      ensure
        (M.size (Dependency.symbolKeyIndex symbols) == V.count (Dependency.symbolNodes symbols))
        "duplicate stable declaration identity"
      ((ctx, ownTables, crateFrontend), viaData) <-
        prepareCrateFrontendWithVia mode externalFrontend externalData slotByName bindings localMap exports modules
      let resolveSource source = do
            prepared <-
              if any (\i -> isJust (Surface.viaType (instanceContext i))) (sourceInstances source)
                then do
                  let name = moduleIdentity source
                      local = M.findWithDefault compareString emptyInterface name localMap
                  env <- if isBuiltinModule name then Right local else scopeWith customPrelude mode exports source local
                  mapLeft (\message -> sourcePath source ++ (": " ++ message)) (prepareViaSource viaData ctx bindings env source)
                else Right source
            resolve ctx ownTables mode bindings localMap exports prepared
      resolved <- mapM resolveSource modules
      let extras = inferenceExtras (contextNewtypes ctx) externalFrontend crateFrontend modules
      ensure (M.size (allClassFunDeps extras) == length (frontendClassFunDeps externalFrontend) + length (frontendClassFunDeps crateFrontend)) "duplicate functional dependency class"
      Right (complete customPrelude mode modules bindings resolved crateFrontend extras)

linkModules :: PreludeMode -> [SourceModule] -> Either String LinkedModule
linkModules mode supplied = mapEither fst (linkModulesUsing Surface.bindResolvedExpr Surface.closeResolvedInstance mode supplied)

linkModulesInScopes = linkModulesUsing Surface.bindIndexedExpr Surface.closeIndexedInstance

linkModulesUsing = linkModulesWithScopeTable resolvedCrateValueScopes

resolveSourceRoot :: PreludeMode -> [SourceModule] -> Either String ResolvedCrate
resolveSourceRoot mode = resolveCrateWithAllocator mode M.empty freshNames

linkModulesForCompilation mode supplied = do
  root <- resolveSourceRoot mode supplied
  linkResolvedForCompilation root

linkResolvedForCompilation =
  linkResolvedWithScopeTable
    (\crate -> resolvedModuleScopesIn crate (resolvedCrateModules crate))
    Surface.bindIndexedExpr
    Surface.closeIndexedInstance

linkModulesWithScopeTable scopeTable bind close mode supplied = do
  root <- resolveSourceRoot mode supplied
  linkResolvedWithScopeTable scopeTable bind close root

linkResolvedWithScopeTable scopeTable bind close crate =
  do
    let resolved = resolvedCrateModules crate
    let instances = resolvedInstanceRows crate
    let scopes = scopeTable crate
    let ds = concatMap (\entry -> renamedDatatypes (resolvedContents entry)) resolved
    let cs = concatMap (\entry -> renamedClasses (resolvedContents entry)) resolved
    let bindings = boundIn crate resolved
    let entryModule = last resolved
        publicNames =
          rootDisplayNames
            (resolvedSource entryModule)
            (resolvedCrateNames crate)
            (resolvedCrateDisplayNames crate)
    entry <- entryExpr crate entryModule
    body <- mapLeft (displayNames publicNames) (bind bindings entry)
    instances' <-
      mapLeft
        (displayNames publicNames)
        ( mapM
            (\(owner, inst) -> mapEither (owner,) (close (Surface.helperScope bindings) inst))
            instances
        )
    simplifiedInstances <-
      mapLeft
        (displayNames publicNames)
        (mapEither (map snd) (Surface.simplifyDerivedInstances cs [] (resolvedCrateReach crate) instances'))
    let program =
          if (null cs && null simplifiedInstances)
            then SProgram ds body
            else SClassProgram ds cs simplifiedInstances body
    Right (LinkedModule program publicNames (Dependency.namedScopes scopes) (resolvedCrateInstanceScopes crate), scopes)

wordChar c = (U.isAlphaNum c || ((c == 95) || (c == 39)))

wordEnd :: String -> Int -> Int
wordEnd text index =
  if ((index < stringLength text) && wordChar (stringCodeAt text index))
    then wordEnd text (index + 1)
    else index

displayFrom :: Map String String -> String -> Int -> String
displayFrom names text index =
  if (index >= stringLength text)
    then ""
    else
      let code = stringCodeAt text index
       in if wordChar code
            then
              let end = wordEnd text index
               in let word = stringSlice text index (end - index)
                   in (M.findWithDefault compareString word word names ++ displayFrom names text end)
            else (stringFromCode code ++ displayFrom names text (index + 1))

displayNames names text = displayFrom names text 0

-- Ordinary Haskell imports and lexical shadowing do not rebind syntax.
validateSharedIdentities :: SourceModule -> Interface -> Interface -> Either String ()
validateSharedIdentities _ _ _ = Right ()

validateSharedModuleCycles :: [SourceModule] -> Either String ()
validateSharedModuleCycles sources =
  let groups =
        Dependency.groupNames
          ( Dependency.moduleGraph
              ( map
                  (\source -> (moduleIdentity source, map importedModule (sourceImports source)))
                  sources
              )
          )
   in mapM_
        ( \group ->
            do
              let members = filter (\source -> elem eqString (moduleIdentity source) group) sources
              let cyclic =
                    ( (length group > 1)
                        || any
                          ( \source ->
                              elem
                                eqString
                                (moduleIdentity source)
                                (map importedModule (sourceImports source))
                          )
                          members
                    )
              when
                (cyclic && any (\source -> Lexer.isSharedSyntax (sourceSyntax source)) members)
                (Left ("shared implementation module cycle: " ++ intercalate ", " group))
        )
        groups
