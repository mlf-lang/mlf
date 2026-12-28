-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Trusted source resolution supplies the file table, direct imports,
-- original groups and authority. No path from a candidate is ever opened.
-- Results describe a single invocation's snapshots, not current paths.
module Bootstrap.ArtifactGraph
  ( Ref (..), Imports (..), File (..), Inputs (..),
    Provider, interface, dependency, edge, checked, readGraph,
    frontendView, logicalDigest )
where

import qualified Bootstrap.ArtifactAdmission as AA
import qualified Bootstrap.ArtifactDeclarations as AD
import qualified Bootstrap.ArtifactFinal as Final
import qualified Bootstrap.ArtifactGroups as AG
import qualified Bootstrap.ArtifactManifest as AM
import qualified Bootstrap.ArtifactOwners as AO
import qualified Bootstrap.ArtifactPair as AP
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactTypes as AT
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.Data as D
import qualified Bootstrap.Host as Host
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as Set
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

-- The package identity includes the selected version. Imports keeps the
-- original spec order and the separately resolved implicit Prelude path.
data Ref = Ref String String
data Imports = Imports [Ref] (Maybe String)
data File = Builtin String | Pair Ref String Imports ([Provider] -> Either String Inputs)

-- Independently selected scopes, sparse external blocks (including empty
-- modules), and exact offered slots all come from the same resolution.
-- No expected path, digest or scope is taken from the file under review.
data Inputs = Inputs [DataDecl] [(String,[String])] (Maybe (String,XType,Bool))
                             Final.Projection [AO.Scope] [AO.Block] [AA.Environment]
                             [(String,(XType,Bool))] [(String,[AO.Key])]

-- Children are in expanded direct order. The legacy builtin supplies
-- only its interface. In particular it does not confer a checked object.
data Provider = Provider [Provider] (Artifact.CrateInterface,String) AM.Dependency
                         (Maybe (AA.Package,AT.Budget)) (Set AO.Symbol)

interface (Provider _ (iface,_) _ _ _) = iface
dependency (Provider _ _ row _ _) = row
checked (Provider _ _ _ result _) = result

identity provider = Artifact.crateId (interface provider)
edge provider@(Provider _ (_,semantic) _ _ _) = (identity provider,semantic)

-- A consumer visits the spec first, then supplements the Prelude. Nested
-- visits follow the already expanded direct edges. Compute that postorder
-- afresh for each consumer, even when its entire closure was seen before.
data Step = Visit Provider | Emit Provider

ordered providers =
  let walk seen rows steps = case steps of
        [] -> reverse rows
        Emit ready : rest -> walk seen (ready : rows) rest
        Visit node@(Provider children _ _ _ _) : rest ->
          let name = identity node
           in if Set.member compareString name seen
                then walk seen rows rest
                else
                  let more = Set.insert compareString name seen
                   in seq more (walk more rows (append (map Visit children) (Emit node : rest)))
   in walk Set.empty [] (map Visit providers)

roots (Imports spec builtin) = case builtin of
  Nothing -> spec
  Just path -> snoc spec (Ref Artifact.builtinCrateIdentity path)

-- Call only after checking every original Ref, including repeats.
expanded (Imports spec builtin) =
  let direct = case builtin of
        Nothing -> spec
        Just path -> Ref Artifact.builtinCrateIdentity path : spec
      add (seen,refs) ref@(Ref _ path) =
        if Set.member compareString path seen
          then (seen,refs)
          else
            let more = Set.insert compareString path seen
             in seq more (more,ref : refs)
   in reverse (snd (foldlStrict add (Set.empty,[]) direct))

reference file = case file of
  Builtin path -> Ref Artifact.builtinCrateIdentity path
  Pair ref _ _ _ -> ref

-- Check the whole resolver table before discovery, including CI/CO role
-- collisions. The caller must supply canonical absolute paths.
catalog files = do
  let target paths path = do
        AP.need (ensure (Host.absolutePath path && Set.notMember compareString path paths) "artifact graph path")
        real <- canonicalPath path
        AP.need (ensure (eqString real path) "artifact graph noncanonical path")
        let more = Set.insert compareString path paths
        seq more (ioReturn more)
      loop table paths pending = case pending of
        [] -> ioReturn table
        file : rest -> do
          let Ref name ci = reference file
          AP.need (ensure (stringLength name > 0 && M.notMember compareString name table) "artifact graph identity")
          next <- target paths ci
          both <- case file of
            Builtin _ -> ioReturn next
            Pair _ co _ _ -> do
              AP.need (ensure (not (eqString name Artifact.builtinCrateIdentity)) "artifact graph builtin")
              target next co
          let more = M.insert compareString name file table
          seq more (loop more both rest)
  loop M.empty Set.empty files

request table (Ref name path) = do
  file <- case M.lookup compareString name table of
    Nothing -> Left ("missing artifact package " ++ name)
    Just value -> Right value
  let Ref _ expected = reference file
  ensure (eqString path expected) ("artifact graph location " ++ name)
  Right file

validateImports table imports =
  foldEither (\() ref -> mapEither (const ()) (request table ref)) () (roots imports)

-- Reach is keyed by unqualified module identity. Check uniqueness even
-- for the last list returned to a consumer which has not been built yet.
moduleNames providers =
  let names = concatMap (compose Artifact.crateModules interface) providers
      unique = Set.fromList compareString names
   in do
     ensure (length names == Set.size unique) "artifact dependency module conflict"
     Right unique

-- A typed pair is completed only after its dependencies. A pending visit
-- cannot close a cycle. Every reference, including a repeated one, must
-- agree with the independent table before it can select a completed row.
data Task = Open Ref | Close File AP.Pending

lookupProvider done (Ref name _) = case M.lookup compareString name done of
  Nothing -> Left ("missing artifact provider " ++ name)
  Just value -> Right value

readGraph :: AT.Budget -> [File] -> Imports -> IO (Either String [Provider])
readGraph budget files imports = AP.attempt (do
  table <- catalog files
  _ <- AP.need (validateImports table imports)
  let start = roots imports
      finish active done name provider rest =
        let next = M.insert compareString name provider done
            left = Set.delete compareString name active
         in seq next (seq left (walk left next rest))
      walk active done tasks = case tasks of
        [] -> do
          refs <- AP.need (traverseEither (lookupProvider done) start)
          let providers = ordered refs
          _ <- AP.need (moduleNames providers)
          ioReturn providers
        Open ref@(Ref name path) : rest -> do
          file <- AP.need (request table ref)
          AP.need (ensure (Set.notMember compareString name active) ("cyclic artifact dependency " ++ name))
          if M.member compareString name done
            then walk active done rest
            else case file of
              Builtin _ -> do
                provider <- readBuiltin path
                finish active done name provider rest
              Pair _ _ children _ -> do
                _ <- AP.need (validateImports table children)
                pending <- AP.discover budget path >>= AP.need
                let AP.Metadata actual _ _ _ _ = AP.pendingMetadata pending
                AP.need (ensure (eqString name actual) ("artifact package identity " ++ name))
                let more = Set.insert compareString name active
                    todo = append (map Open (expanded children)) (Close file pending : rest)
                seq more (walk more done todo)
        Close (Pair (Ref name path) co children resolve) pending : rest -> do
          direct <- AP.need (traverseEither (lookupProvider done) (expanded children))
          local <- AP.need (traverseEither (lookupProvider done) (roots children))
          provider <- admit name path co direct (ordered local) resolve pending
          finish active done name provider rest
        Close (Builtin _) _ : _ -> AP.need (Left "unexpected builtin pair")
  walk Set.empty M.empty (map Open start))

readBuiltin path = do
  bytes <- Storage.readRaw path >>= AP.need
  iface <- Artifact.decodeInterfaceBytes bytes >>= AP.need
  expected <- AP.need (mapEither Artifact.objectInterface Artifact.builtinPrelude)
  AP.need (ensure (eqString (Artifact.crateId iface) Artifact.builtinCrateIdentity &&
                   null (Artifact.crateDependencies iface) && Artifact.sameAdmittedInterface expected iface)
                  "artifact builtin interface")
  pin <- byteArrayDigest bytes
  let expose entity = AO.Exposed (AO.Key Artifact.builtinCrateIdentity entity)
      offered = map expose (concatMap snd (Artifact.crateExports iface))
  support <- AP.need (builtinSupport iface)
  complete [] path pin iface Nothing (append support offered)

-- Keep the ordered dependency identities and semantic fingerprints.
-- Paths and the object's physical fingerprint belong to the snapshot.
logicalDigest :: Artifact.CrateInterface -> IO String
logicalDigest iface =
  let Artifact.CrateInterface pkg deps ms es reaches ds cs ins ls bs entryName _ flags front =
        Artifact.publicDependencyInterface iface
      scrub (p,_,semantic) = (p,"",semantic)
      stripped = Artifact.CrateInterface pkg (map scrub deps) ms es reaches ds cs ins ls bs entryName "" flags front
   in ioBind (byteArrayFromString (Separate.pack (Artifact.interfaceFields stripped))) byteArrayDigest

complete direct path pin iface result offered = do
  logical <- logicalDigest iface
  let row = AM.Dependency (Artifact.crateId iface) logical path pin
  ioReturn (Provider direct (Artifact.dependencyContract iface) row result (Set.fromList AO.compareSymbol offered))

-- Diagnose the referring package and the particular failed edge. Header
-- replay in readPending still compares the complete ordered encoding.
checkRows name expected actual = case (expected,actual) of
  ([],[]) -> Right ()
  (AM.Dependency p logical path pin : more, AM.Dependency q stamp file observed : rest) -> do
    let at message = message ++ (name ++ (" -> " ++ p))
    ensure (eqString p q && eqString path file) (at "artifact provider location ")
    ensure (eqString pin observed) (at "artifact provider pin ")
    ensure (eqString logical stamp) (at "artifact provider contract ")
    checkRows name more rest
  _ -> Left ("artifact provider coverage " ++ name)

admit name path co direct providers resolve pending = do
  let metadata@(AP.Metadata _ saved (AM.Edges fingerprints _ _) _ views) = AP.pendingMetadata pending
      expected = map dependency providers
      required = map edge direct
      definition (AG.Body root ports _ _) = AM.Definition root ports
      contract (Provider _ pair _ _ _) = pair
      table = Artifact.contractMap (map contract direct)
      offered (AM.Surface _ ports _) = map (compose symbolOf fst) ports
  AP.need (checkRows name expected saved)
  AP.need (ensure (eqList (eqPair eqString eqString) required fingerprints) ("artifact direct edges " ++ name))
  names <- AP.need (moduleNames providers)
  let fresh (AM.Surface (AO.Owner _ who) _ _) =
        not (Modules.isBuiltinModule who || Set.member compareString who names)
  AP.need (ensure (all fresh views) "artifact local module conflict")
  Inputs layouts reach entry projection scopes blocks environments offers selections <- AP.need (resolve providers)
  let edges = AM.Edges required reach entry
      shape = AP.Identity name expected scopes blocks (map definition (Final.bodies projection))
  AP.need (checkImports name direct providers reach scopes blocks selections)
  pair <- AA.readPending layouts edges projection shape environments pending co >>= AP.need
  iface <- AP.need (frontendView offers metadata)
  _ <- AP.need (Artifact.validateDependencyContracts table iface)
  _ <- AP.need (Artifact.validateExportBoundaryWith (\p -> mapOptional fst (M.lookup compareString p table)) iface)
  complete direct path (AP.interfacePin pending) iface (Just pair) (concatMap offered views)

symbolOf port = case port of
  AO.Alias _ key -> AO.Exposed key
  AO.Grant support -> AO.Restricted support

-- Sparse imports refer to original owners, even after a re-export.
-- Require both a direct offering and the consumer's independent scope.
-- Reaching a module only authorizes the separate restricted support test.
checkImports name direct providers reach scopes blocks selections = do
  let offered (Provider _ _ _ _ ports) = ports
      visible = Set.unions AO.compareSymbol (map offered direct)
      owners p = map (\who -> (AO.Owner (identity p) who,p)) (Artifact.crateModules (interface p))
      allOwners = M.fromList AO.compareOwner (concatMap owners providers)
      moduleReach = M.fromList compareString reach
      chosen = M.fromList compareString
        (map (\(who,keys) -> (who,Set.fromList AO.compareSymbol (map AO.Exposed keys))) selections)
      checkPort who () (_,port) =
        let symbol = symbolOf port
            AO.Owner pkg source = AO.origin symbol
         in if eqString pkg name && eqString who source then Right () else case symbol of
              AO.Exposed _ -> do
                ensure (eqString pkg name || Set.member AO.compareSymbol symbol visible) "artifact direct visibility"
                ensure (Set.member AO.compareSymbol symbol (M.findWithDefault compareString Set.empty who chosen))
                       "artifact module selection"
              AO.Restricted _ ->
                ensure (elem eqString source (M.findWithDefault compareString [] who moduleReach)) "artifact support visibility"
      checkScope () (AO.Scope (AO.Owner pkg who) imports _) =
        if eqString pkg name then foldEither (checkPort who) () imports
          else ensure (null imports) "artifact provider scope"
      checkBlock () (AO.Block owner members) = case M.lookup AO.compareOwner owner allOwners of
        Nothing -> Left "artifact provider module"
        Just provider -> foldEither (checkMember provider owner) () members
  ensure (length blocks == M.size allOwners) "artifact provider modules"
  foldEither checkBlock () blocks
  foldEither checkScope () scopes

checkMember provider@(Provider _ _ _ _ offered) owner () member = case member of
  AO.Shared symbol expected -> do
    ensure (AO.compareOwner owner (AO.origin symbol) == 0) "artifact provider owner"
    actual <- case checked provider of
      Nothing -> do
        ensure (Set.member AO.compareSymbol symbol offered) "artifact builtin symbol"
        builtinContract (interface provider) symbol
      Just (package,_) -> AO.resolve (AP.inventory (AA.complete package)) owner (AO.Link symbol)
    case (actual,expected) of
      (AO.Nominal,AO.Nominal) -> Right ()
      (AO.Scheme t protected,AO.Scheme u flag) -> do
        ensure (Final.exact t u) "artifact provider type"
        ensure (if protected then flag else not flag) "artifact provider protection"
      _ -> Left "artifact provider kind"
  _ -> Left "artifact provider private member"

label (AO.Key p e) = Artifact.definitionName p e

bound :: AO.Symbol -> Either String String
bound symbol = case symbol of
  AO.Exposed k@(AO.Key _ e) -> case Modules.role e of
    Modules.Method _ -> Right ("select_" ++ label k)
    _ -> Right (label k)
  AO.Restricted support -> case support of
    AO.Dictionary _ n -> Right n
    AO.Superclass k i -> Right ("super_" ++ label k ++ ("_" ++ showInt i))
    _ -> Left "unresolved artifact support"

-- Derive support from the admitted declarations. An ordinary binding
-- with the same text and type is never evidence of a dictionary.
builtinSupport iface = do
  let pkg = Artifact.crateId iface
      dictionary (n,inst) = do
        who <- Artifact.instanceOwner iface n
        ensure (eqString n (Artifact.instanceName pkg who inst)) "artifact builtin instance"
        Right (AO.Restricted (AO.Dictionary (AO.Owner pkg who) n))
      layouts = Set.fromList compareString (map D.datatypeName (Artifact.crateLoweredData iface))
      classes = M.fromList compareString (map (\(SClassDecl n _ supers _) -> (n,supers)) (Artifact.crateClasses iface))
      supports entity =
        let key = AO.Key pkg entity
         in case Modules.role entity of
              Modules.Datatype ->
                if Set.member compareString (label key) layouts then [AO.Restricted (AO.Layout key)] else []
              Modules.Class -> case M.lookup compareString (label key) classes of
                Nothing -> []
                Just supers -> mapIndexed (\i _ -> AO.Restricted (AO.Superclass key i)) supers
              _ -> []
  instances <- traverseEither dictionary (Artifact.crateInstances iface)
  ensure (Set.size (Set.fromList AO.compareSymbol instances) == length instances) "duplicate artifact builtin instance"
  Right (append instances (concatMap supports (concatMap snd (Artifact.crateExports iface))))

builtinContract iface symbol =
  if AO.hasBinding symbol
    then do
      name <- bound symbol
      case (lookup eqString name (Artifact.crateBindings iface),lookup eqString name (Artifact.crateProtection iface)) of
        (Just t,Just flag) -> Right (AO.Scheme t flag)
        _ -> Left "artifact builtin binding"
    else case symbol of
      AO.Exposed key@(AO.Key _ entity) ->
        let constructors d = map (\c -> (D.constructorName c,(d,c))) (D.datatypeConstructors d)
            inventory = M.fromList compareString (concatMap constructors (append (Artifact.crateLoweredData iface) D.builtinDeclarations))
         in Final.signature inventory (label key) entity
      AO.Restricted (AO.Layout _) -> Right AO.Nominal
      _ -> Left "artifact builtin support"


-- Match the independent slot inventory rather than the old public names.
-- Check every flag even if the type or the legacy fingerprint is unchanged.
checkOffers expected actual = do
  let byName = M.fromList compareString expected
      one names (key,(ty,flag)) = case M.lookup compareString key byName of
        Nothing -> Left ("unexpected artifact binding " ++ key)
        Just (t,protected) -> do
          ensure (not (Set.member compareString key names)) "duplicate local artifact binding"
          ensure (Final.exact ty t) ("artifact binding type " ++ key)
          ensure (if flag then protected else not protected) "artifact binding protection"
          let more = Set.insert compareString key names
          seq more (Right more)
  seen <- foldEither one Set.empty actual
  ensure (Set.size seen == length expected) "artifact binding inventory"

-- Both the writer and reader supply their independently resolved slots.
-- This projection checks the frontend view only. Pair admission and
-- dependency checks remain with the caller.
frontendView :: [(String,(XType,Bool))] -> AP.Metadata -> Either String Artifact.CrateInterface
frontendView offers (AP.Metadata package providers (AM.Edges direct imports entry) digest rows) = do
  paths <- AM.providerPaths package providers
  let edge (p,fingerprint) = case M.lookup compareString p paths of
        Nothing -> Left "missing direct artifact dependency"
        Just path -> Right (p,path,fingerprint)
  deps <- traverseEither edge direct
  let blockName (AM.Surface (AO.Owner _ n) _ _) = n
      names = map blockName rows
      expose (port,_) = case port of
        AO.Grant _ -> Nothing
        AO.Alias _ (AO.Key _ entity) -> Just entity
      exports (AM.Surface (AO.Owner _ n) ports _) = (n,mapMaybe expose ports)
      source (AM.Surface _ _ (AD.Declarations ds _ _ _ _)) = ds
      classes (AM.Surface _ _ (AD.Declarations _ cs _ _ _)) = cs
      layouts (AM.Surface _ _ (AD.Declarations _ _ _ ls _)) = ls
      frontend (AM.Surface _ _ (AD.Declarations _ _ _ _ f)) = f
      instances (AM.Surface _ _ (AD.Declarations _ _ is _ _)) = map headOf is
      headOf (AD.InstanceHead key vs ps cls args ms) =
        let method n = (n,SApp (SPrimitive PPanic) (SStringLit "interface method"))
         in (key,SInstanceDecl vs ps cls args (map method ms))
      local (AO.Owner p _) = eqString p package
      collect owner acc (port,contract) = do
        target <- case port of
          AO.Alias alias key@(AO.Key _ e) -> do
            ensure (eqString alias (Modules.spelling e)) "unrepresentable artifact alias"
            Right (AO.Exposed key)
          AO.Grant grant -> Right (AO.Restricted grant)
        if AO.compareOwner owner (AO.origin target) /= 0 || not (AO.hasBinding target)
          then Right acc
          else case contract of
            AO.Nominal -> Left "missing artifact binding type"
            AO.Scheme ty flag -> do
              name <- bound target
              Right ((name,(ty,flag)) : acc)
      bindings (AM.Surface owner ports _) = do
        ensure (local owner) "foreign artifact interface"
        foldEither (collect owner) [] ports
  owned <- traverseEither bindings rows
  let (program,items) = case entry of
        Nothing -> ("",concat owned)
        Just (name,t,flag) -> (name,(name,(t,flag)) : concat owned)
      assembled = Artifact.CrateInterface
        package deps names (map exports rows) imports
        (concatMap source rows) (concatMap classes rows) (concatMap instances rows)
        (concatMap layouts rows) (map (\(n,(t,_)) -> (n,t)) items) program digest
        (map (\(n,(_,flag)) -> (n,flag)) items)
        (Modules.mergeFrontendMetadata (map frontend rows))
  checkOffers offers items
  Artifact.fromBinaryInterfaceFields (Artifact.binaryInterfaceFields assembled)
