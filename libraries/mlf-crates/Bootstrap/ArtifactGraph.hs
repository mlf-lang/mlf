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
    Installed (..), installed, loadInterfaces, Provider, interface, dependency, edge, checked, readGraph,
    Summary, verifyStep, verifyBuiltin, inputIdentity, frontendView, logicalDigest, auxiliary, supportVisible )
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
import qualified Bootstrap.BuiltinPreludeContext as Builtin
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.Data as D
import qualified Bootstrap.Host as Host
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.NameEncoding as Encoding
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as Set
import qualified Bootstrap.X.Check as Check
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
                             [(String,(XType,Bool))] (String -> AO.Key -> Bool)

-- Children are in expanded direct order. The legacy builtin supplies
-- only its interface. In particular it does not confer a checked object.
data Provider = Provider [Provider] (Artifact.CrateInterface,String) AM.Dependency
                         (Maybe (AA.Package,AT.Budget)) Access

-- Retained between verified plan steps. Force the index while the admitted
-- surfaces are in scope. No pending images, bodies or proofs escape here.
data Summary = Summary !String !(Map AO.Symbol AO.Contract)
data Access = Legacy !(Set AO.Symbol) | Admitted !Summary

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
  let names = concatMap Artifact.crateModules providers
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
          _ <- AP.need (moduleNames (map interface providers))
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
          let providers = ordered local
          (iface,summary,pair) <- admit name co (map supply direct) (map supply providers) (\() -> resolve providers) pending
          provider <- complete direct path (AP.interfacePin pending) iface (Just pair) (Admitted summary)
          finish active done name provider rest
        Close (Builtin _) _ : _ -> AP.need (Left "unexpected builtin pair")
  walk Set.empty M.empty (map Open start))

supply (Provider _ pair row _ access) = (pair,row,access)

-- Only the compiler's checked Prelude or independent fresh preparation
-- can supply the reference, including for an explicitly provided file.
verifyBuiltin witness iface = do
  expected <- case witness of
    Just checked -> Right (Builtin.interface checked)
    Nothing -> mapEither Artifact.objectInterface Artifact.builtinPrelude
  ensure (eqString (Artifact.crateId iface) Artifact.builtinCrateIdentity &&
          null (Artifact.crateDependencies iface) && Artifact.sameAdmittedInterface expected iface)
         "artifact builtin interface"

readBuiltin path = do
  bytes <- Storage.readRaw path >>= AP.need
  iface <- Artifact.decodeInterfaceBytes bytes >>= AP.need
  AP.need (verifyBuiltin Nothing iface)
  pin <- byteArrayDigest bytes
  access <- AP.need (legacyAccess (const (Right Artifact.builtinCrateIdentity)) iface)
  complete [] path pin iface Nothing access

-- Legacy imports already passed their own interface and graph checks.
-- Re-exports still name the original package, not the forwarding package.
legacyAccess packageOf iface = do
  let expose e = do
        pkg <- packageOf e
        Right (AO.Exposed (AO.Key pkg e))
  offered <- traverseEither expose (concatMap snd (Artifact.crateExports iface))
  support <- builtinSupport iface
  Right (Legacy (Set.fromList AO.compareSymbol (append support offered)))

-- Keep dependency identities and semantic fingerprints in canonical package order.
-- Paths and the object's physical fingerprint belong to the snapshot.
logicalDigest :: Artifact.CrateInterface -> IO String
logicalDigest iface =
  let Artifact.CrateInterface pkg deps ms es reaches ds cs ins ls bs entryName _ flags front =
        Artifact.publicDependencyInterface iface
      scrub (p,_,semantic) = (p,"",semantic)
      stripped = Artifact.CrateInterface pkg (map scrub deps) ms es reaches ds cs ins ls bs entryName "" flags front
   in ioBind (byteArrayFromString (Separate.pack (Artifact.interfaceFields stripped))) byteArrayDigest

complete direct path pin iface result access = do
  logical <- logicalDigest iface
  let row = AM.Dependency (Artifact.crateId iface) logical path pin
  ioReturn (Provider direct (Artifact.dependencyContract iface) row result access)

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

inputIdentity name dependencies (Inputs _ _ _ projection scopes blocks _ _ _) =
  let definition (AG.Body root ports _ _) = AM.Definition root ports
   in AP.Identity name dependencies scopes blocks (map definition (Final.bodies projection))

-- Dependencies were read from the current files, in this step's own
-- postorder. Use a previous step's summary only for that exact snapshot.
verifyStep limit ci co pin name paths rows inputs = AP.attempt (do
  let owners ((iface,_),_,_) = map (\who -> (who,Artifact.crateId iface)) (Artifact.crateModules iface)
      names = M.fromList compareString (concatMap owners rows)
      packageOf e = case M.lookup compareString (Modules.owner e) names of
        Just pkg -> Right pkg
        Nothing -> if Artifact.isPrimitiveEntity e
          then Right Artifact.builtinCrateIdentity
          else Left "missing artifact export owner"
      supply (pair@(iface,_),row@(AM.Dependency pkg _ _ actual),prior) = do
        ensure (eqString pkg (Artifact.crateId iface)) "artifact provider identity"
        access <- case prior of
          Nothing -> legacyAccess packageOf iface
          Just summary@(Summary expected _) -> do
            ensure (eqString actual expected) "artifact provider snapshot"
            Right (Admitted summary)
        Right (pair,row,access)
      direct providers path =
        let located (_,AM.Dependency _ _ file _,_) = eqString path file
         in case find located providers of
              Just provider -> Right provider
              Nothing -> Left "missing direct artifact metadata"
  providers <- AP.need (traverseEither supply rows)
  selected <- AP.need (traverseEither (direct providers) paths)
  pending <- AP.discover limit ci >>= AP.need
  AP.need (ensure (eqString pin (AP.interfacePin pending)) "artifact interface moved")
  admit name co selected providers (\() -> Right inputs) pending)

checkGraph name direct providers metadata = do
  let AP.Metadata actual saved (AM.Edges fingerprints _ _) _ views = metadata
      expected = map (\(_,row,_) -> row) providers
      required = map (\((iface,stamp),_,_) -> (Artifact.crateId iface,stamp)) direct
  AP.need (ensure (eqString name actual) ("artifact package identity " ++ name))
  AP.need (checkRows name expected saved)
  AP.need (ensure (eqList (eqPair eqString eqString) required fingerprints) ("artifact direct edges " ++ name))
  names <- AP.need (moduleNames (map (\((iface,_),_,_) -> iface) providers))
  let fresh (AM.Surface (AO.Owner _ who) _ _) =
        not (Modules.isBuiltinModule who || Set.member compareString who names)
  AP.need (ensure (all fresh views) "artifact local module conflict")
  ioReturn (expected,required)

finishInterface pin direct (AP.Metadata _ _ _ _ views) iface = do
  let table = Artifact.contractMap (map (\(pair,_,_) -> pair) direct)
      offered (AM.Surface _ ports _) = map (\(port,t) -> (symbolOf port,t)) ports
  _ <- AP.need (Artifact.validateDependencyContracts table iface)
  _ <- AP.need (Artifact.validateExportBoundaryWith (\p -> mapOptional fst (M.lookup compareString p table)) iface)
  let summary = Summary pin (M.fromList AO.compareSymbol (concatMap offered views))
  seq summary (ioReturn summary)

admit name co direct providers resolved pending = do
  let metadata = AP.pendingMetadata pending
  (expected,required) <- checkGraph name direct providers metadata
  inputs@(Inputs layouts reach entry projection scopes blocks environments offers selections) <- AP.need (resolved ())
  let edges = AM.Edges required reach entry
      shape = inputIdentity name expected inputs
  AP.need (checkImports name direct providers reach scopes blocks selections)
  pair <- AA.readPending layouts edges projection shape environments pending co >>= AP.need
  iface <- AP.need (frontendView offers metadata)
  summary <- finishInterface (AP.interfacePin pending) direct metadata iface
  ioReturn (iface,summary,pair)

symbolOf port = case port of
  AO.Alias _ key -> AO.Exposed key
  AO.Grant support -> AO.Restricted support

-- A hidden selector supplies a slot in the defining class environment.
-- A default implementation is for an instance of the selected class.
supportVisible :: (AO.Key -> Bool) -> AO.Support -> Either String ()
supportVisible selected support = case support of
  AO.MethodSelector _ -> Left "artifact hidden selector"
  AO.DefaultMethod (AO.Key p (Modules.Entity who _ (Modules.Method parent))) ->
    ensure (selected (AO.Key p (Modules.Entity who parent Modules.Class))) "artifact default selection"
  _ -> Right ()

-- Sparse imports refer to original owners, even after a re-export.
-- Require both a direct offering and the consumer's independent scope.
-- Reaching a module only authorizes the separate restricted support test.
checkImports name direct providers reach scopes blocks selections = do
  let offered symbol (_,_,access) = case access of
        Legacy ports -> Set.member AO.compareSymbol symbol ports
        Admitted (Summary _ ports) -> M.member AO.compareSymbol symbol ports
      owners ((iface,_),_,access) =
        map (\who -> (AO.Owner (Artifact.crateId iface) who,(iface,access))) (Artifact.crateModules iface)
      allOwners = M.fromList AO.compareOwner (concatMap owners providers)
      moduleReach = M.fromList compareString reach
      checkPort who () (_,port) =
        let symbol = symbolOf port
            AO.Owner pkg source = AO.origin symbol
         in if eqString pkg name && eqString who source then Right () else case symbol of
              AO.Exposed key -> do
                ensure (eqString pkg name || any (offered symbol) direct) "artifact direct visibility"
                ensure (selections who key) "artifact module selection"
              AO.Restricted support -> do
                supportVisible (selections who) support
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

checkMember (iface,access) owner () member = case member of
  AO.Shared symbol expected -> do
    ensure (AO.compareOwner owner (AO.origin symbol) == 0) "artifact provider owner"
    actual <- case access of
      Legacy offered -> do
        ensure (Set.member AO.compareSymbol symbol offered) "artifact builtin symbol"
        builtinContract iface symbol
      Admitted (Summary _ contracts) -> case M.lookup AO.compareSymbol symbol contracts of
        Just t -> Right t
        Nothing -> Left "unavailable artifact symbol"
    sameContract actual expected
  _ -> Left "artifact provider private member"

sameContract actual expected =
  case (actual,expected) of
    (AO.Nominal,AO.Nominal) -> Right ()
    (AO.Scheme t protected,AO.Scheme u flag) -> do
      ensure (Final.exact t u) "artifact provider type"
      ensure (if protected then flag else not flag) "artifact provider protection"
    _ -> Left "artifact provider kind"

label (AO.Key p e) = Artifact.definitionName p e

original pkg =
  let encoded = Separate.compactName pkg
      canonical = Artifact.definitionNameEncoded encoded
   in \prefix name -> do
        let start = prefix ++ encoded ++ "_"
            n = stringLength start
        ensure (Artifact.startsWith start name) "artifact auxiliary package"
        case Encoding.decodeCompactName (stringSlice name n (stringLength name - n)) of
          Nothing -> Left "artifact auxiliary identity"
          Just raw -> do
            e <- Separate.decodeEntity raw
            ensure (eqString name (canonical e)) "artifact auxiliary entity"
            Right e

-- The constructor can be hidden behind an exported record field. The
-- method of an exported class may likewise be absent from the namespace.
-- Recover the original entity, then regenerate both names from it. The
-- wrapper's spelling alone never grants access to a generated definition.
auxiliary :: String -> Modules.FrontendMetadata -> Either String [(String,AO.Symbol)]
auxiliary pkg front = do
  let encoded = Separate.compactName pkg
      canonical = Artifact.definitionNameEncoded encoded
      entity = original pkg
      support e name spelling role = do
        ensure (eqString name (canonical (Modules.Entity (Modules.owner e) spelling Modules.Value)))
               "artifact auxiliary binding"
        Right (name,AO.Restricted (role (AO.Key pkg e)))
      wrapper prefix parent ctor name = do
        e <- entity "Module_c1_" ctor
        case e of
          Modules.Entity who raw (Modules.Constructor ty) -> do
            case parent of
              Nothing -> Right ()
              Just t -> ensure (eqString t (canonical (Modules.Entity who ty Modules.Datatype))) "artifact newtype owner"
            support e name (prefix ++ raw) AO.Wrapper
          _ -> Left "artifact wrapper constructor"
      strict (ctor,bits,name) = do
        ensure (any id bits) "artifact strict mask"
        wrapper "$strict$" Nothing ctor name
      method (cls,m,name) = do
        e <- entity "module_c1_" m
        case e of
          Modules.Entity who raw (Modules.Method parent) -> do
            ensure (eqString cls (canonical (Modules.Entity who parent Modules.Class))) "artifact method owner"
            support e name ("$dm$" ++ parent ++ "$" ++ raw) AO.DefaultMethod
          _ -> Left "artifact default method"
  ns <- traverseEither (\(t,c,w) -> wrapper "$newtype$" (Just t) c w) (Modules.frontendNewtypes front)
  ss <- traverseEither strict (Modules.frontendStrictFields front)
  ds <- traverseEither method (Modules.frontendClassDefaults front)
  Right (append ns (append ss ds))

bound :: Map AO.Symbol String -> AO.Symbol -> Either String String
bound extras symbol = case symbol of
  AO.Exposed k@(AO.Key _ e) -> case Modules.role e of
    Modules.Method _ -> Right ("select_" ++ label k)
    _ -> Right (label k)
  AO.Restricted support -> case support of
    AO.Dictionary _ n -> Right n
    AO.Superclass k i -> Right ("super_" ++ label k ++ ("_" ++ showInt i))
    _ -> case M.lookup AO.compareSymbol symbol extras of
      Just n -> Right n
      Nothing -> Left "unresolved artifact support"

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
  extras <- auxiliary pkg (Artifact.crateFrontend iface)
  Right (concat [instances,map snd extras,concatMap supports (concatMap snd (Artifact.crateExports iface))])

builtinContract iface symbol =
  if AO.hasBinding symbol
    then do
      extras <- case symbol of
        AO.Restricted (AO.Wrapper _) -> index
        AO.Restricted (AO.DefaultMethod _) -> index
        _ -> Right M.empty
      name <- bound extras symbol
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
  where
    index = mapEither supportIndex (auxiliary (Artifact.crateId iface) (Artifact.crateFrontend iface))

supportIndex rows = M.fromList AO.compareSymbol (map (\(n,s) -> (s,n)) rows)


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
frontendView offers = project (checkOffers offers)

project validate (AP.Metadata package providers (AM.Edges direct imports entry) digest rows) = do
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
      aliases (AM.Surface _ ports _) =
        let alias (AO.Alias _ k@(AO.Key _ (Modules.Entity _ _ (Modules.Method _))),_) = Just (AO.Exposed k)
            alias _ = Nothing
         in mapMaybe alias ports
      public = Set.fromList AO.compareSymbol (concatMap aliases rows)
      collect owner declarations extras acc (port,contract) = do
        target <- case port of
          AO.Alias alias key@(AO.Key _ e) -> do
            ensure (eqString alias (Modules.spelling e)) "unrepresentable artifact alias"
            Right (AO.Exposed key)
          AO.Grant grant@(AO.MethodSelector k) -> do
            let symbol = AO.Restricted grant
            ensure (AO.compareOwner owner (AO.origin symbol) == 0 &&
                    Set.notMember AO.compareSymbol (AO.Exposed k) public) "artifact selector role"
            Right symbol
          AO.Grant grant -> Right (AO.Restricted grant)
        if AO.compareOwner owner (AO.origin target) /= 0 || not (AO.hasBinding target)
          then Right acc
          else case contract of
            AO.Nominal -> Left "missing artifact binding type"
            AO.Scheme ty flag -> do
              name <- case target of
                AO.Restricted (AO.MethodSelector k@(AO.Key _ (Modules.Entity who _ (Modules.Method parent)))) -> do
                  let cls = Artifact.definitionName package (Modules.Entity who parent Modules.Class)
                      original = label k
                  ensure (Set.member (comparePair compareString compareString) (cls,original) declarations)
                         "artifact selector declaration"
                  Right ("select_" ++ original)
                _ -> bound extras target
              Right ((name,(ty,flag)) : acc)
      bindings row@(AM.Surface owner ports _) = do
        ensure (local owner) "foreign artifact interface"
        extras <- auxiliary package (frontend row)
        let index = supportIndex extras
            declared c = map (\(m,_) -> (Modules.className c,m)) (Modules.classMethods c)
            methods = Set.fromList (comparePair compareString compareString) (concatMap declared (classes row))
        ensure (all (\(_,s) -> AO.compareOwner owner (AO.origin s) == 0) extras &&
                M.size index == length extras) "artifact auxiliary inventory"
        foldEither (collect owner methods index) [] ports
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
  validate items
  Artifact.fromBinaryInterfaceFields (Artifact.binaryInterfaceFields assembled)

-- The caller selects exact interface images, including the builtin. The
-- resolver lists children before parents. Paths in the encoded header
-- never drive a read. The last field names the implicit Prelude, if any.
data Installed = Installed String String String [String] (Maybe String)

installed raw = do
  fields <- Separate.unpack raw
  case fields of
    [pkg,path,pin,requests,implicit] -> do
      ensure (stringLength pkg > 0 && AM.validDigest pin) "invalid artifact resolver identity"
      paths <- Separate.unpack requests
      let builtin = if eqString implicit "" then Nothing else Just implicit
      Right (Installed pkg path pin paths builtin)
    _ -> Left "invalid artifact resolver row"

-- Each image is a bounded snapshot. Return only the interface, its
-- provider pins and the contracts that a downstream source may request.
-- Nothing here has checked (or even read) a provider's object.
loadInterfaces budget witness inputs = AP.attempt (do
  let resolve seen path = case M.lookup compareString path seen of
        Nothing -> Left ("missing earlier artifact interface " ++ path)
        Just provider -> Right (Ref (identity provider) path)
      walk _ _ acc [] = ioReturn (reverse acc)
      walk seen done acc (Installed name path pin requests implicit : rest) = do
        AP.need (ensure (M.notMember compareString name done) "duplicate installed package")
        AP.need (ensure (Host.absolutePath path && not (Host.hasNul path 0) &&
                         M.notMember compareString path seen) "artifact graph path")
        real <- canonicalPath path
        AP.need (ensure (eqString path real) "artifact graph noncanonical path")
        refs <- AP.need (traverseEither (resolve seen) requests)
        case implicit of
          Nothing -> ioReturn ()
          Just target -> do
            Ref pkg _ <- AP.need (resolve seen target)
            AP.need (ensure (eqString pkg Artifact.builtinCrateIdentity) "artifact implicit builtin")
        let children = Imports refs implicit
        direct <- AP.need (traverseEither (lookupProvider done) (expanded children))
        first <- AP.need (traverseEither (lookupProvider done) (roots children))
        bytes <- Storage.readRaw path >>= AP.need
        digest <- byteArrayDigest bytes
        AP.need (ensure (eqString pin digest) ("installed artifact pin " ++ name))
        (iface,dependencies,summary,access) <- if eqString name Artifact.builtinCrateIdentity
          then do
            AP.need (ensure (null first) "artifact builtin dependencies")
            builtin <- Artifact.decodeInterfaceBytes bytes >>= AP.need
            AP.need (verifyBuiltin (witness ()) builtin)
            available <- AP.need (legacyAccess (const (Right name)) builtin)
            ioReturn (builtin,[],Nothing,available)
          else do
            (metadata,_) <- AP.readMetadata budget bytes >>= AP.need
            let providers = ordered first
                directRows = map supply direct
            (dependencies,_) <- checkGraph name directRows (map supply providers) metadata
            view <- AP.need (interfaceOnly direct providers metadata)
            summary <- finishInterface pin directRows metadata view
            ioReturn (view,dependencies,Just summary,Admitted summary)
        provider <- complete direct path pin iface Nothing access
        let ready = M.insert compareString name provider done
            locations = M.insert compareString path provider seen
            row = (path,bytes,iface,dependencies,summary)
        seq ready (seq locations (walk locations ready (row : acc) rest))
  walk M.empty M.empty [] inputs)

-- A trusted resolver pin identifies the declaration and public surface
-- claimed by this package. It cannot testify to the deleted source or to
-- the implementation. Recheck the declarations and every forwarding edge.
interfaceOnly direct providers metadata@(AP.Metadata pkg _ (AM.Edges _ reach _) _ views) = do
  let local = concatMap own views
      own (AM.Surface owner ports _) =
        mapMaybe (\(port,t) ->
          let s = symbolOf port
           in if AO.compareOwner owner (AO.origin s) == 0 then Just (s,t) else Nothing) ports
      known = M.fromList AO.compareSymbol local
      scopes = map interface providers
      -- Mirror Crate.externalNamespaces. A package-wide union of
      -- exports loses the module through which an alias was selected.
      directNames = Set.fromList compareString (concatMap (compose Artifact.crateModules interface) direct)
      accessible n = Modules.isBuiltinModule n || Set.member compareString n directNames
      exported (n,entities) = (n,Set.fromList Modules.compareEntity entities)
      exports = M.fromList compareString
        (map exported (filter (compose accessible fst) (concatMap Artifact.crateExports scopes)))
      offered entity n = Set.member Modules.compareEntity entity
                          (M.findWithDefault compareString Set.empty n exports)
      byPackage = M.fromList compareString (map (\p -> (identity p,p)) providers)
      localAccess view = (view,Admitted (Summary "" known))
      permission view owner@(AO.Owner _ moduleName) () (port,t) =
        let s = symbolOf port
            origin@(AO.Owner name who) = AO.origin s
            same = AO.compareOwner owner origin == 0
            member = AO.Shared s t
         in if same then Right () else do
           entity <- case port of
             AO.Grant _ -> Left "forwarded artifact support"
             AO.Alias _ (AO.Key _ entity) -> Right entity
           let visible = M.findWithDefault compareString Set.empty moduleName names
           ensure (Set.member compareString who visible) "unreachable artifact alias"
           if eqString name pkg then checkMember (localAccess view) origin () member
             else case M.lookup compareString name byPackage of
               Nothing -> Left "unknown artifact owner"
               Just (Provider _ (iface,_) _ _ access) -> do
                 ensure (any (offered entity) (Set.toList visible)) "artifact alias outside module reach"
                 checkMember (iface,access) origin () member
      names = M.fromList compareString (map (\(who,rs) -> (who,Set.fromList compareString rs))
                (append reach (concatMap Artifact.crateImports scopes)))
      localNames = Set.fromList compareString (map fst reach)
      closed (who,rs) = do
        let current = M.findWithDefault compareString Set.empty who names
            child () n = case M.lookup compareString n names of
              Nothing -> Left "unknown artifact reach"
              Just children -> ensure (Set.isSubsetOf compareString children current) "incomplete artifact reach"
            through n = if accessible n then M.lookup compareString n names else Nothing
            available = Set.unions compareString (localNames : mapMaybe through rs)
        ensure (Set.member compareString who current && eqList eqString rs (Set.toList current))
               "artifact reach order"
        foldEither child () rs
        ensure (Set.isSubsetOf compareString current available) "unreachable artifact dependency"
      constructors d = map (\c -> (D.constructorName c,(d,c))) (D.datatypeConstructors d)
      table view = M.fromList compareString
        (concatMap constructors (append (Artifact.crateLoweredData view) D.builtinDeclarations))
      localRole ctors _ () (AO.Exposed key@(AO.Key _ entity),t) =
        if AO.hasBinding (AO.Exposed key) then Right () else do
          contract <- Final.signature ctors (label key) entity
          sameContract contract t
      localRole _ roles () (symbol,_) =
        ensure (Set.member AO.compareSymbol symbol roles) "unexpected artifact support"
      surface view (AM.Surface owner@(AO.Owner _ who) ports dc) = do
        ensure (not (eqString who "Prelude")) "reserved artifact module"
        AO.validatePorts owner ports
        foldEither (permission view owner) () ports
        declarations view owner dc ports known
      inventory items = do
        ensure (M.size known == length local) "duplicate artifact definition"
        ensure (Set.size (Set.fromList compareString (map fst items)) == length items) "artifact binding inventory"
  iface <- project inventory metadata
  ensure (eqList eqString (map fst reach) (Artifact.crateModules iface)) "artifact reach owners"
  _ <- traverseEither closed reach
  required <- traverseEither (surface iface) views
  let roles = Set.fromList AO.compareSymbol (concat required)
  ensure (all (\s -> M.member AO.compareSymbol s known) (Set.toList roles)) "missing artifact support"
  foldEither (localRole (table iface) roles) () local
  layouts <- Artifact.validateLayouts (snoc scopes iface)
  foldEither (\() (_,ty) -> Check.termType layouts M.empty ty) () (Artifact.crateBindings iface)
  Right iface

-- Reconstruct restricted roles from the defining module's declarations.
-- Hidden selectors are still needed to prevent local class lowering from
-- synthesizing them again. They never introduce a visible spelling.
declarations view owner@(AO.Owner pkg who) (AD.Declarations ds cs heads _ front) ports known = do
  let decode = original pkg
      owned prefix name = do
        e <- decode prefix name
        ensure (eqString who (Modules.owner e)) "artifact declaration owner"
        Right e
      datum d = do
        e <- owned "Module_c1_" (D.datatypeName d)
        ensure (Modules.isRole Modules.Datatype e) "artifact datatype identity"
        let ctor () c = do
              value <- owned "Module_c1_" (D.constructorName c)
              case Modules.role value of
                Modules.Constructor parent -> ensure (eqString parent (Modules.spelling e)) "artifact constructor parent"
                _ -> Left "artifact constructor identity"
        foldEither ctor () (D.datatypeConstructors d)
      declared = Set.fromList compareString (map D.datatypeName ds)
      record () (t,_,_) = ensure (Set.member compareString t declared) "artifact record owner"
      pair = comparePair compareString compareString
      entries (t,_,fs) = map (\f -> (t,f)) fs
      fields = Set.fromList pair (concatMap entries (Modules.frontendRecords front))
      field () (AO.Alias _ (AO.Key p (Modules.Entity origin f (Modules.FieldSelector parent))),_) =
        if eqString pkg p && eqString who origin
          then let name = Artifact.definitionName pkg (Modules.Entity who parent Modules.Datatype)
                in ensure (Set.member pair (name,f) fields) "artifact field declaration"
          else Right ()
      field () _ = Right ()
      method parent name = do
        e <- owned "module_c1_" name
        let k = AO.Key pkg e
        case Modules.role e of
          Modules.Method cls -> ensure (eqString parent cls) "artifact method declaration"
          _ -> Left "artifact method identity"
        Right (if M.member AO.compareSymbol (AO.Exposed k) known
                 then [] else [AO.Restricted (AO.MethodSelector k)])
      cls (SClassDecl name _ supers methods) = do
        e <- owned "Module_c1_" name
        ensure (Modules.isRole Modules.Class e) "artifact class identity"
        let key = AO.Key pkg e
        roles <- traverseEither (compose (method (Modules.spelling e)) fst) methods
        Right (append (mapIndexed (\i _ -> AO.Restricted (AO.Superclass key i)) supers) (concat roles))
      dictionary (AD.InstanceHead n _ _ _ _ _) = do
        actual <- Artifact.instanceOwner view n
        ensure (eqString who actual) "artifact dictionary owner"
        Right (AO.Restricted (AO.Dictionary owner n))
  _ <- traverseEither datum ds
  foldEither record () (Modules.frontendRecords front)
  foldEither field () ports
  selectors <- traverseEither cls cs
  dictionaries <- traverseEither dictionary heads
  extras <- auxiliary pkg front
  Right (concat [dictionaries,concat selectors,map snd extras])
