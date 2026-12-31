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
    Installed (..), installed, loadInterfaces, loadObjects, loadLocatedOriginals, ModuleAdmission, admitModulePrelude, loadModuleRoot, loadModuleObjects, loadOriginals,
    Originals, emptyOriginals, freshOriginals, planReader, PlanReader, loadInputInterfaces, loadPlanOriginals, Provider, interface, dependency, edge, checked, readGraph,
    restorePending, restoreRebound, relayFormals, relayNames, relayProviders, Summary, Fresh, freshStep, loadFreshModuleRoot, loadFreshPlanOriginals, verifyStep, restoreStep, resealStep, resumeStep, verifyBuiltin, inputIdentity, frontendView, logicalDigest, auxiliary, supportVisible, useVisible, methodSymbol, showClassName, authority, selected, widths )
where

import qualified Bootstrap.ArtifactAdmission as AA
import qualified Bootstrap.ArtifactDeclarations as AD
import qualified Bootstrap.ArtifactFinal as Final
import qualified Bootstrap.ArtifactGroups as AG
import qualified Bootstrap.ArtifactIndex as Index
import qualified Bootstrap.ArtifactManifest as AM
import qualified Bootstrap.ArtifactOwners as AO
import qualified Bootstrap.ArtifactPair as AP
import qualified Bootstrap.ArtifactReader as R
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactTypes as AT
import qualified Bootstrap.BuiltinPreludeContext as Builtin
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.Data as D
import qualified Bootstrap.Host as Host
import qualified Bootstrap.IntMap as I
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.NameEncoding as Encoding
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as Set
import qualified Bootstrap.X.Check as Check
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.OpenFragment as Open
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
          (iface,summary,pair) <- admit (Left (direct,providers)) name co (map supply direct) (map supply providers) (\() -> resolve providers) pending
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
stepProviders paths rows = do
  let owners ((iface,_),_,_) = map (\who -> (who,Artifact.crateId iface)) (Artifact.crateModules iface)
      names = M.fromList compareString (concatMap owners rows)
      packageOf e =
        if Artifact.isPrimitiveEntity e
          then Right Artifact.builtinCrateIdentity
          else case M.lookup compareString (Modules.owner e) names of
            Just pkg -> Right pkg
            Nothing -> Left "missing artifact export owner"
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
  ioReturn (selected,providers)

-- In-process only. Constructed at the checked writer, never from a disk
-- header. Keep no source inference table, index, or byte arrays here.
data Fresh = Fresh !AT.Budget !String !String !String ![AM.Dependency]
                   ![(String,[(String,Selection)])] !Int !([(String,Bool)],[Open.Fragment])

freshStep limit ci co pin object name paths rows inputs index bindings fragments count = AP.attempt (do
  (selected,providers) <- stepProviders paths rows
  pending <- AP.discover limit ci >>= AP.need
  let metadata@(AP.Metadata _ _ _ actual views) = AP.pendingMetadata pending
      Inputs _ reach _ _ scopes blocks _ offers selections = inputs
      Index.Source (Index.Index imports _ _ _ groups) _ _ _ = index
  AP.need (ensure (eqString pin (AP.interfacePin pending) && eqString object actual) "artifact pair moved")
  (dependencies,_) <- checkGraph name selected providers metadata
  AP.need (checkImports name selected providers reach scopes blocks selections views)
  AP.checkIndexedImage pending co
  iface <- AP.need (frontendView offers metadata)
  summary <- finishInterface pin selected metadata iface
  AP.need (ensure (count == length bindings && length groups == length fragments) "artifact source extent")
  originals <- AP.need (linkBindings name bindings fragments)
  let saved = Fresh limit name pin object dependencies imports (length groups) originals
  seq saved (ioReturn (iface,summary,saved)))

verifyStep limit ci co pin name paths rows inputs index = AP.attempt (do
  (selected,providers) <- stepProviders paths rows
  pending <- AP.discover limit ci >>= AP.need
  AP.need (ensure (eqString pin (AP.interfacePin pending)) "artifact interface moved")
  admitMetered (Right index) name co selected providers (\() -> Right inputs) pending)

-- An old header is evidence for the saved input key only. A changed
-- location needs this plan's admission of the exact replacement, even
-- for a transitive edge. Recheck the new bytes through restoreStep.
resealStep ::
  AT.Budget -> ByteArray -> String ->
  [((Artifact.CrateInterface,String),AM.Dependency,Maybe Summary)] ->
  ([AM.Dependency] -> IO Bool) -> IO (Either String (Bool,ByteArray))
resealStep limit ci name rows matches = AP.attempt (do
  pin <- byteArrayDigest ci
  pending <- AP.snapshot limit ci pin name >>= AP.need
  let AP.Metadata pkg saved _ _ _ = AP.pendingMetadata pending
      walk changed pins previous current = case (previous,current) of
        ([],[]) -> Right (changed,reverse pins)
        (AM.Dependency a b c old : more,(_,AM.Dependency p stamp path actual,prior) : rest) -> do
          ensure (eqString a p && eqString b stamp && eqString c path) "artifact dependency changed"
          let same = eqString old actual
              admitted = case prior of
                Nothing -> False
                Just (Summary expected _) -> eqString actual expected && not (eqString p Artifact.builtinCrateIdentity)
          ensure (same || admitted) "unverified artifact replacement"
          let next = changed || not same
          seq next (walk next (actual : pins) more rest)
        _ -> Left "artifact dependency coverage"
  AP.need (ensure (eqString pkg name) "artifact generation identity")
  (changed,pins) <- AP.need (walk False [] saved rows)
  valid <- matches saved
  AP.need (ensure valid "artifact generation inputs")
  bytes <- if changed then AP.reseal limit ci pending pins else ioReturn ci
  ioReturn (changed,bytes))

-- A verified generation binds the implementation. Rebuild its public
-- view from the exact interface snapshot and this invocation's admitted
-- closure. No paths or authority are taken from the generation.
restoreStep limit ci co name paths rows = AP.attempt (do
  (header,_,_,_) <- restoreHeader limit ci co name paths rows
  ioReturn header)

-- Source reuse additionally needs every original group, including private
-- ordinals and unused parameters. Neither half may be reopened by path.
resumeStep limit ci co name paths rows = AP.attempt (do
  ((view,_,_),direct,providers,pending) <- restoreHeader limit ci co name paths rows
  object <- AP.snapshotIndexed pending co >>= AP.need
  ((_,bindings),roots) <- originalObject direct providers view (AP.pendingMetadata pending) object
  (flags,fragments) <- AP.need bindings
  ioReturn (object,roots,flags,fragments))

restoreHeader limit ci co name paths rows = do
  (selected,providers) <- stepProviders paths rows
  pin <- byteArrayDigest ci
  object <- byteArrayDigest co
  pending <- AP.snapshot limit ci pin name >>= AP.need
  (header,direct,all) <- checkedHeader name selected providers pin object (AP.pendingMetadata pending)
  ioReturn (header,direct,all,pending)

restorePending pending co name paths rows = do
  (selected,providers) <- stepProviders paths rows
  object <- byteArrayDigest co
  (header,_,_) <- checkedHeader name selected providers (AP.interfacePin pending) object (AP.pendingMetadata pending)
  ioReturn header

restoreRebound bound ci co name paths rows = do
  (selected,providers) <- stepProviders paths rows
  let (pin,metadata) = AP.reboundMetadata bound
  actual <- byteArrayDigest ci
  object <- byteArrayDigest co
  AP.need (ensure (eqString pin actual) "wrong generation interface")
  (header,_,_) <- checkedHeader name selected providers pin object metadata
  ioReturn header

checkedHeader name selected providers pin object metadata = do
  let asProvider (pair,row,access) = Provider [] pair row Nothing access
  (dependencies,_) <- checkGraph name selected providers metadata
  view <- AP.need (interfaceOnly (map asProvider selected) (map asProvider providers) metadata)
  AP.need (ensure (eqString object (Artifact.crateObjectFingerprint view)) "wrong generation object")
  summary <- finishInterface pin selected metadata view
  ioReturn ((view,dependencies,summary),map asProvider selected,map asProvider providers)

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

admit ::
  Either ([Provider],[Provider]) Index.Source ->
  String -> String ->
  [((Artifact.CrateInterface,String),AM.Dependency,Access)] ->
  [((Artifact.CrateInterface,String),AM.Dependency,Access)] ->
  (() -> Either String Inputs) -> AP.Pending ->
  IO (Artifact.CrateInterface,Summary,(AA.Package,AT.Budget))
admit index name co direct providers resolved pending = do
  (result,_) <- admitMetered index name co direct providers resolved pending
  ioReturn result

admitMetered index name co direct providers resolved pending = do
  let metadata@(AP.Metadata _ _ _ _ views) = AP.pendingMetadata pending
  (expected,required) <- checkGraph name direct providers metadata
  inputs@(Inputs layouts reach entry projection scopes blocks environments offers selections) <- AP.need (resolved ())
  let edges = AM.Edges required reach entry
      shape = inputIdentity name expected inputs
  AP.need (checkImports name direct providers reach scopes blocks selections views)
  let expectedIndex = either (const Nothing) Just index
  (checked,object) <- AA.readIndexed expectedIndex layouts edges projection shape environments (Left (pending,co)) >>= AP.need
  iface <- AP.need (frontendView offers metadata)
  summary <- finishInterface (AP.interfacePin pending) direct metadata iface
  -- A generic graph resolver supplies a sparse projection but no original
  -- index. Qualify that same object independently, including unused slots.
  pair <- case index of
    Right _ -> ioReturn checked
    Left (children,all) -> do
      (verified,_) <- admitObject children all iface metadata object
      ioReturn verified
  ioReturn ((iface,summary,pair),AP.relayCosts object (snd pair))

symbolOf port = case port of
  AO.Alias _ key -> AO.Exposed key
  AO.Grant support -> AO.Restricted support

showClass = AO.Key Artifact.builtinCrateIdentity (Modules.Entity "MLF.Primitive" "Show" Modules.Class)
showClassName = label showClass
showsPrecKey = AO.Key Artifact.builtinCrateIdentity Modules.showsPrecEntity

sameKey a b = AO.compareSymbol (AO.Exposed a) (AO.Exposed b) == 0

methodSymbol key = AO.Exposed key

-- Derived instances and compiler-supplied defaults can call the selector
-- through the intrinsic class. This grants no forwarding or source rights.
useVisible :: (AO.Key -> Bool) -> Bool -> AO.Key -> Bool
useVisible selected definesShow key =
  selected key || (sameKey key showsPrecKey && definesShow && selected showClass)

-- The intrinsic edge alone does not establish that the importing module
-- defines a Show instance. Check its own declarations on independent reads.
showOwners views =
  let owner (AM.Surface (AO.Owner _ who) _ (AD.Declarations _ _ heads _ _)) =
        if any (\(AD.InstanceHead _ _ _ cls _ _) -> eqString cls showClassName) heads
          then Just who else Nothing
   in Set.fromList compareString (mapMaybe owner views)

supportVisible :: (AO.Key -> Bool) -> Bool -> AO.Support -> Either String ()
supportVisible selected _ support = case support of
  AO.MethodSelector _ -> Left "artifact hidden selector"
  AO.DefaultMethod (AO.Key p (Modules.Entity who _ (Modules.Method parent))) ->
    ensure (selected (AO.Key p (Modules.Entity who parent Modules.Class))) "artifact default selection"
  _ -> Right ()

-- Sparse imports refer to original owners, even after a re-export.
-- Require both a direct offering and the consumer's independent scope.
-- Reaching a module only authorizes the separate restricted support test.
importPermission name direct reach selections views =
  let offered symbol (_,_,access) = case access of
        Legacy ports -> Set.member AO.compareSymbol symbol ports
        Admitted (Summary _ ports) -> M.member AO.compareSymbol symbol ports
      moduleReach = M.fromList compareString reach
      instances = showOwners views
      allow who symbol =
        let AO.Owner pkg source = AO.origin symbol
         in if eqString pkg name && eqString who source then Right () else case symbol of
              AO.Exposed key -> do
                ensure (eqString pkg name || any (offered symbol) direct) "artifact direct visibility"
                ensure (useVisible (selections who) (Set.member compareString who instances) key) "artifact module selection"
              AO.Restricted support -> do
                supportVisible (selections who) (Set.member compareString who instances) support
                ensure (elem eqString source (M.findWithDefault compareString [] who moduleReach)) "artifact support visibility"
   in allow

checkImports name direct providers reach scopes blocks selections views = do
  let allow = importPermission name direct reach selections views
      checkPort who () (_,port) = allow who (symbolOf port)
      owners ((iface,_),_,access) =
        map (\who -> (AO.Owner (Artifact.crateId iface) who,(iface,access))) (Artifact.crateModules iface)
      allOwners = M.fromList AO.compareOwner (concatMap owners providers)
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
      name <- objectName extras symbol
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
-- The ordinary path reads interfaces only. A reused decoder result also
-- checks the corresponding physical object before returning a view.
loadInterfaces = loadInputInterfaces OrdinaryRead

loadInputInterfaces mode budget witness inputs =
  let retain _ _ row _ = Right row
      entry row@(Installed _ path _ _ _) = (row,path,Nothing,Nothing)
   in loadResolvedUsing mode (\_ _ _ _ _ _ -> Nothing) Nothing M.empty M.empty budget witness retain False (map entry inputs)

-- A separate, explicit object qualification. The resolver supplies all
-- object locations. No implicit read of a sibling of a candidate path.
loadObjects budget witness = loadInstalled budget witness (\provider _ _ -> Right provider) True

-- Evidence of object admission for these inputs and this budget only.
-- The CI pin binds the ordered dependency table and each physical pin.
-- Publication and the lifetime of a check are the caller's responsibility.
data ModuleAdmission = ModuleAdmission !AT.Budget !Installed !String !String !Provider

-- Only immutable interface evidence crosses an action boundary. Drop the
-- checked implementation and retain precisely the direct edges we verified.
moduleAdmission budget request file stamp (Provider children pair row _ access) =
  ModuleAdmission budget request file stamp (Provider children pair row Nothing access)

sameAdmission budget (Installed name path pin paths implicit) file object prior =
  case prior of
    Nothing -> False
    Just (ModuleAdmission start (Installed pkg ci actual direct builtin) co stamp _,expected) ->
      AT.sameBudget budget start && eqString name pkg && eqString path ci &&
      eqString pin actual && eqList eqString paths direct && eqMaybe eqString implicit builtin &&
      eqString file co && eqString stamp expected && eqString object expected

-- Only the final root returns report data and an admission. Check private
-- bindings for every expanded object, including intermediate providers.
loadModuleObjects budget witness inputs =
  loadModuleRows budget witness M.empty M.empty inputs

-- The installed builder opens the implicit provider once per invocation.
-- An admission authorizes this exact snapshot, never a subsequent file read.
admitModulePrelude budget witness request@(Installed name path _ _ _) body = AP.attempt (do
  AP.need (ensure (eqString name Artifact.builtinCrateIdentity) "expected the module builtin")
  providers <- loadObjects budget witness [(request,Nothing)] >>= AP.need
  provider <- case providers of
    [single] -> ioReturn single
    _ -> AP.need (Left "expected one module builtin")
  let file = Artifact.objectPath path
  actual <- canonicalPath file
  AP.need (ensure (eqString file actual) "artifact graph noncanonical path")
  _ <- Artifact.readPinnedObjectWithInterfaces [] file body (interface provider) >>= AP.need
  ioReturn (moduleAdmission budget request file body provider))

-- Rebuild the two resolver indexes from this invocation's qualified
-- snapshots. Match every ordered request and physical dependency before
-- carrying a surface forward. Only a checked producer for this exact
-- root can substitute its originals for another disk admission.
loadModuleRoot = loadFreshModuleRoot Nothing

loadFreshModuleRoot fresh budget witness prior request file = AP.attempt (do
  let pair (Installed _ path _ _ _) object =
        let n = stringLength path
         in n > 6 && eqString (stringSlice path (n - 6) 6) ".mlfci" && eqString object (Artifact.objectPath path)
      add (seen,done,rows) (item@(Installed name path _ _ _),co,stamp,
                             proof@(ModuleAdmission _ _ _ _ provider@(Provider children _ _ _ _))) = do
        ensure (M.notMember compareString name done && M.notMember compareString path seen &&
                pair item co && sameAdmission budget item co stamp (Just (proof,stamp))) "different checked module provider"
        let current child = case M.lookup compareString (identity child) done of
              Nothing -> Left "missing checked module dependency"
              Just found -> Right (dependency found)
        selected <- traverseEither current children
        checkRows name (map dependency children) selected
        let locations = M.insert compareString path provider seen
            ready = M.insert compareString name provider done
        seq locations (seq ready (Right (locations,ready,(provider,Nothing) : rows)))
  AP.need (ensure (pair request file) "unexpected checked module object location")
  (seen,done,rows) <- AP.need (foldEither add (M.empty,M.empty,[]) prior)
  let accept _ _ _ _ imports total _ _ provider =
        let proof = moduleAdmission budget request file (Artifact.crateObjectFingerprint (interface provider)) provider
         in Right (provider,Just (imports,total,proof))
  root <- moduleRows (mapOptional (\item -> (item,accept)) fresh) budget witness seen done [(request,Just file,Nothing)] >>= AP.need
  ioReturn (append (reverse rows) root))

loadModuleRows = moduleRows Nothing

moduleRows shortcut budget witness seen done inputs =
  let retain root provider _ original = case original of
        Nothing -> Right (provider,Nothing)
        Just (result,object) -> do
          _ <- result
          case root of
            Nothing -> Right (provider,Nothing)
            Just (request,path) -> case AP.indexParts object of
              (Index.Index imports _ _ _ groups,_) ->
                let total = length groups
                    admission = moduleAdmission budget request path (Artifact.crateObjectFingerprint (interface provider)) provider
                 in seq total (seq admission (Right (provider,Just (imports,total,admission))))
      here (item@(Installed _ path _ _ _),file,prior) = (item,path,file,prior)
   in loadResolvedUsing OrdinaryRead (\_ _ _ _ _ _ -> Nothing) shortcut seen done budget witness retain True (map here inputs)

-- Preserve the full body inventory only for a native consumer. Do not
-- expose private names to downstream source or admit them as offers.
loadOriginals budget witness inputs =
  let same (row@(Installed _ path _ _ _),body) = (row,path,body)
   in loadLocatedOriginals budget witness (map same inputs)

-- The caller separately pins a release's logical addresses and resolves
-- them to local staging files. Only the physical table drives file reads.
-- Retain no reusable module proof for these alternate locations.
loadLocatedOriginals budget witness inputs =
  let retain _ _ (path,bytes,iface,_,_) originals = case originals of
        Nothing -> Right (path,bytes,iface,Nothing)
        Just (result,_) -> do
          ready <- result
          Right (path,bytes,iface,Just ready)
   in loadResolvedAt M.empty M.empty budget witness retain True (map (\(row,file,body) -> (row,file,body,Nothing)) inputs)

-- Retain unprojected, fully admitted bodies only within one link plan.
-- The original resolver rows bind direct order, implicit roles and both
-- physical pins. Keep the ordered closure chosen by checkGraph as well.
data Original = Original !AT.Budget ![(Installed,Maybe String,String)] !([(String,Bool)],[Open.Fragment])
-- A CI here is only a decoder result from the final physical file.
-- No provider decision, import closure or implementation is cached here.
data Decoded = Decoded !AT.Budget !Installed !ByteArray !AP.Pending
data PlanReader = OrdinaryRead | ReuseRead !(Map String Decoded)
data Originals = Originals !(Map String Original) !PlanReader
data Addition = KeepOriginal String Original | KeepLibrary String Original Decoded

planReader (Originals _ mode) = mode

-- Disk admissions and compiler-produced rows use distinct tables, even
-- when one installed target mixes both kinds of input.
freshOriginals :: Originals
freshOriginals = Originals M.empty (ReuseRead M.empty)

-- Restore only the exact prior allowance and decoder result. Recompute
-- graph checks, surface, access, and all object decisions in the caller.
readCurrent mode budget (Installed name path pin deps implicit) physical = do
  let prior = case mode of
        ReuseRead table -> if eqString path physical then M.lookup compareString path table else Nothing
        _ -> Nothing
      ordinary = do
        bytes <- Storage.readRaw physical >>= AP.need
        ioReturn (bytes,Nothing)
  case prior of
    Nothing -> ordinary
    Just (Decoded initial (Installed pkg file expected refs role) bytes pending) ->
      if AT.sameBudget initial budget && eqString name pkg && eqString path file &&
         eqString pin expected && eqString pin (AP.interfacePin pending) &&
         eqList eqString deps refs && eqMaybe eqString implicit role &&
         not (eqString name Artifact.builtinCrateIdentity)
        then do
          size <- lengthByteArray bytes
          R.confirmPin Storage.maxBytes physical size pin ("installed artifact pin " ++ name)
          ioReturn (bytes,Just pending)
        else ordinary

emptyOriginals :: Originals
emptyOriginals = Originals M.empty OrdinaryRead

sameInput (Installed p path pin refs implicit,file,digest)
          (Installed q ci actual paths builtin,co,stamp) =
  eqString p q && eqString path ci && eqString pin actual &&
  eqList eqString refs paths && eqMaybe eqString implicit builtin &&
  eqMaybe eqString file co && eqString digest stamp

loadPlanOriginals ::
  Originals -> AT.Budget -> (() -> Maybe Builtin.PreparedPrelude) ->
  [(Installed,Maybe String,String)] ->
  IO (Either String ([(String,ByteArray,Artifact.CrateInterface,Maybe ([(String,Bool)],[Open.Fragment]))],Originals))
loadPlanOriginals = loadFreshPlanOriginals Nothing

loadFreshPlanOriginals fresh (Originals previous mode) budget witness inputs = AP.attempt (do
  let entry row@(Installed _ path _ _ _,_,_) = (path,row)
      index = M.fromList compareString (map entry inputs)
      input :: String -> Either String (Installed,Maybe String,String)
      input path = case M.lookup compareString path index of
        Nothing -> Left "missing installed plan input"
        Just item -> Right item
      key path dependencies =
        traverseEither input (path : map (\(AM.Dependency _ _ ci _) -> ci) dependencies)
      resume path dependencies file pin bytes view = case M.lookup compareString path previous of
        Nothing -> Nothing
        Just saved@(Original initial expected bodies) -> case key path dependencies of
          Right current@((_,Just co,stamp) : _) ->
            if AT.sameBudget initial budget && eqString co file && eqString stamp pin && eqList sameInput expected current
              then Just ((path,bytes,view,Just bodies),Just (KeepOriginal path saved))
              else Nothing
          _ -> Nothing
      retain _ _ (path,bytes,iface,dependencies,_) original = case original of
        Nothing -> Right ((path,bytes,iface,Nothing),Nothing)
        Just (result,_) -> do
          bodies <- result
          refs <- key path dependencies
          let remember = case mode of
                ReuseRead _ -> Nothing
                OrdinaryRead -> Just (KeepOriginal path (Original budget refs bodies))
          Right ((path,bytes,iface,Just bodies),remember)
      stage (item@(Installed _ path _ _ _),file,_) = (item,path,file,Nothing)
      add state@(Originals table reader) (_,proof) = case proof of
        Nothing -> state
        Just (KeepOriginal path value) -> Originals (M.insert compareString path value table) reader
        Just (KeepLibrary path body decoded) -> case reader of
          ReuseRead known ->
            let bodies = M.insert compareString path body table
                interfaces = M.insert compareString path decoded known
             in seq bodies (seq interfaces (Originals bodies (ReuseRead interfaces)))
          _ -> state
      -- The final reader supplies the physical interface and inventory.
      -- A program can consume the table but cannot seed a library row.
      accept library path bytes view dependencies _ _ bodies decoded _ = do
        update <- case (library,mode) of
          (True,ReuseRead _) -> do
            refs <- key path dependencies
            let proof = Original budget refs bodies
            seq proof (Right (Just (KeepLibrary path proof decoded)))
          _ -> Right Nothing
        Right ((path,bytes,view,Just bodies),update)
      shortcut = mapOptional (\(library,item) -> (item,accept library)) fresh
  rows <- loadResolvedUsing mode resume shortcut M.empty M.empty budget witness retain True (map stage inputs) >>= AP.need
  let next = foldlStrict add (Originals previous mode) rows
  seq next (ioReturn (map fst rows,next)))

loadInstalled budget witness retain objects inputs =
  loadResolved budget witness (\_ -> retain) objects (map (\(row,file) -> (row,file,Nothing)) inputs)

loadResolved = loadResolvedFrom M.empty M.empty

loadResolvedFrom initialSeen initialDone budget witness retain objects inputs =
  let same (row@(Installed _ path _ _ _),file,prior) = (row,path,file,prior)
   in loadResolvedAt initialSeen initialDone budget witness retain objects (map same inputs)

loadResolvedAt seen done =
  loadResolvedUsing OrdinaryRead (\_ _ _ _ _ _ -> Nothing) Nothing seen done

loadResolvedUsing ::
  forall a.
  PlanReader ->
  (String -> [AM.Dependency] -> String -> String -> ByteArray -> Artifact.CrateInterface -> Maybe a) ->
  Maybe (Fresh,String -> ByteArray -> Artifact.CrateInterface -> [AM.Dependency] ->
         [(String,[(String,Selection)])] -> Int -> ([(String,Bool)],[Open.Fragment]) -> Decoded ->
         Provider -> Either String a) ->
  Map String Provider -> Map String Provider -> AT.Budget -> (() -> Maybe Builtin.PreparedPrelude) ->
  (Maybe (Installed,String) -> Provider ->
   (String,ByteArray,Artifact.CrateInterface,[AM.Dependency],Maybe Summary) ->
   Maybe (Either String ([(String,Bool)],[Open.Fragment]),AP.Indexed) -> Either String a) ->
  Bool -> [(Installed,String,Maybe String,Maybe (ModuleAdmission,String))] ->
  IO (Either String [a])
loadResolvedUsing mode resume shortcut initialSeen initialDone budget witness retain objects inputs = AP.attempt (do
  let resolve seen path = case M.lookup compareString path seen of
        Nothing -> Left ("missing earlier artifact interface " ++ path)
        Just provider -> Right (Ref (identity provider) path)
      walk _ _ acc [] = ioReturn (reverse acc)
      walk seen done acc ((request@(Installed name path pin requests implicit),physical,co,prior) : rest) = do
        AP.need (ensure (M.notMember compareString name done) "duplicate installed package")
        AP.need (ensure (Host.absolutePath path && not (Host.hasNul path 0) &&
                         M.notMember compareString path seen) "artifact graph path")
        real <- canonicalPath physical
        AP.need (ensure (eqString physical real) "artifact graph noncanonical path")
        refs <- AP.need (traverseEither (resolve seen) requests)
        case implicit of
          Nothing -> ioReturn ()
          Just target -> do
            Ref pkg _ <- AP.need (resolve seen target)
            AP.need (ensure (eqString pkg Artifact.builtinCrateIdentity) "artifact implicit builtin")
        let children = Imports refs implicit
        direct <- AP.need (traverseEither (lookupProvider done) (expanded children))
        first <- AP.need (traverseEither (lookupProvider done) (roots children))
        (bytes,candidate) <- readCurrent mode budget request physical
        (iface,dependencies,summary,access,result,reused) <- if eqString name Artifact.builtinCrateIdentity
          then do
            digest <- byteArrayDigest bytes
            AP.need (ensure (eqString pin digest) ("installed artifact pin " ++ name))
            AP.need (ensure (null first && isNothing co) "artifact builtin dependencies")
            builtin <- Artifact.decodeInterfaceBytes bytes >>= AP.need
            AP.need (verifyBuiltin (witness ()) builtin)
            available <- AP.need (legacyAccess (const (Right name)) builtin)
            ioReturn (builtin,[],Nothing,available,Nothing,Nothing)
          else do
            pending <- case candidate of
              Nothing -> AP.snapshot budget bytes pin name >>= AP.need
              Just decoded -> ioReturn decoded
            let metadata@(AP.Metadata _ _ _ objectPin _) = AP.pendingMetadata pending
                providers = ordered first
                directRows = map supply direct
            (dependencies,_) <- checkGraph name directRows (map supply providers) metadata
            view <- AP.need (interfaceOnly direct providers metadata)
            summary <- finishInterface pin directRows metadata view
            (result,reused) <- case co of
              Nothing -> do
                AP.need (ensure (not objects) "missing installed object")
                case candidate of
                  Nothing -> ioReturn ()
                  Just _ -> do
                    let body = Artifact.objectPath path
                    actual <- canonicalPath body
                    AP.need (ensure (eqString actual body) "artifact graph noncanonical path")
                    AP.checkIndexedImage pending body
                ioReturn (Nothing,Nothing)
              Just file ->
                case (rest,shortcut) of
                  ([],Just (Fresh initial pkg stamp body deps imports total originals,accept)) -> do
                    AP.need (ensure (AT.sameBudget initial budget && eqString name pkg &&
                             eqString pin stamp && eqString body objectPin) "different fresh artifact")
                    AP.need (checkRows name deps dependencies)
                    AP.checkIndexedImage pending file
                    ioReturn (Nothing,Just (accept path bytes view dependencies imports total originals (Decoded budget request bytes pending)))
                  _ ->
                    let cached = if null rest then Nothing else resume path dependencies file objectPin bytes view
                     in if isJust cached || (not (null rest) && sameAdmission budget request file objectPin prior)
                          then do
                            AP.checkIndexedImage pending file
                            ioReturn (Nothing,mapOptional (\entry -> const (Right entry)) cached)
                          else do
                            object <- AP.openIndexed pending file >>= AP.need
                            (verified,originals) <- admitObject direct providers view metadata object
                            ioReturn (Just (verified,(originals,object)),Nothing)
            ioReturn (view,dependencies,Just summary,Admitted summary,result,reused)
        provider <- complete direct path pin iface (mapOptional fst result) access
        let ready = M.insert compareString name provider done
            locations = M.insert compareString path provider seen
            root = if null rest then mapOptional (\file -> (request,file)) co else Nothing
        row <- case reused of
          Nothing -> AP.need (retain root provider (path,bytes,iface,dependencies,summary) (mapOptional snd result))
          Just value -> AP.need (value provider)
        seq ready (seq locations (walk locations ready (row : acc) rest))
      paths seen files = case files of
        [] -> ioReturn ()
        file : rest -> do
          AP.need (ensure (Host.absolutePath file && not (Host.hasNul file 0) &&
                           Set.notMember compareString file seen) "artifact object location")
          real <- canonicalPath file
          AP.need (ensure (eqString file real) "artifact graph noncanonical path")
          let more = Set.insert compareString file seen
          seq more (paths more rest)
  if objects then paths Set.empty (concatMap (\(_,physical,file,_) -> physical : maybe [] (\f -> [f]) file) inputs)
    else ioReturn ()
  walk initialSeen initialDone [] inputs)

-- A trusted resolver pin identifies the declaration and public surface
-- claimed by this package. It cannot testify to the deleted source or to
-- the implementation. Recheck the declarations and every forwarding edge.
interfaceOnly direct providers metadata@(AP.Metadata pkg _ (AM.Edges _ reach entry) _ views) = do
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
      surface view (AM.Surface owner@(AO.Owner ownerPkg who) ports dc) = do
        let empty = case dc of
              AD.Declarations [] [] [] [] front -> Modules.isEmptyFrontendMetadata front
              _ -> False
            forwarded (port, _) = AO.compareOwner owner (AO.origin (symbolOf port)) /= 0
        ensure
          ( not (eqString who "Prelude")
              || (Artifact.isAuthorizedBaseLibraryIdentity ownerPkg && isNothing entry && empty && all forwarded ports)
          )
          "reserved artifact module"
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
        ensure (eqString who (Modules.supplyingModule e)) "artifact declaration owner"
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

-- Reuse the resolver's selection semantics on admitted interfaces. A
-- qualified alias changes lookup syntax, not the original owner or role.
widths namespaces = M.map (compose Set.size Modules.visible) namespaces

selected namespaces imports = mapEither visibility (selectedSites namespaces imports)

visibility sites = M.map (\rows -> Set.unions Modules.compareEntity (map snd rows)) sites

selectedSites namespaces imports = do
  let available = M.map (\env -> (env,Modules.visible env)) namespaces
      -- One visible set per site. Fold even a long member list in
      -- source order without building a suspended chain of unions.
      pick who env hiding =
        let add seen e = do
              one <- if Modules.isBuiltinModule who
                then Right (Modules.partialSelectItem hiding env e)
                else Modules.selectItem hiding env e
              let next = Set.union Modules.compareEntity seen (Modules.visible one)
              seq next (Right next)
            step seen e = case e of
              ExportType n (Members names@(_ : _)) ->
                foldEither (\acc child -> add acc (ExportType n (Members [child]))) seen names
              _ -> add seen e
         in foldEither step Set.empty
      from who (name,selection) =
        case M.lookup compareString name available of
          Nothing -> Left ("unknown imported module " ++ name)
          Just (env,whole) -> case selection of
            Everything -> Right whole
            Only items -> pick who env False items
            Hiding items -> mapEither (Set.difference Modules.compareEntity whole) (pick who env True items)
      choose (who,rows) = do
        sets <- traverseEither (from who) rows
        Right (who,zip (map fst rows) sets)
  rows <- traverseEither choose imports
  Right (M.fromList compareString rows)

-- Materialize constructor, primitive and record permissions only from
-- the selected entities and declarations. Merely seeing a type in an
-- original checking context does not grant the right to use its layout.
authority fronts resolvedName visible =
  let ctorNames ds = concatMap (\d -> map D.constructorName (D.datatypeConstructors d)) ds
      constructor e = case Modules.role e of
        Modules.Constructor _ -> Just (resolvedName e)
        _ -> Nothing
      primitive e = case Modules.role e of
        Modules.Primitive p -> Just p
        _ -> Nothing
      newtypes = Set.fromList compareString (map (\(_,c,_) -> c) (concatMap Modules.frontendNewtypes fronts))
      stricts = Set.fromList compareString (map (\(c,_,_) -> c) (concatMap Modules.frontendStrictFields fronts))
      records = M.fromListWith compareString append
        (map (\(t,c,fs) -> (t,[(c,fs)])) (concatMap Modules.frontendRecords fronts))
      field e = case e of
        Modules.Entity who f (Modules.FieldSelector parent) ->
          Just ((resolvedName (Modules.Entity who parent Modules.Datatype),parent),[f])
        _ -> Nothing
      updates ((t,parent),fs) =
        let selected = Set.fromList compareString fs
            one (c,names) =
              let slots = map (\n -> (n,Set.member compareString n selected)) names
                  kind = if Set.member compareString c newtypes then AA.Newtype
                           else if Set.member compareString c stricts then AA.Strict else AA.Plain
               in if any snd slots then Just (AA.Update c parent kind slots) else Nothing
         in mapMaybe one (M.findWithDefault compareString [] t records)
      access block@(AO.Block (AO.Owner _ who) _) dc@(AD.Declarations _ _ _ layouts _) instanceConstructors =
        let seen = Set.toList (M.findWithDefault compareString Set.empty who visible)
            recognized = mapMaybe constructor seen
            builtins = ctorNames D.builtinDeclarations
            constructors = concat [builtins,ctorNames layouts,recognized,instanceConstructors]
            operations = mapMaybe primitive seen
            fields = M.fromListWith (comparePair compareString compareString) append (mapMaybe field seen)
         in AA.Environment block dc [] constructors operations (concatMap updates (M.toList fields))
   in access

-- A forwarding cycle is not a source of values. Propagate each
-- original entity only along import sites which actually selected it,
-- starting at its defining module or a direct, already admitted supplier.
groundExports sites exports = do
  let cmp = comparePair compareString Modules.compareEntity
      claims = concatMap (\(who,es) -> map (\e -> (who,e)) es) exports
      paths (seeds,edges) claim@(who,e) =
        let selected (supplier,visible) = if Set.member Modules.compareEntity e visible
              then Just supplier else Nothing
            sources = mapMaybe selected (M.findWithDefault compareString [] who sites)
            link table source = M.insertWith cmp append (source,e) [claim] table
         in if eqString who (Modules.supplyingModule e) || any (\n -> M.notMember compareString n sites) sources
              then (claim : seeds,edges)
              else let more = foldlStrict link edges sources
                    in seq more (seeds,more)
      (seeds,edges) = foldlStrict paths ([],M.empty) claims
      walk seen [] = seen
      walk seen (claim : more) =
        if Set.member cmp claim seen then walk seen more else
          let next = Set.insert cmp claim seen
              later = M.findWithDefault cmp [] claim edges
           in seq next (walk next (append later more))
      live = walk Set.empty seeds
  ensure (all (\claim -> Set.member cmp claim live) claims) "unresolved artifact forwarding"

-- Rebuild visibility and module reach from the import sites, not the
-- traffic in the object. Transitive providers supply definitions but
-- only direct modules (or the builtin) can be selected by a source.
objectNamespaces direct providers view =
  let accessible = Set.fromList compareString (concatMap Artifact.crateModules (view : direct))
      available (name,_) = Modules.isBuiltinModule name || Set.member compareString name accessible
      rows = filter available (concatMap Artifact.crateExports (view : providers))
   in M.fromList compareString (map (\(n,es) -> (n,Modules.interface es)) rows)

objectScopes namespaces providers view imports = do
  let pkg = Artifact.crateId view
      all = view : providers
      owners = M.fromList compareString (concatMap (\iface -> map (\n -> (n,Artifact.crateId iface))
                    (Artifact.crateModules iface)) all)
      origin e = Artifact.entityPackage pkg owners e
      names = map fst imports
      expected = Artifact.crateImports view
      edge (who,rows) = (who,Set.fromList compareString (map fst rows))
      directEdges = M.fromList compareString (map edge imports)
      outside = M.fromList compareString (map (\(who,rs) -> (who,Set.fromList compareString rs))
                  (concatMap Artifact.crateImports providers))
      closure = Modules.moduleReach (M.union compareString directEdges outside)
      check (who,targets) =
        ensure (eqList eqString targets (Set.toList (M.findWithDefault compareString Set.empty who closure)))
          "artifact import closure"
  ensure (M.size directEdges == length names &&
          eqList eqString (M.keys directEdges) (sortBy compareString (Artifact.crateModules view)))
    "artifact import sites"
  sites <- selectedSites namespaces imports
  groundExports sites (Artifact.crateExports view)
  let visible = visibility sites
  _ <- traverseEither check expected
  let allowed who (AO.Key p e) = eqString (origin e) p &&
        Set.member Modules.compareEntity e (M.findWithDefault compareString Set.empty who visible)
      fronts = map Artifact.crateFrontend all
      resolved e = Artifact.definitionName (origin e) e
  Right (allowed,authority fronts resolved visible)

-- Only the legacy builtin has declarations whose original star binders
-- can be represented using either layout constructor. Resolve everything
-- else from the exact lowered declaration, in the saved order.
objectLayouts view providers views keys = do
  let supplied iface =
        let dicts = Set.fromList compareString (map (\c -> "Dict_" ++ Modules.className c) (Artifact.crateClasses iface))
            builtin = eqString (Artifact.crateId iface) Artifact.builtinCrateIdentity
            row d =
              let n = D.datatypeName d
               in (n,(builtin && Set.member compareString n dicts,d))
         in map row (Artifact.crateLoweredData iface)
      rows = concatMap supplied (view : providers)
      available = M.fromList compareString rows
      use (n,kinded) = case M.lookup compareString n available of
        Just (legacy,d@(DataDecl _ vs cs)) ->
          if kinded && legacy then Right (DataDeclK n (map (\v -> (v,Star)) vs) cs)
          else if not kinded then Right d else Left "artifact layout kind"
        Just (_,d@(DataDeclK _ _ _)) -> if kinded then Right d else Left "artifact layout kind"
        Nothing -> Left "unknown artifact layout"
      present = M.fromList compareString (mapIndexed (\i (n,_) -> (n,i)) keys)
      position last d = case M.lookup compareString (D.datatypeName d) present of
        Nothing -> Left "missing artifact layout"
        Just i -> if i > last then Right i else Left "artifact layout order"
      ordered (AM.Surface _ _ (AD.Declarations _ _ _ ds _)) = foldEither position (-1) ds
  ensure (M.size available == length rows && M.size present == length keys) "duplicate artifact layout"
  _ <- traverseEither ordered views
  traverseEither use keys

-- Associate each physical module with the same CI declarations. The
-- local value members precede non-binding entries in definition order.
-- Check the entry against its separate CI contract, never against a
-- guessed or externally visible name in another module.
objectDefinitions pkg entry names (AM.Part (AO.Block who@(AO.Owner owner moduleName) members) dc rows) = do
  let emptyPrelude = case dc of
        AD.Declarations [] [] [] [] front -> Modules.isEmptyFrontendMetadata front
        _ -> False
      value member = case member of
        AO.Shared sym _ -> AO.hasBinding sym
        _ -> True
      declarations = filter value members
      add (member,(i,AG.Body _ _ term _)) = do
        (root,name,t) <- case member of
          AO.Shared s (AO.Scheme t _) -> do
            name <- objectName names s
            Right (AG.Bound (AO.Link s),name,t)
          AO.Shared _ _ -> Left "artifact object scheme"
          AO.Private slot n t _ -> Right (AG.Bound (AO.Local who slot),n,t)
          AO.Entry t flag -> case entry of
            Just (n,ty,b) -> do
              let key = Artifact.definitionName pkg (Modules.Entity moduleName "<crate-entry>" Modules.Value)
              ensure (eqString n key && Final.exact t ty && flag == b) "artifact object entry"
              Right (AG.Program who,n,t)
            Nothing -> Left "unexpected artifact object entry"
        Right (i,(root,name,t,term))
      increasing items = case items of
        (i,_) : more@((j,_) : _) -> i < j && increasing more
        _ -> True
  ensure
    ( not (eqString moduleName "Prelude")
        || (Artifact.isAuthorizedBaseLibraryIdentity pkg && isNothing entry && null members && null rows && emptyPrelude)
    )
    "reserved artifact module"
  ensure (eqString owner pkg && length declarations == length rows && increasing rows)
    "artifact module definition order"
  traverseEither add (zip declarations rows)

objectName names symbol = case symbol of
  AO.Restricted (AO.MethodSelector k) -> Right ("select_" ++ label k)
  _ -> bound names symbol

-- Only original owners may supply an imported target. A forwarding
-- module contributes a selection, never a second binding.
objectProvider providers symbol = do
  let AO.Owner pkg _ = AO.origin symbol
  case M.lookup compareString pkg providers of
    Nothing -> Left "missing artifact object provider"
    Just (Provider _ (iface,_) _ _ access) -> case access of
      Legacy offered -> do
        ensure (Set.member AO.compareSymbol symbol offered) "artifact builtin symbol"
        builtinContract iface symbol
      Admitted (Summary _ table) -> case M.lookup AO.compareSymbol symbol table of
        Nothing -> Left "unknown artifact object symbol"
        Just t -> Right t

-- The independently pinned interface and its admitted providers are the
-- only roots of authority. Derive the sparse resolution again after the
-- original fragment checker has rediscovered the actual uses.
admitObject direct providers view metadata object =
  do
    (result,_) <- originalObject direct providers view metadata object
    ioReturn result

originalObject direct providers view (AP.Metadata pkg dependencies edges@(AM.Edges _ reach entry) _ views) object = do
  let (index@(Index.Index imports keys _ remote groups),parts) = AP.indexParts object
      ifaces = map interface providers
      byName = M.fromList compareString (map (\p -> (identity p,p)) providers)
      extras iface = auxiliary (Artifact.crateId iface) (Artifact.crateFrontend iface)
      external sym = case AO.origin sym of
        AO.Owner p _ -> not (eqString pkg p)
      forwarded (AM.Surface who ports _) =
        let foreignOwner s = AO.compareOwner who (AO.origin s) /= 0
         in (who,filter foreignOwner (map (compose symbolOf fst) ports))
      -- Non-binding exports occur in the owner's block even though no
      -- original group defines them. Derive those slots from the CI.
      nominal (AM.Surface who ports _) =
        let add (port,t) =
              let s = symbolOf port
               in if AO.compareOwner who (AO.origin s) == 0 && not (AO.hasBinding s)
                    then Just (s,t) else Nothing
         in mapMaybe add ports
      surfaces = map forwarded views
      required = Set.fromList AO.compareSymbol (append remote (filter external (concatMap snd surfaces)))
      provide s = do
        t <- objectProvider byName s
        Right (s,t)
      executable member = case member of
        AO.Shared sym _ -> AO.hasBinding sym
        _ -> True
      declared (AM.Part (AO.Block _ members) _ rows) =
        zip (map fst rows) (filter executable members)
      roles = M.fromList compareInt (concatMap declared parts)
      match (i,body) = case M.lookup compareInt i roles of
        Nothing -> Left "missing artifact object member"
        Just member -> Right (body,member)
      moduleOwners iface = map (AO.Owner (Artifact.crateId iface)) (Artifact.crateModules iface)
      environment access (AM.Part block dc@(AD.Declarations _ _ heads _ _) _) =
        let dictionary (AD.InstanceHead _ _ _ cls _ _) = "Make_" ++ cls
         in access block dc (map dictionary heads)
  layouts <- AP.need (objectLayouts view ifaces views keys)
  names <- AP.need (mapEither (compose supportIndex concat) (traverseEither extras (view : ifaces)))
  supplies <- AP.need (traverseEither provide (Set.toList required))
  let contracts = M.fromList AO.compareSymbol supplies
      parameter s = do
        ensure (AO.hasBinding s) "artifact non-value parameter"
        n <- objectName names s
        case M.lookup AO.compareSymbol s contracts of
          Just (AO.Scheme t _) -> Right (n,t)
          _ -> Left "missing artifact object parameter"
  AP.need (ensure (Set.size (Set.fromList AO.compareSymbol remote) == length remote) "duplicate artifact external key")
  supplied <- AP.need (traverseEither parameter remote)
  local <- AP.need (mapEither concat (traverseEither (objectDefinitions pkg entry names) parts))
  let program (_, (AG.Program _,_,_,_)) = True
      program _ = False
  AP.need (ensure (isJust entry == any program local) "artifact object entry coverage")
  let count = length local
      expected = foldlStrict (\n (Index.Group _ _ _ bs) -> n + length bs) 0 groups
      types = I.fromList (append (map (\(i,(_,_,t,_)) -> (i,t)) local)
                (mapIndexed (\i (_,t) -> (count + i,t)) supplied))
      namespaces = objectNamespaces (map interface direct) ifaces view
  AP.need (ensure (count == expected && M.size roles == count && all (\(i,_) -> i < count) local)
    "artifact index coverage")
  metered <- AP.meterIndexed (widths namespaces) layouts types object
  (allowed,access) <- AP.need (objectScopes namespaces ifaces view imports)
  let allow = importPermission pkg (map supply direct) reach allowed views
      permitted (AO.Owner p who) target = case target of
        AG.Bound (AO.Local owner _) -> AO.compareOwner owner (AO.Owner p who) == 0
        AG.Bound (AO.Link symbol) -> case allow who symbol of
          Right () -> True
          Left _ -> False
        AG.Program _ -> False
  (projection,fragments) <- AP.need (Index.replay permitted index layouts local supplied)
  let bodies = Final.bodies projection
      define (AG.Body root ps _ _) = AM.Definition root ps
  bindings <- AP.need (traverseEither match (mapIndexed (,) bodies))
  let (used,externalBlocks,_) = Final.arrangeValues pkg surfaces bindings (append supplies (concatMap nominal views))
      present = Set.fromList AO.compareOwner (map (\(AO.Block who _) -> who) externalBlocks)
      others = filter (\who -> Set.notMember AO.compareOwner who present) (concatMap moduleOwners ifaces)
      scopes = append (map (\o -> AO.Scope o [] []) others) used
      blocks = append (map (\o -> AO.Block o []) others) externalBlocks
      shape = AP.Identity pkg dependencies scopes blocks (map define bodies)
  AP.need (checkImports pkg (map supply direct) (map supply providers) reach scopes blocks allowed views)
  (checked,_) <- AA.readIndexed Nothing layouts edges projection shape (map (environment access) parts) (Right metered) >>= AP.need
  ioReturn ((checked,linkBindings pkg bindings fragments),map (\(AG.Body root _ _ _) -> root) bodies)

-- A private ordinal is local to its owner. Before a native link uses a
-- name as a global key, require the canonical encoding of that owner's
-- value. Shared and entry keys were reconstructed by objectDefinitions.
linkBindings pkg bindings fragments = do
  let binding ((AG.Body root _ _ _,member),(name,_)) = do
        let key = X.nameHint name
        flag <- case member of
          AO.Shared _ (AO.Scheme _ protected) -> Right protected
          AO.Entry _ protected -> Right protected
          AO.Private _ _ _ protected -> do
            entity <- original pkg "module_c1_" key
            let AO.Owner _ owner = AG.rootOwner root
                value = case Modules.role entity of
                  Modules.Value -> True
                  Modules.FieldSelector _ -> True
                  _ -> False
            ensure (value && eqString (Modules.owner entity) owner &&
                    not (eqString (Modules.spelling entity) "<crate-entry>")) "artifact private binding owner"
            Right protected
          _ -> Left "artifact link binding"
        Right (key,flag)
      owned = concatMap Open.bindings fragments
  ensure (length bindings == length owned) "artifact link inventory"
  protection <- traverseEither binding (zip bindings owned)
  Right (protection,fragments)

-- Rebuild the authority table from current, admitted providers only.
-- Verify the external contracts and every selected port, including the
-- parameters that never occur in a final expression.
relayProviders name paths rows reach selections views requests = do
  (direct,providers) <- stepProviders paths rows
  let modules = M.fromList compareString
        (map (\((iface,_),_,access) -> (Artifact.crateId iface,(iface,access))) providers)
      allow = importPermission name direct reach selections views
      one () (owner@(AO.Owner pkg who),symbol,ty,protected) = do
        ensure (eqString pkg name) "unexpected relay owner"
        let origin@(AO.Owner home _) = AO.origin symbol
        if AO.compareOwner origin owner == 0 then Right () else allow who symbol
        if eqString home name then Right () else case M.lookup compareString home modules of
          Just provider -> checkMember provider origin () (AO.Shared symbol (AO.Scheme ty protected))
          Nothing -> Left "missing relay provider"
  AP.need (foldEither one () requests)
  ioReturn (map (\((iface,stamp),_,_) -> (Artifact.crateId iface,stamp)) direct)

relayNames interfaces remote = do
  let extras iface = auxiliary (Artifact.crateId iface) (Artifact.crateFrontend iface)
  names <- mapEither (compose supportIndex concat) (traverseEither extras interfaces)
  traverseEither (objectName names) remote

-- A changed indexed argument cannot be restored as an opaque body. Choose
-- ordinary partial checking before a single speculative group is started.
-- The normal current-provider checks after replay remain mandatory.
relayFormals prior current remote = do
  let keyed ((_,_),AM.Dependency pkg _ _ seal,access) = (pkg,(seal,access))
      old = M.fromList compareString (map keyed prior)
      new = M.fromList compareString (map keyed current)
      offered pin symbol (Summary expected table) = do
        ensure (eqString pin expected) "artifact provider snapshot"
        case M.lookup AO.compareSymbol symbol table of
          Nothing -> Left "missing indexed argument"
          Just contract -> Right contract
      compare () symbol =
        let AO.Owner pkg _ = AO.origin symbol
         in case (M.lookup compareString pkg old,M.lookup compareString pkg new) of
              (Just (a,aa),Just (b,bb)) ->
                if eqString a b then Right () else case (aa,bb) of
                  (Just one,Just two) -> do
                    x <- offered a symbol one
                    y <- offered b symbol two
                    sameContract x y
                  _ -> Left "uncertified argument"
              _ -> Left "unknown argument origin"
  foldEither compare () remote
