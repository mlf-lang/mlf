-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Receipts live only in the private, committed module image. They do not
-- supply paths, types, bodies, a task order, or a dependency graph.
module Bootstrap.ModuleCut where

import qualified Bootstrap.ArtifactDeclarations as Decl
import qualified Bootstrap.ArtifactDeps as DP
import qualified Bootstrap.ArtifactFinal as Final
import qualified Bootstrap.ArtifactGroups as G
import qualified Bootstrap.ArtifactIndex as Index
import qualified Bootstrap.ArtifactManifest as Manifest
import qualified Bootstrap.ArtifactOwners as O
import qualified Bootstrap.ArtifactPair as Pair
import qualified Bootstrap.ArtifactReader as Reader
import qualified Bootstrap.ArtifactTypes as AT
import qualified Bootstrap.BinaryCodec as Binary
import qualified Bootstrap.Evidence as Evidence
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.Crate as Crate
import qualified Bootstrap.CrateQuery as Q
import qualified Bootstrap.Dependency as Dependency
import qualified Bootstrap.Data as D
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as Set
import qualified Bootstrap.SourceEquality as Equality
import qualified Bootstrap.SourceInference as Source
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

invalid :: String
invalid = "incomplete module receipt"

-- Bound every list and consume its length prefixes in tail position.
fields count text =
  let size = stringLength text
      next left out i = if i == size then Right (reverse out)
        else if left <= 0 then Left invalid else digits left out i i 0
      digits left out start i n =
        if i >= size then Left invalid else
          let c = stringCodeAt text i
           in if c == 58 && i > start && n <= size - i - 1
                then next (left - 1) (stringSlice text (i + 1) n : out) (i + 1 + n)
                else if c < 48 || c > 57 || i - start >= 9 || (i > start && stringCodeAt text start == 48)
                  then Left invalid else digits left out start (i + 1) (n * 10 + c - 48)
   in next count [] 0

stamp (Crate.SourceInput (Crate.SourceStamp who _ _ pin) size _) =
  Separate.pack [who,showInt size,pin]

-- Decode and order-check the saved table independently of the current
-- module count. Every row must contain at least the 64 digest characters.
-- A valid change in membership is a miss, even when the table shrinks.
previous inputs receipt = do
  top <- fields 2 receipt
  case top of
    [stamps,proofs] -> do
      rows <- fields (quotInt (stringLength stamps) 64) stamps
      ensure (not (null rows)) invalid
      let readRow acc row = do
            values <- fields 3 row
            case values of
              [name,bytes,digest] -> do
                ensure (Q.validSourceContextDigest digest && stringLength bytes > 0 &&
                        stringLength bytes <= 9 && Separate.digitEnd bytes 0 == stringLength bytes) invalid
                let size = readInt bytes
                    ordered = case acc of
                      [] -> True
                      (prior,_,_) : _ -> compareString prior name < 0
                ensure (ordered && eqString bytes (showInt size)) invalid
                Right ((name,size,digest) : acc)
              _ -> Left invalid
          -- Only the length and hash are taken from the old invocation.
          walk acc changed xs ys = case (xs,ys) of
            ([],[]) -> Just (reverse acc,Set.fromList compareString changed,proofs)
            (Crate.SourceInput (Crate.SourceStamp who spelling path pin) n dialect : more,(name,size,digest) : rest) ->
              let old = Crate.SourceInput (Crate.SourceStamp who spelling path digest) size dialect
                  same = size == n && eqString pin digest
               in if eqString who name then walk (old : acc) (if same then changed else who : changed) more rest
                    else Nothing
            _ -> Nothing
      saved <- foldEither readRow [] rows
      Right (walk [] [] inputs (reverse saved))
    _ -> Left invalid

-- The index retains neither the source dialect nor the intrinsic alias.
-- Encode the selection on the original provider, after source resolution
-- checked the user's selection on the consumer's view of that provider.
siteSelection source item provided =
  let selection = Modules.importSelection item
      view = Modules.importInterface source item provided
      name = Modules.spelling Modules.showsPrecEntity
      hasMethod env =
        Set.member Modules.compareEntity Modules.showsPrecEntity (Modules.lookupEntities Modules.Terms name env)
      hidden = ExportValue name
      selectsMethod part = case part of
        ExportType _ AllMembers -> hasMethod (Modules.partialSelectItem False provided part)
        _ -> False
      narrow part = case part of
        ExportType cls AllMembers ->
          if selectsMethod part then
            let members = Modules.visibleMatching (compose isJust Modules.parent) (Modules.partialSelectItem False view part)
                names = map Modules.spelling (Set.toList members)
             in ExportType cls (if null names then Abstract else Members names)
          else part
        _ -> part
   in if not (hasMethod provided) || hasMethod view then selection else
        case selection of
          Everything -> Hiding [hidden]
          Hiding parts -> if any selectsMethod parts then selection else Hiding (hidden : parts)
          Only parts -> Only (map narrow parts)

-- The public source table needs only the presence of an external Prelude.
-- Both artifact paths use the projected table against resolved interfaces.
sites spec sources external =
  sitesWith (\_ item -> Modules.importSelection item) spec sources external

projectedSites spec sources namespaces =
  let project source item =
        siteSelection source item
          (M.findWithDefault compareString Modules.emptyInterface (Modules.importedModule item) namespaces)
   in sitesWith project spec sources namespaces

sitesWith selection spec sources namespaces =
  let customPrelude =
        M.member compareString "Prelude" namespaces
          && not (any (\s -> eqString (Modules.moduleIdentity s) "Prelude") sources)
      unit source =
        let row item = (Modules.importedModule item,selection source item)
         in (Modules.moduleIdentity source,map row (Modules.importsForWith customPrelude (Crate.specMode spec) source))
   in map unit sources

-- Deduplicate only in the component projection. The full ordered import
-- table still has to match the one checked by the original index reader.
topology imports = do
  let local = Set.fromList compareString (map fst imports)
      neighbors (who,rows) = (who,Set.toList (Set.fromList compareString
        (filter (\name -> Set.member compareString name local) (map fst rows))))
      edges = map neighbors imports
  ensure (Set.size local == length imports) "duplicate module owner"
  Right (edges,Dependency.groupNames (Dependency.moduleGraph edges))

-- The serialized rows follow the original *source* groups. Reconstruct
-- those groups with their admitted provider snapshot before indexing them.
-- Positions and binder IDs are local to one run. The key is the set of
-- qualified member names. The proof also binds their preparation order.
data Observation = Observation !O.Symbol !String !Bool ![String]
data Queries = Queries !(Set String) !Bool
data Trace = Trace O.Owner [String] String Bool Queries [Observation] [(O.Symbol,String)]
data Slot = Slot Trace Open.Fragment [(String,Bool,[String],G.Root)]
data Before = Before !String !String !String ![Int]
data Plan = Fresh | Relay (STArray IOWorld ReplayState) | Edit (Set String) (Map String Slot) [Before] Bool
data Review = New | Compare !(Set String) !Int ![Before] !Bool

review Fresh = New
review (Relay _) = New
review (Edit dirty slots before pins) = Compare dirty (M.size slots) before pins

groupKey names = Separate.pack (sortBy compareString names)

componentsContaining dirty (_,components) =
  let affected names = any (\who -> Set.member compareString who dirty) names
   in Set.fromList compareString (concatMap id (filter affected components))

-- The old object has been independently admitted. Retain its ordered
-- digests and original ordinals, never a second complete manifest body.
align dirty imports encoded (object,roots,flags,fragments) traces ci co repinned = do
  views <- Reader.readSnapshot Reader.InterfaceFile Binary.defaultLimits 268435456 ci
  bodies <- Reader.readSnapshot Reader.ObjectFile Binary.defaultLimits 268435456 co
  Pair.need (joinSlots dirty imports encoded (object,roots,flags,fragments) traces (drop 1 views) (drop 2 bodies) repinned)

joinSlots dirty imports encoded (object,roots,flags,fragments) traces views bodies repinned = do
  let (Index.Index before _ _ _ _,parts) = Pair.indexParts object
      match = eqPair eqString (eqList (eqPair eqString Equality.eqSelection))
  ensure (eqList match before imports && length roots == length flags) invalid
  graph <- topology imports
  let changed = componentsContaining dirty graph
  let owners = Set.fromList compareString (map fst imports)
      consume left acc xs = case xs of
        [] -> Right (reverse acc,left)
        _ : rest -> case left of
          [] -> Left invalid
          x : more -> consume more (x : acc) rest
      link acc members groups rows events = case (groups,rows,events) of
        ([],[],[]) -> if null members then Right acc else Left invalid
        (fragment : more,table : rest,trace@(Trace owner@(O.Owner _ who) names proof _ _ _ _) : later) -> do
          (items,remaining) <- consume members [] (Open.bindings fragment)
          let key = groupKey names
              same (root,_) = O.compareOwner owner (G.rootOwner root) == 0
              label ((root,(name,protected)),classes) = (name,protected,classes,root)
          ensure (not (null items) && Set.member compareString who owners && all same items) invalid
          ensure (eqList eqString names (map (compose fst snd) items) && not (M.member compareString key acc)) invalid
          entries <- fields (length items) table
          classes <- traverseEither (fields 65536) entries
          ensure (length classes == length items && Q.validSourceContextDigest proof) invalid
          let slot = Slot trace fragment (map label (zip items classes))
              next = M.insert compareString key slot acc
          seq next (link next remaining more rest later)
        _ -> Left invalid
  rows <- fields (length fragments) encoded
  slots <- link M.empty (zip roots flags) fragments rows traces
  let snapshot acc (Manifest.Part (O.Block (O.Owner _ who) _) _ members,(Reader.Block _ _ _ v,Reader.Block _ _ _ b)) =
        let save xs (i,_) = seq i (i : xs)
            ordinals = reverse (foldlStrict save [] members)
            row = Before who v b ordinals
         in seq row (row : acc)
  ensure (length views == length parts && length bodies == length parts) invalid
  let before = reverse (foldlStrict snapshot [] (zip parts (zip views bodies)))
  seq before (Right (Edit changed slots before repinned))

-- Each reached name covers the instance bucket and selectors leaving that
-- class. Include the leaves of both graphs even when their buckets are empty.
noQueries = Queries Set.empty False
unknownQueries = Queries Set.empty True

observed summary =
  Queries (Evidence.classQueryNames summary) (Evidence.classQueryWildcard summary)

combine (Queries a x) (Queries b y) = Queries (Set.union compareString a b) (x || y)

-- Direct givens are not a set of class names. They always participate, in
-- scope order, even for two dictionaries with exactly the same scheme.
data Bucket = Given | Named !String | Opaque

bucket role ty =
  let named t = maybe Opaque Named (Evidence.classQueryHead t)
   in case role of
        GivenEvidence -> case Evidence.classQueryHead ty of
          Nothing -> Opaque
          Just _ -> Given
        InstanceEvidence -> named (Evidence.instanceResultHead ty)
        SuperclassEvidence -> case Evidence.arguments (snd (Evidence.quantifiers ty)) of
          ([source],target) -> case Evidence.classQueryHead target of
            Nothing -> Opaque
            Just _ -> named source
          _ -> Opaque

selected names key = case key of
  Named cls -> Set.member compareString cls names
  _ -> True

data Count = Count !Int !Int !Int !Int
data Proof = Proof String String String [(Bucket,String)]
data Accepted = Accepted !String !String !Bool !Queries [(O.Symbol,String)] !Bool !String
data Progress = Progress [Accepted] Count [String] (Set (V.Index Declaration)) !Queries
data CheckedSlot = CheckedSlot !String !String !XType ![String] !Bool !String !String
data Hashes = Hashes AT.Budget (IntMap CheckedSlot)
data Run = Run Plan (STArray IOWorld Progress) (STArray IOWorld Hashes) (Map String O.Symbol)
data Choice = Infer Proof | Forward [(V.Index Declaration,Source.SourceContract)] | Reuse Proof Open.Fragment [(V.Index Declaration,Source.SourceContract)] [V.Index Declaration] Queries Bool

empty = Count 0 0 0 0

begin plan classes = do
  state <- stToIO (newSTArray 1 (Progress [] empty [] Set.empty noQueries))
  limit <- Pair.need (AT.start Binary.defaultLimits 268435456)
  hashes <- stToIO (newSTArray 1 (Hashes limit IM.empty))
  ioReturn (Run plan state hashes classes)

count (Run _ state _ _) = do
  Progress _ totals _ _ _ <- stToIO (readSTArray state 0)
  ioReturn totals

update run change = case run of
  Nothing -> ioReturn ()
  Just (Run _ state _ _) -> do
    Progress out totals path changed pending <- stToIO (readSTArray state 0)
    case change totals path pending of
      (next,events,reads) ->
        let progress = Progress out next events changed reads
         in seq next (seq progress (stToIO (writeSTArray state 0 progress)))

-- A trial is tentative. Its reads and its complete input digest stay on
-- the path until we publish or forward an accepted group.
observe run reads = update run (\n path prior -> (n,path,combine prior reads))

mark run event = update run (\n path reads -> (n,event : path,reads))

called run = update run (\(Count calls checks kept trials) path reads -> (Count (calls + 1) checks kept trials,path,reads))

rejected run = update run (\(Count calls checks kept trials) path reads -> (Count calls checks kept (trials + 1),path,reads))

-- Share only the encoding. Check all fields against the current slot
-- before reusing it, including protection and ordered class labels.
scheme (Run _ _ cache _) scope i contract = do
  Hashes budget table <- stToIO (readSTArray cache 0)
  let key = V.toInt i
      stable = Source.declStable scope i
      name = Source.declName scope i
      ty = Source.contractType contract
      labels = Source.contractClasses contract
      bit = Source.contractProtected contract
  case IM.lookup key table of
    Just (CheckedSlot s n previous classes flag digest row) -> do
      Pair.need (ensure (eqString stable s && eqString name n && Final.exact previous ty &&
                         eqList eqString classes labels && flag == bit) invalid)
      ioReturn (digest,row)
    Nothing -> do
      (digest,left) <- AT.digestTypes budget [ty] >>= Pair.need
      row <- Q.sourceInputHash (Separate.pack ["slot.1",stable,name,digest,Separate.pack labels,Q.boolean bit])
      let slot = CheckedSlot stable name ty labels bit digest row
          next = IM.insert key slot table
      seq slot (seq next (stToIO (writeSTArray cache 0 (Hashes left next))))
      ioReturn (digest,row)

-- Validate the complete inventory, including unused arguments and
-- candidates. Defer projection until the route and its reads are known.
guardFields run deps slots prepared contracts = do
  let scope = Source.slotScope slots
      key i = Separate.pack [Source.declStable scope i,Source.declName scope i]
      (candidates,protected) = Source.groupEvidenceCandidates prepared
      label (name,rows) = Separate.pack [name,Separate.pack (map (\(a,b,c) -> Separate.pack [a,b,c]) rows)]
      mutual = case Source.groupMutualEvidence prepared of
        Nothing -> ""
        Just (Source.MutualEvidence groups _ _) -> Separate.pack (map label groups)
      inventory ids values = do
        Pair.need (ensure (length ids == length values) invalid)
        let check acc (i,(name,ty)) = do
              c <- Pair.need (Source.checkedBinding contracts i)
              Pair.need (ensure (eqString (Source.declName scope i) name && Final.exact ty (Source.contractType c)) invalid)
              (_,row) <- scheme run scope i c
              seq row (ioReturn (row : acc))
        rows <- foldM check [] (zip ids values)
        ioReturn (reverse rows)
      funDeps = case deps of
        NoFunDeps -> ""
        FunDepEnv _ table _ ->
          let side ids = Separate.pack (map showInt ids)
              rule (a,b) = Separate.pack [side a,side b]
           in Separate.pack (map (\(n,rules) -> Separate.pack [n,Separate.pack (map rule rules)]) (M.toList table))
      flags = Set.fromList compareString protected
      -- Source.candidateParameters allocates a new evidence binder from
      -- its position in the *complete* list. Moving an unchanged instance
      -- can therefore change the XName written to the object.
      candidate ordinal ((role,name,ty),row) =
        (bucket role ty,Separate.pack [showInt ordinal,Q.encodeRole role,row,Q.boolean (Set.member compareString name flags)])
  params <- inventory (Source.parameterIds slots) (Source.groupBindings prepared)
  evidence <- inventory (Source.candidateIds slots) (Source.groupCandidateBindings prepared)
  let rows = mapIndexed candidate (zip candidates evidence)
      details = [Separate.pack (map key (Source.memberIds slots)),Separate.pack params,mutual,funDeps]
  ioReturn (details,rows)

-- Keep the resolved syntax independent of the search inventory. The
-- original slots and authority are passed to the checker unchanged.
-- Even when a candidate is omitted here, a reference to it in the term
-- re-enters the reference table through foldDeclarationRefs.
syntaxInputs slots prepared =
  let without (Source.GroupSlots scope ids params _) = Source.GroupSlots scope ids params []
      authority (Source.RootAuthority n labels bit _ _) = Source.RootAuthority n labels bit [] []
      clear group = case group of
        Source.PreparedGroup source lowered params registry results root protection ->
          Source.PreparedGroup source lowered params registry results (mapOptional authority root) protection
        Source.SlotPrepared prior named mutual -> Source.SlotPrepared (without prior) (clear named) mutual
   in if null (Source.candidateIds slots) then (slots,prepared) else (without slots,clear prepared)

-- Preserve order across all selected rows as well as within each bucket.
-- The slot hash includes the stable reference, type, labels and protection.
-- The two resolved trees bind lexical given frames and their binder order.
-- A new unclassifiable row also invalidates a previously precise proof.
sealQueries classes (Proof _ syntax allCandidates rows) (Queries names wildcard) = do
  let -- One pass over the ordered environment, even for a long chain of
      -- class premises. Keep interleaving for the proof and per-class
      -- encounter order for the DP rows.
      add (table,visible,opaque) (key,row) = case key of
        Opaque -> (table,visible,True)
        Given -> (table,row : visible,opaque)
        Named cls -> if Set.member compareString cls names
          then let next = M.insertWith compareString append cls [row] table
                in seq next (next,row : visible,opaque)
          else (table,visible,opaque)
      observeClass buckets acc cls = case M.lookup compareString cls classes of
        Nothing -> ioReturn acc
        Just symbol -> do
          let relevant = reverse (M.findWithDefault compareString [] cls buckets)
          pin <- Q.sourceInputHash (Separate.pack (cls : relevant))
          ioReturn ((cls,(symbol,pin)) : acc)
  case foldlStrict add (M.empty,[],False) rows of
    (buckets,kept,opaque) -> do
      seen <- foldM (observeClass buckets) [] (Set.toList names)
      let unknown = wildcard || length seen /= Set.size names || opaque
          queries = Queries (Set.fromList compareString (map fst seen)) unknown
          proof = if unknown then allCandidates else syntax
          visible = if unknown then "" else Separate.pack (reverse kept)
      digest <- if eqString syntax "" || (not unknown && null seen && null kept)
        then ioReturn syntax
        else Q.sourceInputHash (Separate.pack [proof,Q.boolean unknown,Separate.pack (map fst seen),visible])
      ioReturn (digest,queries,reverse (map snd seen))

sameClass (s,x) (t,y) = O.compareSymbol s t == 0 && eqString x y

-- A rejected route keeps its complete input digest, even when the
-- accepted route subsequently needs fewer classes. Never commit its terms.
choose run deps route newtypes slots prepared contracts declarations syntax = case run of
  Nothing -> ioReturn (Right (Infer (Proof "" "" "" [])))
  Just active@(Run plan state _ classes) -> do
    Progress _ _ path changedTypes pending <- stToIO (readSTArray state 0)
    let scope = Source.slotScope slots
        group = groupKey (map (Source.declName scope) (Source.memberIds slots))
    result <- Pair.attempt (do
      Pair.need (ensure (not (any (eqString "") path)) invalid)
      key <- resolvedSyntax slots (snd (syntaxInputs slots prepared)) syntax >>= Pair.need
      (details,rows) <- guardFields active deps slots prepared contracts
      base <- Q.sourceInputHash (Separate.pack ("queries.1" : route : Separate.pack path : key : Separate.pack (map D.datatypeName declarations) : Separate.pack (Set.toList newtypes) : details))
      let (_,protected) = Source.groupEvidenceCandidates prepared
      full <- if null rows && null protected then ioReturn base
        else Q.sourceInputHash (Separate.pack [base,Separate.pack (map snd rows),Separate.pack protected])
      ioReturn (Proof group base full rows))
    case result of
      Left _ -> do
        mark run ""
        ioReturn (case plan of
          Fresh -> Right (Infer (Proof group "" "" []))
          _ -> Left invalid)
      Right attempt@(Proof _ _ full rows) -> do
        mark run full
        let infer = Right (Infer attempt)
            restore fragment flags queries raw = do
              owned <- Source.ownedFragmentBindings slots fragment
              ids <- Source.finalParameterIds slots contracts fragment
              let bind ((i,ty),(name,protected,labels,_)) = do
                    ensure (eqString name (Source.declName scope i)) invalid
                    Right (i,Source.SourceContract ty labels protected)
                  check (i,(_,ty)) = do
                    c <- Source.checkedBinding contracts i
                    ensure (Final.exact ty (Source.contractType c)) invalid
              delta <- traverseEither bind (zip owned flags)
              ensure (length delta == length owned && length ids == length (Open.parameters fragment)) invalid
              _ <- traverseEither check (zip ids (Open.parameters fragment))
              Right (Reuse attempt fragment delta ids queries raw)
        case plan of
          Fresh -> ioReturn infer
          Relay cursor -> replayChoice active cursor scope slots contracts declarations group attempt pending infer
          Edit changed table _ _ -> case M.lookup compareString group table of
            Nothing -> ioReturn infer
            Just (Slot (Trace (O.Owner _ who) _ saved raw queries@(Queries names wildcard) _ previous) fragment flags) -> do
              let unchanged i = Set.notMember Source.compareDecl i changedTypes
                  unaffected (i,(key,_)) = unchanged i || (not wildcard && not (selected names key))
              (digest,Queries _ uncertain,current) <- sealQueries classes attempt (combine queries pending)
              let same = not (Set.member compareString who changed) && eqString digest saved &&
                         uncertain == wildcard && eqList sameClass previous current &&
                         all unchanged (Source.parameterIds slots) && all unaffected (zip (Source.candidateIds slots) rows) &&
                         eqList Equality.eqDataDecl declarations (Open.declarations (Open.context fragment))
              ioReturn (if same then restore fragment flags queries raw else infer)

-- Record changed *current* declaration IDs. A changed public contract
-- propagates exactly like a changed private contract. Recompute its
-- readers, then stop as soon as the next result is unchanged.
accept run proof@(Proof key _ _ _) scope delta restored queries raw = case run of
  Nothing -> ioReturn (Right ())
  Just (Run plan state _ classKeys) -> do
    Progress out (Count calls checks reuses trials) _ changedTypes pending <- stToIO (readSTArray state 0)
    (digest,observed,pins) <- sealQueries classKeys proof (combine queries pending)
    let labels = Separate.pack (map (compose Separate.pack (compose Source.contractClasses snd)) delta)
        record = Accepted key digest restored observed pins raw labels
        compareOne seen ((i,c),((name,flag,classes,_),(_,ty))) =
          if eqString (Source.declName scope i) name && Source.contractProtected c == flag &&
             eqList eqString (Source.contractClasses c) classes && Final.exact ty (Source.contractType c)
            then seen else Set.insert Source.compareDecl i seen
        advance = case plan of
          Fresh -> changedTypes
          Relay _ -> changedTypes
          Edit _ table _ _ -> case M.lookup compareString key table of
            Just (Slot _ old flags) -> foldlStrict compareOne changedTypes (zip delta (zip flags (Open.bindings old)))
            Nothing -> foldlStrict (\seen (i,_) -> Set.insert Source.compareDecl i seen) changedTypes delta
        next = if restored then Count calls checks (reuses + 1) trials else Count calls (checks + 1) reuses trials
    seq record (seq advance (seq next (stToIO (writeSTArray state 0 (Progress (record : out) next [] advance noQueries)))))
    ioReturn (case plan of
      Relay _ -> Left invalid
      _ -> Right ())

sameObservation (Observation a t f xs) (Observation b u g ys) =
  O.compareSymbol a b == 0 && eqString t u && f == g && eqList eqString xs ys

-- The fragment retains the ordered ports. DP v2 links are a set, in
-- stream-local ID order on disk and in symbol order across generations.
observationOrder (Observation a _ _ _) (Observation b _ _ _) = O.compareSymbol a b

useOrder (DP.UseV2 i _) (DP.UseV2 j _) = compareInt i j

sameTrace (Trace a ns h raw (Queries qs w) uses cs) (Trace b ms k keep (Queries rs v) other ds) =
  O.compareOwner a b == 0 && eqList eqString ns ms && eqString h k && raw == keep && w == v &&
  eqList eqString (Set.toList qs) (Set.toList rs) && eqList sameObservation uses other &&
  eqList sameClass cs ds

-- Rejoin the accepted groups to the new source projection. A restored
-- private ordinal or public root must still denote the same definition.
-- Final.split already separated the actual first-use ports of each RHS
-- from the much larger authorized environment checked by guardFields.
finish run@(Run plan state _ _) inputs contracts (locate,groups) = do
  Progress out _ _ _ _ <- stToIO (readSTArray state 0)
  let scope = Source.checkedScope contracts
      advance (traces,checked) (Accepted key digest restored queries pins raw _,group) = do
        let rows = Final.members group
            ids = map (\(Final.Row i _ _ _ _ _) -> i) rows
            ports (Final.Row _ _ _ _ uses _) = uses
        roots <- Pair.need (traverseEither locate ids)
        owner@(O.Owner _ who) <- case roots of
          [] -> Pair.need (Left invalid)
          r : _ -> ioReturn (G.rootOwner r)
        let members = map (Source.declName scope) ids
            observe acc (_,i,_) = do
              root <- Pair.need (locate i)
              case root of
                -- Intra-module edges are already in the ordered checked
                -- slots. Only cross-owner contracts need a DP use.
                G.Bound (O.Link symbol) ->
                  if O.compareOwner owner (O.origin symbol) == 0
                    then ioReturn acc
                    else do
                      c <- Pair.need (Source.checkedBinding contracts i)
                      (ty,_) <- scheme run scope i c
                      let row = Observation symbol ty (Source.contractProtected c) (Source.contractClasses c)
                      case M.lookup O.compareSymbol symbol acc of
                        Nothing -> let next = M.insert O.compareSymbol symbol row acc in seq row (seq next (ioReturn next))
                        Just prior -> do
                          Pair.need (ensure (sameObservation prior row) invalid)
                          ioReturn acc
                G.Bound (O.Local local _) -> do
                  Pair.need (ensure (O.compareOwner owner local == 0) invalid)
                  ioReturn acc
                G.Program _ -> Pair.need (Left invalid)
        Pair.need (ensure (Q.validSourceContextDigest digest && eqString key (groupKey members) &&
                           all (\r -> O.compareOwner owner (G.rootOwner r) == 0) roots) invalid)
        links <- foldM observe M.empty (concatMap ports rows)
        let uses = map snd (M.toList links)
            trace = Trace owner members digest raw queries uses pins
            more = if restored then checked else Set.insert compareString who checked
        if restored
          then case plan of
            Edit _ table _ _ -> case M.lookup compareString key table of
              Just (Slot prior _ flags) -> do
                Pair.need (ensure (sameTrace trace prior) invalid)
                Pair.need (ensure (eqList (\root old -> G.compareRoot root old == 0) roots (map (\(_,_,_,old) -> old) flags)) invalid)
              Nothing -> Pair.need (Left invalid)
            _ -> Pair.need (Left invalid)
          else ioReturn ()
        seq (length uses) (seq more (seq trace (ioReturn (trace : traces,more))))
      encode (Accepted _ _ _ _ _ _ labels) = labels
      receipt = Separate.pack [Separate.pack (map stamp inputs),Separate.pack (map encode (reverse out))]
  Pair.need (ensure (length out == length groups) invalid)
  (events,checked) <- foldM advance ([],Set.empty) (zip (reverse out) groups)
  seq receipt (ioReturn (receipt,reverse events,checked))

exactReceipt inputs = Separate.pack [Separate.pack (map stamp inputs),""]

-- A private DP stream shares the commit stamp of the CI, CO and source
-- table. The relay is the logical interface digest. A physical-only
-- repin can therefore keep it without changing any symbol or body.
streamBudget = DP.start Binary.defaultLimits 268435456

data Pool = Pool !(Map O.Owner Int) !(Map O.Symbol Int) !(Map O.Symbol (Int,Observation))

writeTrace file package epoch relay object inputs traces = do
  budget <- Pair.need streamBudget
  e <- DP.hexToBytes32 epoch
  r <- DP.hexToBytes32 relay
  o <- DP.hexToBytes32 object
  let source (Crate.SourceInput (Crate.SourceStamp who _ _ pin) _ _) = (who,pin)
      sources = M.fromList compareString (map source inputs)
      header = DP.StreamHeaderV2 package e r o 0
      produce writer = do
        let internOwner pool@(Pool owners symbols facets) owner@(O.Owner pkg who) = case M.lookup O.compareOwner owner owners of
              Just i -> ioReturn (i,pool)
              Nothing -> do
                stamp <- if eqString pkg package
                  then case M.lookup compareString who sources of
                    Nothing -> Pair.need (Left invalid)
                    Just pin -> do
                      bytes <- DP.hexToBytes32 pin
                      ioReturn (Just bytes)
                  else ioReturn Nothing
                i <- DP.writeOwnerV2 writer owner stamp
                let next = Pool (M.insert O.compareOwner owner i owners) symbols facets
                seq next (ioReturn (i,next))
            intern pool@(Pool _ table _) symbol = case M.lookup O.compareSymbol symbol table of
              Just i -> ioReturn (i,pool)
              Nothing -> do
                (owner,Pool owners symbols facets) <- internOwner pool (O.origin symbol)
                i <- DP.writeSymbolV2 writer owner symbol
                let next = Pool owners (M.insert O.compareSymbol symbol i symbols) facets
                seq next (ioReturn (i,next))
            use (pool,rows) row@(Observation symbol ty flag classes) = do
              (i,current@(Pool owners symbols facets)) <- intern pool symbol
              (j,next) <- case M.lookup O.compareSymbol symbol facets of
                Just (fid,prior) -> do
                  Pair.need (ensure (sameObservation prior row) invalid)
                  ioReturn (fid,current)
                Nothing -> do
                  bytes <- DP.hexToBytes32 ty
                  fid <- DP.writeFacetV2 writer (DP.ObservedV2 DP.Projection bytes flag (Separate.pack classes))
                  let more = Pool owners symbols (M.insert O.compareSymbol symbol (fid,row) facets)
                  seq more (ioReturn (fid,more))
              ioReturn (next,DP.UseV2 i j : rows)
            query owner (pool,rows) (symbol,pin) = do
              (i,current) <- intern pool symbol
              digest <- DP.hexToBytes32 pin
              j <- DP.writeClassInstV2 writer (DP.ClassInstV2 owner i digest)
              ioReturn (current,j : rows)
            emit pool (Trace owner names proof raw (Queries _ wildcard) uses classes) = do
              (oid,first) <- internOwner pool owner
              (second,links) <- foldM use (first,[]) uses
              (next,queries) <- foldM (query oid) (second,[]) classes
              digest <- DP.hexToBytes32 proof
              let mode = if raw then DP.KeepRawV2 else DP.AdaptedBodyV2
              DP.writeGroupV2 writer (DP.GroupV2 oid 0 mode wildcard (Just digest) names [] (sortBy useOrder links) [] (reverse queries))
              seq next (ioReturn next)
            moduleRow pool input = do
              let (who,_) = source input
              (oid,next) <- internOwner pool (O.Owner package who)
              DP.writeGroupV2 writer (DP.GroupV2 oid 0 DP.ModuleOnlyV2 True Nothing [] [] [] [] [])
              ioReturn next
        initial <- foldM moduleRow (Pool M.empty M.empty M.empty) inputs
        _ <- foldM emit initial traces
        ioReturn ()
  result <- DP.tryStreamWriterV2 budget file header produce
  ioReturn (case result of
    Left _ -> False
    Right _ -> True)

-- Decode the generation's own bytes. Only complete, aligned rows can
-- authorize a trial. There is no file access inside the content handler.
readTrace stream package epoch relay object inputs classKeys = do
  budget <- Pair.need streamBudget
  let collect _ acc row = Right (row : acc)
  (DP.StreamHeaderV2 name e r o flags,DP.TablesV2 _ owners _ symbols facets classes _ _ _ _ _,pending,_) <-
    DP.foldSnapshotV2 budget stream collect [] >>= Pair.need
  decoded <- stToIO (newSTArray 1 IM.empty)
  let require ok = Pair.need (ensure ok invalid)
      match bytes expected = do
        actual <- DP.bytes32ToHex bytes
        require (eqString actual expected)
      item table i = case IM.lookup i table of
        Just x -> ioReturn x
        Nothing -> Pair.need (Left invalid)
      ownerOf i = do
        value <- item owners i
        case value of
          DP.OwnerEntryV2 owner@(O.Owner pkg _) (Just pin) -> do
            require (eqString pkg package)
            ioReturn (owner,pin)
          _ -> Pair.need (Left invalid)
      moduleRow () (Crate.SourceInput (Crate.SourceStamp who _ _ pin) _ _,event) = case event of
        DP.GroupV2 oid 0 DP.ModuleOnlyV2 True Nothing [] [] [] [] [] -> do
          (O.Owner _ actual,source) <- ownerOf oid
          require (eqString actual who)
          match source pin
        _ -> Pair.need (Left invalid)
      use acc (DP.UseV2 i j) = do
        symbol <- item symbols i
        known <- stToIO (readSTArray decoded 0)
        (ty,flag,labels) <- case IM.lookup j known of
          Just value -> ioReturn value
          Nothing -> do
            facet <- item facets j
            case facet of
              DP.ObservedV2 DP.Projection bytes protected encoded -> do
                hash <- DP.bytes32ToHex bytes
                names <- Pair.need (fields 65536 encoded)
                let value = (hash,protected,names)
                    next = IM.insert j value known
                seq hash (seq next (stToIO (writeSTArray decoded 0 next)))
                ioReturn value
              _ -> Pair.need (Left invalid)
        let row = Observation symbol ty flag labels
        seq row (ioReturn (row : acc))
      names = M.fromList O.compareSymbol (map (\(k,s) -> (s,k)) (M.toList classKeys))
      query oid acc i = do
        DP.ClassInstV2 owner sid raw <- item classes i
        require (owner == oid)
        symbol <- item symbols sid
        case M.lookup O.compareSymbol symbol names of
          Nothing -> Pair.need (Left invalid)
          Just cls -> do
            pin <- DP.bytes32ToHex raw
            seq pin (ioReturn ((cls,(symbol,pin)) : acc))
      group acc row = case row of
        DP.GroupV2 oid 0 mode wildcard (Just guard) members [] uses [] queried -> do
          (owner,_) <- ownerOf oid
          raw <- case mode of
            DP.KeepRawV2 -> ioReturn True
            DP.AdaptedBodyV2 -> ioReturn False
            _ -> Pair.need (Left invalid)
          digest <- DP.bytes32ToHex guard
          links <- foldM use [] uses
          entries <- foldM (query oid) [] queried
          let ordered = reverse entries
              qs = Set.fromList compareString (map fst ordered)
              event = Trace owner members digest raw (Queries qs wildcard) (sortBy observationOrder links) (map snd ordered)
          require (eqList eqString (map fst ordered) (Set.toList qs))
          seq digest (seq event (ioReturn (event : acc)))
        _ -> Pair.need (Left invalid)
  require (eqString package name && flags == 0)
  match e epoch
  match r relay
  match o object
  let rows = reverse pending
      modules = take (length inputs) rows
  require (length modules == length inputs)
  foldM moduleRow () (zip inputs modules)
  events <- foldM group [] (drop (length inputs) rows)
  ioReturn (reverse events)

-- Compare the admitted current part at its old ordinals. Keep every
-- other field of the current part intact. The previous block digest binds
-- the complete original wire image, including private roots and ports.
decision action graph@(imports,_) checked owners parts budget ci co reason totals wasted = case action of
  New -> ioReturn (Right (Built reason Nothing totals wasted))
  Compare dirty extent prior pins -> Pair.attempt (do
    let blocks kind bytes = Reader.readSnapshot kind Binary.defaultLimits 268435456 bytes
        hash (Reader.Block _ _ _ digest) = digest
        owner (Before who _ _ _) = who
    views <- blocks Reader.InterfaceFile ci
    bodies <- blocks Reader.ObjectFile co
    let compare (changed,left) ((Before who oldView oldBody indices,Manifest.Part block@(O.Block (O.Owner _ name) _) dc rows),(v,b)) = do
          Pair.need (ensure (eqString name who) invalid)
          if Set.member compareString who changed || not (eqString oldView (hash v))
            then ioReturn (Set.insert compareString who changed,left)
            else if eqString oldBody (hash b) then ioReturn (changed,left)
            else do
              Pair.need (ensure (length rows == length indices) invalid)
              let adjusted = Manifest.Part block dc (zip indices (map snd rows))
              (bytes,next) <- AT.writeLinear left (\out -> AT.putWord 1 out >>= Decl.put Manifest.part adjusted) >>= Pair.need
              size <- lengthByteArray bytes
              (_,digest) <- Reader.withDigest "MLF.BLOCK.1\n" co (\h -> do
                err <- sha256FeedOrError h bytes (0,size)
                Pair.need (ensure (eqString err "") err))
              Pair.need (ensure (eqString digest oldBody) invalid)
              ioReturn (changed,next)
    Pair.need (ensure (length views == length parts + 1 && length bodies == length parts + 2 &&
                       length parts == length prior && eqList eqString owners (map owner prior)) invalid)
    (affected,_) <- foldM compare (Set.union compareString dirty checked,budget) (zip (zip prior parts) (zip (drop 1 views) (drop 2 bodies)))
    let changed = componentsContaining affected graph
    case (totals,wasted) of
      (Count calls 0 reused rejected,Count 0 0 0 0) ->
        if Set.null changed && pins && reused == extent && calls == rejected
          then if calls == 0 then ioReturn (Whole True)
            else ioReturn (Built "resealed" (Just (changed,True)) totals wasted)
          else partialDecision imports changed pins totals wasted
      _ -> partialDecision imports changed pins totals wasted)

partialDecision imports changed pins totals wasted =
  if Set.size changed > 0 && Set.size changed < length imports
    then ioReturn (Built "partial" (Just (changed,pins)) totals wasted)
    else case totals of
      Count _ _ 0 _ -> ioReturn (Built "no-exact-generation" Nothing totals wasted)
      _ -> Pair.need (Left invalid)

data Decision = Whole Bool | Built String (Maybe (Set String,Bool)) Count Count

report identity (edges,groups) admitted decision = do
  let owners = map fst edges
  ensure (eqList eqString (sortBy compareString admitted) (sortBy compareString owners)) "checked module coverage"
  let headName names = case names of
        [] -> ""
        first : _ -> first
      memberships = M.fromList compareString (concatMap (\names -> map (\name -> (name,headName names)) names) groups)
      checked name = case decision of
        Whole _ -> False
        Built _ Nothing _ _ -> True
        Built _ (Just (changed,_)) _ _ -> Set.member compareString name changed
      checks = length (filter checked owners)
      work (Count calls accepted reused rejected) = concatStringList
        [ "{\"inference_calls\":",showInt calls,",\"accepted\":",showInt accepted,
          ",\"reused\":",showInt reused,",\"rejected_trials\":",showInt rejected,"}" ]
      (reason,exact,extra) = case decision of
        Whole replaced -> (if replaced then "resealed" else "exact",not replaced,"")
        Built message plan totals discarded ->
          let more = case plan of
                Just (_,pins) -> if pins then "true" else "false"
                Nothing -> "false"
           in (message,False,concatStringList
                 [ ",\"repinned\":",more,",\"work\":",work totals,",\"discarded\":",work discarded ])
      status kept = if not exact then "written" else if kept then "retained" else "restored"
      unit (who,neighbors) = do
        component <- case M.lookup compareString who memberships of
          Nothing -> Left "missing checked component"
          Just name -> Right name
        let check = checked who
            action = if check then "check" else "reuse"
            comparison = if check then "unknown" else "same"
        Right (concatStringList
          [ "{\"module\":",Q.jsonString who,",\"component\":",Q.jsonString component,
            ",\"self_import\":",Q.boolean (elem eqString who neighbors),
            ",\"action\":",Q.jsonString action,",\"interface\":",Q.jsonString comparison,
            ",\"implementation\":",Q.jsonString comparison,"}" ])
  entries <- traverseEither unit edges
  Right (\keptObject keptInterface -> concatStringList
    [ "{\"format\":\"MLF-MODULE-REPORT-1\",\"crate\":",Q.jsonString identity,
      ",\"reason\":",Q.jsonString reason,",\"interface_file\":",Q.jsonString (status keptInterface),
      ",\"object_file\":",Q.jsonString (status keptObject),",\"checked_modules\":",showInt checks,
      ",\"reused_modules\":",showInt (length owners - checks),extra,
      ",\"modules\":",Q.jsonArray entries,"}\n" ])
-- A ticket contains no executable fragment. Consume it in source order
-- only after the same search path and current input contracts succeed.
data Member = Member !G.Root !String !XType !Bool ![O.Reference]
data Ticket = Ticket !Trace ![DataDecl] ![(Member,[String])] ![(Int,String,G.Root)]
data Played = Played !Ticket ![V.Index Declaration] ![(Int,V.Index Declaration)]
data ReplayState = ReplayState [Ticket] [Played]

item table i = case IM.lookup i table of
  Just x -> Right x
  Nothing -> Left invalid

makeTickets layouts imports labels traces (Index.Index sites keys vectors remote groups) outlines remoteNames = do
  let match = eqPair eqString (eqList (eqPair eqString Equality.eqSelection))
      layout d = (D.datatypeName d,case d of DataDecl _ _ _ -> False; DataDeclK _ _ _ -> True)
      definitions (O.Block who members,rows) = do
        let value member = case member of
              O.Shared s _ -> O.hasBinding s
              _ -> True
            local = filter value members
            entry (m,(j,(root,refs))) = do
              ensure (O.compareOwner who (G.rootOwner root) == 0) invalid
              let store name ty flag = Right (j,Member root name ty flag refs)
              case (root,m) of
                (G.Bound (O.Link s),O.Shared t (O.Scheme ty flag)) -> do
                  ensure (O.compareSymbol s t == 0) invalid
                  store "" ty flag
                (G.Bound (O.Local _ k),O.Private i name ty flag) -> do
                  ensure (i == k) invalid
                  store name ty flag
                (G.Program _,O.Entry ty flag) -> store "" ty flag
                _ -> Left invalid
        ensure (length local == length rows) invalid
        traverseEither entry (zip local rows)
  ensure (eqList match sites imports && eqList (eqPair eqString (\x y -> x == y)) keys (map layout layouts)) invalid
  local <- traverseEither definitions outlines
  let members = IM.fromList (concat local)
      count = IM.size members
      names = concatMap (\(Trace _ ns _ _ _ _ _) -> ns) traces
      known = IM.fromList (mapIndexed (,) names)
      outside = IM.fromList (mapIndexed (\i (s,n) -> (count+i,(n,G.Bound (O.Link s)))) (zip remote remoteNames))
      inventory = IM.fromList (mapIndexed (,) layouts)
      target (_,i) = if i < count then do
          Member root _ _ _ _ <- item members i
          n <- item known i
          Right (i,n,root)
        else do
          (n,root) <- item outside i
          Right (i,n,root)
  ensure (length remote == length remoteNames && count == length names && count == length (concat local)) invalid
  sets <- traverseEither (traverseEither (item inventory)) vectors
  let environments = IM.fromList (mapIndexed (,) sets)
      join (pos,acc) (Index.Group _ v ps bs,(trace@(Trace owner ns _ _ _ _ _),row)) = do
        declarations <- item environments v
        supplied <- traverseEither target ps
        saved <- fields (length bs) row
        ensure (not (null ns) && length ns == length bs && length saved == length bs) invalid
        let get ((i,XName _ n),(name,labels)) = do
              original@(Member root text _ _ _) <- item members (pos + i)
              ensure (O.compareOwner (G.rootOwner root) owner == 0 && eqString name n &&
                      (eqString text "" || eqString text n)) invalid
              classes <- fields 65536 labels
              Right (original,classes)
        bound <- traverseEither get (zip (mapIndexed (,) bs) (zip ns saved))
        let ticket = Ticket trace declarations bound supplied
            next = pos + length bs
        seq next (seq ticket (Right (next,ticket : acc)))
  rows <- fields (length groups) labels
  ensure (length groups == length rows && length traces == length rows) invalid
  (total,rev) <- foldEither join (0,[]) (zip groups (zip traces rows))
  ensure (total == count) invalid
  Right (reverse rev)

replayChoice active@(Run _ _ _ classes) cursor scope slots contracts declarations group proof pending infer = do
  ReplayState waiting done <- stToIO (readSTArray cursor 0)
  case waiting of
    [] -> ioReturn (Left invalid)
    ticket@(Ticket (Trace _ ns saved _ queries@(Queries _ wildcard) _ previous) ds members ports) : rest -> do
      (digest,Queries _ uncertain,current) <- sealQueries classes proof (combine queries pending)
      if not (eqString group (groupKey ns) && eqString digest saved && wildcard == uncertain &&
              eqList sameClass previous current && eqList Equality.eqDataDecl declarations ds)
        then ioReturn infer
        else do
          let names xs = M.fromList compareString (map (\i -> (Source.declName scope i,i)) xs)
              allowed = names (append (Source.parameterIds slots) (Source.candidateIds slots))
              owned = names (Source.memberIds slots)
              key table n = case M.lookup compareString n table of
                Just i -> Right i
                Nothing -> Left invalid
              bind (n,(Member _ _ ty flag _,labels)) = do
                i <- key owned n
                Right (i,Source.SourceContract ty labels flag)
              parameter (j,n,_) = do
                i <- key allowed n
                _ <- Source.checkedBinding contracts i
                Right (j,i)
              select = do
                delta <- traverseEither bind (zip ns members)
                ensure (eqList (\i j -> Source.compareDecl i j == 0)
                        (sortBy Source.compareDecl (Source.memberIds slots))
                        (sortBy Source.compareDecl (map fst delta))) invalid
                params <- traverseEither parameter ports
                Right (delta,params)
          case select of
            Left e -> ioReturn (Left e)
            Right (delta,params) -> do
              let result = Played ticket (map fst delta) params
              seq result (stToIO (writeSTArray cursor 0 (ReplayState rest (result : done))))
              update (Just active) (\(Count calls checks kept trials) _ _ -> (Count calls checks (kept+1) trials,[],noQueries))
              ioReturn (Right (Forward delta))

-- Check the original ports at their new declaration IDs. The old index is
-- canonical only if every target, private ordinal and binder still agrees.
relayContracts run contracts locate played = do
  let index = IM.fromList (mapIndexed (,) (concatMap (\(Played _ ids _) -> ids) played))
      check (types,requests) (Played (Ticket (Trace owner _ _ _ _ uses _) _ members supply) ids parameters) = do
        let binding (i,(Member old _ ty protected _,classes)) = do
              now <- locate i
              c <- Source.checkedBinding contracts i
              ensure (G.compareRoot now old == 0 && Final.exact ty (Source.contractType c) &&
                      protected == Source.contractProtected c && eqList eqString classes (Source.contractClasses c)) invalid
              Right (now,i)
            argument (refs,table,asked) ((j,i),(_,_,before)) = do
              root <- locate i
              c <- Source.checkedBinding contracts i
              ensure (G.compareRoot root before == 0) invalid
              if j < IM.size index
                then do
                  k <- item index j
                  ensure (Source.compareDecl i k == 0) invalid
                else Right ()
              let ty = Source.contractType c
                  next = IM.insert j ty table
                  more = M.insert G.compareRoot root i refs
              case root of
                G.Program _ -> Left invalid
                G.Bound (O.Local local _) -> do
                  ensure (O.compareOwner local owner == 0) invalid
                  Right (more,next,asked)
                G.Bound (O.Link s) -> Right (more,next,(owner,s,ty,Source.contractProtected c) : asked)
        local <- Pair.need (traverseEither binding (zip ids members))
        (refs,next,asked) <- Pair.need (foldEither argument (M.fromList G.compareRoot local,types,requests) (zip parameters supply))
        let use table ref = do
              i <- case M.lookup G.compareRoot (G.Bound ref) refs of
                Nothing -> Pair.need (Left invalid)
                Just k -> ioReturn k
              case ref of
                O.Link s -> if O.compareOwner owner (O.origin s) == 0 then ioReturn table else do
                  c <- Pair.need (Source.checkedBinding contracts i)
                  (digest,_) <- scheme run (Source.checkedScope contracts) i c
                  let observation = Observation s digest (Source.contractProtected c) (Source.contractClasses c)
                  seq observation (ioReturn (M.insert O.compareSymbol s observation table))
                O.Local home _ -> do
                  Pair.need (ensure (O.compareOwner owner home == 0) invalid)
                  ioReturn table
        actual <- foldM use M.empty (concatMap (\(Member _ _ _ _ ps,_) -> ps) members)
        Pair.need (ensure (eqList sameObservation (map snd (M.toList actual)) uses) invalid)
        seq next (ioReturn (next,asked))
  foldM check (IM.empty,[]) played

-- An unchanged file can still bind a different declaration. Fingerprint
-- both resolved trees, including labels and local binder indices. A global
-- index belongs to just this run, so record the name and defining key.
-- Unsupported syntax uses the existing prepared query, in a separate domain.
data SyntaxSink = SyntaxSink !Int Source.DeclScope

syntaxList :: forall a. Int -> (a -> IO ()) -> [a] -> IO ()
syntaxList buf put values = do
  byteBufPutVarInt buf (length values)
  let loop xs = case xs of
        [] -> ioReturn ()
        x : rest -> put x >>= \_ -> loop rest
  loop values

syntaxText :: Int -> String -> IO ()
syntaxText buf text = do
  byteBufPutVarInt buf (stringUtf8Length text)
  byteBufPutUtf8 buf text

syntaxBinder buf (Binder i hint) = do
  byteBufPutVarInt buf (V.toInt i)
  syntaxText buf hint

syntaxGlobal (SyntaxSink buf scope) i = do
  syntaxText buf (Source.declStable scope i)
  syntaxText buf (Source.declName scope i)

syntaxRef sink@(SyntaxSink buf _) ref = case ref of
  LocalRef binder -> byteBufPutU8 buf 1 >>= \_ -> syntaxBinder buf binder
  LexicalRef label -> byteBufPutU8 buf 2 >>= \_ -> syntaxText buf label
  DeclRef i hint -> do
    byteBufPutU8 buf 3
    syntaxGlobal sink i
    syntaxText buf hint

syntaxPattern :: SyntaxSink -> SPattern -> IO ()
syntaxPattern sink@(SyntaxSink buf _) pattern =
  let text = syntaxText buf
      nested = syntaxPattern sink
      tag = byteBufPutU8 buf
      local entry = case entry of
        Just binder -> tag 1 >>= \_ -> syntaxBinder buf binder
        Nothing -> tag 0
   in case pattern of
        SLocalConstructorPattern n ps -> tag 1 >>= \_ -> text n >>= \_ -> syntaxList buf local ps
        SLocalVariablePattern b -> tag 2 >>= \_ -> syntaxBinder buf b
        SNestedPattern n ps -> tag 3 >>= \_ -> text n >>= \_ -> syntaxList buf nested ps
        SLocalAnnotatedPattern b ann -> tag 4 >>= \_ -> syntaxBinder buf b >>= \_ -> text (Q.encodeAnnotation ann)
        SLocalAsPattern b inner -> tag 5 >>= \_ -> syntaxBinder buf b >>= \_ -> nested inner
        SAsPattern n inner -> tag 6 >>= \_ -> text n >>= \_ -> nested inner
        SLazyPattern inner -> tag 7 >>= \_ -> nested inner
        SIndexedStringPattern source a b -> do
          tag 8
          text (Q.encodeSourceString source)
          syntaxRef sink a
          syntaxRef sink b
        SInfixPatternChain _ _ -> unsupportedSyntax
        SRecordPattern _ _ -> unsupportedSyntax
        _ -> tag 9 >>= \_ -> text (Q.encodePattern pattern)

unsupportedSyntax :: IO ()
unsupportedSyntax = Pair.need (Left "use general prepared syntax")

syntaxExpression :: SyntaxSink -> SExpr -> IO ()
syntaxExpression sink@(SyntaxSink buf _) expression =
  let tag = byteBufPutU8 buf
      natural = byteBufPutVarInt buf
      text = syntaxText buf
      local = syntaxBinder buf
      expr = syntaxExpression sink
      alt (SAlternative pat rhs) = syntaxPattern sink pat >>= \_ -> expr rhs
      equation (ps,rhs) = syntaxList buf (syntaxPattern sink) ps >>= \_ -> expr rhs
      value (key,mode,rhs) = do
        local key
        case mode of
          InferRecursive -> tag 0
          CheckRecursive ann -> tag 1 >>= \_ -> text (Q.encodeAnnotation ann)
        expr rhs
      candidate (role,ref) = text (Q.encodeRole role) >>= \_ -> syntaxRef sink ref
      caption a = text (Q.optional Q.encodeAnnotation a)
   in case expression of
        SLocalUse b -> tag 0 >>= \_ -> local b
        SGlobal i hint -> tag 1 >>= \_ -> syntaxGlobal sink i >>= \_ -> text hint
        SLocalLambda b a rhs -> tag 2 >>= \_ -> local b >>= \_ -> caption a >>= \_ -> expr rhs
        SLocalLet b v rhs -> tag 3 >>= \_ -> local b >>= \_ -> expr v >>= \_ -> expr rhs
        SApp a b -> tag 4 >>= \_ -> expr a >>= \_ -> expr b
        SConstructor n -> tag 5 >>= \_ -> text n
        SCase v alts -> tag 6 >>= \_ -> expr v >>= \_ -> syntaxList buf alt alts
        SIntLit n -> tag 7 >>= \_ -> text (showInt n)
        SBoolLit b -> tag 8 >>= \_ -> tag (if b then 1 else 0)
        SStringLit s -> tag 9 >>= \_ -> text s
        SDoubleLit d -> tag 10 >>= \_ -> text (showInt (doubleToBits d))
        SChecked ty rhs -> tag 11 >>= \_ -> text (Q.encodeType ty) >>= \_ -> expr rhs
        SSourceDefinition rhs -> tag 12 >>= \_ -> expr rhs
        SCallSite n (SourceSpan p m file a b c d) rhs -> do
          tag 13
          text n
          text p
          text m
          text file
          natural a
          natural b
          natural c
          natural d
          expr rhs
        SAnn rhs a -> tag 14 >>= \_ -> text (Q.encodeAnnotation a) >>= \_ -> expr rhs
        SSignature rhs a -> tag 15 >>= \_ -> text (Q.encodeAnnotation a) >>= \_ -> expr rhs
        SApplyDictionaries f ds -> tag 16 >>= \_ -> syntaxRef sink f >>= \_ -> syntaxList buf text ds
        SBindDictionaries ds rhs -> tag 17 >>= \_ -> syntaxList buf text ds >>= \_ -> expr rhs
        SDeclScope ids rhs -> tag 18 >>= \_ -> syntaxList buf (syntaxGlobal sink) ids >>= \_ -> expr rhs
        SWantedRefs n refs -> tag 19 >>= \_ -> text n >>= \_ -> syntaxList buf candidate refs
        SWantedScope n (CandidateEnvironment who refs) -> do
          tag 20
          text n
          text (showInt (scopeOwnerKey who))
          syntaxList buf candidate refs
        SGivenScope ds rhs -> tag 21 >>= \_ -> syntaxList buf text ds >>= \_ -> expr rhs
        SLocalRec values rhs -> tag 22 >>= \_ -> syntaxList buf value values >>= \_ -> expr rhs
        SVar n -> tag 23 >>= \_ -> text n
        SLam n a rhs -> tag 24 >>= \_ -> text n >>= \_ -> caption a >>= \_ -> expr rhs
        SLet n v rhs -> tag 25 >>= \_ -> text n >>= \_ -> expr v >>= \_ -> expr rhs
        SEquations rows -> tag 26 >>= \_ -> syntaxList buf equation rows
        SGuard a b c -> tag 27 >>= \_ -> expr a >>= \_ -> expr b >>= \_ -> expr c
        SGuardFail -> tag 28
        _ -> unsupportedSyntax

resolvedSyntax slots prepared general = do
  bytes <- Pair.attempt (do
    buf <- Reader.checked (newByteBufOrError 1024 16777216)
    catchIOError
      (do
        let sink = SyntaxSink buf (Source.slotScope slots)
            member (n,ann,body) = do
              syntaxText buf n
              syntaxText buf (Q.optional Q.encodeAnnotation ann)
              syntaxExpression sink body
            candidate _ (role,n,_) = Separate.pack [Q.encodeRole role,n]
        syntaxList buf member (Source.groupOriginal prepared)
        syntaxList buf member (Source.groupMembers prepared)
        syntaxList buf (syntaxText buf) (Q.sourceGroupMetadataWith id candidate prepared)
        Reader.checked (byteBufFinishOrError buf))
      (\err -> do
        byteBufAbort buf
        ioError err))
  case bytes of
    Right encoded -> do
      digest <- byteArrayDigest encoded
      ioReturn (Right ("B" ++ digest))
    Left _ -> general
