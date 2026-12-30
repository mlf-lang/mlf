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

import qualified Bootstrap.ArtifactFinal as Final
import qualified Bootstrap.ArtifactGroups as G
import qualified Bootstrap.ArtifactIndex as Index
import qualified Bootstrap.ArtifactOwners as O
import qualified Bootstrap.ArtifactPair as Pair
import qualified Bootstrap.Crate as Crate
import qualified Bootstrap.CrateQuery as Q
import qualified Bootstrap.Dependency as Dependency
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

data Witness = Witness String [[String]]
data Slot = Slot String Witness Open.Fragment [(String,Bool,Bool)]
data Plan = Fresh | Edit (Set String) [G.Root] Pair.Indexed Bool

-- Preserve the exact sequence of original value groups. A group cannot
-- straddle two owners, including two members of an import cycle.
align dirty imports encoded (object,roots,flags,fragments) repinned = do
  let (Index.Index before _ _ _ _,_) = Pair.indexParts object
      match = eqPair eqString (eqList (eqPair eqString Equality.eqSelection))
  ensure (eqList match before imports && length roots == length flags) invalid
  (_,components) <- topology imports
  let affected names = any (\who -> Set.member compareString who dirty) names
      changed = Set.fromList compareString (concatMap id (filter affected components))
      owners = M.fromList compareString (zip (map fst imports) (map fst imports))
      local (root,(name,protected)) =
        let private = case root of
              G.Bound (O.Local _ _) -> True
              _ -> False
         in (G.rootOwner root,(name,protected,private))
      consume left acc xs = case xs of
        [] -> Right (reverse acc,left)
        _ : rest -> case left of
          [] -> Left invalid
          x : more -> consume more (x : acc) rest
      link acc members groups keys = case (groups,keys) of
        ([],[]) -> if null members then Right (reverse acc) else Left invalid
        (fragment : more,row : rest) -> do
          (items,remaining) <- consume members [] (Open.bindings fragment)
          case items of
            (O.Owner _ who,_) : _ -> do
              ensure (M.member compareString who owners && all (\(O.Owner _ x,_) -> eqString who x) items) invalid
              values <- fields 2 row
              case values of
                [proof,table] -> do
                  entries <- fields (length items) table
                  classes <- traverseEither (fields 65536) entries
                  ensure (length classes == length items && Q.validSourceContextDigest proof) invalid
                  let slot = Slot who (Witness proof classes) fragment (map snd items)
                  link (slot : acc) remaining more rest
                _ -> Left invalid
            [] -> Left invalid
        _ -> Left invalid
  ensure (Set.size changed > 0 && Set.size changed < length imports) invalid
  rows <- fields (length fragments) encoded
  slots <- link [] (map local (zip roots flags)) fragments rows
  Right (Edit changed roots object repinned,slots)

-- Trials rejected on this invocation are run by the ordinary checker.
-- Only the final, previously accepted route can return a restored group.
data Count = Count !Int !Int !Int !Int
data Progress = Progress [Slot] [String] Count [String] (Set (V.Index Declaration))
data Run = Run Plan (STArray IOWorld Progress)
data Choice = Infer String | Reuse String Open.Fragment [(V.Index Declaration,Source.SourceContract)] [V.Index Declaration]

empty = Count 0 0 0 0

begin (plan,slots) = do
  state <- stToIO (newSTArray 1 (Progress slots [] empty [] Set.empty))
  ioReturn (Run plan state)

count (Run _ state) = do
  Progress _ _ totals _ _ <- stToIO (readSTArray state 0)
  ioReturn totals

mark run event = case run of
  Nothing -> ioReturn ()
  Just (Run _ state) -> do
    Progress slots out totals path changedTypes <- stToIO (readSTArray state 0)
    stToIO (writeSTArray state 0 (Progress slots out totals (event : path) changedTypes))

called run = case run of
  Nothing -> ioReturn ()
  Just (Run _ state) -> do
    Progress slots out (Count calls checked reused rejected) path changedTypes <- stToIO (readSTArray state 0)
    stToIO (writeSTArray state 0 (Progress slots out (Count (calls + 1) checked reused rejected) path changedTypes))

rejected run = case run of
  Nothing -> ioReturn ()
  Just (Run _ state) -> do
    Progress slots out (Count calls checked reused trials) path changedTypes <- stToIO (readSTArray state 0)
    stToIO (writeSTArray state 0 (Progress slots out (Count calls checked reused (trials + 1)) path changedTypes))

-- Bind the real ordered slot keys as well as the indexed preparation.
-- In particular an unselected evidence candidate need not occur in the
-- term, and its resolved key cannot be replaced by a display name.
guardFields slots prepared contracts = do
  let scope = Source.slotScope slots
      keys ids = Separate.pack (map (Source.declName scope) ids)
      (candidates,protected) = Source.groupEvidenceCandidates prepared
      candidate (role,name,_) = Q.encodeCandidate (role,name)
      label (name,rows) = Separate.pack [name,Separate.pack (map (\(a,b,c) -> Separate.pack [a,b,c]) rows)]
      mutual = case Source.groupMutualEvidence prepared of
        Nothing -> ""
        Just (Source.MutualEvidence groups _ _) -> Separate.pack (map label groups)
      inventory ids values = do
        ensure (length ids == length values) invalid
        let check (i,(name,ty)) = do
              c <- Source.checkedBinding contracts i
              ensure (eqString (Source.declName scope i) name && Final.exact ty (Source.contractType c)) invalid
              Right (Separate.pack [name,Separate.pack (Source.contractClasses c),Q.boolean (Source.contractProtected c)])
        mapEither Separate.pack (traverseEither check (zip ids values))
  params <- inventory (Source.parameterIds slots) (Source.groupBindings prepared)
  evidence <- inventory (Source.candidateIds slots) (Source.groupCandidateBindings prepared)
  Right [keys (Source.memberIds slots),params,evidence,Separate.pack (map candidate candidates),Separate.pack protected,mutual]

choose run route newtypes slots prepared contracts declarations syntax = case run of
  Nothing -> ioReturn (Right (Infer ""))
  Just (Run plan state) -> do
    version <- syntax
    Progress slotsLeft _ _ path changedTypes <- stToIO (readSTArray state 0)
    case (version,guardFields slots prepared contracts) of
      (Right key,Right details) -> do
        proof <- Q.sourceInputHash (Separate.pack (route : Separate.pack path : key : Separate.pack (Set.toList newtypes) : details))
        mark run proof
        ioReturn (case (plan,slotsLeft) of
          (Edit changed _ _ _,Slot who (Witness saved classes) fragment flags : _) ->
            if Set.member compareString who changed || not (eqString proof saved) then Right (Infer proof)
              else do
                -- Include unused parameters and candidates that did not
                -- supply evidence. Neither is recoverable from the RHS.
                let unchanged i = Set.notMember Source.compareDecl i changedTypes
                ensure (all unchanged (Source.parameterIds slots) && all unchanged (Source.candidateIds slots)) invalid
                ensure (eqList Equality.eqDataDecl declarations (Open.declarations (Open.context fragment))) invalid
                owned <- Source.ownedFragmentBindings slots fragment
                ids <- Source.finalParameterIds slots contracts fragment
                let bind ((i,ty),((name,protected,_),labels)) = do
                      ensure (eqString name (Source.declName (Source.slotScope slots) i)) invalid
                      Right (i,Source.SourceContract ty labels protected)
                    check (i,(_,ty)) = do
                      c <- Source.checkedBinding contracts i
                      ensure (Final.exact ty (Source.contractType c)) invalid
                delta <- traverseEither bind (zip owned (zip flags classes))
                ensure (length delta == length owned && length ids == length (Open.parameters fragment)) invalid
                _ <- traverseEither check (zip ids (Open.parameters fragment))
                Right (Reuse proof fragment delta ids)
          _ -> Right (Infer proof))
      _ -> case plan of
        -- Building a reuse witness must never reject a fresh compilation.
        -- An empty proof disables edits against this generation.
        Fresh -> do
          mark run ""
          ioReturn (Right (Infer ""))
        Edit _ _ _ _ -> ioReturn (Left invalid)

-- A freshly inferred private type can change. Record the current
-- declaration ID before any consumer can run. The final root sequence
-- must still match, including the owner, role and private ordinal.
accept run proof scope delta restored = case run of
  Nothing -> ioReturn (Right ())
  Just (Run plan state) -> do
    Progress slots out (Count calls checks reuses trials) _ changedTypes <- stToIO (readSTArray state 0)
    let labels = map (compose Source.contractClasses snd) delta
        row = Separate.pack [proof,Separate.pack (map Separate.pack labels)]
        compareOne seen ((i,c),((name,protected,private),(_,ty))) = do
          ensure (eqString (Source.declName scope i) name && Source.contractProtected c == protected) invalid
          if Final.exact ty (Source.contractType c) then Right seen else do
            ensure (private && not restored) invalid
            Right (Set.insert Source.compareDecl i seen)
        advance = case (plan,slots) of
          (Fresh,_) -> Right ([],changedTypes)
          (Edit changed _ _ _,Slot who (Witness _ expected) old flags : rest) -> do
            ensure (restored /= Set.member compareString who changed &&
                    eqList (eqList eqString) labels expected && length delta == length flags) invalid
            seen <- foldEither compareOne changedTypes (zip delta (zip flags (Open.bindings old)))
            Right (rest,seen)
          _ -> Left invalid
        next = if restored then Count calls checks (reuses + 1) trials else Count calls (checks + 1) reuses trials
    case advance of
      Left e -> ioReturn (Left e)
      Right (more,seen) -> do
        seq seen (seq row (stToIO (writeSTArray state 0 (Progress more (row : out) next [] seen))))
        ioReturn (Right ())

finish (Run plan state) inputs projection = do
  Progress slots out totals _ _ <- stToIO (readSTArray state 0)
  let complete = case plan of
        Fresh -> True
        Edit _ roots _ _ -> null slots && eqList (\a b -> G.compareRoot a b == 0)
          roots (map (\(G.Body root _ _ _) -> root) (Final.bodies projection))
      receipt = Separate.pack [Separate.pack (map stamp inputs),Separate.pack (reverse out)]
  ioReturn (if complete then Right (receipt,totals) else Left invalid)

stable (Run plan _) budget ci co = case plan of
  Fresh -> ioReturn True
  Edit changed _ object _ -> Pair.sameBlocks object (\who -> Set.notMember compareString who changed) budget ci co

data Decision = Whole Bool | Built String Plan Count Count

report identity imports admitted decision = do
  (edges,groups) <- topology imports
  let owners = map fst edges
  ensure (eqList eqString (sortBy compareString admitted) (sortBy compareString owners)) "checked module coverage"
  let headName names = case names of
        [] -> ""
        first : _ -> first
      memberships = M.fromList compareString (concatMap (\names -> map (\name -> (name,headName names)) names) groups)
      checked name = case decision of
        Whole _ -> False
        Built _ Fresh _ _ -> True
        Built _ (Edit changed _ _ _) _ _ -> Set.member compareString name changed
      checks = length (filter checked owners)
      work (Count calls accepted reused rejected) = concatStringList
        [ "{\"inference_calls\":",showInt calls,",\"accepted\":",showInt accepted,
          ",\"reused\":",showInt reused,",\"rejected_trials\":",showInt rejected,"}" ]
      (reason,exact,extra) = case decision of
        Whole replaced -> (if replaced then "resealed" else "exact",not replaced,"")
        Built message plan totals discarded ->
          let more = case plan of
                Edit _ _ _ pins -> if pins then "true" else "false"
                Fresh -> "false"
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