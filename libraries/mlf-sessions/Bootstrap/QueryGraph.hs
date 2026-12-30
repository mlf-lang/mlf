-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.QueryGraph
  ( module Bootstrap.QueryGraph,
    module Bootstrap.QuerySupport,
    encodeHashed,
    encodeHashedUsing,
    hashValue,
    hashValueUsing,
  )
where

import Bootstrap.ArtifactStorage (encodeHashed, encodeHashedUsing, hashValue, hashValueUsing)
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactStructure as A
import qualified Bootstrap.Bitstream as W
import qualified Bootstrap.Host as Host
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.Map as M
import Bootstrap.QuerySupport
import qualified Bootstrap.ST as ST
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as S
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

data QueryNode = QueryNode String String [(String, String)] (Maybe String)

data QueryStore = MemoryStore | DirectoryStore String

data Session
  = Session
      QueryStore
      String
      String
      (Map String QueryNode)
      (Map String QueryNode)
      (Map String ByteArray)

nodeKey (QueryNode k _ _ _) = k

nodeHash (QueryNode _ h _ _) = h

nodeReads (QueryNode _ _ reads _) = reads

nodePayload (QueryNode _ _ _ payload) = payload

edge node = (nodeKey node, nodeHash node)

currentNodes (Session _ _ _ _ nodes _) = nodes

payloadPath directory digest = directory ++ "/results/" ++ digest ++ ".mlfqr"

stagingPath directory digest = directory ++ "/staging/" ++ digest ++ ".mlfqr"

beginMemory :: String -> IO (Either String Session)
beginMemory configuration = ioReturn (Right (Session MemoryStore configuration "" M.empty M.empty M.empty))

makeDirectories path = Host.mkdirNative [path ++ "/results", path ++ "/generations", path ++ "/staging"]

-- Preflight an existing graph in full. Even an empty graph can be
-- read-only, or contain a broken link where a payload directory belongs.
prepareDirectories path = do
  existing <- directoryExists path
  if existing
    then makeDirectories path
    else do
      windows <- Host.isWindows
      failpoint <- getEnv "MLF_QUERY_FAILPOINT"
      if windows || not (eqString failpoint "")
        then makeDirectories path
        else Host.mkdirNative [path ++ "/generations"]

begin :: String -> String -> IO (Either String Session)
begin path configuration = do
  made <- prepareDirectories path
  if not made
    then ioReturn (Left "cannot create query graph directory")
    else openPrepared path configuration

-- Read CURRENT only after the caller has acquired the cache lock.
openPrepared :: String -> String -> IO (Either String Session)
openPrepared path configuration = do
  let empty = Session (DirectoryStore path) configuration "" M.empty M.empty M.empty
  pointer <- readValue (path ++ "/CURRENT") Nothing
  case pointer of
    Right graph -> case W.graphRoots graph of
      [root] -> case A.fromGraphText graph root of
        Right digest ->
          if validHash digest
            then do
              saved <- readValue (path ++ "/generations/" ++ digest ++ ".mlfqg") (Just digest)
              ioReturn
                ( Right
                    ( case saved of
                        Right graph -> case admitIndex configuration graph of
                          Right (nodes, canonical) ->
                            Session
                              (DirectoryStore path)
                              configuration
                              (if canonical then digest else "")
                              nodes
                              M.empty
                              M.empty
                          Left _ -> empty
                        Left _ -> empty
                    )
                )
            else ioReturn (Right empty)
        Left _ -> ioReturn (Right empty)
      _ -> ioReturn (Right empty)
    Left _ -> ioReturn (Right empty)

readValue path expected = do
  raw <- Storage.readRaw path
  decodeValue expected raw

-- A checked group can consume a result produced earlier in this session,
-- before a persistent generation is published.
readPayloadBytes (Session store _ _ _ _ pending) digest = case M.lookup compareString digest pending of
  Just bytes -> ioReturn (Right bytes)
  Nothing -> case store of
    MemoryStore -> ioReturn (Left "missing in-memory query result")
    DirectoryStore path -> Storage.readRaw (payloadPath path digest)

readPayloadValue session digest = do
  raw <- readPayloadBytes session digest
  decodeValue (Just digest) raw

decodeValue expected raw = case raw of
  Left e -> ioReturn (Left e)
  Right bytes -> do
    digest <- case expected of Nothing -> ioReturn ""; Just _ -> byteArrayDigest bytes
    if (case expected of Nothing -> True; Just wanted -> eqString digest wanted)
      then W.decodeGraph W.defaultLimits 6 bytes
      else ioReturn (Left "query graph checksum mismatch")

-- Inputs are refreshed by their authoritative providers before validation.
-- An old input with no current value means deletion, never an empty green leaf.
inputKey identity = key "Input" identity

isInput identity = case Separate.unpack identity of
  Right [kind, _] -> eqString kind "Input"
  _ -> True

validate wanted session = validateAt wanted S.empty [] session

-- A provider can select a different authority key while the old shared key
-- remains live for another group. Validate both the old dependencies and
-- the complete current read list before using the old inference result.
validateExpected wanted expected session = case validate wanted session of
  (Nothing, current) -> (Nothing, current)
  (Just node, current) ->
    ( if eqList
        (eqPair eqString eqString)
        expected
        (nodeReads node)
        then Just node
        else Nothing,
      current
    )

-- Restore old rows only after every observed dependency is current. A frame
-- retains the next read, so depth costs one heap frame per active query even
-- when multiple reads refer to the same dependency.
data ReadFrame = ReadFrame QueryNode String [(String, String)]

validateAt wanted visiting parents session@(Session _ _ _ old current _) =
  case M.lookup compareString wanted current of
    Just node -> validateReady node visiting parents session
    Nothing ->
      if S.member compareString wanted visiting || isInput wanted
        then (Nothing, session)
        else case M.lookup compareString wanted old of
          Nothing -> (Nothing, session)
          Just node ->
            validateReads
              node
              (nodeReads node)
              (S.insert compareString wanted visiting)
              parents
              session

validateReads node reads visiting parents session@(Session store config generation old current pending) = case reads of
  [] ->
    let wanted = nodeKey node
        remaining = S.delete compareString wanted visiting
        active = M.insert compareString wanted node current
     in seq remaining (seq active (validateReady node remaining parents (Session store config generation old active pending)))
  (wanted, expected) : rest -> validateAt wanted visiting (ReadFrame node expected rest : parents) session

validateReady node visiting parents session = case parents of
  [] -> (Just node, session)
  ReadFrame parent expected rest : outer ->
    if eqString (nodeHash node) expected
      then validateReads parent rest visiting outer session
      else (Nothing, session)

-- reads are accumulated by the provider in execution order. Hashes describe
-- values only: recomputing with different reads may still produce green data.
-- Retain the immutable encoding used by the hash, not its expanded W.Value.
-- Publication neither traverses the raw AST again nor encodes it a second time.
record = recordUsing W.defaultLimits

recordUsing limits wanted reads persist value session = do
  encoded <- encodeHashedUsing limits value
  ioReturn
    ( mapEither
        ( \(digest, bytes) ->
            recordDigest
              wanted
              reads
              (if persist then Just digest else Nothing)
              digest
              (if persist then Just bytes else Nothing)
              session
        )
        encoded
    )

recordDigest wanted reads location digest value (Session store config generation old current pending) =
  let fresh = QueryNode wanted digest reads location
      node = case M.lookup compareString wanted old of
        Just previous -> if sameNode previous fresh then previous else fresh
        Nothing -> fresh
      queued = case value of Nothing -> pending; Just payload -> M.insert compareString digest payload pending
   in (node, Session store config generation old (M.insert compareString (nodeKey node) node current) queued)

forget wanted (Session p c g old current queued) =
  Session
    p
    c
    g
    old
    (M.delete compareString wanted current)
    queued

-- Generation numbers are local to these four tables. A read must resolve
-- against its own generation before comparison to the new session's nodes.
data Address = Address Int String

bindingTag :: Int
bindingTag = 0

inputBindingTag :: Int
inputBindingTag = 415

preparedTag :: Int
preparedTag = 416

inventoryTag :: Int
inventoryTag = 417

scopeTag :: Int
scopeTag = 418

inferTag :: Int
inferTag = 419

finishTag :: Int
finishTag = 431

evidenceTag :: Int
evidenceTag = 432

datatypeTag :: Int
datatypeTag = 433

inputDatatypeTag :: Int
inputDatatypeTag = 434

emptyInventoryTag :: Int
emptyInventoryTag = 435

emptyScopeTag :: Int
emptyScopeTag = 436

validDigest digest payload =
  validHash digest && case payload of
    Nothing -> True
    Just hash -> eqString digest hash

addressId (Address _ identity) = identity

addressTag (Address tag _) = tag

isGroup tag = elem (\a b -> a == b) tag [preparedTag, inventoryTag, scopeTag, inferTag, finishTag]

canonicalFields text = Separate.unpackFields (Just "noncanonical query identity") text 0

parseAddress wanted = do
  fields <- canonicalFields wanted
  case fields of
    [kind, name] ->
      if eqString kind "Input"
        then do
          inner <- canonicalFields name
          case inner of
            [leaf, identity] ->
              if eqString leaf "Binding"
                then Right (Address inputBindingTag identity)
                else
                  if eqString leaf "Datatype"
                    then Right (Address inputDatatypeTag identity)
                    else
                      if eqString leaf "Prepared"
                        then Right (Address preparedTag identity)
                        else
                          if eqString leaf "ScopeInventory"
                            then Right (Address inventoryTag identity)
                            else
                              if eqString leaf "EmptyScopeInventory" && eqString identity ""
                                then Right (Address emptyInventoryTag "")
                                else Left "unknown input query kind"
            _ -> Left "invalid input query key"
        else
          if eqString kind "Binding"
            then Right (Address bindingTag name)
            else
              if eqString kind "Datatype"
                then Right (Address datatypeTag name)
                else
                  if eqString kind "Scope"
                    then Right (Address scopeTag name)
                    else
                      if eqString kind "EmptyScope" && eqString name ""
                        then Right (Address emptyScopeTag "")
                        else
                          if eqString kind "InferScc"
                            then Right (Address inferTag name)
                            else
                              if eqString kind "FinishScc"
                                then Right (Address finishTag name)
                                else
                                  if eqString kind "Evidence"
                                    then Right (Address evidenceTag name)
                                    else Left "unknown query kind"
    _ -> Left "invalid query key"

validMembers members =
  not (null members)
    && all (\name -> not (eqString name "")) members
    && length members
    == S.size (S.fromList compareString members)

membersOf identity = do
  members <- canonicalFields identity
  ensure (validMembers members) "invalid query group members"
  Right members

evidenceParts identity = do
  fields <- canonicalFields identity
  case fields of
    [group, site, goal] -> do
      ensure
        ( stringLength site
            > 0
            && stringLength site
            <= 19
            && (stringLength site < 19 || compareString site "9223372036854775807" <= 0)
            && Separate.digitEnd site 0
            == stringLength site
            && eqString (showInt (readInt site)) site
            && not (eqString goal "")
        )
        "invalid evidence descriptor"
      Right (group, readInt site, goal)
    _ -> Left "invalid evidence descriptor"

uniqueNames values = S.toList (S.fromList compareString values)

ranks names = M.fromDistinctAscList (zip names (range 0 (length names - 1)))

requireKey :: forall a. Map String a -> String -> Either String a
requireKey table identity = case M.lookup compareString identity table of
  Nothing -> Left "unknown snapshot identity"
  Just value -> Right value

encodeIndex config nodes = do
  references <- resolveClosure nodes
  let rows = M.elems nodes
  addresses <- traverseEither (compose parseAddress nodeKey) rows
  -- The wire tags are Ints. Monomorphic comparisons let the native row
  -- encoder share the four rank tables across descriptor lookups.
  let select pred = map addressId (filter (compose pred addressTag) addresses)
      evidence = uniqueNames (select (\tag -> eqInt tag evidenceTag))
      types = uniqueNames (select (\tag -> eqInt tag datatypeTag || eqInt tag inputDatatypeTag))
  requests <- traverseEither evidenceParts evidence
  let groups = uniqueNames (append (select isGroup) (map (\(g, _, _) -> g) requests))
  members <- traverseEither membersOf groups
  let declarations =
        uniqueNames
          ( append
              (select (\tag -> eqInt tag bindingTag || eqInt tag inputBindingTag))
              (concat members)
          )
      declIds = ranks declarations
      groupIds = ranks groups
      requestIds = ranks evidence
      typeIds = ranks types
      encodeAddress (Address tag name) =
        if eqInt tag emptyInventoryTag || eqInt tag emptyScopeTag
          then Right (W.VNode tag [])
          else do
            index <-
              requireKey
                ( if isGroup tag
                    then groupIds
                    else
                      if eqInt tag evidenceTag
                        then requestIds
                        else if eqInt tag datatypeTag || eqInt tag inputDatatypeTag then typeIds else declIds
                )
                name
            Right (if eqInt tag bindingTag then W.VInt index else W.VNode tag [W.VInt index])
      encodeGroup names = mapEither (A.toList W.VInt) (traverseEither (requireKey declIds) names)
      encodeEvidence (group, site, goal) =
        mapEither
          (\i -> W.VNode 414 [W.VInt i, W.VInt site, W.VText goal])
          (requireKey groupIds group)
  ensure (not (elem eqString "" declarations) && not (elem eqString "" types)) "empty snapshot identity"
  ensure (not (eqString config "")) "empty query graph configuration"
  traverseEither (checkIdentityBudget identityBudget) [declarations, groups, evidence, types, M.keys nodes]
  encodedGroups <- traverseEither encodeGroup members
  encodedEvidence <- traverseEither encodeEvidence requests
  keys <- traverseEither encodeAddress addresses
  -- The same checked rows are stored as columns. Counts delimit read lists;
  -- payload rows carry presence only because validDigest proves that the
  -- payload address equals that row's result hash. Read order is unchanged.
  let checkRowDigests pending = case pending of
        [] -> Right ()
        row : rest ->
          if validDigest (nodeHash row) (nodePayload row)
            then checkRowDigests rest
            else Left "invalid query graph digest"
  checkRowDigests rows
  let descriptors = V.fromList keys
      targets = concatMap (map (V.at descriptors)) references
      locations =
        mapMaybe
          ( \(index, row) -> case nodePayload row of
              Nothing -> Nothing
              Just _ -> Just index
          )
          (zip (range 0 (length rows - 1)) rows)
  Right
    ( W.VNode
        412
        [ W.VText "MLF-CRATE-QUERY-GRAPH-3",
          W.VText config,
          A.toList W.VText declarations,
          W.VNode 1 encodedGroups,
          W.VNode 1 encodedEvidence,
          A.toList W.VText types,
          W.VNode 1 keys,
          A.toList (compose W.VText nodeHash) rows,
          A.toList (compose W.VInt length) references,
          W.VNode 1 targets,
          A.toList W.VInt locations
        ]
    )

admitIndex configuration graph = do
  root <- case W.graphRoots graph of [r] -> Right r; _ -> Left "query graph root count"
  value <- W.lookupGraphNode graph root
  case value of
    W.GNode 412 [format, config, declarations, groups, evidence, types, keys, hashes, counts, targets, payloads] ->
      admitColumns configuration graph format config declarations groups evidence types keys hashes counts targets payloads
    _ -> Left "unsupported query graph index"

data SnapshotDeclaration = SnapshotDeclaration

data SnapshotGroup = SnapshotGroup

data SnapshotEvidence = SnapshotEvidence

data SnapshotDatatype = SnapshotDatatype

data SnapshotTables
  = SnapshotTables
      (V.IndexVec SnapshotDeclaration String)
      (V.IndexVec SnapshotGroup String)
      (V.IndexVec SnapshotEvidence String)
      (V.IndexVec SnapshotDatatype String)

slot :: forall d. V.IndexVec d String -> Int -> Either String String
slot table i =
  if i < 0 || i >= V.count table
    then Left "query snapshot slot out of bounds"
    else Right (V.at table (V.fromInt i))

-- The wire-work budget is checked by Bitstream before admission. Also cap
-- identity expansion through our own table references before joining text.
identityBudget = W.maxExpandedWork W.defaultLimits

chargeIdentity :: Int -> String -> Either String Int
chargeIdentity remaining name =
  let cost = stringLength name
   in if cost > 0 && cost <= remaining
        then Right (remaining - cost)
        else Left "query snapshot identity work limit exceeded"

checkIdentityBudget :: Int -> [String] -> Either String ()
checkIdentityBudget limit names = case names of
  [] -> Right ()
  name : rest -> case chargeIdentity limit name of
    Left message -> Left message
    Right next -> seq next (checkIdentityBudget next rest)

packLimited fields = do
  let fieldSize field = let n = stringLength field in n + stringLength (showInt n) + 1
  ensure
    (foldlStrict (\n field -> n + fieldSize field) 0 fields <= identityBudget)
    "query snapshot identity work limit exceeded"
  Right (Separate.pack fields)

decodeNameTable ::
  forall d.
  W.Graph ->
  Int ->
  (Int -> Either String String) ->
  Either String (V.IndexVec d String)
decodeNameTable graph list decode = case listAt graph list of
  Left message -> Left message
  Right entries ->
    let collect remaining seen names pending = case pending of
          [] -> Right (V.fromList (reverse names))
          entry : rest -> case decode entry of
            Left message -> Left message
            Right name -> case chargeIdentity remaining name of
              Left message -> Left message
              Right next ->
                if S.member compareString name seen
                  then Left "duplicate query snapshot identity"
                  else
                    let nextSeen = S.insert compareString name seen
                     in seq next (seq nextSeen (collect next nextSeen (name : names) rest))
     in collect identityBudget S.empty [] entries

groupAt graph declarations index = do
  members <- listAt graph index
  names <- traverseEither (\i -> bindEither (A.fromGraphInt graph i) (slot declarations)) members
  ensure (validMembers names) "invalid query group members"
  packLimited names

evidenceAt graph groups index = do
  node <- W.lookupGraphNode graph index
  case node of
    W.GNode 414 [g, s, t] -> do
      group <- bindEither (A.fromGraphInt graph g) (slot groups)
      site <- A.fromGraphInt graph s
      goal <- A.fromGraphText graph t
      ensure (site >= 0 && not (eqString goal "")) "invalid evidence descriptor"
      packLimited [group, showInt site, goal]
    _ -> Left "invalid evidence descriptor"

descriptorAt graph (SnapshotTables declarations groups evidence types) index = do
  node <- W.lookupGraphNode graph index
  let direct kind table n = bindEither (slot table n) (\name -> packLimited [kind, name])
      leaf kind table n = bindEither (direct kind table n) (\inner -> packLimited ["Input", inner])
  case node of
    W.GInt n -> direct "Binding" declarations n
    W.GNode tag [] ->
      if tag == emptyInventoryTag
        then Right (inputKey (key "EmptyScopeInventory" ""))
        else
          if tag == emptyScopeTag
            then Right (key "EmptyScope" "")
            else Left "unknown query snapshot kind"
    W.GNode tag [child] -> do
      n <- A.fromGraphInt graph child
      if tag == inputBindingTag
        then leaf "Binding" declarations n
        else
          if tag == preparedTag
            then leaf "Prepared" groups n
            else
              if tag == inventoryTag
                then leaf "ScopeInventory" groups n
                else
                  if tag == scopeTag
                    then direct "Scope" groups n
                    else
                      if tag == inferTag
                        then direct "InferScc" groups n
                        else
                          if tag == finishTag
                            then direct "FinishScc" groups n
                            else
                              if tag == evidenceTag
                                then direct "Evidence" evidence n
                                else
                                  if tag == datatypeTag
                                    then direct "Datatype" types n
                                    else
                                      if tag == inputDatatypeTag
                                        then leaf "Datatype" types n
                                        else Left "unknown query snapshot kind"
    _ -> Left "invalid query snapshot descriptor"

data StoredRow = StoredRow Int String String [Int] (Maybe String)

admitColumns configuration graph format config declarations groups evidence types keys hashes counts targets payloads = do
  f <- A.fromGraphText graph format
  c <- A.fromGraphText graph config
  ensure (eqString f "MLF-CRATE-QUERY-GRAPH-3" && not (eqString c "") && eqString c configuration) "query graph version mismatch"
  ds <- decodeNameTable graph declarations (A.fromGraphText graph)
  gs <- decodeNameTable graph groups (groupAt graph ds)
  es <- decodeNameTable graph evidence (evidenceAt graph gs)
  ts <- decodeNameTable graph types (A.fromGraphText graph)
  ks <- listAt graph keys
  hs <- listAt graph hashes
  cs <- listAt graph counts
  edges <- listAt graph targets
  ps <- bindEither (listAt graph payloads) (traverseEither (A.fromGraphInt graph))
  let count = length ks
  ensure (length hs == count && length cs == count) "query column lengths"
  validatePayloadRows count (0 - 1) ps
  rows <- columnRows graph (SnapshotTables ds gs es ts) ks hs cs edges (length edges) ps 0 identityBudget []
  restoreSnapshot rows

validatePayloadRows :: Int -> Int -> [Int] -> Either String ()
validatePayloadRows count previous rows = case rows of
  [] -> Right ()
  index : rest ->
    if index > previous && index < count
      then validatePayloadRows count index rest
      else Left "query payload row order/range"

takeColumnTargets :: Int -> [Int] -> [Int] -> Either String ([Int], [Int])
takeColumnTargets count targets reversed =
  if count == 0
    then Right (reverse reversed, targets)
    else case targets of
      [] -> Left "query read column length"
      target : rest -> takeColumnTargets (count - 1) rest (target : reversed)

columnRows graph tables keys hashes counts targets remaining payloads ordinal budget reversed = case keys of
  [] -> case hashes of
    [] -> case counts of
      [] ->
        if remaining == 0 && null targets && null payloads
          then Right (reverse reversed)
          else Left "query read column trailing targets"
      _ -> Left "query column lengths"
    _ -> Left "query column lengths"
  key : ks -> case hashes of
    hash : hs -> case counts of
      count : cs -> case descriptorAt graph tables key of
        Left message -> Left message
        Right wanted -> case chargeIdentity budget wanted of
          Left message -> Left message
          Right nextBudget -> case A.fromGraphText graph hash of
            Left message -> Left message
            Right digest ->
              if validHash digest
                then case A.fromGraphInt graph count of
                  Left message -> Left message
                  Right size ->
                    if size >= 0 && size <= remaining
                      then case takeColumnTargets size targets [] of
                        Left message -> Left message
                        Right (rowTargets, restTargets) ->
                          let nextRemaining = remaining - size
                              nextOrdinal = ordinal + 1
                           in seq
                                nextRemaining
                                ( seq
                                    nextOrdinal
                                    ( seq
                                        nextBudget
                                        ( case payloads of
                                            index : restPayloads ->
                                              if index == ordinal
                                                then
                                                  columnRows
                                                    graph
                                                    tables
                                                    ks
                                                    hs
                                                    cs
                                                    restTargets
                                                    nextRemaining
                                                    restPayloads
                                                    nextOrdinal
                                                    nextBudget
                                                    (StoredRow key wanted digest rowTargets (Just digest) : reversed)
                                                else
                                                  columnRows
                                                    graph
                                                    tables
                                                    ks
                                                    hs
                                                    cs
                                                    restTargets
                                                    nextRemaining
                                                    payloads
                                                    nextOrdinal
                                                    nextBudget
                                                    (StoredRow key wanted digest rowTargets Nothing : reversed)
                                            [] ->
                                              columnRows
                                                graph
                                                tables
                                                ks
                                                hs
                                                cs
                                                restTargets
                                                nextRemaining
                                                []
                                                nextOrdinal
                                                nextBudget
                                                (StoredRow key wanted digest rowTargets Nothing : reversed)
                                        )
                                    )
                                )
                      else Left "query read column length"
                else Left "invalid query graph digest"
      [] -> Left "query column lengths"
    [] -> Left "query column lengths"

restoreSnapshot rows = do
  -- Each descriptor supplies its checked identity, digest and row number
  -- together. Keep those ordinals for cycle validation rather than resolving
  -- the same edges a second time by expanded name.
  let index i (StoredRow k name digest _ _) = (k, ((name, digest), V.fromInt i))
      byDescriptor = IM.fromList (mapIndexed index rows)
      restore (StoredRow _ name digest edges payload) =
        let collect pending reads resolved = case pending of
              [] -> Right (QueryNode name digest (reverse reads) payload, reverse resolved)
              key : rest -> case IM.lookup key byDescriptor of
                Nothing -> Left "unpublished query dependency"
                Just (edge, target) -> collect rest (edge : reads) (target : resolved)
         in collect edges [] []
  restored <- traverseEither restore rows
  let nodes = map fst restored
      names = map nodeKey nodes
      table = M.fromList compareString (zip names nodes)
  ensure (length names == M.size table) "duplicate query node"
  validateResolvedReads (map snd restored)
  Right (table, eqList eqString names (M.keys table))

listAt graph index = do
  value <- W.lookupGraphNode graph index
  case value of { W.GNode 1 entries -> Right entries; _ -> Left "expected query graph list" }

-- An admitted, canonically ordered generation is already a checked DAG.
-- Equality covers the full wire row (including read order and location).
-- Reuse its content address only if every row matches. Results still pass
-- the same staging and retained-payload checks on every publication.
sameNode left right =
  eqString (nodeKey left) (nodeKey right)
    && eqString (nodeHash left) (nodeHash right)
    && eqList (eqPair eqString eqString) (nodeReads left) (nodeReads right)
    && eqMaybe eqString (nodePayload left) (nodePayload right)

publication config previous old nodes =
  if not (eqString previous "")
    && M.size old
    == M.size nodes
    && eqList sameNode (M.elems old) (M.elems nodes)
    then ioReturn (Right Nothing)
    else case encodeIndex config nodes of
      Left e -> ioReturn (Left e)
      Right index -> do
        encoded <- encodeHashed index
        ioReturn (mapEither Just encoded)

publish (Session MemoryStore _ _ _ _ _) = ioReturn (Right False)
publish (Session (DirectoryStore path) config previous old nodes pending) = do
  failpoint <- getEnv "MLF_QUERY_FAILPOINT"
  if eqString failpoint "before-results"
    then ioReturn (Left "query publication interrupted before results")
    else do
      encoded <- publication config previous old nodes
      case encoded of
        Left e -> ioReturn (Left e)
        Right generation -> do
          written <- publishValues failpoint path (M.toList pending)
          closure <- case written of
            Left e -> ioReturn (Left e)
            Right _ -> verifyPayloadsWithPending path pending S.empty (M.elems nodes)
          case closure of
            Left e -> ioReturn (Left e)
            Right _ -> case generation of
              Nothing -> ioReturn (Right False)
              Just (digest, bytes) ->
                if eqString digest previous
                  then ioReturn (Right False)
                  else
                    if eqString failpoint "before-index"
                      then ioReturn (Left "query publication interrupted before index")
                      else do
                        saved <- Storage.writeRawAtomic (path ++ "/generations/" ++ digest ++ ".mlfqg") bytes
                        case saved of
                          Left e -> ioReturn (Left e)
                          Right _ ->
                            if eqString failpoint "before-current"
                              then ioReturn (Left "query publication interrupted before current")
                              else do
                                switched <- Storage.writeAtomic 6 (path ++ "/CURRENT") [W.VText digest]
                                ioReturn (mapEither (\_ -> True) switched)

-- Staging starts only at the caller's successful crate-output boundary.
-- Every result still enters results/ by same-filesystem rename. A partial
-- batch is unreachable until CURRENT switches; existing good results stay put.
publishValues failpoint directory values = do
  ready <- directoryExists (directory ++ "/results")
  if ready
    then publishBatches failpoint directory values
    else do
      staged <- directoryExists (directory ++ "/staging")
      windows <- Host.isWindows
      if staged || windows || null values || not (eqString failpoint "")
        then publishBatches failpoint directory values
        else publishInitial directory values

publishInitial directory values = do
  made <- Host.mkdirNative [directory ++ "/staging"]
  if not made
    then ioReturn (Left "cannot create query graph directory")
    else do
      saved <- stageInitial directory values
      case saved of
        Left e -> ioReturn (Left e)
        Right _ -> do
          err <- Host.renameNative (directory ++ "/staging") (directory ++ "/results")
          if eqString err ""
            then do
              restored <- Host.mkdirNative [directory ++ "/staging"]
              if restored then ioReturn (Right ()) else ioReturn (Left "cannot create query graph directory")
            else publishBatches "" directory values

-- Under the store lock we created staging/ for this publication alone.
-- No older payload can be part of the directory rename. A later retry
-- sees the surviving staging/ and goes through the per-file checks.
stageInitial directory values = case values of
  [] -> ioReturn (Right ())
  (digest, bytes) : rest -> do
    saved <- Storage.writeRaw (stagingPath directory digest) bytes
    case saved of
      Left e -> ioReturn (Left e)
      Right _ -> stageInitial directory rest

publishBatches failpoint directory values = do
  made <- makeDirectories directory
  if made
    then moveStagedValues failpoint directory values
    else ioReturn (Left "cannot create query graph directory")

moveStagedValues failpoint directory values = do
  staged <- stageValues directory values []
  case staged of
    Left e -> ioReturn (Left e)
    Right paths ->
      if eqString failpoint "after-result-staging"
        then ioReturn (Left "query publication interrupted after result staging")
        else moveResults failpoint directory paths

stageValues directory values staged = case values of
  [] -> ioReturn (Right (reverse staged))
  (digest, bytes) : rest -> do
    let path = payloadPath directory digest
    actual <- existingHash path
    if eqString actual digest
      then stageValues directory rest staged
      else do
        -- mv into results/ must not silently treat a corrupt entry as a directory.
        isDirectory <- directoryExists path
        if isDirectory
          then ioReturn (Left "query result destination is a directory")
          else do
            let destination = stagingPath directory digest
            saved <- Storage.writeRaw destination bytes
            case saved of
              Left e -> ioReturn (Left e)
              Right _ ->
                stageValues
                  directory
                  rest
                  (("staging/" ++ digest ++ ".mlfqr", "results/" ++ digest ++ ".mlfqr") : staged)

-- Bound both argument count and worst-case UTF-8 bytes. Even an unusually
-- long first path forms a one-file batch, so the split always makes progress.
moveBatch remaining count paths = case paths of
  [] -> ([], [])
  path : rest ->
    let cost = 4 * (stringLength (fst path) + stringLength (snd path) + 2)
     in if count == 0 || (count < 64 && cost > remaining)
          then ([], paths)
          else
            let next = moveBatch (remaining - cost) (count - 1) rest
             in (path : fst next, snd next)

moveResults :: String -> String -> [(String, String)] -> IO (Either String ())
moveResults failpoint directory paths = case paths of
  [] -> ioReturn (Right ())
  _ -> do
    let batch = moveBatch 32768 64 paths
    ok <- Host.renameBatchNative directory (fst batch)
    if not ok
      then ioReturn (Left "cannot publish query result batch")
      else
        if eqString failpoint "after-result-batch"
          then ioReturn (Left "query publication interrupted after a result batch")
          else moveResults failpoint directory (snd batch)

data QueryId = QueryId

-- Resolve and check each recorded version before cycle detection. Dense
-- ordinals follow the old lexical root order and never enter the index file.
validateClosure nodes = mapEither (\_ -> ()) (resolveClosure nodes)

resolveQueryReads :: Map String QueryNode -> Either String [[V.Index QueryId]]
resolveQueryReads nodes =
  let ordered = M.elems nodes
      bindings =
        M.fromDistinctAscList
          ( zipWith
              ( \entry n ->
                  (fst entry, (V.fromInt n, nodeHash (snd entry)))
              )
              (M.toList nodes)
              (range 0 (M.size nodes - 1))
          )
      resolve (key, digest) = case M.lookup compareString key bindings of
        Nothing -> Left "unpublished query dependency"
        Just (i, actual) ->
          if eqString digest actual
            then Right i
            else Left "query publication has stale dependency version"
   in traverseEither (\node -> traverseEither resolve (nodeReads node)) ordered

resolveClosure nodes = do
  rows <- resolveQueryReads nodes
  validateResolvedReads rows
  Right rows

validateResolvedReads :: [[V.Index QueryId]] -> Either String ()
validateResolvedReads rows =
  let edges = V.fromList rows
   in runST
        ( stBind
            (V.fixedFilled (V.count edges) Unseen)
            ( \marks ->
                visit edges marks (V.indices edges) []
            )
        )

-- Roots and reads are already bounded by the row and edge inventories. Keep
-- a cursor into the siblings of each active vertex instead of recursing down
-- the path. Each vertex is expanded once, including shared diamond tails.
data Colour = Unseen | Visiting | Done

visit ::
  forall s.
  V.IndexVec QueryId [V.Index QueryId] ->
  V.FixedBuilder s QueryId Colour ->
  [V.Index QueryId] ->
  [(V.Index QueryId, [V.Index QueryId])] ->
  ST s (Either String ())
visit rows marks pending parents = case pending of
  [] -> case parents of
    [] -> ST.pureE ()
    (finished, siblings) : outer ->
      stBind
        (V.fixedSet marks finished Done)
        (\_ -> visit rows marks siblings outer)
  i : siblings ->
    stBind
      (V.fixedGet marks i)
      ( \colour -> case colour of
          Done -> visit rows marks siblings parents
          Visiting -> ST.failE "cyclic query graph"
          Unseen ->
            stBind
              (V.fixedSet marks i Visiting)
              (\_ -> visit rows marks (V.at rows i) ((i, siblings) : parents))
      )

verifyPayloadsWithPending :: String -> Map String ByteArray -> Set String -> [QueryNode] -> IO (Either String ())
verifyPayloadsWithPending directory pending checked nodes = case nodes of
  [] -> ioReturn (Right ())
  node : rest -> case nodePayload node of
    Nothing -> verifyPayloadsWithPending directory pending checked rest
    Just digest ->
      if M.member compareString digest pending || S.member compareString digest checked
        then verifyPayloadsWithPending directory pending checked rest
        else do
          actual <- existingHash (payloadPath directory digest)
          if eqString actual digest
            then
              let nextChecked = S.insert compareString digest checked
               in seq nextChecked (verifyPayloadsWithPending directory pending nextChecked rest)
            else ioReturn (Left "query publication has a missing/corrupt retained result")

verifyPayloadsAfter :: String -> Set String -> [QueryNode] -> IO (Either String ())
verifyPayloadsAfter directory checked nodes = verifyPayloadsWithPending directory M.empty checked nodes
