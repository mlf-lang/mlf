-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Bootstrap.CrateGraph where

import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactStructure as A
import qualified Bootstrap.Bitstream as W
import qualified Bootstrap.Classes as Classes
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateQuery as Q
import qualified Bootstrap.Data as D
import qualified Bootstrap.Dependency as Dependency
import qualified Bootstrap.Desugar as Desugar
import qualified Bootstrap.Evidence as Evidence
import qualified Bootstrap.EvidenceBoundary as Boundary
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.InferenceUnit as Inference
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.ModuleCut as Cut
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.Primitive as Primitive
import qualified Bootstrap.QueryGraph as G
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as Set
import qualified Bootstrap.SourceEquality as E
import qualified Bootstrap.SourceInference as Source
import Bootstrap.Std
import qualified Bootstrap.Surface as Surface
import Bootstrap.Types
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Type as T
import MLF.Primitive

data ContractHash = ContractHash W.Value String

data ContractHashTable = ContractHashTable !Int !(IntMap [ContractHash])

emptyContractHashTable :: ContractHashTable
emptyContractHashTable = ContractHashTable 0 IM.empty

-- Inventory and Scope each pin the empty value separately. The other
-- slots are the two most recently used nonempty values, newest first.
data RebuiltMemo = RebuiltMemo !(Maybe RebuiltHash) !(Maybe RebuiltHash) !(Maybe RebuiltHash)

emptyRebuiltMemo :: RebuiltMemo
emptyRebuiltMemo = RebuiltMemo Nothing Nothing Nothing

data ReadsDigestEntry = ReadsDigestEntry !String !Int ![(String, String)] !EvidenceReadsMode

data EvidenceBatchBucket
  = EvidenceBatchBucket
      !EvidenceReadsMode
      ![(String, String)]
      ![Boundary.Candidate]
      ![(XName, XName)]
      !(IntMap [StoredEvidence])
      !Int

data EvidenceTable
  = EvidenceTable
      !Int
      ![EvidenceBatchBucket]
      ![ReadsDigestEntry]

emptyEvidenceTable :: EvidenceTable
emptyEvidenceTable = EvidenceTable 0 [] []

data InferenceCaches
  = InferenceCaches
      Open.DeclarationInventory
      Open.ParameterInventory
      (Map String Open.Environment)
      (Map String Open.Fragment)
      (Map String (String, ByteArray))
      ContractHashTable
      (Maybe LoweredSyntax)
      EvidenceTable
      (Maybe String)
      (IntMap G.QueryNode)

data State
  = State
      G.Session
      Source.CheckedContracts
      InferenceCaches
      [(String, Open.Fragment, [V.Index Declaration])]
      Int
      Int
      [Q.GroupResult]
      (Maybe IntArray)

data DirectCaches
  = DirectCaches
      !Open.DeclarationInventory
      !Open.ParameterInventory
      !IntSet
      !(Map [String] Open.Environment)

data DirectState
  = DirectState
      !Source.CheckedContracts
      !DirectCaches
      [((String, Open.Fragment, [V.Index Declaration]), [V.Index Declaration])]
      !Int
      (Maybe IntArray)

data DirectResult
  = DirectResult
      [((String, Open.Fragment, [V.Index Declaration]), [V.Index Declaration])]
      Source.CheckedContracts
      !Int
      (Maybe IntArray)

data DirectCheckedStep
  = DirectReplayOrdinary
  | DirectRefinedSteps [([V.Index Declaration], Source.CheckedContracts -> Either String Source.PreparedGroup)]
  | DirectCheckedStep DirectState
  | DirectForward [V.Index Declaration] DirectState

-- This bounded memo belongs to one compilation. A template is an abstract,
-- already checked implementation, not a saved result for a declaration ID.
-- The key includes current datatype-node hashes, closed dependency schemes,
-- and a deliberately small resolved source grammar. No generalizer is
-- replaced: the first occurrence still uses ordinary MLF inference.
templateExpression = templateExpressionIn IM.empty

templateExpressionIn = templateExpressionFor False

templateExpressionFor indexed locals globals names depth expression =
  let descend = templateExpressionFor indexed
      child = descend locals globals names depth
      variable slot = Right (Q.node "variable" [showInt slot])
      lambda scope name body =
        mapEither
          (\text -> Q.node "lambda" [text])
          (descend locals scope (M.insert compareString name depth names) (depth + 1) body)
   in case expression of
        SLocalUse (Binder i _) -> case IM.lookup (V.toInt i) locals of
          Just slot -> variable slot
          Nothing -> Left "template has an unknown local reference"
        SLocalLambda (Binder i _) Nothing body ->
          mapEither
            (\text -> Q.node "lambda" [text])
            (descend (IM.insert (V.toInt i) depth locals) globals names (depth + 1) body)
        SGlobal identity _ -> case M.lookup compareInt (V.toInt identity) globals of
          Just slot -> variable slot
          Nothing -> Left "template has an unknown declaration reference"
        SVar name -> case M.lookup compareString name names of
          Just slot -> variable slot
          Nothing -> Left "template needs resolved external references"
        SDeclScope [identity] (SLam _ Nothing body) -> do
          ensure (not (M.member compareInt (V.toInt identity) globals)) "template binder identity is already in scope"
          mapEither
            (\text -> Q.node "lambda" [text])
            (descend locals (M.insert compareInt (V.toInt identity) depth globals) names (depth + 1) body)
        -- Reattachment renames the owner and parameters only. A lexical
        -- evidence binder would keep the first implementation's XAbs hint.
        SLam name Nothing body ->
          if indexed then Left "template has a lexical lambda" else lambda globals name body
        SApp function argument -> do
          f <- child function
          a <- child argument
          Right (Q.node "application" [f, a])
        SChecked ty body -> do
          _ <- Inference.monomorphicType ty
          value <- child body
          Right (Q.node "checked" [Q.encodeType ty, value])
        SPrimitive _ -> Right (Q.encodeExpression expression)
        SIntLit _ -> Right (Q.encodeExpression expression)
        SBoolLit _ -> Right (Q.encodeExpression expression)
        SStringLit _ -> Right (Q.encodeExpression expression)
        _ -> Left "expression is outside the inference-template grammar"

inferenceTemplateKey = inferenceTemplateKeyFor False

inferenceTemplateKeyFor indexed context parameters members = case members of
  [(owner, (_, annotation, body))] -> do
    signature <- case annotation of
      Nothing -> do
        ensure (not (null parameters)) "unsigned template needs a dependency"
        Right Nothing
      Just written -> do
        ensure (not (null parameters)) "signed template needs a dependency"
        _ <- Inference.monomorphicAnnotation written
        Right (Just (Q.encodeAnnotation written))
    let ids = map (compose V.toInt (\(i, _, _) -> i)) parameters
        globals = M.fromList compareInt (zip ids (range 0 (length ids - 1)))
        names = map (\(_, name, _) -> name) parameters
    ensure
      (M.size globals == length parameters && M.size (M.fromList compareString (zip names ids)) == length parameters)
      "duplicate template parameter"
    ensure (not (M.member compareInt (V.toInt owner) globals)) "template imports its own owner"
    _ <- foldM Inference.mergeExternal M.empty (map (\(_, name, ty) -> (name, ty)) parameters)
    source <- templateExpressionFor indexed IM.empty globals M.empty (length parameters) body
    let fields = [context, Q.list (\(_, _, ty) -> Q.encodeXType (Separate.normalType ty)) parameters, source]
    Right
      ( case signature of
          Nothing -> Q.node "checked-inference-template-1" fields
          Just written -> Q.node "checked-signed-inference-template-1" (written : fields)
      )
  _ -> Left "template requires one nonrecursive definition"

attachInferenceTemplate declarations parameters members template = case (members, Open.bindings template) of
  ([(_, (name, annotation, _))], [(owner, expected)]) -> do
    case annotation of
      Nothing -> Right ()
      Just written -> do
        declared <- Inference.monomorphicAnnotation written
        ensure (T.alphaEq declared expected) "template declaration signature mismatch"
    let old = Open.parameters template
    ensure
      ( eqList
          (\a b -> eqString (Q.encodeDatatype a) (Q.encodeDatatype b))
          declarations
          (Open.declarations (Open.context template))
      )
      "template datatype environment mismatch"
    ensure
      (length old == length parameters && all (\((_, a), (_, _, b)) -> T.alphaEq a b) (zip old parameters))
      "template dependency scheme mismatch"
    let names = M.fromList compareInt ((X.nameId owner, name) : zipWith (\(n, _) (_, hint, _) -> (X.nameId n, hint)) old parameters)
    ensure (M.size names == length parameters + 1) "template identities overlap"
    let checked = Open.withNameHints names template
    ensure
      ( case Open.bindings checked of
          [(n, ty)] -> eqString name (X.nameHint n) && T.alphaEq expected ty
          _ -> False
      )
      "template changed its exported type"
    Right checked
  _ -> Left "template ownership mismatch"

compileIndexedMemo context templates group parameters declarations members =
  compileIndexedMemoWithKey
    (inferenceTemplateKeyFor True context parameters members)
    templates
    group
    parameters
    declarations
    members

compileIndexedMemoWithKey = compileIndexedMemoUsing Inference.compileOpenGroupIndexed

compileIndexedMemoUsing compile key templates group parameters declarations members = do
  let reused = do
        identity <- key
        template <- case M.lookup compareString identity templates of
          Just value -> Right value
          Nothing -> Left "no checked inference template"
        attachInferenceTemplate declarations parameters members template
  case reused of
    Right fragment -> Right (fragment, templates)
    Left _ -> do
      fragment <- compile group parameters declarations members
      let ordered =
            eqList
              eqString
              (map (compose X.nameHint fst) (Open.parameters fragment))
              (map (\(_, name, _) -> name) parameters)
          next = case key of
            Right identity -> if ordered && M.size templates < 64 then M.insert compareString identity fragment templates else templates
            Left _ -> templates
      Right (fragment, next)

-- A template's private disk payload uses local parameter/owner names. The
-- declaration-specific source key and read edges remain in the query graph.
-- Its full structural key binds the payload to the resolved source grammar,
-- dependency schemes and datatype versions. Loading authenticates the saved
-- checked fragment and permits only consistent hint changes after matching
-- the current parameter schemes and declaration; explicit audit also checks
-- the renamed proof semantically.
data TemplateInfo
  = TemplateInfo
      String
      [(V.Index Declaration, String, XType)]
      [(V.Index Declaration, (String, Maybe SAnnotation, SExpr))]
      [(V.Index Declaration, String, XType)]
      [(V.Index Declaration, (String, Maybe SAnnotation, SExpr))]

-- Limit speculative template construction per declaration. A larger body
-- still goes through ordinary checked inference and its own raw query.
templateNodesLeft remaining expression =
  if remaining <= 0
    then 0
    else
      let next = remaining - 1
       in case expression of
            SApp f a -> templateNodesLeft (templateNodesLeft next f) a
            SDeclScope _ body -> templateNodesLeft next body
            SLocalLambda _ _ body -> templateNodesLeft next body
            SLam _ _ body -> templateNodesLeft next body
            SBindDictionaries names body -> templateNodesLeft (remaining - length names) body
            SChecked _ body -> templateNodesLeft next body
            _ -> next

retainedTemplateKey context parameters members = do
  case members of
    [(_, (_, _, body))] -> ensure (templateNodesLeft 257 body > 0) "inference template exceeds the retained node budget"
    _ -> Left "template requires one nonrecursive definition"
  identity <- inferenceTemplateKeyFor True context parameters members
  ensure (stringUtf8Length identity <= 65536) "inference template exceeds the retained key budget"
  Right identity

templateInfo context slots prepared =
  templateInfoFor
    context
    (Source.indexedMembers slots prepared)
    (Source.expectedParameters slots prepared)

templateInfoFor context indexed parameters = do
  members <- indexed
  identity <- retainedTemplateKey context parameters members
  let canonicalParameters =
        zipWith
          ( \index (i, _, ty) ->
              (i, "templateParameter" ++ showInt index, Separate.normalType ty)
          )
          (range 0 (length parameters - 1))
          parameters
  case members of
    [(owner, (_, annotation, body))] ->
      Right
        ( TemplateInfo
            identity
            parameters
            members
            canonicalParameters
            [(owner, ("templateOwner", annotation, body))]
        )
    _ -> Left "template ownership mismatch"

templateReferences :: String -> [(String, String)]
templateReferences identity = [("checked-inference-template-1", identity)]

templateValue declarations info fragment = case info of
  TemplateInfo identity _ _ parameters members -> do
    renamed <- attachInferenceTemplate declarations parameters members fragment
    canonical <- Source.canonicalCheckedOpen renamed
    Right (rawValue (templateReferences identity) "template" canonical)

rawReadsVersion :: String
rawReadsVersion = "MLF-RawReads-v1"

rawReadsDigestKey :: String
rawReadsDigestKey = Open.rawReadsDigestKey

rawReadsFramingLimit :: Int
rawReadsFramingLimit = W.maxBytes W.defaultLimits / 4

data RawReadsMode
  = RawReadsDigest !String
  | RawReadsLegacy

rawReadsFields :: [(String, String)] -> [String]
rawReadsFields refs =
  rawReadsVersion : showInt (length refs) : flattenReadPairs refs []

hashRawReadsWith :: Int -> [(String, String)] -> IO (Either String RawReadsMode)
hashRawReadsWith limit refs =
  case refs of
    [] -> ioReturn (Right RawReadsLegacy)
    [_] -> ioReturn (Right RawReadsLegacy)
    _ ->
      let fields = rawReadsFields refs
       in case framedSize limit 0 fields of
            Nothing -> ioReturn (Right RawReadsLegacy)
            Just _ -> do
              hashed <- hashTextFields fields
              ioReturn (mapEither RawReadsDigest hashed)

hashRawReads :: [(String, String)] -> IO (Either String RawReadsMode)
hashRawReads = hashRawReadsWith rawReadsFramingLimit

rawPayloadRefs :: RawReadsMode -> [(String, String)] -> [(String, String)]
rawPayloadRefs mode refs = case mode of
  RawReadsDigest digest -> [(rawReadsDigestKey, digest)]
  RawReadsLegacy -> refs

rawExpectedDigest :: RawReadsMode -> Maybe String
rawExpectedDigest mode = case mode of
  RawReadsDigest digest -> Just digest
  RawReadsLegacy -> Nothing

checkedRawHash info declarations references group fragment = case info of
  Left _ -> do
    hashedMode <- hashRawReads references
    case hashedMode of
      Left e -> ioReturn (Left e)
      Right mode ->
        G.hashValueUsing W.indexedTextLimits (checkedRawValue (rawPayloadRefs mode references) group fragment)
  Right template -> case templateValue declarations template fragment of
    Left e -> ioReturn (Left e)
    Right value -> G.hashValueUsing W.indexedTextLimits value

recordRaw info declarations cached wanted reads references group fragment session =
  case info of
    Left _ -> do
      hashedMode <- hashRawReads references
      case hashedMode of
        Left e -> ioReturn (Left e)
        Right mode -> do
          recorded <- G.recordUsing W.indexedTextLimits wanted reads True (checkedRawValue (rawPayloadRefs mode references) group fragment) session
          ioReturn (mapEither (\entry -> (entry, cached)) recorded)
    Right template@(TemplateInfo identity _ _ _ _) -> do
      encoded <- case M.lookup compareString identity cached of
        Just payload -> ioReturn (Right payload)
        Nothing -> case templateValue declarations template fragment of
          Left e -> ioReturn (Left e)
          Right value -> G.encodeHashedUsing W.indexedTextLimits value
      ioReturn
        ( mapEither
            ( \payload ->
                let digest = fst payload
                    bytes = snd payload
                    next = if M.size cached < 64 then M.insert compareString identity payload cached else cached
                 in (G.recordDigest wanted reads (Just digest) digest (Just bytes) session, next)
            )
            encoded
        )

loadRaw info declarations readBytes digest references group env slots prepared owners names =
  case info of
    Left _ -> do
      hashedMode <- hashRawReads references
      case hashedMode of
        Left e -> ioReturn (Left e)
        Right mode ->
          Open.decodeTrustedIdsWithModeFrom
            (rawExpectedDigest mode)
            readBytes
            digest
            references
            "raw"
            group
            env
            (Source.expectedParameters slots prepared)
            (zip owners names)
    Right (TemplateInfo identity parameters members canonicalParameters canonicalMembers) -> do
      loaded <-
        Open.decodeTrustedIdsFrom
          readBytes
          digest
          (templateReferences identity)
          "raw"
          "template"
          env
          canonicalParameters
          (map (\(i, (name, _, _)) -> (i, name)) canonicalMembers)
      ioReturn
        ( do
            template <- loaded
            renamed <- attachInferenceTemplate declarations parameters members template
            canonical <- Source.canonicalCheckedOpen renamed
            Source.validatePreparedOpen slots prepared canonical
            Right canonical
        )

-- A template reloads with normalized parameter schemes. Rechecking an
-- application can therefore renumber quantifiers in its result. Validate the
-- saved bindings and first uses against the independent check, but keep the
-- local IDs committed by the raw SHA for finish and publication.
auditRaw :: Open.Fragment -> Either String Open.Fragment
auditRaw fragment = do
  checked <- Open.audit fragment
  let sameType a b =
        A.sameEncodedXType a b
          || (T.alphaEq a b && A.sameEncodedXType (Separate.normalType a) (Separate.normalType b))
  ensure
    (eqList (eqPair sameEvidenceName sameType) (Open.bindings checked) (Open.bindings fragment))
    "open fragment binding audit mismatch"
  ensure
    (eqList sameEvidenceName (Open.usedParameters checked) (Open.usedParameters fragment))
    "open fragment use audit mismatch"
  Right fragment

bindingKey scope i = G.key "Binding" (Source.declStable scope i)

-- In-memory SCC queries use the full ordered member list. Packing its
-- stable definitions is the boundary to the generation and receipt formats.
data GroupQuery = PreparedQuery | ScopeInventoryQuery | ScopeQuery | InferQuery | FinishQuery

groupQueryKind :: GroupQuery -> String
groupQueryKind kind = case kind of
  PreparedQuery -> "Prepared"
  ScopeInventoryQuery -> "ScopeInventory"
  ScopeQuery -> "Scope"
  InferQuery -> "InferScc"
  FinishQuery -> "FinishScc"

groupIdentity slots = Separate.pack (map (Source.declStable (Source.slotScope slots)) (Source.memberIds slots))

groupKey kind slots = G.key (groupQueryKind kind) (groupIdentity slots)

datatypeKey name = G.key "Datatype" name

contractValue contract =
  W.VNode
    420
    [ A.toStoredXType (Separate.normalType (Source.contractType contract)),
      A.toList A.toText (Source.contractClasses contract),
      A.toBool (Source.contractProtected contract)
    ]

-- Each input is refreshed once from current source/checked metadata. Derived
-- nodes have explicit edges back to that authority, including empty scopes.
input identity value session = G.record (G.inputKey identity) [] False value session

recordInput identity value session = do
  encoded <- G.encodeHashed value
  ioReturn
    ( mapEither
        ( \(digest, _) ->
            let leaf = G.recordDigest (G.inputKey identity) [] Nothing digest Nothing session
             in G.recordDigest identity [G.edge (fst leaf)] Nothing digest Nothing (snd leaf)
        )
        encoded
    )

-- Collect ordered reads while refreshing each provider. A current node
-- already describes the exact dependency used by this group. Retaining it
-- avoids rebuilding its framed key and searching the session a second time.
demandDatatypes newtypes values session =
  let collect active reversed remaining = case remaining of
        [] -> ioReturn (Right (reverse reversed, active))
        value : rest ->
          let key = datatypeKey (D.datatypeName value)
           in case M.lookup compareString key (G.currentNodes active) of
                Just node -> collect active (node : reversed) rest
                Nothing -> do
                  recorded <- recordInput key (datatypeInputValue newtypes value) active
                  case recorded of
                    Left e -> ioReturn (Left e)
                    Right (node, next) -> collect next (node : reversed) rest
   in collect session [] values

-- A missing local producer can never be replaced by an input leaf.
-- Only the immutable initial inventory may supply an imported contract.
demandBindingsIndexed scope initial declNodes paramInv ids session =
  let collect active nodes params reversed remaining = case remaining of
        [] -> ioReturn (Right (reverse reversed, nodes, params, active))
        identity : rest ->
          let slotId = V.toInt identity
           in case IM.lookup slotId nodes of
                Just node -> collect active nodes params (node : reversed) rest
                Nothing ->
                  let key = bindingKey scope identity
                   in case M.lookup compareString key (G.currentNodes active) of
                        Just node ->
                          let nextNodes = IM.insert slotId node nodes
                              nextParams = case M.lookup Source.compareDecl identity initial of
                                Just contract -> Open.insertParameterInventory (Source.declName scope identity) (Source.contractType contract) params
                                Nothing -> params
                           in seq nextNodes (seq nextParams (collect active nextNodes nextParams (node : reversed) rest))
                        Nothing -> case M.lookup Source.compareDecl identity initial of
                          Nothing -> ioReturn (Left "query dependency is not available")
                          Just contract -> do
                            recorded <- recordInput key (contractValue contract) active
                            case recorded of
                              Left e -> ioReturn (Left e)
                              Right (node, next) ->
                                let nextNodes = IM.insert slotId node nodes
                                    nextParams = Open.insertParameterInventory (Source.declName scope identity) (Source.contractType contract) params
                                 in seq nextNodes (seq nextParams (collect next nextNodes nextParams (node : reversed) rest))
   in collect session declNodes paramInv [] ids

demandInputsIndexed newtypes scope initial declNodes paramInv slots declarations session = do
  candidates <- demandBindingsIndexed scope initial declNodes paramInv (Source.candidateIds slots) session
  case candidates of
    Left e -> ioReturn (Left e)
    Right (candidateNodes, nodes1, params1, first) -> do
      parameters <- demandBindingsIndexed scope initial nodes1 params1 (Source.parameterIds slots) first
      case parameters of
        Left e -> ioReturn (Left e)
        Right (bindingNodes, nodes2, params2, second) -> do
          datatypes <- demandDatatypes newtypes declarations second
          ioReturn (mapEither (\(dataNodes, ready) -> (candidateNodes, bindingNodes, dataNodes, nodes2, params2, ready)) datatypes)

datatypeInputValue newtypes declaration =
  let base = Open.declarationValue declaration
      isNewtype =
        not (Set.null newtypes)
          && case D.datatypeConstructors declaration of
            [ctor] -> Set.member compareString (D.constructorName ctor) newtypes
            _ -> False
   in if isNewtype then W.VNode 428 [base] else base

candidateMetadata protected (role, name, _) =
  Q.node
    "candidate"
    [Q.encodeRole role, name, Q.boolean (elem eqString name protected)]

candidateMetadataSet protectedSet (role, name, _) =
  Q.node
    "candidate"
    [Q.encodeRole role, name, Q.boolean (Set.member compareString name protectedSet)]

-- One preceding finite syntax pair, never a declaration identity or a
-- checked result. SourceKey retains exact encoded leaves, including double
-- bits, annotations, roles and spans. Current definition identities and
-- metadata are supplied separately for every Prepared input.
-- Keep one previous normalized lowered group per compilation. Original syntax
-- carries changing source locations and is always encoded afresh. A hit must
-- preserve every encoded field, including IEEE bits; declaration identities
-- and current authority metadata are never supplied by this memo.
-- Bound retained key nodes/scalars/depth and final text on each miss.
data LoweredSyntax = LoweredSyntax [(String, Maybe SAnnotation, SExpr)] String

samePreparedMembers = eqList (E.eqTriple eqString (eqMaybe E.eqSAnnotation) E.eqPreparedSExprBits)

boundedPreparedKey :: Int -> Int -> Int -> Q.SourceKey -> Maybe (Int, Int)
boundedPreparedKey = boundedPreparedKeyWith False

boundedPreparedKeyWith :: Bool -> Int -> Int -> Int -> Q.SourceKey -> Maybe (Int, Int)
boundedPreparedKeyWith inlineScope depth nodes scalars key =
  if depth > 32 || nodes <= 0
    then Nothing
    else case key of
      Q.KeyText text ->
        let size = stringLength text
         in if size > scalars
              then Nothing
              else
                let n1 = nodes - 1
                    s1 = scalars - size
                 in seq n1 (seq s1 (Just (n1, s1)))
      Q.KeyFields fields ->
        let n1 = nodes - 1
         in seq n1 (boundedPreparedFieldsWith inlineScope (depth + 1) n1 scalars fields)
      -- The cache counts each scalar in a packed header separately.
      -- Keep this short-circuiting even when only the cache is demanded.
      Q.KeyForm texts fields ->
        boundedPreparedKeyWith inlineScope depth nodes scalars (Q.KeyFields (append (map Q.KeyText texts) fields))
      Q.KeyOwnedScope _ _ _ -> Nothing
      Q.KeyScope candidates ->
        if inlineScope
          then
            let n1 = nodes - 1
             in seq n1 (boundedInlineScope (depth + 1) n1 scalars candidates)
          else Nothing

boundedPreparedFields :: Int -> Int -> Int -> [Q.SourceKey] -> Maybe (Int, Int)
boundedPreparedFields = boundedPreparedFieldsWith False

boundedPreparedFieldsWith :: Bool -> Int -> Int -> Int -> [Q.SourceKey] -> Maybe (Int, Int)
boundedPreparedFieldsWith inlineScope depth nodes scalars fields = case fields of
  [] -> Just (nodes, scalars)
  field : rest -> case boundedPreparedKeyWith inlineScope depth nodes scalars field of
    Nothing -> Nothing
    Just (more, remaining) -> boundedPreparedFieldsWith inlineScope depth more remaining rest

boundedInlineScope :: Int -> Int -> Int -> [(EvidenceRole, String)] -> Maybe (Int, Int)
boundedInlineScope depth nodes scalars candidates = case candidates of
  [] -> Just (nodes, scalars)
  row : rest ->
    if depth > 32 || nodes <= 0
      then Nothing
      else
        let size = stringLength (Q.encodeCandidate row)
         in if size > scalars
              then Nothing
              else
                let n1 = nodes - 1
                    s1 = scalars - size
                 in seq n1 (seq s1 (boundedInlineScope depth n1 s1 rest))

smallPreparedKey :: Q.SourceKey -> Bool
smallPreparedKey key = case boundedPreparedKey 1 256 16384 key of
  Nothing -> False
  Just _ -> True

smallInlinePreparedKey :: Q.SourceKey -> Bool
smallInlinePreparedKey key = case boundedPreparedKeyWith True 1 256 16384 key of
  Nothing -> False
  Just _ -> True

preparedLocation fuel body =
  if fuel <= 0
    then Nothing
    else case body of
      SCallSite _ span _ -> Just span
      SLocalLambda _ _ e -> preparedLocation (fuel - 1) e
      SLam _ _ e -> preparedLocation (fuel - 1) e
      SBindDictionaries names e -> preparedLocation (fuel - length names) e
      SApp f _ -> preparedLocation (fuel - 1) f
      -- A constructor can head a large tree without a recorded call site.
      -- An empty origin still preserves each foreign span in full.
      SConstructor _ -> Just (SourceSpan "" "" "" 0 0 0 0)
      SDeclScope _ e -> preparedLocation (fuel - 1) e
      SChecked _ e -> preparedLocation (fuel - 1) e
      _ -> Nothing

-- A large lambda or left application spine may reach its first location
-- well beyond the short probe. Find the file origin in the raw tree,
-- where this walk can share the syntax instead of canonicalizing it.
filePreparedOrigin raw =
  let find fuel tasks =
        if fuel == 0
          then Nothing
          else case tasks of
            [] -> Nothing
            term : rest ->
              let next = fuel - 1
               in case term of
                    SCallSite _ span _ -> Just span
                    SLocalLambda _ _ body -> find next (body : rest)
                    SLam _ _ body -> find next (body : rest)
                    SApp f a -> find next (a : f : rest)
                    SDeclScope _ body -> find next (body : rest)
                    SChecked _ body -> find next (body : rest)
                    SSourceDefinition body -> find next (body : rest)
                    _ -> find next rest
   in case find (4096 :: Int) [raw] of
        Just span -> span
        Nothing -> SourceSpan "" "" "" 0 0 0 0

-- A large application tree can repeat one file origin at every reference.
-- P3 writes a preorder tree with delta coordinates and a bounded spelling
-- table. P4 also pools constructor names. P5 records the difference
-- between successive signed integer literals. Every version keeps the
-- ordinary encoding of syntax outside these tables in an x leaf.
-- Debit the old wire size as we go. For each admitted subtree its child's
-- decimal length and colon fit in nine bytes. An oversized original still
-- enters the ordinary planner and receives the same limit diagnostic.
compactOrigin original fallback lowered names metadata = case original of
  [(name, annotation, body)] ->
    if templateNodesLeft 257 body > 0
      then fallback
      else case preparedLocation 64 body of
        Nothing -> fallback
        Just span@(SourceSpan pkg mod file _ _ _ _) ->
          let limit = preparedFieldLimit
              annotated = Q.optional Q.encodeAnnotation annotation
              originBytes = stringUtf8Length (Q.node "source-span" [pkg, mod, file])
              prefix = Separate.pack [pkg, mod, file, name, annotated]
              restFits =
                compactPreparedLimits
                  && fitsPreparedFields 250 (limit - stringUtf8Length preparedVersion) (lowered : append names metadata)
              start = limit - 18 - stringUtf8Length (Q.node "member" [name, annotated])
           in if restFits
                then case packedOrigin span originBytes start body prefix of
                  Nothing -> fallback
                  Just text -> if stringUtf8Length text <= limit then text else fallback
                else fallback
  _ -> fallback

-- Both fields can use a compact spelling only when their ordinary form
-- is within the public writer's resource limits.
preparedFieldLimit :: Int
preparedFieldLimit = 16777216

compactPreparedLimits =
  let limits = W.defaultLimits
   in smallRebuiltLimits limits
        && W.maxBytes limits
        >= 67108864
        && W.maxSymbolBytes limits
        >= preparedFieldLimit
        && W.maxTotalSymbolBytes limits
        >= 33554432
        && W.maxExpandedWork limits
        >= 33554688

remainingPreparedBytes slots budget fields =
  if budget < 0
    then Nothing
    else case fields of
      [] -> Just budget
      field : rest ->
        if slots <= 0
          then Nothing
          else remainingPreparedBytes (slots - 1) (budget - stringUtf8Length field) rest

fitsPreparedFields slots budget fields = case remainingPreparedBytes slots budget fields of
  Just _ -> True
  Nothing -> False

-- Frame each member subtree once. The inline evidence scope preserves the
-- ordinary field spelling used by the prepared-declaration fingerprint.
preparedSyntax = preparedSyntaxReading False

preparedSyntaxReading projected previous original lowered =
  let first = Q.preparedKeyField preparedFieldLimit (Q.keyList (Q.memberKeyWith projected Q.KeyScope) original)
      fresh =
        let key = Q.keyList (Q.memberKeyWith projected Q.KeyScope) lowered
            small = smallInlinePreparedKey key
            second = Q.preparedKeyField preparedFieldLimit key
            cached =
              if small && stringLength second <= 65536
                then seq second (Just (LoweredSyntax lowered second))
                else Nothing
         in (first, second, cached)
   in case previous of
        Just (LoweredSyntax old second) ->
          if samePreparedMembers old lowered then (first, second, previous) else fresh
        Nothing -> fresh

preparedValue slots prepared = fst (preparedValueCached Nothing slots prepared)

preparedValueCached = preparedWith preparedTree

preparedVersion :: String
preparedVersion = "prepared-declarations-1"

preparedTree names original lowered metadata =
  W.VNode
    421
    [W.VText preparedVersion, A.toList A.toText names, W.VText original, W.VText lowered, A.toList A.toText metadata]

-- A lowered field can be reconstructed from a single original by dropping
-- call sites in applications and lambdas, and optionally restoring one
-- checked type. All other leaves keep their complete ordinary encoding.
matchedLower = matchLowerSites False

matchLowerSites keep original lowered =
  let child = matchLowerSites keep
   in case original of
        SCallSite name span body ->
          if keep
            then case lowered of
              SCallSite other location inner -> eqString name other && E.eqSourceSpan span location && child body inner
              _ -> False
            else child body lowered
        SLocalLambda (Binder i name) ann body -> case lowered of
          SLocalLambda (Binder j other) annotation inner ->
            V.toInt i
              == V.toInt j
              && eqString name other
              && eqMaybe E.eqSAnnotation ann annotation
              && child body inner
          _ -> False
        SLocalLet (Binder i name) rhs body -> case lowered of
          SLocalLet (Binder j other) value inner ->
            V.toInt i
              == V.toInt j
              && eqString name other
              && matchLowerSites True rhs value
              && matchLowerSites True body inner
          _ -> False
        SLocalUse (Binder i _) -> case lowered of
          SLocalUse (Binder j _) -> V.toInt i == V.toInt j
          _ -> False
        SApp a b -> case lowered of SApp c d -> child a c && child b d; _ -> False
        SLam name ann body -> case lowered of
          SLam other annotation inner ->
            eqString name other && eqMaybe E.eqSAnnotation ann annotation && child body inner
          _ -> False
        SCase value arms -> case lowered of
          SCase other branches ->
            let same (SAlternative p rhs) (SAlternative q next) =
                  E.eqSPattern p q && matchLowerSites True rhs next
             in matchLowerSites True value other && eqList same arms branches
          _ -> False
        _ -> E.eqPreparedSExprBits original lowered

-- Signed coordinates wrap in the same 64-bit domain as SourceSpan. The
-- low six bits of each ASCII code are data; bit six marks a following group.
-- For the common same-line span just two small differences are emitted.
coordinateAlphabet :: V.IndexVec Int String
coordinateAlphabet = V.fromList (map stringFromCode (range 0 127))

coordinateChunks number chunks =
  let unsigned value rest =
        let next = unsignedShiftRInt value 6
            digit = andInt value 63
            char i = V.at coordinateAlphabet (V.fromInt i)
         in if next == 0
              then char digit : rest
              else unsigned next (char (orInt digit 64) : rest)
   in unsigned (xorInt (shiftLInt number 1) (shiftRInt number 63)) chunks

-- Charge an upper bound on the ordinary framed decimal coordinate.
positionBytes :: Int -> Int
positionBytes n =
  if n < 0
    then 23
    else
      if n < 10
        then 3
        else
          if n < 100
            then 4
            else
              if n < 1000
                then 5
                else
                  if n < 10000
                    then 6
                    else
                      if n < 100000
                        then 7
                        else if n < 1000000 then 8 else 23

-- The first 64 spellings are defined by a length-framed literal, in order
-- of first use. Later uses occupy one ASCII scalar. After the table fills,
-- every unregistered spelling remains a literal. Retain the ordinary framed
-- byte length alongside the code for admission of the original field.
positionSymbol spelling names = case M.lookup compareString spelling names of
  Just (code, bytes) -> (code, bytes, names)
  Nothing ->
    let framed = Separate.pack [spelling]
        bytes = stringUtf8Length framed
        literal = V.at coordinateAlphabet (V.fromInt 127) ++ framed
        count = M.size names
        table =
          if count < 64
            then
              M.insert
                compareString
                spelling
                (V.at coordinateAlphabet (V.fromInt count), bytes)
                names
            else names
     in (literal, bytes, table)

-- The same preorder writer accepts raw declarations or canonical syntax.
-- Application children and source wrappers stay in their parent's scope.
-- Save a continuation only where the projection changes, at binders or
-- forms delegated to the general canonicalizer.
data OriginScope
  = WrittenOrigin
  | SourceOrigin
      (V.Index Declaration -> V.Index Declaration)
      (Map String String)
      Int
      (Map String String)
      Int

data PreparedConstructor = PreparedConstructor Int String String String

data CachedLocation = CachedLocation String | CachedLocationLeaf String String String Int String String

locationFragment cached = case cached of
  CachedLocation site -> site
  CachedLocationLeaf site _ _ _ _ _ -> site

-- Stream fixed-arity nodes and framed names for simple resolved source.
-- Other annotations, scopes and source origins use the general encoder.
simplePackedOrigin scope origin bytes budget input header =
  if evidenceExpression isStackType input then Nothing else simplePackedFile False scope origin bytes budget input header

simplePackedFile = simplePackedFileWithDepth False False

simplePackedFileFor = simplePackedFileWithDepth True

simplePackedFileWithDepth strict indexed derived scope origin originBytes budget input header = case (scope, origin) of
  (SourceOrigin rank globals initialDepth _ _, SourceSpan pkg mod file _ _ _ _) ->
    let digit n = V.at coordinateAlphabet (V.fromInt n)
        emitNumber n rest =
          let push value tail =
                let next = unsignedShiftRInt value 6; part = andInt value 63
                 in if next == 0
                      then digit part : tail
                      else push next (digit (orInt part 64) : tail)
           in push (xorInt (shiftLInt n 1) (shiftRInt n 63)) rest
        emitText value rest = value : emitNumber (stringLength value) rest
        walk nodes left tasks reversed line column =
          if left < 0 || nodes < 0
            then Nothing
            else case tasks of
              [] -> Just (concatStringList ("P6" : header : reverse reversed))
              (term, locals@(bound, slots), depth) : rest ->
                let step cost fields pending = walk (nodes - 1) (left - cost) pending fields line column
                    next body = (body, locals, depth) : rest
                    lambda scope body =
                      step
                        (32 + Storage.v2IntLength depth)
                        ("l" : reversed)
                        ((body, scope, depth + 1) : rest)
                    use index = step 32 (emitNumber index ("b" : reversed)) rest
                    named tag value =
                      step
                        (20 + stringUtf8Length value)
                        (emitText value (tag : reversed))
                        rest
                 in case term of
                      SApp f a -> step 25 ("a" : reversed) ((f, locals, depth) : next a)
                      -- P6 has no spelling field for a lambda.
                      SLam name Nothing body ->
                        if indexed
                          then Nothing
                          else
                            let childEnv = M.insert compareString name depth bound
                             in case (if strict then seq childEnv () else ()) of
                                  () -> lambda (childEnv, slots) body
                      SLocalLambda (Binder i _) Nothing body ->
                        let childSlots = IM.insert (V.toInt i) depth slots
                         in case (if strict then seq childSlots () else ()) of
                              () -> lambda (bound, childSlots) body
                      SLocalUse (Binder i _) -> case IM.lookup (V.toInt i) slots of
                        Just index -> use index
                        Nothing -> Nothing
                      SGlobal i _ -> step 40 (emitNumber (V.toInt (rank i)) ("g" : reversed)) rest
                      SVar name -> case M.lookup compareString name bound of
                        Just index ->
                          if Separate.managedIntrinsicName name
                            then named "v" name
                            else use index
                        Nothing -> named "v" (Q.canonicalReference globals name)
                      SPrimitive primitive ->
                        step
                          32
                          (emitNumber (A.primitiveCode primitive) ("p" : reversed))
                          rest
                      SIntLit n ->
                        step
                          (16 + Storage.v2IntLength n)
                          (emitNumber n ("i" : reversed))
                          rest
                      SBoolLit b -> step 16 ((if b then "t" else "f") : reversed) rest
                      SStringLit value -> named "q" value
                      SConstructor name -> named "k" name
                      SSourceDefinition body -> step 25 ("d" : reversed) (next body)
                      SCallSite label (SourceSpan p m f sl sc el ec) body ->
                        if eqString p pkg && eqString m mod && eqString f file
                          then
                            let display = Q.fileSiteLabel derived (\i -> mapOptional (\n -> "local:" ++ showInt n) (IM.lookup i slots)) label body
                                cost = 48 + originBytes + stringUtf8Length display
                                labelField = emitText display ("s" : reversed)
                                afterStart = emitNumber (sc - column) (emitNumber (sl - line) labelField)
                                afterEnd = emitNumber (ec - sc) (emitNumber (el - sl) afterStart)
                             in walk (nodes - 1) (left - cost) (next body) afterEnd sl sc
                          else Nothing
                      _ -> Nothing
     in walk (min budget 65536) budget [(input, (M.empty, IM.empty), initialDepth)] [] 0 0
  _ -> Nothing

packedOrigin = packedOriginIn WrittenOrigin

packedOriginIn = packedOriginReading False

packedOriginReading projected scope origin bytes budget body header = case scope of
  SourceOrigin rank env depth types typeDepth ->
    if evidenceExpression isStackType body
      then
        packedFileOrigin
          False
          projected
          WrittenOrigin
          origin
          bytes
          budget
          (Q.canonicalExpressionReading projected [] rank env depth types typeDepth body)
          header
      else packedFileOrigin False projected scope origin bytes budget body header
  WrittenOrigin -> packedFileOrigin False projected scope origin bytes budget body header

packedFileOrigin = packedFileOriginWithDepth False False

packedFileOriginFor = packedFileOriginWithDepth True

packedFileOriginWithDepth strict indexed derived projected initialScope origin originBytes initialBudget tree header =
  let sharedScopes = case initialScope of
        SourceOrigin rank _ _ _ _ -> if projected then Q.canonicalModuleScopes rank tree else emptyScopeOwnerTable
        WrittenOrigin -> emptyScopeOwnerTable
      ordinaryExpressionText value =
        if strict
          then Q.renderKey M.empty (Q.expressionKey Q.inlineScopeKey value)
          else Q.encodeExpression value
      pushOriginScope scope localSlots rest outer = case rest of
        [] -> outer
        _ -> (scope, localSlots, rest) : outer
      localBinding expr = case expr of
        SLocalLet _ _ _ -> True
        SLocalRec _ _ -> True
        _ -> False
      canonicalOriginExpr localSlots scope expr = case scope of
        SourceOrigin rank env depth types typeDepth ->
          Q.canonicalScopedExpression (strict, indexed, sharedScopes) derived False localSlots projected [] rank env depth types typeDepth expr
        WrittenOrigin -> expr
      -- Joining bounded pages releases framed source locations as soon as their
      -- ordinary byte costs have been charged. Keep the initial fields lazy
      -- until all nodes have been admitted.
      pageNodes :: Int
      pageNodes = 128
      -- A page holds at most 128 syntax nodes. Append its fields in logical
      -- order so producing a page never allocates another reversed list.
      coordinate number tail =
        let bytes value =
              let rest = unsignedShiftRInt value 6; digit = andInt value 63
               in if rest == 0
                    then V.at coordinateAlphabet (V.fromInt digit) : tail
                    else V.at coordinateAlphabet (V.fromInt (orInt digit 64)) : bytes rest
         in bytes (xorInt (shiftLInt number 1) (shiftRInt number 63))
      integerCost n = let width = Storage.v2IntLength n in 9 + width + (if width < 10 then 2 else 3)
      integerField prior n tail =
        let previous = case prior of Just value -> value; Nothing -> 0
            delta = n - previous
         in case delta of
              0 -> "=" : tail
              1 -> "+" : tail
              _ -> if delta == (-1) then "-" : tail else "I" : coordinate delta tail
      -- Keep a single flat self-recursive writer so every branch tail-calls
      -- directly without duplicating nested captures or forcing lazy thunks.
      collect scope localSlots outer budget pending chunks pages slots line column names locations constructors previousInteger =
        if budget < 0
          then Nothing
          else case pending of
            [] -> case outer of
              (previous, previousSlots, items) : more -> collect previous previousSlots more budget items chunks pages slots line column names locations constructors previousInteger
              [] ->
                let finalPages = if slots == pageNodes then pages else concatStringList (chunks []) : pages
                    version = case previousInteger of
                      Just _ -> "P5"
                      Nothing -> if M.size constructors == 0 then "P3" else "P4"
                 in Just (concatStringList (version : header : reverse finalPages))
            expr : rest ->
              if slots == 0
                then
                  let page = concatStringList (chunks [])
                   in seq page (collect scope localSlots outer budget pending id (page : pages) pageNodes line column names locations constructors previousInteger)
                else
                  let next cost emit items = collect scope localSlots outer (budget - cost) items (compose chunks emit) pages (slots - 1) line column names locations constructors previousInteger
                      named tag spelling overhead = case positionSymbol spelling names of
                        (code, bytes, table) ->
                          collect scope localSlots outer (budget - overhead - bytes) rest (\tail -> chunks (tag : code : tail)) pages (slots - 1) line column table locations constructors previousInteger
                      -- An application and its constructor occupy consecutive preorder nodes.
                      -- Keep the ordinary charge for each and reuse their encoded prefix.
                      constructor name leading items =
                        seq
                          scope
                          ( let charge = 25 * leading
                                withPrefix text = case leading of 0 -> text; 1 -> "a" ++ text; _ -> "aa" ++ text
                                emit cost field saved =
                                  collect
                                    scope
                                    localSlots
                                    outer
                                    (budget - charge - cost)
                                    items
                                    (\tail -> chunks (field : tail))
                                    pages
                                    (slots - leading - 1)
                                    line
                                    column
                                    names
                                    locations
                                    saved
                                    previousInteger
                             in case M.lookup compareString name constructors of
                                  Just (PreparedConstructor cost bare unary binary) ->
                                    emit cost (case leading of 0 -> bare; 1 -> unary; _ -> binary) constructors
                                  Nothing ->
                                    let text = Q.encodeExpression (SConstructor name); cost = stringUtf8Length text
                                     in if M.size constructors >= 32 || stringLength name > 4096
                                          then emit cost (withPrefix ("x" ++ Separate.pack [text])) constructors
                                          else
                                            let code = "c" ++ V.at coordinateAlphabet (V.fromInt (M.size constructors))
                                                saved = M.insert compareString name (PreparedConstructor cost code ("a" ++ code) ("aa" ++ code)) constructors
                                             in emit cost (withPrefix ("C" ++ Separate.pack [name])) saved
                          )
                      -- Force the continuation only when entering a child scope.
                      -- Calls that resume collect must stay in tail position even
                      -- when the native compiler does not inline a local helper.
                      nextOuter = pushOriginScope scope localSlots rest outer
                      -- Keep ordinary small so it inlines into collect without
                      -- allocating a thunk or non-tail helper frame per node.
                      ordinary value =
                        let text = ordinaryExpressionText value
                         in next (stringUtf8Length text) (\tail -> "x" : Separate.pack [text] : tail) rest
                   in case expr of
                        SLocalLambda (Binder i _) ann b -> case scope of
                          WrittenOrigin -> collect scope localSlots outer budget (Desugar.namedLocalFunction expr : rest) chunks pages slots line column names locations constructors previousInteger
                          SourceOrigin rank env depth types typeDepth ->
                            let local = "local:" ++ showInt depth
                                fields = Separate.pack [local, Q.optional Q.encodeAnnotation (Separate.mapMaybeValue (Q.canonicalAnnotation types typeDepth) ann)]
                                child = SourceOrigin rank env (depth + 1) types typeDepth
                                childSlots = IM.insert (V.toInt i) local localSlots
                             in case (if strict then seq childSlots () else ()) of
                                  () -> seq nextOuter (collect child childSlots nextOuter (budget - 17 - stringUtf8Length fields) [b] (\tail -> chunks ("l" : fields : tail)) pages (slots - 1) line column names locations constructors previousInteger)
                        SLocalUse (Binder i _) -> case scope of
                          SourceOrigin _ _ _ _ _ -> case IM.lookup (V.toInt i) localSlots of
                            Just name -> named "v" name 10
                            Nothing -> ordinary expr
                          WrittenOrigin -> ordinary expr
                        SApp f a ->
                          let single = next 25 ("a" :) (f : a : rest)
                              -- The original writer consumes the first application before it
                              -- inspects the function. Stay within that page and budget.
                              applied prefix spelling overhead = case positionSymbol spelling names of
                                (code, bytes, table) ->
                                  collect
                                    scope
                                    localSlots
                                    outer
                                    (budget - 25 - overhead - bytes)
                                    (a : rest)
                                    (\tail -> chunks (prefix : code : tail))
                                    pages
                                    (slots - 2)
                                    line
                                    column
                                    table
                                    locations
                                    constructors
                                    previousInteger
                           in if slots < 2 || budget < 25
                                then single
                                else case f of
                                  SApp g b ->
                                    let args = b : a : rest
                                        pair =
                                          collect
                                            scope
                                            localSlots
                                            outer
                                            (budget - 50)
                                            (g : args)
                                            (\tail -> chunks ("aa" : tail))
                                            pages
                                            (slots - 2)
                                            line
                                            column
                                            names
                                            locations
                                            constructors
                                            previousInteger
                                     in if slots < 3 || budget < 50
                                          then pair
                                          else case g of
                                            SConstructor name -> constructor name 2 args
                                            _ -> pair
                                  SConstructor name -> constructor name 1 (a : rest)
                                  SVar name ->
                                    applied
                                      "av"
                                      ( case scope of
                                          WrittenOrigin -> name
                                          SourceOrigin _ env _ _ _ -> Q.canonicalReference env name
                                      )
                                      10
                                  SLocalUse (Binder i _) -> case scope of
                                    SourceOrigin _ _ _ _ _ -> case IM.lookup (V.toInt i) localSlots of
                                      Just name -> applied "av" name 10
                                      Nothing -> single
                                    WrittenOrigin -> single
                                  SGlobal i _ ->
                                    applied
                                      "ag"
                                      ( Q.ordinalToken
                                          ( case scope of
                                              SourceOrigin rank _ _ _ _ -> rank i
                                              WrittenOrigin -> i
                                          )
                                      )
                                      10
                                  SPrimitive p -> applied "ap" (Primitive.primitiveName p) 11
                                  _ -> single
                        SLam n ann b -> case scope of
                          WrittenOrigin ->
                            let fields = Separate.pack [n, Q.optional Q.encodeAnnotation ann]
                             in next (17 + stringUtf8Length fields) (\tail -> "l" : fields : tail) (b : rest)
                          SourceOrigin rank env depth types typeDepth ->
                            let local = "local:" ++ showInt depth
                                binder = if indexed then seq depth ("lexical:" ++ n) else local
                                fields = Separate.pack [binder, Q.optional Q.encodeAnnotation (Separate.mapMaybeValue (Q.canonicalAnnotation types typeDepth) ann)]
                                childEnv = M.insert compareString n local env
                                child = SourceOrigin rank childEnv (depth + 1) types typeDepth
                             in case (if strict then seq childEnv () else ()) of
                                  () -> seq nextOuter (collect child localSlots nextOuter (budget - 17 - stringUtf8Length fields) [b] (\tail -> chunks ("l" : fields : tail)) pages (slots - 1) line column names locations constructors previousInteger)
                        SCallSite label span@(SourceSpan pkg mod file sl sc el ec) body ->
                          let display = case scope of
                                SourceOrigin _ _ _ _ _ -> Q.fileSiteLabel derived (\i -> IM.lookup i localSlots) label body
                                WrittenOrigin -> label
                           in case origin of
                                SourceSpan p m f _ _ _ _ ->
                                  if eqString pkg p && eqString mod m && eqString file f
                                    then case positionSymbol display names of
                                      (code, nameBytes, table) ->
                                        let short = line == sl && sl == el
                                            complete tail =
                                              let width = coordinate (ec - sc) tail
                                                  endLine = if short then width else coordinate (el - sl) width
                                                  startColumn = coordinate (sc - column) endLine
                                                  startLine = if short then startColumn else coordinate (sl - line) startColumn
                                               in (if short then "d" else "D") : code : startLine
                                            cost =
                                              29
                                                + originBytes
                                                + nameBytes
                                                + positionBytes sl
                                                + positionBytes sc
                                                + positionBytes el
                                                + positionBytes ec
                                            next emit known = collect scope localSlots outer (budget - cost) (body : rest) (compose chunks emit) pages (slots - 1) sl sc table known constructors previousInteger
                                            offset = sc - column
                                            width = ec - sc
                                            -- Only back-references have a one-scalar spelling. Definitions
                                            -- include their framed text and always go through the general path.
                                            small =
                                              short
                                                && offset
                                                >= (0 - 64)
                                                && offset
                                                < 64
                                                && width
                                                >= (0 - 64)
                                                && width
                                                < 64
                                                && stringLength code
                                                == 1
                                            key = (stringCodeAt code 0 * 128 + offset + 64) * 128 + width + 64
                                            -- A resolved leaf immediately following this location has a stable
                                            -- code once its spelling is interned. Keep at most one such pair
                                            -- per existing location. Binders still supply their current name.
                                            reuse cached =
                                              let single = next (locationFragment cached :) locations
                                                  both leafCost fragment withApps saved =
                                                    let remaining = budget - cost - leafCost
                                                        resume =
                                                          collect
                                                            scope
                                                            localSlots
                                                            outer
                                                            remaining
                                                            rest
                                                            (\tail -> chunks (fragment : tail))
                                                            pages
                                                            (slots - 2)
                                                            sl
                                                            sc
                                                            table
                                                            saved
                                                            constructors
                                                            previousInteger
                                                     in if slots < 3 || remaining < 0
                                                          then resume
                                                          else case rest of
                                                            -- A literal argument follows its function or an earlier argument
                                                            -- in preorder. Keep the page boundary and the ordinary node cost.
                                                            SIntLit n : more ->
                                                              collect
                                                                scope
                                                                localSlots
                                                                outer
                                                                (remaining - integerCost n)
                                                                more
                                                                (\tail -> chunks (fragment : integerField previousInteger n tail))
                                                                pages
                                                                (slots - 3)
                                                                sl
                                                                sc
                                                                table
                                                                saved
                                                                constructors
                                                                (Just n)
                                                            -- A cached located reference can precede a curried application.
                                                            -- Preserve the page and the two ordinary application charges,
                                                            -- including the point where the ordinary writer inspects its head.
                                                            SApp function argument : more ->
                                                              if slots < 4 || remaining < 25
                                                                then resume
                                                                else case function of
                                                                  SApp head first ->
                                                                    let pair =
                                                                          collect
                                                                            scope
                                                                            localSlots
                                                                            outer
                                                                            (remaining - 50)
                                                                            (head : first : argument : more)
                                                                            (\tail -> chunks (withApps : tail))
                                                                            pages
                                                                            (slots - 4)
                                                                            sl
                                                                            sc
                                                                            table
                                                                            saved
                                                                            constructors
                                                                            previousInteger
                                                                     in if slots < 5 || remaining < 50
                                                                          then pair
                                                                          else case head of
                                                                            SConstructor _ -> resume
                                                                            _ -> pair
                                                                  _ -> resume
                                                            _ -> resume
                                                  leaf tag spelling overhead = case cached of
                                                    CachedLocationLeaf _ previous name leafCost field withApps ->
                                                      if eqString tag previous && eqString spelling name then both leafCost field withApps locations else single
                                                    CachedLocation site -> case M.lookup compareString spelling table of
                                                      Nothing -> single
                                                      Just (leafCode, bytes) ->
                                                        let leafCost = overhead + bytes
                                                            field = concatStringList [site, tag, leafCode]
                                                            withApps = field ++ "aa"
                                                            saved = IM.insert key (CachedLocationLeaf site tag spelling leafCost field withApps) locations
                                                         in both leafCost field withApps saved
                                               in if slots < 2 || budget < cost
                                                    then single
                                                    else case body of
                                                      SVar name ->
                                                        leaf
                                                          "v"
                                                          ( case scope of
                                                              WrittenOrigin -> name
                                                              SourceOrigin _ env _ _ _ -> Q.canonicalReference env name
                                                          )
                                                          10
                                                      SLocalUse (Binder i _) -> case scope of
                                                        SourceOrigin _ _ _ _ _ -> case IM.lookup (V.toInt i) localSlots of
                                                          Just name -> leaf "v" name 10
                                                          Nothing -> single
                                                        WrittenOrigin -> single
                                                      SPrimitive primitive -> leaf "p" (Primitive.primitiveName primitive) 11
                                                      SGlobal i _ ->
                                                        leaf
                                                          "g"
                                                          ( Q.ordinalToken
                                                              ( case scope of
                                                                  SourceOrigin rank _ _ _ _ -> rank i
                                                                  WrittenOrigin -> i
                                                              )
                                                          )
                                                          10
                                                      _ -> single
                                         in if not small
                                              then next complete locations
                                              else case IM.lookup key locations of
                                                Just cached -> reuse cached
                                                Nothing ->
                                                  if IM.size locations >= 256
                                                    then next complete locations
                                                    else
                                                      let fragment = concatStringList (complete [])
                                                       in next (fragment :) (IM.insert key (CachedLocation fragment) locations)
                                    else
                                      let fields = Separate.pack [display, Q.encodeSourceSpan span]
                                       in next (20 + stringUtf8Length fields) (\tail -> "S" : fields : tail) (body : rest)
                        SVar n ->
                          named
                            "v"
                            ( case scope of
                                WrittenOrigin -> n
                                SourceOrigin _ env _ _ _ -> Q.canonicalReference env n
                            )
                            10
                        SGlobal i _ ->
                          named
                            "g"
                            ( Q.ordinalToken
                                ( case scope of
                                    SourceOrigin rank _ _ _ _ -> rank i
                                    WrittenOrigin -> i
                                )
                            )
                            10
                        SConstructor name -> constructor name 0 rest
                        SPrimitive p -> named "p" (Primitive.primitiveName p) 11
                        -- The previous literal follows preorder across page and scope boundaries.
                        -- Modular subtraction is reversible across both signed Int endpoints.
                        -- Charge its ordinary decimal field before admitting the next node.
                        SIntLit n ->
                          collect
                            scope
                            localSlots
                            outer
                            (budget - integerCost n)
                            rest
                            (compose chunks (integerField previousInteger n))
                            pages
                            (slots - 1)
                            line
                            column
                            names
                            locations
                            constructors
                            (Just n)
                        _ -> case scope of
                          SourceOrigin _ _ _ _ _ -> seq nextOuter (collect WrittenOrigin IM.empty nextOuter budget [canonicalOriginExpr localSlots scope expr] chunks pages slots line column names locations constructors previousInteger)
                          WrittenOrigin ->
                            if localBinding expr
                              then collect scope localSlots outer budget (Desugar.namedLocalFunction expr : rest) chunks pages slots line column names locations constructors previousInteger
                              else ordinary expr
   in collect initialScope IM.empty [] initialBudget [tree] id [] pageNodes 0 0 M.empty IM.empty M.empty Nothing

matchingSourceMembers original lowered = case (original, lowered) of
  ([(name, annotation, body)], [(other, next, candidate)]) ->
    templateNodesLeft 257 body
      <= 0
      && eqString name other
      && eqMaybe E.eqSAnnotation annotation next
      && ( case candidate of
             SChecked ty inner -> null (Q.leadingTypes ty) && matchedLower body inner
             _ -> matchedLower body candidate
         )
  _ -> False

relativePrepared original lowered names metadata = relativePreparedWith False original lowered names metadata

relativePreparedWith = relativePreparedUsing packedOrigin

relativePreparedUsing pack = relativePreparedLocated pack Nothing

relativePreparedLocated pack location matched original lowered names metadata = case (original, lowered) of
  ([(name, annotation, body)], [(nextName, nextAnnotation, candidate)]) ->
    let origin = case location of Just _ -> location; Nothing -> preparedLocation 64 body
     in if (not (matched && isJust location) && templateNodesLeft 257 body > 0)
          || not (eqString name nextName && eqMaybe E.eqSAnnotation annotation nextAnnotation)
          then Nothing
          else case origin of
            Nothing -> Nothing
            Just span@(SourceSpan pkg mod file _ _ _ _) ->
              let checked = case candidate of SChecked ty inner -> ("D1c" ++ Separate.pack [Q.encodeType ty], inner); _ -> ("D1i", candidate)
                  descriptor = fst checked
                  normalized = snd checked
                  caption = Q.optional Q.encodeAnnotation annotation
                  maxField = preparedFieldLimit
                  preamble = Separate.pack [pkg, mod, file, name, caption]
                  originBytes = stringUtf8Length (Q.node "source-span" [pkg, mod, file])
                  -- Removing wrappers only shortens scalar length prefixes. Reserve
                  -- the checked wrapper's own tag and field and the maximum prefix
                  -- growth in its surrounding member and member-list.
                  budget =
                    maxField
                      - 82
                      - stringUtf8Length descriptor
                      - stringUtf8Length preparedVersion
                      - stringUtf8Length (Q.node "member" [name, caption])
               in if not compactPreparedLimits
                    then Nothing
                    else case remainingPreparedBytes 249 budget (append names metadata) of
                      Nothing -> Nothing
                      Just available ->
                        if not (matched || matchedLower body normalized)
                          then Nothing
                          else case pack span originBytes available body preamble of
                            Just text -> if stringUtf8Length text <= maxField then Just (text, descriptor) else Nothing
                            Nothing -> Nothing
  _ -> Nothing

preparedWith = preparedUsing Q.referenceTableUsing

preparedUsing = preparedReading False

preparedReading = preparedReadingWithRegistry Nothing

preparedReadingWithRegistry registryMetadata owned readTable create previous slots prepared =
  let source = Source.groupOriginal prepared
      checked = Source.groupMembers prepared
      stackSites = any Q.memberObservesStack source || any Q.memberObservesStack checked
      sameSource = matchingSourceMembers source checked && not stackSites
      -- The two projections have identical ordered value references when the
      -- lowered body just erases location wrappers. The final occurrence
      -- already comes from the lowered member.
      table = readTable slots prepared (if sameSource then checked else append source checked)
      -- Parser-supplied local use labels follow the source spelling. Once the
      -- resolved file and its lowered body exclude stack evidence, the selected
      -- lexical slot supplies their identity across an ordinary alpha edit.
      indexed = Source.usesIndexedTerms (Source.slotScope slots)
      derived =
        owned
          && indexed
          && isJust (Source.preparedSlots prepared)
          && not stackSites
      member = Q.referenceFileMemberWithDepth owned indexed derived owned table
      token = Q.referenceToken table
      candidate protected =
        let protectedSet = Set.fromList compareString protected
         in \(role, n, _) ->
              Q.node
                "candidate"
                [Q.encodeRole role, token n, Q.boolean (Set.member compareString n protectedSet)]
      original = map member source
      lowered = map member checked
      names = Q.referenceDefinitions table
      metadata = case registryMetadata of
        Just encoded -> Q.sourceGroupMetadataWithRegistry encoded token candidate prepared
        Nothing -> Q.sourceGroupMetadataWith token candidate prepared
      location = case (owned, source) of
        (True, [(_, _, raw)]) -> Just (filePreparedOrigin raw)
        _ -> Nothing
      pack = case source of
        [(_, annotation, raw)] -> case table of
          Q.ReferenceTable _ globals ranks ->
            Q.memberTypeScope
              annotation
              ( \types typeDepth ->
                  let scope =
                        SourceOrigin
                          (\i -> M.get Source.compareDecl i ranks)
                          (if indexed then M.empty else globals)
                          0
                          types
                          typeDepth
                   in \origin bytes budget _ header ->
                        let general = packedFileOriginWithDepth owned indexed derived owned scope origin bytes budget raw header
                         in if stackSites
                              then Nothing
                              else
                                if owned
                                  then case simplePackedFileFor indexed derived scope origin bytes budget raw header of
                                    Just text -> Just text
                                    Nothing -> general
                                  else general
              )
        _ -> packedOrigin
   in case relativePreparedLocated pack location sameSource original lowered names metadata of
        -- A relative pair has at least 257 syntax nodes on the original
        -- application/lambda spine. Dropping a location wrapper preserves its
        -- subtree; the lowered key therefore exceeds the 256-node retention limit.
        Just (source, relative) -> (create names source relative metadata, Nothing)
        Nothing -> case preparedSyntaxReading owned previous original lowered of
          (first, second, cached) ->
            (create names (compactOrigin original first second names metadata) second metadata, cached)

-- Rebuilt inputs/receipts have no disk payload. Preserve the wire planner's exact
-- scalar, depth, work and allocation bounds, but hash their complete framed
-- text directly instead of writing a binary envelope and CRC just to discard
-- it. Counts delimit the two lists; framing retains every string boundary.
rebuiltFields :: W.Value -> Either String [String]
rebuiltFields value = case value of
  W.VNode 421 [W.VText version, definitions, W.VText original, W.VText lowered, metadata] -> do
    names <- A.fromList A.fromText definitions
    fields <- A.fromList A.fromText metadata
    Right (preparedFrames version names original lowered fields)
  W.VNode 427 [W.VText group, W.VText fragment, bindings] -> do
    contracts <- A.fromList (A.fromPair A.fromText A.fromText) bindings
    Right
      ( append
          ["MLF-FINISH-RECEIPT-TEXT-1", group, fragment, showInt (length contracts)]
          (concatMap (\(name, digest) -> [name, digest]) contracts)
      )
  W.VNode 422 inventory -> do
    fields <- traverseEither A.fromText inventory
    Right (append ["MLF-SCOPE-INVENTORY-TEXT-1", showInt (length fields)] fields)
  W.VNode 423 [W.VNode 422 inventory, dependencies] -> do
    fields <- traverseEither A.fromText inventory
    reads <- A.fromList (A.fromPair A.fromText A.fromText) dependencies
    Right
      ( append
          ["MLF-SCOPE-READS-TEXT-1", showInt (length fields)]
          (append fields (showInt (length reads) : concatMap (\(name, digest) -> [name, digest]) reads))
      )
  _ -> Left "not a rebuilt text value"

preparedFrames version names original lowered metadata =
  append
    ["MLF-PREPARED-INPUT-TEXT-1", version, showInt (length names)]
    (append names (append [original, lowered, showInt (length metadata)] metadata))

framedSize limit total fields = case fields of
  [] -> Just total
  field : rest ->
    let size = stringLength field
        cost = stringLength (showInt size) + 1 + size
     in if cost > limit - total then Nothing else framedSize limit (total + cost) rest

-- These internal receipts contain only text leaves and constructor nodes.
-- A small unfolded tree gives conservative bounds without interning it:
-- 256 nodes/255 edges, 8 levels, at most 65536 UTF-8 bytes and 65792 work.
-- Even charging each text as a distinct symbol and every reference as eight
-- bits leaves the complete envelope below 80000 bytes. Larger or differently
-- shaped values keep the exact planner and its diagnostics.
smallRebuiltLimits limits =
  W.validLimits limits
    && W.maxBytes limits
    >= 80000
    && W.maxSymbols limits
    >= 256
    && W.maxSymbolBytes limits
    >= 65536
    && W.maxTotalSymbolBytes limits
    >= 65536
    && W.maxNodes limits
    >= 256
    && W.maxEdges limits
    >= 256
    && W.maxDepth limits
    >= 8
    && W.maxExpandedWork limits
    >= 65792

smallRebuiltValue value =
  smallRebuiltLimits W.defaultLimits
    && case smallRebuiltTree 1 256 16384 value of Just _ -> True; Nothing -> False

smallRebuiltTree depth nodes scalars value =
  if depth > 8 || nodes == 0
    then Nothing
    else case value of
      W.VText text ->
        let size = stringLength text
         in if size > scalars then Nothing else Just (nodes - 1, scalars - size)
      W.VNode tag children ->
        if tag < 0 || tag > 2147483647
          then Nothing
          else smallRebuiltChildren (depth + 1) (nodes - 1) scalars children
      _ -> Nothing

smallRebuiltChildren depth nodes scalars values = case values of
  [] -> Just (nodes, scalars)
  value : rest -> case smallRebuiltTree depth nodes scalars value of
    Nothing -> Nothing
    Just (more, remaining) -> smallRebuiltChildren depth more remaining rest

validateRebuiltValue value =
  if smallRebuiltValue value
    then Right ()
    else mapEither (\_ -> ()) (W.prepareGraphPlan W.defaultLimits [value])

hashRebuiltValue value = case validateRebuiltValue value of
  Left message -> ioReturn (Left message)
  Right _ -> case rebuiltFields value of
    Left _ -> G.hashValue value
    Right fields -> case framedSize (W.maxBytes W.defaultLimits / 4) 0 fields of
      Nothing -> G.hashValue value
      Just _ -> hashTextFields fields

hashTextFields :: [String] -> IO (Either String String)
hashTextFields fields = do
  digest <- Q.sourceInputHash (Separate.pack fields)
  ioReturn (if G.validHash digest then Right digest else Left "query input SHA failed")

smallPreparedTexts nodes scalars fields = case fields of
  [] -> Just (nodes, scalars)
  text : rest ->
    let n = stringLength text
     in if nodes <= 0 || n > scalars
          then Nothing
          else smallPreparedTexts (nodes - 1) (scalars - n) rest

hashPrepared names original lowered metadata =
  let -- At most 256 tree nodes and 256 framed fields. A scalar costs at most
      -- four UTF-8 bytes. The marker, two decimal counts and all field prefixes
      -- fit in 4096 bytes (at most nine bytes per prefix). Under compact limits
      -- these bounds admit both the ordinary wire tree and the framed digest.
      -- Smaller limit configurations retain the 65536-byte text budget.
      scalarLimit = if compactPreparedLimits then (preparedFieldLimit - 4096) / 4 else 16384
      small =
        smallRebuiltLimits W.defaultLimits
          && case smallPreparedTexts 253 (scalarLimit - stringLength preparedVersion) names of
            Nothing -> False
            Just (left, scalars) -> case smallPreparedTexts left scalars [original, lowered] of
              Nothing -> False
              Just (more, budget) ->
                more > 0 && isJust (smallPreparedTexts (more - 1) budget metadata)
   in if small
        then hashTextFields (preparedFrames preparedVersion names original lowered metadata)
        else
          let oversized text = stringLength text > preparedFieldLimit / 4 && stringUtf8Length text > preparedFieldLimit
              -- A source with many genuinely distinct terms can remain large after
              -- scope pooling. Each chunk has at most 64 Ki Unicode scalars. Framing
              -- preserves their order and boundaries, and the wire still enforces
              -- its normal total byte, node and expanded-work limits.
              chunks text =
                let count = stringLength text
                    next offset =
                      let available = count - offset; width = if available < 65536 then available else 65536
                       in if width <= 0 then [] else W.VText (stringSlice text offset width) : next (offset + width)
                 in W.VNode 1 (next 0)
           in if oversized original || oversized lowered
                then
                  G.hashValue
                    ( W.VNode
                        421
                        [W.VText "prepared-declarations-chunks-1", A.toList A.toText names, chunks original, chunks lowered, A.toList A.toText metadata]
                    )
                else hashRebuiltValue (preparedTree names original lowered metadata)

recordRebuilt identity reads value session = do
  hashed <- hashRebuiltValue value
  ioReturn (mapEither (\digest -> G.recordDigest identity reads Nothing digest Nothing session) hashed)

valueMix :: Int -> Int -> Int
valueMix h w = andInt (xorInt (h * 1099511628211) w) 4611686018427387903

data ValueScalar
  = NoValueScalar
  | OneValueScalar Int
  | ManyValueScalars

boundedValueSpine :: Int -> [W.Value] -> Bool
boundedValueSpine limit values = case values of
  [] -> True
  _ : rest ->
    if limit <= 0
      then False
      else boundedValueSpine (limit - 1) rest

-- Preserve Bitstream's deferred first-scalar contract: first VInt and first
-- VBits stay lazy until a second scalar of the same kind appears or until
-- every tag, spine and text bound in the tree has passed.
strictValueKey ::
  Int ->
  Int ->
  Int ->
  Int ->
  ValueScalar ->
  ValueScalar ->
  W.Value ->
  Maybe (Int, Int, ValueScalar, ValueScalar)
strictValueKey maxDepth depth budget acc dInt dBits value =
  if depth > maxDepth || budget <= 0
    then Nothing
    else case value of
      W.VInt n -> case dInt of
        NoValueScalar ->
          let h = valueMix acc 1
           in seq h (Just (h, budget - 1, OneValueScalar n, dBits))
        OneValueScalar v0 ->
          seq
            v0
            ( let h = valueMix (valueMix (valueMix acc 1) v0) n
               in seq h (Just (h, budget - 1, ManyValueScalars, dBits))
            )
        ManyValueScalars ->
          let h = valueMix (valueMix acc 1) n
           in seq h (Just (h, budget - 1, ManyValueScalars, dBits))
      W.VBits b -> case dBits of
        NoValueScalar ->
          let h = valueMix acc 2
           in seq h (Just (h, budget - 1, dInt, OneValueScalar b))
        OneValueScalar b0 ->
          seq
            b0
            ( let h = valueMix (valueMix (valueMix acc 2) b0) b
               in seq h (Just (h, budget - 1, dInt, ManyValueScalars))
            )
        ManyValueScalars ->
          let h = valueMix (valueMix acc 2) b
           in seq h (Just (h, budget - 1, dInt, ManyValueScalars))
      W.VText text ->
        let len = stringLength text
         in if len > 256
              then Nothing
              else
                let bytes = stringUtf8Length text
                 in if bytes > 1024
                      then Nothing
                      else
                        let h0 = valueMix (valueMix acc 3) len
                            h1 = if len > 0 then valueMix h0 (stringCodeAt text 0) else h0
                            h2 = if len > 1 then valueMix h1 (stringCodeAt text (len - 1)) else h1
                         in seq h2 (Just (h2, budget - 1, dInt, dBits))
      W.VNode tag children ->
        if tag < 0 || tag > 2147483647
          then Nothing
          else
            let childBudget = budget - 1
             in if not (boundedValueSpine childBudget children)
                  then Nothing
                  else
                    let h0 = valueMix (valueMix acc 4) tag
                     in seq h0 (strictValueChildren maxDepth (depth + 1) childBudget h0 dInt dBits children)

strictValueChildren ::
  Int ->
  Int ->
  Int ->
  Int ->
  ValueScalar ->
  ValueScalar ->
  [W.Value] ->
  Maybe (Int, Int, ValueScalar, ValueScalar)
strictValueChildren maxDepth depth budget acc dInt dBits values = case values of
  [] -> Just (acc, budget, dInt, dBits)
  value : rest -> case strictValueKey maxDepth depth budget acc dInt dBits value of
    Nothing -> Nothing
    Just (nextAcc, nextBudget, nextInt, nextBits) ->
      seq
        nextAcc
        (seq nextBudget (strictValueChildren maxDepth depth nextBudget nextAcc nextInt nextBits rest))

strictValueHash :: Int -> Int -> W.Value -> Maybe Int
strictValueHash maxDepth budget value =
  case strictValueKey maxDepth 1 budget 1469598103934665603 NoValueScalar NoValueScalar value of
    Nothing -> Nothing
    Just (h0, _, dInt, dBits) ->
      let h1 = case dInt of OneValueScalar v0 -> seq v0 (valueMix h0 v0); _ -> h0
          h2 = case dBits of OneValueScalar b0 -> seq b0 (valueMix h1 b0); _ -> h1
       in seq h1 (seq h2 (Just h2))

-- Only text trees that have already passed the full hash path are
-- retained. The old tree bounds the comparison, including ordered reads.
-- A hit supplies only a digest, never another group's key or session.
data RebuiltHash = RebuiltHash W.Value String

rebuiltDigest value slot = case slot of
  Just (RebuiltHash old digest) -> if sameContractValue old value then Just digest else Nothing
  Nothing -> Nothing

hashRebuiltMemo :: Bool -> RebuiltMemo -> W.Value -> IO (Either String (String, RebuiltMemo))
hashRebuiltMemo shared memo@(RebuiltMemo emptySlot first second) value =
  case rebuiltDigest value (if shared then emptySlot else first) of
    Just digest -> ioReturn (Right (digest, memo))
    Nothing -> case if shared then Nothing else rebuiltDigest value second of
      Just digest -> ioReturn (Right (digest, RebuiltMemo emptySlot second first))
      Nothing -> do
        hashed <- hashRebuiltValue value
        -- Bound retention, not wire admission. A scope with n candidates
        -- has 4n + 3 nodes. Long qualified names share one scalar budget.
        let remember digest =
              let entry = Just (RebuiltHash value digest)
                  next = case smallRebuiltTree 1 512 65536 value of
                    Nothing -> memo
                    Just _ ->
                      if shared
                        then RebuiltMemo entry first second
                        else RebuiltMemo emptySlot entry first
               in seq next (digest, next)
        ioReturn (mapEither remember hashed)

recordScopeMemo shared previous identity reads value session = do
  hashed <- hashRebuiltMemo shared previous value
  ioReturn
    ( mapEither
        ( \(digest, cached) ->
            let fresh = G.QueryNode identity digest reads Nothing
                recorded =
                  if shared
                    then case M.lookup compareString identity (G.currentNodes session) of
                      Just old ->
                        if G.sameNode old fresh
                          then (old, session)
                          else G.recordDigest identity reads Nothing digest Nothing session
                      Nothing -> G.recordDigest identity reads Nothing digest Nothing session
                    else G.recordDigest identity reads Nothing digest Nothing session
             in (recorded, cached)
        )
        hashed
    )

-- Emptiness is supplied anew by each prepared group. The shared input is a
-- constant authority, never a stand-in for the first declaration. A group
-- that acquires candidates uses its own inventory/scope keys immediately;
-- Prepared and Evidence retain their declaration/site identities. Reuse
-- also compares current reads, so an old shared scope kept live by another
-- group cannot hide a change to this group's authority.
emptyScopeInventory value = case value of W.VNode 422 [] -> True; _ -> False

emptyInventoryKey = G.inputKey (G.key "EmptyScopeInventory" "")

emptyScopeKey = G.key "EmptyScope" ""

preparedInput slots prepared session = do
  answer <- preparedInputCached Nothing slots prepared session
  ioReturn (mapEither fst answer)

preparedInputCached = preparedInputReading Q.referenceTableUsing

preparedInputReading = preparedInputFor False

preparedInputFor = preparedInputForWithRegistry Nothing

preparedInputForWithRegistry registryMetadata owned readTable previous slots prepared session =
  case preparedReadingWithRegistry registryMetadata owned readTable hashPrepared previous slots prepared of
    (action, cached) -> do
      answer <- action
      case answer of
        Left e -> ioReturn (Left e)
        Right digest ->
          let readyCache = case cached of
                Nothing -> Nothing
                Just (LoweredSyntax _ text) -> seq text cached
           in seq
                readyCache
                ( ioReturn
                    ( Right
                        ( G.recordDigest
                            (G.inputKey (groupKey PreparedQuery slots))
                            []
                            Nothing
                            digest
                            Nothing
                            session,
                          readyCache
                        )
                    )
                )

scopeInventory prepared = case Source.groupEvidenceCandidates prepared of
  (candidates, protected) ->
    let protectedSet = Set.fromList compareString protected
     in W.VNode 422 (map (\candidate -> W.VText (candidateMetadataSet protectedSet candidate)) candidates)

scopeValue inventoryValue candidateReads =
  W.VNode
    423
    [inventoryValue, A.toList (A.toPair A.toText A.toText) candidateReads]

rawValue = rawValueWith Open.encodeRaw

checkedRawValue = rawValueWith Open.encodeCheckedRaw

rawValueWith :: (W.Value -> String -> String -> Open.Fragment -> W.Value) -> [(String, String)] -> String -> Open.Fragment -> W.Value
rawValueWith encode references group fragment =
  encode
    (A.toList (A.toPair A.toText A.toText) references)
    "raw"
    group
    fragment

openFileQueries directory = G.begin (directory ++ "/query-graph-v3")

compile = compileWithData Q.requiredDataIn

compileFile verify crateId compiler directory = compileFileQueries (openFileQueries directory) verify crateId compiler

noMemberFile :: String -> Maybe String
noMemberFile _ = Nothing

compileFileQueries = compileFileQueriesWithFiles noMemberFile

compileFileQueriesWithFiles memberFile begin =
  compileGroupsReadingWithFiles
    memberFile
    begin
    True
    Dependency.fileLastValueOccurrences
    Dependency.fileDeclarationOccurrences
    Q.requiredFileDataIn

compileFileDirectWithFiles = compileDirectFile Nothing

compileArtifactFile = compileModuleFile Nothing

compileModuleFile run = compileDirectFile (Just (layoutSelector,run))
  where
    -- slotPreparedWith resolves both columns against the current contract
    -- map. Only the file entry constructs this selector for its inventory.
    layoutSelector inventory =
      let reachable contract = Q.schemeLayouts inventory IS.empty (Source.contractType contract)
          select table slots source members schemes =
            let add reached ids = case ids of
                  [] -> Just reached
                  i : remaining -> case M.lookup Source.compareDecl i table of
                    Nothing -> Nothing
                    Just uses -> let next = IS.union reached uses in seq next (add next remaining)
                combine owned =
                  let fallback = foldlStrict (\r (_,ty) -> Q.schemeLayouts source r ty) owned schemes
                   in case add owned (Source.parameterIds slots) of
                        Nothing -> fallback
                        Just ps -> case add ps (Source.candidateIds slots) of
                          Nothing -> fallback
                          Just result -> result
             in case Q.fileMemberDataRoots members of
                  (ts, cs) -> Q.selectLayouts source ts cs combine
       in (reachable,select)

compileDirectFile share memberFile crateId imports protected originalPlan =
  compileDirectGroups share
    memberFile
    True
    Dependency.fileLastValueOccurrences
    Dependency.fileDeclarationOccurrences
    Q.requiredFileDataIn
    crateId
    imports
    protected
    originalPlan

compileGroupsDirectWithFiles = compileDirectGroups Nothing

compileDirectGroups share memberFile owned occurrences declarationReads selectData crateId imports protected originalPlan =
  case do
    (plan, open) <- Source.protectedQueryPlanReading declarationReads originalPlan protected
    inventory <- Q.prepareData (Source.planData plan)
    types <- foldM Inference.mergeExternal M.empty (concatMap Separate.unitBindings imports)
    contracts <- Source.initialContracts plan types protected
    (checked, steps) <- open contracts
    Right (plan, inventory, checked, steps) of
    Left e -> ioReturn (Left e)
    Right (plan, inventory, checked, steps) ->
      startDirectGroupsWithDeps
        (Classes.inventoryFunDeps (Source.planInventory plan))
        share
        memberFile
        (Source.planNewtypes plan)
        Nothing
        owned
        occurrences
        declarationReads
        selectData
        crateId
        inventory
        (Source.planData plan)
        checked
        steps

compileWithData = compileUsing (Dependency.valueOccurrences True) (Dependency.valueOccurrences True False)

compileUsing = compileReading False

compileReading owned occurrences declarationReads selectData verify crateId compilerHash directory =
  compileGroupsReading (openFileQueries directory) owned occurrences declarationReads selectData verify crateId compilerHash

compileGroupsReading = compileGroupsReadingWithFiles noMemberFile

compileGroupsReadingWithFiles memberFile begin owned occurrences declarationReads selectData verify crateId compilerHash imports protected originalPlan =
  case do
    (plan, open) <- Source.protectedQueryPlanReading declarationReads originalPlan protected
    inventory <- Q.prepareData (Source.planData plan)
    types <- foldM Inference.mergeExternal M.empty (concatMap Separate.unitBindings imports)
    contracts <- Source.initialContracts plan types protected
    (checked, steps) <- open contracts
    Right (plan, inventory, checked, steps) of
    Left e -> ioReturn (Left e)
    Right (plan, inventory, checked, steps) ->
      startGroupWithRegistryWithDeps
        (Classes.inventoryFunDeps (Source.planInventory plan))
        (Just (Q.encodeRegistryMetadata (Classes.inventoryOrdinaryRegistry (Source.planInventory plan))))
        memberFile
        (Source.planNewtypes plan)
        Nothing
        begin
        owned
        occurrences
        declarationReads
        selectData
        verify
        crateId
        compilerHash
        "source"
        inventory
        (Source.planData plan)
        checked
        steps

-- The already-lowered fallback has no unsigned-root evidence finalization.
-- It still uses the same open bodies, dependency graph and crate transaction.
-- Preserve its existing conservative (protected, no source-class slots)
-- calling contract, including mixed source/dictionary recursive groups.
-- Standalone named callers own no resolver or class-lowering table.
compileLowered verify crateId compilerHash cacheDir =
  compileNamedQueries Nothing (openFileQueries cacheDir) verify crateId compilerHash

compileNamedQueries = compileNamedQueriesWithFiles noMemberFile

compileNamedQueriesWithFiles memberFile scriptEntry begin verify crateId compilerHash imports datatypes members =
  case Dependency.declarationGroups members of
    Left e -> ioReturn (Left e)
    Right groups ->
      let names = map Source.sourceName members
          base = Dependency.symbols (map (\n -> (n, False)) names)
          ids = V.indices (Dependency.symbolNodes base)
          scope = Source.declarationScope base ids [] (concatMap (compose (map fst) Separate.unitBindings) imports)
       in case traverseEither (traverseEither (Source.requireDecl scope)) groups of
            Left e -> ioReturn (Left e)
            Right grouped ->
              startLoweredQueriesWithFiles
                memberFile
                scriptEntry
                begin
                scope
                (zip ids members)
                grouped
                verify
                crateId
                compilerHash
                imports
                datatypes

-- Only actual resolved inputs enter this boundary. Class lowering has
-- already allocated all selectors and dictionaries. The fallback uses
-- that exact table and traverses the final, rewritten expression edges.
compileLoweredIn lowered verify crateId compilerHash directory =
  compileLoweredQueries (openFileQueries directory) lowered verify crateId compilerHash

compileLoweredQueries = compileLoweredQueriesWithFiles noMemberFile

compileLoweredQueriesWithFiles memberFile begin lowered verify crateId compilerHash imports = case Inference.loweredDeclarationTable lowered of
  Nothing ->
    compileNamedQueriesWithFiles
      memberFile
      (case lowered of Inference.ScriptDeclarations entry _ -> Just entry; _ -> Nothing)
      begin
      verify
      crateId
      compilerHash
      imports
      (Inference.loweredData lowered)
      (Inference.loweredValues lowered)
  Just generation ->
    let entries = Inference.loweredIdValues lowered
        scope = Source.loweredScope generation (map fst entries)
     in case Surface.indexedMemberGroups entries of
          Left e -> ioReturn (Left e)
          Right grouped ->
            startLoweredQueriesWithFiles
              memberFile
              Nothing
              begin
              scope
              entries
              grouped
              verify
              crateId
              compilerHash
              imports
              (Inference.loweredData lowered)

compileLoweredDirectWithFiles memberFile lowered crateId imports = case Inference.loweredDeclarationTable lowered of
  Nothing ->
    compileNamedDirectWithFiles
      memberFile
      (case lowered of Inference.ScriptDeclarations entry _ -> Just entry; _ -> Nothing)
      crateId
      imports
      (Inference.loweredData lowered)
      (Inference.loweredValues lowered)
  Just generation ->
    let entries = Inference.loweredIdValues lowered
        scope = Source.loweredScope generation (map fst entries)
     in case Surface.indexedMemberGroups entries of
          Left e -> ioReturn (Left e)
          Right grouped ->
            startLoweredDirectWithFiles
              memberFile
              Nothing
              scope
              entries
              grouped
              crateId
              imports
              (Inference.loweredData lowered)

compileNamedDirectWithFiles memberFile scriptEntry crateId imports datatypes members =
  case Dependency.declarationGroups members of
    Left e -> ioReturn (Left e)
    Right groups ->
      let names = map Source.sourceName members
          base = Dependency.symbols (map (\n -> (n, False)) names)
          ids = V.indices (Dependency.symbolNodes base)
          scope = Source.declarationScope base ids [] (concatMap (compose (map fst) Separate.unitBindings) imports)
       in case traverseEither (traverseEither (Source.requireDecl scope)) groups of
            Left e -> ioReturn (Left e)
            Right grouped ->
              startLoweredDirectWithFiles
                memberFile
                scriptEntry
                scope
                (zip ids members)
                grouped
                crateId
                imports
                datatypes

startLoweredDirectWithFiles memberFile scriptEntry scope entries grouped crateId imports datatypes = case do
  inventory <- Q.prepareData datatypes
  types <- foldM Inference.mergeExternal M.empty (concatMap Separate.unitBindings imports)
  checked <- Source.installContracts scope (M.map (\ty -> Source.SourceContract ty [] True) types)
  let values = M.fromList Source.compareDecl entries
      prepare ids _ = do
        members <-
          traverseEither
            ( \i -> case M.lookup Source.compareDecl i values of
                Just member -> Right member
                Nothing -> Left "lowered query member disappeared"
            )
            ids
        Right
          ( Source.PreparedGroup
              members
              members
              []
              M.empty
              (map (\i -> (Source.declName scope i, [], True)) ids)
              Nothing
              []
          )
  Right (inventory, checked, map (\ids -> (ids, prepare ids)) grouped) of
  Left e -> ioReturn (Left e)
  Right (inventory, checked, steps) ->
    startDirectWithFiles
      memberFile
      Set.empty
      scriptEntry
      False
      (Dependency.valueOccurrences True)
      (Dependency.valueOccurrences True False)
      Q.requiredDataIn
      crateId
      inventory
      datatypes
      checked
      steps

startLowered scope entries grouped verify crateId compilerHash directory =
  startLoweredQueries Nothing (openFileQueries directory) scope entries grouped verify crateId compilerHash

startLoweredQueries = startLoweredQueriesWithFiles noMemberFile

startLoweredQueriesWithFiles memberFile scriptEntry begin scope entries grouped verify crateId compilerHash imports datatypes = case do
  inventory <- Q.prepareData datatypes
  types <- foldM Inference.mergeExternal M.empty (concatMap Separate.unitBindings imports)
  checked <- Source.installContracts scope (M.map (\ty -> Source.SourceContract ty [] True) types)
  let values = M.fromList Source.compareDecl entries
      prepare ids _ = do
        members <-
          traverseEither
            ( \i -> case M.lookup Source.compareDecl i values of
                Just member -> Right member
                Nothing -> Left "lowered query member disappeared"
            )
            ids
        Right
          ( Source.PreparedGroup
              members
              members
              []
              M.empty
              (map (\i -> (Source.declName scope i, [], True)) ids)
              Nothing
              []
          )
  Right (inventory, checked, map (\ids -> (ids, prepare ids)) grouped) of
  Left e -> ioReturn (Left e)
  Right (inventory, checked, steps) ->
    startGroupWithFiles
      memberFile
      Set.empty
      scriptEntry
      begin
      False
      (Dependency.valueOccurrences True)
      (Dependency.valueOccurrences True False)
      Q.requiredDataIn
      verify
      crateId
      compilerHash
      (case scriptEntry of Nothing -> "lowered"; Just _ -> "script-expression")
      inventory
      datatypes
      checked
      steps

start = startWithData Q.requiredDataIn

startWithData = startUsing (Dependency.valueOccurrences True) (Dependency.valueOccurrences True False)

startUsing = startGroupUsing False

startGroupUsing owned occurrences declarationReads selectData verify crateId compilerHash directory =
  startGroupWith Set.empty Nothing (openFileQueries directory) owned occurrences declarationReads selectData verify crateId compilerHash

startGroupWith = startGroupWithFiles noMemberFile

startGroupWithFiles = startGroupWithRegistryWithDeps NoFunDeps Nothing

-- An unsigned definition abstracts its wants as dictionary arguments.
-- Its lexical candidate list belongs to that group, not to the crate.
groupFunDeps deps prepared = case deps of
  NoFunDeps -> NoFunDeps
  FunDepEnv ds table _ -> FunDepEnv ds table (fst (Source.groupEvidenceCandidates prepared))

startGroupWithRegistry = startGroupWithRegistryWithDeps NoFunDeps

startGroupWithRegistryWithDeps deps registryMetadata memberFile newtypes scriptEntry begin owned occurrences declarationReads selectData verify crateId compilerHash flavor inventory datatypes contracts groups = do
  statistics <- G.profile
  graphStarted <- G.clock statistics
  auditSetting <- getEnv "MLF_QUERY_SEMANTIC_AUDIT"
  -- Same dictionary layout, different inference. Include even hidden classes
  -- and imported determinants in the warm session identity.
  let scopeKey = case deps of
        NoFunDeps -> flavor
        FunDepEnv _ table _ -> Separate.pack [flavor, Artifact.encodeClassFunDeps (M.toList table)]
  started <-
    begin
      (Separate.pack [crateId, compilerHash, Q.sourceQueryFormat, "open-fragment-checker-1/finish-receipt-1", scopeKey])
  case started of
    Left e -> ioReturn (Left e)
    Right session -> do
      let initial = Source.checkedIndexed contracts
      G.elapsed statistics 0 graphStarted
      runCheckedGroupsWithFilesWithDeps
        deps
        memberFile
        newtypes
        scriptEntry
        owned
        occurrences
        declarationReads
        selectData
        verify
        (eqString auditSetting "1")
        (Separate.compactOpenGroupName crateId)
        inventory
        initial
        (emptyRebuiltMemo, emptyRebuiltMemo)
        groups
        (State session contracts (InferenceCaches (Open.declarationInventory datatypes) Open.emptyParameterInventory M.empty M.empty M.empty emptyContractHashTable Nothing emptyEvidenceTable registryMetadata IM.empty) [] 0 0 [] statistics)

runGroups verify audit crateId = runGroupsWithOwner verify audit (Separate.compactOpenGroupName crateId)

runGroupsWithOwner = runGroupsUsing Q.requiredDataIn

runGroupsUsing = runGroupsReading (Dependency.valueOccurrences True) (Dependency.valueOccurrences True False)

runGroupsReading = runCheckedGroups Set.empty Nothing False

data CheckedRoute = OrdinaryCheck | SharedArgumentCheck | GroupedRootCheck | GroundDispatchCheck | LocalEvidenceCheck

data CheckedStep
  = ReplayOrdinary
  | RefinedSteps [([V.Index Declaration], Source.CheckedContracts -> Either String Source.PreparedGroup)]
  | CheckedStep (RebuiltMemo, RebuiltMemo) State

-- Diagnostic source locations are shared with Bootstrap.CrateQuery so both
-- open-group CrateSession and legacy Crate producers emit identical locations.
isRealSourceFile :: String -> Bool
isRealSourceFile = Q.isRealSourceFile

startsWithText :: String -> String -> Bool
startsWithText = Q.startsWithText

attachDiagnosticLocation :: (String -> Maybe String) -> Maybe String -> Source.PreparedGroup -> String -> String
attachDiagnosticLocation = Q.attachDiagnosticLocation

-- Rejection is a source/evidence decision. Cache, hash, input and publication
-- errors remain errors on both paths. A rejected step never returns its
-- session or its pending raw/evidence payloads to the caller.
rejectedStep trial message = if trial then ioReturn (Right ReplayOrdinary) else ioReturn (Left message)

runCheckedGroups = runCheckedGroupsWithFilesWithDeps NoFunDeps noMemberFile

runCheckedGroupsWithFiles = runCheckedGroupsWithFilesWithDeps NoFunDeps

runCheckedGroupsWithFilesWithDeps deps memberFile newtypes scriptEntry owned occurrences declarationReads selectData verify audit groupName inventory initial scopeHashes groups state = case groups of
  [] -> ioReturn (Right state)
  (owners, prepare) : rest -> case state of
    State _ contracts _ _ _ _ _ _ ->
      let readGroup input = bindEither (prepare input) (Source.slotPreparedWith (occurrences False) contracts owners)
          step = runOneCheckedGroupWithFilesWithDeps deps memberFile newtypes scriptEntry owned occurrences declarationReads selectData verify audit groupName inventory initial scopeHashes owners state
          try route candidate fallback = do
            result <- step route candidate
            case result of { Right ReplayOrdinary -> fallback; _ -> ioReturn result }
          canonical = case readGroup contracts of
            Left e -> ioReturn (Left e)
            Right preparedGroup@(slots, prepared) ->
              let ordinary = step OrdinaryCheck preparedGroup
                  indexed = owned && Source.usesIndexedTerms (Source.slotScope slots)
                  arguments =
                    if indexed && Source.sharedArgumentCandidate contracts slots prepared
                      then case readGroup (Source.TrialChecked contracts) of
                        Right actual ->
                          if Source.sharedArgumentReduction prepared (snd actual)
                            then try SharedArgumentCheck actual ordinary
                            else ordinary
                        Left _ -> ordinary
                      else ordinary
               in case Source.refineInferredMixed (occurrences False) slots prepared of
                    Left e -> ioReturn (Left e)
                    Right (Just steps) -> ioReturn (Right (RefinedSteps steps))
                    Right Nothing ->
                      if indexed
                        then case Source.groupedPreparedRoot prepared of
                          Just compact -> try GroupedRootCheck (slots, compact) arguments
                          Nothing -> arguments
                        else arguments
          -- Ordinary lowering can expand a row into many copies before inference.
          -- Keep it delayed until a candidate misses or its checked transaction
          -- asks to replay the original source and report its first diagnostic.
          indexedOwned = owned && Source.usesIndexedTerms (Source.checkedScope contracts)
          localCandidate =
            if indexedOwned
              then case readGroup (Source.LocalEvidenceChecked contracts) of
                Right candidate -> try LocalEvidenceCheck candidate canonical
                Left _ -> canonical
              else canonical
          selected =
            if indexedOwned && length owners == 1
              then case readGroup (Source.GroundDispatchChecked contracts) of
                Right candidate -> try GroundDispatchCheck candidate localCandidate
                Left _ -> localCandidate
              else localCandidate
       in do
            result <- selected
            case result of
              Left e -> ioReturn (Left e)
              Right ReplayOrdinary -> ioReturn (Left "ordinary checking requested a replay")
              Right (RefinedSteps steps) -> runCheckedGroupsWithFilesWithDeps deps memberFile newtypes scriptEntry owned occurrences declarationReads selectData verify audit groupName inventory initial scopeHashes (append steps rest) state
              Right (CheckedStep hashes next) -> runCheckedGroupsWithFilesWithDeps deps memberFile newtypes scriptEntry owned occurrences declarationReads selectData verify audit groupName inventory initial hashes rest next

runOneCheckedGroup = runOneCheckedGroupWithFilesWithDeps NoFunDeps noMemberFile

runOneCheckedGroupWithFiles = runOneCheckedGroupWithFilesWithDeps NoFunDeps

runOneCheckedGroupWithFilesWithDeps deps memberFile newtypes scriptEntry owned occurrences declarationReads selectData verify audit groupName inventory initial scopeHashes owners state route (slots, prepared) =
  let trial = case route of OrdinaryCheck -> False; _ -> True
      grouped = case route of GroupedRootCheck -> True; _ -> False
      argumentTrial = case route of SharedArgumentCheck -> True; _ -> False
      unsignedLocalTrial = case route of
        LocalEvidenceCheck -> isJust (Source.groupAuthority prepared)
        _ -> False
   in case state of
        State session contracts (InferenceCaches declarationFields parameterFields contexts templates payloads contractHash preparedCache evidenceMemo registryMetadata declNodes) objects inferred reused reports statistics ->
          let scope = Source.checkedScope contracts; names = map (Source.declName scope) owners
           in do
                let declarations =
                      selectData
                        inventory
                        (Source.groupMembers prepared)
                        (append (Source.groupBindings prepared) (Source.groupCandidateBindings prepared))
                    group = groupName names
                    rawKey = groupKey InferQuery slots
                graphStarted <- G.clock statistics
                demanded <- demandInputsIndexed newtypes scope initial declNodes parameterFields slots declarations session
                case demanded of
                  Left e -> ioReturn (Left e)
                  Right (candidateNodes, bindingNodes, dataNodes, declNodes1, parameterFields1, ready) -> do
                    source <- preparedInputForWithRegistry registryMetadata owned (Q.referenceTableReading (occurrences True)) preparedCache slots prepared ready
                    case source of
                      Left e -> ioReturn (Left e)
                      Right ((sourceNode, first), nextPreparedCache) -> do
                        let inventoryValue = scopeInventory prepared
                            sharedInventory = emptyScopeInventory inventoryValue
                            sharedScope = sharedInventory && null (Source.candidateIds slots)
                            inventoryKey = if sharedInventory then emptyInventoryKey else G.inputKey (groupKey ScopeInventoryQuery slots)
                            scopeKey = if sharedScope then emptyScopeKey else groupKey ScopeQuery slots
                        scopeInput <- recordScopeMemo sharedInventory (fst scopeHashes) inventoryKey [] inventoryValue first
                        case scopeInput of
                          Left e -> ioReturn (Left e)
                          Right ((scopeLeaf, second), inventoryHash) -> do
                            let candidateReads = map G.edge candidateNodes
                            scoped <-
                              recordScopeMemo
                                sharedScope
                                (snd scopeHashes)
                                scopeKey
                                (G.edge scopeLeaf : candidateReads)
                                (scopeValue inventoryValue candidateReads)
                                second
                            case scoped of
                              Left e -> ioReturn (Left e)
                              Right ((scopeNode, third), scopeHash) -> do
                                let dataIdentity = Separate.pack (map G.nodeHash dataNodes)
                                    environment = case M.lookup compareString dataIdentity contexts of
                                      Just baseEnv -> Right (Open.withParameterInventory parameterFields1 baseEnv, contexts)
                                      Nothing ->
                                        mapEither
                                          (\baseEnv -> (Open.withParameterInventory parameterFields1 baseEnv, M.insert compareString dataIdentity baseEnv contexts))
                                          (Open.environmentFrom declarationFields declarations)
                                case environment of
                                  Left e -> ioReturn (Left e)
                                  Right (env, currentContexts) -> do
                                    let indexed = Source.indexedMembers slots prepared
                                        currentParameters = Source.expectedParameters slots prepared
                                        template =
                                          if Source.usesIndexedTerms scope
                                            then templateInfoFor dataIdentity indexed currentParameters
                                            else Left "template needs indexed declarations"
                                        dataEdges = map G.edge dataNodes
                                        references = append (map G.edge bindingNodes) dataEdges
                                        reads = append [G.edge sourceNode, G.edge scopeNode] references
                                        validated = G.validateExpected rawKey reads third
                                        previous = fst validated
                                        active = snd validated
                                    seq previous (G.elapsed statistics 0 graphStarted)
                                    loadStarted <- G.clock statistics
                                    cached <- case previous of
                                      Nothing -> ioReturn (Left "query is dirty")
                                      Just node -> case G.nodePayload node of
                                        Nothing -> ioReturn (Left "query result is absent")
                                        Just digest -> do
                                          loaded <-
                                            loadRaw
                                              template
                                              declarations
                                              (G.readPayloadBytes active digest)
                                              digest
                                              references
                                              group
                                              env
                                              slots
                                              prepared
                                              owners
                                              names
                                          case loaded of
                                            Left e -> ioReturn (Left e)
                                            Right fragment -> do
                                              fingerprint <-
                                                if verify
                                                  then checkedRawHash template declarations references group fragment
                                                  else ioReturn (Right digest)
                                              ioReturn
                                                ( do
                                                    actual <- fingerprint
                                                    ensure (eqString actual digest) "source query ICH verification failed"
                                                    if audit
                                                      then do
                                                        checked <- auditRaw fragment
                                                        Source.validatePreparedOpen slots prepared checked
                                                        Right checked
                                                      else Right fragment
                                                )
                                    seq cached (G.elapsed statistics 1 loadStarted)
                                    inferStarted <- G.clock statistics
                                    let hit = case cached of Right _ -> True; Left _ -> False
                                        bind reads = Surface.bindIndexedMembersWith (Dependency.occurrenceGlobalIds reads)
                                        compileOwned =
                                          if unsignedLocalTrial
                                            then Inference.compileLocalFileTrialWithDeps (groupFunDeps deps prepared) newtypes
                                            else Inference.compileFileGroupWithDeps (groupFunDeps deps prepared) newtypes False
                                        compiler =
                                          if owned
                                            then compileOwned env (bind Dependency.fileLastDeclarationOccurrences)
                                            else Inference.compileOpenGroupIndexedWithDeps (groupFunDeps deps prepared) newtypes (bind declarationReads)
                                        compile = compileIndexedMemoUsing compiler
                                        raw = case cached of
                                          Right fragment -> Right (fragment, templates)
                                          Left _ -> do
                                            inferredResult <-
                                              if Source.usesIndexedTerms scope
                                                then case template of
                                                  -- templateInfo already resolved these immutable members,
                                                  -- parameters and their complete structural key above.
                                                  Right (TemplateInfo identity parameters members _ _) ->
                                                    compile (Right identity) templates group parameters declarations members
                                                  Left reason -> do
                                                    members <- indexed
                                                    compile (Left reason) templates group currentParameters declarations members
                                                else
                                                  mapEither
                                                    (\fragment -> (fragment, templates))
                                                    ( Inference.compileNamedOpenGroupWithDeps
                                                        (groupFunDeps deps prepared)
                                                        newtypes
                                                        scriptEntry
                                                        group
                                                        [Q.dependencyInterface (Source.groupBindings prepared)]
                                                        declarations
                                                        (Source.groupMembers prepared)
                                                    )
                                            restored <-
                                              if grouped
                                                then Source.restoreRootDictionarySpine prepared (fst inferredResult)
                                                else Right (fst inferredResult)
                                            canonical <- Source.canonicalCheckedOpen restored
                                            Source.validatePreparedOpen slots prepared canonical
                                            Right (canonical, snd inferredResult)
                                    let rejectDiagnostic msg = rejectedStep trial (if trial then msg else attachDiagnosticLocation memberFile scriptEntry prepared msg)
                                    case raw of
                                      Left e -> rejectDiagnostic e
                                      Right (fragment, nextTemplates) -> do
                                        recorded <-
                                          if hit
                                            then case previous of
                                              Just node -> ioReturn (Right ((node, active), payloads))
                                              Nothing -> ioReturn (Left "missing validated source query")
                                            else recordRaw template declarations payloads rawKey reads references group fragment active
                                        G.elapsed statistics 2 inferStarted
                                        finishStarted <- G.clock statistics
                                        case recorded of
                                          Left e -> ioReturn (Left e)
                                          Right ((rawNode, fourth), nextPayloads) ->
                                            case Source.prepareOpenFinish slots contracts prepared fragment of
                                              Left e -> rejectDiagnostic e
                                              Right finish -> do
                                                evidence <-
                                                  resolveRequestsBatchTable
                                                    evidenceReadsFramingLimit
                                                    evidenceMemo
                                                    trial
                                                    env
                                                    slots
                                                    (G.edge scopeNode : dataEdges)
                                                    (G.nodeHash scopeNode)
                                                    (Source.openFinishRequestBatch finish)
                                                    fourth
                                                case evidence of
                                                  Left e -> ioReturn (Left (if trial then e else attachDiagnosticLocation memberFile scriptEntry prepared e))
                                                  Right (answers, evidenceReads, afterEvidence, nextEvidenceMemo) ->
                                                    case Source.completeOpenFinish contracts finish answers of
                                                      Left e -> rejectDiagnostic e
                                                      Right completed@(Source.OpenFinalGroup body delta) ->
                                                        if (argumentTrial && not (Source.fullyDischarged completed))
                                                          || (unsignedLocalTrial && not (Source.localUnsignedDischarged completed))
                                                          then ioReturn (Right ReplayOrdinary)
                                                          else do
                                                            let final = Source.openFinalObject fragment body
                                                            demanded <- case Source.finalParameterIds slots contracts final of
                                                              Left e -> ioReturn (Left e)
                                                              Right ids ->
                                                                -- Validation may restore absent rows, but no provider
                                                                -- between input demand and finalization replaces a
                                                                -- current Binding. Preserve exact order and multiplicity.
                                                                if eqList (\a b -> Source.compareDecl a b == 0) ids (Source.parameterIds slots)
                                                                  then ioReturn (Right (bindingNodes, declNodes1, parameterFields1, afterEvidence))
                                                                  else demandBindingsIndexed scope initial declNodes1 parameterFields1 ids afterEvidence
                                                            case demanded of
                                                              Left e -> ioReturn (Left e)
                                                              Right (finalBindings, declNodes2, parameterFields2, afterInputs) -> do
                                                                let bindingEdges = map G.edge finalBindings
                                                                    finalRefs = append bindingEdges dataEdges
                                                                    reads =
                                                                      append
                                                                        [G.edge rawNode, G.edge sourceNode, G.edge scopeNode]
                                                                        (append evidenceReads bindingEdges)
                                                                content <- finishContentHashFor (verify || audit) template declarations group body final rawNode references finalRefs
                                                                supplied <- case content of
                                                                  Left e -> ioReturn (Left e)
                                                                  Right hash ->
                                                                    recordCheckedFinishTable
                                                                      contractHash
                                                                      declNodes2
                                                                      slots
                                                                      group
                                                                      hash
                                                                      body
                                                                      rawNode
                                                                      references
                                                                      finalRefs
                                                                      evidenceReads
                                                                      delta
                                                                      reads
                                                                      afterInputs
                                                                case supplied of
                                                                  Left e -> ioReturn (Left e)
                                                                  Right (next, nextContractHash, nextDeclNodes) -> do
                                                                    G.elapsed statistics 3 finishStarted
                                                                    ioReturn
                                                                      ( Right
                                                                          ( CheckedStep
                                                                              (inventoryHash, scopeHash)
                                                                              ( State
                                                                                  next
                                                                                  (Source.publishContracts contracts delta)
                                                                                  (InferenceCaches declarationFields parameterFields2 currentContexts nextTemplates nextPayloads nextContractHash nextPreparedCache nextEvidenceMemo registryMetadata nextDeclNodes)
                                                                                  ((group, final, map fst delta) : objects)
                                                                                  (inferred + if hit then 0 else 1)
                                                                                  (reused + if hit then 1 else 0)
                                                                                  ( Q.GroupResult
                                                                                      group
                                                                                      names
                                                                                      hit
                                                                                      (Separate.fingerprint (Q.list Q.encodeSourceContract (map (\(i, c) -> (Source.declName scope i, c)) (sortedDelta slots delta))))
                                                                                      (G.nodeHash rawNode)
                                                                                      : reports
                                                                                  )
                                                                                  statistics
                                                                              )
                                                                          )
                                                                      )

-- Non-incremental checking runs the exact same trial routing, inference,
-- independent X.Check, evidence resolution, and contract publication without
-- creating or touching any QueryGraph, SourceKey, or .mlfqr cache state.
startDirectWithFiles = startDirectGroupsWithDeps NoFunDeps Nothing

startDirectGroups = startDirectGroupsWithDeps NoFunDeps

startDirectGroupsWithDeps deps share memberFile newtypes scriptEntry owned occurrences declarationReads selectData crateId inventory datatypes contracts groups = do
  statistics <- G.profile
  let initial = Source.checkedIndexed contracts
      caches = DirectCaches (Open.declarationInventory datatypes) Open.emptyParameterInventory IS.empty M.empty
  runDirectGroupsWithDeps
    deps
    share
    memberFile
    newtypes
    scriptEntry
    owned
    occurrences
    declarationReads
    selectData
    (Separate.compactOpenGroupName crateId)
    inventory
    initial
    groups
    (DirectState contracts caches [] 0 statistics)

updateParameterInventory scope initial seen params ids = case ids of
  [] -> (seen, params)
  identity : rest ->
    let slotId = V.toInt identity
     in if IS.member slotId seen
          then updateParameterInventory scope initial seen params rest
          else
            let nextSeen = IS.insert slotId seen
                nextParams = case M.lookup Source.compareDecl identity initial of
                  Just contract -> Open.insertParameterInventory (Source.declName scope identity) (Source.contractType contract) params
                  Nothing -> params
             in seq nextSeen (seq nextParams (updateParameterInventory scope initial nextSeen nextParams rest))

-- All indexed paths use the same candidate order and resolver. Build
-- the reachability index only for a managed finish batch with requests.
indexedEvidence make env candidates =
  make
    (Open.dataEnvironment env)
    M.empty
    (map Boundary.candidateTriple candidates)

observeIndexed run declarations givens candidates =
  let resolve = Evidence.indexedResolver declarations givens candidates
   in case run of
        Nothing -> \queries goal -> (queries,resolve goal)
        Just _ ->
          let index = Evidence.buildClassReachIndex candidates
           in \queries goal -> case Evidence.observeClassResolution index resolve goal of
                (result,summary) -> (Cut.combine queries (Cut.observed summary),result)

resolveRequestsDirect trial env slots batch =
  mapEither fst (resolveObservedRequests Nothing trial env slots batch)

resolveObservedRequests run trial env slots (Boundary.RequestBatch candidates requests) =
  case requests of
    [] -> Right ([],Cut.noQueries)
    _ -> case evidenceNames slots candidates of
      Left e -> Left e
      Right _ ->
        let resolver = indexedEvidence (observeIndexed run) env candidates
            walk acc queries remaining = case remaining of
              [] -> Right (reverse acc,queries)
              (ordinal, goal) : rest ->
                let (next,result) = resolver queries goal
                    proceed answer = seq next (walk ((ordinal,answer) : acc) next rest)
                 in case result of
                      Left (Evidence.NoEntailment _) -> proceed Nothing
                      Left (Evidence.InvalidEvidence message) -> if trial then proceed Nothing else Left message
                      Right proof -> proceed (Just proof)
         in walk [] Cut.noQueries requests

-- Observe before completing the finish so an abandoned trial still
-- contributes all its requests, including a swallowed limit failure.
finishRequests run trial env slots batch =
  case resolveObservedRequests run trial env slots batch of
    Left e -> ioReturn (Left e)
    Right (answers,queries) -> do
      Cut.observe run queries
      ioReturn (Right answers)

rejectedDirectStep run trial message =
  if trial then do
    case run of
      Just _ -> if Evidence.isLimitFailure (Evidence.NoEntailment message) || Evidence.isLimitFailure (Evidence.InvalidEvidence message)
        then Cut.observe run Cut.unknownQueries
        else ioReturn ()
      Nothing -> ioReturn ()
    ioReturn (Right DirectReplayOrdinary)
  else ioReturn (Left message)

runCheckedGroupsDirect = runDirectGroupsWithDeps NoFunDeps Nothing

runDirectGroups = runDirectGroupsWithDeps NoFunDeps

runDirectGroupsWithDeps deps share memberFile newtypes scriptEntry owned occurrences declarationReads selectData groupName inventory initial tasks first =
  let run = case share of { Nothing -> Nothing; Just (_,session) -> session }
      seed = case share of
        Nothing -> Nothing
        Just (setup,_) -> case setup inventory of
          (reachable,select) -> Just (reachable,select,M.map reachable initial)
      advance Nothing _ _ = Nothing
      advance (Just (reachable,select,table)) (DirectState contracts _ _ _ _) ids =
          let install acc i = case M.lookup Source.compareDecl i (Source.checkedIndexed contracts) of
                Nothing -> M.delete Source.compareDecl i acc
                Just contract -> M.insert Source.compareDecl i (reachable contract) acc
              updated = foldlStrict install table ids
           in seq updated (Just (reachable,select,updated))
      go cached groups state = case groups of
        [] -> case state of
          DirectState contracts _ objects inferred statistics ->
            ioReturn (Right (DirectResult (reverse objects) contracts inferred statistics))
        (owners, prepare) : rest -> case state of
          DirectState contracts _ _ _ _ ->
            let readGroup input = bindEither (prepare input) (Source.slotPreparedWith (occurrences False) contracts owners)
                step route candidate@(slots, _) =
                  let select = case cached of
                        Nothing -> selectData
                        Just (_,choose,table) -> choose table slots
                   in runOneCheckedGroupDirectWithDeps deps run memberFile newtypes scriptEntry owned declarationReads select groupName inventory initial owners state route candidate
                bypass name next = do
                  Cut.mark run name
                  next
                try route candidate fallback = do
                  result <- step route candidate
                  case result of
                    Right DirectReplayOrdinary -> do
                      Cut.rejected run
                      fallback
                    _ -> ioReturn result
                canonical = case readGroup contracts of
                  Left e -> ioReturn (Left e)
                  Right preparedGroup@(slots, prepared) ->
                    let ordinary = step OrdinaryCheck preparedGroup
                        indexed = owned && Source.usesIndexedTerms (Source.slotScope slots)
                        arguments =
                          if indexed && Source.sharedArgumentCandidate contracts slots prepared
                            then case readGroup (Source.TrialChecked contracts) of
                              Right actual ->
                                if Source.sharedArgumentReduction prepared (snd actual)
                                  then try SharedArgumentCheck actual ordinary
                                  else bypass "unreduced" ordinary
                              Left _ -> bypass "no-arguments" ordinary
                            else ordinary
                     in case Source.refineInferredMixed (occurrences False) slots prepared of
                          Left e -> ioReturn (Left e)
                          Right (Just steps) -> ioReturn (Right (DirectRefinedSteps steps))
                          Right Nothing ->
                            if indexed
                              then case Source.groupedPreparedRoot prepared of
                                Just compact -> try GroupedRootCheck (slots, compact) arguments
                                Nothing -> arguments
                              else arguments
                indexedOwned = owned && Source.usesIndexedTerms (Source.checkedScope contracts)
                localCandidate =
                  if indexedOwned
                    then case readGroup (Source.LocalEvidenceChecked contracts) of
                      Right candidate -> try LocalEvidenceCheck candidate canonical
                      Left _ -> bypass "no-local" canonical
                    else canonical
                selected =
                  if indexedOwned && length owners == 1
                    then case readGroup (Source.GroundDispatchChecked contracts) of
                      Right candidate -> try GroundDispatchCheck candidate localCandidate
                      Left _ -> bypass "no-ground" localCandidate
                    else localCandidate
             in do
                  result <- selected
                  case result of
                    Left e -> ioReturn (Left e)
                    Right DirectReplayOrdinary -> ioReturn (Left "ordinary checking requested a replay")
                    Right (DirectRefinedSteps steps) -> do
                      Cut.mark run "refine"
                      go cached (append steps rest) state
                    Right (DirectForward ids next) ->
                      let updated = advance cached next ids in seq updated (go updated rest next)
                    Right (DirectCheckedStep next@(DirectState _ _ built _ _)) ->
                      case (rest,built) of
                        (_ : _,((_,_,ids),_) : _) ->
                          let updated = advance cached next ids in seq updated (go updated rest next)
                        _ -> go cached rest next
   in go seed tasks first

runOneCheckedGroupDirect = runOneCheckedGroupDirectWithDeps NoFunDeps

runOneCheckedGroupDirectWithDeps ::
  forall p.
  FunDepEnv -> Maybe Cut.Run -> (String -> Maybe String) -> Set String ->
  Maybe String -> Bool -> (SExpr -> [TermRef]) ->
  (p -> [(String,Maybe SAnnotation,SExpr)] -> [(String,XType)] -> [DataDecl]) ->
  ([String] -> String) -> p -> Map (V.Index Declaration) Source.SourceContract ->
  [V.Index Declaration] -> DirectState -> CheckedRoute ->
  (Source.GroupSlots,Source.PreparedGroup) -> IO (Either String DirectCheckedStep)
runOneCheckedGroupDirectWithDeps deps run memberFile newtypes scriptEntry owned declarationReads selectData groupName inventory initial owners state route (slots, prepared) =
  let trial = case route of OrdinaryCheck -> False; _ -> True
      grouped = case route of GroupedRootCheck -> True; _ -> False
      argumentTrial = case route of SharedArgumentCheck -> True; _ -> False
      unsignedLocalTrial = case route of
        LocalEvidenceCheck -> isJust (Source.groupAuthority prepared)
        _ -> False
      compareNames = compareList compareString
   in case state of
        DirectState contracts (DirectCaches declarationFields parameterFields seenParams contexts) objects inferred statistics ->
          let scope = Source.checkedScope contracts
              names = map (Source.declName scope) owners
              group = groupName names
              rejectDiagnostic msg = rejectedDirectStep run trial (if trial then msg else attachDiagnosticLocation memberFile scriptEntry prepared msg)
           in do
                graphStarted <- G.clock statistics
                let declarations =
                      selectData
                        inventory
                        (Source.groupMembers prepared)
                        (append (Source.groupBindings prepared) (Source.groupCandidateBindings prepared))
                case updateParameterInventory scope initial seenParams parameterFields (Source.candidateIds slots) of
                  (seen1, params1) ->
                    case updateParameterInventory scope initial seen1 params1 (Source.parameterIds slots) of
                      (seen2, params2) -> do
                        let dataKey = map D.datatypeName declarations
                            environment = case M.lookup compareNames dataKey contexts of
                              Just baseEnv -> Right (Open.withParameterInventory params2 baseEnv, contexts)
                              Nothing ->
                                mapEither
                                  (\baseEnv -> (Open.withParameterInventory params2 baseEnv, M.insert compareNames dataKey baseEnv contexts))
                                  (Open.environmentFrom declarationFields declarations)
                        seq environment (G.elapsed statistics 0 graphStarted)
                        case environment of
                          Left e -> ioReturn (Left e)
                          Right (env, currentContexts) -> do
                            let syntax = case Cut.syntaxInputs slots prepared of
                                  (refs,source) -> fst (preparedReading True (Q.referenceTableReading (Dependency.fileLastValueOccurrences True))
                                                         hashPrepared Nothing refs source)
                                publish proof restored final delta ids queries keep = do
                                  approved <- Cut.accept run proof scope delta restored queries keep
                                  case approved of
                                    Left e -> ioReturn (Left e)
                                    Right () -> do
                                      let nextContracts = Source.publishContracts contracts delta
                                          ownerIds = map fst delta
                                          nextInferred = if restored then inferred else inferred + 1
                                          nextCaches = DirectCaches declarationFields params2 seen2 currentContexts
                                          next = DirectState nextContracts nextCaches (((group, final, ownerIds), ids) : objects) nextInferred statistics
                                      seq (length ownerIds) (seq next (ioReturn (Right (DirectCheckedStep next))))
                                routeName = case route of
                                  OrdinaryCheck -> "ordinary"
                                  SharedArgumentCheck -> "shared"
                                  GroupedRootCheck -> "grouped"
                                  GroundDispatchCheck -> "ground"
                                  LocalEvidenceCheck -> "evidence"
                                indexed = Source.indexedMembers slots prepared
                                arguments = Source.expectedParameters slots prepared
                                activeDeps = groupFunDeps deps prepared
                                reads = if owned && Source.usesIndexedTerms scope
                                  then case indexed of
                                    Left _ -> Cut.unknownQueries
                                    Right members -> Cut.observed (Inference.summarizeGroupClassQueries activeDeps arguments members)
                                  else Cut.unknownQueries
                            case run of
                              Nothing -> ioReturn ()
                              Just _ -> Cut.observe run reads
                            choice <- Cut.choose run deps routeName newtypes slots prepared contracts declarations syntax
                            case choice of
                              Left e -> ioReturn (Left e)
                              Right (Cut.Forward delta) -> do
                                let nextContracts = Source.publishContracts contracts delta
                                    nextCaches = DirectCaches declarationFields params2 seen2 currentContexts
                                    next = DirectState nextContracts nextCaches objects inferred statistics
                                seq next (ioReturn (Right (DirectForward (map fst delta) next)))
                              Right (Cut.Reuse proof fragment delta ids queries keep) -> publish proof True fragment delta ids queries keep
                              Right (Cut.Infer proof) -> do
                                inferStarted <- G.clock statistics
                                let bind reads = Surface.bindIndexedMembersWith (Dependency.occurrenceGlobalIds reads)
                                    compileOwned =
                                      if unsignedLocalTrial
                                        then Inference.compileLocalFileTrialWithDeps activeDeps newtypes
                                        else Inference.compileFileGroupWithDeps activeDeps newtypes False
                                    compiler =
                                      if owned
                                        then compileOwned env (bind Dependency.fileLastDeclarationOccurrences)
                                        else Inference.compileOpenGroupIndexedWithDeps activeDeps newtypes (bind declarationReads)
                                    lower = do
                                      if Source.usesIndexedTerms scope
                                          then do
                                            members <- indexed
                                            Right (compiler group arguments declarations members)
                                          else
                                            Right (Inference.compileNamedOpenGroupWithDeps activeDeps
                                              newtypes
                                              scriptEntry
                                              group
                                              [Q.dependencyInterface (Source.groupBindings prepared)]
                                              declarations
                                              (Source.groupMembers prepared))
                                    validate inferredFragment = do
                                      restored <-
                                        if grouped
                                          then Source.restoreRootDictionarySpine prepared inferredFragment
                                          else Right inferredFragment
                                      canonical <- Source.canonicalCheckedOpen restored
                                      Source.validatePreparedOpen slots prepared canonical
                                      Right canonical
                                raw <- case lower of
                                  Left e -> ioReturn (Left e)
                                  Right action -> do
                                    Cut.called run
                                    ioReturn (bindEither action validate)
                                seq raw (G.elapsed statistics 2 inferStarted)
                                case raw of
                                  Left e -> rejectDiagnostic e
                                  Right fragment -> do
                                    finishStarted <- G.clock statistics
                                    case Source.prepareOpenFinish slots contracts prepared fragment of
                                      Left e -> rejectDiagnostic e
                                      Right finish -> do
                                        response <- finishRequests run trial env slots (Source.openFinishRequestBatch finish)
                                        case response of
                                          Left e -> ioReturn (Left (if trial then e else attachDiagnosticLocation memberFile scriptEntry prepared e))
                                          Right answers ->
                                            case Source.completeOpenFinish contracts finish answers of
                                              Left e -> rejectDiagnostic e
                                              Right completed@(Source.OpenFinalGroup body delta) ->
                                                if (argumentTrial && not (Source.fullyDischarged completed))
                                                  || (unsignedLocalTrial && not (Source.localUnsignedDischarged completed))
                                                  then ioReturn (Right DirectReplayOrdinary)
                                                  else do
                                                    let final = Source.openFinalObject fragment body
                                                        -- prepareOpenFinish checked every raw name and type
                                                        -- against these IDs, including unused parameters.
                                                        -- A changed body or a competing name needs resolution.
                                                        ordered pairs = case pairs of
                                                          (a,_) : more@((b,_) : _) ->
                                                            compareString (X.nameHint a) (X.nameHint b) < 0 && ordered more
                                                          _ -> True
                                                        resolve = Source.finalParameterIds slots contracts final
                                                        targets = case body of
                                                          Source.AdaptedBody _ -> resolve
                                                          Source.KeepRawBody ->
                                                            if null (Source.candidateIds slots) && ordered (Open.parameters final)
                                                              then Right (Source.parameterIds slots)
                                                              else resolve
                                                    case targets of
                                                      Left e -> ioReturn (Left e)
                                                      Right ids -> do
                                                        -- Both possible ID sets were installed before inference.
                                                        G.elapsed statistics 3 finishStarted
                                                        let keep = case body of
                                                              Source.KeepRawBody -> True
                                                              Source.AdaptedBody _ -> False
                                                        publish proof False final delta ids Cut.noQueries keep

-- One canonical content address for a fragment and its ordered environment,
-- regardless of how it was produced. KeepRawBody proves the body is exactly
-- the one obtained from InferScc. A changed environment invalidates reuse.
finishContentHash recheck group body final rawNode rawRefs finalRefs =
  finishContentHashFor recheck (Left "ordinary fragment") [] group body final rawNode rawRefs finalRefs

finishContentHashFor recheck template declarations group body final rawNode rawRefs finalRefs =
  let same = case body of
        Source.KeepRawBody -> eqList (eqPair eqString eqString) rawRefs finalRefs
        Source.AdaptedBody _ -> False
      rawHash = G.nodeHash rawNode
   in if same && not recheck
        then ioReturn (Right rawHash)
        else do
          hashed <-
            if same
              then checkedRawHash template declarations finalRefs group final
              else G.hashValueUsing W.indexedTextLimits (rawValue finalRefs group final)
          ioReturn
            ( do
                digest <- hashed
                ensure (not same || eqString digest rawHash) "retained final fragment SHA mismatch"
                Right digest
            )

-- The generation binds the FinishScc key and ordered reads to this small
-- value. Reconstruct it from current checked results, so neither a swapped
-- receipt nor a stale index row can supply a result hash. Exported contracts
-- share the same canonical content hashes as their Binding nodes.
sortedDelta slots =
  sortBy
    ( \a b ->
        compareString
          (Source.declName (Source.slotScope slots) (fst a))
          (Source.declName (Source.slotScope slots) (fst b))
    )

-- One successfully encoded, immutable contract value belongs to this run.
-- Exact Value equality reuses its canonical digest; names and dependency
-- reads are recorded independently for every declaration. Only a bounded
-- tree is retained, so deep or large contracts keep the ordinary encoder.
contractHashBudget depth remaining value =
  if depth > 16 || remaining <= 0
    then Nothing
    else case value of
      W.VNode _ children -> contractHashChildren (depth + 1) (remaining - 1) children
      W.VText text -> if stringLength text <= 256 then Just (remaining - 1) else Nothing
      _ -> Just (remaining - 1)

contractHashChildren depth remaining values = case values of
  [] -> Just remaining
  value : rest -> case contractHashBudget depth remaining value of
    Nothing -> Nothing
    Just next -> contractHashChildren depth next rest

sameContractValue left right = case (left, right) of
  (W.VInt a, W.VInt b) -> a == b
  (W.VBits a, W.VBits b) -> a == b
  (W.VText a, W.VText b) -> eqString a b
  (W.VNode a xs, W.VNode b ys) -> a == b && eqList sameContractValue xs ys
  _ -> False

hashContractCached previous value = case previous of
  Just (ContractHash old digest) ->
    if sameContractValue old value
      then ioReturn (Right (digest, previous))
      else hashContractFresh value
  Nothing -> hashContractFresh value

hashContractFresh value = do
  hashed <- G.hashValue value
  ioReturn
    ( mapEither
        ( \digest ->
            ( digest,
              case contractHashBudget 1 128 value of
                Just _ -> Just (ContractHash value digest)
                Nothing -> Nothing
            )
        )
        hashed
    )

encodeContractsCached previous entries = case entries of
  [] -> ioReturn (Right ([], previous))
  (i, contract) : rest -> do
    hashed <- hashContractCached previous (contractValue contract)
    case hashed of
      Left message -> ioReturn (Left message)
      Right (digest, next) -> do
        following <- encodeContractsCached next rest
        ioReturn (mapEither (\(values, final) -> ((i, digest) : values, final)) following)

lookupContractBucket :: W.Value -> [ContractHash] -> Maybe ContractHash
lookupContractBucket value entries = case entries of
  [] -> Nothing
  entry@(ContractHash old _) : rest ->
    if sameContractValue old value then Just entry else lookupContractBucket value rest

hashContractTable :: ContractHashTable -> W.Value -> IO (Either String (String, ContractHashTable))
hashContractTable memo@(ContractHashTable count table) value =
  if count == 0
    then do
      hashed <- G.hashValue value
      ioReturn
        ( mapEither
            ( \digest ->
                let nextMemo = case strictValueHash 16 96 value of
                      Just key ->
                        let nextTable = IM.insert key [ContractHash value digest] table
                         in seq nextTable (ContractHashTable 1 nextTable)
                      Nothing -> memo
                 in (digest, nextMemo)
            )
            hashed
        )
    else case strictValueHash 16 96 value of
      Nothing -> do
        hashed <- G.hashValue value
        ioReturn (mapEither (\digest -> (digest, memo)) hashed)
      Just key ->
        let bucket = case IM.lookup key table of Just xs -> xs; Nothing -> []
         in case lookupContractBucket value bucket of
              Just (ContractHash _ digest) -> ioReturn (Right (digest, memo))
              Nothing -> do
                hashed <- G.hashValue value
                ioReturn
                  ( mapEither
                      ( \digest ->
                          let nextMemo =
                                if count < 128 && length bucket < 4
                                  then
                                    let nextCount = count + 1
                                        nextTable = IM.insert key (ContractHash value digest : bucket) table
                                     in seq nextCount (seq nextTable (ContractHashTable nextCount nextTable))
                                  else memo
                           in (digest, nextMemo)
                      )
                      hashed
                  )

encodeContractsTable :: ContractHashTable -> [(V.Index Declaration, Source.SourceContract)] -> IO (Either String ([(V.Index Declaration, String)], ContractHashTable))
encodeContractsTable initialMemo entries =
  let go memo acc remaining = case remaining of
        [] -> ioReturn (Right (reverse acc, memo))
        (i, contract) : rest -> do
          hashed <- hashContractTable memo (contractValue contract)
          case hashed of
            Left message -> ioReturn (Left message)
            Right (digest, next) -> go next ((i, digest) : acc) rest
   in go initialMemo [] entries

recordCheckedFinishTable previous declNodes slots group fragmentHash body rawNode rawRefs finalRefs evidence delta reads session =
  case (body, delta, evidence) of
    (Source.KeepRawBody, [(i, contract)], []) ->
      if eqString fragmentHash (G.nodeHash rawNode) && eqList (eqPair eqString eqString) rawRefs finalRefs
        then do
          hashed <- hashContractTable previous (contractValue contract)
          ioReturn
            ( mapEither
                ( \(digest, next) ->
                    let recorded =
                          G.recordDigest
                            (bindingKey (Source.slotScope slots) i)
                            reads
                            Nothing
                            digest
                            Nothing
                            session
                        nextNodes = IM.insert (V.toInt i) (fst recorded) declNodes
                     in seq nextNodes (snd recorded, next, nextNodes)
                )
                hashed
            )
        else recordFinishTable previous declNodes slots group fragmentHash delta reads session
    _ -> recordFinishTable previous declNodes slots group fragmentHash delta reads session

recordFinishTable previous declNodes slots group fragmentHash delta reads session = do
  encoded <- encodeContractsTable previous (sortedDelta slots delta)
  case encoded of
    Left e -> ioReturn (Left e)
    Right (entries, nextHash) -> do
      let scope = Source.slotScope slots
          contracts = map (\(i, digest) -> (Source.declName scope i, digest)) entries
          receipt = W.VNode 427 [W.VText group, W.VText fragmentHash, A.toList (A.toPair A.toText A.toText) contracts]
          binding dependency (current, nodes) (i, digest) =
            let recorded =
                  G.recordDigest
                    (bindingKey scope i)
                    [dependency]
                    Nothing
                    digest
                    Nothing
                    current
                nextNodes = IM.insert (V.toInt i) (fst recorded) nodes
             in seq nextNodes (snd recorded, nextNodes)
      recorded <- recordRebuilt (groupKey FinishQuery slots) reads receipt session
      ioReturn
        ( mapEither
            ( \(finish, next) ->
                case foldlStrict (binding (G.edge finish)) (next, declNodes) entries of
                  (finalSession, finalNodes) -> (finalSession, nextHash, finalNodes)
            )
            recorded
        )

-- A singleton, unadapted result has no separate final body to persist.
-- Its Binding records every dependency of the finalization provider, not
-- just the raw result hash. Metadata-only edits remain observable even when
-- they leave the raw body/result hash unchanged. All checking and content
-- verification above have already run; other groups retain FinishScc.
recordCheckedFinish previous slots group fragmentHash body rawNode rawRefs finalRefs evidence delta reads session =
  case (body, delta, evidence) of
    (Source.KeepRawBody, [(i, contract)], []) ->
      if eqString fragmentHash (G.nodeHash rawNode) && eqList (eqPair eqString eqString) rawRefs finalRefs
        then do
          hashed <- hashContractCached previous (contractValue contract)
          ioReturn
            ( mapEither
                ( \(digest, next) ->
                    ( snd
                        ( G.recordDigest
                            (bindingKey (Source.slotScope slots) i)
                            reads
                            Nothing
                            digest
                            Nothing
                            session
                        ),
                      next
                    )
                )
                hashed
            )
        else recordFinishCached previous slots group fragmentHash delta reads session
    _ -> recordFinishCached previous slots group fragmentHash delta reads session

recordFinish slots group fragmentHash delta reads session = do
  result <- recordFinishCached Nothing slots group fragmentHash delta reads session
  ioReturn (mapEither fst result)

recordFinishCached previous slots group fragmentHash delta reads session = do
  encoded <- encodeContractsCached previous (sortedDelta slots delta)
  case encoded of
    Left e -> ioReturn (Left e)
    Right (entries, nextHash) -> do
      let scope = Source.slotScope slots
          contracts = map (\(i, digest) -> (Source.declName scope i, digest)) entries
          receipt = W.VNode 427 [W.VText group, W.VText fragmentHash, A.toList (A.toPair A.toText A.toText) contracts]
          binding dependency current (i, digest) =
            snd
              ( G.recordDigest
                  (bindingKey scope i)
                  [dependency]
                  Nothing
                  digest
                  Nothing
                  current
              )
      -- These values are rebuilt from current checked contracts on every run.
      -- Only InferScc and Evidence payloads are read from disk. Keep all value
      -- hashes and dependency edges in the generation, without unused files.
      recorded <- recordRebuilt (groupKey FinishQuery slots) reads receipt session
      ioReturn
        ( mapEither
            ( \(finish, next) ->
                (foldlStrict (binding (G.edge finish)) next entries, nextHash)
            )
            recorded
        )

checkedResult (State session contracts _ objects inferred reused reports _) =
  (reverse objects, Q.QueryReport inferred reused (reverse reports), contracts, session)

result state = case checkedResult state of
  (fragments, report, contracts, session) ->
    (map (\(n, f, _) -> (n, f)) fragments, report, Source.checkedNamed contracts, session)

statistics (State _ _ _ _ _ _ _ stats) = stats

data EvidenceQuery = EvidenceQuery Source.GroupSlots Int XType

evidenceKey (EvidenceQuery slots site goal) =
  G.key
    "Evidence"
    (Separate.pack [groupIdentity slots, showInt site, Pretty.prettyType (Separate.normalType goal)])

-- Resolve the checked boundary's candidate binders once, in the exact
-- declared order. Negative identities in the payload are evidence-local
-- ordinals, never the compilation's numeric declaration slots.
evidenceNames slots candidates = do
  let ids = Source.candidateIds slots; scope = Source.slotScope slots
  ensure (length ids == length candidates) "evidence candidate inventory changed"
  traverseEither
    ( \(index, (i, candidate)) -> do
        let name = Boundary.candidateName candidate; stable = Source.declStable scope i
        ensure (eqString (X.nameHint name) (Source.declName scope i)) "evidence candidate declaration mismatch"
        Right (name, XName (0 - index - 1) stable)
    )
    (zip (range 0 (length ids - 1)) (zip ids candidates))

-- The provider still reads its own Scope query key. Stored evidence may
-- share a proof across owners with exactly the same scope content and data
-- dependencies. The individual ordered reads are checked before decoding.
evidencePayloadReads refs = case refs of
  (key, digest) : rest -> case Separate.unpack key of
    Right ["Scope", _] -> (G.key "EvidenceScopeContent" "", digest) : rest
    _ -> refs
  [] -> []

evidenceReadsVersion :: String
evidenceReadsVersion = "MLF-EvidenceReads-v1"

evidenceReadsDigestKey :: String
evidenceReadsDigestKey = G.key "EvidenceReadsDigest" ""

evidenceReadsFramingLimit :: Int
evidenceReadsFramingLimit = W.maxBytes W.defaultLimits / 4

data EvidenceReadsMode
  = EvidenceReadsDigest String
  | EvidenceReadsLegacy

sameEvidenceReadsMode :: EvidenceReadsMode -> EvidenceReadsMode -> Bool
sameEvidenceReadsMode a b = case (a, b) of
  (EvidenceReadsDigest x, EvidenceReadsDigest y) -> eqString x y
  (EvidenceReadsLegacy, EvidenceReadsLegacy) -> True
  _ -> False

evidencePayloadRefs :: EvidenceReadsMode -> [(String, String)] -> [(String, String)]
evidencePayloadRefs mode refs = case mode of
  EvidenceReadsDigest digest -> [(evidenceReadsDigestKey, digest)]
  EvidenceReadsLegacy -> refs

flattenReadPairs :: [(String, String)] -> [String] -> [String]
flattenReadPairs pairs acc = case pairs of
  [] -> reverse acc
  (k, v) : rest -> flattenReadPairs rest (v : k : acc)

evidenceReadsFields :: [(String, String)] -> [String]
evidenceReadsFields canonical =
  evidenceReadsVersion : flattenReadPairs canonical []

hashEvidenceReadsWith :: Int -> [(String, String)] -> IO (Either String EvidenceReadsMode)
hashEvidenceReadsWith limit canonical =
  let fields = evidenceReadsFields canonical
   in case framedSize limit 0 fields of
        Nothing -> ioReturn (Right EvidenceReadsLegacy)
        Just _ -> do
          hashed <- hashTextFields fields
          ioReturn (mapEither EvidenceReadsDigest hashed)

hashEvidenceReads :: [(String, String)] -> IO (Either String EvidenceReadsMode)
hashEvidenceReads = hashEvidenceReadsWith evidenceReadsFramingLimit

sameEvidenceReads = eqList (eqPair eqString eqString)

data StoredEvidence = StoredEvidence W.Value XTerm String ByteArray

data EvidenceMemo
  = EvidenceMemo
      EvidenceReadsMode
      [(String, String)]
      [Boundary.Candidate]
      [(XName, XName)]
      StoredEvidence

sameEvidenceName a b = X.equalName a b && eqString (X.nameHint a) (X.nameHint b)

sameEvidenceCandidate a b = case (Boundary.candidateTriple a, Boundary.candidateTriple b) of
  ((role, _, ty), (other, _, expected)) ->
    Evidence.sameRole role other
      && sameContractValue (A.toXType ty) (A.toXType expected)

reverseEvidenceNames = map (\(a, b) -> (b, a))

evidenceForBatch mode memo refs candidates aliases = case memo of
  Just (EvidenceMemo oldMode oldRefs oldCandidates oldAliases (StoredEvidence goal proof digest bytes)) ->
    if sameEvidenceReadsMode oldMode mode
      && sameEvidenceReads oldRefs refs
      && eqList sameEvidenceCandidate oldCandidates candidates
      && eqList (\a b -> sameEvidenceName (snd a) (snd b)) oldAliases aliases
      then Just (StoredEvidence goal (renameEvidence (reverseEvidenceNames aliases) proof) digest bytes)
      else Nothing
  Nothing -> Nothing

persistEvidenceMemo mode refs candidates aliases (StoredEvidence goal proof digest bytes) =
  EvidenceMemo mode refs candidates aliases (StoredEvidence goal (renameEvidence aliases proof) digest bytes)

renameEvidence aliases proof =
  let names = M.fromList X.compareName aliases
   in Separate.mapTerm (\n -> M.findWithDefault X.compareName n n names) (\a -> a) proof

evidenceValue goal references aliases answer =
  let canonical = mapOptional (renameEvidence aliases) answer
   in W.VNode
        426
        [ A.toXType (Separate.normalType goal),
          A.toList (A.toPair A.toText A.toText) references,
          A.toMaybe A.toXTerm canonical
        ]

decodeEvidence = decodeEvidenceWith EvidenceReadsLegacy

-- The digest mode must come from hashing the current complete dependencies'
-- evidencePayloadReads for the same batch; EvidenceReadsLegacy disables
-- digest-marker matching and accepts only legacy raw or canonical lists.
decodeEvidenceWith mode graph goal references aliases = do
  root <- case W.graphRoots graph of [root] -> Right root; _ -> Left "evidence root count"
  value <- W.lookupGraphNode graph root
  case value of
    W.GNode 426 [g, rs, p] -> do
      savedGoal <- A.fromGraphXType graph g
      ensure (T.alphaEq savedGoal goal) "evidence goal changed"
      raw <- A.decodeGraphValue (A.ShapeList (A.ShapePair A.ShapeText A.ShapeText)) graph rs
      savedReferences <- A.expectList (A.expectPair A.expectText A.expectText) raw
      let matchesReferences = case savedReferences of
            [(k, d)] ->
              if eqString k evidenceReadsDigestKey
                then
                  G.validHash d
                    && case mode of
                      EvidenceReadsDigest expected -> eqString d expected
                      EvidenceReadsLegacy -> False
                else sameEvidenceReads savedReferences references || sameEvidenceReads savedReferences (evidencePayloadReads references)
            _ ->
              not (any (\(k, _) -> eqString k evidenceReadsDigestKey) savedReferences)
                && (sameEvidenceReads savedReferences references || sameEvidenceReads savedReferences (evidencePayloadReads references))
      ensure matchesReferences "evidence environment changed"
      decoded <- A.decodeGraphValue (A.ShapeMaybe A.ShapeXTerm) graph p
      proof <- A.expectMaybe A.expectXTerm decoded
      let replacements = M.fromList X.compareName (map (\(a, b) -> (b, a)) aliases)
      Right (mapOptional (Separate.mapTerm (\n -> M.findWithDefault X.compareName n n replacements) (\a -> a)) proof)
    _ -> Left "invalid stable evidence record"

resolveRequests = resolveRequestsUsing False

resolveRequestsUsing trial env slots dependencies requests session = case requests of
  [] -> ioReturn (Right ([], [], session))
  (ordinal, goal, candidates) : rest -> do
    first <-
      resolveRequestsBatch
        Nothing
        trial
        env
        slots
        dependencies
        (Boundary.RequestBatch candidates [(ordinal, goal)])
        session
    case first of
      Left e -> ioReturn (Left e)
      Right (answers, reads, next, _) -> do
        following <- resolveRequestsUsing trial env slots dependencies rest next
        ioReturn
          ( mapEither
              ( \(tail, more, final) ->
                  (append answers tail, append reads more, final)
              )
              following
          )

-- The checked plan supplies one ordered candidate environment for all its
-- requests. Admit that environment and map its binders once, then record
-- each source site with its complete current reads.
resolveRequestsBatch = resolveRequestsBatchWith evidenceReadsFramingLimit

resolveRequestsBatchWith framingLimit memo trial env slots dependencies (Boundary.RequestBatch candidates requests) session =
  case requests of
    [] -> ioReturn (Right ([], [], session, memo))
    _ -> case evidenceNames slots candidates of
      Left e -> ioReturn (Left e)
      Right aliases -> do
        let refs = evidencePayloadReads dependencies
        hashedReads <- hashEvidenceReadsWith framingLimit refs
        case hashedReads of
          Left e -> ioReturn (Left e)
          Right mode ->
            let payloadRefs = evidencePayloadRefs mode refs
                enabled = not trial && length candidates <= 128
                retained = if enabled then evidenceForBatch mode memo refs candidates aliases else Nothing
                group = groupIdentity slots
                resolver = indexedEvidence Evidence.indexedResolver env candidates
                walk proofMemo remaining active = case remaining of
                  [] ->
                    ioReturn
                      ( Right
                          ( [],
                            [],
                            active,
                            case proofMemo of
                              Nothing -> memo
                              Just proof -> Just (persistEvidenceMemo mode refs candidates aliases proof)
                          )
                      )
                  (ordinal, goal) : rest -> do
                    let normal = Separate.normalType goal
                        goalValue = A.toXType normal
                        wanted = G.key "Evidence" (Separate.pack [group, showInt ordinal, Pretty.prettyType normal])
                        validated = G.validateExpected wanted dependencies active
                        previous = fst validated
                        current = snd validated
                        publish digest bytes = G.recordDigest wanted dependencies (Just digest) digest (Just bytes) current
                        proceed proof next (node, updated) = do
                          tail <- walk next rest updated
                          ioReturn
                            ( mapEither
                                ( \(answers, edges, final, remembered) ->
                                    ((ordinal, proof) : answers, G.edge node : edges, final, remembered)
                                )
                                tail
                            )
                        fresh = case resolver goal of
                          Left (Evidence.NoEntailment _) -> Right Nothing
                          Left (Evidence.InvalidEvidence message) -> if trial then Right Nothing else Left message
                          Right proof -> Right (Just proof)
                        record = case fresh of
                          Left e -> ioReturn (Left e)
                          Right proof -> do
                            encoded <- G.encodeHashed (evidenceValue goal payloadRefs aliases proof)
                            case encoded of
                              Left e -> ioReturn (Left e)
                              Right (digest, bytes) -> do
                                next <- case proof of
                                  Just checked ->
                                    if not enabled
                                      then ioReturn proofMemo
                                      else do
                                        size <- lengthByteArray bytes
                                        ioReturn
                                          ( if size <= 65536
                                              then case contractHashBudget 1 128 goalValue of
                                                Just _ -> Just (StoredEvidence goalValue checked digest bytes)
                                                Nothing -> proofMemo
                                              else proofMemo
                                          )
                                  Nothing -> ioReturn proofMemo
                                proceed proof next (publish digest bytes)
                    cached <- case previous of
                      Nothing -> ioReturn (Left "dirty evidence query")
                      Just node -> case G.nodePayload node of
                        Nothing -> ioReturn (Left "missing evidence payload")
                        Just digest -> do
                          read <- G.readPayloadValue current digest
                          ioReturn (bindEither read (\graph -> decodeEvidenceWith mode graph goal dependencies aliases))
                    case cached of
                      Right proof -> case previous of
                        Just node -> proceed proof proofMemo (node, current)
                        Nothing -> ioReturn (Left "evidence validation invariant")
                      Left _ -> case proofMemo of
                        Just (StoredEvidence saved proof digest bytes) ->
                          if sameContractValue saved goalValue
                            then proceed (Just proof) proofMemo (publish digest bytes)
                            else record
                        Nothing -> record
             in walk retained requests session

renameEvidenceMap :: Map XName XName -> XTerm -> XTerm
renameEvidenceMap names proof =
  Separate.mapTerm (\n -> M.findWithDefault X.compareName n n names) (\a -> a) proof

lookupStoredEvidence :: W.Value -> [StoredEvidence] -> Maybe StoredEvidence
lookupStoredEvidence goalValue entries = case entries of
  [] -> Nothing
  entry@(StoredEvidence saved _ _ _) : rest ->
    if sameContractValue saved goalValue then Just entry else lookupStoredEvidence goalValue rest

sameEvidenceBatch ::
  EvidenceReadsMode ->
  [(String, String)] ->
  [Boundary.Candidate] ->
  [(XName, XName)] ->
  EvidenceBatchBucket ->
  Bool
sameEvidenceBatch mode refs candidates aliases (EvidenceBatchBucket oldMode oldRefs oldCandidates oldAliases _ _) =
  sameEvidenceReadsMode oldMode mode
    && sameEvidenceReads oldRefs refs
    && eqList sameEvidenceCandidate oldCandidates candidates
    && eqList (\a b -> sameEvidenceName (snd a) (snd b)) oldAliases aliases

extractEvidenceBatch ::
  EvidenceReadsMode ->
  [(String, String)] ->
  [Boundary.Candidate] ->
  [(XName, XName)] ->
  [EvidenceBatchBucket] ->
  (Maybe EvidenceBatchBucket, [EvidenceBatchBucket])
extractEvidenceBatch mode refs candidates aliases buckets =
  let go acc remaining = case remaining of
        [] -> (Nothing, reverse acc)
        bucket : rest ->
          if sameEvidenceBatch mode refs candidates aliases bucket
            then (Just bucket, append (reverse acc) rest)
            else go (bucket : acc) rest
   in go [] buckets

takeBounded :: forall a. Int -> [a] -> [a]
takeBounded limit xs =
  let go n acc remaining =
        if n <= 0
          then reverse acc
          else case remaining of
            [] -> reverse acc
            x : rest -> go (n - 1) (x : acc) rest
   in go limit [] xs

lookupReadsDigest :: String -> Int -> [(String, String)] -> [ReadsDigestEntry] -> Maybe EvidenceReadsMode
lookupReadsDigest scopeHash refLen refs entries = case entries of
  [] -> Nothing
  ReadsDigestEntry oldScope oldLen oldRefs oldMode : rest ->
    if oldLen == refLen && eqString oldScope scopeHash && sameEvidenceReads oldRefs refs
      then Just oldMode
      else lookupReadsDigest scopeHash refLen refs rest

evidenceBucketCount :: EvidenceBatchBucket -> Int
evidenceBucketCount (EvidenceBatchBucket _ _ _ _ _ bCount) = bCount

sumEvidenceBuckets :: [EvidenceBatchBucket] -> Int
sumEvidenceBuckets = foldlStrict (\acc bucket -> acc + evidenceBucketCount bucket) 0

resolveRequestsBatchTable ::
  Int ->
  EvidenceTable ->
  Bool ->
  Open.Environment ->
  Source.GroupSlots ->
  [(String, String)] ->
  String ->
  Boundary.RequestBatch ->
  G.Session ->
  IO (Either String ([(Int, Maybe XTerm)], [(String, String)], G.Session, EvidenceTable))
resolveRequestsBatchTable framingLimit table@(EvidenceTable totalCount buckets readsMemo) trial env slots dependencies scopeHash (Boundary.RequestBatch candidates requests) session =
  case requests of
    [] -> ioReturn (Right ([], [], session, table))
    _ -> case evidenceNames slots candidates of
      Left e -> ioReturn (Left e)
      Right aliases -> do
        let refs = evidencePayloadReads dependencies
            refLen = length refs
        hashedReads <-
          if not trial && framingLimit == evidenceReadsFramingLimit
            then case lookupReadsDigest scopeHash refLen refs readsMemo of
              Just oldMode -> ioReturn (Right (oldMode, readsMemo))
              Nothing -> do
                freshMode <- hashEvidenceReadsWith framingLimit refs
                ioReturn
                  ( mapEither
                      (\m -> (m, takeBounded 8 (ReadsDigestEntry scopeHash refLen refs m : readsMemo)))
                      freshMode
                  )
            else do
              freshMode <- hashEvidenceReadsWith framingLimit refs
              ioReturn (mapEither (\m -> (m, readsMemo)) freshMode)
        case hashedReads of
          Left e -> ioReturn (Left e)
          Right (mode, nextReadsMemo) ->
            let payloadRefs = evidencePayloadRefs mode refs
                enabled = not trial && length candidates <= 128
                extracted =
                  if enabled
                    then extractEvidenceBatch mode refs candidates aliases buckets
                    else (Nothing, buckets)
                (initialGoalMap, initialBucketCount, otherBuckets) = case extracted of
                  (Just (EvidenceBatchBucket _ _ _ _ gMap bCount), rest) -> (gMap, bCount, rest)
                  (Nothing, rest) -> (IM.empty, 0, rest)
                forwardAliasMap = M.fromList X.compareName aliases
                reverseAliasMap = M.fromList X.compareName (reverseEvidenceNames aliases)
                group = groupIdentity slots
                resolver = indexedEvidence Evidence.indexedResolver env candidates
                finishTable gMap bCount added =
                  if trial
                    then table
                    else
                      if not enabled
                        then EvidenceTable totalCount buckets nextReadsMemo
                        else
                          if not added && isNothing (fst extracted)
                            then EvidenceTable totalCount buckets nextReadsMemo
                            else
                              let updatedBucket = EvidenceBatchBucket mode refs candidates aliases gMap bCount
                                  nextBuckets = takeBounded 6 (updatedBucket : otherBuckets)
                                  nextTotal = sumEvidenceBuckets nextBuckets
                               in seq nextTotal (EvidenceTable nextTotal nextBuckets nextReadsMemo)
                walk gMap bCount curTotal added revAnswers revEdges remaining active = case remaining of
                  [] ->
                    ioReturn
                      ( Right
                          ( reverse revAnswers,
                            reverse revEdges,
                            active,
                            finishTable gMap bCount added
                          )
                      )
                  (ordinal, goal) : rest -> do
                    let normal = Separate.normalType goal
                        goalValue = A.toXType normal
                        wanted = G.key "Evidence" (Separate.pack [group, showInt ordinal, Pretty.prettyType normal])
                        validated = G.validateExpected wanted dependencies active
                        previous = fst validated
                        current = snd validated
                        publish digest bytes = G.recordDigest wanted dependencies (Just digest) digest (Just bytes) current
                        proceed proof nextMap nextBCount nextTotal nextAdded (node, updated) =
                          seq
                            nextMap
                            ( seq
                                nextBCount
                                ( seq
                                    nextTotal
                                    ( walk
                                        nextMap
                                        nextBCount
                                        nextTotal
                                        nextAdded
                                        ((ordinal, proof) : revAnswers)
                                        (G.edge node : revEdges)
                                        rest
                                        updated
                                    )
                                )
                            )
                        fresh = case resolver goal of
                          Left (Evidence.NoEntailment _) -> Right Nothing
                          Left (Evidence.InvalidEvidence message) -> if trial then Right Nothing else Left message
                          Right proof -> Right (Just proof)
                        record allowInsert knownKey = case fresh of
                          Left e -> ioReturn (Left e)
                          Right proof -> do
                            encoded <- G.encodeHashed (evidenceValue goal payloadRefs aliases proof)
                            case encoded of
                              Left e -> ioReturn (Left e)
                              Right (digest, bytes) -> do
                                memoRes <- case proof of
                                  Just checked ->
                                    if not allowInsert || not enabled || curTotal >= 256 || bCount >= 128
                                      then ioReturn (gMap, bCount, curTotal, added)
                                      else do
                                        size <- lengthByteArray bytes
                                        if size > 32768
                                          then ioReturn (gMap, bCount, curTotal, added)
                                          else
                                            let keyOpt = case knownKey of
                                                  Just k -> Just k
                                                  Nothing -> strictValueHash 16 96 goalValue
                                             in ioReturn
                                                  ( case keyOpt of
                                                      Just goalKey ->
                                                        let bucketList = case IM.lookup goalKey gMap of Just xs -> xs; Nothing -> []
                                                         in if length bucketList < 4
                                                              then
                                                                let stored = StoredEvidence goalValue (renameEvidenceMap forwardAliasMap checked) digest bytes
                                                                 in (IM.insert goalKey (stored : bucketList) gMap, bCount + 1, curTotal + 1, True)
                                                              else (gMap, bCount, curTotal, added)
                                                      Nothing -> (gMap, bCount, curTotal, added)
                                                  )
                                  Nothing -> ioReturn (gMap, bCount, curTotal, added)
                                case memoRes of
                                  (nextMap, nextBCount, nextTotal, nextAdded) ->
                                    proceed proof nextMap nextBCount nextTotal nextAdded (publish digest bytes)
                    cached <- case previous of
                      Nothing -> ioReturn (Left "dirty evidence query")
                      Just node -> case G.nodePayload node of
                        Nothing -> ioReturn (Left "missing evidence payload")
                        Just digest -> do
                          read <- G.readPayloadValue current digest
                          ioReturn (bindEither read (\graph -> decodeEvidenceWith mode graph goal dependencies aliases))
                    case cached of
                      Right proof -> case previous of
                        Just node -> proceed proof gMap bCount curTotal added (node, current)
                        Nothing -> ioReturn (Left "evidence validation invariant")
                      Left _ ->
                        if enabled && bCount > 0
                          then case strictValueHash 16 96 goalValue of
                            Nothing -> record False Nothing
                            Just goalKey ->
                              let bucketList = case IM.lookup goalKey gMap of Just xs -> xs; Nothing -> []
                               in case lookupStoredEvidence goalValue bucketList of
                                    Just (StoredEvidence _ canonicalProof digest bytes) ->
                                      proceed (Just (renameEvidenceMap reverseAliasMap canonicalProof)) gMap bCount curTotal added (publish digest bytes)
                                    Nothing -> record True (Just goalKey)
                          else record enabled Nothing
             in walk initialGoalMap initialBucketCount totalCount False [] [] requests session

-- The standalone source-root boundary publishes only after every SCC has
-- completed. CrateSession uses compile/result and owns the later IO boundary.
compileSourceGroups verify crateId directory imports protected plan = do
  let cache = Q.cachePath directory
  code <- Q.cacheCommand ["/bin/mkdir", "-p", cache]
  if code /= 0
    then ioReturn (Left "cannot create source query directory")
    else do
      lock <- acquireFileLock (cache ++ "/.lock")
      computed <-
        catchIOError
          ( do
              executable <- getExecutablePath
              compiler <- fileDigest executable
              run <- compile verify crateId compiler cache imports protected plan
              case run of
                Left e -> ioReturn (Left e)
                Right state -> case result state of
                  (objects, report, contracts, session) -> do
                    published <- G.publish session
                    ioReturn (mapEither (\_ -> (objects, report, contracts)) published)
          )
          (\e -> ioReturn (Left (textFromChars (ioeGetErrorString e))))
      releaseFileLock lock
      ioReturn computed
