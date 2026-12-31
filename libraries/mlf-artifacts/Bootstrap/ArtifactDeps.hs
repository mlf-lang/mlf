-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Private incremental observations. A DP block conveys neither authority
-- nor completeness. Replay the old demand against both admitted interfaces,
-- including the current scope of a name that used to have no candidates.
module Bootstrap.ArtifactDeps
  ( DepSet (..),
    Guard (..),
    Body (..),
    Relay (..),
    Emission (..),
    Probe (..),
    Stage (..),
    Answer (..),
    Facet (..),
    Aspect (..),
    Use (..),
    Site (..),
    Candidate (..),
    Route (..),
    Selection (..),
    Snapshot (..),
    Admission (..),
    Coherence (..),
    Selectors (..),
    Decision (..),
    Reason (..),
    Forward (..),
    Materialize (..),
    compareDepSet,
    compareProbe,
    compareUse,
    checkDemand,
    checkLinks,
    retain,
    Budget,
    start,
    encode,
    decode,
    encodeMany,
    decodeMany,
    writeStream,
    foldStream,
    StreamHeaderV2 (..),
    OwnerEntryV2 (..),
    ScopeImportV2 (..),
    ScopePlanV2 (..),
    FacetV2 (..),
    ClassInstV2 (..),
    AnswerV2 (..),
    ProbeV2 (..),
    UseV2 (..),
    CandidateV2 (..),
    SiteV2 (..),
    BodyModeV2 (..),
    GroupV2 (..),
    TablesV2 (..),
    StreamWriterV2,
    hexToBytes32,
    bytes32ToHex,
    withStreamWriterV2,
    tryStreamWriterV2,
    writeOwnerV2,
    writeScopeV2,
    writeSymbolV2,
    writeFacetV2,
    writeClassInstV2,
    writeGroupV2,
    foldStreamV2,
    foldSnapshotV2,
  )
where

import qualified Bootstrap.ArtifactOwners as O
import Bootstrap.ArtifactReader (checked, require)
import qualified Bootstrap.ArtifactReader as R
import qualified Bootstrap.BinaryCodec as W
import qualified Bootstrap.Host as Host
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.Module as F
import qualified Bootstrap.Primitive as P
import qualified Bootstrap.Std as L
import qualified Bootstrap.Types as T
import MLF.Primitive

-- Exact framed keys or digests of canonical, independently checked projections.
-- Guard fields cover owner, configuration/builtins, consumer source/import plan
-- and inference SCC. Physical slots and offsets never identify a public name.
data Guard = Guard O.Owner String String String

data Body = KeepRaw | AdaptedBody

data Relay = Relay String

data Emission = Emission String

data DepSet = DepSet Guard Body [Probe] [Use] [Site] Relay Emission

-- Scope includes qualification, local shadowing and the ordered import paths.
-- Spelling retains its qualifier. Multiple has at least two sorted keys and
-- a zero (no selection) or one-based index into that set.
data Stage = Ordinary | Implicit | Fixity | Child | Metadata | Export | Generated

data Probe = Probe !Int Stage F.ModuleSpace String Answer

data Answer = Miss | Hit O.Key Facet | Multiple [O.Key] !Int

-- The common single read travels next to its lookup. Use carries extra
-- facets, implicit links and restricted support. Identity reads no scheme.
-- Observed holds the exact signature, callStack protection and ordered
-- contractClasses projection. Empty predicates are represented by "".
data Aspect = Scheme | Nominal | Layout | Field | Synonym | Method | Class | Instance | Fixities | Projection

data Facet = Identity | Observed Aspect String !Bool String

data Use = Use O.Symbol Facet

-- Givens are ordered. Candidate order and multiplicity, reachability and the
-- active mask are significant even if the same dictionary would still win.
data Site = Site String String [String] [Candidate] Selection

data Candidate = Candidate Route O.Symbol String !Bool !Bool

data Route = Superclass | Dictionary | Default | Derived

data Selection = Absent | Given !Int | Chosen !Int

-- A Snapshot is the projection for exactly the recorded demand. Replay
-- selector validation and global coherence independently of that projection.
-- Admitted includes current owner/rights, private slots and complete coverage.
data Admission = Unavailable | Incomplete | Denied | Admitted

data Selectors = InvalidSelectors | ValidSelectors

data Coherence = Overlap | Coherent

data Snapshot = Snapshot Admission Selectors Coherence DepSet

data Forward = SamePorts | RefreshPorts

data Materialize = SameOutput | Repack

data Decision = Green Forward Materialize | Red Reason

data Reason
  = MissingProof
  | AuthorityChanged
  | SelectorFailed
  | Inconsistent
  | StaleRecord
  | GuardChanged
  | LookupChanged
  | ContractChanged
  | EvidenceChanged
  | NeedsAdaptation

-- For inter-module demand, admit every observed origin through this
-- generation's independently assembled inventory. Negative probes need
-- scope replay, not an owner lookup. Inaccessible candidates stay in the
-- search trace but cannot authorize a link. The caller still verifies TY,
-- DC and the complete import plan, including locally shadowed names.
checkDemand :: O.Inventory -> DepSet -> T.Either String ()
checkDemand inventory (DepSet (Guard caller _ _ _) _ ps us es _ _) = do
  probes ps
  checkLinks inventory caller us
  sites es
  where
    exposed key facet = checkLink inventory caller (O.Exposed key) facet
    bucket keys = case keys of
      [] -> T.Right ()
      key : rest -> case exposed key Identity of
        T.Left message -> T.Left message
        T.Right _ -> bucket rest
    probes rows = case rows of
      [] -> T.Right ()
      Probe _ _ _ _ answer : rest ->
        let result = case answer of
              Miss -> T.Right ()
              Hit key facet -> exposed key facet
              Multiple keys _ -> bucket keys
         in case result of
              T.Left message -> T.Left message
              T.Right _ -> probes rest
    candidates rows = case rows of
      [] -> T.Right ()
      Candidate _ symbol _ reachable enabled : rest ->
        if reachable && enabled
          then case checkLink inventory caller symbol Identity of
            T.Left message -> T.Left message
            T.Right _ -> candidates rest
          else candidates rest
    sites rows = case rows of
      [] -> T.Right ()
      Site _ _ _ cs _ : rest -> case candidates cs of
        T.Left message -> T.Left message
        T.Right _ -> sites rest

checkLink :: O.Inventory -> O.Owner -> O.Symbol -> Facet -> T.Either String ()
checkLink inventory caller symbol facet = case O.resolve inventory caller (O.Link symbol) of
  T.Left message -> T.Left message
  T.Right contract -> case facet of
    Observed Scheme _ flag _ -> case contract of
      O.Scheme _ actual -> if sameFlag flag actual then T.Right () else T.Left "DP protection"
      O.Nominal -> T.Left "DP scheme"
    _ -> T.Right ()

checkLinks :: O.Inventory -> O.Owner -> [Use] -> T.Either String ()
checkLinks inventory caller uses = case uses of
  [] -> T.Right ()
  Use symbol facet : rest -> case checkLink inventory caller symbol facet of
    T.Left message -> T.Left message
    T.Right _ -> checkLinks inventory caller rest

stageCode :: Stage -> Int
stageCode stage = case stage of
  Ordinary -> 0
  Implicit -> 1
  Fixity -> 2
  Child -> 3
  Metadata -> 4
  Export -> 5
  Generated -> 6

aspectCode :: Aspect -> Int
aspectCode aspect = case aspect of
  Scheme -> 1
  Nominal -> 2
  Layout -> 3
  Field -> 4
  Synonym -> 5
  Method -> 6
  Class -> 7
  Instance -> 8
  Fixities -> 9
  Projection -> 10

routeCode :: Route -> Int
routeCode route = case route of
  Superclass -> 0
  Dictionary -> 1
  Default -> 2
  Derived -> 3

facetCode :: Facet -> Int
facetCode facet = case facet of
  Identity -> 0
  Observed kind _ _ _ -> aspectCode kind

compareProbe :: Probe -> Probe -> Int
compareProbe (Probe a b c d _) (Probe x y z w _) =
  if a /= x
    then L.compareInt a x
    else
      if stageCode b /= stageCode y
        then L.compareInt (stageCode b) (stageCode y)
        else if F.spaceCode c /= F.spaceCode z then F.compareSpace c z else compareString d w

compareUse :: Use -> Use -> Int
compareUse (Use x f) (Use y g) =
  let order = O.compareSymbol x y
   in if order == 0 then L.compareInt (facetCode f) (facetCode g) else order

compareOrigin :: O.Key -> O.Key -> Int
compareOrigin (O.Key a e) (O.Key b f) =
  let order = compareString a b
   in if order == 0 then F.compareEntity e f else order

sameList :: forall a. (a -> a -> Bool) -> [a] -> [a] -> Bool
sameList equal xs ys = case xs of
  [] -> case ys of
    [] -> True
    _ -> False
  x : more -> case ys of
    [] -> False
    y : rest -> if equal x y then sameList equal more rest else False

sameFlag :: Bool -> Bool -> Bool
sameFlag a b = if a then b else L.not b

sameFacet :: Facet -> Facet -> Bool
sameFacet a b = case (a, b) of
  (Identity, Identity) -> True
  (Observed k t f p, Observed l u g q) ->
    aspectCode k == aspectCode l && sameFlag f g && eqString t u && eqString p q
  _ -> False

sameOrigin :: O.Key -> O.Key -> Bool
sameOrigin (O.Key p (F.Entity m n r)) (O.Key q (F.Entity v w t)) =
  eqString p q && eqString m v && eqString n w && F.compareRole r t == 0

sameAnswer :: Answer -> Answer -> Bool
sameAnswer a b = case (a, b) of
  (Miss, Miss) -> True
  (Hit x f, Hit y g) -> sameOrigin x y && sameFacet f g
  (Multiple xs i, Multiple ys j) -> i == j && sameList sameOrigin xs ys
  _ -> False

sameProbe :: Probe -> Probe -> Bool
sameProbe (Probe a b c d x) (Probe e f g h y) =
  a == e && stageCode b == stageCode f && F.spaceCode c == F.spaceCode g && eqString d h && sameAnswer x y

sameUse :: Use -> Use -> Bool
sameUse (Use x f) (Use y g) = O.compareSymbol x y == 0 && sameFacet f g

sameCandidate :: Candidate -> Candidate -> Bool
sameCandidate (Candidate a x h r m) (Candidate b y k s n) =
  routeCode a
    == routeCode b
    && O.compareSymbol x y
    == 0
    && eqString h k
    && sameFlag r s
    && sameFlag m n

sameSelection :: Selection -> Selection -> Bool
sameSelection a b = case (a, b) of
  (Absent, Absent) -> True
  (Given i, Given j) -> i == j
  (Chosen i, Chosen j) -> i == j
  _ -> False

sameSite :: Site -> Site -> Bool
sameSite (Site a b gs cs s) (Site x y hs ds t) =
  eqString a x
    && eqString b y
    && sameSelection s t
    && sameList eqString gs hs
    && sameList sameCandidate cs ds

sameGuard :: Guard -> Guard -> Bool
sameGuard (Guard o a b c) (Guard p x y z) =
  O.compareOwner o p == 0 && eqString a x && eqString b y && eqString c z

-- A record carrying an adapted body is never a reuse proof, even against
-- itself. Store the marker and independent publication surfaces alone
-- when the caller has no other use for the diagnostic observations.
retain :: DepSet -> DepSet
retain row@(DepSet guard body _ _ _ relay emission) = case body of
  KeepRaw -> row
  AdaptedBody -> DepSet guard AdaptedBody [] [] [] relay emission

-- Check old provenance before using any successful comparison result.
-- Invalid global coherence or selectors may never be masked by an
-- unrelated local miss. Changed relay or emission still needs publication.
compareDepSet :: DepSet -> Snapshot -> Snapshot -> Decision
compareDepSet saved old current = case current of
  Snapshot _ _ Overlap _ -> Red Inconsistent
  Snapshot _ InvalidSelectors _ _ -> Red SelectorFailed
  Snapshot Denied _ _ _ -> Red AuthorityChanged
  Snapshot Admitted ValidSelectors Coherent now -> case old of
    Snapshot Admitted ValidSelectors Coherent original -> case difference saved original of
      Green SamePorts SameOutput -> difference original now
      Red NeedsAdaptation -> Red NeedsAdaptation
      _ -> Red StaleRecord
    _ -> Red MissingProof
  _ -> Red MissingProof

-- The cold mismatch path distinguishes a changed contract from a change
-- of scope, origin or winning name without a second walk on a green hit.
sameResolution :: Probe -> Probe -> Bool
sameResolution a@(Probe _ _ _ _ x) b@(Probe _ _ _ _ y) =
  compareProbe a b == 0 && case (x, y) of
    (Hit k _, Hit l _) -> sameOrigin k l
    _ -> sameAnswer x y

difference :: DepSet -> DepSet -> Decision
difference
  (DepSet g body ps us es (Relay r) (Emission e))
  (DepSet h next qs vs fs (Relay s) (Emission f)) =
    case (body, next) of
      (KeepRaw, KeepRaw) ->
        if L.not (sameGuard g h)
          then Red GuardChanged
          else
            if L.not (sameList sameProbe ps qs)
              then if sameList sameResolution ps qs then Red ContractChanged else Red LookupChanged
              else
                if L.not (sameList sameUse us vs)
                  then Red ContractChanged
                  else
                    if L.not (sameList sameSite es fs)
                      then Red EvidenceChanged
                      else
                        Green
                          (if eqString r s then SamePorts else RefreshPorts)
                          (if eqString e f then SameOutput else Repack)
      _ -> Red NeedsAdaptation

-- DP v1 uses no local slots, sharing, unbounded nesting or recursive terms.
-- Counts, indices and UTF-8 byte lengths are minimal unsigned LEB128.
-- Every vector cell reserves one symbol, node and edge. Total text and work are
-- bounded by the wire bytes (no expansion). Thread the residual budget
-- across a generation. A digest match does not authorize the contents.
data Budget = Budget !Int !Int !Int

start :: W.Limits -> Int -> T.Either String Budget
start limits package =
  if R.withinLimits limits && package >= 0 && package <= 268435456
    then
      let bytes = L.min package (L.min (W.maxBytes limits) (L.min (W.maxTotalSymbolBytes limits) (W.maxExpandedWork limits)))
          items = L.min (W.maxSymbols limits) (L.min (W.maxNodes limits) (W.maxEdges limits))
       in T.Right (Budget bytes items (W.maxSymbolBytes limits))
    else T.Left "DP limits"

-- Strictly sorted sets only. Evidence vectors are sequences, not sets.
-- The same validation is applied to caller-built and decoded values.
ordered :: forall a. (a -> a -> Int) -> (a -> Int -> Int) -> [a] -> Int -> Int
ordered order cost xs left = case xs of
  [] -> left
  x : rest -> loop x rest (cost x (left - 1))
  where
    loop prev rows n =
      if n < 0
        then 0 - 1
        else case rows of
          [] -> n
          y : ys ->
            if order prev y >= 0
              then 0 - 1
              else let next = cost y (n - 1) in seq next (loop y ys next)

checkProbe :: Probe -> Int -> Int
checkProbe (Probe scope _ space _ answer) n =
  let matches (O.Key _ e) = F.compareSpace space (F.space e) == 0
      check k left = if matches k then left else 0 - 1
   in if scope < 0
        then 0 - 1
        else case answer of
          Miss -> n
          Hit k _ -> check k n
          Multiple keys rank ->
            let left = ordered compareOrigin check keys n
             in if left >= 0 && n - left >= 2 && rank >= 0 && rank <= n - left then left else 0 - 1

-- Do not demand the tail after the first excess cell, or even the next
-- vector when the preceding one already exceeded the allowance.
chargeCells :: forall a. Int -> [a] -> Int
chargeCells n xs =
  if n < 0
    then 0 - 1
    else case W.boundedLength n xs of
      T.Left _ -> 0 - 1
      T.Right count -> n - count

checkSite :: Site -> Int -> Int
checkSite (Site _ _ givens candidates selected) n =
  let after = chargeCells n givens
      left = chargeCells after candidates
      active i cs = case cs of
        [] -> False
        Candidate _ _ _ reachable enabled : rest ->
          if i == 0 then reachable && enabled else let j = i - 1 in seq j (active j rest)
      valid = case selected of
        Absent -> True
        Given i -> i >= 0 && i < n - after
        Chosen i -> i >= 0 && i < after - left && active i candidates
   in if left >= 0 && valid then left else 0 - 1

validate :: Budget -> DepSet -> T.Either String Int
validate (Budget _ items _) (DepSet _ _ ps us es _ _) =
  let a = ordered compareProbe checkProbe ps items
      b = ordered compareUse (\_ n -> n) us a
      compareSite (Site x _ _ _ _) (Site y _ _ _ _) = compareString x y
      c = ordered compareSite checkSite es b
   in if c < 0 then T.Left "DP order, selection or count" else T.Right c

data Out = Out !Int !Int

tag :: Out -> Int -> IO ()
tag (Out buf _) = byteBufPutU8 buf

word :: Out -> Int -> IO ()
word (Out buf _) n =
  if n < 0 then require False "DP index" else byteBufPutVarInt buf n

putText :: Out -> Bool -> String -> IO ()
putText (Out buf bound) allowEmpty value =
  let size = stringUtf8Length value
   in if size > bound || (size == 0 && L.not allowEmpty)
        then require False "DP text"
        else do
          byteBufPutVarInt buf size
          byteBufPutUtf8 buf value

name :: Out -> String -> IO ()
name out = putText out False

flag :: Out -> Bool -> IO ()
flag out b = tag out (if b then 1 else 0)

vector :: forall a. Out -> (Out -> a -> IO ()) -> [a] -> IO ()
vector out put xs = do
  word out (L.length xs)
  let go rows = case rows of
        [] -> ioReturn ()
        x : rest -> do
          put out x
          go rest
  go xs

putOwner :: Out -> O.Owner -> IO ()
putOwner out (O.Owner package owner) = do
  name out package
  name out owner

putKey :: Out -> O.Key -> IO ()
putKey out (O.Key package (F.Entity owner spelling role)) = do
  name out package
  name out owner
  name out spelling
  tag out (F.roleCode role)
  case role of
    F.Constructor parent -> name out parent
    F.Method parent -> name out parent
    F.FieldSelector parent -> name out parent
    F.Boolean b -> flag out b
    F.Primitive p -> word out (P.primitiveCode p)
    _ -> ioReturn ()

putSymbol :: Out -> O.Symbol -> IO ()
putSymbol out sym = case sym of
  O.Exposed key -> put 0 key
  O.Restricted support -> case support of
    O.Layout key -> put 1 key
    O.Wrapper key -> put 2 key
    O.DefaultMethod key -> put 3 key
    O.Superclass key i -> do
      put 4 key
      word out i
    -- DP v1 predates restricted method selectors. Never mislabel a selector
    -- as a method or issue an incomplete receipt for an unsupported edge.
    O.MethodSelector _ -> require False "DP v1 method selector"
    O.Dictionary owner headKey -> do
      tag out 5
      putOwner out owner
      name out headKey
  where
    put n key = do
      tag out n
      putKey out key

putFacet :: Out -> Facet -> IO ()
putFacet out facet = do
  tag out (facetCode facet)
  case facet of
    Identity -> ioReturn ()
    Observed _ signature protected classes -> do
      name out signature
      flag out protected
      putText out True classes

putProbe :: Out -> Probe -> IO ()
putProbe out (Probe scope stage space spelling answer) = do
  word out scope
  tag out (stageCode stage * 2 + F.spaceCode space)
  name out spelling
  case answer of
    Miss -> tag out 0
    Hit key facet -> do
      tag out 1
      putKey out key
      putFacet out facet
    Multiple keys rank -> do
      tag out 2
      vector out putKey keys
      word out rank

putUse :: Out -> Use -> IO ()
putUse out (Use symbol facet) = do
  putSymbol out symbol
  putFacet out facet

putCandidate :: Out -> Candidate -> IO ()
putCandidate out (Candidate route symbol key reachable enabled) = do
  tag out (routeCode route)
  putSymbol out symbol
  name out key
  flag out reachable
  flag out enabled

putSite :: Out -> Site -> IO ()
putSite out (Site site context givens candidates selected) = do
  name out site
  name out context
  vector out name givens
  vector out putCandidate candidates
  case selected of
    Absent -> tag out 0
    Given index -> do
      tag out 1
      word out index
    Chosen index -> do
      tag out 2
      word out index

writeBlock :: Out -> DepSet -> IO ()
writeBlock out@(Out buf _) (DepSet (Guard owner epoch source scc) body ps us es (Relay r) (Emission e)) = do
  byteBufPutUtf8 buf "DP"
  tag out 1
  byteBufPutUtf8 buf "\0\0\0\0"
  putOwner out owner
  name out epoch
  name out source
  name out scc
  name out r
  name out e
  flag out (case body of KeepRaw -> False; AdaptedBody -> True)
  vector out putProbe ps
  vector out putUse us
  vector out putSite es

need :: forall a. T.Either String a -> IO a
need = L.either (\e -> ioError (userError (textToChars e))) (\x -> seq x (ioReturn x))

attempt :: forall a. IO a -> IO (T.Either String a)
attempt act =
  catchIOError
    (act >>= \v -> ioReturn (T.Right v))
    (\err -> ioReturn (T.Left (textFromChars (ioeGetErrorString err))))

-- Little-endian CRC-32 with bytes 3..6 zeroed, only for accidental
-- corruption. Mutate the private result before exposing it to the caller.
encode :: Budget -> DepSet -> IO (T.Either String (ByteArray, Budget))
encode budget@(Budget bytes _ width) deps = case validate budget deps of
  T.Left message -> ioReturn (T.Left message)
  T.Right remaining ->
    attempt
      ( do
          buf <- checked (newByteBufOrError (L.min bytes 4096) bytes)
          catchIOError
            ( do
                writeBlock (Out buf width) deps
                dataBytes <- checked (byteBufFinishOrError buf)
                n <- lengthByteArray dataBytes
                crc <- byteArrayCRC32 dataBytes 3 4
                let install i = writeByteArray dataBytes (3 + i) (andInt 255 (unsignedShiftRInt crc (8 * i)))
                install 0
                install 1
                install 2
                install 3
                ioReturn (dataBytes, Budget (bytes - n) remaining width)
            )
            ( \err -> do
                byteBufAbort buf
                ioError err
            )
      )

readText :: Budget -> Bool -> W.Read String
readText (Budget _ _ width) allowEmpty = do
  size <- W.getNat width
  bits <- W.remainingBits
  W.checkRead ((allowEmpty || size > 0) && size <= quotInt bits 8) "DP text"
  if size <= 4096
    then W.getUtf8 size
    else
      W.Read
        ( \(W.Cursor bytes position end) -> do
            raw <- newByteArray size 0
            message <- copyByteArraySliceOrError (raw, 0) (bytes, quotInt position 8) size
            if eqString message ""
              then do
                result <- W.strictUtf8 size raw
                case result of
                  T.Left e -> ioReturn (T.Left e)
                  T.Right text -> ioReturn (T.Right (text, W.Cursor bytes (position + size * 8) end))
              else ioReturn (T.Left message)
        )

getName :: Budget -> W.Read String
getName budget = readText budget False

getIndex :: W.Read Int
getIndex = W.getNat 9223372036854775807

getTag :: W.Read Int
getTag = W.getBits 8

getFlag :: W.Read Bool
getFlag = do
  n <- getTag
  W.checkRead (n <= 1) "DP flag"
  W.returnRead (n == 1)

-- Reserve every cell before reading the first element. Nested sets draw
-- from the same balance and cannot restart the module's allowance.
getVector :: forall a. Budget -> (Budget -> W.Read (a, Budget)) -> W.Read ([a], Budget)
getVector (Budget bytes items width) item = do
  count <- W.getNat items
  bits <- W.remainingBits
  W.checkRead (count <= quotInt bits 8) "DP count"
  let loop n acc current =
        if n == 0
          then let values = L.reverse acc in seq values (W.returnRead (values, current))
          else do
            (x, remaining) <- item current
            let next = n - 1
                more = x : acc
            seq x (seq next (seq more (seq remaining (loop next more remaining))))
  loop count [] (Budget bytes (items - count) width)

leaf :: forall a. (Budget -> W.Read a) -> Budget -> W.Read (a, Budget)
leaf item budget = do
  x <- item budget
  W.returnRead (x, budget)

getOwner :: Budget -> W.Read O.Owner
getOwner budget = do
  package <- getName budget
  owner <- getName budget
  W.returnRead (O.Owner package owner)

getRole :: Budget -> W.Read F.Role
getRole budget = do
  n <- getTag
  let named make = do
        parent <- getName budget
        W.returnRead (make parent)
  case n of
    0 -> W.returnRead F.Value
    1 -> W.returnRead F.Datatype
    2 -> W.returnRead F.Class
    3 -> named F.Constructor
    4 -> named F.Method
    5 -> W.returnRead F.BuiltinType
    6 -> do
      code <- getIndex
      case L.find (\p -> P.primitiveCode p == code) P.allPrimitives of
        T.Just p -> W.returnRead (F.Primitive p)
        T.Nothing -> W.failRead "DP primitive"
    7 -> do
      b <- getFlag
      W.returnRead (F.Boolean b)
    8 -> W.returnRead F.ManagedConstraint
    9 -> W.returnRead F.TypeSynonym
    10 -> named F.FieldSelector
    _ -> W.failRead "DP role"

getKey :: Budget -> W.Read O.Key
getKey budget = do
  package <- getName budget
  owner <- getName budget
  spelling <- getName budget
  role <- getRole budget
  W.returnRead (O.Key package (F.Entity owner spelling role))

getSymbol :: Budget -> W.Read O.Symbol
getSymbol budget = do
  n <- getTag
  let simple make = do
        key <- getKey budget
        W.returnRead (make key)
  case n of
    0 -> simple O.Exposed
    1 -> simple (\k -> O.Restricted (O.Layout k))
    2 -> simple (\k -> O.Restricted (O.Wrapper k))
    3 -> simple (\k -> O.Restricted (O.DefaultMethod k))
    4 -> do
      key <- getKey budget
      i <- getIndex
      W.returnRead (O.Restricted (O.Superclass key i))
    5 -> do
      owner <- getOwner budget
      headKey <- getName budget
      W.returnRead (O.Restricted (O.Dictionary owner headKey))
    _ -> W.failRead "DP symbol"

getAspect :: Int -> W.Read Aspect
getAspect n = case n of
  1 -> W.returnRead Scheme
  2 -> W.returnRead Nominal
  3 -> W.returnRead Layout
  4 -> W.returnRead Field
  5 -> W.returnRead Synonym
  6 -> W.returnRead Method
  7 -> W.returnRead Class
  8 -> W.returnRead Instance
  9 -> W.returnRead Fixities
  10 -> W.returnRead Projection
  _ -> W.failRead "DP facet"

getFacet :: Budget -> W.Read Facet
getFacet budget = do
  n <- getTag
  if n == 0
    then W.returnRead Identity
    else do
      aspect <- getAspect n
      signature <- getName budget
      protected <- getFlag
      classes <- readText budget True
      W.returnRead (Observed aspect signature protected classes)

getStage :: Int -> W.Read Stage
getStage n = case n of
  0 -> W.returnRead Ordinary
  1 -> W.returnRead Implicit
  2 -> W.returnRead Fixity
  3 -> W.returnRead Child
  4 -> W.returnRead Metadata
  5 -> W.returnRead Export
  6 -> W.returnRead Generated
  _ -> W.failRead "DP stage"

getProbe :: Budget -> W.Read (Probe, Budget)
getProbe budget = do
  scope <- getIndex
  code <- getTag
  stage <- getStage (quotInt code 2)
  spelling <- getName budget
  n <- getTag
  (answer, left) <- case n of
    0 -> W.returnRead (Miss, budget)
    1 -> do
      key <- getKey budget
      facet <- getFacet budget
      W.returnRead (Hit key facet, budget)
    2 -> do
      (keys, rest) <- getVector budget (leaf getKey)
      rank <- getIndex
      W.returnRead (Multiple keys rank, rest)
    _ -> W.failRead "DP answer"
  W.returnRead (Probe scope stage (if remInt code 2 == 0 then F.Terms else F.Types) spelling answer, left)

getUse :: Budget -> W.Read Use
getUse budget = do
  symbol <- getSymbol budget
  facet <- getFacet budget
  W.returnRead (Use symbol facet)

getCandidate :: Budget -> W.Read Candidate
getCandidate budget = do
  n <- getTag
  route <- case n of
    0 -> W.returnRead Superclass
    1 -> W.returnRead Dictionary
    2 -> W.returnRead Default
    3 -> W.returnRead Derived
    _ -> W.failRead "DP route"
  symbol <- getSymbol budget
  key <- getName budget
  reachable <- getFlag
  enabled <- getFlag
  W.returnRead (Candidate route symbol key reachable enabled)

getSite :: Budget -> W.Read (Site, Budget)
getSite budget = do
  site <- getName budget
  context <- getName budget
  (givens, remaining) <- getVector budget (leaf getName)
  (candidates, left) <- getVector remaining (leaf getCandidate)
  n <- getTag
  selected <- case n of
    0 -> W.returnRead Absent
    1 -> do
      i <- getIndex
      W.returnRead (Given i)
    2 -> do
      i <- getIndex
      W.returnRead (Chosen i)
    _ -> W.failRead "DP selection"
  W.returnRead (Site site context givens candidates selected, left)

readBlock :: Budget -> Int -> W.Read (DepSet, Int)
readBlock budget crc = do
  -- Little endian D, P, version 1.
  magic <- W.getBits 24
  expected <- W.getBits 32
  W.checkRead (magic == 68 + 80 * 256 + 65536 && expected == crc) "DP header or checksum"
  owner <- getOwner budget
  epoch <- getName budget
  source <- getName budget
  scc <- getName budget
  r <- getName budget
  e <- getName budget
  adapted <- getFlag
  (ps, p) <- getVector budget getProbe
  (us, q) <- getVector p (leaf getUse)
  (es, Budget _ remaining _) <- getVector q getSite
  let deps =
        DepSet
          (Guard owner epoch source scc)
          (if adapted then AdaptedBody else KeepRaw)
          ps
          us
          es
          (Relay r)
          (Emission e)
  left <- W.liftEither (validate budget deps)
  W.checkRead (left == remaining) "DP accounting"
  W.returnRead (deps, left)

decode :: Budget -> ByteArray -> IO (T.Either String (DepSet, Budget))
decode budget@(Budget bytes _ width) blob = do
  size <- lengthByteArray blob
  if size < 7 || size > bytes
    then ioReturn (T.Left "DP size")
    else do
      actual <- byteArrayCRC32 blob 3 4
      parsed <- W.runSection blob 0 size (readBlock budget actual)
      case parsed of
        T.Left message -> ioReturn (T.Left message)
        T.Right (deps, remaining) -> ioReturn (T.Right (deps, Budget (bytes - size) remaining width))

-- Multi-record operations charge a cell per row, in addition to its
-- vectors. Even an empty observation consumes both bytes and work.
-- A changed source or compiler does not create a second slot for an SCC.
data Previous = First | After O.Owner String

advance :: Previous -> DepSet -> IO Previous
advance previous (DepSet (Guard owner _ _ group) _ _ _ _ _ _) = do
  case previous of
    First -> ioReturn ()
    After lastOwner lastGroup ->
      let order = O.compareOwner lastOwner owner
       in require (order < 0 || (order == 0 && compareString lastGroup group < 0)) "DP record order"
  seq owner (seq group (ioReturn (After owner group)))

reserve :: Int -> Budget -> IO Budget
reserve overhead (Budget bytes items width) = do
  require (bytes >= overhead && items > 0) "DP record budget"
  ioReturn (Budget (bytes - overhead) (items - 1) width)

-- In-memory convenience for an already delimited vector of DP v1 blocks.
-- Callers with a live producer should use writeStream instead.
many :: forall a b. (Budget -> a -> IO (DepSet, b, Budget)) -> Budget -> [a] -> IO (T.Either String ([b], Budget))
many convert initial rows = attempt (loop First initial rows [])
  where
    loop previous budget rest acc = case rest of
      [] -> ioReturn (L.reverse acc, budget)
      x : xs -> do
        available <- reserve 0 budget
        (row, value, left) <- convert available x
        key <- advance previous row
        let next = value : acc
        seq next (seq key (seq left (loop key left xs next)))

encodeMany :: Budget -> [DepSet] -> IO (T.Either String ([ByteArray], Budget))
encodeMany =
  many
    ( \budget row -> do
        (bytes, left) <- encode budget row >>= need
        ioReturn (row, bytes, left)
    )

decodeMany :: Budget -> [ByteArray] -> IO (T.Either String ([DepSet], Budget))
decodeMany =
  many
    ( \budget bytes -> do
        (row, left) <- decode budget bytes >>= need
        ioReturn (row, row, left)
    )

-- Stream v1, deliberately distinct from a single DP v1 record.
-- 16-byte header, (positive u32le length, DP v1)*, zero u32le, u32le
-- count, lowercase hex SHA-256 of all preceding bytes including the header.
-- A digest detects corruption. As with the inner CRC, it cannot confer
-- authority or establish freshness. Bind the stream to the admitted pair
-- and query generation under the caller's lock.
streamHeader :: IO ByteArray
streamHeader = byteArrayFromString "MLF-DP-STREAM\0\1\0"

streamBudget :: Int -> Budget -> IO Budget
streamBudget limit (Budget bytes items width) = do
  require (limit > 0 && limit <= 67108864 && bytes >= 88) "DP stream limits"
  ioReturn (Budget (bytes - 88) items width)

little :: Int -> IO ByteArray
little n = do
  bytes <- newByteArray 4 0
  let put i = writeByteArray bytes i (andInt 255 (unsignedShiftRInt n (8 * i)))
  put 0
  put 1
  put 2
  put 3
  ioReturn bytes

checkIO :: IO String -> IO ()
checkIO action = do
  message <- action
  require (eqString message "") message

withFile :: forall a. Int -> IO a -> IO a
withFile file action = withFileResult file action >>= need

-- A producer's refusal is recoverable only after a successful close.
withFileResult :: forall a. Int -> IO a -> IO (T.Either String a)
withFileResult file action = do
  result <- attempt action
  checkIO (closeByteHandleOrError file)
  ioReturn result

-- Stage on the destination filesystem. Never truncate an existing file or
-- reuse a predictable staging path. Only remove a directory we allocated.
atomic :: forall a. String -> (Int -> IO a) -> IO a
atomic path emit = stage path emit >>= need

stage :: forall a. String -> (Int -> IO a) -> IO (T.Either String a)
stage path emit = do
  -- remove-tree requires a host-absolute path even when mkdtemp and
  -- rename accept a relative one. Check before staging or calling next.
  windows <- Host.isWindows
  let n = stringLength path
      first = stringCodeAt path 0
      absolute = if windows then Host.separator first || Host.driveRoot path else first == 47
  require (n > 0 && absolute && L.not (Host.hasNul path 0) && L.not (Host.separator (stringCodeAt path (n - 1)))) "DP output path"
  let request args = processSupervisor (Host.packProcessFields ("MLF-PROCESS-1" : args))
      stem = concatString path ".stage-"
      size = stringLength stem
  raw <- request ["mkdtemp", stem]
  let dir = stringSlice raw 2 (size + 12)
      hex i = let n = stringCodeAt dir (size + i) in (n >= 48 && n <= 57) || (n >= 97 && n <= 102)
  require
    ( stringLength raw
        == size
        + 15
        && eqString (stringSlice raw 0 (size + 2)) (concatString "0\0" stem)
        && stringCodeAt raw (size + 14)
        == 0
        && L.all hex (L.range 0 11)
    )
    "DP staging directory"
  let temporary = concatString dir "/stream"
  result <-
    attempt
      ( do
          file <- checked (openByteWriterOrError temporary)
          result <- withFileResult file (emit file)
          case result of
            T.Left _ -> ioReturn result
            T.Right _ -> do
              checkIO (Host.renameNative temporary path)
              ioReturn result
      )
  removed <- request ["remove-tree", dir]
  require (eqString removed "0\0") (concatString "DP cleanup failed: " dir)
  need result

-- Pull one record at a time to an absolute file path. Nothing signals EOF.
-- Producers should report failures via Left or IOError. Both trigger
-- cleanup. Other exceptions and asynchronous cancellation can bypass it.
-- Until rename succeeds the destination is untouched. A cleanup error
-- after rename returns Left even though the new file is already visible.
-- The limit caps each ByteBuf before encoding. Only the current row and
-- previous ordering key survive a write, apart from the producer's state.
writeStream :: forall s. Budget -> Int -> String -> (s -> IO (T.Either String (T.Maybe (DepSet, s)))) -> s -> IO (T.Either String Budget)
writeStream initial limit path next seed =
  attempt
    ( do
        budget <- streamBudget limit initial
        header <- streamHeader
        atomic
          path
          ( \file -> do
              let output bytes n = checkIO (writeByteSliceOrError file bytes (0, n))
                  send h bytes n = do
                    checkIO (sha256FeedOrError h bytes (0, n))
                    output bytes n
                  number h n = do
                    bytes <- little n
                    send h bytes 4
                  loop h previous count current state = do
                    item <- next state >>= need
                    case item of
                      T.Nothing -> do
                        number h 0
                        number h count
                        ioReturn current
                      T.Just (row, rest) -> do
                        key <- advance previous row
                        Budget bytes items width <- reserve 4 current
                        let bound = L.min bytes limit
                        (blob, Budget left remaining _) <- encode (Budget bound items width) row >>= need
                        n <- lengthByteArray blob
                        number h n
                        send h blob n
                        let balance = Budget (bytes - bound + left) remaining width
                            total = count + 1
                        seq key (seq total (seq balance (seq rest (loop h key total balance rest))))
              output header 16
              (final, seal) <- R.withDigest "" header (\h -> loop h First 0 budget seed)
              digest <- byteArrayFromString seal
              output digest 64
              ioReturn final
          )
    )

-- The reducer is pure. Keep only a strict summary, returned *only* after
-- count, exact EOF, checksum, digest and close all succeed. Hash the same
-- buffers that were decoded, without a second pass or reopening the path.
foldStream :: forall a. Budget -> Int -> String -> (a -> DepSet -> T.Either String a) -> a -> IO (T.Either String (a, Budget))
foldStream initial@(Budget cap _ _) limit path step seed =
  attempt
    ( do
        budget <- streamBudget limit initial
        (file, size) <- checked (openByteReaderOrError path cap)
        withFile
          file
          ( do
              require (size >= 88) "DP stream truncated"
              header <- checked (readByteRangeOrError file 0 16)
              expected <- streamHeader
              ok <- byteArrayEqual header expected
              require ok "DP stream header"
              let end = size - 72
                  takeBytes h offset n = do
                    bytes <- checked (readByteRangeOrError file offset n)
                    checkIO (sha256FeedOrError h bytes (0, n))
                    ioReturn bytes
                  number h offset = do
                    bytes <- takeBytes h offset 4
                    W.runSection bytes 0 4 (W.getBits 32) >>= need
                  loop h offset previous count current acc = do
                    require (offset <= end) "DP stream position"
                    n <- number h offset
                    if n == 0
                      then do
                        require (offset == end) "DP stream trailing bytes"
                        total <- number h (offset + 4)
                        require (total == count) "DP stream count"
                        ioReturn (acc, current)
                      else do
                        available@(Budget bytes _ _) <- reserve 4 current
                        require (n >= 7 && n <= limit && n <= bytes && n <= end - offset - 4) "DP frame size"
                        blob <- takeBytes h (offset + 4) n
                        (row, left) <- decode available blob >>= need
                        key <- advance previous row
                        value <- need (step acc row)
                        let pos = offset + 4 + n
                            total = count + 1
                        seq key (seq pos (seq total (seq left (loop h pos key total left value))))
              (result, seal) <- R.withDigest "" header (\h -> loop h 16 First 0 budget seed)
              actual <- checked (readByteRangeOrError file (size - 64) 64)
              digest <- byteArrayFromString seal
              valid <- byteArrayEqual actual digest
              require valid "DP stream checksum"
              ioReturn result
          )
    )

-- Compact versioned streaming dependency protocol DP v2 (MLF-DP-STREAM\0\2\0).
-- Interns owners, scope plans, symbols (including MethodSelector), facets and
-- per-class instance digests in definition-before-use order, streaming through
-- a bounded 64 KiB ByteBuf with intra-record chunking and incremental SHA-256
-- sealing, paired with a 64 KiB windowed streaming reader that reports
-- "DP unsupported version" on legacy or unknown stream versions and reserved
-- flag bits.
data StreamHeaderV2
  = StreamHeaderV2 !String !ByteArray !ByteArray !ByteArray !Int

data OwnerEntryV2
  = OwnerEntryV2 !O.Owner !(T.Maybe ByteArray)

data ScopeImportV2
  = ScopeImportV2 !String !Bool !String T.Selection

data ScopePlanV2
  = ScopePlanV2 !Int !Int [ScopeImportV2] [(F.ModuleSpace, String, Int)] [(F.ModuleSpace, String)]

data FacetV2
  = IdentityV2
  | ObservedV2 !Aspect !ByteArray !Bool !String

data ClassInstV2
  = ClassInstV2 !Int !Int !ByteArray

data AnswerV2
  = MissV2
  | LocalShadowV2
  | HitV2 !Int !Int
  | MultipleV2 [Int] Int

data ProbeV2
  = ProbeV2 !Int !Stage !F.ModuleSpace !String AnswerV2

data UseV2
  = UseV2 !Int !Int

data CandidateV2
  = CandidateV2 !Route !Int !String !Bool !Bool

data SiteV2
  = SiteV2 !String !String [String] [CandidateV2] Selection

data BodyModeV2
  = KeepRawV2
  | AdaptedBodyV2
  | ModuleOnlyV2

data GroupV2
  = GroupV2 !Int !Int !BodyModeV2 !Bool !(T.Maybe ByteArray) [String] [ProbeV2] [UseV2] [SiteV2] [Int]

data TablesV2
  = TablesV2
      !StreamHeaderV2
      !(T.IntMap OwnerEntryV2)
      !(T.IntMap ScopePlanV2)
      !(T.IntMap O.Symbol)
      !(T.IntMap FacetV2)
      !(T.IntMap ClassInstV2)
      !Int
      !Int
      !Int
      !Int
      !Int

data StreamWriterV2
  = StreamWriterV2 !Int !Int !IntArray !(STArray IOWorld (T.IntMap OwnerEntryV2)) !String

maxVarInt62V2 :: Int
maxVarInt62V2 = 4611686018427387903

varIntLenV2 :: Int -> Int
varIntLenV2 n =
  if n < 128
    then 1
    else
      if n < 16384
        then 2
        else
          if n < 2097152
            then 3
            else
              if n < 268435456
                then 4
                else
                  if n < 34359738368
                    then 5
                    else
                      if n < 4398046511104
                        then 6
                        else
                          if n < 562949953421312
                            then 7
                            else
                              if n < 72057594037927936
                                then 8
                                else 9

-- Reversible canonical entity reconstruction shared by DP v2 writer and reader.
-- Builtin primitive entities retain canonical owner "Prelude" while supplied by
-- "MLF.Primitive"; ordinary entities keep their supplying module as owner.
reconstructEntityV2 :: String -> String -> F.Role -> T.Either String F.Entity
reconstructEntityV2 supplierMod spell rl =
  if eqString supplierMod "MLF.Primitive"
    then
      let preludeCand = F.Entity "Prelude" spell rl
          directCand = F.Entity supplierMod spell rl
       in if F.isBuiltinPrimitiveEntity preludeCand
            then T.Right preludeCand
            else T.Right directCand
    else
      let directCand = F.Entity supplierMod spell rl
       in if eqString (F.supplyingModule directCand) supplierMod
            then T.Right directCand
            else T.Left "DP v2 symbol supplier mismatch"

streamHeaderV2 :: IO ByteArray
streamHeaderV2 = byteArrayFromString "MLF-DP-STREAM\0\2\0"

hexNibbleV2 :: Int -> Int
hexNibbleV2 c =
  if c >= 48 && c <= 57
    then c - 48
    else if c >= 97 && c <= 102 then c - 87 else 0 - 1

hexToBytes32 :: String -> IO ByteArray
hexToBytes32 hex = do
  require (stringLength hex == 64) "DP v2 digest hex length"
  out <- newByteArray 32 0
  let fill :: Int -> IO ByteArray
      fill i =
        if i == 32
          then ioReturn out
          else do
            let hi = hexNibbleV2 (stringCodeAt hex (i * 2))
                lo = hexNibbleV2 (stringCodeAt hex (i * 2 + 1))
            require (hi >= 0 && lo >= 0) "DP v2 digest hex char"
            writeByteArray out i (hi * 16 + lo)
            let next = i + 1
            seq next (fill next)
  fill 0

bytes32ToHex :: ByteArray -> IO String
bytes32ToHex bytes = do
  n <- lengthByteArray bytes
  require (n == 32) "DP v2 digest byte length"
  let digit :: Int -> Char
      digit d = charFromCode (if d < 10 then 48 + d else 87 + d)
      loop :: Int -> [Char] -> IO String
      loop i acc =
        if i < 0
          then ioReturn (textFromChars acc)
          else do
            b <- readByteArray bytes i
            let next = i - 1
            seq next (loop next (digit (quotInt b 16) : digit (remInt b 16) : acc))
  loop 31 []

-- State slots in IntArray (length 13):
-- 0 = active ByteBuf handle (0 when closed or mid-slice stream)
-- 1 = remaining byte budget (excluding the 16 B header and 32 B trailing digest)
-- 2 = remaining item budget
-- 3 = ownerCount, 4 = scopeCount, 5 = symCount, 6 = facetCount, 7 = groupCount
-- 8 = widthCap, 9 = classInstCount
-- 10 = writer state (0 = open, 1 = poisoned, 2 = closed)
-- 11 = bytes currently buffered in active ByteBuf
-- 12 = a byte or item charge failed
activeCheckV2 :: StreamWriterV2 -> IO ()
activeCheckV2 (StreamWriterV2 _ _ st _ _) = do
  state <- readIntArray st 10
  require (state /= 2) "DP v2 writer closed"
  require (state == 0) "DP v2 writer poisoned"
  buf <- readIntArray st 0
  require (buf /= 0) "DP v2 writer closed"

poisonOnErrorV2 :: forall a. StreamWriterV2 -> IO a -> IO a
poisonOnErrorV2 (StreamWriterV2 _ _ st _ _) act =
  catchIOError
    act
    ( \err -> do
        state <- readIntArray st 10
        if state == 0 then writeIntArray st 10 1 else ioReturn ()
        ioError err
    )

-- Only the charge sites can report exhaustion. An I/O error or a
-- producer returning the same diagnostic must never grant a fallback.
checkBudgetV2 :: IntArray -> Bool -> String -> IO ()
checkBudgetV2 st ok message =
  if ok then ioReturn () else do
    writeIntArray st 12 1
    need (T.Left message)

chargeItemsV2 :: IntArray -> Int -> IO ()
chargeItemsV2 st cost = do
  left <- readIntArray st 2
  checkBudgetV2 st (cost >= 0 && cost <= left) "DP v2 item budget"
  writeIntArray st 2 (left - cost)

chargeBoundedAt :: forall a. IntArray -> Int -> Int -> [a] -> IO Int
chargeBoundedAt st left n ys = case ys of
  [] -> do
    writeIntArray st 2 (left - n)
    ioReturn n
  _ : rest -> do
    checkBudgetV2 st (n < left) "DP v2 item budget"
    let next = n + 1
    seq next (chargeBoundedAt st left next rest)

chargeBoundedV2 :: forall a. IntArray -> [a] -> IO Int
chargeBoundedV2 st xs = do
  left <- readIntArray st 2
  chargeBoundedAt st left 0 xs

flushWriterV2 :: StreamWriterV2 -> Bool -> IO ()
flushWriterV2 (StreamWriterV2 file sha st _ _) reopen = do
  buf <- readIntArray st 0
  if buf == 0
    then ioReturn ()
    else do
      n <- checked (byteBufLengthOrError buf)
      tracked <- readIntArray st 11
      require (n == tracked) "DP v2 buffer accounting"
      bytesLeft <- readIntArray st 1
      checkBudgetV2 st (n <= bytesLeft) "DP v2 byte budget"
      if n > 0
        then do
          checkIO (sha256FeedByteBufOrError sha buf)
          checkIO (writeByteBufOrError file buf)
        else ioReturn ()
      let nextBytes = bytesLeft - n
      writeIntArray st 1 nextBytes
      byteBufAbort buf
      writeIntArray st 0 0
      writeIntArray st 11 0
      if reopen
        then do
          let cap = L.min nextBytes 65536
              initCap = L.min cap 4096
          nextBuf <- checked (newByteBufOrError initCap cap)
          writeIntArray st 0 nextBuf
        else ioReturn ()

ensureBufV2 :: StreamWriterV2 -> Int -> IO Int
ensureBufV2 w@(StreamWriterV2 _ _ st _ _) needBytes = do
  activeCheckV2 w
  curLen <- readIntArray st 11
  bytesLeft <- readIntArray st 1
  checkBudgetV2 st (needBytes >= 0 && needBytes <= bytesLeft - curLen) "DP v2 byte budget"
  if curLen + needBytes > 65536
    then do
      flushWriterV2 w True
      buf2 <- readIntArray st 0
      writeIntArray st 11 needBytes
      ioReturn buf2
    else do
      buf <- readIntArray st 0
      writeIntArray st 11 (curLen + needBytes)
      ioReturn buf

putU8V2 :: StreamWriterV2 -> Int -> IO ()
putU8V2 w b = do
  buf <- ensureBufV2 w 1
  byteBufPutU8 buf b

putU32LeV2 :: StreamWriterV2 -> Int -> IO ()
putU32LeV2 w n = do
  buf <- ensureBufV2 w 4
  byteBufPutU8 buf (andInt 255 n)
  byteBufPutU8 buf (andInt 255 (unsignedShiftRInt n 8))
  byteBufPutU8 buf (andInt 255 (unsignedShiftRInt n 16))
  byteBufPutU8 buf (andInt 255 (unsignedShiftRInt n 24))

putVarIntV2 :: StreamWriterV2 -> Int -> IO ()
putVarIntV2 w n = do
  require (n >= 0 && n <= maxVarInt62V2) "DP v2 varint range"
  let vlen = varIntLenV2 n
  buf <- ensureBufV2 w vlen
  byteBufPutVarInt buf n

putBytes32V2 :: StreamWriterV2 -> ByteArray -> IO ()
putBytes32V2 w bytes = do
  n <- lengthByteArray bytes
  require (n == 32) "DP v2 raw digest"
  buf <- ensureBufV2 w 32
  byteBufPutSlice buf bytes (0, 32)

putTextV2 :: StreamWriterV2 -> Int -> Bool -> String -> IO ()
putTextV2 w@(StreamWriterV2 file sha st _ _) widthCap allowEmpty s = do
  let n = stringUtf8Length s
  require (n <= widthCap && (allowEmpty || n > 0)) "DP v2 text"
  activeCheckV2 w
  let vlen = varIntLenV2 n
  curLen0 <- readIntArray st 11
  bytesLeft0 <- readIntArray st 1
  checkBudgetV2 st (vlen + n <= bytesLeft0 - curLen0) "DP v2 byte budget"
  putVarIntV2 w n
  if n == 0
    then ioReturn ()
    else
      if n <= 49152
        then do
          buf <- ensureBufV2 w n
          byteBufPutUtf8 buf s
        else do
          flushWriterV2 w False
          raw <- byteArrayFromString s
          rawLen <- lengthByteArray raw
          require (rawLen == n) "DP v2 text"
          let streamChunks off left =
                if left == 0
                  then ioReturn ()
                  else do
                    let chunk = L.min 65536 left
                    remNow <- readIntArray st 1
                    checkBudgetV2 st (chunk <= remNow) "DP v2 byte budget"
                    checkIO (sha256FeedOrError sha raw (off, chunk))
                    checkIO (writeByteSliceOrError file raw (off, chunk))
                    writeIntArray st 1 (remNow - chunk)
                    let nextOff = off + chunk
                        nextLeft = left - chunk
                    seq nextOff (seq nextLeft (streamChunks nextOff nextLeft))
          streamChunks 0 n
          remAfter <- readIntArray st 1
          let cap = L.min remAfter 65536
              initCap = L.min cap 4096
          nextBuf <- checked (newByteBufOrError initCap cap)
          writeIntArray st 0 nextBuf
          writeIntArray st 11 0

putExportSpecV2 :: StreamWriterV2 -> IntArray -> Int -> T.Export -> IO ()
putExportSpecV2 w st widthCap item = case item of
  T.ExportValue n -> do
    putU8V2 w 0
    putTextV2 w widthCap False n
  T.ExportType n members -> case members of
    T.Abstract -> do
      putU8V2 w 1
      putTextV2 w widthCap False n
    T.AllMembers -> do
      putU8V2 w 2
      putTextV2 w widthCap False n
    T.Members xs -> do
      cnt <- chargeBoundedV2 st xs
      putU8V2 w 3
      putTextV2 w widthCap False n
      putVarIntV2 w cnt
      let go ys = case ys of
            [] -> ioReturn ()
            y : rest -> do
              putTextV2 w widthCap False y
              go rest
      go xs
  T.ExportModule n -> do
    putU8V2 w 4
    putTextV2 w widthCap False n

putSelectionV2 :: StreamWriterV2 -> IntArray -> Int -> T.Selection -> IO ()
putSelectionV2 w st widthCap sel = case sel of
  T.Everything -> putU8V2 w 0
  T.Only xs -> do
    cnt <- chargeBoundedV2 st xs
    putU8V2 w 1
    putVarIntV2 w cnt
    let go ys = case ys of
          [] -> ioReturn ()
          y : rest -> do
            putExportSpecV2 w st widthCap y
            go rest
    go xs
  T.Hiding xs -> do
    cnt <- chargeBoundedV2 st xs
    putU8V2 w 2
    putVarIntV2 w cnt
    let go ys = case ys of
          [] -> ioReturn ()
          y : rest -> do
            putExportSpecV2 w st widthCap y
            go rest
    go xs

putEntityRestV2 :: StreamWriterV2 -> Int -> F.Entity -> IO ()
putEntityRestV2 w widthCap (F.Entity _ spell r) = do
  putTextV2 w widthCap False spell
  putU8V2 w (F.roleCode r)
  case r of
    F.Constructor parent -> putTextV2 w widthCap False parent
    F.Method parent -> putTextV2 w widthCap False parent
    F.FieldSelector parent -> putTextV2 w widthCap False parent
    F.Boolean b -> putU8V2 w (if b then 1 else 0)
    F.Primitive p -> putVarIntV2 w (P.primitiveCode p)
    _ -> ioReturn ()

writeOwnerV2 :: StreamWriterV2 -> O.Owner -> T.Maybe ByteArray -> IO Int
writeOwnerV2 w@(StreamWriterV2 _ _ st ownersTbl _) owner@(O.Owner pkg modName) maybeSrc =
  poisonOnErrorV2
    w
    ( do
        activeCheckV2 w
        chargeItemsV2 st 1
        widthCap <- readIntArray st 8
        idx <- readIntArray st 3
        putU8V2 w 1
        putTextV2 w widthCap False pkg
        putTextV2 w widthCap False modName
        case maybeSrc of
          T.Nothing -> putU8V2 w 0
          T.Just digest -> do
            putU8V2 w 1
            putBytes32V2 w digest
        tbl <- stToIO (readSTArray ownersTbl 0)
        let entry = OwnerEntryV2 owner maybeSrc
            nextTbl = IM.insert idx entry tbl
        seq entry (seq nextTbl (stToIO (writeSTArray ownersTbl 0 nextTbl)))
        writeIntArray st 3 (idx + 1)
        ioReturn idx
    )

writeScopeV2 :: StreamWriterV2 -> ScopePlanV2 -> IO Int
writeScopeV2 w@(StreamWriterV2 _ _ st _ _) (ScopePlanV2 ownerId flags imports exports shadows) =
  poisonOnErrorV2
    w
    ( do
        activeCheckV2 w
        owners <- readIntArray st 3
        syms <- readIntArray st 5
        require (ownerId >= 0 && ownerId < owners) "DP v2 scope owner"
        require (flags >= 0 && flags <= 7) "DP v2 scope flags"
        chargeItemsV2 st 1
        widthCap <- readIntArray st 8
        idx <- readIntArray st 4
        putU8V2 w 2
        putVarIntV2 w ownerId
        putU8V2 w flags
        nImp <- chargeBoundedV2 st imports
        putVarIntV2 w nImp
        let putImps xs = case xs of
              [] -> ioReturn ()
              ScopeImportV2 prov qual alias sel : rest -> do
                putTextV2 w widthCap False prov
                putU8V2 w (if qual then 1 else 0)
                putTextV2 w widthCap True alias
                putSelectionV2 w st widthCap sel
                putImps rest
            putExps xs = case xs of
              [] -> ioReturn ()
              (sp, nm, sid) : rest -> do
                require (sid >= 0 && sid < syms) "DP v2 scope export sym"
                putU8V2 w (F.spaceCode sp)
                putTextV2 w widthCap False nm
                putVarIntV2 w sid
                putExps rest
            putShds xs = case xs of
              [] -> ioReturn ()
              (sp, nm) : rest -> do
                putU8V2 w (F.spaceCode sp)
                putTextV2 w widthCap False nm
                putShds rest
        putImps imports
        nExp <- chargeBoundedV2 st exports
        putVarIntV2 w nExp
        putExps exports
        nShd <- chargeBoundedV2 st shadows
        putVarIntV2 w nShd
        putShds shadows
        writeIntArray st 4 (idx + 1)
        ioReturn idx
    )

writeSymbolV2 :: StreamWriterV2 -> Int -> O.Symbol -> IO Int
writeSymbolV2 w@(StreamWriterV2 _ _ st ownersTbl _) ownerId sym =
  poisonOnErrorV2
    w
    ( do
        activeCheckV2 w
        tbl <- stToIO (readSTArray ownersTbl 0)
        O.Owner _ omod <- case IM.lookup ownerId tbl of
          T.Just (OwnerEntryV2 expectedOwner _) -> do
            require (O.compareOwner expectedOwner (O.origin sym) == 0) "DP v2 symbol owner mismatch"
            ioReturn expectedOwner
          T.Nothing -> need (T.Left "DP v2 symbol owner")
        let checkEnt e = do
              rebuilt <- need (reconstructEntityV2 omod (F.spelling e) (F.role e))
              require (F.compareEntity rebuilt e == 0) "DP v2 symbol entity ambiguity"
        case sym of
          O.Exposed (O.Key _ e) -> checkEnt e
          O.Restricted sup -> case sup of
            O.Layout (O.Key _ e) -> checkEnt e
            O.Wrapper (O.Key _ e) -> checkEnt e
            O.DefaultMethod (O.Key _ e) -> checkEnt e
            O.Superclass (O.Key _ e) slot -> do
              checkEnt e
              require (slot >= 0 && slot <= maxVarInt62V2) "DP v2 superclass slot"
            O.Dictionary _ _ -> ioReturn ()
            O.MethodSelector (O.Key _ e) -> checkEnt e
        chargeItemsV2 st 1
        widthCap <- readIntArray st 8
        idx <- readIntArray st 5
        putU8V2 w 3
        case sym of
          O.Exposed (O.Key _ e) -> do
            putU8V2 w 0
            putVarIntV2 w ownerId
            putEntityRestV2 w widthCap e
          O.Restricted sup -> case sup of
            O.Layout (O.Key _ e) -> do
              putU8V2 w 1
              putVarIntV2 w ownerId
              putEntityRestV2 w widthCap e
            O.Wrapper (O.Key _ e) -> do
              putU8V2 w 2
              putVarIntV2 w ownerId
              putEntityRestV2 w widthCap e
            O.DefaultMethod (O.Key _ e) -> do
              putU8V2 w 3
              putVarIntV2 w ownerId
              putEntityRestV2 w widthCap e
            O.Superclass (O.Key _ e) slot -> do
              putU8V2 w 4
              putVarIntV2 w ownerId
              putEntityRestV2 w widthCap e
              putVarIntV2 w slot
            O.Dictionary _ headKey -> do
              putU8V2 w 5
              putVarIntV2 w ownerId
              putTextV2 w widthCap False headKey
            O.MethodSelector (O.Key _ e) -> do
              putU8V2 w 6
              putVarIntV2 w ownerId
              putEntityRestV2 w widthCap e
        writeIntArray st 5 (idx + 1)
        ioReturn idx
    )

writeFacetV2 :: StreamWriterV2 -> FacetV2 -> IO Int
writeFacetV2 w@(StreamWriterV2 _ _ st _ _) facet =
  poisonOnErrorV2
    w
    ( do
        activeCheckV2 w
        chargeItemsV2 st 1
        widthCap <- readIntArray st 8
        idx <- readIntArray st 6
        putU8V2 w 4
        case facet of
          IdentityV2 -> putU8V2 w 0
          ObservedV2 asp digest prot classes -> do
            putU8V2 w (aspectCode asp)
            putBytes32V2 w digest
            putU8V2 w (if prot then 1 else 0)
            putTextV2 w widthCap True classes
        writeIntArray st 6 (idx + 1)
        ioReturn idx
    )

writeClassInstV2 :: StreamWriterV2 -> ClassInstV2 -> IO Int
writeClassInstV2 w@(StreamWriterV2 _ _ st _ _) (ClassInstV2 ownerId classSymId instDigest) =
  poisonOnErrorV2
    w
    ( do
        activeCheckV2 w
        owners <- readIntArray st 3
        syms <- readIntArray st 5
        require (ownerId >= 0 && ownerId < owners && classSymId >= 0 && classSymId < syms) "DP v2 class inst ref"
        chargeItemsV2 st 1
        idx <- readIntArray st 9
        putU8V2 w 6
        putVarIntV2 w ownerId
        putVarIntV2 w classSymId
        putBytes32V2 w instDigest
        writeIntArray st 9 (idx + 1)
        ioReturn idx
    )

writeGroupV2 :: StreamWriterV2 -> GroupV2 -> IO ()
writeGroupV2 w@(StreamWriterV2 _ _ st ownersTbl streamPkg) (GroupV2 ownerId scopeRef mode wildcard mAst members probes uses sites queried) =
  poisonOnErrorV2
    w
    ( do
        activeCheckV2 w
        tbl <- stToIO (readSTArray ownersTbl 0)
        case IM.lookup ownerId tbl of
          T.Just (OwnerEntryV2 (O.Owner opkg _) (T.Just _)) ->
            require (eqString opkg streamPkg) "DP v2 group package"
          _ -> require False "DP v2 group owner"
        scopes <- readIntArray st 4
        syms <- readIntArray st 5
        facets <- readIntArray st 6
        cInsts <- readIntArray st 9
        require (scopeRef >= 0 && scopeRef <= scopes) "DP v2 group scope"
        let modeCode = case mode of
              KeepRawV2 -> 0
              AdaptedBodyV2 -> 1
              ModuleOnlyV2 -> 2
            hasAst = case mAst of
              T.Nothing -> False
              T.Just _ -> True
            gFlags = modeCode + (if wildcard then 4 else 0) + (if hasAst then 8 else 0)
        chargeItemsV2 st 1
        widthCap <- readIntArray st 8
        putU8V2 w 5
        putVarIntV2 w ownerId
        putVarIntV2 w scopeRef
        putU8V2 w gFlags
        case mAst of
          T.Nothing -> ioReturn ()
          T.Just ast32 -> putBytes32V2 w ast32
        nMem <- chargeBoundedV2 st members
        require (modeCode == 2 || nMem > 0) "DP v2 empty group"
        putVarIntV2 w nMem
        let putMems xs = case xs of
              [] -> ioReturn ()
              m : rest -> do
                putTextV2 w widthCap False m
                putMems rest
            putProbes xs = case xs of
              [] -> ioReturn ()
              ProbeV2 sid stg sp spell ans : rest -> do
                require (sid >= 0 && sid < scopes) "DP v2 probe scope"
                putVarIntV2 w sid
                putU8V2 w (stageCode stg * 2 + F.spaceCode sp)
                putTextV2 w widthCap False spell
                case ans of
                  MissV2 -> putU8V2 w 0
                  LocalShadowV2 -> putU8V2 w 1
                  HitV2 symId fid -> do
                    require (symId >= 0 && symId < syms && fid >= 0 && fid < facets) "DP v2 probe hit"
                    putU8V2 w 2
                    putVarIntV2 w symId
                    putVarIntV2 w fid
                  MultipleV2 sids rank -> do
                    cnt <- chargeBoundedV2 st sids
                    require (cnt >= 2 && rank >= 0 && rank <= cnt) "DP v2 probe multiple"
                    putU8V2 w 3
                    putVarIntV2 w cnt
                    let putSids ys = case ys of
                          [] -> ioReturn ()
                          y : more -> do
                            require (y >= 0 && y < syms) "DP v2 probe sym"
                            putVarIntV2 w y
                            putSids more
                    putSids sids
                    putVarIntV2 w rank
                putProbes rest
            putUses :: Int -> Int -> [UseV2] -> IO ()
            putUses prevS prevF xs = case xs of
              [] -> ioReturn ()
              UseV2 sid fid : rest -> do
                require (sid >= 0 && sid < syms && fid >= 0 && fid < facets) "DP v2 use ref"
                require (sid > prevS || (sid == prevS && fid > prevF)) "DP v2 use order"
                putVarIntV2 w sid
                putVarIntV2 w fid
                putUses sid fid rest
            putCands xs = case xs of
              [] -> ioReturn ()
              CandidateV2 rt sid hkey reach en : rest -> do
                require (sid >= 0 && sid < syms) "DP v2 cand sym"
                let fl = routeCode rt + (if reach then 4 else 0) + (if en then 8 else 0)
                putU8V2 w fl
                putVarIntV2 w sid
                putTextV2 w widthCap False hkey
                putCands rest
            activeCand :: Int -> [CandidateV2] -> Bool
            activeCand i cs = case cs of
              [] -> False
              CandidateV2 _ _ _ reach en : rest ->
                if i == 0 then reach && en else activeCand (i - 1) rest
            putSites xs = case xs of
              [] -> ioReturn ()
              SiteV2 sKey ctx gs cs sel : rest -> do
                putTextV2 w widthCap False sKey
                putTextV2 w widthCap False ctx
                nG <- chargeBoundedV2 st gs
                putVarIntV2 w nG
                let putGs ys = case ys of
                      [] -> ioReturn ()
                      g : more -> do
                        putTextV2 w widthCap False g
                        putGs more
                putGs gs
                nC <- chargeBoundedV2 st cs
                putVarIntV2 w nC
                putCands cs
                case sel of
                  Absent -> putU8V2 w 0
                  Given i -> do
                    require (i >= 0 && i < nG) "DP v2 site given"
                    putU8V2 w 1
                    putVarIntV2 w i
                  Chosen i -> do
                    require (i >= 0 && i < nC && activeCand i cs) "DP v2 site chosen"
                    putU8V2 w 2
                    putVarIntV2 w i
                putSites rest
            putQueried :: Int -> [Int] -> IO ()
            putQueried prev xs = case xs of
              [] -> ioReturn ()
              cid : rest -> do
                require (cid >= 0 && cid < cInsts && cid > prev) "DP v2 queried class"
                putVarIntV2 w cid
                putQueried cid rest
        putMems members
        nPrb <- chargeBoundedV2 st probes
        putVarIntV2 w nPrb
        putProbes probes
        nUse <- chargeBoundedV2 st uses
        putVarIntV2 w nUse
        putUses (0 - 1) (0 - 1) uses
        nSit <- chargeBoundedV2 st sites
        putVarIntV2 w nSit
        putSites sites
        nQry <- chargeBoundedV2 st queried
        putVarIntV2 w nQry
        putQueried (0 - 1) queried
        gCount <- readIntArray st 7
        writeIntArray st 7 (gCount + 1)
    )

withStreamWriterV2 ::
  forall a.
  Budget ->
  String ->
  StreamHeaderV2 ->
  (StreamWriterV2 -> IO a) ->
  IO (T.Either String (a, Int, Budget))
withStreamWriterV2 budget path header body =
  attempt (tryStreamWriterV2 budget path header body >>= need)

-- The callback must propagate write failures unchanged. The writer
-- distinguishes budget exhaustion by the charge flag and the original
-- error, after the file has closed and the staging file has been removed.
-- Left means a charged budget was exhausted and staging was retired.
-- All other failures, including close and cleanup, throw an I/O error.
tryStreamWriterV2 ::
  forall a.
  Budget ->
  String ->
  StreamHeaderV2 ->
  (StreamWriterV2 -> IO a) ->
  IO (T.Either String (a, Int, Budget))
tryStreamWriterV2 (Budget maxBytes maxItems widthCap) path (StreamHeaderV2 pkg epoch32 relay32 emit32 flags) body = do
  require (maxBytes >= 172 && maxItems >= 1 && flags >= 0 && flags <= 1) "DP v2 stream limits"
  let pkgLen = stringUtf8Length pkg
  require (pkgLen > 0 && pkgLen <= widthCap) "DP v2 package"
  eLen <- lengthByteArray epoch32
  rLen <- lengthByteArray relay32
  mLen <- lengthByteArray emit32
  require (eLen == 32 && rLen == 32 && mLen == 32) "DP v2 header digest"
  header <- streamHeaderV2
  st <- newIntArray 13 0
  result <- stage
    path
    ( \file -> do
        checkIO (writeByteSliceOrError file header (0, 16))
        ((res, totalWritten, finalBudget), hex) <-
          R.withDigest
            ""
            header
            ( \sha -> do
                ownersTbl <- stToIO (newSTArray 1 IM.empty)
                writeIntArray st 1 (maxBytes - 48)
                writeIntArray st 2 maxItems
                writeIntArray st 8 widthCap
                let writer = StreamWriterV2 file sha st ownersTbl pkg
                catchIOError
                  ( do
                      let cap = L.min (maxBytes - 48) 65536
                          initCap = L.min cap 4096
                      buf <- checked (newByteBufOrError initCap cap)
                      writeIntArray st 0 buf
                      writeIntArray st 11 0
                      putTextV2 writer widthCap False pkg
                      putBytes32V2 writer epoch32
                      putBytes32V2 writer relay32
                      putBytes32V2 writer emit32
                      putU8V2 writer flags
                      res <- body writer
                      activeCheckV2 writer
                      gCnt <- readIntArray st 7
                      oCnt <- readIntArray st 3
                      sCnt <- readIntArray st 4
                      yCnt <- readIntArray st 5
                      fCnt <- readIntArray st 6
                      cCnt <- readIntArray st 9
                      require
                        ( gCnt <= 4294967295
                            && oCnt <= 4294967295
                            && sCnt <= 4294967295
                            && yCnt <= 4294967295
                            && fCnt <= 4294967295
                            && cCnt <= 4294967295
                        )
                        "DP v2 record count overflow"
                      putU8V2 writer 0
                      putU32LeV2 writer gCnt
                      putU32LeV2 writer oCnt
                      putU32LeV2 writer sCnt
                      putU32LeV2 writer yCnt
                      putU32LeV2 writer fCnt
                      putU32LeV2 writer cCnt
                      flushWriterV2 writer False
                      writeIntArray st 10 2
                      remBytes <- readIntArray st 1
                      remItems <- readIntArray st 2
                      ioReturn (res, maxBytes - remBytes, Budget remBytes remItems widthCap)
                  )
                  ( \err -> do
                      buf <- readIntArray st 0
                      if buf /= 0 then byteBufAbort buf else ioReturn ()
                      writeIntArray st 0 0
                      writeIntArray st 10 2
                      writeIntArray st 11 0
                      ioError err
                  )
            )
        raw32 <- hexToBytes32 hex
        checkIO (writeByteSliceOrError file raw32 (0, 32))
        ioReturn (res, totalWritten, finalBudget)
    )
  case result of
    T.Right _ -> ioReturn result
    T.Left message -> do
      exhausted <- readIntArray st 12
      if exhausted == 1 && (eqString message "DP v2 item budget" || eqString message "DP v2 byte budget")
        then ioReturn result
        else need (T.Left message)

-- The same parser consumes 64 KiB windows of either source. A snapshot
-- already belongs to the caller and needs no temporary file or window copy.
data SourceV2 = ReaderV2 !Int | SnapshotV2 ByteArray

data CursorV2
  = CursorV2 !SourceV2 !Int !Int !Int !ByteArray !Int !Int !Int !Int

refillV2 :: CursorV2 -> IO CursorV2
refillV2 c@(CursorV2 file sha pos end _ _ avail items cap) =
  if avail > 0
    then ioReturn c
    else do
      require (pos < end) "DP v2 truncated"
      let n = L.min 65536 (end - pos)
      (win, start) <- case file of
        ReaderV2 handle -> do
          bytes <- checked (readByteRangeOrError handle pos n)
          ioReturn (bytes, 0)
        SnapshotV2 bytes -> ioReturn (bytes, pos)
      checkIO (sha256FeedOrError sha win (start, n))
      ioReturn (CursorV2 file sha pos end win start n items cap)

readU8V2 :: CursorV2 -> IO (Int, CursorV2)
readU8V2 c0 = do
  CursorV2 file sha pos end buf idx avail items cap <- refillV2 c0
  b <- readByteArray buf idx
  let nextPos = pos + 1
      nextIdx = idx + 1
      nextAvail = avail - 1
  seq nextPos (seq nextIdx (seq nextAvail (ioReturn (b, CursorV2 file sha nextPos end buf nextIdx nextAvail items cap))))

readU32LeV2 :: CursorV2 -> IO (Int, CursorV2)
readU32LeV2 c0 = do
  (b0, c1) <- readU8V2 c0
  (b1, c2) <- readU8V2 c1
  (b2, c3) <- readU8V2 c2
  (b3, c4) <- readU8V2 c3
  let v = orInt b0 (orInt (shiftLInt b1 8) (orInt (shiftLInt b2 16) (shiftLInt b3 24)))
  seq v (ioReturn (v, c4))

readNatV2 :: CursorV2 -> IO (Int, CursorV2)
readNatV2 = go 0 0
  where
    go :: Int -> Int -> CursorV2 -> IO (Int, CursorV2)
    go shift acc c0 = do
      (b, c1) <- readU8V2 c0
      -- Keep unsigned LEB128 strictly below 2^62 so 64-bit GHC and 63-bit
      -- tagged native MLF Int agree identically on every valid and invalid input.
      require (shift < 56 || b < 64) "DP v2 varint overflow"
      require (shift == 0 || b /= 0) "DP v2 nonminimal varint"
      let v = orInt acc (shiftLInt (andInt b 127) shift)
      if b < 128 then seq v (ioReturn (v, c1)) else seq v (go (shift + 7) v c1)

readExactBytesV2 :: Int -> CursorV2 -> IO (ByteArray, CursorV2)
readExactBytesV2 total c0@(CursorV2 _ _ pos end _ _ _ _ _) = do
  require (total >= 0 && total <= end - pos) "DP v2 truncated bytes"
  out <- newByteArray total 0
  let copy :: Int -> Int -> CursorV2 -> IO (ByteArray, CursorV2)
      copy off left cur =
        if left == 0
          then ioReturn (out, cur)
          else do
            CursorV2 file sha p e buf idx avail items cap <- refillV2 cur
            let chunk = L.min left avail
            checkIO (copyByteArraySliceOrError (out, off) (buf, idx) chunk)
            let nextOff = off + chunk
                nextLeft = left - chunk
                nextPos = p + chunk
                nextIdx = idx + chunk
                nextAvail = avail - chunk
            seq nextOff (seq nextLeft (copy nextOff nextLeft (CursorV2 file sha nextPos e buf nextIdx nextAvail items cap)))
  copy 0 total c0

readTextV2 :: Bool -> CursorV2 -> IO (String, CursorV2)
readTextV2 allowEmpty c0 = do
  (n, c1@(CursorV2 file sha pos end buf idx avail items cap)) <- readNatV2 c0
  require ((allowEmpty || n > 0) && n <= cap && n <= end - pos) "DP v2 text"
  if n == 0
    then ioReturn ("", c1)
    else
      if n <= avail
        then do
          res <- W.readUtf8StrictIO buf idx (idx + n)
          txt <- need res
          let nextPos = pos + n
              nextIdx = idx + n
              nextAvail = avail - n
          seq nextPos (ioReturn (txt, CursorV2 file sha nextPos end buf nextIdx nextAvail items cap))
        else do
          (raw, c2) <- readExactBytesV2 n c1
          res <- W.strictUtf8 cap raw
          txt <- need res
          ioReturn (txt, c2)

spendItemsV2 :: Int -> CursorV2 -> IO CursorV2
spendItemsV2 cost (CursorV2 file sha pos end buf idx avail items cap) = do
  require (cost >= 0 && cost <= items) "DP v2 item budget"
  let left = items - cost
  seq left (ioReturn (CursorV2 file sha pos end buf idx avail left cap))

readVecV2 :: forall a. (CursorV2 -> IO (a, CursorV2)) -> CursorV2 -> IO ([a], CursorV2)
readVecV2 elemRead c0 = do
  (cnt, c1@(CursorV2 _ _ pos end _ _ _ _ _)) <- readNatV2 c0
  require (cnt <= end - pos) "DP v2 count"
  c2 <- spendItemsV2 cnt c1
  let loop n acc cur =
        if n == 0
          then let out = L.reverse acc in seq out (ioReturn (out, cur))
          else do
            (x, next) <- elemRead cur
            let more = x : acc
                remN = n - 1
            seq x (seq more (seq remN (loop remN more next)))
  loop cnt [] c2

readExportSpecV2 :: CursorV2 -> IO (T.Export, CursorV2)
readExportSpecV2 c0 = do
  (t, c1) <- readU8V2 c0
  case t of
    0 -> do
      (n, c2) <- readTextV2 False c1
      ioReturn (T.ExportValue n, c2)
    1 -> do
      (n, c2) <- readTextV2 False c1
      ioReturn (T.ExportType n T.Abstract, c2)
    2 -> do
      (n, c2) <- readTextV2 False c1
      ioReturn (T.ExportType n T.AllMembers, c2)
    3 -> do
      (n, c2) <- readTextV2 False c1
      (ms, c3) <- readVecV2 (readTextV2 False) c2
      ioReturn (T.ExportType n (T.Members ms), c3)
    4 -> do
      (n, c2) <- readTextV2 False c1
      ioReturn (T.ExportModule n, c2)
    _ -> need (T.Left "DP v2 export spec")

readSelectionV2 :: CursorV2 -> IO (T.Selection, CursorV2)
readSelectionV2 c0 = do
  (t, c1) <- readU8V2 c0
  case t of
    0 -> ioReturn (T.Everything, c1)
    1 -> do
      (xs, c2) <- readVecV2 readExportSpecV2 c1
      ioReturn (T.Only xs, c2)
    2 -> do
      (xs, c2) <- readVecV2 readExportSpecV2 c1
      ioReturn (T.Hiding xs, c2)
    _ -> need (T.Left "DP v2 selection")

readRoleV2 :: CursorV2 -> IO (F.Role, CursorV2)
readRoleV2 c0 = do
  (t, c1) <- readU8V2 c0
  case t of
    0 -> ioReturn (F.Value, c1)
    1 -> ioReturn (F.Datatype, c1)
    2 -> ioReturn (F.Class, c1)
    3 -> do
      (p, c2) <- readTextV2 False c1
      ioReturn (F.Constructor p, c2)
    4 -> do
      (p, c2) <- readTextV2 False c1
      ioReturn (F.Method p, c2)
    5 -> ioReturn (F.BuiltinType, c1)
    6 -> do
      (code, c2) <- readNatV2 c1
      case L.find (\p -> P.primitiveCode p == code) P.allPrimitives of
        T.Just prim -> ioReturn (F.Primitive prim, c2)
        T.Nothing -> need (T.Left "DP v2 primitive")
    7 -> do
      (b, c2) <- readU8V2 c1
      require (b <= 1) "DP v2 bool role"
      ioReturn (F.Boolean (b == 1), c2)
    8 -> ioReturn (F.ManagedConstraint, c1)
    9 -> ioReturn (F.TypeSynonym, c1)
    10 -> do
      (p, c2) <- readTextV2 False c1
      ioReturn (F.FieldSelector p, c2)
    _ -> need (T.Left "DP v2 role")

decodeAspectV2 :: Int -> IO Aspect
decodeAspectV2 n = case n of
  1 -> ioReturn Scheme
  2 -> ioReturn Nominal
  3 -> ioReturn Layout
  4 -> ioReturn Field
  5 -> ioReturn Synonym
  6 -> ioReturn Method
  7 -> ioReturn Class
  8 -> ioReturn Instance
  9 -> ioReturn Fixities
  10 -> ioReturn Projection
  _ -> need (T.Left "DP v2 aspect")

decodeStageV2 :: Int -> IO Stage
decodeStageV2 n = case n of
  0 -> ioReturn Ordinary
  1 -> ioReturn Implicit
  2 -> ioReturn Fixity
  3 -> ioReturn Child
  4 -> ioReturn Metadata
  5 -> ioReturn Export
  6 -> ioReturn Generated
  _ -> need (T.Left "DP v2 stage")

decodeRouteV2 :: Int -> IO Route
decodeRouteV2 n = case n of
  0 -> ioReturn Superclass
  1 -> ioReturn Dictionary
  2 -> ioReturn Default
  3 -> ioReturn Derived
  _ -> need (T.Left "DP v2 route")

foldStreamV2 ::
  forall a.
  Budget ->
  String ->
  (TablesV2 -> a -> GroupV2 -> T.Either String a) ->
  a ->
  IO (T.Either String (StreamHeaderV2, TablesV2, a, Budget))
foldStreamV2 budget path step seed =
  let open limit parse = do
        (handle, size) <- checked (openByteReaderOrError path limit)
        withFile handle (parse (ReaderV2 handle) size)
   in foldInputV2 budget open step seed

-- The caller must keep the snapshot immutable through the fold. The
-- byte limit, all item charges, and the seal cover the same bytes as on disk.
foldSnapshotV2 ::
  forall a.
  Budget ->
  ByteArray ->
  (TablesV2 -> a -> GroupV2 -> T.Either String a) ->
  a ->
  IO (T.Either String (StreamHeaderV2, TablesV2, a, Budget))
foldSnapshotV2 budget bytes step seed =
  let open limit parse = do
        size <- lengthByteArray bytes
        require (size <= limit) "byte file exceeds limit"
        parse (SnapshotV2 bytes) size
   in foldInputV2 budget open step seed

foldInputV2 (Budget maxBytes maxItems widthCap) open step seed =
  attempt
    ( do
        require (maxBytes >= 16 && maxItems >= 1) "DP v2 read limits"
        open
          maxBytes
          ( \file size -> do
              require (size >= 16) "DP v2 stream truncated"
              magicBytes <- case file of
                ReaderV2 handle -> checked (readByteRangeOrError handle 0 16)
                SnapshotV2 bytes -> ioReturn bytes
              prefixMatch <- byteArrayFromString "MLF-DP-STREAM\0"
              let checkPrefix :: Int -> IO Bool
                  checkPrefix i =
                    if i == 14
                      then ioReturn True
                      else do
                        a <- readByteArray magicBytes i
                        b <- readByteArray prefixMatch i
                        if a == b then checkPrefix (i + 1) else ioReturn False
              isDp <- checkPrefix 0
              require isDp "DP v2 stream header"
              vMajor <- readByteArray magicBytes 14
              vMinor <- readByteArray magicBytes 15
              require (vMajor == 2 && vMinor == 0) "DP unsupported version"
              require (maxBytes >= 172) "DP v2 read limits"
              require (size >= 172) "DP v2 stream truncated"
              let end = size - 32
              (result, expectedHex) <-
                R.withDigest
                  ""
                  magicBytes
                  ( \sha -> do
                      emptyBuf <- newByteArray 0 0
                      let c0 = CursorV2 file sha 16 end emptyBuf 0 0 maxItems widthCap
                      (pkg, c1) <- readTextV2 False c0
                      (epoch32, c2) <- readExactBytesV2 32 c1
                      (relay32, c3) <- readExactBytesV2 32 c2
                      (emit32, c4) <- readExactBytesV2 32 c3
                      (flags, c5) <- readU8V2 c4
                      require (flags == 0 || flags == 1) "DP unsupported version"
                      let hdr = StreamHeaderV2 pkg epoch32 relay32 emit32 flags
                          initTables = TablesV2 hdr IM.empty IM.empty IM.empty IM.empty IM.empty 0 0 0 0 0
                          loop cur tbl@(TablesV2 _ owners scopes syms facets cInsts oCnt sCnt yCnt fCnt cCnt) gCnt acc = do
                            (recTag, cur1) <- readU8V2 cur
                            case recTag of
                              0 -> do
                                (eg, k1) <- readU32LeV2 cur1
                                (eo, k2) <- readU32LeV2 k1
                                (es, k3) <- readU32LeV2 k2
                                (ey, k4) <- readU32LeV2 k3
                                (ef, k5) <- readU32LeV2 k4
                                (ec, CursorV2 _ _ finalPos finalEnd _ _ _ remItems _) <- readU32LeV2 k5
                                require (finalPos == finalEnd) "DP v2 trailing bytes"
                                require (eg == gCnt && eo == oCnt && es == sCnt && ey == yCnt && ef == fCnt && ec == cCnt) "DP v2 record counts"
                                ioReturn (hdr, tbl, acc, Budget (maxBytes - size) remItems widthCap)
                              1 -> do
                                k1 <- spendItemsV2 1 cur1
                                (opkg, k2) <- readTextV2 False k1
                                (omod, k3) <- readTextV2 False k2
                                (hasSrc, k4) <- readU8V2 k3
                                require (hasSrc <= 1) "DP v2 owner flag"
                                (mSrc, k5) <-
                                  if hasSrc == 1
                                    then do
                                      (d, kNext) <- readExactBytesV2 32 k4
                                      ioReturn (T.Just d, kNext)
                                    else ioReturn (T.Nothing, k4)
                                let entry = OwnerEntryV2 (O.Owner opkg omod) mSrc
                                    nextOwners = IM.insert oCnt entry owners
                                    nextCnt = oCnt + 1
                                seq entry (seq nextOwners (seq nextCnt (loop k5 (TablesV2 hdr nextOwners scopes syms facets cInsts nextCnt sCnt yCnt fCnt cCnt) gCnt acc)))
                              2 -> do
                                k1 <- spendItemsV2 1 cur1
                                (oid, k2) <- readNatV2 k1
                                require (oid < oCnt) "DP v2 scope owner"
                                (sFlags, k3) <- readU8V2 k2
                                require (sFlags <= 7) "DP unsupported version"
                                let readImp x0 = do
                                      (prov, x1) <- readTextV2 False x0
                                      (q, x2) <- readU8V2 x1
                                      require (q <= 1) "DP v2 import qual"
                                      (al, x3) <- readTextV2 True x2
                                      (sel, x4) <- readSelectionV2 x3
                                      ioReturn (ScopeImportV2 prov (q == 1) al sel, x4)
                                    readExp x0 = do
                                      (sp, x1) <- readU8V2 x0
                                      require (sp <= 1) "DP v2 scope space"
                                      (nm, x2) <- readTextV2 False x1
                                      (sid, x3) <- readNatV2 x2
                                      require (sid < yCnt) "DP v2 scope export sym"
                                      ioReturn ((if sp == 0 then F.Terms else F.Types, nm, sid), x3)
                                    readShd x0 = do
                                      (sp, x1) <- readU8V2 x0
                                      require (sp <= 1) "DP v2 shadow space"
                                      (nm, x2) <- readTextV2 False x1
                                      ioReturn ((if sp == 0 then F.Terms else F.Types, nm), x2)
                                (imps, k4) <- readVecV2 readImp k3
                                (exps, k5) <- readVecV2 readExp k4
                                (shds, k6) <- readVecV2 readShd k5
                                let entry = ScopePlanV2 oid sFlags imps exps shds
                                    nextScopes = IM.insert sCnt entry scopes
                                    nextCnt = sCnt + 1
                                seq entry (seq nextScopes (seq nextCnt (loop k6 (TablesV2 hdr owners nextScopes syms facets cInsts oCnt nextCnt yCnt fCnt cCnt) gCnt acc)))
                              3 -> do
                                k1 <- spendItemsV2 1 cur1
                                (stag, k2) <- readU8V2 k1
                                require (stag <= 6) "DP v2 symbol tag"
                                (oid, k3) <- readNatV2 k2
                                OwnerEntryV2 ownerObj@(O.Owner opkg omod) _ <- case IM.lookup oid owners of
                                  T.Just o -> ioReturn o
                                  T.Nothing -> need (T.Left "DP v2 symbol owner")
                                (symObj, k4) <-
                                  if stag == 5
                                    then do
                                      (hk, kNext) <- readTextV2 False k3
                                      ioReturn (O.Restricted (O.Dictionary ownerObj hk), kNext)
                                    else do
                                      (spell, x1) <- readTextV2 False k3
                                      (rl, x2) <- readRoleV2 x1
                                      ent <- need (reconstructEntityV2 omod spell rl)
                                      let kObj = O.Key opkg ent
                                      case stag of
                                        0 -> ioReturn (O.Exposed kObj, x2)
                                        1 -> ioReturn (O.Restricted (O.Layout kObj), x2)
                                        2 -> ioReturn (O.Restricted (O.Wrapper kObj), x2)
                                        3 -> ioReturn (O.Restricted (O.DefaultMethod kObj), x2)
                                        4 -> do
                                          (slot, x3) <- readNatV2 x2
                                          ioReturn (O.Restricted (O.Superclass kObj slot), x3)
                                        6 -> ioReturn (O.Restricted (O.MethodSelector kObj), x2)
                                        _ -> need (T.Left "DP v2 symbol tag")
                                require (O.compareOwner ownerObj (O.origin symObj) == 0) "DP v2 symbol owner mismatch"
                                let nextSyms = IM.insert yCnt symObj syms
                                    nextCnt = yCnt + 1
                                seq symObj (seq nextSyms (seq nextCnt (loop k4 (TablesV2 hdr owners scopes nextSyms facets cInsts oCnt sCnt nextCnt fCnt cCnt) gCnt acc)))
                              4 -> do
                                k1 <- spendItemsV2 1 cur1
                                (atag, k2) <- readU8V2 k1
                                (facetObj, k3) <-
                                  if atag == 0
                                    then ioReturn (IdentityV2, k2)
                                    else do
                                      asp <- decodeAspectV2 atag
                                      (d32, x1) <- readExactBytesV2 32 k2
                                      (prot, x2) <- readU8V2 x1
                                      require (prot <= 1) "DP v2 facet flag"
                                      (cls, x3) <- readTextV2 True x2
                                      ioReturn (ObservedV2 asp d32 (prot == 1) cls, x3)
                                let nextFacets = IM.insert fCnt facetObj facets
                                    nextCnt = fCnt + 1
                                seq facetObj (seq nextFacets (seq nextCnt (loop k3 (TablesV2 hdr owners scopes syms nextFacets cInsts oCnt sCnt yCnt nextCnt cCnt) gCnt acc)))
                              6 -> do
                                k1 <- spendItemsV2 1 cur1
                                (oid, k2) <- readNatV2 k1
                                (csid, k3) <- readNatV2 k2
                                require (oid < oCnt && csid < yCnt) "DP v2 class inst ref"
                                (d32, k4) <- readExactBytesV2 32 k3
                                let entry = ClassInstV2 oid csid d32
                                    nextInsts = IM.insert cCnt entry cInsts
                                    nextCnt = cCnt + 1
                                seq entry (seq nextInsts (seq nextCnt (loop k4 (TablesV2 hdr owners scopes syms facets nextInsts oCnt sCnt yCnt fCnt nextCnt) gCnt acc)))
                              5 -> do
                                k1 <- spendItemsV2 1 cur1
                                (oid, k2) <- readNatV2 k1
                                case IM.lookup oid owners of
                                  T.Just (OwnerEntryV2 (O.Owner opkg _) (T.Just _)) ->
                                    require (eqString opkg pkg) "DP v2 group package"
                                  _ -> need (T.Left "DP v2 group owner")
                                (sref, k3) <- readNatV2 k2
                                require (sref <= sCnt) "DP v2 group scope"
                                (gfl, k4) <- readU8V2 k3
                                require (gfl < 16) "DP unsupported version"
                                let mtag = andInt gfl 3
                                    wild = andInt gfl 4 /= 0
                                    hasAst = andInt gfl 8 /= 0
                                modeObj <- case mtag of
                                  0 -> ioReturn KeepRawV2
                                  1 -> ioReturn AdaptedBodyV2
                                  2 -> ioReturn ModuleOnlyV2
                                  _ -> need (T.Left "DP v2 body mode")
                                (mAst, k4b) <-
                                  if hasAst
                                    then do
                                      (d32, kNext) <- readExactBytesV2 32 k4
                                      ioReturn (T.Just d32, kNext)
                                    else ioReturn (T.Nothing, k4)
                                (mems, k5) <- readVecV2 (readTextV2 False) k4b
                                require (mtag == 2 || L.not (L.null mems)) "DP v2 empty group"
                                let readPrb x0 = do
                                      (sid, x1) <- readNatV2 x0
                                      require (sid < sCnt) "DP v2 probe scope"
                                      (code, x2) <- readU8V2 x1
                                      stg <- decodeStageV2 (quotInt code 2)
                                      let sp = if remInt code 2 == 0 then F.Terms else F.Types
                                      (spell, x3) <- readTextV2 False x2
                                      (at, x4) <- readU8V2 x3
                                      (ans, x5) <- case at of
                                        0 -> ioReturn (MissV2, x4)
                                        1 -> ioReturn (LocalShadowV2, x4)
                                        2 -> do
                                          (sy, y1) <- readNatV2 x4
                                          (fa, y2) <- readNatV2 y1
                                          require (sy < yCnt && fa < fCnt) "DP v2 probe hit"
                                          ioReturn (HitV2 sy fa, y2)
                                        3 -> do
                                          (sids, y1) <- readVecV2 readNatV2 x4
                                          let checkS ys = case ys of
                                                [] -> ioReturn ()
                                                y : more -> do
                                                  require (y < yCnt) "DP v2 probe mult sym"
                                                  checkS more
                                          checkS sids
                                          (rk, y2) <- readNatV2 y1
                                          let cnt = L.length sids
                                          require (cnt >= 2 && rk <= cnt) "DP v2 probe mult"
                                          ioReturn (MultipleV2 sids rk, y2)
                                        _ -> need (T.Left "DP v2 probe answer")
                                      ioReturn (ProbeV2 sid stg sp spell ans, x5)
                                    readUses x0 = do
                                      (cnt, x1@(CursorV2 _ _ pU eU _ _ _ _ _)) <- readNatV2 x0
                                      require (cnt <= eU - pU) "DP v2 use count"
                                      x2 <- spendItemsV2 cnt x1
                                      let goU :: Int -> Int -> Int -> [UseV2] -> CursorV2 -> IO ([UseV2], CursorV2)
                                          goU n prevS prevF accU curU =
                                            if n == 0
                                              then let out = L.reverse accU in seq out (ioReturn (out, curU))
                                              else do
                                                (sy, y1) <- readNatV2 curU
                                                (fa, y2) <- readNatV2 y1
                                                require (sy < yCnt && fa < fCnt) "DP v2 use ref"
                                                require (sy > prevS || (sy == prevS && fa > prevF)) "DP v2 use order"
                                                let u = UseV2 sy fa
                                                    more = u : accU
                                                    remN = n - 1
                                                seq u (seq more (seq remN (goU remN sy fa more y2)))
                                      goU cnt (0 - 1) (0 - 1) [] x2
                                    readCand x0 = do
                                      (fl, x1) <- readU8V2 x0
                                      require (fl < 16) "DP unsupported version"
                                      rt <- decodeRouteV2 (andInt fl 3)
                                      let reach = andInt fl 4 /= 0
                                          en = andInt fl 8 /= 0
                                      (sy, x2) <- readNatV2 x1
                                      require (sy < yCnt) "DP v2 cand sym"
                                      (hk, x3) <- readTextV2 False x2
                                      ioReturn (CandidateV2 rt sy hk reach en, x3)
                                    activeAt :: Int -> [CandidateV2] -> Bool
                                    activeAt i cs = case cs of
                                      [] -> False
                                      CandidateV2 _ _ _ reach en : rest ->
                                        if i == 0 then reach && en else activeAt (i - 1) rest
                                    readSit x0 = do
                                      (sk, x1) <- readTextV2 False x0
                                      (ctx, x2) <- readTextV2 False x1
                                      (gs, x3) <- readVecV2 (readTextV2 False) x2
                                      (cs, x4) <- readVecV2 readCand x3
                                      (st, x5) <- readU8V2 x4
                                      (sel, x6) <- case st of
                                        0 -> ioReturn (Absent, x5)
                                        1 -> do
                                          (idx, y1) <- readNatV2 x5
                                          require (idx < L.length gs) "DP v2 site given"
                                          ioReturn (Given idx, y1)
                                        2 -> do
                                          (idx, y1) <- readNatV2 x5
                                          require (idx < L.length cs && activeAt idx cs) "DP v2 site chosen"
                                          ioReturn (Chosen idx, y1)
                                        _ -> need (T.Left "DP v2 site selection")
                                      ioReturn (SiteV2 sk ctx gs cs sel, x6)
                                    readQueried x0 = do
                                      (cnt, x1@(CursorV2 _ _ pQ eQ _ _ _ _ _)) <- readNatV2 x0
                                      require (cnt <= eQ - pQ) "DP v2 queried count"
                                      x2 <- spendItemsV2 cnt x1
                                      let goQ :: Int -> Int -> [Int] -> CursorV2 -> IO ([Int], CursorV2)
                                          goQ n prev accQ curQ =
                                            if n == 0
                                              then let out = L.reverse accQ in seq out (ioReturn (out, curQ))
                                              else do
                                                (cid, y1) <- readNatV2 curQ
                                                require (cid < cCnt && cid > prev) "DP v2 queried class"
                                                let more = cid : accQ
                                                    remN = n - 1
                                                seq more (seq remN (goQ remN cid more y1))
                                      goQ cnt (0 - 1) [] x2
                                (prbs, k6) <- readVecV2 readPrb k5
                                (uses, k7) <- readUses k6
                                (sits, k8) <- readVecV2 readSit k7
                                (qrys, k9) <- readQueried k8
                                let grp = GroupV2 oid sref modeObj wild mAst mems prbs uses sits qrys
                                nextAcc <- need (step tbl acc grp)
                                let nextG = gCnt + 1
                                seq nextAcc (seq nextG (loop k9 tbl nextG nextAcc))
                              _ -> need (T.Left "DP v2 unknown tag")
                      loop c5 initTables 0 seed
                  )
              expectedRaw <- hexToBytes32 expectedHex
              actualRaw <- case file of
                ReaderV2 handle -> checked (readByteRangeOrError handle end 32)
                SnapshotV2 bytes -> do
                  seal <- newByteArray 32 0
                  checkIO (copyByteArraySliceOrError (seal, 0) (bytes, end) 32)
                  ioReturn seal
              same <- byteArrayEqual expectedRaw actualRaw
              require same "DP v2 stream checksum"
              ioReturn result
          )
    )
