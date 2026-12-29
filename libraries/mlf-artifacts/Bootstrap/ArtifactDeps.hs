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
  )
where

import qualified Bootstrap.ArtifactOwners as O
import Bootstrap.ArtifactReader (checked, require)
import qualified Bootstrap.ArtifactReader as R
import qualified Bootstrap.BinaryCodec as W
import qualified Bootstrap.Host as Host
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
withFile file action = do
  result <- attempt action
  closed <- closeByteHandleOrError file
  value <- need result
  require (eqString closed "") closed
  ioReturn value

-- Stage on the destination filesystem. Never truncate an existing file or
-- reuse a predictable staging path. Only remove a directory we allocated.
atomic :: forall a. String -> (Int -> IO a) -> IO a
atomic path emit = do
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
          value <- withFile file (emit file)
          checkIO (Host.renameNative temporary path)
          ioReturn value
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
