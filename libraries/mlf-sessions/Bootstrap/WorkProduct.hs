-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- The resolver, checker and object inspector are independent inputs.
-- A decoded cache entry is never evidence of its own authority.
module Bootstrap.WorkProduct
  ( Env (..),
    CallMode (..),
    FamilyState (..),
    FamilyFact (..),
    CallContract (..),
    Targets (..),
    PortFact (..),
    LocalChunk (..),
    computeWorkProductKey,
    envDigest,
    WorkProductManifest (..),
    LinkFacts (..),
    Evidence (..),
    Admitted,
    encodeManifest,
    decodeManifest,
    admitWorkProduct,
    verifyLinkClosure,
    SharedHelpers,
    sharedHelperKey,
    admitSharedHelpers,
    verifyWithHelpers,
    GlueSpec (..),
    glueKey,
    AdmittedGlue,
    admitGlue,
    verifyWithGlue,
    helperDefinitions,
    gcSignature,
    publicFunction,
    probeSignature,
  )
where

import Bootstrap.ArtifactDeclarations (Codec (..), get, list, name, pair, put, triple, via)
import qualified Bootstrap.ArtifactGroups as G
import qualified Bootstrap.ArtifactManifest as A
import qualified Bootstrap.ArtifactOwners as O
import qualified Bootstrap.ArtifactReader as R
import qualified Bootstrap.ArtifactTypes as T
import qualified Bootstrap.BinaryCodec as B
import Bootstrap.CguPlan (need)
import qualified Bootstrap.CguPlan as C
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.Map as M
import qualified Bootstrap.NCG.Object as Obj
import qualified Bootstrap.NCG.Target as Target
import qualified Bootstrap.Native.Helpers as H
import qualified Bootstrap.Native.LowIR as L
import qualified Bootstrap.Native.Runtime as N
import qualified Bootstrap.Set as S
import Bootstrap.Std
import Bootstrap.Types
import MLF.Primitive

data CallMode = ModeM1 | ModeM2 | ModeM3

-- Schema, producer image, checker schema, backend version, triple, object
-- format, data layout, endianness, CPU features, relocation model, flags,
-- runtime ABI, GC/stack maps, helper policy, call mode and adapter policy.
data Env
  = Env
      String
      String
      String
      String
      String
      String
      String
      String
      [String]
      String
      [String]
      String
      String
      String
      CallMode
      C.AdapterPolicy

data FamilyState = FamilyOpaque | FamilyOpen | FamilyComplete [(String, Int, [Bool], [String])]

-- Fully qualified type, accessible universe, erasure and wrapper presence.
data FamilyFact = FamilyFact String FamilyState !Bool !Bool

data CallContract = CallGetterOnly | CallCanonical !Int | CallDirectWorker !Bool !Int [Int]

-- A nonempty set in getter-first order. An import and an export both
-- describe exactly their selected names. One parameter can use two names.
data Targets = Getter | Canonical | DirectWorker | GetterCanonical | GetterWorker

-- Resolved full identity (including protection), targets, alpha-scheme digest,
-- role, evidence tag, visibility, grant path, used kinds and layout facts.
data PortFact
  = PortFact
      C.Entity
      Targets
      String
      String
      String
      String
      [O.Owner]
      [(String, String)]
      [FamilyFact]
      CallContract

-- Only stable, owner-local SCC ordinals. Parameter order describes the
-- actual occurrence-to-port mapping, not an unordered import interface.
-- Body and local fact digests are supplied by the checked chunk producer.
data LocalChunk
  = LocalChunk
      O.Owner
      [G.Group]
      String
      [String]
      [(Int, PortFact)]
      [(Int, PortFact, [Int])]

modeName :: CallMode -> String
modeName mode = case mode of
  ModeM1 -> "M1"
  ModeM2 -> "M2"
  ModeM3 -> "M3"

frame = C.Fields

utf8 = C.TextField

number = C.WordField

flag = C.BitField

texts xs = frame (map utf8 xs)

wordsKey xs = frame (map number xs)

nonempty s = stringLength s > 0

unique cmp xs = S.toAscList (S.fromList cmp xs)

distinct cmp xs = S.size (S.fromList cmp xs) == length xs

environment :: Env -> C.KeyField
environment (Env schema image checker backend tripleName format layout endian cpu relocation flags abi gc helpers mode (C.AdapterCap cap)) =
  frame
    [ utf8 schema,
      utf8 image,
      utf8 checker,
      utf8 backend,
      utf8 tripleName,
      utf8 format,
      utf8 layout,
      utf8 endian,
      texts (unique compareString cpu),
      utf8 relocation,
      texts flags,
      utf8 abi,
      utf8 gc,
      utf8 helpers,
      utf8 (modeName mode),
      number cap
    ]

envDigest :: Env -> IO (Either String String)
envDigest env = case validateEnv env of
  Left e -> ioReturn (Left e)
  Right _ -> C.fieldsDigest (environment env)

targetOf (Env _ _ _ _ tripleName format _ _ _ _ _ _ _ _ _ _) =
  case Target.parseTriple tripleName of
    Nothing -> Left "WP target triple"
    Just target -> do
      let expected = case Target.targetFormat target of
            Target.FormatELF -> "elf"
            Target.FormatCOFF -> "coff"
            Target.FormatMachO -> "mach-o"
      ensure (format == expected) "WP object format"
      Right (Target.targetABI target)

isWin64 abi = Target.eqCallingConv abi Target.ABIWin64

hybrid (Env _ _ _ _ _ _ _ _ _ _ _ _ _ helpers _ _) = helpers == "hybrid"

validateEnv :: Env -> Either String ()
validateEnv env@(Env schema image checker backend tripleName format layout endian cpu relocation flags abi gc helpers _ (C.AdapterCap cap)) = do
  ensure
    ( all nonempty [schema, image, checker, backend, tripleName, format, layout, endian, relocation, gc, helpers]
        && all nonempty cpu
        && all nonempty flags
    )
    "incomplete WP environment"
  ensure (abi == "v10") "unsupported WP runtime"
  ensure (helpers == "local" || hybrid env) "WP helper policy"
  convention <- targetOf env
  ensure (cap == (if isWin64 convention then 3 else 4)) "WP adapter cap"

-- LLVM/Library.hs:327-349 allocates stable crate tags inside the u47
-- identity space of both PACKED and WIDE (mlf_runtime_internal.h:176-188).
-- This also covers nullary crate constructors, even though Native/Case.hs
-- can represent a larger immediate in an arbitrary whole-program plan.
validTag n = n >= 0 && n < 140737488355328

familyName (FamilyFact nominal _ _ _) = nominal

familyKey :: FamilyFact -> Either String C.KeyField
familyKey (FamilyFact nominal state erased wrapper) = do
  ensure (nonempty nominal) "WP family name"
  let constructor (nameKey, tag, strict, reps) = do
        ensure (nonempty nameKey && length strict == length reps && all nonempty reps) "WP field shape"
        ensure (validTag tag) "WP constructor tag range"
        Right (frame [utf8 nameKey, number tag, frame (map flag strict), texts reps])
  body <- case state of
    FamilyOpaque -> do
      ensure (not erased && not wrapper) "opaque WP representation"
      Right (frame [utf8 "opaque"])
    FamilyOpen -> do
      ensure (not erased) "WP erasure shape"
      Right (frame [utf8 "open"])
    FamilyComplete rows -> do
      ensure (not (null rows)) "empty WP family"
      -- One non-strict field, as in Parser.newtypeDeclaration. A hidden
      -- or incomplete family cannot authorize representation erasure.
      let unary = case rows of
            [(_, _, [False], [_])] -> True
            _ -> False
      ensure (not erased || unary) "WP erasure shape"
      -- Canonicalize and check name uniqueness in one balanced tree.
      -- Splitting a long list for merge sort would consume linear stack.
      let byName = M.fromList compareString (map (\row@(nameKey, _, _, _) -> (nameKey, row)) rows)
      ensure
        ( M.size byName
            == length rows
            && distinct compareInt (map (\(_, i, _, _) -> i) rows)
        )
        "duplicate WP constructor"
      items <- traverseEither constructor (M.elems byName)
      Right (frame [utf8 "complete", frame items])
  Right (frame [utf8 nominal, body, flag erased, flag wrapper])

callKey contract = case contract of
  CallGetterOnly -> frame [utf8 "getter"]
  CallCanonical k -> frame [utf8 "canonical", number k]
  CallDirectWorker exists k order -> frame [utf8 "worker", flag exists, number k, wordsKey order]

-- Available direct entries are contract facts even for a getter-only
-- observation. Derive all names and arities from the resolved origin.
targetsOf entity targets contract =
  let boxed = (C.getter entity, 0)
      k = case contract of
        CallCanonical n -> n
        CallDirectWorker _ n _ -> n
        CallGetterOnly -> 0
      canonical = (C.canonical entity, k)
      worker = (C.worker entity, k)
   in case targets of
        Getter -> [boxed]
        Canonical -> [canonical]
        DirectWorker -> [worker]
        GetterCanonical -> [boxed, canonical]
        GetterWorker -> [boxed, worker]

validateCall :: Env -> C.Entity -> Targets -> CallContract -> Either String ()
validateCall (Env _ _ _ _ _ _ _ _ _ _ _ _ _ _ mode (C.AdapterCap cap)) entity targets contract =
  let boxed = case targets of Getter -> True; _ -> False
      m2 = case targets of Canonical -> True; GetterCanonical -> True; _ -> boxed
      m3 = case targets of DirectWorker -> True; GetterWorker -> True; _ -> boxed
      ok = case (mode, contract) of
        (ModeM1, CallGetterOnly) -> boxed
        (ModeM2, CallGetterOnly) -> boxed
        (ModeM2, CallCanonical k) -> m2 && k > 0 && k == C.arityOf entity && k <= cap
        (ModeM3, CallDirectWorker exists k order) ->
          if exists
            then m3 && k > 0 && distinct compareInt order && all (\i -> i >= 0 && i < k) order
            else k == 0 && null order && boxed
        _ -> False
   in ensure ok "WP call contract"

portKey :: Env -> O.Owner -> PortFact -> Either String C.KeyField
portKey env caller (PortFact entity targets scheme role evidence visibility path kinds families contract) = do
  ensure (O.compareOwner caller (C.callerOf entity) == 0) "WP port authority"
  ensure (A.validDigest scheme && all nonempty [role, evidence, visibility]) "WP port facts"
  validateCall env entity targets contract
  ensure (all (\(n, k) -> nonempty n && nonempty k) kinds && distinct compareString (map fst kinds)) "WP nominal kinds"
  ensure (distinct compareString (map familyName families)) "WP family facts"
  layouts <- traverseEither familyKey families
  let kind (n, k) = frame [utf8 n, utf8 k]
  Right
    ( frame
        [ C.EntityField entity,
          texts (map fst (targetsOf entity targets contract)),
          utf8 scheme,
          flag (C.protectedOf entity),
          utf8 role,
          utf8 evidence,
          utf8 visibility,
          frame (map C.OwnerField path),
          frame (map kind kinds),
          frame layouts,
          callKey contract
        ]
    )

groupKey group = case group of
  G.Single i -> frame [utf8 "single", number i]
  G.Recursive ids -> frame [utf8 "recursive", wordsKey ids]

portEntity (PortFact entity _ _ _ _ _ _ _ _ _) = entity

chunkOwner (LocalChunk who _ _ _ _ _) = who

imports (LocalChunk _ _ _ _ bindings _) = map snd bindings

exports (LocalChunk _ _ _ _ _ bindings) = map (\(_, p, _) -> p) bindings

chunkKey :: Env -> LocalChunk -> Either String (C.KeyField, [C.KeyField])
chunkKey env (LocalChunk who groups body facts bindings outputs) = do
  ensure (A.validDigest body && all A.validDigest facts) "WP local digest"
  let slots group = case group of
        G.Single i -> [i]
        G.Recursive ids -> ids
      validSlots ids = eqList (\a b -> a == b) ids (range 0 (length ids - 1))
      argument (_, port) = portKey env who port
      result (i, port, path) = do
        ensure (O.compareOwner who (O.origin (C.original (portEntity port))) == 0) "WP export owner"
        key <- portKey env who port
        Right (frame [number i, key, wordsKey path])
  ensure (all (\g -> not (null (slots g))) groups && distinct compareInt (concatMap slots groups)) "WP local SCC"
  ensure (validSlots (map fst bindings) && validSlots (map (\(i, _, _) -> i) outputs)) "WP local ordinal"
  args <- traverseEither argument bindings
  results <- traverseEither result outputs
  let parameters = zipWith (\(i, _) key -> frame [number i, key]) bindings args
  Right (frame [C.OwnerField who, frame (map groupKey groups), utf8 body, texts facts, frame parameters, frame results], args)

workKey :: Env -> C.CguId -> [LocalChunk] -> Either String C.KeyField
workKey env unit chunks = do
  validateEnv env
  let owners = map chunkOwner chunks
  ensure
    ( distinct O.compareOwner owners
        && eqList
          (\a b -> O.compareOwner a b == 0)
          (unique O.compareOwner owners)
          (unique O.compareOwner (C.members unit))
    )
    "WP owner coverage"
  keys <- traverseEither (chunkKey env) chunks
  used <- C.uniqueFields (concatMap snd keys)
  Right (frame [utf8 "mlf.wp/v1", environment env, utf8 (C.idHex unit), frame (map fst keys), frame used])

computeWorkProductKey :: Env -> C.CguId -> [LocalChunk] -> IO (Either String String)
computeWorkProductKey env unit chunks = case workKey env unit chunks of
  Left e -> ioReturn (Left e)
  Right key -> C.fieldsDigest key

-- Definitions retain their actual visibility. All references here are
-- calls. Helper address roots and external data locations are separate.
-- The remaining fields are init dependencies, qualified constructor tags,
-- stack map function count and section bytes, and optional init symbol.
data LinkFacts
  = LinkFacts
      [(String, Obj.Visibility, N.Signature)]
      [(String, N.Signature)]
      [String]
      [String]
      [String]
      [String]
      [(String, String, Int)]
      !Int
      !Int
      (Maybe String)

-- Key, checked-input certificate, exact object SHA-256 and environment.
data WorkProductManifest = WorkProductManifest String String String String LinkFacts

-- Independent checker certificate and trusted pin of the inspected
-- manifest (including its object hash). Never read these out of the hit.
data Evidence = Evidence String String

data Admitted = Admitted C.CguId String String [PortFact] [PortFact] LinkFacts

-- Reuse the bounded artifact payload codec. Versioned separately from
-- identity framing. The latter never uses the payload's local name slots.
fixed = Codec T.putFixed T.getFixed

enumCodec :: forall a. (a -> Int) -> [a] -> Codec a
enumCodec code cases = Codec (\v -> T.putWord (code v)) readTag
  where
    readTag input = do
      (tag, next) <- T.getWord input
      case at tag cases of
        Just result -> B.returnRead (result, next)
        Nothing -> B.failRead "WP manifest tag"

visibilityCode :: Obj.Visibility -> Int
visibilityCode visibility = case visibility of
  Obj.Local -> 0
  Obj.Exported -> 1

low = enumCodec L.typeCode [L.LGc, L.LPtr, L.LI1, L.LI8, L.LI16, L.LI32, L.LI64, L.LF64]

signature = via (\(N.Signature xs ys) -> (xs, ys)) (uncurry N.Signature) (pair (list low) (list low))

visibility = enumCodec visibilityCode [Obj.Local, Obj.Exported]

initName :: Codec (Maybe String)
initName = Codec (\v -> put (list name) (maybeToList v)) readOptional
  where
    readOptional input = do
      (names, next) <- get (list name) input
      B.checkRead (length names <= 1) "WP init count"
      B.returnRead (listToMaybe names, next)

factsCodec :: Codec LinkFacts
factsCodec = via lower raise (triple symbols roots layout)
  where
    symbols = pair (list (triple name visibility signature)) (list (pair name signature))
    roots = pair (pair (list name) (list name)) (pair (list name) (list name))
    layout = triple (list (triple name name fixed)) (pair fixed fixed) initName
    lower (LinkFacts ds rs calls addresses external edges tags count bytes entry) =
      ((ds, rs), ((calls, addresses), (external, edges)), (tags, (count, bytes), entry))
    raise ((ds, rs), ((calls, addresses), (external, edges)), (tags, (count, bytes), entry)) =
      LinkFacts ds rs calls addresses external edges tags count bytes entry

manifest :: Codec WorkProductManifest
manifest = via lower raise (triple (pair name name) (pair name name) factsCodec)
  where
    lower (WorkProductManifest key cert object env facts) = ((key, cert), (object, env), facts)
    raise ((key, cert), (object, env), facts) = WorkProductManifest key cert object env facts

budget = T.start B.defaultLimits 268435456

encodeManifest :: WorkProductManifest -> IO (Either String ByteArray)
encodeManifest item =
  C.attempt
    ( do
        initial <- need budget
        (bytes, _) <- T.writePayload initial (\out -> put name "mlf.wp.manifest/v1" out >>= put manifest item) >>= need
        ioReturn bytes
    )

decodeManifest :: ByteArray -> IO (Either String WorkProductManifest)
decodeManifest bytes =
  C.attempt
    ( do
        initial <- need budget
        (item, _) <-
          T.readPayload
            initial
            bytes
            ( \input -> do
                (version, next) <- get name input
                B.checkRead (version == "mlf.wp.manifest/v1") "WP manifest version"
                get manifest next
            )
            >>= need
        ioReturn item
    )

gcSignature :: Int -> N.Signature
gcSignature n = N.Signature (replicate n L.LGc) [L.LGc]

publicFunction nameKey n = (nameKey, Obj.Exported, gcSignature n)

probeSignature = N.Signature [] []

sameSignature (N.Signature xs results) (N.Signature ys actual) =
  eqList L.sameType xs ys && eqList L.sameType results actual

-- Cross-unit CGU functions have a single boxed result. Materialize no
-- parameter list based on an untrusted arity.
matchesArity (N.Signature args results) k =
  length args == k && all (L.sameType L.LGc) args && eqList L.sameType results [L.LGc]

portTargets (PortFact e targets _ _ _ _ _ _ _ contract) = targetsOf e targets contract

visible (n, v, sig) = case v of
  Obj.Exported -> Just (n, sig)
  Obj.Local -> Nothing

checkFunctions :: [(String, Int)] -> [(String, N.Signature)] -> Either String ()
checkFunctions expected actual = do
  let available = M.fromList compareString actual
      matches (n, k) = case M.lookup compareString n available of
        Just sig -> matchesArity sig k
        Nothing -> False
  ensure (M.size available == length actual && M.size available == S.size (S.fromList compareString (map fst expected))) "WP symbol coverage"
  ensure (all matches expected) "WP symbol signature"

-- StackMap.hs:1952-1959 rejects zero sites. Lines 2035-2053 and
-- runtime/mlf_stackmap.h:85-87 give a 32-byte header and at least
-- 24 + 8 bytes per function. A 56-byte one-function unit is impossible.
validStackMaps count bytes =
  if count == 0
    then bytes == 0
    else count > 0 && bytes >= 64 && bytes <= 2147483647 && remInt bytes 8 == 0 && count <= quotInt (bytes - 32) 32

isHelper n = isJust (H.helperSignature n)

-- NCG.checkSharedRoot: these continuations require private entry state.
shareable n =
  isHelper n && notElem eqString n ["mlf.force.enter", "mlf.force.spine", "mlf.apply.2.multi", "mlf.apply.2.closure"]

-- Delegate dependency discovery to the very bodies used for emission.
-- Publish only requested shared roots, never their private dependencies.
helperDefinitions :: [String] -> [String] -> Either String [(String, Obj.Visibility, N.Signature)]
helperDefinitions local published = do
  let roots = append local published
      exposed = S.fromList compareString published
      describe fn =
        let n = H.helperName fn
            binding = if S.member compareString n exposed then Obj.Exported else Obj.Local
         in case H.helperSignature n of
              Nothing -> Left "WP helper signature"
              Just sig -> Right (n, binding, sig)
  ensure (all isHelper roots) "WP helper root"
  ensure (all shareable published) "WP private helper"
  traverseEither describe (H.helpersFor roots)

checkHelpers local published defs = do
  expected <- helperDefinitions local published
  let actual = M.fromList compareString (mapMaybe (\(n, v, s) -> if isHelper n then Just (n, (v, s)) else Nothing) defs)
      matches _ (n, binding, sig) = case M.lookup compareString n actual of
        Nothing -> Left "WP helper closure"
        Just (v, s) -> do
          ensure (visibilityCode v == visibilityCode binding) "WP helper visibility"
          ensure (sameSignature s sig) "WP helper signature"
  ensure (M.size actual == length expected) "WP helper closure"
  foldEither matches () expected

-- These are external calls after final linkage. Calls already satisfied by
-- local definitions must not appear here. Address roots always stay local.
checkObject :: Env -> LinkFacts -> Either String [(String, N.Signature)]
checkObject env (LinkFacts defs refs calls addrs external edges tags count bytes _) = do
  abi <- targetOf env
  let reserved n = isJust (N.runtimeSignature n) || n == "___chkstk_ms" || elem eqString n N.runtimeGlobals
      runtime (n, sig) = case N.runtimeSignature n of
        Just expected -> sameSignature sig expected
        Nothing -> n == "___chkstk_ms" && isWin64 abi && sameSignature sig probeSignature
      names = map (\(n, _, _) -> n) defs
      defined = S.fromList compareString names
  -- Each defined function contributes at most one MSM1 function record.
  ensure (validStackMaps count bytes && count <= length defs) "WP stack maps"
  ensure (all (\n -> elem eqString n N.runtimeGlobals) external) "WP cross-unit data"
  ensure (all isHelper calls && all isHelper addrs && distinct compareString calls && distinct compareString addrs) "WP helper root"
  ensure (all A.validDigest edges && distinct compareString edges) "WP init edges"
  ensure (all (\(family, ctor, tag) -> validTag tag && nonempty family && nonempty ctor) tags) "WP tag identity"
  ensure (S.size defined == length defs) "WP duplicate definition"
  ensure (all (\n -> nonempty n && not (reserved n)) names) "WP reserved definition"
  ensure (distinct compareString (map fst refs)) "WP duplicate reference"
  ensure (all (\(n, _) -> S.notMember compareString n defined) refs) "WP local reference"
  Right (filter (\ref -> not (runtime ref)) refs)

checkReferences :: Env -> LinkFacts -> Either String [(String, N.Signature)]
checkReferences env facts@(LinkFacts defs _ calls addrs _ _ _ _ _ _) = do
  let private = if hybrid env then addrs else append calls addrs
  external <- checkObject env facts
  checkHelpers private [] defs
  let localNames = S.fromList compareString (map (\(n, _, _) -> n) defs)
      needed = filter (\n -> S.notMember compareString n localNames) calls
      importedHelpers = filter (\(n, _) -> isHelper n) external
      matches (n, sig) = case H.helperSignature n of
        Just expected -> sameSignature sig expected
        Nothing -> False
  ensure (all shareable needed) "WP private helper"
  ensure (eqList eqString (unique compareString needed) (unique compareString (map fst importedHelpers))) "WP helper references"
  ensure (all matches importedHelpers) "WP helper call signature"
  Right (filter (\(n, _) -> not (isHelper n)) external)

checkFacts :: Env -> C.CguId -> [PortFact] -> [PortFact] -> LinkFacts -> Either String ()
checkFacts env unit params outputs facts@(LinkFacts defs _ _ _ _ _ _ _ _ entry) = do
  let init = C.initSymbol unit
      offers = (init, 0) : concatMap portTargets outputs
  ensure (eqMaybe eqString entry (Just init)) "WP init symbol"
  external <- checkReferences env facts
  ensure (distinct compareString (map fst offers)) "WP duplicate export"
  checkFunctions offers (mapMaybe visible defs)
  -- Intra-SCC bindings retain their contracts, but never generate an
  -- undefined external reference or an initialization edge to themselves.
  let local = S.fromList O.compareOwner (C.members unit)
      imported p = S.notMember O.compareOwner (O.origin (C.original (portEntity p))) local
  checkFunctions (concatMap portTargets (filter imported params)) external

-- Both kinds of object must be independently pinned, including metadata.
authenticate env expected (Evidence trusted pin) blob item@(WorkProductManifest key cert object environmentHash _) = do
  current <- envDigest env >>= need
  R.require (current == environmentHash) "WP environment mismatch"
  R.require (key == expected) "WP stale key"
  R.require (A.validDigest cert && cert == trusted) "WP input certificate"
  bytes <- case blob of
    Nothing -> need (Left "missing WP object")
    Just dataBytes -> ioReturn dataBytes
  size <- lengthByteArray bytes
  R.require (size > 0) "empty WP object"
  actual <- byteArrayDigest bytes
  R.require (actual == object) "WP object digest"
  encoded <- encodeManifest item >>= need
  seal <- byteArrayDigest encoded
  R.require (seal == pin) "WP manifest pin"
  ioReturn current

admitWorkProduct ::
  Env ->
  C.CguId ->
  [LocalChunk] ->
  Evidence ->
  Maybe ByteArray ->
  WorkProductManifest ->
  IO (Either String Admitted)
admitWorkProduct env unit chunks evidence blob item@(WorkProductManifest _ _ object _ facts) =
  C.attempt
    ( do
        expected <- computeWorkProductKey env unit chunks >>= need
        current <- authenticate env expected evidence blob item
        let params = concatMap imports chunks
            outputs = concatMap exports chunks
        _ <- need (checkFacts env unit params outputs facts)
        ioReturn (Admitted unit object current params outputs facts)
    )

-- A shared helper object has neither a module owner nor an initializer.
-- Its exports are derived separately from the union of actual imports.
data SharedHelpers = SharedHelpers String String [String]

sharedHelperKey :: Env -> [String] -> IO (Either String String)
sharedHelperKey env roots =
  C.attempt
    ( do
        _ <- need (validateEnv env)
        R.require (hybrid env && not (null roots) && all shareable roots) "WP shared roots"
        C.fieldsDigest (frame [utf8 "mlf.wp.helpers/v1", environment env, texts (unique compareString roots)]) >>= need
    )

admitSharedHelpers :: Env -> [String] -> Evidence -> Maybe ByteArray -> WorkProductManifest -> IO (Either String SharedHelpers)
admitSharedHelpers env roots evidence blob item@(WorkProductManifest _ _ object _ facts@(LinkFacts defs _ calls addrs _ edges tags _ _ entry)) =
  C.attempt
    ( do
        key <- sharedHelperKey env roots >>= need
        current <- authenticate env key evidence blob item
        external <- need (checkObject env facts)
        R.require (null calls && null addrs && null edges && null tags && not (isJust entry) && null external && all (\(n, _, _) -> isHelper n) defs) "WP shared unit"
        _ <- need (checkHelpers [] roots defs)
        ioReturn (SharedHelpers current object (unique compareString roots))
    )

-- The checker supplies the entry's inventory, its owning CGU, a digest of
-- the glue body, and the actual ordered calls. A program root has no port.
data GlueSpec = GlueSpec O.Inventory O.Owner C.CguId String [String]

-- Only the checked trace, root identity and unresolved calls survive.
data AdmittedGlue = AdmittedGlue C.CguId String String String [String] [String]

glueIdentity :: Env -> GlueSpec -> IO (Either String (String, String))
glueIdentity env (GlueSpec table owner unit body trace) =
  C.attempt
    ( do
        digest <- envDigest env >>= need
        root <- C.rootSymbol table owner >>= need
        R.require (any (\who -> O.compareOwner who owner == 0) (C.members unit)) "WP glue owner"
        R.require (A.validDigest body) "WP glue body"
        let valid n = stringLength n == 75 && stringSlice n 0 6 == "mlf_u_" && A.validDigest (stringSlice n 6 64) && stringSlice n 70 5 == "_init"
        R.require (all valid trace && distinct compareString trace && elem eqString (C.initSymbol unit) trace) "WP glue trace"
        key <- C.fieldsDigest (frame [utf8 "mlf.wp.glue/v1", utf8 digest, utf8 root, utf8 (C.idHex unit), utf8 "mlf_entry", utf8 body, texts trace]) >>= need
        ioReturn (key, root)
    )

glueKey :: Env -> GlueSpec -> IO (Either String String)
glueKey env spec = glueIdentity env spec >>= \result -> ioReturn (mapEither fst result)

-- The thin entry may call runtime and helpers, but the only business
-- references it can make are calls to the approved initializers.
admitGlue :: Env -> GlueSpec -> Evidence -> Maybe ByteArray -> WorkProductManifest -> IO (Either String AdmittedGlue)
admitGlue env spec@(GlueSpec _ _ unit _ trace) evidence blob item@(WorkProductManifest _ _ object _ facts@(LinkFacts defs refs _ _ _ edges tags _ _ entry)) =
  C.attempt
    ( do
        (key, root) <- glueIdentity env spec >>= need
        current <- authenticate env key evidence blob item
        R.require (eqMaybe eqString entry (Just "mlf_entry") && null edges && null tags) "WP glue entry"
        external <- need (checkReferences env facts)
        let public = M.fromList compareString (mapMaybe visible defs)
            matches n wanted = case M.lookup compareString n public of
              Nothing -> False
              Just actual -> sameSignature wanted actual
        R.require
          ( M.size public
              == 2
              && matches "main" (N.Signature [L.LI32, L.LPtr] [L.LI32])
              && matches "mlf_entry" (gcSignature 0)
              && all (\(n, _, _) -> n == "main" || n == "mlf_entry" || isHelper n) defs
          )
          "WP glue ABI"
        _ <- need (checkFunctions (map (\n -> (n, 0)) trace) external)
        ioReturn (AdmittedGlue unit current object root trace (filter isHelper (map fst refs)))
    )

unitId (Admitted unit _ _ _ _ _) = C.idHex unit

objectHash (Admitted _ object _ _ _ _) = object

owners (Admitted unit _ _ _ _ _) = C.members unit

ports (Admitted _ _ _ params outputs _) = append params outputs

initRow item@(Admitted _ _ _ _ _ (LinkFacts _ _ _ _ _ edges _ _ _ _)) = (unitId item, edges)

identities item = map (\port -> let e = portEntity port in (C.getter e, C.original e)) (ports item)

-- Full keys, rather than spelling or an object-local number, determine
-- equality. Include observed tags as well as every granted complete family.
data Tags = Tags !(Map (String, String) Int) !(IntMap (String, String))

tagStep (Tags byName byTag) (family, ctor, tag) = do
  let key = (family, ctor)
      cmp = comparePair compareString compareString
      previous = M.findWithDefault cmp tag key byName
      target = IM.findWithDefault key tag byTag
  ensure (previous == tag && cmp key target == 0) "WP constructor tag collision"
  Right (Tags (M.insert cmp key tag byName) (IM.insert tag key byTag))

-- Registers are keyed by resolved nominal identity, never by exporting
-- value. Opaque/open projections do not assert a complete universe. The
-- wrapper bit is a port grant, not a property of the physical layout.
data Nominals = Nominals !(Map String String) !(Map String (C.KeyField, Map String Int)) !Tags

indexNominal (Nominals kinds families tags) (PortFact _ _ _ _ _ _ _ observed facts _) = do
  let kind seen (n, k) = do
        ensure (M.findWithDefault compareString k n seen == k) "WP nominal kind"
        let next = M.insert compareString n k seen
        seq next (Right next)
      family state@(Nominals ks known assigned) (FamilyFact n universe erased _) = case universe of
        FamilyComplete rows -> do
          physical <- familyKey (FamilyFact n universe erased False)
          case M.lookup compareString n known of
            Just (previous, _) -> do
              order <- C.compareFields previous physical
              ensure (order == 0) "WP nominal layout"
              Right state
            Nothing -> do
              updated <- foldEither (\s (ctor, i, _, _) -> tagStep s (n, ctor, i)) assigned rows
              let members = M.fromList compareString (map (\(ctor, i, _, _) -> (ctor, i)) rows)
              Right (Nominals ks (M.insert compareString n (physical, members) known) updated)
        _ -> Right state
  next <- foldEither kind kinds observed
  foldEither family (Nominals next families tags) facts

-- Check raw observations only after collecting *all* complete families,
-- including those first exposed later in link order.
checkNominals items = do
  let empty = Nominals M.empty M.empty (Tags M.empty IM.empty)
      observations (Admitted _ _ _ _ _ (LinkFacts _ _ _ _ _ _ rows _ _ _)) = rows
  Nominals _ families initial <- foldEither indexNominal empty (concatMap ports items)
  let check seen row@(family, ctor, i) = do
        case M.lookup compareString family families of
          Nothing -> Right ()
          Just (_, members) -> ensure (eqMaybe (\x y -> x == y) (M.lookup compareString ctor members) (Just i)) "WP tag outside family"
        tagStep seen row
  _ <- foldEither check initial (concatMap observations items)
  Right ()

data Provider = Provider String PortFact

indexProvider table item@(Admitted _ _ _ _ outputs _) =
  let add seen port = do
        let n = C.getter (portEntity port)
        ensure (M.notMember compareString n seen) "WP duplicate provider"
        let next = M.insert compareString n (Provider (unitId item) port) seen
        seq next (Right next)
   in foldEither add table outputs

-- The provider can expose more than a client used. In particular, never
-- require a hidden representation to cross an opaque boundary. A complete
-- match must cover the *same* universe, even when old tags are unchanged.
checkObservations :: [(String, String)] -> [FamilyFact] -> PortFact -> Either String ()
checkObservations kinds families (PortFact _ _ _ _ _ _ _ offered visibleFacts _) = do
  let byKind = M.fromList compareString offered
      byFamily = M.fromList compareString (map (\f -> (familyName f, f)) visibleFacts)
      same (n, k) = eqMaybe eqString (M.lookup compareString n byKind) (Just k)
      match _ fact@(FamilyFact n state _ _) = case state of
        FamilyOpaque -> Right ()
        _ -> case M.lookup compareString n byFamily of
          Nothing -> Left "WP missing family"
          Just known -> do
            expected <- familyKey fact
            actual <- familyKey known
            order <- C.compareFields expected actual
            ensure (order == 0) "WP family contract"
  ensure (all same kinds) "WP kind contract"
  foldEither match () families

-- Compare the independently checked schemes as well as physical signatures.
-- In M3 the absence of a worker is a contract in its own right.
resolve :: Map String Provider -> Set String -> PortFact -> Either String (Set String)
resolve table seen requested@(PortFact e _ scheme role evidence access _ kinds families contract) =
  case M.lookup compareString (C.getter e) table of
    Nothing -> Left "WP missing provider"
    Just (Provider provider port@(PortFact source _ other kind proof providerAccess _ _ _ offered)) -> do
      ensure (scheme == other && role == kind && evidence == proof) "WP port signature"
      ensure (C.protectedOf e == C.protectedOf source && access == providerAccess) "WP port protection"
      checkObservations kinds families port
      let available (target, _) = isJust (lookup eqString target (portTargets port))
      ensure (all available (portTargets requested)) "WP missing function"
      case contract of
        CallGetterOnly -> Right ()
        _ -> do
          order <- C.compareFields (callKey contract) (callKey offered)
          ensure (order == 0) "WP direct contract"
      let next = S.insert compareString provider seen
      seq next (Right next)

checkEdges table item@(Admitted _ _ _ params _ _) = do
  resolved <- foldEither (resolve table) S.empty params
  let needed = S.delete compareString (unitId item) resolved
  ensure (eqList eqString (S.toAscList needed) (unique compareString (snd (initRow item)))) "WP init closure"

-- Input order is the actual link order. Reject extra (dead) objects,
-- missing dependencies, repeated owners and non-topological schedules.
verifyLinkClosure :: C.CguId -> [String] -> [Admitted] -> Either String ()
verifyLinkClosure = verifyWithHelpers Nothing

-- If needed, exactly one independently admitted helper object follows
-- the CGUs in the ordered digest list. It is not a runtime init vertex.
verifyWithHelpers :: Maybe SharedHelpers -> C.CguId -> [String] -> [Admitted] -> Either String ()
verifyWithHelpers = verifyClosure Nothing

-- The digest list is in link order: units, optional helpers, then glue.
verifyWithGlue :: AdmittedGlue -> Maybe SharedHelpers -> [String] -> [Admitted] -> Either String ()
verifyWithGlue glue@(AdmittedGlue entry _ _ _ _ _) shared = verifyClosure (Just glue) shared entry

verifyClosure :: Maybe AdmittedGlue -> Maybe SharedHelpers -> C.CguId -> [String] -> [Admitted] -> Either String ()
verifyClosure glue shared entry expected items = do
  let importsOf (Admitted _ _ _ _ _ (LinkFacts _ refs _ _ _ _ _ _ _ _)) = filter isHelper (map fst refs)
      extra = case glue of
        Nothing -> []
        Just (AdmittedGlue _ _ _ _ _ calls) -> calls
      required = unique compareString (append extra (concatMap importsOf items))
      hashes = map objectHash items
  objects <- case shared of
    Nothing -> do
      ensure (null required) "WP missing shared helpers"
      Right hashes
    Just (SharedHelpers digest object roots) -> do
      ensure (all (\(Admitted _ _ env _ _ _) -> env == digest) items) "mixed WP environments"
      ensure (eqList eqString required roots) "WP shared imports"
      Right (append hashes [object])
  case items of
    [] -> Left "empty WP closure"
    Admitted _ _ first _ _ _ : _ ->
      ensure (all (\(Admitted _ _ env _ _ _) -> env == first) items) "mixed WP environments"
  ensure (distinct O.compareOwner (concatMap owners items)) "WP duplicate owner"
  ensure (distinct compareString (map unitId items)) "WP unit collision"
  C.checkCollisions (concatMap identities items)
  table <- foldEither indexProvider M.empty items
  _ <- traverseEither (checkEdges table) items
  checkNominals items
  order <- C.runtimeInitOrder (C.idHex entry) (map initRow items)
  ensure (eqList eqString order (map unitId items)) "WP init order"
  case glue of
    Nothing -> ensure (eqList eqString expected objects) "WP object order"
    Just (AdmittedGlue _ digest object root trace _) -> do
      let initNameOf (Admitted unit _ _ _ _ _) = C.initSymbol unit
          distinctRoot (Admitted _ _ _ _ _ (LinkFacts defs _ _ _ _ _ _ _ _ _)) =
            all (\(n, _, _) -> n /= root && n /= "main" && n /= "mlf_entry") defs
      ensure (all (\(Admitted _ _ env _ _ _) -> env == digest) items) "mixed WP environments"
      ensure (all distinctRoot items && all (\(nameKey, _) -> nameKey /= root) (concatMap identities items)) "WP glue collision"
      ensure (eqList eqString trace (map initNameOf items)) "WP glue init order"
      ensure (eqList eqString expected (append objects [object])) "WP object order"
