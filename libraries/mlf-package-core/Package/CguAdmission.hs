-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- Trust the current checker and its independent inspection record, never
-- the candidate directory. Only a complete admitted plan may yield receipts.
-- Callers must supply each port's alpha-normalized scheme digest from
-- the same check that produced the current inventory and local chunks.
-- Equal arity and protection alone do not identify a checked scheme.
module Package.CguAdmission
  ( Input (..),
    Candidate,
    Verified,
    normalize,
    initTrace,
    keys,
    fresh,
    reload,
    admitSet,
    project,
  )
where

import qualified Bootstrap.ArtifactManifest as Manifest
import qualified Bootstrap.ArtifactOwners as O
import Bootstrap.CguPlan (need)
import qualified Bootstrap.CguPlan as A
import qualified Bootstrap.Map as M
import qualified Bootstrap.NCG as N
import qualified Bootstrap.NCG.Target as T
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Runtime as R
import qualified Bootstrap.Native.Verify as V
import qualified Bootstrap.Set as S
import Bootstrap.Std
import Bootstrap.Types
import qualified Bootstrap.WorkProduct as W
import MLF.Primitive
import qualified Package.CguBridge as B
import qualified Package.CguCache as K
import qualified Package.CguPolicy as P
import qualified Package.NativeArtifact as Native
import qualified Package.OS as OS

-- The glue has the link-wide resolution input and the actual functions
-- passed to the emitter. Its body digest includes the checked lowering.
data Input
  = UnitInput A.CguId [W.LocalChunk]
  | GlueInput [O.Scope] [O.Block] O.Owner A.CguId String [LowFunction]
  | SharedInput [String]

data Candidate = Candidate Input W.Evidence W.WorkProductManifest ByteArray (Maybe K.Receipt)

data Verified = Verified W.Env [Candidate]

canonical :: [String] -> [String]
canonical names = S.toAscList (S.fromList compareString names)

targetOf :: W.Env -> Either String T.Target
targetOf (W.Env _ _ _ _ triple _ _ _ _ _ _ _ _ _ _ _) =
  case T.parseTriple triple of
    Nothing -> Left "unsupported admission target"
    Just target -> Right target

-- Canonicalize before either key. Preserve ordered switches (including
-- repetitions). The current NCG bridge only emits hybrid units.
normalize :: W.Env -> Either String (W.Env, K.Environment)
normalize env@(W.Env schema image checker backend _ format layout endian cpu relocation flags abi gc policy mode adapter@(A.AdapterCap cap)) = do
  target <- targetOf env
  let triple = T.targetTriple target
      features = canonical cpu
      pair = case T.targetFormat target of
        T.FormatELF -> ("elf", "ELF")
        T.FormatCOFF -> ("coff", "COFF")
        T.FormatMachO -> ("mach-o", "MachO")
      call = case mode of
        W.ModeM1 -> P.M1
        W.ModeM2 -> P.M2
        W.ModeM3 -> P.M3
      nonempty s = stringLength s > 0
  ensure (policy == "hybrid") "admission requires hybrid helpers"
  ensure (format == fst pair && abi == "v10" && cap == P.adapterCap triple) "admission ABI"
  ensure (backend == T.targetCodegen target && layout == T.targetLayout target && endian == "le" && gc == "MSM1") "admission target"
  ensure (Manifest.validDigest image && all nonempty [schema, checker, relocation] && all nonempty features && all nonempty flags) "admission producer"
  Right
    ( W.Env schema image checker backend triple format layout endian features relocation flags abi gc policy mode adapter,
      K.Environment schema image checker backend triple (snd pair) layout endian features relocation flags gc P.SharedHelpers call
    )

-- The NCG result records a sorted set, so it cannot prove the order or
-- multiplicity of calls. Admit only a straight-line main and entry here.
initTrace :: [LowFunction] -> Either String [String]
initTrace functions =
  let visit start acc inst = case inst of
        LCall results (LSymbol n) args ->
          if OS.starts "mlf_u_" n || n == "mlf_entry"
            then do
              ensure (start == (n == "mlf_entry") && null args && V.sameTypes (map snd results) [LGc]) "admission init call"
              Right (n : acc)
            else do
              ensure (n /= "main") "recursive glue call"
              Right acc
        LCall _ _ _ -> Left "indirect glue call"
        _ -> Right acc
      scan args results fn = case fn of
        LowFunction name True params actual [LowBlock _ [] code (LRet [_])] -> do
          ensure (V.sameTypes args (map snd params) && V.sameTypes results actual) "admission glue signature"
          calls <- foldEither (visit (name == "main")) [] code
          Right (reverse calls)
        _ -> Left "expected straight-line glue"
      check mainFn entry = do
        mainCalls <- scan [LI32, LPtr] [LI32] mainFn
        ensure (eqList eqString mainCalls ["mlf_entry"]) "admission main call"
        trace <- scan [] [LGc] entry
        ensure (not (null trace) && length trace == S.size (S.fromList compareString trace)) "admission init trace"
        Right trace
   in case functions of
        [f@(LowFunction n _ _ _ _), g@(LowFunction m _ _ _ _)] ->
          if n == "main" && m == "mlf_entry"
            then check f g
            else if m == "main" && n == "mlf_entry" then check g f else Left "admission glue names"
        _ -> Left "admission glue functions"

glueSpec :: Input -> Either String W.GlueSpec
glueSpec input = case input of
  GlueInput scopes blocks owner unit body functions -> do
    inventory <- O.assemble scopes blocks
    trace <- initTrace functions
    Right (W.GlueSpec inventory owner unit body trace)
  _ -> Left "expected glue input"

role :: Input -> String
role input = case input of
  UnitInput _ _ -> "unit"
  SharedInput _ -> "shared"
  GlueInput _ _ _ _ _ _ -> "glue"

text :: String -> A.KeyField
text = A.TextField

digest :: [A.KeyField] -> IO String
digest fields = A.fieldsDigest (A.Fields fields) >>= need

-- The two mlf.wp/v1 encodings have incompatible fields. Carry the full
-- typed identity in one domain-separated field instead of flattening ports.
keys :: W.Env -> Input -> IO (Either String (String, K.Key))
keys environment input =
  A.attempt
    ( do
        (env, storage) <- need (normalize environment)
        let work value = do
              key <- value >>= need
              identity <- digest [text "mlf.s7.identity/v1", text (role input), text key]
              slot <- K.workProductKey storage identity [] >>= need
              ioReturn (key, slot)
        case input of
          UnitInput unit chunks -> work (W.computeWorkProductKey env unit chunks)
          GlueInput _ _ _ _ _ _ -> do
            spec <- need (glueSpec input)
            work (W.glueKey env spec)
          SharedInput roots -> do
            key <- W.sharedHelperKey env roots >>= need
            slot <- K.helperKey storage [roots] >>= need
            ioReturn (key, slot)
    )

-- Compare every emitted field with the inspector's independently pinned
-- record. External data, provider edges and qualified tags are not in NCG.
fresh :: Input -> W.Evidence -> W.WorkProductManifest -> N.CguEmitResult -> IO (Either String Candidate)
fresh input evidence manifest@(W.WorkProductManifest key cert object env (W.LinkFacts _ _ _ _ external edges tags _ _ _)) (N.CguEmitResult bytes defs refs calls addresses count size entry) =
  A.attempt
    ( do
        let actual = W.LinkFacts defs refs calls addresses external edges tags count size entry
        expected <- W.encodeManifest manifest >>= need
        observed <- W.encodeManifest (W.WorkProductManifest key cert object env actual) >>= need
        same <- byteArrayEqual expected observed
        K.requireIO same "admission emission mismatch"
        ioReturn (Candidate input evidence manifest bytes Nothing)
    )

-- A caller with no trusted publication record must emit. For a claimed
-- hit, a missing or changed byte is an error. The prior receipt remains
-- provisional until project compares the rebuilt manifest byte for byte.
reload :: String -> [String] -> Input -> W.Evidence -> W.WorkProductManifest -> K.Receipt -> IO (Either String Candidate)
reload root protected input evidence manifest prior =
  A.attempt
    ( do
        found <- K.lookupObject root protected prior >>= need
        case found of
          Nothing -> need (Left "admission cache mismatch")
          Just bytes -> ioReturn (Candidate input evidence manifest bytes (Just prior))
    )

-- Ports name the checked caller's route, from the immediate provider
-- through each forwarding scope to the defining owner. Build the edge
-- index once for the entire plan. A grant for another symbol cannot help.
checkGrants :: O.Inventory -> [O.Scope] -> [Candidate] -> Either String ()
checkGrants inventory scopes units =
  let cmp = comparePair O.compareOwner (comparePair O.compareOwner O.compareSymbol)
      symbol port = case port of
        O.Alias _ key -> O.Exposed key
        O.Grant support -> O.Restricted support
      edges (O.Scope caller links _) = map (\(provider, port) -> (caller, (provider, symbol port))) links
      index = S.fromList cmp (concatMap edges scopes)
      same a b = O.compareOwner a b == 0
      pathFor caller sym path =
        let owner = O.origin sym
            follow from seen route = case route of
              [] -> ensure (same from owner) "admission grant origin"
              to : rest -> do
                ensure (S.notMember O.compareOwner to seen && S.member cmp (from, (to, sym)) index) "admission grant path"
                let next = S.insert O.compareOwner to seen
                seq next (follow to next rest)
         in if same caller owner
              then ensure (eqList same path [owner]) "admission local grant"
              else follow caller (S.fromList O.compareOwner [caller]) path
      port () (W.PortFact entity _ _ _ _ visibility path _ _ _) = do
        let caller = A.callerOf entity
            sym = A.original entity
            access = case sym of
              O.Exposed _ -> "exposed"
              O.Restricted _ -> "grant"
        ensure (visibility == access) "admission visibility"
        contract <- O.resolveValue inventory caller (O.Link sym)
        case contract of
          O.Nominal -> Left "admission nominal port"
          O.Scheme ty protected -> ensure (protected == A.protectedOf entity && A.canonicalArity ty == A.arityOf entity) "admission port authority"
        pathFor caller sym path
      chunk () (W.LocalChunk owner _ _ _ inputs outputs) = do
        -- Even a chunk with no ports must belong to this inventory.
        _ <- O.project inventory owner
        _ <- foldEither (\_ row -> port () (snd row)) () inputs
        foldEither (\_ (_, p, _) -> port () p) () outputs
      check () (Candidate input _ _ _ _) = case input of
        UnitInput _ chunks -> foldEither chunk () chunks
        _ -> Left "expected unit input"
   in foldEither check () units

objectDigest :: Candidate -> String
objectDigest (Candidate _ _ (W.WorkProductManifest _ _ object _ _) _ _) = object

-- Avoid non-tail mapM on large unit and constructor lists.
collect :: forall a b. (a -> IO b) -> [a] -> IO [b]
collect f xs =
  let step acc x = do
        y <- f x
        let next = y : acc
        seq next (ioReturn next)
   in foldM step [] xs >>= \items -> ioReturn (reverse items)

admitSet :: W.Env -> [Candidate] -> Maybe Candidate -> Candidate -> IO (Either String Verified)
admitSet environment units shared glue@(Candidate glueInput evidence manifest bytes _) =
  A.attempt
    ( do
        (env, _) <- need (normalize environment)
        target <- need (targetOf env)
        spec@(W.GlueSpec inventory _ _ _ _) <- need (glueSpec glueInput)
        case glueInput of
          GlueInput scopes _ _ _ _ _ -> need (checkGrants inventory scopes units)
          _ -> need (Left "expected glue input")
        let admit (Candidate input trusted record blob _) = case input of
              UnitInput unit chunks -> W.admitWorkProduct env unit chunks trusted (Just blob) record >>= need
              _ -> need (Left "expected unit input")
            inspect () (Candidate _ _ _ blob _) = do
              size <- lengthByteArray blob
              Native.checkProviderObject (Just target) blob size >>= need
        admitted <- collect admit units
        entry <- W.admitGlue env spec evidence (Just bytes) manifest >>= need
        helpers <- case shared of
          Nothing -> ioReturn Nothing
          Just (Candidate input trusted record blob _) -> case input of
            SharedInput roots -> do
              accepted <- W.admitSharedHelpers env roots trusted (Just blob) record >>= need
              ioReturn (Just accepted)
            _ -> need (Left "expected helper input")
        let files = append units (append (maybeToList shared) [glue])
        _ <- need (W.verifyWithGlue entry helpers (map objectDigest files) admitted)
        _ <- foldM inspect () files
        ioReturn (Verified env files)
    )

-- WorkProduct has checked the complete contract (including M3 absence,
-- parameter order and the ABI cap). Project exactly the selected names.
bindings :: W.PortFact -> [B.PortBinding]
bindings (W.PortFact entity targets _ _ _ _ _ _ _ contract) =
  let origin = A.getter entity
      port n k = B.PortBinding n origin (W.gcSignature k)
      arity = case contract of
        W.CallGetterOnly -> 0
        W.CallCanonical k -> k
        W.CallDirectWorker _ k _ -> k
      getter = port origin 0
      direct = port (A.canonical entity) arity
      worker = port (A.worker entity) arity
   in case targets of
        W.Getter -> [getter]
        W.Canonical -> [direct]
        W.DirectWorker -> [worker]
        W.GetterCanonical -> [getter, direct]
        W.GetterWorker -> [getter, worker]

-- The admitted link closure already checked that all uses of a symbol
-- agree with the single provider. Coalesce repeated external uses only.
unitPorts :: A.CguId -> [W.LocalChunk] -> ([B.PortBinding], [B.PortBinding])
unitPorts unit chunks =
  let owners = S.fromList O.compareOwner (A.members unit)
      external (_, p@(W.PortFact entity _ _ _ _ _ _ _ _ _)) =
        if S.member O.compareOwner (O.origin (A.original entity)) owners then [] else bindings p
      inputs (W.LocalChunk _ _ _ _ rows _) = concatMap external rows
      outputs (W.LocalChunk _ _ _ _ _ rows) = concatMap (\(_, p, _) -> bindings p) rows
      named p@(B.PortBinding n _ _) = (n, p)
      required = M.elems (M.fromList compareString (map named (concatMap inputs chunks)))
      init = B.PortBinding (A.initSymbol unit) (A.idHex unit) (W.gcSignature 0)
   in (init : concatMap outputs chunks, required)

bridgePorts :: Input -> IO (B.Role, ([B.PortBinding], [B.PortBinding]), [String])
bridgePorts input = case input of
  UnitInput unit chunks -> ioReturn (B.Unit (A.initSymbol unit), unitPorts unit chunks, [])
  SharedInput _ -> ioReturn (B.Shared, ([], []), [])
  GlueInput _ _ _ _ _ _ -> do
    W.GlueSpec table owner _ _ trace <- need (glueSpec input)
    origin <- A.rootSymbol table owner >>= need
    let mainPort = B.PortBinding "main" origin (R.Signature [LI32, LPtr] [LI32])
        entry = B.PortBinding "mlf_entry" origin (W.gcSignature 0)
        init n = B.PortBinding n (stringSlice n 6 64) (W.gcSignature 0)
    ioReturn (B.Glue "mlf_entry", ([mainPort, entry], map init trace), trace)

project :: Verified -> IO (Either String [(K.Receipt, ByteArray)])
project (Verified env files) =
  A.attempt
    ( do
        target <- need (targetOf env)
        let tag (family, ctor, n) = do
              owner <- digest [text "mlf.s7.ctor/v1", text family, text ctor]
              ioReturn (showInt n, owner)
            names values = A.Fields (map text values)
            convert (Candidate input (W.Evidence trusted pin) (W.WorkProductManifest _ _ _ environment (W.LinkFacts defs refs calls addresses external edges tags count size entry)) bytes prior) = do
              (work, key) <- keys env input >>= need
              (kind, ports, trace) <- bridgePorts input
              rows <- collect tag tags
              let result = N.CguEmitResult bytes defs refs calls addresses count size entry
                  fallback = filter (OS.starts "mlf_g_") (map fst refs)
                  deps = case input of
                    UnitInput _ _ -> edges
                    _ -> trace
                  evidence = B.Evidence (fst ports) (snd ports) fallback deps external rows
              (_, emission) <- need (B.adapt target key kind evidence result)
              seal <- digest [text "mlf.s7.receipt/v1", text (role input), text work, text environment, text trusted, text pin, text (K.keyDigest key), names deps, names fallback]
              receipt <- K.describe key seal emission bytes
              current <- K.manifest receipt
              case prior of
                Nothing -> ioReturn ()
                Just expected -> do
                  previous <- K.manifest expected
                  same <- byteArrayEqual previous current
                  K.requireIO same "admission receipt mismatch"
              ioReturn (receipt, bytes)
        collect convert files
    )
