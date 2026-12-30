-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

-- This test has a single, in-process trust domain. Only fresh emissions
-- inspected here can establish a publication record. No certificate, pin,
-- or initializer order is ever read from the cache directory.
module Main where

import qualified Bootstrap.ArtifactGroups as G
import qualified Bootstrap.ArtifactOwners as O
import qualified Bootstrap.CguPlan as A
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as F
import qualified Bootstrap.NCG as N
import Bootstrap.NCG.Object
import Bootstrap.NCG.Target
import qualified Bootstrap.Native.Entry as Entry
import qualified Bootstrap.Native.Helpers as H
import Bootstrap.Native.LowIR
import qualified Bootstrap.Native.Lower as Lower
import qualified Bootstrap.Native.Primitive as Prim
import Bootstrap.Native.Runtime
import Bootstrap.Std
import Bootstrap.Types
import qualified Bootstrap.WorkProduct as W
import MLF.Primitive
import qualified Package.CguAdmission as D
import qualified Package.CguBridge as B
import qualified Package.CguCache as K
import qualified Package.CguLink as Link
import qualified Package.OS as OS

right :: forall a. Either String a -> IO a
right = either OS.fatal ioReturn

reject :: forall a. String -> String -> Either String a -> IO ()
reject label expected result = case result of
  Left why -> do
    OS.require (why == expected) (label ++ " wrong error: " ++ why)
    putStrLn ("reject|" ++ label ++ "|" ++ why)
  Right _ -> OS.fatal ("unexpected acceptance: " ++ label)

target = TargetDarwinArm64

stamp = concatStringList (replicate 64 "1")

environment image t mode policy cap =
  let format = case targetFormat t of
        FormatELF -> "elf"
        FormatCOFF -> "coff"
        FormatMachO -> "mach-o"
   in W.Env "fixture" image "checked-v1" (targetCodegen t) (targetTriple t) format (targetLayout t) "le" [targetCPU t] "pic" ["-g"] "v10" "MSM1" policy mode (A.AdapterCap cap)

a = O.Owner "T" "A"

b = O.Owner "T" "B"

symbol = O.Key "T" (F.Entity "A" "value" F.Value)

integer = XCon "Int" []

-- B consumes A, and becomes the program owner only while present.
resolution ty pair =
  let exposed = O.Alias "value" symbol
      value = O.Shared (O.Exposed symbol) (O.Scheme ty False)
      entry = O.Entry integer False
      provider = O.Scope a [] [exposed]
   in if pair
        then ([provider, O.Scope b [(a, exposed)] []], [O.Block a [value], O.Block b [entry]])
        else ([provider], [O.Block a [value, entry]])

-- Closed type fragment used by the probe. A prefix stream with fixed
-- constructor arities keeps nesting off the host stack. Number binders
-- by lexical depth, checking each bound in the preceding scope.
schemeDigest ty isProtected =
  let walk todo acc = case todo of
        [] -> K.frameDigest [K.Text "test.alpha/v1", K.Flag isProtected, K.Frame (reverse acc)]
        (bound, depth, t) : rest ->
          let push tag more = walk more (K.Text tag : acc)
              child u = (bound, depth, u)
           in case t of
                XBot -> push "bottom" rest
                XCon name [] -> walk rest (K.Text name : K.Text "con" : acc)
                XArrow arg result -> push "arrow" (child arg : child result : rest)
                XVar (XTyVar i) -> case M.lookup compareInt i bound of
                  Nothing -> OS.fatal "free type variable in probe"
                  Just n -> walk rest (K.Word n : K.Text "var" : acc)
                XForall (XTyVar i) lower body ->
                  let next = M.insert compareInt i depth bound
                      level = depth + 1
                   in seq next (seq level (push "forall" (child lower : (next, level, body) : rest)))
                _ -> OS.fatal "unsupported probe type"
   in walk [(M.empty, 0, ty)] []

entityFor scopes blocks caller sym = do
  inventory <- right (O.assemble scopes blocks)
  let ref = O.Link sym
  e <- A.entitySymbol inventory caller (G.Bound ref) >>= right
  scheme <- right (O.resolveValue inventory caller ref)
  case scheme of
    O.Nominal -> OS.fatal "expected value scheme"
    O.Scheme ty flag -> do
      digest <- schemeDigest ty flag
      ioReturn (e, digest)

entity scopes blocks caller = entityFor scopes blocks caller (O.Exposed symbol)

family = W.FamilyFact "T.A.F" (W.FamilyComplete [("Mk", 17, [], [])]) False False

port (source, scheme) targets path contract =
  let access = case A.original source of
        O.Exposed _ -> "exposed"
        O.Restricted _ -> "grant"
   in W.PortFact source targets scheme "value" "none" access path [("T.A.F", "*")] [family] contract

chunk owner body params exports =
  W.LocalChunk owner [G.Single 0] body [] (mapIndexed (\i p -> (i, p)) params) (mapIndexed (\i p -> (i, p, [i])) exports)

boxed = W.gcSignature 0

-- A typed NativeStream enters the real NCG planner. There is no
-- PreparedNativeUnit variant for a partitioned source program yet.
emit entry functions statics imports =
  let describe (LowFunction n _ args results _) = (n, Signature (map snd args) results)
      cursor = foldr (\fn rest -> Right (Lower.Emit fn rest)) (Right (Lower.Complete statics [] [])) functions
      stream = Lower.NativeStream (M.fromList compareString (append (map describe functions) imports)) cursor
   in N.writeCgu (N.cguPlanFor target (N.UnitStream (Just entry) (\_ -> False) stream))

invoke i n = LCall [(i, LGc)] (LSymbol n) []

gc = LCall [] (LSymbol "mlf_gc_collect") []

simple n code result = LowFunction n True [] [LGc] [H.block 0 code (LRet [LReg result])]

producer unit getter =
  let name = A.initSymbol unit
      work = "mlf.worker.0"
      fn = LowFunction work False [(0, LGc)] [LGc] [H.block 0 [H.helperCall 1 "mlf.force" [LReg 0]] (LRet [LReg 1])]
      value = simple getter [LCall [(0, LGc)] (LSymbol work) [(LGc, LImm 35)]] 0
      start = simple name [invoke 0 getter, gc] 0
      desc = Static "mlf.desc.0" Local ReadOnly 8 [Pointer "mlf.curry.step0.2" 0, Pointer work 0, Pointer "mlf_static_empty_env" 0]
   in emit name [start, value, fn] [desc] []

-- Only the consumer's body changes on edit.
consumer unit getter delta = do
  plus <- right (Prim.primitiveCall 1 PAddInt [LReg 0, LImm (2 * delta + 1)])
  let name = A.initSymbol unit
  emit name [simple name [invoke 0 getter, plus, gc] 1] [] [(getter, boxed)]

glueCode trace extend = do
  let n = length trace
      init = mapIndexed invoke trace
      -- Preserve the numeric result while adding a genuine helper call.
      extra =
        [ LCall [(n, LI64)] (LSymbol "mlf.unbox.int64") [(LGc, LReg (n - 1))],
          runtimeCall (n + 1) "mlf_box_int64" [LReg n]
        ]
      out = if extend then n + 2 else n
  output <- right (Prim.primitiveCall out PPrintInt [LReg (out - 1)])
  mainFn <- right (Entry.mainFunction True)
  let ops = append init (if extend then append extra [output] else [output])
  ioReturn [simple "mlf_entry" ops out, mainFn]

data Context = Context String String W.Env Link.Driver Link.Runtime

data Record = Record W.Evidence W.WorkProductManifest K.Receipt

data Loaded = Loaded D.Input W.Evidence W.WorkProductManifest D.Candidate Bool

candidate (Loaded _ _ _ c _) = c

roots (Loaded _ _ (W.WorkProductManifest _ _ _ _ (W.LinkFacts _ _ names _ _ _ _ _ _ _)) _ _) = names

protected (Context _ _ _ (Link.Driver cc _ _ _) runtime) = case runtime of
  Link.RuntimeObject path _ _ -> [cc, path]
  _ -> []

-- Observe the data symbols independently for this fixture only.
globals dir nm bytes = do
  let path = dir ++ "/inspect.o"
      output = dir ++ "/undefined"
  K.writeChecked path bytes
  status <- OS.exec dir [nm, "-u", "-j", path] "" output "" 60
  OS.require (status == 0) "object inspection failed"
  symbols <- readFile output
  ioReturn (filter (\n -> elem eqString ("_" ++ n) (OS.words symbols)) runtimeGlobals)

seal cert record = do
  pin <- W.encodeManifest record >>= right >>= byteArrayDigest
  ioReturn (W.Evidence cert pin)

-- Each physical slot has only one current publication. In particular
-- different 7A modes share a 7C helper location. A different work key
-- needs a fresh emission. Corruption of the current work is an error.
compareSlot :: (String, String) -> (String, String) -> Int
compareSlot = comparePair compareString compareString

priorAt prior root work key = case M.lookup compareSlot (root, K.keyDigest key) prior of
  Just (saved, record) -> if work == saved then Just record else Nothing
  Nothing -> Nothing

obtain ctx prior input edges tags produce = tryObtain ctx prior input edges tags produce >>= right

tryObtain ctx@(Context dir nm env _ _) prior input edges tags produce =
  A.attempt
    ( do
        (work, key) <- D.keys env input >>= A.need
        let root = dir ++ "/cache"
        case priorAt prior root work key of
          Just (Record trusted manifest receipt) -> do
            hit <- D.reload root (protected ctx) input trusted manifest receipt >>= A.need
            ioReturn (Loaded input trusted manifest hit True)
          Nothing -> do
            result@(N.CguEmitResult bytes defs refs calls addresses count size entry) <- produce >>= A.need
            external <- globals dir nm bytes
            object <- byteArrayDigest bytes
            environmentId <- W.envDigest env >>= A.need
            proof <- K.frameDigest [K.Text "test.checked/v1", K.Text work, K.Text environmentId]
            OS.require (work /= K.keyDigest key) "interchangeable keys"
            let facts = W.LinkFacts defs refs calls addresses external edges tags count size entry
                manifest = W.WorkProductManifest work proof object environmentId facts
            trusted <- seal proof manifest
            fresh <- D.fresh input trusted manifest result >>= A.need
            ioReturn (Loaded input trusted manifest fresh False)
    )

publish ctx@(Context dir _ _ _ _) label (Loaded _ evidence manifest@(W.WorkProductManifest work _ _ _ _) _ hit) (receipt@(K.Receipt key _ sha _ (K.Emission defs refs calls addresses n size entry fallback edges external tags)), bytes) = do
  let root = dir ++ "/cache"
      path = K.objectPath root key
      public (K.Definition kind (K.Symbol name _ _ _)) = case kind of
        K.PublicCode -> Just name
        K.LocalCode -> Nothing
      nameOf (K.Symbol name _ _ _) = name
      names = intercalate ","
  if hit then ioReturn () else K.publishObject root (protected ctx) receipt bytes >>= right
  restored <- K.lookupObject root (protected ctx) receipt >>= right
  OS.require (isJust restored) "publication mismatch"
  committed <- K.readBytes (OS.join (OS.parent path) "manifest") >>= byteArrayDigest
  putStrLn (intercalate "|" ["object", label, if hit then "hit" else "new", path, sha, showInt n, showInt size, names calls, names addresses, names (mapMaybe public defs), names (map nameOf refs), names external, names (maybeToList entry), names fallback, names edges, names (map (\(tag, owner) -> tag ++ "=" ++ owner) tags), work, committed])
  ioReturn ((root, K.keyDigest key), (work, Record evidence manifest receipt))

remember prior records = foldlStrict (\all (slot, current) -> M.insert compareSlot slot current all) prior records

-- Re-enter the coordinator with the same work, after a real mode
-- round trip. Restore the damaged file before the remaining cases.
checkCurrent ctx@(Context dir _ env _ _) prior (Loaded input _ _ _ _) = do
  (_, key) <- D.keys env input >>= right
  let obj = K.objectPath (dir ++ "/cache") key
  bytes <- K.readBytes obj
  byteArrayFromString "damaged" >>= K.writeChecked obj
  result <- tryObtain ctx prior input [] [] (OS.fatal "same work fell back to emission")
  K.writeChecked obj bytes
  reject "same-work-corrupt" "admission cache mismatch" result

-- Deliberately change one signed fact at a time in a fresh checker
-- record. This is separate from the cache corruption tests below.
variant env input bytes (Loaded _ _ (W.WorkProductManifest _ cert object identity facts) _ _) change = do
  (key, _) <- D.keys env input >>= right
  let changed@(W.LinkFacts ds rs cs ads _ _ _ n size entry) = change facts
      record = W.WorkProductManifest key cert object identity changed
  pin <- seal cert record
  D.fresh input pin record (N.CguEmitResult bytes ds rs cs ads n size entry) >>= right

checkCache ctx@(Context dir _ env _ _) provider@(Loaded input trusted@(W.Evidence cert pin) record@(W.WorkProductManifest _ _ _ _ (W.LinkFacts ds rs calls addresses _ _ _ count size _)) _ _) shared glue (receipt@(K.Receipt key _ sha n facts), bytes) = do
  let root = dir ++ "/cache"
      obj = K.objectPath root key
      path = OS.join (OS.parent obj) "manifest"
      readWith prior proof = D.reload root (protected ctx) input proof record prior
      verified c = D.admitSet env [c] (Just (candidate shared)) (candidate glue)
      check label expected proof = do
        c <- readWith receipt proof >>= right
        verified c >>= reject label expected
  check "certificate" "WP input certificate" (W.Evidence stamp pin)
  check "pin" "WP manifest pin" (W.Evidence cert stamp)
  D.fresh input trusted record (N.CguEmitResult bytes ds rs calls addresses count size Nothing) >>= reject "raw-entry" "admission emission mismatch"
  wp <- W.encodeManifest record >>= right
  committed <- K.manifest receipt
  K.writeChecked path wp
  readWith receipt trusted >>= reject "manifest" "admission cache mismatch"
  K.writeChecked path committed
  K.writeChecked obj wp
  readWith receipt trusted >>= reject "object" "admission cache mismatch"
  K.writeChecked obj bytes
  -- Even a consistent 7C pair that passes lookup cannot replace the
  -- receipt independently regenerated after 7A admission.
  let stale = K.Receipt key stamp sha n facts
  K.manifest stale >>= K.writeChecked path
  pending <- readWith stale trusted >>= right
  checked <- verified pending >>= right
  D.project checked >>= reject "cross-layer" "admission receipt mismatch"
  K.writeChecked path committed
  _ <- readWith receipt trusted >>= right
  -- Deliberately drop the process-local publication record. A populated
  -- disk slot must not suppress emission.
  Loaded _ _ _ _ hit <-
    obtain
      ctx
      M.empty
      input
      []
      tagsA
      ( case input of
          D.UnitInput u [W.LocalChunk _ _ _ _ _ [(_, W.PortFact e _ _ _ _ _ _ _ _ _, _)]] -> producer u (A.getter e)
          _ -> OS.fatal "missing export"
      )
  OS.require (not hit) "untrusted warm hit"
  let absent (W.LinkFacts d r c h e i t k s _) = W.LinkFacts d r c h e i t k s Nothing
  bad <- variant env input bytes provider absent
  verified bad >>= reject "unit-entry" "WP init symbol"

tagsA = [("T.A.F", "Mk", 17)]

checkPair env units shared glue files = case (units, glue) of
  ( [provider, consumerRow@(Loaded consumerInput@(D.UnitInput u [W.LocalChunk owner _ body _ [(_, (W.PortFact ent selected scheme role info access path kinds families contract))] _]) _ _ _ _)],
    Loaded (D.GlueInput scopes blocks root top hash functions) _ _ _ _
    ) -> do
      let run c g = D.admitSet env [candidate provider, c] (Just (candidate shared)) g
          test label why alt transform = do
            changed <- variant env alt (snd (index files 1)) consumerRow transform
            run changed (candidate glue) >>= reject label why
          alter label why change = test label why consumerInput change
          tagCheck label why rows = alter label why (\(W.LinkFacts d r c h e i _ k s x) -> W.LinkFacts d r c h e i rows k s x)
          imported label why value = test label why (D.UnitInput u [chunk owner body [value] []]) (\x -> x)
          request visibility route nominal layout = W.PortFact ent selected scheme role info visibility route nominal layout contract
          conflict = "WP constructor tag collision"
          glueTest label why code change = do
            changed <- variant env (D.GlueInput scopes blocks root top hash code) (snd (last files)) glue change
            run (candidate consumerRow) changed >>= reject label why
      alter "dependency" "WP init closure" (\(W.LinkFacts d r c h e _ t k s x) -> W.LinkFacts d r c h e [] t k s x)
      alter "unit-calls-init" "WP symbol coverage" (\(W.LinkFacts d r c h e i t k s x) -> W.LinkFacts d (("mlf_u_" ++ head i ++ "_init", boxed) : r) c h e i t k s x)
      alter "getter-signature" "WP symbol signature" (\(W.LinkFacts d r c h e i t k s x) -> W.LinkFacts d (map (\(n, sig) -> (n, if n == A.getter ent then Signature [] [LI64] else sig)) r) c h e i t k s x)
      tagCheck "tag-u47" "WP tag identity" [("T.A.F", "Mk", 140737488355328)]
      tagCheck "tag-name" conflict [("Other", "X", 23), ("Other", "X", 24)]
      tagCheck "tag-owner" conflict [("Other", "Mk", 17)]
      tagCheck "family" "WP tag outside family" [("T.A.F", "Other", 18)]
      case resolution (XCon "Bool" []) True of
        (otherScopes, otherBlocks) -> do
          changed <- entity otherScopes otherBlocks b
          OS.require (A.arityOf ent == A.arityOf (fst changed)) "expected equal arity"
          imported "same-arity-type" "WP port signature" (port changed selected path contract)
      imported "grant-path" "admission grant path" (request access [b, a] kinds families)
      imported "grant-origin" "admission grant origin" (request access [] kinds families)
      imported "visibility" "admission visibility" (request "grant" path kinds families)
      imported "kind" "WP kind contract" (request access path [("T.A.F", "* -> *")] families)
      imported "layout" "WP family contract" (request access path kinds [W.FamilyFact "T.A.F" (W.FamilyComplete [("Mk", 17, [False], ["LGc"])]) False False])
      trace <- right (D.initTrace functions)
      reverseCode <- glueCode (reverse trace) False
      glueTest "reordered-init" "WP glue init order" reverseCode (\x -> x)
      short <- glueCode [last trace] False
      glueTest "missing-init" "WP symbol coverage" short (\x -> x)
      glueTest "init-signature" "WP symbol signature" functions (\(W.LinkFacts d r c h e i t k s x) -> W.LinkFacts d (map (\(n, sig) -> (n, if n == head trace then Signature [] [LI64] else sig)) r) c h e i t k s x)
      fake <- glueCode ["mlf_u_bad_init", last trace] False
      D.keys env (D.GlueInput scopes blocks root top hash fake) >>= reject "fake-init" "WP glue trace"
      duplicate <- glueCode (head trace : trace) False
      reject "repeat-init" "admission init trace" (D.initTrace duplicate)
      let entry code end = D.initTrace [LowFunction "mlf_entry" True [] [LGc] [H.block 0 code end], last functions]
      reject "branch" "expected straight-line glue" (entry [] (LBranch (LImm 1) (LowEdge 1 []) (LowEdge 2 [])))
      reject "indirect" "indirect glue call" (entry [LCall [(0, LGc)] (LReg 1) []] (LRet [LReg 0]))
      reject "init-call" "admission init call" (entry [LCall [(0, LI64)] (LSymbol (head trace)) []] (LRet [LReg 0]))
      D.admitSet env [] Nothing (candidate glue) >>= reject "no-units" "empty WP closure"
      D.admitSet env (map candidate units) Nothing (candidate glue) >>= reject "no-helpers" "WP missing shared helpers"
      D.admitSet env (map candidate (reverse units)) (Just (candidate shared)) (candidate glue) >>= reject "unit-order" "WP init order"
  _ -> OS.fatal "expected pair"

-- Exercise the same checked key path for every ABI. The separate
-- Darwin projection cases below inspect actual LowIR signatures too.
policyTests image = do
  u <- A.cguId [a] >>= right
  let env t mode cap = environment image t mode "hybrid" cap
      getEntity k = case resolution (foldr XArrow integer (replicate k integer)) False of
        (scopes, blocks) -> entity scopes blocks a
      productFor e selected contract = D.UnitInput u [chunk a stamp [] [port e selected [a] contract]]
      accept cfg input = do
        (work, key) <- D.keys cfg input >>= right
        OS.require (work /= K.keyDigest key) "identity collision"
        ioReturn work
      failCall label cfg input = D.keys cfg input >>= reject label "WP call contract"
      canonical e k = productFor e W.Canonical (W.CallCanonical k)
      getter e = productFor e W.Getter W.CallGetterOnly
      abi (t, cap) = do
        let cfg = env t W.ModeM2 cap
            test k = do
              e <- getEntity k
              _ <- accept cfg (canonical e k)
              ioReturn ()
        mapM_ test (range 1 cap)
        e <- getEntity (cap + 1)
        _ <- accept cfg (getter e)
        failCall ("over-" ++ targetName t) cfg (canonical e (cap + 1))
        failCall ("truncate-" ++ targetName t) cfg (canonical e cap)
        failCall ("fallback-" ++ targetName t) cfg (productFor e W.Getter (W.CallCanonical (cap + 1)))
        putStrLn (intercalate "|" ["cap", targetName t, showInt cap])
  mapM_ abi [(target, 4), (TargetLinuxArm64, 4), (TargetLinuxX86_64, 4), (TargetWindowsX86_64, 3)]
  f <- getEntity 4
  let m1 = env target W.ModeM1 4
      m2 = env target W.ModeM2 4
      m3 = env target W.ModeM3 4
      worker k order = productFor f W.GetterWorker (W.CallDirectWorker True k order)
      helper = D.SharedInput ["mlf.force.deferred"]
  reject "local" "admission requires hybrid helpers" (D.normalize (environment image target W.ModeM2 "local" 4))
  reject "wrong-cap" "admission ABI" (D.normalize (env TargetWindowsX86_64 W.ModeM2 4))
  reject "image" "admission producer" (D.normalize (environment "?" target W.ModeM2 "hybrid" 4))
  case m2 of
    W.Env s i c be t fmt l end cpu rel flags _ gcName h mode cap -> do
      let cfg abi name machine features switches = W.Env s i c be t name machine end features rel switches abi gcName h mode cap
      reject "runtime" "admission ABI" (D.normalize (cfg "v9" fmt l cpu flags))
      reject "format" "admission ABI" (D.normalize (cfg "v10" "MachO" l cpu flags))
      reject "layout-field" "admission target" (D.normalize (cfg "v10" fmt "elf" cpu flags))
      first <- accept (cfg "v10" fmt l ["x", "z"] ["-g", "-d"]) (getter f)
      same <- accept (cfg "v10" fmt l ["z", "x", "x"] ["-g", "-d"]) (getter f)
      diff <- accept (cfg "v10" fmt l ["x", "z"] ["-d", "-g"]) (getter f)
      OS.require (first == same && first /= diff) "environment order"
  let poly i = let v = XVar (XTyVar i) in XForall (XTyVar i) XBot (XArrow v v)
      polyKey i = case resolution (poly i) False of
        (scopes, blocks) -> do
          identity <- entity scopes blocks a
          key <- accept m2 (canonical identity 1)
          ioReturn (key, snd identity)
  alpha <- polyKey 13
  renamed <- polyKey 47
  OS.require (eqPair eqString eqString alpha renamed) "alpha-renamed scheme"
  putStrLn ("check|alpha-equivalent|" ++ snd alpha)
  first <- accept m1 (getter f)
  second <- accept m2 (getter f)
  OS.require (first /= second) "mode collision"
  failCall "m1-direct" m1 (canonical f 4)
  failCall "m2-worker" m2 (worker 2 [0])
  failCall "zero" m2 (canonical f 0)
  failCall "m3-canonical" m3 (canonical f 4)
  failCall "worker-repeat" m3 (worker 2 [0, 0])
  failCall "worker-range" m3 (worker 2 [2])
  failCall "worker-absent" m3 (productFor f W.DirectWorker (W.CallDirectWorker False 0 []))
  one <- accept m3 (worker 2 [1, 0])
  two <- accept m3 (worker 2 [0, 1])
  three <- accept m3 (worker 3 [1, 0])
  OS.require (one /= two && one /= three) "worker contract collapsed"
  (w1, k1) <- D.keys m1 helper >>= right
  (w2, k2) <- D.keys m2 helper >>= right
  OS.require (w1 /= w2 && K.keyDigest k1 == K.keyDigest k2 && w1 /= K.keyDigest k1) "helper domains"

-- Isolate admission of a long straight-line object. Only the two
-- endpoints have actual unit products in this probe. The full closure
-- must therefore fail after the glue itself has been authenticated.
longTrace ctx@(Context dir _ env _ _) scopes blocks u v endpoints = do
  let name i = "mlf_u_" ++ concatStringList (replicate 59 "0") ++ showInt i ++ "_init"
      trace = A.initSymbol u : append (map name (range 10000 29997)) [A.initSymbol v]
      declarations = map (\n -> (n, boxed)) trace
  code <- glueCode trace False
  calls <- right (D.initTrace code)
  OS.require (length calls == 20000 && eqList eqString calls trace) "long init trace"
  hash <- K.frameDigest [K.Text "entry", K.texts trace, K.Flag False]
  let input = D.GlueInput scopes blocks b v hash code
  result@(N.CguEmitResult bytes _ _ _ _ _ _ _) <- emit "mlf_entry" code [] declarations >>= right
  row@(Loaded _ proof manifest _ _) <- obtain ctx M.empty input [] [] (ioReturn (Right result))
  inventory <- right (O.assemble scopes blocks)
  _ <- W.admitGlue env (W.GlueSpec inventory b v hash calls) proof (Just bytes) manifest >>= right
  D.admitSet env endpoints Nothing (candidate row) >>= reject "long-closure" "WP glue init order"
  K.writeChecked (dir ++ "/long.o") bytes
  putStrLn (intercalate "|" ["check", "long-trace", showInt (length calls), hash])

-- Exercise a real three-hop grant B -> Y -> X -> A. The alternative
-- X -> Spare -> A keeps resolution valid even if the last direct edge
-- is absent or grants only a different dictionary.
z = O.Owner "T" "Z"

spare = O.Owner "T" "Spare"

forwardX = O.Owner "T" "X"

forwardY = O.Owner "T" "Y"

dictionary = O.Dictionary a "T.K Int"

otherDictionary = O.Dictionary a "T.K Bool"

grantScopes lastHop =
  let key = O.Grant dictionary
   in [ O.Scope a [] [key, O.Grant otherDictionary],
        O.Scope spare [(a, key)] [key],
        O.Scope forwardX ((spare, key) : lastHop) [key],
        O.Scope forwardY [(forwardX, key)] [key],
        O.Scope b [(forwardY, key)] []
      ]

directInventory worker ty =
  if worker
    then
      let binding d = O.Shared (O.Restricted d) (O.Scheme ty False)
          scopes = grantScopes [(a, O.Grant dictionary)]
          blocks = [O.Block a [binding dictionary, binding otherDictionary], O.Block spare [], O.Block forwardX [], O.Block forwardY [], O.Block b [O.Entry integer False]]
       in (scopes, blocks, O.Restricted dictionary, [forwardY, forwardX, a])
    else case resolution ty True of
      (scopes, blocks) -> (scopes, blocks, O.Exposed symbol, [a])

-- Ordered boxed inputs. A swap changes the observable result of
-- each step: accumulate 2 * previous - next, in actual ABI order.
directBody name worker = do
  let width = if worker then 2 else 4
      arguments = map (\i -> (i, LGc)) (range 0 (width - 1))
      step i = do
        let prev = if i == 1 then 0 else width + 2 * i - 3
            dest = width + 2 * i - 2
        twice <- right (Prim.primitiveCall dest PAddInt [LReg prev, LReg prev])
        diff <- right (Prim.primitiveCall (dest + 1) PSubInt [LReg dest, LReg i])
        ioReturn [twice, diff]
  pairs <- mapM step (range 1 (width - 1))
  let code = concatMap (\xs -> xs) pairs
  ioReturn (LowFunction name True arguments [LGc] [H.block 0 code (LRet [LReg (3 * width - 3)])])

directCase (Context dir nm _ driver runtime) image worker = do
  let k = if worker then 2 else 4
      mode = if worker then W.ModeM3 else W.ModeM2
      label = if worker then "worker" else "canonical"
      env = environment image target mode "hybrid" 4
      ctx = Context dir nm env driver runtime
      selected = if worker then W.DirectWorker else W.Canonical
      order = if worker then [1, 0] else [0, 1, 2, 3]
      contract = if worker then W.CallDirectWorker True k order else W.CallCanonical k
      args = if worker then [31, 11] else [31, 11, 5, 2]
      argument i = (LGc, LImm (2 * index args i + 1))
  u <- A.cguId [a, z] >>= right
  v <- A.cguId [b] >>= right
  let first = A.initSymbol u
      lastName = A.initSymbol v
      trace = [first, lastName]
  case directInventory worker (foldr XArrow integer (replicate k integer)) of
    (baseScopes, baseBlocks, sym, path) -> do
      let scopes = O.Scope z [] [] : baseScopes
          blocks = O.Block z [] : baseBlocks
      f <- entityFor scopes blocks a sym
      g <- entityFor scopes blocks b sym
      let name = if worker then A.worker (fst f) else A.canonical (fst f)
          start = LowFunction first True [] [LGc] [H.block 0 [gc] (LRet [LImm 1])]
          call = LCall [(0, LGc)] (LSymbol name) (map argument order)
          supply = D.UnitInput u [chunk a stamp [] [port f selected [a] contract], W.LocalChunk z [] stamp [] [] []]
          request c = D.UnitInput v [chunk b stamp [port g selected path c] []]
      direct <- directBody name worker
      x <- obtain ctx M.empty supply [] [] (emit first [start, direct] [] [])
      y <- obtain ctx M.empty (request contract) [A.idHex u] [] (emit lastName [simple lastName [call, gc] 0] [] [(name, W.gcSignature k)])
      code <- glueCode trace False
      let input ss bs = D.GlueInput ss bs b v stamp code
          spec = input scopes blocks
      emitted <- emit "mlf_entry" code [] (map (\n -> (n, boxed)) trace) >>= right
      root <- obtain ctx M.empty spec [] [] (ioReturn (Right emitted))
      let admit c = D.admitSet env [candidate x, c] Nothing (candidate root)
          -- Vary only the current inventory. Reuse the actual bytes,
          -- inspector record, pin, init trace and both keys verbatim.
          recheck alt = case root of
            Loaded _ pin record@(W.WorkProductManifest work _ _ _ _) _ _ -> do
              (current, _) <- D.keys env alt >>= right
              OS.require (current == work) "inventory changed glue key"
              same <- D.fresh alt pin record emitted >>= right
              D.admitSet env [candidate x, candidate y] Nothing same
      checked <- admit (candidate y) >>= right
      rows <- D.project checked >>= right
      case rows of
        [_, (K.Receipt _ _ _ _ (K.Emission _ refs _ _ _ _ _ fallback _ _ _), bytes), _] -> do
          let expected (K.Symbol n origin args results) = n == name && origin == A.getter (fst f) && eqList eqString args (replicate k "LGc") && eqList eqString results ["LGc"]
          OS.require (null fallback && any expected refs) "direct signature lost"
          if worker
            then do
              changed <- variant env (request (W.CallDirectWorker True k [0, 1])) bytes y (\r -> r)
              admit changed >>= reject "worker-order" "WP direct contract"
              let grant edges = recheck (input (O.Scope z [] [] : grantScopes edges) blocks)
              grant [] >>= reject "grant-last-hop" "admission grant path"
              grant [(a, O.Grant otherDictionary)] >>= reject "grant-other-symbol" "admission grant path"
              putStrLn "check|restricted-hops|3"
            else do
              let bad (W.LinkFacts d _ c h e i t n s r) = W.LinkFacts d [(name, Signature (LI64 : replicate (k - 1) LGc) [LGc])] c h e i t n s r
              changed <- variant env (request contract) bytes y bad
              admit changed >>= reject "canonical-raw" "WP symbol signature"
              recheck (input baseScopes baseBlocks) >>= reject "orphan-cold" "missing artifact scope"
              _ <- recheck (input (O.Scope spare [] [] : scopes) (O.Block spare [] : blocks)) >>= right
              putStrLn "check|empty-chunk|Z+Spare"
        _ -> OS.fatal "expected two units and glue"
      prior <- linkProducts ctx M.empty label [x, y] Nothing root rows
      when
        (not worker)
        ( do
            let hit current = obtain ctx prior current [] [] (OS.fatal "expected published slot")
            cached <- mapM hit [supply, request contract]
            stale <- hit (input baseScopes baseBlocks)
            D.admitSet env (map candidate cached) Nothing (candidate stale) >>= reject "orphan-hot" "missing artifact scope"
            longTrace ctx scopes blocks u v [candidate x, candidate y]
        )

fileFor dir r@(K.Receipt key _ _ _ _) = Link.ObjectFile (K.objectPath (dir ++ "/cache") key) r

-- Publish and link the exact projection, keeping the response order
-- (units, helpers, glue) distinct from the event order (units, glue, helpers).
linkProducts ctx@(Context dir _ env driver runtime) prior label units extra glue products = do
  let count = length units
      expected = append units (glue : maybeToList extra)
  OS.require (length products == length expected) "incomplete projection"
  let members = take count products
      root = last products
      helpers = take (length (maybeToList extra)) (drop count products)
      rows = append members (root : helpers)
      store (input, output) = publish ctx label input output
      file x = fileFor dir (fst x)
      total (n, s) (K.Receipt _ _ _ _ (K.Emission _ _ _ _ k w _ _ _ _ _), _) =
        let f = n + k
            b = s + w
         in seq f (seq b (f, b))
  records <- mapM store (zip expected rows)
  case foldlStrict total (0, 0) products of
    (functions, size) -> do
      let plan files helper n = Link.Plan (targetTriple target) files helper (file root) runtime (Link.StackMaps ["__DATA,__mlf_stackmap"] n size)
          objects = map file members
          current = listToMaybe (map file helpers)
          selected = plan objects current functions
          slot = dir ++ "/link"
      right (Link.validate selected)
      case extra of
        Nothing -> ioReturn ()
        Just shared -> do
          when (label == "cold") (checkCache ctx (head units) shared glue (head members))
          when
            (label == "add")
            ( do
                checkPair env units shared glue products
                reject "link-order" "incomplete or unordered CGU initializers" (Link.validate (plan (reverse objects) current functions))
                reject "link-no-helpers" "missing shared helpers" (Link.validate (plan objects Nothing functions))
                reject "link-stack" "CGU stack-map total or section mismatch" (Link.validate (plan objects current (functions + 1)))
            )
          when (label == "hot") (checkCurrent ctx prior shared)
          when
            (label == "extend")
            ( do
                let original = concatMap roots units
                OS.require (any (\name -> not (elem eqString name original)) (roots glue)) "missing glue root"
                old <- obtain ctx prior (D.SharedInput original) [] [] (OS.fatal "old helpers missing")
                D.admitSet env (map candidate units) (Just (candidate old)) (candidate glue) >>= reject "old-union" "WP shared imports"
                (work, key) <- D.keys env (D.SharedInput original) >>= right
                case priorAt prior (dir ++ "/cache") work key of
                  Just (Record _ _ priorShared) -> reject "link-old-union" "shared helper union mismatch" (Link.validate (plan objects (Just (fileFor dir priorShared)) functions))
                  Nothing -> OS.fatal "missing earlier helpers"
            )
      linked <- Link.link Link.GnuResponse slot driver selected >>= right
      case linked of
        Link.Retained p -> runImage dir label "retained" functions size p
        Link.Relinked p -> runImage dir label "relinked" functions size p
  let next = remember prior records
  seq next (ioReturn next)

runImage dir label status functions size program = do
  let dest = dir ++ "/" ++ label
  K.readBytes program >>= K.writeChecked (dest ++ ".image")
  K.readBytes (dir ++ "/link/objects.rsp") >>= K.writeChecked (dest ++ ".rsp")
  result <- OS.exec dir [program] "" (dest ++ ".out") (dest ++ ".err") 60
  OS.require (result == 0) ("execution failed: " ++ label)
  putStrLn (intercalate "|" ["link", label, status, showInt functions, showInt size])

exercise ctx@(Context _ _ env _ _) prior (label, delta, extend) = do
  let pair = delta > 0
      dependencies = if pair then [(b, [a]), (a, [])] else [(a, [])]
  groups <- right (A.plan dependencies)
  plan <- mapM (\group -> A.cguId group >>= right) groups
  let first = head plan
      top = last plan
      edges = [A.idHex first]
      row u = (A.idHex u, if A.idHex u == A.idHex first then [] else edges)
  ordered <- right (A.runtimeInitOrder (A.idHex top) (map row plan))
  OS.require (eqList eqString ordered (map A.idHex plan)) "runtime order"
  let trace = map A.initSymbol plan
  when pair (OS.require (length trace == 2 && compareString (head trace) (last trace) > 0) "expected reverse lexical order")
  case resolution integer pair of
    (scopes, blocks) -> do
      f <- entity scopes blocks a
      let getter = A.getter (fst f)
          value e = port e W.Getter [a] W.CallGetterOnly
          unit = D.UnitInput first [chunk a stamp [] [value f]]
      one <- obtain ctx prior unit [] tagsA (producer first getter)
      rest <-
        if pair
          then do
            e <- entity scopes blocks b
            body <- K.frameDigest [K.Text "consume", K.Word delta]
            let input = D.UnitInput top [chunk b body [value e] []]
            two <- obtain ctx prior input edges tagsA (consumer top getter delta)
            ioReturn [two]
          else ioReturn []
      code <- glueCode trace extend
      hash <- K.frameDigest [K.Text "entry", K.texts trace, K.Flag extend]
      let spec = D.GlueInput scopes blocks (if pair then b else a) top hash code
          units = one : rest
      glue <- obtain ctx prior spec [] [] (emit "mlf_entry" code [] (map (\n -> (n, boxed)) trace))
      union <- right (K.publicRoots (concatMap roots (glue : units)))
      shared <- obtain ctx prior (D.SharedInput union) [] [] (N.emitSharedHelpersObject target union)
      checked <- D.admitSet env (map candidate units) (Just (candidate shared)) (candidate glue) >>= right
      products <- D.project checked >>= right
      linkProducts ctx prior label units (Just shared) glue products

main :: IO ()
main = do
  args <- OS.allArguments
  case args of
    dir : nm : image : clang : identity : runtime : stack : libs -> do
      sha <- K.readBytes runtime >>= byteArrayDigest
      let context mode = Context dir nm (environment image target mode "hybrid" 4) (Link.Driver clang identity [stack] libs) (Link.RuntimeObject runtime sha B.runtimeSymbols)
          ctx = context W.ModeM2
      policyTests image
      directCase ctx image False
      directCase ctx image True
      initial <- foldM (exercise ctx) M.empty [("cold", 0, False), ("warm", 0, False), ("add", 6, False), ("edit", 24, False), ("drop", 0, False)]
      switched <- exercise (context W.ModeM1) initial ("m1", 0, False)
      _ <- foldM (exercise ctx) switched [("back", 0, False), ("hot", 0, False), ("extend", 0, True)]
      ioReturn ()
    _ -> OS.fatal "expected scratch, nm, producer SHA, clang, driver identity, runtime, stack flag and libs"
