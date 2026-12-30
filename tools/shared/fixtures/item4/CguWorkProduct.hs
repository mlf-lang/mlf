-- mlf:syntax shared-haskell-v1
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE NoMonomorphismRestriction #-}

module Main where

import qualified Bootstrap.ArtifactGroups as G
import qualified Bootstrap.ArtifactOwners as O
import qualified Bootstrap.CguPlan as C
import qualified Bootstrap.Module as F
import qualified Bootstrap.NCG.Object as Obj
import qualified Bootstrap.Native.LowIR as L
import qualified Bootstrap.Native.Runtime as N
import qualified Bootstrap.Std as S
import Bootstrap.Types
import qualified Bootstrap.WorkProduct as W
import MLF.Primitive

right :: forall a. Either String a -> IO a
right = S.either panic ioReturn

reject :: forall a. String -> Either String a -> IO ()
reject label answer = case answer of
  Left why -> putStrLn (label ++ " " ++ why)
  Right _ -> panic label

assert :: String -> Bool -> IO ()
assert label ok = if ok then ioReturn () else panic label

hash s = byteArrayFromString s >>= byteArrayDigest

unit owners = C.cguId owners >>= right

entity table who sym = C.entitySymbol table who (G.Bound (O.Link sym)) >>= right

wp env ident chunks = W.computeWorkProductKey env ident chunks >>= right

a = O.Owner "P" "A"

b = O.Owner "P" "B"

c = O.Owner "P" "C"

q = O.Owner "Q" "A"

key n role = O.Key "P" (F.Entity "A" n role)

foo = key "foo" F.Value

bar = key "bar" F.Value

extra = key "extra" F.Value

four = key "four" F.Value

alias = O.Alias "renamed" foo

expose k@(O.Key _ e) = O.Alias (F.spelling e) k

int = XCon "Int" []

two = XArrow int (XArrow int int)

caf = XArrow int (XArrow int two)

typed ty protected = O.Scheme ty protected

-- Use the real inventory for the forwarding chain. An orphan dictionary
-- is supplied by Q.A even though the referenced type belongs to P.A.
inventory plus = inventoryWith plus False

inventoryWith plus unusedType = withProtection plus unusedType True

withProtection plus unusedType protected = do
  let values = [foo, bar, four]
      keys = if plus then extra : values else values
      declared k = O.Shared (O.Exposed k) (typed two (if O.compareSymbol (O.Exposed k) (O.Exposed foo) == 0 then protected else True))
      exports = S.map expose keys
      members = O.Shared (O.Exposed four) (typed caf True) : S.map declared (if plus then [extra, foo, bar] else [foo, bar])
      scopes =
        [ O.Scope a [] exports,
          O.Scope b [(a, expose foo)] [alias],
          O.Scope c [(b, alias), (a, expose bar), (a, expose four)] []
        ]
      local = if unusedType then O.Private 0 "unused" (XCon "Private" []) False : members else members
  right (O.assemble scopes [O.Block a local, O.Block b [], O.Block c [O.Entry int False]])

identities :: IO ()
identities = do
  let f = key "field" (F.FieldSelector "D")
      m = key "method" (F.Method "K")
      cls = key "K" F.Class
      ctor = key "Mk" (F.Constructor "D")
      layout = O.Layout (key "D" F.Datatype)
      reserved = key "<crate-entry>" F.Value
      primitive = key "put" (F.Primitive PPutStr)
      dict = O.Dictionary q "P.K P.D"
      other = O.Key "Q" (F.Entity "A" "foo" F.Value)
      support = [O.Wrapper ctor, O.DefaultMethod m, O.Superclass cls 0, O.Superclass cls 1]
      visible = [f, m, foo, ctor, primitive, reserved]
      symbols = S.append (S.map O.Exposed visible) (S.map O.Restricted support)
      ports = S.append (S.map expose visible) (S.map O.Grant (layout : support))
      bound sym = O.Shared sym (typed two True)
      own = O.Block a (O.Private 0 "hidden" int False : O.Shared (O.Restricted layout) O.Nominal : S.map bound symbols)
      scopes = [O.Scope a [] ports, O.Scope q [] [O.Grant dict, expose other]]
      rows = [own, O.Block q [bound (O.Restricted dict), bound (O.Exposed other)]]
  table <- right (O.assemble scopes rows)
  let report owner sym = do
        e <- entity table owner sym
        putStrLn (C.getter e)
  S.mapM_ (report a) (S.append (S.map O.Exposed [foo, f, m]) (S.map O.Restricted support))
  report q (O.Exposed other)
  report q (O.Restricted dict)
  -- The same method may instead have a hidden selector. Only the exact
  -- grant authorizes it, independently of the public method and default.
  let selector = O.MethodSelector m
      grant = O.Grant selector
      hidden = O.Restricted selector
  selectors <-
    right
      ( O.assemble
          [O.Scope a [] [grant], O.Scope b [(a, grant)] []]
          [O.Block a [bound hidden], O.Block b []]
      )
  selected <- entity selectors b hidden
  putStrLn (C.getter selected)
  C.entitySymbol selectors b (G.Bound (O.Link (O.Exposed m))) >>= reject "public-method"
  let denied label ref = C.entitySymbol table a (G.Bound ref) >>= reject label
  denied "hidden-selector" (O.Link hidden)
  denied "private" (O.Local a 0)
  denied "layout" (O.Link (O.Restricted layout))
  denied "ctor" (O.Link (O.Exposed ctor))
  denied "primitive" (O.Link (O.Exposed primitive))
  denied "reserved" (O.Link (O.Exposed reserved))
  denied "orphan-grant" (O.Link (O.Restricted dict))
  reject "collision" (C.checkCollisions [("same", O.Exposed foo), ("same", O.Exposed other)])
  let route x y = O.Scope x [(y, alias)] [alias]
  reject "loop" (O.assemble [O.Scope a [] ports, route b c, route c b] [own, O.Block b [], O.Block c []])
  normal <- inventory False
  producer <- entity normal a (O.Exposed foo)
  consumer <- entity normal c (O.Exposed foo)
  assert "forwarding" (C.getter producer == C.getter consumer)
  putStrLn (C.canonical consumer ++ " " ++ C.worker consumer)
  C.entitySymbol normal c (G.Program c) >>= reject "glue"
  C.rootSymbol normal a >>= reject "wrong-root"
  C.rootSymbol normal c >>= right >>= putStrLn
  mixed <- unit [O.Owner "aa" "X", q, a, O.Owner "z" "长", q, a]
  putStrLn (C.initSymbol mixed)

arity :: IO ()
arity = do
  let t = XTyVar 7
      poly = XForall t XBot (XArrow (XVar t) (XVar t))
      nominal = XCon "F" []
      evidence = XForall t XBot (XArrow (XCon "Dict" [XVar t]) two)
      types = [XArrow int poly, nominal, XArrow int nominal, evidence, caf]
      counts =
        S.append
          (S.map C.canonicalArity types)
          [C.adapterArity (C.AdapterCap 3) caf, C.adapterArity (C.AdapterCap 4) caf]
  putStrLn ("arity " ++ S.unwords (S.map showInt counts))

graphs :: IO ()
graphs = do
  let binding k = G.Bound (O.Link (O.Exposed k))
      g = O.Key "P" (F.Entity "B" "b" F.Value)
      use r k = let x = XName 1 "arg" in G.Body r [(x, O.Link (O.Exposed k))] (XVarTerm x) [x]
      shared k = O.Shared (O.Exposed k) (typed two True)
      body = XAbs (XName 2 "x") int (XAbs (XName 3 "y") int (XIntTerm 0))
      scopes = [O.Scope a [(b, expose g)] [expose foo, expose bar], O.Scope b [(a, expose bar)] [expose g]]
      blocks = [O.Block a [shared foo, shared bar], O.Block b [shared g]]
  table <- right (O.assemble scopes blocks)
  -- A.foo -> B.b -> A.bar needs three ordered groups, but just one CGU.
  right
    ( G.verify
        table
        "P"
        (S.map binding [foo, g, bar])
        [use (binding foo) g, use (binding g) bar, G.Body (binding bar) [] body []]
        [G.Single 2, G.Single 1, G.Single 0]
    )
  let rows = [(c, [b, a]), (b, [a]), (a, [b, b])]
      same x y = O.compareOwner x y == 0
  planned <- right (C.plan rows)
  again <- right (C.plan (S.reverse rows))
  assert "interleaving" (S.eqList (S.eqList same) planned [[a, b], [c]] && S.eqList (S.eqList same) planned again)
  internalCycle table g planned
  reject "missing" (C.plan [(a, [b])])
  reject "duplicate" (C.plan [(a, []), (a, [])])
  let runtime = [("root", ["B", "A", "A"]), ("A", ["D"]), ("B", ["D"]), ("D", []), ("dead", ["dead", "absent"])]
  ready <- right (C.runtimeInitOrder "root" runtime)
  putStrLn ("init " ++ S.unwords ready)
  reject "init-cycle" (C.runtimeInitOrder "A" [("A", ["B"]), ("B", ["A"])])
  reject "init-self" (C.runtimeInitOrder "A" [("A", ["A"])])
  reject "init-missing" (C.runtimeInitOrder "A" [("A", ["?"])])
  reject "init-root" (C.runtimeInitOrder "?" runtime)
  reject "init-duplicate" (C.runtimeInitOrder "A" [("A", []), ("A", [])])
  S.mapM_ smallGraph (S.range 0 511)

-- Emit the partition and dependency-first witness for an independent
-- transitive-closure oracle, including repeated edges and permuted rows.
smallGraph mask = do
  let ids = S.range 0 2
      owner i = O.Owner "P" (showInt i)
      linked i j = andInt mask (shiftLInt 1 (3 * i + j)) /= 0
      row i = let ds = S.map owner (S.filter (linked i) ids) in (owner i, S.append (S.reverse ds) ds)
      names members = concatStringList (S.map (\(O.Owner _ n) -> n) members)
  groups <- right (C.plan (S.map row (S.reverse ids)))
  putStrLn (S.unwords (showInt mask : S.map names groups))

environment mode triple format cap = withPolicy "local" mode triple format cap

withPolicy policy mode triple format cap =
  W.Env
    "1"
    "image"
    "checker"
    "backend"
    triple
    format
    "layout"
    "le"
    ["v2", "aes", "v2"]
    "pic"
    ["O2"]
    "v10"
    "msm1"
    policy
    mode
    (C.AdapterCap cap)

linux mode = environment mode "x86_64-unknown-linux-gnu" "elf" 4

windows cap = environment W.ModeM2 "x86_64-pc-windows-gnu" "coff" cap

one = linux W.ModeM1

twoMode = linux W.ModeM2

d0 :: String
d0 = "0000000000000000000000000000000000000000000000000000000000000000"

d1 :: String
d1 = "1111111111111111111111111111111111111111111111111111111111111111"

port e targets scheme families contract =
  W.PortFact e targets scheme "value" "none" "exposed" [a] [("P.A.T", "*")] families contract

getter e = port e W.Getter d0 [] W.CallGetterOnly

direct e = port e W.Canonical d0 [] (W.CallCanonical 2)

bothTargets e = port e W.GetterCanonical d0 [] (W.CallCanonical 2)

chunk who body args results =
  W.LocalChunk
    who
    [G.Single 0]
    body
    []
    (S.mapIndexed (\i p -> (i, p)) args)
    (S.mapIndexed (\i p -> (i, p, [i])) results)

cases :: [String]
cases = ["base", "order", "under", "signature", "private", "type", "eta", "plus", "swap", "family", "hidden", "strict", "caf4"]

-- Change producer facts first. A user of bar never observes foo's scheme.
-- A permutation changes the indexed binding vector but not the port set.
edit :: W.CallMode -> C.CguId -> C.CguId -> String -> IO ()
edit mode producer consumer label = do
  let plus = label == "plus"
      strict = label == "strict"
      extraCtor = label == "family"
      flipOrder = label == "order"
      changed = label == "signature"
      scheme = if changed then d1 else d0
      ctor = ("Mk", 17, [strict], ["gc"])
      rows = if extraCtor then [ctor, ("More", 140737488355212, [], [])] else [ctor]
      family = W.FamilyFact "P.A.T" (W.FamilyComplete rows) False strict
      hidden = W.FamilyFact "P.A.Hidden" W.FamilyOpaque False False
      contract = case mode of
        W.ModeM1 -> W.CallGetterOnly
        W.ModeM2 -> W.CallCanonical 2
        W.ModeM3 -> W.CallDirectWorker True 2 (if flipOrder then [1, 0] else [0, 1])
      select = case mode of
        W.ModeM1 -> W.Getter
        W.ModeM2 -> W.Canonical
        W.ModeM3 -> W.DirectWorker
      fn e = port e select scheme [hidden] contract
      unchanged e =
        port
          e
          select
          d0
          []
          ( case mode of
              W.ModeM3 -> W.CallDirectWorker True 2 [0, 1]
              _ -> contract
          )
      match e =
        port
          e
          select
          d0
          [family]
          ( case mode of
              W.ModeM3 -> W.CallDirectWorker True 2 [0, 1]
              _ -> contract
          )
      env = linux mode
      -- A saturated four-argument CAF uses an adapter on SysV, and no
      -- worker exists for M3. The Win64 fallback is tested separately.
      cafPort e = case mode of
        W.ModeM1 -> getter e
        W.ModeM2 -> port e W.Canonical d0 [] (W.CallCanonical 4)
        W.ModeM3 -> port e W.Getter d0 [] (W.CallDirectWorker False 0 [])
  table <- inventoryWith plus (label == "type")
  pf <- entity table a (O.Exposed foo)
  pg <- entity table a (O.Exposed bar)
  f <- entity table c (O.Exposed foo)
  g <- entity table c (O.Exposed bar)
  ph <- entity table a (O.Exposed four)
  h <- entity table c (O.Exposed four)
  added <-
    if plus
      then do
        e <- entity table a (O.Exposed extra)
        ioReturn [unchanged e]
      else ioReturn []
  -- These are checked-input fixtures. An unused private type never
  -- reaches the live chunk. A hidden newtype changes local facts only.
  localDigest <- case label of
    "order" -> hash "force 1 then 0"
    "under" -> hash "panic before lambda"
    "private" -> hash "private helper changed"
    "eta" -> hash "eta-reduced rhs"
    "caf4" -> hash "four-argument CAF"
    _ -> ioReturn d0
  localFacts <-
    if label == "hidden"
      then do
        row <- hash "newtype Hidden = Renamed Int"
        ioReturn [row]
      else ioReturn []
  let caf4 = label == "caf4"
      outputs = fn pf : match pg : (if caf4 then [cafPort ph] else added)
      use ports body = wp env consumer [chunk c body ports []]
      both = if label == "swap" then [unchanged g, fn f] else [fn f, unchanged g]
      partial = port f W.Getter scheme [hidden] contract
      useFoo = if caf4 then cafPort h else if label == "under" then partial else fn f
      W.LocalChunk who groups body _ args results = chunk a localDigest [] outputs
  p <- wp env producer [W.LocalChunk who groups body localFacts args results]
  u <- use [useFoo] (if caf4 then d1 else d0)
  v <- use [unchanged g] d0
  w <- use both d0
  patterns <- use [match g] d0
  putStrLn (S.unwords [label, p, u, v, w, patterns])

matrix :: IO ()
matrix = do
  producer <- unit [a]
  consumer <- unit [c]
  S.mapM_ (\mode -> S.mapM_ (edit mode producer consumer) cases) [W.ModeM1, W.ModeM2, W.ModeM3]
  table <- inventory False
  f <- entity table c (O.Exposed foo)
  h <- entity table c (O.Exposed four)
  let keyFor env p = wp env consumer [chunk c d0 [p] []]
      bad label env p = W.computeWorkProductKey env consumer [chunk c d0 [p] []] >>= reject label
      worker found n = port f W.Getter d0 [] (W.CallDirectWorker found n [])
      fourCall = port h W.Canonical d0 [] (W.CallCanonical 4)
      fact state erased wrapped = port f W.Getter d0 [W.FamilyFact "P.A.T" state erased wrapped] W.CallGetterOnly
  found <- keyFor (linux W.ModeM3) (worker True 2)
  absent <- keyFor (linux W.ModeM3) (worker False 0)
  assert "negative worker" (found /= absent)
  let policy cap = environment W.ModeM2 "x86_64-unknown-linux-gnu" "elf" cap
  win <- keyFor (windows 3) (getter h)
  sys <- keyFor twoMode fourCall
  bad "sysv-cap" (policy 3) (getter h)
  large <- keyFor (policy 4) (getter h)
  assert "caf4" (win /= sys && win /= large)
  _ <- keyFor (environment W.ModeM2 "arm64-apple-macos14.3" "mach-o" 4) fourCall
  _ <- keyFor (environment W.ModeM2 "aarch64-linux-gnu" "elf" 4) fourCall
  bad "triple" (environment W.ModeM2 "mips64-unknown-linux-gnu" "elf" 4) fourCall
  bad "format" (environment W.ModeM2 "x86_64-pc-linux-gnu" "coff" 4) fourCall
  bad "win-format" (environment W.ModeM2 "x86_64-w64-mingw32" "elf" 3) (getter h)
  bad "policy" (withPolicy "none" W.ModeM2 "x86_64-linux-gnu" "elf" 4) (getter h)
  bad "cap" (windows 4) fourCall
  bad "win4" (windows 3) fourCall
  bad "wrong-mode" one (direct f)
  bad "strict-leak" twoMode (worker True 2)
  bad "arity" twoMode (port f W.Canonical d0 [] (W.CallCanonical 1))
  bad "hidden-leak" one (fact W.FamilyOpaque True False)
  bad "worker-miss" (linux W.ModeM3) (worker False 1)
  let complete = W.FamilyComplete [("Mk", 17, [False], ["gc"])]
      variants =
        [ fact W.FamilyOpaque False False,
          fact W.FamilyOpen False False,
          fact complete False False,
          fact complete True False,
          fact complete False True,
          fact (W.FamilyComplete [("Mk", 17, [True], ["gc"])]) False False,
          fact (W.FamilyComplete [("Mk", 17, [False], ["raw"])]) False False
        ]
  let malformed label rows erased = bad label one (fact (W.FamilyComplete rows) erased False)
  malformed "no-ctor" [] False
  malformed "erased-nullary" [("Mk", 17, [], [])] True
  malformed "erased-strict" [("Mk", 17, [True], ["gc"])] True
  malformed "erased-two" [("Mk", 17, [False], ["gc"]), ("More", 18, [], [])] True
  malformed "erased-fields" [("Mk", 17, [False, False], ["gc", "gc"])] True
  bad "erased-open" one (fact W.FamilyOpen True False)
  malformed "tag-max" [("Mk", 140737488355328, [False], ["gc"])] False
  malformed "tag-negative" [("Mk", 0 - 1, [], [])] False
  _ <- keyFor one (fact (W.FamilyComplete [("Mk", 140737488355327, [False], ["gc"])]) False False)
  let sameFamily rows = keyFor one (fact (W.FamilyComplete rows) False False)
      unordered = [("More", 18, [], []), ("Mk", 17, [False], ["gc"])]
  forward <- sameFamily unordered
  backward <- sameFamily (S.reverse unordered)
  assert "family set" (forward == backward)
  keys <- S.mapM (keyFor one) variants
  assert "family states" (S.length (S.nubBy eqString keys) == S.length variants)
  W.computeWorkProductKey one consumer [W.LocalChunk c [] d0 [] [(1, getter f)] []] >>= reject "ordinal"
  W.computeWorkProductKey one producer [chunk a d0 [getter f] []] >>= reject "wrong-authority"
  pf <- entity table a (O.Exposed foo)
  let local groups facts path = W.LocalChunk a groups d0 facts [] [(0, getter pf, path)]
      localKeys =
        [ local [G.Single 0, G.Single 1] [] [0],
          local [G.Single 1, G.Single 0] [] [0],
          local [G.Recursive [0, 1]] [] [0],
          local [G.Single 0, G.Single 1] [d0] [0],
          local [G.Single 0, G.Single 1] [] [1]
        ]
  ordered <- S.mapM (\l -> wp one producer [l]) localKeys
  assert "ordered local facts" (S.length (S.nubBy eqString ordered) == S.length localKeys)
  let observed path visible kind = W.PortFact f W.Getter d0 "value" "none" visible path [("P.A.T", kind)] [] W.CallGetterOnly
      paths = [getter f, observed [b, a] "exposed" "*", observed [a] "grant" "*", observed [a] "exposed" "* -> *"]
  grants <- S.mapM (keyFor one) paths
  assert "authority and kind" (S.length (S.nubBy eqString grants) == S.length paths)
  g <- entity table c (O.Exposed bar)
  wp one consumer [chunk c d0 [getter g, getter g, getter f] []] >>= putStrLn
  hidden <- withProtection False False False
  other <- entity hidden c (O.Exposed foo)
  otherP <- entity hidden a (O.Exposed foo)
  let checked p = wp twoMode producer [chunk a d0 [] [bothTargets p]]
  marked <- checked pf
  unmarked <- checked otherP
  readMarked <- keyFor twoMode (direct f)
  readUnmarked <- keyFor twoMode (direct other)
  assert "protection" (C.getter f == C.getter other && marked /= unmarked && readMarked /= readUnmarked)
  putStrLn (S.unwords ["protection", marked, unmarked, readMarked, readUnmarked])
  let variations = [W.Getter, W.Canonical, W.GetterCanonical]
  targets <- S.mapM (\target -> keyFor twoMode (port f target d0 [] (W.CallCanonical 2))) variations
  assert "same body targets" (S.length (S.nubBy eqString targets) == 3)
  putStrLn (S.unwords ("targets" : targets))
  let nest n = if n == 0 then C.TextField "" else C.Fields [nest (n - 1)]
  _ <- C.fieldsDigest (nest 15) >>= right
  C.fieldsDigest (nest 35000) >>= reject "field-depth"
  reject "field-compare" (C.compareFields (nest 35000) (nest 35000))
  reject "field-order" (C.uniqueFields [nest 35000])
  bits <- C.fieldsDigest (C.BitField False) >>= right
  text <- C.fieldsDigest (C.TextField (stringFromCode 0)) >>= right
  assert "field tags" (bits /= text)
  putStrLn "matrix"

makeManifest env ident chunks object facts = do
  key <- wp env ident chunks
  digest <- W.envDigest env >>= right
  ioReturn (W.WorkProductManifest key d1 object digest facts)

-- Compute a fresh external pin for every semantic fault. Thus a test for
-- e.g. a bad signature cannot pass merely because metadata changed.
seal item = do
  wire <- W.encodeManifest item >>= right
  pin <- byteArrayDigest wire
  ioReturn (W.Evidence d1 pin)

admit env ident chunks object item = do
  evidence <- seal item
  W.admitWorkProduct env ident chunks evidence (Just object) item

initDef ident = W.publicFunction (C.initSymbol ident) 0

linkFacts ident defs refs dataNames edges tags =
  let helpers = S.either panic (\x -> x) (W.helperDefinitions ["mlf.force", "mlf.force.worker"] [])
   in W.LinkFacts (initDef ident : S.append defs helpers) refs ["mlf.force"] ["mlf.force.worker"] dataNames edges tags 1 64 (Just (C.initSymbol ident))

-- Follow the A.foo -> B.b -> A.bar plan all the way through admission.
-- The two inter-owner ports are still checked, but no object relocation
-- or self init is required to satisfy them.
internalCycle table g planned = case planned of
  [members, _] -> do
    ident <- unit members
    f <- entity table a (O.Exposed foo)
    lastValue <- entity table a (O.Exposed bar)
    middle <- entity table b (O.Exposed g)
    fromB <- entity table a (O.Exposed g)
    fromA <- entity table b (O.Exposed bar)
    let cycleChunks arg =
          [ W.LocalChunk a [G.Single 1, G.Single 0] d0 [] [(0, arg)] [(0, getter f, [0]), (1, getter lastValue, [1])],
            chunk b d0 [getter fromA] [getter middle]
          ]
        locals = cycleChunks (getter fromB)
        defs = S.map (\e -> W.publicFunction (C.getter e) 0) [f, lastValue, middle]
        facts = linkFacts ident defs [] [] [] []
    blob <- byteArrayFromString "cycle.o"
    digest <- byteArrayDigest blob
    item <- makeManifest one ident locals digest facts
    accepted <- admit one ident locals blob item >>= right
    right (W.verifyLinkClosure ident [digest] [accepted])
    let bad = cycleChunks (port fromB W.Getter d1 [] W.CallGetterOnly)
    wrong <- makeManifest one ident bad digest facts
    stale <- admit one ident bad blob wrong >>= right
    reject "internal-contract" (W.verifyLinkClosure ident [digest] [stale])
    -- Change only B.b's requested M3 order. This is still a single
    -- object, with no external calls or edges to hide the contract error.
    let m3 = linux W.ModeM3
        simple e = port e W.Getter d0 [] (W.CallDirectWorker False 0 [])
        fn e targets order = port e targets d0 [] (W.CallDirectWorker True 2 order)
        checkOrder order = do
          let chunks =
                [ W.LocalChunk a [G.Single 1, G.Single 0] d0 [] [(0, fn fromB W.DirectWorker order)] [(0, simple f, [0]), (1, simple lastValue, [1])],
                  chunk b d0 [simple fromA] [fn middle W.GetterWorker [0, 1]]
                ]
              exports = W.publicFunction (C.worker middle) 2 : defs
          manifest <- makeManifest m3 ident chunks digest (linkFacts ident exports [] [] [] [])
          result <- admit m3 ident chunks blob manifest >>= right
          ioReturn (W.verifyLinkClosure ident [digest] [result])
    checkOrder [0, 1] >>= right
    checkOrder [1, 0] >>= reject "internal-order"
  _ -> panic "CGU partition"

faults :: IO ()
faults = do
  table <- inventory False
  p <- unit [a]
  u <- unit [c]
  pf <- entity table a (O.Exposed foo)
  f <- entity table c (O.Exposed foo)
  let defs = [W.publicFunction (C.getter pf) 0, W.publicFunction (C.canonical pf) 2]
      producer = [chunk a d0 [] [bothTargets pf]]
      consumer = [chunk c d0 [direct f] []]
      tags = [("P.A.T", "Mk", 17)]
      producerFacts = linkFacts p defs [] ["mlf_static_empty_env"] [] tags
      ref arityCount = (C.canonical f, W.gcSignature arityCount)
      imported n names edges ctors = linkFacts u [] [ref n] names edges ctors
      edges = [C.idHex p]
      consumerFacts = imported 2 [] edges []
  po <- byteArrayFromString "producer.o"
  uo <- byteArrayFromString "consumer.o"
  ph <- byteArrayDigest po
  uh <- byteArrayDigest uo
  pm <- makeManifest twoMode p producer ph producerFacts
  um <- makeManifest twoMode u consumer uh consumerFacts
  wire <- W.encodeManifest pm >>= right
  roundTrip <- W.decodeManifest wire >>= right
  again <- W.encodeManifest roundTrip >>= right
  same <- byteArrayEqual wire again
  assert "round trip" same
  byteArrayDigest wire >>= putStrLn
  len <- lengthByteArray wire
  let prefix n = do
        short <- newByteArray n 0
        message <- copyByteArraySliceOrError (short, 0) (wire, 0) n
        assert "slice" (message == "")
        decoded <- W.decodeManifest short
        assert "prefix" (S.isLeft decoded)
  S.mapM_ prefix (S.range 0 (len - 1))
  putStrLn ("prefixes " ++ showInt len)
  longer <- newByteArray (len + 1) 0
  copied <- copyByteArraySliceOrError (longer, 0) (wire, 0) len
  assert "trailing copy" (copied == "")
  W.decodeManifest longer >>= reject "trailing"
  -- Version + four independent 64-hex names, definition count and
  -- first definition name. All lengths and slots here occupy one byte.
  let offset = 2 + stringUtf8Length "mlf.wp.manifest/v1" + 4 * 66 + 1 + 2 + stringUtf8Length (C.initSymbol p)
      mutate label pos old value = do
        found <- readByteArray wire pos
        assert "enum offset" (found == old)
        writeByteArray wire pos value
        W.decodeManifest wire >>= reject label
        writeByteArray wire pos old
  mutate "bad-visibility" offset 1 2
  mutate "bad-type" (offset + 3) 0 8
  nonminimal <- newByteArray 2 0
  writeByteArray nonminimal 0 128
  W.decodeManifest nonminimal >>= reject "uleb-long"
  overflow <- newByteArray 10 255
  W.decodeManifest overflow >>= reject "uleb-overflow"
  evidence <- seal pm
  let check blob item = W.admitWorkProduct twoMode p producer evidence blob item
      drift item = admit twoMode p producer po item
  validP <- check (Just po) roundTrip >>= right
  validU <- admit twoMode u consumer uo um >>= right
  right (W.verifyLinkClosure u [ph, uh] [validP, validU])
  let W.WorkProductManifest key _ _ env facts = pm
  check Nothing pm >>= reject "absent"
  empty <- byteArrayFromString ""
  check (Just empty) pm >>= reject "empty"
  changed <- byteArrayFromString "producfr.o"
  short <- byteArrayFromString "producer."
  check (Just changed) pm >>= reject "damaged"
  check (Just short) pm >>= reject "truncated"
  check (Just po) (W.WorkProductManifest key d1 "short" env facts) >>= reject "digest"
  drift (W.WorkProductManifest d0 d1 ph env facts) >>= reject "stale"
  check (Just po) (W.WorkProductManifest key "" ph env facts) >>= reject "cert"
  W.admitWorkProduct twoMode p producer (W.Evidence d0 d1) (Just po) pm >>= reject "untrusted"
  W.admitWorkProduct twoMode p producer (W.Evidence d1 d0) (Just po) pm >>= reject "pin"
  let invalid label altered = do
        item <- makeManifest twoMode u consumer uh altered
        admit twoMode u consumer uo item >>= reject label
      accept chunks altered = do
        item <- makeManifest twoMode u chunks uh altered
        admit twoMode u chunks uo item >>= right
      link item = W.verifyLinkClosure u [ph, uh] [validP, item]
  invalid "data" (imported 2 ["mlf_u_private_globals"] edges [])
  invalid "call-data" (linkFacts u [] [ref 2, ("mlf_static_empty_env", W.probeSignature)] [] edges [])
  _ <- accept consumer (linkFacts u [] [ref 2, ("mlf_require_runtime_v10_abi", W.probeSignature)] ["mlf_nursery_fast", "mlf_nursery_base", "mlf_nursery_span", "mlf_ascii_string_indices", "mlf_static_empty_env"] edges [])
  invalid "arity-drift" (imported 1 [] edges [])
  invalid "unknown" (linkFacts u [] [("unknown", W.gcSignature 2)] [] edges [])
  invalid "lost-call" (linkFacts u [] [] [] edges [])
  invalid "duplicate-export" (linkFacts u [initDef u] [ref 2] [] edges [])
  invalid "helper" (W.LinkFacts [initDef u] [ref 2] [] ["user_data"] [] edges [] 1 64 (Just (C.initSymbol u)))
  invalid "stack" (W.LinkFacts [initDef u] [ref 2] [] [] [] edges [] 1 63 (Just (C.initSymbol u)))
  let section n bytes = W.LinkFacts [initDef u] [ref 2] [] [] [] edges [] n bytes (Just (C.initSymbol u))
  invalid "tiny" (section 1 8)
  invalid "zero-sites" (section 1 56)
  invalid "empty-section" (section 0 64)
  invalid "excess-records" (section 2 96)
  invalid "unaligned" (section 1 65)
  invalid "too-long" (section 1 2147483648)
  invalid "tag-overflow" (imported 2 [] edges [("P.A.T", "Mk", 140737488355328)])
  _ <- accept consumer (section 0 0)
  _ <- accept consumer (section 1 2147483640)
  -- Two definitions isolate the byte bound from the function-count bound.
  let twoDefs bytes = do
        let args = [chunk a d0 [] [getter pf]]
            entries = [initDef p, W.publicFunction (C.getter pf) 0]
            layout = W.LinkFacts entries [] [] [] [] [] [] 2 bytes (Just (C.initSymbol p))
        item <- makeManifest twoMode p args ph layout
        admit twoMode p args po item
  twoDefs 88 >>= reject "too-many"
  pair <- twoDefs 96 >>= right
  right (W.verifyLinkClosure p [ph] [pair])
  invalid "no-init" (W.LinkFacts [initDef u] [ref 2] [] [] [] edges [] 1 64 Nothing)
  reject "duplicate-owner" (W.verifyLinkClosure u [ph, ph] [validP, validP])
  reject "missing-symbol" (W.verifyLinkClosure u [uh] [validU])
  reject "object-order" (W.verifyLinkClosure u [uh, ph] [validP, validU])
  reject "backwards" (W.verifyLinkClosure u [uh, ph] [validU, validP])
  noEdge <- accept consumer (imported 2 [] [] [])
  reject "edge" (link noEdge)
  conflict <- accept consumer (imported 2 [] edges [("Q.A.T", "Mk", 17)])
  reject "tag" (link conflict)
  renumbered <- accept consumer (imported 2 [] edges [("P.A.T", "Mk", 18)])
  reject "tag-change" (link renumbered)
  let changedPort = port f W.Canonical d1 [] (W.CallCanonical 2)
  different <- accept [chunk c d0 [changedPort] []] consumerFacts
  reject "signature" (link different)
  oldTable <- withProtection False False False
  old <- entity oldTable c (O.Exposed foo)
  exposed <- accept [chunk c d0 [direct old] []] consumerFacts
  reject "protected" (link exposed)
  let reduced = W.PortFact f W.Canonical d0 "value" "none" "grant" [a] [("P.A.T", "*")] [] (W.CallCanonical 2)
  otherAccess <- accept [chunk c d0 [reduced] []] consumerFacts
  reject "visibility" (link otherAccess)
  let misKind = W.PortFact f W.Canonical d0 "value" "none" "exposed" [a] [("P.A.T", "* -> *")] [] (W.CallCanonical 2)
  otherKind <- accept [chunk c d0 [misKind] []] consumerFacts
  reject "kind" (link otherKind)
  let mk = ("Mk", 17, [], [])
      withRows e targets rows = port e targets d0 [W.FamilyFact "P.A.T" (W.FamilyComplete rows) False False] (W.CallCanonical 2)
      twoConstructors = [chunk a d0 [] [withRows pf W.GetterCanonical [mk, ("More", 18, [], [])]]]
  newProducer <- makeManifest twoMode p twoConstructors ph producerFacts
  revised <- admit twoMode p twoConstructors po newProducer >>= right
  oldConsumer <- accept [chunk c d0 [withRows f W.Canonical [mk]] []] consumerFacts
  reject "stale-family" (W.verifyLinkClosure u [ph, uh] [revised, oldConsumer])
  let m3 = linux W.ModeM3
      target e targets order = port e targets d0 [] (W.CallDirectWorker True 2 order)
      workerProducer = [chunk a d0 [] [target pf W.GetterWorker [0, 1]]]
      workerClient = [chunk c d0 [target f W.DirectWorker [1, 0]] []]
      defined = [W.publicFunction (C.getter pf) 0, W.publicFunction (C.worker pf) 2]
  pw <- makeManifest m3 p workerProducer ph (linkFacts p defined [] [] [] [])
  cw <- makeManifest m3 u workerClient uh (linkFacts u [] [(C.worker f, W.gcSignature 2)] [] edges [])
  current <- admit m3 p workerProducer po pw >>= right
  wrongOrder <- admit m3 u workerClient uo cw >>= right
  reject "worker-order" (W.verifyLinkClosure u [ph, uh] [current, wrongOrder])
  let dual envMode client offered entryName = do
        let args = [chunk c d0 [client] []]
            call = (entryName, W.gcSignature 2)
            get = (C.getter f, W.gcSignature 0)
            checkRefs refs = do
              item <- makeManifest envMode u args uh (linkFacts u [] refs [] edges [])
              admit envMode u args uo item
        both <- checkRefs [call, get] >>= right
        right (W.verifyLinkClosure u [ph, uh] [offered, both])
        checkRefs [get] >>= reject "lost-direct"
        checkRefs [call] >>= reject "lost-getter"
  dual twoMode (bothTargets f) validP (C.canonical f)
  dual m3 (target f W.GetterWorker [0, 1]) current (C.worker f)
  let onlyDirect = [chunk a d0 [] [direct pf]]
      dualClient = [chunk c d0 [bothTargets f] []]
  minimal <- makeManifest twoMode p onlyDirect ph (linkFacts p [W.publicFunction (C.canonical pf) 2] [] [] [] [])
  missingGetter <- admit twoMode p onlyDirect po minimal >>= right
  requesting <- accept dualClient (linkFacts u [] [ref 2, (C.getter f, W.gcSignature 0)] [] edges [])
  reject "missing-getter" (W.verifyLinkClosure u [ph, uh] [missingGetter, requesting])
  let local = [chunk c d0 [] []]
      localFacts = linkFacts u [] [] [] [] []
  m1 <- makeManifest one u local uh localFacts
  m2 <- makeManifest twoMode u local uh localFacts
  admit twoMode u local uo m1 >>= reject "m1-to-m2"
  admit one u local uo m2 >>= reject "m2-to-m1"
  m1Unit <- admit one u local uo m1 >>= right
  reject "mixed" (link m1Unit)
  m2Unit <- admit twoMode u local uo m2 >>= right
  reject "dead" (link m2Unit)
  let probe envTarget = do
        let fs = linkFacts u [] [("___chkstk_ms", W.probeSignature)] [] [] []
        item <- makeManifest envTarget u local uh fs
        admit envTarget u local uo item
  _ <- probe (windows 3) >>= right
  probe twoMode >>= reject "non-win"
  nominalFaults p u pf f po uo ph uh
  helperFaults u local uo uh
  putStrLn "closure"

-- The downstream object mentions T on its *own*, unrelated export.
-- Its import of foo only observes the kind. A per-edge comparison alone
-- cannot catch conflicting constructor sets or representations here.
nominalFaults p u pf f po uo ph uh = do
  let local = O.Key "P" (F.Entity "C" "own" F.Value)
      nominal = "P.A.T"
      mk = ("Mk", 17, [False], ["gc"])
      more = ("More", 18, [], [])
      complete rows erased wrapper = W.FamilyFact nominal (W.FamilyComplete rows) erased wrapper
      base = complete [mk] False False
      producer = [chunk a d0 [] [port pf W.GetterCanonical d0 [base] (W.CallCanonical 2)]]
      offers = [W.publicFunction (C.getter pf) 0, W.publicFunction (C.canonical pf) 2]
      pfacts = linkFacts p offers [] [] [] [(nominal, "Mk", 17)]
  table <- right (O.assemble [O.Scope c [] [expose local]] [O.Block c [O.Shared (O.Exposed local) (typed int False)]])
  own <- entity table c (O.Exposed local)
  pm <- makeManifest twoMode p producer ph pfacts
  checked <- admit twoMode p producer po pm >>= right
  let client fact kind observations = do
        let output = W.PortFact own W.Getter d0 "value" "none" "exposed" [c] [(nominal, kind)] [fact] W.CallGetterOnly
            chunks = [chunk c d0 [direct f] [output]]
            facts = linkFacts u [W.publicFunction (C.getter own) 0] [(C.canonical f, W.gcSignature 2)] [] [C.idHex p] observations
        um <- makeManifest twoMode u chunks uh facts
        admitted <- admit twoMode u chunks uo um >>= right
        ioReturn (W.verifyLinkClosure u [ph, uh] [checked, admitted])
      check fact = client fact "*" []
  check base >>= right
  check (complete [mk] False True) >>= right
  check (W.FamilyFact nominal W.FamilyOpaque False False) >>= right
  check (complete [mk, more] False False) >>= reject "family-universe"
  check (complete [("Mk", 17, [False], ["raw"])] False False) >>= reject "family-rep"
  check (complete [("Mk", 17, [True], ["gc"])] False False) >>= reject "family-strict"
  check (complete [mk] True False) >>= reject "family-erasure"
  client base "* -> *" [] >>= reject "family-kind"
  client base "*" [(nominal, "More", 18)] >>= reject "outside-family"
  let wrapper = port f W.Canonical d0 [complete [mk] False True] (W.CallCanonical 2)
      chunks = [chunk c d0 [wrapper] []]
      facts = linkFacts u [] [(C.canonical f, W.gcSignature 2)] [] [C.idHex p] []
  wrong <- makeManifest twoMode u chunks uh facts
  mismatched <- admit twoMode u chunks uo wrong >>= right
  reject "wrapper" (W.verifyLinkClosure u [ph, uh] [checked, mismatched])

helperFaults u chunks blob digest = do
  let force = "mlf.force"
      worker = "mlf.force.worker"
      hybrid = withPolicy "hybrid" W.ModeM2 "x86_64-unknown-linux-gnu" "elf" 4
      call = (force, W.gcSignature 1)
      forUnit env defs refs calls addrs = do
        let facts = W.LinkFacts (initDef u : defs) refs calls addrs [] [] [] 1 64 (Just (C.initSymbol u))
        item <- makeManifest env u chunks digest facts
        admit env u chunks blob item
      local defs = forUnit twoMode defs [] [force] []
      badBinding row@(n, _, _) = if n == force then W.publicFunction force 1 else row
      badType row@(n, v, _) = if n == force then (n, v, W.gcSignature 2) else row
  forced <- right (W.helperDefinitions [force] [])
  let names = S.map (\(n, _, _) -> n) forced
  assert "helper dependencies" (S.eqList eqString names [force, "mlf.force.deferred", "mlf.force.enter", "mlf.force.spine"])
  _ <- local forced >>= right
  local [] >>= reject "helper-absent"
  local (S.take 3 forced) >>= reject "helper-dependency"
  local (S.map badBinding forced) >>= reject "helper-visibility"
  local (S.map badType forced) >>= reject "helper-signature"
  forUnit twoMode [] [call] [force] [] >>= reject "helper-private"
  forUnit twoMode forced [call] [force] [] >>= reject "helper-shadow"
  forUnit twoMode forced [] [] [] >>= reject "helper-extra"
  address <- right (W.helperDefinitions [worker] [])
  let use defs refs = forUnit hybrid defs refs [force] [worker]
  use [] [call] >>= reject "address-absent"
  use address [] >>= reject "shared-no-ref"
  use address [(force, W.gcSignature 0)] >>= reject "shared-bad-ref"
  forUnit hybrid [] [] ["mlf.force.enter"] [] >>= reject "private-continuation"
  overlap <- forUnit hybrid forced [] [force] [force] >>= right
  right (W.verifyLinkClosure u [digest] [overlap])
  -- The emitter drops locally resolved calls from both external lists.
  -- An address root alone must still pull in its private continuations.
  let addressOnly defs = forUnit hybrid defs [] [] [force]
  pinned <- addressOnly forced >>= right
  right (W.verifyLinkClosure u [digest] [pinned])
  addressOnly (S.take 3 forced) >>= reject "address-dependency"
  user <- use address [call] >>= right
  reject "shared-missing" (W.verifyLinkClosure u [digest] [user])
  sharedBytes <- byteArrayFromString "helpers.o"
  sharedHash <- byteArrayDigest sharedBytes
  envHash <- W.envDigest hybrid >>= right
  let supply roots defs = supplyWithMaps roots defs 1 64
      supplyWithMaps roots defs count bytes = do
        key <- W.sharedHelperKey hybrid roots >>= right
        let facts = W.LinkFacts defs [("mlf_force", W.gcSignature 1)] [] [] [] [] [] count bytes Nothing
            item = W.WorkProductManifest key d1 sharedHash envHash facts
        evidence <- seal item
        W.admitSharedHelpers hybrid roots evidence (Just sharedBytes) item
      link shared hashes = W.verifyWithHelpers (Just shared) u hashes [user]
  exported <- right (W.helperDefinitions [] [force])
  supplyWithMaps [force] exported 5 192 >>= reject "shared-records"
  shared <- supply [force] exported >>= right
  right (link shared [digest, sharedHash])
  reject "shared-order" (link shared [sharedHash, digest])
  supply [force] forced >>= reject "shared-local"
  supply [force] (S.map badType exported) >>= reject "shared-type"
  supply [force] (S.take 3 exported) >>= reject "shared-dependency"
  extraDefs <- right (W.helperDefinitions [] [force, worker])
  tooMany <- supply [force, worker] extraDefs >>= right
  reject "shared-extra" (link tooMany [digest, sharedHash])

-- Keep the independent grant, observable trace and link order separate.
-- Mutated semantic evidence gets a fresh pin, as in the unit tests above.
glueChecks :: IO ()
glueChecks = do
  table <- inventory False
  p <- unit [a]
  u <- unit [c]
  provider <- entity table a (O.Exposed bar)
  client <- entity table c (O.Exposed bar)
  root <- C.rootSymbol table c >>= right
  let env = withPolicy "hybrid" W.ModeM2 "x86_64-unknown-linux-gnu" "elf" 4
      force = "mlf.force"
      worker = "mlf.force.worker"
      trace = [C.initSymbol p, C.initSymbol u]
      spec names = W.GlueSpec table c u d0 names
      call name = (name, W.gcSignature 0)
      helper name = (name, W.gcSignature 1)
      mainDef = ("main", Obj.Exported, N.Signature [L.LI32, L.LPtr] [L.LI32])
      abi = [mainDef, W.publicFunction "mlf_entry" 0]
      entry = Just "mlf_entry"
      source = [chunk a d0 [] [getter provider]]
      sink = [chunk c d1 [getter client] []]
  bytes <- byteArrayFromString "glue.o"
  object <- byteArrayDigest bytes
  digest <- W.envDigest env >>= right
  key <- W.glueKey env (spec trace) >>= right
  putStrLn key
  W.glueKey env (W.GlueSpec table a p d0 trace) >>= reject "glue-false-root"
  W.glueKey env (W.GlueSpec table c p d0 trace) >>= reject "glue-unrelated"
  W.glueKey env (W.GlueSpec table c u "bad" trace) >>= reject "glue-body"
  W.glueKey env (spec (root : trace)) >>= reject "glue-false-init"
  W.glueKey env (spec (C.initSymbol u : trace)) >>= reject "glue-duplicate"
  W.glueKey env (spec [C.initSymbol p]) >>= reject "glue-no-entry"
  changed <- W.glueKey env (W.GlueSpec table c u d1 trace) >>= right
  assert "glue body omitted" (key /= changed)
  let link defs refs calls addresses edges tags start = W.LinkFacts defs refs calls addresses [] edges tags 1 64 start
      plain = link abi (S.map call trace) [] [] [] [] entry
      verify names k facts = do
        let item = W.WorkProductManifest k d1 object digest facts
        trusted <- seal item
        W.admitGlue env (spec names) trusted (Just bytes) item
      test = verify trace key
      sign names facts = do
        k <- W.glueKey env (spec names) >>= right
        verify names k facts >>= right
      altered defs refs edges tags start = test (link defs refs [] [] edges tags start)
      imports = S.map call trace
  empty <- test plain >>= right
  verify trace d0 plain >>= reject "glue-key"
  verify (S.reverse trace) key plain >>= reject "glue-stale-trace"
  altered abi imports [] [] Nothing >>= reject "glue-entry"
  altered abi imports [C.idHex p] [] entry >>= reject "glue-edge"
  altered abi imports [] [("T", "X", 0)] entry >>= reject "glue-tag"
  altered (W.publicFunction "main" 0 : S.drop 1 abi) imports [] [] entry >>= reject "glue-main"
  altered (W.publicFunction root 0 : abi) imports [] [] entry >>= reject "glue-export"
  altered abi [call (C.initSymbol u)] [] [] entry >>= reject "glue-missing-ref"
  altered abi (helper (C.initSymbol p) : S.drop 1 imports) [] [] entry >>= reject "glue-ref-type"
  altered abi (call (C.getter provider) : imports) [] [] entry >>= reject "glue-business"
  let item = W.WorkProductManifest key d1 object digest plain
  trusted <- seal item
  W.admitGlue env (spec trace) (W.Evidence d1 d0) (Just bytes) item >>= reject "glue-pin"
  W.admitGlue env (spec trace) trusted Nothing item >>= reject "glue-absent"
  other <- byteArrayFromString "other"
  W.admitGlue env (spec trace) trusted (Just other) item >>= reject "glue-object"
  let makeFor policy name ident chunks facts = do
        blob <- byteArrayFromString name
        h <- byteArrayDigest blob
        manifest <- makeManifest policy ident chunks h facts
        admit policy ident chunks blob manifest >>= right
      make = makeFor env
      offer = W.publicFunction (C.getter provider) 0
      producer extra calls =
        make "p.o" p source (link (initDef p : offer : extra) (S.map helper calls) calls [] [] [] (Just (C.initSymbol p)))
      consumer = link [initDef u] [call (C.getter client)] [] [] [C.idHex p] [] (Just (C.initSymbol u))
  first <- producer [] []
  lastUnit <- make "u.o" u sink consumer
  ph <- hash "p.o"
  uh <- hash "u.o"
  let pair = [first, lastUnit]
      hashes = [ph, uh, object]
  right (W.verifyWithGlue empty Nothing hashes pair)
  -- Change only the authenticated environment. Both sets of objects
  -- carry the same ordered trace, A/C identities and byte digests.
  localKey <- W.glueKey twoMode (spec trace) >>= right
  localDigest <- W.envDigest twoMode >>= right
  let sealLocal facts = do
        let record = W.WorkProductManifest localKey d1 object localDigest facts
        proof <- seal record
        W.admitGlue twoMode (spec trace) proof (Just bytes) record >>= right
  localPlain <- sealLocal plain
  reject "glue-mixed" (W.verifyWithGlue localPlain Nothing hashes pair)
  lp <- makeFor twoMode "p.o" p source (link [initDef p, offer] [] [] [] [] [] (Just (C.initSymbol p)))
  lu <- makeFor twoMode "u.o" u sink consumer
  right (W.verifyWithGlue localPlain Nothing hashes [lp, lu])
  localDefs <- right (W.helperDefinitions [force] [])
  closed <- sealLocal (link (S.append abi localDefs) imports [force] [] [] [] entry)
  right (W.verifyWithGlue closed Nothing hashes [lp, lu])
  putStrLn "glue-local"
  reject "glue-no-units" (W.verifyWithGlue empty Nothing [object] [])
  reject "glue-digest-order" (W.verifyWithGlue empty Nothing [object, ph, uh] pair)
  collision <- producer [(root, Obj.Local, W.gcSignature 0)] []
  reject "glue-collision" (W.verifyWithGlue empty Nothing hashes [collision, lastUnit])
  reversed <- sign (S.reverse trace) plain
  reject "glue-order" (W.verifyWithGlue reversed Nothing hashes pair)
  address <- right (W.helperDefinitions [worker] [])
  local <- test (link (S.append abi address) imports [] [worker] [] [] entry) >>= right
  right (W.verifyWithGlue local Nothing hashes pair)
  extra <- test (link abi (helper worker : imports) [worker] [] [] [] entry) >>= right
  user <- producer [] [force]
  sharedBytes <- byteArrayFromString "shared.o"
  sh <- byteArrayDigest sharedBytes
  let share names = do
        defs <- right (W.helperDefinitions [] names)
        k <- W.sharedHelperKey env names >>= right
        let record = W.WorkProductManifest k d1 sh digest (link defs [] [] [] [] [] Nothing)
        pin <- seal record
        W.admitSharedHelpers env names pin (Just sharedBytes) record >>= right
      combined h = W.verifyWithGlue extra h [ph, uh, sh, object] [user, lastUnit]
  old <- share [force]
  both <- share [worker, force]
  more <- share [worker, force, "mlf.force.deferred"]
  only <- share [worker]
  right (W.verifyWithGlue extra (Just only) [ph, uh, sh, object] pair)
  right (combined (Just both))
  reject "glue-old-union" (combined (Just old))
  reject "glue-extra-union" (combined (Just more))
  reject "glue-no-shared" (combined Nothing)
  reject "glue-address-root" (W.verifyWithGlue local (Just only) [ph, uh, sh, object] pair)
  reject "glue-unit-only" (W.verifyWithHelpers (Just both) u [ph, uh, sh] [user, lastUnit])
  putStrLn "glue-closure"

-- Exercise all singleton IDs/keys, not just the first and last. Retain a
-- rolling digest so every link of the chain is independently observable.
chainKeys :: Int -> [[O.Owner]] -> String -> IO String
chainKeys i groups previous = case groups of
  [] -> do
    assert "short chain" (i == 0)
    ioReturn previous
  [who@(O.Owner _ n)] : more -> do
    assert "chain order" (showInt i == n)
    ident <- unit [who]
    key <- wp one ident [chunk who d0 [] []]
    next <- hash (previous ++ key)
    chainKeys (i - 1) more next
  _ -> panic "merged chain"

deep :: IO ()
deep = do
  let count = 35000
      owner i = O.Owner "P" (showInt i)
      path = S.map (\i -> (owner i, [owner (i + 1)])) (S.range 1 (count - 1))
      row next = (owner count, next) : path
      runtime = S.map (\i -> (showInt i, if i == count then [] else [showInt (i + 1)])) (S.range 1 count)
  planned <- right (C.plan (row []))
  chainKeys count planned d0 >>= putStrLn
  ordered <- right (C.runtimeInitOrder "1" runtime)
  assert "deep init" (S.eqList eqString ordered (S.map showInt (S.reverse (S.range 1 count))))
  groups <- right (C.plan (row [owner 1]))
  case groups of
    [members] -> do
      assert "short cycle" (S.length members == count)
      ident <- unit members
      putStrLn (C.initSymbol ident)
      wp one ident (S.map (\who -> chunk who d0 [] []) members) >>= putStrLn
    _ -> panic "split cycle"

-- Exercise a single wide adjacency row as well as the deep chain.
wide :: IO ()
wide = do
  let n = 35000
      owner name = O.Owner "P" name
      labels = S.map showInt (S.range 1 n)
      root = owner "0"
      leaves = S.map owner labels
      graph = (root, S.reverse leaves) : S.map (\leaf -> (leaf, [])) leaves
      runtime = ("0", S.reverse labels) : S.map (\label -> (label, [])) labels
  groups <- right (C.plan graph)
  order <- right (C.runtimeInitOrder "0" runtime)
  let same x y = O.compareOwner x y == 0
  -- Python independently computes the digest of all sorted leaves plus root.
  assert "star size" (S.length order == n + 1)
  assert "star plan" (S.eqList (S.eqList same) groups (S.map (\name -> [owner name]) order))
  hash (S.unwords order) >>= putStrLn

-- Fixed-width suffixes put the changed field last even in canonical order.
wideFamily :: IO ()
wideFamily = do
  table <- inventory False
  f <- entity table c (O.Exposed foo)
  ident <- unit [c]
  let n = 35000
      ctor i tag rep = ("Mk" ++ showInt (100000 + i), tag, [False], [rep])
      rows lastRow = S.append (S.map (\i -> ctor i i "gc") (S.range 1 (n - 1))) [lastRow]
      keyFor constructors =
        let fact = W.FamilyFact "P.A.T" (W.FamilyComplete constructors) False False
            arg = port f W.Getter d0 [fact] W.CallGetterOnly
         in W.computeWorkProductKey one ident [chunk c d0 [arg] []]
      ordinary = rows (ctor n n "gc")
  forward <- keyFor ordinary >>= right
  backward <- keyFor (S.reverse ordinary) >>= right
  changed <- keyFor (rows (ctor n n "raw")) >>= right
  assert "wide family" (forward == backward && forward /= changed)
  putStrLn (S.unwords ["family-keys", forward, backward, changed])
  keyFor (rows (ctor 1 n "gc")) >>= reject "wide-name"
  keyFor (rows (ctor n 1 "gc")) >>= reject "wide-tag"

main :: IO ()
main = do
  identities
  arity
  graphs
  matrix
  faults
  glueChecks
  deep
  wide
  wideFamily
  putStrLn "PASS"
