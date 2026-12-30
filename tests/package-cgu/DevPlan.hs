{-# LANGUAGE OverloadedStrings #-}

-- Host-only experiment. The decoded producer bindings, never linker aliases,
-- determine the owner of a body. No package build command imports this module.
module DevPlan where

import qualified Bootstrap.ArtifactGroups as G
import qualified Bootstrap.ArtifactOwners as O
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.CguPlan as Plan
import qualified Bootstrap.CrateArtifact as A
import qualified Bootstrap.Data as D
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as F
import qualified Bootstrap.NameEncoding as Names
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as S
import qualified Bootstrap.Types as B
import qualified Bootstrap.WorkProduct as W
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.X.Syntax as X
import Control.Monad (foldM, forM, unless)
import Data.List (sort, stripPrefix)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified MLF.Primitive as T
import qualified Package.CguCache as C

type Key = T.String

type Table a = Map.Map Key a

type Id = T.Int

str = T.textToChars

txt = T.textFromChars

num :: [a] -> Id
num = fromIntegral . length

must :: B.Either Key a -> IO a
must (B.Right value) = pure value
must (B.Left err) = fail (str err)

require ok msg = unless ok (fail msg)

unique xs = Set.toAscList (Set.fromList xs)

hash fields = C.frameDigest [C.Text "checked-dev/v1", C.texts fields]

support = "@support" :: Key

probe = "CguProbe" :: Key

targetName = "mlf-crates/0.3.0/library" :: Key

probeName = "dev-probe/1/library" :: Key

resultKey = A.definitionName probeName (F.Entity probe "result" F.Value)

unusedKey = A.definitionName probeName (F.Entity probe "unused" F.Value)

editedName = "Bootstrap.OpenFragment" :: Key

owner :: Key -> O.Owner
owner m = O.Owner (if m == support then "dev-support" else if m == probe then probeName else targetName) m

modName (O.Owner _ m) = m

data Part = Part {ordinal :: Id, outputs :: [Key], arguments :: [Key], stamp :: Key}

data Source = Source
  { groups :: Table [Part],
    origins :: Table Key,
    schemes :: Table B.XType,
    protection :: Table Bool,
    interface :: A.CrateInterface,
    closure :: [A.CrateInterface],
    layoutHash :: Key,
    linkGroup :: [Key] -> A.FragmentState -> IO A.FragmentState
  }

-- Bindings store canonical, crate-qualified names (including hidden terms).
-- Decode the complete name and check its owner with the producer's encoder.
definitionOwner iface k =
  case stripPrefix ("module_c1_" ++ str (Separate.compactName (A.crateId iface)) ++ "_") (str k) of
    Nothing -> must (A.instanceOwner iface k)
    Just suffix -> case Names.decodeCompactName (txt suffix) of
      B.Nothing -> fail "invalid compact binding"
      B.Just encoded -> do
        e <- must (Separate.decodeEntity encoded)
        require (A.definitionName (A.crateId iface) e == k && F.owner e `elem` A.crateModules iface) ("owner " ++ str k)
        pure (F.owner e)

-- Occurrence hints are for diagnostics. Only XName IDs join an occurrence
-- to the stable declaration key in the checked parameter list.
used f = Set.fromList (map X.nameId (Open.usedParameters f))

prune (A.OpenIndex ids rows byDecl byCrate) = do
  trimmed <- forM (V.toList rows) $ \row@(A.IndexedFragment group f inputs outs) -> do
    let live = used f
        ps = Open.parameters f
        kept = [(p, d) | (p@(n, _), d) <- zip ps inputs, Set.member (X.nameId n) live]
    require (length kept == Set.size live) "unresolved fragment use"
    if length kept == length ps
      then pure row
      else do
        checked <- must (Open.check (Open.context f) (map fst kept) (Open.body f))
        require (map (X.nameId . fst) (Open.bindings f) == map (X.nameId . fst) (Open.bindings checked)) "changed fragment members"
        pure (A.IndexedFragment group checked (map snd kept) outs)
  pure (A.OpenIndex ids (V.fromList trimmed) byDecl byCrate)

collect iface obj = case obj of
  A.OpenCrateObject _ pkg -> do
    rows <- forM (zip [0 ..] (Open.packageFragments pkg)) $ \(i, (group, f)) -> do
      let names = map (X.nameHint . fst)
          outs = names (Open.bindings f)
          live = used f
          args = [X.nameHint n | (n, _) <- Open.parameters f, Set.member (X.nameId n) live]
      modules <- unique <$> mapM (definitionOwner iface) outs
      m <- case modules of
        [v] -> pure v
        _ -> fail ("non-local or empty checked group " ++ show modules)
      body <- Storage.hashValue (Open.bodyValue f) >>= must
      digest <- hash [group, body, Separate.pack outs, Separate.pack args]
      pure (m, [Part i outs args digest])
    let table = Map.fromListWith (flip (++)) rows
    require (Map.keys table == sort (A.crateModules iface)) "fragment coverage"
    pure table
  _ -> fail "expected an open checked producer"

loadSource :: FilePath -> IO Source
loadSource ci = do
  files <- A.loadInterfaces [txt ci] >>= must
  let available = map snd files
  objects <- mapM (\row -> A.readClosureObject B.Nothing M.empty available row >>= must) files
  A.EnvelopeKnownObjects ordered byName objMap _ layouts <-
    must (A.envelopePrepareKnownObjects objects [probeName] True)
  let findObj k = case M.lookup T.compareString k objMap of
        B.Just o -> o
        B.Nothing -> error ("missing closure object " ++ str k)
      target = findObj targetName
      entry = findObj probeName
      iface = A.objectInterface target
      upstream = filter (\i -> A.crateId i `notElem` [targetName, probeName]) ordered
      keys = Map.fromList (concatMap A.crateBindings ordered)
      protected = Map.fromList (concatMap A.crateProtection ordered)
  require (length ordered == 8 && length (A.crateModules iface) == 17) "unexpected checked closure"
  ix <- must (A.openIndex ordered [target]) >>= prune
  ref <- must (A.openIndex ordered [entry]) >>= prune
  business <- collect iface target
  consumer <- collect (A.objectInterface entry) entry
  -- Independently pin every fixed input, including the builtin object.
  fixed <- forM [(path, i) | (path, i) <- files, A.crateId i `notElem` [targetName, probeName]] $ \(path, _) ->
    Storage.readRaw (A.objectPath path) >>= must >>= T.byteArrayDigest
  fingerprint <- hash fixed
  let upstreamKeys = map fst (concatMap A.crateBindings upstream)
      -- The probe observes one lazy slot from every module, even the
      -- modules outside its two source-level calls. No slot is forced.
      anchors = [k | (p : _) <- Map.elems business, (k : _) <- [outputs p]]
      addAnchor (p : ps) = p {arguments = arguments p ++ anchors} : ps
      addAnchor [] = []
      withAnchors = Map.adjust addAnchor probe consumer
      parts = Map.insert support [Part 0 upstreamKeys [] fingerprint] (Map.union business withAnchors)
      bodies = Map.fromList [(k, m) | (m, ps) <- Map.toList parts, p <- ps, k <- outputs p]
      link ms state
        | ms == [support] = foldM (\s i -> must (A.linkCrate byName layouts s (findObj (A.crateId i)))) state upstream
        | ms == [probe] = must (A.linkIndexedCrate ref B.Nothing layouts state (A.objectInterface entry))
        | otherwise = do
            let ids = [ordinal p | m <- ms, p <- business Map.! m]
            must (A.linkIndexedCrate ix (B.Just (IS.fromList ids)) layouts state iface)
  require (Map.keys bodies == Map.keys keys && Map.lookup resultKey bodies == Just probe) "binding ownership"
  layout <- hash (concatMap (map D.prettyDeclaration . A.crateLoweredData) ordered)
  pure (Source parts bodies keys protected iface ordered layout link)

-- Only dependencies between actual definitions in this crate enter the
-- partition. Canonical SCCs are indivisible. Minimize the heaviest contiguous
-- run using the checked declaration count, with no entry-dependent weights.
localOrder src = do
  let business = Map.delete support (Map.delete probe (groups src))
      row (m, ps) =
        ( owner m,
          map
            owner
            ( unique
                [ p
                | f <- ps,
                  k <- arguments f,
                  let p = origins src Map.! k,
                  p /= m,
                  Map.member p business
                ]
            )
        )
  map (map modName) <$> must (Plan.plan (map row (Map.toAscList business)))

cluster :: Int -> [(Int, [Key])] -> [[Key]]
cluster cap weighted = map concat (splitAtMost (search (maximum (map fst weighted)) (sum (map fst weighted))))
  where
    splitAtMost limit = go 0 [] weighted
      where
        go _ acc [] = [reverse acc | not (null acc)]
        go n acc ((w, g) : xs)
          | n + w > limit = reverse acc : go w [g] xs
          | otherwise = go (n + w) (g : acc) xs
    search lo hi
      | lo == hi = lo
      | length (splitAtMost mid) <= cap = search lo mid
      | otherwise = search (mid + 1) hi
      where
        mid = (lo + hi) `div` 2

partition :: String -> Source -> IO [[Key]]
partition mode src = do
  ordered <- localOrder src
  let weight ms = sum [length (outputs p) | m <- ms, p <- groups src Map.! m]
      weighted = [(weight ms, ms) | ms <- ordered]
  require (length ordered == 17) "unexpected inter-module value SCC"
  pure $ case mode of
    "crate" -> [concat ordered]
    "local4" -> cluster 4 weighted
    "module" -> ordered
    _ -> error "unknown partition"

-- A changed private branch may replace one checked body but must not
-- change any public scheme, nominal layout, producer slot or plan.
verifyEdit a b = do
  let original = interface a
      keyRows = Map.map (map (\p -> (outputs p, arguments p))) . groups
      changed =
        [ (m, site `elem` outputs p)
        | (m, ps) <- Map.toList (groups a),
          (p, q) <- zip ps (groups b Map.! m),
          stamp p /= stamp q
        ]
      site = A.definitionName targetName (F.Entity editedName "applicationFormat" F.Value)
  require
    ( A.semanticFingerprint original == A.semanticFingerprint (interface b)
        && A.sameSchemes (Map.toList (schemes a)) (Map.toList (schemes b))
        && protection a == protection b
        && layoutHash a == layoutHash b
        && keyRows a == keyRows b
    )
    "changed checked contract"
  require
    (changed == [(editedName, True)] && not (S.member T.compareString site (A.exportedBindingNames original)))
    ("unexpected checked edit " ++ show changed)
  forM ["crate", "local4", "module"] $ \mode -> do
    frozen <- partition mode a
    again <- partition mode b
    require (frozen == again) "changed partition"
    pure (mode, frozen)

data Job = Job
  { uid :: Plan.CguId,
    members :: [Key],
    needs :: [(Key, Key)],
    provides :: [(Key, Key)],
    edges :: [Key],
    chunks :: [W.LocalChunk]
  }

data Plan = Plan
  { planJobs :: [Job],
    planScopes :: [O.Scope],
    planBlocks :: [O.Block]
  }

-- Exactly the balanced lazy product used by LLVM.Library.exportProduct.
paths n = map (1 :) (walk n)
  where
    walk 1 = [[]]
    walk size
      | size > 1 = map (0 :) (walk middle) ++ map (1 :) (walk (size - middle))
      | otherwise = []
      where
        middle = size `div` 2

-- The dev ABI addresses checked binding keys, including private keys.
-- It never adds these ports to the public package interface.
jobs :: Source -> [[Key]] -> IO Plan
jobs src slices = do
  let sets = [support] : slices ++ [[probe]]
      parts = groups src
      at k = origins src Map.! k
      local m = concatMap outputs (parts Map.! m)
      uses m = unique [k | p <- parts Map.! m, k <- arguments p, at k /= m]
      usedSupport = Set.fromList [k | m <- Map.keys parts, k <- uses m, at k == support]
      exported m
        | m == support = filter (`Set.member` usedSupport) (local m)
        | otherwise = local m
      key k = case owner (at k) of O.Owner p m -> O.Key p (F.Entity m k F.Value)
      slot k = O.Alias k (key k)
      scheme k = schemes src Map.! k
      member k = O.Shared (O.Exposed (key k)) (O.Scheme (scheme k) (Map.findWithDefault False k (protection src)))
      scope m = O.Scope (owner m) [(owner (at k), slot k) | k <- uses m] (map slot (exported m))
      block m =
        O.Block
          (owner m)
          ( map member (exported m)
              ++ [O.Entry (scheme resultKey) (Map.findWithDefault False resultKey (protection src)) | m == probe]
          )
      ms = Map.keys parts
      scopes = map scope ms
      blocks = map block ms
  require (sort (concat sets) == ms) "non-disjoint plan"
  inventory <- must (O.assemble scopes blocks)
  units <- mapM (\names -> Plan.cguId (map owner names) >>= must) sets
  let unitOf = Map.fromList [(m, Plan.idHex u) | (u, names) <- zip units sets, m <- names]
      port m k = do
        entity <- Plan.entitySymbol inventory (owner m) (G.Bound (O.Link (O.Exposed (key k)))) >>= must
        sig <- hash [Pretty.prettyType (scheme k)]
        let fact = W.PortFact entity W.Getter sig "value" "checked" "exposed" [owner (at k)] [] [] W.CallGetterOnly
        pure (Plan.getter entity, fact)
  work <- forM (zip units sets) $ \(u, names) -> do
    let imported m = [k | k <- uses m, unitOf Map.! at k /= Plan.idHex u]
        ins = unique (concatMap imported names)
        outs = sort (concatMap exported names)
        projections = Map.fromList (zip outs (paths (length outs)))
        deps = unique [unitOf Map.! at k | k <- ins]
        locations = Map.fromList (zip ins [0 ..])
    rows <- forM names $ \m -> do
      let ps = parts Map.! m
          inputs = imported m
          offered = sort (exported m)
          group base p = case [base .. base + num (outputs p) - 1] of
            [n] -> G.Single n
            ns -> G.Recursive ns
          ordinals = zipWith group (scanl (+) 0 (map (num . outputs) ps)) ps
      body <- hash (map stamp ps)
      a <- mapM (port m) inputs
      b <- mapM (port m) offered
      positions <- hash (map (T.showInt . (locations Map.!)) inputs)
      providers <- hash deps
      let chunk =
            W.LocalChunk
              (owner m)
              ordinals
              body
              [layoutHash src, positions, providers]
              (zip [0 ..] (map snd a))
              [(i, f, projections Map.! k) | (i, k, (_, f)) <- zip3 [0 ..] offered b]
      pure (chunk, zip inputs (map fst a), zip offered (map fst b))
    let bindings = Map.fromList (concat [a ++ b | (_, a, b) <- rows])
        bound ks = [(k, bindings Map.! k) | k <- ks]
    pure (Job u names (bound ins) (bound outs) deps [c | (c, _, _) <- rows])
  let table = Map.fromList [(Plan.idHex (uid j), j) | j <- work]
  order <- must (Plan.runtimeInitOrder (unitOf Map.! probe) [(Plan.idHex (uid j), edges j) | j <- work])
  require (length order == length work) "unreachable dev unit"
  pure (Plan (map (table Map.!) order) scopes blocks)

checkGraph = do
  let a = owner "A"
      b = owner "B"
      c = owner "C"
      key = O.Key targetName (F.Entity "A" "actual" F.Value)
      symbol = O.Exposed key
      original = O.Alias "actual" key
      alias = O.Alias "forward" key
      scopes = [O.Scope a [] [original], O.Scope b [(a, original)] [alias], O.Scope c [(b, alias)] []]
      blocks = [O.Block a [O.Shared symbol (O.Scheme (B.XCon "Int" []) False)], O.Block b [], O.Block c []]
  table <- must (O.assemble scopes blocks)
  ref <- Plan.entitySymbol table c (G.Bound (O.Link symbol)) >>= must
  let provider = O.origin (Plan.original ref)
      graph who = [(a, []), (b, [c]), (c, [who])]
      plan = fmap (map (map modName)) . must . Plan.plan
  actual <- plan (graph provider)
  permuted <- plan (reverse (graph provider))
  falseCycle <- plan (graph b)
  require
    ( actual == [["A"], ["C"], ["B"]]
        && permuted == actual
        && map length falseCycle `elem` [[2, 1], [1, 2]]
    )
    "slot substituted for body or SCC split"
  case Plan.runtimeInitOrder "a" [("a", ["b"]), ("b", ["a"])] of
    B.Left "cyclic CGU dependencies" -> pure ()
    _ -> fail "accepted an inter-unit cycle"
