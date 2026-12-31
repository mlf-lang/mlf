{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified Bootstrap.ArtifactGroups as AG
import qualified Bootstrap.ArtifactOwners as AO
import qualified Bootstrap.ArtifactStructure as A
import qualified Bootstrap.Bitstream as W
import qualified Bootstrap.CrateGraph as G
import qualified Bootstrap.CrateQuery as Q
import qualified Bootstrap.Dependency as D
import qualified Bootstrap.Evidence as E
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as F
import qualified Bootstrap.ModuleCut as C
import qualified Bootstrap.OpenFragment as O
import qualified Bootstrap.QueryGraph as QG
import qualified Bootstrap.Separate as Separate
import qualified Bootstrap.Set as Set
import qualified Bootstrap.SourceInference as S
import qualified Bootstrap.Types as T
import Control.Exception (SomeException, displayException, evaluate, try)
import Control.Monad (forM_, unless)
import qualified MLF.Host.Base as B
import qualified MLF.Primitive as P
import Prelude

member body = [("member", T.Nothing, body)]

encoded = Q.list Q.encodeMember

present T.Nothing = False
present (T.Just _) = True

same a b = case (a, b) of
  (W.VInt x, W.VInt y) -> x == y
  (W.VBits x, W.VBits y) -> x == y
  (W.VText x, W.VText y) -> x == y
  (W.VNode x xs, W.VNode y ys) -> x == y && length xs == length ys && and (zipWith same xs ys)
  _ -> False

-- Ordinary field reference, independent of preparedValueCached and SourceKey.
uncached slots prepared =
  let table = Q.referenceTable slots prepared
      encode = Q.encodeMember . Q.referenceMember table
      token = Q.referenceToken table
      candidate protected (role, n, _) =
        Q.node
          "candidate"
          [Q.encodeRole role, token n, Q.boolean (n `elem` protected)]
   in W.VNode
        421
        [ W.VText "prepared-declarations-1",
          A.toList A.toText (Q.referenceDefinitions table),
          W.VText (Q.list encode (S.groupOriginal prepared)),
          W.VText (Q.list encode (S.groupMembers prepared)),
          A.toList A.toText (Q.sourceGroupMetadataWith token candidate prepared)
        ]

fixture owner stable registry protected role = fixtureWithOriginal id owner stable registry protected role

fixtureWithOriginal wrap owner stable registry protected role =
  let symbols = D.symbolsWithKeys [(owner, stable, False), ("dependency", "external-key", False)]
      scope = S.declarationScope symbols [V.fromInt 0] [] []
      slots = S.GroupSlots scope [V.fromInt 0] [V.fromInt 1] [V.fromInt 1]
      body = T.SLam "arg" T.Nothing (T.SApp (T.SGlobal (V.fromInt 1) "dependency") (T.SVar "arg"))
      members expr = [(owner, T.Nothing, expr)]
      metadata =
        T.Just
          ( S.RootAuthority
              owner
              [("slot", "Class", "dictionary")]
              protected
              [(role, "dependency", error "candidate type is not part of this value")]
              (if protected then ["dependency"] else [])
          )
      prepared =
        S.PreparedGroup
          (members (wrap body))
          (members body)
          []
          (M.fromList P.compareString registry)
          [(owner, ["Class"], protected)]
          metadata
          [("dependency", protected)]
   in (slots, prepared)

check label ok = unless ok (error label)

-- Change one side at a time. Only the lowered field may survive a hit.
transitions = do
  let annotation = T.SAnnotation [] (T.SCon "Int" [])
      loc = T.SourceSpan "package" "Module" "source.hs" 1 2 3 4
      call = T.SCallSite "call" loc
      scope = [(T.GivenEvidence, "given"), (T.InstanceEvidence, "instance")]
      wanted = T.SWanted "Dict" scope
      expressions =
        [ T.SVar "x",
          T.SConstructor "x",
          T.SLam "x" T.Nothing wanted,
          T.SApp wanted (T.SIntLit 1),
          T.SApp (T.SIntLit 1) wanted,
          T.SLet "x" wanted wanted,
          T.SAnn wanted annotation,
          T.SSignature wanted annotation,
          T.SIntLit (-42),
          T.SBoolLit False,
          T.SStringLit "6:wanted4:Dict1:0\0α😀",
          T.SPrimitive T.PAddInt,
          T.SCase wanted [T.SAlternative (T.SIntPattern 2) wanted],
          T.SSourceDefinition wanted,
          call wanted,
          T.SCallSite "other" loc wanted,
          T.SCallSite "call" (T.SourceSpan "package" "Module" "source.hs" 1 2 3 5) wanted,
          T.SGlobal (V.fromInt 0) "display",
          T.SGlobal (V.fromInt 1) "display",
          T.SDeclScope [V.fromInt 1, V.fromInt 0] wanted,
          T.SDeclScope [V.fromInt 0, V.fromInt 1] wanted,
          wanted,
          T.SWanted "Dict" (reverse scope),
          T.SWanted "Dict" (head scope : scope)
        ]
      rows =
        map member expressions
          ++ [ [],
               [("other", T.Nothing, T.SVar "x")],
               [("member", T.Just annotation, T.SVar "x")],
               member wanted ++ [("other", T.Nothing, wanted)]
             ]
      seed = member (T.SIntLit 99)
  -- A sentinel makes a true hit distinguishable from recomputation.
  let sentinel = T.Just (G.LoweredSyntax seed "cached")
      (first, second, _) = G.preparedSyntax sentinel (member wanted) seed
  check "hit reuses only lowered syntax" (first == encoded (member wanted) && second == "cached")
  forM_ (zip [0 :: Int ..] rows) $ \(i, original) -> do
    let (a, b, cache) = G.preparedSyntax T.Nothing original seed
    check ("cold fields " ++ show i) (a == encoded original && b == encoded seed && present cache)
    forM_ (zip [0 :: Int ..] rows) $ \(j, next) -> do
      let (x, y, hit) = G.preparedSyntax cache next seed
          (z, t, _) = G.preparedSyntax cache original next
      check
        ("exact member key " ++ show (i, j))
        (G.samePreparedMembers original next == (encoded original == encoded next))
      check ("warm original " ++ show j) (x == encoded next && y == b && present hit)
      check ("changed lowered " ++ show j) (z == a && t == encoded next)
  let (_, _, small) = G.preparedSyntax T.Nothing seed seed
      deep = member (foldr (\_ a -> T.SSourceDefinition a) (T.SIntLit 0) [1 .. 40 :: Int])
      broad = [("member", T.Nothing, T.SIntLit i) | i <- [1 .. 80]]
      large = member (T.SStringLit (B.literal (replicate 17000 'x')))
  forM_ [deep, broad, large] $ \largeRow -> do
    let (a, b, next) = G.preparedSyntax small seed largeRow
        (c, d, recovered) = G.preparedSyntax next seed seed
    check "oversized input uses exact uncached output" (a == encoded seed && b == encoded largeRow && not (present next))
    check "small input resumes caching" (c == encoded seed && d == encoded seed && present recovered)
  let nodes n = Q.KeyFields (replicate n (Q.KeyText ""))
      scalars n = Q.KeyFields [Q.KeyText (B.literal (replicate 8192 'x')), Q.KeyText (B.literal (replicate n '😀'))]
  check "node limit includes parent" (G.smallPreparedKey (nodes 255) && not (G.smallPreparedKey (nodes 256)))
  check "scalar limit across fields" (G.smallPreparedKey (scalars 8192) && not (G.smallPreparedKey (scalars 8193)))
  check "external scope retention" (not (G.smallPreparedKey (Q.KeyScope [])))

nestedFloats = do
  let floats =
        map
          (T.SDoubleLit . P.doubleFromBits)
          [0, -9223372036854775808, 9218868437227405312, -4503599627370496, 9221120237041090561, 9221120237041090562]
      seed = member (T.SIntLit 99)
      wrap v = T.SLam "x" T.Nothing (T.SApp (T.SVar "x") (T.SSourceDefinition v))
  forM_ floats $ \a -> forM_ floats $ \b -> do
    let left = member (wrap a)
        right = member (wrap b)
        (_, _, cache) = G.preparedSyntax T.Nothing seed left
        (first, second, _) = G.preparedSyntax cache seed right
    check "nested IEEE key" (G.samePreparedMembers left right == (encoded left == encoded right))
    check "nested IEEE cache transition" (present cache && first == encoded seed && second == encoded right)

metadataChecks = do
  let cases =
        [ fixture "owner" "local-key" [] False T.GivenEvidence,
          fixture "renamed" "another-local-key" [] False T.GivenEvidence,
          fixture "owner" "local-key" [("Class", "dictionary")] False T.GivenEvidence,
          fixture "owner" "local-key" [] True T.GivenEvidence,
          fixture "owner" "local-key" [] False T.InstanceEvidence
        ]
      (firstSlots, firstPrepared) = head cases
      (first, firstCache) = G.preparedValueCached T.Nothing firstSlots firstPrepared
  check "lowered field retained" (present firstCache)
  check "initial full value equals uncached fields" (same first (uncached firstSlots firstPrepared))
  -- Keep the reference table and lowered syntax fixed across a warm hit.
  let site = T.SCallSite "call" (T.SourceSpan "pkg" "m" "source.hs" 1 2 3 4)
      (slotsWithSite, withSite) = fixtureWithOriginal site "owner" "local-key" [] False T.GivenEvidence
      (warm, _) = G.preparedValueCached firstCache slotsWithSite withSite
  check "warm full value keeps original before lowered" (same warm (uncached slotsWithSite withSite))
  check "only original syntax changed" $ case (first, warm) of
    (W.VNode 421 [_, refs, W.VText a, W.VText b, meta], W.VNode 421 [_, refs', W.VText x, W.VText y, meta']) ->
      same refs refs' && same meta meta' && a /= x && b == y && x /= y
    _ -> False
  forM_ (zip [0 :: Int ..] (tail cases)) $ \(i, (slots, prepared)) -> do
    let (actual, _) = G.preparedValueCached firstCache slots prepared
    check ("complete value preserves current metadata " ++ show i) (same actual (uncached slots prepared))
    check ("current identity and metadata stay distinct " ++ show i) (not (same first actual))

relativeChecks = do
  let loc = T.SourceSpan "pkg" "m" "a😀" 1 3 4 6
      call = T.SCallSite "f" loc
      tree f = foldr (\_ acc -> T.SApp (f (T.SVar "x")) acc) (T.SIntLit 1) [1 .. 150 :: Int]
      original = member (tree call)
      lowered = tree id
      descriptor body = G.relativePrepared original (member body) [] []
      rejects body = not (present (descriptor body))
  case descriptor lowered of
    T.Just (first, delta) -> do
      check "bare relative tag" (delta == "D1i")
      case descriptor (T.SChecked (T.SCon "Int" []) lowered) of
        T.Just (sameSource, checked) ->
          check "typed relative tag" (first == sameSource && checked == P.concatString "D1c" (Q.list Q.encodeType [T.SCon "Int" []]))
        _ -> error "missing checked relative form"
    _ -> error "missing relative form"
  let swapped = foldr (\_ acc -> T.SApp acc (T.SVar "x")) (T.SIntLit 1) [1 .. 150 :: Int]
  check "operand order in descriptor" (rejects swapped)
  check "changed operand cannot reuse descriptor" (rejects (tree (const (T.SVar "other"))))
  check "member identity in descriptor" (not (present (G.relativePrepared original [("other", T.Nothing, lowered)] [] [])))
  check "metadata budget fallback" (G.compactOrigin original "fallback" "" (replicate 140 "") (replicate 110 "") == "fallback")

hashChecks = do
  let fields ns o l ms =
        W.VNode
          421
          [ W.VText "prepared-declarations-1",
            A.toList W.VText ns,
            W.VText o,
            W.VText l,
            A.toList W.VText ms
          ]
      answer action = do
        v <- try action :: IO (Either SomeException (T.Either B.String B.String))
        pure (case v of Left e -> displayException e; Right _ -> "success")
      ns = ["λ", "0:"]
      ms = ["", "λ"]
  a <- G.hashPrepared ns "\0" "😀" ms
  b <- G.hashRebuiltValue (fields ns "\0" "😀" ms)
  check "typed and generic Prepared hashes" (case (a, b) of (T.Right x, T.Right y) -> x == y; _ -> False)
  let names = [errorWithoutStackTrace "bad prepared name"]
      original = errorWithoutStackTrace "bad original syntax"
  typedError <- answer (G.hashPrepared names original "" [])
  wireError <- answer (G.hashRebuiltValue (fields names original "" []))
  check "Prepared input error precedence" (typedError == "bad prepared name" && typedError == wireError)

-- PR-TC-B2c exact retention boundaries, projection symmetry, bottom-order laziness,
-- prefix/UTF-8/F6 first-use isolation, and 3-way hash dispatch controls.
b2cRetentionAndFramingChecks = do
  let seed = member (T.SIntLit 99)
      -- 1. Three hand-calculated exact boundary pairs for PreparedCache.member:
      --    (a) 28 vs 29 layers of SSourceDefinition -> depth 32 vs 33
      wrapDef n = foldr (\_ acc -> T.SSourceDefinition acc) (T.SIntLit 0) [1 .. n :: Int]
      (d32a, d32b, d32c) = G.preparedSyntax T.Nothing seed (member (wrapDef 28))
      (d33a, d33b, d33c) = G.preparedSyntax T.Nothing seed (member (wrapDef 29))
  check "exact depth 32 retained" (d32a == encoded seed && d32b == encoded (member (wrapDef 28)) && present d32c)
  check "exact depth 33 rejected" (d33a == encoded seed && d33b == encoded (member (wrapDef 29)) && not (present d33c))
  --    (b) SWanted "D" with 247 vs 248 candidates -> 256 vs 257 nodes (both projected=False and projected=True)
  let mkWanted n = member (T.SWanted "D" (replicate n (T.GivenEvidence, "g")))
      (n256a, n256b, n256c) = G.preparedSyntax T.Nothing seed (mkWanted 247)
      (n257a, n257b, n257c) = G.preparedSyntax T.Nothing seed (mkWanted 248)
      (_, _, n256p) = G.preparedSyntaxReading True T.Nothing seed (mkWanted 247)
      (_, _, n257p) = G.preparedSyntaxReading True T.Nothing seed (mkWanted 248)
  check "exact 256 nodes with SWanted retained" (n256a == encoded seed && n256b == encoded (mkWanted 247) && present n256c && present n256p)
  check "exact 257 nodes with SWanted rejected" (n257a == encoded seed && n257b == encoded (mkWanted 248) && not (present n257c) && not (present n257p))
  --    (c) SStringLit with 16360 vs 16361 scalars -> 16384 vs 16385 total scalars (ASCII and 4-byte UTF-8)
  forM_ [('x', "ascii"), ('😀', "utf8")] $ \(ch, tag) -> do
    let sOk = member (T.SStringLit (B.literal (replicate 16360 ch)))
        sBad = member (T.SStringLit (B.literal (replicate 16361 ch)))
        (a1, b1, c1) = G.preparedSyntax T.Nothing seed sOk
        (a2, b2, c2) = G.preparedSyntax T.Nothing seed sBad
    check ("exact 16384 scalars retained (" ++ tag ++ ")") (a1 == encoded seed && b1 == encoded sOk && present c1)
    check ("exact 16385 scalars rejected (" ++ tag ++ ")") (a2 == encoded seed && b2 == encoded sBad && not (present c2))
  -- 2. Projection two-way semantics & public smallPreparedKey contract:
  let validEnv = T.CandidateEnvironment (T.ModuleScope (V.fromInt 0)) [(T.InstanceEvidence, T.DeclRef (V.fromInt 0) "d0")]
      scopedExpr = member (T.SWantedScope "D" validEnv)
      refsExpr = member (T.SWantedRefs "D" [(T.InstanceEvidence, T.DeclRef (V.fromInt 0) "d0")])
      (_, _, scopedUnproj) = G.preparedSyntaxReading False T.Nothing seed scopedExpr
      (_, _, scopedProj) = G.preparedSyntaxReading True T.Nothing seed scopedExpr
      (_, _, refsUnproj) = G.preparedSyntaxReading False T.Nothing seed refsExpr
      (_, _, refsProj) = G.preparedSyntaxReading True T.Nothing seed refsExpr
  check "valid SWantedScope retained unprojected and rejected projected" (present scopedUnproj && not (present scopedProj))
  check "ordinary SWantedRefs retained both unprojected and projected" (present refsUnproj && present refsProj)
  check "public smallPreparedKey rejects both KeyScope and KeyOwnedScope"
    (not (G.smallPreparedKey (Q.KeyScope [])) && not (G.smallPreparedKey (Q.KeyOwnedScope (T.ModuleScope (V.fromInt 0)) [] [])))
  -- Empty KeyFields at exact depth 32 is valid; at depth 33 is invalid.
  let emptyAtDepth d = foldr (\_ acc -> Q.KeyFields [acc]) (Q.KeyFields []) [1 .. d - 1 :: Int]
  check "empty KeyFields at depth 32/33" (G.smallPreparedKey (emptyAtDepth 32) && not (G.smallPreparedKey (emptyAtDepth 33)))
  -- 3. Bottom-order laziness: demanding only 3rd cache component stops immediately on overflow without touching orig or rhs!
  let (_, _, lazyOver) =
        G.preparedSyntax
          T.Nothing
          (errorWithoutStackTrace "orig-must-not-force")
          (member (T.SApp (T.SStringLit (B.literal (replicate 16361 'x'))) (errorWithoutStackTrace "rhs-must-not-force")))
      (_, _, lazyOwned) =
        G.preparedSyntaxReading
          True
          T.Nothing
          (errorWithoutStackTrace "orig-must-not-force")
          (member (T.SApp (T.SWantedScope "D" validEnv) (errorWithoutStackTrace "rhs-must-not-force")))
  check "cache projection short-circuits on scalar overflow without forcing orig/rhs" (not (present lazyOver))
  check "cache projection short-circuits on KeyOwnedScope without forcing orig/rhs" (not (present lazyOwned))
  -- compactOrigin laziness: does not force lowered when original is small; does not force fallback when compact succeeds.
  let compactNoLower = G.compactOrigin seed "fallback-small" (errorWithoutStackTrace "lowered-must-not-force") [] []
      loc = T.SourceSpan "pkg" "m" "a.hs" 1 2 3 4
      bigOrigin = member (foldr (\_ acc -> T.SApp (T.SCallSite "f" loc (T.SVar "x")) acc) (T.SIntLit 1) [1 .. 150 :: Int])
      compactNoFallback = G.compactOrigin bigOrigin (errorWithoutStackTrace "fallback-must-not-force") "" [] []
  check "compactOrigin small fallback ignores lowered" (compactNoLower == "fallback-small")
  check "compactOrigin hit ignores ordinary fallback" (P.stringLength compactNoFallback > 0 && compactNoFallback /= "fallback-small")
  -- 4. Prefix width table boundaries (0, 9, 10, 99, 100, 999, 1000, 2047, 2048), NUL, negative & maxBound limits:
  forM_ [0, 1, 9, 10, 99, 100, 999, 1000, 2047, 2048, 3000 :: Int] $ \n -> do
    let s = B.literal (if n == 0 then "" else '\0' : replicate (n - 1) 'a')
        k = Q.KeyFields [Q.KeyText s]
        expected = Separate.pack [s]
        bytes = P.stringUtf8Length expected
    check ("framed prefix boundary n=" ++ show n) (Q.renderKey M.empty k == expected && Q.preparedKeyField bytes k == expected)
    let spilled = Q.preparedKeyField (bytes - 1) k
        expectedF6 = P.concatString "F6" (Separate.pack [expected, ""])
    check ("zero-scope overflow F6 format n=" ++ show n) (spilled == expectedF6)
  -- Negative limit (-1 and minBound) and maxBound limit:
  let sampleKey = Q.KeyFields [Q.KeyText "hello", Q.KeyText "界\0😀"]
      sampleInline = Separate.pack ["hello", "界\0😀"]
      sampleF6 = P.concatString "F6" (Separate.pack [sampleInline, ""])
  check "negative and minBound limits spill to F6"
    (Q.preparedKeyField (-1) sampleKey == sampleF6 && Q.preparedKeyField minBound sampleKey == sampleF6)
  check "frameKeyFast rejects negative limits directly even on empty KeyFields"
    (not (present (Q.frameKeyFast (-1) (Q.KeyFields []))) && not (present (Q.frameKeyFast minBound (Q.KeyFields []))) && present (Q.frameKeyFast 0 (Q.KeyFields [])))
  -- The first field is "6:member". Only its full admission demands the name.
  let partial = Q.memberKey Q.KeyScope (errorWithoutStackTrace "name", T.Nothing, T.SIntLit 1)
      admits limit = present (Q.frameKeyFast limit partial)
  check "short member header leaves name lazy" (not (admits 0) && not (admits 7))
  atName <- try (evaluate (admits 8)) :: IO (Either SomeException Bool)
  check "exact member header demands name" (either displayException show atName == "name")
  check "maxBound limit admits normally without overflow"
    (Q.preparedKeyField maxBound sampleKey == sampleInline && Q.preparedKeyField (maxBound - 1) sampleKey == sampleInline)
  -- 4b. P1 regression: F6 spill preserves exact first-error precedence for KeyScope and KeyOwnedScope
  -- across negative (-1), zero (0), and exhausted-budget (3) limits.
  let firstErrorOf value = do
        r <- try (evaluate value) :: IO (Either SomeException B.String)
        pure (case r of Left e -> displayException e; Right _ -> "success")
      badScopeKey =
        Q.KeyFields
          [ Q.KeyText "x",
            Q.KeyText "",
            Q.KeyScope [(T.GivenEvidence, errorWithoutStackTrace "scope")],
            errorWithoutStackTrace "tail"
          ]
      badOwnedScopeKey =
        Q.KeyFields
          [ Q.KeyText "x",
            Q.KeyText "",
            Q.KeyOwnedScope (T.ModuleScope (V.fromInt 0)) [] [(T.GivenEvidence, errorWithoutStackTrace "scope")],
            errorWithoutStackTrace "tail"
          ]
      badOwnedGivensKey =
        Q.KeyFields
          [ Q.KeyText "x",
            Q.KeyText "",
            Q.KeyOwnedScope (T.ModuleScope (V.fromInt 0)) [errorWithoutStackTrace "scope"] [],
            errorWithoutStackTrace "tail"
          ]
  forM_ [(-1 :: P.Int), 0, 3] $ \lim -> do
    eScope <- firstErrorOf (Q.preparedKeyField lim badScopeKey)
    eOwnedBase <- firstErrorOf (Q.preparedKeyField lim badOwnedScopeKey)
    eOwnedGivens <- firstErrorOf (Q.preparedKeyField lim badOwnedGivensKey)
    check ("F6 spill KeyScope first-error precedence limit=" ++ show lim) (eScope == "scope")
    check ("F6 spill KeyOwnedScope base first-error precedence limit=" ++ show lim) (eOwnedBase == "scope")
    check ("F6 spill KeyOwnedScope givens first-error precedence limit=" ++ show lim) (eOwnedGivens == "scope")
  -- 5. F6 first-use scope numbering vs pooledSourceKey sorted numbering (reverse of sorted order!):
  let scopeHi = [(T.InstanceEvidence, "z")]
      scopeLo = [(T.GivenEvidence, "a")]
      revKey = Q.KeyFields [Q.KeyScope scopeHi, Q.KeyScope scopeLo, Q.KeyScope scopeHi]
      rowHi = Separate.pack [Q.encodeCandidate (T.InstanceEvidence, "z")]
      rowLo = Separate.pack [Q.encodeCandidate (T.GivenEvidence, "a")]
      expectedF6Rev = P.concatString "F6" (Separate.pack [Separate.pack ["0", "1", "0"], Separate.pack [rowHi, rowLo]])
      expectedSorted = Separate.pack [Separate.pack ["1", "0", "1"], Separate.pack [rowLo, rowHi]]
  check "F6 preserves strict first-use scope numbering" (Q.preparedKeyField 0 revKey == expectedF6Rev)
  check "pooledSourceKey preserves sorted scope numbering" (Q.pooledSourceKey [revKey] == expectedSorted)
  -- 6. Real production entry preparedInputForWithRegistry vs independent hashRebuiltValue across small and >253-member groups:
  let bigNames = [B.literal ("m" ++ show i) | i <- [0 .. 259 :: Int]]
      bigSymbols = D.symbolsWithKeys [(nm, P.concatString "k:" nm, False) | nm <- bigNames]
      bigIds = [V.fromInt i | i <- [0 .. 259 :: P.Int]]
      smallSymbols = D.symbolsWithKeys [("entry", "k:entry", False)]
      mkSlots syms ids = S.GroupSlots (S.declarationScope syms ids [] []) ids [] []
      readTbl = Q.referenceTableReading (D.fileLastValueOccurrences True)
      mkPrep nms expr =
        let mems = [(nm, T.Nothing, expr) | nm <- nms]
            metas = [(nm, [], False) | nm <- nms]
         in S.PreparedGroup mems mems [] M.empty metas T.Nothing []
      sess0 = QG.Session QG.MemoryStore "cfg" "" M.empty M.empty M.empty
      wireTree ns o l ms =
        W.VNode 421 [W.VText "prepared-declarations-1", A.toList W.VText ns, W.VText o, W.VText l, A.toList W.VText ms]
  forM_ [(smallSymbols, [V.fromInt 0], ["entry"], "small"), (bigSymbols, bigIds, bigNames, "rebuilt-260members")] $ \(syms, ids, nms, label) -> do
    let slots = mkSlots syms ids
        p = mkPrep nms (T.SApp (T.SVar "f") (T.SIntLit 7))
    resProd <- G.preparedInputForWithRegistry T.Nothing True readTbl T.Nothing slots p sess0
    resRef <- fst (G.preparedReadingWithRegistry T.Nothing True readTbl (\ns o l ms -> G.hashRebuiltValue (wireTree ns o l ms)) T.Nothing slots p)
    case (resProd, resRef) of
      (T.Right ((node, _), _), T.Right refDigest) ->
        check ("production preparedInputForWithRegistry matches independent hashRebuiltValue (" ++ label ++ ")") (QG.nodeHash node == refDigest)
      _ -> error ("prod/ref hash failed on " ++ label)
  -- 7. Oversized chunked boundary: requires BOTH > 4,194,304 scalars AND > 16,777,216 bytes!
  let asciiBlock = B.literal (replicate 4096 'a')
      ascii4MPlus1 = P.concatString (P.concatStringList (replicate 1024 asciiBlock)) "a" -- 4,194,305 scalars, 4,194,305 bytes (<= 16 MiB)
      utf8Block = B.literal (replicate 4096 '😀')
      utf8_4M = P.concatStringList (replicate 1024 utf8Block) -- 4,194,304 scalars, 16,777,216 bytes (exact boundary!)
      utf8_4MPlus1 = P.concatString utf8_4M "😀" -- 4,194,305 scalars AND 16,777,220 bytes (> 16 MiB -> chunked!)
  hAsciiDirect <- G.hashPrepared ["entry"] "" ascii4MPlus1 []
  hAsciiRebuilt <- G.hashRebuiltValue (G.preparedTree ["entry"] "" ascii4MPlus1 [])
  check ">4M scalars but <=16MiB bytes uses hashRebuiltValue"
    (case (hAsciiDirect, hAsciiRebuilt) of (T.Right x, T.Right y) -> x == y; _ -> False)
  hUtf8Exact <- G.hashPrepared ["entry"] "" utf8_4M []
  hUtf8ExactRebuilt <- G.hashRebuiltValue (G.preparedTree ["entry"] "" utf8_4M [])
  check "exact 4,194,304 scalars & 16,777,216 bytes uses hashRebuiltValue"
    (case (hUtf8Exact, hUtf8ExactRebuilt) of (T.Right x, T.Right y) -> x == y; _ -> False)
  hUtf8Chunked <- G.hashPrepared ["entry"] "" utf8_4MPlus1 []
  hUtf8Chunked2 <- G.hashPrepared ["entry"] "" (P.concatString utf8_4M "λ") []
  check ">4,194,304 scalars AND >16,777,216 bytes uses chunked path and distinguishes tail"
    (case (hUtf8Chunked, hUtf8Chunked2) of (T.Right x, T.Right y) -> x /= y; _ -> False)

admitted (T.Left err) = fail (B.unpack err)
admitted (T.Right x) = pure x

-- Same-class direct givens have identical dependency sets. Replay a
-- checked declaration with the old authority against a new ordered
-- inventory and compare the actual evidence with the plain resolver.
classReplay = do
  let owner = AO.Owner "pkg" "Origin"
      labels = ["A","B","C","D"]
      table = M.fromList P.compareString [(n,AO.Exposed (AO.Key "pkg" (F.Entity "Origin" n F.Class))) | n <- labels]
      decl n = T.DataDecl n [] [T.ConstructorDecl (P.concatString "Mk" n) []]
      declarations = map decl labels
      a = T.XCon "A" []
      b = T.XCon "B" []
      c = T.XCon "C" []
      d = T.XCon "D" []
      g1 = (T.GivenEvidence,1,"g1",a)
      g2 = (T.GivenEvidence,2,"g2",a)
      other = (T.InstanceEvidence,3,"other",b)
      same = (T.InstanceEvidence,4,"same",a)
      projection = (T.SuperclassEvidence,5,"project",T.XArrow a c)
      next = (T.SuperclassEvidence,6,"next",T.XArrow c d)
      opaque = (T.InstanceEvidence,7,"opaque",T.XBot)
      key = C.groupKey ["member"]
      symbol (_,i,n,_) = (n,B.literal ("k" ++ show i),False)
      universe = [g1,g2,other,same,projection,next,opaque]
      symbols = D.symbolsWithKeys (("member","key",False) : map symbol universe)
      scope = S.declarationScope symbols [V.fromInt 0] [] []
      slots rows = S.GroupSlots scope [V.fromInt 0] [] [V.fromInt i | (_,i,_,_) <- rows]
      syntax = [("member",T.Nothing,T.SIntLit 0)]
      root rows = T.Just (S.RootAuthority "member" [("slot","A","dictionary")] False [(r,n,t) | (r,_,n,t) <- rows] [])
      prepared rows = S.PreparedGroup syntax syntax [] M.empty [("member",[],False)] (root rows) []
      contracts rows = S.CheckedContracts scope (M.fromList S.compareDecl [(V.fromInt i,S.SourceContract t [] False) | (_,i,_,t) <- rows]) M.empty T.Nothing
      triples rows = [(r,T.XName i n,t) | (r,i,n,t) <- rows]
      step plan rows = do
        run <- C.begin plan table
        decision <- C.choose (T.Just run) T.NoFunDeps "ordinary" Set.empty (slots rows) (prepared rows) (contracts rows) declarations (error "unexpected syntax fallback") >>= admitted
        pure (run,decision)
      ident fragment = case O.body fragment of
        T.XLet _ (T.XVarTerm (T.XName i n)) _ -> (i,B.unpack n)
        _ -> error "wrong evidence term"
  env <- admitted (O.environment declarations)
  let solve run rows = do
        let (q,answer) = case run of
              T.Nothing -> (C.noQueries, E.indexedResolver (O.dataEnvironment env) M.empty (triples rows) a)
              T.Just _ -> G.observeIndexed run (O.dataEnvironment env) M.empty (triples rows) C.noQueries a
        case answer of
          T.Left err -> fail (B.unpack (E.evidenceFailureMessage err))
          T.Right term@(T.XVarTerm ref) -> do
            fragment <- admitted (O.check env [(ref,a)] (T.XLet (T.XName 99 "member") term (T.XConstructor "()" [])))
            admitted (O.audit fragment)
            pure (q,fragment)
          _ -> fail "unexpected evidence"
      initial rows = do
        (run,C.Infer proof) <- step C.Fresh rows
        (q,fragment) <- solve (T.Just run) rows
        (pin,reads,pins) <- C.sealQueries table proof q
        let trace = C.Trace owner ["member"] pin False reads [] pins
            flags = [("member",False,[],AG.Program owner)]
            slot = C.Slot trace fragment flags
        pure (C.Edit Set.empty (M.singleton key slot) [] False,reads,pins)
      transition label before after hit expected = do
        (plan,C.Queries names wildcard,pins) <- initial before
        (run,choice) <- step plan after
        (_,fresh) <- solve T.Nothing after
        (used,result) <- case choice of
          C.Infer _ -> do
            (_,current) <- solve (T.Just run) after
            pure (False,current)
          C.Reuse _ old _ _ _ _ -> pure (True,old)
          _ -> fail label
        check label (hit == used && ident result == expected && ident result == ident fresh && P.eqString (O.fingerprint result) (O.fingerprint fresh))
        check label (not wildcard && Set.member P.compareString "A" names && length pins == fromIntegral (Set.size names))
  transition "same" [g1,g2] [g1,g2] True (1,"g1")
  transition "swap" [g1,g2] [g2,g1] False (2,"g2")
  transition "drop first" [g1,g2] [g2] False (2,"g2")
  transition "insert first" [g2] [g1,g2] False (1,"g1")
  transition "unrelated suffix" [g1,g2] [g1,g2,other] True (1,"g1")
  transition "shifted evidence" [g1,g2] [other,g1,g2] False (1,"g1")
  transition "first instance" [g1,g2] [g1,g2,same] False (1,"g1")
  transition "first selector" [g1,g2] [g1,g2,projection] False (1,"g1")
  transition "next selector" [g1,g2,projection] [g1,g2,projection,next] False (1,"g1")
  (plan,_,_) <- initial [g1,g2]
  (_,C.Infer changed) <- step plan [g1,g2,opaque]
  (_,C.Queries _ wide,_) <- C.sealQueries table changed C.noQueries
  check "new opaque row" wide
  -- A limit observed before rejection cannot disappear on the ordinary path.
  run <- C.begin C.Fresh table
  C.mark (T.Just run) "trial"
  _ <- G.rejectedDirectStep (T.Just run) True "dictionary closure limit exceeded: A"
  C.rejected (T.Just run)
  let C.Run _ state _ _ = run
  C.Progress _ (C.Count _ _ _ rejected) _ _ (C.Queries _ limited) <- P.stToIO (P.readSTArray state 0)
  check "rejected trial limit" (rejected == 1 && limited)

main = do
  classReplay
  transitions
  nestedFloats
  metadataChecks
  relativeChecks
  hashChecks
  b2cRetentionAndFramingChecks
  putStrLn "prepared cache checks passed"
