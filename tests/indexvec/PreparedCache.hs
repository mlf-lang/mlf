{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified Bootstrap.ArtifactStructure as A
import qualified Bootstrap.Bitstream as W
import qualified Bootstrap.CrateGraph as G
import qualified Bootstrap.CrateQuery as Q
import qualified Bootstrap.Dependency as D
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.Map as M
import qualified Bootstrap.SourceInference as S
import qualified Bootstrap.Types as T
import Control.Exception (SomeException, displayException, try)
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

main = do
  transitions
  nestedFloats
  metadataChecks
  relativeChecks
  hashChecks
  putStrLn "prepared cache checks passed"
