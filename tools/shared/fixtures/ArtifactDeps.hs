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

import qualified Bootstrap.ArtifactDeps as D
import qualified Bootstrap.ArtifactOwners as O
import Bootstrap.ArtifactReader (checked, require)
import qualified Bootstrap.ArtifactTypes as AT
import qualified Bootstrap.BinaryCodec as W
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.Module as F
import qualified Bootstrap.Std as L
import Bootstrap.Types
import MLF.Primitive

owner = O.Owner "p" "M"

key = O.Key "p" (F.Entity "M" "x" F.Value)

link = O.Exposed key

facet = D.Observed D.Scheme "Int" True ""

use = D.Use link facet

candidate = D.Candidate D.Dictionary link "eq" True True

record group probes uses sites =
  D.DepSet (D.Guard owner "v" "s" group) D.KeepRaw probes uses sites (D.Relay "r") (D.Emission "e")

simple group = record group [] [] []

probe = D.Probe 0 D.Ordinary F.Terms "x" (D.Hit key facet)

miss = D.Probe 1 D.Implicit F.Terms "y" D.Miss

site = D.Site "a" "δ" ["g"] [candidate] (D.Chosen 0)

sample = record "a" [probe, miss] [use] [site]

need :: forall a. Either String a -> IO a
need = L.either panic ioReturn

expectLeft :: forall a. String -> Either String a -> IO ()
expectLeft message value = case value of
  Left why -> require (eqString message why) why
  Right _ -> panic message

reject :: forall a. String -> Either String a -> IO ()
reject why value = case value of
  Left _ -> ioReturn ()
  Right _ -> panic why

snapshot = D.Snapshot D.Admitted D.ValidSelectors D.Coherent

decision :: D.Decision -> Int
decision result = case result of
  D.Green D.SamePorts D.SameOutput -> 0
  D.Green D.RefreshPorts D.Repack -> 1
  D.Red D.LookupChanged -> 2
  D.Red D.ContractChanged -> 3
  D.Red D.EvidenceChanged -> 4
  D.Red D.GuardChanged -> 5
  D.Red D.StaleRecord -> 6
  D.Red D.Inconsistent -> 7
  D.Red D.SelectorFailed -> 8
  D.Red D.AuthorityChanged -> 9
  D.Red D.NeedsAdaptation -> 10
  D.Red D.MissingProof -> 11
  _ -> panic "unexpected decision"

semantics :: IO ()
semantics = do
  let surface = O.Alias "x" key
      port = O.Shared link (O.Scheme XBot True)
      current s = D.compareDepSet sample (snapshot sample) s
      verify n d = require (decision d == n) "cutoff decision"
      edit n row = verify n (current (snapshot row))
      guard = D.Guard owner "v" "s" "a"
      adapted = D.DepSet guard D.AdaptedBody [probe] [use] [site] (D.Relay "r") (D.Emission "e")
  table <- need (O.assemble [O.Scope owner [] [surface]] [O.Block owner [port]])
  need (D.checkDemand table sample)
  reject "authority" (D.checkLinks table (O.Owner "q" "M") [use])
  reject "protection" (D.checkLinks table owner [D.Use link (D.Observed D.Scheme "Int" False "")])
  let stale = O.Exposed (O.Key "p" (F.Entity "M" "gone" F.Value))
      trace active = record "a" [] [] [D.Site "a" "v" [] [D.Candidate D.Derived stale "t" True active] D.Absent]
  need (D.checkDemand table (trace False))
  reject "active missing candidate" (D.checkDemand table (trace True))
  edit 0 sample
  edit 1 (D.DepSet guard D.KeepRaw [probe, miss] [use] [site] (D.Relay "n") (D.Emission "o"))
  edit 2 (record "a" [probe] [use] [site])
  edit 3 (record "a" [probe, miss] [D.Use link D.Identity] [site])
  edit 4 (record "a" [probe, miss] [use] [D.Site "a" "δ" ["g"] [candidate] (D.Given 0)])
  edit 5 (simple "b")
  verify 6 (D.compareDepSet (simple "b") (snapshot sample) (snapshot sample))
  verify 7 (current (D.Snapshot D.Denied D.InvalidSelectors D.Overlap sample))
  verify 8 (current (D.Snapshot D.Denied D.InvalidSelectors D.Coherent sample))
  verify 9 (current (D.Snapshot D.Denied D.ValidSelectors D.Coherent sample))
  edit 10 adapted
  verify 11 (current (D.Snapshot D.Incomplete D.ValidSelectors D.Coherent sample))
  case D.retain adapted of
    D.DepSet _ D.AdaptedBody [] [] [] _ _ -> ioReturn ()
    _ -> panic "reused adapted body"

produce :: [D.DepSet] -> IO (Either String (Maybe (D.DepSet, [D.DepSet])))
produce rows = case rows of
  [] -> ioReturn (Right Nothing)
  x : xs -> ioReturn (Right (Just (x, xs)))

count :: Int -> D.DepSet -> Either String Int
count n _ = Right (n + 1)

-- A producer that completes immediately could otherwise replace a
-- destination before cleanup reports that the path was relative.
invalidPath budget path = do
  called <- newByteArray 1 0
  let next _ = do
        writeByteArray called 0 1
        ioReturn (Right Nothing)
  result <- D.writeStream budget 1024 path next ()
  seen <- readByteArray called 0
  require (seen == 0) "producer called for invalid output"
  expectLeft "DP output path" result

siteLimits = do
  -- The site consumes one cell, leaving two for both nested vectors.
  -- A strict fold over the entire spine would force the panic tails.
  budget <- need (D.start (W.Limits 65536 3 4096 65536 20 20 100 65536) 65536)
  let encodeSite gs cs = D.encode budget (record "a" [] [] [D.Site "a" "ctx" gs cs D.Absent])
      over = expectLeft "DP order, selection or count"
  _ <- encodeSite ["g"] [candidate] >>= need
  _ <- encodeSite ["g", "h"] [] >>= need
  encodeSite ("g" : "h" : "i" : panic "past givens") (panic "after givens") >>= over
  encodeSite ["g"] (candidate : candidate : panic "past candidates") >>= over
  putStrLn "PASS site limits"

controls path budget = do
  semantics
  let a = simple "a"
      b = simple "b"
      bad row = D.encode budget row >>= reject "invalid block"
      write limit xs = D.writeStream budget limit path produce xs
      failAfter first = if first then ioReturn (Right (Just (a, False))) else ioReturn (Left "stopped")
      throwAfter first = if first then ioReturn (Right (Just (a, False))) else ioError (userError (textToChars "IO stopped"))
  reject "negative bytes" (D.start W.defaultLimits (0 - 1))
  reject "invalid limits" (D.start (W.Limits 65536 1 20 19 20 20 100 65536) 65536)
  bad (simple "")
  bad (record "a" [miss, probe] [] [])
  bad (record "a" [probe, probe] [] [])
  bad (record "a" [] [use, use] [])
  bad (record "a" [] [] [site, site])
  bad (record "a" [] [] [D.Site "a" "ctx" [] [candidate] (D.Chosen 1)])
  bad (record "a" [] [] [D.Site "a" "ctx" [] [D.Candidate D.Default link "d" False True] (D.Chosen 0)])
  bad (record "a" [] [D.Use (O.Restricted (O.MethodSelector key)) D.Identity] [])
  bad (record "a" [D.Probe 0 D.Ordinary F.Terms "x" (D.Multiple [key] 1)] [] [])
  bad (record "a" [] [] [D.Site "a" "ctx" ["g"] [] (D.Given 1)])
  D.encodeMany budget [b, a] >>= reject "batch order"
  (blocks, _) <- D.encodeMany budget [sample, b] >>= need
  (rows, _) <- D.decodeMany budget blocks >>= need
  case rows of
    [x, y] -> do
      require (decision (D.compareDepSet sample (snapshot sample) (snapshot x)) == 0) "rich block"
      require (decision (D.compareDepSet b (snapshot b) (snapshot y)) == 0) "plain block"
    _ -> panic "wrong block count"
  D.decodeMany budget (L.reverse blocks) >>= reject "decoded order"
  small <- need (D.start (W.Limits 65536 1 4096 65536 20 20 100 65536) 65536)
  D.encodeMany small [a, b] >>= reject "item budget"
  D.decodeMany small blocks >>= reject "item decode budget"
  _ <- write 1024 [] >>= need
  (zero, _) <- D.foldStream budget 1024 path count 0 >>= need
  require (zero == 0) "empty file"
  -- Two 4-byte lengths plus the fixed header and trailer. Neither frame
  -- can reset the other one's allowance. Spend the exact balance once.
  (x, _) <- D.encode budget sample >>= need
  (y, _) <- D.encode budget b >>= need
  size <- lengthByteArray x
  second <- lengthByteArray y
  exact <- need (D.start W.defaultLimits (96 + size + second))
  short <- need (D.start W.defaultLimits (95 + size + second))
  empty <- need (D.start W.defaultLimits 87)
  left <- D.writeStream exact size path produce rows >>= need
  (_, after) <- D.foldStream exact size path count 0 >>= need
  D.encode left b >>= reject "write charged full stream"
  D.encode after b >>= reject "read charged full stream"
  D.writeStream empty size path produce [] >>= reject "short header"
  D.writeStream short size path produce rows >>= reject "stream byte budget"
  D.foldStream short size path count 0 >>= reject "stream read budget"
  D.writeStream budget (size - 1) path produce rows >>= reject "short frame"
  D.foldStream budget (size - 1) path count 0 >>= reject "short read frame"
  D.writeStream budget 67108865 path produce [] >>= reject "excessive cap"
  D.foldStream budget 0 path count 0 >>= reject "zero cap"
  invalidPath budget ""
  invalidPath budget (concatString path "\0tail")
  (n, _) <- D.foldStream budget 1024 path count 0 >>= need
  require (n == 2) "read stream"
  D.foldStream small 1024 path count 0 >>= reject "read budget"
  D.foldStream budget 1 path count 0 >>= reject "read frame cap"
  D.foldStream budget 1024 path (\_ _ -> Left "stop") 0 >>= reject "reducer failure"
  write 1024 [a, a] >>= reject "duplicate slot"
  write 1024 [b, a] >>= reject "write order"
  write 1024 [a, simple ""] >>= reject "bad record"
  write 1 rows >>= reject "write frame cap"
  D.writeStream budget 1024 path failAfter True >>= expectLeft "stopped"
  D.writeStream budget 1024 path throwAfter True >>= expectLeft "IO stopped"
  D.writeStream small 1024 path produce [a, b] >>= reject "write budget"
  putStrLn "PASS controls"

badFiles budget n = do
  file <- getLine
  if eqString file ""
    then printInt n
    else do
      D.foldStream budget 1048576 file count 0 >>= reject file
      let more = n + 1
      seq more (badFiles budget more)

-- Produce only the next observation. A deferred fold or a non-tail call
-- per frame would build a long chain before the count is printed.
stress budget path = do
  let next i =
        if i == 8192
          then ioReturn (Right Nothing)
          else ioReturn (Right (Just (simple (showInt (1000000 + i)), i + 1)))
  _ <- D.writeStream budget 1024 path next 0 >>= need
  (n, _) <- D.foldStream budget 1024 path count 0 >>= need
  printInt n

copyBlocks budget path = do
  let next _ = do
        name <- getLine
        if eqString name ""
          then ioReturn (Right Nothing)
          else do
            bytes <- checked (readByteFileOrError name 1048576)
            (row, _) <- D.decode budget bytes >>= need
            ioReturn (Right (Just (row, ())))
  _ <- D.writeStream budget 1048576 path next () >>= need
  (n, _) <- D.foldStream budget 1048576 path count 0 >>= need
  printInt n

v2Hex :: String -> IO ByteArray
v2Hex s = D.hexToBytes32 s

shaBytes :: ByteArray -> IO String
shaBytes bs = do
  n <- lengthByteArray bs
  h <- checked sha256StartOrError
  err <- sha256FeedOrError h bs (0, n)
  require (eqString err "") err
  checked (sha256FinishOrError h)

checkDigestTypes :: IO ()
checkDigestTypes = do
  let tv0 = XTyVar 1
      tInt = XCon "Int" []
      tBool = XCon "Bool" []
      tPoly = XForall tv0 XBot (XArrow (XVar tv0) (XCon "List" [XVar tv0]))
      samples =
        [ [],
          [tInt],
          [tInt, XArrow tInt tBool, tPoly]
        ]
      checkOne xs = do
        b0 <- need (AT.start W.defaultLimits 1048576)
        (raw, b1) <- AT.encode b0 xs >>= need
        expected <- shaBytes raw
        (got, b2) <- AT.digestTypes b0 xs >>= need
        require (eqString expected got && AT.sameBudget b1 b2) "AT.digestTypes parity"
      go ys = case ys of
        [] -> ioReturn ()
        y : rest -> do
          checkOne y
          go rest
  go samples
  tiny <- need (AT.start W.defaultLimits 4)
  AT.encode tiny [tPoly] >>= reject "AT.encode tiny"
  AT.digestTypes tiny [tPoly] >>= reject "AT.digestTypes tiny"

v2RichExpectedSymbols :: [(O.Owner, O.Symbol)]
v2RichExpectedSymbols =
  let ownLocal = O.Owner "test-v2/1.0/library" "Main"
      ownExt = O.Owner "ext/1.0/library" "Ext"
      ownPrim = O.Owner "mlf-prelude/0.3.0/library" "MLF.Primitive"
      ownPrelude = O.Owner "mlf-prelude/0.3.0/library" "Prelude"
      kVal = O.Key "test-v2/1.0/library" (F.Entity "Main" "foo" F.Value)
      kMeth = O.Key "test-v2/1.0/library" (F.Entity "Main" "eq" (F.Method "Eq"))
      kCls = O.Key "ext/1.0/library" (F.Entity "Ext" "Eq" F.Class)
      kLay = O.Key "ext/1.0/library" (F.Entity "Ext" "Box" F.Datatype)
      kWrap = O.Key "ext/1.0/library" (F.Entity "Ext" "MkBox" (F.Constructor "Box"))
      kDef = O.Key "ext/1.0/library" (F.Entity "Ext" "neq" (F.Method "Eq"))
      kField = O.Key "ext/1.0/library" (F.Entity "Ext" "unBox" (F.FieldSelector "Box"))
      kExtInt = O.Key "ext/1.0/library" (F.Entity "Ext" "Int" F.BuiltinType)
      kExtPrim = O.Key "ext/1.0/library" (F.Entity "Ext" "addInt" (F.Primitive PAddInt))
      kExtBool = O.Key "ext/1.0/library" (F.Entity "Ext" "True" (F.Boolean True))
      kPreInt = O.Key "mlf-prelude/0.3.0/library" (F.Entity "Prelude" "Int" F.BuiltinType)
      kPreTrue = O.Key "mlf-prelude/0.3.0/library" (F.Entity "Prelude" "True" (F.Boolean True))
      kPreFalse = O.Key "mlf-prelude/0.3.0/library" (F.Entity "Prelude" "False" (F.Boolean False))
      kPreAdd = O.Key "mlf-prelude/0.3.0/library" (F.Entity "Prelude" "addInt" (F.Primitive PAddInt))
      kCallStack = O.Key "mlf-prelude/0.3.0/library" (F.Entity "MLF.Primitive" "CallStack" F.BuiltinType)
      kHasCallStack = O.Key "mlf-prelude/0.3.0/library" (F.Entity "MLF.Primitive" "HasCallStack" F.ManagedConstraint)
      kCallStackVal = O.Key "mlf-prelude/0.3.0/library" (F.Entity "MLF.Primitive" "callStack" F.Value)
      kPreIntVal = O.Key "mlf-prelude/0.3.0/library" (F.Entity "Prelude" "Int" F.Value)
   in [ (ownLocal, O.Exposed kVal),
        (ownLocal, O.Restricted (O.MethodSelector kMeth)),
        (ownExt, O.Exposed kCls),
        (ownExt, O.Restricted (O.Layout kLay)),
        (ownExt, O.Restricted (O.Wrapper kWrap)),
        (ownExt, O.Restricted (O.DefaultMethod kDef)),
        (ownExt, O.Restricted (O.Superclass kCls 2)),
        (ownExt, O.Restricted (O.Superclass kCls 4611686018427387903)),
        (ownExt, O.Restricted (O.Dictionary ownExt "Eq Int")),
        (ownExt, O.Exposed kField),
        (ownExt, O.Exposed kExtInt),
        (ownExt, O.Exposed kExtPrim),
        (ownExt, O.Exposed kExtBool),
        (ownPrim, O.Exposed kPreInt),
        (ownPrim, O.Exposed kPreTrue),
        (ownPrim, O.Exposed kPreFalse),
        (ownPrim, O.Exposed kPreAdd),
        (ownPrim, O.Exposed kCallStack),
        (ownPrim, O.Exposed kHasCallStack),
        (ownPrim, O.Exposed kCallStackVal),
        (ownPrelude, O.Exposed kPreIntVal)
      ]

v2WriteRich :: D.Budget -> String -> IO (Either String ((), Int, D.Budget))
v2WriteRich budget path = do
  d0 <- v2Hex "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
  d1 <- v2Hex "fedcba9876543210fedcba9876543210fedcba9876543210fedcba9876543210"
  d2 <- v2Hex "1111111111111111222222222222222233333333333333334444444444444444"
  let hdr = D.StreamHeaderV2 "test-v2/1.0/library" d0 d1 d2 1
      ownLocal = O.Owner "test-v2/1.0/library" "Main"
      ownExt = O.Owner "ext/1.0/library" "Ext"
      ownPrim = O.Owner "mlf-prelude/0.3.0/library" "MLF.Primitive"
      ownPrelude = O.Owner "mlf-prelude/0.3.0/library" "Prelude"
      kVal = O.Key "test-v2/1.0/library" (F.Entity "Main" "foo" F.Value)
      kMeth = O.Key "test-v2/1.0/library" (F.Entity "Main" "eq" (F.Method "Eq"))
      kCls = O.Key "ext/1.0/library" (F.Entity "Ext" "Eq" F.Class)
      kLay = O.Key "ext/1.0/library" (F.Entity "Ext" "Box" F.Datatype)
      kWrap = O.Key "ext/1.0/library" (F.Entity "Ext" "MkBox" (F.Constructor "Box"))
      kDef = O.Key "ext/1.0/library" (F.Entity "Ext" "neq" (F.Method "Eq"))
      kField = O.Key "ext/1.0/library" (F.Entity "Ext" "unBox" (F.FieldSelector "Box"))
      kExtInt = O.Key "ext/1.0/library" (F.Entity "Ext" "Int" F.BuiltinType)
      kExtPrim = O.Key "ext/1.0/library" (F.Entity "Ext" "addInt" (F.Primitive PAddInt))
      kExtBool = O.Key "ext/1.0/library" (F.Entity "Ext" "True" (F.Boolean True))
      kPreInt = O.Key "mlf-prelude/0.3.0/library" (F.Entity "Prelude" "Int" F.BuiltinType)
      kPreTrue = O.Key "mlf-prelude/0.3.0/library" (F.Entity "Prelude" "True" (F.Boolean True))
      kPreFalse = O.Key "mlf-prelude/0.3.0/library" (F.Entity "Prelude" "False" (F.Boolean False))
      kPreAdd = O.Key "mlf-prelude/0.3.0/library" (F.Entity "Prelude" "addInt" (F.Primitive PAddInt))
      kCallStack = O.Key "mlf-prelude/0.3.0/library" (F.Entity "MLF.Primitive" "CallStack" F.BuiltinType)
      kHasCallStack = O.Key "mlf-prelude/0.3.0/library" (F.Entity "MLF.Primitive" "HasCallStack" F.ManagedConstraint)
      kCallStackVal = O.Key "mlf-prelude/0.3.0/library" (F.Entity "MLF.Primitive" "callStack" F.Value)
      kPreIntVal = O.Key "mlf-prelude/0.3.0/library" (F.Entity "Prelude" "Int" F.Value)
  D.withStreamWriterV2
    budget
    path
    hdr
    ( \w -> do
        oLocal <- D.writeOwnerV2 w ownLocal (Just d0)
        oExt <- D.writeOwnerV2 w ownExt Nothing
        oPrim <- D.writeOwnerV2 w ownPrim Nothing
        oPrelude <- D.writeOwnerV2 w ownPrelude Nothing
        sVal <- D.writeSymbolV2 w oLocal (O.Exposed kVal)
        sMeth <- D.writeSymbolV2 w oLocal (O.Restricted (O.MethodSelector kMeth))
        sCls <- D.writeSymbolV2 w oExt (O.Exposed kCls)
        sLay <- D.writeSymbolV2 w oExt (O.Restricted (O.Layout kLay))
        sWrap <- D.writeSymbolV2 w oExt (O.Restricted (O.Wrapper kWrap))
        sDef <- D.writeSymbolV2 w oExt (O.Restricted (O.DefaultMethod kDef))
        sSup <- D.writeSymbolV2 w oExt (O.Restricted (O.Superclass kCls 2))
        _ <- D.writeSymbolV2 w oExt (O.Restricted (O.Superclass kCls 4611686018427387903))
        sDict <- D.writeSymbolV2 w oExt (O.Restricted (O.Dictionary ownExt "Eq Int"))
        _ <- D.writeSymbolV2 w oExt (O.Exposed kField)
        _ <- D.writeSymbolV2 w oExt (O.Exposed kExtInt)
        _ <- D.writeSymbolV2 w oExt (O.Exposed kExtPrim)
        _ <- D.writeSymbolV2 w oExt (O.Exposed kExtBool)
        _ <- D.writeSymbolV2 w oPrim (O.Exposed kPreInt)
        _ <- D.writeSymbolV2 w oPrim (O.Exposed kPreTrue)
        _ <- D.writeSymbolV2 w oPrim (O.Exposed kPreFalse)
        _ <- D.writeSymbolV2 w oPrim (O.Exposed kPreAdd)
        _ <- D.writeSymbolV2 w oPrim (O.Exposed kCallStack)
        _ <- D.writeSymbolV2 w oPrim (O.Exposed kHasCallStack)
        _ <- D.writeSymbolV2 w oPrim (O.Exposed kCallStackVal)
        _ <- D.writeSymbolV2 w oPrelude (O.Exposed kPreIntVal)
        fId <- D.writeFacetV2 w D.IdentityV2
        fProj <- D.writeFacetV2 w (D.ObservedV2 D.Projection d1 True "Eq")
        fScheme <- D.writeFacetV2 w (D.ObservedV2 D.Scheme d2 False "")
        sc0 <-
          D.writeScopeV2
            w
            ( D.ScopePlanV2
                oLocal
                5
                [ D.ScopeImportV2 "Ext" False "" Everything,
                  D.ScopeImportV2 "Ext" True "E" (Only [ExportValue "x", ExportType "Box" Abstract, ExportType "Eq" AllMembers, ExportType "Rec" (Members ["f1", "f2"]), ExportModule "Sub"]),
                  D.ScopeImportV2 "Prelude" False "" (Hiding [ExportValue "foo"])
                ]
                [(F.Terms, "foo", sVal), (F.Types, "Eq", sCls)]
                [(F.Terms, "localShadow")]
            )
        ci0 <- D.writeClassInstV2 w (D.ClassInstV2 oLocal sCls d2)
        D.writeGroupV2
          w
          ( D.GroupV2
              oLocal
              (sc0 + 1)
              D.KeepRawV2
              False
              (Just d1)
              ["foo", "bar"]
              [ D.ProbeV2 sc0 D.Ordinary F.Terms "missing" D.MissV2,
                D.ProbeV2 sc0 D.Implicit F.Terms "localShadow" D.LocalShadowV2,
                D.ProbeV2 sc0 D.Fixity F.Terms "Ext.eq" (D.HitV2 sMeth fProj),
                D.ProbeV2 sc0 D.Export F.Types "dup" (D.MultipleV2 [sVal, sMeth, sVal] 2)
              ]
              [ D.UseV2 sMeth fProj,
                D.UseV2 sLay fId,
                D.UseV2 sWrap fScheme,
                D.UseV2 sDef fScheme,
                D.UseV2 sSup fId,
                D.UseV2 sDict fProj
              ]
              [ D.SiteV2 "foo#0" "Eq Int" ["g0"] [D.CandidateV2 D.Dictionary sDict "Eq Int" True True, D.CandidateV2 D.Derived sDef "Eq Def" True False] (D.Chosen 0),
                D.SiteV2 "foo#1" "Show Int" ["g0", "g1"] [] (D.Given 1),
                D.SiteV2 "foo#2" "Ord Int" [] [] D.Absent
              ]
              [ci0]
          )
        D.writeGroupV2
          w
          (D.GroupV2 oLocal 0 D.ModuleOnlyV2 True Nothing [] [] [] [] [])
    )

-- Run the same group checks over a file and its immutable snapshot,
-- including cross-window text, tight budgets and single-error inputs.
foldBothV2 ::
  D.Budget ->
  String ->
  (D.TablesV2 -> Int -> D.GroupV2 -> Either String Int) ->
  Int ->
  IO (Either String (D.StreamHeaderV2, D.TablesV2, Int, D.Budget))
foldBothV2 budget path step seed = do
  file <- D.foldStreamV2 budget path step seed
  bytes <- checked (readByteFileOrError path 268435456)
  snapshot <- D.foldSnapshotV2 budget bytes step seed
  case (file, snapshot) of
    (Left e, Left e2) -> require (eqString e e2) "v2 snapshot diagnostic"
    (Right (_, _, n, _), Right (_, _, m, _)) -> require (n == m) "v2 snapshot groups"
    _ -> panic "v2 snapshot result"
  ioReturn file

v2CheckRich :: D.Budget -> String -> IO D.Budget
v2CheckRich budget path = do
  d0 <- v2Hex "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
  d1 <- v2Hex "fedcba9876543210fedcba9876543210fedcba9876543210fedcba9876543210"
  d2 <- v2Hex "1111111111111111222222222222222233333333333333334444444444444444"
  let checkSyms :: Int -> IntMap O.Symbol -> [(O.Owner, O.Symbol)] -> Either String ()
      checkSyms idx syms xs = case xs of
        [] -> Right ()
        (expOwner, expSym) : rest -> case IM.lookup idx syms of
          Just gotSym -> do
            L.ensure (O.compareSymbol expSym gotSym == 0) "v2 symbol roundtrip identity"
            L.ensure (O.compareOwner expOwner (O.origin gotSym) == 0) "v2 symbol roundtrip origin"
            checkSyms (idx + 1) syms rest
          Nothing -> Left "v2 missing symbol"
      checkGrp (D.TablesV2 _ _ _ syms _ _ oC sC yC fC cC) n grp = do
        L.ensure (oC == 4 && sC == 1 && yC == 21 && fC == 3 && cC == 1) "v2 table counts"
        checkSyms 0 syms v2RichExpectedSymbols
        case (n, grp) of
          (0, D.GroupV2 0 1 D.KeepRawV2 False (Just _) ["foo", "bar"] prbs uses sites [0]) -> do
            L.ensure (L.length prbs == 4 && L.length uses == 6 && L.length sites == 3) "v2 grp0 lengths"
            Right (n + 1)
          (1, D.GroupV2 0 0 D.ModuleOnlyV2 True Nothing [] [] [] [] []) -> Right (n + 1)
          _ -> Left "v2 unexpected group"
  (D.StreamHeaderV2 pkg e r m fl, _, gCnt, remBudget) <- foldBothV2 budget path checkGrp 0 >>= need
  eOk <- byteArrayEqual e d0
  rOk <- byteArrayEqual r d1
  mOk <- byteArrayEqual m d2
  require (eqString pkg "test-v2/1.0/library" && eOk && rOk && mOk && fl == 1 && gCnt == 2) "v2 rich header"
  ioReturn remBudget

rep2Str :: Int -> String -> String
rep2Str n s = if n == 0 then s else rep2Str (n - 1) (concatString s s)

mkRepeatedList :: Int -> String -> [String] -> [String]
mkRepeatedList n item acc =
  if n == 0
    then acc
    else let next = n - 1 in seq next (mkRepeatedList next item (item : acc))

checkAllEq :: Int -> String -> [String] -> Bool
checkAllEq expected s xs = go 0 xs
  where
    go seen ys = case ys of
      [] -> seen == expected
      y : rest ->
        if eqString y s
          then let next = seen + 1 in seq next (go next rest)
          else False

v2Controls :: String -> D.Budget -> IO ()
v2Controls path budget = do
  checkDigestTypes
  d0 <- v2Hex "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
  hex0 <- D.bytes32ToHex d0
  require (eqString hex0 "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef") "v2 hex roundtrip"
  badHex <-
    catchIOError
      ( do
          _ <- D.hexToBytes32 "abcd"
          ioReturn False
      )
      (\_ -> ioReturn True)
  require badHex "v2 reject short hex"
  (_, writtenBytes, _) <- v2WriteRich budget path >>= need
  _ <- v2CheckRich budget path
  -- Exact tight byte budget (exact succeeds with 0 left; exact-1 fails on both writer and reader)
  exactB <- need (D.start W.defaultLimits writtenBytes)
  shortB <- need (D.start W.defaultLimits (writtenBytes - 1))
  (_, w2, leftW) <- v2WriteRich exactB path >>= need
  require (w2 == writtenBytes) "v2 exact write size"
  leftR <- v2CheckRich exactB path
  D.withStreamWriterV2 leftW path (D.StreamHeaderV2 "x" d0 d0 d0 0) (\_ -> ioReturn ()) >>= reject "v2 exhausted write budget"
  foldBothV2 leftR path (\_ n _ -> Right (n + 1)) 0 >>= reject "v2 exhausted read budget"
  v2WriteRich shortB path >>= reject "v2 short write byte budget"
  foldBothV2 shortB path (\_ n _ -> Right (n + 1)) 0 >>= reject "v2 short read byte budget"
  -- Exact tight item budget for rich stream (70 items total)
  let mkItems n = need (D.start (W.Limits 65536 n 4096 65536 n n 100 65536) 268435456)
  exactI <- mkItems 70
  shortI <- mkItems 69
  _ <- v2WriteRich exactI path >>= need
  _ <- v2CheckRich exactI path
  v2WriteRich shortI path >>= reject "v2 short write item budget"
  foldBothV2 shortI path (\_ n _ -> Right (n + 1)) 0 >>= reject "v2 short read item budget"
  -- Optional observations may be omitted only after a failed charge.
  let header = D.StreamHeaderV2 "p" d0 d0 d0 0
      emit w = D.writeOwnerV2 w (O.Owner "p" "M") (Just d0)
  one <- mkItems 1
  D.tryStreamWriterV2 one path header (\w -> emit w >>= \_ -> emit w) >>= expectLeft "DP v2 item budget"
  tiny <- need (D.start W.defaultLimits 172)
  D.tryStreamWriterV2 tiny path header emit >>= expectLeft "DP v2 byte budget"
  thrown <- catchIOError
    ( do
        _ <- D.tryStreamWriterV2 budget path header (\_ -> ioError (userError (textToChars "DP v2 byte budget")))
        ioReturn False
    )
    (\err -> ioReturn (eqString (textFromChars (ioeGetErrorString err)) "DP v2 byte budget"))
  require thrown "v2 producer error mistaken for exhaustion"
  _ <- v2CheckRich budget path
  -- Early-exit lazy spine & next-vector item budget assertions (P1-4)
  let ownP = O.Owner "p" "M"
      ownQ = O.Owner "q" "M"
      ownPrimP = O.Owner "p" "MLF.Primitive"
      ownPreP = O.Owner "p" "Prelude"
      symP = O.Exposed (O.Key "p" (F.Entity "M" "x" F.Value))
      symQ = O.Exposed (O.Key "q" (F.Entity "M" "y" F.Value))
      clsP = O.Key "p" (F.Entity "M" "C" F.Class)
  tiny4 <- mkItems 4
  D.withStreamWriterV2
    tiny4
    path
    (D.StreamHeaderV2 "p" d0 d0 d0 0)
    ( \w -> do
        o <- D.writeOwnerV2 w ownP (Just d0)
        D.writeGroupV2
          w
          ( D.GroupV2
              o
              0
              D.KeepRawV2
              False
              Nothing
              ("a" : "b" : "c" : panic "past v2 members")
              (panic "after v2 members")
              (panic "after v2 probes")
              (panic "after v2 uses")
              (panic "after v2 sites")
          )
    )
    >>= expectLeft "DP v2 item budget"
  D.withStreamWriterV2
    tiny4
    path
    (D.StreamHeaderV2 "p" d0 d0 d0 0)
    ( \w -> do
        o <- D.writeOwnerV2 w ownP (Just d0)
        let imp = D.ScopeImportV2 "E" False "" Everything
        _ <- D.writeScopeV2 w (D.ScopePlanV2 o 0 (imp : imp : imp : panic "past v2 imports") (panic "after v2 imports") (panic "after v2 exports"))
        ioReturn ()
    )
    >>= expectLeft "DP v2 item budget"
  tiny6 <- mkItems 6
  D.withStreamWriterV2
    tiny6
    path
    (D.StreamHeaderV2 "p" d0 d0 d0 0)
    ( \w -> do
        o <- D.writeOwnerV2 w ownP (Just d0)
        D.writeGroupV2
          w
          ( D.GroupV2
              o
              0
              D.KeepRawV2
              False
              Nothing
              ["x"]
              []
              []
              [D.SiteV2 "k" "c" ("g1" : "g2" : "g3" : panic "past v2 givens") (panic "after v2 givens") (panic "after v2 cands")]
              (panic "after v2 sites")
          )
    )
    >>= expectLeft "DP v2 item budget"
  tiny7 <- mkItems 7
  D.withStreamWriterV2
    tiny7
    path
    (D.StreamHeaderV2 "p" d0 d0 d0 0)
    ( \w -> do
        o <- D.writeOwnerV2 w ownP (Just d0)
        s <- D.writeSymbolV2 w o symP
        let cand = D.CandidateV2 D.Dictionary s "h" True True
        D.writeGroupV2
          w
          ( D.GroupV2
              o
              0
              D.KeepRawV2
              False
              Nothing
              ["x"]
              []
              []
              [D.SiteV2 "k" "c" [] (cand : cand : cand : panic "past v2 cands") (panic "after v2 cands")]
              (panic "after v2 sites")
          )
    )
    >>= expectLeft "DP v2 item budget"
  tiny8 <- mkItems 8
  D.withStreamWriterV2
    tiny8
    path
    (D.StreamHeaderV2 "p" d0 d0 d0 0)
    ( \w -> do
        o <- D.writeOwnerV2 w ownP (Just d0)
        s <- D.writeSymbolV2 w o symP
        sc <- D.writeScopeV2 w (D.ScopePlanV2 o 0 [] [] [])
        D.writeGroupV2
          w
          ( D.GroupV2
              o
              (sc + 1)
              D.KeepRawV2
              False
              Nothing
              ["x"]
              [D.ProbeV2 sc D.Ordinary F.Terms "x" (D.MultipleV2 (s : s : s : panic "past v2 mult") (panic "after v2 mult"))]
              (panic "after v2 probes")
              (panic "after v2 uses")
              (panic "after v2 sites")
          )
    )
    >>= expectLeft "DP v2 item budget"
  -- Header & writer invariant rejections (destination stays intact)
  short32 <- newByteArray 16 0
  D.withStreamWriterV2 budget path (D.StreamHeaderV2 "" d0 d0 d0 0) (\_ -> ioReturn ()) >>= reject "v2 empty pkg"
  D.withStreamWriterV2 budget path (D.StreamHeaderV2 "p" d0 d0 d0 2) (\_ -> ioReturn ()) >>= reject "v2 bad flags"
  D.withStreamWriterV2 budget path (D.StreamHeaderV2 "p" short32 d0 d0 0) (\_ -> ioReturn ()) >>= reject "v2 bad digest len"
  tinyBytes <- need (D.start W.defaultLimits 171)
  D.withStreamWriterV2 tinyBytes path (D.StreamHeaderV2 "p" d0 d0 d0 0) (\_ -> ioReturn ()) >>= reject "v2 <172 bytes"
  let badWriter act = D.withStreamWriterV2 budget path (D.StreamHeaderV2 "p" d0 d0 d0 0) act >>= reject "v2 bad writer"
      expectWriter msg act = D.withStreamWriterV2 budget path (D.StreamHeaderV2 "p" d0 d0 d0 0) act >>= expectLeft msg
  -- P1-2: Superclass slot bounds (2^62 and negative rejected on writer)
  expectWriter
    "DP v2 superclass slot"
    ( \w -> do
        o <- D.writeOwnerV2 w ownP (Just d0)
        _ <- D.writeSymbolV2 w o (O.Restricted (O.Superclass clsP 4611686018427387904))
        ioReturn ()
    )
  expectWriter
    "DP v2 superclass slot"
    ( \w -> do
        o <- D.writeOwnerV2 w ownP (Just d0)
        _ <- D.writeSymbolV2 w o (O.Restricted (O.Superclass clsP (0 - 1)))
        ioReturn ()
    )
  -- P1-3: Builtin entity canonical owner vs supplier ambiguity & mismatch rejections
  expectWriter
    "DP v2 symbol entity ambiguity"
    ( \w -> do
        o <- D.writeOwnerV2 w ownPrimP Nothing
        _ <- D.writeSymbolV2 w o (O.Exposed (O.Key "p" (F.Entity "MLF.Primitive" "Int" F.BuiltinType)))
        ioReturn ()
    )
  expectWriter
    "DP v2 symbol entity ambiguity"
    ( \w -> do
        o <- D.writeOwnerV2 w ownPrimP Nothing
        _ <- D.writeSymbolV2 w o (O.Exposed (O.Key "p" (F.Entity "MLF.Primitive" "True" (F.Boolean True))))
        ioReturn ()
    )
  expectWriter
    "DP v2 symbol entity ambiguity"
    ( \w -> do
        o <- D.writeOwnerV2 w ownPrimP Nothing
        _ <- D.writeSymbolV2 w o (O.Exposed (O.Key "p" (F.Entity "MLF.Primitive" "addInt" (F.Primitive PAddInt))))
        ioReturn ()
    )
  expectWriter
    "DP v2 symbol owner mismatch"
    ( \w -> do
        o <- D.writeOwnerV2 w ownPreP Nothing
        _ <- D.writeSymbolV2 w o (O.Exposed (O.Key "p" (F.Entity "Prelude" "Int" F.BuiltinType)))
        ioReturn ()
    )
  badWriter
    ( \w -> do
        o <- D.writeOwnerV2 w ownP (Just d0)
        _ <- D.writeSymbolV2 w o symQ
        ioReturn ()
    )
  badWriter
    ( \w -> do
        o <- D.writeOwnerV2 w ownP Nothing
        D.writeGroupV2 w (D.GroupV2 o 0 D.KeepRawV2 False Nothing ["x"] [] [] [] [])
    )
  badWriter
    ( \w -> do
        o <- D.writeOwnerV2 w ownQ (Just d0)
        D.writeGroupV2 w (D.GroupV2 o 0 D.KeepRawV2 False Nothing ["x"] [] [] [] [])
    )
  badWriter
    ( \w -> do
        o <- D.writeOwnerV2 w ownP (Just d0)
        D.writeGroupV2 w (D.GroupV2 o 0 D.KeepRawV2 False Nothing [] [] [] [] [])
    )
  badWriter
    ( \w -> do
        o <- D.writeOwnerV2 w ownP (Just d0)
        s <- D.writeSymbolV2 w o symP
        f <- D.writeFacetV2 w D.IdentityV2
        D.writeGroupV2 w (D.GroupV2 o 0 D.KeepRawV2 False Nothing ["x"] [] [D.UseV2 s f, D.UseV2 s f] [] [])
    )
  badWriter
    ( \w -> do
        o <- D.writeOwnerV2 w ownP (Just d0)
        s <- D.writeSymbolV2 w o symP
        c <- D.writeClassInstV2 w (D.ClassInstV2 o s d0)
        D.writeGroupV2 w (D.GroupV2 o 0 D.KeepRawV2 False Nothing ["x"] [] [] [] [c, c])
    )
  badWriter
    ( \w -> do
        o <- D.writeOwnerV2 w ownP (Just d0)
        s <- D.writeSymbolV2 w o symP
        D.writeGroupV2 w (D.GroupV2 o 0 D.KeepRawV2 False Nothing ["x"] [] [] [D.SiteV2 "k" "c" [] [D.CandidateV2 D.Default s "h" True False] (D.Chosen 0)] [])
    )
  -- P2-1: Poisoned writer rejects publication when body swallows write IOError, and normal throw keeps old target intact
  beforePoison <- checked (readByteFileOrError path 1048576)
  expectWriter
    "DP v2 writer poisoned"
    ( \w -> do
        _ <- catchIOError (D.writeOwnerV2 w (O.Owner "p" "") Nothing >>= \_ -> ioReturn ()) (\_ -> ioReturn ())
        secondRejected <- catchIOError (D.writeOwnerV2 w ownP Nothing >>= \_ -> ioReturn False) (\e -> ioReturn (eqString (textFromChars (ioeGetErrorString e)) "DP v2 writer poisoned"))
        require secondRejected "v2 poisoned second write"
        ioReturn ()
    )
  afterSwallow <- checked (readByteFileOrError path 1048576)
  sameSwallow <- byteArrayEqual beforePoison afterSwallow
  require sameSwallow "v2 swallowed error kept destination"
  expectWriter "v2 producer failure" (\_ -> ioError (userError (textToChars "v2 producer failure")))
  afterThrow <- checked (readByteFileOrError path 1048576)
  sameThrow <- byteArrayEqual beforePoison afterThrow
  require sameThrow "v2 thrown error kept destination"
  -- Escaped writer handle after close must be rejected
  (escaped, _, _) <- D.withStreamWriterV2 budget path (D.StreamHeaderV2 "p" d0 d0 d0 0) (\w -> ioReturn w) >>= need
  closedErr <- catchIOError (D.writeOwnerV2 escaped ownP Nothing >>= \_ -> ioReturn False) (\e -> ioReturn (eqString (textFromChars (ioeGetErrorString e)) "DP v2 writer closed"))
  require closedErr "v2 escaped writer closed"
  -- P1-1: Intra-record 64 KiB chunking — single 4 MiB ASCII ObservedV2 (exact R1 counterexample),
  -- >4 MiB large text + >64 KiB header pkg + multi-byte UTF-8 straddling 64 KiB with prefix offsets,
  -- and >4 MiB single group composed of many small items, each with exact tight byte budget and -1 failure preserving destination!
  let text4mExact = rep2Str 18 "0123456789abcdef"
      text4mPlus = concatString text4mExact "XYZ"
      pkg100k = concatString (rep2Str 13 "abcdefghijklm") "!"
      utf8Unit = concatString "中" (concatString (stringFromCode 128512) "α")
      utf8Buf40k = rep2Str 12 utf8Unit
      utf8Large144k = rep2Str 14 utf8Unit
      prefix30k = rep2Str 11 "0123456789abcdef"
      prefixNear64k = concatString (rep2Str 12 "0123456789abcdef") "z"
      small500 = concatString (rep2Str 5 "0123456789abcdef") "0123456789ab"
      many5kMems = mkRepeatedList 5000 small500 []
      many5kGivens = mkRepeatedList 5000 small500 []
      writeExact4m b =
        D.withStreamWriterV2
          b
          path
          (D.StreamHeaderV2 "p" d0 d0 d0 0)
          ( \w -> do
              _ <- D.writeFacetV2 w (D.ObservedV2 D.Projection d0 True text4mExact)
              ioReturn ()
          )
  (_, bytes4mExact, _) <- writeExact4m budget >>= need
  require (bytes4mExact == 4194515) "v2 exact 4 MiB ObservedV2 stream size"
  exact4mB <- need (D.start W.defaultLimits bytes4mExact)
  short4mB <- need (D.start W.defaultLimits (bytes4mExact - 1))
  _ <- writeExact4m exact4mB >>= need
  (_, D.TablesV2 _ _ _ _ facets4m _ _ _ _ f4mCnt _, _, _) <- foldBothV2 exact4mB path (\_ n _ -> Right (n + 1)) 0 >>= need
  require (f4mCnt == 1) "v2 4m facet count"
  case IM.lookup 0 facets4m of
    Just (D.ObservedV2 D.Projection _ True got4m) -> require (eqString got4m text4mExact) "v2 4m facet content"
    _ -> panic "v2 4m facet missing"
  beforeShort4m <- checked (readByteFileOrError path 8388608)
  writeExact4m short4mB >>= expectLeft "DP v2 byte budget"
  afterShort4m <- checked (readByteFileOrError path 8388608)
  sameShort4m <- byteArrayEqual beforeShort4m afterShort4m
  require sameShort4m "v2 4m short budget kept destination"
  -- Large header pkg (>64 KiB) + non-zero prefix offsets + cross-boundary multi-byte UTF-8 + >4 MiB text
  let writeBigUtf8 b =
        D.withStreamWriterV2
          b
          path
          (D.StreamHeaderV2 pkg100k d0 d0 d0 0)
          ( \w -> do
              o <- D.writeOwnerV2 w (O.Owner pkg100k "M") (Just d0)
              _ <- D.writeFacetV2 w (D.ObservedV2 D.Scheme d0 False prefix30k)
              _ <- D.writeFacetV2 w (D.ObservedV2 D.Scheme d0 True utf8Buf40k)
              _ <- D.writeFacetV2 w (D.ObservedV2 D.Projection d0 True text4mPlus)
              D.writeGroupV2 w (D.GroupV2 o 0 D.KeepRawV2 False Nothing ["a", prefixNear64k, utf8Large144k, concatString "1" utf8Large144k, concatString "12" utf8Large144k, concatString "123" utf8Large144k] [] [] [] [])
          )
  (_, bytesBigUtf8, _) <- writeBigUtf8 budget >>= need
  exactUtf8B <- need (D.start W.defaultLimits bytesBigUtf8)
  shortUtf8B <- need (D.start W.defaultLimits (bytesBigUtf8 - 1))
  _ <- writeBigUtf8 exactUtf8B >>= need
  let checkUtf8Grp (D.TablesV2 (D.StreamHeaderV2 gotPkg _ _ _ _) _ _ _ fs _ _ _ _ _ _) seen grp = case grp of
        D.GroupV2 0 0 D.KeepRawV2 False Nothing [g0, g1, g2, g3, g4, g5] [] [] [] [] -> do
          L.ensure (eqString gotPkg pkg100k) "v2 big pkg"
          case (IM.lookup 1 fs, IM.lookup 2 fs) of
            (Just (D.ObservedV2 D.Scheme _ True uBuf), Just (D.ObservedV2 D.Projection _ True got4mP)) -> do
              L.ensure (eqString uBuf utf8Buf40k && eqString got4mP text4mPlus) "v2 big facets"
              L.ensure
                ( eqString g0 "a"
                    && eqString g1 prefixNear64k
                    && eqString g2 utf8Large144k
                    && eqString g3 (concatString "1" utf8Large144k)
                    && eqString g4 (concatString "12" utf8Large144k)
                    && eqString g5 (concatString "123" utf8Large144k)
                )
                "v2 cross-boundary utf8 members"
              Right (seen + 1)
            _ -> Left "v2 big facets missing"
        _ -> Left "v2 big utf8 group mismatch"
  (_, _, utf8Seen, _) <- foldBothV2 exactUtf8B path checkUtf8Grp 0 >>= need
  require (utf8Seen == 1) "v2 big utf8 seen"
  beforeShortUtf8 <- checked (readByteFileOrError path 16777216)
  writeBigUtf8 shortUtf8B >>= expectLeft "DP v2 byte budget"
  afterShortUtf8 <- checked (readByteFileOrError path 16777216)
  sameShortUtf8 <- byteArrayEqual beforeShortUtf8 afterShortUtf8
  require sameShortUtf8 "v2 big utf8 short budget kept destination"
  -- Single >4 MiB GroupV2 composed of many small (<=524 B) items (members + nested SiteV2 givens)
  let writeManySmall b =
        D.withStreamWriterV2
          b
          path
          (D.StreamHeaderV2 "p" d0 d0 d0 0)
          ( \w -> do
              o <- D.writeOwnerV2 w ownP (Just d0)
              D.writeGroupV2 w (D.GroupV2 o 0 D.KeepRawV2 False Nothing many5kMems [] [] [D.SiteV2 "s0" "ctx" many5kGivens [] D.Absent] [])
          )
  (_, bytesManySmall, _) <- writeManySmall budget >>= need
  require (bytesManySmall > 5000000) "v2 many-small single group > 5 MiB"
  exactManyB <- need (D.start W.defaultLimits bytesManySmall)
  shortManyB <- need (D.start W.defaultLimits (bytesManySmall - 1))
  _ <- writeManySmall exactManyB >>= need
  let checkManyGrp _ seen grp = case grp of
        D.GroupV2 0 0 D.KeepRawV2 False Nothing ms [] [] [D.SiteV2 "s0" "ctx" gs [] D.Absent] [] -> do
          L.ensure (checkAllEq 5000 small500 ms && checkAllEq 5000 small500 gs) "v2 many-small content"
          Right (seen + 1)
        _ -> Left "v2 many-small group mismatch"
  (_, _, manySeen, _) <- foldBothV2 exactManyB path checkManyGrp 0 >>= need
  require (manySeen == 1) "v2 many-small seen"
  beforeShortMany <- checked (readByteFileOrError path 16777216)
  writeManySmall shortManyB >>= expectLeft "DP v2 byte budget"
  afterShortMany <- checked (readByteFileOrError path 16777216)
  sameShortMany <- byteArrayEqual beforeShortMany afterShortMany
  require sameShortMany "v2 many-small short budget kept destination"
  -- Rewrite rich golden stream as final output at path for Python verification
  _ <- v2WriteRich budget path >>= need
  putStrLn "PASS v2 controls"

v2InvalidPath :: D.Budget -> String -> IO ()
v2InvalidPath budget path = do
  d0 <- v2Hex "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
  called <- newByteArray 1 0
  result <-
    D.withStreamWriterV2
      budget
      path
      (D.StreamHeaderV2 "p" d0 d0 d0 0)
      ( \_ -> do
          writeByteArray called 0 1
          ioReturn ()
      )
  seen <- readByteArray called 0
  require (seen == 0) "v2 producer called for invalid output"
  expectLeft "DP output path" result
  putStrLn "PASS v2 invalid path"

v2Reject :: D.Budget -> Int -> IO ()
v2Reject budget n = do
  file <- getLine
  if eqString file ""
    then printInt n
    else do
      foldBothV2 budget file (\_ acc _ -> Right (acc + 1)) 0 >>= reject file
      let more = n + 1
      seq more (v2Reject budget more)

v2ExpectError :: D.Budget -> Int -> IO ()
v2ExpectError budget n = do
  file <- getLine
  if eqString file ""
    then printInt n
    else do
      expected <- getLine
      res <- foldBothV2 budget file (\_ acc _ -> Right (acc + 1)) 0
      expectLeft expected res
      let more = n + 1
      seq more (v2ExpectError budget more)

v2SwallowError :: D.Budget -> String -> IO ()
v2SwallowError budget path = do
  d0 <- v2Hex "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
  res <-
    D.withStreamWriterV2
      budget
      path
      (D.StreamHeaderV2 "p" d0 d0 d0 0)
      ( \w -> do
          _ <- catchIOError (D.writeOwnerV2 w (O.Owner "p" "") Nothing >>= \_ -> ioReturn ()) (\_ -> ioReturn ())
          ioReturn ()
      )
  expectLeft "DP v2 writer poisoned" res
  putStrLn "PASS v2 swallow error"

v2ThrowError :: D.Budget -> String -> IO ()
v2ThrowError budget path = do
  d0 <- v2Hex "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
  res <-
    D.withStreamWriterV2
      budget
      path
      (D.StreamHeaderV2 "p" d0 d0 d0 0)
      ( \w -> do
          _ <- D.writeOwnerV2 w (O.Owner "p" "M") (Just d0)
          ioError (userError (textToChars "v2 body aborted"))
      )
  expectLeft "v2 body aborted" res
  putStrLn "PASS v2 throw error"

v2VersionFallback :: D.Budget -> String -> IO ()
v2VersionFallback budget path = do
  res <- foldBothV2 budget path (\_ acc _ -> Right (acc + 1)) 0
  expectLeft "DP unsupported version" res
  putStrLn "PASS v2 version fallback"

v2Stress :: D.Budget -> String -> IO ()
v2Stress budget path = do
  d0 <- v2Hex "0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
  let ownP = O.Owner "stress/1.0/lib" "Main"
      symP = O.Exposed (O.Key "stress/1.0/lib" (F.Entity "Main" "x" F.Value))
  _ <-
    D.withStreamWriterV2
      budget
      path
      (D.StreamHeaderV2 "stress/1.0/lib" d0 d0 d0 1)
      ( \w -> do
          o <- D.writeOwnerV2 w ownP (Just d0)
          s <- D.writeSymbolV2 w o symP
          f <- D.writeFacetV2 w (D.ObservedV2 D.Projection d0 False "")
          let emit i =
                if i == 8192
                  then ioReturn ()
                  else do
                    D.writeGroupV2 w (D.GroupV2 o 0 D.AdaptedBodyV2 False Nothing [showInt (1000000 + i)] [] [D.UseV2 s f] [] [])
                    let next = i + 1
                    seq next (emit next)
          emit 0
      )
      >>= need
  (_, _, cnt, _) <- foldBothV2 budget path (\_ acc _ -> Right (acc + 1)) 0 >>= need
  printInt cnt

main :: IO ()
main = do
  mode <- getArg 0
  path <- getArg 1
  budget <- need (D.start W.defaultLimits 268435456)
  case L.lookup
    eqString
    mode
    [ ("controls", controls path budget),
      ("reject", badFiles budget 0),
      ("site-limits", siteLimits),
      ( "invalid-path",
        do
          invalidPath budget path
          putStrLn "PASS invalid path"
      ),
      ( "publish-error",
        do
          D.writeStream budget 1024 path produce [sample] >>= reject "publish"
          putStrLn "PASS publish error"
      ),
      ("stress", stress budget path),
      ("copy", copyBlocks budget path),
      ("v2-controls", v2Controls path budget),
      ("v2-invalid-path", v2InvalidPath budget path),
      ( "v2-publish-error",
        do
          v2WriteRich budget path >>= reject "v2 publish"
          putStrLn "PASS v2 publish error"
      ),
      ("v2-swallow-error", v2SwallowError budget path),
      ("v2-throw-error", v2ThrowError budget path),
      ("v2-version-fallback", v2VersionFallback budget path),
      ("v2-expect-error", v2ExpectError budget 0),
      ("v2-reject", v2Reject budget 0),
      ("v2-stress", v2Stress budget path)
    ] of
    Just action -> action
    Nothing -> panic "unknown mode"
