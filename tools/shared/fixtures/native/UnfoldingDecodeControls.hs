{-# LANGUAGE OverloadedStrings #-}
module Main where
import Prelude
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Bootstrap.Types as T
import qualified Bootstrap.Map as M
import qualified Bootstrap.Set as S
import qualified Bootstrap.Separate as U
import qualified Bootstrap.ArtifactStorage as Storage
import qualified Bootstrap.ArtifactStructure as Structure
import qualified Bootstrap.CrateArtifact as A
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.NativeCrate as NativeCrate
import qualified Bootstrap.X.Syntax as X
import qualified Bootstrap.X.Pretty as Pretty
import qualified MLF.PreparedCompiler as Prepared
import qualified MLF.Primitive as P

right :: T.Either P.String a -> a
right (T.Right x) = x
right (T.Left e) = error (P.textToChars e)

assert :: String -> Bool -> IO ()
assert label ok = unless ok (error label)

assertLeftContaining :: String -> String -> T.Either P.String a -> IO ()
assertLeftContaining label needle result = case result of
  T.Right _ -> error (label ++ ": expected failure, got Right")
  T.Left msg ->
    let text = P.textToChars msg
    in unless (needle `isInfixOf` text)
         (error (label ++ ": expected substring " ++ show needle ++ " in " ++ show text))

assertLeft :: String -> T.Either P.String a -> IO ()
assertLeft label result = case result of
  T.Right _ -> error (label ++ ": expected failure, got Right")
  T.Left _ -> pure ()

cloneWithFlip :: P.ByteArray -> P.Int -> IO P.ByteArray
cloneWithFlip src idx = do
  n <- P.lengthByteArray src
  dst <- P.newByteArray n 0
  let copy i
        | i >= n = pure dst
        | otherwise = do
            b <- P.readByteArray src i
            P.writeByteArray dst i (if i == idx then P.xorInt b 1 else b)
            copy (i + 1)
  copy 0

truncateBytes :: P.ByteArray -> P.Int -> IO P.ByteArray
truncateBytes src keep = do
  dst <- P.newByteArray keep 0
  let copy i
        | i >= keep = pure dst
        | otherwise = do
            b <- P.readByteArray src i
            P.writeByteArray dst i b
            copy (i + 1)
  copy 0

intT :: T.XType
intT = T.XCon "Int" []

boolT :: T.XType
boolT = T.XCon "Bool" []

arrowT :: T.XType
arrowT = T.XArrow intT intT

dictDecl :: T.DataDecl
dictDecl = T.DataDecl "Dict" [] [T.ConstructorDecl "Make_Dict" [T.Function (T.Applied "Int" []) (T.Applied "Int" [])]]

altDictDecl :: T.DataDecl
altDictDecl = T.DataDecl "Dict" [] [T.ConstructorDecl "Make_Dict" [T.Applied "Int" []]]

dictT :: T.XType
dictT = T.XCon "Dict" []

unitTerm :: T.XTerm
unitTerm = T.XConstructor "()" []

nm :: P.Int -> P.String -> T.XName
nm i text = T.XName i text

var :: P.Int -> P.String -> T.XTerm
var i text = T.XVarTerm (nm i text)

addOne :: T.XTerm -> T.XTerm
addOne x = T.XApp (T.XApp (T.XPrimitive T.PAddInt []) x) (T.XIntTerm 1)

main :: IO ()
main = do
  -- Ensure deterministic baseline env for audit flag tests.
  P.unsetEnv "MLF_QUERY_SEMANTIC_AUDIT"

  let crateName = "test:unfolding-controls"
      env = right (Open.environment [dictDecl])
      -- 5 fragments:
      --   helper        (not in wanted; pulled in via backward parameter closure of target)
      --   target        (in wanted; calls helper)
      --   select_dict   (not in wanted; seeded by select_ prefix)
      --   instance_Dict (not in wanted; seeded by instance_ prefix)
      --   unrelated     (not in wanted and not referenced; must be skipped by selective decode)
      helperTerm = T.XLet (nm 1 "helper") (T.XAbs (nm 2 "x") intT (addOne (var 2 "x"))) unitTerm
      targetTerm = T.XLet (nm 3 "target") (T.XAbs (nm 4 "y") intT (T.XApp (var 1 "helper") (var 4 "y"))) unitTerm
      selectTerm = T.XLet (nm 5 "select_dict")
        (T.XAbs (nm 6 "d") dictT
          (T.XCase (var 6 "d") arrowT
            [T.XAlternative (T.XConstructorPattern "Make_Dict" [T.Just (nm 7 "f")]) (var 7 "f")]))
        unitTerm
      instTerm = T.XLet (nm 8 "instance_Dict")
        (T.XApp (T.XConstructor "Make_Dict" []) (T.XAbs (nm 9 "z") intT (addOne (var 9 "z"))))
        unitTerm
      unrelatedTerm = T.XLet (nm 10 "unrelated") (T.XAbs (nm 11 "w") intT (addOne (var 11 "w"))) unitTerm

      helperFrag = right (Open.check env [] helperTerm)
      targetFrag = right (Open.check env [(nm 1 "helper", arrowT)] targetTerm)
      selectFrag = right (Open.check env [] selectTerm)
      instFrag = right (Open.check env [] instTerm)
      unrelatedFrag = right (Open.check env [] unrelatedTerm)

      owner k = U.compactOpenGroupName crateName [k]
      frags =
        [ (owner "helper", helperFrag)
        , (owner "target", targetFrag)
        , (owner "select_dict", selectFrag)
        , (owner "instance_Dict", instFrag)
        , (owner "unrelated", unrelatedFrag)
        ]
      binds =
        [ ("helper", arrowT)
        , ("target", arrowT)
        , ("select_dict", T.XArrow dictT arrowT)
        , ("instance_Dict", dictT)
        , ("unrelated", arrowT)
        ]
      baseIface = A.CrateInterface crateName [] [] [] [] [] [] [] [dictDecl] binds "" "pending"
        [(k, False) | (k, _) <- binds]

  openObj <- right <$> A.makeOpenObject baseIface [] frags
  let iface = A.objectInterface openObj
      pkg = case openObj of
        A.OpenCrateObject _ p -> p
        _ -> error "expected OpenCrateObject"
      bytes = Open.packageBytes pkg
      expectedHash = A.crateObjectFingerprint iface
      expectedMeta = Open.packageMetadata pkg
      wanted = S.fromList P.compareString ["target"]
      providerBindings = M.fromList P.compareString [(k, (crateName, U.normalType t)) | (k, t) <- binds]
      providerDecls = M.fromList P.compareString [("Dict", (crateName, dictDecl))]
      headers = [iface]

  compiler <- right <$> Open.compatibilityIdentity
  actualHash <- P.byteArrayDigest bytes
  assert "open package digest matches interface fingerprint" (P.eqString actualHash expectedHash)

  -- 1. Selective backward closure via dedicated read-only UnfoldingPackage + fast-vs-full parity
  (mFastPkg, _, _) <- right <$> Open.readUnfoldingPackage wanted bytes expectedHash compiler expectedMeta providerBindings providerDecls M.empty M.empty
  fastPkg <- case mFastPkg of
    T.Just p -> pure p
    T.Nothing -> error "expected schema-8 fast UnfoldingPackage"
  let selectedOwners = map Open.unfoldingFragmentOwner (Open.unfoldingPackageFragments fastPkg)
  assert "selective decode omits unrelated fragment" (length selectedOwners == 4 && not (owner "unrelated" `elem` selectedOwners))
  assert "selective decode includes backward closure + seeds"
    (all (`elem` selectedOwners) [owner "helper", owner "target", owner "select_dict", owner "instance_Dict"])
  assert "full ownership inventory preserved for all 5 fragments" (length (Open.unfoldingPackageInventory fastPkg) == 5)

  fullObj <- right <$> A.decodeOpenObject bytes iface (A.openInterfaceDependencies headers iface)
  let fullFrags = case fullObj of
        A.OpenCrateObject _ p -> Open.packageFragments p
        _ -> error "expected OpenCrateObject from decodeOpenObject"
      initialCache = right (A.prepareUnfoldingCache headers)
  (unfoldSource, cache1) <- right <$> A.decodeOpenUnfoldingCached wanted initialCache bytes iface
  fastUnfoldings <- case unfoldSource of
    A.UnfoldingOpen _ upkg -> do
      let fastPairs =
            [ (Open.unfoldingFragmentOwner f,
               [(X.nameId n, X.nameHint n, Pretty.prettyType t) | (n, t) <- Open.unfoldingFragmentParameters f],
               Pretty.prettyTerm (Open.unfoldingFragmentBody f))
            | f <- Open.unfoldingPackageFragments upkg ]
          fullPairs =
            [ (o,
               [(X.nameId n, X.nameHint n, Pretty.prettyType t) | (n, t) <- Open.parameters f],
               Pretty.prettyTerm (Open.body f))
            | (o, f) <- fullFrags, o `elem` selectedOwners ]
      assert "selective fragment owners, parameters and body terms match full decode" (fastPairs == fullPairs)
      pure (NativeCrate.collectUnfoldingsFrom wanted iface
        [(Open.unfoldingFragmentParameters f, Open.unfoldingFragmentBody f) | f <- Open.unfoldingPackageFragments upkg]
        M.empty)
    A.UnfoldingObject _ -> error "expected selective UnfoldingOpen in default mode"
  let fullUnfoldings = NativeCrate.collectUnfoldings wanted fullObj M.empty
  assert "fast vs full unfolding keys identical" (M.keys fastUnfoldings == M.keys fullUnfoldings)
  assert "target, select_dict and instance_Dict all collected"
    (all (`elem` M.keys fastUnfoldings) ["target", "select_dict", "instance_Dict"])

  -- 2. Explicit MLF_QUERY_SEMANTIC_AUDIT=1 forces full ordinary admission on BOTH readUnfoldingPackage and decodeOpenUnfoldingCached
  P.setEnv "MLF_QUERY_SEMANTIC_AUDIT" "1"
  (auditFastPkg, _, _) <- right <$> Open.readUnfoldingPackage wanted bytes expectedHash compiler expectedMeta providerBindings providerDecls M.empty M.empty
  assert "MLF_QUERY_SEMANTIC_AUDIT=1 bypasses Open.readUnfoldingPackage" (case auditFastPkg of T.Nothing -> True; T.Just _ -> False)
  (auditSource, _) <- right <$> A.decodeOpenUnfoldingCached wanted cache1 bytes iface
  assert "MLF_QUERY_SEMANTIC_AUDIT=1 routes decodeOpenUnfoldingCached to full UnfoldingObject"
    (case auditSource of A.UnfoldingObject _ -> True; A.UnfoldingOpen _ _ -> False)
  P.unsetEnv "MLF_QUERY_SEMANTIC_AUDIT"

  -- 3. Default-mode open-package checks preserved:
  -- 3a. SHA mismatch
  shaMismatch <- Open.readUnfoldingPackage wanted bytes "0000000000000000000000000000000000000000000000000000000000000000" compiler expectedMeta providerBindings providerDecls M.empty M.empty
  assertLeftContaining "open SHA mismatch" "open crate SHA mismatch" shaMismatch

  -- 3b. Body-to-interface/dependency metadata association mismatch
  metaMismatch <- Open.readUnfoldingPackage wanted bytes expectedHash compiler "forged-metadata-association" providerBindings providerDecls M.empty M.empty
  assertLeftContaining "open interface association mismatch" "open crate interface mismatch" metaMismatch

  -- 3c. Reference binding type mismatch
  let badTypeBindings = M.insert P.compareString "unrelated" (crateName, U.normalType (T.XArrow boolT boolT)) providerBindings
  typeMismatch <- Open.readUnfoldingPackage wanted bytes expectedHash compiler expectedMeta badTypeBindings providerDecls M.empty M.empty
  assertLeftContaining "open reference binding type mismatch" "open crate dependency changed" typeMismatch

  -- 3d. Reference datatype layout mismatch
  let badDecls = M.insert P.compareString "Dict" (crateName, altDictDecl) providerDecls
  declMismatch <- Open.readUnfoldingPackage wanted bytes expectedHash compiler expectedMeta providerBindings badDecls M.empty M.empty
  assertLeftContaining "open reference datatype layout mismatch" "open crate dependency changed" declMismatch

  -- 3e. Provider-scoped dependency isolation (missing reference when binding belongs only to an unrelated crate)
  let unrelatedIface = A.CrateInterface "test:unrelated-peer" [] [] [] [] [] [] [] [] [("helper", arrowT)] "" "pending" [("helper", False)]
      incompleteBindings = M.delete P.compareString "unrelated" providerBindings
  missingRef <- Open.readUnfoldingPackage wanted bytes expectedHash compiler expectedMeta incompleteBindings providerDecls M.empty M.empty
  assertLeftContaining "open missing provider-scoped reference" "missing open crate reference" missingRef
  -- Ensure unrelatedIface in headers cannot satisfy a provider's own dependency check when provider omits the binding:
  let forgedOwnerFrags = [("forged-owner-name", helperFrag)] ++ drop 1 frags
  forgedOwnerObj <- right <$> A.makeOpenObject baseIface [] forgedOwnerFrags
  let forgedOwnerIface = A.objectInterface forgedOwnerObj
      forgedOwnerBytes = case forgedOwnerObj of A.OpenCrateObject _ p -> Open.packageBytes p; _ -> error "expected open"
  let forgedOwnerCache = right (A.prepareUnfoldingCache [forgedOwnerIface, unrelatedIface])
  ownerMismatch <- A.decodeOpenUnfoldingCached wanted forgedOwnerCache forgedOwnerBytes forgedOwnerIface
  assertLeftContaining "open fragment owner mismatch rejected" "open crate fragment owner mismatch" ownerMismatch

  -- 3f. Wire CRC32 & truncation corruption
  openLen <- P.lengthByteArray bytes
  corruptOpen <- cloneWithFlip bytes (openLen - 4)
  corruptOpenSha <- P.byteArrayDigest corruptOpen
  crcFail <- Open.readUnfoldingPackage wanted corruptOpen corruptOpenSha compiler expectedMeta providerBindings providerDecls M.empty M.empty
  assertLeft "schema-8 CRC32 corruption rejected" crcFail

  truncOpen32 <- truncateBytes bytes 32
  truncOpen32Sha <- P.byteArrayDigest truncOpen32
  truncFail32 <- Open.readUnfoldingPackage wanted truncOpen32 truncOpen32Sha compiler expectedMeta providerBindings providerDecls M.empty M.empty
  assertLeft "schema-8 32-byte truncation rejected" truncFail32

  -- 3g. compatibilityIdentity mismatch (caller and embedded header)
  compMismatch1 <- Open.readUnfoldingPackage wanted bytes expectedHash "wrong-compiler-identity" expectedMeta providerBindings providerDecls M.empty M.empty
  assertLeftContaining "caller compatibilityIdentity mismatch"
    "open crate checker/compiler version mismatch" compMismatch1

  wrongCompPkg <- right <$> Open.makeCheckedPackage "wrong-compiler-v0" expectedMeta frags
  let wrongCompBytes = Open.packageBytes wrongCompPkg
      wrongCompHash = Open.packageHash wrongCompPkg
  compMismatch2 <- Open.readUnfoldingPackage wanted wrongCompBytes wrongCompHash compiler expectedMeta providerBindings providerDecls M.empty M.empty
  assertLeftContaining "embedded compatibilityIdentity mismatch"
    "open crate checker/compiler version mismatch" compMismatch2

  -- 4. Generic Schema-4 MUST ALWAYS run full per-unit check & body-based objectFingerprint (NEVER trust embedded header alone!)
  let goodUnit = U.UnitObject
        (U.UnitInterface (P.textFromChars ("Original" ++ P.textToChars (U.encoded "test:schema4"))) [] [] [] [] []
          [("helper", arrowT)] (U.fingerprint (Pretty.prettyTerm helperTerm)))
        helperTerm
      s4BaseIface = A.CrateInterface "test:schema4" [] [] [] [] [] [] [] [] [("helper", arrowT)] "" "pending" [("helper", False)]
      goodS4Obj = A.makeObject s4BaseIface [goodUnit]
      goodS4Iface = A.objectInterface goodS4Obj
      -- Forged schema-4 object: VALID wire CRC32, EXACT matching embedded CrateInterface
      -- (same crateId, same crateObjectFingerprint, sameInterface), but ill-typed forged body!
      forgedTerm = T.XLet (nm 1 "helper") (T.XIntTerm 999) unitTerm
      forgedUnit = U.UnitObject
        (U.UnitInterface (P.textFromChars ("Original" ++ P.textToChars (U.encoded "test:schema4"))) [] [] [] [] []
          [("helper", arrowT)] (U.fingerprint (Pretty.prettyTerm helperTerm)))
        forgedTerm
      forgedS4Obj = A.CrateObject goodS4Iface [forgedUnit]
  goodS4Bytes <- right <$> Storage.encode 4 [Structure.toCrateObjectFields (A.binaryObjectFields goodS4Obj)]
  forgedS4Bytes <- right <$> Storage.encode 4 [Structure.toCrateObjectFields (A.binaryObjectFields forgedS4Obj)]
  let s4Cache = right (A.prepareUnfoldingCache [goodS4Iface])
  (goodS4Res, _) <- right <$> A.decodeOpenUnfoldingCached (S.fromList P.compareString ["helper"]) s4Cache goodS4Bytes goodS4Iface
  assert "valid generic schema-4 routes through full UnfoldingObject"
    (case goodS4Res of A.UnfoldingObject _ -> True; A.UnfoldingOpen _ _ -> False)
  forgedS4Res <- A.decodeOpenUnfoldingCached (S.fromList P.compareString ["helper"]) s4Cache forgedS4Bytes goodS4Iface
  assertLeft "forged generic schema-4 with valid CRC32 & matching header rejected by full body check" forgedS4Res

  -- 5. Legacy-text fallback through decodeOpenUnfoldingCached (intact passes, tampered fails)
  legacyBytes <- P.byteArrayFromString (A.encodeObject goodS4Obj)
  (legacyDecoded, _) <- right <$> A.decodeOpenUnfoldingCached (S.fromList P.compareString ["helper"]) s4Cache legacyBytes goodS4Iface
  assert "legacy fallback returns full UnfoldingObject"
    (case legacyDecoded of A.UnfoldingObject _ -> True; A.UnfoldingOpen _ _ -> False)
  legacyLen <- P.lengthByteArray legacyBytes
  badLegacyBytes <- cloneWithFlip legacyBytes (legacyLen - 2)
  badLegacyRes <- A.decodeOpenUnfoldingCached (S.fromList P.compareString ["helper"]) s4Cache badLegacyBytes goodS4Iface
  assertLeft "tampered legacy fallback rejected" badLegacyRes

  -- 6. PreparedCompiler.admitUnfoldingPrelude: rejects forged/corrupted bytes & honors MLF_QUERY_SEMANTIC_AUDIT=1
  let builtin = right A.builtinPrelude
      builtinIface = A.objectInterface builtin
  s4BuiltinBytes <- right <$> Storage.encode 4 [Structure.toCrateObjectFields (A.binaryObjectFields builtin)]
  s4Len <- P.lengthByteArray s4BuiltinBytes
  corruptS4 <- cloneWithFlip s4BuiltinBytes (s4Len - 5)
  badPreludeAdmit <- Prepared.admitUnfoldingPrelude "/nonexistent/unit.mlfci" builtinIface corruptS4
  assert "admitUnfoldingPrelude returns Nothing on missing/non-exact image"
    (case badPreludeAdmit of T.Nothing -> True; T.Just _ -> False)
  P.setEnv "MLF_QUERY_SEMANTIC_AUDIT" "1"
  auditPreludeAdmit <- Prepared.admitUnfoldingPrelude "/nonexistent/unit.mlfci" builtinIface s4BuiltinBytes
  assert "admitUnfoldingPrelude returns Nothing under MLF_QUERY_SEMANTIC_AUDIT=1"
    (case auditPreludeAdmit of T.Nothing -> True; T.Just _ -> False)
  P.unsetEnv "MLF_QUERY_SEMANTIC_AUDIT"

  -- Direct decodeVerifiedBuiltinUnfoldingObject header mismatch controls
  s4Decoded <- right <$> Storage.decode 4 s4BuiltinBytes
  let s4Graph = case s4Decoded of
        Storage.BinaryInput g -> g
        Storage.LegacyText _ -> error "expected schema-4 BinaryInput"
      wrongIdIface = case builtinIface of
        A.CrateInterface _ a b c d e f g h i j k l -> A.CrateInterface "mlf:forged-id" a b c d e f g h i j k l
      wrongChecksumIface = A.withObjectFingerprint builtinIface "0000000000000000000000000000000000000000000000000000000000000000"
      wrongMetaIface = case builtinIface of
        A.CrateInterface n a b c d e f g h _ j k l -> A.CrateInterface n a b c d e f g h [] j k l
  assertLeftContaining "decodeVerifiedBuiltinUnfoldingObject identity mismatch"
    "crate object identity mismatch" (A.decodeVerifiedBuiltinUnfoldingObject wrongIdIface s4Graph)
  assertLeftContaining "decodeVerifiedBuiltinUnfoldingObject checksum mismatch"
    "crate object checksum mismatch" (A.decodeVerifiedBuiltinUnfoldingObject wrongChecksumIface s4Graph)
  assertLeftContaining "decodeVerifiedBuiltinUnfoldingObject metadata mismatch"
    "crate object metadata mismatch" (A.decodeVerifiedBuiltinUnfoldingObject wrongMetaIface s4Graph)

  putStrLn "PASS unfolding decode selective parity, pinned SHA/CRC32/bounds/compatibility/metadata controls and legacy fallback"
