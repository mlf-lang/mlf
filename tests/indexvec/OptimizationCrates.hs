{-# LANGUAGE OverloadedStrings #-}
module OptimizationCrates (run) where

import Control.Exception (evaluate, try)
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import qualified Bootstrap.CrateArtifact as Artifact
import qualified Bootstrap.CrateQuery as Q
import qualified Bootstrap.ImportedRoot as Imports
import qualified Bootstrap.InferenceUnit as Inference
import qualified Bootstrap.IndexVec as V
import qualified Bootstrap.IntMap as IM
import qualified Bootstrap.IntSet as IS
import qualified Bootstrap.LLVM.Build as Build
import qualified Bootstrap.Map as M
import qualified Bootstrap.Module as Modules
import qualified Bootstrap.NativeCrate as NativeCrate
import qualified Bootstrap.OpenFragment as Open
import qualified Bootstrap.RuntimeIR as IR
import qualified Bootstrap.Set as S
import qualified Bootstrap.Types as T
import qualified Bootstrap.UnfoldingArtifact as UT
import qualified Bootstrap.X.Pretty as Pretty
import qualified Bootstrap.X.Syntax as X
import qualified MLF.Host.Base as H

need :: String -> Bool -> IO ()
need label ok = unless ok (fail label)

-- Independent scalar framing: ordinary Haskell strings and no production
-- packing or builder helpers. Include every source constructor, kind and flag.
pack :: [String] -> String
pack = concatMap (\value -> show (length value) ++ ":" ++ value)

node :: String -> [String] -> String
node tag fields = pack (tag : fields)

kind :: T.Kind -> String
kind T.Star = node "star" []
kind (T.KArrow a b) = node "kind-arrow" [kind a, kind b]

source :: T.SType -> String
source ty = case ty of
  T.STVar name -> node "variable" [H.unpack name]
  T.SBottom -> node "bottom" []
  T.SBottomKind k -> node "bottom-kind" [kind k]
  T.SArrow a b -> node "arrow" [source a, source b]
  T.SCon name args -> node "constructor" [H.unpack name, pack (map source args)]
  T.STypeApp f a -> node "application" [source f, source a]
  T.SForall flag name bound body -> node "forall"
    [case flag of { T.Flexible -> "flexible"; T.Rigid -> "rigid" },
     H.unpack name, source bound, source body]
  T.SQualified predicates body -> node "qualified" [pack (map predicate predicates), source body]

predicate :: T.SPredicate -> String
predicate (T.SPredicate name args) = node "predicate" [H.unpack name, pack (map source args)]

encodingChecks :: IO ()
encodingChecks = do
  let names = ["", "a", "λ😀\NUL:12", "type:0"]
      ks = [T.Star, T.KArrow T.Star T.Star,
            foldr T.KArrow T.Star (replicate 96 (T.KArrow T.Star T.Star))]
      leaves = [T.SBottom] ++ map T.STVar names ++ map T.SBottomKind ks
      layer t = [T.SArrow t t, T.STypeApp (T.STVar "f") t,
                 T.SCon "C😀\NUL" [t, T.SCon "Int" []],
                 T.SForall T.Flexible "λ😀" T.SBottom t,
                 T.SForall T.Rigid "b" t (T.STVar "b"),
                 T.SQualified [T.SPredicate "Eqλ" [t], T.SPredicate "C" []] t]
      samples = leaves ++ concatMap layer leaves ++
        [foldr T.SArrow T.SBottom (replicate 192 (T.STVar "λ😀")),
         iterate (T.SForall T.Rigid "q" (T.SBottomKind (T.KArrow T.Star T.Star))) T.SBottom !! 192,
         iterate (\t -> T.SQualified [T.SPredicate "C" [t]] (T.STVar "a")) T.SBottom !! 96]
  forM_ ks $ \k -> need "kind scalar framing changed" (kind k == H.unpack (Q.encodeKind k))
  forM_ ks $ \k -> need "target bottom-kind scalar framing changed"
    (node "bottom-kind" [kind k] == H.unpack (Q.encodeXType (T.XBotKind k)))
  forM_ samples $ \ty -> do
    need "source type framing changed" (source ty == H.unpack (Q.encodeType ty))
    let p = T.SPredicate "Constraint😀" [ty, T.STVar "λ"]
    need "predicate framing changed" (predicate p == H.unpack (Q.encodePredicate p))
    need "annotation framing changed"
      (node "annotation" [pack ["λ", "😀"], source ty] ==
       H.unpack (Q.encodeAnnotation (T.SAnnotation ["λ", "😀"] ty)))

-- Each legacy encoder forces a field's text before inspecting the next
-- field's syntax. A chunk builder must retain that first diagnostic too.
encodingFailureChecks :: IO ()
encodingFailureChecks = do
  let first label wanted encoded = do
        result <- try (evaluate (H.v_stringLength encoded)) :: IO (Either H.HostError H.Int)
        case result of
          Left (H.HostError actual) -> need label (actual == wanted)
          Right _ -> fail (label ++ ": expected a framing failure")
      text = H.v_panic "first text"
      later = H.v_panic "later syntax"
  first "source arrow forces its left payload first" "first text"
    (Q.encodeType (T.SArrow (T.STVar text) later))
  first "source application forces its function payload first" "first text"
    (Q.encodeType (T.STypeApp (T.STVar text) later))
  first "source constructor forces its name before its arguments" "first text"
    (Q.encodeType (T.SCon text [later]))
  first "source quantifier forces its flag before its body" "first flag"
    (Q.encodeType (T.SForall (H.v_panic "first flag") "q" T.SBottom later))
  first "source quantifier forces its name before its bound" "first text"
    (Q.encodeType (T.SForall T.Flexible text later T.SBottom))
  first "source predicate forces its class before its arguments" "first text"
    (Q.encodePredicate (T.SPredicate text [later]))
  first "qualified type forces predicates before its body" "first text"
    (Q.encodeType (T.SQualified [T.SPredicate text [T.SBottom]] later))
  first "kind encoding retains left-to-right diagnostics" "first kind"
    (Q.encodeKind (T.KArrow (T.KArrow T.Star (H.v_panic "first kind")) (H.v_panic "later kind")))

-- Exercise the normal imported-root route with its authenticated schema. The
-- ordinary graph path is an independent reference for compact evidence-only
-- embedding, including fallback for noncanonical first occurrences.
importChecks :: IO ()
importChecks = forM_ [1, 2, 7, 24] $ \count -> do
  let vars = [T.XTyVar (fromIntegral (97 + i * 11)) | i <- [0 .. count-1]]
      names = [H.literal ("a" ++ show i) | i <- [0 .. 2*count-1]]
      slots = V.fromInt 37
      declarations = [T.DataDecl "Dictionary" names [T.ConstructorDecl "DictionaryValue" []]]
      concrete = T.SCon "Dictionary" (replicate (2*count) (T.SCon "Int" []))
      rhs = T.SAnn (T.SWantedRefs "Dictionary" [(T.InstanceEvidence, T.DeclRef slots "instance")])
        (T.SAnnotation [] concrete)
      variants = [vars ++ vars, concatMap (replicate 2) vars,
                  reverse vars ++ vars, replicate (2*count) (head vars)]
      checked value = case value of
        T.Left message -> fail (H.unpack message)
        T.Right result -> pure result
      observation value = case value of
        T.Left message -> Left (H.unpack message)
        T.Right (_, parameters, term) -> Right
          (map (H.unpack . Pretty.prettyType . snd) parameters, H.unpack (Pretty.prettyTerm term))
  env <- checked (Open.environment declarations)
  forM_ (zip [0 :: Int ..] variants) $ \(variant, occurrences) -> do
    let scheme = foldr (\v body -> T.XForall v T.XBot body)
          (T.XCon "Dictionary" (map T.XVar occurrences)) vars
        parameters = [(slots, "instance", scheme)]
        members = [(V.fromInt 101, ("entry", T.Nothing, rhs))]
    (_, lowered) <- checked (Inference.prepareIndexedGroup parameters declarations members)
    selected <- checked (Imports.fileImports parameters lowered)
    let ordinary = Imports.finishFileImports selected lowered
        compact = Imports.finishFileImportsIn (T.Just env) selected lowered
    need "evidence-only import changed checked term, identities or diagnostic"
      (observation ordinary == observation compact)
    -- Reordered or unused quantifiers can legitimately be rejected by the
    -- ordinary graph route. Its exact diagnostic is part of this comparison.
    if variant < 2 then checked ordinary >> pure () else pure ()

-- M2.5a Astra P0 #2 + P1 #1: NativeCrate closure/recursion analysis and
-- MLF-UNFOLDING-TABLE-1 (.mlfu) accounting must inspect raw un-normalized XTerm
-- (preserving leading default-arm case scrutinees and saturated PSeq spines).
unfoldingCompatibilityChecks :: IO ()
unfoldingCompatibilityChecks = do
  let intTy = T.XCon (H.literal "Int") []
      fnTy = T.XArrow intTy intTy
      digest64 = H.literal (replicate 64 'a')
      crateId = H.literal "m25a-unf-test"
      mkCrate bindings params body = do
        env <- case Open.environment [] of
          T.Left err -> fail ("Open.environment failed: " ++ H.unpack err)
          T.Right e -> pure e
        frag <- case Open.check env params body of
          T.Left err -> fail ("Open.check failed: " ++ H.unpack err)
          T.Right f -> pure f
        pkgRes <- Open.makePackage (H.literal "test") (H.literal "") [(H.literal "M", frag)]
        pkg <- case pkgRes of
          T.Left err -> fail ("Open.makePackage failed: " ++ H.unpack err)
          T.Right p -> pure p
        let iface = Artifact.CrateInterface crateId [] [H.literal "M"] [] [] [] [] [] []
              bindings digest64 digest64 [] Modules.emptyFrontendMetadata
        pure (Artifact.OpenCrateObject iface pkg)
      -- P0 #2a: XLetRec [(f, Int->Int, \x -> case f of _ -> x)]
      fName = T.XName 10 "f"
      xName = T.XName 11 "x"
      selfCaseRhs =
        T.XAbs xName intTy
          (T.XCase (T.XVarTerm fName) intTy [T.XAlternative (T.XDefaultPattern T.Nothing) (T.XVarTerm xName)])
      unitTerm = T.XConstructor (H.literal "()") []
      selfCaseBody = T.XLetRec [(fName, fnTy, selfCaseRhs)] unitTerm
      -- P0 #2b: \x -> case z of _ -> x where z is a free non-pool parameter
      gName = T.XName 20 "g"
      zName = T.XName 21 "z"
      freeCaseRhs =
        T.XAbs xName intTy
          (T.XCase (T.XVarTerm zName) intTy [T.XAlternative (T.XDefaultPattern T.Nothing) (T.XVarTerm xName)])
      freeCaseBody = T.XLet gName freeCaseRhs unitTerm
      -- P0 #2c: XCase scrutinee containing XLetRec under leading default arm
      hName = T.XName 30 "h"
      recScrutRhs =
        T.XAbs xName intTy
          (T.XCase
            (T.XLetRec [(hName, fnTy, T.XAbs xName intTy (T.XVarTerm xName))] (T.XVarTerm hName))
            intTy
            [T.XAlternative (T.XDefaultPattern T.Nothing) (T.XVarTerm xName)])
      -- P1 #1: f (x::Int) = seq x 1 (exact 6 nodes under MLF-UNFOLDING-TABLE-1)
      seqName = T.XName 40 "seqFn"
      seqRhs =
        T.XAbs xName intTy
          (T.XApp (T.XApp (T.XPrimitive T.PSeq [intTy, intTy]) (T.XVarTerm xName)) (T.XIntTerm 1))
      seqBody = T.XLet seqName seqRhs unitTerm
  -- Verify rawTermFreeNames retains scrutinee f even when X.erase drops it
  need "P0 #2a: X.erase drops leading default scrutinee f" (not (S.member X.compareName fName (IR.free (X.erase selfCaseRhs))))
  need "P0 #2a: rawTermFreeNames retains scrutinee f" (S.member X.compareName fName (UT.rawTermFreeNames selfCaseRhs))
  need "P0 #2b: rawTermFreeNames retains free outer z" (S.member X.compareName zName (UT.rawTermFreeNames freeCaseRhs))
  need "P0 #2c: rawTermHasLetRec detects XLetRec inside leading default scrutinee" (UT.rawTermHasLetRec recScrutRhs)
  -- P0 #2a: Both legacy collectUnfoldings and .mlfu extractUnfoldingTable must reject self-rec unclosed f
  selfCrate <- mkCrate [(H.literal "f", fnTy)] [] selfCaseBody
  let legacySelf = NativeCrate.collectUnfoldings (S.singleton (H.literal "f")) selfCrate M.empty
  need "P0 #2a: legacy collectUnfoldings must not admit self-recursive case-scrutinee f"
    (not (M.member H.v_compareString (H.literal "f") legacySelf))
  case NativeCrate.extractUnfoldingTable UT.artifactBudget crateId digest64 selfCrate M.empty of
    T.Left err -> fail ("P0 #2a extractUnfoldingTable failed: " ++ H.unpack err)
    T.Right tbl ->
      need "P0 #2a: .mlfu extractUnfoldingTable must not admit self-recursive case-scrutinee f"
        (null (UT.utEntries tbl))
  -- P0 #2b: Both legacy and .mlfu must reject g whose leading-default scrutinee references unpooled z
  freeCrate <- mkCrate [(H.literal "g", fnTy)] [(zName, intTy)] freeCaseBody
  let legacyFree = NativeCrate.collectUnfoldings (S.singleton (H.literal "g")) freeCrate M.empty
  need "P0 #2b: legacy collectUnfoldings must not admit unclosed free-scrutinee g"
    (not (M.member H.v_compareString (H.literal "g") legacyFree))
  case NativeCrate.extractUnfoldingTable UT.artifactBudget crateId digest64 freeCrate M.empty of
    T.Left err -> fail ("P0 #2b extractUnfoldingTable failed: " ++ H.unpack err)
    T.Right tbl ->
      need "P0 #2b: .mlfu extractUnfoldingTable must not admit unclosed free-scrutinee g"
        (null (UT.utEntries tbl))
  -- P0 #2c: admitTemplate must mark hasRec=True when XLetRec hides in leading-default scrutinee
  case UT.admitTemplate UT.artifactBudget (H.literal "recScrut") (UT.UnfSmallPure 1) T.Nothing 0 recScrutRhs of
    T.Left err -> fail ("P0 #2c admitTemplate failed: " ++ H.unpack err)
    T.Right entry ->
      need "P0 #2c: admitTemplate records ueHasRecursion == True" (UT.ueHasRecursion entry)
  -- P1 #1: Bidirectional MLF-UNFOLDING-TABLE-1 wire compatibility for f (x::Int) = seq x 1 (nodes == 6)
  need "P1 #1: rawTermNodeCount counts seq x 1 lambda as exactly 6 nodes"
    (case UT.rawTermNodeCount 96 seqRhs of { T.Just 6 -> True; _ -> False })
  seqCrate <- mkCrate [(H.literal "seqFn", fnTy)] [] seqBody
  seqTable <- case NativeCrate.extractUnfoldingTable UT.artifactBudget crateId digest64 seqCrate M.empty of
    T.Left err -> fail ("P1 #1 extractUnfoldingTable failed: " ++ H.unpack err)
    T.Right tbl -> pure tbl
  case UT.utEntries seqTable of
    [entry] -> do
      need "P1 #1: seqFn entry key" (H.unpack (UT.ueKey entry) == "seqFn")
      need "P1 #1: seqFn ueErasedNodes == 6 (pre-M2.5a wire parity)" (UT.ueErasedNodes entry == 6)
      need "P1 #1: seqFn ueHasRecursion == False" (not (UT.ueHasRecursion entry))
    other -> fail ("P1 #1: expected 1 seqFn entry, got " ++ show (length other))
  let wire = UT.encodeTable seqTable
      wireStr = H.unpack wire
  need "P1 #1: wire frame carries 1:6 (6 nodes) and 1:0 (hasRec=False)"
    ("1:61:01:0" `isInfixOf` wireStr)
  case UT.decodeTable UT.artifactBudget wire of
    T.Left err -> fail ("P1 #1 decodeTable failed: " ++ H.unpack err)
    T.Right decoded ->
      case UT.utEntries decoded of
        [e] -> need "P1 #1: decoded seqFn nodes == 6" (UT.ueErasedNodes e == 6)
        _ -> fail "P1 #1: decoded entry count mismatch"
  case UT.decodeTableSelective UT.artifactBudget (S.singleton (H.literal "seqFn")) (S.singleton (H.literal "seqFn")) crateId digest64 wire of
    T.Left err -> fail ("P1 #1 decodeTableSelective failed: " ++ H.unpack err)
    T.Right decoded ->
      case UT.utEntries decoded of
        [e] -> need "P1 #1: selective decoded seqFn nodes == 6" (UT.ueErasedNodes e == 6)
        _ -> fail "P1 #1: selective decoded entry count mismatch"
  -- Negative control: tampered claimed nodes=4 (post-M2.5a CCase count) must fail closed
  let replaceFirst old new s = case s of
        [] -> []
        c : cs -> if take (length old) s == old then new ++ drop (length old) s else c : replaceFirst old new cs
      tamperedWire = H.literal (replaceFirst "1:61:01:0" "1:41:01:0" wireStr)
  case UT.decodeTable UT.artifactBudget tamperedWire of
    T.Left err ->
      need "P1 #1 negative control rejects tampered nodes=4"
        ("unfolding entry metadata mismatch in .mlfu: seqFn" `isInfixOf` H.unpack err)
    T.Right _ -> fail "P1 #1 negative control failed: accepted tampered nodes=4"

phase3bCrossCrateProducerChecks :: IO ()
phase3bCrossCrateProducerChecks = do
  let intTy = T.XCon (H.literal "Int") []
      boolTy = T.XCon (H.literal "Bool") []
      fnTy = T.XArrow intTy intTy
      crateId = H.literal "phase3b-test/0.1.0/library"
      digest64 = H.literal (replicate 64 'b')
      unitTerm = T.XConstructor (H.literal "()") []
      mkCrate bindings fragSpecs = do
        env <- case Open.environment [] of
          T.Left err -> fail ("Open.environment failed: " ++ H.unpack err)
          T.Right e -> pure e
        frags <- mapM (\(modName, params, body) -> do
          frag <- case Open.check env params body of
            T.Left err -> fail ("Open.check " ++ modName ++ " failed: " ++ H.unpack err)
            T.Right f -> pure f
          pure (H.literal modName, frag)) fragSpecs
        pkgRes <- Open.makePackage (H.literal "test") (H.literal "") frags
        pkg <- case pkgRes of
          T.Left err -> fail ("Open.makePackage failed: " ++ H.unpack err)
          T.Right p -> pure p
        let modNames = map (\(m, _, _) -> H.literal m) fragSpecs
            iface = Artifact.CrateInterface crateId [] modNames [] [] [] [] [] []
              bindings digest64 digest64 [] Modules.emptyFrontendMetadata
        pure (Artifact.OpenCrateObject iface pkg)
      eqZero v = T.XApp (T.XApp (T.XPrimitive T.PEqInt []) (T.XVarTerm v)) (T.XIntTerm 0)
      subOne v = T.XApp (T.XApp (T.XPrimitive T.PSubInt []) (T.XVarTerm v)) (T.XIntTerm 1)
      ifInt cond yes no = T.XApp (T.XApp (T.XApp (T.XPrimitive T.PIfThenElse [intTy]) cond) yes) no
      -- 1) Non-prefix 1-pos recursive HOF: f (x::Int) (g::Int->Int) (n::Int) -> Int (mask = [1])
      f1Ty = T.XArrow intTy (T.XArrow fnTy (T.XArrow intTy intTy))
      f1Name = T.XName 100 "nonPrefixHof"
      x1 = T.XName 101 "x"
      g1 = T.XName 102 "g"
      n1 = T.XName 103 "n"
      f1Rhs = T.XAbs x1 intTy (T.XAbs g1 fnTy (T.XAbs n1 intTy
        (ifInt (eqZero n1) (T.XVarTerm x1)
          (T.XApp (T.XApp (T.XApp (T.XVarTerm f1Name) (T.XApp (T.XVarTerm g1) (T.XVarTerm x1))) (T.XVarTerm g1)) (subOne n1)))))
      -- 2) Non-prefix 2-pos recursive HOF: f2 (g::Int->Int) (x::Int) (h::Int->Int) (n::Int) -> Int (mask = [0, 2])
      f2Ty = T.XArrow fnTy (T.XArrow intTy (T.XArrow fnTy (T.XArrow intTy intTy)))
      f2Name = T.XName 110 "twoPosNonPrefixHof"
      g2 = T.XName 111 "g"
      x2 = T.XName 112 "x"
      h2 = T.XName 113 "h"
      n2 = T.XName 114 "n"
      f2Rhs = T.XAbs g2 fnTy (T.XAbs x2 intTy (T.XAbs h2 fnTy (T.XAbs n2 intTy
        (ifInt (eqZero n2) (T.XVarTerm x2)
          (T.XApp (T.XApp (T.XApp (T.XApp (T.XVarTerm f2Name) (T.XVarTerm g2))
            (T.XApp (T.XVarTerm h2) (T.XApp (T.XVarTerm g2) (T.XVarTerm x2)))) (T.XVarTerm h2)) (subOne n2))))))
      -- 3) Pure scalar constant pool (signBit) + wrapperModeA + sinkCloseLets + inlineClosedWrapperHelpers
      sbName = T.XName 120 "signBit"
      sbRhs = T.XApp (T.XApp (T.XPrimitive T.PSubInt []) (T.XIntTerm (-9223372036854775807))) (T.XIntTerm 1)
      scName = T.XName 121 "signCheck"
      p122 = T.XName 122 "p"
      scRhs = T.XAbs p122 intTy (T.XApp (T.XApp (T.XPrimitive T.PEqInt []) (T.XVarTerm p122)) (T.XVarTerm sbName))
      lpTy = T.XArrow fnTy (T.XArrow intTy (T.XArrow intTy intTy))
      lpName = T.XName 123 "loop"
      lf = T.XName 124 "f"
      lx = T.XName 125 "x"
      ln = T.XName 126 "n"
      lpRhs = T.XAbs lf fnTy (T.XAbs lx intTy (T.XAbs ln intTy
        (ifInt (T.XApp (T.XVarTerm scName) (T.XVarTerm ln)) (T.XVarTerm lx)
          (T.XApp (T.XApp (T.XApp (T.XVarTerm lpName) (T.XVarTerm lf)) (T.XApp (T.XVarTerm lf) (T.XVarTerm lx))) (subOne ln)))))
      wrName = T.XName 127 "wrapLoop"
      wf = T.XName 128 "wf"
      wx = T.XName 129 "wx"
      wn = T.XName 130 "wn"
      wrRhs = T.XAbs wf fnTy (T.XAbs wx intTy (T.XAbs wn intTy
        (T.XApp (T.XApp (T.XApp (T.XVarTerm lpName) (T.XVarTerm wf)) (T.XVarTerm wx)) (T.XVarTerm wn))))
      scTy = T.XArrow intTy boolTy
      fragSpecs =
        [("M1", [], T.XLetRec [(f1Name, f1Ty, f1Rhs)] (T.XLetRec [(f2Name, f2Ty, f2Rhs)] unitTerm)),
         ("M2", [], T.XLet sbName sbRhs unitTerm),
         ("M3", [(sbName, intTy)], T.XLet scName scRhs unitTerm),
         ("M4", [(scName, scTy)], T.XLetRec [(lpName, lpTy, lpRhs)] unitTerm),
         ("M5", [(lpName, lpTy)], T.XLet wrName wrRhs unitTerm)]
      exports =
        [(H.literal "nonPrefixHof", f1Ty),
         (H.literal "twoPosNonPrefixHof", f2Ty),
         (H.literal "signBit", intTy),
         (H.literal "wrapLoop", lpTy)]
  crate <- mkCrate exports fragSpecs
  tbl <- case NativeCrate.extractUnfoldingTable UT.artifactBudget crateId digest64 crate M.empty of
    T.Left err -> fail ("Phase 3B extractUnfoldingTable failed: " ++ H.unpack err)
    T.Right t -> pure t
  let wire = UT.encodeTable tbl
  decoded <- case UT.decodeTable UT.artifactBudget wire of
    T.Left err -> fail ("Phase 3B decodeTable failed: " ++ H.unpack err)
    T.Right t -> pure t
  let entries = UT.utEntries decoded
      entryKeys = map (H.unpack . UT.ueKey) entries
  need "Phase 3B: signBit scalar constant must stay pool-internal (not exported)" (not ("signBit" `elem` entryKeys))
  need "Phase 3B: all 3 HOFs admitted into .mlfu"
    (all (`elem` entryKeys) ["nonPrefixHof", "twoPosNonPrefixHof", "wrapLoop"])
  let uMap = M.map snd (NativeCrate.allUnfoldingsFromTable decoded M.empty)
      prepared = NativeCrate.prepareImportedHofTemplates [] uMap
        [(0, (H.literal "nonPrefixHof", f1Ty)),
         (1, (H.literal "twoPosNonPrefixHof", f2Ty)),
         (2, (H.literal "wrapLoop", lpTy))]
  need "Phase 3B: all 3 HOF templates pass Checked.check + T.alphaEq + X.eraseWithRep" (IM.size prepared == 3)
  case IM.lookup 0 prepared of
    T.Just tpl -> do
      need "Phase 3B: nonPrefixHof mask == [1]" (IS.toList (NativeCrate.phtStaticMask tpl) == [1])
      need "Phase 3B: nonPrefixHof has 3 outer CLams" (length (fst (IR.lambdasWithRep (NativeCrate.phtBody tpl))) == 3)
      need "Phase 3B: nonPrefixHof CoreExpr is closed" (S.null (IR.free (NativeCrate.phtBody tpl)))
    T.Nothing -> fail "Phase 3B: missing prepared nonPrefixHof"
  case IM.lookup 1 prepared of
    T.Just tpl -> do
      need "Phase 3B: twoPosNonPrefixHof mask == [0, 2]" (IS.toList (NativeCrate.phtStaticMask tpl) == [0, 2])
      need "Phase 3B: twoPosNonPrefixHof has 4 outer CLams" (length (fst (IR.lambdasWithRep (NativeCrate.phtBody tpl))) == 4)
      need "Phase 3B: twoPosNonPrefixHof CoreExpr is closed" (S.null (IR.free (NativeCrate.phtBody tpl)))
    T.Nothing -> fail "Phase 3B: missing prepared twoPosNonPrefixHof"
  case IM.lookup 2 prepared of
    T.Just tpl -> do
      need "Phase 3B: wrapLoop mask == [0]" (IS.toList (NativeCrate.phtStaticMask tpl) == [0])
      let (lams, inner) = IR.lambdasWithRep (NativeCrate.phtBody tpl)
      need "Phase 3B: wrapLoop has 3 outer CLams" (length lams == 3)
      need "Phase 3B: wrapLoop inlined single-use loop wrapper (no top CLet)"
        (case inner of { IR.CLet _ _ _ _ -> False; _ -> True })
      need "Phase 3B: wrapLoop CoreExpr is closed" (S.null (IR.free (NativeCrate.phtBody tpl)))
    T.Nothing -> fail "Phase 3B: missing prepared wrapLoop"
  -- Fail-closed negative controls: wrong expected type and out-of-bounds strict_order
  let wrongType = NativeCrate.prepareImportedHofTemplates [] uMap [(0, (H.literal "nonPrefixHof", boolTy))]
  need "Phase 3B negative control: type mismatch drops template" (IM.size wrongType == 0)
  let badDemands = NativeCrate.prepareImportDemandSummaries
        [(0, Build.DirectWorker (H.literal "@w0") 2 [0, 2], NativeCrate.DirectImportUse (H.literal "c") (H.literal "id") 0 0 2 [0, 2]),
         (1, Build.DirectWorker (H.literal "@w1") 2 [1, 0], NativeCrate.DirectImportUse (H.literal "c") (H.literal "id") 1 1 2 [1, 0])]
  need "Phase 3B negative control: out-of-range strict_order dropped, valid kept"
    (IM.size badDemands == 1 && case IM.lookup 1 badDemands of
      T.Just pid -> NativeCrate.pidArity pid == 2 && NativeCrate.pidStrictOrder pid == [1, 0]
      T.Nothing -> False)

run :: IO ()
run = encodingChecks >> encodingFailureChecks >> importChecks >> unfoldingCompatibilityChecks >> phase3bCrossCrateProducerChecks
